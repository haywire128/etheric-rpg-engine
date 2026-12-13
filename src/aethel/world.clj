(ns aethel.world
  "Pure EAV world engine with extensible tag hierarchy, conditional effects,
  pre-commit transition guards, bounded recall, event replay, and zero-trust
  scene projection."
  (:require [clojure.set :as cset]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def minutes-per-hour
  "Number of minutes in one in-world hour."
  60)

(def minutes-per-day
  "Number of minutes in one 24-hour in-world day."
  1440)

(def days-per-month
  "Number of days in one month of the 360-day calendar."
  30)

(def days-per-year
  "Number of days in one year of the 360-day calendar."
  360)

(def minutes-per-year
  "Number of minutes in one 360-day year."
  518400)

(def default-stale-threshold-min
  "Default elapsed minutes before a materialized locale becomes stale."
  1440)

(def max-rel-turn-delta
  "Maximum absolute single-turn relationship strength change."
  0.35)

(def max-recall-beats
  "Upper bound on beats returned by entity or arc recall."
  8)

(def max-projected-beats
  "Upper bound on recent beats surfaced in a scene projection."
  6)

(def max-projected-anchors
  "Upper bound on anchors surfaced in a scene projection."
  8)

(def max-projected-motifs
  "Upper bound on echo-avoidance motifs surfaced in a scene projection."
  12)

(def max-stored-motifs
  "Upper bound on recent motifs retained in world metadata."
  24)

(def forbidden-projection-keys
  "Keys forbidden anywhere inside a zero-trust scene projection."
  #{:dice :mka :materia :kinturgy :aethel :raw-fortune :raw-folly :entity/name})

(def valid-publicities
  "Allowed beat publicity classifications."
  #{:secret :local :regional :realm})

(def time-of-day-targets
  "Canonical target minute-of-day for :advance-to-time-of-day jumps, aligned
  cleanly with both contracts/derive-clock and world/derive-clock bands."
  {:dawn      360
   :morning   480
   :noon      720
   :afternoon 900
   :dusk      1110
   :evening   1200
   :night     1320})

(def priority-collisions
  "Map from player intent keyword to conflicting NPC priority keywords."
  {:flee #{:protect-entity :care-for-entity :detain-player}
   :harm #{:protect-entity :keep-peace :care-for-entity}
   :steal #{:guard-property :keep-peace}
   :abandon #{:care-for-entity :stay-together}})

(def canonical-tag-edges
  "Canonical child-to-parent tag hierarchy edges."
  [[:cemetery :consecrated-ground]
   [:crypt :consecrated-ground]
   [:ossuary :consecrated-ground]
   [:burial-mound :consecrated-ground]
   [:consecrated-ground :hallowed-ground]
   [:chapel :hallowed-ground]
   [:shrine :hallowed-ground]
   [:cathedral :hallowed-ground]
   [:temple :hallowed-ground]
   [:forge :open-flame]
   [:hearth :open-flame]
   [:bonfire :open-flame]
   [:torchlit :open-flame]
   [:open-flame :fire-source]
   [:rainstorm :wet-environment]
   [:riverbank :wet-environment]
   [:marsh :wet-environment]
   [:harbor :wet-environment]
   [:noble-estate :high-affluence]
   [:manor :high-affluence]
   [:palace :high-affluence]
   [:alley :low-affluence]
   [:slum :low-affluence]
   [:gutter :low-affluence]
   [:market :commerce-hub]
   [:bazaar :commerce-hub]
   [:guildhall :commerce-hub]])

(s/fdef finite-number?
  :args (s/cat :x any?)
  :ret boolean?)

(defn- ^:pure finite-number?
  "Returns true when x is a finite number (rejects NaN and Infinity)."
  [x]
  (boolean (and (number? x) (Double/isFinite (double x)))))

(s/fdef valid-eid?
  :args (s/cat :x any?)
  :ret boolean?)

(defn- ^:pure valid-eid?
  "Returns true when x is a keyword entity ID or non-empty composite vector ID."
  [x]
  (boolean
    (or (keyword? x)
        (and (vector? x)
             (boolean (seq x))
             (every? (fn [part]
                       (or (keyword? part) (string? part) (integer? part)))
                     x)))))

(s/fdef valid-fact-val?
  :args (s/cat :x any?)
  :ret boolean?)

(defn- ^:pure valid-fact-val?
  "Returns true when x is a finite EDN value safe for EAV storage."
  [x]
  (cond
    (nil? x) true
    (boolean? x) true
    (keyword? x) true
    (string? x) true
    (number? x) (finite-number? x)
    (vector? x) (boolean (every? valid-fact-val? x))
    (set? x) (boolean (every? valid-fact-val? x))
    (map? x) (boolean (every? (fn [[k v]]
                                (and (valid-fact-val? k)
                                     (valid-fact-val? v)))
                              x))
    :else false))

(s/fdef no-forbidden-keys?
  :args (s/cat :x any?)
  :ret boolean?)

(defn- ^:pure no-forbidden-keys?
  "Recursively verifies that no forbidden projection key appears anywhere in x."
  [x]
  (cond
    (map? x)
    (boolean
      (every? (fn [[k v]]
                (and (not (contains? forbidden-projection-keys k))
                     (no-forbidden-keys? k)
                     (no-forbidden-keys? v)))
              x))
    (coll? x)
    (boolean (every? no-forbidden-keys? x))
    :else true))

(s/def ::finite-number finite-number?)
(s/def ::non-blank-string (s/and string? #(not (string/blank? %))))
(s/def ::eid valid-eid?)
(s/def ::attr keyword?)
(s/def ::fact-val valid-fact-val?)
(s/def ::tag-set (s/coll-of keyword? :kind set?))
(s/def ::hierarchy (s/and map? #(contains? % :parents) #(contains? % :ancestors)))
(s/def ::facts (s/and map?
                      #(contains? % :player)
                      #(contains? % :world/clock)
                      #(contains? % :world/meta)))
(s/def ::seq pos-int?)
(s/def ::op #{:assert :retract :derive-tag :advance-turn})
(s/def ::child keyword?)
(s/def ::parent keyword?)
(s/def ::turn nat-int?)
(s/def ::val ::fact-val)
(s/def ::event-entry
  (s/keys :req-un [::seq ::op]
          :opt-un [::eid ::attr ::val ::child ::parent ::turn]))
(s/def ::event-log (s/coll-of ::event-entry :kind vector?))
(s/def ::next-seq pos-int?)
(s/def ::world
  (s/and (s/keys :req-un [::facts ::hierarchy ::next-seq ::turn])
         #(vector? (:event-log %))))
(s/def ::seed-triple (s/tuple ::eid ::attr ::fact-val))
(s/def ::epoch-min nat-int?)
(s/def ::world-seed integer?)
(s/def ::seed-facts (s/coll-of ::seed-triple :kind sequential?))
(s/def ::world-opts
  (s/keys :opt-un [::epoch-min ::world-seed ::seed-facts]))
(s/def ::entity-ref #(or (nil? %) (keyword? %) (string? %)))
(s/def ::cond-expr (s/and vector? seq #(keyword? (first %))))
(s/def ::source ::eid)
(s/def ::domain keyword?)
(s/def ::delta integer?)
(s/def ::modifier (s/keys :req-un [::source ::domain ::delta]))
(s/def ::modifiers (s/coll-of ::modifier :kind vector?))
(s/def ::active-effects (s/coll-of ::eid :kind vector?))
(s/def ::sensory-cues (s/coll-of string? :kind vector?))
(s/def ::effects-result
  (s/keys :req-un [::active-effects ::modifiers ::sensory-cues]))
(s/def ::year pos-int?)
(s/def ::month (s/int-in 1 13))
(s/def ::day (s/int-in 1 31))
(s/def ::hour (s/int-in 0 24))
(s/def ::minute (s/int-in 0 60))
(s/def ::season #{:spring :summer :autumn :winter})
(s/def ::time-of-day #{:dawn :morning :afternoon :dusk :evening :night})
(s/def ::clock
  (s/keys :req-un [::epoch-min ::year ::month ::day ::hour ::minute ::season ::time-of-day]))
(s/def ::bodily-state keyword?)
(s/def ::loc-tags ::tag-set)
(s/def ::suppressed ::tag-set)
(s/def ::eval-ctx
  (s/keys :req-un [::loc-tags ::suppressed ::clock ::bodily-state]))
(s/def ::age-years nat-int?)
(s/def ::age-band #{:child :adolescent :adult :elder})
(s/def ::id ::eid)
(s/def ::summary string?)
(s/def ::due-epoch-min integer?)
(s/def ::overdue-min nat-int?)
(s/def ::due-commitment
  (s/keys :req-un [::id ::summary ::due-epoch-min ::overdue-min]))
(s/def ::due-commitments (s/coll-of ::due-commitment :kind vector?))
(s/def ::stale-locale? boolean?)
(s/def ::stale-delta-min nat-int?)
(s/def ::npc ::eid)
(s/def ::priority keyword?)
(s/def ::player-intent keyword?)
(s/def ::reason ::non-blank-string)
(s/def ::npc-friction
  (s/keys :req-un [::npc ::priority ::player-intent ::reason]))
(s/def ::npc-frictions (s/coll-of ::npc-friction :kind vector?))
(s/def ::witness-trigger? boolean?)
(s/def ::asymmetric-stakes? boolean?)
(s/def ::derived
  (s/keys :req-un [::clock ::age-years ::age-band ::active-effects
                   ::due-commitments ::stale-locale? ::stale-delta-min
                   ::npc-frictions ::witness-trigger? ::asymmetric-stakes?]))
(s/def ::rules-result (s/keys :req-un [::world ::derived]))
(s/def ::kind keyword?)
(s/def ::violation (s/keys :req-un [::kind ::reason]))
(s/def ::violations (s/coll-of ::violation :kind vector?))
(s/def ::accepted? boolean?)
(s/def ::transition-delta (s/and map? #(every? keyword? (keys %))))
(s/def ::transition-result
  (s/keys :req-un [::accepted? ::world ::violations]
          :opt-un [::derived]))
(s/def ::sheet (s/map-of keyword? ::fact-val))
(s/def ::publicity valid-publicities)
(s/def ::witnesses (s/coll-of string? :kind vector?))
(s/def ::beat-record
  (s/keys :req-un [::id ::summary ::turn ::publicity]
          :opt-un [::witnesses]))
(s/def ::beats (s/coll-of ::beat-record :kind vector?))
(s/def ::strength (s/and ::finite-number #(<= -1.0 % 1.0)))
(s/def ::band #{:hostile :wary :neutral :warm :devoted})
(s/def ::relationship (s/nilable (s/keys :req-un [::strength ::band])))
(s/def ::entity-recall
  (s/keys :req-un [::eid ::sheet ::beats ::relationship]))
(s/def ::arc keyword?)
(s/def ::state keyword?)
(s/def ::momentum integer?)
(s/def ::arc-recall
  (s/keys :req-un [::arc ::state ::momentum ::summary ::beats]))
(s/def ::descriptor string?)
(s/def ::tags (s/coll-of keyword? :kind vector?))
(s/def ::stale? boolean?)
(s/def ::location (s/keys :req-un [::id ::descriptor ::tags ::stale?]))
(s/def ::play-scale keyword?)
(s/def ::posture keyword?)
(s/def ::player (s/keys :req-un [::bodily-state ::posture]))
(s/def ::display string?)
(s/def ::known-name (s/nilable string?))
(s/def ::status keyword?)
(s/def ::present-entry (s/keys :req-un [::id ::display ::known-name ::status]))
(s/def ::present (s/coll-of ::present-entry :kind vector?))
(s/def ::arc-entry
  (s/and (s/keys :req-un [::id ::state ::momentum ::summary])
         #(not= :dormant (:state %))))
(s/def ::arcs (s/coll-of ::arc-entry :kind vector?))
(s/def ::focus-target any?)
(s/def ::focus-intent keyword?)
(s/def ::focus-arc keyword?)
(s/def :player/foreground-focus
  (s/or :structured (s/keys :req-un [::focus-target ::focus-intent ::focus-arc])
        :focus-map (s/and map? #(contains? % :arc))
        :arc-id keyword?
        :label (s/and string? #(not (string/blank? %)))))
(s/def ::active-effect-cues (s/coll-of string? :kind vector?))
(s/def ::anchors (s/coll-of string? :kind vector?))
(s/def ::recent-beats (s/and ::beats #(<= (count %) max-projected-beats)))
(s/def ::avoid-echoes
  (s/and (s/coll-of string? :kind vector?) #(<= (count %) max-projected-motifs)))
(s/def ::scene-projection
  (s/and (s/keys :req-un [::location ::play-scale ::clock ::player ::present
                          ::arcs ::active-effect-cues ::npc-frictions
                          ::due-commitments ::anchors ::recent-beats ::avoid-echoes]
                 :opt [:player/foreground-focus])
         no-forbidden-keys?))

(s/fdef eid-sort-key
  :args (s/cat :eid ::eid)
  :ret (s/tuple integer? string? string?))

(defn- ^:pure eid-sort-key
  "Builds a total, type-safe sort key across keyword and vector entity IDs."
  [eid]
  (if (keyword? eid)
    [0 (or (namespace eid) "") (name eid)]
    [1 (pr-str eid) ""]))

(s/fdef compare-eav-triples
  :args (s/cat :left ::seed-triple :right ::seed-triple)
  :ret integer?)

(defn- ^:pure compare-eav-triples
  "Three-way total comparator for EAV triples sorted by entity ID then attribute."
  [[e1 a1 _] [e2 a2 _]]
  (compare [(eid-sort-key e1) (or (namespace a1) "") (name a1)]
           [(eid-sort-key e2) (or (namespace a2) "") (name a2)]))

(s/fdef qualify-tag
  :args (s/cat :tag keyword?)
  :ret keyword?)

(defn- ^:pure qualify-tag
  "Canonicalizes an unqualified tag keyword under the :tag namespace while
  preserving already-namespaced tag keywords."
  [tag]
  (when-not (keyword? tag)
    (throw (ex-info "Tag must be a keyword" {:kind :invalid-tag :tag tag})))
  (if (namespace tag)
    tag
    (keyword "tag" (name tag))))

(def canonical-tag-hierarchy
  "Precomputed immutable Clojure hierarchy DAG of canonical domain tags."
  (reduce (fn [h [child parent]]
            (derive h (qualify-tag child) (qualify-tag parent)))
          (make-hierarchy)
          canonical-tag-edges))

(s/fdef reachable-without-suppressed?
  :args (s/cat :h ::hierarchy :start keyword? :target keyword? :suppressed ::tag-set)
  :ret boolean?)

(defn- ^:pure reachable-without-suppressed?
  "Returns true when start reaches target through hierarchy parent edges
  without traversing any suppressed tag."
  [h start target suppressed]
  (if (or (contains? suppressed start) (contains? suppressed target))
    false
    (loop [frontier [start]
           visited #{start}]
      (if (empty? frontier)
        false
        (let [node (peek frontier)
              rest-frontier (pop frontier)]
          (if (= node target)
            true
            (let [next-parents (->> (get-in h [:parents node])
                                    (remove suppressed)
                                    (remove visited))]
              (recur (into rest-frontier next-parents)
                     (into visited next-parents)))))))))

(s/fdef validate-world
  :args (s/cat :world any?)
  :ret ::world)

(defn- ^:pure validate-world
  "Validates core structural keys on a world map, throwing ex-info if malformed."
  [world]
  (when-not (and (map? world)
                 (map? (:facts world))
                 (map? (:hierarchy world))
                 (vector? (:event-log world))
                 (pos-int? (:next-seq world))
                 (nat-int? (:turn world)))
    (throw (ex-info "Invalid world state map" {:kind :invalid-world})))
  world)

(s/fdef check-amnesia-guard
  :args (s/cat :eid ::eid :attr ::attr :op #{:assert :retract} :fact-val ::fact-val)
  :ret boolean?)

(defn- ^:pure check-amnesia-guard
  "Enforces the hard amnesia invariant, throwing ex-info if any operation
  attempts to disable or retract :player/amnesia-locked?."
  [eid attr op fact-val]
  (when (and (= eid :player) (= attr :player/amnesia-locked?))
    (when (or (= op :retract) (not (true? fact-val)))
      (throw (ex-info "Player amnesia lock cannot be disabled or retracted"
                      {:kind :amnesia-invariant-violation
                       :eid eid
                       :attr attr
                       :op op}))))
  true)

(s/fdef apply-seed-triple
  :args (s/cat :facts ::facts :triple ::seed-triple)
  :ret ::facts)

(defn- ^:pure apply-seed-triple
  "Applies a single seed triple [eid attr val] into facts after checking guards."
  [facts triple]
  (when-not (and (vector? triple) (= 3 (count triple)))
    (throw (ex-info "Seed fact must be a 3-element [eid attr val] triple"
                    {:kind :invalid-seed-fact})))
  (let [[eid attr fact-val] triple]
    (when-not (and (valid-eid? eid) (keyword? attr) (valid-fact-val? fact-val))
      (throw (ex-info "Malformed seed triple fields"
                      {:kind :invalid-seed-fact :eid eid :attr attr})))
    (check-amnesia-guard eid attr :assert fact-val)
    (assoc-in facts [eid attr] fact-val)))

(s/fdef baseline-facts
  :args (s/cat :epoch-min ::epoch-min :world-seed ::world-seed)
  :ret ::facts)

(defn- ^:pure baseline-facts
  "Constructs the baseline world clock, metadata, player, and origin locale facts."
  [epoch-min world-seed]
  {:world/clock {:clock/epoch-min epoch-min}
   :world/meta {:world/seed world-seed
                :world/play-scale :scene
                :world/motifs []
                :world/action-counts {}
                :world/witness-pass-turn 0
                :world/beat-seq 0}
   :player {:player/amnesia-locked? true
            :entity/status :alive
            :player/bodily-state :steady
            :player/posture :standing
            :player/location :locale/origin
            :player/birth-epoch-min (-' epoch-min (*' 25 minutes-per-year))
            :ledger/wealth 0
            :ledger/wealth-tier :modest}
   :locale/origin {:locale/tags #{}
                   :locale/suppressed-tags #{}
                   :locale/materialized? false
                   :locale/last-visited-min epoch-min
                   :entity/descriptor "an unmarked threshold"}})

(s/fdef append-event
  :args (s/cat :world ::world :entry-body (s/map-of keyword? ::fact-val))
  :ret ::world)

(defn- ^:pure append-event
  "Appends an event entry stamped with :next-seq and increments :next-seq."
  [world entry-body]
  (let [n (:next-seq world)
        entry (assoc entry-body :seq n)]
    (-> world
        (update :event-log conj entry)
        (assoc :next-seq (inc n)))))

(s/fdef record-turn-advance
  :args (s/cat :world ::world :target-turn ::turn)
  :ret ::world)

(defn- ^:pure record-turn-advance
  "Sets :turn to target-turn and records an :advance-turn entry in :event-log."
  [world target-turn]
  (-> world
      (assoc :turn target-turn)
      (append-event {:op :advance-turn :turn target-turn})))

(s/fdef default-tag-hierarchy
  :args (s/cat)
  :ret ::hierarchy)

(defn ^:pure default-tag-hierarchy
  "Returns the default extensible Clojure hierarchy DAG of canonical domain tags."
  []
  canonical-tag-hierarchy)

(s/fdef derive-tag
  :args (s/cat :world ::world :child-tag keyword? :parent-tag keyword?)
  :ret ::world)

(defn ^:pure derive-tag
  "Purely extends the world's tag hierarchy with child-tag -> parent-tag and logs
  the derivation for deterministic replay. Rejects cycles or self-derivations."
  [world child-tag parent-tag]
  (validate-world world)
  (let [c (qualify-tag child-tag)
        p (qualify-tag parent-tag)
        h (:hierarchy world)]
    (when (or (= c p) (isa? h p c))
      (throw (ex-info "Cyclic or self tag derivation rejected"
                      {:kind :invalid-hierarchy-derivation
                       :child c
                       :parent p})))
    (let [h' (if (isa? h c p) h (derive h c p))]
      (-> world
          (assoc :hierarchy h')
          (append-event {:op :derive-tag :child c :parent p})))))

(s/fdef tag-matches?
  :args (s/cat :world (s/nilable ::world)
               :tags-set (s/nilable ::tag-set)
               :required-tag (s/nilable keyword?)
               :suppressed-tags (s/? (s/nilable ::tag-set)))
  :ret boolean?)

(defn ^:pure tag-matches?
  "Returns true when any tag in tags-set transitively satisfies required-tag under
  the world's hierarchy while respecting suppressed locale tags."
  ([world tags-set required-tag]
   (if (nil? world)
     false
     (let [loc-eid (get-in world [:facts :player :player/location])
           suppressed (get-in world [:facts loc-eid :locale/suppressed-tags])]
       (tag-matches? world tags-set required-tag suppressed))))
  ([world tags-set required-tag suppressed-tags]
   (if (or (nil? world) (empty? tags-set) (nil? required-tag))
     false
     (let [h (:hierarchy world)
           req (qualify-tag required-tag)
           sup (if (empty? suppressed-tags)
                 #{}
                 (into #{} (map qualify-tag) suppressed-tags))]
       (if (empty? sup)
         (boolean (some #(isa? h (qualify-tag %) req) tags-set))
         (boolean (some #(reachable-without-suppressed? h (qualify-tag %) req sup)
                        tags-set)))))))

(s/fdef new-world
  :args (s/cat :opts (s/? (s/nilable ::world-opts)))
  :ret ::world)

(defn ^:pure new-world
  "Creates a new immutable world state with baseline clock, metadata, player
  defaults, default tag hierarchy, empty event log, and optional seed facts."
  ([] (new-world nil))
  ([opts]
   (when (and (some? opts) (not (map? opts)))
     (throw (ex-info "World options must be a map or nil"
                     {:kind :invalid-world-opts})))
   (let [epoch-min (if (contains? opts :epoch-min) (:epoch-min opts) 420)
         world-seed (if (contains? opts :world-seed) (:world-seed opts) 42)
         seed-facts (or (:seed-facts opts) [])]
     (when-not (nat-int? epoch-min)
       (throw (ex-info "epoch-min must be a non-negative integer"
                       {:kind :invalid-world-opts :epoch-min epoch-min})))
     (when-not (integer? world-seed)
       (throw (ex-info "world-seed must be an integer"
                       {:kind :invalid-world-opts :world-seed world-seed})))
     (when-not (sequential? seed-facts)
       (throw (ex-info "seed-facts must be sequential"
                       {:kind :invalid-world-opts})))
     {:facts (reduce apply-seed-triple (baseline-facts epoch-min world-seed) seed-facts)
      :hierarchy canonical-tag-hierarchy
      :event-log []
      :next-seq 1
      :turn 0})))

(s/fdef assert-fact
  :args (s/cat :world ::world :eid ::eid :attr ::attr :fact-val ::fact-val)
  :ret ::world)

(defn ^:pure assert-fact
  "Asserts [eid attr fact-val] into the EAV store and appends a structured
  :assert entry to :event-log. Enforces the hard amnesia lock invariant."
  [world eid attr fact-val]
  (validate-world world)
  (when-not (and (valid-eid? eid) (keyword? attr) (valid-fact-val? fact-val))
    (throw (ex-info "Invalid EAV fact triple"
                    {:kind :invalid-fact :eid eid :attr attr})))
  (check-amnesia-guard eid attr :assert fact-val)
  (-> world
      (assoc-in [:facts eid attr] fact-val)
      (append-event {:op :assert :eid eid :attr attr :val fact-val})))

(s/fdef retract-fact
  :args (s/cat :world ::world :eid ::eid :attr ::attr)
  :ret ::world)

(defn ^:pure retract-fact
  "Retracts [eid attr] from the EAV store and appends a structured :retract
  entry to :event-log. Rejects retracting :player/amnesia-locked?."
  [world eid attr]
  (validate-world world)
  (when-not (and (valid-eid? eid) (keyword? attr))
    (throw (ex-info "Invalid EAV retraction target"
                    {:kind :invalid-fact :eid eid :attr attr})))
  (check-amnesia-guard eid attr :retract nil)
  (let [entity-map (dissoc (get-in world [:facts eid]) attr)
        facts' (if (empty? entity-map)
                 (dissoc (:facts world) eid)
                 (assoc (:facts world) eid entity-map))]
    (-> world
        (assoc :facts facts')
        (append-event {:op :retract :eid eid :attr attr}))))

(s/fdef export-eav-triples
  :args (s/cat :world ::world)
  :ret (s/coll-of ::seed-triple :kind vector?))

(defn ^:pure export-eav-triples
  "Exports all current EAV facts as deterministically sorted [eid attr val]
  triples compatible with external rule engines."
  [world]
  (validate-world world)
  (let [triples (for [[eid attrs] (:facts world)
                      [attr fact-val] attrs]
                  [eid attr fact-val])]
    (vec (sort compare-eav-triples triples))))

(s/fdef replay-event
  :args (s/cat :world ::world :entry ::event-entry)
  :ret ::world)

(defn- ^:pure replay-event
  "Applies a single event-log entry to a world during deterministic replay."
  [world entry]
  (case (:op entry)
    :assert (assert-fact world (:eid entry) (:attr entry) (:val entry))
    :retract (retract-fact world (:eid entry) (:attr entry))
    :derive-tag (derive-tag world (:child entry) (:parent entry))
    :advance-turn (record-turn-advance world (:turn entry))
    (throw (ex-info "Unknown event log operation"
                    {:kind :invalid-event-op :op (:op entry)}))))

(s/fdef replay-world
  :args (s/cat :initial-opts (s/nilable ::world-opts) :event-log ::event-log)
  :ret ::world)

(defn ^:pure replay-world
  "Reconstructs the exact world state by replaying event-log from
  (new-world initial-opts)."
  [initial-opts event-log]
  (when-not (vector? event-log)
    (throw (ex-info "Event log must be a vector" {:kind :invalid-event-log})))
  (reduce replay-event (new-world initial-opts) event-log))

(s/fdef resolve-entity
  :args (s/cat :world ::world :entity-ref ::entity-ref)
  :ret (s/nilable ::eid))

(defn ^:pure resolve-entity
  "Resolves an entity ID keyword or trimmed case-folded name/alias string
  against :entity/name and :entity/aliases in deterministic entity order."
  [world entity-ref]
  (validate-world world)
  (cond
    (keyword? entity-ref)
    (when (contains? (:facts world) entity-ref) entity-ref)

    (string? entity-ref)
    (let [needle (string/lower-case (string/trim entity-ref))]
      (when-not (string/blank? needle)
        (let [sorted-eids (sort-by eid-sort-key (keys (:facts world)))]
          (first
            (filter
              (fn [eid]
                (let [attrs (get-in world [:facts eid])
                      nm (:entity/name attrs)
                      aliases (:entity/aliases attrs)]
                  (or (and (string? nm)
                           (= needle (string/lower-case (string/trim nm))))
                      (boolean
                        (some #(and (string? %)
                                    (= needle (string/lower-case (string/trim %))))
                              aliases)))))
              sorted-eids)))))

    :else nil))

(s/fdef time-of-day-from-hour
  :args (s/cat :hour ::hour)
  :ret ::time-of-day)

(defn- ^:pure time-of-day-from-hour
  "Maps a 24-hour clock hour (0..23) to its canonical time-of-day keyword."
  [hour]
  (cond
    (<= 5 hour 6) :dawn
    (<= 7 hour 11) :morning
    (<= 12 hour 16) :afternoon
    (<= 17 hour 19) :dusk
    (<= 20 hour 21) :evening
    :else :night))

(s/fdef season-from-month
  :args (s/cat :month ::month)
  :ret ::season)

(defn- ^:pure season-from-month
  "Maps a 1-indexed calendar month (1..12) to its season keyword."
  [month]
  (cond
    (<= month 3) :spring
    (<= month 6) :summer
    (<= month 9) :autumn
    :else :winter))

(s/fdef derive-clock
  :args (s/cat :epoch-min ::epoch-min)
  :ret ::clock)

(defn- ^:pure derive-clock
  "Derives the 360-day calendar clock map from non-negative epoch minutes."
  [epoch-min]
  (let [total-days (quot epoch-min minutes-per-day)
        min-of-day (mod epoch-min minutes-per-day)
        hour (quot min-of-day minutes-per-hour)
        minute (mod min-of-day minutes-per-hour)
        year (inc (quot total-days days-per-year))
        day-of-year (mod total-days days-per-year)
        month (inc (quot day-of-year days-per-month))
        day (inc (mod day-of-year days-per-month))]
    {:epoch-min epoch-min
     :year year
     :month month
     :day day
     :hour hour
     :minute minute
     :season (season-from-month month)
     :time-of-day (time-of-day-from-hour hour)}))

(s/fdef minutes-until-time-of-day
  :args (s/cat :epoch-min ::epoch-min :target-tod keyword?)
  :ret pos-int?)

(defn ^:pure minutes-until-time-of-day
  "Returns strictly positive minutes required to advance epoch-min forward to
  the next occurrence of target-tod (:dawn :morning :noon :afternoon :dusk
  :evening :night). Rolls cleanly to the following day when already at or past
  the target minute-of-day."
  [epoch-min target-tod]
  (let [target-min (get time-of-day-targets target-tod)]
    (when-not (integer? target-min)
      (throw (ex-info "Unsupported :advance-to-time-of-day keyword"
                      {:kind :invalid-time-of-day :target target-tod})))
    (let [cur-mod (mod epoch-min minutes-per-day)]
      (if (< cur-mod target-min)
        (- target-min cur-mod)
        (+ (- minutes-per-day cur-mod) target-min)))))

(s/fdef age-band-from-years
  :args (s/cat :age-years ::age-years)
  :ret ::age-band)

(defn- ^:pure age-band-from-years
  "Maps integer age in years to :child, :adolescent, :adult, or :elder."
  [age-years]
  (cond
    (< age-years 13) :child
    (<= age-years 17) :adolescent
    (<= age-years 59) :adult
    :else :elder))

(s/fdef item-equipped-by-player?
  :args (s/cat :world ::world :item-eid ::eid)
  :ret boolean?)

(defn- ^:pure item-equipped-by-player?
  "Returns true when item-eid exists, is not destroyed, and is equipped by the
  player either via :item/equipped? or :player/equipped."
  [world item-eid]
  (let [item (get-in world [:facts item-eid])
        player-eq (or (get-in world [:facts :player :player/equipped]) #{})]
    (boolean
      (and (map? item)
           (not= :destroyed (:entity/status item))
           (or (and (= :player (:item/holder item))
                    (true? (:item/equipped? item)))
               (and (contains? player-eq item-eid)
                    (or (nil? (:item/holder item))
                        (= :player (:item/holder item)))))))))

(s/fdef eval-condition
  :args (s/cat :world ::world :ctx ::eval-ctx :expr ::cond-expr)
  :ret boolean?)

(defn- ^:pure eval-condition
  "Recursively evaluates a declarative conditional effect expression."
  [world ctx expr]
  (let [[op & args] expr]
    (case op
      :all-of (boolean (every? #(eval-condition world ctx %) args))
      :any-of (boolean (some #(eval-condition world ctx %) args))
      :not (if (= 1 (count args))
             (not (eval-condition world ctx (first args)))
             false)
      :equipped (item-equipped-by-player? world (first args))
      :held (let [item (get-in world [:facts (first args)])]
              (boolean (and (map? item)
                            (not= :destroyed (:entity/status item))
                            (= :player (:item/holder item)))))
      :locale-tag (tag-matches? world (:loc-tags ctx) (first args) (:suppressed ctx))
      :time-of-day (= (first args) (get-in ctx [:clock :time-of-day]))
      :bodily-state (= (first args) (:bodily-state ctx))
      :arc-active (= :active (get-in world [:facts (first args) :arc/state]))
      false)))

(s/fdef extract-effect-grants
  :args (s/cat :eid ::eid :grants (s/nilable ::sheet))
  :ret (s/keys :req-un [::modifiers ::sensory-cues]))

(defn- ^:pure extract-effect-grants
  "Normalizes an effect's :effect/grants map into modifiers and sensory cues."
  [eid grants]
  (let [single-delta (or (:delta grants) (:dice-delta grants))
        raw-mods (cond
                   (vector? (:modifiers grants)) (:modifiers grants)
                   (and (:domain grants) (integer? single-delta))
                   [{:domain (:domain grants) :delta single-delta}]
                   :else [])
        mods (mapv (fn [m]
                     {:source (or (:source m) eid)
                      :domain (:domain m)
                      :delta (or (:delta m) (:dice-delta m) 0)})
                   raw-mods)
        raw-cues (cond
                   (vector? (:sensory-cues grants)) (:sensory-cues grants)
                   (string? (:sensory-cue grants)) [(:sensory-cue grants)]
                   (string? (:sensory grants)) [(:sensory grants)]
                   :else [])]
    {:modifiers mods
     :sensory-cues (vec (filter string? raw-cues))}))

(s/fdef evaluate-effect-cues-by-id
  :args (s/cat :world ::world)
  :ret (s/map-of ::eid ::sensory-cues))

(defn ^:pure evaluate-effect-cues-by-id
  "Returns a map of {effect-eid sensory-cues-vec} for every conditional effect
  currently active in world, enabling edge-triggered sensory narration while
  keeping mechanical modifiers permanently active."
  [world]
  (validate-world world)
  (let [facts (:facts world)
        effect-eids (reduce-kv (fn [acc eid attrs]
                                 (if (vector? (:effect/when attrs))
                                   (conj acc eid)
                                   acc))
                               []
                               facts)]
    (if (empty? effect-eids)
      {}
      (let [player (:player facts)
            loc (get facts (:player/location player))
            epoch-min (or (get-in facts [:world/clock :clock/epoch-min]) 0)
            ctx {:loc-tags (or (:locale/tags loc) #{})
                 :suppressed (or (:locale/suppressed-tags loc) #{})
                 :clock (derive-clock epoch-min)
                 :bodily-state (or (:player/bodily-state player) :steady)}]
        (reduce (fn [acc eid]
                  (let [attrs (get facts eid)]
                    (if (eval-condition world ctx (:effect/when attrs))
                      (let [{:keys [sensory-cues]} (extract-effect-grants eid (:effect/grants attrs))]
                        (if (seq sensory-cues)
                          (assoc acc eid sensory-cues)
                          acc))
                      acc)))
                {}
                effect-eids)))))

(s/fdef evaluate-effects
  :args (s/cat :world ::world)
  :ret ::effects-result)

(defn ^:pure evaluate-effects
  "Evaluates all registered conditional effects (:effect/when + :effect/grants)
  against current equipment, inventory, locale tags, clock, bodily state, and
  active arcs."
  [world]
  (validate-world world)
  (let [facts (:facts world)
        effect-eids (reduce-kv (fn [acc eid attrs]
                                 (if (vector? (:effect/when attrs))
                                   (conj acc eid)
                                   acc))
                               []
                               facts)]
    (if (empty? effect-eids)
      {:active-effects [] :modifiers [] :sensory-cues []}
      (let [player (:player facts)
            loc (get facts (:player/location player))
            epoch-min (or (get-in facts [:world/clock :clock/epoch-min]) 0)
            ctx {:loc-tags (or (:locale/tags loc) #{})
                 :suppressed (or (:locale/suppressed-tags loc) #{})
                 :clock (derive-clock epoch-min)
                 :bodily-state (or (:player/bodily-state player) :steady)}
            ordered (if (> (count effect-eids) 1)
                      (sort-by eid-sort-key effect-eids)
                      effect-eids)]
        (reduce (fn [acc eid]
                  (let [attrs (get facts eid)]
                    (if (eval-condition world ctx (:effect/when attrs))
                      (let [{:keys [modifiers sensory-cues]}
                            (extract-effect-grants eid (:effect/grants attrs))]
                        (-> acc
                            (update :active-effects conj eid)
                            (update :modifiers into modifiers)
                            (update :sensory-cues into sensory-cues)))
                      acc)))
                {:active-effects [] :modifiers [] :sensory-cues []}
                ordered)))))

(s/fdef find-due-commitments
  :args (s/cat :world ::world :epoch-min ::epoch-min)
  :ret ::due-commitments)

(defn- ^:pure find-due-commitments
  "Finds all open commitments whose :commitment/due-epoch-min is at or before
  epoch-min, ordered deterministically."
  [world epoch-min]
  (let [matches (reduce-kv
                  (fn [acc eid attrs]
                    (if (and (= :open (:commitment/status attrs))
                             (integer? (:commitment/due-epoch-min attrs))
                             (>= epoch-min (:commitment/due-epoch-min attrs)))
                      (conj acc [eid attrs])
                      acc))
                  []
                  (:facts world))]
    (if (empty? matches)
      []
      (let [ordered (if (> (count matches) 1)
                      (sort-by (fn [[eid attrs]]
                                 [(:commitment/due-epoch-min attrs) (eid-sort-key eid)])
                               matches)
                      matches)]
        (mapv (fn [[eid attrs]]
                {:id eid
                 :summary (or (:commitment/summary attrs)
                              (if (keyword? eid) (name eid) (pr-str eid)))
                 :due-epoch-min (:commitment/due-epoch-min attrs)
                 :overdue-min (- epoch-min (:commitment/due-epoch-min attrs))})
              ordered)))))

(s/fdef item-entity?
  :args (s/cat :eid ::eid :attrs map?)
  :ret boolean?)

(defn ^:pure item-entity?
  "Returns true when [eid attrs] represents an inanimate item rather than a
  living actor, preventing room items or :item/descriptor facts from ever
  being projected as living people in :present or NPC frictions."
  [eid attrs]
  (boolean
    (or (and (keyword? eid) (= "item" (namespace eid)))
        (contains? attrs :item/holder)
        (contains? attrs :item/spec)
        (contains? attrs :item/descriptor)
        (contains? attrs :item/equipped?))))

(s/fdef detect-npc-frictions
  :args (s/cat :world ::world :loc-eid ::eid)
  :ret ::npc-frictions)

(defn- ^:pure detect-npc-frictions
  "Detects both baseline priority collisions and open LLM-asserted dynamic
  NPC frictions ([:friction npc] :friction/reason ...) for present living NPCs."
  [world loc-eid]
  (let [facts (:facts world)
        intent (get-in facts [:player :player/intent])
        conflicting (get priority-collisions intent #{})
        present-npcs (->> facts
                          (filter (fn [[eid attrs]]
                                    (and (not= eid :player)
                                         (not (item-entity? eid attrs))
                                         (= loc-eid (:entity/location attrs))
                                         (not= :dead (:entity/status attrs))
                                         (not= :destroyed (:entity/status attrs)))))
                          (sort-by (fn [[eid _]] (eid-sort-key eid))))
        baseline (if (empty? conflicting)
                   []
                   (mapcat (fn [[eid attrs]]
                             (let [prios (cond
                                           (set? (:npc/priorities attrs)) (:npc/priorities attrs)
                                           (keyword? (:npc/priority attrs)) #{(:npc/priority attrs)}
                                           :else #{})]
                               (for [p (sort (cset/intersection prios conflicting))]
                                 {:npc eid
                                  :priority p
                                  :player-intent intent
                                  :reason (str "Collision between player intent "
                                               (name intent)
                                               " and NPC priority "
                                               (name p))})))
                           present-npcs))
        dynamic (keep (fn [[eid _]]
                        (let [fmap (get facts [:friction eid])
                              reason (:friction/reason fmap)]
                          (when (and (string? reason) (not (string/blank? reason)))
                            {:npc eid
                             :priority (or (:friction/priority fmap) :open-friction)
                             :player-intent (or (:friction/intent fmap) intent :open)
                             :reason reason})))
                      present-npcs)]
    (vec (concat baseline dynamic))))

(s/fdef sync-derived-age-facts
  :args (s/cat :world ::world :age-years ::age-years :age-band ::age-band)
  :ret ::world)

(defn- ^:pure sync-derived-age-facts
  "Idempotently synchronizes derived player age facts via assert-fact only when
  values change."
  [world age-years age-band]
  (let [w1 (if (not= age-years (get-in world [:facts :player :entity/age-years]))
             (assert-fact world :player :entity/age-years age-years)
             world)]
    (if (not= age-band (get-in w1 [:facts :player :player/age-band]))
      (assert-fact w1 :player :player/age-band age-band)
      w1)))

(s/fdef fire-rules
  :args (s/cat :world ::world)
  :ret ::rules-result)

(defn ^:pure fire-rules
  "Runs deterministic rule propagation for clock, player age, active effects,
  due commitments, locale staleness, NPC frictions, witness triggers, and
  asymmetric stakes."
  [world]
  (validate-world world)
  (let [epoch-min (or (get-in world [:facts :world/clock :clock/epoch-min]) 0)
        clock (derive-clock epoch-min)
        birth (or (get-in world [:facts :player :player/birth-epoch-min]) epoch-min)
        age-years (max 0 (quot (-' epoch-min birth) minutes-per-year))
        age-band (age-band-from-years age-years)
        world' (sync-derived-age-facts world age-years age-band)
        effects (evaluate-effects world')
        loc-eid (get-in world' [:facts :player :player/location])
        loc (get-in world' [:facts loc-eid])
        last-vis (:locale/last-visited-min loc)
        threshold (or (:locale/stale-threshold-min loc) default-stale-threshold-min)
        stale-delta (if (integer? last-vis) (max 0 (- epoch-min last-vis)) 0)
        stale? (boolean (and (true? (:locale/materialized? loc))
                             (integer? last-vis)
                             (>= stale-delta threshold)))
        sig-scale (get-in world' [:facts :player :algebra/sig :scale])
        action-counts (or (get-in world' [:facts :world/meta :world/action-counts]) {})]
    {:world world'
     :derived {:clock clock
               :age-years age-years
               :age-band age-band
               :active-effects (:active-effects effects)
               :due-commitments (find-due-commitments world' epoch-min)
               :stale-locale? stale?
               :stale-delta-min stale-delta
               :npc-frictions (detect-npc-frictions world' loc-eid)
               :witness-trigger? (boolean (some #(>= % 3) (vals action-counts)))
               :asymmetric-stakes? (boolean (and (finite-number? sig-scale)
                                                 (>= (double sig-scale) 7.0)))}}))

(s/fdef guard-bodily-and-time
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure guard-bodily-and-time
  "Validates amnesia lock, non-negative time deltas, and bodily movement guards."
  [world delta]
  (let [player (get-in world [:facts :player])]
    (cond-> []
      (and (contains? delta :amnesia-locked?) (not (true? (:amnesia-locked? delta))))
      (conj {:kind :amnesia-invariant-violation
             :reason "Player amnesia lock cannot be disabled"})

      (and (contains? delta :dt-minutes)
           (or (not (integer? (:dt-minutes delta))) (neg? (:dt-minutes delta))))
      (conj {:kind :invalid-time-delta
             :reason "Time delta must be a non-negative integer"})

      (and (contains? delta :advance-to-time-of-day)
           (some? (:advance-to-time-of-day delta))
           (not (contains? time-of-day-targets (:advance-to-time-of-day delta))))
      (conj {:kind :invalid-time-of-day
             :reason "advance-to-time-of-day must be one of :dawn :morning :noon :afternoon :dusk :evening :night"})

      (and (:move-to delta)
           (not (true? (:effort-resolved? delta)))
           (or (= :fever-bound (:player/bodily-state player))
               (= :lying (:player/posture player))))
      (conj {:kind :bodily-movement-blocked
             :reason "Cannot move while fever-bound or lying without resolved effort"}))))

(s/fdef guard-actors-and-targets
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure guard-actors-and-targets
  "Validates liveness, destruction permanence, and arrival rules on actors and
  interaction targets."
  [world delta]
  (let [loc (get-in world [:facts :player :player/location])
        actor (:actor delta)
        actor-st (when actor (get-in world [:facts actor :entity/status]))
        target (:interact-with delta)
        t-map (when target (get-in world [:facts target]))
        t-st (:entity/status t-map)]
    (cond-> []
      (= :dead actor-st)
      (conj {:kind :dead-actor-blocked :reason "Dead actors cannot perform actions"})

      (= :destroyed actor-st)
      (conj {:kind :destroyed-entity-blocked :reason "Destroyed entities cannot perform actions"})

      (= :dead t-st)
      (conj {:kind :dead-actor-blocked :reason "Cannot interact with a dead NPC"})

      (= :destroyed t-st)
      (conj {:kind :destroyed-entity-blocked :reason "Cannot interact with a destroyed entity"})

      (and (map? t-map)
           (not (true? (:arrival? delta)))
           (or (= :inactive (:npc/state t-map))
               (and (:entity/location t-map) (not= loc (:entity/location t-map)))))
      (conj {:kind :inactive-npc-blocked
             :reason "Cannot interact with an inactive or absent NPC without arrival"}))))

(s/fdef guard-companions
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure guard-companions
  "Validates companion continuity rules whenever companions are dropped or
  cannot travel during locale movement."
  [world delta]
  (if-not (or (:move-to delta) (:drop-companion delta) (:leave-companions delta))
    []
    (let [loc (get-in world [:facts :player :player/location])
          present-comps (reduce-kv
                          (fn [acc eid attrs]
                            (if (and (= :present (:companion/status attrs))
                                     (= loc (:entity/location attrs))
                                     (not= :dead (:entity/status attrs)))
                              (assoc acc eid attrs)
                              acc))
                          {}
                          (:facts world))
          dropped (cond
                    (keyword? (:drop-companion delta)) #{(:drop-companion delta)}
                    (coll? (:drop-companion delta)) (set (:drop-companion delta))
                    (coll? (:leave-companions delta)) (set (:leave-companions delta))
                    :else #{})
          pinned-present (some #(true? (:companion/cannot-travel? %)) (vals present-comps))
          sep? (true? (:separate-companion? delta))]
      (cond-> []
        (and (seq dropped) (some #(contains? present-comps %) dropped) (not sep?))
        (conj {:kind :companion-separation-required
               :reason "Dropping a present companion requires explicit separation"})

        (and (:move-to delta) pinned-present (not sep?))
        (conj {:kind :companion-separation-required
               :reason "Leaving an immobile present companion requires explicit separation"})))))

(s/fdef guard-ownership-and-wealth
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure guard-ownership-and-wealth
  "Validates single-owner item conservation, item destruction permanence, and
  non-negative wealth."
  [world delta]
  (let [v1 (if-let [{:keys [item from to]} (:transfer-item delta)]
             (let [it (get-in world [:facts item])
                   to-st (get-in world [:facts to :entity/status])]
               (cond
                 (nil? it) [{:kind :item-not-found :reason "Transfer item does not exist"}]
                 (= :destroyed (:entity/status it))
                 [{:kind :destroyed-item-blocked :reason "Cannot transfer a destroyed item"}]
                 (not= from (:item/holder it))
                 [{:kind :ownership-violation :reason "Source entity does not hold the item"}]
                 (or (= :dead to-st) (= :destroyed to-st))
                 [{:kind :invalid-recipient :reason "Cannot transfer item to a dead or destroyed entity"}]
                 :else []))
             [])
        v2 (if-let [item (:wield-item delta)]
             (let [it (get-in world [:facts item])]
               (cond
                 (nil? it) (conj v1 {:kind :item-not-found :reason "Wielded item does not exist"})
                 (= :destroyed (:entity/status it))
                 (conj v1 {:kind :destroyed-item-blocked :reason "Cannot wield a destroyed item"})
                 (not= :player (:item/holder it))
                 (conj v1 {:kind :ownership-violation :reason "Player does not hold the wielded item"})
                 :else v1))
             v1)]
    (if (or (contains? delta :wealth-delta) (contains? delta :ledger/wealth))
      (let [cur (or (get-in world [:facts :player :ledger/wealth]) 0)
            nw (if (contains? delta :ledger/wealth)
                 (:ledger/wealth delta)
                 (+' cur (:wealth-delta delta)))]
        (if (or (not (integer? nw)) (neg? nw))
          (conj v2 {:kind :negative-wealth-blocked
                    :reason "Ledger wealth cannot become negative"})
          v2))
      v2)))

(s/fdef guard-focus-and-inputs
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure guard-focus-and-inputs
  "Validates anti-hijack foreground focus locks, beat publicity enums, and
  finite relationship delta values."
  [world delta]
  (let [ext (:external-event delta)
        arc (:arc ext)
        arc-st (when arc (get-in world [:facts arc :arc/state]))
        focus (get-in world [:facts :player :player/foreground-focus])
        beat (:record-beat delta)
        pub (when beat (or (:publicity beat) :local))
        rd (:rel-delta delta)
        entries (when rd (if (map? rd) [rd] rd))]
    (cond-> []
      (and ext
           (= :dormant arc-st)
           (not (true? (:public-exposure-triggered? ext)))
           (some? focus)
           (not= focus arc))
      (conj {:kind :dormant-arc-hijack
             :reason "Dormant arc cannot hijack active foreground focus without public exposure"})

      (and beat (not (contains? valid-publicities pub)))
      (conj {:kind :invalid-beat-publicity
             :reason "Beat publicity must be :secret, :local, :regional, or :realm"})

      (and rd
           (not (and (sequential? entries)
                     (every? #(and (map? %)
                                   (valid-eid? (or (:target %) (:npc %)))
                                   (finite-number? (:delta %)))
                             entries))))
      (conj {:kind :invalid-rel-delta
             :reason "Relationship delta entries must specify target and finite delta"}))))

(s/fdef collect-violations
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::violations)

(defn- ^:pure collect-violations
  "Aggregates all pre-commit transition guard violations without mutating world."
  [world delta]
  (-> []
      (into (guard-bodily-and-time world delta))
      (into (guard-actors-and-targets world delta))
      (into (guard-companions world delta))
      (into (guard-ownership-and-wealth world delta))
      (into (guard-focus-and-inputs world delta))))

(s/fdef wealth-tier-for
  :args (s/cat :wealth nat-int?)
  :ret keyword?)

(defn- ^:pure wealth-tier-for
  "Derives the canonical ledger wealth tier keyword from non-negative wealth."
  [wealth]
  (cond
    (zero? wealth) :destitute
    (< wealth 100) :modest
    (< wealth 1000) :comfortable
    :else :affluent))

(s/fdef apply-movement
  :args (s/cat :world ::world :delta ::transition-delta :epoch-min ::epoch-min)
  :ret ::world)

(defn- ^:pure apply-movement
  "Applies locale movement, updates departed locale visit metadata, and either
  brings present companions along or separates explicitly dropped companions."
  [world delta epoch-min]
  (if-not (or (:move-to delta) (:drop-companion delta) (:leave-companions delta))
    world
    (let [old-loc (get-in world [:facts :player :player/location])
          dropped (cond
                    (keyword? (:drop-companion delta)) #{(:drop-companion delta)}
                    (coll? (:drop-companion delta)) (set (:drop-companion delta))
                    (coll? (:leave-companions delta)) (set (:leave-companions delta))
                    :else #{})
          w1 (if (empty? dropped)
               world
               (reduce (fn [w cid] (assert-fact w cid :companion/status :separated))
                       world
                       (sort-by eid-sort-key dropped)))]
      (if-let [dest (:move-to delta)]
        (let [present-comps (reduce-kv
                              (fn [acc eid attrs]
                                (if (and (not= eid :player)
                                         (= :present (:companion/status attrs))
                                         (= old-loc (:entity/location attrs))
                                         (not= :dead (:entity/status attrs)))
                                  (conj acc eid)
                                  acc))
                              []
                              (:facts w1))
              ordered-comps (if (> (count present-comps) 1)
                              (sort-by eid-sort-key present-comps)
                              present-comps)
              w2 (-> w1
                     (assert-fact old-loc :locale/last-visited-min epoch-min)
                     (assert-fact old-loc :locale/materialized? true)
                     (assert-fact :player :player/location dest))]
          (reduce (fn [w cid]
                    (if (true? (get-in w [:facts cid :companion/cannot-travel?]))
                      (assert-fact w cid :companion/status :separated)
                      (assert-fact w cid :entity/location dest)))
                  w2
                  ordered-comps))
        w1))))

(s/fdef apply-item-and-wealth
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::world)

(defn- ^:pure apply-item-and-wealth
  "Applies item creation, transfers, wielding, entity destruction, and wealth updates."
  [world delta]
  (let [w0 (if-let [created (:create-item delta)]
             (let [entries (if (map? created) [created] created)]
               (reduce
                 (fn [acc entry]
                   (let [iid (or (:id entry) (:item entry))
                         desc (or (:descriptor entry) (:label entry)
                                  (when (keyword? iid) (name iid)))
                         holder (or (:holder entry) :player)]
                     (if (and (valid-eid? iid) (string? desc) (not (string/blank? desc)))
                       (cond-> (-> acc
                                   (assert-fact iid :entity/descriptor (string/trim desc))
                                   (assert-fact iid :entity/status :alive)
                                   (assert-fact iid :item/holder holder))
                         (and (= holder :player) (true? (:equip? entry)))
                         (assert-fact iid :item/equipped? true)
                         (and (not= holder :player)
                              (true? (get-in acc [:facts holder :locale/materialized?])))
                         (assert-fact iid :entity/location holder))
                       acc)))
                 world
                 entries))
             world)
        w1 (if-let [{:keys [item to equip?]} (:transfer-item delta)]
             (let [wa (assert-fact w0 item :item/holder to)]
               (cond
                 (some? equip?) (assert-fact wa item :item/equipped? (boolean equip?))
                 (not= to :player) (assert-fact wa item :item/equipped? false)
                 :else wa))
             w0)
        w2 (if-let [item (:wield-item delta)]
             (assert-fact w1 item :item/equipped? true)
             w1)
        w3 (if-let [eid (:destroy-entity delta)]
             (let [wa (assert-fact w2 eid :entity/status :destroyed)]
               (if (true? (get-in wa [:facts eid :item/equipped?]))
                 (assert-fact wa eid :item/equipped? false)
                 wa))
             w2)]
    (if (or (contains? delta :wealth-delta) (contains? delta :ledger/wealth))
      (let [cur (or (get-in w3 [:facts :player :ledger/wealth]) 0)
            nw (if (contains? delta :ledger/wealth)
                 (:ledger/wealth delta)
                 (+' cur (:wealth-delta delta)))]
        (-> w3
            (assert-fact :player :ledger/wealth nw)
            (assert-fact :player :ledger/wealth-tier (wealth-tier-for nw))))
      w3)))

(s/fdef apply-rel-deltas
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::world)

(defn- ^:pure apply-rel-deltas
  "Applies relationship strength adjustments with single-turn clamping to
  [-0.35, 0.35] and total strength hysteresis clamped to [-1.0, 1.0]."
  [world delta]
  (if-let [rd (:rel-delta delta)]
    (let [entries (if (map? rd) [rd] rd)]
      (reduce (fn [w {:keys [target npc delta]}]
                (let [tgt (or target npc)
                      clamped-d (max (- max-rel-turn-delta)
                                     (min max-rel-turn-delta (double delta)))
                      rel-eid [:rel :player tgt]
                      cur (double (or (get-in w [:facts rel-eid :rel/strength]) 0.0))
                      next-val (max -1.0 (min 1.0 (+ cur clamped-d)))]
                  (-> w
                      (assert-fact rel-eid :rel/strength next-val)
                      (assert-fact rel-eid :rel/last-delta clamped-d))))
              world
              entries))
    world))

(s/fdef apply-beat-record
  :args (s/cat :world ::world :beat (s/nilable ::sheet) :epoch-min ::epoch-min :turn ::turn)
  :ret ::world)

(defn- ^:pure apply-beat-record
  "Records a narrative beat entity with witnesses and publicity, stamping
  witness knowledge for each witnessing entity."
  [world beat epoch-min turn]
  (if-not (map? beat)
    world
    (let [next-bseq (inc (or (get-in world [:facts :world/meta :world/beat-seq]) 0))
          bid (or (:id beat) (keyword "beat" (str "b" next-bseq)))
          publicity (or (:publicity beat) :local)
          witnesses (into #{} (or (:witnesses beat) #{:player}))
          entities (vec (or (:entities beat) []))
          w1 (-> world
                 (assert-fact :world/meta :world/beat-seq next-bseq)
                 (assert-fact bid :beat/summary (or (:summary beat) ""))
                 (assert-fact bid :beat/entities entities)
                 (assert-fact bid :beat/witnesses witnesses)
                 (assert-fact bid :beat/publicity publicity)
                 (assert-fact bid :beat/epoch-min epoch-min)
                 (assert-fact bid :beat/turn turn)
                 (assert-fact bid :beat/seq next-bseq))
          w2 (if-let [arc (:arc beat)]
               (assert-fact w1 bid :beat/arc arc)
               w1)]
      (reduce (fn [w weid]
                (-> w
                    (assert-fact [:knows-beat weid bid] :knowledge/heard? true)
                    (assert-fact [:knows-beat weid bid] :knowledge/source :witnessed)))
              w2
              (sort-by eid-sort-key witnesses)))))

(s/fdef connected-peers
  :args (s/cat :world ::world :eid ::eid)
  :ret (s/coll-of ::eid :kind vector?))

(defn- ^:pure connected-peers
  "Returns deterministically sorted living entities connected to eid via social
  edges or shared faction membership."
  [world eid]
  (let [facts (:facts world)
        faction (get-in facts [eid :entity/faction])
        peers (reduce-kv
                (fn [acc k attrs]
                  (cond
                    (and (vector? k)
                         (= :edge (first k))
                         (= 3 (count k))
                         (true? (:edge/connected? attrs)))
                    (let [[_ a b] k]
                      (cond
                        (= a eid) (conj acc b)
                        (= b eid) (conj acc a)
                        :else acc))

                    (and (some? faction)
                         (not= k eid)
                         (= faction (:entity/faction attrs)))
                    (conj acc k)

                    :else acc))
                #{}
                facts)]
    (->> peers
         (filter (fn [peer]
                   (let [st (get-in facts [peer :entity/status])]
                     (and (not= :dead st) (not= :destroyed st)))))
         (sort-by eid-sort-key)
         vec)))

(s/fdef propagate-rumors
  :args (s/cat :world ::world :epoch-min ::epoch-min)
  :ret ::world)

(defn- ^:pure propagate-rumors
  "Propagates non-secret beats across connected social and faction peers once
  elapsed time exceeds the publicity delay threshold. Secret beats never spread."
  [world epoch-min]
  (if (zero? (or (get-in world [:facts :world/meta :world/beat-seq]) 0))
    world
    (let [spreadable (reduce-kv
                       (fn [acc bid attrs]
                         (let [pub (:beat/publicity attrs)
                               bmin (:beat/epoch-min attrs)]
                           (if (and (integer? bmin)
                                    (or (and (= :local pub) (>= (- epoch-min bmin) 60))
                                        (and (= :regional pub) (>= (- epoch-min bmin) 30))
                                        (and (= :realm pub) (>= (- epoch-min bmin) 15))))
                             (conj acc bid)
                             acc)))
                       []
                       (:facts world))]
      (if (empty? spreadable)
        world
        (reduce
          (fn [w bid]
            (let [knowers (reduce-kv
                            (fn [acc k attrs]
                              (if (and (vector? k)
                                       (= :knows-beat (first k))
                                       (= bid (nth k 2 nil))
                                       (true? (:knowledge/heard? attrs)))
                                (conj acc (second k))
                                acc))
                            []
                            (:facts w))
                  new-peers (->> knowers
                                 (mapcat #(connected-peers w %))
                                 distinct
                                 (remove #(true? (get-in w [:facts [:knows-beat % bid] :knowledge/heard?])))
                                 (sort-by eid-sort-key))]
              (reduce (fn [acc peer]
                        (-> acc
                            (assert-fact [:knows-beat peer bid] :knowledge/heard? true)
                            (assert-fact [:knows-beat peer bid] :knowledge/source :rumor)))
                      w
                      new-peers)))
          world
          (sort-by eid-sort-key spreadable))))))

(s/fdef apply-player-and-locale-deltas
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::world)

(defn- ^:pure apply-player-and-locale-deltas
  "Applies posture, bodily state, intent, zone, play scale, NPC introductions,
  foreground focus, and locale tag suppression updates."
  [world delta]
  (let [w1 (cond-> world
             (:posture delta) (assert-fact :player :player/posture (:posture delta))
             (:bodily-state delta) (assert-fact :player :player/bodily-state (:bodily-state delta))
             (:intent delta) (assert-fact :player :player/intent (:intent delta))
             (:zone delta) (assert-fact :player :player/zone (:zone delta))
             (:play/scale delta) (assert-fact :world/meta :world/play-scale (:play/scale delta)))
        player-loc (get-in w1 [:facts :player :player/location])
        play-scale (or (:play/scale delta) (get-in w1 [:facts :world/meta :world/play-scale]) :intimate)
        [w1b explicitly-moved]
        (let [[w-moved moved1]
              (if-let [mn (:move-npcs delta)]
                (let [entries (if (or (map? mn) (keyword? mn)) [mn] mn)]
                  (reduce (fn [[acc moved] entry]
                            (let [nid (if (map? entry) (or (:npc entry) (:id entry)) entry)
                                  raw-dest (if (map? entry) (or (:to entry) (:location entry) player-loc) player-loc)
                                  dest (if (= :offscreen raw-dest) :loc/offscreen raw-dest)
                                  attrs (get-in acc [:facts nid])
                                  st (:entity/status attrs)
                                  comp-st (:companion/status attrs)]
                              (if (and (valid-eid? nid) (not= nid :player) (some? dest)
                                       (not= :dead st) (not= :destroyed st))
                                [(cond-> (assert-fact acc nid :entity/location dest)
                                   (nil? st) (assert-fact nid :entity/status :alive)
                                   (and (= :loc/offscreen dest) (= :present comp-st))
                                   (assert-fact nid :companion/status :away)
                                   (and (= player-loc dest) (= :away comp-st))
                                   (assert-fact nid :companion/status :present)
                                   (and (= player-loc dest) (some? (:npc/away-note attrs)))
                                   (retract-fact nid :npc/away-note))
                                 (conj moved nid)]
                                [acc moved])))
                          [w1 #{}]
                          entries))
                [w1 #{}])]
          (if-let [dep (:depart-npcs delta)]
            (let [entries (if (or (map? dep) (keyword? dep)) [dep] dep)]
              (reduce (fn [[acc moved] entry]
                        (let [nid (if (map? entry) (or (:npc entry) (:id entry)) entry)
                              note (when (map? entry) (or (:destination entry) (:note entry) (:reason entry)))
                              attrs (get-in acc [:facts nid])
                              st (:entity/status attrs)
                              comp-st (:companion/status attrs)]
                          (if (and (valid-eid? nid) (not= nid :player)
                                   (not= :dead st) (not= :destroyed st))
                            [(cond-> (assert-fact acc nid :entity/location :loc/offscreen)
                               (nil? st) (assert-fact nid :entity/status :alive)
                               (= :present comp-st) (assert-fact nid :companion/status :away)
                               (and (string? note) (not (string/blank? note)))
                               (assert-fact nid :npc/away-note (string/trim note)))
                             (conj moved nid)]
                            [acc moved])))
                      [w-moved moved1]
                      entries))
            [w-moved moved1]))
        w2 (if-let [raw-npcs (seq (:introduce-npcs delta))]
             (let [entries (->> raw-npcs
                                (keep (fn [entry]
                                        (cond
                                          (valid-eid? entry) {:npc entry :as nil}
                                          (and (map? entry) (valid-eid? (or (:npc entry) (:id entry))))
                                          (let [raw-as (or (:as entry) (:name entry))]
                                            {:npc (or (:npc entry) (:id entry))
                                             :as (when (and (string? raw-as) (not (string/blank? raw-as)))
                                                   (string/trim raw-as))})
                                          :else nil)))
                                (sort-by #(eid-sort-key (:npc %))))]
               (reduce (fn [w {:keys [npc as]}]
                         (let [attrs (get-in w [:facts npc])
                               st (:entity/status attrs)
                               canonical (:entity/name attrs)
                               aliases (set (or (:entity/aliases attrs) #{}))
                               w-k (cond-> (assert-fact w [:knows :player npc] :knowledge/name-known? true)
                                     (string? as) (assert-fact [:knows :player npc] :knowledge/known-as as)
                                     (and (string? as) (not= as canonical) (not (contains? aliases as)))
                                     (assert-fact npc :entity/aliases (conj aliases as)))]
                           (if (and (some? player-loc)
                                    (not= npc :player)
                                    (not (contains? explicitly-moved npc))
                                    (nil? (:entity/location attrs))
                                    (not= :dead st)
                                    (not= :destroyed st))
                             (cond-> (assert-fact w-k npc :entity/location player-loc)
                               (nil? st) (assert-fact npc :entity/status :alive))
                             w-k)))
                       w1b
                       entries))
             w1b)
        w2b (let [wits (get-in delta [:record-beat :witnesses])]
              (if (and (some? player-loc)
                       (coll? wits)
                       (some #(= :player %) wits)
                       (not (contains? #{:regional :realm} play-scale)))
                (reduce (fn [w weid]
                          (let [attrs (get-in w [:facts weid])
                                st (:entity/status attrs)]
                            (if (and (valid-eid? weid)
                                     (not= weid :player)
                                     (map? attrs)
                                     (not (item-entity? weid attrs))
                                     (not (contains? explicitly-moved weid))
                                     (not= :dead st)
                                     (not= :destroyed st)
                                     (not= player-loc (:entity/location attrs)))
                              (assert-fact w weid :entity/location player-loc)
                              w)))
                        w2
                        (sort-by eid-sort-key wits))
                w2))
        w3 (if (contains? delta :set-focus)
             (if-let [focus (:set-focus delta)]
               (let [prev-focus (get-in w2b [:facts :player :player/foreground-focus])
                     w-prev (if (and (keyword? prev-focus)
                                     (not= prev-focus focus)
                                     (not= :dormant (get-in w2b [:facts prev-focus :arc/state])))
                              (assert-fact w2b prev-focus :arc/state :active)
                              w2b)
                     w-new (if (and (keyword? focus)
                                    (not= :dormant (get-in w-prev [:facts focus :arc/state])))
                             (let [cur-mom (long (or (get-in w-prev [:facts focus :arc/momentum]) 0))]
                               (-> w-prev
                                   (assert-fact focus :arc/state :active)
                                   (assert-fact focus :arc/momentum (inc cur-mom))))
                             w-prev)]
                 (assert-fact w-new :player :player/foreground-focus focus))
               (retract-fact w2b :player :player/foreground-focus))
             w2b)
        w3b (if-let [st (:set-station delta)]
              (cond
                (keyword? st) (assert-fact w3 :player :player/station st)
                (and (string? st) (not (string/blank? st)))
                (assert-fact w3 :player :player/background (string/trim st))
                (map? st)
                (cond-> w3
                  (keyword? (:rank st)) (assert-fact :player :player/station (:rank st))
                  (keyword? (:station st)) (assert-fact :player :player/station (:station st))
                  (and (string? (:background st)) (not (string/blank? (:background st))))
                  (assert-fact :player :player/background (string/trim (:background st)))
                  (and (string? (:label st)) (not (string/blank? (:label st))))
                  (assert-fact :player :player/background (string/trim (:label st))))
                :else w3)
              w3)
        w3c (if-let [prom (:promote-companion delta)]
              (let [cids (if (coll? prom) prom [prom])
                    ploc (get-in w3b [:facts :player :player/location])]
                (reduce (fn [acc cid]
                          (if (valid-eid? cid)
                            (let [cur (get-in acc [:facts cid])]
                              (cond-> (assert-fact acc cid :companion/status :present)
                                (nil? (:entity/status cur)) (assert-fact cid :entity/status :alive)
                                (and (some? ploc) (nil? (:entity/location cur)))
                                (assert-fact cid :entity/location ploc)))
                            acc))
                        w3b
                        cids))
              w3b)
        w3d (if-let [raw-pname (or (:set-player-name delta) (:set-name delta))]
              (if (and (string? raw-pname) (not (string/blank? raw-pname)))
                (let [clean-name (string/trim raw-pname)
                      cur-known (set (or (get-in w3c [:facts :player :player/known-self]) #{}))]
                  (-> w3c
                      (assert-fact :player :identity/name clean-name)
                      (assert-fact :player :player/known-self (conj cur-known :name))))
                w3c)
              w3c)
        w3e (if-let [ul (:update-locale delta)]
              (let [entries (if (map? ul) [ul] ul)
                    cur-loc (get-in w3d [:facts :player :player/location])]
                (reduce (fn [acc entry]
                          (let [loc (or (:locale entry) (:id entry) cur-loc)
                                desc (:descriptor entry)
                                anchors (:anchors entry)]
                            (if (and (map? entry) (valid-eid? loc))
                              (cond-> acc
                                (and (string? desc) (not (string/blank? desc)))
                                (assert-fact loc :entity/descriptor (string/trim desc))
                                (and (coll? anchors) (every? string? anchors))
                                (assert-fact loc :locale/anchors (vec anchors)))
                              acc)))
                        w3d
                        entries))
              w3d)
        w4 (if-let [sup (:suppress-locale-tag delta)]
             (let [loc (if (map? sup) (:locale sup) (get-in w3e [:facts :player :player/location]))
                   tag (qualify-tag (if (map? sup) (:tag sup) sup))
                   cur (or (get-in w3e [:facts loc :locale/suppressed-tags]) #{})]
               (assert-fact w3e loc :locale/suppressed-tags (conj cur tag)))
             w3e)
        w5 (if-let [fric (:npc-friction delta)]
             (let [entries (if (map? fric) [fric] fric)]
               (reduce (fn [acc {:keys [npc reason priority intent]}]
                         (if (and (valid-eid? npc) (string? reason) (not (string/blank? reason)))
                           (cond-> (assert-fact acc [:friction npc] :friction/reason reason)
                             (keyword? priority) (assert-fact [:friction npc] :friction/priority priority)
                             (keyword? intent) (assert-fact [:friction npc] :friction/intent intent))
                           acc))
                       w4
                       entries))
             w4)
        w6 (if-let [clr (:clear-npc-friction delta)]
             (let [npcs (if (coll? clr) clr [clr])]
               (reduce (fn [acc npc]
                         (if (valid-eid? npc)
                           (retract-fact acc [:friction npc] :friction/reason)
                           acc))
                       w5
                       npcs))
             w5)
        w7 (if (true? (:discover-fever? delta))
             (let [w-disc (assert-fact w6 :player :dream/fever-discovered? true)]
               (if (true? (get-in w-disc [:facts :player :dream/beat-fever?]))
                 (assert-fact w-disc :player :player/fever-survivor-belief true)
                 w-disc))
             w6)
        w8 (if-let [nr (:npc-routine delta)]
             (let [entries (if (map? nr) [nr] nr)]
               (reduce (fn [acc {:keys [npc schedule]}]
                         (if (and (valid-eid? npc) (map? schedule) (seq schedule))
                           (assert-fact acc npc :npc/routine schedule)
                           acc))
                       w7
                       entries))
             w7)
        w9 (if-let [na (:npc-agenda delta)]
             (let [entries (if (map? na) [na] na)]
               (reduce (fn [acc {:keys [npc goal due-epoch-min status]}]
                         (if (and (valid-eid? npc) (string? goal) (not (string/blank? goal)))
                           (let [agenda-map (cond-> {:goal (string/trim goal)
                                                     :status (or status :active)}
                                              (integer? due-epoch-min) (assoc :due-epoch-min due-epoch-min))]
                             (assert-fact acc npc :npc/agenda agenda-map))
                           acc))
                       w8
                       entries))
             w8)
        w10 (if (contains? delta :exchange)
              (let [ex (:exchange delta)]
                (if (or (nil? ex) (= :resolved (:status ex)))
                  (let [w-clr (if (some? (get-in w9 [:facts :world/exchange :exchange/active]))
                                (retract-fact w9 :world/exchange :exchange/active)
                                w9)]
                    (if (and (map? ex) (string? (:outcome ex)) (not (string/blank? (:outcome ex))))
                      (assert-fact w-clr :world/exchange :exchange/last-resolved (string/trim (:outcome ex)))
                      w-clr))
                  (let [prev (or (get-in w9 [:facts :world/exchange :exchange/active]) {})
                        raw-mom (or (:momentum ex) (:momentum prev) 0)
                        mom (if (number? raw-mom) (max -3 (min 3 (long (Math/round (double raw-mom))))) 0)
                        merged (cond-> (assoc prev
                                              :kind (or (:kind ex) (:kind prev) :clash)
                                              :momentum mom
                                              :beat (inc (long (or (:beat prev) 0)))
                                              :status :active)
                                 (some? (:id ex)) (assoc :id (:id ex))
                                 (some? (:opponent ex)) (assoc :opponent (:opponent ex))
                                 (coll? (:leverage ex)) (assoc :leverage (vec (take 6 (filter string? (:leverage ex)))))
                                 (and (string? (:stakes ex)) (not (string/blank? (:stakes ex))))
                                 (assoc :stakes (string/trim (:stakes ex)))
                                 (and (string? (:position ex)) (not (string/blank? (:position ex))))
                                 (assoc :position (string/trim (:position ex)))
                                 (and (string? (:opponent-tell ex)) (not (string/blank? (:opponent-tell ex))))
                                 (assoc :opponent-tell (string/trim (:opponent-tell ex)))
                                 (and (string? (:opening ex)) (not (string/blank? (:opening ex))))
                                 (assoc :opening (string/trim (:opening ex)))
                                 (and (string? (:audience-lean ex)) (not (string/blank? (:audience-lean ex))))
                                 (assoc :audience-lean (string/trim (:audience-lean ex)))
                                 (and (string? (:wounds-or-strain ex)) (not (string/blank? (:wounds-or-strain ex))))
                                 (assoc :wounds-or-strain (string/trim (:wounds-or-strain ex))))]
                    (assert-fact w9 :world/exchange :exchange/active merged))))
              w9)]
    (if-let [dt (:derive-tag delta)]
      (let [pairs (if (and (vector? dt) (= 2 (count dt)) (keyword? (first dt))) [dt] dt)]
        (reduce (fn [acc [child parent]]
                  (if (and (keyword? child) (keyword? parent))
                    (try (derive-tag acc child parent)
                         (catch Exception _ acc))
                    acc))
                w10
                pairs))
      w10)))

(def mastery-thresholds
  "Continuous unspoken mastery thresholds triggering subtle somatic growth cues."
  [1.0 2.5 4.5 7.0 10.0])

(s/fdef mastery-tier
  :args (s/cat :score ::finite-number)
  :ret nat-int?)

(defn ^:pure mastery-tier
  "Maps a continuous mastery float score into how many unspoken milestone
  thresholds have been crossed (0..5)."
  [score]
  (let [s (double (or score 0.0))]
    (count (filter #(>= s %) mastery-thresholds))))

(s/fdef apply-practice-deltas
  :args (s/cat :world ::world :delta ::transition-delta :turn ::turn)
  :ret ::world)

(defn- ^:pure apply-practice-deltas
  "Applies open-ended continuous :practice-delta entries with smooth diminishing
  returns, storing mastery on :player and recording a one-turn unspoken somatic
  milestone cue whenever a continuous threshold is crossed."
  [world delta turn]
  (if-let [pd (:practice-delta delta)]
    (let [entries (if (map? pd) [pd] pd)
          cur-mastery (or (get-in world [:facts :player :player/mastery]) {})
          [next-mastery crossed-cue]
          (reduce
            (fn [[m cue-acc] entry]
              (let [facet (or (:facet entry) (:skill entry))
                    raw-d (double (or (:delta entry) 0.2))]
                (if (and (keyword? facet) (Double/isFinite raw-d) (pos? raw-d))
                  (let [clamped-d (max 0.05 (min 1.0 raw-d))
                        prev (get m facet {:score 0.0 :sessions 0 :tier 0})
                        prev-score (double (or (:score prev) 0.0))
                        prev-tier (long (or (:tier prev) (mastery-tier prev-score)))
                        gain (/ clamped-d (+ 1.0 (* 0.25 prev-score)))
                        new-score (/ (Math/round (* 1000.0 (+ prev-score gain))) 1000.0)
                        new-tier (mastery-tier new-score)
                        note (when (and (string? (:cue entry)) (not (string/blank? (:cue entry))))
                               (string/trim (:cue entry)))
                        updated (cond-> {:score new-score
                                         :sessions (inc (long (or (:sessions prev) 0)))
                                         :tier new-tier}
                                  note (assoc :last-cue note))
                        cue' (if (> new-tier prev-tier)
                               {:turn turn
                                :facet facet
                                :tier new-tier
                                :cue (or note
                                         (str "quiet hard-won ease in " (name facet)
                                              " — your body and judgment move with less strain than they used to"))}
                               cue-acc)]
                    [(assoc m facet updated) cue'])
                  [m cue-acc])))
            [cur-mastery nil]
            entries)
          w1 (if (not= next-mastery cur-mastery)
               (assert-fact world :player :player/mastery next-mastery)
               world)]
      (if crossed-cue
        (assert-fact w1 :player :player/last-mastery-cue crossed-cue)
        w1))
    world))

(s/fdef mastery-bonus-for-facets
  :args (s/cat :world (s/nilable ::world) :facets (s/nilable any?))
  :ret nat-int?)

(defn ^:pure mastery-bonus-for-facets
  "Computes the silent integer stakes modifier (0..4) earned from continuous
  unspoken mastery across one or more practiced facet keywords."
  [world facets]
  (if (or (nil? world) (nil? facets))
    0
    (let [m (or (get-in world [:facts :player :player/mastery]) {})
          f-list (cond (keyword? facets) [facets]
                       (coll? facets) (filter keyword? facets)
                       :else [])
          best-tier (reduce (fn [acc f]
                              (let [entry (get m f)
                                    t (if (map? entry)
                                        (long (or (:tier entry) (mastery-tier (or (:score entry) 0.0))))
                                        0)]
                                (max acc t)))
                            0
                            f-list)]
      (min 4 best-tier))))

(s/fdef predict-npc-locations
  :args (s/cat :world (s/nilable ::world))
  :ret (s/coll-of map? :kind vector?))

(defn ^:pure predict-npc-locations
  "Returns loose, human-like routine predictions for living NPCs carrying
  :npc/routine, contingent on familiarity and deterministic ~14% off-routine variance."
  [world]
  (if-not (map? world)
    []
    (let [epoch-min (or (get-in world [:facts :world/clock :clock/epoch-min]) 0)
          clk (derive-clock epoch-min)
          tod (:time-of-day clk)
          day (:day clk)
          seed (long (or (get-in world [:facts :world/meta :world/seed]) 42))
          fallback-tod (case tod
                         :dawn :morning
                         :morning :afternoon
                         :afternoon :morning
                         :dusk :evening
                         :evening :night
                         :night :evening
                         :morning)]
      (->> (:facts world)
           (keep (fn [[eid attrs]]
                   (when (and (not= eid :player)
                              (not (item-entity? eid attrs))
                              (not= :dead (:entity/status attrs))
                              (not= :destroyed (:entity/status attrs))
                              (map? (:npc/routine attrs))
                              (seq (:npc/routine attrs)))
                     (let [sched (:npc/routine attrs)
                           usual (or (get sched tod) (get sched fallback-tod))
                           known? (true? (get-in world [:facts [:knows :player eid] :knowledge/name-known?]))
                           rel (get-in world [:facts [:rel :player eid] :rel/strength])
                           familiar? (boolean (or known? (and (number? rel) (not (zero? (double rel))))))
                           variance? (zero? (mod (Math/abs (long (+ seed (* 31 day) (hash eid)))) 7))]
                       (when usual
                         (cond-> {:id eid
                                  :usual-location usual
                                  :current-location (:entity/location attrs)
                                  :time-of-day tod
                                  :familiar? familiar?
                                  :likely-at-usual? (not variance?)}
                           (string? (:entity/name attrs)) (assoc :name (:entity/name attrs))))))))
           (sort-by #(eid-sort-key (:id %)))
           vec))))

(s/fdef relationship-band
  :args (s/cat :strength ::strength)
  :ret ::band)

(defn- ^:pure relationship-band
  "Classifies a relationship strength in [-1.0, 1.0] into a qualitative band."
  [strength]
  (cond
    (<= strength -0.5) :hostile
    (< strength -0.1) :wary
    (<= strength 0.1) :neutral
    (< strength 0.5) :warm
    :else :devoted))

(s/fdef offscreen-relationship-pulses
  :args (s/cat :world (s/nilable ::world))
  :ret (s/coll-of map? :kind vector?))

(defn ^:pure offscreen-relationship-pulses
  "Surfaces up to 3 optional off-screen relational or agenda pulses for living
  non-present NPCs (e.g. a bonded friend setting out months after a departure,
  or a rival advancing an active agenda) so the world feels persistently alive."
  [world]
  (if-not (map? world)
    []
    (let [facts (:facts world)
          cur-loc (get-in facts [:player :player/location])
          now-min (long (or (get-in facts [:world/clock :clock/epoch-min]) 0))]
      (->> facts
           (keep (fn [[eid attrs]]
                   (when (and (not= eid :player)
                              (not (item-entity? eid attrs))
                              (not= :dead (:entity/status attrs))
                              (not= :destroyed (:entity/status attrs))
                              (some? (:entity/location attrs))
                              (not= cur-loc (:entity/location attrs)))
                     (let [loc-last (get-in facts [(:entity/location attrs) :locale/last-visited-min])
                           elapsed-min (if (integer? loc-last) (max 0 (- now-min loc-last)) 0)
                           days-apart (quot elapsed-min minutes-per-day)
                           rel (get-in facts [[:rel :player eid] :rel/strength])
                           rel-d (double (or rel 0.0))
                           strong-bond? (or (>= rel-d 0.35) (<= rel-d -0.35)
                                            (= :separated (:companion/status attrs)))
                           agenda (:npc/agenda attrs)
                           active-agenda? (and (map? agenda)
                                               (= :active (:status agenda))
                                               (string? (:goal agenda)))
                           agenda-due? (boolean (and active-agenda?
                                                     (integer? (:due-epoch-min agenda))
                                                     (>= now-min (:due-epoch-min agenda))))]
                       (when (or active-agenda? (and strong-bond? (>= days-apart 7)))
                         (cond-> {:id eid
                                  :location (:entity/location attrs)
                                  :days-apart days-apart
                                  :relationship-band (relationship-band rel-d)}
                           (string? (:entity/name attrs)) (assoc :name (:entity/name attrs))
                           active-agenda? (assoc :agenda-goal (:goal agenda)
                                                 :agenda-due? agenda-due?)
                           (= :separated (:companion/status attrs)) (assoc :separated-companion? true)))))))
           (sort-by (fn [p]
                      [(if (:agenda-due? p) 0 1)
                       (- (long (:days-apart p)))
                       (eid-sort-key (:id p))]))
           (take 3)
           vec))))

(s/fdef narrator-safe-exchange
  :args (s/cat :world (s/nilable ::world))
  :ret (s/nilable map?))

(defn ^:pure narrator-safe-exchange
  "Projects any active multi-beat high-stakes :exchange into a strictly zero-number,
  zero-third-wall qualitative tension map for :narrator-oracle."
  [world]
  (when-let [ex (when (map? world) (get-in world [:facts :world/exchange :exchange/active]))]
    (when (= :active (:status ex))
      (let [mom (long (or (:momentum ex) 0))
            tension (cond
                      (<= mom -2) :desperate
                      (= mom -1) :pressured
                      (zero? mom) :balanced
                      (= mom 1) :pressing
                      :else :commanding)]
        (cond-> {:kind (or (:kind ex) :clash)
                 :tension tension}
          (seq (:leverage ex)) (assoc :leverage (vec (:leverage ex)))
          (string? (:stakes ex)) (assoc :stakes (:stakes ex))
          (string? (:position ex)) (assoc :position (:position ex))
          (string? (:opponent-tell ex)) (assoc :opponent-tell (:opponent-tell ex))
          (string? (:opening ex)) (assoc :opening (:opening ex))
          (string? (:audience-lean ex)) (assoc :audience-lean (:audience-lean ex))
          (string? (:wounds-or-strain ex)) (assoc :wounds-or-strain (:wounds-or-strain ex)))))))

(s/fdef apply-meta-and-event-deltas
  :args (s/cat :world ::world :delta ::transition-delta :epoch-min ::epoch-min :turn ::turn)
  :ret ::world)

(defn- ^:pure apply-meta-and-event-deltas
  "Applies domain action counts, echo-avoidance motifs, and external event
  activations."
  [world delta epoch-min turn]
  (let [w1 (if-let [dom (:action-domain delta)]
             (let [counts (or (get-in world [:facts :world/meta :world/action-counts]) {})
                   next-counts (update counts dom (fnil inc 0))]
               (assert-fact world :world/meta :world/action-counts next-counts))
             world)
        w2 (if-let [motifs (seq (:new-motifs delta))]
             (let [clean (filter #(and (string? %) (not (string/blank? %))) motifs)
                   cur (or (get-in w1 [:facts :world/meta :world/motifs]) [])
                   bounded (vec (take-last max-stored-motifs (concat cur clean)))]
               (assert-fact w1 :world/meta :world/motifs bounded))
             w1)]
    (if-let [ext (:external-event delta)]
      (let [arc (:arc ext)
            wa (if (= :dormant (get-in w2 [:facts arc :arc/state]))
                 (assert-fact w2 arc :arc/state :active)
                 w2)]
        (if (:summary ext)
          (apply-beat-record wa
                             {:summary (:summary ext)
                              :arc arc
                              :witnesses #{:player}
                              :publicity :local}
                             epoch-min
                             turn)
          wa))
      w2)))

(s/fdef propose-transition
  :args (s/cat :world ::world :delta ::transition-delta)
  :ret ::transition-result)

(defn ^:pure propose-transition
  "Validates all hard invariants against delta before committing. On any
  violation, rejects cleanly with the original untouched world; otherwise
  commits atomically, propagates rumors, advances turn, and fires rules."
  [world delta]
  (validate-world world)
  (when-not (map? delta)
    (throw (ex-info "Transition delta must be a map" {:kind :invalid-delta})))
  (let [violations (collect-violations world delta)]
    (if (seq violations)
      {:accepted? false
       :world world
       :violations violations}
      (let [base-dt (or (:dt-minutes delta) 0)
            old-epoch (or (get-in world [:facts :world/clock :clock/epoch-min]) 0)
            mid-epoch (+' old-epoch base-dt)
            target-tod (:advance-to-time-of-day delta)
            tod-extra (if (some? target-tod)
                        (let [mid-clock (derive-clock mid-epoch)
                              already-in-band? (and (pos? base-dt)
                                                    (or (= target-tod (:time-of-day mid-clock))
                                                        (and (= target-tod :noon)
                                                             (<= 11 (:hour mid-clock) 13))
                                                        (and (= target-tod :evening)
                                                             (<= 18 (:hour mid-clock) 20))))]
                          (if already-in-band?
                            0
                            (minutes-until-time-of-day mid-epoch target-tod)))
                        0)
            dt (+' base-dt tod-extra)
            new-epoch (+' old-epoch dt)
            next-turn (inc (:turn world))
            w1 (if (pos? dt)
                 (assert-fact world :world/clock :clock/epoch-min new-epoch)
                 world)
            w2 (-> w1
                   (apply-movement delta new-epoch)
                   (apply-item-and-wealth delta)
                   (apply-rel-deltas delta)
                   (apply-beat-record (:record-beat delta) new-epoch next-turn)
                   (apply-player-and-locale-deltas delta)
                   (apply-practice-deltas delta next-turn)
                   (apply-meta-and-event-deltas delta new-epoch next-turn))
            w3 (if (pos? dt) (propagate-rumors w2 new-epoch) w2)
            w4 (record-turn-advance w3 next-turn)
            {:keys [world derived]} (fire-rules w4)]
        {:accepted? true
         :world world
         :derived derived
         :violations []}))))

(s/fdef project-beat-witnesses
  :args (s/cat :world ::world :witnesses (s/nilable (s/coll-of ::eid)))
  :ret ::witnesses)

(defn- ^:pure project-beat-witnesses
  "Projects beat witness entity IDs into zero-trust narrator-safe labels
  ('you', spoken known NPC names, or 'a bystander')."
  [world witnesses]
  (if (empty? witnesses)
    []
    (->> witnesses
         (keep (fn [weid]
                 (cond
                   (= :player weid) "you"
                   (true? (get-in world [:facts [:knows :player weid] :knowledge/name-known?]))
                   (let [ka (get-in world [:facts [:knows :player weid] :knowledge/known-as])
                         nm (get-in world [:facts weid :entity/name])]
                     (cond
                       (and (string? ka) (not (string/blank? ka))) (string/trim ka)
                       (and (string? nm) (not (string/blank? nm))) (string/trim nm)
                       :else "a bystander"))
                   (map? (get-in world [:facts weid])) "a bystander"
                   :else nil)))
         distinct
         sort
         vec)))

(s/fdef sorted-beats-matching
  :args (s/cat :world ::world :pred fn? :limit pos-int?)
  :ret ::beats)

(defn- ^:pure sorted-beats-matching
  "Returns up to limit matching beats sorted from most recent to oldest."
  [world pred limit]
  (let [matches (reduce-kv
                  (fn [acc bid attrs]
                    (if (and (contains? attrs :beat/summary) (pred bid attrs))
                      (conj acc [bid attrs])
                      acc))
                  []
                  (:facts world))]
    (->> matches
         (sort-by (fn [[bid attrs]]
                    [(- (or (:beat/seq attrs) 0)) (eid-sort-key bid)]))
         (take limit)
         (mapv (fn [[bid attrs]]
                 (let [wits (project-beat-witnesses world (:beat/witnesses attrs))]
                   (cond-> {:id bid
                            :summary (or (:beat/summary attrs) "")
                            :turn (or (:beat/turn attrs) 0)
                            :publicity (or (:beat/publicity attrs) :local)}
                     (seq wits) (assoc :witnesses wits))))))))

(s/fdef recall-entity
  :args (s/cat :world ::world :entity-ref ::entity-ref)
  :ret (s/nilable ::entity-recall))

(defn ^:pure recall-entity
  "Performs a bounded O(1) Tier-2 memory lookup for an entity by ID or alias,
  returning its canonical sheet, up to 8 most recent beats, and relationship
  stance."
  [world entity-ref]
  (validate-world world)
  (when-let [eid (resolve-entity world entity-ref)]
    (let [sheet (get-in world [:facts eid])
          beats (sorted-beats-matching
                  world
                  (fn [_ attrs]
                    (or (boolean (some #(= eid %) (:beat/entities attrs)))
                        (contains? (or (:beat/witnesses attrs) #{}) eid)))
                  max-recall-beats)
          strength (get-in world [:facts [:rel :player eid] :rel/strength])
          rel (when (finite-number? strength)
                {:strength (double strength)
                 :band (relationship-band (double strength))})]
      {:eid eid
       :sheet sheet
       :beats beats
       :relationship rel})))

(s/fdef recall-arc
  :args (s/cat :world ::world :arc-kw keyword?)
  :ret (s/nilable ::arc-recall))

(defn ^:pure recall-arc
  "Performs a bounded O(1) Tier-2 memory lookup for a narrative arc, returning
  its state, momentum, summary, and up to 8 most recent linked beats."
  [world arc-kw]
  (validate-world world)
  (when-let [arc (get-in world [:facts arc-kw])]
    {:arc arc-kw
     :state (or (:arc/state arc) :dormant)
     :momentum (or (:arc/momentum arc) 0)
     :summary (or (:arc/summary arc) (name arc-kw))
     :beats (sorted-beats-matching
              world
              (fn [_ attrs] (= arc-kw (:beat/arc attrs)))
              max-recall-beats)}))

(s/fdef project-present-entities
  :args (s/cat :world ::world :loc-eid ::eid)
  :ret ::present)

(defn- ^:pure project-present-entities
  "Builds the zero-trust :present list for loc-eid, masking unintroduced names
  behind :entity/descriptor and never emitting :entity/name."
  [world loc-eid]
  (->> (:facts world)
       (filter (fn [[eid attrs]]
                 (and (not= eid :player)
                      (not (item-entity? eid attrs))
                      (= loc-eid (:entity/location attrs))
                      (not= :destroyed (:entity/status attrs)))))
       (sort-by (fn [[eid _]] (eid-sort-key eid)))
       (mapv (fn [[eid attrs]]
               (let [known? (true? (get-in world [:facts [:knows :player eid] :knowledge/name-known?]))
                     known-as (get-in world [:facts [:knows :player eid] :knowledge/known-as])
                     known-name (when known?
                                  (or (when (and (string? known-as) (not (string/blank? known-as)))
                                        (string/trim known-as))
                                      (when (string? (:entity/name attrs))
                                        (:entity/name attrs))))
                     display (or known-name
                                 (:entity/descriptor attrs)
                                 "an unfamiliar figure")]
                 {:id eid
                  :display display
                  :known-name known-name
                  :status (or (:entity/status attrs) :alive)})))))

(s/fdef project-active-arcs
  :args (s/cat :world ::world)
  :ret ::arcs)

(defn- ^:pure project-active-arcs
  "Projects non-dormant arcs in deterministic order, strictly filtering out all
  :arc/state :dormant arcs."
  [world]
  (->> (:facts world)
       (filter (fn [[_ attrs]]
                 (and (contains? attrs :arc/state)
                      (not= :dormant (:arc/state attrs)))))
       (sort-by (fn [[eid _]] (eid-sort-key eid)))
       (mapv (fn [[eid attrs]]
               {:id eid
                :state (:arc/state attrs)
                :momentum (or (:arc/momentum attrs) 0)
                :summary (or (:arc/summary attrs)
                             (if (keyword? eid) (name eid) (pr-str eid)))}))))

(s/fdef project-scene-anchors
  :args (s/cat :world ::world :loc-eid ::eid)
  :ret ::anchors)

(defn- ^:pure project-scene-anchors
  "Collects up to 8 narrator-safe sensory anchors from the current locale and
  present anchor entities."
  [world loc-eid]
  (let [loc-anchors (or (get-in world [:facts loc-eid :locale/anchors]) [])
        entity-anchors (->> (:facts world)
                            (filter (fn [[_ attrs]]
                                      (and (= loc-eid (:entity/location attrs))
                                           (string? (:anchor/text attrs)))))
                            (sort-by (fn [[eid _]] (eid-sort-key eid)))
                            (map (fn [[_ attrs]] (:anchor/text attrs))))]
    (->> (concat loc-anchors entity-anchors)
         (filter string?)
         (take max-projected-anchors)
         vec)))

(s/fdef perceive-scene
  :args (s/cat :world ::world)
  :ret ::scene-projection)

(defn ^:pure perceive-scene
  "Constructs a bounded, zero-trust narrator-safe scene projection stripping
  unintroduced names, dormant arcs, secret non-witnessed beats, and raw
  mechanics keys."
  [world]
  (validate-world world)
  (let [{:keys [derived]} (fire-rules world)
        effects (evaluate-effects world)
        player (get-in world [:facts :player])
        loc-eid (:player/location player)
        loc (get-in world [:facts loc-eid])
        focus (:player/foreground-focus player)
        motifs (or (get-in world [:facts :world/meta :world/motifs]) [])
        recent-beats (sorted-beats-matching
                       world
                       (fn [bid attrs]
                         (or (not= :secret (:beat/publicity attrs))
                             (true? (get-in world [:facts [:knows-beat :player bid] :knowledge/heard?]))))
                       max-projected-beats)
        base {:location {:id loc-eid
                         :descriptor (or (:entity/descriptor loc)
                                         (if (keyword? loc-eid) (name loc-eid) (pr-str loc-eid)))
                         :tags (vec (sort (or (:locale/tags loc) #{})))
                         :stale? (:stale-locale? derived)}
              :play-scale (or (get-in world [:facts :world/meta :world/play-scale]) :scene)
              :clock (:clock derived)
              :player {:bodily-state (or (:player/bodily-state player) :steady)
                       :posture (or (:player/posture player) :standing)}
              :present (project-present-entities world loc-eid)
              :arcs (project-active-arcs world)
              :active-effect-cues (:sensory-cues effects)
              :npc-frictions (:npc-frictions derived)
              :due-commitments (:due-commitments derived)
              :anchors (project-scene-anchors world loc-eid)
              :recent-beats recent-beats
              :avoid-echoes (vec (take-last max-projected-motifs motifs))}]
    (if (some? focus)
      (assoc base :player/foreground-focus focus)
      base)))
