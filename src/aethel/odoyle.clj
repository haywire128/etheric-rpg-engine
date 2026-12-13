(ns aethel.odoyle
  "Authentic O'Doyle Rules (net.sekao/odoyle-rules 1.3.1) RETE engine syncing
  1-to-1 with aethel.world's immutable EAV store. Offloads scene presence,
  epistemic name masks, companion permanence, arc isolation, due commitments,
  locale staleness, NPC priority collisions, single-owner inventory, asymmetric
  stakes, and conditional effects into deterministic RETE working memory."
  (:require [clojure.set :as cset]
            [clojure.spec.alpha :as s]
            [clojure.string :as cstr]
            [odoyle.rules :as o]
            [aethel.contracts :as contracts]
            [aethel.world :as world]))

(def stale-locale-threshold-min
  "Minimum elapsed minutes (1 day) before a materialized locale is flagged stale."
  1440)

(def asymmetric-scale-threshold
  "Minimum player :algebra/sig :scale triggering asymmetric non-combat stakes."
  7.0)

(s/def ::odoyle-session #(instance? odoyle.rules.Session %))
(s/def ::eav-triple (s/tuple ::world/eid qualified-keyword? any?))
(s/def ::rule-summary
  (s/keys :req-un [::present-actors
                   ::known-names
                   ::active-companions
                   ::active-arcs
                   ::dormant-arcs
                   ::due-commitments
                   ::stale-locales
                   ::priority-collisions
                   ::registered-effects
                   ::active-effects
                   ::held-items
                   ::asymmetric-stakes?]))
(s/def ::present-actors vector?)
(s/def ::known-names map?)
(s/def ::active-companions vector?)
(s/def ::active-arcs vector?)
(s/def ::dormant-arcs vector?)
(s/def ::due-commitments vector?)
(s/def ::stale-locales vector?)
(s/def ::priority-collisions vector?)
(s/def ::registered-effects vector?)
(s/def ::active-effects map?)
(s/def ::held-items vector?)
(s/def ::asymmetric-stakes? boolean?)

(def engine-ruleset
  "Compiled O'Doyle RETE ruleset enforcing Aethel v2 world invariants over EAV facts."
  (o/ruleset
    {::player-core
     [:what
      [:player :player/location loc]
      [:player :player/bodily-state bodily-state]
      [:player :player/posture posture]
      [:player :player/amnesia-locked? amnesia-locked?]]

     ::clock-fact
     [:what
      [:world/clock :clock/epoch-min epoch-min]]

     ::present-actors
     [:what
      [:player :player/location loc]
      [eid :entity/location loc]
      [eid :entity/descriptor descriptor]
      :when (not= eid :player)]

     ::dead-or-destroyed
     [:what
      [eid :entity/status status]
      :when (contains? #{:dead :destroyed} status)]

     ::known-actor-names
     [:what
      [know-id :knowledge/name-known? true]
      [eid :entity/name entity-name]
      :when (= know-id [:knows :player eid])]

     ::active-companions
     [:what
      [:player :player/location loc]
      [cid :companion/status :present]
      [cid :entity/location loc]]

     ::active-arcs
     [:what
      [arc-id :arc/state arc-state]
      :when (not= arc-state :dormant)]

     ::dormant-arcs
     [:what
      [arc-id :arc/state :dormant]]

     ::foreground-focus
     [:what
      [:player :player/foreground-focus focus]]

     ::due-commitments
     [:what
      [:world/clock :clock/epoch-min now]
      [cid :commitment/status :open]
      [cid :commitment/due-epoch-min due]
      :when (and (integer? now) (integer? due) (>= now due))]

     ::stale-locales
     [:what
      [:world/clock :clock/epoch-min now]
      [loc :locale/materialized? true]
      [loc :locale/last-visited-min last-visited]
      :when (and (integer? now)
                 (integer? last-visited)
                 (>= (- now last-visited) stale-locale-threshold-min))]

     ::npc-priority-collisions
     [:what
      [:player :player/location loc]
      [:player :player/intent intent]
      [npc :entity/location loc]
      [npc :npc/priorities prios]
      :when (and (not= npc :player)
                 (set? prios)
                 (boolean
                   (seq (cset/intersection
                          prios
                          (get world/priority-collisions intent #{})))))]

     ::dynamic-npc-frictions
     [:what
      [:player :player/location loc]
      [npc :entity/location loc]
      [fid :friction/reason reason]
      :when (and (not= npc :player)
                 (= fid [:friction npc])
                 (string? reason))]

     ::registered-effects
     [:what
      [eid :effect/when cond-expr]
      [eid :effect/grants grants]
      :when (vector? cond-expr)]

     ::held-items
     [:what
      [item :item/holder :player]]

     ::witnessed-beats
     [:what
      [kb-id :knowledge/heard? true]
      [bid :beat/summary summary]
      :when (= kb-id [:knows-beat :player bid])]

     ::asymmetric-stakes
     [:what
      [:player :algebra/sig sig]
      :when (and (map? sig)
                 (number? (:scale sig))
                 (>= (double (:scale sig)) asymmetric-scale-threshold))]

     ::fever-beat-belief
     [:what
      [:player :dream/beat-fever? true]
      [:player :dream/fever-discovered? true]]}))

(s/fdef base-session
  :args (s/cat)
  :ret ::odoyle-session)
(defn ^:pure base-session
  "Creates an empty O'Doyle RETE session preloaded with engine-ruleset."
  []
  (reduce o/add-rule (o/->session) engine-ruleset))

(s/fdef sort-key
  :args (s/cat :x any?)
  :ret (s/tuple integer? string? string?))
(defn- ^:pure sort-key
  "Total deterministic sort key over keyword and composite vector entity IDs."
  [x]
  (if (keyword? x)
    [0 (or (namespace x) "") (name x)]
    [1 (pr-str x) ""]))

(s/fdef world-fact-map
  :args (s/cat :world ::world/world)
  :ret map?)
(defn- ^:pure world-fact-map
  "Flattens aethel.world's EAV store into a map of [eid attr] -> val."
  [w]
  (into {}
        (map (fn [[eid attr val]] [[eid attr] val]))
        (world/export-eav-triples w)))

(s/fdef world->session
  :args (s/cat :world ::world/world)
  :ret ::odoyle-session)
(defn ^:pure world->session
  "Compiles an immutable aethel.world snapshot into a fired O'Doyle RETE session."
  [w]
  (let [triples (world/export-eav-triples w)
        loaded (reduce (fn [sess [eid attr val]]
                         (o/insert sess eid attr val))
                       (base-session)
                       triples)]
    (o/fire-rules loaded)))

(s/fdef sync-world-delta
  :args (s/cat :session ::odoyle-session
               :prev-world ::world/world
               :next-world ::world/world)
  :ret ::odoyle-session)
(defn ^:pure sync-world-delta
  "Incrementally reconciles an existing O'Doyle RETE session from prev-world to
  next-world by retracting removed facts, inserting added/changed facts, and
  firing RETE rules."
  [session prev-world next-world]
  (let [old-facts (world-fact-map prev-world)
        new-facts (world-fact-map next-world)
        removed (remove #(contains? new-facts (key %)) old-facts)
        upserts (filter (fn [[k v]]
                          (or (not (contains? old-facts k))
                              (not= v (get old-facts k))))
                        new-facts)
        after-retract (reduce (fn [sess [[eid attr] _]]
                                (if (o/contains? sess eid attr)
                                  (o/retract sess eid attr)
                                  sess))
                              session
                              removed)
        after-insert (reduce (fn [sess [[eid attr] val]]
                               (o/insert sess eid attr val))
                             after-retract
                             upserts)]
    (o/fire-rules after-insert)))

(s/fdef query-engine-state
  :args (s/cat :session ::odoyle-session :world ::world/world)
  :ret ::rule-summary)
(defn ^:pure query-engine-state
  "Queries all O'Doyle RETE rules on session and combines them with world's
  tag-hierarchy conditional effects into a deterministic summary map."
  [session w]
  (let [inactive-set (into #{} (map :eid) (o/query-all session ::dead-or-destroyed))
        destroyed-set (into #{}
                            (comp (filter #(= :destroyed (:status %)))
                                  (map :eid))
                            (o/query-all session ::dead-or-destroyed))
        known-names (into {}
                          (map (fn [{:keys [eid entity-name]}]
                                 (let [known-as (get-in w [:facts [:knows :player eid] :knowledge/known-as])
                                       eff-name (if (and (string? known-as) (not (cstr/blank? known-as)))
                                                  (cstr/trim known-as)
                                                  entity-name)]
                                   [eid eff-name])))
                          (o/query-all session ::known-actor-names))
        present (->> (o/query-all session ::present-actors)
                     (remove #(contains? destroyed-set (:eid %)))
                     (remove #(world/item-entity? (:eid %) (get-in w [:facts (:eid %)] {})))
                     (sort-by #(sort-key (:eid %)))
                     (mapv (fn [{:keys [eid descriptor]}]
                             (let [kn (get known-names eid)]
                               {:id eid
                                :display (or kn descriptor "an unfamiliar figure")
                                :known-name kn}))))
        companions (->> (o/query-all session ::active-companions)
                        (remove #(contains? inactive-set (:cid %)))
                        (map :cid)
                        (sort-by sort-key)
                        vec)
        active-arcs (->> (o/query-all session ::active-arcs)
                         (sort-by #(sort-key (:arc-id %)))
                         (mapv (fn [{:keys [arc-id arc-state]}]
                                 {:id arc-id :state arc-state})))
        dormant-arcs (->> (o/query-all session ::dormant-arcs)
                          (map :arc-id)
                          (sort-by sort-key)
                          vec)
        due-commitments (->> (o/query-all session ::due-commitments)
                             (sort-by (fn [{:keys [due cid]}] [due (sort-key cid)]))
                             (mapv (fn [{:keys [cid due now]}]
                                     {:id cid
                                      :due-epoch-min due
                                      :overdue-min (- now due)})))
        stale-locales (->> (o/query-all session ::stale-locales)
                           (sort-by #(sort-key (:loc %)))
                           (mapv (fn [{:keys [loc last-visited now]}]
                                   {:locale loc
                                    :delta-min (- now last-visited)})))
        collisions (->> (o/query-all session ::npc-priority-collisions)
                        (remove #(contains? inactive-set (:npc %)))
                        (sort-by #(sort-key (:npc %)))
                        (mapv (fn [{:keys [npc intent prios]}]
                                {:npc npc
                                 :player-intent intent
                                 :conflicting-priorities
                                 (vec (sort (cset/intersection
                                              prios
                                              (get world/priority-collisions intent #{}))))})))
        dyn-frictions (->> (o/query-all session ::dynamic-npc-frictions)
                           (remove #(contains? inactive-set (:npc %)))
                           (sort-by #(sort-key (:npc %)))
                           (mapv (fn [{:keys [npc reason]}]
                                   {:npc npc
                                    :player-intent (or (get-in w [:facts [:friction npc] :friction/intent]) :open)
                                    :conflicting-priorities [(or (get-in w [:facts [:friction npc] :friction/priority]) :open-friction)]
                                    :reason reason})))
        all-collisions (into collisions dyn-frictions)
        reg-effects (->> (o/query-all session ::registered-effects)
                         (sort-by #(sort-key (:eid %)))
                         (mapv :eid))
        held-items (->> (o/query-all session ::held-items)
                        (remove #(contains? destroyed-set (:item %)))
                        (map :item)
                        (sort-by sort-key)
                        vec)
        focus-matches (o/query-all session ::foreground-focus)
        focus (:focus (first focus-matches))
        asymmetric? (boolean (seq (o/query-all session ::asymmetric-stakes)))
        beat-fever-unlocked? (boolean (seq (o/query-all session ::fever-beat-belief)))
        active-effects (world/evaluate-effects w)]
    (cond-> {:present-actors present
             :known-names known-names
             :active-companions companions
             :active-arcs active-arcs
             :dormant-arcs dormant-arcs
             :due-commitments due-commitments
             :stale-locales stale-locales
             :priority-collisions all-collisions
             :registered-effects reg-effects
             :active-effects active-effects
             :held-items held-items
             :asymmetric-stakes? asymmetric?
             :beat-fever-unlocked? beat-fever-unlocked?}
      (some? focus) (assoc :foreground-focus focus))))

(s/fdef project-scene-via-odoyle
  :args (s/cat :session ::odoyle-session :world ::world/world)
  :ret map?)
(defn ^:pure project-scene-via-odoyle
  "Constructs a Zero-Trust scene projection backed by O'Doyle RETE queries and
  verified against aethel.contracts/valid-scene-projection?."
  [session w]
  (let [summary (query-engine-state session w)
        base-proj (world/perceive-scene w)
        loc-id (get-in base-proj [:location :id])
        loc-path (if (vector? loc-id) loc-id [loc-id])
        clock-min (or (get-in w [:facts :world/clock :clock/epoch-min]) 0)
        contract-clock (contracts/derive-clock clock-min)
        raw-bs (get-in base-proj [:player :bodily-state])
        norm-bs (if (s/valid? ::contracts/bodily-state raw-bs) raw-bs :hale)
        raw-pos (get-in base-proj [:player :posture])
        norm-pos (if (s/valid? ::contracts/posture raw-pos) raw-pos :standing)
        fever-conviction-pending? (and (:beat-fever-unlocked? summary)
                                       (not (true? (get-in w [:facts :player :dream/conviction-narrated?]))))
        fever-manner (when fever-conviction-pending?
                       (get-in w [:facts :player :dream/resolution-manner]))
        projected (-> base-proj
                      (assoc :location-path loc-path
                             :clock contract-clock
                             :player {:bodily-state norm-bs :posture norm-pos}
                             :odoyle/active-companions (:active-companions summary)
                             :odoyle/asymmetric-stakes? (:asymmetric-stakes? summary))
                      (cond-> fever-conviction-pending?
                        (assoc :fever-beat-conviction
                               (if (and (string? fever-manner) (not (cstr/blank? fever-manner)))
                                 (str "one-shot waking realization: quiet unshakeable gut belief that you fought through and beat it (" fever-manner ")")
                                 "one-shot waking realization: quiet unshakeable gut belief that you fought through the crushing heat and beat it")))
                      (assoc :present
                             (mapv (fn [entry]
                                     (cond-> {:display (:display entry)
                                              :known-name (:known-name entry)}
                                       (:id entry) (assoc :id (:id entry))
                                       (:status entry) (assoc :status (:status entry))))
                                   (:present base-proj)))
                      (assoc :arcs
                             (mapv (fn [a]
                                     (assoc a :arc/state (:state a)))
                                   (:arcs base-proj))))]
    (when-not (contracts/valid-scene-projection?
                {:location (:location-path projected)
                 :play-scale (if (s/valid? ::contracts/play-scale (:play-scale projected))
                               (:play-scale projected)
                               :intimate)
                 :clock (:clock projected)
                 :player (:player projected)
                 :present (:present projected)
                 :arcs (:arcs projected)})
      (throw (ex-info "O'Doyle scene projection failed Zero-Trust contract check"
                      {:kind :unsafe-projection
                       :location (:location-path projected)})))
    projected))
