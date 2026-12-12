(ns aethel.dream
  "Pure five-beat fever-dream genesis state machine and seed entailment compiler.
  Models optional character-creation collection across six axes with confidence
  precedence, deterministic seed-derived defaults, normalized S1-compatible
  algebra signatures, permanent retrograde amnesia, and disjoint Turn-1
  entailments."
  (:require [clojure.set :as set]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def all-axes
  "The six optional genesis axes explored across the fever-dream corridor."
  #{:identity :station :inventory :companion :boons :aptitudes})

(def beat-schedule
  "Ordered mapping from fever-dream beat number (1..5) to target axes."
  {1 [:identity]
   2 [:station :inventory]
   3 [:companion]
   4 [:boons :aptitudes]
   5 []})

(def fever-by-beat
  "Monotonically decreasing fever intensity values for beats 1 through 5."
  {1 1.0
   2 0.85
   3 0.70
   4 0.55
   5 0.35})

(def confidence-rank
  "Strict precedence ordering where explicit outranks impression and default."
  {:default 0
   :impression 1
   :explicit 2})

(def station-ranks
  "Canonical social station keywords recognized by the entailment compiler."
  #{:noble :merchant :gentry :commoner :destitute :urchin})

(def default-stations
  "Deterministic default station pool used when no station is chosen in-dream."
  [:commoner :merchant :gentry :destitute])

(def default-names
  "Deterministic pool of grounded waking names used for unrecorded identity."
  ["Rowan" "Sera" "Alden" "Maren" "Corin" "Tamsin"
   "Bram" "Elara" "Garrick" "Nadia" "Oren" "Vesper"])

(def default-pronouns
  "Deterministic pool of pronoun sets used for unrecorded identity."
  ["she/her" "he/him" "they/them"])

(def default-companion-names
  "Deterministic pool of names when crystallizing a companion impression."
  ["Kestrel" "Linden" "Sable" "Torin" "Yarrow" "Vael"])

(def beat-sensory-cues
  "Open, non-prescriptive sensory registers per dream beat without locking setting, biome, or clichés."
  {1 {:motif-axis :kinturgy
      :sensory-palette ["vivid unexpected color and atmosphere"
                        "warmth stirring beneath the skin"
                        "movement or voices nearby inviting curiosity"
                        "dreamlike logic that feels real in the moment"]}
   2 {:motif-axis :materia
      :sensory-palette ["the feel of clothing, tools, or belongings close at hand"
                        "distinct smells and sounds of a lived-in place"
                        "details of craft, status, or travel"
                        "solid weight and texture underfoot"]}
   3 {:motif-axis :aethel
      :sensory-palette ["the warmth, humor, or friction of another living presence"
                        "genuine back-and-forth human conversation"
                        "the choice between shared company and walking alone"
                        "a glance or remark that reveals real personality"]}
   4 {:motif-axis :kinturgy
      :sensory-palette ["a genuine turning point requiring wit, nerve, or skill"
                        "tangible resistance and real stakes"
                        "an unexpected capability or stubborn mortal resolve"
                        "momentum building toward a decisive choice"]}
   5 {:motif-axis :materia
      :sensory-palette ["the dream reaching its natural crest and shearing apart"
                        "ordinary waking sound cutting through the surreal scene"
                        "gravity returning all at once"
                        "clear everyday light replacing dream logic"]}})

(def max-history-entries
  "Upper bound on retained prose history entries within a single dream state."
  64)

(def ubiquitous-ambient-tags
  "Ubiquitous everyday material/room tags filtered out of boon :trigger-tags
  so dream boons bind only to genuinely situational triggers rather than firing
  in every ordinary building."
  #{:wood :timber :stone :iron :metal :indoor :indoors :outdoor :outdoors
    :room :building :floor :wall :walls :ground :air :day :light :public
    :street :town :city :structural :quiet :common :ordinary})

(s/def ::non-blank-string (s/and string? #(not (string/blank? %))))
(s/def ::finite-number (s/and number? #(Double/isFinite (double %))))
(s/def ::axis all-axes)
(s/def ::confidence #{:explicit :impression :default})
(s/def ::value any?)
(s/def ::seed-entry (s/keys :req-un [::value ::confidence]))
(s/def :dream/phase #{:dreaming :ready-to-wake :awake})
(s/def :dream/beat (s/and int? #(<= 1 % 5)))
(s/def :dream/recorded (s/coll-of ::axis :kind set?))
(s/def :dream/remaining (s/coll-of ::axis :kind set?))
(s/def :dream/seeds (s/map-of ::axis ::seed-entry))
(s/def :dream/fever-intensity
  (s/and ::finite-number #(<= 0.0 (double %) 1.0)))
(s/def :dream/world-seed integer?)
(s/def :dream/history (s/coll-of string? :kind vector?))
(s/def ::dream-state
  (s/and (s/keys :req [:dream/phase
                       :dream/beat
                       :dream/recorded
                       :dream/remaining
                       :dream/seeds
                       :dream/fever-intensity
                       :dream/world-seed
                       :dream/history])
         #(contains? #{:dreaming :ready-to-wake} (:dream/phase %))
         #(empty? (set/intersection (:dream/recorded %) (:dream/remaining %)))
         #(= all-axes (set/union (:dream/recorded %) (:dream/remaining %)))
         #(set/subset? (set (keys (:dream/seeds %))) (:dream/recorded %))))
(s/def ::world-seed integer?)
(s/def ::dream-opts (s/keys :opt-un [::world-seed]))
(s/def ::beat :dream/beat)
(s/def ::motif-axis #{:kinturgy :materia :aethel})
(s/def ::sensory-palette
  (s/and (s/coll-of ::non-blank-string :kind vector?) #(pos? (count %))))
(s/def ::target-axes (s/coll-of ::axis :kind vector?))
(s/def ::recorded :dream/recorded)
(s/def ::remaining :dream/remaining)
(s/def ::fever-intensity :dream/fever-intensity)
(s/def ::ready-to-wake? boolean?)
(s/def ::beat-cue-packet
  (s/keys :req-un [::beat
                   ::motif-axis
                   ::sensory-palette
                   ::target-axes
                   ::recorded
                   ::remaining
                   ::fever-intensity
                   ::ready-to-wake?]))
(s/def ::extraction (s/keys :req-un [::axis ::value ::confidence]))
(s/def ::extractions (s/coll-of ::extraction :kind sequential?))
(s/def ::wake-now boolean?)
(s/def ::prose string?)
(s/def ::pacing #{:linger :advance :break})
(s/def ::facet-status #{:untouched :offered :captured :declined})
(s/def ::offered-axes (s/nilable (s/coll-of ::axis)))
(s/def ::declined-axes (s/nilable (s/coll-of ::axis)))
(s/def ::dream-outcome (s/nilable keyword?))
(s/def ::resolution-manner (s/nilable string?))
(s/def ::scene-label (s/nilable (s/or :kw keyword? :text string?)))
(s/def ::dream-thread (s/nilable string?))
(s/def ::new-motifs (s/nilable (s/coll-of string?)))
(s/def ::custom-entailments (s/nilable (s/keys :opt-un [::must-satisfy ::must-forbid])))
(s/def ::turn-output
  (s/keys :req-un [::extractions ::prose]
          :opt-un [::wake-now ::pacing ::scene-label ::dream-thread
                   ::new-motifs ::custom-entailments
                   ::offered-axes ::declined-axes ::dream-outcome ::resolution-manner]))
(s/def ::name ::non-blank-string)
(s/def ::age (s/and int? pos?))
(s/def ::pronouns ::non-blank-string)
(s/def ::identity (s/keys :req-un [::name ::age ::pronouns]))
(s/def ::rank (s/or :canonical station-ranks :custom #{:custom}))
(s/def ::exiled? boolean?)
(s/def ::label ::non-blank-string)
(s/def ::station-detail
  (s/keys :req-un [::rank]
          :opt-un [::exiled? ::label ::must-satisfy ::must-forbid]))
(s/def ::station (s/or :rank station-ranks :detail ::station-detail))
(s/def ::inventory (s/nilable (s/coll-of some?)))
(s/def ::role keyword?)
(s/def ::companion
  (s/nilable
    (s/or :none #{:none}
          :detail (s/keys :opt-un [::name ::role])
          :label ::non-blank-string
          :tag keyword?)))
(s/def ::hidden? boolean?)
(s/def ::boon-item
  (s/or :detail (s/keys :opt-un [::hidden?])
        :tag keyword?
        :label ::non-blank-string))
(s/def ::boons (s/nilable (s/coll-of ::boon-item)))
(s/def ::level ::finite-number)
(s/def ::affinity #{:kinturgy :materia :aethel})
(s/def ::aptitude-val
  (s/or :num ::finite-number
        :semantic (s/keys :req-un [::level] :opt-un [::affinity])))
(s/def ::aptitudes (s/nilable (s/map-of keyword? ::aptitude-val)))
(s/def ::resolved-seeds
  (s/keys :opt-un [::identity
                   ::station
                   ::inventory
                   ::companion
                   ::boons
                   ::aptitudes
                   ::exiled?]))
(s/def ::full-resolved-seeds
  (s/and (s/keys :req-un [::identity
                          ::station
                          ::inventory
                          ::companion
                          ::boons
                          ::aptitudes])
         #(vector? (:inventory %))
         #(vector? (:boons %))
         #(map? (:aptitudes %))))
(s/def ::must-satisfy (s/coll-of keyword? :kind set?))
(s/def ::must-forbid (s/coll-of keyword? :kind set?))
(s/def ::entailments
  (s/and (s/keys :req-un [::must-satisfy ::must-forbid])
         #(empty? (set/intersection (:must-satisfy %) (:must-forbid %)))))
(s/def ::simplex-weight
  (s/and double? #(Double/isFinite %) #(> % 0.0) #(< % 1.0)))
(s/def ::materia ::simplex-weight)
(s/def ::kinturgy ::simplex-weight)
(s/def ::aethel ::simplex-weight)
(s/def ::scale
  (s/and double? #(Double/isFinite %) #(<= 1.0 % 10.0)))
(s/def ::player-sig
  (s/and (s/keys :req-un [::materia ::kinturgy ::aethel ::scale])
         #(<= (Math/abs (- (+ (:materia %) (:kinturgy %) (:aethel %)) 1.0))
              1.0e-9)))
(s/def ::eav-triple (s/tuple keyword? qualified-keyword? some?))
(s/def ::seed-facts
  (s/and (s/coll-of ::eav-triple :kind vector?) #(pos? (count %))))
(s/def ::wake-bundle
  (s/and (s/keys :req [:dream/phase]
                 :req-un [::resolved-seeds
                          ::entailments
                          ::player-sig
                          ::seed-facts])
         #(= :awake (:dream/phase %))
         #(every? (fn [k] (contains? (:resolved-seeds %) k)) all-axes)
         #(some? (get-in % [:resolved-seeds :companion]))
         #(vector? (get-in % [:resolved-seeds :inventory]))
         #(vector? (get-in % [:resolved-seeds :boons]))
         #(map? (get-in % [:resolved-seeds :aptitudes]))))

(s/fdef fever-for-beat
  :args (s/cat :beat :dream/beat)
  :ret :dream/fever-intensity)
(defn- ^:pure fever-for-beat
  "Returns the monotonic fever intensity double associated with beat 1..5."
  [beat]
  (get fever-by-beat beat 0.35))

(s/fdef validate-dream-state
  :args (s/cat :dream-state any?)
  :ret ::dream-state)
(defn- ^:pure validate-dream-state
  "Validates that dream-state is an active, well-formed fever-dream state map.
  Rejects nil, malformed, and already-awake states with structured ex-info."
  [dream-state]
  (when-not (and (map? dream-state) (s/valid? ::dream-state dream-state))
    (throw (ex-info "Invalid or already-awake dream state"
                    {:kind :invalid-dream-state
                     :phase (when (map? dream-state)
                              (:dream/phase dream-state))})))
  dream-state)

(s/fdef validate-extraction
  :args (s/cat :extraction any?)
  :ret ::extraction)
(defn- ^:pure validate-extraction
  "Validates an extraction map {:axis :value :confidence}, guarding numeric
  finiteness on aptitude payloads. Throws ex-info on invalid structure."
  [extraction]
  (when-not (and (map? extraction)
                 (contains? all-axes (:axis extraction))
                 (contains? confidence-rank (:confidence extraction))
                 (contains? extraction :value))
    (throw (ex-info "Invalid dream extraction"
                    {:kind :invalid-dream-extraction
                     :axis (when (map? extraction) (:axis extraction))
                     :confidence (when (map? extraction)
                                   (:confidence extraction))})))
  (when (and (= :aptitudes (:axis extraction)) (map? (:value extraction)))
    (doseq [[_ v] (:value extraction)]
      (cond
        (and (number? v) (not (Double/isFinite (double v))))
        (throw (ex-info "Non-finite aptitude value in dream extraction"
                        {:kind :invalid-dream-extraction
                         :axis :aptitudes}))
        (and (map? v) (number? (:level v)) (not (Double/isFinite (double (:level v)))))
        (throw (ex-info "Non-finite aptitude level in dream extraction"
                        {:kind :invalid-dream-extraction
                         :axis :aptitudes})))))
  extraction)

(s/fdef validate-turn-output
  :args (s/cat :turn-output any?)
  :ret ::turn-output)
(defn- ^:pure validate-turn-output
  "Validates a structured dream turn map {:extractions :wake-now :prose}.
  Throws ex-info with {:kind :invalid-dream-turn} when malformed."
  [turn-output]
  (when-not (and (map? turn-output)
                 (contains? turn-output :extractions)
                 (sequential? (:extractions turn-output))
                 (string? (:prose turn-output))
                 (or (not (contains? turn-output :wake-now))
                     (boolean? (:wake-now turn-output))))
    (throw (ex-info "Invalid dream turn output"
                    {:kind :invalid-dream-turn})))
  turn-output)

(s/fdef next-open-beat
  :args (s/cat :start-beat (s/and int? #(<= 1 % 6))
               :remaining :dream/remaining)
  :ret :dream/beat)
(defn- ^:pure next-open-beat
  "Finds the lowest beat >= start-beat (up to 4) with an unrecorded axis,
  returning 5 when no earlier open beat remains."
  [start-beat remaining]
  (or (first (filter (fn [beat]
                       (some remaining (get beat-schedule beat)))
                     (range start-beat 5)))
      5))

(s/fdef merge-axis-seed
  :args (s/cat :seeds :dream/seeds
               :axis ::axis
               :value ::value
               :confidence ::confidence)
  :ret :dream/seeds)
(defn- ^:pure merge-axis-seed
  "Merges a seed entry into :dream/seeds respecting :explicit > :impression >
  :default precedence, with last-write-wins on equal precedence. For :identity,
  merges partial map updates so naming and age/pronouns given across separate
  turns never erase each other."
  [seeds axis value confidence]
  (let [existing (get seeds axis)
        incoming-rank (get confidence-rank confidence)
        existing-rank (if existing
                        (get confidence-rank (:confidence existing))
                        -1)]
    (if (>= incoming-rank existing-rank)
      (let [merged-val (if (and (= axis :identity) (some? existing) (= incoming-rank existing-rank))
                         (let [old-v (:value existing)
                               old-map (cond
                                         (map? old-v) old-v
                                         (and (string? old-v) (not (string/blank? old-v))) {:name (string/trim old-v)}
                                         :else nil)
                               new-map (cond
                                         (map? value) value
                                         (and (string? value) (not (string/blank? value))) {:name (string/trim value)}
                                         :else nil)]
                           (if (and old-map new-map)
                             (merge old-map (into {} (remove (fn [[_ v]] (nil? v)) new-map)))
                             value))
                         value)]
        (assoc seeds axis {:value merged-val :confidence confidence}))
      seeds)))

(s/fdef deterministic-pick
  :args (s/cat :world-seed integer?
               :salt integer?
               :choices (s/and vector? #(pos? (count %))))
  :ret (s/or :kw keyword? :str ::non-blank-string))
(defn- ^:pure deterministic-pick
  "Deterministically selects an element from choices using promoting integer
  arithmetic on world-seed and salt without global randomness."
  [world-seed salt choices]
  (let [mixed (+' (*' world-seed 2654435761) (*' salt 40503))
        idx (int (mod mixed (count choices)))]
    (nth choices idx)))

(s/fdef default-axis-value
  :args (s/cat :world-seed integer? :axis ::axis)
  :ret (s/or :identity ::identity
             :station ::station
             :inventory ::inventory
             :companion ::companion
             :boons ::boons
             :aptitudes ::aptitudes))
(defn- ^:pure default-axis-value
  "Produces the deterministic seed-derived default value for a single axis."
  [world-seed axis]
  (case axis
    :identity {:name (deterministic-pick world-seed 101 default-names)
               :age (+ 18 (int (mod (+' (*' world-seed 1103515245) 12345) 33)))
               :pronouns "they/them"}
    :station (deterministic-pick world-seed 202 default-stations)
    :inventory []
    :companion :none
    :boons []
    :aptitudes {}))

(s/fdef normalize-identity-value
  :args (s/cat :raw any? :world-seed integer?)
  :ret ::identity)
(defn- ^:pure normalize-identity-value
  "Coerces an explicit or impression identity payload into a canonical map.
  Defaults unspecified pronouns to neutral they/them so internal summaries
  never misgender an unstated character across dream-to-world handoff."
  [raw world-seed]
  (let [base (default-axis-value world-seed :identity)]
    (cond
      (and (string? raw) (not (string/blank? raw)))
      (assoc base :name (string/trim raw) :pronouns "they/them")

      (map? raw)
      {:name (if (and (string? (:name raw)) (not (string/blank? (:name raw))))
               (string/trim (:name raw))
               (:name base))
       :age (if (and (int? (:age raw)) (pos? (:age raw)))
              (:age raw)
              (:age base))
       :pronouns (if (and (string? (:pronouns raw))
                          (not (string/blank? (:pronouns raw))))
                   (string/trim (:pronouns raw))
                   "they/them")}

      :else base)))

(s/fdef normalize-station-value
  :args (s/cat :raw any? :world-seed integer?)
  :ret ::station)
(defn- ^:pure normalize-station-value
  "Crystallizes a station keyword, open background string, detail map, or sensory
  impression into a canonical station rank or open custom background map."
  [raw world-seed]
  (let [impression-map {:royal :noble
                        :royalty :noble
                        :sovereign :noble
                        :aristocrat :noble
                        :crown :noble
                        :silk :gentry
                        :velvet :gentry
                        :wealth :gentry
                        :coin :merchant
                        :ledger :merchant
                        :trade :merchant
                        :wool :commoner
                        :hearth :commoner
                        :humble :commoner
                        :straw :destitute
                        :gutter :destitute
                        :cold :destitute
                        :fallen-noble {:rank :noble :exiled? true}
                        :exiled-noble {:rank :noble :exiled? true}}
        kw-set (fn [xs] (into #{} (filter keyword?) (or xs [])))]
    (cond
      (contains? station-ranks raw) raw

      (and (map? raw)
           (or (contains? station-ranks (:rank raw))
               (contains? #{:royal :royalty :sovereign :aristocrat} (:rank raw))
               (and (string? (:label raw)) (not (string/blank? (:label raw))))
               (seq (kw-set (:must-satisfy raw)))
               (seq (kw-set (:must-forbid raw)))))
      (let [r (cond
                (contains? station-ranks (:rank raw)) (:rank raw)
                (contains? #{:royal :royalty :sovereign :aristocrat} (:rank raw)) :noble
                :else :custom)
            ms (kw-set (:must-satisfy raw))
            mf (set/difference (kw-set (:must-forbid raw)) ms)]
        (cond-> {:rank r}
          (contains? raw :exiled?) (assoc :exiled? (boolean (:exiled? raw)))
          (and (string? (:label raw)) (not (string/blank? (:label raw))))
          (assoc :label (string/trim (:label raw)))
          (seq ms) (assoc :must-satisfy ms)
          (seq mf) (assoc :must-forbid mf)))

      (contains? impression-map raw) (get impression-map raw)

      (and (string? raw) (not (string/blank? raw)))
      {:rank :custom :label (string/trim raw)}

      :else (default-axis-value world-seed :station))))

(s/fdef normalize-inventory-value
  :args (s/cat :raw any?)
  :ret ::inventory)
(defn- ^:pure normalize-inventory-value
  "Coerces an inventory extraction payload into a vector of non-nil items.
  Handles single item maps cleanly before sequential coll? checks."
  [raw]
  (cond
    (or (= :none raw) (false? raw)) []
    (map? raw) [raw]
    (coll? raw) (vec (remove nil? raw))
    (and (string? raw) (not (string/blank? raw)))
    [{:id :keepsake :label (string/trim raw)}]
    (keyword? raw) [raw]
    :else []))

(s/fdef normalize-companion-value
  :args (s/cat :raw any? :conf ::confidence :world-seed integer?)
  :ret ::companion)
(defn- ^:pure normalize-companion-value
  "Crystallizes a companion extraction into :none or a structured companion map."
  [raw conf world-seed]
  (cond
    (or (= :none raw) (= :solitude raw) (= :alone raw) (false? raw))
    :none

    (map? raw)
    (let [raw-label (when (and (string? (:label raw)) (not (string/blank? (:label raw))))
                      (let [trimmed (string/trim (:label raw))
                            comma-idx (string/index-of trimmed ",")]
                        (if (and comma-idx (pos? comma-idx))
                          (string/trim (subs trimmed 0 comma-idx))
                          trimmed)))
          id-name (when (keyword? (:id raw))
                    (let [nm (name (:id raw))]
                      (when (not (string/blank? nm))
                        (string/capitalize nm))))
          chosen-name (cond
                        (and (string? (:name raw)) (not (string/blank? (:name raw))))
                        (string/trim (:name raw))
                        (and (string? raw-label) (not (string/blank? raw-label)))
                        raw-label
                        (and (string? id-name) (not (string/blank? id-name)))
                        id-name
                        :else
                        (deterministic-pick world-seed 303 default-companion-names))]
      (cond-> {:name chosen-name
               :role (if (keyword? (:role raw)) (:role raw) :confidant)}
        (and (string? (:pronouns raw)) (not (string/blank? (:pronouns raw))))
        (assoc :pronouns (string/trim (:pronouns raw)))
        (and (string? (:voice raw)) (not (string/blank? (:voice raw))))
        (assoc :voice (string/trim (:voice raw)))))

    (and (string? raw) (not (string/blank? raw)))
    {:name (if (= :explicit conf)
             (string/trim raw)
             (deterministic-pick world-seed 303 default-companion-names))
     :role :confidant}

    (keyword? raw)
    {:name (deterministic-pick world-seed 303 default-companion-names)
     :role raw}

    :else :none))

(s/fdef normalize-boon-entry
  :args (s/cat :entry any?)
  :ret ::boon-item)
(defn- ^:pure normalize-boon-entry
  "Normalizes a boon specification into a structured boon map while preserving
  rich tangible capability fields (:label, :capability, :trigger-tags, :domain,
  :dice-delta, :sensory) and stripping ubiquitous ambient building tags from
  :trigger-tags."
  [entry]
  (cond
    (map? entry)
    (let [raw-tags (:trigger-tags entry)
          clean-tags (when (coll? raw-tags)
                       (->> raw-tags
                            (filter keyword?)
                            (remove #(contains? ubiquitous-ambient-tags (keyword (name %))))
                            set))
          raw-delta (or (:dice-delta entry) (:delta entry))
          clean-delta (when (and (number? raw-delta) (Double/isFinite (double raw-delta)))
                        (max 1 (min 6 (long (Math/round (double raw-delta))))))]
      (cond-> (-> entry
                  (dissoc :trigger-tags)
                  (assoc :id (if (keyword? (:id entry)) (:id entry) :awakened-boon))
                  (assoc :tier (if (keyword? (:tier entry)) (:tier entry) :minor))
                  (assoc :hidden? (boolean (:hidden? entry))))
        (and (string? (:label entry)) (not (string/blank? (:label entry))))
        (assoc :label (string/trim (:label entry)))
        (and (string? (:capability entry)) (not (string/blank? (:capability entry))))
        (assoc :capability (string/trim (:capability entry)))
        (and (string? (:sensory entry)) (not (string/blank? (:sensory entry))))
        (assoc :sensory (string/trim (:sensory entry)))
        (seq clean-tags)
        (assoc :trigger-tags clean-tags)
        (some? clean-delta)
        (assoc :dice-delta clean-delta)
        (keyword? (:domain entry))
        (assoc :domain (:domain entry))))

    (keyword? entry)
    {:id entry :tier :minor :hidden? false}

    (and (string? entry) (not (string/blank? entry)))
    {:id :custom-boon :label (string/trim entry) :tier :minor :hidden? false}

    :else
    {:id :awakened-boon :tier :minor :hidden? false}))

(s/fdef normalize-boons-value
  :args (s/cat :raw any? :conf ::confidence)
  :ret ::boons)
(defn- ^:pure normalize-boons-value
  "Coerces a boons extraction payload into a vector of normalized boon maps."
  [raw conf]
  (cond
    (or (= :none raw) (= :mortal raw) (false? raw)) []
    (map? raw) [(normalize-boon-entry raw)]
    (coll? raw) (mapv normalize-boon-entry (remove nil? raw))
    (= :impression conf) [{:id :faint-spark :tier :minor :hidden? true}]
    :else [(normalize-boon-entry raw)]))

(s/fdef normalize-aptitudes-value
  :args (s/cat :raw any?)
  :ret ::aptitudes)
(defn- ^:pure normalize-aptitudes-value
  "Normalizes an aptitudes payload into a map of keyword to finite number or
  semantic {:level num :affinity kw} entry."
  [raw]
  (cond
    (map? raw)
    (reduce-kv
      (fn [acc k v]
        (cond
          (and (number? v) (not (Double/isFinite (double v))))
          (throw (ex-info "Non-finite aptitude value"
                          {:kind :invalid-dream-state :axis :aptitudes}))

          (and (map? v) (number? (:level v)) (not (Double/isFinite (double (:level v)))))
          (throw (ex-info "Non-finite aptitude level"
                          {:kind :invalid-dream-state :axis :aptitudes}))

          (not (keyword? k)) acc

          (map? v)
          (let [lvl (if (number? (:level v)) (:level v) 1)
                aff (:affinity v)]
            (assoc acc k (if (contains? #{:kinturgy :materia :aethel} aff)
                           {:level lvl :affinity aff}
                           lvl)))

          :else
          (assoc acc k (if (number? v) v 1))))
      {}
      raw)

    (coll? raw)
    (into {} (keep (fn [k] (when (keyword? k) [k 1])) raw))

    (keyword? raw) {raw 1}
    (and (string? raw) (not (string/blank? raw))) {:instinct 1}
    :else {}))

(s/fdef resolve-single-axis
  :args (s/cat :world-seed integer?
               :axis ::axis
               :entry (s/nilable ::seed-entry))
  :ret (s/or :identity ::identity
             :station ::station
             :inventory ::inventory
             :companion ::companion
             :boons ::boons
             :aptitudes ::aptitudes))
(defn- ^:pure resolve-single-axis
  "Resolves a single axis from its stored extraction entry or deterministic
  world-seed default, crystallizing :impression payloads cleanly."
  [world-seed axis entry]
  (let [v (:value entry)
        conf (:confidence entry)]
    (if (or (nil? entry) (nil? v))
      (default-axis-value world-seed axis)
      (case axis
        :identity (normalize-identity-value v world-seed)
        :station (normalize-station-value v world-seed)
        :inventory (normalize-inventory-value v)
        :companion (normalize-companion-value v conf world-seed)
        :boons (normalize-boons-value v conf)
        :aptitudes (normalize-aptitudes-value v)))))

(s/fdef resolve-all-seeds
  :args (s/cat :dream-state ::dream-state)
  :ret ::full-resolved-seeds)
(defn- ^:pure resolve-all-seeds
  "Resolves all six genesis axes into canonical waking seed values."
  [dream-state]
  (let [seed (:dream/world-seed dream-state)
        stored (:dream/seeds dream-state)]
    {:identity (resolve-single-axis seed :identity (:identity stored))
     :station (resolve-single-axis seed :station (:station stored))
     :inventory (resolve-single-axis seed :inventory (:inventory stored))
     :companion (resolve-single-axis seed :companion (:companion stored))
     :boons (resolve-single-axis seed :boons (:boons stored))
     :aptitudes (resolve-single-axis seed :aptitudes (:aptitudes stored))}))

(s/fdef station-entailments
  :args (s/cat :station (s/nilable ::station) :top-exiled? boolean?)
  :ret ::entailments)
(defn- ^:pure station-entailments
  "Compiles social station (canonical rank or open LLM-authored background map)
  and optional exile state into disjoint entailments."
  [station top-exiled?]
  (if (nil? station)
    {:must-satisfy #{} :must-forbid #{}}
    (let [rank (if (map? station) (:rank station) station)
          exiled? (boolean (or top-exiled?
                               (and (map? station) (:exiled? station))))
          custom? (and (map? station) (= :custom rank))
          _ (when-not (or custom? (contains? station-ranks rank))
              (throw (ex-info "Unrecognized station rank in resolved seeds"
                              {:kind :invalid-resolved-seeds :station station})))
          base (if custom?
                 {:must-satisfy #{} :must-forbid #{}}
                 (case rank
                   :noble
                   (if exiled?
                     {:must-satisfy #{:rough-shelter :sign-of-former-rank}
                      :must-forbid #{:palace-suite}}
                     {:must-satisfy #{:private-quarters
                                      :fine-linens
                                      :dedicated-attendant}
                      :must-forbid #{:alley :straw-mat :unattended}})

                   (:merchant :gentry)
                   {:must-satisfy #{:clean-chamber :woven-bedding :attendant-present}
                    :must-forbid #{:alley :gutter}}

                   :commoner
                   {:must-satisfy #{:humble-shelter :hearth-or-cot}
                    :must-forbid #{:palace-suite}}

                   (:destitute :urchin)
                   {:must-satisfy #{:rough-shelter}
                    :must-forbid #{:silk-canopy :noble-retinue}}))
          extra-sat (into #{} (filter keyword?) (when (map? station) (:must-satisfy station)))
          extra-forb (into #{} (filter keyword?) (when (map? station) (:must-forbid station)))
          sat (set/union (:must-satisfy base) extra-sat)
          forb (set/difference (set/union (:must-forbid base) extra-forb) sat)]
      {:must-satisfy sat :must-forbid forb})))

(s/fdef aptitude-simplex-deltas
  :args (s/cat :aptitudes ::aptitudes)
  :ret (s/tuple ::finite-number ::finite-number ::finite-number))
(defn- ^:pure aptitude-simplex-deltas
  "Accumulates bounded Materia, Kinturgy, and Aethel simplex deltas from
  resolved player aptitudes, preferring explicit LLM-assigned :affinity."
  [aptitudes]
  (reduce-kv
    (fn [[dm dk da] k v]
      (let [w (if (map? v) (or (:level v) 1) v)
            aff (when (map? v) (:affinity v))
            cw (min 5.0 (Math/abs (double w)))
            step (* 0.05 cw)]
        (cond
          (= :kinturgy aff) [dm (+ dk step) da]
          (= :materia aff)  [(+ dm step) dk da]
          (= :aethel aff)   [dm dk (+ da step)]
          (contains? #{:kinturgy :combat :blade :heat :will} k)
          [dm (+ dk step) da]
          (contains? #{:materia :craft :stone :body :endurance} k)
          [(+ dm step) dk da]
          (contains? #{:aethel :lore :spirit :speech :mind} k)
          [dm dk (+ da step)]
          :else
          (case (int (mod (hash k) 3))
            0 [(+ dm step) dk da]
            1 [dm (+ dk step) da]
            [dm dk (+ da step)]))))
    [0.0 0.0 0.0]
    (or aptitudes {})))

(s/fdef aptitude-scale-boost
  :args (s/cat :aptitudes ::aptitudes)
  :ret ::finite-number)
(defn- ^:pure aptitude-scale-boost
  "Computes additive scale elevation from extraordinary mastery aptitudes
  (level >= 4), allowing an apex martial, mental, or social master to cross
  into asymmetric stakes (>= 7.0) even without a flashy magical boon."
  [aptitudes]
  (min 5.5
       (reduce-kv
         (fn [acc _ raw]
           (let [lvl (double (if (map? raw) (or (:level raw) 1) (if (number? raw) raw 1)))
                 step (cond
                        (>= lvl 6.0) 3.5
                        (>= lvl 5.0) 2.5
                        (>= lvl 4.0) 1.5
                        :else 0.0)]
             (+ acc step)))
         0.0
         (or aptitudes {}))))

(s/fdef boon-scale-boost
  :args (s/cat :boons ::boons :explicit-boons? boolean?)
  :ret ::finite-number)
(defn- ^:pure boon-scale-boost
  "Computes the additive scale elevation contributed by seeded boons."
  [boons explicit-boons?]
  (if (and explicit-boons? (seq boons))
    (reduce
      (fn [acc boon]
        (let [tier (:tier boon)
              step (cond
                     (or (:op? boon)
                         (= :op tier)
                         (= :overpowered tier)) 6.0
                     (= :mythic tier) 4.5
                     (= :major tier) 1.5
                     :else 0.5)]
          (+ acc step)))
      0.0
      boons)
    0.0))

(s/fdef derive-player-sig
  :args (s/cat :world-seed integer?
               :resolved-seeds ::full-resolved-seeds
               :explicit-boons? boolean?)
  :ret ::player-sig)
(defn- ^:pure derive-player-sig
  "Derives a normalized S1-compatible simplex signature {:materia :kinturgy
  :aethel :scale} with strictly positive weights summing to 1.0 and scale in
  [1.0, 10.0] (baseline 3.0, elevated up to 9.0 for OP/mythic boons or apex mastery)."
  [world-seed resolved-seeds explicit-boons?]
  (let [j-m (* 0.01 (int (mod (+' (*' world-seed 17) 3) 15)))
        j-k (* 0.01 (int (mod (+' (*' world-seed 31) 7) 15)))
        j-a (* 0.01 (int (mod (+' (*' world-seed 47) 11) 15)))
        station (:station resolved-seeds)
        rank (if (map? station) (:rank station) station)
        st-m (case rank (:commoner :merchant) 0.10 0.0)
        st-k (case rank (:destitute :urchin) 0.10 0.0)
        st-a (case rank (:noble :gentry) 0.10 0.0)
        apts (:aptitudes resolved-seeds)
        [dm dk da] (aptitude-simplex-deltas apts)
        boons (:boons resolved-seeds)
        boon-m (min 1.5 (* 0.15 (count (filter #(= :materia (:affinity %)) boons))))
        boon-k (min 1.5 (* 0.15 (count (filter #(= :kinturgy (:affinity %)) boons))))
        boon-a (min 1.5 (* 0.15 (count (filter #(= :aethel (:affinity %)) boons))))
        raw-m (+ 1.0 j-m st-m (min 1.5 dm) boon-m)
        raw-k (+ 1.0 j-k st-k (min 1.5 dk) boon-k)
        raw-a (+ 1.0 j-a st-a (min 1.5 da) boon-a)
        total (+ raw-m raw-k raw-a)
        m (/ raw-m total)
        k (/ raw-k total)
        a (- 1.0 (+ m k))
        scale (max 1.0 (min 9.0 (+ 3.0
                                   (boon-scale-boost boons explicit-boons?)
                                   (aptitude-scale-boost apts))))]
    {:materia m :kinturgy k :aethel a :scale scale}))

(s/fdef explicit-known-self
  :args (s/cat :dream-state ::dream-state)
  :ret (s/coll-of #{:name} :kind set?))
(defn- ^:pure explicit-known-self
  "Returns #{:name} only when the player explicitly supplied a non-blank name
  during the dream; otherwise returns #{}."
  [dream-state]
  (let [entry (get-in dream-state [:dream/seeds :identity])
        v (:value entry)]
    (if (and (= :explicit (:confidence entry))
             (or (and (string? v) (not (string/blank? v)))
                 (and (map? v)
                      (string? (:name v))
                      (not (string/blank? (:name v))))))
      #{:name}
      #{})))

(s/fdef indexed-seed-facts
  :args (s/cat :ns-name ::non-blank-string
               :id-prefix ::non-blank-string
               :owner-attr qualified-keyword?
               :spec-attr qualified-keyword?
               :items (s/coll-of some?))
  :ret (s/coll-of ::eav-triple :kind vector?))
(defn- ^:pure indexed-seed-facts
  "Builds indexed [eid owner :player] and [eid spec item] EAV triples for a
  collection of resolved items or boons."
  [ns-name id-prefix owner-attr spec-attr items]
  (vec (mapcat (fn [idx item]
                 (let [eid (keyword ns-name (str id-prefix idx))]
                   [[eid owner-attr :player]
                    [eid spec-attr item]]))
               (range)
               items)))

(s/fdef companion-seed-facts
  :args (s/cat :companion ::companion)
  :ret (s/coll-of ::eav-triple :kind vector?))
(defn- ^:pure companion-seed-facts
  "Builds companion EAV triples when a companion is present, or returns an
  empty vector when companion is nil or :none."
  [companion]
  (if (and (some? companion) (not= :none companion))
    [[:companion-0 :entity/kind :companion]
     [:companion-0 :companion/name (if (map? companion)
                                     (:name companion)
                                     (str companion))]
     [:companion-0 :companion/role (if (map? companion)
                                     (:role companion)
                                     :confidant)]
     [:companion-0 :companion/bound-to :player]]
    []))

(s/fdef default-boon-delta
  :args (s/cat :tier (s/nilable keyword?) :op? (s/nilable boolean?))
  :ret pos-int?)
(defn- ^:pure default-boon-delta
  "Maps a boon tier keyword into a bounded integer stakes modifier delta."
  [tier op?]
  (cond
    (or (true? op?) (= :op tier) (= :overpowered tier)) 5
    (= :mythic tier) 4
    (= :major tier) 3
    :else 2))

(s/fdef boon-effect-seed-facts
  :args (s/cat :boons ::boons)
  :ret (s/coll-of ::eav-triple :kind vector?))
(defn- ^:pure boon-effect-seed-facts
  "Compiles any dream boon carrying non-empty :trigger-tags into a live O'Doyle
  conditional effect entity [:eff/boon-i ...] so world/evaluate-effects and
  Simula's Active-Predicate Binder activate it automatically across play."
  [boons]
  (vec
    (mapcat
      (fn [idx boon]
        (let [tags (when (map? boon)
                     (into #{} (filter keyword?) (:trigger-tags boon)))]
          (when (seq tags)
            (let [eff-eid (keyword "eff" (str "boon-" idx))
                  sorted-tags (vec (sort tags))
                  when-expr (if (= 1 (count sorted-tags))
                              [:locale-tag (first sorted-tags)]
                              (into [:any-of] (mapv #(vector :locale-tag %) sorted-tags)))
                  dom (or (when (keyword? (:domain boon)) (:domain boon))
                          (when (keyword? (:affinity boon)) (:affinity boon))
                          :aethel)
                  delta (if (integer? (:dice-delta boon))
                          (max 1 (min 6 (long (:dice-delta boon))))
                          (default-boon-delta (:tier boon) (:op? boon)))
                  cue (or (when (and (string? (:sensory boon)) (not (string/blank? (:sensory boon))))
                            (string/trim (:sensory boon)))
                          (when (and (string? (:capability boon)) (not (string/blank? (:capability boon))))
                            (string/trim (:capability boon)))
                          (when (and (string? (:label boon)) (not (string/blank? (:label boon))))
                            (string/trim (:label boon)))
                          "an unmistakable physical edge answers your touch")]
              [[eff-eid :effect/owner :player]
               [eff-eid :effect/when when-expr]
               [eff-eid :effect/grants {:domain dom
                                        :delta delta
                                        :sensory-cue cue}]]))))
      (range)
      (or boons []))))

(s/fdef build-seed-facts
  :args (s/cat :resolved-seeds ::full-resolved-seeds
               :entailments ::entailments
               :player-sig ::player-sig
               :known-self (s/coll-of #{:name} :kind set?))
  :ret ::seed-facts)
(defn- ^:pure build-seed-facts
  "Compiles resolved seeds, entailments, player signature, and amnesia state
  into a non-empty vector of [eid attr val] triples ready for ECS assertion."
  [resolved-seeds entailments player-sig known-self]
  (let [ident (:identity resolved-seeds)
        station (:station resolved-seeds)
        rank (if (map? station) (:rank station) station)
        exiled? (and (map? station) (true? (:exiled? station)))
        aptitudes (:aptitudes resolved-seeds)
        base-facts [[:player :player/amnesia-locked? true]
                    [:player :player/bodily-state :fever-weak]
                    [:player :entity/posture :lying]
                    [:player :player/knows-algebra-terms? false]
                    [:player :player/known-self known-self]
                    [:player :algebra/sig player-sig]
                    [:player :identity/name (:name ident)]
                    [:player :identity/age (:age ident)]
                    [:player :identity/pronouns (:pronouns ident)]
                    [:player :player/station rank]
                    [:world :seed/entailments entailments]]
        exile-facts (if exiled? [[:player :player/exiled? true]] [])
        bg-facts (if (and (map? station) (string? (:label station)) (not (string/blank? (:label station))))
                   [[:player :player/background (:label station)]]
                   [])
        item-facts (indexed-seed-facts "item" "keepsake-" :item/owner :item/spec
                                       (:inventory resolved-seeds))
        comp-facts (companion-seed-facts (:companion resolved-seeds))
        boon-facts (indexed-seed-facts "boon" "seed-" :boon/owner :boon/spec
                                       (:boons resolved-seeds))
        boon-eff-facts (boon-effect-seed-facts (:boons resolved-seeds))
        apt-facts (if (seq aptitudes)
                    [[:player :player/aptitudes aptitudes]]
                    [])]
    (into [] (concat base-facts exile-facts bg-facts item-facts
                     comp-facts boon-facts boon-eff-facts apt-facts))))

(s/fdef new-dream-state
  :args (s/cat :opts (s/? (s/nilable ::dream-opts)))
  :ret ::dream-state)
(defn ^:pure new-dream-state
  "Constructs the initial immutable Beat-1 fever-dream state. Accepts nil or
  an options map with optional integer :world-seed (default 42)."
  ([] (new-dream-state nil))
  ([opts]
   (when (and (some? opts) (not (map? opts)))
     (throw (ex-info "Dream options must be nil or a map"
                     {:kind :invalid-dream-opts})))
   (let [seed (if (and (map? opts) (contains? opts :world-seed))
                (:world-seed opts)
                42)]
     (when-not (integer? seed)
       (throw (ex-info "World seed must be an integer"
                       {:kind :invalid-dream-opts :world-seed seed})))
     {:dream/phase :dreaming
      :dream/beat 1
      :dream/recorded #{}
      :dream/remaining all-axes
      :dream/facet-states (zipmap all-axes (repeat :untouched))
      :dream/outcome :pending
      :dream/seeds {}
      :dream/fever-intensity 1.0
      :dream/world-seed seed
      :dream/history []})))

(s/fdef beat-cue
  :args (s/cat :dream-state ::dream-state)
  :ret ::beat-cue-packet)
(defn ^:pure beat-cue
  "Computes the diegetic sensory cue packet for the current fever-dream beat.
  Filters :target-axes to unrecorded axes and flags :ready-to-wake? when no
  axes remain, beat reaches 5, or the state phase is :ready-to-wake."
  [dream-state]
  (let [st (validate-dream-state dream-state)
        beat (:dream/beat st)
        remaining (:dream/remaining st)
        cue (get beat-sensory-cues beat)
        targets (vec (filter remaining (get beat-schedule beat [])))
        ready? (boolean (or (= :ready-to-wake (:dream/phase st))
                            (= 5 beat)
                            (empty? remaining)))]
    {:beat beat
     :motif-axis (:motif-axis cue)
     :sensory-palette (:sensory-palette cue)
     :target-axes targets
     :recorded (:dream/recorded st)
     :remaining remaining
     :fever-intensity (:dream/fever-intensity st)
     :ready-to-wake? ready?}))

(s/fdef record-choice
  :args (s/cat :dream-state ::dream-state :extraction ::extraction)
  :ret ::dream-state)
(defn ^:pure record-choice
  "Records a validated axis extraction respecting confidence precedence
  (:explicit > :impression > :default), updates recorded/remaining sets, and
  advances :dream/beat and :dream/fever-intensity monotonically while skipping
  already-filled beats."
  [dream-state extraction]
  (let [st (validate-dream-state dream-state)
        {:keys [axis value confidence]} (validate-extraction extraction)
        new-seeds (merge-axis-seed (:dream/seeds st) axis value confidence)
        new-recorded (conj (:dream/recorded st) axis)
        new-remaining (disj (:dream/remaining st) axis)
        new-beat (next-open-beat (:dream/beat st) new-remaining)
        new-phase (if (or (= 5 new-beat) (empty? new-remaining))
                    :ready-to-wake
                    (:dream/phase st))]
    (assoc st
           :dream/phase new-phase
           :dream/beat new-beat
           :dream/recorded new-recorded
           :dream/remaining new-remaining
           :dream/seeds new-seeds
           :dream/fever-intensity (fever-for-beat new-beat))))

(s/fdef merge-custom-entailments
  :args (s/cat :existing (s/nilable ::custom-entailments)
               :incoming (s/nilable ::custom-entailments))
  :ret ::entailments)
(defn- ^:pure merge-custom-entailments
  "Merges open LLM-synthesized waking entailments while guaranteeing strict disjointness."
  [existing incoming]
  (let [kw-set (fn [xs] (into #{} (filter keyword?) (or xs [])))
        sat (set/union (kw-set (:must-satisfy existing))
                       (kw-set (:must-satisfy incoming)))
        forb (set/difference (set/union (kw-set (:must-forbid existing))
                                        (kw-set (:must-forbid incoming)))
                             sat)]
    {:must-satisfy sat :must-forbid forb}))

(s/fdef apply-dream-turn
  :args (s/cat :dream-state ::dream-state :turn-output ::turn-output)
  :ret ::dream-state)
(defn ^:pure apply-dream-turn
  "Applies a structured dream turn {:extractions :wake-now :prose :pacing :scene-label
  :dream-thread :new-motifs :custom-entailments :offered-axes :declined-axes
  :dream-outcome :resolution-manner}. Supports backwards-compatible beat progression
  and dynamic-length playable dream exploration with :untouched -> :offered ->
  :captured | :declined facet pull tracking."
  [dream-state turn-output]
  (let [st (validate-dream-state dream-state)
        {:keys [extractions wake-now prose pacing scene-label dream-thread
                new-motifs custom-entailments offered-axes declined-axes
                dream-outcome resolution-manner]} (validate-turn-output turn-output)
        linger? (= :linger pacing)
        break? (or (true? wake-now) (= :break pacing))
        after-extract
        (if linger?
          (reduce (fn [acc ext]
                    (let [{:keys [axis value confidence]} (validate-extraction ext)]
                      (assoc acc
                             :dream/seeds (merge-axis-seed (:dream/seeds acc) axis value confidence)
                             :dream/recorded (conj (:dream/recorded acc) axis)
                             :dream/remaining (disj (:dream/remaining acc) axis))))
                  st
                  extractions)
          (reduce record-choice st extractions))
        valid-offered (filter #(contains? all-axes %) (or offered-axes []))
        valid-declined (filter #(contains? all-axes %) (or declined-axes []))
        extracted-axes (into #{} (map :axis) extractions)
        after-decline
        (reduce (fn [acc ax]
                  (if (contains? (:dream/seeds acc) ax)
                    acc
                    (assoc acc
                           :dream/recorded (conj (:dream/recorded acc) ax)
                           :dream/remaining (disj (:dream/remaining acc) ax))))
                after-extract
                valid-declined)
        base-facets (or (:dream/facet-states after-decline)
                        (reduce (fn [m ax]
                                  (assoc m ax (if (contains? (:dream/recorded after-decline) ax)
                                                :captured
                                                :untouched)))
                                {}
                                all-axes))
        facets-after-offered (reduce (fn [m ax]
                                       (if (= :untouched (get m ax :untouched))
                                         (assoc m ax :offered)
                                         m))
                                     base-facets
                                     valid-offered)
        facets-after-declined (reduce (fn [m ax]
                                        (if (= :captured (get m ax))
                                          m
                                          (assoc m ax :declined)))
                                      facets-after-offered
                                      valid-declined)
        next-facets (reduce (fn [m ax] (assoc m ax :captured))
                            facets-after-declined
                            extracted-axes)
        after-skip (if (and (not linger?)
                            (empty? extractions)
                            (empty? valid-declined)
                            (not break?)
                            (< (:dream/beat after-decline) 5))
                     (let [nb (next-open-beat (inc (:dream/beat after-decline))
                                              (:dream/remaining after-decline))]
                       (assoc after-decline
                              :dream/beat nb
                              :dream/fever-intensity (fever-for-beat nb)))
                     after-decline)
        hist (conj (:dream/history after-skip) prose)
        bounded-hist (if (> (count hist) max-history-entries)
                       (subvec hist (- (count hist) max-history-entries))
                       hist)
        prev-scene (:dream/scene after-skip)
        next-scene (or scene-label prev-scene)
        scene-shifted? (and linger? (some? prev-scene) (some? scene-label) (not= prev-scene scene-label))
        after-scene-beat (if scene-shifted?
                           (let [nb (min 4 (inc (:dream/beat after-skip)))]
                             (assoc after-skip
                                    :dream/beat nb
                                    :dream/fever-intensity (fever-for-beat nb)))
                           after-skip)
        turns-in-scene (if (= next-scene prev-scene)
                         (inc (long (or (:dream/turns-in-scene after-scene-beat) 0)))
                         1)
        merged-motifs (let [clean (filter #(and (string? %) (not (string/blank? %))) (or new-motifs []))]
                        (if (seq clean)
                          (vec (take-last 16 (concat (or (:dream/motifs after-scene-beat) []) clean)))
                          (:dream/motifs after-scene-beat)))
        merged-ent (when (or (:dream/custom-entailments after-scene-beat) custom-entailments)
                     (merge-custom-entailments (:dream/custom-entailments after-scene-beat)
                                               custom-entailments))
        explicit-stay? (contains? #{:linger :advance} pacing)
        ready? (if explicit-stay?
                 false
                 (or break?
                     (empty? (:dream/remaining after-scene-beat))
                     (= 5 (:dream/beat after-scene-beat))))
        next-phase (cond
                     break? :ready-to-wake
                     explicit-stay? :dreaming
                     ready? :ready-to-wake
                     :else (:dream/phase after-scene-beat))
        next-outcome (cond
                       (contains? #{:beaten :forced-awake} dream-outcome) dream-outcome
                       (and break? (= :pending (or (:dream/outcome after-scene-beat) :pending)))
                       (if (>= (count (:dream/recorded after-scene-beat)) 3) :beaten :forced-awake)
                       :else (or (:dream/outcome after-scene-beat) :pending))]
    (cond-> (assoc after-scene-beat
                   :dream/history bounded-hist
                   :dream/phase next-phase
                   :dream/facet-states next-facets
                   :dream/outcome next-outcome)
      (or (some? pacing) (some? (:dream/turn-count after-scene-beat)))
      (assoc :dream/turn-count (inc (long (or (:dream/turn-count after-scene-beat) 0))))
      (some? next-scene)
      (assoc :dream/scene next-scene
             :dream/turns-in-scene turns-in-scene)
      (and (string? dream-thread) (not (string/blank? dream-thread)))
      (assoc :dream/thread dream-thread)
      (and (string? resolution-manner) (not (string/blank? resolution-manner)))
      (assoc :dream/resolution-manner (string/trim resolution-manner))
      (seq merged-motifs)
      (assoc :dream/motifs merged-motifs)
      merged-ent
      (assoc :dream/custom-entailments merged-ent))))

(s/fdef compile-entailments
  :args (s/cat :resolved-seeds ::resolved-seeds)
  :ret ::entailments)
(defn ^:pure compile-entailments
  "Deterministically compiles resolved seeds into disjoint Turn-1 entailments
  {:must-satisfy #{...} :must-forbid #{...}} enforcing Invariant #9."
  [resolved-seeds]
  (when-not (map? resolved-seeds)
    (throw (ex-info "Resolved seeds must be a map"
                    {:kind :invalid-resolved-seeds})))
  (let [st-ent (station-entailments (:station resolved-seeds)
                                    (boolean (:exiled? resolved-seeds)))
        companion (:companion resolved-seeds)
        comp-sat (if (and (contains? resolved-seeds :companion)
                          (some? companion)
                          (not= :none companion))
                   #{:companion-physically-present}
                   #{})
        comp-forb (cond
                    (and (contains? resolved-seeds :companion)
                         (= :none companion))
                    #{:unrequested-companion}
                    (and (contains? resolved-seeds :companion)
                         (some? companion))
                    #{:companion-absent}
                    :else #{})
        inv (:inventory resolved-seeds)
        inv-non-empty? (and (coll? inv) (boolean (seq inv)))
        inv-sat (if inv-non-empty? #{:keepsake-within-reach} #{})
        inv-forb (if inv-non-empty? #{:empty-handed-wake} #{})
        boons (:boons resolved-seeds)
        hidden-boon? (and (coll? boons)
                          (boolean (some #(and (map? %) (true? (:hidden? %)))
                                         boons)))
        boon-sat (if hidden-boon? #{:dormant-boon-concealed} #{})
        boon-forb (if hidden-boon? #{:unprovoked-persecution} #{})]
    (let [sat (set/union (:must-satisfy st-ent) comp-sat inv-sat boon-sat)
          forb (set/difference (set/union (:must-forbid st-ent) comp-forb inv-forb boon-forb) sat)]
      {:must-satisfy sat :must-forbid forb})))

(s/fdef wake-up
  :args (s/cat :dream-state ::dream-state)
  :ret ::wake-bundle)
(defn ^:pure wake-up
  "Terminal transition that resolves all unrecorded and impression axes
  deterministically from :dream/world-seed, derives a normalized S1-compatible
  simplex signature, locks permanent retrograde amnesia, compiles Turn-1
  entailments, and emits the waking ECS hand-off bundle."
  [dream-state]
  (let [st (validate-dream-state dream-state)
        resolved (resolve-all-seeds st)
        seeded-boons? (contains? #{:explicit :impression}
                                 (get-in st [:dream/seeds :boons :confidence]))
        player-sig (derive-player-sig (:dream/world-seed st)
                                      resolved
                                      seeded-boons?)
        base-ent (compile-entailments resolved)
        entailments (if-let [custom (:dream/custom-entailments st)]
                      (merge-custom-entailments base-ent custom)
                      base-ent)
        known-self (explicit-known-self st)
        raw-outcome (:dream/outcome st)
        outcome (if (contains? #{:beaten :forced-awake} raw-outcome) raw-outcome :beaten)
        forced? (= :forced-awake raw-outcome)
        base-facts (build-seed-facts resolved entailments player-sig known-self)
        bodily-facts (if forced?
                       (mapv (fn [t]
                               (if (= [:player :player/bodily-state :fever-weak] t)
                                 [:player :player/bodily-state :fever-bound]
                                 t))
                             base-facts)
                       base-facts)
        manner (:dream/resolution-manner st)
        dream-meta-facts (cond-> [[:player :dream/outcome outcome]
                                  [:player :dream/beat-fever? (= :beaten outcome)]
                                  [:player :dream/fever-discovered? false]]
                           (and (string? manner) (not (string/blank? manner)))
                           (conj [:player :dream/resolution-manner (string/trim manner)]))
        seed-facts (into bodily-facts dream-meta-facts)]
    {:dream/phase :awake
     :resolved-seeds resolved
     :entailments entailments
     :player-sig player-sig
     :seed-facts seed-facts}))
