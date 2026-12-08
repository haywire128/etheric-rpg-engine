(ns aethel.simula
  "Pure functional world-building engine implementing the five-axis Simula taxonomy,
  1-of-N candidate diversification, active-predicate EAV binding, lazy catch-up
  projection, and pre-commit Double-Critic verification."
  (:require [clojure.set :as cset]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def canonical-axes
  "The five orthogonal taxonomy axes spanning the Simula world graph."
  #{:geography :factions :economy :social-strata :tensions})

(def expansion-modes
  "Supported expansion request modes for deterministic world-weaving packets."
  #{:aot-taxonomy :jit-locale :forger-deepen :lazy-catchup})

(def default-complexification-level
  "Default complexification tier applied when omitted from taxonomy options."
  3)

(def default-world-seed
  "Default deterministic seed applied when omitted from taxonomy options."
  42)

(def mka-sum-tolerance
  "Maximum permitted deviation from 1.0 for normalized M/K/A simplex sums."
  1.0e-9)

(def clone-similarity-threshold
  "Maximum permitted Jaccard similarity against sibling trait sets before clone rejection."
  0.85)

(def contradiction-bonus
  "Ranking bonus awarded to tension-paired candidates at complexification level 3 or above."
  0.15)

(def day-minutes
  "Minutes in one simulated day, serving as the lazy catch-up activation threshold."
  1440)

(def week-minutes
  "Minutes in one simulated week, separating :days from :weeks catch-up bands."
  10080)

(def season-minutes
  "Minutes in one simulated ninety-day season, separating :weeks from :seasons bands."
  129600)

(s/def ::non-blank-string
  (s/and string? #(not (string/blank? %))))

(s/def ::finite-number
  (s/and number? #(Double/isFinite (double %))))

(s/def ::unit-double
  (s/and ::finite-number #(<= 0.0 (double %) 1.0)))

(s/def ::non-neg-double
  (s/and ::finite-number #(>= (double %) 0.0)))

(s/def ::axis canonical-axes)

(s/def ::mode expansion-modes)

(s/def ::complexification-level (s/int-in 1 6))

(s/def ::world-seed integer?)

(s/def ::path-id
  (s/or :kw keyword?
        :vec (s/and vector? #(pos? (count %)) (s/coll-of keyword? :kind vector?))
        :str ::non-blank-string))

(s/def ::parent-path ::path-id)

(s/def ::trait-set (s/coll-of keyword? :kind set?))

(s/def ::traits ::trait-set)

(s/def ::tension-pair (s/nilable (s/coll-of keyword?)))

(s/def ::sibling-trait-sets (s/coll-of ::trait-set))

(s/def ::must-satisfy ::trait-set)

(s/def ::must-forbid ::trait-set)

(s/def ::entailments-input
  (s/keys :opt-un [::must-satisfy ::must-forbid]))

(s/def :seed/entailments
  (s/keys :req-un [::must-satisfy ::must-forbid]))

(s/def ::entailments ::entailments-input)

(s/def ::active-predicates (s/coll-of keyword?))

(s/def ::stale-delta-min integer?)

(s/def ::existing-siblings
  (s/coll-of (s/or :trait-set ::trait-set
                   :candidate (s/keys :req-un [::traits]))))

(s/def :simula/complexification ::complexification-level)

(s/def :simula/world-seed ::world-seed)

(s/def :simula/axes (s/map-of ::axis map?))

(s/def :simula/materialized (s/coll-of ::path-id :kind set?))

(s/def ::taxonomy
  (s/keys :req [:simula/complexification
                :simula/world-seed
                :simula/axes
                :simula/materialized]))

(s/def ::taxonomy-opts
  (s/map-of #{:complexification-level :world-seed} integer?))

(s/def ::expansion-params
  (s/keys :req-un [::mode]
          :opt-un [::axis
                   ::parent-path
                   ::entailments
                   ::active-predicates
                   ::stale-delta-min
                   ::existing-siblings]))

(s/def ::expansion-request
  (s/keys :req [:seed/entailments]
          :req-un [::mode
                   ::complexification-level
                   ::world-seed
                   ::sibling-trait-sets
                   ::active-predicates]
          :opt-un [::axis ::parent-path ::stale-delta-min]))

(s/def ::diversity-candidate
  (s/keys :req-un [::traits]
          :opt-un [::tension-pair]))

(s/def ::candidate ::diversity-candidate)

(s/def ::novelty-score ::unit-double)

(s/def ::tension-bonus ::non-neg-double)

(s/def ::rank-score ::non-neg-double)

(s/def ::ranked-candidate
  (s/keys :req-un [::candidate ::novelty-score ::tension-bonus ::rank-score]))

(s/def ::selected ::diversity-candidate)

(s/def ::ranked
  (s/and vector?
         #(pos? (count %))
         (s/coll-of ::ranked-candidate :kind vector?)))

(s/def ::diversity-result
  (s/keys :req-un [::selected ::novelty-score ::ranked]))

(s/def ::predicate keyword?)

(s/def ::holds? boolean?)

(s/def ::derive-from-tag (s/nilable keyword?))

(s/def ::reason ::non-blank-string)

(s/def ::predicate-verdict
  (s/keys :req-un [::predicate ::holds?]
          :opt-un [::derive-from-tag ::reason]))

(s/def ::eav-value
  (s/or :kw keyword?
        :str string?
        :bool boolean?
        :num ::finite-number
        :set set?
        :vec vector?
        :map map?))

(s/def ::eav-triple (s/tuple vector? keyword? ::eav-value))

(s/def ::eav-triples (s/coll-of ::eav-triple :kind vector?))

(s/def ::hierarchy-pair (s/tuple keyword? keyword?))

(s/def ::hierarchy-derivations (s/coll-of ::hierarchy-pair :kind vector?))

(s/def ::predicate-binding
  (s/keys :req-un [::eav-triples ::hierarchy-derivations]))

(s/def ::time-band #{:hours :days :weeks :seasons})

(s/def ::needed? boolean?)

(s/def ::delta-min nat-int?)

(s/def ::actor (s/or :str ::non-blank-string :kw keyword?))

(s/def ::priority (s/or :kw keyword? :str ::non-blank-string))

(s/def ::projected-priority (s/keys :req-un [::actor ::priority]))

(s/def ::active-priorities (s/coll-of ::projected-priority :kind vector?))

(s/def ::wear-hint keyword?)

(s/def ::catchup-plan
  (s/keys :req-un [::needed? ::delta-min ::time-band ::active-priorities ::wear-hint]))

(s/def :locale/path ::path-id)

(s/def :locale/last-visited-min (s/nilable integer?))

(s/def :locale/materialized? boolean?)

(s/def :locale/npcs (s/coll-of map?))

(s/def :locale/algebra-sig (s/nilable map?))

(s/def ::locale-record
  (s/keys :req [:locale/path]
          :opt [:locale/last-visited-min
                :locale/materialized?
                :locale/npcs
                :locale/algebra-sig]))

(s/def ::m (s/and ::finite-number #(pos? (double %))))

(s/def ::k (s/and ::finite-number #(pos? (double %))))

(s/def ::a (s/and ::finite-number #(pos? (double %))))

(s/def ::scale (s/and ::finite-number #(<= 1.0 (double %) 10.0)))

(s/def ::algebra-sig
  (s/and (s/keys :req-un [::m ::k ::a ::scale])
         #(<= (Math/abs (- (+ (double (:m %)) (double (:k %)) (double (:a %))) 1.0))
              mka-sum-tolerance)))

(s/def :aethel.simula.violation/kind
  #{:invalid-mka-signature
    :entailment-mismatch
    :insufficient-anchors
    :invalid-npc-spec
    :duplicate-entity-name
    :mode-collapse-clone
    :dormant-hook-hijack})

(s/def ::violation
  (s/keys :req-un [:aethel.simula.violation/kind ::reason]))

(s/def ::violations (s/coll-of ::violation :kind vector?))

(s/def ::ok? boolean?)

(s/def :aethel.simula.critic/verdict #{:approve :revise})

(s/def ::mka-valid? boolean?)

(s/def ::entailments-satisfied? boolean?)

(s/def ::anchors-grounded? boolean?)

(s/def ::npcs-valid? boolean?)

(s/def ::support-checks
  (s/keys :req-un [::mka-valid?
                   ::entailments-satisfied?
                   ::anchors-grounded?
                   ::npcs-valid?]))

(s/def ::no-forbidden-entailments? boolean?)

(s/def ::no-duplicate-names? boolean?)

(s/def ::no-mode-collapse? boolean?)

(s/def ::no-dormant-hijack? boolean?)

(s/def ::adversarial-checks
  (s/keys :req-un [::no-forbidden-entailments?
                   ::no-duplicate-names?
                   ::no-mode-collapse?
                   ::no-dormant-hijack?]))

(s/def ::critic-verdict
  (s/and (s/keys :req-un [::ok?
                          :aethel.simula.critic/verdict
                          ::support-checks
                          ::adversarial-checks
                          ::violations])
         #(= (:ok? %) (empty? (:violations %)))
         #(= (:verdict %) (if (:ok? %) :approve :revise))))

(s/def ::candidate-input
  (s/and map? #(every? keyword? (keys %))))

(s/def ::existing-names (s/coll-of string?))

(s/def ::foreground-focus
  (s/nilable (s/or :kw keyword? :coll (s/coll-of keyword?))))

(s/def ::critic-ctx
  (s/nilable (s/keys :opt [:seed/entailments]
                     :opt-un [::entailments
                              ::existing-names
                              ::sibling-trait-sets
                              ::foreground-focus])))

(s/def ::committed? boolean?)

(s/def :aethel.simula.commit/verdict ::critic-verdict)

(s/def ::commit-result
  (s/keys :req-un [::committed?
                   ::taxonomy
                   :aethel.simula.commit/verdict
                   ::eav-triples]))

(s/def :aethel.simula.support/checks ::support-checks)

(s/def ::support-evaluation
  (s/keys :req-un [:aethel.simula.support/checks ::violations]))

(s/def :aethel.simula.adversarial/checks ::adversarial-checks)

(s/def ::adversarial-evaluation
  (s/keys :req-un [:aethel.simula.adversarial/checks ::violations]))

(s/fdef finite-num?
  :args (s/cat :x any?)
  :ret boolean?)

(defn- ^:pure finite-num?
  "Returns true when x is a finite real number."
  [x]
  (and (number? x) (Double/isFinite (double x))))

(s/fdef normalize-text
  :args (s/cat :s string?)
  :ret string?)

(defn- ^:pure normalize-text
  "Normalizes a string by trimming outer whitespace and lower-casing for comparisons."
  [s]
  (string/lower-case (string/trim s)))

(def ^:private honorific-prefixes
  "Title prefixes skipped when comparing primary given names for uniqueness."
  #{"lord" "lady" "sir" "dame" "master" "mistress" "brother" "sister"
    "father" "mother" "captain" "elder" "old" "young" "goodman" "goodwife"})

(s/fdef split-name-words
  :args (s/cat :s string?)
  :ret (s/coll-of string? :kind vector?))

(defn- ^:pure split-name-words
  "Zero-regex word splitter extracting lowercased alphanumeric/hyphen name tokens."
  [s]
  (let [n (count s)]
    (loop [i 0
           cur (StringBuilder.)
           out []]
      (if (>= i n)
        (if (pos? (.length cur))
          (conj out (string/lower-case (.toString cur)))
          out)
        (let [ch (.charAt s i)]
          (if (or (Character/isLetterOrDigit ch) (= ch \') (= ch \-))
            (do (.append cur ch) (recur (inc i) cur out))
            (if (pos? (.length cur))
              (recur (inc i) (StringBuilder.) (conj out (string/lower-case (.toString cur))))
              (recur (inc i) cur out))))))))

(s/fdef primary-given-name
  :args (s/cat :s string?)
  :ret (s/nilable string?))

(defn- ^:pure primary-given-name
  "Extracts the primary given-name token from an entity name, skipping honorifics."
  [s]
  (let [words (split-name-words s)]
    (or (first (remove honorific-prefixes words))
        (first words))))

(s/fdef normalize-entailments
  :args (s/cat :entailments (s/nilable ::entailments-input))
  :ret :seed/entailments)

(defn- ^:pure normalize-entailments
  "Normalizes an optional entailments map into explicit :must-satisfy and :must-forbid sets."
  [entailments]
  {:must-satisfy (set (:must-satisfy entailments))
   :must-forbid (set (:must-forbid entailments))})

(s/fdef extract-trait-sets
  :args (s/cat :taxonomy ::taxonomy
               :axis (s/nilable ::axis)
               :existing-siblings (s/nilable ::existing-siblings))
  :ret (s/coll-of ::trait-set :kind vector?))

(defn- ^:pure extract-trait-sets
  "Collects sibling trait sets from committed taxonomy nodes on axis and explicit sibling inputs."
  [taxonomy axis existing-siblings]
  (let [axis-nodes (when axis (vals (get-in taxonomy [:simula/axes axis])))
        from-axis (keep (fn [node]
                          (when (set? (:traits node))
                            (:traits node)))
                        axis-nodes)
        from-explicit (keep (fn [item]
                              (cond
                                (set? item) item
                                (and (map? item) (set? (:traits item))) (:traits item)
                                :else nil))
                            existing-siblings)]
    (vec (concat from-axis from-explicit))))

(s/fdef jaccard-similarity
  :args (s/cat :a ::trait-set :b ::trait-set)
  :ret ::unit-double)

(defn- ^:pure jaccard-similarity
  "Computes Jaccard similarity |A ∩ B| / |A ∪ B|, returning 0.0 when both sets are empty."
  [a b]
  (let [union-count (count (cset/union a b))]
    (if (zero? union-count)
      0.0
      (let [inter-count (count (cset/intersection a b))
            ratio (/ (double inter-count) (double union-count))]
        (min 1.0 (max 0.0 ratio))))))

(s/fdef jaccard-distance
  :args (s/cat :a ::trait-set :b ::trait-set)
  :ret ::unit-double)

(defn- ^:pure jaccard-distance
  "Computes Jaccard distance 1.0 - |A ∩ B| / |A ∪ B|, returning 0.0 for two empty sets."
  [a b]
  (let [union-count (count (cset/union a b))]
    (if (zero? union-count)
      0.0
      (min 1.0 (max 0.0 (- 1.0 (jaccard-similarity a b)))))))

(s/fdef valid-tension-pair?
  :args (s/cat :pair any?)
  :ret boolean?)

(defn- ^:pure valid-tension-pair?
  "Returns true when pair contains exactly two distinct keywords."
  [pair]
  (and (coll? pair)
       (= 2 (count pair))
       (every? keyword? pair)
       (= 2 (count (set pair)))))

(s/fdef score-candidate
  :args (s/cat :idx nat-int?
               :cand ::diversity-candidate
               :sibling-trait-sets ::sibling-trait-sets
               :complexification-level ::complexification-level)
  :ret (s/and ::ranked-candidate #(nat-int? (:index %))))

(defn- ^:pure score-candidate
  "Scores a candidate's average Jaccard novelty in [0.0, 1.0] and complexification tension bonus."
  [idx cand sibling-trait-sets complexification-level]
  (let [traits (:traits cand)
        sibling-vec (vec sibling-trait-sets)
        novelty (if (empty? sibling-vec)
                  1.0
                  (let [total (reduce (fn [acc sib]
                                        (+ acc (jaccard-distance traits sib)))
                                      0.0
                                      sibling-vec)]
                    (min 1.0 (max 0.0 (/ total (double (count sibling-vec)))))))
        bonus (if (and (>= complexification-level 3)
                       (valid-tension-pair? (:tension-pair cand)))
                contradiction-bonus
                0.0)]
    {:index idx
     :candidate cand
     :novelty-score novelty
     :tension-bonus bonus
     :rank-score (+ novelty bonus)}))

(s/fdef dedupe-verdicts
  :args (s/cat :verdicts (s/coll-of ::predicate-verdict))
  :ret (s/coll-of ::predicate-verdict :kind vector?))

(defn- ^:pure dedupe-verdicts
  "Deduplicates repeated predicate verdicts fail-closed so false overrides a conflicting true."
  [verdicts]
  (let [state (reduce (fn [{:keys [order by-pred]} v]
                        (let [pred (:predicate v)
                              prev (get by-pred pred)]
                          (cond
                            (nil? prev)
                            {:order (conj order pred)
                             :by-pred (assoc by-pred pred v)}

                            (and (:holds? prev) (not (:holds? v)))
                            {:order order
                             :by-pred (assoc by-pred pred v)}

                            :else
                            {:order order :by-pred by-pred})))
                      {:order [] :by-pred {}}
                      verdicts)]
    (mapv (:by-pred state) (:order state))))

(s/fdef reachable-parent?
  :args (s/cat :graph (s/map-of keyword? (s/coll-of keyword? :kind set?))
               :start keyword?
               :target keyword?)
  :ret boolean?)

(defn- ^:pure reachable-parent?
  "Returns true when target is reachable from start along directed derivation edges."
  [graph start target]
  (loop [queue [start]
         visited #{}]
    (if (empty? queue)
      false
      (let [curr (first queue)
            rest-q (subvec queue 1)]
        (cond
          (= curr target) true
          (contains? visited curr) (recur rest-q visited)
          :else (let [nexts (get graph curr #{})]
                  (recur (into rest-q nexts) (conj visited curr))))))))

(s/fdef compile-derivations
  :args (s/cat :verdicts (s/coll-of ::predicate-verdict))
  :ret ::hierarchy-derivations)

(defn- ^:pure compile-derivations
  "Compiles acyclic, deduplicated [child-tag parent-tag] derivations from holding verdicts."
  [verdicts]
  (:pairs
   (reduce (fn [{:keys [graph seen pairs] :as acc} {:keys [predicate holds? derive-from-tag]}]
             (if (and holds?
                      (keyword? derive-from-tag)
                      (not= derive-from-tag predicate)
                      (not (contains? seen [derive-from-tag predicate]))
                      (not (reachable-parent? graph predicate derive-from-tag)))
               {:graph (update graph derive-from-tag (fnil conj #{}) predicate)
                :seen (conj seen [derive-from-tag predicate])
                :pairs (conj pairs [derive-from-tag predicate])}
               acc))
           {:graph {} :seen #{} :pairs []}
           verdicts)))

(s/fdef classify-time-band
  :args (s/cat :delta-min ::delta-min)
  :ret ::time-band)

(defn- ^:pure classify-time-band
  "Maps elapsed minutes to :hours (<1440), :days (<10080), :weeks (<129600), or :seasons."
  [delta-min]
  (cond
    (< delta-min day-minutes) :hours
    (< delta-min week-minutes) :days
    (< delta-min season-minutes) :weeks
    :else :seasons))

(s/fdef valid-mka-sig?
  :args (s/cat :sig any?)
  :ret boolean?)

(defn- ^:pure valid-mka-sig?
  "Verifies sig has finite positive m, k, a summing to 1.0 within 1e-9 and scale in [1.0, 10.0]."
  [sig]
  (and (map? sig)
       (let [{:keys [m k a scale]} sig]
         (and (finite-num? m)
              (finite-num? k)
              (finite-num? a)
              (finite-num? scale)
              (pos? (double m))
              (pos? (double k))
              (pos? (double a))
              (<= 1.0 (double scale) 10.0)
              (<= (Math/abs (- (+ (double m) (double k) (double a)) 1.0))
                  mka-sum-tolerance)))))

(s/fdef dominant-mka-axis
  :args (s/cat :sig ::algebra-sig)
  :ret #{:m :k :a})

(defn- ^:pure dominant-mka-axis
  "Selects the dominant component of a valid M/K/A signature, breaking ties :m > :k > :a."
  [{:keys [m k a]}]
  (let [dm (double m)
        dk (double k)
        da (double a)]
    (cond
      (and (>= dm dk) (>= dm da)) :m
      (>= dk da) :k
      :else :a)))

(s/fdef compute-wear-hint
  :args (s/cat :needed? boolean?
               :time-band ::time-band
               :algebra-sig (s/nilable map?))
  :ret ::wear-hint)

(defn- ^:pure compute-wear-hint
  "Derives a deterministic environmental wear hint from catch-up time band and M/K/A signature."
  [needed? time-band algebra-sig]
  (if (not needed?)
    :none
    (let [dom (when (valid-mka-sig? algebra-sig)
                (dominant-mka-axis algebra-sig))]
      (case dom
        :m (case time-band
             :days :dust-and-settling
             :weeks :material-decay
             :structural-ruin)
        :k (case time-band
             :days :shifting-footing
             :weeks :kinetic-erosion
             :collapsed-passage)
        :a (case time-band
             :days :faint-aether-drift
             :weeks :aetheric-bleed
             :arcane-overgrowth)
        (case time-band
          :days :mild-aging
          :weeks :moderate-weathering
          :deep-reclamation)))))

(s/fdef project-npc-priorities
  :args (s/cat :npcs (s/nilable (s/coll-of map?))
               :time-band ::time-band)
  :ret ::active-priorities)

(defn- ^:pure project-npc-priorities
  "Projects active NPC priorities scaled by time band (:hours 0, :days 1, :weeks 2, :seasons all)."
  [npcs time-band]
  (let [limit (case time-band
                :hours 0
                :days 1
                :weeks 2
                :seasons nil)]
    (if (or (empty? npcs) (= 0 limit))
      []
      (vec
       (mapcat (fn [npc]
                 (let [actor (or (when (and (string? (:name npc))
                                            (not (string/blank? (:name npc))))
                                   (:name npc))
                                 (when (keyword? (:id npc)) (:id npc))
                                 (when (and (string? (:descriptor npc))
                                            (not (string/blank? (:descriptor npc))))
                                   (:descriptor npc))
                                 :unnamed-npc)
                       prios (filter #(or (keyword? %)
                                          (and (string? %) (not (string/blank? %))))
                                     (:priorities npc))
                       selected (if (nil? limit) prios (take limit prios))]
                   (map (fn [p] {:actor actor :priority p}) selected)))
               npcs)))))

(s/fdef valid-npc?
  :args (s/cat :npc any?)
  :ret boolean?)

(defn- ^:pure valid-npc?
  "Verifies an NPC map has non-empty :priorities, non-blank :descriptor, and non-blank :pronouns."
  [npc]
  (and (map? npc)
       (let [{:keys [priorities descriptor pronouns]} npc]
         (and (coll? priorities)
              (pos? (count priorities))
              (every? #(or (keyword? %) (and (string? %) (not (string/blank? %))))
                      priorities)
              (string? descriptor)
              (not (string/blank? descriptor))
              (or (keyword? pronouns)
                  (and (string? pronouns) (not (string/blank? pronouns))))))))

(s/fdef evaluate-support-critic
  :args (s/cat :candidate ::candidate-input
               :entailments :seed/entailments)
  :ret ::support-evaluation)

(defn- ^:pure evaluate-support-critic
  "Runs Critic A coherence checks: M/K/A validity, positive entailments, locale anchors, and NPCs."
  [candidate entailments]
  (let [mka-ok? (valid-mka-sig? (:algebra-sig candidate))
        eff-tags (cset/union (set (:tags candidate)) (set (:traits candidate)))
        must-sat (:must-satisfy entailments)
        ent-ok? (cset/subset? must-sat eff-tags)
        anchors (:anchors candidate)
        valid-anchors (filter #(or (keyword? %)
                                   (and (string? %) (not (string/blank? %))))
                              anchors)
        anchors-ok? (or (not= :locale (:kind candidate))
                        (and (coll? anchors)
                             (= (count valid-anchors) (count anchors))
                             (>= (count (set valid-anchors)) 2)))
        npcs (:npcs candidate)
        npcs-ok? (and (or (nil? npcs) (coll? npcs))
                      (every? valid-npc? npcs))
        violations (cond-> []
                     (not mka-ok?)
                     (conj {:kind :invalid-mka-signature
                            :reason "Candidate requires positive finite M/K/A summing to 1.0 and scale in [1.0, 10.0]."})
                     (not ent-ok?)
                     (conj {:kind :entailment-mismatch
                            :reason (str "Candidate is missing required entailment tags: "
                                         (pr-str (cset/difference must-sat eff-tags)))})
                     (not anchors-ok?)
                     (conj {:kind :insufficient-anchors
                            :reason "Locale candidates require at least two distinct tactile anchors."})
                     (not npcs-ok?)
                     (conj {:kind :invalid-npc-spec
                            :reason "Every NPC must define non-empty :priorities, canonical :descriptor, and :pronouns."}))]
    {:checks {:mka-valid? mka-ok?
              :entailments-satisfied? ent-ok?
              :anchors-grounded? anchors-ok?
              :npcs-valid? npcs-ok?}
     :violations violations}))

(s/fdef collect-candidate-names
  :args (s/cat :candidate ::candidate-input)
  :ret (s/coll-of ::non-blank-string :kind vector?))

(defn- ^:pure collect-candidate-names
  "Extracts normalized entity names and aliases from candidate and any nested NPC maps."
  [candidate]
  (let [npc-list (if (coll? (:npcs candidate)) (:npcs candidate) [])
        raw-names (concat (when (string? (:name candidate)) [(:name candidate)])
                          (when (coll? (:aliases candidate)) (filter string? (:aliases candidate)))
                          (mapcat (fn [npc]
                                    (when (map? npc)
                                      (concat (when (string? (:name npc)) [(:name npc)])
                                              (when (coll? (:aliases npc))
                                                (filter string? (:aliases npc))))))
                                  npc-list))]
    (->> raw-names
         (map normalize-text)
         (remove string/blank?)
         vec)))

(s/fdef dormant-hijack?
  :args (s/cat :candidate ::candidate-input
               :foreground-focus ::foreground-focus)
  :ret boolean?)

(defn- ^:pure dormant-hijack?
  "Returns true when candidate injects an active dormant-arc hook unrelated to foreground focus."
  [candidate foreground-focus]
  (let [fg-set (cond
                 (keyword? foreground-focus) #{foreground-focus}
                 (coll? foreground-focus) (set (filter keyword? foreground-focus))
                 :else #{})]
    (if (empty? fg-set)
      false
      (let [events (if (coll? (:events candidate)) (:events candidate) [])
            dormant-evts (filter (fn [e]
                                   (and (map? e)
                                        (or (= :dormant (:arc-status e))
                                            (= :dormant (:arc e))
                                            (true? (:dormant? e)))))
                                 events)
            cand-dormant? (or (= :dormant (:arc-status candidate))
                              (= :dormant (:faction-arc candidate))
                              (true? (:dormant-hook? candidate)))
            evt-focuses (reduce (fn [acc e]
                                  (let [f (:focus e)
                                        tags (:arc-tags e)]
                                    (cond-> acc
                                      (keyword? f) (conj f)
                                      (coll? tags) (into (filter keyword? tags)))))
                                #{}
                                dormant-evts)
            cand-focuses (cset/union (set (filter keyword? (:arc-tags candidate)))
                                     (set (filter keyword? (:focus-tags candidate)))
                                     evt-focuses)]
        (and (or cand-dormant? (boolean (seq dormant-evts)))
             (empty? (cset/intersection fg-set cand-focuses)))))))

(s/fdef evaluate-adversarial-critic
  :args (s/cat :candidate ::candidate-input
               :entailments :seed/entailments
               :ctx ::critic-ctx)
  :ret ::adversarial-evaluation)

(defn- ^:pure evaluate-adversarial-critic
  "Runs Critic B adversarial checks: forbidden tags, duplicate names, mode-collapse clones, and dormant hijacks."
  [candidate entailments ctx]
  (let [eff-tags (cset/union (set (:tags candidate)) (set (:traits candidate)))
        forbidden-hits (cset/intersection (:must-forbid entailments) eff-tags)
        no-forbid? (empty? forbidden-hits)
        existing-norm (set (map normalize-text (filter string? (:existing-names ctx))))
        existing-given (into #{} (keep primary-given-name) existing-norm)
        cand-names (collect-candidate-names candidate)
        cand-given (into #{} (keep primary-given-name) cand-names)
        npc-list (if (coll? (:npcs candidate)) (:npcs candidate) [])
        primary-entity-givens (vec (keep primary-given-name
                                         (concat (when (string? (:name candidate)) [(:name candidate)])
                                                 (keep #(when (and (map? %) (string? (:name %))) (:name %)) npc-list))))
        internal-dup? (or (not= (count cand-names) (count (set cand-names)))
                          (not= (count primary-entity-givens) (count (set primary-entity-givens))))
        external-dup? (or (boolean (some existing-norm cand-names))
                          (boolean (some existing-given cand-given)))
        no-dups? (and (not internal-dup?) (not external-dup?))
        traits (if (set? (:traits candidate)) (:traits candidate) #{})
        siblings (filter set? (:sibling-trait-sets ctx))
        max-sim (if (and (>= (count traits) 2) (seq siblings))
                  (reduce (fn [best sib]
                            (max best (jaccard-similarity traits sib)))
                          0.0
                          siblings)
                  0.0)
        no-clone? (<= max-sim clone-similarity-threshold)
        no-hijack? (not (dormant-hijack? candidate (:foreground-focus ctx)))
        violations (cond-> []
                     (not no-forbid?)
                     (conj {:kind :entailment-mismatch
                            :reason (str "Candidate violates forbidden entailment tags: "
                                         (pr-str forbidden-hits))})
                     (not no-dups?)
                     (conj {:kind :duplicate-entity-name
                            :reason "Candidate or nested NPC collides case-insensitively with an existing entity name or alias."})
                     (not no-clone?)
                     (conj {:kind :mode-collapse-clone
                            :reason (format "Candidate trait Jaccard similarity %.3f exceeds 0.85 threshold."
                                            (double max-sim))})
                     (not no-hijack?)
                     (conj {:kind :dormant-hook-hijack
                            :reason "Candidate injects an unprovoked dormant-arc hook against an unrelated foreground focus."}))]
    {:checks {:no-forbidden-entailments? no-forbid?
              :no-duplicate-names? no-dups?
              :no-mode-collapse? no-clone?
              :no-dormant-hijack? no-hijack?}
     :violations violations}))

(s/fdef compile-node-eav-triples
  :args (s/cat :axis ::axis
               :node-id ::path-id
               :candidate ::candidate-input)
  :ret ::eav-triples)

(defn- ^:pure compile-node-eav-triples
  "Deterministically compiles EAV triples for an approved Simula node and its nested NPCs."
  [axis node-id candidate]
  (let [node-kind (or (:kind candidate) axis)
        locale? (= :locale node-kind)
        eid [node-kind node-id]
        traits (sort (filter keyword? (:traits candidate)))
        tags (sort (filter keyword? (:tags candidate)))
        tag-attr (if locale? :locale/tag :simula/tag)
        base (cond-> [[eid :simula/axis axis]
                      [eid :simula/kind node-kind]
                      [eid :simula/algebra-sig (:algebra-sig candidate)]]
               (and (string? (:name candidate)) (not (string/blank? (:name candidate))))
               (conj [eid :entity/name (:name candidate)])
               locale?
               (conj [eid :locale/anchors (vec (:anchors candidate))]
                     [eid :locale/materialized? true]))
        with-traits (into base (map (fn [t] [eid :simula/trait t]) traits))
        with-tags (into with-traits (map (fn [t] [eid tag-attr t]) tags))
        npc-triples (mapcat (fn [npc]
                              (let [nid (or (:id npc) (:name npc) (:descriptor npc))
                                    neid [:npc nid]]
                                (cond-> [[neid :npc/locale node-id]
                                         [neid :npc/descriptor (:descriptor npc)]
                                         [neid :npc/pronouns (:pronouns npc)]
                                         [neid :npc/priorities (vec (:priorities npc))]]
                                  (and (string? (:name npc)) (not (string/blank? (:name npc))))
                                  (conj [neid :entity/name (:name npc)]))))
                            (:npcs candidate))]
    (into with-tags npc-triples)))

(s/fdef new-taxonomy
  :args (s/cat :opts (s/? (s/nilable ::taxonomy-opts)))
  :ret ::taxonomy)

(defn ^:pure new-taxonomy
  "Constructs an immutable five-axis Simula taxonomy map with complexification in 1..5 and world seed."
  ([] (new-taxonomy nil))
  ([opts]
   (when (and (some? opts) (not (map? opts)))
     (throw (ex-info "Taxonomy options must be a map or nil."
                     {:kind :invalid-options})))
   (let [level (if (contains? opts :complexification-level)
                 (:complexification-level opts)
                 default-complexification-level)
         seed (if (contains? opts :world-seed)
                (:world-seed opts)
                default-world-seed)]
     (when-not (and (integer? level) (<= 1 level 5))
       (throw (ex-info "Complexification level must be an integer between 1 and 5."
                       {:kind :invalid-complexification
                        :complexification-level level})))
     (when-not (integer? seed)
       (throw (ex-info "World seed must be an integer."
                       {:kind :invalid-world-seed
                        :world-seed seed})))
     {:simula/complexification level
      :simula/world-seed seed
      :simula/axes {:geography {}
                    :factions {}
                    :economy {}
                    :social-strata {}
                    :tensions {}}
      :simula/materialized #{}})))

(s/fdef build-expansion-request
  :args (s/cat :taxonomy ::taxonomy
               :params ::expansion-params)
  :ret ::expansion-request)

(defn ^:pure build-expansion-request
  "Builds a deterministic expansion packet across all four modes, always wiring complexification,
  sibling trait sets, entailments, and active predicate checklists."
  [taxonomy {:keys [mode axis parent-path entailments active-predicates stale-delta-min existing-siblings]}]
  (when-not (and (map? taxonomy)
                 (integer? (:simula/complexification taxonomy))
                 (<= 1 (:simula/complexification taxonomy) 5))
    (throw (ex-info "Taxonomy must contain a valid :simula/complexification level in 1..5."
                    {:kind :invalid-taxonomy})))
  (when-not (contains? expansion-modes mode)
    (throw (ex-info "Unsupported expansion mode."
                    {:kind :invalid-expansion-mode :mode mode})))
  (when (and (some? axis) (not (contains? canonical-axes axis)))
    (throw (ex-info "Axis must belong to canonical Simula axes."
                    {:kind :invalid-axis :axis axis})))
  (when (and (some? stale-delta-min) (or (not (integer? stale-delta-min)) (neg? stale-delta-min)))
    (throw (ex-info "stale-delta-min must be a non-negative integer when provided."
                    {:kind :invalid-stale-delta :stale-delta-min stale-delta-min})))
  (let [preds (vec (distinct (filter keyword? active-predicates)))
        siblings (extract-trait-sets taxonomy axis existing-siblings)
        req {:mode mode
             :complexification-level (:simula/complexification taxonomy)
             :world-seed (:simula/world-seed taxonomy)
             :sibling-trait-sets siblings
             :seed/entailments (normalize-entailments entailments)
             :active-predicates preds}]
    (cond-> req
      (some? axis) (assoc :axis axis)
      (some? parent-path) (assoc :parent-path parent-path)
      (some? stale-delta-min) (assoc :stale-delta-min stale-delta-min))))

(s/fdef select-diverse-candidate
  :args (s/cat :candidates (s/coll-of ::diversity-candidate)
               :sibling-trait-sets ::sibling-trait-sets
               :complexification-level ::complexification-level)
  :ret ::diversity-result)

(defn ^:pure select-diverse-candidate
  "Selects the most diverse candidate using average Jaccard distance in [0.0, 1.0] plus a
  complexification tension bonus for ranking, breaking ties deterministically by input order."
  [candidates sibling-trait-sets complexification-level]
  (when-not (and (integer? complexification-level) (<= 1 complexification-level 5))
    (throw (ex-info "Complexification level must be an integer between 1 and 5."
                    {:kind :invalid-complexification
                     :complexification-level complexification-level})))
  (let [cand-vec (vec candidates)]
    (when (empty? cand-vec)
      (throw (ex-info "Cannot select a diverse candidate from an empty collection."
                      {:kind :empty-candidates})))
    (let [scored (map-indexed (fn [idx cand]
                                (score-candidate idx cand sibling-trait-sets complexification-level))
                              cand-vec)
          ordered (sort (fn [a b]
                          (let [cmp (compare (double (:rank-score b))
                                             (double (:rank-score a)))]
                            (if (zero? cmp)
                              (compare (:index a) (:index b))
                              cmp)))
                        scored)
          ranked (mapv #(dissoc % :index) ordered)
          best (first ranked)]
      {:selected (:candidate best)
       :novelty-score (:novelty-score best)
       :ranked ranked})))

(s/fdef bind-active-predicates
  :args (s/cat :locale-path ::path-id
               :predicate-verdicts (s/coll-of ::predicate-verdict))
  :ret ::predicate-binding)

(defn ^:pure bind-active-predicates
  "Compiles structured predicate verdicts into locale tag EAV triples, an evaluated-predicates
  cache triple, and acyclic [child-tag parent-tag] hierarchy derivations."
  [locale-path predicate-verdicts]
  (when-not (s/valid? ::path-id locale-path)
    (throw (ex-info "Invalid locale path identifier."
                    {:kind :invalid-locale-path :locale-path locale-path})))
  (let [deduped (dedupe-verdicts predicate-verdicts)
        evaluated (set (map :predicate deduped))
        tag-triples (into []
                          (comp (filter :holds?)
                                (map (fn [{:keys [predicate]}]
                                       [[:locale locale-path] :locale/tag predicate])))
                          deduped)
        cache-triple [[:locale locale-path] :locale/evaluated-predicates evaluated]
        derivations (compile-derivations deduped)]
    {:eav-triples (conj tag-triples cache-triple)
     :hierarchy-derivations derivations}))

(s/fdef plan-lazy-catchup
  :args (s/cat :locale-record ::locale-record
               :current-epoch-min integer?)
  :ret ::catchup-plan)

(defn ^:pure plan-lazy-catchup
  "Projects lazy catch-up band, active NPC priorities, and M/K/A wear hint for a materialized
  locale when elapsed minutes reach at least one day (1440 minutes)."
  [locale-record current-epoch-min]
  (when-not (map? locale-record)
    (throw (ex-info "Locale record must be a map."
                    {:kind :invalid-locale-record})))
  (when-not (integer? current-epoch-min)
    (throw (ex-info "Current epoch minute must be an integer."
                    {:kind :invalid-epoch-min :current-epoch-min current-epoch-min})))
  (let [last-visited (:locale/last-visited-min locale-record)
        materialized? (and (not= false (:locale/materialized? locale-record))
                           (integer? last-visited))
        raw-delta (if materialized? (- current-epoch-min last-visited) 0)
        delta-min (if (and materialized? (not (neg? raw-delta))) raw-delta 0)
        time-band (classify-time-band delta-min)
        needed? (and materialized? (>= delta-min day-minutes))]
    {:needed? needed?
     :delta-min delta-min
     :time-band time-band
     :active-priorities (if needed?
                          (project-npc-priorities (:locale/npcs locale-record) time-band)
                          [])
     :wear-hint (compute-wear-hint needed? time-band (:locale/algebra-sig locale-record))}))

(s/fdef evaluate-double-critic
  :args (s/cat :candidate ::candidate-input
               :ctx ::critic-ctx)
  :ret ::critic-verdict)

(defn ^:pure evaluate-double-critic
  "Evaluates a candidate against both Support Critic A and Adversarial Critic B, returning a
  strict verdict map where (= (:ok? v) (empty? (:violations v))) always holds."
  [candidate ctx]
  (when-not (map? candidate)
    (throw (ex-info "Candidate must be a map."
                    {:kind :invalid-candidate})))
  (let [entailments (normalize-entailments (or (:entailments ctx) (:seed/entailments ctx)))
        support (evaluate-support-critic candidate entailments)
        adversarial (evaluate-adversarial-critic candidate entailments ctx)
        violations (into (:violations support) (:violations adversarial))
        ok? (empty? violations)]
    {:ok? ok?
     :verdict (if ok? :approve :revise)
     :support-checks (:checks support)
     :adversarial-checks (:checks adversarial)
     :violations violations}))

(s/fdef commit-simula-node
  :args (s/cat :taxonomy ::taxonomy
               :candidate ::candidate-input
               :ctx ::critic-ctx)
  :ret ::commit-result)

(defn ^:pure commit-simula-node
  "Gates taxonomy mutation behind evaluate-double-critic; commits the node and emits EAV triples
  only on :approve, leaving taxonomy untouched with empty triples on :revise."
  [taxonomy candidate ctx]
  (when-not (and (map? taxonomy) (map? (:simula/axes taxonomy)))
    (throw (ex-info "Taxonomy must be a valid taxonomy map."
                    {:kind :invalid-taxonomy})))
  (let [verdict (evaluate-double-critic candidate ctx)]
    (if (not (:ok? verdict))
      {:committed? false
       :taxonomy taxonomy
       :verdict verdict
       :eav-triples []}
      (let [raw-axis (:axis candidate)
            axis (if (some? raw-axis)
                   (if (contains? canonical-axes raw-axis)
                     raw-axis
                     (throw (ex-info "Candidate :axis is not a canonical Simula axis."
                                     {:kind :invalid-axis :axis raw-axis})))
                   (case (:kind candidate)
                     :faction :factions
                     :economy :economy
                     :social-strata :social-strata
                     :tension :tensions
                     :geography))
            node-id (or (:path candidate) (:id candidate) (:name candidate))]
        (when-not (s/valid? ::path-id node-id)
          (throw (ex-info "Approved candidate must provide a valid :path, :id, or :name."
                          {:kind :missing-node-id})))
        (let [updated (cond-> (assoc-in taxonomy [:simula/axes axis node-id] candidate)
                        (= :locale (:kind candidate))
                        (update :simula/materialized conj node-id))
              triples (compile-node-eav-triples axis node-id candidate)]
          {:committed? true
           :taxonomy updated
           :verdict verdict
           :eav-triples triples})))))
