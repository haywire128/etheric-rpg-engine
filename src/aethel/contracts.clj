(ns aethel.contracts
  "Canonical EDN spec registry, world clock derivation, entailment checking,
   zero-trust scene projection validation, narrator output gating, and semantic
   critic verdict verification using pure data inspection with zero pattern matching."
  (:require [clojure.set :as set]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def ^:private hidden-mechanics-keys
  "Set of internal mechanical keys forbidden anywhere inside a scene projection."
  #{:dice :mka :materia :kinturgy :aethel :raw-fortune :raw-folly})

(s/def ::non-blank-string
  (s/and string? #(not (string/blank? %))))

(s/def ::keyword-set
  (s/coll-of keyword? :kind set?))

(s/def ::location-path
  (s/and vector? #(pos? (count %)) (s/coll-of keyword? :kind vector?)))

(s/def ::play-scale
  #{:intimate :local :regional :realm})

(s/def ::dream-axis
  #{:identity :station :inventory :companion :boons :aptitudes})

(s/def ::life-path
  #{:martial :mercantile :domestic :courtly :sovereign :arcane})

(s/def ::arc-state
  #{:dormant :ambient :active :foreground})

(s/def :arc/state ::arc-state)

(s/def ::beat-kind
  #{:promise :betrayal :oath :discovery :injury :union :founding :debt})

(s/def ::bodily-state
  #{:fever-bound :fever-weak :wounded :fatigued :hale})

(s/def ::posture
  #{:lying :sitting :standing :kneeling :mounted})

(s/def ::physics-cue
  #{:energy-overwhelming-matter
    :matter-anchoring-spacetime
    :spacetime-dispersing-energy
    :balanced-contest
    :none})

(s/def ::epoch-min
  (s/and integer? #(>= % 0)))

(s/def ::day-min
  (s/int-in 0 1440))

(s/def ::time-of-day
  #{:night :dawn :morning :noon :afternoon :dusk})

(s/def ::day-of-year
  (s/int-in 1 361))

(s/def ::season
  #{:spring :summer :autumn :winter})

(s/def ::year
  (s/and integer? #(>= % 1)))

(s/def ::world-clock
  (s/keys :req-un [::epoch-min
                   ::day-min
                   ::time-of-day
                   ::day-of-year
                   ::season
                   ::year]))

(s/def ::must-satisfy ::keyword-set)

(s/def ::must-forbid ::keyword-set)

(s/def :seed/entailments
  (s/keys :req-un [::must-satisfy ::must-forbid]))

(s/def ::target any?)

(s/def ::intent keyword?)

(s/def ::arc ::life-path)

(s/def :player/foreground-focus
  (s/or :structured (s/keys :req-un [::target ::intent ::arc])
        :arc-id keyword?
        :label ::non-blank-string))

(s/def ::outcome-band keyword?)

(s/def ::intensity-tier #{:low :moderate :high})

(s/def ::friction-present? boolean?)

(s/def ::friction
  (s/or :keyword keyword? :text ::non-blank-string))

(s/def ::narrative-cues
  (s/keys :req-un [::outcome-band
                   ::intensity-tier
                   ::friction-present?
                   ::physics-cue]
          :opt-un [::friction]))

(s/def ::display ::non-blank-string)

(s/def ::known-name (s/nilable ::non-blank-string))

(s/def ::present-entity
  (s/keys :req-un [::display]
          :opt-un [::known-name ::bodily-state ::posture]))

(s/def ::present
  (s/coll-of ::present-entity))

(s/def ::arc-entry
  (s/keys :req [:arc/state]
          :opt-un [::life-path ::beat-kind ::dream-axis]))

(s/def ::arcs
  (s/coll-of ::arc-entry))

(s/def ::player-projection
  (s/keys :opt-un [::bodily-state ::posture ::dream-axis]))

(s/def ::location ::location-path)

(s/def ::clock ::world-clock)

(s/def ::player ::player-projection)

(s/def ::recent-beats
  (s/coll-of ::beat-kind))

(s/def ::scene-projection
  (s/keys :req-un [::location ::play-scale ::clock ::present]
          :opt [:player/foreground-focus]
          :opt-un [::arcs ::player ::narrative-cues ::recent-beats]))

(s/def ::narrative ::non-blank-string)

(s/def ::spoken-names (s/coll-of string?))

(s/def ::new-motifs (s/coll-of string?))

(s/def ::narrator-output
  (s/keys :req-un [::narrative ::spoken-names ::new-motifs]))

(s/def ::narrator-candidate
  (s/nilable (s/or :map map?
                   :coll coll?
                   :string string?
                   :keyword keyword?
                   :number number?
                   :boolean boolean?)))

(s/def ::forbidden-names
  (s/nilable (s/coll-of (s/nilable string?))))

(s/def ::violation-kind
  #{:keyword-leak
    :unintroduced-name
    :dice-jargon
    :unlearned-algebra
    :amnesia-flashback
    :agency-menu
    :trait-slug
    :dormant-hook-leak
    :entailment-mismatch
    :spatial-contradiction})

(s/def ::kind ::violation-kind)

(s/def ::reason ::non-blank-string)

(s/def ::excerpt ::non-blank-string)

(s/def ::critic-violation
  (s/keys :req-un [::kind ::reason]
          :opt-un [::excerpt]))

(s/def ::ok? boolean?)

(s/def ::violations
  (s/coll-of ::critic-violation))

(s/def ::verdict keyword?)

(s/def ::guidance ::non-blank-string)

(s/def ::critic-verdict
  (s/keys :req-un [::ok? ::violations]
          :opt-un [::verdict ::guidance]))

(s/def ::satisfied? boolean?)

(s/def ::missing ::keyword-set)

(s/def ::forbidden-present ::keyword-set)

(s/def ::entailment-check
  (s/keys :req-un [::satisfied? ::missing ::forbidden-present]))

(s/def ::narrator-error-kind
  #{:invalid-structure :forbidden-spoken-name})

(s/def ::error-kind ::narrator-error-kind)

(s/def ::detail any?)

(s/def ::narrator-error
  (s/and (s/keys :req-un [::detail])
         #(s/valid? ::error-kind (:kind %))))

(s/def ::errors
  (s/coll-of ::narrator-error :kind vector?))

(s/def ::narrator-validation
  (s/keys :req-un [::ok? ::errors]))

(s/def ::string-set
  (s/coll-of string? :kind set?))

(s/fdef day-time-band
  :args (s/cat :day-min ::day-min)
  :ret ::time-of-day)
(defn- ^:pure day-time-band
  "Maps minute-of-day in [0, 1439] to one of the six canonical time-of-day bands."
  [day-min]
  (cond
    (< day-min 300)  :night
    (< day-min 420)  :dawn
    (< day-min 660)  :morning
    (< day-min 840)  :noon
    (< day-min 1080) :afternoon
    (< day-min 1260) :dusk
    :else            :night))

(s/fdef season-from-day
  :args (s/cat :day-of-year ::day-of-year)
  :ret ::season)
(defn- ^:pure season-from-day
  "Maps 1-based day-of-year in [1, 360] to its 90-day season."
  [day-of-year]
  (cond
    (<= day-of-year 90)  :spring
    (<= day-of-year 180) :summer
    (<= day-of-year 270) :autumn
    :else                :winter))

(s/fdef normalize-keyword-set
  :args (s/cat :coll any? :err-kind keyword?)
  :ret ::keyword-set)
(defn- ^:pure normalize-keyword-set
  "Coerces nil or a collection of keywords to a keyword set, throwing ex-info on invalid input."
  [coll err-kind]
  (cond
    (nil? coll)
    #{}

    (and (coll? coll) (not (map? coll)) (every? keyword? coll))
    (set coll)

    :else
    (throw (ex-info "Expected nil or a collection of keywords"
                    {:kind err-kind :value coll}))))

(s/fdef contains-hidden-mechanics?
  :args (s/cat :node any?)
  :ret boolean?)
(defn- ^:pure contains-hidden-mechanics?
  "Recursively checks whether any nested map exposes raw dice or algebra keys."
  [node]
  (cond
    (map? node)
    (boolean
      (or (some #(contains? node %) hidden-mechanics-keys)
          (some contains-hidden-mechanics? (vals node))))

    (coll? node)
    (boolean (some contains-hidden-mechanics? node))

    :else
    false))

(s/fdef contains-leaked-true-name?
  :args (s/cat :node any?)
  :ret boolean?)
(defn- ^:pure contains-leaked-true-name?
  "Recursively checks whether any map carries :entity/name without a non-blank sibling :known-name."
  [node]
  (cond
    (map? node)
    (let [has-true?      (contains? node :entity/name)
          kn             (:known-name node)
          missing-known? (or (nil? kn) (not (string? kn)) (string/blank? kn))]
      (boolean
        (or (and has-true? missing-known?)
            (some contains-leaked-true-name? (vals node)))))

    (coll? node)
    (boolean (some contains-leaked-true-name? node))

    :else
    false))

(s/fdef contains-dormant-arc?
  :args (s/cat :node any?)
  :ret boolean?)
(defn- ^:pure contains-dormant-arc?
  "Recursively checks whether any nested map declares :arc/state :dormant."
  [node]
  (cond
    (map? node)
    (boolean
      (or (= :dormant (:arc/state node))
          (some contains-dormant-arc? (vals node))))

    (coll? node)
    (boolean (some contains-dormant-arc? node))

    :else
    false))

(s/fdef normalize-name-set
  :args (s/cat :names ::forbidden-names)
  :ret ::string-set)
(defn- ^:pure normalize-name-set
  "Builds a set of trimmed, lower-cased non-blank strings for exact name comparison."
  [names]
  (into #{}
        (comp (filter string?)
              (map #(string/lower-case (string/trim %)))
              (remove string/blank?))
        (or names [])))

(s/fdef find-forbidden-spoken-names
  :args (s/cat :spoken-names ::spoken-names :forbidden-set ::string-set)
  :ret ::errors)
(defn- ^:pure find-forbidden-spoken-names
  "Checks declared :spoken-names entries by exact case-folded membership in forbidden-set."
  [spoken-names forbidden-set]
  (reduce (fn [acc entry]
            (let [folded (string/lower-case (string/trim entry))]
              (if (contains? forbidden-set folded)
                (conj acc {:kind :forbidden-spoken-name :detail entry})
                acc)))
          []
          spoken-names))

(s/fdef derive-clock
  :args (s/cat :epoch-min ::epoch-min)
  :ret ::world-clock)
(defn ^:pure derive-clock
  "Derives a 360-day calendar clock with 1-based :year and :day-of-year (1..360),
   90-day seasons, and six time-of-day bands from a non-negative integer epoch-min."
  [epoch-min]
  (when-not (and (integer? epoch-min) (not (neg? epoch-min)))
    (throw (ex-info "epoch-min must be a non-negative integer"
                    {:kind :invalid-epoch-min :value epoch-min})))
  (let [total-days  (quot epoch-min 1440)
        day-min     (long (rem epoch-min 1440))
        year        (+' 1 (quot total-days 360))
        day-of-year (inc (long (rem total-days 360)))]
    {:epoch-min   epoch-min
     :day-min     day-min
     :time-of-day (day-time-band day-min)
     :day-of-year day-of-year
     :season      (season-from-day day-of-year)
     :year        year}))

(s/fdef check-entailments
  :args (s/cat :entailments (s/nilable :seed/entailments)
               :present-tags (s/nilable (s/coll-of keyword?)))
  :ret ::entailment-check)
(defn ^:pure check-entailments
  "Performs nil-safe set comparison of :seed/entailments (:must-satisfy and
   :must-forbid) against realized scene tags."
  [entailments present-tags]
  (when (and (some? entailments) (not (map? entailments)))
    (throw (ex-info "Entailments must be nil or a map"
                    {:kind :invalid-entailments :value entailments})))
  (when (and (map? entailments) (contains? entailments :forbid))
    (throw (ex-info "Use :must-forbid instead of :forbid in entailments"
                    {:kind :invalid-entailments :reason :deprecated-forbid-key})))
  (let [present           (normalize-keyword-set present-tags :invalid-present-tags)
        must-satisfy      (normalize-keyword-set (:must-satisfy entailments) :invalid-entailments)
        must-forbid       (normalize-keyword-set (:must-forbid entailments) :invalid-entailments)
        missing           (set/difference must-satisfy present)
        forbidden-present (set/intersection must-forbid present)]
    {:satisfied?        (and (empty? missing) (empty? forbidden-present))
     :missing           missing
     :forbidden-present forbidden-present}))

(s/fdef valid-scene-projection?
  :args (s/cat :proj any?)
  :ret boolean?)
(defn ^:pure valid-scene-projection?
  "Returns true iff proj conforms to ::scene-projection and contains no leaked
   :entity/name without a non-blank :known-name, no raw dice or algebra maps,
   and no :dormant arcs."
  [proj]
  (boolean
    (and (s/valid? ::scene-projection proj)
         (not (contains-leaked-true-name? proj))
         (not (contains-hidden-mechanics? proj))
         (not (contains-dormant-arc? proj)))))

(s/fdef valid-narrator-output?
  :args (s/cat :output ::narrator-candidate
               :forbidden-names ::forbidden-names)
  :ret ::narrator-validation)
(defn ^:pure valid-narrator-output?
  "Validates narrator output against ::narrator-output and checks declared
   :spoken-names against nil-safe forbidden-names by exact case-folded membership,
   without inspecting or scanning :narrative prose."
  [output forbidden-names]
  (if-not (s/valid? ::narrator-output output)
    {:ok?    false
     :errors [{:kind   :invalid-structure
               :detail (s/explain-str ::narrator-output output)}]}
    (let [forbidden-set (normalize-name-set forbidden-names)
          errors        (find-forbidden-spoken-names (:spoken-names output) forbidden-set)]
      {:ok?    (empty? errors)
       :errors errors})))

(s/fdef valid-critic-verdict?
  :args (s/cat :verdict any?)
  :ret boolean?)
(defn ^:pure valid-critic-verdict?
  "Returns true iff verdict conforms to ::critic-verdict and :ok? strictly agrees
   with emptiness of :violations."
  [verdict]
  (boolean
    (and (s/valid? ::critic-verdict verdict)
         (= (boolean (:ok? verdict))
            (empty? (:violations verdict))))))
