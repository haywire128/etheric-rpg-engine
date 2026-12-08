(ns aethel.dice
  "Pure state-coupled Fortune and Folly resolution engine over invisible 2d20 rolls,
   implementing 10 symmetric outcome bands, stakes gating, and narrator-safe cues."
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(s/def ::non-blank-string
  (s/and string? #(not (string/blank? %))))

(s/def ::die-face (s/int-in 1 21))

(s/def ::raw-fortune ::die-face)

(s/def ::raw-folly ::die-face)

(s/def ::rolled-pair
  (s/keys :req-un [::raw-fortune ::raw-folly]))

(s/def ::value integer?)

(s/def ::delta integer?)

(s/def ::label
  (s/or :keyword keyword? :text ::non-blank-string))

(s/def ::source
  (s/or :keyword keyword? :text ::non-blank-string))

(s/def ::modifier-map
  (s/and (s/keys :opt-un [::delta ::value ::label ::source])
         #(or (integer? (:delta %)) (integer? (:value %)))))

(s/def ::modifier-entry
  (s/or :int integer? :map ::modifier-map))

(s/def ::modifiers
  (s/coll-of ::modifier-entry :kind sequential?))

(s/def ::physics-cue
  #{:energy-overwhelming-matter
    :matter-anchoring-spacetime
    :spacetime-dispersing-energy
    :balanced-contest
    :none})

(s/def ::dice-modifier integer?)

(s/def ::algebra-coupling
  (s/keys :opt-un [::dice-modifier ::physics-cue]))

(s/def ::contested? (s/nilable boolean?))

(s/def ::risk-level (s/nilable keyword?))

(s/def ::action-kind (s/nilable keyword?))

(s/def ::action-ctx
  (s/keys :opt-un [::contested?
                   ::risk-level
                   ::action-kind
                   ::modifiers
                   ::algebra-coupling]))

(s/def ::warranted? boolean?)

(s/def ::stakes-reason
  #{:uncontested-observation :routine-dialogue :contested-or-risky})

(s/def ::reason ::stakes-reason)

(s/def ::stakes-decision
  (s/keys :req-un [::warranted? ::reason]))

(s/def ::direction #{:fortune :clash :folly})

(s/def ::rolled-outcome-band
  #{:clean-triumph
    :hard-won-with-complication
    :solid-success
    :quiet-edge
    :dramatic-clash
    :tense-stalemate
    :catastrophic-folly
    :setback-with-silver-lining
    :costly-mishap
    :narrow-setback})

(s/def ::outcome-band
  (conj #{:clean-triumph
          :hard-won-with-complication
          :solid-success
          :quiet-edge
          :dramatic-clash
          :tense-stalemate
          :catastrophic-folly
          :setback-with-silver-lining
          :costly-mishap
          :narrow-setback}
        :uncontested))

(s/def ::intensity-tier #{:high :moderate :low})

(s/def ::friction-present? boolean?)

(s/def ::eff-margin integer?)

(s/def ::intensity
  (s/and double? #(Double/isFinite %) #(<= 0.0 % 1.0)))

(s/def ::counter-force
  (s/and double? #(Double/isFinite %) #(<= 0.0 % 1.0)))

(s/def ::dice
  (s/keys :req-un [::raw-fortune
                   ::raw-folly
                   ::eff-margin
                   ::direction
                   ::intensity
                   ::counter-force]))

(s/def ::mod-total (s/int-in -12 13))

(s/def ::rolled? boolean?)

(s/def ::narrative-cues
  (s/keys :req-un [::outcome-band
                   ::intensity-tier
                   ::friction-present?
                   ::physics-cue]))

(s/def ::roll-evaluation
  (s/keys :req-un [::rolled?
                   ::dice
                   ::modifiers
                   ::mod-total
                   ::outcome-band
                   ::narrative-cues]))

(s/def ::uncontested-result
  (s/keys :req-un [::rolled? ::reason ::narrative-cues]))

(s/def ::resolve-result
  (s/or :rolled ::roll-evaluation
        :uncontested ::uncontested-result))

(s/def ::outcome-classification
  (s/keys :req-un [::direction ::outcome-band]))

(s/fdef unwarranted-reason
  :args (s/cat :action-kind (s/nilable keyword?))
  :ret (s/nilable #{:uncontested-observation :routine-dialogue}))
(defn- ^:pure unwarranted-reason
  "Maps routine action kinds to their unwarranted stakes reason, or nil if roll-worthy."
  [action-kind]
  (case action-kind
    (:observe :listen :rest-safe) :uncontested-observation
    :speak-casual                 :routine-dialogue
    nil))

(s/fdef invoke-die-rng
  :args (s/cat :rng-fn fn?)
  :ret ::die-face)
(defn- ^:pure invoke-die-rng
  "Invokes rng-fn with 20, validates an integer result in 0..19, and shifts to 1..20."
  [rng-fn]
  (when-not (fn? rng-fn)
    (throw (ex-info "rng-fn must be a function"
                    {:kind :invalid-rng})))
  (let [raw (rng-fn 20)]
    (when-not (and (integer? raw) (<= 0 raw 19))
      (throw (ex-info "rng-fn must return an integer in 0..19"
                      {:kind :invalid-rng-output :value raw})))
    (inc (long raw))))

(s/fdef validate-die-face
  :args (s/cat :die-val any? :die-key keyword?)
  :ret ::die-face)
(defn- ^:pure validate-die-face
  "Validates a die face value is an integer in 1..20 and returns it as a long."
  [die-val die-key]
  (when-not (and (integer? die-val) (<= 1 die-val 20))
    (throw (ex-info "Die face must be an integer in 1..20"
                    {:kind :invalid-die :field die-key :value die-val})))
  (long die-val))

(s/fdef extract-modifier-value
  :args (s/cat :entry any?)
  :ret integer?)
(defn- ^:pure extract-modifier-value
  "Extracts an integer modifier delta from either an integer or a map with :delta or :value."
  [entry]
  (cond
    (integer? entry)
    (long entry)

    (and (map? entry) (integer? (:delta entry)))
    (long (:delta entry))

    (and (map? entry) (integer? (:value entry)))
    (long (:value entry))

    :else
    (throw (ex-info "Modifier entry must be an integer or a map with integer :delta or :value"
                    {:kind :invalid-modifier :entry entry}))))

(s/fdef sum-modifiers
  :args (s/cat :modifiers (s/nilable ::modifiers))
  :ret integer?)
(defn- ^:pure sum-modifiers
  "Validates and sums a nilable sequential collection of modifier entries."
  [modifiers]
  (when (and (some? modifiers) (not (sequential? modifiers)))
    (throw (ex-info "Modifiers must be nil or a sequential collection"
                    {:kind :invalid-modifiers :value modifiers})))
  (reduce (fn [acc entry] (+ acc (extract-modifier-value entry)))
          0
          (or modifiers [])))

(s/fdef classify-outcome
  :args (s/cat :eff-margin ::eff-margin
               :intensity ::intensity
               :cf ::counter-force)
  :ret ::outcome-classification)
(defn- ^:pure classify-outcome
  "Classifies effective margin, intensity, and counter-force into symmetric direction and band."
  [eff-margin intensity cf]
  (cond
    (zero? eff-margin)
    {:direction    :clash
     :outcome-band (if (>= intensity 0.65) :dramatic-clash :tense-stalemate)}

    (pos? eff-margin)
    {:direction    :fortune
     :outcome-band (cond
                     (and (>= eff-margin 8) (< cf 0.50)) :clean-triumph
                     (>= cf 0.65)                        :hard-won-with-complication
                     (>= eff-margin 4)                   :solid-success
                     :else                               :quiet-edge)}

    :else
    {:direction    :folly
     :outcome-band (cond
                     (and (<= eff-margin -8) (< cf 0.50)) :catastrophic-folly
                     (>= cf 0.65)                         :setback-with-silver-lining
                     (<= eff-margin -4)                   :costly-mishap
                     :else                                :narrow-setback)}))

(s/fdef build-narrative-cues
  :args (s/cat :band ::rolled-outcome-band
               :direction ::direction
               :intensity ::intensity
               :cf ::counter-force
               :coupling (s/nilable ::algebra-coupling))
  :ret ::narrative-cues)
(defn- ^:pure build-narrative-cues
  "Constructs the narrator-safe cues map from classified outcome metrics and coupling."
  [band direction intensity cf coupling]
  (let [tier     (cond
                   (>= intensity 0.70) :high
                   (>= intensity 0.40) :moderate
                   :else               :low)
        friction (boolean (or (= direction :folly)
                              (= direction :clash)
                              (>= cf 0.50)))
        cue      (or (:physics-cue coupling) :balanced-contest)]
    {:outcome-band      band
     :intensity-tier    tier
     :friction-present? friction
     :physics-cue       cue}))

(s/fdef stakes-warranted?
  :args (s/cat :action-ctx (s/nilable ::action-ctx))
  :ret ::stakes-decision)
(defn ^:pure stakes-warranted?
  "Determines whether an action context requires a Fortune/Folly roll. Nil-safe;
   uncontested, zero-risk :observe/:listen/:rest-safe yield :uncontested-observation
   and :speak-casual yields :routine-dialogue."
  [action-ctx]
  (when (and (some? action-ctx) (not (map? action-ctx)))
    (throw (ex-info "Action context must be nil or a map"
                    {:kind :invalid-action-context :value action-ctx})))
  (let [contested? (boolean (:contested? action-ctx))
        risk-level (or (:risk-level action-ctx) :none)
        reason     (unwarranted-reason (:action-kind action-ctx))]
    (if (and (not contested?) (= :none risk-level) (some? reason))
      {:warranted? false :reason reason}
      {:warranted? true :reason :contested-or-risky})))

(s/fdef roll-2d20
  :args (s/cat :rng-fn fn?)
  :ret ::rolled-pair)
(defn ^:pure roll-2d20
  "Calls rng-fn twice with 20 (expecting integers in 0..19) and returns
   {:raw-fortune (inc f) :raw-folly (inc fo)} in 1..20."
  [rng-fn]
  (let [fortune (invoke-die-rng rng-fn)
        folly   (invoke-die-rng rng-fn)]
    {:raw-fortune fortune
     :raw-folly   folly}))

(s/fdef evaluate-roll
  :args (s/cat :raw-fortune ::die-face
               :raw-folly ::die-face
               :modifiers (s/nilable ::modifiers)
               :algebra-coupling (s/nilable ::algebra-coupling))
  :ret ::roll-evaluation)
(defn ^:pure evaluate-roll
  "Evaluates a 2d20 Fortune/Folly roll with state modifiers and optional algebra
   coupling, clamping total modifiers to [-12, 12] and producing symmetric cues."
  [raw-fortune raw-folly modifiers algebra-coupling]
  (when (and (some? algebra-coupling) (not (map? algebra-coupling)))
    (throw (ex-info "Algebra coupling must be nil or a map"
                    {:kind :invalid-coupling :value algebra-coupling})))
  (when (and (contains? algebra-coupling :dice-modifier)
             (some? (:dice-modifier algebra-coupling))
             (not (integer? (:dice-modifier algebra-coupling))))
    (throw (ex-info "Coupling :dice-modifier must be an integer"
                    {:kind :invalid-coupling :value (:dice-modifier algebra-coupling)})))
  (when (and (contains? algebra-coupling :physics-cue)
             (some? (:physics-cue algebra-coupling))
             (not (s/valid? ::physics-cue (:physics-cue algebra-coupling))))
    (throw (ex-info "Coupling :physics-cue is invalid"
                    {:kind :invalid-coupling :value (:physics-cue algebra-coupling)})))
  (let [f            (validate-die-face raw-fortune :raw-fortune)
        fo           (validate-die-face raw-folly :raw-folly)
        state-mod    (sum-modifiers modifiers)
        coupling-mod (long (or (:dice-modifier algebra-coupling) 0))
        mod-total    (max -12 (min 12 (+ state-mod coupling-mod)))
        eff-margin   (- (+ f mod-total) fo)
        intensity    (/ (double (+ f fo)) 40.0)
        cf           (/ (double (min f fo)) 20.0)
        {:keys [direction outcome-band]} (classify-outcome eff-margin intensity cf)
        cues         (build-narrative-cues outcome-band direction intensity cf algebra-coupling)]
    {:rolled?        true
     :dice           {:raw-fortune   f
                      :raw-folly     fo
                      :eff-margin    eff-margin
                      :direction     direction
                      :intensity     intensity
                      :counter-force cf}
     :modifiers      (vec (or modifiers []))
     :mod-total      mod-total
     :outcome-band   outcome-band
     :narrative-cues cues}))

(s/fdef resolve-action
  :args (s/cat :action-ctx (s/nilable ::action-ctx) :rng-fn fn?)
  :ret ::resolve-result)
(defn ^:pure resolve-action
  "Resolves an action context: skips rng-fn when stakes are unwarranted, or rolls
   2d20 and evaluates with :modifiers and :algebra-coupling from action-ctx."
  [action-ctx rng-fn]
  (let [decision (stakes-warranted? action-ctx)]
    (if-not (:warranted? decision)
      {:rolled?        false
       :reason         (:reason decision)
       :narrative-cues {:outcome-band      :uncontested
                        :intensity-tier    :low
                        :friction-present? false
                        :physics-cue       :none}}
      (let [{:keys [raw-fortune raw-folly]} (roll-2d20 rng-fn)]
        (evaluate-roll raw-fortune
                       raw-folly
                       (:modifiers action-ctx)
                       (:algebra-coupling action-ctx))))))
