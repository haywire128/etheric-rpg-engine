(ns aethel.algebra
  "Pure functional Universe Algebra over Materia, Kinturgy, and Aethel compositions,
   modeling the K > M > A > K cycle, linear signature blending, diegetic physics cues,
   and strictly antisymmetric dice-modifier coupling."
  (:require [clojure.spec.alpha :as s]))

(s/def ::finite-double
  (s/and double? #(Double/isFinite %)))

(s/def ::positive-finite-number
  (s/and number? #(Double/isFinite (double %)) #(pos? (double %))))

(s/def ::positive-finite-double
  (s/and double? #(Double/isFinite %) #(pos? %)))

(s/def ::materia ::positive-finite-number)

(s/def ::kinturgy ::positive-finite-number)

(s/def ::aethel ::positive-finite-number)

(s/def ::composition
  (s/keys :req-un [::materia ::kinturgy ::aethel]))

(s/def ::normalized-composition
  (s/and ::composition
         #(double? (:materia %))
         #(double? (:kinturgy %))
         #(double? (:aethel %))
         #(<= (Math/abs (- (+ (:materia %) (:kinturgy %) (:aethel %)) 1.0)) 1.0e-9)))

(s/def ::scale
  (s/and number? #(Double/isFinite (double %)) #(<= 1.0 (double %) 10.0)))

(s/def ::normalized-scale
  (s/and double? #(Double/isFinite %) #(<= 1.0 % 10.0)))

(s/def ::signature
  (s/keys :req-un [::materia ::kinturgy ::aethel ::scale]))

(s/def ::normalized-signature
  (s/and ::normalized-composition
         (s/keys :req-un [::scale])
         #(double? (:scale %))))

(s/def ::weight
  (s/and number? #(Double/isFinite (double %)) #(<= 0.0 (double %) 1.0)))

(s/def ::normalized-weight
  (s/and double? #(Double/isFinite %) #(<= 0.0 % 1.0)))

(s/def ::rps-adv
  (s/and double? #(Double/isFinite %) #(<= -1.0 % 1.0)))

(s/def ::scale-delta
  (s/and double? #(Double/isFinite %) #(<= -9.0 % 9.0)))

(s/def ::overwhelming? boolean?)

(s/def ::advantage-side #{:actor :target :even})

(s/def ::physics-cue
  #{:energy-overwhelming-matter
    :matter-anchoring-spacetime
    :spacetime-dispersing-energy
    :balanced-contest})

(s/def ::dice-modifier (s/int-in -10 11))

(s/def ::coupling-summary
  (s/keys :req-un [::rps-adv
                   ::scale-delta
                   ::overwhelming?
                   ::advantage-side
                   ::physics-cue
                   ::dice-modifier]))

(s/def ::km ::finite-double)

(s/def ::ma ::finite-double)

(s/def ::ak ::finite-double)

(s/def ::rps-terms
  (s/keys :req-un [::km ::ma ::ak]))

(s/fdef coerce-finite-double
  :args (s/cat :v any? :kind keyword? :field keyword?)
  :ret ::finite-double)
(defn- ^:pure coerce-finite-double
  "Coerces a numeric value to a finite double or throws ex-info with :kind and :field."
  [v kind field]
  (when-not (number? v)
    (throw (ex-info "Expected a finite numeric value"
                    {:kind kind :field field :value v})))
  (let [d (double v)]
    (when-not (Double/isFinite d)
      (throw (ex-info "Expected a finite numeric value"
                      {:kind kind :field field :value v})))
    d))

(s/fdef validate-component
  :args (s/cat :comp-map any? :field keyword?)
  :ret ::positive-finite-double)
(defn- ^:pure validate-component
  "Extracts a strictly positive finite double component from comp-map or throws ex-info."
  [comp-map field]
  (when-not (and (map? comp-map) (contains? comp-map field))
    (throw (ex-info "Composition map missing required component"
                    {:kind :invalid-composition :field field})))
  (let [d (coerce-finite-double (get comp-map field) :invalid-composition field)]
    (when-not (pos? d)
      (throw (ex-info "Composition component must be strictly positive"
                      {:kind :invalid-composition :field field :value d})))
    d))

(s/fdef normalize-triple
  :args (s/cat :m ::positive-finite-double
               :k ::positive-finite-double
               :a ::positive-finite-double)
  :ret ::normalized-composition)
(defn- ^:pure normalize-triple
  "Normalizes strictly positive doubles m, k, a to sum to 1.0, guarding overflow and underflow."
  [m k a]
  (let [total (+ m k a)]
    (when-not (and (Double/isFinite total) (pos? total))
      (throw (ex-info "Composition sum overflowed finite double range"
                      {:kind :invalid-composition :reason :sum-overflow})))
    (let [nm (/ m total)
          nk (/ k total)
          na (/ a total)]
      (when-not (and (Double/isFinite nm) (pos? nm)
                     (Double/isFinite nk) (pos? nk)
                     (Double/isFinite na) (pos? na))
        (throw (ex-info "Normalized composition underflowed positive precision"
                        {:kind :invalid-composition :reason :component-underflow})))
      {:materia nm :kinturgy nk :aethel na})))

(s/fdef validate-scale
  :args (s/cat :sig-map any?)
  :ret ::normalized-scale)
(defn- ^:pure validate-scale
  "Extracts and validates a finite :scale in [1.0, 10.0] from sig-map."
  [sig-map]
  (when-not (and (map? sig-map) (contains? sig-map :scale))
    (throw (ex-info "Signature missing required :scale"
                    {:kind :invalid-scale :field :scale})))
  (let [s (coerce-finite-double (:scale sig-map) :invalid-scale :scale)]
    (when-not (<= 1.0 s 10.0)
      (throw (ex-info "Signature :scale must be in [1.0, 10.0]"
                      {:kind :invalid-scale :scale s})))
    s))

(s/fdef validate-weight
  :args (s/cat :weight-a any?)
  :ret ::normalized-weight)
(defn- ^:pure validate-weight
  "Validates that blend weight is a finite number in [0.0, 1.0]."
  [weight-a]
  (let [w (coerce-finite-double weight-a :invalid-weight :weight-a)]
    (when-not (<= 0.0 w 1.0)
      (throw (ex-info "Blend weight must be in [0.0, 1.0]"
                      {:kind :invalid-weight :weight-a w})))
    w))

(s/fdef rps-pair-terms
  :args (s/cat :actor ::normalized-composition :target ::normalized-composition)
  :ret ::rps-terms)
(defn- ^:pure rps-pair-terms
  "Computes the three pairwise cyclic advantage terms :km, :ma, and :ak."
  [actor target]
  (let [{m-a :materia k-a :kinturgy a-a :aethel} actor
        {m-t :materia k-t :kinturgy a-t :aethel} target]
    {:km (- (* k-a m-t) (* m-a k-t))
     :ma (- (* m-a a-t) (* a-a m-t))
     :ak (- (* a-a k-t) (* k-a a-t))}))

(s/fdef select-dominant-cue
  :args (s/cat :adv ::rps-adv :terms ::rps-terms)
  :ret ::physics-cue)
(defn- ^:pure select-dominant-cue
  "Selects the narrator-safe diegetic physics cue from overall advantage and cyclic terms."
  [adv terms]
  (if (< (Math/abs adv) 0.15)
    :balanced-contest
    (let [sign (if (pos? adv) 1.0 -1.0)
          akm  (* sign (:km terms))
          ama  (* sign (:ma terms))
          aak  (* sign (:ak terms))]
      (cond
        (and (>= akm ama) (>= akm aak)) :energy-overwhelming-matter
        (>= ama aak)                    :matter-anchoring-spacetime
        :else                           :spacetime-dispersing-energy))))

(s/fdef symmetric-round
  :args (s/cat :x ::finite-double)
  :ret integer?)
(defn- ^:pure symmetric-round
  "Rounds a finite double using symmetric half-away-from-zero semantics."
  [x]
  (* (if (neg? x) -1 1)
     (long (Math/floor (+ (Math/abs x) 0.5)))))

(s/fdef classify-advantage-side
  :args (s/cat :rps-adv ::rps-adv)
  :ret ::advantage-side)
(defn- ^:pure classify-advantage-side
  "Classifies net cyclic advantage into :actor, :target, or :even."
  [rps-adv]
  (cond
    (>= rps-adv 0.15)  :actor
    (<= rps-adv -0.15) :target
    :else              :even))

(s/fdef normalize-composition
  :args (s/cat :comp-map ::composition)
  :ret ::normalized-composition)
(defn ^:pure normalize-composition
  "Validates {:materia :kinturgy :aethel} as strictly positive finite numbers and
   normalizes them to strictly positive doubles summing to 1.0 within 1e-9."
  [comp-map]
  (when-not (map? comp-map)
    (throw (ex-info "Composition must be a map"
                    {:kind :invalid-composition :value comp-map})))
  (let [m (validate-component comp-map :materia)
        k (validate-component comp-map :kinturgy)
        a (validate-component comp-map :aethel)]
    (normalize-triple m k a)))

(s/fdef make-signature
  :args (s/cat :sig-map ::signature)
  :ret ::normalized-signature)
(defn ^:pure make-signature
  "Normalizes a signature's composition and validates a finite :scale in [1.0, 10.0],
   returning normalized doubles with :scale as a double."
  [sig-map]
  (let [norm  (normalize-composition sig-map)
        scale (validate-scale sig-map)]
    (assoc norm :scale scale)))

(s/fdef rps-advantage
  :args (s/cat :actor-sig ::composition :target-sig ::composition)
  :ret ::rps-adv)
(defn ^:pure rps-advantage
  "Normalizes both compositions and evaluates the antisymmetric K > M > A > K
   advantage in [-1.0, 1.0], yielding 0.0 on self-comparison."
  [actor-sig target-sig]
  (let [actor  (normalize-composition actor-sig)
        target (normalize-composition target-sig)
        {:keys [km ma ak]} (rps-pair-terms actor target)
        raw    (+ km ak ma)]
    (max -1.0 (min 1.0 raw))))

(s/fdef blend-signatures
  :args (s/cat :sig-a ::signature :sig-b ::signature :weight-a ::weight)
  :ret ::normalized-signature)
(defn ^:pure blend-signatures
  "Linearly blends two validated signatures (composition and scale) using weight-a
   in [0.0, 1.0], returning a normalized signature."
  [sig-a sig-b weight-a]
  (let [a        (make-signature sig-a)
        b        (make-signature sig-b)
        wa       (validate-weight weight-a)
        wb       (- 1.0 wa)
        m        (+ (* wa (:materia a)) (* wb (:materia b)))
        k        (+ (* wa (:kinturgy a)) (* wb (:kinturgy b)))
        ae       (+ (* wa (:aethel a)) (* wb (:aethel b)))
        blended-s (max 1.0 (min 10.0 (+ (* wa (:scale a)) (* wb (:scale b)))))]
    (assoc (normalize-triple m k ae) :scale blended-s)))

(s/fdef physics-cue
  :args (s/cat :actor-sig ::composition :target-sig ::composition)
  :ret ::physics-cue)
(defn ^:pure physics-cue
  "Returns a narrator-safe diegetic physics cue keyword describing the dominant
   elemental interaction between two compositions without leaking numeric values."
  [actor-sig target-sig]
  (let [actor  (normalize-composition actor-sig)
        target (normalize-composition target-sig)
        terms  (rps-pair-terms actor target)
        adv    (max -1.0 (min 1.0 (+ (:km terms) (:ak terms) (:ma terms))))]
    (select-dominant-cue adv terms)))

(s/fdef coupling-summary
  :args (s/cat :actor-sig ::signature :target-sig ::signature)
  :ret ::coupling-summary)
(defn ^:pure coupling-summary
  "Validates both signatures and summarizes cyclic advantage, scale delta,
   overwhelming flag, advantage side, physics cue, and antisymmetric :dice-modifier."
  [actor-sig target-sig]
  (let [actor       (make-signature actor-sig)
        target      (make-signature target-sig)
        terms       (rps-pair-terms actor target)
        rps-adv     (max -1.0 (min 1.0 (+ (:km terms) (:ak terms) (:ma terms))))
        scale-delta (- (:scale actor) (:scale target))
        clamped-sd  (max -4.0 (min 4.0 scale-delta))
        raw-mod     (+ (* 4.0 rps-adv) (* 1.5 clamped-sd))
        dice-mod    (max -10 (min 10 (symmetric-round raw-mod)))]
    {:rps-adv        rps-adv
     :scale-delta    scale-delta
     :overwhelming?  (>= (Math/abs scale-delta) 5.0)
     :advantage-side (classify-advantage-side rps-adv)
     :physics-cue    (select-dominant-cue rps-adv terms)
     :dice-modifier  dice-mod}))
