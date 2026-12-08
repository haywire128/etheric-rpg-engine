(ns aethel.dice-test
  "Unit, boundary, symmetry, and generative property tests for aethel.dice."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.dice :as dice]))

(def ^:private mirror-band-map
  "Bijection pairing Fortune bands with their mirrored Folly bands and clashes with themselves."
  {:clean-triumph              :catastrophic-folly
   :catastrophic-folly         :clean-triumph
   :hard-won-with-complication :setback-with-silver-lining
   :setback-with-silver-lining :hard-won-with-complication
   :solid-success              :costly-mishap
   :costly-mishap              :solid-success
   :quiet-edge                 :narrow-setback
   :narrow-setback             :quiet-edge
   :dramatic-clash             :dramatic-clash
   :tense-stalemate            :tense-stalemate})

(def ^:private mirror-direction-map
  "Mirror mapping for outcome directions."
  {:fortune :folly
   :folly   :fortune
   :clash   :clash})

(deftest stakes-warranted-nil-and-routine-cases-test
  (testing "Nil-safe gating and explicit mapping for routine vs risky/contested actions"
    (is (= {:warranted? true :reason :contested-or-risky}
           (dice/stakes-warranted? nil)))
    (is (= {:warranted? false :reason :uncontested-observation}
           (dice/stakes-warranted? {:action-kind :observe})))
    (is (= {:warranted? false :reason :uncontested-observation}
           (dice/stakes-warranted? {:action-kind :listen :contested? false :risk-level :none})))
    (is (= {:warranted? false :reason :uncontested-observation}
           (dice/stakes-warranted? {:action-kind :rest-safe :risk-level :none})))
    (is (= {:warranted? false :reason :routine-dialogue}
           (dice/stakes-warranted? {:action-kind :speak-casual})))
    (is (= {:warranted? true :reason :contested-or-risky}
           (dice/stakes-warranted? {:action-kind :observe :contested? true})))
    (is (= {:warranted? true :reason :contested-or-risky}
           (dice/stakes-warranted? {:action-kind :speak-casual :risk-level :low})))
    (is (= {:warranted? true :reason :contested-or-risky}
           (dice/stakes-warranted? {:action-kind :climb :risk-level :none})))))

(deftest roll-2d20-valid-and-invalid-rng-test
  (testing "Maps 0..19 RNG outputs to 1..20 and rejects invalid RNGs or out-of-range values"
    (let [idx  (volatile! 0)
          vals [0 19]
          rng  (fn [n]
                 (is (= 20 n))
                 (nth vals (dec (vswap! idx inc))))
          pair (dice/roll-2d20 rng)]
      (is (= {:raw-fortune 1 :raw-folly 20} pair))
      (is (s/valid? ::dice/rolled-pair pair)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/roll-2d20 nil)))
    (let [ex-hi (try (dice/roll-2d20 (constantly 20))
                     nil
                     (catch clojure.lang.ExceptionInfo e e))
          ex-lo (try (dice/roll-2d20 (constantly -1))
                     nil
                     (catch clojure.lang.ExceptionInfo e e))
          ex-str (try (dice/roll-2d20 (constantly "10"))
                      nil
                      (catch clojure.lang.ExceptionInfo e e))]
      (is (= :invalid-rng-output (:kind (ex-data ex-hi))))
      (is (= :invalid-rng-output (:kind (ex-data ex-lo))))
      (is (= :invalid-rng-output (:kind (ex-data ex-str)))))))

(deftest evaluate-roll-all-ten-bands-and-precedence-test
  (testing "Covers all 10 outcome bands including exact precedence and boundary thresholds"
    (is (= :dramatic-clash
           (:outcome-band (dice/evaluate-roll 13 13 nil nil))))
    (is (= :tense-stalemate
           (:outcome-band (dice/evaluate-roll 12 12 nil nil))))
    (is (= :clean-triumph
           (:outcome-band (dice/evaluate-roll 17 9 nil nil))))
    (is (= :solid-success
           (:outcome-band (dice/evaluate-roll 18 10 nil nil))))
    (is (= :hard-won-with-complication
           (:outcome-band (dice/evaluate-roll 19 13 [2] nil))))
    (is (= :solid-success
           (:outcome-band (dice/evaluate-roll 14 10 nil nil))))
    (is (= :quiet-edge
           (:outcome-band (dice/evaluate-roll 13 10 nil nil))))
    (is (= :catastrophic-folly
           (:outcome-band (dice/evaluate-roll 9 17 nil nil))))
    (is (= :costly-mishap
           (:outcome-band (dice/evaluate-roll 10 18 nil nil))))
    (is (= :setback-with-silver-lining
           (:outcome-band (dice/evaluate-roll 13 19 [-2] nil))))
    (is (= :costly-mishap
           (:outcome-band (dice/evaluate-roll 10 14 nil nil))))
    (is (= :narrow-setback
           (:outcome-band (dice/evaluate-roll 10 13 nil nil))))))

(deftest evaluate-roll-modifiers-clamping-and-cues-test
  (testing "Sums integer and structured modifiers, clamps to [-12, 12], and propagates cues"
    (let [mods [{:label "high-ground" :value 6}
                {:source :training :delta 5}
                4]
          res  (dice/evaluate-roll 10 10 mods {:dice-modifier 5
                                               :physics-cue :energy-overwhelming-matter})
          lo   (dice/evaluate-roll 10 10 [{:source :wound :delta -10}] {:dice-modifier -10})]
      (is (s/valid? ::dice/roll-evaluation res))
      (is (= 12 (:mod-total res)))
      (is (= 12 (get-in res [:dice :eff-margin])))
      (is (= mods (:modifiers res)))
      (is (= :energy-overwhelming-matter (get-in res [:narrative-cues :physics-cue])))
      (is (= :moderate (get-in res [:narrative-cues :intensity-tier])))
      (is (true? (get-in res [:narrative-cues :friction-present?])))
      (is (= -12 (:mod-total lo))))))

(deftest evaluate-roll-intensity-tiers-and-friction-test
  (testing "Intensity tier boundaries 0.40 and 0.70 and friction-present? semantics"
    (let [low-clean (dice/evaluate-roll 9 1 nil nil)
          mod-clean (dice/evaluate-roll 12 4 nil nil)
          hi-hard   (dice/evaluate-roll 15 13 nil nil)
          low-clash (dice/evaluate-roll 3 3 nil nil)]
      (is (= :low (get-in low-clean [:narrative-cues :intensity-tier])))
      (is (false? (get-in low-clean [:narrative-cues :friction-present?])))
      (is (= :moderate (get-in mod-clean [:narrative-cues :intensity-tier])))
      (is (false? (get-in mod-clean [:narrative-cues :friction-present?])))
      (is (= :high (get-in hi-hard [:narrative-cues :intensity-tier])))
      (is (true? (get-in hi-hard [:narrative-cues :friction-present?])))
      (is (true? (get-in low-clash [:narrative-cues :friction-present?]))))))

(deftest evaluate-roll-invalid-inputs-test
  (testing "Rejects out-of-range dice, malformed modifiers, and malformed coupling"
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 0 10 nil nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 21 10 nil nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 0 nil nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 21 nil nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 10 ["bad"] nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 10 [{:label "no-val"}] nil)))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 10 nil {:dice-modifier 1.5})))
    (is (thrown? clojure.lang.ExceptionInfo (dice/evaluate-roll 10 10 nil {:physics-cue :unknown})))))

(deftest resolve-action-skips-rng-when-unwarranted-test
  (testing "Unwarranted actions never invoke rng-fn and return uncontested narrative cues"
    (let [exploding-rng (fn [_] (throw (ex-info "RNG must not be called" {:kind :unexpected-call})))
          obs-res       (dice/resolve-action {:action-kind :observe} exploding-rng)
          talk-res      (dice/resolve-action {:action-kind :speak-casual :risk-level :none} exploding-rng)]
      (is (s/valid? ::dice/resolve-result obs-res))
      (is (= {:rolled? false
              :reason :uncontested-observation
              :narrative-cues {:outcome-band :uncontested
                               :intensity-tier :low
                               :friction-present? false
                               :physics-cue :none}}
             obs-res))
      (is (= :routine-dialogue (:reason talk-res))))))

(deftest resolve-action-warranted-executes-roll-test
  (testing "Warranted actions roll 2d20 and forward modifiers and coupling into evaluation"
    (let [idx (volatile! 0)
          rng (fn [_] (nth [16 4] (dec (vswap! idx inc))))
          res (dice/resolve-action {:action-kind :duel
                                    :contested? true
                                    :modifiers [{:label "stance" :value 2}]
                                    :algebra-coupling {:dice-modifier 1
                                                       :physics-cue :matter-anchoring-spacetime}}
                                   rng)]
      (is (s/valid? ::dice/resolve-result res))
      (is (true? (:rolled? res)))
      (is (= 17 (get-in res [:dice :raw-fortune])))
      (is (= 5 (get-in res [:dice :raw-folly])))
      (is (= 3 (:mod-total res)))
      (is (= :clean-triumph (:outcome-band res)))
      (is (= :matter-anchoring-spacetime (get-in res [:narrative-cues :physics-cue]))))))

(deftest dice-mirror-symmetry-property-test
  (testing "Generative law: swapping (f, fo) and negating modifiers + coupling mirrors direction and band"
    (let [die-gen (gen/choose 1 20)
          mod-gen (gen/choose -15 15)
          result  (tc/quick-check
                    40
                    (prop/for-all [f   die-gen
                                   fo  die-gen
                                   sm  mod-gen
                                   cm  (gen/choose -10 10)]
                      (let [r1 (dice/evaluate-roll f fo [sm] {:dice-modifier cm})
                            r2 (dice/evaluate-roll fo f [(- sm)] {:dice-modifier (- cm)})
                            d1 (get-in r1 [:dice :direction])
                            d2 (get-in r2 [:dice :direction])
                            b1 (:outcome-band r1)
                            b2 (:outcome-band r2)]
                        (and (s/valid? ::dice/roll-evaluation r1)
                             (s/valid? ::dice/roll-evaluation r2)
                             (= (get mirror-direction-map d1) d2)
                             (= (get mirror-band-map b1) b2)
                             (= (get-in r1 [:dice :eff-margin]) (- (get-in r2 [:dice :eff-margin])))
                             (= (get-in r1 [:dice :intensity]) (get-in r2 [:dice :intensity]))
                             (= (get-in r1 [:dice :counter-force]) (get-in r2 [:dice :counter-force]))))))]
      (is (:pass? result) (pr-str result)))))

(deftest tie-neutrality-property-test
  (testing "Generative law: zero effective margin always classifies as :clash without directional bias"
    (let [result (tc/quick-check
                   40
                   (prop/for-all [f (gen/choose 1 20)]
                     (let [res (dice/evaluate-roll f f nil nil)]
                       (and (= :clash (get-in res [:dice :direction]))
                            (contains? #{:dramatic-clash :tense-stalemate} (:outcome-band res))
                            (true? (get-in res [:narrative-cues :friction-present?]))))))]
      (is (:pass? result) (pr-str result)))))
