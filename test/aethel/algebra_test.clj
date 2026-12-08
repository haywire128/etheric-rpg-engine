(ns aethel.algebra-test
  "Unit, calibration, boundary, and generative property tests for aethel.algebra."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.algebra :as algebra]))

(def ^:private positive-component-gen
  "Generator for strictly positive finite component magnitudes."
  (gen/fmap #(/ (double %) 100.0) (gen/choose 1 1000)))

(def ^:private half-step-scale-gen
  "Generator for scales in [1.0, 10.0] including exact half-integers."
  (gen/fmap #(+ 1.0 (* 0.5 (double %))) (gen/choose 0 18)))

(def ^:private fine-scale-gen
  "Generator for fine-grained scales in [1.0, 10.0]."
  (gen/fmap #(/ (double %) 100.0) (gen/choose 100 1000)))

(deftest normalize-composition-happy-and-numeric-types-test
  (testing "Normalizes integer, double, ratio, and BigDecimal triples to sum 1.0"
    (let [n1 (algebra/normalize-composition {:materia 2 :kinturgy 3 :aethel 5})
          n2 (algebra/normalize-composition {:materia 1/2 :kinturgy 1/4 :aethel 1/4})
          n3 (algebra/normalize-composition {:materia 1.0M :kinturgy 1.0M :aethel 2.0M})]
      (is (s/valid? ::algebra/normalized-composition n1))
      (is (< (Math/abs (- (:materia n1) 0.2)) 1.0e-9))
      (is (< (Math/abs (- (:kinturgy n1) 0.3)) 1.0e-9))
      (is (< (Math/abs (- (:aethel n1) 0.5)) 1.0e-9))
      (is (s/valid? ::algebra/normalized-composition n2))
      (is (s/valid? ::algebra/normalized-composition n3))
      (is (< (Math/abs (- (+ (:materia n3) (:kinturgy n3) (:aethel n3)) 1.0)) 1.0e-9)))))

(deftest normalize-composition-invalid-inputs-test
  (testing "Rejects nil, non-map, missing keys, non-positive, NaN, Infinity, and overflow"
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition nil)))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition [1 2 3])))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia 1 :kinturgy 1})))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia 0 :kinturgy 1 :aethel 1})))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia -0.5 :kinturgy 1 :aethel 1})))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia Double/NaN :kinturgy 1 :aethel 1})))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia Double/POSITIVE_INFINITY :kinturgy 1 :aethel 1})))
    (is (thrown? clojure.lang.ExceptionInfo (algebra/normalize-composition {:materia "1" :kinturgy 1 :aethel 1})))
    (let [ex (try
               (algebra/normalize-composition {:materia Double/MAX_VALUE
                                               :kinturgy Double/MAX_VALUE
                                               :aethel 1.0})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
      (is (some? ex))
      (is (= :invalid-composition (:kind (ex-data ex)))))))

(deftest make-signature-validation-and-boundaries-test
  (testing "Accepts boundary scales 1.0 and 10.0 and rejects out-of-range or non-finite scales"
    (let [lo (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1 :scale 1})
          hi (algebra/make-signature {:materia 1 :kinturgy 2 :aethel 3 :scale 10.0M})]
      (is (s/valid? ::algebra/normalized-signature lo))
      (is (double? (:scale lo)))
      (is (= 1.0 (:scale lo)))
      (is (= 10.0 (:scale hi))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1 :scale 0.99})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1 :scale 10.01})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1 :scale Double/NaN})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/make-signature {:materia 1 :kinturgy 1 :aethel 1 :scale Double/POSITIVE_INFINITY})))))

(deftest blend-signatures-endpoints-and-midpoint-test
  (testing "Blends composition and scale linearly and rejects invalid weights"
    (let [sig-a {:materia 0.7 :kinturgy 0.2 :aethel 0.1 :scale 2.0}
          sig-b {:materia 0.1 :kinturgy 0.3 :aethel 0.6 :scale 8.0}
          at-1  (algebra/blend-signatures sig-a sig-b 1.0)
          at-0  (algebra/blend-signatures sig-a sig-b 0.0)
          mid   (algebra/blend-signatures sig-a sig-b 0.5)]
      (is (s/valid? ::algebra/normalized-signature at-1))
      (is (< (Math/abs (- (:scale at-1) 2.0)) 1.0e-9))
      (is (< (Math/abs (- (:scale at-0) 8.0)) 1.0e-9))
      (is (< (Math/abs (- (:scale mid) 5.0)) 1.0e-9))
      (is (< (Math/abs (- (:materia mid) 0.4)) 1.0e-9))
      (is (< (Math/abs (- (:kinturgy mid) 0.25)) 1.0e-9))
      (is (< (Math/abs (- (:aethel mid) 0.35)) 1.0e-9)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/blend-signatures {:materia 1 :kinturgy 1 :aethel 1 :scale 2}
                                           {:materia 1 :kinturgy 1 :aethel 1 :scale 4}
                                           -0.01)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/blend-signatures {:materia 1 :kinturgy 1 :aethel 1 :scale 2}
                                           {:materia 1 :kinturgy 1 :aethel 1 :scale 4}
                                           1.01)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (algebra/blend-signatures {:materia 1 :kinturgy 1 :aethel 1 :scale 2}
                                           {:materia 1 :kinturgy 1 :aethel 1 :scale 4}
                                           Double/NaN)))))

(deftest cyclic-calibration-and-physics-cue-test
  (testing "Near-pure K > M > A > K cycle approaches +1.0 and maps to expected diegetic cues"
    (let [near-k {:kinturgy 0.999998 :materia 0.000001 :aethel 0.000001}
          near-m {:materia 0.999998 :kinturgy 0.000001 :aethel 0.000001}
          near-a {:aethel 0.999998 :materia 0.000001 :kinturgy 0.000001}
          even-c {:materia 1.0 :kinturgy 1.0 :aethel 1.0}]
      (is (< (Math/abs (- 1.0 (algebra/rps-advantage near-k near-m))) 1.0e-5))
      (is (= :energy-overwhelming-matter (algebra/physics-cue near-k near-m)))
      (is (< (Math/abs (- 1.0 (algebra/rps-advantage near-m near-a))) 1.0e-5))
      (is (= :matter-anchoring-spacetime (algebra/physics-cue near-m near-a)))
      (is (< (Math/abs (- 1.0 (algebra/rps-advantage near-a near-k))) 1.0e-5))
      (is (= :spacetime-dispersing-energy (algebra/physics-cue near-a near-k)))
      (is (= :balanced-contest (algebra/physics-cue even-c even-c)))
      (is (= :energy-overwhelming-matter (algebra/physics-cue near-m near-k))))))

(deftest domain-calibration-fire-axe-trees-test
  (testing "Fire vs young Tree >> Axe vs Tree, and Fire vs Ancient Tree < Fire vs young Tree"
    (let [fire         {:kinturgy 0.85 :materia 0.10 :aethel 0.05 :scale 4.0}
          axe          {:materia 0.70 :kinturgy 0.20 :aethel 0.10 :scale 4.0}
          young-tree   {:materia 0.75 :kinturgy 0.15 :aethel 0.10 :scale 4.0}
          ancient-tree {:materia 0.35 :kinturgy 0.10 :aethel 0.55 :scale 7.0}
          fire-young   (algebra/rps-advantage fire young-tree)
          axe-young    (algebra/rps-advantage axe young-tree)
          fire-ancient (algebra/rps-advantage fire ancient-tree)]
      (is (> (- fire-young axe-young) 0.35))
      (is (< fire-ancient fire-young))
      (is (= :energy-overwhelming-matter (algebra/physics-cue fire young-tree))))))

(deftest coupling-summary-half-integer-rounding-and-flags-test
  (testing "Symmetric half-away-from-zero rounding, overwhelming flag, and clamping to [-10, 10]"
    (let [even-a  {:materia 1 :kinturgy 1 :aethel 1 :scale 5.0}
          even-b  {:materia 1 :kinturgy 1 :aethel 1 :scale 4.0}
          sum-ab  (algebra/coupling-summary even-a even-b)
          sum-ba  (algebra/coupling-summary even-b even-a)
          giant   {:kinturgy 0.99 :materia 0.005 :aethel 0.005 :scale 10.0}
          pebble  {:materia 0.99 :kinturgy 0.005 :aethel 0.005 :scale 1.0}
          sum-gp  (algebra/coupling-summary giant pebble)
          sum-pg  (algebra/coupling-summary pebble giant)]
      (is (s/valid? ::algebra/coupling-summary sum-ab))
      (is (= 2 (:dice-modifier sum-ab)))
      (is (= -2 (:dice-modifier sum-ba)))
      (is (= :even (:advantage-side sum-ab)))
      (is (false? (:overwhelming? sum-ab)))
      (is (= 10 (:dice-modifier sum-gp)))
      (is (= -10 (:dice-modifier sum-pg)))
      (is (true? (:overwhelming? sum-gp)))
      (is (= :actor (:advantage-side sum-gp)))
      (is (= :target (:advantage-side sum-pg))))))

(deftest rps-advantage-symmetry-and-bounds-property-test
  (testing "Generative law: antisymmetry, self-zero, [-1, 1] bounds, and exact dice-modifier negation"
    (let [result (tc/quick-check
                   40
                   (prop/for-all [ma positive-component-gen
                                  ka positive-component-gen
                                  aa positive-component-gen
                                  sa half-step-scale-gen
                                  mb positive-component-gen
                                  kb positive-component-gen
                                  ab positive-component-gen
                                  sb half-step-scale-gen]
                     (let [a    {:materia ma :kinturgy ka :aethel aa :scale sa}
                           b    {:materia mb :kinturgy kb :aethel ab :scale sb}
                           ab-v (algebra/rps-advantage a b)
                           ba-v (algebra/rps-advantage b a)
                           aa-v (algebra/rps-advantage a a)
                           c-ab (algebra/coupling-summary a b)
                           c-ba (algebra/coupling-summary b a)]
                       (and (<= -1.0 ab-v 1.0)
                            (< (Math/abs aa-v) 1.0e-12)
                            (< (Math/abs (+ ab-v ba-v)) 1.0e-9)
                            (s/valid? ::algebra/coupling-summary c-ab)
                            (s/valid? ::algebra/coupling-summary c-ba)
                            (= (:dice-modifier c-ab) (- (:dice-modifier c-ba)))
                            (= (:physics-cue c-ab) (:physics-cue c-ba))))))]
      (is (:pass? result) (pr-str result)))))

(deftest blend-signatures-conservation-property-test
  (testing "Generative law: blending preserves valid normalized signature and scale bounds"
    (let [weight-gen (gen/fmap #(/ (double %) 100.0) (gen/choose 0 100))
          result     (tc/quick-check
                       40
                       (prop/for-all [ma positive-component-gen
                                      ka positive-component-gen
                                      aa positive-component-gen
                                      sa fine-scale-gen
                                      mb positive-component-gen
                                      kb positive-component-gen
                                      ab positive-component-gen
                                      sb fine-scale-gen
                                      w  weight-gen]
                         (let [a       {:materia ma :kinturgy ka :aethel aa :scale sa}
                               b       {:materia mb :kinturgy kb :aethel ab :scale sb}
                               blended (algebra/blend-signatures a b w)
                               lo-s    (min sa sb)
                               hi-s    (max sa sb)]
                           (and (s/valid? ::algebra/normalized-signature blended)
                                (<= (- lo-s 1.0e-9) (:scale blended) (+ hi-s 1.0e-9))))))]
      (is (:pass? result) (pr-str result)))))
