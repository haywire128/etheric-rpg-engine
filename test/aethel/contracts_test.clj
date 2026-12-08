(ns aethel.contracts-test
  "Unit, security-firewall, boundary, and generative property tests for aethel.contracts."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.contracts :as contracts]))

(def ^:private base-scene-projection
  "Minimal valid zero-trust scene projection for contract testing."
  {:location   [:realm :ironhold :courtyard]
   :play-scale :local
   :clock      (contracts/derive-clock 540)
   :present    [{:display      "A tall woman in rain-dark wool"
                 :known-name   nil
                 :bodily-state :hale
                 :posture      :standing}
                {:display      "Alden"
                 :known-name   "Alden"
                 :entity/name  "Alden"
                 :bodily-state :fatigued
                 :posture      :sitting}]
   :arcs       [{:arc/state :active :life-path :courtly :beat-kind :oath}]
   :player     {:bodily-state :hale :posture :standing :dream-axis :station}
   :player/foreground-focus {:target :gate-warden :intent :negotiate :arc :courtly}
   :narrative-cues {:outcome-band      :solid-success
                    :intensity-tier    :moderate
                    :friction-present? false
                    :physics-cue       :balanced-contest
                    :friction          :wet-cobbles}
   :recent-beats [:discovery :promise]})

(deftest spec-registry-core-enums-and-shapes-test
  (testing "All canonical specs validate expected domain values and reject invalid values"
    (is (s/valid? ::contracts/location-path [:region :keep]))
    (is (not (s/valid? ::contracts/location-path [])))
    (is (s/valid? ::contracts/play-scale :intimate))
    (is (s/valid? ::contracts/dream-axis :companion))
    (is (not (s/valid? ::contracts/dream-axis :unknown)))
    (is (s/valid? ::contracts/life-path :arcane))
    (is (s/valid? ::contracts/arc-state :foreground))
    (is (s/valid? ::contracts/beat-kind :founding))
    (is (s/valid? ::contracts/bodily-state :fever-weak))
    (is (s/valid? ::contracts/posture :mounted))
    (is (s/valid? ::contracts/physics-cue :spacetime-dispersing-energy))
    (is (s/valid? :seed/entailments {:must-satisfy #{:noble} :must-forbid #{:alley}}))
    (is (s/valid? :player/foreground-focus {:target :seal :intent :inspect :arc :sovereign}))
    (is (s/valid? ::contracts/violation-kind :dormant-hook-leak))))

(deftest derive-clock-time-bands-and-seasons-test
  (testing "Exact time-of-day transitions, 90-day seasons, and 360-day year rollover"
    (is (= {:epoch-min 0 :day-min 0 :time-of-day :night :day-of-year 1 :season :spring :year 1}
           (contracts/derive-clock 0)))
    (is (= :night (:time-of-day (contracts/derive-clock 299))))
    (is (= :dawn (:time-of-day (contracts/derive-clock 300))))
    (is (= :morning (:time-of-day (contracts/derive-clock 420))))
    (is (= :noon (:time-of-day (contracts/derive-clock 660))))
    (is (= :afternoon (:time-of-day (contracts/derive-clock 840))))
    (is (= :dusk (:time-of-day (contracts/derive-clock 1080))))
    (is (= :night (:time-of-day (contracts/derive-clock 1260))))
    (is (= :night (:time-of-day (contracts/derive-clock 1439))))
    (is (= {:day-of-year 90 :season :spring :year 1}
           (select-keys (contracts/derive-clock (* 89 1440)) [:day-of-year :season :year])))
    (is (= {:day-of-year 91 :season :summer :year 1}
           (select-keys (contracts/derive-clock (* 90 1440)) [:day-of-year :season :year])))
    (is (= {:day-of-year 181 :season :autumn :year 1}
           (select-keys (contracts/derive-clock (* 180 1440)) [:day-of-year :season :year])))
    (is (= {:day-of-year 271 :season :winter :year 1}
           (select-keys (contracts/derive-clock (* 270 1440)) [:day-of-year :season :year])))
    (is (= {:day-of-year 1 :season :spring :year 2}
           (select-keys (contracts/derive-clock (* 360 1440)) [:day-of-year :season :year])))))

(deftest derive-clock-invalid-inputs-test
  (testing "Rejects negative, non-integer, and nil epoch-min values"
    (is (thrown? clojure.lang.ExceptionInfo (contracts/derive-clock -1)))
    (is (thrown? clojure.lang.ExceptionInfo (contracts/derive-clock 12.5)))
    (is (thrown? clojure.lang.ExceptionInfo (contracts/derive-clock nil)))
    (is (thrown? clojure.lang.ExceptionInfo (contracts/derive-clock "0")))))

(deftest check-entailments-invariant-nine-test
  (testing "Blocks :noble waking in an :alley and handles nil-safe and satisfied cases"
    (let [entailments {:must-satisfy #{:noble :manor}
                       :must-forbid  #{:alley :gutter}}
          bad         (contracts/check-entailments entailments #{:noble :alley})
          good        (contracts/check-entailments entailments [:noble :manor :hearth])
          empty-res   (contracts/check-entailments nil nil)]
      (is (s/valid? ::contracts/entailment-check bad))
      (is (= {:satisfied? false
              :missing #{:manor}
              :forbidden-present #{:alley}}
             bad))
      (is (= {:satisfied? true
              :missing #{}
              :forbidden-present #{}}
             good))
      (is (= {:satisfied? true
              :missing #{}
              :forbidden-present #{}}
             empty-res)))))

(deftest valid-scene-projection-firewall-test
  (testing "Accepts clean projection and blocks leaked names, raw mechanics, and dormant arcs"
    (is (true? (contracts/valid-scene-projection? base-scene-projection)))
    (is (false? (contracts/valid-scene-projection? nil)))
    (is (false? (contracts/valid-scene-projection?
                  (assoc-in base-scene-projection [:present 0 :entity/name] "Vaelen"))))
    (is (false? (contracts/valid-scene-projection?
                  (assoc-in base-scene-projection [:present 0] {:display "Stranger"
                                                                :known-name "   "
                                                                :entity/name "Vaelen"}))))
    (is (false? (contracts/valid-scene-projection?
                  (assoc base-scene-projection :dice {:raw-fortune 15 :raw-folly 4}))))
    (is (false? (contracts/valid-scene-projection?
                  (assoc-in base-scene-projection [:player :mka] {:m 0.5 :k 0.3 :a 0.2}))))
    (is (false? (contracts/valid-scene-projection?
                  (assoc-in base-scene-projection [:player :signature]
                            {:materia 0.5 :kinturgy 0.3 :aethel 0.2}))))
    (is (false? (contracts/valid-scene-projection?
                  (assoc-in base-scene-projection [:player :roll] {:raw-fortune 12}))))
    (is (false? (contracts/valid-scene-projection?
                  (update base-scene-projection :arcs conj {:arc/state :dormant}))))))

(deftest valid-narrator-output-pure-edn-gate-test
  (testing "Checks structure and case-folded :spoken-names without scanning :narrative prose"
    (let [prose-with-name {:narrative    "Vaelen lurks in the rain, rolling twenty stones down the stair."
                           :spoken-names ["Alden"]
                           :new-motifs   ["rain-on-slate"]}
          leaked-spoken   {:narrative    "A quiet corridor stretches ahead."
                           :spoken-names ["  VAELEN  "]
                           :new-motifs   []}
          bad-shape       {:narrative    "   "
                           :spoken-names []
                           :new-motifs   []}
          res-prose       (contracts/valid-narrator-output? prose-with-name ["Vaelen" "Mira"])
          res-nil-forb    (contracts/valid-narrator-output? leaked-spoken nil)
          res-leaked      (contracts/valid-narrator-output? leaked-spoken ["Vaelen"])
          res-bad         (contracts/valid-narrator-output? bad-shape ["Vaelen"])
          res-nil-out     (contracts/valid-narrator-output? nil ["Vaelen"])]
      (is (s/valid? ::contracts/narrator-validation res-prose))
      (is (= {:ok? true :errors []} res-prose))
      (is (= {:ok? true :errors []} res-nil-forb))
      (is (false? (:ok? res-leaked)))
      (is (= [{:kind :forbidden-spoken-name :detail "  VAELEN  "}] (:errors res-leaked)))
      (is (false? (:ok? res-bad)))
      (is (= :invalid-structure (:kind (first (:errors res-bad)))))
      (is (false? (:ok? res-nil-out)))
      (is (= :invalid-structure (:kind (first (:errors res-nil-out))))))))

(deftest valid-critic-verdict-consistency-test
  (testing "Enforces :ok? <=> empty :violations and rejects malformed verdicts"
    (is (true? (contracts/valid-critic-verdict?
                 {:ok? true :violations [] :verdict :approve})))
    (is (true? (contracts/valid-critic-verdict?
                 {:ok? false
                  :violations [{:kind :dice-jargon
                                :reason "Referenced 2d20 roll mechanics"
                                :excerpt "rolled a natural twenty"}]
                  :verdict :revise
                  :guidance "Rewrite using purely sensory language"})))
    (is (false? (contracts/valid-critic-verdict?
                  {:ok? true
                   :violations [{:kind :keyword-leak :reason "Leaked :solid-success"}]})))
    (is (false? (contracts/valid-critic-verdict?
                  {:ok? false :violations []})))
    (is (false? (contracts/valid-critic-verdict?
                  {:ok? false
                   :violations [{:kind :unknown-kind :reason "Bad enum"}]})))
    (is (false? (contracts/valid-critic-verdict? nil)))))

(deftest derive-clock-monotonicity-property-test
  (testing "Generative law: non-negative epoch-min + positive dt yields valid clock with non-decreasing year"
    (let [result (tc/quick-check
                   40
                   (prop/for-all [epoch-min gen/nat
                                  dt        gen/s-pos-int]
                     (let [c1 (contracts/derive-clock epoch-min)
                           c2 (contracts/derive-clock (+' epoch-min dt))]
                       (and (s/valid? ::contracts/world-clock c1)
                            (s/valid? ::contracts/world-clock c2)
                            (>= (:year c2) (:year c1))
                            (or (> (:year c2) (:year c1))
                                (> (:day-of-year c2) (:day-of-year c1))
                                (and (= (:day-of-year c2) (:day-of-year c1))
                                     (> (:day-min c2) (:day-min c1))))))))]
      (is (:pass? result) (pr-str result)))))

(deftest entailments-partition-property-test
  (testing "Generative law: :missing and :forbidden-present are disjoint and govern :satisfied?"
    (let [tag-pool  [:noble :alley :manor :dock :oath :curse :hearth :forest]
          mask->set (fn [mask]
                      (into #{}
                            (keep-indexed (fn [idx tag]
                                            (when (bit-test mask idx) tag)))
                            tag-pool))
          mask-gen  (gen/choose 0 255)
          result    (tc/quick-check
                      40
                      (prop/for-all [req-mask  mask-gen
                                     forb-mask mask-gen
                                     seen-mask mask-gen]
                        (let [req-tags  (mask->set req-mask)
                              forb-tags (mask->set forb-mask)
                              seen-tags (mask->set seen-mask)
                              res       (contracts/check-entailments {:must-satisfy req-tags
                                                                      :must-forbid  forb-tags}
                                                                     seen-tags)]
                          (and (s/valid? ::contracts/entailment-check res)
                               (= (:satisfied? res)
                                  (and (empty? (:missing res))
                                       (empty? (:forbidden-present res))))
                               (every? #(not (contains? seen-tags %)) (:missing res))
                               (every? #(contains? seen-tags %) (:forbidden-present res))))))]
      (is (:pass? result) (pr-str result)))))
