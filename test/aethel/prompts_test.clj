(ns aethel.prompts-test
  "Unit, zero-trust guard, budget, and generative tests for aethel.prompts."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.prompts :as prompts]))

(def ^:private all-six-roles
  "The six canonical engine roles."
  [:dream-weaver
   :narrator-oracle
   :codeact-director
   :simula-weaver
   :precommit-critic
   :trajectory-witness])

(deftest role-spec-all-six-roles-test
  (testing "every one of the 6 roles resolves to a complete role specification"
    (doseq [r all-six-roles]
      (let [spec-map (prompts/role-spec r)]
        (is (= r (:role spec-map)))
        (is (string? (:system-prompt spec-map)))
        (is (not (string/blank? (:system-prompt spec-map))))
        (is (qualified-keyword? (:output-spec spec-map)))
        (is (some? (s/get-spec (:output-spec spec-map))))
        (is (pos-int? (:max-tokens spec-map)))
        (is (double? (:temperature spec-map)))
        (is (Double/isFinite (:temperature spec-map)))))))

(deftest role-spec-unknown-role-throws-test
  (testing "unknown roles fail closed with ex-info {:kind :unknown-role}"
    (let [data (try
                 (prompts/role-spec :rogue-role)
                 nil
                 (catch clojure.lang.ExceptionInfo ex
                   (ex-data ex)))]
      (is (= :unknown-role (:kind data)))
      (is (= :rogue-role (:role data))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (prompts/role-spec nil)))))

(deftest all-roles-within-line-budget-test
  (testing "all 6 prompts satisfy the <= 45 line budget and fail tighter budgets"
    (is (true? (prompts/all-roles-within-line-budget? 45)))
    (is (true? (prompts/all-roles-within-line-budget? 20)))
    (is (false? (prompts/all-roles-within-line-budget? 3)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (prompts/all-roles-within-line-budget? 0)))))

(deftest build-role-request-valid-narrator-test
  (testing "safe projected scene builds a complete narrator request map"
    (let [ctx {:scene {:display "Ashen Quay"
                       :narrative-cues ["wet cedar planks" "bell buoy"]
                       :active-effect-cues ["warm copper ring"]
                       :player/foreground-focus "dockmaster"
                       :entities [{:display "the ferryman"}
                                  {:display "Sera" :entity/name "Sera" :introduced? true}]
                       :arcs [{:arc/id :arc/harbor :status :active}]}}
          req (prompts/build-role-request :narrator-oracle ctx)]
      (is (= :narrator-oracle (:role req)))
      (is (= ::prompts/narrator-oracle-output (:output-spec req)))
      (is (pos-int? (:max-tokens req)))
      (is (string/includes? (:user-payload req) "Ashen Quay")))))

(deftest build-role-request-blocks-unsafe-projections-test
  (testing "narrator request throws :unsafe-projection on raw dice, mka, unintroduced name, or dormant arc"
    (doseq [bad-scene
            [{:display "Quay" :narrative-cues ["fog"] :dice [3 6]}
             {:display "Quay" :narrative-cues ["fog"] :mka [0.6 0.2 0.2]}
             {:display "Quay" :narrative-cues ["fog"] :stats {:m 0.5 :k 0.3 :a 0.2}}
             {:display "Quay" :narrative-cues ["fog"]
              :entities [{:display "stranger" :entity/name "Vaelor" :introduced? false}]}
             {:display "Quay" :narrative-cues ["fog"]
              :entities [{:display "stranger" :entity/name "Vaelor"}]}
             {:display "Quay" :narrative-cues ["fog"]
              :arcs [{:arc/id :arc/crown :status :dormant}]}
             nil]]
      (let [data (try
                   (prompts/build-role-request :narrator-oracle {:scene bad-scene})
                   nil
                   (catch clojure.lang.ExceptionInfo ex
                     (ex-data ex)))]
        (is (= :unsafe-projection (:kind data)))))))

(deftest build-role-request-non-narrator-roles-test
  (testing "other five roles build serialized EDN payloads without requiring :scene"
    (doseq [r (remove #{:narrator-oracle} all-six-roles)]
      (let [req (prompts/build-role-request r {:turn 1 :mode :jit-locale})]
        (is (= r (:role req)))
        (is (string/includes? (:user-payload req) ":turn 1"))))))

(deftest valid-scene-projection-edge-cases-test
  (testing "rejects non-map, blank display, empty cues with blanks, and non-finite numbers"
    (is (false? (prompts/valid-scene-projection? "not-a-map")))
    (is (false? (prompts/valid-scene-projection? {:display "" :narrative-cues ["mist"]})))
    (is (false? (prompts/valid-scene-projection? {:display "Quay" :narrative-cues [" "]})))
    (is (false? (prompts/valid-scene-projection?
                 {:display "Quay" :narrative-cues ["mist"] :temp Double/NaN})))))

(deftest role-output-specs-validation-test
  (testing "all six registered role output specs validate canonical payloads"
    (is (s/valid? ::prompts/dream-weaver-output
                  {:extractions [{:axis :identity :value "salt-stained courier"}]
                   :wake-now false
                   :prose "Lantern smoke curls across warm stone."}))
    (is (s/valid? ::prompts/narrator-oracle-output
                  {:narrative "Cold rain patters against your collar."
                   :spoken-names ["Sera"]
                   :new-motifs ["rain collar"]}))
    (is (s/valid? ::prompts/codeact-director-output
                  {:code "(perceive-scene)" :dt-minutes 5 :intent :observe}))
    (is (s/valid? ::prompts/simula-weaver-output
                  {:mode :jit-locale
                   :nodes [{:id :loc/quay :display "Ashen Quay"}]
                   :entailments ["tidal harbor"]}))
    (is (s/valid? ::prompts/precommit-critic-output
                  {:ok? true :verdict :approve :violations []}))
    (is (not (s/valid? ::prompts/precommit-critic-output
                       {:ok? true :verdict :revise :violations ["leak"]})))
    (is (s/valid? ::prompts/trajectory-witness-output
                  {:arc-updates [{:arc/id :arc/harbor :delta 0.2 :reason "aided dockmaster"}]
                   :foreground-focus "dockmaster"
                   :anti-hijack-ok? true}))))

(deftest generative-narrator-request-safety-property-test
  (testing "valid projected scenes always build narrator requests while dormant arcs always fail"
    (let [label-gen (gen/fmap #(str "place-" %) gen/s-pos-int)
          cue-gen (gen/fmap #(str "cue-" %) gen/s-pos-int)]
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [display label-gen
                           cues (gen/vector cue-gen 1 3)
                           arc-num gen/s-pos-int]
              (let [safe-scene {:display display
                                :narrative-cues cues
                                :arcs [{:arc/id (keyword "arc" (str "a" arc-num))
                                        :status :active}]}
                    bad-scene (assoc safe-scene :arcs [{:arc/id (keyword "arc" (str "a" arc-num))
                                                        :status :dormant}])
                    req (prompts/build-role-request :narrator-oracle {:scene safe-scene})
                    blocked? (try
                               (prompts/build-role-request :narrator-oracle {:scene bad-scene})
                               false
                               (catch clojure.lang.ExceptionInfo ex
                                 (= :unsafe-projection (:kind (ex-data ex)))))]
                (and (= :narrator-oracle (:role req))
                     (string/includes? (:user-payload req) display)
                     blocked?)))))))))
