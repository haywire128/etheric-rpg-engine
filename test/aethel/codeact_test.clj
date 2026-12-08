(ns aethel.codeact-test
  "Unit, sandbox allowlist, atomic rollback, retry, and generative conservation tests for aethel.codeact."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.codeact :as codeact]
            [aethel.llm :as llm]))

(defn- ^:pure sample-bindings
  "Builds a valid map containing all 16 curated zero-I/O sandbox functions."
  []
  {:perceive-scene (fn [s] (:scene s))
   :query-facts (fn [_] [])
   :recall-entity (fn [_] nil)
   :recall-arc (fn [_] nil)
   :assert-fact! (fn [s f] (update s :facts (fnil conj []) f))
   :retract-fact! (fn [s f] (update s :facts #(vec (remove #{f} %))))
   :fire-rules! (fn [s] s)
   :propose-transition! (fn [s t] (assoc s :transition t))
   :expand-taxonomy! (fn [s _] s)
   :materialize-locale! (fn [s _] s)
   :deepen-entity! (fn [s _] s)
   :critic-verify (fn [_] {:ok? true :verdict :approve :violations []})
   :resolve-stakes (fn [_] :clean)
   :record-dream-choice! (fn [s c] (update s :dream (fnil conj []) c))
   :wake-up! (fn [s] (assoc s :awake? true))
   :invoke-role (fn [_ _] {})})

(def ^:private safe-scene
  "Zero-trust compliant scene fixture for atomic turn tests."
  {:display "Ashen Quay"
   :narrative-cues ["cold drizzle on planks" "tolling bell buoy"]
   :active-effect-cues ["copper ring warms"]
   :player/foreground-focus "harbor watch"})

(def ^:private base-state
  "Immutable starting turn state fixture."
  {:turn 1
   :clock-minutes 10
   :scene safe-scene
   :facts [:at-quay]})

(deftest make-sandbox-env-accepts-all-16-allowlisted-bindings-test
  (testing "accepts all 16 allowlisted keyword and symbol bindings with zero classes and zero I/O"
    (let [env (codeact/make-sandbox-env (sample-bindings))
          sym-env (codeact/make-sandbox-env {'perceive-scene (fn [s] s) 'wake-up! (fn [s] s)})]
      (is (= 16 (count (:bindings env))))
      (is (= {} (:classes env)))
      (is (false? (:io-enabled? env)))
      (is (contains? (:deny env) 'eval))
      (is (contains? (:deny env) 'load-string))
      (is (contains? (:deny env) 'slurp))
      (is (= 2 (count (:bindings sym-env)))))))

(deftest make-sandbox-env-rejects-disallowed-bindings-test
  (testing "rejects disallowed or unsafe bindings with ex-info {:kind :disallowed-binding}"
    (doseq [bad-key [:eval 'load-string :slurp :spit :rogue/fn :exec-shell]]
      (let [data (try
                   (codeact/make-sandbox-env {bad-key (fn [] nil)})
                   nil
                   (catch clojure.lang.ExceptionInfo ex
                     (ex-data ex)))]
        (is (= :disallowed-binding (:kind data)))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (codeact/make-sandbox-env {:perceive-scene "not-a-fn"})))))

(deftest eval-director-code-happy-and-error-paths-test
  (testing "evaluates bounded snippets cleanly and catches exceptions without throwing"
    (let [env (codeact/make-sandbox-env (sample-bindings))
          ok-res (codeact/eval-director-code "(perceive-scene)" env (fn [_ ctx] {:seen (count (:bindings ctx))}))
          err-res (codeact/eval-director-code "(boom)" env (fn [_ _] (throw (ex-info "Sandbox fault" {}))))
          blank-res (codeact/eval-director-code "   " env (fn [_ _] {}))
          long-code (apply str (interpose "\n" (repeat 20 "(perceive-scene)")))
          long-res (codeact/eval-director-code long-code env (fn [_ _] {}))]
      (is (true? (:ok? ok-res)))
      (is (= {:seen 16} (:result ok-res)))
      (is (false? (:ok? err-res)))
      (is (= :sandbox-error (:error err-res)))
      (is (= "Sandbox fault" (:detail err-res)))
      (is (= :sandbox-error (:error blank-res)))
      (is (= :sandbox-error (:error long-res))))))

(deftest local-narrator-and-critic-validators-test
  (testing "local S1-compatible narrator and critic validators enforce structural and cross-field laws"
    (is (true? (codeact/valid-narrator-output?
                {:narrative "Lantern light ripples over dark harbor water."
                 :spoken-names ["Sera"]
                 :new-motifs ["lantern ripple"]})))
    (is (false? (codeact/valid-narrator-output? {:narrative "" :spoken-names [] :new-motifs []})))
    (is (true? (codeact/valid-critic-verdict? {:ok? true :verdict :approve :violations []})))
    (is (true? (codeact/valid-critic-verdict? {:ok? false :verdict :revise :violations ["flashback leak"]})))
    (is (false? (codeact/valid-critic-verdict? {:ok? true :verdict :revise :violations []})))
    (is (false? (codeact/valid-critic-verdict? {:ok? false :verdict :revise :violations []})))))

(deftest run-atomic-turn-happy-path-with-critic-test
  (testing "valid director code, sandbox evaluation, and semantic critic approval commit next-state cleanly"
    (let [client (llm/make-mock-llm
                  ["{:code \"(perceive-scene)\" :dt-minutes 5 :intent :observe}"
                   "{:ok? true :verdict :approve :violations []}"])
          eval-fn (fn [_ ctx]
                    {:state (update (:state ctx) :clock-minutes + (:dt-minutes ctx))
                     :scene safe-scene
                     :narrator-output {:narrative "Wet cedar planks creak beneath your boots."
                                       :spoken-names []
                                       :new-motifs ["wet cedar"]}
                     :fired [:perceive-scene :assert-fact!]})
          res (codeact/run-atomic-turn base-state
                                       "I inspect the dock pilings."
                                       {:llm-client client
                                        :sandbox-fns (sample-bindings)
                                        :eval-fn eval-fn
                                        :max-retries 3
                                        :critic-enabled? true})]
      (is (true? (:ok? res)))
      (is (= 15 (:clock-minutes (:state res))))
      (is (= "Wet cedar planks creak beneath your boots." (:narrative res)))
      (is (= 1 (:attempts (:trace res))))
      (is (= :approve (:verdict (:critic (:trace res)))))
      (is (= [:perceive-scene :assert-fact!] (:fired (:trace res)))))))

(deftest run-atomic-turn-second-attempt-critic-pass-test
  (testing "semantic critic rejection rolls back attempt 1 and second-attempt approval commits cleanly"
    (let [client (llm/make-mock-llm
                  ["{:code \"(perceive-scene)\" :dt-minutes 5 :intent :talk}"
                   "{:ok? false :verdict :revise :violations [\"unintroduced name Kael\"]}"
                   "{:code \"(perceive-scene)\" :dt-minutes 5 :intent :talk}"
                   "{:ok? true :verdict :approve :violations []}"])
          eval-fn (fn [_ ctx]
                    (if (= 1 (:attempt ctx))
                      {:state (assoc (:state ctx) :corrupted? true)
                       :scene safe-scene
                       :narrator-output {:narrative "Kael steps out of the fog."
                                         :spoken-names ["Kael"]
                                         :new-motifs []}}
                      {:state (assoc (:state ctx) :turn 2)
                       :scene safe-scene
                       :narrator-output {:narrative "A hooded lantern-bearer steps out of the fog."
                                         :spoken-names []
                                         :new-motifs ["hooded lantern-bearer"]}
                       :fired [:perceive-scene]}))
          res (codeact/run-atomic-turn base-state
                                       "I hail the figure on the quay."
                                       {:llm-client client
                                        :sandbox-fns (sample-bindings)
                                        :eval-fn eval-fn
                                        :max-retries 3
                                        :critic-enabled? true})]
      (is (true? (:ok? res)))
      (is (= 2 (:attempts (:trace res))))
      (is (nil? (:corrupted? (:state res))))
      (is (= 2 (:turn (:state res))))
      (is (= "A hooded lantern-bearer steps out of the fog." (:narrative res))))))

(deftest run-atomic-turn-rollback-on-exhausted-failures-test
  (testing "exhausted sandbox errors, invalid EDN, and critic rejections preserve exact initial-state equality"
    (let [sandbox-fail
          (codeact/run-atomic-turn base-state
                                   "Push the iron gate."
                                   {:llm-client (llm/make-mock-llm
                                                 ["{:code \"(x)\" :dt-minutes 2}"
                                                  "{:code \"(x)\" :dt-minutes 2}"
                                                  "{:code \"(x)\" :dt-minutes 2}"])
                                    :sandbox-fns (sample-bindings)
                                    :eval-fn (fn [_ _] (throw (ex-info "Eval crash" {})))
                                    :max-retries 3
                                    :critic-enabled? true})
          edn-fail
          (codeact/run-atomic-turn base-state
                                   "Push the iron gate."
                                   {:llm-client (llm/make-mock-llm ["{:broken" "{:broken"])
                                    :sandbox-fns (sample-bindings)
                                    :eval-fn (fn [_ _] {})
                                    :max-retries 2
                                    :critic-enabled? true})
          critic-fail
          (codeact/run-atomic-turn base-state
                                   "Push the iron gate."
                                   {:llm-client (llm/make-mock-llm
                                                 ["{:code \"(x)\" :dt-minutes 2}"
                                                  "{:ok? false :verdict :revise :violations [\"amnesia flashback\"]}"
                                                  "{:code \"(x)\" :dt-minutes 2}"
                                                  "{:ok? false :verdict :revise :violations [\"third-wall leak\"]}"])
                                    :sandbox-fns (sample-bindings)
                                    :eval-fn (fn [_ ctx]
                                               {:state (assoc (:state ctx) :mutated? true)
                                                :scene safe-scene
                                                :narrator-output {:narrative "Draft text"
                                                                  :spoken-names []
                                                                  :new-motifs []}})
                                    :max-retries 2
                                    :critic-enabled? true})]
      (is (false? (:ok? sandbox-fail)))
      (is (= base-state (:state sandbox-fail)))
      (is (= :sandbox-error (:error sandbox-fail)))
      (is (false? (:ok? edn-fail)))
      (is (= base-state (:state edn-fail)))
      (is (= :edn-parse-error (:error edn-fail)))
      (is (false? (:ok? critic-fail)))
      (is (= base-state (:state critic-fail)))
      (is (= :critic-rejected (:error critic-fail)))
      (is (= ["amnesia flashback" "third-wall leak"] (:violations critic-fail))))))

(deftest run-atomic-turn-blocks-unsafe-projection-and-invariant-violation-test
  (testing "unsafe scene projections and invariant violations roll back cleanly"
    (let [client (llm/make-mock-llm ["{:code \"(x)\" :dt-minutes 1}" "{:code \"(x)\" :dt-minutes 1}"])
          unsafe-res (codeact/run-atomic-turn
                      base-state
                      "Look around."
                      {:llm-client client
                       :sandbox-fns (sample-bindings)
                       :eval-fn (fn [_ ctx]
                                  {:state (assoc (:state ctx) :turn 99)
                                   :scene {:display "Quay" :narrative-cues ["fog"] :arcs [{:status :dormant}]}
                                   :narrator-output {:narrative "Fog rolls in." :spoken-names [] :new-motifs []}})
                       :max-retries 2
                       :critic-enabled? false})
          inv-res (codeact/run-atomic-turn
                   base-state
                   "Look around."
                   {:llm-client client
                    :sandbox-fns (sample-bindings)
                    :eval-fn (fn [_ ctx]
                               {:state (assoc (:state ctx) :turn 99)
                                :invariant-ok? false
                                :violations ["negative stamina"]
                                :narrator-output {:narrative "Fog rolls in." :spoken-names [] :new-motifs []}})
                    :max-retries 2
                    :critic-enabled? false})]
      (is (false? (:ok? unsafe-res)))
      (is (= base-state (:state unsafe-res)))
      (is (= :unsafe-projection (:error unsafe-res)))
      (is (false? (:ok? inv-res)))
      (is (= base-state (:state inv-res)))
      (is (= :invariant-violation (:error inv-res))))))

(deftest run-atomic-turn-critic-disabled-and-builder-sandbox-test
  (testing "supports pure snapshot-based sandbox builder functions and critic-disabled mode"
    (let [client (llm/make-mock-llm ["{:code \"(wake-up!)\" :dt-minutes 1}"])
          builder (fn [snapshot]
                    {:wake-up! (fn [] (assoc snapshot :awake? true))})
          eval-fn (fn [_ ctx]
                    (let [wake-fn (get-in ctx [:bindings 'wake-up!])]
                      {:state (wake-fn)
                       :scene safe-scene
                       :narrator-output {:narrative "Cold sea air fills your lungs."
                                         :spoken-names []
                                         :new-motifs ["sea air"]}
                       :fired [:wake-up!]}))
          res (codeact/run-atomic-turn base-state
                                       "Open my eyes."
                                       {:llm-client client
                                        :sandbox-fns builder
                                        :eval-fn eval-fn
                                        :max-retries 2
                                        :critic-enabled? false})]
      (is (true? (:ok? res)))
      (is (true? (:awake? (:state res))))
      (is (nil? (:critic (:trace res)))))))

(deftest generative-atomic-rollback-conservation-property-test
  (testing "exhausted turn failures always preserve exact initial-state equality across arbitrary states and failure modes"
    (let [mode-gen (gen/elements [:sandbox-crash :invalid-edn :critic-reject])]
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [turn-num gen/s-pos-int
                           clock-min gen/nat
                           retries (gen/choose 1 3)
                           fail-mode mode-gen]
              (let [init-state {:turn turn-num
                                :clock-minutes clock-min
                                :scene safe-scene}
                    client (case fail-mode
                             :invalid-edn (llm/make-mock-llm (vec (repeat retries "{:broken")))
                             :sandbox-crash (llm/make-mock-llm (vec (repeat retries "{:code \"(x)\" :dt-minutes 1}")))
                             :critic-reject (llm/make-mock-llm
                                             (vec (mapcat (fn [_]
                                                            ["{:code \"(x)\" :dt-minutes 1}"
                                                             "{:ok? false :verdict :revise :violations [\"policy violation\"]}"])
                                                          (range retries)))))
                    eval-fn (if (= fail-mode :sandbox-crash)
                              (fn [_ _] (throw (ex-info "Simulated sandbox exception" {})))
                              (fn [_ ctx]
                                {:state (assoc (:state ctx) :turn (inc turn-num) :tainted? true)
                                 :scene safe-scene
                                 :narrator-output {:narrative "Draft narrative."
                                                   :spoken-names []
                                                   :new-motifs []}}))
                    res (codeact/run-atomic-turn init-state
                                                 "Inspect the harbor."
                                                 {:llm-client client
                                                  :sandbox-fns (sample-bindings)
                                                  :eval-fn eval-fn
                                                  :max-retries retries
                                                  :critic-enabled? true})]
                (and (false? (:ok? res))
                     (= init-state (:state res))
                     (seq (:violations res)))))))))))
