(ns aethel.llm-test
  "Unit, zero-regular-expression parser, mock transport, DeepSeek config, and generative property tests for aethel.llm."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as string]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.llm :as llm]
            [aethel.prompts :as prompts]))

(def ^:private fence
  "Triple-backtick delimiter constructed programmatically for test inputs."
  (apply str (repeat 3 \`)))

(def ^:private comment-char
  "Single semicolon character constructed by code point for comment-only EDN test cases."
  (str (char 59)))

(deftest strip-code-fences-variants-test
  (testing "strips outer fence lines without regular expressions and leaves plain text intact"
    (is (= "{:a 1}" (llm/strip-code-fences "  {:a 1}  ")))
    (is (= "{:a 1}" (llm/strip-code-fences (str fence "\n{:a 1}\n" fence))))
    (is (= "{:a 1}\n{:b 2}"
           (llm/strip-code-fences (str "  " fence "edn\n{:a 1}\n{:b 2}\n  " fence "  "))))
    (is (= fence (llm/strip-code-fences fence)))
    (is (= "" (llm/strip-code-fences (str fence "\n" fence))))
    (is (thrown? clojure.lang.ExceptionInfo (llm/strip-code-fences nil)))))

(deftest parse-edn-response-happy-and-fenced-test
  (testing "parses valid raw and fenced EDN responses against role output specs"
    (let [narr-edn "{:narrative \"Salt mist clings to the iron bollard.\" :spoken-names [\"Sera\"] :new-motifs [\"salt mist\"]}"
          fenced (str fence "edn\n" narr-edn "\n" fence)
          res-raw (llm/parse-edn-response narr-edn ::prompts/narrator-oracle-output)
          res-fenced (llm/parse-edn-response fenced ::prompts/narrator-oracle-output)]
      (is (true? (:ok? res-raw)))
      (is (= "Salt mist clings to the iron bollard." (:narrative (:data res-raw))))
      (is (= res-raw res-fenced)))))

(deftest parse-edn-response-rejects-malformed-and-trailing-test
  (testing "rejects blank, non-string, comment-only, syntax-broken, multi-form, and spec-mismatch payloads"
    (is (= :edn-parse-error (:error (llm/parse-edn-response "" ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response "   " ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response nil ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response (str comment-char " comment only")
                                                            ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response "{:ok? true :verdict :approve"
                                                            ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response "{:ok? true :verdict :approve :violations []} extra-token"
                                                            ::prompts/precommit-critic-output))))
    (is (= :edn-parse-error (:error (llm/parse-edn-response "{:ok? true :verdict :approve :violations []} {:extra 1}"
                                                            ::prompts/precommit-critic-output))))
    (is (= :spec-mismatch (:error (llm/parse-edn-response "{:ok? true :verdict :revise :violations []}"
                                                          ::prompts/precommit-critic-output))))
    (is (= :spec-mismatch (:error (llm/parse-edn-response "{:ok? true}" :aethel.llm/unregistered-spec))))))

(deftest parse-edn-response-preserves-natural-prose-test
  (testing "complex natural language prose with punctuation, quotes, brackets, and newlines round-trips untouched"
    (let [prose "You hear Sera whisper, \"Watch the pier: [low tide] bites hard!\"\nCold rain beads on copper."
          payload (pr-str {:narrative prose :spoken-names ["Sera"] :new-motifs ["low tide"]})
          res (llm/parse-edn-response (str fence "edn\n" payload "\n" fence)
                                      ::prompts/narrator-oracle-output)]
      (is (true? (:ok? res)))
      (is (= prose (:narrative (:data res)))))))

(deftest mock-llm-fn-and-queue-modes-test
  (testing "deterministic mock client supports pure handlers and indexed queues without atoms"
    (let [fn-client (llm/make-mock-llm (fn [req] (str "{:role-echo " (pr-str (:role req)) "}")))
          q-client (llm/make-mock-llm ["first" {:ok? true :content "second" :cost 0.02 :error nil}])]
      (is (= "{:role-echo :dream-weaver}" (:content (llm/complete fn-client {:role :dream-weaver}))))
      (is (= "first" (:content (llm/complete q-client {:call-index 0}))))
      (is (= "second" (:content (llm/complete q-client {:attempt 2}))))
      (is (= 0.02 (:cost (llm/complete q-client {:call-index 1}))))
      (is (= :queue-exhausted (:error (llm/complete q-client {:call-index 2}))))
      (is (thrown? clojure.lang.ExceptionInfo (llm/make-mock-llm 42))))))

(deftest build-deepseek-request-test
  (testing "builds DeepSeek transport payload with thinking token headroom and rejects blank API keys"
    (let [role-req (prompts/build-role-request :codeact-director {:turn 1})
          std-req (llm/build-deepseek-request role-req {:api-key "sk-test-token"})
          think-req (llm/build-deepseek-request role-req {:api-key "sk-test-token" :thinking true})]
      (is (= "https://api.deepseek.com/chat/completions" (:endpoint std-req)))
      (is (= "deepseek-flash" (get-in std-req [:body :model])))
      (is (= "Bearer sk-test-token" (get-in std-req [:headers "Authorization"])))
      (is (= 1024 (get-in std-req [:body :max-tokens])))
      (is (false? (get-in std-req [:body :thinking])))
      (is (true? (get-in think-req [:body :thinking])))
      (is (>= (get-in think-req [:body :max-tokens]) 8192)))
    (let [err (try
                (llm/build-deepseek-request (prompts/build-role-request :codeact-director {:turn 1})
                                            {:api-key "   "})
                nil
                (catch clojure.lang.ExceptionInfo ex
                  (ex-data ex)))]
      (is (= :missing-api-key (:kind err)))
      (is (not (contains? err :api-key))))))

(deftest invoke-validated-role-happy-path-test
  (testing "valid first attempt returns parsed EDN data and attempt count 1"
    (let [client (llm/make-mock-llm
                  ["{:extractions [{:axis :identity :value \"tide-watcher\"}] :wake-now false :prose \"Warm kelp smoke drifts through the dark.\"}"])
          res (llm/invoke-validated-role client :dream-weaver {:beat 1} {:max-retries 3})]
      (is (true? (:ok? res)))
      (is (= 1 (:attempts res)))
      (is (false? (:wake-now (:data res)))))))

(deftest invoke-validated-role-retries-and-recovers-test
  (testing "retries silently on malformed EDN and spec mismatch while passing structured retry hints"
    (let [client (llm/make-mock-llm
                  (fn [req]
                    (case (:attempt req)
                      1 "{:broken"
                      2 "{:ok? true :verdict :revise :violations []}"
                      3 (if (= 2 (count (:retry-hints req)))
                          "{:ok? true :verdict :approve :violations []}"
                          "{:ok? false :verdict :revise :violations [\"missing hints\"]}"))))
          res (llm/invoke-validated-role client :precommit-critic {:mode :semantic-prose-judge} {:max-retries 3})]
      (is (true? (:ok? res)))
      (is (= 3 (:attempts res)))
      (is (= :approve (:verdict (:data res)))))))

(deftest invoke-validated-role-exhaustion-and-unsafe-projection-test
  (testing "returns bounded error map on exhaustion and blocks unsafe narrator scenes before calling client"
    (let [bad-client (llm/make-mock-llm ["not-edn" "{:wrong 1}" "{:still-wrong 2}"])
          fail-res (llm/invoke-validated-role bad-client :codeact-director {:turn 1} {:max-retries 3})]
      (is (false? (:ok? fail-res)))
      (is (= 3 (:attempts fail-res)))
      (is (= 3 (count (:errors fail-res))))
      (is (= :spec-mismatch (:error fail-res))))
    (let [guard-client (llm/make-mock-llm (fn [_] (throw (ex-info "Should not be invoked" {}))))
          err (try
                (llm/invoke-validated-role guard-client
                                           :narrator-oracle
                                           {:scene {:display "Quay" :narrative-cues ["fog"] :dice [5 6]}}
                                           {:max-retries 2})
                nil
                (catch clojure.lang.ExceptionInfo ex
                  (ex-data ex)))]
      (is (= :unsafe-projection (:kind err))))))

(deftest generative-edn-round-trip-law-test
  (testing "arbitrary natural-language narrator prose round-trips identically both raw and code-fenced"
    (let [word-gen (gen/elements ["rain" "stone" "lantern" "harbor" "Sera" "salt" "bell" "tide" "iron"])
          punct-gen (gen/elements [", " ". " ": " " — " "! " "? " "\n"])
          prose-gen (gen/fmap
                     (fn [[words seps]]
                       (string/trim (apply str (interleave words seps))))
                     (gen/tuple (gen/vector word-gen 2 6)
                                (gen/vector punct-gen 2 6)))
          name-gen (gen/fmap #(str "Speaker-" %) gen/s-pos-int)]
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [prose prose-gen
                           spoken (gen/vector name-gen 0 3)
                           motifs (gen/vector word-gen 0 3)
                           fenced? gen/boolean]
              (let [expected {:narrative prose :spoken-names spoken :new-motifs motifs}
                    encoded (pr-str expected)
                    wire (if fenced? (str fence "edn\n" encoded "\n" fence) encoded)
                    parsed (llm/parse-edn-response wire ::prompts/narrator-oracle-output)]
                (and (true? (:ok? parsed))
                     (= expected (:data parsed)))))))))))
