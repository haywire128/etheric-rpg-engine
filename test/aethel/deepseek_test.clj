(ns aethel.deepseek-test
  "Pure unit tests for DeepSeek HTTP payload building, zero-regex JSON response
  parsing, reasoning_content headroom enforcement, and error classification."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [aethel.deepseek :as deepseek]))

(deftest build-http-body-enforces-headroom-and-model-test
  (testing "Defaults to deepseek-flash and enforces >= 8192 max_tokens for reasoning headroom"
    (let [body (deepseek/build-http-body
                 {:system-prompt "Emit strict EDN."
                  :user-payload "{:turn 1}"
                  :max-tokens 600
                  :temperature 0.3}
                 nil)]
      (is (= "deepseek-flash" (get body "model")))
      (is (= 8192 (get body "max_tokens")))
      (is (= 0.3 (get body "temperature")))
      (is (= 2 (count (get body "messages"))))
      (is (= "system" (get-in body ["messages" 0 "role"])))
      (is (= "user" (get-in body ["messages" 1 "role"]))))))

(deftest parse-http-response-success-and-errors-test
  (testing "Parses DeepSeek JSON with reasoning_content and classifies HTTP errors cleanly"
    (let [ok-json (json/write-str
                    {"model" "deepseek-flash"
                     "choices" [{"message" {"content" "{:narrative \"Cool cloth rests on your brow.\" :spoken-names [] :new-motifs []}"
                                            "reasoning_content" "Thinking about Beat 5..."}}]
                     "usage" {"prompt_tokens" 250 "completion_tokens" 120}})
          parsed (deepseek/parse-http-response 200 ok-json)
          empty-msg (deepseek/parse-http-response
                      200
                      (json/write-str {"choices" [{"message" {"content" "" "reasoning_content" "cut off"}}]}))
          rate-lim (deepseek/parse-http-response
                     429
                     (json/write-str {"error" {"message" "rate limit exceeded"}}))
          insuff (deepseek/parse-http-response
                   402
                   (json/write-str {"error" {"message" "Insufficient Balance"}}))
          timeout-err (deepseek/parse-http-response 408 "")
          bad-json (deepseek/parse-http-response 200 "not-json{")]
      (is (true? (:ok? parsed)))
      (is (true? (:reasoning-present? parsed)))
      (is (= "deepseek-flash" (:model parsed)))
      (is (pos? (:cost parsed)))
      (is (false? (:ok? empty-msg)))
      (is (= :empty-content (:error empty-msg)))
      (is (false? (:ok? rate-lim)))
      (is (= :rate-limited (:error rate-lim)))
      (is (= :insufficient-balance (:error insuff)))
      (is (= "HTTP 402: Insufficient Balance" (:detail insuff)))
      (is (= :request-timeout (:error timeout-err)))
      (is (false? (:ok? bad-json)))
      (is (= :invalid-json-response (:error bad-json))))))

(deftest missing-api-key-fails-closed-without-network-test
  (testing "Missing API key returns structured :missing-api-key error"
    (let [res (deepseek/request-completion
                {:system-prompt "test" :user-payload "test"}
                {:api-key ""})]
      (is (false? (:ok? res)))
      (is (= :missing-api-key (:error res)))))
  (testing "Provider resolution auto-detects OpenRouter free router and parses OpenRouter reasoning/cost"
    (let [or-cfg (deepseek/resolve-provider-config {} {"OPENROUTER_API_KEY" "sk-or-test"})
          ds-cfg (deepseek/resolve-provider-config {} {"DEEPSEEK_API_KEY" "sk-ds-test"})
          exp-cfg (deepseek/resolve-provider-config {:model "openrouter/free"} {"OPENROUTER_API_KEY" "sk-or-test" "DEEPSEEK_API_KEY" "sk-ds-test"})
          or-json (json/write-str
                    {"model" "openrouter/free"
                     "choices" [{"message" {"content" "{:ok? true}"
                                            "reasoning" "OpenRouter chain of thought"}}]
                     "usage" {"prompt_tokens" 100 "completion_tokens" 50 "cost" 0.0}})
          parsed (deepseek/parse-http-response 200 or-json)]
      (is (= deepseek/openrouter-endpoint (:endpoint or-cfg)))
      (is (= deepseek/openrouter-free-model (:model or-cfg)))
      (is (true? (:openrouter? or-cfg)))
      (is (= "sk-or-test" (:api-key or-cfg)))
      (is (= deepseek/default-endpoint (:endpoint ds-cfg)))
      (is (= deepseek/default-model (:model ds-cfg)))
      (is (false? (:openrouter? ds-cfg)))
      (is (= deepseek/openrouter-endpoint (:endpoint exp-cfg)))
      (is (= "sk-or-test" (:api-key exp-cfg)))
      (is (= {"enabled" false} (get (deepseek/build-http-body
                                      {:role :narrator-oracle :system-prompt "EDN" :user-payload "{}"}
                                      {:endpoint deepseek/openrouter-endpoint :model "nvidia/nemotron-3-ultra-550b-a55b:free"})
                                    "reasoning")))
      (is (= {"enabled" false} (get (deepseek/build-http-body
                                      {:role :precommit-critic :system-prompt "EDN" :user-payload "{}"}
                                      {:endpoint deepseek/openrouter-endpoint :model "nvidia/nemotron-3-ultra-550b-a55b:free"})
                                    "reasoning")))
      (is (= {"effort" "low"} (get (deepseek/build-http-body
                                     {:system-prompt "EDN" :user-payload "{}"}
                                     {:endpoint deepseek/openrouter-endpoint :model "openrouter/free"})
                                   "reasoning")))
      (let [gem-cfg (deepseek/resolve-provider-config {} {"GEMINI_API_KEY" "sk-gem-test"})
            gem-exp (deepseek/resolve-provider-config {:model "gemini-4-hydrogen"} {"DEEPSEEK_API_KEY" "sk-ds" "GEMINI_API_KEY" "sk-gem-test"})
            gem-body (deepseek/build-http-body {:system-prompt "EDN" :user-payload "{}"}
                                               {:endpoint deepseek/gemini-endpoint :model "gemini-4-hydrogen"})
            gem-err (deepseek/parse-http-response 400 (json/write-str [{"error" {"message" "Invalid model"}}]))]
        (is (= deepseek/gemini-endpoint (:endpoint gem-cfg)))
        (is (= deepseek/gemini-default-model (:model gem-cfg)))
        (is (true? (:gemini? gem-cfg)))
        (is (= "sk-gem-test" (:api-key gem-cfg)))
        (is (= deepseek/gemini-endpoint (:endpoint gem-exp)))
        (is (= "sk-gem-test" (:api-key gem-exp)))
        (is (nil? (get gem-body "reasoning")))
        (is (= "low" (get gem-body "reasoning_effort")))
        (is (nil? (get gem-body "frequency_penalty")))
        (is (= "HTTP 400: Invalid model" (:detail gem-err))))
      (is (nil? (get (deepseek/build-http-body {:system-prompt "EDN" :user-payload "{}"} nil) "reasoning")))
      (is (true? (:ok? parsed)))
      (is (true? (:reasoning-present? parsed)))
      (is (= 0.0 (:cost parsed))))))
