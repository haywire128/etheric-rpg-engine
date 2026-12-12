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
      (is (= :missing-api-key (:error res))))))
