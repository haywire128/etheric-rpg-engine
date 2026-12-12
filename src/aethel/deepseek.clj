(ns aethel.deepseek
  "Zero-regex DeepSeek OpenAI-compatible HTTP transport shell built on JDK
  java.net.http.HttpClient and clojure.data.json. Targets DeepSeek-V4.1-Flash-1017
  via live API model ID \"deepseek-flash\" with generous max_tokens headroom so
  reasoning_content never truncates structured EDN message content."
  (:require [clojure.data.json :as json]
            [clojure.spec.alpha :as s]
            [clojure.string :as string])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(def default-endpoint
  "Default DeepSeek OpenAI-compatible chat completions endpoint."
  "https://api.deepseek.com/chat/completions")

(def default-model
  "Live DeepSeek API model ID serving DeepSeek-V4.1-Flash-1017."
  "deepseek-flash")

(def min-reasoning-max-tokens
  "Minimum completion token budget ensuring reasoning_content never starves content."
  8192)

(def default-timeout-ms
  "Default per-request HTTP timeout in milliseconds."
  90000)

(def default-max-http-retries
  "Default bounded retry count for transient HTTP 408/429/5xx/network failures."
  4)

(s/def ::non-blank-string (s/and string? #(not (string/blank? %))))
(s/def ::system-prompt string?)
(s/def ::user-payload string?)
(s/def ::temperature (s/and number? #(<= 0.0 (double %) 2.0)))
(s/def ::max-tokens pos-int?)
(s/def ::request-map
  (s/keys :req-un [::system-prompt ::user-payload]
          :opt-un [::temperature ::max-tokens]))
(s/def ::client-opts
  (s/nilable (s/keys :opt-un [::endpoint ::model ::api-key ::timeout-ms ::max-retries])))
(s/def ::endpoint ::non-blank-string)
(s/def ::model ::non-blank-string)
(s/def ::api-key (s/nilable string?))
(s/def ::timeout-ms pos-int?)
(s/def ::max-retries nat-int?)
(s/def ::completion-result
  (s/keys :req-un [::ok? ::cost]
          :opt-un [::content ::error ::status ::model ::reasoning-present? ::usage ::detail]))
(s/def ::ok? boolean?)
(s/def ::cost (s/and number? #(>= (double %) 0.0)))
(s/def ::content (s/nilable string?))
(s/def ::error (s/nilable keyword?))
(s/def ::status integer?)
(s/def ::reasoning-present? boolean?)
(s/def ::usage (s/nilable map?))
(s/def ::detail any?)

(s/fdef build-http-body
  :args (s/cat :req-map ::request-map :opts ::client-opts)
  :ret map?)
(defn ^:pure build-http-body
  "Constructs the OpenAI-compatible JSON body map for DeepSeek chat completions.
  Enforces generous max_tokens headroom so reasoning_content never truncates EDN."
  [req-map opts]
  (let [model (or (:model opts) default-model)
        requested-max (or (:max-tokens req-map) min-reasoning-max-tokens)
        effective-max (max min-reasoning-max-tokens (long requested-max))
        temp (double (or (:temperature req-map) 0.4))]
    {"model" model
     "messages" [{"role" "system" "content" (:system-prompt req-map)}
                 {"role" "user" "content" (:user-payload req-map)}]
     "temperature" temp
     "max_tokens" effective-max}))

(s/fdef estimate-usage-cost
  :args (s/cat :usage (s/nilable map?))
  :ret double?)
(defn- ^:pure estimate-usage-cost
  "Computes an approximate USD cost estimate from prompt and completion token counts."
  [usage]
  (let [pt (long (or (get usage "prompt_tokens") 0))
        ct (long (or (get usage "completion_tokens") 0))]
    (+ (* pt 0.00000028) (* ct 0.00000042))))

(s/fdef parse-http-response
  :args (s/cat :status integer? :body-str (s/nilable string?))
  :ret ::completion-result)
(defn ^:pure parse-http-response
  "Parses a DeepSeek HTTP status and JSON body string with zero regexes,
  returning a structured {:ok? :content :cost :error ...} map."
  [status body-str]
  (let [parsed (try
                 (when (and (string? body-str) (not (string/blank? body-str)))
                   (json/read-str body-str))
                 (catch Exception _ nil))]
    (cond
      (not= 200 status)
      {:ok? false
       :content nil
       :cost 0.0
       :status status
       :error (cond
                (= 400 status) :bad-request
                (= 401 status) :unauthorized
                (= 402 status) :insufficient-balance
                (= 408 status) :request-timeout
                (= 422 status) :unprocessable-entity
                (= 429 status) :rate-limited
                (<= 500 status 599) :server-error
                :else :http-error)
       :detail (let [api-msg (get-in parsed ["error" "message"])]
                 (if (and (string? api-msg) (not (string/blank? api-msg)))
                   (str "HTTP " status ": " api-msg)
                   (str "HTTP status " status)))}

      (not (map? parsed))
      {:ok? false
       :content nil
       :cost 0.0
       :status status
       :error :invalid-json-response
       :detail "Response body was not a valid JSON object"}

      :else
      (let [msg (get-in parsed ["choices" 0 "message"])
            content (get msg "content")
            reasoning (get msg "reasoning_content")
            usage (get parsed "usage")
            model (get parsed "model")]
        (if (and (string? content) (not (string/blank? content)))
          {:ok? true
           :content content
           :cost (estimate-usage-cost usage)
           :status status
           :model (or model default-model)
           :reasoning-present? (boolean (and (string? reasoning)
                                             (not (string/blank? reasoning))))
           :usage usage
           :error nil}
          {:ok? false
           :content nil
           :cost (estimate-usage-cost usage)
           :status status
           :model (or model default-model)
           :reasoning-present? (boolean (and (string? reasoning)
                                             (not (string/blank? reasoning))))
           :usage usage
           :error :empty-content
           :detail "Choice message content was blank or missing"})))))

(s/fdef retryable-result?
  :args (s/cat :res ::completion-result)
  :ret boolean?)
(defn- ^:pure retryable-result?
  "Returns true when a failed completion result warrants bounded retry."
  [res]
  (and (not (:ok? res))
       (contains? #{:rate-limited :server-error :request-timeout :network-error :empty-content}
                  (:error res))))

(s/fdef resolve-api-key
  :args (s/cat :opts ::client-opts)
  :ret (s/nilable string?))
(defn- resolve-api-key
  "Resolves the DeepSeek Bearer key from explicit opts or DEEPSEEK_API_KEY env var."
  [opts]
  (let [k (or (:api-key opts) (System/getenv "DEEPSEEK_API_KEY"))]
    (when (and (string? k) (not (string/blank? k)))
      (string/trim k))))

(s/fdef request-completion
  :args (s/cat :req-map ::request-map :opts (s/? ::client-opts))
  :ret ::completion-result)
(defn request-completion
  "Executes a DeepSeek chat completions HTTP POST request with bounded retry on
  transient 429/5xx/network errors. Never includes API credentials in results."
  ([req-map] (request-completion req-map nil))
  ([req-map opts]
   (let [api-key (resolve-api-key opts)]
     (if-not api-key
       {:ok? false
        :content nil
        :cost 0.0
        :error :missing-api-key
        :detail "DEEPSEEK_API_KEY not provided in opts or environment"}
       (let [endpoint (or (:endpoint opts) default-endpoint)
             timeout-ms (long (or (:timeout-ms opts) default-timeout-ms))
             max-retries (long (or (:max-retries opts) default-max-http-retries))
             payload-json (json/write-str (build-http-body req-map opts))
             client (-> (HttpClient/newBuilder)
                        (.connectTimeout (Duration/ofMillis (min timeout-ms 15000)))
                        (.build))
             http-req (-> (HttpRequest/newBuilder)
                          (.uri (URI/create endpoint))
                          (.timeout (Duration/ofMillis timeout-ms))
                          (.header "Content-Type" "application/json")
                          (.header "Authorization" (str "Bearer " api-key))
                          (.POST (HttpRequest$BodyPublishers/ofString payload-json))
                          (.build))]
         (loop [attempt 1]
           (let [res (try
                       (let [resp (.send client http-req (HttpResponse$BodyHandlers/ofString))]
                         (parse-http-response (.statusCode resp) (.body resp)))
                       (catch Exception e
                         {:ok? false
                          :content nil
                          :cost 0.0
                          :error :network-error
                          :detail (.getMessage e)}))]
             (if (and (retryable-result? res) (< attempt max-retries))
               (do
                 (Thread/sleep (* 1500 (long (bit-shift-left 1 (dec attempt)))))
                 (recur (inc attempt)))
               res))))))))
