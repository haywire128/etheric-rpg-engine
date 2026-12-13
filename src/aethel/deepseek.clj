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

(def openrouter-endpoint
  "OpenRouter OpenAI-compatible chat completions endpoint."
  "https://openrouter.ai/api/v1/chat/completions")

(def openrouter-free-model
  "OpenRouter free-tier auto-router model ID."
  "openrouter/free")

(def gemini-endpoint
  "Google Gemini OpenAI-compatible chat completions endpoint."
  "https://generativelanguage.googleapis.com/v1beta/openai/chat/completions")

(def gemini-default-model
  "Default Gemini model ID for live playtesting."
  "gemini-4-hydrogen")

(def min-reasoning-max-tokens
  "Minimum completion token budget ensuring reasoning_content never starves content."
  8192)

(def default-timeout-ms
  "Default per-request HTTP timeout in milliseconds."
  150000)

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
  "Constructs the OpenAI-compatible JSON body map for DeepSeek, OpenRouter, or
  Google Gemini chat completions. Enforces generous max_tokens headroom so
  reasoning never truncates EDN, sets compact reasoning on OpenRouter, and sets
  low reasoning_effort on Google Gemini for fast, consistent multi-role turns."
  [req-map opts]
  (let [model (or (:model opts) default-model)
        requested-max (or (:max-tokens req-map) min-reasoning-max-tokens)
        effective-max (max min-reasoning-max-tokens (long requested-max))
        temp (double (or (:temperature req-map) 0.4))
        ep (or (:endpoint opts) default-endpoint)
        low-ep (when (string? ep) (string/lower-case ep))
        openrouter? (boolean (or (:openrouter? opts)
                                 (and low-ep (string/includes? low-ep "openrouter.ai"))))
        gemini? (boolean (or (:gemini? opts)
                             (and low-ep (string/includes? low-ep "generativelanguage.googleapis.com"))))
        nemotron? (boolean (and (string? model)
                                (string/includes? (string/lower-case model) "nemotron")))
        or-reasoning (cond
                       (some? (:reasoning-effort opts)) {"effort" (:reasoning-effort opts)}
                       nemotron? {"enabled" false}
                       :else {"effort" "low"})
        reasoning-disabled? (= {"enabled" false} or-reasoning)
        final-max (if (and openrouter? reasoning-disabled?)
                    (min 2560 effective-max)
                    effective-max)]
    (cond-> {"model" model
             "messages" [{"role" "system" "content" (:system-prompt req-map)}
                         {"role" "user" "content" (:user-payload req-map)}]
             "temperature" temp
             "max_tokens" final-max}
      openrouter? (assoc "reasoning" or-reasoning)
      (and openrouter? nemotron?) (assoc "frequency_penalty" 0.25)
      gemini? (assoc "reasoning_effort" (or (:reasoning-effort opts) "low")))))

(s/fdef estimate-usage-cost
  :args (s/cat :usage (s/nilable map?))
  :ret double?)
(defn- ^:pure estimate-usage-cost
  "Computes an approximate USD cost estimate from prompt/completion tokens or
  provider-reported numeric cost (e.g. OpenRouter free router returning 0.0)."
  [usage]
  (let [reported (get usage "cost")]
    (if (and (number? reported) (Double/isFinite (double reported)) (>= (double reported) 0.0))
      (double reported)
      (let [pt (long (or (get usage "prompt_tokens") 0))
            ct (long (or (get usage "completion_tokens") 0))]
        (+ (* pt 0.00000028) (* ct 0.00000042))))))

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
       :detail (let [err-obj (if (vector? parsed) (first parsed) parsed)
                     api-msg (when (map? err-obj) (get-in err-obj ["error" "message"]))]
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
            reasoning (or (get msg "reasoning_content") (get msg "reasoning"))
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

(s/fdef non-blank-opt
  :args (s/cat :v any?)
  :ret (s/nilable string?))
(defn- ^:pure non-blank-opt
  "Returns trimmed string when v is a non-blank string, else nil."
  [v]
  (when (and (string? v) (not (string/blank? v)))
    (string/trim v)))

(s/fdef resolve-provider-config
  :args (s/cat :opts ::client-opts :env-map (s/nilable map?))
  :ret map?)
(defn ^:pure resolve-provider-config
  "Purely resolves {:endpoint :model :api-key :openrouter? :gemini?} from explicit
  opts and environment variables, supporting DeepSeek, OpenRouter, and Google
  Gemini OpenAI-compatible endpoints cleanly."
  [opts env-map]
  (let [env (or env-map {})
        opt-ep (non-blank-opt (:endpoint opts))
        env-ep (non-blank-opt (get env "AETHEL_LLM_ENDPOINT"))
        opt-model (non-blank-opt (:model opts))
        env-model (non-blank-opt (get env "AETHEL_LLM_MODEL"))
        ds-key (non-blank-opt (get env "DEEPSEEK_API_KEY"))
        or-key (non-blank-opt (get env "OPENROUTER_API_KEY"))
        gem-key (or (non-blank-opt (get env "GEMINI_API_KEY"))
                    (non-blank-opt (get env "GOOGLE_API_KEY")))
        llm-key (non-blank-opt (get env "AETHEL_LLM_API_KEY"))
        opt-key (non-blank-opt (:api-key opts))
        explicit-or-model? (and opt-model (string/starts-with? opt-model "openrouter/"))
        explicit-gem-model? (and opt-model (string/starts-with? (string/lower-case opt-model) "gemini-"))
        auto-gemini? (boolean (or explicit-gem-model?
                                  (and (nil? opt-ep) (nil? env-ep)
                                       (nil? ds-key) (nil? or-key) (some? gem-key))))
        auto-openrouter? (boolean (or explicit-or-model?
                                      (and (not auto-gemini?)
                                           (nil? opt-ep) (nil? env-ep)
                                           (nil? ds-key) (some? or-key))))
        endpoint (or opt-ep
                     env-ep
                     (cond
                       auto-gemini? gemini-endpoint
                       auto-openrouter? openrouter-endpoint
                       :else default-endpoint))
        low-ep (string/lower-case endpoint)
        openrouter? (boolean (string/includes? low-ep "openrouter.ai"))
        gemini? (boolean (string/includes? low-ep "generativelanguage.googleapis.com"))
        model (or opt-model
                  env-model
                  (cond
                    gemini? gemini-default-model
                    openrouter? openrouter-free-model
                    :else default-model))
        api-key (or opt-key
                    llm-key
                    (cond
                      gemini? (or gem-key ds-key or-key)
                      openrouter? (or or-key ds-key gem-key)
                      :else (or ds-key or-key gem-key)))]
    {:endpoint endpoint
     :model model
     :api-key api-key
     :openrouter? openrouter?
     :gemini? gemini?}))

(s/fdef system-env-map
  :args (s/cat)
  :ret map?)
(defn- system-env-map
  "Reads relevant LLM provider env vars into a plain map."
  []
  {"AETHEL_LLM_ENDPOINT" (System/getenv "AETHEL_LLM_ENDPOINT")
   "AETHEL_LLM_MODEL" (System/getenv "AETHEL_LLM_MODEL")
   "AETHEL_LLM_API_KEY" (System/getenv "AETHEL_LLM_API_KEY")
   "DEEPSEEK_API_KEY" (System/getenv "DEEPSEEK_API_KEY")
   "OPENROUTER_API_KEY" (System/getenv "OPENROUTER_API_KEY")
   "GEMINI_API_KEY" (System/getenv "GEMINI_API_KEY")
   "GOOGLE_API_KEY" (System/getenv "GOOGLE_API_KEY")})

(s/fdef request-completion
  :args (s/cat :req-map ::request-map :opts (s/? ::client-opts))
  :ret ::completion-result)
(defn request-completion
  "Executes an OpenAI-compatible chat completions HTTP POST request (DeepSeek or
  OpenRouter) with bounded exponential-backoff retry on transient 408/429/5xx/network
  errors. Never includes API credentials in results."
  ([req-map] (request-completion req-map nil))
  ([req-map opts]
   (let [cfg (resolve-provider-config opts (if (contains? opts :api-key) {} (system-env-map)))
         api-key (:api-key cfg)]
     (if-not api-key
       {:ok? false
        :content nil
        :cost 0.0
        :error :missing-api-key
        :detail "API key not provided in opts or environment (DEEPSEEK_API_KEY / OPENROUTER_API_KEY / AETHEL_LLM_API_KEY)"}
       (let [endpoint (:endpoint cfg)
             eff-opts (assoc (or opts {}) :endpoint endpoint :model (:model cfg))
             timeout-ms (long (or (:timeout-ms opts) default-timeout-ms))
             max-retries (long (or (:max-retries opts) default-max-http-retries))
             payload-json (json/write-str (build-http-body req-map eff-opts))
             client (-> (HttpClient/newBuilder)
                        (.connectTimeout (Duration/ofMillis (min timeout-ms 15000)))
                        (.build))
             req-b (-> (HttpRequest/newBuilder)
                       (.uri (URI/create endpoint))
                       (.timeout (Duration/ofMillis timeout-ms))
                       (.header "Content-Type" "application/json")
                       (.header "Authorization" (str "Bearer " api-key)))
             req-b (if (:openrouter? cfg)
                     (-> req-b
                         (.header "HTTP-Referer" "https://github.com/haywire128/etheric-rpg-engine")
                         (.header "X-Title" "Aethel RPG Engine"))
                     req-b)
             http-req (-> req-b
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
