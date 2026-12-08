(ns aethel.llm
  "Zero-regular-expression EDN response parser, LLMClient transport protocol, deterministic mock client, DeepSeek request builder, and bounded retry invoker."
  (:require [clojure.edn :as edn]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [aethel.prompts :as prompts]))

(defprotocol LLMClient
  "Transport protocol for executing structured role prompt requests."
  (complete [this req-map]
    "Executes req-map and returns {:ok? bool :content str :cost double :error kw-or-nil}."))

(defrecord MockLLMClient [dispatch-fn]
  LLMClient
  (complete [_ req-map]
    (dispatch-fn req-map)))

(def deepseek-default-config
  "Default configuration for the OpenAI-compatible DeepSeek completion transport."
  {:endpoint "https://api.deepseek.com/chat/completions"
   :model "deepseek-flash"
   :thinking false
   :max-tokens 2048
   :thinking-max-tokens 8192
   :temperature 0.3})

(def ^:private code-fence
  "Triple-backtick delimiter constructed programmatically."
  (apply str (repeat 3 \`)))

(def ^:private max-edn-chars
  "Maximum raw response length accepted by parse-edn-response."
  65536)

(def ^:private max-allowed-retries
  "Upper bound on silent retry attempts per role invocation."
  10)

(s/def ::non-blank-str
  (s/and string? #(not (string/blank? %))))

(s/def ::finite-non-neg-double
  (s/and double? #(Double/isFinite %) #(>= % 0.0)))

(s/def ::llm-client
  #(satisfies? LLMClient %))

(s/def ::ok? boolean?)
(s/def ::content string?)
(s/def ::cost ::finite-non-neg-double)
(s/def ::error (s/nilable keyword?))

(s/def ::completion-response
  (s/keys :req-un [::ok? ::content ::cost ::error]))

(s/def ::edn-value
  (s/or :map map?
        :vec vector?
        :set set?
        :seq seq?
        :str string?
        :kw keyword?
        :sym symbol?
        :char char?
        :num number?
        :bool boolean?
        :nil nil?))

(s/def ::data ::edn-value)
(s/def ::detail ::non-blank-str)

(s/def ::parse-ok
  (s/and (s/keys :req-un [::ok? ::data])
         #(:ok? %)))

(s/def ::parse-err
  (s/and (s/keys :req-un [::ok? ::error ::detail])
         #(not (:ok? %))
         #(keyword? (:error %))))

(s/def ::parse-result
  (s/or :ok ::parse-ok
        :err ::parse-err))

(s/def ::attempts pos-int?)
(s/def ::attempt pos-int?)

(s/def ::error-record
  (s/and (s/keys :req-un [::attempt ::error ::detail])
         #(keyword? (:error %))))

(s/def ::errors
  (s/coll-of ::error-record :kind vector?))

(s/def ::invoke-ok
  (s/and (s/keys :req-un [::ok? ::data ::attempts])
         #(:ok? %)))

(s/def ::invoke-err
  (s/and (s/keys :req-un [::ok? ::error ::attempts ::errors])
         #(not (:ok? %))
         #(keyword? (:error %))))

(s/def ::invoke-result
  (s/or :ok ::invoke-ok
        :err ::invoke-err))

(s/def ::max-retries
  (s/and integer? #(>= % 1) #(<= % max-allowed-retries)))

(s/def ::base-call-index nat-int?)

(s/def ::invoke-opts
  (s/nilable (s/keys :opt-un [::max-retries ::base-call-index])))

(s/def ::normalized-invoke-opts
  (s/keys :req-un [::max-retries ::base-call-index]))

(s/def ::mock-source
  (s/or :fn fn?
        :queue sequential?))

(s/def ::mock-entry
  (s/or :text string?
        :resp ::completion-response))

(s/def ::endpoint ::non-blank-str)
(s/def ::method #{:post})
(s/def ::headers (s/map-of ::non-blank-str ::non-blank-str))
(s/def ::model ::non-blank-str)
(s/def ::thinking boolean?)
(s/def ::max-tokens pos-int?)
(s/def ::messages (s/coll-of (s/map-of keyword? ::non-blank-str) :kind vector?))

(s/def ::body
  (s/keys :req-un [::model ::messages ::max-tokens]
          :opt-un [::thinking]))

(s/def ::deepseek-http-request
  (s/keys :req-un [::endpoint ::method ::headers ::body]))

(s/def ::api-key string?)

(s/def ::deepseek-opts
  (s/keys :req-un [::api-key]
          :opt-un [::endpoint ::model ::thinking ::max-tokens]))

(s/fdef non-blank-str?
  :args (s/cat :x ::edn-value)
  :ret boolean?)
(defn- ^:pure non-blank-str?
  "Returns true when x is a non-blank string."
  [x]
  (boolean (and (string? x) (not (string/blank? x)))))

(s/fdef finite-non-neg-double?
  :args (s/cat :x ::edn-value)
  :ret boolean?)
(defn- ^:pure finite-non-neg-double?
  "Returns true when x is a finite non-negative real number."
  [x]
  (boolean (and (number? x) (Double/isFinite (double x)) (>= (double x) 0.0))))

(s/fdef fresh-eof-sentinel
  :args (s/cat :text string?)
  :ret qualified-keyword?)
(defn- ^:pure fresh-eof-sentinel
  "Generates a qualified keyword sentinel guaranteed absent from text."
  [text]
  (loop [suffix 0]
    (let [candidate (str "aethel-eof-" suffix)]
      (if (string/includes? text candidate)
        (recur (inc suffix))
        (keyword "aethel.llm" candidate)))))

(s/fdef read-single-edn-form
  :args (s/cat :stripped string?)
  :ret ::parse-result)
(defn- ^:pure read-single-edn-form
  "Safely reads exactly one EDN form from stripped text, rejecting empty, comment-only, and trailing-token payloads."
  [stripped]
  (let [sentinel (fresh-eof-sentinel stripped)
        wrapped (str "[\n" stripped "\n " (pr-str sentinel) "\n]")]
    (try
      (let [forms (edn/read-string wrapped)]
        (cond
          (not (vector? forms))
          {:ok? false :error :edn-parse-error :detail "Malformed EDN container"}
          (not= sentinel (last forms))
          {:ok? false :error :edn-parse-error :detail "Unbalanced delimiters in EDN response"}
          (= 1 (count forms))
          {:ok? false :error :edn-parse-error :detail "Empty or comment-only EDN response"}
          (> (count forms) 2)
          {:ok? false :error :edn-parse-error :detail "Unexpected trailing tokens in EDN response"}
          :else
          {:ok? true :data (first forms)}))
      (catch Exception ex
        {:ok? false
         :error :edn-parse-error
         :detail (or (when-let [msg (.getMessage ex)]
                       (when-not (string/blank? msg) msg))
                     "EDN syntax error")}))))

(s/fdef format-spec-failure
  :args (s/cat :spec-kw qualified-keyword? :value ::edn-value)
  :ret ::detail)
(defn- ^:pure format-spec-failure
  "Produces a non-blank diagnostic string describing why value failed spec-kw."
  [spec-kw value]
  (let [explained (string/trim (or (s/explain-str spec-kw value) ""))]
    (if (string/blank? explained)
      "Parsed EDN failed spec validation"
      explained)))

(s/fdef strip-code-fences
  :args (s/cat :s string?)
  :ret string?)
(defn ^:pure strip-code-fences
  "Trims outer whitespace and drops optional outer triple-backtick fence lines without regular expressions."
  [s]
  (when-not (string? s)
    (throw (ex-info "strip-code-fences requires a string"
                    {:kind :invalid-input})))
  (let [trimmed (string/trim s)
        lines (vec (string/split-lines trimmed))]
    (if (and (>= (count lines) 2)
             (string/starts-with? (first lines) code-fence)
             (= code-fence (string/trim (peek lines))))
      (string/join "\n" (subvec lines 1 (dec (count lines))))
      trimmed)))

(s/fdef parse-edn-response
  :args (s/cat :raw-str ::edn-value :spec-kw qualified-keyword?)
  :ret ::parse-result)
(defn ^:pure parse-edn-response
  "Parses raw-str as strict single-form EDN after stripping optional outer fences, then validates against spec-kw."
  [raw-str spec-kw]
  (cond
    (not (non-blank-str? raw-str))
    {:ok? false :error :edn-parse-error :detail "Response must be a non-blank string"}
    (> (count raw-str) max-edn-chars)
    {:ok? false :error :edn-parse-error :detail "Response exceeds maximum EDN size"}
    (not (and (qualified-keyword? spec-kw) (some? (s/get-spec spec-kw))))
    {:ok? false :error :spec-mismatch :detail "Unregistered output spec"}
    :else
    (let [stripped (strip-code-fences raw-str)]
      (if (string/blank? stripped)
        {:ok? false :error :edn-parse-error :detail "Empty EDN response after stripping fences"}
        (let [parsed (read-single-edn-form stripped)]
          (if (not (:ok? parsed))
            parsed
            (if (s/valid? spec-kw (:data parsed))
              parsed
              {:ok? false
               :error :spec-mismatch
               :detail (format-spec-failure spec-kw (:data parsed))})))))))

(s/fdef normalize-mock-response
  :args (s/cat :entry ::edn-value)
  :ret ::completion-response)
(defn- ^:pure normalize-mock-response
  "Normalizes a canned string or completion map into a valid completion response."
  [entry]
  (cond
    (string? entry)
    {:ok? true :content entry :cost 0.0 :error nil}
    (and (map? entry)
         (boolean? (:ok? entry))
         (string? (:content entry))
         (finite-non-neg-double? (or (:cost entry) 0.0))
         (or (nil? (:error entry)) (keyword? (:error entry))))
    {:ok? (:ok? entry)
     :content (:content entry)
     :cost (double (or (:cost entry) 0.0))
     :error (:error entry)}
    :else
    {:ok? false :content "" :cost 0.0 :error :invalid-mock-response}))

(s/fdef select-queue-entry
  :args (s/cat :entries (s/coll-of ::mock-entry :kind vector?) :req-map ::prompts/bounded-ctx)
  :ret ::completion-response)
(defn- ^:pure select-queue-entry
  "Selects a deterministic queue response using explicit :call-index or 1-based :attempt metadata."
  [entries req-map]
  (let [idx (cond
              (nat-int? (:call-index req-map)) (:call-index req-map)
              (pos-int? (:attempt req-map)) (dec (:attempt req-map))
              :else 0)]
    (if (< idx (count entries))
      (normalize-mock-response (nth entries idx))
      {:ok? false :content "" :cost 0.0 :error :queue-exhausted})))

(s/fdef resolve-deepseek-max-tokens
  :args (s/cat :req-max pos-int? :thinking? boolean? :override (s/nilable pos-int?))
  :ret pos-int?)
(defn- ^:pure resolve-deepseek-max-tokens
  "Computes max-tokens headroom so thinking mode never starves the structured EDN content field."
  [req-max thinking? override]
  (let [base (or override req-max)]
    (if thinking?
      (max base (:thinking-max-tokens deepseek-default-config))
      base)))

(s/fdef validate-invoke-opts
  :args (s/cat :opts ::invoke-opts)
  :ret ::normalized-invoke-opts)
(defn- ^:pure validate-invoke-opts
  "Validates and normalizes optional retry and call-index settings for invoke-validated-role."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (throw (ex-info "Invocation options must be a map or nil"
                    {:kind :invalid-opts})))
  (let [max-retries (if (contains? opts :max-retries) (:max-retries opts) 3)
        base-idx (if (contains? opts :base-call-index) (:base-call-index opts) 0)]
    (when-not (and (integer? max-retries) (>= max-retries 1) (<= max-retries max-allowed-retries))
      (throw (ex-info "max-retries must be an integer between 1 and 10"
                      {:kind :invalid-max-retries})))
    (when-not (nat-int? base-idx)
      (throw (ex-info "base-call-index must be a non-negative integer"
                      {:kind :invalid-call-index})))
    {:max-retries max-retries
     :base-call-index base-idx}))

(s/fdef run-validated-attempt
  :args (s/cat :llm-client ::llm-client
               :base-req ::prompts/role-request
               :attempt pos-int?
               :call-index nat-int?
               :prior-errors ::errors)
  :ret ::parse-result)
(defn- ^:pure run-validated-attempt
  "Executes a single LLM completion and zero-regular-expression EDN validation pass."
  [llm-client base-req attempt call-index prior-errors]
  (let [hints (mapv #(select-keys % [:attempt :error]) prior-errors)
        attempt-req (assoc base-req
                           :attempt attempt
                           :call-index call-index
                           :retry-hints hints)
        resp (complete llm-client attempt-req)]
    (if (not (and (map? resp) (true? (:ok? resp))))
      {:ok? false
       :error (or (when (and (map? resp) (keyword? (:error resp))) (:error resp))
                  :transport-error)
       :detail "LLM transport returned failure"}
      (parse-edn-response (:content resp) (:output-spec base-req)))))

(s/fdef make-mock-llm
  :args (s/cat :handler-or-queue ::mock-source)
  :ret ::llm-client)
(defn ^:pure make-mock-llm
  "Constructs a deterministic pure LLMClient from either a request handler function or an indexed response queue."
  [handler-or-queue]
  (cond
    (fn? handler-or-queue)
    (->MockLLMClient
     (fn [req-map]
       (normalize-mock-response (handler-or-queue req-map))))
    (sequential? handler-or-queue)
    (let [entries (vec handler-or-queue)]
      (->MockLLMClient
       (fn [req-map]
         (select-queue-entry entries req-map))))
    :else
    (throw (ex-info "Mock LLM source must be a function or sequential collection"
                    {:kind :invalid-mock-source}))))

(s/fdef build-deepseek-request
  :args (s/cat :role-req ::prompts/role-request :opts ::deepseek-opts)
  :ret ::deepseek-http-request)
(defn ^:pure build-deepseek-request
  "Builds a pure OpenAI-compatible DeepSeek HTTP request map with optional thinking headroom and injected Bearer key."
  [role-req opts]
  (when-not (map? role-req)
    (throw (ex-info "Role request must be a map"
                    {:kind :invalid-role-request})))
  (when-not (map? opts)
    (throw (ex-info "DeepSeek options must be a map"
                    {:kind :invalid-opts})))
  (let [api-key (:api-key opts)
        endpoint (or (:endpoint opts) (:endpoint deepseek-default-config))
        model (or (:model opts) (:model deepseek-default-config))
        thinking? (boolean (if (contains? opts :thinking) (:thinking opts) (:thinking deepseek-default-config)))
        max-tokens (resolve-deepseek-max-tokens (:max-tokens role-req) thinking? (:max-tokens opts))]
    (when-not (non-blank-str? api-key)
      (throw (ex-info "DeepSeek API key must be non-blank"
                      {:kind :missing-api-key})))
    {:endpoint endpoint
     :method :post
     :headers {"Authorization" (str "Bearer " api-key)
               "Content-Type" "application/json"}
     :body {:model model
            :messages [{:role "system" :content (:system-prompt role-req)}
                       {:role "user" :content (:user-payload role-req)}]
            :max-tokens max-tokens
            :thinking thinking?}}))

(s/fdef invoke-validated-role
  :args (s/cat :llm-client ::llm-client
               :role-kw keyword?
               :bounded-ctx ::prompts/bounded-ctx
               :opts (s/? ::invoke-opts))
  :ret ::invoke-result)
(defn ^:pure invoke-validated-role
  "Builds a validated role request and executes bounded silent retries until EDN conforms to the role output spec or retries exhaust."
  ([llm-client role-kw bounded-ctx]
   (invoke-validated-role llm-client role-kw bounded-ctx {}))
  ([llm-client role-kw bounded-ctx opts]
   (when-not (satisfies? LLMClient llm-client)
     (throw (ex-info "llm-client must satisfy LLMClient protocol"
                     {:kind :invalid-llm-client})))
   (let [{:keys [max-retries base-call-index]} (validate-invoke-opts opts)
         base-req (prompts/build-role-request role-kw bounded-ctx)]
     (loop [attempt 1
            errors []]
       (let [call-idx (+ base-call-index (dec attempt))
             outcome (run-validated-attempt llm-client base-req attempt call-idx errors)]
         (if (:ok? outcome)
           {:ok? true
            :data (:data outcome)
            :attempts attempt}
           (let [next-errors (conj errors {:attempt attempt
                                           :error (:error outcome)
                                           :detail (:detail outcome)})]
             (if (< attempt max-retries)
               (recur (inc attempt) next-errors)
               {:ok? false
                :error (:error outcome)
                :attempts attempt
                :errors next-errors}))))))))
