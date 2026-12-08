(ns aethel.codeact
  "Allowlisted sandbox environment builder, injectable director code evaluator, and atomic turn pipeline with rollback and silent retries."
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [aethel.llm :as llm]
            [aethel.prompts :as prompts]))

(def allowed-sandbox-symbols
  "Exact set of 16 curated zero-I/O sandbox binding symbols."
  #{'perceive-scene 'query-facts 'recall-entity 'recall-arc
    'assert-fact! 'retract-fact! 'fire-rules! 'propose-transition!
    'expand-taxonomy! 'materialize-locale! 'deepen-entity! 'critic-verify
    'resolve-stakes 'record-dream-choice! 'wake-up! 'invoke-role})

(def ^:private denied-sandbox-symbols
  "Unsafe evaluation, reflection, concurrency, and I/O symbols denied inside the sandbox."
  #{'eval 'load-string 'load-file 'slurp 'spit 'read-string
    'future 'agent 'pmap 'requiring-resolve 'resolve 'ns-resolve
    'intern 'alter-var-root})

(def ^:private max-allowed-retries
  "Upper bound on silent retry attempts per atomic turn."
  10)

(def ^:private default-max-code-lines
  "Maximum lines permitted in generated director Clojure snippets."
  15)

(s/def ::non-blank-str
  (s/and string? #(not (string/blank? %))))

(s/def ::narrative ::non-blank-str)
(s/def ::spoken-names (s/coll-of ::non-blank-str :kind vector?))
(s/def ::new-motifs (s/coll-of ::non-blank-str :kind vector?))

(s/def ::narrator-output
  (s/keys :req-un [::narrative ::spoken-names ::new-motifs]))

(s/def ::ok? boolean?)
(s/def ::verdict #{:approve :revise})
(s/def ::violations (s/coll-of ::non-blank-str :kind vector?))

(s/def ::critic-verdict
  (s/and (s/keys :req-un [::ok? ::verdict ::violations])
         (fn [v]
           (= (:ok? v)
              (= (:verdict v) :approve)
              (empty? (:violations v))))))

(s/def ::sandbox-binding-key
  (s/or :sym symbol? :kw keyword?))

(s/def ::bindings-input
  (s/map-of ::sandbox-binding-key fn?))

(s/def ::bindings
  (s/map-of #(contains? allowed-sandbox-symbols %) fn?))

(s/def ::allowlist
  (s/and set? #(= % allowed-sandbox-symbols)))

(s/def ::deny
  (s/and set? #(every? % denied-sandbox-symbols)))

(s/def ::classes
  (s/and map? empty?))

(s/def ::io-enabled? false?)
(s/def ::min-lines pos-int?)
(s/def ::max-lines pos-int?)
(s/def ::state ::prompts/bounded-ctx)

(s/def ::sandbox-ctx
  (s/keys :req-un [::bindings ::allowlist ::deny ::classes ::io-enabled? ::min-lines ::max-lines]
          :opt-un [::state]))

(s/def ::eval-val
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

(s/def ::result ::eval-val)
(s/def ::error keyword?)
(s/def ::detail ::non-blank-str)

(s/def ::eval-ok
  (s/and (s/keys :req-un [::ok? ::result])
         #(:ok? %)))

(s/def ::eval-err
  (s/and (s/keys :req-un [::ok? ::error ::detail])
         #(not (:ok? %))))

(s/def ::eval-result
  (s/or :ok ::eval-ok
        :err ::eval-err))

(s/def ::attempts pos-int?)
(s/def ::critic (s/nilable ::critic-verdict))
(s/def ::fired (s/coll-of (s/or :kw keyword? :text ::non-blank-str) :kind vector?))

(s/def ::trace
  (s/keys :req-un [::attempts ::critic ::fired]))

(s/def ::turn-ok
  (s/and (s/keys :req-un [::ok? ::state ::narrative ::trace])
         #(:ok? %)))

(s/def ::turn-err
  (s/and (s/keys :req-un [::ok? ::state ::error ::violations])
         #(not (:ok? %))))

(s/def ::turn-result
  (s/or :ok ::turn-ok
        :err ::turn-err))

(s/def ::sandbox-fns
  (s/or :map map?
        :builder fn?))

(s/def ::eval-fn fn?)

(s/def ::max-retries
  (s/and integer? #(>= % 1) #(<= % max-allowed-retries)))

(s/def ::critic-enabled? boolean?)

(s/def ::turn-opts
  (s/keys :req-un [::llm/llm-client ::sandbox-fns ::eval-fn]
          :opt-un [::max-retries ::critic-enabled?]))

(s/def ::normalized-turn-opts
  (s/keys :req-un [::llm/llm-client ::sandbox-fns ::eval-fn ::max-retries ::critic-enabled?]))

(s/def ::next-call-index nat-int?)
(s/def ::scene (s/nilable map?))

(s/def ::outcome-check
  (s/or :ok (s/and (s/keys :req-un [::ok? ::state ::scene ::narrator-output ::fired])
                   #(:ok? %))
        :err (s/and (s/keys :req-un [::ok? ::error ::violations])
                    #(not (:ok? %)))))

(s/def ::critic-step-result
  (s/or :ok (s/and (s/keys :req-un [::ok? ::critic ::next-call-index])
                   #(:ok? %))
        :err (s/and (s/keys :req-un [::ok? ::error ::violations ::next-call-index])
                    #(not (:ok? %)))))

(s/def ::attempt-outcome
  (s/or :ok (s/and (s/keys :req-un [::ok? ::state ::narrative ::fired ::critic ::next-call-index])
                   #(:ok? %))
        :err (s/and (s/keys :req-un [::ok? ::error ::violations ::next-call-index])
                    #(not (:ok? %)))))

(s/fdef normalize-binding-key
  :args (s/cat :k ::sandbox-binding-key)
  :ret #(contains? allowed-sandbox-symbols %))
(defn- ^:pure normalize-binding-key
  "Normalizes an unqualified sandbox binding keyword or symbol against the 16-function allowlist."
  [k]
  (let [sym (cond
              (and (symbol? k) (nil? (namespace k))) k
              (and (keyword? k) (nil? (namespace k))) (symbol (name k))
              :else nil)]
    (if (contains? allowed-sandbox-symbols sym)
      sym
      (throw (ex-info "Disallowed sandbox binding key"
                      {:kind :disallowed-binding
                       :binding k})))))

(s/fdef valid-sandbox-ctx?
  :args (s/cat :ctx ::eval-val)
  :ret boolean?)
(defn- ^:pure valid-sandbox-ctx?
  "Verifies that sandbox-ctx enforces the 16-fn allowlist, zero classes, zero I/O, and required denylist."
  [ctx]
  (boolean
   (and (map? ctx)
        (map? (:bindings ctx))
        (every? (fn [[k v]] (and (contains? allowed-sandbox-symbols k) (fn? v)))
                (:bindings ctx))
        (= allowed-sandbox-symbols (:allowlist ctx))
        (set? (:deny ctx))
        (every? (:deny ctx) denied-sandbox-symbols)
        (map? (:classes ctx))
        (empty? (:classes ctx))
        (false? (:io-enabled? ctx))
        (pos-int? (:min-lines ctx))
        (pos-int? (:max-lines ctx))
        (<= (:min-lines ctx) (:max-lines ctx)))))

(s/fdef code-within-line-limit?
  :args (s/cat :code-str string? :min-lines pos-int? :max-lines pos-int?)
  :ret boolean?)
(defn- ^:pure code-within-line-limit?
  "Checks that non-blank code-str contains between min-lines and max-lines lines without regular expressions."
  [code-str min-lines max-lines]
  (let [n (count (string/split-lines (string/trim code-str)))]
    (and (>= n min-lines) (<= n max-lines))))

(s/fdef valid-narrator-output?
  :args (s/cat :output ::eval-val)
  :ret boolean?)
(defn ^:pure valid-narrator-output?
  "Returns true iff output conforms to {:narrative str :spoken-names [str ...] :new-motifs [str ...]}."
  [output]
  (boolean (s/valid? ::narrator-output output)))

(s/fdef valid-critic-verdict?
  :args (s/cat :verdict ::eval-val)
  :ret boolean?)
(defn ^:pure valid-critic-verdict?
  "Returns true iff verdict conforms to {:ok? bool :verdict :approve|:revise :violations [...]} with cross-field consistency."
  [verdict]
  (boolean (s/valid? ::critic-verdict verdict)))

(s/fdef make-sandbox-env
  :args (s/cat :bindings-map ::bindings-input)
  :ret ::sandbox-ctx)
(defn ^:pure make-sandbox-env
  "Validates bindings-map against the exact 16-function allowlist and constructs a locked zero-I/O sandbox context."
  [bindings-map]
  (when-not (map? bindings-map)
    (throw (ex-info "Sandbox bindings must be a map"
                    {:kind :invalid-bindings})))
  (let [normalized
        (reduce-kv
         (fn [acc k v]
           (let [sym (normalize-binding-key k)]
             (when-not (fn? v)
               (throw (ex-info "Sandbox binding value must be a function"
                               {:kind :invalid-binding-fn
                                :binding k})))
             (assoc acc sym v)))
         {}
         bindings-map)]
    {:bindings normalized
     :allowlist allowed-sandbox-symbols
     :deny denied-sandbox-symbols
     :classes {}
     :io-enabled? false
     :min-lines 1
     :max-lines default-max-code-lines}))

(s/fdef eval-director-code
  :args (s/cat :code-str string? :sandbox-ctx ::sandbox-ctx :eval-fn ::eval-fn)
  :ret ::eval-result)
(defn ^:pure eval-director-code
  "Evaluates director code using injectable eval-fn inside a validated locked sandbox context, catching failures cleanly."
  [code-str sandbox-ctx eval-fn]
  (cond
    (not (and (string? code-str) (not (string/blank? code-str))))
    {:ok? false :error :sandbox-error :detail "Director code must be a non-blank string"}
    (not (valid-sandbox-ctx? sandbox-ctx))
    {:ok? false :error :sandbox-error :detail "Invalid or unlocked sandbox context"}
    (not (fn? eval-fn))
    {:ok? false :error :sandbox-error :detail "Sandbox evaluator must be a function"}
    (not (code-within-line-limit? code-str (:min-lines sandbox-ctx) (:max-lines sandbox-ctx)))
    {:ok? false :error :sandbox-error :detail "Director code exceeds configured line limit"}
    :else
    (try
      {:ok? true :result (eval-fn code-str sandbox-ctx)}
      (catch Exception ex
        {:ok? false
         :error :sandbox-error
         :detail (or (when-let [msg (.getMessage ex)]
                       (when-not (string/blank? msg) msg))
                     "Sandbox evaluation failed")}))))

(s/fdef resolve-sandbox-for-attempt
  :args (s/cat :sandbox-fns ::sandbox-fns :snapshot ::state :attempt-meta map?)
  :ret ::sandbox-ctx)
(defn- ^:pure resolve-sandbox-for-attempt
  "Builds a fresh locked sandbox context over the immutable snapshot for one turn attempt."
  [sandbox-fns snapshot attempt-meta]
  (let [raw-bindings (if (fn? sandbox-fns)
                       (sandbox-fns snapshot)
                       sandbox-fns)
        env (make-sandbox-env raw-bindings)]
    (merge env attempt-meta {:state snapshot})))

(s/fdef validate-turn-inputs
  :args (s/cat :initial-state ::state :player-input ::non-blank-str :opts ::turn-opts)
  :ret ::normalized-turn-opts)
(defn- ^:pure validate-turn-inputs
  "Validates run-atomic-turn boundary arguments and normalizes retry and critic options."
  [initial-state player-input opts]
  (when-not (map? initial-state)
    (throw (ex-info "Initial state must be a map" {:kind :invalid-state})))
  (when-not (and (string? player-input) (not (string/blank? player-input)))
    (throw (ex-info "Player input must be a non-blank string" {:kind :invalid-player-input})))
  (when-not (map? opts)
    (throw (ex-info "Turn options must be a map" {:kind :invalid-opts})))
  (let [{:keys [llm-client sandbox-fns eval-fn]} opts
        max-retries (if (contains? opts :max-retries) (:max-retries opts) 3)
        critic-enabled? (if (contains? opts :critic-enabled?) (boolean (:critic-enabled? opts)) true)]
    (when-not (satisfies? llm/LLMClient llm-client)
      (throw (ex-info "llm-client must satisfy LLMClient" {:kind :invalid-llm-client})))
    (when-not (or (map? sandbox-fns) (fn? sandbox-fns))
      (throw (ex-info "sandbox-fns must be a bindings map or pure builder function" {:kind :invalid-bindings})))
    (when-not (fn? eval-fn)
      (throw (ex-info "eval-fn must be a function" {:kind :invalid-eval-fn})))
    (when-not (and (integer? max-retries) (>= max-retries 1) (<= max-retries max-allowed-retries))
      (throw (ex-info "max-retries must be an integer between 1 and 10" {:kind :invalid-max-retries})))
    {:llm-client llm-client
     :sandbox-fns sandbox-fns
     :eval-fn eval-fn
     :max-retries max-retries
     :critic-enabled? critic-enabled?}))

(s/fdef validate-eval-outcome
  :args (s/cat :val ::eval-val)
  :ret ::outcome-check)
(defn- ^:pure validate-eval-outcome
  "Validates sandbox evaluation output for state shape, world invariants, zero-trust scene projection, and narrator contract."
  [val]
  (let [scene (when (map? val) (or (:scene val) (when (map? (:state val)) (:scene (:state val)))))
        fired (when (map? val) (:fired val))]
    (cond
      (not (map? val))
      {:ok? false :error :invalid-eval-result :violations ["Sandbox evaluation must return a result map"]}
      (false? (:invariant-ok? val))
      {:ok? false
       :error :invariant-violation
       :violations (if (and (vector? (:violations val))
                            (seq (:violations val))
                            (every? #(and (string? %) (not (string/blank? %))) (:violations val)))
                     (:violations val)
                     ["World state invariant violation"])}
      (not (map? (:state val)))
      {:ok? false :error :invalid-state :violations ["Sandbox evaluation did not return a state map"]}
      (and (some? scene) (not (prompts/valid-scene-projection? scene)))
      {:ok? false :error :unsafe-projection :violations ["Scene projection failed zero-trust validation"]}
      (not (valid-narrator-output? (:narrator-output val)))
      {:ok? false :error :invalid-narrator-output :violations ["Narrator output failed structural contract"]}
      (and (some? fired) (not (s/valid? ::fired fired)))
      {:ok? false :error :invalid-fired-trace :violations ["Fired trace must be a vector of keywords or strings"]}
      :else
      {:ok? true
       :state (:state val)
       :scene scene
       :narrator-output (:narrator-output val)
       :fired (or fired [])})))

(s/fdef run-semantic-critic
  :args (s/cat :llm-client ::llm/llm-client
               :narrator-out ::narrator-output
               :scene ::scene
               :player-input ::non-blank-str
               :call-index nat-int?)
  :ret ::critic-step-result)
(defn- ^:pure run-semantic-critic
  "Invokes the :precommit-critic semantic prose judge and validates verdict consistency and approval."
  [llm-client narrator-out scene player-input call-index]
  (let [critic-ctx (cond-> {:mode :semantic-prose-judge
                            :narrative (:narrative narrator-out)
                            :spoken-names (:spoken-names narrator-out)
                            :new-motifs (:new-motifs narrator-out)
                            :player-input player-input}
                     (some? scene) (assoc :scene scene))
        resp (llm/invoke-validated-role llm-client
                                        :precommit-critic
                                        critic-ctx
                                        {:max-retries 1 :base-call-index call-index})
        next-idx (+ call-index (:attempts resp))]
    (if (not (:ok? resp))
      {:ok? false
       :error (:error resp)
       :violations ["Semantic critic returned invalid structured verdict"]
       :next-call-index next-idx}
      (let [verdict (:data resp)]
        (cond
          (not (valid-critic-verdict? verdict))
          {:ok? false
           :error :invalid-critic-verdict
           :violations ["Semantic critic verdict failed cross-field consistency"]
           :next-call-index next-idx}
          (not (:ok? verdict))
          {:ok? false
           :error :critic-rejected
           :violations (:violations verdict)
           :next-call-index next-idx}
          :else
          {:ok? true :critic verdict :next-call-index next-idx})))))

(s/fdef execute-turn-attempt
  :args (s/cat :initial-state ::state
               :player-input ::non-blank-str
               :cfg ::normalized-turn-opts
               :attempt pos-int?
               :call-index nat-int?
               :prior-violations ::violations)
  :ret ::attempt-outcome)
(defn- ^:pure execute-turn-attempt
  "Executes one isolated turn attempt from immutable initial-state through director, sandbox, and optional semantic critic."
  [initial-state player-input cfg attempt call-index prior-violations]
  (let [{:keys [llm-client sandbox-fns eval-fn critic-enabled?]} cfg
        dir-ctx {:state initial-state :player-input player-input :turn-attempt attempt :prior-violations prior-violations}
        dir-res (llm/invoke-validated-role llm-client :codeact-director dir-ctx {:max-retries 1 :base-call-index call-index})
        after-dir (+ call-index (:attempts dir-res))]
    (if (not (:ok? dir-res))
      {:ok? false :error (:error dir-res) :violations [(str "Director response failed: " (name (:error dir-res)))] :next-call-index after-dir}
      (let [dir-data (:data dir-res)
            sandbox-ctx (resolve-sandbox-for-attempt sandbox-fns initial-state {:attempt attempt :player-input player-input :dt-minutes (:dt-minutes dir-data)})
            eval-res (eval-director-code (:code dir-data) sandbox-ctx eval-fn)]
        (if (not (:ok? eval-res))
          {:ok? false :error (:error eval-res) :violations [(:detail eval-res)] :next-call-index after-dir}
          (let [checked (validate-eval-outcome (:result eval-res))]
            (if (not (:ok? checked))
              {:ok? false :error (:error checked) :violations (:violations checked) :next-call-index after-dir}
              (let [narr-out (:narrator-output checked)]
                (if-not critic-enabled?
                  {:ok? true :state (:state checked) :narrative (:narrative narr-out) :fired (:fired checked) :critic nil :next-call-index after-dir}
                  (let [critic-res (run-semantic-critic llm-client narr-out (:scene checked) player-input after-dir)]
                    (if (:ok? critic-res)
                      {:ok? true :state (:state checked) :narrative (:narrative narr-out) :fired (:fired checked) :critic (:critic critic-res) :next-call-index (:next-call-index critic-res)}
                      {:ok? false :error (:error critic-res) :violations (:violations critic-res) :next-call-index (:next-call-index critic-res)})))))))))))

(s/fdef run-atomic-turn
  :args (s/cat :initial-state ::state :player-input ::non-blank-str :opts ::turn-opts)
  :ret ::turn-result)
(defn ^:pure run-atomic-turn
  "Executes an atomic turn from immutable initial-state with bounded silent retries and guaranteed rollback on exhaustion."
  [initial-state player-input opts]
  (let [cfg (validate-turn-inputs initial-state player-input opts)
        max-retries (:max-retries cfg)]
    (loop [attempt 1
           call-index 0
           violations []]
      (let [res (execute-turn-attempt initial-state player-input cfg attempt call-index violations)]
        (if (:ok? res)
          {:ok? true
           :state (:state res)
           :narrative (:narrative res)
           :trace {:attempts attempt
                   :critic (:critic res)
                   :fired (:fired res)}}
          (let [next-violations (into violations (:violations res))]
            (if (< attempt max-retries)
              (recur (inc attempt) (:next-call-index res) next-violations)
              {:ok? false
               :state initial-state
               :error (:error res)
               :violations next-violations})))))))
