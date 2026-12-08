(ns aethel.prompts
  "Lean in-engine role prompt registry, zero-trust scene projection guards, and structured EDN role request builders."
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def ^:private forbidden-projection-keys
  "Keys carrying raw mechanics or hidden world state barred from narration requests."
  #{:dice :raw-dice :mka :algebra/sig :roll :dc :modifier
    :secret :hidden :internal-roll :seed/entailments :dormant})

(def ^:private max-projection-depth
  "Maximum nesting depth allowed when auditing a scene projection."
  16)

(s/def ::non-blank-str
  (s/and string? #(not (string/blank? %))))

(s/def ::finite-number
  (s/and number? #(Double/isFinite (double %))))

(s/def ::finite-double
  (s/and double? #(Double/isFinite %)))

(s/def ::node-depth nat-int?)

(s/def ::axis
  #{:identity :station :inventory :companion :boons :aptitudes})

(s/def ::value
  (s/or :text ::non-blank-str
        :items (s/coll-of ::non-blank-str :kind vector?)))

(s/def ::extraction
  (s/keys :req-un [::axis ::value]))

(s/def ::extractions
  (s/coll-of ::extraction :kind vector?))

(s/def ::wake-now boolean?)
(s/def ::prose ::non-blank-str)

(s/def ::dream-weaver-output
  (s/keys :req-un [::extractions ::wake-now ::prose]))

(s/def ::narrative ::non-blank-str)
(s/def ::spoken-names (s/coll-of ::non-blank-str :kind vector?))
(s/def ::new-motifs (s/coll-of ::non-blank-str :kind vector?))

(s/def ::narrator-oracle-output
  (s/keys :req-un [::narrative ::spoken-names ::new-motifs]))

(s/def ::code ::non-blank-str)
(s/def ::dt-minutes (s/and integer? #(>= % 0) #(<= % 1440)))
(s/def ::intent (s/or :kw keyword? :text ::non-blank-str))

(s/def ::codeact-director-output
  (s/keys :req-un [::code ::dt-minutes]
          :opt-un [::intent]))

(s/def ::mode
  #{:aot-taxonomy :jit-locale :forger-deepen :lazy-catchup})

(s/def ::id
  (s/or :kw keyword? :text ::non-blank-str))

(s/def ::display ::non-blank-str)

(s/def ::simula-node
  (s/keys :req-un [::id ::display]))

(s/def ::nodes
  (s/coll-of ::simula-node :kind vector?))

(s/def ::selected-index nat-int?)
(s/def ::entailments (s/coll-of ::non-blank-str :kind vector?))

(s/def ::simula-weaver-output
  (s/keys :req-un [::mode ::nodes]
          :opt-un [::selected-index ::entailments]))

(s/def ::ok? boolean?)
(s/def ::verdict #{:approve :revise})
(s/def ::violations (s/coll-of ::non-blank-str :kind vector?))

(s/def ::precommit-critic-output
  (s/and (s/keys :req-un [::ok? ::verdict ::violations])
         (fn [v]
           (= (:ok? v)
              (= (:verdict v) :approve)
              (empty? (:violations v))))))

(s/def ::delta ::finite-number)
(s/def ::reason ::non-blank-str)

(s/def ::arc-update
  (s/and (s/keys :req-un [::delta ::reason])
         #(and (qualified-keyword? (:arc/id %))
               (= "arc" (namespace (:arc/id %))))))

(s/def ::arc-updates
  (s/coll-of ::arc-update :kind vector?))

(s/def ::foreground-focus
  (s/or :text ::non-blank-str :kw keyword?))

(s/def ::anti-hijack-ok? boolean?)

(s/def ::trajectory-witness-output
  (s/keys :req-un [::arc-updates ::foreground-focus ::anti-hijack-ok?]))

(s/def ::role
  #{:dream-weaver :narrator-oracle :codeact-director
    :simula-weaver :precommit-critic :trajectory-witness})

(s/def ::system-prompt ::non-blank-str)

(s/def ::output-spec
  #{::dream-weaver-output
    ::narrator-oracle-output
    ::codeact-director-output
    ::simula-weaver-output
    ::precommit-critic-output
    ::trajectory-witness-output})

(s/def ::max-tokens pos-int?)
(s/def ::temperature ::finite-double)

(s/def ::role-spec-entry
  (s/keys :req-un [::role ::system-prompt ::output-spec ::max-tokens ::temperature]))

(s/def ::user-payload ::non-blank-str)

(s/def ::role-request
  (s/keys :req-un [::role ::system-prompt ::user-payload ::output-spec ::max-tokens]))

(s/def ::narrative-cues (s/coll-of ::non-blank-str :kind vector?))
(s/def ::active-effect-cues (s/coll-of ::non-blank-str :kind vector?))

(s/def ::scene-projection
  (s/keys :req-un [::display ::narrative-cues]
          :opt-un [::active-effect-cues]))

(s/def ::projection-value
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

(s/def ::bounded-ctx
  (s/and map? #(every? (fn [[k _]] (or (keyword? k) (string? k))) %)))

(def ^:private dream-weaver-prompt
  "Lean system prompt for the :dream-weaver role."
  (string/join
   "\n"
   ["ROLE: :dream-weaver. Guide a 5-beat sensory fever dream before waking."
    "Capture optional axes: :identity :station :inventory :companion :boons :aptitudes."
    "Never present form-like menus, numbered options, or questionnaire prompts."
    "Honor player skip, vague impressions, one-shot persona dumps, and rush-wake requests."
    "Advance sensory imagery smoothly toward awakening when the player signals readiness."
    "Output STRICT EDN ONLY with no surrounding commentary:"
    "{:extractions [{:axis :identity :value \"...\"}] :wake-now false :prose \"...\"}"
    "Keep :prose vivid, grounded in 2-3 tactile anchors, and free of mechanics jargon."]))

(def ^:private narrator-oracle-prompt
  "Lean system prompt for the :narrator-oracle role."
  (string/join
   "\n"
   ["ROLE: :narrator-oracle. Sole second-person prose author for the active scene."
    "Render ONLY from projected :display names, :narrative-cues, :active-effect-cues, and :player/foreground-focus."
    "Enforce hard retrograde amnesia: never invent pre-awakening memories or flashbacks."
    "Zero plot hijacking: never override player intent or inject dormant hidden-boon hooks."
    "Ground prose in 2-3 concrete tactile anchors and avoid bulleted choice menus."
    "Never expose dice, probabilities, hidden stats, unintroduced names, or engine rules."
    "Output STRICT EDN ONLY:"
    "{:narrative \"...\" :spoken-names [\"...\"] :new-motifs [\"...\"]}"]))

(def ^:private codeact-director-prompt
  "Lean system prompt for the :codeact-director role."
  (string/join
   "\n"
   ["ROLE: :codeact-director. Root turn orchestrator over the 16 preloaded sandbox functions."
    "Allowed reads: perceive-scene query-facts recall-entity recall-arc."
    "Allowed edits: assert-fact! retract-fact! fire-rules! propose-transition!."
    "Allowed world: expand-taxonomy! materialize-locale! deepen-entity! critic-verify."
    "Allowed loop: resolve-stakes invoke-role record-dream-choice! wake-up!."
    "Classify any free-text player input without relying on a rigid verb allowlist."
    "Emit concise 3-15 line Clojure code calling only those 16 functions and advance explicit :dt-minutes."
    "Output STRICT EDN ONLY:"
    "{:code \"(let [...] ...)\" :dt-minutes 5 :intent :explore}"]))

(def ^:private simula-weaver-prompt
  "Lean system prompt for the :simula-weaver role."
  (string/join
   "\n"
   ["ROLE: :simula-weaver. Generative world synthesis engine."
    "Support modes: :aot-taxonomy (5 orthogonal axes), :jit-locale, :forger-deepen, :lazy-catchup."
    "For :jit-locale populate entities plus :locale/facets, :algebra/sig, and :npc/priorities."
    "Apply internal 1-of-N diversification so locales and factions avoid tired fantasy tropes."
    "Honor all upstream :seed/entailments without contradicting established canon."
    "Output STRICT EDN ONLY:"
    "{:mode :jit-locale :nodes [{:id :loc/quay :display \"Ashen Quay\"}] :entailments [\"...\"]}"]))

(def ^:private precommit-critic-prompt
  "Lean system prompt for the :precommit-critic role."
  (string/join
   "\n"
   ["ROLE: :precommit-critic. Dual-mode pre-commit and prose quality auditor."
    "Mode :world-double-critic: build a support case then adversarial contradiction, cliche, and entailment checks."
    "Mode :semantic-prose-judge: audit draft prose semantically for third-wall leaks, unintroduced names,"
    "amnesia flashbacks, dormant-hook hijacks, cozy loops, or player puppeteering."
    "Approve only when zero violations remain; otherwise return :revise with specific violations."
    "Output STRICT EDN ONLY:"
    "{:ok? true :verdict :approve :violations []}"
    "Or on rejection: {:ok? false :verdict :revise :violations [\"...\"]}"]))

(def ^:private trajectory-witness-prompt
  "Lean system prompt for the :trajectory-witness role."
  (string/join
   "\n"
   ["ROLE: :trajectory-witness. Composable multi-arc intent tracker."
    "Evaluate sustained player actions across turns to assert :arc/* momentum deltas."
    "Update :foreground-focus strictly from what the player actively pursues."
    "Enforce anti-hijack discipline: never allow dormant hidden-boon hooks to override player intent."
    "Output STRICT EDN ONLY:"
    "{:arc-updates [{:arc/id :arc/harbor :delta 0.25 :reason \"...\"}] :foreground-focus \"...\" :anti-hijack-ok? true}"]))

(def ^:private role-registry
  "Immutable registry mapping each of the six engine roles to its lean prompt specification."
  {:dream-weaver
   {:role :dream-weaver
    :system-prompt dream-weaver-prompt
    :output-spec ::dream-weaver-output
    :max-tokens 1024
    :temperature 0.7}
   :narrator-oracle
   {:role :narrator-oracle
    :system-prompt narrator-oracle-prompt
    :output-spec ::narrator-oracle-output
    :max-tokens 1200
    :temperature 0.65}
   :codeact-director
   {:role :codeact-director
    :system-prompt codeact-director-prompt
    :output-spec ::codeact-director-output
    :max-tokens 1024
    :temperature 0.2}
   :simula-weaver
   {:role :simula-weaver
    :system-prompt simula-weaver-prompt
    :output-spec ::simula-weaver-output
    :max-tokens 1600
    :temperature 0.6}
   :precommit-critic
   {:role :precommit-critic
    :system-prompt precommit-critic-prompt
    :output-spec ::precommit-critic-output
    :max-tokens 800
    :temperature 0.1}
   :trajectory-witness
   {:role :trajectory-witness
    :system-prompt trajectory-witness-prompt
    :output-spec ::trajectory-witness-output
    :max-tokens 900
    :temperature 0.25}})

(s/fdef non-blank-str?
  :args (s/cat :x ::projection-value)
  :ret boolean?)
(defn- ^:pure non-blank-str?
  "Returns true when x is a non-blank string."
  [x]
  (boolean (and (string? x) (not (string/blank? x)))))

(s/fdef finite-number?
  :args (s/cat :x ::projection-value)
  :ret boolean?)
(defn- ^:pure finite-number?
  "Returns true when x is a finite real number."
  [x]
  (boolean (and (number? x) (Double/isFinite (double x)))))

(s/fdef mka-triple-map?
  :args (s/cat :m map?)
  :ret boolean?)
(defn- ^:pure mka-triple-map?
  "Returns true when map m encodes raw numeric M/K/A coordinates."
  [m]
  (boolean
   (and (contains? m :m)
        (contains? m :k)
        (contains? m :a)
        (number? (:m m))
        (number? (:k m))
        (number? (:a m)))))

(s/fdef unintroduced-entity-name?
  :args (s/cat :m map?)
  :ret boolean?)
(defn- ^:pure unintroduced-entity-name?
  "Returns true when map m exposes :entity/name without an explicit :introduced? true marker."
  [m]
  (boolean
   (and (contains? m :entity/name)
        (not (and (true? (:introduced? m))
                  (non-blank-str? (:entity/name m)))))))

(s/fdef safe-projection-node?
  :args (s/cat :node ::projection-value :depth ::node-depth)
  :ret boolean?)
(defn- ^:pure safe-projection-node?
  "Recursively audits a projection node for forbidden keys, dormant arcs, M/K/A triples, unintroduced names, and non-finite numbers."
  [node depth]
  (cond
    (> depth max-projection-depth) false
    (= node :dormant) false
    (number? node) (finite-number? node)
    (map? node)
    (and (not (mka-triple-map? node))
         (not (unintroduced-entity-name? node))
         (every? (fn [[k v]]
                   (and (not (contains? forbidden-projection-keys k))
                        (safe-projection-node? k (inc depth))
                        (safe-projection-node? v (inc depth))))
                 node))
    (or (vector? node) (set? node) (seq? node))
    (every? #(safe-projection-node? % (inc depth)) node)
    :else true))

(s/fdef valid-optional-scene-fields?
  :args (s/cat :scene map?)
  :ret boolean?)
(defn- ^:pure valid-optional-scene-fields?
  "Checks optional projected scene keys for structural safety."
  [scene]
  (let [focus (:player/foreground-focus scene)
        entities (:entities scene)
        arcs (:arcs scene)]
    (boolean
     (and (or (nil? focus) (non-blank-str? focus) (keyword? focus))
          (or (nil? entities)
              (and (vector? entities)
                   (every? #(and (map? %) (non-blank-str? (:display %))) entities)))
          (or (nil? arcs)
              (and (vector? arcs)
                   (every? map? arcs)))))))

(s/fdef prompt-line-count
  :args (s/cat :prompt ::non-blank-str)
  :ret pos-int?)
(defn- ^:pure prompt-line-count
  "Counts lines in a non-blank prompt string without regular expressions."
  [prompt]
  (count (string/split-lines prompt)))

(s/fdef validate-bounded-context
  :args (s/cat :bounded-ctx ::bounded-ctx)
  :ret ::bounded-ctx)
(defn- ^:pure validate-bounded-context
  "Verifies that bounded-ctx is a map and returns it unchanged."
  [bounded-ctx]
  (when-not (map? bounded-ctx)
    (throw (ex-info "Role request context must be a map"
                    {:kind :invalid-context})))
  bounded-ctx)

(s/fdef role-spec
  :args (s/cat :role-kw keyword?)
  :ret ::role-spec-entry)
(defn ^:pure role-spec
  "Returns the prompt specification map for one of the six registered roles, or throws ex-info {:kind :unknown-role}."
  [role-kw]
  (if-let [entry (get role-registry role-kw)]
    entry
    (throw (ex-info "Unknown role specification requested"
                    {:kind :unknown-role
                     :role role-kw}))))

(s/fdef valid-scene-projection?
  :args (s/cat :scene ::projection-value)
  :ret boolean?)
(defn ^:pure valid-scene-projection?
  "Returns true iff scene passes zero-trust narration checks with no raw dice, M/K/A floats, unintroduced :entity/name, or :dormant arcs."
  [scene]
  (boolean
   (and (map? scene)
        (s/valid? ::scene-projection scene)
        (valid-optional-scene-fields? scene)
        (safe-projection-node? scene 0))))

(s/fdef build-role-request
  :args (s/cat :role-kw keyword? :bounded-ctx ::bounded-ctx)
  :ret ::role-request)
(defn ^:pure build-role-request
  "Builds a validated LLM role request map. For :narrator-oracle, enforces valid-scene-projection? on (:scene bounded-ctx) before returning."
  [role-kw bounded-ctx]
  (let [spec-entry (role-spec role-kw)
        ctx (validate-bounded-context bounded-ctx)]
    (when (and (= role-kw :narrator-oracle)
               (not (valid-scene-projection? (:scene ctx))))
      (throw (ex-info "Unsafe scene projection blocked from :narrator-oracle request"
                      {:kind :unsafe-projection
                       :role role-kw})))
    {:role role-kw
     :system-prompt (:system-prompt spec-entry)
     :user-payload (pr-str ctx)
     :output-spec (:output-spec spec-entry)
     :max-tokens (:max-tokens spec-entry)}))

(s/fdef all-roles-within-line-budget?
  :args (s/cat :max-lines pos-int?)
  :ret boolean?)
(defn ^:pure all-roles-within-line-budget?
  "Returns true iff every registered role system prompt has at most max-lines lines."
  [max-lines]
  (when-not (pos-int? max-lines)
    (throw (ex-info "Line budget must be a positive integer"
                    {:kind :invalid-line-budget})))
  (boolean
   (every? (fn [entry]
             (<= (prompt-line-count (:system-prompt entry)) max-lines))
           (vals role-registry))))
