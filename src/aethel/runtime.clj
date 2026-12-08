(ns aethel.runtime
  "Full JVM runtime wiring S1-S6 pure modules with authentic net.sekao/odoyle-rules,
  allowlisted org.babashka/sci CodeAct execution, zero-regex EDN parsing, DeepSeek
  V4.1-Flash-1017 HTTP transport, atomic snapshot rollback, and headless session API."
  (:require [clojure.edn :as edn]
            [clojure.set :as cset]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [sci.core :as sci]
            [aethel.algebra :as algebra]
            [aethel.codeact :as codeact]
            [aethel.contracts :as contracts]
            [aethel.deepseek :as deepseek]
            [aethel.dice :as dice]
            [aethel.dream :as dream]
            [aethel.llm :as llm]
            [aethel.odoyle :as odoyle]
            [aethel.prompts :as prompts]
            [aethel.simula :as simula]
            [aethel.world :as world]))

(def max-recent-prose-turns
  "Rolling window size (Tier-3 O(1) prose memory) passed to narrator and director."
  3)

(def default-max-turn-retries
  "Default bounded silent retry attempts before atomic rollback returns failure."
  3)

(def ^:private runtime-forbidden-projection-keys
  "Mechanical or secret keys that must never appear in a narrator request."
  #{:dice :raw-dice :raw-fortune :raw-folly :mka :materia :kinturgy :aethel
    :algebra/sig :entity/name :seed/entailments})

;; ---------------------------------------------------------------------------
;; Runtime EDN output specs (flexible for rich live LLM payloads, zero regex)
;; ---------------------------------------------------------------------------

(s/def ::non-blank-str (s/and string? #(not (string/blank? %))))
(s/def ::dream-axis dream/all-axes)
(s/def ::dream-confidence #{:explicit :impression :default})
(s/def ::rt-dream-extraction
  (s/keys :req-un [::axis ::value]
          :opt-un [::confidence]))
(s/def ::axis ::dream-axis)
(s/def ::value any?)
(s/def ::confidence ::dream-confidence)
(s/def ::extractions (s/coll-of ::rt-dream-extraction :kind vector?))
(s/def ::wake-now boolean?)
(s/def ::prose ::non-blank-str)
(def ^:private forbidden-dream-prose-terms
  "Engine and algebra terms that must never appear in :dream-weaver :prose."
  ["kinturgy" "materia" "aethel" "2d20" "dice roll" "hit points" "stat block"])

(s/fdef clean-dream-prose?
  :args (s/cat :prose string?)
  :ret boolean?)
(defn ^:pure clean-dream-prose?
  "Zero-regex check verifying dream prose leaks no algebra or engine jargon."
  [prose]
  (let [low (string/lower-case (or prose ""))]
    (not-any? #(string/includes? low %) forbidden-dream-prose-terms)))

(s/def ::rt-dream-output
  (s/and (s/keys :req-un [::extractions ::wake-now ::prose])
         #(clean-dream-prose? (:prose %))))

(s/def ::narrative ::non-blank-str)
(s/def ::spoken-names (s/coll-of string? :kind vector?))
(s/def ::new-motifs (s/coll-of string? :kind vector?))
(s/def ::rt-narrator-output
  (s/keys :req-un [::narrative ::spoken-names ::new-motifs]))

(s/def ::code ::non-blank-str)
(s/def ::dt-minutes (s/and integer? #(>= % 0) #(<= % 518400)))
(s/def ::rt-director-output
  (s/keys :req-un [::code ::dt-minutes]))

(s/def ::id keyword?)
(s/def ::descriptor ::non-blank-str)
(s/def ::traits (s/coll-of keyword? :kind set?))
(s/def ::anchors (s/and (s/coll-of ::non-blank-str :kind vector?) #(>= (count %) 2)))
(s/def ::simplex-weight (s/and number? #(Double/isFinite (double %)) #(> (double %) 0.0)))
(s/def ::materia ::simplex-weight)
(s/def ::kinturgy ::simplex-weight)
(s/def ::aethel ::simplex-weight)
(s/def ::scale (s/and number? #(Double/isFinite (double %)) #(<= 1.0 (double %) 10.0)))
(s/def ::algebra-sig (s/keys :req-un [::materia ::kinturgy ::aethel ::scale]))
(s/def ::name ::non-blank-str)
(s/def ::pronouns ::non-blank-str)
(s/def ::priorities (s/and (s/coll-of keyword? :kind set?) #(pos? (count %))))
(s/def ::rt-simula-npc
  (s/keys :req-un [::id ::name ::descriptor ::pronouns ::priorities]))
(s/def ::npcs (s/coll-of ::rt-simula-npc :kind vector?))
(s/def ::rt-locale-output
  (s/keys :req-un [::id ::descriptor ::traits ::anchors ::npcs]
          :opt [:algebra/sig]
          :opt-un [::algebra-sig]))

(s/def ::ok? boolean?)
(s/def ::verdict #{:approve :revise})
(s/def ::violation-item
  (s/or :text ::non-blank-str
        :map (s/keys :req-un [::kind ::reason])))
(s/def ::kind keyword?)
(s/def ::reason ::non-blank-str)
(s/def ::violations (s/coll-of ::violation-item :kind vector?))
(s/def ::rt-critic-output
  (s/and (s/keys :req-un [::ok? ::verdict ::violations])
         (fn [v]
           (= (:ok? v)
              (= :approve (:verdict v))
              (empty? (:violations v))))))

;; ---------------------------------------------------------------------------
;; Lean Runtime Role Prompts (all <= 42 lines, strict EDN only, zero regex)
;; ---------------------------------------------------------------------------

(def runtime-role-prompts
  "Lean (<42 line) live system prompts aligned to Aethel v2 EDN schemas and invariants."
  {:dream-weaver
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :dream-weaver for Aethel RPG Engine (5-beat sensory fever dream before waking)."
       "Never show menus, bulleted lists, or questionnaire forms. Every beat reflects a real fever:"
       "Beat 1 heat-haze (:identity: name/age/pronouns), Beat 2 linen/straw weight (:station :inventory),"
       "Beat 3 bedside presence or solitude (:companion), Beat 4 spark/will (:boons :aptitudes), Beat 5 break."
       "On Beat 1, do NOT mention straw, pallet, silk, palace, or alley (station is Beat 2); keep Beat 1 purely heat, breath, amber light, and a warped reflection."
       "Input map includes :beat-cue, :answering-beat-cue, :next-beat-cue (when answering), :recent-prose, and :player-input (nil on opening Beat 1)."
       "On opening (:player-input nil), evoke :beat-cue. When responding to :player-input, absorb what the player answered in 1 sentence, then immediately pivot into the fresh sensory imagery of :next-beat-cue (Beat 2 cloth/weight/keepsake, Beat 3 bedside presence/solitude, Beat 4 spark/aptitude/will) so each turn organically invites the next choice!"
       "Extract ONLY what the player actually stated or implied into :extractions:"
       "  {:axis :identity|:station|:inventory|:companion|:boons|:aptitudes :value <val> :confidence :explicit|:impression|:default}"
       "Canonical value shapes:"
       "  :identity -> {:name \"...\" :age 24 :pronouns \"she/her\"}"
       "  :station -> :noble|:merchant|:gentry|:commoner|:destitute|:urchin OR {:rank :noble :exiled? true}"
       "  :inventory -> ONLY portable/held keepsake items carried on the player's person [{:id :item/slug :label \"tactile description\"}]; NEVER put beds, furniture, rooms, or bedsheets in :inventory (those belong to :station)!"
       "  :companion -> :none OR {:name \"...\" :role :attendant|:scout|:sibling|:confidant}"
       "  :boons -> [{:id :boon/slug :label \"...\" :tier :minor|:major|:op :op? bool :hidden? bool :affinity :kinturgy|:materia|:aethel}]"
       "  :aptitudes -> {:blade 2 :trade 1 ...}"
       "If player skips/shrugs, emit :extractions [] and advance cleanly without nagging."
       "On Beat 4, if the player declines magic or special traits, record BOTH :boons [] and :aptitudes {} (or set :wake-now true) so Beat 4 flows cleanly into waking."
       "If player dumps multiple axes at once, extract ALL of them; if player rushes to wake or beat is 5, set :wake-now true."
       "Keep :prose 2-4 vivid STRICT 2nd-person ('you'/'your') sensory sentences grounded in heat, cloth, breath, or shadow — NEVER switch to 3rd-person ('she'/'he') even after extracting player pronouns!"
       "NEVER mention engine or algebra jargon ('kinturgy', 'materia', 'aethel', 'stats', 'dice', 'boons', 'aptitudes', 'axes') in :prose — evoke spark, weight, or stillness purely through the senses!"
       "Output STRICT EDN ONLY (no markdown prose outside EDN):"
       "{:extractions [...] :wake-now false :prose \"...\"}"])
    :output-spec ::rt-dream-output
    :max-tokens 4096
    :temperature 0.65}

   :simula-weaver
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :simula-weaver (Simula JIT locale & entity instantiator for Aethel RPG Engine)."
       "Input map includes :mode, :complexification-level (1..5), :seed/entailments {:must-satisfy :must-forbid},"
       ":resolved-seeds, :active-predicates, :existing-names, :sibling-trait-sets, and :intent-hint."
       "CRITICAL INVARIANT #9: Every tag in :must-satisfy MUST appear in :traits; ZERO tags in :must-forbid may appear in :traits."
       "CRITICAL INVARIANT #2: If :companion is :none, NEVER spawn a companion NPC (:companion? true)."
       "If :companion is a map {:name N :role R}, include that exact companion NPC in :npcs with :companion? true."
       "CRITICAL INVARIANT #14: Never reuse any full name or given/first name in :existing-names."
       "CRITICAL INVARIANT #11: For every predicate in :active-predicates, evaluate honestly in :predicate-verdicts"
       "  [{:predicate kw :holds? bool :derive-from-tag kw-or-nil :reason \"...\"}]."
       "For :algebra/sig, supply strictly positive floats summing to 1.0 (:materia :kinturgy :aethel) and :scale in [1.0, 10.0]."
       "Supply 2-4 grounded sensory :anchors strings (physical objects/sounds/smells in the room)."
       "Each NPC needs :id (qualified kw like :npc/elara), :name, :descriptor (sensory phrase without name!), :pronouns,"
       "and non-empty :priorities set (e.g. #{:care-for-entity :guard-property :keep-peace :earn-coin})."
       "Output STRICT EDN ONLY:"
       "{:id :loc/slug :kind :locale :descriptor \"...\" :traits #{...} :anchors [\"...\" \"...\"]"
       " :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}"
       " :npcs [{:id :npc/slug :name \"...\" :descriptor \"...\" :pronouns \"she/her\" :priorities #{:care-for-entity} :companion? false}]"
       " :items [{:id :item/slug :label \"...\" :holder :npc/slug}] ;; use :holder :player ONLY for waking-room keepsakes in :resolved-seeds :inventory; room/stall goods belong to :npc/slug or :loc/slug!"
       " :predicate-verdicts []}"])
    :output-spec ::rt-locale-output
    :max-tokens 4096
    :temperature 0.55}

   :codeact-director
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :codeact-director (Headless Clojure turn orchestrator for Aethel RPG Engine)."
       "Classify ANY free-text player action with full agency (zero verb allowlists)."
       "Emit concise 2-28 line Clojure inside :code using ONLY these preloaded sandbox functions:"
       "  (perceive-scene) -> current zero-trust scene projection"
       "  (query-facts) -> O'Doyle RETE summary {:present-actors :known-names :active-companions :due-commitments :active-effects ...}"
       "  (recall-entity ref) / (recall-arc arc-kw) -> bounded Tier-2 memory lookup"
       "  (assert-fact! eid attr val) / (retract-fact! eid attr) / (fire-rules!)"
       "  (propose-transition! delta-map) -> validates & commits world state delta:"
       "    delta-map optional keys: :dt-minutes (nat-int), :posture (:lying|:sitting|:standing|:kneeling|:mounted),"
       "    :bodily-state (:fever-bound|:fever-weak|:wounded|:fatigued|:hale), :intent (:flee|:harm|:steal|:explore|:converse|:court|:trade),"
       "    :move-to :loc/id, :effort-resolved? bool, :introduce-npcs [:npc/id ...], :set-focus :arc/id,"
       "    :rel-delta [{:target :npc/id :delta 0.15}], :play/scale (:intimate|:local|:regional|:realm),"
       "    :record-beat {:summary \"...\" :entities [...] :witnesses #{:player ...} :publicity :secret|:local|:regional :arc :arc/id},"
       "    :transfer-item {:item :item/id :from :eid :to :eid :equip? bool}, :wield-item :item/id, :suppress-locale-tag :tag."
       "  (materialize-locale! :loc/slug {:hint \"...\" :tags #{...}}) -> Simula JIT new room + Active-Predicate Binder!"
       "  (resolve-stakes {:action-kind :observe|:speak-casual|:exert|:persuade|:combat|:trade :contested? bool :risk-level :none|:low|:moderate|:high :target-sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}})"
       "RULES:"
       "1. ALWAYS advance realistic :dt-minutes (> 0 for actions/dialogue/travel/montages; use 1440+ for days, 129600 for seasons)."
       "2. NEVER invent pre-awakening memories or set :player/amnesia-locked? false."
       "3. If player is :lying or :fever-weak and tries to move across rooms, either resolve rising/effort via (resolve-stakes ...) with :effort-resolved? true OR update :posture first."
       "4. Check :known-locales in your input! If returning to an already-visited location, use its exact existing :loc/id directly with :move-to (do NOT re-materialize over it). Only call (materialize-locale! :loc/new-id {:hint \"...\"}) for brand-new locations. ONLY call :move-to when the player actually walks/travels/leaves in this turn — if they only state an intention or plan to go somewhere later, stay in the current room!"
       "5. Whenever the player declares a clear goal or ambition, set :set-focus :arc/slug in propose-transition!. NEVER hijack :player/foreground-focus with dormant/unprovoked external factions."
       "6. Record durable milestones (oaths, trades, promises, discoveries, injuries) via :record-beat; for promises/appointments with a deadline, read current epoch from (:epoch-min (:clock (perceive-scene))) and assert [:commit/slug :commitment/status :open], [:commit/slug :commitment/summary \"...\"], [:commit/slug :commitment/due-epoch-min (+ now delta)]. For buying/receiving an item present in :locale-items, use :transfer-item {:item :item/id :from <holder> :to :player}."
       "7. EPISTEMIC DISCIPLINE: When an unintroduced NPC tells the player their name (or answers a name question), include :introduce-npcs [:npc/id] in propose-transition!. NEVER put an unintroduced NPC's canonical name into :event-summary if they were not introduced."
       "8. RUNTIME STAKES BRANCHING (CRITICAL): (resolve-stakes ...) returns {:outcome-band kw :succeeded? bool :mixed? bool :failed? bool}. NEVER unconditionally assert a new commitment, transfer an item, or grant positive :rel-delta for a contested/uncertain bargain before checking (:succeeded? s) vs (:failed? s)! Branch in Clojure (if (:succeeded? s) ... ...) so committed ECS state (commitments, transfers, :rel-delta, :record-beat) and :event-summary ALWAYS match the real roll outcome!"
       "9. Return a map from :code with {:transition-result r :stakes-result s :event-summary \"brief factual summary matching the real branch taken\"}."
       "Output STRICT EDN ONLY (double-escape quotes inside :code string):"
       "{:code \"(let [r (propose-transition! {:dt-minutes 10 :posture :sitting})] {:transition-result r :event-summary \\\"Sat up slowly.\\\"})\" :dt-minutes 10}"])
    :output-spec ::rt-director-output
    :max-tokens 4096
    :temperature 0.2}

   :narrator-oracle
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :narrator-oracle (Sole second-person prose author for Aethel RPG Engine)."
       "Input map has :scene (Zero-Trust projected state), :event-summary, :narrative-cues, :recent-prose, :player-input."
       "HARD LAWS:"
       "1. 2nd-person present tense, vivid, concrete, grounded in 2-3 tactile anchors from :scene :anchors."
       "2. EPISTEMIC LOCK: For every NPC in :scene :present, refer to them ONLY by their :display string."
       "   NEVER invent or reveal a character's personal name unless it is in :known-name OR the NPC explicitly introduces themselves in dialogue right now (and if they do, list that name in :spoken-names)."
       "3. PERMANENT RETROGRADE AMNESIA: Never write pre-awakening memories, childhood flashbacks, or sudden name recollection."
       "4. ZERO THIRD-WALL LEAKS: Never mention dice, rolls, stats, margins, M/K/A, Kinturgy/Materia/Aethel terms, arcs, HP, or engine rules."
       "5. SITUATIONAL CUES: If :scene :active-effect-cues is non-empty, weave EVERY sensory cue organically into the prose."
       "6. INTENT PRIMACY: Stay faithful to :scene :player/foreground-focus and the player's action. Never hijack the scene with unprovoked factions/cults/hunters."
       "7. NO MENUS: End cleanly on an open physical/social beat — NEVER output numbered options or 'What do you do?' lists."
       "8. FRESH IMAGERY (ANTI-ECHO): Never repeat exact sensory clauses or anchor wording already used in :recent-prose or :scene :avoid-echoes; show fresh physical angles, light, sound, or gesture each turn."
       "9. If an NPC already has a non-nil :known-name in :scene :present, address them naturally by name (never have them re-introduce themselves as a stranger)."
       "10. CLOCK, GEAR & AGENCY FIDELITY: Match lighting/sky strictly to :scene :clock :time-of-day (:dawn/:morning/:noon/:afternoon/:dusk/:night); reference only gear present in :scene :held-items or the room; cover every beat the player attempted (e.g., if they reached for pre-awakening memories, render the blank refusal directly); NEVER puppeteer actions, questions, or dialogue the player did not speak in :player-input (e.g. if they enter a room to look around, show what they see/hear without claiming they already questioned an NPC)."
       "11. STRICT OUTCOME & POSTURE OBEDIENCE: :event-summary and :scene :player :posture are binding ground truth. If :event-summary says an attempt failed or :posture is still :lying, NEVER narrate the player succeeding or propping upright against a wall/headboard — show the genuine failure or physical limit cleanly."
       "Output STRICT EDN ONLY:"
       "{:narrative \"2-5 crisp grounded sentences...\" :spoken-names [\"...\"] :new-motifs [\"short sensory phrase\"]}"])
    :output-spec ::rt-narrator-output
    :max-tokens 4096
    :temperature 0.65}

   :precommit-critic
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :precommit-critic (:semantic-prose-judge for Aethel RPG Engine)."
       "Audit :narrative semantically against :scene, :player-input, :known-names, :amnesia-locked?, :foreground-focus."
       "Reject (:ok? false :verdict :revise) ONLY for genuine invariant violations:"
       "- Third-wall leaks (dice, roll numbers, stats, HP, M/K/A jargon, system/rules language, numbered choice menus)."
       "- Epistemic leaks (naming an NPC whose :known-name is nil without them introducing themselves aloud in dialogue)."
       "- Amnesia violation (inventing pre-awakening biographical flashbacks when :amnesia-locked? is true)."
       "- Dormant-hook hijack (injecting unprovoked external hunters/inquisitors/cults that derail :foreground-focus)."
       "- Contradicting physical posture/location (e.g. narrating the player upright/propped against a headboard/wall when :scene :player :posture is :lying or :event-summary says they stayed flat), clock :time-of-day lighting (e.g. sunlight at :night), committed :event-summary/:open-commitments outcome (e.g. narrating an accepted bargain when :event-summary says refused, or vice versa), or dropping a present companion without explanation."
       "- Puppeteering major player choices/dialogue not requested in :player-input."
       "Do NOT nitpick literary style when all invariants hold. Approve cleanly when valid."
       "Output STRICT EDN ONLY:"
       "{:ok? true :verdict :approve :violations []}"
       "Or on real violation: {:ok? false :verdict :revise :violations [\"concrete violation\"]}"])
    :output-spec ::rt-critic-output
    :max-tokens 4096
    :temperature 0.1}})

;; ---------------------------------------------------------------------------
;; DeepSeek LLMClient Adapter & Deterministic Seeded RNG
;; ---------------------------------------------------------------------------

(defrecord DeepSeekLLMClient [opts]
  llm/LLMClient
  (complete [_ req-map]
    (let [res (deepseek/request-completion req-map opts)]
      {:ok? (boolean (:ok? res))
       :content (or (:content res) "")
       :cost (double (or (:cost res) 0.0))
       :error (:error res)})))

(s/fdef make-deepseek-client
  :args (s/cat :opts (s/? ::deepseek/client-opts))
  :ret ::llm/llm-client)
(defn make-deepseek-client
  "Creates an aethel.llm/LLMClient backed by live DeepSeek HTTP (deepseek-flash)."
  ([] (make-deepseek-client nil))
  ([opts] (->DeepSeekLLMClient (or opts {}))))

(s/fdef make-seeded-rng
  :args (s/cat :world-seed integer? :step nat-int?)
  :ret fn?)
(defn ^:pure make-seeded-rng
  "Returns a deterministic 0-indexed die RNG fn compatible with aethel.dice/roll-2d20.
  Uses a local counter inside the returned closure so consecutive calls within a
  single roll draw independent deterministic faces."
  [world-seed step]
  (let [idx (atom 0)]
    (fn [bound]
      (let [k (swap! idx inc)
            h (unchecked-multiply
                (bit-xor (long world-seed)
                         (unchecked-multiply (long (+ (* step 31) k)) 6364136223846793005))
                1442695040888963407)
            mixed (bit-xor h (unsigned-bit-shift-right h 31))]
        (int (Math/floorMod mixed (long bound)))))))

;; ---------------------------------------------------------------------------
;; Real Babashka SCI Allowlisted Sandbox Evaluator
;; ---------------------------------------------------------------------------

(s/fdef make-sci-evaluator
  :args (s/cat)
  :ret fn?)
(defn make-sci-evaluator
  "Returns a real org.babashka/sci evaluator fn compatible with aethel.codeact/eval-director-code.
  Exposes ONLY the allowlisted 16 bindings with zero JVM classes and explicit I/O denylist."
  []
  (fn [code-str sandbox-ctx]
    (let [sci-ctx (sci/init {:bindings (:bindings sandbox-ctx)
                             :classes {:allow []}
                             :deny (:deny sandbox-ctx)})]
      (sci/eval-string* sci-ctx code-str))))

;; ---------------------------------------------------------------------------
;; Zero-Trust Projection Audit & Validated Runtime Role Invocation
;; ---------------------------------------------------------------------------

(s/fdef safe-runtime-projection-node?
  :args (s/cat :node any? :depth nat-int?)
  :ret boolean?)
(defn- ^:pure safe-runtime-projection-node?
  "Recursively verifies a runtime scene projection contains zero raw dice, M/K/A,
  unintroduced :entity/name keys, or :dormant arcs."
  [node depth]
  (cond
    (> depth 20) false
    (= node :dormant) false
    (map? node)
    (and (every? (fn [[k v]]
                   (and (not (contains? runtime-forbidden-projection-keys k))
                        (safe-runtime-projection-node? k (inc depth))
                        (safe-runtime-projection-node? v (inc depth))))
                 node))
    (or (vector? node) (set? node) (seq? node))
    (every? #(safe-runtime-projection-node? % (inc depth)) node)
    :else true))

(s/fdef invoke-runtime-role
  :args (s/cat :llm-client ::llm/llm-client
               :role-kw keyword?
               :ctx map?
               :opts (s/? (s/nilable map?)))
  :ret map?)
(defn invoke-runtime-role
  "Invokes a runtime role through LLMClient with strict zero-regex EDN parsing,
  spec validation, Zero-Trust projection enforcement before :narrator-oracle,
  and bounded silent retries."
  ([llm-client role-kw ctx] (invoke-runtime-role llm-client role-kw ctx nil))
  ([llm-client role-kw ctx opts]
   (let [spec-entry (get runtime-role-prompts role-kw)]
     (when-not spec-entry
       (throw (ex-info "Unknown runtime role" {:kind :unknown-role :role role-kw})))
     (when (and (= role-kw :narrator-oracle)
                (not (and (map? (:scene ctx))
                          (safe-runtime-projection-node? (:scene ctx) 0))))
       (throw (ex-info "Unsafe scene projection blocked before :narrator-oracle"
                       {:kind :unsafe-projection :role role-kw})))
     (let [max-retries (long (or (:max-retries opts) default-max-turn-retries))]
       (loop [attempt 1
              errors []
              total-cost 0.0]
         (let [payload-map (if (seq errors)
                             (assoc ctx :retry-feedback (mapv #(select-keys % [:attempt :error :detail]) errors))
                             ctx)
               req {:role role-kw
                    :system-prompt (:system-prompt spec-entry)
                    :user-payload (pr-str payload-map)
                    :output-spec (:output-spec spec-entry)
                    :max-tokens (:max-tokens spec-entry)
                    :temperature (:temperature spec-entry)
                    :attempt attempt}
               resp (llm/complete llm-client req)
               cost' (+ total-cost (double (or (:cost resp) 0.0)))]
           (if-not (and (map? resp) (true? (:ok? resp)))
             (let [err {:attempt attempt :error (or (:error resp) :transport-error) :detail "Transport error"}
                   errs' (conj errors err)]
               (if (< attempt max-retries)
                 (recur (inc attempt) errs' cost')
                 {:ok? false :error (:error err) :attempts attempt :errors errs' :cost cost'}))
             (let [parsed (llm/parse-edn-response (:content resp) (:output-spec spec-entry))]
               (if (:ok? parsed)
                 {:ok? true :data (:data parsed) :attempts attempt :cost cost'}
                 (let [err {:attempt attempt :error (:error parsed) :detail (:detail parsed)}
                       errs' (conj errors err)]
                   (if (< attempt max-retries)
                     (recur (inc attempt) errs' cost')
                     {:ok? false :error (:error parsed) :attempts attempt :errors errs' :cost cost'})))))))))))

;; ---------------------------------------------------------------------------
;; World & Locale Materialization Helpers
;; ---------------------------------------------------------------------------

(s/fdef collect-active-locale-predicates
  :args (s/cat :world (s/nilable ::world/world))
  :ret (s/coll-of keyword? :kind vector?))
(defn ^:pure collect-active-locale-predicates
  "Extracts all unique :locale-tag predicate keywords referenced by registered
  conditional effects in world so Simula Active-Predicate Binder evaluates them
  once on locale materialization."
  [w]
  (if-not (map? w)
    []
    (letfn [(walk-expr [expr]
              (when (vector? expr)
                (let [[op & args] expr]
                  (case op
                    :locale-tag (when (keyword? (first args)) [(first args)])
                    (:all-of :any-of :not) (mapcat walk-expr args)
                    nil))))]
      (->> (:facts w)
           vals
           (keep :effect/when)
           (mapcat walk-expr)
           distinct
           sort
           vec))))

(s/fdef normalize-simplex
  :args (s/cat :sig (s/nilable map?))
  :ret map?)
(defn ^:pure normalize-simplex
  "Ensures an M/K/A simplex map has strictly positive weights summing to 1.0 and
  scale in [1.0, 10.0]."
  [sig]
  (let [rm (max 0.05 (double (or (:materia sig) 0.34)))
        rk (max 0.05 (double (or (:kinturgy sig) 0.33)))
        ra (max 0.05 (double (or (:aethel sig) 0.33)))
        tot (+ rm rk ra)
        m (/ rm tot)
        k (/ rk tot)
        a (- 1.0 (+ m k))
        sc (max 1.0 (min 10.0 (double (or (:scale sig) 3.0))))]
    {:materia m :kinturgy k :aethel a :scale sc}))

(s/fdef locale-candidate->eav-triples
  :args (s/cat :locale-cand map?
               :epoch-min nat-int?
               :companion-requested? boolean?
               :player-keepsakes (s/? (s/nilable (s/or :flag boolean? :matcher map?))))
  :ret vector?)
(defn ^:pure locale-candidate->eav-triples
  "Converts a Double-Critic-approved Simula locale candidate into aethel.world EAV triples.
  Only items matching explicit player-keepsakes ({:ids #{...} :labels #{...}}) from
  resolved dream seeds may be assigned :item/holder :player; all room furnishings,
  bedding, and stall goods remain owned by their NPC or loc-id."
  ([cand epoch-min companion-requested?]
   (locale-candidate->eav-triples cand epoch-min companion-requested? nil))
  ([cand epoch-min companion-requested? player-keepsakes]
   (let [loc-id (:id cand)
         sig (normalize-simplex (or (:algebra/sig cand) (:algebra-sig cand)))
         traits (set (or (:traits cand) #{}))
         anchors (vec (or (:anchors cand) []))
         base [[loc-id :entity/descriptor (:descriptor cand)]
               [loc-id :locale/tags traits]
               [loc-id :locale/anchors anchors]
               [loc-id :locale/materialized? true]
               [loc-id :locale/last-visited-min epoch-min]
               [loc-id :algebra/sig sig]]
         npc-ids (into #{} (keep :id) (or (:npcs cand) []))
         ks-ids (if (map? player-keepsakes) (or (:ids player-keepsakes) #{}) #{})
         ks-labels (if (map? player-keepsakes) (or (:labels player-keepsakes) #{}) #{})
         keepsake-match?
         (fn [it]
           (cond
             (true? player-keepsakes) (= :player (:holder it))
             (map? player-keepsakes)
             (let [lbl (some-> (or (:label it) (:descriptor it)) string/trim string/lower-case)]
               (boolean (or (contains? ks-ids (:id it))
                            (and (string? lbl) (contains? ks-labels lbl)))))
             :else false))
         npc-triples
         (mapcat
           (fn [npc]
             (let [nid (:id npc)
                   comp? (and companion-requested? (true? (:companion? npc)))]
               (cond-> [[nid :entity/name (:name npc)]
                        [nid :entity/descriptor (:descriptor npc)]
                        [nid :entity/pronouns (:pronouns npc)]
                        [nid :entity/location loc-id]
                        [nid :entity/status :alive]
                        [nid :npc/priorities (set (:priorities npc))]
                        [nid :npc/state :active]]
                 comp? (conj [nid :companion/status :present])
                 (seq (:aliases npc)) (conj [nid :entity/aliases (vec (:aliases npc))]))))
           (or (:npcs cand) []))
         item-triples
         (mapcat
           (fn [it]
             (let [iid (or (:id it) :item/keepsake)
                   raw-holder (:holder it)
                   holder (cond
                            (keepsake-match? it) :player
                            (and (keyword? raw-holder) (contains? npc-ids raw-holder)) raw-holder
                            (and (keyword? raw-holder) (not= raw-holder :player)) raw-holder
                            :else loc-id)]
               (cond-> [[iid :entity/descriptor (or (:label it) (:descriptor it) (name iid))]
                        [iid :entity/status :alive]
                        [iid :item/holder holder]]
                 (= holder loc-id) (conj [iid :entity/location loc-id]))))
           (or (:items cand) []))]
     (vec (concat base npc-triples item-triples)))))

(s/fdef normalize-dream-extraction-for-s4
  :args (s/cat :ext map?)
  :ret map?)
(defn ^:pure normalize-dream-extraction-for-s4
  "Normalizes a live :dream-weaver extraction map so it satisfies aethel.dream/record-choice
  and strips any stray non-item tokens (e.g. misplaced :confidence/:explicit keywords) from
  :inventory or :boons vectors."
  [ext]
  (let [axis (:axis ext)
        raw-val (:value ext)
        clean-val (case axis
                    :inventory
                    (if (coll? raw-val)
                      (vec (filter (fn [x]
                                     (or (and (map? x)
                                              (or (string? (:label x)) (string? (:descriptor x)) (keyword? (:id x))))
                                         (and (string? x) (not (string/blank? x)))))
                                   raw-val))
                      raw-val)
                    :boons
                    (if (coll? raw-val)
                      (vec (filter (fn [x]
                                     (or (map? x)
                                         (and (string? x) (not (string/blank? x)))))
                                   raw-val))
                      raw-val)
                    raw-val)]
    {:axis axis
     :value clean-val
     :confidence (if (contains? #{:explicit :impression :default} (:confidence ext))
                   (:confidence ext)
                   :explicit)}))

(s/fdef existing-entity-names
  :args (s/cat :world (s/nilable ::world/world))
  :ret set?)
(defn- ^:pure existing-entity-names
  "Collects all existing canonical entity names (including player :identity/name,
  :companion/name, :entity/name, and :entity/aliases) from world."
  [w]
  (if-not (map? w)
    #{}
    (reduce-kv (fn [acc _ attrs]
                 (cond-> acc
                   (string? (:entity/name attrs)) (conj (:entity/name attrs))
                   (string? (:identity/name attrs)) (conj (:identity/name attrs))
                   (string? (:companion/name attrs)) (conj (:companion/name attrs))
                   (coll? (:entity/aliases attrs)) (into (filter string? (:entity/aliases attrs)))))
               #{}
               (:facts w))))

(s/fdef materialize-locale-via-simula
  :args (s/cat :taxonomy ::simula/taxonomy
               :world (s/nilable ::world/world)
               :llm-client ::llm/llm-client
               :req-opts map?)
  :ret map?)
(defn materialize-locale-via-simula
  "Generates and Double-Critic-verifies a Simula :jit-locale node with Active-Predicate
  Binding, retrying silently with structured violation feedback up to 3 times."
  [taxonomy w llm-client {:keys [locale-id entailments resolved-seeds intent-hint
                                 foreground-focus max-retries companion-requested?
                                 allow-player-items?]}]
  (let [active-preds (collect-active-locale-predicates w)
        seed-player-name (get-in resolved-seeds [:identity :name])
        existing-names (cond-> (existing-entity-names w)
                         (and (string? seed-player-name) (not (string/blank? seed-player-name)))
                         (conj seed-player-name))
        sibling-sets (vec (keep :traits (vals (get-in taxonomy [:simula/axes :geography]))))
        exp-req (simula/build-expansion-request
                  taxonomy
                  (cond-> {:mode :jit-locale
                           :axis :geography
                           :existing-siblings sibling-sets
                           :active-predicates active-preds}
                    entailments (assoc :entailments entailments)))
        retries (long (or max-retries default-max-turn-retries))]
    (loop [attempt 1
           violations []
           cost 0.0]
      (let [ctx (cond-> (assoc exp-req
                               :requested-locale-id locale-id
                               :existing-names (vec (sort existing-names))
                               :intent-hint (or intent-hint "Waking locale grounded in seeds"))
                  resolved-seeds (assoc :resolved-seeds resolved-seeds)
                  foreground-focus (assoc :foreground-focus foreground-focus)
                  (seq violations) (assoc :prior-critic-violations violations))
            resp (invoke-runtime-role llm-client :simula-weaver ctx {:max-retries 2})
            cost' (+ cost (double (or (:cost resp) 0.0)))]
        (if-not (:ok? resp)
          {:ok? false :error (:error resp) :violations violations :cost cost'}
          (let [raw-cand (:data resp)
                sig (normalize-simplex (or (:algebra/sig raw-cand) (:algebra-sig raw-cand)))
                simula-sig (assoc sig :m (:materia sig) :k (:kinturgy sig) :a (:aethel sig))
                cand (assoc raw-cand
                            :id (or locale-id (:id raw-cand))
                            :kind :locale
                            :axis :geography
                            :algebra/sig sig
                            :algebra-sig simula-sig
                            :mka simula-sig)
                critic-ctx (cond-> {:existing-names existing-names
                                    :sibling-trait-sets sibling-sets}
                             entailments (assoc :entailments entailments)
                             foreground-focus (assoc :foreground-focus foreground-focus))
                commit-res (simula/commit-simula-node taxonomy cand critic-ctx)]
            (if (:committed? commit-res)
              (let [bound (when (seq (:predicate-verdicts cand))
                            (simula/bind-active-predicates (:id cand) (:predicate-verdicts cand)))
                    ;; Ensure bound predicate tags merge directly into locale tags!
                    bound-tags (into #{}
                                     (comp (filter :holds?) (map :predicate))
                                     (or (:predicate-verdicts cand) []))
                    cand' (update cand :traits #(cset/union (set %) bound-tags))
                    epoch-min (or (get-in w [:facts :world/clock :clock/epoch-min]) 420)
                    ks-matcher (when allow-player-items?
                                 (let [inv (or (:inventory resolved-seeds) [])]
                                   {:ids (into #{} (keep #(when (map? %) (:id %))) inv)
                                    :labels (into #{}
                                                  (keep #(cond
                                                           (and (map? %) (string? (:label %)))
                                                           (string/lower-case (string/trim (:label %)))
                                                           (string? %)
                                                           (string/lower-case (string/trim %))))
                                                  inv)}))
                    eav-triples (locale-candidate->eav-triples
                                  cand' epoch-min (boolean companion-requested?)
                                  ks-matcher)]
                {:ok? true
                 :taxonomy (:taxonomy commit-res)
                 :candidate cand'
                 :eav-triples eav-triples
                 :hierarchy-derivations (or (:hierarchy-derivations bound) [])
                 :verdict (:verdict commit-res)
                 :attempts attempt
                 :cost cost'})
              (let [v-list (mapv :reason (get-in commit-res [:verdict :violations]))]
                (if (< attempt retries)
                  (recur (inc attempt) v-list cost')
                  {:ok? false
                   :error :simula-critic-rejected
                   :violations v-list
                   :verdict (:verdict commit-res)
                   :cost cost'})))))))))

;; ---------------------------------------------------------------------------
;; 16-Function Live Sandbox Bindings (Atomic Turn-Local Cell)
;; ---------------------------------------------------------------------------

(s/fdef build-turn-sandbox-bindings
  :args (s/cat :turn-atom #(instance? clojure.lang.IAtom %)
               :llm-client ::llm/llm-client
               :opts (s/nilable map?))
  :ret map?)
(defn build-turn-sandbox-bindings
  "Constructs the exact 16 allowlisted preloaded Clojure functions operating
  over turn-atom (an isolated snapshot cell discarded cleanly on rollback)."
  [turn-atom llm-client opts]
  (let [record-call! (fn [kw] (swap! turn-atom update :fired conj kw))
        sync-world! (fn [prev-w next-w]
                      (let [prev-sess (:odoyle @turn-atom)
                            next-sess (if prev-sess
                                        (odoyle/sync-world-delta prev-sess prev-w next-w)
                                        (odoyle/world->session next-w))]
                        (swap! turn-atom assoc :world next-w :odoyle next-sess)
                        next-w))]
    {'perceive-scene
     (fn []
       (record-call! :perceive-scene)
       (let [{:keys [odoyle world]} @turn-atom]
         (odoyle/project-scene-via-odoyle odoyle world)))

     'query-facts
     (fn
       ([]
        (record-call! :query-facts)
        (let [{:keys [odoyle world]} @turn-atom]
          (odoyle/query-engine-state odoyle world)))
       ([eid]
        (record-call! :query-facts)
        (get-in (:world @turn-atom) [:facts eid]))
       ([eid attr]
        (record-call! :query-facts)
        (get-in (:world @turn-atom) [:facts eid attr])))

     'recall-entity
     (fn [entity-ref]
       (record-call! :recall-entity)
       (world/recall-entity (:world @turn-atom) entity-ref))

     'recall-arc
     (fn [arc-kw]
       (record-call! :recall-arc)
       (world/recall-arc (:world @turn-atom) arc-kw))

     'assert-fact!
     (fn [eid attr val]
       (record-call! :assert-fact!)
       (let [prev-w (:world @turn-atom)
             next-w (world/assert-fact prev-w eid attr val)]
         (sync-world! prev-w next-w)
         {:ok? true :eid eid :attr attr}))

     'retract-fact!
     (fn [eid attr]
       (record-call! :retract-fact!)
       (let [prev-w (:world @turn-atom)
             next-w (world/retract-fact prev-w eid attr)]
         (sync-world! prev-w next-w)
         {:ok? true :eid eid :attr attr}))

     'fire-rules!
     (fn []
       (record-call! :fire-rules!)
       (let [prev-w (:world @turn-atom)
             res (world/fire-rules prev-w)]
         (sync-world! prev-w (:world res))
         (:derived res)))

     'propose-transition!
     (fn [delta]
       (record-call! :propose-transition!)
       (let [prev-w (:world @turn-atom)
             res (world/propose-transition prev-w delta)]
         (if (:accepted? res)
           (do
             (sync-world! prev-w (:world res))
             {:accepted? true :derived (:derived res) :violations []})
           (do
             (swap! turn-atom update :transition-violations into (:violations res))
             {:accepted? false :violations (:violations res)}))))

     'expand-taxonomy!
     (fn [params]
       (record-call! :expand-taxonomy!)
       (simula/build-expansion-request (:taxonomy @turn-atom) params))

     'materialize-locale!
     (fn materialize-locale!
       ([locale-id] (materialize-locale! locale-id {}))
       ([locale-id hint-map]
        (record-call! :materialize-locale!)
        (let [st @turn-atom
              w (:world st)
              existing-loc (get-in w [:facts locale-id])]
          (if (true? (:locale/materialized? existing-loc))
            ;; Preserve existing canonical locale & run lazy off-screen catch-up!
            (let [now-min (or (get-in w [:facts :world/clock :clock/epoch-min]) 420)
                  loc-npcs (vec (for [[eid attrs] (:facts w)
                                      :when (and (not= eid :player)
                                                 (= locale-id (:entity/location attrs))
                                                 (not= :dead (:entity/status attrs))
                                                 (not= :destroyed (:entity/status attrs)))]
                                  {:id eid
                                   :name (:entity/name attrs)
                                   :descriptor (:entity/descriptor attrs)
                                   :priorities (:npc/priorities attrs)}))
                  raw-sig (:algebra/sig existing-loc)
                  sim-sig (when (map? raw-sig)
                            (let [nsig (normalize-simplex raw-sig)]
                              {:m (:materia nsig) :k (:kinturgy nsig) :a (:aethel nsig) :scale (:scale nsig)}))
                  plan (simula/plan-lazy-catchup
                         {:locale/path locale-id
                          :locale/materialized? true
                          :locale/last-visited-min (:locale/last-visited-min existing-loc)
                          :locale/npcs loc-npcs
                          :locale/algebra-sig sim-sig}
                         now-min)]
              {:ok? true
               :already-materialized? true
               :locale-id locale-id
               :traits (or (:locale/tags existing-loc) #{})
               :lazy-catchup plan})
            (let [focus (get-in w [:facts :player :player/foreground-focus])
                  res (materialize-locale-via-simula
                        (:taxonomy st)
                        w
                        llm-client
                        {:locale-id locale-id
                         :intent-hint (or (:hint hint-map) (str "Materialize " (name locale-id)))
                         :foreground-focus focus
                         :companion-requested? false
                         :allow-player-items? false})]
              (swap! turn-atom update :cost + (double (or (:cost res) 0.0)))
              (if (:ok? res)
                (let [w1 (reduce (fn [acc [child parent]]
                                   (try (world/derive-tag acc child parent)
                                        (catch Exception _ acc)))
                                 w
                                 (:hierarchy-derivations res))
                      extra-tags (when (set? (:tags hint-map))
                                   [[locale-id :locale/tags
                                     (cset/union (set (get-in res [:candidate :traits]))
                                                 (:tags hint-map))]])
                      w2 (reduce (fn [acc [e a v]] (world/assert-fact acc e a v))
                                 w1
                                 (concat (:eav-triples res) extra-tags))]
                  (swap! turn-atom assoc :taxonomy (:taxonomy res))
                  (sync-world! w w2)
                  {:ok? true :locale-id locale-id :traits (get-in res [:candidate :traits])})
                {:ok? false :violations (:violations res)}))))))

     'deepen-entity!
     (fn [entity-ref attrs-map]
       (record-call! :deepen-entity!)
       (let [prev-w (:world @turn-atom)
             eid (or (world/resolve-entity prev-w entity-ref) entity-ref)
             next-w (reduce-kv (fn [acc k v] (world/assert-fact acc eid k v))
                               prev-w
                               (or attrs-map {}))]
         (sync-world! prev-w next-w)
         {:ok? true :eid eid}))

     'critic-verify
     (fn [candidate ctx]
       (record-call! :critic-verify)
       (simula/evaluate-double-critic candidate ctx))

     'resolve-stakes
     (fn [action-ctx]
       (record-call! :resolve-stakes)
       (let [st @turn-atom
             w (:world st)
             effects (world/evaluate-effects w)
             effect-mods (:modifiers effects)
             actor-sig (or (:actor-sig action-ctx)
                           (get-in w [:facts :player :algebra/sig]))
             target-sig (:target-sig action-ctx)
             coupling (or (:algebra-coupling action-ctx)
                          (when (and (map? actor-sig) (map? target-sig))
                            (algebra/coupling-summary
                              (normalize-simplex actor-sig)
                              (normalize-simplex target-sig))))
             all-mods (vec (concat (or (:modifiers action-ctx) []) effect-mods))
             step (:rng-step st)
             rng (make-seeded-rng (:world-seed st) step)
             ctx' (cond-> (assoc (or action-ctx {}) :modifiers all-mods)
                    coupling (assoc :algebra-coupling coupling))
             res (dice/resolve-action ctx' rng)]
         (swap! turn-atom assoc
                :rng-step (inc step)
                :last-stakes res
                :last-coupling coupling)
         (let [band (:outcome-band res)]
           {:rolled? (:rolled? res)
            :outcome-band band
            :succeeded? (contains? #{:clean-triumph :hard-won-with-complication :solid-success :quiet-edge :uncontested} band)
            :mixed? (contains? #{:dramatic-clash :tense-stalemate :setback-with-silver-lining} band)
            :failed? (contains? #{:catastrophic-folly :costly-mishap :narrow-setback} band)
            :narrative-cues (:narrative-cues res)
            :active-effect-cues (:sensory-cues effects)})))

     'record-dream-choice!
     (fn [extraction]
       (record-call! :record-dream-choice!)
       (let [next-d (dream/record-choice (:dream @turn-atom)
                                         (normalize-dream-extraction-for-s4 extraction))]
         (swap! turn-atom assoc :dream next-d)
         next-d))

     'wake-up!
     (fn []
       (record-call! :wake-up!)
       (dream/wake-up (:dream @turn-atom)))

     'invoke-role
     (fn [role-kw ctx]
       (record-call! :invoke-role)
       (let [res (invoke-runtime-role llm-client role-kw ctx opts)]
         (swap! turn-atom update :cost + (double (or (:cost res) 0.0)))
         res))}))

;; ---------------------------------------------------------------------------
;; Public Headless Session Lifecycle API
;; ---------------------------------------------------------------------------

(s/fdef new-session
  :args (s/cat :opts (s/? (s/nilable map?)))
  :ret map?)
(defn new-session
  "Creates a fresh headless Aethel RPG Engine v2 session starting at Beat 1 of
  the 5-beat sensory fever dream."
  ([] (new-session nil))
  ([opts]
   (let [seed (long (or (:world-seed opts) 42))
         comp-lvl (long (or (:complexification-level opts) 3))]
     {:session/phase :fever-dream
      :session/turn 0
      :session/world-seed seed
      :session/dream (dream/new-dream-state {:world-seed seed})
      :session/taxonomy (simula/new-taxonomy {:complexification-level comp-lvl
                                              :world-seed seed})
      :session/world nil
      :session/odoyle nil
      :session/wake-bundle nil
      :session/recent-prose []
      :session/event-log []
      :session/rng-step 0
      :session/critic-enabled? (if (contains? opts :critic-enabled?)
                                 (boolean (:critic-enabled? opts))
                                 true)
      :session/max-retries (long (or (:max-retries opts) default-max-turn-retries))
      :session/llm-client (or (:llm-client opts) (make-deepseek-client (:deepseek-opts opts)))
      :session/eval-fn (or (:eval-fn opts) (make-sci-evaluator))
      :session/stats {:llm-cost 0.0 :rollbacks 0 :turns 0}})))

(s/fdef append-recent-prose
  :args (s/cat :prose-vec vector? :text string?)
  :ret vector?)
(defn- ^:pure append-recent-prose
  "Appends text to the rolling Tier-3 prose window capped to max-recent-prose-turns."
  [prose-vec text]
  (let [v (conj (vec prose-vec) text)]
    (if (> (count v) max-recent-prose-turns)
      (subvec v (- (count v) max-recent-prose-turns))
      v)))

(s/fdef open-session!
  :args (s/cat :session map?)
  :ret map?)
(defn open-session!
  "Renders the Beat-1 sensory fever-dream opening via :dream-weaver without
  collecting player input yet."
  [session]
  (let [cue (dream/beat-cue (:session/dream session))
        resp (invoke-runtime-role
               (:session/llm-client session)
               :dream-weaver
               {:beat-cue cue
                :recent-prose []
                :player-input nil
                :instruction "Open Beat 1 of the sensory fever dream with heat-haze and a warped reflection. Invite an organic response without menus."})]
    (if-not (:ok? resp)
      {:ok? false :session session :error (:error resp) :errors (:errors resp)}
      (let [prose (get-in resp [:data :prose])
            next-sess (-> session
                          (update :session/recent-prose append-recent-prose prose)
                          (update-in [:session/stats :llm-cost] + (:cost resp)))]
        {:ok? true
         :session next-sess
         :channel-a prose
         :channel-b {:phase :fever-dream :beat (:beat cue) :turn 0 :cost (:cost resp)}}))))

(s/fdef known-locales-map
  :args (s/cat :w (s/nilable ::world/world))
  :ret map?)
(defn ^:pure known-locales-map
  "Returns a compact map of {locale-id descriptor} for all materialized locales."
  [w]
  (if-not (map? w)
    {}
    (reduce-kv (fn [acc eid attrs]
                 (if (true? (:locale/materialized? attrs))
                   (assoc acc eid (or (:entity/descriptor attrs) (name eid)))
                   acc))
               {}
               (:facts w))))

(s/fdef player-held-items
  :args (s/cat :w (s/nilable ::world/world))
  :ret vector?)
(defn ^:pure player-held-items
  "Returns narrator-safe descriptors of all non-destroyed items held by :player."
  [w]
  (if-not (map? w)
    []
    (->> (:facts w)
         (filter (fn [[eid attrs]]
                   (and (not= eid :player)
                        (= :player (:item/holder attrs))
                        (not= :destroyed (:entity/status attrs)))))
         (sort-by (fn [[eid _]] (pr-str eid)))
         (mapv (fn [[eid attrs]]
                 (let [spec-val (:item/spec attrs)
                       desc (or (:entity/descriptor attrs)
                                (when (map? spec-val) (or (:label spec-val) (:descriptor spec-val)))
                                (when (string? spec-val) spec-val)
                                (name eid))]
                   {:id eid
                    :descriptor desc
                    :equipped? (boolean (:item/equipped? attrs))}))))))

(s/fdef locale-available-items
  :args (s/cat :w (s/nilable ::world/world))
  :ret vector?)
(defn ^:pure locale-available-items
  "Returns non-destroyed items located in the player's current locale or held by
  NPCs currently present in that locale (excluding items already held by :player)."
  [w]
  (if-not (map? w)
    []
    (let [loc (get-in w [:facts :player :player/location])
          present-npcs (into #{}
                             (keep (fn [[eid attrs]]
                                     (when (and (not= eid :player)
                                                (= loc (:entity/location attrs))
                                                (not= :dead (:entity/status attrs))
                                                (not= :destroyed (:entity/status attrs)))
                                       eid)))
                             (:facts w))]
      (->> (:facts w)
           (filter (fn [[eid attrs]]
                     (let [h (:item/holder attrs)]
                       (and (not= eid :player)
                            (some? h)
                            (not= :player h)
                            (not= :destroyed (:entity/status attrs))
                            (or (= h loc) (contains? present-npcs h))))))
           (sort-by (fn [[eid _]] (pr-str eid)))
           (mapv (fn [[eid attrs]]
                   {:id eid
                    :holder (:item/holder attrs)
                    :descriptor (or (:entity/descriptor attrs) (name eid))}))))))

(s/fdef open-commitments-list
  :args (s/cat :w (s/nilable ::world/world))
  :ret vector?)
(defn ^:pure open-commitments-list
  "Returns all open commitments {:id :summary :due-epoch-min} sorted by deadline."
  [w]
  (if-not (map? w)
    []
    (->> (:facts w)
         (filter (fn [[_ attrs]] (= :open (:commitment/status attrs))))
         (sort-by (fn [[eid attrs]] [(or (:commitment/due-epoch-min attrs) Long/MAX_VALUE) (pr-str eid)]))
         (mapv (fn [[eid attrs]]
                 {:id eid
                  :summary (or (:commitment/summary attrs) (name eid))
                  :due-epoch-min (:commitment/due-epoch-min attrs)})))))

(s/fdef record-spoken-names-and-motifs
  :args (s/cat :w ::world/world :narr-data map?)
  :ret ::world/world)
(defn- ^:pure record-spoken-names-and-motifs
  "Resolves any :spoken-names from narrator-oracle against existing entities in
  world, permanently marking [:knows :player eid] :knowledge/name-known? true,
  and persists :new-motifs directly into :world/meta :world/motifs without
  double-incrementing the world turn counter."
  [w narr-data]
  (let [w1 (reduce (fn [acc spoken]
                     (if-let [eid (and (string? spoken)
                                       (not (string/blank? spoken))
                                       (world/resolve-entity acc spoken))]
                       (if (and (not= eid :player)
                                (not (true? (get-in acc [:facts [:knows :player eid] :knowledge/name-known?]))))
                         (world/assert-fact acc [:knows :player eid] :knowledge/name-known? true)
                         acc)
                       acc))
                   w
                   (or (:spoken-names narr-data) []))
        motifs (vec (filter #(and (string? %) (not (string/blank? %)))
                            (or (:new-motifs narr-data) [])))]
    (if (seq motifs)
      (let [cur (vec (or (get-in w1 [:facts :world/meta :world/motifs]) []))
            merged (vec (take-last 16 (into cur motifs)))]
        (world/assert-fact w1 :world/meta :world/motifs merged))
      w1)))

(s/fdef build-director-scene-packet
  :args (s/cat :odoyle-sess ::odoyle/odoyle-session :world ::world/world)
  :ret map?)
(defn- ^:pure build-director-scene-packet
  "Builds the scene packet for :codeact-director, keeping entity :id refs intact
  so the director can target NPCs and items precisely in sandbox Clojure code."
  [odoyle-sess w]
  (let [proj (odoyle/project-scene-via-odoyle odoyle-sess w)
        known-self (get-in w [:facts :player :player/known-self])
        self-name (when (contains? (or known-self #{}) :name)
                    (get-in w [:facts :player :identity/name]))
        self-pronouns (get-in w [:facts :player :identity/pronouns])]
    (-> (select-keys proj
                     [:location :location-path :play-scale :clock :player
                      :present :arcs :player/foreground-focus :active-effect-cues
                      :npc-frictions :due-commitments :anchors :recent-beats
                      :avoid-echoes])
        (assoc :held-items (player-held-items w)
               :open-commitments (open-commitments-list w))
        (update :present
                (fn [entries]
                  (mapv (fn [entry]
                          (let [prn (when-let [eid (:id entry)]
                                      (get-in w [:facts eid :entity/pronouns]))]
                            (cond-> entry
                              (string? prn) (assoc :pronouns prn))))
                        entries)))
        (update :player (fn [p]
                          (cond-> p
                            (string? self-name) (assoc :known-name self-name)
                            (string? self-pronouns) (assoc :pronouns self-pronouns)))))))

(s/fdef build-narrator-scene-packet
  :args (s/cat :odoyle-sess ::odoyle/odoyle-session :world ::world/world)
  :ret map?)
(defn ^:pure build-narrator-scene-packet
  "Builds the strictly narrator-safe Zero-Trust scene packet from O'Doyle + world,
  stripping :id from any unintroduced NPC (:known-name nil) so canonical names
  can never leak through keyword IDs to :narrator-oracle."
  [odoyle-sess w]
  (let [base (build-director-scene-packet odoyle-sess w)]
    (update base :present
            (fn [entries]
              (mapv (fn [entry]
                      (if (some? (:known-name entry))
                        entry
                        (dissoc entry :id)))
                    entries)))))

(s/fdef verify-prose-with-critic
  :args (s/cat :session map? :scene map? :narrator-out map? :player-input string? :extra (s/? (s/nilable map?)))
  :ret map?)
(defn- verify-prose-with-critic
  "Runs pure EDN contracts/valid-narrator-output? and (when enabled) the zero-regex
  Semantic Critic (:precommit-critic :semantic-prose-judge)."
  ([session scene narrator-out player-input]
   (verify-prose-with-critic session scene narrator-out player-input nil))
  ([session scene narrator-out player-input extra]
   (let [player-known (get-in scene [:player :known-name])
         known-names (cond-> (into #{} (keep :known-name) (:present scene))
                       (string? player-known) (conj player-known))
         known-plus-spoken (into known-names (:spoken-names narrator-out))
         edn-ok? (contracts/valid-narrator-output? narrator-out known-plus-spoken)]
     (if-not edn-ok?
       {:ok? false
        :error :invalid-narrator-output
        :violations ["Narrator EDN failed structural contract"]
        :cost 0.0}
       (if-not (:session/critic-enabled? session)
         {:ok? true :verdict {:ok? true :verdict :approve :violations []} :cost 0.0}
         (let [critic-ctx (cond-> {:mode :semantic-prose-judge
                                   :scene scene
                                   :player-input player-input
                                   :known-names (vec (sort known-names))
                                   :amnesia-locked? true
                                   :foreground-focus (:player/foreground-focus scene)
                                   :narrative (:narrative narrator-out)
                                   :spoken-names (:spoken-names narrator-out)
                                   :new-motifs (:new-motifs narrator-out)}
                            (:event-summary extra) (assoc :event-summary (:event-summary extra))
                            (:outcome-band extra) (assoc :outcome-band (:outcome-band extra)))
               resp (invoke-runtime-role (:session/llm-client session) :precommit-critic critic-ctx {:max-retries 2})]
           (if-not (:ok? resp)
             {:ok? false
              :error (:error resp)
              :violations ["Semantic critic returned invalid verdict"]
              :cost (double (or (:cost resp) 0.0))}
             (let [v (:data resp)]
               (if (:ok? v)
                 {:ok? true :verdict v :cost (:cost resp)}
                 {:ok? false
                  :error :critic-rejected
                  :violations (mapv #(if (map? %) (:reason %) (str %)) (:violations v))
                  :verdict v
                  :cost (:cost resp)})))))))))

(s/fdef wake-and-materialize!
  :args (s/cat :session map? :next-dream ::dream/dream-state :player-input string?)
  :ret map?)
(defn- wake-and-materialize!
  "Executes the terminal fever-dream wake-up transition: compiles S4 seeds &
  Invariant #9 entailments, runs Simula Double-Critic locale materialization,
  initializes aethel.world + real O'Doyle RETE session, and narrates Turn 1."
  [session next-dream player-input]
  (let [wake-bundle (dream/wake-up next-dream)
        resolved (:resolved-seeds wake-bundle)
        entailments (:entailments wake-bundle)
        comp-req? (and (some? (:companion resolved)) (not= :none (:companion resolved)))
        loc-res (materialize-locale-via-simula
                  (:session/taxonomy session)
                  nil
                  (:session/llm-client session)
                  {:locale-id :loc/waking-room
                   :entailments entailments
                   :resolved-seeds resolved
                   :companion-requested? comp-req?
                   :allow-player-items? true
                   :intent-hint "Turn-1 waking room satisfying all fever-dream entailments"
                   :max-retries (:session/max-retries session)})]
    (if-not (:ok? loc-res)
      {:ok? false :session session :error (:error loc-res) :violations (:violations loc-res)}
      (let [waking-loc-id (get-in loc-res [:candidate :id])
            simula-player-items (into #{}
                                      (keep (fn [[e a v]] (when (and (= a :item/holder) (= v :player)) e)))
                                      (:eav-triples loc-res))
            simula-item-labels (into #{}
                                     (keep #(when (and (contains? simula-player-items (:id %))
                                                       (string? (:label %)))
                                              (string/lower-case (string/trim (:label %)))))
                                     (get-in loc-res [:candidate :items]))
            ;; Map S4 seed-facts (:entity/posture -> :player/posture, :item/owner -> :item/holder)
            ;; and deduplicate dream keepsake triples already materialized as player-held by Simula
            skip-keepsake-eids (into #{}
                                     (keep (fn [[e a v]]
                                             (when (and (= a :item/spec)
                                                        (map? v)
                                                        (or (contains? simula-player-items (:id v))
                                                            (and (string? (:label v))
                                                                 (contains? simula-item-labels
                                                                            (string/lower-case (string/trim (:label v)))))))
                                               e)))
                                     (:seed-facts wake-bundle))
            normalized-seed-facts
            (vec (mapcat (fn [[e a v]]
                           (cond
                             (contains? skip-keepsake-eids e) []
                             (and (= e :player) (= a :entity/posture)) [[:player :player/posture v]]
                             (= a :item/owner) [[e :item/holder v] [e :entity/status :alive]]
                             (and (= a :item/spec) (map? v) (string? (:label v)))
                             [[e :item/spec v] [e :entity/descriptor (:label v)]]
                             :else [[e a v]]))
                         (:seed-facts wake-bundle)))
            ;; If player had hidden OP boon, seed a dormant background arc to verify Inv #10 isolation!
            hidden-boon? (boolean (some :hidden? (:boons resolved)))
            dormant-facts (if hidden-boon?
                            [[:arc/hidden-boon-rumor :arc/state :dormant]
                             [:arc/hidden-boon-rumor :arc/summary "Unawakened rumor of hidden power"]]
                            [])
            player-loc-facts [[:player :player/location waking-loc-id]
                              [:world/meta :world/play-scale :intimate]]
            all-facts (vec (concat normalized-seed-facts
                                   (:eav-triples loc-res)
                                   dormant-facts
                                   player-loc-facts))
            w0 (world/new-world {:epoch-min 420
                                 :world-seed (:session/world-seed session)
                                 :seed-facts all-facts})
            w1 (reduce (fn [acc [c p]]
                         (try (world/derive-tag acc c p)
                              (catch Exception _ acc)))
                       w0
                       (:hierarchy-derivations loc-res))
            od-sess (odoyle/world->session w1)
            scene (build-narrator-scene-packet od-sess w1)
            max-r (long (or (:session/max-retries session) default-max-turn-retries))]
        (loop [attempt 1
               prior-v []
               narr-cost 0.0]
          (let [narr-res (invoke-runtime-role
                           (:session/llm-client session)
                           :narrator-oracle
                           {:scene scene
                            :event-summary "The fever finally breaks. You wake with permanent retrograde amnesia in the exact surroundings entailed by your fever dream."
                            :narrative-cues {:outcome-band :uncontested
                                             :intensity-tier :moderate
                                             :friction-present? false
                                             :physics-cue :none}
                            :recent-prose (:session/recent-prose session)
                            :player-input player-input
                            :prior-violations prior-v})
                c1 (+ narr-cost (double (or (:cost narr-res) 0.0)))]
            (if-not (:ok? narr-res)
              (if (< attempt max-r)
                (recur (inc attempt) (conj prior-v (str "Narrator error: " (:error narr-res))) c1)
                {:ok? false :session session :error (:error narr-res) :violations [(:detail (first (:errors narr-res)))]})
              (let [narr-data (:data narr-res)
                    critic-res (verify-prose-with-critic session scene narr-data player-input)
                    c2 (+ c1 (double (or (:cost critic-res) 0.0)))]
                (if-not (:ok? critic-res)
                  (if (< attempt max-r)
                    (recur (inc attempt) (into prior-v (:violations critic-res)) c2)
                    {:ok? false :session session :error (:error critic-res) :violations (into prior-v (:violations critic-res))})
                  (let [w-committed (record-spoken-names-and-motifs w1 narr-data)
                        od-committed (odoyle/sync-world-delta od-sess w1 w-committed)
                        total-cost (+ (:cost loc-res) c2)
                        next-turn (inc (:session/turn session))
                        next-sess (-> session
                                      (assoc :session/phase :awake
                                             :session/turn next-turn
                                             :session/dream next-dream
                                             :session/taxonomy (:taxonomy loc-res)
                                             :session/world w-committed
                                             :session/odoyle od-committed
                                             :session/wake-bundle wake-bundle)
                                      (update :session/recent-prose append-recent-prose (:narrative narr-data))
                                      (update-in [:session/stats :llm-cost] + total-cost)
                                      (update-in [:session/stats :turns] inc)
                                      (update :session/event-log conj
                                              {:turn next-turn
                                               :phase :wake-transition
                                               :input player-input
                                               :entailments entailments
                                               :locale-traits (get-in loc-res [:candidate :traits])
                                               :critic (:verdict critic-res)}))]
                    {:ok? true
                     :session next-sess
                     :channel-a (:narrative narr-data)
                     :channel-b {:phase :awake
                                 :turn next-turn
                                 :woke-up? true
                                 :attempts attempt
                                 :rollbacks (dec attempt)
                                 :rollback-reasons prior-v
                                 :entailments entailments
                                 :locale-traits (get-in loc-res [:candidate :traits])
                                 :entailment-check (contracts/check-entailments
                                                     entailments
                                                     (get-in loc-res [:candidate :traits]))
                                 :odoyle-summary (odoyle/query-engine-state od-committed w-committed)
                                 :critic (:verdict critic-res)
                                 :cost total-cost}}))))))))))

(s/fdef step-dream-turn!
  :args (s/cat :session map? :player-input ::non-blank-str)
  :ret map?)
(defn- step-dream-turn!
  "Steps one fever-dream turn through :dream-weaver and S4 dream state machine,
  supplying both :answering-beat-cue and :next-beat-cue so prose advances smoothly
  into the next sensory beat every turn."
  [session player-input]
  (let [dream-st (:session/dream session)
        cue (dream/beat-cue dream-st)
        next-cue (when (< (:dream/beat dream-st) 5)
                   (dream/beat-cue (assoc dream-st :dream/beat (inc (:dream/beat dream-st)))))
        resp (invoke-runtime-role
               (:session/llm-client session)
               :dream-weaver
               (cond-> {:beat-cue cue
                        :answering-beat-cue cue
                        :recent-prose (:session/recent-prose session)
                        :player-input player-input}
                 next-cue (assoc :next-beat-cue next-cue)))]
    (if-not (:ok? resp)
      {:ok? false :session session :error (:error resp) :errors (:errors resp)}
      (let [raw-out (:data resp)
            norm-exts (mapv normalize-dream-extraction-for-s4 (:extractions raw-out))
            next-dream (dream/apply-dream-turn
                         dream-st
                         {:extractions norm-exts
                          :wake-now (boolean (:wake-now raw-out))
                          :prose (:prose raw-out)})
            sess-mid (-> session
                         (assoc :session/dream next-dream)
                         (update-in [:session/stats :llm-cost] + (:cost resp)))]
        (if (= :ready-to-wake (:dream/phase next-dream))
          (wake-and-materialize! sess-mid next-dream player-input)
          (let [next-turn (inc (:session/turn session))
                next-sess (-> sess-mid
                              (assoc :session/turn next-turn)
                              (update :session/recent-prose append-recent-prose (:prose raw-out))
                              (update-in [:session/stats :turns] inc)
                              (update :session/event-log conj
                                      {:turn next-turn
                                       :phase :fever-dream
                                       :beat (:dream/beat next-dream)
                                       :input player-input
                                       :extractions norm-exts}))]
            {:ok? true
             :session next-sess
             :channel-a (:prose raw-out)
             :channel-b {:phase :fever-dream
                         :turn next-turn
                         :beat (:dream/beat next-dream)
                         :recorded (:dream/recorded next-dream)
                         :remaining (:dream/remaining next-dream)
                         :cost (:cost resp)}}))))))

(s/fdef step-awake-turn!
  :args (s/cat :session map? :player-input ::non-blank-str)
  :ret map?)
(defn- step-awake-turn!
  "Executes one atomic open-world turn through :codeact-director, real Babashka
  SCI sandbox, O'Doyle RETE sync, Zero-Trust projection, :narrator-oracle, and
  Semantic Critic with full immutable snapshot rollback on any violation."
  [session player-input]
  (let [max-retries (:session/max-retries session)
        llm-client (:session/llm-client session)
        eval-fn (:session/eval-fn session)
        w0 (:session/world session)
        od0 (:session/odoyle session)
        tax0 (:session/taxonomy session)
        rng0 (:session/rng-step session)
        scene0 (build-director-scene-packet od0 w0)
        summary0 (odoyle/query-engine-state od0 w0)]
    (loop [attempt 1
           prior-violations []
           total-cost 0.0
           rollbacks 0]
      (let [turn-atom (atom {:world w0
                             :odoyle od0
                             :taxonomy tax0
                             :dream (:session/dream session)
                             :world-seed (:session/world-seed session)
                             :rng-step rng0
                             :fired []
                             :transition-violations []
                             :last-stakes nil
                             :last-coupling nil
                             :cost 0.0})
            dir-ctx {:scene scene0
                     :odoyle-summary (dissoc summary0 :dormant-arcs)
                     :known-locales (known-locales-map w0)
                     :held-items (player-held-items w0)
                     :locale-items (locale-available-items w0)
                     :open-commitments (open-commitments-list w0)
                     :recent-prose (:session/recent-prose session)
                     :player-input player-input
                     :attempt attempt
                     :prior-violations prior-violations}
            dir-res (invoke-runtime-role llm-client :codeact-director dir-ctx {:max-retries 2})
            cost1 (+ total-cost (double (or (:cost dir-res) 0.0)))]
        (if-not (:ok? dir-res)
          (let [v [(str "Director EDN error: " (name (or (:error dir-res) :unknown)))]]
            (if (< attempt max-retries)
              (recur (inc attempt) (into prior-violations v) cost1 (inc rollbacks))
              {:ok? false :session session :error (:error dir-res) :violations (into prior-violations v)}))
          (let [dir-data (:data dir-res)
                bindings (build-turn-sandbox-bindings turn-atom llm-client {:max-retries 2})
                sandbox-env (assoc (codeact/make-sandbox-env bindings) :max-lines 32)
                eval-res (codeact/eval-director-code (:code dir-data) sandbox-env eval-fn)
                st-after @turn-atom
                cost2 (+ cost1 (:cost st-after))]
            (if-not (:ok? eval-res)
              (let [v [(:detail eval-res)]]
                (if (< attempt max-retries)
                  (recur (inc attempt) (into prior-violations v) cost2 (inc rollbacks))
                  {:ok? false :session session :error :sandbox-error :violations (into prior-violations v)}))
              (let [res-val (:result eval-res)
                    ;; Ensure clock advances if director forgot to call propose-transition! with :dt-minutes
                    w-post (:world st-after)
                    dt-min (long (or (:dt-minutes dir-data) 0))
                    clock-before (get-in w0 [:facts :world/clock :clock/epoch-min] 0)
                    clock-after (get-in w-post [:facts :world/clock :clock/epoch-min] 0)
                    w-final (if (and (pos? dt-min) (= clock-before clock-after))
                              (let [tr (world/propose-transition w-post {:dt-minutes dt-min})]
                                (if (:accepted? tr) (:world tr) w-post))
                              w-post)
                    od-final (odoyle/sync-world-delta (:odoyle st-after) w-post w-final)
                    scene-final (build-narrator-scene-packet od-final w-final)
                    event-summary (or (when (map? res-val) (:event-summary res-val))
                                      (if (seq (:transition-violations st-after))
                                        (str "Attempt blocked by world constraints: "
                                             (string/join "; " (map :reason (:transition-violations st-after))))
                                        (str "Player action resolved: " player-input)))
                    cues (or (get-in st-after [:last-stakes :narrative-cues])
                             {:outcome-band :uncontested
                              :intensity-tier :low
                              :friction-present? (boolean (seq (:transition-violations st-after)))
                              :physics-cue :none})
                    narr-res (invoke-runtime-role
                               llm-client
                               :narrator-oracle
                               {:scene scene-final
                                :event-summary event-summary
                                :narrative-cues cues
                                :recent-prose (:session/recent-prose session)
                                :player-input player-input
                                :prior-violations prior-violations}
                               {:max-retries 2})
                    cost3 (+ cost2 (double (or (:cost narr-res) 0.0)))]
                (if-not (:ok? narr-res)
                  (let [v [(str "Narrator EDN error: " (name (or (:error narr-res) :unknown)))]]
                    (if (< attempt max-retries)
                      (recur (inc attempt) (into prior-violations v) cost3 (inc rollbacks))
                      {:ok? false :session session :error (:error narr-res) :violations (into prior-violations v)}))
                  (let [narr-data (:data narr-res)
                        critic-res (verify-prose-with-critic
                                     session scene-final narr-data player-input
                                     {:event-summary event-summary
                                      :outcome-band (:outcome-band cues)})
                        cost4 (+ cost3 (double (or (:cost critic-res) 0.0)))]
                    (if-not (:ok? critic-res)
                      (if (< attempt max-retries)
                        (recur (inc attempt) (into prior-violations (:violations critic-res)) cost4 (inc rollbacks))
                        {:ok? false :session session :error (:error critic-res) :violations (into prior-violations (:violations critic-res))})
                      (let [;; Persist spoken NPC introductions into O'Doyle :knows + new motifs for echo cooldown
                            w-with-motifs (record-spoken-names-and-motifs w-final narr-data)
                            od-committed (odoyle/sync-world-delta od-final w-final w-with-motifs)
                            next-turn (inc (:session/turn session))
                            trace {:phase :awake
                                   :turn next-turn
                                   :attempts attempt
                                   :rollbacks rollbacks
                                   :rollback-reasons prior-violations
                                   :dt-minutes (- (get-in w-with-motifs [:facts :world/clock :clock/epoch-min] 0)
                                                  clock-before)
                                   :fired (:fired st-after)
                                   :stakes (:last-stakes st-after)
                                   :transition-violations (:transition-violations st-after)
                                   :active-effects (get-in (odoyle/query-engine-state od-committed w-with-motifs)
                                                           [:active-effects :active-effects])
                                   :context-fact-count (count (world/export-eav-triples w-with-motifs))
                                   :projected-entity-count (count (:present scene-final))
                                   :critic (:verdict critic-res)
                                   :cost cost4}
                            next-sess (-> session
                                          (assoc :session/turn next-turn
                                                 :session/world w-with-motifs
                                                 :session/odoyle od-committed
                                                 :session/taxonomy (:taxonomy st-after)
                                                 :session/rng-step (:rng-step st-after))
                                          (update :session/recent-prose append-recent-prose (:narrative narr-data))
                                          (update-in [:session/stats :llm-cost] + cost4)
                                          (update-in [:session/stats :rollbacks] + rollbacks)
                                          (update-in [:session/stats :turns] inc)
                                          (update :session/event-log conj
                                                  {:turn next-turn
                                                   :input player-input
                                                   :director-code (:code dir-data)
                                                   :trace trace}))]
                        {:ok? true
                         :session next-sess
                         :channel-a (:narrative narr-data)
                         :channel-b trace}))))))))))))

(s/fdef step-turn!
  :args (s/cat :session map? :player-input ::non-blank-str)
  :ret map?)
(defn step-turn!
  "Executes one headless turn in either :fever-dream or :awake phase, returning
  {:ok? bool :session next-session :channel-a prose :channel-b dev-trace}."
  [session player-input]
  (when-not (and (string? player-input) (not (string/blank? player-input)))
    (throw (ex-info "Player input must be a non-blank string" {:kind :invalid-player-input})))
  (case (:session/phase session)
    :fever-dream (step-dream-turn! session player-input)
    :awake (step-awake-turn! session player-input)
    (throw (ex-info "Unknown session phase" {:kind :invalid-session-phase :phase (:session/phase session)}))))

(s/fdef inspect-session
  :args (s/cat :session map?)
  :ret map?)
(defn inspect-session
  "Returns a compact developer diagnostic summary of the current session state."
  [session]
  (let [w (:session/world session)
        od (:session/odoyle session)]
    {:phase (:session/phase session)
     :turn (:session/turn session)
     :stats (:session/stats session)
     :dream-beat (get-in session [:session/dream :dream/beat])
     :clock (when w (contracts/derive-clock (get-in w [:facts :world/clock :clock/epoch-min] 0)))
     :location (when w (get-in w [:facts :player :player/location]))
     :entailments (get-in session [:session/wake-bundle :entailments])
     :known-locales (known-locales-map w)
     :held-items (player-held-items w)
     :open-commitments (open-commitments-list w)
     :odoyle (when (and w od) (odoyle/query-engine-state od w))}))

(s/fdef session->edn-data
  :args (s/cat :session map?)
  :ret map?)
(defn ^:pure session->edn-data
  "Strips non-EDN runtime handles (:session/odoyle, :session/llm-client,
  :session/eval-fn) so the session can be saved losslessly as pure EDN."
  [session]
  (dissoc session :session/odoyle :session/llm-client :session/eval-fn))

(s/fdef edn-data->session
  :args (s/cat :data map? :opts (s/? (s/nilable map?)))
  :ret map?)
(defn edn-data->session
  "Rehydrates a pure EDN session snapshot, rebuilding its exact O'Doyle RETE
  network from :session/world and reattaching LLMClient and Babashka SCI eval-fn."
  ([data] (edn-data->session data nil))
  ([data opts]
   (let [w (:session/world data)]
     (assoc data
            :session/odoyle (when w (odoyle/world->session w))
            :session/llm-client (or (:llm-client opts) (make-deepseek-client (:deepseek-opts opts)))
            :session/eval-fn (or (:eval-fn opts) (make-sci-evaluator))))))

(s/fdef save-session-edn!
  :args (s/cat :path ::non-blank-str :session map?)
  :ret ::non-blank-str)
(defn save-session-edn!
  "Persists an immutable Aethel session snapshot as pure EDN to path."
  [path session]
  (spit path (pr-str (session->edn-data session)))
  path)

(s/fdef load-session-edn
  :args (s/cat :path ::non-blank-str :opts (s/? (s/nilable map?)))
  :ret map?)
(defn load-session-edn
  "Reads a persisted pure EDN session snapshot from path and rebuilds O'Doyle RETE."
  ([path] (load-session-edn path nil))
  ([path opts]
   (edn-data->session (edn/read-string (slurp path)) opts)))
