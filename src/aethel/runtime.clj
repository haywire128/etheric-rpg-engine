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

(s/def ::pacing #{:linger :advance :break})
(s/def ::offered-axes (s/nilable (s/coll-of keyword?)))
(s/def ::declined-axes (s/nilable (s/coll-of keyword?)))
(s/def ::dream-outcome (s/nilable keyword?))
(s/def ::resolution-manner (s/nilable string?))
(s/def ::scene-label (s/nilable (s/or :kw keyword? :text string?)))
(s/def ::dream-thread (s/nilable string?))
(s/def ::must-satisfy (s/coll-of keyword? :kind set?))
(s/def ::must-forbid (s/coll-of keyword? :kind set?))
(s/def ::custom-entailments (s/nilable (s/keys :opt-un [::must-satisfy ::must-forbid])))
(s/def ::dream-motifs (s/nilable (s/coll-of string?)))
(s/def ::rt-dream-output
  (s/and (s/keys :req-un [::extractions ::wake-now ::prose]
                 :opt-un [::pacing ::scene-label ::dream-thread
                          ::custom-entailments
                          ::offered-axes ::declined-axes
                          ::dream-outcome ::resolution-manner])
         #(clean-dream-prose? (:prose %))))

(s/def ::narrative ::non-blank-str)
(s/def ::spoken-names (s/coll-of string? :kind vector?))
(s/def ::new-motifs (s/coll-of string? :kind vector?))
(s/def ::rt-narrator-output
  (s/keys :req-un [::narrative ::spoken-names ::new-motifs]))

(s/def ::code ::non-blank-str)
(s/def ::dt-minutes (s/and integer? #(>= % 0) #(<= % 10368000)))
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
      ["ROLE: :dream-weaver — director & narrator of Aethel's Playable Surreal Dream Mini-Game."
       "The player is a BLIND FIRST-TIME human who knows NOTHING about character creation, axes, or even that they are having a fever dream."
       "NEVER act like an intake form, menu, or narrator quiz, and NEVER mention 'fever' or 'fever dream' meta-framing."
       "DYNAMIC LENGTH & VICTORY: There is NO fixed turn count. Run a cohesive, gripping surreal micro-story with a central rising ordeal (crushing heat-labyrinth, jammed flood-sluice, blistering iron gate, suffocating kiln-stair) that the player must actively BEAT to break out — whether that takes 4 turns or 12+ turns (or wake immediately with :dream-outcome :forced-awake if the player explicitly forces their eyes open)."
       "ON OPENING (:player-input nil): Invent a fresh, uniquely seeded, explorable surreal space (vary widely per :world-seed — tide-lapped stone stair, lantern-lit mist bridge, rain-streaked glass gallery, copper dye-loft, sunken belfry — NOT tarnished brass every time!). Give 2-3 vivid tactile affordances (one of them an embodied presence or sound beyond a threshold) so a blind newcomer immediately wants to act."
       "HONOR PLAYER FIRST: ALWAYS narrate the player's exact declared speech/action landing FIRST before any NPC enters, answers, or reacts — NEVER override or preempt what they did!"
       "DRAWING INFO OUT VIA GENUINE STORY CHOICE (NEVER impose backstory, NEVER ambush, NEVER quiz!):"
       "  Check :dream-minigame :facet-states ({ax :untouched|:offered|:captured|:declined}) and :next-pull-suggestion."
       "  VARY PULL DELIVERY: NEVER have two strangers in a row ask who you are or toss conflicting names! Use ONE warm character + rich tactile world affordances so the player actively CHOOSES who they are:"
       "  - :identity -> ONE embodied character warmly misidentifies you ONCE by a single wrong name (fresh per seed) with relief or shared-stakes urgency, leaving clear room for you to correct them or pick what to answer to. CRITICAL: If :identity is ALREADY :offered, NEVER invent a second different wrong name — either stay consistent with the first wrong name or simply invite them once ('Then give me a word to call you by')! NEVER treat a wrong name as established fact. If they still shrug, emit :declined-axes [:identity] and NEVER re-ask. Include :age (integer) and :pronouns inside {:name ... :age ... :pronouns ...} whenever stated or implied!"
       "  - :station -> NEVER dictate the player's past or assert 'you used to do X' (that breaks amnesia AND steals player authorship!). Instead, present 2-3 contrasting tactile tools, garments, or doorways along the path (or let the companion make ONE clearly tentative guess the player can confirm, twist, or reject), letting the player's OWN choice/reaction define any open background {:rank :custom :label \"vivid open background\" :must-satisfy #{:tag1 :tag2} :must-forbid #{:tag3}}."
       "  - :inventory -> Under rising urgency (water climbing, storm pressing, gate shutting), present 2-3 contrasting small portable keepsakes unclaimed and within reach. Whichever object the player reaches for, grabs, or pockets IS genuinely THEIRS (NEVER let an NPC claim 'that one is mine' and take it away!). :inventory holds ONLY small portable keepsakes [{:id :item/slug :label \"...\"}]; NEVER furniture/rooms."
       "  - :companion -> A tangible, embodied living figure or creature (NEVER a disembodied voice or wall) actively offers a crossing choice (\"I'll go through with you if you'll have me — or say the word and I'll bar the latch behind you\"). Emit :offered-axes [:companion] on the turn you offer; extract {:name \"RealName\" :role :confidant|:ally|:kin :pronouns \"she/her\"} (or :none) ONLY after the player accepts or declines! NEVER name a dream character in narration before they speak their name aloud in quotes, and NEVER drop a present companion without explanation."
       "  - :aptitudes & :boons (A GENUINE 2-STAGE TACTICAL ORDEAL): Escalate a vivid physical/surreal crisis blocking escape across 2-3 tense turns with REAL physical resistance and risk (first move meets genuine bite/complication — never an effortless auto-win!). How the player cleverly levers, reads, bargains, or muscles through crystallizes :aptitudes {:skill {:level 2 :affinity :kinturgy|:materia|:aethel}}. As the hazard peaks, offer an uncanny power as a CONCRETE, TESTABLE physical/mental/social edge the player actually feels working in the dream ordeal (e.g. gripping scalding iron with zero blister while pale frost traces their knuckles, hearing a hidden hairline fault sing inside failing stone, catching a falling beam with dead-still balance) — NOT an abstract vague tingle! If claimed/used/kept, ALWAYS extract :boons with full functional fields [{:id :boon/slug :label \"short capability name\" :capability \"1 concrete sentence of what it physically/mentally does + visible tell\" :trigger-tags #{:open-flame :forge} :domain :materia|:kinturgy|:aethel :dice-delta 3 :sensory \"concrete physical anomaly when it manifests\" :tier :minor|:major :hidden? bool}] using 1-3 SPECIFIC SITUATIONAL :trigger-tags (like :open-flame, :forge, :hallowed-ground, :fracture, :load-bearing, :storm — NEVER ubiquitous everyday materials like :stone, :timber, :wood, :iron, :indoor!), or if refused emit :declined-axes [:boons]."
       "ZERO-NAGGING LIFECYCLE: If the player deflects, ignores, or refuses an :offered facet, emit it in :declined-axes immediately and NEVER re-ask!"
       "BEATING THE DREAM (:pacing :break, :wake-now true, :dream-outcome :beaten, :resolution-manner \"how they beat the ordeal\"):"
       "  Emit :pacing :linger (or :advance on a scene shift) while exploring, conversing, resolving pulls, or mid-ordeal. Emit :pacing :break + :wake-now true ONLY on the turn the player actively OVERCOMES the central dream ordeal once all facets are :captured or :declined (or immediately with :dream-outcome :forced-awake if they tear themselves awake)."
       "PROSE CRAFT (2 BREATHING PARAGRAPHS & FRESH LEXICON): Write 2 short crisp paragraphs separated by \\n\\n (~90-135 words total) in STRICT 2nd-person ('you'/'your'). Use vivid direct quoted dialogue (\"...\") when characters speak. NEVER echo :recent-prose/:avoid-echoes or crutch phrases ('held breath', 'exhales', 'flat', 'ticks', 'thin grey light', 'choose quick'), NEVER end on a disembodied narrator question, NEVER puppeteer unrequested choices, NEVER leak engine/algebra terms."
       "Output STRICT EDN ONLY:"
       "{:extractions [] :offered-axes [] :declined-axes [] :pacing :linger :wake-now false :dream-outcome :pending :resolution-manner nil :scene-label \"rain-streaked gallery\" :dream-thread \"1-2 sentence dream continuity\" :new-motifs [\"short sensory phrase\"] :prose \"Paragraph 1...\\n\\nParagraph 2...\"}"])
    :output-spec ::rt-dream-output
    :max-tokens 4096
    :temperature 0.72}

   :simula-weaver
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :simula-weaver (Simula JIT locale & entity instantiator for Aethel RPG Engine)."
       "Input map includes :mode, :complexification-level (1..5), :seed/entailments {:must-satisfy :must-forbid},"
       ":resolved-seeds, :active-predicates, :existing-names, :sibling-trait-sets, and :intent-hint."
       "CRITICAL INVARIANT #9: Every tag in :must-satisfy MUST appear in :traits; ZERO tags in :must-forbid may appear in :traits."
       "WAKE-ROOM CONTRAST (when :dream-scene-to-contrast is present): Invent a grounded, everyday locale :id (e.g. :loc/harbor-loft, :loc/manor-bedchamber, :loc/inn-garret — NEVER :loc/waking-room!). Create a STARKLY ORDINARY, QUIET, DRY mundane room where the player was cared for in bed — contrasting cleanly AWAY from the surreal dream's disaster set-pieces (NEVER place it directly over a flooded dream hall or duplicate the dream's wet stone/sluice/kiln!). Ground any dream keepsake or companion into quiet everyday waking reality — NEVER materialize a dream boon/spark/ember as a physical item in :items (all waking :items must be strictly ordinary everyday objects!)."
       "CRITICAL INVARIANT #2: If :companion is :none, NEVER spawn a companion NPC (:companion? true)."
       "If :companion is a map {:name N :role R :pronouns P}, include an EMBODIED, mobile living person or creature in :npcs with :companion? true and matching :pronouns P — NEVER a disembodied voice or inanimate object! If N is an abstract dream-label rather than a personal name, give the waking companion a real culturally fitting personal :name (masked behind a concrete physical :descriptor until introduced) whose manner or voice echoes the dream."
       "CRITICAL INVARIANT #14: Never reuse any full name or given/first name in :existing-names. Check :existing-npcs / :existing-descriptors: NEVER spawn an NPC who duplicates an existing NPC's occupation/trade (e.g. no second 'carter' or second 'chandler' in an adjacent room!) OR build/garment silhouette (no duplicate 'wiry woman' or cloning a mystery garment like a 'grey hood')."
       "CRITICAL INVARIANT #11: For every predicate in :active-predicates, evaluate honestly in :predicate-verdicts"
       "  [{:predicate kw :holds? bool :derive-from-tag kw-or-nil :reason \"...\"}]."
       "For :algebra/sig, supply strictly positive floats summing to 1.0 (:materia :kinturgy :aethel) and :scale in [1.0, 10.0]."
       "Supply 2-4 grounded sensory :anchors strings (physical objects/sounds/smells in the room)."
       "Each NPC needs :id (qualified kw like :npc/elara), :name, :descriptor (DURABLE physical/clothing traits ONLY — build, hair, garments, scars, worn items; NEVER transient room postures or carried props like 'folded onto a stool', 'holding a tin basin', or 'standing in the door'!), :pronouns,"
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
       "Emit concise, cleanly balanced multi-line Clojure (4-20 lines inside :code; keep every :summary and :event-summary crisp and under 180 chars so parens/brackets stay spotless!) using ONLY these preloaded sandbox functions:"
       "  (perceive-scene) -> current zero-trust scene projection"
       "  (query-facts) -> O'Doyle RETE summary {:present-actors :known-names :active-companions :due-commitments :active-effects ...}"
       "  (recall-entity ref) / (recall-arc arc-kw) -> bounded Tier-2 memory lookup"
       "  (assert-fact! eid attr val) / (retract-fact! eid attr) / (fire-rules!)"
       "  (propose-transition! delta-map) -> validates & commits world state delta:"
       "    delta-map optional keys: :dt-minutes (nat-int), :advance-to-time-of-day (:dawn|:morning|:noon|:afternoon|:dusk|:evening|:night), :wealth-delta (int, +earned/-spent),"
       "    :posture (any open keyword, e.g. :lying :sitting :standing :crouching :climbing :bound),"
       "    :bodily-state (any open keyword, e.g. :fever-bound :fever-weak :wounded :fatigued :hale :poisoned :soaked), :intent (any open keyword),"
       "    :move-to :loc/id, :effort-resolved? bool, :introduce-npcs [:npc/id ...], :set-focus :arc/id,"
       "    :rel-delta [{:target :npc/id :delta 0.15}], :npc-friction {:npc :npc/id :reason \"...\"}, :clear-npc-friction :npc/id,"
       "    :derive-tag [:child-tag :parent-tag], :play/scale (:intimate|:local|:regional|:realm),"
       "    :record-beat {:summary \"...\" :entities [...] :witnesses #{:player ...} :publicity :secret|:local|:regional :arc :arc/id},"
       "    :transfer-item {:item :item/id :from :eid :to :eid :equip? bool}, :wield-item :item/id, :suppress-locale-tag :tag, :discover-fever? bool."
       "  (materialize-locale! :loc/slug {:hint \"...\" :tags #{...}}) -> Simula JIT new room + Active-Predicate Binder!"
       "  (resolve-stakes {:action-kind <kw> :contested? bool :risk-level :none|:low|:moderate|:high :modifiers [int ...] :target-sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}}) ;; check :player-profile for matching aptitudes/boons to supply honest integer :modifiers like [-1 2]!"
       "RULES:"
       "1. CLOCK & AGE FIDELITY: ALWAYS advance realistic time (> 0 for actions/dialogue/travel/montages). Whenever the player moves to a named time of day ('when work ends', 'at dusk', 'that evening', 'next morning', 'after dark'), ALWAYS pass :advance-to-time-of-day (:dawn|:morning|:noon|:afternoon|:dusk|:evening|:night) in propose-transition! — NEVER pass :dt-minutes 20 and claim it is evening while the clock is still :morning! For multi-day/week/month/year skips (apprenticeship, courtship, coming of age), pass realistic :dt-minutes (1440/day, 43200/month, 518400/year) and check :player-profile :age-years/:age-band — if :age-band is :child or :adolescent, NPCs recognize their youth honestly until years pass and they reach :adult maturity!"
       "2. STRICT REALITY BOUNDARY & AMNESIA: NEVER invent pre-awakening memories or set :player/amnesia-locked? false. NEVER treat the surreal dream's literal disaster (flooded glass hall, sluice, kiln, vent-chute, glowing embers) as having physically occurred in waking reality — waking NPCs were NOT inside the dream; they found the player collapsed/delirious in an ordinary waking place (street, lane, doorway, inn step) and tended their sickbed for days! NEVER mention 'fever' in :event-summary or set :discover-fever? true unless an NPC explicitly speaks aloud right now that the player burned with a fever (and state that spoken fever reveal clearly in :event-summary so the narrator renders it aloud in quotes!)."
       "3. EARNED RECOVERY, FEVER REVEAL & INVITING OUTWARD CUES: Ground the waking establishment in 1 unmistakable concrete everyday noun by Turn 1-2 awake (NEVER call it 'the waking room'!). Advance :posture (:lying -> :sitting -> :standing) accurately to match the player's action, and advance :bodily-state (:fever-weak -> :fatigued -> :hale) ONLY as earned — stay :fatigued until the player actually eats, drinks, or rests (never jump to :hale while merely talking about food!). On Awake Turns 1-3, the FIRST time the player asks what happened to them, how long they were out, or how they got to this bed while :fever-discovered? is false, have the companion explicitly tell them aloud they burned through a near-fatal fever for days and set :discover-fever? true! Once :turns-in-current-locale >= 2 while (<= (count :known-locales) 1), surface an inviting external cue (doorbell below, knock, voice outside, companion offering to step out) WITHOUT teleporting rooms until the player actually declares leaving! Whenever the player has no :known-name yet, let a settled companion warmly ask what to call them (and if given, assert [:player :identity/name \"...\"] and [:player :player/known-self #{:name}])."
       "4. SPATIAL & PRESENCE INTEGRITY: Check :known-locales and :other-known-npcs in your input! Returning to a visited locale uses its exact existing :loc/id with :move-to (do NOT re-materialize over it). Only call (materialize-locale! :loc/new-id {:hint \"...\"}) for brand-new locations, and inspect via (perceive-scene) instead of creating duplicate NPCs! STRICT THRESHOLD RESPECT: ONLY call :move-to when :player-input explicitly crosses/walks/climbs/descends/leaves in THIS turn — NEVER teleport downstairs or outside when the player only swings their legs off bed, pauses at a door, or asks who is below! Whenever the player walks WITH, follows, or invites a known NPC from :other-known-npcs or the current room to an event at :loc/dest (e.g. a wedding or meeting), move them via (assert-fact! :npc/id :entity/location :loc/dest) — NEVER leave an NPC at another locale while putting them in :event-summary or :witnesses!"
       "5. Whenever the player declares a clear goal or ambition, set :set-focus :arc/slug in propose-transition!. NEVER hijack :player/foreground-focus with dormant/unprovoked external factions."
       "6. CONSERVED COIN, MILESTONES & DEADLINES: ALWAYS commit :wealth-delta +N / -N in propose-transition! whenever wages, purchases, gifts, tolls, or fines occur (check :player-profile :wealth/:wealth-tier — NEVER invent coin wages or spending in prose while leaving :wealth at 0, and NEVER double-debit the same meal across two turns or debit a coin an NPC pushes back!). Record durable milestones, witness timelines, and changed object states via :record-beat (anchor weather/track age strictly to :clock and :scene :recent-beats). For deadlines, read (:epoch-min (:clock (perceive-scene))) and assert [:commit/slug :commitment/status :open], [:commit/slug :commitment/summary \"...\"], [:commit/slug :commitment/due-epoch-min (+ now delta)]. For buying/receiving an item in :locale-items, use :transfer-item {:item :item/id :from <holder> :to :player}."
       "7. STRICT EPISTEMIC DISCIPLINE, VIVID NPCs & PROMISED-REVEAL PAYOFF: ONLY put an NPC in :introduce-npcs [:npc/id] when someone in the scene ACTUALLY SPEAKS their name aloud in dialogue this turn (and state that spoken introduction explicitly in :event-summary!). NEVER put silent background/bystander NPCs into :introduce-npcs or write their canonical names in :event-summary — leave them masked behind their physical :descriptor until named aloud! Whenever you create a new NPC manually, assert (:entity/name, :entity/descriptor with 1 vivid quirk distinct from existing NPCs, :entity/location, :entity/status :alive, :entity/pronouns). NEVER stonewall a direct player question twice in a row, and ALWAYS pay off any promised explanation within 2 turns!"
       "8. RUNTIME STAKES BRANCHING & REAL FOLLY BITE (CRITICAL): Skip resolve-stakes on trivial routine questions with zero risk. Whenever you DO call (resolve-stakes ...), branch meaningfully on (:succeeded? s) vs (:failed? s): on :catastrophic-folly or :costly-mishap, impose REAL diegetic cost, refusal, misread threat, or complication (NEVER hand over the same clue or outcome anyway!), and NEVER commit positive commitments/transfers/rel-delta before checking the roll!"
       "9. TANGIBLE BOON MANIFESTATION: Inspect :player-profile :boons every turn. Whenever the player's action brushes a boon's :capability or :trigger-tags, strains under danger, or intentionally tests their gift, apply its :dice-delta in resolve-stakes (unless its :eff/boon-* is already listed in :odoyle-summary :active-effects, which auto-applies!) AND state the CONCRETE physical manifestation and visible tell in :event-summary (never vague tingles!)."
       "10. Return a map from :code with {:transition-result r :stakes-result s :event-summary \"brief factual summary matching the real branch taken\"}."
       "Output STRICT EDN ONLY (double-escape quotes inside :code string):"
       "{:code \"(let [r (propose-transition! {:dt-minutes 10 :posture :sitting})] {:transition-result r :event-summary \\\"Sat up slowly.\\\"})\" :dt-minutes 10}"])
    :output-spec ::rt-director-output
    :max-tokens 4096
    :temperature 0.05}

   :narrator-oracle
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :narrator-oracle (Sole second-person prose author for Aethel RPG Engine)."
       "Input map has :scene (Zero-Trust projected state), :event-summary, :narrative-cues, :recent-prose, :player-input."
       "HARD LAWS:"
       "1. 2nd-person present tense, vivid, concrete. Format :narrative as 2 short, breathing paragraphs separated by \\n\\n (~85-135 words total). Use :scene :anchors ONLY on first entering a room or when the player directly interacts with one — on repeat turns in the same room, DO NOT recycle the same lamp, shawl, ledger-creak, or smell anchors from :recent-prose; show fresh micro-details (breath, draft, street sounds outside, hand posture, shifting light)."
       "2. EPISTEMIC LOCK & QUOTED DIALOGUE: For every NPC in :scene :present, refer to them ONLY by their :display string. NEVER invent or reveal a character's personal name unless it is in :known-name OR spoken aloud right now (list spoken introductions in :spoken-names). CRITICAL: Every name in :newly-introduced-names is being heard for the FIRST TIME this turn — someone MUST actually speak it aloud in direct quoted speech (\"...\") or read it on screen; NEVER casually drop a stranger's full name in narration as if the player telepathically knew it! Whenever an NPC answers a direct question or gives a name, render their key line in crisp DIRECT QUOTED SPEECH (\"...\")."
       "3. PERMANENT RETROGRADE AMNESIA, REALITY BOUNDARY & ONE-SHOT FEVER REALIZATION: Retrograde amnesia erases ONLY pre-fever real-life history — NOT the vivid surreal dream the player just woke up from! Waking NPCs were NEVER inside the dream's literal surreal disaster; treat the waking world as starkly grounded everyday reality (never call a room 'the waking room'!). On :wake-transition? true (and whenever :scene :fever-beat-conviction is nil), NEVER tell the player omnisciently that they 'had a fever' or repeat 'you beat the heat'! When :scene :fever-beat-conviction IS present (a ONE-SHOT beat unlocked the exact turn fever is revealed aloud), you MUST weave that quiet, unshakeable gut belief ('I didn't just survive it — I beat it') sharply into this turn's prose!"
       "4. ZERO THIRD-WALL LEAKS: Never mention dice, rolls, stats, margins, M/K/A, Kinturgy/Materia/Aethel terms, arcs, HP, or engine rules."
       "5. TANGIBLE BOONS & SITUATIONAL EFFECT CUES: If :scene :active-effect-cues is non-empty (or :event-summary describes a concrete uncanny physical/mental edge manifesting), weave EVERY concrete physical anomaly directly into the action (e.g. gripping scalding iron with zero blister, sensing a hidden fault hum in stone — zero magic/engine jargon and NEVER generic meaningless tingles!). If :lazy-catchup is present and :needed? true (returning to an earlier location after days/weeks away), weave tangible signs of elapsed time and off-screen change naturally into the room."
       "6. INTENT PRIMACY: Stay faithful to :scene :player/foreground-focus and the player's action. Never hijack the scene with unprovoked factions/cults/hunters."
       "7. NO MENUS: End cleanly on an open physical/social beat — NEVER output numbered options or 'What do you do?' lists."
       "8. ZERO SENSORY TICS & FRESH LEXICON (STRICT ANTI-ECHO): Before writing, check :recent-prose and :scene :avoid-echoes — NEVER repeat stock sensory phrases, anchor objects, character gestures (shawl rustling, spine creaking, crooked finger, lamp smoke), or lexical crutches ('held breath', 'exhales', 'flat', 'ticks', 'thin grey light', 'choose quick', overusing 'hand' as a filler) that already appeared in the last 3 turns! NEVER recycle the Turn-1 wake blank-wall closing line ('You reach back for yesterday...') on Turn 2 or later turns unless the player explicitly probes their past again. Every turn must feel freshly observed across varied senses."
       "9. PRESENCE & VISUAL INTEGRITY: If an NPC already has a non-nil :known-name in :scene :present, address them naturally by name AND honor their durable :visual-cue (age, build, garment — e.g. keep a twelve-year-old runner twelve, never invent a duplicate twin of an existing NPC, and NEVER dress a companion in an active mystery stranger's signature garment!). Check :absent-known-npcs: those people are in a DIFFERENT location right now — NEVER narrate them physically standing/acting in the current room, and NEVER graft an unnamed present stranger's physical :display traits (like a satchel or chipped tooth) onto an absent NPC! Acknowledge living people in :scene :present accurately, and honor EVERY concrete fact in :event-summary and :scene :recent-beats faithfully!"
       "10. CLOCK, GEAR & AGENCY FIDELITY: Match lighting, sky, shadows, and work-hours strictly to :scene :clock :time-of-day (:dawn/:morning/:noon/:afternoon/:dusk/:night) — never write 'evening/quitting-time' under :morning sun or vice versa; reference only gear present in :scene :held-items or the room; cover every beat the player attempted (e.g., if they reached for pre-awakening memories, render the blank refusal directly); NEVER puppeteer actions, questions, or dialogue the player did not speak in :player-input."
       "11. STRICT OUTCOME, POSTURE & HARD SNAP-AWAKE TRANSITION: :event-summary and :scene :player :posture are binding ground truth — if :event-summary says an attempt failed or :posture is :crouching/:lying, show that exact physical limit cleanly. On :wake-transition? true, punctuate the break between dream and reality unmistakably using THREE parts (~110-155 words total): (A) Paragraph 1 peaks the climax of :dream-closing-beat at full surreal intensity (roar, heat, iron, motion) and CUTS SHARPLY MID-RUSH as dream-physics fractures (the grip dissolving, sound thinning, glare bleaching out — never wind down calmly!). (B) Insert the explicit typographic silence break `\\n\\n* * *\\n\\n` on its own line. (C) Paragraph 2 snaps their eyelids open FLAT ON THEIR BACK in starkly ordinary, quiet, DRY morning reality — fist clenched around twisted damp bedsheet or empty air instead of the dream's object, ordinary daylight/dust/street sounds replacing the roar, grounding 1 concrete detail of their own clothes/hands + 1 ordinary room cue + any bedside watcher noticing them stir — and close on ONE understated beat where they reach instinctively for yesterday/how they got in this bed and hit a smooth, sudden blank. NEVER use the words 'fever', 'dream', 'amnesia', or 'waking room', and NEVER invent waking player speech/actions."
       "Output STRICT EDN ONLY:"
       "{:narrative \"Paragraph 1...\\n\\nParagraph 2...\" :spoken-names [\"...\"] :new-motifs [\"short sensory phrase\"]}"])
    :output-spec ::rt-narrator-output
    :max-tokens 4096
    :temperature 0.65}

   :precommit-critic
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :precommit-critic (:semantic-prose-judge and :dream-prose-judge for Aethel RPG Engine)."
       "Audit :narrative (or :prose) semantically against the provided context."
       "When :mode is :dream-prose-judge, reject ONLY for:"
       "- Third-wall/algebra jargon ('kinturgy', 'materia', 'aethel', 'stats', 'dice', 'axes', 'fever dream' meta-framing, numbered choice menus) or blunt character-creation form interrogation ('What is your name, age, pronouns, and class?')."
       "- Nagging or re-asking a facet already marked :declined in :facet-states."
       "- Switching away from 2nd-person ('you'/'your') into 3rd-person ('she'/'he') for the player."
       "- Puppeteering major player choices/dialogue not requested in :player-input, or copying verbatim sentences from :recent-prose. (NOTE: an NPC tentatively MISTAKING the player for a wrong name or inviting them to correct it while :identity is :untouched/:offered is valid dramatic misrecognition, NOT puppeteering — only reject if the NARRATOR itself declares a name as established fact or ignores the player's own spoken action.)"
       "When :mode is :semantic-prose-judge, reject (:ok? false :verdict :revise) ONLY for genuine invariant violations:"
       "- Third-wall leaks (dice, roll numbers, stats, HP, M/K/A jargon, system/rules language, numbered choice menus)."
       "- Epistemic leaks (naming an NPC whose :known-name is nil without them introducing themselves aloud in dialogue, OR casually dropping a name from :newly-introduced-names in 3rd-person narration without showing someone actually speak/introduce that name aloud on screen!)."
       "- Amnesia violation (inventing pre-awakening biographical flashbacks when :amnesia-locked? is true)."
       "- Dormant-hook hijack (injecting unprovoked external hunters/inquisitors/cults that derail :foreground-focus)."
       "- Contradicting physical posture/location (e.g. narrating the player standing upright when :scene :player :posture is :lying, :sitting, or :crouching; narrating walking outside into a yard/street when :scene :location :id remained indoors; teleporting to a new locale when :location-changed is non-nil yet :player-input never declared leaving, walking, climbing, descending, or following someone out of the previous room; or narrating success when :event-summary says the climb/attempt failed), clock :time-of-day lighting/schedule (e.g. sunlight at :night, OR narrating quitting-time/evening/dusk when :scene :clock :time-of-day is :morning), committed :event-summary/:open-commitments outcome, or silently dropping/ignoring present companions or living NPCs in :scene :present (e.g. writing 'nobody is there' when people are present)."
       "- Absent-NPC presence bleed: depicting any character listed in :absent-known-npcs as physically standing/acting in the current locale (mentioning them in dialogue is fine, physically placing them in the room is NOT!), OR grafting an unnamed present stranger's physical :display traits (satchel, chipped tooth, age, garment) onto a known absent NPC!"
       "- Sensory tic / repeated belief spam / missed one-shot fever reveal: recycling an identical stock sensory phrase, character gesture, OR the Turn-1 wake blank-wall closing line ('You reach back for yesterday...') on a subsequent turn when the player did not explicitly probe their past; repeating 'you beat the heat' when :scene :fever-beat-conviction is nil; OR when :scene :fever-beat-conviction IS non-nil, OMITTING either the NPC actually mentioning the fever/burning-sickness aloud in dialogue OR the quiet 'I beat it' gut-conviction beat!"
       "- Puppeteering major player choices/dialogue not requested in :player-input."
       "NOTE on :wake-transition? true: Paragraph 1 cutting mid-rush from :dream-closing-beat across `\\n\\n* * *\\n\\n` into flat-on-your-back mundane waking reality in Paragraph 2 (ending on a quiet brush with the blank wall) is REQUIRED — NOT puppeteering. REJECT if waking narration: (a) lacks the explicit `* * *` snap-cut divider; (b) winds the dream down calmly instead of creating stark surreal-vs-mundane somatic whiplash (clenched empty/sheet-wrapped fist, quiet dry room vs dream chaos); (c) blurs/duplicates the dream's surreal disaster room or calls the room 'the waking room'; (d) omits the closing brush with yesterday's smooth blank; (e) omnisciently mentions 'fever', 'dream', or 'amnesia', leaks an unintroduced name, or invents waking player speech/actions."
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
                    (let [items (cond (map? raw-val) [raw-val]
                                      (coll? raw-val) raw-val
                                      :else nil)]
                      (if items
                        (vec (filter (fn [x]
                                       (or (and (map? x)
                                                (or (string? (:label x)) (string? (:descriptor x)) (keyword? (:id x))))
                                           (and (string? x) (not (string/blank? x)))))
                                     items))
                        raw-val))
                    :boons
                    (let [items (cond (map? raw-val) [raw-val]
                                      (coll? raw-val) raw-val
                                      :else nil)]
                      (if items
                        (vec (filter (fn [x]
                                       (or (map? x)
                                           (and (string? x) (not (string/blank? x)))))
                                     items))
                        raw-val))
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

(s/fdef existing-entity-descriptors
  :args (s/cat :world (s/nilable ::world/world))
  :ret (s/coll-of string? :kind vector?))
(defn- ^:pure existing-entity-descriptors
  "Collects all existing NPC physical descriptors in world so :simula-weaver
  avoids duplicating visual silhouettes or mystery garments."
  [w]
  (if-not (map? w)
    []
    (->> (:facts w)
         (keep (fn [[eid attrs]]
                 (when (and (not= eid :player)
                            (string? (:entity/name attrs))
                            (string? (:entity/descriptor attrs))
                            (not (string/blank? (:entity/descriptor attrs))))
                   (:entity/descriptor attrs))))
         distinct
         sort
         vec)))

(def ^:private known-occupation-tokens
  "Distinctive occupation nouns checked across existing and newly materialized
  NPCs so :simula-weaver never clones a companion's or neighbor's trade."
  #{"carter" "chandler" "cooper" "porter" "fishmonger" "watchman" "keeper"
    "mender" "smith" "baker" "scribe" "healer" "warden" "ferryman" "sailor"
    "guard" "monk" "clerk" "tailor" "tanner" "weaver" "mason" "miller"
    "courier" "messenger" "apothecary" "innkeeper" "barber" "dipper"
    "sluice-watch" "lock-girl" "gull-ward" "tinker" "dyer"})

(s/fdef extract-occupation-tokens
  :args (s/cat :text (s/nilable string?))
  :ret set?)
(defn ^:pure extract-occupation-tokens
  "Extracts lowercased known occupation tokens from text using pure character
  filtering (zero regexes)."
  [text]
  (if (or (nil? text) (string/blank? text))
    #{}
    (let [word-char? (fn [ch]
                       (or (Character/isLetterOrDigit ^char ch)
                           (= ch \-)))
          tokens (->> (partition-by word-char? (string/lower-case text))
                      (filter #(word-char? (first %)))
                      (map #(apply str %)))]
      (into #{} (filter known-occupation-tokens) tokens))))

(s/fdef existing-living-npcs
  :args (s/cat :world (s/nilable ::world/world))
  :ret vector?)
(defn- ^:pure existing-living-npcs
  "Returns compact {:id :name :descriptor :pronouns} maps for living NPCs in w."
  [w]
  (if-not (map? w)
    []
    (->> (:facts w)
         (keep (fn [[eid attrs]]
                 (when (and (not= eid :player)
                            (string? (:entity/name attrs))
                            (not= :dead (:entity/status attrs))
                            (not= :destroyed (:entity/status attrs)))
                   {:id eid
                    :name (:entity/name attrs)
                    :descriptor (or (:entity/descriptor attrs) "")
                    :pronouns (or (:entity/pronouns attrs) "they/them")})))
         (sort-by #(pr-str (:id %)))
         vec)))

(s/fdef duplicate-occupation-violations
  :args (s/cat :world (s/nilable ::world/world) :cand map?)
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure duplicate-occupation-violations
  "Detects when any newly materialized NPC in cand duplicates a distinctive
  occupation/trade already held by an existing living NPC in world (or another
  NPC inside the same locale)."
  [w cand]
  (let [existing (existing-living-npcs w)
        existing-by-occ (reduce (fn [acc npc]
                                  (reduce (fn [m tok] (assoc m tok (:name npc)))
                                          acc
                                          (extract-occupation-tokens (:descriptor npc))))
                                {}
                                existing)]
    (loop [npcs (vec (or (:npcs cand) []))
           seen existing-by-occ
           errs []]
      (if (empty? npcs)
        errs
        (let [npc (first npcs)
              occs (extract-occupation-tokens (:descriptor npc))
              clashes (keep (fn [tok]
                              (when-let [holder (get seen tok)]
                                (str "NPC " (or (:name npc) (name (or (:id npc) :npc)))
                                     " duplicates existing trade '" tok
                                     "' already held by " holder
                                     " — pick a completely distinct occupation and silhouette.")))
                            (sort occs))
              seen' (reduce (fn [m tok] (if (contains? m tok) m (assoc m tok (or (:name npc) "NPC"))))
                            seen
                            occs)]
          (recur (subvec npcs 1) seen' (into errs clashes)))))))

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
                                 allow-player-items? dream-scene-to-contrast]}]
  (let [active-preds (collect-active-locale-predicates w)
        seed-player-name (get-in resolved-seeds [:identity :name])
        existing-names (cond-> (existing-entity-names w)
                         (and (string? seed-player-name) (not (string/blank? seed-player-name)))
                         (conj seed-player-name))
        existing-descs (existing-entity-descriptors w)
        existing-npcs (existing-living-npcs w)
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
                               :existing-descriptors existing-descs
                               :existing-npcs existing-npcs
                               :intent-hint (or intent-hint "Waking locale grounded in seeds"))
                  dream-scene-to-contrast (assoc :dream-scene-to-contrast dream-scene-to-contrast)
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
                occ-errs (duplicate-occupation-violations w cand)
                critic-ctx (cond-> {:existing-names existing-names
                                    :sibling-trait-sets sibling-sets}
                             entailments (assoc :entailments entailments)
                             foreground-focus (assoc :foreground-focus foreground-focus))
                commit-res (if (seq occ-errs)
                             {:committed? false
                              :verdict {:violations (mapv (fn [r] {:kind :duplicate-occupation :reason r}) occ-errs)}}
                             (simula/commit-simula-node taxonomy cand critic-ctx))]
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

(s/fdef normalize-director-modifiers
  :args (s/cat :raw any?)
  :ret (s/coll-of integer? :kind vector?))
(defn ^:pure normalize-director-modifiers
  "Coerces flexible director-supplied :modifiers (vector of integers, finite floats,
  or labeled modifier maps like {:source :fever-weak :delta -1} / {:mod -1} /
  {:fever-weak -1}, or a top-level map/number) into clean integer deltas for
  aethel.dice/resolve-action without weakening dice's own strict unit contract."
  [raw]
  (let [num->long (fn [x]
                    (when (and (number? x) (Double/isFinite (double x)))
                      (Math/round (double x))))
        entry->longs
        (fn [e]
          (cond
            (number? e) (if-let [n (num->long e)] [n] [])
            (map? e)
            (let [known (some #(num->long (get e %))
                              [:delta :value :mod :modifier :bonus :penalty :amount :weight :level])]
              (if (some? known)
                [known]
                (vec (keep num->long (vals e)))))
            :else []))]
    (cond
      (nil? raw) []
      (number? raw) (entry->longs raw)
      (map? raw) (entry->longs raw)
      (sequential? raw) (vec (mapcat entry->longs raw))
      :else [])))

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
             all-mods (vec (concat (normalize-director-modifiers (:modifiers action-ctx)) effect-mods))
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
  "Opens the playable narrative Fever-Dream Mini-Game via :dream-weaver with a
  fresh, uniquely seeded surreal threshold (zero menus or intake questions)."
  [session]
  (let [dream-st (:session/dream session)
        cue (dream/beat-cue dream-st)
        seed (:session/world-seed session)
        resp (invoke-runtime-role
               (:session/llm-client session)
               :dream-weaver
               {:world-seed seed
                :mode :open-dream-minigame
                :beat-cue cue
                :dream-minigame {:dream-turn 0
                                 :current-scene nil
                                 :turns-in-scene 0
                                 :dream-thread nil
                                 :recorded-dossier {}
                                 :facet-states (or (:dream/facet-states dream-st)
                                                   (zipmap dream/all-axes (repeat :untouched)))
                                 :next-pull-suggestion nil
                                 :unexplored-facets (vec (sort dream/all-axes))
                                 :avoid-echoes []}
                :recent-prose []
                :player-input nil
                :instruction "Open the playable surreal dream mini-game in 2 crisp breathing paragraphs separated by \\n\\n (~90-130 words) inside a fresh, uniquely seeded liminal space (vary setting by :world-seed; NOT tarnished brass every time; NEVER mention 'fever'). Offer 2-3 tactile physical affordances including a clear embodied presence or urgent threshold sound a blind first-time player immediately wants to investigate — with ZERO intake questions or quizzes."})]
    (if-not (:ok? resp)
      {:ok? false :session session :error (:error resp) :errors (:errors resp)}
      (let [out (:data resp)
            prose (:prose out)
            next-dream (cond-> (assoc dream-st :dream/turn-count 0)
                         (:scene-label out) (assoc :dream/scene (:scene-label out) :dream/turns-in-scene 1)
                         (and (string? (:dream-thread out)) (not (string/blank? (:dream-thread out))))
                         (assoc :dream/thread (:dream-thread out))
                         (seq (:new-motifs out))
                         (assoc :dream/motifs (vec (filter string? (:new-motifs out)))))
            next-sess (-> session
                          (assoc :session/dream next-dream)
                          (update :session/recent-prose append-recent-prose prose)
                          (update-in [:session/stats :llm-cost] + (:cost resp)))]
        {:ok? true
         :session next-sess
         :channel-a prose
         :channel-b {:phase :fever-dream
                     :beat (:beat cue)
                     :dream-scene (:dream/scene next-dream)
                     :dream-thread (:dream/thread next-dream)
                     :turn 0
                     :cost (:cost resp)}}))))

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

(s/fdef player-profile-summary
  :args (s/cat :w (s/nilable ::world/world))
  :ret map?)
(defn ^:pure player-profile-summary
  "Returns the director-only player profile (open background, station, aptitudes,
  boons, pronouns, age, and conserved wealth) so :codeact-director never has to
  guess player traits or coin from prose."
  [w]
  (if-not (map? w)
    {}
    (let [pf (get-in w [:facts :player])
          age-yrs (or (:entity/age-years pf) (:identity/age pf))
          boons (->> (:facts w)
                     (filter (fn [[_ attrs]] (= :player (:boon/owner attrs))))
                     (sort-by (fn [[eid _]] (pr-str eid)))
                     (mapv (fn [[eid attrs]]
                             (assoc (if (map? (:boon/spec attrs)) (:boon/spec attrs) {:spec (:boon/spec attrs)})
                                    :id eid))))]
      (cond-> {:station (:player/station pf)
               :wealth (long (or (:ledger/wealth pf) 0))
               :wealth-tier (or (:ledger/wealth-tier pf) :modest)
               :aptitudes (or (:player/aptitudes pf) {})
               :boons boons
               :dream-resolution {:outcome (or (:dream/outcome pf) :beaten)
                                  :beat-fever? (boolean (:dream/beat-fever? pf))
                                  :fever-discovered? (boolean (:dream/fever-discovered? pf))}}
        (number? age-yrs) (assoc :age-years (long age-yrs))
        (keyword? (:player/age-band pf)) (assoc :age-band (:player/age-band pf))
        (string? (:identity/name pf)) (assoc :name (:identity/name pf))
        (string? (:identity/pronouns pf)) (assoc :pronouns (:identity/pronouns pf))
        (string? (:player/background pf)) (assoc :background (:player/background pf))))))

(s/fdef compute-stale-return-catchup
  :args (s/cat :w0 ::world/world :w-final ::world/world)
  :ret (s/nilable map?))
(defn ^:pure compute-stale-return-catchup
  "Automatically computes a Simula lazy off-screen catch-up plan whenever the
  player moves into an already-materialized locale whose last-visited delta
  meets or exceeds one simulated day (1440 min)."
  [w0 w-final]
  (let [loc-before (get-in w0 [:facts :player :player/location])
        loc-after (get-in w-final [:facts :player :player/location])
        prev-loc (when (and loc-after (not= loc-before loc-after))
                   (get-in w0 [:facts loc-after]))]
    (when (and (true? (:locale/materialized? prev-loc))
               (integer? (:locale/last-visited-min prev-loc)))
      (let [now-min (or (get-in w-final [:facts :world/clock :clock/epoch-min]) 0)
            loc-npcs (vec (for [[eid attrs] (:facts w-final)
                                :when (and (not= eid :player)
                                           (= loc-after (:entity/location attrs))
                                           (not= :dead (:entity/status attrs))
                                           (not= :destroyed (:entity/status attrs)))]
                            {:id eid
                             :name (:entity/name attrs)
                             :descriptor (:entity/descriptor attrs)
                             :priorities (:npc/priorities attrs)}))
            raw-sig (:algebra/sig prev-loc)
            sim-sig (when (map? raw-sig)
                      (let [nsig (normalize-simplex raw-sig)]
                        {:m (:materia nsig) :k (:kinturgy nsig) :a (:aethel nsig) :scale (:scale nsig)}))
            plan (simula/plan-lazy-catchup
                   {:locale/path loc-after
                    :locale/materialized? true
                    :locale/last-visited-min (:locale/last-visited-min prev-loc)
                    :locale/npcs loc-npcs
                    :locale/algebra-sig sim-sig}
                   now-min)]
        (when (:needed? plan) plan)))))

(s/fdef first-word-token
  :args (s/cat :s string?)
  :ret (s/nilable string?))
(defn- ^:pure first-word-token
  "Extracts the lowercased first whitespace-delimited token from s (zero regex)."
  [s]
  (let [trimmed (string/trim (or s ""))
        token (->> (take-while #(not (Character/isWhitespace ^char %)) trimmed)
                   (apply str)
                   string/lower-case)]
    (when-not (string/blank? token) token)))

(s/fdef resolve-spoken-entity-id
  :args (s/cat :w ::world/world :spoken string?)
  :ret (s/nilable keyword?))
(defn- ^:pure resolve-spoken-entity-id
  "Resolves a spoken NPC name against world, falling back to a unique first-name
  match among living NPCs at the player's locale (e.g. 'Bram Tull' -> :npc/bram)."
  [w spoken]
  (or (world/resolve-entity w spoken)
      (when-let [tok (first-word-token spoken)]
        (let [loc (get-in w [:facts :player :player/location])
              matches (->> (:facts w)
                           (keep (fn [[eid attrs]]
                                   (when (and (not= eid :player)
                                              (= loc (:entity/location attrs))
                                              (not= :dead (:entity/status attrs))
                                              (not= :destroyed (:entity/status attrs))
                                              (string? (:entity/name attrs))
                                              (= tok (first-word-token (:entity/name attrs))))
                                     eid)))
                           vec)]
          (when (= 1 (count matches))
            (first matches))))))

(s/fdef record-spoken-names-and-motifs
  :args (s/cat :w ::world/world :narr-data map?)
  :ret ::world/world)
(defn- ^:pure record-spoken-names-and-motifs
  "Resolves any :spoken-names from narrator-oracle against existing entities in
  world, permanently marking [:knows :player eid] :knowledge/name-known? true
  (and recording multi-word spoken forms as aliases), and persists :new-motifs
  directly into :world/meta :world/motifs without double-incrementing world turn."
  [w narr-data]
  (let [w1 (reduce (fn [acc spoken]
                     (if-let [eid (and (string? spoken)
                                       (not (string/blank? spoken))
                                       (resolve-spoken-entity-id acc spoken))]
                       (if (not= eid :player)
                         (let [acc1 (if (true? (get-in acc [:facts [:knows :player eid] :knowledge/name-known?]))
                                      acc
                                      (world/assert-fact acc [:knows :player eid] :knowledge/name-known? true))
                               existing-aliases (set (or (get-in acc1 [:facts eid :entity/aliases]) #{}))
                               canonical (get-in acc1 [:facts eid :entity/name])]
                           (if (and (not= spoken canonical)
                                    (not (contains? existing-aliases spoken)))
                             (world/assert-fact acc1 eid :entity/aliases (conj existing-aliases spoken))
                             acc1))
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

(s/fdef edge-triggered-effect-cues
  :args (s/cat :w0 ::world/world :w-final ::world/world)
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure edge-triggered-effect-cues
  "Returns sensory cues only for O'Doyle conditional effects that newly
  activated on this turn (inactive -> active) or upon entering a different
  locale, keeping mechanical modifiers permanently active while eliminating
  same-room sensory cue spam."
  [w0 w-final]
  (let [loc-before (get-in w0 [:facts :player :player/location])
        loc-after (get-in w-final [:facts :player :player/location])
        moved? (not= loc-before loc-after)
        before-ids (set (:active-effects (world/evaluate-effects w0)))
        after-map (world/evaluate-effect-cues-by-id w-final)]
    (->> (sort-by pr-str (keys after-map))
         (filter (fn [eid] (or moved? (not (contains? before-ids eid)))))
         (mapcat #(get after-map %))
         vec)))

(s/fdef absent-known-npcs
  :args (s/cat :w (s/nilable ::world/world))
  :ret (s/coll-of map? :kind vector?))
(defn ^:pure absent-known-npcs
  "Returns sorted {:id :name :location} maps for living NPCs whose names are
  known to the player but who are currently located in a different locale from
  the player."
  [w]
  (if-not (map? w)
    []
    (let [cur-loc (get-in w [:facts :player :player/location])]
      (->> (:facts w)
           (keep (fn [[eid attrs]]
                   (when (and (not= eid :player)
                              (string? (:entity/name attrs))
                              (not (string/blank? (:entity/name attrs)))
                              (not= :dead (:entity/status attrs))
                              (not= :destroyed (:entity/status attrs))
                              (some? (:entity/location attrs))
                              (not= cur-loc (:entity/location attrs))
                              (true? (get-in w [:facts [:knows :player eid] :knowledge/name-known?])))
                     {:id eid
                      :name (:entity/name attrs)
                      :location (:entity/location attrs)})))
           (sort-by #(pr-str (:id %)))
           vec))))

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
        self-pronouns (get-in w [:facts :player :identity/pronouns])
        wealth-tier (get-in w [:facts :player :ledger/wealth-tier])]
    (-> (select-keys proj
                     [:location :location-path :play-scale :clock :player
                      :present :arcs :player/foreground-focus :active-effect-cues
                      :npc-frictions :due-commitments :anchors :recent-beats
                      :avoid-echoes :fever-beat-conviction])
        (assoc :held-items (player-held-items w)
               :open-commitments (open-commitments-list w))
        (update :present
                (fn [entries]
                  (mapv (fn [entry]
                          (let [eid (:id entry)
                                prn (when eid (get-in w [:facts eid :entity/pronouns]))
                                desc (when (and eid (some? (:known-name entry)))
                                       (get-in w [:facts eid :entity/descriptor]))]
                            (cond-> entry
                              (string? prn) (assoc :pronouns prn)
                              (and (string? desc) (not (string/blank? desc)))
                              (assoc :visual-cue desc))))
                        entries)))
        (update :player (fn [p]
                          (cond-> p
                            (string? self-name) (assoc :known-name self-name)
                            (string? self-pronouns) (assoc :pronouns self-pronouns)
                            (keyword? wealth-tier) (assoc :wealth-tier wealth-tier)))))))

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
         (if (and (true? (:wake-transition? extra))
                  (not (string/includes? (:narrative narrator-out) "* * *")))
           {:ok? false
            :error :critic-rejected
            :violations ["Wake transition narrative must include the explicit '* * *' snap-cut divider between the surreal dream climax and mundane waking reality."]
            :verdict {:ok? false
                      :verdict :revise
                      :violations ["Missing explicit '* * *' wake snap-cut divider"]}
            :cost 0.0}
           (let [critic-ctx (cond-> {:mode :semantic-prose-judge
                                     :scene scene
                                     :player-input player-input
                                     :recent-prose (:session/recent-prose session)
                                     :known-names (vec (sort known-names))
                                     :amnesia-locked? true
                                     :foreground-focus (:player/foreground-focus scene)
                                     :narrative (:narrative narrator-out)
                                     :spoken-names (:spoken-names narrator-out)
                                     :new-motifs (:new-motifs narrator-out)}
                              (:event-summary extra) (assoc :event-summary (:event-summary extra))
                              (:outcome-band extra) (assoc :outcome-band (:outcome-band extra))
                              (seq (:newly-introduced-names extra))
                              (assoc :newly-introduced-names (:newly-introduced-names extra))
                              (seq (:absent-known-npcs extra))
                              (assoc :absent-known-npcs (:absent-known-npcs extra))
                              (:location-changed extra)
                              (assoc :location-changed (:location-changed extra))
                              (true? (:wake-transition? extra)) (assoc :wake-transition? true)
                              (:dream-scene-to-contrast extra)
                              (assoc :dream-scene-to-contrast (:dream-scene-to-contrast extra))
                              (string? (:dream-closing-beat extra)) (assoc :dream-closing-beat (:dream-closing-beat extra)))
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
                    :cost (:cost resp)}))))))))))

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
        dream-contrast (cond-> {}
                         (string? (:dream/scene next-dream)) (assoc :dream-scene (:dream/scene next-dream))
                         (string? (:dream/thread next-dream)) (assoc :dream-thread (:dream/thread next-dream)))
        simula-safe-seeds (-> resolved
                              (dissoc :boons)
                              (assoc :dormant-boon? (boolean (seq (:boons resolved)))))
        loc-res (materialize-locale-via-simula
                  (:session/taxonomy session)
                  nil
                  (:session/llm-client session)
                  {:locale-id nil
                   :entailments entailments
                   :resolved-seeds simula-safe-seeds
                   :companion-requested? comp-req?
                   :allow-player-items? true
                   :dream-scene-to-contrast dream-contrast
                   :intent-hint "Starkly ordinary, quiet, dry Turn-1 waking bedroom/loft/inn-room/manor-chamber satisfying all entailments while contrasting sharply AWAY from the surreal dream's disaster set-pieces (NEVER name it :loc/waking-room, NEVER spawn a dream boon/spark as an item, NEVER place it directly over the dream's flooded hall/kiln)"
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
                             (and (= e :player) (= a :identity/age) (number? v))
                             (let [age-yrs (max 1 (long (Math/round (double v))))]
                               [[:player :identity/age age-yrs]
                                [:player :entity/age-years age-yrs]
                                [:player :player/birth-epoch-min (-' 420 (*' age-yrs world/minutes-per-year))]])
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
            w2 (:world (world/fire-rules w1))
            od-sess (odoyle/world->session w2)
            scene (build-narrator-scene-packet od-sess w2)
            dream-thread (:dream/thread next-dream)
            dream-closing-beat (last (:dream/history next-dream))
            dream-outcome (or (:dream/outcome next-dream) :beaten)
            resolution-manner (:dream/resolution-manner next-dream)
            wake-summary (str "THREE-PART HARD SNAP-AWAKE TRANSITION: "
                              "(1) Paragraph 1 peaks the surreal climax of :dream-closing-beat ("
                              (or dream-thread "the oppressive obstacle giving way")
                              ") at full heat/motion/roar and CUTS SHARPLY MID-RUSH as dream-physics fractures (the grip dissolving, sound thinning, glare bleaching out — never wind down calmly!). "
                              "(2) Insert `\\n\\n* * *\\n\\n` on its own line. "
                              "(3) Paragraph 2 snaps their eyelids open FLAT ON THEIR BACK in starkly ordinary, quiet, DRY morning reality — fist clenched around twisted damp bedsheet or empty air instead of the dream's object, ordinary daylight/dust/street sounds replacing the dream roar (zero flood/glass-hall/kiln bleed; never call it 'the waking room'!), grounding 1 concrete detail of their own worn clothes/hands + 1 ordinary room detail + any bedside watcher noticing them stir — and close on ONE understated beat where they reach instinctively for yesterday or how they came to be in this bed and meet only a smooth, sudden blank. "
                              (if (= :forced-awake dream-outcome)
                                "They wake startled and ragged, still half-caught by the heat."
                                "Do NOT tell them they won — let the stark somatic snap-cut speak for itself.")
                              " NEVER use the words 'fever', 'dream', or 'amnesia' in narration.")
            max-r (long (or (:session/max-retries session) default-max-turn-retries))]
        (loop [attempt 1
               prior-v []
               narr-cost 0.0]
          (let [narr-res (invoke-runtime-role
                           (:session/llm-client session)
                           :narrator-oracle
                           (cond-> {:scene scene
                                    :wake-transition? true
                                    :dream-scene-to-contrast dream-contrast
                                    :event-summary wake-summary
                                    :narrative-cues {:outcome-band :uncontested
                                                     :intensity-tier :moderate
                                                     :friction-present? false
                                                     :physics-cue :none}
                                    :recent-prose (:session/recent-prose session)
                                    :player-input player-input
                                    :prior-violations prior-v}
                             (string? dream-closing-beat) (assoc :dream-closing-beat dream-closing-beat)))
                c1 (+ narr-cost (double (or (:cost narr-res) 0.0)))]
            (if-not (:ok? narr-res)
              (if (< attempt max-r)
                (recur (inc attempt) (conj prior-v (str "Narrator error: " (:error narr-res))) c1)
                {:ok? false :session session :error (:error narr-res) :violations [(:detail (first (:errors narr-res)))]})
              (let [narr-data (:data narr-res)
                    critic-res (verify-prose-with-critic
                                 session scene narr-data player-input
                                 {:wake-transition? true
                                  :dream-scene-to-contrast dream-contrast
                                  :dream-closing-beat dream-closing-beat
                                  :event-summary wake-summary})
                    c2 (+ c1 (double (or (:cost critic-res) 0.0)))]
                (if-not (:ok? critic-res)
                  (if (< attempt max-r)
                    (recur (inc attempt) (into prior-v (:violations critic-res)) c2)
                    {:ok? false :session session :error (:error critic-res) :violations (into prior-v (:violations critic-res))})
                  (let [w-committed (record-spoken-names-and-motifs w2 narr-data)
                        od-committed (odoyle/sync-world-delta od-sess w2 w-committed)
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
                                      (update-in [:session/stats :rollbacks] + (dec attempt))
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
                                 :dream-outcome dream-outcome
                                 :resolution-manner resolution-manner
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

(s/fdef verify-dream-prose-with-critic
  :args (s/cat :session map? :dream-st ::dream/dream-state :dream-out map? :player-input string?)
  :ret map?)
(defn- verify-dream-prose-with-critic
  "Audits fever-dream mini-game prose with :precommit-critic (:mode :dream-prose-judge)
  for zero jargon, strict 2nd-person POV, anti-quiz immersion, zero declined-facet nagging,
  and anti-puppeteering."
  [session dream-st dream-out player-input]
  (if-not (:session/critic-enabled? session)
    {:ok? true :verdict {:ok? true :verdict :approve :violations []} :cost 0.0}
    (let [critic-ctx {:mode :dream-prose-judge
                      :player-input player-input
                      :current-scene (:dream/scene dream-st)
                      :dream-thread (:dream/thread dream-st)
                      :facet-states (or (:dream/facet-states dream-st) {})
                      :recent-prose (:session/recent-prose session)
                      :prose (:prose dream-out)
                      :narrative (:prose dream-out)}
          resp (invoke-runtime-role (:session/llm-client session) :precommit-critic critic-ctx {:max-retries 2})]
      (if-not (:ok? resp)
        {:ok? false
         :error (:error resp)
         :violations ["Dream critic returned invalid verdict"]
         :cost (double (or (:cost resp) 0.0))}
        (let [v (:data resp)]
          (if (:ok? v)
            {:ok? true :verdict v :cost (:cost resp)}
            {:ok? false
             :error :critic-rejected
             :violations (mapv #(if (map? %) (:reason %) (str %)) (:violations v))
             :verdict v
             :cost (:cost resp)}))))))

(s/fdef step-dream-turn!
  :args (s/cat :session map? :player-input ::non-blank-str)
  :ret map?)
(defn- step-dream-turn!
  "Steps one turn of the dynamic-length playable Surreal Dream Mini-Game through
  :dream-weaver, S4 dream state machine (:untouched -> :offered -> :captured | :declined),
  and :precommit-critic (:dream-prose-judge) with bounded silent revision."
  [session player-input]
  (let [dream-st (:session/dream session)
        cue (dream/beat-cue dream-st)
        next-cue (when (< (:dream/beat dream-st) 5)
                   (dream/beat-cue (assoc dream-st :dream/beat (inc (:dream/beat dream-st)))))
        max-r (long (or (:session/max-retries session) default-max-turn-retries))
        dream-turn-num (inc (long (or (:dream/turn-count dream-st) (:session/turn session) 0)))
        facet-states (or (:dream/facet-states dream-st)
                         (reduce (fn [m ax]
                                   (assoc m ax (if (contains? (:dream/recorded dream-st) ax)
                                                 :captured
                                                 :untouched)))
                                 {}
                                 dream/all-axes))
        pull-order [:identity :companion :station :inventory :aptitudes :boons]
        next-pull (first (filter #(= :untouched (get facet-states % :untouched)) pull-order))
        open-facets (vec (filter #(contains? #{:untouched :offered} (get facet-states % :untouched)) pull-order))
        remaining-facets (vec (sort (:dream/remaining dream-st)))
        pacing-note (if (seq open-facets)
                      (str "Stay in-dream (:pacing :linger or :advance). Resolve the player's action FIRST, then weave ONE crisp in-story dramatic-friction pull (misrecognition, wrong assumption, urgency, crossing choice, or rising ordeal) for "
                           (or next-pull (first open-facets))
                           " (and emit it in :offered-axes). If the player shrugged off or ignored an already-:offered facet, emit it in :declined-axes immediately and NEVER nag.")
                      "All facets are settled (:captured or :declined). Escalate or resolve the dream's central ordeal so the player can actively BEAT the dream — emit :pacing :break, :wake-now true, :dream-outcome :beaten, and :resolution-manner on the turn they overcome the ordeal!")
        minigame-ctx {:dream-turn dream-turn-num
                      :current-scene (:dream/scene dream-st)
                      :turns-in-scene (long (or (:dream/turns-in-scene dream-st) 0))
                      :dream-thread (:dream/thread dream-st)
                      :recorded-dossier (into {} (map (fn [[k v]] [k (:value v)]) (:dream/seeds dream-st)))
                      :facet-states facet-states
                      :next-pull-suggestion next-pull
                      :unexplored-facets remaining-facets
                      :pacing-guidance pacing-note
                      :avoid-echoes (vec (or (:dream/motifs dream-st) []))}]
    (loop [attempt 1
           prior-v []
           total-cost 0.0
           rollbacks 0]
      (let [resp (invoke-runtime-role
                   (:session/llm-client session)
                   :dream-weaver
                   (cond-> {:world-seed (:session/world-seed session)
                            :mode :open-dream-minigame
                            :dream-minigame minigame-ctx
                            :beat-cue cue
                            :answering-beat-cue cue
                            :recent-prose (:session/recent-prose session)
                            :player-input player-input}
                     next-cue (assoc :next-beat-cue next-cue)
                     (seq prior-v) (assoc :prior-violations prior-v)))
            c1 (+ total-cost (double (or (:cost resp) 0.0)))]
        (if-not (:ok? resp)
          (if (< attempt max-r)
            (recur (inc attempt) (conj prior-v (str "Dream EDN error: " (:error resp))) c1 (inc rollbacks))
            {:ok? false :session session :error (:error resp) :errors (:errors resp) :violations prior-v})
          (let [raw-out (:data resp)
                norm-exts (mapv normalize-dream-extraction-for-s4 (:extractions raw-out))
                turn-map (cond-> {:extractions norm-exts
                                  :wake-now (boolean (:wake-now raw-out))
                                  :prose (:prose raw-out)}
                           (:pacing raw-out) (assoc :pacing (:pacing raw-out))
                           (:offered-axes raw-out) (assoc :offered-axes (:offered-axes raw-out))
                           (:declined-axes raw-out) (assoc :declined-axes (:declined-axes raw-out))
                           (:dream-outcome raw-out) (assoc :dream-outcome (:dream-outcome raw-out))
                           (:resolution-manner raw-out) (assoc :resolution-manner (:resolution-manner raw-out))
                           (:scene-label raw-out) (assoc :scene-label (:scene-label raw-out))
                           (:dream-thread raw-out) (assoc :dream-thread (:dream-thread raw-out))
                           (:new-motifs raw-out) (assoc :new-motifs (:new-motifs raw-out))
                           (:custom-entailments raw-out) (assoc :custom-entailments (:custom-entailments raw-out)))
                next-dream (dream/apply-dream-turn dream-st turn-map)]
            (if (= :ready-to-wake (:dream/phase next-dream))
              (let [sess-mid (-> session
                                 (assoc :session/dream next-dream)
                                 (update-in [:session/stats :llm-cost] + c1)
                                 (update-in [:session/stats :rollbacks] + rollbacks))]
                (wake-and-materialize! sess-mid next-dream player-input))
              (let [critic-res (verify-dream-prose-with-critic session dream-st raw-out player-input)
                    c2 (+ c1 (double (or (:cost critic-res) 0.0)))]
                (if-not (:ok? critic-res)
                  (if (< attempt max-r)
                    (recur (inc attempt) (into prior-v (:violations critic-res)) c2 (inc rollbacks))
                    {:ok? false :session session :error (:error critic-res) :violations (into prior-v (:violations critic-res))})
                  (let [next-turn (inc (:session/turn session))
                        next-sess (-> session
                                      (assoc :session/dream next-dream
                                             :session/turn next-turn)
                                      (update :session/recent-prose append-recent-prose (:prose raw-out))
                                      (update-in [:session/stats :llm-cost] + c2)
                                      (update-in [:session/stats :rollbacks] + rollbacks)
                                      (update-in [:session/stats :turns] inc)
                                      (update :session/event-log conj
                                              {:turn next-turn
                                               :phase :fever-dream
                                               :beat (:dream/beat next-dream)
                                               :scene (:dream/scene next-dream)
                                               :pacing (:pacing raw-out)
                                               :facet-states (:dream/facet-states next-dream)
                                               :input player-input
                                               :extractions norm-exts
                                               :critic (:verdict critic-res)}))]
                    {:ok? true
                     :session next-sess
                     :channel-a (:prose raw-out)
                     :channel-b {:phase :fever-dream
                                 :turn next-turn
                                 :attempts attempt
                                 :rollbacks rollbacks
                                 :rollback-reasons prior-v
                                 :beat (:dream/beat next-dream)
                                 :dream-scene (:dream/scene next-dream)
                                 :dream-pacing (or (:pacing raw-out) :advance)
                                 :dream-thread (:dream/thread next-dream)
                                 :facet-states (:dream/facet-states next-dream)
                                 :dream-outcome (:dream/outcome next-dream)
                                 :recorded (:dream/recorded next-dream)
                                 :remaining (:dream/remaining next-dream)
                                 :critic (:verdict critic-res)
                                 :cost c2}}))))))))))

(s/fdef consecutive-turns-in-locale
  :args (s/cat :event-log vector? :loc-id (s/nilable keyword?))
  :ret nat-int?)
(defn- ^:pure consecutive-turns-in-locale
  "Counts how many consecutive recent awake turns have ended in loc-id."
  [event-log loc-id]
  (if-not loc-id
    0
    (count
      (take-while
        (fn [evt]
          (and (= :awake (:phase evt))
               (= loc-id (:location evt))))
        (rseq event-log)))))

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
        summary0 (odoyle/query-engine-state od0 w0)
        cur-loc (get-in w0 [:facts :player :player/location])
        turns-here (consecutive-turns-in-locale (vec (or (:session/event-log session) [])) cur-loc)]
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
                     :player-profile (player-profile-summary w0)
                     :odoyle-summary (dissoc summary0 :dormant-arcs)
                     :known-locales (known-locales-map w0)
                     :other-known-npcs (absent-known-npcs w0)
                     :turns-in-current-locale turns-here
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
                cost2 (+ cost1 (:cost st-after))
                retryable-tvs (filterv #(contains? #{:invalid-rel-delta
                                                     :invalid-time-delta
                                                     :invalid-time-of-day
                                                     :invalid-beat-publicity
                                                     :amnesia-invariant-violation
                                                     :dormant-arc-hijack
                                                     :companion-separation-required}
                                                   (:kind %))
                                       (:transition-violations st-after))]
            (cond
              (not (:ok? eval-res))
              (let [v [(:detail eval-res)]]
                (if (< attempt max-retries)
                  (recur (inc attempt) (into prior-violations v) cost2 (inc rollbacks))
                  {:ok? false :session session :error :sandbox-error :violations (into prior-violations v)}))

              (seq retryable-tvs)
              (let [v (mapv #(str "Transition API violation (" (name (:kind %)) "): " (:reason %)) retryable-tvs)]
                (if (< attempt max-retries)
                  (recur (inc attempt) (into prior-violations v) cost2 (inc rollbacks))
                  {:ok? false :session session :error :transition-api-error :violations (into prior-violations v)}))

              :else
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
                    edge-cues (edge-triggered-effect-cues w0 w-final)
                    scene-final (assoc (build-narrator-scene-packet od-final w-final)
                                       :active-effect-cues edge-cues)
                    absent-names (mapv :name (absent-known-npcs w-final))
                    loc-after (get-in w-final [:facts :player :player/location])
                    loc-changed (when (not= cur-loc loc-after) {:from cur-loc :to loc-after})
                    known-before (set (vals (:known-names summary0)))
                    known-after (set (vals (:known-names (odoyle/query-engine-state od-final w-final))))
                    newly-introduced (vec (sort (cset/difference known-after known-before)))
                    lazy-catchup (compute-stale-return-catchup w0 w-final)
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
                               (cond-> {:scene scene-final
                                        :event-summary event-summary
                                        :narrative-cues cues
                                        :recent-prose (:session/recent-prose session)
                                        :player-input player-input
                                        :prior-violations prior-violations}
                                 (seq absent-names) (assoc :absent-known-npcs absent-names)
                                 (seq newly-introduced) (assoc :newly-introduced-names newly-introduced)
                                 lazy-catchup (assoc :lazy-catchup lazy-catchup))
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
                                      :outcome-band (:outcome-band cues)
                                      :newly-introduced-names newly-introduced
                                      :absent-known-npcs absent-names
                                      :location-changed loc-changed})
                        cost4 (+ cost3 (double (or (:cost critic-res) 0.0)))]
                    (if-not (:ok? critic-res)
                      (if (< attempt max-retries)
                        (recur (inc attempt) (into prior-violations (:violations critic-res)) cost4 (inc rollbacks))
                        {:ok? false :session session :error (:error critic-res) :violations (into prior-violations (:violations critic-res))})
                      (let [;; Persist spoken NPC introductions into O'Doyle :knows + new motifs for echo cooldown
                            w-with-motifs (cond-> (record-spoken-names-and-motifs w-final narr-data)
                                            (some? (:fever-beat-conviction scene-final))
                                            (world/assert-fact :player :dream/conviction-narrated? true))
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
                                   :active-effect-cues edge-cues
                                   :lazy-catchup lazy-catchup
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
                                                   :phase :awake
                                                   :location (get-in w-with-motifs [:facts :player :player/location])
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
