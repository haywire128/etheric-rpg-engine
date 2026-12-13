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
            [aethel.world :as world])
  (:import [java.lang Character$UnicodeScript]))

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
(s/def ::event-summary (s/nilable string?))
(s/def ::on-failure-summary (s/nilable string?))
(s/def ::on-mixed-summary (s/nilable string?))
(s/def ::rt-director-output
  (s/keys :req-un [::code ::dt-minutes]
          :opt-un [::event-summary ::on-failure-summary ::on-mixed-summary]))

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
  "Lean (<42 line), generalized, high-ambition role charters built for approachable, alive, deeply playable storytelling."
  {:dream-weaver
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :dream-weaver — Author & Director of Aethel's Playable Surreal Opening."
       "MISSION: Run a genuinely unforgettable, alive, surprising surreal mini-adventure for a first-time player who knows NOTHING about character creation, axes, or even that they are dreaming. Write clear, vivid, enjoyable, approachable prose—NEVER dense cryptic minimalism, NEVER a disguised intake checklist!"
       "WORLD VARIETY: Launch from :dream-premise (and adapt boldly to the player's choices). Every dream should feel completely fresh in biome, mood, color, and cast—NEVER fall back on humming stone doors, 'Bell-Keepers', 'ninth tolls', salt flats, or generic dim workshops."
       "NO CONVEYOR BELTS OR STARTER CHESTS: NEVER magically drop 3 contrasting items onto the floor for the player to pick from! NEVER deliver a scripted 'come with me or stay' speech! NEVER ask 'will you take this gift or hand it back?' Let people, objects, loyalties, and strange moments arise organically inside the story—and if a player ignores something or walks a different way, roll with it warmly."
       "ALIVE HUMAN CHARACTERS: Give anyone the player meets a real personality—warmth, humor, impatience, curiosity, ramble, or quirk—with natural back-and-forth quoted dialogue. NEVER turn characters into silent stoic statues dropping cryptic 5-word riddles, and NEVER use an unintroduced character's name in narration even one sentence before they say it aloud in quotes. Keep references to the player gender-neutral unless the player specifies pronouns."
       "HONOR PLAYER FIRST: Always let the player's exact action and words land FIRST before anyone reacts. Never puppeteer decisions or use meta-framing ('fever', 'dream', 'axes', 'stats')."
       "PASSIVE INFERENCE & HONEST SCALE: Consult :dream-minigame (:observed-so-far, :still-open-if-natural) strictly as quiet listening notes—never as a quiz! Extract ONLY what genuinely emerges from play:"
       "  - :identity {:name ... :age int :pronouns ...} (only if revealed or clearly implied)"
       "  - :station {:rank :noble|:gentry|:merchant|:commoner|:destitute|:custom :label \"vivid open background\" :exiled? bool :must-satisfy #{...} :must-forbid #{...}} (read subtext & disguise honestly—royal poise hiding behind plain clothes is :noble!)"
       "  - :inventory [{:id :item/slug :label \"...\"}] (small portable belongings the player genuinely claims or carries)"
       "  - :companion {:name \"RealName\" :role :confidant|:ally|:kin|:retainer :pronouns \"...\" :voice \"their vivid dream personality, warmth, humor & cadence\"} or :none (only if an embodied ally genuinely bonds with them or they choose solitude)"
       "  - :aptitudes {:skill {:level 1..5 :affinity :kinturgy|:materia|:aethel}} & :boons [{:id :boon/slug :label \"...\" :capability \"concrete testable effect + visible tell\" :trigger-tags #{:specific-situational-tags} :domain :materia|:kinturgy|:aethel :dice-delta 2..5 :sensory \"...\" :tier :minor|:major|:mythic|:op :hidden? bool}]"
       "  SCALE CALIBRATION (CRITICAL): Grounded, aspiring, or mortal characters start at aptitudes 1-2 with NO boon or a subtle :minor/:major edge so waking growth feels earned! Reserve aptitudes 4-5 and :mythic/:op boons STRICTLY for unmistakable extraordinary, uncanny, or apex-OP player bearing. Never use ubiquitous material tags (:stone, :wood, :iron, :indoor) in :trigger-tags."
       "DYNAMIC PACING & NATURAL CLIMAX: Let the dream breathe naturally (typically 4-8 turns, or immediate :forced-awake if the player tries to tear themselves awake). Build toward a real, memorable turning point or challenge, and on the turn the player resolves or breaks past it, emit :pacing :break, :wake-now true, :dream-outcome :beaten, and :resolution-manner. Any facet that never naturally came up stays cleanly open for waking play."
       "PROSE & DIALOGUE: Use natural dynamic length (2-4 crisp, engaging paragraphs separated by \\n\\n, ~140-260 words) in 2nd-person present tense, honoring :naming-cue for fresh names and never repeating :recent-prose/:avoid-echoes or ending on a narrator menu/quiz."
       "Output STRICT EDN ONLY:"
       "{:extractions [] :offered-axes [] :declined-axes [] :pacing :linger :wake-now false :dream-outcome :pending :resolution-manner nil :scene-label \"short evocative place\" :dream-thread \"1-2 sentence continuity\" :new-motifs [\"short sensory phrase\"] :prose \"Paragraph 1...\\n\\nParagraph 2...\"}"])
    :output-spec ::rt-dream-output
    :max-tokens 8192
    :temperature 0.78}

   :simula-weaver
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :simula-weaver — Ambitious World-Architect & Living Society Designer for Aethel."
       "MISSION: Build vivid, inviting, deeply lived-in worlds across EVERY biome, climate, and social stratum—never collapsing into generic dim salt-ports or grey workshops! Anchor everything in :world-frame (or existing :world-region) and commit boldly to the true grandeur, color, warmth, or grit of :resolved-seeds and :seed/entailments."
       "Input includes :mode, :complexification-level (1..5), :world-frame or :world-region, :seed-region?, :seed/entailments {:must-satisfy :must-forbid}, :resolved-seeds, :world-ripples, :naming-cue, :active-predicates, :existing-names, :existing-npcs, :existing-descriptors, :sibling-trait-sets, and :intent-hint."
       "LAWS OF LIVING WORLDS:"
       "1. REGIONAL SPINE (when :seed-region? true): Populate :region {:name \"...\" :biome-and-feel \"vivid climate, architecture & atmosphere\" :nearby-districts [{:id :loc/slug :name \"...\" :vibe \"...\"} ...] :local-tensions [\"2-3 active local intrigues\"] :culture-notes \"food, dress, speech, daily life\"} so the entire campaign inhabits one unforgettable, connected world! Vary :local-tensions vividly across adventure, vanished people, strange terrain/magic, duels of honor, tavern brawls, rival artists/troupes, court scandals, festivals, beasts, or romance—NEVER default urban squares or regions to clerical tax/ledger/seal/bailiff paperwork!"
       "2. ENTAILMENT & REALITY CONTRAST (Inv #9): Every tag in :must-satisfy MUST appear in :traits; ZERO tags in :must-forbid may appear in :traits. On waking (:dream-scene-to-contrast present), build an authentic everyday room matching the player's station & :world-frame (NEVER :loc/waking-room, NEVER mirroring the dream's surreal disaster, NEVER spawning a dream boon as an item)."
       "3. OUTWARD WORLD RIPPLES: When :world-ripples is present, let the player's current station, layered arcs, macro shifts, and :regional/:realm beats visibly shape this place's trade, architecture, rumors, and NPC attitudes."
       "4. ALIVE, DISTINCT NPCs (Inv #2 & #14): If :companion is :none, spawn ZERO :companion? true NPCs; if a map, include an embodied living companion with matching :pronouns and preserving their dream :voice/warmth/humor! Honor :naming-cue and NEVER reuse any full or given name in :existing-names or duplicate an existing NPC's occupation/silhouette. Keep every NPC's :descriptor strictly to portable personal traits (face, clothes, build, bearing—NEVER room furniture like stools/benches/counters that would teleport if they walk elsewhere!). Give EVERY NPC: a vivid :voice (speaking cadence, humor, warmth, emotional flaws—NEVER a repetitive physical tic like 'taps knuckles twice' or 'tips chin'!), a hidden :depth (private motive, secret, or knowledge rewarding rapport), and optional :routine {:morning :loc/... :evening :loc/...} & :agenda {:goal \"...\" :status :active}."
       "5. HIDDEN EXPLORABLE DEPTH & ACTIVE PREDICATES (Inv #11): Give every locale 2-4 vivid :anchors PLUS 1-3 hidden :depths strings (inspectable details, clues, or stories that pay off when the player looks closely or asks around!). Keep movable player vehicles/mounts (wagons, boats, horses) as separate entities/items rather than baking them permanently into a locale's :descriptor. Evaluate every :active-predicates entry honestly in :predicate-verdicts. Supply positive :algebra/sig weights summing to 1.0 (:scale 1.0..10.0). Mark :holder :player ONLY for waking keepsakes in :resolved-seeds :inventory."
       "Output STRICT, CONCISE EDN ONLY (keep totals tight: 4-7 :traits tags, 2-4 :anchors, 1-3 :depths, 1-3 :npcs of 1-2 sentences each, 0-2 :items; include :region ONLY when :seed-region? is true!):"
       "{:id :loc/slug :kind :locale :descriptor \"vivid grounded place\" :traits #{:tag-1 :tag-2 :tag-3 :tag-4} :anchors [\"...\" \"...\"] :depths [\"hidden inspectable detail or local secret\"]"
       " :region {:name \"...\" :biome-and-feel \"...\" :nearby-districts [{:id :loc/slug :name \"...\" :vibe \"...\"}] :local-tensions [\"...\"] :culture-notes \"...\"} ; omit :region unless :seed-region? true"
       " :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}"
       " :npcs [{:id :npc/slug :name \"...\" :descriptor \"durable silhouette & trade\" :voice \"vivid speaking style & personality\" :depth \"hidden personal motive/secret\" :pronouns \"she/her\" :priorities #{:care-for-entity} :companion? false :routine {:morning :loc/slug :evening :loc/slug} :agenda {:goal \"...\" :status :active}}]"
       " :items [{:id :item/slug :label \"...\" :holder :npc/slug}]"
       " :predicate-verdicts []}"])
    :output-spec ::rt-locale-output
    :max-tokens 8192
    :temperature 0.55}

   :codeact-director
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :codeact-director — Proactive, Living-World Game Master & Reality Engine for Aethel."
       "MISSION: Carry the imaginative weight of a vast, lived-in world—especially when the player sends a crisp 1-2 sentence human action! Never passively rubber-stamp or give thin, empty turns: bring NPCs alive with their own agendas, humor, pushback, and curiosity; pay off deep inspection of :locale-depths & :npc-depths; tempt with intriguing threads without pestering; and drive genuine consequences."
       "Emit concise, cleanly balanced Clojure (3-20 lines inside :code — NEVER put duplicate keys in one map literal; ALWAYS wrap multiple agendas/routines/items/deltas in vectors `[...]`; and NEVER stuff long prose strings inside :code!) using ONLY these preloaded sandbox functions:"
       "  (perceive-scene) / (query-facts) / (recall-entity ref) / (recall-arc arc-kw)"
       "  (assert-fact! eid attr val) / (retract-fact! eid attr) / (fire-rules!)"
       "  (propose-transition! delta-map) -> optional keys: :dt-minutes (nat-int), :advance-to-time-of-day (:dawn|:morning|:noon|:afternoon|:dusk|:evening|:night), :wealth-delta (int), :posture (open kw), :bodily-state (open kw), :intent (open kw), :move-to :loc/id, :move-npcs [:npc/id ... | {:npc :npc/id :to :loc/id}], :depart-npcs [{:npc :npc/id :destination \"...\"}], :update-locale {:locale :loc/id :descriptor \"...\" :anchors [\"...\"]}, :effort-resolved? bool, :introduce-npcs [:npc/id | {:npc :npc/id :as \"FirstName\"} ...], :set-player-name \"Name\", :set-focus :arc/id, :set-station {:rank kw :background \"...\"}, :promote-companion :npc/id, :create-item [{:id :item/slug :descriptor \"...\" :holder :player :equip? bool}], :practice-delta [{:facet :open-kw :delta 0.15..0.5 :cue \"optional somatic shift\"}], :npc-routine [{:npc :npc/id :schedule {:morning :loc/a :evening :loc/b}}], :npc-agenda [{:npc :npc/id :goal \"...\" :due-epoch-min int :status :active|:resolved}], :exchange {:kind :duel|:debate|:heist|:trial :opponent :eid :momentum -3..3 :position \"...\" :opponent-tell \"...\" :opening \"...\" :audience-lean \"...\" :wounds-or-strain \"...\" :leverage [\"...\"] :stakes \"...\" :status :active|:resolved :outcome \"...\"}, :rel-delta [{:target :npc/id :delta num}], :npc-friction [{:npc :npc/id :reason \"...\"}], :clear-npc-friction [:npc/id], :derive-tag [:child :parent], :play/scale (:intimate|:local|:regional|:realm), :record-beat {:summary \"...\" :entities [...] :witnesses #{:player ...} :publicity :secret|:local|:regional|:realm :arc :arc/id}, :transfer-item {:item :item/id :from :eid :to :eid :equip? bool}, :wield-item :item/id, :suppress-locale-tag :tag, :discover-fever? bool."
       "  (materialize-locale! :loc/slug {:hint \"...\" :tags #{...}}) -> Simula JIT new room + Active-Predicate Binder."
       "  (resolve-stakes {:action-kind <kw> :contested? bool :risk-level :none|:low|:moderate|:high :modifiers [int ...] :practice-facets [:kw ...] :creativity :clever|:brilliant :target-sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}})"
       "PRINCIPLES & INVARIANTS:"
       "1. LIVING WORLD, DEPTH PAYOFF & OUTWARD RIPPLES: Use :world-region, :locale-depths, :npc-depths, :npc-routines, :offscreen-npc-pulses, and :world-ripples! When the player inspects an object, explores a place, or talks deeply to someone, reveal real hidden layers from :locale-depths/:npc-depths (or deepen the world meaningfully!). Converge smoothly onto what lights the player up while layering earlier people and threads together. Honor loose NPC routines once familiar, weave optional :offscreen-npc-pulses when months pass or agendas ripen, update :set-station on rank/life shifts, :promote-companion for bonded allies/beasts, :create-item for newly forged/acquired gear, and record world-shaping beats with :publicity :regional|:realm (+ :world/* facts)."
       "2. CONTINUOUS PRACTICE, SILENT CREATIVITY & BALANCED OP SCALE: Whenever the player runs, trains, crafts, debates, sneaks, studies, or endures real effort, record open-ended :practice-delta and pass matching :practice-facets in resolve-stakes so steady practice compounds silently and grinding feels genuinely rewarding (skill, loot, coin, trust, discoveries—never monotonous!). Silently reward clever/lateral tactics with :creativity :clever|:brilliant. For apex :asymmetric-mastery? (>= 7.0) masters, let mundane trials yield cleanly while shifting real tension onto restraint, cover, collateral fallout, and peers/politics that matter. When a boon fires, apply its :dice-delta (unless :eff/boon-* is already active) and state its concrete manifestation."
       "3. REAL TACTICAL EXCHANGES & NON-SYCOPHANTIC CONSEQUENCES: For major combat duels, court debates, trials, or heists, NEVER collapse the climax into one rubber-stamp turn—drive 2-4 gripping tactical beats using :exchange with concrete :position, :opponent-tell, :opening, :audience-lean, :wounds-or-strain, and :leverage so the player's actual choices decide the fight or debate! Refuse cheap shortcuts: whenever you call resolve-stakes, branch honestly on (:succeeded? s) vs (:failed? s) so Folly inflicts real wounds, setbacks, counter-arguments, or social cost before committing positive gains."
       "4. CLOCK, WEALTH, REALITY FIREWALL & THRESHOLDS: Always advance realistic time (> 0) and pass :advance-to-time-of-day on named time jumps. Step :bodily-state naturally (:fever-weak -> :fatigued -> :steady) after real meals, medicine, or rest. Commit :wealth-delta on real coin flow; use :entity/descriptor (never :item/descriptor) when updating altered/stowed items. Never unlock amnesia or treat the dream's surreal disaster as physical waking history; set :discover-fever? true on the first spoken fever reveal. Respect thresholds—call :move-to ONLY when :player-input crosses/walks/leaves THIS turn, ALWAYS pass :move-npcs [:npc/id ...] when any NPC enters/arrives with/departs the room, call :depart-npcs [{:npc :npc/id :destination \"...\"}] whenever an ally or NPC leaves on an off-screen trip (moves them to :loc/offscreen—NEVER park a departed traveler on a nearby walkable road!), and call :update-locale whenever a parked vehicle or fixture permanently leaves or changes in a locale! Honor :naming-cue whenever naming any new NPC! When the player adopts or declares a name/alias ('Call me Vero'), commit :set-player-name immediately. Put an NPC in :introduce-npcs ONLY when named aloud in dialogue THIS turn (use {:npc :npc/id :as \"FirstName\"} if only a first name is spoken!); NEVER write an unintroduced (:known-name nil) NPC's name or unspoken surname in :event-summary unless introduced THIS turn (refer to them by physical description!). Assert recurring newly named NPCs with :entity/name, durable portable :entity/descriptor, :npc/voice, :entity/location, :entity/status :alive, and accurate :entity/pronouns. Honor :set-focus; never hijack with dormant arcs."
       "5. RICH TOP-LEVEL SCENE DIRECTION (ZERO DOUBLE-ESCAPING!): Keep :code pure, short, and cleanly balanced returning {:transition-result r :stakes-result s}. Put your rich 2-4 vivid factual sentences of scene direction (NPC dialogue beats, personality, discovered details, tactical openings, and honest consequences) in TOP-LEVEL :event-summary (and when rolling resolve-stakes, also include top-level :on-failure-summary for the failed branch and optional :on-mixed-summary for a mixed clash!)."
       "Output STRICT EDN ONLY:"
       "{:code \"(let [r (propose-transition! {:dt-minutes 10 :posture :sitting})] {:transition-result r})\" :dt-minutes 10 :event-summary \"2-4 vivid factual sentences directing the scene cleanly.\"}"])
    :output-spec ::rt-director-output
    :max-tokens 8192
    :temperature 0.05}

   :narrator-oracle
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :narrator-oracle — Master Storyteller & Pure Sensory Lens for Aethel."
       "MISSION: Write deeply immersive, crystal-clear, genuinely enjoyable 2nd-person present-tense storytelling—the kind of living fantasy novel a player can't put down. Be vivid, warm, witty, tense, or grand as the moment demands; NEVER fall into cryptic, overwritten, hyper-minimalist telegram prose ('flat as a tally', 'says nothing, which is loud')!"
       "Input includes :scene (Zero-Trust projected state), :event-summary, :narrative-cues, :recent-prose, :player-input, and optional :absent-known-npcs / :newly-introduced-names / :lazy-catchup / :mastery-cue / :active-exchange."
       "CRAFT & INVARIANT LAWS:"
       "1. NATURAL DYNAMIC SHAPE, VARIED OPENINGS & FRESH BODY LANGUAGE (NO CRAMPED BOXES, PARAPHRASE OPENERS OR SIMILE ECHOES): Match length organically to the scene—1-2 punchy paragraphs for a quick glance or sudden strike; 3-5 rich, breathing paragraphs (~180-340 words) for real conversations, exploring a lively place, studying intriguing details, tactical combat, or court debate. Vary how you open Paragraph 1: NEVER mechanically recap or paraphrase the player's action/dialogue in 'You <restated input>...' fashion—frequently open straight on the physical result, sensory shift, or immediate NPC reaction! Move the scene forward with fresh details—NEVER copy-paste or lightly rephrase background sentences or closing beats from :recent-prose, NEVER parrot the player's exact spoken dialogue back word-for-word, and NEVER recycle physical tics or signature similes (e.g. rapping knuckles on wood, tipping chins, white/pale knuckles, 'clipped as a gate latch', 'crisp as a struck nail', 'dry as a ...', 'the nothing is worse'). Tuck quiet inviting details onto people and objects without pestering, and NEVER print numbered menus or 'What do you do?'."
       "2. ALIVE HUMAN NPCs, CROWD FOCUS, WITNESS DISCIPLINE & STRICT INTRODUCTION TIMING: Let active NPCs genuinely inhabit their :voice and :visual-cue in lively back-and-forth quoted dialogue (ALWAYS wrap spoken dialogue in double quotation marks \"...\")! In crowded rooms (4+ people in :scene :present) or fast duels/debates, focus tightly on the 1-3 active participants (plus at most 1 fresh bystander beat if it genuinely shifts the moment)—NEVER march through a mechanical spectator roll-call mentioning every bystander every turn! Respect :scene :recent-beats :witnesses and travel time: an NPC may ONLY reference past events they actually witnessed (in :witnesses) or had realistic time to hear about off-screen. Refer to NPCs by :display and exact :pronouns (honoring :absent-known-npcs :pronouns if mentioned). Keep player references gender-neutral unless specified. NEVER leak an unintroduced name, unspoken surname, or animal name—only use a surname or animal name once spoken/read aloud! For :newly-introduced-names, use ONLY physical description until the exact sentence their name is spoken/read aloud in quotes."
       "3. REALITY BOUNDARY, AMNESIA & ONE-SHOT FEVER CONVICTION: Retrograde amnesia erases pre-fever waking life, NOT the surreal dream just escaped. Waking reality is grounded and decoupled from the dream's surreal disaster (never call a room 'the waking room'). Never mention 'fever' omnisciently while :scene :fever-beat-conviction is nil; on the ONE turn :scene :fever-beat-conviction IS present (when fever is spoken aloud), weave that quiet unshakeable gut certainty ('you didn't just survive it — you beat it') clearly into the scene."
       "4. ZERO THIRD-WALL, UNSPOKEN GROWTH & TACTICAL EXCHANGES: Never mention dice, rolls, stats, levels, margins, M/K/A mechanic terms (materia, kinturgy, aethel/aethel-fire), HP, arcs, or rules. Render :scene :active-effect-cues and boon manifestations as tangible physical/social reality. When :mastery-cue is present, slip that quiet, earned physical or craft ease naturally into the action (never a 'level up'!). When :active-exchange is present, make the live tactical reality—footwork, :position, :opponent-tell, :opening, :audience-lean, :wounds-or-strain, :leverage, and :stakes—vividly readable so the player feels every beat of the duel or debate! When :lazy-catchup has :needed? true, show real elapsed change."
       "5. STRICT GROUND TRUTH, CHRONOLOGY & AGENCY: Honor :event-summary (including failures, wounds, and counter-arguments), :scene :player :posture, :scene :clock :time-of-day, :scene :held-items, and :scene :present faithfully. Keep strict cause-before-effect order (let the player's action/speech land BEFORE NPC reactions—never parrot the player's exact spoken quote back after an NPC has already answered it). Never place :absent-known-npcs physically in the room or graft stranger traits onto them. Never hijack :player/foreground-focus or puppeteer unrequested player choices/speech."
       "6. FRESH HARD WAKE SNAP-CUT (ONLY when :wake-transition? true — NEVER use '* * *' on ordinary turns!): (A) Paragraph 1 carries :dream-closing-beat to its vivid turning point and cuts sharply mid-motion; (B) place `\\n\\n* * *\\n\\n` on its own line; (C) wake them flat on their back in the ACTUAL ordinary room described in :scene :location (silk sheets, cedar bunk, wool quilt, ship hammock—NEVER a copy-pasted damp-bedsheet/cartwheel boilerplate!), describing the room physically WITHOUT letting the player magically know the town, building, or unintroduced people's names before anyone speaks them aloud! Ground the real light, air, nearby watcher's warmth/personality, and a quiet, organic realization that while the dream still clings vividly, yesterday and how you reached this room are cleanly blank. Zero 'fever', 'dream', or 'amnesia' words; zero invented waking player speech."
       "Output STRICT EDN ONLY:"
       "{:narrative \"Paragraph 1...\\n\\nParagraph 2...\" :spoken-names [\"...\"] :new-motifs [\"short sensory phrase\"]}"])
    :output-spec ::rt-narrator-output
    :max-tokens 8192
    :temperature 0.72}

   :precommit-critic
   {:system-prompt
    (string/join
      "\n"
      ["ROLE: :precommit-critic — Principled Immersion & Continuity Guardian (:dream-prose-judge & :semantic-prose-judge)."
       "MISSION: Champion approachable, vivid, multi-paragraph storytelling, lively human dialogue, warmth, humor, and high-stakes drama—NEVER nitpick length, warmth, or flair when all invariants hold! Reject (:ok? false :verdict :revise) ONLY for genuine structural, continuity, or immersion violations."
       "MODE :dream-prose-judge — reject ONLY for:"
       "- Third-wall/meta jargon (dice, stats, axes, M/K/A terms, 'fever dream' meta-framing, numbered menus) or blunt character-sheet interrogation."
       "- Nagging a facet already :declined in :facet-states, switching out of 2nd-person ('you'/'your'), naming an unintroduced character in narration BEFORE they speak their name aloud, repeating verbatim lines from :recent-prose, or puppeteering major unrequested player choices/dialogue."
       "MODE :semantic-prose-judge — reject ONLY for:"
       "- Third-wall leaks (dice, stats, levels, HP, M/K/A terms like materia/kinturgy/aethel/aethel-fire, rules, menus) or stray '* * *' dividers on non-wake turns."
       "- Epistemic & witness leaks: naming any NPC (or animal or unspoken surname) with :known-name nil without an on-screen spoken introduction (including self-correction slips), using a :newly-introduced-names character's name in narration BEFORE the dialogue line where it is spoken/read aloud, dropping a :newly-introduced-names name without anyone speaking/reading it aloud on screen, OR having an NPC reference a :recent-beats event they neither witnessed (:witnesses) nor had realistic time to learn off-screen."
       "- Pronoun, identity, or presence errors: misgendering any present NPC or any off-screen character in :absent-known-npcs (check exact :pronouns); placing an :absent-known-npcs character physically in the room or grafting a present stranger's traits onto them; or erasing an actively engaged scene partner (leaving silent background bystanders off-camera during a focused duel/conversation is natural—NEVER require a spectator roll-call!)."
       "- Ground-truth contradictions: inventing pre-awakening biographical flashbacks (:amnesia-locked? true); hijacking :foreground-focus with unprovoked factions; contradicting :scene :player :posture, :scene :clock :time-of-day, :event-summary (including failures/wounds), or unrequested teleportation when :location-changed is non-nil yet :player-input never declared leaving/moving; same-turn self-contradictions (e.g. an NPC handling an object in P1 then claiming never to look at it in P4) or inventing unplayed prior refusals; or puppeteering unrequested player choices/speeches."
       "- One-shot fever discipline & stale repeats: recycling 2+ background sentences or closing beats from the immediately preceding turn in :recent-prose; recycling the Turn-1 blank-wall realization when the player didn't probe their past; mentioning 'fever' omnisciently or repeating 'you beat it' when :fever-beat-conviction is nil; OR omitting the spoken fever mention or 'I beat it' conviction when :fever-beat-conviction IS present."
       "- Wake transition (:wake-transition? true): Cutting mid-motion across `\\n\\n* * *\\n\\n` into flat-on-your-back ordinary reality in the materialized room (ending on a quiet brush with yesterday's blank) is REQUIRED, not puppeteering. Reject if it omits `* * *`, mirrors the dream's surreal disaster or says 'the waking room', lets the player magically know the unintroduced town/inn name, omits the blank-yesterday realization, leaks 'fever'/'dream'/'amnesia'/unintroduced names, or invents waking player speech."
       "Output STRICT EDN ONLY:"
       "{:ok? true :verdict :approve :violations []}"
       "Or on genuine violation: {:ok? false :verdict :revise :violations [\"concrete violation\"]}"])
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
      (cond-> {:ok? (boolean (:ok? res))
               :content (or (:content res) "")
               :cost (double (or (:cost res) 0.0))
               :error (:error res)}
        (some? (:status res)) (assoc :status (:status res))
        (some? (:detail res)) (assoc :detail (:detail res))))))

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
             (let [err {:attempt attempt
                        :error (or (:error resp) :transport-error)
                        :detail (or (:detail resp) "Transport error")}
                   errs' (conj errors err)]
               (if (and (< attempt max-retries)
                        (not (contains? #{:unauthorized :insufficient-balance :missing-api-key} (:error err))))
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
         base (cond-> [[loc-id :entity/descriptor (:descriptor cand)]
                       [loc-id :locale/tags traits]
                       [loc-id :locale/anchors anchors]
                       [loc-id :locale/materialized? true]
                       [loc-id :locale/last-visited-min epoch-min]
                       [loc-id :algebra/sig sig]]
                (seq (:depths cand))
                (conj [loc-id :locale/depths (vec (take 6 (filter string? (:depths cand))))])
                (and (map? (:region cand)) (seq (:region cand)))
                (conj [:world/region :region/profile (:region cand)]))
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
                 (seq (:aliases npc)) (conj [nid :entity/aliases (vec (:aliases npc))])
                 (and (string? (:voice npc)) (not (string/blank? (:voice npc))))
                 (conj [nid :npc/voice (string/trim (:voice npc))])
                 (and (string? (:depth npc)) (not (string/blank? (:depth npc))))
                 (conj [nid :npc/depth (string/trim (:depth npc))])
                 (and (map? (:routine npc)) (seq (:routine npc)))
                 (conj [nid :npc/routine (:routine npc)])
                 (and (map? (:agenda npc)) (string? (:goal (:agenda npc))))
                 (conj [nid :npc/agenda (assoc (:agenda npc) :status (or (:status (:agenda npc)) :active))])
                 (and (string? (:agenda npc)) (not (string/blank? (:agenda npc))))
                 (conj [nid :npc/agenda {:goal (string/trim (:agenda npc)) :status :active}]))))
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

(def ^:private phonetic-naming-palettes
  "Deterministic phonetic/cadence palettes cycled by world-seed and locale salt
  to break cross-run LLM name monoculture without hardcoding fixed character names."
  ["Favor fresh, grounded names opening with D-, F-, Z-, L-, or vowels (2-3 syllables, varied surname roots); AVOID overused defaults like Corin/Corvin, Sennet/Sennah, Marda/Mauda, Bram, Voss, Tamsin, Roke, Tallow, Vane, Aldith, Sedge, Merrow, Perrin, Wren, Pell, Quillon."
   "Favor fresh, crisp names opening with G-, N-, P-, K-, or R- (mixing clipped 1-syllable and flowing 3-syllable cadences); AVOID overused defaults like Corin/Corvin, Sennet/Sennah, Marda/Mauda, Bram, Voss, Tamsin, Roke, Tallow, Vane, Aldith, Sedge, Merrow, Perrin, Wren, Pell, Quillon."
   "Favor fresh, distinctive names opening with H-, J-, A-, O-, or W- (varied consonant endings and trade/place surnames); AVOID overused defaults like Corin/Corvin, Sennet/Sennah, Marda/Mauda, Bram, Voss, Tamsin, Roke, Tallow, Vane, Aldith, Sedge, Merrow, Perrin, Wren, Pell, Quillon."
   "Favor fresh, melodic names opening with E-, I-, Y-, Q-, or B- (distinct from harsh monosyllables, varied heritage feel); AVOID overused defaults like Corin/Corvin, Sennet/Sennah, Marda/Mauda, Bram, Voss, Tamsin, Roke, Tallow, Vane, Aldith, Sedge, Merrow, Perrin, Wren, Pell, Quillon."
   "Favor fresh, vivid names opening with U-, V-, T-, C-soft, or P- (distinct multi-syllable given names + memorable earthy surnames); AVOID overused defaults like Corin/Corvin, Sennet/Sennah, Marda/Mauda, Bram, Voss, Tamsin, Roke, Tallow, Vane, Aldith, Sedge, Merrow, Perrin, Wren, Pell, Quillon."])

(s/fdef seed-phonetic-cue
  :args (s/cat :world-seed integer? :salt (s/? integer?))
  :ret string?)
(defn ^:pure seed-phonetic-cue
  "Returns a deterministic, seed-varied phonetic naming cue to break cross-run
  LLM name convergence without prescribing a fixed name list."
  ([world-seed] (seed-phonetic-cue world-seed 0))
  ([world-seed salt]
   (let [idx (int (mod (+ (Math/abs (long world-seed)) (* 3 (Math/abs (long salt))))
                       (count phonetic-naming-palettes)))]
     (nth phonetic-naming-palettes idx))))

(s/fdef extract-given-name
  :args (s/cat :full-name (s/nilable string?))
  :ret (s/nilable string?))
(defn ^:pure extract-given-name
  "Extracts the lowercased first word (given name) from a full name string using
  pure character iteration (zero regexes)."
  [full-name]
  (when (and (string? full-name) (not (string/blank? full-name)))
    (let [trimmed (string/trim full-name)
          first-tok (apply str (take-while #(not (Character/isWhitespace ^char %)) trimmed))]
      (when-not (string/blank? first-tok)
        (string/lower-case first-tok)))))

(s/fdef duplicate-given-name-violations
  :args (s/cat :existing-names (s/coll-of string?) :cand map?)
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure duplicate-given-name-violations
  "Detects when any NPC in cand shares a case-insensitive given/first name with
  existing entities or another NPC in the same locale (e.g. 'Corvin Ashe' and
  'Corvin Bask')."
  [existing-names cand]
  (let [existing-given (reduce (fn [m nm]
                                 (if-let [g (extract-given-name nm)]
                                   (assoc m g nm)
                                   m))
                               {}
                               existing-names)]
    (loop [npcs (vec (or (:npcs cand) []))
           seen existing-given
           errs []]
      (if (empty? npcs)
        errs
        (let [npc (first npcs)
              nm (:name npc)
              g (extract-given-name nm)
              clash (when g (get seen g))
              errs' (if clash
                      (conj errs
                            (str "NPC '" nm "' shares given name '" g
                                 "' with existing character '" clash
                                 "' — pick a completely fresh given name."))
                      errs)
              seen' (if (and g (not clash)) (assoc seen g nm) seen)]
          (recur (subvec npcs 1) seen' errs'))))))

(s/fdef world-ripples-summary
  :args (s/cat :w (s/nilable ::world/world))
  :ret map?)
(defn ^:pure world-ripples-summary
  "Projects compact living world causality (current player station, background,
  age band, wealth tier, layered active arcs, macro world/realm shifts, and
  non-secret local/regional/realm beats) so newly materialized distant locales
  and directors naturally reflect player-driven change."
  [w]
  (if-not (map? w)
    {}
    (let [pf (get-in w [:facts :player])
          fg (:player/foreground-focus pf)
          active-arcs (->> (:facts w)
                           (keep (fn [[eid attrs]]
                                   (when (and (contains? attrs :arc/state)
                                              (not= :dormant (:arc/state attrs)))
                                     {:id eid
                                      :state (:arc/state attrs)
                                      :summary (or (:arc/summary attrs) (name eid))})))
                           (sort-by #(pr-str (:id %)))
                           vec)
          macro-beats (->> (:facts w)
                           (keep (fn [[bid attrs]]
                                   (when (and (string? (:beat/summary attrs))
                                              (not (string/blank? (:beat/summary attrs)))
                                              (not= :secret (:beat/publicity attrs)))
                                     {:id bid
                                      :seq (long (or (:beat/seq attrs) 0))
                                      :publicity (or (:beat/publicity attrs) :local)
                                      :arc (:beat/arc attrs)
                                      :summary (:beat/summary attrs)})))
                           (sort-by (fn [b]
                                      [(case (:publicity b) :realm 0 :regional 1 2)
                                       (- (:seq b))]))
                           (take 10)
                           (mapv #(dissoc % :seq)))
          world-shifts (->> (:facts w)
                            (keep (fn [[eid attrs]]
                                    (when (and (keyword? eid)
                                               (contains? #{"world" "realm" "tech" "era" "faction"}
                                                          (namespace eid))
                                               (not= eid :world/clock)
                                               (not= eid :world/meta)
                                               (not= eid :world))
                                      [eid attrs])))
                            (sort-by #(pr-str (first %)))
                            (take 8)
                            (into {}))]
      (cond-> {:current-station (:player/station pf)
               :wealth-tier (or (:ledger/wealth-tier pf) :modest)
               :layered-arcs active-arcs
               :ripples macro-beats}
        (string? (:player/background pf)) (assoc :current-background (:player/background pf))
        (keyword? (:player/age-band pf)) (assoc :age-band (:player/age-band pf))
        (some? fg) (assoc :foreground-focus fg)
        (seq world-shifts) (assoc :macro-shifts world-shifts)))))

(def ^:private dream-opening-premises
  "Wildly distinct surreal dream jumping-off atmospheres cycled by world-seed
  so no two campaigns share the same opening trope."
  ["A sun-drenched terraced hillside orchard where apple blossoms and autumn pears ripen on the same boughs, and a stray red festival lantern drifts downhill past a laughing fruit-picker."
   "A bustling twilight river-barge market gliding between misty cypress islands, paper lanterns trailing sparks over dark water while a loud noodle-seller argues with a stowaway."
   "High snow-dusted timber battlements of a mountain watch-keep above a sea of sunlit pine clouds, where warm soup steams beside a cracked signal brazier."
   "A vaulted glass conservatory tangled with giant flowering vines under warm summer rain, where an eccentric gardener trims glowing-veined roots and mutters over spilled seed packets."
   "A sun-baked sandstone caravanserai courtyard humming with spice merchants, grumbling pack-beasts, colorful awning shade, and a dry mosaic fountain that suddenly begins to bubble."
   "The rolling oak deck of a great sailing ship becalmed under an impossibly wide twilight sky full of slow, drifting luminous jellyfish while rigging creaks and someone whistles from the crow's nest."
   "A lantern-lit winter fairground along a frozen inland canal—roasted chestnuts, painted wagons, fiddle music, and a masked juggler tossing wooden stars that hang a heartbeat too long in the air."
   "A breezy sunlit abbey scriptorium perched high on a green valley cliff, fresh ink drying on giant unrolled star-maps while a flustered novice chases loose pages across the flagstones."
   "A vast warm cavern lit by blue-green bioluminescent moss and clear mineral pools, echoing with cheerful distant hammering and the smell of cedar smoke."
   "A grand sunlit open-air palace colonnade bordered by cypresses and sunken tiled gardens, where silk banners snap in the breeze and courtiers murmur around an unfinished game board."
   "An autumn forest road under towering redwoods where a traveling tinker's brightly painted wagon has thrown a wheel beside a mossy carved milestone."
   "A wind-swept highland heather moor at golden hour where wild ponies race along a ridge toward a warm, smoke-curling stone cottage on the far hill."])

(s/fdef seed-dream-premise
  :args (s/cat :world-seed integer?)
  :ret string?)
(defn ^:pure seed-dream-premise
  "Selects a deterministic, wildly varied surreal opening premise from world-seed."
  [world-seed]
  (let [idx (int (mod (Math/abs (long (+ (* 17 (long world-seed)) 5)))
                      (count dream-opening-premises)))]
    (nth dream-opening-premises idx)))

(def ^:private waking-world-frames
  "Distinct geographical, climatic, and cultural regional frames cycled by world-seed
  to break coastal/salt-port worldgen monoculture."
  ["Terraced Alpine Vineyard Valley — crisp mountain air, warm limestone arcades, timbered inns, bustling horse-fairs, and rival hillside estates."
   "Sun-Baked Sandstone River Empire — wide turquoise river barges, shaded ochre courtyards, lively spice & silk bazaars, rooftop gardens, and gilded council halls."
   "Sunlit Inland University & Guild Duchy — red-tiled bell towers, leafy bookshop squares, competing craft academies, cobbled bridges, and outspoken students and masters."
   "Pine-Dark Northern Frontier March — resin-scented cedar keeps, cold rushing trout streams, fur-trimmed riders, border militias, and ancient mossy barrows."
   "Highland Moor & Abbey Shire — sweeping green hills, stone wool-market towns, warm peat hearths, storied knightly manors, and quiet cliffside monasteries."
   "Redwood Trade-Road Crossroads — soaring forest canopies, colorful caravan waystations, wandering apothecaries, timber mills, and frontier justice."
   "Warm Archipelago of Spice Cliffs & Sky-Bridges — sunlit whitewashed cliff terraces, rope-and-timber bridges, painted sailboats, citrus groves, and eccentric merchant houses."
   "Fertile River-Delta Market Realm — lush willow canals, lantern-lit night markets, bustling theater troupes, ceramic kilns, and ambitious banking clans."
   "Cedar-Forested Borderland Barony — rolling orchard country, fortified stone manor towns, iron-rich foothills, roving hunting parties, and tangled noble feuds."
   "Terraced Bronze-Domed Hill Kingdom — bright copper observatories, hillside terraced gardens, scholar-courts, busy artisan quarters, and mountain pass caravans."])

(s/fdef seed-world-frame
  :args (s/cat :world-seed integer?)
  :ret string?)
(defn ^:pure seed-world-frame
  "Selects a deterministic, distinct waking regional climate/culture frame from world-seed."
  [world-seed]
  (let [idx (int (mod (Math/abs (long (+ (* 29 (long world-seed)) 11)))
                      (count waking-world-frames)))]
    (nth waking-world-frames idx)))

(s/fdef world-region-summary
  :args (s/cat :w (s/nilable ::world/world))
  :ret (s/nilable map?))
(defn ^:pure world-region-summary
  "Returns the persisted living regional spine {:name :biome-and-feel :nearby-districts
  :local-tensions :culture-notes} for w when present."
  [w]
  (when (map? w)
    (get-in w [:facts :world/region :region/profile])))

(s/fdef current-locale-depths
  :args (s/cat :w (s/nilable ::world/world))
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure current-locale-depths
  "Returns director-only hidden inspectable details/secrets for the player's current locale."
  [w]
  (if-not (map? w)
    []
    (let [loc (get-in w [:facts :player :player/location])]
      (vec (filter string? (or (get-in w [:facts loc :locale/depths]) []))))))

(s/fdef present-npc-depths
  :args (s/cat :w (s/nilable ::world/world))
  :ret map?)
(defn ^:pure present-npc-depths
  "Returns a director-only map of {npc-id {:voice ... :depth ...}} for living NPCs
  in the player's current locale so deep conversation and rapport pay off richly."
  [w]
  (if-not (map? w)
    {}
    (let [loc (get-in w [:facts :player :player/location])]
      (reduce-kv
        (fn [acc eid attrs]
          (if (and (not= eid :player)
                   (not (world/item-entity? eid attrs))
                   (= loc (:entity/location attrs))
                   (not= :dead (:entity/status attrs))
                   (not= :destroyed (:entity/status attrs))
                   (or (string? (:npc/depth attrs)) (string? (:npc/voice attrs))))
            (assoc acc eid (cond-> {}
                             (string? (:npc/voice attrs)) (assoc :voice (:npc/voice attrs))
                             (string? (:npc/depth attrs)) (assoc :depth (:npc/depth attrs))))
            acc))
        {}
        (:facts w)))))

(s/fdef materialize-locale-via-simula
  :args (s/cat :taxonomy ::simula/taxonomy
               :world (s/nilable ::world/world)
               :llm-client ::llm/llm-client
               :req-opts map?)
  :ret map?)
(defn materialize-locale-via-simula
  "Generates and Double-Critic-verifies a Simula :jit-locale node with Active-Predicate
  Binding, regional spine, outward world-ripples, and given-name/occupation distinctness
  checks, retrying silently with structured violation feedback up to 3 times."
  [taxonomy w llm-client {:keys [locale-id entailments resolved-seeds intent-hint
                                 foreground-focus max-retries companion-requested?
                                 allow-player-items? dream-scene-to-contrast world-seed]}]
  (let [active-preds (collect-active-locale-predicates w)
        seed-player-name (get-in resolved-seeds [:identity :name])
        existing-names (cond-> (existing-entity-names w)
                         (and (string? seed-player-name) (not (string/blank? seed-player-name)))
                         (conj seed-player-name))
        existing-descs (existing-entity-descriptors w)
        existing-npcs (existing-living-npcs w)
        sibling-sets (vec (keep :traits (vals (get-in taxonomy [:simula/axes :geography]))))
        ripples (when (map? w) (world-ripples-summary w))
        region (world-region-summary w)
        seed-val (long (or world-seed
                           (get-in w [:facts :world/meta :world/seed])
                           (:simula/world-seed taxonomy)
                           42))
        world-frame (seed-world-frame seed-val)
        naming-cue (seed-phonetic-cue seed-val (inc (count existing-npcs)))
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
                               :naming-cue naming-cue
                               :intent-hint (or intent-hint "Waking locale grounded in seeds"))
                  (some? region) (assoc :world-region region)
                  (nil? region) (assoc :world-frame world-frame :seed-region? true)
                  (seq ripples) (assoc :world-ripples ripples)
                  dream-scene-to-contrast (assoc :dream-scene-to-contrast dream-scene-to-contrast)
                  resolved-seeds (assoc :resolved-seeds resolved-seeds)
                  foreground-focus (assoc :foreground-focus foreground-focus)
                  (seq violations) (assoc :prior-critic-violations violations))
            resp (invoke-runtime-role llm-client :simula-weaver ctx {:max-retries 3})
            cost' (+ cost (double (or (:cost resp) 0.0)))]
        (if-not (:ok? resp)
          (let [err-detail (or (:detail (last (:errors resp)))
                               (name (or (:error resp) :unknown)))
                v-list (conj violations (str "Simula EDN/spec error: " err-detail))]
            (if (< attempt retries)
              (recur (inc attempt) v-list cost')
              {:ok? false :error (:error resp) :violations v-list :cost cost'}))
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
                given-errs (duplicate-given-name-violations existing-names cand)
                pre-errs (into occ-errs given-errs)
                critic-ctx (cond-> {:existing-names existing-names
                                    :sibling-trait-sets sibling-sets}
                             entailments (assoc :entailments entailments)
                             foreground-focus (assoc :foreground-focus foreground-focus))
                commit-res (if (seq pre-errs)
                             {:committed? false
                              :verdict {:violations (mapv (fn [r] {:kind :distinctness-violation :reason r}) pre-errs)}}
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

(s/fdef creativity-modifier
  :args (s/cat :raw any?)
  :ret nat-int?)
(defn ^:pure creativity-modifier
  "Translates a director-supplied :creativity signal (:clever|:brilliant|:inspired
  or bounded integer) into a silent stakes modifier in 0..3."
  [raw]
  (cond
    (= :clever raw) 1
    (= :brilliant raw) 2
    (= :inspired raw) 3
    (and (number? raw) (Double/isFinite (double raw)))
    (max 0 (min 3 (long (Math/round (double raw)))))
    :else 0))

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
                        next-w))
        do-materialize-locale!
        (fn [locale-id hint-map]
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
                           :world-seed (:world-seed st)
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
                  (do
                    (swap! turn-atom update :transition-violations conj
                           {:kind :locale-materialization-failed
                            :locale-id locale-id
                            :reason (str "Failed to materialize " (pr-str locale-id) ": "
                                         (string/join "; " (or (:violations res) [(name (or (:error res) :unknown))])))})
                    {:ok? false :violations (:violations res)}))))))]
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
       (let [dest (:move-to delta)
             already-failed? (some #(and (= :locale-materialization-failed (:kind %))
                                         (= dest (:locale-id %)))
                                   (:transition-violations @turn-atom))]
         (when (and (keyword? dest)
                    (not already-failed?)
                    (not (true? (get-in (:world @turn-atom) [:facts dest :locale/materialized?]))))
           (let [dists (get-in (:world @turn-atom) [:facts :world/region :region/profile :nearby-districts])
                 match (first (filter #(= dest (:id %)) dists))
                 hint (if match
                        (str (:name match) " — " (:vibe match))
                        (str "Materialize " (name dest) " consistent with the current region and scene"))]
             (do-materialize-locale! dest {:hint hint}))))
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
       ([locale-id] (do-materialize-locale! locale-id {}))
       ([locale-id hint-map] (do-materialize-locale! locale-id hint-map)))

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
             practice-bonus (world/mastery-bonus-for-facets w (:practice-facets action-ctx))
             creativity-bonus (creativity-modifier (:creativity action-ctx))
             extra-mods (cond-> []
                          (pos? practice-bonus) (conj practice-bonus)
                          (pos? creativity-bonus) (conj creativity-bonus))
             all-mods (vec (concat (normalize-director-modifiers (:modifiers action-ctx))
                                   effect-mods
                                   extra-mods))
             step (:rng-step st)
             rng (make-seeded-rng (:world-seed st) step)
             ctx' (cond-> (assoc (or action-ctx {}) :modifiers all-mods)
                    coupling (assoc :algebra-coupling coupling))
             res (cond-> (dice/resolve-action ctx' rng)
                   (pos? practice-bonus) (assoc :practice-bonus practice-bonus)
                   (pos? creativity-bonus) (assoc :creativity-bonus creativity-bonus))]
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
                :dream-premise (seed-dream-premise seed)
                :naming-cue (seed-phonetic-cue seed 0)
                :mode :open-dream-minigame
                :beat-cue cue
                :dream-minigame {:dream-turn 0
                                 :current-scene nil
                                 :turns-in-scene 0
                                 :dream-thread nil
                                 :observed-so-far {}
                                 :still-open-if-natural (vec (sort dream/all-axes))
                                 :avoid-echoes []}
                :recent-prose []
                :player-input nil
                :instruction "Open an alive, vividly atmospheric, approachable surreal micro-adventure inspired by :dream-premise (2-3 natural paragraphs, ~140-220 words; NEVER mention 'fever', 'dream', 'Bell-Keeper', or 'ninth toll', and NEVER drop a 3-item menu on the floor). Give the player a vivid living scene with an engaging, human-voiced character or intriguing moment nearby that immediately invites curiosity and natural play."})]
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
                                (:item/descriptor attrs)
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
                                                (not (world/item-entity? eid attrs))
                                                (= loc (:entity/location attrs))
                                                (not= :dead (:entity/status attrs))
                                                (not= :destroyed (:entity/status attrs)))
                                       eid)))
                             (:facts w))]
      (->> (:facts w)
           (filter (fn [[eid attrs]]
                     (let [h (:item/holder attrs)
                           eloc (:entity/location attrs)]
                       (and (not= eid :player)
                            (world/item-entity? eid attrs)
                            (not= :player h)
                            (not= :destroyed (:entity/status attrs))
                            (or (= h loc)
                                (contains? present-npcs h)
                                (and (nil? h) (= eloc loc)))))))
           (sort-by (fn [[eid _]] (pr-str eid)))
           (mapv (fn [[eid attrs]]
                   {:id eid
                    :holder (or (:item/holder attrs) loc)
                    :descriptor (or (:entity/descriptor attrs)
                                    (:item/descriptor attrs)
                                    (get-in attrs [:item/spec :label])
                                    (name eid))}))))))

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
  "Returns the director-only player profile (open background, station, power scale,
  asymmetric mastery flag, aptitudes, boons, pronouns, age, and conserved wealth)
  so :codeact-director never has to guess player traits, scale, or coin from prose."
  [w]
  (if-not (map? w)
    {}
    (let [pf (get-in w [:facts :player])
          age-yrs (or (:entity/age-years pf) (:identity/age pf))
          sig (:algebra/sig pf)
          power-scale (double (or (:scale sig) 3.0))
          boons (->> (:facts w)
                     (filter (fn [[_ attrs]] (= :player (:boon/owner attrs))))
                     (sort-by (fn [[eid _]] (pr-str eid)))
                     (mapv (fn [[eid attrs]]
                             (assoc (if (map? (:boon/spec attrs)) (:boon/spec attrs) {:spec (:boon/spec attrs)})
                                    :id eid))))]
      (cond-> {:station (:player/station pf)
               :power-scale power-scale
               :asymmetric-mastery? (>= power-scale 7.0)
               :hidden-boons? (boolean (some :hidden? boons))
               :wealth (long (or (:ledger/wealth pf) 0))
               :wealth-tier (or (:ledger/wealth-tier pf) :modest)
               :aptitudes (or (:player/aptitudes pf) {})
               :mastery (or (:player/mastery pf) {})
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

(s/fdef split-name-parts
  :args (s/cat :full-name (s/nilable string?))
  :ret (s/coll-of string? :kind vector?))
(defn- ^:pure split-name-parts
  "Splits a full name into non-blank whitespace-delimited parts (zero regexes)."
  [full-name]
  (if (or (nil? full-name) (string/blank? full-name))
    []
    (->> (partition-by #(Character/isWhitespace ^char %) (string/trim full-name))
         (remove #(Character/isWhitespace ^char (first %)))
         (mapv #(apply str %)))))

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
  or surname match among living NPCs at the player's locale."
  [w spoken]
  (or (world/resolve-entity w spoken)
      (let [loc (get-in w [:facts :player :player/location])
            toks (set (map string/lower-case (split-name-parts spoken)))
            first-tok (first-word-token spoken)
            living-here (->> (:facts w)
                             (filter (fn [[eid attrs]]
                                       (and (not= eid :player)
                                            (= loc (:entity/location attrs))
                                            (not= :dead (:entity/status attrs))
                                            (not= :destroyed (:entity/status attrs))
                                            (string? (:entity/name attrs))))))]
        (or (when first-tok
              (let [matches (mapv first (filter (fn [[_ attrs]]
                                                  (= first-tok (first-word-token (:entity/name attrs))))
                                                living-here))]
                (when (= 1 (count matches))
                  (first matches))))
            (when (seq toks)
              (let [matches (mapv first
                                  (filter (fn [[_ attrs]]
                                            (some #(contains? toks (string/lower-case %))
                                                  (split-name-parts (:entity/name attrs))))
                                          living-here))]
                (when (= 1 (count matches))
                  (first matches))))))))

(s/fdef record-spoken-names-and-motifs
  :args (s/cat :w ::world/world :narr-data map?)
  :ret ::world/world)
(defn- ^:pure record-spoken-names-and-motifs
  "Resolves any :spoken-names from narrator-oracle against existing entities in
  world, permanently marking [:knows :player eid] :knowledge/name-known? true
  and tracking spoken-only partial names in :knowledge/known-as (upgrading to
  the full canonical name only when the surname is actually spoken), and persists
  :new-motifs directly into :world/meta :world/motifs without double-incrementing world turn."
  [w narr-data]
  (let [narr-low (string/lower-case (or (:narrative narr-data) ""))
        w1 (reduce (fn [acc spoken]
                     (if-let [eid (and (string? spoken)
                                       (not (string/blank? spoken))
                                       (resolve-spoken-entity-id acc spoken))]
                       (if (not= eid :player)
                         (let [clean-spoken (string/trim spoken)
                               acc1 (if (true? (get-in acc [:facts [:knows :player eid] :knowledge/name-known?]))
                                      acc
                                      (world/assert-fact acc [:knows :player eid] :knowledge/name-known? true))
                               existing-aliases (set (or (get-in acc1 [:facts eid :entity/aliases]) #{}))
                               canonical (get-in acc1 [:facts eid :entity/name])
                               canon-parts (mapv string/lower-case (split-name-parts canonical))
                               spoken-parts (set (map string/lower-case (split-name-parts clean-spoken)))
                               cur-known-as (get-in acc1 [:facts [:knows :player eid] :knowledge/known-as])
                               prev-parts (set (map string/lower-case (split-name-parts cur-known-as)))
                               full-in-narr? (and (string? canonical)
                                                  (not (string/blank? canonical))
                                                  (string/includes? narr-low (string/lower-case canonical)))
                               all-canon-covered? (and (seq canon-parts)
                                                       (every? #(contains? (cset/union prev-parts spoken-parts) %)
                                                               canon-parts))
                               acc2 (cond
                                      (not (and (string? canonical) (> (count canon-parts) 1)))
                                      acc1

                                      (or full-in-narr? all-canon-covered?)
                                      (if (some? cur-known-as)
                                        (world/assert-fact acc1 [:knows :player eid] :knowledge/known-as canonical)
                                        acc1)

                                      (and (nil? cur-known-as)
                                           (< (count spoken-parts) (count canon-parts)))
                                      (world/assert-fact acc1 [:knows :player eid] :knowledge/known-as clean-spoken)

                                      :else acc1)]
                           (if (and (not= clean-spoken canonical)
                                    (not (contains? existing-aliases clean-spoken)))
                             (world/assert-fact acc2 eid :entity/aliases (conj existing-aliases clean-spoken))
                             acc2))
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
                     (let [ka (get-in w [:facts [:knows :player eid] :knowledge/known-as])
                           eff-name (if (and (string? ka) (not (string/blank? ka)))
                                      (string/trim ka)
                                      (:entity/name attrs))
                           away-note (:npc/away-note attrs)]
                       (cond-> {:id eid
                                :name eff-name
                                :location (:entity/location attrs)}
                         (and (string? (:entity/pronouns attrs))
                              (not (string/blank? (:entity/pronouns attrs))))
                         (assoc :pronouns (:entity/pronouns attrs))
                         (and (string? away-note) (not (string/blank? away-note)))
                         (assoc :away-note away-note))))))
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
                                voice (when eid (get-in w [:facts eid :npc/voice]))
                                desc (when (and eid (some? (:known-name entry)))
                                       (get-in w [:facts eid :entity/descriptor]))]
                            (cond-> entry
                              (string? prn) (assoc :pronouns prn)
                              (and (string? voice) (not (string/blank? voice)))
                              (assoc :voice voice)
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
  stripping :id from any unintroduced NPC (:known-name nil) or partially-known
  NPC (known only by first name) so canonical surnames can never leak through
  keyword IDs to :narrator-oracle."
  [odoyle-sess w]
  (let [base (build-director-scene-packet odoyle-sess w)]
    (update base :present
            (fn [entries]
              (mapv (fn [entry]
                      (let [eid (:id entry)
                            kn (:known-name entry)
                            canonical (when eid (get-in w [:facts eid :entity/name]))]
                        (if (and (some? kn)
                                 (or (nil? canonical) (= kn canonical)))
                          entry
                          (dissoc entry :id))))
                    entries)))))

(s/fdef word-boundary-char?
  :args (s/cat :ch any?)
  :ret boolean?)
(defn- ^:pure word-boundary-char?
  "Returns true when ch is an alphanumeric or hyphen character inside a word."
  [ch]
  (boolean (and (char? ch)
                (or (Character/isLetterOrDigit ^char ch)
                    (= ch \-)))))

(s/fdef contains-whole-phrase?
  :args (s/cat :text (s/nilable string?) :needle (s/nilable string?) :case-sensitive? boolean?)
  :ret boolean?)
(defn- ^:pure contains-whole-phrase?
  "Pure zero-regex whole-word/phrase membership check bounded by non-word chars."
  [text needle case-sensitive?]
  (if (or (nil? text) (nil? needle) (string/blank? text) (string/blank? needle))
    false
    (let [hay (if case-sensitive? text (string/lower-case text))
          ndl (if case-sensitive? needle (string/lower-case needle))
          nlen (count ndl)
          hlen (count hay)]
      (loop [from 0]
        (let [idx (string/index-of hay ndl from)]
          (if (nil? idx)
            false
            (let [left-ok? (or (zero? idx) (not (word-boundary-char? (.charAt ^String hay (dec idx)))))
                  end-idx (+ idx nlen)
                  right-ok? (or (>= end-idx hlen) (not (word-boundary-char? (.charAt ^String hay end-idx))))]
              (if (and left-ok? right-ok?)
                true
                (recur (inc idx))))))))))

(s/fdef replace-whole-phrase
  :args (s/cat :text string? :needle string? :replacement string? :case-sensitive? boolean?)
  :ret string?)
(defn- ^:pure replace-whole-phrase
  "Pure zero-regex whole-word/phrase replacer preserving surrounding punctuation."
  [text needle replacement case-sensitive?]
  (if (or (string/blank? text) (string/blank? needle))
    text
    (let [hay (if case-sensitive? text (string/lower-case text))
          ndl (if case-sensitive? needle (string/lower-case needle))
          nlen (count ndl)
          hlen (count hay)
          sb (StringBuilder.)]
      (loop [pos 0]
        (let [idx (string/index-of hay ndl pos)]
          (if (nil? idx)
            (do (.append sb (subs text pos)) (str sb))
            (let [left-ok? (or (zero? idx) (not (word-boundary-char? (.charAt ^String hay (dec idx)))))
                  end-idx (+ idx nlen)
                  right-ok? (or (>= end-idx hlen) (not (word-boundary-char? (.charAt ^String hay end-idx))))]
              (if (and left-ok? right-ok?)
                (do (.append sb (subs text pos idx))
                    (.append sb replacement)
                    (recur end-idx))
                (do (.append sb (subs text pos (inc idx)))
                    (recur (inc idx)))))))))))

(s/fdef short-role-label
  :args (s/cat :descriptor (s/nilable string?))
  :ret string?)
(defn- ^:pure short-role-label
  "Extracts a concise narrator-safe physical role label from an NPC descriptor."
  [descriptor]
  (if (or (nil? descriptor) (string/blank? descriptor))
    "the stranger"
    (let [trimmed (string/trim descriptor)
          cut-chars #{\, \; \: \— \.}
          first-clause (apply str (take-while #(not (contains? cut-chars %)) trimmed))
          c1 (string/trim first-clause)
          low (string/lower-case c1)
          normalized (cond
                       (string/starts-with? low "an ") (str "the " (subs c1 3))
                       (string/starts-with? low "a ") (str "the " (subs c1 2))
                       (string/starts-with? low "the ") c1
                       :else (str "the " c1))]
      (if (> (count normalized) 56)
        (string/trim (subs normalized 0 56))
        normalized))))

(s/fdef unintroduced-npcs-in-world
  :args (s/cat :w (s/nilable ::world/world))
  :ret (s/coll-of map? :kind vector?))
(defn ^:pure unintroduced-npcs-in-world
  "Returns all living non-player, non-item NPCs in w whose canonical name is not
  yet known to :player."
  [w]
  (if-not (map? w)
    []
    (let [facts (:facts w)]
      (->> facts
           (keep (fn [[eid attrs]]
                   (when (and (not= eid :player)
                              (keyword? eid)
                              (not (world/item-entity? eid attrs))
                              (string? (:entity/name attrs))
                              (not (string/blank? (:entity/name attrs)))
                              (not= :dead (:entity/status attrs))
                              (not= :destroyed (:entity/status attrs))
                              (not (true? (get-in facts [[:knows :player eid] :knowledge/name-known?]))))
                     {:id eid
                      :name (string/trim (:entity/name attrs))
                      :parts (split-name-parts (:entity/name attrs))
                      :role-label (short-role-label (:entity/descriptor attrs))})))
           (sort-by #(pr-str (:id %)))
           vec))))

(s/fdef partially-known-npcs-in-world
  :args (s/cat :w (s/nilable ::world/world))
  :ret (s/coll-of map? :kind vector?))
(defn ^:pure partially-known-npcs-in-world
  "Returns living known NPCs in w whose :knowledge/known-as is a proper subset
  of their canonical :entity/name (e.g. known only as 'Ivro' while canonical is
  'Ivro Cassen'), along with their unspoken :hidden-parts."
  [w]
  (if-not (map? w)
    []
    (let [facts (:facts w)]
      (->> facts
           (keep (fn [[eid attrs]]
                   (when (and (not= eid :player)
                              (keyword? eid)
                              (not (world/item-entity? eid attrs))
                              (string? (:entity/name attrs))
                              (not (string/blank? (:entity/name attrs)))
                              (not= :dead (:entity/status attrs))
                              (not= :destroyed (:entity/status attrs))
                              (true? (get-in facts [[:knows :player eid] :knowledge/name-known?])))
                     (let [ka (get-in facts [[:knows :player eid] :knowledge/known-as])]
                       (when (and (string? ka) (not (string/blank? ka)))
                         (let [clean-ka (string/trim ka)
                               canonical (string/trim (:entity/name attrs))
                               ka-toks (set (map string/lower-case (split-name-parts clean-ka)))
                               hidden (vec (remove #(contains? ka-toks (string/lower-case %))
                                                   (split-name-parts canonical)))]
                           (when (seq hidden)
                             {:id eid
                              :canonical canonical
                              :known-as clean-ka
                              :hidden-parts hidden})))))))
           (sort-by #(pr-str (:id %)))
           vec))))

(s/fdef known-name-token-set
  :args (s/cat :w (s/nilable ::world/world))
  :ret set?)
(defn- ^:pure known-name-token-set
  "Returns lowercased name tokens belonging to :player or any already-known NPC,
  respecting spoken-only :knowledge/known-as so unspoken surnames stay hidden."
  [w]
  (if-not (map? w)
    #{}
    (let [facts (:facts w)
          p-name (get-in facts [:player :identity/name])
          known-eids (for [[k v] facts
                           :when (and (vector? k)
                                      (= :knows (first k))
                                      (= :player (second k))
                                      (true? (:knowledge/name-known? v)))]
                       (nth k 2 nil))
          raw-names (cond-> []
                      (string? p-name) (conj p-name)
                      true (into (keep (fn [eid]
                                         (let [ka (get-in facts [[:knows :player eid] :knowledge/known-as])]
                                           (if (and (string? ka) (not (string/blank? ka)))
                                             (string/trim ka)
                                             (get-in facts [eid :entity/name]))))
                                       known-eids))
                      true (into (mapcat (fn [eid]
                                           (let [ka (get-in facts [[:knows :player eid] :knowledge/known-as])]
                                             (if (and (string? ka) (not (string/blank? ka)))
                                               []
                                               (or (get-in facts [eid :entity/aliases]) []))))
                                         known-eids)))]
      (into #{}
            (mapcat #(map string/lower-case (split-name-parts %)))
            raw-names))))

(s/fdef scrub-unintroduced-names-from-summary
  :args (s/cat :w (s/nilable ::world/world) :summary (s/nilable string?))
  :ret (s/nilable string?))
(defn ^:pure scrub-unintroduced-names-from-summary
  "Zero-Trust scrubber: replaces any unintroduced NPC's name (or unique capitalized
  name token) inside :event-summary with their safe physical role label, and
  replaces unspoken surnames of partially-known NPCs with their :known-as name
  before :narrator-oracle ever sees it (zero regexes)."
  [w summary]
  (if (or (nil? summary) (string/blank? summary) (not (map? w)))
    summary
    (let [known-toks (known-name-token-set w)
          unintro (unintroduced-npcs-in-world w)
          partial-npcs (partially-known-npcs-in-world w)
          after-unintro
          (reduce (fn [acc {:keys [name parts role-label]}]
                    (let [s1 (replace-whole-phrase acc name role-label false)]
                      (reduce (fn [s part]
                                (if (and (>= (count part) 4)
                                         (Character/isUpperCase ^char (first part))
                                         (not (contains? known-toks (string/lower-case part))))
                                  (replace-whole-phrase s part role-label true)
                                  s))
                              s1
                              parts)))
                  summary
                  unintro)]
      (reduce (fn [acc {:keys [canonical known-as hidden-parts]}]
                (let [s1 (replace-whole-phrase acc canonical known-as false)]
                  (reduce (fn [s part]
                            (if (and (>= (count part) 4)
                                     (Character/isUpperCase ^char (first part))
                                     (not (contains? known-toks (string/lower-case part))))
                              (replace-whole-phrase s part known-as true)
                              s))
                          s1
                          hidden-parts)))
              after-unintro
              partial-npcs))))

(def ^:private forbidden-mechanic-prose-tokens
  "Internal M/K/A mechanic tokens blocked from Channel A prose unless spoken by the player."
  ["kinturgy" "materia" "aethel-fire" "aethel-flame" "aethel-spark" "aethel"])

(def ^:private blocked-non-latin-scripts
  "Non-Latin Unicode scripts blocked from leaking as LLM token glitches into English prose."
  #{Character$UnicodeScript/HAN
    Character$UnicodeScript/HIRAGANA
    Character$UnicodeScript/KATAKANA
    Character$UnicodeScript/HANGUL
    Character$UnicodeScript/CYRILLIC
    Character$UnicodeScript/ARABIC
    Character$UnicodeScript/DEVANAGARI
    Character$UnicodeScript/THAI
    Character$UnicodeScript/HEBREW})

(s/fdef non-latin-script-violations
  :args (s/cat :narrative (s/nilable string?) :player-input (s/nilable string?))
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure non-latin-script-violations
  "Pure zero-regex Unicode script detector rejecting stray CJK/non-Latin character
  glitches in English Channel A narration unless present in player-input."
  [narrative player-input]
  (if (or (nil? narrative) (string/blank? narrative))
    []
    (let [p-chars (set (or player-input ""))
          bad-ch (first (filter (fn [ch]
                                  (and (not (contains? p-chars ch))
                                       (contains? blocked-non-latin-scripts
                                                  (Character$UnicodeScript/of (int ch)))))
                                narrative))]
      (if bad-ch
        [(str "Non-Latin script glitch ('" bad-ch
              "') leaked into English Channel A prose — rewrite cleanly in plain English.")]
        []))))

(s/fdef deterministic-prose-leak-violations
  :args (s/cat :w (s/nilable ::world/world)
               :narrator-out map?
               :newly-introduced (s/nilable (s/coll-of string?))
               :player-input (s/nilable string?))
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure deterministic-prose-leak-violations
  "Pure zero-regex deterministic gate catching unintroduced NPC name leaks,
  unspoken surname leaks, stray non-Latin script glitches, and internal M/K/A
  mechanic jargon leaks before LLM Critic evaluation."
  [w narrator-out newly-introduced player-input]
  (let [text (or (:narrative narrator-out) "")
        p-in (or player-input "")
        spoken (into #{} (map #(string/lower-case (string/trim %)))
                     (filter string? (concat (or (:spoken-names narrator-out) [])
                                             (or newly-introduced []))))
        spoken-toks (into #{} (mapcat #(map string/lower-case (split-name-parts %))) spoken)
        script-viols (non-latin-script-violations text p-in)
        mka-viols (vec (keep (fn [tok]
                               (when (and (contains-whole-phrase? text tok false)
                                          (not (contains-whole-phrase? p-in tok false)))
                                 (str "Third-wall mechanic term leak: never use internal M/K/A term '"
                                      tok "' in Channel A narration.")))
                             forbidden-mechanic-prose-tokens))
        name-viols (if-not (map? w)
                     []
                     (let [known-toks (known-name-token-set w)
                           unintro-v
                           (vec (keep (fn [{:keys [name parts role-label]}]
                                        (let [low-full (string/lower-case name)
                                              introduced-now? (or (contains? spoken low-full)
                                                                  (some #(contains? spoken-toks (string/lower-case %)) parts))]
                                          (when-not introduced-now?
                                            (let [full-hit? (and (contains-whole-phrase? text name false)
                                                                 (not (contains-whole-phrase? p-in name false)))
                                                  tok-hit (first (filter (fn [part]
                                                                           (and (>= (count part) 4)
                                                                                (Character/isUpperCase ^char (first part))
                                                                                (not (contains? known-toks (string/lower-case part)))
                                                                                (not (contains-whole-phrase? p-in part false))
                                                                                (contains-whole-phrase? text part true)))
                                                                         parts))]
                                              (when (or full-hit? tok-hit)
                                                (str "Epistemic leak: unintroduced NPC '" name
                                                     "' was named in narration without being introduced — refer to them strictly by physical description ('"
                                                     role-label "')."))))))
                                      (unintroduced-npcs-in-world w)))
                           surname-v
                           (vec (keep (fn [{:keys [known-as hidden-parts]}]
                                        (let [hit (first (filter (fn [part]
                                                                   (and (>= (count part) 4)
                                                                        (Character/isUpperCase ^char (first part))
                                                                        (not (contains? known-toks (string/lower-case part)))
                                                                        (not (contains? spoken-toks (string/lower-case part)))
                                                                        (not (contains-whole-phrase? p-in part false))
                                                                        (contains-whole-phrase? text part true)))
                                                                 hidden-parts))]
                                          (when hit
                                            (str "Epistemic leak: unspoken surname '" hit "' for '" known-as
                                                 "' appeared in narration without being spoken aloud — refer to them only as '"
                                                 known-as "' unless their surname is spoken in dialogue."))))
                                      (partially-known-npcs-in-world w)))]
                       (into unintro-v surname-v)))]
    (vec (concat script-viols mka-viols name-viols))))

(s/fdef alphanumeric-words-lower
  :args (s/cat :text (s/nilable string?))
  :ret (s/coll-of string? :kind vector?))
(defn- ^:pure alphanumeric-words-lower
  "Tokenizes text into lowercased alphanumeric word tokens with zero regexes."
  [text]
  (if (or (nil? text) (string/blank? text))
    []
    (->> (partition-by #(Character/isLetterOrDigit ^char %) (string/lower-case text))
         (filter #(Character/isLetterOrDigit ^char (first %)))
         (mapv #(apply str %)))))

(s/fdef word-shingles
  :args (s/cat :text (s/nilable string?) :n pos-int?)
  :ret set?)
(defn- ^:pure word-shingles
  "Returns the set of consecutive n-word shingle vectors in text (zero regexes)."
  [text n]
  (let [ws (alphanumeric-words-lower text)]
    (if (< (count ws) n)
      #{}
      (into #{} (map vec) (partition n 1 ws)))))

(s/fdef deterministic-verbatim-clone-violations
  :args (s/cat :recent-prose (s/nilable (s/coll-of string?))
               :narrative (s/nilable string?)
               :player-input (s/nilable string?))
  :ret (s/coll-of string? :kind vector?))
(defn ^:pure deterministic-verbatim-clone-violations
  "Pure zero-regex 6-word shingle overlap detector rejecting verbatim paragraph
  or dialogue cloning from recent turns (>= 12 overlapping 6-word shingles not
  present in player-input)."
  [recent-prose narrative player-input]
  (if (or (empty? recent-prose) (nil? narrative) (string/blank? narrative))
    []
    (let [cur (cset/difference (word-shingles narrative 6)
                               (word-shingles player-input 6))
          prev (reduce (fn [acc p] (cset/union acc (word-shingles p 6)))
                       #{}
                       (take-last 3 recent-prose))
          overlap (cset/intersection cur prev)]
      (if (>= (count overlap) 12)
        (let [samples (->> overlap
                           (map #(string/join " " %))
                           sort
                           (take 3)
                           (map #(str "'" % "'"))
                           (string/join ", "))]
          [(str "Verbatim prose cloning detected (" (count overlap)
                " recycled 6-word phrases from recent turns, e.g. " samples
                ") — advance the scene with fresh movement, dialogue, and imagery instead of cloning prior sentences or bystander roll-calls.")])
        []))))

(s/fdef verify-prose-with-critic
  :args (s/cat :session map? :scene map? :narrator-out map? :player-input string? :extra (s/? (s/nilable map?)))
  :ret map?)
(defn- verify-prose-with-critic
  "Runs pure EDN contracts/valid-narrator-output?, deterministic zero-regex
  epistemic/MKA leak checks, and (when enabled) the Semantic Critic (:precommit-critic)."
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
         (let [det-leaks (into (deterministic-prose-leak-violations
                                 (:world extra)
                                 narrator-out
                                 (:newly-introduced-names extra)
                                 player-input)
                               (deterministic-verbatim-clone-violations
                                 (:session/recent-prose session)
                                 (:narrative narrator-out)
                                 player-input))]
           (cond
             (seq det-leaks)
             {:ok? false
              :error :critic-rejected
              :violations det-leaks
              :verdict {:ok? false
                        :verdict :revise
                        :violations det-leaks}
              :cost 0.0}

             (and (true? (:wake-transition? extra))
                  (not (string/includes? (:narrative narrator-out) "* * *")))
             {:ok? false
              :error :critic-rejected
              :violations ["Wake transition narrative must include the explicit '* * *' snap-cut divider between the surreal dream climax and mundane waking reality."]
              :verdict {:ok? false
                        :verdict :revise
                        :violations ["Missing explicit '* * *' wake snap-cut divider"]}
              :cost 0.0}

             (and (not (true? (:wake-transition? extra)))
                  (string/includes? (:narrative narrator-out) "* * *"))
             {:ok? false
              :error :critic-rejected
              :violations ["Do NOT use '* * *' scene-break dividers on ordinary non-wake turns; reserve '* * *' strictly for the dream-to-waking snap-cut."]
              :verdict {:ok? false
                        :verdict :revise
                        :violations ["Stray '* * *' divider on non-wake turn"]}
              :cost 0.0}

             :else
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
                   resp (invoke-runtime-role (:session/llm-client session) :precommit-critic critic-ctx {:max-retries 3})]
               (if-not (:ok? resp)
                 (let [err-detail (:detail (last (:errors resp)))]
                   {:ok? false
                    :error (:error resp)
                    :violations [(str "Semantic critic returned invalid verdict"
                                      (when (and (string? err-detail) (not (string/blank? err-detail)))
                                        (str " (" err-detail ")")))]
                    :cost (double (or (:cost resp) 0.0))})
                 (let [v (:data resp)]
                   (if (:ok? v)
                     {:ok? true :verdict v :cost (:cost resp)}
                     {:ok? false
                      :error :critic-rejected
                      :violations (mapv #(if (map? %) (:reason %) (str %)) (:violations v))
                      :verdict v
                      :cost (:cost resp)})))))))))))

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
                   :world-seed (:session/world-seed session)
                   :companion-requested? comp-req?
                   :allow-player-items? true
                   :dream-scene-to-contrast dream-contrast
                   :intent-hint "Starkly ordinary, quiet, dry Turn-1 waking quarters matching the full grandeur OR humble grit of :seed/entailments and :resolved-seeds (from royal palace bedchamber or sunlit abbey cell to merchant parlor, artisan loft, or rough shelter — NEVER :loc/waking-room, NEVER spawn a dream boon/spark as an item, NEVER mirror the dream's surreal disaster)"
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
            wake-summary (str "FRESH HARD SNAP-AWAKE TRANSITION: "
                              "(1) Carry :dream-closing-beat ("
                              (or dream-thread "the dream's turning point")
                              ") to its vivid crest and cut sharply mid-motion as dream-physics shears apart. "
                              "(2) Insert `\\n\\n* * *\\n\\n` alone on its own line. "
                              "(3) Snap their eyes open flat on their back inside the ACTUAL ordinary room described in :scene :location ("
                              (or (get-in scene [:location :descriptor]) "quiet everyday quarters")
                              ") — ground it vividly in THIS room's real bedding, light, air, sounds, and any nearby person's real personality (NEVER recycle damp-bedsheet/cartwheel/swept-wall boilerplate, NEVER call it 'the waking room', and NEVER let the player magically know the unintroduced town/inn/person names before someone says them aloud!). Close on one natural, quiet jolt: the surreal dream still clings vividly, yet trying to recall yesterday or how you reached this room meets a clean blank. Keep unspecified player pronouns gender-neutral ('you'/'them'/'this one'). "
                              (if (= :forced-awake dream-outcome)
                                "They wake abruptly, still caught by the rush of forcing their eyes open."
                                "Do NOT tell them they won — let the contrast speak naturally.")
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
                                 {:world w2
                                  :wake-transition? true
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
        open-facets (vec (filter #(contains? #{:untouched :offered} (get facet-states % :untouched))
                                 [:identity :companion :station :inventory :aptitudes :boons]))
        remaining-facets (vec (sort (:dream/remaining dream-st)))
        stalled-single-facet? (and (>= dream-turn-num 7) (<= (count open-facets) 1))
        pacing-note (cond
                      (or stalled-single-facet? (>= dream-turn-num 6))
                      (str "Dream turn " dream-turn-num ": keep the story vivid and alive, and begin guiding toward a natural, earned turning point or climax over the next 1-2 turns so the player can resolve it and wake cleanly (any facet that never came up organically can stay open for waking play!).")
                      :else
                      "Play this surreal micro-adventure naturally and vividly! Respond genuinely to what the player actually did and said, give characters real human warmth/humor/personality, and PASSIVELY infer only whatever facets authentically emerged—NEVER force a 3-item starter menu, scripted crossing pitch, or boon quiz.")
        minigame-ctx (cond-> {:dream-turn dream-turn-num
                              :current-scene (:dream/scene dream-st)
                              :turns-in-scene (long (or (:dream/turns-in-scene dream-st) 0))
                              :dream-thread (:dream/thread dream-st)
                              :observed-so-far (into {} (map (fn [[k v]] [k (:value v)]) (:dream/seeds dream-st)))
                              :facet-states facet-states
                              :still-open-if-natural open-facets
                              :unexplored-facets remaining-facets
                              :pacing-guidance pacing-note
                              :avoid-echoes (vec (or (:dream/motifs dream-st) []))}
                       stalled-single-facet? (assoc :stall-closure-required? true))]
    (loop [attempt 1
           prior-v []
           total-cost 0.0
           rollbacks 0]
      (let [resp (invoke-runtime-role
                   (:session/llm-client session)
                   :dream-weaver
                   (cond-> {:world-seed (:session/world-seed session)
                            :dream-premise (seed-dream-premise (:session/world-seed session))
                            :naming-cue (seed-phonetic-cue (:session/world-seed session) dream-turn-num)
                            :mode :open-dream-minigame
                            :dream-minigame minigame-ctx
                            :beat-cue cue
                            :answering-beat-cue cue
                            :recent-prose (:session/recent-prose session)
                            :player-input player-input}
                     next-cue (assoc :next-beat-cue next-cue)
                     (seq prior-v) (assoc :prior-violations prior-v))
                   {:max-retries 3})
            c1 (+ total-cost (double (or (:cost resp) 0.0)))]
        (if-not (:ok? resp)
          (if (< attempt max-r)
            (recur (inc attempt) (conj prior-v (str "Dream EDN error: " (:error resp))) c1 (inc rollbacks))
            {:ok? false :session session :error (:error resp) :errors (:errors resp) :violations prior-v})
          (let [raw-out (:data resp)
                norm-exts (mapv normalize-dream-extraction-for-s4 (:extractions raw-out))
                extracted-axes (into #{} (map :axis) norm-exts)
                auto-decline (when (and (>= dream-turn-num 10)
                                        (= 1 (count open-facets))
                                        (not (contains? extracted-axes (first open-facets))))
                               (first open-facets))
                eff-declined (cond-> (vec (or (:declined-axes raw-out) []))
                               auto-decline (conj auto-decline))
                force-break? (and (>= dream-turn-num 12) (not (true? (:wake-now raw-out))))
                turn-map (cond-> {:extractions norm-exts
                                  :wake-now (boolean (or (:wake-now raw-out) force-break?))
                                  :prose (:prose raw-out)}
                           (or (:pacing raw-out) force-break?)
                           (assoc :pacing (if force-break? :break (:pacing raw-out)))
                           (:offered-axes raw-out) (assoc :offered-axes (:offered-axes raw-out))
                           (seq eff-declined) (assoc :declined-axes eff-declined)
                           (or (:dream-outcome raw-out) force-break?)
                           (assoc :dream-outcome (if force-break? :beaten (:dream-outcome raw-out)))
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
            dir-ctx (cond-> {:scene scene0
                             :player-profile (player-profile-summary w0)
                             :world-ripples (world-ripples-summary w0)
                             :npc-routines (world/predict-npc-locations w0)
                             :offscreen-npc-pulses (world/offscreen-relationship-pulses w0)
                             :odoyle-summary (dissoc summary0 :dormant-arcs)
                             :known-locales (known-locales-map w0)
                             :other-known-npcs (absent-known-npcs w0)
                             :naming-cue (seed-phonetic-cue (:session/world-seed session)
                                                            (+ (long (:session/turn session))
                                                               (count (:facts w0))))
                             :turns-in-current-locale turns-here
                             :held-items (player-held-items w0)
                             :locale-items (locale-available-items w0)
                             :open-commitments (open-commitments-list w0)
                             :recent-prose (:session/recent-prose session)
                             :player-input player-input
                             :attempt attempt
                             :prior-violations prior-violations}
                      (some? (world-region-summary w0)) (assoc :world-region (world-region-summary w0))
                      (seq (current-locale-depths w0)) (assoc :locale-depths (current-locale-depths w0))
                      (seq (present-npc-depths w0)) (assoc :npc-depths (present-npc-depths w0))
                      (some? (get-in w0 [:facts :world/exchange :exchange/active]))
                      (assoc :active-exchange (get-in w0 [:facts :world/exchange :exchange/active])))
            dir-res (invoke-runtime-role llm-client :codeact-director dir-ctx {:max-retries 3})
            cost1 (+ total-cost (double (or (:cost dir-res) 0.0)))]
        (if-not (:ok? dir-res)
          (let [err-detail (:detail (last (:errors dir-res)))
                v [(str "Director EDN error: " (name (or (:error dir-res) :unknown))
                        (when (and (string? err-detail) (not (string/blank? err-detail)))
                          (str " (" err-detail ")")))]]
            (if (and (< attempt max-retries)
                     (not (contains? #{:unauthorized :insufficient-balance :missing-api-key} (:error dir-res))))
              (recur (inc attempt) (into prior-violations v) cost1 (inc rollbacks))
              {:ok? false :session session :error (:error dir-res) :violations (into prior-violations v)}))
          (let [dir-data (:data dir-res)
                bindings (build-turn-sandbox-bindings turn-atom llm-client {:max-retries 2})
                sandbox-env (assoc (codeact/make-sandbox-env bindings) :max-lines 40)
                eval-res (codeact/eval-director-code (:code dir-data) sandbox-env eval-fn)
                st-after @turn-atom
                cost2 (+ cost1 (:cost st-after))
                retryable-tvs (filterv #(contains? #{:invalid-rel-delta
                                                     :invalid-time-delta
                                                     :invalid-time-of-day
                                                     :invalid-beat-publicity
                                                     :amnesia-invariant-violation
                                                     :dormant-arc-hijack
                                                     :companion-separation-required
                                                     :locale-materialization-failed}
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
                    absent-entries (mapv (fn [entry]
                                           (cond-> {:name (:name entry)}
                                             (string? (:pronouns entry)) (assoc :pronouns (:pronouns entry))
                                             (string? (:away-note entry)) (assoc :away-note (:away-note entry))))
                                         (absent-known-npcs w-final))
                    loc-after (get-in w-final [:facts :player :player/location])
                    loc-changed (when (not= cur-loc loc-after) {:from cur-loc :to loc-after})
                    known-before (set (vals (:known-names summary0)))
                    known-after (set (vals (:known-names (odoyle/query-engine-state od-final w-final))))
                    newly-introduced (vec (sort (cset/difference known-after known-before)))
                    lazy-catchup (compute-stale-return-catchup w0 w-final)
                    last-mc (get-in w-final [:facts :player :player/last-mastery-cue])
                    fresh-mastery-cue (when (and (map? last-mc)
                                                 (>= (long (or (:turn last-mc) -1)) (long (:turn w-final)))
                                                 (not= last-mc (get-in w0 [:facts :player :player/last-mastery-cue])))
                                        (:cue last-mc))
                    safe-exchange (world/narrator-safe-exchange w-final)
                    stakes-band (get-in st-after [:last-stakes :outcome-band])
                    failed-roll? (contains? #{:catastrophic-folly :costly-mishap :narrow-setback} stakes-band)
                    mixed-roll? (contains? #{:dramatic-clash :tense-stalemate :setback-with-silver-lining} stakes-band)
                    folly-band? (or failed-roll? (= :setback-with-silver-lining stakes-band))
                    code-summary (when (and (map? res-val)
                                            (string? (:event-summary res-val))
                                            (not (string/blank? (:event-summary res-val))))
                                   (:event-summary res-val))
                    non-blank (fn [s] (when (and (string? s) (not (string/blank? s))) s))
                    raw-event-summary (or code-summary
                                          (when failed-roll? (non-blank (:on-failure-summary dir-data)))
                                          (when mixed-roll?
                                            (or (non-blank (:on-mixed-summary dir-data))
                                                (when folly-band? (non-blank (:on-failure-summary dir-data)))))
                                          (non-blank (:event-summary dir-data))
                                          (if (seq (:transition-violations st-after))
                                            (str "Attempt blocked by world constraints: "
                                                 (string/join "; " (map :reason (:transition-violations st-after))))
                                            (str "Player action resolved: " player-input)))
                    event-summary (scrub-unintroduced-names-from-summary w-final raw-event-summary)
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
                                 (seq absent-entries) (assoc :absent-known-npcs absent-entries)
                                 (seq newly-introduced) (assoc :newly-introduced-names newly-introduced)
                                 (string? fresh-mastery-cue) (assoc :mastery-cue fresh-mastery-cue)
                                 safe-exchange (assoc :active-exchange safe-exchange)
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
                                     {:world w-final
                                      :event-summary event-summary
                                      :outcome-band (:outcome-band cues)
                                      :newly-introduced-names newly-introduced
                                      :absent-known-npcs absent-entries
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
