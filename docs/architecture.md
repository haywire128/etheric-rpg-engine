# Aethel RPG Engine v2 — Engineering Architecture, O'Doyle ECS Schema & Prompt Preplan

**Author:** Henry (Lead Developer) — in collaboration with Ted (UX/Narrative) & Jim (Spec/Ontology/Playtest Matrix)
**Status:** Preplanning Spec (Ready for Kyle / Ted / Jim Review before Clojent Synthesis)
**Target Runtime:** Headless JVM Clojure 1.12 (`clojure -M:test` + `clojure -M:playtest`), Babashka SCI CodeAct sandbox, `net.sekao/odoyle-rules`, synthesized & SCI-verified slice-by-slice via **Clojent MCP**.

---

## 1. Core Architectural Principle

> **Golden Law:** Never ask a prompt to enforce an invariant that data projection, `odoyle-rules`, or an atomic spec gate can enforce structurally.

Priority #1 is **never breaking cohesiveness or immersiveness** across unbounded turns (Turn 1 → Turn 10,000) and across any combination of player life-paths (OP protagonist, humble merchant, romantic/social climber, family-builder, nation-builder, or total skip-everything wanderer).

### Layer Separation (Functional Core + Imperative Shell)

```
src/aethel/
├── contracts.clj        (S1 — Pure SCI-verifiable EDN specs, zero-regex validators & Semantic Critic contract)
├── algebra.clj          (S1 — Pure Kinturgy/Materia/Aethel simplex + RPS + scale math)
├── dice.clj             (S1 — Pure state-coupled 2d20 Fortune & Folly + stakes gate)
├── world.clj            (S2 — odoyle-rules RETE session, 9 rule groups, atomic snapshots, event log)
├── simula.clj           (S3 — 5-axis orthogonal taxonomy, complexification 1-5, 1-of-N, Double-Critic)
├── dream.clj            (S4 — 5-beat fever-dream state machine, optional-axis capture, amnesia wake)
├── prompts.clj          (S5 — The 6 lean in-engine role prompts + strict EDN output schemas)
├── codeact.clj          (S5 — Babashka SCI allowlisted sandbox + 16 preloaded Clojure fns + self-repair)
├── llm.clj              (S5 — Thin OpenRouter/mock LLM protocol shell; zero domain logic)
└── playtest.clj         (S6 — Headless interactive dev REPL + fever-dream permutation sweep + invariant auditor)
```

---

## 2. Locked Universe Algebra (`Kinturgy` · `Materia` · `Aethel`)

Every instantiated entity, locale, item, boon, or physical/arcane action carries:

```clojure
{:algebra/composition {:materia 0.75 :kinturgy 0.20 :aethel 0.05} ;; all > 0.0, sum == 1.0
 :algebra/scale       4}                                           ;; integer/log tier 1..10
```

- **Materia (Matter):** Mass, density, hardness, physical structure, goods, territory, bodily frame.
- **Kinturgy (Energy):** Heat, fire, kinetic impact, metabolism, growth rate, speed, fever surge.
- **Aethel (Spacetime):** Age, spatial reach/footprint, traversal across a lifespan, persistence, causality, dilation, memory continuity.
- **RPS Cycle (`K > M > A > K`):**
  - **Kinturgy > Materia:** Energy burns, melts, shatters matter (fire vs. dense tree; fever surging through body).
  - **Aethel > Kinturgy:** Spacetime dissipates, dilates, or outlasts raw energy (distance/time cooling fire or fever).
  - **Materia > Aethel:** Mass anchors and curves spacetime (dense iron/stone seals resisting displacement, decay, or illusion).
- **Continuous Antisymmetric RPS Advantage** (`adv(A, T) = -adv(T, A)` ∈ `[-1.0, +1.0]`):
  ```clojure
  (defn rps-advantage [{mA :materia kA :kinturgy aA :aethel}
                       {mT :materia kT :kinturgy aT :aethel}]
    (+ (- (* kA mT) (* mA kT))
       (- (* aA kT) (* kA aT))
       (- (* mA aT) (* aA mT))))
  ```
- **Scale & Non-Combat Coupling:**
  - `scale-delta = (- (:scale actor) (:scale target))` prevents a matchstick (`scale 1`) from vaporizing an ancient redwood (`scale 7`), and gives an OP protagonist (`scale 8–10`) authentic physical dominance without fake nerfs.
  - **Social/political/romantic arcs** are NOT forced into artificial M/K/A combat math; they resolve via `odoyle-rules` relationships, stances, status, debts, and reputation — both layers feed the same Fortune & Folly stakes resolver.
  - **Diegetic fever-dream tie-in:** The opening fever is literally a Kinturgy spike straining Materia while shearing Aethel (retrograde amnesia).

---

## 3. Locked Fortune & Folly System (`aethel.dice`)

- **Stakes Gate (`stakes-warranted?`):** Simple uncontested observation/dialogue returns `{:rolled? false}` — no random chaos on routine beats.
- **State-Coupled `2d20`:** Rolls `raw-fortune` (`1..20`) and `raw-folly` (`1..20`), plus deterministic `mod-total` derived by `odoyle-rules` from aptitudes, boons, bodily state, relationships, and M/K/A coupling.
- **Orthogonal Outputs (100% Symmetric):**
  - `eff-margin = (+ raw-fortune mod-total (- raw-folly))`
  - `:direction` → `:fortune` (`> 0`), `:folly` (`< 0`), `:clash` (`== 0`, zero tie bias!)
  - `:intensity` → `(/ (+ raw-fortune raw-folly) 40.0)` ∈ `[0.05, 1.0]`
  - `:counter-force` → `(/ (min raw-fortune raw-folly) 20.0)` ∈ `[0.05, 1.0]`
  - `:outcome-band` (symmetric 10-band partition):
    - `:clash` → `:dramatic-clash` (`intensity >= 0.65`) | `:tense-stalemate`
    - `:fortune` → `:clean-triumph` (`margin >= 8, cf < 0.50`) | `:hard-won-with-complication` (`cf >= 0.65`) | `:solid-success` (`margin >= 4`) | `:quiet-edge`
    - `:folly` → `:catastrophic-folly` (`margin <= -8, cf < 0.50`) | `:setback-with-silver-lining` (`cf >= 0.65`) | `:costly-mishap` (`margin <= -4`) | `:narrow-setback`
- **Zero-Trust Narration:** `narrator-oracle` NEVER receives raw numbers, `:fortune`/`:folly` labels, or trait keywords — only `{:outcome-band ... :physics-cue ... :friction-source ...}`.

---

## 4. Complete `odoyle-rules` ECS Fact Schema (`aethel.world`)

Every world fact is an `[id attr val]` triple in the O'Doyle RETE session (backed by an append-only EDN event log for deterministic replay and `fork-session`).

### 4.1 Fact Catalog

| Entity ID Pattern | Attribute | Value Shape | Purpose |
|---|---|---|---|
| `:world/clock` | `:clock/epoch-min` | `nat-int` | True elapsed simulation minutes (never turns×N) |
| `:world/clock` | `:clock/season` | `#{:spring :summer :autumn :winter}` | Derived from `:clock/epoch-min` |
| `:world/clock` | `:clock/year` | `pos-int` | Derived from `:clock/epoch-min` |
| `:world/clock` | `:clock/time-of-day` | `#{:dawn :morning :noon :afternoon :dusk :night}` | Derived from `mod epoch-min 1440` |
| `:world/meta` | `:world/phase` | `#{:fever-dream :awake}` | Gates Dream Weaver vs. main turn loop |
| `:world/meta` | `:play/scale` | `#{:intimate :local :regional :realm}` | Temporal/spatial zoom level |
| `:world/meta` | `:world/complexification` | `1..5` | Simula contradiction/depth knob |
| `:world/meta` | `:world/turn` | `nat-int` | Turn counter |
| `:dream/state` | `:dream/beat` | `1..5` | Current fever-dream sensory beat |
| `:dream/state` | `:dream/recorded-axes` | `set` of dream axis kws | Tracks optional choices collected organically |
| `:dream/state` | `:dream/seeds` | `map` `{axis {:value .. :confidence ..}}` | Raw seeds crystallized on `wake-up!` |
| `:player` | `:entity/name` | `string` | Player's chosen/default name |
| `:player` | `:entity/pronouns` | `{:subj str :obj str :poss str}` | Immutable pronoun sheet |
| `:player` | `:entity/age-years` | `pos-int` | Derived from `:player/birth-epoch-min` + clock |
| `:player` | `:player/amnesia-locked?` | `true` (permanent) | Hard-blocks internal pre-fever flashbacks |
| `:player` | `:player/social-status` | `keyword` or `map` | E.g. `:destitute`, `:commoner`, `:gentry`, `:noble` |
| `:player` | `:player/bodily-state` | `#{:fever-bound :fever-weak :wounded :fatigued :hale}` | Constrains legal physical transitions |
| `:player` | `:entity/posture` | `#{:lying :sitting :standing :kneeling :mounted}` | Spatial posture anchor |
| `:player` | `:entity/locale` | `vector` of keywords | Hierarchical Simula path |
| `:player` | `:entity/zone` | `keyword` | Sub-room anchor (`:bedside`, `:doorway`, `:hearth`) |
| `:player` | `:algebra/sig` | `{:materia .. :kinturgy .. :aethel .. :scale ..}` | Player M/K/A composition + scale |
| `:player` | `:player/boons` | `vector` of boon maps (with M/K/A) | Optional dream boons |
| `:player` | `:player/aptitudes` | `map` `{domain tier}` | Optional dream aptitudes |
| `:player` | `:player/knows-algebra-terms?` | `boolean` | Default `false`; unlocks scholarly words only if learned in-world |
| `[:knows :player npc-eid]` | `:knowledge/name-known?` | `boolean` | **Epistemic gate:** `perceive-scene` hides `:entity/name` when `false` |
| `[:knows :player lore-id]` | `:knowledge/lore-revealed?` | `boolean` | **Lore gate:** withholds `:lore/hook` until earned |
| `[:npc/*]` | `:entity/name` / `:entity/descriptor` / `:entity/pronouns` | canonical strings/map | Immutable visual identity (prevents morphing) |
| `[:npc/*]` | `:entity/locale` / `:entity/zone` / `:entity/posture` / `:npc/active?` | path / kw / bool | Prevents inactive NPC phantom actions |
| `[:npc/*]` | `:npc/companion?` / `:companion/status` | `bool` / `#{:present :nearby :separated}` | Prevents silent companion disappearance |
| `[:npc/*]` | `:npc/priorities` | `vector` of `{:type :target :reason :urgency}` | Drives priority collisions + lazy catch-up |
| `[:npc/*]` | `:algebra/sig` | M/K/A + scale | Physical signature |
| `[:item/*]` / `[:prop/*]` | `:prop/locale` / `:prop/zone` / `:prop/holder` / `:prop/descriptor` / `:algebra/sig` | canonical placement | Prevents teleporting swords/props |
| `[:locale path]` | `:locale/name` / `:locale/atmosphere` / `:locale/anchors` / `:locale/last-visited-min` / `:locale/materialized?` | Simula locale data | Anchors + lazy temporal catch-up |
| `[:rel src tgt]` | `:rel/strength` / `:rel/stance` / `:rel/leverage` | `-1.0..1.0` / kw / map | Social resolution + escalation |
| `[:beat id]` | `:beat/kind` / `:beat/entities` / `:beat/locale` / `:beat/epoch-min` / `:beat/summary` | Typed permanent milestone | **Tier-2 O(1) episodic memory** (zero compaction rot) |
| `[:arc path-kw]` | `:arc/momentum` / `:arc/stage` / `:arc/hooks` | `0.0..1.0` / kw / vec | **Composable life-path arcs** (`:martial`, `:mercantile`, `:domestic`, `:courtly`, `:sovereign`, `:arcane`) |
| `[:repeat action-sig]` | `:repeat/count` / `:repeat/last-turn` | `nat-int` | Deterministic repetition decay & NPC irritation |
| `:prose/cooldown` | `:prose/recent-motifs` | bounded ring-vec (last 12) | Anti-echo list so prose stops looping stale clichés |

### 4.2 Eleven Deterministic `odoyle-rules` Rule Groups

1. **Clock & Aging Derivation:** Updates `:clock/time-of-day`, `:clock/season`, `:clock/year`, and `:entity/age-years` automatically from `:clock/epoch-min`.
2. **Epistemic Projection Filter:** Builds `:view/scene` stripping any NPC `:entity/name` lacking `[:knows :player npc-eid] :knowledge/name-known? true`, withholding unrevealed `:lore/hook`s, and keeping dormant background faction threats **completely out of `narrator-oracle`'s context**.
3. **Bodily & Spatial Feasibility Guard:** Flags `:invariant/violation` if a proposed delta moves a `:fever-bound` / `:lying` actor across zones/locales without an effort transition, or invokes an `:npc/active? false` character without an explicit `:arrival` delta.
4. **Companion Continuity Guard:** Flags `:invariant/violation` if a `:companion/status :present` companion is omitted from active scene transitions without an explicit separation event.
5. **Hard Retrograde Amnesia Guard:** Rejects any delta attempting to assert `:player/amnesia-locked? false` or internal pre-fever memory recovery (external clues/letters/scars remain allowed as `:beat/discovery`).
6. **NPC Priority Collision Detector:** Fires `:scene/friction` whenever the player's declared intent collides with a present NPC's `:npc/priorities` (e.g., player tries to flee while attendant holds `:protect-entity`), preventing sycophantic de-escalation.
7. **Stakes & Asymmetric OP Challenge Escalator:** Decides `stakes-warranted?` and, when player `:algebra/scale >= 7`, flags `:challenge/asymmetric-stakes` (collateral risk, fragile companions, political/supply fallout, Aethel mysteries) instead of nerfing rolls.
8. **Lazy Off-Screen Staleness Detector:** Fires `:locale/needs-catchup` when the player enters a `:locale/materialized? true` location with `(- epoch-min last-visited-min) >= threshold`, triggering one lazy `simula-weaver` catch-up pass.
9. **Composable Life-Path Threshold Detector:** Accumulates action-domain counters and fires `:witness/trigger` when sustained behavior crosses threshold (e.g. ≥3 mercantile/domestic/courtly/sovereign/martial/arcane beats), waking `trajectory-witness` to assert or advance multi-arc `:arc/*` facts and unlock `:play/scale` transitions.
10. **Seed-to-World Entailment Compiler (Invariant #9):** On `wake-up!` (and major status shifts), deterministically compiles player dream seeds into hard `{:must-satisfy #{...} :must-forbid #{...}}` world constraints (e.g. `:station :noble` → must have private quarters, fine linens, dedicated attendant; forbids alley/straw-mat). `precommit-critic` blocks Turn-1 commit on any mismatch.
11. **Intent Primacy & Anti-Hijack Guard (Invariant #10):** Maintains `:player/foreground-focus` (`{:target :intent :arc}`) from recent turns. Blocks unprovoked external plot interruptions (like inquisitors bursting in while courting a neighbor) unless the player explicitly engaged that faction or crossed a hard public exposure threshold (`:public-exposure >= threshold`); routes dramatic tension *inside* the player's active arc instead.

---

## 5. Preloaded Clojure `fn` API (Babashka SCI CodeAct Sandbox)

All 16 functions are preloaded into a strict allowlisted SCI context (zero JVM interop, zero file/network I/O, bounded 3–5 iterations per turn, running against an **immutable session snapshot**):

### Group A — Bounded Perception & Tier-2 Recall (Read-Only, O(1) Token Budget)
1. `(perceive-scene s)` → O'Doyle-filtered visible projection (no unintroduced names, no raw dice/traits, includes `:clock`, `:play/scale`, `:player`, `:locale`, `:present`, `:background`, `:anchors`, `:salient-beats`, `:avoid-echoes`).
2. `(query-facts s query-kw params)` → Named parameterized O'Doyle queries (`:local-npcs`, `:active-arcs`, `:unresolved-oaths`, `:locale-children`, `:stale-locales`) — never unbounded full-DB dumps.
3. `(recall-entity s eid-or-alias)` → Canonical sheet + all Tier-2 `:beat/*` milestone facts involving that entity + current `:rel/*`.
4. `(recall-arc s arc-kw)` → Active life-path momentum, stage, linked NPCs/factions, and recent beats.

### Group B — Atomic Rule-Checked State Mutation
5. `(assert-fact! s id attr val)` → Stages a spec-validated fact on the turn snapshot.
6. `(retract-fact! s id attr)` → Stages a fact retraction on the turn snapshot.
7. `(fire-rules! s)` → Runs O'Doyle RETE propagation and returns `{:ok true :fired [...] :violations [...]}`.
8. `(propose-transition! s delta-map)` → High-level validated transition (`:dt-minutes`, `:posture`, `:zone`, `:move-to`, `:introduce-npc`, `:record-beat`, `:rel-delta`, `:play/scale`); runs O'Doyle invariant guards and returns `{:accepted? bool :violations [...] :derived {...}}`.

### Group C — Simula World Synthesis + Pre-Commit Double-Critic
9. `(expand-taxonomy! s {:axis kw :parent-path vec :complexification int})` → Invokes `simula-weaver` (`:aot-taxonomy`) with 1-of-N diversification across the 5 orthogonal axes (`:geography`, `:factions`, `:economy`, `:social-strata`, `:tensions`), passes candidate through `critic-verify`, commits only on approval.
10. `(materialize-locale! s path)` → JIT populates a newly entered locale (`:jit-locale`) including M/K/A signatures and NPC priorities, gated by `critic-verify`.
11. `(deepen-entity! s eid)` → JIT deepens a `:stubbed? true` entity (`:forger-deepen`) on direct interaction, gated by `critic-verify`.
12. `(critic-verify s candidate)` → Runs Simula's two-sided Double-Critic (`:consistency-check` + `:antagonistic-contradiction-check`) against current ECS facts + M/K/A laws.

### Group D — State-Coupled Fortune & Folly + Universe Algebra
13. `(resolve-stakes s {:actor eid :target eid-or-nil :domain kw :intent str :approach-mka map-or-nil})` → Runs O'Doyle stakes gate, computes M/K/A `rps-advantage` + `scale-delta` + social/aptitude modifiers, rolls seedable 2d20 when warranted, returns `{:rolled? bool :dice {...} :algebra {...} :modifiers [...] :outcome-band kw :narrative-cues {...}}`.

### Group E — Fever-Dream Genesis & Bounded Sub-Agent Invocation
14. `(record-dream-choice! s {:axis kw :value any :confidence kw})` → Records optional fever-dream seed (`:identity`, `:station`, `:inventory`, `:companion`, `:boons`, `:aptitudes`) and advances beat readiness.
15. `(wake-up! s)` → Coherently fills any unchosen optional axes from world seed + fever motif, locks `:player/amnesia-locked? true`, initializes starter Simula locale + attendants matching player station/companion, transitions `:world/phase` to `:awake`.
16. `(invoke-role role-kw bounded-ctx)` → Calls one of the narrow sub-agents (`:dream-weaver`, `:simula-weaver`, `:precommit-critic`, `:narrator-oracle`, `:trajectory-witness`) with strict `clojure.spec.alpha` EDN validation (`valid-narrator-output?` / `valid-critic-verdict?`, ZERO regex on LLM prose) and Semantic Critic verification (silent bounded retry on violation).

---

## 6. The 8 Engineering Invariants Checklist (Automated S6 Playtest Assertions)

| # | Root LLM Limitation | Structural Countermeasure | Automated S6 Playtest Assertion |
|---|---|---|---|
| 1 | **Epistemic Leakage** (names, lore, dice/traits) | Zero-trust `perceive-scene` (`valid-scene-projection?`) strips unintroduced names, locked hooks, dice numbers & keywords; zero regex on LLM prose | `valid-scene-projection?`, `valid-narrator-output?`, and Semantic Critic `::critic-verdict` pass 100% of turns |
| 2 | **Spatial / Bodily / Companion Drift** | O'Doyle posture/zone/companion invariant rules in `propose-transition!` | Zero teleportation while `:fever-bound`; every `:companion/status :present` stays anchored |
| 3 | **Multi-Hop Telephone Game** | Single prose author (`narrator-oracle`) + immutable entity descriptors & pronouns | Zero pronoun flips or descriptor contradictions across consecutive turns |
| 4 | **Sycophancy & Cozy-Trope Loops** | Binding M/K/A + Fortune/Folly outcome bands, NPC priority collisions, repeat-decay & motif cooldown | Folly rolls & priority collisions produce observable friction; motif echo rate below ceiling |
| 5 | **Worldgen Mode Collapse** | 5-axis Simula taxonomy + wired `:complexification` + 1-of-N + pre-commit Double-Critic | Generated regions/NPCs span distinct trait/tension clusters; critic catches injected contradictions |
| 6 | **Context Rot & Compaction Amnesia** | Lean <50-line prompts + Tier-1 O'Doyle + Tier-2 Typed Milestone Beats + 2–3 turn prose window | Turn-50+ callbacks to Turn-3 oaths/debts resolve with 100% factual accuracy in O(1) prompt tokens |
| 7 | **CodeAct / EDN Fragility** | Babashka SCI allowlist + high-level preloaded `fn`s + immutable snapshot rollback + silent retry | Zero unhandled exceptions, zero partial-commit states, zero error text leaked to player |
| 8 | **Temporal & Agency Drift** | Explicit `:dt-minutes` world clock + `:play/scale` inflection stops + no player puppeteering | Sleep/montage inputs advance `:clock/epoch-min` cleanly and return control with 2–3 tactile anchors |
| 9 | **Seed-to-World Entailment Drop** ("noble wakes in alley") | `odoyle-rules` derives hard `:must-satisfy` / `:must-forbid` opening & world constraints from dream seeds; `precommit-critic` blocks violations | Every chosen dream axis (`station`, `companion`, `inventory`, `age`, `boons`) is concretely reflected in Turn-1 locale, attendants & prose; zero forbidden setting mismatches |
| 10 | **Plot-Hook Gravity / Narrative Hijacking** ("church hunt hijacks courtship") | Zero unrequested lore bait in `perceive-scene`; `:player/foreground-focus` + Intent Primacy guard blocks unprovoked external plot derailment; friction escalates *within* the player's chosen arc | Across cozy/romantic/merchant/domestic runs with hidden OP boons, zero unprovoked faction/quest hijacks yank the player away from their active focus target |

### 6.1 Upgraded S6 Playtest Architecture (Boundless Agency Coverage)
To avoid brittle, narrow playtests, Slice S6 runs a **3-Layer Playtest Harness**:
1. **Combinatorial Seed Fuzzer (Pairwise Covering Array):** Sweeps cross-combinations of `(station × age × gender × companion × inventory × boon-scale × dream-skip-pattern)`—including contradictory/edge combos—verifying **Invariant #9 (Seed Entailment)** on every Turn-1 wake.
2. **Adversarial & Off-Rails Agency Bots:** Includes *Cozy/Romantic Refuser* (explicitly refuses epic hooks to test **Invariant #10 Anti-Hijack**), *Chaotic Gremlin* (absurd/impossible/repetitive actions), *Scale-Shifter* (minutes → 2-year montage → intimate dialogue), *Amnesia Detective* (probes memory/name leaks), and *Multi-Arc Hybrid* (OP + merchant + spouse + sovereign).
3. **Deterministic Replay & Diff Capture:** Every failed invariant saves a minimal reproducible seed + EDN event log so fixes target `odoyle-rules` / `precommit-critic` rather than ad-hoc prompt patches.

---

## 7. Draft In-Engine Role Prompts (Henry's Scope)

### 7.1 `codeact-director` (Root Turn Orchestrator — Target <45 Lines)

```text
You are the CodeAct Director for a headless Clojure RPG engine.
Output ONLY a concise Clojure form (3–15 lines) evaluated inside a sandboxed SCI REPL.
No markdown fences, no prose, no explanations.

Preloaded bindings: `s` (immutable turn snapshot), `input` (raw player string), `phase` (:fever-dream or :awake).
Preloaded fns:
  Perception: (perceive-scene s), (query-facts s q params), (recall-entity s ref), (recall-arc s)
  State:      (assert-fact! s id attr val), (retract-fact! s id attr), (fire-rules! s), (propose-transition! s delta)
  Simula:     (expand-taxonomy! s opts), (materialize-locale! s path), (deepen-entity! s eid), (critic-verify s cand)
  Stakes:     (resolve-stakes s action-spec)
  Dream:      (record-dream-choice! s choice), (wake-up! s)
  Roles:      (invoke-role role-kw ctx) ;; :dream-weaver :simula-weaver :precommit-critic :narrator-oracle :trajectory-witness

Turn Protocol:
1. If (= phase :fever-dream):
   - Inspect (perceive-scene s) and call (invoke-role :dream-weaver {:scene ... :input input}).
   - Apply every returned seed via (record-dream-choice! s ...) and call (wake-up! s) if ready or player forces waking.
   - Return {:narrative (:narrative res) :state s'}.
2. If (= phase :awake):
   - Read (perceive-scene s). Fetch specific Tier-2 history with (recall-entity s ...) ONLY if player references a past person/oath.
   - If player travels to an unmaterialized locale, call (materialize-locale! s dest) first; if interacting deeply with a stubbed entity, call (deepen-entity! s eid).
   - Call (resolve-stakes s ...) for any contested, physical, social-leverage, or arcane action (skip for pure observation).
   - Stage explicit state changes + :dt-minutes via (propose-transition! s ...). If :violations is non-empty, adjust the delta rather than bypassing the guard.
   - Call (invoke-role :narrator-oracle {:scene (perceive-scene s') :input input :resolution res :recent-prose (:recent-prose s') :avoid-echoes (:avoid-echoes s')}) — NEVER pass unintroduced names, locked lore, or raw dice numbers.
   - If (fire-rules! s') triggers :witness/trigger, invoke :trajectory-witness and assert returned :arc/* facts.
   - Return {:narrative (:narrative nar) :state s'}.
```

### 7.2 `simula-weaver` Contract (Joint Henry + Jim)
- **Modes:** `:aot-taxonomy` (expands one of 5 orthogonal axes: `:geography`, `:factions`, `:economy`, `:social-strata`, `:tensions`), `:jit-locale` (populates immediate room anchors + entities + `:npc/priorities`), `:forger-deepen` (adds secrets, voice, contradictions), `:lazy-catchup` (projects elapsed `Δt` for stale locales).
- **Mandatory Output Fields:** Every generated entity/item/locale MUST include `:algebra/sig {:materia m :kinturgy k :aethel a :scale s}` justified by concrete physical traits (density/hardness, activity/heat/growth, age/span/traversal) plus `:complexification-level` (1–5) tension pairing.
- **Anti-Collapse:** At AOT/JIT time, generate 2–3 distinct candidate sketches internally and select the highest-novelty fit relative to existing sibling traits (`1-of-N`).

### 7.3 `precommit-critic` Contract (Joint Henry + Jim — Simula Double-Critic)
- **Two-Sided Verification:** Given `{:candidate ... :existing-facts ... :world-rules ...}`, evaluates BOTH:
  1. `:support-case` — does the candidate cohere with existing geography, station, M/K/A physics, and active arcs?
  2. `:adversarial-case` — what contradicts established facts, duplicates a cliché/trope, breaks scale calibration, or introduces unmotivated lore dumps?
- **Output:** `{:verdict :approve|:revise|:reject :issues [...] :patch {...}}`. Only `:approve` commits to the `odoyle-rules` session.

---

## 8. Clojent HTML+SVG Synthesis Slice Plan (S1–S6)

Every slice is authored as a standalone HTML+SVG specification, audited via `clojent_goldfish_review`, synthesized via `clojent_factory_start`, and verified with both Clojent SCI portfolio checks (`clojent_verify_portfolio`) and JVM `clojure -M:test`:

| Slice | Namespaces | Scope | Verification Gate |
|---|---|---|---|
| **S1** | `aethel.contracts`, `aethel.algebra`, `aethel.dice` | Core EDN specs, M/K/A simplex/RPS/scale math + `physics-cue`, symmetric 2d20 Fortune & Folly, zero-regex EDN validators & `::critic-verdict` | 100% Clojent SCI + `test.check` antisymmetry, simplex, dice-mirror & zero-regex EDN laws |
| **S2** | `aethel.world` | `odoyle-rules` RETE engine (all 9 rule groups), atomic snapshot/rollback, append-only EDN event log + replay | Clojent SCI pure IR + JVM `odoyle-rules` integration & determinism replay |
| **S3** | `aethel.simula` | 5-axis orthogonal taxonomy graph, complexification wiring, lazy staleness tracker, Double-Critic gate | Clojent SCI + portfolio mutation & adversarial nil/contradiction tests |
| **S4** | `aethel.dream` | 5-beat fever-dream state machine, optional-axis collector, coherent default filler, amnesia lock handoff | Clojent SCI + exhaustive test across all 2⁶ optional-axis subset combinations |
| **S5** | `aethel.prompts`, `aethel.codeact`, `aethel.llm` | 6 lean prompts, Babashka SCI allowlisted sandbox, 16 preloaded `fn`s, silent self-repair loop, OpenRouter/Mock protocol | Clojent SCI contracts + JVM Babashka SCI sandbox security & rollback tests |
| **S6** | `aethel.playtest` | Headless turn-by-turn dev REPL (story + sidecar trace), dream-choice permutation sweep, 8-invariant automated auditor | Mocked deterministic full-sweep CI + live LLM playtest soak runs |
