# Aethel RPG Engine v2 (`etheric-rpg-engine`)

Full ground-up Clojure 1.12 rewrite of the headless AI-driven text RPG engine, synthesized slice-by-slice via **Clojent MCP** and live-playtested end-to-end against **DeepSeek-V4.1-Flash-1017** (`deepseek-flash`).

> Legacy v1 code is preserved untouched at git tag `v1-legacy` and branch `archive/v1`.

## Core Architecture

- **ECS + Authentic `net.sekao/odoyle-rules` 1.3.1 RETE (`aethel.world` + `aethel.odoyle`):** Offloads world clock (360-day calendar), permanent retrograde amnesia, Zero-Trust epistemic name masking, bodily/spatial constraints, companion permanence, NPC priority collisions, single-owner item conservation, witnessed rumor propagation, entity alias resolution, conditional item/boon effects over Clojure's `make-hierarchy`/`derive`/`isa?` DAG, due commitments, lazy off-screen staleness, seed-to-world entailments, and dormant-arc anti-hijack isolation out of the LLM context window.
- **Universe Algebra (`aethel.algebra`):** Continuous antisymmetric simplex composition (`Materia + Kinturgy + Aethel = 1.0`, `Kinturgy > Materia > Aethel > Kinturgy`) + scale tier (`1..10`) producing deterministic `:dice-modifier` and zero-trust `:physics-cue`.
- **State-Coupled Fortune & Folly (`aethel.dice`):** Stakes-gated, 100% symmetric `2d20` resolution across 10 outcome bands (`:fortune` / `:clash` / `:folly`), emitting narrator-safe `:narrative-cues`.
- **Simula World-Building & Double-Critic (`aethel.simula`):** 5 orthogonal axes (`:geography`, `:factions`, `:economy`, `:social-strata`, `:tensions`), wired `:complexification-level` (`1..5`), 1-of-N Jaccard diversification, Active-Predicate Binder (Invariant #11), lazy catch-up planning, and pre-commit Double-Critic (Support Critic A + Adversarial Critic B).
- **5-Beat Sensory Fever Dream (`aethel.dream`):** Organic optional collection across 6 axes (`:identity`, `:station`, `:inventory`, `:companion`, `:boons`, `:aptitudes`) supporting explicit choice, vague impression, beat skip, one-shot persona dump, and rush-wake, compiling into Invariant #9 entailments and mandatory permanent retrograde amnesia.
- **Allowlisted Babashka SCI CodeAct Loop & Zero-Regex LLM Shell (`aethel.prompts`, `aethel.llm`, `aethel.codeact`, `aethel.deepseek`, `aethel.runtime`):**
  - **Hard Zero-Regex Law:** Zero `re-find`, `re-seq`, `re-matches`, `re-pattern`, or regex literals anywhere in `src/` or `test/`. All LLM outputs are strict EDN parsed via `clojure.edn/read-string` + `clojure.spec.alpha`, with open-ended prose continuity verified by the Semantic Critic (`:precommit-critic`).
  - **Real `org.babashka/sci` 0.15.60 sandbox** exposing ONLY the 16 curated preloaded Clojure functions (zero JVM classes, zero I/O, zero `eval`/`load-string`) over immutable turn snapshots with atomic rollback and bounded silent self-repair.
- **Headless Playtest REPL & Combinatorial Fuzzer (`aethel.playtest`, `aethel.cli`, `dev/live_playtest.clj`):** 256-seed genesis matrix (`2^6` axes × 4 input modes), 10 archetype probes, 11-invariant oracle, deterministic replay, interactive dual-channel CLI (`Channel A` diegetic prose + toggleable `Channel B` `[DEV TRACE]`), and live DeepSeek multi-scenario sweep.

## Modules & Clojent Slices

| Slice / Layer | Namespaces | Role |
|---|---|---|
| **S1** (Clojent) | `aethel.algebra`, `aethel.dice`, `aethel.contracts` | Universe Algebra, Fortune & Folly `2d20`, EDN spec registry & zero-trust validators |
| **S2** (Clojent + RETE) | `aethel.world`, `aethel.odoyle` | Immutable EAV store, `isa?` tag hierarchy, conditional effects, transition guards, event log + real `odoyle-rules` 1.3.1 RETE |
| **S3** (Clojent) | `aethel.simula` | 5-axis Simula taxonomy, 1-of-N diversification, Active-Predicate Binder, lazy catch-up, Double-Critic |
| **S4** (Clojent) | `aethel.dream` | 5-beat fever-dream state machine, confidence precedence, deterministic seed defaults, Inv #9 entailments |
| **S5** (Clojent + SCI) | `aethel.prompts`, `aethel.llm`, `aethel.codeact`, `aethel.deepseek`, `aethel.runtime` | Lean role prompts, zero-regex EDN parser, `LLMClient` protocol, DeepSeek HTTP (`deepseek-flash`), Babashka SCI 16-fn runtime |
| **S6** (Clojent + CLI) | `aethel.playtest`, `aethel.cli`, `dev/live_playtest.clj` | 256-seed combinatorial fuzzer, 11-invariant oracle, dual-channel interactive REPL & live DeepSeek playtest suite |

## Running Tests & Headless Playtest

```bash
# Run the full JVM unit, generative test.check, 256-seed integration, and zero-regex audit suite
clojure -M:test

# Launch the interactive headless playtest REPL (uses DEEPSEEK_API_KEY env var, model: deepseek-flash)
DEEPSEEK_API_KEY=... clojure -M:playtest --trace --seed 42

# Run the live multi-scenario DeepSeek-V4.1-Flash-1017 playtest suite (all 8 scenarios or named subset)
DEEPSEEK_API_KEY=... clojure -M:live-playtest
DEEPSEEK_API_KEY=... clojure -M:live-playtest s1-noble-companion s5-hallowed-cemetery s8-deep-arc-and-spoken-names
```
