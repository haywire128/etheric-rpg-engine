# Aethel RPG Engine v2 (`etheric-rpg-engine`)

Full ground-up Clojure 1.12 rewrite of the headless AI-driven text RPG engine, synthesized slice-by-slice via **Clojent MCP**.

> The legacy v1 codebase is preserved untouched at git tag `v1-legacy` and branch `archive/v1`.

## Core Architecture

- **ECS + Deterministic Rule Engine (`net.sekao/odoyle-rules`):** Offloads world clock, amnesia/epistemic gating, bodily/spatial constraints, companion permanence, NPC priority collisions, seed-to-world entailments, intent primacy (anti-hijack), lazy off-screen catch-up, and composable multi-arc life-path detection out of the LLM context window.
- **Universe Algebra (`Kinturgy > Materia > Aethel > Kinturgy`):** Continuous antisymmetric simplex composition (`m + k + a = 1.0`) + `:scale` (`1..10`) driving deterministic physical/metaphysical coupling.
- **State-Coupled Fortune & Folly (`2d20`):** Stakes-gated, 100% symmetric 10-band resolution (`:fortune` / `:clash` / `:folly`) emitting zero-trust `:narrative-cues` (no raw numbers, keywords, or unintroduced names ever reach the narrator).
- **Simula World-Building:** 5-axis orthogonal taxonomy, wired complexification (`1..5`), 1-of-N diversification, and a pre-commit Double-Critic.
- **Sandboxed CodeAct Loop (`org.babashka/sci`):** 16 preloaded, spec-validated Clojure functions running on immutable turn snapshots with silent bounded self-repair.
- **Headless Playtest-First Harness:** Interactive dev REPL (pure diegetic text + sidecar `[DEV TRACE]`) plus a combinatorial fever-dream fuzzer and adversarial agency suite asserting all 10 Engineering Invariants.

## Clojent Build Slices

| Slice | Namespaces | Status |
|---|---|---|
| **S1** | `aethel.algebra`, `aethel.dice`, `aethel.contracts` | Verified (`28 tests / 184 assertions`, `173 specs`, zero regex, Clojent portfolio `94%` / `09076835fcbb`) |
| **S2** | `aethel.world` (`odoyle-rules` + event log) | Preplanned |
| **S3** | `aethel.simula` (5-axis taxonomy + Double-Critic) | Preplanned |
| **S4** | `aethel.dream` (5-beat fever-dream genesis) | Preplanned |
| **S5** | `aethel.prompts`, `aethel.codeact`, `aethel.llm` | Preplanned |
| **S6** | `aethel.playtest` (REPL + combinatorial/adversarial fuzzer) | Preplanned |

## Running Tests

```bash
clojure -M:test
```
