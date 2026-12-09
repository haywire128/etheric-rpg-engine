(ns session-driver
  "Turn-by-turn resumable headless driver for contiguous N-turn live playtests
  against DeepSeek-V4.1-Flash-1017 (deepseek-flash). Saves pure EDN snapshots
  between turns and writes a complete human-reviewable Markdown transcript dump."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as string]
            [aethel.contracts :as contracts]
            [aethel.odoyle :as odoyle]
            [aethel.runtime :as runtime]))

(defn- fmt-clock
  [clk]
  (if clk
    (format "Year %d · %s · Day %d · %02d:%02d (%s) [epoch=%d]"
            (:year clk)
            (string/capitalize (name (:season clk)))
            (:day-of-year clk)
            (quot (:day-min clk) 60)
            (mod (:day-min clk) 60)
            (name (:time-of-day clk))
            (:epoch-min clk))
    "Fever Dream (pre-waking)"))

(defn- append-md!
  [md-path text]
  (spit md-path text :append true))

(defn- render-turn-md
  [turn-num player-input res sess]
  (let [insp (runtime/inspect-session sess)
        ch-a (:channel-a res)
        ch-b (:channel-b res)
        last-evt (last (:session/event-log sess))
        w (:session/world sess)
        od (:session/odoyle sess)
        scene (when (and w od) (odoyle/project-scene-via-odoyle od w))
        sb (StringBuilder.)]
    (.append sb (str "\n---\n\n## Turn " turn-num " (" (name (:session/phase sess)) ")\n\n"))
    (.append sb (str "**Clock:** " (fmt-clock (:clock insp)) "  \n"))
    (when (:location insp)
      (.append sb (str "**Location:** `" (:location insp) "` (`"
                       (get-in w [:facts (:location insp) :entity/descriptor]) "`)  \n")))
    (when w
      (.append sb (str "**Player State:** posture=`"
                       (get-in w [:facts :player :player/posture])
                       "` · bodily=`"
                       (get-in w [:facts :player :player/bodily-state])
                       "` · amnesia-locked=`"
                       (get-in w [:facts :player :player/amnesia-locked?])
                       "` · focus=`"
                       (or (get-in w [:facts :player :player/foreground-focus]) :none)
                       "`  \n")))
    (.append sb (str "\n### Player Input\n> " player-input "\n\n"))
    (.append sb (str "### Channel A — Diegetic Narrative\n\n" ch-a "\n\n"))
    (.append sb "<details>\n<summary>Channel B — [DEV TRACE] & O'Doyle RETE Snapshot</summary>\n\n```clojure\n")
    (.append sb (with-out-str
                  (pprint/pprint
                    {:turn turn-num
                     :phase (:session/phase sess)
                     :dream-scene (:dream-scene ch-b)
                     :dream-pacing (:dream-pacing ch-b)
                     :dream-thread (:dream-thread ch-b)
                     :dream-recorded (:recorded ch-b)
                     :dream-remaining (:remaining ch-b)
                     :attempts (:attempts ch-b)
                     :rollbacks (:rollbacks ch-b)
                     :rollback-reasons (:rollback-reasons ch-b)
                     :dt-minutes (:dt-minutes ch-b)
                     :fired (:fired ch-b)
                     :director-code (:director-code last-evt)
                     :stakes (:stakes ch-b)
                     :transition-violations (:transition-violations ch-b)
                     :entailment-check (:entailment-check ch-b)
                     :lazy-catchup (:lazy-catchup ch-b)
                     :critic (:critic ch-b)
                     :active-effects (:active-effects ch-b)
                     :known-names (get-in insp [:odoyle :known-names])
                     :present-projected (mapv #(select-keys % [:id :display :known-name]) (:present scene))
                     :active-companions (get-in insp [:odoyle :active-companions])
                     :active-arcs (get-in insp [:odoyle :active-arcs])
                     :dormant-arcs (get-in insp [:odoyle :dormant-arcs])
                     :held-items (:held-items insp)
                     :open-commitments (:open-commitments insp)
                     :due-commitments (get-in insp [:odoyle :due-commitments])
                     :stale-locales (get-in insp [:odoyle :stale-locales])
                     :known-locales (:known-locales insp)
                     :context-fact-count (:context-fact-count ch-b)
                     :recent-beats (:recent-beats scene)
                     :avoid-echoes (:avoid-echoes scene)
                     :cost-usd (:cost ch-b)
                     :cumulative-stats (:session/stats sess)})))
    (.append sb "```\n</details>\n")
    (str sb)))

(defn- cmd-open!
  [sess-path md-path seed-str]
  (let [seed (Long/parseLong (or seed-str "2026"))
        s0 (runtime/new-session {:world-seed seed
                                 :critic-enabled? true
                                 :max-retries 3
                                 :deepseek-opts {:model "deepseek-flash"
                                                 :timeout-ms 90000}})
        res (runtime/open-session! s0)]
    (when-not (:ok? res)
      (println "OPEN FAILED:" (:error res) (:errors res))
      (System/exit 1))
    (let [s1 (:session res)]
      (runtime/save-session-edn! sess-path s1)
      (spit md-path
            (str "# Aethel RPG Engine v2 — Contiguous 20-Turn Live Playtest Transcript\n\n"
                 "- **Model:** DeepSeek-V4.1-Flash-1017 (`deepseek-flash`)\n"
                 "- **World Seed:** `" seed "`\n"
                 "- **Engine Commit / Runtime:** Authentic `odoyle-rules` 1.3.1 RETE + Allowlisted `babashka/sci` 16-fn CodeAct + Zero-Regex EDN + Semantic Critic\n\n"
                 "---\n\n## Opening Beat 1 (Fever Dream)\n\n"
                 "### Channel A — Diegetic Narrative\n\n"
                 (:channel-a res) "\n\n"
                 "```clojure\n" (pr-str (:channel-b res)) "\n```\n"))
      (println "=== OPENED SESSION (seed=" seed ") ===")
      (println (:channel-a res))
      (println "\n[TRACE]" (pr-str (:channel-b res))))))

(defn- cmd-step!
  [sess-path md-path player-input]
  (let [s0 (runtime/load-session-edn sess-path {:deepseek-opts {:model "deepseek-flash"
                                                                :timeout-ms 90000}})
        res (runtime/step-turn! s0 player-input)]
    (when-not (:ok? res)
      (println "=== TURN FAILED / ROLLED BACK ===")
      (println "ERROR:" (:error res))
      (println "VIOLATIONS:" (pr-str (:violations res)))
      (System/exit 2))
    (let [s1 (:session res)
          turn-num (:session/turn s1)
          md-block (render-turn-md turn-num player-input res s1)]
      (runtime/save-session-edn! sess-path s1)
      (append-md! md-path md-block)
      (println (str "=== TURN " turn-num " (" (name (:session/phase s1)) ") ==="))
      (println (:channel-a res))
      (println "\n[DEV TRACE]")
      (let [insp (runtime/inspect-session s1)
            ch-b (:channel-b res)
            w (:session/world s1)
            od (:session/odoyle s1)
            scene (when (and w od) (odoyle/project-scene-via-odoyle od w))
            last-evt (last (:session/event-log s1))]
        (pprint/pprint
          {:turn turn-num
           :phase (:session/phase s1)
           :dream-beat (:dream-beat insp)
           :dream-scene (:dream-scene ch-b)
           :dream-pacing (:dream-pacing ch-b)
           :dream-thread (:dream-thread ch-b)
           :dream-recorded (:recorded ch-b)
           :dream-remaining (:remaining ch-b)
           :clock (fmt-clock (:clock insp))
           :location (:location insp)
           :posture (when w (get-in w [:facts :player :player/posture]))
           :bodily (when w (get-in w [:facts :player :player/bodily-state]))
           :amnesia-locked? (when w (get-in w [:facts :player :player/amnesia-locked?]))
           :attempts (:attempts ch-b)
           :rollbacks (:rollbacks ch-b)
           :rollback-reasons (:rollback-reasons ch-b)
           :dt-minutes (:dt-minutes ch-b)
           :fired (:fired ch-b)
           :director-code (:director-code last-evt)
           :stakes-band (get-in ch-b [:stakes :outcome-band])
           :stakes-dice (get-in ch-b [:stakes :dice])
           :transition-violations (:transition-violations ch-b)
           :entailment-check (:entailment-check ch-b)
           :critic (:critic ch-b)
           :known-names (get-in insp [:odoyle :known-names])
           :present (mapv #(select-keys % [:id :display :known-name]) (:present scene))
           :companions (get-in insp [:odoyle :active-companions])
           :held-items (:held-items insp)
           :open-commitments (:open-commitments insp)
           :due-commitments (get-in insp [:odoyle :due-commitments])
           :stale-locales (get-in insp [:odoyle :stale-locales])
           :known-locales (keys (:known-locales insp))
           :active-effects (:active-effects ch-b)
           :lazy-catchup (when-let [lc (:lazy-catchup ch-b)] (select-keys lc [:needed? :elapsed-band :delta-min]))
           :dormant-arcs (get-in insp [:odoyle :dormant-arcs])
           :context-facts (:context-fact-count ch-b)
           :recent-beats-count (count (:recent-beats scene))
           :stats (:session/stats s1)})))))

(defn -main
  [cmd & args]
  (case cmd
    "open" (let [[sess-path md-path seed] args]
             (cmd-open! sess-path md-path seed))
    "step" (let [[sess-path md-path & input-parts] args]
             (cmd-step! sess-path md-path (string/join " " input-parts)))
    (do
      (println "Usage: open <sess.edn> <transcript.md> [seed] | step <sess.edn> <transcript.md> <player-input>")
      (System/exit 1))))
