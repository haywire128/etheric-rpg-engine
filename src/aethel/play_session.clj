(ns aethel.play-session
  "Stateful, turn-by-turn human/interactive CLI for Aethel RPG Engine v2.
  Strictly isolates stdout to Channel A diegetic prose so a human or live bot
  player experiences the game with zero mechanics or Channel B telemetry, while
  silently persisting session state (.edn) and a complete unabridged Channel A +
  Channel B [DEV TRACE] review dump (.md) on disk."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [aethel.deepseek :as deepseek]
            [aethel.odoyle :as odoyle]
            [aethel.runtime :as runtime]))

;; ---------------------------------------------------------------------------
;; Specs
;; ---------------------------------------------------------------------------

(s/def ::non-blank-str (s/and string? #(not (string/blank? %))))
(s/def ::session-name ::non-blank-str)
(s/def ::dir ::non-blank-str)
(s/def ::seed integer?)

;; ---------------------------------------------------------------------------
;; Pure Formatting & Path Helpers (Zero Regex)
;; ---------------------------------------------------------------------------

(s/fdef safe-session-slug
  :args (s/cat :raw string?)
  :ret ::non-blank-str)
(defn ^:pure safe-session-slug
  "Sanitizes a session name into a safe filename slug using pure character
  filtering (zero regexes)."
  [raw]
  (let [cleaned (->> (string/lower-case (string/trim (or raw "")))
                     (map (fn [ch]
                            (if (or (and (>= (int ch) (int \a)) (<= (int ch) (int \z)))
                                    (and (>= (int ch) (int \0)) (<= (int ch) (int \9)))
                                    (= ch \-)
                                    (= ch \_))
                              ch
                              \-)))
                     (apply str))]
    (if (string/blank? cleaned) "session" cleaned)))

(s/fdef session-paths
  :args (s/cat :dir ::dir :session-name ::session-name)
  :ret map?)
(defn ^:pure session-paths
  "Returns canonical {:edn-path :md-path :slug} paths for a play session."
  [dir session-name]
  (let [slug (safe-session-slug session-name)
        base (str dir "/" slug)]
    {:slug slug
     :edn-path (str base ".edn")
     :md-path (str base ".md")}))

(s/fdef format-clock
  :args (s/cat :clock (s/nilable map?))
  :ret string?)
(defn ^:pure format-clock
  "Formats an Aethel clock map cleanly for Channel B audit dumps."
  [clock]
  (if (and (map? clock) (integer? (:day-min clock)))
    (format "Year %d · %s · Day %d · %02d:%02d (%s) [epoch=%d]"
            (long (or (:year clock) 1))
            (string/capitalize (name (or (:season clock) :spring)))
            (long (or (:day-of-year clock) 1))
            (quot (long (:day-min clock)) 60)
            (mod (long (:day-min clock)) 60)
            (name (or (:time-of-day clock) :morning))
            (long (or (:epoch-min clock) 0)))
    "Surreal Dream (pre-waking)"))

(s/fdef compact-channel-b
  :args (s/cat :sess map? :ch-b map?)
  :ret map?)
(defn ^:pure compact-channel-b
  "Builds a concise, complete Channel B [DEV TRACE] & O'Doyle RETE snapshot
  from the live session and turn trace for the silent audit dump."
  [sess ch-b]
  (let [insp (runtime/inspect-session sess)
        od (:odoyle insp)
        w (:session/world sess)
        od-sess (:session/odoyle sess)
        proj (when (and w od-sess) (odoyle/project-scene-via-odoyle od-sess w))
        last-evt (last (:session/event-log sess))
        stakes (:stakes ch-b)]
    {:turn (:turn ch-b)
     :phase (:phase ch-b)
     :attempts (:attempts ch-b)
     :rollbacks (:rollbacks ch-b)
     :rollback-reasons (:rollback-reasons ch-b)
     :critic (:critic ch-b)
     :dream-scene (:dream-scene ch-b)
     :dream-pacing (:dream-pacing ch-b)
     :dream-outcome (or (:dream-outcome ch-b) (get-in sess [:session/dream :dream/outcome]))
     :resolution-manner (or (:resolution-manner ch-b) (get-in sess [:session/dream :dream/resolution-manner]))
     :facet-states (or (:facet-states ch-b) (get-in sess [:session/dream :dream/facet-states]))
     :dream-recorded (:recorded ch-b)
     :dream-remaining (:remaining ch-b)
     :clock (format-clock (:clock insp))
     :location (:location insp)
     :posture (when w (get-in w [:facts :player :player/posture]))
     :bodily (when w (get-in w [:facts :player :player/bodily-state]))
     :age-years (when w (get-in w [:facts :player :entity/age-years]))
     :age-band (when w (get-in w [:facts :player :player/age-band]))
     :wealth (when w (get-in w [:facts :player :ledger/wealth]))
     :wealth-tier (when w (get-in w [:facts :player :ledger/wealth-tier]))
     :player-mastery (when w (get-in w [:facts :player :player/mastery]))
     :active-exchange (when w (get-in w [:facts :world/exchange :exchange/active]))
     :active-effects (:active-effects ch-b)
     :active-effect-cues (if (contains? ch-b :active-effect-cues)
                           (:active-effect-cues ch-b)
                           (:active-effect-cues proj))
     :amnesia-locked? (when w (get-in w [:facts :player :player/amnesia-locked?]))
     :fever-discovered? (when w (get-in w [:facts :player :dream/fever-discovered?]))
     :beat-fever-unlocked? (:beat-fever-unlocked? od)
     :fever-beat-conviction (:fever-beat-conviction proj)
     :held-items (:held-items insp)
     :present (:present proj)
     :known-names (:known-names od)
     :companions (:active-companions od)
     :dormant-arcs (:dormant-arcs od)
     :open-commitments (:open-commitments insp)
     :due-commitments (:due-commitments od)
     :stale-locales (:stale-locales od)
     :lazy-catchup (:lazy-catchup ch-b)
     :entailment-check (:entailment-check ch-b)
     :stakes-band (:outcome-band stakes)
     :stakes-dice (:dice stakes)
     :dt-minutes (:dt-minutes ch-b)
     :fired (:fired ch-b)
     :director-code (:director-code last-evt)
     :known-locales (when-let [kl (:known-locales insp)] (vec (keys kl)))
     :stats (:session/stats sess)}))

(s/fdef format-turn-markdown
  :args (s/cat :heading string? :player-input (s/nilable string?) :ch-a string? :trace map?)
  :ret string?)
(defn ^:pure format-turn-markdown
  "Formats one turn block with Player Input, Channel A narrative, and collapsed
  Channel B [DEV TRACE] for the unabridged playtest markdown dump."
  [heading player-input ch-a trace]
  (str "\n---\n\n## " heading "\n\n"
       (when (and (string? player-input) (not (string/blank? player-input)))
         (str "### Player Input\n> " player-input "\n\n"))
       "### Channel A — Diegetic Narrative\n\n"
       ch-a "\n\n"
       "<details>\n<summary>Channel B — [DEV TRACE] & O'Doyle RETE Snapshot</summary>\n\n```clojure\n"
       (with-out-str (pp/pprint trace))
       "```\n</details>\n"))

(s/fdef build-audit-summary
  :args (s/cat :saved map?)
  :ret map?)
(defn ^:pure build-audit-summary
  "Builds an objective developer audit summary from a saved session checkpoint."
  [saved]
  (let [sess-data (:session saved)
        w (:session/world sess-data)
        pf (when w (get-in w [:facts :player]))
        od (when w (odoyle/query-engine-state (odoyle/world->session w) w))]
    {:session-name (:session-name saved)
     :seed (:seed saved)
     :turns (long (or (:session/turn sess-data) 0))
     :phase (:session/phase sess-data)
     :dream-turns (long (or (:dream-turns saved) 0))
     :woke-on-turn (:woke-turn saved)
     :dream-outcome (or (:dream/outcome pf) (get-in sess-data [:session/dream :dream/outcome]))
     :resolution-manner (or (:dream/resolution-manner pf)
                            (get-in sess-data [:session/dream :dream/resolution-manner]))
     :fever-discovered? (boolean (:dream/fever-discovered? pf))
     :beat-fever-unlocked? (boolean (:beat-fever-unlocked? od))
     :player-name (:identity/name pf)
     :player-pronouns (:identity/pronouns pf)
     :player-age-years (:entity/age-years pf)
     :player-age-band (:player/age-band pf)
     :player-wealth (:ledger/wealth pf)
     :player-wealth-tier (:ledger/wealth-tier pf)
     :player-station (:player/station pf)
     :player-background (:player/background pf)
     :player-aptitudes (:player/aptitudes pf)
     :player-mastery (:player/mastery pf)
     :player-boons (when w (:boons (runtime/player-profile-summary w)))
     :registered-effects (:registered-effects od)
     :known-names (:known-names od)
     :companions (:active-companions od)
     :dormant-arcs (:dormant-arcs od)
     :known-locales (when w (vec (keys (runtime/known-locales-map w))))
     :rollback-log (vec (or (:rollback-log saved) []))
     :engine-stats (:session/stats sess-data)
     :md-path (:md-path saved)}))

;; ---------------------------------------------------------------------------
;; Stateful Disk Session Operations
;; ---------------------------------------------------------------------------

(s/fdef ensure-parent-dir!
  :args (s/cat :path string?)
  :ret any?)
(defn- ensure-parent-dir!
  "Ensures parent directories exist for path."
  [path]
  (when-let [parent (.getParentFile (io/file path))]
    (.mkdirs parent)))

(s/fdef default-llm-client
  :args (s/cat :opts (s/? (s/nilable map?)))
  :ret any?)
(defn- default-llm-client
  "Returns either an injected :llm-client or a live OpenAI-compatible client
  (DeepSeek deepseek-flash by default, or OpenRouter / custom endpoint via opts or env)."
  ([] (default-llm-client nil))
  ([opts]
   (or (:llm-client opts)
       (let [client-opts (cond-> {}
                           (:endpoint opts) (assoc :endpoint (:endpoint opts))
                           (:model opts) (assoc :model (:model opts)))]
         (runtime/make-deepseek-client client-opts)))))

(s/fdef start-session!
  :args (s/cat :opts map?)
  :ret map?)
(defn start-session!
  "Starts a brand-new interactive play session, writes initial .edn state and
  .md audit dump, and returns {:ok? true :turn 0 :channel-a ... :paths ...}.
  Refuses to overwrite an existing session unless :force? true is passed."
  [{:keys [dir session-name seed llm-client critic-enabled? force? endpoint model]
    :or {dir "playtests" critic-enabled? true force? false}}]
  (let [actual-seed (long (or seed (mod (System/currentTimeMillis) 100000)))
        paths (session-paths dir session-name)
        edn-file (io/file (:edn-path paths))]
    (if (and (.exists edn-file) (not (true? force?)))
      {:ok? false
       :error :session-already-exists
       :detail (str "Session '" (:slug paths) "' already exists at " (:edn-path paths)
                    " — choose a fresh session name or pass --force to overwrite.")}
      (let [client (default-llm-client {:llm-client llm-client :endpoint endpoint :model model})
            eff-model (or model (System/getenv "AETHEL_LLM_MODEL")
                          (cond
                            (and (nil? (System/getenv "DEEPSEEK_API_KEY"))
                                 (nil? (System/getenv "OPENROUTER_API_KEY"))
                                 (or (some? (System/getenv "GEMINI_API_KEY"))
                                     (some? (System/getenv "GOOGLE_API_KEY"))))
                            deepseek/gemini-default-model
                            (and (nil? (System/getenv "DEEPSEEK_API_KEY"))
                                 (some? (System/getenv "OPENROUTER_API_KEY")))
                            deepseek/openrouter-free-model
                            :else deepseek/default-model))
            s0 (runtime/new-session {:world-seed actual-seed
                                     :llm-client client
                                     :critic-enabled? critic-enabled?})
            open-res (runtime/open-session! s0)]
        (if-not (:ok? open-res)
          {:ok? false :error (:error open-res) :errors (:errors open-res)}
          (let [open-prose (:channel-a open-res)
                open-b (:channel-b open-res)
                header (str "# Aethel RPG Engine v2 — Interactive Live Playtest (`" (:slug paths) "`)\n\n"
                            "- **Model:** `" eff-model "`\n"
                            "- **World Seed:** `" actual-seed "`\n"
                            "- **Mode:** Live Human / Interactive Turn-by-Turn (Channel A only on screen; Channel B logged silently)\n")
                saved {:session-name (:slug paths)
                       :seed actual-seed
                       :md-path (:md-path paths)
                       :session (runtime/session->edn-data (:session open-res))
                       :channel-a-log [{:turn 0 :phase :fever-dream :prose open-prose}]
                       :dream-turns 0
                       :woke-turn nil
                       :rollback-log []}]
            (ensure-parent-dir! (:edn-path paths))
            (spit (:md-path paths)
                  (str header (format-turn-markdown "Opening (Turn 0)" nil open-prose open-b)))
            (spit (:edn-path paths) (pr-str saved))
            {:ok? true
             :turn 0
             :channel-a open-prose
             :paths paths
             :seed actual-seed}))))))

(s/fdef step-session!
  :args (s/cat :opts map?)
  :ret map?)
(defn step-session!
  "Loads an existing session from disk, executes ONE live turn for player-input,
  updates .edn state and appends full Channel A + Channel B trace to .md, and
  returns {:ok? true :turn N :channel-a ... :paths ...}."
  [{:keys [dir session-name player-input llm-client critic-enabled? endpoint model]
    :or {dir "playtests" critic-enabled? true}}]
  (let [paths (session-paths dir session-name)
        edn-file (io/file (:edn-path paths))]
    (cond
      (not (.exists edn-file))
      {:ok? false :error :session-not-found :detail (str "No session found at " (:edn-path paths))}

      (string/blank? (or player-input ""))
      {:ok? false :error :blank-input :detail "Player input cannot be blank."}

      :else
      (let [saved (edn/read-string (slurp edn-file))
            client (default-llm-client {:llm-client llm-client :endpoint endpoint :model model})
            sess (runtime/edn-data->session (:session saved)
                                            {:llm-client client
                                             :critic-enabled? critic-enabled?})
            res (runtime/step-turn! sess (string/trim player-input))]
        (if-not (:ok? res)
          {:ok? false :error (:error res) :violations (:violations res)}
          (let [next-sess (:session res)
                ch-a (:channel-a res)
                ch-b (:channel-b res)
                turn (long (:session/turn next-sess))
                phase (:phase ch-b)
                woke-now? (true? (:woke-up? ch-b))
                trace (compact-channel-b next-sess ch-b)
                heading (str "Turn " turn " (" (name phase) (when woke-now? " — WOKE UP") ")")
                turn-rb (long (or (:rollbacks ch-b) 0))
                next-log (conj (vec (:channel-a-log saved))
                               {:turn turn
                                :phase phase
                                :input (string/trim player-input)
                                :prose ch-a})
                next-dt (if (= phase :fever-dream)
                          (inc (long (or (:dream-turns saved) 0)))
                          (long (or (:dream-turns saved) 0)))
                next-wt (or (:woke-turn saved) (when woke-now? turn))
                next-rbl (cond-> (vec (or (:rollback-log saved) []))
                           (pos? turn-rb)
                           (conj {:turn turn :rollbacks turn-rb :reasons (:rollback-reasons ch-b)}))
                next-saved (assoc saved
                                  :session (runtime/session->edn-data next-sess)
                                  :channel-a-log next-log
                                  :dream-turns next-dt
                                  :woke-turn next-wt
                                  :rollback-log next-rbl)]
            (spit (:md-path paths)
                  (format-turn-markdown heading (string/trim player-input) ch-a trace)
                  :append true)
            (spit (:edn-path paths) (pr-str next-saved))
            {:ok? true
             :turn turn
             :channel-a ch-a
             :paths paths}))))))

(s/fdef read-player-transcript
  :args (s/cat :dir ::dir :session-name ::session-name)
  :ret map?)
(defn read-player-transcript
  "Reads strictly the Channel A player-visible transcript (zero Channel B data)."
  [dir session-name]
  (let [paths (session-paths dir session-name)
        edn-file (io/file (:edn-path paths))]
    (if-not (.exists edn-file)
      {:ok? false :error :session-not-found :detail (str "No session found at " (:edn-path paths))}
      (let [saved (edn/read-string (slurp edn-file))]
        {:ok? true
         :session-name (:slug paths)
         :entries (vec (:channel-a-log saved))}))))

(s/fdef read-audit-summary
  :args (s/cat :dir ::dir :session-name ::session-name)
  :ret map?)
(defn read-audit-summary
  "Reads the developer/reviewer Channel B audit summary for a session."
  [dir session-name]
  (let [paths (session-paths dir session-name)
        edn-file (io/file (:edn-path paths))]
    (if-not (.exists edn-file)
      {:ok? false :error :session-not-found :detail (str "No session found at " (:edn-path paths))}
      (let [saved (edn/read-string (slurp edn-file))]
        {:ok? true
         :summary (build-audit-summary saved)}))))

;; ---------------------------------------------------------------------------
;; CLI Entry Point (`clojure -M:play`)
;; ---------------------------------------------------------------------------

(s/fdef parse-cli-args
  :args (s/cat :args (s/coll-of string?) :default-dir (s/? ::dir))
  :ret map?)
(defn ^:pure parse-cli-args
  "Purely parses CLI arguments supporting optional `--dir <path>`, `--force`,
  `--endpoint <url>`, `--model <id>`, and `--openrouter-free` flags."
  ([args] (parse-cli-args args "playtests"))
  ([args default-dir]
   (loop [xs (vec args)
          dir default-dir
          force? false
          endpoint nil
          model nil
          rest-args []]
     (if (empty? xs)
       (cond-> {:dir dir :cmd (first rest-args) :rest (vec (next rest-args))}
         force? (assoc :force? true)
         endpoint (assoc :endpoint endpoint)
         model (assoc :model model))
       (let [head (first xs)]
         (cond
           (and (= head "--dir") (second xs))
           (recur (subvec xs 2) (second xs) force? endpoint model rest-args)

           (= head "--force")
           (recur (subvec xs 1) dir true endpoint model rest-args)

           (and (= head "--endpoint") (second xs))
           (recur (subvec xs 2) dir force? (second xs) model rest-args)

           (and (= head "--model") (second xs))
           (recur (subvec xs 2) dir force? endpoint (second xs) rest-args)

           (= head "--openrouter-free")
           (recur (subvec xs 1) dir force? deepseek/openrouter-endpoint deepseek/openrouter-free-model rest-args)

           (= head "--gemini")
           (recur (subvec xs 1) dir force? deepseek/gemini-endpoint (or model deepseek/gemini-default-model) rest-args)

           :else
           (recur (subvec xs 1) dir force? endpoint model (conj rest-args head))))))))

(s/fdef print-usage
  :args (s/cat)
  :ret nil?)
(defn- print-usage
  "Prints concise CLI usage for `clojure -M:play`."
  []
  (println "Usage:")
  (println "  clojure -M:play [--openrouter-free|--endpoint URL --model ID] [--force] new <session-name> [seed]")
  (println "  clojure -M:play [--openrouter-free|--endpoint URL --model ID] step <session-name> <player input>")
  (println "  clojure -M:play transcript <session-name>           Review your Channel A story transcript")
  (println "  clojure -M:play audit <session-name>                Developer audit summary & .md dump path")
  nil)

(s/fdef -main
  :args (s/cat :args (s/* string?))
  :ret nil?)
(defn -main
  "Interactive turn-by-turn CLI entry point for Aethel RPG Engine v2."
  [& args]
  (let [env-dir (or (System/getenv "AETHEL_PLAYTEST_DIR") "playtests")
        {:keys [dir cmd rest force? endpoint model]} (parse-cli-args (vec args) env-dir)]
    (case cmd
      "new"
      (let [sname (first rest)
            seed-arg (second rest)
            seed (when (and (string? seed-arg) (not (string/blank? seed-arg)))
                   (Long/parseLong seed-arg))]
        (if (string/blank? (or sname ""))
          (do (print-usage) (System/exit 1))
          (let [res (start-session! {:dir dir :session-name sname :seed seed
                                     :force? (boolean force?) :endpoint endpoint :model model})]
            (if (:ok? res)
              (do (println (:channel-a res))
                  (System/exit 0))
              (do (binding [*out* *err*]
                    (println "ERROR starting session:" (pr-str res)))
                  (System/exit 1))))))

      "step"
      (let [sname (first rest)
            raw-tail (vec (next rest))
            player-input (cond
                           (or (empty? raw-tail) (= ["--stdin"] raw-tail))
                           (string/trim (slurp *in*))
                           :else
                           (string/join " " raw-tail))]
        (if (or (string/blank? (or sname "")) (string/blank? player-input))
          (do (print-usage) (System/exit 1))
          (let [res (step-session! {:dir dir :session-name sname :player-input player-input
                                    :endpoint endpoint :model model})]
            (if (:ok? res)
              (do (println (:channel-a res))
                  (System/exit 0))
              (do (binding [*out* *err*]
                    (println "ERROR stepping turn:" (pr-str res)))
                  (System/exit 1))))))

      "transcript"
      (let [sname (first rest)]
        (if (string/blank? (or sname ""))
          (do (print-usage) (System/exit 1))
          (let [res (read-player-transcript dir sname)]
            (if (:ok? res)
              (do
                (doseq [{:keys [turn input prose]} (:entries res)]
                  (println (str "\n--- Turn " turn " ---"))
                  (when input (println (str "> " input "\n")))
                  (println prose))
                (System/exit 0))
              (do (binding [*out* *err*]
                    (println "ERROR:" (:detail res)))
                  (System/exit 1))))))

      "audit"
      (let [sname (first rest)]
        (if (string/blank? (or sname ""))
          (do (print-usage) (System/exit 1))
          (let [res (read-audit-summary dir sname)]
            (if (:ok? res)
              (do (pp/pprint (:summary res))
                  (System/exit 0))
              (do (binding [*out* *err*]
                    (println "ERROR:" (:detail res)))
                  (System/exit 1))))))

      (do (print-usage) (System/exit 1)))))
