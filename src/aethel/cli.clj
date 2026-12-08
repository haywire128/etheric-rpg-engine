(ns aethel.cli
  "Headless interactive developer playtest REPL for Aethel RPG Engine v2.
  Renders Channel A (pure diegetic 2nd-person prose) with toggleable Channel B
  ([DEV TRACE] showing O'Doyle RETE state, Fortune & Folly stakes, fired effects,
  clock/scale, and invariant status). Zero regexes."
  (:require [clojure.pprint :as pprint]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [aethel.playtest :as playtest]
            [aethel.runtime :as runtime])
  (:gen-class))

(s/fdef parse-cli-args
  :args (s/cat :args (s/nilable (s/coll-of string?)))
  :ret map?)
(defn ^:pure parse-cli-args
  "Parses CLI flags (--seed N, --trace, --no-critic, --model M) without regex."
  [args]
  (loop [xs (vec (or args []))
         opts {:world-seed 42
               :trace? false
               :critic-enabled? true
               :model "deepseek-flash"}]
    (if (empty? xs)
      opts
      (let [head (first xs)
            nxt (second xs)]
        (cond
          (and (= "--seed" head) (string? nxt))
          (recur (subvec xs 2)
                 (assoc opts :world-seed (try (Long/parseLong nxt) (catch Exception _ 42))))

          (= "--trace" head)
          (recur (subvec xs 1) (assoc opts :trace? true))

          (= "--no-critic" head)
          (recur (subvec xs 1) (assoc opts :critic-enabled? false))

          (and (= "--model" head) (string? nxt))
          (recur (subvec xs 2) (assoc opts :model nxt))

          :else
          (recur (subvec xs 1) opts))))))

(s/fdef render-turn-block
  :args (s/cat :turn-res map? :trace? boolean?)
  :ret string?)
(defn ^:pure render-turn-block
  "Formats a runtime turn result into Channel A prose plus optional Channel B trace."
  [turn-res trace?]
  (let [ch-a (or (:channel-a turn-res) "")
        ch-b (or (:channel-b turn-res) {})]
    (if-not trace?
      (str "\n" ch-a "\n")
      (str "\n" ch-a "\n\n[DEV TRACE]\n"
           (with-out-str (pprint/pprint ch-b))))))

(s/fdef -main
  :args (s/cat :args (s/* string?))
  :ret nil?)
(defn -main
  "Starts an interactive headless turn-by-turn playtest session over stdin/stdout.
  Commands: :trace (toggle Channel B), :inspect (print O'Doyle/ECS state), :quit."
  [& args]
  (let [opts (parse-cli-args args)
        s0 (runtime/new-session {:world-seed (:world-seed opts)
                                 :critic-enabled? (:critic-enabled? opts)
                                 :deepseek-opts {:model (:model opts)}})
        open-res (runtime/open-session! s0)]
    (println "=== Aethel RPG Engine v2 — Headless Playtest REPL ===")
    (println "Commands: :trace (toggle dev trace) | :inspect (ECS/O'Doyle) | :quit")
    (if-not (:ok? open-res)
      (do
        (println "Failed to open session:" (:error open-res) (:errors open-res))
        (System/exit 1))
      (do
        (println (render-turn-block open-res (:trace? opts)))
        (loop [sess (:session open-res)
               trace? (:trace? opts)]
          (print "\n> ")
          (flush)
          (when-let [line (read-line)]
            (let [trimmed (string/trim line)]
              (cond
                (string/blank? trimmed)
                (recur sess trace?)

                (contains? #{":quit" ":exit" "/quit"} trimmed)
                (do
                  (println "Session ended. Stats:" (:session/stats sess))
                  nil)

                (= ":trace" trimmed)
                (let [nt (not trace?)]
                  (println (str "Channel B [DEV TRACE] is now " (if nt "ON" "OFF")))
                  (recur sess nt))

                (= ":inspect" trimmed)
                (do
                  (pprint/pprint (runtime/inspect-session sess))
                  (recur sess trace?))

                :else
                (let [res (runtime/step-turn! sess trimmed)]
                  (if (:ok? res)
                    (do
                      (println (render-turn-block res trace?))
                      (recur (:session res) trace?))
                    (do
                      (println "[TURN ROLLED BACK]" (:error res) (:violations res))
                      (recur sess trace?))))))))))))
