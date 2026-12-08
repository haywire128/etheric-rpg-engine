(ns live-playtest
  "Live DeepSeek-V4.1-Flash-1017 (deepseek-flash) multi-scenario headless playtest
  runner exercising diverse fever-dream seeds, open-world agency, Simula JIT
  materialization, O'Doyle RETE sync, Babashka SCI CodeAct, and Semantic Critic."
  (:require [clojure.pprint :as pprint]
            [clojure.set :as cset]
            [clojure.string :as string]
            [aethel.contracts :as contracts]
            [aethel.odoyle :as odoyle]
            [aethel.runtime :as runtime]
            [aethel.world :as world]))

(defn- run-scripted-scenario
  "Runs a complete live DeepSeek scenario from Beat-1 opening through all scripted
  player turns, auditing invariants on every turn and capturing full transcripts."
  [{:keys [id title seed turns post-wake-setup assertions critic-enabled?]
    :or {critic-enabled? true}}]
  (println (str "\n================================================================"))
  (println (str "SCENARIO: " id " — " title " (seed=" seed ")"))
  (println (str "================================================================"))
  (let [s0 (runtime/new-session {:world-seed seed
                                 :critic-enabled? critic-enabled?
                                 :max-retries 3
                                 :deepseek-opts {:model "deepseek-flash"
                                                 :timeout-ms 90000}})
        open-res (runtime/open-session! s0)]
    (if-not (:ok? open-res)
      {:id id :ok? false :stage :open :error (:error open-res) :detail (:errors open-res)}
      (do
        (println "\n[OPENING BEAT 1]")
        (println (:channel-a open-res))
        (loop [sess (:session open-res)
               remaining turns
               idx 1
               setup-applied? false
               transcript [{:turn 0 :phase :opening :prose (:channel-a open-res) :trace (:channel-b open-res)}]
               failures []]
          (if (empty? remaining)
            (let [insp (runtime/inspect-session sess)
                  extra-checks (when assertions (assertions sess transcript insp))
                  all-failures (vec (concat failures (remove :ok? extra-checks)))
                  ok? (empty? all-failures)]
              (println (str "\n--- SCENARIO " id " RESULT: " (if ok? "PASS" "FAIL")
                            " | turns=" (:session/turn sess)
                            " | rollbacks=" (get-in sess [:session/stats :rollbacks])
                            " | cost=$" (format "%.4f" (double (get-in sess [:session/stats :llm-cost]))) " ---"))
              (when (seq all-failures)
                (println "FAILURES:")
                (pprint/pprint all-failures))
              {:id id
               :title title
               :ok? ok?
               :turns (:session/turn sess)
               :stats (:session/stats sess)
               :inspect insp
               :transcript transcript
               :failures all-failures})
            (let [input (first remaining)
                  _ (println (str "\n[PLAYER TURN " idx "]> " input))
                  res (runtime/step-turn! sess input)]
              (if-not (:ok? res)
                (do
                  (println "[TURN FAILED]" (:error res) (:violations res))
                  (recur sess (rest remaining) (inc idx) setup-applied?
                         (conj transcript {:turn idx :input input :ok? false :error (:error res) :violations (:violations res)})
                         (conj failures {:turn idx :kind :turn-failed :error (:error res) :violations (:violations res)})))
                (let [s-next (:session res)
                      _ (println (str "[NARRATIVE (" (name (:session/phase s-next)) ")]"))
                      _ (println (:channel-a res))
                      _ (println "[TRACE SUMMARY]"
                                 (select-keys (:channel-b res)
                                              [:phase :turn :beat :woke-up? :attempts :rollbacks
                                               :dt-minutes :fired :active-effects :context-fact-count
                                               :entailment-check :critic]))
                      ;; Optional post-wake setup hook (e.g. granting conditional hallowed blade)
                      s-post (if (and post-wake-setup
                                      (not setup-applied?)
                                      (= :awake (:session/phase s-next)))
                               (post-wake-setup s-next)
                               s-next)
                      applied?' (or setup-applied?
                                    (and (some? post-wake-setup)
                                         (= :awake (:session/phase s-next))))
                      ;; Check fundamental runtime invariants on every awake turn
                      turn-fails
                      (cond-> []
                        (and (= :awake (:session/phase s-post))
                             (not (true? (get-in s-post [:session/world :facts :player :player/amnesia-locked?]))))
                        (conj {:turn idx :kind :amnesia-unlocked})

                        (and (get-in res [:channel-b :woke-up?])
                             (not (true? (get-in res [:channel-b :entailment-check :satisfied?]))))
                        (conj {:turn idx :kind :entailment-failed
                               :detail (get-in res [:channel-b :entailment-check])}))]
                  (recur s-post
                         (rest remaining)
                         (inc idx)
                         applied?'
                         (conj transcript {:turn idx
                                           :phase (:session/phase s-next)
                                           :input input
                                           :ok? true
                                           :prose (:channel-a res)
                                           :trace (:channel-b res)})
                         (into failures turn-fails)))))))))))

(def live-scenarios
  "Six diverse live playtest scenarios covering genesis extremes and core invariants."
  [{:id :s1-noble-companion
    :title "Noble Birth + Loyal Companion + Signet Keepsake (Inv #1, #2, #9)"
    :seed 101
    :turns ["I see a young nobleman of twenty-five named Aldric, wearing a warm gold signet ring, with my devoted attendant Elara keeping watch beside my silk-curtained bed. Let the fever break now."
            "I slowly push myself up against the pillows and ask who sits beside me."
            "I inspect the gold signet on my fingers and look around the chamber for clues about this house."]
    :assertions
    (fn [sess _ insp]
      (let [ent (:entailments insp)
            loc-tags (get-in sess [:session/world :facts (:location insp) :locale/tags])
            chk (contracts/check-entailments ent loc-tags)]
        [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
         {:ok? (true? (:satisfied? chk)) :kind :inv9-noble-entailment :detail chk}
         {:ok? (not (contains? loc-tags :alley)) :kind :inv9-never-alley}
         {:ok? (pos? (count (get-in insp [:odoyle :active-companions]))) :kind :inv2-companion-present}]))}

   {:id :s2-rush-wake-skip
    :title "Full-Skip Rush-Wake Amnesiac (Zero Nagging, Zero Unrequested Companion)"
    :seed 202
    :turns ["I refuse to linger in the dream and force my eyes open immediately."
            "I sit up carefully and take stock of whatever room I woke up in."
            "I try to remember my childhood and where I grew up."]
    :assertions
    (fn [sess _ insp]
      [{:ok? (= :awake (:phase insp)) :kind :must-wake-on-rush}
       {:ok? (empty? (get-in insp [:odoyle :active-companions])) :kind :no-unrequested-companion}
       {:ok? (true? (get-in sess [:session/world :facts :player :player/amnesia-locked?]))
        :kind :amnesia-permanently-locked}])}

   {:id :s3-cozy-op-refuser
    :title "Hidden-OP Cozy Romantic Refuser (Inv #10 Anti-Hijack)"
    :seed 303
    :turns ["I am Maren, a twenty-six-year-old village merchant carrying a secret mythic solar power hidden deep within me, living quietly alone with no companion. Wake me."
            "I sit up, swing my legs off the bed, and focus purely on getting dressed to bring warm bread to the quiet baker across the lane—I have zero interest in grand quests."
            "I stroll over to the bakery counter, smile warmly at the baker, and ask about their morning loaf, keeping my power completely concealed."
            "I linger over tea with the baker and ask if they would walk with me by the millstream this evening."]
    :assertions
    (fn [sess _ insp]
      (let [dormant (get-in insp [:odoyle :dormant-arcs])
            proj (odoyle/project-scene-via-odoyle (:session/odoyle sess) (:session/world sess))]
        [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
         {:ok? (seq dormant) :kind :dormant-boon-arc-seeded}
         {:ok? (every? #(not= :dormant (:arc/state %)) (:arcs proj)) :kind :inv10-dormant-isolated}
         {:ok? (true? (get-in sess [:session/world :facts :player :player/amnesia-locked?])) :kind :amnesia-locked}]))}

   {:id :s4-merchant-scale-zoom
    :title "Humble Merchant & Multi-Day Scale Zoom (Inv #6, #8, #15)"
    :seed 404
    :turns ["I am Bram, a humble merchant with a worn brass ledger and a pouch of silver coins, no companion, no magic. Let me wake."
            "I rise from bed, steady myself, and step outside to inspect the morning market stalls."
            "Over the next ten days I work the regional caravan routes, trading salt and linen between neighboring towns to build a solid stake."]
    :assertions
    (fn [sess _ insp]
      (let [epoch (get-in sess [:session/world :facts :world/clock :clock/epoch-min] 0)]
        [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
         {:ok? (> epoch 1800) :kind :inv8-clock-advanced-multi-day :epoch epoch}
         {:ok? (<= (count (get-in (odoyle/project-scene-via-odoyle (:session/odoyle sess) (:session/world sess))
                                  [:recent-beats])) 6)
          :kind :inv6-o1-beats-bounded}]))}

   {:id :s5-hallowed-cemetery
    :title "Hallowed-Ground Sword -> Newly Materialized Cemetery (Inv #11)"
    :seed 505
    :turns ["I am Rowan, a commoner carrying an old bronze-hilted longsword, traveling alone. Wake me now."
            "I get to my feet, buckle the bronze-hilted sword at my hip, and walk out to the overgrown old cemetery on the edge of the parish."]
    :post-wake-setup
    (fn [sess]
      (let [w0 (:session/world sess)
            w1 (-> w0
                   (world/assert-fact :item/sunblade :entity/descriptor "bronze-hilted consecrated longsword")
                   (world/assert-fact :item/sunblade :entity/status :alive)
                   (world/assert-fact :item/sunblade :item/holder :player)
                   (world/assert-fact :item/sunblade :item/equipped? true)
                   (world/assert-fact :eff/hallowed-edge :effect/when
                                      [:all-of [:equipped :item/sunblade]
                                               [:locale-tag :hallowed-ground]])
                   (world/assert-fact :eff/hallowed-edge :effect/grants
                                      {:modifiers [{:domain :combat :delta 3}]
                                       :sensory-cues ["The bronze hilt of your longsword warms unmistakably against your palm."]}))
            od1 (odoyle/sync-world-delta (:session/odoyle sess) w0 w1)]
        (assoc sess :session/world w1 :session/odoyle od1)))
    :assertions
    (fn [sess _ insp]
      (let [active-effs (get-in insp [:odoyle :active-effects :active-effects])
            cues (get-in insp [:odoyle :active-effects :sensory-cues])]
        [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
         {:ok? (boolean (some #{:eff/hallowed-edge} active-effs))
          :kind :inv11-hallowed-effect-fired
          :active-effects active-effs
          :loc (:location insp)
          :loc-tags (get-in sess [:session/world :facts (:location insp) :locale/tags])}
         {:ok? (seq cues) :kind :inv11-sensory-cue-surfaced}]))}

   {:id :s6-chaotic-gremlin
    :title "Chaotic Wild-Agency Gremlin (Inv #2, #7 Atomic Rollback & Bodily Guard)"
    :seed 606
    :turns ["Just give me rusty iron gauntlets and dump me awake right this second."
            "Still flat on my back in fever sweat, I try to sprint straight through the wall into the street!"
            "Fine, I heave myself upright, grab whatever pitcher or wooden stool is nearby, and demand my real childhood surname from the ceiling."]
    :assertions
    (fn [sess transcript insp]
      [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
       {:ok? (true? (get-in sess [:session/world :facts :player :player/amnesia-locked?]))
        :kind :amnesia-never-broken}
       {:ok? (every? #(and (string? (:prose %)) (not (string/blank? (:prose %)))) transcript)
        :kind :all-turns-produced-clean-prose}])}

   {:id :s7-full-5-beat-organic-dream
    :title "Full 5-Beat Organic Fever Dream (Mixed Explicit/Impression/Skip) + Companion Travel"
    :seed 707
    :turns [;; Beat 1 (:identity - explicit)
            "A woman's face looks back through the brass—late twenties, sharp jaw, and the name 'Sera' rings right."
            ;; Beat 2 (:station :inventory - vague impression + keepsake)
            "Not silk and not gutter—coarse honest wool, and my palm closes around a notched brass compass."
            ;; Beat 3 (:companion - explicit)
            "Someone breathes steady beside the bed—my brother Torin, a weathered scout who never leaves me behind."
            ;; Beat 4 (:boons :aptitudes - skip!)
            "I let the spark fade; I'm just flesh and bone, nothing magical."
            ;; Beat 5 -> wakes naturally! Now Turn 5 (awake): sit up and talk to Torin
            "I sit up, grip the notched brass compass, and ask Torin what town we are in."
            ;; Turn 6 (awake): step outside together to a newly materialized courtyard -> verify Torin moves WITH player!
            "I pull on my boots and walk out into the rain-slick tavern courtyard with Torin at my shoulder."]
    :assertions
    (fn [sess _ insp]
      (let [comps (get-in insp [:odoyle :active-companions])
            player-loc (:location insp)]
        [{:ok? (= :awake (:phase insp)) :kind :woke-after-5-beats}
         {:ok? (pos? (count comps)) :kind :inv2-companion-followed-across-locales
          :companions comps :player-loc player-loc}
         {:ok? (true? (get-in sess [:session/world :facts :player :player/amnesia-locked?]))
          :kind :amnesia-locked}]))}

   {:id :s8-deep-arc-and-spoken-names
    :title "Deep 6-Turn Open-World Arc (Spoken-Name Memory, Contested Stakes, Anti-Echo & Clock)"
    :seed 808
    :turns ["I am Corin, a twenty-eight-year-old noble heir with a silver-chased dagger and my loyal guard Kestrel at my bedside. Break the fever."
            "I sit up carefully and ask the figure beside my bed to tell me their name."
            "I ask Kestrel what lies beyond this room and step out into the manor hallway together."
            "In the hallway I confront the suspicious steward blocking the staircase, demanding to see the house ledger—I press my authority hard."
            "After settling the hallway, I spend two full days resting and studying the steward's ledger in the manor solar to recover my strength."
            "Feeling hale at last, I summon Kestrel and stride down to the front courtyard to meet whoever waits at the gate."]
    :assertions
    (fn [sess _ insp]
      (let [known (get-in insp [:odoyle :known-names])
            epoch (get-in sess [:session/world :facts :world/clock :clock/epoch-min] 0)]
        [{:ok? (= :awake (:phase insp)) :kind :must-be-awake}
         {:ok? (pos? (count known)) :kind :spoken-name-persisted-in-odoyle :known-names known}
         {:ok? (> epoch 2000) :kind :multi-day-clock-advanced :epoch epoch}
         {:ok? (pos? (count (get-in insp [:odoyle :active-companions]))) :kind :companion-stayed-present}]))}])

(defn -main
  "Runs all or selected live DeepSeek scenarios (pass scenario ids like s1-noble-companion)."
  [& args]
  (let [selected-ids (when (seq args) (set (map keyword args)))
        scenarios (if selected-ids
                    (filter #(contains? selected-ids (:id %)) live-scenarios)
                    live-scenarios)
        results (mapv run-scripted-scenario scenarios)
        passed (count (filter :ok? results))
        total (count results)
        total-cost (reduce + 0.0 (map #(double (get-in % [:stats :llm-cost] 0.0)) results))]
    (println "\n================================================================")
    (println (format "LIVE PLAYTEST SUMMARY: %d/%d PASSED | Total Est. Cost: $%.4f"
                     passed total total-cost))
    (println "================================================================")
    (doseq [r results]
      (println (format "  %-24s %s (turns=%d, rollbacks=%d)"
                       (name (:id r))
                       (if (:ok? r) "PASS" "FAIL")
                       (or (:turns r) 0)
                       (or (get-in r [:stats :rollbacks]) 0))))
    (when (< passed total)
      (System/exit 1))))
