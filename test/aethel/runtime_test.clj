(ns aethel.runtime-test
  "End-to-end JVM runtime tests verifying authentic Babashka SCI sandboxing,
  O'Doyle RETE sync, fever-dream -> Simula Double-Critic waking handoff,
  atomic rollback on Critic/sandbox failures, and Invariants #9, #10, #11."
  (:require [clojure.test :refer [deftest is testing]]
            [aethel.codeact :as codeact]
            [aethel.llm :as llm]
            [aethel.odoyle :as odoyle]
            [aethel.runtime :as runtime]
            [aethel.world :as world]))

(deftest babashka-sci-sandbox-blocks-escape-and-runs-allowlist-test
  (testing "Real Babashka SCI evaluator allows the 16 bindings and blocks I/O, eval, and JVM classes"
    (let [eval-fn (runtime/make-sci-evaluator)
          env (codeact/make-sandbox-env
                {'perceive-scene (fn [] {:location :loc/inn})
                 'fire-rules! (fn [] {:ok true})})
          ok-res (codeact/eval-director-code
                   "(let [s (perceive-scene)] (assoc s :rules (fire-rules!)))"
                   env
                   eval-fn)
          slurp-res (codeact/eval-director-code "(slurp \"/etc/passwd\")" env eval-fn)
          sys-res (codeact/eval-director-code "(System/getenv \"DEEPSEEK_API_KEY\")" env eval-fn)
          eval-esc (codeact/eval-director-code "(eval '(+ 1 2))" env eval-fn)]
      (is (true? (:ok? ok-res)))
      (is (= {:location :loc/inn :rules {:ok true}} (:result ok-res)))
      (is (false? (:ok? slurp-res)))
      (is (false? (:ok? sys-res)))
      (is (false? (:ok? eval-esc))))))

(deftest full-fever-dream-to-awake-codeact-turn-test
  (testing "Noble fever dream -> Simula Double-Critic rejects alley then approves manor -> SCI CodeAct turn + rollback"
    (let [simula-calls (atom 0)
          critic-calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (if (clojure.string/includes? (:user-payload req) ":player-input nil")
                  (pr-str {:extractions []
                           :wake-now false
                           :prose "Heat ripples across dark brass while sweat gathers at your throat."})
                  (pr-str {:extractions [{:axis :identity :value {:name "Aldric" :age 25 :pronouns "he/him"} :confidence :explicit}
                                         {:axis :station :value :noble :confidence :explicit}
                                         {:axis :inventory :value [{:id :item/signet :label "warm gold signet"}] :confidence :explicit}
                                         {:axis :companion :value {:name "Elara" :role :attendant} :confidence :explicit}
                                         {:axis :boons :value [{:id :boon/veiled-sun :tier :op :op? true :hidden? true :affinity :kinturgy}] :confidence :explicit}]
                           :wake-now true
                           :prose "The heat breaks against crisp linen as daylight cuts the shutter."}))

                :simula-weaver
                (let [n (swap! simula-calls inc)]
                  (if (= 1 n)
                    ;; Attempt 1 intentionally violates Inv #9 (noble waking in an alley!)
                    (pr-str {:id :loc/waking-room
                             :descriptor "damp rain-slick alley"
                             :traits #{:alley :unattended}
                             :anchors ["wet cobblestones" "dripping gutter"]
                             :algebra/sig {:materia 0.5 :kinturgy 0.25 :aethel 0.25 :scale 2.0}
                             :npcs []})
                    ;; Attempt 2 obeys Inv #9 entailments
                    (pr-str {:id :loc/waking-room
                             :descriptor "sunlit vaulted bedchamber with cedar shutters"
                             :traits #{:private-quarters :fine-linens :dedicated-attendant
                                       :companion-physically-present :keepsake-within-reach
                                       :dormant-boon-concealed}
                             :anchors ["pressed cedar shutters" "silver pitcher of cool mint water" "folded brocade robe"]
                             :algebra/sig {:materia 0.45 :kinturgy 0.25 :aethel 0.30 :scale 3.5}
                             :npcs [{:id :npc/elara
                                     :name "Elara"
                                     :descriptor "a composed woman in a starched grey apron"
                                     :pronouns "she/her"
                                     :priorities #{:care-for-entity :keep-peace}
                                     :companion? true}]
                             :items [{:id :item/signet :label "warm gold signet" :holder :player}]})))

                :codeact-director
                (pr-str {:code "(let [r (propose-transition! {:dt-minutes 10 :posture :sitting :set-focus :arc/courtship :introduce-npcs [:npc/elara]})] {:transition-result r :event-summary \"You sit up against the bolsters as your attendant speaks her name.\"})"
                         :dt-minutes 10})

                :narrator-oracle
                (pr-str {:narrative "You brace against the cedar headboard as the woman in grey steadies your cup. 'Easy, my lord—I am Elara,' she says softly beside the silver pitcher."
                         :spoken-names ["Elara"]
                         :new-motifs ["silver pitcher"]})

                :precommit-critic
                (let [n (swap! critic-calls inc)]
                  (if (= 2 n)
                    ;; Force a single critic rejection on Turn 2 Attempt 1 to prove atomic rollback & silent retry!
                    (pr-str {:ok? false :verdict :revise :violations ["Simulated prose critic test rejection"]})
                    (pr-str {:ok? true :verdict :approve :violations []}))))))
          s0 (runtime/new-session {:world-seed 77
                                   :llm-client mock-client
                                   :critic-enabled? true})
          open-res (runtime/open-session! s0)
          wake-res (runtime/step-turn! (:session open-res)
                                       "I am Aldric, noble-born with a gold signet, my loyal attendant Elara beside me, and a hidden blazing power; let me wake now.")
          t2-res (runtime/step-turn! (:session wake-res)
                                     "I push myself upright and ask who sits beside my bed.")]
      (is (true? (:ok? open-res)))
      (is (true? (:ok? wake-res)))
      ;; Simula Double-Critic rejected the alley on attempt 1 and succeeded on attempt 2!
      (is (= 2 @simula-calls))
      (is (= :awake (:session/phase (:session wake-res))))
      (is (true? (get-in wake-res [:channel-b :entailment-check :satisfied?])))
      ;; Companion Elara present in O'Doyle RETE, dormant hidden-boon arc isolated!
      (is (= [:npc/elara] (get-in wake-res [:channel-b :odoyle-summary :active-companions])))
      (is (= [:arc/hidden-boon-rumor] (get-in wake-res [:channel-b :odoyle-summary :dormant-arcs])))
      ;; Turn 2 rolled back cleanly on Critic rejection and committed on retry 2!
      (is (true? (:ok? t2-res)))
      (is (= 2 (get-in t2-res [:channel-b :attempts])))
      (is (= 1 (get-in t2-res [:channel-b :rollbacks])))
      (is (= 10 (get-in t2-res [:channel-b :dt-minutes])))
      ;; Elara is now in O'Doyle RETE known-names and player posture updated to :sitting!
      (let [insp (runtime/inspect-session (:session t2-res))]
        (is (= {:npc/elara "Elara"} (get-in insp [:odoyle :known-names])))
        (is (= :arc/courtship (get-in insp [:odoyle :foreground-focus]))))
      ;; Verify spoken-names and new-motifs on wake-up auto-persist into O'Doyle and avoid-echoes!
      (let [wake-known (get-in wake-res [:channel-b :odoyle-summary :known-names])
            wake-proj (odoyle/project-scene-via-odoyle
                        (:session/odoyle (:session wake-res))
                        (:session/world (:session wake-res)))]
        (is (= {:npc/elara "Elara"} wake-known))
        (is (some #{"silver pitcher"} (:avoid-echoes wake-proj)))))))
