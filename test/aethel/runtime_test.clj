(ns aethel.runtime-test
  "End-to-end JVM runtime tests verifying authentic Babashka SCI sandboxing,
  O'Doyle RETE sync, fever-dream -> Simula Double-Critic waking handoff,
  atomic rollback on Critic/sandbox failures, and Invariants #9, #10, #11."
  (:require [clojure.edn]
            [clojure.test :refer [deftest is testing]]
            [aethel.codeact :as codeact]
            [aethel.dream]
            [aethel.llm :as llm]
            [aethel.odoyle :as odoyle]
            [aethel.runtime :as runtime]
            [aethel.simula]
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
                (let [payload (clojure.edn/read-string (:user-payload req))]
                  (if (:wake-transition? payload)
                    (pr-str {:narrative "The heat breaks against blinding glare—\n\n* * *\n\nYour eyes snap open flat on your back in a sunlit cedar bedchamber, fist clenched on cool linen while the woman in grey steadies a cup. 'Easy, my lord—I am Elara,' she says softly. Reaching for yesterday meets only a smooth blank."
                             :spoken-names ["Elara"]
                             :new-motifs ["silver pitcher"]})
                    (pr-str {:narrative "You brace against the cedar headboard as the woman in grey steadies your cup. 'Easy, my lord—I am Elara,' she says softly beside the silver pitcher."
                             :spoken-names ["Elara"]
                             :new-motifs ["silver pitcher"]})))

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
        (is (some #{"silver pitcher"} (:avoid-echoes wake-proj))))
      ;; Verify lossless EDN round-trip persistence + O'Doyle RETE reconstruction + held items!
      (let [t2-sess (:session t2-res)
            edn-snap (runtime/session->edn-data t2-sess)
            rehydrated (runtime/edn-data->session (clojure.edn/read-string (pr-str edn-snap))
                                                  {:llm-client mock-client})
            insp-orig (runtime/inspect-session t2-sess)
            insp-re (runtime/inspect-session rehydrated)]
        (is (= (:odoyle insp-orig) (:odoyle insp-re)))
        (is (= (:held-items insp-orig) (:held-items insp-re)))
        (is (pos? (count (:held-items insp-re))))
        (is (contains? (:known-locales insp-re) :loc/waking-room))))))

(deftest materialize-locale-idempotence-and-lazy-catchup-test
  (testing "Re-calling materialize-locale! on an already-materialized locale preserves NPCs and runs lazy catch-up"
    (let [simula-calls (atom 0)
          mock-client (llm/make-mock-llm
                        (fn [_]
                          (swap! simula-calls inc)
                          (pr-str {:id :loc/should-not-overwrite
                                   :descriptor "duplicate"
                                   :traits #{:alley}
                                   :anchors ["a" "b"]
                                   :npcs []})))
          w0 (world/new-world
               {:epoch-min 5000
                :seed-facts [[:loc/inn :entity/descriptor "The Mossy Hearth"]
                             [:loc/inn :locale/tags #{:hearth}]
                             [:loc/inn :locale/anchors ["oak bar" "cracked kettle"]]
                             [:loc/inn :locale/materialized? true]
                             [:loc/inn :locale/last-visited-min 1000]
                             [:loc/inn :algebra/sig {:materia 0.5 :kinturgy 0.3 :aethel 0.2 :scale 3.0}]
                             [:npc/bren :entity/name "Bren"]
                             [:npc/bren :entity/descriptor "one-eyed barkeep"]
                             [:npc/bren :entity/location :loc/inn]
                             [:npc/bren :entity/status :alive]
                             [:npc/bren :npc/priorities #{:guard-property}]]})
          turn-atom (atom {:world w0
                           :odoyle (odoyle/world->session w0)
                           :taxonomy (aethel.simula/new-taxonomy {})
                           :fired []
                           :cost 0.0})
          bindings (runtime/build-turn-sandbox-bindings turn-atom mock-client {})
          res ((get bindings 'materialize-locale!) :loc/inn {:hint "return to inn"})]
      (is (true? (:ok? res)))
      (is (true? (:already-materialized? res)))
      (is (zero? @simula-calls))
      (is (true? (get-in res [:lazy-catchup :needed?])))
      (is (= "The Mossy Hearth" (get-in @turn-atom [:world :facts :loc/inn :entity/descriptor]))))))

(deftest zero-trust-narrator-packet-hides-unintroduced-ids-test
  (testing "build-narrator-scene-packet strips :id on unintroduced NPCs so canonical names never leak via keyword IDs"
    (let [w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/square :entity/descriptor "Cobble Square"]
                             [:loc/square :locale/tags #{:market}]
                             [:loc/square :locale/anchors ["stone fountain" "canvas stalls"]]
                             [:loc/square :locale/materialized? true]
                             [:player :player/location :loc/square]
                             [:npc/mira :entity/name "Mira"]
                             [:npc/mira :entity/descriptor "brass-spectacled clockmaker"]
                             [:npc/mira :entity/location :loc/square]
                             [:npc/mira :entity/status :alive]]})
          od0 (odoyle/world->session w0)
          pkt0 (runtime/build-narrator-scene-packet od0 w0)
          mira0 (first (:present pkt0))
          w1 (world/assert-fact w0 [:knows :player :npc/mira] :knowledge/name-known? true)
          od1 (odoyle/sync-world-delta od0 w0 w1)
          pkt1 (runtime/build-narrator-scene-packet od1 w1)
          mira1 (first (:present pkt1))]
      (is (= "brass-spectacled clockmaker" (:display mira0)))
      (is (nil? (:known-name mira0)))
      (is (not (contains? mira0 :id)))
      (is (= "Mira" (:known-name mira1)))
      (is (= :npc/mira (:id mira1))))))

(deftest dream-turn-supplies-next-beat-cue-test
  (testing "step-turn! during fever-dream passes :next-beat-cue so prose transitions organically into the next beat"
    (let [captured (atom nil)
          mock-client (llm/make-mock-llm
                        (fn [req]
                          (reset! captured req)
                          (pr-str {:extractions [{:axis :identity
                                                  :value {:name "Tamsin" :age 26 :pronouns "she/her"}
                                                  :confidence :explicit}]
                                   :wake-now false
                                   :prose "Tamsin steadies, and beneath her shoulder the fabric thickens into heavy linen."})))
          s0 (runtime/new-session {:llm-client mock-client :world-seed 77 :critic-enabled? false})
          r1 (runtime/step-turn! s0 "Tamsin, twenty-six, she/her.")
          parsed-user (clojure.edn/read-string (:user-payload @captured))]
      (is (true? (:ok? r1)))
      (is (= 1 (get-in parsed-user [:answering-beat-cue :beat])))
      (is (= 2 (get-in parsed-user [:next-beat-cue :beat])))
      (is (= 2 (get-in r1 [:session :session/dream :dream/beat]))))))

(deftest materialize-locale-never-teleports-room-items-to-player-test
  (testing "JIT materialize-locale! never assigns room/stall goods to :player inventory"
    (let [mock-client (llm/make-mock-llm
                        (fn [_]
                          (pr-str {:id :loc/bazaar
                                   :kind :locale
                                   :descriptor "A bustling canvas bazaar"
                                   :traits #{:market :public}
                                   :anchors ["canvas awnings" "brass scales"]
                                   :algebra/sig {:materia 0.5 :kinturgy 0.3 :aethel 0.2 :scale 3.0}
                                   :npcs [{:id :npc/vendor
                                           :name "Sera"
                                           :descriptor "brisk spice vendor"
                                           :pronouns "she/her"
                                           :priorities #{:earn-coin}}]
                                   :items [{:id :item/stolen-by-bug :label "bundle of leeks" :holder :player}
                                           {:id :item/unowned-pot :label "iron pot"}
                                           {:id :item/spice-jar :label "saffron jar" :holder :npc/vendor}]
                                   :predicate-verdicts []})))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/room :entity/descriptor "Guest Room"]
                             [:loc/room :locale/materialized? true]
                             [:player :player/location :loc/room]
                             [:item/keepsake :entity/descriptor "pocket astrolabe"]
                             [:item/keepsake :entity/status :alive]
                             [:item/keepsake :item/holder :player]]})
          turn-atom (atom {:world w0
                           :odoyle (odoyle/world->session w0)
                           :taxonomy (aethel.simula/new-taxonomy {})
                           :fired []
                           :cost 0.0})
          bindings (runtime/build-turn-sandbox-bindings turn-atom mock-client {})
          res ((get bindings 'materialize-locale!) :loc/bazaar {:hint "bazaar"})
          w1 (:world @turn-atom)
          held (runtime/player-held-items w1)]
      (is (true? (:ok? res)))
      (is (= [:item/keepsake] (mapv :id held)))
      (is (= :loc/bazaar (get-in w1 [:facts :item/stolen-by-bug :item/holder])))
      (is (= :loc/bazaar (get-in w1 [:facts :item/unowned-pot :item/holder])))
      (is (= :npc/vendor (get-in w1 [:facts :item/spice-jar :item/holder]))))))

(deftest simula-blocks-given-name-collision-with-player-test
  (testing "Simula Double-Critic rejects an NPC whose given name collides with player :identity/name and retries cleanly"
    (let [calls (atom 0)
          mock-client (llm/make-mock-llm
                        (fn [_]
                          (let [n (swap! calls inc)]
                            (pr-str {:id :loc/square
                                     :kind :locale
                                     :descriptor "Cobble Square"
                                     :traits #{:market :public}
                                     :anchors ["stone well" "cloth awning"]
                                     :algebra/sig {:materia 0.5 :kinturgy 0.3 :aethel 0.2 :scale 3.0}
                                     :npcs [{:id (if (= n 1) :npc/tamsin-reed :npc/brenna-reed)
                                             :name (if (= n 1) "Tamsin Reed" "Brenna Reed")
                                             :descriptor "bright-voiced hawker"
                                             :pronouns "she/her"
                                             :priorities #{:earn-coin}}]
                                     :items []
                                     :predicate-verdicts []}))))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:player :identity/name "Tamsin"]
                             [:loc/room :entity/descriptor "Guest Room"]
                             [:loc/room :locale/materialized? true]
                             [:player :player/location :loc/room]]})
          res (runtime/materialize-locale-via-simula
                (aethel.simula/new-taxonomy {})
                w0
                mock-client
                {:locale-id :loc/square :intent-hint "market square" :allow-player-items? false})]
      (is (true? (:ok? res)))
      (is (= 2 @calls))
      (is (= "Brenna Reed" (get-in res [:candidate :npcs 0 :name]))))))

(deftest waking-room-bedding-stays-in-room-not-player-inventory-test
  (testing "On waking room materialization, only explicit dream keepsakes are assigned :item/holder :player"
    (let [cand {:id :loc/waking-room
                :descriptor "Limewashed guest room"
                :traits #{:merchant :private-quarters}
                :anchors ["bed" "window"]
                :algebra/sig {:materia 0.5 :kinturgy 0.2 :aethel 0.3 :scale 2.0}
                :npcs []
                :items [{:id :item/laundered-linen :label "crisp laundered linen" :holder :player}
                        {:id :item/pocket-astrolabe :label "silver-inlaid pocket astrolabe" :holder :player}]}
          triples (runtime/locale-candidate->eav-triples
                    cand 420 false {:ids #{:item/pocket-astrolabe}
                                    :labels #{"silver-inlaid pocket astrolabe"}})
          w (world/new-world {:epoch-min 420 :seed-facts triples})]
      (is (= [:item/pocket-astrolabe] (mapv :id (runtime/player-held-items w))))
      (is (= :loc/waking-room (get-in w [:facts :item/laundered-linen :item/holder]))))))

(deftest resolve-stakes-branching-flags-and-pronouns-test
  (testing "resolve-stakes exposes :succeeded?/:mixed?/:failed? booleans and scene packet carries :pronouns without leaking unintroduced :id"
    (let [w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/square :entity/descriptor "Trade Square"]
                             [:loc/square :locale/tags #{:market}]
                             [:loc/square :locale/anchors ["scale" "awning"]]
                             [:loc/square :locale/materialized? true]
                             [:player :player/location :loc/square]
                             [:player :identity/pronouns "she/her"]
                             [:npc/clerk :entity/name "Maud Ferrier"]
                             [:npc/clerk :entity/descriptor "clerk in damp wool coat"]
                             [:npc/clerk :entity/pronouns "she/her"]
                             [:npc/clerk :entity/location :loc/square]
                             [:npc/clerk :entity/status :alive]]})
          od0 (odoyle/world->session w0)
          pkt (runtime/build-narrator-scene-packet od0 w0)
          clerk (first (:present pkt))
          turn-atom (atom {:world w0
                           :odoyle od0
                           :taxonomy (aethel.simula/new-taxonomy {})
                           :world-seed 42
                           :rng-step 0
                           :fired []
                           :cost 0.0})
          bindings (runtime/build-turn-sandbox-bindings turn-atom (llm/make-mock-llm (fn [_] "{}")) {})
          s ((get bindings 'resolve-stakes) {:action-kind :persuade :contested? true :risk-level :moderate})]
      (is (= "she/her" (:pronouns clerk)))
      (is (= "she/her" (get-in pkt [:player :pronouns])))
      (is (not (contains? clerk :id)))
      (is (boolean? (:succeeded? s)))
      (is (boolean? (:mixed? s)))
      (is (boolean? (:failed? s)))
      (is (= 1 (count (filter true? [(:succeeded? s) (:mixed? s) (:failed? s)])))))))

(deftest dream-inventory-sanitizer-strips-stray-keywords-test
  (testing "normalize-dream-extraction-for-s4 strips misplaced :confidence/:explicit tokens from :inventory vectors"
    (let [norm (runtime/normalize-dream-extraction-for-s4
                 {:axis :inventory
                  :value [{:id :item/pocket-astrolabe :label "silver pocket astrolabe"}
                          :confidence :explicit]})]
      (is (= :explicit (:confidence norm)))
      (is (= [{:id :item/pocket-astrolabe :label "silver pocket astrolabe"}]
             (:value norm))))))

(deftest dream-prose-rejects-algebra-jargon-test
  (testing "clean-dream-prose? and ::rt-dream-output block kinturgy/materia/aethel leaks"
    (is (false? (runtime/clean-dream-prose? "Is it kinturgy, materia, or aethel?")))
    (is (true? (runtime/clean-dream-prose? "A quiet spark warms your fingertips in the hush.")))))

(deftest open-engine-and-playable-dream-minigame-test
  (testing "Playable dream mini-game lingers without forced ejection, audits with dream critic, preserves open backgrounds/semantic aptitudes, open postures/frictions, and auto lazy catch-up"
    (let [critic-modes (atom [])
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (if (clojure.string/includes? (:user-payload req) ":player-input nil")
                  (pr-str {:extractions []
                           :pacing :linger
                           :wake-now false
                           :scene-label "rain-streaked glass gallery"
                           :dream-thread "Disoriented arrival in a warm rain-streaked gallery."
                           :new-motifs ["rain-streaked glass"]
                           :prose "Warm rain drums along tall panes while a half-open iron door breathes salt air into the gallery."})
                  (pr-str {:extractions [{:axis :station
                                          :value {:rank :custom
                                                  :label "shipwrecked lighthouse keeper"
                                                  :must-satisfy #{:coastal-shelter :oil-lamp}
                                                  :must-forbid #{:inland-palace}}
                                          :confidence :explicit}
                                         {:axis :aptitudes
                                          :value {:navigation {:level 3 :affinity :aethel}}
                                          :confidence :explicit}]
                           :pacing :linger
                           :wake-now false
                           :scene-label "rain-streaked glass gallery"
                           :dream-thread "Player touched the salt-slick latch and lingered to ask where they are."
                           :custom-entailments {:must-satisfy #{:salt-air} :must-forbid #{:desert-tent}}
                           :prose "You test the cold iron latch and salt damp clings to your fingers while a lantern sways down the stair."}))
                :precommit-critic
                (let [payload (clojure.edn/read-string (:user-payload req))]
                  (swap! critic-modes conj (:mode payload))
                  (pr-str {:ok? true :verdict :approve :violations []})))))
          s0 (runtime/new-session {:world-seed 91 :llm-client mock-client :critic-enabled? true})
          o0 (runtime/open-session! s0)
          t1 (runtime/step-turn! (:session o0) "Hello? Where am I? I touch the wet door latch.")
          t2 (runtime/step-turn! (:session t1) "I peer down the lantern-lit stair and listen.")
          woken (aethel.dream/wake-up (:session/dream (:session t2)))]
      (is (true? (:ok? o0)))
      (is (true? (:ok? t1)))
      (is (true? (:ok? t2)))
      ;; Lingering stayed in :fever-dream across turns without premature ejection!
      (is (= :fever-dream (:session/phase (:session t2))))
      (is (= [:dream-prose-judge :dream-prose-judge] @critic-modes))
      ;; Open custom background & custom entailments preserved cleanly on wake-up!
      (is (= "shipwrecked lighthouse keeper" (get-in woken [:resolved-seeds :station :label])))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :coastal-shelter))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :salt-air))
      (is (contains? (get-in woken [:entailments :must-forbid]) :inland-palace))
      (is (contains? (get-in woken [:entailments :must-forbid]) :desert-tent))
      (is (> (get-in woken [:player-sig :aethel]) (get-in woken [:player-sig :kinturgy]))))
    ;; Verify open postures/bodily-state, dynamic NPC frictions, player-profile, and auto lazy catch-up!
    (let [w0 (world/new-world
               {:epoch-min 3500
                :seed-facts [[:loc/inn :entity/descriptor "The Salt Lantern"]
                             [:loc/inn :locale/tags #{:hearth}]
                             [:loc/inn :locale/anchors ["peat fire" "brass bell"]]
                             [:loc/inn :locale/materialized? true]
                             [:loc/inn :locale/last-visited-min 500]
                             [:loc/inn :algebra/sig {:materia 0.5 :kinturgy 0.3 :aethel 0.2 :scale 3.0}]
                             [:loc/quay :entity/descriptor "Stone Quay"]
                             [:loc/quay :locale/tags #{:harbor}]
                             [:loc/quay :locale/anchors ["bollard" "wet rope"]]
                             [:loc/quay :locale/materialized? true]
                             [:loc/quay :locale/last-visited-min 3400]
                             [:player :player/location :loc/quay]
                             [:player :player/background "shipwrecked lighthouse keeper"]
                             [:player :player/aptitudes {:navigation {:level 3 :affinity :aethel}}]
                             [:npc/warden :entity/name "Bram"]
                             [:npc/warden :entity/descriptor "salt-stained harbor warden"]
                             [:npc/warden :entity/location :loc/inn]
                             [:npc/warden :entity/status :alive]
                             [:npc/warden :npc/priorities #{:keep-peace}]]})
          tr (world/propose-transition
               w0
               {:dt-minutes 30
                :move-to :loc/inn
                :posture :crouching
                :bodily-state :soaked
                :npc-friction {:npc :npc/warden :reason "broke harbour curfew"}
                :derive-tag [:salt-lantern :coastal-shelter]})
          w1 (:world tr)
          od1 (odoyle/world->session w1)
          proj (odoyle/project-scene-via-odoyle od1 w1)
          od-st (odoyle/query-engine-state od1 w1)
          catchup (runtime/compute-stale-return-catchup w0 w1)
          profile (runtime/player-profile-summary w1)]
      (is (true? (:accepted? tr)))
      (is (= :crouching (get-in proj [:player :posture])))
      (is (= :soaked (get-in proj [:player :bodily-state])))
      (is (some #(= "broke harbour curfew" (:reason %)) (:priority-collisions od-st)))
      (is (true? (:needed? catchup)))
      (is (= "shipwrecked lighthouse keeper" (:background profile)))
      (is (isa? (:hierarchy w1) :tag/salt-lantern :tag/coastal-shelter)))))

(deftest wake-transition-critic-context-and-rollback-accounting-test
  (testing "Scene shifts advance lingering dream beat without waking, and wake-transition threads :wake-transition? + counts wake rollbacks honestly"
    (let [critic-payloads (atom [])
          critic-calls (atom 0)
          dream-turn-idx (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (let [n (swap! dream-turn-idx inc)]
                  (cond
                    (= n 1)
                    (pr-str {:extractions []
                             :pacing :linger
                             :wake-now false
                             :scene-label "lantern-lit pier"
                             :dream-thread "Warm mist clings to salt timbers."
                             :prose "Lantern light sways along slick pier planks while a low timber door stands ajar."})
                    (= n 2)
                    (pr-str {:extractions [{:axis :identity :value {:name "Kestrel"} :confidence :explicit}]
                             :pacing :linger
                             :wake-now false
                             :scene-label "the watchhouse stair"
                             :dream-thread "Stepped inside the watchhouse stair."
                             :prose "You push the timber door and step onto cool watchhouse stone where a brass bell hangs."})
                    :else
                    (pr-str {:extractions [{:axis :station :value :commoner :confidence :explicit}]
                             :pacing :break
                             :wake-now true
                             :scene-label "breaking glare"
                             :dream-thread "The bell rings once and the mist thins into morning."
                             :prose "You pull the bell rope and the mist snaps apart in bright morning glare."})))
                :simula-weaver
                (pr-str {:id :loc/timber-loft
                         :kind :locale
                         :descriptor "A plain dry timber loft above a quiet lane."
                         :traits #{:safe-waking-room :humble-shelter :hearth-or-cot :companion-absent}
                         :anchors ["salt-crusted shutter" "worn wool blanket"]
                         :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                         :npcs []
                         :items []
                         :predicate-verdicts []})
                :narrator-oracle
                (pr-str {:narrative "The bronze bell booms and the rope vanishes out of your clenched fingers as glare swallows the stair.\n\n* * *\n\nYour eyes snap open flat on your back beneath plain dry beams, fist clutching twisted wool while morning light slips through the shutter. You reach for yesterday and meet only a smooth, sudden blank."
                         :spoken-names []
                         :new-motifs ["grey morning through shutter slats"]})
                :precommit-critic
                (let [payload (clojure.edn/read-string (:user-payload req))
                      c (swap! critic-calls inc)]
                  (swap! critic-payloads conj payload)
                  ;; Force one revision on wake transition (2nd critic call) to verify honest rollback accounting
                  (if (and (= :semantic-prose-judge (:mode payload)) (= c 2))
                    (pr-str {:ok? false :verdict :revise :violations ["Test wake revision"]})
                    (pr-str {:ok? true :verdict :approve :violations []}))))))
          s0 (runtime/new-session {:world-seed 99 :llm-client mock-client :critic-enabled? true})
          o0 (runtime/open-session! s0)
          t1 (runtime/step-turn! (:session o0) "I push open the timber door and step onto the watchhouse stair.")
          t2 (runtime/step-turn! (:session t1) "I pull the brass bell rope hard.")]
      (is (true? (:ok? o0)))
      (is (true? (:ok? t1)))
      (is (= :fever-dream (:session/phase (:session t1))))
      ;; Scene shift during :linger advanced beat from 1 -> 2 without forcing wake-up!
      (is (= 2 (get-in t1 [:session :session/dream :dream/beat])))
      ;; Turn 2 broke the fever cleanly after 1 simulated critic revision
      (is (true? (:ok? t2)))
      (is (= :awake (:session/phase (:session t2))))
      (is (= 1 (get-in t2 [:channel-b :rollbacks])))
      (is (= 1 (get-in t2 [:session :session/stats :rollbacks])))
      (let [wake-critic-ctx (last @critic-payloads)]
        (is (= :semantic-prose-judge (:mode wake-critic-ctx)))
        (is (true? (:wake-transition? wake-critic-ctx)))
        (is (= :loc/timber-loft (get-in t2 [:session :session/world :facts :player :player/location])))
        (is (map? (:dream-scene-to-contrast wake-critic-ctx)))
        (is (= "You pull the bell rope and the mist snaps apart in bright morning glare."
               (:dream-closing-beat wake-critic-ctx)))))
    ;; Verify flexible director modifier normalization for resolve-stakes
    (is (= [-1 2 1 -2]
           (runtime/normalize-director-modifiers
             [-1 {:source :craft :bonus 2} {:reason "focus" :mod 1} {:fever-weak -2}])))
    (is (= [2] (runtime/normalize-director-modifiers {:aptitude 2})))
    (is (= [-1] (runtime/normalize-director-modifiers -1)))
    ;; Verify companion name extraction from :label / :id and :pacing :advance non-auto-wake!
    (let [d0 (aethel.dream/new-dream-state {:world-seed 8831})
          d1 (aethel.dream/apply-dream-turn
               d0
               {:extractions [{:axis :identity :value "Sera" :confidence :explicit}
                              {:axis :station :value :commoner :confidence :explicit}
                              {:axis :inventory :value [{:id :item/lens :label "cracked lens"}] :confidence :explicit}
                              {:axis :companion :value {:id :companion/ilsa :label "Ilsa, the glasshouse mender"} :confidence :explicit}
                              {:axis :aptitudes :value {:craft {:level 2 :affinity :materia}} :confidence :explicit}
                              {:axis :boons :value [] :confidence :explicit}]
                :pacing :advance
                :wake-now false
                :scene-label "glasshouse"
                :prose "You steady the sluice."})
          woken (aethel.dream/wake-up d1)]
      (is (= :dreaming (:dream/phase d1)))
      (is (= "Ilsa" (get-in woken [:resolved-seeds :companion :name]))))))

(deftest naive-player-persona-matrix-test
  (testing "1-2 word confused probes linger safely, impatient Beat-1 skip coerces all 6 axes, and one-shot oversharer seeds all axes cleanly"
    ;; 1. 1-2 word confused probes ("hello?", "look") linger without stall or premature wake
    (let [d0 (aethel.dream/new-dream-state {:world-seed 301})
          d1 (aethel.dream/apply-dream-turn
               d0
               {:extractions [] :pacing :linger :wake-now false
                :scene-label "mist bridge"
                :prose "Your voice comes back soft off wet stone while a brass lantern sways over the rail."})
          d2 (aethel.dream/apply-dream-turn
               d1
               {:extractions [] :pacing :linger :wake-now false
                :scene-label "mist bridge"
                :prose "Fog curls around the lantern post and a wooden hatch stands slightly ajar beside your boot."})]
      (is (= :dreaming (:dream/phase d2)))
      (is (= 2 (:dream/turn-count d2)))
      (is (= aethel.dream/all-axes (:dream/remaining d2))))
    ;; 2. Impatient Beat-1 skipper ("wake up") coerces coherent defaults across all 6 axes (Inv #9)
    (let [d0 (aethel.dream/new-dream-state {:world-seed 302})
          d1 (aethel.dream/apply-dream-turn
               d0
               {:extractions [] :pacing :break :wake-now true
                :prose "You wrench your eyes open against the glare and the fever breaks at once."})
          woken (aethel.dream/wake-up d1)]
      (is (= :ready-to-wake (:dream/phase d1)))
      (is (= :awake (:dream/phase woken)))
      (is (= #{:identity :station :inventory :companion :boons :aptitudes}
             (set (keys (:resolved-seeds woken)))))
      (is (empty? (clojure.set/intersection (get-in woken [:entailments :must-satisfy])
                                            (get-in woken [:entailments :must-forbid])))))
    ;; 3. One-shot oversharer seeds all 6 axes in a single turn without re-asking
    (let [d0 (aethel.dream/new-dream-state {:world-seed 303})
          d1 (aethel.dream/apply-dream-turn
               d0
               {:extractions [{:axis :identity :value {:name "Bram" :age 34 :pronouns "he/him"} :confidence :explicit}
                              {:axis :station :value {:rank :custom :label "river ferryman" :must-satisfy #{:riverfront} :must-forbid #{:palace}} :confidence :explicit}
                              {:axis :inventory :value [{:id :item/ferry-token :label "stamped copper ferry-token"}] :confidence :explicit}
                              {:axis :companion :value {:name "Nora" :role :confidant} :confidence :explicit}
                              {:axis :aptitudes :value {:seamanship {:level 2 :affinity :materia}} :confidence :explicit}
                              {:axis :boons :value [{:id :boon/river-calm :tier :minor :hidden? true :affinity :aethel}] :confidence :explicit}]
                :pacing :break :wake-now true
                :prose "Everything settles at once as river mist parts into daylight."})
          woken (aethel.dream/wake-up d1)]
      (is (empty? (:dream/remaining d1)))
      (is (= "river ferryman" (get-in woken [:resolved-seeds :station :label])))
      (is (= "Nora" (get-in woken [:resolved-seeds :companion :name])))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :riverfront))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :dormant-boon-concealed)))))

(deftest dynamic-dream-pull-lifecycle-and-fever-discovery-test
  (testing ":untouched -> :offered -> :captured | :declined pull lifecycle, neutral pronouns, beat-the-dream outcome, and O'Doyle fever-discovery unlock"
    (let [d0 (aethel.dream/new-dream-state {:world-seed 601})
          ;; Offer :identity and :companion via dramatic friction
          d1 (aethel.dream/apply-dream-turn
               d0
               {:extractions []
                :offered-axes [:identity :companion]
                :pacing :linger
                :wake-now false
                :scene-label "lantern-lit lockgate"
                :prose "A watchman squints through the mist.\n\n\"You're not Bram — who are you, and is that hound yours?\""})
          ;; Capture :identity (no pronouns specified -> neutral they/them) and decline :companion cleanly
          d2 (aethel.dream/apply-dream-turn
               d1
               {:extractions [{:axis :identity :value "Soren" :confidence :explicit}
                              {:axis :station :value {:rank :custom :label "canal lock-smith" :must-satisfy #{:canal-trade} :must-forbid #{:palace}} :confidence :explicit}
                              {:axis :aptitudes :value {:craft {:level 2 :affinity :materia}} :confidence :explicit}]
                :declined-axes [:companion :boons :inventory]
                :pacing :break
                :wake-now true
                :dream-outcome :beaten
                :resolution-manner "levered the flooded iron lock-pin straight against the rising surge"
                :scene-label "breaking floodgate"
                :prose "You haul the iron pin true.\n\nThe black surge breaks cleanly into pale cold air."})
          woken (aethel.dream/wake-up d2)
          w0 (world/new-world {:epoch-min 420
                               :world-seed 601
                               :seed-facts (into [[:loc/room :entity/descriptor "Damp lockhouse room"]
                                                  [:loc/room :locale/tags #{:canal-trade}]
                                                  [:loc/room :locale/anchors ["wet timber" "cool water"]]
                                                  [:loc/room :locale/materialized? true]
                                                  [:player :player/location :loc/room]]
                                                 (mapv (fn [[e a v]]
                                                         (if (and (= e :player) (= a :entity/posture))
                                                           [:player :player/posture v]
                                                           [e a v]))
                                                       (:seed-facts woken)))})
          od0 (odoyle/world->session w0)
          q0 (odoyle/query-engine-state od0 w0)
          p0 (odoyle/project-scene-via-odoyle od0 w0)
          prof0 (runtime/player-profile-summary w0)
          ;; Later an NPC mentions the player burned with a near-fatal fever -> :discover-fever? true
          tr (world/propose-transition w0 {:dt-minutes 10 :discover-fever? true})
          w1 (:world tr)
          od1 (odoyle/sync-world-delta od0 w0 w1)
          q1 (odoyle/query-engine-state od1 w1)
          p1 (odoyle/project-scene-via-odoyle od1 w1)]
      ;; Facet pull lifecycle verified
      (is (= :offered (get-in d1 [:dream/facet-states :identity])))
      (is (= :offered (get-in d1 [:dream/facet-states :companion])))
      (is (= :untouched (get-in d1 [:dream/facet-states :station])))
      (is (= :captured (get-in d2 [:dream/facet-states :identity])))
      (is (= :declined (get-in d2 [:dream/facet-states :companion])))
      (is (= :none (get-in woken [:resolved-seeds :companion])))
      (is (= [] (get-in woken [:resolved-seeds :boons])))
      ;; Neutral pronouns preserved when unstated
      (is (= "they/them" (get-in woken [:resolved-seeds :identity :pronouns])))
      ;; Before discovery: fever-beat belief is strictly hidden from waking scene projection!
      (is (false? (:beat-fever-unlocked? q0)))
      (is (nil? (:fever-beat-conviction p0)))
      (is (true? (get-in prof0 [:dream-resolution :beat-fever?])))
      (is (false? (get-in prof0 [:dream-resolution :fever-discovered?])))
      ;; After discovery: O'Doyle ::fever-beat-belief unlocks the quiet earned waking conviction!
      (is (true? (:accepted? tr)))
      (is (true? (:beat-fever-unlocked? q1)))
      (is (true? (get-in w1 [:facts :player :player/fever-survivor-belief])))
      (is (string? (:fever-beat-conviction p1)))
      (is (clojure.string/includes? (:fever-beat-conviction p1) "iron lock-pin"))
      ;; One-shot delivery: once narrated, :beat-fever-unlocked? stays true while :fever-beat-conviction stops repeating!
      (let [w2 (world/assert-fact w1 :player :dream/conviction-narrated? true)
            od2 (odoyle/sync-world-delta od1 w1 w2)
            q2 (odoyle/query-engine-state od2 w2)
            p2 (odoyle/project-scene-via-odoyle od2 w2)]
        (is (true? (:beat-fever-unlocked? q2)))
        (is (nil? (:fever-beat-conviction p2)))))
    ;; Verify single-map :inventory / :boons never get wiped to [] and companion :pronouns carry through!
    (let [inv-ext (runtime/normalize-dream-extraction-for-s4
                    {:axis :inventory :value {:id :item/fern :label "folded waxed paper with fern"} :confidence :explicit})
          boon-ext (runtime/normalize-dream-extraction-for-s4
                     {:axis :boons :value {:id :boon/spark :label "pale seed-spark" :hidden? true} :confidence :explicit})
          d3 (aethel.dream/apply-dream-turn
               (aethel.dream/new-dream-state {:world-seed 603})
               {:extractions [inv-ext boon-ext
                              {:axis :companion :value {:name "Sable" :role :confidant :pronouns "she/her"} :confidence :explicit}]
                :pacing :break :wake-now true :dream-outcome :beaten :prose "Break."})
          w3 (aethel.dream/wake-up d3)]
      (is (= 1 (count (:value inv-ext))))
      (is (= 1 (count (:value boon-ext))))
      (is (= 1 (count (get-in w3 [:resolved-seeds :inventory]))))
      (is (= 1 (count (get-in w3 [:resolved-seeds :boons]))))
      (is (= "she/her" (get-in w3 [:resolved-seeds :companion :pronouns])))
      ;; Verify tangible O'Doyle-compiled boons fire situationally via :active-effect-cues
      ;; (zero blind 4-turn :boon-echo spam in neutral rooms) AND named NPCs retain :visual-cue!
      (let [d-boon (aethel.dream/apply-dream-turn
                     (aethel.dream/new-dream-state {:world-seed 604})
                     {:extractions [{:axis :identity :value {:name "Lark" :age 15 :pronouns "she/her"} :confidence :explicit}
                                    {:axis :boons
                                     :value [{:id :boon/forge-grip
                                              :label "heat-proof grip"
                                              :capability "Bare hands grip scalding metal without blistering; pale frost veins spider across the knuckles."
                                              :trigger-tags #{:open-flame}
                                              :domain :materia
                                              :dice-delta 3
                                              :sensory "Your bare fingers close over blistering iron with zero sting while frost-pale veins trace across your knuckles."
                                              :tier :minor
                                              :hidden? false}]
                                     :confidence :explicit}]
                      :pacing :break :wake-now true :dream-outcome :beaten :prose "Break."})
            wbundle (aethel.dream/wake-up d-boon)
            boon-triples (filter #(= :eff/boon-0 (first %)) (:seed-facts wbundle))
            wb0 (world/new-world
                  {:epoch-min 420
                   :seed-facts (into [[:loc/room :entity/descriptor "Quiet Loft"]
                                      [:loc/room :locale/tags #{:humble-shelter}]
                                      [:loc/room :locale/materialized? true]
                                      [:loc/smithy :entity/descriptor "Stone Hearth Smithy"]
                                      [:loc/smithy :locale/tags #{:hearth :stone}]
                                      [:loc/smithy :locale/materialized? true]
                                      [:player :player/location :loc/room]
                                      [:player :identity/age 15]
                                      [:player :entity/age-years 15]
                                      [:player :player/birth-epoch-min (- 420 (* 15 world/minutes-per-year))]
                                      [:npc/pell :entity/name "Pell"]
                                      [:npc/pell :entity/descriptor "a chandler's runner of about twelve with tallow smeared on one cuff"]
                                      [:npc/pell :entity/location :loc/room]
                                      [:npc/pell :entity/status :alive]
                                      [:npc/pell :entity/pronouns "he/him"]
                                      [[:knows :player :npc/pell] :knowledge/name-known? true]
                                      [:boon/seed-0 :boon/owner :player]
                                      [:boon/seed-0 :boon/spec (first (get-in wbundle [:resolved-seeds :boons]))]]
                                     boon-triples)})
            wb-fired (:world (world/fire-rules wb0))
            wb2 (assoc wb-fired :turn 2)
            od2 (odoyle/world->session wb2)
            pkt2 (runtime/build-narrator-scene-packet od2 wb2)
            pell-entry (first (filter #(= "Pell" (:known-name %)) (:present pkt2)))
            prof0 (runtime/player-profile-summary wb2)
            ;; Move into :loc/smithy (:hearth isa :open-flame via make-hierarchy) AND advance 3 years + earn 25 coin!
            tr-smith (world/propose-transition
                       wb2
                       {:move-to :loc/smithy
                        :dt-minutes (* 3 world/minutes-per-year)
                        :advance-to-time-of-day :dusk
                        :wealth-delta 25})
            ws (:world tr-smith)
            ods (odoyle/sync-world-delta od2 wb2 ws)
            pkts (runtime/build-narrator-scene-packet ods ws)
            profs (runtime/player-profile-summary ws)]
        (is (= [:open-flame] (runtime/collect-active-locale-predicates wb2)))
        (is (not (contains? pkt2 :boon-echo)))
        (is (empty? (:active-effect-cues pkt2)))
        (is (= "a chandler's runner of about twelve with tallow smeared on one cuff" (:visual-cue pell-entry)))
        (is (= 15 (:age-years prof0)))
        (is (= :adolescent (:age-band prof0)))
        (is (= 0 (:wealth prof0)))
        (is (true? (:accepted? tr-smith)))
        ;; Transitive :hearth -> :open-flame activates :eff/boon-0 automatically!
        (is (some #(clojure.string/includes? % "frost-pale veins") (:active-effect-cues pkts)))
        (is (= :dusk (get-in pkts [:clock :time-of-day])))
        ;; Multi-year aging + conserved wealth verified!
        (is (= 18 (:age-years profs)))
        (is (= :adult (:age-band profs)))
        (is (= 25 (:wealth profs)))
        (is (= :modest (:wealth-tier profs)))
        (is (= :modest (get-in pkts [:player :wealth-tier])))))
    ;; Verify explicit :forced-awake wakes :fever-bound with :dream/beat-fever? false
    (let [df0 (aethel.dream/new-dream-state {:world-seed 602})
          df1 (aethel.dream/apply-dream-turn
                df0
                {:extractions []
                 :pacing :break
                 :wake-now true
                 :dream-outcome :forced-awake
                 :prose "You tear your eyes open before the heat can hold you."})
          woken-f (aethel.dream/wake-up df1)
          facts-set (set (:seed-facts woken-f))]
      (is (contains? facts-set [:player :player/bodily-state :fever-bound]))
      (is (contains? facts-set [:player :dream/outcome :forced-awake]))
      (is (contains? facts-set [:player :dream/beat-fever? false]))))
  (testing "Wake snap-cut enforces '* * *' divider and spoken full names resolve first-name NPCs"
    (let [narr-calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (pr-str {:extractions [{:axis :identity :value {:name "Orla"} :confidence :explicit}
                                       {:axis :station :value :commoner :confidence :explicit}]
                         :pacing :break
                         :wake-now true
                         :dream-outcome :beaten
                         :scene-label "roaring glass kiln"
                         :dream-thread "The iron damper tears free."
                         :prose "The damper breaks free in roaring amber glare."})
                :simula-weaver
                (pr-str {:id :loc/quiet-garret
                         :kind :locale
                         :descriptor "A dry sunlit garret with plain plaster beams."
                         :traits #{:safe-waking-room :humble-shelter :hearth-or-cot :companion-absent}
                         :anchors ["dry wool blanket" "dusty skylight"]
                         :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                         :npcs [{:id :npc/bram :name "Bram" :descriptor "bandy-legged watchman" :pronouns "he/him" :priorities #{:keep-peace} :companion? false}]
                         :items []
                         :predicate-verdicts []})
                :narrator-oracle
                (let [n (swap! narr-calls inc)]
                  (if (= n 1)
                    ;; First attempt omits '* * *' -> must be deterministically rejected!
                    (pr-str {:narrative "The glare fades and you wake quietly in a plain room."
                             :spoken-names []
                             :new-motifs []})
                    (pr-str {:narrative "The iron damper rips free in a roar of glare—\n\n* * *\n\nYour eyes snap open flat on your back in dry morning light, fist clutching twisted wool while a watchman says, \"Bram Tull, watch.\" Reaching for yesterday meets only a smooth blank."
                             :spoken-names ["Bram Tull"]
                             :new-motifs ["twisted wool in clenched fist"]})))
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          s0 (runtime/new-session {:world-seed 411 :llm-client mock-client :critic-enabled? true})
          o0 (runtime/open-session! s0)
          w1 (runtime/step-turn! (:session o0) "I tear the damper open.")]
      (is (true? (:ok? w1)))
      (is (= 2 (:attempts (:channel-b w1))))
      (is (clojure.string/includes? (:channel-a w1) "* * *"))
      (is (= :loc/quiet-garret (get-in w1 [:session :session/world :facts :player :player/location])))
      (is (true? (get-in w1 [:session :session/world :facts [:knows :player :npc/bram] :knowledge/name-known?])))
      (is (contains? (get-in w1 [:session :session/world :facts :npc/bram :entity/aliases]) "Bram Tull"))))
  (testing "Duplicate occupation guard blocks cloning a companion's trade and player-profile firewall strips raw dream geography"
    (let [w (world/new-world
              {:epoch-min 420
               :seed-facts [[:loc/garret :entity/descriptor "Dry chandler's garret"]
                            [:loc/garret :locale/materialized? true]
                            [:player :player/location :loc/garret]
                            [:player :dream/outcome :beaten]
                            [:player :dream/beat-fever? true]
                            [:player :dream/resolution-manner "kicked open the roaring kiln hatch into the ash-yard"]
                            [:npc/ondrey :entity/name "Ondrey"]
                            [:npc/ondrey :entity/descriptor "a rangy carter in a canvas coat with a rag-bound wrist"]
                            [:npc/ondrey :entity/location :loc/garret]
                            [:npc/ondrey :entity/status :alive]
                            [:npc/ondrey :entity/pronouns "they/them"]]})
          dup-errs (runtime/duplicate-occupation-violations
                     w
                     {:npcs [{:id :npc/bram :name "Bram" :descriptor "a long-limbed carter in a mud-hemmed cloak"}]})
          clean-errs (runtime/duplicate-occupation-violations
                       w
                       {:npcs [{:id :npc/corin :name "Corin" :descriptor "a barrel-chested cooper with tarred knuckles"}]})
          prof (runtime/player-profile-summary w)]
      (is (= 1 (count dup-errs)))
      (is (clojure.string/includes? (first dup-errs) "carter"))
      (is (empty? clean-errs))
      (is (= :beaten (get-in prof [:dream-resolution :outcome])))
      (is (nil? (get-in prof [:dream-resolution :resolution-manner])))))
  (testing "Edge-triggered effect cues fire only on activation/room-entry while keeping modifiers active, and absent-known-npcs tracks off-scene characters"
    (let [w0 (world/new-world
               {:epoch-min 420
                :seed-facts [[:loc/loft :entity/descriptor "Quiet Loft"]
                             [:loc/loft :locale/tags #{:humble-shelter}]
                             [:loc/loft :locale/materialized? true]
                             [:loc/forge :entity/descriptor "Canal Forge"]
                             [:loc/forge :locale/tags #{:forge}]
                             [:loc/forge :locale/materialized? true]
                             [:loc/chapel :entity/descriptor "Stone Chapel"]
                             [:loc/chapel :locale/tags #{:chapel}]
                             [:loc/chapel :locale/materialized? true]
                             [:player :player/location :loc/loft]
                             [:eff/boon-0 :effect/owner :player]
                             [:eff/boon-0 :effect/when [:locale-tag :open-flame]]
                             [:eff/boon-0 :effect/grants {:domain :materia :delta 3 :sensory-cue "Frost veins cool the blistering iron."}]
                             [:npc/orla :entity/name "Orla"]
                             [:npc/orla :entity/location :loc/chapel]
                             [:npc/orla :entity/status :alive]
                             [[:knows :player :npc/orla] :knowledge/name-known? true]
                             [:npc/nell :entity/name "Nell"]
                             [:npc/nell :entity/location :loc/loft]
                             [:npc/nell :entity/status :alive]
                             [[:knows :player :npc/nell] :knowledge/name-known? true]]})
          ;; Step 1: enter :loc/forge -> effect newly activates -> cue FIRES!
          w1 (:world (world/propose-transition w0 {:dt-minutes 10 :move-to :loc/forge}))
          ;; Step 2: linger in :loc/forge -> mechanical +3 stays active, sensory cue is SUPPRESSED (empty)!
          w2 (:world (world/propose-transition w1 {:dt-minutes 15}))
          ;; Step 3: move to :loc/chapel where Orla is present and Nell is absent
          w3 (:world (world/propose-transition w2 {:dt-minutes 15 :move-to :loc/chapel}))]
      (is (= ["Frost veins cool the blistering iron."] (runtime/edge-triggered-effect-cues w0 w1)))
      (is (= [:eff/boon-0] (:active-effects (world/evaluate-effects w2))))
      (is (= [] (runtime/edge-triggered-effect-cues w1 w2)))
      (is (= [{:id :npc/nell :name "Nell" :location :loc/loft}]
             (runtime/absent-known-npcs w3)))))
  (testing "Asymmetric power scale, absent-NPC pronouns, prompt lean budget (<= 42 lines), and deterministic non-wake '* * *' rejection"
    (doseq [[role cfg] runtime/runtime-role-prompts]
      (let [line-count (count (clojure.string/split-lines (:system-prompt cfg)))]
        (is (<= line-count 42) (str role " prompt exceeded 42 lines: " line-count))))
    (let [w (world/new-world
              {:epoch-min 420
               :seed-facts [[:loc/palace :entity/descriptor "Sunlit Palace Wing"]
                            [:loc/palace :locale/materialized? true]
                            [:loc/courtyard :entity/descriptor "Marble Courtyard"]
                            [:loc/courtyard :locale/materialized? true]
                            [:player :player/location :loc/palace]
                            [:player :algebra/sig {:materia 0.25 :kinturgy 0.35 :aethel 0.40 :scale 8.5}]
                            [:boon/seed-0 :boon/owner :player]
                            [:boon/seed-0 :boon/spec {:id :boon/veiled-crown :tier :op :hidden? true}]
                            [:npc/perrin :entity/name "Perrin Vask"]
                            [:npc/perrin :entity/pronouns "she/her"]
                            [:npc/perrin :entity/location :loc/courtyard]
                            [:npc/perrin :entity/status :alive]
                            [[:knows :player :npc/perrin] :knowledge/name-known? true]]})
          prof (runtime/player-profile-summary w)
          absents (runtime/absent-known-npcs w)]
      (is (= 8.5 (:power-scale prof)))
      (is (true? (:asymmetric-mastery? prof)))
      (is (true? (:hidden-boons? prof)))
      (is (= [{:id :npc/perrin :name "Perrin Vask" :location :loc/courtyard :pronouns "she/her"}]
             absents)))
    (let [narr-calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (pr-str {:code "(let [r (propose-transition! {:dt-minutes 10})] {:transition-result r :event-summary \"You inspect the marble rail.\"})"
                         :dt-minutes 10})
                :narrator-oracle
                (let [n (swap! narr-calls inc)]
                  (if (= n 1)
                    ;; Attempt 1 emits stray '* * *' on a non-wake turn -> must be deterministically rejected!
                    (pr-str {:narrative "Sun cuts the marble rail.\n\n* * *\n\nBelow, guards shift at the gate."
                             :spoken-names []
                             :new-motifs []})
                    (pr-str {:narrative "Sun cuts the marble rail as morning air stirs your sleeves.\n\nBelow in the courtyard, two guards trade quiet words beside the fountain."
                             :spoken-names []
                             :new-motifs ["sunlit marble rail"]})))
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          w0 (world/new-world
               {:epoch-min 420
                :seed-facts [[:loc/balcony :entity/descriptor "Marble Balcony"]
                             [:loc/balcony :locale/materialized? true]
                             [:player :player/location :loc/balcony]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]]})
          sess (assoc (runtime/new-session {:world-seed 55 :llm-client mock-client :critic-enabled? true})
                      :session/phase :awake
                      :session/turn 2
                      :session/world w0
                      :session/odoyle (odoyle/world->session w0))
          res (runtime/step-turn! sess "I lean over the marble rail and look down.")]
      (is (true? (:ok? res)))
      (is (= 2 (:attempts (:channel-b res))))
      (is (not (clojure.string/includes? (:channel-a res) "* * *")))))
  (testing "Outward :world-ripples + :naming-cue feed :simula-weaver, given-name collisions are blocked, and :item/descriptor items project cleanly without leaking into :present"
    (let [w0 (world/new-world
               {:epoch-min 420
                :world-seed 888
                :seed-facts [[:loc/drydock :entity/descriptor "Drydock Foundry"]
                             [:loc/drydock :locale/materialized? true]
                             [:player :player/location :loc/drydock]
                             [:player :player/station :merchant]
                             [:player :player/background "master tinkerer who founded the Drydock Foundry-School"]
                             [:tech/brass-governor :tech/status :adopted-across-harbor]
                             [:npc/corvin :entity/name "Corvin Ashe"]
                             [:npc/corvin :entity/descriptor "a soot-smudged bellfounder"]
                             [:npc/corvin :entity/location :loc/drydock]
                             [:npc/corvin :entity/status :alive]
                             [:item/heel-of-bread :item/descriptor "a dry heel of rye bread"]
                             [:item/heel-of-bread :entity/location :loc/drydock]
                             [:item/heel-of-bread :entity/status :alive]]})
          w1 (:world (world/propose-transition
                       w0
                       {:dt-minutes 60
                        :set-focus :arc/gear-standardization
                        :record-beat {:summary "Standardized brass fuse-pins spread to upriver foundries."
                                      :witnesses #{:player}
                                      :publicity :realm
                                      :arc :arc/gear-standardization}}))
          od1 (odoyle/world->session w1)
          pkt (runtime/build-narrator-scene-packet od1 w1)
          ripples (runtime/world-ripples-summary w1)
          loc-items (runtime/locale-available-items w1)
          dup-errs (runtime/duplicate-given-name-violations
                     ["Corvin Ashe"]
                     {:npcs [{:id :npc/bask :name "Corvin Bask" :descriptor "a caravan drover"}]})
          seen-ctx (atom nil)
          sim-calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (when (= :simula-weaver (:role req))
                (reset! seen-ctx (clojure.edn/read-string (:user-payload req)))
                (let [n (swap! sim-calls inc)]
                  (if (= 1 n)
                    ;; Attempt 1 collides on given name "Corvin" -> must retry!
                    (pr-str {:id :loc/upper-gate
                             :descriptor "Upper Caravan Gate"
                             :traits #{:gatehouse :trade-road}
                             :anchors ["iron weighbridge" "foundry-stamped crates"]
                             :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                             :npcs [{:id :npc/bask :name "Corvin Bask" :descriptor "a weathered drover" :pronouns "he/him" :priorities #{:earn-coin} :companion? false}]
                             :items []
                             :predicate-verdicts []})
                    (pr-str {:id :loc/upper-gate
                             :descriptor "Upper Caravan Gate"
                             :traits #{:gatehouse :trade-road}
                             :anchors ["iron weighbridge" "foundry-stamped crates"]
                             :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                             :npcs [{:id :npc/halvar :name "Daren Pell" :descriptor "a weathered drover" :pronouns "he/him" :priorities #{:earn-coin} :companion? false}]
                             :items []
                             :predicate-verdicts []}))))))
          mat-res (runtime/materialize-locale-via-simula
                    (aethel.simula/new-taxonomy {:world-seed 888})
                    w1
                    mock-client
                    {:locale-id :loc/upper-gate
                     :intent-hint "Distant caravan gate"
                     :world-seed 888})]
      ;; Bread stays out of :present (actors) and shows cleanly in :locale-items!
      (is (= 1 (count (:present pkt))))
      (is (not-any? #(= "an unfamiliar figure" (:display %)) (:present pkt)))
      (is (= [{:id :item/heel-of-bread :holder :loc/drydock :descriptor "a dry heel of rye bread"}]
             loc-items))
      ;; World ripples capture current station, layered arcs, realm beats, and macro shifts!
      (is (= :merchant (:current-station ripples)))
      (is (= :arc/gear-standardization (:foreground-focus ripples)))
      (is (= :realm (:publicity (first (:ripples ripples)))))
      (is (= {:tech/status :adopted-across-harbor} (get-in ripples [:macro-shifts :tech/brass-governor])))
      ;; Given-name collision blocked & retried cleanly, and :world-ripples + :naming-cue reached Simula!
      (is (= 1 (count dup-errs)))
      (is (true? (:ok? mat-res)))
      (is (= 2 @sim-calls))
      (is (string? (:naming-cue @seen-ctx)))
      (is (= :realm (get-in @seen-ctx [:world-ripples :ripples 0 :publicity])))))
  (testing "Silent creativity & practice modifiers, narrator mastery/exchange projection, and dream single-facet stall guard"
    (is (= 0 (runtime/creativity-modifier nil)))
    (is (= 1 (runtime/creativity-modifier :clever)))
    (is (= 2 (runtime/creativity-modifier :brilliant)))
    (is (= 3 (runtime/creativity-modifier 9)))
    ;; Verify Simula routine/agenda persistence
    (let [triples (runtime/locale-candidate->eav-triples
                    {:id :loc/yard
                     :descriptor "Smithy Yard"
                     :traits #{:forge}
                     :anchors ["cold anvil" "coal bin"]
                     :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                     :npcs [{:id :npc/daren
                             :name "Daren Pell"
                             :descriptor "broad-shouldered smith"
                             :pronouns "he/him"
                             :priorities #{:craft}
                             :routine {:morning :loc/yard :evening :loc/inn}
                             :agenda {:goal "repay the iron factor" :status :active}}]
                     :items []}
                    480 false false)
          tset (set triples)]
      (is (contains? tset [:npc/daren :npc/routine {:morning :loc/yard :evening :loc/inn}]))
      (is (contains? tset [:npc/daren :npc/agenda {:goal "repay the iron factor" :status :active}])))
    ;; Verify :mastery-cue, :active-exchange, :creativity, and :practice-facets end-to-end
    (let [seen-narr (atom nil)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (pr-str {:code "(let [r (propose-transition! {:dt-minutes 20 :practice-delta {:facet :footwork :delta 0.9 :cue \"your ankles pivot cleanly without sliding\"} :exchange {:kind :duel :opponent :npc/duelist :momentum 1 :leverage [\"sun at your back\"] :stakes \"the wagered blade\"}}) s (resolve-stakes {:action-kind :duel :contested? true :risk-level :moderate :practice-facets [:footwork] :creativity :brilliant :target-sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}})] {:transition-result r :stakes-result s :event-summary \"You feint low and turn the sun into their eyes.\"})"
                         :dt-minutes 20})
                :narrator-oracle
                (do (reset! seen-narr (clojure.edn/read-string (:user-payload req)))
                    (pr-str {:narrative "You pivot cleanly across the gravel and pull the morning sun straight into your rival's eyes.\n\nTheir blade dips a fraction too slow as you take the inner line."
                             :spoken-names []
                             :new-motifs ["gravel pivot"]}))
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/courtyard :entity/descriptor "Gravel Courtyard"]
                             [:loc/courtyard :locale/materialized? true]
                             [:player :player/location :loc/courtyard]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]
                             [:player :player/mastery {:footwork {:score 0.5 :sessions 2 :tier 0}}]]})
          sess (assoc (runtime/new-session {:world-seed 42 :llm-client mock-client :critic-enabled? true})
                      :session/phase :awake
                      :session/turn 3
                      :session/world w0
                      :session/odoyle (odoyle/world->session w0))
          res (runtime/step-turn! sess "I angle my footwork to throw the low sun into their eyes.")]
      (is (true? (:ok? res)))
      (is (= 1 (get-in res [:channel-b :stakes :practice-bonus])))
      (is (= 2 (get-in res [:channel-b :stakes :creativity-bonus])))
      (is (= "your ankles pivot cleanly without sliding" (:mastery-cue @seen-narr)))
      (is (= :pressing (get-in @seen-narr [:active-exchange :tension])))
      (is (not (contains? (:active-exchange @seen-narr) :momentum))))
    ;; Verify dream single-facet stall breaker closes a Turn-12 stuck dream cleanly!
    (let [mock-dream
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (pr-str {:extractions []
                         :offered-axes []
                         :declined-axes []
                         :pacing :linger
                         :wake-now false
                         :dream-outcome :pending
                         :scene-label "misty colonnade"
                         :dream-thread "Walking unseen down the air-steps."
                         :prose "You step quietly down the mist.\n\nA far brass bell hums beyond the arch."})
                :simula-weaver
                (pr-str {:id :loc/quiet-cell
                         :descriptor "Quiet dry loft"
                         :traits #{:humble-shelter :hearth-or-cot :unrequested-companion-free}
                         :anchors ["dry wool blanket" "dusty shutter"]
                         :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                         :npcs []
                         :items []
                         :predicate-verdicts []})
                :narrator-oracle
                (pr-str {:narrative "The mist fractures into white glare—\n\n* * *\n\nYour eyes snap open flat on your back in a dry loft, fingers clenched on coarse wool. Reaching for yesterday meets only a smooth blank."
                         :spoken-names []
                         :new-motifs ["coarse wool"]})
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          stuck-dream (assoc (aethel.dream/new-dream-state {:world-seed 99})
                             :dream/turn-count 11
                             :dream/recorded #{:identity :station :inventory :companion :aptitudes}
                             :dream/remaining #{:boons}
                             :dream/seeds {:station {:value :commoner :confidence :explicit}
                                           :companion {:value :none :confidence :explicit}
                                           :inventory {:value [] :confidence :explicit}}
                             :dream/facet-states {:identity :captured :station :captured
                                                  :inventory :captured :companion :declined
                                                  :aptitudes :captured :boons :untouched})
          sess-stuck (assoc (runtime/new-session {:world-seed 99 :llm-client mock-dream :critic-enabled? true})
                            :session/phase :fever-dream
                            :session/turn 11
                            :session/dream stuck-dream)
          woke-res (runtime/step-turn! sess-stuck "I slip cleanly through the final arch.")]
      (is (true? (:ok? woke-res)))
      (is (= :awake (:session/phase (:session woke-res))))
      (is (true? (:woke-up? (:channel-b woke-res))))))
  (testing "Living regional spine, seed-varied dream/world frames, NPC :voice projection, hidden director-only :depths, and tactical :exchange fields"
    (let [premises (into #{} (map runtime/seed-dream-premise) (range 1 30))
          frames (into #{} (map runtime/seed-world-frame) (range 1 30))]
      (is (>= (count premises) 8))
      (is (>= (count frames) 8))
      (is (not-any? #(clojure.string/includes? % "Bell-Keeper") premises)))
    (let [triples (runtime/locale-candidate->eav-triples
                    {:id :loc/vineyard-inn
                     :descriptor "Sunlit limestone courtyard inn draped in grape arbors"
                     :traits #{:inn :courtyard}
                     :anchors ["terracotta wine jugs" "sun-warmed arbor bench"]
                     :depths ["A faded ducal seal is chiseled off the cellar lintel."]
                     :region {:name "Vaelen Reach"
                              :biome-and-feel "Terraced alpine vineyard valley"
                              :nearby-districts [{:id :loc/upper-market :name "Upper Market" :vibe "boisterous"}]
                              :local-tensions ["rival vineyard estates arguing over irrigation"]
                              :culture-notes "warm banter and open-air suppers"}
                     :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                     :npcs [{:id :npc/milo
                             :name "Milo Fen"
                             :descriptor "cheerful aproned innkeeper with flour on one eyebrow"
                             :voice "fast-talking, warm, cracks jokes at his own expense"
                             :depth "quietly hides a retired courier's code-book behind the cider rack"
                             :pronouns "he/him"
                             :priorities #{:earn-coin}}]
                     :items []}
                    480 false false)
          w0 (world/new-world {:epoch-min 480
                               :seed-facts (conj triples [:player :player/location :loc/vineyard-inn])})
          w1 (:world (world/propose-transition
                       w0
                       {:dt-minutes 15
                        :exchange {:kind :debate :opponent :npc/milo :momentum -1
                                   :position "across the crowded taproom"
                                   :opponent-tell "glances twice toward the cider rack"
                                   :opening "he contradicts his own wine-cart story"
                                   :audience-lean "two merchants lean in, amused"
                                   :stakes "whether he trusts you with the back road"}}))
          od1 (odoyle/world->session w1)
          narr-pkt (runtime/build-narrator-scene-packet od1 w1)
          milo-narr (first (:present narr-pkt))
          safe-ex (world/narrator-safe-exchange w1)]
      (is (= "Vaelen Reach" (:name (runtime/world-region-summary w1))))
      (is (= ["A faded ducal seal is chiseled off the cellar lintel."]
             (runtime/current-locale-depths w1)))
      (is (= "quietly hides a retired courier's code-book behind the cider rack"
             (get-in (runtime/present-npc-depths w1) [:npc/milo :depth])))
      ;; Voice reaches narrator so NPCs sound alive; hidden :depth does NOT leak into narrator packet!
      (is (= "fast-talking, warm, cracks jokes at his own expense" (:voice milo-narr)))
      (is (not (contains? milo-narr :depth)))
      (is (not (contains? narr-pkt :locale-depths)))
      ;; Tactical exchange cues reach narrator with zero numeric momentum!
      (is (= :pressured (:tension safe-ex)))
      (is (= "glances twice toward the cider rack" (:opponent-tell safe-ex)))
      (is (= "two merchants lean in, amused" (:audience-lean safe-ex)))
      (is (not (contains? safe-ex :momentum)))))
  (testing "Top-level director :event-summary / :on-failure-summary resolution and multi-NPC vector :npc-agenda / :npc-routine transitions"
    (let [seen-narr (atom [])
          call-idx (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (let [n (swap! call-idx inc)]
                  (if (= 1 n)
                    ;; Turn 1: pure concise :code (no inner :event-summary) with vector :npc-agenda & :npc-routine for 2 NPCs
                    (pr-str {:code "(let [r (propose-transition! {:dt-minutes 10 :npc-agenda [{:npc :npc/vesna :goal \"find replacement spoke\" :status :active} {:npc :npc/jorun :goal \"collect loft rent\" :status :active}] :npc-routine [{:npc :npc/vesna :schedule {:morning :loc/loft :afternoon :loc/square}} {:npc :npc/jorun :schedule {:morning :loc/loft :evening :loc/tavern}}]})] {:transition-result r})"
                             :dt-minutes 10
                             :event-summary "Vesna grins over her ledger while Jorun taps the doorframe, reminding both of you about the afternoon market bell."})
                    ;; Turn 2: contested high-difficulty roll that deterministically fails -> must pick :on-failure-summary!
                    (pr-str {:code "(let [s (resolve-stakes {:action-kind :climb :contested? true :risk-level :high :modifiers [-20] :target-sig {:materia 0.8 :kinturgy 0.1 :aethel 0.1 :scale 9.0}}) r (propose-transition! {:dt-minutes 5})] {:transition-result r :stakes-result s})"
                             :dt-minutes 5
                             :event-summary "You vault cleanly onto the sunlit eaves."
                             :on-failure-summary "Your boot slips on wet slate and you drop hard onto the cobbles with a scraped palm."})))
                :narrator-oracle
                (let [n (count (swap! seen-narr conj (clojure.edn/read-string (:user-payload req))))]
                  (if (= 1 n)
                    (pr-str {:narrative "You take in the sunlit loft as Vesna laughs and Jorun taps the jamb.\n\nOutside, the bells of the square murmur across the valley."
                             :spoken-names []
                             :new-motifs ["sunlit loft"]})
                    (pr-str {:narrative "Your boot skids across wet slate and you drop hard onto the cobbles with a scraped palm.\n\nRainwater trickles down the eaves while you catch your breath."
                             :spoken-names []
                             :new-motifs ["wet slate"]})))
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/loft :entity/descriptor "Sunlit Kettle Loft"]
                             [:loc/loft :locale/materialized? true]
                             [:player :player/location :loc/loft]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]
                             [:npc/vesna :entity/name "Vesna Claybrook"]
                             [:npc/vesna :entity/descriptor "witty harness-mender"]
                             [:npc/vesna :entity/location :loc/loft]
                             [:npc/vesna :entity/status :alive]
                             [[:knows :player :npc/vesna] :knowledge/name-known? true]
                             [:npc/jorun :entity/name "Jorun Tallow"]
                             [:npc/jorun :entity/descriptor "economical landlord"]
                             [:npc/jorun :entity/location :loc/loft]
                             [:npc/jorun :entity/status :alive]
                             [[:knows :player :npc/jorun] :knowledge/name-known? true]]})
          sess0 (assoc (runtime/new-session {:world-seed 77 :llm-client mock-client :critic-enabled? true})
                       :session/phase :awake
                       :session/turn 2
                       :session/world w0
                       :session/odoyle (odoyle/world->session w0))
          res1 (runtime/step-turn! sess0 "I chat with Vesna and Jorun about the square.")
          w1 (:session/world (:session res1))
          res2 (runtime/step-turn! (:session res1) "I try to leap straight onto the slick roof ridge.")]
      (is (true? (:ok? res1)))
      (is (= "find replacement spoke" (get-in w1 [:facts :npc/vesna :npc/agenda :goal])))
      (is (= "collect loft rent" (get-in w1 [:facts :npc/jorun :npc/agenda :goal])))
      (is (= {:morning :loc/loft :afternoon :loc/square} (get-in w1 [:facts :npc/vesna :npc/routine])))
      (is (= {:morning :loc/loft :evening :loc/tavern} (get-in w1 [:facts :npc/jorun :npc/routine])))
      (is (= "Vesna grins over her ledger while Jorun taps the doorframe, reminding both of you about the afternoon market bell."
             (:event-summary (first @seen-narr))))
      (is (true? (:ok? res2)))
      (is (= "Your boot slips on wet slate and you drop hard onto the cobbles with a scraped palm."
             (:event-summary (second @seen-narr))))))
  (testing "Companion :voice survives dream wake-up, Simula retries on :edn-parse-error, and failed materialize-locale! never creates a ghost room"
    ;; 1. Companion :voice preserved through dream/record-choice -> dream/wake-up
    (let [d0 (aethel.dream/new-dream-state {:world-seed 512})
          d1 (aethel.dream/record-choice
               d0
               {:axis :companion
                :value {:name "Clemence Harrow"
                        :role :ally
                        :pronouns "she/her"
                        :voice "Breathless, witty, laughs in bad weather and teases about geese"}
                :confidence :explicit})
          wb (aethel.dream/wake-up d1)]
      (is (= "Breathless, witty, laughs in bad weather and teases about geese"
             (get-in wb [:resolved-seeds :companion :voice]))))
    ;; 2. Failed materialize-locale! triggers atomic rollback/retry and succeeds cleanly on retry without ghost room
    (let [sim-calls (atom 0)
          dir-calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (do (swap! dir-calls inc)
                    (pr-str {:code "(let [loc (materialize-locale! :loc/bell-yard {:hint \"Open bell yard\" :tags #{:yard}}) r (propose-transition! {:dt-minutes 8 :move-to :loc/bell-yard})] {:transition-result r :locale loc})"
                             :dt-minutes 8
                             :event-summary "You climb down the ladder into the sunlit bell yard."}))
                :simula-weaver
                (let [n (swap! sim-calls inc)]
                  ;; First 9 calls fail (exhausting materialize-locale-via-simula's 3x3 attempts on Turn attempt 1),
                  ;; then Turn attempt 2 succeeds cleanly -> proving NO ghost room was committed on attempt 1!
                  (if (<= n 9)
                    "{:id :loc/bell-yard :truncated"
                    (pr-str {:id :loc/bell-yard
                             :descriptor "Sunlit flagstone bell yard"
                             :traits #{:yard :open-air}
                             :anchors ["six cast bells" "hoist beam"]
                             :depths ["A founder's stamp hides under the seventh bell's crown."]
                             :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                             :npcs []
                             :items []
                             :predicate-verdicts []})))
                :narrator-oracle
                (pr-str {:narrative "You step down into the sunlit flagstone bell yard where six bronze bells sit beaded with dew.\n\nA hoist beam swings lazily overhead."
                         :spoken-names []
                         :new-motifs ["flagstone bell yard"]})
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/loft :entity/descriptor "Kettle Loft"]
                             [:loc/loft :locale/materialized? true]
                             [:player :player/location :loc/loft]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]]})
          sess0 (assoc (runtime/new-session {:world-seed 88 :llm-client mock-client :critic-enabled? true})
                       :session/phase :awake
                       :session/turn 2
                       :session/world w0
                       :session/odoyle (odoyle/world->session w0))
          res (runtime/step-turn! sess0 "I climb down the ladder into the bell yard.")
          w-after (:session/world (:session res))]
      (is (true? (:ok? res)))
      (is (= 2 @dir-calls))
      (is (= 10 @sim-calls))
      (is (= :loc/bell-yard (get-in w-after [:facts :player :player/location])))
      (is (true? (get-in w-after [:facts :loc/bell-yard :locale/materialized?])))
      (is (= "Sunlit flagstone bell yard" (get-in w-after [:facts :loc/bell-yard :entity/descriptor]))))
    ;; 3. Bare :move-to without explicit materialize-locale! auto-materializes using :world/region district hint + director gets :naming-cue
    (let [seen-dir (atom nil)
          seen-sim (atom nil)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (do (reset! seen-dir (clojure.edn/read-string (:user-payload req)))
                    (pr-str {:code "(let [r (propose-transition! {:dt-minutes 10 :move-to :loc/rope-walk})] {:transition-result r})"
                             :dt-minutes 10
                             :event-summary "You step out of the shed onto the Long Rope Walk."}))
                :simula-weaver
                (do (reset! seen-sim (clojure.edn/read-string (:user-payload req)))
                    (pr-str {:id :loc/rope-walk
                             :descriptor "Long Rope Walk lined with flax hurdles"
                             :traits #{:walkway :open-air}
                             :anchors ["flax hurdles" "tarred rope-reels"]
                             :depths ["Forty-one chalk notches line the eleventh arch."]
                             :algebra/sig {:materia 0.4 :kinturgy 0.3 :aethel 0.3 :scale 3.0}
                             :npcs []
                             :items []
                             :predicate-verdicts []}))
                :narrator-oracle
                (pr-str {:narrative "You step onto the Long Rope Walk as spinners clap lengths of hemp flat along the hurdles.\n\nGreen river light slides off the eleventh arch ahead."
                         :spoken-names []
                         :new-motifs ["flax hurdles"]})
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []}))))
          w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/shed :entity/descriptor "Linnet Shed"]
                             [:loc/shed :locale/materialized? true]
                             [:world/region :region/profile
                              {:name "Holbray Vale"
                               :nearby-districts [{:id :loc/rope-walk
                                                   :name "Long Rope Walk"
                                                   :vibe "tarred drying sheds and singing flax spinners"}]}]
                             [:player :player/location :loc/shed]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]]})
          sess0 (assoc (runtime/new-session {:world-seed 91 :llm-client mock-client :critic-enabled? true})
                       :session/phase :awake
                       :session/turn 4
                       :session/world w0
                       :session/odoyle (odoyle/world->session w0))
          res (runtime/step-turn! sess0 "I push the flap aside and step out onto the Long Rope Walk.")
          w-after (:session/world (:session res))]
      (is (true? (:ok? res)))
      (is (string? (:naming-cue @seen-dir)))
      (is (clojure.string/includes? (:naming-cue @seen-dir) "Vane"))
      (is (clojure.string/includes? (:intent-hint @seen-sim) "Long Rope Walk"))
      (is (true? (get-in w-after [:facts :loc/rope-walk :locale/materialized?])))
      (is (= "Long Rope Walk lined with flax hurdles" (get-in w-after [:facts :loc/rope-walk :entity/descriptor])))))
  (testing "Zero-Trust :event-summary scrubber and deterministic zero-regex epistemic & M/K/A leak gate"
    (let [w0 (world/new-world
               {:epoch-min 480
                :seed-facts [[:loc/arcade :entity/descriptor "Tessera Arcade"]
                             [:loc/arcade :locale/materialized? true]
                             [:player :player/location :loc/arcade]
                             [:player :player/posture :standing]
                             [:player :player/amnesia-locked? true]
                             [:npc/olessa :entity/name "Olessa Thrane"]
                             [:npc/olessa :entity/descriptor "a gloved seamstress"]
                             [:npc/olessa :entity/location :loc/arcade]
                             [:npc/olessa :entity/status :alive]
                             [[:knows :player :npc/olessa] :knowledge/name-known? true]
                             [:npc/hedda :entity/name "Hedda Ferrier"]
                             [:npc/hedda :entity/descriptor "A stocky cutler with a leather apron, bench crowded with blades"]
                             [:npc/hedda :entity/location :loc/arcade]
                             [:npc/hedda :entity/status :alive]
                             [:npc/mason :entity/name "Auberon Stone"]
                             [:npc/mason :entity/descriptor "A slow-moving arcade mason in a chalky coat, carrying a lever"]
                             [:npc/mason :entity/location :loc/arcade]
                             [:npc/mason :entity/status :alive]]})
          scrubbed (runtime/scrub-unintroduced-names-from-summary
                     w0
                     "Olessa Thrane watches as Hedda Ferrier drops her whetstone and Auberon sets down his stone wedge.")
          leaks-bad (runtime/deterministic-prose-leak-violations
                      w0
                      {:narrative "Hedda sets down her whetstone while aethel-fire flickers over the cold stone."
                       :spoken-names []}
                      []
                      "I inspect the culvert.")
          leaks-ok (runtime/deterministic-prose-leak-violations
                     w0
                     {:narrative "Olessa Thrane watches the stocky cutler set down her whetstone on the cold stone."
                      :spoken-names []}
                     []
                     "I inspect the culvert.")
          leaks-player-aethel (runtime/deterministic-prose-leak-violations
                                w0
                                {:narrative "You sense the faint pulse of Aethel humming beneath the flagstone."
                                 :spoken-names []}
                                []
                                "I listen for any pulse of Aethel beneath the stone.")
          narr-attempt (atom 0)
          seen-event-summary (atom nil)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :codeact-director
                (pr-str {:code "(let [r (propose-transition! {:dt-minutes 5})] {:transition-result r})"
                         :dt-minutes 5
                         :event-summary "Olessa Thrane glances toward Hedda Ferrier as the culvert stone lifts."})
                :narrator-oracle
                (let [n (swap! narr-attempt inc)]
                  (reset! seen-event-summary (:event-summary (clojure.edn/read-string (:user-payload req))))
                  (if (= 1 n)
                    ;; Attempt 1 leaks unintroduced "Hedda" & "aethel-fire" -> deterministic gate MUST catch even with rubber-stamp critic!
                    (pr-str {:narrative "Hedda lifts her head as aethel-fire shimmers along the culvert."
                             :spoken-names []
                             :new-motifs ["culvert shimmer"]})
                    (pr-str {:narrative "Olessa Thrane watches the stocky cutler with a leather apron pause mid-stroke as the culvert stone rises.\n\nCold drain air drifts up between the arches."
                             :spoken-names []
                             :new-motifs ["cold drain air"]})))
                :precommit-critic
                ;; Rubber-stamp critic always approves -> deterministic gate must still force retry!
                (pr-str {:ok? true :verdict :approve :violations []}))))
          sess0 (assoc (runtime/new-session {:world-seed 92 :llm-client mock-client :critic-enabled? true})
                       :session/phase :awake
                       :session/turn 4
                       :session/world w0
                       :session/odoyle (odoyle/world->session w0))
          res (runtime/step-turn! sess0 "I pry up the rocking flagstone.")]
      ;; Scrubber preserved known Olessa & lowercase 'stone' while replacing Hedda Ferrier & Auberon!
      (is (clojure.string/includes? scrubbed "Olessa Thrane"))
      (is (not (clojure.string/includes? scrubbed "Hedda")))
      (is (not (clojure.string/includes? scrubbed "Ferrier")))
      (is (not (clojure.string/includes? scrubbed "Auberon")))
      (is (clojure.string/includes? scrubbed "stone wedge"))
      (is (clojure.string/includes? scrubbed "the stocky cutler with a leather apron"))
      ;; Deterministic gate catches both Hedda & aethel-fire, passes clean prose & lowercase 'stone', and allows player-spoken Aethel!
      (is (= 2 (count leaks-bad)))
      (is (empty? leaks-ok))
      (is (empty? leaks-player-aethel))
      ;; End-to-end step-turn! scrubbed :event-summary AND forced retry past a rubber-stamp critic!
      (is (true? (:ok? res)))
      (is (not (clojure.string/includes? @seen-event-summary "Hedda")))
      (is (= 2 (:attempts (:channel-b res))))
      (is (= 1 (:rollbacks (:channel-b res))))
      ;; Deterministic zero-regex 6-word shingle clone detector blocks verbatim template cloning while allowing fresh continuations!
      (let [prior ["The outside line opens under your lead boot, flagstone cool through the sole. Orlen's cut kisses empty air. His bandy frame twists late, apron creaking, and your tip tags his guard clean — a whisper of blunted steel on leather."]
            cloned "You call the bait aloud and the outside line opens under your lead boot, flagstone cool through the sole. Orlen's cut kisses empty air. His bandy frame twists late, apron creaking, and your tip tags his guard clean — a whisper of blunted steel on leather."
            fresh "Orlen stops smiling this time and crowds your guard chest-to-chest, driving your heels back toward the arcade step until his pommel nearly clips your ribs."
            clone-viols (runtime/deterministic-verbatim-clone-violations prior cloned "I step inside his cut.")
            fresh-viols (runtime/deterministic-verbatim-clone-violations prior fresh "I step inside his cut.")]
        (is (= 1 (count clone-viols)))
        (is (clojure.string/includes? (first clone-viols) "Verbatim prose cloning"))
        (is (empty? fresh-viols))))))

(deftest player-name-partial-surnames-witnesses-and-script-guard-test
  (testing ":set-player-name, spoken-only :knowledge/known-as, witness-scoped :recent-beats, and non-Latin script gate"
    (let [w0 (-> (world/new-world {:seed 93})
                 (world/assert-fact :loc/loft :entity/descriptor "Sunlit fourth-terrace drying loft")
                 (world/assert-fact :loc/gate :entity/descriptor "Dusty Bell Gate square")
                 (world/assert-fact :player :player/location :loc/loft)
                 (world/assert-fact :player :identity/name "Maren")
                 (world/assert-fact :npc/ivro-cassen :entity/name "Ivro Cassen")
                 (world/assert-fact :npc/ivro-cassen :entity/descriptor "A nimble boy with chalk-dusted knees")
                 (world/assert-fact :npc/ivro-cassen :entity/location :loc/loft)
                 (world/assert-fact :npc/ivro-cassen :entity/status :alive)
                 (world/assert-fact :npc/lusine-drayer :entity/name "Lusine Drayer")
                 (world/assert-fact :npc/lusine-drayer :entity/descriptor "A quiet woman with indigo-stained fingers")
                 (world/assert-fact :npc/lusine-drayer :entity/location :loc/loft)
                 (world/assert-fact :npc/lusine-drayer :entity/status :alive)
                 (world/assert-fact :npc/hesper-quillon :entity/name "Hesper Quillon")
                 (world/assert-fact :npc/hesper-quillon :entity/descriptor "A sturdy rigger in a striped hauling cloth")
                 (world/assert-fact :npc/hesper-quillon :entity/location :loc/gate)
                 (world/assert-fact :npc/hesper-quillon :entity/status :alive)
                 (world/assert-fact :npc/secret-clerk :entity/name "Nabb Rook")
                 (world/assert-fact :npc/secret-clerk :entity/descriptor "A pinched clerk in a grey coat")
                 (world/assert-fact :npc/secret-clerk :entity/location :loc/gate)
                 (world/assert-fact :npc/secret-clerk :entity/status :alive))
          tr (world/propose-transition
               w0
               {:dt-minutes 10
                :set-player-name "Vero"
                :introduce-npcs [{:npc :npc/ivro-cassen :as "Ivro"}
                                 {:npc :npc/lusine-drayer :as "Lusine"}
                                 {:npc :npc/hesper-quillon :as "Hesper"}]
                :record-beat {:summary "Lusine showed the double-ring ledger mark in the loft."
                              :entities [:npc/lusine-drayer]
                              :witnesses #{:player :npc/lusine-drayer :npc/secret-clerk}
                              :publicity :local}})
          w1 (:world tr)
          od1 (odoyle/world->session w1)
          narr-scene (runtime/build-narrator-scene-packet od1 w1)
          ivro-entry (first (filter #(= "Ivro" (:known-name %)) (:present narr-scene)))
          absent (runtime/absent-known-npcs w1)
          beat0 (first (:recent-beats narr-scene))
          scrubbed (runtime/scrub-unintroduced-names-from-summary
                     w1 "Ivro Cassen grins while Lusine Drayer watches from the sill.")
          surname-leak (runtime/deterministic-prose-leak-violations
                         w1 {:narrative "Ivro Cassen laughs and darts toward the stairs." :spoken-names []} [] "I wave at Ivro.")
          surname-ok (runtime/deterministic-prose-leak-violations
                       w1 {:narrative "Ivro laughs and darts toward the stairs." :spoken-names []} [] "I wave at Ivro.")
          cjk-leak (runtime/deterministic-prose-leak-violations
                     w1 {:narrative "Her gaze cools into the 算-room stillness of a factor." :spoken-names []} [] "I meet her eyes.")
          latin-ok (runtime/non-latin-script-violations "Warm café steam—clean English prose." "I sip tea.")]
      ;; 1. :set-player-name persists Vero into :identity/name and narrator :player :known-name
      (is (true? (:accepted? tr)))
      (is (= "Vero" (get-in w1 [:facts :player :identity/name])))
      (is (= "Vero" (get-in narr-scene [:player :known-name])))
      ;; 2. Partial :knowledge/known-as hides unspoken surnames across scene, :id, absent-known-npcs, scrubber & leak gate
      (is (some? ivro-entry))
      (is (nil? (:id ivro-entry)))
      (is (= ["Hesper"] (mapv :name absent)))
      (is (clojure.string/includes? scrubbed "Ivro"))
      (is (clojure.string/includes? scrubbed "Lusine"))
      (is (not (clojure.string/includes? scrubbed "Cassen")))
      (is (not (clojure.string/includes? scrubbed "Drayer")))
      (is (= 1 (count surname-leak)))
      (is (clojure.string/includes? (first surname-leak) "unspoken surname 'Cassen'"))
      (is (empty? surname-ok))
      ;; 3. Witness-scoped :recent-beats carries Zero-Trust witness labels without leaking unintroduced Nabb Rook
      (is (= ["Lusine" "a bystander" "you"] (:witnesses beat0)))
      ;; 4. Non-Latin script guard blocks stray CJK glitch while passing accented Latin / em-dashes
      (is (= 1 (count cjk-leak)))
      (is (clojure.string/includes? (first cjk-leak) "Non-Latin script glitch"))
      (is (empty? latin-ok)))))

(deftest depart-npcs-reunion-and-update-locale-test
  (testing ":depart-npcs detaches companion to :loc/offscreen with :away-note, survives goodbye beat witnesses, reunites cleanly, and :update-locale refreshes room state"
    (let [w0 (-> (world/new-world {:seed 94})
                 (world/assert-fact :loc/courtyard :entity/descriptor "Cobbled inn yard with a canvas merchant wagon parked by the trough")
                 (world/assert-fact :loc/courtyard :locale/anchors ["canvas wagon" "stone trough"])
                 (world/assert-fact :loc/road :entity/descriptor "Rutted orchard lane")
                 (world/assert-fact :player :player/location :loc/courtyard)
                 (world/assert-fact :npc/ilario :entity/name "Ilario")
                 (world/assert-fact :npc/ilario :entity/descriptor "Warm-eyed apprentice in a patched woollen coat")
                 (world/assert-fact :npc/ilario :entity/location :loc/courtyard)
                 (world/assert-fact :npc/ilario :entity/status :alive)
                 (world/assert-fact :npc/ilario :companion/status :present)
                 (world/assert-fact [:knows :player :npc/ilario] :knowledge/name-known? true))
          ;; Turn A: Ilario departs south with the wagon; courtyard descriptor updates
          tr-dep (world/propose-transition
                   w0
                   {:dt-minutes 15
                    :depart-npcs [{:npc :npc/ilario :destination "south valley circuit for a month"}]
                    :update-locale {:locale :loc/courtyard
                                    :descriptor "Cobbled inn yard beside an empty hitching rail and stone water trough"
                                    :anchors ["empty hitching rail" "stone trough"]}
                    :record-beat {:summary "Ilario drove the merchant wagon south for a month."
                                  :entities [:npc/ilario]
                                  :witnesses #{:player :npc/ilario}
                                  :publicity :local}})
          w1 (:world tr-dep)
          od1 (odoyle/world->session w1)
          sum1 (odoyle/query-engine-state od1 w1)
          abs1 (runtime/absent-known-npcs w1)
          ;; Turn B: Player walks onto the orchard road — Ilario must NOT collide or reappear!
          tr-road (world/propose-transition w1 {:dt-minutes 20 :move-to :loc/road})
          w2 (:world tr-road)
          od2 (odoyle/world->session w2)
          sum2 (odoyle/query-engine-state od2 w2)
          ;; Turn C: Genuine reunion brings Ilario back into player's locale
          tr-reunion (world/propose-transition w2 {:dt-minutes 10 :move-npcs [:npc/ilario]})
          w3 (:world tr-reunion)
          od3 (odoyle/world->session w3)
          sum3 (odoyle/query-engine-state od3 w3)]
      (is (true? (:accepted? tr-dep)))
      (is (= :loc/offscreen (get-in w1 [:facts :npc/ilario :entity/location])))
      (is (= :away (get-in w1 [:facts :npc/ilario :companion/status])))
      (is (empty? (:active-companions sum1)))
      (is (= "south valley circuit for a month" (:away-note (first abs1))))
      (is (= "Cobbled inn yard beside an empty hitching rail and stone water trough"
             (get-in w1 [:facts :loc/courtyard :entity/descriptor])))
      (is (= ["empty hitching rail" "stone trough"]
             (get-in w1 [:facts :loc/courtyard :locale/anchors])))
      ;; Walking onto the road does NOT collide with off-screen Ilario
      (is (empty? (:active-companions sum2)))
      (is (empty? (:present-actors sum2)))
      ;; Reunion cleanly restores :companion/status :present and clears :npc/away-note
      (is (= [:npc/ilario] (:active-companions sum3)))
      (is (nil? (get-in w3 [:facts :npc/ilario :npc/away-note]))))))
