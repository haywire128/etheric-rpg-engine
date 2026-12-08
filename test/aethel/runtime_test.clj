(ns aethel.runtime-test
  "End-to-end JVM runtime tests verifying authentic Babashka SCI sandboxing,
  O'Doyle RETE sync, fever-dream -> Simula Double-Critic waking handoff,
  atomic rollback on Critic/sandbox failures, and Invariants #9, #10, #11."
  (:require [clojure.edn]
            [clojure.test :refer [deftest is testing]]
            [aethel.codeact :as codeact]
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
          s0 (runtime/new-session {:llm-client mock-client :world-seed 77})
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
