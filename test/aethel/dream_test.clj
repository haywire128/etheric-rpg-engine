(ns aethel.dream-test
  "Verification suite for the pure fever-dream genesis state machine and
  Invariant #9 seed entailment compiler, including exhaustive 64-subset sweeps,
  adversarial boundary guards, spec validation, and generative laws."
  (:require [clojure.set :as set]
            [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.dream :as core]))

(deftest new-dream-state-defaults-and-custom-seed-test
  (testing "nil, 0-arity, empty, and custom seeds produce valid initial state"
    (let [s-nil (core/new-dream-state nil)
          s-zero (core/new-dream-state)
          s-empty (core/new-dream-state {})
          s-custom (core/new-dream-state {:world-seed 9001})
          s-neg (core/new-dream-state {:world-seed -777})]
      (is (= s-nil s-zero))
      (is (= s-nil s-empty))
      (is (= :dreaming (:dream/phase s-nil)))
      (is (= 1 (:dream/beat s-nil)))
      (is (= #{} (:dream/recorded s-nil)))
      (is (= core/all-axes (:dream/remaining s-nil)))
      (is (= {} (:dream/seeds s-nil)))
      (is (= 1.0 (:dream/fever-intensity s-nil)))
      (is (= 42 (:dream/world-seed s-nil)))
      (is (= [] (:dream/history s-nil)))
      (is (= 9001 (:dream/world-seed s-custom)))
      (is (= -777 (:dream/world-seed s-neg)))
      (is (s/valid? ::core/dream-state s-nil))
      (is (s/valid? ::core/dream-state s-custom))
      (is (s/valid? ::core/dream-state s-neg)))))

(deftest beat-cue-progression-and-filtering-test
  (testing "beat-cue filters remaining axes and tracks readiness cleanly"
    (let [s1 (core/new-dream-state {:world-seed 7})
          c1 (core/beat-cue s1)]
      (is (s/valid? ::core/beat-cue-packet c1))
      (is (= 1 (:beat c1)))
      (is (= :kinturgy (:motif-axis c1)))
      (is (= [:identity] (:target-axes c1)))
      (is (false? (:ready-to-wake? c1)))
      (is (pos? (count (:sensory-palette c1))))
      (let [s2 (core/record-choice s1 {:axis :identity
                                       :value {:name "Mira" :age 22 :pronouns "she/her"}
                                       :confidence :explicit})
            c2 (core/beat-cue s2)
            s2-half (core/record-choice s2 {:axis :station
                                            :value :commoner
                                            :confidence :explicit})
            c2-half (core/beat-cue s2-half)]
        (is (= 2 (:beat c2)))
        (is (= [:station :inventory] (:target-axes c2)))
        (is (= 2 (:beat c2-half)))
        (is (= [:inventory] (:target-axes c2-half)))
        (is (false? (:ready-to-wake? c2-half))))
      (let [rushed (core/apply-dream-turn s1 {:extractions []
                                              :wake-now true
                                              :prose "Cold linen shocks your skin."})
            c-rushed (core/beat-cue rushed)]
        (is (true? (:ready-to-wake? c-rushed)))))))

(deftest record-choice-precedence-and-beat-skipping-test
  (testing "higher confidence is never overwritten and filled beats are skipped"
    (let [s0 (core/new-dream-state {:world-seed 12})
          s1 (core/record-choice s0 {:axis :identity
                                     :value {:name "Rowan" :age 28 :pronouns "he/him"}
                                     :confidence :explicit})
          s2 (core/record-choice s1 {:axis :identity
                                     :value {:name "Ghost" :age 99 :pronouns "they/them"}
                                     :confidence :default})
          s3 (core/record-choice s2 {:axis :identity
                                     :value "vague shadow"
                                     :confidence :impression})
          s4 (core/record-choice s3 {:axis :identity
                                     :value {:name "Alden" :age 29 :pronouns "he/him"}
                                     :confidence :explicit})]
      (is (= "Rowan" (get-in s2 [:dream/seeds :identity :value :name])))
      (is (= :explicit (get-in s2 [:dream/seeds :identity :confidence])))
      (is (= "Rowan" (get-in s3 [:dream/seeds :identity :value :name])))
      (is (= "Alden" (get-in s4 [:dream/seeds :identity :value :name]))))
    (let [s0 (core/new-dream-state {:world-seed 12})
          s1 (core/record-choice s0 {:axis :identity :value "Sera" :confidence :explicit})
          s2 (core/record-choice s1 {:axis :companion :value :none :confidence :explicit})
          s3 (core/record-choice s2 {:axis :station :value :gentry :confidence :explicit})
          s4 (core/record-choice s3 {:axis :inventory :value [:locket] :confidence :explicit})]
      (is (= 2 (:dream/beat s1)))
      (is (= 0.85 (:dream/fever-intensity s1)))
      (is (= 2 (:dream/beat s2)))
      (is (= 4 (:dream/beat s4)))
      (is (= 0.55 (:dream/fever-intensity s4))))))

(deftest apply-dream-turn-four-paths-test
  (testing "one-shot dump, impression, skip-through, and rush-wake all work cleanly"
    (let [s0 (core/new-dream-state {:world-seed 33})
          dump-state
          (core/apply-dream-turn
            s0
            {:extractions [{:axis :identity :value {:name "Kael" :age 31 :pronouns "he/him"} :confidence :explicit}
                           {:axis :station :value :merchant :confidence :explicit}
                           {:axis :inventory :value [:brass-compass] :confidence :explicit}
                           {:axis :companion :value :none :confidence :explicit}
                           {:axis :boons :value [] :confidence :explicit}
                           {:axis :aptitudes :value {:trade 2} :confidence :explicit}]
             :wake-now false
             :prose "All at once the fever breaks into clarity."})]
      (is (= :ready-to-wake (:dream/phase dump-state)))
      (is (= 5 (:dream/beat dump-state)))
      (is (= 0.35 (:dream/fever-intensity dump-state)))
      (is (= #{} (:dream/remaining dump-state)))
      (is (= 1 (count (:dream/history dump-state)))))
    (let [s0 (core/new-dream-state {:world-seed 33})
          skipped (reduce (fn [acc prose]
                            (core/apply-dream-turn acc {:extractions []
                                                        :wake-now false
                                                        :prose prose}))
                          s0
                          ["Heat." "Weight." "Silence." "Stillness."])]
      (is (= 5 (:dream/beat skipped)))
      (is (= 0.35 (:dream/fever-intensity skipped)))
      (is (= :ready-to-wake (:dream/phase skipped)))
      (is (= 4 (count (:dream/history skipped)))))
    (let [s0 (core/new-dream-state {:world-seed 33})
          imp-state (core/apply-dream-turn
                      s0
                      {:extractions [{:axis :identity :value "weathered face" :confidence :impression}
                                     {:axis :station :value :silk :confidence :impression}
                                     {:axis :inventory :value "warm silver coin" :confidence :impression}]
                       :wake-now true
                       :prose "Half-formed images drift away."})
          woken (core/wake-up imp-state)]
      (is (= :awake (:dream/phase woken)))
      (is (= :gentry (get-in woken [:resolved-seeds :station])))
      (is (seq (get-in woken [:resolved-seeds :inventory])))
      (is (some #{[:player :player/known-self #{}]} (:seed-facts woken))))))

(deftest compile-entailments-invariant-9-test
  (testing "Invariant #9 station, exile, companion, inventory, and hidden boon rules"
    (let [noble-ent (core/compile-entailments {:station :noble})
          alley-scene #{:alley :unattended}
          noble-scene #{:private-quarters :fine-linens :dedicated-attendant}]
      (is (= #{:private-quarters :fine-linens :dedicated-attendant}
             (:must-satisfy noble-ent)))
      (is (= #{:alley :straw-mat :unattended}
             (:must-forbid noble-ent)))
      (is (seq (set/intersection alley-scene (:must-forbid noble-ent))))
      (is (set/subset? (:must-satisfy noble-ent) noble-scene))
      (is (empty? (set/intersection noble-scene (:must-forbid noble-ent)))))
    (let [exiled-map (core/compile-entailments {:station {:rank :noble :exiled? true}})
          exiled-top (core/compile-entailments {:station :noble :exiled? true})
          merchant (core/compile-entailments {:station :merchant})
          gentry (core/compile-entailments {:station :gentry})
          commoner (core/compile-entailments {:station :commoner})
          destitute (core/compile-entailments {:station :destitute})
          urchin (core/compile-entailments {:station :urchin})]
      (is (= #{:rough-shelter :sign-of-former-rank} (:must-satisfy exiled-map)))
      (is (= #{:palace-suite} (:must-forbid exiled-map)))
      (is (= exiled-map exiled-top))
      (is (= #{:clean-chamber :woven-bedding :attendant-present} (:must-satisfy merchant)))
      (is (= #{:alley :gutter} (:must-forbid merchant)))
      (is (= merchant gentry))
      (is (= #{:humble-shelter :hearth-or-cot} (:must-satisfy commoner)))
      (is (= #{:palace-suite} (:must-forbid commoner)))
      (is (= #{:rough-shelter} (:must-satisfy destitute)))
      (is (= #{:silk-canopy :noble-retinue} (:must-forbid destitute)))
      (is (= destitute urchin)))
    (let [full-ent (core/compile-entailments
                     {:station :noble
                      :companion {:name "Lyra" :role :warden}
                      :inventory [:signet-ring]
                      :boons [{:id :veiled-spark :hidden? true}]})
          none-ent (core/compile-entailments {:station :commoner
                                              :companion :none
                                              :inventory []
                                              :boons []})]
      (is (contains? (:must-satisfy full-ent) :companion-physically-present))
      (is (contains? (:must-forbid full-ent) :companion-absent))
      (is (contains? (:must-satisfy full-ent) :keepsake-within-reach))
      (is (contains? (:must-forbid full-ent) :empty-handed-wake))
      (is (contains? (:must-satisfy full-ent) :dormant-boon-concealed))
      (is (contains? (:must-forbid full-ent) :unprovoked-persecution))
      (is (empty? (set/intersection (:must-satisfy full-ent) (:must-forbid full-ent))))
      (is (contains? (:must-forbid none-ent) :unrequested-companion))
      (is (not (contains? (:must-satisfy none-ent) :companion-physically-present))))))

(deftest exhaustive-64-axis-subsets-wake-up-test
  (testing "all 2^6 = 64 optional axis subsets wake cleanly with all invariants"
    (let [ordered-axes [:identity :station :inventory :companion :boons :aptitudes]
          sample-extractions
          {:identity {:axis :identity :value {:name "Sera" :age 26 :pronouns "she/her"} :confidence :explicit}
           :station {:axis :station :value :noble :confidence :explicit}
           :inventory {:axis :inventory :value [:silver-locket] :confidence :explicit}
           :companion {:axis :companion :value {:name "Orin" :role :scout} :confidence :explicit}
           :boons {:axis :boons :value [{:id :hidden-flame :tier :major :hidden? true :affinity :kinturgy}] :confidence :explicit}
           :aptitudes {:axis :aptitudes :value {:kinturgy 2 :lore 1} :confidence :explicit}}]
      (doseq [mask (range 64)]
        (let [chosen (into #{} (keep-indexed
                                 (fn [i ax] (when (bit-test mask i) ax))
                                 ordered-axes))
              st (reduce (fn [acc ax]
                           (core/record-choice acc (get sample-extractions ax)))
                         (core/new-dream-state {:world-seed (+ 100 mask)})
                         chosen)
              bundle (core/wake-up st)
              sig (:player-sig bundle)
              facts-set (set (:seed-facts bundle))
              ent (:entailments bundle)
              companion-facts (filter #(= "companion" (namespace (second %)))
                                      (:seed-facts bundle))]
          (is (= :awake (:dream/phase bundle)))
          (is (s/valid? ::core/wake-bundle bundle))
          (is (contains? facts-set [:player :player/amnesia-locked? true]))
          (is (contains? facts-set [:player :player/bodily-state :fever-weak]))
          (is (contains? facts-set [:player :entity/posture :lying]))
          (is (contains? facts-set [:player :player/knows-algebra-terms? false]))
          (is (contains? facts-set [:player :player/known-self
                                    (if (contains? chosen :identity) #{:name} #{})]))
          (is (and (> (:materia sig) 0.0)
                   (> (:kinturgy sig) 0.0)
                   (> (:aethel sig) 0.0)))
          (is (<= (Math/abs (- (+ (:materia sig) (:kinturgy sig) (:aethel sig)) 1.0))
                  1.0e-9))
          (is (<= 1.0 (:scale sig) 10.0))
          (is (empty? (set/intersection (:must-satisfy ent) (:must-forbid ent))))
          (is (pos? (count (:seed-facts bundle))))
          (if (contains? chosen :companion)
            (is (pos? (count companion-facts)))
            (do
              (is (= :none (get-in bundle [:resolved-seeds :companion])))
              (is (contains? (:must-forbid ent) :unrequested-companion))
              (is (empty? companion-facts)))))))))

(deftest wake-up-determinism-boons-and-companion-guard-test
  (testing "world-seed determinism, OP boon scaling to 9.0, and zero unrequested companions"
    (let [s-a (core/new-dream-state {:world-seed 5150})
          s-b (core/new-dream-state {:world-seed 5150})
          w-a (core/wake-up s-a)
          w-b (core/wake-up s-b)]
      (is (= w-a w-b))
      (is (= 3.0 (get-in w-a [:player-sig :scale])))
      (is (= :none (get-in w-a [:resolved-seeds :companion])))
      (is (empty? (filter #(= :companion-0 (first %)) (:seed-facts w-a)))))
    (let [op-state (-> (core/new-dream-state {:world-seed 77})
                       (core/record-choice
                         {:axis :boons
                          :value [{:id :solar-crown :tier :op :op? true :hidden? false :affinity :kinturgy}]
                          :confidence :explicit}))
          op-woken (core/wake-up op-state)]
      (is (= 9.0 (get-in op-woken [:player-sig :scale])))
      (is (s/valid? ::core/player-sig (:player-sig op-woken))))
    (let [no-name-state (-> (core/new-dream-state {:world-seed 77})
                            (core/record-choice
                              {:axis :identity
                               :value {:age 35 :pronouns "they/them"}
                               :confidence :explicit}))
          woken (core/wake-up no-name-state)]
      (is (some #{[:player :player/known-self #{}]} (:seed-facts woken))))))

(deftest adversarial-invalid-inputs-and-post-wake-guards-test
  (testing "malformed inputs, non-finite numbers, and post-awake mutations fail closed"
    (let [valid-state (core/new-dream-state {:world-seed 1})
          awake-bundle (core/wake-up valid-state)]
      (is (thrown? clojure.lang.ExceptionInfo (core/new-dream-state "bad")))
      (is (thrown? clojure.lang.ExceptionInfo (core/new-dream-state {:world-seed "42"})))
      (is (thrown? clojure.lang.ExceptionInfo (core/new-dream-state {:world-seed 3.14})))
      (is (thrown? clojure.lang.ExceptionInfo (core/beat-cue nil)))
      (is (thrown? clojure.lang.ExceptionInfo (core/beat-cue awake-bundle)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice nil {:axis :identity :value "A" :confidence :explicit})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice awake-bundle {:axis :identity :value "A" :confidence :explicit})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice valid-state {:axis :unknown :value 1 :confidence :explicit})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice valid-state {:axis :identity :value "A" :confidence :bogus})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice valid-state {:axis :aptitudes :value {:heat Double/NaN} :confidence :explicit})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/record-choice valid-state {:axis :aptitudes :value {:heat Double/POSITIVE_INFINITY} :confidence :explicit})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/apply-dream-turn valid-state {:extractions :not-a-seq :prose "ok"})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/apply-dream-turn valid-state {:extractions [] :prose 123})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/apply-dream-turn awake-bundle {:extractions [] :prose "too late"})))
      (is (thrown? clojure.lang.ExceptionInfo (core/wake-up nil)))
      (is (thrown? clojure.lang.ExceptionInfo (core/wake-up awake-bundle)))
      (is (thrown? clojure.lang.ExceptionInfo (core/compile-entailments nil)))
      (is (thrown? clojure.lang.ExceptionInfo (core/compile-entailments {:station :emperor}))))))

(deftest spec-contracts-validation-test
  (testing "all domain outputs conform strictly to registered clojure.spec schemas"
    (let [s0 (core/new-dream-state {:world-seed 2026})
          c0 (core/beat-cue s0)
          s1 (core/apply-dream-turn
               s0
               {:extractions [{:axis :identity :value {:name "Tamsin" :age 27 :pronouns "she/her"} :confidence :explicit}
                              {:axis :station :value {:rank :noble :exiled? true} :confidence :explicit}]
                :wake-now false
                :prose "A tarnished crest gleams beside rough wool."})
          bundle (core/wake-up s1)
          ent (core/compile-entailments (:resolved-seeds bundle))]
      (is (s/valid? ::core/dream-state s0))
      (is (s/valid? ::core/beat-cue-packet c0))
      (is (s/valid? ::core/dream-state s1))
      (is (s/valid? ::core/entailments ent))
      (is (s/valid? ::core/player-sig (:player-sig bundle)))
      (is (s/valid? ::core/seed-facts (:seed-facts bundle)))
      (is (s/valid? ::core/wake-bundle bundle)))))

(deftest generative-precedence-and-waking-invariants-prop-test
  (testing "generative laws: confidence precedence, monotonic beat/fever, and wake invariants"
    (let [axis-gen (gen/elements (vec core/all-axes))
          conf-gen (gen/elements [:default :impression :explicit])
          val-gen (gen/elements [nil
                                 :noble
                                 :merchant
                                 :commoner
                                 :destitute
                                 :none
                                 :silk
                                 {:name "Vesper" :age 25 :pronouns "they/them"}
                                 [{:id :spark :tier :minor :hidden? true}]
                                 {:kinturgy 2}])
          result
          (tc/quick-check
            40
            (prop/for-all [seed gen/int
                           axes (gen/vector axis-gen 0 12)
                           vals (gen/vector val-gen 12 12)
                           confs (gen/vector conf-gen 12 12)]
              (let [extractions (mapv (fn [ax v c]
                                        {:axis ax :value v :confidence c})
                                      axes vals confs)
                    s0 (core/new-dream-state {:world-seed seed})
                    steps (reductions core/record-choice s0 extractions)
                    final-st (last steps)
                    beats (map :dream/beat steps)
                    fevers (map :dream/fever-intensity steps)
                    conf-never-downgraded?
                    (every?
                      (fn [[prev next-st]]
                        (every?
                          (fn [[ax entry]]
                            (>= (get core/confidence-rank
                                     (get-in next-st [:dream/seeds ax :confidence]))
                                (get core/confidence-rank (:confidence entry))))
                          (:dream/seeds prev)))
                      (partition 2 1 steps))
                    w1 (core/wake-up final-st)
                    w2 (core/wake-up final-st)
                    sig (:player-sig w1)
                    ent (:entailments w1)]
                (and conf-never-downgraded?
                     (apply <= beats)
                     (apply >= fevers)
                     (= w1 w2)
                     (= :awake (:dream/phase w1))
                     (s/valid? ::core/wake-bundle w1)
                     (some #{[:player :player/amnesia-locked? true]} (:seed-facts w1))
                     (empty? (set/intersection (:must-satisfy ent) (:must-forbid ent)))
                     (> (:materia sig) 0.0)
                     (> (:kinturgy sig) 0.0)
                     (> (:aethel sig) 0.0)
                     (<= (Math/abs (- (+ (:materia sig) (:kinturgy sig) (:aethel sig)) 1.0))
                         1.0e-9)
                     (<= 1.0 (:scale sig) 10.0)))))]
      (is (:pass? result) (pr-str result)))))

(deftest tangible-boon-compiles-into-odoyle-effect-triples-test
  (testing "Rich dream boons with :trigger-tags preserve capability metadata and emit live :eff/boon-* triples"
    (let [d0 (core/new-dream-state {:world-seed 909})
          d1 (core/record-choice
               d0
               {:axis :boons
                :value [{:id :boon/forge-grip
                         :label "heat-proof grip"
                         :capability "Grip scalding iron bare-handed without blistering; frost-pale veins trace the knuckles."
                         :trigger-tags [:open-flame :forge]
                         :domain :materia
                         :dice-delta 3
                         :sensory "Your bare hand closes around glowing iron with zero sting while pale frost veins spider across your knuckles."
                         :tier :minor
                         :hidden? false}]
                :confidence :explicit})
          woken (core/wake-up d1)
          boon (first (get-in woken [:resolved-seeds :boons]))
          facts-map (reduce (fn [m [e a v]] (assoc-in m [e a] v)) {} (:seed-facts woken))]
      (is (= #{:open-flame :forge} (:trigger-tags boon)))
      (is (= 3 (:dice-delta boon)))
      (is (= :materia (:domain boon)))
      (is (s/valid? ::core/wake-bundle woken))
      (is (= :player (get-in facts-map [:eff/boon-0 :effect/owner])))
      (is (= [:any-of [:locale-tag :forge] [:locale-tag :open-flame]]
             (get-in facts-map [:eff/boon-0 :effect/when])))
      (is (= {:domain :materia
              :delta 3
              :sensory-cue "Your bare hand closes around glowing iron with zero sting while pale frost veins spider across your knuckles."}
             (get-in facts-map [:eff/boon-0 :effect/grants])))))
  (testing "Ubiquitous building tags are stripped from boon :trigger-tags and partial :identity updates merge cleanly"
    (let [d0 (core/new-dream-state {:world-seed 911})
          d1 (core/record-choice d0 {:axis :identity :value "Bram" :confidence :explicit})
          d2 (core/record-choice d1 {:axis :identity :value {:age 15 :pronouns "he/him"} :confidence :explicit})
          d3 (core/record-choice
               d2
               {:axis :boons
                :value [{:id :boon/stone-song
                         :label "Stone-song"
                         :trigger-tags #{:load-bearing :timber :stone :iron :structural :fracture}
                         :domain :aethel
                         :dice-delta 3
                         :sensory "A clear note rings in your jaw over a failing span."
                         :tier :minor
                         :hidden? false}
                        {:id :boon/only-ambient
                         :label "Only ambient"
                         :trigger-tags #{:stone :timber :indoor}
                         :tier :minor
                         :hidden? false}]
                :confidence :explicit})
          woken (core/wake-up d3)
          ident (get-in woken [:resolved-seeds :identity])
          boons (get-in woken [:resolved-seeds :boons])
          eff-eids (into #{} (keep #(when (= "eff" (namespace (first %))) (first %))) (:seed-facts woken))]
      (is (= "Bram" (:name ident)))
      (is (= 15 (:age ident)))
      (is (= "he/him" (:pronouns ident)))
      (is (= #{:load-bearing :fracture} (:trigger-tags (first boons))))
      (is (nil? (:trigger-tags (second boons))))
      (is (= #{:eff/boon-0} eff-eids))))
  (testing "Abstract dream cues avoid class-bias, :royal maps to :noble entailments, and apex aptitudes or impression OP boons cross asymmetric scale >= 7.0"
    (let [all-cues (mapcat :sensory-palette (vals core/beat-sensory-cues))]
      (is (not-any? #(or (clojure.string/includes? % "tarnished brass")
                         (clojure.string/includes? % "dry straw")
                         (clojure.string/includes? % "mattress"))
                    all-cues)))
    (let [royal-st (-> (core/new-dream-state {:world-seed 404})
                       (core/record-choice
                         {:axis :station
                          :value {:rank :royal :label "second-born prince feigning frailty"}
                          :confidence :explicit})
                       (core/record-choice
                         {:axis :aptitudes
                          :value {:statecraft {:level 5 :affinity :aethel}
                                  :bladework {:level 5 :affinity :kinturgy}}
                          :confidence :explicit})
                       (core/record-choice
                         {:axis :boons
                          :value [{:id :boon/still-sovereign
                                   :label "Sovereign Stillness"
                                   :tier :mythic
                                   :hidden? true
                                   :affinity :aethel}]
                          :confidence :impression}))
          woken (core/wake-up royal-st)]
      (is (= :noble (get-in woken [:resolved-seeds :station :rank])))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :private-quarters))
      (is (contains? (get-in woken [:entailments :must-satisfy]) :dormant-boon-concealed))
      (is (>= (get-in woken [:player-sig :scale]) 7.0))
      (is (s/valid? ::core/wake-bundle woken)))))
