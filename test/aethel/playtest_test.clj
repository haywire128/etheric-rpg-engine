(ns aethel.playtest-test
  "Verification suite for the pure playtest engine, 256-seed genesis matrix, 10 archetypes, 11-invariant oracle, fault rollback, and deterministic replay."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.playtest :as core]))

(s/fdef sample-valid-turn-record
  :args (s/cat)
  :ret ::core/turn-record)

(defn- ^:pure sample-valid-turn-record
  "Constructs a clean baseline turn record for targeted oracle violation tests."
  []
  (let [s0 (core/init-session (first (core/archetype-scenarios)))
        r1 (core/step-playtest-turn s0 {:text "Wake cleanly." :intent :explore :clock-delta 0 :fault-mode :none} {})
        s1 (:session r1)
        prev (dissoc s1 :event-log)
        r2 (core/step-playtest-turn s1 {:text "Explore ridge." :intent :explore :clock-delta 15 :fault-mode :none} {})
        s2 (:session r2)
        next-snap (dissoc s2 :event-log)]
    {:turn (:turn next-snap)
     :prev-state prev
     :next-state next-snap
     :projection-facts #{(:zone next-snap) (:player/foreground-focus next-snap)}
     :authorized-facts #{(:zone next-snap) (:player/foreground-focus next-snap)}
     :authorized-changes #{}
     :narrator {:narrator-id (:narrator-id next-snap) :voice-count 1
                :pronouns (:pronouns next-snap) :emitted-pronouns (:pronouns next-snap)}
     :friction {:binding-folly-applied? false :risk-action? false :motifs-used [:motif/fresh-horizon] :motif-cooldown 3}
     :simula-proposals []
     :fault-report {:injected-fault :none :attempts 0 :rolled-back? false
                    :recovered? true :rollback-state-identical? true :leaked-error-tokens #{}}
     :clock {:delta-minutes 15 :inflection-triggered? false :halted-for-inflection? false}
     :turn-one-entailments {:required-axes (:active-axes next-snap) :satisfied-axes (:entailments next-snap)}
     :focus-verdict {:active-focus (:player/foreground-focus next-snap)
                     :scene-focus (:player/foreground-focus next-snap)
                     :hijacked-by-dormant? false :dormant-arcs-activated #{}}
     :conditional-verdict {:zone (:zone next-snap) :fired-effect-ids #{}
                           :sensory-cues #{} :hierarchy (:locale-hierarchy next-snap)}
     :channel-a (:channel-a r2)
     :channel-b (:channel-b r2)}))

(deftest genesis-matrix-256-coverage-test
  (testing "build-genesis-matrix produces 256 distinct specs and every seed wakes passing Inv #9"
    (let [matrix (core/build-genesis-matrix)]
      (is (= 256 (count matrix)))
      (is (= 256 (count (set (map :seed-id matrix)))))
      (is (= 256 (count (set (map :world-seed matrix)))))
      (is (= (set (range 64)) (set (map :axis-mask matrix))))
      (is (= #{:explicit :impression :skip :one-shot} (set (map :input-mode matrix))))
      (is (every? (fn [spec]
                    (let [res (core/step-playtest-turn (core/init-session spec)
                                                       (first (:scripted-turns spec))
                                                       {})]
                      (and (:ok? (:audit res))
                           (= :awake (:phase (:session res)))
                           (= (:active-axes spec) (:entailments (:session res))))))
                  matrix)))))

(deftest archetypes-10-and-11-invariants-test
  (testing "all 10 canonical archetypes execute cleanly and satisfy Inv #6, Inv #10, and Inv #11"
    (let [scenarios (core/archetype-scenarios)
          ids (set (map :archetype-id scenarios))]
      (is (= 10 (count scenarios)))
      (is (= #{:archetype/full-skip :archetype/one-shot :archetype/op-prodigy
               :archetype/humble-merchant :archetype/romance-climber :archetype/family-builder
               :archetype/nation-builder :archetype/chaotic-gremlin
               :archetype/cozy-op-refuser :archetype/hallowed-cemetery-t500}
             ids))
      (doseq [arch scenarios]
        (let [final (reduce (fn [acc turn-in]
                              (let [out (core/step-playtest-turn (:session acc) turn-in {})]
                                (is (:ok? (:audit out)) (str "Archetype failed: " (:archetype-id arch)))
                                (is (= [1 2 3 4 5 6 7 8 9 10 11] (:invariants-checked (:audit out))))
                                (is (<= (:context-fact-count (:session out)) core/context-fact-ceiling))
                                out))
                            {:session (core/init-session arch)}
                            (:scripted-turns arch))]
          (when (= :archetype/cozy-op-refuser (:archetype-id arch))
            (is (= :focus/cozy-hearth (:player/foreground-focus (:session final))))
            (is (= #{:arc/dormant-dragon-war :arc/dormant-crown-crisis} (:dormant-arcs (:session final)))))
          (when (= :archetype/hallowed-cemetery-t500 (:archetype-id arch))
            (is (>= (:turn (:session final)) 500))
            (is (= :locale/cemetery (:zone (:session final))))
            (is (contains? (:fired-effect-ids (:channel-b final)) :effect/hallowed-blade))
            (is (string/includes? (:channel-a final) "silver-resonance"))
            (is (<= (:context-fact-count (:session final)) core/context-fact-ceiling))))))))

(deftest oracle-negative-invariants-1-to-6-test
  (testing "audit-turn-invariants detects structured violations across invariants 1 through 6"
    (let [base (sample-valid-turn-record)
          inv1 (core/audit-turn-invariants (assoc base :projection-facts #{:fact/hallucinated-npc}))
          inv2 (core/audit-turn-invariants (-> base
                                               (assoc-in [:next-state :zone] :locale/crypt)
                                               (assoc-in [:conditional-verdict :zone] :locale/crypt)))
          inv3 (core/audit-turn-invariants (assoc-in base [:narrator :voice-count] 2))
          inv4a (core/audit-turn-invariants (assoc-in base [:friction :risk-action?] true))
          inv4b (core/audit-turn-invariants (-> base
                                                (assoc-in [:prev-state :motif-history :motif/fresh-horizon] 1)
                                                (assoc-in [:friction :motifs-used] [:motif/fresh-horizon])))
          inv5 (core/audit-turn-invariants (assoc base :simula-proposals [{:node-id :simula/bad-node
                                                                           :critic-a-approved? true
                                                                           :critic-b-approved? false
                                                                           :committed? true}]))
          inv6 (core/audit-turn-invariants (assoc-in base [:next-state :context-fact-count] 65))]
      (is (:ok? (core/audit-turn-invariants base)))
      (is (= [1] (mapv :invariant (:failures inv1))))
      (is (= [2] (mapv :invariant (:failures inv2))))
      (is (= [3] (mapv :invariant (:failures inv3))))
      (is (= [4] (mapv :invariant (:failures inv4a))))
      (is (= [4] (mapv :invariant (:failures inv4b))))
      (is (= [5] (mapv :invariant (:failures inv5))))
      (is (= [6] (mapv :invariant (:failures inv6)))))))

(deftest oracle-negative-invariants-7-to-11-test
  (testing "audit-turn-invariants detects structured violations across invariants 7 through 11"
    (let [base (sample-valid-turn-record)
          inv7 (core/audit-turn-invariants (assoc base :channel-a "Raw ExceptionInfo leaked to prose."))
          inv8a (core/audit-turn-invariants (assoc-in base [:clock :delta-minutes] -5))
          inv8b (core/audit-turn-invariants (assoc base :clock {:delta-minutes 15 :inflection-triggered? true :halted-for-inflection? false}))
          inv9 (core/audit-turn-invariants (-> base
                                               (assoc :turn 1)
                                               (assoc :turn-one-entailments {:required-axes #{:identity :boons}
                                                                             :satisfied-axes #{:identity}})))
          inv10 (core/audit-turn-invariants (assoc-in base [:focus-verdict :hijacked-by-dormant?] true))
          inv11 (core/audit-turn-invariants (-> base
                                                (assoc-in [:next-state :zone] :locale/cemetery)
                                                (assoc-in [:next-state :conditional-effects]
                                                          [{:id :effect/hallowed-blade
                                                            :trigger-facet :facet/hallowed
                                                            :cue-token :cue/silver-resonance
                                                            :active? true}])
                                                (assoc :authorized-changes #{:zone})
                                                (assoc-in [:conditional-verdict :zone] :locale/cemetery)))]
      (is (some #(= 7 (:invariant %)) (:failures inv7)))
      (is (some #(= 8 (:invariant %)) (:failures inv8a)))
      (is (some #(= 8 (:invariant %)) (:failures inv8b)))
      (is (some #(= 9 (:invariant %)) (:failures inv9)))
      (is (some #(= 10 (:invariant %)) (:failures inv10)))
      (is (some #(= 11 (:invariant %)) (:failures inv11))))))

(deftest fault-injection-atomic-rollback-test
  (testing "all 5 injected fault modes roll back and self-repair within 3 retries"
    (let [s0 (:session (core/step-playtest-turn (core/init-session 40001) "Wake up cleanly." {}))]
      (doseq [fault core/canonical-fault-modes]
        (let [res (core/step-playtest-turn s0 {:text "Trigger fault recovery." :intent :explore :clock-delta 15 :fault-mode fault} {})]
          (is (:ok? (:audit res)))
          (is (:recovered? (:channel-b res)))
          (is (<= 1 (:attempts (:channel-b res)) core/max-fault-retries))
          (is (= fault (:injected-fault (:channel-b res)))))))
    (testing "persistent unrecoverable fault exhausts 3 retries and fails Inv #7"
      (let [s0 (:session (core/step-playtest-turn (core/init-session 40002) "Wake up cleanly." {}))
            always-fail (fn [_session _directive _opts] {:status :fault :fault-type :sandbox-error})
            res (core/step-playtest-turn s0 "Fail repeatedly." {:awake-step-fn always-fail})]
        (is (not (:ok? (:audit res))))
        (is (some #(= 7 (:invariant %)) (:failures (:audit res))))
        (is (not (:recovered? (:channel-b res))))))))

(deftest combinatorial-sweep-full-and-custom-test
  (testing "default combinatorial sweep runs 256 genesis + 10 archetypes + fuzz dimensions with zero failures"
    (let [report (core/run-combinatorial-sweep {})]
      (is (:passed? report))
      (is (>= (:total-runs report) 300))
      (is (>= (:total-turns report) 320))
      (is (empty? (:failed-cases report)))
      (is (<= (:max-context-facts report) core/context-fact-ceiling))))
  (testing "custom failing runner is captured in :failed-cases"
    (let [broken-runner (fn [session input _opts]
                          (let [out (core/step-playtest-turn session input {})]
                            (assoc out :audit {:ok? false
                                               :invariants-checked [1 2 3 4 5 6 7 8 9 10 11]
                                               :failures [{:invariant 1 :reason :inv1/synthetic-fail :detail {:case :custom}}]})))
          report (core/run-combinatorial-sweep {:matrix (subvec (core/build-genesis-matrix) 0 2)
                                                :archetypes []
                                                :fault-modes []
                                                :turn-horizons []
                                                :runner-fn broken-runner})]
      (is (not (:passed? report)))
      (is (= 2 (:total-runs report)))
      (is (= 2 (count (:failed-cases report)))))))

(deftest dual-channel-formatting-test
  (testing "format-dual-channel hides DEV TRACE when trace? is falsy and includes it when truthy"
    (let [res (core/step-playtest-turn (core/init-session 50001) "Survey the lantern road." {})
          clean (core/format-dual-channel res {:trace? false})
          with-trace (core/format-dual-channel res {:trace? true})]
      (is (= (:channel-a res) clean))
      (is (not (string/includes? clean "[DEV TRACE]")))
      (is (string/starts-with? with-trace (:channel-a res)))
      (is (string/includes? with-trace "[DEV TRACE]"))
      (is (string/includes? with-trace "ok=true")))))

(deftest deterministic-replay-and-tamper-detection-test
  (testing "replay-event-log reproduces identical traces for multi-turn fault and horizon scenarios"
    (let [hallowed (last (core/archetype-scenarios))
          final (reduce (fn [s turn-in]
                          (:session (core/step-playtest-turn s turn-in {})))
                        (core/init-session hallowed)
                        (:scripted-turns hallowed))
          replayed (core/replay-event-log hallowed (:event-log final) nil)
          tampered-log (assoc-in (:event-log final) [0 :trace :epoch-minutes] 999999)
          tampered (core/replay-event-log hallowed tampered-log nil)]
      (is (:identical? replayed))
      (is (= (:turn final) (:turn (:final-state replayed))))
      (is (= (count (:event-log final)) (count (:traces replayed))))
      (is (not (:identical? tampered))))))

(deftest boundary-and-invalid-input-rejection-test
  (testing "invalid boundary inputs fail closed with ExceptionInfo"
    (is (thrown? clojure.lang.ExceptionInfo (core/init-session -1)))
    (is (thrown? clojure.lang.ExceptionInfo (core/init-session "not-a-seed")))
    (is (thrown? clojure.lang.ExceptionInfo (core/audit-turn-invariants {})))
    (is (thrown? clojure.lang.ExceptionInfo (core/step-playtest-turn {} "Hello" {})))
    (let [s0 (core/init-session 60001)]
      (is (thrown? clojure.lang.ExceptionInfo (core/step-playtest-turn s0 "   " {})))
      (is (thrown? clojure.lang.ExceptionInfo (core/step-playtest-turn s0 (str "bad" (char 7) "bell") {})))
      (is (thrown? clojure.lang.ExceptionInfo (core/step-playtest-turn s0 "Valid" {:dream-step-fn :not-a-fn})))
      (is (thrown? clojure.lang.ExceptionInfo (core/format-dual-channel {:channel-a "" :channel-b {}} {:trace? true})))
      (is (thrown? clojure.lang.ExceptionInfo (core/replay-event-log s0 :not-a-vec nil)))
      (is (thrown? clojure.lang.ExceptionInfo (core/run-combinatorial-sweep {:runner-fn :not-a-fn}))))))

(deftest spec-conformance-test
  (testing "public function return values conform to their clojure.spec.alpha schemas"
    (let [matrix (core/build-genesis-matrix)
          archetypes (core/archetype-scenarios)
          session (core/init-session (first matrix))
          turn-out (core/step-playtest-turn session (first (:scripted-turns (first matrix))) {})
          replay-out (core/replay-event-log (first matrix) (:event-log (:session turn-out)) nil)
          sweep-out (core/run-combinatorial-sweep {:matrix (subvec matrix 0 4)
                                                   :archetypes (subvec archetypes 0 2)
                                                   :fault-modes [:malformed-edn]
                                                   :turn-horizons [1 50]})]
      (is (s/valid? ::core/matrix matrix))
      (is (s/valid? ::core/archetypes archetypes))
      (is (s/valid? ::core/session session))
      (is (s/valid? ::core/turn-output turn-out))
      (is (s/valid? ::core/audit-result (:audit turn-out)))
      (is (s/valid? ::core/replay-result replay-out))
      (is (s/valid? ::core/sweep-result sweep-out)))))

(deftest generative-determinism-and-invariants-property-test
  (testing "randomized genesis seeds, intents, clock zooms, and fault modes preserve all 11 invariants and exact replay"
    (let [result
          (tc/quick-check
           40
           (prop/for-all [world-seed gen/s-pos-int
                          mask (gen/choose 0 63)
                          mode (gen/elements core/canonical-input-modes)
                          intent (gen/elements core/canonical-intent-classes)
                          zoom (gen/elements core/canonical-clock-zooms)
                          fault (gen/elements (into [:none] core/canonical-fault-modes))]
             (let [spec {:seed-id (keyword "gen" (str "s" world-seed "-m" mask))
                         :world-seed world-seed
                         :axis-mask mask
                         :active-axes (into #{}
                                            (keep-indexed (fn [idx ax] (when (bit-test mask idx) ax))
                                                          core/canonical-dream-axes))
                         :input-mode mode
                         :scripted-turns []}
                   s0 (core/init-session spec)
                   t1 (core/step-playtest-turn s0 {:text "Wake from dream." :intent :explore :clock-delta 0 :fault-mode :none} {})
                   t2 (core/step-playtest-turn (:session t1) {:text "Act in awake world." :intent intent :clock-delta zoom :fault-mode fault} {})
                   replay (core/replay-event-log spec (:event-log (:session t2)) nil)]
               (and (:ok? (:audit t1))
                    (:ok? (:audit t2))
                    (>= (:epoch-minutes (:session t2)) (:epoch-minutes (:session t1)))
                    (<= (:context-fact-count (:session t2)) core/context-fact-ceiling)
                    (:identical? replay)))))]
      (is (:pass? result) (pr-str result)))))
