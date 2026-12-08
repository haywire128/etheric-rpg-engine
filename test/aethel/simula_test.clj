(ns aethel.simula-test
  "Verification and property-based test suite for the Simula five-axis taxonomy,
  1-of-N diversification, active-predicate binder, lazy catch-up, and Double-Critic."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.spec.alpha :as s]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.simula :as core]))

(def valid-mka
  "Canonical normalized M/K/A signature used across valid test fixtures."
  {:m 0.5 :k 0.3 :a 0.2 :scale 4.0})

(def sample-npc
  "Canonical valid NPC fixture with priorities, descriptor, and pronouns."
  {:id :npc/vael
   :name "Archivist Vael"
   :aliases ["Old Vael"]
   :descriptor "gaunt lantern-bearing archivist"
   :pronouns :they/them
   :priorities [:guard-reliquary :mend-seals :catalog-oaths]})

(def valid-locale-candidate
  "Canonical valid locale candidate passing both Support and Adversarial critics."
  {:path :ashvale/sunken-crypt
   :name "Sunken Crypt of Ashvale"
   :kind :locale
   :axis :geography
   :algebra-sig valid-mka
   :tags #{:sacred :stone :noble-quarter}
   :traits #{:mossy :whispering :vaulted}
   :anchors ["cracked basalt plinth" "salt-encrusted bronze censer"]
   :npcs [sample-npc]})

(deftest taxonomy-creation-and-validation-test
  (testing "nil and empty options initialize defaults and all five canonical axes"
    (let [t-nil (core/new-taxonomy nil)
          t-zero (core/new-taxonomy)
          t-custom (core/new-taxonomy {:complexification-level 5 :world-seed 99})]
      (is (s/valid? ::core/taxonomy t-nil))
      (is (= t-nil t-zero))
      (is (= 3 (:simula/complexification t-nil)))
      (is (= 42 (:simula/world-seed t-nil)))
      (is (= core/canonical-axes (set (keys (:simula/axes t-nil)))))
      (is (= #{} (:simula/materialized t-nil)))
      (is (= 5 (:simula/complexification t-custom)))
      (is (= 99 (:simula/world-seed t-custom)))
      (is (= 1 (:simula/complexification (core/new-taxonomy {:complexification-level 1}))))))
  (testing "out-of-range complexification throws ex-info with :invalid-complexification"
    (doseq [bad [0 6 -2]]
      (let [ex (try
                 (core/new-taxonomy {:complexification-level bad})
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= :invalid-complexification (:kind (ex-data ex)))))))
  (testing "malformed non-map options fail closed"
    (is (thrown? clojure.lang.ExceptionInfo (core/new-taxonomy "invalid")))))

(deftest build-expansion-request-modes-and-wiring-test
  (let [tax (core/new-taxonomy {:complexification-level 4 :world-seed 7})
        committed (core/commit-simula-node tax valid-locale-candidate {})
        tax-with-node (:taxonomy committed)]
    (testing "all four modes preserve complexification level, siblings, entailments, and predicates"
      (doseq [mode [:aot-taxonomy :jit-locale :forger-deepen :lazy-catchup]]
        (let [req (core/build-expansion-request
                   tax-with-node
                   {:mode mode
                    :axis :geography
                    :parent-path :ashvale
                    :entailments {:must-satisfy #{:noble-quarter}
                                  :must-forbid #{:alley}}
                    :active-predicates [:hallowed-ground :broken-oath :hallowed-ground]
                    :stale-delta-min 43200
                    :existing-siblings [#{:arid :sunlit} {:traits #{:misty :fen}}]})]
          (is (s/valid? ::core/expansion-request req))
          (is (= 4 (:complexification-level req)))
          (is (= 7 (:world-seed req)))
          (is (= mode (:mode req)))
          (is (= #{:noble-quarter} (get-in req [:seed/entailments :must-satisfy])))
          (is (= #{:alley} (get-in req [:seed/entailments :must-forbid])))
          (is (= [:hallowed-ground :broken-oath] (:active-predicates req)))
          (is (= 3 (count (:sibling-trait-sets req))))
          (is (some #{#{:mossy :whispering :vaulted}} (:sibling-trait-sets req))))))
    (testing "invalid mode, axis, or negative stale delta throw ex-info"
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/build-expansion-request tax {:mode :unknown-mode})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/build-expansion-request tax {:mode :jit-locale :axis :invalid-axis})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/build-expansion-request tax {:mode :lazy-catchup :stale-delta-min -10}))))))

(deftest select-diverse-candidate-anti-collapse-and-tension-test
  (testing "picks novel candidate over duplicate sibling clone"
    (let [siblings [#{:damp :stone :mossy}]
          clone {:id :clone :traits #{:damp :stone :mossy}}
          novel {:id :novel :traits #{:gilded :windswept :brass}}
          res (core/select-diverse-candidate [clone novel] siblings 3)]
      (is (s/valid? ::core/diversity-result res))
      (is (= :novel (:id (:selected res))))
      (is (= 1.0 (:novelty-score res)))
      (is (= 0.0 (:novelty-score (second (:ranked res)))))))
  (testing "handles empty sibling list and empty trait sets without division by zero"
    (let [no-sibs (core/select-diverse-candidate [{:traits #{:ash}}] [] 2)
          both-empty (core/select-diverse-candidate [{:traits #{}}] [#{}] 3)]
      (is (= 1.0 (:novelty-score no-sibs)))
      (is (= 0.0 (:novelty-score both-empty)))))
  (testing "contradiction bonus breaks ties at complexification >= 3 while keeping novelty in [0, 1]"
    (let [plain {:id :plain :traits #{:ivory :quiet}}
          tensioned {:id :tensioned :traits #{:brass :quiet} :tension-pair [:vow :betrayal]}
          degenerate {:id :degenerate :traits #{:oak :quiet} :tension-pair [:vow :vow]}
          res-high (core/select-diverse-candidate [plain degenerate tensioned] [] 3)
          res-low (core/select-diverse-candidate [plain tensioned] [] 2)]
      (is (= :tensioned (:id (:selected res-high))))
      (is (<= 0.0 (:novelty-score res-high) 1.0))
      (is (= :plain (:id (:selected res-low))))))
  (testing "empty candidates throws ex-info with :empty-candidates"
    (let [ex (try
               (core/select-diverse-candidate [] [] 3)
               nil
               (catch clojure.lang.ExceptionInfo e e))]
      (is (some? ex))
      (is (= :empty-candidates (:kind (ex-data ex)))))))

(deftest bind-active-predicates-and-hierarchy-safety-test
  (testing "emits locale tag triple, evaluated cache triple, and hierarchy derivation"
    (let [verdicts [{:predicate :hallowed-ground
                     :holds? true
                     :derive-from-tag :sunken-crypt
                     :reason "Consecrated stone altar stands intact."}
                    {:predicate :broken-oath
                     :holds? false
                     :derive-from-tag :sunken-crypt
                     :reason "Vows remain unbroken here."}]
          res (core/bind-active-predicates :ashvale/crypt verdicts)]
      (is (s/valid? ::core/predicate-binding res))
      (is (some #{[[:locale :ashvale/crypt] :locale/tag :hallowed-ground]}
                (:eav-triples res)))
      (is (not (some #{[[:locale :ashvale/crypt] :locale/tag :broken-oath]}
                     (:eav-triples res))))
      (is (some #{[[:locale :ashvale/crypt] :locale/evaluated-predicates #{:hallowed-ground :broken-oath}]}
                (:eav-triples res)))
      (is (= [[:sunken-crypt :hallowed-ground]] (:hierarchy-derivations res)))))
  (testing "deduplicates conflicting verdicts fail-closed and rejects self or cyclic derivations"
    (let [verdicts [{:predicate :sacred :holds? true :derive-from-tag :sacred :reason "self"}
                    {:predicate :a :holds? true :derive-from-tag :b :reason "edge 1"}
                    {:predicate :b :holds? true :derive-from-tag :c :reason "edge 2"}
                    {:predicate :c :holds? true :derive-from-tag :a :reason "cycle"}
                    {:predicate :cursed :holds? true :derive-from-tag :ruin :reason "initial"}
                    {:predicate :cursed :holds? false :derive-from-tag :ruin :reason "retracted"}]
          res (core/bind-active-predicates :ashvale/shrine verdicts)]
      (is (= [[:b :a] [:c :b]] (:hierarchy-derivations res)))
      (is (not (some #{[[:locale :ashvale/shrine] :locale/tag :cursed]}
                     (:eav-triples res)))))))

(deftest plan-lazy-catchup-bands-and-boundaries-test
  (let [base-locale {:locale/path :ashvale/crypt
                     :locale/last-visited-min 1000
                     :locale/npcs [sample-npc]
                     :locale/algebra-sig {:m 0.6 :k 0.2 :a 0.2 :scale 5.0}}]
    (testing "unmaterialized locales and clock rollbacks do not trigger catch-up"
      (let [unmat (core/plan-lazy-catchup {:locale/path :ashvale/unseen} 50000)
            explicit-unmat (core/plan-lazy-catchup (assoc base-locale :locale/materialized? false) 50000)
            rollback (core/plan-lazy-catchup base-locale 500)]
        (doseq [plan [unmat explicit-unmat rollback]]
          (is (s/valid? ::core/catchup-plan plan))
          (is (false? (:needed? plan)))
          (is (= 0 (:delta-min plan)))
          (is (= :hours (:time-band plan)))
          (is (= [] (:active-priorities plan)))
          (is (= :none (:wear-hint plan))))))
    (testing "exact minute boundaries for :hours, :days, :weeks (30 days), and :seasons"
      (let [h-edge (core/plan-lazy-catchup base-locale (+ 1000 1439))
            d-start (core/plan-lazy-catchup base-locale (+ 1000 1440))
            d-edge (core/plan-lazy-catchup base-locale (+ 1000 10079))
            w-30d (core/plan-lazy-catchup base-locale (+ 1000 43200))
            w-edge (core/plan-lazy-catchup base-locale (+ 1000 129599))
            s-start (core/plan-lazy-catchup base-locale (+ 1000 129600))]
        (is (false? (:needed? h-edge)))
        (is (= :hours (:time-band h-edge)))
        (is (true? (:needed? d-start)))
        (is (= :days (:time-band d-start)))
        (is (= 1 (count (:active-priorities d-start))))
        (is (= :days (:time-band d-edge)))
        (is (true? (:needed? w-30d)))
        (is (= :weeks (:time-band w-30d)))
        (is (= 2 (count (:active-priorities w-30d))))
        (is (= :material-decay (:wear-hint w-30d)))
        (is (= :weeks (:time-band w-edge)))
        (is (= :seasons (:time-band s-start)))
        (is (= 3 (count (:active-priorities s-start))))))
    (testing "dominant M/K/A axis selects distinct deterministic wear hints"
      (let [k-plan (core/plan-lazy-catchup
                    (assoc base-locale :locale/algebra-sig {:m 0.2 :k 0.6 :a 0.2 :scale 4.0})
                    (+ 1000 43200))
            a-plan (core/plan-lazy-catchup
                    (assoc base-locale :locale/algebra-sig {:m 0.2 :k 0.2 :a 0.6 :scale 4.0})
                    (+ 1000 43200))]
        (is (= :kinetic-erosion (:wear-hint k-plan)))
        (is (= :aetheric-bleed (:wear-hint a-plan)))))))

(deftest double-critic-support-checks-test
  (testing "valid locale candidate approves cleanly"
    (let [v (core/evaluate-double-critic valid-locale-candidate {})]
      (is (s/valid? ::core/critic-verdict v))
      (is (true? (:ok? v)))
      (is (= :approve (:verdict v)))
      (is (empty? (:violations v)))))
  (testing "invalid M/K/A signatures including NaN, Infinity, bad sum, and bad scale fail closed"
    (doseq [bad-sig [{:m 0.5 :k 0.5 :a 0.5 :scale 3.0}
                     {:m 0.0 :k 0.5 :a 0.5 :scale 3.0}
                     {:m 0.5 :k 0.3 :a 0.2 :scale 11.0}
                     {:m Double/NaN :k 0.3 :a 0.2 :scale 3.0}
                     {:m Double/POSITIVE_INFINITY :k 0.3 :a 0.2 :scale 3.0}]]
      (let [v (core/evaluate-double-critic (assoc valid-locale-candidate :algebra-sig bad-sig) {})]
        (is (false? (:ok? v)))
        (is (= :revise (:verdict v)))
        (is (some #(= :invalid-mka-signature (:kind %)) (:violations v))))))
  (testing "insufficient locale anchors and malformed NPCs are caught by Critic A"
    (let [v-anchors (core/evaluate-double-critic (assoc valid-locale-candidate :anchors ["only one"]) {})
          v-npc (core/evaluate-double-critic
                 (assoc valid-locale-candidate :npcs [{:name "Bad" :priorities [] :descriptor " " :pronouns ""}])
                 {})]
      (is (some #(= :insufficient-anchors (:kind %)) (:violations v-anchors)))
      (is (some #(= :invalid-npc-spec (:kind %)) (:violations v-npc))))))

(deftest double-critic-adversarial-invariants-test
  (testing "Invariant 9 rejects noble-in-alley candidate with :entailment-mismatch"
    (let [alley-cand (assoc valid-locale-candidate :tags #{:alley :slum})
          ctx {:entailments {:must-satisfy #{:noble-quarter} :must-forbid #{:alley}}}
          v (core/evaluate-double-critic alley-cand ctx)]
      (is (false? (:ok? v)))
      (is (some #(= :entailment-mismatch (:kind %)) (:violations v)))))
  (testing "Invariant 14 rejects case-insensitive duplicate entity names and NPC aliases"
    (let [v (core/evaluate-double-critic
             valid-locale-candidate
             {:existing-names ["  archivist VAEL  "]})]
      (is (false? (:ok? v)))
      (is (some #(= :duplicate-entity-name (:kind %)) (:violations v)))))
  (testing "Invariant 5 rejects near-clone candidates exceeding 0.85 Jaccard similarity"
    (let [six-traits #{:a :b :c :d :e :f}
          seven-traits #{:a :b :c :d :e :f :g}
          clone-cand (assoc valid-locale-candidate :traits six-traits)
          v-clone (core/evaluate-double-critic clone-cand {:sibling-trait-sets [seven-traits]})
          distinct-cand (assoc valid-locale-candidate :traits #{:a :b :c :d :e})
          v-ok (core/evaluate-double-critic distinct-cand {:sibling-trait-sets [six-traits]})]
      (is (false? (:ok? v-clone)))
      (is (some #(= :mode-collapse-clone (:kind %)) (:violations v-clone)))
      (is (true? (:ok? v-ok)))))
  (testing "Invariant 10 rejects unprovoked dormant-faction intrusion during courtship"
    (let [intrusion (assoc valid-locale-candidate
                           :arc-status :dormant
                           :arc-tags #{:blood-rebellion})
          v-hijack (core/evaluate-double-critic intrusion {:foreground-focus :courtship})
          v-pulled (core/evaluate-double-critic intrusion {:foreground-focus :blood-rebellion})]
      (is (false? (:ok? v-hijack)))
      (is (some #(= :dormant-hook-hijack (:kind %)) (:violations v-hijack)))
      (is (true? (:ok? v-pulled))))))

(deftest commit-simula-node-atomic-gate-and-eav-test
  (let [tax (core/new-taxonomy {:complexification-level 3 :world-seed 17})]
    (testing "approved locale commits into taxonomy, marks materialized, and emits EAV triples"
      (let [res (core/commit-simula-node tax valid-locale-candidate {})]
        (is (s/valid? ::core/commit-result res))
        (is (true? (:committed? res)))
        (is (contains? (get-in res [:taxonomy :simula/axes :geography]) :ashvale/sunken-crypt))
        (is (contains? (get-in res [:taxonomy :simula/materialized]) :ashvale/sunken-crypt))
        (is (seq (:eav-triples res)))
        (is (some #{[[:locale :ashvale/sunken-crypt] :locale/materialized? true]}
                  (:eav-triples res)))))
    (testing "rejected noble-in-alley candidate leaves taxonomy untouched and emits zero triples"
      (let [alley-cand (assoc valid-locale-candidate :tags #{:alley})
            ctx {:entailments {:must-satisfy #{:noble-quarter} :must-forbid #{:alley}}}
            res (core/commit-simula-node tax alley-cand ctx)]
        (is (false? (:committed? res)))
        (is (= tax (:taxonomy res)))
        (is (= [] (:eav-triples res)))
        (is (some #(= :entailment-mismatch (:kind %)) (get-in res [:verdict :violations])))))
    (testing "non-locale faction node commits on :factions axis without marking :simula/materialized"
      (let [faction {:id :faction/glasswrights
                     :name "Glasswrights Guild"
                     :kind :faction
                     :axis :factions
                     :algebra-sig valid-mka
                     :traits #{:secretive :mercantile}
                     :tags #{:guild}}
            res (core/commit-simula-node tax faction {})]
        (is (true? (:committed? res)))
        (is (contains? (get-in res [:taxonomy :simula/axes :factions]) :faction/glasswrights))
        (is (empty? (get-in res [:taxonomy :simula/materialized])))))))

(deftest end-to-end-simula-pipeline-workflow-test
  (testing "full pipeline from taxonomy to expansion, 1-of-N selection, commit, binding, and catch-up"
    (let [tax (core/new-taxonomy {:complexification-level 4 :world-seed 101})
          req (core/build-expansion-request
               tax
               {:mode :jit-locale
                :axis :geography
                :parent-path :ashvale
                :entailments {:must-satisfy #{:sacred} :must-forbid #{:alley}}
                :active-predicates [:hallowed-ground]})
          alt-cand (assoc valid-locale-candidate
                          :path :ashvale/salt-cloister
                          :name "Salt Cloister"
                          :traits #{:saline :echoing :cloistered}
                          :tension-pair [:devotion :scarcity])
          picked (core/select-diverse-candidate
                  [valid-locale-candidate alt-cand]
                  (:sibling-trait-sets req)
                  (:complexification-level req))
          committed (core/commit-simula-node tax (:selected picked) {:entailments (:seed/entailments req)})
          bound (core/bind-active-predicates
                 (:path (:selected picked))
                 [{:predicate :hallowed-ground
                   :holds? true
                   :derive-from-tag :salt-cloister
                   :reason "Blessed by tide-priests."}])
          catchup (core/plan-lazy-catchup
                   {:locale/path (:path (:selected picked))
                    :locale/last-visited-min 0
                    :locale/npcs (:npcs (:selected picked))
                    :locale/algebra-sig (:algebra-sig (:selected picked))}
                   43200)]
      (is (true? (:committed? committed)))
      (is (= :ashvale/salt-cloister (:path (:selected picked))))
      (is (= [[:salt-cloister :hallowed-ground]] (:hierarchy-derivations bound)))
      (is (true? (:needed? catchup)))
      (is (= :weeks (:time-band catchup))))))

(deftest generative-novelty-and-jaccard-laws-test
  (let [trait-pool [:mossy :gilded :damp :arid :vaulted :whispering :brass :saline]
        trait-set-gen (gen/set (gen/elements trait-pool) {:min-elements 0 :max-elements 5})
        tension-gen (gen/one-of [(gen/return nil)
                                 (gen/tuple (gen/elements trait-pool) (gen/elements trait-pool))])
        cand-gen (gen/fmap (fn [[ts tp]]
                             (cond-> {:traits ts}
                               (some? tp) (assoc :tension-pair tp)))
                           (gen/tuple trait-set-gen tension-gen))]
    (testing "novelty scores always lie in [0.0, 1.0] and ranked output is sorted descending"
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [cands (gen/vector cand-gen 1 6)
                           sibs (gen/vector trait-set-gen 0 5)
                           lvl (gen/choose 1 5)]
              (let [res (core/select-diverse-candidate cands sibs lvl)
                    scores (map :rank-score (:ranked res))]
                (and (s/valid? ::core/diversity-result res)
                     (<= 0.0 (:novelty-score res) 1.0)
                     (every? #(<= 0.0 (:novelty-score %) 1.0) (:ranked res))
                     (every? true? (map >= scores (rest scores))))))))))
    (testing "Jaccard distance of identical trait sets is always 0.0"
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [ts trait-set-gen
                           lvl (gen/choose 1 5)]
              (let [res (core/select-diverse-candidate [{:traits ts}] [ts] lvl)]
                (= 0.0 (:novelty-score res))))))))))

(deftest generative-critic-verdict-consistency-law-test
  (let [tag-pool [:sacred :noble-quarter :alley :slum :courtship :rebellion]
        unit-gen (gen/fmap #(/ (double %) 100.0) (gen/choose 0 100))
        scale-gen (gen/fmap #(/ (double %) 10.0) (gen/choose 0 120))
        cand-gen (gen/fmap (fn [[m k a sc tags traits anchor-n dormant?]]
                             {:path :gen/node
                              :name "Generated Locale"
                              :kind :locale
                              :axis :geography
                              :algebra-sig {:m m :k k :a a :scale sc}
                              :tags tags
                              :traits traits
                              :anchors (mapv #(str "anchor-" %) (range anchor-n))
                              :arc-status (if dormant? :dormant :active)
                              :npcs [sample-npc]})
                           (gen/tuple unit-gen
                                      unit-gen
                                      unit-gen
                                      scale-gen
                                      (gen/set (gen/elements tag-pool))
                                      (gen/set (gen/elements tag-pool))
                                      (gen/choose 0 3)
                                      gen/boolean))
        ctx-gen (gen/fmap (fn [[sat forb fg]]
                            {:entailments {:must-satisfy sat :must-forbid forb}
                             :existing-names ["Existing Ward"]
                             :sibling-trait-sets [#{:sacred :noble-quarter}]
                             :foreground-focus fg})
                          (gen/tuple (gen/set (gen/elements tag-pool) {:max-elements 2})
                                     (gen/set (gen/elements tag-pool) {:max-elements 2})
                                     (gen/one-of [(gen/return nil) (gen/elements tag-pool)])))]
    (testing "(= (:ok? v) (empty? (:violations v))) and verdict schema hold for all evaluations"
      (is (:pass?
           (tc/quick-check
            40
            (prop/for-all [cand cand-gen
                           ctx ctx-gen]
              (let [v (core/evaluate-double-critic cand ctx)]
                (and (s/valid? ::core/critic-verdict v)
                     (= (:ok? v) (empty? (:violations v)))
                     (= (:verdict v) (if (:ok? v) :approve :revise)))))))))))
