(ns aethel.world-test
  "Verification suite for the pure EAV world engine, tag hierarchy, conditional
  effects, transition guards, deterministic replay, and zero-trust projection."
  (:require [clojure.set :as cset]
            [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [aethel.world :as core]))

(s/fdef collect-keys-deep
  :args (s/cat :x any?)
  :ret set?)

(defn- ^:pure collect-keys-deep
  "Recursively collects every map key appearing anywhere inside nested data x."
  [x]
  (cond
    (map? x)
    (reduce (fn [acc [k v]]
              (into (conj acc k) (concat (collect-keys-deep k) (collect-keys-deep v))))
            #{}
            x)
    (coll? x)
    (reduce (fn [acc item] (into acc (collect-keys-deep item))) #{} x)
    :else #{}))

(deftest tag-hierarchy-and-derivation-test
  (testing "Canonical tag hierarchy supports bare and :tag/ qualified keywords"
    (let [h (core/default-tag-hierarchy)
          w (core/new-world)]
      (is (isa? h :tag/cemetery :tag/hallowed-ground))
      (is (isa? h :tag/chapel :tag/hallowed-ground))
      (is (isa? h :tag/forge :tag/fire-source))
      (is (isa? h :tag/rainstorm :tag/wet-environment))
      (is (isa? h :tag/palace :tag/high-affluence))
      (is (isa? h :tag/alley :tag/low-affluence))
      (is (isa? h :tag/bazaar :tag/commerce-hub))
      (is (true? (core/tag-matches? w #{:cemetery :stone} :hallowed-ground)))
      (is (true? (core/tag-matches? w #{:tag/cemetery} :tag/consecrated-ground)))
      (is (false? (core/tag-matches? w #{:stone} :hallowed-ground)))
      (is (false? (core/tag-matches? w nil :hallowed-ground)))
      (is (false? (core/tag-matches? nil #{:cemetery} :hallowed-ground)))))
  (testing "Runtime derive-tag extends hierarchy and rejects cycles"
    (let [w0 (core/new-world)
          w1 (core/derive-tag w0 :sunken-bone-garden :hallowed-ground)]
      (is (true? (core/tag-matches? w1 #{:sunken-bone-garden} :hallowed-ground)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/derive-tag w1 :hallowed-ground :sunken-bone-garden)))
      (is (= :invalid-hierarchy-derivation
             (try
               (core/derive-tag w1 :hallowed-ground :cemetery)
               nil
               (catch clojure.lang.ExceptionInfo e
                 (:kind (ex-data e))))))
      (is (= :invalid-hierarchy-derivation
             (try
               (core/derive-tag w1 :cemetery :cemetery)
               nil
               (catch clojure.lang.ExceptionInfo e
                 (:kind (ex-data e))))))))
  (testing "Explicit and transitive tag suppression blocks matches cleanly"
    (let [w (-> (core/new-world)
                (core/assert-fact :locale/origin :locale/suppressed-tags #{:tag/hallowed-ground}))]
      (is (false? (core/tag-matches? w #{:cemetery :stone} :hallowed-ground)))
      (is (true? (core/tag-matches? w #{:cemetery :stone} :consecrated-ground)))
      (is (false? (core/tag-matches? w #{:cemetery} :hallowed-ground #{:consecrated-ground})))
      (is (true? (core/tag-matches? w #{:cemetery :chapel} :hallowed-ground #{:consecrated-ground}))))))

(deftest eav-store-amnesia-and-export-test
  (testing "World initialization, seed facts, and hard amnesia guard"
    (let [w (core/new-world {:epoch-min 480
                             :world-seed 7
                             :seed-facts [[:npc/elara :entity/name "Elara"]
                                          [[:knows :player :npc/elara] :knowledge/name-known? true]]})]
      (is (true? (get-in w [:facts :player :player/amnesia-locked?])))
      (is (= 480 (get-in w [:facts :world/clock :clock/epoch-min])))
      (is (= 7 (get-in w [:facts :world/meta :world/seed])))
      (is (= [] (:event-log w)))
      (is (= 0 (:turn w)))
      (is (= :amnesia-invariant-violation
             (try
               (core/assert-fact w :player :player/amnesia-locked? false)
               nil
               (catch clojure.lang.ExceptionInfo e
                 (:kind (ex-data e))))))
      (is (= :amnesia-invariant-violation
             (try
               (core/retract-fact w :player :player/amnesia-locked?)
               nil
               (catch clojure.lang.ExceptionInfo e
                 (:kind (ex-data e))))))
      (is (= :amnesia-invariant-violation
             (try
               (core/new-world {:seed-facts [[:player :player/amnesia-locked? false]]})
               nil
               (catch clojure.lang.ExceptionInfo e
                 (:kind (ex-data e))))))))
  (testing "Deterministic export-eav-triples across mixed keyword and vector eids"
    (let [w (-> (core/new-world)
                (core/assert-fact :npc/elara :entity/name "Elara")
                (core/assert-fact [:knows :player :npc/elara] :knowledge/name-known? true)
                (core/assert-fact [:rel :player :npc/elara] :rel/strength 0.25)
                (core/retract-fact :npc/elara :entity/name))
          triples (core/export-eav-triples w)]
      (is (vector? triples))
      (is (not (some #(= [:npc/elara :entity/name "Elara"] %) triples)))
      (is (some #(= [[:knows :player :npc/elara] :knowledge/name-known? true] %) triples))
      (is (= triples (core/export-eav-triples w)))))
  (testing "Malformed inputs fail closed with ExceptionInfo"
    (let [w (core/new-world)]
      (is (thrown? clojure.lang.ExceptionInfo (core/new-world :not-a-map)))
      (is (thrown? clojure.lang.ExceptionInfo (core/assert-fact w :player :score Double/NaN)))
      (is (thrown? clojure.lang.ExceptionInfo (core/assert-fact w :player :score Double/POSITIVE_INFINITY))))))

(deftest alias-resolution-and-recall-test
  (testing "resolve-entity matches keywords, names, and case-folded trimmed aliases"
    (let [w (core/new-world
              {:seed-facts [[:npc/elara :entity/name "Lady Elara Voss"]
                            [:npc/elara :entity/aliases #{"The Lantern-Keeper" "Elara"}]
                            [:npc/bren :entity/name "Bren"]]})]
      (is (= :npc/elara (core/resolve-entity w :npc/elara)))
      (is (= :npc/elara (core/resolve-entity w "  lady elara voss  ")))
      (is (= :npc/elara (core/resolve-entity w "the lantern-keeper")))
      (is (= :npc/bren (core/resolve-entity w "BREN")))
      (is (nil? (core/resolve-entity w "   ")))
      (is (nil? (core/resolve-entity w nil)))
      (is (nil? (core/resolve-entity w :npc/nonexistent)))))
  (testing "recall-entity and recall-arc cap beats to 8 most recent entries"
    (let [w0 (core/new-world
               {:seed-facts [[:npc/elara :entity/name "Elara"]
                             [:arc/courtship :arc/state :active]
                             [:arc/courtship :arc/momentum 4]
                             [:arc/courtship :arc/summary "Lantern Courtship"]]})
          w1 (reduce (fn [w idx]
                       (:world (core/propose-transition
                                 w
                                 {:rel-delta {:target :npc/elara :delta 0.1}
                                  :record-beat {:summary (str "Beat " idx)
                                                :entities [:npc/elara]
                                                :arc :arc/courtship
                                                :witnesses #{:player :npc/elara}
                                                :publicity :local}})))
                     w0
                     (range 1 13))
          ent (core/recall-entity w1 "elara")
          arc (core/recall-arc w1 :arc/courtship)]
      (is (= :npc/elara (:eid ent)))
      (is (= 8 (count (:beats ent))))
      (is (= "Beat 12" (:summary (first (:beats ent)))))
      (is (= :devoted (get-in ent [:relationship :band])))
      (is (= :arc/courtship (:arc arc)))
      (is (= :active (:state arc)))
      (is (= 4 (:momentum arc)))
      (is (= 8 (count (:beats arc))))
      (is (nil? (core/recall-entity w1 "unknown")))
      (is (nil? (core/recall-arc w1 :arc/missing))))))

(deftest invariant-11-hallowed-cemetery-turn-500-test
  (testing "Sunblade effect fires automatically on turn 500 in a cemetery and deactivates on desecration"
    (let [w0 (core/new-world
               {:epoch-min 420
                :seed-facts [[:item/sunblade :item/holder :player]
                             [:item/sunblade :item/equipped? true]
                             [:item/sunblade :entity/status :intact]
                             [:item/lantern :item/holder :player]
                             [:item/lantern :entity/status :intact]
                             [:arc/vigil :arc/state :active]
                             [:effect/sunblade-hallowed :effect/when
                              [:all-of [:equipped :item/sunblade]
                               [:locale-tag :hallowed-ground]]]
                             [:effect/sunblade-hallowed :effect/grants
                              {:modifiers [{:domain :combat :delta 3}]
                               :sensory-cues ["The sunblade hilt warms against your palm."]}]
                             [:effect/night-lantern :effect/when
                              [:any-of [:all-of [:held :item/lantern] [:time-of-day :morning]]
                               [:not [:bodily-state :steady]]]]
                             [:effect/night-lantern :effect/grants
                              {:modifiers [{:domain :perception :delta 1}]
                               :sensory-cues ["The brass lantern steadies your sight."]}]
                             [:effect/vigil-aura :effect/when [:arc-active :arc/vigil]]
                             [:effect/vigil-aura :effect/grants
                              {:modifiers [{:domain :resolve :delta 2}]
                               :sensory-cues ["An old vow hums in your chest."]}]
                             [:locale/ash-cemetery :locale/tags #{:cemetery :stone}]
                             [:locale/ash-cemetery :locale/suppressed-tags #{}]
                             [:locale/ash-cemetery :entity/descriptor "a mossy ash cemetery"]]})
          w499 (reduce (fn [w _]
                         (:world (core/propose-transition w {:dt-minutes 1})))
                       w0
                       (range 499))
          res500 (core/propose-transition w499 {:move-to :locale/ash-cemetery})
          w500 (:world res500)
          eff500 (core/evaluate-effects w500)
          proj500 (core/perceive-scene w500)
          desecrated (:world (core/propose-transition
                               w500
                               {:suppress-locale-tag :hallowed-ground}))
          eff-after (core/evaluate-effects desecrated)]
      (is (true? (:accepted? res500)))
      (is (= 500 (:turn w500)))
      (is (some #(= :effect/sunblade-hallowed %) (:active-effects eff500)))
      (is (some #(= {:source :effect/sunblade-hallowed :domain :combat :delta 3} %)
                (:modifiers eff500)))
      (is (some #(= "The sunblade hilt warms against your palm." %) (:sensory-cues eff500)))
      (is (some #(= "The sunblade hilt warms against your palm." %) (:active-effect-cues proj500)))
      (is (some #(= :effect/vigil-aura %) (:active-effects eff500)))
      (is (not (some #(= :effect/sunblade-hallowed %) (:active-effects eff-after)))))))

(deftest fire-rules-clock-age-commitments-staleness-frictions-test
  (testing "360-day clock, age bands, due commitments, staleness, NPC frictions, stakes, and witness triggers"
    (let [w0 (core/new-world
               {:epoch-min 420
                :seed-facts [[:locale/origin :locale/materialized? true]
                             [:locale/origin :locale/last-visited-min 420]
                             [:commitment/oath :commitment/status :open]
                             [:commitment/oath :commitment/due-epoch-min 1900]
                             [:commitment/oath :commitment/summary "Meet at the viaduct"]
                             [:npc/warden :entity/location :locale/origin]
                             [:npc/warden :entity/status :alive]
                             [:npc/warden :npc/priority :protect-entity]
                             [:player :player/intent :flee]
                             [:player :algebra/sig {:scale 7.5}]]})
          w1 (-> w0
                 (core/propose-transition {:dt-minutes 1500 :action-domain :forging})
                 :world
                 (core/propose-transition {:action-domain :forging})
                 :world
                 (core/propose-transition {:action-domain :forging})
                 :world)
          {:keys [derived]} (core/fire-rules w1)]
      (is (= 1920 (get-in derived [:clock :epoch-min])))
      (is (= 1 (get-in derived [:clock :year])))
      (is (= 1 (get-in derived [:clock :month])))
      (is (= 2 (get-in derived [:clock :day])))
      (is (= :spring (get-in derived [:clock :season])))
      (is (= 25 (:age-years derived)))
      (is (= :adult (:age-band derived)))
      (is (= 1 (count (:due-commitments derived))))
      (is (= :commitment/oath (:id (first (:due-commitments derived)))))
      (is (true? (:stale-locale? derived)))
      (is (= 1500 (:stale-delta-min derived)))
      (is (= 1 (count (:npc-frictions derived))))
      (is (= :npc/warden (:npc (first (:npc-frictions derived)))))
      (is (true? (:asymmetric-stakes? derived)))
      (is (true? (:witness-trigger? derived))))
    (let [child-w (core/new-world
                    {:epoch-min 5184000
                     :seed-facts [[:player :player/birth-epoch-min (- 5184000 (* 10 518400))]]})
          teen-w (core/new-world
                   {:epoch-min 5184000
                    :seed-facts [[:player :player/birth-epoch-min (- 5184000 (* 15 518400))]]})
          elder-w (core/new-world
                    {:epoch-min 51840000
                     :seed-facts [[:player :player/birth-epoch-min (- 51840000 (* 65 518400))]]})]
      (is (= :child (:age-band (:derived (core/fire-rules child-w)))))
      (is (= :adolescent (:age-band (:derived (core/fire-rules teen-w)))))
      (is (= :elder (:age-band (:derived (core/fire-rules elder-w))))))))

(deftest transition-guards-bodily-companions-permanence-test
  (testing "Pre-commit guards reject violations leaving world untouched and accept valid transitions"
    (let [w (core/new-world
              {:seed-facts [[:player :player/bodily-state :fever-bound]
                            [:player :ledger/wealth 50]
                            [:npc/lyra :entity/location :locale/origin]
                            [:npc/lyra :entity/status :alive]
                            [:npc/lyra :companion/status :present]
                            [:npc/ghost :entity/location :locale/origin]
                            [:npc/ghost :entity/status :dead]
                            [:npc/hermit :entity/location :locale/far]
                            [:npc/hermit :entity/status :alive]
                            [:npc/hermit :npc/state :inactive]
                            [:item/key :item/holder :npc/lyra]
                            [:item/key :entity/status :intact]
                            [:item/shard :item/holder :player]
                            [:item/shard :entity/status :destroyed]]})
          r-fever (core/propose-transition w {:move-to :locale/market})
          r-move-ok (core/propose-transition w {:move-to :locale/market :effort-resolved? true})
          r-drop-no-sep (core/propose-transition w {:drop-companion :npc/lyra})
          r-drop-ok (core/propose-transition w {:drop-companion :npc/lyra
                                                :move-to :locale/market
                                                :effort-resolved? true
                                                :separate-companion? true})
          r-dead (core/propose-transition w {:interact-with :npc/ghost})
          r-inactive (core/propose-transition w {:interact-with :npc/hermit})
          r-arrival-ok (core/propose-transition w {:interact-with :npc/hermit :arrival? true})
          r-unheld (core/propose-transition w {:transfer-item {:item :item/key :from :player :to :npc/hermit}})
          r-destroyed (core/propose-transition w {:wield-item :item/shard})
          r-neg-wealth (core/propose-transition w {:wealth-delta -100})
          r-amnesia (core/propose-transition w {:amnesia-locked? false})]
      (is (false? (:accepted? r-fever)))
      (is (= w (:world r-fever)))
      (is (= :bodily-movement-blocked (:kind (first (:violations r-fever)))))
      (is (true? (:accepted? r-move-ok)))
      (is (= :locale/market (get-in r-move-ok [:world :facts :npc/lyra :entity/location])))
      (is (false? (:accepted? r-drop-no-sep)))
      (is (= :companion-separation-required (:kind (first (:violations r-drop-no-sep)))))
      (is (true? (:accepted? r-drop-ok)))
      (is (= :separated (get-in r-drop-ok [:world :facts :npc/lyra :companion/status])))
      (is (= :locale/origin (get-in r-drop-ok [:world :facts :npc/lyra :entity/location])))
      (is (false? (:accepted? r-dead)))
      (is (= :dead-actor-blocked (:kind (first (:violations r-dead)))))
      (is (false? (:accepted? r-inactive)))
      (is (= :inactive-npc-blocked (:kind (first (:violations r-inactive)))))
      (is (true? (:accepted? r-arrival-ok)))
      (is (false? (:accepted? r-unheld)))
      (is (= :ownership-violation (:kind (first (:violations r-unheld)))))
      (is (false? (:accepted? r-destroyed)))
      (is (= :destroyed-item-blocked (:kind (first (:violations r-destroyed)))))
      (is (false? (:accepted? r-neg-wealth)))
      (is (= :negative-wealth-blocked (:kind (first (:violations r-neg-wealth)))))
      (is (false? (:accepted? r-amnesia)))
      (is (= :amnesia-invariant-violation (:kind (first (:violations r-amnesia))))))))

(deftest anti-hijack-focus-lock-and-rumors-test
  (testing "Dormant arc cannot hijack active courtship focus without public exposure"
    (let [w (core/new-world
              {:seed-facts [[:arc/courtship :arc/state :active]
                            [:arc/courtship :arc/summary "Evening courtship"]
                            [:arc/cult :arc/state :dormant]
                            [:arc/cult :arc/summary "Hidden cult awakening"]
                            [:player :player/foreground-focus :arc/courtship]]})
          blocked (core/propose-transition
                    w
                    {:external-event {:arc :arc/cult
                                      :summary "Cult assassins strike"
                                      :public-exposure-triggered? false}})
          allowed (core/propose-transition
                    w
                    {:external-event {:arc :arc/cult
                                      :summary "Bells ring across the square"
                                      :public-exposure-triggered? true}})]
      (is (false? (:accepted? blocked)))
      (is (= :dormant-arc-hijack (:kind (first (:violations blocked)))))
      (is (= w (:world blocked)))
      (is (true? (:accepted? allowed)))
      (is (= :active (get-in allowed [:world :facts :arc/cult :arc/state])))))
  (testing "Secret beats stay hidden from non-witnesses while local beats ripple over edges"
    (let [w0 (core/new-world
               {:seed-facts [[:npc/elara :entity/status :alive]
                             [:npc/marcus :entity/status :alive]
                             [:npc/tomas :entity/status :alive]
                             [[:edge :npc/elara :npc/marcus] :edge/connected? true]
                             [:npc/elara :entity/faction :lantern-guild]
                             [:npc/tomas :entity/faction :lantern-guild]]})
          w1 (:world (core/propose-transition
                       w0
                       {:record-beat {:id :beat/secret-vow
                                      :summary "A hushed confession"
                                      :witnesses #{:npc/elara}
                                      :publicity :secret}}))
          w2 (:world (core/propose-transition
                       w1
                       {:record-beat {:id :beat/market-duel
                                      :summary "A duel by the fountain"
                                      :witnesses #{:npc/elara}
                                      :publicity :local}}))
          w3 (:world (core/propose-transition w2 {:dt-minutes 120}))]
      (is (true? (get-in w3 [:facts [:knows-beat :npc/elara :beat/secret-vow] :knowledge/heard?])))
      (is (nil? (get-in w3 [:facts [:knows-beat :npc/marcus :beat/secret-vow] :knowledge/heard?])))
      (is (nil? (get-in w3 [:facts [:knows-beat :npc/tomas :beat/secret-vow] :knowledge/heard?])))
      (is (true? (get-in w3 [:facts [:knows-beat :npc/marcus :beat/market-duel] :knowledge/heard?])))
      (is (true? (get-in w3 [:facts [:knows-beat :npc/tomas :beat/market-duel] :knowledge/heard?]))))))

(deftest zero-trust-perceive-scene-test
  (testing "perceive-scene strips unknown names, dormant arcs, secret beats, and forbidden raw keys"
    (let [w0 (core/new-world
               {:seed-facts [[:npc/stranger :entity/location :locale/origin]
                             [:npc/stranger :entity/name "Baron Vael"]
                             [:npc/stranger :entity/descriptor "a tall hooded stranger"]
                             [:npc/stranger :entity/status :alive]
                             [:player :dice {:roll 18}]
                             [:player :mka {:materia 5 :kinturgy 4 :aethel 6}]
                             [:player :raw-fortune 9]
                             [:player :raw-folly 2]
                             [:arc/courtship :arc/state :active]
                             [:arc/courtship :arc/summary "Courtship"]
                             [:arc/hidden :arc/state :dormant]
                             [:arc/hidden :arc/summary "Secret war"]
                             [:locale/origin :locale/anchors ["damp flagstones" "flickering sconce"]]]})
          w1 (:world (core/propose-transition
                       w0
                       {:set-focus :arc/courtship
                        :new-motifs (mapv #(str "motif-" %) (range 1 20))
                        :record-beat {:id :beat/hidden-plot
                                      :summary "Only the baron knows"
                                      :witnesses #{:npc/stranger}
                                      :publicity :secret}}))
          proj1 (core/perceive-scene w1)
          all-keys (collect-keys-deep proj1)
          w2 (:world (core/propose-transition w1 {:introduce-npcs [:npc/stranger]}))
          proj2 (core/perceive-scene w2)
          w-many (reduce (fn [w idx]
                           (:world (core/propose-transition
                                     w
                                     {:record-beat {:summary (str "Chronicle " idx)
                                                    :witnesses #{:player}
                                                    :publicity :local}})))
                         w2
                         (range 1 16))
          proj-many (core/perceive-scene w-many)]
      (is (s/valid? ::core/scene-projection proj1))
      (is (empty? (cset/intersection core/forbidden-projection-keys all-keys)))
      (is (= "a tall hooded stranger" (:display (first (:present proj1)))))
      (is (nil? (:known-name (first (:present proj1)))))
      (is (= [:arc/courtship] (mapv :id (:arcs proj1))))
      (is (= :arc/courtship (:player/foreground-focus proj1)))
      (is (empty? (:recent-beats proj1)))
      (is (= 12 (count (:avoid-echoes proj1))))
      (is (= "Baron Vael" (:display (first (:present proj2)))))
      (is (= "Baron Vael" (:known-name (first (:present proj2)))))
      (is (= 6 (count (:recent-beats proj-many)))))))

(deftest deterministic-replay-test
  (testing "replay-world reconstructs bit-for-bit identical world across all operations"
    (let [opts {:epoch-min 600
                :world-seed 1337
                :seed-facts [[:npc/elara :entity/location :locale/origin]
                             [:npc/elara :entity/name "Elara"]
                             [:npc/elara :entity/status :alive]
                             [:item/blade :item/holder :player]
                             [:item/blade :entity/status :intact]]}
          w0 (core/new-world opts)
          w1 (-> w0
                 (core/derive-tag :sunken-crypt :consecrated-ground)
                 (core/assert-fact :locale/vault :locale/tags #{:sunken-crypt})
                 (core/assert-fact :tmp/flag :flag/active true)
                 (core/retract-fact :tmp/flag :flag/active))
          w2 (:world (core/propose-transition
                       w1
                       {:dt-minutes 90
                        :move-to :locale/vault
                        :introduce-npcs [:npc/elara]
                        :wield-item :item/blade
                        :rel-delta {:target :npc/elara :delta 0.8}
                        :record-beat {:summary "Entered the vault"
                                      :entities [:npc/elara]
                                      :witnesses #{:player :npc/elara}
                                      :publicity :local}}))
          replayed (core/replay-world opts (:event-log w2))]
      (is (= (:facts w2) (:facts replayed)))
      (is (= (:hierarchy w2) (:hierarchy replayed)))
      (is (= (:turn w2) (:turn replayed)))
      (is (= (:next-seq w2) (:next-seq replayed)))
      (is (= w2 replayed)))))

(deftest generative-replay-and-hysteresis-property-test
  (testing "Arbitrary valid mutation sequences replay identically"
    (let [step-gen (gen/one-of
                     [(gen/fmap (fn [dt] {:kind :step :dt dt}) (gen/choose 0 180))
                      (gen/fmap (fn [n] {:kind :assert :k (keyword "tag" (str "k" n)) :v n})
                                (gen/choose 1 20))
                      (gen/fmap (fn [n] {:kind :derive :child (keyword (str "site-" n))})
                                (gen/choose 1 15))
                      (gen/fmap (fn [d] {:kind :rel :delta (/ d 10.0)})
                                (gen/choose -20 20))])
          result (tc/quick-check
                   40
                   (prop/for-all [steps (gen/vector step-gen 1 6)]
                     (let [opts {:epoch-min 420 :world-seed 42
                                 :seed-facts [[:npc/ally :entity/status :alive]]}
                           final-w (reduce
                                     (fn [w step]
                                       (case (:kind step)
                                         :step (:world (core/propose-transition
                                                         w
                                                         {:dt-minutes (:dt step)}))
                                         :assert (core/assert-fact w :prop/entity (:k step) (:v step))
                                         :derive (core/derive-tag w (:child step) :hallowed-ground)
                                         :rel (:world (core/propose-transition
                                                        w
                                                        {:rel-delta {:target :npc/ally
                                                                     :delta (:delta step)}}))))
                                     (core/new-world opts)
                                     steps)
                           replayed (core/replay-world opts (:event-log final-w))]
                       (and (= (:facts final-w) (:facts replayed))
                            (= (:turn final-w) (:turn replayed))
                            (= (:hierarchy final-w) (:hierarchy replayed))))))]
      (is (:pass? result))))
  (testing "Relationship hysteresis clamps per-turn delta to [-0.35, 0.35] and total to [-1.0, 1.0]"
    (let [result (tc/quick-check
                   40
                   (prop/for-all [raw-deltas (gen/vector (gen/choose -500 500) 1 6)]
                     (let [w0 (core/new-world {:seed-facts [[:npc/rival :entity/status :alive]]})]
                       (loop [w w0
                              remaining raw-deltas]
                         (if (empty? remaining)
                           true
                           (let [prev (double (or (get-in w [:facts [:rel :player :npc/rival] :rel/strength]) 0.0))
                                 d (/ (double (first remaining)) 100.0)
                                 w' (:world (core/propose-transition
                                              w
                                              {:rel-delta {:target :npc/rival :delta d}}))
                                 cur (double (get-in w' [:facts [:rel :player :npc/rival] :rel/strength]))
                                 actual-step (- cur prev)]
                             (if (and (<= -1.0 cur 1.0)
                                      (<= (- -0.35 1e-9) actual-step (+ 0.35 1e-9)))
                               (recur w' (rest remaining))
                               false)))))))]
      (is (:pass? result))))
  (testing "perceive-scene remains O(1)-bounded regardless of total historical beats"
    (let [result (tc/quick-check
                   20
                   (prop/for-all [beat-count (gen/choose 7 10)]
                     (let [w0 (core/new-world)
                           wf (reduce (fn [w idx]
                                        (:world (core/propose-transition
                                                  w
                                                  {:new-motifs [(str "echo-" idx)]
                                                   :record-beat {:summary (str "Event " idx)
                                                                 :witnesses #{:player}
                                                                 :publicity :local}})))
                                      w0
                                      (range beat-count))
                           proj (core/perceive-scene wf)]
                       (and (s/valid? ::core/scene-projection proj)
                            (<= (count (:recent-beats proj)) 6)
                            (<= (count (:avoid-echoes proj)) 12)
                            (<= (count (:anchors proj)) 8)))))]
      (is (:pass? result)))))

(deftest advance-to-time-of-day-and-wealth-conservation-test
  (testing ":advance-to-time-of-day advances same-day and next-day clocks cleanly and rejects invalid bands"
    (let [w-morn (core/new-world {:epoch-min 582})
          r-dusk (core/propose-transition w-morn {:advance-to-time-of-day :dusk})
          r-even (core/propose-transition w-morn {:dt-minutes 20 :advance-to-time-of-day :evening})
          r-next-morn (core/propose-transition w-morn {:advance-to-time-of-day :morning})
          r-plus-day-morn (core/propose-transition w-morn {:dt-minutes 1440 :advance-to-time-of-day :morning})
          r-bad (core/propose-transition w-morn {:advance-to-time-of-day :midnight-snack})]
      (is (true? (:accepted? r-dusk)))
      (is (= 1110 (get-in r-dusk [:derived :clock :epoch-min])))
      (is (= :dusk (get-in r-dusk [:derived :clock :time-of-day])))
      (is (= 1 (get-in r-dusk [:derived :clock :day])))
      (is (true? (:accepted? r-even)))
      (is (= 1200 (get-in r-even [:derived :clock :epoch-min])))
      (is (= :evening (get-in r-even [:derived :clock :time-of-day])))
      (is (= 1 (get-in r-even [:derived :clock :day])))
      (is (true? (:accepted? r-next-morn)))
      (is (= 1920 (get-in r-next-morn [:derived :clock :epoch-min])))
      (is (= :morning (get-in r-next-morn [:derived :clock :time-of-day])))
      (is (= 2 (get-in r-next-morn [:derived :clock :day])))
      (is (true? (:accepted? r-plus-day-morn)))
      (is (= 2022 (get-in r-plus-day-morn [:derived :clock :epoch-min])))
      (is (= 2 (get-in r-plus-day-morn [:derived :clock :day])))
      (is (false? (:accepted? r-bad)))
      (is (= :invalid-time-of-day (:kind (first (:violations r-bad)))))))
  (testing "Conserved :wealth-delta updates ledger wealth and wealth-tier cleanly"
    (let [w0 (core/new-world {:epoch-min 420})
          w1 (:world (core/propose-transition w0 {:dt-minutes 60 :wealth-delta 15}))
          w2 (:world (core/propose-transition w1 {:dt-minutes 60 :wealth-delta 100}))
          r-over (core/propose-transition w2 {:wealth-delta -200})]
      (is (= 15 (get-in w1 [:facts :player :ledger/wealth])))
      (is (= :modest (get-in w1 [:facts :player :ledger/wealth-tier])))
      (is (= 115 (get-in w2 [:facts :player :ledger/wealth])))
      (is (= :comfortable (get-in w2 [:facts :player :ledger/wealth-tier])))
      (is (false? (:accepted? r-over)))
      (is (= :negative-wealth-blocked (:kind (first (:violations r-over)))))))
  (testing "evaluate-effect-cues-by-id returns per-effect active sensory cues cleanly"
    (let [w (core/new-world
              {:seed-facts [[:loc/forge :locale/tags #{:forge}]
                            [:player :player/location :loc/forge]
                            [:eff/boon-0 :effect/when [:locale-tag :open-flame]]
                            [:eff/boon-0 :effect/grants {:domain :materia :delta 3 :sensory-cue "Frost veins cool the heat."}]
                            [:eff/boon-1 :effect/when [:locale-tag :hallowed-ground]]
                            [:eff/boon-1 :effect/grants {:domain :aethel :delta 2 :sensory-cue "Silver chime."}]]})]
      (is (= {:eff/boon-0 ["Frost veins cool the heat."]}
             (core/evaluate-effect-cues-by-id w))))))

(deftest layered-arcs-item-exclusion-station-and-companion-promotion-test
  (testing "Items with :item/descriptor never leak into :present as 'an unfamiliar figure'"
    (let [w (core/new-world
              {:seed-facts [[:loc/eaves :entity/descriptor "Rain-slick roof eaves"]
                            [:player :player/location :loc/eaves]
                            [:item/heel-of-bread :item/descriptor "a dry heel of rye bread"]
                            [:item/heel-of-bread :entity/location :loc/eaves]
                            [:item/heel-of-bread :entity/status :alive]
                            [:npc/corin :entity/descriptor "a weathered roofer in soaked wool"]
                            [:npc/corin :entity/location :loc/eaves]
                            [:npc/corin :entity/status :alive]]})
          proj (core/perceive-scene w)]
      (is (= [:npc/corin] (mapv :id (:present proj))))
      (is (not-any? #(= "an unfamiliar figure" (:display %)) (:present proj)))))
  (testing "Layered :set-focus keeps prior engaged arcs active, :set-station mutates rank/background, :promote-companion auto-follows across locales, and :realm beats commit cleanly"
    (let [w0 (core/new-world
               {:seed-facts [[:loc/scrub :entity/descriptor "Eastern Scrub"]
                             [:loc/village :entity/descriptor "Mill Village"]
                             [:player :player/location :loc/scrub]
                             [:player :player/station :noble]
                             [:player :player/background "long-lived sovereign"]
                             [:npc/briar :entity/name "Briar"]
                             [:npc/briar :entity/descriptor "a scarred one-eyed hill-cat"]
                             [:npc/briar :entity/location :loc/scrub]
                             [:npc/briar :entity/status :alive]]})
          w1 (:world (core/propose-transition
                       w0
                       {:dt-minutes 30
                        :set-focus :arc/succession
                        :record-beat {:summary "Signed the Charter of Abdication before the council."
                                      :witnesses #{:player}
                                      :publicity :realm
                                      :arc :arc/succession}}))
          w2 (:world (core/propose-transition
                       w1
                       {:dt-minutes 60
                        :set-focus :arc/quiet-orchard
                        :set-station {:rank :commoner :background "retired monarch tending grafted pear trees"}
                        :promote-companion :npc/briar}))
          w3 (:world (core/propose-transition w2 {:dt-minutes 45 :move-to :loc/village}))
          proj3 (core/perceive-scene w3)]
      (is (= :arc/quiet-orchard (:player/foreground-focus proj3)))
      (is (= #{:arc/succession :arc/quiet-orchard} (into #{} (map :id) (:arcs proj3))))
      (is (= :commoner (get-in w3 [:facts :player :player/station])))
      (is (= "retired monarch tending grafted pear trees" (get-in w3 [:facts :player :player/background])))
      (is (= :present (get-in w3 [:facts :npc/briar :companion/status])))
      (is (= :loc/village (get-in w3 [:facts :npc/briar :entity/location])))
      (is (= :realm (:publicity (first (:recent-beats proj3))))))))

(deftest unspoken-mastery-routines-offscreen-pulses-exchange-and-create-item-test
  (testing ":create-item, continuous diminishing-returns :practice-delta, and silent mastery bonus"
    (let [w0 (core/new-world {:epoch-min 480 :world-seed 91})
          w1 (:world (core/propose-transition
                       w0
                       {:dt-minutes 30
                        :create-item {:id :item/resonant-blade
                                      :descriptor "a salt-quenched fuller-channelled longsword"
                                      :holder :player
                                      :equip? true}
                        :practice-delta {:facet :endurance :delta 0.6 :cue "your lungs stay calm on the climb"}}))
          w2 (:world (core/propose-transition
                       w1
                       {:dt-minutes 30
                        :practice-delta {:facet :endurance :delta 0.6 :cue "your stride barely breaks on the third hill"}}))
          m1 (get-in w1 [:facts :player :player/mastery :endurance])
          m2 (get-in w2 [:facts :player :player/mastery :endurance])
          mc (get-in w2 [:facts :player :player/last-mastery-cue])]
      (is (= :player (get-in w1 [:facts :item/resonant-blade :item/holder])))
      (is (true? (get-in w1 [:facts :item/resonant-blade :item/equipped?])))
      (is (= 0.6 (:score m1)))
      (is (= 0 (:tier m1)))
      ;; Second 0.6 delta experiences smooth diminishing returns: 0.6 / (1 + 0.25 * 0.6) = 0.522 -> 1.122
      (is (> (:score m2) 1.0))
      (is (< (:score m2) 1.2))
      (is (= 1 (:tier m2)))
      (is (= 2 (:sessions m2)))
      (is (= :endurance (:facet mc)))
      (is (= 1 (core/mastery-bonus-for-facets w2 [:endurance])))))
  (testing "Soft NPC routines, off-screen relationship/agenda pulses, and zero-number multi-beat :exchange"
    (let [w0 (core/new-world
               {:epoch-min 480
                :world-seed 101
                :seed-facts [[:loc/home :entity/descriptor "Home Apothecary"]
                             [:loc/home :locale/materialized? true]
                             [:loc/home :locale/last-visited-min 480]
                             [:loc/frontier :entity/descriptor "Frontier Road"]
                             [:loc/frontier :locale/materialized? true]
                             [:player :player/location :loc/home]
                             [:npc/mira :entity/name "Mira"]
                             [:npc/mira :entity/descriptor "steady herbalist friend"]
                             [:npc/mira :entity/location :loc/home]
                             [:npc/mira :entity/status :alive]
                             [[:knows :player :npc/mira] :knowledge/name-known? true]
                             [[:rel :player :npc/mira] :rel/strength 0.65]]})
          w1 (:world (core/propose-transition
                       w0
                       {:dt-minutes 20
                        :npc-routine {:npc :npc/mira :schedule {:morning :loc/home :evening :loc/tavern}}
                        :npc-agenda {:npc :npc/mira :goal "search the frontier road for her vanished friend"
                                     :due-epoch-min (+ 480 (* 20 core/minutes-per-day))}
                        :exchange {:id :ex/council-debate :kind :debate :opponent :npc/chancellor
                                   :momentum 1 :leverage ["guild charter"] :stakes "control of the harbor"}}))
          ;; Leave home abruptly and travel 30 days forward!
          w2 (:world (core/propose-transition
                       w1
                       {:dt-minutes (* 30 core/minutes-per-day)
                        :move-to :loc/frontier
                        :exchange {:momentum 2 :leverage ["guild charter" "crowd murmur"]}}))
          preds (core/predict-npc-locations w1)
          pulses (core/offscreen-relationship-pulses w2)
          safe-ex (core/narrator-safe-exchange w2)
          w3 (:world (core/propose-transition w2 {:dt-minutes 10 :exchange {:status :resolved :outcome "Charter carried."}}))]
      (is (= :loc/home (:usual-location (first preds))))
      (is (true? (:familiar? (first preds))))
      (is (= 1 (count pulses)))
      (is (= :npc/mira (:id (first pulses))))
      (is (true? (:agenda-due? (first pulses))))
      (is (= :devoted (:relationship-band (first pulses))))
      (is (= :commanding (:tension safe-ex)))
      (is (not (contains? safe-ex :momentum)))
      (is (nil? (core/narrator-safe-exchange w3)))
      (is (= "Charter carried." (get-in w3 [:facts :world/exchange :exchange/last-resolved])))))
  (testing ":move-npcs, co-present :witnesses automatic presence sync, and :rel-delta :npc alias"
    (let [w0 (core/new-world
               {:epoch-min 480
                :seed-facts [[:loc/loft :entity/descriptor "Press Loft"]
                             [:loc/loft :locale/materialized? true]
                             [:loc/yard :entity/descriptor "Orchard Yard"]
                             [:loc/yard :locale/materialized? true]
                             [:player :player/location :loc/loft]
                             [:npc/della :entity/name "Della Fennick"]
                             [:npc/della :entity/location :loc/yard]
                             [:npc/della :entity/status :alive]
                             [:npc/yenna :entity/name "Yenna"]
                             [:npc/yenna :entity/location :loc/loft]
                             [:npc/yenna :entity/status :alive]]})
          ;; Della walks into the loft as co-present witness + :rel-delta uses :npc alias!
          tr1 (core/propose-transition
                w0
                {:dt-minutes 8
                 :introduce-npcs [:npc/della]
                 :rel-delta [{:npc :npc/della :delta 0.2}]
                 :record-beat {:summary "Della carried warm bread and cider up into the loft."
                               :entities [:player :npc/della]
                               :witnesses #{:player :npc/yenna :npc/della}
                               :publicity :secret}})
          w1 (:world tr1)
          ;; Explicit :move-npcs moves Yenna out to :loc/yard while keeping Della in :loc/loft
          tr2 (core/propose-transition
                w1
                {:dt-minutes 5
                 :move-npcs [{:npc :npc/yenna :to :loc/yard}]})
          w2 (:world tr2)]
      (is (true? (:accepted? tr1)))
      (is (= :loc/loft (get-in w1 [:facts :npc/della :entity/location])))
      (is (== 0.2 (get-in w1 [:facts [:rel :player :npc/della] :rel/strength])))
      (is (true? (:accepted? tr2)))
      (is (= :loc/yard (get-in w2 [:facts :npc/yenna :entity/location])))
      (is (= :loc/loft (get-in w2 [:facts :npc/della :entity/location]))))))
