(ns aethel.odoyle-test
  "Verification suite for the authentic net.sekao/odoyle-rules 1.3.1 RETE
  engine syncing with aethel.world across all core invariants."
  (:require [clojure.test :refer [deftest is testing]]
            [aethel.odoyle :as odoyle]
            [aethel.world :as world]))

(deftest world->session-and-incremental-sync-parity-test
  (testing "Incremental sync-world-delta produces identical RETE query outputs to full world->session"
    (let [w0 (world/new-world
               {:epoch-min 420
                :seed-facts [[:loc/inn :entity/descriptor "warm hearth room"]
                             [:loc/inn :locale/tags #{:hearth}]
                             [:loc/inn :locale/materialized? true]
                             [:loc/inn :locale/last-visited-min 420]
                             [:loc/crypt :entity/descriptor "mossy sunken cemetery"]
                             [:loc/crypt :locale/tags #{:cemetery :stone}]
                             [:player :player/location :loc/inn]
                             [:player :player/posture :standing]
                             [:player :player/bodily-state :hale]
                             [:player :player/foreground-focus :arc/courtship]
                             [:player :algebra/sig {:materia 0.34 :kinturgy 0.33 :aethel 0.33 :scale 9.0}]
                             [:npc/mara :entity/name "Mara"]
                             [:npc/mara :entity/descriptor "woman smelling of sage"]
                             [:npc/mara :entity/location :loc/inn]
                             [:npc/mara :entity/status :alive]
                             [:npc/mara :npc/priorities #{:care-for-entity}]
                             [:npc/lyra :entity/name "Lyra"]
                             [:npc/lyra :entity/descriptor "hooded scout"]
                             [:npc/lyra :entity/location :loc/inn]
                             [:npc/lyra :entity/status :alive]
                             [:npc/lyra :companion/status :present]
                             [:arc/courtship :arc/state :foreground]
                             [:arc/church-hunt :arc/state :dormant]
                             [:item/sunblade :item/holder :player]
                             [:item/sunblade :item/equipped? true]
                             [:item/sunblade :entity/status :alive]
                             [:eff/hallowed-edge :effect/when [:all-of [:equipped :item/sunblade]
                                                                       [:locale-tag :hallowed-ground]]]
                             [:eff/hallowed-edge :effect/grants {:modifiers [{:domain :combat :delta 3}]
                                                                 :sensory-cues ["The iron hilt warms against your palm."]}]
                             [:commit/rent :commitment/status :open]
                             [:commit/rent :commitment/due-epoch-min 2000]]})
          s0 (odoyle/world->session w0)
          q0 (odoyle/query-engine-state s0 w0)]
      (is (= 2 (count (:present-actors q0))))
      (is (= {} (:known-names q0)))
      (is (every? #(nil? (:known-name %)) (:present-actors q0)))
      (is (= [:npc/lyra] (:active-companions q0)))
      (is (= [{:id :arc/courtship :state :foreground}] (:active-arcs q0)))
      (is (= [:arc/church-hunt] (:dormant-arcs q0)))
      (is (empty? (:due-commitments q0)))
      (is (empty? (:stale-locales q0)))
      (is (true? (:asymmetric-stakes? q0)))
      (is (= [:item/sunblade] (:held-items q0)))
      (is (empty? (get-in q0 [:active-effects :active-effects])))

      ;; First introduce Mara and move to cemetery, then advance 2000 min so :loc/inn goes stale & commitment comes due
      (let [res1 (world/propose-transition
                   w0
                   {:dt-minutes 15
                    :introduce-npcs [:npc/mara]
                    :move-to :loc/crypt
                    :intent :flee})
            w1 (:world res1)
            s1 (odoyle/sync-world-delta s0 w0 w1)
            res2 (world/propose-transition w1 {:dt-minutes 2000})
            w2 (:world res2)
            s2-sync (odoyle/sync-world-delta s1 w1 w2)
            s2-full (odoyle/world->session w2)
            q-sync (odoyle/query-engine-state s2-sync w2)
            q-full (odoyle/query-engine-state s2-full w2)
            proj (odoyle/project-scene-via-odoyle s2-sync w2)]
        (is (true? (:accepted? res1)))
        (is (true? (:accepted? res2)))
        (is (= q-full q-sync))
        ;; Companion Lyra traveled automatically to :loc/crypt!
        (is (= [:npc/lyra] (:active-companions q-sync)))
        ;; Mara is now known by name
        (is (= {:npc/mara "Mara"} (:known-names q-sync)))
        ;; Commitment is now due in O'Doyle RETE!
        (is (= [:commit/rent] (mapv :id (:due-commitments q-sync))))
        ;; Departed inn is now stale (>= 1440 min) in O'Doyle RETE!
        (is (= [:loc/inn] (mapv :locale (:stale-locales q-sync))))
        ;; Conditional hallowed blade fired automatically via isa? :cemetery -> :hallowed-ground!
        (is (= [:eff/hallowed-edge] (get-in q-sync [:active-effects :active-effects])))
        (is (= ["The iron hilt warms against your palm."]
               (:active-effect-cues proj)))
        ;; Dormant church hunt still isolated out of projected arcs
        (is (every? #(not= :dormant (:arc/state %)) (:arcs proj)))))))

(deftest priority-collision-detection-in-odoyle-test
  (testing "O'Doyle RETE fires priority collisions when player intent clashes with present living NPC"
    (let [w (world/new-world
              {:seed-facts [[:loc/room :entity/descriptor "quiet chamber"]
                            [:player :player/location :loc/room]
                            [:player :player/intent :flee]
                            [:npc/healer :entity/descriptor "weary healer"]
                            [:npc/healer :entity/location :loc/room]
                            [:npc/healer :entity/status :alive]
                            [:npc/healer :npc/priorities #{:care-for-entity :keep-peace}]]})
          sess (odoyle/world->session w)
          q (odoyle/query-engine-state sess w)]
      (is (= 1 (count (:priority-collisions q))))
      (is (= :npc/healer (:npc (first (:priority-collisions q)))))
      (is (= [:care-for-entity] (:conflicting-priorities (first (:priority-collisions q))))))))
