(ns settlement.buildings-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.buildings :as buildings]
            [settlement.layout :as layout]
            [settlement.world :as world])
  (:import [java.util.concurrent CyclicBarrier TimeUnit]))

(deftest all-building-types-charge-the-original-cost
  (doseq [[kind size cost hp] [[:fence [1 1] {:wood 2} 50]
                               [:house [2 2] {:wood 15 :stone 10} 200]
                               [:sawmill [2 2] {:wood 20 :stone 10} 240]
                               [:mine [2 1] {:wood 10 :stone 20} 260]
                               [:watchtower [2 1] {:wood 10 :stone 8} 150]]]
    (with-redefs [world/world (ref {:players {1 {:x 10 :y 10 :team :red}} :objects {}})
                  world/gathering (ref {})]
      (let [anchor [11 10]]
        (is (= :insufficient-items (:code (world/build! 1 kind anchor))))
        (is (empty? (:objects (world/get-world))))
        (world/change-player-items! 1 cost)
        (let [before (world/get-world)
              preview (world/check-build 1 kind anchor)]
          (is (= :ok (:status preview)))
          (is (= cost (:cost preview)))
          (is (= (apply * size) (count (:cells preview))))
          (is (= before (world/get-world))))
        (let [{:keys [status building]} (world/build! 1 kind anchor)]
          (is (= :ok status))
          (is (= [kind 1 :red hp hp] ((juxt :kind :owner-id :team :hp :max-hp) building)))
          (is (uuid? (:building-id building)))
          (is (= {:wood 0 :stone 0 :axe 0 :pickaxe 0} (:items (world/player-inventory 1))))
          (is (every? #(not (world/free-cell? (world/get-world) %)) (buildings/cells anchor building))))))))

(deftest checks-full-footprint-and-protects-access
  (with-redefs [world/world (ref {:players {1 {:x 1 :y 1 :team :blue}}
                                 :objects {[0 0] :tree [1 0] :water}})]
    (world/change-player-items! 1 {:wood 40 :stone 40})
    (let [before (world/get-world)]
      (doseq [[kind position code] [[:fence [0 1] :blocks-access]
                                    [:fence [1 1] :player-blocked]
                                    [:house [0 0] :object-blocked]
                                    [:house [99 99] :out-of-bounds]
                                    [:fence [23 25] :protected-area]
                                    [:fence [22 25] :protected-area]
                                    [:fence [50 25] :protected-area]
                                    [:fence [10 10] :too-far]
                                    [:boat [2 1] :unknown-building]
                                    [:fence [2] :invalid-position]]]
        (is (= code (:code (world/build! 1 kind position))))
        (is (= before (world/get-world))))))
  (with-redefs [world/world (ref {:players {1 {:x 11 :y 12 :team :blue}}
                                 :objects {[10 10] {:type :building :kind :house}}})]
    (is (= :object-blocked (:code (world/move-player-result 1 :up))))
    (is (= :exists (world/restore-resource [11 11] :tree)))))

(deftest can-build-on-the-a3-map
  (with-redefs [world/world (ref {:players {1 {:x 23 :y 20 :team :blue}}
                                 :objects layout/initial-objects})
                world/gathering (ref {})]
    (world/change-player-items! 1 {:wood 2})
    (is (= :ok (:status (world/build! 1 :fence [24 20]))))
    (is (= :blue (get-in (world/get-world) [:objects [24 20] :team])))))

(deftest attack-checks-team-distance-cooldown-and-replay
  (let [id (random-uuid) clock (atom 0)
        house {:type :building :kind :house :team :red :owner-id 2
               :building-id id :hp 20 :max-hp 200}]
    (with-redefs [world/world (ref {:players {1 {:x 11 :y 12 :team :blue}
                                              2 {:x 12 :y 10 :team :red}
                                              3 {:x 1 :y 1 :team :blue}}
                                    :objects {[10 10] house}
                                    :match {:scores {:blue 0 :red 15} :phase :active}})
                  world/now-ns #(deref clock)]
      (is (= :invalid-target-team (:code (world/attack-building! 2 [10 10] id 1))))
      (is (= :too-far (:code (world/attack-building! 3 [10 10] id 1))))
      (is (= :stale-building (:code (world/attack-building! 1 [11 11] (random-uuid) 1))))
      (let [hit (world/attack-building! 1 [11 11] id 2)]
        (is (= 10 (:hp hit)))
        (is (= hit (world/attack-building! 1 [11 11] id 2)))
        (is (= 10 (get-in (world/get-world) [:objects [10 10] :hp]))))
      (is (= :attack-cooldown (:code (world/attack-building! 1 [11 11] id 3))))
      (reset! clock 1000000000)
      (is (true? (:destroyed? (world/attack-building! 1 [11 11] id 4))))
      (is (= {:blue 0 :red 0} (get-in (world/get-world) [:match :scores])))
      (is (every? #(world/free-cell? (world/get-world) %) (buildings/cells [10 10] house))))))

(deftest repair-checks-ownership-cost-limit-and-concurrent-replay
  (let [id (random-uuid)]
    (with-redefs [world/world (ref {:players {1 {:x 9 :y 10 :team :blue}
                                              2 {:x 10 :y 9 :team :blue}
                                              3 {:x 12 :y 10 :team :red}}
                                    :objects {[10 10] {:type :building :kind :house :owner-id 1
                                                       :team :blue :building-id id :hp 195 :max-hp 200}}})]
      (is (= :not-building-owner (:code (world/repair-building! 2 [10 10] id 1))))
      (is (= :invalid-target-team (:code (world/repair-building! 3 [11 10] id 1))))
      (is (= :insufficient-items (:code (world/repair-building! 1 [10 10] id 1))))
      (is (= 195 (get-in (world/get-world) [:objects [10 10] :hp])))
      (world/change-player-items! 1 {:wood 2})
      (let [gate (CyclicBarrier. 2)
            repair (fn [] (future (.await gate 3 TimeUnit/SECONDS) (world/repair-building! 1 [10 10] id 2)))
            a (repair) b (repair)
            left (deref a 5000 {}) right (deref b 5000 {})]
        (is (= left right))
        (is (= [:ok 200 5] ((juxt :status :hp :restored-hp) left)))
        (is (= 1 (get-in (world/player-inventory 1) [:items :wood])))
        (is (= :building-at-full-hp (:code (world/repair-building! 1 [10 10] id 3))))))))
