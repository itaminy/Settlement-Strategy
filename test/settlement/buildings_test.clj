(ns settlement.buildings-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.buildings :as buildings]
            [settlement.layout :as layout]
            [settlement.world :as world]))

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
