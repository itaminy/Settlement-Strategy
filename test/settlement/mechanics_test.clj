(ns settlement.mechanics-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.world :as world]))

(deftest gathering-timing-tools-and-interruption
  (let [clock (atom 0)
        tree [1 0]
        stone [0 1]]
    (with-redefs [world/world (ref {:players {1 {:x 0 :y 0}} :objects {tree :tree stone :stone}})
                  world/gathering (ref {})
                  world/now-ns #(deref clock)]
      (is (= :no-matching-resource (:code (world/start-gather! 1 :a "far" {:position [3 0]}))))
      (is (= :invalid-position (:code (world/start-gather! 1 :a "bad" {:position ["x" 0]}))))
      (doseq [[position duration] [[tree 3000] [stone 4000]]]
        (let [{:keys [operation-id duration-ms]} (world/start-gather! 1 :a "bare" {:position position})]
          (is (= duration duration-ms))
          (is (= :too-early (:code (world/update-gather! 1 :a operation-id true))))
          (is (= :no-active-gather (:code (world/update-gather! 1 :b operation-id true))))
          (world/cancel-gather! 1 :a operation-id nil)
          (is (= :no-active-gather (:code (world/update-gather! 1 :a operation-id true))))))
      (world/change-player-items! 1 {:axe 1 :pickaxe 1})
      (let [axe (world/start-gather! 1 :a "axe" {:position tree})
            id (:operation-id axe)]
        (is (= 1000 (:duration-ms axe)))
        (is (= id (:operation-id (world/start-gather! 1 :a "axe" {:position tree}))))
        (is (= :gather-attempt-conflict
               (:code (world/start-gather! 1 :a "axe" {:position stone}))))
        (reset! clock 1000000000)
        (is (= :wood (:resource (world/update-gather! 1 :a id true))))
        (is (= :no-active-gather (:code (world/update-gather! 1 :a id true)))))
      (let [pick (world/start-gather! 1 :a "pick" {:position stone})]
        (is (= 1500 (:duration-ms pick)))
        (reset! clock 2501000000)
        (is (= :gather-cancelled (:code (world/update-gather! 1 :a (:operation-id pick) true)))))
      (let [pick (world/start-gather! 1 :a "move" {:position stone})]
        (is (world/move-player 1 :right))
        (is (= :no-active-gather (:code (world/update-gather! 1 :a (:operation-id pick) true)))))
      (is (= {:wood 1 :stone 0 :axe 1 :pickaxe 1} (:items (world/player-inventory 1)))))))

(deftest restoration-waits-for-an-empty-cell
  (let [waits (atom [])
        position [1 0]]
    (with-redefs [world/world (ref {:players {1 {:x 1 :y 0}} :objects {}})
                  world/wait-for-restore (fn [ms]
                                           (swap! waits conj ms)
                                           (when (= ms 1000) (world/move-player 1 :right)))]
      (is (nil? (deref (world/schedule-resource-restore position :stone) 3000 ::timeout)))
      (is (= [30000 1000] @waits))
      (is (= :stone (get-in (world/get-world) [:objects position])))
      (is (= :exists (world/restore-resource position :tree))))))
