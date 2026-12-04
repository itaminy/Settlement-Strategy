(ns settlement.inventory-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.inventory :as inventory]
            [settlement.world :as world])
  (:import [java.util.concurrent CyclicBarrier TimeUnit]))

(deftest crafting-costs-and-inventory-isolation
  (with-redefs [world/world (ref {:players {} :objects world/initial-objects})]
    (is (world/add-player 1 "A"))
    (is (world/add-player 2 "B"))
    (is (= inventory/empty-inventory (world/player-inventory 1)))
    (is (= {:status :error :code :insufficient-items} (world/craft! 1 :axe)))
    (is (= {:status :error :code :unknown-recipe} (world/craft! 1 :boat)))
    (is (world/collect-resource 1 :wood 5))
    (is (world/collect-resource 1 :stone 5))
    (is (nil? (world/collect-resource 1 :axe 1)))
    (is (nil? (world/collect-resource 1 :wood -1)))
    (is (= {:status :ok} (world/craft! 1 :axe)))
    (is (= {:wood 2 :stone 3 :axe 1 :pickaxe 0} (:items (world/player-inventory 1))))
    (is (= {:status :ok} (world/craft! 1 :pickaxe)))
    (is (= {:wood 0 :stone 0 :axe 1 :pickaxe 1} (:items (world/player-inventory 1))))
    (is (= inventory/empty-inventory (world/player-inventory 2)))))

(deftest concurrent-crafts-cannot-spend-the-same-materials
  (with-redefs [world/world (ref {:players {1 {:inventory {:items {:wood 3 :stone 2 :axe 0 :pickaxe 0}}}}})]
    (let [barrier (CyclicBarrier. 2)
          craft (fn [] (future (.await barrier 3 TimeUnit/SECONDS) (world/craft! 1 :axe)))
          a (craft)
          b (craft)]
      (is (= {:ok 1 :error 1} (frequencies (map :status [(deref a 5000 {}) (deref b 5000 {})]))))
      (is (= {:wood 0 :stone 0 :axe 1 :pickaxe 0} (:items (world/player-inventory 1)))))))
