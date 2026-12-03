(ns settlement.world-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]
            [settlement.players :as players]
            [settlement.world :as world])
  (:import [java.util.concurrent CyclicBarrier TimeUnit]))

(defn- position [id]
  (players/position (get-in (world/get-world) [:players id])))

(deftest registers-players-on-the-generated-map
  (with-redefs [world/world (ref {:players {} :objects layout/initial-objects})]
    (is (true? (world/add-player 1 "Alice")))
    (is (= layout/spawn-position (position 1)))
    (let [snapshot (world/get-world)]
      (is (nil? (world/add-player 1 "Duplicate")))
      (is (= snapshot (world/get-world))))
    (is (true? (world/add-player 2 "Bob")))
    (is (some #{(position 2)} (layout/neighbors layout/spawn-position)))
    (is (true? (world/add-player 3 "Red" :red)))
    (is (= landscape/red-spawn (position 3)))
    (is (= :red (get-in (world/get-world) [:players 3 :team])))
    (is (identical? layout/initial-objects (:objects (world/get-world))))
    (is (= 3 (count (set (map position [1 2 3])))))))

(deftest validates-steps-before-updating-the-world
  (with-redefs [world/world (ref {:players {1 {:name "Alice" :x 0 :y 0}
                                          2 {:name "Bob" :x 1 :y 1}}
                                 :objects {[1 0] :water [0 2] :stone}})]
    (let [snapshot (world/get-world)]
      (doseq [[id direction code] [[9 :right :player-not-found]
                                   [1 :diagonal :invalid-direction]
                                   [1 :left :out-of-bounds]
                                   [1 :right :object-blocked]]]
        (is (= code (:code (world/move-player-result id direction))))
        (is (= snapshot (world/get-world)))))
    (let [before (world/get-world)]
      (is (true? (world/move-player 1 :down)))
      (is (= [0 0] (players/position (get-in before [:players 1]))))
      (is (= [0 1] (position 1))))
    (is (= :player-blocked (:code (world/move-player-result 1 :right))))
    (is (= :object-blocked (:code (world/move-player-result 1 :down))))
    (is (= [0 1] (position 1)))))

(deftest only-one-concurrent-step-can-claim-a-cell
  (with-redefs [world/world (ref {:players {1 {:x 0 :y 0} 2 {:x 2 :y 0}}
                                 :objects {}})]
    (let [barrier (CyclicBarrier. 2)
          step (fn [id direction]
                 (future
                   (.await barrier 3 TimeUnit/SECONDS)
                   (world/move-player-result id direction)))
          left (step 1 :right)
          right (step 2 :left)
          results [(deref left 5000 {}) (deref right 5000 {})]]
      (is (= {:ok 1 :error 1} (frequencies (map :status results))))
      (is (= [:player-blocked] (keep :code results)))
      (is (= 1 (count (filter #{[1 0]} (map position [1 2])))))
      (is (not= (position 1) (position 2))))))
