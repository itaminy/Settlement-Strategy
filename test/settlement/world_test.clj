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


(deftest red-victory-and-old-restore-cannot-change-the-new-match
  (let [clock (atom 1000000000)
        objects (into {} (concat (for [x [2 5 8 11]]
                                   [[x 4] {:type :building :kind :mine :team :red}])
                                 [[[14 4] {:type :building :kind :house :team :blue}]]))]
    (with-redefs [world/world (ref {:players {2 {:x 10 :y 10 :team :red}} :objects objects
                                   :match world/initial-match :match-started-at 0})
                  world/gathering (ref {2 {:operation-id "old"}})
                  world/now-ns #(deref clock)
                  world/wait-for-restore (fn [_] nil)]
      (world/change-player-items! 2 {:wood 10 :stone 20})
      (is (= :ok (:status (world/build! 2 :mine [11 10]))))
      (is (= {:scores {:blue 15 :red 100} :phase :finished :winner :red} (:match (world/get-world))))
      (is (= :match-finished (world/restore-resource [0 0] :tree 0)))
      (is (= :match-finished (:code (world/change-player-items! 2 {:wood 1}))))
      (is (empty? @world/gathering))
      (reset! clock 9000000000)
      (is (= 1000 (:match-duration-ms (world/get-world))))
      (is (= :ok (:status (world/restart-match! 2 0))))
      (is (= :stale-match (world/restore-resource [0 0] :tree 0)))
      (is (nil? (deref (world/schedule-resource-restore [0 0] :stone 0) 3000 ::timeout)))
      (is (= world/initial-objects (:objects (world/get-world))))
      (is (= :red (get-in (world/get-world) [:previous-match :result :winner]))))))
