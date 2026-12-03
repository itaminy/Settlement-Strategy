(ns settlement.layout-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.config :as config]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]))

(deftest deterministic-terrain-and-layout
  (is (= (* config/world-width config/world-height) (count (landscape/cells))))
  (is (= layout/initial-objects (layout/generate-objects)))
  (is (= (layout/generate-objects 42) (layout/generate-objects 42)))
  (is (not= (layout/generate-objects 42) (layout/generate-objects 43)))
  (is (every? config/in-bounds? (keys layout/initial-objects)))
  (is (= #{[1 0] [0 1]} (set (layout/neighbors [0 0])))))

(deftest road-and-starting-resources-are-accessible
  (doseq [seed [config/world-seed 42 43]]
    (let [objects (layout/generate-objects seed)
          reachable (layout/reachable-cells objects layout/spawn-position)]
      (is (contains? reachable landscape/red-spawn))
      (is (every? reachable layout/road-cells))
      (is (some #{:water} (vals objects)))
      (is (empty? (layout/reachable-cells objects [-1 0])))
      (is (empty? (layout/reachable-cells objects (ffirst (filter #(= :water (val %)) objects)))))
      (doseq [[x y] [layout/spawn-position landscape/red-spawn]]
        (is (= :tree (objects [(dec x) (dec y)])))
        (is (= :stone (objects [(inc x) (inc y)]))))
      (is (every? (fn [[cell kind]]
                    (or (= :water kind) (some reachable (layout/neighbors cell))))
                  objects)))))
