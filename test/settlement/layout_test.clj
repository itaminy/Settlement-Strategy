(ns settlement.layout-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.config :as config]
            [settlement.canyon-system :as canyon]
            [settlement.mountain-system :as mountain]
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
    (let [{:keys [objects roads]} (layout/generate-world seed)
          reachable (layout/reachable-cells objects layout/spawn-position)]
      (is (contains? reachable landscape/red-spawn))
      (is (empty? (remove reachable roads)) (str "Seed " seed))
      (is (some #{:water} (vals objects)))
      (is (empty? (layout/reachable-cells objects [-1 0])))
      (is (empty? (layout/reachable-cells objects (ffirst (filter #(= :water (val %)) objects)))))
      (doseq [[x y] [layout/spawn-position landscape/red-spawn]]
        (let [stock (set (for [[[cx cy :as cell] kind] objects
                               :when (and (#{:tree :stone} kind)
                                          (<= (+ (abs (- x cx)) (abs (- y cy))) 7)
                                          (some reachable (layout/neighbors cell)))]
                           kind))]
          (is (= #{:tree :stone} stock))))
      (is (empty? (for [[cell kind] objects
                        :when (and (#{:tree :stone} kind)
                                   (not-any? reachable (layout/neighbors cell)))]
                    cell))))))


(deftest regional-obstacles-preserve-mountain-and-canyon-access
  (let [seed mountain/baked-seed
        objects (layout/generate-objects seed)
        reached (layout/reachable-cells objects layout/spawn-position)
        walls (set (keep (fn [[p kind]] (when (= :terrain-blocked kind) p)) objects))]
    (binding [landscape/*seed* seed
              landscape/*landscape* (landscape/generate seed)]
      (is (some #(and (mountain/southwest? %) (>= (mountain/surface-height %) 0.8)) walls))
      (is (some #(and (canyon/region? %) (> (canyon/ravine-depth %) 0.95)) walls))
      (is (not-any? walls canyon/decks))
      (is (every? reached canyon/portal))
      (is (every? reached (remove #(= :water (objects %)) canyon/decks)))
      (is (every? reached (mapcat :steps mountain/stairways))))
    (doseq [seed [-1 0 1 592321 8675309]]
      (let [{:keys [objects roads water-blocks bridge-cells canyon-region]} (layout/generate-world seed)
            reached (layout/reachable-cells objects layout/spawn-position)]
        (is (= objects (layout/generate-objects seed)))
        (let [crossings (into roads (concat (:portal canyon-region) (keys (:lifts canyon-region))))
              water (apply dissoc water-blocks crossings)
              connected (layout/reachable-cells water layout/spawn-position)]
          ;; Dry islets encircled by lakes stay outside the playable component.
          (is (empty? (remove #(or (objects %) (reached %)) connected)))
          (is (empty? (remove reached bridge-cells)))
          (is (empty? (for [[cell kind] objects
                            :when (and (= :water kind) (not (water-blocks cell)))]
                        cell)))
          (is (empty? (remove objects (keys water)))))
        (is (every? (fn [[p kind]]
                      (or (not (#{:tree :stone} kind)) (some reached (layout/neighbors p))))
                    objects))))))


(deftest original-water-and-biomes-on-release-seed
  (let [seed 592321
        terrain (landscape/generate seed)
        {:keys [objects roads mountain-region canyon-region]} (layout/generate-world seed)
        biomes (into #{} (map landscape/classify) (vals (:climate terrain)))]
    (is (= terrain (landscape/generate seed)))
    (is (not= (:shore-masks terrain) (:shore-masks (landscape/generate 42))))
    (is (every? biomes [:conifer :deciduous :plains :swamp :mountains :snow :desert]))
    (is (= 10000 (count (:shore-masks terrain))))
    (is (every? #(= :water (objects %)) [[49 70] [24 69] [90 79] [75 89]]))
    (when config/settlement-design?
      (is (= 1014085647 (hash [objects roads mountain-region canyon-region]))))
    (is (every? (set (map second (keys (:bridges terrain)))) landscape/crossings))))
