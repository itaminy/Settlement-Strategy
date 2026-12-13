(ns settlement.settlement-design-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.config :as config]
            [settlement.buildings :as buildings]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]
            [settlement.settlement-design :as design]
            [settlement.world :as world]))

(deftest neutral-plans-keep-network-and-resources
  (let [base (with-redefs [config/settlement-design? false] (layout/generate-world 592321))
        previous (:objects base)
        roads (:roads base)]
    (with-redefs [config/settlement-design? true]
      (let [reserved (layout/protected-construction-cells
                      previous roads (:mountain-region base) (:canyon-region base))
            plan #(design/plan previous roads reserved
                               layout/reachable-cells layout/neighbors %)
            {:keys [objects placements surfaces moved clearing]} (plan 592321)
            open (layout/reachable-cells objects layout/spawn-position)
            resources #(into {} (filter (comp #{:tree :stone} val)) %)
            stock (fn [objects [x y]]
                    (frequencies (for [[[a b] kind] (resources objects)
                                       :when (<= (+ (abs (- x a)) (abs (- y b))) 7)] kind)))]
        (is (= 135 (count placements)))
        (is (= 196 (count (mapcat :cells (vals placements)))))
        (is (= (frequencies (vals (resources previous))) (frequencies (vals (resources objects)))))
        (is (= (into {} (map (fn [[from kind]] [(get moved from from) kind]))
                     (resources previous))
               (resources objects)))
        (is (not-any? (resources objects) clearing))
        (doseq [start [layout/spawn-position landscape/red-spawn]]
          (is (= (stock previous start) (stock objects start))))
        (is (every? design/town-cell? (keys placements)))
        (is (empty? (remove #(or (objects %) (open %))
                            (layout/reachable-cells previous layout/spawn-position))))
        (let [supports (set (:cells (placements design/main-gate)))]
          (is (every? open (remove supports (conj design/exits design/square)))))
        (is (every? open roads))
        (is (buildings/access-safe? {:players {} :objects objects} objects))
        (is (every? open (keys surfaces)))
        (is (nil? (plan 592322)))
        (is (= placements (:placements (plan 592321))))
        (doseq [seed [-1 42 592322]]
          (is (nil? (:settlement (layout/generate-world seed)))))
        (is (= 1 (count (filter :gate? (vals placements)))))
        (doseq [{:keys [cell cells door gate?]} (vals placements)]
          (is (every? #(= :terrain-blocked (objects %)) cells))
          (when door (is (open door)))
          (when gate?
            (is (open cell))
            (is (open (update cell 1 dec)))))
        (doseq [start [layout/spawn-position landscape/red-spawn]
                dx (range -3 4) dy (range -3 4)
                :when (<= (+ (abs dx) (abs dy)) 3)
                :let [p (mapv + start [dx dy])]]
          (is (= (previous p) (objects p))))
        (is (= {:blue 0 :red 0} (get-in (world/get-world) [:match :scores])))))))
