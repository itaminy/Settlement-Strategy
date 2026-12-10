(ns settlement.layout
  (:require [clojure.set :as set]
            [settlement.canyon-system :as canyon]
            [settlement.config :as config]
            [settlement.mountain-system :as mountain]
            [settlement.southern :as southern]
            [settlement.settlement-design :as design]
            [settlement.landscape :as landscape]))

(def spawn-position [23 25])

(defn- ellipse [[x y] [cx cy rx ry]]
  (+ (Math/pow (/ (- x cx) (double rx)) 2) (Math/pow (/ (- y cy) (double ry)) 2)))
(defn- organic-inside? [[x y :as p] shape]
  (< (ellipse p shape) (+ 1.0 (* 0.13 (Math/sin (+ (* x 0.71) (* y 0.37))))
                              (* 0.09 (Math/cos (- (* x 0.43) (* y 0.61)))))))
(defn start-area? [p]
  (boolean (some (fn [[x y]] (organic-inside? p [x y 3.5 2.5]))
                 [spawn-position landscape/red-spawn])))

(defn neighbors [[x y]]
  (filter config/in-bounds? [[(inc x) y] [(dec x) y] [x (inc y)] [x (dec y)]]))

(defn- flood [allowed origin]
  (loop [frontier #{origin} seen #{origin}]
    (if (empty? frontier) seen
      (let [next (into #{} (comp (mapcat neighbors) (filter allowed) (remove seen)) frontier)]
        (recur next (into seen next))))))

(defn reachable-cells [objects origin]
  (let [allowed? #(and (config/in-bounds? %) (not (contains? objects %)))]
    (if (allowed? origin)
      (flood allowed? origin)
      #{})))

(defn generate-roads []
  (let [[start-x y] spawn-position
        end-x (first landscape/red-spawn)]
    (into #{} (map #(vector % y)) (range start-x (inc end-x)))))

(def road-cells (generate-roads))

(defn road? [x y]
  (contains? road-cells [x y]))

(defn- resource-placements []
  ;; Space deposits apart and leave both approaches to the crossing clear.
  (for [y (range 4 (- config/world-height 2) 5)
        x (range 4 (- config/world-width 2) 5)
        :let [cell [x y]
              density (landscape/variation :resource-density cell)]
        :when (and (> density 0.53)
                   (every? (complement landscape/water?) (cons cell (neighbors cell))))]
    [cell (if (> (landscape/variation :resource-kind cell) 0.48) :tree :stone)]))

(defn- starting-resources []
  (for [[x y] [spawn-position landscape/red-spawn]
        [dx dy kind] [[-1 -1 :tree] [1 1 :stone]]]
    [[(+ x dx) (+ y dy)] kind]))

(defn- regional-candidates [seed objects]
  (let [southern-walls (keep (fn [[cell info]] (when (:candidate info) cell))
                             (southern/field objects road-cells))
        mountain-walls (when (mountain/regional? seed)
                         (filter #(>= (mountain/surface-height %) 0.8)
                                 (filter mountain/southwest? (landscape/cells))))
        canyon-walls (when (canyon/active? seed)
                       (filter #(or (canyon/arch-supports %)
                                    (> (canyon/ravine-depth %) 0.95)
                                    (canyon/candidate-wall? %))
                               (filter (fn [[x y :as cell]]
                                         (and (>= x (first canyon/origin))
                                              (>= y (second canyon/origin))
                                              (canyon/region? cell)))
                                       (landscape/cells))))
        reserved (into (into (into road-cells (:bridge-cells landscape/*landscape*)) (filter start-area? (landscape/cells)))
                       (when (canyon/active? seed)
                         (concat canyon/decks canyon/bridge-approaches canyon/portal
                                 (keys canyon/lifts))))
        reserved (into reserved (when (mountain/regional? seed)
                                  (mapcat #(concat (:steps %) (:platform %)) mountain/stairways)))]
    (into #{} (remove #(or (reserved %) (objects %)))
          (concat southern-walls mountain-walls canyon-walls))))

(defn- add-regional-collisions [seed objects]
  (let [initial-reach (reachable-cells objects spawn-position)
        entrances (vec (for [[cell kind] objects
                             :when (#{:tree :stone} kind)
                             :let [approaches (filter initial-reach (neighbors cell))]
                             :when (seq approaches)]
                         approaches))]
    ;; Reopen only walls that separate the original playable area or resource approaches.
    (loop [walls (regional-candidates seed objects)]
      (let [placed (into objects (zipmap walls (repeat :terrain-blocked)))
            reached (reachable-cells placed spawn-position)
            stranded (set/difference initial-reach reached walls)
            cuts (into #{} (filter walls)
                       (concat (mapcat neighbors stranded)
                               (mapcat identity (remove #(some reached %) entrances))))]
        (if (seq cuts)
          (recur (set/difference walls cuts))
          placed)))))

(defn generate-world [seed]
  (let [terrain (if (= seed config/world-seed) landscape/active (landscape/generate seed))]
    (binding [landscape/*seed* seed
              landscape/*landscape* terrain]
      (let [water (apply dissoc (:water-blocks terrain) road-cells)
            dry-reach (reachable-cells water spawn-position)
            roads (into road-cells (:bridge-cells terrain))
            deposits (filter (fn [[cell _]] (and (dry-reach cell) (not (roads cell))))
                             (resource-placements))
            objects (add-regional-collisions seed (into (into water deposits) (starting-resources)))
            reserved (into roads (filter start-area? (landscape/cells)))
            town (design/plan objects roads reserved reachable-cells neighbors seed)]
        {:objects (if town (:objects town) objects) :roads roads :settlement town}))))

(def ^:private active-world (generate-world config/world-seed))

(defn generate-objects
  ([] (:objects active-world))
  ([seed] (:objects (generate-world seed))))

(def initial-objects (:objects active-world))
(def settlement-placements (get-in active-world [:settlement :placements] {}))
(def settlement-surfaces (get-in active-world [:settlement :surfaces] {}))
(def settlement-districts (get-in active-world [:settlement :districts] {}))
(def settlement-clearing (get-in active-world [:settlement :clearing] #{}))
(def settlement-moved-resources (get-in active-world [:settlement :moved] {}))

(def settlement-access
  (if (seq settlement-placements)
    (into (set (keys settlement-surfaces))
          (filter #(not (initial-objects %)))
          (concat (mapcat #(cons % (neighbors %)) design/exits)
                  (keep :door (vals settlement-placements))))
    #{}))
