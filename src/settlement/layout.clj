(ns settlement.layout
  (:require [settlement.config :as config]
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

(defn generate-objects
  ([] (generate-objects config/world-seed))
  ([seed]
   (binding [landscape/*seed* seed]
     (let [water (into {} (for [cell (landscape/cells)
                               :when (and (landscape/water? cell)
                                          (not (contains? road-cells cell)))]
                           [cell :water]))
           deposits (remove (comp road-cells first) (resource-placements))]
       (into (into water deposits) (starting-resources))))))

(def initial-objects (generate-objects))
