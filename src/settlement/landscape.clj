(ns settlement.landscape
  (:require [settlement.config :as config]))

(defn cells []
  (for [y (range config/world-height) x (range config/world-width)] [x y]))

(def ^:dynamic *seed* config/world-seed)
(def red-spawn [(- config/world-width 24) 25])


(defn- value [salt x y]
  (/ (double (bit-and 65535 (hash [*seed* salt x y]))) 65535.0))

(defn- blend [a b t] (+ a (* (- b a) t)))
(defn- ease [t] (* t t (- 3.0 (* 2.0 t))))

(defn- noise [salt scale x y]
  (let [u (/ (double x) scale) v (/ (double y) scale)
        i (long (Math/floor u)) j (long (Math/floor v))
        fx (ease (- u i)) fy (ease (- v j))]
    (blend (blend (value salt i j) (value salt (inc i) j) fx)
           (blend (value salt i (inc j)) (value salt (inc i) (inc j)) fx) fy)))

(defn- field [salt x y]
  (+ (* 0.67 (noise salt 22 x y)) (* 0.25 (noise salt 9 x y))
     (* 0.08 (noise salt 4 x y))))

(defn variation [salt [x y]] (field salt x y))

(defn- basin [x y cx cy rx ry]
  (max 0.0 (- 1.0 (+ (Math/pow (/ (- x cx) (double rx)) 2)
                      (Math/pow (/ (- y cy) (double ry)) 2)))))

(defn climate [[x y]]
  (let [ridge (basin x y 23 75 35 34)
        heat (basin x y 85 82 37 33)
        marsh (basin x y 68 55 17 15)
        forest (max (basin x y 12 17 28 30) (basin x y 86 16 24 25)
                    (basin x y 34 36 22 22) (basin x y 93 38 20 20))
        height (+ (* 0.7 ridge) (* 0.33 (field :height x y)))
        moisture (+ (* 0.51 forest) (* 0.63 marsh) (* 0.33 (field :moisture x y)) (- (* 0.4 heat)))
        temperature (+ 0.32 (* 0.59 heat) (* 0.29 (field :temperature x y))
                       (- (* 0.53 (basin x y 23 89 32 18))))]
    {:height height :moisture moisture :temperature temperature :marsh marsh
     :vegetation (max 0.0 (min 1.0 (+ (* 0.64 moisture) (* 0.36 (field :groves x y))
                                      (- (* 0.21 height)) (- (* 0.37 heat)))))}))

(defn classify [{:keys [height moisture temperature marsh]}]
  (cond
    (and (> height 0.35) (< temperature 0.19)) :snow
    (> height 0.51) :mountains
    (> temperature 0.65) :desert
    (and (> marsh 0.27) (> moisture 0.52)) :swamp
    (> moisture 0.48) :conifer
    (> moisture 0.31) :deciduous
    :else :plains))

(defn river-center [y]
  (+ 50.0 (* 2.6 (Math/sin (* 0.18 y))) (* 1.2 (Math/cos (* 0.29 y)))
     (* 2.0 (- (noise :river 18 50 y) 0.5))))

(defn water? [[x y]]
  (<= (abs (- x (river-center y))) 1.5))

(defn biome [cell]
  (if (water? cell) :water (classify (climate cell))))
