(ns settlement.players)

(def direction-offsets
  {:up [0 -1] :down [0 1] :left [-1 0] :right [1 0]})

(defn position [{:keys [x y]}]
  [x y])
