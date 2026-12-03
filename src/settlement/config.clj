(ns settlement.config)

(def world-width 100)
(def world-height 100)
(def tile-size 64)

(def world-seed
  (if-let [value (System/getenv "SETTLEMENT_WORLD_SEED")]
    (or (parse-long value)
        (throw (ex-info "SETTLEMENT_WORLD_SEED must be an integer" {:value value})))
    592321))

(defn in-bounds? [[x y]]
  (and (<= 0 x) (< x world-width) (<= 0 y) (< y world-height)))
