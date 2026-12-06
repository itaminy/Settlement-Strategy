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

(def bandits {:count 4 :hp 100 :damage 10 :attack-ms 2000 :move-ms 450
              :detect-radius 12 :spawn-delay-ms 60000 :respawn-ms 60000
              :safe-distance 5 :reward {:wood 5 :stone 3}})

(def player-combat {:hp 100 :respawn-ms 15000})
