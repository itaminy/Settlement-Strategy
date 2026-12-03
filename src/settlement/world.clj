(ns settlement.world
  (:require [settlement.config :as config]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]
            [settlement.players :as players]))

(def initial-objects layout/initial-objects)

(defonce world (ref {:players {} :objects initial-objects}))

(defn get-world []
  @world)

(defn player-at? [state position]
  (boolean (some #(= position (players/position %)) (vals (:players state)))))

(defn free-cell? [state position]
  (and (config/in-bounds? position)
       (not (contains? (:objects state) position))
       (not (player-at? state position))))

(defn- spawn-cell [{:keys [objects] :as state} [sx sy :as origin]]
  (->> (layout/reachable-cells objects origin)
       (filter #(free-cell? state %))
       (sort-by (fn [[x y]] [(+ (abs (- x sx)) (abs (- y sy))) y x]))
       first))

(defn add-player
  ([player-id name] (add-player player-id name nil))
  ([player-id name team]
   (dosync
     (let [state @world]
       (when-not (contains? (:players state) player-id)
         (let [origin (if (= team :red) landscape/red-spawn layout/spawn-position)]
           (when-let [[x y] (spawn-cell state origin)]
             (alter world assoc-in [:players player-id]
                    (cond-> {:name name :x x :y y}
                      team (assoc :team team)))
             true)))))))

(defn move-player-result [player-id direction]
  (dosync
    (let [state @world
          player (get-in state [:players player-id])
          delta (players/direction-offsets direction)
          fail (fn [code message] {:status :error :code code :message message})]
      (cond
        (nil? player) (fail :player-not-found "Player not found")
        (nil? delta) (fail :invalid-direction "Unknown movement direction")
        :else
        (let [[dx dy] delta
              [x y :as position] [(+ (:x player) dx) (+ (:y player) dy)]]
          (cond
            (not (config/in-bounds? position))
            (fail :out-of-bounds "Destination is outside the map")

            (contains? (:objects state) position)
            (fail :object-blocked "Destination is occupied by an object")

            (player-at? state position)
            (fail :player-blocked "Destination is occupied by another player")

            :else
            (do
              (alter world update-in [:players player-id] assoc :x x :y y)
              {:status :ok})))))))

(defn move-player [player-id direction]
  (when (= :ok (:status (move-player-result player-id direction))) true))
