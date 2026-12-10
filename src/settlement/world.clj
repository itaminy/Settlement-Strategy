(ns settlement.world
  (:require [settlement.config :as config]
            [settlement.event-log :as events]
            [settlement.buildings :as buildings]
            [settlement.bandits :as bandits]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]
            [settlement.players :as players]
            [settlement.inventory :as inventory]
            [settlement.resources :as resources]))

(def initial-objects layout/initial-objects)

(def ^:private victory-score 100)
(def initial-match {:scores {:blue 0 :red 0} :phase :active :winner nil})
(defn now-ns [] (System/nanoTime))

(defn- combat-time [] (quot (now-ns) 1000000))

(defn match-id [state] (get state :match-id 0))

(def match-finished-result {:status :error :code :match-finished})

(defn- duration-ms [state]
  (when-let [start (:match-started-at state)]
    (max 0 (- (or (:match-ended-at state) (combat-time)) start))))

(defn- recalculate-match [{:keys [objects match] :as state}]
  (let [scores (reduce (fn [scores {:keys [team kind] :as object}]
                         (if (and (buildings/building? object) (contains? scores team))
                           (update scores team + (get-in buildings/catalog [kind :points] 0))
                           scores))
                       (:scores initial-match) (vals objects))
        leader (if (>= (:blue scores) (:red scores)) :blue :red)
        winner (or (:winner match)
                   (when (>= (scores leader) victory-score) leader))]
    (cond-> (assoc state :match {:scores scores :phase (if winner :finished :active) :winner winner})
      (and winner (:match-started-at state) (nil? (:match-ended-at state)))
      (assoc :match-ended-at (combat-time)))))

(defn match-finished? [state]
  (= :finished (get-in state [:match :phase])))

(defn- match-changes [before after]
  (cond-> []
    (not= (get-in before [:match :scores]) (get-in after [:match :scores]))
    (conj :score-changed)
    (and (not (match-finished? before)) (match-finished? after))
    (conj :match-finished)))

(defonce world (ref {:players {} :objects initial-objects :resources {:wood 0 :stone 0}
                    :match initial-match :match-id 0 :match-started-at (combat-time)}))

(defonce gathering (ref {}))

(defn bot-cooled-down? [state id type now]
  (let [times (get-in state [:bot-command-times id])
        enough-time? (fn [clock delay]
                       (if-let [then (get times clock)]
                         (>= (unchecked-subtract (long now) (long then))
                             (* 1000000 (config/bot-timing-ms delay)))
                         true))]
    (or (not (contains? (:bot-players state) id))
        (and (enough-time? :build :after-build)
             (if (= type :move) (enough-time? :move :move)
                 (enough-time? :action :action))))))

(defn record-bot-command! [id type now]
  (when (contains? (:bot-players @world) id)
    (alter world update-in [:bot-command-times id] assoc
           (if (= type :move) :move :action) now)
    (when (= type :build)
      (alter world assoc-in [:bot-command-times id :build] now))))

(defn get-world []
  (let [state @world]
    (-> state
        (dissoc :match-started-at :match-ended-at :bot-players :bot-command-times :building-attacks :building-repairs)
        (assoc :match (:match state initial-match)
               :match-id (match-id state)
               :match-duration-ms (or (duration-ms state) 0)))))

(defn player-at? [state position]
  (boolean (some #(and (bandits/standing? %) (= position (players/position %)))
                 (vals (:players state)))))

(defn bandit-at? [state position]
  (boolean (some #(and (bandits/alive? %) (= position (bandits/position %)))
                 (vals (:bandits state)))))

(defn free-cell? [state position]
  (and (config/in-bounds? position)
       (not (buildings/occupied? (:objects state) position))
       (not (player-at? state position))
       (not (bandit-at? state position))))

(defn- spawn-cell [{:keys [objects] :as state} [sx sy :as origin]]
  (->> (layout/reachable-cells (buildings/occupied-cells objects) origin)
       (filter #(free-cell? state %))
       (sort-by (fn [[x y]] [(+ (abs (- x sx)) (abs (- y sy))) y x]))
       first))

(defn add-player
  ([player-id name] (add-player player-id name nil))
  ([player-id name team]
   (dosync
     (let [state @world]
       (when-not (or (match-finished? state) (contains? (:players state) player-id))
         (let [origin (if (= team :red) landscape/red-spawn layout/spawn-position)]
           (when-let [[x y] (spawn-cell state origin)]
             (alter world assoc-in [:players player-id]
                    (cond-> {:name name :x x :y y :inventory inventory/empty-inventory}
                      team (assoc :team team)))
             (when (= :red team)
               (alter world update :bot-players (fnil conj #{}) player-id))
             true)))))))

(defn move-player-result [player-id direction]
  (dosync
    (let [state @world
          player (get-in state [:players player-id])
          delta (players/direction-offsets direction)
          fail (fn [code message] {:status :error :code code :message message})]
      (cond
        (match-finished? state) match-finished-result
        (nil? player) (fail :player-not-found "Player not found")
        (not (bandits/standing? player)) (fail :player-downed "Player is downed")
        (nil? delta) (fail :invalid-direction "Unknown movement direction")
        :else
        (let [[dx dy] delta
              [x y :as position] [(+ (:x player) dx) (+ (:y player) dy)]]
          (cond
            (not (config/in-bounds? position))
            (fail :out-of-bounds "Destination is outside the map")

            (buildings/occupied? (:objects state) position)
            (fail :object-blocked "Destination is occupied by an object")

            (bandit-at? state position) (fail :object-blocked "Destination is occupied by a bandit")

            (player-at? state position)
            (fail :player-blocked "Destination is occupied by another player")

            :else
            (do
              (alter world update-in [:players player-id] assoc :x x :y y)
              (let [gathering? (contains? @gathering player-id)]
                (alter gathering dissoc player-id)
                (events/append! (cond-> [:player-moved] gathering? (conj :gather-cancelled))))
              {:status :ok})))))))

(defn move-player [player-id direction]
  (when (= :ok (:status (move-player-result player-id direction))) true))

(defn player-inventory [player-id]
  (when-let [player (get-in @world [:players player-id])]
    (inventory/player-inventory player)))

(defn- change-items! [player-id changes]
  (dosync
    (if (match-finished? @world)
      match-finished-result
      (if-let [player (get-in @world [:players player-id])]
        (try
          (let [normalized (inventory/normalize-player player)
                updated (inventory/change-items (:inventory normalized) changes)]
            (alter world assoc-in [:players player-id] (assoc normalized :inventory updated))
            {:status :ok})
          (catch clojure.lang.ExceptionInfo error
            {:status :error :code (:code (ex-data error))}))
        {:status :error :code :player-not-found}))))

(defn change-player-items! [player-id changes]
  (dosync
    (let [before (player-inventory player-id)
          result (change-items! player-id changes)]
      (when (and (= :ok (:status result)) (not= before (player-inventory player-id)))
        (events/append! [:inventory-changed]))
      result)))

(defn- award-resource! [player-id resource amount]
  (dosync
    (when (and (resources/resource? resource) (integer? amount) (pos? amount)
               (= :ok (:status (change-items! player-id {resource amount}))))
      (alter world update-in [:resources resource] (fnil + 0) amount)
      true)))

(defn collect-resource [player-id resource amount]
  (dosync
    (when (award-resource! player-id resource amount)
      (events/append! [:inventory-changed])
      true)))

(defn craft! [player-id tool]
  (dosync
    (let [state @world]
      (cond
        (match-finished? state) match-finished-result
        (get-in state [:players player-id :respawn-at]) {:status :error :code :player-downed}
        :else (if-let [cost (inventory/recipes tool)]
                (change-player-items! player-id
                                      (assoc (into {} (map (fn [[item n]] [item (- n)])) cost) tool 1))
                {:status :error :code :unknown-recipe})))))

(def heartbeat-timeout-ms 1500)

(defn cancel-connection-gathers! [connection]
  (dosync
    (let [before @gathering]
      (alter gathering #(into {} (remove (fn [[_ action]] (= connection (:connection action)))) %))
      (when (not= before @gathering)
        (events/append! [:gather-cancelled])))))

(defn- adjacent? [[x y] [tx ty]]
  (= 1 (+ (abs (- x tx)) (abs (- y ty)))))

(defn- active? [state id action now]
  (let [player (get-in state [:players id])]
    (and (bandits/standing? player)
         (<= (- now (:heartbeat action)) (* heartbeat-timeout-ms 1000000))
         (= (:origin action) (players/position player))
         (adjacent? (:origin action) (:position action))
         (= (:object action) (get-in state [:objects (:position action)])))))

(defn active-gather-retry? [state id connection attempt-id now]
  (when-let [action (get @gathering id)]
    (and (= connection (:connection action))
         (= attempt-id (:attempt-id action))
         (active? state id action now))))

(def ^:private yield-by-object {:tree :wood :stone :stone})

(defn- progress [action now]
  {:status :ok :operation-id (:operation-id action) :attempt-id (:attempt-id action)
   :position (:position action) :resource (yield-by-object (:object action))
   :duration-ms (:duration-ms action)
   :elapsed-ms (min (:duration-ms action) (quot (- now (:started action)) 1000000))})

(defn- gather-target [objects [x y :as origin] {:keys [resource-type position]}]
  (let [matches? (fn [cell]
                   (let [object (get objects cell)]
                     (and (yield-by-object object)
                          (or (nil? resource-type) (= resource-type object)))))]
    (if position
      (when (and (adjacent? origin position) (matches? position)) position)
      (some #(when (matches? %) %)
            [[(inc x) y] [(dec x) y] [x (inc y)] [x (dec y)]]))))

(defn start-gather!
  ([id connection attempt-id] (start-gather! id connection attempt-id {}))
  ([id connection attempt-id {:keys [resource-type position] :as target}]
   (dosync
     (let [state (ensure world)
           now (now-ns)
           existing (get @gathering id)
           player (get-in state [:players id])]
       (cond
         (match-finished? state) match-finished-result
         (nil? player) {:status :error :message "Player not found"}
         (not (bandits/standing? player)) {:status :error :code :player-downed}
         (not (and (string? attempt-id) (<= 1 (count attempt-id) 128)))
         {:status :error :code :invalid-attempt}
         (and (contains? target :resource-type) (not (yield-by-object resource-type)))
         {:status :error :code :invalid-resource-type}
         (and (contains? target :position)
              (not (and (buildings/cell-coordinate? position) (config/in-bounds? position))))
         {:status :error :code :invalid-position}
         (and existing (active? state id existing now))
         (if (and (= connection (:connection existing)) (= attempt-id (:attempt-id existing)))
           (if (= target (:target existing))
             (progress existing now)
             {:status :error :code :gather-attempt-conflict})
           {:status :error :code :already-gathering})
         :else
         (let [origin (players/position player)]
           (if-let [cell (gather-target (:objects state) origin target)]
             (let [object (get-in state [:objects cell])
                   items (:items (inventory/player-inventory player))
                   duration (case object :tree (if (pos? (:axe items)) 1000 3000)
                                         :stone (if (pos? (:pickaxe items)) 1500 4000))
                   action {:operation-id (str (java.util.UUID/randomUUID)) :attempt-id attempt-id
                           :connection connection :position cell :object object :origin origin :target target
                           :started now :heartbeat now :duration-ms duration}]
               (alter gathering assoc id action)
               (events/append! (cond-> [:gather-started] existing (conj :gather-cancelled)))
               (progress action now))
             (do
               (alter gathering dissoc id)
               (when existing (events/append! [:gather-cancelled]))
               (if (seq target)
                 {:status :error :code :no-matching-resource}
                 {:status :error :message "No resource nearby"})))))))))

(defn cancel-gather! [id connection operation-id attempt-id]
  (dosync
    (let [action (get @gathering id)]
      (when (and action (= connection (:connection action))
                 (or (and operation-id (= operation-id (:operation-id action)))
                     (and attempt-id (= attempt-id (:attempt-id action)))))
        (alter gathering dissoc id)
        (events/append! [:gather-cancelled]))
      {:status :ok :cancelled true})))

(defn update-gather! [id connection operation-id finish?]
  (dosync
    (let [now (now-ns)
          action (get @gathering id)
          state (ensure world)]
      (cond
        (match-finished? state) match-finished-result
        (not (and action (= connection (:connection action)) (= operation-id (:operation-id action))))
        {:status :error :code :no-active-gather}
        (not (active? state id action now))
        (do (alter gathering dissoc id)
            (events/append! [:gather-cancelled])
            {:status :error :code :gather-cancelled})
        (not finish?)
        (do (alter gathering assoc-in [id :heartbeat] now) (progress action now))
        (< (- now (:started action)) (* (:duration-ms action) 1000000))
        (assoc (progress action now) :status :error :code :too-early)
        (not (bot-cooled-down? state id :gather-finish now))
        {:status :error :code :bot-cooldown}
        :else
        (let [{:keys [position object]} action
              resource (yield-by-object object)]
          (award-resource! id resource 1)
          (record-bot-command! id :gather-finish now)
          (alter world update :objects dissoc position)
          (alter gathering #(into {} (remove (fn [[_ a]] (= position (:position a)))) %))
          (events/append! [:gather-finished :resource-removed])
          {:status :ok :completed true :resource resource :amount 1
           :position position :object object :match-id (match-id state)})))))

(defn restore-resource
  ([position object] (restore-resource position object (match-id @world)))
  ([position object expected-id]
   (dosync
     (let [state @world]
       (cond
         (not= expected-id (match-id state)) :stale-match
         (match-finished? state) :match-finished
         (not (yield-by-object object)) :invalid-resource
         (not (config/in-bounds? position)) :invalid-position
         (buildings/occupied? (:objects state) position) :exists
         (or (player-at? state position) (bandit-at? state position)) :occupied
         :else (do (alter world assoc-in [:objects position] object)
                   (events/append! [:resource-restored])
                   :restored))))))

(defn wait-for-restore [milliseconds]
  (Thread/sleep milliseconds))

(defn schedule-resource-restore
  ([position object] (schedule-resource-restore position object (match-id @world)))
  ([position object expected-id]
   (future
     (wait-for-restore 30000)
     (loop []
       (when (= :occupied (restore-resource position object expected-id))
         (wait-for-restore 1000)
         (recur))))))

(defn check-build [player-id kind position]
  (let [state @world]
    (select-keys (if (match-finished? state) match-finished-result
                     (buildings/validate state player-id kind position))
                 [:status :code :cells :cost])))

(defn build! [player-id kind position]
  (dosync
    (let [{:keys [status cost entry] :as result} (if (match-finished? @world) match-finished-result (buildings/validate @world player-id kind position))]
      (if (= :ok status)
        (let [payment (change-items! player-id (update-vals cost -))]
          (if (= :ok (:status payment))
            (let [building (buildings/initialize-durability entry)
                  before @world gathers @gathering]
              (alter world #(recalculate-match (assoc-in % [:objects position] building)))
              (if (match-finished? @world)
                (ref-set gathering {})
                (alter gathering dissoc player-id))
              (events/append! (into (cond-> [:building-created]
                                      (not= gathers @gathering) (conj :gather-cancelled))
                                    (match-changes before @world)))
              {:status :ok :position position :building building})
            payment))
        (select-keys result [:status :code])))))

(defn restart-match! [player-id expected-id]
  (dosync
    (let [state @world
          id (match-id state)]
      (cond
        (not (contains? (:players state) player-id)) {:status :error :code :player-not-found}
        (not= id expected-id) {:status :error :code :stale-match}
        (not (match-finished? state)) {:status :error :code :match-active}
        :else
        (let [next-world
              (reduce (fn [world [pid player]]
                        (let [origin (if (= :red (:team player)) landscape/red-spawn layout/spawn-position)]
                          (if-let [[x y] (spawn-cell world origin)]
                            (assoc-in world [:players pid]
                                      (assoc (select-keys player [:name :team])
                                             :hp (:hp config/player-combat)
                                             :x x :y y :inventory inventory/empty-inventory))
                            (reduced nil))))
                      (let [now (combat-time)]
                        (cond-> {:players {} :objects initial-objects :resources {:wood 0 :stone 0} :match initial-match :match-id (inc id)
                                 :match-started-at now
                                 :previous-match {:id id :result (:match state) :duration-ms (duration-ms state)}}
                          (:bot-players state) (assoc :bot-players (:bot-players state))
                          (:bandits state) (assoc :bandits (bandits/new-roster now) :bandit-stats {})
                          (:bandit-stats state) (assoc-in [:previous-match :bandit-stats] (:bandit-stats state))))
                      (sort-by key (:players state)))]
          (if next-world
            (do (ref-set world next-world)
                (ref-set gathering {})
                (events/append! [:match-started :score-changed])
                {:status :ok})
            {:status :error :code :map-full}))))))

(defn building-command-sequences [player-id]
  (let [state @world]
    {:attack-seq (get-in state [:building-attacks player-id :seq] 0)
     :repair-seq (get-in state [:building-repairs player-id :seq] 0)}))

(def ^:private attack-damage 10)
(def ^:private attack-interval-ns 1000000000)

(defn- valid-building-command? [position building-id command-seq]
  (and (integer? command-seq) (<= 1 command-seq Long/MAX_VALUE)
       (uuid? building-id) (buildings/cell-coordinate? position) (config/in-bounds? position)))

(defn- damage-building! [anchor building damage]
  (let [hp (max 0 (- (:hp building) damage))
        destroyed? (zero? hp)
        before @world]
    (if destroyed?
      (alter world #(recalculate-match (update % :objects dissoc anchor)))
      (alter world assoc-in [:objects anchor :hp] hp))
    (events/append! (into (cond-> [:building-attacked] destroyed? (conj :building-destroyed))
                          (match-changes before @world)))
    {:status :ok :anchor anchor :building-id (:building-id building) :hp hp :destroyed? destroyed?}))

(defn- apply-building-attack! [state player-id position building-id now last-hit]
  (let [player (get-in state [:players player-id])
        {:keys [anchor building] :as target} (buildings/target-at (:objects state) position)
        team (:team player)
        target-team (:team building)
        fail (fn [code] {:status :error :code code})]
    (cond
      (nil? player) (fail :player-not-found)
      (not (bandits/standing? player)) (fail :player-downed)
      (nil? target) (fail :building-not-found)
      (not= building-id (:building-id building)) (fail :stale-building)
      (not (and (#{:blue :red} team) (#{:blue :red} target-team) (not= team target-team)))
      (fail :invalid-target-team)
      (not (buildings/adjacent-to-building? player target)) (fail :too-far)
      (and last-hit (< (unchecked-subtract (long now) (long last-hit)) attack-interval-ns))
      (fail :attack-cooldown)
      :else
      (damage-building! anchor building attack-damage))))

(defn- apply-bandit-attack! [state player-id position id now last-hit]
  (let [player (get-in state [:players player-id])
        npc (get-in state [:bandits id])
        fail (fn [code] {:status :error :code code})]
    (cond
      (not (bandits/standing? player)) (fail :player-downed)
      (not (bandits/alive? npc)) (fail :bandit-not-found)
      (not= position (bandits/position npc)) (fail :stale-bandit)
      (not= 1 (bandits/distance position (bandits/position player))) (fail :too-far)
      (and last-hit (< (unchecked-subtract (long now) (long last-hit)) attack-interval-ns))
      (fail :attack-cooldown)
      :else
      (let [hp (max 0 (- (:hp npc) attack-damage))
            killed? (zero? hp)
            now-ms (quot now 1000000)]
        (alter world update-in [:bandits id]
               (fn [current]
                 (if killed?
                   (-> current (dissoc :x :y)
                       (assoc :hp 0 :state :waiting :target nil
                              :respawn-at (+ now-ms (:respawn-ms config/bandits))))
                   (assoc current :hp hp :target {:player player-id} :state :chase))))
        (when killed?
          (doseq [[resource amount] (:reward config/bandits)] (award-resource! player-id resource amount))
          (alter world update-in [:bandit-stats :bandits-killed] (fnil inc 0)))
        (events/append! (cond-> [:bandit-attacked] killed? (conj :bandit-killed :inventory-changed)))
        {:status :ok :anchor position :bandit-id id :hp hp :destroyed? killed?}))))

(defn- attack! [kind player-id position target-id attack-seq]
  (dosync
    (let [state @world
          previous (get-in state [:building-attacks player-id])
          last-seq (:seq previous 0)
          target [kind position target-id]]
      (cond
        (match-finished? state) match-finished-result
        (not (valid-building-command? position target-id attack-seq))
        {:status :error :code :invalid-attack}
        (< attack-seq last-seq)
        {:status :error :code :stale-attack :last-attack-seq last-seq}
        (= attack-seq last-seq)
        (if (= target (:target previous))
          (:result previous)
          {:status :error :code :attack-seq-conflict :last-attack-seq last-seq})
        :else
        (let [now (now-ns)
              last-hit (:last-hit previous)
              result ((if (= kind :bandit) apply-bandit-attack! apply-building-attack!)
                      state player-id position target-id now last-hit)]
          (alter world assoc-in [:building-attacks player-id]
                 {:seq attack-seq :target target :result result
                  :last-hit (if (= :ok (:status result)) now last-hit)})
          result)))))

(defn attack-building! [player-id position target-id attack-seq]
  (attack! :building player-id position target-id attack-seq))

(defn attack-bandit! [player-id position target-id attack-seq]
  (attack! :bandit player-id position target-id attack-seq))

(def ^:private repair-hp 10)
(def ^:private repair-payment {:wood -1})

(defn- apply-building-repair! [state player-id position building-id]
  (let [player (get-in state [:players player-id])
        {:keys [anchor building] :as target} (buildings/target-at (:objects state) position)
        team (:team player)
        {:keys [hp max-hp]} building
        fail (fn [code] {:status :error :code code})]
    (cond
      (nil? player) (fail :player-not-found)
      (not (bandits/standing? player)) (fail :player-downed)
      (nil? target) (fail :building-not-found)
      (not= building-id (:building-id building)) (fail :stale-building)
      (not (and (#{:blue :red} team) (= team (:team building)))) (fail :invalid-target-team)
      (not= player-id (:owner-id building)) (fail :not-building-owner)
      (not (buildings/adjacent-to-building? player target)) (fail :too-far)
      (>= hp max-hp) (fail :building-at-full-hp)
      :else
      (let [payment (change-items! player-id repair-payment)]
        (if (= :ok (:status payment))
          (let [restored (min repair-hp (- max-hp hp))
                new-hp (+ hp restored)]
            (alter world assoc-in [:objects anchor :hp] new-hp)
            (events/append! [:building-repaired])
            {:status :ok :anchor anchor :building-id building-id :hp new-hp :restored-hp restored})
          payment)))))

(defn repair-building! [player-id position building-id repair-seq]
  (dosync
    (let [state @world
          previous (get-in state [:building-repairs player-id])
          last-seq (:seq previous 0)
          target [position building-id]]
      (cond
        (match-finished? state) match-finished-result
        (not (valid-building-command? position building-id repair-seq))
        {:status :error :code :invalid-repair}
        (< repair-seq last-seq)
        {:status :error :code :stale-repair :last-repair-seq last-seq}
        (= repair-seq last-seq)
        (if (= target (:target previous))
          (:result previous)
          {:status :error :code :repair-seq-conflict :last-repair-seq last-seq})
        :else
        (let [result (apply-building-repair! state player-id position building-id)]
          (alter world assoc-in [:building-repairs player-id]
                 {:seq repair-seq :target target :result result})
          result)))))

(defn initialize-bandits! []
  (dosync
    (when-not (:bandits @world)
      (let [now (combat-time)]
        (alter world assoc :bandits (bandits/new-roster now) :bandit-stats {}
               :match-started-at now)))))

(defn- resolve-bandit-hit! [target now]
  (let [state @world
        damage (:damage config/bandits)]
    (if-let [anchor (:building target)]
      (when-let [building (get-in state [:objects anchor])]
        (let [result (damage-building! anchor building damage)]
          (alter world update-in [:bandit-stats :building-attacks] (fnil inc 0))
          (alter world update-in [:bandit-stats :building-attacks-by-team (:team building)] (fnil inc 0))
          (when (:destroyed? result)
            (alter world update-in [:bandit-stats :buildings-destroyed] (fnil inc 0)))))
      (let [id (:player target)
            player (get-in state [:players id])]
        (when (bandits/standing? player)
          (let [hp (max 0 (- (:hp player (:hp config/player-combat)) damage))
                gathering? (contains? @gathering id)]
            (alter world assoc-in [:players id :hp] hp)
            (alter world update-in [:bandit-stats :player-attacks] (fnil inc 0))
            (when (zero? hp)
              (alter world assoc-in [:players id :respawn-at] (+ now (:respawn-ms config/player-combat)))
              (alter gathering dissoc id))
            (events/append! (cond-> [:player-attacked]
                              (zero? hp) (conj :player-downed)
                              (and (zero? hp) gathering?) (conj :gather-cancelled)))))))))

(defn tick-bandits!
  ([now] (tick-bandits! now (match-id @world)))
  ([now expected-id]
   (dosync
     (when (and (= expected-id (match-id @world))
                (:bandits @world) (not (match-finished? @world)))
       (doseq [[id player] (sort-by key (:players @world))
               :when (and (:respawn-at player) (<= (:respawn-at player) now))]
         (let [origin (if (= :red (:team player)) landscape/red-spawn layout/spawn-position)]
           (when-let [[x y] (spawn-cell @world origin)]
             (alter world update-in [:players id]
                    #(-> % (assoc :x x :y y :hp (:hp config/player-combat)) (dissoc :respawn-at)))
             (events/append! [:player-respawned]))))
       (when-let [due (seq (sort (for [[id npc] (:bandits @world) :when (bandits/due? npc now)] id)))]
         ;; Recompute occupancy once per transaction, then update it after each step.
         (let [blocked (volatile! (bandits/blocked-cells @world))]
           (doseq [id due]
             (let [state @world npc (get-in state [:bandits id])]
               (when-let [{next-npc :npc attack :attack event :event} (bandits/decide state npc @blocked now)]
                 (when (bandits/alive? npc) (vswap! blocked disj (bandits/position npc)))
                 (when (bandits/alive? next-npc) (vswap! blocked conj (bandits/position next-npc)))
                 (alter world assoc-in [:bandits id] next-npc)
                 (when event (events/append! [event]))
                 (when attack (resolve-bandit-hit! attack now)))))))))))
