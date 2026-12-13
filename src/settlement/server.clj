(ns settlement.server
  (:require [settlement.auth :as auth]
            [settlement.event-log :as events]
            [settlement.event-stream :as stream]
            [settlement.config :as config]
            [settlement.text-commands :as text-commands]
            [settlement.text-protocol :as text-protocol]
            [settlement.framing :as framing]
            [settlement.protocol :as protocol]
            [settlement.world :as world])
  (:import [java.io BufferedInputStream BufferedWriter Closeable IOException OutputStreamWriter]
           [java.util.concurrent Executors ThreadFactory TimeUnit]
           [java.net InetAddress ServerSocket Socket SocketException]
           [java.nio.charset StandardCharsets]))

(def ^:private match-commands
  #{:move :craft :build :build-check :attack-building :attack-bandit :repair-building :gather-start :gather-heartbeat :gather-finish :gather-cancel})

(def ^:private paced-commands
  #{:move :gather-start :craft :build :attack-building :attack-bandit :repair-building})

(defn- run-paced! [state owner connection {:keys [type attack-seq repair-seq attempt-id]} action]
  (if (and (paced-commands type) (contains? (:bot-players state) owner))
    (let [now (world/now-ns)
          replay? (case type
                    (:attack-building :attack-bandit)
                    (and (integer? attack-seq)
                         (<= attack-seq (get-in state [:building-attacks owner :seq] 0)))
                    :repair-building
                    (and (integer? repair-seq)
                         (<= repair-seq (get-in state [:building-repairs owner :seq] 0)))
                    :gather-start (world/active-gather-retry? state owner connection attempt-id now)
                    false)]
      (if (or replay? (world/bot-cooled-down? state owner type now))
        (let [result (action)]
          (when (and (not replay?) (= :ok (:status result)))
            (world/record-bot-command! owner type (world/now-ns)))
          result)
        (auth/failure :bot-cooldown)))
    (action)))

(defn- process-message [connection {:keys [type player-id name direction token server-instance client-kind tool attempt-id operation-id building-type position match-id building-id bandit-id attack-seq repair-seq include-building-sequences include-world-version] :as message}]
  (case type
    :hello {:status :ok :server-instance (:instance @auth/state)}
    :state (dosync
             (let [owner (auth/owner connection)
                   versioned? (true? include-world-version)
                   sequences? (true? include-building-sequences)]
               (if (and versioned? (nil? owner))
                 (auth/failure :not-authenticated)
                 (cond-> {:status :ok :world (world/get-world)}
                   (or versioned? sequences?) (assoc-in [:world :world-seed] config/world-seed)
                   (and owner sequences?) (assoc :building-sequences (world/building-command-sequences owner))
                   versioned? (assoc :world-version (:version @events/journal)
                                     :online-players (vec (sort (keys (:sessions @auth/state))))
                                     :gathering-players (vec (sort (keys @world/gathering))))))))
    :register (auth/register! connection player-id name client-kind)
    :login (auth/login! connection player-id token server-instance)
    :collect (auth/failure :collect-disabled)
    :gather (auth/failure :gather-disabled)
    (:move :inventory :craft :restart-match :build :build-check :attack-building :attack-bandit :repair-building :gather-start :gather-heartbeat :gather-finish :gather-cancel)
    (dosync
      (ensure auth/state)
      (if-let [owner (auth/owner connection)]
        (if (or (nil? player-id) (= owner player-id))
          (let [state (ensure world/world)
                id (world/match-id state)]
            (cond
              (and (match-commands type)
                   (or (contains? message :match-id) (pos? id))
                   (not= match-id id)) (auth/failure :stale-match)
              (and (match-commands type) (world/match-finished? state)) world/match-finished-result
              :else
              (run-paced! state owner connection message
                #(case type
                  :restart-match (let [result (world/restart-match! owner match-id)]
                                   (cond-> result
                                     (= :ok (:status result)) (assoc :world (world/get-world))))
                  :move (let [result (world/move-player-result owner direction)]
                          (cond-> result
                            (and (= :ok (:status result)) (true? (:include-world message)))
                            (assoc :world (world/get-world))))
                  :build-check (world/check-build owner building-type position)
                  :build (assoc (world/build! owner building-type position) :world (world/get-world))
                  :attack-building (assoc (world/attack-building! owner position building-id attack-seq)
                                          :world (world/get-world))
                  :attack-bandit (assoc (world/attack-bandit! owner position bandit-id attack-seq)
                                        :world (world/get-world))
                  :repair-building (assoc (world/repair-building! owner position building-id repair-seq)
                                          :world (world/get-world))
                  :gather-start (world/start-gather! owner connection attempt-id
                                                     (select-keys message [:resource-type :position]))
                  :gather-heartbeat (world/update-gather! owner connection operation-id false)
                  :gather-finish (world/update-gather! owner connection operation-id true)
                  :gather-cancel (world/cancel-gather! owner connection operation-id attempt-id)
                  :inventory (if-let [items (world/player-inventory owner)]
                               {:status :ok :inventory items}
                               (auth/failure :player-not-found))
                  :craft (assoc (world/craft! owner tool) :world (world/get-world))))))
          (auth/failure :wrong-player))
        (auth/failure :not-authenticated)))
    (auth/failure :unknown-command)))
(defn- read-request [line]
  (try
    (protocol/read-message line)
    (catch RuntimeException _ nil)))

(defn- dispatch-request [connection mode {:keys [subscription snapshot]} request]
  (case (:type request)
    (:subscribe-events :unsubscribe-events)
    (cond
      (nil? (auth/owner connection)) (auth/failure :not-authenticated)
      (= :unsubscribe-events (:type request))
      (do (reset! subscription nil) {:status :ok})
      @subscription (auth/failure :already-subscribed)
      :else
      (let [{:keys [version] :as journal} @events/journal
            cursor (get request :since (or @snapshot version))]
        (cond
          (not (and (integer? cursor) (not (neg? cursor)))) (auth/failure :invalid-version)
          (nil? (events/after journal cursor)) (auth/failure :resync-required)
          :else (do (reset! subscription {:cursor cursor :mode mode})
                    {:status :ok :since cursor :world-version version}))))
    (let [response (process-message connection request)]
      (when-let [version (:world-version response)]
        (reset! snapshot version))
      response)))

(defn- process-edn-line [connection event-stream line]
  (if-let [[_ version] (re-matches #"текст\h+(\S+)" line)]
    (dosync
      (cond
        (nil? (auth/owner connection)) (auth/failure :not-authenticated)
        @(:subscription event-stream) (auth/failure :already-subscribed)
        (not= "1" version) (auth/failure :unsupported-version)
        :else {:status :ok :mode :text :version 1
               :match-id (world/match-id (ensure world/world))}))
    (if-let [request (read-request line)]
      (dispatch-request connection :edn event-stream request)
      (auth/failure :invalid-message))))

(defn- process-text-line [connection event-stream line match-id]
  (let [parsed (text-commands/parse-command line)]
    (if-let [owner (auth/owner connection)]
      (if (= :error (:status parsed))
        [parsed parsed]
        (let [type (:type parsed)
              request (cond-> (assoc parsed :player-id owner)
                        (match-commands type) (assoc :match-id match-id)
                        (= :state type) (assoc :include-building-sequences true)
                        (= :move type) (assoc :include-world true))
              reply (dispatch-request connection :text event-stream request)]
          [request reply]))
      [parsed (auth/failure :not-authenticated)])))

(defn- encode-event [mode event]
  (if (= :text mode) (text-protocol/write-event event) (protocol/write-message event)))

(defn- write-line! [^BufferedWriter writer line]
  (.write writer (str line "\n"))
  (.flush writer))

(defn handle-client [^Socket socket]
  (try
    (with-open [socket socket
                reader (BufferedInputStream. (.getInputStream socket))
                writer (BufferedWriter. (OutputStreamWriter. (.getOutputStream socket)
                                                               StandardCharsets/UTF_8))]
      (let [event-stream (stream/open-stream socket)
            writer-task (future (stream/write-loop! event-stream #(write-line! writer %)))
            event-task (future (stream/pump! event-stream encode-event))]
        (try
          (loop [text-match-id nil]
            (when-let [line (framing/read-line! reader)]
              (let [written (promise)
                    reply (locking event-stream
                            (let [[command reply] (if (some? text-match-id)
                                                    (process-text-line socket event-stream line text-match-id)
                                                    [nil (process-edn-line socket event-stream line)])
                                  wire-reply (dissoc reply :object :match-id)
                                  encoded (if (some? text-match-id)
                                            (text-protocol/write-reply command wire-reply)
                                            (protocol/write-message wire-reply))]
                              (stream/send! event-stream [encoded written])
                              reply))]
                (when (:completed reply)
                  (world/schedule-resource-restore (:position reply) (:object reply) (:match-id reply)))
                (when (stream/await-write! event-stream written)
                  (recur (if (= :text (:mode reply)) (:match-id reply) text-match-id))))))
          (finally
            (auth/disconnect! socket)
            (.close socket)
            (future-cancel event-task)
            (future-cancel writer-task)))))
    (catch IOException _ nil)))

(defn serve! [^ServerSocket listener]
  (try
    (while (not (.isClosed listener))
      (let [socket (.accept listener)]
        (future (handle-client socket))))
    (catch SocketException error
      (when-not (.isClosed listener) (throw error)))))

(defn start-bandits! []
  (world/initialize-bandits!)
  (let [executor (Executors/newSingleThreadScheduledExecutor
                  (reify ThreadFactory
                    (newThread [_ task]
                      (doto (Thread. task "settlement-bandits") (.setDaemon true)))))]
    (.scheduleWithFixedDelay executor
      ^Runnable (bound-fn []
                   (try (let [id (world/match-id @world/world)]
                          (world/tick-bandits! (quot (world/now-ns) 1000000) id))
                        (catch Exception failure
                          (binding [*out* *err*]
                            (println "Bandit tick failed:" (.getMessage failure))))))
      0 50 TimeUnit/MILLISECONDS)
    (reify Closeable
      (close [_]
        (.shutdownNow executor)
        (.awaitTermination executor 5 TimeUnit/SECONDS)))))

(defn start-server [port]
  (with-open [listener (ServerSocket. (int port) 50 (InetAddress/getLoopbackAddress))
              scheduler (start-bandits!)]
    (println (str "Server started on port " (.getLocalPort listener)))
    (serve! listener)))
