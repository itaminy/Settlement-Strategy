(ns settlement.server
  (:require [settlement.auth :as auth]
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

(defn- process-message [connection {:keys [type player-id name direction token server-instance client-kind tool attempt-id operation-id building-type position match-id building-id bandit-id attack-seq repair-seq include-building-sequences] :as message}]
  (case type
    :hello {:status :ok :server-instance (:instance @auth/state)}
    :state (dosync
             (let [response {:status :ok :world (world/get-world)}]
               (if-let [owner (when (true? include-building-sequences) (auth/owner connection))]
                 (assoc response :building-sequences (world/building-command-sequences owner))
                 response)))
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
              (case type
                :restart-match (let [result (world/restart-match! owner match-id)]
                                 (cond-> result
                                   (= :ok (:status result)) (assoc :world (world/get-world))))
                :move (world/move-player-result owner direction)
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
                :craft (assoc (world/craft! owner tool) :world (world/get-world)))))
          (auth/failure :wrong-player))
        (auth/failure :not-authenticated)))
    (auth/failure :unknown-command)))
(defn- read-request [line]
  (try
    (protocol/read-message line)
    (catch RuntimeException _ nil)))

(defn- process-edn-line [connection line]
  (if-let [[_ version] (re-matches #"текст\h+(\S+)" line)]
    (dosync
      (cond
        (nil? (auth/owner connection)) (auth/failure :not-authenticated)
        (not= "1" version) (auth/failure :unsupported-version)
        :else {:status :ok :mode :text :version 1
               :match-id (world/match-id (ensure world/world))}))
    (if-let [request (read-request line)]
      (process-message connection request)
      (auth/failure :invalid-message))))

(defn- process-text-line [connection line match-id]
  (let [parsed (text-commands/parse-command line)]
    (dosync
      (ensure auth/state)
      (if-let [owner (auth/owner connection)]
        (cond
          (= :error (:status parsed)) [parsed parsed]
          (or (:include-world-version parsed)
              (#{:subscribe-events :unsubscribe-events} (:type parsed)))
          [parsed (auth/failure :unknown-command)]
          :else
          (let [type (:type parsed)
                request (cond-> (assoc parsed :player-id owner)
                          (match-commands type) (assoc :match-id match-id)
                          (= :state type) (assoc :include-building-sequences true))
                reply (process-message connection request)]
            [request (cond-> reply
                       (and (= :ok (:status reply)) (= :move type))
                       (assoc :world (world/get-world))
                       (and (= :ok (:status reply)) (= :state type))
                       (assoc-in [:world :world-seed] config/world-seed))]))
        [parsed (auth/failure :not-authenticated)]))))

(defn- write-line! [^BufferedWriter writer line]
  (.write writer (str line "\n"))
  (.flush writer))

(defn handle-client [^Socket socket]
  (try
    (with-open [socket socket
                reader (BufferedInputStream. (.getInputStream socket))
                writer (BufferedWriter. (OutputStreamWriter. (.getOutputStream socket)
                                                               StandardCharsets/UTF_8))]
      (try
        (loop [text-match-id nil]
          (when-let [line (framing/read-line! reader)]
            (let [[command reply] (if (some? text-match-id)
                                    (process-text-line socket line text-match-id)
                                    [nil (process-edn-line socket line)])
                  wire-reply (dissoc reply :object :match-id)]
              ;; Schedule only after the request transaction has committed.
              (when (:completed reply)
                (world/schedule-resource-restore (:position reply) (:object reply) (:match-id reply)))
              (write-line! writer (if (some? text-match-id)
                                    (text-protocol/write-reply command wire-reply)
                                    (protocol/write-message wire-reply)))
              (recur (if (= :text (:mode reply)) (:match-id reply) text-match-id)))))
        (finally
          (auth/disconnect! socket))))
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
