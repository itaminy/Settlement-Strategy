(ns settlement.server
  (:require [settlement.auth :as auth]
            [settlement.framing :as framing]
            [settlement.protocol :as protocol]
            [settlement.world :as world])
  (:import [java.io BufferedInputStream BufferedWriter IOException OutputStreamWriter]
           [java.net InetAddress ServerSocket Socket SocketException]
           [java.nio.charset StandardCharsets]))

(def ^:private match-commands
  #{:move :craft :build :build-check :gather-start :gather-heartbeat :gather-finish :gather-cancel})

(defn- process-message [connection {:keys [type player-id name direction token server-instance client-kind tool attempt-id operation-id building-type position match-id] :as message}]
  (case type
    :hello {:status :ok :server-instance (:instance @auth/state)}
    :state {:status :ok :world (world/get-world)}
    :register (auth/register! connection player-id name client-kind)
    :login (auth/login! connection player-id token server-instance)
    :collect (auth/failure :collect-disabled)
    :gather (auth/failure :gather-disabled)
    (:move :inventory :craft :restart-match :build :build-check :gather-start :gather-heartbeat :gather-finish :gather-cancel)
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
        (loop []
          (when-let [line (framing/read-line! reader)]
            (let [request (read-request line)
                  reply (if request
                          (process-message socket request)
                          (auth/failure :invalid-message))]
              ;; Schedule only after the request transaction has committed.
              (when (:completed reply)
                (world/schedule-resource-restore (:position reply) (:object reply) (:match-id reply)))
              (write-line! writer (protocol/write-message (dissoc reply :object :match-id)))
              (recur))))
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

(defn start-server [port]
  (with-open [listener (ServerSocket. (int port) 50 (InetAddress/getLoopbackAddress))]
    (println (str "Server started on port " (.getLocalPort listener)))
    (serve! listener)))
