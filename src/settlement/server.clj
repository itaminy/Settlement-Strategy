(ns settlement.server
  (:require [settlement.framing :as framing]
            [settlement.protocol :as protocol]
            [settlement.world :as world])
  (:import [java.io BufferedInputStream BufferedWriter IOException OutputStreamWriter]
           [java.net InetAddress ServerSocket Socket SocketException]
           [java.nio.charset StandardCharsets]))

(defn- failure [code]
  {:status :error :code code})

(defn- register! [player-id name]
  (if-not (and (integer? player-id) (pos? player-id)
               (string? name) (not (empty? name)))
    (failure :invalid-registration)
    (dosync
      (cond
        (contains? (:players (world/get-world)) player-id) (failure :player-exists)
        (world/add-player player-id name) {:status :ok}
        :else (failure :map-full)))))

(defn- process-message [owner {:keys [type player-id name direction]}]
  (case type
    :state {:status :ok :world (world/get-world)}
    :register (if owner (failure :already-authenticated) (register! player-id name))
    :move (cond
            (nil? owner) (failure :not-authenticated)
            (and (some? player-id) (not= owner player-id)) (failure :wrong-player)
            :else (world/move-player-result owner direction))
    (failure :unknown-command)))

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
      (loop [owner nil]
        (when-let [line (framing/read-line! reader)]
          (let [request (read-request line)
                reply (if request (process-message owner request) (failure :invalid-message))
                registered? (and (= :register (:type request)) (= :ok (:status reply)))]
            (write-line! writer (protocol/write-message reply))
            (recur (if registered? (:player-id request) owner))))))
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
