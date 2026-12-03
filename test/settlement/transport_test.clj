(ns settlement.transport-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.framing :as framing]
            [settlement.protocol :as protocol]
            [settlement.server :as server]
            [settlement.world :as world])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net InetAddress ServerSocket Socket]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent CyclicBarrier TimeUnit]))

(defn- local-client [port]
  (doto (Socket. (InetAddress/getLoopbackAddress) (int port))
    (.setSoTimeout 5000)))

(defn- reader [^Socket socket]
  (BufferedReader. (InputStreamReader. (.getInputStream socket) StandardCharsets/UTF_8)))

(defn- send! [^Socket socket ^String text]
  (let [output (.getOutputStream socket)]
    (.write output (.getBytes text StandardCharsets/UTF_8))
    (.flush output)))

(defn- reply [^BufferedReader input]
  (protocol/read-message (.readLine input)))

(defn- request [socket input message]
  (send! socket (str (protocol/write-message message) "\n"))
  (reply input))

(defn- with-server [check]
  (with-open [listener (ServerSocket. 0 16 (InetAddress/getLoopbackAddress))]
    (let [worker (future (server/serve! listener))]
      (try
        (check (.getLocalPort listener))
        (finally
          (.close listener)
          (is (nil? (deref worker 5000 ::timeout))))))))

(deftest clients-register-move-and-observe-the-same-world
  (with-redefs [world/world (ref {:players {} :objects world/initial-objects})]
    (with-server
      (fn [port]
        (with-open [a (local-client port) b (local-client port)]
          (let [in-a (reader a) in-b (reader b)]
            (is (= :not-authenticated (:code (request a in-a {:type :move :player-id 1 :direction :right}))))
            (send! a "{:type :register ")
            (send! a ":player-id 1 :name \"Анна\"}\r\n")
            (is (= {:status :ok} (reply in-a)))
            (is (= :player-exists (:code (request b in-b {:type :register :player-id 1 :name "Bob"}))))
            (is (= {:status :ok} (request b in-b {:type :register :player-id 2 :name "Bob"})))
            (is (= :wrong-player (:code (request b in-b {:type :move :player-id 1 :direction :right}))))
            (is (= {:status :ok} (request a in-a {:type :move :player-id 1 :direction :right})))
            (let [state (:world (request b in-b {:type :state}))]
              (is (= "Анна" (get-in state [:players 1 :name])))
              (is (= [24 25] ((juxt :x :y) (get-in state [:players 1]))))
              (is (= state (world/get-world))))))))))

(deftest invalid-edn-does-not-poison-the-session
  (with-server
    (fn [port]
      (with-open [socket (local-client port)]
        (let [input (reader socket)]
          (doseq [line ["\n" "{:type\n" "[]\n" "{:type :state} {}\n" "#unregistered {}\n"]]
            (send! socket line)
            (is (= :invalid-message (:code (reply input)))))
          (is (= :unknown-command (:code (request socket input {:type :unknown}))))
          (is (= :invalid-registration (:code (request socket input {:type :register :player-id 0 :name "A"}))))
          (is (= :ok (:status (request socket input {:type :state})))))))))

(deftest bad-frames-close-only-the-sending-socket
  (with-server
    (fn [port]
      (with-open [healthy (local-client port)]
        (let [input (reader healthy)]
          (doseq [payload [(byte-array [(unchecked-byte 0xC3) 10])
                           (.getBytes (str (apply str (repeat (inc framing/max-request-bytes) "x")) "\n")
                                      StandardCharsets/UTF_8)]]
            (with-open [bad (local-client port)]
              (.write (.getOutputStream bad) ^bytes payload)
              (is (nil? (.readLine (reader bad)))))
            (is (= :ok (:status (request healthy input {:type :state}))))))))))

(deftest concurrent-tcp-moves-claim-a-cell-once
  (with-redefs [world/world (ref {:players {} :objects {}})]
    (with-server
      (fn [port]
        (with-open [a (local-client port) b (local-client port)]
          (let [in-a (reader a) in-b (reader b)
                gate (CyclicBarrier. 2)
                move (fn [socket input direction]
                       (future
                         (.await gate 3 TimeUnit/SECONDS)
                         (request socket input {:type :move :direction direction})))]
            (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "A"}))))
            (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "B"}))))
            (dosync
              (alter world/world update-in [:players 1] assoc :x 0 :y 0)
              (alter world/world update-in [:players 2] assoc :x 2 :y 0))
            (let [left (move a in-a :right) right (move b in-b :left)
                  results [(deref left 6000 {}) (deref right 6000 {})]]
              (is (= {:ok 1 :error 1} (frequencies (map :status results))))
              (is (= [:player-blocked] (keep :code results)))
              (is (= 1 (count (filter #(= [1 0] ((juxt :x :y) %))
                                       (vals (:players (world/get-world))))))))))))))
