(ns settlement.events-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [settlement.auth :as auth]
            [settlement.event-log :as log]
            [settlement.event-stream :as stream]
            [settlement.protocol :as protocol]
            [settlement.server :as server]
            [settlement.world :as world])
  (:import [java.io BufferedReader BufferedWriter]
           [java.net ServerSocket Socket SocketTimeoutException]
           [java.util.concurrent CyclicBarrier TimeUnit]))

(use-fixtures :each
  (fn [test]
    (with-redefs [auth/state (ref (auth/new-state))
                  log/journal (log/new-log)
                  world/world (ref {:players {} :objects {} :match world/initial-match})
                  world/gathering (ref {})
                  world/now-ns (constantly 0)]
      (test))))

(defn- open-client [^ServerSocket listener]
  (let [socket (doto (Socket. "127.0.0.1" (.getLocalPort listener)) (.setSoTimeout 5000))
        peer (.accept listener)]
    {:socket socket :task (future (server/handle-client peer))
     :in (io/reader (.getInputStream socket) :encoding "UTF-8")
     :out (io/writer (.getOutputStream socket) :encoding "UTF-8")}))

(defn- close-client [{:keys [^Socket socket task]}]
  (.close socket)
  (deref task 5000 nil)
  (future-cancel task))

(defn- read-line! [{:keys [^BufferedReader in]}]
  (.readLine in))

(defn- send-line! [{:keys [^BufferedWriter out]} line]
  (.write out (str line "\n"))
  (.flush out))

(defn- text! [client line]
  (send-line! client line)
  (read-line! client))

(defn- edn! [client command]
  (protocol/read-message (text! client (protocol/write-message command))))

(defn- register! [client id]
  (edn! client {:type :register :player-id id :name (str "Игрок " id) :client-kind (if (= id 2) :prolog :human)}))

(defn- silent? [{:keys [^Socket socket] :as client}]
  (.setSoTimeout socket 150)
  (try (read-line! client) false
       (catch SocketTimeoutException _ true)
       (finally (.setSoTimeout socket 5000))))

(deftest concurrent-transactions-commit-in-journal-order
  (world/add-player 1 "A")
  (world/add-player 2 "B")
  (let [barrier (CyclicBarrier. 2)
        credit (fn [id] (future (.await barrier 3 TimeUnit/SECONDS)
                               (dotimes [_ 30] (world/collect-resource id :wood 1))))
        a (credit 1) b (credit 2)]
    (is (not= ::timeout (deref a 5000 ::timeout)))
    (is (not= ::timeout (deref b 5000 ::timeout)))
    (is (= 60 (get-in (world/get-world) [:resources :wood])))
    (is (= (range 1 61) (map :version (:events @log/journal))))
    (is (every? #(= {:type :event :seq (:version %) :version (:version %)
                      :changes [:inventory-changed] :resync true} %)
                (:events @log/journal))))
  (let [before [(world/get-world) @log/journal]]
    (is (thrown? IllegalStateException
                 (dosync (world/collect-resource 1 :wood 1)
                         (throw (IllegalStateException. "rollback")))))
    (is (= before [(world/get-world) @log/journal]))))

(deftest edn-recovers-a-gap-and-requires-a-fresh-snapshot-after-history-loss
  (with-open [listener (ServerSocket. 0)]
    (let [a (open-client listener) b (open-client listener)]
      (try
        (is (= :not-authenticated (:code (edn! a {:type :subscribe-events}))))
        (is (= :not-authenticated (:code (edn! a {:type :state :include-world-version true}))))
        (let [credentials (register! a 1)
              version (:world-version (edn! a {:type :state :include-world-version true}))]
          (is (= :ok (:status (register! b 2))))
          (is (= :ok (:status (edn! b {:type :move :direction :right}))))
          (is (= {:status :ok :since version :world-version (+ version 2)}
                 (edn! a {:type :subscribe-events})))
          (let [pushes (mapv (fn [_] (protocol/read-message (read-line! a))) (range 2))]
            (is (= [[:player-connected] [:player-moved]] (mapv :changes pushes)))
            (is (= [(inc version) (+ version 2)] (mapv :seq pushes)))
            (is (every? #(= #{:type :version :seq :changes :resync} (set (keys %))) pushes))
            (is (not-any? #(.contains (pr-str %) (:token credentials)) pushes)))
          (is (= :already-subscribed (:code (edn! a {:type :subscribe-events}))))
          (is (= :ok (:status (edn! a {:type :unsubscribe-events}))))
          (dotimes [_ (inc log/history-limit)] (world/collect-resource 2 :stone 1))
          (is (= log/history-limit (count (:events @log/journal))))
          (is (silent? a))
          (is (= :resync-required (:code (edn! a {:type :subscribe-events :since version}))))
          (let [snap (edn! a {:type :state :include-world-version true})]
            (is (= (inc log/history-limit) (get-in snap [:world :resources :stone])))
            (is (= (:version @log/journal) (:world-version snap)))
            (is (= (:world-version snap) (:since (edn! a {:type :subscribe-events}))))
            (is (= :ok (:status (edn! a {:type :move :direction :up}))))
            (is (= [:player-moved] (:changes (protocol/read-message (read-line! a)))))))
        (finally (close-client a) (close-client b))))))

(deftest text-subscription-survives-victory-and-restart
  (with-open [listener (ServerSocket. 0)]
    (let [edn (open-client listener) text (open-client listener)]
      (try
        (register! edn 1)
        (let [credentials (register! text 2)]
          (is (= :text (:mode (protocol/read-message (text! text "текст 1")))))
          (dosync
            (alter world/world update-in [:players 1] assoc :x 10 :y 10
                   :inventory {:items {:wood 20 :stone 10}})
            (alter world/world assoc :objects
                   (into {} (for [x [2 5 8 11]]
                              [[x 4] {:type :building :kind :mine :team :blue}]))))
          (is (re-find #"^reply v=1 ok world-versioned version=2" (text! text "покажи мир с версией")))
          (is (= "reply v=1 ok subscribe-events since=2 version=2"
                 (text! text "подпишись на события")))
          (is (= :ok (:status (edn! edn {:type :build :building-type :sawmill :position [11 10]}))))
          (is (= "event v=1 version=3 seq=3 changes=[building-created,score-changed,match-finished] resync=true"
                 (read-line! text)))
          (is (= "reply v=1 error code=match-finished" (text! text "иди вниз")))
          (is (= :ok (:status (edn! edn {:type :restart-match :match-id 0}))))
          (is (= "event v=1 version=4 seq=4 changes=[match-started,score-changed] resync=true"
                 (read-line! text)))
          (is (re-find #"blue=0 red=0 phase=active winner=none" (text! text "покажи мир с версией")))
          (is (= "reply v=1 error code=stale-match" (text! text "иди вниз")))
          (is (= "reply v=1 ok unsubscribe-events" (text! text "отпишись от событий")))
          (.shutdownOutput ^Socket (:socket text))
          (is (nil? (read-line! text)))
          (let [next (open-client listener)]
            (try
              (is (= :ok (:status (edn! next (assoc (select-keys credentials [:token :server-instance])
                                                   :type :login :player-id 2)))))
              (is (= :text (:mode (protocol/read-message (text! next "текст 1")))))
              (is (re-find #"^reply v=1 ok move " (text! next "иди влево")))
              (finally (close-client next)))))
        (finally (close-client edn) (close-client text))))))

(deftest a-stalled-writer-overflows-its-queue-without-blocking-other-clients
  (let [writer stream/write-loop!
        stalled (promise)
        release (promise)]
    (with-redefs [stream/write-loop! (fn [state write-line!]
                                      (writer state (fn [line]
                                                      (when (.startsWith ^String line "{:type :event")
                                                        (deliver stalled true)
                                                        (deref release 5000 nil))
                                                      (write-line! line))))]
      (with-open [listener (ServerSocket. 0)]
        (let [slow (open-client listener) healthy (open-client listener)]
          (try
            (register! slow 1)
            (register! healthy 2)
            (is (= :ok (:status (edn! slow {:type :subscribe-events}))))
            (dotimes [_ (+ stream/queue-capacity 8)] (world/collect-resource 2 :wood 1))
            (is (true? (deref stalled 3000 false)))
            (is (= :ok (:status (edn! healthy {:type :move :direction :right}))))
            (is (nil? (read-line! slow)))
            (is (= :ok (:status (edn! healthy {:type :state}))))
            (finally
              (deliver release true)
              (close-client slow)
              (close-client healthy))))))))
