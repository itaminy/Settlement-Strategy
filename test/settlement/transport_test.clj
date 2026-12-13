(ns settlement.transport-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [settlement.auth :as auth]
            [settlement.framing :as framing]
            [settlement.protocol :as protocol]
            [settlement.server :as server]
            [settlement.world :as world]
            [settlement.layout :as layout]
            [settlement.landscape :as landscape]
            [settlement.settlement-design :as design])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net InetAddress ServerSocket Socket]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent CyclicBarrier TimeUnit]))

(use-fixtures :each
  (fn [test]
    (with-redefs [auth/state (ref (auth/new-state))
                  world/gathering (ref {})]
      (test))))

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
            (is (= :ok (:status (reply in-a))))
            (is (= :player-exists (:code (request b in-b {:type :register :player-id 1 :name "Bob"}))))
            (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "Bob"}))))
            (is (= :wrong-player (:code (request b in-b {:type :move :player-id 1 :direction :right}))))
            (is (= {:status :ok} (request a in-a {:type :move :player-id 1 :direction :right})))
            (let [state (:world (request b in-b {:type :state}))]
              (is (= "Анна" (get-in state [:players 1 :name])))
              (is (= [24 25] ((juxt :x :y) (get-in state [:players 1]))))
              (is (= state (world/get-world))))
            (let [moved (request a in-a {:type :move :direction :right :include-world true})
                  state (:world moved)]
              (is (= :ok (:status moved)))
              (is (= [25 25] ((juxt :x :y) (get-in state [:players 1]))))
              (is (= state (:world (request b in-b {:type :state})))))))))))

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

(deftest tcp-login-preserves-position-and-rejects-impersonation
  (with-redefs [world/world (ref {:players {} :objects world/initial-objects})]
    (with-server
      (fn [port]
        (with-open [other (local-client port)]
          (let [in-other (reader other)
                bot (request other in-other {:type :register :player-id 2 :name "Bot" :client-kind :prolog})
                login (with-open [first-client (local-client port)]
                        (let [input (reader first-client)
                              hello (request first-client input {:type :hello})
                              registered (request first-client input {:type :register :player-id 1 :name "Human"})
                              login (assoc (select-keys registered [:token :server-instance])
                                           :type :login :player-id 1)]
                          (is (= :ok (:status registered)))
                          (is (= (:server-instance hello) (:server-instance registered)))
                          (is (= :ok (:status (request first-client input {:type :move :direction :right}))))
                          (with-open [impostor (local-client port)]
                            (is (= :already-connected (:code (request impostor (reader impostor) login)))))
                          (.shutdownOutput first-client)
                          (is (nil? (.readLine input)))
                          login))]
            (is (= :ok (:status bot)))
            (with-open [reconnected (local-client port)]
              (let [input (reader reconnected)]
                (is (= :not-authenticated (:code (request reconnected input {:type :move :player-id 1 :direction :right}))))
                (is (= :invalid-credentials
                       (:code (request reconnected input (assoc login :token "wrong-token")))))
                (is (= {:status :ok} (request reconnected input login)))
                (let [players (get-in (request reconnected input {:type :state}) [:world :players])]
                  (is (= [:blue :red] (mapv #(get-in players [% :team]) [1 2])))
                  (is (= [24 25] ((juxt :x :y) (players 1)))))
                (is (= :wrong-player (:code (request reconnected input {:type :move :player-id 2 :direction :right}))))
                (is (= :ok (:status (request reconnected input {:type :move :direction :right}))))
                (is (= 25 (get-in (request other in-other {:type :state}) [:world :players 1 :x])))))))))))


(deftest tcp-crafting-is-restricted-to-the-session-owner
  (with-redefs [world/world (ref {:players {} :objects world/initial-objects})]
    (with-server
      (fn [port]
        (with-open [a (local-client port) b (local-client port)]
          (let [in-a (reader a) in-b (reader b)]
            (is (= :not-authenticated (:code (request a in-a {:type :inventory}))))
            (is (= :not-authenticated (:code (request a in-a {:type :craft :player-id 1 :tool :axe}))))
            (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "A"}))))
            (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "B"}))))
            (is (world/collect-resource 1 :wood 3))
            (is (world/collect-resource 1 :stone 2))
            (is (= :wrong-player (:code (request b in-b {:type :inventory :player-id 1}))))
            (is (= :wrong-player (:code (request b in-b {:type :craft :player-id 1 :tool :axe}))))
            (is (= :collect-disabled (:code (request b in-b {:type :collect :player-id 2 :resource :wood :amount 100}))))
            (is (= :insufficient-items (:code (request b in-b {:type :craft :tool :axe}))))
            (is (= {:wood 3 :stone 2 :axe 0 :pickaxe 0}
                   (get-in (request a in-a {:type :inventory :player-id 1}) [:inventory :items])))
            (let [crafted (request a in-a {:type :craft :player-id 1 :tool :axe})]
              (is (= :ok (:status crafted)))
              (is (= {:wood 0 :stone 0 :axe 1 :pickaxe 0}
                     (get-in crafted [:world :players 1 :inventory :items]))))
            (is (= {:wood 0 :stone 0 :axe 0 :pickaxe 0}
                   (get-in (request b in-b {:type :inventory}) [:inventory :items])))))))))

(deftest concurrent-tcp-gather-finishes-award-once-and-schedule-one-restore
  (let [clock (atom 0)
        scheduled (atom [])]
    (with-redefs [world/world (ref {:players {} :objects {[1 0] :stone}})
                  world/now-ns #(deref clock)
                  world/schedule-resource-restore (fn [position object match-id]
                                                    (swap! scheduled conj [position object match-id]))]
      (with-server
        (fn [port]
          (with-open [a (local-client port) b (local-client port)]
            (let [in-a (reader a) in-b (reader b)
                  gate (CyclicBarrier. 2)]
              (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "A"}))))
              (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "B"}))))
              (dosync
                (alter world/world update-in [:players 1] assoc :x 0 :y 0)
                (alter world/world update-in [:players 2] assoc :x 2 :y 0))
              (let [start {:type :gather-start :attempt-id "start" :position [1 0] :resource-type :stone}
                    op-a (:operation-id (request a in-a start))
                    op-b (:operation-id (request b in-b start))
                    finish (fn [socket input operation]
                             (future (.await gate 3 TimeUnit/SECONDS)
                                     (request socket input {:type :gather-finish :operation-id operation})))]
                (is (and (string? op-a) (string? op-b) (not= op-a op-b)))
                (is (= :wrong-player (:code (request b in-b {:type :gather-finish :player-id 1 :operation-id op-a}))))
                (doseq [ms [1000 2000 3000]]
                  (reset! clock (* ms 1000000))
                  (is (= :ok (:status (request a in-a {:type :gather-heartbeat :operation-id op-a}))))
                  (is (= :ok (:status (request b in-b {:type :gather-heartbeat :operation-id op-b})))))
                (reset! clock 4000000000)
                (let [left (finish a in-a op-a)
                      right (finish b in-b op-b)
                      replies [(deref left 6000 {}) (deref right 6000 {})]]
                  (is (= {:ok 1 :error 1} (frequencies (map :status replies))))
                  (is (= [:no-active-gather] (keep :code replies)))
                  (is (= 1 (reduce + (map #(get-in (world/player-inventory %) [:items :stone]) [1 2]))))
                  (is (= [[[1 0] :stone 0]] @scheduled))
                  (is (= :no-active-gather (:code (request a in-a {:type :gather-finish :operation-id op-a}))))
                  (is (nil? (get-in (world/get-world) [:objects [1 0]]))))))))))))


(deftest concurrent-tcp-builds-charge-only-the-winner
  (with-redefs [world/world (ref {:players {} :objects {}})]
    (with-server
      (fn [port]
        (with-open [a (local-client port) b (local-client port)]
          (let [in-a (reader a) in-b (reader b)
                gate (CyclicBarrier. 2)
                build {:type :build :building-type :house :position [11 11]}
                submit (fn [socket input]
                         (future (.await gate 3 TimeUnit/SECONDS)
                                 (request socket input build)))]
            (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "A"}))))
            (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "B" :client-kind :prolog}))))
            (dosync
              (alter world/world update-in [:players 1] assoc :x 10 :y 11)
              (alter world/world update-in [:players 2] assoc :x 13 :y 11))
            (doseq [id [1 2]] (world/change-player-items! id {:wood 15 :stone 10}))
            (is (= :wrong-player (:code (request a in-a (assoc build :player-id 2)))))
            (is (= :ok (:status (request a in-a (assoc build :type :build-check)))))
            (let [left (submit a in-a)
                  right (submit b in-b)
                  results [(deref left 6000 {}) (deref right 6000 {})]
                  state (world/get-world)
                  building (get-in state [:objects [11 11]])
                  owner (:owner-id building)]
              (is (= {:ok 1 :error 1} (frequencies (map :status results))))
              (is (= [:object-blocked] (keep :code results)))
              (is (= #{[11 11]} (set (keys (:objects state)))))
              (is (= (get-in state [:players owner :team]) (:team building)))
              (is (= 0 (get-in state [:players owner :inventory :items :wood])))
              (is (= 15 (get-in state [:players (if (= owner 1) 2 1) :inventory :items :wood]))))))))))

(deftest tcp-match-restarts-with-existing-sessions-and-rejects-old-commands
  (let [clock (atom 0)]
    (with-redefs [world/world (ref {:players {} :objects {} :match world/initial-match
                                   :match-id 0 :match-started-at 0})
                  world/now-ns #(deref clock)]
      (with-server
        (fn [port]
          (with-open [a (local-client port) b (local-client port)]
            (let [in-a (reader a) in-b (reader b)
                  restart {:type :restart-match :match-id 0}
                  move {:type :move :direction :right}]
              (is (= :not-authenticated (:code (request a in-a restart))))
              (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "Blue"}))))
              (is (= :ok (:status (request b in-b {:type :register :player-id 2 :name "Red" :client-kind :prolog}))))
              (is (= :match-active (:code (request a in-a restart))))
              (dosync
                (alter world/world update-in [:players 1] assoc :x 10 :y 10)
                (alter world/world assoc :objects
                       (into {} (for [x [2 5 8 11]]
                                  [[x 4] {:type :building :kind :mine :team :blue}]))))
              (world/change-player-items! 1 {:wood 10 :stone 20})
              (reset! clock 3500000000)
              (is (= :ok (:status (request a in-a {:type :build :building-type :mine :position [11 10]}))))
              (reset! clock 7000000000)
              (let [state (:world (request b in-b {:type :state}))]
                (is (= {:scores {:blue 100 :red 0} :phase :finished :winner :blue} (:match state)))
                (is (= 3500 (:match-duration-ms state))))
              (doseq [message [move {:type :craft :tool :axe}
                               {:type :build :building-type :fence :position [11 10]}
                               {:type :gather-start :attempt-id "late"}
                               {:type :attack-building} {:type :repair-building}
                               {:type :gather-finish :operation-id "old"}]]
                (is (= :match-finished (:code (request a in-a message)))))
              (let [{:keys [status world]} (request a in-a restart)]
                (is (= :ok status))
                (is (= 1 (:match-id world)))
                (is (= world/initial-objects (:objects world)))
                (is (= world/initial-match (:match world)))
                (is (= 3500 (get-in world [:previous-match :duration-ms])))
                (is (= [:blue :red] (mapv #(get-in world [:players % :team]) [1 2])))
                (is (every? #(every? zero? (vals (get-in % [:inventory :items])))
                            (vals (:players world)))))
              (is (= :stale-match (:code (request a in-a restart))))
              (is (= :stale-match (:code (request b in-b (assoc move :match-id 0)))))
              (is (= :stale-match (:code (request b in-b move))))
              (is (= :ok (:status (request b in-b (assoc move :match-id 1))))))))))))

(deftest tcp-repair-and-competing-attacks
  (let [id (random-uuid)]
    (with-redefs [world/world (ref {:players {} :objects {}})]
      (with-server
        (fn [port]
          (with-open [a (local-client port) b (local-client port) c (local-client port)]
            (let [in-a (reader a) in-b (reader b) in-c (reader c)
                  repair {:type :repair-building :position [10 10] :building-id id :repair-seq 1}
                  attack {:type :attack-building :position [10 10] :building-id id :attack-seq 1}
                  gate (CyclicBarrier. 2)]
              (doseq [[socket input pid kind] [[a in-a 1 :human] [b in-b 2 :prolog] [c in-c 3 :prolog]]]
                (is (= :ok (:status (request socket input {:type :register :player-id pid :name "P" :client-kind kind})))))
              (dosync
                (alter world/world update-in [:players 1] assoc :x 9 :y 10)
                (alter world/world update-in [:players 2] assoc :x 10 :y 9)
                (alter world/world update-in [:players 3] assoc :x 11 :y 9)
                (alter world/world assoc-in [:objects [10 10]]
                       {:type :building :kind :house :owner-id 1 :team :blue
                        :building-id id :hp 5 :max-hp 200}))
              (world/change-player-items! 1 {:wood 1})
              (is (= :wrong-player (:code (request b in-b (assoc repair :player-id 1)))))
              (is (= [:ok 15] ((juxt :status :hp) (request a in-a repair))))
              (is (= {:attack-seq 0 :repair-seq 1}
                     (:building-sequences (request a in-a {:type :state :include-building-sequences true}))))
              (let [hit (fn [socket input] (future (.await gate 3 TimeUnit/SECONDS) (request socket input attack)))
                    left (hit b in-b) right (hit c in-c)
                    replies [(deref left 6000 {}) (deref right 6000 {})]]
                (is (= [0 5] (sort (map :hp replies))))
                (is (= 1 (count (filter :destroyed? replies))))
                (is (empty? (:objects (world/get-world))))))))))))


(deftest tcp-exposes-bandits-and-accepts-an-authorized-hit
  (let [id (random-uuid)]
    (with-redefs [world/world (ref {:players {} :objects {}})]
      (with-server
        (fn [port]
          (with-open [socket (local-client port)]
            (let [input (reader socket)
                  attack {:type :attack-bandit :position [11 10] :bandit-id id :attack-seq 1}]
              (is (= :not-authenticated (:code (request socket input attack))))
              (is (= :ok (:status (request socket input {:type :register :player-id 1 :name "Blue"}))))
              (dosync
                (alter world/world update-in [:players 1] assoc :x 10 :y 10)
                (alter world/world assoc :bandits {id {:id id :x 11 :y 10 :hp 10 :max-hp 100
                                                       :watch-team :blue :state :patrol :route [[11 10]]}}))
              (is (= 10 (get-in (request socket input {:type :state}) [:world :bandits id :hp])))
              (is (= :wrong-player (:code (request socket input (assoc attack :player-id 2)))))
              (let [hit (request socket input attack)]
                (is (= [:ok true] ((juxt :status :destroyed?) hit)))
                (is (= :waiting (get-in hit [:world :bandits id :state])))
                (is (= 1 (get-in (world/get-world) [:bandit-stats :bandits-killed]))))
              (dosync (alter world/world assoc :match {:phase :finished :winner :blue}))
              (is (= :match-finished (:code (request socket input (assoc attack :attack-seq 2))))))))))))


(deftest russian-protocol-switch-is-authenticated-and-local-to-the-socket
  (with-redefs [world/world (ref {:players {} :objects {}})]
    (with-server
      (fn [port]
        (with-open [a (local-client port) b (local-client port)]
          (let [in-a (reader a) in-b (reader b)
                text (fn [command]
                       (send! a (str command "\r\n"))
                       (.readLine in-a))]
            (send! a "текст 1\n")
            (is (= :not-authenticated (:code (reply in-a))))
            (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "Анна"}))))
            (send! a "текст 2\n")
            (is (= :unsupported-version (:code (reply in-a))))
            (is (= {:status :ok :mode :text :version 1}
                   (do (send! a "текст 1\n") (reply in-a))))
            (is (= "reply v=1 ok move x=24 y=25" (text "ИДИ ВПРАВО")))
            (is (= "reply v=1 ok inventory wood=0 stone=0 axe=0 pickaxe=0"
                   (text "покажи инвентарь")))
            (let [state (text "покажи мир")]
              (is (.startsWith state "reply v=1 ok world width=100 height=100 self=1"))
              (is (.contains state "player(1,24,25,blue,\"Анна\")"))
              (is (.contains state "attack_seq=0 repair_seq=0")))
            (doseq [[command code] [["покажи погоду" "unknown-command"]
                                    ["построй дом на" "missing-argument"]
                                    ["иди влево player-id 2" "invalid-argument"]]]
              (is (= (str "reply v=1 error code=" code) (text command))))
            (is (= :ok (:status (request b in-b {:type :state}))))
            (dosync (alter world/world assoc :match {:phase :finished :winner :blue
                                                      :scores {:blue 100 :red 0}}))
            (is (.contains (text "покажи мир") "blue=100 red=0 phase=finished winner=blue"))
            (is (= "reply v=1 error code=match-finished" (text "иди вниз")))
            (dosync (alter world/world assoc :match world/initial-match :match-id 1))
            (is (= "reply v=1 error code=stale-match" (text "иди вниз")))
            (is (= 1 (get-in (request b in-b {:type :state}) [:world :match-id])))
            (send! a (str (apply str (repeat (inc framing/max-request-bytes) "x")) "\n"))
            (is (nil? (.readLine in-a)))))))))


(deftest russian-gathering-uses-the-same-transactional-world-as-edn
  (let [clock (atom 0)
        restores (atom [])
        attempt "01234567-89ab-cdef-0123-456789abcdef"]
    (with-redefs [world/world (ref {:players {} :objects {[24 25] :tree}})
                  world/now-ns #(deref clock)
                  world/schedule-resource-restore (fn [& args] (swap! restores conj args))]
      (with-server
        (fn [port]
          (with-open [a (local-client port) b (local-client port)]
            (let [in-a (reader a) in-b (reader b)
                  text (fn [command] (send! a (str command "\n")) (.readLine in-a))]
              (is (= :ok (:status (request a in-a {:type :register :player-id 1 :name "Blue"}))))
              (send! a "текст 1\n")
              (is (= :text (:mode (reply in-a))))
              (let [started (text (str "собери дерево на 24 25 попытка " attempt))
                    [_ operation] (re-find #"operation_id=([0-9a-f-]+)" started)
                    finish (str "заверши добычу " operation)]
                (is (.startsWith started "reply v=1 ok gather-start"))
                (is (.contains started "duration_ms=3000 elapsed_ms=0"))
                (is (.startsWith (text finish) "reply v=1 error code=too-early"))
                (doseq [ms [1000 2000]]
                  (reset! clock (* ms 1000000))
                  (is (.startsWith (text (str "продолжай добычу " operation))
                                   "reply v=1 ok gather-heartbeat")))
                (reset! clock 3000000000)
                (is (= (str "reply v=1 ok gather-finish operation_id=" operation " resource=wood amount=1 x=24 y=25")
                       (text finish)))
                (is (= "reply v=1 error code=no-active-gather" (text finish)))
                (is (= 1 (get-in (request b in-b {:type :state}) [:world :resources :wood])))
                (is (= [[[24 25] :tree 0]] @restores))))))))))


(deftest tcp-bot-cooldown-survives-reconnection-and-protocol-switch
  (let [clock (atom 1000000000)]
    (with-redefs [world/world (ref {:players {} :objects {}})
                  world/now-ns (fn [] @clock)]
      (with-server
        (fn [port]
          (with-open [bot (local-client port) other (local-client port)]
            (let [in-bot (reader bot) in-other (reader other)
                  registered (request bot in-bot {:type :register :player-id 2 :name "Bot" :client-kind :prolog})
                  login (assoc (select-keys registered [:token :server-instance]) :type :login :player-id 2)
                  move {:type :move :direction :down}
                  frame (str (protocol/write-message move) "\n")]
              (is (= :ok (:status registered)))
              (send! bot (str frame frame))
              (is (= :ok (:status (reply in-bot))))
              (is (= :bot-cooldown (:code (reply in-bot))))
              (is (= :already-connected (:code (request other in-other login))))
              (is (= :ok (:status (request other in-other {:type :register :player-id 1 :name "Human"}))))
              (is (= :wrong-player (:code (request other in-other (assoc move :player-id 2)))))
              (dotimes [_ 2]
                (is (= :ok (:status (request other in-other (assoc move :direction :right))))))
              (is (not-any? (set (keys (:world (request other in-other {:type :state}))))
                            [:bot-players :bot-command-times]))
              (.shutdownOutput bot)
              (is (nil? (.readLine in-bot)))
              (with-open [first-login (local-client port) second-login (local-client port)]
                (let [sockets [first-login second-login]
                      inputs (mapv reader sockets)
                      barrier (CyclicBarrier. 2)
                      attempts (mapv (fn [socket input]
                                       (future
                                         (.await barrier 5 TimeUnit/SECONDS)
                                         (request socket input login)))
                                     sockets inputs)
                      results (mapv #(deref % 6000 ::timeout) attempts)
                      winner (if (= :ok (:status (first results))) 0 1)
                      again (sockets winner)
                      input (inputs winner)]
                  (is (= #{:ok :already-connected}
                         (set (map #(or (:code %) (:status %)) results))))
                  (is (= :bot-cooldown (:code (request again input move))))
                  (send! again "текст 1\n")
                  (is (= :text (:mode (reply input))))
                  (swap! clock + 349000000)
                  (send! again "иди вниз\n")
                  (is (= "reply v=1 error code=bot-cooldown" (.readLine input)))
                  (swap! clock + 1000000)
                  (send! again "иди вниз\n")
                  (is (.startsWith (.readLine input) "reply v=1 ok move ")))))))))))

(deftest tcp-bot-action-and-build-delays-reset-with-match
  (let [clock (atom 1000000000)]
    (with-redefs [world/world (ref {:players {} :objects {}})
                  world/now-ns (fn [] @clock)]
      (with-server
        (fn [port]
          (with-open [bot (local-client port)]
            (let [input (reader bot)
                  ask #(request bot input %)
                  craft {:type :craft :tool :axe}
                  build {:type :build :building-type :fence :position [11 10]}
                  move {:type :move :direction :down}]
              (is (= :ok (:status (ask {:type :register :player-id 2 :name "Bot" :client-kind :prolog}))))
              (dosync (alter world/world update-in [:players 2] assoc :x 10 :y 10))
              (world/change-player-items! 2 {:wood 30 :stone 30})
              (is (= :ok (:status (ask craft))))
              (swap! clock + 699000000)
              (is (= :bot-cooldown (:code (ask build))))
              (swap! clock + 1000000)
              (is (= :ok (:status (ask build))))
              (swap! clock + 1999000000)
              (is (= :bot-cooldown (:code (ask move))))
              (is (= :bot-cooldown (:code (ask (assoc craft :tool :pickaxe)))))
              (swap! clock + 1000000)
              (is (= :ok (:status (ask move))))
              (dosync (alter world/world assoc :match {:phase :finished :scores {:blue 100 :red 0} :winner :blue}))
              (is (= :match-finished (:code (ask move))))
              (is (= :ok (:status (ask {:type :restart-match :match-id 0}))))
              (is (= :stale-match (:code (ask (assoc move :match-id 0)))))
              (is (= :ok (:status (ask (assoc move :match-id 1)))))
              (is (= :bot-cooldown (:code (ask (assoc move :match-id 1))))))))))))


(deftest tcp-regional-wall-is-an-obstacle-in-both-protocols
  (let [objects (layout/generate-objects 592321)
        [wall approach direction]
        (first (for [[[x y :as wall] kind] (sort-by key objects)
                     :when (= kind :terrain-blocked)
                     [direction [dx dy]] [[:right [1 0]] [:left [-1 0]] [:down [0 1]] [:up [0 -1]]]
                     :let [approach [(- x dx) (- y dy)]]
                     :when (some #{approach} (layout/neighbors wall))
                     :when (not (objects approach))]
                 [wall approach direction]))
        russian {:right "вправо" :left "влево" :down "вниз" :up "вверх"}]
    (is (some? wall))
    (with-redefs [world/world (ref {:players {} :objects objects})]
      (with-server
        (fn [port]
          (with-open [socket (local-client port)]
            (let [input (reader socket)
                  ask #(request socket input %)]
              (is (= :ok (:status (ask {:type :register :player-id 1 :name "Explorer"}))))
              (dosync (alter world/world update-in [:players 1] assoc
                             :x (first approach) :y (second approach)))
              (is (= :terrain-blocked (get-in (ask {:type :state}) [:world :objects wall])))
              (is (= :object-blocked (:code (ask {:type :move :direction direction}))))
              (is (= :object-blocked (:code (ask {:type :build-check :building-type :fence :position wall}))))
              (send! socket "текст 1\n")
              (is (= :text (:mode (reply input))))
              (send! socket (str "иди " (russian direction) "\n"))
              (is (= "reply v=1 error code=object-blocked" (.readLine input)))
              (is (= approach ((juxt :x :y) (get-in @world/world [:players 1])))))))))))


(deftest tcp-player-crosses-a-bridge-but-cannot-enter-open-water
  (let [terrain (landscape/generate 592321)
        objects (layout/generate-objects 592321)
        [[_ y] {:keys [west east]}] (first (filter #(= 25 (second (key %))) (:bridges terrain)))
        [water [x row] direction]
        (first (for [[wx wy :as cell] (sort (keys (:water-blocks terrain)))
                     [direction [dx dy]] [[:right [1 0]] [:left [-1 0]] [:down [0 1]] [:up [0 -1]]]
                     :let [adjacent [(- wx dx) (- wy dy)]]
                     :when (and (some #{adjacent} (layout/neighbors cell)) (not (objects adjacent)))]
                 [cell adjacent direction]))]
    (with-redefs [world/world (ref {:players {} :objects objects})]
      (with-server
        (fn [port]
          (with-open [socket (local-client port)]
            (let [input (reader socket)
                  ask #(request socket input %)]
              (is (= :ok (:status (ask {:type :register :player-id 1 :name "Explorer"}))))
              (dosync (alter world/world update-in [:players 1] assoc :x west :y y))
              (is (= :protected-area (:code (ask {:type :build-check :building-type :fence
                                                   :position [(inc west) y]}))))
              (dotimes [_ (- east west)]
                (is (= :ok (:status (ask {:type :move :direction :right})))))
              (is (= [east y] ((juxt :x :y) (get-in (ask {:type :state}) [:world :players 1]))))
              (dosync (alter world/world update-in [:players 1] assoc :x x :y row))
              (is (= :water (get-in (ask {:type :state}) [:world :objects water])))
              (is (= :object-blocked (:code (ask {:type :move :direction direction})))))))))))


(deftest tcp-town-gate-streets-and-neutral-multicell-collisions
  (let [objects (layout/generate-objects 592321)]
    (with-redefs [world/world (ref {:players {} :objects objects})]
      (with-server
        (fn [port]
          (with-open [socket (local-client port)]
            (let [input (reader socket)
                  ask #(request socket input %)]
              (is (= :ok (:status (ask {:type :register :player-id 1 :name "Traveler"}))))
              (dosync (alter world/world update-in [:players 1] assoc :x 76 :y 23))
              (doseq [direction (concat (repeat 12 :up) (repeat 6 :right))]
                (is (= :ok (:status (ask {:type :move :direction direction})))))
              (let [state (:world (ask {:type :state}))]
                (is (= design/square ((juxt :x :y) (get-in state [:players 1]))))
                (is (= :terrain-blocked (get-in state [:objects [83 11]])))
                (is (= {:blue 0 :red 0} (get-in state [:match :scores]))))
              (is (= :object-blocked (:code (ask {:type :move :direction :right}))))
              (is (= :protected-area (:code (ask {:type :build-check :building-type :fence
                                                   :position [81 11]}))))
              (send! socket "текст 1\n")
              (is (= :text (:mode (reply input))))
              (send! socket "иди вправо\n")
              (is (= "reply v=1 error code=object-blocked" (.readLine input))))))))))
