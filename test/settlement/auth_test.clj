(ns settlement.auth-test
  (:require [clojure.test :refer [deftest is]]
            [settlement.auth :as auth]
            [settlement.landscape :as landscape]
            [settlement.layout :as layout]
            [settlement.world :as world]))

(deftest credentials-and-world-survive-a-disconnect
  (with-redefs [auth/state (ref (auth/new-state))
                world/world (ref {:players {} :objects world/initial-objects})]
    (let [human (Object.)
          bot (Object.)
          next-connection (Object.)
          registration (auth/register! human 1 "Human" nil)
          {:keys [token server-instance]} registration]
      (is (= :ok (:status registration)))
      (is (re-matches #"[A-Za-z0-9_-]{43}" token))
      (is (= 32 (alength ^bytes (get-in @auth/state [:credentials 1]))))
      (is (= 1 (auth/owner human)))
      (is (= :already-authenticated (:code (auth/register! human 3 "Other" nil))))
      (is (= :invalid-registration (:code (auth/register! bot 2 "Bot" :unknown))))
      (is (= :ok (:status (auth/register! bot 2 "Bot" :prolog))))
      (let [players (:players (world/get-world))]
        (is (= [:blue :red] (mapv #(get-in players [% :team]) [1 2])))
        (is (= [layout/spawn-position landscape/red-spawn]
               (mapv (fn [id] ((juxt :x :y) (players id))) [1 2]))))
      (is (= :already-connected (:code (auth/login! next-connection 1 token server-instance))))
      (is (world/move-player 1 :right))
      (let [snapshot (world/get-world)]
        (auth/disconnect! human)
        (is (nil? (auth/owner human)))
        (is (= :stale-server (:code (auth/login! next-connection 1 token "old-instance"))))
        (is (= :invalid-credentials (:code (auth/login! next-connection 1 "wrong-token" server-instance))))
        (is (= :invalid-credentials (:code (auth/login! next-connection 2 token server-instance))))
        (is (= {:status :ok} (auth/login! next-connection 1 token server-instance)))
        (is (= 1 (auth/owner next-connection)))
        (is (= snapshot (world/get-world)))))))
