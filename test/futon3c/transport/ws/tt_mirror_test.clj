(ns futon3c.transport.ws.tt-mirror-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.transport.ws :as ws]
            [futon3c.transport.ws.tt-mirror :as relay]))

(def token "0123456789abcdef0123456789abcdef")
(def client "11111111111111111111111111111111")

(defn- join [role & [client-id token-value]]
  (cond-> {:mirror/room "private-test"
           :mirror/token (or token-value token)
           :mirror/role role}
    client-id (assoc :mirror/client-id client-id)))

(deftest relay-authenticates-roles-and-routes-only-allowed-directions
  (let [sent (atom [])
        closed (atom [])
        r (relay/make-relay
           (fn [ch frame] (swap! sent conj [ch (json/parse-string frame true)]))
           #(swap! closed conj %))]
    (is (= :host-snapshot (:mirror/role ((:join! r) :snap (join "host-snapshot")))))
    (is (= :host-input (:mirror/role ((:join! r) :input (join "host-input")))))
    (is (= :terminal (:mirror/role ((:join! r) :term (join "terminal" client)))))
    (is (= #{[:snap "joined" client] [:input "joined" client]}
           (->> @sent
                (map (fn [[ch frame]] [ch (:event frame) (:client_id frame)]))
                (filter second)
                set)))

    ((:route! r) :snap (join :host-snapshot)
     {:mirror/channel "snapshot" :mirror/payload "(:seq 1)"})
    (is (= [:term "snapshot" "(:seq 1)"]
           (let [[ch frame] (last @sent)] [ch (:channel frame) (:payload frame)])))

    ((:route! r) :term (assoc (join :terminal client) :mirror/client-id client)
     {:mirror/channel "snapshot-control" :mirror/payload "(:got 1)"})
    (is (= [:snap "snapshot-control" client]
           (let [[ch frame] (last @sent)] [ch (:channel frame) (:from frame)])))

    ((:route! r) :term (assoc (join :terminal client) :mirror/client-id client)
     {:mirror/channel "input" :mirror/payload "KEY 1 61\n"})
    (is (= [:input "input" "KEY 1 61\n"]
           (let [[ch frame] (last @sent)] [ch (:channel frame) (:payload frame)])))

    (is (= :mirror-route-forbidden
           (:error/code
            ((:route! r) :input (join :host-input)
             {:mirror/channel "snapshot" :mirror/payload "no"}))))))

(deftest relay-rejects-wrong-token-duplicate-host-and-oversize-payload
  (let [r (relay/make-relay (fn [& _]) (fn [& _]))]
    (is (nil? (:error/code ((:join! r) :snap (join "host-snapshot")))))
    (is (= :mirror-auth-failed
           (:error/code ((:join! r) :wrong
                         (join "host-input" nil
                               "ffffffffffffffffffffffffffffffff")))))
    (is (= :mirror-role-occupied
           (:error/code ((:join! r) :duplicate (join "host-snapshot")))))
    (is (= :mirror-payload-too-large
           (:error/code
            ((:route! r) :snap (join :host-snapshot)
             {:mirror/channel "snapshot"
              :mirror/payload (apply str (repeat (inc relay/max-payload-chars)
                                                  "x"))}))))))

(deftest relay-close-removes-membership-and-last-member-removes-room
  (let [r (relay/make-relay (fn [& _]) (fn [& _]))
        membership ((:join! r) :snap (join "host-snapshot"))]
    (is (contains? @(:rooms r) "private-test"))
    ((:leave! r) :snap membership)
    (is (empty? @(:rooms r)))))

(deftest websocket-requires-join-before-data-and-closes-wrong-token
  (let [sent (atom [])
        closed (atom [])
        callbacks (ws/make-ws-callbacks
                   {:send-fn (fn [ch frame]
                               (swap! sent conj [ch (json/parse-string frame true)]))
                    :close-fn #(swap! closed conj %)})
        open (:on-open callbacks)
        receive (:on-receive callbacks)]
    (open :unjoined {:request-uri "/agency/ws"})
    (receive :unjoined (json/generate-string
                        {"type" "tt_mirror_data"
                         "channel" "input" "payload" "KEY 1 61\n"}))
    (is (= "not-ready" (get-in @sent [(dec (count @sent)) 1 :code])))

    (open :host {:request-uri "/agency/ws"})
    (receive :host (json/generate-string
                    {"type" "tt_mirror_join" "room" "integration"
                     "token" token "role" "host-snapshot"}))
    (is (= "tt_mirror_joined" (get-in @sent [(dec (count @sent)) 1 :type])))
    (receive :host (json/generate-string
                    {"type" "message" "msg_id" "escape"
                     "to" "claude-1" "payload" "must not dispatch"}))
    (is (= "mirror-frame-only" (get-in @sent [(dec (count @sent)) 1 :code])))

    (open :wrong {:request-uri "/agency/ws"})
    (receive :wrong (json/generate-string
                     {"type" "tt_mirror_join" "room" "integration"
                      "token" "ffffffffffffffffffffffffffffffff"
                      "role" "host-input"}))
    (is (= "mirror-auth-failed" (get-in @sent [(dec (count @sent)) 1 :code])))
    (is (= [:wrong] @closed))))
