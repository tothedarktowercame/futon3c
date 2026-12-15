(ns futon3c.transport.ws.tt-mirror
  "Authenticated, non-persistent routing for tt-mirror WebSocket frames.

   This relay is deliberately outside social dispatch and evidence capture.
   It preserves typed framing, room authentication, role separation and
   bounded payloads; it does not provide end-to-end confidentiality from the
   Agency process itself."
  (:require [cheshire.core :as json]
            [clojure.string :as str])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]))

(def ^:const max-payload-chars (* 2 1024 1024))
(def ^:private roles #{:host-snapshot :host-input :terminal})
(def ^:private room-pattern #"[A-Za-z0-9._:-]{1,128}")
(def ^:private client-pattern #"[0-9a-fA-F]{32}")
(def ^:private token-pattern #"[0-9a-fA-F]{32,128}")

(defn- error [code message]
  {:error/component :transport :error/code code :error/message message})

(defn- secret-equal? [a b]
  (and (string? a) (string? b)
       (MessageDigest/isEqual (.getBytes ^String a StandardCharsets/UTF_8)
                              (.getBytes ^String b StandardCharsets/UTF_8))))

(defn- send-peer! [send-fn target event client-id]
  (when target
    (send-fn target
             (json/generate-string
              {"type" "tt_mirror_peer"
               "event" (name event)
               "client_id" client-id}))))

(defn make-relay
  "Return an isolated tt-mirror relay using SEND-FN and CLOSE-FN.

   Rooms retain the authentication token only in process memory and disappear
   when their last member leaves. SEND-FN receives [channel json-string]."
  [send-fn _close-fn]
  (let [rooms (atom {})]
    {:rooms rooms

     :join!
     (fn join! [ch {:keys [mirror/room mirror/token mirror/role
                            mirror/client-id]}]
       (let [role (keyword role)
             invalid (cond
                       (not (and (string? room)
                                 (re-matches room-pattern room)))
                       (error :invalid-mirror-join "Invalid tt-mirror room")

                       (not (and (string? token)
                                 (re-matches token-pattern token)))
                       (error :invalid-mirror-join "Invalid tt-mirror token")

                       (not (contains? roles role))
                       (error :invalid-mirror-join "Invalid tt-mirror role")

                       (and (= role :terminal)
                            (not (and (string? client-id)
                                      (re-matches client-pattern client-id))))
                       (error :invalid-mirror-join
                              "Terminal tt-mirror join needs a 32-hex client_id")

                       (and (not= role :terminal) (some? client-id))
                       (error :invalid-mirror-join
                              "Host tt-mirror roles do not take client_id"))]
         (if invalid
           invalid
           (locking rooms
             (let [existing (get @rooms room)
                   wrong-token? (and existing
                                     (not (secret-equal? token (:token existing))))
                   occupied (case role
                              :terminal (get-in existing [:terminals
                                                          (str/lower-case client-id)])
                              (get existing role))]
               (cond
                 wrong-token?
                 (error :mirror-auth-failed "tt-mirror room authentication failed")

                 (and occupied (not (identical? occupied ch)))
                 (error :mirror-role-occupied "tt-mirror role is already occupied")

                 :else
                 (let [client-id (some-> client-id str/lower-case)
                       room-state (or existing {:token token :terminals {}})
                       room-state (if (= role :terminal)
                                    (assoc-in room-state [:terminals client-id] ch)
                                    (assoc room-state role ch))]
                   (swap! rooms assoc room room-state)
                   (if (= role :terminal)
                     (doseq [target [(:host-snapshot room-state)
                                     (:host-input room-state)]]
                       (send-peer! send-fn target :joined client-id))
                     (doseq [existing-client (keys (:terminals room-state))]
                       (send-peer! send-fn ch :joined existing-client)))
                   {:mirror/room room :mirror/role role
                    :mirror/client-id client-id})))))))

     :route!
     (fn route! [ch membership {:keys [mirror/channel mirror/payload
                                        mirror/encoding
                                        mirror/to]}]
       (let [{:keys [mirror/room mirror/role mirror/client-id]} membership
             channel (keyword channel)
             room-state (get @rooms room)
             invalid (cond
                       (not (string? payload))
                       (error :invalid-mirror-data "tt-mirror payload must be a string")

                       (> (count payload) max-payload-chars)
                       (error :mirror-payload-too-large "tt-mirror payload exceeds 2 MiB")

                       (and to (not (and (string? to)
                                         (re-matches client-pattern to))))
                       (error :invalid-mirror-data "Invalid tt-mirror target client")

                       (nil? room-state)
                       (error :mirror-room-closed "tt-mirror room is closed"))]
         (if invalid
           invalid
           (let [targets (cond
                           (and (= role :host-snapshot) (= channel :snapshot))
                           (if to
                             (keep identity [(get-in room-state
                                                     [:terminals (str/lower-case to)])])
                             (vals (:terminals room-state)))

                           (and (= role :terminal) (= channel :snapshot-control))
                           (keep identity [(:host-snapshot room-state)])

                           (and (= role :terminal) (= channel :input))
                           (keep identity [(:host-input room-state)])

                           :else ::forbidden)]
             (if (= targets ::forbidden)
               (error :mirror-route-forbidden
                      "tt-mirror role cannot send on that channel")
               (let [frame (json/generate-string
                            (cond-> {"type" "tt_mirror_data"
                                     "channel" (name channel)
                                     "payload" payload}
                              encoding (assoc "encoding" encoding)
                              client-id (assoc "from" client-id)))]
                 (doseq [target targets]
                   (when-not (identical? target ch)
                     (send-fn target frame)))
                 {:mirror/delivered (count targets)}))))))

     :leave!
     (fn leave! [ch membership]
       (when-let [{:keys [mirror/room mirror/role mirror/client-id]} membership]
         (locking rooms
           (when-let [state (get @rooms room)]
             (let [next-state
                   (if (= role :terminal)
                     (if (identical? ch (get-in state [:terminals client-id]))
                       (update state :terminals dissoc client-id)
                       state)
                     (if (identical? ch (get state role))
                       (dissoc state role)
                       state))]
               (if (and (empty? (:terminals next-state))
                        (nil? (:host-snapshot next-state))
                        (nil? (:host-input next-state)))
                 (swap! rooms dissoc room)
                 (swap! rooms assoc room next-state))
               (when (= role :terminal)
                 (doseq [target [(:host-snapshot next-state)
                                 (:host-input next-state)]]
                   (send-peer! send-fn target :left client-id))))))))}))
