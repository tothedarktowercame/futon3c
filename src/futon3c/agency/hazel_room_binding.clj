(ns futon3c.agency.hazel-room-binding
  "Resolve a clocked excursion to its explicitly assigned Hazel room in substrate-2."
  (:require [cheshire.core :as json]
            [clj-http.client :as http]
            [clojure.string :as str]))

(def ^:private substrate-url
  (or (System/getenv "FUTON_SUBSTRATE_URL")
      (System/getenv "FUTON1B_URL")
      "http://localhost:7073"))

(def ^:private cache-ms 60000)
(defonce ^:private !bindings (atom nil))

(defn binding-index
  "Build excursion-id -> unique room binding. Ambiguous duplicate excursion ids
   are omitted rather than choosing a room without repository evidence."
  [hyperedges]
  (->> hyperedges
       (keep (fn [edge]
               (let [props (get edge "hx/props")
                     source (get props "excursion/source-endpoint")
                     room (get props "hazel-room/path")
                     [_ id] (re-matches #".+/excursion/(.+)" (str source))]
                 (when (and (seq id) (seq room))
                   [id {:path room
                        :room-endpoint (get props "hazel-room/target-endpoint")
                        ;; A spatial address is authoritative only after the room
                        ;; has flowed through Cascade Live's registry model.  The
                        ;; excursion assignment alone may not mint one.
                        :futon-address (when (= "cascade-live-registry"
                                                (get props "hazel-room/address-source"))
                                         (get props "hazel-room/futon-address"))
                        :address-source (get props "hazel-room/address-source")
                        :excursion-endpoint source
                        :source :substrate-2}]))))
       (group-by first)
       (keep (fn [[id rows]]
               (let [bindings (distinct (map second rows))]
                 (when (= 1 (count bindings)) [id (first bindings)]))))
       (into {})))

(defn- fetch-bindings []
  (let [response (http/get (str substrate-url "/api/alpha/hyperedges")
                           {:query-params {:type "code/v05/excursion→hazel-room"
                                           :limit 1000 :include-total false
                                           :fields "hx/props"}
                            :headers {"Accept" "application/json"}
                            :throw-exceptions false
                            :socket-timeout 800 :connection-timeout 300})]
    (when (= 200 (:status response))
      (binding-index (get (json/parse-string (:body response)) "hyperedges")))))

(defn- current-bindings []
  (let [now (System/currentTimeMillis)
        cached @!bindings]
    (if (and cached (< (- now (:at cached)) cache-ms))
      (:value cached)
      (let [value (or (try (fetch-bindings) (catch Exception _ nil)) {})]
        (reset! !bindings {:at now :value value})
        value))))

(defn room-for-clock
  "Return the explicit Hazel-room binding for CLOCK, never a spatial guess."
  [clock]
  (if-let [path (:hazel-room-id clock)]
    {:path path :source :direct-hazel-clock}
    (when-let [excursion (:excursion-id clock)]
      (get (current-bindings) (str/replace excursion #"^E-" "")))))

(defn clear-cache! [] (reset! !bindings nil))
