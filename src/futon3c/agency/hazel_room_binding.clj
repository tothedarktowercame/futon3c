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

(defn registry-binding-index [hyperedges]
  (->> hyperedges
       (keep (fn [edge]
               (let [props (get edge "hx/props")
                     id (get props "work-item/id")]
                 (when (and (seq id)
                            (= "cascade-live-registry" (get props "hazel-room/address-source")))
                   [id {:room-endpoint (get props "hazel-room/target-endpoint")
                        :futon-address (get props "hazel-room/futon-address")
                        :address-source "cascade-live-registry"
                        :admission-basis (get props "cascade-live/admission-basis")
                        :source :substrate-2}]))))
       (group-by first)
       (keep (fn [[id rows]]
               (let [bindings (distinct (map second rows))]
                 (when (= 1 (count bindings)) [id (first bindings)]))))
       (into {})))

(defn- fetch-type [hx-type]
  (let [response (http/get (str substrate-url "/api/alpha/hyperedges")
                           {:query-params {:type hx-type :limit 1000 :include-total false
                                           :fields "hx/props"}
                            :headers {"Accept" "application/json"}
                            :throw-exceptions false
                            :socket-timeout 800 :connection-timeout 300})]
    (when (= 200 (:status response))
      (get (json/parse-string (:body response)) "hyperedges"))))

(defn- fetch-bindings []
  {:excursions (binding-index (or (fetch-type "code/v05/excursion→hazel-room") []))
   :work-items (registry-binding-index (or (fetch-type "cascade-live/v1/work-item→room") []))})

(defn- current-bindings []
  (let [now (System/currentTimeMillis)
        cached @!bindings]
    (if (and cached (< (- now (:at cached)) cache-ms))
      (:value cached)
      (let [value (or (try (fetch-bindings) (catch Exception _ nil))
                      {:excursions {} :work-items {}})]
        (reset! !bindings {:at now :value value})
        value))))

(defn room-for-clock
  "Return the explicit Hazel-room binding for CLOCK, never a spatial guess."
  [clock]
  (if-let [path (:hazel-room-id clock)]
    {:path path :source :direct-hazel-clock}
    (let [{:keys [excursions work-items]} (current-bindings)]
      (or (when-let [excursion (:excursion-id clock)]
            (let [binding (merge (get excursions (str/replace excursion #"^E-" ""))
                                 (get work-items excursion))]
              (when (seq binding) binding)))
          (when-let [mission (:mission-id clock)]
            (get work-items mission))))))

(defn clear-cache! [] (reset! !bindings nil))
