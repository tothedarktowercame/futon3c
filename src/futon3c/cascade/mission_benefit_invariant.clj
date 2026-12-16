(ns futon3c.cascade.mission-benefit-invariant
  "JVM-owned invariant: every open work item reaches a capability of a
  population, directly or through one positive `enlarges` edge.

  The domain rule remains in `store-links/item-paths`.  This namespace turns
  its result into one content-addressed certificate for presentation layers;
  Hazel and Cascade Live must consume the certificate rather than repeat the
  reachability rule."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [futon3c.cascade.store-links :as store-links])
  (:import (java.security MessageDigest)
           (java.time Instant)))

(def default-relation-path
  "/home/joe/storage/cascade-live/work-grammar/relation.json")

(defn- sha256 [value]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (pr-str value) "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn relation-item-ids
  "Read the item population used by Cascade Live from relation.json data."
  [relation]
  (->> (:edges relation)
       (keep (fn [edge]
               (let [id (first edge)]
                 (when (and (string? id) (str/starts-with? id "item:"))
                   (subs id 5)))))
       distinct sort vec))

(defn certificate
  "Pure certificate producer. GRAPH is a complete store-links graph and
  ITEM-IDS is the declared open-item population.  A non-:ok graph produces a
  typed refusal, never an empty or partial success."
  [graph item-ids source]
  (if (not= :ok (:status graph))
    {:certificate/type :futon/invariant
     :certificate/version 1
     :invariant/id :missions-reach-benefits
     :invariant/status :refused
     :invariant/reason :cascade-graph-unavailable
     :source source
     :source/status (:status graph)}
    (let [paths (store-links/item-paths graph)
          classify (fn [item]
                     (let [path (get paths (str/lower-case item))
                           vias (:via path)]
                       (cond
                         (some #(= :builds (:via %)) vias) :direct
                         (seq (:benefits path)) :through-one-hop
                         :else :unreached)))
          rows (mapv (fn [item]
                       (let [path (get paths (str/lower-case item))
                             result (classify item)]
                         (cond-> {:item/id item
                                  :result result
                                  :benefits (vec (:benefits path))
                                  :absence (if (seq (:capability-without-population path))
                                             {:reason :capability-without-population
                                              :capabilities (:capability-without-population path)}
                                             {:reason :no-builds-link})}
                           (not= :unreached result)
                           (assoc :path/edges (vec (sort-by pr-str (:via path)))))))
                     (sort (distinct item-ids)))
          frequencies (frequencies (map :result rows))
          total (count rows)
          direct (get frequencies :direct 0)
          through (get frequencies :through-one-hop 0)
          reached (+ direct through)
          unreached (- total reached)
          status (cond
                   (zero? total) :unknown
                   (= total reached) :satisfied
                   (pos? reached) :partial
                   :else :unsatisfied)
          body {:certificate/type :futon/invariant
                :certificate/version 1
                :invariant/id :missions-reach-benefits
                :invariant/owner :futon
                :invariant/status status
                :invariant/definition :capability-of-a-population
                :invariant/path-rule :builds-or-one-positive-enlarges-hop
                :source source
                :counts {:total total :direct direct
                         :through-one-hop through :reached reached
                         :unreached unreached}
                :reached-items (->> rows
                                    (remove #(= :unreached (:result %)))
                                    (mapv #(-> %
                                               (dissoc :absence)
                                               (assoc :source source))))
                :counterexamples (filterv #(= :unreached (:result %)) rows)}]
      (assoc body :certificate/id (sha256 body)))))

(defn produce
  "Read the live cascade graph and current relation item population."
  ([] (produce default-relation-path store-links/http-ask))
  ([relation-path ask]
   (let [relation (json/parse-string (slurp relation-path) true)
         graph (store-links/read-graph ask)]
     (certificate graph (relation-item-ids relation)
                  {:relation/path relation-path
                   :evaluated-at (str (Instant/now))
                   :cascade/counts (:counts graph)}))))

(defonce ^:private !cache (atom nil))

(defn reset-cache! [] (reset! !cache nil))

(defn cached-produce
  "The serving-JVM producer. Reuse a complete evaluation for at most five
  minutes, matching Cascade Live's refresh cadence. The cache holds the
  certificate, never a second implementation of its rule."
  ([] (cached-produce 300000))
  ([max-age-ms]
   (let [{:keys [at value]} @!cache
         now (System/currentTimeMillis)]
     (if (and at value (< (- now at) max-age-ms))
       value
       (let [fresh (produce)]
         (reset! !cache {:at now :value fresh})
         fresh)))))

(defn -main [& _]
  (println (json/generate-string (produce))))
