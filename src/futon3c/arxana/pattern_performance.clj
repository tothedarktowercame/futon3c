(ns futon3c.arxana.pattern-performance
  "Read-only projection of 猴's immutable pattern feedback records.

   Revision 2 records carry the selected pattern id, rank, and score directly.
   Revision 1 remains readable by resolving its :pattern external reference;
   absent historical scores stay nil rather than being reconstructed."
  (:require [futon3c.arxana.queries :as queries]))

(def feedback-revisions [[:pattern/feedback 1] [:pattern/feedback 2]])

(def ^:private valid-time-format
  (.withZone (java.time.format.DateTimeFormatter/ofPattern
              "yyyy-MM-dd'T'HH:mm:ss.SSSX")
             java.time.ZoneOffset/UTC))

(defn- endpoint-id [record role kind]
  (some #(when (= role (:role %)) (get-in % [:target kind]))
        (:endpoints record)))

(defn- pattern-id [record references]
  (or (get-in record [:asserted-content :pattern-id])
      (some-> (endpoint-id record :pattern :ref/id) references :store/id str)))

(defn ruling
  "Project one feedback clusion. REFERENCES maps external-reference ids to records."
  [references record]
  (let [content (:asserted-content record)
        text-rejection? (and (= "rejected" (:outcome content))
                             (= "text" (:rejection-kind content)))]
    {:feedback-id (:id record)
     :revision (second (:type-revision record))
     :pattern-id (pattern-id record references)
     :outcome (if text-rejection? "rejected-text" (:outcome content))
     :text (:text content)
     :shown-source (:shown-source content)
     :shown-rank (:shown-rank content)
     :shown-score (:shown-score content)
     :at (:at content)
     :turn-ref (endpoint-id record :turn :ref/id)
     :focus-id (endpoint-id record :focus :clusion/id)}))

(defn- average [xs]
  (when (seq xs) (/ (reduce + 0.0 xs) (count xs))))

(defn- summarize [pattern rulings]
  (let [counts (frequencies (map :outcome rulings))
        ruled (count rulings)
        rejected (long (get counts "rejected" 0))
        scores (keep :shown-score rulings)]
    {:id pattern
     :ruled ruled
     :applied (long (get counts "applied" 0))
     :adapted (long (get counts "adapted" 0))
     :rejected rejected
     :rejected-text (long (get counts "rejected-text" 0))
     :obvious (long (get counts "obvious" 0))
     :unknown-score (- ruled (count scores))
     :avg-score (average scores)
     :mismatch (/ (inc rejected) (+ ruled 2.0))
     :rulings (vec (sort-by (juxt #(or (:at %) "") :feedback-id)
                             #(compare %2 %1) rulings))}))

(defn aggregate
  "Aggregate feedback records without hiding unresolved legacy references."
  [records references]
  (let [rulings (map #(ruling references %) records)
        known (remove #(nil? (:pattern-id %)) rulings)
        unresolved (- (count rulings) (count known))]
    {:status :ok
     :feedback-count (count rulings)
     :unresolved-count unresolved
     :patterns (->> known
                    (group-by :pattern-id)
                    (map (fn [[pattern rs]] (summarize pattern rs)))
                    (sort-by (juxt (comp - :mismatch) (comp - :ruled) :id))
                    vec)}))

(defn- all-records-by-type [store type-revision valid-time]
  (loop [after nil records []]
    (let [page (queries/records-by-type
                store (cond-> {:type-revision type-revision
                               :valid-time valid-time :limit 200}
                        after (assoc :after after)))]
      (when-not (= :ok (:status page))
        (throw (ex-info "pattern feedback query failed"
                        {:reason :feedback-query-failed :response page})))
      (let [records (into records (:records page))]
        (if (:truncated? page)
          (if-let [next-after (:next-after page)]
            (recur next-after records)
            (throw (ex-info "truncated feedback query lacked cursor"
                            {:reason :feedback-query-incomplete})))
          records)))))

(defn- reference-records [store records valid-time]
  (let [ids (->> records
                 (filter #(= 1 (second (:type-revision %))))
                 (keep #(endpoint-id % :pattern :ref/id))
                 distinct vec)]
    (into {}
          (keep (fn [{:keys [status record]}]
                  (when (= :ok status) [(:id record) record])))
          (mapcat (fn [batch]
                    (let [response (queries/records-by-ids
                                    store {:record-ids (vec batch)
                                           :valid-time valid-time})]
                      (when-not (= :ok (:status response))
                        (throw (ex-info "pattern reference query failed"
                                        {:reason :reference-query-failed
                                         :response response})))
                      (:results response)))
                  (partition-all 200 ids)))))

(defn read-performance [store]
  (let [valid-time (.format valid-time-format (java.time.Instant/now))
        records (mapcat #(all-records-by-type store % valid-time)
                        feedback-revisions)
        references (reference-records store records valid-time)]
    (assoc (aggregate records references) :valid-time valid-time)))
