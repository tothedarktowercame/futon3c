(ns futon3c.arxana.batch-read
  "Staged bounded acquisition. Cache misses/revalidations are coalesced within
  each known input group; no speculative reads or unbounded response acceptance."
  (:require [futon3c.arxana.queries :as q]
            [futon3c.arxana.read-cache :as cache]
            [futon3c.arxana.store :as store]))
(def ^:dynamic *receipts* nil)
(defn fetch! [f s options]
  (let [r (f s options)]
    (when *receipts* (swap! *receipts* conj {:query (assoc options :query/type (cond (= f q/records-by-type) :records-by-type
                                                                      (= f q/records-by-ids) :records-by-ids
                                                                      (= f q/attestations-by-subjects) :attestations-by-subjects
                                                                      :else :role-reverse-many)) :response (select-keys r [:status :watermark :truncated?])})) r))
(defn checked [r]
  (when (or (:error r) (not= :ok (:status r)) (:truncated? r))
    (throw (ex-info "batch read incomplete" {:reason (if (:truncated? r) :truncated (or (:status r) :query-error)) :response r}))) r)
(defn- batch-results [r requested]
  (checked r)
  (when-not (and (vector? (:results r)) (= (count requested) (count (:results r))) (= (set requested) (set (map #(or (:id %) (:record-id %)) (:results r)))))
    (throw (ex-info "incomplete batch membership" {:reason :invalid-response :response r})))
  (:results r))

(defn batch-store? [s]
  (and (satisfies? store/ArxanaGraphStore s)
       (not (instance? futon3c.arxana.store.MockStore s))))

(defn current-records
  "Fetch required records at the current view, in first-request order.
  An index hit must resolve even for an old revision."
  [s ids]
  (let [ids (distinct ids)]
    (if (batch-store? s)
      (into []
            (mapcat
             (fn [chunk]
               (let [r (fetch! q/records-by-ids s {:record-ids chunk})
                     rows (batch-results r chunk)
                     by-id (into {} (map (juxt :record-id identity)) rows)]
                 (mapv (fn [id]
                         (let [row (get by-id id)
                               record (:record row)]
                           (when-not (and (false? (:truncated? r)) (= :ok (:status row))
                                          (not (:error row)) (not (:truncated? row))
                                          (= id (:id record)))
                             (throw (ex-info "required record unavailable"
                                             {:reason :record-unavailable :id id})))
                           record))
                       chunk))))
            (mapv vec (partition-all 1000 ids)))
      (mapv (fn [id]
              (let [{:keys [ok error]} (store/get-entity s id)]
                (when (or error (not= id (:id ok)))
                  (throw (ex-info "required record unavailable"
                                  {:reason :record-unavailable :id id})))
                ok))
            ids))))

(defn current-sets
  "Read complete current index sets in requested order. A full first page
  with a larger total is returned explicitly for the caller to paginate."
  [s query ids]
  (let [att? (= :attestations (:query/type query))
        ids-key (if att? :attestation-ids :edge-ids)
        input-key (if att? :subject-ids :endpoint-ids)
        fetch (if att? q/attestations-by-subjects q/role-reverse-many)]
    (into []
          (mapcat
           (fn [chunk]
             (let [r (fetch! fetch s (assoc (dissoc query :query/type) input-key chunk :limit 200))
                   rows (batch-results r chunk)
                   by-id (into {} (map (juxt :id identity)) rows)]
               (mapv (fn [id]
                       (let [row (get by-id id)
                             members (ids-key row)
                             total (:total row)]
                         (when-not (and (integer? (:watermark r)) (= :ok (:status row))
                                        (not (:error row)) (nat-int? total)
                                        (vector? members) (every? string? members)
                                        (= (min total 200) (count members) (count (distinct members)))
                                        (= (:truncated? row) (> total 200)))
                           (throw (ex-info "incomplete index set"
                                           {:reason :invalid-response :id id})))
                         (assoc row :watermark (:watermark r))))
                     chunk))))
          (mapv vec (partition-all 1000 (distinct ids))))))

(defn records [s ids at optional?]
  (vec (mapcat
        (fn [chunk]
          (let [loaded (delay (into {} (map (juxt :record-id identity)
                                          (batch-results (fetch! q/records-by-ids s {:record-ids chunk :valid-time at}) chunk))))]
            (keep (fn [id]
                    (let [r (cache/record-query! s {:query/type :record-by-id :record-id id :valid-time at}
                                                 (fn [_] {:ok (get @loaded id)})) b (:ok r)]
                      (cond (= :ok (:status b)) (:record b)
                            (and optional? (= :missing (:status b))) nil
                            :else (throw (ex-info "record unavailable" {:reason :record-unavailable :response r}))))) chunk)))
        (mapv vec (partition-all 1000 (distinct ids))))))
(defn sets
  "QUERY is a single-set template; ids are subject or endpoint ids. All cold
  sets share a full batch, all warm sets share a limit-1 probe batch."
  [s query ids]
  (vec (mapcat
        (fn [chunk]
          (let [att? (= :attestations (:query/type query))
                key (if att? :subject-clusion-id :endpoint-id)
                batches (atom {})
                fetch (fn [request]
                        (let [limit (:limit request)
                              loaded (or (get @batches limit)
                                         (let [opts (-> query (dissoc :query/type key)
                                                        (assoc :limit limit (if att? :subject-ids :endpoint-ids) chunk))
                                               r (fetch! (if att? q/attestations-by-subjects q/role-reverse-many) s opts)
                                               rs (into {} (map (fn [v] [(:id v) (assoc v :watermark (:watermark r))])
                                                                (batch-results r chunk)))]
                                           (swap! batches assoc limit rs) rs))]
                          {:ok (get loaded (get request key))}))]
            (mapv (fn [id] (let [r (:ok (cache/set-query! s (assoc query key id) fetch))]
                            (checked r))) chunk)))
        (mapv vec (partition-all 1000 (distinct ids))))))
(defn reverse-records [s type role ids at]
  (let [rs (sets s {:query/type :role-reverse :edge-type type :endpoint-role role :limit 200} ids)]
    (records s (mapcat :edge-ids rs) at true)))
(defn evidence [s subjects at]
  (let [rs (sets s {:query/type :attestations :limit 200} subjects)]
    (records s (mapcat :attestation-ids rs) at true)))
