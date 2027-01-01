(ns futon3c.arxana.turn-mention-writer
  "Exact turn-field revisions, appended through the futon1b Arxana batch port.
  The current file census is a candidate inventory: every candidate used must also
  exist as its workplan/item clusion in that store. No item is created here."
  (:require [cheshire.core :as json]
            [futon3c.xiang.turn-record :as turn-record]
            [clojure.string :as str]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.queries :as queries]
            [futon3c.arxana.read-cache :as cache]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.turn-mentions :as mentions]
            [futon3c.arxana.item-inventory :as items]
            [futon3c.xiang.turn-store :as turns])
  (:import [java.nio.charset StandardCharsets]
           [java.net URI URLEncoder]
           [java.time Duration]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]))

(defn default-config []
  {:graph-store (http/http-store "http://localhost:7073" "arxana-service")
   :turn-store (turns/store) :pause-ms 200})

(defn- verify-item [id record result]
  (cond
    (and (= record (:ok result)) (not (:error result))) id
    (and (not (:ok result)) (= :missing (get-in result [:error :error/category]))) nil
    :else (throw (ex-info "item inventory read refused" {:item id :result result}))))

(defn- verify-individually [graph-store ids]
  (into [] (keep (fn [id]
                   (let [record (items/item-record id)]
                     (verify-item id record (store/get-entity graph-store (:id record))))))
        ids))

(defn- verify-batch [graph-store ids]
  (let [expected (mapv items/item-record ids)
        requested (mapv :id expected)
        ;; Omit valid-time for the current view, as get-entity does.
        response (queries/records-by-ids graph-store {:record-ids requested})
        rows (:results response)
        by-id (when (vector? rows) (into {} (map (juxt :record-id identity)) rows))]
    (when-not (and (= :ok (:status response)) (false? (:truncated? response))
                   (not (:error response)) (vector? rows)
                   (= (count requested) (count rows) (count by-id))
                   (every? #(contains? by-id %) requested))
      (throw (ex-info "item inventory read refused" {:result response})))
    (keep (fn [[id record]]
            (let [row (get by-id (:id record))]
              (cond
                (and (= :ok (:status row)) (not (:error row)))
                (verify-item id record {:ok (:record row)})
                (and (= :missing (:status row)) (not (:record row)) (not (:error row))) nil
                :else (throw (ex-info "item inventory read refused" {:item id :result row})))))
          (map vector ids expected))))

(defn- verify-inventory [graph-store ids]
  (if (and (satisfies? store/ArxanaGraphStore graph-store)
           (not (instance? futon3c.arxana.store.MockStore graph-store)))
    (into [] (mapcat #(verify-batch graph-store %)) (partition-all 1000 ids))
    (verify-individually graph-store ids)))

(defn inventory
  "Verify exact clusions for the current file census. Text limits the read to
  possible matches. Nil text shares a complete pass for the same store and
  census for at most one minute. Explicitly missing records are excluded;
  refused or incomplete reads fail the pass. :item-ids supplies verified IDs."
  [cfg text]
  (let [ids (if (contains? cfg :item-ids) (:item-ids cfg)
              (mapv :id (items/current-items cfg)))
        graph-store (:graph-store cfg)]
    (cond
      (contains? cfg :item-ids) (filterv #(or (nil? text) (str/includes? text %)) ids)
      (some? text) (verify-individually graph-store (filterv #(str/includes? text %) ids))
      :else (cache/verified-inventory! graph-store ids #(verify-inventory graph-store ids)))))

(defonce ^:private evidence-client
  (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofSeconds 2)) .build))

(defn evidence-text
  "GET the Evidence Landscape's exact body/text, not the quote-elided turn.
  :read-evidence is an injectable read port taking the evidence id."
  [cfg id]
  (when-not (and (string? id) (seq id))
    (throw (ex-info "missing evidence id" {:reason :invalidEvidence})))
  (let [entry (if-let [read! (:read-evidence cfg)] (read! id)
                  (let [url (str (:evidence-url cfg "http://localhost:7073")
                                 "/api/alpha/evidence/" (URLEncoder/encode id "UTF-8"))
                        request (-> (HttpRequest/newBuilder (URI/create url))
                                    (.timeout (Duration/ofSeconds 5))
                                    (.header "Accept" "application/json") .GET .build)
                        response (.send ^HttpClient evidence-client request
                                        (HttpResponse$BodyHandlers/ofString StandardCharsets/UTF_8))]
                    (when-not (= 200 (.statusCode response))
                      (throw (ex-info "evidence unavailable" {:reason :invalidEvidence})))
                    (json/parse-string (.body response) true)))
        text (get-in entry [:evidence/body :text])]
    (when-not (string? text)
      (throw (ex-info "evidence text missing" {:reason :invalidEvidence})))
    text))

(defn field-evidence
  "Source authority is EL body/text. Replies currently remain turn-file
  revisions: reply storage does not persist a linked EL reply id. Emacs emits
  segments (and sometimes unified-text), but text equality alone does not
  identify the operator turn; do not guess a reference from a text search."
  [cfg turn field]
  (try
    (let [source? (= field :source_text)
          text (if source? (evidence-text cfg (:evidence_id turn)) (get turn field))]
      (when (string? text)
        {:text text
         :reference (records/make-external-reference
                     {:ref/kind (if source? :evidence-text :file-record)
                      :store/id (if source? "futon1b/evidence" "futon3c/turns")
                      :store/endpoint (if source? (:evidence-url cfg "http://localhost:7073")
                                          (:dir (or (:turn-store cfg) (turns/store))))
                      :record/id (if source? (str (:evidence_id turn) "/body/text")
                                     (str (:id turn) "/" (name field)))
                      :schema/authority (if source? :futon1b/evidence-text :futon3c/turn-record)
                      :valid-time (or (:created_at turn) "unknown")
                      :revision/digest (digest/sha256-hex (.getBytes ^String text StandardCharsets/UTF_8))})}))
    (catch Exception _
      (binding [*out* *err*] (println "[turn-mentions] evidence unavailable" (:id turn) field))
      nil)))

(defn- quoted-mentions [text ms]
  (let [spans (turn-record/quote-spans text)]
    (mapv (fn [m]
            (let [[a b] (get-in m [:asserted-content :mention/range])]
              (if (some (fn [[start end]] (<= start a b end)) spans)
                (records/make-clusion (assoc-in (dissoc m :id) [:asserted-content :mention/role] :quoted))
                m))) ms)))

(defn plan-field [cfg turn field]
  (when-not (#{:source_text :reply_text} field)
    (throw (ex-info "unknown turn text field" {:field field})))
  (let [{:keys [text reference]} (field-evidence cfg turn field) id (:id turn)]
    (if-not (string? text)
      {:mentions [] :batches []}
      (do
        (when-not (and (string? id) (seq id))
          (throw (ex-info "turn id required" {:field field})))
        (let [sha (digest/sha256-hex (.getBytes ^String text StandardCharsets/UTF_8))
              ref reference
              ms (cond->> (mentions/turn-mentions text ref (inventory cfg text))
                   (= field :source_text) (quoted-mentions text))
              rows (when (seq ms)
                     (into [{:operation :external-reference/assert :record ref}]
                           (mapcat (fn [m]
                                     [{:operation :clusion/assert :record m}
                                      {:operation :evidence/append
                                       :record (records/make-attestation
                                                {:subject-clusion-id (:id m) :basis :exact
                                                 :standing :verified :coverage :complete
                                                 :producer "futon3c/turn-mentions"
                                                 :method {:name :exact-item-token :version 2}})}]) ms)))]
          {:reference ref :text text :mentions ms
           :batches (mapv (fn [n batch]
                            ;; Include the reference identity: old turn-file batches
                            ;; with the same text digest must not replay as EL batches.
                            {:message-id (str "turn-mentions/v2/" id "/" (name field) "/" sha "/" (:id ref) "/" n)
                             :records (vec batch)})
                          (range) (partition-all 500 rows))})))))

(defn- write-plan! [cfg plan]
  (doseq [{:keys [message-id records]} (:batches plan)]
    (let [r (http/append-batch! (:graph-store cfg) message-id records)]
      (when-not (:ok r)
        (throw (ex-info "turn mentions append refused" {:message-id message-id :result r}))))
    (when (pos? (or (:pause-ms cfg) 0)) (Thread/sleep (long (:pause-ms cfg))))))

(defn write-turn-mentions! [cfg turn-record field]
  (let [plan (plan-field cfg turn-record field)]
    (write-plan! cfg plan)
    {:mentions (count (:mentions plan)) :requests (count (:batches plan))}))

(defn read-turn-mentions
  "Read stored v2 mention clusions for both immutable turn-field references.
  Returns :pending when no stored mention is visible yet; callers use the Hou
  header as the completion barrier for the two asynchronous field writes."
  [cfg turn]
  (let [plans (mapv #(field-evidence cfg turn %) [:source_text :reply_text])
        refs (vec (keep :reference plans))]
    (if (< (count refs) 2)
      {:pending :turn-field-reference-unavailable}
      (let [mention-ids
            (mapcat (fn [ref]
                      (let [q (:ok (store/bounded-query!
                                    (:graph-store cfg)
                                    {:query/type :role-reverse :edge-type [:workplan/mention 2]
                                     :endpoint-role :evidence :endpoint-id (:id ref)
                                     :limit 200 :order :asc}))]
                        (when-not (and (= :ok (:status q)) (not (:truncated? q)))
                          (throw (ex-info "turn mention read refused" {:reason :invalidEvidence})))
                        (:edge-ids q))) refs)
            records (mapv (fn [id]
                            (let [r (:ok (store/get-entity (:graph-store cfg) id))]
                              (when-not (and (= [:workplan/mention 2] (:type-revision r))
                                             (some #{(get-in r [:endpoints 1 :target :ref/id])}
                                                   (map :id refs)))
                                (throw (ex-info "invalid stored turn mention" {:reason :invalidEvidence})))
                              r)) (distinct mention-ids))]
        (if (empty? records)
          {:pending :mentions-not-written}
          {:mentions records
           :item-ids (->> records
                          (map #(get-in % [:endpoints 0 :target :clusion/id]))
                          (map (fn [id]
                                 (let [item (:ok (store/get-entity (:graph-store cfg) id))]
                                   (when-not (= [:workplan/item 1] (:type-revision item))
                                     (throw (ex-info "mention item unavailable" {:reason :invalidEvidence})))
                                   (get-in item [:asserted-content :item/id]))))
                          distinct sort vec)})))))

(defn backfill!
  "Dry-run by default. Calls no write port unless :write? is true. The same
  plans drive reporting and execution; each request contains up to 500 records."
  [cfg turn-records]
  (let [plans (for [turn turn-records field [:source_text :reply_text]
                    :when (and (string? (get turn field)) (seq (get turn field)))]
                (plan-field cfg turn field))
        summary (reduce (fn [s p]
                          (when (:write? cfg) (write-plan! cfg p))
                          (-> s (update :fields inc)
                              (update :mentions + (count (:mentions p)))
                              (update :planned-batch-requests + (count (:batches p)))
                              (update :items into (map #(get-in % [:endpoints 0 :target :clusion/id]) (:mentions p)))))
                        {:turns (count turn-records) :fields 0 :mentions 0
                         :planned-batch-requests 0 :items #{}} plans)]
    (-> summary (assoc :distinct-items (count (:items summary))) (dissoc :items))))

(defn -main [& args]
  (let [opts (loop [xs args opts {:limit Long/MAX_VALUE :write? false}]
               (if-let [x (first xs)]
                 (case x
                   "--dry-run" (recur (next xs) (assoc opts :write? false))
                   "--write" (recur (next xs) (assoc opts :write? true))
                   "--limit" (recur (nnext xs) (assoc opts :limit (Long/parseLong (second xs))))
                   "--pause-ms" (recur (nnext xs) (assoc opts :pause-ms (Long/parseLong (second xs))))
                   (throw (ex-info "unknown argument" {:argument x}))) opts))
        _ (when (or (neg? (:limit opts)) (neg? (get opts :pause-ms 200)))
            (throw (ex-info "limit and pause must be nonnegative" {})))
        cfg (merge (default-config) opts)
        cfg (assoc cfg :item-ids (inventory cfg nil))
        rows (mapv (fn [{:keys [id record]}] (assoc record :id id))
                   (turns/list-records (:turn-store cfg) :limit (:limit opts)))]
    (prn (assoc (backfill! cfg rows) :mode (if (:write? cfg) :write :dry-run)
                :inventory (count (:item-ids cfg))))))
