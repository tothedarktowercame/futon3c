(ns futon3c.cascade.store-links
  "Cascade Live's links, read from the store (futon1b :7073, Arxana query route)
  for R1 and selection (Joe, 2026-11-30: item-paths reads the links from the
  store instead of seed.edn and link-decisions.json; R1 holds beliefs about the
  capabilities of populations: the B cards and the R-K statements).

  What is read (types in futon3c.arxana.type-registry, written by
  futon3c.arxana.cascade-loader):
    [:cascade/capability 1]  {:capability/id \"B01\"|\"K7\"|\"G2\"|\"R-K7\"}
    [:cascade/population 1]  {:population/id ...}
    [:cascade/of 1]          capability -> population | lexicon entity
    [:cascade/enlarges 1]    from capability -> to capability, {:sign :plus|...}
    [:cascade/builds 1]      workplan item -> capability
    attestations with method cascade/witness on a capability (a witness: one
    recorded instance of a member doing the thing)

  How: records-by-type answers at most 200 per page. When this was written
  (2026-11-30) it ignored :after; since futon1b baa2fc7 it takes :after and a
  truncated answer carries :next-after, but this reader does not page: the 249
  builds links are read per capability with :role-reverse (exact :total per
  capability) and then by id, and the other types fit in one page. Every type's count is checked against :type-census; a read that holds
  fewer records than the census, or a per-capability total above the page, is
  {:status :incomplete}, never a partial answer passed off as whole.

  `ask` is a function from a query map to the store's answer map, so tests run
  without a store. `http-ask` is the production one."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import (java.net URI)
           (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                          HttpResponse$BodyHandlers)
           (java.time Duration)))

(defn configured-url
  "Resolve the Arxana query URL from an environment map."
  [env]
  (str (str/replace (or (some-> (get env "FUTON_SUBSTRATE_URL") str/trim not-empty)
                        (some-> (get env "FUTON1B_URL") str/trim not-empty)
                        "http://localhost:7073")
                    #"/+$" "")
       "/api/alpha/arxana/query"))

(def default-url (configured-url (System/getenv)))
(def principal "arxana-service")
(def page 200)

(def link-types
  [:cascade/population :cascade/capability :cascade/of :cascade/enlarges :cascade/builds])

(defonce ^:private client
  (delay (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofSeconds 5)) (.build))))

(defn http-ask
  "One query to the store; the answer as EDN data. Retries a :stale-index
  answer (the sidecar catching up) a few times; any other failure throws
  ex-info {:type :store-unread}."
  ([q] (http-ask default-url q))
  ([url q]
   (loop [i 0]
     (let [req (-> (HttpRequest/newBuilder (URI/create url))
                   (.timeout (Duration/ofSeconds 30))
                   (.header "Content-Type" "application/edn")
                   (.header "x-arxana-principal" principal)
                   (.POST (HttpRequest$BodyPublishers/ofString (pr-str q)))
                   (.build))
           resp (try (.send @client req (HttpResponse$BodyHandlers/ofString))
                     (catch Exception e
                       (throw (ex-info "store did not answer" {:type :store-unread :query (:query/type q)} e))))
           body (try (edn/read-string {:default (fn [_ v] v)} (.body resp))
                     (catch Exception _ nil))]
       (cond
         (and (= 200 (.statusCode resp)) (= :ok (:status body))) body
         (and (= :stale-index (:status body)) (< i 5)) (do (Thread/sleep 300) (recur (inc i)))
         :else (throw (ex-info "store answered with an error"
                               {:type :store-unread :query (:query/type q)
                                :http (.statusCode resp)
                                :body (subs (str (.body resp)) 0 (min 200 (count (str (.body resp)))))})))))))

;; ---------------------------------------------------------------- reads

(def ^:private parallel
  "Queries in flight at once. Each query costs ~0.7 s on 2026-11-30 whatever its size
  (records-by-ids: 10 ids 0.79 s, 40 ids 0.74 s), so a few at once is the lever; kept
  below futon1b's expensive-read permits."
  4)

(defn- pmap-bounded
  "mapv f over xs with at most `parallel` calls in flight; an exception in f is
  rethrown as itself (not wrapped), so ex-info {:type :store-unread} still reads."
  [f xs]
  (into []
        (mapcat (fn [group]
                  (mapv (fn [fut]
                          (try @fut
                               (catch java.util.concurrent.ExecutionException e
                                 (throw (or (.getCause e) e)))))
                        (mapv #(future (f %)) group))))
        (partition-all parallel xs)))

(defn census-counts
  "{:cascade/builds 249 ...} for the link types, from :type-census."
  [ask]
  (let [ans (ask {:query/type :type-census})
        rows (or (:types ans) (:census ans) (:counts ans) [])]
    (into {} (keep (fn [row]
                     (let [[t rev] (:type-revision row)]
                       (when (and (some #{t} link-types) (= 1 rev)) [t (:count row)]))))
          rows)))

(defn- by-type
  "Every record of a type, or {:incomplete ...} when the store held back a page."
  [ask t]
  (let [ans (ask {:query/type :records-by-type :type-revision [t 1] :limit page})]
    (if (:truncated? ans)
      {:incomplete {:type t :reason :more-than-one-page}}
      {:records (vec (:records ans))})))

(defn- by-ids [ask ids]
  (into {}
        (mapcat (fn [results]
                  (keep (fn [r] (when-let [rec (:record r)] [(:record-id r) rec])) results)))
        (pmap-bounded (fn [chunk] (:results (ask {:query/type :records-by-ids :record-ids (vec chunk)})))
                      (partition-all 40 (distinct ids)))))

(defn- ends [rec]
  (into {} (map (fn [e] [(:role e) (get-in e [:target :clusion/id])])) (:endpoints rec)))

(defn- witnesses
  "{capability-name [{:id att-id :event-time .. :content ..}]} for attestations
  with method cascade/witness on the given capabilities."
  [ask cap-ids]
  (let [att-ids (into {} (pmap-bounded (fn [[cid nm]]
                                         [nm (vec (:attestation-ids
                                                   (ask {:query/type :attestations :subject-id cid :limit page})))])
                                       (vec cap-ids)))
        recs (by-ids ask (mapcat val att-ids))]
    (into {}
          (keep (fn [[nm ids]]
                  (let [ws (->> ids (keep recs)
                                (filter #(= "cascade/witness" (str (get-in % [:method :id]))))
                                (map (fn [a] {:id (:id a) :event-time (str (:event-time a))
                                              :content (:content a)}))
                                (sort-by :event-time) vec)]
                    (when (seq ws) [nm ws]))))
          att-ids)))

(defn read-graph
  "The cascade graph from the store, names resolved:
  {:status :ok
   :counts {type n}                ; the census counts the read was checked against
   :capabilities #{\"B01\" ...}
   :of {\"B01\" {:populations [..] :entities n}}
   :targets #{..}                  ; capabilities with an :of link to a population
   :enlarges [{:from :to :sign}]
   :builds [{:item :capability}]
   :witnesses {cap [{:id :event-time :content}]}}
  or {:status :incomplete :why [...]} or {:status :store-unread :error ...}.
  CENSUS, when given, is the census-counts the caller already asked for."
  ([ask] (read-graph ask nil))
  ([ask census]
  (try
    (let [counts (or census (census-counts ask))
          reads (into {} (map (fn [t] [t (by-type ask t)])) [:cascade/population :cascade/capability
                                                            :cascade/of :cascade/enlarges])
          caps (get-in reads [:cascade/capability :records])
          cap-name (into {} (map (fn [r] [(:id r) (get-in r [:asserted-content :capability/id])])) caps)
          pops (into {} (map (fn [r] [(:id r) (get-in r [:asserted-content :population/id])]))
                     (get-in reads [:cascade/population :records]))
          ;; builds, per capability: :role-reverse gives the exact total for each
          per-cap (into {} (pmap-bounded (fn [cid]
                                           [cid (ask {:query/type :role-reverse :edge-type [:cascade/builds 1]
                                                      :endpoint-role :capability :endpoint-id cid :limit page})])
                                         (vec (keys cap-name))))
          build-ids (mapcat :edge-ids (vals per-cap))
          build-recs (by-ids ask build-ids)
          item-ids (keep #(:item (ends %)) (vals build-recs))
          items (into {} (map (fn [[id r]] [id (get-in r [:asserted-content :item/id])]))
                      (by-ids ask item-ids))
          held {:cascade/population (count pops)
                :cascade/capability (count cap-name)
                :cascade/of (count (get-in reads [:cascade/of :records]))
                :cascade/enlarges (count (get-in reads [:cascade/enlarges :records]))
                :cascade/builds (count build-recs)}
          why (concat (keep :incomplete (vals reads))
                      (keep (fn [[cid a]] (when (:truncated? a)
                                            {:type :cascade/builds :capability (cap-name cid)
                                             :total (:total a) :reason :more-than-one-page}))
                            per-cap)
                      (keep (fn [t] (when (not= (get counts t) (get held t))
                                      {:type t :census (get counts t) :held (get held t)}))
                            link-types)
                      (keep (fn [[_ r]] (let [i (:item (ends r))]
                                          (when-not (get items i) {:type :workplan/item :unresolved i})))
                            build-recs))]
      (if (seq why)
        {:status :incomplete :why (vec why) :counts counts}
        (let [of (reduce (fn [m r]
                           (let [{c :capability o :of} (ends r) nm (cap-name c)]
                             (if-let [p (pops o)]
                               (update-in m [nm :populations] (fnil #(vec (sort (conj % p))) []))
                               (update-in m [nm :entities] (fnil inc 0)))))
                         {} (get-in reads [:cascade/of :records]))
              targets (into (sorted-set) (keep (fn [[nm v]] (when (seq (:populations v)) nm))) of)]
          {:status :ok
           :counts counts
           :capabilities (into (sorted-set) (vals cap-name))
           :of of
           :targets targets
           :enlarges (vec (sort-by (juxt :from :to)
                                   (map (fn [r] (let [{f :from t :to} (ends r)]
                                                  {:from (cap-name f) :to (cap-name t)
                                                   :sign (get-in r [:asserted-content :sign])}))
                                        (get-in reads [:cascade/enlarges :records]))))
           :builds (vec (sort-by (juxt :item :capability)
                                 (map (fn [r] (let [{i :item c :capability} (ends r)]
                                                {:item (items i) :capability (cap-name c)}))
                                      (vals build-recs))))
           :witnesses (witnesses ask (filter (comp targets val) cap-name))})))
    (catch clojure.lang.ExceptionInfo e
      (if (= :store-unread (:type (ex-data e)))
        {:status :store-unread :error (ex-data e)}
        (throw e))))))

;; ---------------------------------------------------------------- paths

(defn item-paths
  "Pure: graph -> {lower-case item -> {:benefits [..] :via [..]}
                                   | {:capability-without-population cap}}.
  An item reaches a target (a capability of a population) by a builds link to
  it, {:via :builds :target \"capability:X\"}, or by a builds link to a
  capability that :plus-enlarges a target, {:via :enlarges :target
  \"capability:K\" :to \"capability:X\"}. One enlarges step only. An item whose
  capabilities reach no target stays unlinked and says which capability it
  builds (typed absence, never dropped). Keys are named :benefits for the
  existing readers (selection, giraffe-transitions); the ids are capability ids."
  [{:keys [targets enlarges builds]}]
  (let [up (reduce (fn [m {:keys [from to sign]}]
                     (if (and (= :plus (keyword (name (or sign "")))) (contains? targets to))
                       (update m from (fnil conj []) to) m))
                   {} enlarges)
        add (fn [m item t via]
              (-> m
                  (update-in [item :benefits] (fnil #(vec (sort (distinct (conj % t)))) []))
                  (update-in [item :via] (fnil #(vec (distinct (conj % via))) []))
                  (update item dissoc :capability-without-population)))]
    (reduce (fn [m {:keys [item capability]}]
              (let [k (str/lower-case item)]
                (cond
                  (contains? targets capability)
                  (add m k capability {:via :builds :target (str "capability:" capability)})

                  (seq (up capability))
                  (reduce #(add %1 k %2 {:via :enlarges :target (str "capability:" capability)
                                         :to (str "capability:" %2)})
                          m (up capability))

                  :else
                  (update m k #(if (:benefits %) %
                                   (update % :capability-without-population
                                           (fnil (fn [v] (vec (sort (distinct (conj v capability))))) [])))))))
            {} builds)))
