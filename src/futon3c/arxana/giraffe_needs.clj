(ns futon3c.arxana.giraffe-needs
  "Project accepted Giraffe reading edges into [:needs 1] and read them back."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.arxana.batch-read :as batch]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.item-inventory :as inventory]
            [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.arxana.read-cache :as cache]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.turn-mention-writer :as mentions]
            [futon3c.giraffe.run-data :as run-data])
  (:import [java.util.concurrent Callable ExecutorService Executors ThreadFactory]))

(defn- sha-file [path]
  (digest/sha256-hex (java.nio.file.Files/readAllBytes (.toPath (io/file path)))))
(defn- id-text [x] (if (keyword? x) (name x) (str x)))
(defn- require! [ok reason]
  (when-not ok (throw (ex-info "Giraffe needs evidence refused" {:reason reason}))))

(defn default-config []
  (merge (mentions/default-config)
         {:party-path (str (System/getProperty "user.home") "/storage/gcc-preview/party.json")
          :runs-dir (str (System/getProperty "user.home") "/storage/giraffe")
          :pause-ms 200
          :publication-check-every 20
          :receipt-path (str (System/getProperty "user.home")
                             "/storage/arxana/giraffe-needs/publication-receipt.edn")}))

(defn party-run
  "The Giraffe run the party (Mojira's GCC pages) is built from."
  [cfg]
  (let [run (get-in (json/parse-string (slurp (:party-path cfg)) true) [:sources :giraffe_run])]
    (require! (and (string? run) (= run (.getName (io/file run)))) :invalidEvidence)
    run))

(defn current-run
  "The run to write: :giraffe-run when given (the reread service writes a
  freshly minted run before the party is repointed at it), else the party's."
  [cfg]
  (let [run (or (:giraffe-run cfg) (party-run cfg))
        _ (require! (and (string? run) (= run (.getName (io/file run)))) :invalidEvidence)
        dir (io/file (:runs-dir cfg) run)
        manifest (edn/read-string (slurp (io/file dir "manifest.edn")))
        input-path (str (io/file dir "input.edn"))
        input-sha (sha-file input-path)
        _ (require! (= input-sha (:sha256 (first (filter #(= "input.edn" (:file %))
                                                         (:files manifest)))))
                    :invalidEvidence)
        input (run-data/read-run-file dir "input.edn")
        members (into {} (map (fn [m] [(id-text (:id m)) m]))
                      (get-in input [:graph-coverage :members]))]
    {:run run :manifest manifest :input input :input-path input-path
     :input-sha input-sha :members members}))

(declare run-attestations)

(defn full-plan [cfg]
  (let [{:keys [run manifest input input-path input-sha members]} (or (:run-context cfg) (current-run cfg))
        item-set (set (:item-ids cfg))
        generation (get-in manifest [:readings-generation :path])
        accepted (remove #(= :alternative (:class %)) (:edges input))
        grouped (sort-by key (group-by (comp id-text :reading-member) accepted))
        seen (atom {})
        existing? (fn [claim member pin]
                    (let [k [(:id claim) member (:sha256 pin)]
                          receipt (get (:publication-proofs cfg) k)
                          found (if receipt
                                  receipt
                                  (if (contains? @seen k)
                                    (get @seen k)
                                    (let [witness (atom nil)
                                          atts (vec (run-attestations
                                                     (assoc cfg :history-query-observed! #(reset! witness %))
                                                     claim {member pin}))
                                          proof (when-let [att (first atts)]
                                                  {:attestation-id (:id att) :triple k :history-witness @witness})]
                                      (swap! seen assoc k proof)
                                      proof)))]
                      (when (and found (:positive-proof! cfg))
                        ((:positive-proof! cfg) k found))
                      (boolean found)))]
    {:run run :input-sha input-sha
     :readings
     (mapv
      (fn [[member edges]]
        (let [pin (:record-pin (get members member))
              batch (str (io/file generation (.getName (io/file (:batch pin)))))
              line (nth (str/split (slurp batch) #"\n") (dec (:line pin)))
              _ (require! (= (:sha256 pin)
                             (digest/sha256-hex (.getBytes line "UTF-8"))) :evidenceChanged)
              written-at (or (:written-at cfg) (str (java.time.Instant/now)))
              planned (mapv
                       (fn [edge]
                         (let [from (id-text (:from edge)) to (id-text (:to edge))]
                           (if (and (item-set from) (item-set to))
                             (let [from-ref (inventory/item-record from)
                                   to-ref (inventory/item-record to)
                                   claim (records/make-clusion
                                          {:type-revision [:needs 1]
                                           :endpoints [{:role :needing :kind :external-ref
                                                        :target {:ref/id (:id from-ref)}}
                                                       {:role :supplier :kind :external-ref
                                                        :target {:ref/id (:id to-ref)}}]
                                           :asserted-content {:class (:class edge)}})
                                   att (records/make-attestation
                                        {:subject-clusion-id (:id claim) :producer "Giraffe"
                                         :basis :model :standing :unverified :coverage :complete
                                         :method {:id "giraffe/reading" :version 1}
                                         :content {:reading-member member
                                                   :record-pin (assoc pin :batch batch)
                                                   :run run :input-path input-path
                                                   :input-sha256 input-sha :written-at written-at}
                                         :source-refs [{:path batch :line (:line pin)
                                                        :sha256 (:sha256 pin)}]})]
                               (if (and (:graph-store cfg) (existing? claim member pin))
                                 {:unchanged [from to]}
                                 {:edge edge
                                  :rows [{:operation :clusion/assert :record claim}
                                         {:operation :evidence/append :record att}]}))
                             {:skipped [from to]})))
                       edges)
              rows (vec (mapcat :rows planned))]
          {:member member :rows rows
           :written (count (filter :rows planned))
           :unchanged (count (filter :unchanged planned))
           :skipped (mapv :skipped (filter :skipped planned))
           :message-id (when (seq rows)
                         (proposals/batch-message-id
                          "giraffe-needs/" {:id (str run "/" member)} rows))}))
      grouped)}))

(defonce ^:private publication-lock (Object.))
(def publication-version 1)

(defn- store-identity [cfg]
  (or (:publication-store-identity cfg)
      (let [s (:graph-store cfg)]
        (when (and (:base-url s) (:principal s))
          {:base-url (:base-url s) :principal (:principal s)}))))

(defn- read-receipt [path]
  (try (when (.isFile (io/file path)) (edn/read-string (slurp path)))
       (catch Exception _ nil)))

(defn- save-receipt! [path receipt]
  (let [target (.toPath (.getAbsoluteFile (io/file path)))
        tmp (java.nio.file.Files/createTempFile (.getParent target) "needs-receipt-" ".edn"
                                                (make-array java.nio.file.attribute.FileAttribute 0))]
    (try
      (spit (.toFile tmp) (pr-str receipt))
      (java.nio.file.Files/move tmp target
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                                             java.nio.file.StandardCopyOption/REPLACE_EXISTING]))
      (finally (java.nio.file.Files/deleteIfExists tmp)))))

(defn- verify-item-ids [cfg ids]
  (into [] (keep (fn [id]
                   (let [record (inventory/item-record id)
                         answer (store/get-entity (:graph-store cfg) (:id record))]
                     (cond (= record (:ok answer)) id
                           (= :missing (get-in answer [:error :error/category])) nil
                           :else (throw (ex-info "item inventory read refused" {:item id :result answer})))))) ids))

(defn- publication-inventory [cfg previous]
  (if (contains? cfg :item-ids)
    {:ids (vec (:item-ids cfg)) :census nil}
    (let [items (inventory/current-items cfg)
          census (mapv (fn [{:keys [id path]}]
                         [id path (when (.isFile (io/file path)) (sha-file path))]) items)
          old-ids (set (:ids previous))
          ;; Positive membership is immutable. Removed ids disappear; previously
          ;; absent ids are retried, so a late inventory publication is visible.
          keep-ids (set (filter old-ids (map :id items)))
          added (remove keep-ids (map :id items))
          verified (if (seq added)
                     (verify-item-ids cfg added) [])]
      {:ids (vec (sort (into keep-ids (filter (set added) verified)))) :census census})))

(defn- guarded-receipt [cfg receipt]
  (if-let [proof (when (seq (:proofs receipt))
                  (nth (vec (sort-by (comp pr-str key) (:proofs receipt)))
                       (mod (:publications receipt 0) (count (:proofs receipt)))))]
    (let [r (store/get-entity (:graph-store cfg) (:attestation-id (val proof)))
          att (:ok r)
          [claim member sha] (key proof)]
      (cond
        (and att (= (:id att) (:attestation-id (val proof)))
             (= claim (:subject-clusion-id att))
             (= member (get-in att [:content :reading-member]))
             (= sha (get-in att [:content :record-pin :sha256])))
        {:receipt receipt :guard :present}
        (or att (= :missing (get-in r [:error :error/category])))
        {:receipt nil :guard :missing}
        :else {:receipt receipt :guard :unavailable :reason (:error r)}))
    ;; No attestation can guard an inventory-only receipt. Reverify that census.
    {:receipt (dissoc receipt :inventory) :guard :no-proof}))

(defn- incremental-plan* [cfg]
  (let [path (:receipt-path cfg)
        context (current-run cfg)
        checker (io/file (get-in context [:manifest :readings-generation :path]) "check_edges.py")
        identity {:store (store-identity cfg) :projection publication-version
                  :checker (when (.isFile checker) (sha-file checker))}
        raw (read-receipt path)
        compatible (when (= identity (:identity raw)) raw)
        guard (guarded-receipt cfg compatible)
        previous (:receipt guard)
        ;; Persist invalidation before a possible full-planner refusal.
        _ (when (and raw (nil? previous)) (save-receipt! path {}))
        inv (if (contains? cfg :item-ids)
              {:ids (vec (:item-ids cfg)) :census nil}
              (publication-inventory cfg (:inventory previous)))
        stable-inventory? (= (set (:ids inv)) (set (get-in previous [:inventory :ids])))
        proofs (if stable-inventory?
                 (into {} (filter (fn [[[ _claim member sha] _proof]]
                                    (= sha (get-in context [:members member :record-pin :sha256]))))
                       (:proofs previous)) {})
        _ (when (and previous (not= proofs (:proofs previous)))
            (save-receipt! path (assoc previous :proofs proofs :inventory inv)))
        seen (atom {})
        full-cfg (assoc cfg :run-context context :item-ids (:ids inv)
                       :written-at (or (:written-at cfg) (str (java.time.Instant/now))))
        incremental (full-plan (assoc full-cfg :publication-proofs proofs
                                     :positive-proof! #(swap! seen assoc %1 %2)))
        n (inc (:publications previous 0))
        every (max 1 (long (:publication-check-every cfg 20)))
        audit? (or (:full-publication-check? cfg) (zero? (mod n every)))
        checked (when audit?
                  (try
                    (let [positive (atom {})
                          full (full-plan (assoc full-cfg :positive-proof! #(swap! positive assoc %1 %2)))]
                      {:plan full :proofs @positive})
                    (catch clojure.lang.ExceptionInfo e
                      (if (= :needs-unavailable (:reason (ex-data e)))
                        {:unavailable (ex-data e)} (throw e)))))
        divergence? (and (:plan checked)
                         (not= (digest/canonical-digest incremental)
                               (digest/canonical-digest (:plan checked))))
        _ (when divergence?
            (binding [*out* *err*] (prn {:error :needs/incremental-divergence :run (:run context)})))
        chosen (if divergence? (:plan checked) incremental)
        next-proofs (if divergence? {} @seen)
        receipt {:identity identity :publications n :inventory inv :proofs next-proofs
                 :run (:run context)}]
    (save-receipt! path receipt)
    (assoc chosen
           :history-availability (cond (:unavailable checked) :unavailable
                                       (= :unavailable (:guard guard)) :unavailable
                                       audit? :available
                                       :else :not-queried-for-receipts)
           :publication-receipt {:proofs (count next-proofs) :guard (:guard guard) :full-check? (boolean audit?)}
           :history-reason (or (:unavailable checked) (:reason guard))
           :publication-error (when divergence? :needs/incremental-divergence))))

(defn plan
  "Full planning without a receipt path; incremental positive-proof publication
  with one. A cached proof survives query unavailability (CL-59b); availability
  is reported separately. Unproven edges still refuse on incomplete history.
  Receipt keys are claim/member/line-sha, not run names: unchanged readings are
  deliberately shared across runs. Only proofs actually read back are saved."
  [cfg]
  (if (and (:receipt-path cfg) (:graph-store cfg) (store-identity cfg))
    (locking publication-lock
      (io/make-parents (:receipt-path cfg))
      (with-open [channel (java.nio.channels.FileChannel/open
                           (.toPath (io/file (str (:receipt-path cfg) ".lock")))
                           (into-array java.nio.file.OpenOption
                                       [java.nio.file.StandardOpenOption/CREATE java.nio.file.StandardOpenOption/WRITE]))
                  _lock (.lock channel)]
        (incremental-plan* cfg)))
    (full-plan cfg)))

(defn write! [cfg]
  (let [p (plan cfg)
        results (mapv
                 (fn [{:keys [rows message-id written unchanged skipped member]}]
                   (if (empty? rows)
                     {:member member :written 0 :unchanged unchanged :skipped skipped}
                     (let [r (http/append-batch! (:graph-store cfg) message-id rows)]
                       (when (pos? (or (:pause-ms cfg) 0))
                         (Thread/sleep (long (:pause-ms cfg))))
                       (if (:ok r) {:member member :written written :unchanged unchanged
                                    :skipped skipped}
                           {:member member :failed :needs-write-refused
                            :unchanged unchanged :skipped skipped}))))
                 (:readings p))]
    (merge (select-keys p [:history-availability :history-reason :publication-receipt :publication-error])
           {:run (:run p) :readings results
     :written (reduce + (map #(or (:written %) 0) results))
     :unchanged (reduce + (map #(or (:unchanged %) 0) results))
     :skipped (reduce + (map #(count (:skipped %)) results))})))

(defn- attestation-history [cfg claim]
  (let [limit 200
        refuse! (fn [detail]
                  (throw (ex-info "Giraffe needs evidence refused"
                                  {:reason :needs-unavailable :detail detail})))
        read-page (fn [after]
                    (loop [tries 0]
                      ;; A lagging index answers :stale-index with no ids. Read
                      ;; as "no attestations" it silently dropped readings
                      ;; (CL-46: 70 or 85 of 92), and priority bands flipped.
                      (let [request (cond-> {:query/type :attestations
                                             :subject-id (:id claim) :limit limit}
                                      after (assoc :after after))
                            response (store/bounded-query! (:graph-store cfg) request)
                            status (get-in response [:ok :status])]
                        (if (and (= :stale-index status) (< tries 3))
                          (do (Thread/sleep 50) (recur (inc tries)))
                          (do
                            (when-not (and (nil? (:error response)) (= :ok status))
                              (refuse! :attestation-query-unavailable))
                            (:ok response))))))
        q (loop [page-number 1 after nil all-ids [] expected-total nil expected-watermark nil]
            (let [page (read-page after)
                  ids (vec (:attestation-ids page))
                  total (:total page)
                  watermark (:watermark page)
                  all-ids (into all-ids ids)
                  next-after (:next-after page)
                  cursor-key? (contains? page :next-after)]
              (when-not (and (integer? total) (not (neg? total)))
                (refuse! :attestation-total-unavailable))
              (when-not (integer? watermark)
                (refuse! :attestation-watermark-unavailable))
              (when (and expected-total (not= expected-total total))
                (refuse! :attestation-history-changed))
              (when (and (some? expected-watermark) (not= expected-watermark watermark))
                (refuse! :attestation-history-changed))
              (cond
                next-after
                (if (>= page-number 50)
                  (refuse! :attestation-page-bound)
                  (recur (inc page-number) next-after all-ids
                         (or expected-total total) (or expected-watermark watermark)))

                (and (not cursor-key?) (= limit (count ids)))
                (refuse! :attestation-cursor-unavailable)

                (not= total (count (distinct all-ids)))
                (refuse! :attestation-history-incomplete)

                :else
                (assoc page :attestation-ids (vec (distinct all-ids))
                       :pages page-number))))]
    (when-let [observed! (:history-query-observed! cfg)]
      (observed! (select-keys q [:status :watermark :limit :truncated? :total :pages])))
    q))

(defn- select-attestations [attestations member-pins]
  ;; A shared edge can have an attestation from each reading member.
  (->> attestations
       (filter (fn [att]
                 (let [member (get-in att [:content :reading-member])
                       expected (get member-pins member)]
                   (or (nil? member-pins)
                       (and expected
                            (= (:sha256 expected)
                               (get-in att [:content :record-pin :sha256])))))))
       (group-by #(get-in % [:content :reading-member]))
       vals
       (map #(last (sort-by (fn [a] (str (get-in a [:content :written-at]))) %)))))

(defn- run-attestations [cfg claim member-pins]
  (let [history (attestation-history cfg claim)]
    (select-attestations (batch/current-records (:graph-store cfg) (:attestation-ids history))
                         member-pins)))

(defn- query-needing [cfg item-id]
  (let [ref-id (:id (inventory/item-record item-id))
        q (:ok (store/bounded-query! (:graph-store cfg)
                                     {:query/type :role-reverse :edge-type [:needs 1]
                                      :endpoint-role :needing :endpoint-id ref-id
                                      :limit 200 :order :asc}))]
    (require! (and (= :ok (:status q)) (not (:truncated? q))) :invalidEvidence)
    (:edge-ids q)))

(defonce ^:private ^ExecutorService read-executor
  (Executors/newFixedThreadPool
   20
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "giraffe-needs-read")
                        (.setDaemon true))))))

(defn- claim-ids [cfg items]
  (let [s (:graph-store cfg)]
    (if (batch/batch-store? s)
      (let [refs (map (comp :id inventory/item-record) items)
            sets (batch/current-sets s {:query/type :role-reverse :edge-type [:needs 1]
                                        :endpoint-role :needing} refs)]
        (require! (not-any? :truncated? sets) :invalidEvidence)
        ;; The bulk index is descending. The original role query asks for ascending.
        (distinct (mapcat #(reverse (:edge-ids %)) sets)))
      (let [tasks (mapv #(.submit read-executor ^Callable (fn [] (query-needing cfg %))) items)]
        (distinct (mapcat #(.get %) tasks))))))

(defn- histories [cfg claims]
  (let [s (:graph-store cfg)]
    (if (batch/batch-store? s)
      (mapv (fn [row]
              (if (:truncated? row)
                ;; Only the single-subject endpoint offers a continuation cursor.
                (let [full (attestation-history cfg row)]
                  (require! (= (select-keys row [:total :watermark])
                               (select-keys full [:total :watermark])) :needs-unavailable)
                  (require! (= (:attestation-ids row) (take 200 (:attestation-ids full)))
                            :needs-unavailable)
                  (assoc full :id (:id row)))
                row))
            (batch/current-sets s {:query/type :attestations} (map :id claims)))
      (mapv #(assoc (attestation-history cfg %) :id (:id %)) claims))))

(defn- pinned-attestations [cfg claims member-pins]
  (let [pages (histories cfg claims)
        records (batch/current-records (:graph-store cfg) (mapcat :attestation-ids pages))
        by-id (into {} (map (juxt :id identity)) records)]
    (into {}
          (map (fn [{:keys [id attestation-ids]}]
                 (let [atts (mapv by-id attestation-ids)]
                   (require! (every? #(= id (:subject-clusion-id %)) atts) :invalidEvidence)
                   [id (select-attestations atts member-pins)])))
          pages)))

(defn expected-members
  "Reading members RUN's needs writer publishes: accepted edges whose two
  endpoints are in the writer's item set (plan skips the rest). This is the
  completeness census for a needs read of RUN; a member the writer skips
  (e.g. an edge to an item no longer in the inventory) is not expected."
  [cfg run item-ids]
  (let [input (run-data/read-run-file (io/file (:runs-dir cfg) run) "input.edn")
        item-set (set item-ids)]
    (->> (:edges input)
         (remove #(= :alternative (:class %)))
         (filter #(and (item-set (id-text (:from %))) (item-set (id-text (:to %)))))
         (map (comp id-text :reading-member))
         distinct sort vec)))

(defn- census
  "Expected members of RUN for a read that observed OBSERVED. The writer's
  item set is the verified inventory. If a member looks missing, check its
  endpoints against the shared verification of the full file census."
  [cfg run observed]
  (let [ids (or (:writer-item-ids cfg) (mapv :id (inventory/current-items cfg)))
        candidate (expected-members cfg run ids)
        missing (remove (set observed) candidate)]
    (if (or (empty? missing) (:writer-item-ids cfg))
      candidate
      (let [input (run-data/read-run-file (io/file (:runs-dir cfg) run) "input.edn")
            missing-set (set missing)
            endpoints (->> (:edges input)
                           (filter #(missing-set (id-text (:reading-member %))))
                           (mapcat (juxt (comp id-text :from) (comp id-text :to)))
                           distinct)
            verified (set (if (batch/batch-store? (:graph-store cfg))
                            (mentions/inventory (dissoc cfg :item-ids) nil)
                            (mentions/inventory (dissoc cfg :item-ids) (str/join " " endpoints))))
            unverified (set (remove verified endpoints))]
        (expected-members cfg run (remove unverified ids))))))

(defn- read-needs-gcc* [cfg run]
  (let [run-context (when (:runs-dir cfg) (current-run (assoc cfg :giraffe-run run)))
        member-pins (or (:member-pins cfg)
                        (when run-context
                          (into {} (map (fn [[member row]] [member (:record-pin row)]))
                                (:members run-context))))
        items (vec (:item-ids cfg))
        ids (claim-ids cfg items)]
    (when (empty? ids)
      (throw (ex-info "GCC needs unavailable" {:reason :needs-unavailable})))
    (let [item-by-ref (into {} (map (fn [id] [(:id (inventory/item-record id)) id])) items)
          claims (batch/current-records (:graph-store cfg) ids)
          eligible (keep (fn [claim]
                           (let [from (item-by-ref (get-in claim [:endpoints 0 :target :ref/id]))
                                 to (item-by-ref (get-in claim [:endpoints 1 :target :ref/id]))]
                             (when (and from to) {:claim claim :from from :to to})))
                         claims)
          pinned (pinned-attestations cfg (map :claim eligible) member-pins)
          ;; A run selects the attestation matching each reading's current
          ;; record pin. The attestation may have been written by an earlier
          ;; run when the reading line is unchanged.
          rows (for [{:keys [claim] :as edge} eligible
                     att (get pinned (:id claim))]
                 (assoc edge :att att))
          _ (when (empty? rows)
              (throw (ex-info "GCC needs unavailable for the party's run"
                              {:reason :needs-unavailable :run run})))
          by-member (sort-by key (group-by #(get-in % [:att :content :reading-member]) rows))
          sources (atom [])
          readings
          (mapv
           (fn [[member rs]]
             (let [latest-stamp (last (sort (map #(str (get-in % [:att :content :written-at])) rs)))
                   rs (filterv #(= latest-stamp (str (get-in % [:att :content :written-at]))) rs)
                   att (:att (first rs))
                   pin (get-in att [:content :record-pin])
                   batch (:batch pin)
                   line (nth (str/split (slurp batch) #"\n") (dec (:line pin)))
                   _ (require! (= (:sha256 pin)
                                  (digest/sha256-hex (.getBytes line "UTF-8"))) :evidenceChanged)
                   raw (json/parse-string line true)
                   pins (cons (:source raw) (keep :evidence (:edges raw)))
                   incident (vec (distinct (mapcat (fn [e] [member (id-text (:to e))])
                                                   (remove #(= "alternative"
                                                               (or (:intended_class %)
                                                                   (:intended-class %)))
                                                           (:edges raw)))))]
               (doseq [p pins]
                 (require! (and (string? (:path p)) (string? (:sha256 p))) :invalidEvidence)
                 (let [current (sha-file (:path p))]
                   (swap! sources conj
                          (cond-> {:kind :file :path (:path p) :sha256 (:sha256 p)}
                            (not= current (:sha256 p))
                            (assoc :stale-source (:path p) :read-sha (:sha256 p)
                                   :current-sha current)))))
               (swap! sources conj {:kind :file :path batch :sha256 (sha-file batch)})
               {:record {:id (str "giraffe-reading/" member)
                         :reading raw :line-sha256 (:sha256 pin)}
                :needs (mapv (juxt :from :to) rs)
                :incident-items incident}))
           by-member)
          first-att (:att (first rows))
          input-sha (or (:input-sha run-context) (get-in first-att [:content :input-sha256]))
          input-path (or (:input-path run-context) (get-in first-att [:content :input-path]))]
      {:readings readings
       ;; nil without :runs-dir (unit fixtures); every production config
       ;; (default-config, hou-store) sets it.
       :expected-members (when (:runs-dir cfg) (census cfg run (map key by-member)))
       :basis-records [{:id (str "giraffe-input/" run) :sha256 input-sha}]
       :sources (vec (distinct (conj @sources {:kind :file :path input-path
                                               :sha256 input-sha})))})))

(defonce ^:private read-cache (atom {}))

(defn- sources-current? [result]
  (every? (fn [{:keys [path sha256 current-sha]}]
            (= (or current-sha sha256) (sha-file path)))
          (:sources result)))

(defn- complete? [{:keys [expected-members readings]}]
  (let [observed (set (map #(get-in % [:record :id]) readings))]
    (every? #(observed (str "giraffe-reading/" %)) expected-members)))

(defn read-needs-gcc
  "Share a complete needs projection for at most a minute from the end of
  the read that verified it. Recheck the run and its sources on hits. A
  refused or partial read never suppresses a retry.

  The minute counts from the end, not the start: a live read takes minutes,
  and counting from the start meant no live read was ever kept, so every 猴
  write repeated the full read under this lock (2027-01-02)."
  [cfg]
  (if-not (:cache-needs? cfg)
    (read-needs-gcc* cfg (party-run cfg))
    (locking read-cache
      (let [run (party-run cfg)
            s (:graph-store cfg)
            store-key (if (and (map? s) (contains? s :base-url))
                        [(:base-url s) (:principal s)]
                        (cache/identity-key s))
            dir (:runs-dir cfg)
            manifest (when dir (sha-file (io/file dir run "manifest.edn")))
            k [store-key (vec (:item-ids cfg)) (:writer-item-ids cfg)
               (:member-pins cfg) dir manifest run]
            cached (get @read-cache k)
            fresh? (fn [at] (<= 0 (- (cache/*clock*) at) 59999))]
        (if (and cached (fresh? (:at cached))
                 (or (not dir) (sources-current? (:result cached)))
                 (fresh? (:at cached)))
          (:result cached)
          (do
            (reset! read-cache {})
            (let [result (read-needs-gcc* cfg run)]
              (when (complete? result)
                (reset! read-cache {k {:result result :at (cache/*clock*)}}))
              result)))))))

(defn write-run!
  "Write RUN's needs (the reread service calls this for each minted run,
  before the party is repointed at it). Never throws."
  ([run] (write-run! (assoc (default-config) :pause-ms 50) run))
  ([cfg run]
   (try (write! (cond-> (assoc cfg :giraffe-run run)
                  (not (:receipt-path cfg)) (assoc :item-ids (mentions/inventory cfg nil))))
        (catch Exception e {:run run :failed (or (:reason (ex-data e)) :needs-write-exception)
                            :detail (.getMessage e)}))))

(defn backfill! [cfg {:keys [write?] :or {write? false}}]
  (if write?
    (write! cfg)
    (let [p (plan cfg)
          eligible (filterv #(seq (:rows %)) (:readings p))]
      {:mode :dry-run :run (:run p) :readings (count (:readings p))
       :outcomes {:would-write (count eligible)
                  :empty (- (count (:readings p)) (count eligible))}
       :edges (reduce + (map :written (:readings p)))
       :skipped (reduce + (map #(count (:skipped %)) (:readings p)))})))

(defn -main [& args]
  (when-not (every? #{"--dry-run" "--write"} args)
    (throw (ex-info "usage: --dry-run (default) | --write" {})))
  (when (= #{"--dry-run" "--write"} (set args))
    (throw (ex-info "choose dry-run or write" {})))
  (let [cfg (default-config)]
    (try (prn (backfill! cfg {:write? (boolean (some #{"--write"} args))}))
         (finally (shutdown-agents)))))
