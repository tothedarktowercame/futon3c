(ns futon3c.giraffe.reread-cli
  "Reconcile one Giraffe re-read, optionally dispatch it, and report health."
  (:require [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [futon3c.arxana.giraffe-needs :as giraffe-needs]
            [futon3c.agency.registry :as registry]
            [futon3c.giraffe.corpus-generation :as generation]
            [futon3c.giraffe.excursions :as excursions]
            [futon3c.giraffe.missions :as missions]
            [futon3c.giraffe.readings :as readings]
            [futon3c.giraffe.reread-mint :as mint]
            [futon3c.giraffe.reread-mint-batch :as mint-batch]
            [futon3c.giraffe.reread-queue :as queue]
            [futon3c.giraffe.reread-worker :as worker]
            [futon3c.giraffe.preview-refresh :as preview]
            [futon3c.giraffe.run :as giraffe-run]
            [futon3c.agency.atomic-file :as atomic-file])
  (:import [java.time Instant]))

(def default-pointer
  (or (System/getenv "GIRAFFE_READINGS_ROOT")
      "/home/joe/notes/wm-next/giraffe-reads-2026-11-04/corpus"))
(def default-root
  (or (System/getenv "GIRAFFE_ROOT") "/home/joe/code/storage/giraffe"))
(def default-edges
  (or (System/getenv "GIRAFFE_EDGES")
      "/home/joe/code/futon3c/holes/missions/giraffe-mission-edges.json"))

(defn- batches [root]
  (->> (file-seq (io/file root))
       (filter #(.isFile %))
       (filter #(re-matches #"batch-.*\.jsonl" (.getName %)))
       (sort-by #(.getName %))
       (mapv #(.getAbsolutePath %))))

(defn- checked-coverage
  "Fresh checker verdicts for generation ROOT. One Python process per pass
  (scripts/giraffe_check_batch.py; ~0.5 s for the live set), so no cache:
  a cache keyed by generation hid changed cited evidence (codex-7 review,
  2026-11-16, finding 4)."
  [root]
  (:coverage (readings/consume
              {:checker (str (io/file root "check_edges.py"))
               :members-file (str (io/file root "members.json"))
               :batches (batches root) :repos missions/default-repos
               :scope :population/missions-excursions-tickets})))

(defn authority-snapshot
  "Rebuild open items from the census and checked coverage from the
  generation (see checked-coverage)."
  [{:keys [pointer edges] :or {pointer default-pointer edges default-edges}}]
  (let [root (str (.toRealPath (.toPath (.getAbsoluteFile (io/file pointer)))
                               (make-array java.nio.file.LinkOption 0)))
        census (excursions/missions-and-excursions->input
                {:repos missions/default-repos :edges-file edges
                 :include-tickets true})
        open-items (remove #(#{:completed :cancelled} (:state-group %))
                           (get-in census [:input :items]))]
    {:all-items (get-in census [:input :items])
     :open-items open-items :coverage (checked-coverage root)}))

(defn health
  "Read-only queue, generation and latest-mint health."
  [{:keys [store pointer giraffe-root now-ms]
    :or {pointer default-pointer giraffe-root default-root}}]
  (let [now-ms (or now-ms (System/currentTimeMillis))
        rows (->> (queue/requests store)
                  (filter #(contains? #{:pending :claimed :failed} (:state %)))
                  (mapv #(assoc % :age_ms (max 0 (- now-ms (:requested_at_ms %))))))
        generation (generation/resolve-generation pointer)
        latest (giraffe-run/newest-field-run giraffe-root)
        latest-file (when latest (io/file giraffe-root (:run-id latest)))]
    {:status (if (or (seq rows) (nil? latest)) :attention :ok)
     :requests rows
     :generation (select-keys generation [:path :digest])
     :last-mint (when latest
                  {:run-id (:run-id latest)
                   :at-ms (.lastModified latest-file)})}))

(defonce usage-pauses (atom {}))

(defn needs-result-complete?
  "True only when a needs publication has no top-level or per-reading failure."
  [result]
  (and (map? result)
       (nil? (:failed result))
       (nil? (:publication-error result))
       (not-any? :failed (:readings result))))

(defn- receipt-run [path]
  (try
    (:run (edn/read-string (slurp path)))
    (catch Exception _ nil)))

(defn complete-run-publication!
  "Publish needs for RUN-ID, then and only then repoint the party/preview.
   A matching publication receipt makes the operation a no-op. Dependencies
   are injectable so the same ordering is used by the oneshot and service."
  [run-id {:keys [giraffe-root needs-writer! published-run-fn refresh-fn
                  party-run-fn needs-receipt-path preview-config refresh-items]
           :or {giraffe-root default-root
                needs-writer! giraffe-needs/write-run!
                preview-config preview/default-config
                refresh-items []}}]
  (let [needs-receipt-path (or needs-receipt-path
                               (:receipt-path (giraffe-needs/default-config)))
        published-run ((or published-run-fn #(receipt-run needs-receipt-path)))
        party-run ((or party-run-fn
                       #(try (giraffe-needs/party-run (giraffe-needs/default-config))
                             (catch Exception _ nil))))]
    (if (and (= run-id published-run) (= run-id party-run))
      {:status :current :step :already-published :run-id run-id}
      (let [needs (if (= run-id published-run)
                    {:run run-id :status :already-published :readings []}
                    (try (needs-writer! run-id)
                         (catch Exception e
                           {:run run-id :failed :needs-write-exception
                            :detail (.getMessage e)})))]
        (if-not (needs-result-complete? needs)
          {:status :failed :step :needs-publication :run-id run-id :needs needs}
          (let [refresh (try
                          ((or refresh-fn preview/refresh!) preview-config
                           (str (io/file giraffe-root run-id)) refresh-items)
                          (catch Exception e {:ok? false :error (.getMessage e)}))]
            (if (:ok? refresh)
              {:status :published :step :party-refreshed :run-id run-id
               :needs needs :refresh refresh}
              {:status :failed :step :party-refresh :run-id run-id
               :needs needs :refresh refresh})))))))

(defn ensure-current-field!
  "Mint one verified field when the current missions field is stale.

   This is the oneshot/systemd counterpart of reread-service's backstop.  It
   deliberately bypasses the reread mint batch window: logical input drift is
   a freshness obligation even when no reader request landed in this round."
  [{:keys [giraffe-root pointer edges field-freshness-fn mint-fn] :as opts
    :or {giraffe-root default-root pointer default-pointer edges default-edges}}]
  (let [freshness ((or field-freshness-fn
                       #(giraffe-run/current-missions-freshness giraffe-root)))
        field (if (true? (:fresh? freshness))
                  {:status :current :freshness freshness}
                  (let [minted ((or mint-fn
                                    #(mint/supported-mint!
                                      {:readings-root pointer
                                       :giraffe-root giraffe-root
                                       :edges edges})))]
                    {:status (if (= :minted (:status minted))
                               :refreshed
                               :refresh-failed)
                     :before freshness
                     :mint minted}))
          run-id (or (get-in field [:mint :run-id])
                     (get-in field [:freshness :run-id])
                     (get-in field [:before :newest-run-id])
                     (:run-id (giraffe-run/newest-field-run giraffe-root)))]
      (if (or (nil? run-id) (= :refresh-failed (:status field)))
        (assoc field :step :field :run-id run-id)
        (assoc (complete-run-publication! run-id (assoc opts :giraffe-root giraffe-root))
               :field field))))

(defn usage-health
  "Process-local, reload-safe seat cooldowns. Expired seats can claim again."
  [pauses now-ms]
  (into {} (keep (fn [[seat pause]]
                  (when (> (:retry-at-ms pause) now-ms)
                    [seat (assoc pause :stop-dispatch? true)]))) @pauses))

(defn drain-once!
  "One reader round and durable mint step; no authority census.
   :parallel? false keeps reader calls on the invoking service executor."
  [{:keys [reader-seat reader-seats kimi-task-repo store pointer generations-dir
           giraffe-root edges contact-fn contact-fns mint-fn now-ms
           new-item-cap mint-window-ms mint-state-path parallel? seat-pauses reuse-shadow?]
    :or {pointer default-pointer giraffe-root default-root edges default-edges parallel? true}}]
  (let [reader-seats (vec (or (seq reader-seats)
                              (when-not (str/blank? reader-seat) [reader-seat])))]
    (when (empty? reader-seats)
      (throw (ex-info "At least one named reader seat is required"
                      {:kind :giraffe-reread/reader-seat-required})))
    (when-not (and (integer? new-item-cap) (not (neg? new-item-cap)))
      (throw (ex-info "FUTON3C_GIRAFFE_REREAD_NEW_ITEM_CAP is required"
                      {:kind :giraffe-reread/new-item-cap-required})))
    (when-not (pos-int? mint-window-ms)
      (throw (ex-info "FUTON3C_GIRAFFE_REREAD_MINT_WINDOW_MS is required"
                      {:kind :giraffe-reread/mint-window-required})))
    (let [store (or store (queue/open-store))
          now-ms (or now-ms (System/currentTimeMillis))
          seat-pauses (or seat-pauses usage-pauses)
          ;; GIRAFFE-SEAT-HEALTH: a seat whose terminal outcomes in the last hour
          ;; are >= 25% failures over >= 5 outcomes is not dispatched this round;
          ;; the window makes the stop self-lifting as failures age out.
          seat-health (try
                        (queue/seat-health (queue/recent-outcomes store now-ms (* 60 60 1000))
                                           now-ms (* 60 60 1000))
                        (catch Exception _ nil)) ; health never blocks a dispatch round
          seat-health (merge seat-health (usage-health seat-pauses now-ms))
          stopped (into #{} (map key) (filter (comp :stop-dispatch? val) seat-health))
          reader-seats (vec (remove stopped reader-seats))
          contact-for (fn [seat]
                        (or (get contact-fns seat)
                            contact-fn
                            (if (if-let [type (:agent/type (registry/get-agent seat))]
                                  (= :kimi type)
                                  (str/starts-with? seat "kimi-"))
                              (partial worker/kimi-contact
                                       {:reader-seat seat :kimi-task-repo kimi-task-repo})
                              (partial worker/agency-contact {:reader-seat seat}))))
          run-seat (fn [seat]
                     (let [result (worker/run-once!
                                   {:store store :pointer pointer :generations-dir generations-dir
                                    :contact-fn (contact-for seat) :now-ms now-ms
                                    :new-item-cap new-item-cap :reader-id seat
                                    :reuse-shadow? reuse-shadow?})]
                       (when (= :paused (:status result))
                         (swap! seat-pauses assoc seat
                                (select-keys result [:reason :retry-at-ms])))
                       result))
          results (if parallel?
                    (mapv deref (mapv #(future (run-seat %)) reader-seats))
                    (mapv run-seat reader-seats))
          landed (count (filter #(= :landed (:status %)) results))
          actionable (filter #(contains? #{:pending :claimed} (:state %))
                             (queue/requests store))
          mint-result (mint-batch/step!
                       {:path (or mint-state-path mint-batch/default-state-path)
                        :window-ms mint-window-ms :now-ms (or now-ms (System/currentTimeMillis))
                        :landed-count landed :queue-idle? (empty? actionable)
                        :mint-fn (or mint-fn
                                     #(mint/supported-mint!
                                       {:readings-root pointer
                                        :giraffe-root giraffe-root :edges edges}))})]
      {:workers results :mint mint-result
       :reader-health (merge seat-health (usage-health seat-pauses now-ms))
       :seats-stopped (vec (sort stopped))})))

(defn run-once!
  "One full authority reconciliation followed by a reader/mint round."
  [{:keys [store snapshot-fn now-ms] :as opts}]
  ;; Validate configuration before touching an authority or opening the queue.
  (when-not (seq (or (:reader-seats opts)
                     (when-not (str/blank? (:reader-seat opts)) [(:reader-seat opts)])))
    (throw (ex-info "At least one named reader seat is required"
                    {:kind :giraffe-reread/reader-seat-required})))
  (when-not (and (integer? (:new-item-cap opts)) (not (neg? (:new-item-cap opts))))
    (throw (ex-info "New-item cap required" {:kind :giraffe-reread/new-item-cap-required})))
  (when-not (pos-int? (:mint-window-ms opts))
    (throw (ex-info "Mint window required" {:kind :giraffe-reread/mint-window-required})))
  (let [store (or store (queue/open-store))
        snapshot ((or snapshot-fn authority-snapshot) opts)
        reconciliation (queue/reconcile! store (:open-items snapshot) (:coverage snapshot)
                                          (or now-ms (System/currentTimeMillis)))]
    (assoc (drain-once! (assoc opts :store store)) :reconciliation reconciliation)))

(def successful-tick-pairs
  "The only final states which mean the field, needs and party boundaries agree."
  #{[:current :already-published]
    [:published :party-refreshed]})

(defn tick-exit-code
  "Process exit code for a completed publication tick."
  [result]
  (if (contains? successful-tick-pairs [(:status result) (:step result)]) 0 1))

(def default-tick-receipt-dir
  (str (System/getProperty "user.home") "/storage/giraffe-ticks"))

(defn- tick-error [result]
  (when (pos? (tick-exit-code result))
    (let [step (:step result)
          mint (get-in result [:field :mint])]
      {:category (cond
                   (= :party-refresh step) :party-refresh
                   (= :needs-publication step) :needs-publication
                   (= :field step) (or (:reason mint) :field-refresh-failed)
                   (nil? (:status result)) :tick-result-invalid
                   :else :tick-failed)
       :message (or (get-in result [:refresh :error])
                    (:message mint) (:err mint) (:detail result)
                    (when (nil? (:status result)) "tick result has no :status")
                    (str "Giraffe tick failed at " (or step :unknown-step)))})))

(defn tick-receipt
  "Pure durable receipt assembled from a tick result and retained boundary facts."
  [result {:keys [at needs-run party-run newest-verified-run computed-sha256
                  newest-input-sha256 code-sha]}]
  (let [fresh? (and (string? computed-sha256)
                    (= computed-sha256 newest-input-sha256))
        successful? (zero? (tick-exit-code result))
        agree? (and successful? fresh?
                    (string? newest-verified-run)
                    (= newest-verified-run needs-run party-run))
        error (or (tick-error result)
                  (when-not agree?
                    {:category :publication-boundary-disagreement
                     :message "newest verified, needs, party, freshness and hash do not agree"}))]
    (cond-> {:schema [:giraffe/tick-receipt 1]
             :status (:status result) :step (:step result) :run-id (:run-id result)
             :needs-run needs-run :party-run party-run
             :newest-verified-run newest-verified-run
             :fresh? fresh? :computed-sha256 computed-sha256
             :newest-input-sha256 newest-input-sha256
             :code-sha (or code-sha {:status :not-retained
                                     :reason :loaded-revision-not-recorded})
             :at at :agree? agree?}
      error (assoc :error error))))

(defn write-tick-receipt!
  "Atomically retain one receipt and replace latest.edn with its pointer."
  ([result] (write-tick-receipt! result {}))
  ([result {:keys [receipt-dir at needs-run-fn party-run-fn newest-run-fn code-sha]
            :or {receipt-dir default-tick-receipt-dir}}]
   (let [at (or at (str (Instant/now)))
         needs-run ((or needs-run-fn
                        #(receipt-run (:receipt-path (giraffe-needs/default-config)))))
         party-run ((or party-run-fn
                        #(try (giraffe-needs/party-run (giraffe-needs/default-config))
                              (catch Exception _ nil))))
         newest ((or newest-run-fn #(giraffe-run/newest-field-run default-root)))
         computed (or (get-in result [:field :freshness :computed-sha256])
                      (get-in result [:field :before :computed-sha256]))
         receipt (tick-receipt result {:at at :needs-run needs-run :party-run party-run
                                       :newest-verified-run (:run-id newest)
                                       :newest-input-sha256 (:input-sha256 newest)
                                       :computed-sha256 computed :code-sha code-sha})
         filename (str (str/replace at #"[^0-9A-Za-z._-]" "-") ".edn")
         path (io/file receipt-dir filename)
         latest (io/file receipt-dir "latest.edn")]
     (atomic-file/write! path (str (pr-str receipt) "\n"))
     (atomic-file/write! latest (str (pr-str {:receipt filename :at at}) "\n"))
     (assoc receipt :receipt-path (.getAbsolutePath path)))))

(defn run-oneshot!
  "Run reconciliation/mint, then return the final publication tick result."
  [opts]
  (let [result (try
                 (run-once! opts)
                 (ensure-current-field! {})
                 (catch Throwable error
                   {:status :failed :step :round
                    :detail (.getMessage error)}))
        receipt (write-tick-receipt! result)]
    (if (and (zero? (tick-exit-code result)) (not (:agree? receipt)))
      {:status :failed :step :receipt :run-id (:run-id result)
       :detail (get-in receipt [:error :message])
       :receipt-path (:receipt-path receipt)}
      result)))

(defn- environment-options []
  (let [reader-seats (some-> (System/getenv "FUTON3C_GIRAFFE_REREAD_READERS")
                             (str/split #",") (->> (remove str/blank?) vec))
        cap-text (System/getenv "FUTON3C_GIRAFFE_REREAD_NEW_ITEM_CAP")
        window-text (System/getenv "FUTON3C_GIRAFFE_REREAD_MINT_WINDOW_MS")]
    {:reader-seats reader-seats
     :kimi-task-repo (System/getenv "KIMI_TASK_REPO")
     :new-item-cap (when (re-matches #"\d+" (or cap-text ""))
                     (Long/parseLong cap-text))
     :mint-window-ms (when (re-matches #"\d+" (or window-text ""))
                       (Long/parseLong window-text))}))

(defn -main [& args]
  (let [health? (contains? (set args) "--health")
        oneshot? (contains? (set args) "--oneshot")
        opts (environment-options)]
    (if oneshot?
      (let [result (run-oneshot! opts)]
        (println (pr-str result))
        (flush)
        (System/exit (tick-exit-code result)))
      (let [store (queue/open-store)]
        (println (pr-str (if health?
                           (health {:store store})
                           (run-once! (assoc opts :store store)))))))))
