(ns futon3c.watcher.multi
  "Substrate-2 phase-4.5 multi-repo watcher — in-JVM service edition.

   Polls each watched root on a fixed-delay schedule, dispatches per-file
   ingest for changed files, and emits per-cycle heartbeats and
   commit-vertex catch-up.

   Service shape (matches futon3c.portfolio_inference.scheduler):
     start!  — start the watcher loop with the given options
     stop!   — stop and clear state
     status  — current state snapshot
     tick!   — fire one cycle on demand (manual)

   Ported from /home/joe/code/futon3/scripts/multi_watcher.clj
   (bb script + clojure.main wrapper). bb-isms replaced; the per-file
   ingest call is now a direct function call into
   futon3c.watcher.file-ingest (no subprocess); commit-vertex live
   ingestion uses futon3c.watcher.commit-ingest. WatchService mode is
   not ported in v0 — poll-mode only. See E-live-means-live for full
   migration plan."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.set]
            [babashka.http-client :as http]
            [clojure.walk :as walk]
            [cheshire.core :as json]
            [futon3c.cyder :as cyder]
            [futon3c.file-change.journal :as file-change-journal]
            [futon3c.file-change.shadow-consumer :as file-change-shadow]
            [futon3c.file-change.shadow-ledger :as shadow-ledger]
            [futon3c.file-change.settlement-consumer :as settlement-consumer]
            [futon3c.cascade.giraffe-transitions :as giraffe-transitions]
            [futon3c.giraffe.run :as giraffe-run]
            [futon3c.transport.ws.invoke :as ws-invoke]
            [futon3c.watcher.commit-ingest :as commit-ingest]
            [futon3c.watcher.file-ingest :as file-ingest]
            [futon3c.watcher.freshness :as freshness]
            [futon3c.watcher.pattern-index :as pattern-index]
            [futon3c.watcher.roots :as roots]
            [futon3.inbox-zero.watcher :as inbox-zero])
  (:import [java.time Instant]
           [java.nio.channels FileChannel OverlappingFileLockException]
           [java.nio.file Files Paths StandardOpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.util Date]
           [java.util.concurrent
            Executors ScheduledExecutorService TimeUnit]))

(def FUTON1A   (or (System/getenv "FUTON_SUBSTRATE_URL")
                   (System/getenv "FUTON1A_URL") "http://localhost:7071"))
(def PENHOLDER (or (System/getenv "FUTON1A_PENHOLDER") "api"))

(def WATCHED-EXTS #{"clj" "cljs" "cljc" "el" "py" "flexiarg" "multiarg" "md"})
(def NOISE-PATTERN
  ;; In sync with futon3c.watcher.file-ingest/excluded-dir-re, including the installation-scoped
  ;; FUTON3C_WATCH_EXCLUDE_DIRS extra (mfuton sets data,home so the watcher skips runtime data +
  ;; evolver scratch incl its own logs). Do NOT bake /home/ or /data/ into the base list — Joe's
  ;; futon checkouts live under /home/joe/code and would be wholly excluded.
  (re-pattern
   (str "/\\.(git|cpcache|shadow-cljs|lsp|clj-kondo|pytest_cache|venv[^/]*|lake|state)/|/node_modules/|/target/|/out/|/__pycache__/"
        (when-let [dirs (some-> (System/getenv "FUTON3C_WATCH_EXCLUDE_DIRS") str/trim not-empty)]
          (let [names (->> (str/split dirs #",") (map str/trim) (remove str/blank?))]
            (when (seq names)
              (str "|/(" (str/join "|" (map #(java.util.regex.Pattern/quote %) names)) ")/")))))))

(def VERTEX-TYPES ["code/v05/namespace" "code/v05/var" "code/v05/test"])
(def RENAMED-LINK-TYPE "edge/renamed-to")

(def ^:private mission-doc-pattern
  #"/holes/(?:missions/)?M-[^/]+\.md$")

(def ^:private mission-doc-stem-pattern
  ;; Scope-lane stem extraction — missions (M-), excursions (E-) AND campaigns (C-),
  ;; under holes/ optionally nested in missions//excursions//campaigns/.  Campaigns were
  ;; absent, so their scope-surface drifted (never enqueued for reingest on doc-land).
  #"(?:^|/)holes/(?:missions/|excursions/|campaigns/)?((?:M|E|C)-[^/]+)\.md$")

(def ^:private excursion-doc-pattern
  #"/holes/(?:missions/|excursions/)?E-[^/]+\.md$")

(def ^:private campaign-doc-pattern
  #"/holes/(?:campaigns/)?C-[^/]+\.md$")

(declare !state)
(declare mission-maintenance-status ensure-mission-maintenance-drainer!)

;; Scope lane: the watcher hot path only enqueues mission stems. The reingest
;; work runs off-cycle on a separate scheduled drainer thread. Detection shells
;; to futon6's Python detector; ingestion reuses the already-loaded futon3c
;; mission-scope ingest namespace in-process.
(def ^:private scope-lane-env "FUTON3C_WATCHER_SCOPE_LANE")

;; In-process override for the scope-lane gate (Joe, 2026-09-17: the lane
;; should be BINDABLE, not env-only). nil = defer to the env default, true =
;; on, false = off regardless of the env. Set only through arm-scope-lane! /
;; disarm-scope-lane! / reset-scope-lane-override!, so a change is deliberate
;; and starts (or stops) the maintenance drainer with it.
(defonce ^:private !scope-lane-override (atom nil))

(defn- env-scope-lane-enabled? []
  (contains? #{"1" "true" "yes" "on"}
             (some-> (System/getenv scope-lane-env) str/lower-case)))

(defn scope-lane-enabled?
  "Truthy gate for watcher-integrated mission-scope reingest. An explicit
   in-process override (arm-scope-lane!/disarm-scope-lane!) wins; otherwise
   the env default FUTON3C_WATCHER_SCOPE_LANE decides. The CODE default is
   OFF, so a bare test or CLI JVM never runs the lane; the zone serving
   profile turns it ON in scripts/dev-zone-env (Joe 2026-09-17: the watcher
   keeps substrate-2 up to date, and that is configuration, not an operator
   step to remember at each restart)."
  []
  (if-some [override @!scope-lane-override]
    (boolean override)
    (env-scope-lane-enabled?)))

(defn arm-scope-lane!
  "Arm the mission-scope lane IN-PROCESS (the env-var alternative is a JVM
   restart). Idempotent; ensures the maintenance drainer is running."
  []
  (reset! !scope-lane-override true)
  (ensure-mission-maintenance-drainer!)
  (mission-maintenance-status))

(defn disarm-scope-lane!
  "Turn the scope lane OFF in-process and stop the maintenance drainer.
   Idempotent. This sets the override to FALSE rather than clearing it,
   because the env default is now ON (scripts/dev-zone-env, 2026-09-17):
   clearing the override would defer to that default and disarming would do
   nothing, leaving a restart as the only way to stop the lane during an
   incident. Use `reset-scope-lane-override!` to go back to the env default."
  []
  (reset! !scope-lane-override false)
  (ensure-mission-maintenance-drainer!)
  (mission-maintenance-status))

(defn reset-scope-lane-override!
  "Drop the in-process override so the gate follows the env default again."
  []
  (reset! !scope-lane-override nil)
  (ensure-mission-maintenance-drainer!)
  (mission-maintenance-status))
(def ^:private maintenance-drain-interval-ms 1000)
(def ^:private maintenance-debounce-ms 2000)
(def ^:private maintenance-recent-limit 20)
(def ^:private futon6-root "/home/joe/code/futon6")
(def ^:private mission-scope-tree-dir "/home/joe/code/futon6/data/mission-scope-trees")

(defonce !pending-missions (atom {}))

;; Per-doc cooldown (2026-12-04). E-interpret-at-the-click (147 KB, 171
;; scopes) was saved every few minutes and this lane re-ingested it on each
;; save, 90-160 s a run, keeping futon1b's query permits busy. A doc's runs
;; now START at least this far apart; saves in between stay pending, so the
;; last one still lands.
(def ^:private scope-lane-min-interval-ms
  (or (some-> (System/getenv "FUTON3C_SCOPE_LANE_MIN_INTERVAL_MS")
              str/trim not-empty parse-long)
      (* 30 60 1000)))

(defonce ^:private !scope-lane-last-start (atom {})) ;; stem -> ms of last run start

;; Single-flight latch for the scope-lane reingest. A reingest runs on a future
;; whose deref times out at `maintenance-run-timeout-ms`, but `future-cancel`
;; can't interrupt a thread spinning in a native RocksDB scan — so a timed-out
;; run keeps grinding a core as a zombie. This latch is set true while a run is
;; in flight and cleared from the future's own `finally` (i.e. when it ACTUALLY
;; finishes, now bounded by the futon1a query `:timeout`), so the drainer won't
;; pile a second runaway on top of one that's still alive.
(defonce ^:private !maintenance-inflight (atom false))

(defonce !mission-maintenance
  (atom {:executor nil
         :started-at nil
         :last-drain-at nil
         :last-enqueue nil
         :last-run nil
         :last-error nil
         :runs-completed 0
         :recent-runs []}))

;; ---------- HTTP write surface ----------

(defn directed-endpoints [hx-type endpoints]
  (if (and (#{"code/v05/watcher-event" RENAMED-LINK-TYPE} hx-type)
           (= 2 (count endpoints)))
    (conj (vec endpoints) (str "dir:" (first endpoints) "→" (second endpoints)))
    endpoints))

(def ^:private store-timeout-ms
  "Timeouts sized to the MEASURED store, not to hope. E-apm-A3-ingest-efficiency
   measures ~3 s/doc and a pattern carries ~15 documents, so the old 10 s POST /
   15 s GET were below the cost of the work they were waiting for -- which is why
   timeouts were the normal case rather than the exception."
  60000)

(defn post-hyperedge!
  "Write a hyperedge. `opts` may carry `{:encoding :edn}`.

   JSON is the default because it matches the watcher's own writes, whose props
   are string-valued anyway. It is the WRONG encoding for anything that must
   ROUND-TRIP, because JSON has no keyword type: props read out of the store as
   EDN and re-posted as JSON come back as strings. `:attachment-status
   :reviewed` landed as \"reviewed\", and peripheral/memory_recall.clj:45 tests
   `(not= :reviewed attachment-status)` -- so a repointed attachment would have
   been dropped from every recall while still looking present in the store.
   Repoints therefore post EDN; futon1b_server.clj parse-payload reads EDN
   whenever the Content-Type is not JSON."
  [hx-type endpoints labels & [props opts]]
  (let [endpoints (directed-endpoints hx-type endpoints)
        edn? (= :edn (:encoding opts))
        k (if edn? keyword identity)
        payload (cond-> {(k "hx/type") hx-type (k "hx/endpoints") endpoints}
                  (seq labels) (assoc (k "hx/labels") labels)
                  props (assoc (k "hx/props") props))]
    (try
      (let [resp (http/post (str FUTON1A "/api/alpha/hyperedge")
                            {:headers {"Content-Type" (if edn?
                                                        "application/edn"
                                                        "application/json")
                                       "X-Penholder" PENHOLDER}
                             :body (if edn?
                                     (pr-str payload)
                                     (json/generate-string payload))
                             :timeout store-timeout-ms
                             :throw false})
            ok? (= 200 (:status resp))]
        ;; dual-write leg (reindex-not-port): no-op unless
        ;; file-ingest/!futon1b-url is set.
        (when ok?
          (file-ingest/post-futon1b! {:hx-type hx-type :endpoints endpoints
                                      :labels labels :props props}))
        (cond-> {:ok? ok?}
          (not ok?) (assoc :status (:status resp)
                           :body (some-> (:body resp) str (subs 0 (min 300 (count (str (:body resp)))))))))
      ;; Carry the cause. Swallowing it meant a caller could only ever report
      ;; "write failed", which is indistinguishable between a refused penholder,
      ;; a timeout and a malformed body -- three failures with three different
      ;; repairs.
      (catch Exception e {:ok? false :error (.getMessage e)
                          :exception (.getName (class e))}))))

(defn http-get-edn [url]
  (let [resp (http/get url {:headers {"X-Penholder" PENHOLDER}
                            :throw false
                            :timeout 5000})]
    (if (= 200 (:status resp))
      (edn/read-string (:body resp))
      (throw (ex-info "HTTP non-200"
                      {:url url :status (:status resp) :body (:body resp)})))))

;; ---------- mission-scope D1.1 auto-maintenance ----------

(defn- now-ms []
  (System/currentTimeMillis))

(defn- mission-stem-from-path [path]
  (or (some->> (str path)
               (re-find mission-doc-stem-pattern)
               second)
      (when (file-ingest/ticket-doc-path? path)
        (-> (str path) (str/replace "\\" "/")
            (str/split #"/") last (str/replace #"\.md$" "")))))

(defn- trim-recent-runs [runs]
  (vec (take-last maintenance-recent-limit runs)))

(defn- notify-maintenance-failure! [{:keys [stem message]}]
  (try
    (-> (ProcessBuilder.
         ["notify-send"
          "--urgency" "normal"
          "futon3c mission-scope maintenance"
          (str stem ": " message)])
        .start
        (.waitFor 2000 TimeUnit/MILLISECONDS))
    true
    (catch Throwable _ false)))

;; Hard upper bound on a single scope-lane run, so a slow detector or blocked
;; ingest can't wedge the drainer thread. The run executes on a future; on
;; timeout we log + notify and move on.
(def ^:private maintenance-run-timeout-ms 180000)

(defn- maintenance-summary [report]
  (when (map? report)
    (select-keys report
                 [:mission :path :binders :binder-count :detected-json
                  :record-refresh :broadcast? :detector-ms :ingest-ms])))

(defn- mission-scope-tree-path [stem]
  (str mission-scope-tree-dir "/" stem ".json"))

(defn- detect-mission-scopes! [path]
  (let [started (now-ms)
        {:keys [exit out err]} (sh/sh "python3" "scripts/mission_scope_detect.py" path
                                      :dir futon6-root)]
    (when-not (zero? exit)
      (throw (ex-info "mission scope detector failed"
                      {:path path :exit exit :out out :err err})))
    {:exit exit
     :out out
     :duration-ms (- (now-ms) started)}))

(defn- scope-tree-binders [stem]
  (let [path (mission-scope-tree-path stem)
        data (json/parse-string (slurp path) true)
        ;; parse-string keywordizes, so these keys are keywords; binder
        ;; names are strings everywhere downstream (cf. mission-scope-ingest).
        by-count (->> data :scope-count-by-binder-type keys (map name))
        by-scope (->> (:scope-hyperedges data)
                      (keep :binder-type)
                      distinct)]
    (->> (or (seq by-count) by-scope)
         (remove str/blank?)
         sort
         vec)))

(defn- ingest-scope-binder! [stem binder]
  (with-out-str
    ((requiring-resolve 'futon3c.scripts.mission-scope-ingest/-main)
     "--binder" binder stem)))

(defn- broadcast-mission-scopes-updated! [stem]
  (ws-invoke/broadcast-frame!
   {"type" "mission_scopes_updated"
    "mission" stem})
  true)

(defn- refresh-mission-record!
  "Refresh the machine's mission-entity record (status, provenance, sha256)
   for one landed mission doc, through futon2's single record writer
   (futon2.aif.mission-registry/upsert-mission-record!). The futon3c watcher
   keeps substrate-2 up to date (Joe 2026-09-17): a scope reingest that did
   not also refresh the record would leave the machine reading a stale
   status after every mission-doc land. futon2 lives on this JVM's classpath
   (the WM runs in-process); if it cannot resolve, the failure is reported
   in the lane's report — never swallowed.

   Only MISSION docs have a record to refresh. The lane's stem pattern
   deliberately also admits excursions and campaigns, and futon2's registry
   admits only `holes/missions/M-*.md`, so every E-/C- land would otherwise
   come back `:path-not-admitted` and be filed as an error forever. A doc
   that was never in the mission registry is `:not-applicable`, not a
   failure; keeping the two apart is what lets a real `:error` mean
   something."
  [stem path]
  (if-not (some-> stem (str/starts-with? "M-"))
    {:status :not-applicable :reason :not-a-mission-doc :stem stem}
    (try
      (let [upsert (requiring-resolve 'futon2.aif.mission-registry/upsert-mission-record!)]
        (upsert {:path path}))
      (catch Throwable t
        {:status :error :message (.getMessage t)
         :exception (.getName (class t))}))))

(defn reingest-mission-scopes!
  "Refresh the mission's substrate-2 RECORD (status/provenance/sha256), then
   run the same scope-lane mechanics as scripts/mission-scope-reingest.sh:
   re-detect with futon6 Python, ingest each binder in-process through the
   Drawbridge-safe mission-scope ingest entry point, then broadcast an update
   frame for Emacs-side refreshers."
  [{:keys [stem path]}]
  ;; the record refresh goes FIRST: it is one cheap upsert, and at the end it
  ;; was lost whenever the scope work below blew the 180 s maintenance cap
  ;; (2026-09-30 03:20, M-self-documenting-stack stayed stale and a WM click
  ;; re-selected finished work)
  (let [record (refresh-mission-record! stem path)
        detected (detect-mission-scopes! path)
        binders (scope-tree-binders stem)
        ingest-start (now-ms)
        binder-reports (mapv (fn [binder]
                               {:binder binder
                                :out (ingest-scope-binder! stem binder)})
                             binders)
        ingest-ms (- (now-ms) ingest-start)
        broadcast? (broadcast-mission-scopes-updated! stem)]
    {:mission stem
     :path path
     :detected-json (mission-scope-tree-path stem)
     :binders binders
     :binder-count (count binders)
     :binder-reports binder-reports
     :record-refresh record
     :broadcast? broadcast?
     :detector-ms (:duration-ms detected)
     :ingest-ms ingest-ms}))

(defn- enqueue-mission-maintenance! [path]
  (when (and (scope-lane-enabled?)
             (string? path)
             (.exists (io/file path)))
    (when-let [stem (mission-stem-from-path path)]
      (let [t (now-ms)]
        (swap! !pending-missions
               (fn [pending]
                 (update pending stem
                         (fn [old]
                           {:stem stem
                            :path path
                            :queued-at (or (:queued-at old) t)
                            :last-seen-at t
                            :count (inc (long (or (:count old) 0)))}))))
        (swap! !mission-maintenance
               assoc
               :last-enqueue {:stem stem :path path :at (str (Instant/ofEpochMilli t))}
               :last-error nil)
        (println (format "[mission-scope-lane enqueue] %s path=%s" stem path))
        stem))))

(defn- run-mission-maintenance!
  "Run scope-lane reingest for one mission. Executes on a bounded future so a
   slow detector or blocked ingest can't wedge the drainer thread; on timeout
   we log + notify and move on. Runs on the drainer thread, off the watcher
   cycle."
  [{:keys [stem path queued-at last-seen-at count]}]
  (let [started (now-ms)
        _ (swap! !scope-lane-last-start assoc stem started)
        _ (reset! !maintenance-inflight true)
        fut (future
              (try
                {:report (reingest-mission-scopes! {:stem stem :path path})}
                (catch Throwable t {:throwable (or (.getMessage t) (str t))})
                ;; Cleared only when the run TRULY ends (not on deref timeout),
                ;; so a zombie scan still holds the single-flight latch.
                (finally (reset! !maintenance-inflight false))))
        outcome (deref fut maintenance-run-timeout-ms ::timeout)
        finished (now-ms)
        base {:stem stem
              :path path
              :queued-at (some-> queued-at Instant/ofEpochMilli str)
              :last-seen-at (some-> last-seen-at Instant/ofEpochMilli str)
              :edit-count count
              :started-at (str (Instant/ofEpochMilli started))
              :finished-at (str (Instant/ofEpochMilli finished))
              :duration-ms (- finished started)}
        record-failure! (fn [failure]
                          (swap! !mission-maintenance
                                 (fn [s]
                                   (-> s
                                       (assoc :last-run failure :last-error failure)
                                       (update :recent-runs #(trim-recent-runs (conj (vec %) failure))))))
                          (notify-maintenance-failure! {:stem stem :message (:message failure)}))]
    (cond
      (= outcome ::timeout)
      (let [failure (assoc base :status :timeout
                           :message (format "scope lane exceeded %dms"
                                            maintenance-run-timeout-ms))]
        (future-cancel fut)
        (record-failure! failure)
        (binding [*out* *err*]
          (println (format "[mission-scope-lane timeout] %s after %dms"
                           stem (- finished started))))
        failure)

      (:throwable outcome)
      (let [failure (assoc base :status :error :message (:throwable outcome))]
        (record-failure! failure)
        (binding [*out* *err*]
          (println (format "[mission-scope-lane error] %s %s" stem (:throwable outcome))))
        failure)

      :else
      (let [summary (maintenance-summary (:report outcome))
            run (assoc base :status :ok :summary summary)]
        (swap! !mission-maintenance
               (fn [s]
                 (-> s
                     (assoc :last-run run :last-error nil)
                     (update :runs-completed (fnil inc 0))
                     (update :recent-runs #(trim-recent-runs (conj (vec %) run))))))
        (println (format "[mission-scope-lane run] %s ok summary=%s" stem (pr-str summary)))
        run))))

(defn- ready-maintenance-entries
  ([t pending] (ready-maintenance-entries t pending {}))
  ([t pending last-start]
   (->> pending
       vals
       (filter #(>= (- t (:last-seen-at %)) maintenance-debounce-ms))
       (filter #(if-let [s (get last-start (:stem %))]
                  (>= (- t s) scope-lane-min-interval-ms)
                  true))
       (sort-by :last-seen-at)
       vec)))

(defn- drain-mission-maintenance! []
  (let [t (now-ms)
        ready (ready-maintenance-entries t @!pending-missions @!scope-lane-last-start)]
    (swap! !mission-maintenance assoc :last-drain-at (str (Instant/ofEpochMilli t)))
    (if (and (seq ready) @!maintenance-inflight)
      ;; A prior reingest is still alive (possibly a zombie past its deref
      ;; timeout). Leave `ready` in pending and retry next tick (~1s) rather
      ;; than launching an overlapping run.
      (println "[mission-scope-lane drain skip] reingest still in flight; deferring")
      ;; `:while` stops claiming the moment a run goes long (sets the latch and
      ;; times out), so we never dissoc an entry we won't actually process.
      (doseq [{:keys [stem] :as entry} ready
              :while (not @!maintenance-inflight)]
        (let [claimed? (atom false)]
          (swap! !pending-missions
                 (fn [pending]
                   (if (= entry (get pending stem))
                     (do (reset! claimed? true)
                         (dissoc pending stem))
                     pending)))
          (when @claimed?
            (run-mission-maintenance! entry)))))))

(declare stop-mission-maintenance-drainer!)

(defn ensure-mission-maintenance-drainer!
  "Start the debounced mission-scope lane drainer when the env gate is enabled.
   Idempotent; safe to call after Drawbridge load-file."
  []
  (if-not (scope-lane-enabled?)
    (do
      (when (:executor @!mission-maintenance)
        (stop-mission-maintenance-drainer!))
      (swap! !mission-maintenance assoc :last-error nil))
    (let [existing (:executor @!mission-maintenance)]
      (when (or (nil? existing)
                (.isShutdown ^ScheduledExecutorService existing))
        (let [executor (Executors/newSingleThreadScheduledExecutor
                        (reify java.util.concurrent.ThreadFactory
                          (newThread [_ r]
                            (doto (Thread. r "futon3c-mission-scope-maintenance")
                              (.setDaemon true)))))
              task #(try
                      (#'drain-mission-maintenance!)
                      (catch Throwable t
                        (let [failure {:at (str (Instant/now))
                                       :message (.getMessage t)}]
                          (swap! !mission-maintenance assoc :last-error failure)
                          (notify-maintenance-failure!
                           {:stem "drainer" :message (:message failure)})
                          (binding [*out* *err*]
                            (println "[mission-scope-lane drainer] uncaught:"
                                     (.getMessage t))))))]
          (.scheduleWithFixedDelay executor task
                                   maintenance-drain-interval-ms
                                   maintenance-drain-interval-ms
                                   TimeUnit/MILLISECONDS)
          (swap! !mission-maintenance
                 assoc
                 :executor executor
                 :started-at (str (Instant/now))
                 :last-error nil)
          (println (format "[mission-scope-lane] drainer started interval-ms=%d debounce-ms=%d"
                           maintenance-drain-interval-ms maintenance-debounce-ms))))))
  (let [s @!mission-maintenance]
    (-> s
        (dissoc :executor)
        (assoc :running? (some? (:executor s))
               :enabled? (scope-lane-enabled?)
               :pending (vec (vals @!pending-missions))))))

(defn stop-mission-maintenance-drainer! []
  (when-let [^ScheduledExecutorService ex (:executor @!mission-maintenance)]
    (.shutdownNow ex)
    (.awaitTermination ex 2 TimeUnit/SECONDS))
  (swap! !mission-maintenance assoc :executor nil)
  nil)

(defn mission-maintenance-status []
  (let [s @!mission-maintenance
        ex (:executor s)]
    (-> s
        (dissoc :executor)
        (assoc :running? (and (some? ex)
                              (not (.isShutdown ^ScheduledExecutorService ex)))
               :enabled? (scope-lane-enabled?)
               :pending (vec (vals @!pending-missions))
               :pending-count (count @!pending-missions)
               :debounce-ms maintenance-debounce-ms
               :interval-ms maintenance-drain-interval-ms))))

(defn- type-str [x]
  (cond
    (keyword? x) (if (namespace x)
                   (str (namespace x) "/" (name x))
                   (name x))
    (string? x) x
    :else (str x)))

(def ^:private canonical-pattern-facets
  ["conclusion" "context" "if" "however" "then" "because" "next-steps"])

(declare file-ext)

(defn flexiarg-pattern-id
  "Derive the qualified pattern id from a library flexiarg path, including
   families with nested directories. Returns nil for every other path."
  [path]
  (second (re-find #"(?:^|/)library/(.+)\.flexiarg$" (str path))))

(defn pattern-source-file?
  "True for either declaration-based pattern source extension. Identity still
   comes from declarations, never from this predicate or the pathname."
  [path]
  (contains? #{"flexiarg" "multiarg"} (file-ext (str path))))

(defn declaration-manifest
  "Return every pattern id declared by PATH. Parsing failures propagate so a
   cycle cannot replace a usable prior manifest with incomplete knowledge."
  [path]
  (when (pattern-source-file? path)
    (->> (:vars (file-ingest/collect-file path))
         (map :pattern/id)
         (remove nil?)
         distinct
         sort
         vec)))

(defn fetch-pattern-relations
  [entity-id]
  (let [url (str FUTON1A "/api/alpha/relations?from="
                 (java.net.URLEncoder/encode entity-id "UTF-8")
                 "&limit=100")]
    (vec (or (:relations (http-get-edn url)) []))))

(declare retract-documents!)

(defn fetch-attachment-hyperedges
  "Fetch memory attachment hyperedges naming a pattern endpoint."
  [pattern-id]
  (let [url (str FUTON1A "/api/alpha/hyperedges?end="
                 (java.net.URLEncoder/encode pattern-id "UTF-8")
                 "&limit=50")]
    (->> (or (:hyperedges (http-get-edn url)) [])
         (filter #(= "memory/assert" (type-str (:hx/type %))))
         vec)))

(defn- replace-exact
  [form old-id new-id]
  (walk/postwalk #(if (= old-id %) new-id %) form))

(defn- contains-exact?
  [form target]
  (let [found? (volatile! false)]
    (walk/postwalk (fn [x]
                     (when (= target x) (vreset! found? true))
                     x)
                   form)
    @found?))

(defn- verified-attachment-replacement?
  [expected actual old-id]
  (and (= (type-str (:hx/type expected)) (type-str (:hx/type actual)))
       (= (:hx/endpoints expected) (:hx/endpoints actual))
       (= (:hx/props expected) (:hx/props actual))
       (not (contains-exact? actual old-id))))

(defn- post-replacement!
  "Post one replacement edge, retrying the store's transient rebuild refusal.

   The substrate rebuilds its memory-projection index under a watermark taken
   after quiescence, and refuses with 503 :memory-projection-source-moved-after-
   quiescence when a concurrent write moves that watermark mid-build
   (futon1b_graph.clj). A repoint of 40+ edges is exactly the traffic that
   provokes it, and it is a race, not a bad write: the same call succeeds
   moments later. Replacement writes are idempotent -- hx/id derives from the
   endpoint set, so a re-post of one that already landed is a no-op -- so
   retrying is safe. Only 503 is retried; a 403 or a malformed body would fail
   identically every time and must surface at once."
  [replacement]
  (loop [attempt 1]
    (let [posted (post-hyperedge! (type-str (:hx/type replacement))
                                  (:hx/endpoints replacement)
                                  (:hx/labels replacement)
                                  (:hx/props replacement)
                                  {:encoding :edn})]
      (if (or (:ok? posted) (not= 503 (:status posted)) (>= attempt 5))
        posted
        (do (Thread/sleep (* 2000 attempt))
            (recur (inc attempt)))))))

(defn repoint-pattern-attachments!
  "Create and verify replacement memory attachments before atomically
   retracting the stale edge documents. Every exact occurrence of the old
   pattern id is replaced, including nested review history."
  [old-id new-id]
  (if (= old-id new-id)
    {:ok true :count 0 :old-pattern-id old-id :new-pattern-id new-id}
    (let [stale (fetch-attachment-hyperedges old-id)
          replacements (mapv #(replace-exact % old-id new-id) stale)]
      (doseq [replacement replacements]
        ;; EDN, not JSON: these props were READ from the store, so every value
        ;; type in them has to survive the round trip or the verification below
        ;; can never pass -- and if the verification were loosened instead, the
        ;; edge would land with :reviewed silently downgraded to "reviewed".
        (let [posted (post-replacement! replacement)]
          (when-not (:ok? posted)
            (throw (ex-info "replacement memory attachment write failed; stale edge retained"
                            {:old-pattern-id old-id :new-pattern-id new-id
                             :failed-edge-id (:hx/id replacement)
                             :cause (dissoc posted :ok?)
                             :old-edge-ids (mapv :hx/id stale)})))
          (let [landed (fetch-attachment-hyperedges new-id)]
            (when-not (some #(verified-attachment-replacement?
                              replacement % old-id)
                            landed)
              (throw (ex-info "replacement memory attachment did not verify; stale edge retained"
                              {:old-pattern-id old-id :new-pattern-id new-id
                               :old-edge-ids (mapv :hx/id stale)}))))))
      (when (seq stale)
        (retract-documents! (mapv #(hash-map :table :hyperedges :id (:hx/id %))
                                  stale)))
      {:ok true :count (count stale)
       :old-pattern-id old-id :new-pattern-id new-id})))

(defn fetch-pattern-entity-ids
  "Resolve canonical names to their stored IDs while retaining name-shaped IDs.
   The latter are included because legacy pattern hyperedges could mint a
   same-name entity alongside the UUID-backed canonical record.

   THROWS on a transport failure rather than returning fewer names. Returning []
   for \"I could not ask\" is indistinguishable from \"nothing is there\", and
   retract-flexiarg! reads an empty result as `done` -- so a slow store used to
   end the retraction loop early and report success with rows still standing.
   Measured 2026-08-17: 16 of 31 retractions silently no-opped that way."
  ([names]
   (fetch-pattern-entity-ids names ["pattern/library" "pattern/specification"
                                    "pattern/argument" "pattern/clause"]))
  ([names entity-types]
   (let [names (vec names)
         fetch-page (fn [entity-type after]
                     (let [url (str FUTON1A "/api/alpha/entities?type="
                                    (java.net.URLEncoder/encode entity-type "UTF-8")
                                    "&limit=5000"
                                    (when after
                                      (str "&after="
                                           (java.net.URLEncoder/encode after "UTF-8"))))]
                       (try
                         (let [resp (http/get url {:headers {"X-Penholder" PENHOLDER}
                                                   :throw false
                                                   :timeout store-timeout-ms})]
                           (when-not (= 200 (:status resp))
                             (throw (ex-info "cannot list pattern entities: store refused query"
                                             {:outcome :unknown :entity-type entity-type
                                              :status (:status resp) :body (:body resp)})))
                           (edn/read-string (:body resp)))
                         (catch Exception e
                           (if (= :unknown (:outcome (ex-data e)))
                             (throw e)
                             (throw (ex-info "cannot list pattern entities: store unreachable"
                                             {:outcome :unknown :entity-type entity-type
                                              :cause (.getMessage e)})))))))
         fetch-type (fn [entity-type]
                     (loop [after nil pages 0 accumulated []]
                       (when (>= pages 100)
                         (throw (ex-info "pattern entity listing exceeded page limit"
                                         {:outcome :unknown :entity-type entity-type
                                          :pages pages})))
                       (let [{:keys [entities next-cursor]} (fetch-page entity-type after)
                             accumulated' (into accumulated entities)]
                         (if next-cursor
                           (recur next-cursor (inc pages) accumulated')
                           accumulated'))))]
     (->> entity-types
         (mapcat (fn [entity-type]
                   (let [entities (fetch-type entity-type)]
                     (mapcat
                      (fn [entity-name]
                        (when-let [resolved
                                   (->> entities
                                        (filter #(or (= entity-name (:entity/id %))
                                                     (= entity-name (:entity/name %))
                                                     (= entity-name (:entity/external-id %))))
                                        (sort-by (fn [entity]
                                                   [(if (= entity-name (:entity/id entity)) 0 1)
                                                    (if (= entity-name (:entity/name entity)) 0 1)
                                                    (str (:entity/id entity))]))
                                        first
                                        :entity/id)]
                          [entity-name resolved]))
                      names))))
         distinct
         vec))))

(defn retract-documents!
  "Atomically retract derived documents. THREE outcomes, not two.

   A timeout means the CLIENT stopped waiting; it says nothing about whether the
   store did the work. Reporting it as failure is a lie in the dangerous
   direction -- the caller retries a completed retraction, or reports a repair
   that did not happen. Observed 2026-08-17: a retraction reported
   \"request timed out\" and the row was gone (1345 -> 1344 rows).

     :retracted  200 + :ok        -- done
     :refused    a non-200 reply  -- definitely did not happen, safe to retry
     :unknown    timeout/transport -- MAY have happened; VERIFY before retrying"
  [documents]
  (let [payload {:documents (vec documents)}
        resp (try
               (http/post (str FUTON1A "/api/alpha/documents/retract")
                          {:headers {"Content-Type" "application/edn"
                                     "X-Penholder" PENHOLDER}
                           :body (pr-str payload)
                           :throw false
                           :timeout store-timeout-ms})
               (catch Exception e
                 (throw (ex-info "pattern document retraction OUTCOME UNKNOWN -- the client timed out, the store may have applied it; re-query before retrying"
                                 {:outcome :unknown
                                  :document-count (count documents)
                                  :document-ids (mapv :id documents)
                                  :cause (.getMessage e)}))))
        body (when (string? (:body resp))
               (try (edn/read-string (:body resp))
                    (catch Exception _ (:body resp))))]
    (if (and (= 200 (:status resp)) (:ok body))
      (assoc body :outcome :retracted)
      (throw (ex-info "pattern document retraction refused by the store"
                      {:outcome :refused
                       :status (:status resp) :body body
                       :document-count (count documents)})))))

(defn retract-pattern-id!
  "Retract one explicitly declared pattern id, its canonical clauses, and its owned
   pattern/has-* relations in verified atomic batches. The canonical entity
   IDs equal their names, so retract them directly and rely on the substrate's
   indexed post-commit verification. Then drain UUID-backed legacy duplicates
   with one type-scoped listing per pass. Legacy hyperedges minted duplicate
   pattern entities, not clause entities, so only the pattern name needs this
   discovery pass."
  [pattern-id]
  (let [entity-names (cons pattern-id
                           (map #(str pattern-id "/" %) canonical-pattern-facets))
        relations (->> (fetch-pattern-relations pattern-id)
                       (filter #(str/starts-with?
                                 (type-str (:relation/type %))
                                 "pattern/has-"))
                       (keep :relation/id)
                       distinct)
        canonical-documents (concat
                             (map #(hash-map :table :entities :id %) entity-names)
                             (map #(hash-map :table :relations :id %) relations))
        canonical-result (retract-documents! canonical-documents)]
    (loop [batch 1 total (:count canonical-result)]
      (let [entity-ids (fetch-pattern-entity-ids [pattern-id]
                                                 ["pattern/library"
                                                  "pattern/specification"
                                                  "pattern/argument"])]
        (if (empty? entity-ids)
          {:ok true :count total :batches batch :pattern-id pattern-id}
          (do
            (when (>= batch 4)
              (throw (ex-info "pattern duplicates remain after retraction limit"
                              {:pattern-id pattern-id
                               :entity-ids entity-ids})))
            (let [pattern-ids (->> entity-ids
                                   (filter #(or (= pattern-id %)
                                                (not (str/includes? % "/"))))
                                   (cons pattern-id)
                                   distinct)
                  relations (->> pattern-ids
                                 (mapcat fetch-pattern-relations)
                                 (filter #(str/starts-with?
                                           (type-str (:relation/type %))
                                           "pattern/has-"))
                                 (keep :relation/id)
                                 distinct)
                  documents (concat
                             (map #(hash-map :table :entities :id %) entity-ids)
                             (map #(hash-map :table :relations :id %) relations))
                  result (retract-documents! documents)]
              (recur (inc batch) (+ total (:count result))))))))))

(defn retract-flexiarg!
  "Backward-compatible single-pattern path entry point. New lifecycle code
   consumes declaration manifests and calls retract-pattern-id! directly."
  [path]
  (let [pattern-id (or (flexiarg-pattern-id path)
                       (throw (ex-info "not a library flexiarg path" {:path path})))]
    (retract-pattern-id! pattern-id)))

(defn retract-declaration-manifest!
  "Retract exactly the explicitly declared pattern IDs in MANIFEST."
  [manifest]
  (reduce (fn [acc pattern-id]
            (let [result (retract-pattern-id! pattern-id)]
              (-> acc
                  (update :patterns inc)
                  (update :documents + (:count result 0))
                  (update :results conj result))))
          {:ok true :patterns 0 :documents 0 :results []}
          manifest))

(defn- prop-get [h k]
  (let [props (:hx/props h)
        ks (cond
             (keyword? k) [k (name k)]
             (string? k) [k (keyword k)]
             :else [k])]
    (some #(when (contains? props %) (get props %)) ks)))

(defn- real-endpoints [h]
  (vec (remove #(str/starts-with? % "dir:") (:hx/endpoints h))))

(defn fetch-of-type
  ([hx-type label] (fetch-of-type hx-type label nil))
  ([hx-type label source-file]
   (let [query (cond-> (str FUTON1A "/api/alpha/hyperedges?type="
                            (java.net.URLEncoder/encode hx-type "UTF-8")
                            "&repo="
                            (java.net.URLEncoder/encode label "UTF-8")
                            "&include-total=false")
                 source-file
                 (str "&source-file="
                      (java.net.URLEncoder/encode source-file "UTF-8")))
         r (http-get-edn query)]
     (vec (or (:hyperedges r) [])))))

(defn source-file-vertices [label path]
  (->> VERTEX-TYPES
       (mapcat #(fetch-of-type % label path))
       vec))

(defn- primary-endpoint [h] (first (real-endpoints h)))

(defn- local-name [qname]
  (when (string? qname)
    (let [i (str/last-index-of qname "/")]
      (if (neg? i) qname (subs qname (inc i))))))

(defn- rename-pairing-key [h]
  (let [t (type-str (:hx/type h))]
    (case t
      "code/v05/var"       [t (local-name (prop-get h :var/qname))]
      "code/v05/test"      [t (local-name (prop-get h :test/qname))]
      "code/v05/namespace" [t :namespace]
      [t (primary-endpoint h)])))

(defn deterministic-rename-pairs [old-vertices new-vertices]
  (let [survivor-eps (clojure.set/intersection
                      (set (map primary-endpoint old-vertices))
                      (set (map primary-endpoint new-vertices)))
        old-left (remove #(survivor-eps (primary-endpoint %)) old-vertices)
        new-left (remove #(survivor-eps (primary-endpoint %)) new-vertices)
        old-by-key (group-by rename-pairing-key old-left)
        new-by-key (group-by rename-pairing-key new-left)]
    (vec
     (for [[k olds] old-by-key
           :let [news (get new-by-key k)]
           :when (and (= 1 (count olds)) (= 1 (count news)))]
       {:from (first olds) :to (first news)}))))

(defn reupsert-hyperedge! [h merged-props]
  (post-hyperedge! (type-str (:hx/type h))
                   (real-endpoints h)
                   (:hx/labels h)
                   merged-props))

(defn mark-vertices-stale! [vertices reason extra-props]
  (let [ts (System/currentTimeMillis)]
    (reduce (fn [acc h]
              (let [merged (merge (or (:hx/props h) {})
                                  {"edge/witness-stale" true
                                   "edge/witness-stale-ts" ts
                                   "edge/witness-stale-reason" reason}
                                  extra-props)
                    ok? (:ok? (reupsert-hyperedge! h merged))]
                (update acc (if ok? :written :failed) inc)))
            {:written 0 :failed 0}
            vertices)))

(defn emit-renamed-link!
  [{:keys [from to label from-path to-path hash from-label to-label]}]
  (post-hyperedge!
   RENAMED-LINK-TYPE
   [(primary-endpoint from) (primary-endpoint to)]
   (cond-> ["phase-4.6" label "renamed-to"]
     (and from-label to-label) (conj "cross-root"))
   (cond-> {"repo" label "phase" 4.6
            "from-file" from-path "to-file" to-path
            "hash" hash "ts" (System/currentTimeMillis)}
     from-label (assoc "from-repo" from-label)
     to-label (assoc "to-repo" to-label))))

;; ---------- file walk ----------

(defn- file-ext [^String path]
  (let [i (str/last-index-of path ".")]
    (when (and i (> i 0)) (subs path (inc i)))))

(defn watched? [path]
  (let [norm (str/replace (str path) "\\" "/")
        ext (file-ext (str path))
        nested-copy? (file-ingest/nested-holes-copy? norm)
        mission-doc? (and (not nested-copy?) (boolean (re-find mission-doc-pattern norm)))
        excursion-doc? (and (not nested-copy?) (boolean (re-find excursion-doc-pattern norm)))
        ticket-doc? (file-ingest/ticket-doc-path? norm)
        campaign-doc? (and (not nested-copy?) (boolean (re-find campaign-doc-pattern norm)))
        sorry-registry? (file-ingest/sorry-registry-path? norm)]
    (and (or (and ext (WATCHED-EXTS ext)) sorry-registry?)
         (not (re-find NOISE-PATTERN norm))
         (or sorry-registry?
             (not= ext "md")
             mission-doc?
             excursion-doc?
             ticket-doc?
             campaign-doc?))))

(defn excluded-tree-safe?
  "True when DIR contains no regular file accepted by `watched?`.

  This is the executable safety condition for every configured `:exclude`:
  pruning is valid only while this predicate remains true."
  [dir]
  (not-any? (fn [^java.io.File f]
              (and (.isFile f) (watched? (.getPath f))))
            (file-seq (java.io.File. (str dir)))))

(defn- mark-subtask!
  [subtask]
  (let [progress-at (Instant/now)]
    (swap! !state
           (fn [s]
             (if (map? s)
               (assoc s
                      :last-subtask subtask
                      :last-progress-at progress-at)
               s)))
    (cyder/touch! "multi-watcher")))

(defn noise-dir? [dir]
  (let [norm (str/replace (str dir) "\\" "/")]
    (boolean (re-find NOISE-PATTERN (str norm "/")))))

(defn- pruned-file-seq
  "Depth-first file traversal that never enters ignored directory trees.

  `watched?` still decides which files enter the snapshot; pruning here makes
  the same exclusion structural at traversal time, so polling a repository
  does not walk `.git`, virtualenv, `node_modules`, build-output, or cache
  corpora merely to reject their descendants afterwards."
  ([root] (pruned-file-seq root nil))
  ([root exclude]
  (let [root-file (java.io.File. ^String root)
        exclude (set (map #(str/replace % #"/$" "") exclude))]
    (tree-seq (fn [^java.io.File f]
                (and (.isDirectory f)
                     ;; per-root :exclude (roots.clj): e.g. futon1b's live
                     ;; XTDB store directory inside the repo
                     (not (exclude (.getPath f)))
                     ;; Never descend through a symlinked directory below the
                     ;; root: futon1/futon1 -> futon1 made the walk recurse
                     ;; futon1/futon1/futon1/... until paths overflowed and
                     ;; every cycle timed out (2026-11-13).
                     (or (= f root-file)
                         (not (java.nio.file.Files/isSymbolicLink (.toPath f))))
                     (not (noise-dir? (.getPath f)))))
              (fn [^java.io.File dir]
                (or (seq (.listFiles dir)) []))
              root-file))))

(defn file-fingerprint [^String path]
  (let [f (java.io.File. path)]
    {:mtime (.lastModified f) :size (.length f)}))

(defn- root-only
  "Path prefixes a root is restricted to (roots.clj :only), or nil for all.
  futon3 watches only its pattern library (Joe, 2026-11-13). Paths outside
  leave the cache as deletions; a mass drop is deferred (over the cap)."
  [root]
  (some #(when (= (str root) (:path %)) (seq (:only %))) roots/watch-roots))

(defn- root-exclude
  "Directories (absolute) never walked under a root (roots.clj :exclude)."
  [root]
  (some #(when (= (str root) (:path %)) (seq (:exclude %))) roots/watch-roots))

(defn walk-root [root]
  (->> (if-let [only (root-only root)]
         ;; walk only the listed subtrees, not the whole checkout
         (mapcat #(let [d (str/replace % #"/$" "")]
                    (when (.isDirectory (java.io.File. ^String d)) (pruned-file-seq d)))
                 only)
         (pruned-file-seq root (root-exclude root)))
       (filter #(.isFile ^java.io.File %))
       (map #(.getPath ^java.io.File %))
       (filter watched?)
       (map (fn [p] [p (file-fingerprint p)]))
       (into {})))

;; ---------- B-3 v0: deletion + rename detection ----------

(defn sha-256 [^String path]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")
        bs (try (.readAllBytes (io/input-stream path))
                (catch Exception _ (byte-array 0)))]
    (.update md bs)
    (apply str (map #(format "%02x" %) (.digest md)))))

(defn enriched-snapshot [root]
  (->> (walk-root root)
       (map (fn [[p meta]]
              [p (cond-> (assoc meta :hash (sha-256 p))
                   (pattern-source-file? p)
                   (assoc :declaration-manifest (declaration-manifest p)))]))
       (into {})))

(defn changed-fingerprint? [old-meta new-meta]
  (or (nil? old-meta)
      (not= (select-keys old-meta [:mtime :size])
            (select-keys new-meta [:mtime :size]))))

(defn incremental-snapshot [root cache]
  (let [fingerprints (walk-root root)]
    (reduce-kv
     (fn [acc path meta]
       (let [old-meta (get cache path)
             changed? (changed-fingerprint? old-meta meta)
             hash (if changed?
                    (sha-256 path)
                    (or (:hash old-meta) (sha-256 path)))
             manifest (when (pattern-source-file? path)
                        (if changed?
                          (declaration-manifest path)
                          (or (:declaration-manifest old-meta)
                              (declaration-manifest path))))]
         (assoc acc path (cond-> (assoc meta :hash hash)
                           (pattern-source-file? path)
                           (assoc :declaration-manifest manifest)))))
     {}
     fingerprints)))

(defn detect-moves-and-deletes [cache snapshot]
  (let [vacated  (sort (clojure.set/difference (set (keys cache))
                                                (set (keys snapshot))))
        appeared (sort (clojure.set/difference (set (keys snapshot))
                                                (set (keys cache))))
        appeared-by-hash (group-by #(get-in snapshot [% :hash]) appeared)
        vacated-by-hash  (group-by #(get-in cache    [% :hash]) vacated)
        rename-pairs (for [[h v-paths] vacated-by-hash
                           :let [a-paths (get appeared-by-hash h)]
                           :when (and h (seq a-paths))
                           :let [pairs (map vector v-paths a-paths)]
                           [v a] pairs]
                       {:from v :to a :hash h})
        renamed-from (set (map :from rename-pairs))
        renamed-to   (set (map :to rename-pairs))
        deleted (vec (remove renamed-from vacated))
        added   (vec (remove renamed-to appeared))]
    {:vacated (vec vacated) :appeared (vec appeared)
     :renamed (vec rename-pairs) :deleted deleted :added added}))

;; ---------- ingest dispatch (in-JVM, no subprocess) ----------

(defn ingest-event!
  "Run per-file ingest for `path` under (root, label) by direct
   function call into file-ingest/dispatch!. Emits the watcher-event
   evidence hyperedge on completion. Returns the dispatch result."
  [{:keys [path root label run-id event-n source]}]
  (let [t-start (System/currentTimeMillis)
        result (try
                 (file-ingest/dispatch! {:path path :root root :label label})
                 (catch Exception e
                   {:status :error :error (.getMessage e)}))
        dur (- (System/currentTimeMillis) t-start)
        evidence-id (str root "/run-" run-id "/event-" event-n)
        ingest-exit (case (:status result)
                      :ingested 0
                      :mission-doc 0
                      :unhandled 0
                      :error 1
                      0)]
    (post-hyperedge!
     "code/v05/watcher-event"
     [evidence-id (str event-n)]
     ["v05" "phase-4.5" label "watcher-event"]
     {"repo" label "phase" 4.5 "run-id" run-id "event-n" event-n
      "ts" (System/currentTimeMillis) "file" path
      "ingest-exit" ingest-exit "duration-ms" dur "source" source})
    (println (format "[%s] %s status=%s %dms"
                     source path (name (or (:status result) :error)) dur))
    (when (= :error (:status result))
      (binding [*out* *err*]
        (println "  error:" (:error result))))
    result))

;; ---------- heartbeat / event hyperedges ----------

(defn heartbeat!
  "Emit the per-root heartbeat hyperedge — ONLY for cycles that changed
  something, under a STABLE per-root id.

  2026-07-10 (E-futon1a-to-futon1b F10): the original emitted every cycle
  (idle included) with cycle-n baked into the ENDPOINTS, so the server
  derived a fresh hx/id each time — 5.09M watcher-event docs, 88.5% of all
  hyperedges in the store. The README's intent is observability of the
  pipeline's health, not an unbounded event log: liveness is the
  process-watchdog's job (CYDER + status fields), so the substrate now
  keeps the LATEST non-idle cycle state, one doc per root (stable
  endpoints → stable server-derived id → replace, and the write path's
  no-op guards skip unchanged re-posts)."
  [{:keys [root label run-id cycle-n files-seen files-changed
           n-deleted n-renamed n-added n-cross-root-moves]}]
  (let [activity (+ (or files-changed 0) (or n-deleted 0) (or n-renamed 0)
                    (or n-added 0) (or n-cross-root-moves 0))]
    (when (pos? activity)
      (post-hyperedge!
       "code/v05/watcher-event"
       [(str root "/heartbeat") label]
       ["v05" "phase-4.5" label "heartbeat"]
       {"repo" label "phase" 4.5 "run-id" run-id "cycle" cycle-n
        "ts" (System/currentTimeMillis) "files-seen" files-seen
        "files-changed" files-changed
        "n-deleted" (or n-deleted 0)
        "n-renamed" (or n-renamed 0)
        "n-added" (or n-added 0)
        "n-cross-root-moves" (or n-cross-root-moves 0)
        "source" "heartbeat"}))))

(defn deletion-event!
  [{:keys [path root label run-id event-n hash]}]
  (let [evidence-id (str root "/run-" run-id "/deletion-" event-n)]
    (post-hyperedge!
     "code/v05/watcher-event"
     [evidence-id (str event-n)]
     ["v05" "phase-4.5" label "deletion-event"]
     {"repo" label "phase" 4.5 "run-id" run-id "event-n" event-n
      "ts" (System/currentTimeMillis)
      "file" path "last-known-hash" hash "source" "deletion"})
    (println (format "[deletion] %s" path))))

(defn rename-event!
  [{:keys [from to root label run-id event-n hash]}]
  (let [evidence-id (str root "/run-" run-id "/rename-" event-n)]
    (post-hyperedge!
     "code/v05/watcher-event"
     [evidence-id (str event-n)]
     ["v05" "phase-4.5" label "rename-event"]
     {"repo" label "phase" 4.5 "run-id" run-id "event-n" event-n
      "ts" (System/currentTimeMillis)
      "from" from "to" to "hash" hash "source" "rename"})
    (println (format "[rename] %s → %s" from to))))

(defn cross-root-move-event!
  [{:keys [from to from-root to-root from-label to-label run-id event-n hash]}]
  (let [evidence-id (str from-root "/run-" run-id "/cross-root-move-" event-n)]
    (post-hyperedge!
     "code/v05/watcher-event"
     [evidence-id (str event-n)]
     ["v05" "phase-4.6" from-label to-label "cross-root-move-event"]
     {"repo" from-label "from-repo" from-label "to-repo" to-label
      "phase" 4.6 "run-id" run-id "event-n" event-n
      "ts" (System/currentTimeMillis)
      "from" from "to" to
      "from-root" from-root "to-root" to-root
      "hash" hash "source" "cross-root-move"})
    (println (format "[cross-root-move] %s → %s" from to))))

(defn- require-pattern-ingest!
  [result context]
  (when-not (and (= :pattern (:status result))
                 (zero? (or (:failed result) 0)))
    (throw (ex-info "pattern replacement ingest failed; prior declarations retained"
                    (assoc context :ingest-result result))))
  result)

(defn reconcile-pattern-change!
  "Ingest the complete replacement before retracting declarations dropped
   from the prior manifest. Any ingest failure throws before cleanup."
  [{:keys [path root label run-id event-n source prior-manifest current-manifest]}]
  (let [result (ingest-event! {:path path :root root :label label
                               :run-id run-id :event-n event-n :source source})]
    (require-pattern-ingest! result {:path path})
    (let [dropped (sort (clojure.set/difference (set prior-manifest)
                                                 (set current-manifest)))
          retracted (retract-declaration-manifest! dropped)]
      {:ingest result :dropped dropped :retracted retracted})))

(def max-deletions-per-cycle 200)

(def deferred-deletions-file
  (or (System/getenv "FUTON3C_WATCHER_DEFERRED_DELETIONS_PATH")
      (str (io/file (or (System/getenv "FUTON_STORAGE_ROOT")
                        (io/file (System/getProperty "user.home") "storage"))
                    "watcher" "deferred-deletions.tsv"))))

(defn- record-deferred-deletion!
  "Append a deletion the watcher could not process (label, path, error) to
  `deferred-deletions-file`, for a later batch pass."
  [label path msg]
  (try
    (let [f (java.io.File. ^String deferred-deletions-file)]
      (.mkdirs (.getParentFile f))
      (spit f (str (java.time.Instant/now) "\t" label "\t" path "\t"
                   (str/replace (str msg) #"[\t\n]" " ") "\n")
            :append true))
    (catch Throwable _ nil)))

(defn handle-deletion!
  [{:keys [path root label run-id event-n hash prior-manifest]}]
  (if (some? prior-manifest)
    (let [retracted (retract-declaration-manifest! prior-manifest)]
      (deletion-event! {:path path :root root :label label
                        :run-id run-id :event-n event-n :hash hash})
      (println (format "[deletion-pattern] %s patterns=%d documents=%d"
                       path (:patterns retracted) (:documents retracted))))
    (let [victims (source-file-vertices label path)
          stale (mark-vertices-stale! victims "deletion"
                                      {"edge/witness-stale-source-file" path
                                       "edge/witness-stale-last-known-hash" hash})]
      (deletion-event! {:path path :root root :label label
                        :run-id run-id :event-n event-n :hash hash})
      (println (format "[deletion-stale] %s vertices=%d failed=%d"
                       path (:written stale) (:failed stale))))))

(defn handle-rename!
  [{:keys [from to root label run-id event-n hash
           prior-manifest current-manifest]}]
  (if (some? prior-manifest)
    (let [result (ingest-event! {:path to :root root :label label
                                 :run-id run-id :event-n event-n
                                 :source "rename-ingest"})]
      (require-pattern-ingest! result {:from from :to to})
      (let [old-only (sort (clojure.set/difference (set prior-manifest)
                                                   (set current-manifest)))
            new-only (sort (clojure.set/difference (set current-manifest)
                                                   (set prior-manifest)))
            attachments (if (and (= 1 (count old-only)) (= 1 (count new-only)))
                          (repoint-pattern-attachments! (first old-only)
                                                        (first new-only))
                          {:ok true :count 0})
            retracted (retract-declaration-manifest! old-only)]
        (rename-event! {:from from :to to :hash hash
                        :root root :label label
                        :run-id run-id :event-n event-n})
        (println (format "[rename-pattern] %s → %s attachments=%d patterns=%d documents=%d"
                         from to (:count attachments) (:patterns retracted)
                         (:documents retracted)))))
    (let [old-vertices (source-file-vertices label from)]
      (ingest-event! {:path to :root root :label label
                      :run-id run-id :event-n event-n
                      :source "rename-ingest"})
      (let [new-vertices (source-file-vertices label to)
            survivor-eps (clojure.set/intersection
                          (set (map primary-endpoint old-vertices))
                          (set (map primary-endpoint new-vertices)))
            stale-old (vec (remove #(survivor-eps (primary-endpoint %)) old-vertices))
            stale (mark-vertices-stale! stale-old "rename"
                                        {"edge/witness-stale-source-file" from
                                         "edge/witness-stale-renamed-to" to
                                         "edge/witness-stale-last-known-hash" hash})
            pairs (deterministic-rename-pairs old-vertices new-vertices)
            link-stats (reduce (fn [acc {:keys [from to]}]
                                 (let [ok? (:ok? (emit-renamed-link!
                                                  {:from from :to to :label label
                                                   :from-path from :to-path to
                                                   :hash hash}))]
                                   (update acc (if ok? :written :failed) inc)))
                               {:written 0 :failed 0}
                               pairs)]
        (rename-event! {:from from :to to :hash hash
                        :root root :label label
                        :run-id run-id :event-n event-n})
        (println (format "[rename-cascade] %s → %s stale=%d stale-failed=%d links=%d link-failed=%d"
                         from to
                         (:written stale) (:failed stale)
                         (:written link-stats) (:failed link-stats)))))))

(defn handle-cross-root-move!
  [{:keys [from to from-root to-root from-label to-label run-id event-n hash]}]
  (let [old-vertices (source-file-vertices from-label from)]
    (ingest-event! {:path to :root to-root :label to-label
                    :run-id run-id :event-n event-n
                    :source "cross-root-move-ingest"})
    (let [new-vertices (source-file-vertices to-label to)
          stale (mark-vertices-stale! old-vertices "cross-root-move"
                                      {"edge/witness-stale-source-file" from
                                       "edge/witness-stale-renamed-to" to
                                       "edge/witness-stale-last-known-hash" hash
                                       "edge/witness-stale-to-repo" to-label})
          pairs (deterministic-rename-pairs old-vertices new-vertices)
          link-stats (reduce (fn [acc {:keys [from to]}]
                               (let [ok? (:ok? (emit-renamed-link!
                                                {:from from :to to :label from-label
                                                 :from-path from :to-path to
                                                 :hash hash
                                                 :from-label from-label
                                                 :to-label to-label}))]
                                 (update acc (if ok? :written :failed) inc)))
                             {:written 0 :failed 0}
                             pairs)]
      (cross-root-move-event! {:from from :to to
                               :from-root from-root :to-root to-root
                               :from-label from-label :to-label to-label
                               :run-id run-id :event-n event-n :hash hash})
      (println (format "[cross-root-cascade] %s → %s stale=%d stale-failed=%d links=%d link-failed=%d"
                       from to
                       (:written stale) (:failed stale)
                       (:written link-stats) (:failed link-stats))))))

(defn detect-cross-root-moves [plans]
  (let [deleteds (for [{:keys [root label cache moves]} plans
                       path (:deleted moves)
                       :let [hash (get-in cache [path :hash])]
                       :when hash]
                   {:from path :from-root root :from-label label :hash hash})
        addeds (for [{:keys [root label snapshot moves]} plans
                     path (:added moves)
                     :let [hash (get-in snapshot [path :hash])]
                     :when hash]
                 {:to path :to-root root :to-label label :hash hash})
        deleted-by-hash (group-by :hash deleteds)
        added-by-hash (group-by :hash addeds)]
    (vec
     (for [[hash ds] deleted-by-hash
           :let [as (get added-by-hash hash)]
           :when (and (= 1 (count ds)) (= 1 (count as))
                      (not= (:from-root (first ds)) (:to-root (first as))))]
       (merge (first ds) (first as))))))

;; ---------- cycle driver ----------

(defn build-plan
  [{:keys [path label]} per-root-cache]
  (mark-subtask! {:phase :build-plan :repo label})
  (let [cache (get @per-root-cache path)
        first-cycle? (empty? cache)
        snapshot (if (seq cache)
                   (incremental-snapshot path cache)
                   (enriched-snapshot path))

        changed (filter (fn [[p {:keys [hash]}]]
                          (not= hash (get-in cache [p :hash])))
                        snapshot)
        changed-paths (sort (map first changed))
        moves (detect-moves-and-deletes cache snapshot)
        renamed-to (set (map :to (:renamed moves)))]
    {:root path
     :label label
     :snapshot snapshot
     :cache cache
     :first-cycle? first-cycle?
     :moves moves
     :ingest-paths (vec (remove renamed-to changed-paths))}))

(defn- reconcile-file-change-journal!
  "Shadow-mode level reconciliation. It has no dispatch authority and a fault
  here cannot stop the serving watcher; health exposes the last refusal."
  [journal-state {:keys [root label snapshot]}]
  (when journal-state
    (try
      (let [files (into {} (map (fn [[path metadata]] [path (:hash metadata)])) snapshot)
            result (volatile! nil)]
        (swap! journal-state
               (fn [state]
                 (let [[state' receipt]
                       (file-change-journal/reconcile-snapshot
                        state {:repo label :worktree root :files files
                               :observed-at-ms (System/currentTimeMillis)})]
                   (vreset! result receipt)
                   state')))
        @result)
      (catch Exception e
        (let [at-ms (System/currentTimeMillis)]
          (swap! journal-state file-change-journal/record-refusal at-ms (.getMessage e))
          {:outcome :refused :error (.getMessage e) :at-ms at-ms})))))

(defn- poll-giraffe-freshness!
  "Return a result no older than MIN-AT-MS, starting at most one background
  computation when needed. Results remain reusable by rebuild and sink."
  [probe min-at-ms]
  (if-not probe
    {:status :probe-not-armed}
    (do
    (when-let [task (:task @probe)]
      (when (realized? task)
        (try
          (let [raw @task
                started-at-ms (:task-started-at-ms @probe)
                completed-at-ms (System/currentTimeMillis)
                result (if raw
                         (assoc raw :started-at-ms started-at-ms
                                :completed-at-ms completed-at-ms)
                         {:status :legacy-invocation-absent
                          :started-at-ms started-at-ms
                          :completed-at-ms completed-at-ms})]
            (swap! probe assoc :task nil :task-started-at-ms nil
                   :last-result result
                   :last-status (:status result :available)
                   :last-error nil))
          (catch Exception e
            (swap! probe assoc :task nil :task-started-at-ms nil
                   :last-result nil :last-status nil
                   :last-error (.getMessage e))))))
    (let [{:keys [task last-result]} @probe]
      (cond
        (and last-result (>= (:started-at-ms last-result) min-at-ms)) last-result
        task nil
        :else (do
                (let [started-at-ms (System/currentTimeMillis)]
                  (swap! probe assoc :task-started-at-ms started-at-ms
                         :task (future (giraffe-run/current-missions-freshness))))
                nil))))))

;; ---------- commit-vertex live ingestion ----------

(defn query-repo-vars-by-file
  "Queries substrate-2 for all var/test vertices in repo-label. Returns
   {rel-path → [unprefixed-qnames…]} for use as the file->vars
   parameter to commit-ingest's :edits resolution.

  Cost: one HTTP call to /api/alpha/hyperedges per vertex-type per
   repo per cycle. {} on any HTTP failure (caller skips :edits)."
  [repo-label]
  (mark-subtask! {:phase :query-repo-vars-by-file :repo repo-label})
  (try
    (reduce
     (fn [acc t]
       (let [resp (http-get-edn
                   (str FUTON1A "/api/alpha/hyperedges?type=" t
                        "&repo=" repo-label
                        "&include-total=false"))
             edges (:hyperedges resp)]
         (reduce (fn [m e]
                   (let [src-file (some-> e :hx/props :source-file)
                         qname (first (:hx/endpoints e))]
                     (cond-> m
                       (and (string? src-file) (string? qname))
                       (update src-file (fnil conj []) qname))))
                 acc edges)))
     {}
     ["code/v05/var" "code/v05/test"])
    (catch Exception _ {})))

(defn ingest-new-commits-for-root!
  "Per-cycle commit-vertex catch-up. Failures are isolated; do not break
   file-watch ingestion."
  [{:keys [root label cycle-n]}]
  (mark-subtask! {:phase :commit-ingest :repo label :root root :cycle-n cycle-n})
  (try
    ;; D2.1 (2026-06-25): resolve a changed file's vars by PARSING the file
    ;; locally (collect-file at repo-root), not by querying substrate-2. The old
    ;; substrate-2 query (query-repo-vars-by-file) was doubly broken: it timed
    ;; out on large types and returned {} (so new commits got no :edits), AND it
    ;; keyed the map by absolute :source-file while `files-changed` yields
    ;; repo-relative paths (so lookups never matched anyway). Local parse returns
    ;; unprefixed var qnames, which ingest-edits-for-commit! then per-repo
    ;; prefixes. For a just-committed file the working-tree content == the commit
    ;; content; historical accuracy for old commits is the separate D3
    ;; (valid-time versioning) concern. This subsumes D0.1's reason to exist —
    ;; there is no longer a per-cycle substrate-2 fetch to defer.
    ;; D3 slice 1 (2026-06-25): pass the FULL parsed structure (collect-file
    ;; shape {:ns :vars}), not just var qnames — commit-ingest derives :edits
    ;; var-resolution from it AND emits var vertices at the commit's valid-time
    ;; for db-as-of time-travel. One parse per changed file.
    (let [{:keys [git-root subtree]} (roots/git-scope-for root)
          file->structure (fn [rel-path]
                            (let [abs (str root "/" rel-path)]
                              (when (.exists (io/file abs))
                                (try (file-ingest/collect-file abs)
                                     (catch Throwable _ nil)))))
          report (commit-ingest/ingest-new-commits!
                  {:repo-root root
                   :git-root git-root
                   :subtree subtree
                   :repo-label label
                   :file->structure file->structure})]
      (when (pos? (:n-ingested report))
        (println (format "[cycle %d] %s: ingested %d new commit(s); latest=%s%s"
                         cycle-n label
                         (:n-ingested report)
                         (apply str (take 7 (or (:latest-sha report) "")))
                         (if (pos? (:n-failed report))
                           (format " (FAILED=%d)" (:n-failed report))
                           "")))))
    (catch Exception e
      (binding [*out* *err*]
        (println (format "[cycle %d] %s: commit-ingest error: %s"
                         cycle-n label (.getMessage e)))))))

(declare stop-requested? status)

(defn- record-heartbeat-health!
  [root label cycle-n status error]
  (let [entry (cond-> {:status status
                       :root root
                       :label label
                       :cycle-n cycle-n
                       :at (str (Instant/now))}
                (= :failed status) (assoc :retryable? true :error error))]
    (swap! !state
           (fn [state]
             (if (map? state)
               (assoc-in state [:heartbeat-health root] entry)
               state)))))

(defn describe-cycle-error
  "One line naming a cycle fault: message plus the ex-data keys that identify
  the failing subject (root, command, exit). Stays a string so existing
  consumers of :last-error keep working."
  [^Throwable t]
  (let [data (ex-data t)
        named (select-keys data [:error/type :repo/root :args :exit :record/id])]
    (if (seq named)
      (str (.getMessage t) " " (pr-str named))
      (.getMessage t))))

(defn run-cycle!
  [{:keys [roots per-root-cache run-id event-n cycle-n cold-scan? commit-ingest?
           inbox-zero-options file-change-journal file-change-shadow
           file-change-giraffe-probe file-change-settlement]
    :or {commit-ingest? true}}]
  (let [n (swap! cycle-n inc)
        ;; The running watcher captured its roots at start!; intersecting with
        ;; the current table lets a root be retired by reloading roots.clj,
        ;; without restarting the watcher.
        current (into {} (map (juxt :path identity)) roots/watch-roots)
        roots (into [] (keep #(get current (:path %))) roots)
        plans (vec (map #(build-plan % per-root-cache) roots))
        cross-root-moves (detect-cross-root-moves plans)
        cross-root-froms (set (map :from cross-root-moves))
        cross-root-tos (set (map :to cross-root-moves))]
    (doseq [{:keys [root label snapshot cache moves ingest-paths first-cycle?]} plans]
      (reconcile-file-change-journal!
       file-change-journal {:root root :label label :snapshot snapshot})
      (let [{:keys [renamed deleted added]} moves
            file-dispatch-ok? (atom true)
            ingest-paths (vec (remove cross-root-tos ingest-paths))
            ;; Noise paths (e.g. a removed in-repo .venv-motifs/) are excluded
            ;; from ingest, so their deletion is not dispatched. Dispatching
            ;; it ran a 15 s unindexed source-file query per path, timed out,
            ;; left the cache unsettled and re-dispatched 86 futon0 files every
            ;; cycle (CHURN-scope-reingest-2026-11-13.md).
            deleted (vec (remove #(re-find NOISE-PATTERN (str/replace (str %) "\\" "/"))
                                 (remove cross-root-froms deleted)))
            cross-root-count (count (filter #(or (= root (:from-root %))
                                                 (= root (:to-root %)))
                                            cross-root-moves))
            ;; Suppress per-file dispatch on the first cycle when
            ;; cold-scan? is false — matches the bb watcher's
            ;; --no-cold-scan behaviour. Subsequent cycles dispatch
            ;; only files whose hash actually moved.
            dispatch-paths (if (and first-cycle? (not cold-scan?))
                             []
                             ingest-paths)]
        ;; File dispatch owns cache settlement. Heartbeat is observability of
        ;; that work, not part of its transaction: a failed heartbeat stays
        ;; red/retryable without replaying already successful file dispatches.
        (try
          (when-not first-cycle?
            (doseq [p dispatch-paths]
              (enqueue-mission-maintenance! p)))
          (when (seq dispatch-paths)
            (mark-subtask! {:phase :file-ingest-batch :repo label :count (count dispatch-paths)})
            (println (format "[cycle %d] %s: %d/%d files changed"
                             n label (count dispatch-paths) (count snapshot)))
            (doseq [p dispatch-paths]
              (mark-subtask! {:phase :file-ingest :repo label :path p})
              (let [ev-n (swap! event-n inc)
                    source (if (and first-cycle? cold-scan?)
                             "cold-scan"
                             "fs-watch")
                    current-manifest (get-in snapshot [p :declaration-manifest])]
                (if (some? current-manifest)
                  (reconcile-pattern-change!
                   {:path p :root root :label label :run-id run-id
                    :event-n ev-n :source source
                    :prior-manifest (or (get-in cache [p :declaration-manifest]) [])
                    :current-manifest current-manifest})
                  ;; A returned :status :error is logged and recorded as a
                  ;; watcher-event (ingest-exit 1) by ingest-event!, and the
                  ;; snapshot still settles, as before LOAD-F2: replaying a
                  ;; root on every per-file error re-creates the store-load
                  ;; loop this change removes.
                  (ingest-event! {:path p :root root :label label
                                  :run-id run-id :event-n ev-n
                                  :source source})))))
          ;; Keep the pattern-index sidecar current.  Library patterns carry a
          ;; declaration manifest, so they go to reconcile-pattern-change!
          ;; above and never reach file-ingest/dispatch!; this is the one
          ;; place that sees every change, delete and rename.  Path-guarded
          ;; and debounced: a burst of 81 files is one build.
          (doseq [p (concat dispatch-paths deleted (mapcat (juxt :from :to) renamed))]
            (pattern-index/on-file-event! p))
          ;; A mass deletion (8,400 paths when the futon1/futon1 loop went)
          ;; at ~5 s per lookup would hold the watcher for hours: past the
          ;; cap, record every path for a batch pass instead.
          (when (> (count deleted) max-deletions-per-cycle)
            (doseq [p deleted]
              (record-deferred-deletion! label p "mass deletion, over cap"))
            (binding [*out* *err*]
              (println (format "[deletion-deferred] %s: %d deletions over cap %d, recorded in %s"
                               label (count deleted) max-deletions-per-cycle
                               deferred-deletions-file))))
          (doseq [p (if (> (count deleted) max-deletions-per-cycle) [] deleted)]
            (mark-subtask! {:phase :deletion :repo label :path p})
            (let [ev-n (swap! event-n inc)]
              ;; One failed deletion must not unsettle the whole root: the
              ;; source-file lookup behind it is an unindexed ~15 s query, so
              ;; a burst of deletions (a removed .venv-motifs/, the
              ;; futon1/futon1 symlink loop) timed out every cycle and
              ;; re-dispatched the root forever (2026-11-13). Record the
              ;; failure for a batch pass and carry on.
              (try
                (handle-deletion! {:path p :root root :label label
                                   :run-id run-id :event-n ev-n
                                   :hash (get-in cache [p :hash])
                                   :prior-manifest
                                   (get-in cache [p :declaration-manifest])})
                (catch Throwable t
                  (record-deferred-deletion! label p (.getMessage t))
                  (binding [*out* *err*]
                    (println (format "[deletion-deferred] %s %s: %s"
                                     label p (.getMessage t))))))))
          (doseq [{:keys [from to hash]} renamed]
            (mark-subtask! {:phase :rename :repo label :from from :to to})
            (let [ev-n (swap! event-n inc)]
              (handle-rename! {:from from :to to :hash hash
                               :root root :label label
                               :run-id run-id :event-n ev-n
                               :prior-manifest
                               (get-in cache [from :declaration-manifest])
                               :current-manifest
                               (get-in snapshot [to :declaration-manifest])})))
          (catch Throwable t
            (reset! file-dispatch-ok? false)
            (binding [*out* *err*]
              (println (format "[cycle %d] %s: file-ingest error (cache unsettled; commit-ingest still runs): %s"
                               n label (.getMessage t))))))
        (when (and @file-dispatch-ok? (not (stop-requested?)))
          (let [heartbeat-activity (+ (count ingest-paths) (count deleted)
                                      (count renamed) (count added)
                                      cross-root-count)]
            (try
              (heartbeat! {:root root :label label :run-id run-id
                           :cycle-n n
                           :files-seen (count snapshot)
                           :files-changed (count ingest-paths)
                           :n-deleted (count deleted)
                           :n-renamed (count renamed)
                           :n-added (count added)
                           :n-cross-root-moves cross-root-count})
              ;; An idle heartbeat does no I/O; do not let it clear a prior
              ;; store failure merely because there was nothing to publish.
              (when (pos? heartbeat-activity)
                (record-heartbeat-health! root label n :ok nil))
              (catch Throwable t
                (record-heartbeat-health! root label n :failed
                                          (describe-cycle-error t))
                (binding [*out* *err*]
                  (println (format "[cycle %d] %s: heartbeat error (cache settles; retryable): %s"
                                   n label (.getMessage t))))))))
        (when (and commit-ingest? (not (stop-requested?)))
          (ingest-new-commits-for-root!
           {:root root :label label :cycle-n n}))
        (when @file-dispatch-ok?
          (swap! per-root-cache assoc root snapshot))))
    (doseq [{:keys [from to from-root to-root from-label to-label hash]} cross-root-moves]
      (mark-subtask! {:phase :cross-root-move
                      :from-repo from-label
                      :to-repo to-label
                      :from from
                      :to to})
      (let [ev-n (swap! event-n inc)]
        (handle-cross-root-move! {:from from :to to
                                  :from-root from-root :to-root to-root
                                  :from-label from-label :to-label to-label
                                  :run-id run-id :event-n ev-n :hash hash})))
    ;; Shadow only: consume hints and retain projected demand/health.  This
    ;; never invokes Giraffe, the registry, or a dispatcher.
    (when (and file-change-journal file-change-shadow)
      (let [now-ms (System/currentTimeMillis)
            read-authority #(poll-giraffe-freshness!
                             file-change-giraffe-probe %)]
        (try
          (file-change-shadow/run-once!
           file-change-journal file-change-shadow
           {:now-ms now-ms
            :authority-read-fn read-authority
            :demand-sink-fn
            (fn [demand]
              (shadow-ledger/append!
               shadow-ledger/default-path
               (if-let [authority (poll-giraffe-freshness!
                                   file-change-giraffe-probe
                                   (:first-at-ms demand))]
                 (if (:computed-sha256 authority)
                   (assoc demand :authority authority)
                   (throw (ex-info "Giraffe authority unavailable"
                                   {:error/type
                                    (case (:status authority)
                                      :legacy-invocation-absent
                                      :giraffe-authority-invocation-absent
                                      :probe-not-armed :probe-not-armed
                                      :giraffe-freshness-pending)})))
                 (throw (ex-info "Giraffe freshness probe pending"
                                 {:error/type :giraffe-freshness-pending})))))})
          (catch Exception e
            (if (contains? #{:giraffe-freshness-pending
                             :giraffe-authority-invocation-absent
                             :probe-not-armed}
                           (:error/type (ex-data e)))
              (file-change-shadow/record-held!
               file-change-shadow now-ms (:error/type (ex-data e)))
              (do
                (file-change-shadow/record-refusal! file-change-shadow now-ms e)
                (binding [*out* *err*]
                  (println "[multi.file-change-shadow] refused:"
                           (.getMessage e)))))))))
    (when (and file-change-journal file-change-settlement)
      (mark-subtask! {:phase :file-change-settlement :cycle-n n})
      (let [health
            (settlement-consumer/run-once!
             file-change-journal file-change-settlement
             {:now-ms (System/currentTimeMillis)
              :nag-fn (fn [{:keys [repo path]}]
                        (binding [*out* *err*]
                          (println (format "[inbox-zero] unsettled change in %s: %s"
                                           repo path))))})]
        (swap! !state #(if (and (map? %) (= run-id (:run-id %)))
                         (assoc % :file-change-settlement-health health)
                         %))))
    ;; D7a substrate-2 freshness alarm — every ~60 cycles (~5 min @ 5s): check
    ;; substrate-2's currency vs each repo's git HEAD + the commit-ingest? flag,
    ;; with a loud desktop notify on a healthy↔stale transition. Wrapped so a
    ;; freshness probe error never breaks the ingest loop.
    (when (and (pos? n) (zero? (mod n 60)) (not (stop-requested?)))
      (try
        (let [o (freshness/check+notify! roots commit-ingest?)]
          (swap! !state (fn [s] (if (map? s) (assoc s :freshness o) s))))
        (catch Throwable t
          (binding [*out* *err*]
            (println "[multi.freshness] check threw:" (.getMessage t))))))
    (when inbox-zero-options
      (mark-subtask! {:phase :inbox-zero :cycle-n n})
      (let [{:keys [state projection] :as result}
            (inbox-zero/run-cycle!
             (assoc inbox-zero-options :roots roots :now (Date.)))
            deliveries (when-let [url (:followup-url inbox-zero-options)]
                         (inbox-zero/send-eligible-followups!
                          {:url url :store state :projection projection :now (Date.)}))
            readiness {:enabled? true
                       :ready? true
                       :state-path (:state-path inbox-zero-options)
                       :witness-path (:witness-path inbox-zero-options)
                       :followup-url (:followup-url inbox-zero-options)
                       :observations-written (:observations-written result)
                       :dirty-set-count (count (:dirty-sets projection))
                       :ambiguous-count (count (:ambiguous projection))
                       :unattributed-count (count (:unattributed projection))
                       :delivery-count (count deliveries)
                       ;; Roots skipped this cycle, with reasons — a skipped
                       ;; root is loud status, never silent absence.
                       :skipped-root-count (count (:skipped-roots result))
                       :skipped-roots (vec (:skipped-roots result))
                       :last-cycle-at (str (Instant/now))}]
        (swap! !state #(if (map? %) (assoc % :inbox-zero readiness) %))))
    ;; Cascade Live E1: a newer Giraffe field run -> one record per linked item whose
    ;; state-group moved. One directory listing per cycle; the comparison and the append
    ;; run on giraffe-transitions' own daemon thread, never on this one.
    (mark-subtask! {:phase :cascade-giraffe-transitions :cycle-n n})
    (giraffe-transitions/on-cycle!)
    (mark-subtask! {:phase :idle :cycle-n n})))

;; ---------- service ----------

(defonce ^{:doc "Watcher service state. nil when stopped; otherwise:
                 {:executor <ScheduledExecutorService>
                  :run-id <epoch-millis>
                  :event-n <atom int>
                 :cycle-n <atom int>
                 :per-root-cache <atom {root → snapshot}>
                 :roots <vec of {:path :label}>
                 :interval-ms <int>
                  :commit-ingest? <boolean>
                  :last-cycle-started-at <Instant|nil>
                  :last-cycle-finished-at <Instant|nil>
                  :last-progress-at <Instant|nil>
                  :last-error <string|nil>
                  :heartbeat-health <root→typed heartbeat status>
                  :last-subtask <map|nil>
                  :stopping? <boolean>}"}
  !state (atom nil))

(defn- acquire-inbox-zero-writer!
  [state-path]
  (let [lock-path (Paths/get (str state-path ".writer.lock") (make-array String 0))
        parent (.getParent lock-path)
        attrs (make-array FileAttribute 0)]
    (when parent (Files/createDirectories parent attrs))
    (let [channel (FileChannel/open lock-path
                                    (into-array StandardOpenOption
                                                [StandardOpenOption/CREATE
                                                 StandardOpenOption/WRITE]))
          lock (try (.tryLock channel)
                    (catch OverlappingFileLockException _ nil))]
      (when-not lock
        (.close channel)
        (throw (ex-info "Inbox-zero state already has a writer"
                        {:error/type :inbox-zero/writer-already-active
                         :state-path state-path})))
      {:channel channel :lock lock :path (str lock-path)})))

(defn- release-inbox-zero-writer! [{:keys [lock channel]}]
  (when lock (.release lock))
  (when channel (.close channel)))

(defn stop-requested?
  "Return non-nil when the watcher should stop before more per-root work."
  []
  (or (Thread/interrupted)
      (true? (:stopping? @!state))
      (nil? @!state)))

(defn- safe-cycle! [state]
  (when-not (stop-requested?)
    (let [started-at (Instant/now)]
      (swap! !state
             (fn [s]
               (if (map? s)
                 (assoc s
                        :last-cycle-started-at started-at
                        :last-progress-at started-at
                        :last-error nil
                        :last-subtask {:phase :cycle-start})
                 s))))
    (try
      (run-cycle! state)
      (swap! !state
             (fn [s]
               (if (map? s)
                 (assoc s
                        :last-cycle-finished-at (Instant/now)
                        :last-error nil)
                 s)))
      (cyder/touch! "multi-watcher")
      (catch Throwable t
        (swap! !state
               (fn [s]
                 (if (map? s)
                   (assoc s
                          :last-cycle-finished-at (Instant/now)
                          ;; Keep the ex-data keys that name the fault: a bare
                          ;; message ("Git command failed") cost a by-hand
                          ;; reproduction to find WHICH root (2026-08-24).
                          :last-error (describe-cycle-error t)
                          :last-subtask {:phase :cycle-error})
                   s)))
        (cyder/touch! "multi-watcher")
        (binding [*out* *err*]
          (println "[multi.run-cycle!] uncaught:" (describe-cycle-error t)))))))

(defn start!
  "Start the watcher loop with the given options. Idempotent — if
   already running, returns the existing status without restarting.

   Opts:
     :roots         — vec of {:path \"/abs/path\" :label \"futonX-d\"}
     :interval-ms   — poll cadence (default 5000)
     :cold-scan?    — emit per-file ingest for every file on first cycle
                      (default false; matches bb watcher's --no-cold-scan).
                      Set true on a fresh substrate-2 to force initial
                      population.
     :commit-ingest? — run the per-cycle commit-vertex catch-up
                       (default true). Set false when live file-event
                       ingestion is wanted without the slower commit sidecar.
     :inbox-zero-options — optional {:state-path :witness-path :followup-url}.
                          Acquires an exclusive writer lease for state-path.

   Returns the same shape as `status`."
  [{:keys [roots interval-ms cold-scan? commit-ingest? inbox-zero-options
           file-change-journal-max-entries file-change-settlement-roles]
    :or {interval-ms 5000 cold-scan? false commit-ingest? true
         file-change-journal-max-entries 2048
         file-change-settlement-roles settlement-consumer/default-roles}}]
  (when-let [s @!state]
    (when (:executor s)
      (throw (ex-info "watcher already running; call stop! first or use status"
                      {:running true}))))
  (when (and inbox-zero-options
             (not (and (string? (:state-path inbox-zero-options))
                       (not (str/blank? (:state-path inbox-zero-options))))))
    (throw (ex-info "Inbox-zero state path is required when enabled"
                    {:error/type :inbox-zero/state-path-required})))
  (let [writer (when inbox-zero-options
                 (acquire-inbox-zero-writer! (:state-path inbox-zero-options)))
        run-id (System/currentTimeMillis)
        event-n (atom 0)
        cycle-n (atom 0)
        per-root-cache (atom (zipmap (map :path roots) (repeat {})))
        file-change-journal (atom (file-change-journal/empty-state
                                   file-change-journal-max-entries))
        file-change-shadow (atom (file-change-shadow/empty-state 30000 300000 256))
        file-change-settlement (when (seq file-change-settlement-roles)
                                 (atom (settlement-consumer/empty-state
                                        file-change-settlement-roles 256)))
        file-change-giraffe-probe (atom {:task nil})
        executor (Executors/newSingleThreadScheduledExecutor
                  (reify java.util.concurrent.ThreadFactory
                    (newThread [_ r]
                      (doto (Thread. r "futon3c-watcher")
                        (.setDaemon true)))))
        ;; Indirect through vars (#'safe-cycle!) so reloads of run-cycle!
        ;; / safe-cycle! are picked up on next tick — reload-safety per
        ;; feedback_reload_safety.md.
        cycle-state {:roots roots
                     :per-root-cache per-root-cache
                     :run-id run-id
                     :event-n event-n
                     :cycle-n cycle-n
                     :cold-scan? cold-scan?
                     :commit-ingest? commit-ingest?
                     :file-change-journal file-change-journal
                     :file-change-shadow file-change-shadow
                     :file-change-settlement file-change-settlement
                     :file-change-giraffe-probe file-change-giraffe-probe
                     :inbox-zero-options inbox-zero-options}
        task #(#'safe-cycle! cycle-state)]
    (reset! !state {:executor executor
                    :run-id run-id
                    :event-n event-n
                    :cycle-n cycle-n
                    :per-root-cache per-root-cache
                    :roots roots
                    :interval-ms interval-ms
                    :cold-scan? cold-scan?
                    :commit-ingest? commit-ingest?
                    :file-change-journal file-change-journal
                    :file-change-shadow file-change-shadow
                    :file-change-settlement file-change-settlement
                    :file-change-settlement-roles (vec file-change-settlement-roles)
                    :file-change-settlement-health
                    (if file-change-settlement
                      {:status :arming :roles (mapv :role/id file-change-settlement-roles)}
                      {:status :not-armed :rearm :restart-with-settlement-roles})
                    :file-change-giraffe-probe file-change-giraffe-probe
                    :inbox-zero-options inbox-zero-options
                    :inbox-zero-writer writer
                    :inbox-zero (if inbox-zero-options
                                  {:enabled? true :ready? false
                                   :state-path (:state-path inbox-zero-options)
                                   :writer-lock (:path writer)}
                                  {:enabled? false :ready? false})
                    :last-cycle-started-at nil
                    :last-cycle-finished-at nil
                    :last-progress-at nil
                    :last-error nil
                    :heartbeat-health {}
                    :last-subtask {:phase :boot}
                    :stopping? false})
    ;; Publish the complete ownership/status state before the zero-delay task
    ;; can observe it; otherwise the first cycle can be skipped or its ready
    ;; projection overwritten by the boot reset.
    (.scheduleWithFixedDelay executor task 0 interval-ms TimeUnit/MILLISECONDS)
    (println (format "[futon3c.watcher.multi] started run-id=%d roots=%d interval-ms=%d"
                     run-id (count roots) interval-ms))
    (doseq [{:keys [path label]} roots]
      (println (format "  watch %s  →  label=%s" path label)))
    (ensure-mission-maintenance-drainer!)
    (status nil)))

(defn stop!
  "Stop the watcher loop. Idempotent — no-op if not running."
  []
  (when-let [s @!state]
    (swap! !state assoc :stopping? true)
    (when-let [^ScheduledExecutorService ex (:executor s)]
      (.shutdownNow ex)
      (.awaitTermination ex 2 TimeUnit/SECONDS))
    (release-inbox-zero-writer! (:inbox-zero-writer s))
    (stop-mission-maintenance-drainer!)
    (reset! !state nil)
    (println "[futon3c.watcher.multi] stopped"))
  nil)

(defn status
  "Current watcher state — safe to call whether running or stopped."
  [_]
  (when-let [s @!state]
    (-> s
        (dissoc :executor :event-n :cycle-n :per-root-cache :inbox-zero-writer
                :file-change-journal :file-change-shadow
                :file-change-giraffe-probe :file-change-settlement)
        (assoc :running? (some? (:executor s))
               :event-n @(:event-n s)
               :cycle-n @(:cycle-n s)
               :last-cycle-started-at (some-> (:last-cycle-started-at s) str)
               :last-cycle-finished-at (some-> (:last-cycle-finished-at s) str)
               :last-progress-at (some-> (:last-progress-at s) str)
               :n-roots (count (:roots s))
               :file-change-journal
               (if-let [journal-state (:file-change-journal s)]
                 (file-change-journal/health @journal-state
                                             (System/currentTimeMillis))
                 {:status :not-armed
                  :rearm :restart-watcher-after-file-change-journal-reload})
               :file-change-shadow
               (if-let [shadow-state (:file-change-shadow s)]
                 (if-let [journal-state (:file-change-journal s)]
                   (file-change-shadow/health @shadow-state @journal-state
                                              (System/currentTimeMillis))
                   {:status :not-armed
                    :rearm :restart-watcher-after-file-change-journal-reload})
                 {:status :not-armed
                  :rearm :restart-watcher-after-file-change-shadow-reload})
               :file-change-settlement (:file-change-settlement-health s)
               :mission-maintenance (mission-maintenance-status)))))

(defn tick!
  "Manually fire one cycle on demand. Useful for tests + interactive
   debugging via Drawbridge. Errors propagate."
  []
  (let [s @!state]
    (when-not (and s (:executor s))
      (throw (ex-info "watcher not running; call start! first" {})))
    (run-cycle! {:roots (:roots s)
                 :per-root-cache (:per-root-cache s)
                 :run-id (:run-id s)
                 :event-n (:event-n s)
                 :cycle-n (:cycle-n s)
                 :cold-scan? (:cold-scan? s)
                 :commit-ingest? (:commit-ingest? s)
                 :file-change-journal (:file-change-journal s)
                 :file-change-shadow (:file-change-shadow s)
                 :file-change-settlement (:file-change-settlement s)
                 :file-change-giraffe-probe (:file-change-giraffe-probe s)
                 :inbox-zero-options (:inbox-zero-options s)})
    (status nil)))
