(ns futon3c.watcher.scope-reingest
  "Keep a mission/excursion/campaign's SCOPE-SURFACE current when its doc lands.

   The file watcher ingests the *doc* (futon3c.watcher.file-ingest), but the
   scope hyperedges (eightfold-phase / loose-section / capability-scope / …)
   are a SEPARATE pipeline (mission_scope_detect.py → mission-scope-ingest).
   Without this trigger, a landed/edited doc's scope-surface silently drifts
   behind the filesystem — `mission-mode` then reads stale or absent scopes.

   This module closes that gap: on doc-land the watcher calls `schedule!`,
   which DEBOUNCES (coalesces rapid saves of the same doc) and runs the
   reingest ASYNC on a single background thread (one reingest at a time —
   gentle on the serving JVM). The work mirrors `mission-scope-reingest.sh`
   but in-process (no Drawbridge round-trip back into this JVM):
     1. re-detect (python)  → rewrites data/mission-scope-trees/<id>.json
     2. per-binder ingest   → mission-scope-ingest/-main  (the W2′ enrichment
                              path; a plain full-run skips enrichments)
     3. true-up             → retracts scopes of binder types the rewrite drop
   `-main` is System/exit-free (Drawbridge-safe), so it is safe to call here."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [cheshire.core :as json])
  (:import [java.util.concurrent Executors ScheduledExecutorService
            ScheduledFuture TimeUnit]))

(def ^:private home (System/getProperty "user.home"))
(def ^:private futon6-root (or (System/getenv "FUTON6_ROOT") (str home "/code/futon6")))
(def ^:private debounce-ms 4000)

;; A doc that is being edited all the time must not be re-ingested on every
;; save (2026-12-04): E-interpret-at-the-click (147 KB, 171 scopes) was saved
;; every few minutes and re-ingested 66 times in 24 h. Each run re-puts every
;; scope entity and hyperedge, so futon1b gained ~16k superseded hyperedge
;; versions a day (its history audit fell 24 h behind) and the entity batches
;; ran 1-6 min each, holding query permits until the client timed out. Runs
;; for one doc now START at least this far apart; the last save still lands,
;; just later.
(def ^:private min-interval-ms
  (or (some-> (System/getenv "FUTON3C_SCOPE_REINGEST_MIN_INTERVAL_MS")
              str/trim not-empty parse-long)
      (* 30 60 1000)))

(defonce ^:private last-start (atom {}))   ;; doc-path -> ms of last run start
(defonce ^:private ingested-hash (atom {})) ;; id -> hash of last tree ingested ok

(defn- doc->id [doc-path]
  (-> (io/file doc-path) .getName (str/replace #"\.md$" "")))

(defn- run-detect!
  "Run the python scope-detector over DOC-PATH (rewrites the scope-tree JSON).
   Returns {:exit <code> :out <combined stdout/stderr>}."
  [doc-path]
  (let [pb (doto (ProcessBuilder. ["python3" "scripts/mission_scope_detect.py"
                                   (.getAbsolutePath (io/file doc-path))])
             (.directory (io/file futon6-root))
             (.redirectErrorStream true))
        proc (.start pb)
        out (slurp (.getInputStream proc))]
    {:exit (.waitFor proc) :out out}))

(defn- binders-of
  "The distinct binder types in the freshly-detected scope-tree for ID."
  [id]
  (let [f (io/file futon6-root "data/mission-scope-trees" (str id ".json"))]
    (when (.exists f)
      (some-> (json/parse-string (slurp f))
              (get "scope-count-by-binder-type")
              keys))))

(defn- tree-hash
  "Hash of the freshly-detected scope-tree JSON for ID, or nil if absent."
  [id]
  (let [f (io/file futon6-root "data/mission-scope-trees" (str id ".json"))]
    (when (.exists f) (hash (slurp f)))))

(defn reingest-now!
  "Synchronously re-detect + per-binder ingest + true-up the scope-surface for
   DOC-PATH. Never throws — logs and returns a result map. Exposed for the
   backlog/manual path as well as the debounced trigger."
  [doc-path]
  (let [id (doc->id doc-path)]
    (cond
      (not (.exists (io/file doc-path)))
      (do (println (format "[scope-reingest] %s skip: doc not found (%s)" id doc-path))
          {:status :skipped :id id :reason :no-doc})
      :else
      (try
        (let [main (requiring-resolve 'futon3c.scripts.mission-scope-ingest/-main)
              {:keys [exit out]} (run-detect! doc-path)]
          (if (not (zero? exit))
            (do (println (format "[scope-reingest] %s FAILED detect (exit %s): %s"
                                 id exit (str/trim (or out ""))))
                {:status :failed :id id :reason :detect})
            (let [h (tree-hash id)]
              (if (and h (= h (get @ingested-hash id)))
                (do (println (format "[scope-reingest] %s skip: scope tree unchanged" id))
                    {:status :skipped :id id :reason :unchanged})
                (let [binders (vec (binders-of id))]
                  (doseq [b binders] (with-out-str (main "--binder" b id)))
                  (with-out-str (main "--true-up" id))
                  (when h (swap! ingested-hash assoc id h))
                  (println (format "[scope-reingest] %s ok (%d binders: %s)"
                                    id (count binders) (str/join " " binders)))
                  {:status :ok :id id :binders binders})))))
        (catch Throwable t
          (println (format "[scope-reingest] %s FAILED: %s" id (.getMessage t)))
          {:status :failed :id id :error (.getMessage t)})))))

;; --- debounce: one pending task per path; single background worker thread ---

(defonce ^:private ^ScheduledExecutorService executor
  (Executors/newSingleThreadScheduledExecutor
   (reify java.util.concurrent.ThreadFactory
     (newThread [_ r]
       (doto (Thread. r "scope-reingest") (.setDaemon true))))))

(defonce ^:private pending (atom {}))        ;; doc-path -> ScheduledFuture
(defonce ^:private lock (Object.))

(defn- lane-owns?
  "True when the multi-watcher's mission-scope lane is on. It re-detects and
   re-ingests the same docs on the same saves (and also refreshes the mission
   record), so running both did every reingest twice (2026-12-04: 15 lane
   runs and the same saves here, for one doc, in an hour)."
  []
  (boolean (some-> (resolve 'futon3c.watcher.multi/scope-lane-enabled?) (apply []))))

(defn- schedule-here! [doc-path]
  (locking lock
    (when-let [^ScheduledFuture old (get @pending doc-path)]
      (.cancel old false))
    (let [task (reify Runnable
                 (run [_]
                   (swap! pending dissoc doc-path)
                   (swap! last-start assoc doc-path (System/currentTimeMillis))
                   (reingest-now! doc-path)))
          cooldown (if-let [t (get @last-start doc-path)]
                     (- (+ t min-interval-ms) (System/currentTimeMillis))
                     0)
          fut (.schedule executor task (long (max debounce-ms cooldown))
                         TimeUnit/MILLISECONDS)]
      (swap! pending assoc doc-path fut)))
  :scheduled)

(defn schedule!
  "Debounced async scope-reingest for DOC-PATH, unless the multi-watcher's
   scope lane is on (it does the same work; see `lane-owns?`), in which case
   this returns :lane-owns and does nothing. Otherwise coalesces rapid saves:
   a new call cancels the still-pending one and reschedules `debounce-ms` out,
   or later if the doc's previous run started less than `min-interval-ms` ago
   (anchored to that start, so further saves cannot postpone it). Returns
   immediately — the watcher cycle never blocks on the reingest."
  [doc-path]
  (if (lane-owns?)
    :lane-owns
    (schedule-here! doc-path)))
