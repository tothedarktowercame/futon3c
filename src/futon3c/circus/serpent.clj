(ns futon3c.circus.serpent
  "蜴: keeps the pattern graph 驴 reads current, inside the futon3c JVM.

  On every turn-service event (coalesced, see request-pass!) a single
  daemon thread named \"serpent\" runs one incremental
  serpent-graph/advance over the analysis inputs and publishes the result
  under ROOT:

    <root>.generations/<sha256>/graph.json       the graph value
    <root>.generations/<sha256>/graph.json.pin.edn  counts + provenance
    <root>.publication.edn                       the pointer 驴 reads,
                                                 replaced atomically
                                                 (temp + move)

  Refusals at the producer: analyses are only added over time, so a pass
  that yields fewer records, or any edge kind down by more than
  shrink-threshold versus the current publication's pin, means an input
  dir was unreadable — publish nothing, return a typed refusal, and record
  the failure with activity/record-failure! :serpent.

  The miner state lives only in a defonce atom (no second copy on disk);
  after a JVM restart the first pass reads everything once (~8 s on
  2026-01-01's inputs)."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.serpent-graph :as sg])
  (:import [java.nio.file Files StandardCopyOption]
           [java.security MessageDigest]))

(def root
  "The publication root 驴 reads through <root>.publication.edn. Tests
  override with with-redefs."
  "/home/joe/storage/serpent/pattern-graph/mined-pattern-graph.json")

(def inputs
  "The analysis/library/diff inputs, same defaults as
  scripts/mined_pattern_graph.py."
  {:batches "/home/joe/code/storage/operator-turns/batches"
   :live (str (System/getProperty "user.home")
              "/.emacs-graph/session-turn-analysis")
   :library "/home/joe/code/futon3/library"
   :diffs "/home/joe/code/storage/operator-turns/pattern-graph-diffs/applied"
   :turns (str (System/getProperty "user.home")
               "/.emacs-graph/session-turn-analysis")})


(def shrink-threshold
  "Refuse a pass whose per-kind edge count falls below this fraction of
  the current publication's (0.9 = a drop of more than 10%)."
  0.9)

(defonce ^:private !miner-state
  (atom (sg/empty-state)))

;; ------------------------------------------------------------- pinning

(defn- sha256-hex [^String s]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" %) digest))))

(defn- generations-dir ^java.io.File [root-path]
  (io/file (str root-path ".generations")))

(defn- publication-file ^java.io.File [root-path]
  (io/file (str root-path ".publication.edn")))

(defn- atomic-write!
  "Write CONTENT to TARGET via a temp file in the same directory and an
  atomic move, so readers never see a partial file."
  [^java.io.File target content]
  (.mkdirs (.getParentFile target))
  (let [tmp (java.io.File/createTempFile
             (str "." (.getName target) ".") ".tmp"
             (.getParentFile target))]
    (try
      (spit tmp content)
      (Files/move (.toPath tmp) (.toPath target)
                  (into-array java.nio.file.CopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      (finally
        (when (.exists tmp)
          (.delete tmp))))))

(defn- current-publication
  "The current publication map {:graph-path :pin-path :sha256}, or nil."
  [root-path]
  (try
    (let [p (edn/read-string (slurp (publication-file root-path)))]
      (when (= :wm/pattern-graph-publication-v1 (:schema p)) p))
    (catch Throwable _ nil)))

(defn- read-pin [pin-path]
  (try (edn/read-string (slurp pin-path))
       (catch Throwable _ nil)))

(defn- per-kind-counts [edges]
  (frequencies (map #(get % "kind") edges)))

(defn- shrink-refusal
  "Non-nil when NEW (a build_graph value) is markedly smaller than the
  current pin: fewer records, or any edge kind down by more than
  shrink-threshold."
  [pin new-graph]
  (when pin
    (let [old-records (:records pin)
          new-records (get new-graph "records")
          old-counts (:per-kind pin)
          new-counts (per-kind-counts (get new-graph "edges"))
          shrunk-kinds (into {}
                             (keep (fn [[kind old-n]]
                                     (let [new-n (get new-counts kind 0)]
                                       (when (and (pos? (long old-n))
                                                  (< new-n (* shrink-threshold
                                                              (double old-n))))
                                         [kind {:was old-n :now new-n}]))))
                             old-counts)]
      (cond
        (and (number? old-records) (< new-records old-records))
        {:status :refused :kind :serpent/shrunk
         :detail {:records {:was old-records :now new-records}}}

        (and (number? (:votes pin))
             (< (reduce + 0 (map count (vals (get new-graph "votes" {}))))
                (:votes pin)))
        {:status :refused :kind :serpent/shrunk
         :detail {:votes {:was (:votes pin)
                          :now (reduce + 0
                                       (map count
                                            (vals (get new-graph "votes" {}))))}}}

        (and (number? (:redirects pin))
             (< (count (get new-graph "redirects" [])) (:redirects pin)))
        {:status :refused :kind :serpent/shrunk
         :detail {:redirects {:was (:redirects pin)
                              :now (count (get new-graph "redirects" []))}}}

        (and (number? (:requests pin))
             (< (count (get new-graph "requests" [])) (:requests pin)))
        {:status :refused :kind :serpent/shrunk
         :detail {:requests {:was (:requests pin)
                             :now (count (get new-graph "requests" []))}}}

        (seq shrunk-kinds)
        {:status :refused :kind :serpent/shrunk
         :detail {:edges shrunk-kinds}}))))

(def keep-generations
  "Generations kept after a publish, the new one included. Each is a few
  MB and a pass can publish every interval, so older ones are removed;
  keeping more than one leaves a reader that resolved the previous
  pointer a moment ago with a file to read."
  3)

(defn prune-generations!
  "Delete all but the newest KEEP generation directories under ROOT-PATH,
  never CURRENT-SHA's. Returns the names removed."
  [root-path current-sha keep]
  (let [dirs (->> (.listFiles (generations-dir root-path))
                  (filter #(.isDirectory ^java.io.File %))
                  (sort-by #(- (.lastModified ^java.io.File %))))
        doomed (->> (drop keep dirs)
                    (remove #(= current-sha (.getName ^java.io.File %))))]
    (doseq [^java.io.File d doomed]
      (doseq [^java.io.File f (reverse (file-seq d))]
        (.delete f)))
    (mapv #(.getName ^java.io.File %) doomed)))

(defn publish!
  "Publish GRAPH (a serpent-graph graph value) under ROOT. Returns
  {:status :published :sha256 ..} | {:status :skipped :kind
  :serpent/same-sha} | {:status :refused :kind :serpent/shrunk ..}.
  A refusal is recorded with activity/record-failure! :serpent."
  ([graph] (publish! graph root))
  ([graph root-path]
   (let [json-str (json/generate-string graph)
         sha (sha256-hex json-str)
         current (current-publication root-path)]
     (if (= sha (:sha256 current))
       {:status :skipped :kind :serpent/same-sha :sha256 sha}
       (if-let [refusal (shrink-refusal (some-> (:pin-path current) read-pin)
                                        graph)]
         (do
           (activity/record-failure!
            :serpent (str "serpent/publish-refused "
                          (pr-str (:detail refusal))))
           refusal)
         (let [gen-dir (io/file (generations-dir root-path) sha)
               graph-path (io/file gen-dir "graph.json")
               pin-path (io/file gen-dir "graph.json.pin.edn")
               edges (get graph "edges")
               pin {:schema :wm/pattern-graph-pin-v1
                    :node-count (get graph "patterns")
                    :edge-count (count edges)
                    :per-kind (per-kind-counts edges)
                    :records (get graph "records")
                    :votes (reduce + 0 (map count (vals (get graph "votes" {}))))
                    :redirects (count (get graph "redirects" []))
                    :requests (count (get graph "requests" []))
                    :sha256 sha
                    :published-at (str (java.time.Instant/now))}]
           (.mkdirs gen-dir)
           (spit graph-path json-str)
           (spit pin-path (pr-str pin))
           (atomic-write! (publication-file root-path)
                          (pr-str {:schema :wm/pattern-graph-publication-v1
                                   :graph-path (.getPath graph-path)
                                   :pin-path (.getPath pin-path)
                                   :sha256 sha}))
           {:status :published :sha256 sha
            :pruned (prune-generations! root-path sha keep-generations)
            :graph-path (.getPath graph-path)
            :pin-path (.getPath pin-path)}))))))

;; ------------------------------------------------------------- the pass

(defn run-once!
  "One incremental pass: advance the miner over INPUTS, publish the result
  unless unchanged or refused. Returns the publish! result; on an
  exception returns {:status :failed :error ..} (the activity span has
  already recorded the failure). TURN-ID, when given, is the turn whose
  event requested this pass; it lands on the span's trace line."
  ([]
   (run-once! inputs nil))
  ([input-dirs]
   (run-once! input-dirs nil))
  ([input-dirs turn-id]
   (try
     (activity/with-activity :serpent {:turn (some-> turn-id str)}
       (activity/add-detail! {:requested-by (some-> turn-id str)})
       (let [st (swap! !miner-state sg/advance input-dirs)
             result (publish! (sg/graph-value st))]
         (activity/add-detail! {:status (some-> (:status result) name)})
         result))
     (catch Throwable t
       {:status :failed :error (.getMessage t)}))))

;; ------------------------------------------------------------- turn-driven
;;
;; Joe 2027-01-01: turn-based, not timer-based, so the graph is current when
;; the next turn is ranked. Every turn-service event requests a pass; passes
;; run one at a time on the "serpent" thread (never on the turn service's
;; listener thread), and requests arriving during a pass collapse into one
;; more pass after it. A pass with nothing new costs ~3 s (mtime checks).

(defonce ^:private !executor (atom nil))
(defonce ^:private !pass (atom {:running? false :again? false :requested-by nil}))

(declare ^:private drain!)

(defn- executor ^java.util.concurrent.ExecutorService []
  (or @!executor
      (swap! !executor
             #(or % (java.util.concurrent.Executors/newSingleThreadExecutor
                     (reify java.util.concurrent.ThreadFactory
                       (newThread [_ r]
                         (doto (Thread. ^Runnable r "serpent") (.setDaemon true)))))))))

(defn request-pass!
  "Ask for a pass on behalf of TURN-ID (may be nil). Returns :started when
  this call starts one, :queued when a pass is already running (one more
  pass will follow it)."
  [turn-id]
  (let [[old _] (swap-vals! !pass (fn [{:keys [running?] :as st}]
                                    (if running?
                                      (assoc st :again? true :requested-by turn-id)
                                      (assoc st :running? true :again? false
                                             :requested-by turn-id))))]
    (if (:running? old)
      :queued
      (do (.submit (executor) ^Runnable #(drain!))
          :started))))

(defn- drain! []
  (loop []
    (run-once! inputs (:requested-by @!pass))
    (let [[old _] (swap-vals! !pass (fn [st]
                                      (if (:again? st)
                                        (assoc st :again? false)
                                        (assoc st :running? false))))]
      (when (:again? old) (recur)))))

(defn start!
  "Register the turn listener and run one pass now (idempotent)."
  []
  ((requiring-resolve 'futon3c.xiang.turn-service/add-turn-listener!)
   ::serpent
   (fn [{:keys [id]}] ((resolve `request-pass!) id)))
  (request-pass! nil))

(defn stop!
  "Remove the turn listener. A pass already running finishes."
  []
  ((requiring-resolve 'futon3c.xiang.turn-service/remove-turn-listener!) ::serpent)
  nil)
