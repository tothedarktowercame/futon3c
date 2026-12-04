(ns futon3c.watcher.commit-mission-attribution
  "Checked, pure commit→mission attribution plus a read-only history driver.
   This is not called by the live watcher."
  (:require [cheshire.core :as json]
            [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.mission-ids :as mission-ids]
            [futon3c.substrate.client :as substrate]
            [futon3c.watcher.commit-ingest :as commit-ingest]
            [futon3c.watcher.file-ingest :as file-ingest]
            [futon3c.watcher.roots :as roots])
  (:import [java.net URLEncoder]))

(def ^:private trailer-confidence
  "Explicit Mission: trailer; 40 of 40 sampled commits were work on the mission (ML-C1/ML-C2, 2026-12-04).")
(def ^:private subject-confidence
  "Mission id in filtered subject; 18 of 20 sampled commits were work on the mission (ML-C2, 2026-12-04).")

;; Copied from ~/notes/claude-5/cascade-live/batch_dates.py BULK, 2026-12-04.
(def ^:private bulk-subject-pattern
  (re-pattern
   (str "provisional 2026-10-09 (VERDICT lines|closure criteria)"
        "|status line from Giraffe's readings"
        "|^missions: (normalize )?disposition \\+ acceptance"
        "|Let current mission checklists supersede unlocated prose"
        "|^Add completion criteria"
        "|^Closure pass: close already-done backlog docs"
        "|^Mark \\d+ finished excursions done"
        "|^inbox-zero: pre-witnessing baseline")))

(def ^:private mission-or-excursion-doc
  #"(?:^|/)holes/(?:.*/)?[ME]-[^/]+\.md$")

(defn- subject-mission-ids [subject mission-ids]
  (->> mission-ids
       (filter (fn [mission-id]
                 (boolean
                  (re-find (re-pattern
                            (str "(?<![A-Za-z0-9_.-])"
                                 (java.util.regex.Pattern/quote mission-id)
                                 "(?![A-Za-z0-9_.-])"))
                           (or subject "")))))
       sort))

(defn mission-attributions
  "Return checked attributions for COMMIT. COMMIT's :files-changed is supplied
   by the history driver so this function remains pure."
  [commit known-missions]
  (let [trailer (or (:mission commit)
                    (commit-ingest/parse-mission-trailer (:body commit)))
        trailer-entry (when-let [endpoint (get known-missions trailer)]
                        {:mission-id trailer :endpoint endpoint :rule :trailer
                         :confidence-note trailer-confidence})
        paths (or (:files-changed commit) [])
        subject-ok? (and (not (re-find bulk-subject-pattern (or (:subject commit) "")))
                         (<= (count (filter #(re-find mission-or-excursion-doc %) paths)) 5))
        subject-ids (if subject-ok?
                      (subject-mission-ids (:subject commit) (keys known-missions))
                      [])]
    (cond-> (if trailer-entry [trailer-entry] [])
      true (into (for [mission-id subject-ids
                       :when (not= mission-id trailer)]
                   {:mission-id mission-id
                    :endpoint (get known-missions mission-id)
                    :rule :subject
                    :confidence-note subject-confidence})))))

(defn- under-configured-root? [{:keys [only exclude]} path]
  (and (or (empty? only) (some #(str/starts-with? path %) only))
       (not-any? #(str/starts-with? path %) exclude)))

(defn known-missions
  "Map canonical mission document ids on watched roots to store endpoints.
   Dotted companion documents are excluded."
  []
  (into {}
        (for [{:keys [path label] :as root} roots/watch-roots
              file (file-seq (io/file path))
              :when (.isFile file)
              :let [absolute (.getPath file)
                    name (.getName file)]
              :when (and (under-configured-root? root absolute)
                         (file-ingest/mission-doc-path? absolute)
                         (re-matches #"M-[^.]+\.md" name))
              :let [mission-id (subs name 0 (- (count name) 3))]]
          [mission-id (mission-ids/mission-doc-id label mission-id)])))

(defn history-attributions
  "Walk checked-out watched histories once; pure attribution after Git reads."
  []
  (let [known (known-missions)
        commits (atom 0)
        rows (volatile! (transient []))]
    (doseq [{:keys [path label]} roots/watch-roots
            :let [{:keys [git-root subtree]} (roots/git-scope-for path)]
            commit (commit-ingest/list-commits git-root nil subtree)
            :let [possible (mission-attributions (assoc commit :files-changed []) known)
                  attributions (when (seq possible)
                                 (mission-attributions
                                  (assoc commit :files-changed
                                         (vec (commit-ingest/files-changed
                                               git-root (:sha commit) subtree)))
                                  known))]]
      (swap! commits inc)
      (doseq [attribution attributions]
        (vswap! rows conj! (merge (select-keys commit [:sha :subject :ts])
                                  {:repo label} attribution))))
    {:commits @commits :rows (persistent! @rows) :known-missions (count known)}))

(defn attributions-for-history
  "Write the checked dry-run JSONL. No store calls or writes are made."
  ([] (attributions-for-history "/tmp/codex-ml/commit-mission-v2.jsonl"))
  ([output-path]
   (let [{:keys [commits rows known-missions]} (history-attributions)]
     (io/make-parents output-path)
     (with-open [writer (io/writer output-path)]
       (doseq [row rows]
         (.write writer (json/generate-string row)) (.write writer "\n")))
     {:commits commits :attributions (count rows) :path output-path
      :missions known-missions})))

(defn- entity-status [endpoint]
  (let [encoded (URLEncoder/encode endpoint "UTF-8")
        response (http/get (str (substrate/configured-url) "/api/alpha/entity/" encoded)
                           {:headers {"Accept" "application/edn"}
                            :timeout 10000 :throw false})]
    (case (:status response)
      200 :present
      404 :absent
      (throw (ex-info "substrate entity check failed"
                      {:endpoint endpoint :status (:status response)})))))

(def ^:dynamic *entity-status* entity-status)
(def ^:dynamic *post-edge!* commit-ingest/post-hyperedge!)

(defn commit-mission-edge-count []
  (substrate/hyperedge-count commit-ingest/commit-mission-edge-type))

(defn backfill-edges!
  "Validate endpoints and optionally write only commit→mission edges."
  [{:keys [write?] :or {write? false}}]
  (let [{:keys [commits rows]} (history-attributions)
        base {:commits commits :attributions (count rows)
              :by-rule (frequencies (map :rule rows))
              :missions (count (set (map :endpoint rows)))}]
    (try
      (let [_ (commit-mission-edge-count)
            statuses (into {} (map (fn [endpoint] [endpoint (*entity-status* endpoint)]))
                           (distinct (map :endpoint rows)))
            absent (->> statuses (keep (fn [[e s]] (when (= :absent s) e))) sort vec)
            eligible (filter #(= :present (get statuses (:endpoint %))) rows)]
        (if-not write?
          (assoc base :absent-endpoints absent :would-write (count eligible))
          (let [failed (atom []) written (atom 0)]
            (doseq [{:keys [sha repo endpoint mission-id rule confidence-note] :as row} eligible]
              (try
                (let [result (*post-edge!*
                              commit-ingest/commit-mission-edge-type [sha endpoint]
                              ["v05" "phase-3" repo]
                              {"repo" repo "phase" 3
                               "relation/provenance" (name rule)
                               "mission-id" mission-id
                               "attribution/confidence-note" confidence-note
                               "attribution/rule" "ml-c3-2026-12-04"})]
                  (if (:ok? result) (swap! written inc)
                      (swap! failed conj (assoc (select-keys row [:sha :endpoint])
                                                :result result))))
                (catch Throwable e
                  (swap! failed conj (assoc (select-keys row [:sha :endpoint])
                                            :error (ex-message e))))))
            (assoc base :absent-endpoints absent :written @written :failed @failed))))
      (catch Throwable e
        (assoc base :status :store-unreachable :error (ex-message e))))))
