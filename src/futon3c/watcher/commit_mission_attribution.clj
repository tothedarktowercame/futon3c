(ns futon3c.watcher.commit-mission-attribution
  "Checked, pure commit→mission attribution plus a read-only history driver.
   This is not called by the live watcher."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.mission-ids :as mission-ids]
            [futon3c.watcher.commit-ingest :as commit-ingest]
            [futon3c.watcher.file-ingest :as file-ingest]
            [futon3c.watcher.roots :as roots]))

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

(defn attributions-for-history
  "Write the checked dry-run JSONL. No store calls or writes are made."
  ([] (attributions-for-history "/tmp/codex-ml/commit-mission-v2.jsonl"))
  ([output-path]
   (let [known (known-missions)
         counts (atom {:commits 0 :attributions 0})]
     (io/make-parents output-path)
     (with-open [writer (io/writer output-path)]
       (doseq [{:keys [path label]} roots/watch-roots
               :let [{:keys [git-root subtree]} (roots/git-scope-for path)]
               commit (commit-ingest/list-commits git-root nil subtree)
               :let [possible (mission-attributions
                               (assoc commit :files-changed []) known)
                     attributions
                     (when (seq possible)
                       (mission-attributions
                        (assoc commit :files-changed
                               (vec (commit-ingest/files-changed
                                     git-root (:sha commit) subtree)))
                        known))]]
         (swap! counts update :commits inc)
         (doseq [attribution attributions]
           (.write writer (json/generate-string
                           (merge (select-keys commit [:sha :subject :ts])
                                  {:repo label} attribution)))
           (.write writer "\n")
           (swap! counts update :attributions inc))))
     (assoc @counts :path output-path
            :missions (count known)))))
