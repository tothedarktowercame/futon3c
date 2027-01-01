(ns futon3c.giraffe.run
  "M-giraffe stage 1, packet 3: write one Giraffe run to disk.

  §DERIVE \\\"Data flow\\\": one directory per run, keyed by run id,
  holding the pass input, the rejects, the pass output (each with its
  sha256 in a manifest) and a readable report.  §ARGUE \\\"Order of
  build\\\" stage 1: the report shows Giraffe's order beside the
  source's own order (the tickets index's order of open items).

  No new computation here: (write-run!) takes the adapter's result and
  the pass output and writes; -main composes adapter + pass + write
  over holes/tickets for a given edges file.  Agent edge reading is a
  later packet.

  Determinism: run-id is a UTC timestamp plus the first 8 hex of the
  sha256 of input.edn, so two writes of the same input share the hash
  part and produce byte-identical pass.edn (maps are normalized to
  sorted maps before printing)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [futon3c.giraffe.corpus-generation :as corpus-generation]
            [futon3c.circus.operator-focus :as operator-focus]
            [futon3c.giraffe.missions :as gm]
            [futon3c.giraffe.excursions :as excursions]
            [futon3c.giraffe.pass :as gp]
            [futon3c.giraffe.priority :as priority]
            [futon3c.giraffe.run-data :as run-data]
            [futon3c.giraffe.stale-markers :as stale]
            [futon3c.giraffe.status-contradictions :as status-contradictions]
            [futon3c.giraffe.tickets :as gt]))

(def default-root
  (str (or (System/getenv "FUTON_STORAGE_ROOT")
           (str (System/getProperty "user.home") "/code/storage"))
       "/giraffe/"))
(def default-tickets-dir "holes/tickets")
(def default-index-file "holes/tickets/tickets-index.edn")

(defn configured-reading-checker-env
  "Return an explicit checker environment unchanged, or configure relocation
  from a non-blank FUTON_WM_CODE_ROOT value."
  [code-root checker-env]
  (or checker-env
      (when-not (str/blank? code-root)
        {"GIRAFFE_CHECK_CODE_ROOT" code-root})))

;; ---------------------------------------------------------------- sha256

(defn sha256
  "Hex sha256 of a file's bytes, or of a string."
  [x]
  (let [bs (if (bytes? x)
             x
             (if (instance? java.io.File x)
               (with-open [in (io/input-stream x)]
                 (let [buf (java.io.ByteArrayOutputStream.)]
                   (io/copy in buf)
                   (.toByteArray buf)))
               (.getBytes (str x) "UTF-8")))
        digest (doto (java.security.MessageDigest/getInstance "SHA-256")
                 (.update bs))]
    (apply str (map #(format "%02x" %) (.digest digest)))))

;; ---------------------------------------------------------- printing

(defn- sorted
  "Recursively turn every map into a sorted map so printed output is
  byte-stable for the same value."
  [x]
  (cond
    (map? x) (into (sorted-map) (map (fn [[k v]] [(sorted k) (sorted v)])) x)
    (sequential? x) (mapv sorted x)
    (set? x) (into (sorted-set) (map sorted) x)
    :else x))

(defn- print-edn [value]
  (with-out-str (pp/pprint (sorted value))))

(def ^:private focus-schema [:hou/focus 1])

(defn- canonical-focus-pins
  "Canonicalize focus pins as an unordered evidence set.  Map key order and
  pin collection order therefore cannot change the version digest."
  [x]
  (cond
    (map? x) (into (sorted-map)
                   (map (fn [[k v]]
                          (let [v' (canonical-focus-pins v)]
                            [k (if (and (#{:evidence-pin :header-ids :turn-record-ids} k)
                                        (sequential? v'))
                                 (vec (sort-by pr-str v'))
                                 v')]))) x)
    (set? x) (->> x (map canonical-focus-pins) (sort-by pr-str) vec)
    (sequential? x) (mapv canonical-focus-pins x)
    :else x))

(defn focus-version
  "Version record for the exact focus evidence pins sealed by a run."
  [evidence-pin]
  {:schema focus-schema
   :digest (sha256 (print-edn (canonical-focus-pins evidence-pin)))})

(defn focus-content-sha
  "Change digest for focus evidence, relations/weights and completeness.
   Delivery/window clock fields are not evidence of a logical change. The
   manifest stores only this digest, not another copy of the relations."
  [focus-input]
  (letfn [(without-clocks [x]
            (cond
              (map? x) (into {} (for [[k v] x
                                     :when (not (#{:until :generated-at :observed-at} k))]
                                 [k (without-clocks v)]))
              (sequential? x) (mapv without-clocks x)
              (set? x) (set (map without-clocks x))
              :else x))]
    (run-data/logical-sha
     (canonical-focus-pins
      (without-clocks
       (select-keys focus-input [:status :reason :missing-count :missing-ids
                                :evidence-pin :relations :weights :focus/completeness]))))))

;; ------------------------------------------------------------- run id

(defn- timestamp []
  (-> (java.time.ZonedDateTime/now java.time.ZoneOffset/UTC)
      (.format (java.time.format.DateTimeFormatter/ofPattern
                "yyyyMMdd'T'HHmmss'.'SSS'Z'"))))

(defn- run-id-for [input-bytes]
  (str (timestamp) "-" (subs (sha256 input-bytes) 0 8)))

;; ------------------------------------------------------------ report

(defn- edge-line [e]
  ;; quotes span wrapped lines in the ticket; collapse them so one edge stays
  ;; one markdown line.  External targets show the raw text, not the key.
  (format "- %s needs %s (%s) -- quote: \"%s\" -- %s:%s"
          (name (:from e)) (or (:external-target e) (name (:to e)))
          (name (or (:class e) :closure))
          (str/join " " (str/split (str/trim (or (:quote e) "")) #"\s+"))
          (or (:file e) "?") (or (:line e) "?")))

(defn- order-row [entry]
  (let [{:keys [id status reason cone unblocks]} entry]
    (format "| %s | %s | %s | %s | %s |"
            (name id) (name status) (name reason) (str cone) (str unblocks))))

(defn- report
  "report.md: header counts, the two orders side by side, and the
  flags (blocker-cancelled, needs-breakdown cycles, done-with-open-needs
  anomalies) with their edges and quotes."
  [{:keys [input adapter-rejected pass]}]
  (let [{:keys [as-of items edges]} input
        {:keys [counts readiness cycles anomalies order]} pass
        open-items (->> items
                        (remove #(contains? #{:completed :cancelled}
                                            (:state-group %)))
                        (sort-by :source-order))
        src-entries (map (fn [it]
                           (let [id (:id it)
                                 r (get readiness id)]
                             {:id id
                              :status (:status r)
                              :reason (:reason r)
                              :cone (when-not (:graph-coverage pass) (count (get-in pass [:cones id])))
                              :unblocks (when-not (:graph-coverage pass) (count (get-in pass [:unblocks id])))}))
                         open-items)
        edge-sources (frequencies (map #(or (:source %) :unrecorded) edges))
        reject-reasons (frequencies (map :reject adapter-rejected))
        blockers (sort-by :id (for [[id r] readiness
                             :when (= :blocker-cancelled (:flag r))]
                         {:id id :blockers (:blockers r)
                          :evidence (:evidence r)}))]
    (letfn [(section [title lines]
              (when (seq lines)
                (concat ["" (str "## Flag: " title) ""] lines)))
            (flag-lines [header body]
              (concat [header] body [""]))]
      (str/join
       "\n"
       (concat
        ["# Giraffe run"
         ""
         (str "As of: " as-of)
         (str "Open items: " (:open counts))
         (str "Held: " (or (:held counts) 0))
         (str "Open, not read: "
              (+ (get-in input [:graph-coverage :drift-counts :unread-new] 0)
                 (get-in input [:graph-coverage :drift-counts :reading-source-changed] 0)))
         (str "Ready: " (:ready counts))
         (str "Ready ignoring externals: "
              (:ready-ignoring-externals counts))
         ""
         "Edge sources and counts:"
         (str/join "\n" (for [[s n] (sort-by str edge-sources)]
                          (str "- " (name s) ": " n)))
         ""
         "Rejects by reason:"
         (str/join "\n" (if (seq reject-reasons)
                          (for [[r n] (sort-by str reject-reasons)]
                            (str "- " (name r) ": " n))
                          ["- none"]))
         ""
         "## Order of work"
         ""
         "The source's own order (tickets index order of open items) beside"
         "Giraffe's order (ready first by unblocks, cone, source order)."
         ""
         "| Source order | status | reason | cone | unblocks | Giraffe order | status | reason | cone | unblocks |"
         "|---|---|---|---|---|---|---|---|---|---|"]
        (map (fn [src giraffe]
               (let [l (order-row src) r (order-row giraffe)]
                 ;; splice: drop l's trailing | and r's leading "| "
                 (str (subs l 0 (dec (count l))) " | " (subs r 2))))
             src-entries
             (concat order (repeat {:id :none-listed :status :none
                                    :reason :none :cone 0 :unblocks 0})))
        [""
         "## Needs operator disposition"
         ""]
        (let [marked (filter (comp seq :stale-markers) order)]
          (if (seq marked)
            (mapcat (fn [{:keys [rank id status stale-markers]}]
                      (concat [(format "### %s (rank %s, status %s)"
                                       (name id) rank (name status))]
                              (map (fn [marker]
                                     (case (:kind marker)
                                       :body-closeout
                                       (format "- body-closeout, line %s: \"%s\""
                                               (:line marker) (:quote marker))
                                       :timebox-expired
                                       (format "- timebox-expired: %s + %s weeks (expired %s)"
                                               (:date marker) (:weeks marker)
                                               (:expired-on marker))))
                                   stale-markers)
                              [""]))
                    marked)
            ["- none"]))
        [""]
        (let [waiting (for [{:keys [id]} order
                            :let [r (get readiness id)]
                            :when (not= :ready (:status r))]
                        [id r])]
          (when (seq waiting)
            (concat ["## Waiting on" ""
                     "What each not-ready item still needs, with the sentence the need was read from."
                     ""]
                    (mapcat (fn [[id r]]
                              (concat [(format "### %s (%s)" (name id)
                                               (name (or (:reason r) :unknown)))]
                                      (if (every? map? (:evidence r))
                                        (map edge-line (:evidence r))
                                        [(str "- " (pr-str (:evidence r)))])
                                      [""]))
                            waiting))))
        (section "blocker-cancelled"
                 (mapcat (fn [b]
                           (flag-lines
                            (format "### %s blocked by cancelled %s"
                                    (name (:id b))
                                    (str/join ", " (map name (:blockers b))))
                            (map edge-line (:evidence b))))
                         blockers))
        (section "needs-breakdown cycles"
                 (map (fn [c]
                        (str "- " (str/join " <-> " (map name c))
                             " (cycle members are withheld from readiness)"))
                      cycles))
        (section "done-with-open-needs anomalies"
                 (if (seq anomalies)
                   (mapcat (fn [a]
                             (flag-lines
                              (format "### %s closed with open needs"
                                      (name (:item a)))
                              (map edge-line (:edges a))))
                           anomalies)
                   ["- none"])))))))  ; end section, concat, join, letfn, let, defn

;; ------------------------------------------------------------- writing

(defn- git-head-sha []
  (try
    (str/trim
     (:out (shell/sh "git" "rev-parse" "HEAD"
                                  :dir (System/getProperty "user.dir"))))
    (catch Exception _ nil)))

(defn write-run!
  "Write one run directory under :root (default the canonical storage
  root, never /tmp for real runs).  :run-id defaults to a UTC timestamp
  plus a short hash of the input.  Returns {:run-id :dir :manifest}.
  The manifest carries the sha256 of every file written, the futon3c
  HEAD git sha, and the sha256 of the tickets index and edges file the
  adapter read (when supplied in the adapter result)."
  [{:keys [root run-id adapter-result pass-output git-sha index-file
           edges-file focus-relation-input priority-cutoff invocation]
    :or {root default-root}}]
  {:pre [(:input adapter-result) pass-output]}
  (let [input (:input adapter-result)
        usable-focus? (and focus-relation-input
                           (not= :refused (:status focus-relation-input)))
        input-bytes (.getBytes ^String (print-edn input) "UTF-8")
        run-id (or run-id (run-id-for input-bytes))
        dir (io/file root run-id)
        rejected (:rejected adapter-result)
        _ (.mkdirs dir)
        write! (fn [name content]
                 (let [f (io/file dir name)]
                   (spit f content)
                   {:file name :sha256 (sha256 f)}))
        indexes (run-data/make-indexes! root input pass-output)
        input-entry (assoc (write! "input.edn" (run-data/canonical-edn (:input-index indexes)))
                           :bytes input-bytes)
        rejected-entry (write! "rejected.edn" (print-edn rejected))
        excluded-entry (when (contains? adapter-result :excluded)
                         (write! "excluded.edn" (print-edn (:excluded adapter-result))))
        pass-entry (write! "pass.edn" (run-data/canonical-edn (:pass-index indexes)))
        priority-entry (when usable-focus?
                         (write! "priority.edn"
                                 (print-edn
                                  (priority/priority-projection
                                   pass-output focus-relation-input
                                   (or priority-cutoff 20)))))
        report-entry (write! "report.md"
                             (report {:input input
                                      :adapter-rejected rejected
                                      :pass pass-output}))
        manifest (cond-> {:run-id run-id
                          :git-sha (or git-sha (git-head-sha))
                          :files (cond-> [(dissoc input-entry :bytes)
                                          rejected-entry pass-entry report-entry]
                                   excluded-entry (conj excluded-entry)
                                   priority-entry (conj priority-entry))
                          :focus-relation-input
                          (assoc (if usable-focus?
                            {:status :present
                             :evidence-pin (:evidence-pin focus-relation-input)}
                            (if (= :refused (:status focus-relation-input))
                              (select-keys focus-relation-input
                                           [:status :reason :missing-count :missing-ids])
                              {:status :absent :reason :focus-relation-input-absent}))
                            :content-sha256 (focus-content-sha focus-relation-input))
                          :focus/version
                          (focus-version (:evidence-pin focus-relation-input))
                          :priority-projection
                          (if priority-entry
                            (assoc priority-entry :status :present
                                   :cutoff (or priority-cutoff 20))
                            {:status :absent :reason :focus-relation-input-absent})
                          :invocation invocation
                          :readings-generation (:readings-generation adapter-result)
                          :content-addressed {:schema run-data/index-schema
                                              :object-count (count (:object-shas indexes))}
                          :sources (cond-> {}
                                     index-file (assoc :tickets-index
                                                       {:path (str index-file)
                                                        :sha256 (sha256 (io/file index-file))})
                                     edges-file (assoc :edges
                                                       {:path (str edges-file)
                                                        :sha256 (sha256 (io/file edges-file))}))}
                    ;; Reading drift is reported in the manifest (partial,
                    ;; with exact counts) so a run never passes as fully
                    ;; read what was not -- and drifted items stay visibly
                    ;; excluded (excluded.edn), never silently dropped.
                    (:reading-drift adapter-result)
                    (assoc :reading-drift (:reading-drift adapter-result))

                    (:focus/retained-from focus-relation-input)
                    (assoc :focus/retained-from (:focus/retained-from focus-relation-input)
                           :focus/retention-reason (:focus/retention-reason focus-relation-input))

                    (:focus/completeness focus-relation-input)
                    (assoc :focus/completeness (:focus/completeness focus-relation-input)))]
    (write! "manifest.edn" (print-edn manifest))
    {:run-id run-id :dir (str dir) :manifest manifest}))

(def ^:private run-files
  ["input.edn" "rejected.edn" "pass.edn" "report.md"])

(defn verify-run
  "Recompute the sha256 of every file the manifest recorded in this run
  directory; {:ok? true :mismatches []} or the list of files whose
  bytes no longer match.  A file planted or edited after the write is
  reported, never silently re-sealed.

  work-clusters.json is not required, but older manifests that list it still
  pin and verify it like every other listed artifact."
  [dir]
  (let [manifest (with-open [r (java.io.PushbackReader.
                                (io/reader (io/file dir "manifest.edn")))]
                   (edn/read r))
        listed (set (map :file (:files manifest)))
        required run-files
        unlisted (vec (for [f required :when (not (listed f))]
                        {:file f :missing-from-manifest true}))
        focus-version-record (:focus/version manifest)
        actual-focus-version (focus-version
                              (get-in manifest [:focus-relation-input :evidence-pin]))
        focus-version-mismatches
        (if (and focus-version-record
                 (not= actual-focus-version focus-version-record))
          [{:reason :focus-version-mismatch
            :manifest focus-version-record
            :actual actual-focus-version}]
          [])
        notes (cond-> (if focus-version-record [] [{:reason :focus-version-absent}])
                (:focus/retained-from manifest)
                (conj {:reason :focus-input-retained
                       :from (:focus/retained-from manifest)})
                (:migrated manifest)
                (conj {:reason :priority-pin-migrated
                       :migration (:migrated manifest)})
                (:migrated-cas manifest)
                (conj {:reason :content-addressed-migration
                       :migration (:migrated-cas manifest)}))
        object-mismatches (mapcat :mismatches
                                  [(run-data/verify-index dir "input.edn")
                                   (run-data/verify-index dir "pass.edn")])
        mismatches (into (into (into unlisted focus-version-mismatches)
                               object-mismatches)
                         (for [{:keys [file] :as entry} (:files manifest)
                              :let [f (io/file dir file)
                                    actual (when (.isFile f) (sha256 f))]
                              :when (not= actual (:sha256 entry))]
                          {:file file
                           :manifest-sha256 (:sha256 entry)
                           :actual-sha256 actual}))]
    {:ok? (empty? mismatches) :mismatches (vec mismatches) :notes notes}))

;; ------------------------------------------- priority pin migration (read-only by default)

(defn migrate-priority-run!
  "Remove a repeated per-row focus pin from one sealed priority.edn. Dry-run
  unless :write? is true. A row set is eligible only when every row carries
  exactly the manifest pin."
  ([dir] (migrate-priority-run! dir {}))
  ([dir {:keys [write? at] :or {write? false}}]
   (let [dir (io/file dir)
         manifest-file (io/file dir "manifest.edn")
         priority-file (io/file dir "priority.edn")]
     (cond
       (not (.isFile manifest-file)) {:run-id (.getName dir) :status :no-manifest}
       (not (.isFile priority-file)) {:run-id (.getName dir) :status :no-priority}
       :else
       (let [manifest (edn/read-string (slurp manifest-file))
             rows (edn/read-string (slurp priority-file))
             manifest-pin (get-in manifest [:focus-relation-input :evidence-pin])
             pinned (filter #(contains? % :evidence-pin) rows)
             before (.length priority-file)]
         (cond
           (empty? pinned)
           {:run-id (.getName dir) :status :unchanged
            :before-bytes before :after-bytes before :saved-bytes 0}

           (or (not= (count pinned) (count rows))
               (some #(not= manifest-pin (:evidence-pin %)) pinned))
           {:run-id (.getName dir) :status :pin-mismatch
            :before-bytes before :after-bytes before :saved-bytes 0}

           :else
           (let [new-rows (mapv #(dissoc % :evidence-pin) rows)
                 text (print-edn new-rows)
                 after (alength (.getBytes text "UTF-8"))
                 old-sha (sha256 priority-file)
                 new-sha (sha256 (.getBytes text "UTF-8"))
                 migration {:from-sha old-sha
                            :at (or at (str (java.time.Instant/now)))
                            :reason :pin-once}
                 new-manifest (-> manifest
                                  (update :files
                                          (fn [files]
                                            (mapv #(if (= "priority.edn" (:file %))
                                                     (assoc % :sha256 new-sha) %)
                                                  files)))
                                  (assoc-in [:priority-projection :sha256] new-sha)
                                  (assoc :migrated migration))]
             (when write?
               (spit priority-file text)
               (spit manifest-file (print-edn new-manifest)))
             {:run-id (.getName dir)
              :status (if write? :migrated :would-migrate)
              :before-bytes before :after-bytes after
              :saved-bytes (- before after)
              :from-sha old-sha :to-sha new-sha})))))))

(defn migrate-priority-pins!
  "Plan or perform the pin-once migration for every run directory under ROOT.
  Dry-run is the default. Directories without a completed manifest are listed
  and never touched."
  ([root] (migrate-priority-pins! root {}))
  ([root opts]
   (let [dirs (->> (.listFiles (io/file root))
                   (filter #(.isDirectory ^java.io.File %))
                   (sort-by #(.getName ^java.io.File %)))
         runs (mapv #(migrate-priority-run! % opts) dirs)]
     {:root (str root)
      :write? (boolean (:write? opts))
      :runs runs
      :outcomes (frequencies (map :status runs))
      :before-bytes (reduce + 0 (keep :before-bytes runs))
      :after-bytes (reduce + 0 (keep :after-bytes runs))
      :saved-bytes (reduce + 0 (keep :saved-bytes runs))})))

;; ----------------------------------------- content-addressed run migration

(defn- delete-temp-tree! [root]
  (doseq [f (reverse (file-seq (io/file root)))]
    (when-not (.delete ^java.io.File f)
      (throw (ex-info "Could not remove migration temp file" {:path (str f)})))))

(defn- replace-file! [file text]
  (let [file (io/file file)
        tmp (io/file (.getParentFile file)
                     (str "." (.getName file) "." (java.util.UUID/randomUUID) ".tmp"))]
    (spit tmp text)
    (try
      (java.nio.file.Files/move
       (.toPath tmp) (.toPath file)
       (into-array java.nio.file.CopyOption
                   [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                    java.nio.file.StandardCopyOption/REPLACE_EXISTING]))
      (catch java.nio.file.AtomicMoveNotSupportedException _
        (java.nio.file.Files/move
         (.toPath tmp) (.toPath file)
         (into-array java.nio.file.CopyOption
                     [java.nio.file.StandardCopyOption/REPLACE_EXISTING]))))))

(defn migrate-cas-run!
  "Plan or migrate one sealed legacy run. Dry-run unless :write? is true."
  ([dir] (migrate-cas-run! dir {}))
  ([dir {:keys [write? at root known-shas probe-root] :or {write? false}}]
   (let [dir (io/file dir)
         root (io/file (or root (.getParentFile dir)))
         manifest-file (io/file dir "manifest.edn")
         input-file (io/file dir "input.edn")
         pass-file (io/file dir "pass.edn")
         cluster-file (io/file dir "work-clusters.json")]
     (cond
       (not (.isFile manifest-file)) {:run-id (.getName dir) :status :no-manifest}
       (or (not (.isFile input-file)) (not (.isFile pass-file)))
       {:run-id (.getName dir) :status :missing-run-data}
       :else
       (let [raw-input (edn/read-string (slurp input-file))
             raw-pass (edn/read-string (slurp pass-file))]
         (if (and (run-data/index? raw-input) (run-data/index? raw-pass)
                  (not (.isFile cluster-file)))
           (let [mismatches (mapcat :mismatches
                                    [(run-data/verify-index dir "input.edn")
                                     (run-data/verify-index dir "pass.edn")])]
             (if (seq mismatches)
               {:run-id (.getName dir) :status :object-invalid
                :mismatches (vec mismatches)}
               {:run-id (.getName dir) :status :unchanged
                :before-bytes (+ (.length input-file) (.length pass-file))
                :after-bytes (+ (.length input-file) (.length pass-file))
                :objects-added 0}))
           (let [logical-input (run-data/read-run-file dir "input.edn")
                 logical-pass (run-data/read-run-file dir "pass.edn")
                 own-temp? (nil? probe-root)
                 temp-root (or (some-> probe-root io/file)
                               (.toFile (java.nio.file.Files/createTempDirectory
                                         "giraffe-cas-migration-"
                                         (make-array java.nio.file.attribute.FileAttribute 0))))]
             (try
               (let [indexes (run-data/make-indexes! temp-root logical-input logical-pass)
                     temp-run (io/file temp-root "probe")
                     _ (.mkdirs temp-run)
                     input-text (run-data/canonical-edn (:input-index indexes))
                     pass-text (run-data/canonical-edn (:pass-index indexes))
                     _ (spit (io/file temp-run "input.edn") input-text)
                     _ (spit (io/file temp-run "pass.edn") pass-text)
                     ;; Value equality of the parsed data, not of two
                     ;; pretty-printed strings: pprint of a multi-MB run took
                     ;; minutes, so the all-run forecast never finished.
                     equal? (and (= logical-input
                                    (run-data/read-run-file temp-run "input.edn"))
                                 (= logical-pass
                                    (run-data/read-run-file temp-run "pass.edn")))
                     existing (set (filter #(or (contains? (or known-shas #{}) %)
                                                (some? (run-data/object-bytes root %)))
                                           (:object-shas indexes)))
                     added (remove existing (:object-shas indexes))
                     new-objects (into {} (map (fn [sha]
                                                 [sha (alength ^bytes (run-data/object-bytes temp-root sha))]))
                                       added)
                     added-bytes (reduce + 0 (vals new-objects))
                     before (+ (.length input-file) (.length pass-file)
                               (if (.isFile cluster-file) (.length cluster-file) 0))
                     after (+ (alength (.getBytes input-text "UTF-8"))
                              (alength (.getBytes pass-text "UTF-8")) added-bytes)]
                 (if-not equal?
                   {:run-id (.getName dir) :status :logical-mismatch
                    :before-bytes before :after-bytes before :objects-added 0}
                   (let [manifest (edn/read-string (slurp manifest-file))
                         old-files (into {} (map (juxt :file :sha256)) (:files manifest))
                         migration {:from (select-keys old-files
                                                       ["input.edn" "pass.edn" "work-clusters.json"])
                                    :at (or at (str (java.time.Instant/now))) :reason :cas}
                         new-manifest (-> manifest
                                          (update :files
                                                  (fn [files]
                                                    (->> files
                                                         (remove #(= "work-clusters.json" (:file %)))
                                                         (mapv #(case (:file %)
                                                                  "input.edn" (assoc % :sha256 (sha256 (.getBytes input-text "UTF-8")))
                                                                  "pass.edn" (assoc % :sha256 (sha256 (.getBytes pass-text "UTF-8")))
                                                                  %)))))
                                          (assoc :migrated-cas migration
                                                 :content-addressed
                                                 {:schema run-data/index-schema
                                                  :object-count (count (:object-shas indexes))}))]
                     (when write?
                       (run-data/make-indexes! root logical-input logical-pass)
                       (replace-file! input-file input-text)
                       (replace-file! pass-file pass-text)
                       (replace-file! manifest-file (print-edn new-manifest))
                       (when (.isFile cluster-file) (.delete cluster-file)))
                     {:run-id (.getName dir)
                      :status (if write? :migrated :would-migrate)
                      :before-bytes before :after-bytes after
                      :saved-bytes (- before after)
                      :objects-added (count added) :object-bytes-added added-bytes
                      :new-objects new-objects})))
               (finally (when own-temp? (delete-temp-tree! temp-root)))))))))))

(defn migrate-cas-runs!
  "Dry-run or migrate sealed runs older than ten minutes under ROOT."
  ([root] (migrate-cas-runs! root {}))
  ([root opts]
   (let [now (System/currentTimeMillis)
         probe-root (.toFile (java.nio.file.Files/createTempDirectory
                              "giraffe-cas-forecast-"
                              (make-array java.nio.file.attribute.FileAttribute 0)))
         dirs (->> (.listFiles (io/file root))
                   (filter #(.isDirectory ^java.io.File %))
                   (sort-by #(.getName ^java.io.File %)))
         known (atom #{})
         runs (mapv (fn [dir]
                      (let [result
                            (if (or (not (.isFile (io/file dir "manifest.edn")))
                                    (< (- now (.lastModified ^java.io.File dir)) 600000))
                              {:run-id (.getName ^java.io.File dir) :status :active-or-unsealed}
                              (migrate-cas-run! dir (assoc opts :root root
                                                          :known-shas @known
                                                          :probe-root probe-root)))]
                        (swap! known into (keys (:new-objects result)))
                        result))
                    dirs)
         all-new (apply merge (keep :new-objects runs))
         public-runs (mapv #(dissoc % :new-objects) runs)
         result {:root (str root) :write? (boolean (:write? opts)) :runs public-runs
      :outcomes (frequencies (map :status public-runs))
      :before-bytes (reduce + 0 (keep :before-bytes public-runs))
      :after-bytes (+ (reduce + 0 (keep #(when (:after-bytes %) (- (:after-bytes %) (:object-bytes-added % 0))) public-runs))
                      (reduce + 0 (vals all-new)))
      :saved-bytes (- (reduce + 0 (keep :before-bytes public-runs))
                      (+ (reduce + 0 (keep #(when (:after-bytes %) (- (:after-bytes %) (:object-bytes-added % 0))) public-runs))
                         (reduce + 0 (vals all-new))))
      :objects-added (count all-new)
                 :object-bytes-added (reduce + 0 (vals all-new))}]
     (delete-temp-tree! probe-root)
     result)))

;; -------------------------------------------------- freshness (no write)

(defn- field-run?
  "Does this run's manifest describe the missions Giraffe field (not a
  tickets-only run)?  Mirrors the consumer-side filter
  futon2.aif.full-loop-runtime/missions-giraffe-manifest?: a manifest
  whose :sources carries :tickets-index fed the tickets adapter and is
  not the field a click consumes."
  [manifest]
  (not (contains? (:sources manifest) :tickets-index)))

(defn- file-stamp [^java.io.File f]
  [(.getName f) (.length f) (.lastModified f)])

(defn- run-fingerprint
  "What newest-field-run's answer for DIR depends on: every file in the run
  directory, the shared object store under ROOT (objects.sqlite, its WAL,
  and the legacy objects/ tree), and the focus schema verify-run checks.  Any write, including a planted or edited
  file, changes a size or an mtime, and the cached answer is dropped."
  [root dir]
  [focus-schema
   (->> (or (.listFiles (io/file dir)) []) (map file-stamp) sort vec)
   (mapv #(file-stamp (io/file root %))
         ["objects.sqlite" "objects.sqlite-wal" "objects"])])

;; One stable monitor per directory protects both caches, even across a
;; change to the shared store fingerprint while a hash is in progress.
(defonce ^:private field-run-locks (atom {}))
;; dir path -> {:fingerprint fp :result <newest-field-run entry or nil>}
(defonce ^:private field-run-cache (atom {}))
;; [dir path, sha256 of input.edn's bytes] -> logical sha of the input.
;; input.edn indexes content-addressed objects, so once verify-run has
;; passed its logical value is fixed by its bytes; this survives the object
;; store changing under a new mint, which only forces verify-run again.
(defonce ^:private input-sha-cache (atom {}))

(defn- input-logical-sha [dir]
  (let [k [(.getAbsolutePath (io/file dir))
           (sha256 (java.nio.file.Files/readAllBytes
                    (.toPath (io/file dir "input.edn"))))]]
    (or (get @input-sha-cache k)
        (let [v (run-data/logical-sha (run-data/read-run-file dir "input.edn"))]
          (swap! input-sha-cache assoc k v)
          v))))

(defn- field-run-entry
  "newest-field-run's answer for one run directory, or nil.  Uncached."
  [dir]
  (let [manifest (edn/read-string (slurp (io/file dir "manifest.edn")))]
    (when (and (field-run? manifest)
               (:ok? (verify-run dir)))
      {:run-id (.getName ^java.io.File dir)
       :focus-sha256 (get-in manifest [:focus-relation-input :content-sha256])
       :input-sha256 (input-logical-sha dir)})))

(defn- cached-field-run-entry [root dir]
  (let [path (.getAbsolutePath ^java.io.File dir)
        lock (or (get @field-run-locks path)
                 (get (swap! field-run-locks update path #(or % (Object.))) path))]
    (locking lock
      ;; Recheck after waiting: the run or its object store may have changed.
      (let [fp (run-fingerprint root dir)
            hit (get @field-run-cache path)]
        (if (= fp (:fingerprint hit))
          (:result hit)
          (try
            (let [result (field-run-entry dir)]
              (swap! field-run-cache assoc path {:fingerprint fp :result result})
              result)
            ;; Continue the scan as before, but let the next caller retry.
            (catch Exception _ nil)))))))

(defn newest-field-run
  "The newest verified run under ROOT whose manifest describes the
  missions field (runs are ordered by directory name, the same
  newest-first order futon2's find-giraffe-run uses).  Returns
  {:run-id ... :input-sha256 ...} for the first run that verifies
  under verify-run, or nil when none does.  Read-only.

  Each directory's answer is cached against a fingerprint of its files and
  of the object store (run-fingerprint). Concurrent callers share the
  computation for a directory, so repeated calls -- the watcher
  asks every cycle -- do not re-verify the run or re-hash its input, which
  took ~25 s of pprint per call on a 3 MB input (2026-11-30)."
  [root]
  ;; Top-level run directories only: file-seq walked objects/ (tens of
  ;; thousands of shared run-data files) on every mint.
  (->> (or (.listFiles (io/file root)) [])
       (filter #(.isDirectory ^java.io.File %))
       (remove #(= "objects" (.getName ^java.io.File %)))
       (sort-by #(.getName ^java.io.File %) #(compare %2 %1))
       (some #(cached-field-run-entry root %))))

(defn check-freshness
  "Compare the adapter input freshly computed from the same sources the
  field is minted from with the input of the newest verified field run
  under ROOT.  Prints one machine-readable block and writes NOTHING --
  this is the staleness probe the WM click preparation gates its mint
  on (deficits row Q1-GIRAFFE-FIELD-STALENESS)."
  [{:keys [root adapter-result]}]
  (let [adapter-sha (sha256 (.getBytes ^String (print-edn (:input adapter-result))
                                       "UTF-8"))
        newest (newest-field-run root)
        newest-sha (:input-sha256 newest)
        fresh? (boolean (and newest-sha (= newest-sha adapter-sha)))]
    (println "giraffe-check-fresh")
    (println "adapter-input-sha256:" adapter-sha)
    (println "newest-verified-run-id:" (or (:run-id newest) "-"))
    (println "newest-verified-input-sha256:" (or newest-sha "-"))
    (println "fresh:" (if fresh? "true" "false"))
    {:fresh? fresh? :newest newest :adapter-input-sha256 adapter-sha}))

(def ^:dynamic *comparison-store*
  "Where build-adapter-result looks up and (when :store? is true) stores
  status comparisons: {:root <giraffe root> :store? bool}. Nil means the
  process-local front only. A dynamic binding rather than an invocation
  field, so a persisted mint invocation replays unchanged."
  nil)

(defn build-adapter-result
  "Build exactly the adapter input named by a persisted mint invocation."
  [{:keys [source edges repos readings-root only-ids reading-checker-env]
    :or {source "tickets"}}]
  (let [{:keys [root store?]} *comparison-store*
        computed (atom [])
        combined? (= "missions-excursions" source)
        missions? (or combined? (= "missions" source))
        repo-roots (when missions? (or (seq repos) gm/default-repos))
        readings-generation (when readings-root
                              (corpus-generation/resolve-generation readings-root))
        resolved-readings-root (:path readings-generation)
        reading-batches (when readings-root
                          (->> (file-seq (io/file resolved-readings-root))
                               (filter #(.isFile %))
                               (filter #(re-matches #"batch-.*\.jsonl" (.getName %)))
                               (sort-by #(.getName %))
                               (mapv #(.getAbsolutePath %))))]
    (when (and readings-root (not combined?))
      (throw (ex-info "readings-root requires missions-excursions"
                      {:kind :giraffe/readings-source-mismatch})))
    (when (and readings-root (empty? reading-batches))
      (throw (ex-info "readings-root contains no batches"
                      {:kind :giraffe/readings-empty :root readings-root})))
    (-> (if missions?
          ((if combined? excursions/missions-and-excursions->input gm/missions->input)
           {:repos repo-roots :edges-file edges :only only-ids
            :include-tickets (boolean readings-root)
            :reading-checker (when readings-root
                               (str (io/file resolved-readings-root "check_edges.py")))
            :members-file (when readings-root
                            (str (io/file resolved-readings-root "members.json")))
            :reading-batches reading-batches
            :reading-checker-env
            (configured-reading-checker-env (System/getenv "FUTON_WM_CODE_ROOT")
                                            reading-checker-env)
            :reading-scope (when readings-root
                             :population/missions-excursions-tickets)})
          (gt/tickets->input {:tickets-dir default-tickets-dir
                              :index-file default-index-file
                              :edges-file edges :only only-ids}))
        (update :input stale/annotate-input)
        (update :input status-contradictions/annotate-input
                {:root root :store? store? :computed computed})
        (assoc :status-contradictions/computed @computed)
        (cond-> readings-generation
          (assoc :readings-generation readings-generation)))))

(defn current-missions-freshness
  "Rebuild the newest field run's persisted invocation and compare inputs.
  Legacy runs without an invocation return nil rather than guessing."
  ([] (current-missions-freshness default-root))
  ([root]
   (let [newest (newest-field-run root)
         manifest (when newest
                    (edn/read-string
                     (slurp (io/file root (:run-id newest) "manifest.edn"))))
         invocation (:invocation manifest)]
     (when (and newest invocation)
       (let [adapter-result (binding [*comparison-store* {:root root}]
                              (build-adapter-result invocation))
             computed-sha (sha256 (.getBytes ^String
                                             (print-edn (:input adapter-result))
                                             "UTF-8"))
             run-sha (:input-sha256 newest)]
         {:fresh? (= computed-sha run-sha)
          :computed-sha256 computed-sha
          :run-sha256 run-sha
          :run-id (:run-id newest)})))))

;; ---------------------------------------------------------------- main

(defn- merge-args [args]
  (into {}
        (map (fn [[k v]] [(subs k 2) v]))
        (partition 2 args)))

(defn- observed-reading-census [focus-input]
  (if (contains? focus-input :needs-members)
    (set (map str (:needs-members focus-input)))
    (->> (:evidence-pin focus-input)
         (keep (fn [[id _]]
                 (when (str/starts-with? (str id) "giraffe-reading/")
                   (subs (str id) (count "giraffe-reading/")))))
         set)))

(defn- incomplete-focus
  "Typed refusal when Hou's needs read is not complete. The census is the
  needs read's own :needs-expected (giraffe-needs/expected-members: the
  members the writer publishes for the party's run), not this pass's input:
  the needs read is of the party's run, and the writer skips edges whose
  endpoints are not inventory items (CL-47 review: 93 vs 92 on every run)."
  [result]
  (let [input (:focus-input result)
        observed (observed-reading-census input)
        expected (set (map str (:needs-expected input)))
        missing (vec (sort (remove observed expected)))
        notice (some #(when (contains? #{:needs-unavailable :stale-index :truncated}
                                       (:reason %)) %)
                     (get-in result [:report :notices]))]
    (when (or notice (empty? expected) (seq missing))
      (cond-> {:status :refused
               :reason (or (:reason notice)
                           (if (empty? expected) :needs-unavailable :needs-incomplete))
               :expected (count expected)
               :missing-count (count missing)
               :missing-ids missing}
        (:detail notice) (assoc :detail (:detail notice))))))

(defn- read-run-edn [dir name]
  (if (contains? #{"input.edn" "pass.edn"} name)
    (run-data/read-run-file dir name)
    (edn/read-string (slurp (io/file dir name)))))

(def ^:private prior-scan-limit
  "Runs are minted every few minutes; a complete one is normally among the
  newest few. Bounded so a long outage cannot make each mint verify every
  run directory (265 of them at 45 MB each on 2026-11-17)."
  30)

(defn- prior-complete-focus [root]
  (when (and root (.isDirectory (io/file root)))
    (->> (.listFiles (io/file root))
         (filter #(.isDirectory ^java.io.File %))
         (sort-by #(.getName ^java.io.File %) #(compare %2 %1))
         (take prior-scan-limit)
         (some (fn [dir]
                 (try
                   (let [manifest (read-run-edn dir "manifest.edn")]
                     (when (and (= :complete (get-in manifest [:focus/completeness :status]))
                                (= :present (get-in manifest [:focus-relation-input :status]))
                                (:ok? (verify-run dir)))
                       {:run-id (.getName ^java.io.File dir)
                        :relations (into {}
                                         (keep (fn [{:keys [target relation]}]
                                                 (when relation [target relation])))
                                         (read-run-edn dir "priority.edn"))
                        :evidence-pin (get-in manifest [:focus-relation-input :evidence-pin])}))
                   (catch Exception _ nil)))))))

(defn retained-focus-input
  "Read Hou's six-hour operator window, restricted to this pass's targets.
  The pin records both the window and every evidence digest Hou read. The
  legacy function/CLI option name remains; WM manifests are no longer read.
  An incomplete needs read (CL-46: 0, 70 or 85 of 92 readings made bands
  flip) reuses the newest complete run's focus input, marked
  :focus/retained-from. With no complete run to reuse, the current input is
  used and marked :focus/completeness :incomplete."
  ([pass-output] (retained-focus-input pass-output {}))
  ([pass-output {:keys [root]}]
   (let [window {:until (str (java.time.Instant/now)) :window-hours 6}
         result (operator-focus/operator-focus window)
         focus-input (:focus-input result)
         refusal (incomplete-focus result)
         expected (count (:needs-expected focus-input))
         observed (count (observed-reading-census focus-input))
         relations (into {} (keep (fn [{:keys [id]}]
                                    (when-let [relation (get (:relations focus-input)
                                                             (if (keyword? id) (name id) (str id)))]
                                      [id relation]))) (:order pass-output))
         prior (when refusal (prior-complete-focus root))]
     (if prior
       {:relations (:relations prior)
        :evidence-pin (:evidence-pin prior)
        :focus/retained-from (:run-id prior)
        :focus/retention-reason (dissoc refusal :status)
        :focus/completeness {:status :retained :expected expected :observed observed}}
       (when (and (seq (get-in result [:report :focus])) (seq relations))
         {:relations relations
          :evidence-pin {:producer :hou :window window
                         :evidence-pin (:evidence-pin focus-input)
                         :header-ids (:header-ids focus-input)
                         :needs-members (vec (sort (observed-reading-census focus-input)))
                         :notices (get-in result [:report :notices])}
          :focus/completeness (if refusal
                                (merge {:status :incomplete :observed observed}
                                       (dissoc refusal :status))
                                {:status :complete :expected expected
                                 :observed observed})})))))

(defn mint!
  "Mint only changed logical input/focus content. :force? bypasses the check
   for explicit producer-code refreshes. Retained focus currently needs the
   pass's open-target set, so the pass still runs before this write decision."
  [{:keys [edges readings-root root repos force?]}]
  (let [root (or root default-root)
        invocation {:source "missions-excursions" :edges edges
                    :repos (or repos gm/default-repos) :readings-root readings-root
                    :with-retained-focus? true}
        adapter (binding [*comparison-store* {:root root :store? true}]
                  (build-adapter-result invocation))
        output (excursions/combined-pass (:input adapter))
        focus-input (retained-focus-input output {:input (:input adapter) :root root})
        input-sha (run-data/logical-sha (:input adapter))
        focus-sha (focus-content-sha focus-input)
        newest (newest-field-run root)]
    ;; Older manifests without the full focus-content digest cannot establish
    ;; equality of every supplied focus field. Mint once safely.
    (if (and (not force?) newest
             (= input-sha (:input-sha256 newest))
             (= focus-sha (:focus-sha256 newest)))
      {:status :unchanged :run-id (:run-id newest)
       :input-sha256 input-sha :focus-sha256 focus-sha}
      (let [result (write-run! {:root root :adapter-result adapter
                               :pass-output output :focus-relation-input focus-input
                               :invocation invocation :git-sha (git-head-sha) :edges-file edges})]
        {:status :minted :run-id (:run-id result)}))))

(defn -main
  "clojure -M -m futon3c.giraffe.run --edges <file> [--only <ids-file>]
  [--root <dir>] [--run-id <id>] [--source tickets|missions|missions-excursions]
  [--repos <comma-separated repo roots, missions source only>]
  [--readings-root <checked-reading-directory>]

  Runs the chosen source adapter (default tickets) plus the edges
  file, the Giraffe pass, and writes one run directory.  Prints the
  run dir and manifest path.  With --check-fresh computes the adapter
  input, compares it with the newest verified field run under --root,
  prints the freshness block and writes NOTHING (staleness probe).  A mint
  prints status-contradictions-computed: the ids whose comparisons it had
  to compute rather than reuse from the root's object store."
  [& args]
  (let [check-fresh? (some #{ "--check-fresh" } args)
        with-retained-focus? (some #{"--with-retained-focus"} args)
        {:strs [edges only root run-id source repos readings-root]}
        (merge-args (remove #{"--check-fresh" "--with-retained-focus"} args))
        source (or source "tickets")
        _ (when (str/blank? (str edges))
            (throw (ex-info "--edges <file> is required"
                            {:kind :giraffe/edges-required})))
        _ (when-not (contains? #{"tickets" "missions" "missions-excursions"} source)
            (throw (ex-info "--source must be tickets or missions"
                            {:kind :giraffe/unknown-source
                             :source source})))
        only-ids (when only
                   (vec (remove str/blank? (str/split (slurp only) #"\s+"))))
        combined? (= "missions-excursions" source)
        missions? (or combined? (= "missions" source))
        repo-roots (when missions?
                     (or (when repos
                           (vec (remove str/blank?
                                        (map str/trim (str/split repos #",")))))
                         gm/default-repos))
        invocation {:source source :edges edges :repos repo-roots
                    :readings-root readings-root :only-ids only-ids
                    :with-retained-focus? (boolean with-retained-focus?)}
        ;; A mint stores its comparisons; the --check-fresh probe only reads.
        adapter-result (binding [*comparison-store*
                                 {:root root :store? (not check-fresh?)}]
                          (build-adapter-result invocation))
        pass-output ((if combined? excursions/combined-pass gp/pass) (:input adapter-result))
        focus-relation-input
        (when with-retained-focus?
          (retained-focus-input pass-output {:input (:input adapter-result)
                                             :root (or root default-root)}))
        _ (when check-fresh?
            (check-freshness {:root (or root default-root)
                              :adapter-result adapter-result})
            (System/exit 0))
        result (write-run! {:root (or root default-root)
                            :run-id run-id
                            :adapter-result adapter-result
                            :pass-output pass-output
                            :focus-relation-input focus-relation-input
                            :invocation invocation
                            :git-sha (git-head-sha)
                            :index-file (when-not missions? default-index-file)
                            :edges-file edges})]
    (println "run dir:" (:dir result))
    (println "run id:" (:run-id result))
    ;; The mint's own input digest, same convention as check-freshness, so
    ;; the caller can confirm the write matches the input it probed with
    ;; WITHOUT a third JVM start (2026-10-31: probe+mint+re-probe took the
    ;; click preparation past five minutes when it minted twice).
    (println "status-contradictions-computed:"
             (count (:status-contradictions/computed adapter-result))
             (pr-str (:status-contradictions/computed adapter-result)))
    (println "input-sha256:" (sha256 (.getBytes ^String
                                              (print-edn (:input adapter-result))
                                              "UTF-8")))
    (println "open:" (get-in pass-output [:counts :open])
             "ready:" (get-in pass-output [:counts :ready])
             "ready ignoring externals:"
             (get-in pass-output [:counts :ready-ignoring-externals]))
    (System/exit 0)))
