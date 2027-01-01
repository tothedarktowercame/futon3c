(ns futon3c.giraffe.run-test
  "M-giraffe stage 1 packet 3 acceptance tests: the run writer.  All
  writes go to a temp root, never the real storage root."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.giraffe.excursions :as excursions]
            [futon3c.giraffe.pass :as gp]
            [futon3c.giraffe.run :as gr]
            [futon3c.giraffe.run-data :as run-data]
            [futon3c.giraffe.object-migration :as object-migration]
            [futon3c.arxana.giraffe-needs :as giraffe-needs]
            [futon3c.circus.operator-focus :as operator-focus]
            [futon3c.giraffe.tickets :as gt])
  (:import [java.util.concurrent CountDownLatch CyclicBarrier TimeUnit]))

;; Original adapter printer, including normalization of map keys and sets.
(defn- adapter-sorted [x]
  (cond
    (map? x) (into (sorted-map) (map (fn [[k v]] [(adapter-sorted k) (adapter-sorted v)])) x)
    (sequential? x) (mapv adapter-sorted x)
    (set? x) (into (sorted-set) (map adapter-sorted) x)
    :else x))

(defn- adapter-reference [x]
  (with-out-str (pp/pprint (adapter-sorted x))))

(defn- object-count [root]
  (with-open [c (run-data/connect-objects root false)
              s (.createStatement c)
              r (.executeQuery s "SELECT count(*) FROM objects")]
    (.next r) (.getLong r 1)))

(defn- plant-object! [root sha body]
  (with-open [c (run-data/connect-objects root true)
              s (.prepareStatement c (if body "UPDATE objects SET body=? WHERE sha=?"
                                            "DELETE FROM objects WHERE sha=?"))]
    (if body
      (do (.setBytes s 1 (.getBytes ^String body "UTF-8")) (.setString s 2 sha))
      (.setString s 1 sha))
    (.executeUpdate s)))

(def tickets-dir "holes/tickets")
(def index-file "holes/tickets/tickets-index.edn")
(def edges-file "test/resources/giraffe/pilot1-edges.json")
(def ids-file "test/resources/giraffe/pilot1-ids.txt")

(def pilot1-ids
  (vec (remove str/blank? (str/split (slurp ids-file) #"\s+"))))

(defn- temp-root [tag]
  (let [root (str (System/getProperty "java.io.tmpdir") "/giraffe-run-" tag "-"
                  (System/currentTimeMillis) "-" (rand-int 100000))]
    (.mkdirs (io/file root))
    root))

(defn- pilot-run
  "Adapter + pass + write, all inside ROOT (a temp dir)."
  ([root] (pilot-run root {}))
  ([root write-opts]
   (let [adapter-result (gt/tickets->input
                         {:tickets-dir tickets-dir :index-file index-file
                          :edges-file edges-file :only pilot1-ids})
         pass-output (gp/pass (:input adapter-result))
         written (gr/write-run! (merge
                                {:root root
                                 :adapter-result adapter-result
                                 :pass-output pass-output
                                 ;; a real current-format sha: the first
                                 ;; commit whose writer seals work-clusters.json
                                 :git-sha "e90fe14bb3c181964f8d8b239e5bff16225dff37"
                                 :index-file index-file
                                 :edges-file edges-file}
                                write-opts))]
     {:adapter-result adapter-result
      :pass-output pass-output
      :written written})))

(deftest pilot-1-run-on-disk
  (let [root (temp-root "pilot")
        {:keys [adapter-result pass-output written]} (pilot-run root)
        dir (io/file (:dir written))]
    (testing "every file exists"
      (doseq [f ["input.edn" "rejected.edn" "pass.edn" "report.md" "manifest.edn"]]
        (is (.isFile (io/file dir f)) (str f " missing"))))
    (is (not (.exists (io/file dir "work-clusters.json"))))
    (testing "every manifest sha matches the file on disk"
      (is (:ok? (gr/verify-run (str dir))))
      (is (= [] (:mismatches (gr/verify-run (str dir))))))
    (testing "pass.edn round-trips to a value equal to the pass output"
      (is (= pass-output (run-data/read-run-file dir "pass.edn"))))
    (testing "input.edn round-trips to the adapter's pass input"
      (is (= (:input adapter-result)
             (run-data/read-run-file dir "input.edn"))))
    (testing "manifest pins the source files it read"
      (is (= (gr/sha256 (io/file index-file))
             (get-in (:manifest written) [:sources :tickets-index :sha256])))
      (is (= (gr/sha256 (io/file edges-file))
             (get-in (:manifest written) [:sources :edges :sha256])))
      (is (re-matches #"[0-9a-f]{40}" (str (:git-sha (:manifest written))))))
    (testing "report lists each open id exactly once in each order column"
      (let [report (slurp (io/file dir "report.md"))
            opens (set (map :id (:order pass-output)))]
        (is (= 13 (count opens)))
        (is (= 13 (get-in pass-output [:counts :open])))
        (is (= 13 (count (re-seq #"(?m)^\| T-" report)))
            "13 table rows: one per open item, so 13 ids per column")
        (doseq [id opens
                :let [table (str/join "\n" (re-seq #"(?m)^\| T-.*$" report))]]
          (is (= 2 (count (re-seq (re-pattern (str "\\b" (name id) "\\b")) table)))
              (str (name id)
                   " must occur exactly once per column, twice in the row")))))))

(deftest manifest-records-resolved-readings-generation
  (let [root (temp-root "generation-manifest")
        adapter-result (assoc
                        (gt/tickets->input
                         {:tickets-dir tickets-dir :index-file index-file
                          :edges-file edges-file :only pilot1-ids})
                        :readings-generation
                        {:pointer "/compat/corpus" :path "/generations/abc"
                         :digest "abc"})
        pass-output (gp/pass (:input adapter-result))
        written (gr/write-run! {:root root :adapter-result adapter-result
                                :pass-output pass-output :edges-file edges-file})]
    (is (= {:pointer "/compat/corpus" :path "/generations/abc" :digest "abc"}
           (get-in written [:manifest :readings-generation])))))

(deftest planted-edit-is-reported-by-verify-run
  (let [root (temp-root "planted")
        {:keys [written]} (pilot-run root)
        dir (str (:dir written))]
    (is (:ok? (gr/verify-run dir)))
    (spit (io/file dir "pass.edn")
          (str "(planted " (rand-int 100000) ")"))
    (let [{:keys [ok? mismatches]} (gr/verify-run dir)]
      (is (not ok?))
      (is (= ["pass.edn"] (map :file mismatches))))))

(deftest two-writes-of-the-same-input-are-deterministic
  (let [root (temp-root "determinism")
        {:keys [adapter-result] w1 :written} (pilot-run root)
        w2 (:written (pilot-run root))
        id1 (:run-id w1) id2 (:run-id w2)]
    (is (not= id1 id2) "timestamps differ, so run ids differ")
    (is (str/ends-with? id1 (subs (gr/sha256 (adapter-reference (:input adapter-result))) 0 8)))
    (is (= (adapter-reference (:manifest w1)) (slurp (io/file (:dir w1) "manifest.edn"))))
    (is (= (adapter-reference (:rejected adapter-result)) (slurp (io/file (:dir w1) "rejected.edn"))))
    (is (= (subs id1 (- (count id1) 8)) (subs id2 (- (count id2) 8)))
        "the hash part of the run id is the sha of the same input")
    (is (= (slurp (io/file (:dir w1) "pass.edn"))
           (slurp (io/file (:dir w2) "pass.edn")))
        "pass.edn bytes are identical for the same input")))

(deftest focus-input-writes-pinned-priority-without-changing-pass-bytes
  (let [root (temp-root "priority")
        baseline (:written (pilot-run root {:run-id "without-focus"}))
        pass-output (:pass-output (pilot-run (temp-root "priority-source")))
        relations (into {} (map (fn [{:keys [id]}] [id :associated])
                                (:order pass-output)))
        focused (:written
                 (pilot-run root {:run-id "with-focus"
                                  :focus-relation-input
                                  {:relations relations
                                   :evidence-pin {:sha256 "received-focus-sha"}}
                                  :priority-cutoff 3}))
        baseline-dir (io/file (:dir baseline))
        focused-dir (io/file (:dir focused))
        priority-file (io/file focused-dir "priority.edn")]
    (is (.isFile priority-file))
    (is (= (gr/sha256 priority-file)
           (get-in (:manifest focused) [:priority-projection :sha256])))
    (is (= :present (get-in (:manifest focused) [:priority-projection :status])))
    (is (not-any? #(contains? % :evidence-pin)
                  (edn/read-string (slurp priority-file))))
    (is (= {:status :absent :reason :focus-relation-input-absent}
           (dissoc (get-in (:manifest baseline) [:focus-relation-input]) :content-sha256)))
    (is (not (.exists (io/file baseline-dir "priority.edn"))))
    (is (= (slurp (io/file baseline-dir "pass.edn"))
           (slurp (io/file focused-dir "pass.edn")))
        "the optional projection does not alter pass.edn bytes")))

(defn- make-legacy-priority-pin! [written]
  (let [dir (io/file (:dir written))
        priority-file (io/file dir "priority.edn")
        manifest-file (io/file dir "manifest.edn")
        manifest (edn/read-string (slurp manifest-file))
        pin (get-in manifest [:focus-relation-input :evidence-pin])
        rows (mapv #(assoc % :evidence-pin pin)
                   (edn/read-string (slurp priority-file)))]
    (spit priority-file (pr-str rows))
    (let [old-sha (gr/sha256 priority-file)
          manifest (-> manifest
                       (update :files (fn [files]
                                        (mapv #(if (= "priority.edn" (:file %))
                                                 (assoc % :sha256 old-sha) %) files)))
                       (assoc-in [:priority-projection :sha256] old-sha))]
      (spit manifest-file (pr-str manifest))
      {:dir dir :old-sha old-sha :pin pin})))

(deftest priority-pin-migration-is-verified-idempotent-and-fails-closed
  (let [root (temp-root "priority-migration")
        pass-output (:pass-output (pilot-run (temp-root "priority-migration-source")))
        relations (into {} (map (fn [{:keys [id]}] [id :associated]) (:order pass-output)))
        written (:written (pilot-run root {:run-id "legacy-pin"
                                           :focus-relation-input
                                           {:relations relations
                                            :evidence-pin {:fixture "pin"}}}))
        focus-version (get-in written [:manifest :focus/version])
        {:keys [dir old-sha]} (make-legacy-priority-pin! written)
        before (slurp (io/file dir "priority.edn"))
        dry (gr/migrate-priority-pins! root)]
    (is (= :would-migrate (get-in dry [:runs 0 :status])))
    (is (= before (slurp (io/file dir "priority.edn"))) "dry-run writes nothing")
    (let [migrated (gr/migrate-priority-pins!
                    root {:write? true :at "2026-11-18T00:00:00Z"})]
      (is (pos? (:saved-bytes migrated)))
      (is (:ok? (gr/verify-run dir)))
      (is (= focus-version
             (:focus/version (edn/read-string (slurp (io/file dir "manifest.edn"))))))
      (is (= {:from-sha old-sha :at "2026-11-18T00:00:00Z" :reason :pin-once}
             (:migrated (edn/read-string (slurp (io/file dir "manifest.edn"))))))
      (is (some #(= :priority-pin-migrated (:reason %)) (:notes (gr/verify-run dir))))
      (is (= (gr/sha256 (io/file dir "priority.edn"))
             (get-in (edn/read-string (slurp (io/file dir "manifest.edn")))
                     [:priority-projection :sha256]))
          "both manifest sha locations follow the migrated file")
      (is (= :unchanged (get-in (gr/migrate-priority-pins! root {:write? true})
                                [:runs 0 :status])))
      (let [manifest-file (io/file dir "manifest.edn")
            manifest (edn/read-string (slurp manifest-file))]
        ;; Planted check: this is the manifest a broken migration would leave.
        (spit manifest-file
              (pr-str (update manifest :files
                              (fn [files]
                                (mapv #(if (= "priority.edn" (:file %))
                                         (assoc % :sha256 old-sha) %) files)))))
        (is (not (:ok? (gr/verify-run dir)))
            "forgetting the migrated priority sha must fail verification")))))

(deftest priority-pin-migration-skips-differing-row-pin
  (let [root (temp-root "priority-mismatch")
        pass-output (:pass-output (pilot-run (temp-root "priority-mismatch-source")))
        relations (into {} (map (fn [{:keys [id]}] [id :associated]) (:order pass-output)))
        written (:written (pilot-run root {:run-id "mismatch"
                                           :focus-relation-input
                                           {:relations relations :evidence-pin {:fixture "pin"}}}))
        {:keys [dir]} (make-legacy-priority-pin! written)
        priority-file (io/file dir "priority.edn")
        rows (edn/read-string (slurp priority-file))]
    (spit priority-file (pr-str (assoc-in rows [0 :evidence-pin] {:different true})))
    (is (= :pin-mismatch (get-in (gr/migrate-priority-pins! root) [:runs 0 :status])))))

(deftest focus-version-digest-is-order-stable-and-verified
  (let [pins-a {:producer :hou
                :evidence-pin [["turn-b" "sha-b"] ["turn-a" "sha-a"]]
                :header-ids ["header-b" "header-a"]}
        pins-b {:header-ids ["header-a" "header-b"]
                :evidence-pin [["turn-a" "sha-a"] ["turn-b" "sha-b"]]
                :producer :hou}
        root (temp-root "focus-version")
        run-a (:written (pilot-run root {:run-id "focus-version-a"
                                         :focus-relation-input
                                         {:relations {} :evidence-pin pins-a}}))
        run-b (:written (pilot-run root {:run-id "focus-version-b"
                                         :focus-relation-input
                                         {:relations {} :evidence-pin pins-b}}))]
    (is (= {:schema [:hou/focus 1]
            :digest (get-in run-a [:manifest :focus/version :digest])}
           (get-in run-a [:manifest :focus/version])))
    (is (= (get-in run-a [:manifest :focus/version])
           (get-in run-b [:manifest :focus/version])))
    (is (:ok? (gr/verify-run (:dir run-a))))))

(deftest focus-version-verifier-reports-tamper-and-legacy-absence
  (let [root (temp-root "focus-version-verifier")
        {:keys [written]}
        (pilot-run root {:run-id "focus-version-verifier"
                         :focus-relation-input
                         {:relations {}
                          :evidence-pin {:evidence-pin [["turn-a" "sha-a"]]}}})
        manifest-file (io/file (:dir written) "manifest.edn")
        original (edn/read-string (slurp manifest-file))]
    (spit manifest-file
          (pr-str (assoc-in original
                            [:focus-relation-input :evidence-pin :evidence-pin 0 1]
                            "tampered")))
    (let [verified (gr/verify-run (:dir written))]
      (is (not (:ok? verified)))
      (is (= :focus-version-mismatch
             (:reason (first (:mismatches verified))))))
    (spit manifest-file (pr-str (dissoc original :focus/version)))
    (let [verified (gr/verify-run (:dir written))]
      (is (:ok? verified))
      (is (= [{:reason :focus-version-absent}] (:notes verified))))))

(deftest retained-focus-mint-boundary-writes-priority
  (let [root (temp-root "hou-focus-mint")
        pass-output (:pass-output (pilot-run (temp-root "hou-focus-source")))
        relations (into {} (map (fn [{:keys [id]}] [(name id) :focus]) (:order pass-output)))
        windows (atom [])]
    (with-redefs [requiring-resolve (fn [_] (throw (ex-info "WM must not be called" {})))
                  operator-focus/operator-focus
                  (fn [window]
                    (swap! windows conj window)
                    {:report {:focus [{:item "fixture"}] :notices []}
                     :focus-input {:relations (assoc relations "M-outside" :focus)
                                   :evidence-pin [["turn-fixture" "digest"]]
                                   :header-ids ["hou-header-fixture"]}})]
      (let [input (gr/retained-focus-input pass-output)
            written (:written (pilot-run root {:run-id "hou-focus" :focus-relation-input input}))
            pin (get-in written [:manifest :focus-relation-input :evidence-pin])]
        (is (= #{:focus} (set (map :relation (read-string (slurp (io/file (:dir written) "priority.edn")))))))
        (is (= (set (map :id (:order pass-output))) (set (keys (:relations input)))))
        (is (= :hou (:producer pin)))
        (is (= [["turn-fixture" "digest"]] (:evidence-pin pin)))
        (is (= ["hou-header-fixture"] (:header-ids pin)))
        (is (= (first @windows) (:window pin)))
        (is (= 6 (get-in pin [:window :window-hours])))))
    (with-redefs [operator-focus/operator-focus (constantly {:report {:focus []} :focus-input {:relations {}}})]
      (let [input (gr/retained-focus-input pass-output)
            written (:written (pilot-run (temp-root "empty-hou") {:focus-relation-input input}))]
        (is (nil? input))
        (is (= :focus-relation-input-absent (get-in written [:manifest :focus-relation-input :reason])))))))

(defn- focus-fixture
  ([members] (focus-fixture members ["r1" "r2"]))
  ([members expected]
   {:report {:focus [{:item "M-a"}] :notices []}
    :focus-input {:relations {"M-a" (if (seq members) :focus :associated)}
                  :evidence-pin (mapv (fn [m] [(str "giraffe-reading/" m) (str "sha-" m)]) members)
                  :header-ids ["hou-header-fixture"]
                  :needs-members members
                  :needs-expected expected}}))

(defn- reading-input [members]
  {:items [{:id :M-a :state-group :open :source-order 0}]
   :edges (mapv (fn [m] {:from :M-a :to :M-a :class :needs :reading-member m}) members)})

(def ^:private one-pass
  {:order [{:id :M-a :rank 1 :status :ready :reason :ready}]
   :readiness {:M-a {:status :ready :reason :ready}}
   :counts {:open 1 :ready 1 :ready-ignoring-externals 1}})

(defn- mint-fixture [root run-id input fixture]
  (with-redefs [operator-focus/operator-focus (constantly fixture)]
    (let [focus (gr/retained-focus-input one-pass {:root root})]
      {:focus focus
       :written (gr/write-run! {:root root :run-id run-id
                                :adapter-result {:input input :rejected []}
                                :pass-output one-pass :focus-relation-input focus
                                :git-sha "e90fe14bb3c181964f8d8b239e5bff16225dff37"})})))

(deftest incomplete-needs-retains-last-complete-focus
  (let [root (temp-root "focus-retention")
        ;; The pass input carries a third member the needs writer skips (an
        ;; edge to a non-inventory item). Completeness follows the needs
        ;; read's own census, so r3 must not make every run incomplete.
        input (reading-input ["r1" "r2" "r3"])]
    (let [{:keys [focus written]} (mint-fixture root "complete-run" input (focus-fixture ["r1" "r2"]))]
      (is (= :complete (get-in focus [:focus/completeness :status])))
      (is (nil? (:focus/retained-from focus)))
      (is (= :complete (get-in written [:manifest :focus/completeness :status]))))
    (testing "a partial non-empty projection is incomplete (planted guard)"
      (let [{:keys [focus written]} (mint-fixture root "partial-run" input (focus-fixture ["r1"]))]
        (is (= "complete-run" (:focus/retained-from focus)))
        (is (= ["r2"] (get-in focus [:focus/retention-reason :missing-ids])))
        (is (= {:M-a :focus} (:relations focus)))
        (is (= "complete-run" (get-in written [:manifest :focus/retained-from])))
        (is (= (slurp (io/file root "complete-run" "priority.edn"))
               (slurp (io/file (:dir written) "priority.edn"))))
        (is (some #(= :focus-input-retained (:reason %))
                  (:notes (gr/verify-run (:dir written)))))))
    (testing "a typed unavailable/zero result retains the newest complete input"
      (let [{:keys [focus]} (mint-fixture root "zero-run" input
                                          (assoc-in (focus-fixture [] []) [:report :notices]
                                                    [{:reason :needs-unavailable}]))]
        (is (= "complete-run" (:focus/retained-from focus))
            "a retained run is not itself a complete source")))))

(deftest incomplete-needs-without-prior-is-marked-not-hidden
  (let [root (temp-root "focus-incomplete")
        {:keys [focus written]} (mint-fixture root "first-run" (reading-input ["r1" "r2"])
                                              (focus-fixture ["r1"]))]
    (is (nil? (:focus/retained-from focus)))
    (is (= {:status :incomplete :reason :needs-incomplete :observed 1 :expected 2
            :missing-count 1 :missing-ids ["r2"]}
           (get-in written [:manifest :focus/completeness])))
    (is (.exists (io/file (:dir written) "priority.edn"))
        "bands still come out, marked incomplete in the manifest")))

(deftest default-root-is-the-canonical-storage-root-never-tmp
  (is (= "/home/joe/code/storage/giraffe/" gr/default-root)))

;; Review (claude-13, 2026-10-27).
(deftest review-a-file-dropped-from-the-manifest-is-reported
  ;; wrong: verify-run checked only the files the manifest listed, so editing
  ;; pass.edn and deleting its manifest row passed.
  (let [root (temp-root "dropped")
        {:keys [written]} (pilot-run root)
        dir (str (:dir written))
        mf (io/file dir "manifest.edn")
        m (edn/read-string (slurp mf))]
    (spit (io/file dir "pass.edn") "(planted)")
    (spit mf (pr-str (update m :files
                             (fn [fs] (vec (remove #(= "pass.edn" (:file %)) fs))))))
    (let [{:keys [ok? mismatches]} (gr/verify-run dir)]
      (is (not ok?))
      (is (= [{:file "pass.edn" :missing-from-manifest true}] mismatches)))))

(deftest review-report-says-what-each-not-ready-item-waits-on
  (let [root (temp-root "waiting")
        {:keys [written]} (pilot-run root)
        report (slurp (io/file (str (:dir written)) "report.md"))]
    (is (str/includes? report "## Waiting on"))
    (is (str/includes? report "### T-cx-new-blocks-emacs (external)"))
    ;; every edge line is one line: no quote breaks out of its bullet
    (is (not-any? #(str/starts-with? % "**")
                (str/split-lines report)))))

;; --------------------------------------------------------------- verify-run
;; format compatibility (zai-4 repair, 2026-10-31): e90fe14bb added
;; work-clusters.json to the sealed file set, which made verify-run
;; reject every historical run whose manifest predates it.  These tests
;; Invented sealed fixtures: never read the operator's Giraffe store.
(def legacy-run-ids ["legacy-a" "legacy-b" "legacy-c"])
(def current-run-id "current-a")

(defn- copy-run [run-id tag]
  (let [dest (io/file (temp-root tag) run-id)
        files (cond-> ["input.edn" "rejected.edn" "pass.edn" "report.md"]
                (= run-id current-run-id) (conj "work-clusters.json"))]
    (.mkdirs dest)
    (doseq [file files] (spit (io/file dest file) "{:invented true}\n"))
    (spit (io/file dest "manifest.edn")
          (pr-str {:run-id run-id
                   :files (mapv (fn [file] {:file file :sha256 (gr/sha256 (io/file dest file))}) files)}))
    (str dest)))

(defn- run-dir-exists? [run-id] (boolean (some #{run-id} (conj legacy-run-ids current-run-id))))

(defn- write-legacy-run-fixture! [tag git-sha]
  (let [dir (io/file (temp-root tag) "legacy-run")
        files ["input.edn" "rejected.edn" "pass.edn" "report.md"]]
    (.mkdirs dir)
    (doseq [file files]
      (spit (io/file dir file) (str file " fixture\n")))
    (spit (io/file dir "manifest.edn")
          (pr-str {:run-id "legacy-run"
                   :git-sha git-sha
                   :files (mapv (fn [file]
                                  {:file file
                                   :sha256 (gr/sha256 (io/file dir file))})
                                files)}))
    (str dir)))

(deftest verify-run-resolves-format-in-source-checkout-not-process-cwd
  (let [legacy-sha "914f22e150ca793d532a8629b8bcf85553365e81"
        legacy-dir (write-legacy-run-fixture! "wrong-cwd-legacy" legacy-sha)
        nonsense-dir (write-legacy-run-fixture!
                      "wrong-cwd-undecidable" (apply str (repeat 40 \a)))
        empty-cwd (io/file (temp-root "empty-cwd"))
        original-cwd (System/getProperty "user.dir")]
    (try
      (System/setProperty "user.dir" (str empty-cwd))
      (is (= {:ok? true :mismatches []
              :notes [{:reason :focus-version-absent}]}
             (gr/verify-run legacy-dir)))
      (is (= {:ok? true :mismatches []
              :notes [{:reason :focus-version-absent}]}
             (gr/verify-run nonsense-dir)))
      (finally
        (System/setProperty "user.dir" original-cwd)))))

(deftest legacy-runs-verify-their-original-sealed-files
  (doseq [id legacy-run-ids
          :when (run-dir-exists? id)]
    (let [copy (copy-run id "legacy-ok")]
      (testing id
        (is (:ok? (gr/verify-run copy)))
        (is (= [] (:mismatches (gr/verify-run copy))))))))

(deftest current-run-verifies-with-work-clusters
  (when-let [copy (and (run-dir-exists? current-run-id)
                       (copy-run current-run-id "current-ok"))]
    (is (:ok? (gr/verify-run copy)))
    (is (= [] (:mismatches (gr/verify-run copy))))))

(deftest legacy-run-with-edited-bytes-fails
  (when-let [copy (and (run-dir-exists? (first legacy-run-ids))
                       (copy-run (first legacy-run-ids) "legacy-edit"))]
    (spit (io/file copy "pass.edn") "(planted)")
    (let [{:keys [ok? mismatches]} (gr/verify-run copy)]
      (is (not ok?))
      (is (= ["pass.edn"] (map :file mismatches)))
      (is (not-any? :missing-from-manifest mismatches)
          "the file is listed; this is a hash mismatch, not a format gap"))))

(deftest legacy-run-with-missing-original-artifact-fails
  (when-let [copy (and (run-dir-exists? (first legacy-run-ids))
                       (copy-run (first legacy-run-ids) "legacy-missing"))]
    (.delete (io/file copy "pass.edn"))
    (let [{:keys [ok? mismatches]} (gr/verify-run copy)]
      (is (not ok?))
      (is (= ["pass.edn"] (map :file mismatches))))))

(deftest current-run-with-missing-work-clusters-fails
  (when-let [copy (and (run-dir-exists? current-run-id)
                       (copy-run current-run-id "current-missing"))]
    (.delete (io/file copy "work-clusters.json"))
    (let [{:keys [ok? mismatches]} (gr/verify-run copy)]
      (is (not ok?))
      (is (= ["work-clusters.json"] (map :file mismatches))))))

(deftest current-run-with-corrupt-work-clusters-fails
  (when-let [copy (and (run-dir-exists? current-run-id)
                       (copy-run current-run-id "current-corrupt"))]
    (spit (io/file copy "work-clusters.json") "{\"clusters\": []}")
    (let [{:keys [ok? mismatches]} (gr/verify-run copy)]
      (is (not ok?))
      (is (= ["work-clusters.json"] (map :file mismatches))))))

(deftest manifest-without-work-clusters-row-verifies
  (when-let [copy (and (run-dir-exists? current-run-id)
                       (copy-run current-run-id "current-stripped"))]
    (let [mf (io/file copy "manifest.edn")
          m (edn/read-string (slurp mf))]
      (.delete (io/file copy "work-clusters.json"))
      (spit mf (pr-str (update m :files
                               (fn [fs]
                                 (vec (remove #(= "work-clusters.json" (:file %))
                                              fs))))))
      (let [{:keys [ok? mismatches]} (gr/verify-run copy)]
        (is ok?)
        (is (empty? mismatches))))))

;; ---------------------------------------------------------- freshness

(defn- field-run!
  "Write a missions-style field run (no :tickets-index in :sources) into
  ROOT from the pilot adapter result."
  [root]
  (let [adapter-result (gt/tickets->input
                        {:tickets-dir tickets-dir :index-file index-file
                         :edges-file edges-file :only pilot1-ids})
        pass-output (gp/pass (:input adapter-result))]
    (gr/write-run! {:root root
                    :adapter-result adapter-result
                    :pass-output pass-output
                    :git-sha "e90fe14bb3c181964f8d8b239e5bff16225dff37"
                    ;; deliberately NO :index-file -- a field manifest
                    :edges-file edges-file})))

(deftest adapter-digest-matches-original-printer
  (let [root (temp-root "adapter-reference")
        input {:values [nil true false 0 Long/MIN_VALUE 123456789012345678901234567890N
                        7/13 1.2300M -0.0 1.2e100 ##Inf ##-Inf ##NaN
                        "" "é雪🙂" "\n\r\b\f\t\"\\ " \newline \space \tab \λ
                        :foo/bar 'foo/bar #inst "2026-01-01T10:00:00.123Z"
                        #uuid "ee5d5c74-620e-4e29-aa0b-462b0a1a1b56"]
               :nested {:a/x (list 1 2 3) :a/y #{:z :a :b}}
               :keys {(list 1 2) {:a #{3 2 1}}}
               :numbers {nil 0 1 :a 2N :b 3/2 :c}
               :metadata (with-meta [(with-meta 'foo {:flag true})] {:m 1})}]
    (doseq [lift? [false true]]
      (binding [*print-namespace-maps* lift?]
        (let [text (adapter-reference input)
              result (gr/check-freshness {:root root :adapter-result {:input input}})]
          (is (= text (run-data/canonical-edn input)))
          (is (= (gr/sha256 text) (:adapter-input-sha256 result))))))))

(deftest adapter-freshness-large-input
  (let [root (temp-root "adapter-timing")
        text (apply str (repeat 210 "x"))
        input (mapv (fn [n] {:id n :text text :tags [:a :b]}) (range 1500))
        start (System/nanoTime)
        result (gr/check-freshness {:root root :adapter-result {:input input}})
        elapsed (/ (- (System/nanoTime) start) 1e9)]
    (is (= 64 (count (:adapter-input-sha256 result))))
    (is (< elapsed 1.5) (str "adapter freshness took " elapsed " s"))))

(deftest check-freshness-matching-run-is-fresh
  (let [root (temp-root "fresh")
        written (field-run! root)
        adapter-result (gt/tickets->input
                        {:tickets-dir tickets-dir :index-file index-file
                         :edges-file edges-file :only pilot1-ids})
        result (gr/check-freshness {:root root :adapter-result adapter-result})]
    (is (:fresh? result))
    (is (= (:run-id written) (:run-id (:newest result))))
    (is (= (run-data/logical-sha (:input adapter-result))
           (:adapter-input-sha256 result)))))

(deftest content-addressed-run-roundtrip-and-dedup
  (let [root (temp-root "cas")
        first-run (pilot-run root {:run-id "run-a"})
        dir-a (get-in first-run [:written :dir])
        input (:input (:adapter-result first-run))
        pass (:pass-output first-run)
        index-in (edn/read-string (slurp (io/file dir-a "input.edn")))
        index-pass (edn/read-string (slurp (io/file dir-a "pass.edn")))
        object-files (fn [] (object-count root))
        before (object-files)]
    (is (= (run-data/canonical-edn input)
           (run-data/canonical-edn (run-data/read-run-file dir-a "input.edn"))))
    (is (= (run-data/canonical-edn pass)
           (run-data/canonical-edn (run-data/read-run-file dir-a "pass.edn"))))
    (is (= (get-in index-in [:content :graph-coverage])
           (get-in index-pass [:content :graph-coverage])))
    (is (= (get-in index-in [:content :reading-evidence])
           (get-in index-pass [:content :reading-evidence])))
    (pilot-run root {:run-id "run-b"})
    (is (= before (object-files)) "identical run creates no new objects")))

(deftest giraffe-needs-reads-a-content-addressed-run-logically
  ;; CL-54 review: a needs reader that slurped input.edn directly passed every
  ;; test, though on a new run it would get the small index, not the input.
  (let [root (temp-root "cas-needs")
        {:keys [written adapter-result]} (pilot-run root {:run-id "run-n"})
        ctx (giraffe-needs/current-run {:giraffe-run "run-n" :runs-dir root})]
    (is (run-data/index? (edn/read-string (slurp (io/file (:dir written) "input.edn")))))
    (is (= (run-data/canonical-edn (:input adapter-result))
           (run-data/canonical-edn (:input ctx))))))

(deftest verify-run-checks-referenced-objects
  (doseq [mode [:corrupt :missing]]
    (let [root (temp-root (name mode))
          {:keys [written]} (pilot-run root)
          dir (:dir written)
          index (edn/read-string (slurp (io/file dir "input.edn")))
          sha (first (run-data/referenced-shas index))]
      (plant-object! root sha (when (= :corrupt mode) "{:corrupt true}\n"))
      (is (false? (:ok? (gr/verify-run dir))))
      (is (some #(= (if (= :corrupt mode) :object-sha-mismatch :object-missing)
                    (:reason %))
                (:mismatches (gr/verify-run dir)))))))

(deftest migrate-legacy-run-to-content-addressed-data
  (let [root (temp-root "cas-migrate")
        {:keys [adapter-result pass-output written]} (pilot-run root {:run-id "legacy"})
        dir (io/file (:dir written))
        input (:input adapter-result)
        manifest-file (io/file dir "manifest.edn")]
    ;; Recreate the pre-CAS on-disk shape using invented fixture data.
    (spit (io/file dir "input.edn") (run-data/canonical-edn input))
    (spit (io/file dir "pass.edn") (run-data/canonical-edn pass-output))
    (spit (io/file dir "work-clusters.json") "{}")
    (let [m (edn/read-string (slurp manifest-file))
          files (->> (:files m)
                     (mapv #(case (:file %)
                              "input.edn" (assoc % :sha256 (gr/sha256 (io/file dir "input.edn")))
                              "pass.edn" (assoc % :sha256 (gr/sha256 (io/file dir "pass.edn")))
                              %)))
          files (conj files {:file "work-clusters.json"
                             :sha256 (gr/sha256 (io/file dir "work-clusters.json"))})]
      (spit manifest-file (run-data/canonical-edn (-> m (assoc :files files)
                                                           (dissoc :content-addressed)))))
    (is (= :would-migrate (:status (gr/migrate-cas-run! dir))))
    (testing "a reconstruction that differs refuses and leaves the run untouched"
      (let [before (slurp (io/file dir "input.edn"))
            real run-data/read-run-file]
        (with-redefs [run-data/read-run-file
                      (fn [d f] (cond-> (real d f)
                                  (= "probe" (.getName (io/file d))) (assoc :drift true)))]
          (is (= :logical-mismatch
                 (:status (gr/migrate-cas-run! dir {:write? true :root root})))))
        (is (= before (slurp (io/file dir "input.edn"))))
        (is (.exists (io/file dir "work-clusters.json")))))
    (is (= :migrated (:status (gr/migrate-cas-run! dir {:write? true :root root}))))
    (is (= input (run-data/read-run-file dir "input.edn")))
    (is (= pass-output (run-data/read-run-file dir "pass.edn")))
    (is (not (.exists (io/file dir "work-clusters.json"))))
    (is (:ok? (gr/verify-run dir)))
    (is (= :unchanged (:status (gr/migrate-cas-run! dir {:write? true :root root}))))
    (let [index (edn/read-string (slurp (io/file dir "input.edn")))
          sha (first (run-data/referenced-shas index))
          original (String. ^bytes (run-data/object-bytes root sha) "UTF-8")]
      (plant-object! root sha "{:corrupt true}\n")
      (is (= :object-invalid
             (:status (gr/migrate-cas-run! dir {:write? true :root root}))))
      (plant-object! root sha original))
    ;; Planted manifest check: stale index sha must be rejected.
    (let [m (edn/read-string (slurp manifest-file))]
      (spit manifest-file (run-data/canonical-edn
                           (update m :files
                                   (fn [fs] (mapv #(if (= "input.edn" (:file %))
                                                     (assoc % :sha256 "bad") %) fs)))))
      (is (false? (:ok? (gr/verify-run dir)))))))

(deftest check-freshness-different-input-is-stale
  (let [root (temp-root "stale")]
    (field-run! root)
    (let [adapter-result (gt/tickets->input
                          {:tickets-dir tickets-dir :index-file index-file
                           :edges-file edges-file :only []})
          result (gr/check-freshness {:root root
                                      :adapter-result adapter-result})]
      (is (not (:fresh? result))))))

(deftest check-freshness-empty-root-is-stale
  (let [root (temp-root "empty")
        adapter-result (gt/tickets->input
                        {:tickets-dir tickets-dir :index-file index-file
                         :edges-file edges-file :only pilot1-ids})
        result (gr/check-freshness {:root root :adapter-result adapter-result})]
    (is (not (:fresh? result)))
    (is (nil? (:newest result)))))

(deftest tickets-run-is-not-a-field-run
  ;; A run whose manifest carries :tickets-index fed the tickets adapter;
  ;; the field reader must not see it, so the newest-field-run scan skips it.
  (let [root (temp-root "tickets-only")
        empty (temp-root "tickets-empty")
        field (field-run! root)
        ;; a tickets run whose INPUT DIFFERS (so its run-id, timestamp
        ;; plus input hash, cannot collide with the field run's) and
        ;; whose manifest carries :tickets-index, written after the
        ;; field run.  Only the manifest filter keeps the scan on the
        ;; field run.
        tickets-adapter (gt/tickets->input
                         {:tickets-dir tickets-dir :index-file index-file
                          :edges-file edges-file :only []})
        tickets (gr/write-run! {:root root
                                :adapter-result tickets-adapter
                                :pass-output (gp/pass (:input tickets-adapter))
                                :git-sha "e90fe14bb3c181964f8d8b239e5bff16225dff37"
                                :index-file index-file
                                :edges-file edges-file})]
    (is (nil? (gr/newest-field-run empty)))
    (is (not= (:run-id field) (:run-id tickets)))
    (is (pos? (compare (:run-id tickets) (:run-id field)))
        "fixture ordering: the tickets run has the newer directory name")
    (is (= (:run-id field) (:run-id (gr/newest-field-run root))))))

;; Verification also hashes the focus pins. Count only the expanded input
;; whose hash is shared across directory fingerprints.
(deftest newest-field-run-is-cached-until-the-run-changes
  (let [root (temp-root "cached-newest")
        field (field-run! root)
        input (run-data/read-run-file (:dir field) "input.edn")
        hashes (atom 0)
        real-logical-sha run-data/logical-sha]
    (with-redefs [run-data/logical-sha (fn [x]
                                         (when (= input x) (swap! hashes inc))
                                         (real-logical-sha x))]
      (let [first-answer (gr/newest-field-run root)]
        (is (= (:run-id field) (:run-id first-answer)))
        (is (= 1 @hashes))
        (dotimes [_ 3]
          (is (= first-answer (gr/newest-field-run root))))
        (is (= 1 @hashes) "repeat calls on an unchanged run do not re-hash the input")))
    ;; The bad case a cache could hide: a run file edited after the write.
    (let [dir (io/file root (:run-id field))
          manifest-file (io/file dir "manifest.edn")
          m (edn/read-string (slurp manifest-file))]
      (spit manifest-file (run-data/canonical-edn
                           (update m :files
                                   (fn [fs] (mapv #(if (= "input.edn" (:file %))
                                                     (assoc % :sha256 "bad") %) fs)))))
      (is (false? (:ok? (gr/verify-run dir))))
      (is (nil? (gr/newest-field-run root))
          "an edited run no longer verifies, cached answer or not"))))

(defn- concurrent-lookups [root input]
  (let [start (CyclicBarrier. 8)
        verifying (CountDownLatch. 8)
        verifies (atom 0)
        hashes (atom 0)
        real-verify gr/verify-run
        real-hash run-data/logical-sha]
    (with-redefs [gr/verify-run (fn [dir]
                                 (swap! verifies inc)
                                 ;; Hold the first miss open for the other callers.
                                 ;; With one shared computation the bounded wait expires.
                                 (.countDown verifying)
                                 (.await verifying 1 TimeUnit/SECONDS)
                                 (real-verify dir))
                  run-data/logical-sha
                  (fn [x]
                    (when (= input x) (swap! hashes inc))
                    (real-hash x))]
      (let [calls (mapv (fn [_]
                          (future
                            (.await start 10 TimeUnit/SECONDS)
                            (gr/newest-field-run root)))
                        (range 8))]
        {:answers (mapv deref calls)
         :verifies @verifies
         :hashes @hashes}))))

(deftest concurrent-newest-field-run-shares-one-computation
  (let [root (temp-root "concurrent")
        field (field-run! root)
        ;; The first SQLite read can create a zero-length WAL and change
        ;; the fingerprint. Start with a stable store and a cold entry.
        _ (gr/verify-run (:dir field))
        input (run-data/read-run-file (:dir field) "input.edn")
        {:keys [answers verifies hashes]} (concurrent-lookups root input)]
    (is (= 1 verifies))
    (is (= 1 hashes))
    (is (= (repeat 8 (:run-id field)) (map :run-id answers)))))

(deftest newest-field-run-retries-a-failed-hash
  (let [root (temp-root "retry")
        field (field-run! root)
        input (run-data/read-run-file (:dir field) "input.edn")
        attempts (atom 0)
        real-hash run-data/logical-sha]
    (is (:ok? (gr/verify-run (:dir field))))
    (with-redefs [run-data/logical-sha
                  (fn [x]
                    (when (and (= input x) (= 1 (swap! attempts inc)))
                      (throw (ex-info "first hash failed" {})))
                    (real-hash x))]
      (is (nil? (gr/newest-field-run root)))
      (is (= (:run-id field) (:run-id (gr/newest-field-run root))))
      (is (= 2 @attempts)))))

(deftest concurrent-newest-field-run-matches-uncached-entry
  (let [root (temp-root "entry")
        {:keys [dir]} (field-run! root)
        input (run-data/read-run-file dir "input.edn")
        expected (#'gr/field-run-entry (io/file dir))
        ;; Change the store fingerprint alone. The entry must be verified
        ;; again, while the verified input's logical hash remains reusable.
        db (run-data/object-db root)]
    (is (some? expected))
    (is (= expected (gr/newest-field-run root)))
    (is (.setLastModified db (+ 10000 (.lastModified db))))
    (let [{:keys [answers verifies hashes]} (concurrent-lookups root input)]
      (is (= (repeat 8 expected) answers))
      (is (= 1 verifies))
      (is (zero? hashes)))))

(deftest concurrent-newest-field-run-rehashes-changed-input-once
  (let [root (temp-root "changed")
        {:keys [dir run-id]} (field-run! root)
        before (gr/newest-field-run root)
        input (assoc (run-data/read-run-file dir "input.edn") :as-of "2026-01-01")]
    (gr/write-run! {:root root :run-id run-id :adapter-result {:input input}
                    :pass-output (gp/pass input) :git-sha "fixture"})
    (is (:ok? (gr/verify-run dir)))
    (let [{:keys [answers verifies hashes]} (concurrent-lookups root input)]
      (is (= 1 verifies))
      (is (= 1 hashes))
      (is (not= (:input-sha256 before) (:input-sha256 (first answers))))
      (is (= (repeat 8 (run-data/logical-sha input)) (map :input-sha256 answers))))))

(deftest combined-invocation-is-the-single-adapter-construction-path
  (let [reading-root (temp-root "readings")
        _ (spit (io/file reading-root "batch-00.jsonl") "{}\n")
        seen (atom nil)
        base (gt/tickets->input {:tickets-dir tickets-dir
                                 :index-file index-file
                                 :edges-file edges-file :only pilot1-ids})]
    (with-redefs [excursions/missions-and-excursions->input
                  (fn [opts] (reset! seen opts) base)]
      (gr/build-adapter-result
       {:source "missions-excursions" :edges edges-file
        :repos ["/repo"] :readings-root reading-root :only-ids ["M-one"]})
      (is (= ["/repo"] (:repos @seen)))
      (is (:include-tickets @seen))
      (is (= [(str (io/file reading-root "batch-00.jsonl"))]
             (:reading-batches @seen)))
      (is (= :population/missions-excursions-tickets
             (:reading-scope @seen))))))

(deftest configured-reading-checker-environment
  (is (= {"GIRAFFE_CHECK_CODE_ROOT" "/tmp/wm-code"}
         (gr/configured-reading-checker-env "/tmp/wm-code" nil)))
  (is (nil? (gr/configured-reading-checker-env nil nil)))
  (is (nil? (gr/configured-reading-checker-env "" nil)))
  (is (= {"EXPLICIT" "wins"}
         (gr/configured-reading-checker-env "/tmp/wm-code" {"EXPLICIT" "wins"}))))

(deftest current-freshness-replays-the-mint-invocation
  (let [root (temp-root "invocation")
        adapter (gt/tickets->input {:tickets-dir tickets-dir
                                    :index-file index-file
                                    :edges-file edges-file :only pilot1-ids})
        invocation {:source "missions-excursions" :edges edges-file
                    :repos ["/repo"] :readings-root "/readings"
                    :with-retained-focus? true}
        written (gr/write-run! {:root root :adapter-result adapter
                                :pass-output (gp/pass (:input adapter))
                                :git-sha "e90fe14bb3c181964f8d8b239e5bff16225dff37"
                                :edges-file edges-file :invocation invocation})]
    (with-redefs [gr/build-adapter-result (fn [actual]
                                           (is (= invocation actual))
                                           adapter)]
      (let [freshness (gr/current-missions-freshness root)]
        (is (:fresh? freshness))
        (is (= (:run-id written) (:run-id freshness)))))))

(deftest cl60-mint-skips-identical-content-and-honors-changes-and-force
  (let [root (temp-root "cl60")
        input (atom {:items [{:id :invented-a :state-group :open
                             :source-order 0 :title "Invented item"}]
                     :edges []})
        focus (atom {:relations {:invented-a :focus}
                     :evidence-pin {:evidence-pin [["invented-evidence" "digest-a"]]
                                    :window {:until "2026-01-01T00:00:00Z" :window-hours 6}}
                     :focus/completeness {:status :complete :expected 1 :observed 1}})
        ticks (atom 0)
        run-count #(count (filter (fn [f] (.isFile (io/file f "manifest.edn")))
                                  (.listFiles (io/file root))))
        snapshot #(into {} (for [f (file-seq (io/file root)) :when (and (.isFile f)
                                             (not (re-find #"objects.sqlite-(wal|shm)$" (.getName f))))]
                             [(str f) (gr/sha256 f)]))]
    (with-redefs [gr/build-adapter-result (fn [_] {:input @input :rejected []})
                  gr/retained-focus-input (fn [_ _] @focus)
                  gr/git-head-sha (constantly "e90fe14bb3c181964f8d8b239e5bff16225dff37")]
      ;; Deterministic distinct clock ticks avoid timing sleeps/collisions.
      (with-redefs-fn {(ns-resolve 'futon3c.giraffe.run 'timestamp)
                      #(format "20260101T000000.%03dZ" (swap! ticks inc))}
        (fn []
          (let [first-run (gr/mint! {:root root})
                before (snapshot)]
            (is (= :minted (:status first-run)))
            (swap! focus assoc-in [:evidence-pin :window :until] "2026-01-01T00:02:00Z")
            (let [same (gr/mint! {:root root})]
              (is (= :unchanged (:status same)))
              (is (= (:run-id first-run) (:run-id same)))
              (is (= (run-data/logical-sha @input) (:input-sha256 same)))
              (is (= (gr/focus-content-sha @focus) (:focus-sha256 same)))
            (is (= before (snapshot)) "unchanged writes no files")
            (is (= 1 (run-count))))
          (swap! input assoc-in [:items 0 :title] "Changed invented item")
          (is (= :minted (:status (gr/mint! {:root root}))))
          (is (= 2 (run-count)))
          (swap! focus assoc-in [:evidence-pin :evidence-pin] [["invented-evidence" "digest-b"]])
          (is (= :minted (:status (gr/mint! {:root root}))))
          (is (= 3 (run-count)))
          (is (= :minted (:status (gr/mint! {:root root :force? true}))))
          (is (= 4 (run-count)))
          (swap! focus assoc-in [:relations :invented-a] :associated)
          (is (= :minted (:status (gr/mint! {:root root}))))
          (swap! focus assoc-in [:focus/completeness :observed] 0)
          (is (= :minted (:status (gr/mint! {:root root}))))
          (is (= 6 (run-count)))))))))

(deftest cl70-migration-verifies-a-sealed-run-before-deletion
  (let [root (temp-root "cl70")
        {:keys [written]} (pilot-run root)
        indexes (mapv #(slurp (io/file (:dir written) %)) ["input.edn" "pass.edn"])]
    ;; Turn this invented run into a legacy file-CAS store.
    (with-open [c (run-data/connect-objects root false)
                s (.createStatement c) r (.executeQuery s "SELECT sha,body FROM objects")]
      (while (.next r)
        (let [f (run-data/object-file root (.getString r 1))]
          (io/make-parents f)
          (with-open [out (io/output-stream f)] (.write out (.getBytes r 2))))))
    (doseq [name ["objects.sqlite" "objects.sqlite-wal" "objects.sqlite-shm"]]
      (io/delete-file (io/file root name) true))
    (is (:ok? (gr/verify-run (:dir written))))
    (let [result (object-migration/migrate! root {:write? true})]
      (is (pos? (:deleted result)))
      (is (= 1 (count (:checks result))))
      (is (every? #(get-in % [:verification :ok?]) (:checks result))))
    (is (= indexes (mapv #(slurp (io/file (:dir written) %)) ["input.edn" "pass.edn"])))
    (is (:ok? (gr/verify-run (:dir written))))))
