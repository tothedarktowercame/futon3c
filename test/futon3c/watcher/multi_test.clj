(ns futon3c.watcher.multi-test
  (:require [clojure.java.io :as io]
            [clojure.walk :as walk]
            [futon3c.watcher.pattern-index]
            [clojure.test :refer [deftest is testing]]
            [babashka.http-client :as http]
            [futon3.inbox-zero.watcher :as inbox-zero]
            [futon3c.cyder :as cyder]
            [futon3c.giraffe.run :as giraffe-run]
            [futon3c.file-change.shadow-consumer :as shadow-consumer]
            [futon3c.file-change.shadow-ledger :as shadow-ledger]
            [futon3c.file-change.settlement-consumer :as settlement-consumer]
            [futon3c.watcher.freshness :as freshness]
            [futon3c.watcher.multi :as sut]
            [futon3c.watcher.roots :as roots]
            [futon3c.file-change.journal :as file-change-journal]))

(defn- private-var [sym]
  (var-get (ns-resolve 'futon3c.watcher.multi sym)))

(defn- temp-mission-file [stem]
  (let [root (doto (java.io.File/createTempFile "scope-lane-" "")
               (.delete)
               (.mkdirs))
        dir (io/file root "holes" "missions")
        f (io/file dir (str stem ".md"))]
    (.mkdirs dir)
    (spit f "# Mission\n")
    f))

(defn- temp-pattern-file [filename body]
  (let [root (doto (java.io.File/createTempFile "pattern-manifest-" "")
               (.delete)
               (.mkdirs))
        f (io/file root filename)]
    (spit f body)
    f))

(defn- complete-pattern-text [pattern-id claim]
  (str "@arg " pattern-id "\n"
       "! conclusion:\n  " claim "\n"
       "+ IF:\n  condition\n"
       "+ HOWEVER:\n  tension\n"
       "+ THEN:\n  action\n"
       "+ BECAUSE:\n  reason\n"))

(defn- attachment-edge [edge-id memory-id pattern-id reviewer]
  {:hx/id edge-id
   :hx/type :memory/assert
   :hx/endpoints [memory-id pattern-id]
   :hx/labels ["memory" "reviewed"]
   :hx/props {:attachment-status "reviewed"
              :roles {:subjects [pattern-id]
                      :patterns [pattern-id]}
              :review {:pattern-ids [pattern-id]
                       :reviewer reviewer}
              :review-history [{:pattern-ids [pattern-id]
                                :reviewer reviewer
                                :decision :approve}]}})

(defn- contains-exact-value? [form value]
  (let [found? (volatile! false)]
    (walk/postwalk (fn [x]
                     (when (= value x) (vreset! found? true))
                     x)
                   form)
    @found?))

(deftest flexiarg-retraction-is-one-atomic-document-set
  (let [calls (atom [])
        entity-lookups (atom 0)
        path "/repo/library/demo/sample.flexiarg"]
    (with-redefs [sut/fetch-pattern-relations
                  (fn [pattern-id]
                    (is (= "demo/sample" pattern-id))
                    [{:relation/id "rel-a" :relation/type :pattern/has-if}
                     {:relation/id "rel-ignored" :relation/type :unrelated}])
                  sut/fetch-pattern-entity-ids
                  (fn [names entity-types]
                    (swap! entity-lookups inc)
                    (is (= ["demo/sample"] names))
                    (is (= ["pattern/library" "pattern/specification" "pattern/argument"] entity-types))
                    [])
                  sut/retract-documents!
                  (fn [documents]
                    (swap! calls conj documents)
                    {:ok? true :count (count documents)})]
      (let [result (sut/retract-flexiarg! path)
            documents (first @calls)]
        (is (= 1 (count @calls)))
        (is (= 9 (:count result)))
        (is (= 1 (:batches result)))
        (is (= {:table :entities :id "demo/sample"} (first documents)))
        (is (= #{{:table :relations :id "rel-a"}}
               (set (filter #(= :relations (:table %)) documents))))
        (is (= 8 (count (filter #(= :entities (:table %)) documents))))))))

(deftest pattern-entity-resolution-throws-on-transport-failure
  (with-redefs [http/get (fn [& _]
                           (throw (java.net.ConnectException. "store down")))]
    (let [failure (try
                    (sut/fetch-pattern-entity-ids ["demo/sample"])
                    nil
                    (catch clojure.lang.ExceptionInfo e e))]
      (is (some? failure))
      (is (= :unknown (:outcome (ex-data failure))))
      (is (= "pattern/library" (:entity-type (ex-data failure))))
      (is (re-find #"store unreachable" (.getMessage failure))))))

(deftest pattern-entity-resolution-paginates-and-retains-both-id-shapes
  (let [urls (atom [])]
    (with-redefs [http/get
                  (fn [url _]
                    (swap! urls conj url)
                    {:status 200
                     :body (if (re-find #"after=" url)
                             (pr-str {:entities
                                      [{:entity/type :pattern/library
                                        :entity/id "legacy-uuid"
                                        :entity/name "demo/sample"
                                        :entity/external-id "demo/sample"}]})
                             (pr-str {:entities [] :next-cursor "page-1"}))})]
      (is (= ["demo/sample" "legacy-uuid"]
             (sut/fetch-pattern-entity-ids ["demo/sample"]
                                           ["pattern/library"])))
      (is (= 2 (count @urls)))
      (is (re-find #"after=page-1" (second @urls))))))

(deftest flexiarg-delete-retracts-instead-of-marking-code-stale
  (let [calls (atom [])]
    (with-redefs [sut/retract-pattern-id! (fn [pattern-id]
                                           (swap! calls conj [:retract pattern-id])
                                           {:ok? true :count 8})
                  sut/source-file-vertices (fn [& _]
                                             (throw (ex-info "code scan forbidden" {})))
                  sut/deletion-event! (fn [m] (swap! calls conj [:event (:path m)]))]
      (sut/handle-deletion! {:path "/repo/library/demo/gone.flexiarg"
                             :root "/repo" :label "repo" :run-id 1
                             :event-n 2 :hash "old"
                             :prior-manifest ["demo/sample"]})
      (is (= [[:retract "demo/sample"]
              [:event "/repo/library/demo/gone.flexiarg"]]
             @calls)))))

(deftest flexiarg-retraction-drains-legacy-same-name-duplicates
  (let [lookups (atom [["demo/sample" "legacy-uuid"] []])
        batches (atom [])]
    (with-redefs [sut/fetch-pattern-entity-ids
                  (fn [_ _]
                    (let [result (first @lookups)]
                      (swap! lookups subvec 1)
                      result))
                  sut/fetch-pattern-relations (constantly [])
                  sut/retract-documents!
                  (fn [documents]
                    (swap! batches conj (vec documents))
                    {:ok true :count (count documents)})]
      (let [result (sut/retract-flexiarg! "/repo/library/demo/sample.flexiarg")]
        (is (= 2 (:batches result)))
        (is (= 10 (:count result)))
        (is (= 8 (count (first @batches))))
        (is (= ["demo/sample" "legacy-uuid"]
               (mapv :id (second @batches))))))))

(deftest flexiarg-retraction-still-refuses-past-legacy-batch-limit
  (let [retractions (atom 0)]
    (with-redefs [sut/fetch-pattern-entity-ids
                  (fn [_ _] ["demo/sample" "legacy-uuid"])
                  sut/fetch-pattern-relations (constantly [])
                  sut/retract-documents!
                  (fn [documents]
                    (swap! retractions inc)
                    {:ok true :count (count documents)})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"duplicates remain after retraction limit"
                            (sut/retract-flexiarg!
                             "/repo/library/demo/sample.flexiarg")))
      (is (= 4 @retractions)
          "canonical plus three legacy batches run before the limit fires"))))

(deftest flexiarg-rename-ingests-new-before-retracting-old
  (let [calls (atom [])]
    (with-redefs [sut/ingest-event! (fn [m]
                                     (swap! calls conj [:ingest (:path m)])
                                     {:status :pattern :failed 0})
                  sut/repoint-pattern-attachments!
                  (fn [old-id new-id]
                    (swap! calls conj [:attachments old-id new-id])
                    {:ok true :count 2})
                  sut/retract-pattern-id! (fn [pattern-id]
                                           (swap! calls conj [:retract pattern-id])
                                           {:ok? true :count 8})
                  sut/rename-event! (fn [m] (swap! calls conj [:event (:from m) (:to m)]))]
      (sut/handle-rename! {:from "/repo/library/old/sample.flexiarg"
                           :to "/repo/library/new/sample.flexiarg"
                           :root "/repo" :label "repo" :run-id 1
                           :event-n 2 :hash "same"
                           :prior-manifest ["old/sample"]
                           :current-manifest ["new/sample"]})
      (is (= [[:ingest "/repo/library/new/sample.flexiarg"]
              [:attachments "old/sample" "new/sample"]
              [:retract "old/sample"]
              [:event "/repo/library/old/sample.flexiarg"
               "/repo/library/new/sample.flexiarg"]]
             @calls)))))

(deftest multiarg-deletion-retracts-complete-prior-manifest-only
  (let [fixture (temp-pattern-file
                 "throwaway.multiarg"
                 (str (complete-pattern-text "throwaway/one" "One") "\n"
                      (complete-pattern-text "throwaway/two" "Two")))
        manifest (sut/declaration-manifest (.getPath fixture))
        retracted (atom [])]
    (try
      (is (= ["throwaway/one" "throwaway/two"] manifest))
      (is (.delete fixture) "throwaway source is absent before deletion cleanup")
      (with-redefs [sut/retract-pattern-id!
                    (fn [pattern-id]
                      (swap! retracted conj pattern-id)
                      {:ok true :count 8})
                    sut/deletion-event! (fn [_] nil)]
        (sut/handle-deletion! {:path (.getPath fixture)
                               :root (.getPath (.getParentFile fixture))
                               :label "throwaway" :run-id 1 :event-n 1
                               :hash "old" :prior-manifest manifest}))
      (is (= manifest @retracted)
          "every declared id, and no pathname-derived id, is retracted")
      (finally
        (.delete (.getParentFile fixture))))))

(deftest multiarg-rename-fails-closed-before-prior-retraction
  (let [calls (atom [])
        args {:from "/tmp/old.multiarg" :to "/tmp/new.multiarg"
              :root "/tmp" :label "throwaway" :run-id 1 :event-n 1
              :hash "same" :prior-manifest ["throwaway/old-a" "throwaway/shared"]
              :current-manifest ["throwaway/new-a" "throwaway/shared"]}]
    (with-redefs [sut/ingest-event! (fn [_]
                                     (swap! calls conj :ingest)
                                     {:status :error :error "fixture refusal"})
                  sut/repoint-pattern-attachments! (fn [& _]
                                                     (swap! calls conj :attachments))
                  sut/retract-pattern-id! (fn [_] (swap! calls conj :retract))
                  sut/rename-event! (fn [_] (swap! calls conj :event))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"prior declarations retained"
                            (sut/handle-rename! args)))
      (is (= [:ingest] @calls)
          "failed replacement ingest cannot repoint or retract prior rows"))))

(deftest multiarg-rename-ingests-before-reconciling-every-dropped-id
  (let [calls (atom [])]
    (with-redefs [sut/ingest-event! (fn [_]
                                     (swap! calls conj :ingest)
                                     {:status :pattern :failed 0})
                  sut/retract-pattern-id! (fn [pattern-id]
                                           (swap! calls conj [:retract pattern-id])
                                           {:ok true :count 8})
                  sut/rename-event! (fn [_] (swap! calls conj :event))]
      (sut/handle-rename!
       {:from "/tmp/old.multiarg" :to "/tmp/new.multiarg"
        :root "/tmp" :label "throwaway" :run-id 1 :event-n 1 :hash "same"
        :prior-manifest ["throwaway/one" "throwaway/shared" "throwaway/two"]
        :current-manifest ["throwaway/shared"]})
      (is (= [:ingest
              [:retract "throwaway/one"]
              [:retract "throwaway/two"]
              :event]
             @calls)))))

(deftest changed-multiarg-reconciles-only-dropped-declaration-after-ingest
  (let [fixture (temp-pattern-file
                 "changed.multiarg"
                 (str (complete-pattern-text "throwaway/keep" "Keep") "\n"
                      (complete-pattern-text "throwaway/drop" "Drop")))
        root (.getPath (.getParentFile fixture))]
    (try
      (let [prior (sut/enriched-snapshot root)]
        (spit fixture (complete-pattern-text "throwaway/keep" "Keep changed"))
        (let [current (sut/incremental-snapshot root prior)
              prior-manifest (get-in prior [(.getPath fixture) :declaration-manifest])
              current-manifest (get-in current [(.getPath fixture) :declaration-manifest])
              calls (atom [])]
          (is (= ["throwaway/drop" "throwaway/keep"] prior-manifest))
          (is (= ["throwaway/keep"] current-manifest))
          (with-redefs [sut/ingest-event! (fn [_]
                                           (swap! calls conj :ingest)
                                           {:status :pattern :failed 0})
                        sut/retract-pattern-id! (fn [pattern-id]
                                                 (swap! calls conj [:retract pattern-id])
                                                 {:ok true :count 8})]
            (sut/reconcile-pattern-change!
             {:path (.getPath fixture) :root root :label "throwaway"
              :run-id 1 :event-n 1 :source "test"
              :prior-manifest prior-manifest
              :current-manifest current-manifest}))
          (is (= [:ingest [:retract "throwaway/drop"]] @calls))))
      (finally
        (.delete fixture)
        (.delete (.getParentFile fixture))))))

(deftest incomplete-pattern-drops-from-manifest-and-reconciles-as-success
  (let [fixture (temp-pattern-file
                 "admission.multiarg"
                 (str (complete-pattern-text "throwaway/keep" "Keep") "\n"
                      (complete-pattern-text "throwaway/refuse" "Refuse")))
        root (.getPath (.getParentFile fixture))]
    (try
      (let [prior-manifest (sut/declaration-manifest (.getPath fixture))]
        (spit fixture
              (str (complete-pattern-text "throwaway/keep" "Keep") "\n"
                   "@arg throwaway/refuse\n"
                   "! conclusion:\n  Refuse\n"
                   "+ IF:\n  condition\n"
                   "+ HOWEVER:\n  tension\n"
                   "+ THEN:\n  action\n"))
        (let [current-manifest (sut/declaration-manifest (.getPath fixture))
              retracted (atom [])
              result (with-redefs [sut/ingest-event!
                                   (fn [_] {:status :pattern :failed 0 :refused 1})
                                   sut/retract-pattern-id!
                                   (fn [pattern-id]
                                     (swap! retracted conj pattern-id)
                                     {:ok true :count 8})]
                       (sut/reconcile-pattern-change!
                        {:path (.getPath fixture) :root root :label "throwaway"
                         :run-id 1 :event-n 1 :source "test"
                         :prior-manifest prior-manifest
                         :current-manifest current-manifest}))]
          (is (= ["throwaway/keep" "throwaway/refuse"] prior-manifest))
          (is (= ["throwaway/keep"] current-manifest)
              "a refused pattern never enters the declaration manifest")
          (is (= ["throwaway/refuse"] @retracted))
          (is (= ["throwaway/refuse"] (:dropped result)))
          (is (= 1 (get-in result [:ingest :refused]))
              "refusal is a successful ingest result, not :failed")))
      (finally
        (.delete fixture)
        (.delete (.getParentFile fixture))))))

(deftest flexiarg-rename-repoints-every-attachment-and-all-nested-props
  (let [old-id "math-formalization/layer-cake-crossover-split"
        new-id "math-formalization-CA/layer-cake-crossover-split"
        stale [(attachment-edge "hx-mem-one" "e-solver" old-id "reviewer-a")
               (attachment-edge "hx-mem-two" "e-student" old-id "reviewer-b")]
        landed (atom [])
        calls (atom [])]
    (with-redefs [sut/fetch-attachment-hyperedges
                  (fn [pattern-id]
                    (if (= old-id pattern-id) stale @landed))
                  sut/post-hyperedge!
                  (fn [hx-type endpoints labels props & _opts]
                    (swap! calls conj [:post endpoints])
                    (swap! landed conj {:hx/id (str "canonical-" (first endpoints))
                                        :hx/type hx-type :hx/endpoints endpoints
                                        :hx/labels labels :hx/props props})
                    {:ok? true})
                  sut/retract-documents!
                  (fn [documents]
                    (swap! calls conj [:retract documents])
                    {:ok true :outcome :retracted :count (count documents)})]
      (let [result (sut/repoint-pattern-attachments! old-id new-id)]
        (is (= 2 (:count result)))
        (is (= 2 (count @landed)) "both memory edges are migrated")
        (is (= :retract (first (last @calls)))
            "stale edges retract only after every replacement posts and verifies")
        (is (= #{"hx-mem-one" "hx-mem-two"}
               (set (map :id (second (last @calls))))))
        (doseq [edge @landed]
          (is (not (contains-exact-value? edge old-id)))
          (is (= "reviewed" (get-in edge [:hx/props :attachment-status])))
          (is (= [new-id] (get-in edge [:hx/props :roles :subjects])))
          (is (= [new-id] (get-in edge [:hx/props :roles :patterns])))
          (is (= [new-id] (get-in edge [:hx/props :review :pattern-ids])))
          (is (= [new-id]
                 (get-in edge [:hx/props :review-history 0 :pattern-ids])))
          (is (contains? #{"reviewer-a" "reviewer-b"}
                         (get-in edge [:hx/props :review :reviewer]))))))))

(deftest failed-attachment-repost-retains-every-stale-edge
  (let [old-id "old/pattern"
        new-id "new/pattern"
        stale [(attachment-edge "hx-old" "e-one" old-id "reviewer")]
        retracts (atom [])]
    (with-redefs [sut/fetch-attachment-hyperedges
                  (fn [pattern-id] (if (= old-id pattern-id) stale []))
                  sut/post-hyperedge! (fn [& _] {:ok? false})
                  sut/retract-documents! (fn [documents]
                                           (swap! retracts conj documents)
                                           {:ok true :count (count documents)})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"stale edge retained"
                            (sut/repoint-pattern-attachments! old-id new-id)))
      (is (empty? @retracts)
          "a failed create never retracts the reviewed source attachment")
      (is (= stale (sut/fetch-attachment-hyperedges old-id))
          "the old edge remains queryable"))))

(deftest run-cycle-skips-post-file-work-when-stop-requested
  (testing "shutdown gate suppresses heartbeat and commit ingest"
    (let [heartbeat-called? (atom false)
          commit-called? (atom false)
          cache (atom {})]
      (with-redefs [sut/build-plan (fn [_ _]
                                     {:root "/tmp/repo"
                                      :label "demo"
                                      :snapshot []
                                      :cache {}
                                      :moves {:renamed [] :deleted [] :added []}
                                      :ingest-paths []
                                      :first-cycle? false})
                    sut/detect-cross-root-moves (constantly [])
                    sut/heartbeat! (fn [& _] (reset! heartbeat-called? true))
                    sut/ingest-new-commits-for-root! (fn [& _] (reset! commit-called? true))]
        (reset! sut/!state {:stopping? true})
        (try
          (sut/run-cycle! {:roots [{:path "/tmp/repo" :label "demo"}]
                           :per-root-cache cache
                           :run-id 1
                           :event-n (atom 0)
                           :cycle-n (atom 0)
                           :cold-scan? false})
          (finally
            (reset! sut/!state nil)))
        (is (false? @heartbeat-called?))
        (is (false? @commit-called?))))))

(deftest watched-recognizes-stack-mission-docs
  (testing "watcher mission docs live under stack repos' holes/missions paths"
    (is (true? (sut/watched? "/home/joe/code/futon3/library/demo/family.multiarg")))
    (is (true? (sut/watched? "/home/joe/code/futon7/holes/missions/M-self-documenting-stack.md")))
    (is (true? (sut/watched? "/home/joe/code/futon2/resources/sorrys.edn")))
    (is (false? (sut/watched? "/home/joe/npt/missions/M-ukrns-wp.md")))
    (is (false? (sut/watched? "/home/joe/code/futon7/holes/missions/notes.md")))))

(deftest walk-root-prunes-noise-before-descending
  (let [root (doto (java.io.File/createTempFile "watch-prune-" "")
               (.delete)
               (.mkdirs))
        source (io/file root "src" "demo.clj")
        git-file (io/file root ".git" "objects" "ignored.clj")
        module-file (io/file root "node_modules" "pkg" "ignored.clj")]
    (doseq [f [source git-file module-file]]
      (.mkdirs (.getParentFile f))
      (spit f "(ns demo)\n"))
    (is (= #{(.getPath source)}
           (set (keys (sut/walk-root (.getPath root))))))))

(deftest excluded-tree-safety-detects-watched-descendant
  (let [root (doto (java.io.File/createTempFile "watch-exclude-" "")
               (.delete)
               (.mkdirs))
        ignored (io/file root "deep" "artifact.txt")
        watched (io/file root "deep" "src" "accepted.clj")]
    (.mkdirs (.getParentFile ignored))
    (spit ignored "not watched\n")
    (is (true? (sut/excluded-tree-safe? root)))
    (.mkdirs (.getParentFile watched))
    (spit watched "(ns accepted)\n")
    (is (false? (sut/excluded-tree-safe? root))
        "an exclusion becomes invalid as soon as it contains a watched file")))

(deftest ^:slow configured-exclusions-contain-no-watched-files
  (doseq [{:keys [exclude]} roots/watch-roots
          dir exclude
          :when (.isDirectory (io/file dir))]
    (is (sut/excluded-tree-safe? dir) dir)))

(deftest scope-lane-flag-off-does-not-queue
  (testing "load-dark default leaves mission-scope lane with no pending work"
    (let [pending (private-var '!pending-missions)
          state (private-var '!mission-maintenance)
          mission-file (temp-mission-file "M-scope-lane")]
      (reset! pending {})
      (reset! state {:executor nil})
      (with-redefs [sut/scope-lane-enabled? (constantly false)]
        (is (nil? (#'sut/enqueue-mission-maintenance! (.getPath mission-file))))
        (is (empty? @pending))
        (is (false? (:enabled? (sut/mission-maintenance-status))))))))

(deftest scope-lane-debounce-waits-at-least-two-seconds
  (let [ready (#'sut/ready-maintenance-entries
               10000
               {"M-wait" {:stem "M-wait" :last-seen-at 8001}
                "M-ready" {:stem "M-ready" :last-seen-at 8000}})]
    (is (= ["M-ready"] (mapv :stem ready)))))

(deftest scope-lane-cooldown-holds-a-doc-that-just-ran
  (testing "2026-12-04: a doc saved every few minutes was re-ingested on every save"
    (let [pending {"E-busy" {:stem "E-busy" :last-seen-at 1000}
                   "M-other" {:stem "M-other" :last-seen-at 1000}}
          interval @#'sut/scope-lane-min-interval-ms
          start 5000]
      (is (= ["M-other"]
             (mapv :stem (#'sut/ready-maintenance-entries
                          (+ start 10000) pending {"E-busy" start})))
          "inside the cooldown only the other doc is ready")
      (is (= #{"E-busy" "M-other"}
             (set (map :stem (#'sut/ready-maintenance-entries
                              (+ start interval) pending {"E-busy" start}))))
          "once the cooldown is over the held save runs"))))

(deftest scope-lane-reingest-detects-ingests-and-broadcasts
  (testing "manual script mechanics are preserved without shelling to Drawbridge"
    (let [calls (atom [])]
      (with-redefs-fn {#'sut/refresh-mission-record!
                       (fn [stem path]
                         (swap! calls conj [:record stem path])
                         {:status :ok})
                       #'sut/detect-mission-scopes!
                       (fn [path]
                         (swap! calls conj [:detect path])
                         {:duration-ms 7})
                       #'sut/scope-tree-binders
                       (fn [stem]
                         (swap! calls conj [:binders stem])
                         ["eightfold-phase" "map-item"])
                       #'sut/ingest-scope-binder!
                       (fn [stem binder]
                         (swap! calls conj [:ingest stem binder])
                         "ok")
                       #'sut/broadcast-mission-scopes-updated!
                       (fn [stem]
                         (swap! calls conj [:broadcast {"type" "mission_scopes_updated"
                                                        "mission" stem}])
                         true)}
        (fn []
          (let [report (sut/reingest-mission-scopes!
                        {:stem "M-scope-lane"
                         :path "/home/joe/code/futon3c/holes/missions/M-scope-lane.md"})]
            ;; the record refresh comes first, so a scope-work timeout
            ;; cannot lose it (2026-09-30 03:20)
            (is (= [[:record "M-scope-lane" "/home/joe/code/futon3c/holes/missions/M-scope-lane.md"]
                    [:detect "/home/joe/code/futon3c/holes/missions/M-scope-lane.md"]
                    [:binders "M-scope-lane"]
                    [:ingest "M-scope-lane" "eightfold-phase"]
                    [:ingest "M-scope-lane" "map-item"]
                    [:broadcast {"type" "mission_scopes_updated"
                                 "mission" "M-scope-lane"}]]
                   @calls))
            (is (= "M-scope-lane" (:mission report)))
            (is (= ["eightfold-phase" "map-item"] (:binders report)))
            (is (= 2 (:binder-count report)))
            (is (true? (:broadcast? report)))))))))

(deftest run-cycle-can-skip-commit-ingest
  (testing "file-event cycles stay live when commit catch-up is disabled"
    (let [commit-called? (atom false)
          cache (atom {})]
      (with-redefs [sut/build-plan (fn [_ _]
                                     {:root "/tmp/repo"
                                      :label "demo"
                                      :snapshot []
                                      :cache {}
                                      :moves {:renamed [] :deleted [] :added []}
                                      :ingest-paths []
                                      :first-cycle? false})
                    sut/detect-cross-root-moves (constantly [])
                    sut/heartbeat! (fn [& _] nil)
                    sut/ingest-new-commits-for-root! (fn [& _] (reset! commit-called? true))]
        (reset! sut/!state {:stopping? false})
        (try
          (sut/run-cycle! {:roots [{:path "/tmp/repo" :label "demo"}]
                           :per-root-cache cache
                           :run-id 1
                           :event-n (atom 0)
                           :cycle-n (atom 0)
                           :cold-scan? false
                           :commit-ingest? false})
          (finally
            (reset! sut/!state nil)))
        (is (false? @commit-called?))))))

(deftest run-cycle-notifies-the-pattern-index-of-changes-deletes-and-renames
  (testing "every changed, deleted and renamed path reaches the pattern-index
            watcher, including library patterns, which are reconciled rather
            than dispatched to file-ingest"
    (let [seen (atom [])
          lib "/home/joe/code/futon3/library/demo"
          cache (atom {})]
      (with-redefs [sut/build-plan (fn [_ _]
                                     {:root "/tmp/repo"
                                      :label "demo"
                                      :snapshot {(str lib "/changed.flexiarg")
                                                 {:declaration-manifest [:x]}}
                                      :cache {}
                                      :moves {:renamed [{:from (str lib "/old.flexiarg")
                                                         :to (str lib "/new.flexiarg")}]
                                              :deleted [(str lib "/gone.flexiarg")]
                                              :added []}
                                      :ingest-paths [(str lib "/changed.flexiarg")]
                                      :first-cycle? false})
                    sut/detect-cross-root-moves (constantly [])
                    sut/heartbeat! (fn [& _] nil)
                    sut/reconcile-pattern-change! (fn [& _] {:status :ok})
                    sut/ingest-event! (fn [& _] {:status :ok})
                    sut/handle-deletion! (fn [& _] nil)
                    sut/handle-rename! (fn [& _] nil)
                    roots/watch-roots [{:path "/tmp/repo" :label "demo"}]
                    futon3c.watcher.pattern-index/on-file-event! (fn [p] (swap! seen conj p))]
        (reset! sut/!state {:stopping? false})
        (try
          (sut/run-cycle! {:roots [{:path "/tmp/repo" :label "demo"}]
                           :per-root-cache cache
                           :run-id 1
                           :event-n (atom 0)
                           :cycle-n (atom 0)
                           :cold-scan? false
                           :commit-ingest? false})
          (finally
            (reset! sut/!state nil)))
        (is (= #{(str lib "/changed.flexiarg") (str lib "/gone.flexiarg")
                 (str lib "/old.flexiarg") (str lib "/new.flexiarg")}
               (set @seen)))))))

(deftest heartbeat-failure-settles-successful-file-snapshot
  (testing "a post-ingest heartbeat failure does not replay unchanged files"
    (let [root (doto (java.io.File/createTempFile "watch-heartbeat-" "")
                 (.delete)
                 (.mkdirs))
          paths (mapv (fn [n]
                        (let [f (io/file root (str "changed_" n ".clj"))]
                          (spit f (str "(ns changed-" n ")\n"))
                          (.getPath f)))
                      (range 10))
          dispatched (atom [])
          cache (atom {})
          old-state @sut/!state]
      (with-redefs [sut/ingest-event!
                    (fn [{:keys [path]}]
                      (swap! dispatched conj path)
                      {:status :ingested})
                    sut/heartbeat!
                    (fn [{:keys [files-changed]}]
                      (when (pos? files-changed)
                        (throw (ex-info "heartbeat unavailable"
                                        {:error/type :heartbeat/unavailable}))))
                    roots/watch-roots [{:path (.getPath root) :label "fixture"}]]
        (reset! sut/!state {:stopping? false :heartbeat-health {}})
        (try
          (let [opts {:roots [{:path (.getPath root) :label "fixture"}]
                      :per-root-cache cache
                      :run-id 1 :event-n (atom 0) :cycle-n (atom 0)
                      :cold-scan? true :commit-ingest? false}]
            (sut/run-cycle! opts)
            (is (= (set paths) (set @dispatched)))
            (is (= :failed
                   (get-in @sut/!state
                           [:heartbeat-health (.getPath root) :status])))
            (is (true? (get-in @sut/!state
                               [:heartbeat-health (.getPath root) :retryable?])))
            (sut/run-cycle! opts)
            (is (= 10 (count @dispatched))
                "the unchanged second snapshot dispatches no files"))
          (finally
            (reset! sut/!state old-state)))))))

(deftest file-dispatch-failure-leaves-snapshot-unsettled
  (testing "a failed file dispatch is replayed on the next cycle"
    (let [root (doto (java.io.File/createTempFile "watch-dispatch-" "")
                 (.delete)
                 (.mkdirs))
          changed (io/file root "changed.clj")
          dispatches (atom 0)
          heartbeats (atom 0)
          cache (atom {})
          old-state @sut/!state]
      (spit changed "(ns changed)\n")
      (with-redefs [sut/ingest-event! (fn [_]
                                        (swap! dispatches inc)
                                        (throw (ex-info "dispatch failed" {})))
                    sut/heartbeat! (fn [_] (swap! heartbeats inc))
                    roots/watch-roots [{:path (.getPath root) :label "fixture"}]]
        (reset! sut/!state {:stopping? false :heartbeat-health {}})
        (try
          (let [opts {:roots [{:path (.getPath root) :label "fixture"}]
                      :per-root-cache cache
                      :run-id 1 :event-n (atom 0) :cycle-n (atom 0)
                      :cold-scan? true :commit-ingest? false}]
            (sut/run-cycle! opts)
            (sut/run-cycle! opts)
            (is (= 2 @dispatches) "the failed snapshot is retried")
            (is (zero? @heartbeats) "heartbeat follows only successful dispatch")
            (is (empty? @cache)))
          (finally
            (reset! sut/!state old-state)))))))

(deftest safe-cycle-updates-heartbeat-state
  (testing "successful cycles stamp timestamps and touch CYDER"
    (let [touched? (atom false)]
      (with-redefs [sut/run-cycle! (fn [_] :ok)
                    cyder/touch! (fn [id]
                                   (when (= "multi-watcher" id)
                                     (reset! touched? true)))]
        (reset! sut/!state {:stopping? false
                            :last-cycle-started-at nil
                            :last-cycle-finished-at nil
                            :last-error "old"
                            :last-subtask nil})
        (try
          (#'futon3c.watcher.multi/safe-cycle! {})
          (is (some? (:last-cycle-started-at @sut/!state)))
          (is (some? (:last-cycle-finished-at @sut/!state)))
          (is (nil? (:last-error @sut/!state)))
          (is (true? @touched?))
          (finally
            (reset! sut/!state nil)))))))

(deftest inbox-zero-cycle-projects-operational-readiness
  (let [sent (atom nil)]
    (with-redefs [sut/build-plan (fn [_ _]
                                   {:root "/tmp/repo" :label "demo"
                                    :snapshot [] :cache {}
                                    :moves {:renamed [] :deleted [] :added []}
                                    :ingest-paths [] :first-cycle? false})
                  sut/detect-cross-root-moves (constantly [])
                  sut/heartbeat! (fn [& _])
                  roots/watch-roots [{:path "/tmp/repo" :label "demo"}]
                  inbox-zero/run-cycle!
                  (fn [options]
                    (is (= [{:path "/tmp/repo" :label "demo"}] (:roots options)))
                    {:state {:records {}}
                     :observations-written 2
                     :projection {:dirty-sets [{:seat/id "seat:a:s"}]
                                  :ambiguous [{}] :unattributed [{}, {}]}})
                  inbox-zero/send-eligible-followups!
                  (fn [options] (reset! sent options) [{:ok? true}])]
      (reset! sut/!state {:stopping? false})
      (try
        (sut/run-cycle! {:roots [{:path "/tmp/repo" :label "demo"}]
                         :per-root-cache (atom {}) :run-id 1
                         :event-n (atom 0) :cycle-n (atom 0)
                         :cold-scan? false :commit-ingest? false
                         :inbox-zero-options {:state-path "/tmp/state.edn"
                                              :witness-path "/tmp/witnesses"
                                              :followup-url "http://agency/followups"}})
        (is (= {:enabled? true :ready? true
                :state-path "/tmp/state.edn" :witness-path "/tmp/witnesses"
                :followup-url "http://agency/followups"
                :observations-written 2 :dirty-set-count 1
                :ambiguous-count 1 :unattributed-count 2 :delivery-count 1
                :skipped-root-count 0 :skipped-roots []}
               (dissoc (:inbox-zero @sut/!state) :last-cycle-at)))
        (is (= "http://agency/followups" (:url @sent)))
        (finally (reset! sut/!state nil))))))

(deftest inbox-zero-writer-is-exclusive-and-released-across-restart
  (let [dir (doto (java.io.File/createTempFile "inbox-zero-owner-" "")
              (.delete) (.mkdirs))
        state-path (.getPath (io/file dir "state.edn"))
        witness-path (.getPath (io/file dir "witnesses"))
        options {:roots [] :interval-ms 600000 :commit-ingest? false
                 :inbox-zero-options {:state-path state-path
                                      :witness-path witness-path}}]
    (inbox-zero/write-witness!
     witness-path
     {:record/type :inbox-zero/session-seat
      :seat/id "seat:test:session" :agent/id "test" :session/id "session"
      :surface :test :host/id "test-host" :workspace/root (.getPath dir)
      :observed-at (java.util.Date. 1000)
      :registry-witness {:session/id "session"}})
    (sut/stop!)
    (try
      (sut/start! options)
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already running"
                            (sut/start! options)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already has a writer"
                            ((private-var 'acquire-inbox-zero-writer!) state-path)))
      (is (= true (get-in (sut/status nil) [:inbox-zero :enabled?])))
      (sut/tick!)
      (let [snapshot (slurp state-path)]
      (sut/stop!)
      ;; A clean restart reacquires the same path and replays its durable state.
      (sut/start! options)
      (sut/tick!)
      (is (= state-path (get-in (sut/status nil) [:inbox-zero :state-path])))
      (is (= snapshot (slurp state-path))))
      (finally (sut/stop!)))))

(deftest describe-cycle-error-names-the-failing-subject
  (is (= "Git command failed {:error/type :inbox-zero/git-failed, :repo/root \"/tmp/futon5a\", :args [\"rev-parse\" \"HEAD\"], :exit 128}"
         (sut/describe-cycle-error
          (ex-info "Git command failed"
                   {:error/type :inbox-zero/git-failed
                    :repo/root "/tmp/futon5a"
                    :args ["rev-parse" "HEAD"]
                    :exit 128
                    :stderr "fatal: not a git repository"}))))
  (is (= "plain failure"
         (sut/describe-cycle-error (RuntimeException. "plain failure")))))

(deftest scope-lane-is-bindable-in-process
  (testing "arm-scope-lane! arms without env; disarm-scope-lane! restores the env default"
    (is (false? (:enabled? (sut/disarm-scope-lane!))) "env default is OFF")
    (is (true? (boolean (:enabled? (sut/arm-scope-lane!)))))
    (is (true? (boolean (sut/scope-lane-enabled?))))
    (is (false? (boolean (:enabled? (sut/disarm-scope-lane!)))))))

(deftest mission-record-refresh-resolves-futon2-writer
  (testing "the lane's record refresh resolves futon2's single record writer"
    (is (ifn? (requiring-resolve 'futon2.aif.mission-registry/upsert-mission-record!)))))

;; Added 2026-09-17 by claude-4 in review of c84abfcd. The scope lane's stem
;; pattern deliberately admits excursions and campaigns; futon2's registry
;; admits only holes/missions/M-*.md. Without a guard every E-/C- doc-land
;; came back :path-not-admitted and was filed in the lane report as an error,
;; which would make a real failure unreadable.
(deftest non-mission-stems-are-not-record-failures-test
  (let [refresh #'futon3c.watcher.multi/refresh-mission-record!]
    (doseq [[stem path] [["C-topology" "/home/joe/code/futon3/holes/campaigns/C-topology.md"]
                         ["E-crossed-bells" "/home/joe/code/futon3c/holes/excursions/E-crossed-bells.md"]]]
      (let [res (refresh stem path)]
        (is (= :not-applicable (:status res)) (str stem " is not a mission record"))
        (is (= :not-a-mission-doc (:reason res)))))))

(deftest mission-stems-still-reach-the-writer-test
  (let [refresh #'futon3c.watcher.multi/refresh-mission-record!
        seen (atom nil)]
    (with-redefs [requiring-resolve (fn [sym]
                                      (is (= 'futon2.aif.mission-registry/upsert-mission-record! sym))
                                      (fn [arg] (reset! seen arg) {:status :unchanged}))]
      (is (= :unchanged (:status (refresh "M-alpha" "/x/holes/missions/M-alpha.md"))))
      (is (= {:path "/x/holes/missions/M-alpha.md"} @seen)))))

(deftest scope-tree-binders-reads-keywordized-count-map
  (testing "binder names from :scope-count-by-binder-type come back as strings, not keywords"
    (let [f (doto (java.io.File/createTempFile "scope-tree-" ".json") .deleteOnExit)]
      (spit f "{\"scope-count-by-binder-type\": {\"loose-section\": 3, \"map-item\": 1},\n \"scope-hyperedges\": [{\"binder-type\": \"ignored\"}]}")
      (with-redefs-fn {#'sut/mission-scope-tree-path (fn [_] (.getPath f))}
        #(is (= ["loose-section" "map-item"]
                (#'sut/scope-tree-binders "E-any"))))))
  (testing "without a count map, binder-type values from the hyperedges are used"
    (let [f (doto (java.io.File/createTempFile "scope-tree-" ".json") .deleteOnExit)]
      (spit f "{\"scope-hyperedges\": [{\"binder-type\": \"map-item\"}, {\"binder-type\": \"map-item\"}, {}]}")
      (with-redefs-fn {#'sut/mission-scope-tree-path (fn [_] (.getPath f))}
        #(is (= ["map-item"] (#'sut/scope-tree-binders "E-any")))))))
(deftest shadow-journal-reconciles-the-watcher-snapshot
  (let [state (atom (file-change-journal/empty-state 4))
        reconcile @#'sut/reconcile-file-change-journal!]
    (is (= :seeded
           (:outcome (reconcile state {:root "/repo" :label "repo-d"
                                       :snapshot {"a.clj" {:hash "h1"}}}))))
    (is (= :reconciled
           (:outcome (reconcile state {:root "/repo" :label "repo-d"
                                       :snapshot {"a.clj" {:hash "h2"}}}))))
    (is (= [["a.clj" "h2"]]
           (mapv (juxt :path :content-id) (:journal @state))))))

(deftest hot-reloaded-watcher-declares-journal-rearm-condition
  (let [prior @sut/!state]
    (try
      (reset! sut/!state {:executor ::pre-reload-executor
                          :event-n (atom 0) :cycle-n (atom 1)
                          :per-root-cache (atom {}) :roots []})
      (is (= {:status :not-armed
              :rearm :restart-watcher-after-file-change-journal-reload}
             (:file-change-journal (sut/status nil))))
      (is (= {:status :not-armed
              :rearm :restart-watcher-after-file-change-shadow-reload}
             (:file-change-shadow (sut/status nil))))
      (finally (reset! sut/!state prior)))))

(deftest shadow-refusal-does-not-abort-later-cycle-work
  (let [prior @sut/!state
        journal (atom (file-change-journal/empty-state 4))
        shadow (atom {:projector nil :max-retained 4 :demands [] :outcomes []})
        freshness-ran? (atom false)]
    (try
      (reset! sut/!state {:last-subtask nil})
      (with-redefs [giraffe-run/current-missions-freshness
                    (constantly {:fresh? true :computed-sha256 "x"
                                 :run-sha256 "x" :run-id "g"})
                    freshness/check+notify!
                    (fn [_ _] (reset! freshness-ran? true) {:ok? true})]
        (sut/run-cycle! {:roots [] :per-root-cache (atom {})
                         :run-id 1 :event-n (atom 0) :cycle-n (atom 59)
                         :cold-scan? false :commit-ingest? false
                         :file-change-journal journal
                         :file-change-shadow shadow
                         :file-change-giraffe-probe
                         (atom {:task nil
                                :last-result {:fresh? true
                                              :computed-sha256 "x"
                                              :run-sha256 "x" :run-id "g"
                                              :started-at-ms Long/MAX_VALUE}})})
        (is @freshness-ran?)
        (is (= :refused (:outcome (last (:outcomes @shadow))))))
      (finally (reset! sut/!state prior)))))

(deftest giraffe-freshness-probe-is-nonblocking-single-flight
  (let [gate (promise)
        task (future @gate)
        probe (atom {:task task :task-started-at-ms 0})
        poll @#'sut/poll-giraffe-freshness!]
    (is (nil? (poll probe 0)))
    (is (identical? task (:task @probe)))
    (deliver gate {:fresh? false :computed-sha256 "new" :run-sha256 "old"})
    @task
    (is (= "new" (:computed-sha256 (poll probe 0))))
    (is (nil? (:task @probe)))
    (is (= "new" (:computed-sha256 (poll probe 0)))
        "the same result remains available to a sink in this cycle")
    (with-redefs [giraffe-run/current-missions-freshness (constantly nil)]
      (is (nil? (poll probe (inc (:started-at-ms (:last-result @probe)))))
          "a later trigger starts a new probe instead of reusing stale data"))))

(deftest legacy-authority-cannot-enter-the-demand-ledger
  (let [prior @sut/!state
        journal (atom (file-change-journal/empty-state 4))
        shadow (atom (assoc-in (shadow-consumer/empty-state 10 30 4)
                               [:projector :giraffe-pending]
                               {:first-at-ms 0 :last-at-ms 0 :changed-paths []
                                :level-jump? true :trigger-basis :restart}))
        task (future nil)
        probe (atom {:task task :task-started-at-ms 0})
        writes (atom [])]
    @task
    (try
      (reset! sut/!state {:last-subtask nil})
      (with-redefs [shadow-ledger/append! (fn [_ record]
                                           (swap! writes conj record))]
        (sut/run-cycle! {:roots [] :per-root-cache (atom {})
                         :run-id 1 :event-n (atom 0) :cycle-n (atom 0)
                         :cold-scan? false :commit-ingest? false
                         :file-change-journal journal
                         :file-change-shadow shadow
                         :file-change-giraffe-probe probe})
        (is (empty? @writes))
        (is (= :giraffe-authority-invocation-absent
               (:reason (last (:outcomes @shadow))))))
      (finally (reset! sut/!state prior)))))

(deftest legacy-freshness-result-is-retried-for-a-newer-demand
  (let [calls (atom 0)
        first-task (future nil)
        probe (atom {:task first-task :task-started-at-ms 0})
        poll @#'sut/poll-giraffe-freshness!]
    @first-task
    (with-redefs [giraffe-run/current-missions-freshness
                  (fn []
                    (swap! calls inc)
                    {:fresh? true :computed-sha256 "new" :run-sha256 "new"})]
      (is (nil? (poll probe 1)) "legacy result is too old and starts a retry")
      (let [task (:task @probe)]
        (is task)
        @task
        (is (= "new" (:computed-sha256 (poll probe 1))))
        (is (= 1 @calls))))))

(deftest superseded-cycle-cannot-publish-settlement-health
  (let [j (atom (file-change-journal/empty-state 4))
        settlement (atom (settlement-consumer/empty-state [] 4))]
    (reset! sut/!state {:run-id 2 :stopping? false})
    (try
      (with-redefs [sut/build-plan (fn [_ _]
                                     {:root "/tmp" :label "test" :snapshot {}
                                      :cache {} :moves {:renamed [] :deleted [] :added []}
                                      :ingest-paths [] :first-cycle? false})
                    sut/detect-cross-root-moves (constantly [])
                    sut/heartbeat! (fn [& _])]
        (sut/run-cycle! {:roots [{:path "/tmp" :label "test"}]
                         :per-root-cache (atom {}) :run-id 1
                         :event-n (atom 0) :cycle-n (atom 0)
                         :cold-scan? false :commit-ingest? false
                         :file-change-journal j
                         :file-change-settlement settlement})
        (is (nil? (:file-change-settlement-health @sut/!state))))
      (finally (reset! sut/!state nil)))))

(deftest returned-ingest-error-settles-snapshot
  (testing "a per-file :status :error is logged, not replayed every cycle"
    (let [root (doto (java.io.File/createTempFile "watch-ingest-error-" "")
                 (.delete)
                 (.mkdirs))
          changed (io/file root "changed.clj")
          dispatches (atom 0)
          cache (atom {})
          old-state @sut/!state]
      (spit changed "(ns changed)\n")
      (with-redefs [sut/ingest-event! (fn [_]
                                        (swap! dispatches inc)
                                        {:status :error :error "store timeout"})
                    sut/heartbeat! (fn [_] nil)
                    roots/watch-roots [{:path (.getPath root) :label "fixture"}]]
        (reset! sut/!state {:stopping? false :heartbeat-health {}})
        (try
          (let [opts {:roots [{:path (.getPath root) :label "fixture"}]
                      :per-root-cache cache
                      :run-id 1 :event-n (atom 0) :cycle-n (atom 0)
                      :cold-scan? true :commit-ingest? false}]
            (sut/run-cycle! opts)
            (sut/run-cycle! opts)
            (is (= 1 @dispatches) "the unchanged file is not re-dispatched")
            (is (seq @cache)))
          (finally
            (reset! sut/!state old-state)))))))
