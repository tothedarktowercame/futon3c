(ns futon3c.watcher.file-ingest-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.scripts.mission-scope-ingest :as scope-ingest]
            [futon3c.watcher.file-ingest :as sut]
            [futon3c.watcher.multi :as multi]
            [futon3c.watcher.scope-reingest :as scope-reingest]
            [futon3c.giraffe.reread-service :as reread-service]))

(deftest mission-doc-path-stays-inside-stack-roots
  (testing "mission-doc ingest is scoped to holes/missions under /home/joe/code"
    (is (true? (sut/mission-doc-path? "/home/joe/code/futon3/holes/missions/M-live-geometric-stack.md")))
    (is (false? (sut/mission-doc-path? "/home/joe/npt/missions/M-ukrns-wp.md")))
    (is (false? (sut/mission-doc-path? "/home/joe/code/futon3/holes/missions/notes.md")))))

(deftest excursion-doc-path-stays-inside-stack-roots
  (testing "excursion ingest is scoped to E-prefix docs under holes/missions"
    (is (true? (sut/excursion-doc-path? "/home/joe/code/futon3c/holes/missions/E-night-shift.md")))
    (is (false? (sut/excursion-doc-path? "/home/joe/code/futon3c/holes/missions/M-night-shift.md")))
    (is (false? (multi/watched? "/home/joe/code/futon3c/.state/frame/holes/missions/E-night-shift.md")))))

(deftest sorry-registry-path-detection-stays-narrow
  (testing "only the canonical futon2 sorry registry gets the special watcher path"
    (is (true? (sut/sorry-registry-path? "/home/joe/code/futon2/resources/sorrys.edn"))) ; R-A.1 canonical
    (is (true? (sut/sorry-registry-path? "/home/joe/code/futon2/data/sorrys.edn")))      ; transition-safe
    (is (false? (sut/sorry-registry-path? "/home/joe/code/futon2/data/other.edn")))
    (is (false? (sut/sorry-registry-path? "/home/joe/code/futon2/resources/other.edn")))
    (is (false? (sut/sorry-registry-path? "/home/joe/code/futon3c/data/sorrys.edn")))))

(deftest sorry-endpoint-normalization-keeps-local-name-and-label
  (is (= "futon2/sorry/r3a-likelihood-coupling-density"
         (sut/normalize-sorry-endpoint "futon2"
                                       :sorry/r3a-likelihood-coupling-density))))

(deftest file-endpoint-normalization-keeps-repo-label-and-relative-path
  (is (= "futon3c-d/file/src/futon3c/aif/stack_generator.clj"
         (sut/normalize-file-endpoint
          "/home/joe/code/futon3c/src/futon3c/aif/stack_generator.clj")))
  (is (= "vsat-d/file/docs/spec.md"
         (sut/normalize-file-endpoint
          "/home/joe/vsat/docs/spec.md"))))

(deftest mission-code-paths-project-to-file-to-mission-edges
  (let [plan (sut/build-file-to-mission-edge-docs
              {:path "/home/joe/code/futon3c/holes/missions/M-mission-wiring.md"
               :label "futon3c-d"
               :mission-id "mission-wiring"
               :mission-endpoint "futon3c-d/mission/mission-wiring"
               :mission-code-paths ["/home/joe/code/futon3c/src/futon3c/aif/stack_generator.clj"
                                    "/home/joe/code/futon3/scripts/ingest_one_file.clj"]})]
    (is (= 2 (count (:edge-docs plan))))
    (is (empty? (:unresolved-code-paths plan)))
    (is (= ["futon3c-d/file/src/futon3c/aif/stack_generator.clj"
            "futon3c-d/mission/mission-wiring"]
           (:endpoints (first (:edge-docs plan)))))
    (is (= "mission/code-paths"
           (get-in (first (:edge-docs plan))
                   [:props "relation/source-field"])))
    (is (= "mission/mentions-file"
           (get-in (first (:edge-docs plan))
                   [:props "relation/semantics"])))
    (is (= "mentions/stated"
           (get-in (first (:edge-docs plan))
                   [:props "relation/subtype"])))
    (is (true? (get-in (first (:edge-docs plan))
                       [:props "relation/feeds-mu?"])))
    (is (false? (get-in (first (:edge-docs plan))
                        [:props "relation/feeds-A?"])))
    (is (= "futon3c-d/mission/mission-wiring"
           (get-in (first (:edge-docs plan))
                   [:props "relation/logical-source-endpoint"])))
    (is (= "futon3c-d/file/src/futon3c/aif/stack_generator.clj"
           (get-in (first (:edge-docs plan))
                   [:props "relation/logical-target-endpoint"])))))

(deftest ingest-mission-doc-emits-one-file-to-mission-edge-per-code-path
  (let [posted (atom [])]
    (with-redefs [sut/sync-mission!
                  (fn [_path _root]
                    {:ok? true
                     :status 200
                     :body {:mission {:mission/id "mission-wiring"
                                      :mission/title "Mission Wiring"
                                      :mission/status "in-progress"
                                      :mission/repo "futon3c"
                                      :mission/date "2026-05-27"
                                      :mission/owner "Joe"
                                      :mission/summary "fixture"
                                      :mission/cross-refs []
                                      :mission/code-paths ["/home/joe/code/futon3c/src/futon3c/aif/stack_generator.clj"
                                                           "/home/joe/code/futon3/scripts/ingest_one_file.clj"]
                                      :mission/phase "identify"
                                      :mission/mtime "2026-05-27"
                                      :mission/psrs []
                                      :mission/purs []}}})
                  sut/post-hyperedge! (fn [& _] {:ok? true})
                  sut/post-entity! (fn [& _] {:ok? true})
                  sut/emit-cross-ref-edges! (fn [& _] {:emitted 0 :unresolved 0 :failed 0})
                  sut/post-hyperedge-doc! (fn [doc]
                                            (swap! posted conj doc)
                                            {:ok? true})]
      (let [result (sut/ingest-mission-doc! {:path "/home/joe/code/futon3c/holes/missions/M-mission-wiring.md"
                                             :label "futon3c-d"
                                             :root "/home/joe/code/futon3c"})]
        (is (= 2 (:edges result)))
        (is (= 2 (count @posted)))
        (is (every? #(= "code/v05/file→mission" (:hx-type %)) @posted))
        (is (every? #(some #{"mission/mentions-file"} (:labels %)) @posted))
        (is (every? #(= "mentions/stated"
                        (get-in % [:props "relation/subtype"]))
                    @posted))
        (is (= ["futon3c-d/file/src/futon3c/aif/stack_generator.clj"
                "futon3c-d/mission/mission-wiring"]
               (:endpoints (first @posted))))))))

(deftest ingest-excursion-doc-emits-vertex-and-parent-edge
  (let [posted (atom [])
        posted-entity (atom nil)]
    (with-redefs [sut/post-hyperedge! (fn [& _] {:ok? true})
                  sut/post-entity! (fn [entity]
                                     (reset! posted-entity entity)
                                     {:ok? true})
                  sut/post-hyperedge-doc! (fn [doc]
                                            (swap! posted conj doc)
                                            {:ok? true})]
      (let [result (sut/ingest-excursion-doc! {:path "/home/joe/code/futon3c/holes/missions/E-support-coverage.md"
                                               :label "futon3c-d"})]
        (is (= 1 (:vertices result)))
        (is (= 1 (:edges result)))
        (is (= "support-coverage" (get-in result [:excursion :excursion/id])))
        (is (= "futon3c-d/mission/war-machine-pilot"
               (get-in result [:excursion :excursion/parent-mission])))
        (is (= "code/v05/excursion→parent-mission"
               (:hx-type (first @posted))))
        (is (= ["futon3c-d/excursion/support-coverage"
                "futon3c-d/mission/war-machine-pilot"]
               (:endpoints (first @posted))))
        (is (= "futon3c"
               (get-in @posted-entity [:props "provenance/repo"])))
        (is (= "/home/joe/code/futon3c/holes/missions/E-support-coverage.md"
               (get-in @posted-entity [:props "provenance/path"])))))))

(deftest excursion-hazel-room-assignment-emits-a-room-and-typed-relation
  (let [{:keys [vertex-doc edge-docs]}
        (sut/build-excursion-docs
         {:path "/home/joe/code/futon3c/holes/excursions/E-pattern-monkey.md"
          :label "futon3c-d"
          :excursion {:excursion/id "pattern-monkey"
                      :excursion/hazel-room "/home/joe/storage/cascade-live/hazel-harness/pattern-monkey/room.hz"
                      :excursion/futon-room "F 3.20"}})
        by-type (group-by :hx-type edge-docs)]
    (is (= "/home/joe/storage/cascade-live/hazel-harness/pattern-monkey/room.hz"
           (get-in vertex-doc [:props "excursion/hazel-room"])))
    (is (= ["hazel/room/pattern-monkey"]
           (:endpoints (first (get by-type "code/v05/hazel-room")))))
    (is (= "F 3.20"
           (get-in (first (get by-type "code/v05/hazel-room"))
                   [:props "hazel-room/futon-address"])))
    (is (= ["futon3c-d/excursion/pattern-monkey" "hazel/room/pattern-monkey"]
           (:endpoints (first (get by-type "code/v05/excursion→hazel-room")))))))

(deftest fixture-roundtrip-stays-lossless-on-three-cases
  (let [report (sut/fixture-sorry-roundtrip {:path "/home/joe/code/futon2/resources/sorrys.edn"
                                             :label "futon2"})]
    (is (true? (:pass? report)))
    (is (= 3 (:case-count report)))
    (is (true? (:lossless-roundtrip? report)))
    (is (every? :passed? (:cases report)))))

(deftest watcher-and-scope-lane-derive-the-same-mission-entity-id
  (testing "one fixture mission, both writers, one lowercase-slugged id"
    (let [posted-entity (atom nil)]
      (with-redefs [sut/sync-mission!
                    (fn [_path _root]
                      {:ok? true
                       :status 200
                       :body {:mission {:mission/id "G-over-cascades"
                                        :mission/title "G over cascades"
                                        :mission/status "open"
                                        :mission/repo "futon2"
                                        :mission/summary "fixture"
                                        :mission/cross-refs []
                                        :mission/code-paths []
                                        :mission/phase "map"
                                        :mission/psrs []
                                        :mission/purs []}}})
                    sut/post-hyperedge! (fn [& _args] {:ok? true})
                    sut/post-entity! (fn [entity]
                                       (reset! posted-entity entity)
                                       {:ok? true})
                    sut/emit-cross-ref-edges! (fn [& _args] {:emitted 0 :unresolved 0 :failed 0})
                    sut/post-hyperedge-doc! (fn [_doc] {:ok? true})]
        (sut/ingest-mission-doc! {:path "/home/joe/code/futon2/holes/missions/M-G-over-cascades.md"
                                  :label "futon2-d"
                                  :root "/home/joe/code/futon2"})
        (is (= "futon2-d/mission/g-over-cascades" (:id @posted-entity))
            "the watcher lowercases the slug — case no longer splits entities")
        (is (= (#'scope-ingest/mission-doc-id
                "M-G-over-cascades"
                "/home/joe/code/futon2/holes/missions/M-G-over-cascades.md")
               (:id @posted-entity))
            "scope lane derives the identical id from the path")))))

(deftest failed-entity-write-counts-as-a-failure
  ;; claude-13, 2026-11-13: the entity write's result used to be discarded,
  ;; so three excursions had a vertex but no entity and nothing reported it.
  ;; Invented fixture data.
  (with-redefs [sut/sync-mission!
                (fn [_ _] {:ok? true :status 200
                           :body {:mission {:mission/id "invented" :mission/title "Invented"
                                            :mission/status "in-progress" :mission/repo "futon3c"
                                            :mission/cross-refs [] :mission/code-paths []
                                            :mission/phase "identify"}}})
                sut/post-hyperedge! (fn [& _] {:ok? true})
                sut/post-entity! (fn [& _] {:ok? false})
                sut/emit-cross-ref-edges! (fn [& _] {:emitted 0 :unresolved 0 :failed 0})
                sut/post-hyperedge-doc! (fn [_] {:ok? true})]
    (let [result (sut/ingest-mission-doc! {:path "/home/joe/code/futon3c/holes/missions/M-invented.md"
                                           :label "futon3c-d"
                                           :root "/home/joe/code/futon3c"})]
      (is (= 1 (:failed result)))
      (is (false? (:entity-ok? result))))))

;; Invented fixtures only: no substrate HTTP calls or background scope work.
(deftest ticket-path-recognition-is-shared-and-narrow
  (let [path "/home/joe/code/futon3c/holes/tickets/T-Invented-Check.md"]
    (is (sut/ticket-doc-path? path))
    (is (multi/watched? path))
    (is (= "T-Invented-Check" (#'multi/mission-stem-from-path path)))
    (doseq [path ["/home/joe/code/futon3c/holes/T-invented-report.md"
                  "/home/joe/code/futon3c/holes/missions/T-invented-report.md"
                  "/home/joe/code/futon3c/holes/tickets/M-invented.md"]]
      (is (not (sut/ticket-doc-path? path)))
      (is (not (multi/watched? path))))
    (is (not (multi/watched? "/home/joe/code/futon3c/.state/holes/tickets/T-invented.md")))))

(deftest ticket-ingest-writes-canonical-entity-and-reports-write-failure
  (let [path "/home/joe/code/futon3c/holes/tickets/T-Invented-Check.md"
        id "futon3c-d/ticket/invented-check"]
    (doseq [success? [true false]]
      (let [entities (atom []) vertices (atom [])]
        (with-redefs [clojure.core/slurp (fn [_] "# T-Invented-Check — invented fixture\n\n**Status:** DONE\n")
                      sut/post-hyperedge! (fn [& args] (swap! vertices conj args) {:ok? true})
                      sut/post-entity! (fn [entity] (swap! entities conj entity) {:ok? success?})]
          (let [result (sut/ingest-ticket-doc! {:path path :label "futon3c-d"})]
            (is (= 1 (count @entities)))
            (is (= {:id id :name id :type "ticket/doc" :external-id "T-Invented-Check"
                    :source "ticket-doc-watcher"
                    :props {"ticket/id" "Invented-Check"
                            "ticket/title" "T-Invented-Check — invented fixture"
                            "ticket/status" "complete" "ticket/raw-status" "DONE"
                            "provenance/repo" "futon3c" "provenance/path" path}}
                   (first @entities)))
            (is (= ["code/v05/ticket-doc" [id]] (vec (take 2 (first @vertices)))))
            (is (= path (get (nth (first @vertices) 3) "source-file")))
            (is (= success? (:entity-ok? result)))
            (is (= (if success? 0 1) (:failed result)))))))))

(deftest ticket-status-header-variants
  (doseq [[header expected raw] [["**Status:** OPEN" :in-progress "OPEN"]
                                 ["**Status**: BLOCKED" :blocked "BLOCKED"]
                                 ["**Status: NOT STARTED**" :ready "NOT STARTED"]
                                 ["Status: ABANDONED" :nonstarter "ABANDONED"]
                                 ["**Status: SCOPED, NOT STARTED.**" :ready "SCOPED, NOT STARTED."]
                                 ["No status header" :unknown nil]]]
    (with-redefs [clojure.core/slurp (fn [_] (str "# Invented ticket\n" header "\n"))]
      (let [ticket (sut/parse-ticket-md "/invented/holes/tickets/T-test.md")]
        (is (= expected (:ticket/status ticket)))
        (is (= raw (:ticket/raw-status ticket)))))))

(deftest ticket-dispatch-schedules-scopes-only-after-entity-success
  (let [path "/home/joe/code/futon3c/holes/tickets/T-invented.md"]
    (doseq [success? [true false]]
      (let [scheduled (atom []) notified (atom [])]
        (with-redefs [sut/file-exists? (constantly true)
                      sut/ingest-ticket-doc! (fn [opts]
                                               (is (= {:path path :label "futon3c-d"} opts))
                                               {:entity-ok? success? :failed (if success? 0 1)})
                      scope-reingest/schedule! #(swap! scheduled conj %)
                      reread-service/notify-doc-changed! #(swap! notified conj %)]
          (let [result (sut/dispatch! {:path path :label "futon3c-d" :root "/home/joe/code/futon3c"})]
            (is (= :ticket-doc (:status result)))
            (is (= [path] @notified))
            (is (= (if success? [path] []) @scheduled))))))))

(deftest nested-holes-copies-are-not-documents
  ;; claude-13, 2026-11-13: run records under holes/labs/ keep copies of
  ;; mission docs; they gave M-u88 a second entity. Invented paths.
  (let [copy "/home/joe/code/futon3c/holes/labs/run-x/authority/holes/missions/M-invented.md"
        real "/home/joe/code/futon3c/holes/missions/M-invented.md"]
    (is (sut/nested-holes-copy? copy))
    (is (not (sut/nested-holes-copy? real)))
    (is (not (sut/mission-doc-path? copy)))
    (is (sut/mission-doc-path? real))
    (is (not (sut/excursion-doc-path? "/x/holes/labs/r/holes/excursions/E-invented.md")))
    (is (not (sut/ticket-doc-path? "/x/holes/labs/r/holes/tickets/T-invented.md")))
    (is (sut/ticket-doc-path? "/x/holes/tickets/T-invented.md"))))

(deftest mission-and-excursion-dispatch-notify-reread-service
  (doseq [path ["/home/joe/code/futon3c/holes/missions/M-event-fixture.md"
                "/home/joe/code/futon3c/holes/excursions/E-event-fixture.md"]]
    (let [notified (atom [])]
      (with-redefs [sut/file-exists? (constantly true)
                    sut/ingest-mission-doc! (constantly {})
                    sut/ingest-excursion-doc! (constantly {})
                    scope-reingest/schedule! (constantly :scheduled)
                    reread-service/notify-doc-changed! #(swap! notified conj %)]
        (sut/dispatch! {:path path :root "/home/joe/code/futon3c" :label "fixture"})
        (is (= [path] @notified))))))


(deftest ticket-status-in-bold-sentence-forms
  ;; claude-13, 2026-11-14: 16 tickets wrote "**Status: DONE (...).** ..." or
  ;; "**Status (triaged ...): SUPERSEDED.**". Invented text.
  (doseq [[line want] [["**Status: DONE (closed 2026-10-27, invented).** More." :complete]
                       ["**Status (triaged 2026-09-01): SUPERSEDED.** More." :complete]
                       ["**Status (triaged 2026-09-01): DONE-IN-FACT.** More." :complete]]]
    (let [f (java.io.File/createTempFile "T-invented" ".md")]
      (spit f (str "# T-invented\n\n" line "\n"))
      (is (= want (:ticket/status (sut/parse-ticket-md (.getPath f)))) line))))

(deftest stopped-reread-notifications-are-visible-and-rate-limited
  (with-redefs [sut/reread-warning-at (atom nil)
                reread-service/notify-doc-changed! (constantly {:status :stopped})
                sut/file-exists? (constantly true)
                sut/mission-doc-path? (constantly true)
                sut/ingest-mission-doc! (constantly {})
                scope-reingest/schedule! (constantly nil)]
    (let [event {:path "/invented/holes/missions/M-example.md" :label "fixture"}
          output (with-out-str (sut/dispatch! event) (sut/dispatch! event))]
      (is (.contains output "giraffe-reread stopped"))
      (is (.contains output (:path event)))
      (is (= 1 (count (re-seq #"notification not scheduled" output)))))))
