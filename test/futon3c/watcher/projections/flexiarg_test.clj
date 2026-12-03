(ns futon3c.watcher.projections.flexiarg-test
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [babashka.http-client :as http]
            [futon3c.watcher.file-ingest :as file-ingest]
            [futon3c.watcher.projections.flexiarg :as sut]))

(def orchestration-pattern-path
  "/home/joe/code/futon3/library/orchestration/state-in-substrate-deltas-in-messages.flexiarg")

(def fulab-multiarg-path
  "/home/joe/code/futon3/library/fulab/fulab-patterns.multiarg")

(def proof-architecture-path
  "/home/joe/code/futon3/library/math-strategy/proof-architecture.flexiarg")

(deftest collect-multiarg-projects-every-declared-pattern
  (testing ".multiarg is watched and every @arg block becomes a pattern var"
    (is (contains? sut/src-exts "multiarg"))
    (let [{:keys [vars]} (sut/collect-file fulab-multiarg-path)]
      (is (= 11 (count vars)))
      (is (= "fulab/clock-in" (:pattern/id (first vars))))
      (is (= "fulab/tradeoff-record" (:pattern/id (last vars)))))))

(deftest collect-file-exposes-semantic-pattern-fields
  (let [v (-> (sut/collect-file proof-architecture-path) :vars first)]
    (is (= ["math-informal/separate-into-independent-pieces"]
           (:pattern/why v)))
    (is (= [] (:pattern/see-also v)))
    (is (= ["CA" "FA"] (:pattern/cross-list v)))))

(deftest collect-file-projects-canonical-pattern-packet
  (testing "the watcher reuses the canonical parser and keeps structured slots"
    (let [{:keys [ns aliases vars tests is-test?]} (sut/collect-file orchestration-pattern-path)
          v (first vars)
          slot-keys (mapv :slot/name-key (:pattern/slots v))]
      (is (= "flexiarg.orchestration" ns))
      (is (= {} aliases))
      (is (false? is-test?))
      (is (= [] tests))
      (is (= 1 (count vars)))
      (is (= "flexiarg.orchestration/state-in-substrate-deltas-in-messages"
             (:var/qname v)))
      (is (= "orchestration/state-in-substrate-deltas-in-messages"
             (:pattern/id v)))
      (is (= "Lift State Into Shared Substrate; Keep Messages As Deltas"
             (:pattern/title v)))
      (is (map? (:pattern/directives v)))
      (is (= ["📁/?"] (:pattern/sigils-raw v)))
      (is (true? (:pattern/sigil-pending v)))
      (is (= 10 (count (:pattern/slots v))))
      (is (= ["conclusion" "context" "if" "however" "then"
              "because" "next-steps" "does-not-apply"
              "instances" "related"]
             slot-keys))
      (is (str/includes? (get-in v [:pattern/slots 2 :slot/text])
                         "more than one back-and-forth")))))

(deftest ingest-one-file-emits-pattern-props-and-slot-edges
  (testing "phase-4.5 ingest posts rich pattern props and one deterministic edge per slot"
    (let [hx-calls (atom [])
          doc-calls (atom [])]
      (with-redefs [file-ingest/post-hyperedge! (fn [hx-type endpoints labels props]
                                                  (swap! hx-calls conj {:hx-type hx-type
                                                                        :endpoints endpoints
                                                                        :labels labels
                                                                        :props props})
                                                  {:ok? true})
                    file-ingest/post-hyperedge-doc! (fn [payload]
                                                     (swap! doc-calls conj payload)
                                                     {:ok? true})]
        (let [stats (file-ingest/ingest-one-file! {:path orchestration-pattern-path
                                                   :label "futon3"
                                                   :root-ctx {:by-ns {}}})
              var-call (some #(when (= "code/v05/var" (:hx-type %)) %) @hx-calls)
              contains-call (some #(when (= "code/v05/contains" (:hx-type %)) %) @hx-calls)
              first-slot (first @doc-calls)]
          (is (= {:vertices 2 :edges 11 :failed 0 :retracted 0} stats))
          (is (= ["futon3/flexiarg.orchestration/state-in-substrate-deltas-in-messages"]
                 (:endpoints var-call)))
          (is (= "Lift State Into Shared Substrate; Keep Messages As Deltas"
                 (get-in var-call [:props "pattern/title"])))
          (is (= true (get-in var-call [:props "pattern/sigil-pending"])))
          (is (str/includes? (get-in var-call [:props "pattern/if"])
                             "more than one back-and-forth"))
          (is (= 10 (count (get-in var-call [:props "pattern/slots"]))))
          (is (= ["futon3/flexiarg.orchestration"
                  "futon3/flexiarg.orchestration/state-in-substrate-deltas-in-messages"]
                 (:endpoints contains-call)))
          (is (= 10 (count @doc-calls)))
          (is (= "hx:code/v05/pattern-slot:flexiarg.orchestration/state-in-substrate-deltas-in-messages:0:conclusion"
                 (:id first-slot)))
          (is (= ["futon3/flexiarg.orchestration/state-in-substrate-deltas-in-messages"
                  "slot/conclusion"]
                 (:endpoints first-slot)))
          (is (= "orchestration/state-in-substrate-deltas-in-messages"
                 (get-in first-slot [:props "pattern/id"])))
          (is (= "conclusion" (get-in first-slot [:props "slot/name-key"])))
          (is (str/includes? (get-in first-slot [:props "slot/text"])
                             "lift state into a shared substrate")))))))

(deftest watcher-reports-only-unknown-directives-per-file
  (let [file (io/file (System/getProperty "java.io.tmpdir")
                      (str "flexiarg-directives-" (java.util.UUID/randomUUID)
                           ".flexiarg"))]
    (try
      (spit file (str "@flexiarg demo/reporter\n"
                      "@bits 01010101\n"
                      "@wibble invented\n"
                      "! conclusion:\n  reporter fixture\n"
                      "+ IF:\n  condition\n"
                      "+ HOWEVER:\n  tension\n"
                      "+ THEN:\n  action\n"
                      "+ BECAUSE:\n  reason\n"))
      (let [result (atom nil)
            output (with-out-str (reset! result (sut/collect-file file)))
            directives (get-in @result [:vars 0 :pattern/directives])]
        (is (not (contains? directives :bits)))
        (is (not (contains? directives :wibble)))
        (is (str/includes? output "FLEXIARG DIRECTIVE UNKNOWN"))
        (is (str/includes? output "@wibble=1"))
        (is (not (str/includes? output "@bits=")))
        (is (not (str/includes? output "known-not-ingested"))))
      (finally (.delete file)))))

(deftest flexiarg-dispatch-emits-canonical-entities-and-relations-only
  (let [path "/home/joe/code/futon3/library/baldwin/two-claims-not-one.flexiarg"
        entities (atom [])
        relations (atom [])
        hyperedges (atom [])]
    (with-redefs [file-ingest/post-entities-batch!
                  (fn [payload]
                    (swap! entities into payload)
                    {:ok? true :count (count payload)
                     :entities (mapv #(assoc % :id (:name %)) payload)})
                  file-ingest/post-relations-batch!
                  (fn [payload]
                    (swap! relations into payload)
                    {:ok? true :count (count payload) :relations payload})
                  file-ingest/post-hyperedge!
                  (fn [& args]
                    (swap! hyperedges conj args)
                    {:ok? true})
                  file-ingest/post-hyperedge-doc!
                  (fn [& args]
                    (swap! hyperedges conj args)
                    {:ok? true})]
      (let [result (file-ingest/dispatch! {:path path
                                           :root "/home/joe/code/futon3"
                                           :label "futon3-d"})
            names (set (map :name @entities))
            pid "baldwin/two-claims-not-one"
            facets #{"conclusion" "context" "if" "however"
                     "then" "because" "next-steps"}
            clause-relations (filter #(str/starts-with? (:dst %) (str pid "/"))
                                     @relations)
            relation-types (set (map :type clause-relations))]
        (is (= :pattern (:status result)))
        (is (= facets (set (:facets result))))
        (is (= (conj (set (map #(str pid "/" %) facets)) pid) names))
        (is (= (set (map #(str ":pattern/has-" %) facets)) relation-types))
        (is (= 7 (count clause-relations)))
        (is (not (contains? names (str pid "/counterfactual"))))
        (is (empty? @hyperedges))))))

(deftest flexiarg-ingest-emits-semantic-relations-and-cross-list-property
  (let [entities (atom [])
        relations (atom [])]
    (with-redefs [sut/collect-file
                  (fn [_]
                    {:vars [{:pattern/id "demo/source"
                             :pattern/title "Source"
                             :pattern/cross-list ["CA" "FA"]
                             :pattern/why ["demo/general"]
                             :pattern/see-also ["demo/peer"]
                             :pattern/slots
                             [{:slot/name-key "conclusion" :slot/text "Claim"}]}]})
                  file-ingest/post-entities-batch!
                  (fn [payload]
                    (swap! entities into payload)
                    {:ok? true :count (count payload)
                     :entities (mapv #(assoc % :id (:id %)) payload)})
                  file-ingest/post-relations-batch!
                  (fn [payload]
                    (swap! relations into payload)
                    {:ok? true :count (count payload) :relations payload})]
      (let [result (file-ingest/ingest-flexiarg! {:path "unused"})
            pattern (first @entities)]
        (is (= ["CA" "FA"] (get-in pattern [:props "pattern/cross-list"])))
        (is (= #{[":pattern/has-conclusion" "demo/source/conclusion"]
                 [":pattern/has-semantic-why" "demo/general"]
                 [":pattern/has-semantic-see-also" "demo/peer"]}
               (set (map (juxt :type :dst) @relations))))
        (is (= 3 (:relations result)))))))

(defn- ingest-inline-pattern
  [pattern-id body]
  (let [file (io/file (System/getProperty "java.io.tmpdir")
                      (str "flexiarg-incomplete-" (java.util.UUID/randomUUID)
                           ".flexiarg"))
        entities (atom [])
        result (atom nil)]
    (try
      (spit file (str "@flexiarg " pattern-id "\n" body))
      (let [output
            (with-out-str
              (with-redefs [file-ingest/post-entities-batch!
                            (fn [payload]
                              (swap! entities into payload)
                              {:ok? true :count (count payload)
                               :entities (mapv #(assoc % :id (:id %)) payload)})
                            file-ingest/post-relations-batch!
                            (fn [payload]
                              {:ok? true :count (count payload) :relations payload})]
                (reset! result (file-ingest/ingest-flexiarg! {:path (.getPath file)}))))]
        {:pattern (first @entities) :entities @entities
         :output output :stats @result})
      (finally (.delete file)))))

(deftest flexiarg-ingest-admits-only-complete-patterns
  (let [complete-body (str "! conclusion:\n  A claim.\n"
                           "+ IF:\n  A condition.\n"
                           "+ HOWEVER:\n  A tension.\n"
                           "+ THEN:\n  An action.\n"
                           "+ BECAUSE:\n  A rationale.\n")
        complete (ingest-inline-pattern "demo/complete" complete-body)
        no-because (ingest-inline-pattern
                    "demo/no-because"
                    (str "! conclusion:\n  A claim.\n"
                         "+ IF:\n  A condition.\n"
                         "+ HOWEVER:\n  A tension.\n"
                         "+ THEN:\n  An action.\n"))
        lower-case (ingest-inline-pattern
                    "demo/lower-case"
                    (str "! conclusion:\n  A claim.\n"
                         "+ if:\n  A condition.\n"
                         "+ however:\n  A tension.\n"
                         "+ then:\n  An action.\n"
                         "+ because:\n  A rationale.\n"))
        blank-because (ingest-inline-pattern
                       "demo/blank-because"
                       (str "! conclusion:\n  A claim.\n"
                            "+ IF:\n  A condition.\n"
                            "+ HOWEVER:\n  A tension.\n"
                            "+ THEN:\n  An action.\n"
                            "+ BECAUSE:\n"))
        conclusion-only (ingest-inline-pattern
                         "demo/conclusion-only"
                         "! conclusion:\n  A claim.\n")]
    (testing "complete patterns are libraries without a redundant finding prop"
      (is (= "pattern/library" (get-in complete [:pattern :type])))
      (is (not (contains? (get-in complete [:pattern :props])
                          "pattern/missing-parts")))
      (is (= "unstated" (get-in complete [:pattern :props "pattern/style"])))
      (is (not (str/includes? (:output complete) "FLEXIARG PATTERN REFUSED"))))
    (testing "an absent BECAUSE refuses the pattern and all of its clauses"
      (is (empty? (:entities no-because)))
      (is (= 1 (count (re-seq #"FLEXIARG PATTERN REFUSED" (:output no-because)))))
      (is (str/includes? (:output no-because)
                         "FLEXIARG PATTERN REFUSED demo/no-because missing [\"because\"]")))
    (testing "required labels are case-insensitive"
      (is (= "pattern/library" (get-in lower-case [:pattern :type])))
      (is (not (str/includes? (:output lower-case) "FLEXIARG PATTERN REFUSED"))))
    (testing "a present header with a blank body is refused"
      (is (empty? (:entities blank-because)))
      (is (str/includes? (:output blank-because) "missing [\"because\"]")))
    (testing "all absent clauses are reported in canonical order"
      (is (empty? (:entities conclusion-only)))
      (is (str/includes? (:output conclusion-only)
                         "missing [\"if\" \"however\" \"then\" \"because\"]")))))

(defn- otherwise-complete-body
  [part text]
  (str "! conclusion:\n  A claim.\n"
       "+ IF:\n  " (if (= part :if) text "A real condition.") "\n"
       "+ HOWEVER:\n  " (if (= part :however) text "A real tension.") "\n"
       "+ THEN:\n  " (if (= part :then) text "A real action.") "\n"
       "+ BECAUSE:\n  A real rationale.\n"))

(deftest generated-placeholder-parts-are-missing-but-specifications-are-quiet
  (testing "the exact HOWEVER scaffold is missing across punctuation and wrapping"
    (doseq [[suffix text]
            [["period" (str "The structural tension above manifests in the following "
                            "concrete shapes (see substructure).")]
             ["no-period" (str "The structural tension above manifests in the following "
                               "concrete shapes (see substructure)")]
             ["wrapped" (str "The structural tension above manifests in the following\n  "
                             "concrete shapes (see substructure).")]]]
      (let [result (ingest-inline-pattern
                    (str "demo/placeholder-however-" suffix)
                    (otherwise-complete-body :however text))]
        (is (empty? (:entities result)))
        (is (= 1 (count (re-seq #"FLEXIARG PATTERN REFUSED" (:output result))))))))
  (testing "a real HOWEVER merely mentioning see substructure remains present"
    (let [result (ingest-inline-pattern
                  "demo/real-however"
                  (otherwise-complete-body
                   :however
                   "A real tension remains after review; see substructure for measured examples."))]
      (is (= "pattern/library" (get-in result [:pattern :type])))
      (is (not (str/includes? (:output result) "FLEXIARG PATTERN REFUSED")))))
  (testing "the generated THEN scaffold is deliberately not classified as missing"
    (let [result (ingest-inline-pattern
                  "demo/generated-then"
                  (otherwise-complete-body
                   :then
                   "Operate an explicit move on the named axis (see substructure below); …"))]
      (is (= "pattern/library" (get-in result [:pattern :type])))))
  (testing "the exact IF scaffold is missing"
    (let [result (ingest-inline-pattern
                  "demo/placeholder-if"
                  (otherwise-complete-body
                   :if
                   "The applicability scope of the pattern (see substructure)."))]
      (is (empty? (:entities result)))
      (is (str/includes? (:output result) "missing [\"if\"]"))))
  (testing "specifications are admitted under their own entity type without warnings"
    (let [result (ingest-inline-pattern
                  "demo/specification"
                  "@style specification\n")]
      (is (= "pattern/specification" (get-in result [:pattern :type])))
      (is (not (contains? (get-in result [:pattern :props])
                          "pattern/missing-parts")))
      (is (= "specification" (get-in result [:pattern :props "pattern/style"])))
      (is (not (str/includes? (:output result) "FLEXIARG PATTERN REFUSED")))))
  (testing "a set-level argument file is a document too, under its own type"
    (let [result (ingest-inline-pattern
                  "demo/ARGUMENT"
                  "@style argument\n")]
      (is (= "pattern/argument" (get-in result [:pattern :type])))
      (is (not (str/includes? (:output result) "FLEXIARG PATTERN REFUSED"))))))

(deftest multiarg-admits-complete-pattern-and-refuses-incomplete-sibling
  (let [result (ingest-inline-pattern
                "demo/kept"
                (str (otherwise-complete-body nil nil)
                     "\n@arg demo/refused\n"
                     "! conclusion:\n  Refused claim.\n"
                     "+ IF:\n  Condition.\n"
                     "+ HOWEVER:\n  Tension.\n"
                     "+ THEN:\n  Action.\n"))
        names (set (map :name (:entities result)))]
    (is (contains? names "demo/kept"))
    (is (not (contains? names "demo/refused")))
    (is (not-any? #(str/starts-with? % "demo/refused/") names))
    (is (str/includes? (:output result)
                       "FLEXIARG PATTERN REFUSED demo/refused missing [\"because\"]"))))

(deftest clojure-dispatch-keeps-code-ingest-path
  (let [calls (atom [])]
    (with-redefs [file-ingest/collect-repo (fn [_] {:root :context})
                  file-ingest/ingest-one-file!
                  (fn [args]
                    (swap! calls conj args)
                    {:vertices 1 :edges 0 :failed 0})
                  file-ingest/ingest-flexiarg!
                  (fn [_]
                    (throw (ex-info "flexiarg path must not handle Clojure" {})))]
      (let [path "/home/joe/code/futon3c/src/futon3c/watcher/projections/flexiarg.clj"
            result (file-ingest/dispatch! {:path path
                                           :root "/home/joe/code/futon3c"
                                           :label "futon3c-d"})]
        (is (= :ingested (:status result)))
        (is (= path (:path result)))
        (is (= 1 (count @calls)))))))

(deftest relation-batch-failure-is-not-silently-dropped
  (with-redefs [http/post
                (fn [& _]
                  {:status 400 :body "{\"error\":\"missing endpoint\"}"})]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"relation batch write failed"
         (file-ingest/post-relations-batch!
         [{:type ":pattern/has-if" :src "missing" :dst "also-missing"}])))))
