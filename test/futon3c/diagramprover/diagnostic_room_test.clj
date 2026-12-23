(ns futon3c.diagramprover.diagnostic-room-test
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.diagramprover.diagnostic-room :as room])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private baseline "../futon2/holes/types/wm/diagnostics/512e33df")
(def ^:private model-path "holes/excursions/causal/aligned/wm-layered-v1.json")
(def ^:private parent-id "a4-source-in-publication")
(def ^:private child-id "a5-click-conforms")
(def ^:private parent-evidence "node_a4_2d_source_2d_in_2d_publication.evidence")
(def ^:private child-binding
  "evidence_a5_2d_click_2d_conforms : Value_a5_2d_click_2d_conforms = ")

(defn- authorities []
  {:records (edn/read-string (slurp (str baseline ".records.edn")))
   :index (edn/read-string (slurp (str baseline ".index.edn")))
   :room (slurp (str baseline ".hz"))
   :model (json/parse-string (slurp model-path) true)})

(defn- refused [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo ex (ex-data ex))))

(deftest historical-projection-matches-the-committed-room
  (let [{:keys [records model room index]} (authorities)
        p (room/project records model)]
    (is (= {:room room :index index} p))
    (is (= p (room/project (vec (reverse records)) model)))
    (is (= {:records records} (room/reread records model p)))
    (is (= 2 (count (filter :hole (vals index)))))
    (is (= [parent-id] (get-in index [child-id :parents])))
    (is (= ["a4-publication-named" "a4-selected-source"] (get-in index [parent-id :omitted-parents])))
    (is (= "arrow_a5_2d_click_2d_conforms/evidence_a5_2d_click_2d_conforms"
           (get-in index [child-id :hole])))
    (is (str/includes? room "id=\"a4-source-in-publication\""))
    (is (str/includes? room "reason=\":old-publication-form-no-live-field-verdict\""))))

(deftest retained-evidence-is-a-value-not-a-hole
  ;; PREPARED rational observation exercises exact rendering; not a WM finding.
  (let [{:keys [records model]} (authorities)
        r (-> (first records)
              (dissoc :baseline/variable)
              (assoc :observed {:status :known :type :rational :value 1/3
                                :index [0] :units :mass :locator [:trial/data 0]}))
        {:keys [room index]} (room/project [r] model)]
    ;; Unique Lean anchor resolves the model id without a supplied variable id.
    (is (contains? index parent-id))
    (is (nil? (get-in index [parent-id :hole])))
    (is (str/includes? room "RationalValue(\"1\", \"3\")"))
    (is (str/includes? room "locator=\"[:trial/data 0]\""))
    (is (not (str/includes? room " = ¿")))))

(deftest rejects-invalid-records-index-and-causal-mismatches
  (let [{:keys [records model room index]} (authorities)
        p {:room room :index index}]
    (testing "DP validator refusal is carried through the projection"
      (is (= {:reason :invalid-record :record-position 0
              :refusals [{:field :comparator :reason :missing}]}
             (refused #(room/project (update records 0 dissoc :comparator) model)))))
    (testing "a stale source hash and a changed index hash are both refused"
      (is (= {:reason :record-sha256-mismatch :id parent-id}
             (refused #(room/reread (assoc-in records [0 :observed :reason] :different-reason) model p))))
      (is (= {:reason :record-sha256-mismatch :id child-id}
             (refused #(room/reread records model (assoc-in p [:index child-id :record-sha256] (apply str (repeat 64 "0"))))))))
    (is (= {:reason :causal-unit-mismatch :from parent-id :to child-id}
           (refused #(room/project (assoc-in records [0 :runs 0 :run-id] "unrelated-run") model))))
    (is (= :duplicate-variable (:reason (refused #(room/project (conj records (first records)) model)))))
    (is (= :variable-element-mismatch
           (:reason (refused #(room/project [(assoc (first records) :baseline/variable child-id)] model)))))))

(defn- hazel-command [dir & args]
  (let [engine (io/file (System/getProperty "user.home") "hazel" "hazel")]
    (apply shell/sh "env" "-u" "HAZEL_CLI_JS_TARGET" (str engine) "--built" (concat args [:dir dir]))))

(deftest ^:slow pinned-hazel-analysis-and-unbacked-fill
  ;; Real CLI (multiple processes); opt in with :test:test-all and -i :slow.
  (let [{:keys [records model room index]} (authorities)
        dir (.toFile (Files/createTempDirectory "dp-hazel-" (make-array FileAttribute 0)))
        hazel-repo (io/file (System/getProperty "user.home") "hazel")
        pin (shell/sh "git" "-C" (str hazel-repo) "rev-parse" "HEAD")
        bad (str/replace room (str "(" parent-evidence ")") "(true)")
        filled (str/replace room (str child-binding "¿")
                            (str child-binding "At_a5_2d_click_2d_conforms(BooleanValue(true))"))]
    (try
      (is (= 0 (:exit pin)) (:err pin))
      (is (= "cb12644c389fce22569473e1c34a1191f58febe2" (str/trim (:out pin))))
      (is (not= room bad))
      (is (not= room filled))
      (doseq [[path contents] [["baseline.hz" room] ["wrong-type.hz" bad] ["unsupported-fill.hz" filled]
                               ["observe.ndjson" "{\"op\":\"observe\"}\n"]]]
        (spit (io/file dir path) contents))
      (let [ok (hazel-command dir "analyze" "baseline.hz")
            wrong (hazel-command dir "analyze" "wrong-type.hz")
            fill (hazel-command dir "analyze" "unsupported-fill.hz")
            observed (hazel-command dir "headless-session" "baseline.hz" "observe.ndjson")
            json-start (str/index-of (:out observed) "{\"status\":\"observed\"")
            snapshot (when json-start (json/parse-string (subs (:out observed) json-start) true))
            missing-count (count (filter #(= :not-retained (get-in % [:observed :status])) records))]
        (is (= 0 (:exit ok)) (:err ok))
        (is (not (zero? (:exit wrong))))
        (is (str/includes? (:err wrong) "Expecting type Value_a4_2d_source_2d_in_2d_publication but got inconsistent type Bool") (:err wrong))
        (is (= 0 (:exit observed)) (:err observed))
        (is (= missing-count (count (:holes snapshot))))
        (is (= (set (keep :hole (vals index))) (set (:open snapshot))))
        (is (= 0 (:exit fill)) (:err fill))
        (is (= {:reason :room-not-backed-by-source-records}
               (refused #(room/reread records model {:room filled :index index})))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))
