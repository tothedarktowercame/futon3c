(ns futon3c.diagramprover.causal.wm-layered-old-run-adapter-test
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon3c.diagramprover.causal.layered-health :as health]))

(load-file "scripts/wm_layered_old_run_adapter.clj")

(def adapter (the-ns 'scripts.wm-layered-old-run-adapter))
(def materialize (ns-resolve adapter 'materialize))
(def read-record (ns-resolve adapter 'read-record))
(def sha256 (ns-resolve adapter 'sha256))

(def record-path
  "/home/joe/code/futon2/data/wm-runs/tick-run-record-2026-12-20-512e33df-47d1-45a3-87d5-9a87e555fa7a.edn")
(def record-sha "b73d7a798aa6a5a8a4d5947dbc51c125820947d8e811976750e3c6af15701ac8")
(def model-path "holes/excursions/causal/aligned/wm-layered-v1.json")
(def locator-path "holes/excursions/causal/aligned/wm-layered-v1.locators.edn")

(def model (json/parse-string (slurp model-path) true))
(def locators (edn/read-string (slurp locator-path)))
(def record (delay (read-record record-path record-sha)))
(def unit (delay (materialize model @record record-path record-sha)))

(deftest pinned-real-record-materializes-and-evaluates
  (let [report (health/evaluate {:model model :locators locators :units [@unit]})
        levels (get-in report [:units 0 :levels-report])]
    (is (= {:ROOT [0 1] :A0 [0 21] :A1 [0 3] :A2 [0 4]
            :A3 [0 5] :A4 [3 5] :A5 [0 24]}
           (into {} (map (fn [[level row]] [level [(:known row) (:not-retained row)]]) levels))))
    (is (every? keyword?
                (for [cell (vals (get-in report [:units 0 :cells]))
                      :when (= :not-retained (:status cell))]
                  (:reason cell))))
    (is (= 66 (count (get-in report [:units 0 :cells]))))
    (is (= #{"a4-publication-named" "a4-selected-source" "a4-live-content-hash"}
           (set (for [[id cell] (get-in report [:units 0 :cells])
                      :when (= :known (:status cell))]
                  id))))
    (is (= 256 (get-in @unit [:unmapped-retained :old-field-partition :admitted :count])))
    (is (= 140 (get-in @unit [:unmapped-retained :old-field-partition :excluded :count])))
    (is (= "1f53631993364daa080dee8df3966d0cf7c08f07"
           (get-in @unit [:unmapped-retained :grounded-commit :value])))
    (is (= "wm-author"
           (get-in @unit [:unmapped-retained :participant-identities :author :value])))
    (is (= "wm-reviewer"
           (get-in @unit [:unmapped-retained :participant-identities :judge :value])))))

(deftest removing-a-retained-key-does-not-preserve-its-value
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "dps6-record" (make-array java.nio.file.attribute.FileAttribute 0)))
        copy (io/file dir "record.edn")
        changed (update-in @record [:outer/selection :selected-source] dissoc :sha256)]
    (try
      (spit copy (pr-str changed))
      (let [copy-sha (sha256 copy)
            changed-unit (materialize model (read-record (.getPath copy) copy-sha)
                                      (.getPath copy) copy-sha)]
        (is (= {:status :not-retained :reason :selected-live-content-hash-absent}
               (get-in changed-unit [:values "a4-live-content-hash"])))
        (is (not= (get-in @unit [:values "a4-live-content-hash" :value])
                  (get-in changed-unit [:values "a4-live-content-hash" :value]))))
      (finally
        (io/delete-file copy true)
        (io/delete-file dir true)))))

(deftest wrong-record-sha-is-refused
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"run record sha256 does not match"
                        (read-record record-path (apply str (repeat 64 "0"))))))

(deftest old-action-and-outcome-are-not-lifecycle-constructors
  (testing "old literals remain visible as unmapped retained facts"
    (is (= :want-cascade (get-in @unit [:unmapped-retained :old-action :value])))
    (is (= :grounded-progress (get-in @unit [:unmapped-retained :old-outcome :value]))))
  (testing "aligned lifecycle cells remain typed missing"
    (is (= :old-constructor-no-lifecycle-mapping
           (get-in @unit [:values "a5-action-selected" :reason])))
    (is (= :old-constructor-no-lifecycle-mapping
           (get-in @unit [:values "a5-outcome" :reason])))))

(deftest a-job-without-a-token-count-is-not-zero-tokens
  ;; claude-72 review: run 6bba2043 retains jobs with no :total-tokens; the
  ;; adapter threw an NPE. A missing count makes the role total unknown.
  (let [summary (ns-resolve adapter 'role-token-summary)
        rec {:registered-run/model-usage
             {:jobs [{:role {:agent "wm-author"} :job-id "j1" :total-tokens 10}
                     {:role {:agent "wm-author"} :job-id "j2"}
                     {:role {:agent "wm-reviewer"} :job-id "j3" :total-tokens 5}]}}
        roles (summary rec)]
    (is (= :not-retained (get-in roles ["wm-author" :tokens-status])))
    (is (= ["j2"] (get-in roles ["wm-author" :jobs-without-tokens])))
    (is (not (contains? (get roles "wm-author") :tokens)))
    (is (= 5 (get-in roles ["wm-reviewer" :tokens])))))
