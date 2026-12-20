(ns futon3c.diagramprover.causal.wm-chart-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.diagramprover.causal.wm-chart :as sut]))

(deftest run-local-commit-pin
  (testing "recorded pin"
    (is (= "abc" (:futon2-commit (sut/pins {:registered-run/chronology
                                             {:source-revisions-before {"futon2" "abc"}}} nil)))))
  (testing "missing pin is not today's HEAD"
    (is (= sut/not-recorded (:futon2-commit (sut/pins {} nil))))))

(deftest later-predictions-are-not-scored
  (is (= {:status "no-prior-prediction"}
         (sut/prediction-score {:written "2026-12-20T17:40Z" :items [{:id "P1"}]}
                               "2026-12-20T05:00Z"))))

(deftest chart-count-matches-terminal-runs
  (is (= [{:run-id "r"}] (sut/assert-row-count! [{:run-id "r"}] ["r.edn"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"terminal-run count"
                        (sut/assert-row-count! [] ["r.edn"]))))

(deftest depth-stops-at-first-missing-main-chain-stage
  (let [chain [:started :wants-censused :selection-made :cascade-built]
        result (sut/main-chain-depth chain
                                     {:started true
                                      :wants-censused true
                                      :selection-made false
                                      :cascade-built true}
                                     #{})]
    (is (= {:stage "wants-censused" :index 1} (:depth result)))
    (is (= ["cascade-built"] (:out-of-order-present result)))))

(deftest unrecorded-stage-does-not-break-depth
  (let [chain [:started :wants-censused :selection-made :cascade-built
               :squares-answered :decisions-made]
        result (sut/main-chain-depth chain
                                     {:started true
                                      :selection-made true
                                      :cascade-built true
                                      :squares-answered true}
                                     #{:wants-censused})]
    (is (= {:stage "squares-answered" :index 4} (:depth result)))
    (is (= ["wants-censused"] (:record-gaps result)))
    (is (empty? (:out-of-order-present result)))))

(deftest early-stop-certificates-are-ineligible-except-r20
  (let [summary (sut/certificate-summary
                 {:apparatus-certificates {:certified? false :rows []}}
                 {:started true})]
    (is (= "eligible" (get-in summary ["r20-apparatus" :eligibility])))
    (is (= "refused" (get-in summary ["r20-apparatus" :produced])))
    (is (every? #(= "not-eligible" (:eligibility %))
                (vals (dissoc summary "r20-apparatus"))))))

(deftest r20-not-recorded-rows-are-a-refusal
  (let [summary (sut/certificate-summary
                 {:apparatus-certificates
                  {:certified? false
                   :rows [{:node :precision :verdict :not-recorded
                           :missing [:prior] :reason :missing-input}]}}
                 {:started true})]
    (is (= "refused" (get-in summary ["r20-apparatus" :produced])))
    (is (= [{:node :precision :missing [:prior] :reason :missing-input}]
           (get-in summary ["r20-apparatus" :refusal-detail])))))

(deftest canonical-lean-receipt-records-execution
  (let [summary (sut/certificate-summary
                 {:certificates
                  {:construction-runtime
                   {:kind :lean-checked :status :present
                    :artifact {:path "/runs/r/generated.lean"}
                    :checker {:exit-status 0}}}}
                 {:started true :implementation-commit true})]
    (is (true? (get-in summary ["construction-runtime" :lean-executed])))
    (is (= "passed" (get-in summary ["construction-runtime" :lean-result])))
    (is (= "/runs/r/generated.lean"
           (get-in summary ["construction-runtime" :evidence-path])))))
