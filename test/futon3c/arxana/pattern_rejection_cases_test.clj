(ns futon3c.arxana.pattern-rejection-cases-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.pattern-rejection-cases :as sut]
            [futon3c.xiang.turn-store :as turn-store]))

(def rejected-row
  {:id "turn-a"
   :record {:created_at "2026-01-02T03:04:05Z"
            :source_text "repair the printer"
            :pattern_use {:pattern "p/a" :outcome "rejected"
                          :text "scope mismatch"}
            :pattern_choice {:source "line" :choice "pattern" :pattern "p/a"
                             :text "best title" :candidate_ids ["p/a" "p/b"]}
            :pattern_feedback {:written "feedback-a"}
            :proposed_patterns
            [{:shown_source "embedding"
              :shown_text {:pattern "p/a" :sha256 "digest-a"}
              :ranked [{:id "p/a" :rank 1 :score 0.8 :source "embedding"}
                       {:id "p/b" :rank 2 :quote "printer" :source "previous"}]}]}})

(deftest rejected-case-retains-query-candidates-and-missing-score
  (let [case (sut/case-for rejected-row)]
    (is (= "feedback-a" (:case-id case)))
    (is (= "repair the printer" (:query case)))
    (is (= "digest-a" (:pattern-digest case)))
    (is (= "best title" (:choice-reason case)))
    (is (= ["p/a" "p/b"] (:choice-candidate-ids case)))
    (is (= 2 (:candidate-count case)))
    (is (= 1 (:scored-candidate-count case)))
    (is (= "partial" (:score-coverage case)))
    (is (nil? (get-in case [:candidates 1 :score])))
    (is (= "unreviewed" (:diagnosis case)))))

(deftest text-rejection-and-reviewed-diagnosis-stay-distinct
  (let [row (-> rejected-row
                (assoc-in [:record :pattern_use :rejection_kind] "text")
                (assoc-in [:record :pattern_case_diagnosis] "text-defect"))
        case (sut/case-for row)]
    (is (= "rejected-text" (:outcome case)))
    (is (= "text-defect" (:diagnosis case)))))

(deftest projection-excludes-unpublished-and-non-rejected-turns
  (let [unpublished (update rejected-row :record dissoc :pattern_feedback)
        applied (assoc-in rejected-row [:record :pattern_use :outcome] "applied")]
    (with-redefs [turn-store/list-records (fn [& _] [rejected-row unpublished applied])]
      (let [result (sut/projection :store)]
        (is (= 1 (:case-count result)))
        (is (= {"unreviewed" 1} (:diagnoses result)))))))
