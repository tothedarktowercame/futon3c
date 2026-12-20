(ns futon3c.agency.pattern-board-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.agency.pattern-board :as board]))

(defn- turn [id session outcome]
  {:id id :record {:origin "operator" :session_id session :source_text "yes"
                   :lu_ranked {:source "m40" :candidate_ids ["p/a"]
                               :ranked [{:id "p/a" :score 0.4}]}
                   :proposed_patterns [{:patterns ["~p/a"] :shown_source "驴"
                                        :shown_text {:pattern "p/a" :sha256 "sha"}
                                        :shown_candidates [{:pattern "p/a" :sha256 "sha"}]}]
                   :pattern_use {:source "line" :pattern "p/a" :outcome outcome}}})

(deftest turn-use-board-is-explicitly-interim-and-operator-only
  (let [result (board/board {:basis :turn-use
                             :records [(turn "t1" "s1" "applied")
                                       (turn "t2" "s2" "adapted")
                                       {:id "bell" :record {:origin "agent"}}]})
        row (first (:rows result))]
    (is (= :turn-use (:basis result)))
    (is (= {:shown 2 :applied 1 :adapted 1 :distinct-sessions 2}
           (select-keys row [:shown :applied :adapted :distinct-sessions])))
    (is (nil? (:per-focus row)))
    (is (= #{:applied :adapted} (set (map :outcome (:offers result)))))))

(deftest feedback-source-retains-real-focus-counts
  (let [result (board/board
                {:basis :feedback
                 :records [{:id "f1" :session-id "s1" :focus-id "focus-a"
                            :asserted-content {:pattern-id "p/a" :outcome "rejected"
                                               :candidate-ids ["p/a"]}}
                           {:id "f2" :session-id "s2" :focus-id "focus-b"
                            :asserted-content {:pattern-id "p/a" :outcome "rejected"
                                               :rejection-kind "text"
                                               :candidate-ids ["p/a"]}}]})
        row (first (:rows result))]
    (is (= 1 (:rejected-scope row)))
    (is (= 1 (:rejected-text row)))
    (is (= {"focus-a" 1 "focus-b" 1} (:per-focus row)))))
