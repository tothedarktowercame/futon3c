(ns futon3c.arxana.pattern-performance-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.queries :as queries]
            [futon3c.arxana.pattern-performance :as sut]))

(defn feedback [id revision pattern outcome & {:keys [kind score at]}]
  {:id id :type-revision [:pattern/feedback revision]
   :endpoints [{:role :focus :target {:clusion/id (str "focus-" id)}}
               {:role :turn :target {:ref/id (str "turn-" id)}}
               {:role :pattern :target {:ref/id (str "pattern-" pattern)}}]
   :asserted-content (cond-> {:outcome outcome :rejection-kind kind :text id
                              :shown-source "test"}
                       (= revision 2) (assoc :pattern-id pattern :shown-rank 1
                                             :shown-score score :at at))})

(deftest aggregate-separates-selection-and-text-rejections
  (let [records [(feedback "a" 2 "p/a" "rejected" :score 0.8 :at "2026-01-03T00:00:00Z")
                 (feedback "b" 2 "p/a" "rejected" :kind "text" :score 0.6)
                 (feedback "c" 2 "p/a" "adapted")
                 (feedback "d" 1 "p/b" "applied")]
        refs {"pattern-p/b" {:id "pattern-p/b" :store/id "p/b"}}
        result (sut/aggregate records refs)
        [a b] (:patterns result)]
    (is (= "p/a" (:id a)))
    (is (= {:ruled 3 :adapted 1 :rejected 1 :rejected-text 1
            :unknown-score 1}
           (select-keys a [:ruled :adapted :rejected :rejected-text :unknown-score])))
    (is (= 0.4 (:mismatch a)))
    (is (= 0.7 (:avg-score a)))
    (is (= "p/b" (:id b)))
    (is (= 1 (:unknown-score b)))
    (is (nil? (:avg-score b)))
    (is (= 0 (:unresolved-count result)))))

(deftest unresolved-legacy-reference-is-reported-not-guessed
  (let [result (sut/aggregate [(feedback "old" 1 "gone" "rejected")] {})]
    (is (= 1 (:feedback-count result)))
    (is (= 1 (:unresolved-count result)))
    (is (empty? (:patterns result)))))

(deftest none-is-tabulated-as-a-slate-verdict-not-three-rejections
  (let [base (sut/aggregate [(feedback "a" 2 "p/a" "applied")] {})
        slate {:turn-id "turn-none" :at "now" :query "operator focus"
               :reason "none addresses this" :shown-source "embedding"
               :candidates [{:pattern-id "p/a" :sha256 "a"}
                            {:pattern-id "p/b" :sha256 "b"}]}
        result (sut/add-none-slates base [slate])
        patterns (into {} (map (juxt :id identity)) (:patterns result))]
    (is (= 1 (:none-count result)))
    (is (= 1 (get-in patterns ["p/a" :slate-none])))
    (is (= 1 (get-in patterns ["p/b" :slate-none])))
    (is (= 0 (get-in patterns ["p/a" :rejected])))
    (is (= 0 (get-in patterns ["p/b" :rejected])))
    (is (= "none addresses this"
           (get-in patterns ["p/b" :none-slates 0 :reason])))))

(deftest none-slate-retains-candidate-revisions-and-query
  (let [slate (sut/none-slate
               {:id "turn-n"
                :record {:source_text "find a fitting pattern"
                         :pattern_choice {:source "line" :choice "none"
                                          :text "off topic" :at "now"
                                          :candidate_ids ["p/a"]}
                         :proposed_patterns
                         [{:shown_source "embedding"
                           :shown_candidates [{:pattern "p/a" :path "p/a.flexiarg"
                                               :sha256 "digest-a"}]}]}})]
    (is (= "find a fitting pattern" (:query slate)))
    (is (= "off topic" (:reason slate)))
    (is (= "digest-a" (get-in slate [:candidates 0 :sha256])))))

(deftest read-performance-pages-at-one-fixed-millisecond-cut
  (let [cuts (atom [])
        old (feedback "old" 1 "p/old" "applied")]
    (with-redefs [queries/records-by-type
                  (fn [_ {:keys [type-revision valid-time after]}]
                    (swap! cuts conj valid-time)
                    (is (re-matches #"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.\d{3}Z"
                                    valid-time))
                    (cond
                      (= type-revision [:pattern/feedback 2])
                      {:status :ok :records [] :truncated? false}
                      (nil? after)
                      {:status :ok :records [old] :truncated? true :next-after "old"}
                      :else {:status :ok :records [] :truncated? false}))
                  queries/records-by-ids
                  (fn [_ {:keys [valid-time]}]
                    (swap! cuts conj valid-time)
                    {:status :ok
                     :results [{:status :ok
                                :record {:id "pattern-p/old" :store/id "p/old"}}]})]
      (let [result (sut/read-performance :store)]
        (is (= ["p/old"] (mapv :id (:patterns result))))
        (is (= 1 (count (set @cuts))))))))
