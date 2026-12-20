(ns futon3c.diagramprover.causal.health-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.diagramprover.causal.health :as sut]))

(def model {:arrows [{:from "a" :to "b"} {:from "b" :to "c"}]})
(defn result [locs & [window]]
  (sut/evaluate model locs (merge {:unit :day} window)))

(deftest silent-first-complete-not-partial
  (let [r (result [{:from :a :to :b :kind :field :buckets
                    [{:bucket "d1" :eligible 4 :present 4 :complete? true}
                     {:bucket "d2" :eligible 3 :present 0 :complete? true}
                     {:bucket "d3" :eligible 5 :present 0 :complete? false}]}])]
    (is (= ["d2"] (mapv :bucket (filter #(= :silent (:kind %)) (:flags r)))))))

(deftest blind-code-and-incomplete-never-silent
  (let [r (result [{:from :a :to :b :kind :code-only}
                   {:from :b :to :c :kind :incomplete-read :reason :cursor}])]
    (is (empty? (filter #(= :silent (:kind %)) (:flags r))))
    (is (= #{:code-only :could-not-determine} (set (map :state (:arrows r)))))
    (is (= :blind (:state (first (:arrows (result [{:from :a :to :b :kind :no-record}]))))))))

(deftest divergence-uses-keys-not-equal-totals
  (let [r (result [{:from :a :to :b :kind :field :keyed? true :buckets
                    [{:bucket "d" :eligible 2 :present 2 :complete? true
                      :eligible-keys [1 2] :present-keys [2 3]}]}])]
    (is (= 2 (:unmatched-count (first (filter #(= :diverged (:kind %)) (:flags r))))))))

(deftest dropped-ratio-not-small-wobble
  (let [b (fn [d e p] {:bucket d :eligible e :present p :complete? true})
        r (result [{:from :a :to :b :kind :field :buckets
                    [(b 1 100 100) (b 2 100 98) (b 3 100 99) (b 4 100 70)]}])
        small (result [{:from :a :to :b :kind :field :buckets
                        [(b 1 4 4) (b 2 5 5) (b 3 4 4) (b 4 5 2)]}])]
    (is (= [4] (mapv :bucket (filter #(= :dropped (:kind %)) (:flags r)))))
    (is (empty? (filter #(= :dropped (:kind %)) (:flags small))))))

(deftest wm-runs-are-buckets
  (let [r (result [{:from :a :to :b :kind :field :buckets
                    [{:bucket "run-1" :eligible 1 :present 1 :complete? true}
                     {:bucket "run-2" :eligible 1 :present 0 :complete? true}]}]
                  {:unit :wm-run})]
    (is (= :wm-run (:unit r)))
    (is (= "run-2" (:bucket (first (filter #(= :silent (:kind %)) (:flags r))))))))

(deftest last-arrow-present
  (is (= "b__c" (sut/last-present ["a__b" "b__c"] {"a__b" :present "b__c" :present}))))

(deftest zero-eligible-is-not-evaluated
  (let [a (first (:arrows (result [{:from :a :to :b :kind :field :buckets
                                    [{:bucket "d" :eligible 0 :present 0 :complete? true}]}])))]
    (is (= :not-evaluated (:state a)))
    (is (not= :carrying (:state a)))))

(deftest stopped-run-does-not-condemn-downstream-arrow
  (let [a (first (:arrows
                  (result [{:from :a :to :b :kind :field :buckets
                            [{:bucket "stopped" :eligible 0 :present 0 :complete? true}
                             {:bucket "reached" :eligible 1 :present 1 :complete? true}]}]
                          {:unit :wm-run})))]
    (is (= :carrying (:state a)))
    (is (empty? (filter #(= :silent (:kind %)) (:flags a))))))

(deftest partial-rate-and-row-accounting
  (let [a (first (:arrows
                  (result [{:from :a :to :b :kind :field :buckets
                            [{:bucket "d" :eligible 10 :present 6 :absent 3 :unknown 1
                              :complete? true}]}])))]
    (is (= :partial (:state a)))
    (is (= 0.6 (:rate a)))
    (is (= (:eligible (:totals a))
           (+ (:present (:totals a)) (:absent (:totals a))
              (:could-not-determine (:totals a)))))))
