(ns futon3c.cascade.mission-benefit-invariant-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.cascade.mission-benefit-invariant :as invariant]))

(def graph
  {:status :ok
   :targets #{"B01" "R-K7"}
   :enlarges [{:from "K7" :to "R-K7" :sign :plus}
              {:from "G6" :to "B01" :sign :minus}]
   :builds [{:item "M-direct" :capability "B01"}
            {:item "M-through" :capability "K7"}
            {:item "M-negative" :capability "G6"}]})

(deftest produces-a-partitioned-content-addressed-certificate
  (let [c (invariant/certificate graph
                                 ["M-direct" "M-through" "M-negative" "M-absent"]
                                 {:watermark 42})]
    (is (= :partial (:invariant/status c)))
    (is (= {:total 4 :direct 1 :through-one-hop 1 :reached 2 :unreached 2}
           (:counts c)))
    (is (= ["M-absent" "M-negative"]
           (mapv :item/id (:counterexamples c))))
    (is (re-matches #"[0-9a-f]{64}" (:certificate/id c)))
    (is (= (:certificate/id c)
           (:certificate/id (invariant/certificate graph
                                                   ["M-negative" "M-through" "M-direct" "M-absent"]
                                                   {:watermark 42}))))))

(deftest refuses-an-incomplete-domain-read
  (testing "the harness never receives a partial answer disguised as truth"
    (let [c (invariant/certificate {:status :incomplete :why [:missing-page]}
                                   ["M-direct"] {:watermark 42})]
      (is (= :refused (:invariant/status c)))
      (is (= :cascade-graph-unavailable (:invariant/reason c)))
      (is (nil? (:counts c))))))

(deftest extracts-the-page-item-population
  (is (= ["M-a" "M-b"]
         (invariant/relation-item-ids
          {:edges [["item:M-b" "serves" "x"]
                   ["other" "serves" "x"]
                   ["item:M-a" "marked" "y"]
                   ["item:M-b" "builds" "z"]]}))))
