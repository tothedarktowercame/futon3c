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
    (is (= [{:item/id "M-direct"
             :result :direct
             :benefits ["B01"]
             :path/edges [{:via :builds :target "capability:B01"}]
             :source {:watermark 42}}
            {:item/id "M-through"
             :result :through-one-hop
             :benefits ["R-K7"]
             :path/edges [{:via :enlarges
                           :target "capability:K7"
                           :to "capability:R-K7"}]
             :source {:watermark 42}}]
           (:reached-items c)))
    (is (re-matches #"[0-9a-f]{64}" (:certificate/id c)))
    (is (= (:certificate/id c)
           (:certificate/id (invariant/certificate graph
                                                   ["M-negative" "M-through" "M-direct" "M-absent"]
                                                   {:watermark 42}))))))

(deftest reached-paths-are-deterministic-and-exclude-negative-enlarges
  (let [reordered (-> graph
                      (update :enlarges #(vec (reverse %)))
                      (update :builds #(vec (reverse %))))
        items ["M-through" "M-negative" "M-direct"]
        source {:relation/path "relation.json" :cascade/counts {:cascade/builds 3}}
        a (invariant/certificate graph items source)
        b (invariant/certificate reordered (reverse items) source)]
    (is (= (:reached-items a) (:reached-items b)))
    (is (= (:certificate/id a) (:certificate/id b)))
    (is (= ["M-direct" "M-through"] (mapv :item/id (:reached-items a))))
    (is (= :capability-without-population
           (get-in a [:counterexamples 0 :absence :reason])))
    (is (= ["G6"]
           (get-in a [:counterexamples 0 :absence :capabilities])))
    (is (not-any? #(= "capability:B01" (:to %))
                  (mapcat :path/edges (:reached-items a))))))

(deftest refuses-an-incomplete-domain-read
  (testing "the harness never receives a partial answer disguised as truth"
    (let [c (invariant/certificate {:status :incomplete :why [:missing-page]}
                                   ["M-direct"] {:watermark 42})]
      (is (= :refused (:invariant/status c)))
      (is (= :cascade-graph-unavailable (:invariant/reason c)))
      (is (nil? (:counts c)))
      (is (nil? (:reached-items c))))))

(deftest extracts-the-page-item-population
  (is (= ["M-a" "M-b"]
         (invariant/relation-item-ids
          {:edges [["item:M-b" "serves" "x"]
                   ["other" "serves" "x"]
                   ["item:M-a" "marked" "y"]
                   ["item:M-b" "builds" "z"]]}))))
