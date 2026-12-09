(ns futon3c.bizmodel.causal-test
  "The causal diagram of the federation model holds against the model's own
  runs, and the test of it can fail."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.causal :as c]))

(deftest the-diagram-holds-against-every-combination
  (let [b (c/board)
        n (count c/assumptions)]
    (is (= (bit-shift-left 1 n) (count (:worlds b))))
    (is (every? :holds (:checks b)) (pr-str (remove :holds (:checks b))))
    (testing "claims of no effect are among the checks, each over half the runs"
      (let [none (filter #(re-find #"no effect" (:claim %)) (:checks b))]
        (is (<= 10 (count none)))
        (is (every? #(and (zero? (:changed %)) (= (/ (count (:worlds b)) 2) (:of %))) none))
        (is (some #(= ["provider_term" "moves"] [(:from %) (:to %)]) none)
            "once its arrow is removed, the engine derives that the term cannot affect who moves first")))
    (testing "every effect row covers all the pairs"
      (is (every? #(= (/ (count (:worlds b)) 2) (:pairs %)) (:effects b)))
      (is (every? #(= (:pairs %) (reduce + (vals (:bins-at-first %)))) (:effects b))))))

(deftest the-test-can-fail
  (testing "an arrow the model does not have: its test finds no combination where it acts"
    (doseq [[f t why] c/removed]
      (let [row (first (filter #(and (= (name f) (:from %)) (= (name t) (:to %)))
                               (c/check-diagram (conj c/arrows [f t why]))))]
        (is (= "an arrow" (:claim row)))
        (is (false? (:holds row))))))
  (testing "an arrow the model does have, left out: the engine now claims no effect, and runs contradict it"
    (let [without (vec (remove #(= [:wage :built] (take 2 %)) c/arrows))
          row (first (filter #(= ["wage" "built"] [(:from %) (:to %)]) (c/check-diagram without)))]
      (is (re-find #"no effect" (:claim row)))
      (is (false? (:holds row)))
      (is (= 128 (:changed row))))))
