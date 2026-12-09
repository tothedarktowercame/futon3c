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

(deftest the-reduced-structural-model
  (let [r (c/reduced-view)
        fit (:fit r)
        agree (into {} (map (juxt :variable :agree)) (:variables fit))]
    (testing "the equations match the diagram's parents (the engine validates this) and name 7 assumptions"
      (is (= 7 (count (:exogenous r))))
      (is (= 12 (count (:equations r)))))
    (testing "the equations marked exact reproduce the run every time; the others are counted"
      (is (= 512 (agree "built") (agree "moves")))
      (is (= 480 (agree "pays")))
      (is (= 488 (agree "survives")))
      (is (= 474 (:ending-agree fit)))
      (is (= 512 (reduce + (flatten (:table fit))))))
    (testing "every disagreement is the reduced model expecting more than the run gave"
      (let [t (:table fit)]
        (is (zero? (+ (get-in t [0 1]) (get-in t [0 2]) (get-in t [1 0]) (get-in t [1 2]))))))
    (testing "counterfactuals: a determined answer, a refusal, and an intervention on a stage"
      (let [[q1 q2 q3 _ q5 q6] (:queries r)]
        (is (= "it depends on what was not observed" (-> q1 :reduced :answer)))
        (is (= "yes" (-> q2 :reduced :answer)))
        (is (= "no" (-> q3 :reduced :answer)))
        (is (zero? (-> q3 :full :yes)) "the full model agrees: none of the 48 consistent runs lasts")
        (is (= "yes" (-> q5 :reduced :answer)))
        (is (nil? (:full q5)) "the run cannot be given a grant; only the structural model can answer")
        (is (= "it depends on what was not observed" (-> q6 :reduced :answer)))))
    (testing "the bad case: a wrong equation shows in the fit"
      (with-redefs [c/reduced-equations (mapv (fn [[v e w x]] [v (if (= v :built) "start_cash and low_wage" e) w x])
                                              c/reduced-equations)]
        (is (< (-> (c/reduced-fit) :variables first :agree) 512))))
    (testing "necessity and sufficiency are probabilities, and the left-out assumptions score nothing in the reduced model"
      (let [by (into {} (map (juxt :id identity)) (:necessity r))]
        (is (every? #(<= 0.0 (or (-> % :full :necessary) 0.0) 1.0) (:necessity r)))
        (is (zero? (-> (by "shared_platform") :reduced :necessary)))
        (is (pos? (-> (by "provider_term") :full :necessary)))))))
