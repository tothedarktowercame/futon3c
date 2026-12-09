(ns futon3c.bizmodel.graph-test
  "Models as typed graphs: gluing graphs gives the wiring that composing
  models gives, and the reusable shapes tell organisations apart."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.graph :as g]
            [futon3c.bizmodel.orgs :as orgs]
            [futon3c.bizmodel.tc :as tc]))

(defn- close? [x y] (< (Math/abs (- (double x) (double y))) 1e-6))

(deftest gluing-graphs-is-composing-models
  (doseq [parts [[(fed/customer "school") (fed/incumbent "school")]
                 [(fed/customer "school") (fed/coop "school") (fed/platform ["school"])]
                 [(fed/customer "school") (fed/coop "school") (fed/platform ["school" "registry"])
                  (fed/customer "registry") (fed/coop "registry")]
                 [(fed/coop "kitchen") (fed/platform ["fruit stall"])]
                 [(tc/data-collective) (tc/data-lessee)]]]
    (let [composed (g/wiring (g/typed-graph (apply bm/compose "x" parts)))
          glued (g/wiring (apply g/glue "x" (map g/typed-graph parts)))]
      (is (= composed glued))
      (is (seq (:gives composed)))))
  (testing "a platform too small for the co-op leaves the same requests open either way"
    (let [parts [(fed/coop "kitchen") (fed/platform ["fruit stall"])]]
      (is (seq (:open (g/wiring (apply g/glue "x" (map g/typed-graph parts))))))))
  (testing "the bad case: a graph with one request dropped does not match"
    (let [parts [(fed/customer "school") (fed/coop "school") (fed/platform ["school"])]
          graphs (map g/typed-graph parts)
          cut (update-in (vec graphs) [0 :boundary :requests] #(vec (rest %)))]
      (is (not= (g/wiring (g/typed-graph (apply bm/compose "x" parts)))
                (g/wiring (apply g/glue "x" cut)))))))

(deftest node-and-wire-types
  (let [gr (g/typed-graph (bm/compose "x" (fed/coop "school") (fed/platform ["school"])))
        node (fn [id] (first (filter #(= id (:id %)) (:nodes gr))))]
    (is (= #{:agent :process :resource} (set (map :type (:nodes gr)))))
    (is (= #{:performs :input :output :commitment :rule} (set (map :type (:wires gr)))))
    (is (= :capability (:kind (node "capability: payments"))))
    (is (:copyable? (node "capability: payments")) "a capability is used, not used up")
    (is (not (:copyable? (node "operating hours"))) "an hour of work is used up")
    (is (= :work (:kind (node "operating hours"))))))

(deftest shapes-tell-organisations-apart
  (let [by (into {} (map (juxt :organisation identity)) (orgs/compare-orgs))
        vendor (by "suite vendors, one per kind")
        coops (by "worker co-ops, each on its own")
        fedn (by "Triangle Cubed's federation")
        levy (by "Triangle Cubed's federation, with a levy")
        acc (by "an accelerator and its startup")]
    (testing "who takes the residual"
      (is (= [0 3] ((juxt :residual-for-work :residual-for-capital) vendor)))
      (is (= [3 0] ((juxt :residual-for-work :residual-for-capital) coops)))
      (is (= [1 0] ((juxt :residual-for-work :residual-for-capital) fedn)))
      (is (= [1 1] ((juxt :residual-for-work :residual-for-capital) acc))))
    (testing "what a customer can take away"
      (is (= 9 (:lock-in vendor)))
      (is (close? 25.5 (:lock-in-months vendor)) "three kinds x (3 months term + 4 + 1.5 to rebuild)")
      (is (zero? (:exit-rights vendor)))
      (is (zero? (:lock-in fedn)))
      (is (pos? (:exit-rights fedn))))
    (testing "what is shared: only the federation has a commons, and gluing shrinks it"
      (is (zero? (:commons vendor)))
      (is (zero? (:commons coops)))
      (is (= 11 (:commons fedn)))
      (is (close? 16.0 (:commons-sum fedn)) "5.8 + 4.7 + 5.5 if each kept its own")
      (is (close? 7.3 (:commons-kept fedn))))
    (testing "what the federation's shape lacks, and the levy mends one of them"
      (is (= 3 (:unreturned fedn)))
      (is (zero? (:unreturned levy)))
      (is (zero? (:unreturned coops)) "a co-op running its own platform owes nobody for it")
      (is (= 21 (:duties-without-consequence fedn)))
      (is (re-find #"a steward" (:unappointed-roles fedn)))
      (is (= "" (:unappointed-roles coops))))
    (is (every? #(zero? (:open-requests %)) (vals by)))))
