(ns futon3c.logic.cascade-live-admission-invariants-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.logic.cascade-live-admission-invariants :as subject]))

(deftest conforming-witness-is-clean
  (let [result (subject/run-verify)]
    (is (:verified? result))
    (is (true? (get-in result [:witness :clean?])))
    (is (= 6 (get-in result [:summary :n-invariants])))
    (is (true? (get-in result [:summary :all-isolated-plants-caught?])))))

(deftest each-adversarial-trace-is-caught-by-exactly-its-own-invariant
  (doseq [[category {:keys [caught? hits other-hits]}] (:adversarial (subject/run-verify))]
    (testing (name category)
      (is caught?)
      (is (= 1 (count hits)))
      (is (empty? other-hits)))))

(deftest concrete-mutating-bypass-is-refused
  (let [trace [{:kind :checkout :admission :admission/bypass
                :mission :mission/m1 :step 1 :mode :mutating}]
        violations (subject/query-violations (subject/build-db trace))]
    (is (= [{:admission :admission/bypass
             :mission :mission/m1
             :violation :mutating-checkout-without-admission}]
           (:checkout-correspondence violations)))))
