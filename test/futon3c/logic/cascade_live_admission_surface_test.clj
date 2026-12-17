(ns futon3c.logic.cascade-live-admission-surface-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.logic.cascade-live-admission-surface :as subject]))

(def pin {:path "fixture.json" :sha256 (apply str (repeat 64 "a"))})

(def conforming
  {:schema "futon.cascade-live/public-authority-projection-v1"
   :admission_evidence
   [{:admission :admission/a1 :mission :mission/m1 :author :agent/alice
     :hole :hole/h1 :benefit :benefit/b1 :source_pins_valid true
     :review {:reviewer :agent/bob :step 4}
     :admitted_step 5 :surface_step 6}]
   :checkout_observations
   [{:admission :admission/a1 :mission :mission/m1 :step 7 :mode "mutating"}]})

(deftest complete-surface-projection-conforms
  (let [result (subject/validate-snapshot (assoc pin :snapshot conforming))]
    (is (= :conformant (:status result)))
    (is (= {:admissions 1 :checkouts 1} (:counts result)))
    (is (every? empty? (vals (:violations result))))))

(deftest absent-production-ports-are-not-vacuously-conformant
  (let [result (subject/validate-snapshot
                (assoc pin :snapshot {:schema (:schema conforming)}))]
    (is (= :not-projecting-admission-semantics (:status result)))
    (is (= #{:admission_evidence :checkout_observations}
           (set (map :port (:findings result)))))
    (is (nil? (:violations result)))))

(deftest mismatched-checkout-is-nonconformant
  (let [bad (assoc-in conforming [:checkout_observations 0 :admission]
                      :admission/bypass)
        result (subject/validate-snapshot (assoc pin :snapshot bad))]
    (is (= :nonconformant (:status result)))
    (is (= :mutating-checkout-without-admission
           (:violation (first (get-in result [:violations :checkout-correspondence])))))))
