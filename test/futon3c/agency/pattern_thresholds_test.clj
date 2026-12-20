(ns futon3c.agency.pattern-thresholds-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.agency.pattern-thresholds :as sut]))

(defn- obs [turn session outcome & [focus]]
  {:turn-id turn :session-id session :pattern "p/a" :family "p"
   :outcome outcome :focus-id focus :shown-primary? true})

(deftest adapted-threshold-counts-distinct-sessions
  (is (empty? (sut/proposals :turn-use [(obs "t1" "s" :adapted)
                                         (obs "t2" "s" :adapted)
                                         (obs "t3" "s" :adapted)])))
  (is (= [:rewrite-text]
         (mapv #(get-in % [:asserted-content :proposal/kind])
               (sut/proposals :turn-use [(obs "t1" "s1" :adapted)
                                         (obs "t2" "s2" :adapted)
                                         (obs "t3" "s3" :adapted)])))))

(deftest scope-diagnosis-distinguishes-within-from-across-focuses
  (let [within (sut/proposals :feedback [(obs "t1" "s1" :rejected-scope "f1")
                                          (obs "t2" "s2" :rejected-scope "f1")
                                          (obs "t3" "s3" :rejected-scope "f1")])
        across (sut/proposals :feedback [(obs "t1" "s1" :rejected-scope "f1")
                                          (obs "t2" "s2" :rejected-scope "f2")
                                          (obs "t3" "s3" :rejected-scope "f3")])]
    (is (contains? (set (map #(get-in % [:asserted-content :proposal/kind]) within))
                   :selection-by-focus))
    (is (contains? (set (map #(get-in % [:asserted-content :proposal/kind]) across))
                   :sharpen-if))))

(deftest one-text-rejection-proposes-a-fault
  (is (= :text-fault
         (get-in (first (sut/proposals :turn-use [(obs "t1" "s1" :rejected-text)]))
                 [:asserted-content :proposal/kind]))))

(deftest an-open-kind-and-pattern-is-not-proposed-again
  (let [p (first (sut/proposals :turn-use [(obs "t1" "s1" :rejected-text)]))]
    (is (empty? (sut/without-open [p] [p])))))
