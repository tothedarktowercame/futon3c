(ns futon3c.transport.pattern-rejection-cases-http-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.arxana.pattern-rejection-cases :as cases]
            [futon3c.transport.http :as sut]))

(deftest endpoint-returns-case-study-projection
  (with-redefs [cases/projection
                (fn [_] {:status :ok :case-count 1
                         :cases [{:case-id "feedback-a"}]})]
    (let [response (sut/handle-pattern-rejection-cases {})
          body (json/parse-string (:body response) true)]
      (is (= 200 (:status response)))
      (is (:ok body))
      (is (= "feedback-a" (get-in body [:cases 0 :case-id]))))))
