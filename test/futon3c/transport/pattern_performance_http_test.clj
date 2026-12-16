(ns futon3c.transport.pattern-performance-http-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.arxana.pattern-feedback :as feedback]
            [futon3c.arxana.pattern-performance :as performance]
            [futon3c.transport.http :as sut]))

(deftest endpoint-returns-the-authoritative-projection
  (with-redefs [feedback/default-config (fn [] {:graph-store :store})
                performance/read-performance
                (fn [store choice-store]
                  (is (= :store store))
                  (is (some? choice-store))
                  {:status :ok :feedback-count 1 :patterns [{:id "p/a"}]})]
    (let [response (sut/handle-pattern-performance {})
          body (json/parse-string (:body response) true)]
      (is (= 200 (:status response)))
      (is (= true (:ok body)))
      (is (= "p/a" (get-in body [:patterns 0 :id]))))))

(deftest endpoint-refuses-unavailable-store
  (with-redefs [feedback/default-config (fn [] {:graph-store :store})
                performance/read-performance (fn [& _] (throw (ex-info "down" {})))]
    (let [response (sut/handle-pattern-performance {})
          body (json/parse-string (:body response) true)]
      (is (= 503 (:status response)))
      (is (= "pattern-performance-unavailable" (:reason body))))))
