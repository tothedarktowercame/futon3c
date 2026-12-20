(ns futon3c.transport.wm-author-reach-preview-http-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.transport.http :as http]))

(deftest preview-route-runs-the-runtime-preview-in-this-jvm
  (let [called (atom nil)]
    (with-redefs [clojure.core/requiring-resolve
                  (fn [sym]
                    (case sym
                      'futon2.aif.full-loop-runtime/preview-author-reach
                      (fn [opts]
                        (reset! called opts)
                        {:schema :wm/preclick-author-reach-preview-v2
                         :status :ready})))]
      (let [response (http/extra-routes
                      {:request-method :get
                       :uri "/api/alpha/wm/author-reach-preview"} {})
            body (json/parse-string (:body response) true)]
        (is (= 200 (:status response)))
        (is (= :ready (keyword (:status body))))
        (is (re-matches #"preclick-.+" (:run-id @called)))))))

(deftest pin-refresh-is-a-separate-mutating-route
  (let [calls (atom 0)]
    (with-redefs [clojure.core/requiring-resolve
                  (fn [sym]
                    (case sym
                      'futon2.aif.full-loop-runtime/refresh-giraffe-pin!
                      (fn [_]
                        (swap! calls inc)
                        {:schema :wm/giraffe-pin-refresh-v1
                         :status :recorded})))]
      (is (= 200 (:status (http/extra-routes
                           {:request-method :post
                            :uri "/api/alpha/wm/giraffe-pin/refresh"} {}))))
      (is (= 1 @calls)))))
