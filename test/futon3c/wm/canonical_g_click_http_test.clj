(ns futon3c.wm.canonical-g-click-http-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.agency.registry :as registry]
            [futon3c.transport.http :as http]
            [futon3c.test-support.wm-click :refer [fixture-authority]]
            [futon3c.wm.runner-service :as service]))

(deftest g-law-reaches-click-with-default-unchanged
  (let [handler (http/make-handler {}) calls (atom [])
        request (fn [extra]
                  {:request-method :post :uri "/api/alpha/wm/click" :headers {}
                   :body (java.io.ByteArrayInputStream.
                          (.getBytes (json/generate-string
                                      (merge {:run-id "2026-10-22-aab6ddc5-924e-46e5-b28a-c12feccf4ddf"
                                              :aligned-authority fixture-authority
                                              :trigger "duree-click-on-demand"} extra)) "UTF-8"))})]
    (with-redefs [service/click! (fn [opts] (swap! calls conj opts) {:started true})
                  service/prepare-ordinary-click-opts identity
                  service/cast-preflight-refusal (constantly nil)
                  registry/reset-session! (constantly {:ok true})]
      (is (= 200 (:status (handler (request {:g-law "canonical-coapply"})))) )
      (is (= :canonical-coapply (:g-law (first @calls))))
      (is (= "canonical-coapply" (get-in (first @calls) [:acceptance-payload :g-law])))
      (is (= 200 (:status (handler (request {:aligned-authority fixture-authority})))))
      (is (not (contains? (second @calls) :g-law)))
      (is (= 400 (:status (handler (request {:g-law "unknown"})))) )
      (is (= 2 (count @calls))))))

(deftest supplied-task-refused-before-runner-and-acceptance
  (let [handler (http/make-handler {})
        calls (atom [])
        request (fn [payload]
                  {:request-method :post
                   :uri "/api/alpha/wm/click"
                   :headers {}
                   :body (java.io.ByteArrayInputStream.
                          (.getBytes (json/generate-string payload) "UTF-8"))})]
    (with-redefs [service/click! (fn [opts]
                                   (swap! calls conj opts)
                                   {:started true})
                  service/prepare-ordinary-click-opts identity
                  service/cast-preflight-refusal (constantly nil)
                  registry/reset-session! (constantly {:ok true})]
      (let [response (handler (request {:task "M-x"}))]
        (is (= 400 (:status response)))
        (is (= "wm-click-hand-target-refused"
               (:error (json/parse-string (:body response) true))))
        (is (empty? @calls)))
      (is (= 200 (:status (handler (request {:aligned-authority fixture-authority})))))
      (is (not (contains? (first @calls) :task)))
      (is (not (contains? (:acceptance-payload (first @calls)) :task))))))

(deftest aligned-authority-and-source-pins-cross-http-unchanged
  (let [handler (http/make-handler {})
        calls (atom [])
        authority {:lean-revision "lean:abc" :hazel-engine-revision "hazel:def" :hazel-rooms-revision "hazel:def-rooms"}
        sources {:meta-field "sha256:meta"
                 :pattern-corpus "sha256:patterns"
                 :operator-turns "sha256:turns"}
        body {:run-id "2026-10-22-aab6ddc5-924e-46e5-b28a-c12feccf4ddf"
              :trigger "duree-click-on-demand"
              :replay-recording true
              :aligned-authority authority
              :aligned-source-pins sources}
        request {:request-method :post :uri "/api/alpha/wm/click" :headers {}
                 :body (java.io.ByteArrayInputStream.
                        (.getBytes (json/generate-string body) "UTF-8"))}]
    (with-redefs [service/click! (fn [opts] (swap! calls conj opts) {:started true})
                  service/prepare-ordinary-click-opts identity
                  service/cast-preflight-refusal (constantly nil)
                  registry/reset-session! (constantly {:ok true})]
      (is (= 200 (:status (handler request))))
      (is (= authority (:wm/aligned-authority (first @calls))))
      (is (= sources (:wm/aligned-source-pins (first @calls))))
      (is (true? (:replay-recording? (first @calls))))
      (is (= authority (get-in (first @calls)
                               [:acceptance-payload :aligned-authority])))
      (is (= sources (get-in (first @calls)
                             [:acceptance-payload :aligned-source-pins]))))))
