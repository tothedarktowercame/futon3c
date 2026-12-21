(ns futon3c.transport.monkey-seat-http-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is]]
            [futon3c.agency.registry :as reg]
            [futon3c.social.test-fixtures :as fix]
            [futon3c.transport.http :as http]))

(deftest exact-codex-restore-passes-read-only-cli-policy
  (let [agent-id "猴-test"
        captured (atom nil)
        make-codex-var (requiring-resolve 'futon3c.dev/make-codex-invoke-fn)
        handler (http/make-handler {:registry (fix/mock-registry)
                                    :patterns (fix/mock-patterns)})
        body (json/generate-string
              {"agent-id" agent-id
               "type" "codex"
               "model" "gpt-6.1-terra"
               "sandbox" "read-only"
               "approval-policy" "never"})]
    (try
      (with-redefs-fn
        {make-codex-var (fn [opts]
                          (reset! captured opts)
                          (fn [_ _] {:ok true :result "unused"}))}
        (fn []
          (let [response (handler {:request-method :post
                                   :uri "/api/alpha/agents/restore"
                                   :body body})]
            (is (= 201 (:status response))))))
      (is (= "gpt-6.1-terra" (:model @captured)))
      (is (= "read-only" (:sandbox @captured)))
      (is (= "never" (:approval-policy @captured)))
      (finally
        (reg/unregister-agent! agent-id)))))
