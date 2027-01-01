(ns futon3c.agents.claude-platform-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agents.claude-platform :as platform])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- private-file [text]
  (let [path (Files/createTempFile
              "claude-platform-key" ""
              (into-array FileAttribute
                          [(PosixFilePermissions/asFileAttribute
                            (PosixFilePermissions/fromString "rw-------"))]))]
    (spit (str path) text)
    (str path)))

(deftest a-stateless-turn-returns-the-agency-shape-and-records-cost
  (let [key (private-file "secret\n")
        ledger (str (Files/createTempFile "claude-platform-ledger" ""
                                          (make-array FileAttribute 0)))
        seen (atom nil)
        invoke (platform/make-invoke-fn
                {:agent-id "馬-sonnet-platform" :key-file key :ledger ledger
                 :model "claude-sonnet-5-5" :max-usd 1.0
                 :call-fn (fn [request]
                            (reset! seen request)
                            {:text "[{\"act\":\"a\"}]"
                             :usage {:input_tokens 1000 :output_tokens 100}
                             :request-id "req-test"})})
        result (invoke "read this" "old-session")
        receipt (json/parse-string (slurp ledger) true)]
    (is (= "[{\"act\":\"a\"}]" (:result result)))
    (is (.startsWith (:session-id result) "platform-"))
    (is (= "secret" (:api-key @seen)))
    (is (= 0.003 (:cost-usd result)))
    (is (= "馬-sonnet-platform" (:agent-id receipt)))
    (is (= "req-test" (:request-id receipt)))))

(deftest the-named-overspend-case-is-caught-before-key-or-network-access
  (let [called? (atom false)
        invoke (platform/make-invoke-fn
                {:key-file "/does/not/exist" :model "claude-sonnet-5-5"
                 :max-tokens 4096 :max-usd 0.00001
                 :call-fn (fn [_] (reset! called? true))})
        result (invoke "a request" nil)]
    (is (nil? (:result result)))
    (is (= "Claude Platform request exceeds per-call budget" (:error result)))
    (is (= "model/budget" (:failure-kind result)))
    (is (false? @called?))))

(deftest the-shared-monthly-ledger-stops-a-new-constructor-before-network-access
  (let [key (private-file "secret")
        ledger (str (Files/createTempFile "claude-platform-month" ""
                                          (make-array FileAttribute 0)))
        _ (spit ledger (json/generate-string
                        {:at (str (java.time.Instant/now)) :cost-usd 0.19}))
        called? (atom false)
        invoke (platform/make-invoke-fn
                {:key-file key :ledger ledger :monthly-limit-usd 0.20
                 :max-usd 1.0 :max-tokens 2048
                 :call-fn (fn [_] (reset! called? true))})
        result (invoke "this cannot fit inside the remaining cent" nil)]
    (is (= "Claude Platform monthly budget exhausted" (:error result)))
    (is (false? @called?))))

(deftest a-new-month-starts-from-that-months-ledger-total
  ;; The live case of 2026-12: a function created when November was at its
  ;; limit must work again on 1 December without being re-created.
  (let [key (private-file "secret")
        ledger (str (Files/createTempFile "claude-platform-rollover" ""
                                          (make-array FileAttribute 0)))
        _ (spit ledger (str (json/generate-string
                             {:at "2026-11-24T10:00:00Z" :cost-usd 0.199})
                            "\n"))
        calls (atom 0)
        month (atom "2026-11")
        result-of (fn [invoke] (invoke "a short request" nil))]
    (with-redefs-fn {#'platform/current-month (fn [] @month)} (fn []
      (let [invoke (platform/make-invoke-fn
                    {:key-file key :ledger ledger :monthly-limit-usd 0.20
                     :max-usd 1.0 :max-tokens 2048
                     :call-fn (fn [_]
                                (swap! calls inc)
                                {:text "ok" :request-id "r"
                                 :usage {:input_tokens 10 :output_tokens 10}})})]
        ;; November: at the limit, refused before any call
        (is (= "Claude Platform monthly budget exhausted" (:error (result-of invoke))))
        (is (= 0 @calls))
        ;; December, same function: the November rows no longer count
        (reset! month "2026-12")
        (is (= "ok" (:result (result-of invoke))))
        (is (= 1 @calls))
        ;; and the limit still holds within the new month
        (spit ledger (str (json/generate-string
                           {:at "2026-12-01T00:00:01Z" :cost-usd 0.199}) "\n")
              :append true)
        (reset! month "2027-01")
        (reset! month "2026-12")
        (let [fresh (platform/make-invoke-fn
                     {:key-file key :ledger ledger :monthly-limit-usd 0.20
                      :max-usd 1.0 :max-tokens 2048
                      :call-fn (fn [_] (swap! calls inc) {:text "ok"})})]
          (is (= "Claude Platform monthly budget exhausted"
                 (:error (result-of fresh))))
          (is (= 1 @calls))))))))

(deftest an-empty-provider-response-is-not-published-or-charged-to-the-ledger
  (let [key (private-file "secret")
        ledger (str (Files/createTempFile "claude-platform-empty" ""
                                          (make-array FileAttribute 0)))
        invoke (platform/make-invoke-fn
                {:key-file key :ledger ledger :max-usd 1.0
                 :call-fn (constantly {:text "" :http-status 200
                                       :stop-reason "max_tokens"
                                       :content-block-types ["thinking"]
                                       :usage {:input_tokens 1 :output_tokens 0}})})
        result (invoke "x" nil)]
    (is (nil? (:result result)))
    (is (= "Claude Platform response contained no text" (:error result)))
    (is (= "model/empty-response" (:failure-kind result)))
    (is (= {:failure-kind "model/empty-response"
            :http_status 200
            :stop_reason "max_tokens"
            :content_block_types ["thinking"]
            :usage {:input_tokens 1 :output_tokens 0}}
           (:error-data result)))
    (is (= "" (slurp ledger)))))

(deftest an-exposed-key-file-is-refused
  (let [path (Files/createTempFile "claude-platform-exposed" ""
                                   (make-array FileAttribute 0))]
    (spit (str path) "secret")
    (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rw-r--r--"))
    (testing "the credential is rejected before it can reach a request"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"group/world accessible"
                            (platform/read-api-key (str path)))))))

(deftest reader-profiles-pin-the-reviewed-models
  (is (fn? (platform/make-reader-invoke-fn
            {:agent-id "馬-sonnet" :model "claude-sonnet-5-5"})))
  (is (fn? (platform/make-reader-invoke-fn
            {:agent-id "驴-haiku" :model "claude-haiku-5-5"})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"conflicts"
                        (platform/make-reader-invoke-fn
                         {:agent-id "驴-haiku" :model "claude-sonnet-5-5"})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No Claude Platform reader profile"
                        (platform/make-reader-invoke-fn
                         {:agent-id "claude-14"}))))

(deftest ma-reader-sends-thinking-off-and-lu-does-not
  ;; 2026-11-18: Sonnet 5.5's adaptive thinking took 700-1,520 of 馬's
  ;; 2,048 output tokens, so its JSON replies were cut off or empty.
  (let [key (private-file "secret\n")
        ledger (str (Files/createTempFile "claude-platform-ledger" ""
                                          (make-array FileAttribute 0)))
        seen (atom [])
        call (fn [request] (swap! seen conj request)
               {:text "[]" :usage {:input_tokens 10 :output_tokens 10}})]
    ((platform/make-reader-invoke-fn {:agent-id "馬-sonnet" :key-file key
                                      :ledger ledger :call-fn call})
     "read" nil)
    ((platform/make-reader-invoke-fn {:agent-id "驴-haiku" :key-file key
                                      :ledger ledger :call-fn call})
     "read" nil)
    (is (= {:type "between_tools"} (:thinking (first @seen))))
    (is (nil? (:thinking (second @seen))))))

(defn- refusing-server
  "A local HTTP server that answers every POST with STATUS and BODY."
  [status body]
  (doto (com.sun.net.httpserver.HttpServer/create
         (java.net.InetSocketAddress. "127.0.0.1" 0) 0)
    (.createContext "/" (reify com.sun.net.httpserver.HttpHandler
                          (handle [_ ex]
                            (let [bytes (.getBytes ^String (json/generate-string body) "UTF-8")]
                              (.sendResponseHeaders ex (int status) (long (alength bytes)))
                              (with-open [o (.getResponseBody ex)] (.write o bytes))))))
    (.start)))

(defn- call-refused [status body]
  (let [server (refusing-server status body)]
    (try
      (try (platform/call! {:api-key "k" :model "claude-haiku-4-5" :prompt "p" :max-tokens 8
                            :url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1/messages")})
           nil
           (catch clojure.lang.ExceptionInfo e e))
      (finally (.stop server 0)))))

(deftest platform-credential-and-availability-refusals
  (doseq [[status message code] [[401 "invalid x-api-key" :provider/auth]
                                 [403 "invalid API key" :provider/auth]
                                 [403 "invalid key" :provider/auth]
                                 [403 "model access denied" nil]
                                 [503 "service unavailable" :provider/unreachable]]]
    (let [e (call-refused status {:type "error" :error {:message message}})]
      (is (= code (:error/code (ex-data e))))
      (is (= status (:status (ex-data e))))
      (when (= code :provider/auth)
        (is (= (str "Claude Platform refused the API key (HTTP " status ")")
               (ex-message e))))))
  (let [failure (platform/cli-failure 1 "" {:type "result" :is_error true
                                           :result "API Error: 401 invalid x-api-key"})]
    (is (= :provider/auth (get-in failure [:error-data :error/code])))
    (is (= "Claude Platform refused the API key (HTTP 401)" (:error failure))))
  (is (= "Invalid request: missing input"
         (:error (platform/cli-failure 1 "" {:is_error true :result "Invalid request: missing input"}))))
  (is (nil? (get-in (platform/cli-failure 1 "" {:is_error true :result "Invalid prompt"})
                    [:error-data :error/code]))))

(deftest provider-refusals-for-quota-are-typed-and-others-are-not
  (testing "rate limit and exhausted credit carry :provider/quota so whistle callers fail over"
    (doseq [[status body] [[429 {:type "error" :error {:type "rate_limit_error" :message "Number of requests has exceeded your rate limit"}}]
                           [400 {:type "error" :error {:type "invalid_request_error"
                                                       :message "Your credit balance is too low to access the Anthropic API."}}]]]
      (let [e (call-refused status body)]
        (is (= :provider/quota (:error/code (ex-data e))) (str status))
        (is (= status (:status (ex-data e))))
        (is (re-find #"HTTP \d+: " (.getMessage e))))))
  (testing "an ordinary bad request stays untyped"
    (let [e (call-refused 400 {:type "error" :error {:type "invalid_request_error" :message "max_tokens: field required"}})]
      (is (nil? (:error/code (ex-data e))))
      (is (= 400 (:status (ex-data e)))))))
