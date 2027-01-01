(ns futon3c.xiang.whistle-ask-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agents.zai-api :as zai]
            [futon3c.xiang.whistle-ask :as wa])
  (:import [com.sun.net.httpserver HttpServer HttpHandler]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]))

(defn- with-http-response [status body delay-ms f]
  (let [server (HttpServer/create (InetSocketAddress. 0) 0)]
    (.createContext
     server "/"
     (reify HttpHandler
       (handle [_ exchange]
         (try
           (when (pos? delay-ms) (Thread/sleep delay-ms))
           (let [bytes (.getBytes (str body) StandardCharsets/UTF_8)]
             (.sendResponseHeaders exchange status (count bytes))
             (with-open [out (.getResponseBody exchange)] (.write out bytes)))
           (catch Throwable _)
           (finally (.close exchange))))))
    (.start server)
    (try (f (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/"))
         (finally (.stop server 0)))))

(deftest ask-types-http-parse-timeout-quota-and-success
  (let [call (fn [status body]
               (with-http-response
                 status body 0
                 (fn [url]
                   (binding [wa/*whistle-url* url]
                     (wa/ask {:seat "invented" :prompt "invented"
                              :timeout-ms 100 :caller "test"})))))]
    (is (= "model/quota" (:failure_kind (call 429 "{\"ok\":false,\"error\":\"busy\"}"))))
    (is (= "model/http" (:failure_kind (call 500 "{\"ok\":false,\"error\":\"broken\"}"))))
    (is (= "model/parse" (:failure_kind (call 200 "not-json"))))
    (is (= "answer" (call 200 "{\"ok\":true,\"response\":\"answer\"}")))
    (is (= "model/timeout" (:failure_kind (call 504 "{\"ok\":false,\"error\":\"timeout\"}"))))
    (is (= "model/quota" (:failure_kind
                            (call 502 "{\"ok\":false,\"error\":\"invented rate limit hit\"}"))))
    (is (= "model/budget" (:failure_kind
                            (call 502 "{\"ok\":false,\"error\":\"too large\",\"failure-kind\":\"model/budget\",\"error-data\":{\"bound-usd\":0.09,\"max-usd\":0.08}}"))))
    (let [out (call 502 "{\"ok\":false,\"error\":\"empty\",\"failure-kind\":\"model/empty-response\",\"error-data\":{\"stop_reason\":\"max_tokens\",\"content_block_types\":[\"thinking\"],\"usage\":{\"output_tokens\":0}}}")]
      (is (= "model/empty-response" (:failure_kind out)))
      (is (= "max_tokens" (get-in out [:diagnostics :stop_reason])))))
  (let [out (with-http-response
              200 "{\"ok\":true,\"response\":\"late\"}" 100
              (fn [url]
                (binding [wa/*whistle-url* url wa/*whistle-read-slack-ms* 0]
                  (wa/ask {:seat "invented" :prompt "invented"
                           :timeout-ms 1 :caller "test"}))))]
    (is (= "model/timeout" (:failure_kind out)))))

(def ^:private exhausted
  {:status 502 :body {:ok false :failure-kind "invoke/failed"
                      :error "Claude Platform monthly budget exhausted"}})

(def ^:private answer {:status 200 :body {:ok true :response "answer"}})
(def ^:private request {:seat "驴-haiku" :caller "lu-rerank" :prompt "rank these"})

(use-fixtures :each
  (fn [test]
    (binding [wa/*benches* (atom {})]
      (test))))

(deftest budget-exhaustion-is-provider-quota
  (doseq [body [exhausted
                {:status 502 :body {:error "provider refused" :error-data {:error/code :provider/quota}}}
                {:status 502 :body {:error "provider refused" :error-data {:error/code "provider/quota"}}}]]
    (with-redefs [wa/post! (constantly body)]
      (is (= "model/quota" (:failure_kind (wa/ask (assoc request :seat "unrouted"))))))))

(deftest primary-quota-fails-over-in-the-same-call
  (let [calls (atom [])]
    (with-redefs [wa/post! (fn [req]
                            (swap! calls conj req)
                            (if (= "驴-haiku" (:seat req)) exhausted answer))]
      (is (= {:result "answer" :seat "驴-1" :failover? true} (wa/ask-served request)))
      (is (= ["驴-haiku" "驴-1"] (mapv :seat @calls)))
      (is (contains? @wa/*benches* "驴-haiku"))
      (let [prompt (:prompt (last @calls))
            req (zai/parse-requisition prompt)]
        (is (= (str "Requisition: M-pattern-donkey — lu-rerank on fallback seat 驴-1"
                    " (primary 驴-haiku benched)\nrank these") prompt))
        (is (= :admit (:action (zai/requisition-decision {:requisition req}))))))))

(deftest credentials-bench-and-fail-over-once-per-period
  (doseq [[primary fallback] [["驴-haiku" "驴-1"] ["馬-sonnet" "馬-1"]]]
    (let [calls (atom [])
          req (assoc request :seat primary)
          refused {:status 502 :body {:error "Claude Platform request failed (HTTP 401: invalid x-api-key)"}}]
      (with-redefs [wa/post! (fn [{:keys [seat]}]
                              (swap! calls conj seat)
                              (if (= primary seat) refused answer))]
        (let [log (with-out-str
                    (is (= fallback (:seat (wa/ask-served req))))
                    (is (= "answer" (wa/ask req))))]
          (is (= [primary fallback fallback] @calls))
          (is (= 1 (count (re-seq #"HTTP 401" log))))
          (is (contains? @wa/*benches* primary)))))))

(deftest provider-refusals-are-distinct-from-request-errors
  (doseq [[status message expected] [[401 "denied" "model/auth"]
                                     [403 "invalid x-api-key" "model/auth"]
                                     [403 "model not permitted" "model/http"]
                                     [400 "bad prompt" "model/http"]]]
    (with-redefs [wa/post! (constantly {:status status :body {:error message}})]
      (is (= expected (:failure_kind (wa/ask (assoc request :seat "unrouted")))))))
  (with-redefs [wa/post! (constantly {:status 502 :body {:error "refused"
                                                        :error-data {:error/code "provider/auth"
                                                                     :status 401}}})]
    (is (= "model/auth" (:failure_kind (wa/ask (assoc request :seat "unrouted")))))))

(deftest unreachable-primary-and-missing-fallback
  (let [calls (atom [])]
    (with-redefs [wa/post! (fn [{:keys [seat]}]
                            (swap! calls conj seat)
                            (case seat
                              "驴-haiku" {:status 502 :body {:error "provider unavailable"
                                                             :error-data {:error/code "provider/unreachable"}}}
                              "missing" {:status 404 :body {:error "Agent not registered: missing"}}
                              answer))]
      (let [log (with-out-str
                  (is (= "answer" (wa/ask (assoc request :fallbacks ["missing" "驴-1"])))))]
        (is (= ["驴-haiku" "missing" "驴-1"] @calls))
        (is (re-find #"skip.*missing" log))
        (is (not (contains? @wa/*benches* "missing")))))))

(deftest malformed-response-does-not-try-another-reader
  (doseq [response [{:status 200 :body ::wa/invalid-json}
                    {:status 502 :body {:failure-kind "model/parse"
                                        :error "could not parse quoted HTTP 401"}}]]
    (let [calls (atom [])]
      (with-redefs [wa/post! (fn [{:keys [seat]}]
                              (swap! calls conj seat)
                              response)]
        (is (= "model/parse" (:failure_kind (wa/ask request))))
        (is (= ["驴-haiku"] @calls))
        (is (empty? @wa/*benches*))))))

(deftest benched-primary-is-skipped
  (let [calls (atom [])]
    (with-redefs [wa/post! (fn [{:keys [seat]}]
                            (swap! calls conj seat)
                            (if (= seat "驴-haiku") exhausted answer))]
      (wa/ask request)
      (reset! calls [])
      (is (= "answer" (wa/ask request)))
      (is (= ["驴-1"] @calls)))))

(deftest expiry-retries-the-primary-first
  (let [clock (atom 1000)
        calls (atom [])
        property "FUTON3C_CIRCUS_BENCH_MINUTES"
        original (System/getProperty property)]
    (try
      (System/setProperty property "2")
      (binding [wa/*now-ms* #(deref clock)]
        (with-redefs [wa/post! (fn [{:keys [seat]}]
                                (swap! calls conj seat)
                                (if (= 1 (count @calls)) exhausted answer))]
          (wa/ask request)
          (swap! clock + 119999)
          (wa/ask request)
          (swap! clock inc)
          (is (= {:result "answer" :seat "驴-haiku" :failover? false} (wa/ask-served request)))
          (is (= ["驴-haiku" "驴-1" "驴-1" "驴-haiku"] @calls))))
      (finally
        (if original (System/setProperty property original) (System/clearProperty property))))))

(deftest all-benched-returns-quota-without-a-post
  (let [calls (atom [])]
    (with-redefs [wa/post! (fn [req] (swap! calls conj (:seat req)) exhausted)]
      (is (= "驴-1" (:seat (wa/ask-served request))))
      (is (= ["驴-haiku" "驴-1"] @calls))
      (reset! calls [])
      (is (= "model/quota" (:failure_kind (wa/ask request))))
      (is (empty? @calls)))))

(deftest unrouted-quota-is-returned-without-a-retry
  (let [calls (atom [])]
    (with-redefs [wa/post! (fn [req] (swap! calls conj (:seat req)) exhausted)]
      (is (= "model/quota" (:failure_kind (wa/ask (assoc request :seat "other")))))
      (is (= ["other"] @calls))
      (is (empty? @wa/*benches*)))))

(deftest existing-requisition-is-preserved
  (let [prompt "before\n> Requisition: M-pattern-donkey — rank the candidates\nafter"
        calls (atom [])]
    (with-redefs [wa/post! (fn [req]
                            (swap! calls conj (:prompt req))
                            (if (= "驴-haiku" (:seat req)) exhausted answer))]
      (is (= "answer" (wa/ask (assoc request :prompt prompt))))
      (is (= [prompt prompt] @calls)))))

(deftest ordered-overrides-and-non-quota-failures
  (let [calls (atom [])
        req (assoc request :seat "primary"
                   :fallbacks {"primary" ["first" "second" "third"]})]
    (binding [wa/*fallbacks* {"primary" ["unused"]}]
      (with-redefs [wa/post! (fn [req]
                              (swap! calls conj (:seat req))
                              (if (= "second" (:seat req))
                                {:status 500 :body {:error "broken"}}
                                exhausted))]
        (is (= "model/http" (:failure_kind (wa/ask req))))
        (is (= ["primary" "first" "second"] @calls))
        (is (= #{"primary" "first"} (set (keys @wa/*benches*))))))))

(deftest dynamic-route-skips-a-benched-fallback
  (let [calls (atom [])]
    (binding [wa/*fallbacks* {"primary" ["first" "second"]}
              wa/*now-ms* (constantly 1000)]
      (with-redefs [wa/post! (fn [req]
                              (swap! calls conj (:seat req))
                              (if (= "second" (:seat req)) answer exhausted))]
        (is (= "answer" (wa/ask (assoc request :seat "primary"))))
        (is (= "answer" (wa/ask (assoc request :seat "primary"))))
        (is (= ["primary" "first" "second" "second"] @calls))))))

(deftest animal-wrappers-pass-the-typed-result-and-their-caller
  (let [seen (atom [])]
    (with-redefs [wa/post! (fn [req] (swap! seen conj (:caller req)) exhausted)]
      (doseq [reader '[futon3c.xiang.lu-rerank/whistle-ask
                       futon3c.xiang.ma-occurrence/whistle-ask
                       futon3c.xiang.ma-reading/whistle-ask]]
        (let [served ((requiring-resolve reader) {:seat "invented" :prompt "invented"})]
          (is (= "model/quota" (get-in served [:result :failure_kind])))
          (is (= "invented" (:seat served)))))
    (is (= ["lu-rerank" "ma-occurrence" "ma-reading"] @seen)))))
