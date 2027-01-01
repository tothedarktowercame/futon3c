(ns futon3c.transport.http-test
  "Tests for HTTP REST adapter (Part II).

   Tests the Ring handler directly (no actual HTTP server for most tests)
   to keep tests fast and deterministic. Invoke-path tests exercise a real
   local HTTP server because /api/alpha/invoke uses async channel semantics."
  (:require [futon3c.social.mesh-test-fixtures :as mesh-fixtures]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [futon3c.mfuton-mode :as mfuton-mode]
            [futon3c.transport.http :as http]
            [futon3c.apm.conductor-binding :as conductor-binding]
            [futon3c.apm.conductor-surface :as conductor-surface]
            [futon3c.transport.peripheral-events]
            [futon3c.transport.ws.invoke :as ws-invoke]
            [futon3c.agency.parked-on :as parked-on]
            [futon3c.portfolio.core :as portfolio]
            [futon3c.portfolio.perceive :as perceive]
            [futon3c.peripheral.mission-control-backend :as mcb]
            [futon3c.transport.encyclopedia :as enc]
            [futon3c.evidence.store :as estore]
            [futon3c.social.test-fixtures :as fix]
            [futon3c.social.persist :as persist]
            [futon3c.agency.registry :as reg]
            [futon3c.agency.session-end-test-fixture :as session-end-fixture]
            [futon3c.agency.artifact-activation :as artifact-activation]
            [futon3c.agency.agent-pouch :as agent-pouch]
            [futon3c.agency.federation :as federation]
            [futon3c.agency.turn-queue :as turn-queue]
            [futon3c.agency.clock-store :as clock-store]
            [futon3c.agency.work-orders :as work-orders]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.xiang.turn-store :as turn-store]
            [futon3c.test-registry.sqlite-backend :as registry-sqlite]
            [futon3c.aif.stack-generator :as stack-generator]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [org.httpkit.server :as hk])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files StandardOpenOption]
           [java.nio.file.attribute FileAttribute]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- delete-temp-tree!
  [root]
  (doseq [file (reverse (file-seq (.toFile root)))]
    (io/delete-file file true)))

(defn- with-isolated-invoke-jobs-ledger
  [f]
  (let [root (Files/createTempDirectory
              "futon3c-http-test-invoke-jobs-"
              (make-array FileAttribute 0))
        ledger-path (str (.resolve root "invoke-jobs.edn"))]
    (try
      (with-redefs-fn
        {#'futon3c.transport.http/invoke-jobs-store-path
         (constantly ledger-path)}
        f)
      (finally
        (http/reset-invoke-jobs!)
        (delete-temp-tree! root)))))

(use-fixtures :once with-isolated-invoke-jobs-ledger)

(deftest invoke-stream-stamps-every-event-with-one-turn-id
  (let [stamp #'http/stamp-turn-event
        events [{:type "started"}
                {:type "text" :text "partial"}
                {:type "tool_use" :tools ["Read"]}
                {:type "done" :ok true :result "complete"}]
        stamped (mapv #(stamp "turn-identity-1" %) events)]
    (is (= ["started" "text" "tool_use" "done"]
           (mapv :type stamped)))
    (is (every? #(= "turn-identity-1" (:turn-id %)) stamped)
        "started, intermediate, and terminal events share one identity")))

(deftest queued-invoke-stream-adopts-only-predecessor-waiting-status
  (let [sent (atom [])]
    (with-redefs [hk/as-channel (fn [_ callbacks] ((:on-open callbacks) :stream))
                  hk/send! (fn [_ payload _]
                             (swap! sent conj
                                    (json/parse-string (if (map? payload)
                                                         (:body payload)
                                                         payload) true)))
                  http/repl-through-queue? (constantly true)
                  turn-queue/drainer-v2-enabled? (constantly true)
                  turn-queue/accept-async! (constantly nil)
                  reg/adopt-invoke-event-sink!
                  (fn [_ sink]
                    (doseq [event [{:type "text" :text "old answer"}
                                   {:type "tool_use" :tools ["Read"]}
                                   {:type "tool_result" :result "old output"}
                                   {:type "done" :result "old result"}
                                   {:type "invoke.activity" :activity " "}
                                   {:type "invoke.activity" :activity "using bash"
                                    :turn-id "old-turn" :result "not ours"}]]
                      (sink event))
                    true)]
      (#'http/handle-invoke-stream
       {:body (json/generate-string {:agent-id "codex-test" :prompt "new question"
                                     :turn-id "waiting-turn"})}
       {})
      (is (= [{:type "started" :turn-id "waiting-turn"}
              {:type "invoke.activity" :turn-id "waiting-turn"
               :activity "queued behind the previous turn: using bash"}]
             @sent)))))

(deftest invoke-reply-absence-classifies-interruption-error-and-evidence-id
  (let [classify #'http/invoke-reply-absence]
    (is (= {:reason "interrupted" :evidence-id "e-stop"}
           (classify {:ok false :error {:error/code :invoke-interrupted
                                        :error/message "invoke interrupted"
                                        :evidence-id "e-stop"}})))
    (is (= {:reason "error" :evidence-id nil}
           (classify {:ok false :error {:error/code :invoke-failed
                                        :error/message "adapter failed"}})))))

(deftest invoke-session-recovery-forwards-solver-process-options
  (let [seen (atom nil)]
    (with-redefs [reg/invoke-agent!
                  (fn [_agent _prompt opts]
                    (reset! seen opts)
                    {:ok true :result "done"})]
      (#'futon3c.transport.http/invoke-agent-with-session-recovery!
       "codex-4" "solve" {:model "gpt-5.6-sol"
                           :reasoning-effort "high"}
       "job-config")
      (is (= "gpt-5.6-sol" (:model @seen)))
      (is (= "high" (:reasoning-effort @seen)))
      (is (= "job-config" (:dispatch-id @seen))))))

(use-fixtures
  :each session-end-fixture/with-isolated-session-end-outbox
  mesh-fixtures/with-store
  (fn [f]
    (with-redefs [artifact-activation/submit-work! (fn [& _] :submitted)]
      (reg/reset-registry!)
      (clock-store/reset-store!)
      (persist/reset-sessions!)
      (estore/reset-store!)
      (reset! portfolio/!state {:mu perceive/default-mu
                                :prec perceive/default-precision
                                :pending nil
                                :recent []
                                :step-count 0})
      (enc/clear-cache!)
      (http/reset-invoke-jobs!)
      (f))))

;; =============================================================================
;; Test helpers
;; =============================================================================

(defn- register-mock-agent!
  "Register a mock agent in the live registry that returns {:result \"ok\"}."
  [agent-id-str type]
  (reg/register-agent!
   {:agent-id {:id/value agent-id-str :id/type :continuity}
    :type type
    :invoke-fn (fn [_prompt _session-id] {:result "ok" :session-id nil})
    :capabilities [:explore :edit]}))

(defn- make-handler
  "Create handler with standard test config."
  ([] (make-handler {}))
  ([overrides]
   (http/make-handler
    (merge {:registry (fix/mock-registry)
            :patterns (fix/mock-patterns)}
           overrides))))

(defn- post [handler uri body-str]
  (handler {:request-method :post :uri uri :body body-str}))

(defn- get-req [handler uri]
  (handler {:request-method :get :uri uri}))

(defn- delete-req [handler uri]
  (handler {:request-method :delete :uri uri}))

(defn- get-req-with-query [handler uri query-string]
  (handler {:request-method :get
            :uri uri
            :query-string query-string}))

(deftest parked-resume-buffer-surface-inbox-is-authoritative-ws-is-poke
  (testing "the inbox push always happens; an accepted WS frame is only a poke"
    (let [sent (atom [])
          pushed (atom [])]
      (with-redefs [ws-invoke/send-frame! (fn [agent frame]
                                            (swap! sent conj [agent frame])
                                            true)
                    http/parked-ready-push! (fn [& args]
                                               (swap! pushed conj args))]
        (is (= "park-ready-inbox+poke:pk-1"
               ((var-get #'http/parked-resume!)
                {:id "pk-1" :agent "claude-1" :session "sid"
                 :surface "emacs-repl" :payload "wake" :arrived {}
                 :awaiting #{} :mode :background})))
        (is (= 1 (count @sent)))
        (is (nil? (:prompt (second (first @sent))))
            "the poke frame carries no authoritative payload")
        (is (= [["claude-1" "sid" "pk-1"
                 "wake\n\n--- resumed: parked dependencies complete (0) ---\n"
                 :background {}]]
               @pushed)))))
  (testing "missing targeted WS sender still enqueues exactly one inbox item"
    (let [sent (atom [])
          pushed (atom [])]
      (with-redefs [ws-invoke/send-frame! (fn [agent frame]
                                            (swap! sent conj [agent frame])
                                            false)
                    http/parked-ready-push! (fn [& args]
                                               (swap! pushed conj args))]
        (is (= "park-ready-inbox:pk-2"
               ((var-get #'http/parked-resume!)
                {:id "pk-2" :agent "claude-1" :session "sid"
                 :surface "emacs-repl" :payload "wake" :arrived {}
                 :awaiting #{} :mode :background})))
        (is (= 1 (count @sent)))
        (is (= [["claude-1" "sid" "pk-2"
                 "wake\n\n--- resumed: parked dependencies complete (0) ---\n"
                 :background {}]]
               @pushed))))))

(deftest parked-ready-withholds-while-agent-busy
  (testing "server-side busy gate withholds ready items without leasing"
    (let [popped? (atom false)
          response (with-redefs [http/parked-on-enabled? (constantly true)
                                 http/agent-in-flight-turn? (constantly true)
                                 http/parked-ready-pop! (fn [& _]
                                                          (reset! popped? true)
                                                          {:park-id "bad"})]
                     ((var-get #'http/handle-parked-ready)
                      {:query-string "agent=claude-1&session=sid"} nil))
          body (json/parse-string (:body response) true)]
      (is (= 200 (:status response)))
      (is (= [] (:ready body)))
      (is (true? (:withheld body)))
      (is (false? @popped?)))))

(deftest park-coerces-decimal-string-timestamps-before-persisting
  (let [park-args (atom nil)
        response (with-redefs [http/parked-on-enabled? (constantly true)
                               parked-on/park! (fn [args _opts]
                                                 (reset! park-args args)
                                                 {:id "park-test" :status :parked})]
                   ((var-get #'http/handle-park)
                    {:body (json/generate-string
                            {:agent "codex-10"
                             :awaiting []
                             :timer-due-ms "1787266477778"
                             :deadline-ms "1787266480000"})}
                    nil))
        body (json/parse-string (:body response) true)]
    (is (= 200 (:status response)))
    (is (true? (:ok body)))
    (is (= 1787266477778 (:timer-due-ms @park-args)))
    (is (= 1787266480000 (:deadline-ms @park-args)))
    (is (integer? (:timer-due-ms @park-args)))
    (is (integer? (:deadline-ms @park-args)))))

(deftest park-rejects-sessionless-emacs-surface
  "E-park-lost-wake regression: an emacs* surface with no session queues its
   resume under [agent \"\"] — a key agent-repl-park.el:307 never polls — while
   the park's existence suppresses the caller's auto-bellback. The handler
   must refuse the state at POST instead of accepting a lost wake."
  (let [park-calls (atom [])
        respond (fn [body]
                  (with-redefs [http/parked-on-enabled? (constantly true)
                               parked-on/park! (fn [args _opts]
                                                  (swap! park-calls conj args)
                                                  {:id "park-x" :status :parked})]
                    ((var-get #'http/handle-park)
                     {:body (json/generate-string body)} nil)))
        rejected (let [response (respond {:agent "claude-4"
                                          :surface "emacs-repl"
                                          :awaiting ["job-1"]})]
                   (assoc (json/parse-string (:body response) true)
                          :status (:status response)))
        accepted (let [response (respond {:agent "claude-4"
                                          :surface "emacs-repl"
                                          :session "sid-7"
                                          :awaiting ["job-1"]})]
                   (assoc (json/parse-string (:body response) true)
                          :status (:status response)))
        non-buffer (let [response (respond {:agent "war-machine"
                                            :surface "morning-brief"
                                            :awaiting ["repair-1"]})]
                     (assoc (json/parse-string (:body response) true)
                            :status (:status response)))]
    (testing "the exact stuck shape is rejected and never reaches the store"
      (is (= 400 (:status rejected)))
      (is (= "session-required-for-buffer-park" (:error rejected))))
    (testing "no lost-wake state was accepted"
      (is (= [["claude-4" "sid-7"] ["war-machine" nil]]
             (mapv (fn [a] [(str (:agent a)) (:session a)]) @park-calls))))
    (testing "a sessioned emacs park and a non-buffer park are still accepted"
      (is (= 200 (:status accepted)))
      (is (true? (:ok accepted)))
      (is (= 200 (:status non-buffer)))
      (is (true? (:ok non-buffer))))))

(deftest park-rejects-unconvertible-timestamps
  (doseq [[field value error] [[:timer-due-ms "tomorrow" "invalid-timer-due-ms"]
                               [:deadline-ms 1.5 "invalid-deadline-ms"]]]
    (let [response (with-redefs [http/parked-on-enabled? (constantly true)]
                     ((var-get #'http/handle-park)
                      {:body (json/generate-string
                              (assoc {:agent "codex-10" :awaiting []}
                                     field value))}
                      nil))
          body (json/parse-string (:body response) true)]
      (is (= 400 (:status response)))
      (is (= error (:error body))))))

(deftest park-state-persist-failure-is-503
  (let [response (with-redefs [http/parked-on-enabled? (constantly true)
                               parked-on/park!
                               (fn [& _]
                                 (throw (ex-info "disk refused"
                                                 {:reason :state-persist-failed})))]
                   ((var-get #'http/handle-park)
                    {:body (json/generate-string {:agent "codex-5"
                                                  :awaiting ["job"]})} nil))
        body (json/parse-string (:body response) true)]
    (is (= 503 (:status response)))
    (is (= "state-persist-failed" (:error body)))))

(deftest park-cancel-route-preserves-typed-results
  (let [calls (atom [])
        request (fn [body]
                  ((var-get #'http/handle-park-cancel)
                   {:body (json/generate-string body)} nil))]
    (with-redefs [http/parked-on-enabled? (constantly true)
                  parked-on/cancel!
                  (fn [park-id agent session reason]
                    (swap! calls conj [park-id agent session reason])
                    (case park-id
                      "owned" {:status :cancelled :park-id park-id}
                      "wrong-owner" (throw (ex-info "no" {:reason :park/owner-mismatch}))
                      "leased" (throw (ex-info "no" {:reason :park/already-leased}))
                      (throw (ex-info "no" {:reason :park/not-cancellable}))))
                  reg/registry-status (constantly {})]
      (let [response (request {:park-id "owned" :agent "claude-1"
                               :session "session-1" :reason "done"})
            body (json/parse-string (:body response) true)]
        (is (= 200 (:status response)))
        (is (true? (:ok body)))
        (is (= "cancelled" (:status body))))
      (doseq [[park-id status error] [["wrong-owner" 403 "park-owner-mismatch"]
                                      ["leased" 409 "park-already-leased"]
                                      ["unknown" 409 "park-not-cancellable"]]]
        (let [response (request {:park-id park-id :agent "claude-1"
                                 :session "session-1" :reason "done"})
              body (json/parse-string (:body response) true)]
          (is (= status (:status response)))
          (is (= error (:error body)))))
      (is (= [["owned" "claude-1" "session-1" "done"]
              ["wrong-owner" "claude-1" "session-1" "done"]
              ["leased" "claude-1" "session-1" "done"]
              ["unknown" "claude-1" "session-1" "done"]]
             @calls)))))

(deftest parked-background-record-does-not-defer-within-turn-finalization
  (testing "background parks are excluded from /parked more-pending"
    (let [response (with-redefs [http/parked-on-enabled? (constantly true)
                                 parked-on/snapshot (fn []
                                                      {:records
                                                       {"bg" {:id "bg"
                                                              :agent "claude-1"
                                                              :session "sid"
                                                              :awaiting #{"job-1"}
                                                              :deadline-ms 123
                                                              :mode :background
                                                              :released? false}}})
                                 parked-on/ready-inbox-pending? (constantly false)]
                     ((var-get #'http/handle-parked)
                      {:query-string "agent=claude-1&session=sid"} nil))
          body (json/parse-string (:body response) true)]
      (is (= 200 (:status response)))
      (is (= [] (:parked body)))
      (is (false? (:more-pending body))))))

(deftest parked-all-mode-shows-background-without-deferring-finalization
  (testing "mode=all is an operator view, not a change to more-pending semantics"
    (let [response (with-redefs [http/parked-on-enabled? (constantly true)
                                 parked-on/snapshot (fn []
                                                      {:records
                                                       {"bg" {:id "bg"
                                                              :agent "claude-1"
                                                              :session "sid"
                                                              :awaiting #{"job-1"}
                                                              :deadline-ms 123
                                                              :mode :background
                                                              :released? false}}})
                                 parked-on/ready-inbox-pending? (constantly false)]
                     ((var-get #'http/handle-parked)
                      {:query-string "agent=claude-1&session=sid&mode=all"} nil))
          body (json/parse-string (:body response) true)]
      (is (= [{:id "bg"
               :agent "claude-1"
               :session "sid"
               :surface nil
               :awaiting ["job-1"]
               :deadline-ms 123
               :mode "background"}]
             (:parked body)))
      (is (false? (:more-pending body))))))

(deftest parked-bare-operator-view-shows-all-outstanding-parks
  (testing "GET /parked without an agent is the documented global visibility view"
    (let [response (with-redefs [http/parked-on-enabled? (constantly true)
                                 parked-on/snapshot
                                 (fn []
                                   {:records
                                    {"within" {:id "within"
                                               :agent "claude-2"
                                               :session "s2"
                                               :surface "emacs-repl"
                                               :awaiting #{"job-2"}
                                               :deadline-ms 456
                                               :mode :within-turn
                                               :released? false}
                                     "background" {:id "background"
                                                   :agent "codex-3"
                                                   :session "s3"
                                                   :surface "bell"
                                                   :awaiting #{"job-3"}
                                                   :deadline-ms 789
                                                   :mode :background
                                                   :released? false}}})]
                     ((var-get #'http/handle-parked) {} nil))
          body (json/parse-string (:body response) true)]
      (is (= 200 (:status response)))
      (is (= #{["within" "claude-2" "s2" "emacs-repl" "within-turn"]
               ["background" "codex-3" "s3" "bell" "background"]}
             (set (map (juxt :id :agent :session :surface :mode)
                       (:parked body)))))
      (is (true? (:more-pending body))))))

(deftest invoke-job-public-view-exposes-auto-bellback-decision
  (let [decision {:suppressed? true
                  :reason :parked-on
                  :park-id "park-1"}
        view ((var-get #'http/invoke-job-public-view)
              {:job-id "job-1" :state "done" :auto-bellback decision
               :result "private complete response"
               :result-text "private bounded response"})]
    (is (= decision (:auto-bellback view)))
    (is (not (contains? view :result-text)))
    (is (= "private complete response" (:result view)))))

(deftest invoke-job-public-view-preserves-provider-usage-receipt
  (let [usage {:input_tokens 101 :output_tokens 23 :total_tokens 124}
        view ((var-get #'http/invoke-job-public-view)
              {:job-id "job-usage" :state "done" :usage usage
               :total-cost-usd 0.012})]
    (is (= usage (:usage view)))
    (is (= 0.012 (:total-cost-usd view)))))

(deftest invoke-job-public-view-preserves-delivery-observation
  (let [observation {:terminal-job-id "job-1"
                     :delivery-status "delivery-failed"
                     :inbox-file-created? false
                     :registered-push-performed? false
                     :polling-available? true}
        view ((var-get #'http/invoke-job-public-view)
              {:job-id "job-1" :trace/delivery-observation observation})]
    (is (= observation (:trace/delivery-observation view)))))

(deftest terminal-failure-kind-prefers-typed-signals-and-bounds-prose-fallback
  (let [classify #'http/terminal-failure-kind]
    (doseq [kind [:provider/auth :provider/unreachable]]
      (is (= kind (classify {:error {:error/code :invoke-error}
                             :error-data {:error/code kind}}
                            "failed" "invoke-error" "provider refusal"))))
    (is (= :provider/auth
           (classify {:error "Claude Platform request failed (HTTP 401: invalid x-api-key)"}
                     "failed" "invoke-error" nil)))
    (is (= :invoke/failed
           (classify {:error "Claude Platform request failed (HTTP 403: model not permitted)"}
                     "failed" "invoke-error" nil)))
    (is (= :agent-not-found
           (classify {:error {:error/code :agent-not-found}}
                     "failed" "agent-not-found" nil)))
    (is (= :clock/store-busy
           (classify {:error {:error/code :clock/store-busy}}
                     "failed" "invoke-error" "invented")))
    (is (= :clock/store-busy
           (classify {:error {:error/code :store-busy}}
                     "failed" "store-busy" "invented")))
    (is (= :evidence/read-rejected
           (classify {:error {:error/code :futon1b-read-rejected}}
                     "failed" "futon1b-read-rejected" "invented")))
    (is (= :provider/quota
           (classify {:error "invented provider refusal" :error-data {:status 429}}
                     "failed" "invoke-error" "invented")))
    (is (= :provider/quota
           (classify {:error {:error/code :provider/quota
                              :error/message "Claude Platform monthly budget cannot reserve this turn"}}
                     "failed" "quota" "Claude Platform monthly budget cannot reserve this turn"))
        "a typed spending-cap refusal fails over like a 429, with no quota prose")
    (is (= :provider/quota
           (classify {:error "You've hit your usage limit; try later"}
                     "failed" "invoke-error" nil)))
    (is (= :invoke/failed
           (classify {:error "futon1b busy but no typed code"}
                     "failed" "invoke-error" nil))
        "store-busy prose is not a second ingestion parser")
    (is (= :invoke/failed
           (classify {:error {:error/code :invented-failure}}
                     "failed" "invented-failure" "invented")))
    (is (nil? (classify {:ok true :result "done"} "done" nil nil)))
    (is (nil? (classify {:ok true} "deduped" "duplicate-msg-id" nil))
        "a deduped job is a replay, not a failure")
    (doseq [code [:futon1b-read-unavailable :futon1b-read-timeout :futon1b-unreachable
                  :store-unavailable :store-timeout :store-unreachable]]
      (is (= :clock/store-busy
             (classify {:error {:error/code code}} "failed" (name code) "invented"))
          (str code " is futon1b busy, typed")))))

(deftest finalize-persists-failure-kind-on-job-event-and-public-view
  (let [create! (fn [id]
                  (#'http/create-invoke-job-ledger!
                   {:requested-job-id id :agent-id "invented-worker"
                    :prompt "invented prompt" :caller "invented-caller"
                    :surface "test" :mode "brief"}))
        finalize! (fn [id state code message result]
                    (is (#'http/mark-invoke-job-running! id))
                    (with-redefs-fn
                      {#'http/parked-on-notify! (constantly {})
                       #'http/auto-bellback-enabled? (constantly false)
                       #'reg/get-agent (constantly {})
                       #'work-orders/job-terminal! (fn [& _])
                       #'http/note-turn-text! (fn [& _])}
                      (fn []
                        (binding [http/*schedule-work-order-check!* (fn [& _])]
                          (#'http/finalize-invoke-job!
                           id state code message result "invented-session")))))]
    (let [failed-id (create! "failure-kind-failed")]
      (is (finalize! failed-id "failed" "invoke-error" "HTTP 429 invented"
                     {:ok false :error "HTTP 429 invented"}))
      (let [job (#'http/get-invoke-job failed-id)
            event (last (:events job))
            public (#'http/invoke-job-public-view job)]
        (is (= "provider/quota" (:failure-kind job)))
        (is (= "provider/quota" (:failure-kind event)))
        (is (= "provider/quota" (:failure-kind public)))))
    (let [done-id (create! "failure-kind-done")]
      (is (finalize! done-id "done" nil nil {:ok true :result "invented"}))
      (let [job (#'http/get-invoke-job done-id)
            public (#'http/invoke-job-public-view job)]
        (is (nil? (:failure-kind job)))
        (is (nil? (:failure-kind (last (:events job)))))
        (is (nil? (:failure-kind public)))))))

(defn- parse-body
  "Parse the JSON body string from a Ring response."
  [response]
  (json/parse-string (:body response) true))

(deftest missions-can-skip-ancillary-turn-count-scan
  (testing "inventory-only callers do not query live coordination evidence"
    (with-redefs [mcb/build-inventory (fn [] [{:mission/id "M-test"}])
                  mcb/mission-turn-count-telemetry
                  (fn [& _] (throw (ex-info "must not run" {})))]
      (let [response (get-req-with-query (make-handler)
                                         "/api/alpha/missions"
                                         "include-turn-counts=false")
            body (parse-body response)]
        (is (= 200 (:status response)))
        (is (= [{:mission/id "M-test"}] (:missions body)))
        (is (false? (:turn-counts-included? body)))
        (is (nil? (:turn-counts body)))))))

(defn- with-system-properties
  [settings f]
  (let [ks (keys settings)
        old-values (into {}
                         (map (fn [k] [k (System/getProperty k)]))
                         ks)]
    (try
      (doseq [[k v] settings]
        (if (some? v)
          (System/setProperty k v)
          (System/clearProperty k)))
      (f)
      (finally
        (doseq [[k v] old-values]
          (if (some? v)
            (System/setProperty k v)
            (System/clearProperty k)))))))

(defn- with-live-server
  "Run test body against a real local HTTP server (required for async channel paths)."
  [handler f]
  (let [free-port (with-open [ss (java.net.ServerSocket. 0)]
                    (.getLocalPort ss))
        server-info (http/start-server! handler free-port)
        base-url (str "http://localhost:" free-port)]
    (try
      (f base-url)
      (finally
        ((:server server-info))))))

(defn- http-post-json
  "POST JSON to BASE-URL + URI and return a Ring-like response map."
  [base-url uri body-str]
  (let [client (java.net.http.HttpClient/newHttpClient)
        req (-> (java.net.http.HttpRequest/newBuilder
                  (java.net.URI/create (str base-url uri)))
                (.header "Content-Type" "application/json")
                (.POST (java.net.http.HttpRequest$BodyPublishers/ofString body-str))
                (.build))
        resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp)
     :headers {"Content-Type" (some-> (.headers resp)
                                      (.firstValue "content-type")
                                      (.orElse nil))}
     :body (.body resp)}))

(deftest invoke-stream-pushes-live-agent-events-to-client
  (testing "events reported through the registered Agency sink reach the open stream"
    (reg/register-agent!
     {:agent-id {:id/value "codex-stream-push" :id/type :continuity}
      :type :codex
      :invoke-fn
      (fn [_prompt _session-id]
        (reg/update-invoke-activity! "codex-stream-push" "using bash")
        {:result "complete" :session-id "stream-session"})
      :capabilities [:explore :edit]})
    (let [handler (make-handler)]
      (with-redefs [http/repl-through-queue? (constantly true)
                    turn-queue/drainer-v2-enabled? (constantly true)]
        (with-live-server
          handler
          (fn [base-url]
            (let [response (http-post-json
                            base-url
                            "/api/alpha/invoke-stream"
                            (json/generate-string
                             {:agent-id "codex-stream-push"
                              :prompt "show progress"
                              :caller "http-test"}))
                  events (mapv #(json/parse-string % true)
                               (str/split-lines (:body response)))]
              (is (= 200 (:status response)))
              (is (= "started" (:type (first events))))
              (is (= "done" (:type (last events))))
              (is (some #(and (= "invoke.activity" (:type %))
                             (= "using bash" (:activity %)))
                        (butlast (rest events))))
              (is (apply = (map :turn-id events))
                  "every pushed event retains the request's stream identity"))))))))

(deftest invoke-stream-closes-cleanly-when-queue-refuses-input
  (let [handler (make-handler)]
    (with-redefs [http/repl-through-queue? (constantly true)
                  turn-queue/drainer-v2-enabled? (constantly true)
                  turn-queue/accept-async!
                  (fn [_]
                    (throw (ex-info "agent intake is closed"
                                    {:reason :intake-closed})))]
      (with-live-server
        handler
        (fn [base-url]
          (let [response (http-post-json
                          base-url "/api/alpha/invoke-stream"
                          (json/generate-string
                           {:agent-id "codex-closed" :prompt "hello"
                            :caller "joe" :surface "emacs-repl"}))
                events (mapv #(json/parse-string % true)
                             (str/split-lines (:body response)))]
            (is (= 200 (:status response)))
            (is (= ["started" "done"] (mapv :type events)))
            (is (false? (:ok (second events))))
            (is (= "intake-closed" (:error (second events))))))))))

(defn- wait-for-job-state
  "Poll /api/alpha/invoke/jobs/:id until state is terminal or timeout."
  [handler job-id timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (let [resp (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
            parsed (parse-body resp)
            state (get-in parsed [:job :state])]
        (if (or (not (#{"queued" "activating" "running" "overrun" "delivering"}
                       state))
                (>= (System/currentTimeMillis) deadline))
          {:response resp :parsed parsed}
          (do
            (Thread/sleep 20)
            (recur)))))))

(deftest whistle-timeout-returns-pollable-supervised-job
  (testing "strict whistle timeout returns job-id/overrun while the same turn completes"
    (reg/register-agent!
     {:agent-id {:id/value "codex-whistle-overrun" :id/type :continuity}
      :type :codex
      :invoke-fn (fn [_prompt _session-id]
                   (Thread/sleep 120)
                   {:result "late whistle result" :session-id "s-whistle"})
      :capabilities [:explore :edit]})
    (let [handler (make-handler)]
      (with-redefs [http/job-ceiling-ms (constantly 500)
                    turn-queue/drainer-v2-enabled? (constantly false)]
        (with-live-server
          handler
          (fn [base-url]
            (let [response (http-post-json
                            base-url
                            "/api/alpha/whistle"
                            (json/generate-string
                             {:agent-id "codex-whistle-overrun"
                              :prompt "slow question"
                              :timeout-ms 20}))
                  body (parse-body response)
                  job-id (:job-id body)]
              (is (= 504 (:status response)))
              (is (true? (:overrun body)))
              (is (string? job-id))
              (is (= (str "/api/alpha/invoke/jobs/" job-id)
                     (:status-url body)))
              (let [deadline (+ (System/currentTimeMillis) 1000)
                    terminal
                    (loop []
                      (let [job-response (get-req
                                          handler
                                          (str "/api/alpha/invoke/jobs/" job-id))
                            parsed (parse-body job-response)
                            state (get-in parsed [:job :state])]
                        (if (or (= "done" state)
                                (>= (System/currentTimeMillis) deadline))
                          parsed
                          (do (Thread/sleep 10) (recur)))))]
                (is (= "done" (get-in terminal [:job :state])))
                (is (= "late whistle result"
                       (get-in terminal [:job :result-summary])))
                (is (= :idle
                       (:agent/status
                        (reg/get-agent "codex-whistle-overrun"))))))))))))

(defn- with-temp-dir
  [f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "futon3c-http-test-"
                                                               (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (f dir)
      (finally
        (doseq [file (reverse (file-seq dir))]
          (.delete ^java.io.File file))))))

(defn- write-corpus!
  [dir corpus-name entries]
  (spit (io/file dir (str corpus-name ".edn")) (pr-str entries)))

;; =============================================================================
;; Mission sync endpoint
;; =============================================================================

(deftest mc-sync-mission-pushes-versioned-snapshot
  (testing "POST /api/alpha/mc/sync-mission parses and stores a mission snapshot"
    (with-temp-dir
      (fn [dir]
        (let [missions-dir (io/file dir "holes" "missions")
              path (io/file missions-dir "M-sample.md")
              _ (.mkdirs missions-dir)
              _ (spit path (str "# Mission: Sample\n\n"
                                "**Date:** 2026-04-29\n"
                                "**Status:** IDENTIFY\n"))
              handler (make-handler {:evidence-store estore/!store})
              body (json/generate-string {"path" (.getAbsolutePath path)
                                          "repo" "futonz"})
              response (post handler "/api/alpha/mc/sync-mission" body)
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "sample" (get-in parsed [:mission :mission/id])))
          (is (= "futonz" (get-in parsed [:mission :mission/repo])))
          (is (string? (:evidence/id parsed)))
          (is (true? (:created parsed))))))))

;; =============================================================================
;; POST /dispatch tests
;; =============================================================================

(deftest dispatch-valid-json-returns-receipt
  (testing "POST /dispatch with valid coordination message → 200 + receipt"
    (register-mock-agent! "claude-1" :claude)
    (let [handler (make-handler)
          body (json/generate-string {"msg_id" "msg-1"
                                      "payload" {"type" "standup"}
                                      "from" "claude-1"
                                      "to" "claude-1"})
          response (post handler "/dispatch" body)]
      (is (= 200 (:status response)))
      (is (= "application/json" (get-in response [:headers "Content-Type"])))
      ;; Body is a rendered receipt JSON (double-encoded as string)
      ;; render-receipt returns a JSON string, which json-response passes through
      (let [receipt (if (string? (:body response))
                      (json/parse-string (:body response) true)
                      (:body response))]
        (is (= "msg-1" (:msg_id receipt)))
        (is (true? (:delivered receipt)))))))

(deftest dispatch-bad-json-returns-400
  (testing "POST /dispatch with malformed JSON → 400"
    (let [handler (make-handler)
          response (post handler "/dispatch" "{bad json")]
      (is (= 400 (:status response)))
      (is (= "application/json" (get-in response [:headers "Content-Type"]))))))

(deftest dispatch-unknown-agent-returns-404
  (testing "POST /dispatch to unknown agent → 404"
    (let [handler (make-handler)
          body (json/generate-string {"msg_id" "msg-2"
                                      "payload" "hello"
                                      "from" "claude-1"
                                      "to" "ghost-agent"})
          response (post handler "/dispatch" body)]
      (is (= 404 (:status response))))))

(deftest dispatch-missing-body-returns-400
  (testing "POST /dispatch with empty body → 400"
    (let [handler (make-handler)
          response (post handler "/dispatch" "")]
      (is (= 400 (:status response))))))

(deftest dispatch-action-message-through-classify
  (testing "POST /dispatch with action payload → classified as :action"
    (register-mock-agent! "claude-1" :claude)
    (let [handler (make-handler)
          body (json/generate-string {"msg_id" "msg-3"
                                      "payload" "implement feature X"
                                      "from" "claude-1"
                                      "to" "claude-1"})
          response (post handler "/dispatch" body)]
      ;; Action message without peripheral-config falls back to direct invoke
      (is (= 200 (:status response))))))

;; =============================================================================
;; POST /presence tests
;; =============================================================================

(deftest presence-valid-with-readiness-returns-200
  (testing "POST /presence with readiness metadata → 200 + presence record"
    (let [handler (make-handler)
          body (json/generate-string {"agent_id" "claude-1"
                                      "transport" "websocket"
                                      "metadata" {"ready" true}})
          response (post handler "/presence" body)]
      (is (= 200 (:status response)))
      (let [parsed (parse-body response)]
        (is (= "presence" (:type parsed)))
        (is (true? (:ready parsed)))))))

(deftest presence-without-readiness-returns-error
  (testing "POST /presence without ready metadata → error (not-ready)"
    (let [handler (make-handler)
          body (json/generate-string {"agent_id" "claude-1"
                                      "transport" "websocket"})
          response (post handler "/presence" body)]
      (is (= 403 (:status response))))))

(deftest presence-unknown-agent-returns-404
  (testing "POST /presence with unknown agent → 404"
    (let [handler (make-handler)
          body (json/generate-string {"agent_id" "ghost-agent"
                                      "transport" "http"
                                      "metadata" {"ready" true}})
          response (post handler "/presence" body)]
      (is (= 404 (:status response))))))

;; =============================================================================
;; GET /session/:id tests
;; =============================================================================

(deftest get-session-existing-returns-200
  (testing "GET /session/:id for existing session → 200"
    ;; First create a session via dispatch
    (register-mock-agent! "claude-1" :claude)
    (let [handler (make-handler)
          ;; Dispatch a message to create a session via persist
          body (json/generate-string {"msg_id" "msg-s1"
                                      "payload" {"type" "standup"}
                                      "from" "claude-1"
                                      "to" "claude-1"})
          dispatch-response (post handler "/dispatch" body)]
      (is (= 200 (:status dispatch-response)))
      ;; Now manually create a session since direct-invoke doesn't persist
      (let [receipt (fix/make-dispatch-receipt {:receipt/msg-id "msg-s1"})
            _ (persist/persist-session! receipt {:session/id "sess-test-1"})
            session-response (get-req handler "/session/sess-test-1")]
        (is (= 200 (:status session-response)))
        (let [parsed (parse-body session-response)]
          (is (= "sess-test-1" (:session_id parsed))))))))

(deftest get-session-missing-returns-404
  (testing "GET /session/:id for missing session → 404"
    (let [handler (make-handler)
          response (get-req handler "/session/sess-nonexistent")]
      (is (= 404 (:status response))))))

;; =============================================================================
;; GET /api/alpha/agents/:id tests
;; =============================================================================

(deftest agent-get-returns-registered-agent
  (testing "GET /api/alpha/agents/:id returns agent details"
    (let [handler (make-handler)
          register-body (json/generate-string {"agent-id" "test-agent-1"
                                               "type" "codex"})
          register-response (post handler "/api/alpha/agents" register-body)
          response (get-req handler "/api/alpha/agents/test-agent-1")
          parsed (parse-body response)]
      (is (= 201 (:status register-response)))
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= "test-agent-1" (:agent-id parsed)))
      (is (= "test-agent-1" (get-in parsed [:agent :id :id/value])))
      (is (= "codex" (get-in parsed [:agent :type]))))))

(deftest agent-get-returns-404-for-unknown
  (testing "GET /api/alpha/agents/:id returns 404 for unknown agent"
    (let [handler (make-handler)
          response (get-req handler "/api/alpha/agents/nonexistent")
          parsed (parse-body response)]
      (is (= 404 (:status response)))
      (is (false? (:ok parsed)))
      (is (= "Agent not found: nonexistent" (:error parsed))))))

(deftest delete-agent-deregisters
  (testing "DELETE /api/alpha/agents/:id deregisters and subsequent GET returns 404"
    (let [handler (make-handler)
          register-body (json/generate-string {"agent-id" "delete-agent-1"
                                               "type" "codex"})
          register-response (post handler "/api/alpha/agents" register-body)
          delete-response (delete-req handler "/api/alpha/agents/delete-agent-1")
          delete-parsed (parse-body delete-response)
          get-response (get-req handler "/api/alpha/agents/delete-agent-1")
          get-parsed (parse-body get-response)]
      (is (= 201 (:status register-response)))
      (is (= 200 (:status delete-response)))
      (is (true? (:ok delete-parsed)))
      (is (= "delete-agent-1" (:agent-id delete-parsed)))
      (is (true? (:deregistered delete-parsed)))
      (is (= 404 (:status get-response)))
      (is (false? (:ok get-parsed)))
      (is (= "Agent not found: delete-agent-1" (:error get-parsed))))))

(deftest delete-unknown-agent-returns-404
  (testing "DELETE /api/alpha/agents/nonexistent returns 404"
    (let [handler (make-handler)
          response (delete-req handler "/api/alpha/agents/nonexistent")
          parsed (parse-body response)]
      (is (= 404 (:status response)))
      (is (false? (:ok parsed)))
      (is (= "Agent not found: nonexistent" (:error parsed))))))

(deftest agent-register-ws-bridge-opt-in
  (testing "POST /api/alpha/agents with ws-bridge=true registers without local invoke-fn"
    (let [handler (make-handler)
          register-body (json/generate-string {"agent-id" "bridge-agent-1"
                                               "type" "codex"
                                               "ws-bridge" true})
          invoke-body (json/generate-string {"agent-id" "bridge-agent-1"
                                             "prompt" "hello"})]
      (with-live-server
        handler
        (fn [base-url]
          (let [register-response (http-post-json base-url "/api/alpha/agents" register-body)
                register-parsed (parse-body register-response)
                invoke-response (http-post-json base-url "/api/alpha/invoke" invoke-body)
                invoke-parsed (parse-body invoke-response)
                live (reg/get-agent {:id/value "bridge-agent-1" :id/type :continuity})]
            (is (= 201 (:status register-response)))
            (is (true? (:ok register-parsed)))
            (is (true? (:ws-bridge register-parsed)))
            (is (nil? (:agent/invoke-fn live)) "ws-bridge registration should use WS invoke fallback")
            (is (= 502 (:status invoke-response)))
            (is (false? (:ok invoke-parsed)))
            (is (= "invoke-error" (:error invoke-parsed)))))))))

(deftest agent-get-resolves-local-area-code-alias
  (testing "GET /api/alpha/agents/:id resolves this site's qualified alias"
    (let [handler (make-handler)
          old-site (System/getProperty "FUTON3C_SITE")]
      (try
        (System/setProperty "FUTON3C_SITE" "ams")
        (register-mock-agent! "zai-1" :zai)
        (let [response (get-req handler "/api/alpha/agents/ams-zai-1")
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "ams-zai-1" (:agent-id parsed)))
          (is (= "zai" (get-in parsed [:agent :type]))))
        (let [response (post handler "/api/alpha/invoke"
                             (json/generate-string
                              {"agent-id" "ams-zai-1" "prompt" "hello"}))
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "ok" (:result parsed))))
        (finally
          (if old-site
            (System/setProperty "FUTON3C_SITE" old-site)
            (System/clearProperty "FUTON3C_SITE")))))))

(deftest qualified-local-job-counts-project-onto-canonical-agent
  (testing "a job addressed through this site's area code keeps the one local roster row live"
    (let [old-site (System/getProperty "FUTON3C_SITE")]
      (try
        (System/setProperty "FUTON3C_SITE" "ams")
        (register-mock-agent! "zai-1" :zai)
        (let [job-id ((var-get #'http/create-invoke-job!)
                      {:agent-id "ams-zai-1"
                       :prompt "prove it"
                       :caller "apm-driver"
                       :surface "bell"})]
          ((var-get #'http/mark-invoke-job-running!) job-id)
          (let [counts (http/active-invoke-job-counts)]
            (is (= {:queued-jobs 0
                    :running-jobs 1
                    :nonterminal-jobs 1}
                   (get counts "zai-1")))
            (is (nil? (get counts "ams-zai-1"))))
          (let [info (get-in (reg/registry-status) [:agents "zai-1"])]
            (is (= :invoking (:status info)))
            (is (= 1 (:running-jobs info)))
            (is (= 1 (:nonterminal-jobs info)))))
        (finally
          (if old-site
            (System/setProperty "FUTON3C_SITE" old-site)
            (System/clearProperty "FUTON3C_SITE")))))))

(deftest proxy-runtime-refresh-is-published
  (testing "an HTTP federation update is projected to HUDs and downstream uplinks"
    (let [published (atom 0)
          handler (make-handler)]
      (with-redefs [federation/register-proxy-agent!
                    (fn [_origin _agent _info]
                      {:ok true :agent-id "ams-zai-1" :action :updated})
                    reg/publish-agents-status!
                    (fn [] (swap! published inc) {:ok true :count 1})]
        (let [response (post handler "/api/alpha/agents"
                             (json/generate-string
                              {"agent-id" "zai-1"
                               "type" "zai"
                               "origin-url" "http://ams.invalid:7070"
                               "proxy" true
                               "home-site" "ams"
                               "status" "invoking"}))]
          (is (= 200 (:status response)))
          (is (= 1 @published)))))))

(deftest agent-auto-register-seeds-session-id
  (testing "POST /api/alpha/agents/auto seeds session continuity at registration time"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-session-id-claude-1")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-auto-http-register"
          body (json/generate-string {"type" "claude"
                                      "session-id" sid})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (let [response (post handler "/api/alpha/agents/auto" body)
              parsed (parse-body response)
              agent (reg/get-agent "claude-1")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "claude-1" (:agent-id parsed)))
          (is (= sid (:session-id parsed)))
          (is (= sid (:agent/session-id agent)))
          (is (= sid (some-> session-file slurp str/trim))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest agent-auto-register-fresh-ignores-stale-file
  (testing "POST /api/alpha/agents/auto with no session-id deletes stale session file (I-1)"
    ;; Regression: a stale /tmp/futon-session-id-<aid> from a prior
    ;; incarnation of this agent-id must not be silently adopted as the
    ;; new agent's session. Otherwise two agents can share one session
    ;; (observed: claude-3 and claude-6 both resuming 14459c97...).
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-session-id-claude-1")
          backup (when (.exists session-file) (slurp session-file))
          stale-sid "stale-from-prior-incarnation"
          body (json/generate-string {"type" "claude"})]
      (try
        (spit session-file stale-sid)
        (let [response (post handler "/api/alpha/agents/auto" body)
              parsed (parse-body response)
              agent (reg/get-agent "claude-1")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "claude-1" (:agent-id parsed)))
          (is (nil? (:session-id parsed))
              "fresh lane must not echo back a session-id")
          (is (nil? (:agent/session-id agent))
              "fresh lane must not inherit the stale file's session-id")
          (is (not (.exists session-file))
              "stale session file must be deleted on fresh registration"))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest repeated-sessionless-auto-register-mints-distinct-zai-seats
  (testing "a fresh invoke-ready seat is not mistaken for a reclaimable ghost"
    (let [handler (make-handler {:evidence-store (atom {:entries {} :order []})})
          body (json/generate-string {"type" "zai"})
          first-response (post handler "/api/alpha/agents/auto" body)
          second-response (post handler "/api/alpha/agents/auto" body)
          first-body (parse-body first-response)
          second-body (parse-body second-response)]
      (is (= 201 (:status first-response)))
      (is (= 201 (:status second-response)))
      (is (= "zai-1" (:agent-id first-body)))
      (is (= "zai-2" (:agent-id second-body)))
      (is (fn? (:agent/invoke-fn (reg/get-agent "zai-1"))))
      (is (fn? (:agent/invoke-fn (reg/get-agent "zai-2")))))))

(deftest codex-auto-register-seeds-session-id
  (testing "POST /api/alpha/agents/auto creates a fresh codex lane with its own session file"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-codex-session-id-codex-1")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-auto-codex-register"
          cwd "/home/joe/code"
          body (json/generate-string {"type" "codex"
                                      "session-id" sid
                                      "cwd" cwd})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (let [response (post handler "/api/alpha/agents/auto" body)
              parsed (parse-body response)
              agent (reg/get-agent "codex-1")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "codex-1" (:agent-id parsed)))
          (is (= sid (:session-id parsed)))
          (is (= (.getPath session-file) (:session-file parsed)))
          (is (= cwd (:cwd parsed)))
          (is (= sid (:agent/session-id agent)))
          (is (= true (get-in agent [:agent/metadata :require-execution?])))
          (is (= sid (some-> session-file slurp str/trim)))
          (is (fn? (:agent/invoke-fn agent))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest codex-auto-register-reclaims-unreachable-remote-placeholder
  (testing "POST /api/alpha/agents/auto reuses stale remote codex-1 instead of allocating codex-2"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-codex-session-id-codex-1")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-auto-codex-reclaim"
          cwd "/home/joe/code"
          body (json/generate-string {"type" "codex"
                                      "session-id" sid
                                      "cwd" cwd})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (reg/register-agent!
         {:agent-id {:id/value "codex-1" :id/type :continuity}
          :type :codex
          :invoke-fn nil
          :capabilities [:edit :test :coordination/execute]
          :metadata {:remote? true
                     :note "unreachable remote placeholder"}})
        (let [response (post handler "/api/alpha/agents/auto" body)
              parsed (parse-body response)
              agent (reg/get-agent "codex-1")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "codex-1" (:agent-id parsed)))
          (is (nil? (reg/get-agent "codex-2"))
              "reclaiming codex-1 avoids minting a confusing extra lane")
          (is (= sid (:agent/session-id agent)))
          (is (fn? (:agent/invoke-fn agent)))
          (is (= true (get-in agent [:agent/metadata :auto-registered?])))
          (is (nil? (get-in agent [:agent/metadata :remote?]))
              "local registration must clear stale remote metadata")
          (is (= sid (some-> session-file slurp str/trim))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest zai-auto-register-seeds-session-id
  (testing "POST /api/alpha/agents/auto creates a fresh zai lane with its own session file"
    (let [handler (make-handler {:evidence-store (atom {:entries {} :order []})})
          session-file (io/file "/tmp/futon-zai-session-id-zai-1")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-auto-zai-register"
          cwd "/home/joe/code"
          body (json/generate-string {"type" "zai"
                                      "session-id" sid
                                      "cwd" cwd
                                      "memory-domain" "mathematics"})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (let [response (post handler "/api/alpha/agents/auto" body)
              parsed (parse-body response)
              agent (reg/get-agent "zai-1")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "zai-1" (:agent-id parsed)))
          (is (= sid (:session-id parsed)))
          (is (= (.getPath session-file) (:session-file parsed)))
          (is (= cwd (:cwd parsed)))
          (is (= "mathematics" (:memory-domain parsed)))
          (is (= :zai (:agent/type agent)))
          (is (= :mathematics
                 (get-in agent [:agent/metadata :memory-domain])))
          (is (fn? (:agent/invoke-fn agent)))
          (is (= sid (:agent/session-id agent)))
          (is (= sid (some-> session-file slurp str/trim))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest agent-restore-registers-codex-exact-identity
  (testing "POST /api/alpha/agents/restore recreates an exact codex identity"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-codex-session-id-codex-99")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-restore-codex-99"
          cwd "/home/joe/code"
          body (json/generate-string {"agent-id" "codex-99"
                                      "type" "codex"
                                      "session-id" sid
                                      "session-file" (.getPath session-file)
                                      "cwd" cwd})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (let [response (post handler "/api/alpha/agents/restore" body)
              parsed (parse-body response)
              agent (reg/get-agent "codex-99")]
          (is (= 201 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "registered" (:action parsed)))
          (is (= "codex-99" (:agent-id parsed)))
          (is (= sid (:session-id parsed)))
          (is (= (.getPath session-file) (:session-file parsed)))
          (is (= cwd (:cwd parsed)))
          (is (= sid (:agent/session-id agent)))
          (is (= true (get-in agent [:agent/metadata :require-execution?])))
          (is (= cwd (get-in agent [:agent/metadata :cwd])))
          (is (= sid (some-> session-file slurp str/trim)))
          (is (fn? (:agent/invoke-fn agent))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest agent-restore-registers-non-invokable-war-machine-apparatus
  (testing "persistent :wm records restore without manufacturing an invoke path"
    (let [handler (make-handler)
          body (json/generate-string
                {"agent-id" "war-machine"
                 "type" "wm"
                 "cwd" "/home/joe/code/futon2"
                 "metadata" {"apparatus?" true}})
          response (post handler "/api/alpha/agents/restore" body)
          parsed (parse-body response)
          agent (reg/get-agent "war-machine")
          refusal (reg/invoke-agent! "war-machine" "should refuse" nil)]
      (is (= 201 (:status response)))
      (is (true? (:ok parsed)))
      (is (= :wm (:agent/type agent)))
      (is (nil? (:agent/invoke-fn agent)))
      (is (= true (get-in agent [:agent/metadata :apparatus?])))
      (is (= "/home/joe/code/futon2"
             (get-in agent [:agent/metadata :cwd])))
      (is (false? (:ok refusal)))
      (is (= :invoke-error (get-in refusal [:error :error/code]))))))

(deftest agent-restore-clears-stale-remote-metadata
  (testing "POST /api/alpha/agents/restore makes a local lane stop displaying as remote"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-codex-session-id-codex-1")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-restore-local-codex-1"
          body (json/generate-string {"agent-id" "codex-1"
                                      "type" "codex"
                                      "session-id" sid
                                      "session-file" (.getPath session-file)
                                      "cwd" "/home/joe/code"})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (reg/register-agent!
         {:agent-id {:id/value "codex-1" :id/type :continuity}
          :type :codex
          :invoke-fn nil
          :capabilities [:edit :test :coordination/execute]
          :metadata {:remote? true
                     :remote-proxy? true
                     :origin-url "http://linode.invalid:7070"
                     :note "stale remote placeholder"}})
        (let [response (post handler "/api/alpha/agents/restore" body)
              parsed (parse-body response)
              agent (reg/get-agent "codex-1")]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "updated" (:action parsed)))
          (is (= sid (:agent/session-id agent)))
          (is (fn? (:agent/invoke-fn agent)))
          (is (nil? (get-in agent [:agent/metadata :remote?])))
          (is (nil? (get-in agent [:agent/metadata :remote-proxy?])))
          (is (nil? (get-in agent [:agent/metadata :origin-url])))
          (is (nil? (get-in agent [:agent/metadata :note]))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest agent-restore-existing-preserves-session-id-when-omitted
  (testing "POST /api/alpha/agents/restore refreshes invoke-fn without clearing session-id"
    (let [handler (make-handler)
          session-file (io/file "/tmp/futon-session-id-claude-88")
          backup (when (.exists session-file) (slurp session-file))
          sid "sess-restore-claude-88"
          initial-body (json/generate-string {"agent-id" "claude-88"
                                              "type" "claude"
                                              "session-id" sid
                                              "session-file" (.getPath session-file)
                                              "cwd" "/home/joe/code"})
          refresh-body (json/generate-string {"agent-id" "claude-88"
                                              "type" "claude"
                                              "session-file" (.getPath session-file)
                                              "cwd" "/home/joe/code/futon3c"})]
      (try
        (when (.exists session-file)
          (.delete session-file))
        (let [initial-response (post handler "/api/alpha/agents/restore" initial-body)
              _ (spit session-file "stale-session-from-before-restart")
              refresh-response (post handler "/api/alpha/agents/restore" refresh-body)
              parsed (parse-body refresh-response)
              agent (reg/get-agent "claude-88")]
          (is (= 201 (:status initial-response)))
          (is (= 200 (:status refresh-response)))
          (is (true? (:ok parsed)))
          (is (= "updated" (:action parsed)))
          (is (= sid (:session-id parsed)))
          (is (= sid (:agent/session-id agent)))
          (is (= sid (some-> session-file slurp str/trim)))
          (is (= "/home/joe/code/futon3c"
                 (get-in agent [:agent/metadata :cwd]))))
        (finally
          (if (some? backup)
            (spit session-file backup)
            (when (.exists session-file)
              (.delete session-file))))))))

(deftest agent-restore-uses-claude-session-cwd
  (testing "POST /api/alpha/agents/restore uses Claude transcript cwd over caller cwd"
    (let [handler (make-handler)
          projects-root (doto (io/file (System/getProperty "java.io.tmpdir")
                                       (str "claude-projects-" (java.util.UUID/randomUUID)))
                          (.mkdirs))
          transcript-dir (doto (io/file projects-root "-home-joe-code")
                           (.mkdirs))
          session-file (java.io.File/createTempFile "futon3c-http-claude-cwd-" ".sid")
          transcript-session "sess-restore-claude-cwd"
          transcript-cwd "/home/joe/code"
          wrong-cwd "/home/joe/code/futon5a/essays/ukrn-open-research-training-plos-one"
          transcript-file (io/file transcript-dir (str transcript-session ".jsonl"))
          original-claude-session-cwd (var-get #'futon3c.transport.http/claude-session-cwd)
          body (json/generate-string {"agent-id" "claude-cwd"
                                      "type" "claude"
                                      "session-id" transcript-session
                                      "session-file" (.getPath session-file)
                                      "cwd" wrong-cwd})]
      (try
        (spit transcript-file
              (json/generate-string {:type "user"
                                     :sessionId transcript-session
                                     :cwd transcript-cwd}))
        (with-redefs [futon3c.transport.http/claude-session-cwd
                      (fn
                        ([session-id]
                         (original-claude-session-cwd projects-root session-id))
                        ([root session-id]
                         (original-claude-session-cwd root session-id)))]
          (let [response (post handler "/api/alpha/agents/restore" body)
                parsed (parse-body response)
                agent (reg/get-agent "claude-cwd")]
            (is (= 201 (:status response)))
            (is (true? (:ok parsed)))
            (is (= transcript-cwd (:cwd parsed)))
            (is (= transcript-cwd (get-in agent [:agent/metadata :cwd])))))
        (finally
          (when (.exists session-file)
            (.delete session-file))
          (doseq [f (reverse (file-seq projects-root))]
            (.delete f)))))))

(deftest agent-reset-session-clears-backing-continuity
  (testing "POST /api/alpha/agents/:id/reset-session clears registry and backing session state"
    (let [handler (make-handler)
          session-file (java.io.File/createTempFile "futon3c-http-reset-" ".sid")
          sid-atom (atom "sess-http-reset")]
      (try
        (spit session-file "sess-http-reset")
        (reg/register-agent!
         {:agent-id {:id/value "codex-reset" :id/type :continuity}
          :type :codex
          :invoke-fn (fn [_ _] {:result "ok"})
          :capabilities [:edit]
          :session-id "sess-http-reset"
          :session-reset-fn (fn []
                              (reset! sid-atom nil)
                              (when (.exists session-file)
                                (.delete session-file))
                              {:ok true})})
        (let [response (post handler "/api/alpha/agents/codex-reset/reset-session" "{}")
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "sess-http-reset" (:old-session-id parsed)))
          (is (nil? @sid-atom))
          (is (false? (.exists session-file)))
          (is (nil? (:session-id (get-in (reg/registry-status) [:agents "codex-reset"])))))
        (finally
          (when (.exists session-file)
            (.delete session-file)))))))

(deftest agent-compact-maps-pouch-control-statuses
  (let [handler (make-handler)
        result {:ok true :compact-result "success"}]
    (with-redefs [agent-pouch/snapshot (constantly {"claude-compact" {:alive? true}})
                  agent-pouch/compact-pouch! (fn [agent-id opts]
                                               (is (= "claude-compact" agent-id))
                                               (is (= {:wait? true} opts))
                                               result)
                  turn-queue/accept-async!
                  (fn [entry]
                    (let [waiter (promise)]
                      (deliver waiter ((:process-fn entry) entry))
                      {:status :queued :entry entry :waiter waiter}))]
      (let [response (post handler "/api/alpha/agents/claude-compact/compact" "{}")]
        (is (= 200 (:status response)))
        (is (= (assoc result :path "warm") (parse-body response)))))))

(deftest agent-compact-cold-path-refuses-only-unknown-agent
  (let [handler (make-handler)]
    (with-redefs [agent-pouch/snapshot (constantly {})
                  reg/get-agent (constantly nil)]
      (let [response (post handler "/api/alpha/agents/missing/compact" "{}")]
        (is (= 404 (:status response)))
        (is (= {:ok false :error "no local agent"} (parse-body response)))))
    (with-redefs [agent-pouch/snapshot (constantly {})
                  reg/get-agent (constantly {:agent/invoke-fn identity
                                             :running-jobs 1 :queued-jobs 0})
                  turn-queue/accept-async!
                  (fn [entry] {:status :queued :entry entry :waiter (promise)})]
      (let [response (post handler "/api/alpha/agents/claude-busy/compact" "{}")]
        (is (= 202 (:status response)))
        (is (true? (:queued (parse-body response))))
        (is (string? (:turn-id (parse-body response))))))))

(deftest agent-compact-cold-path-queues-literal-control-and-returns-outcome
  (let [handler (make-handler)
        invoked (atom nil)
        queued (atom nil)
        invoke-fn (fn [prompt session-id]
                    (reset! invoked [prompt session-id
                                     turn-queue/*drained-by-outer*
                                     turn-queue/*turn-id*])
                    {:compact-result "failed"
                     :compact-error "Not enough messages to compact."
                     :session-id session-id
                     :usage {:input_tokens 10}
                     :total-cost-usd 0.0})]
    (with-redefs [agent-pouch/snapshot (constantly {})
                  agent-pouch/compact-pouch! (constantly {:ok false :error "no warm pouch"})
                  reg/get-agent (constantly {:agent/invoke-fn invoke-fn
                                             :agent/session-id "sid-cold"
                                             :running-jobs 0 :queued-jobs 0})
                  turn-queue/accept-async!
                  (fn [entry]
                    (reset! queued entry)
                    (let [waiter (promise)]
                      (deliver waiter ((:process-fn entry) entry))
                      {:status :queued :entry entry :waiter waiter}))]
      (let [response (post handler "/api/alpha/agents/claude-cold/compact" "{}")
            parsed (parse-body response)]
        (is (= 200 (:status response)))
        (is (= ["/compact" "sid-cold" true (:id @queued)] @invoked))
        (is (= "/compact" (:prompt @queued)))
        (is (= {:ok false
                :compact-result "failed"
                :compact-error "Not enough messages to compact."
                :session-id "sid-cold"
                :usage {:input_tokens 10}
                :total-cost-usd 0.0
                :path "cold"}
               parsed))))))

(defn- with-isolated-turn-queue [f]
  (let [root (Files/createTempDirectory
              "compact-turn-queue-" (make-array FileAttribute 0))
        store-path (str (.resolve root "queue-state.edn"))]
    (try
      (with-redefs-fn {#'turn-queue/queue-store-path (constantly store-path)}
        (fn []
          (turn-queue/clear!)
          (try (f) (finally (turn-queue/clear!)))))
      (finally (delete-temp-tree! root)))))

(deftest agent-compact-queues-behind-draining-repl-and-dedupes
  (with-isolated-turn-queue
    (fn []
      (let [handler (make-handler)
            release-first (promise)
            compacted (promise)
            first-turn (turn-queue/accept-async!
                        {:id "repl-claude-compact-live-shape"
                         :msg-id "repl-claude-compact-live-shape"
                         :to "claude-compact-live-shape" :from "joe"
                         :surface "emacs-repl" :prompt "long turn"
                         :process-fn (fn [_] @release-first)})]
        (loop [deadline (+ (System/currentTimeMillis) 2000)]
          (when (and (not (contains? (:draining (turn-queue/snapshot))
                                     "claude-compact-live-shape"))
                     (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10)
            (recur deadline)))
        (turn-queue/accept-async!
         {:id "repl-queued-behind-live-turn" :msg-id "repl-queued-behind-live-turn"
          :to "claude-compact-live-shape" :from "joe" :surface "emacs-repl"
          :prompt "queued repl" :process-fn (fn [_] {:result "repl done"})})
        (with-redefs [agent-pouch/snapshot (constantly {})
                      agent-pouch/compact-pouch! (constantly {:ok false :error "no warm pouch"})
                      reg/get-agent (constantly
                                     {:agent/invoke-fn
                                      (fn [prompt session-id]
                                        (deliver compacted [prompt session-id])
                                        {:compact-result "success" :session-id session-id})
                                      :agent/session-id "retained-session"})]
          (let [first-response (parse-body
                                (post handler
                                      "/api/alpha/agents/claude-compact-live-shape/compact" "{}"))
                depth-before-second (count (get-in (turn-queue/snapshot)
                                                   [:queues "claude-compact-live-shape"]))
                second-response (parse-body
                                 (post handler
                                       "/api/alpha/agents/claude-compact-live-shape/compact" "{}"))]
            (is (true? (:queued first-response)))
            (is (= 1 (:ahead first-response)) "waiting turns only")
            (is (true? (:draining first-response)) "the running turn is reported apart")
            (is (= "queued" (:state (parse-body
                                     (get-req handler
                                              (str "/api/alpha/agents/claude-compact-live-shape/compact/"
                                                   (:turn-id first-response)))))))
            (is (true? (:deduped second-response)))
            (is (= (:turn-id first-response) (:turn-id second-response)))
            (is (= depth-before-second
                   (count (get-in (turn-queue/snapshot)
                                  [:queues "claude-compact-live-shape"]))))
            (deliver release-first {:result "first done"})
            (is (= ["/compact" "retained-session"] (deref compacted 2000 nil)))
            ;; The entry turns terminal only after the compact's finally (heartbeat
            ;; stop, idle reset), so wait for it rather than race it.
            (is (= :processed
                   (loop [deadline (+ (System/currentTimeMillis) 2000)]
                     (let [status (get-in (turn-queue/snapshot)
                                          [:entries (:turn-id first-response) :status])]
                       (if (or (= :processed status)
                               (> (System/currentTimeMillis) deadline))
                         status
                         (do (Thread/sleep 10) (recur deadline)))))))
            (let [status (parse-body
                          (get-req handler
                                   (str "/api/alpha/agents/claude-compact-live-shape/compact/"
                                        (:turn-id first-response))))]
              (is (= "done" (:state status)))
              (is (= {:ok true :compact-result "success" :path "cold"}
                     (select-keys (:outcome status) [:ok :compact-result :path]))))
            (is (= "unknown" (:state (parse-body
                                      (get-req handler
                                               "/api/alpha/agents/claude-compact-live-shape/compact/compact-nope")))))
            @(:waiter first-turn)))))))

(deftest agent-compact-dedupes-running-compact-and-returns-clean-outcome
  ;; pop-next! takes an entry off :queues as it starts, so a POST while a
  ;; compact is executing must still find it (claude-16 review, 2026-09-12).
  (with-isolated-turn-queue
    (fn []
      (let [handler (make-handler)
            aid "claude-compact-running"
            url (str "/api/alpha/agents/" aid "/compact")
            started (promise)
            release (promise)]
        (with-redefs [agent-pouch/snapshot (constantly {})
                      agent-pouch/compact-pouch! (constantly {:ok false :error "no warm pouch"})
                      reg/get-agent (constantly
                                     {:agent/invoke-fn
                                      (fn [_prompt session-id]
                                        (deliver started true)
                                        @release
                                        {:compact-result "success" :session-id session-id})
                                      :agent/session-id "sid-running"})]
          (let [first-post (future (post handler url "{}"))]
            (is (true? (deref started 2000 false)))
            (let [second-response (parse-body (post handler url "{}"))
                  running-id (:turn-id second-response)]
              (is (true? (:deduped second-response)))
              (is (= "compact-control"
                     (get-in (turn-queue/snapshot) [:entries running-id :from])))
              (is (empty? (get-in (turn-queue/snapshot) [:queues aid])))
              (deliver release true)
              (let [response (deref first-post 2000 nil)
                    body (parse-body response)]
                (is (= 200 (:status response)))
                (is (= "success" (:compact-result body)))
                (is (= "cold" (:path body)))
                ;; mark-terminal! decorates the waiter value with the queue entry.
                (is (not-any? #(.contains (str %) "turn-queue") (keys body)))))))))))

(deftest agent-compact-shows-as-activity-while-it-runs
  ;; voxterm's chip reads roster status + invoke-activity-at on a 120 s window;
  ;; a compaction must read as activity throughout and end idle (Joe, 2026-09-12).
  (let [handler (make-handler)
        calls (atom [])
        seen-at-invoke (promise)]
    (with-redefs-fn {#'http/compact-heartbeat-ms 20}
      (fn []
        (with-redefs [agent-pouch/snapshot (constantly {})
                      agent-pouch/compact-pouch! (constantly {:ok false :error "no warm pouch"})
                      reg/update-invoke-activity! (fn [aid activity]
                                                    (swap! calls conj [:activity aid activity]))
                      reg/mark-agent-idle! (fn [aid] (swap! calls conj [:idle aid]) true)
                      reg/get-agent (constantly
                                     {:agent/invoke-fn
                                      (fn [_prompt session-id]
                                        (deliver seen-at-invoke @calls)
                                        (Thread/sleep 150)
                                        {:compact-result "success" :session-id session-id})
                                      :agent/session-id "sid-chip"
                                      :running-jobs 0 :queued-jobs 0})
                      turn-queue/accept-async!
                      (fn [entry]
                        (let [waiter (promise)]
                          (deliver waiter ((:process-fn entry) entry))
                          {:status :queued :entry entry :waiter waiter}))]
          (let [response (post handler "/api/alpha/agents/claude-chip/compact" "{}")
                log @calls]
            (is (= 200 (:status response)))
            (is (= [[:activity "claude-chip" "compacting context"]] @seen-at-invoke)
                "stamped before the compaction starts")
            (is (<= 2 (count (filter #(= :activity (first %)) log)))
                "the heartbeat restamps during a long compaction")
            (is (= [:idle "claude-chip"] (last log)) "ends idle, with no stamp after")
            (is (= 1 (count (filter #(= :idle (first %)) log))))))))))

;; =============================================================================
;; POST /api/alpha/invoke tests
;; =============================================================================

(deftest invoke-job-forwards-explicit-clock-without-unvalidated-preclock
  (testing "the shared decision boundary owns target validation and clock writes"
    (let [seen (atom nil)
          job-id (#'http/create-invoke-job! {:agent-id "zai-preclock"
                                            :prompt "check context" :caller "test"
                                            :surface "emacs-repl"})]
      (with-redefs [http/invoke-agent-with-session-recovery!
                    (fn [_agent _prompt opts _dispatch-id]
                      (reset! seen opts)
                      {:ok true :result "ok" :session-id "real-session"})]
        (is (:ok (#'http/run-invoke-job! {:job-id job-id :agent-id "zai-preclock"
                                         :prompt "check context" :caller "test"
                                         :surface "emacs-repl" :mission-id "E-preclock"})))
        (is (= "E-preclock" (:mission-id @seen)))
        (is (= :bell (:dispatch-kind @seen)))
        (is (= (clock-store/empty-clock)
               (clock-store/current-clock "zai-preclock" "real-session")))))))

(deftest invoke-job-identifies-whistle-dispatch-to-proxy
  (let [seen (atom nil)
        job-id (#'http/create-invoke-job! {:agent-id "remote-question-target"
                                          :prompt "question" :caller "test"
                                          :surface "whistle"})]
    (with-redefs [http/invoke-agent-with-session-recovery!
                  (fn [_agent _prompt opts _dispatch-id]
                    (reset! seen opts)
                    {:ok true :result "answer" :session-id "remote-session"})]
      (is (:ok (#'http/run-invoke-job! {:job-id job-id
                                       :agent-id "remote-question-target"
                                       :prompt "question" :caller "test"
                                       :surface "whistle"})))
      (is (= :whistle (:dispatch-kind @seen))))))

(deftest claude-invoke-recovers-from-missing-conversation-session
  (testing "Claude missing-conversation resume failure clears continuity and retries once"
    (let [handler (make-handler)
          session-file (java.io.File/createTempFile "futon3c-http-claude-stale-" ".sid")
          attempts (atom [])
          sid-atom (atom "stale-claude-session")]
      (try
        (spit session-file "stale-claude-session")
        (reg/register-agent!
         {:agent-id {:id/value "claude-stale" :id/type :continuity}
          :type :claude
          :invoke-fn (fn [_prompt session-id]
                       (swap! attempts conj session-id)
                       (if (= "stale-claude-session" session-id)
                         {:error "Exit 1: No conversation found with session ID: stale-claude-session"
                          :session-id session-id}
                         {:result "fresh ok"
                          :session-id "fresh-claude-session"}))
          :capabilities [:explore]
          :session-id "stale-claude-session"
          :session-reset-fn (fn []
                              (reset! sid-atom nil)
                              (when (.exists session-file)
                                (.delete session-file))
                              {:ok true})})
        (let [response (post handler "/api/alpha/invoke"
                             (json/generate-string {"agent-id" "claude-stale"
                                                    "prompt" "hello"}))
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "fresh ok" (:result parsed)))
          (is (= "fresh-claude-session" (:session-id parsed)))
          (is (= ["stale-claude-session" nil] @attempts))
          (is (nil? @sid-atom))
          (is (= "stale-claude-session"
                 (get-in parsed [:session-recovery :old-session-id])))
          (is (= "claude-missing-conversation"
                 (get-in parsed [:session-recovery :reason]))))
        (finally
          (when (.exists session-file)
            (.delete session-file)))))))

(deftest codex-task-no-execution-detection
  (testing "task-mode codex reply without execution evidence is rejected"
    (is (true?
         (#'futon3c.transport.http/codex-task-no-execution?
         "codex-1"
         "--- CURRENT TURN ---\nSurface: irc (#math)\n---\n\n[Surface: IRC | Mode: task]\nInvestigate."
         {:ok true
          :result "captured plan in data/proof-state/FM-001-falsify-plan.md"
          :invoke-meta {:execution {:executed? false
                                    :tool-events 0
                                    :command-events 0}}}
          true))))
  (testing "planning-only task-mode reply is allowed"
    (is (false?
         (#'futon3c.transport.http/codex-task-no-execution?
          "codex-1"
         "[Surface: IRC | Mode: task]\nInvestigate."
         {:ok true
          :result "Planning-only: need clarification before executing."
          :invoke-meta {:execution {:executed? false
                                    :tool-events 0
                                    :command-events 0}}}
          true))))
  (testing "non-task prompts are not blocked by this gate"
    (is (false?
         (#'futon3c.transport.http/codex-task-no-execution?
         "codex-1"
         "hello"
         {:ok true
           :result "captured plan"
           :invoke-meta {:execution {:executed? false
                                     :tool-events 0
                                     :command-events 0}}}
          true))))
  (testing "mission/work prompts are blocked even without explicit mode marker"
    (is (true?
         (#'futon3c.transport.http/codex-task-no-execution?
          "codex-1"
         "@codex can you give me a summary of the state of play on FM-001"
         {:ok true
          :result "@joe FM-001 is in FALSIFY mode with refs"
          :invoke-meta {:execution {:executed? false
                                     :tool-events 0
                                     :command-events 0}}}
          true)))))

(deftest wrap-agent-facing-surface-includes-live-emacs-projection
  (testing "invoke prompt includes the active Emacs read/write surface contract"
    (with-redefs [reg/current-surface-projection
                  (fn [_]
                    {:surface "emacs-cursor"
                     :editor-id "editor-main"
                     :mode "follow"
                     :buffer-summary "buffer=foo.clj user=(line 7 col 2 point 101) remote=nil"
                     :write-surface "minibuffer"})]
      (let [prompt (#'futon3c.transport.http/wrap-agent-facing-surface
                    "Investigate the current form."
                    "emacs-repl"
                    "joe"
                    "codex-8")]
        (is (str/includes? prompt "Surface: emacs-repl"))
        (is (str/includes? prompt "Live surface projection:"))
        (is (str/includes? prompt "Editor: editor-main"))
        (is (str/includes? prompt "Read surface `buffer`: buffer=foo.clj"))
        (is (str/includes? prompt "Write surface `minibuffer`: emit lines `MINIBUFFER: <text-or-json>`"))
        (is (str/includes? prompt "\"command\":\"eval-sexp\""))
        (is (str/includes? prompt "\"command\":\"run-script\""))))))

(deftest wrap-agent-facing-surface-includes-live-problem-conductor-contract
  (let [agent-id "claude-contract"
        session-id "contract-session"
        original "Drive the next cycle action."
        handle {:ok true
                :cycle-id "cycle-contract-1"
                :config {:problem-id "t94J02"}
                :state {:current-phase :guided-solve}
                :log [{:tool :problem-save}]}
        previous (#'futon3c.transport.http/wrap-surface-header
                  "" "emacs-repl" "joe" agent-id nil)]
    (reg/register-agent!
     {:agent-id {:id/value agent-id :id/type :continuity}
      :type :claude
      :invoke-fn (fn [_ _] {:result "ok" :session-id session-id})
      :session-id session-id})
    (try
      (testing "an unbound session receives byte-identical pre-contract text"
        (is (= (str previous original)
               (#'futon3c.transport.http/wrap-agent-facing-surface
                original "emacs-repl" "joe" agent-id))))
      (is (:ok (conductor-binding/install! agent-id session-id handle)))
      (testing "a bound prompt reports live problem, phase, cycle, and version"
        (let [prompt (#'futon3c.transport.http/wrap-agent-facing-surface
                      original "emacs-repl" "joe" agent-id)]
          (is (str/includes? prompt "Problem: t94J02"))
          (is (str/includes? prompt "Cycle: cycle-contract-1"))
          (is (str/includes? prompt "Current phase: guided-solve"))
          (is (str/includes? prompt "Version: 1"))
          (is (str/includes? prompt "/api/alpha/conductor/action"))
          (is (str/includes? prompt "reads are unrestricted"))))
      (let [advanced (with-redefs-fn
                       {#'futon3c.apm.conductor-surface/operations
                        {:test (fn [h]
                                 (-> h
                                     (assoc-in [:state :current-phase] :intervene)
                                     (update :log conj {:tool :problem-save})))}}
                       #(conductor-surface/execute-action!
                         agent-id session-id
                         {:action-id "advance-contract" :cycle-id "cycle-contract-1"
                          :version 1 :operation :test :args []}))
            prompt (#'futon3c.transport.http/wrap-agent-facing-surface
                    original "emacs-repl" "joe" agent-id)]
        (is (:ok advanced))
        (is (str/includes? prompt "Current phase: intervene"))
        (is (str/includes? prompt "Version: 2")))
      (finally
        (conductor-binding/reset-bindings!)))))

(deftest maybe-route-surface-writes-strips-and-relays-minibuffer-directives
  (testing "MINIBUFFER directives are removed from visible output and relayed to Emacs"
    (let [sent (atom [])]
      (with-redefs [reg/current-surface-projection
                    (fn [_]
                      {:surface "emacs-cursor"
                       :editor-id "editor-main"})
                    futon3c.transport.peripheral-events/send-peripheral-event!
                    (fn [agent-id peripheral-id event payload]
                      (swap! sent conj {:agent-id agent-id
                                        :peripheral-id peripheral-id
                                        :event event
                                        :payload payload})
                      true)]
        (let [result (#'futon3c.transport.http/maybe-route-surface-writes
                      "codex-8"
                      {:ok true
                       :result (str "Summary complete.\n"
                                    "MINIBUFFER: {\"command\":\"refresh-context\"}\n"
                                    "MINIBUFFER: Inspect current defun")
                       :invoke-meta {:execution {:executed? true}}})]
          (is (= "Summary complete." (:result result)))
          (is (= {:minibuffer-events 2
                  :routed-events 2}
                 (get-in result [:invoke-meta :surface-write])))
          ;; The router attaches a dynamic :server-sent-at-ms delivery
          ;; timestamp to each payload (http.clj maybe-route-surface-writes);
          ;; compare stable fields exactly and the timestamp separately.
          (let [events @sent]
            (is (= [{:agent-id "codex-8"
                     :peripheral-id :emacs-cursor
                     :event :minibuffer
                     :payload {:command "refresh-context"
                               :request-id "minibuffer-0"}}
                    {:agent-id "codex-8"
                     :peripheral-id :emacs-cursor
                     :event :minibuffer
                     :payload {:command "message"
                               :message "Inspect current defun"
                               :prompt "Inspect current defun"
                               :request-id "minibuffer-1"}}]
                   (mapv #(update % :payload dissoc :server-sent-at-ms) events)))
            (is (every? (fn [e] (pos-int? (get-in e [:payload :server-sent-at-ms])))
                        events))))))))

(deftest invoke-registered-codex-agent
  (testing "POST /api/alpha/invoke invokes codex agent via registry"
    (register-mock-agent! "codex-1" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-1"
                                      "prompt" "hello"})]
      (with-live-server
        handler
        (fn [base-url]
          (let [response (http-post-json base-url "/api/alpha/invoke" body)
                parsed (parse-body response)
                job-id (:job-id parsed)
                final* (wait-for-job-state handler job-id 2000)
                final-resp (:response final*)
                final-parsed (:parsed final*)
                job (:job final-parsed)]
            (is (= 200 (:status response)))
            (is (true? (:ok parsed)))
            (is (string? job-id))
            (is (= 200 (:status final-resp)))
            (is (true? (:ok final-parsed)))
            (is (= job-id (:job-id job)))
            (is (= "done" (:state job)))
            (is (= "ok" (:result-summary job)))))))))

(deftest invoke-job-query-roundtrip
  (testing "invoke response job-id can be queried via /api/alpha/invoke/jobs/:id"
    (register-mock-agent! "codex-job-1" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-job-1"
                                      "prompt" "hello from job query"})
          invoke-response (post handler "/api/alpha/invoke" body)
          invoke-parsed (parse-body invoke-response)
          job-id (:job-id invoke-parsed)
          job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
          job-parsed (parse-body job-response)
          job (:job job-parsed)]
      (is (= 200 (:status invoke-response)))
      (is (true? (:ok invoke-parsed)))
      (is (string? job-id))
      (is (= 200 (:status job-response)))
      (is (true? (:ok job-parsed)))
      (is (= job-id (:job-id job)))
      (is (= "done" (:state job)))
      (is (= "codex-job-1" (:agent-id job))))))

(deftest invoke-jobs-list-filters-by-agent
  (testing "GET /api/alpha/invoke/jobs?agent=ID windows per agent, not per ledger"
    ;; The bad case this exists for (2026-10-19): one followed agent's job,
    ;; then more jobs for other seats than the poll window holds. Unfiltered,
    ;; the followed job has fallen out of the window; filtered, it is there.
    (register-mock-agent! "codex-followed" :codex)
    (register-mock-agent! "codex-noisy" :codex)
    (let [handler (make-handler)
          invoke! (fn [aid prompt]
                    (-> (post handler "/api/alpha/invoke"
                              (json/generate-string {"agent-id" aid "prompt" prompt}))
                        parse-body :job-id))
          followed-job (invoke! "codex-followed" "the bell to follow")
          _ (dotimes [i 4] (invoke! "codex-noisy" (str "reading job " i)))
          unfiltered (parse-body (get-req-with-query handler "/api/alpha/invoke/jobs" "limit=3"))
          filtered (parse-body (get-req-with-query handler "/api/alpha/invoke/jobs"
                                                   "limit=3&agent=codex-followed"))]
      (is (string? followed-job))
      (is (not (contains? (set (map :job-id (:jobs unfiltered))) followed-job))
          "with a shared window the followed job has already been pushed out")
      (is (= "codex-followed" (:agent-id filtered)))
      (is (= [followed-job] (map :job-id (:jobs filtered))))
      (is (every? #(= "codex-followed" (:agent-id %)) (:jobs filtered))))))

(deftest invoke-job-artifact-ref-preserves-default-futon-matching
  (testing "default futon mode does not treat mfuton gitlab issue URLs as canonical artifact refs"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-artifact-default"
                                      "prompt" "hello from artifact default"})]
      (register-mock-agent! "codex-http-artifact-default" :codex)
      (with-redefs [mfuton-mode/mfuton-mode (constantly "futon")
                    reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "Blocked; see http://192.168.165.188/mfuton/-/issues/2"
                                         :session-id "sess-http-artifact-default"
                                         :invoke-meta {:invoke-trace-id "invoke-http-artifact-default-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (nil? (get-in job-parsed [:job :artifact-ref]))))))))

(deftest invoke-job-artifact-ref-does-not-take-pr-prefix-from-prose
  (testing "ordinary prose before a commit SHA cannot masquerade as a PR ref"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-sha-after-prose"
                                      "prompt" "hello from artifact parser"})]
      (register-mock-agent! "codex-http-sha-after-prose" :codex)
      (with-redefs [reg/invoke-agent!
                    (fn [_ _ _]
                      {:ok true
                       :result (str "Implemented fail-closed provenance checks. "
                                    "FULL_LOOP_AUTHOR: DONE "
                                    "dd3a23c81dfd275cbe406e4315a46087a8263f13")
                       :session-id "sess-http-sha-after-prose"
                       :invoke-meta
                       {:invoke-trace-id "invoke-http-sha-after-prose-1"
                        :execution {:executed? true
                                    :tool-events 1
                                    :command-events 1}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (= "dd3a23c81dfd275cbe406e4315a46087a8263f13"
                 (get-in job-parsed [:job :artifact-ref]))))))))

(deftest invoke-job-artifact-ref-mfuton-mode-preserves-generic-matching
  (testing "mfuton mode still leaves gitlab issue URLs outside the generic canonical artifact-ref slot"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-artifact-mfuton"
                                      "prompt" "hello from artifact mfuton"})]
      (register-mock-agent! "codex-http-artifact-mfuton" :codex)
      (with-redefs [mfuton-mode/mfuton-mode (constantly "mfuton")
                    reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "Blocked; see http://192.168.165.188/mfuton/-/issues/2"
                                         :session-id "sess-http-artifact-mfuton"
                                         :invoke-meta {:invoke-trace-id "invoke-http-artifact-mfuton-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (nil? (get-in job-parsed [:job :artifact-ref]))))))))

(deftest invoke-job-artifact-ref-prefers-frontiermath-local-run-bundle
  (testing "frontiermath-local receipt bundle paths become canonical artifact refs"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-artifact-frontiermath-run"
                                      "prompt" "hello from artifact frontiermath run"})]
      (register-mock-agent! "codex-http-artifact-frontiermath-run" :codex)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result (str "Blocked; see http://192.168.165.188/mfuton/-/issues/2 "
                                                      "and mfuton/data/frontiermath-local/FM-001/runs/"
                                                      "2026-03-12-live-runtime-proof-root-cycle-230802Z/")
                                         :session-id "sess-http-artifact-frontiermath-run"
                                         :invoke-meta {:invoke-trace-id "invoke-http-artifact-frontiermath-run-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (= "mfuton/data/frontiermath-local/FM-001/runs/2026-03-12-live-runtime-proof-root-cycle-230802Z/"
                 (get-in job-parsed [:job :artifact-ref]))))))))

(deftest invoke-job-artifact-ref-prefers-frontiermath-local-active-root
  (testing "frontiermath-local active roots become canonical artifact refs"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-artifact-frontiermath-root"
                                      "prompt" "hello from artifact frontiermath root"})]
      (register-mock-agent! "codex-http-artifact-frontiermath-root" :codex)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "Verified writable proof-state authority at mfuton/data/frontiermath-local/FM-001/active"
                                         :session-id "sess-http-artifact-frontiermath-root"
                                         :invoke-meta {:invoke-trace-id "invoke-http-artifact-frontiermath-root-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (= "mfuton/data/frontiermath-local/FM-001/active"
                 (get-in job-parsed [:job :artifact-ref]))))))))

(deftest invoke-http-surface-auto-records-delivery-when-trace-present
  (testing "direct HTTP invoke marks delivery delivered when invoke-meta includes trace-id"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-http-delivery"
                                      "prompt" "hello from http delivery"})]
      (register-mock-agent! "codex-http-delivery" :codex)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "done"
                                         :session-id "sess-http-delivery"
                                         :invoke-meta {:invoke-trace-id "invoke-http-delivery-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (= "delivery-failed" (get-in job-parsed [:job :delivery :status])))
          (is (= "http" (get-in job-parsed [:job :delivery :surface])))
          (is (= "http-response-consumption-unconfirmed"
                 (get-in job-parsed [:job :delivery :note])))
          (is (false? (get-in job-parsed
                              [:job :trace/delivery-observation
                               :registered-push-performed?]))))))))

(deftest invoke-emacs-surface-does-not-claim-unobserved-delivery
  (testing "direct Emacs response construction is not a performed delivery"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-emacs-delivery"
                                      "prompt" "hello from emacs delivery"
                                      "surface" "emacs-repl"
                                      "caller" "joe"})]
      (register-mock-agent! "codex-emacs-delivery" :codex)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "done"
                                         :session-id "sess-emacs-delivery"
                                         :invoke-meta {:invoke-trace-id "invoke-emacs-delivery-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})]
        (let [invoke-response (post handler "/api/alpha/invoke" body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (= 200 (:status job-response)))
          (is (= "delivery-failed" (get-in job-parsed [:job :delivery :status])))
          (is (= "emacs-repl" (get-in job-parsed [:job :delivery :surface])))
          (is (= "caller joe" (get-in job-parsed [:job :delivery :destination])))
          (is (= "http-response-consumption-unconfirmed"
                 (get-in job-parsed [:job :delivery :note])))
          (is (= "delivery-failed"
                 (get-in job-parsed [:job :trace/delivery-observation
                                     :delivery-status]))))))))

(deftest invoke-job-delivery-records-on-job
  (testing "POST /api/alpha/invoke-delivery updates invoke-job delivery state via trace-id"
    ;; Delivery records are first-write-wins (835c39cd0). For the explicit
    ;; receipt to be the first write, the invoke must not auto-record: the
    ;; surface is non-direct ("irc"), and the caller is a registered seat so
    ;; finalize's caller-not-a-registered-seat poll fallback does not fire.
    (let [handler (make-handler)
          invoke-body (json/generate-string {"agent-id" "codex-delivery-job"
                                             "prompt" "ship it"
                                             "surface" "irc"
                                             "caller" "irc-caller-seat"})
          delivery-body (json/generate-string {"agent-id" "codex-delivery-job"
                                               "invoke-trace-id" "invoke-job-trace-1"
                                               "surface" "irc"
                                               "destination" "#futon as <codex>"
                                               "delivered" true
                                               "note" "bridge-test"})]
      (register-mock-agent! "codex-delivery-job" :codex)
      (register-mock-agent! "irc-caller-seat" :irc)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "done"
                                         :session-id "sess-djob"
                                         :invoke-meta {:invoke-trace-id "invoke-job-trace-1"
                                                       :execution {:executed? true
                                                                   :tool-events 1
                                                                   :command-events 0}}})
                    futon3c.transport.http/*resolve-delivery-recorder*
                    (fn []
                      (fn [_agent-id _invoke-trace-id _receipt] true))]
        (let [invoke-response (post handler "/api/alpha/invoke" invoke-body)
              invoke-parsed (parse-body invoke-response)
              job-id (:job-id invoke-parsed)
              delivery-response (post handler "/api/alpha/invoke-delivery" delivery-body)
              _delivery-parsed (parse-body delivery-response)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job-parsed (parse-body job-response)]
          (is (= 200 (:status invoke-response)))
          (is (string? job-id))
          (is (= 200 (:status delivery-response)))
          (is (= 200 (:status job-response)))
          (is (= "delivered" (get-in job-parsed [:job :delivery :status])))
          (is (= "#futon as <codex>" (get-in job-parsed [:job :delivery :destination]))))))))

(deftest invoke-job-failure-is-terminal
  (testing "unknown agent invoke still creates a terminal failed job"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "ghost-terminal"
                                      "prompt" "hello"})
          invoke-response (post handler "/api/alpha/invoke" body)
          invoke-parsed (parse-body invoke-response)
          job-id (:job-id invoke-parsed)
          job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
          job-parsed (parse-body job-response)]
      (is (= 404 (:status invoke-response)))
      (is (string? job-id))
      (is (= 200 (:status job-response)))
      (is (= "failed" (get-in job-parsed [:job :state])))
      (is (= "agent-not-found" (get-in job-parsed [:job :terminal-code])))
      (is (some? (get-in job-parsed [:job :finished-at]))))))

(deftest invoke-job-recovery-marks-stale-running-failed
  (testing "stale running jobs are recovered to terminal failure on restart/load"
    (with-temp-dir
      (fn [dir]
        (let [store-file (io/file dir "invoke-jobs.edn")
              preloaded {:version 1
                         :next-seq 1
                         :job-order ["job-stale-1"]
                         :trace->job {}
                         :jobs {"job-stale-1"
                                {:job-id "job-stale-1"
                                 :agent-id "codex-1"
                                 :state "running"
                                 :created-at "2026-03-07T20:00:00Z"
                                 :started-at "2026-03-07T20:00:01Z"
                                 :event-seq 1
                                 :events [{:seq 1 :type "accepted" :at "2026-03-07T20:00:00Z"}]}}}]
          (spit store-file (pr-str preloaded))
          (with-redefs [futon3c.transport.http/invoke-jobs-store-path
                        (fn [] (.getAbsolutePath store-file))]
            (http/reset-invoke-jobs!)
            (let [handler (make-handler)
                  response (get-req handler "/api/alpha/invoke/jobs/job-stale-1")
                  parsed (parse-body response)]
              (is (= 200 (:status response)))
              (is (= "failed" (get-in parsed [:job :state])))
              (is (= "worker-lost-on-restart" (get-in parsed [:job :terminal-code])))
              (is (some? (get-in parsed [:job :finished-at]))))))))))

(deftest bell-accepts-and-runs-async-job
  (testing "POST /api/alpha/bell returns accepted immediately and job reaches terminal state"
    (register-mock-agent! "codex-bell-1" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-bell-1"
                                      "prompt" "hello from bell async"})
          response (post handler "/api/alpha/bell" body)
          parsed (parse-body response)
          job-id (:job-id parsed)
          final* (wait-for-job-state handler job-id 2000)
          final (:parsed final*)]
      (is (= 202 (:status response)))
      (is (true? (:ok parsed)))
      (is (= true (:accepted parsed)))
      (is (string? job-id))
      (is (= "queued" (:state parsed)))
      (is (or (= "done" (get-in final [:job :state]))
              (= "failed" (get-in final [:job :state]))))
      (is (some? (get-in final [:job :finished-at]))))))

(deftest bell-caller-reaches-the-seat
  ;; Requisition-gated seats (kimi) exempt auto-bellbacks and send reminders
  ;; to the caller, so the caller must arrive in the seat's invoke context
  ;; through the real bell path, not only in unit tests that supply it.
  (let [seen (atom [])]
    (reg/register-agent!
     {:agent-id {:id/value "kimi-caller-probe" :id/type :continuity}
      :type :kimi
      :invoke-fn (fn [_prompt _session-id ctx]
                   (swap! seen conj (:caller ctx))
                   {:result "ok" :session-id nil})
      :capabilities [:explore :edit]})
    (let [handler (make-handler)
          job-id (:job-id (parse-body
                           (post handler "/api/alpha/bell"
                                 (json/generate-string
                                  {"agent-id" "kimi-caller-probe"
                                   "caller" "claude-test"
                                   "prompt" "caller probe"}))))]
      (wait-for-job-state handler job-id 2000)
      (is (= ["claude-test"] @seen)))))

(deftest bell-rejects-unregistered-recipients-before-creating-jobs
  (let [handler (make-handler)
        bell (fn [agent-id]
               (post handler "/api/alpha/bell"
                     (json/generate-string {"agent-id" agent-id
                                            "prompt" "registration probe"})))
        job-count (fn []
                    (count (get-in @(var-get #'http/!invoke-jobs-ledger)
                                   [:jobs])))]
    (testing "an unknown name is rejected without a ledger entry"
      (let [before (job-count)
            response (bell "unregistered-bell-recipient")
            parsed (parse-body response)]
        (is (= 404 (:status response)))
        (is (= {:ok false
                :error "agent-not-found"
                :message "Agent not registered: unregistered-bell-recipient"}
               parsed))
        (is (= before (job-count)))))

    (testing "a normally registered id is still accepted"
      (register-mock-agent! "bell-bare-target" :codex)
      (is (= 202 (:status (bell "bell-bare-target")))))

    (testing "this site's area-code alias is accepted"
      (register-mock-agent! "bell-area-target" :codex)
      (binding [reg/*resolve-site-prefix* (constantly (constantly "testsite"))]
        (is (= 202 (:status (bell "testsite-bell-area-target"))))))

    (testing "a persona with a registered target is accepted"
      (register-mock-agent! "bell-persona-target" :codex)
      (with-redefs [reg/agent-personas
                    (constantly {"countdown-control" "bell-persona-target"})]
        (is (= 202 (:status (bell "countdown-control"))))))

    (testing "a persona with an unregistered target is rejected without a job"
      (with-redefs [reg/agent-personas
                    (constantly {"wm-full-loop" "absent-persona-target"})]
        (let [before (job-count)
              response (bell "wm-full-loop")
              parsed (parse-body response)]
          (is (= 404 (:status response)))
          (is (false? (:ok parsed)))
          (is (= "agent-not-found" (:error parsed)))
          (is (= before (job-count))))))))

(deftest bell-explicit-work-mode-overrides-keyword-fallback
  (testing "an explicit client mode is stored even when the prompt has no work keywords"
    (register-mock-agent! "codex-bell-mode-work" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-bell-mode-work"
                                      "prompt" "Please investigate this unusual coordination behavior."
                                      "mode" "work"})
          response (post handler "/api/alpha/bell" body)
          parsed (parse-body response)
          final (-> (wait-for-job-state handler (:job-id parsed) 10000) :parsed)]
      (is (= 202 (:status response)))
      (is (= "work" (:mode parsed))
          "the response must not silently classify the supplied mode as brief")
      (is (= "work" (get-in final [:job :mode]))
          "the durable job record honors the client-supplied mode")
      (is (= "no-execution-evidence" (get-in final [:job :terminal-code]))
          "explicit work mode also drives work-mode execution enforcement"))))

(deftest bell-explicit-brief-mode-overrides-work-keywords
  (testing "explicit mode has precedence over prompt-text inference"
    (register-mock-agent! "codex-bell-mode-brief" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-bell-mode-brief"
                                      "prompt" "State of play on this task assignment"
                                      "mode" "brief"})
          response (post handler "/api/alpha/bell" body)
          parsed (parse-body response)
          final (-> (wait-for-job-state handler (:job-id parsed) 10000) :parsed)]
      (is (= 202 (:status response)))
      (is (= "brief" (:mode parsed)))
      (is (= "brief" (get-in final [:job :mode])))
      (is (= "done" (get-in final [:job :state]))
          "explicit brief mode disables keyword-inferred work enforcement"))))

(deftest bell-activation-hook-is-work-only
  (register-mock-agent! "codex-bell-activation" :codex)
  (let [submitted (atom [])
        handler (make-handler)]
    (with-redefs [artifact-activation/submit-work!
                  (fn [_store artifact text]
                    (swap! submitted conj [artifact text])
                    :submitted)]
      (let [brief (post handler "/api/alpha/bell"
                        (json/generate-string
                         {"agent-id" "codex-bell-activation"
                          "prompt" "conversation only"
                          "mode" "brief"}))]
        (is (= 202 (:status brief)))
        (is (empty? @submitted) "non-work bells have no activation record"))
      (let [work (post handler "/api/alpha/bell"
                       (json/generate-string
                        {"agent-id" "codex-bell-activation"
                         "prompt" "full build packet"
                         "mode" "work"}))]
        (is (= 202 (:status work)))
        (is (= 1 (count @submitted)))
        (is (= "full build packet" (second (first @submitted))))))))

(deftest invoke-announce-creates-canonical-queued-job
  (testing "POST /api/alpha/invoke/announce records a queued job before external acceptance"
    (register-mock-agent! "codex-announce-1" :codex)
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-announce-1"
                                      "prompt" "hello from announce"
                                      "mode" "work"
                                      "caller" "irc:joe"
                                      "surface" "irc (#math)"})
          response (post handler "/api/alpha/invoke/announce" body)
          parsed (parse-body response)
          job-id (:job-id parsed)
          job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
          job-parsed (parse-body job-response)]
      (is (= 202 (:status response)))
      (is (true? (:ok parsed)))
      (is (true? (:accepted parsed)))
      (is (= "queued" (:state parsed)))
      (is (= 1 (:queued-jobs parsed)))
      (is (string? job-id))
      (is (= 200 (:status job-response)))
      (is (= "queued" (get-in job-parsed [:job :state])))
      (is (= "work" (get-in job-parsed [:job :mode])))
      (is (= "pending" (get-in job-parsed [:job :delivery :status]))))))

(deftest invoke-announce-job-is-reused-by-direct-invoke
  (testing "announced queued jobs are reused by /api/alpha/invoke instead of duplicating ledger state"
    (register-mock-agent! "codex-announce-2" :codex)
    (let [handler (make-handler)
          announce-body (json/generate-string {"agent-id" "codex-announce-2"
                                               "prompt" "queued first"
                                               "caller" "irc:joe"
                                               "surface" "irc (#math)"})
          announce-response (post handler "/api/alpha/invoke/announce" announce-body)
          announce-parsed (parse-body announce-response)
          job-id (:job-id announce-parsed)
          invoke-body (json/generate-string {"agent-id" "codex-announce-2"
                                             "prompt" "queued first"
                                             "caller" "irc:joe"
                                             "surface" "irc (#math)"
                                             "job-id" job-id})
          invoke-response (post handler "/api/alpha/invoke" invoke-body)
          invoke-parsed (parse-body invoke-response)
          job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
          job-parsed (parse-body job-response)
          job (:job job-parsed)]
      (is (= 202 (:status announce-response)))
      (is (= 200 (:status invoke-response)))
      (is (= job-id (:job-id invoke-parsed)))
      (is (= 200 (:status job-response)))
      (is (= job-id (:job-id job)))
      (is (= "done" (:state job)))
      (is (= 1 (count (filter #(= "accepted" (:type %)) (:events job))))))))

(deftest invoke-announce-drainer-records-stream-events-and-restores-sink
  (testing "an announced job records drainer stream events without clobbering an existing sink"
    (register-mock-agent! "codex-announce-stream" :codex)
    (let [handler (make-handler)
          prior-events (atom [])
          prior-sink #(swap! prior-events conj %)
          announce-body (json/generate-string
                         {"agent-id" "codex-announce-stream"
                          "prompt" "stream this turn"
                          "caller" "frame-solver"
                          "surface" "frame"})
          announce-response (post handler "/api/alpha/invoke/announce" announce-body)
          job-id (:job-id (parse-body announce-response))
          invoke-body (json/generate-string
                       {"agent-id" "codex-announce-stream"
                        "prompt" "stream this turn"
                        "caller" "frame-solver"
                        "surface" "frame"
                        "job-id" job-id})]
      (reg/set-invoke-event-sink! "codex-announce-stream" prior-sink)
      (with-redefs [reg/invoke-agent!
                    (fn [agent-id _prompt _opts]
                      (let [sink (reg/get-invoke-event-sink agent-id)]
                        (sink {:type "text" :text "live chunk"})
                        (sink {:type "tool_use" :tools ["Read"]}))
                      {:ok true :result "done" :session-id "sess-announce-stream"})]
        (let [invoke-response (post handler "/api/alpha/invoke" invoke-body)
              job-response (get-req handler (str "/api/alpha/invoke/jobs/" job-id))
              job (get-in (parse-body job-response) [:job])
              event-types (mapv :type (:events job))]
          (is (= 202 (:status announce-response)))
          (is (= 200 (:status invoke-response)))
          (is (some #{"prompt"} event-types))
          (is (some #{"text"} event-types))
          (is (some #{"tool_use"} event-types))
          (is (= ["text" "tool_use"] (mapv :type @prior-events))
              "the previously installed sink receives both events")
          (is (identical? prior-sink
                          (reg/get-invoke-event-sink "codex-announce-stream"))
              "the exact previous sink is restored after the turn"))))))

(deftest invoke-activation-accepts-immediately-and-is-idempotent
  (testing "a pre-announced canonical job executes once behind a durable 202 boundary"
    (let [started (promise) release (promise) invocations (atom 0)]
      (reg/register-agent!
       {:agent-id {:id/value "codex-activate-1" :id/type :continuity}
        :type :codex :capabilities [:explore :edit]
        :invoke-fn (fn [_prompt _session-id]
                     (swap! invocations inc)
                     (deliver started true)
                     @release
                     {:result "ok" :session-id nil
                      :invoke-meta {:execution {:executed? true
                                                :tool-events 1
                                                :command-events 1}}})})
      (let [handler (make-handler)
            authority {"agent-id" "codex-activate-1" "prompt" "durable work"
                       "caller" "countdown-control" "surface" "emacs-repl"
                       "mode" "brief"}
            announced (parse-body
                       (post handler "/api/alpha/invoke/announce"
                             (json/generate-string authority)))
            job-id (:job-id announced)
            activation (assoc authority "job-id" job-id)
            first-response (post handler "/api/alpha/invoke/activate"
                                 (json/generate-string activation))
            first-body (parse-body first-response)]
        (is (= 202 (:status first-response)))
        (is (true? (:accepted first-body)))
        (is (true? (deref started 1000 false)))
        (let [second-response (post handler "/api/alpha/invoke/activate"
                                    (json/generate-string activation))
              second-body (parse-body second-response)]
          (is (= 202 (:status second-response)))
          (is (true? (:reused? second-body)))
          (is (= job-id (:job-id second-body))))
        (is (= 1 @invocations))
        (deliver release true)
        (is (= "done" (get-in (:parsed (wait-for-job-state handler job-id 2000))
                               [:job :state])))
        (is (= 1 @invocations))))))

(deftest invoke-activation-serializes-with-turns-from-other-surfaces
  (testing "an external activation owns the same per-agent FIFO as a later REPL turn"
    (let [external-started (promise)
          release-external (promise)
          repl-started (promise)
          order (atom [])
          invocation-count (atom 0)]
      (reg/register-agent!
       {:agent-id {:id/value "codex-activate-cross-surface" :id/type :continuity}
        :type :codex :capabilities [:explore :edit]
        :invoke-fn (fn [_prompt _session-id]
                     (let [invocation (swap! invocation-count inc)]
                       (swap! order conj invocation)
                       (if (= 1 invocation)
                       (do (deliver external-started true)
                           @release-external)
                         (deliver repl-started true)))
                     {:result "ok" :session-id nil
                      :invoke-meta {:execution {:executed? true
                                                :tool-events 1
                                                :command-events 1}}})})
      (let [handler (make-handler)
            authority {"agent-id" "codex-activate-cross-surface"
                       "prompt" "external work"
                       "caller" "matrix:joe"
                       "surface" "matrix (#work)"
                       "mode" "brief"}
            announced (parse-body
                       (post handler "/api/alpha/invoke/announce"
                             (json/generate-string authority)))
            job-id (:job-id announced)
            activation (post handler "/api/alpha/invoke/activate"
                             (json/generate-string
                              (assoc authority "job-id" job-id)))]
        (is (= 202 (:status activation)))
        (is (true? (deref external-started 1000 false)))
        (turn-queue/accept-async!
         {:id "repl-after-external"
          :msg-id "repl-after-external"
          :to "codex-activate-cross-surface"
          :from "joe"
          :surface "emacs-repl"
          :prompt "repl work"
          :process-fn (fn [entry]
                        (reg/invoke-agent! (:to entry) (:prompt entry)))})
        (is (false? (deref repl-started 100 false))
            "the REPL turn remains queued while the external surface owns the agent")
        (deliver release-external true)
        (is (true? (deref repl-started 1000 false)))
        (is (= [1 2] @order))
        (is (= "done" (get-in (:parsed (wait-for-job-state handler job-id 2000))
                               [:job :state])))))))

(deftest invoke-activation-rejects-authority-mismatch-without-execution
  (let [invocations (atom 0)]
    (reg/register-agent!
     {:agent-id {:id/value "codex-activate-2" :id/type :continuity}
      :type :codex :capabilities [:explore]
      :invoke-fn (fn [_ _] (swap! invocations inc) {:result "unexpected"})})
    (let [handler (make-handler)
          authority {"agent-id" "codex-activate-2" "prompt" "exact prompt"
                     "caller" "countdown-control" "surface" "emacs-repl"}
          announced (parse-body
                     (post handler "/api/alpha/invoke/announce"
                           (json/generate-string authority)))
          response (post handler "/api/alpha/invoke/activate"
                         (json/generate-string
                          (assoc authority "prompt" "different prompt"
                                 "job-id" (:job-id announced))))]
      (is (= 409 (:status response)))
      (is (= "activation-request-mismatch" (:error (parse-body response))))
      (is (zero? @invocations)))))

(deftest invoke-job-tool-use-retains-bounded-tool-output
  (let [ledger-var (var-get #'http/!invoke-jobs-ledger)
        before @ledger-var
        job-id "tool-output-retention-test"]
    (try
      (reset! ledger-var
              {:version 1 :job-order [job-id]
               :jobs {job-id {:job-id job-id :event-seq 0 :events []}}})
      (#'http/record-job-stream-event!
       job-id {:type "tool_use" :tools ["run_shell"]
               :tool_details [{:name "run_shell"
                               :input {:command "lake env lean Main.lean"}}]})
      (#'http/record-job-stream-event!
       job-id {:type "tool_result"
               :results [{:content "Main.lean:17: error: type mismatch"}]})
      (let [event (-> @ledger-var :jobs (get job-id) :events first)]
        (is (= "tool_use" (:type event)))
        (is (= ["run_shell lake env lean Main.lean"] (:previews event)))
        (is (= ["Main.lean:17: error: type mismatch"] (:output event))))
      (finally
        (reset! ledger-var before)))))

(deftest legacy-unbound-invoke-request-requires-explicit-audited-binding
  (testing "an old queued job can be bound once without weakening activation"
    (let [authority {:job-id "legacy-unbound-1"
                     :agent-id "codex-activate-legacy"
                     :prompt "exact legacy prompt"
                     :caller "countdown-control"
                     :surface "emacs-repl"
                     :mode "brief"}]
      (#'http/update-invoke-jobs-ledger!
       (fn [ledger]
         (-> ledger
             (update :job-order conj (:job-id authority))
             (assoc-in [:jobs (:job-id authority)]
                       {:job-id (:job-id authority)
                        :agent-id (:agent-id authority)
                        :caller (:caller authority)
                        :surface (:surface authority)
                        :mode "brief"
                        :state "queued"
                        :event-seq 1
                        :events [{:seq 1 :type "accepted"}]}))))
      (is (= :retained-identity-mismatch
             (:error (http/bind-unbound-invoke-request!
                      (assoc authority :surface "http")))))
      (let [bound (http/bind-unbound-invoke-request! authority)
            job (get-in @(var-get #'http/!invoke-jobs-ledger)
                        [:jobs (:job-id authority)])]
        (is (:ok bound))
        (is (= (:request-digest bound) (:request-digest job)))
        (is (= "request-bound" (-> job :events last :type)))
        (is (= :request-already-bound
               (:error (http/bind-unbound-invoke-request! authority))))))))

(deftest invoke-request-commission-survives-hot-job-expiry-and-rejoins-digest
  (testing "the exact preimage and R9 join projection outlive the seven-day hot job"
    (let [create! (fn [id]
                    (let [job-id (#'http/create-invoke-job!
                                  {:requested-job-id id
                                   :agent-id "claude-reviewer"
                                   :prompt (str "Review " id " and its receipts.")
                                   :caller "completion-lead"
                                   :surface "bell"
                                   :mode "work"
                                   :model "review-model"})]
                      job-id))
          target-id (create! "r9-production-shaped-review")
          second-id (create! "r9-second-old-job")
          sentinel-id (create! "r9-newest-sentinel")
          ledger-atom (var-get #'http/!invoke-jobs-ledger)
          finish! (fn [ledger id finished-at]
                    (update-in ledger [:jobs id]
                               #(-> %
                                    (assoc :state "done" :finished-at finished-at
                                           :trace-id (str "trace-" id)
                                           :artifact-ref (str "artifact-" id)
                                           :execution {:executed? true :tool-events 2})
                                    (assoc :events [{:seq 1 :type "accepted" :at finished-at}
                                                    {:seq 2 :type "prompt" :at finished-at
                                                     :text (str "Review " id " and its receipts.")}
                                                    {:seq 3 :type "tool_use" :at finished-at
                                                     :tools ["read" "exec"]}
                                                    {:seq 4 :type "done" :at finished-at}]))))
          original (-> @ledger-atom
                       (finish! target-id "2020-01-01T00:00:00Z")
                       (finish! second-id "2020-01-02T00:00:00Z")
                       (finish! sentinel-id "2020-01-03T00:00:00Z"))
          clock (constantly (java.time.Instant/parse "2020-01-20T00:00:00Z"))]
      ;; Isolate the fixture: earlier tests in this namespace share the
      ;; isolated invoke-jobs ledger, and a retained (non-expired) foreign job
      ;; changes BOTH the sentinel election and the archive order (dropped
      ;; jobs are archived sorted by key, so the planted barrier would fire on
      ;; "r9-newest-sentinel" before the target). Keep only this test's jobs.
      (reset! ledger-atom
              (let [ids #{target-id second-id sentinel-id}]
                (-> original
                    (update :jobs #(into {} (filter (fn [[k _]] (contains? ids k))) %))
                    (update :job-order #(into [] (filter ids) %))
                    (update :trace->job #(into {} (filter (fn [[_ v]] (contains? ids v))) %)))))
      (testing "post-publication directory-force failure preserves hot jobs"
        (let [outcome (try
                        (binding [http/*invoke-ledger-now* clock
                                  http/*force-commission-archive-directories!*
                                  (fn [_] (throw (ex-info "planted force failure" {})))]
                          (#'http/update-invoke-jobs-ledger! identity))
                        :unexpected-success
                        (catch clojure.lang.ExceptionInfo _ :refused))]
          (is (= :refused outcome))
          (is (Files/exists (#'http/commission-archive-path target-id)
                            (make-array java.nio.file.LinkOption 0))
              "the immutable file was published before the failed barrier")
          (is (contains? (:jobs @ledger-atom) target-id))))

      (testing "corrupt stored digest refuses retry and preserves hot evidence"
        (let [path (#'http/commission-archive-path target-id)
              valid (#'http/request-commission-archive-record
                     (get-in original [:jobs target-id]) (clock))]
          (Files/writeString
           path (pr-str (assoc valid :archive-digest "corrupt"))
           StandardCharsets/UTF_8
           (into-array StandardOpenOption [StandardOpenOption/TRUNCATE_EXISTING]))
          (is (= :request-commission-archive-tampered
                 (:refusal (try
                             (binding [http/*invoke-ledger-now* clock]
                               (#'http/update-invoke-jobs-ledger! identity))
                             (catch clojure.lang.ExceptionInfo e (ex-data e))))))
          (is (contains? (:jobs @ledger-atom) target-id))
          ;; Restore the exact prepublished bytes to exercise a valid retry.
          (Files/writeString
           path (pr-str valid) StandardCharsets/UTF_8
           (into-array StandardOpenOption [StandardOpenOption/TRUNCATE_EXISTING]))))

      (let [barriers (atom 0)
            compacted (binding [http/*invoke-ledger-now* clock
                                http/*force-commission-archive-directories!*
                                (fn [path]
                                  (swap! barriers inc)
                                  (#'http/force-commission-archive-directories! path))]
                        ;; Compact the isolated fixture installed above, not
                        ;; `original`, which may still contain jobs retained
                        ;; from earlier tests in this shared namespace.
                        (#'http/compact-invoke-jobs-ledger @ledger-atom))]
        (is (pos? @barriers)
            "existing-file retry repeats the directory durability barrier")
      (#'http/persist-invoke-jobs-ledger! compacted)
      (http/reset-invoke-jobs!)
      (let [ledger (#'http/ensure-invoke-jobs-ledger!)
            readback (http/invoke-job-request-commission target-id)]
        (is (nil? (get-in ledger [:jobs target-id])))
        (is (some? (get-in ledger [:jobs sentinel-id]))
            "a different newest job is the tombstone sentinel")
        (is (= :commission-archive (:source readback)))
        (is (= "Review r9-production-shaped-review and its receipts."
               (get-in readback [:commission :prompt])))
        (is (= "trace-r9-production-shaped-review"
               (get-in readback [:job-join :trace-id])))
        (is (= "artifact-r9-production-shaped-review"
               (get-in readback [:job-join :artifact-ref])))
        (is (not (contains? ledger :request-commission-archive)))
            "ordinary hot-ledger state contains no archive bodies")
        (is (not (str/includes? (slurp (#'http/invoke-jobs-store-path))
                                "Review r9-production-shaped-review"))
            "ordinary hot-ledger persistence does not rewrite archived prompts"))

      (testing "an archived requested job id cannot begin a second generation"
        (is (= :archived-invoke-job-id-reuse
               (:refusal (try
                           (#'http/create-invoke-job!
                            {:requested-job-id target-id
                             :agent-id "other-agent" :prompt "new generation"})
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))))

      (testing "a hot/archive disagreement never returns a mixed generation"
        (let [archived (#'http/read-commission-archive target-id)
              hot (merge (:job-join archived)
                         {:job-id target-id
                          :request-digest (:request-digest archived)
                          :request-commission (:commission archived)
                          :trace-id "different-trace"
                          :artifact-ref "different-artifact"})]
          (swap! ledger-atom assoc-in [:jobs target-id] hot))
        (is (= :request-commission-hot-archive-disagreement
               (:refusal (try
                           (http/invoke-job-request-commission target-id)
                           (catch clojure.lang.ExceptionInfo e (ex-data e))))))
        (swap! ledger-atom update :jobs dissoc target-id))

      (testing "missing archive refuses without reconstructing trimmed events"
        (Files/delete (#'http/commission-archive-path second-id))
        (is (= :invoke-job-missing
               (:refusal (try
                           (http/invoke-job-request-commission second-id)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))))

      (testing "tampered archive refuses its own content digest"
        (let [path (#'http/commission-archive-path target-id)
              record (#'http/read-commission-archive target-id)]
          (Files/writeString
           path
           (pr-str (assoc record :commission
                          {:agent-id "claude-reviewer" :prompt "tampered"
                           :caller "completion-lead" :surface "bell"
                           :model "review-model"}))
           StandardCharsets/UTF_8
           (into-array StandardOpenOption [StandardOpenOption/TRUNCATE_EXISTING])))
        (is (= :request-commission-archive-tampered
               (:refusal (try
                           (http/invoke-job-request-commission target-id)
                           (catch clojure.lang.ExceptionInfo e (ex-data e))))))))))

(deftest bell-no-evidence-work-turn-fails-terminally
  (testing "bell work-mode invoke with no execution evidence ends as failed no-execution-evidence"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-bell-noev"
                                      "prompt" "@codex can you give me a summary of the state of play on FM-001"})]
      (register-mock-agent! "codex-bell-noev" :codex)
      (with-redefs [reg/invoke-agent! (fn [_ _ _]
                                        {:ok true
                                         :result "captured plan only"
                                         :session-id "sess-bell-noev"
                                         :invoke-meta {:execution {:executed? false
                                                                   :tool-events 0
                                                                   :command-events 0}}})]
        (let [response (post handler "/api/alpha/bell" body)
              parsed (parse-body response)
              job-id (:job-id parsed)
              final* (wait-for-job-state handler job-id 2000)
              final (:parsed final*)]
          (is (= 202 (:status response)))
          (is (string? job-id))
          (is (= "failed" (get-in final [:job :state])))
          (is (= "no-execution-evidence" (get-in final [:job :terminal-code]))))))))

(deftest invoke-missing-agent-returns-404
  (testing "POST /api/alpha/invoke returns 404 for unknown agent"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "ghost-agent"
                                      "prompt" "hello"})]
      (with-live-server
        handler
        (fn [base-url]
          (let [response (http-post-json base-url "/api/alpha/invoke" body)
                parsed (parse-body response)]
            (is (= 404 (:status response)))
            (is (false? (:ok parsed)))
            (is (= "agent-not-found" (:error parsed)))))))))

(deftest invoke-includes-invoke-meta-when-available
  (testing "POST /api/alpha/invoke includes invoke-meta from registry invoke result"
    (reg/register-agent!
     {:agent-id {:id/value "codex-meta-http" :id/type :continuity}
      :type :codex
      :invoke-fn (fn [_prompt _session-id]
                   {:result "done"
                    :session-id "sess-meta-http"
                    :execution {:executed? true
                                :tool-events 1
                                :command-events 1}})
      :capabilities [:edit]})
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-meta-http"
                                      "prompt" "ship it"})]
      (with-live-server
        handler
        (fn [base-url]
          (let [response (http-post-json base-url "/api/alpha/invoke" body)
                parsed (parse-body response)]
            (is (= 200 (:status response)))
            (is (true? (:ok parsed)))
            (is (= "done" (:result parsed)))
            (is (= "sess-meta-http" (:session-id parsed)))
            (is (= true (get-in parsed [:invoke-meta :execution :executed?])))
            (is (= 1 (get-in parsed [:invoke-meta :execution :tool-events])))
            (is (= 1 (get-in parsed [:invoke-meta :execution :command-events])))))))))

;; =============================================================================
;; POST /api/alpha/irc/send tests
;; =============================================================================

(deftest irc-send-forwards-to-configured-relay
  (testing "POST /api/alpha/irc/send forwards message to configured send fn"
    (let [calls (atom [])
          handler (make-handler {:irc-send-fn (fn [channel from text]
                                                (swap! calls conj [channel from text]))})
          body (json/generate-string {"channel" "#futon"
                                      "from" "codex"
                                      "text" "@claude ping"})
          response (post handler "/api/alpha/irc/send" body)
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= [["#futon" "codex" "@claude ping"]] @calls)))))

(deftest irc-send-without-relay-returns-503
  (testing "POST /api/alpha/irc/send returns 503 when relay is unavailable"
    (let [handler (make-handler)
          body (json/generate-string {"channel" "#futon"
                                      "text" "hello"})
          response (post handler "/api/alpha/irc/send" body)
          parsed (parse-body response)]
      (is (= 503 (:status response)))
      (is (false? (:ok parsed)))
      (is (= "irc-unavailable" (:err parsed))))))

(deftest irc-send-validates-required-fields
  (testing "POST /api/alpha/irc/send validates channel and text"
    (let [handler (make-handler {:irc-send-fn (fn [_ _ _] :ok)})
          body (json/generate-string {"channel" "#futon"})
          response (post handler "/api/alpha/irc/send" body)
          parsed (parse-body response)]
      (is (= 400 (:status response)))
      (is (false? (:ok parsed)))
      (is (= "missing-text" (:err parsed))))))

;; =============================================================================
;; POST /api/alpha/invoke-delivery tests
;; =============================================================================

(deftest invoke-delivery-records-receipt
  (testing "POST /api/alpha/invoke-delivery records delivery metadata"
    (let [calls (atom [])
          handler (make-handler)
          body (json/generate-string {"agent-id" "codex-1"
                                      "invoke-trace-id" "invoke-123"
                                      "surface" "irc"
                                      "destination" "#futon as <codex>"
                                      "delivered" true
                                      "note" "ngircd-bridge"})]
      (with-redefs [futon3c.transport.http/*resolve-delivery-recorder*
                    (fn []
                      (fn [agent-id invoke-trace-id receipt]
                        (swap! calls conj {:agent-id agent-id
                                           :invoke-trace-id invoke-trace-id
                                           :receipt receipt})))]
        (let [response (post handler "/api/alpha/invoke-delivery" body)
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (true? (:recorded parsed)))
          (is (= [{:agent-id "codex-1"
                   :invoke-trace-id "invoke-123"
                   :receipt {:surface "irc"
                             :destination "#futon as <codex>"
                             :delivered? true
                             :note "ngircd-bridge"}}]
                 @calls)))))))

(deftest invoke-delivery-relays-over-ws-when-local-recorder-unavailable
  (testing "POST /api/alpha/invoke-delivery succeeds via WS relay fallback"
    (let [calls (atom [])
          handler (make-handler)
          body (json/generate-string {"agent-id" "codex-1"
                                      "invoke-trace-id" "invoke-456"
                                      "surface" "irc"
                                      "destination" "#futon as <codex>"
                                      "delivered" true
                                      "note" "ngircd-bridge"})]
      (with-redefs [futon3c.transport.http/*resolve-delivery-recorder* (fn [] nil)
                    ws-invoke/send-frame!
                    (fn [agent-id payload]
                      (swap! calls conj {:agent-id agent-id :payload payload})
                      true)]
        (let [response (post handler "/api/alpha/invoke-delivery" body)
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (false? (:recorded parsed)))
          (is (true? (:relayed parsed)))
          (is (= [{:agent-id "codex-1"
                   :payload {"type" "invoke_delivery"
                             "agent_id" "codex-1"
                             "invoke_trace_id" "invoke-456"
                             "surface" "irc"
                             "destination" "#futon as <codex>"
                             "delivered" true
                             "note" "ngircd-bridge"}}]
                 @calls)))))))

(deftest invoke-delivery-validates-required-fields
  (testing "POST /api/alpha/invoke-delivery rejects missing trace id"
    (let [handler (make-handler)
          body (json/generate-string {"agent-id" "codex-1"})
          response (post handler "/api/alpha/invoke-delivery" body)
          parsed (parse-body response)]
      (is (= 400 (:status response)))
      (is (= "missing-invoke-trace-id" (:err parsed))))))

;; =============================================================================
;; GET /health tests
;; =============================================================================

(deftest health-returns-agent-and-session-counts
  (testing "GET /health returns agent/session counts"
    (let [handler (make-handler)
          response (get-req handler "/health")]
      (is (= 200 (:status response)))
      (let [parsed (parse-body response)]
        (is (= "ok" (:status parsed)))
        (is (= 3 (:agents parsed)))
        (is (= 0 (:sessions parsed)))))))

(deftest health-includes-agent-summary
  (testing "GET /health includes per-agent summary for live registered agents"
    (register-mock-agent! "codex-1" :codex)
    (let [handler (make-handler)
          response (get-req handler "/health")]
      (is (= 200 (:status response)))
      (let [parsed (parse-body response)
            agent (get-in parsed [:agent-summary :codex-1])]
        (is (= "ok" (:status parsed)))
        (is (= 3 (:agents parsed)))
        (is (= 0 (:sessions parsed)))
        (is (= "codex" (:type agent)))
        (is (string? (:last-active agent)))
        (is (instance? java.time.Instant (java.time.Instant/parse (:last-active agent))))
        (is (= ["explore" "edit"] (:capabilities agent)))))))

(deftest health-omits-unbounded-evidence-count
  ;; Retired contract (2026-11-07): this test was `health-includes-evidence-count`,
  ;; asserting an :evidence total on /health. That total was an unbounded
  ;; full-store XTDB count and was deliberately removed from the liveness
  ;; endpoint (futon1a#5, 2026-07-04; see the note in handle-health). The
  ;; test now pins the removal: /health must NOT grow an unbounded evidence
  ;; scan again. If store-size observability is wanted, it must arrive as a
  ;; bounded/maintained metric with its own test.
  (testing "GET /health does not perform an unbounded evidence count on the hot path"
    (let [handler (make-handler)
          response (get-req handler "/health")]
      (is (= 200 (:status response)))
      (let [parsed (parse-body response)]
        (is (= "ok" (:status parsed)))
        (is (= 3 (:agents parsed)))
        (is (= 0 (:sessions parsed)))
        (is (not (contains? parsed :evidence))
            ":evidence total was removed (futon1a#5); do not re-add an unbounded count")))))

(deftest health-includes-irc-send-hint
  (testing "GET /health includes IRC relay availability and send-base hint from config"
    (let [handler (make-handler {:irc-send-fn (fn [_channel _from _text] :ok)
                                 :irc-send-base "http://172.236.28.208:7070"})
          response (get-req handler "/health")
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (= "ok" (:status parsed)))
      (is (= true (:irc-relay-configured parsed)))
      (is (= "http://172.236.28.208:7070" (:irc-send-base parsed))))))

(deftest health-includes-queue-hardening-status
  (testing "GET /health includes red A3 status when one hardening gate is off"
    (with-system-properties
      {"FUTON3C_DURABLE_QUEUE" "true"
       "FUTON3C_DRAINER_V2" "false"
       "FUTON3C_REPL_THROUGH_QUEUE" "true"}
      (fn []
        (let [handler (make-handler)
              response (get-req handler "/health")
              parsed (parse-body response)
              queue-hardening (:queue-hardening parsed)]
          (is (= 200 (:status response)))
          (is (= "ok" (:status parsed)))
          (is (= false (:ok? queue-hardening)))
          (is (= false (get-in queue-hardening [:gates :drainer-v2])))
          (is (= ["drainer-v2"] (:degraded queue-hardening))))))))

(deftest health-includes-uptime
  (testing "GET /health includes started-at and non-decreasing uptime seconds"
    (let [handler (make-handler)
          response-1 (get-req handler "/health")
          parsed-1 (parse-body response-1)
          uptime-1 (:uptime-seconds parsed-1)
          started-at (:started-at parsed-1)]
      (Thread/sleep 1200)
      (let [response-2 (get-req handler "/health")
            parsed-2 (parse-body response-2)
            uptime-2 (:uptime-seconds parsed-2)]
        (is (= 200 (:status response-1)))
        (is (= 200 (:status response-2)))
        (is (= "ok" (:status parsed-1)))
        (is (= 3 (:agents parsed-1)))
        (is (= 0 (:sessions parsed-1)))
        (is (string? started-at))
        (is (instance? java.time.Instant (java.time.Instant/parse started-at)))
        (is (integer? uptime-1))
        (is (integer? uptime-2))
        (is (<= 0 uptime-1))
        (is (<= uptime-1 uptime-2))))))

;; =============================================================================
;; GET/POST /api/alpha/evidence tests
;; =============================================================================

(deftest evidence-query-returns-entries
  (testing "GET /api/alpha/evidence returns newest-first entries and supports filters"
    (let [handler (make-handler)
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-1"}
                             :type :coordination
                             :claim-type :step
                             :author "claude"
                             :session-id "sess-1"
                             :body {:k "older"}
                             :tags [:project/x]})
          _ (Thread/sleep 5)
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-2"}
                             :type :reflection
                             :claim-type :conclusion
                             :author "codex"
                             :session-id "sess-2"
                             :body {:k "newer"}
                             :tags [:project/y]})
          response (get-req-with-query handler "/api/alpha/evidence" "author=codex")
          parsed (parse-body response)
          entries (:entries parsed)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= 1 (:count parsed)))
      (is (= 1 (count entries)))
      (is (= "codex" (:evidence/author (first entries))))
      (is (= "reflection" (:evidence/type (first entries)))))))

(deftest evidence-author-filter-is-pushed-to-backend
  (testing "GET /api/alpha/evidence pushes author into the backend query"
    (let [handler (make-handler)
          seen-query (atom nil)]
      (with-redefs [estore/query* (fn [_store query]
                                    (reset! seen-query query)
                                    [])]
        (let [response (get-req-with-query handler "/api/alpha/evidence" "author=codex")]
          (is (= 200 (:status response)))
          (is (= "codex" (:query/author @seen-query))))))))

(deftest evidence-limit-is-pushed-to-backend-without-app-filters
  (testing "GET /api/alpha/evidence?limit=N pushes the limit when no app-only filters are present"
    (let [handler (make-handler)
          seen-query (atom nil)]
      (with-redefs [estore/query* (fn [_store query]
                                    (reset! seen-query query)
                                    [])]
        (let [response (get-req-with-query handler "/api/alpha/evidence" "limit=5")]
          (is (= 200 (:status response)))
          (is (= 5 (:query/limit @seen-query))))))))

(deftest evidence-session-and-pattern-filters-are-pushed-to-backend
  (testing "session-id/pattern-id requests stay bounded instead of degrading to backend params={}"
    (let [handler (make-handler)
          seen-query (atom nil)]
      (with-redefs [estore/query* (fn [_store query]
                                    (reset! seen-query query)
                                    [])]
        (let [response (get-req-with-query
                        handler
                        "/api/alpha/evidence"
                        "session-id=sess-1&pattern-id=agent%2Fpause&limit=7")]
          (is (= 200 (:status response)))
          (is (= "sess-1" (:query/session-id @seen-query)))
          (is (= :agent/pause (:query/pattern-id @seen-query)))
          (is (= 7 (:query/limit @seen-query))))))))

(deftest evidence-query-defaults-to-bounded-backend-page
  (testing "GET /api/alpha/evidence without query params pushes a default page limit"
    (let [handler (make-handler)
          seen-query (atom nil)]
      (with-redefs [estore/query* (fn [_store query]
                                    (reset! seen-query query)
                                    [])]
        (let [response (get-req handler "/api/alpha/evidence")]
          (is (= 200 (:status response)))
          (is (= 100 (:query/limit @seen-query))))))))


(deftest evidence-query-stamps-the-default-it-applied
  (testing "AR-43: a broad page stamps its defaulted window; an explicit since is stamped not-defaulted"
    (let [handler (make-handler)]
      (with-redefs [estore/query* (fn [_store _query] [])]
        (let [broad (parse-body (get-req handler "/api/alpha/evidence"))]
          (is (true? (get-in broad [:window :defaulted?])))
          (is (some? (get-in broad [:window :since])))
          (is (true? (:count-post-window? broad)))
          (is (= 0 (:count broad))))
        (let [explicit (parse-body
                        (get-req-with-query handler "/api/alpha/evidence"
                                            "since=1970-01-01T00:00:00Z"))]
          (is (false? (get-in explicit [:window :defaulted?])))
          (is (= "1970-01-01T00:00:00Z" (get-in explicit [:window :since]))))))))

(deftest evidence-count-author-filter-is-pushed-to-backend
  (testing "GET /api/alpha/evidence/count pushes author into the backend count query"
    (let [handler (make-handler)
          seen-query (atom nil)]
      (with-redefs [estore/count* (fn [_store query]
                                    (reset! seen-query query)
                                    0)]
        (let [response (get-req-with-query handler "/api/alpha/evidence/count" "author=codex")]
          (is (= 200 (:status response)))
          (is (= "codex" (:query/author @seen-query))))))))

(deftest evidence-get-by-id-and-chain
  (testing "GET /api/alpha/evidence/:id and /chain return expected payload"
    (let [root (-> (estore/append! {:subject {:ref/type :session :ref/id "sess-chain"}
                                    :type :coordination
                                    :claim-type :goal
                                    :author "claude"
                                    :session-id "sess-chain"
                                    :body {:msg "root"}
                                    :tags [:chain]})
                   :entry)
          child (-> (estore/append! {:subject {:ref/type :session :ref/id "sess-chain"}
                                     :type :coordination
                                     :claim-type :step
                                     :author "claude"
                                     :session-id "sess-chain"
                                     :in-reply-to (:evidence/id root)
                                     :body {:msg "child"}
                                     :tags [:chain]})
                    :entry)
          handler (make-handler)
          get-response (get-req handler (str "/api/alpha/evidence/" (:evidence/id child)))
          get-parsed (parse-body get-response)
          chain-response (get-req handler (str "/api/alpha/evidence/" (:evidence/id child) "/chain"))
          chain-parsed (parse-body chain-response)]
      (is (= 200 (:status get-response)))
      (is (true? (:ok get-parsed)))
      (is (= (:evidence/id child) (get-in get-parsed [:entry :evidence/id])))
      (is (= 200 (:status chain-response)))
      (is (true? (:ok chain-parsed)))
      (is (= 2 (count (:chain chain-parsed))))
      (is (= (:evidence/id root) (get-in chain-parsed [:chain 0 :evidence/id])))
      (is (= (:evidence/id child) (get-in chain-parsed [:chain 1 :evidence/id]))))))

(deftest evidence-create-route-accepts-json
  (testing "POST /api/alpha/evidence appends an entry and returns 201"
    (let [handler (make-handler)
          body (json/generate-string
                {"subject" {"ref/type" "session" "ref/id" "sess-post"}
                 "type" "coordination"
                 "claim-type" "step"
                 "author" "codex"
                 "session-id" "sess-post"
                 "body" {"msg" "hello"}
                 "tags" ["api" "write"]})
          response (post handler "/api/alpha/evidence" body)
          parsed (parse-body response)
          entry-id (:evidence/id parsed)]
      (is (= 201 (:status response)))
      (is (true? (:ok parsed)))
      (is (string? entry-id))
      (is (some? (estore/get-entry entry-id))))))

(deftest evidence-create-normalizes-memory-witness-enum
  (testing "JSON outcome evidence remains usable by the typed PUR guard"
    (let [handler (make-handler)
          body
          (json/generate-string
           {"subject" {"ref/type" "task" "ref/id" "phase3/http-witness"}
            "type" "pattern-outcome"
            "claim-type" "observation"
            "author" "independent-checker"
            "body"
            {"memory-outcome/witness-status" "independently-witnessed"
             "exit" 0}})
          response (post handler "/api/alpha/evidence" body)
          parsed (parse-body response)
          stored (estore/get-entry (:evidence/id parsed))]
      (is (= 201 (:status response)))
      (is (= :independently-witnessed
             (get-in stored
                     [:evidence/body
                      :memory-outcome/witness-status]))))))

(deftest evidence-create-transport-failures-are-retryable
  (testing "outbox clients receive 503, not a terminal shape-like 400"
    (is (= 400 (#'http/append-error-status :store-serialization)))
    (is (= 503 (#'http/append-error-status :store-timeout)))
    (is (= 503 (#'http/append-error-status :store-unreachable)))
    (is (= 503 (#'http/append-error-status :store-rejected)))))

(deftest evidence-create-coalesces-the-same-stable-id
  (let [in-flight (var-get #'http/!evidence-appends-in-flight)]
    (reset! in-flight #{})
    (try
      (is (#'http/claim-evidence-append! "stable-id"))
      (is (not (#'http/claim-evidence-append! "stable-id")))
      (is (#'http/claim-evidence-append! "other-id"))
      (finally
        (reset! in-flight #{})))))

(deftest evidence-count-returns-total
  (testing "GET /api/alpha/evidence/count returns total evidence count"
    (let [_ (estore/append! {:subject {:ref/type :session :ref/id "sess-count-1"}
                             :type :coordination
                             :claim-type :step
                             :author "codex"
                             :session-id "sess-count-1"
                             :body {:msg "one"}
                             :tags [:alpha]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-count-2"}
                             :type :coordination
                             :claim-type :step
                             :author "claude"
                             :session-id "sess-count-2"
                             :body {:msg "two"}
                             :tags [:beta]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-count-3"}
                             :type :reflection
                             :claim-type :conclusion
                             :author "tickle"
                             :session-id "sess-count-3"
                             :body {:msg "three"}
                             :tags [:gamma]})
          handler (make-handler)
          response (get-req handler "/api/alpha/evidence/count")
          parsed (parse-body response)
          session-response (get-req-with-query handler "/api/alpha/evidence/count" "session-id=sess-count-2")
          session-parsed (parse-body session-response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= 3 (:count parsed)))
      (is (= 200 (:status session-response)))
      (is (true? (:ok session-parsed)))
      (is (= 1 (:count session-parsed))))))

(deftest evidence-count-filters-by-tag
  (testing "GET /api/alpha/evidence/count?tag=foo counts only matching tags"
    (let [_ (estore/append! {:subject {:ref/type :session :ref/id "sess-tag-1"}
                             :type :coordination
                             :claim-type :step
                             :author "codex"
                             :session-id "sess-tag-1"
                             :body {:msg "a"}
                             :tags [:foo]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-tag-2"}
                             :type :reflection
                             :claim-type :conclusion
                             :author "claude"
                             :session-id "sess-tag-2"
                             :body {:msg "b"}
                             :tags [:bar]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-tag-3"}
                             :type :coordination
                             :claim-type :step
                             :author "codex"
                             :session-id "sess-tag-3"
                             :body {:msg "c"}
                             :tags [:foo :bar]})
          handler (make-handler)
          response (get-req-with-query handler "/api/alpha/evidence/count" "tag=foo")
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= 2 (:count parsed))))))

(deftest evidence-count-filters-by-author
  (testing "GET /api/alpha/evidence/count?author=alice counts only matching author"
    (let [_ (estore/append! {:subject {:ref/type :session :ref/id "sess-author-1"}
                             :type :coordination
                             :claim-type :step
                             :author "alice"
                             :session-id "sess-author-1"
                             :body {:msg "a"}
                             :tags [:author]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-author-2"}
                             :type :coordination
                             :claim-type :step
                             :author "bob"
                             :session-id "sess-author-2"
                             :body {:msg "b"}
                             :tags [:author]})
          _ (estore/append! {:subject {:ref/type :session :ref/id "sess-author-3"}
                             :type :reflection
                             :claim-type :conclusion
                             :author "alice"
                             :session-id "sess-author-3"
                             :body {:msg "c"}
                             :tags [:author]})
          handler (make-handler)
          response (get-req-with-query handler "/api/alpha/evidence/count" "author=alice")
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (= 2 (:count parsed))))))

;; =============================================================================
;; Encyclopedia route tests
;; =============================================================================

(deftest encyclopedia-corpuses-lists-local-corpora
  (testing "GET /fulab/encyclopedia/corpuses lists corpus ids + counts"
    (with-temp-dir
      (fn [dir]
        (write-corpus! dir "11a"
                       [{:entry/id "e1" :entry/title "Entry One"}
                        {:entry/id "e2" :entry/title "Entry Two"}])
        (write-corpus! dir "14x"
                       [{:entry/id "e3" :entry/title "Entry Three"}])
        (spit (io/file dir "README.txt") "ignore me")
        (let [handler (make-handler {:encyclopedia {:corpus-root (.getAbsolutePath dir)}})
              response (get-req handler "/fulab/encyclopedia/corpuses")
              parsed (parse-body response)
              by-id (->> (:corpuses parsed)
                         (map (juxt :corpus/id identity))
                         (into {}))]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= 2 (count (:corpuses parsed))))
          (is (= 2 (:corpus/count (get by-id "11a"))))
          (is (= 1 (:corpus/count (get by-id "14x"))))
          (is (= "planetmath" (:corpus/source (get by-id "11a")))))))))

(deftest encyclopedia-entries-supports-pagination
  (testing "GET /fulab/encyclopedia/:corpus/entries returns paginated summaries"
    (with-temp-dir
      (fn [dir]
        (write-corpus! dir "11a"
                       [{:entry/id "e1" :entry/title "Entry One" :entry/type :def
                         :entry/msc-codes ["11A"] :entry/related ["e2"]
                         :entry/body "full-text-1"}
                        {:entry/id "e2" :entry/title "Entry Two" :entry/type :theorem
                         :entry/msc-codes ["11B"] :entry/related ["e1"]
                         :entry/body "full-text-2"}])
        (let [handler (make-handler {:encyclopedia {:corpus-root (.getAbsolutePath dir)}})
              response (get-req-with-query handler
                                           "/fulab/encyclopedia/11a/entries"
                                           "limit=1&offset=1")
              parsed (parse-body response)
              first-entry (first (:entries parsed))]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "11a" (:corpus parsed)))
          (is (= 2 (:total parsed)))
          (is (= 1 (:limit parsed)))
          (is (= 1 (:offset parsed)))
          (is (= 1 (count (:entries parsed))))
          (is (= "e2" (:entry/id first-entry)))
          (is (nil? (:entry/body first-entry))))))))

(deftest encyclopedia-entries-missing-corpus-returns-404
  (testing "GET /fulab/encyclopedia/:corpus/entries missing corpus -> 404"
    (with-temp-dir
      (fn [dir]
        (let [handler (make-handler {:encyclopedia {:corpus-root (.getAbsolutePath dir)}})
              response (get-req handler "/fulab/encyclopedia/missing/entries")
              parsed (parse-body response)]
          (is (= 404 (:status response)))
          (is (false? (:ok parsed)))
          (is (= "corpus-not-found" (:err parsed))))))))

(deftest encyclopedia-entry-route-handles-url-encoded-id
  (testing "GET /fulab/encyclopedia/:corpus/entry/:id decodes %2F in entry id"
    (with-temp-dir
      (fn [dir]
        (write-corpus! dir "11a"
                       [{:entry/id "id/with/slash"
                         :entry/title "Slash ID"
                         :entry/body "full text"}])
        (let [handler (make-handler {:encyclopedia {:corpus-root (.getAbsolutePath dir)}})
              response (get-req handler "/fulab/encyclopedia/11a/entry/id%2Fwith%2Fslash")
              parsed (parse-body response)]
          (is (= 200 (:status response)))
          (is (true? (:ok parsed)))
          (is (= "id/with/slash" (get-in parsed [:entry :entry/id])))
          (is (= "full text" (get-in parsed [:entry :entry/body]))))))))

(deftest encyclopedia-entry-missing-returns-404
  (testing "GET /fulab/encyclopedia/:corpus/entry/:id missing entry -> 404"
    (with-temp-dir
      (fn [dir]
        (write-corpus! dir "11a"
                       [{:entry/id "e1" :entry/title "Entry One"}])
        (let [handler (make-handler {:encyclopedia {:corpus-root (.getAbsolutePath dir)}})
              response (get-req handler "/fulab/encyclopedia/11a/entry/nope")
              parsed (parse-body response)]
          (is (= 404 (:status response)))
          (is (false? (:ok parsed)))
          (is (= "entry-not-found" (:err parsed))))))))

;; =============================================================================
;; Content-Type and unknown endpoint tests
;; =============================================================================

(deftest all-responses-have-json-content-type
  (testing "every endpoint returns Content-Type: application/json"
    (let [handler (make-handler)]
      (doseq [[method uri body]
              [[:post "/dispatch" "{\"msg_id\":\"m\",\"payload\":\"x\",\"from\":\"claude-1\",\"to\":\"ghost\"}"]
               [:post "/presence" "{\"agent_id\":\"ghost\",\"metadata\":{\"ready\":true}}"]
               [:get "/session/nonexistent" nil]
               [:get "/health" nil]
               [:get "/nowhere" nil]]]
        (let [response (handler {:request-method method :uri uri :body body})]
          (is (= "application/json" (get-in response [:headers "Content-Type"]))
              (str "Expected JSON content type for " method " " uri)))))))

(deftest unknown-endpoint-returns-404
  (testing "unknown endpoint → 404 with JSON error"
    (let [handler (make-handler)
          response (get-req handler "/api/v2/mystery")]
      (is (= 404 (:status response)))
      (let [parsed (parse-body response)]
        (is (true? (:error parsed)))
        (is (= "not-found" (:code parsed)))))))

;; =============================================================================
;; start-server! test — real port binding (L7: verify-after-start)
;; =============================================================================

(deftest installed-handler-can-be-rebuilt-without-restarting-server
  (let [free-port (with-open [ss (java.net.ServerSocket. 0)]
                    (.getLocalPort ss))
        route-enabled? (atom false)
        constructions (atom 0)
        request! (fn []
                   (let [client (java.net.http.HttpClient/newHttpClient)
                         request (-> (java.net.http.HttpRequest/newBuilder
                                      (java.net.URI/create
                                       (str "http://localhost:" free-port "/new-route")))
                                     (.GET)
                                     (.build))]
                     (.send client request
                            (java.net.http.HttpResponse$BodyHandlers/ofString))))]
    (letfn [(build-handler []
              (swap! constructions inc)
              (let [route-enabled-at-construction? @route-enabled?]
                (with-meta
                  (fn [request]
                    (if (and route-enabled-at-construction?
                             (= "/new-route" (:uri request)))
                      {:status 200 :headers {} :body "new route"}
                      {:status 404 :headers {} :body "not found"}))
                  {:futon3c.transport.http/rebuild-fn build-handler})))]
      (let [server-info (http/start-server! (build-handler) free-port)]
        (try
          (is (= 404 (.statusCode (request!))))
          (is (= 1 @constructions))
          (reset! route-enabled? true)
          (http/rebuild-handler!)
          (is (= 200 (.statusCode (request!))))
          (is (= "new route" (.body (request!))))
          ;; One initial construction plus one explicit rebuild. Requests only
          ;; dereference the installed handler atom.
          (is (= 2 @constructions))
          (finally
            ((:server server-info))))))))

(deftest start-server-binds-and-verifies-port
  (testing "start-server! binds port and verifies it is listening (L7)"
    (let [;; Find a free port
          free-port (with-open [ss (java.net.ServerSocket. 0)]
                      (.getLocalPort ss))
          handler (make-handler)
          server-info (http/start-server! handler free-port)]
      (try
        (is (= free-port (:port server-info)))
        (is (fn? (:server server-info)))
        (is (string? (:started-at server-info)))
        ;; Verify the server responds
        (let [sock (java.net.Socket.)]
          (try
            (.connect sock (java.net.InetSocketAddress. "localhost" (int free-port)) 1000)
            (is true "Port is reachable")
            (finally (.close sock))))
        (finally
          ;; Graceful shutdown
          ((:server server-info)))))))

(deftest http-kit-shutdown-race-suppression
  (testing "expected shutdown races are suppressed only after stop begins"
    (let [submit-race (java.util.concurrent.RejectedExecutionException. "executor closed")
          close-race (java.nio.channels.ClosedChannelException.)]
      (is (true? (#'http/suppress-http-kit-error?
                  :stopped
                  "failed to submit task to executor service"
                  submit-race)))
      (is (true? (#'http/suppress-http-kit-error?
                  nil
                  "increase :queue-size if this happens often"
                  submit-race)))
      (is (true? (#'http/suppress-http-kit-error?
                  :stopped
                  "accept incoming request"
                  close-race)))
      (is (false? (#'http/suppress-http-kit-error?
                   :running
                   "failed to submit task to executor service"
                   submit-race)))
      (is (false? (#'http/suppress-http-kit-error?
                   :stopped
                   "some other message"
                   submit-race))))))

(deftest start-server-stop-closes-gracefully
  (testing "calling the stop function shuts down the server"
    (let [free-port (with-open [ss (java.net.ServerSocket. 0)]
                      (.getLocalPort ss))
          handler (make-handler)
          server-info (http/start-server! handler free-port)]
      ;; Stop the server
      ((:server server-info))
      ;; Give it a moment to release the port
      (Thread/sleep 200)
      ;; Port should no longer be listening
      (let [reachable? (try
                         (with-open [sock (java.net.Socket.)]
                           (.connect sock (java.net.InetSocketAddress. "localhost" (int free-port)) 500)
                           true)
                         (catch Exception _ false))]
        (is (not reachable?) "Port should be closed after shutdown")))))

(deftest start-server-stop-is-idempotent
  (testing "calling stop multiple times is safe and non-throwing"
    (let [free-port (with-open [ss (java.net.ServerSocket. 0)]
                      (.getLocalPort ss))
          handler (make-handler)
          server-info (http/start-server! handler free-port)
          stop! (:server server-info)]
      (is (fn? stop!))
      (is (nil? (stop!)))
      (is (nil? (stop!)))
      (Thread/sleep 200)
      (let [reachable? (try
                         (with-open [sock (java.net.Socket.)]
                           (.connect sock (java.net.InetSocketAddress. "localhost" (int free-port)) 500)
                           true)
                         (catch Exception _ false))]
        (is (not reachable?) "Port should remain closed after repeated stop calls")))))

;; =============================================================================
;; Portfolio inference endpoint tests
;; =============================================================================

(deftest portfolio-state-returns-belief-state
  (testing "GET /api/alpha/portfolio/state returns current belief state"
    (let [handler (make-handler)
          response (get-req handler "/api/alpha/portfolio/state")
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (map? (:state parsed)))
      (is (contains? (:state parsed) :step-count)))))

(deftest portfolio-step-returns-recommendation
  (testing "POST /api/alpha/portfolio/step runs AIF step and returns recommendation"
    (let [handler (make-handler {:evidence-store estore/!store})
          response (post handler "/api/alpha/portfolio/step"
                         (json/generate-string {:agenda-id "wm.close-s6.v1"
                                                :claim "Close S6 by stepping Portfolio Inference using THE-STACK"
                                                :observation-source {:kind "aif-stack"
                                                                     :path "futon5a/holes/stories/THE-STACK.aif.edn"}}))
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (true? (:ok parsed)))
      (is (string? (:recommendation parsed)))
      (is (contains? parsed :diagnostics))
      (is (contains? parsed :action))
      (is (string? (:run-id parsed)))
      (is (= "wm.close-s6.v1" (:agenda-id parsed)))
      (is (= {:before 0 :after 1} (:step-count parsed)))
      (is (= "futon5a/holes/stories/THE-STACK.aif.edn"
             (get-in parsed [:observation-source :path])))
      (is (= 4 (count (get-in parsed [:evidence :entries]))))
      (let [evidence-response (get-req-with-query handler
                                                  "/api/alpha/evidence"
                                                  "tag=portfolio,step")
            evidence-parsed (parse-body evidence-response)
            step-entry (first (:entries evidence-parsed))]
        (is (= 200 (:status evidence-response)))
        (is (= 1 (:count evidence-parsed)))
        (is (= "wm.close-s6.v1" (get-in step-entry [:evidence/body :run :agenda-id])))
        (is (= (:run-id parsed) (get-in step-entry [:evidence/body :run :run-id])))))))

(deftest aif-stack-live-rolls-forward-s6-agenda
  (testing "GET /api/alpha/aif-stack/live marks v1 rolled-forward, exposes v2 as documented-but-underspecified, and updates the S6 counter"
    (let [handler (make-handler {:evidence-store estore/!store})
          _step-response (post handler "/api/alpha/portfolio/step"
                               (json/generate-string {:agenda-id "wm.close-s6.v1"
                                                      :claim "Close S6 by stepping Portfolio Inference using THE-STACK"
                                                     :observation-source {:kind "aif-stack"
                                                                           :path "futon5a/holes/stories/THE-STACK.aif.edn"}}))
          ;; The candidate queue is a generated artifact
          ;; (futon5a/data/stack-stereolithography-priority-queue.json) that is
          ;; not checked in; pin it to a small hermetic fixture so this test
          ;; verifies the endpoint's projection, not the live file's presence.
          queue-fixture (java.io.File/createTempFile "aif-stack-queue" ".json")
          _ (spit queue-fixture
                  (json/generate-string
                   {:generated-at "2026-11-07T00:00:00Z"
                    :runs [{:family/id "human-visible-inspectability"
                            :invariant/id "inv-hvi-1" :priority/score 1.0}
                           {:family/id "strategic-closure-specification"
                            :invariant/id "inv-scs-1" :priority/score 0.5}]}))
          response (with-redefs [futon3c.aif.stack-generator/stack-priority-queue-json-path
                                 (.getAbsolutePath queue-fixture)]
                     (get-req handler "/api/alpha/aif-stack/live"))
          parsed (parse-body response)
          s6-node (first (filter #(= "S6" (:id %)) (:stack-nodes parsed)))
          queue (get parsed :candidate-queue)
          inspectability (get-in queue [:by-leaf-family :inspectability])
          unmapped (get queue :unmapped-families)]
      (is (= 200 (:status response)))
      (is (= "wm.close-s6.v1" (get-in parsed [:reading :next-move :agenda :id])))
      (is (= "rolled-forward" (get-in parsed [:reading :next-move :agenda :status])))
      (is (= "portfolio-step-evidence"
             (get-in parsed [:reading :next-move :agenda :witness :kind])))
      (is (= "wm.close-s6.v1"
             (get-in parsed [:reading :next-move :agenda :witness :run :agenda-id])))
      (is (= 0
             (get-in parsed [:reading :next-move :agenda :witness :run :step-before])))
      (is (= 1
             (get-in parsed [:reading :next-move :agenda :witness :run :step-after])))
      (is (= "stack-self-step-count"
             (get-in parsed [:reading :next-move :agenda :effect-witness :kind])))
      (is (= 1
             (get-in parsed [:reading :next-move :agenda :effect-witness :after])))
      (is (= "wm.close-s6.v2"
             (get-in parsed [:reading :next-move :agenda :successor :id])))
      ;; Successor contract current since 2026-09-17 (SPEC-flat-removal,
      ;; 18fde4fe7): v2 is preregistered recommendation-grade with populated
      ;; fields — the earlier "documented-but-underspecified" assertions were
      ;; retired with that production change.
      (is (= "recommendation-grade"
             (get-in parsed [:reading :next-move :agenda :successor :status])))
      (is (= true
             (get-in parsed [:reading :next-move :agenda :successor :recommendation-grade?])))
      (is (= true
             (get-in parsed [:reading :next-move :agenda :successor :documented?])))
      (is (nil?
           (get-in parsed [:reading :next-move :agenda :successor :missing-fields]))
          "all successor fields are populated; nothing is missing")
      (is (contains? (get-in parsed [:reading :next-move :agenda :successor])
                     :populated-fields))
      (is (= futon3c.aif.stack-generator/s6-successor-specifically
             (get-in parsed [:reading :next-move :agenda :successor :specifically])))
      (is (= 1 (:live-self-step-count s6-node)))
      (is (= "PI loop step-count = 1; HGO spec-only" (:gap s6-node)))
      (is (string? (:generated-at queue)))
      (is (= 2 (:run-count queue)))
      (is (pos? (:top-rank inspectability)))
      (is (pos? (:item-count inspectability)))
      (is (some #(= "human-visible-inspectability" %) (:families inspectability)))
      (is (some #(= "strategic-closure-specification" (:family-id %)) unmapped)))))

(deftest war-machine-serves-cached-snapshot
  (testing "GET /api/alpha/war-machine returns the cached snapshot plus freshness metadata"
    (let [handler (make-handler)
          as-of (java.time.Instant/parse "2026-05-25T12:00:00Z")
          response (with-redefs [requiring-resolve
                                 (fn [sym]
                                   (case sym
                                     futon3c.wm.scheduler/ensure-started!
                                     (fn [] {:ok true})
                                     futon3c.wm.scheduler/snapshot-for-days
                                     (fn [days]
                                       (when (= 14 days)
                                         {:as-of as-of
                                          :payload {"window" {"days" 14}
                                                    "judgement"
                                                    {"mode" "steady"
                                                     "decision"
                                                     {"status" "abstained"
                                                      "refusals"
                                                      [{"target" "M-live"
                                                        "kind" "want-not-declared"}]}}}}))
                                     futon3c.wm.scheduler/status
                                     (fn []
                                       {:running? true
                                        :period-seconds 300
                                        :days-windows [14 90]})
                                     futon3c.wm.scheduler/request-window!
                                     (fn [_days] {:ok true})
                                     nil))
                                 futon3c.transport.http/current-vsatarcs-status
                                 (fn []
                                   {:available? true
                                    :build {:status :violation}
                                    :stories [{:story/id "leaf-invariants"
                                               :headline "drift"
                                               :build/status :violation}]
                                    :wm-escalation {:tier :warning}})]
                     (get-req-with-query handler "/api/alpha/war-machine" "days=14"))
          parsed (parse-body response)]
      (is (= 200 (:status response)))
      (is (= "*" (get-in response [:headers "Access-Control-Allow-Origin"])))
      (is (= 14 (get-in parsed [:window :days])))
      (is (= "steady" (get-in parsed [:judgement :mode])))
      ;; parse-body keywordizes top-level keys only; nested values stay
      ;; JSON-typed (strings), as in the pre-H3 assertions
      (is (= "abstained-readiness"
             (get-in parsed [:live-recommendation :status])))
      (is (nil?
           (get-in parsed
                   [:live-recommendation :recommendation])))
      (is (= {:want-not-declared 1}
             (into {} (map (fn [[k v]] [k (count v)]))
                   (get-in parsed
                           [:live-recommendation :refusals-by-kind]))))
      (is (= "not-yet-wired" (get-in parsed [:r14-gamma :status])))
      (is (= "cascade-beta" (get-in parsed [:r14-gamma :controller-kind])))
      (is (= true (get-in parsed [:vsatarcs-status :available?])))
      (is (= "violation" (get-in parsed [:vsatarcs-status :build :status])))
      (is (= "2026-05-25T12:00:00Z" (:as-of parsed)))
      (is (integer? (:scan-age-seconds parsed)))
      (is (= 300 (get-in parsed [:scheduler :period-seconds]))))))

(deftest r14-gamma-route-is-deleted-and-answers-not-yet-wired
  (testing "H3: the selection-gain γ route is deleted; the slot answers a typed
            :not-yet-wired for the H5 learned cascade β, never the old gain"
    (let [summary (with-redefs [requiring-resolve
                                (fn [sym]
                                  (case sym
                                    futon3c.aif.calibration/load-evidence
                                    (fn [] [])
                                    futon3c.aif.calibration/calibration-report
                                    (fn [_] {:paired-count 0
                                             :independent-paired-count 0
                                             :verdict :insufficient-data})
                                    nil))]
                    (#'http/r14-gamma-summary))]
      (is (= :not-yet-wired (:status summary)))
      (is (= :cascade-beta (:controller-kind summary)))
      (is (nil? (:gamma summary)))
      (is (nil? (:policy-outcome-samples summary)))
      (is (= :insufficient-data
             (get-in summary [:calibration-signal :verdict]))))))

(deftest war-machine-returns-503-while-background-warmup-starts
  (testing "GET /api/alpha/war-machine returns 503 and requests a background warmup when no snapshot exists yet"
    (let [handler (make-handler)
          requested-days (atom [])
          response (with-redefs [requiring-resolve
                                 (fn [sym]
                                   (case sym
                                     futon3c.wm.scheduler/ensure-started!
                                     (fn [] {:ok true})
                                     futon3c.wm.scheduler/snapshot-for-days
                                     (fn [_days] nil)
                                     futon3c.wm.scheduler/status
                                     (fn []
                                       {:running? true
                                        :period-seconds 300
                                        :days-windows [14 90]})
                                     futon3c.wm.scheduler/request-window!
                                     (fn [days]
                                       (swap! requested-days conj days)
                                       {:ok true})
                                     nil))]
                     (get-req-with-query handler "/api/alpha/war-machine" "days=90"))
          parsed (parse-body response)]
      (is (= 503 (:status response)))
      (is (= "*" (get-in response [:headers "Access-Control-Allow-Origin"])))
      (is (= "60" (get-in response [:headers "Retry-After"])))
      (is (= [90] @requested-days))
      (is (= "war-machine-snapshot-unavailable" (:error parsed)))
      (is (= 90 (:days parsed)))
      (is (= 60 (:retry-after-seconds parsed))))))

(deftest portfolio-heartbeat-rejects-invalid-json
  (testing "POST /api/alpha/portfolio/heartbeat with bad JSON returns 400"
    (let [handler (make-handler)
          response (post handler "/api/alpha/portfolio/heartbeat" "{bad")]
      (is (= 400 (:status response)))
      (is (false? (:ok (parse-body response)))))))

;; ---------------------------------------------------------------------------
;; AR-42: GET /api/alpha/test-registry/latest — which record covers a namespace.

(deftest test-registry-latest-names-the-record-and-types-its-absence
  ;; The handler reads the maintained sqlite ledger
  ;; (registry-sqlite/latest-run-for-namespace, AR-42 finding i), so the
  ;; fixture appends through a real temp sqlite backend — an atom backend
  ;; behind :evidence-store was never read by this route.
  (let [db-path (str (Files/createTempDirectory "http-test-registry-latest"
                                                (make-array java.nio.file.attribute.FileAttribute 0))
                     "/registry.db")
        backend (registry-sqlite/sqlite-backend db-path)
        append! (requiring-resolve 'futon3c.test-registry/append-record!)
        ;; an UNWARRANTED, failing run: the lookup must still find it, because a
        ;; warrant-filtering lookup would let it hide behind an older green run
        run (append! backend
                     {:kind :run :author "author" :run/id "r-latest-1"
                      :repo/root "/tmp/http-test-registry-latest"
                      :ran-at "2026-09-25T01:00:00Z" :finished-at "2026-09-25T01:00:01Z"
                      :command ["clojure" "-M:test" "-n" "demo-latest-test"]
                      :code-files {"src/demo.clj" "blob"} :test-files {"test/demo_test.clj" "t"}
                      :results {:tests 1 :assertions 1 :failures 1 :errors 0 :exit 1}
                      :postcheck {:status :matched} :warrant? false}
                     nil)
        config {:test-registry-backend backend}
        ask (fn [query-string]
              (http/handle-test-registry-latest
               {:request-method :get :uri "/api/alpha/test-registry/latest"
                :query-string query-string}
               config))
        body (fn [response] (json/parse-string (:body response) true))]
    (testing "a record that covers the namespace is named, not judged"
      (let [response (ask "namespace=demo-latest-test")]
        (is (= 200 (:status response)))
        (is (true? (get-in (body response) [:latest :found])))
        (is (= (:evidence/id run) (get-in (body response) [:latest :entry-id])))
        ;; the record itself is NOT in the body: the consumer reads it through
        ;; the evidence API and verifies the digest itself
        (is (nil? (get-in (body response) [:latest :payload])))))
    (testing "absence is a successful read with a typed reason"
      (let [response (ask "namespace=futon3c.no-such-test")]
        (is (= 200 (:status response)))
        (is (false? (get-in (body response) [:latest :found])))
        (is (= "no-run-for-namespace" (get-in (body response) [:latest :reason])))))
    ;; RETIRED (2026-11-07): "a scan that filled its window did not establish
    ;; absence" expected :scan-window-exhausted from a limit=1 query. This
    ;; endpoint no longer scans the evidence store — the sqlite
    ;; namespace→newest-run ledger is maintained at registration, so absence
    ;; is authoritative and there is no scan window to exhaust. The typed
    ;; scan-window absence contract survives on the scan authority
    ;; futon3c.test-registry/latest-run-for-namespace, covered by
    ;; futon3c.test-registry-test/latest-run-for-namespace-types-its-absence.
    (testing "a request with no namespace is malformed, not absent"
      (let [response (ask "")]
        (is (= 400 (:status response)))
        (is (= "namespace-required" (:reason (body response))))))))

(deftest xiang-agent-roster-takes-the-mission-from-the-clock-store
  (let [roster #'futon3c.transport.http/xiang-agent-roster]
    (with-redefs [futon3c.agency.registry/get-agent
                  (fn [id] (when (= id "codex-70") {:agent/id {:id/value "codex-70"} :agent/session-id "s1" :agent/metadata {:cwd "/x"}}))
                  futon3c.agency.clock-store/current-clock
                  (fn [id sid] (when (and (= id "codex-70") (= sid "s1")) {:mission-id " M-象-2000 "}))]
      (is (= "M-象-2000" (get-in (roster "codex-70") [:agent/metadata :mission-id])))
      (is (= "/x" (get-in (roster "codex-70") [:agent/metadata :cwd])) "metadata is merged, not replaced")
      (is (nil? (roster "nobody"))))))

;; --- turn-record-id threads from the invoke body to the render --------------
;; E-象-repl-cycle packet 1b: a body carrying turn-record-id reaches
;; prompt-line/render!, whose write lands on exactly that record. Fake
;; providers; the real provider registry is restored after.

(deftest invoke-body-turn-record-id-reaches-the-render
  (let [saved-providers (prompt-line/providers)
        dir (Files/createTempDirectory "xiang-http-record-"
                                       (make-array FileAttribute 0))
        store (turn-store/store (str dir))]
    (try
      (turn-store/write-record-id! store "turn-http1" {:turn_id "t1"})
      (prompt-line/reset-registry!)
      (prompt-line/register-provider!
       {:segment/id :pattern :provider "test" :budget-ms 100
        :fn (fn [_] {:segment/id :pattern :segment/provider "test"
                     :segment/value "~p9"
                     :segment/observed-at "2026-10-19T10:00:00Z"
                     :segment/basis {:evidence-ref "e-test" :scope {}}})})
      (binding [prompt-line/*turn-record-store* store]
        (let [header (#'http/wrap-surface-header "body" "emacs-repl" "joe"
                      "claude-17" nil "sess-1"
                      {:turn-record-id "turn-http1" :job-id "invoke-1"})]
          (is (str/includes? header "pattern ~p9")
              "the rendered header shows the fake pattern segment")
          (is (= [{:patterns ["~p9"] :at "2026-10-19T10:00:00Z" :job_id "invoke-1"}]
                 (:proposed_patterns (turn-store/read-record store "turn-http1")))
              "and it was written onto exactly that turn record, with the job id")
          ;; No record id: no write path at all.
          (#'http/wrap-surface-header "body" "emacs-repl" "joe"
                                      "claude-17" nil "sess-1" {:job-id "invoke-2"})
          (is (= 1 (count (:proposed_patterns (turn-store/read-record store "turn-http1")))))))
      (finally
        (prompt-line/reset-registry!)
        (doseq [p saved-providers] (prompt-line/register-provider! p))
        (delete-temp-tree! dir)))))

(deftest invoke-body-turn-record-id-is-read-from-either-key-form
  (is (= "turn-abc123" (#'http/payload-turn-record-id {:turn-record-id "turn-abc123"})))
  (is (= "turn-abc123" (#'http/payload-turn-record-id {"turn-record-id" "turn-abc123"})))
  (is (nil? (#'http/payload-turn-record-id {:turn-id "invoke-1"}))
      "turn-id is the job id and is never read as a record id"))

(deftest interrupt-job-worker-signals-the-exact-registered-thread
  (let [interrupted? (atom false)
        thread (proxy [Thread] []
                 (interrupt [] (reset! interrupted? true)))
        job-id "interrupt-worker-test"]
    (#'http/register-job-worker! job-id thread nil)
    (try
      (is (true? (#'http/interrupt-job-worker! job-id)))
      (is (true? @interrupted?))
      (is (nil? (#'http/interrupt-job-worker! job-id))
          "the worker registration is consumed exactly once")
      (finally
        (#'http/unregister-job-worker! job-id)))))
