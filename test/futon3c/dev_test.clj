(ns futon3c.dev-test
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agency.agent-pouch :as agent-pouch]
            [futon3c.agency.clock-store :as clock-store]
            [futon3c.agency.registry :as registry]
            [futon3c.agents.mfuton-invoke-override]
            [futon3c.agents.tickle-work-queue]
            [futon3c.agency.turn-queue :as turn-queue]
            [futon3c.blackboard]
            [futon3c.mfuton-mode :as mfuton-mode]
            [futon3c.evidence.store]
            [futon3c.evidence.boundary :as boundary]
            [futon3c.dev.invoke :as dev-invoke]
            [futon3c.dev.apm-conductor-v2 :as apm-v2]
            [futon3c.dev :as dev]))

(deftest pouch-unsolicited-route-targets-the-existing-claude-repl
  (let [call (atom nil)]
    (with-redefs [registry/get-agent
                  (fn [_]
                    {:agent/metadata {:emacs-socket "test-socket"}})
                  futon3c.blackboard/blackboard-eval!
                  (fn [elisp opts]
                    (reset! call {:elisp elisp :opts opts})
                    {:ok true})]
      (#'dev/deliver-pouch-unsolicited-to-repl!
       {:agent-id "claude-14"
        :session-id "session-14"
        :speaker (str "claude-14 " agent-pouch/agent-initiated-marker)
        :text "background result"})
      (is (= {:emacs-socket "test-socket"} (:opts @call)))
      (is (re-find #"claude-repl-find-buffer-by-session-id" (:elisp @call)))
      (is (re-find #"agent-chat-insert-message" (:elisp @call)))
      (is (re-find #"AGENT-INITIATED" (:elisp @call)))
      (is (re-find #"NOT A REPLY" (:elisp @call)))
      (is (re-find #"background result" (:elisp @call))))))

(deftest pouch-unsolicited-route-installation-is-load-dark
  (testing "OFF does not register or replace a sink"
    (let [registrations (atom [])]
      (with-redefs [agent-pouch/demux? (constantly false)
                    agent-pouch/set-unsolicited-sink!
                    #(swap! registrations conj %)]
        (is (nil? (dev/install-pouch-unsolicited-repl-sink!)))
        (is (empty? @registrations)))))
  (testing "ON registers the REPL adapter"
    (let [registrations (atom [])]
      (with-redefs [agent-pouch/demux? (constantly true)
                    agent-pouch/set-unsolicited-sink!
                    #(swap! registrations conj %)]
        (is (true? (dev/install-pouch-unsolicited-repl-sink!)))
        (is (= 1 (count @registrations)))
        (is (fn? (first @registrations)))))))

(deftest compatible-codex-ws-bridge-agent-detection
  (testing "existing codex ws-bridge registrations are recognized as reusable"
    (let [body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "codex"
                         :metadata {:ws-bridge? true}}})]
      (is (true? (#'dev/compatible-codex-ws-bridge-agent? "codex-1" body)))))
  (testing "non-ws-bridge entries are not treated as reusable bridge registrations"
    (let [body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "codex"
                         :metadata {:proxy? true}}})]
      (is (false? (#'dev/compatible-codex-ws-bridge-agent? "codex-1" body))))))

(deftest codex-ws-bridge-registration-classification
  (testing "fresh registration succeeds directly"
    (is (= {:ok? true :action :registered}
           (#'dev/classify-codex-ws-bridge-registration
            "codex-1" 201 "{\"ok\":true}" nil nil))))
  (testing "duplicate registration keeps a compatible existing ws-bridge agent"
    (let [existing-body (json/generate-string
                         {:ok true
                          :agent-id "codex-1"
                          :agent {:id {:id/value "codex-1" :id/type "continuity"}
                                  :type "codex"
                                  :metadata {:ws-bridge? true}}})]
      (is (= {:ok? true :action :kept-existing}
             (#'dev/classify-codex-ws-bridge-registration
              "codex-1" 409 "{\"ok\":false}" 200 existing-body)))))
  (testing "duplicate registration fails loudly on incompatible, fresh existing state"
    (let [recent (str (java.time.Instant/now))
          existing-body (json/generate-string
                         {:ok true
                          :agent-id "codex-1"
                          :agent {:id {:id/value "codex-1" :id/type "continuity"}
                                  :type "codex"
                                  :last-active recent
                                  :metadata {:proxy? true}}})
          result (#'dev/classify-codex-ws-bridge-registration
                  "codex-1" 409 "{\"ok\":false}" 200 existing-body
                  :stale-threshold-ms 600000)]
      (is (false? (:ok? result)))
      (is (= :conflict (:action result)))))
  (testing "duplicate registration signals stale-reclaim when the existing record is abandoned"
    (let [old (str (java.time.Instant/ofEpochMilli
                    (- (System/currentTimeMillis) (* 2 60 60 1000))))
          existing-body (json/generate-string
                         {:ok true
                          :agent-id "codex-1"
                          :agent {:id {:id/value "codex-1" :id/type "continuity"}
                                  :type "codex"
                                  :last-active old
                                  :metadata {:proxy? true}}})
          result (#'dev/classify-codex-ws-bridge-registration
                  "codex-1" 409 "{\"ok\":false}" 200 existing-body
                  :stale-threshold-ms 600000)]
      (is (false? (:ok? result)))
      (is (= :stale-reclaim (:action result)))
      (is (string? (:message result))))))

(deftest context-result-map-emits-compact-structural-packet
  (let [results [{:id "coordination/capability-gate"
                  :title "Capability Gate"
                  :score 0.875
                  :path "/home/joe/code/futon3/library/coordination/capability-gate.flexiarg"
                  :rationale "hotword overlap on capability + gate"
                  :hotwords #{"capability" "gate"}
                  :tokipona "open the gate"
                  :sigil "⚖/衡"
                  :sigils "⚖/衡 🧭/引"
                  :energy :medium
                  :if "A capability boundary is implicit"
                  :however "Implicit boundaries create fake actionability"
                  :then "Make the capability boundary explicit"
                  :because "Honest action selection requires real substrate"
                  :next-steps ["enumerate targets" "record receipts"]}]
        packet (#'dev/context-result-map results)
        first-result (first packet)]
    (is (= 1 (count packet)))
    (is (= "coordination/capability-gate" (:id first-result)))
    (is (= 1 (:rank first-result)))
    (is (= "futon3a" (:retrieval-source first-result)))
    (is (= "embeddings" (:retrieval-method first-result)))
    (is (= ["capability" "gate"] (:hotwords first-result)))
    (is (= ["⚖/衡" "🧭/引"] (:sigils first-result)))
    (is (= "medium" (:energy first-result)))
    (is (= "Make the capability boundary explicit" (:then first-result)))
    (is (= ["enumerate targets" "record receipts"] (:next-steps first-result)))))

(deftest codex-record-reclaimable-as-stale-only-for-old-codex-same-id
  (testing "refuses reclaim when id does not match"
    (let [recent (str (java.time.Instant/ofEpochMilli
                       (- (System/currentTimeMillis) (* 24 60 60 1000))))
          body (json/generate-string
                {:ok true
                 :agent-id "codex-2"
                 :agent {:id {:id/value "codex-2" :id/type "continuity"}
                         :type "codex"
                         :last-active recent}})]
      (is (false? (#'dev/codex-record-reclaimable-as-stale? "codex-1" body 600000)))))
  (testing "refuses reclaim when type is not :codex"
    (let [old (str (java.time.Instant/ofEpochMilli
                    (- (System/currentTimeMillis) (* 24 60 60 1000))))
          body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "claude"
                         :last-active old}})]
      (is (false? (#'dev/codex-record-reclaimable-as-stale? "codex-1" body 600000)))))
  (testing "refuses reclaim when last-active is missing"
    (let [body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "codex"}})]
      (is (false? (#'dev/codex-record-reclaimable-as-stale? "codex-1" body 600000)))))
  (testing "refuses reclaim when last-active is within threshold"
    (let [recent (str (java.time.Instant/now))
          body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "codex"
                         :last-active recent}})]
      (is (false? (#'dev/codex-record-reclaimable-as-stale? "codex-1" body 600000)))))
  (testing "allows reclaim for matching old codex record"
    (let [old (str (java.time.Instant/ofEpochMilli
                    (- (System/currentTimeMillis) (* 24 60 60 1000))))
          body (json/generate-string
                {:ok true
                 :agent-id "codex-1"
                 :agent {:id {:id/value "codex-1" :id/type "continuity"}
                         :type "codex"
                         :last-active old}})]
      (is (true? (#'dev/codex-record-reclaimable-as-stale? "codex-1" body 600000))))))

(deftest codex-ws-bridge-exception-summary
  (testing "blank top-level exception messages fall back to the root cause"
    (let [e (RuntimeException. nil (IllegalStateException. "connection refused"))]
      (is (= "IllegalStateException: connection refused"
             (#'dev/exception-summary e))))))

(deftest codex-ws-bridge-unreachable-network-detection
  (testing "nested connect failures are treated as unreachable"
    (let [e (RuntimeException. "wrap" (java.net.ConnectException. "timed out"))]
      (is (true? (#'dev/unreachable-network-exception? e)))))
  (testing "non-network failures do not pause the bridge"
    (is (false? (#'dev/unreachable-network-exception?
                 (IllegalStateException. "bad payload"))))))

(deftest codex-ws-bridge-repeated-failure-tracking
  (testing "identical failures emit once immediately and then on the throttle interval"
    (let [state* (atom nil)]
      (is (= {:count 1 :first? true :emit? true}
             (#'dev/note-repeated-failure! state* "exception: boom" 3)))
      (is (= {:count 2 :first? false :emit? false}
             (#'dev/note-repeated-failure! state* "exception: boom" 3)))
      (is (= {:count 3 :first? false :emit? true}
             (#'dev/note-repeated-failure! state* "exception: boom" 3)))))
  (testing "clearing a repeated failure reports recovery only after multiple attempts"
    (let [state* (atom {:detail "exception: boom" :count 4})
          output (with-out-str
                   (#'dev/clear-repeated-failure! state* "[dev] codex ws bridge registration"))]
      (is (nil? @state*))
      (is (.contains output "recovered after 4 attempts")))))

(deftest status-reports-agent-routes-and-counts
  (testing "dev/status distinguishes registration from invocability"
    (with-redefs [futon3c.agency.registry/registered-agents
                  (fn [] [{:id/value "codex-1" :id/type :continuity}
                          {:id/value "slot-1" :id/type :continuity}])
                  futon3c.agency.registry/registry-status
                  (fn []
                    {:count 2
                     :ws-connected []
                     :agents {"codex-1" {:type :codex
                                         :status :idle
                                         :last-active "2026-03-29T13:33:33Z"
                                         :invoke-route :local
                                         :invoke-ready? true
                                         :invoke-diagnostic "local invoke-fn registered"
                                         :metadata {:ws-bridge? true}}
                              "slot-1" {:type :codex
                                        :status :idle
                                        :last-active "2026-03-29T13:33:33Z"
                                        :invoke-route :none
                                        :invoke-ready? false
                                        :invoke-diagnostic "no local invoke-fn and no ws bridge"
                                        :metadata {}}}})
                  futon3c.evidence.store/query* (fn [_ _] [])
                  futon3c.agents.tickle-work-queue/queue-status (fn [_] {:completed 0 :remaining 0})]
      (let [result (dev/status)]
        (is (= {:registered 2
                :invocable 1
                :local 1
                :ws 0
                :unreachable 1
                :inbound-ws-connected 0}
               (:agent-counts result)))
        (is (= :local (get-in result [:agents "codex-1" :invoke-route])))
        (false? (get-in result [:agents "slot-1" :invoke-ready?]))))))

(deftest codex-lane-runtime-state-reports-live-control
  (let [old-status @dev/!codex-status
        old-controls @dev/!invoke-controls]
    (try
      (reset! dev/!codex-status
              {"codex-1" {:agent-id "codex-1"
                          :turn-count 2
                          :phase :completed
                          :lifecycle-status :resting
                          :prompt-preview "Multiply by 2"
                          :result-preview "153578"}})
      (reset! dev/!invoke-controls
              {"codex-1" {:registered-at "2026-03-29T14:00:00Z"}})
      (let [result (dev/codex-lane-runtime-state "codex-1")]
        (is (= 2 (:turn-count result)))
        (is (= :completed (:phase result)))
        (is (true? (:interrupt-available? result)))
        (is (= "2026-03-29T14:00:00Z"
               (:invoke-control-registered-at result))))
      (finally
        (reset! dev/!codex-status old-status)
        (reset! dev/!invoke-controls old-controls)))))

(deftest clear-codex-lane-runtime-state-drops-cached-status
  (let [old-status @dev/!codex-status
        old-controls @dev/!invoke-controls]
    (try
      (reset! dev/!codex-status {"codex-1" {:turn-count 1}})
      (reset! dev/!invoke-controls {"codex-1" {:registered-at "now"}})
      (is (true? (dev/clear-codex-lane-runtime-state! "codex-1")))
      (is (nil? (get @dev/!codex-status "codex-1")))
      (is (nil? (get @dev/!invoke-controls "codex-1")))
      (finally
        (reset! dev/!codex-status old-status)
        (reset! dev/!invoke-controls old-controls)))))

(deftest codex-lane-runtime-state-uses-persisted-rollout-turn-count
  (let [old-status @dev/!codex-status
        old-controls @dev/!invoke-controls
        root (.toFile (java.nio.file.Files/createTempDirectory "codex-rollout-test"
                                                               (make-array java.nio.file.attribute.FileAttribute 0)))
        session-id "019d39df-087c-7310-87c2-c4e419e449ae"
        session-dir (io/file root "2026" "03" "29")
        rollout-file (io/file session-dir (str "rollout-2026-03-29T14-53-31-" session-id ".jsonl"))]
    (try
      (.mkdirs session-dir)
      (spit rollout-file
            (str
             (json/generate-string {:type "session_meta"
                                    :payload {:id session-id}})
             "\n"
             (json/generate-string {:type "response_item"
                                    :payload {:type "message"
                                              :role "user"
                                              :content [{:type "input_text"
                                                         :text "turn one"}]}})
             "\n"
             (json/generate-string {:type "response_item"
                                    :payload {:type "message"
                                              :role "assistant"
                                              :content [{:type "output_text"
                                                         :text "ok"}]}})
             "\n"
             (json/generate-string {:type "response_item"
                                    :payload {:type "message"
                                              :role "user"
                                              :content [{:type "input_text"
                                                         :text "turn two"}]}})
             "\n"))
      (reset! dev/!codex-status {"codex-1" {:agent-id "codex-1"
                                            :session-id session-id
                                            :phase :completed}})
      (reset! dev/!invoke-controls {})
      (reset! (var-get #'dev/!codex-rollout-summary-cache) {})
      (with-redefs-fn {#'futon3c.dev/codex-sessions-root (fn [] root)}
        (fn []
        (let [result (dev/codex-lane-runtime-state "codex-1")]
          (is (= 2 (:turn-count result)))
          (is (= (.getPath rollout-file) (:rollout-file result))))))
      (finally
        (reset! dev/!codex-status old-status)
        (reset! dev/!invoke-controls old-controls)
        (reset! (var-get #'dev/!codex-rollout-summary-cache) {})
        (doseq [f (reverse (file-seq root))]
          (io/delete-file f true))))))

(deftest apm-v2-mirror-state-combines-run-and-rollout-context
  (with-redefs [dev/codex-lane-runtime-state
                (fn [_]
                  {:agent-id "codex-1"
                   :session-id "sid-123"
                   :rollout-file "/tmp/codex-rollout.jsonl"
                   :turn-count 7})
                apm-v2/state-for-agent
                (fn [_]
                  {:current-phase :solve
                   :current-problem {:id "t97J01" :subject :topology}
                   :frame-workspace {:frame/id "frame-t97J01"
                                     :frame/workspace-root "/tmp/frame-t97J01"}})]
    (is (= {:agent-id "codex-1"
            :active? true
            :phase :solve
            :problem-id "t97J01"
            :subject :topology
            :frame-id "frame-t97J01"
            :frame-workspace-root "/tmp/frame-t97J01"
            :session-id "sid-123"
            :rollout-file "/tmp/codex-rollout.jsonl"
            :turn-count 7}
           (dev/apm-v2-mirror-state "codex-1")))))

(deftest mirror-apm-conductor-v2-to-codex-repl-opens-current-rollout
  (let [called (atom nil)]
    (with-redefs [dev/apm-v2-mirror-state
                  (fn [_]
                    {:agent-id "codex-1"
                     :active? true
                     :phase :solve
                     :problem-id "t97J01"
                     :rollout-file "/tmp/codex-rollout.jsonl"})
                  shell/sh
                  (fn [& args]
                    (reset! called args)
                    {:exit 0 :out "ok" :err ""})]
      (let [result (dev/mirror-apm-conductor-v2-to-codex-repl! :agent-id "codex-1"
                                                               :emacsclient-bin "emacsclient")]
        (is (true? (:ok? result)))
        (is (= "emacsclient" (first @called)))
        (is (some #{"-e"} @called))
        (is (some #(and (string? %)
                        (.contains ^String % "codex-repl-mirror-rollout")
                        (.contains ^String % "/tmp/codex-rollout.jsonl"))
                  @called))))))

(deftest make-claude-invoke-fn-delegates-to-codex-in-mfuton-mode
  (testing "mfuton mode redirects Claude-role invoke construction through Codex"
    (let [called (atom nil)
          sentinel (fn [_ _] {:result "ok"})]
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                    (fn [_]
                      {:agent-id "claude-1"
                       :sandbox "workspace-write"
                       :approval-policy "untrusted"})
                    futon3c.dev/make-codex-invoke-fn
                    (fn [opts]
                      (reset! called opts)
                      sentinel)]
        (is (identical? sentinel
                        (dev/make-claude-invoke-fn {:agent-id "claude-1"})))
        (is (= "claude-1" (:agent-id @called)))
        (is (= "workspace-write" (:sandbox @called)))
        (is (= "untrusted" (:approval-policy @called)))))))

(deftest make-claude-invoke-fn-prefers-session-file-over-incoming-session-id
  (testing "Claude invoke continuity matches Codex when a session file is configured"
    (let [session-file (doto (java.io.File/createTempFile "futon3c-claude-session-" ".sid")
                         (.deleteOnExit))
          argv-file (doto (java.io.File/createTempFile "futon3c-claude-argv-" ".txt")
                      (.deleteOnExit))
          claude-bin (doto (java.io.File/createTempFile "futon3c-claude-bin-" ".sh")
                       (.deleteOnExit))
          _ (spit session-file "file-sid")
          _ (spit claude-bin
                  (str "#!/usr/bin/env bash\n"
                       "printf '%s\\n' \"$*\" > \"" (.getPath argv-file) "\"\n"
                       "printf '{\"type\":\"result\",\"session_id\":\"file-sid\",\"is_error\":false}\\n'\n"))
          _ (.setExecutable claude-bin true)
          invoke-fn (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                                  (constantly nil)
                                  dev/start-invoke-ticker!
                                  (fn [& _] (fn [] nil))
                                  dev/emit-invoke-evidence!
                                  (fn [& _] nil)
                                  dev/context-retrieval!
                                  (fn [& _] nil)
                                  dev/register-invoke-control!
                                  (fn [& _] nil)
                                  agent-pouch/enabled?
                                  (constantly false)
                                  agent-pouch/feed-turn!
                                  (fn [& _] (throw (ex-info "pouch path should be dark when flag is off" {})))
                                  turn-queue/enabled?
                                  (constantly false)
                                  turn-queue/accept-and-drain!
                                  (fn [& _] (throw (ex-info "queue path should be dark when flag is off" {})))
                                  futon3c.blackboard/blackboard!
                                  (fn [& _] nil)]
                      (dev/make-claude-invoke-fn
                       {:claude-bin (.getPath claude-bin)
                        :agent-id "claude-2"
                        :session-file (.getPath session-file)
                        :session-id-atom (atom "atom-sid")
                        :timeout-ms 5000}))
          result (invoke-fn "hello from test" "incoming-stale")
          argv (slurp argv-file)]
      (is (= "file-sid" (:session-id result)))
      (is (re-find #"--model claude-opus-5-5\b" argv))
      (is (re-find #"--resume file-sid\b" argv))
      (is (not (re-find #"incoming-stale" argv)))
      (is (not (re-find #"atom-sid" argv))))))

(deftest make-claude-invoke-fn-platform-profile-is-bare-budgeted-and-stateless
  (let [key-file (doto (java.io.File/createTempFile "platform-key-" ".txt")
                   (.deleteOnExit))
        argv-file (doto (java.io.File/createTempFile "platform-argv-" ".txt")
                    (.deleteOnExit))
        env-file (doto (java.io.File/createTempFile "platform-env-" ".txt")
                   (.deleteOnExit))
        claude-bin (doto (java.io.File/createTempFile "platform-claude-" ".sh")
                     (.deleteOnExit))
        _ (spit key-file "platform-test-key")
        _ (.setReadable key-file false false)
        _ (.setReadable key-file true true)
        _ (.setWritable key-file false false)
        _ (.setWritable key-file true true)
        _ (spit claude-bin
                (str "#!/usr/bin/env bash\n"
                     "printf '%s\\n' \"$*\" > \"" (.getPath argv-file) "\"\n"
                     "printf '%s' \"$ANTHROPIC_API_KEY\" > \"" (.getPath env-file) "\"\n"
                     "printf '{\"type\":\"result\",\"session_id\":\"fresh-platform\",\"is_error\":false}\\n'\n"))
        _ (.setExecutable claude-bin true)
        sid (atom "must-not-be-used")
        invoke-fn (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                                (constantly nil)
                                dev/start-invoke-ticker! (fn [& _] (fn [] nil))
                                dev/emit-invoke-evidence! (fn [& _] nil)
                                dev/context-retrieval! (fn [& _] nil)
                                dev/register-invoke-control! (fn [& _] nil)
                                agent-pouch/enabled? (constantly false)
                                turn-queue/enabled? (constantly false)
                                futon3c.blackboard/blackboard! (fn [& _] nil)]
                    (dev/make-claude-invoke-fn
                     {:claude-bin (.getPath claude-bin) :agent-id "象-sonnet"
                      :session-id-atom sid :platform-stateless? true
                      :platform-key-file (.getPath key-file) :max-budget-usd 0.50
                      :timeout-ms 5000}))
        result (with-redefs [agent-pouch/enabled? (constantly true)
                             agent-pouch/feed-turn!
                             (fn [& _]
                               (throw (ex-info "stateless Platform entered the warm pouch" {})))
                             turn-queue/enabled? (constantly false)]
                 (invoke-fn "analyse this turn" "old-session"))
        argv (slurp argv-file)]
    (is (= "fresh-platform" (:session-id result)))
    (is (re-find #"--bare" argv))
    (is (re-find #"--no-session-persistence" argv))
    (is (re-find #"--max-budget-usd 0.5" argv))
    (is (not (re-find #"--resume" argv)))
    (is (= "platform-test-key" (slurp env-file)))
    (is (= "must-not-be-used" @sid) "a stateless turn does not persist its session")))

(deftest make-claude-invoke-fn-uses-turn-queue-when-flag-on
  (testing "Car-3 queue path is load-dark but wired when the flag is enabled"
    (let [queued (atom nil)]
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                    (constantly nil)
                    turn-queue/enabled?
                    (constantly true)
                    turn-queue/accept-and-drain!
                    (fn [entry process-fn]
                      (reset! queued entry)
                      (is (fn? process-fn))
                      {:result "queued"})
                    dev/start-invoke-ticker!
                    (fn [& _] (fn [] nil))
                    dev/emit-invoke-evidence!
                    (fn [& _] nil)
                    dev/context-retrieval!
                    (fn [& _] nil)
                    dev/register-invoke-control!
                    (fn [& _] nil)]
        (let [invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-queue"})
              ;; The local process path is not exercised: the stubbed
              ;; accept-and-drain! returns before calling process-fn.
              result (invoke-fn {:prompt "outer"
                                 :from "joe"
                                 :surface "bell"
                                 :msg-id "msg-1"}
                                "sid")]
          (is (= {:result "queued"} result))
          (is (= "claude-queue" (:to @queued)))
          (is (= "joe" (:from @queued)))
          (is (= "bell" (:surface @queued)))
          (is (= "msg-1" (:msg-id @queued))))))))

(deftest emit-invoke-evidence-carries-agent-session-clock
  (testing "invoke evidence body is enriched with the current agent clock"
    (let [store-atom (var-get #'dev/!evidence-store)
          old-store @store-atom
          emitted (atom nil)]
      (try
        (clock-store/reset-store!)
        (clock-store/set-dispatch-mission! "claude-clock" "sid" "M-agent-work")
        (reset! store-atom :test-store)
        (with-redefs [dev-invoke/emit-invoke-evidence!
                      (fn [store agent-id event-type body-map & opts]
                        (reset! emitted {:store store
                                         :agent-id agent-id
                                         :event-type event-type
                                         :body body-map
                                         :opts opts}))]
          (#'dev/emit-invoke-evidence! "claude-clock" "invoke-complete"
                                       {"ok" true}
                                       :session-id "sid"
                                       :tags ["invoke-complete"]))
        (is (= :test-store (:store @emitted)))
        (is (= "M-agent-work" (get-in @emitted [:body "mission-id"])))
        (is (= "M-agent-work" (get-in @emitted [:body "clocked-mission"])))
        (is (= "dispatch-mission-id"
               (get-in @emitted [:body "auto-clock-witness" :rule])))
        (finally
          (reset! store-atom old-store)
          (clock-store/reset-store!))))))

(deftest context-retrieval-evidence-retains-identity-not-query-text
  (let [store-atom (var-get #'dev/!evidence-store)
        old-store @store-atom
        appended (atom nil)
        secret "operator message that must not be copied"
        results [{:id "pattern/one" :title "One" :score 0.8 :rank 1}]]
    (try
      (reset! store-atom :test-store)
      (with-redefs [boundary/append!
                    (fn [_ entry]
                      (reset! appended entry)
                      {:ok true :entry (assoc entry :evidence/id "e-context-test")})]
        (is (= "e-context-test"
               (#'dev/emit-context-evidence!
                "claude-test" "session-test" "claude-test-turn-4" 4
                secret results "e-context-test"))))
      (let [body (:body @appended)]
        (is (= results (get body "results")))
        (is (= "claude-test-turn-4" (get body "turn-id")))
        (is (= "session-test" (get body "session-id")))
        (is (= (count secret) (get body "query-chars")))
        (is (string? (get body "query-sha256")))
        (is (not (contains? body "query")))
        (is (not (str/includes? (pr-str body) secret))))
      (finally
        (reset! store-atom old-store)))))

(deftest legacy-context-retrieval-caller-inherits-queue-turn-id
  (let [seen (atom nil)]
    (with-redefs-fn {#'dev/perform-context-retrieval!
                     (fn [opts] (reset! seen (:turn-id opts)))}
      (fn []
        (binding [turn-queue/*turn-id* "queue-turn-7"]
          (#'dev/context-retrieval! {:agent-id "claude-test" :session-id "s-legacy"
                                     :prompt-str "p" :response-text "r"}))))
    (is (= "queue-turn-7" @seen))))

(deftest make-claude-invoke-fn-uses-pouch-when-kangaroo-on
  (testing "Kangaroo warm path is wired behind its own flag"
    (let [fed (atom nil)]
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                    (constantly nil)
                    turn-queue/enabled?
                    (constantly false)
                    agent-pouch/enabled?
                    (constantly true)
                    agent-pouch/feed-turn!
                    (fn [agent-id prompt opts]
                      (reset! fed {:agent-id agent-id :prompt prompt :opts opts})
                      {:result "warm" :session-id "warm-sid"})]
        (let [invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-warm"
                                                    :claude-bin "unused"
                                                    :session-id-atom (atom "atom-sid")})
              result (invoke-fn "hello warm" "incoming-sid")]
          (is (= {:result "warm" :session-id "warm-sid"}
                 (dissoc result :invoke-trace-id)))
          (is (string? (:invoke-trace-id result)))
          (is (= "claude-warm" (:agent-id @fed)))
          (is (= "hello warm" (:prompt @fed)))
          (is (= "claude-opus-5-5" (get-in @fed [:opts :model])))
          (is (= "incoming-sid" (get-in @fed [:opts :session-id]))))))))

(deftest make-claude-invoke-fn-explicit-model-wins-over-agency-default
  (let [fed (atom nil)]
    (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                  (constantly nil)
                  turn-queue/enabled? (constantly false)
                  agent-pouch/enabled? (constantly true)
                  agent-pouch/feed-turn!
                  (fn [_ _ opts]
                    (reset! fed opts)
                    {:result "warm" :session-id "warm-sid"})]
      (let [invoke-fn (dev/make-claude-invoke-fn
                       {:agent-id "claude-explicit"
                        :model "claude-haiku-5-5"})]
        (invoke-fn "hello" nil)
        (is (= "claude-haiku-5-5" (:model @fed)))))))

(deftest make-claude-invoke-fn-falls-back-cold-when-pouch-fails
  (testing "Kangaroo failure never strands a turn"
    (let [claude-bin (doto (java.io.File/createTempFile "futon3c-claude-fallback-" ".sh")
                       (.deleteOnExit))
          _ (spit claude-bin
                  "#!/usr/bin/env bash\nprintf '{\"type\":\"result\",\"session_id\":\"cold-sid\",\"is_error\":false}\\n'\n")
          _ (.setExecutable claude-bin true)]
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                    (constantly nil)
                    turn-queue/enabled?
                    (constantly false)
                    agent-pouch/enabled?
                    (constantly true)
                    agent-pouch/feed-turn!
                    (fn [& _] (throw (ex-info "simulated pouch failure" {})))
                    dev/start-invoke-ticker!
                    (fn [& _] (fn [] nil))
                    dev/emit-invoke-evidence!
                    (fn [& _] nil)
                    dev/context-retrieval!
                    (fn [& _] nil)
                    dev/register-invoke-control!
                    (fn [& _] nil)
                    futon3c.blackboard/blackboard!
                    (fn [& _] nil)]
        (let [invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-fallback"
                                                    :claude-bin (.getPath claude-bin)
                                                    :timeout-ms 5000})
              result (invoke-fn "hello fallback" nil)]
          (is (= "cold-sid" (:session-id result)))
          (is (= "[no text or tool calls in this turn]" (:result result))))))))

(deftest make-claude-invoke-fn-does-not-cold-fallback-after-warm-interrupt
  (testing "An intentional warm-pouch interrupt cancels the turn instead of replaying it cold"
    (let [feed-calls (atom 0)
          evicted? (atom false)]
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts
                    (constantly nil)
                    turn-queue/enabled?
                    (constantly false)
                    agent-pouch/enabled?
                    (constantly true)
                    agent-pouch/feed-turn!
                    (fn [& _]
                      (swap! feed-calls inc)
                      (let [deadline (+ (System/currentTimeMillis) 2000)]
                        (while (and (not @evicted?)
                                    (< (System/currentTimeMillis) deadline))
                          (Thread/sleep 20)))
                      (throw (java.io.IOException. "Stream closed")))
                    agent-pouch/evict!
                    (fn [_] (reset! evicted? true) true)
                    dev/start-invoke-ticker!
                    (fn [& _] (fn [] nil))
                    dev/emit-invoke-evidence!
                    (fn [& _] nil)
                    dev/context-retrieval!
                    (fn [& _] nil)
                    futon3c.blackboard/blackboard!
                    (fn [& _] nil)]
        (let [claude-bin (doto (java.io.File/createTempFile "futon3c-claude-cold-unexpected-" ".sh")
                           (.deleteOnExit))
              _ (spit claude-bin
                      (str "#!/usr/bin/env bash\n"
                           "touch \"" (.getPath claude-bin) ".cold-ran\"\n"
                           "printf '{\"type\":\"result\",\"session_id\":\"cold-sid\",\"is_error\":false}\\n'\n"))
              _ (.setExecutable claude-bin true)
              invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-interrupt"
                                                    :claude-bin (.getPath claude-bin)
                                                    :timeout-ms 5000})
              result-f (future (invoke-fn "interrupt me" "warm-sid"))
              deadline (+ (System/currentTimeMillis) 2000)]
          (while (and (not (contains? @dev/!invoke-controls "claude-interrupt"))
                      (< (System/currentTimeMillis) deadline))
            (Thread/sleep 20))
          (is (contains? @dev/!invoke-controls "claude-interrupt"))
          (is (true? (:ok (dev/interrupt-agent-invoke! "claude-interrupt"))))
          (let [result @result-f]
            (is (= 1 @feed-calls))
            (is (true? (:interrupted? result)))
            (is (= "invoke interrupted" (:error result)))
            (is (= "warm-sid" (:session-id result)))
            (is (false? (.exists (io/file (str (.getPath claude-bin) ".cold-ran")))))))))))

(deftest make-claude-invoke-fn-does-not-replay-cold-after-warm-timeout
  (testing "A warm turn that outlives its read bound is ended, never re-delivered cold
            (E-usage-hacking-handoffs: 120 bells delivered twice, 60 min apart)"
    (let [feed-calls (atom 0)
          evicted (atom nil)
          claude-bin (doto (java.io.File/createTempFile "futon3c-claude-cold-replay-" ".sh")
                       (.deleteOnExit))
          marker (io/file (str (.getPath claude-bin) ".cold-ran"))]
      (spit claude-bin
            (str "#!/usr/bin/env bash\n"
                 "touch \"" (.getPath marker) "\"\n"
                 "printf '{\"type\":\"result\",\"session_id\":\"cold-sid\",\"is_error\":false}\\n'\n"))
      (.setExecutable claude-bin true)
      (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts (constantly nil)
                    turn-queue/enabled? (constantly false)
                    agent-pouch/enabled? (constantly true)
                    agent-pouch/feed-turn!
                    (fn [& _]
                      (swap! feed-calls inc)
                      (throw (java.util.concurrent.TimeoutException.
                              "pouch feed timed out after 3600000ms")))
                    agent-pouch/evict! (fn [aid] (reset! evicted aid) true)
                    dev/start-invoke-ticker! (fn [& _] (fn [] nil))
                    dev/emit-invoke-evidence! (fn [& _] nil)
                    dev/context-retrieval! (fn [& _] nil)
                    futon3c.blackboard/blackboard! (fn [& _] nil)]
        (let [invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-timeout"
                                                    :claude-bin (.getPath claude-bin)
                                                    :timeout-ms 5000})
              result (invoke-fn "long turn" "warm-sid")]
          (is (= 1 @feed-calls))
          (is (false? (.exists marker)) "the cold binary must not run")
          (is (true? (:timeout? result)))
          (is (nil? (:result result)))
          (is (= "warm-sid" (:session-id result)))
          (is (= "claude-timeout" @evicted)))))))

(deftest make-claude-invoke-fn-warm-read-does-not-inherit-process-timeout
  (testing "The cold path's process timeout is not the warm read bound; no ceiling = unbounded"
    (let [fed (atom nil)
          prop "FUTON3C_JOB_CEILING_MS"
          old (System/getProperty prop)]
      (try
        (System/clearProperty prop)
        (with-redefs [futon3c.agents.mfuton-invoke-override/claude-role-codex-opts (constantly nil)
                      turn-queue/enabled? (constantly false)
                      agent-pouch/enabled? (constantly true)
                      agent-pouch/feed-turn!
                      (fn [_ _ opts] (reset! fed opts) {:result "warm" :session-id "warm-sid"})]
          (let [invoke-fn (dev/make-claude-invoke-fn {:agent-id "claude-bound"
                                                      :timeout-ms 3600000})]
            (when-not (System/getenv prop)
              (invoke-fn "hello" nil)
              (is (= 0 (:timeout-ms @fed))))
            (System/setProperty prop "7200000")
            (invoke-fn "hello" nil)
            (is (= 7200000 (:timeout-ms @fed)))))
        (finally
          (if old (System/setProperty prop old) (System/clearProperty prop)))))))

(deftest irc-invoke-prompt-mfuton-math-lane-pins-local-frontiermath-scope
  (testing "mfuton mode injects the n=3-only local contract on #math"
    (with-redefs [mfuton-mode/mfuton-mode (constantly "mfuton")]
      (let [prompt (#'dev/irc-invoke-prompt
                    {:nick "claude-2"
                     :sender "bobprobe-live"
                     :channel "#math"
                     :user-text "what is the next FM-001 step?"})]
        (is (re-find #"Local FrontierMath contract \(mfuton mode only\)" prompt))
        (is (re-find #"n=3 orchestration control" prompt))
        (is (re-find #"Do not propose or execute n=11, n=6 SAT/harness" prompt))
        (is (re-find #"mfuton/data/frontiermath-local/FM-001/artifacts/T3-search/2026-03-26-generated-witness/scripts/fm001/generate_witness.py" prompt))
        (is (re-find #"~/code/futon6" prompt))))))

(deftest irc-invoke-prompt-default-mode-leaves-math-lane-unpinned
  (testing "default futon mode leaves the generic IRC prompt unchanged"
    (with-redefs [mfuton-mode/mfuton-mode (constantly "futon")]
      (let [prompt (#'dev/irc-invoke-prompt
                    {:nick "claude-2"
                     :sender "bobprobe-live"
                     :channel "#math"
                     :user-text "what is the next FM-001 step?"})]
        (is (not (re-find #"Local FrontierMath contract \(mfuton mode only\)" prompt)))
        (is (not (re-find #"Do not propose or execute n=11, n=6 SAT/harness" prompt)))))))
