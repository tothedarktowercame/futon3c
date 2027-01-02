(ns futon3c.blackboard-test
  "Tests for the blackboard projection system.

   Tests the render-blackboard adaptors (pure functions) and the
   blackboard! primitive (mocked — we don't require a running Emacs
   in the test suite)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.blackboard :as bb]
            [futon3c.emacsclient-policy :as emacs-policy]))

(deftest disabled-emacsclient-ignores-agent-metadata-socket
  (let [constructed (atom 0)]
    (with-redefs [emacs-policy/enabled? (constantly false)
                  futon3c.blackboard/build-emacsclient-cmd
                  (fn [& _] (swap! constructed inc) ["emacsclient"])]
      (bb/project-agents! {:agents {"seat" {:metadata {:emacs-socket "tt"}}}})
      (is (zero? @constructed)))))

;; =============================================================================
;; render-blackboard — pure rendering tests
;; =============================================================================

(deftest default-returns-nil
  (testing "Unknown peripheral returns nil"
    (is (nil? (bb/render-blackboard :nonexistent {:some "state"})))))

(deftest format-agent-status-distinguishes-registration-from-readiness
  (testing "agent blackboard shows route/readiness rather than bare idle"
    (let [result (bb/format-agent-status
                  {:count 3
                   :ws-connected []
                   :agents {"codex-1" {:type :codex
                                       :status :idle
                                       :last-active "2026-03-29T13:33:33Z"
                                       :invoke-route :local
                                       :invoke-ready? true
                                       :metadata {:ws-bridge? true}}
                            "codex-vscode" {:type :codex
                                            :status :idle
                                            :last-active "2026-03-29T13:33:33Z"
                                            :invoke-route :local
                                            :invoke-ready? true
                                            :metadata {:surface "VS Code"
                                                       :lane "vscode"}}
                            "slot-1" {:type :codex
                                      :status :idle
                                      :last-active "2026-03-29T13:33:33Z"
                                      :invoke-route :none
                                      :invoke-ready? false
                                      :metadata {}}}})]
      (is (str/includes? result "Agents (3 registered, 2 invocable: 2 local, 0 ws, 1 unreachable)"))
      ;; ws-bridge? metadata documents the bridge; it is NOT the route, so a
      ;; locally-invocable agent renders plain [codex, local] (blackboard.clj
      ;; annotates ws-bridge only when the invoke actually flows via the bridge).
      (is (str/includes? result "codex-1 [codex, local] idle"))
      (is (str/includes? result "— ready"))
      (is (str/includes? result "codex-vscode [codex, local, VS Code, lane=vscode] idle"))
      (is (str/includes? result "slot-1 [codex, unreachable] idle"))
      (is (str/includes? result "— registered-only")))))

(deftest evidence-flow-alerts-appear-in-agents-roster
  (testing "sampler alerts are visible where the operator watches agents"
    (with-redefs [bb/evidence-flow-status
                  (fn [] {:alerts ["dual-write-disabled" "evidence-write-stale"]
                          :sample-age-seconds 12
                          :record {:dual_write {:reason "same-target"}
                                   :evidence_writes {:window_seconds 900}}})]
      (let [result (bb/format-agent-status {:count 0 :agents {}})]
        (is (str/includes? result "EVIDENCE FLOW ALERTS"))
        (is (str/includes? result "dual-write-disabled — same-target"))
        (is (str/includes? result "evidence-write-stale"))))))

(deftest absent-vitality-producer-is-an-alert
  (testing "stopping the producer ages into a visible failure instead of silence"
    (let [state-file (java.io.File/createTempFile "vitality-state-" ".json")]
      (.deleteOnExit state-file)
      (spit state-file
            "{\"sampled_at_epoch\":1000,\"latest_record\":{\"alerts\":[]}}")
      (is (= ["no-recent-sample"]
             (:alerts (bb/evidence-flow-status (.getPath state-file)
                                                (* 1301 1000)
                                                180)))))))

(deftest format-process-status-shows-headless-codex-lanes
  (testing "process blackboard renders agent-lane state distinctly"
    (let [result (bb/format-process-status
                  [{:process/id "codex-1"
                    :process/type :agent-lane
                    :process/layer :repl
                    :process/started-at "2026-03-29T13:18:59Z"
                    :process/last-active "2026-03-29T13:33:33Z"
                    :process/state-fn (fn []
                                        {:phase "completed"
                                         :backing "headless resumable codex session"
                                         :session-file "/tmp/futon-codex-session-id"
                                         :turn-count 2
                                         :last-result "153578"})}])]
      (is (str/includes? result "codex-1 [agent-lane]"))
      (is (str/includes? result "phase: completed"))
      (is (str/includes? result "backing: headless resumable codex session"))
      (is (str/includes? result "turn-count: 2")))))

(deftest format-process-status-cuts-oversized-state
  (let [entry (fn [state] {:process/id "giraffe" :process/type :daemon
                           :process/layer :repl :process/state-fn (constantly state)})
        result (bb/format-process-status
                [(entry {:last-round {:rows (vec (repeat 20000 {:id "some-task" :status :pending}))}
                         :answers [(apply str (repeat 50000 "x"))]
                         :workers 3})])]
    (is (< (count result) 2000))
    (is (str/includes? result "last-round: {:rows [{:id \"some-task\""))
    (is (= 2 (count (re-seq #"\[cut\]" result))))
    (is (str/includes? result "workers: 3\n"))))

(deftest blackboard-write-keeps-no-undo
  (let [request (atom nil)]
    (with-redefs [bb/run-emacsclient-async! (fn [r _ _] (reset! request r) {:ok true})]
      (bb/blackboard! "*processes*" "text" {:async? true})
      (let [form ((:render @request) "(insert \"text\")")]
        (is (< -1 (str/index-of form "(setq buffer-undo-list t)")
               (str/index-of form "(erase-buffer)")))))))

;; -----------------------------------------------------------------------------
;; :mission adaptor
;; -----------------------------------------------------------------------------

(deftest mission-basic-rendering
  (testing "Mission peripheral renders phase and cycle info"
    (let [state {:mission-id "M-test"
                 :current-phase :execute
                 :cycles-completed 2
                 :steps []}
          result (bb/render-blackboard :mission state)]
      (is (string? result))
      (is (str/includes? result "M-test"))
      (is (str/includes? result "execute"))
      (is (str/includes? result "Cycles: 2")))))

(deftest mission-with-obligations
  (testing "Mission peripheral renders obligations from loaded state"
    (let [state {:mission-id "M-evidence-parity"
                 :current-phase :validate
                 :cycles-completed 1
                 :steps [{:tool :mission-load
                          :args []
                          :result {:mission/obligations
                                   {"O-1" {:item/id "O-1"
                                           :item/label "HttpBackend query filters"
                                           :item/status :done
                                           :item/depends-on #{}}
                                    "O-2" {:item/id "O-2"
                                           :item/label "Tag/since/limit forwarding"
                                           :item/status :partial
                                           :item/depends-on #{"O-1"}}
                                    "O-3" {:item/id "O-3"
                                           :item/label "Integration test"
                                           :item/status :open
                                           :item/depends-on #{"O-2"}}}}}]}
          result (bb/render-blackboard :mission state)]
      (is (str/includes? result "Obligations:"))
      (is (str/includes? result "done"))
      (is (str/includes? result "partial"))
      (is (str/includes? result "open"))
      (is (str/includes? result "HttpBackend query filters")))))

(deftest mission-setup-phase
  (testing "Mission peripheral handles nil phase (setup)"
    (let [state {:mission-id "M-new"
                 :current-phase nil
                 :cycles-completed 0
                 :steps []}
          result (bb/render-blackboard :mission state)]
      (is (string? result))
      (is (str/includes? result "setup")))))

;; -----------------------------------------------------------------------------
;; :mission-control adaptor
;; -----------------------------------------------------------------------------

(deftest mission-control-basic-rendering
  (testing "Mission control renders step count"
    (let [state {:steps [{:tool :mc-inventory :args [] :result {}}]
                 :latest-review nil}
          result (bb/render-blackboard :mission-control state)]
      (is (string? result))
      (is (str/includes? result "Mission Control"))
      (is (str/includes? result "Steps: 1")))))

(deftest mission-control-with-review
  (testing "Mission control renders portfolio review"
    (let [state {:steps []
                 :latest-review
                 {:portfolio/missions
                  {"M-1" {:mission/status :complete}
                   "M-2" {:mission/status :in-progress}
                   "M-3" {:mission/status :blocked}}
                  :portfolio/summary "3 missions scanned"}}
          result (bb/render-blackboard :mission-control state)]
      (is (str/includes? result "Missions: 3"))
      (is (str/includes? result "1 complete"))
      (is (str/includes? result "1 in-progress"))
      (is (str/includes? result "1 blocked"))
      (is (str/includes? result "3 missions scanned")))))

;; -----------------------------------------------------------------------------
;; :alfworld adaptor
;; -----------------------------------------------------------------------------

(deftest alfworld-basic-rendering
  (testing "ALFWorld renders game state"
    (let [state {:task-description "heat egg"
                 :step-count 5
                 :last-observation "You see a fridge 1."
                 :bells-sent [{:to "joe" :message "help"}]
                 :whistles-sent []}
          result (bb/render-blackboard :alfworld state)]
      (is (string? result))
      (is (str/includes? result "ALFWorld"))
      (is (str/includes? result "heat egg"))
      (is (str/includes? result "Steps: 5"))
      (is (str/includes? result "fridge 1"))
      (is (str/includes? result "Bells: 1")))))

(deftest alfworld-truncates-long-observation
  (testing "ALFWorld truncates long observations"
    (let [long-obs (apply str (repeat 100 "x"))
          state {:task-description "task"
                 :step-count 0
                 :last-observation long-obs
                 :bells-sent []
                 :whistles-sent []}
          result (bb/render-blackboard :alfworld state)]
      (is (str/includes? result "...")))))

(deftest alfworld-shows-score-and-status
  (testing "ALFWorld renders score and win status from alfworld-state"
    (let [state {:alfworld-state {:task "put vase in safe"
                                  :observation "You put the vase in the safe."
                                  :score 1.0
                                  :done true
                                  :won true}
                 :step-count 6
                 :bells-sent []
                 :whistles-sent []}
          result (bb/render-blackboard :alfworld state)]
      (is (str/includes? result "put vase in safe"))
      (is (str/includes? result "Score: 1.0"))
      (is (str/includes? result "WON"))
      (is (str/includes? result "vase in the safe")))))

;; -----------------------------------------------------------------------------
;; :proof adaptor
;; -----------------------------------------------------------------------------

(deftest proof-basic-rendering
  (testing "Proof peripheral renders problem ID, mode, and phase"
    (let [state {:problem-id "FM-001"
                 :proof/current-mode :SPEC
                 :current-phase :observe
                 :cycles-completed 0
                 :steps []}
          result (bb/render-blackboard :proof state)]
      (is (string? result))
      (is (str/includes? result "FM-001"))
      (is (str/includes? result "SPEC"))
      (is (str/includes? result "observe")))))

(deftest proof-with-ledger-and-cycle
  (testing "Proof peripheral renders ledger summary and blocker"
    (let [state {:problem-id "FM-002"
                 :proof/current-mode :CONSTRUCT
                 :proof/falsify-completed? true
                 :current-phase :execute
                 :cycles-completed 2
                 :steps [{:tool :ledger-query
                          :args []
                          :result {:items {"L-1" {:item/status :proved}
                                           "L-2" {:item/status :open}
                                           "L-3" {:item/status :open}
                                           "L-4" {:item/status :partial}}}}
                         {:tool :cycle-get
                          :args []
                          :result {:cycle/blocker-id "L-2"}}]}
          result (bb/render-blackboard :proof state)]
      (is (str/includes? result "FM-002"))
      (is (str/includes? result "CONSTRUCT"))
      (is (str/includes? result "FALSIFY done"))
      (is (str/includes? result "Blocker: L-2"))
      (is (str/includes? result "4 items")))))

(deftest proof-with-tryharder-license
  (testing "Proof peripheral shows active TryHarder license"
    (let [state {:problem-id "FM-003"
                 :proof/current-mode :CONSTRUCT
                 :current-phase :observe
                 :cycles-completed 1
                 :steps []
                 :proof/active-license {:license/id "TH-001"
                                        :license/target-claim "L-5"
                                        :license/timebox-minutes 30}}
          result (bb/render-blackboard :proof state)]
      (is (str/includes? result "TryHarder: TH-001"))
      (is (str/includes? result "target=L-5"))
      (is (str/includes? result "30min")))))

;; -----------------------------------------------------------------------------
;; :problem adaptor
;; -----------------------------------------------------------------------------

(deftest problem-mid-cycle-and-sentinel-rendering
  (let [mid-cycle
        {:problem-id "t00A05"
         :cycle/mode :store-mode
         :current-cycle-id "t00A05-cycle-93f5be7"
         :current-phase :guided-solve
         :cycles-completed 0
         :conductor {:agent "claude-7" :proctor "claude-2"}
         :cycle/outputs
         {:registration {:reg/solver-seat "codex-4"
                         :reg/attempt-caps {:s-frontier 10 :s-student 3}}
          :solver-attempt {:attempt/id "solver/1"}
          :student-attempts [{:attempt/id "student/1"}
                             {:attempt/id "student/2"}]}
         :steps [{:tool :begin-problem-cycle
                  :result {:cycle/id "t00A05-cycle-93f5be7"}}
                 {:tool :problem-save :result {:version 43}}
                 {:tool :dispatch-solver
                  :result {:job-id "invoke-live-solver"}}
                 {:tool :dispatch-student-fresh
                  :result {:job-id "invoke-live-student"
                           :ground-control/recipient "zai-1"}}]}
        rendered (bb/render-blackboard :problem mid-cycle)
        awaiting-rendered
        (bb/render-blackboard
         :problem
         {:problem-id "t00A05"
          :cycle/mode :store-mode
          :current-phase :guided-solve
          :cycle/outputs
          {:registration {:reg/solver-seat "codex-4"
                          :reg/guide-seat "claude-7"
                          :reg/student-seat "zai-1"}}
          :steps [{:tool :dispatch-solver
                   :result {:job-id "invoke-awaiting-solver"
                            :ground-control/recipient "codex-4"}}]})
        completed (bb/render-blackboard
                   :problem
                   (assoc mid-cycle :current-phase nil :current-cycle-id nil
                          :cycles-completed 1))
        other-cycle (bb/render-blackboard
                     :problem
                     (assoc mid-cycle
                            :current-cycle-id "t00A05-cycle-a12bc34"))]
    (is (str/includes? rendered "Problem: t00A05"))
    (is (str/includes? rendered "Cycle: 93f5be7"))
    (is (str/includes? rendered "Save: v43"))
    (is (str/includes? rendered "Rendered-at: step 4"))
    (is (str/includes? rendered "Phase: guided-solve (3/9)"))
    (is (str/includes? rendered
                       "intervene > promote-solver > student-attempts"))
    (is (str/includes? rendered "register > frame > guided-solve > intervene"))
    (is (str/includes? rendered "scribe=unstaffed"))
    (is (str/includes? rendered "Attempts: solver 1/10  student 2/3"))
    (is (str/includes? rendered "Seat activity:"))
    (is (str/includes? rendered "solver   codex-4          attempt recorded (1 step ago)"))
    (is (str/includes? rendered "guide    claude-7         dispatch-student-fresh (now)"))
    (is (str/includes? rendered "student  zai-1            attempt recorded (now)"))
    (is (re-find #"scribe\s+unstaffed\s+unstaffed" rendered))
    (is (str/includes? awaiting-rendered
                       "awaiting codex-4 (job invoke-awaiting-solver)"))
    (is (str/includes? awaiting-rendered
                       "solver   codex-4          working (job invoke-awaiting-solver)"))
    (is (str/includes? awaiting-rendered
                       "guide    claude-7         dispatch-solver (now)"))
    (is (re-find #"proctor\s+unstaffed\s+unstaffed" awaiting-rendered))
    (is (re-find #"scribe\s+unstaffed\s+unstaffed" awaiting-rendered))
    (is (str/includes? rendered
                       "Latest dispatch: dispatch-student-fresh  job=invoke-live-student"))
    (is (str/includes? completed
                       "Phase: COMPLETED (sentinel): t00A05/93f5be7"))
    (is (not= rendered other-cycle))
    (is (str/includes? other-cycle "Cycle: a12bc34"))))

(deftest problem-header-renders-frame-from-registration-or-seats
  (let [base {:problem-id "m03J01"
              :cycle/mode :store-mode
              :current-phase :register
              :cycles-completed 0
              :steps []}
        registered
        (bb/render-blackboard
         :problem
         (assoc base :cycle/outputs
                {:registration {:reg/frame-id "f13"
                                :reg/solver-seat "f12-solver"}}))
        inferred
        (bb/render-blackboard
         :problem
         (assoc base :cycle/outputs
                {:registration {:reg/solver-seat "f12-solver"
                                :reg/guide-seat "f12-guide"
                                :reg/scribe-seat "f12-scribe"}}))
        absent (bb/render-blackboard :problem base)]
    (is (str/starts-with? registered "Frame: f13  Problem: m03J01"))
    (is (str/starts-with? inferred "Frame: f12  Problem: m03J01"))
    (is (not (str/includes? absent "Frame:")))))

(deftest completed-problem-never-renders-stale-dispatches-as-working
  (let [rendered
        (bb/render-blackboard
         :problem
         {:problem-id "m03J01"
          :cycle/mode :store-mode
          :current-phase nil
          :cycles-completed 1
          :cycle/outputs
          {:registration {:reg/solver-seat "f12-solver"
                          :reg/guide-seat "f12-guide"}
           :solver-attempt {:attempt/id "solver/final"}}
          :steps [{:tool :dispatch-solver
                   :result {:job-id "invoke-f12-solver-1"}}
                  {:tool :dispatch-solver
                   :result {:job-id "invoke-f12-solver-2"}}
                  {:tool :dispatch-solver
                   :result {:job-id "invoke-f12-solver-3"}}]})]
    (is (not (str/includes? rendered "solver   f12-solver       working")))
    (is (str/includes? rendered "In-flight: quiet"))))

;; =============================================================================
;; blackboard! primitive — elisp construction
;; =============================================================================

(deftest escape-elisp-string-handles-special-chars
  (testing "Escape function handles backslashes, quotes, newlines"
    (let [escape #'futon3c.blackboard/escape-elisp-string]
      (is (= "hello" (escape "hello")))
      (is (= "line1\\nline2" (escape "line1\nline2")))
      (is (= "say \\\"hi\\\"" (escape "say \"hi\"")))
      (is (= "back\\\\slash" (escape "back\\slash"))))))

(defn- await-projections []
  (let [deadline (+ (System/nanoTime) 10000000000)]
    (while (and (seq @@#'bb/!async-emacsclient-queues)
                (< (System/nanoTime) deadline))
      (Thread/sleep 10))
    (is (empty? @@#'bb/!async-emacsclient-queues))))

(deftest large-projection-uses-a-temporary-file
  (let [content (str (apply str (repeat (* 300 1024) "a")) "㊟\n\\\"")
        command (atom nil)
        file (atom nil)
        contents (atom nil)
        build @#'bb/build-emacsclient-cmd]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [form socket options]
                    (reset! command (build form socket options))
                    (when-let [[_ path] (re-find #"insert-file-contents \"([^\"]+)\"" form)]
                      (reset! file (java.io.File. path))
                      (reset! contents (slurp @file :encoding "UTF-8")))
                    ["/bin/true"])]
      (is (:ok (bb/blackboard! "*large*" content {:emacs-socket "test-large"})))
      (is (true? (every? #(< (alength (.getBytes ^String % "UTF-8")) (* 128 1024))
                         @command)))
      (is (true? (str/includes? (last @command) "insert-file-contents")))
      (is (true? (str/includes? (last @command) "delete-file")))
      (is (true? (= content @contents)))
      (is (and @file (not (.exists ^java.io.File @file)))))))

(deftest rapid-projections-coalesce-per-buffer
  (let [forms (atom [])
        opts {:emacs-socket "test-burst" :async? true}]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [form _ _] (swap! forms conj form) ["/bin/true"])]
      (doseq [n (range 10)]
        (bb/blackboard! "*burst*" (str "value-" n) opts))
      (bb/blackboard! "*other*" "independent" opts)
      (await-projections)
      (is (= 2 (count @forms)))
      (is (some #(str/includes? % "value-9") @forms))
      (is (some #(str/includes? % "independent") @forms)))))

(deftest identical-projections-are-skipped-after-success
  (let [forms (atom [])
        opts {:emacs-socket "test-identical" :async? true}]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [form _ _] (swap! forms conj form) ["/bin/true"])]
      (dotimes [_ 2]
        (bb/blackboard! "*identical*" "same" opts)
        (await-projections))
      (is (= 1 (count @forms)))
      (bb/blackboard! "*identical*" "same" (assoc opts :no-display true))
      (await-projections)
      (is (= 2 (count @forms))))))

(deftest failures-are-throttled-per-buffer-and-retried
  (let [attempts (atom 0)
        opts {:emacs-socket "test-failures" :async? true}]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [& _]
                    (swap! attempts inc)
                    (throw (java.io.IOException. "simulated spawn failure")))]
      (let [log (with-out-str
                  (doseq [name ["*bad*" "*bad*" "*other-bad*"]]
                    (bb/blackboard! name "same" opts)
                    (await-projections)))]
        (is (= 3 @attempts))
        (is (= 1 (count (re-seq #"\*bad\*" log))))
        (is (= 1 (count (re-seq #"\*other-bad\*" log))))
        (is (= 2 (count (re-seq #"simulated spawn failure" log))))))))

(deftest delivery-eval-follows-delayed-projection
  (let [forms (atom [])
        opts {:emacs-socket "test-delivery" :async? true}]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [form _ _] (swap! forms conj form) ["/bin/true"])]
      (bb/blackboard! "*invoke: test*" "DONE" opts)
      (is (:ok (bb/blackboard-eval! "receipt" opts)))
      (await-projections)
      (is (= 2 (count @forms)))
      (is (str/includes? (first @forms) "DONE"))
      (is (= "receipt" (last @forms))))))

(deftest escaped-byte-size-selects-the-file-path
  (let [content (apply str (repeat 20000 "㊟\n"))
        forms (atom [])
        opts {:emacs-socket "test-bytes" :async? true}]
    (with-redefs [emacs-policy/enabled? (constantly true)
                  bb/build-emacsclient-cmd
                  (fn [form _ flags]
                    (swap! forms conj [form flags])
                    ["/bin/true"])]
      (bb/blackboard! "*bytes*" content opts)
      (await-projections)
      (let [[[form flags]] @forms]
        (is (str/includes? form "insert-file-contents"))
        (is (nil? flags) "wait for Emacs to finish reading the file"))
      (bb/blackboard! "*bytes*" content opts)
      (await-projections)
      (is (= 1 (count @forms))))))

(deftest async-emacsclient-keeps-slow-client-and-coalesces-latest-snapshot
  (testing "the exact slow-client case stays alive and retains only the latest panel value"
    (let [script (doto (java.io.File/createTempFile "fake-emacsclient-" ".sh")
                   (.deleteOnExit))
          release (doto (java.io.File/createTempFile "fake-emacsclient-release-" ".flag")
                    .delete)
          output (doto (java.io.File/createTempFile "fake-emacsclient-output-" ".txt")
                   (.deleteOnExit))
          run-async #'futon3c.blackboard/run-emacsclient-async!
          queues #'futon3c.blackboard/!async-emacsclient-queues]
      (spit script (str "#!/usr/bin/env bash\n"
                        "printf '%s\\n' \"${@: -1}\" >> \"" (.getAbsolutePath output) "\"\n"
                        "while [[ ! -e \"" (.getAbsolutePath release) "\" ]]; do sleep 0.05; done\n"))
      (.setExecutable script true)
      (with-redefs [emacs-policy/enabled? (constantly true)
                    bb/emacsclient-bin (fn [] (.getAbsolutePath script))]
        (try
          (reset! @queues {})
          (is (= {:ok true :output nil}
                 (run-async "one" "test-socket" :agents)))
          (Thread/sleep 2200)
          (is (contains? @@queues "test-socket")
              "a slow accepted client survives the former two-second kill point")
          (is (= "queued" (:output (run-async "two" "test-socket" :agents))))
          (is (= "queued" (:output (run-async "three" "test-socket" :agents))))
          (is (= "three" (get-in @@queues ["test-socket" :pending :agents :elisp])))
          (spit release "go")
          (let [deadline (+ (System/currentTimeMillis) 3000)]
            (while (and (contains? @@queues "test-socket")
                        (< (System/currentTimeMillis) deadline))
              (Thread/sleep 25)))
          (is (= ["one" "three"] (str/split-lines (slurp output))))
          (finally
            (spit release "go")
            (reset! @queues {})))))))

(deftest async-emacsclient-keeps-independent-panel-lanes
  (testing "one slow panel queues, rather than concurrently launching, another lane"
    (let [script (doto (java.io.File/createTempFile "fake-emacsclient-" ".sh")
                   (.deleteOnExit))
          run-async #'futon3c.blackboard/run-emacsclient-async!
          queues #'futon3c.blackboard/!async-emacsclient-queues]
      (spit script "#!/usr/bin/env bash\nsleep 0.2\n")
      (.setExecutable script true)
      (with-redefs [emacs-policy/enabled? (constantly true)
                    bb/emacsclient-bin (fn [] (.getAbsolutePath script))]
        (try
          (reset! @queues {})
          (is (nil? (:output (run-async "one" "test-socket" :agents))))
          ;; The first request must be in flight before testing pending lanes.
          (let [deadline (+ (System/nanoTime) 1000000000)]
            (while (and (nil? (get-in @@queues ["test-socket" :running]))
                        (< (System/nanoTime) deadline))
              (Thread/sleep 1)))
          (is (= "one" (get-in @@queues ["test-socket" :running :elisp])))
          (is (= "queued" (:output (run-async "two" "test-socket" :agents))))
          (is (= "queued" (:output (run-async "tree" "test-socket" :job-tree))))
          (is (= #{:agents :job-tree}
                 (set (get-in @@queues ["test-socket" :order]))))
          (is (= "two" (get-in @@queues ["test-socket" :pending :agents :elisp])))
          (finally
            (Thread/sleep 750)
            (reset! @queues {})))))))

;; =============================================================================
;; project! — integration of render + blackboard!
;; =============================================================================

(deftest project-skips-nil-render
  (testing "project! returns nil when render-blackboard returns nil"
    ;; :default returns nil, so project! should be a no-op
    (is (nil? (bb/project! :nonexistent {:any "state"})))))

(deftest project-default-denies-non-serving-jvms
  (let [calls (atom [])]
    (with-redefs [bb/render-blackboard (fn [_ _] "must-not-project")
                  bb/blackboard! (fn [& args] (swap! calls conj args))]
      (is (false? bb/*enabled*))
      (is (nil? (bb/project! :problem {:problem-id "test-fixture"})))
      (is (empty? @calls)))))

(deftest project-defaults-to-async-mode
  (testing "project! marks fire-and-forget projections async by default"
    (let [calls (atom [])]
      (with-redefs [bb/render-blackboard (fn [_ _] "rendered")
                    bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (binding [bb/*enabled* true]
          (is (nil? (bb/project! :mission-control {:steps []}))))
        (is (= 1 (count @calls)))
        (is (= "*mission-control*" (:buffer-name (first @calls))))
        (is (true? (get-in @calls [0 :opts :async?])))))))

(deftest problem-projection-keeps-cycle-specific-buffer-without-contending-for-apm-singleton
  (let [calls (atom [])
        state {:problem-id "a98A01"
               :current-cycle-id "a98A01-cycle-93f5be7"
               :current-phase :frame
               :steps []}]
    (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                   (swap! calls conj [buffer-name content opts])
                                   {:ok true})]
      (binding [bb/*enabled* true]
        (is (nil? (bb/project! :problem state))))
      (is (= ["*problem: a98A01-93f5be7*"]
             (mapv first @calls))))))

;; Note: project! with a real peripheral-id would call emacsclient,
;; which we don't want in the test suite. The render tests above
;; validate the content; the emacsclient integration is tested manually.

(deftest project-agents-defaults-to-displaying-window
  (testing "*agents* projection force-displays by default"
    (let [calls (atom [])]
      (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (reset! bb/!display-agents-window true)
        (bb/set-external-hud-enabled! false)
        (binding [bb/*enabled* true]
          (bb/project-agents! {:agents {"agent-1" {:status :idle :metadata {}}}}))
        (is (= 1 (count @calls)))
        (is (= "*agents*" (:buffer-name (first @calls))))
        (is (not (contains? (:opts (first @calls)) :no-display)))))))

(deftest project-agents-can-update-without-forcing-popup
  (testing "*agents* projection honors the popup toggle"
    (let [calls (atom [])]
      (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (bb/set-agents-window-display! false)
        (binding [bb/*enabled* true]
          (bb/project-agents! {:agents {"agent-1" {:status :idle :metadata {}}}}))
        (is (= 1 (count @calls)))
        (is (= "*agents*" (:buffer-name (first @calls))))
        (is (true? (get-in @calls [0 :opts :no-display]))))
      (bb/set-agents-window-display! true))))

(deftest project-agents-external-hud-suppresses-popup
  (testing "*agents* projection updates without forcing popup in external HUD mode"
    (let [calls (atom [])]
      (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (bb/set-agents-window-display! true)
        (bb/set-external-hud-enabled! true)
        (binding [bb/*enabled* true]
          (bb/project-agents! {:agents {"agent-1" {:status :idle :metadata {}}}}))
        (is (= 1 (count @calls)))
        (is (= "*agents*" (:buffer-name (first @calls))))
        (is (true? (get-in @calls [0 :opts :no-display]))))
      (bb/set-external-hud-enabled! false)
      (bb/set-agents-window-display! true))))

(deftest project-agents-runs-in-async-mode
  (testing "*agents* projection marks opts :async? so a slow Emacs cannot backpressure the ticker"
    (let [calls (atom [])]
      (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (binding [bb/*enabled* true]
          (bb/project-agents! {:agents {"agent-1" {:status :idle :metadata {}}}}))
        (is (= 1 (count @calls)))
        (is (true? (get-in @calls [0 :opts :async?])))))))

(deftest project-processes-runs-in-async-mode
  (testing "*processes* projection marks opts :async? so process snapshots cannot block on Emacs"
    (let [calls (atom [])]
      (with-redefs [bb/blackboard! (fn [buffer-name content opts]
                                     (swap! calls conj {:buffer-name buffer-name
                                                        :content content
                                                        :opts opts})
                                     {:ok true})]
        (binding [bb/*enabled* true]
          (bb/project-processes! []))
        (is (= 1 (count @calls)))
        (is (= "*processes*" (:buffer-name (first @calls))))
        (is (true? (get-in @calls [0 :opts :async?])))))))

(deftest request-project-processes-coalesces-bursts
  (testing "a burst of registry changes makes one projection, off the caller's thread, from the latest entries"
    (let [calls (atom [])
          latest (atom [:first])]
      (with-redefs [bb/project-processes! (fn [entries] (swap! calls conj entries))]
        (dotimes [i 200]
          (reset! latest [:entry i])
          (bb/request-project-processes! (fn [] @latest)))
        (is (empty? @calls) "nothing is formatted on the caller's thread")
        (Thread/sleep 1500)
        (is (= [[:entry 199]] @calls))
        (bb/request-project-processes! (fn [] [:later]))
        (Thread/sleep 1500)
        (is (= [:later] (last @calls)) "a later change is projected again")
        (is (= 2 (count @calls)))))))

(deftest format-agent-status-groups-by-site
  (testing "roster groups agents under site | name rows (AG-8 roster-completeness display)"
    (let [result (bb/format-agent-status
                  {:count 3
                   :agents {"lon-claude-1" {:type :claude :status :idle
                                            :invoke-route :local
                                            :metadata {}}
                            "chi-claude-1" {:type :claude :status :idle
                                            :invoke-route :none
                                            :metadata {:proxy? true :remote? true
                                                       :home-site :chi
                                                       :origin-url "http://chi:7070"}}
                            "chi-codex-1" {:type :codex :status :idle
                                           :invoke-route :none
                                           :metadata {:home-site "chi"}}}})]
      ;; site prefix is stripped inside the agent's own site group
      (is (str/includes? result "lon | claude-1 ["))
      (is (str/includes? result "chi | claude-1 ["))
      (is (str/includes? result "chi | codex-1 ["))
      ;; groups are contiguous blocks, sites in sorted order
      (is (< (long (str/index-of result "chi | claude-1"))
             (long (str/index-of result "chi | codex-1"))
             (long (str/index-of result "lon | claude-1")))))))
