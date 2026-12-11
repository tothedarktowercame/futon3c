(ns futon3c.agents.zai-api-test
  (:require [cheshire.core :as json]
            [clojure.java.shell :as shell]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agents.zai-api :as zai]
            [futon3c.evidence.boundary :as boundary]
            [futon3c.evidence.payload-store :as payload-store]
            [futon3c.peripheral.memory-backend :as memory-backend]
            [futon3c.peripheral.tools :as tools]))

(defn- tool-call
  [i]
  {:id (str "tc-" i)
   :type "function"
   :function {:name "noop"
              :arguments (str "{\"i\":" i "}")}})

(defn- tool-response
  [i]
  {:choices [{:message {:role "assistant"
                        :content ""
                        :tool_calls [(tool-call i)]}}]})

(defn- named-tool-response
  [id name arguments]
  {:choices [{:message {:role "assistant"
                        :content ""
                        :tool_calls [{:id id
                                      :type "function"
                                      :function {:name name
                                                 :arguments (json/generate-string arguments)}}]}}]})

(defn- text-response
  [text]
  {:choices [{:message {:role "assistant"
                        :content text}}]})

(defn- text-response-with-usage
  [text usage]
  (assoc (text-response text) :usage usage))

(defn- fake-tool-result
  [_backend _tool-opts tc]
  {:detail {:id (:id tc)
            :name (get-in tc [:function :name])
            :input {}}
   :message {:role "tool"
             :tool_call_id (:id tc)
             :name (get-in tc [:function :name])
             :content "ok"}})

(defn- make-invoke
  [opts]
  (zai/make-invoke-fn
   (merge {:agent-id "zai-test"
           :api-key "test-key"
           :initial-session-id "sid-test"
           :evidence-store (atom {:entries {} :order []})
           :memory-mode :none
           :cwd "/tmp"}
          opts)))

(defn- synthetic-auto-continues
  [messages]
  (filter #(and (= "user" (:role %))
                (str/starts-with? (:content %) "[harness auto-continue "))
  messages))

(deftest cleared-session-state-mints-a-new-id-and-drops-old-history
  (let [session-id (atom "zai-old")
        calls (atom [])
        invoke (make-invoke {:initial-session-id "zai-old"
                             :session-id-atom session-id})]
    (with-redefs [zai/chat! (fn [_ _ messages]
                              (swap! calls conj messages)
                              (text-response "done"))]
      (let [first-result (invoke "first" nil)]
        (reset! session-id nil)
        (let [second-result (invoke "second" nil)]
          (is (= "zai-old" (:session-id first-result)))
          (is (str/starts-with? (:session-id second-result) "zai-"))
          (is (not= (:session-id first-result) (:session-id second-result)))
          (is (= "second" (get-in (last @calls) [1 :content])))
          (is (= 2 (count (last @calls)))))))))

(deftest auto-continues-after-budget-exhaustion-and-finishes
  (let [calls (atom [])
        events (atom [])
        responses (atom (concat (map tool-response (range 25))
                                [(text-response "done")]))
        invoke (make-invoke {})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (let [resp (first @responses)]
                                     (swap! responses rest)
                                     resp))
                     #'zai/execute-tool fake-tool-result
                     #'zai/sink! (fn [_agent-id event]
                                   (swap! events conj event))}
      (fn []
      (let [resp (invoke "work" nil)
            final-messages (last @calls)
            auto-messages (synthetic-auto-continues final-messages)]
        (is (= "done" (:result resp)))
        (is (= "sid-test" (:session-id resp)))
        (is (nil? (:error resp)))
        (is (= 1 (count auto-messages)))
        (is (str/includes? (:content (first auto-messages))
                           "round budget exhausted mid-task"))
        (is (some #(= {:type "text" :text "[auto-continue 1/8]"} %) @events)))))))

(defn- truncated-response
  [text]
  (assoc-in (text-response text) [:choices 0 :finish_reason] "length"))

(deftest reply-cut-off-at-output-limit-continues-rather-than-ending
  (let [calls (atom [])
        responses (atom [(truncated-response "long reasoning") (text-response "done")])
        invoke (make-invoke {})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (let [resp (first @responses)]
                                     (swap! responses rest)
                                     resp))}
      (fn []
        (let [result (invoke "go" nil)
              nudges (filter #(and (= "user" (:role %))
                                   (str/starts-with? (:content %) "[harness output-limit "))
                             (last @calls))]
          (is (= 2 (count @calls)) "the turn must not end on the cut-off reply")
          (is (= "done" (:result result)))
          (is (nil? (:error result)))
          (is (= 1 (count nudges))))))))

(deftest reply-cut-off-with-no-continuations-left-is-an-error-not-done
  (let [invoke (make-invoke {:auto-continue-max 1})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts _messages]
                                   (truncated-response "long reasoning"))}
      (fn []
        (is (= "output-truncated" (:error (invoke "go" nil))))))))

(deftest natural-completion-does-not-inject-auto-continue
  (let [calls (atom [])
        invoke (make-invoke {})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (text-response "already done"))
                     #'zai/execute-tool fake-tool-result}
      (fn []
      (let [resp (invoke "small task" nil)
            final-messages (last @calls)]
        (is (= "already done" (:result resp)))
        (is (nil? (:error resp)))
        (is (empty? (synthetic-auto-continues final-messages))))))))

(deftest pattern-search-must-be-selected-or-explicitly-skipped-before-finish
  ;; The live bad case was psr_search followed by ordinary work and a final
  ;; report, with no record saying whether any candidate had been adopted.
  (let [calls (atom [])
        responses (atom [(named-tool-response "search-1" "psr_search"
                                               {:query "verify premises"})
                         (text-response "premature final")
                         (named-tool-response "skip-1" "psr_skip"
                                              {:rationale "No candidate fits."})
                         (text-response "done")])
        invoke (make-invoke {})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (let [resp (first @responses)]
                                     (swap! responses rest)
                                     resp))
                     #'zai/execute-tool fake-tool-result}
      (fn []
        (let [result (invoke "review" nil)
              reminder (->> (nth @calls 2)
                            (filter #(and (= "user" (:role %))
                                          (str/starts-with?
                                           (:content %)
                                           "[harness pattern-search check:")))
                            first)]
          (is (= "done" (:result result)))
          (is (= 4 (count @calls))
              "the unresolved search must prevent the premature final answer")
          (is (some? reminder))
          (is (str/includes? (:content reminder) "psr_skip")))))))

(deftest list-files-description-forbids-collection-root-recursion
  (let [spec (->> @#'zai/tool-specs
                  (filter #(= "list_files" (:name %)))
                  first
                  :description)]
    (is (str/includes? spec "narrowest known repository"))
    (is (str/includes? spec "never start a recursive ** glob at /home/joe/code"))))

(deftest cap-exhaustion-preserves-max-tool-rounds-error
  (let [calls (atom [])
        invoke (make-invoke {:auto-continue-max 2})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (tool-response (count @calls)))
                     #'zai/execute-tool fake-tool-result}
      (fn []
      (let [resp (invoke "never finish" nil)
            final-messages (last @calls)]
        (is (= "[z.ai stopped after maximum tool rounds]" (:result resp)))
        (is (= "max-tool-rounds" (:error resp)))
        (is (= 2 (count (synthetic-auto-continues final-messages)))))))))

(deftest zero-auto-continue-cap-restores-single-budget-behavior
  (let [calls (atom [])
        invoke (make-invoke {:auto-continue-max 0})]
    (with-redefs-fn {#'zai/chat! (fn [_client _opts messages]
                                   (swap! calls conj messages)
                                   (tool-response (count @calls)))
                     #'zai/execute-tool fake-tool-result}
      (fn []
      (let [resp (invoke "old behavior" nil)
            final-messages (last @calls)]
        (is (= 24 (count @calls)))
        (is (= "[z.ai stopped after maximum tool rounds]" (:result resp)))
        (is (= "max-tool-rounds" (:error resp)))
        (is (empty? (synthetic-auto-continues final-messages))))))))

(deftest invoke-closure-dispatches-through-run-tool-rounds-var
  (let [invoke (make-invoke {})]
    (with-redefs [zai/run-tool-rounds! (fn [ctx]
                                         {:result (str "redefined for " (:agent-id ctx))
                                          :session-id (:sid ctx)})]
      (let [resp (invoke "hot swap?" "sid-hot")]
        (is (= "redefined for zai-test" (:result resp)))
        (is (= "sid-hot" (:session-id resp)))))))

(deftest cycle-student-budget-does-not-inflate-http-request-timeout
  (let [invoke (make-invoke {})
        captured (atom nil)]
    (with-redefs [zai/run-tool-rounds! (fn [ctx]
                                        (reset! captured ctx)
                                        {:result "captured"
                                         :session-id "budget-session"})]
      (invoke "work" "budget-session"
              {:dispatch-id "budget-job"
               :timeout-ms 3600000
               :student-runner-budget {:wall-clock-minutes 60}})
      (is (= zai/default-request-timeout-ms
             (get-in @captured [:opts :timeout-ms])))
      (is (<= (- (:deadline-ms @captured) (System/currentTimeMillis))
              3600000))
      (is (= 16 (:auto-continue-max @captured))
          "60 minutes doubles the historical 30-minute continuation allowance"))))

(deftest constructor-request-timeout-is-not-the-logical-turn-timeout
  (let [captured (atom nil)
        invoke (make-invoke {:request-timeout-ms 120000
                             :turn-timeout-ms 2700000
                             :auto-continue-max 8})
        started (System/currentTimeMillis)]
    (with-redefs [zai/run-tool-rounds! (fn [ctx]
                                        (reset! captured ctx)
                                        {:result "captured" :session-id "sid"})]
      (invoke "work" "sid")
      (is (= 120000 (get-in @captured [:opts :timeout-ms])))
      (is (<= (+ started 2700000) (:deadline-ms @captured)
              (+ (System/currentTimeMillis) 2700000)))
      (is (= 8 (:auto-continue-max @captured))))))

(deftest transcript-records-prompt-round-profile-and-stable-turn-id
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:evidence-store store :profile :zai})]
    (with-redefs [zai/chat! (fn [_client _opts _messages]
                              (text-response "proved"))]
      (is (= "proved" (:result (invoke "prove theorem T" nil))))
      (let [entries (mapv #(get-in @store [:entries %]) (:order @store))
            start (first entries)
            round (second entries)
            turn-id (get-in start [:evidence/body :turn-id])]
        (is (= 2 (count entries)))
        (is (= [:transcript :turn-start :zai] (:evidence/tags start)))
        (is (= "prove theorem T" (get-in start [:evidence/body :prompt])))
        (is (= :zai (get-in start [:evidence/body :profile])))
        (is (str/starts-with? turn-id "zai-turn-"))
        (is (= [:transcript :turn-round :zai] (:evidence/tags round)))
        (is (= turn-id (get-in round [:evidence/body :turn-id])))
        (is (= true (get-in round [:evidence/body :final])))
        (is (= "proved" (get-in round [:evidence/body :text])))))))

(deftest every-turn-ends-with-exactly-one-final-round
  ;; The finalising row of a Zai turn (futon3c.agency.turn-events
  ;; :harness-turn). The bad case: a turn that hits the round cap, like the
  ;; truncated t95J03 S2 episodes, used to end with no final row at all.
  (let [finals (fn [store]
                 (->> (:order @store) (map #(get-in @store [:entries %]))
                      (filter #(= true (get-in % [:evidence/body :final])))))]
    (testing "natural completion: one final round, no :stop"
      (let [store (atom {:entries {} :order []})
            invoke (make-invoke {:evidence-store store})]
        (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))]
          (invoke "small" nil)
          (is (= 1 (count (finals store))))
          (is (nil? (get-in (first (finals store)) [:evidence/body :stop]))))))
    (testing "round cap: one final round carrying :stop and the result"
      (let [calls (atom 0)
            store (atom {:entries {} :order []})
            invoke (make-invoke {:evidence-store store :auto-continue-max 0})]
        (with-redefs-fn {#'zai/chat! (fn [_ _ _] (tool-response (swap! calls inc)))
                         #'zai/execute-tool fake-tool-result}
          (fn []
            (invoke "never finish" nil)
            (is (= 1 (count (finals store))))
            (is (= "max-tool-rounds" (get-in (first (finals store)) [:evidence/body :stop])))
            (is (= "[z.ai stopped after maximum tool rounds]"
                   (get-in (first (finals store)) [:evidence/body :text])))))))))

(deftest final-report-reserve-never-consumes-the-whole-envelope
  ;; e63951e8 sized a flat 5-minute reserve for the student's pinned 60-minute
  ;; runner budget. The REPL lane inherits the 300000 ms default, where that
  ;; same reserve is 100% of the envelope: (<= remaining-ms reserve) was true
  ;; on round one, so the turn did no work and reported itself out of budget.
  (let [reserve-for @#'zai/report-reserve-for]
    ;; 60-minute student: the full 5 minutes is still reserved
    (is (= (* 5 60 1000) (reserve-for (* 60 60 1000))))
    ;; 20-minute envelope: 5 minutes is still under a quarter
    (is (= (* 5 60 1000) (reserve-for (* 20 60 1000))))
    ;; 5-minute REPL default: capped at a quarter, so work is possible at all
    (is (= 75000 (reserve-for 300000)))
    (is (< (reserve-for 300000) 300000))
    ;; the reserve is never the whole envelope, at any size
    (doseq [envelope [1000 60000 300000 (* 30 60 1000) (* 60 60 1000)]]
      (is (< (reserve-for envelope) envelope)
          (str "reserve consumed the whole envelope at " envelope)))
    ;; absent or nonsense envelope falls back to the flat reserve
    (is (= (* 5 60 1000) (reserve-for nil)))
    (is (= (* 5 60 1000) (reserve-for 0)))))

(deftest records-normalized-zai-usage-per-round
  (let [full-usage {:prompt_tokens 101
                    :prompt_tokens_details {:cached_tokens 23}
                    :completion_tokens 47
                    :completion_tokens_details {:reasoning_tokens 11}
                    :total_tokens 148}
        expected {:cost/input-tokens 101
                  :cost/cached-input-tokens 23
                  :cost/output-tokens 47
                  :cost/reasoning-tokens 11
                  :cost/total-tokens 148
                  :cost/source :zai}]
    (doseq [[usage expected-cost]
            [[full-usage expected]
             [(dissoc full-usage :prompt_tokens_details)
              (dissoc expected :cost/cached-input-tokens)]
             [(dissoc full-usage :completion_tokens_details)
              (dissoc expected :cost/reasoning-tokens)]
             ;; A required field absent must be OMITTED, not written as nil.
             [(dissoc full-usage :prompt_tokens)
              (dissoc expected :cost/input-tokens)]
             [(dissoc full-usage :total_tokens :completion_tokens)
              (dissoc expected :cost/total-tokens :cost/output-tokens)]
             [nil nil]]]
      (let [store (atom {:entries {} :order []})
            events (atom [])
            invoke (make-invoke {:evidence-store store})]
        (with-redefs [zai/chat! (fn [_client _opts _messages]
                                  (if usage
                                    (text-response-with-usage "still works" usage)
                                    (text-response "still works")))
                      zai/sink! (fn [_agent-id event] (swap! events conj event))]
          (is (= "still works" (:result (invoke "measure" nil))))
          (let [round (->> (:order @store)
                           (map #(get-in @store [:entries %]))
                           (filter #(= :turn-round
                                       (get-in % [:evidence/body :event])))
                           first)
                body (:evidence/body round)
                cost (select-keys body (keys expected))
                usage-events (filter #(= "usage" (:type %)) @events)]
            (is (= (or expected-cost {}) cost))
            (is (not-any? (fn [[_ v]] (nil? v))
                          (filter (fn [[k _]] (= "cost" (namespace k))) body)))
            (is (= (if expected-cost
                     [(assoc expected-cost :type "usage")]
                     [])
                   (vec usage-events)))))))))

(deftest zaif-profile-records-prompt-decision-and-final-round
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:evidence-store store :profile :zaif})]
    (with-redefs [zai/chat! (fn [_client _opts _messages]
                              (text-response "zaif done"))]
      (is (= "zaif done" (:result (invoke "choose and prove" nil))))
      (let [entries (mapv #(get-in @store [:entries %]) (:order @store))
            events (mapv #(get-in % [:evidence/body :event]) entries)
            turn-ids (set (keep #(get-in % [:evidence/body :turn-id]) entries))]
        (is (= [:turn-start :zaif-arm-choice :zaif-arm-choice :turn-round]
               events))
        (is (= 1 (count turn-ids)))
        (is (= [:transcript :turn-start :zaif]
               (:evidence/tags (first entries))))))))

(deftest clocked-mission-enters-live-shaped-zaif-decision
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:evidence-store store :profile :zaif})]
    (with-redefs [zai/chat! (fn [_client _opts _messages]
                              (text-response "done"))]
      (invoke "continue without naming the task" nil
              {:dispatch-id "job-d10"
               :mission-id "M-futon-forward-model"})
      (let [entry (->> (:order @store)
                       (map #(get-in @store [:entries %]))
                       (filter #(= :zaif-arm-choice
                                   (get-in % [:evidence/body :event])))
                       first)
            body (:evidence/body entry)]
        (is (= "M-futon-forward-model" (:mission body)))
        (is (= "M-futon-forward-model"
               (get-in body [:inputs-snapshot :mission])))
        (is (= :dispatch/mission-id
               (get-in body [:inputs-snapshot :mission-source])))
        (is (= 0.7071067811865476 (:gamma-used body))
            "the clocked mission selects its burned-in gamma cell")))))

(deftest missionless-live-shaped-zaif-decision-is-typed-unclocked
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:evidence-store store :profile :zaif})]
    (with-redefs [zai/chat! (fn [_client _opts _messages]
                              (text-response "done"))]
      (invoke "continue M-futon-forward-model" nil {:dispatch-id "job-unclocked"})
      (let [body (->> (:order @store)
                      (map #(get-in @store [:entries % :evidence/body]))
                      (filter #(= :zaif-arm-choice (:event %)))
                      first)]
        (is (nil? (:mission body)))
        (is (= :d10/unclocked
               (get-in body [:inputs-snapshot :mission-source])))))))

(deftest live-missionless-record-vocabulary-transition-pin
  ;; LIVE PIN: body fields copied verbatim from
  ;; e-0f2f9aec-6240-40e9-a25a-e45d9452076f. It predates D10 and therefore
  ;; has neither a body mission nor an inputs-snapshot mission-source.
  (let [live-body
        {:turn-id "zai-turn-a5e293f5-a9f5-4d1f-89e0-0f415d1ecaa9"
         :inputs-digest {:sha256-16 "8152eff576f2dc85" :chars 211}
         :arm :retrieve
         :why "zaif v0 chose retrieve: retrieve 0.746, act 0.000, ask 0.150, yield 0.000"
         :g-terms {:retrieve 0.7456643332946383 :act 0.0 :ask 0.15 :yield 0.0}
         :constant 0.15
         :pairing-key "zai-turn-a5e293f5-a9f5-4d1f-89e0-0f415d1ecaa9:r1"
         :gamma-used 1.0
         :round 1
         :event :zaif-arm-choice
         :constant-label :sweep
         :operator-attention-cost 0.15
         :inputs-snapshot
         {:task-belief {}
          :c-belief {:operator-c-uncertainty 0.3}
          :gamma "{nil {:policy-precision 1.0}}"
          :observations {:posting-stats
                         {:total-docs 106 :dfs [1 1 1 1 1 1 1 1 1 1]
                          :estimated-tokens 212}}}}
        new-mission-source :d10/unclocked]
    (is (nil? (:mission live-body)))
    (is (nil? (get-in live-body [:inputs-snapshot :mission-source])))
    (is (= :d10/unclocked new-mission-source))
    (is (not= (get-in live-body [:inputs-snapshot :mission-source])
              new-mission-source))))

(deftest invoke-construction-requires-evidence-store
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"requires a durable evidence store"
       (zai/make-invoke-fn {:agent-id "zai-no-store"
                            :api-key "test-key"
                            :memory-mode :none}))))

(deftest transcript-persistence-failure-is-counted-without-killing-turn
  (let [store (atom {:entries {} :order []})
        before (:failure-count (zai/transcript-persistence-status))]
    (with-redefs [boundary/append!
                  (fn [& _] {:ok false :error/code :store-rejected})]
      (is (nil? (#'zai/persist-turn-start!
                 {:evidence-store store :agent-id "zai-test" :sid "sid"
                  :dispatch-id "job" :turn-id "turn" :profile :zai
                  :prompt "must remain a live turn"}))))
    (let [status (zai/transcript-persistence-status)]
      (is (= (inc before) (:failure-count status)))
      (is (string? (:last-error status))))))

(deftest refused-memory-record-persists-full-violation-reason
  (let [reason (str "EvidenceEntry subject ref/type rejected: "
                    (apply str (repeat 400 "x")) " END-OF-REASON")
        result {:ok false
                :error {:error/code :invalid-entry
                        :error/message "EvidenceEntry did not conform to shape"
                        :error/context
                        {:receipt
                         {:ok false
                          :error/code :invalid-entry
                          :invariant/violation
                          {:invariant "I-evidence-per-turn"
                           :kind :shape
                           :reason reason}}}}}
        agent-content (#'zai/result-string result)
        executed [{:error? true
                   :result result
                   :message {:content agent-content}}]
        calls (#'zai/transcript-calls
               [{:name "memory_record" :input {:name "bad-ref"}}]
               executed)
        store (atom {:entries {} :order []})]
    (#'zai/persist-round!
     {:evidence-store store :agent-id "zai-1" :sid "sid-refusal"
      :turn-id "turn-refusal" :profile :zai :round 1 :text "" :calls calls})
    (let [entry (get-in @store [:entries (first (:order @store))])
          call (get-in entry [:evidence/body :calls 0])]
      ;; The model-facing result uses the 12k cap, not the 240-char transcript
      ;; preview, so this incident's diagnostic reached the agent in full.
      (is (str/includes? agent-content "END-OF-REASON"))
      (is (str/includes? (get-in call [:result :preview]) "…[+"))
      ;; The durable record separately preserves the structured refusal.
      (is (= :invalid-entry (get-in call [:refusal :error/code])))
      (is (= :shape (get-in call [:refusal :invariant/violation :kind])))
      (is (= reason (get-in call [:refusal :invariant/violation :reason]))))))

(deftest minus40-read-results-are-kept-in-full-on-the-round-record
  ;; m40_find lists one memory per line; at 240 chars the preview keeps two
  ;; or three of ten. The scope view reads the names back from :result-text.
  (let [lines (for [i (range 10)] (str "memory-number-" i "  cc:-home-joe\n    line about " i))
        m40-content (json/generate-string {:ok true :result (str/join "\n" lines)})
        file-content (apply str (repeat 600 "x"))
        calls (#'zai/transcript-calls
               [{:name "m40_find" :input {:terms ["scope"]}}
                {:name "read_file" :input {:path "/x"}}
                {:name "m40_state" :input {:date "2026-10-16"}}]
               [{:error? false :message {:content m40-content}}
                {:error? false :message {:content file-content}}
                {:error? true :result {:ok false :error "m40: boom"}
                 :message {:content "{\"ok\":false}"}}])
        [find-call read-call failed-call] calls]
    (is (str/includes? (get-in find-call [:result :preview]) "…[+"))
    (is (= m40-content (:result-text find-call)))
    (is (str/includes? (:result-text find-call) "memory-number-9"))
    (is (not (contains? read-call :result-text)))
    (is (not (contains? failed-call :result-text)))
    (is (= "m40: boom" (:error-text failed-call)))))

(deftest memory-read-is-registered-and-dispatched-with-the-evidence-store
  (let [specs (#'zai/openai-tools :full)
        spec (some #(when (= "memory_read" (get-in % [:function :name])) %)
                   specs)
        captured (atom nil)
        store (atom {:entries {} :order []})
        call {:id "tc-memory-read"
              :type "function"
              :function {:name "memory_read"
                         :arguments "{\"evidence_id\":\"e-one\"}"}}
        executed
        (with-redefs [memory-backend/memory-read
                      (fn [ctx args]
                        (reset! captured [ctx args])
                        {:ok true :result {:items []}})]
          (#'zai/execute-tool
           (tools/make-mock-backend)
           {:agent-id "zai-test" :session-id-atom (atom "sid")
            :evidence-store store}
           call))]
    (is (some? spec))
    (is (str/includes? (get-in spec [:function :description]) "FULL BODY"))
    (is (= {:evidence-id "e-one"} (second @captured)))
    (is (identical? store (:evidence-store (first @captured))))
    (is (true? (get-in executed [:result :ok])))))

(deftest memory-search-dispatches-the-f8-query-shape-to-shared-semantics
  (let [captured (atom nil)
        store (atom {:entries {} :order []})
        call {:id "tc-memory-search"
              :type "function"
              :function {:name "memory_search"
                         :arguments "{\"tags\":[\"a03J04\"],\"limit\":10}"}}
        executed
        (with-redefs [memory-backend/memory-search
                      (fn [ctx args]
                        (reset! captured [ctx args])
                        {:ok true :result {:items [{:id "e-d11811de"}]}})]
          (#'zai/execute-tool
           (tools/make-mock-backend)
           {:agent-id "f8-student" :session-id-atom (atom "sid")
            :evidence-store store}
           call))]
    (is (= {:tags ["a03J04"] :limit 10} (second @captured)))
    (is (identical? store (:evidence-store (first @captured))))
    (is (= "e-d11811de"
           (get-in executed [:result :result :items 0 :id])))))

(def m40-tool-names
  #{"m40_asof" "m40_state" "m40_history" "m40_find" "m40_near"
    "sorry_list" "sorry_discharge" "memory_assert"})

(defn- execute-m40
  [agent-id tool-name args]
  (#'zai/execute-tool
   (tools/make-mock-backend)
   {:agent-id agent-id :session-id-atom (atom "sid")
    :evidence-store (atom {:entries {} :order []})}
   {:id (str "tc-" tool-name)
    :type "function"
    :function {:name tool-name :arguments (json/generate-string args)}}))

(deftest minus40-tools-are-advertised-as-one-memory-family
  (let [full (set (map #(get-in % [:function :name]) (#'zai/openai-tools :full)))
        files (set (map #(get-in % [:function :name]) (#'zai/openai-tools :files)))
        none (set (map #(get-in % [:function :name]) (#'zai/openai-tools :none)))]
    (is (every? full m40-tool-names))
    (is (every? @#'zai/memory-family-tool-names m40-tool-names))
    (is (empty? (set/intersection files m40-tool-names)))
    (is (empty? (set/intersection none m40-tool-names)))))

(deftest minus40-tool-dispatch-preserves-json-and-maps-process-results
  (let [calls (atom [])
        stub (fn [argv]
               (swap! calls conj argv)
               (case (count @calls)
                 1 {:exit 0 :out "state result" :err ""}
                 2 {:exit 1 :out "tool refused" :err "ignored"}
                 3 {:exit 2 :out "ignored" :err "bad JSON"}
                 4 {:exit 124 :out "" :err ""}))]
    (with-redefs-fn {#'zai/m40-shell stub}
      (fn []
        (let [ok (execute-m40 "zai-1" "m40_state" {:date "2026-10-15"})
              tool-error (execute-m40 "zai-1" "m40_find" {:terms ["x"]})
              bad-call (execute-m40 "zai-1" "sorry_discharge"
                                    {:id "s-1" :side "a" :note "resolved"})
              timed-out (execute-m40 "zai-1" "sorry_list" {})
              state-call (first @calls)]
          (is (= ["m40_state" "{\"date\":\"2026-10-15\"}"]
                 (take-last 2 state-call)))
          (is (= {:ok true :result "state result"} (:result ok)))
          (is (= {:ok false :error "tool refused"} (:result tool-error)))
          (is (= {:ok false :error "m40: bad JSON"} (:result bad-call)))
          (is (= {:ok false :error "m40: timed out after 120s"}
                 (:result timed-out))))))))

(deftest memory-assert-defaults-project-and-preserves-hook
  (let [call (atom nil)]
    (with-redefs-fn {#'zai/m40-shell
                     (fn [argv]
                       (reset! call argv)
                       {:exit 0 :out "appended" :err ""})}
      (fn []
        (let [executed (execute-m40 "zai-7" "memory_assert"
                                    {:name "note.md" :line "one fact"
                                     :hook "retrieval cue"})
              args (json/parse-string (last @call) true)]
          (is (= "zai-7" (:project args)))
          (is (= "retrieval cue" (:hook args)))
          (is (= {:ok true :result "appended"} (:result executed))))))))

(deftest round-commits-names-the-seats-own-commits-in-a-real-repo
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "zai-commits" (make-array java.nio.file.attribute.FileAttribute 0)))
        git (fn [& args] (apply shell/sh "git" "-C" dir args))
        commit! (fn [msg] (spit (str dir "/f.txt") msg :append true)
                  (git "add" "f.txt")
                  (git "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" msg)
                  (str/trim (:out (git "rev-parse" "HEAD"))))
        _ (git "init" "-q")
        other (commit! "someone else's commit")
        quiet (commit! "Quiet commit made by the seat")
        loud (commit! "Loud commit")
        shell (fn [command output & [error?]]
                [{:name "run_shell" :input {:command command}}
                 (cond-> {:message {:content output}} error? (assoc :error? true))])
        rounds [(shell (str "cd " dir " && git commit -q -F - <<'MSG'\nQuiet commit made by the seat\n\nbody\nMSG") "")
                (shell (str "git -C " dir " commit -m \"Loud commit\"")
                       (str "[master " (subs loud 0 7) "] Loud commit\n 1 file changed"))
                (shell (str "git -C " dir " commit -m \"never landed\"") "error" true)
                (shell (str "git -C " dir " log --oneline") (str (subs other 0 7) " someone else's commit"))
                (shell (str "git -C " dir " commit -q -m 'No such subject'") "")]
        got (zai/round-commits (mapv first rounds) (mapv second rounds) "/nonexistent"
                               @#'zai/shell-git)]
    (is (= [[quiet :subject] [loud :sha-printed] [nil :unresolved]]
           (mapv (juxt :sha :match) got))
        "quiet commit found by its message, printed commit by its sha, an unfound one kept as nil; the failed call and the log read are not commits")
    (is (not-any? #(= other (:sha %)) got)
        "a commit the seat did not make is never attributed to it")
    (is (= "No such subject" (:subject (last got))))))


(deftest turn-result-carries-summed-usage-for-the-terminal-job
  ;; 2026-10-09: a Z.AI turn returned no :usage, so WM jobs on zai seats read
  ;; :provider-usage-missing-or-invalid although every round reported tokens.
  (let [responses (atom [(assoc (tool-response 0)
                                :model "glm-test"
                                :usage {:prompt_tokens 100 :completion_tokens 10
                                        :total_tokens 110
                                        :prompt_tokens_details {:cached_tokens 40}})
                         (assoc (tool-response 1)
                                :usage {:prompt_tokens 200 :completion_tokens 20
                                        :total_tokens 220})
                         (assoc (text-response-with-usage
                                 "done" {:prompt_tokens 300 :completion_tokens 30
                                         :total_tokens 330})
                                :model "glm-test")])
        invoke (make-invoke {})]
    (with-redefs-fn {#'zai/chat! (fn [_ _ _]
                                   (let [r (first @responses)]
                                     (swap! responses rest)
                                     r))
                     #'zai/execute-tool fake-tool-result}
      (fn []
        (let [resp (invoke "work" nil)]
          (is (= "done" (:result resp)))
          (is (= {:cost/input-tokens 600 :cost/output-tokens 60
                  :cost/total-tokens 660 :cost/cached-input-tokens 40
                  :cost/source :zai :cost/calls 3 :cost/model "glm-test"}
                 (:usage resp))))))))

(deftest turn-without-reported-usage-claims-none
  (let [invoke (make-invoke {})]
    (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))]
      (is (not (contains? (invoke "work" nil) :usage))))))

(deftest add-usage-tolerates-nil-and-partial-counters
  (is (nil? (zai/add-usage nil nil)))
  (is (= {:cost/input-tokens 5 :cost/source :zai :cost/calls 1}
         (zai/add-usage nil {:cost/input-tokens 5 :cost/source :zai}))))

(defn- turn-start-body [store]
  (some (fn [id]
          (let [body (get-in @store [:entries id :evidence/body])]
            (when (= :turn-start (:event body)) body)))
        (:order @store)))

(deftest new-full-memory-turn-injects-before-round-one
  (let [store (atom {:entries {} :order []})
        payload-root (str (java.nio.file.Files/createTempDirectory
                           "zai-payload-test-"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
        calls (atom [])
        messages (atom nil)
        invoke (make-invoke {:memory-mode :full :evidence-store store})
        prompt "--- CURRENT TURN ---\nSurface: test\n---\n\nreview this packet"
        delivered (str "minus40 memories injected before round 1\nFACT 象 😀\n\n" prompt)
        response {:enabled true
                  :memories [{:id "cc:-home-joe/agency-send-mode-brief-trap"
                              :score 0.5276}]
                  :block "minus40 memories injected before round 1\nFACT 象 😀"
                  :elapsed-ms 17}]
    (with-redefs-fn
      {#'zai/inject-shell
       (fn [argv input]
         (swap! calls conj [argv input])
         {:exit 0 :out (json/generate-string response) :err ""})
       #'zai/chat! (fn [_ _ ms] (reset! messages ms) (text-response "done"))
       #'memory-backend/boot-packet-string (constantly "")
       #'memory-backend/rehydration-string (constantly "")}
      (fn []
        (binding [zai/*dispatch-payload-store-root* payload-root]
          (is (= "done" (:result (invoke prompt nil)))))
        (is (= delivered (get-in @messages [(dec (count @messages)) :content])))
        (is (not (str/includes? (get-in @messages [0 :content]) "FACT")))
        (is (= ["timeout" "--signal=TERM" "20s" "python3" "-I"
                "/home/joe/code/minus40/scripts/inject.py"
                "--agent" "zai-test"]
               (first (first @calls))))
        (is (= prompt (second (first @calls))))
        (is (= ["cc:-home-joe/agency-send-mode-brief-trap"]
               (:injected (turn-start-body store))))
        (is (= 17 (:injected-ms (turn-start-body store))))
        (is (not (contains? (turn-start-body store) :prompt))
            "a stored payload is referenced, not copied into evidence")
        (is (= (count prompt) (:prompt-chars (turn-start-body store))))
        (is (= "--- CURRENT TURN ---\nSurface: test"
               (:header (turn-start-body store))))
        (is (= "dispatch-payloads" (:payload-store (turn-start-body store))))
        (is (= (count delivered) (:payload-chars (turn-start-body store))))
        (is (= delivered
               (payload-store/resolve-text
                payload-root (:payload-sha256 (turn-start-body store)))))
        (let [offset (:payload-prompt-offset-bytes (turn-start-body store))
              bytes (.getBytes ^String delivered java.nio.charset.StandardCharsets/UTF_8)]
          (is (= prompt (String. bytes (int offset) (int (- (alength bytes) offset))
                                 java.nio.charset.StandardCharsets/UTF_8))
              "the offset recovers the pre-memory prompt exactly"))))))

(deftest payload-store-failure-is-recorded-and-the-turn-continues
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:memory-mode :none :evidence-store store})]
    (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))
                  payload-store/put-text! (fn [& _] (throw (ex-info "disk unavailable" {})))]
      (binding [zai/*dispatch-payload-store-root* "/isolated-test-root"]
        (is (= "done" (:result (invoke "still run" nil)))))
      (is (= :payload-store-write-failed
             (get-in (turn-start-body store) [:payload-error :kind])))
      (is (= "disk unavailable"
             (get-in (turn-start-body store) [:payload-error :message])))
      (is (= "still run" (:prompt (turn-start-body store)))
          "a failed put keeps the prompt inline so the turn text is not lost"))))

(deftest injection-is-typed-absent-and-never-fails-a-turn
  (doseq [{:keys [label memory-mode context shell-result expected-calls]}
          [{:label "disabled seat" :memory-mode :files
            :shell-result (AssertionError. "must not call") :expected-calls 0}
           {:label "no-memory seat" :memory-mode :none
            :shell-result (AssertionError. "must not call") :expected-calls 0}
           {:label "continuation" :memory-mode :full
            :context {:caller "auto-bellback"}
            :shell-result (AssertionError. "must not call") :expected-calls 0}
           {:label "non-zero exit" :memory-mode :full
            :shell-result {:exit 1 :out "" :err "failed"} :expected-calls 1}
           {:label "timeout" :memory-mode :full
            :shell-result {:exit 124 :out "" :err "timed out"} :expected-calls 1}]]
    (let [store (atom {:entries {} :order []})
          calls (atom 0)
          messages (atom nil)
          invoke (make-invoke {:memory-mode memory-mode :evidence-store store})]
      (with-redefs-fn
        {#'zai/inject-shell
         (fn [_ _]
           (swap! calls inc)
           (if (instance? Throwable shell-result)
             (throw shell-result)
             shell-result))
         #'zai/chat! (fn [_ _ ms] (reset! messages ms) (text-response "done"))
         #'memory-backend/boot-packet-string (constantly "")
         #'memory-backend/rehydration-string (constantly "")}
        (fn []
          (is (= "done" (:result (invoke "plain packet" nil context))) label)
          (is (= expected-calls @calls) label)
          (is (= "plain packet" (get-in @messages [(dec (count @messages)) :content])) label)
          (is (= [] (:injected (turn-start-body store))) label)
          (is (number? (:injected-ms (turn-start-body store))) label))))))

;;; --- Default context policy and 1261 prompt-length recovery (2026-10-19) ---

(defn- compaction-rows
  [store]
  (->> (:order @store) (map #(get-in @store [:entries %]))
       (filter #(= :context-compaction (get-in % [:evidence/body :event])))))

(defn- refusal-response
  []
  {:error {:message "HTTP 400"
           :body {:error {:code "1261"
                          :message "Prompt exceeds max length"}}}})

(deftest seat-without-explicit-policy-compacts-past-the-default-cap
  ;; Before 2026-10-19 a zai seat built with no :context-policy never
  ;; compacted: the gate was inert and the conversation grew until the
  ;; provider refused it (zai-7, 2026-10-18).
  (let [store (atom {:entries {} :order []})
        invoke (make-invoke {:evidence-store store})]
    (with-redefs [zai/chat! (fn [_client opts _messages]
                              (if (:no-tools? opts)
                                (text-response "summary of the earlier work")
                                (text-response-with-usage
                                 "done" {:prompt_tokens 200000
                                         :completion_tokens 100
                                         :total_tokens 200100})))]
      (is (= "done" (:result (invoke "first job" nil))))
      (is (= "done" (:result (invoke "second job" nil))))
      (let [rows (compaction-rows store)]
        (is (= 1 (count rows)))
        (is (= :over-cap (get-in (first rows) [:evidence/body :reason])))
        (is (= :summary (get-in (first rows) [:evidence/body :method])))))))

(deftest provider-refusal-compacts-and-one-retry-succeeds
  (let [store (atom {:entries {} :order []})
        calls (atom 0)
        invoke (make-invoke {:evidence-store store})]
    (with-redefs [zai/chat! (fn [_client opts _messages]
                              (let [n (swap! calls inc)]
                                (if (and (= 1 n) (not (:no-tools? opts)))
                                  (refusal-response)
                                  (if (:no-tools? opts)
                                    (text-response "summary of the earlier work")
                                    (text-response "recovered")))))]
      (let [resp (invoke "big job" nil)]
        (is (= "recovered" (:result resp)))
        (is (nil? (:error resp)))
        (let [rows (compaction-rows store)]
          (is (= 1 (count rows)))
          (is (= :provider-refused (get-in (first rows) [:evidence/body :reason]))))))))

(deftest provider-refusal-twice-fails-naming-both-attempts
  (let [store (atom {:entries {} :order []})
        calls (atom 0)
        invoke (make-invoke {:evidence-store store})]
    (with-redefs [zai/chat! (fn [_client _opts _messages]
                              (swap! calls inc)
                              (refusal-response))]
      (let [resp (invoke "doomed job" nil)]
        (is (nil? (:result resp)))
        (is (str/includes? (:error resp) "both attempts"))
        ;; exactly two model-turn attempts (plus the one summary call)
        (is (= 3 @calls))
        (let [rows (compaction-rows store)]
          (is (= 1 (count rows)))
          (is (= :provider-refused (get-in (first rows) [:evidence/body :reason])))
          (is (= :clear (get-in (first rows) [:evidence/body :method]))))))))

(deftest context-cap-env-override-is-a-number
  ;; Review fix: (some-> ... parse-long pos?) returned true, not the cap.
  (with-redefs [zai/getenv (fn [k] (when (= k "FUTON3C_ZAI_CONTEXT_CAP") " 90000 "))]
    (is (= 90000 (zai/default-zai-context-cap-tokens))))
  (with-redefs [zai/getenv (fn [k] (when (= k "FUTON3C_ZAI_CONTEXT_CAP") "-5"))]
    (is (= 128000 (zai/default-zai-context-cap-tokens))))
  (with-redefs [zai/getenv (fn [_] nil)]
    (is (= 128000 (zai/default-zai-context-cap-tokens)))))

(deftest invoke-exposes-only-captured-reader-configuration
  (let [invoke (make-invoke {:model "configured-model" :max-tokens 4096})
        config (:reader/configuration (meta invoke))]
    (is (= {:provider :zai-api-compatible :model "configured-model" :output-budget 4096} config))
    (is (= #{:reader/configuration} (set (keys (meta invoke)))))
    (is (= 8192 (get-in (meta (make-invoke {:model "configured-model"}))
                        [:reader/configuration :output-budget])))))

(deftest default-sampling-keeps-thinking-on
  ;; 2026-12-05: glm-5.3/glm-5.4 answer HTTP 400 code 1210 to thinking
  ;; {:type "disabled"} or reasoning_effort "none" ("This model always engages
  ;; in thinking and cannot be disabled; please use low, high, or max").
  (testing "the default request turns thinking on with an effort Z.AI accepts"
    (is (= "enabled" (get-in zai/default-sampling [:thinking :type])))
    (is (contains? #{"low" "high" "max"} (:reasoning-effort zai/default-sampling)))))
