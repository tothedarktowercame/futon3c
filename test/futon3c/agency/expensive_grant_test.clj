(ns futon3c.agency.expensive-grant-test
  "Hermetic tests for the expensive-model grant gate (E-expensive-model-grant).
   Temp dirs only; no ~/storage writes; registry access is injected except in
   the http hook test, which uses unique unregistered agent ids."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agency.artifact-activation :as artifact-activation]
            [futon3c.agency.expensive-grant :as grant]
            [futon3c.social.mesh-test-fixtures :as mesh-fixtures]
            [futon3c.transport.http :as http]))

(def ^:private test-dir
  (str (System/getProperty "java.io.tmpdir")
       "/expensive-grant-test-" (System/currentTimeMillis)))

(defn- with-temp-grant-store [f]
  (let [dir (str test-dir "/" (System/nanoTime))]
    (.mkdirs (io/file dir))
    (binding [grant/*grants-dir* dir
              grant/*codex-config-path* (str dir "/config.toml")]
      (grant/reset-grant-store!)
      (f))))

(use-fixtures :each with-temp-grant-store mesh-fixtures/with-store
              (fn [f]
                (with-redefs [artifact-activation/submit-work! (fn [& _] :submitted)]
                  (http/reset-invoke-jobs!)
                  (f))))

(defn- fake-registry
  "A get-agent over a plain map of id -> agent record."
  [agents]
  (fn [id] (get agents (str id))))

(def ^:private caller-agent
  {"claude-99" {:agent/id {:id/value "claude-99"}
                :agent/session-id "sess-a"}})

(deftest expensive-model-classification
  (is (true? (grant/expensive-model? "gpt-6.2-astra")))
  (is (true? (grant/expensive-model? "claude-fable-5-2")))
  (is (false? (grant/expensive-model? "gpt-6.2-sol")))
  (is (false? (grant/expensive-model? "claude-opus-5-5")))
  (is (false? (grant/expensive-model? nil))))

(deftest ungranted-astra-job-is-refused
  (let [refusal (grant/check-job
                 {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                 {:get-agent (fake-registry caller-agent)})]
    (is (= :grant/required (:error/code refusal)))
    (is (re-find #"gpt-6\.2-astra needs Joe's grant for session claude-99/sess-a"
                 (:error/message refusal)))))

(deftest granted-then-revoked-session
  (grant/grant! "claude-99" "sess-a")
  (is (true? (grant/live-grant? "claude-99" "sess-a")))
  (is (nil? (grant/check-job
             {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
             {:get-agent (fake-registry caller-agent)}))
      "the same job runs once the session holds a grant")
  (is (true? (grant/revoke! "claude-99" "sess-a")))
  (is (false? (grant/live-grant? "claude-99" "sess-a")))
  (is (= :grant/required
         (:error/code (grant/check-job
                       {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                       {:get-agent (fake-registry caller-agent)})))
      "after revoke the refusal returns"))

(deftest grant-does-not-follow-re-registered-session
  (grant/grant! "claude-99" "sess-a")
  (let [re-registered {"claude-99" {:agent/id {:id/value "claude-99"}
                                    :agent/session-id "sess-b"}}]
    (is (= :grant/required
           (:error/code (grant/check-job
                         {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                         {:get-agent (fake-registry re-registered)})))
        "a grant to session A does not cover the same agent on session B")))

(deftest anonymous-callers-never-hold-a-grant
  (grant/grant! "claude-99" "sess-a")
  (doseq [caller [nil "" "http-caller" "not-on-the-roster"]]
    (is (= :grant/required
           (:error/code (grant/check-job
                         {:caller caller :agent-id "codex-99" :model "gpt-6.2-astra"}
                         {:get-agent (fake-registry caller-agent)})))
        (str "caller " (pr-str caller) " is anonymous to the gate"))))

(deftest inexpensive-models-are-never-refused
  (doseq [model ["gpt-6.2-sol" "claude-opus-5-5" "claude-sonnet-5-5" "k3" nil]]
    (is (nil? (grant/check-job
               {:caller "http-caller" :agent-id "codex-99" :model model}
               {:get-agent (fake-registry {})}))
        (str "model " (pr-str model) " needs no grant"))))

(deftest codex-seat-cli-default-is-checked
  (spit (io/file grant/*grants-dir* "config.toml")
        "model = \"gpt-6.2-astra\"\n")
  (is (= :grant/required
         (:error/code
          (grant/check-job
           {:caller "claude-99" :agent-id "codex-99" :model nil}
           {:get-agent (fake-registry
                        (assoc caller-agent "codex-99" {:agent/type :codex}))})))
      "a codex seat with no pinned model whose CLI default is astra is refused")
  (spit (io/file grant/*grants-dir* "config.toml") "model = \"gpt-6.2-sol\"\n")
  (is (nil? (grant/check-job
             {:caller "http-caller" :agent-id "codex-99" :model nil}
             {:get-agent (fake-registry
                          {"codex-99" {:agent/type :codex}})}))
      "the same seat is free when the CLI default is sol"))

(deftest seat-metadata-model-is-checked
  (is (= :grant/required
         (:error/code
          (grant/check-job
           {:caller "claude-99" :agent-id "claude-1" :model nil}
           {:get-agent (fake-registry
                        (assoc caller-agent
                               "claude-1" {:agent/type :claude
                                           :agent/metadata {:model "claude-fable-5-2"}}))})))
      "a registration metadata model of claude-fable-* is expensive"))

(deftest audit-trail-is-written
  (grant/grant! "claude-99" "sess-a")
  (grant/check-job {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                   {:get-agent (fake-registry caller-agent)})
  (grant/revoke! "claude-99" "sess-a")
  (grant/check-job {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                   {:get-agent (fake-registry caller-agent)})
  (let [events (map #(get (json/parse-string %) "event")
                    (str/split-lines
                     (slurp (io/file grant/*grants-dir* "audit.jsonl"))))]
    (is (= ["grant" "allowed" "revoke" "refusal"] events))))

;; ---------------------------------------------------------------------------
;; The http.clj hook: a job on an expensive model from an ungranted session
;; ends failed with terminal-code "grant/required" before any invoke runs.
;; ---------------------------------------------------------------------------

(deftest run-invoke-job-refuses-ungranted-expensive-model
  (http/reset-invoke-jobs!)
  (let [invoked (atom false)
        job-id (#'http/create-invoke-job!
                {:agent-id "codex-grant-gate-seat"
                 :prompt "run something"
                 :caller "grant-gate-anon-caller"
                 :surface "bell"
                 :model "gpt-6.2-astra"})]
    (with-redefs [http/invoke-agent-with-session-recovery!
                  (fn [& _] (reset! invoked true)
                    {:ok true :result "should never run" :session-id "s"})]
      (let [_result (#'http/run-invoke-job!
                     {:job-id job-id
                      :agent-id "codex-grant-gate-seat"
                      :prompt "run something"
                      :caller "grant-gate-anon-caller"
                      :surface "bell"
                      :model "gpt-6.2-astra"})
            job (get-in (#'http/ensure-invoke-jobs-ledger!) [:jobs job-id])]
        (is (false? @invoked) "the seat's invoke-fn never starts")
        (is (= "grant/required" (:terminal-code job)))
        (is (= "failed" (:state job)))
        (is (re-find #"ask Joe" (str (:terminal-message job))))))))

(deftest claude-seat-payload-model-does-not-mask-fable-registration
  ;; claude-N invoke-fns drop a per-call :model, so the seat's registered model runs.
  (is (= :grant/required
         (:error/code
          (grant/check-job {:caller "claude-99" :agent-id "claude-fable-seat" :model "claude-sonnet-5-5"}
                           {:get-agent (fake-registry
                                        (assoc caller-agent
                                               "claude-fable-seat" {:agent/type :claude
                                                                    :agent/metadata {:model "claude-fable-5-2"}}))})))))

(deftest codex-seat-without-config-model-fails-closed
  ;; No model line in config.toml: the CLI built-in default applies, which has been astra.
  (spit grant/*codex-config-path* "approval_policy = \"never\"\n")
  (is (= :grant/required
         (:error/code
          (grant/check-job {:caller "claude-99" :agent-id "codex-77" :model nil}
                           {:get-agent (fake-registry
                                        (assoc caller-agent "codex-77" {:agent/type :codex}))})))))
