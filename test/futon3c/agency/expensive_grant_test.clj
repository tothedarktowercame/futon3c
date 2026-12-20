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
              grant/*password-path* (str dir "/password.edn")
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

(deftest auto-bellback-to-own-dispatch-does-not-need-or-consume-grant
  (let [own-job {:job-id "invoke-own" :caller "claude-fable-seat"}
        other-job {:job-id "invoke-other" :caller "claude-other"}
        jobs {"invoke-own" own-job "invoke-other" other-job}
        agents {"claude-fable-seat" {:agent/type :claude
                                      :agent/session-id "fable-session"
                                      :agent/metadata {:model "claude-fable-5-2"}}}
        opts {:get-agent (fake-registry agents) :get-job jobs}
        bellback {:caller "auto-bellback"
                  :agent-id "claude-fable-seat"
                  :bellback-of "invoke-own"}]
    (is (nil? (grant/check-job bellback opts))
        "a Fable seat may receive the reply to its own dispatch")
    (is (= :grant/required
           (:error/code (grant/check-job (assoc bellback :bellback-of "invoke-other") opts)))
        "a forged correlation to another agent's dispatch is refused")
    (is (= :grant/required
           (:error/code (grant/check-job (dissoc bellback :bellback-of) opts)))
        "an uncorrelated auto-bellback is refused")
    (is (= :grant/required
           (:error/code (grant/check-job (assoc bellback :bellback-of "invoke-unknown") opts)))
        "an unknown original job is refused")
    (grant/grant! "auto-bellback" "bellback-session" 2)
    (is (nil? (grant/check-job bellback
                               (assoc opts :get-agent
                                      (fake-registry
                                       (assoc agents "auto-bellback"
                                              {:agent/session-id "bellback-session"})))))
        "the own-dispatch exception also passes when a grant exists")
    (is (= 2 (:uses-left (first (:grants (json/parse-string
                                          (:body (grant/handle-list nil)) true)))))
        "receiving a reply consumes no grant use")
    (is (= :grant/required
           (:error/code
            (grant/check-job {:caller "claude-other" :agent-id "claude-fable-seat"}
                             opts)))
        "an ordinary expensive dispatch is still refused")
    (let [event (->> (str/split-lines
                      (slurp (io/file grant/*grants-dir* "audit.jsonl")))
                     (map #(json/parse-string % true))
                     (filter #(= "allowed" (:event %)))
                     first)]
      (is (= "reply-to-own-dispatch" (:reason event)))
      (is (= "invoke-own" (:original-job-id event))))))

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

;; ---------------------------------------------------------------------------
;; Step 2b: password-gated grant/revoke endpoints
;; ---------------------------------------------------------------------------

(defn- post-body
  "A Ring-style request carrying a JSON body."
  [m]
  {:body (json/generate-string m)})

(defn- body-json [response]
  (json/parse-string (:body response) true))

(deftest password-hash-roundtrip
  (let [record (grant/hash-password "correct horse")]
    (is (= 210000 (:iterations record)))
    (is (string? (:salt record)))
    (is (string? (:hash record)))
    (is (true? (grant/verify-password record "correct horse")))
    (is (false? (grant/verify-password record "wrong horse")))
    (is (false? (grant/verify-password nil "correct horse")))
    (is (false? (grant/verify-password {} "correct horse")))
    (is (false? (grant/verify-password (assoc record :hash "!!!not-base64") "correct horse")))))

(deftest right-password-grants-and-gate-admits
  (grant/write-password-file! (grant/hash-password "joe-secret"))
  (let [response (grant/handle-grant
                  (post-body {:agent-id "claude-99" :password "joe-secret"})
                  {:get-agent (fake-registry caller-agent)})]
    (is (= 200 (:status response)))
    (is (true? (:ok (body-json response))))
    (is (true? (grant/live-grant? "claude-99" "sess-a")))
    (is (nil? (grant/check-job
               {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
               {:get-agent (fake-registry caller-agent)}))
        "the gate now admits an astra job from the granted session")))

(deftest wrong-password-refused-and-audited-without-password
  (grant/write-password-file! (grant/hash-password "joe-secret"))
  (let [response (grant/handle-grant
                  (post-body {:agent-id "claude-99" :password "hunter2"})
                  {:get-agent (fake-registry caller-agent)})]
    (is (= 403 (:status response)))
    (is (= "bad-password" (:err (body-json response))))
    (is (false? (grant/live-grant? "claude-99" "sess-a")))
    (let [audit-text (slurp (io/file grant/*grants-dir* "audit.jsonl"))]
      (is (re-find #"grant-denied" audit-text))
      (is (not (str/includes? audit-text "hunter2"))
          "the attempted password never reaches the audit log"))))

(deftest no-password-file-refuses-every-grant
  (let [response (grant/handle-grant
                  (post-body {:agent-id "claude-99" :password "anything"})
                  {:get-agent (fake-registry caller-agent)})]
    (is (= 403 (:status response)))
    (is (= "no-password-set" (:err (body-json response))))
    (is (false? (grant/live-grant? "claude-99" "sess-a")))))

(deftest unknown-agent-is-not-found
  (let [response (grant/handle-grant
                  (post-body {:agent-id "ghost-1" :password "x"})
                  {:get-agent (fake-registry caller-agent)})]
    (is (= 404 (:status response)))))

(deftest revoke-needs-no-password-and-gate-refuses-again
  (grant/write-password-file! (grant/hash-password "joe-secret"))
  (grant/handle-grant (post-body {:agent-id "claude-99" :password "joe-secret"})
                      {:get-agent (fake-registry caller-agent)})
  (is (true? (grant/live-grant? "claude-99" "sess-a")))
  (let [response (grant/handle-revoke (post-body {:agent-id "claude-99"}))]
    (is (= 200 (:status response)))
    (is (= 1 (:revoked (body-json response)))))
  (is (false? (grant/live-grant? "claude-99" "sess-a")))
  (is (= :grant/required
         (:error/code (grant/check-job
                       {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
                       {:get-agent (fake-registry caller-agent)})))
      "after revoke the gate refuses again"))

(deftest list-never-contains-password-material
  (grant/write-password-file! (grant/hash-password "joe-secret"))
  (grant/grant! "claude-99" "sess-a")
  (let [response (grant/handle-list {})
        body (:body response)]
    (is (= 200 (:status response)))
    (is (= 1 (count (:grants (body-json response)))))
    (doseq [needle ["salt" "hash" "pbkdf2" "joe-secret" "iterations"]]
      (is (not (str/includes? body needle))
          (str "GET body must not contain " needle)))))

(deftest password-file-is-written-owner-only
  (let [f (grant/write-password-file! (grant/hash-password "joe-secret"))
        perms (java.nio.file.Files/getPosixFilePermissions
               (.toPath f)
               (make-array java.nio.file.LinkOption 0))]
    (is (= #{"OWNER_READ" "OWNER_WRITE"} (set (map str perms))))))

(deftest hash-in-the-writable-grants-dir-is-not-read
  ;; Agents run as the JVM's Unix user, so they can write *grants-dir*. A hash
  ;; planted there (or a staged copy left by set-password) must not unlock a
  ;; grant: the gate reads only *password-path*, which defaults outside it.
  (is (str/starts-with? (.getRawRoot #'grant/*password-path*) "/etc/"))
  (let [elsewhere (str grant/*grants-dir* "-root/password.edn")]
    (binding [grant/*password-path* elsewhere]
      (let [planted (grant/hash-password "agent-chosen")]
        (grant/write-password-file! planted (io/file grant/*grants-dir* "password.edn"))
        (grant/write-password-file! planted (io/file grant/*grants-dir* "password.edn.staged")))
      (let [response (grant/handle-grant
                      (post-body {:agent-id "claude-99" :password "agent-chosen"})
                      {:get-agent (fake-registry caller-agent)})]
        (is (= 403 (:status response)))
        (is (= "no-password-set" (:err (body-json response))))
        (is (false? (grant/live-grant? "claude-99" "sess-a")))))))

(deftest one-use-grant-admits-one-job-then-revokes-itself
  (grant/grant! "claude-99" "sess-a" 1)
  (let [job {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
        opts {:get-agent (fake-registry caller-agent)}]
    (is (nil? (grant/check-job job opts)) "the first job is admitted")
    (is (false? (grant/live-grant? "claude-99" "sess-a")) "the grant is spent")
    (is (= :grant/required (:error/code (grant/check-job job opts)))
        "a second job is refused without Joe revoking anything")
    (is (= "used" (:revoked-by (first (:grants (body-json (grant/handle-list nil)))))))))

(deftest one-use-grant-through-the-http-handler
  (grant/write-password-file! (grant/hash-password "joe-secret"))
  (let [response (grant/handle-grant
                  (post-body {:agent-id "claude-99" :password "joe-secret" :uses 1})
                  {:get-agent (fake-registry caller-agent)})
        job {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
        opts {:get-agent (fake-registry caller-agent)}]
    (is (= 1 (:uses-left (:grant (body-json response)))))
    (is (nil? (grant/check-job job opts)))
    (is (= :grant/required (:error/code (grant/check-job job opts))))))

(deftest plain-grant-is-not-used-up
  (grant/grant! "claude-99" "sess-a")
  (let [job {:caller "claude-99" :agent-id "codex-99" :model "gpt-6.2-astra"}
        opts {:get-agent (fake-registry caller-agent)}]
    (dotimes [_ 3] (is (nil? (grant/check-job job opts))))
    (is (true? (grant/live-grant? "claude-99" "sess-a")))))
