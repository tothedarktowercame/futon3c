(ns futon3c.transport.http
  "HTTP REST adapter — thin Ring handler wired to the social pipeline.

   Adapter as boundary — not business logic. The handler only translates
   between HTTP requests/responses and pipeline function calls. No routing
   logic, mode classification, or evidence emission lives here.

   Routes:
     POST /dispatch  — classify + dispatch, return receipt or error
     POST /presence  — verify presence, return record or error
     GET  /session/:id — retrieve session by ID
     GET  /api/alpha/evidence — query evidence entries
     GET  /api/alpha/evidence/count — count evidence entries by filters
     GET  /api/alpha/evidence/:id — retrieve single evidence entry
     GET  /api/alpha/evidence/:id/chain — retrieve ancestor reply chain
     GET  /api/alpha/invoke/jobs — list recent invoke jobs
     GET  /api/alpha/coordination/edges — list social-layer mesh edges
     GET  /api/alpha/coordination/qa — run mesh misrouting QA
     GET  /api/alpha/invoke/jobs/:id — retrieve invoke job details
     POST /api/alpha/invoke/jobs/:id/ack — acknowledge an inbox delivery
     POST /api/alpha/invoke/jobs/:id/cancel — end THAT job by explicit request
                     (job grain: never interrupts a different job of the agent)
     GET  /api/alpha/agency/queue — operator view of the per-agent turn queues
     POST /api/alpha/agency/queue/hold — pause a queue after the turn in flight
     POST /api/alpha/agency/queue/release — lift a hold, resume the backlog
     POST /api/alpha/invoke/announce — record a queued invoke before external acceptance
     POST /api/alpha/bell — asynchronous fire-and-forget invoke (returns job-id immediately)
     POST /api/alpha/whistle — synchronous invoke (or NDJSON stream when stream=true)
     POST /api/alpha/whistle-stream — NDJSON streaming invoke with heartbeats
     POST /api/alpha/irc/send — post a line to IRC via server relay
     POST /api/alpha/invoke-delivery — record invoke delivery receipt metadata
     GET  /api/alpha/reflect/namespaces — list loaded Clojure namespaces
     GET  /api/alpha/reflect/ns/:ns — public vars in a namespace
     GET  /api/alpha/reflect/ns/:ns/full — all vars (public + private)
     GET  /api/alpha/reflect/var/:ns/:var — full var metadata (envelope)
     GET  /api/alpha/reflect/deps/:ns — namespace dependency graph
     GET  /api/alpha/reflect/java/:class — Java class reflection
     GET  /api/alpha/enrich/file?path=... — composite enrichment for a source file
     POST /api/alpha/evidence/psr — Pattern Selection Record (walkie-talkie)
     POST /api/alpha/evidence/pur — Pattern Use Record (walkie-talkie)
     POST /api/alpha/evidence/par — Post-Action Review (walkie-talkie)
     POST /api/alpha/arse/ask — post ArSE question (walkie-talkie)
     POST /api/alpha/arse/answer — answer ArSE question (walkie-talkie)
     GET  /api/alpha/arse/unanswered — list unanswered ArSE questions
     POST /api/alpha/todo — lightweight todo management (add/list/done)
     POST /api/alpha/portfolio/step — run one AIF portfolio step
     POST /api/alpha/portfolio/heartbeat — weekly heartbeat with bid/clear
     GET  /api/alpha/portfolio/state — current portfolio belief state
     GET  /api/alpha/invariants — run invariant checks, return domain reports
     GET  /health    — liveness check with agent/session counts

   Pattern references:
   - realtime/verify-after-start (L4, L7): start-server! probes port after
     start to confirm it is actually listening. Async startup can hide binding
     failures (port in use, permission denied).
   - realtime/request-param-resilience (L1, L3): delegates param extraction
     to protocol/extract-params for consistency across HTTP and WS."
  (:require [futon1b-harness :as harness]
            [futon3c.evidence.origin :as origin]
            [futon3c.transport.protocol :as proto]
            [futon3c.runtime.provenance :as provenance]
            [futon3c.apm.conductor-binding :as conductor-binding]
            [futon3c.apm.conductor-open :as conductor-open]
            [futon3c.apm.conductor-surface :as conductor-surface]
            [futon3c.apm.campaign-machine :as campaign-machine]
            [futon3c.apm.campaign-trace :as campaign-trace]
            [futon3c.apm.role-memory-search :as role-memory-search]
            [futon3c.apm.typed-role-submission :as role-submission]
            [futon3c.transport.encyclopedia :as enc]
            [futon3c.evidence.boundary :as boundary]
            [futon3c.evidence.store :as estore]
            [futon3c.evidence.futon1b-backend :as futon1b-backend]
            [futon3c.test-registry.local-port :as registry-local-port]
            [futon3c.test-registry.local-store :as registry-store]
            [futon3c.test-registry.sqlite-backend :as registry-sqlite]
            [futon.pattern-index :as pattern-index]
            [futon3c.agency.registry :as reg]
            [futon3c.agency.bg-process :as bg-process]
            [futon3c.agency.agent-context :as agent-context]
            [futon3c.agency.artifact-activation :as artifact-activation]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.agency.turn-notice :as turn-notice]
            [futon3c.xiang.turn-service :as xiang-turns]
            [futon3c.diagramprover.skeleton.ledger :as diagram-ledger]
            [futon3c.xiang.frames-cache :as frames-cache]
            [futon3c.xiang.futon-view]
            [futon3c.xiang.ma-observer]
            [futon3c.agency.refusal-reset]
            [futon3c.xiang.ma-reading-live]
            [futon3c.xiang.frames-stream :as frames-stream]
            [futon3c.xiang.turn-store :as xiang-store]
            [futon3c.xiang.turn-record :as xiang-record]
            [futon3c.xiang.turn-acts :as xiang-acts]
            [futon3c.xiang.scope-rules :as xiang-scopes]
            [futon3c.agency.act-harness :as act-harness]
            [futon3c.agency.act-stamp :as act-stamp]
            [futon3c.agency.pattern-card-provider :as pattern-card-provider]
            [futon3c.agency.pattern-card-record :as pattern-card-record]
            [futon3c.agency.pattern-card-record-cli :as pattern-card-cli]
            [futon3c.arxana.pattern-feedback :as pattern-feedback]
            [futon3c.arxana.pattern-performance :as pattern-performance]
            [futon3c.arxana.pattern-rejection-cases :as pattern-rejection-cases]
            [futon3c.agency.attestation-record :as attestation-record]
            [futon3c.agency.offer-provider :as offer-provider]
            [futon3c.agency.offer-record-cli :as offer-cli]
            [futon3c.agency.offer-record :as offer-record]
            [futon3c.agency.agreement-record :as agreement-record]
            [futon3c.agency.agreement-record-cli :as agreement-cli]
            [futon3c.agency.disclosure-record :as disclosure-record]
            [futon3c.agency.disclosure-record-cli :as disclosure-cli]
            [futon3c.agency.disclosure-audit :as disclosure-audit]
            [futon3c.agency.blocker-escalation-record :as blocker-record]
            [futon3c.agency.blocker-escalation-record-cli :as blocker-cli]
            [futon3c.agency.obligations :as obligations]
            [futon3c.agency.obligations-reader :as obligations-reader]
            [futon3c.agency.operator-turn-source :as operator-turn-source]
            [futon3c.agency.negation-interpretation :as negation-interpretation]
            [futon3c.agency.answer-population :as answer-population]
            [futon3c.agency.expensive-grant :as expensive-grant]
            [futon3c.agency.grant-record :as grant-record]
            [futon3c.agency.rule-record :as rule-record-store]
            [futon3c.agency.atomic-file :as agency-atomic-file]
            [futon3c.agency.roles :as roles]
            [futon3c.agency.warrant :as warrant]
            [futon3c.agency.dog-provider :as dog-provider]
            [futon3c.agency.inbox :as agency-inbox]
            [futon3c.agency.work-orders :as work-orders]
            [futon3c.agency.work-order-check :as work-order-check]
            [futon3c.agency.invoke-ingress-controller :as invoke-ingress]
            [futon3c.agency.agent-pouch :as agent-pouch]
            [futon3c.agency.frame-seats :as frame-seats]
            [futon3c.agency.federation :as federation]
            [futon3c.agency.mesh-qa :as mesh-qa]
            [futon3c.agency.invariants :as agency-invariants]
            [futon3c.agency.turn-queue :as turn-queue]
            [futon3c.agency.bell-router :as bell-router]
            [futon3c.agency.clock-decision :as clock-decision]
            [futon3c.agency.clock-store :as clock-store]
            [futon3c.agency.hazel-room-binding :as hazel-room-binding]
            [futon3c.agency.parked-on :as parked-on]
            [futon3c.agency.promise-record :as promise-record]
            [futon3c.agency.promise-history :as promise-history]
            [futon3c.agency.promise-log :as promise-log]
            [futon3c.agency.followup-queue :as followup-queue]
            [futon3c.inbox-zero.followup-validity :as followup-validity]
            [futon3c.dev.config :as dev-config]
            [futon3c.social.mode :as mode]
            [futon3c.social.dispatch :as dispatch]
            [futon3c.social.presence :as presence]
            [futon3c.social.persist :as persist]
            [futon3c.social.coordination-ledger :as coordination-ledger]
            [futon3c.mission-control.service :as mcs]
            [futon3c.peripheral.mission-control-backend :as mcb]
            [futon3c.portfolio.core :as portfolio]
            [futon3c.cascade.live-r1 :as live-r1]
            [futon3c.agents.zai-api :as zai-api]
            [futon3c.agents.kimi-api :as kimi-api]
            [futon3c.agents.openai-api :as openai-api]
            [futon3c.agents.claude-platform :as claude-platform]
            [futon3c.aif.live-recommendation :as live-recommendation]
            [futon3c.reflection.core :as reflection]
            [futon3c.enrichment.query :as enrich]
            [futon3c.transport.peripheral-events :as peripheral-events]
            [futon3c.transport.ws.invoke :as ws-invoke]
            [futon3c.circus.routes :as circus-routes]
            [futon3c.circus.navigability :as circus-navigability]
            [futon3c.blackboard :as bb]
            [futon3c.mfuton-mode :as mfuton-mode]
            [futon3c.wm.run4-attempt-admission :as run4-admission]
            [futon3c.wm.run4-series-service :as run4-series-service]
            [futon3c.wm.run4-trusted-entry :as run4-entry]
            [futon3c.wm.ordinary-click-budget :as ordinary-budget]
            [meme.schema :as meme-schema]
            [meme.core :as meme-core]
            [meme.arrow :as meme-arrow]
            [next.jdbc :as meme-jdbc]
            [next.jdbc.result-set :as meme-rs]
            [futon3c.cyder :as cyder]
            [cheshire.core :as json]
            [cheshire.generate :as json-gen]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.set :as cset]
            [clojure.string :as str]
            [futon3c.xiang.daxiang :as daxiang]
            [org.httpkit.server :as hk])
  (:import [java.time Instant]
           [java.io BufferedWriter FileOutputStream OutputStreamWriter PushbackReader]
           [java.net Socket InetSocketAddress]
           [java.nio.channels AsynchronousCloseException ClosedChannelException ClosedSelectorException FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files Path StandardCopyOption StandardOpenOption]
           [java.util UUID]
           [java.util.concurrent Executors ExecutorService RejectedExecutionException ScheduledThreadPoolExecutor TimeUnit]
           [org.httpkit.logger ContextLogger]))

;; =============================================================================
;; JSON encoders for java.time types (Cheshire doesn't handle them natively)
;; =============================================================================

(json-gen/add-encoder Instant
  (fn [val jg]
    (.writeString jg (str val))))

;; =============================================================================
;; Invoke thread pool — keeps long-running agent invocations off http-kit threads
;; =============================================================================

(def ^:private invoke-lane-count
  ;; Shared invoke-executor lanes. Bumped 4 -> 8 (2026-06-12) now that drainer-v2
  ;; keeps bells off these lanes; 8 lets a Codex swarm run parallel to Claude WIP.
  ;; Override with FUTON3C_INVOKE_LANES. Takes effect on JVM restart (defonce pool).
  (or (try (some-> (or (System/getProperty "FUTON3C_INVOKE_LANES")
                       (System/getenv "FUTON3C_INVOKE_LANES"))
                   str/trim not-empty Long/parseLong)
           (catch Exception _ nil))
      8))

(defonce ^ExecutorService invoke-executor
  (Executors/newFixedThreadPool
   invoke-lane-count
   (let [ctr (atom 0)]
     (reify java.util.concurrent.ThreadFactory
       (newThread [_ r]
         (doto (Thread. r (str "invoke-worker-" (swap! ctr inc)))
           (.setDaemon true)))))))

;; =============================================================================
;; Internal helpers
;; =============================================================================

(defn- read-body
  "Read request body as a string. Handles both InputStream and String."
  [request]
  (when-let [body (:body request)]
    (if (string? body) body (slurp body))))

(defn- json-response
  "Build a Ring response with JSON content-type.
   If serialization fails, returns a 500 with the error message
   rather than letting the exception propagate and wedge the server."
  [status body]
  {:status status
   :headers {"Content-Type" "application/json"
             "Access-Control-Allow-Origin" "*"}
   :body (if (string? body)
           body
           (try
             (json/generate-string body)
             (catch Exception e
               (json/generate-string
                {:ok false
                 :error "json-serialization-failed"
                 :message (.getMessage e)}))))})

(defn- error?
  "True if result is a SocialError (has :error/code key)."
  [result]
  (and (map? result) (contains? result :error/code)))

(defn- error-response
  "Convert a SocialError into a Ring response with mapped HTTP status."
  [social-error]
  (let [{:keys [status body]} (proto/render-error social-error)]
    {:status status
     :headers {"Content-Type" "application/json"}
     :body body}))

(defn- parse-query-params
  "Parse request query string into map of string -> string."
  [request]
  (let [query (:query-string request)]
    (if (or (nil? query) (str/blank? query))
      {}
      (->> (str/split query #"&")
           (remove str/blank?)
           (map (fn [pair]
                  (let [[k v] (str/split pair #"=" 2)]
                    [(enc/decode-uri-component k)
                     (enc/decode-uri-component (or v ""))])))
           (into {})))))

(defn- encyclopedia-opts
  "Resolve encyclopedia config options for handlers."
  [config]
  {:corpus-root (or (get-in config [:encyclopedia :corpus-root])
                    (System/getenv "FUTON3C_PLANETMATH_ROOT"))})

(defn- parse-int
  "Parse integer string to int; return nil when invalid."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (try
      (int (Long/parseLong s))
      (catch Exception _ nil))))

(defn- coerce-epoch-ms
  "Coerce a JSON integer or decimal integer string to a non-negative long.
   Returns {:ok true :value nil} when absent, or {:ok false} when invalid."
  [v]
  (cond
    (nil? v) {:ok true :value nil}
    (integer? v) (if (and (<= 0 v) (<= v Long/MAX_VALUE))
                   {:ok true :value (long v)}
                   {:ok false})
    (string? v) (let [s (str/trim v)]
                  (if (re-matches #"[0-9]+" s)
                    (try
                      {:ok true :value (Long/parseLong s)}
                      (catch NumberFormatException _ {:ok false}))
                    {:ok false}))
    :else {:ok false}))

(defn- parse-bool
  "Parse boolean query values.
   Accepts true/false, 1/0, yes/no."
  [s]
  (when (string? s)
    (let [v (str/lower-case (str/trim s))]
      (cond
        (#{"true" "1" "yes"} v) true
        (#{"false" "0" "no"} v) false
        :else nil))))

(defonce ^:private !invoke-jobs-ledger (atom nil))
(defonce ^:private invoke-jobs-writer-lock (Object.))
(defonce ^:private invoke-lifecycle-order-lock (Object.))

(defonce ^:private !invoke-ingress-controller-config
  ;; Loading this namespace preserves the existing serving behaviour. Only
  ;; explicit reviewed service configuration activates creation accounting.
  (atom {:status :inactive}))

(defn configure-invoke-ingress-controller!
  "Install the service-owned controller at the common invoke creator.

  This activates creation accounting only. Execution, final delivery,
  deferred-resume recovery, and startup reconciliation remain separate, so
  this function never reports drain or restart readiness."
  [{:keys [schema controller] :as config}]
  (when-not (= #{:schema :controller} (set (keys config)))
    (throw (ex-info "invoke ingress configuration is incomplete"
                    {:refusal :ingress/http-config-invalid})))
  (when-not (= :agency/invoke-ingress-http-v1 schema)
    (throw (ex-info "invoke ingress configuration schema is invalid"
                    {:refusal :ingress/http-config-invalid :schema schema})))
  (when-not (and (map? controller)
                 (:deferred-store controller)
                 (not (:test-only? controller))
                 (instance? clojure.lang.IAtom (:state controller))
                 (instance? clojure.lang.IAtom (:released? controller))
                 (false? @(:released? controller)))
    (throw (ex-info "service invoke ingress controller is not durable"
                    {:refusal :ingress/http-controller-invalid})))
  (let [installed {:status :active
                   :controller controller
                   :restart-authorized? false
                   :lifecycle-wiring :creation-only}]
    (locking !invoke-ingress-controller-config
      (when-not (= {:status :inactive} @!invoke-ingress-controller-config)
        (throw (ex-info "invoke ingress controller is already configured"
                        {:refusal :ingress/http-controller-already-configured})))
      (reset! !invoke-ingress-controller-config installed)
      installed)))

(defn- configured-invoke-ingress-controller []
  (let [config @!invoke-ingress-controller-config]
    (case (:status config)
      :inactive nil
      :active (let [controller (:controller config)]
                (when-not (and (= #{:status :controller :restart-authorized?
                                    :lifecycle-wiring}
                                   (set (keys config)))
                               (map? controller)
                               (false? (:restart-authorized? config))
                               (= :creation-only (:lifecycle-wiring config)))
                  (throw (ex-info "partial invoke ingress configuration"
                                  {:refusal :ingress/http-config-partial})))
                controller)
      (throw (ex-info "unknown invoke ingress configuration state"
                      {:refusal :ingress/http-config-partial
                       :status (:status config)})))))

(def ^:dynamic *invoke-jobs-persist-stage-hook*
  "Test/fault-injection seam called at durable commit boundaries. Production
   leaves this nil. Stages are :temp-forced (before rename) and :renamed
   (after the authoritative replacement, before directory force)."
  nil)
(defonce ^:private !active-invoke-job-index
  ;; Derived, process-local projection. The durable ledger remains the sole
  ;; authority; this index is rebuilt from it on load and is never persisted.
  (atom nil))

(def ^:private active-invoke-job-states
  "The producer's OWN state vocabulary, declared once. Every predicate below
   is defined over these sets rather than over its own literal, because the
   two that were not could not agree: terminal-invoke-state? allow-listed the
   finished states while invoke-job-terminal-state? deny-listed the open ones,
   and the deny-list omitted \"activating\" -- a state this ledger really does
   persist. A job mid-activation therefore read as terminal to the whistle
   stream, which answers {:type done :ok false} and hangs up."
  #{"held" "queued" "activating" "running" "overrun" "delivered"})

(def ^:private finished-invoke-job-states
  "The job's own work has ended. Delivery may still be outstanding.

   Must cover everything finalize-invoke-job! can write, because the invoke
   skip-guard refuses to re-run a job only when this says it finished.
   \"deduped\" was missing: 13 jobs carry it in the live ledger, and the guard
   would have re-run any of them the queue reached."
  #{"done" "succeeded" "failed" "error" "timeout" "cancelled" "deduped"})

(def finalizer-written-states
  "The terminal states finalize-invoke-job! is actually called with: the four
   literal call sites (timeout, failed, deduped, cancelled) plus everything
   classify-terminal can return (done, cancelled, timeout, failed). Pinned
   here so the fence can check the vocabulary against what the producer
   WRITES rather than against what it declares. Public for the same reason
   known-invoke-job-states is: it is half of a contract another namespace's
   test checks."
  #{"done" "failed" "cancelled" "timeout" "deduped"})

(def ^:private settling-invoke-job-states
  "Finished, but the result has not reached its caller yet. Presented by the
   public view, never persisted (see the delivering rewrite in public-job)."
  #{"delivering"})

(def known-invoke-job-states
  "Public deliberately: this is the producer half of the vocabulary contract
   that futon3c.apm.job-state must cover, and the conformance test compares
   the two directly rather than reaching around a private var."
  (into #{} (concat active-invoke-job-states
                    finished-invoke-job-states
                    settling-invoke-job-states)))

(defn- active-invoke-job?
  [job]
  (and (some-> (:agent-id job) str str/trim not-empty)
       (contains? active-invoke-job-states (some-> (:state job) str))))

(defn- rebuild-active-invoke-job-index!
  [ledger]
  (let [index {:ledger ledger
               :job-ids (into #{}
                              (keep (fn [[job-id job]]
                                      (when (active-invoke-job? job) job-id)))
                              (:jobs ledger))}]
    (reset! !active-invoke-job-index index)
    index))

(defn- active-invoke-jobs
  [ledger]
  (let [cached @!active-invoke-job-index
        index (if (identical? ledger (:ledger cached))
                cached
                (rebuild-active-invoke-job-index! ledger))]
    (keep #(get-in ledger [:jobs %]) (:job-ids index))))

(declare invoke-execution-evidence)
(declare record-invoke-job-delivery!)

(defn- resolve-delivery-recorder
  "Best-effort resolver for futon3c.dev/record-invoke-delivery!.
   Returns nil when dev ns is not loaded."
  []
  (try
    (when-let [dev-ns (find-ns 'futon3c.dev)]
      (ns-resolve dev-ns 'record-invoke-delivery!))
    (catch Throwable _ nil)))

(def ^:dynamic *resolve-delivery-recorder*
  "Indirection for delivery-recorder lookup (test seam)."
  resolve-delivery-recorder)

;; Forward refs: reset-invoke-jobs! must also clear the coalesced-flush state
;; (defined near persist-invoke-jobs-ledger!) so a reloaded/leaked flusher
;; thread cannot write a stale dirty ledger after a test rebinds the store.
(declare ^:private !invoke-ledger-flush-state invoke-ledger-flush-gate)

(defonce ^:private !note-commit-epoch (atom 0))

(defn reset-invoke-jobs!
  "Test/dev helper: clear in-memory invoke-job ledger so next access reloads from disk."
  []
  (locking invoke-jobs-writer-lock
    (locking invoke-ledger-flush-gate
      (reset! !invoke-ledger-flush-state {:gen 0 :dirty? false :prompt? false :error nil}))
    (reset! !invoke-jobs-ledger nil)
    (reset! !active-invoke-job-index nil)
    ;; A snapshot waiting on the old store must never land in the new one.
    (swap! !note-commit-epoch inc)
    nil))

(defonce ^:private !test-run-store-dir
  (delay (str (Files/createTempDirectory "futon3c-test-run-"
                                         (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- test-run-store-path
  "Under the test runner (-Dfuton3c.test-run=true, set by the :test aliases) a
   store path left at its default resolves to a per-JVM temp dir, so a suite
   that forgets to rebind it cannot write over the live Agency's state
   (2026-10-12: a test JVM overwrote the live invoke-ledger snapshot)."
  [file-name]
  (when (= "true" (System/getProperty "futon3c.test-run"))
    (str @!test-run-store-dir "/" file-name)))

(defn- invoke-jobs-store-path
  []
  ;; Under the test runner the per-JVM temp path wins over the env var: Codex
  ;; seats inherit the live Agency's environment, so an inherited path is the
  ;; live store (2026-11-18: test runs from codex-12 wrote over the live turn
  ;; queue via FUTON3C_DURABLE_QUEUE_PATH).
  (or (test-run-store-path "invoke-jobs.edn")
      (System/getenv "FUTON3C_INVOKE_JOBS_FILE")
      "/tmp/futon3c-invoke-jobs.edn"))

(defn- default-invoke-jobs-ledger
  []
  {:version 1
   :next-seq 0
   :job-order []
   :trace->job {}
   :jobs {}})

(declare terminal-invoke-state?)
(declare maybe-record-bell-turn! maybe-close-bell-turn! xiang-bell-service)

(defn- invoke-reply-absence [result]
  (let [error (:error result)
        code (some-> (if (map? error) (:error/code error) error) str str/lower-case)
        message (some-> (if (map? error) (:error/message error) error) str str/lower-case)
        reason (if (or (str/includes? (or code "") "interrupt")
                       (str/includes? (or message "") "interrupt"))
                 "interrupted" "error")
        evidence-id (or (:evidence_id result) (:evidence-id result)
                        (when (map? error)
                          (or (:evidence_id error) (:evidence-id error))))]
    {:reason reason :evidence-id evidence-id}))

(defn- record-invoke-reply-absence! [turn-record-id result]
  (when (and turn-record-id (not (:ok result)))
    (try
      (when-let [svc (xiang-bell-service)]
        (let [{:keys [reason evidence-id]} (invoke-reply-absence result)]
          (xiang-turns/attach-reply-absence! svc turn-record-id reason evidence-id)))
      (catch Throwable t
        (println (str "[xiang-turns] reply absence failed for " turn-record-id ": "
                      (.getMessage t)))))))

(def ^:private invoke-terminal-detail-retention-ms
  "Keep terminal job transcripts for one day; thereafter retain a small
   identity/state tombstone. Non-terminal jobs and jobs named by a live parked
   continuation are never compacted."
  (* 24 60 60 1000))

(def ^:private invoke-terminal-tombstone-retention-ms
  "Drop unreferenced terminal jobs after seven days. Active jobs and terminal
   jobs named by a live parked continuation are retained without an age limit."
  (* 7 24 60 60 1000))

(def ^:dynamic *invoke-ledger-now*
  "Clock seam for deterministic retention tests."
  #(Instant/now))

(defn- parked-invoke-job-ids
  []
  (-> (parked-on/snapshot) :index keys set))

(defn- expired-terminal-job?
  ([job now]
   (expired-terminal-job? job now invoke-terminal-detail-retention-ms))
  ([job now retention-ms]
   (and (terminal-invoke-state? (:state job))
        (when-let [finished-at (:finished-at job)]
          (try
            (not (.isAfter (Instant/parse (str finished-at))
                           (.minusMillis now retention-ms)))
            (catch Throwable _ false))))))

(defn- compact-terminal-job
  [job]
  (let [event-edge (fn [event]
                     (some-> event
                             (select-keys [:seq :type :at :code :message :failure-kind])
                             (update :message #(when % (subs (str %) 0 (min 220 (count (str %))))))))
        events (:events job)]
    (-> (select-keys job [:job-id :agent-id :caller :surface :harness :request-digest
                          :request-commission
                          :bellback-of :mode :state :created-at :started-at :finished-at
                          :terminal-code :terminal-message :failure-kind :session-id :trace-id
                          :result-summary :artifact-ref :execution :invocation/model
                          :delivery :event-seq :auto-bellback :note? :note-recipient :note-delivery])
        (update :terminal-message #(when % (subs (str %) 0 (min 220 (count (str %))))))
        (assoc :events (->> [(first events) (last events)]
                            (keep event-edge)
                            distinct
                            vec)
               :events-trimmed :d13/rolling-expiry))))

(defn- request-commission-archive-record
  [job archived-at]
  (when-let [commission (:request-commission job)]
    (let [record {:schema :agency/invoke-request-commission-archive-v1
                  :job-id (:job-id job)
                  :request-digest (:request-digest job)
                  :commission commission
                  :job-join (select-keys
                             job [:agent-id :caller :surface :artifact-ref :bellback-of :result
                                  :trace-id :created-at :started-at :finished-at
                                  :state :terminal-code :failure-kind :execution :delivery
                                  :invocation/model])
                  :archived-at (str archived-at)}]
      (assoc record :archive-digest
             (campaign-machine/ledger-digest [record])))))

(defn- invoke-commission-archive-dir []
  (or (System/getenv "FUTON3C_INVOKE_COMMISSION_ARCHIVE_DIR")
      (str (invoke-jobs-store-path) ".commissions")))

(defn- commission-archive-path [job-id]
  (let [file-id (campaign-machine/ledger-digest [(str job-id)])]
    (Path/of (invoke-commission-archive-dir)
             (into-array String [(str file-id ".edn")]))))

(defn- validate-commission-archive!
  [job-id record]
  (let [job-id (str job-id)
        archive-digest (:archive-digest record)
        observed-archive (campaign-machine/ledger-digest
                          [(dissoc record :archive-digest)])
        observed-request (when (map? (:commission record))
                           (campaign-machine/ledger-digest
                            [(:commission record)]))]
    (when-not (and (= :agency/invoke-request-commission-archive-v1
                      (:schema record))
                   (= job-id (str (:job-id record)))
                   (map? (:commission record))
                   (map? (:job-join record)))
      (throw (ex-info "invoke commission archive is malformed"
                      {:refusal :request-commission-archive-malformed
                       :job-id job-id})))
    (when-not (= archive-digest observed-archive)
      (throw (ex-info "invoke commission archive digest mismatch"
                      {:refusal :request-commission-archive-tampered
                       :job-id job-id :expected archive-digest
                       :observed observed-archive})))
    (when-not (= (:request-digest record) observed-request)
      (throw (ex-info "archived request commission digest mismatch"
                      {:refusal :request-commission-digest-mismatch
                       :job-id job-id :expected (:request-digest record)
                       :observed observed-request})))
    record))

(defn- read-commission-archive [job-id]
  (let [path (commission-archive-path job-id)]
    (when (Files/exists path (make-array java.nio.file.LinkOption 0))
      (with-open [reader (PushbackReader. (io/reader (.toFile path)))]
        (let [eof (Object.)
              record (edn/read {:eof eof} reader)
              trailing (edn/read {:eof eof} reader)]
          (when (or (identical? record eof) (not (identical? trailing eof)))
            (throw (ex-info "invoke commission archive is malformed"
                            {:refusal :request-commission-archive-malformed
                             :job-id (str job-id) :path (str path)})))
          (validate-commission-archive! job-id record))))))

(defn- force-directory! [path]
  (with-open [directory (FileChannel/open
                         path
                         (into-array StandardOpenOption
                                     [StandardOpenOption/READ]))]
    (.force directory true)))

(defn- force-commission-archive-directories!
  "Durability barrier for both the archive-file rename and creation of its
  containing directory. It is deliberately repeated on idempotent retry."
  [archive-dir]
  (force-directory! archive-dir)
  (when-let [container (.getParent archive-dir)]
    (force-directory! container)))

(def ^:dynamic *force-commission-archive-directories!*
  force-commission-archive-directories!)

(defn- persist-commission-archive!
  "Create one immutable, keyed archive record. Identical retry is a no-op;
  conflicting content refuses. The file and containing directory are forced
  before hot-ledger deletion may proceed."
  [record]
  (let [job-id (str (:job-id record))
        target (.toAbsolutePath (commission-archive-path job-id))
        parent (.getParent target)]
    (Files/createDirectories parent
                             (make-array java.nio.file.attribute.FileAttribute 0))
    (if-let [existing (read-commission-archive job-id)]
      (if (= (dissoc existing :archived-at :archive-digest)
             (dissoc record :archived-at :archive-digest))
        (do (*force-commission-archive-directories!* parent)
            existing)
        (throw (ex-info "invoke commission archive conflict"
                        {:refusal :request-commission-archive-conflict
                         :job-id job-id :path (str target)})))
      (let [tmp (Files/createTempFile parent ".commission-" ".tmp"
                                      (make-array java.nio.file.attribute.FileAttribute 0))]
        (try
          (with-open [stream (FileOutputStream. (.toFile tmp))
                      writer (BufferedWriter.
                              (OutputStreamWriter. stream StandardCharsets/UTF_8))]
            (binding [*out* writer] (pr record))
            (.flush writer)
            (.sync (.getFD stream)))
          (Files/move tmp target
                      (into-array StandardCopyOption
                                  [StandardCopyOption/ATOMIC_MOVE]))
          (*force-commission-archive-directories!* parent)
          record
          (finally (Files/deleteIfExists tmp)))))))

(def ^:dynamic *persist-commission-archive!* persist-commission-archive!)

(defn- archive-expired-jobs!
  [dropped now]
  (doseq [[_ job] (sort-by key dropped)]
    (when-let [record (request-commission-archive-record job now)]
      (*persist-commission-archive!* record))))

(defn- compact-invoke-jobs-ledger
  "Bound terminal-job retention in two stages: compact transcript payload
   after 24h, then drop the unreferenced tombstone after seven days. Active
   jobs and park dependencies survive both horizons. :job-order and
   :trace->job are pruned with :jobs so neither contains dangling job ids."
  [ledger]
  (let [now (*invoke-ledger-now*)
        protected (parked-invoke-job-ids)
        drop? (fn [[job-id job]]
                (and (not (contains? protected job-id))
                     (expired-terminal-job?
                      job now invoke-terminal-tombstone-retention-ms)))
        retained-jobs* (into {} (remove drop?) (:jobs ledger))
        ;; A persisted ledger with no jobs is rejected as probable truncation.
        ;; Preserve the newest tombstone only when expiry would otherwise make
        ;; a previously populated ledger indistinguishable from corruption.
        sentinel-id (when (and (empty? retained-jobs*) (seq (:jobs ledger)))
                      (or (some #(when (contains? (:jobs ledger) %) %)
                                (reverse (:job-order ledger)))
                          (first (keys (:jobs ledger)))))
        retained-jobs (cond-> retained-jobs*
                        sentinel-id (assoc sentinel-id (get-in ledger [:jobs sentinel-id])))
        retained-ids (set (keys retained-jobs))
        dropped-jobs (apply dissoc (:jobs ledger) retained-ids)]
    ;; Archive durability precedes removal. Any failure throws before this
    ;; compacted value can replace or persist over the hot ledger.
    (archive-expired-jobs! dropped-jobs now)
    (-> ledger
        (assoc :jobs
               (into {}
                     (map (fn [[job-id job]]
                            [job-id (if (and (not (contains? protected job-id))
                                             (expired-terminal-job? job now))
                                      (compact-terminal-job job)
                                      job)]))
                     retained-jobs))
        (update :job-order #(into [] (filter retained-ids) %))
        (update :trace->job
                #(into {} (filter (fn [[_ job-id]] (contains? retained-ids job-id))) %)))))

(defn- persist-invoke-jobs-ledger!
  [ledger]
  (locking invoke-jobs-writer-lock
    (let [target (-> (Path/of (invoke-jobs-store-path) (make-array String 0))
                     .toAbsolutePath)
          parent (.getParent target)
          _ (Files/createDirectories parent (make-array java.nio.file.attribute.FileAttribute 0))
          tmp (Files/createTempFile parent ".invoke-jobs-" ".tmp"
                                    (make-array java.nio.file.attribute.FileAttribute 0))
          renamed? (volatile! false)]
      (try
        ;; D15: FileChannel.write of a heap ByteBuffer borrows a per-thread
        ;; cached direct buffer. Legacy live threads exhausted that pool even
        ;; after D13 capped each new cache at 1MB. This payload path stays on
        ;; the heap; FileDescriptor.sync preserves the pre-rename durability
        ;; boundary formerly supplied by FileChannel.force.
        (with-open [stream (FileOutputStream. (.toFile tmp))
                    writer (BufferedWriter.
                            (OutputStreamWriter. stream StandardCharsets/UTF_8))]
          (binding [*out* writer]
            (pr ledger))
          (.flush writer)
          (.sync (.getFD stream)))
        (when *invoke-jobs-persist-stage-hook*
          (*invoke-jobs-persist-stage-hook* :temp-forced
                                            {:target target :temp tmp}))
        (Files/move tmp target
                    (into-array StandardCopyOption
                                [StandardCopyOption/ATOMIC_MOVE
                                 StandardCopyOption/REPLACE_EXISTING]))
        (vreset! renamed? true)
        (when *invoke-jobs-persist-stage-hook*
          (*invoke-jobs-persist-stage-hook* :renamed
                                            {:target target :temp tmp}))
        ;; Persist the directory entry as well as the file contents. Without
        ;; this force, a power loss may forget the rename after acknowledgement.
        (with-open [directory (FileChannel/open
                               parent
                               (into-array StandardOpenOption
                                           [StandardOpenOption/READ]))]
          (.force directory true))
        ledger
        (catch Throwable t
          (throw (ex-info (if @renamed?
                            "invoke-jobs ledger committed but durability confirmation failed"
                            "invoke-jobs ledger persistence failed")
                          {:path (str target)
                           :temporary-path (str tmp)
                           :committed? @renamed?
                           :durability (if @renamed? :unconfirmed :not-committed)}
                          t)))
        (finally
          (Files/deleteIfExists tmp))))))

(defonce ^:private !invoke-ledger-journal-state
  ;; Store-path -> the value and journal coordinates made durable by this JVM.
  ;; Keying by path keeps tests which rebind invoke-jobs-store-path isolated.
  (atom {}))

(defn- invoke-jobs-journal-path []
  (str (invoke-jobs-store-path) ".journal"))

(defn- file-stamp
  "Identity of the file at PATH as [file-key size mtime-ms], or nil when absent.
   A journal writer records the stamp of the snapshot it wrote; a different
   stamp before an append means another process replaced the snapshot."
  [path]
  (try
    (let [attrs (Files/readAttributes (Path/of (str path) (make-array String 0))
                                      java.nio.file.attribute.BasicFileAttributes
                                      (make-array java.nio.file.LinkOption 0))]
      [(str (.fileKey attrs)) (.size attrs) (.toMillis (.lastModifiedTime attrs))])
    (catch Throwable _ nil)))

(defn- force-parent-directory!
  [^Path parent]
  (with-open [directory (FileChannel/open
                         parent
                         (into-array StandardOpenOption
                                     [StandardOpenOption/READ]))]
    (.force directory true)))

(defn- write-journal-line!
  "Append one EDN record using heap streams, then force it durable."
  [record]
  (let [journal (-> (Path/of (invoke-jobs-journal-path) (make-array String 0))
                    .toAbsolutePath)
        parent (.getParent journal)]
    (Files/createDirectories parent
                             (make-array java.nio.file.attribute.FileAttribute 0))
    (with-open [stream (FileOutputStream. (.toFile journal) true)
                writer (BufferedWriter.
                        (OutputStreamWriter. stream StandardCharsets/UTF_8))]
      (binding [*out* writer]
        (pr record)
        (newline))
      (.flush writer)
      (.sync (.getFD stream)))
    record))

(defn- replace-journal!
  "Install a forced one-line journal for SNAPSHOT-ID by atomic rename."
  [snapshot-id]
  (let [target (-> (Path/of (invoke-jobs-journal-path) (make-array String 0))
                   .toAbsolutePath)
        parent (.getParent target)
        tmp (Files/createTempFile parent ".invoke-jobs-journal-" ".tmp"
                                  (make-array java.nio.file.attribute.FileAttribute 0))
        header {:j/seq 0 :j/at (str (Instant/now)) :j/base snapshot-id}]
    (try
      (with-open [stream (FileOutputStream. (.toFile tmp))
                  writer (BufferedWriter.
                          (OutputStreamWriter. stream StandardCharsets/UTF_8))]
        (binding [*out* writer]
          (pr header)
          (newline))
        (.flush writer)
        (.sync (.getFD stream)))
      (when *invoke-jobs-persist-stage-hook*
        (*invoke-jobs-persist-stage-hook* :journal-temp-forced
                                          {:target target :temp tmp}))
      (Files/move tmp target
                  (into-array StandardCopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      (when *invoke-jobs-persist-stage-hook*
        (*invoke-jobs-persist-stage-hook* :journal-renamed
                                          {:target target :temp tmp}))
      (force-parent-directory! parent)
      (finally
        (Files/deleteIfExists tmp)))))

(defn- persist-invoke-jobs-snapshot!
  "Persist LEDGER with a fresh journal identity, then rotate its journal.

  The snapshot rename happens first. A crash before the journal rename leaves
  the old journal beside a snapshot with a different base, so replay ignores
  it; after the journal rename, the new header and snapshot agree."
  [ledger]
  (let [snapshot-id (str (UUID/randomUUID))
        snapshot (assoc ledger :journal/snapshot-id snapshot-id)]
    (persist-invoke-jobs-ledger! snapshot)
    (let [state {:ledger ledger
                 :snapshot-id snapshot-id
                 :snapshot-size (.length (io/file (invoke-jobs-store-path)))
                 :snapshot-stamp (file-stamp (invoke-jobs-store-path))
                 :journal-seq 0}]
      (try
        (replace-journal! snapshot-id)
        state
        (catch Throwable t
          ;; The snapshot is already authoritative. Retain its coordinates so
          ;; a retry in this JVM appends against the new base rather than the
          ;; now-obsolete pre-rotation base.
          (throw (ex-info "invoke-jobs snapshot committed; journal rotation failed"
                          {:committed? true :snapshot-state state}
                          t)))))))

(defn- changed-job-upserts
  [before after]
  (into {}
        (keep (fn [[job-id job]]
                (let [old (get before job-id ::absent)]
                  (when (or (= ::absent old)
                            (and (not (identical? old job))
                                 (not= old job)))
                    [job-id job]))))
        after))

(defn- invoke-ledger-delta
  [durable ledger snapshot-id journal-seq]
  (let [before-jobs (:jobs durable)
        after-jobs (:jobs ledger)
        before-order (:job-order durable)
        after-order (:job-order ledger)
        before-trace (:trace->job durable)
        after-trace (:trace->job ledger)
        dropped (into [] (remove #(contains? after-jobs %)) (keys before-jobs))
        order-drop (into [] (remove (set after-order)) before-order)
        retained-order (into [] (remove (set order-drop)) before-order)
        order-append (if (and (<= (count retained-order) (count after-order))
                              (= retained-order
                                 (subvec after-order 0 (count retained-order))))
                       (subvec after-order (count retained-order))
                       (throw (ex-info "invoke-jobs job-order changed non-append-only"
                                       {:before before-order :after after-order})))
        trace-drop (into [] (remove #(contains? after-trace %)) (keys before-trace))
        trace-put (into {}
                        (keep (fn [[trace-id job-id]]
                                (when (not= job-id (get before-trace trace-id ::absent))
                                  [trace-id job-id])))
                        after-trace)
        upserts (changed-job-upserts before-jobs after-jobs)]
    (cond-> {:j/seq (inc (long journal-seq))
             :j/at (str (Instant/now))
             :j/base snapshot-id}
      (seq upserts) (assoc :upsert upserts)
      (seq dropped) (assoc :drop dropped)
      (not= (:next-seq durable) (:next-seq ledger))
      (assoc :next-seq (:next-seq ledger))
      (seq order-append) (assoc :job-order-append order-append)
      (seq order-drop) (assoc :job-order-drop order-drop)
      (seq trace-put) (assoc :trace->job-put trace-put)
      (seq trace-drop) (assoc :trace->job-drop trace-drop))))

;; A synchronous note commit can overtake a background snapshot captured
;; before the writer lock was acquired. Fence only those older snapshots.
(def ^:dynamic ^:private *flush-note-epoch* nil)

(defn- write-ledger-delta! [ledger]
    (let [store (str (.toAbsolutePath
                      (Path/of (invoke-jobs-store-path) (make-array String 0))))
          state (get @!invoke-ledger-journal-state store)
          journal-file (io/file (invoke-jobs-journal-path))]
      ;; Another process can replace the snapshot (seen 2026-10-12: a test JVM
      ;; on the default path left a 102-byte empty ledger under the live
      ;; journal). Appending against a snapshot that is not ours would make the
      ;; next load fail; take a fresh snapshot instead, as the whole-file
      ;; writer used to heal such a clobber at its next flush.
      (when (and state (not= (:snapshot-stamp state) (file-stamp store)))
        (binding [*out* *err*]
          (println (str "[invoke-ledger] snapshot at " store
                        " was replaced by another writer; re-snapshotting"))))
      (if (or (nil? state)
              (not= (:snapshot-stamp state) (file-stamp store))
              (> (.length journal-file) (long (:snapshot-size state))))
        (try
          (let [new-state (persist-invoke-jobs-snapshot! ledger)]
            (swap! !invoke-ledger-journal-state assoc store new-state)
            ledger)
          (catch clojure.lang.ExceptionInfo e
            (when-let [new-state (:snapshot-state (ex-data e))]
              (swap! !invoke-ledger-journal-state assoc store new-state))
            (throw e)))
        (try
          (let [record (invoke-ledger-delta (:ledger state) ledger
                                            (:snapshot-id state)
                                            (:journal-seq state))]
            (write-journal-line! record)
            (swap! !invoke-ledger-journal-state assoc store
                   (assoc state :ledger ledger :journal-seq (:j/seq record)))
            ledger)
          (catch Throwable t
            ;; A failed append may have left a partial line in the journal.
            ;; Appending after it would fuse the fragment with the next
            ;; record into a corrupt middle line that refuses every later
            ;; load. Forget the journal state so the next write is a fresh
            ;; snapshot, which replaces the journal by atomic rename. The
            ;; same path covers a delta that cannot be expressed (a
            ;; non-append :job-order change).
            (swap! !invoke-ledger-journal-state dissoc store)
            (throw t))))))

(defn- invoke-ledger-write!
  "Make LEDGER durable by snapshotting once, then appending only its delta."
  [ledger]
  (locking invoke-jobs-writer-lock
    (when (or (nil? *flush-note-epoch*) (= *flush-note-epoch* @!note-commit-epoch))
      (write-ledger-delta! ledger))))

;; ---------- coalesced ledger persistence (2026-09-30 invoke-jobs write storm) ----------
;; kimi-5 measured every invoke-job event rewriting and fsyncing the WHOLE
;; ledger (~49 MB at the time) under invoke-jobs-writer-lock — ~6 events per
;; job, ~3 s each — so dispatch and polling waited behind the write. The event
;; path now only marks the ledger dirty; ONE flusher thread persists the
;; LATEST in-memory ledger at most once per *invoke-ledger-flush-interval-ms*
;; (default 1.5 s), and a transition into a terminal job state requests a
;; prompt flush that skips the coalescing wait, so a done/failed job reaches
;; disk within the flush bound. The atomic tmp+fsync+rename write itself is
;; unchanged — only how often it runs. DURABILITY: a hard crash can now lose
;; at most the last interval's worth of ledger events; recover-inflight-jobs
;; already folds a lost non-terminal job back to a terminal failure on
;; restart, so the loss is the same class as a worker death.

(declare invoke-job-terminal-state?)

(def ^:dynamic *invoke-ledger-flush-interval-ms*
  "Coalescing window for background ledger writes. Tests may rebind (root
   bindings are visible to the flusher thread)."
  1500)

(def ^:dynamic *invoke-ledger-write!*
  "Seam for tests: the durable write the flusher performs. Defaults to the
   atomic persist; with-redefs sets the ROOT binding, which the flusher
   thread sees."
  invoke-ledger-write!)

(defonce ^:private !invoke-ledger-flush-state
  ;; {:gen int — bumped by every flush request; :dirty? bool — a persist is
  ;;  owed; :prompt? bool — skip the coalescing wait; :error Throwable —
  ;;  outcome of the most recent attempt}. The generation prevents a
  ;;  lost-dirty race: a write that finishes while NEWER events have already
  ;;  marked the ledger dirty must not clear that flag.
  (atom {:gen 0 :dirty? false :prompt? false :error nil}))

(defonce ^:private invoke-ledger-flush-gate (Object.))
(defonce ^:private !invoke-ledger-flusher-thread (atom nil))

(defn- invoke-ledger-flusher-loop
  []
  (try
    (loop []
      (let [wait-for-work
            (fn []
              (locking invoke-ledger-flush-gate
                (when-not (or (:dirty? @!invoke-ledger-flush-state)
                              (:prompt? @!invoke-ledger-flush-state))
                  (.wait invoke-ledger-flush-gate 10000))))]
        (wait-for-work)
        ;; Coalescing window: unless a prompt (terminal) flush was requested,
        ;; sit out the interval so a burst of events merges into ONE write.
        (locking invoke-ledger-flush-gate
          (when-not (:prompt? @!invoke-ledger-flush-state)
            (.wait invoke-ledger-flush-gate
                   (long *invoke-ledger-flush-interval-ms*)))))
      (let [st @!invoke-ledger-flush-state]
        (if-not (:dirty? st)
          ;; Spurious wake or prompt without work: clear the flag rather than
          ;; spinning on it.
          (when (:prompt? st)
            (swap! !invoke-ledger-flush-state assoc :prompt? false))
          (let [gen (:gen st)
                epoch @!note-commit-epoch
                snapshot @!invoke-jobs-ledger]
            (try
              (when snapshot
                (binding [*flush-note-epoch* epoch]
                  (*invoke-ledger-write!* snapshot)))
              (swap! !invoke-ledger-flush-state
                     (fn [s]
                       (if (= (:gen s) gen)
                         ;; no newer request landed during the write: clean
                         (assoc s :dirty? false :prompt? false :error nil)
                         ;; newer events are owed a write: keep dirty
                         (assoc s :error nil))))
              (catch Throwable t
                ;; The write failed. The mutation that caused it has long
                ;; returned; surface the outcome here and on the next flush
                ;; attempt, and let the NEXT ledger event retry. Memory is
                ;; deliberately NOT rolled back: later events may already be
                ;; in the atom, and a stale rollback would clobber them.
                (swap! !invoke-ledger-flush-state
                       (fn [s]
                         (if (= (:gen s) gen)
                           (assoc s :dirty? false :prompt? false :error t)
                           (assoc s :error t))))
                (binding [*out* *err*]
                  (prn (str "[invoke-ledger-flusher] ledger write failed; "
                            "will retry on next ledger change: "
                            (or (.getMessage t) (str t))))))))))
      (recur))
    (catch Throwable t
      (binding [*out* *err*]
        (prn (str "[invoke-ledger-flusher] loop died: " t))))))

(defn- ensure-invoke-ledger-flusher!
  []
  (locking invoke-ledger-flush-gate
    (when-not (and @!invoke-ledger-flusher-thread
                   (.isAlive ^Thread @!invoke-ledger-flusher-thread))
      (let [t (Thread. ^Runnable invoke-ledger-flusher-loop)]
        (.setName t "invoke-ledger-flusher")
        (.setDaemon t true)
        (reset! !invoke-ledger-flusher-thread t)
        (.start t)))))

(defn- request-invoke-ledger-flush!
  "Event-path persistence: mark the ledger dirty and RETURN without writing.
  The flusher thread persists the latest ledger at most once per interval;
  PROMPT? (a terminal job transition) asks it to skip the coalescing wait."
  ([] (request-invoke-ledger-flush! false))
  ([prompt?]
   (swap! !invoke-ledger-flush-state
          (fn [s] (assoc s :gen (inc (long (or (:gen s) 0)))
                            :dirty? true
                            :prompt? (boolean (or prompt? (:prompt? s))))))
   (ensure-invoke-ledger-flusher!)
   (locking invoke-ledger-flush-gate
     (.notifyAll invoke-ledger-flush-gate))
   nil))

(defn flush-invoke-jobs-ledger!
  "Synchronously persist the current ledger NOW and surface the write's
  outcome. Used by tests and by anything that must know persistence succeeded
  (the background flusher reports failures only via its log and
  :error). Throws whatever the write throws; on failure the in-memory ledger
  is left untouched (memory leads disk until a successful write)."
  []
  (locking invoke-jobs-writer-lock
    (let [gen (:gen @!invoke-ledger-flush-state)]
      (when-let [snapshot @!invoke-jobs-ledger]
        (try
          (*invoke-ledger-write!* snapshot)
          ;; Clean only if no update landed while we wrote (the background
          ;; flusher's rule); otherwise those events are still owed a write.
          (swap! !invoke-ledger-flush-state
                 (fn [s] (if (= (:gen s) gen)
                           (assoc s :dirty? false :prompt? false :error nil)
                           (assoc s :error nil))))
          ;; The background flusher reads its snapshot BEFORE taking the
          ;; writer lock, so an older snapshot can be waiting on this lock.
          ;; Advance the fence so that write is skipped (invoke-ledger-write!).
          ;; Review fix to 8bfbbd452, which dropped the follow-up flush that
          ;; used to cover this on the claim that every write takes its
          ;; snapshot under the lock; the background flusher does not.
          (swap! !note-commit-epoch inc)
          snapshot
          (catch Throwable t
            (swap! !invoke-ledger-flush-state
                   (fn [s] (if (= (:gen s) gen)
                             (assoc s :dirty? false :prompt? false :error t)
                             (assoc s :error t))))
            (throw t)))))))

(defn- any-newly-terminal-job?
  "Did this transition move a job into a terminal state (or add one already
  terminal)? Only then does the event path request a prompt flush."
  [before after]
  (some (fn [[job-id after-job]]
          (when-let [state (some-> (:state after-job) str)]
            (when (invoke-job-terminal-state? state)
              (let [before-state (some-> (get-in before [:jobs job-id :state]) str)]
                (or (nil? before-state)
                    (not (invoke-job-terminal-state? before-state)))))))
        (:jobs after)))

(defn- validate-invoke-jobs-ledger!
  [ledger]
  (let [required {:version integer?
                  :next-seq integer?
                  :job-order vector?
                  :trace->job map?
                  :jobs map?}
        missing (into [] (remove #(contains? ledger %)) (keys required))
        wrong (into []
                    (keep (fn [[k pred]]
                            (when (and (contains? ledger k)
                                       (not (pred (get ledger k))))
                              k)))
                    required)]
    (when (or (seq missing)
              (seq wrong)
              (not= 1 (:version ledger))
              (neg? (:next-seq ledger))
              (empty? (:jobs ledger)))
      (throw (ex-info "invoke-jobs ledger schema is incomplete"
                      {:missing missing
                       :wrong-type wrong
                       :version (:version ledger)
                       :empty-jobs? (and (map? (:jobs ledger))
                                         (empty? (:jobs ledger)))})))
    ledger))

(defn- apply-invoke-ledger-journal-record
  [ledger record]
  (let [drop-ids (set (:drop record))
        order-drop (set (:job-order-drop record))]
    (cond-> ledger
      (seq (:upsert record)) (update :jobs merge (:upsert record))
      (seq drop-ids) (update :jobs #(apply dissoc % drop-ids))
      (contains? record :next-seq) (assoc :next-seq (:next-seq record))
      (seq order-drop) (update :job-order
                               #(into [] (remove order-drop) %))
      (seq (:job-order-append record))
      (update :job-order into (:job-order-append record))
      (seq (:trace->job-put record))
      (update :trace->job merge (:trace->job-put record))
      (seq (:trace->job-drop record))
      (update :trace->job #(apply dissoc % (:trace->job-drop record))))))

(defn- read-invoke-ledger-journal
  [ledger snapshot-id]
  (let [journal (io/file (invoke-jobs-journal-path))]
    (if-not (and snapshot-id (.exists journal))
      ledger
      (let [lines (with-open [reader (io/reader journal)]
                    (vec (line-seq reader)))
            last-index (dec (count lines))
            records
            (keep-indexed
             (fn [index line]
               (try
                 (let [record (edn/read-string line)]
                   (when-not (map? record)
                     (throw (ex-info "invoke-jobs journal record is not a map"
                                     {:line (inc index)})))
                   (when (= snapshot-id (:j/base record))
                     (when-not (and (integer? (:j/seq record))
                                    (not (neg? (:j/seq record))))
                       (throw (ex-info "invoke-jobs journal sequence is invalid"
                                       {:line (inc index) :record record})))
                     record))
                 (catch Throwable t
                   (if (= index last-index)
                     (do
                       (binding [*out* *err*]
                         (println (str "[invoke-ledger] ignoring torn journal tail at "
                                       (.getAbsolutePath journal) ": "
                                       (or (.getMessage t) (str t)))))
                       nil)
                     (throw (ex-info "invoke-jobs journal contains a corrupt record"
                                     {:path (.getAbsolutePath journal)
                                      :line (inc index)}
                                     t))))))
             lines)]
        (reduce apply-invoke-ledger-journal-record
                ledger
                (sort-by :j/seq records))))))

(defn- load-invoke-jobs-ledger
  []
  (let [f (io/file (invoke-jobs-store-path))]
    (if (.exists f)
      (try
        (with-open [reader (PushbackReader. (io/reader f))]
          (let [eof (Object.)
                parsed (edn/read {:eof eof} reader)
                trailing (edn/read {:eof eof} reader)]
            (when (identical? parsed eof)
              (throw (ex-info "invoke-jobs ledger is empty" {})))
            (when-not (identical? trailing eof)
              (throw (ex-info "invoke-jobs ledger contains trailing forms" {})))
            (when-not (map? parsed)
              (throw (ex-info "invoke-jobs ledger root is not a map"
                              {:root-type (some-> parsed class .getName)})))
            (let [snapshot-id (:journal/snapshot-id parsed)
                  replayed (read-invoke-ledger-journal
                            (dissoc parsed :journal/snapshot-id)
                            snapshot-id)]
              (validate-invoke-jobs-ledger! replayed))))
        (catch Throwable t
          (throw (ex-info "invoke-jobs ledger is unreadable; refusing empty fallback"
                          {:path (.getAbsolutePath f)}
                          t))))
      (default-invoke-jobs-ledger))))

(defn- append-job-event
  [job event-type payload]
  (let [seq-num (inc (long (or (:event-seq job) 0)))
        event (merge {:seq seq-num
                      :type event-type
                      :at (str (Instant/now))}
                     payload)]
    (-> job
        (assoc :event-seq seq-num)
        (update :events (fnil conj []) event))))

(defn- recover-inflight-jobs
  [ledger]
  (let [failed-at (str (Instant/now))
        recover-one (fn [job]
                      ;; A queued job is the durable pre-announcement.  It has no
                      ;; worker to lose and must remain activatable after restart.
                      ;; Only jobs which had crossed the activation boundary can
                      ;; become orphaned when the process dies.
                      (if (#{"activating" "running"} (str (:state job)))
                        (-> job
                            (assoc :state "failed"
                                   :finished-at failed-at
                                   :terminal-code "worker-lost-on-restart"
                                   :failure-kind "invoke/failed"
                                   :terminal-message "job did not reach terminal state before restart")
                            (append-job-event "failed" {:code "worker-lost-on-restart"
                                                        :failure-kind "invoke/failed"
                                                        :message "recovered on startup"}))
                        job))
        recovered-jobs (into {}
                             (map (fn [[jid job]] [jid (recover-one job)]))
                             (:jobs ledger))]
    (assoc ledger :jobs recovered-jobs)))

(defn- ensure-invoke-jobs-ledger!
  []
  (locking invoke-jobs-writer-lock
    (when (nil? @!invoke-jobs-ledger)
      (let [store-existed? (.exists (io/file (invoke-jobs-store-path)))
            loaded (-> (load-invoke-jobs-ledger)
                       recover-inflight-jobs
                       compact-invoke-jobs-ledger)]
        (try
          ;; Absence means a genuinely fresh installation. Do not manufacture
          ;; an existing-but-empty authority that would be ambiguous on restart.
          (when store-existed?
            (persist-invoke-jobs-ledger! loaded))
          (reset! !invoke-jobs-ledger loaded)
          (rebuild-active-invoke-job-index! loaded)
          (catch Throwable t
            (if (:committed? (ex-data t))
              (do (reset! !invoke-jobs-ledger loaded)
                  (rebuild-active-invoke-job-index! loaded))
              (do (reset! !invoke-jobs-ledger nil)
                  (reset! !active-invoke-job-index nil)))
            (throw t))))))
  (when-not (identical? @!invoke-jobs-ledger
                        (:ledger @!active-invoke-job-index))
    (rebuild-active-invoke-job-index! @!invoke-jobs-ledger))
  @!invoke-jobs-ledger)

(defn- update-invoke-jobs-ledger!
  [f]
  (locking invoke-jobs-writer-lock
    (ensure-invoke-jobs-ledger!)
    (let [[before updated] (swap-vals! !invoke-jobs-ledger
                                       (comp compact-invoke-jobs-ledger f))]
      ;; 2026-09-30: persistence is coalesced off the event path
      ;; (request-invoke-ledger-flush!). A terminal transition asks the
      ;; flusher to skip the coalescing wait. Persistence failures no longer
      ;; throw here; they surface on the next flush attempt.
      (request-invoke-ledger-flush! (any-newly-terminal-job? before updated))
      (rebuild-active-invoke-job-index! updated))))

(defn- update-invoke-jobs-ledger-vals!
  "Like update-invoke-jobs-ledger!, but returns [ledger-before ledger-after].

   Use this wherever the caller must know whether ITS OWN attempt was the one
   that committed. Deciding that from a flag set inside the function passed to
   swap! is unsound: swap! re-runs that function on CAS contention, and the
   side effects of an attempt that is then discarded have already happened, so
   a losing thread comes away holding the winner's flag."
  [f]
  (locking invoke-jobs-writer-lock
    (ensure-invoke-jobs-ledger!)
    (let [[before after] (swap-vals! !invoke-jobs-ledger
                                     (comp compact-invoke-jobs-ledger f))]
      ;; Coalesced persistence — see update-invoke-jobs-ledger!.
      (request-invoke-ledger-flush! (any-newly-terminal-job? before after))
      (rebuild-active-invoke-job-index! after)
      [before after])))

(defn- trim-stream-event
  "Compact a live invoke event for the durable job ledger. Text is
   truncated; tool inputs reduce to short previews; tool outputs retain a
   bounded first/last window and are joined to the preceding tool_use."
  [event]
  (let [etype (str (:type event))]
    (case etype
      "text"
      (let [t (str (or (:text event) ""))]
        (when-not (str/blank? t)
          {:event-type "text"
           :payload {:text (if (> (count t) 2000)
                             (str (subs t 0 2000) " …[trimmed]")
                             t)}}))
      ;; The inbound user/caller prompt, recorded at job start so sessions
      ;; can rehydrate turns from the ledger (M-custom-harness D-7) — before
      ;; 2026-07-04 prompts were not persisted anywhere.
      "prompt"
      (let [t (str (or (:text event) ""))]
        (when-not (str/blank? t)
          {:event-type "prompt"
           :payload {:text (if (> (count t) 1500)
                             (str (subs t 0 1500) " …[trimmed]")
                             t)}}))
      "tool_use"
      {:event-type "tool_use"
       :payload {:tools (mapv str (or (:tools event) []))
                 :previews (mapv (fn [d]
                                   (let [input (:input d)
                                         hint (when (map? input)
                                                (some input [:path :command :pattern
                                                             :query :repo :namespace]))
                                         ;; single display line: collapse
                                         ;; newlines/whitespace runs (heredoc
                                         ;; commands break line-based
                                         ;; fontification downstream)
                                         hint (some-> hint str
                                                      (str/replace #"\s+" " "))
                                         hint (when hint
                                                (if (> (count hint) 120)
                                                  (subs hint 0 120)
                                                  hint))]
                                     (str (:name d) (when hint (str " " hint)))))
                                 (or (:tool_details event) []))}}
      "tool_result"
      (let [bounded
            (fn [value]
              (let [s (str (or value ""))]
                (if (<= (count s) 4608)
                  s
                  (str (subs s 0 512) " …[trimmed]… "
                       (subs s (- (count s) 4096))))))]
        {:event-type "tool_result"
         :payload {:outputs (mapv (comp bounded :content)
                                  (or (:results event) []))}})
      nil)))

(defn- record-job-stream-event!
  "Append a live text/tool_use event to a job's ledger record so bell-seeded
   turns are observable via GET /api/alpha/invoke/jobs (agent-follow-mode).
   Deliberately does NOT persist per-event — finalize persists; this is a
   live observability feed, acceptable to lose on restart."
  [job-id event]
  (when-let [{:keys [event-type payload]} (trim-stream-event event)]
    (locking invoke-jobs-writer-lock
      (ensure-invoke-jobs-ledger!)
      (let [[before after]
            (swap-vals!
             !invoke-jobs-ledger
             (fn [ledger]
               (if-let [job (get-in ledger [:jobs job-id])]
                 (assoc-in ledger [:jobs job-id]
                           (if (= "tool_result" event-type)
                             (let [events (:events job)
                                   idx (last (keep-indexed
                                              (fn [i e]
                                                (when (= "tool_use" (:type e)) i))
                                              events))]
                               (if (some? idx)
                                 (assoc-in job [:events idx :output]
                                           (:outputs payload))
                                 job))
                             (append-job-event job event-type payload)))
                 ledger)))
            cached @!active-invoke-job-index]
        ;; Stream events cannot change lifecycle state. Carry the active ids
        ;; to the new immutable ledger value without rescanning job history.
        (if (identical? before (:ledger cached))
          (reset! !active-invoke-job-index (assoc cached :ledger after))
          (rebuild-active-invoke-job-index! after))))
    ;; WS doorbell (2026-07-05): tell connected observers an event landed so
    ;; follow-mode can poll NOW instead of on its fallback interval. Tiny
    ;; frame — ids only, no payload; the poll fetches content (and repairs
    ;; any dropped frames, so this is latency-only, never correctness).
    (try
      (when-let [bc (requiring-resolve 'futon3c.transport.ws.invoke/broadcast-frame!)]
        (bc {"type" "invoke_event"
             "agent-id" (str (get-in @!invoke-jobs-ledger [:jobs job-id :agent-id]))
             "job-id" job-id
             "event-type" event-type}))
      (catch Throwable _))))

(defn- next-invoke-job-id
  [ledger]
  (let [next-seq (inc (long (or (:next-seq ledger) 0)))
        rand-sfx (subs (str (UUID/randomUUID)) 0 8)]
    [(str "invoke-" (System/currentTimeMillis) "-" next-seq "-" rand-sfx)
     next-seq]))

(def ^:private invoke-job-modes #{"work" "brief"})

(defn- normalize-invoke-job-mode
  [mode]
  (let [mode' (some-> (cond
                        (keyword? mode) (name mode)
                        (some? mode) (str mode))
                      str/lower-case str/trim)]
    (when (contains? invoke-job-modes mode') mode')))

(defn- invoke-job-mode
  ([prompt] (invoke-job-mode prompt nil))
  ([prompt explicit-mode]
   (or (normalize-invoke-job-mode explicit-mode)
       (let [p (str (or prompt ""))]
         (if (or (re-find #"(?i)\bmode:\s*task\b" p)
                 (re-find #"(?i)\b(task assignment|fm-\d{3}|falsify|prove|counterexample|state of play)\b" p))
           "work"
           "brief")))))

(defn- extract-trace-id
  [invoke-meta]
  (some (fn [k]
          (let [v (or (get invoke-meta k) (get invoke-meta (name k)))]
            (when (and (string? v) (not (str/blank? v)))
              v)))
        [:invoke-trace-id :invoke_trace_id :invokeTraceId]))

;; Keep this out of extended/comments mode: `#` is data in the PR alternative,
;; not a regex comment. Ordinary words beginning with "pr" must not match.
(def ^:private artifact-ref-re
  #"(?i)(https?://github\.com/\S+/(?:pull|issues)/\d+)|(\bPR\s*#\d+\b)|(\b[0-9a-f]{7,40}\b)|((?:/|\.{1,2}/|~?/)[^\s]+?\.(?:clj|cljs|cljc|el|md|txt|sh|py|js|ts|tsx|java|go|rs|tex|json|edn)\b)")

#_{:clj-kondo/ignore [:unused-private-var]}
(defn- first-matching-ref
  [pattern text]
  (when (string? text)
    (some-> (re-find pattern text)
            (str/replace #"[.,:;]+$" "")
            str/trim
            not-empty)))

(defn- first-artifact-ref
  [text]
  (or (mfuton-mode/first-frontiermath-local-artifact-ref text)
      (when (string? text)
        (let [matches (map (fn [[_ pr-link pr-number sha path]]
                             {:pr (or pr-link pr-number)
                              :sha sha
                              :path path})
                           (re-seq artifact-ref-re text))
              ref (or (some :pr matches)
                      (some (fn [{:keys [sha]}]
                              (when (= 40 (count sha)) sha))
                            matches)
                      (some :sha matches)
                      (some :path matches))]
          (some-> ref
                  (str/replace #"[.,:;]+$" "")
                  str/trim
                  not-empty)))))

(defn- summarize-result-text
  [text]
  (let [t (str/trim (str/replace (str (or text "")) #"\s+" " "))]
    (if (<= (count t) 220)
      t
      (str (subs t 0 217) "..."))))

(def ^:private auto-bellback-caller "auto-bellback")

(defn- auto-bellback-enabled?
  []
  (let [raw (some-> (System/getenv "FUTON3C_AUTO_BELLBACK") str/trim str/lower-case)]
    (not (#{"0" "false" "no" "off"} raw))))

(defn- bell-router-enabled?
  "Bell-router slice (E-crossed-bells): make a bellback an EXPLICIT, self-describing
   reply — carry `:bellback-of <original-job>` for the conversation graph, and frame
   the prompt as 'RE: your bell …' so the receiving agent can thread it instead of
   mis-reading a context-free 'auto-bellback'. **Default ON 2026-06-27 (Joe)** — proven
   + composes with the reply-auto-routes dedup (the NEW-request thread line then says
   'just respond' rather than instructing a manual reply-bell). Explicit
   `FUTON3C_BELL_ROUTER=0/false/no/off` (system property or env) still disables it."
  []
  (let [prop (System/getProperty "FUTON3C_BELL_ROUTER")]
    (if (some? prop)
      (not (#{"0" "false" "no" "off"} (str/lower-case (str/trim prop))))
      (let [raw (some-> (System/getenv "FUTON3C_BELL_ROUTER") str/trim str/lower-case)]
        (not (#{"0" "false" "no" "off"} raw))))))

(def ^:private allowed-bell-types
  #{:query :answer :assert :challenge :agree :define :retract :suggest :request})

(defn- typed-bells-enabled?
  "M-typed-bells rollout flag. Default OFF: type/ref payload fields are ignored,
   and the legacy bell path remains inert."
  []
  (let [prop (System/getProperty "FUTON3C_TYPED_BELLS")]
    (if (some? prop)
      (not (#{"0" "false" "no" "off"} (str/lower-case (str/trim prop))))
      (let [raw (some-> (System/getenv "FUTON3C_TYPED_BELLS") str/trim str/lower-case)]
        (boolean (and raw (not (#{"0" "false" "no" "off" ""} raw))))))))

(defn- normalize-bell-type
  [raw]
  (let [t (if (or (nil? raw) (str/blank? (str raw)))
            :request
            (keyword (str/lower-case (str/trim (name raw)))))]
    (when (contains? allowed-bell-types t)
      t)))

(defn- nonblank-str
  [x]
  (some-> x str str/trim not-empty))

(defn- terminal-invoke-state?
  "Has the job's own work ended? A job still delivering has, so this is
   deliberately narrower than invoke-job-terminal-state?."
  [state]
  (contains? finished-invoke-job-states (str state)))

(defn- auto-bellback-job?
  [job]
  (or (:note? job) (:note-wake? job)
      (= auto-bellback-caller (some-> (:caller job) str str/trim))
      (= auto-bellback-caller (some-> (:surface job) str str/trim))
      (= auto-bellback-caller (some-> (:kind job) str str/trim))))

(defn- valid-auto-bellback-caller?
  [caller agent-id caller-registered?]
  (let [caller-id (some-> caller str str/trim)]
    (and (boolean caller-registered?)
         (not (str/blank? (str caller-id)))
         (not (#{"http-caller" "joe"} caller-id))
         (not= caller-id (some-> agent-id str str/trim)))))

(def auto-bellback-recipient-types
  "Agent types whose job completions auto-bellback to the registered caller.
   v1 was codex-only; widened to :claude 2026-06-11 (Joe): claude agents'
   turns complete silently on the warm-pouch path unless THEY remember to
   bell — the completion contract should be structural, not behavioral.
   Loop-safety is unchanged: bellback jobs carry caller \"auto-bellback\"
   (unregistered + excluded), so a bellback never bellbacks.
   Widened to :zai 2026-07-04 (M-custom-harness slice-2 live test: a zai
   bell completed but no completion bell routed back to the caller).
   Widened to :kimi 2026-09-23: same harness, same silent-completion hazard.
   Widened to :openai 2026-12-11 (E-kimi-openai-api): same harness again."
  #{:codex :claude :zai :kimi :openai})

(def ^:private polling-result-callers
  "Machine callers that consume the original invoke-job's terminal result.

  These callers do not consume completion bellbacks.  Creating an inbox copy
  for them turns an already-consumed result into durable, ownerless debt."
  #{"wm-full-loop"})

(defn- polling-result-caller?
  [caller]
  (contains? polling-result-callers (some-> caller str str/trim)))

(defn- same-agent-id?
  [a b]
  (= (some-> a str str/trim) (some-> b str str/trim)))

(defn- auto-bellback-suppressing-park
  [job park-records]
  (let [caller (:caller job)]
    (some #(when (same-agent-id? caller (:agent %)) %) park-records)))

(defn- log-auto-bellback-suppressed!
  [job park]
  (println (str "[parked-on] auto-bellback suppressed for " (:job-id job)
                ": park " (:id park) " will wake " (:agent park))))

;; A plain POST /api/alpha/whistle returns the reply in its HTTP response. Its
;; completion bell-back delivered the same answer a second time as a new turn
;; (28 times since 2026-10-01; futon0 E-usage-hacking-handoffs, and memory
;; whistle-replies-arrive-twice). The bell-back is still the only delivery when
;; the whistle timed out, which marks the job overrun (:overrun-at).
(defn- sync-reply-already-delivered?
  [job]
  (and (true? (:sync-reply? job))
       (nil? (:overrun-at job))))

(defn- cancelled-before-start?
  "A job cancelled while still queued: the worker did nothing, and whoever
   cancelled it already knows. Bellbacks for these carry no information;
   claude-12 cancelling 27 queued kimi-1 jobs drew 27 turns of \"another
   cancellation notice; nothing to do\" (Joe, 2026-09-25). A job cancelled
   mid-run still bellbacks: its partial work is news."
  [job]
  (and (= "cancelled" (some-> (:state job) str))
       (nil? (:started-at job))))

(defn should-auto-bellback?
  "Pure auto-bellback decision predicate. Recipient type and caller registration
   are passed in so tests and future recipient widening stay local."
  ([job recipient-type caller-registered? enabled?]
   (should-auto-bellback? job recipient-type caller-registered? enabled? nil))
  ([job recipient-type caller-registered? enabled? park-records]
   (boolean
    (and enabled?
         (terminal-invoke-state? (:state job))
         (contains? auto-bellback-recipient-types recipient-type)
         (valid-auto-bellback-caller? (:caller job) (:agent-id job) caller-registered?)
         (not (polling-result-caller? (:caller job)))
         (not (auto-bellback-job? job))
         (nil? (:auto-bellback job))
         (not (cancelled-before-start? job))
         (not (sync-reply-already-delivered? job))
         (not (auto-bellback-suppressing-park job park-records))))))

(defn- auto-bellback-recipient-type
  [agent-id]
  (let [t (:agent/type (reg/get-agent (str agent-id)))]
    (when (contains? auto-bellback-recipient-types t) t)))

(defn- auto-bellback-caller-registered?
  [caller]
  (boolean (reg/get-agent (str caller))))

(defn- reply-auto-routes?
  "True when RECIPIENT-AGENT-ID's response this turn will be auto-delivered back to
   CALLER as a completion bell — so the agent must NOT also manually bell/whistle CALLER
   to answer (that double-delivers; the 2026-06-26 claude-11 bifurcation). Mirrors
   should-auto-bellback?'s eligibility minus the terminal-state check (which is always
   true once the turn finishes)."
  [recipient-agent-id caller]
  (boolean
   (and (auto-bellback-enabled?)
        (auto-bellback-recipient-type recipient-agent-id)
        (valid-auto-bellback-caller? caller recipient-agent-id
                                     (auto-bellback-caller-registered? caller)))))

(defn- auto-bellback-prompt
  [{:keys [job-id agent-id state result-summary result-text terminal-message]}]
  ;; Prefer the (bounded) FULL result text over the 220-char display summary:
  ;; bellbacks are OPERATIVE replies — a truncated dispatch inside one cost a
  ;; driver a whole held turn (zai-2, 2026-07-05). The summary stays for list
  ;; views; the bellback carries the words.
  (let [summary (or (some-> result-text str str/trim not-empty)
                    (some-> result-summary str str/trim not-empty)
                    (some-> terminal-message str str/trim not-empty)
                    "No result summary recorded.")]
    (if (bell-router-enabled?)
      ;; Self-describing reply: the receiving agent reads this as a reply to ITS bell,
      ;; not a context-free 'auto-bellback' it has to guess at (E-crossed-bells).
      (str "🔔 RE: your bell — job `" job-id "` to " agent-id
           " finished (state `" state "`).\n"
           summary
           "\n(Automated bellback. To continue this thread, bell or whistle "
           agent-id " directly.)"
           "\nDetails: /api/alpha/invoke/jobs/" job-id)
      (str "🔔 " agent-id " finished job `" job-id "` (state: `" state "`). "
           summary
           "\nDetails: /api/alpha/invoke/jobs/" job-id))))

(declare inbox-agent?)

(defn- inbox-completion-bellback?
  "A pull-only caller needs a completion inbox record even when the worker's
   type is outside the push auto-bellback allowlist. Preserve the loop,
   identity, duplicate, and parked-continuation guards used by push routing."
  [job park-records]
  (and (invoke-job-terminal-state? (:state job))
       (inbox-agent? (:caller job))
       (not (polling-result-caller? (:caller job)))
       (valid-auto-bellback-caller? (:caller job) (:agent-id job) true)
       (not (auto-bellback-job? job))
       (nil? (:auto-bellback job))
       (not (cancelled-before-start? job))
       (not (sync-reply-already-delivered? job))
       (not (auto-bellback-suppressing-park job park-records))))

(defn- auto-bellback-request
  ([job] (auto-bellback-request job nil))
  ([job park-records]
  (let [recipient-type (auto-bellback-recipient-type (:agent-id job))
        caller-registered? (auto-bellback-caller-registered? (:caller job))]
    (when (or (should-auto-bellback? job recipient-type caller-registered?
                                    (auto-bellback-enabled?) park-records)
              (inbox-completion-bellback? job park-records))
      {:caller (str/trim (str (:caller job)))
       :bell-job-id (str "auto-bellback-" (:job-id job))
       :reply-to (str (:job-id job))   ;; the original bell this answers (bell-router)
       :prompt (auto-bellback-prompt job)}))))

(declare canonical-job-agent-id)
(declare create-invoke-job!)
(declare run-invoke-job!)
(declare record-invoke-job-delivery-by-job-id!)

(defn- inbox-agent?
  [agent-id]
  (= :inbox (:agent/delivery-mode (reg/get-agent (str agent-id)))))

;; Held notes live in the invoke ledger. Its active index bounds the idle
;; path, its job-order gives FIFO even for equal timestamps, and one journal
;; record commits the entire batch with its delivery receipts.
(defn- held-notes [ledger agent-id]
  (let [ids (into #{} (keep (fn [job]
                              (when (and (= "held" (:state job))
                                         (or (nil? agent-id) (= agent-id (:note-recipient job)))
                                         (:note? job))
                                (:job-id job))))
                  (active-invoke-jobs ledger))]
    (when (seq ids)
      (keep #(when (ids %) (get-in ledger [:jobs %])) (:job-order ledger)))))

(defn- note-hold-ms []
  (let [value (or (System/getProperty "FUTON3C_NOTE_HOLD_MS")
                  (System/getenv "FUTON3C_NOTE_HOLD_MS"))
        ms (some-> value parse-long)]
    (if (and ms (not (neg? ms))) ms 7200000)))

(defn- due-note? [now-ms hold-ms job]
  (>= (- now-ms (.toEpochMilli (Instant/parse (:created-at job)))) hold-ms))

(defn- notes-prompt [notes prompt]
  (str "--- notes received since your last turn (no reply expected) ---\n"
       (str/join "\n" (for [job notes]
                        (str "• " (:caller job) " at " (:created-at job) ": "
                             (get-in job [:request-commission :prompt]))))
       "\n--- end notes ---\n\n" prompt))

(defn- delivered-note [job receipt]
  (-> job
      (assoc :state "done" :finished-at (:at receipt) :note-delivery receipt
             :delivery {:status "delivered" :surface "note"
                        :destination (:turn-job-id receipt) :recorded-at (:at receipt)})
      (append-job-event "done" {:note-delivery receipt})))

(defn- publish-note-batch! [ledger]
  ;; A note receipt and its state transition share a durable ledger write.
  ;; Publish to the in-memory readers only after the write succeeds.
  (invoke-ledger-write! ledger)
  (reset! !invoke-jobs-ledger ledger)
  (swap! !note-commit-epoch inc)
  (rebuild-active-invoke-job-index! ledger))

(defn- restore-rejected-notes! [notes receipt]
  (locking invoke-jobs-writer-lock
    (let [ledger @!invoke-jobs-ledger
          restored (reduce (fn [state job]
                             (let [path [:jobs (:job-id job)]]
                               (if (= receipt (:note-delivery (get-in state path)))
                                 (assoc-in state path job)
                                 state)))
                           ledger notes)]
      (when-not (identical? ledger restored)
        (publish-note-batch! restored)))))

(defn attach-notes!
  "Assign held notes at handoff, never at enqueue. A stale wake returns nil.
   A re-leased prompt gets its original batch, without consuming newer notes.
   A transport that rejects a handoff can restore this batch for another turn."
  [agent-id turn-id prompt {:keys [note-wake? leased? on-reject]}]
  (locking invoke-jobs-writer-lock
    (let [ledger (ensure-invoke-jobs-ledger!)
          held (held-notes ledger (str agent-id))
          prior (when leased?
                  (keep (fn [id]
                          (let [job (get-in ledger [:jobs id])]
                            (when (and (= (str agent-id) (:note-recipient job))
                                       (= turn-id (get-in job [:note-delivery :turn-job-id])))
                              job)))
                        (:job-order ledger)))
          notes (if note-wake?
                  (filter (partial due-note? (System/currentTimeMillis) (note-hold-ms)) held)
                  held)]
      (cond
        (seq prior) (notes-prompt prior prompt)
        (seq notes)
        (let [receipt {:as (if note-wake? "woken" "attached")
                       :turn-job-id turn-id :at (str (Instant/now))}
              finished (reduce (fn [state job]
                                 (assoc-in state [:jobs (:job-id job)] (delivered-note job receipt)))
                               ledger notes)]
          (publish-note-batch! finished)
          (when on-reject
            (vreset! on-reject #(restore-rejected-notes! notes receipt)))
          (notes-prompt notes prompt))

        (not note-wake?) prompt))))

(defn- deliver-invoke-job-to-inbox!
  [job-id prompt]
  (let [job (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])
        on-reject (volatile! nil)
        prompt (attach-notes! (canonical-job-agent-id (:agent-id job)) job-id prompt
                              {:note-wake? (:note-wake? job) :on-reject on-reject})
        inbox-path (try
                     (when prompt
                       (agency-inbox/deliver-to-inbox! (assoc job :prompt prompt)))
                     (catch Throwable t
                       (when-let [restore! @on-reject] (restore!))
                       (throw t)))]
    (update-invoke-jobs-ledger!
     (fn [ledger]
       (if-let [current (get-in ledger [:jobs job-id])]
         (assoc-in ledger [:jobs job-id]
                   (-> current
                       (assoc :state "delivered"
                              :inbox-path inbox-path)
                       (append-job-event "delivered" {:inbox-path inbox-path})))
         ledger)))
    inbox-path))

(defn- enqueue-auto-bellback!
  [{:keys [caller bell-job-id prompt reply-to]}]
  (let [job-id (create-invoke-job! {:requested-job-id bell-job-id
                                    :agent-id caller
                                    :prompt prompt
                                    ;; caller stays "auto-bellback" — loop-safety + mesh
                                    ;; heuristics key on it. The correlation is explicit
                                    ;; via :bellback-of, and the agent-facing thread is in
                                    ;; the reframed prompt (bell-router).
                                    :caller auto-bellback-caller
                                    :surface auto-bellback-caller
                                    :bellback-of (when (bell-router-enabled?) reply-to)})
        run-job (fn []
                  (run-invoke-job! {:job-id job-id
                                    :agent-id caller
                                    :prompt prompt
                                    :caller auto-bellback-caller
                                    :surface auto-bellback-caller}))
        deliver-result (fn [result]
                         (record-invoke-job-delivery-by-job-id!
                          job-id
                          {:surface auto-bellback-caller
                           :destination (str "caller " caller " via /api/alpha/invoke/jobs/" job-id)
                           :delivered? true
                           :note (if (:ok result) "auto-bellback-ready" "auto-bellback-error")}))]
    ;; I-1 — "single identity is sequential execution." Route the bellback through the
    ;; RECIPIENT agent's dedicated per-agent drainer so it serializes with that agent's
    ;; other turns (bells / repl) on ONE single-flight lane, instead of racing them on
    ;; the shared invoke-executor pool. Mirrors the proven bell-dispatch path above.
    ;;
    ;; Incident 2026-06-26: an auto-bellback to claude-11 ran on invoke-worker-2 while a
    ;; turn-drainer-claude-11 bell ran concurrently — two invoke pipelines for one
    ;; identity. The warm-pouch lock (agent-pouch/feed-turn!) kept the session intact
    ;; downstream (the "transaction"), but two concurrent dispatches for one agent is the
    ;; upstream defect this closes. Gated on drainer-v2 (default on) like the bell path;
    ;; the legacy lane stays as the flag-off fallback.
    (if (inbox-agent? caller)
      (deliver-invoke-job-to-inbox! job-id prompt)
      (if (turn-queue/drainer-v2-enabled?)
      (let [r (turn-queue/accept-async!
               {:id job-id
                :msg-id (str job-id)
                :to caller :from auto-bellback-caller :surface auto-bellback-caller
                :prompt prompt
                :process-fn (fn [_entry]
                              (binding [turn-queue/*drained-by-outer* true]
                                (run-job)))
                :finalize-fn deliver-result})]
        (when (= :deduped (:status r))
          (deliver-result {:ok true :deduped true})))
        (.submit invoke-executor
               ^Runnable
               (fn [] (deliver-result (run-job))))))
    job-id))

(def ^:dynamic *enqueue-auto-bellback!* enqueue-auto-bellback!)

(declare active-invoke-job-counts)

(defn- work-order-bell-request
  [{:keys [to text]}]
  {:agent-id to :prompt text :caller "work-orders" :surface "work-orders"})

(defn- enqueue-work-order-bell!
  "Enqueue an unregistered, one-way work-order notification. The caller name
   deliberately cannot open another order and receives no auto-bellback."
  [{:keys [to text]}]
  (let [request (work-order-bell-request {:to to :text text})
        job-id (create-invoke-job! request)
        run-job #(run-invoke-job! (assoc request :job-id job-id))]
    ;; I-1: join the recipient's turn queue like every other ingress. Submitted
    ;; straight to invoke-executor, a nudge ran beside the REPL turn the
    ;; operator sent while it ran: two `codex exec resume` on codex-68's thread,
    ;; and Codex refused the operator's ("already has an active writer",
    ;; 2026-10-16, E-agency-turn-hardening O1).
    (if (turn-queue/drainer-v2-enabled?)
      (turn-queue/accept-async! {:id job-id
                                 :msg-id (str job-id)
                                 :to (str to) :from "work-orders" :surface "work-orders"
                                 :prompt text
                                 :process-fn (fn [_entry]
                                               (binding [turn-queue/*drained-by-outer* true]
                                                 (run-job)))})
      (.submit invoke-executor ^Runnable (fn [] (run-job))))
    job-id))

(def ^:dynamic *enqueue-work-order-bell!* enqueue-work-order-bell!)

(defn- work-order-nudges-enabled?
  "Emergency off switch. Set FUTON3C_WORK_ORDER_NUDGES=0 while W3 produces
   incorrect/duplicate notifications; re-arm after the failing finalize case
   has a regression test and the ledger has been inspected for duplicates."
  []
  (not= "0" (System/getenv "FUTON3C_WORK_ORDER_NUDGES")))

(defonce ^:private !asked-operator
  ;; agent-id -> true when its last turn ended asking Joe something.
  (atom {}))

(defn- asks-operator?
  "Whether reply TEXT ends its turn waiting on the operator: 大象's reading."
  [text]
  (daxiang/asks-operator? text))

(defonce ^:private !recent-turns
  ;; agent-id -> its last few ended turns, oldest first:
  ;; [{:turn-id :origin :text :at}]. The candidates an operator turn may be
  ;; answering (futon3c.xiang.reply-target).
  (atom {}))

(defn- note-turn-text!
  "Record AGENT-ID's turn that just ended: whether it is waiting on Joe, and
   its text as a reply-target candidate. ORIGIN is \"operator\" for a REPL
   turn from Joe, else the job's caller."
  ([agent-id text] (note-turn-text! agent-id text nil nil))
  ([agent-id text turn-id origin]
   (let [agent (canonical-job-agent-id agent-id)]
     (swap! !asked-operator assoc agent (asks-operator? text))
     (when (and (string? text) (not (str/blank? text)))
       (swap! !recent-turns update agent
              (fn [turns]
                (vec (take-last 12 (conj (vec turns)
                                         {:turn-id (some-> turn-id str) :origin (some-> origin str)
                                          :text text :at (System/currentTimeMillis)})))))))))

(defn- operator-caller?
  "Whether CALLER is the operator at the REPL (Emacs sends \"joe\")."
  [caller]
  (contains? #{"joe" "operator"} (some-> caller str str/trim)))

(defn recent-agent-turns
  "AGENT-ID's turns since the operator's previous turn, newest first: the
   last operator-origin turn and every turn after it."
  [agent-id]
  (let [turns (get @!recent-turns (canonical-job-agent-id agent-id) [])
        start (or (last (keep-indexed (fn [i t] (when (= "operator" (:origin t)) i)) turns)) 0)]
    (vec (reverse (subvec turns start)))))

(defn- work-order-agent-state
  [agent-id]
  (let [agent (canonical-job-agent-id agent-id)
        counts (get (active-invoke-job-counts) agent {})
        parked? (some #(and (= agent (str (:agent %))) (not (:released? %)))
                      (vals (:records (parked-on/snapshot))))]
    {:running-jobs (or (:running-jobs counts) 0)
     :queued-jobs (or (:queued-jobs counts) 0)
     ;; Asking Joe is a declared wait on the operator, as a park is on a
     ;; job: an agent whose turn ended with a question is not stalled.
     :parked? (boolean (or parked? (get @!asked-operator agent)))}))

(defn- run-work-order-check!
  [agent-id]
  (when (work-order-nudges-enabled?)
    (when-let [action
               (locking work-orders/!orders
                 (when-let [chosen (work-order-check/check
                                    agent-id (vals @work-orders/!orders)
                                    (work-order-agent-state agent-id)
                                    (System/currentTimeMillis))]
                   ;; Choose and claim atomically, so two closely finishing jobs
                   ;; cannot both choose the same first nudge.
                   (work-orders/record-action! (:order chosen)
                                               {:to (:to chosen) :kind (:action chosen)})
                   chosen))]
      (if (and (= :escalate (:action action)) (= "joe" (:to action)))
        (work-orders/append-problem-report! (:order action) (:text action))
        (*enqueue-work-order-bell!* action)))))

(def ^:dynamic *schedule-work-order-check!*
  (fn [agent-id]
    (future
      (try
        (run-work-order-check! agent-id)
        (catch Throwable t
          (binding [*out* *err*]
            (println (str "[work-orders] end-of-job check failed for " agent-id ": "
                          (.getMessage t)))))))))

;; --- E-repl-continuations Car 2: parked-on join release wiring -----------------
;; A job reaching terminal state folds into any parked-on continuation awaiting it;
;; when a join completes, ONE resume turn is enqueued for the parked agent. The hook
;; is flag-gated DEFAULT-OFF (load-dark) so reloading this ns is behaviorally inert
;; until FUTON3C_PARKED_ON is explicitly enabled.
(def ^:private parked-resume-caller "parked-resume")

(defn- parked-on-enabled?
  []
  (let [prop (or (System/getProperty "FUTON3C_PARKED_ON")
                 (System/getenv "FUTON3C_PARKED_ON"))]
    (boolean (#{"1" "true" "on" "yes"} (some-> prop str/trim str/lower-case)))))

;; Ready-inbox: a buffer-surfaced park whose join completed parks its assembled
;; resume prompt for the repl buffer to POLL (GET /api/alpha/parked/ready),
;; alongside the WS push. Now DURABLE — lives in parked_on.clj's disk-backed
;; atom (survives JVM restart). Delivery is LEASE-BASED: a pop marks the item
;; leased (not consumed); the repl buffer ACKs after successful injection, and
;; expired unacked leases are returned to the queue front for redelivery
;; (E-park-delivery-losses bugs 2-3, 2026-07-13).

(defn- parked-ready-push! [agent session park-id prompt mode arrived]
  (parked-on/ready-push! agent session park-id prompt mode arrived))

(defn parked-ready-pop!
  "Lease ONE ready resume for AGENT/SESSION (FIFO, pop-one per call). Returns the
   leased item {:park-id :prompt :lease-deadline-ms} or nil. The item stays leased
   until the buffer ACKs via POST /api/alpha/parked/ready/ack; the 30s sweep
   returns expired unacked leases for redelivery."
  [agent session]
  (parked-on/ready-lease-one! agent session))

(defn- assemble-resume-prompt [rec]
  (str (:payload rec)
       (if (:deadline-expired? rec)
         (str "\n\n--- resumed: DEADLINE EXPIRED with " (count (:arrived rec))
              " of " (+ (count (:arrived rec)) (count (:awaiting rec)))
              " dependencies complete — the awaited work did NOT finish ---\n")
         (str "\n\n--- resumed: parked dependencies complete ("
              (count (:arrived rec)) ") ---\n"))
       (str/join "\n" (for [[dep summ] (:arrived rec)]
                        (str "• " dep ": " (or summ "(no summary)"))))))

(defn- buffer-surface?
  "A surface whose resume should be RUN BY the agent's repl buffer (streamed in place),
   not server-side — i.e. an Emacs repl surface (emacs-repl / emacs-codex-repl)."
  [surface]
  (and surface (str/starts-with? (str surface) "emacs")))

(defn- parked-resume!
  "Resume a parked agent. For a BUFFER-surfaced park, the durable ready-inbox is
   the ONLY delivery path (every resume flows through lease → deliver → ACK, so
   the busy gate, redelivery, and dedup all apply); a targeted `park-ready` WS
   frame is then sent as a wake-up POKE that makes the buffer poll immediately
   instead of waiting out the poll interval. The frame carries no authoritative
   payload — losing it costs latency, never the resume. For a headless/
   bell-surfaced park, enqueue a fresh turn on the agent's OWN drainer lane
   (mirrors enqueue-auto-bellback!'s I-1 routing)."
  [rec]
  (let [agent (:agent rec)
        prompt (assemble-resume-prompt rec)]
    ;; the *agents* pane shows parked lines (blackboard/parked-suffix) —
    ;; re-project on resume so the line clears promptly.
    (try (bb/project-agents! (reg/registry-status)) (catch Throwable _ nil))
    (if (buffer-surface? (:surface rec))
      (do
        (parked-ready-push! agent (:session rec) (:id rec) prompt
                            (or (:mode rec) :within-turn) (:arrived rec))
        (let [poked? (ws-invoke/send-frame! (str agent)
                                            {:type "park-ready"
                                             :agent (str agent)
                                             :session (str (:session rec))
                                             :park-id (:id rec)
                                             :surface (str (:surface rec))
                                             :mode (name (or (:mode rec) :within-turn))})]
          (str "park-ready-inbox" (when poked? "+poke") ":" (:id rec))))
      (let [job-id (create-invoke-job! {:agent-id agent :prompt prompt
                                        :caller parked-resume-caller :surface parked-resume-caller})
            run-job (fn [] (run-invoke-job! {:job-id job-id :agent-id agent :prompt prompt
                                             :caller parked-resume-caller :surface parked-resume-caller}))]
        (if (turn-queue/drainer-v2-enabled?)
          (turn-queue/accept-async! {:id job-id
                                     :msg-id (str job-id)
                                     :to agent :from parked-resume-caller :surface parked-resume-caller
                                     :prompt prompt
                                     :process-fn (fn [_entry]
                                                   (binding [turn-queue/*drained-by-outer* true]
                                                     (run-job)))})
          (.submit invoke-executor ^Runnable (fn [] (run-job))))
        job-id))))

(defn parked-job-lookup
  "Ledger view for parked-on reconcile/rehydrate. :result is the complete reply;
   legacy ledgers stored it as :result-text. :result-summary remains only as a
   fallback for records with neither full field."
  [job-id]
  (if-let [job (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])]
    {:state (:state job)
     :result (let [result (:result job)]
               (if (or (nil? result)
                       (and (string? result) (str/blank? result)))
                 (:result-text job)
                 result))
     :result-summary (:result-summary job)}
    ;; A park may await an Agency background process (dep-id = its bg id); its
    ;; exit wakes the park (bg-process/notify-park!). If it had already exited
    ;; when the park was registered, this lookup releases the park at once.
    (when (str/starts-with? (str job-id) "bg-")
      (bg-process/park-dep-state job-id))))

(defn promise-job-lookup
  "P5 criterion evidence from the durable invoke ledger, not a wake payload.
   Missing/pruned jobs are unknown; never turn absence into a failed criterion."
  [job-id]
  (some-> (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])
          (select-keys [:state :finished-at :terminal-code])))

(defn parked-on-notify!
  "Hot-path hook (flag-gated): job JOB-ID reached terminal state -> fold it into
   any parked-on join awaiting it. Return released joins and pending joins
   with a deadline so finalize can suppress duplicate delivery. Never throws
   into finalize."
  [job-id result]
  (when (parked-on-enabled?)
    (try
      (parked-on/note-completion! job-id result
                                  {:resume! parked-resume!
                                   :now-ms (System/currentTimeMillis)})
      (catch Throwable t
        (println (str "[parked-on] notify failed for " job-id ": "
                      (.getMessage t)))
        {:released [] :released-records [] :absorbed-records []}))))
(defonce ^:private !note-wakes (atom #{}))

(defn- wake-notes! [agent-id]
  ;; Enqueue a wake only at expiry. Recheck due notes at delivery: an
  ;; ordinary turn ahead of this entry may already have taken all of them.
  (let [turn-id (str "note-wake-" (UUID/randomUUID))
        prompt "These notes are for your information. No reply is expected."
        run! (fn []
               (try
                 (when (some #(due-note? (System/currentTimeMillis) (note-hold-ms) %)
                             (held-notes (ensure-invoke-jobs-ledger!) agent-id))
                   (let [request {:requested-job-id turn-id :agent-id agent-id :prompt prompt
                                  :caller "note-wake" :surface "note-wake"
                                  :mode "brief" :note-wake? true}
                         job-id (create-invoke-job! request)]
                     (if (inbox-agent? agent-id)
                       (deliver-invoke-job-to-inbox! job-id prompt)
                       (run-invoke-job! (assoc request :job-id job-id)))))
                 (finally (swap! !note-wakes disj agent-id))))]
    (when-not (contains? (first (swap-vals! !note-wakes conj agent-id)) agent-id)
      (try
        (if (turn-queue/drainer-v2-enabled?)
          (turn-queue/accept-async!
           {:id turn-id :msg-id turn-id :to agent-id :from "note-wake"
            :surface "note-wake" :prompt prompt
            :process-fn (fn [_]
                          (binding [turn-queue/*drained-by-outer* true
                                    turn-queue/*turn-id* turn-id]
                            (run!)))})
          (.submit invoke-executor ^Runnable run!))
        (catch Throwable t
          (swap! !note-wakes disj agent-id)
          (throw t))))))

(defn- sweep-notes! []
  (let [now-ms (System/currentTimeMillis)
        hold-ms (note-hold-ms)]
    (doseq [agent-id (->> (held-notes (ensure-invoke-jobs-ledger!) nil)
                          (filter (partial due-note? now-ms hold-ms))
                          (map :note-recipient)
                          distinct)
            :when (reg/agent-registered? agent-id)]
      (try
        (wake-notes! agent-id)
        (catch Throwable t
          (println (str "[notes] wake failed for " agent-id ": " (.getMessage t))))))))

(defn- parked-on-sweep-tick []
  (try
    (parked-on/sweep-deadlines!
     {:now-ms (System/currentTimeMillis)
      :resume! parked-resume!
      :on-expire (fn [rec] (println (str "[parked-on] deadline expired, retracted: " (:id rec))))})
    ;; Bug 3: return expired unacked ready-leases to their queue front for redelivery.
    (parked-on/sweep-leased!
     {:now-ms (System/currentTimeMillis)
      :on-expire (fn [park-id] (println (str "[parked-on] lease expired, requeued: " park-id)))})
    (catch Throwable t (println (str "[parked-on] sweep failed: " (.getMessage t))))))

;; defonce so a Drawbridge reload of this ns never orphans the daemon thread.
(defn- delivery-sweep-tick []
  (when (parked-on-enabled?)
    (parked-on-sweep-tick))
  (try
    (sweep-notes!)
    (catch Throwable t
      (println (str "[notes] sweep failed: " (.getMessage t))))))

(defonce ^:private parked-on-sweeper (atom nil))

(defn start-parked-on!
  "Start the shared delivery timer. Park reconciliation is flag-gated;
   note deadlines apply independently of FUTON3C_PARKED_ON."
  []
  (let [parked? (parked-on-enabled?)]
    (when parked?
      (parked-on/rehydrate! {:ledger-lookup parked-job-lookup :resume! parked-resume!
                             :now-ms (System/currentTimeMillis)}))
    (locking parked-on-sweeper
      (when (nil? @parked-on-sweeper)
        (let [exec (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
                    (reify java.util.concurrent.ThreadFactory
                      (newThread [_ r] (doto (Thread. ^Runnable r "parked-on-sweeper")
                                         (.setDaemon true)))))]
          (.scheduleAtFixedRate exec ^Runnable delivery-sweep-tick
                                30 30 java.util.concurrent.TimeUnit/SECONDS)
          (reset! parked-on-sweeper exec))))
    {:rehydrated parked? :sweeper true}))
;; --- end parked-on Car 2 wiring -----------------------------------------------

(defn- auto-record-direct-delivery-surface?
  "True when /api/alpha/invoke should auto-record delivery to the caller.
   Direct Emacs callers receive the terminal response in-band over HTTP, while
   IRC/bell/whistle surfaces have an additional projection step that records
   delivery explicitly."
  [surface]
  (let [s (str/lower-case (str/trim (str (or surface ""))))]
    (or (str/blank? s)
        (= s "http")
        (str/starts-with? s "http ")
        (str/starts-with? s "emacs"))))

(defn- direct-delivery-surface-label
  [surface]
  (let [s (some-> surface str str/trim not-empty)
        lower (some-> s str/lower-case)]
    (if (or (nil? s)
            (str/blank? s)
            (= lower "http")
            (str/starts-with? (or lower "") "http "))
      "http"
      s)))

(defn- record-http-delivery!
  [{:keys [agent-id caller surface result job-id]}]
  (when (auto-record-direct-delivery-surface? surface)
    (when-let [trace-id (extract-trace-id (:invoke-meta result))]
      (let [receipt {:surface (direct-delivery-surface-label surface)
                     :destination (str "caller " (or caller "http-caller"))
                     ;; Constructing a Ring response proves neither that the
                     ;; server wrote it nor that the caller consumed it.
                     :delivered? false
                     :note "http-response-consumption-unconfirmed"}]
        ;; Prefer the job-id key when known: finalize is what publishes the
        ;; trace->job link, and this receipt must be able to precede it (the
        ;; caller-not-a-registered-seat poll fallback fires at finalize).
        (if job-id
          (record-invoke-job-delivery-by-job-id! job-id receipt)
          (record-invoke-job-delivery! trace-id receipt))
        (when-let [record-fn (*resolve-delivery-recorder*)]
          (try
            (record-fn (str agent-id) (str trace-id)
                       {:surface (direct-delivery-surface-label surface)
                        :destination (str "caller " (or caller "http-caller"))
                        :delivered? false
                        :note "http-response-consumption-unconfirmed"})
            (catch Throwable _)))))))

(defn- classify-terminal
  [result no-evidence?]
  (cond
    no-evidence?
    ["failed" "no-execution-evidence" "codex task-mode reply had no execution evidence"]

    (and (not (:ok result))
         (map? (:error result))
         (let [msg (some-> (:error result) :error/message str str/lower-case)]
           (and (string? msg)
                (str/includes? msg "invoke interrupted"))))
    ["cancelled" "invoke-interrupted" (some-> result :error :error/message)]

    (:ok result)
    ["done" nil nil]

    :else
    (let [err (:error result)
          code (if (map? err) (:error/code err) :invoke-failed)
          msg (if (map? err) (:error/message err) (str err))]
      [(if (= :timeout code) "timeout" "failed")
       (name code)
       msg])))

(defn- terminal-failure-kind
  "Controlled failure class at the one runner-result -> terminal-job boundary.
  Typed adapter signals win. Quota prose is retained only as an ingestion
  compatibility parser for adapters that flatten provider errors."
  [result terminal-state terminal-code terminal-message]
  (when-not (#{"done" "deduped"} (str terminal-state))
    (let [error (:error result)
          error-map (when (map? error) error)
          code (some-> (or (:error/code result)
                           (:error/code error-map)
                           (get-in result [:error-data :error/code])
                           terminal-code)
                       str (str/replace-first #"^:" ""))
          status (or (:status result)
                     (:status error-map)
                     (:http/status result)
                     (:http/status error-map)
                     (get-in result [:error-data :status]))
          message (str (or (:error/message error-map)
                           (when (string? error) error)
                           terminal-message ""))]
      (cond
        ;; futon1b answering slowly or not at all: the same codes
        ;; clock_decision treats as busy (busy-read-codes, busy-write-codes).
        (contains? #{"clock/store-busy" "store-busy"
                     "futon1b-read-timeout" "futon1b-unreachable" "futon1b-read-unavailable"
                     "store-unavailable" "store-timeout" "store-unreachable"} code)
        :clock/store-busy
        (= "futon1b-read-rejected" code) :evidence/read-rejected
        ;; A seat's own spending cap (Claude Platform monthly budget) is a
        ;; quota like a provider 429: bench the seat and fail over.
        (= "provider/quota" code) :provider/quota
        (= 429 status) :provider/quota
        (re-find #"(?i)usage limit|quota|HTTP 429|rate.limit" message) :provider/quota
        :else :invoke/failed))))

(defn- failure-kind-string [kind]
  (some-> kind str (str/replace-first #"^:" "")))

(defn- normalized-invoke-commission
  "Return the exact normalized invoke request that Agency hashes. This value is
  retained before prompt events can be trimmed; it is evidence, not a prompt
  reconstruction."
  [agent-id prompt caller surface model]
  (cond-> {:agent-id (str agent-id)
           :prompt (str prompt)
           :caller (str (or caller "http-caller"))
           :surface (str (or surface "http"))}
    model (assoc :model model)))

(defn- invoke-job-request-digest
  [agent-id prompt caller surface model]
  (campaign-machine/ledger-digest
   [(normalized-invoke-commission agent-id prompt caller surface model)]))

(defn invoke-job-request-commission
  "Read the durable request-digest preimage for JOB-ID and verify its join.

  Missing legacy retention and any tampering refuse rather than reconstructing
  a prompt from lossy events. This is the read boundary used by R9's later
  producer/reviewer join; it does not authenticate a bootstrap anchor."
  [job-id]
  (let [ledger (ensure-invoke-jobs-ledger!)
        job-id (str job-id)
        job (get-in ledger [:jobs job-id])
        archived (read-commission-archive job-id)
        hot-commission (:request-commission job)
        commission (or hot-commission (:commission archived))]
    (when-not (or job archived)
      (throw (ex-info "invoke job and commission archive are missing"
                      {:refusal :invoke-job-missing :job-id job-id})))
    (when-not (map? commission)
      (throw (ex-info "invoke request commission was not retained"
                      {:refusal :request-commission-missing
                       :job-id job-id})))
    (when (and job archived
               (not= (dissoc (request-commission-archive-record
                              job (:archived-at archived))
                             :archive-digest)
                     (dissoc archived :archive-digest)))
      (throw (ex-info "hot job and commission archive disagree"
                      {:refusal :request-commission-hot-archive-disagreement
                       :job-id job-id})))
    (let [observed (campaign-machine/ledger-digest [commission])]
      (when-not (= (or (:request-digest job) (:request-digest archived)) observed)
        (throw (ex-info "invoke request commission digest mismatch"
                        {:refusal :request-commission-digest-mismatch
                         :job-id job-id
                         :expected (or (:request-digest job)
                                       (:request-digest archived))
                         :observed observed})))
      {:schema :agency/invoke-request-commission-v1
       :job-id job-id
       :request-digest observed
       :commission commission
       :job-join (if archived
                   (:job-join archived)
                   (select-keys job [:agent-id :caller :surface :artifact-ref
                                     :trace-id :created-at :started-at :finished-at
                                     :state :terminal-code :failure-kind :execution :delivery
                                     :invocation/model]))
       :source (if job :hot-ledger :commission-archive)})))

(defn- create-invoke-job-ledger!
  [{:keys [requested-job-id agent-id prompt caller surface bellback-of bell-type ref mode
           model inherited-clock] :as request}]
  (let [created-id (atom nil)
        fresh? (atom false)]
    (try
      (update-invoke-jobs-ledger!
       (fn [ledger]
         (let [requested (some-> requested-job-id str str/trim)
             ;; Dedup active requested jobs. Callers needing durable replay of a
             ;; terminal identity must validate the immutable request first.
             archived (when (seq requested) (read-commission-archive requested))
             _ (when archived
                 (throw (ex-info "archived invoke job id cannot be reused"
                                 {:refusal :archived-invoke-job-id-reuse
                                  :job-id requested})))
             existing (when (seq requested)
                        (get-in ledger [:jobs requested]))
             reuse? (and existing
                         (#{"queued" "activating" "running" "delivered"}
                          (str (:state existing))))]
         (if reuse?
           (do
               (when-not (= (select-keys existing [:harness]) (select-keys request [:harness]))
                 (throw (ex-info "Existing job has different harness context"
                                 {:error :harness-conflict :job-id requested})))
               (reset! created-id requested)
               ledger)  ;; no mutation — return existing job
           (let [[auto-id next-seq] (next-invoke-job-id ledger)
                 usable-requested (and (seq requested)
                                       (not (contains? (:jobs ledger) requested))
                                       requested)
                 job-id (or usable-requested auto-id)
                 created-at (str (Instant/now))
                 mode (invoke-job-mode prompt mode)
                 commission (normalized-invoke-commission
                             agent-id prompt caller surface model)
                 job (cond-> {:job-id job-id
                               :agent-id (str agent-id)
                               :caller (str (or caller "http-caller"))
                               :surface (str (or surface "http"))
                               :request-digest
                               (campaign-machine/ledger-digest [commission])
                               :request-commission commission
                               :bellback-of (some-> bellback-of str)   ;; bell-router: this job is a reply to <job-id>
                               :mode mode
                               :state (if (:note? request) "held" "queued")
                               :created-at created-at
                               :started-at nil
                               :finished-at nil
                               :terminal-code nil
                               :terminal-message nil
                               :failure-kind nil
                               :session-id nil
                               :trace-id nil
                               :result-summary nil
                               :artifact-ref nil
                               :execution {:executed? false :tool-events 0 :command-events 0}
                               :inherited-clock inherited-clock
                               :invocation/model model
                               :delivery {:status "pending"}
                               :event-seq 0
                               :events []}
                        (contains? request :harness) (assoc :harness (:harness request))
                        (:note? request) (assoc :note? true :note-recipient (canonical-job-agent-id agent-id))
                        (:note-wake? request) (assoc :note-wake? true)
                        (:sync-reply? request) (assoc :sync-reply? true)
                        bell-type (assoc :bell-type bell-type)
                        (some? ref) (assoc :ref (str ref)))]
             (reset! created-id job-id)
             (reset! fresh? true)
               (-> ledger
                   (assoc :next-seq next-seq)
                   (update :job-order (fnil conj []) job-id)
                   (assoc-in [:jobs job-id] (append-job-event job "accepted" {}))))))))
      (when (:note? request)
        (locking invoke-jobs-writer-lock
          (flush-invoke-jobs-ledger!)
          (swap! !note-commit-epoch inc)))
      @created-id
      (catch Throwable t
        ;; After the atomic rename, update-invoke-jobs-ledger! deliberately
        ;; preserves the new ledger in memory. Carry that identity through the
        ;; error so the controller cannot report the retained job as drained.
        (if (and (:committed? (ex-data t)) @created-id)
          (throw (ex-info (.getMessage t)
                          (assoc (ex-data t) :committed-invoke-job-id @created-id)
                          t))
          (throw t))))
    ;; E-agency-work-orders W1: a work bell between registered agents opens a
    ;; port in the 象 ledger. Only a job THIS call created (not a deduped
    ;; reuse), off the request path, never throwing into the bell.
    (when (and @created-id @fresh?)
      (maybe-record-bell-turn! request @created-id))
    @created-id))

(defn- create-invoke-job!
  [request]
  (let [evidence-store (coordination-ledger/mesh-evidence-store (:evidence-store request))
        request (assoc request :inherited-clock
                       (try
                         (clock-decision/with-ingress-restart-budget
                           #(clock-decision/dispatch-inheritance
                              evidence-store (:caller request) (:surface request)))
                         (catch clojure.lang.ExceptionInfo e
                           (if (= :clock/store-busy (:error/code (ex-data e)))
                             (throw (ex-info "Clock store busy before job creation"
                                             {:error/code :clock/store-busy
                                              :dispatch/not-created? true} e))
                             (throw e)))))
        controller (configured-invoke-ingress-controller)
        job-id (if controller
                 (let [ticket (invoke-ingress/begin-creation! controller)
                       accepted-id (atom nil)]
                   (locking invoke-lifecycle-order-lock
                     (try
                       (let [id (create-invoke-job-ledger! request)]
                         ;; The ledger replacement is durable before this point.
                         ;; Reused stable ids are already durable, and the
                         ;; controller preserves their actual lifecycle set.
                         (reset! accepted-id id)
                         id)
                       (catch Throwable t
                         (when-let [id (:committed-invoke-job-id (ex-data t))]
                           (reset! accepted-id id))
                         (throw t))
                       (finally
                         (invoke-ingress/creation-finished!
                          controller ticket @accepted-id)))))
                 (create-invoke-job-ledger! request))
        {:keys [caller agent-id surface warrants]} request]
    ;; The invoke ledger is durable before this asynchronous observation is
    ;; submitted. Retrieval and evidence failure never delay or fail the job.
    (when (and (not (:note? request))
               (= "work" (invoke-job-mode (:prompt request) (:mode request))))
      (artifact-activation/submit-work!
       evidence-store
       {:kind :invoke-job :id job-id
        :observed-at (or (get-in @!invoke-jobs-ledger [:jobs job-id :created-at])
                         (str (Instant/now)))}
       (:prompt request)))
    ;; First-class durable coordination edge (E-patch-agent-evidence-leaks): record the
    ;; (from→to) edge keyed by job-id so the in-band `Edge:` join-key resolves to a stored
    ;; edge for EVERY job (not just wrapped social-dispatch invokes). Never break the hot path.
    (try
      (coordination-ledger/record-invoke-edge!
       (cond-> {:from (or caller "http-caller") :to (str agent-id)
                :surface (or surface "http") :kind :invoke :edge-id job-id
                :evidence-store evidence-store}
         ;; Warrant rides the handoff: the durable edge carries the handoff's
         ;; warrant status and entry ids, so the ledger answers "which handoffs
         ;; were warranted" without opening the registry.
         (contains? request :harness) (assoc :harness (:harness request))
         (some? warrants) (assoc :warrant-status (:handoff/warrant-status warrants)
                                 :warrant-entry-ids (mapv :entry-id (:warrants warrants)))))
      (catch Throwable _))
    (bb/project-agents! (reg/registry-status))
    job-id))

(defn bind-unbound-invoke-request!
  "Bind the exact request digest to a legacy queued invoke job which was
   durably announced before request digests were stored.

   This is an explicit migration boundary, not an activation fallback.  It
   refuses jobs that are absent, non-queued, already bound, or whose retained
   agent/caller/surface/mode identity differs.  A successful bind is persisted
   and recorded in the job event stream; normal activation must still pass the
   resulting digest check."
  [{:keys [job-id agent-id prompt caller surface mode]}]
  (let [job-id (some-> job-id str)
        authority (normalized-invoke-commission agent-id prompt caller surface nil)
        normalized-mode (normalize-invoke-job-mode mode)
        digest (campaign-machine/ledger-digest [authority])
        result (atom nil)]
    (update-invoke-jobs-ledger!
     (fn [ledger]
       (let [job (get-in ledger [:jobs job-id])
             identity-match? (and (= (:agent-id authority) (:agent-id job))
                                  (= (:caller authority) (:caller job))
                                  (= (:surface authority) (:surface job))
                                  (or (nil? normalized-mode)
                                      (= normalized-mode (:mode job))))]
         (cond
           (nil? job)
           (do (reset! result {:ok false :error :job-not-found}) ledger)

           (not= "queued" (:state job))
           (do (reset! result {:ok false :error :job-not-queued
                               :state (:state job)}) ledger)

           (some? (:request-digest job))
           (do (reset! result {:ok false :error :request-already-bound}) ledger)

           (not identity-match?)
           (do (reset! result {:ok false :error :retained-identity-mismatch}) ledger)

           :else
           (let [bound (-> job
                           (assoc :request-digest digest
                                  :request-commission authority)
                           (append-job-event "request-bound"
                                             {:migration "legacy-unbound-request"}))]
             (reset! result {:ok true :job-id job-id :request-digest digest})
             (assoc-in ledger [:jobs job-id] bound))))))
    @result))

(defn- canonical-job-agent-id
  "Resolve a job's addressed agent id to its single registry identity.

   Invoke jobs retain the address used by the caller (for example
   `ams-zai-1`), while the local registry deliberately stores that lane once
   under its bare id (`zai-1`).  Counts are registry state, so keying them by
   the unnormalised address makes a live qualified job invisible to the
   canonical roster row.  Exact peer ids remain unchanged because get-agent
   resolves exact registrations before considering a local-site alias."
  [agent-id]
  (let [addressed (some-> agent-id str str/trim not-empty)]
    (or (some-> addressed reg/get-agent :agent/id :id/value str)
        addressed)))

(defn- summarize-active-invoke-jobs
  ([jobs]
   (summarize-active-invoke-jobs jobs (System/currentTimeMillis)))
  ([jobs now-ms]
    (reduce
   (fn [acc job]
     (let [aid (canonical-job-agent-id (:agent-id job))
           state (some-> (:state job) str)
           delivered? (= "delivered" state)
           created-ms (when delivered?
                        (try
                          (.toEpochMilli (Instant/parse (str (:created-at job))))
                          (catch Throwable _ now-ms)))
           age-ms (when created-ms (max 0 (- now-ms created-ms)))]
       (if-not (and aid (contains? active-invoke-job-states state))
         acc
         (cond-> (-> acc
                     (update-in [aid :queued-jobs] (fnil + 0)
                                (if (#{"queued" "activating"} state) 1 0))
                     (update-in [aid :running-jobs] (fnil + 0)
                                (if (#{"running" "overrun"} state) 1 0))
                     (update-in [aid :nonterminal-jobs] (fnil inc 0)))
           delivered?
           (-> (update-in [aid :unconsumed-count] (fnil inc 0))
               (update-in [aid :oldest-unconsumed-age-ms]
                          (fn [oldest] (max (long (or oldest 0)) age-ms))))))))
   {}
     jobs)))

(defn active-invoke-job-counts-full-scan
  "Control implementation: derive active counts by scanning authoritative
   job history. Kept as an executable falsifier for the indexed read path."
  []
  (let [ledger (ensure-invoke-jobs-ledger!)]
    (summarize-active-invoke-jobs (vals (:jobs ledger)))))

(defn active-invoke-job-counts
  "Return canonical non-terminal counts and inbox age keyed by agent-id.
   After initialization, cost is proportional to active jobs, not history.
   Example:
   {\"codex-1\" {:queued-jobs 1 :running-jobs 0 :nonterminal-jobs 1}}"
  []
  (let [ledger (ensure-invoke-jobs-ledger!)]
    (summarize-active-invoke-jobs (active-invoke-jobs ledger))))

(defn active-invoke-job-counts-consistency
  "Compare indexed and authoritative full-scan counts at one observation time.
   This is the index's executable falsifier; differing wall clocks would make
   delivered-job age fields differ even when both populations are correct."
  []
  (let [ledger (ensure-invoke-jobs-ledger!)
        now-ms (System/currentTimeMillis)
        indexed (summarize-active-invoke-jobs
                 (active-invoke-jobs ledger) now-ms)
        full-scan (summarize-active-invoke-jobs (vals (:jobs ledger)) now-ms)]
    {:pass? (= indexed full-scan)
     :indexed indexed
     :full-scan full-scan
     :indexed-jobs (count (:job-ids @!active-invoke-job-index))
     :history-jobs (count (:jobs ledger))}))

(defn- inbox-health-summary
  [job-counts]
  (reduce-kv
   (fn [summary agent-id {:keys [unconsumed-count oldest-unconsumed-age-ms]}]
     (let [count* (long (or unconsumed-count 0))
           age-ms (long (or oldest-unconsumed-age-ms 0))]
       (cond-> (update summary :unconsumed-count + count*)
         (and (pos? count*)
              (>= age-ms (long (or (:oldest-unconsumed-age-ms summary) -1))))
         (assoc :oldest-unconsumed-age-ms age-ms
                :oldest-unconsumed-agent-id agent-id))))
   {:unconsumed-count 0
    :oldest-unconsumed-age-ms nil
    :oldest-unconsumed-agent-id nil}
   job-counts))

(defn- running-invoke-job-for-agent
  [agent-id]
  (ensure-invoke-jobs-ledger!)
  (let [aid (canonical-job-agent-id agent-id)]
    (->> (get @!invoke-jobs-ledger :job-order [])
         reverse
         (keep (fn [job-id]
                 (let [job (get-in @!invoke-jobs-ledger [:jobs job-id])]
                   (when (and (= aid (canonical-job-agent-id (:agent-id job)))
                              (= "running" (some-> job :state str)))
                     job))))
         first)))

(def ^:private process-owning-job-states
  "Job states whose turn owns the agent's invoke subprocess tree. `queued` has
   started no process and `delivered` is an inbox drop, so neither authorises a
   process-tree kill."
  #{"running" "overrun"})

(defn- executing-invoke-job-ids-for-agent
  "Job-ids that own AGENT-ID's invoke subprocess tree right now, newest first.

   The cancel path needs this to stay at JOB grain. futon3c.dev's interrupt
   control is registered per agent, so an interrupt aimed at a queued job used
   to destroy whichever process tree the agent happened to be running (F8
   slice-7 incident, 2026-09-05: a cancel of a redundant queued job killed the
   owner's running continuation mid-turn)."
  [agent-id]
  (ensure-invoke-jobs-ledger!)
  (let [aid (canonical-job-agent-id agent-id)
        ledger @!invoke-jobs-ledger]
    (->> (get ledger :job-order [])
         reverse
         (keep (fn [jid]
                 (let [job (get-in ledger [:jobs jid])]
                   (when (and (= aid (canonical-job-agent-id (:agent-id job)))
                              (contains? process-owning-job-states
                                         (some-> job :state str)))
                     (str (:job-id job))))))
         vec)))

(defn- mark-invoke-job-running!
  [job-id]
  (locking invoke-lifecycle-order-lock
    (let [[before after]
          (update-invoke-jobs-ledger-vals!
           (fn [ledger]
             (if-let [job (get-in ledger [:jobs job-id])]
               (if (#{"queued" "activating"} (str (:state job)))
                 (assoc-in ledger [:jobs job-id]
                           (-> job
                               (assoc :state "running"
                                      :started-at (or (:started-at job) (str (Instant/now))))
                               (append-job-event "running" {})))
                 ledger)
               ledger)))
          started? (boolean
                    (and (#{"queued" "activating"}
                           (str (get-in before [:jobs job-id :state])))
                         (= "running" (get-in after [:jobs job-id :state]))))]
      (when started?
        (let [job (get-in after [:jobs job-id])
              aid (:agent-id job)]
          (agent-context/write-job-context-safely!
           {:agent-id aid
            :job-id job-id
            :caller (:caller job)}
           reg/get-agent))
        (when-let [controller (configured-invoke-ingress-controller)]
          (invoke-ingress/start-execution! controller job-id)))
      started?)))

(defn- finish-controller-execution! [job-id]
  (when-let [controller (configured-invoke-ingress-controller)]
    (locking invoke-lifecycle-order-lock
      ;; A worker that unwinds before its terminal ledger publication succeeds
      ;; is unresolved work, not a completed execution. Keep it conservatively
      ;; counted until reconciliation or a successful terminal retry.
      (let [state (some-> (get-in (ensure-invoke-jobs-ledger!)
                                  [:jobs job-id :state]) str)]
        (when (terminal-invoke-state? state)
          (invoke-ingress/finish-execution! controller job-id)
          true)))))

(defn- finalize-invoke-job!
  [job-id terminal-state terminal-code terminal-message result sid]
  (locking invoke-lifecycle-order-lock
    (let [invoke-meta (:invoke-meta result)
        failure-kind (failure-kind-string
                      (terminal-failure-kind result terminal-state terminal-code
                                             terminal-message))
        execution (invoke-execution-evidence result job-id)
        trace-id (extract-trace-id invoke-meta)
        result-text (when (string? (:result result)) (:result result))
        ;; Bounded full text for the auto-bellback (operative reply channel);
        ;; whitespace preserved. 8000 chars covers any sane dispatch.
        bellback-text (when result-text
                        (if (<= (count result-text) 8000)
                          result-text
                          (str (subs result-text 0 7997) "...")))
        summary (when result-text (summarize-result-text result-text))
        artifact-ref (or (first-artifact-ref result-text)
                         (first-artifact-ref summary))
        non-terminal-states active-invoke-job-states
        [ledger-before ledger-after]
        (update-invoke-jobs-ledger-vals!
         (fn [ledger]
           (if-let [job (get-in ledger [:jobs job-id])]
             ;; First terminal transition wins: if the ceiling reaper already
             ;; force-terminated this job ("timeout"), the interrupted worker's
             ;; own finalize must not overwrite it (no timeout->failed flip,
             ;; no double delivery). Open states (active-invoke-job-states)
             ;; finalize normally -- "activating" among them, which this
             ;; literal used to omit, silently dropping the finalize of a job
             ;; that completed before its running transition landed.
             (if (not (contains? active-invoke-job-states (str (:state job))))
               ledger
               (let [finished-at (str (Instant/now))
                     updated-job (-> job
                                   (assoc :state terminal-state
                                          :finished-at finished-at
                                          :terminal-code terminal-code
                                          :terminal-message terminal-message
                                          :failure-kind failure-kind
                                          :session-id sid
                                          :trace-id trace-id
                                          :result result-text
                                          :result-summary summary
                                          :result-text bellback-text
                                          :artifact-ref artifact-ref
                                          ;; Provider-owned accounting. Keep the
                                          ;; receipt on the terminal job so a WM
                                          ;; caller can cite it; never infer usage
                                          ;; from prompt or reply length.
                                          :usage (:usage result)
                                          :total-cost-usd (:total-cost-usd result)
                                          :execution execution)
                                   (append-job-event
                                    terminal-state
                                    (cond-> {:code terminal-code
                                             :message terminal-message}
                                      failure-kind (assoc :failure-kind failure-kind))))]
               (cond-> (assoc-in ledger [:jobs job-id] updated-job)
                 (and (string? trace-id) (not (str/blank? trace-id)))
                 (assoc-in [:trace->job trace-id] job-id))))
             ledger)))
        ;; Whether THIS call performed the transition is read from the ledger
        ;; value that was in place before the successful CAS — not from a flag
        ;; written inside the swap function, which a retried attempt would also
        ;; have written. Only one caller can observe the job non-terminal here.
        updated-terminal-job (when (non-terminal-states
                                    (str (get-in ledger-before [:jobs job-id :state])))
                               (get-in ledger-after [:jobs job-id]))]
    (when updated-terminal-job
      (when-let [controller (configured-invoke-ingress-controller)]
        (invoke-ingress/finish-job! controller job-id)))
    (when updated-terminal-job
      (let [{:keys [released-records absorbed-records]} (parked-on-notify! job-id result-text)
            bellback-request (atom nil)]
        (update-invoke-jobs-ledger!
           (fn [ledger]
             (if-let [job (get-in ledger [:jobs job-id])]
               (let [finished-at (or (:finished-at job) (str (Instant/now)))
                     released (auto-bellback-suppressing-park job released-records)
                     suppressing-park (or released (auto-bellback-suppressing-park job absorbed-records))
                     request (auto-bellback-request job)]
                 (cond
                   (and request suppressing-park)
                   (do
                     (log-auto-bellback-suppressed! job suppressing-park)
                     (assoc-in ledger [:jobs job-id :auto-bellback]
                               {:suppressed? true
                                :reason (if released :parked-on :parked-on-pending)
                                :park-id (:id suppressing-park)
                                :at finished-at}))

                   request
                   (do
                     (reset! bellback-request request)
                     (assoc-in ledger [:jobs job-id :auto-bellback]
                               {:sent? true
                                :bell-job-id (:bell-job-id request)
                                :at finished-at}))

                   :else ledger))
               ledger)))
        (when-let [request @bellback-request]
          (try
            (*enqueue-auto-bellback!* request)
            (catch Throwable t
              (println (str "[invoke-jobs] auto-bellback enqueue failed for " job-id ": "
                            (.getMessage t)))
              (flush))))
        ;; E-agency-work-orders E2: the debtor's job terminal delivers its
        ;; order (closing at delivery when no bellback carries the result);
        ;; a bellback job's terminal closes the delivered order (:fulfil).
        (work-orders/job-terminal!
         {:job-id job-id
          :bellback-job-id (some-> @bellback-request :bell-job-id)})
        ;; E2 must settle the ending job's order before E3 observes its holder.
        ;; The check itself runs outside the finalize path and cannot fail it.
        (note-turn-text! (:agent-id updated-terminal-job) result-text
                         job-id (:caller updated-terminal-job))
        (*schedule-work-order-check!* (:agent-id updated-terminal-job))
        ;; E-agency-work-orders W1: a bell that ended done closes its 象
        ;; port (failed/cancelled/timeout attach nothing — the port a
        ;; dropped request opened stays open).
        (when (= "done" terminal-state)
          (maybe-close-bell-turn! updated-terminal-job))))
    ;; A caller with no registered push or inbox route can never leave the
    ;; polling-only state. Record that terminal disposition here; unlike seat
    ;; receipts, it does not depend on a later delivery action.
    (when (and updated-terminal-job
               (not= auto-bellback-caller (:caller updated-terminal-job))
               (not (inbox-agent? (:caller updated-terminal-job)))
               (nil? (reg/get-agent (:caller updated-terminal-job))))
      (record-invoke-job-delivery-by-job-id!
       job-id
       {:surface "poll"
        :destination (str "/api/alpha/invoke/jobs/" job-id)
        :delivered? false
        :note "caller-not-a-registered-seat"}))
      (boolean updated-terminal-job))))

(defn- record-invoke-job-delivery!
  [invoke-trace-id {:keys [surface destination delivered? note]}]
  (locking invoke-lifecycle-order-lock
    (when (and (string? invoke-trace-id) (not (str/blank? invoke-trace-id)))
    (let [[before after]
          (update-invoke-jobs-ledger-vals!
           (fn [ledger]
             (if-let [job-id (get-in ledger [:trace->job invoke-trace-id])]
               (if-let [job (get-in ledger [:jobs job-id])]
                 (if (not= "pending" (get-in job [:delivery :status]))
                   ledger
                   (let [delivered (boolean delivered?)
                 receipt {:status (if delivered "delivered" "delivery-failed")
                          :surface (str (or surface "unknown"))
                          :destination (str (or destination "unknown"))
                          :recorded-at (str (Instant/now))
                          :note (str (or note ""))}
                 trace-observation
                 (campaign-trace/validate-authoritative-observation
                  :delivery
                 {:terminal-job-id job-id
                  :delivery-status (:status receipt)
                  :inbox-file-created? (and delivered (= "inbox" (:surface receipt)))
                  :registered-push-performed? (and delivered (= "bell" (:surface receipt)))
                  :polling-available? true})
                 updated-job (-> job
                                 (assoc :delivery receipt)
                                 (assoc :trace/delivery-observation trace-observation)
                                 (append-job-event "delivery-recorded" receipt))]
                     (assoc-in ledger [:jobs job-id] updated-job)))
                 ledger)
               ledger)))
          job-id (get-in before [:trace->job invoke-trace-id])
          transitioned? (and job-id
                             (= "pending" (get-in before [:jobs job-id :delivery :status]))
                             (not= "pending" (get-in after [:jobs job-id :delivery :status])))]
      (when transitioned?
        (when-let [controller (configured-invoke-ingress-controller)]
          (invoke-ingress/finish-delivery! controller job-id)))
      transitioned?))))

(defn- record-invoke-job-delivery-by-job-id!
  [job-id {:keys [surface destination delivered? note]}]
  (locking invoke-lifecycle-order-lock
    (when (and (string? job-id) (not (str/blank? job-id)))
    (let [[before after]
          (update-invoke-jobs-ledger-vals!
           (fn [ledger]
             (if-let [job (get-in ledger [:jobs job-id])]
               (if (not= "pending" (get-in job [:delivery :status]))
                 ledger
                 (let [delivered (boolean delivered?)
               receipt {:status (if delivered "delivered" "delivery-failed")
                        :surface (str (or surface "unknown"))
                        :destination (str (or destination "unknown"))
                        :recorded-at (str (Instant/now))
                        :note (str (or note ""))}
               trace-observation
               (campaign-trace/validate-authoritative-observation
                :delivery
               {:terminal-job-id job-id
                :delivery-status (:status receipt)
                :inbox-file-created? (and delivered (= "inbox" (:surface receipt)))
                :registered-push-performed? (and delivered (= "bell" (:surface receipt)))
                :polling-available? true})
               updated-job (-> job
                               (assoc :delivery receipt)
                               (assoc :trace/delivery-observation trace-observation)
                               (append-job-event "delivery-recorded" receipt))]
                   (assoc-in ledger [:jobs job-id] updated-job)))
               ledger)))
          transitioned? (and (= "pending" (get-in before [:jobs job-id :delivery :status]))
                             (not= "pending" (get-in after [:jobs job-id :delivery :status])))]
      (when transitioned?
        (when-let [controller (configured-invoke-ingress-controller)]
          (invoke-ingress/finish-delivery! controller job-id)))
      transitioned?))))

(declare get-invoke-job)

(defn- record-bell-completion-delivery!
  "Record the delivery action performed after an asynchronous bell completes.

   Pull-only callers are delivered through their completion bellback's atomic
   inbox file. Registered push callers retain the existing callback receipt.
   An absent caller has only a polling URL, which is explicitly not delivery."
  [job-id caller result]
  (let [caller (some-> caller str str/trim)
        job (get-invoke-job job-id)
        status-url (str "/api/alpha/invoke/jobs/" job-id)]
    (cond
      (inbox-agent? caller)
      (let [bell-job-id (get-in job [:auto-bellback :bell-job-id])
            inbox-path (some-> bell-job-id get-invoke-job :inbox-path)]
        (record-invoke-job-delivery-by-job-id!
         job-id
         {:surface "inbox"
          :destination (or inbox-path status-url)
          :delivered? (boolean inbox-path)
          :note (cond
                  inbox-path "bell-job-ready-inbox"
                  bell-job-id "bell-job-inbox-write-missing"
                  :else "bell-job-inbox-delivery-not-created")}))

      (reg/get-agent caller)
      (record-invoke-job-delivery-by-job-id!
       job-id
       {:surface "bell"
        :destination (str "caller " caller " via " status-url)
        :delivered? true
        :note (if (:ok result) "bell-job-ready" "bell-job-error")})

      :else
      (record-invoke-job-delivery-by-job-id!
       job-id
       {:surface "poll"
        :destination status-url
        :delivered? false
        :note "caller-not-a-registered-seat"}))))

(defn- invoke-job-public-view
  [job]
  ;; :result is the complete reply (capped at 8000 at finalize) and is what
  ;; downstream contract parsers must read; :result-summary is a 220-char
  ;; whitespace-collapsed list-view digest and truncates structured payloads
  ;; (attempt-051 feature-card incident, 2026-07-25).
  (let [activity (when (= "running" (:state job))
                   (some-> (reg/get-agent (str (:agent-id job)))
                           :agent/invoke-activity str not-empty))
        view
        (select-keys job [:job-id :agent-id :caller :surface :harness :mode :state
                          :created-at :started-at :finished-at
                          :terminal-code :terminal-message :failure-kind
                          :session-id :trace-id :invocation/model
                          :result :result-summary :artifact-ref
                          :usage :total-cost-usd
                          :execution :auto-bellback :delivery :note? :note-delivery
                          ;; D13 review: a rolling-expiry tombstone must SAY so.
                          ;; Without this the compacted job's :result nil is
                          ;; indistinguishable from a job that never produced one.
                          :events-trimmed
                          :trace/delivery-observation :events])
        view (cond-> view activity (assoc :invoke-activity activity))]
    (if (and (terminal-invoke-state? (:state job))
             (= "pending" (get-in job [:delivery :status])))
      (assoc view :state "delivering")
      view)))

(defn fail-orphaned-invoke-job!
  "Fail the invoke job a processor-less turn-queue entry stood for. Such an
   entry was restored after a restart; the job it stood for never started,
   and nothing else would ever move it out of `queued`. No-op for an entry
   whose id names no open job (REPL turns, compactions, pre-2026-10-17 bells
   enqueued under a random id)."
  [entry]
  (let [job-id (some-> (:id entry) str)
        job (when job-id (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id]))]
    (when (contains? #{"queued" "activating" "running"} (str (:state job)))
      (finalize-invoke-job! job-id "failed" "turn-lost-on-restart"
                            "queued turn's processor did not survive a restart"
                            {:ok false} nil)
      job-id)))

(turn-queue/set-orphan-handler! #'fail-orphaned-invoke-job!)

(defn- get-invoke-job
  [job-id]
  (ensure-invoke-jobs-ledger!)
  (get-in @!invoke-jobs-ledger [:jobs (str job-id)]))

(defn- recent-invoke-jobs
  "Newest LIMIT jobs, newest first. With AGENT-ID, the newest LIMIT jobs OF
   THAT AGENT: the unfiltered window is shared by every seat, and once the
   象/馬 reading jobs ran at one a minute a codex-68 bell fell out of a
   10-job window before it started, so the operator's follow-mode never saw
   it run (2026-10-19)."
  ([limit] (recent-invoke-jobs limit nil))
  ([limit agent-id]
   (ensure-invoke-jobs-ledger!)
   (let [ledger @!invoke-jobs-ledger
         aid (some-> agent-id str str/trim not-empty)
         jobs (->> (:job-order ledger)
                   (map #(get-in ledger [:jobs %]))
                   (remove nil?))
         jobs (if aid
                (filter #(= aid (str (:agent-id %))) jobs)
                jobs)]
     (reverse (take-last (max 1 (int limit)) jobs)))))

(defn- ms-setting
  "Raw millisecond setting for NAME: a System property first (settable on a
   live JVM over Drawbridge, which env vars are not), then the process env.
   Returns ::unset when neither is present or parseable."
  [name]
  (try
    (let [raw (or (System/getProperty name) (System/getenv name))]
      (if (or (nil? raw) (str/blank? (str/trim raw)))
        ::unset
        (long (Long/parseLong (str/trim raw)))))
    (catch Exception _ ::unset)))

(defn- parse-env-ms
  "Parse a millisecond duration from NAME, falling back to DEFAULT."
  [name default]
  (let [v (ms-setting name)]
    (if (= ::unset v) default v)))

(def ^:private default-job-cap-ms
  "Soft cap: jobs running longer than this enter the 'overrun' state.
   The lane keeps executing (supervised); this is NOT a terminal state.
   2026-08-12 (Joe): raised 35min -> 24h — if a codex job needs the
   time, it can have it. The 35-min label produced a false-death
   misread (mining slice 3: supervisor dispatched recovery against a
   live job). FUTON3C_JOB_CAP_MS still overrides."
  (* 24 60 60 1000))

(defn job-cap-ms
  "Current job cap in ms. Overridable via FUTON3C_JOB_CAP_MS."
  []
  (parse-env-ms "FUTON3C_JOB_CAP_MS" default-job-cap-ms))

(defn job-ceiling-ms
  "Hard ceiling in ms, or nil for no wall-clock ceiling (the default).

   Wall clock is an SLA signal, not evidence of stuckness. A bell that is
   still streaming events is working, and force-terminating it discards work
   the supervisor could have harvested — the failure this cap has produced
   repeatedly (README-agency-cap.md). A turn now ends on explicit cancel,
   confirmed process death, or an operator-configured ceiling; not on a clock.

   Set FUTON3C_JOB_CEILING_MS (System property or env) to restore a hard
   ceiling. 0 or a negative value means the same as unset: no ceiling."
  []
  (let [v (ms-setting "FUTON3C_JOB_CEILING_MS")]
    (when (and (not= ::unset v) (pos? v))
      v)))

(defn- mark-invoke-job-overrun!
  "Atomically move JOB-ID from running to overrun. Returns true only to the
   caller that won the transition."
  [job-id timeout-ms]
  (let [transitioned? (atom false)]
    (update-invoke-jobs-ledger!
     (fn [ledger]
       (if-let [job (get-in ledger [:jobs job-id])]
         (if (= "running" (str (:state job)))
           (do
             (reset! transitioned? true)
             (assoc-in ledger [:jobs job-id]
                       (-> job
                           (assoc :state "overrun"
                                  :overrun-at (str (Instant/now)))
                           (append-job-event "overrun"
                                             {:code "job-timeout-exceeded"
                                              :timeout-ms timeout-ms}))))
           ledger)
         ledger)))
    @transitioned?))

;; Keep the old const for backward compatibility.
(def ^:const stale-job-threshold-ms default-job-cap-ms)

;; Worker thread tracking for ceiling enforcement. Maps job-id -> {:thread Thread :future Future}.
(defonce ^:private !job-workers (atom {}))

(defn- register-job-worker!
  "Track the worker thread/future for JOB-ID so the ceiling reaper can interrupt it."
  [job-id thread future]
  (swap! !job-workers assoc job-id {:thread thread :future future}))

(defn- unregister-job-worker!
  [job-id]
  (swap! !job-workers dissoc job-id))

(defn- interrupt-job-worker!
  "Interrupt the worker thread for JOB-ID if tracked. Returns true if interrupted."
  [job-id]
  (when-let [{:keys [thread future]} (get @!job-workers job-id)]
    (swap! !job-workers dissoc job-id)
    (try
      (when future (future-cancel future))
      (catch Throwable _))
    (try
      (when thread (.interrupt thread))
      (catch Throwable _))
    true))

(defn- ceiling-timeout-message
  [ceiling-ms]
  (str "Turn terminated at the hard job ceiling after " ceiling-ms "ms"))

(defn- finalize-job-at-ceiling!
  "Try the single terminal transition for JOB-ID, then interrupt its worker.
   Returns true only when this caller won finalization."
  [job-id ceiling-ms]
  (let [message (ceiling-timeout-message ceiling-ms)
        result {:ok false
                :error {:error/code :timeout
                        :error/message message}}]
    (when (finalize-invoke-job! job-id "timeout" "job-ceiling-exceeded"
                                message result nil)
      (interrupt-job-worker! job-id)
      (when-let [agent-id (:agent-id (get-invoke-job job-id))]
        (try (reg/mark-agent-idle! (str agent-id)) (catch Throwable _)))
      true)))

(def ^:private default-async-invoke-timeout-ms
  (* 60 60 1000))

(defn- supervise-invoke-future!
  "Run INVOKE-FN once and supervise its future for a durable async job.

   This is the sole lifecycle authority for an async turn. Inner layers (WS
   invoke, the registry deadline, the codex process adapter) must not
   independently destroy the worker — an inner kill is what made every
   previous ceiling raise ineffective (README-agency-cap.md).

   The soft cap is observational: the job becomes 'overrun', the same future
   stays authoritative, and a late result finalizes normally. Termination is
   terminal only when an operator has configured a ceiling; then exactly one
   finalizer wins and the worker is interrupted."
  [job-id timeout-ms invoke-fn]
  (let [soft-ms (long (or (when (and timeout-ms (pos? (long timeout-ms)))
                            timeout-ms)
                          default-async-invoke-timeout-ms))
        ceiling-ms (job-ceiling-ms)
        started-ms (System/currentTimeMillis)
        worker-thread (promise)
        turn-future (future
                      (deliver worker-thread (Thread/currentThread))
                      (invoke-fn))]
    (register-job-worker! job-id (deref worker-thread 1000 nil) turn-future)
    (let [initial-wait-ms (max 1 (if ceiling-ms (min soft-ms ceiling-ms) soft-ms))
          initial-result (deref turn-future initial-wait-ms ::invoke-overrun)]
      (if (not= ::invoke-overrun initial-result)
        initial-result
        (do
          ;; Checkpoint, not a verdict. The reaper marks the same transition
          ;; from the cap side, so a caller passing a long timeout still gets
          ;; an 'overrun' event on the ledger at the cap.
          (mark-invoke-job-overrun! job-id soft-ms)
          (if-not ceiling-ms
            ;; No ceiling: the worker remains authoritative until it finishes,
            ;; is cancelled (POST .../cancel), or its process dies. Silence is
            ;; an alert — the job sits visibly in 'overrun' — never a kill.
            @turn-future
            (let [elapsed-ms (- (System/currentTimeMillis) started-ms)
                  remaining-ms (max 0 (- ceiling-ms elapsed-ms))
                  late-result (if (pos? remaining-ms)
                                (deref turn-future remaining-ms ::invoke-ceiling)
                                ::invoke-ceiling)]
              (if (not= ::invoke-ceiling late-result)
                late-result
                (let [message (ceiling-timeout-message ceiling-ms)]
                  (finalize-job-at-ceiling! job-id ceiling-ms)
                  {:ok false
                   :error {:error/code :timeout
                           :error/message message}
                   :job-id job-id
                   :overrun true
                   :ceiling-ms ceiling-ms})))))))))

(defn reap-stale-invoke-jobs!
  "Transition running jobs past the cap to 'overrun' (non-terminal, supervised).
   Force-terminate overrun jobs past the ceiling to 'timeout' (terminal) —
   only when an operator has configured a ceiling; by default overrun jobs are
   left alone to finish, and are ended by cancel rather than by clock.
   Returns the count of jobs transitioned."
  ([] (reap-stale-invoke-jobs! (job-cap-ms)))
  ([threshold-ms]
   (ensure-invoke-jobs-ledger!)
   (let [ceiling-ms (job-ceiling-ms)
         now-ms (System/currentTimeMillis)
         transitioned (atom 0)]
     (doseq [[jid job] (:jobs @!invoke-jobs-ledger)]
       (let [started (:started-at job)
             age-ms (when (string? started)
                      (try
                        (- now-ms (.toEpochMilli (Instant/parse started)))
                        (catch Exception _ nil)))]
         (cond
           (and (= "running" (str (:state job)))
                (some? age-ms) (> age-ms threshold-ms))
           (when (mark-invoke-job-overrun! jid threshold-ms)
             (swap! transitioned inc))

           (and (some? ceiling-ms)
                (= "overrun" (str (:state job)))
                (some? age-ms) (> age-ms ceiling-ms))
           (when (finalize-job-at-ceiling! jid ceiling-ms)
             (swap! transitioned inc)))))
     (let [n @transitioned]
       (when (pos? n)
         (println (str "[invoke-jobs] Transitioned " n " stale/overrun job(s)"))
         (flush))
       n))))

#_{:clj-kondo/ignore [:unused-private-var]}
(defonce ^:private !stale-job-reaper
  (let [running (atom true)
        thread (Thread.
                (fn []
                  (while @running
                    (try
                      (Thread/sleep 300000) ;; 5 minutes
                      (reap-stale-invoke-jobs!)
                      (catch InterruptedException _
                        (reset! running false))
                      (catch Throwable t
                        (println (str "[invoke-jobs] Reaper error: " (.getMessage t)))
                        (flush)))))
                "invoke-job-reaper")]
    (.setDaemon thread true)
    (.start thread)
    {:stop (fn [] (reset! running false) (.interrupt thread))}))

(defn- parse-keyword
  "Parse an API parameter into a keyword (accepts optional leading :)."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (let [v (str/trim s)
          raw (if (str/starts-with? v ":") (subs v 1) v)]
      (when (seq raw)
        (keyword raw)))))

(defn- parse-tags
  "Parse comma-separated tag list to vector of keywords."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (->> (str/split s #",")
         (map str/trim)
         (remove str/blank?)
         (map parse-keyword)
         (remove nil?)
         vec)))

(defn- parse-subject
  "Parse subject params into ArtifactRef."
  [params]
  (let [subject-type (parse-keyword (get params "subject-type"))
        subject-id (get params "subject-id")]
    (when (and subject-type (string? subject-id) (not (str/blank? subject-id)))
      {:ref/type subject-type
       :ref/id (str subject-id)})))

(defn- default-evidence-since
  "Default lower bound for broad evidence pages.
   Session/pattern-specific views keep exact history; unfiltered latest pages
   should never force the backing store into a full chronological scan."
  []
  (str (.minusSeconds (Instant/now) (* 48 60 60))))

(defn- evidence-store-for-config
  "Resolve configured evidence store from runtime config."
  [config]
  (or (:evidence-store config)
      (get-in config [:registry :peripheral-config :evidence-store])))

(defn- test-registry-store-for-config
  "The registry has its own local authority; general evidence never enters
  these handlers."
  [config]
  (registry-store/open config))

(defn- local-store-refusal [throwable fallback]
  (let [{:keys [reason path]} (ex-data throwable)]
    (if (= :local-store-unavailable reason)
      {:record/type :test-registry/refusal
       :reason :local-store-unavailable
       :details {:path path :message (.getMessage throwable)}}
      {:record/type :test-registry/refusal
       :reason fallback
       :details {:message (.getMessage throwable)}})))

(def ^:private default-test-registry-root
  (or (System/getenv "FUTON3C_ROOT")
      (str (System/getProperty "user.home") "/code/futon3c")))
(def ^:private test-registry-report-cache-ms 30000)
(defonce ^:private test-registry-report-cache (atom nil))

(declare parse-json-map)

(defn- test-registry-validation-options
  "Bind validation reads to this server's evidence store and canonical ledgers."
  [config]
  (let [root (io/file (or (:test-registry-root config)
                          default-test-registry-root))]
    {:backend (test-registry-store-for-config config)
     :index-file (str (io/file root "data/test-registry-validation/subjects.ednlog"))
     :queue-file (str (io/file root "data/test-registry-validation/revalidation.ednlog"))}))

(defn- test-registry-report-signature [{:keys [backend index-file queue-file]}]
  [(System/identityHashCode backend)
   (mapv (fn [path]
           (let [file (io/file path)]
             [path (when (.isFile file) (.lastModified file)) (.length file)]))
         [index-file queue-file])])

(defn- cached-test-registry-report! [config]
  (let [options (test-registry-validation-options config)
        signature (test-registry-report-signature options)
        now (System/currentTimeMillis)
        cached @test-registry-report-cache]
    (if (and (= signature (:signature cached))
             (< (- now (:stored-at-ms cached)) test-registry-report-cache-ms))
      (:report cached)
      (let [report! (requiring-resolve 'futon3c.test-registry.validation/report!)
            report (report! options)]
        (reset! test-registry-report-cache
                {:signature signature :stored-at-ms now :report report})
        report))))

(defn handle-test-registry-check
  "POST /api/alpha/test-registry/check — read one existing warrant."
  [request config]
  (if-let [payload (parse-json-map (read-body request))]
    (try
      (let [check! (requiring-resolve 'futon3c.test-registry/check-record!)
            result (check! (test-registry-store-for-config config)
                           (select-keys payload [:entry-id :repo-root :changed-paths]))]
        ;; The evidence lookup route exposes the mint-time payload, including
        ;; its recorded :warrant?.  This route answers a different question:
        ;; whether that warrant still holds after re-hashing now.  Nest the
        ;; authority's result unchanged so clients cannot confuse the two.
        (json-response
         200
         {:check result
          :meaning (str "validity-now, not the recorded mint verdict. "
                        "Uncommitted drift usually means a lane is mid-edit; "
                        "wait, do not re-dispatch.")}))
      (catch Throwable throwable
        (json-response 500 (local-store-refusal throwable :check-endpoint-failed))))
    (json-response 400 {:record/type :test-registry/refusal
                        :reason :invalid-json})))

(defn handle-test-registry-currency
  "POST /api/alpha/test-registry/currency — is this run record still current,
  WITHOUT warrant semantics: a record whose tests failed can be shown
  unchanged (returns its recorded results/outcomes) so a consumer can skip
  rerunning an unchanged failing file. Mirrors /check's shape; never answers
  the warrant question."
  [request config]
  (if-let [payload (parse-json-map (read-body request))]
    (try
      (let [request (select-keys payload [:entry-id :repo-root :changed-paths])
            currency! (requiring-resolve 'futon3c.test-registry/check-currency!)
            evidence! (requiring-resolve
                       'futon3c.file-change.hygiene-delivery/currency-evidence)
            result (currency! (test-registry-store-for-config config) request)
            handoff (evidence! request result)]
        (json-response
         200
         {:currency result
          :hygiene/handoff handoff
          :meaning (str "recorded inputs unchanged, not the run's verdict; "
                        ":current? true with :results is a skip-rerun answer, "
                        "never a warrant.")}))
      (catch Throwable throwable
        (json-response 500 (local-store-refusal throwable :currency-endpoint-failed))))
    (json-response 400 {:record/type :test-registry/refusal
                        :reason :invalid-json})))

(defn handle-test-registry-latest
  "GET /api/alpha/test-registry/latest?namespace=<ns>[&limit=<n>] — which record
  covers a namespace (AR-42); or ?command=<edn vector> — which record covers an
  exact logical command (a gate run — bb, sh, lake build — names no -n
  namespace, so without this it is never lookupable).

  A question the registry could not be asked before: /check answers whether a
  record it is GIVEN still holds, so a consumer needed the entry id already.
  This returns the newest :run record for the namespace or command REGARDLESS of
  :warrant?, because a lookup that returned only warranted runs would let a
  later failing run hide behind an earlier green one.

  It names the record; it does not judge it. The body carries the entry id and
  not the record, so the consumer reads the record through the evidence API and
  verifies its digest itself rather than trusting this re-encoding — futon2's
  :C8 observation class does exactly that. An absent run is 200 with
  :found false and a typed reason, because a read that establishes absence
  succeeded; only a malformed request is 4xx."
  [request config]
  (try
    (let [params (parse-query-params request)
          raw-command (get params "command")
          command (when (seq (str raw-command))
                    (try (edn/read-string raw-command)
                         (catch Exception _ ::invalid-command)))]
      (if (= ::invalid-command command)
        (json-response 400 {:record/type "test-registry/refusal"
                            :reason "invalid-command"})
        (let [namespace (get params "namespace")]
          (if (and (nil? command) (str/blank? (str namespace)))
            ;; No lookup key at all is malformed, not absent (matches
            ;; futon3c.test-registry/latest-run-for-namespace's
            ;; :namespace-required refusal).
            (json-response 400 {:record/type "test-registry/refusal"
                                :reason "namespace-required"})
            (let [backend (test-registry-store-for-config config)
                  result (if command
                           (registry-sqlite/latest-run-for-command backend command)
                           (registry-sqlite/latest-run-for-namespace
                            backend namespace))]
              (cond
                (nil? result)
                (json-response 200 {:latest {:found false
                                             :reason (if command
                                                       "no-run-for-command"
                                                       "no-run-for-namespace")}})

                :else
                (let [payload (some-> result :evidence/body :payload-edn edn/read-string)]
                  (json-response 200 {:latest {:found true
                                               :entry-id (:evidence/id result)
                                               :ran-at (:ran-at payload)}}))))))))
    (catch Throwable throwable
      (json-response 500 (local-store-refusal throwable :latest-endpoint-failed)))))

(defn handle-test-registry-current
  "GET /api/alpha/test-registry/current — answer canonical local currentness,
  requesting a background rerun only for stale or absent warrants."
  [request config]
  (let [params (parse-query-params request)
        namespace (get params "namespace")
        repo (get params "repo")]
    (if-not (and (string? namespace) (not (str/blank? namespace))
                 (#{"futon2" "futon3c"} repo))
      (json-response 400 {:record/type :test-registry/refusal
                          :reason :invalid-current-warrant-request
                          :details {:required {:namespace :nonblank-string
                                               :repo ["futon2" "futon3c"]}}})
      (try
        (let [path (:path (test-registry-store-for-config config))
              operation (:current-or-request (registry-local-port/implementation path))]
          (json-response 200 {:current (operation {:namespace namespace :repo repo})}))
        (catch Throwable throwable
          (json-response 500 (local-store-refusal throwable :current-endpoint-failed)))))))

(defn handle-test-registry-run
  "POST /api/alpha/test-registry/run — register a mechanical test run.
  The registry executes the command itself (register-run! sets :warrant?
  from the run it actually performed), so the body names what to run,
  never what happened: any caller-supplied outcome key is refused."
  [request config]
  (if-let [payload (parse-json-map (read-body request))]
    (if (some #(contains? payload %) [:warrant? :results :outcome :exit :status])
      (json-response 400 {:record/type :test-registry/refusal
                          :reason :caller-supplied-outcome-refused})
      (let [spec (select-keys payload [:repo-root :command :author :artifact-dir
                                       :code-paths :test-paths])]
        (if (and (string? (:repo-root spec)) (not (str/blank? (:repo-root spec)))
                 (vector? (:command spec)) (seq (:command spec))
                 (string? (:author spec)) (not (str/blank? (:author spec)))
                 (string? (:artifact-dir spec)) (not (str/blank? (:artifact-dir spec))))
          (try
            (let [register! (requiring-resolve 'futon3c.test-registry/register-run!)
                  record (register! (test-registry-store-for-config config) spec)]
              (json-response 200 {:evidence/id (:evidence/id record)
                                  :warrant? (boolean (get-in record [:payload :warrant?]))
                                  :postcheck (get-in record [:payload :postcheck])
                                  :record record}))
            (catch clojure.lang.ExceptionInfo throwable
              (let [data (ex-data throwable)]
                (if (= :test-registry/refusal (:record/type data))
                  (json-response 200 data)
                  (json-response 500 {:record/type :test-registry/refusal
                                      :reason :run-endpoint-failed
                                      :details {:message (.getMessage throwable)}}))))
            (catch Throwable throwable
              (json-response 500 (local-store-refusal throwable :run-endpoint-failed))))
          (json-response 400 {:record/type :test-registry/refusal
                              :reason :run-spec-invalid
                              :details {:required [:repo-root :command :author :artifact-dir]}}))))
    (json-response 400 {:record/type :test-registry/refusal
                        :reason :invalid-json})))

(defn handle-test-registry-report
  "GET /api/alpha/test-registry/report — conformance over default bindings."
  [_request config]
  (try
    (json-response 200 (cached-test-registry-report! config))
    (catch Throwable throwable
      (json-response 500 {:record/type :test-registry.validation/refusal
                          :reason :report-endpoint-failed
                          :details {:message (.getMessage throwable)}}))))

(defn- expected-http-kit-shutdown-close?
  "True when `http-kit` accept-loop emitted an expected close exception while stopping."
  [msg ex]
  (and (= "accept incoming request" msg)
       (or (instance? ClosedChannelException ex)
           (instance? ClosedSelectorException ex)
           (instance? AsynchronousCloseException ex))))

(defn- expected-http-kit-submit-after-stop?
  "True when `http-kit` tried to hand work to its request executor after stop began."
  [msg ex]
  (and (instance? RejectedExecutionException ex)
       (boolean
        (#{"failed to submit task to executor service"
           "increase :queue-size if this happens often"}
         msg))))

(defn- expected-http-kit-stop-race?
  "True when `http-kit` stop hit the known JDK selector close race (NPE in removeKey)."
  [ex]
  (and (instance? NullPointerException ex)
       (let [msg (some-> ex .getMessage)
             top (first (.getStackTrace ex))]
         (and (some? top)
              (= "java.nio.channels.spi.AbstractSelectableChannel" (.getClassName ^StackTraceElement top))
              (= "removeKey" (.getMethodName ^StackTraceElement top))
              (or (nil? msg)
                  (str/includes? msg "this.keys"))))))

(defn- suppress-http-kit-error?
  "True when `http-kit` emitted a known shutdown-only race after stop began."
  [status msg ex]
  (and (not= :running status)
       (or (expected-http-kit-shutdown-close? msg ex)
           (expected-http-kit-submit-after-stop? msg ex))))

(defn- make-http-kit-error-logger
  "Create an error logger that suppresses expected shutdown close races only."
  [!server]
  (fn [msg ex]
    (let [status (some-> @!server hk/server-status)
          suppress? (suppress-http-kit-error? status msg ex)]
      (when-not suppress?
        (.log ContextLogger/ERROR_PRINTER msg ex)))))

(defn- normalize-artifact-ref
  "Normalize subject map (string or keyword :ref/type accepted)."
  [subject]
  (when (map? subject)
    (let [subject-type (or (parse-keyword (get subject :ref/type))
                           (parse-keyword (get subject "ref/type")))
          subject-id (or (get subject :ref/id)
                         (get subject "ref/id"))]
      (when (and subject-type (some? subject-id) (not (str/blank? (str subject-id))))
        {:ref/type subject-type
         :ref/id (str subject-id)}))))

(defn- normalize-tags
  "Normalize vector/list of tags to keyword vector."
  [tags]
  (when (coll? tags)
    (->> tags
         (map #(cond
                 (keyword? %) %
                 (string? %) (parse-keyword %)
                 :else nil))
         (remove nil?)
         vec)))

(defn- non-blank-string
  "Return trimmed string when non-blank; otherwise nil."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (str/trim s)))

;; =============================================================================
;; Route handlers
;; =============================================================================

(defn- live-registry
  "Build a registry that merges the static config snapshot with live-registered agents.
   HTTP-registered and federated agents appear in the live registry atom but not
   in the startup config snapshot. Merge ensures dispatch can reach them."
  [config]
  (let [static-reg (:registry config)
        live-status (reg/registry-status)
        live-agents (into {}
                         (map (fn [[id {:keys [capabilities type]}]]
                                [id (cond-> {:capabilities (vec capabilities)}
                                      (some? type) (assoc :type type))]))
                         (:agents live-status))
        merged-agents (merge (:agents static-reg) live-agents)]
    (assoc static-reg :agents merged-agents)))

(defn- handle-dispatch
  "POST /dispatch — parse JSON body, classify message, dispatch to agent.
   Returns 200 + DispatchReceipt JSON or error status + SocialError JSON.
   Uses live registry (merged with config snapshot) so federated agents are reachable."
  [request config]
  (let [body (read-body request)
        parsed (proto/parse-dispatch-request (or body ""))]
    (if (error? parsed)
      (error-response parsed)
      (let [classified (mode/classify parsed (:patterns config))
            registry (live-registry config)]
        (if (error? classified)
          (error-response classified)
          (let [result (dispatch/dispatch classified registry)]
            (if (error? result)
              (error-response result)
              (json-response 200 (proto/render-receipt result)))))))))

(defn- handle-presence
  "POST /presence — parse JSON body, verify agent presence via S-presence.
   Returns 200 + PresenceRecord JSON or error status + SocialError JSON.
   Uses live registry so federated agents are verifiable."
  [request config]
  (let [body (read-body request)
        parsed (proto/parse-presence-request (or body ""))]
    (if (error? parsed)
      (error-response parsed)
      (let [result (presence/verify parsed (live-registry config))]
        (if (error? result)
          (error-response result)
          (json-response 200 (proto/render-ws-frame result)))))))

(defn- handle-get-session
  "GET /session/:id — retrieve session by ID from persist store.
   Returns 200 + SessionRecord JSON or 404."
  [request _config]
  (let [uri (:uri request)
        session-id (when (str/starts-with? (str uri) "/session/")
                     (subs uri (count "/session/")))]
    (if (or (nil? session-id) (str/blank? session-id))
      (json-response 400 {"error" true
                          "code" "invalid-request"
                          "message" "Missing session ID in path"})
      (let [result (persist/get-session session-id)]
        (if (error? result)
          (error-response result)
          (json-response 200
            {"session_id" (:session/id result)
             "agent_id" (when-let [aid (:session/agent-id result)]
                          {"value" (:id/value aid)
                           "type" (name (:id/type aid))})
             "state" (:session/state result)
             "at" (str (:session/at result))}))))))

(defn- bridge-health-file
  "Path to the ngircd bridge health JSON file."
  []
  (let [runtime-dir (or (System/getenv "XDG_RUNTIME_DIR") "/tmp")]
    (io/file runtime-dir "ngircd-bridge-health.json")))

(defn- read-bridge-health
  "Read the ngircd bridge health file. Returns a map with at minimum
   {:status \"ok\"|\"stale\"|\"absent\"|\"error\"}."
  []
  (let [f (bridge-health-file)]
    (if (.exists f)
      (try
        (let [data (json/parse-string (slurp f) true)
              updated-at (:updated_at data)
              age-seconds (when updated-at
                            (try
                              (.getSeconds
                                (java.time.Duration/between
                                  (Instant/parse updated-at)
                                  (Instant/now)))
                              (catch Exception _ nil)))
              stale? (or (nil? age-seconds) (> age-seconds 90))]
          (assoc data
                 :status (if stale? "stale" "ok")
                 :stale stale?
                 :age_seconds age-seconds))
        (catch Exception e
          {"status" "error" "error" (.getMessage e)}))
      {"status" "absent"})))

(defn- handle-health
  "GET /health — return agent + session counts, uptime, bridge health.
   Reads both live registry and config snapshot, reports the larger agent count.
   Live registry reflects HTTP-registered and federated agents;
   config snapshot reflects agents wired at startup.
   (Evidence total-count removed 2026-07-04 — unbounded XTDB scan, futon1a#5.)"
  [config started-at]
  (let [now (Instant/now)
        uptime-seconds (max 0 (.getSeconds (java.time.Duration/between started-at now)))
        live-status (reg/registry-status)
        live-count (:count live-status)
        config-count (count (get-in config [:registry :agents]))
        inbox-health (inbox-health-summary (:agents live-status))
        agent-summary (into {}
                            (map (fn [[id info]]
                                   [id {:type (:type info)
                                        :last-active (:last-active info)
                                        :capabilities (:capabilities info)
                                        :invoke-route (:invoke-route info)
                                        :invoke-ready? (:invoke-ready? info)}]))
                            (:agents live-status))
        ;; NOTE (futon1a#5, 2026-07-04): /health no longer reports a total evidence
        ;; count. `count* {}` is an UNBOUNDED full-store XTDB count (O(store)); on the
        ;; grown store it blew the 15s query-timeout, and /health is polled often
        ;; (liveness), so it flooded WARNs and blocked agent attach. The stat had NO
        ;; consumer and always degraded to -1 anyway. If store-size observability is
        ;; wanted later, add a cheap maintained/estimated counter as its own signal —
        ;; do NOT full-scan on a hot health poll. (Prior comment here noted the same
        ;; class of bug for the earlier future-based path; count* didn't go far enough.)
        irc-send-base (some-> (:irc-send-base config) str str/trim not-empty)
        irc-relay-configured? (fn? (:irc-send-fn config))
        queue-hardening (agency-invariants/queue-hardening-status)
        ;; Cheap JVM memory readout. O(1) MXBean reads, no store access -- see
        ;; the count* note above for why anything unbounded must not live on
        ;; this hot path.
        ;;
        ;; On 2026-09-07 this JVM silently consumed 4095 MB of its 4096 MB
        ;; direct-buffer limit over 8.8 days (Arrow/Netty; two forced GCs
        ;; reclaimed nothing). The first symptom anyone saw was the
        ;; jit-all-open-v3 campaign halting twice, once through a
        ;; JsonParseException on "Cannot reserve 309 bytes of direct buffer
        ;; memory" reaching a JSON reader. Nothing surfaced the exhaustion
        ;; itself, so it was diagnosed backwards from the crash. This makes the
        ;; number readable before it becomes an outage.
        direct-pool (first (filter #(= "direct" (.getName ^java.lang.management.BufferPoolMXBean %))
                                   (java.lang.management.ManagementFactory/getPlatformMXBeans
                                    java.lang.management.BufferPoolMXBean)))
        heap (.getHeapMemoryUsage (java.lang.management.ManagementFactory/getMemoryMXBean))
        mb (fn [^long b] (long (/ b 1048576)))
        jvm {"direct-used-mb" (when direct-pool (mb (.getMemoryUsed ^java.lang.management.BufferPoolMXBean direct-pool)))
             "direct-count" (when direct-pool (.getCount ^java.lang.management.BufferPoolMXBean direct-pool))
             ;; jdk.internal.misc.VM/maxDirectMemory is not reachable from
             ;; application code here, so read the cap the JVM was actually
             ;; started with (e.g. "-XX:MaxDirectMemorySize=4g"). O(1) and
             ;; always available.
             "direct-max-mb"
             (some->> (.getInputArguments
                       (java.lang.management.ManagementFactory/getRuntimeMXBean))
                      (keep (fn [a]
                              (when-let [[_ n u] (re-find #"-XX:MaxDirectMemorySize=(\d+)([kKmMgG]?)" a)]
                                (let [v (parse-long n)]
                                  (case (str/lower-case (or u ""))
                                    "g" (* v 1024)
                                    "k" (long (/ v 1024))
                                    v)))))
                      first)
             "heap-used-mb" (mb (.getUsed heap))
             "heap-max-mb" (mb (.getMax heap))
             "uptime-seconds" uptime-seconds}
        bridge (read-bridge-health)]
    (json-response 200 {"status" "ok"
                         "agents" (max live-count config-count)
                         "sessions" (count (persist/list-sessions {}))
                         "agent-summary" agent-summary
                         "irc-relay-configured" irc-relay-configured?
                         "irc-send-base" irc-send-base
                         "queue-hardening" queue-hardening
                         "agency-file-corruption" (agency-atomic-file/stats)
                         "jvm" jvm
                         "unconsumed-count" (:unconsumed-count inbox-health)
                         "oldest-unconsumed-age-ms" (:oldest-unconsumed-age-ms inbox-health)
                         "oldest-unconsumed-agent-id" (:oldest-unconsumed-agent-id inbox-health)
                         "started-at" (str started-at)
                         "uptime-seconds" uptime-seconds
                         "bridge" bridge})))

(defn- handle-encyclopedia-corpuses
  "GET /fulab/encyclopedia/corpuses — list available corpuses."
  [config]
  (json-response 200 {:ok true
                      :corpuses (enc/list-corpuses (encyclopedia-opts config))}))

(defn- handle-encyclopedia-entries
  "GET /fulab/encyclopedia/:corpus/entries — list paginated entry summaries."
  [request config corpus-name]
  (let [params (parse-query-params request)
        limit (enc/parse-int (get params "limit") 100)
        offset (enc/parse-int (get params "offset") 0)
        opts (encyclopedia-opts config)]
    (if-let [page (enc/page-entries opts corpus-name limit offset)]
      (json-response 200 (assoc page :ok true))
      (json-response 404 {:ok false :err "corpus-not-found" :corpus corpus-name}))))

(defn- handle-encyclopedia-entry
  "GET /fulab/encyclopedia/:corpus/entry/:id — fetch full entry."
  [config corpus-name entry-id]
  (let [opts (encyclopedia-opts config)]
    (if-let [entry (enc/find-entry opts corpus-name entry-id)]
      (json-response 200 {:ok true :entry entry})
      (json-response 404 {:ok false
                          :err "entry-not-found"
                          :corpus corpus-name
                          :entry-id entry-id}))))

(defn- handle-evidence-query
  "GET /api/alpha/evidence — query evidence entries."
  [request config]
  (let [params (parse-query-params request)
        limit (or (parse-int (get params "limit")) 100)
        subject (parse-subject params)
        evidence-type (parse-keyword (get params "type"))
        claim-type (parse-keyword (get params "claim-type"))
        include-ephemeral? (parse-bool (get params "include-ephemeral?"))
        pattern-id (parse-keyword (get params "pattern-id"))
        tags (parse-tags (get params "tag"))
        author (non-blank-string (get params "author"))
        session-id (non-blank-string (get params "session-id"))
        explicit-since (get params "since")
        explicit-before (get params "before")
        broad-page? (and (nil? explicit-since)
                         (nil? explicit-before)
                         (nil? session-id)
                         (nil? pattern-id))
        query (cond-> {}
                subject (assoc :query/subject subject)
                evidence-type (assoc :query/type evidence-type)
                claim-type (assoc :query/claim-type claim-type)
                author (assoc :query/author author)
                session-id (assoc :query/session-id session-id)
                pattern-id (assoc :query/pattern-id pattern-id)
                (or explicit-since broad-page?)
                (assoc :query/since (or explicit-since (default-evidence-since)))
                explicit-before
                (assoc :query/before explicit-before)
                (some? include-ephemeral?)
                (assoc :query/include-ephemeral? include-ephemeral?)
                (seq tags) (assoc :query/tags tags))
        backend-query (cond-> query
                        (and (int? limit)
                             (pos? limit))
                        (assoc :query/limit limit))
        evidence-store (evidence-store-for-config config)
        entries (cond->> (estore/query* evidence-store backend-query)
                  true
                  (filter (fn [entry]
                            (and
                             (or (nil? author)
                                 (= author (:evidence/author entry)))
                             (or (nil? session-id)
                                 (= session-id (:evidence/session-id entry)))
                             (or (nil? pattern-id)
                                 (= pattern-id (:evidence/pattern-id entry))))))
                  (and (int? limit) (pos? limit))
                  (take limit)
                  true
                  vec)
        ;; Stamp every default this read applied (AR-43): a broad page with no
        ;; explicit since/before is silently bounded to the newest 48h, and a
        ;; 200 that does not SAY so reads as a complete empty result.
        defaulted? broad-page?
        applied-since (or explicit-since (when broad-page? (default-evidence-since)))]
    (json-response 200 {:ok true
                        :count (count entries)
                        :count-post-window? (or defaulted? (some? explicit-since) (some? explicit-before))
                        :window {:since applied-since
                                 :before explicit-before
                                 :defaulted? defaulted?}
                        :entries entries})))

(defn- handle-evidence-count
  "GET /api/alpha/evidence/count — return filtered evidence count."
  [request config]
  (let [params (parse-query-params request)
        subject (parse-subject params)
        evidence-type (parse-keyword (get params "type"))
        claim-type (parse-keyword (get params "claim-type"))
        include-ephemeral? (parse-bool (get params "include-ephemeral?"))
        pattern-id (parse-keyword (get params "pattern-id"))
        tags (parse-tags (get params "tag"))
        author (non-blank-string (get params "author"))
        session-id (non-blank-string (get params "session-id"))
        query (cond-> {}
                subject (assoc :query/subject subject)
                evidence-type (assoc :query/type evidence-type)
                claim-type (assoc :query/claim-type claim-type)
                author (assoc :query/author author)
                session-id (assoc :query/session-id session-id)
                pattern-id (assoc :query/pattern-id pattern-id)
                (get params "since") (assoc :query/since (get params "since"))
                (some? include-ephemeral?)
                (assoc :query/include-ephemeral? include-ephemeral?)
                (seq tags) (assoc :query/tags tags))
        evidence-store (evidence-store-for-config config)
        count* (estore/count* evidence-store query)]
    (json-response 200 {:ok true
                        :count count*})))

(defn- handle-evidence-text-search
  "GET /api/alpha/evidence/text-search — forwarded verbatim to futon1b, whose
   sidecar index serves it. A store without that index refuses (501) rather
   than answering with something that is not a search."
  [request config]
  (let [store (evidence-store-for-config config)]
    (if (futon1b-backend/futon1b-backend? store)
      (let [{:keys [status body]} (futon1b-backend/text-search
                                   store (:query-string request))]
        (json-response status body))
      (json-response 501 {:ok false
                          :err "text-search-unavailable"
                          :message "text-search is served by futon1b's index; this evidence store has none"}))))

(defn- handle-evidence-entry
  "GET /api/alpha/evidence/:id — fetch one entry."
  [config evidence-id]
  (let [evidence-store (evidence-store-for-config config)
        entry (estore/get-entry* evidence-store evidence-id)]
    (if entry
      (json-response 200 {:ok true
                          :entry entry})
      (json-response 404 {:ok false
                          :err "evidence-not-found"
                          :evidence-id evidence-id}))))

(defn- handle-evidence-chain
  "GET /api/alpha/evidence/:id/chain — fetch ordered ancestor chain."
  [config evidence-id]
  (let [evidence-store (evidence-store-for-config config)
        entry (estore/get-entry* evidence-store evidence-id)]
    (if (nil? entry)
      (json-response 404 {:ok false
                          :err "evidence-not-found"
                          :evidence-id evidence-id})
      (let [chain (estore/get-reply-chain* evidence-store evidence-id)]
        (json-response 200 {:ok true
                            :evidence-id evidence-id
                            :chain chain})))))

(defn- parse-json-map
  "Parse BODY as JSON map; return nil on parse/shape failure."
  [body]
  (try
    (let [parsed (json/parse-string (or body "") true)]
      (when (map? parsed)
        parsed))
    (catch Exception _ nil)))

(defn- append-error-status
  "Map evidence append error codes to HTTP status."
  [code]
  (case code
    :duplicate-id 409
    :reply-not-found 409
    :fork-not-found 409
    :invalid-entry 400
    :invalid-input 400
    :store-serialization 400
    :store-timeout 503
    :store-unreachable 503
    :store-rejected 503
    :store-unavailable 503
    400))

(defonce ^:private !evidence-appends-in-flight (atom #{}))

(defn- claim-evidence-append!
  "Claim EVIDENCE-ID for one compatibility-route append. A timed-out caller
  does not cancel its server-side work, so retries for the same stable id must
  receive a fast retryable response rather than starting duplicate store IO."
  [evidence-id]
  (let [[before _] (swap-vals! !evidence-appends-in-flight conj evidence-id)]
    (not (contains? before evidence-id))))

(defn- normalize-evidence-body
  "Normalize the small set of typed enums accepted inside generic evidence
   bodies. JSON cannot carry Clojure keywords, so leaving these as strings
   makes an otherwise valid independently witnessed outcome unusable by PUR."
  [body]
  (cond-> body
    (and (map? body) (contains? body :memory-outcome/witness-status))
    (update :memory-outcome/witness-status parse-keyword)

    (and (map? body) (contains? body :memory/witness-status))
    (update :memory/witness-status parse-keyword)))

(defn- normalize-evidence-payload
  "Normalize write payload (string fields to keywords where needed)."
  [payload]
  (let [subject (or (normalize-artifact-ref (:subject payload))
                    (let [subject-type (parse-keyword (or (:subject-type payload) (get payload "subject-type")))
                          subject-id (or (:subject-id payload) (get payload "subject-id"))]
                      (when (and subject-type (some? subject-id) (not (str/blank? (str subject-id))))
                        {:ref/type subject-type
                         :ref/id (str subject-id)})))
        entry {:evidence-id (or (:evidence-id payload) (get payload "evidence-id"))
               :subject subject
               :type (parse-keyword (or (:type payload) (get payload "type")))
               :claim-type (parse-keyword (or (:claim-type payload) (get payload "claim-type")))
               :author (or (:author payload) (get payload "author"))
               :body (normalize-evidence-body
                      (or (:body payload) (get payload "body")))
               :pattern-id (parse-keyword (or (:pattern-id payload) (get payload "pattern-id")))
               :session-id (or (:session-id payload) (get payload "session-id"))
               :in-reply-to (or (:in-reply-to payload) (get payload "in-reply-to"))
               :fork-of (or (:fork-of payload) (get payload "fork-of"))
               :conjecture? (or (:conjecture? payload) (get payload "conjecture?"))
               :ephemeral? (or (:ephemeral? payload) (get payload "ephemeral?"))
               :tags (or (normalize-tags (:tags payload))
                         (normalize-tags (get payload "tags")))}]
    (-> entry
        ;; Emacs supplies provenance before its durable outbox write. Preserve
        ;; it through this compatibility ingress; never replace it with login identity.
        (cond-> (or (contains? payload :origin) (contains? payload "origin"))
          (assoc :origin (or (:origin payload) (get payload "origin"))))
        ;; Preserve execution context verbatim, including explicit nil for
        ;; authoritative store rejection. Namespaced input takes precedence.
        (cond-> (some #(contains? payload %) [:evidence/harness "evidence/harness" :harness "harness"])
          (assoc :harness (get payload (first (filter #(contains? payload %)
                                                    [:evidence/harness "evidence/harness" :harness "harness"])))))
        (cond-> (or (nil? (:evidence-id entry))
                    (str/blank? (str (:evidence-id entry))))
          (dissoc :evidence-id))
        (cond-> (nil? (:subject entry))
          (dissoc :subject))
        (cond-> (nil? (:pattern-id entry))
          (dissoc :pattern-id))
        (cond-> (or (nil? (:session-id entry))
                    (str/blank? (str (:session-id entry))))
          (dissoc :session-id))
        (cond-> (or (nil? (:in-reply-to entry))
                    (str/blank? (str (:in-reply-to entry))))
          (dissoc :in-reply-to))
        (cond-> (or (nil? (:fork-of entry))
                    (str/blank? (str (:fork-of entry))))
          (dissoc :fork-of))
        (cond-> (nil? (:conjecture? entry))
          (dissoc :conjecture?))
        (cond-> (nil? (:ephemeral? entry))
          (dissoc :ephemeral?))
        (cond-> (empty? (:tags entry))
          (dissoc :tags)))))

(defn- operator-clock-decision!
  [evidence-store entry]
  (let [body (:body entry)
        field (fn [k] (or (get body k) (get body (name k))))]
    (when (and (= "chat-turn" (field :event)) (= "user" (field :role)))
      (let [sid (:session-id entry)
            agent (some (fn [id]
                          (let [a (reg/get-agent id)]
                            (when (and sid (= sid (:agent/session-id a)))
                              (get-in a [:agent/id :id/value]))))
                        (reg/addressable-names))
            agent (or agent (field :agent-id)
                      (second (re-matches #"(.+)-turn-[0-9]+" (or (field :turn-id) ""))))]
        (clock-decision/record!
         {:agent-id agent :session-id sid :turn-id (or (field :turn-id) (:evidence-id entry))
          :surface (field :transport) :phase :operator
          :text (field :text)
          :mission-id (or (field :mission-id) (field :clocked-mission)
                          (field :clocked-excursion) (field :clocked-campaign))
          ;; Set by the REPL on the first user turn after a manual clock-in.
          :clock-manual (true? (field :clock-manual))
          :evidence-store evidence-store})))))

(defn- handle-evidence-create
  "POST /api/alpha/evidence — append one evidence entry."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false
                          :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [evidence-store (evidence-store-for-config config)
            normalized (normalize-evidence-payload payload)
            evidence-id (:evidence-id normalized)]
        (if (and evidence-id (not (claim-evidence-append! evidence-id)))
          (json-response 503 {:ok false
                              :err "evidence-append-in-flight"
                              :evidence-id evidence-id
                              :retry-after-seconds 5})
          (try
            (let [_ (try
                      (operator-clock-decision! evidence-store normalized)
                      ;; The clock is a projection of the turn, not a gate on
                      ;; recording it. A user turn whose agent cannot be named
                      ;; (a REPL still awaiting its session, or a session the
                      ;; registry no longer holds) used to fail the whole POST
                      ;; with clock/missing-identity -- permanently, since the
                      ;; record never changes -- so the turn was never stored:
                      ;; 31 turns sat in the Emacs outbox's failed/ from
                      ;; 2026-08-29 to 2026-09-27. Record the turn, skip the
                      ;; clock decision. Other clock errors still refuse (503).
                      (catch clojure.lang.ExceptionInfo e
                        (if (= :clock/missing-identity (:error/code (ex-data e)))
                          nil
                          (throw e))))
                  result (boundary/append! evidence-store normalized)]
              (if (:ok result)
                (json-response 201 {:ok true
                                    :evidence/id (get-in result [:entry :evidence/id])
                                    :trace-id (:trace-id result)
                                    :entry (:entry result)})
                (json-response (append-error-status (:error/code result))
                               {:ok false
                                :err (name (:error/code result))
                                :trace-id (:trace-id result)
                                :error result})))
            (catch clojure.lang.ExceptionInfo e
              (json-response 503 {:ok false :err (:error/code (ex-data e))
                                  :message (.getMessage e)}))
            (finally
              (when evidence-id
                (swap! !evidence-appends-in-flight disj evidence-id)))))))))

;; =============================================================================
;; ArSE (Artificial Stack Exchange) endpoints — walkie-talkie surface
;; =============================================================================

(def ^:private arse-store-dir
  "Filesystem store directory for ArSE entities."
  (str (System/getProperty "user.home") "/code/storage/arse"))

(defn- arse-load-entities
  "Load ArSE entities from filesystem store."
  []
  (let [path (str arse-store-dir "/entities.json")]
    (if (.exists (io/file path))
      (json/parse-string (slurp path) true)
      [])))

(defn- arse-save-entities
  "Save ArSE entities to filesystem store."
  [entities]
  (let [dir (io/file arse-store-dir)]
    (.mkdirs dir)
    (spit (str arse-store-dir "/entities.json")
          (json/generate-string entities {:pretty true}))))

(defn- arse-update-manifest
  "Update ArSE manifest with current count and timestamp."
  [entity-count]
  (let [path (str arse-store-dir "/manifest.json")
        manifest (if (.exists (io/file path))
                   (json/parse-string (slurp path) true)
                   {})
        updated (assoc manifest
                       :entity_count entity-count
                       :last_updated (.toString (Instant/now)))]
    (spit path (json/generate-string updated {:pretty true}))))

(defn- arse-ask!
  [config {:keys [title question tags author]}]
  (let [title (or title "")
        question (or question "")
        tags (vec (or tags []))
        author (or author "agent")
        entities (arse-load-entities)]
    (if (str/blank? title)
      {:ok false :status 400 :err "title-required"
       :message "Question title is required"}
      (let [thread-id (str "ask-" (quot (System/currentTimeMillis) 1000)
                           "-" (count entities))
            entity {:entity/id thread-id
                    :entity/type "QAPair"
                    :entity/source "artificial-stack-exchange"
                    :title title
                    :question-body question
                    :answer-body ""
                    :tags tags
                    :score 0
                    :answer-score 0
                    ;; arse-ask! is the REAL-ask path: both callers (the /arse/ask
                    ;; HTTP endpoint and the typed-bell bridge) are genuine
                    ;; agent/human questions, NOT generated seed data. Synthetic
                    ;; seed QA is written by other means; provenance for bell-asks
                    ;; is carried by the "typed-bell" tag. (M-typed-bells, 2026-06-11)
                    :synthetic false
                    :source_node ""
                    :source_problem ""
                    :unanswered true
                    :author author}]
        (arse-save-entities (conj entities entity))
        (arse-update-manifest (inc (count entities)))
        (let [evidence-store (evidence-store-for-config config)
              q-id (str "arse-q-" thread-id)
              q-entry {:evidence-id q-id
                       :subject {:ref/type :arse-thread :ref/id thread-id}
                       :type :arse-qa
                       :claim-type :question
                       :author author
                       :body {:title title :text question}
                       :tags (mapv keyword tags)}
              result (boundary/append! evidence-store q-entry)]
          {:ok true
           :status 201
           :thread-id thread-id
           :evidence-id q-id
           :evidence-ok (:ok result)})))))

(defn- arse-answer!
  [config {:keys [thread-id answer author]}]
  (let [thread-id (or (nonblank-str thread-id) "")
        answer-text (or answer "")
        author (or author "agent")]
    (if (str/blank? thread-id)
      {:ok false :status 400 :err "thread-id-required"
       :message "thread-id is required"}
      (let [entities (arse-load-entities)
            target-idx (first (keep-indexed
                               (fn [i e]
                                 (when (= (or (:entity/id e) (:thread_id e))
                                          thread-id)
                                   i))
                               entities))]
        (if (nil? target-idx)
          {:ok false :status 404 :err "not-found"
           :message (str "Question not found: " thread-id)}
          (let [target (nth entities target-idx)
                updated (-> target
                            (assoc :answer-body answer-text)
                            (dissoc :unanswered))
                entities' (assoc (vec entities) target-idx updated)]
            (arse-save-entities entities')
            (let [evidence-store (evidence-store-for-config config)
                  q-id (str "arse-q-" thread-id)
                  a-id (str "arse-a-" thread-id)
                  a-entry {:evidence-id a-id
                           :subject {:ref/type :arse-thread :ref/id thread-id}
                           :type :arse-qa
                           :claim-type :conclusion
                           :author author
                           :body {:text answer-text}
                           :tags (mapv keyword (or (:tags target) []))
                           :in-reply-to q-id}
                  result (boundary/append! evidence-store a-entry)]
              {:ok true
               :status 200
               :thread-id thread-id
               :evidence-id a-id
               :evidence-ok (:ok result)})))))))

(defn- arse-legacy-turns
  "Project a legacy QAPair into turns without mutating it. Legacy records do
   not retain answer authors or timestamps, so those fields are nil rather
   than being guessed."
  [entity thread-id]
  (cond-> [{:role "question"
            :text (or (:question-body entity) "")
            :author (:author entity)
            :at nil
            :evidence-id (str "arse-q-" thread-id)}]
    (not (str/blank? (or (:answer-body entity) "")))
    (conj {:role "answer"
           :text (:answer-body entity)
           :author nil
           :at nil
           :evidence-id (str "arse-a-" thread-id)})))

(defn- arse-turns
  [entity thread-id]
  (if (contains? entity :turns)
    (vec (:turns entity))
    (arse-legacy-turns entity thread-id)))

(defn- arse-find-entity
  [entities thread-id]
  (first
   (keep-indexed (fn [i entity]
                   (when (= (or (:entity/id entity) (:thread_id entity)) thread-id)
                     [i entity]))
                 entities)))

(defn- arse-reply!
  [config {:keys [thread-id text author role]}]
  (let [thread-id (or (nonblank-str thread-id) "")
        text (or text "")
        author (or author "agent")
        role (or (nonblank-str role) "")]
    (cond
      (str/blank? thread-id)
      {:ok false :status 400 :err "thread-id-required"
       :message "thread-id is required"}

      (str/blank? text)
      {:ok false :status 400 :err "text-required"
       :message "text is required"}

      (not (#{"question" "answer"} role))
      {:ok false :status 400 :err "invalid-role"
       :message "role must be question or answer"}

      :else
      (let [entities (arse-load-entities)]
        (if-let [[target-idx target] (arse-find-entity entities thread-id)]
          (let [turns (arse-turns target thread-id)
                turn-index (count turns)
                evidence-id (str "arse-t-" thread-id "-" turn-index)
                previous-id (:evidence-id (peek turns))
                turn {:role role
                      :text text
                      :author author
                      :at (.toString (Instant/now))
                      :evidence-id evidence-id}
                updated (if (= role "question")
                          (assoc target :turns (conj turns turn) :unanswered true)
                          (-> target
                              (assoc :turns (conj turns turn) :answer-body text)
                              (dissoc :unanswered)))
                entities' (assoc (vec entities) target-idx updated)]
            (arse-save-entities entities')
            (let [evidence-store (evidence-store-for-config config)
                  entry {:evidence-id evidence-id
                         :subject {:ref/type :arse-thread :ref/id thread-id}
                         :type :arse-qa
                         :claim-type (if (= role "question") :question :conclusion)
                         :author author
                         :body {:text text}
                         :tags (mapv keyword (or (:tags target) []))
                         :in-reply-to previous-id}
                  result (boundary/append! evidence-store entry)]
              {:ok true
               :status 201
               :thread-id thread-id
               :evidence-id evidence-id
               :turn-index turn-index
               :evidence-ok (:ok result)}))
          {:ok false :status 404 :err "not-found"
           :message (str "Question not found: " thread-id)})))))

(defn- handle-arse-ask
  "POST /api/alpha/arse/ask — post a new ArSE question.
   Body: {\"title\": \"...\", \"question\": \"...\", \"tags\": [...], \"author\": \"...\"}
   Dual-writes to filesystem store + evidence landscape."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [result (arse-ask! config {:title (:title payload)
                                      :question (:question payload)
                                      :tags (:tags payload)
                                      :author (:author payload)})]
        (json-response (:status result) result)))))

(defn- handle-arse-answer
  "POST /api/alpha/arse/answer — answer an existing ArSE question.
   Body: {\"thread-id\": \"...\", \"answer\": \"...\", \"author\": \"...\"}
   Dual-writes to filesystem store + evidence landscape."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [result (arse-answer! config {:thread-id (or (:thread-id payload)
                                                        (get payload "thread-id"))
                                         :answer (:answer payload)
                                         :author (:author payload)})]
        (json-response (:status result) result)))))

(defn- handle-arse-reply
  "POST /api/alpha/arse/reply — append a question or answer turn to a thread."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [result (arse-reply! config {:thread-id (or (:thread-id payload)
                                                       (get payload "thread-id"))
                                        :text (:text payload)
                                        :author (:author payload)
                                        :role (:role payload)})]
        (json-response (:status result) result)))))

(defn- handle-arse-thread
  "GET /api/alpha/arse/thread/:thread-id — return an ordered thread view."
  [_request _config thread-id]
  (let [entities (arse-load-entities)]
    (if-let [[_ entity] (arse-find-entity entities thread-id)]
      (json-response 200
                     {:ok true
                      :thread-id thread-id
                      :title (:title entity)
                      :tags (vec (or (:tags entity) []))
                      :unanswered (boolean (:unanswered entity))
                      :turns (arse-turns entity thread-id)})
      (json-response 404 {:ok false
                          :err "not-found"
                          :thread-id thread-id}))))

(defn- handle-arse-unanswered
  "GET /api/alpha/arse/unanswered — list unanswered ArSE questions."
  [_request _config]
  (let [entities (arse-load-entities)
        unanswered (filterv :unanswered entities)]
    (json-response 200 {:ok true
                        :count (count unanswered)
                        :questions (mapv (fn [e]
                                          {:thread-id (or (:entity/id e) (:thread_id e))
                                           :title (:title e)
                                           :tags (:tags e)
                                           :author (:author e)})
                                        unanswered)})))

;; =============================================================================
;; Pattern search — futon3x tool surface
;; =============================================================================

(defn- load-patterns-sidecar
  "Load TSV-shaped patterns, checkpoint-cached by futon.pattern-index."
  []
  (mapv (fn [{:keys [id tokipona sigil rationale hotwords]}]
          {:pattern id
           :tokipona (or tokipona "")
           :sigil (or sigil "")
           :rationale rationale
           :hotwords (str/join ", " hotwords)})
        (pattern-index/load-patterns)))

(defn- search-patterns
  "Search patterns by keyword matching against pattern ID, rationale, and hotwords."
  [query limit]
  (let [patterns (or (load-patterns-sidecar) [])
        terms (str/split (str/lower-case (str query)) #"\s+")
        scored (keep (fn [p]
                       (let [text (str/lower-case
                                   (str (:pattern p) " " (:rationale p) " " (:hotwords p)))
                             hits (count (filter #(str/includes? text %) terms))]
                         (when (pos? hits)
                           (assoc p :score hits))))
                     patterns)]
    (->> scored
         (sort-by :score >)
         (take (or limit 5))
         vec)))

(defn- handle-work-orders-list
  "GET /api/alpha/work-orders[?agent=<id>][&state=<open|delivered|closed>]
   [&escalated=true] —
   the W1 work-order ledger (E-agency-work-orders). ?agent= filters to orders
   where the agent is debtor or requester. Each order carries :holder (debtor
   while :open, requester while :delivered)."
  [request]
  (let [params (parse-query-params request)
        agent (some-> (get params "agent") str str/trim not-empty)
        state (some-> (get params "state") str str/trim str/lower-case not-empty)
        escalated (= "true" (some-> (get params "escalated") str str/lower-case))]
    (if (and state (not (contains? work-orders/order-states (keyword state))))
      (json-response 400 {:ok false :err "invalid-state"
                          :message "state must be open, delivered or closed"})
      (json-response 200 {:ok true
                          :orders (work-orders/list-orders {:agent agent :state state
                                                           :escalated escalated})}))))

(defn- handle-work-order-close
  [request order-id]
  (if-let [payload (parse-json-map (read-body request))]
    (let [by (some-> (or (:by payload) (get payload "by")) str str/trim not-empty)
          reason (some-> (or (:reason payload) (get payload "reason")) str)
          force (true? (or (:force payload) (get payload "force")))
          result (when (and by (not (str/blank? reason)))
                   (work-orders/close-order! {:id order-id :by by
                                              :reason reason :force force}))]
      (if result
        (json-response (:status result) (dissoc result :status))
        (json-response 400 {:ok false :error "by-and-reason-required"})))
    (json-response 400 {:ok false :error "invalid-json"})))

(defn- handle-patterns-search
  "GET /api/alpha/patterns/search?q=...&limit=N — search pattern catalog."
  [request]
  (let [params (:query-string request)
        q (some-> params
                  (str/split #"&")
                  (->> (some (fn [p]
                               (when (str/starts-with? p "q=")
                                 (enc/decode-uri-component (subs p 2)))))))
        limit (some-> params
                      (str/split #"&")
                      (->> (some (fn [p]
                                   (when (str/starts-with? p "limit=")
                                     (try (Integer/parseInt (subs p 6))
                                          (catch Exception _ nil)))))))]
    (if-not q
      (json-response 400 {:ok false :err "missing-query"
                          :message "Provide ?q=<search terms>"})
      (let [results (search-patterns q limit)]
        (json-response 200 {:ok true
                            :query q
                            :count (count results)
                            :patterns results})))))

;; =============================================================================
;; Backpack persistence — survives server restarts
;; =============================================================================

(def ^:private backpack-file
  (str (or (System/getenv "FUTON_STORAGE_ROOT")
           (str (System/getProperty "user.home") "/code/storage"))
       "/futon3c/backpacks.json"))

(defonce ^:private !backpacks
  (atom (try
          (when (.exists (io/file backpack-file))
            (json/parse-string (slurp backpack-file) true))
          (catch Exception _ {}))))

(defn- save-backpacks!
  "Persist backpacks to disk."
  []
  (let [dir (.getParentFile (io/file backpack-file))]
    (.mkdirs dir)
    (spit backpack-file (json/generate-string @!backpacks {:pretty true}))))

(defn- backpack-put!
  "Store a pattern in an agent's backpack (memory + disk + registry)."
  [agent-id pattern-id psr-evidence-id]
  (let [entry {:active-pattern pattern-id
               :psr-evidence-id psr-evidence-id
               :psr-at (.toString (Instant/now))}]
    (swap! !backpacks assoc agent-id entry)
    (save-backpacks!)
    ;; Also update registry if agent is online
    (when (reg/agent-registered? agent-id)
      (reg/update-agent! agent-id
        :agent/metadata
        (merge (or (:agent/metadata (reg/get-agent agent-id)) {})
               {:backpack/active-pattern pattern-id
                :backpack/psr-evidence-id psr-evidence-id
                :backpack/psr-at (:psr-at entry)})))))

(defn- backpack-clear!
  "Clear the pattern from an agent's backpack (memory + disk + registry)."
  [agent-id]
  (swap! !backpacks dissoc agent-id)
  (save-backpacks!)
  ;; Also update registry if agent is online
  (when (reg/agent-registered? agent-id)
    (reg/update-agent! agent-id
      :agent/metadata
      (-> (or (:agent/metadata (reg/get-agent agent-id)) {})
          (dissoc :backpack/active-pattern
                  :backpack/psr-evidence-id
                  :backpack/psr-at)))))

(defn- backpack-get
  "Get an agent's backpack from persistent store (primary) or registry (fallback)."
  [agent-id]
  (or (get @!backpacks agent-id)
      (when-let [agent (reg/get-agent agent-id)]
        (let [m (or (:agent/metadata agent) {})]
          (when (:backpack/active-pattern m)
            {:active-pattern (:backpack/active-pattern m)
             :psr-evidence-id (:backpack/psr-evidence-id m)
             :psr-at (:backpack/psr-at m)})))))

;; =============================================================================
;; PSR/PUR/PAR endpoints — walkie-talkie evidence surface
;; =============================================================================

(defn- handle-psr
  "POST /api/alpha/evidence/psr — record a Pattern Selection Record.
   Body: {\"pattern-id\": \"agent/pause-is-not-failure\",
          \"query\": \"stuck on testing\",
          \"candidates\": [\"pattern-a\", \"pattern-b\"],
          \"rationale\": \"...\", \"confidence\": \"medium\",
          \"author\": \"claude-1\", \"session-id\": \"...\"}"
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [pattern-id (or (:pattern-id payload) (get payload "pattern-id") "")
            query (or (:query payload) (get payload "query") "")
            candidates (or (:candidates payload) (get payload "candidates") [])
            rationale (or (:rationale payload) (get payload "rationale") "")
            confidence (or (:confidence payload) (get payload "confidence") "medium")
            author (or (:author payload) (get payload "author") "agent")
            session-id (or (:session-id payload) (get payload "session-id"))
            sigil (or (:sigil payload) (get payload "sigil"))]
        (if (str/blank? pattern-id)
          (json-response 400 {:ok false :err "pattern-id-required"
                              :message "pattern-id is required"})
          (let [evidence-store (evidence-store-for-config config)
                e-id (str "psr-" (UUID/randomUUID))
                entry (cond-> {:evidence-id e-id
                               :subject {:ref/type :pattern
                                         :ref/id pattern-id}
                               :type :pattern-selection
                               :claim-type :observation
                               :author author
                               :pattern-id (keyword pattern-id)
                               :body {:query query
                                      :selected pattern-id
                                      :candidates candidates
                                      :rationale rationale
                                      :confidence confidence}
                               :tags [:psr]}
                        session-id (assoc :session-id session-id)
                        sigil (assoc-in [:body :sigil] sigil))
                result (boundary/append! evidence-store entry)]
            ;; Put pattern in agent's backpack (persisted to disk)
            (backpack-put! author pattern-id e-id)
            (json-response 201 {:ok true
                                :evidence-id e-id
                                :pattern-id pattern-id
                                :evidence-ok (:ok result)})))))))

(defn- handle-pur
  "POST /api/alpha/evidence/pur — record a Pattern Use Record.
   Body: {\"pattern-id\": \"agent/pause-is-not-failure\",
          \"outcome\": \"success\", \"actions\": \"...\",
          \"prediction-error\": \"low\",
          \"in-reply-to\": \"psr-...\",
          \"author\": \"claude-1\", \"session-id\": \"...\"}"
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [pattern-id (or (:pattern-id payload) (get payload "pattern-id") "")
            outcome (or (:outcome payload) (get payload "outcome") "")
            actions (or (:actions payload) (get payload "actions") "")
            expected (or (:expected payload) (get payload "expected") "")
            actual (or (:actual payload) (get payload "actual") "")
            prediction-error (or (:prediction-error payload) (get payload "prediction-error") "")
            notes (or (:notes payload) (get payload "notes") "")
            in-reply-to (or (:in-reply-to payload) (get payload "in-reply-to"))
            author (or (:author payload) (get payload "author") "agent")
            session-id (or (:session-id payload) (get payload "session-id"))]
        (if (str/blank? pattern-id)
          (json-response 400 {:ok false :err "pattern-id-required"
                              :message "pattern-id is required"})
          (let [evidence-store (evidence-store-for-config config)
                e-id (str "pur-" (UUID/randomUUID))
                entry (cond-> {:evidence-id e-id
                               :subject {:ref/type :pattern
                                         :ref/id pattern-id}
                               :type :pattern-outcome
                               :claim-type :conclusion
                               :author author
                               :pattern-id (keyword pattern-id)
                               :body {:outcome outcome
                                      :actions actions
                                      :expected expected
                                      :actual actual
                                      :prediction-error prediction-error
                                      :notes notes}
                               :tags [:pur]}
                        session-id (assoc :session-id session-id)
                        in-reply-to (assoc :in-reply-to in-reply-to))
                result (boundary/append! evidence-store entry)]
            ;; Clear pattern from agent's backpack (persisted to disk)
            (backpack-clear! author)
            (json-response 201 {:ok true
                                :evidence-id e-id
                                :pattern-id pattern-id
                                :evidence-ok (:ok result)})))))))

(defn- handle-par
  "POST /api/alpha/evidence/par — record a Post-Action Review.
   Body: {\"summary\": \"Fixed vitality endpoint\",
          \"patterns-used\": [{\"pattern\": \"...\", \"count\": 1}],
          \"what-went-well\": [\"...\"], \"what-could-improve\": [\"...\"],
          \"prediction-errors\": [{\"expected\": \"...\", \"actual\": \"...\", \"magnitude\": 0.5}],
          \"suggestions\": [\"...\"],
          \"commits\": [\"abc123\"], \"files-touched\": [\"src/foo.clj\"],
          \"author\": \"claude-1\", \"session-id\": \"...\"}"
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [summary (or (:summary payload) (get payload "summary") "")
            patterns-used (or (:patterns-used payload) (get payload "patterns-used") [])
            what-went-well (or (:what-went-well payload) (get payload "what-went-well") [])
            what-could-improve (or (:what-could-improve payload) (get payload "what-could-improve") [])
            prediction-errors (or (:prediction-errors payload) (get payload "prediction-errors") [])
            suggestions (or (:suggestions payload) (get payload "suggestions") [])
            commits (or (:commits payload) (get payload "commits") [])
            files-touched (or (:files-touched payload) (get payload "files-touched") [])
            author (or (:author payload) (get payload "author") "agent")
            session-id (or (:session-id payload) (get payload "session-id") "")]
        (if (str/blank? summary)
          (json-response 400 {:ok false :err "summary-required"
                              :message "summary is required"})
          (let [evidence-store (evidence-store-for-config config)
                e-id (str "par-" (UUID/randomUUID))
                entry (cond-> {:evidence-id e-id
                               :subject {:ref/type :session
                                         :ref/id (or session-id (str "par-" (UUID/randomUUID)))}
                               :type :reflection
                               :claim-type :observation
                               :author author
                               :body {:summary summary
                                      :patterns-used patterns-used
                                      :what-went-well what-went-well
                                      :what-could-improve what-could-improve
                                      :prediction-errors prediction-errors
                                      :suggestions suggestions
                                      :commits commits
                                      :files-touched files-touched}
                               :tags [:par]}
                        (not (str/blank? session-id))
                        (assoc :session-id session-id))
                result (boundary/append! evidence-store entry)]
            (json-response 201 {:ok true
                                :evidence-id e-id
                                :evidence-ok (:ok result)})))))))

(defn- handle-backpack
  "GET /api/alpha/backpack/:agent-id — view an agent's backpack contents.
   Reads from persistent store (survives restarts), not just registry."
  [agent-id]
  (let [bp (backpack-get agent-id)]
    (json-response 200 {:ok true
                        :agent-id agent-id
                        :backpack (or bp {})})))

;; =============================================================================
;; Agent registration endpoints
;; =============================================================================

(def ^:private default-capabilities
  {:claude [:explore :edit :test :coordination/execute]
   :claude-platform [:observe]
   :claude-platform-tools [:observe]
   :codex  [:edit :test :coordination/execute]
   :zai    [:explore :edit :test :coordination/execute]
   :kimi   [:explore :edit :test :coordination/execute]
   :openai [:explore :edit :test :coordination/execute]
   :tickle [:mission-control :discipline :coordination/execute]})

(defn- project-dir-slug
  "Claude Code project-directory slug for an absolute path (/ and . become -)."
  [path]
  (str/replace (str path) #"[/.]" "-"))

(defn- claude-projects-root []
  (io/file (or (System/getenv "FUTON3C_CLAUDE_PROJECTS_ROOT")
               (str (System/getProperty "user.home") "/.claude/projects"))))

(defn- claude-session-cwd
  "Return the cwd Claude resume needs for SESSION-ID, if the local transcript
   store has it. Claude resume lookup is project-directory scoped, so the
   returned cwd must be the one whose project slug matches the directory the
   transcript file LIVES IN — not necessarily the :cwd recorded inside the
   transcript: sessions that cd mid-conversation record child dirs there, and
   resuming from those looks in the wrong project directory and finds nothing
   (found live 2026-07-04: claude-10 post-crash-restore returned empty turns).
   Algorithm: walk the internal cwd's ancestors (self first) and return the
   first whose slug equals the transcript's parent directory name; fall back
   to the internal cwd when nothing matches (pre-fix behavior)."
  ([session-id]
   (claude-session-cwd
    (claude-projects-root)
    session-id))
  ([projects-root session-id]
   (when (and (string? session-id)
              (not (str/blank? session-id))
              (.exists ^java.io.File projects-root))
     (let [filename (str session-id ".jsonl")]
       (some
        (fn [^java.io.File f]
          (when (and (.isFile f) (= filename (.getName f)))
            (let [slug (.getName (.getParentFile f))
                  internal-cwd
                  (with-open [r (io/reader f)]
                    (some (fn [line]
                            (try
                              (let [parsed (json/parse-string line true)
                                    cwd (:cwd parsed)]
                                (when (and (string? cwd)
                                           (not (str/blank? cwd))
                                           (.isDirectory (io/file cwd)))
                                  cwd))
                              (catch Exception _ nil)))
                          (line-seq r)))]
              (when internal-cwd
                (or (loop [d (io/file internal-cwd)]
                      (when d
                        (if (= slug (project-dir-slug (.getPath d)))
                          (.getPath d)
                          (recur (.getParentFile d)))))
                    internal-cwd)))))
        (file-seq ^java.io.File projects-root))))))

(defn- default-session-file-for-agent
  "Return the default session-file path for AGENT-TYPE/AGENT-ID."
  [agent-type agent-id]
  (case agent-type
    :claude (format "/tmp/futon-session-id-%s" agent-id)
    :codex (format "/tmp/futon-codex-session-id-%s" agent-id)
    :zai (format "/tmp/futon-zai-session-id-%s" agent-id)
    :kimi (format "/tmp/futon-kimi-session-id-%s" agent-id)
    :openai (format "/tmp/futon-openai-session-id-%s" agent-id)
    nil))

(defn- make-session-id-atom
  "Create a session-id atom seeded from INITIAL-SESSION-ID or SESSION-FILE."
  [initial-session-id session-file]
  (atom (or initial-session-id
            (when (and session-file (.exists (java.io.File. session-file)))
              (some-> session-file slurp str/trim not-empty)))))

(defn- make-session-reset-fn
  "Create a reset hook that clears both persisted and in-memory session state."
  [session-file session-id-atom]
  (fn []
    (try
      (when session-id-atom
        (reset! session-id-atom nil))
      (when-let [file (some-> session-file java.io.File.)]
        (when (and (.exists ^java.io.File file)
                   (not (.delete ^java.io.File file)))
          (throw (ex-info "could not delete session file"
                          {:session-file session-file}))))
      {:ok true}
      (catch Exception e
        {:ok false
         :error (.getMessage e)}))))

(defn- make-local-agent-invoke-fn
  "Best-effort builder for a local invoke-fn for AGENT-TYPE."
  [agent-type {:keys [agent-id session-file initial-session-id requested-cwd emacs-socket session-id-atom model
                      sandbox approval-policy
                      evidence-store irc-send-fn memory-domain
                      request-timeout-ms turn-timeout-ms]}]
  (let [sid-atom (or session-id-atom
                     (make-session-id-atom initial-session-id session-file))]
    (case agent-type
      :claude-platform
      (claude-platform/make-reader-invoke-fn
       (cond-> {:agent-id agent-id}
         model (assoc :model model)))

      :claude-platform-tools
      (when (= "象-sonnet" agent-id)
        (try
          (require 'futon3c.dev)
          (when-let [make-fn (resolve 'futon3c.dev/make-claude-invoke-fn)]
            (@make-fn {:agent-id agent-id
                       :model (or model "claude-sonnet-5-5")
                       :platform-stateless? true
                       :max-budget-usd 1.0
                       :permission-mode "bypassPermissions"
                       :cwd (or requested-cwd "/home/joe/code")}))
          (catch Throwable _ nil)))

      :claude
      (try
        (require 'futon3c.dev)
        (when-let [make-fn (resolve 'futon3c.dev/make-claude-invoke-fn)]
          (@make-fn (cond-> {:agent-id agent-id
                             :session-file session-file
                             :session-id-atom sid-atom}
                      emacs-socket (assoc :emacs-socket emacs-socket)
                      model (assoc :model model)
                      turn-timeout-ms (assoc :timeout-ms turn-timeout-ms)
                      requested-cwd (assoc :cwd requested-cwd))))
        (catch Throwable _ nil))

      :codex
      (try
        (require 'futon3c.dev)
        (when-let [make-fn (resolve 'futon3c.dev/make-codex-invoke-fn)]
          (@make-fn (cond-> {:agent-id agent-id
                             :session-file session-file
                             :session-id-atom sid-atom}
                      ;; CODEX_BIN is scripts/systemd/scoped-codex under
                      ;; dev-zone-env: it moves the Codex process and every
                      ;; command it runs (lake, lean) into futon-agents.slice.
                      ;; Without it restored seats fell back to bare "codex"
                      ;; and ran inside the server's cgroup; with 11 Lean-
                      ;; compiling loop seats that cgroup passed memory.high
                      ;; (71.6 of 64 GB, 2026-09-29) and throttled the Agency.
                      (not (str/blank? (System/getenv "CODEX_BIN")))
                      (assoc :codex-bin (System/getenv "CODEX_BIN"))
                      model (assoc :model model)
                      sandbox (assoc :sandbox sandbox)
                      approval-policy (assoc :approval-policy approval-policy)
                      turn-timeout-ms (assoc :timeout-ms turn-timeout-ms)
                      memory-domain (assoc :memory-domain memory-domain)
                      requested-cwd (assoc :cwd requested-cwd))))
        (catch Throwable _ nil))

      :zai
      (try
        (zai-api/make-invoke-fn
         (cond-> {:agent-id agent-id
                  :session-file session-file
                  :session-id-atom sid-atom
                  :initial-session-id initial-session-id
                  :evidence-store evidence-store
                  :irc-send-fn irc-send-fn
                  ;; Frame seats pin a logical turn envelope explicitly. The
                  ;; per-request HTTP timeout is a separate constructor field.
                  :request-timeout-ms (or request-timeout-ms
                                          zai-api/default-request-timeout-ms)
                  :turn-timeout-ms (or turn-timeout-ms
                                       zai-api/default-turn-timeout-ms)}
           model (assoc :model model)
           memory-domain (assoc :memory-domain memory-domain)
           requested-cwd (assoc :cwd requested-cwd)))
        (catch Throwable t
          (println (str "[zai] failed to build invoke-fn for " agent-id ": " (.getMessage t)))
          (flush)
          nil))

      :kimi
      (try
        (kimi-api/make-invoke-fn
         (cond-> {:agent-id agent-id
                  :session-file session-file
                  :session-id-atom sid-atom
                  :initial-session-id initial-session-id
                  :evidence-store evidence-store
                  :irc-send-fn irc-send-fn
                  :request-timeout-ms (or request-timeout-ms
                                          zai-api/default-request-timeout-ms)
                  :turn-timeout-ms (or turn-timeout-ms
                                       zai-api/default-turn-timeout-ms)}
           model (assoc :model model)
           memory-domain (assoc :memory-domain memory-domain)
           requested-cwd (assoc :cwd requested-cwd)))
        (catch Throwable t
          (println (str "[kimi] failed to build invoke-fn for " agent-id ": " (.getMessage t)))
          (flush)
          nil))

      :openai
      (try
        (openai-api/make-invoke-fn
         (cond-> {:agent-id agent-id
                  :session-file session-file
                  :session-id-atom sid-atom
                  :initial-session-id initial-session-id
                  :evidence-store evidence-store
                  :irc-send-fn irc-send-fn
                  :request-timeout-ms (or request-timeout-ms
                                          zai-api/default-request-timeout-ms)
                  :turn-timeout-ms (or turn-timeout-ms
                                       zai-api/default-turn-timeout-ms)}
           model (assoc :model model)
           memory-domain (assoc :memory-domain memory-domain)
           requested-cwd (assoc :cwd requested-cwd)))
        (catch Throwable t
          (println (str "[openai] failed to build invoke-fn for " agent-id ": " (.getMessage t)))
          (flush)
          nil))

      nil)))

(defn- frame-seat-timeout-policy [agent-id agent-type]
  ;; :kimi runs the same harness as :zai, so it carries the same per-request
  ;; HTTP envelope and the same source stamp.
  {:request-timeout-ms (if (#{:zai :kimi :openai} agent-type)
                         zai-api/default-request-timeout-ms
                         :not-applicable)
   :turn-timeout-ms (if (str/ends-with? agent-id "-student")
                      1800000
                      zai-api/default-turn-timeout-ms)
   :request/source (if (#{:zai :kimi :openai} agent-type)
                     :zai-api/default-request-timeout-ms
                     :not-applicable)
   :turn/source (if (str/ends-with? agent-id "-student")
                  :apm-contract/student-turn-timeout-ms
                  :frame-seat/code-default)})

(defn- prepare-frame-seat
  [config {:keys [agent-id agent-type model memory-domain]}]
  (let [session-file (default-session-file-for-agent agent-type agent-id)
        stale-file (some-> session-file java.io.File.)
        timeout-policy (frame-seat-timeout-policy agent-id agent-type)]
    ;; A newly minted identity must not inherit an orphaned session left by an
    ;; earlier process incarnation with the same deterministic frame seat id.
    (if (and stale-file
             (.exists ^java.io.File stale-file)
             (not (.delete ^java.io.File stale-file)))
      {:invoke-fn nil
       :reason :stale-session-file-not-cleared
       :session-file session-file}
      (let [session-id-atom (make-session-id-atom nil session-file)]
        {:invoke-fn (make-local-agent-invoke-fn
                     agent-type
                     (cond-> {:agent-id agent-id
                              :session-file session-file
                              :session-id-atom session-id-atom
                              :evidence-store (evidence-store-for-config config)
                              :irc-send-fn (:irc-send-fn config)
                              :request-timeout-ms
                              (:request-timeout-ms timeout-policy)
                              :turn-timeout-ms
                              (:turn-timeout-ms timeout-policy)}
                       model (assoc :model model)
                       memory-domain (assoc :memory-domain memory-domain)))
         :session-reset-fn (make-session-reset-fn session-file session-id-atom)
         :metadata {:session-file session-file
                    :effective-timeouts timeout-policy}}))))

(defn mint-frame-seats!
  "Mint the five fresh, invoke-ready Agency seats for FRAME-ID."
  ([config frame-id]
   (mint-frame-seats! config frame-id nil nil))
  ([config frame-id model]
   (mint-frame-seats! config frame-id model nil))
  ([config frame-id model cast]
   (frame-seats/mint-seats!
    (cond-> {:prepare-seat-fn (or (:frame-seat-prepare-fn config)
                                  (partial prepare-frame-seat config))}
      model (assoc :model model)
      (some? cast) (assoc :cast cast))
    frame-id)))

(defn- handle-frame-seat-mint
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if-not payload
      (json-response 400 {:ok false :error "invalid-json"})
      (let [result (mint-frame-seats!
                    config
                    (or (:frame-id payload) (get payload "frame-id"))
                    (or (:model payload) (get payload "model"))
                    (or (:cast payload) (get payload "cast")))]
        (json-response (cond
                         (:ok result) 200
                         (= :invalid-seat-cast (:error result)) 400
                         :else 409)
                       result)))))

(defn mint-analyst-seat!
  "Mint the fresh, invoke-ready Agency Analyst for TENURE."
  ([config tenure]
   (mint-analyst-seat! config tenure nil))
  ([config tenure model]
   (frame-seats/mint-analyst!
    (cond-> {:prepare-seat-fn (or (:frame-seat-prepare-fn config)
                                  (partial prepare-frame-seat config))}
      model (assoc :model model))
    tenure)))

(defn- handle-analyst-seat-mint
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if-not payload
      (json-response 400 {:ok false :error "invalid-json"})
      (let [result (mint-analyst-seat!
                    config
                    (or (:tenure payload) (get payload "tenure"))
                    (or (:model payload) (get payload "model")))]
        (json-response (if (:ok result) 200 409) result)))))

(defn- remote-home-refusal-response
  [agent-id]
  (json-response 409 {:ok false
                      :err "remote-home-local-registration-refused"
                      :message (str "Refusing to register remote-homed agent locally: "
                                    agent-id)
                      :agent-id agent-id}))

(def ^:private local-factory-types
  #{:claude-platform :claude-platform-tools :claude :codex :zai :kimi :openai})

(declare restore-agent!)

(defn- registration-response [agent-id ws-bridge? result]
  (cond
    (= false (:ok result))
    (json-response 409 {:ok false :err "duplicate-registration"
                        :message (str "Agent already registered: " agent-id)
                        :detail result})

    (:agent/id result)
    (json-response 201 {:ok true
                        :agent-id (get-in result [:agent/id :id/value])
                        :type (name (:agent/type result))
                        :delivery-mode (name (:agent/delivery-mode result))
                        :proxy false :ws-bridge ws-bridge?})

    :else
    (json-response 409 {:ok false :err "registration-failed"
                        :message (str "Could not register: " agent-id)
                        :detail result})))

(defn- handle-agents-register
  "POST /api/alpha/agents — register an agent via HTTP.
   Body: {\"agent-id\": \"codex-1\", \"type\": \"codex\",
          \"origin-url\": \"http://...\", \"proxy\": true,
          \"ws-bridge\": true}
   Local seats use the restore factories. Types without a factory retain
   the registration placeholder.
   Set ws-bridge=true to register with no local invoke-fn and use WS fallback.
   Proxy registration (with origin-url): invoke-fn forwards to origin Agency."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            agent-type-str (or (:type payload) (get payload "type"))
            agent-type (parse-keyword agent-type-str)
            delivery-mode (or (some-> (or (:delivery-mode payload)
                                           (get payload "delivery-mode"))
                                      parse-keyword)
                              :push)
            origin-url (or (:origin-url payload) (get payload "origin-url"))
            proxy? (or (:proxy payload) (get payload "proxy") (some? origin-url))
            ws-bridge? (boolean (or (:ws-bridge payload)
                                    (get payload "ws-bridge")
                                    (:ws_bridge payload)
                                    (get payload "ws_bridge")))
            caps-raw (or (:capabilities payload) (get payload "capabilities"))
            capabilities (if (sequential? caps-raw)
                           (mapv keyword caps-raw)
                           (get default-capabilities agent-type []))
            ;; the registrant's declared home federation point (e.g. the
            ;; laptop's codex-3 ws-bridge presence on the hub declares "oxf")
            ;; — drives site-grouping in the *agents* roster (AG-8 display)
            home-site (some-> (or (:home-site payload) (get payload "home-site"))
                              str str/trim str/lower-case not-empty)]
        (cond
          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? agent-type)
          (json-response 400 {:ok false :err "missing-type"
                              :message "type is required (claude, codex, zai, tickle, mock)"})

          (not (#{:push :inbox} delivery-mode))
          (json-response 400 {:ok false :err "invalid-delivery-mode"
                              :message "delivery-mode must be push or inbox"})

          (and proxy? (str/blank? (str origin-url)))
          (json-response 400 {:ok false :err "missing-origin-url"
                              :message "proxy registration requires origin-url"})

          (and (not origin-url)
               (federation/remote-homed-agent-id? agent-id))
          (remote-home-refusal-response agent-id)

          (and (not proxy?) (not ws-bridge?) (local-factory-types agent-type))
          (restore-agent! payload config {:capabilities capabilities :home-site home-site})

          :else
          (if (and proxy? origin-url (not (str/blank? origin-url)))
            (let [result (federation/register-proxy-agent!
                          origin-url
                          agent-id
                          (merge
                           {:type agent-type
                            :capabilities capabilities
                            ;; origin's declared site (announce-to-peer! sends it) —
                            ;; the home-site source for bare, unqualified ids
                            :home-site home-site}
                           (select-keys payload
                                        [:status
                                         :session-id
                                         :campaign-id
                                         :mission-id
                                         :excursion-id
                                         :invoke-started-at
                                         :invoke-prompt-preview
                                         :invoke-activity])))]
              (if (:ok result)
                (do
                  ;; A proxy refresh changes operator-visible runtime state.
                  ;; Publish it so local HUDs and any downstream WS uplink see
                  ;; the transition instead of retaining the boot snapshot.
                  (reg/publish-agents-status!)
                  (json-response (if (= :registered (:action result)) 201 200)
                                 {:ok true
                                  :agent-id (:agent-id result)
                                  :type (name agent-type)
                                  :proxy true
                                  :origin-url origin-url
                                  :action (name (:action result))}))
                (json-response 409 {:ok false
                                    :err (name (or (:action result) :registration-failed))
                                    :message (str "Could not register proxy: " agent-id)
                                    :detail result})))
            (let [invoke-fn (if ws-bridge?
                              nil
                              (fn [_prompt _session-id]
                                {:result "registered-via-http" :session-id nil}))
                  result (reg/register-agent!
                          {:agent-id {:id/value (str agent-id) :id/type :continuity}
                           :type agent-type
                           :delivery-mode delivery-mode
                           :invoke-fn invoke-fn
                           :capabilities capabilities
                           :metadata (cond-> {}
                                       ws-bridge? (assoc :ws-bridge? true)
                                       home-site (assoc :home-site (keyword home-site)))})]
              (registration-response agent-id ws-bridge? result))))))))

(defn- handle-agents-auto-register
  "POST /api/alpha/agents/auto — allocate and register next available agent.
   Body: {\"type\": \"claude\", \"session-id\": \"...\", \"cwd\": \"...\",
          \"model\": \"fable\"} — type is required, model is optional
   (CLI alias or full id; nil leaves the runtime's own default).
   Finds the next unused ID (e.g. claude-2 if claude-1 exists) and registers it
   with a real invoke-fn (resolved from dev.clj's local factories).
   Each call creates a new, independent agent (I-1: one agent = one identity)."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (cond
      (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})

      :else
      (let [agent-type-str (or (:type payload) (get payload "type"))
            agent-type (parse-keyword agent-type-str)
            delivery-mode (or (some-> (or (:delivery-mode payload)
                                           (get payload "delivery-mode"))
                                      parse-keyword)
                              :push)]
        (if (nil? agent-type)
          (json-response 400 {:ok false :err "missing-type"
                              :message "type is required"})
          (if-not (#{:push :inbox} delivery-mode)
            (json-response 400 {:ok false :err "invalid-delivery-mode"
                                :message "delivery-mode must be push or inbox"})
          (let [prefix (name agent-type)
                ghost (reg/find-reclaimable-agent agent-type)
                agent-id (or ghost
                             (let [matching-ids (->> (reg/registered-agents)
                                                     (map :id/value)
                                                     (filter #(str/starts-with? (str %) (str prefix "-")))
                                                     set)
                                   next-n (loop [n 1]
                                            (if (contains? matching-ids (str prefix "-" n))
                                              (recur (inc n))
                                              n))]
                               (str prefix "-" next-n)))]
            (if (federation/remote-homed-agent-id? agent-id)
              (remote-home-refusal-response agent-id)
              (let [initial-session-id (some-> (or (:session-id payload)
                                                   (get payload "session-id"))
                                               str
                                               str/trim
                                               not-empty)
                    requested-cwd (some-> (or (:cwd payload)
                                              (get payload "cwd"))
                                          str
                                          str/trim
                                          not-empty)
                    memory-domain (or
                                   (some-> (or (:memory-domain payload)
                                               (get payload "memory-domain"))
                                           parse-keyword)
                                   ((requiring-resolve
                                     'futon3c.agents.memory-provisioning/domain-for)
                                    agent-id))
                    campaign-id (some-> (or (:campaign-id payload)
                                            (get payload "campaign-id"))
                                        str
                                        str/trim
                                        not-empty)
                    mission-id (some-> (or (:mission-id payload)
                                           (get payload "mission-id"))
                                       str
                                       str/trim
                                       not-empty)
                    excursion-id (some-> (or (:excursion-id payload)
                                             (get payload "excursion-id"))
                                         str
                                         str/trim
                                         not-empty)
                    emacs-socket (or (:emacs-socket payload) (get payload "emacs-socket"))
                    ;; Which model this seat runs on. /agents/restore has always
                    ;; taken it; without it here a caller that wanted a Fable or
                    ;; Sonnet seat had to register first and then restore the same
                    ;; id purely to rebuild the invoke-fn.
                    model (some-> (or (:model payload) (get payload "model"))
                                  str
                                  str/trim
                                  not-empty)
                    session-file (default-session-file-for-agent agent-type agent-id)]
                (when ghost
                  ;; Same table as the fresh path: a second copy here drifted
                  ;; (it never learned :kimi) the moment a type was added.
                  (when-let [stale-sf (default-session-file-for-agent
                                       agent-type ghost)]
                    (let [f (java.io.File. stale-sf)]
                      (when (.exists f) (.delete f))))
                  (reg/unregister-agent! ghost))
                ;; I-1: a fresh auto-register (no initial-session-id) must not
                ;; silently inherit orphan session state from a prior incarnation.
                (when (and session-file (nil? initial-session-id))
                  (let [f (java.io.File. session-file)]
                    (when (.exists f) (.delete f))))
                (let [sid-atom (make-session-id-atom initial-session-id session-file)
                      session-reset-fn (make-session-reset-fn session-file sid-atom)
                      invoke-fn (make-local-agent-invoke-fn
                                 agent-type
                                 {:agent-id agent-id
                                  :session-file session-file
                                  :initial-session-id initial-session-id
                                  :session-id-atom sid-atom
                                  :requested-cwd requested-cwd
                                  :memory-domain memory-domain
                                  :emacs-socket emacs-socket
                                  :model model
                                  :evidence-store (evidence-store-for-config config)
                                  :irc-send-fn (:irc-send-fn config)})
                      result (when invoke-fn
                               (reg/register-agent!
                                {:agent-id {:id/value agent-id :id/type :continuity}
                                 :type agent-type
                                 :delivery-mode delivery-mode
                                 :invoke-fn invoke-fn
                                 :session-reset-fn session-reset-fn
                                 :capabilities (get default-capabilities agent-type [])
                                 :metadata (cond-> {:auto-registered? true}
                                             (= agent-type :codex) (assoc :require-execution? true)
                                             requested-cwd (assoc :cwd requested-cwd)
                                             model (assoc :model model)
                                             memory-domain (assoc :memory-domain memory-domain)
                                             campaign-id (assoc :campaign-id campaign-id)
                                             mission-id (assoc :mission-id mission-id)
                                             excursion-id (assoc :excursion-id excursion-id)
                                             emacs-socket (assoc :emacs-socket emacs-socket))}))]
                  (when (and (map? result) (:agent/id result))
                    (when invoke-fn
                      (reg/update-agent! agent-id :agent/invoke-fn invoke-fn))
                    (when initial-session-id
                      (when session-file
                        (spit session-file initial-session-id))
                      (reg/update-agent! agent-id :agent/session-id initial-session-id)))
                  (if (and (map? result) (:agent/id result))
                    (json-response 201 {:ok true
                                        :agent-id agent-id
                                        :type (name agent-type)
                                        :session-id initial-session-id
                                        :session-file session-file
                                        :cwd requested-cwd
                                        :model model
                                        :memory-domain memory-domain})
                    (json-response 409 {:ok false
                                        :err "registration-failed"
                                        :message (str "Could not register: " agent-id)}))))))))))))

(defn- restore-agent!
  "Build the same local seat for both endpoints. Plain registration supplies
   registration options and can only insert, even if a concurrent request wins."
  [payload config registration]
  (let [register-only? (some? registration)]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"})
      (let [agent-id (some-> (or (:agent-id payload) (get payload "agent-id"))
                             str str/trim not-empty)
            agent-type (some-> (or (:type payload) (get payload "type"))
                               parse-keyword)
            delivery-mode (or (some-> (or (:delivery-mode payload)
                                           (get payload "delivery-mode"))
                                      parse-keyword)
                              :push)
            initial-session-id (some-> (or (:session-id payload)
                                           (get payload "session-id"))
                                       str str/trim not-empty)
            requested-cwd (some-> (or (:cwd payload) (get payload "cwd"))
                                  str str/trim not-empty)
            campaign-id (some-> (or (:campaign-id payload)
                                    (get payload "campaign-id"))
                                str str/trim not-empty)
            mission-id (some-> (or (:mission-id payload)
                                   (get payload "mission-id"))
                               str str/trim not-empty)
            excursion-id (some-> (or (:excursion-id payload)
                                     (get payload "excursion-id"))
                                 str str/trim not-empty)
            emacs-socket (some-> (or (:emacs-socket payload)
                                     (get payload "emacs-socket"))
                                 str str/trim not-empty)
            requested-model (some-> (or (:model payload) (get payload "model"))
                                    str str/trim not-empty)
            requested-sandbox (some-> (or (:sandbox payload) (get payload "sandbox"))
                                      str str/trim not-empty)
            requested-approval-policy (some-> (or (:approval-policy payload)
                                                  (get payload "approval-policy"))
                                              str str/trim not-empty)
            memory-domain (or
                           (some-> (or (:memory-domain payload)
                                       (get payload "memory-domain"))
                                   parse-keyword)
                           ((requiring-resolve
                             'futon3c.agents.memory-provisioning/domain-for)
                            agent-id))
            raw-metadata (or (:metadata payload) (get payload "metadata") {})
            raw-contracts (or (:agency/contracts payload)
                              (get payload "agency/contracts")
                              (:agency/contracts raw-metadata)
                              (get raw-metadata "agency/contracts"))
            restored-detached? (true? (or (:restored-detached? payload)
                                          (get payload "restored-detached?")))
            apparatus? (= :wm agent-type)
            session-file (when-not apparatus?
                           (some-> (or (:session-file payload)
                                       (get payload "session-file")
                                       (default-session-file-for-agent
                                        agent-type agent-id))
                                   str str/trim not-empty))
            existing (when agent-id (reg/get-agent agent-id))
            ;; A restore that says nothing about the model keeps the one the seat
            ;; already runs on. Most callers omit it — claude-repl.el's attach and
            ;; emacs-agency-restore both send agent-id/type/cwd and no model — and
            ;; rebuilding the invoke-fn without it moved the seat to the CLI's
            ;; default while the merged metadata still read "fable": the roster,
            ;; the voxterm chip and the operator all agreed on a model the process
            ;; was not running (2026-08-29). Silent, and invisible until a bill.
            model (or requested-model
                      (let [m (:agent/metadata existing)]
                        (some-> (or (:model m) (get m "model"))
                                str str/trim not-empty)))
            sandbox (or requested-sandbox
                        (let [m (:agent/metadata existing)]
                          (some-> (or (:sandbox m) (get m "sandbox"))
                                  str str/trim not-empty)))
            approval-policy (or requested-approval-policy
                                (let [m (:agent/metadata existing)]
                                  (some-> (or (:approval-policy m)
                                              (get m "approval-policy"))
                                          str str/trim not-empty)))
            restore-session-id (or initial-session-id
                                   (:agent/session-id existing))
            effective-cwd (or (when (= :claude agent-type)
                                (claude-session-cwd restore-session-id))
                              requested-cwd)]
        (cond
          (nil? agent-id)
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? agent-type)
          (json-response 400 {:ok false :err "missing-type"
                              :message "type is required"})

          (not (#{:push :inbox} delivery-mode))
          (json-response 400 {:ok false :err "invalid-delivery-mode"
                              :message "delivery-mode must be push or inbox"})

          (federation/remote-homed-agent-id? agent-id)
          (remote-home-refusal-response agent-id)

          (and register-only? existing)
          (registration-response agent-id false (reg/duplicate-registration agent-id))

          :else
          (let [sid-atom (make-session-id-atom initial-session-id session-file)
                session-reset-fn (make-session-reset-fn session-file sid-atom)
                factory-error (volatile! nil)
                invoke-fn (when-not apparatus?
                            (try
                              (make-local-agent-invoke-fn
                               agent-type
                               {:agent-id agent-id
                                :session-file session-file
                                :initial-session-id initial-session-id
                                :session-id-atom sid-atom
                                :requested-cwd effective-cwd
                                :emacs-socket emacs-socket
                                :model model
                                :sandbox sandbox
                                :approval-policy approval-policy
                                :memory-domain memory-domain
                                :evidence-store (evidence-store-for-config config)
                                :irc-send-fn (:irc-send-fn config)})
                              (catch Throwable e
                                (println "[agent-restore] factory failed" agent-type agent-id (.getMessage e))
                                (vreset! factory-error (or (.getMessage e) (.getName (class e))))
                                nil)))
                metadata (cond-> (merge {:auto-registered? true}
                                        (when (map? raw-metadata) raw-metadata))
                           (:home-site registration)
                           (assoc :home-site (keyword (:home-site registration)))
                           apparatus? (assoc :apparatus? true)
                           (= agent-type :codex) (assoc :require-execution? true)
                           session-file (assoc :session-file session-file)
                           effective-cwd (assoc :cwd effective-cwd)
                           campaign-id (assoc :campaign-id campaign-id)
                           mission-id (assoc :mission-id mission-id)
                           excursion-id (assoc :excursion-id excursion-id)
                           emacs-socket (assoc :emacs-socket emacs-socket)
                           model (assoc :model model)
                           sandbox (assoc :sandbox sandbox)
                           approval-policy (assoc :approval-policy approval-policy)
                           memory-domain (assoc :memory-domain memory-domain)
                           (seq raw-contracts) (assoc :agency/contracts raw-contracts)
                           restored-detached? (assoc :restore/state :restored/detached
                                                     :restore/restored-at (str (java.time.Instant/now))))]
            (if (and (nil? invoke-fn) (not apparatus?))
              (json-response 500 {:ok false
                                  :err "restore-failed"
                                  :type (name agent-type)
                                  :message (str "Could not build " (name agent-type) " invoke-fn for " agent-id
                                                (if-let [cause @factory-error]
                                                  (str ": " cause)
                                                  " (factory returned nil)"))})
              (if existing
                (let [effective-session-id (or initial-session-id
                                               (:agent/session-id existing))
                      metadata* (cond-> (merge (or (:agent/metadata existing) {})
                                               metadata)
                                  true (dissoc :remote? "remote?"
                                               :proxy? "proxy?"
                                               :remote-proxy? "remote-proxy?"
                                               :origin-url "origin-url"
                                               :ws-bridge? "ws-bridge?"
                                               :note "note")
                                  (nil? campaign-id) (dissoc :campaign-id "campaign-id")
                                  (nil? mission-id) (dissoc :mission-id "mission-id")
                                  (nil? excursion-id) (dissoc :excursion-id "excursion-id"))
                      result (reg/update-agent!
                              agent-id
                              :agent/type agent-type
                              :agent/delivery-mode delivery-mode
                              :agent/invoke-fn invoke-fn
                              :agent/session-reset-fn session-reset-fn
                              :agent/capabilities (get default-capabilities agent-type [])
                              :agent/metadata metadata*
                              :agent/session-id effective-session-id
                              :agent/status (if restored-detached?
                                              :restored
                                              (:agent/status existing)))]
                  (when (and session-file effective-session-id)
                    (spit session-file effective-session-id))
                  (if (and (map? result) (= false (:ok result)))
                    (json-response 409 {:ok false
                                        :err "restore-failed"
                                        :message (str "Could not refresh: " agent-id)
                                        :detail result})
                    (json-response 200 {:ok true
                                        :action "updated"
                                        :agent-id agent-id
                                        :type (name agent-type)
                                        :session-id effective-session-id
                                        :session-file session-file
                                        :cwd effective-cwd})))
                (let [result (reg/register-agent!
                              {:agent-id {:id/value agent-id :id/type :continuity}
                               :type agent-type
                               :delivery-mode delivery-mode
                               :invoke-fn invoke-fn
                               :session-reset-fn session-reset-fn
                               :capabilities (or (:capabilities registration)
                                                 (get default-capabilities agent-type []))
                               :session-id initial-session-id
                               :metadata metadata})]
                  (when (and (map? result) (:agent/id result))
                    (when (and session-file initial-session-id)
                      (spit session-file initial-session-id))
                    (when restored-detached?
                      (reg/update-agent! agent-id :agent/status :restored)))
                  (cond
                    register-only? (registration-response agent-id false result)
                    (:agent/id result)
                    (json-response 201 {:ok true
                                        :action "registered"
                                        :agent-id agent-id
                                        :type (name agent-type)
                                        :session-id initial-session-id
                                        :session-file session-file
                                        :cwd effective-cwd})
                    :else
                    (json-response 409 {:ok false
                                        :err "restore-failed"
                                        :message (str "Could not restore: " agent-id)
                                        :detail result})))))))))))

(defn- handle-agent-restore
  "POST /api/alpha/agents/restore — rehydrate or refresh an exact agent identity."
  [request config]
  (restore-agent! (parse-json-map (read-body request)) config nil))

(defn- handle-agent-rebind
  "POST /api/alpha/agents/:id/rebind — update an agent's invoke-fn socket.
   Body: {\"emacs-socket\": \"workspace1\"}
   Recreates the invoke-fn with the new emacs-socket so blackboard calls
   go to the correct Emacs daemon."
  [_config agent-id request]
  (let [payload (parse-json-map (read-body request))
        emacs-socket (or (:emacs-socket payload) (get payload "emacs-socket"))]
    (if (str/blank? emacs-socket)
      (json-response 400 {:ok false :err "missing-emacs-socket"})
      (let [agent (reg/get-agent agent-id)]
        (if (nil? agent)
          (json-response 404 {:ok false :err "not-found"
                              :message (str "No agent: " agent-id)})
          (try
            (require 'futon3c.dev)
            (if-let [invoke-fn (make-local-agent-invoke-fn
                                :claude
                                {:agent-id agent-id
                                 :session-file (default-session-file-for-agent :claude agent-id)
                                 :initial-session-id (:agent/session-id agent)
                                 :emacs-socket emacs-socket
                                 ;; Carry the seat's model across the rebuild, for
                                 ;; the same reason /agents/restore does: this
                                 ;; endpoint is about the socket, and moving a
                                 ;; Fable seat back to the default model as a side
                                 ;; effect of rebinding it would be silent.
                                 :model (let [m (:agent/metadata agent)]
                                          (some-> (or (:model m) (get m "model"))
                                                  str str/trim not-empty))})]
              (do
                (reg/update-agent! agent-id
                                   :agent/invoke-fn invoke-fn
                                   :agent/metadata (assoc (or (:agent/metadata agent) {})
                                                          :emacs-socket emacs-socket))
                (json-response 200 {:ok true :agent-id agent-id
                                    :emacs-socket emacs-socket}))
              (json-response 500 {:ok false :err "make-fn-not-found"}))
            (catch Throwable e
              (json-response 500 {:ok false :err "rebind-failed"
                                  :message (.getMessage e)}))))))))

(defn- emit-invoke-evidence!
  "Historical emacs-chat transport envelope emitter.

   Disabled by policy: the Evidence Landscape is reserved for primary,
   semantic research records rather than transport-level prompt/response
   envelopes. Semantic turn evidence is recorded elsewhere (`chat-turn`,
   `context-retrieval`, invoke lifecycle, etc.)."
  [_evidence-store _author _text _session-id & {:keys [_mission-id]}]
  nil)

(defn- emit-review-snapshot!
  "Emit a portfolio snapshot evidence entry after a successful review.
   Stores compact mission id+status pairs for diffing between reviews.
   Fire-and-forget: runs in a future so HTTP handler threads are never
   blocked by XTDB indexing delays."
  [evidence-store author review-result]
  (when evidence-store
    (future
      (try
        (let [missions (get review-result "portfolio/missions"
                         (:portfolio/missions review-result))
              summary (get review-result "portfolio/summary"
                        (:portfolio/summary review-result))
              coverage (get review-result "portfolio/coverage"
                         (:portfolio/coverage review-result))
              ;; Compact form: just id + status per mission
              compact-missions (vec (for [m (or missions [])]
                                     (let [mid (or (get m "mission/id")
                                                   (:mission/id m) "?")
                                           status (or (get m "mission/status")
                                                      (:mission/status m) "unknown")]
                                       {:mission/id mid :mission/status status})))]
          (boundary/append! evidence-store
                          {:evidence/id (str "e-review-" (UUID/randomUUID))
                           :evidence/subject {:ref/type :portfolio :ref/id "global"}
                           :evidence/type :coordination
                           :evidence/claim-type :observation
                           :evidence/author (or author "mission-control")
                           :evidence/at (str (Instant/now))
                           :evidence/body {:event :portfolio-review-snapshot
                                           :portfolio/missions compact-missions
                                           :portfolio/summary summary
                                           :portfolio/coverage coverage}
                           :evidence/tags [:review :portfolio-snapshot]}))
        (catch Exception e
          (println (str "[review] snapshot emit warning: " (.getMessage e))))))))

;; --- Provenance edge (E-patch-agent-evidence-leaks) ---------------------------
;; Every mesh-injected turn is born carrying its coordination edge so no downstream
;; consumer can mistake a non-operator turn for an operator one. From/To/Origin are
;; TOTAL (always stamped); the keep/drop rule is the single predicate
;; "operator ∈ {From,To}". Origin resolves the role of From and never returns nil.
(defn- resolve-origin
  "Classify at routing time; unknown callers are never guessed to be agents."
  [caller surface]
  (name (:kind (origin/source {:caller caller :surface surface
                               :registered-agent? (boolean (reg/get-agent (str caller)))}))))

(defn- pattern-prompt-fact
  [{:segment/keys [value header]}]
  (if-let [[_ _ score tail]
           (and (string? header)
                (re-matches #"retrieved\s+(\S+)\s+(\S+)(.*)" header))]
    (str "pattern " value " (retrieved, score " score tail ")")
    (str "pattern " value (when-not (str/blank? header) (str " (" header ")")))))

;; --- The retrieved pattern's own text in the header (Joe, 2026-12-07) -----------
;; Until this date the header carried only the pattern's NAME and score. An agent
;; had to look the file up to know what the pattern says, nothing asked it to, and
;; claude-4 confirmed it had read none of the five retrieved in its session. The
;; block below puts the conclusion, IF and THEN under the Prompt: line and asks
;; for one line in the reply. The Prompt: line itself is unchanged, so its
;; readers (scripts/turn_frames.py HEADER_RE, voxterm/xiang_cascade.py) still match.
(def ^:dynamic *pattern-library-dir*
  "Seam for tests; nil means FUTON3_LIBRARY_DIR, else ~/code/futon3/library."
  nil)

(def ^:private pattern-part-max-chars 700)

(defn- line-indent [line]
  (count (re-find #"^\s*" (str line))))

(defn- flexiarg-part
  "Text of one labelled part of a flexiarg (`! conclusion:`, `+ IF:`, `+ THEN:`)
   from LINES, joined to one line, or nil when the part is absent or empty.
   The part runs until the next `+ label:` / `! label:` line indented no deeper
   than its own label, or an `@directive`.

   A part may hold sub-sections: `+ NAME:` lines indented deeper than the label
   (98 patterns write `THEN: ... (see substructure below)` and put the content
   there; futon-theory/symbolic-individuation, 2026-12-07, showed only that
   sentence). The part's own text is kept and the sub-sections are listed by
   name, since their bodies run to a hundred lines; the agent is told to read
   the file."
  [lines label]
  (let [start (re-pattern (str "(?i)^\\s*[!+]\\s*" (java.util.regex.Pattern/quote label)
                               ":\\s*(.*)$"))
        [head & more] (drop-while #(not (re-matches start %)) lines)]
    (when head
      (let [;; `! conclusion:` sits above the `+` parts, so every part ends it;
            ;; only a `+` part can hold deeper `+` sub-sections.
            own (if (re-find #"^\s*!" head) Long/MAX_VALUE (line-indent head))
            label-line? #(re-find #"^\s*[!+]\s*[\w-]+:" %)
            body (take-while #(not (or (re-find #"^@\w" %)
                                       (and (label-line? %) (<= (line-indent %) own))))
                             more)
            [direct nested] (split-with (complement label-line?) body)
            sub-names (->> nested
                      (keep #(second (re-find #"^\s*[!+]\s*([\w-]+):" %)))
                      (remove #(re-matches #"(?i)evidence" %))
                      distinct)
            text (-> (str/join " " (cons (second (re-matches start head)) direct))
                     (str/replace #"\s+" " ")
                     str/trim)
            text (if (> (count text) pattern-part-max-chars)
                   (str (subs text 0 pattern-part-max-chars) " [cut; read the file]")
                   text)
            text (if (seq sub-names)
                   (str/trim (str text " [sub-sections, read the file: "
                                  (str/join ", " sub-names) "]"))
                   text)]
        (when-not (str/blank? text) text)))))

(defn- pattern-source-lines
  "The lines of pattern ID under library DIR, with the path shown to the agent:
   <id>.flexiarg when it exists, else the `@arg <id>` section of a .multiarg
   file in the id's directory (fulab/pattern-propose lives in
   fulab/fulab-patterns.multiarg; the first version of this block looked only
   for the .flexiarg and so showed nothing for it, 2026-12-07)."
  [^java.io.File dir id]
  (let [file (io/file dir (str id ".flexiarg"))]
    (if (.isFile file)
      {:path (str id ".flexiarg") :lines (str/split-lines (slurp file :encoding "UTF-8"))}
      (let [subdir (.getParentFile file)
            head? #(= (str "@arg " id) (str/trim %))]
        (some (fn [^java.io.File f]
                (let [section (->> (str/split-lines (slurp f :encoding "UTF-8"))
                                   (drop-while (complement head?))
                                   rest
                                   (take-while #(not (str/starts-with? (str/triml %) "@arg "))))]
                  (when (seq section)
                    {:path (str (.getName subdir) "/" (.getName f) ", @arg " id)
                     :lines (vec section)})))
              (->> (.listFiles subdir)
                   (filter #(str/ends-with? (.getName ^java.io.File %) ".multiarg"))
                   (sort-by #(.getName ^java.io.File %))))))))

(defn- pattern-library-dir ^java.io.File []
  (io/file (or *pattern-library-dir*
               (System/getenv "FUTON3_LIBRARY_DIR")
               (str (System/getProperty "user.home") "/code/futon3/library"))))

(defn- pattern-shown-text
  "{:pattern :path :sha256} for the source text of a :pattern segment's pattern
   as it is on disk now -- the whole .flexiarg, or its section of a .multiarg."
  [{:segment/keys [value]}]
  (try
    (let [id (some-> value str (str/replace #"^~" "") (str/replace #"\?$" ""))]
      (when-let [{:keys [path lines]} (and id (not (str/includes? id ".."))
                                           (pattern-source-lines (pattern-library-dir) id))]
        (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                              (.getBytes (str/join "\n" lines) "UTF-8"))]
          {:pattern id :path path
           :sha256 (apply str (map #(format "%02x" %) digest))})))
    (catch Throwable _ nil)))

(defn- pattern-id [value]
  (some-> value str (str/replace #"^~" "") (str/replace #"\?$" "")))

(defn- pattern-card
  "A compact, content-addressed candidate card, or nil for an unreadable id."
  [id]
  (try
    (when (and id (re-matches #"[\p{L}\p{N}_-]+(?:/[\p{L}\p{N}_.-]+)+" id)
               (not (str/includes? id "..")))
      (when-let [{:keys [path lines]} (pattern-source-lines (pattern-library-dir) id)]
        (let [title (some #(second (re-matches #"\s*@title\s+(.+?)\s*" %)) lines)
              conclusion (flexiarg-part lines "conclusion")
              digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                              (.getBytes (str/join "\n" lines) "UTF-8"))]
          {:pattern id :title (or title id) :conclusion conclusion :path path
           :sha256 (apply str (map #(format "%02x" %) digest))})))
    (catch Throwable _ nil)))

(defn- pattern-candidate-cards
  [{:segment/keys [value ranked]}]
  (let [primary (pattern-id value)
        ids (->> (concat [primary] (map :id ranked))
                 (keep pattern-id) distinct (take 3))]
    (vec (keep pattern-card ids))))

(defn- pattern-choice-block [cards]
  (when (seq cards)
    (str "Pattern candidates (choose from title and context; `none` is valid):\n"
         (apply str
                (map-indexed
                 (fn [i {:keys [pattern title conclusion]}]
                   (str "  " (inc i) ". " pattern " — " title
                        (when-not (str/blank? conclusion) (str " — " conclusion)) "\n"))
                 cards))
         "  none — no candidate fits this turn\n"
         "Before acting, choose one. End your reply with exactly one fixed-form line.\n"
         "If you chose a candidate, the line is:\n"
         "  Pattern <chosen-id>: applied | adapted | rejected | rejected (text) | obvious"
         " — <what it changed, or why you rejected it>\n"
         "If no candidate fits, the line is:\n"
         "  Pattern choice: none — <why no candidate fits>\n")))

(defn- pattern-read-block
  "The header block for a :pattern segment: the pattern's conclusion, IF and THEN
   read from its flexiarg, then the instruction. Nil when the id is not a plain
   library id, the file is missing, or it has neither a conclusion nor a THEN --
   an instruction to read a pattern is only issued with the text beside it."
  [{:segment/keys [value quote]}]
  (try
    (let [id (some-> value str (str/replace #"^~" "") (str/replace #"\?$" ""))]
      (when (and id (re-matches #"[\p{L}\p{N}_-]+(?:/[\p{L}\p{N}_.-]+)+" id) (not (str/includes? id "..")))
        (let [dir (io/file (or *pattern-library-dir*
                               (System/getenv "FUTON3_LIBRARY_DIR")
                               (str (System/getProperty "user.home") "/code/futon3/library")))]
          (when-let [{:keys [path lines]} (pattern-source-lines dir id)]
            (let [texts (into {} (keep (fn [label]
                                         (when-let [text (flexiarg-part lines label)]
                                           [label text])))
                              ["conclusion" "IF" "THEN"])
                  ;; Many devmap patterns give the same sentence as conclusion
                  ;; and THEN (devmap-coherence/ifr-f0-sati, 2026-12-07); print
                  ;; it once, as the THEN.
                  texts (if (= (get texts "conclusion") (get texts "THEN"))
                          (dissoc texts "conclusion")
                          texts)
                  parts (keep (fn [label]
                                (when-let [text (get texts label)]
                                  (str "  " label ": " text "\n")))
                              ["conclusion" "IF" "THEN"])]
              (when (some #(or (str/starts-with? % "  conclusion:")
                               (str/starts-with? % "  THEN:")) parts)
                (str "Pattern ~" id " (futon3/library/" path "):\n"
                     ;; 驴 grounds each pick in the operator's own words; show
                     ;; them so the agent can see why this pattern is here.
                     (when-not (str/blank? (str quote))
                       (str "  picked for the operator's words: \""
                            (str/replace (str quote) #"\s+" " ") "\"\n"))
                     (apply str parts)
                     ;; One fixed form (2026-12-07): on the first day agents
                     ;; wrote the line on 108 of 132 replies, opening it seven
                     ;; different ways. The four words are those of
                     ;; futon2.aif.pattern-application, so a line can become
                     ;; that event.
                     "Pattern use: read the primary pattern above before acting; the candidate"
                     " choice instructions follow.\n"
                     "(applied: you followed its THEN. adapted: you used it with a change."
                     " rejected: it does not fit this turn; give the reason. obvious: you"
                     " would have done the same without it. If the pattern text itself is"
                     " wrong or stale, write rejected (text) and edit the file.)\n")))))))
    (catch Throwable _ nil)))

(defn- memory-prompt-fact
  "狗 pre-hook segment → Prompt-line fact. Items render as
   `memory ~<project>/<slug> (<why>); also ...` from the segment header;
   a not-ready cache reads `memory: not ready`; a turn with no memory
   items is OMITTED from the line (the typed absence is still recorded
   as :dog_recall on the 象 turn record). The rule lives in
   dog-provider/prompt-fact so it is unit-tested without loading this
   namespace; a segment whose items exist but whose header is missing
   gets its label rebuilt from the items — never a bare `memory`
   (Joe's E-futon-questions turn, 2026-11-11)."
  [segment]
  (dog-provider/prompt-fact segment))

(defn- payload-turn-record-id
  "The optional 象 turn-record id on an invoke body (form turn-XXXXXX, from
   POST /api/alpha/xiang/turns). Not turn-id: that is the job id."
  [payload]
  (some-> (or (:turn-record-id payload) (get payload "turn-record-id")) str))

(defn- prompt-facts-line
  ([agent-id session-id surface]
   (prompt-facts-line agent-id session-id surface nil))
  ([agent-id session-id surface {:keys [turn-record-id job-id origin] :as opts}]
   (when (and (not (str/blank? (str agent-id)))
             (not (str/blank? (str session-id)))
             (not (prompt-line/analysis-seat? agent-id)))
     (try
       (let [segments (:segments (prompt-line/render!
                                 (cond-> {:agent-id (str agent-id)
                                          :session-id (str session-id)
                                          :surface surface}
                                   turn-record-id (assoc :turn-record-id (str turn-record-id)
                                                         :job-id (some-> job-id str)))))
             ;; E1 / I8 (M-pattern-donkey, Joe 2026-12-08): a turn without an
             ;; operator side carries no pattern fact and no pattern block.
             ;; wrap-surface-header always passes the resolved :origin; an
             ;; absent :origin key keeps the pre-E1 behaviour for direct callers.
             segments (if (or (not (contains? opts :origin))
                              (= "operator" origin))
                        segments
                        (remove #(= :pattern (:segment/id %)) segments))
            facts (into [] (keep (fn [{:segment/keys [id header] :as segment}]
                                    (cond
                                      (= :pattern id) (pattern-prompt-fact segment)
                                      (= :memory id) (memory-prompt-fact segment)
                                      :else (str (name id)
                                                 (when-not (str/blank? header) (str " " header))))))
                        segments)]
         (when (seq facts)
           (let [shown (some (fn [segment]
                               (when-let [block (pattern-read-block segment)]
                                 {:block block :segment segment}))
                             (filter #(= :pattern (:segment/id %)) segments))]
             ;; I5: the pick records which text was printed beside the request.
             (when (and shown turn-record-id)
               (when-let [text (pattern-shown-text (:segment shown))]
                 (prompt-line/note-shown-text! turn-record-id job-id text)))
             (let [cards (when shown (pattern-candidate-cards (:segment shown)))]
               (when (and turn-record-id (seq cards))
                 (prompt-line/note-shown-candidates!
                  turn-record-id job-id
                  (mapv #(select-keys % [:pattern :path :sha256]) cards)))
               (str "Prompt: " (str/join "; " facts) "\n" (:block shown)
                    (pattern-choice-block cards))))))
       (catch Throwable _ nil)))))

(defn- wrap-surface-header
  "Prepend an authoritative surface header to PROMPT when SURFACE is non-nil.
   This ensures the agent sees a consistent, unambiguous surface declaration
   on every turn — even when session history has messages from other surfaces.
   Also includes the agent's pattern backpack if any patterns are active.
   RENDER-TARGET, when given, is {:turn-record-id :job-id}: the prompt-line
   render appends its pattern set and the job id to that 象 turn record."
  ([prompt surface caller]
   (wrap-surface-header prompt surface caller nil nil nil))
  ([prompt surface caller agent-id]
   (wrap-surface-header prompt surface caller agent-id nil nil))
  ([prompt surface caller agent-id thread]
   (wrap-surface-header prompt surface caller agent-id thread nil))
  ([prompt surface caller agent-id thread session-id]
   (wrap-surface-header prompt surface caller agent-id thread session-id nil))
  ([prompt surface caller agent-id thread session-id render-target]
   (if (and surface (not (str/blank? (str surface))))
     (let [backpack (when agent-id
                      (some-> (get @reg/!registry (str agent-id))
                              :agent/metadata :backpack seq))
           ;; Will this turn's response be auto-delivered back to the caller? If so,
           ;; the agent must NOT also manually bell the caller (double-delivery — the
           ;; 2026-06-26 claude-11 dup). Drives the reply contract below.
           auto-routes? (and (:bell-id thread)
                             (reply-auto-routes? agent-id caller))
           origin (resolve-origin caller surface)]
       (str "--- CURRENT TURN ---\n"
            "Surface: " surface "\n"
            ;; Provenance edge (E-patch-agent-evidence-leaks): From/To/Origin are TOTAL —
            ;; always stamped, so an unmarked turn can never default to operator. Edge is the
            ;; join-key into the durable coordination ledger (= job-id; see record-invoke-edge!).
            "From: " (let [c (some-> caller str str/trim)]
                       (if (str/blank? c) "unknown-agent" c)) "\n"
            "To: " (let [t (some-> agent-id str str/trim)]
                     (if (str/blank? t) "unknown-agent" t)) "\n"
            "Origin: " origin "\n"
            (when-let [edge (:edge thread)]
              (str "Edge: " edge "\n"))
            ;; Caller retained as a legacy alias of From for back-compat with existing parsers.
            (when (and caller (not (str/blank? (str caller))))
              (str "Caller: " caller "\n"))
            (prompt-facts-line agent-id session-id surface
                               (assoc (or render-target {}) :origin origin))
            (when-let [notice (turn-notice/take! agent-id session-id)]
              (str (:notice/text notice) "\n"))
            ;; Reply-delivery contract: when the response auto-routes, say so EXPLICITLY
            ;; and forbid a manual re-send — independent of bell-router, since the dup
            ;; happened with bell-router off (the agent re-sent defensively).
            (when auto-routes?
              (str "Reply delivery: your response this turn is delivered back to " caller
                   " automatically as a completion bell. Just respond — do NOT also "
                   "bell/whistle " caller " to deliver the same answer (that double-delivers; "
                   "bell " caller " yourself only to open a genuinely NEW thread).\n"))
            ;; Warrant rides the handoff (test-registry): render the handoff's
            ;; warrant status right after the caller/reply-delivery lines so the
            ;; reviewer sees entry ids, lanes and base shas without searching.
            (when-let [w (:warrants thread)]
              (warrant/render-warrant-lines w))
            ;; bell-router: thread context so the recipient can thread the bell and
            ;; reply IN-THREAD (no crossing). NEW request shows the id to reply-to —
            ;; but only instructs a MANUAL reply-bell when the response won't auto-route.
            (when (and (bell-router-enabled?) (:bell-id thread))
              (cond
                (:in-reply-to thread)
                (str "Thread: bell `" (:bell-id thread) "` — REPLY to bell `"
                     (:in-reply-to thread) "`\n")
                auto-routes?
                (str "Thread: bell `" (:bell-id thread) "` — NEW request from " caller
                     ". Just respond to answer in-thread (auto-routes back).\n")
                :else
                (str "Thread: bell `" (:bell-id thread) "` — NEW request. To answer "
                     "in-thread, bell/whistle " caller " with in-reply-to=`"
                     (:bell-id thread) "`.\n")))
            (when (and (typed-bells-enabled?) (:type thread))
              (str "Type: " (name (:type thread))
                   (when (:ref thread)
                     (str " — help resolve ArSE `" (:ref thread) "`"))
                   "\n"))
            (when (seq backpack)
              (str "Backpack: "
                   (str/join ", " (map (fn [{:keys [sigil pattern]}]
                                         (str "[" sigil "] " pattern))
                                       backpack))
                   "\n"))
            "---\n\n"
            prompt))
     prompt)))

(defn- emacs-buffer-summary
  [projection]
  (let [summary (:buffer-summary projection)
        buffer-surface (:buffer-surface projection)
        buffer (:buffer buffer-surface)
        user-cursor (:user-cursor buffer-surface)
        agent-cursor (:agent-cursor buffer-surface)]
    (or (some-> summary str str/trim not-empty)
        (when (map? buffer-surface)
          (format "buffer=%s user=(line %s col %s point %s) remote=%s"
                  (or (:name buffer) "?")
                  (or (:line user-cursor) "?")
                  (or (:column user-cursor) "?")
                  (or (:point user-cursor) "?")
                  (if (map? agent-cursor)
                    (format "(line %s col %s point %s)"
                            (or (:line agent-cursor) "?")
                            (or (:column agent-cursor) "?")
                            (or (:point agent-cursor) "?"))
                    "nil"))))))

(defn- surface-projection-block
  "Render an agent-facing live surface projection block, if any."
  [agent-id]
  (when-let [projection (and agent-id
                             (reg/current-surface-projection (str agent-id)))]
    (when (= "emacs-cursor" (:surface projection))
      (str "Live surface projection:\n"
           "- Surface: Emacs smart cursor\n"
           (when-let [editor-id (some-> (:editor-id projection) str str/trim not-empty)]
             (str "- Editor: " editor-id "\n"))
           (when-let [mode (some-> (:mode projection) str str/trim not-empty)]
             (str "- Cursor mode: " mode "\n"))
           (when-let [buffer-summary (emacs-buffer-summary projection)]
             (str "- Read surface `buffer`: " buffer-summary "\n"))
           "- Write surface `minibuffer`: emit lines `MINIBUFFER: <text-or-json>` in your final response to send commands or messages back to Emacs.\n"
           "- Structured command: `MINIBUFFER: {\"command\":\"eval-sexp\",\"sexp\":\"(with-current-buffer \\\"*scratch*\\\" (buffer-name))\"}`.\n"
           "- E2E script command: `MINIBUFFER: {\"command\":\"run-script\",\"steps\":[{\"op\":\"switch-buffer\",\"buffer\":\"*codex-repl:codex-8*\"},{\"op\":\"forward-line\",\"count\":2},{\"op\":\"snapshot\"}]}`.\n"
           "- Example: `MINIBUFFER: {\"command\":\"refresh-context\"}` or `MINIBUFFER: Inspect current defun`.\n\n"))))

(defn- problem-conductor-contract-block
  "Render factual transport metadata for an agent's live conductor binding."
  [agent-id]
  (when-let [session-id (some-> (reg/get-agent (str agent-id))
                                :agent/session-id)]
    (let [{:keys [bound? problem-id cycle-id phase version]}
          (conductor-binding/status (str agent-id) session-id)]
      (when bound?
        (str "Problem-conductor surface contract:\n"
             "- Problem: " problem-id "\n"
             "- Cycle: " cycle-id "\n"
             ;; a cycle completed outside the route can leave a nil phase
             ;; momentarily; prompt assembly must never throw
             "- Current phase: " (if phase (name phase) "completed (sentinel)") "\n"
             "- Version: " version "\n"
             "- Delivery rule: effectful conductor operations are submitted as typed problem actions via /api/alpha/conductor/action with your action-id/cycle-id/version; reads are unrestricted.\n\n")))))

(defn- wrap-agent-facing-surface
  "Apply authoritative surface header plus any live agent-facing projection."
  ([prompt surface caller agent-id]
   (wrap-agent-facing-surface prompt surface caller agent-id nil nil))
  ([prompt surface caller agent-id thread]
   (wrap-agent-facing-surface prompt surface caller agent-id thread nil))
  ([prompt surface caller agent-id thread session-id]
   (wrap-agent-facing-surface prompt surface caller agent-id thread session-id nil))
  ([prompt surface caller agent-id thread session-id render-target]
   (str (wrap-surface-header "" surface caller agent-id thread session-id render-target)
        (or (surface-projection-block agent-id) "")
        (or (problem-conductor-contract-block agent-id) "")
        prompt)))

(defn- parse-minibuffer-directive
  [raw]
  (let [trimmed (some-> raw str str/trim)]
    (cond
      (str/blank? trimmed) nil
      (and (str/starts-with? trimmed "{")
           (str/ends-with? trimmed "}"))
      (try
        (let [parsed (json/parse-string trimmed true)]
          (when (map? parsed)
            parsed))
        (catch Exception _
          {:command "message"
           :message trimmed
           :prompt trimmed}))
      :else
      {:command "message"
       :message trimmed
       :prompt trimmed})))

(defn- extract-minibuffer-directives
  "Split RESULT-TEXT into visible text and routed MINIBUFFER directives."
  [result-text]
  (let [lines (str/split-lines (or result-text ""))]
    (reduce (fn [{:keys [visible directives]} line]
              (if-let [[_ payload] (re-matches #"^\s*MINIBUFFER:\s*(.+?)\s*$" line)]
                (if-let [directive (parse-minibuffer-directive payload)]
                  {:visible visible
                   :directives (conj directives directive)}
                  {:visible visible
                   :directives directives})
                {:visible (conj visible line)
                 :directives directives}))
            {:visible []
             :directives []}
            lines)))

(defn- maybe-route-surface-writes
  "Route agent-authored surface write directives and strip them from RESULT.
   Today this supports the canonical Emacs smart-cursor minibuffer seam."
  [agent-id result]
  (if-not (and (:ok result) (string? (:result result)))
    result
    (if-let [projection (and agent-id
                             (reg/current-surface-projection (str agent-id)))]
      (if (= "emacs-cursor" (:surface projection))
        (let [{:keys [visible directives]} (extract-minibuffer-directives (:result result))]
          (if (seq directives)
            (let [routed (doall
                          (map-indexed
                           (fn [idx directive]
                             (peripheral-events/send-peripheral-event!
                              (str agent-id)
                              :emacs-cursor
                              :minibuffer
                              (-> (cond-> directive
                                    (nil? (:request-id directive))
                                    (assoc :request-id (str "minibuffer-" idx)))
                                  (assoc :server-sent-at-ms
                                         (System/currentTimeMillis)))))
                           directives))
                  visible-result (str/join "\n" visible)]
              (cond-> (assoc result :result visible-result)
                true
                (update :invoke-meta #(assoc (or % {})
                                             :surface-write {:minibuffer-events (count directives)
                                                             :routed-events (count (filter true? routed))}))))
            result))
        result)
      result)))

(def ^:private task-mode-re
  #"(?i)\bmode:\s*task\b")

(def ^:private mission-work-re
  #"(?i)\b(task assignment|fm-\d{3}|falsify|prove|counterexample|state of play)\b")

(def ^:private planning-only-re
  #"(?i)\b(planning-only|not started|need clarification|need more context|cannot execute yet|blocked)\b")

(def ^:private bash-tool-name-re
  "Matches tool names that represent shell/command execution (Bash, bash, etc.)."
  #"(?i)\bbash\b")

(defn- tool-use-event?
  "True when a recorded job event is a tool_use event."
  [event]
  (= "tool_use" (str (:type event))))

(defn- event-names-bash?
  "True when a tool_use event's payload names a Bash-ish tool."
  [event]
  (let [tools (:tools event)
        previews (:previews event)]
    (or (some #(re-find bash-tool-name-re (str %)) tools)
        (some #(re-find bash-tool-name-re (str %)) previews))))

(defn- count-tool-use-events
  "Count tool_use events in EVENTS (a job's :events vector).
   Returns {:tool-events n :command-events m} where command-events is the
   subset of tool_use events whose payload names a Bash-ish tool."
  [events]
  (let [tool-events (filter tool-use-event? events)
        tool-count (count tool-events)
        command-count (count (filter event-names-bash? tool-events))]
    {:tool-events (long tool-count)
     :command-events (long command-count)}))

(defn- execution-evidence-from-ledger
  "Best-effort: derive execution evidence from a job's recorded stream events.
   Returns nil when the job is unknown or has no tool_use events. The ledger
   is in-memory and lost on restart — this is corroboration only."
  [job-id]
  (when (some? job-id)
    (let [events (:events (get-in @!invoke-jobs-ledger [:jobs job-id]))
          {:keys [tool-events command-events]} (count-tool-use-events events)]
      (when (pos? tool-events)
        {:executed true
         :tool-events tool-events
         :command-events command-events}))))

(defn- invoke-execution-evidence
  "Extract execution evidence map from invoke result metadata.

   When JOB-ID is supplied and the self-reported execution evidence (from
   :invoke-meta) is absent or reports zero tool-events, consult the job's
   recorded stream events as a best-effort fallback. The fallback may only
   UPGRADE evidence (absent/zero -> observed-positive), never downgrade."
  ([result]
   (invoke-execution-evidence result nil))
  ([result job-id]
   (let [invoke-meta (:invoke-meta result)
         execution (or (:execution invoke-meta) (get invoke-meta "execution"))
         raw-executed (or (:executed? execution) (get execution "executed?")
                         (:executed execution) (get execution "executed"))
         executed (cond
                    (boolean? raw-executed) raw-executed
                    (string? raw-executed) (boolean (parse-bool raw-executed))
                    :else (boolean raw-executed))
         tool-events (long (or (:tool-events execution) (get execution "tool-events") 0))
         command-events (long (or (:command-events execution) (get execution "command-events") 0))
         self-reported-positive? (or executed
                                     (pos? tool-events)
                                     (pos? command-events))
         fallback (when (not self-reported-positive?)
                    (execution-evidence-from-ledger job-id))]
     (cond
       (some? fallback) fallback
       :else {:executed executed
              :tool-events tool-events
              :command-events command-events}))))

(defn- enrich-result-with-stream-execution
  "Layer-1 source fix: populate :invoke-meta :execution on RESULT from the
   job's recorded tool_use stream events when the lane did not self-report
   execution telemetry (the claude lane currently does not; codex does).

   This runs BEFORE the execution gate (codex-task-no-execution?) so that an
   honest claude review that DID run tools is not refused. The ledger events
   are in-memory; on a fresh JVM the events are absent and this is a no-op,
   leaving the result unchanged. Mirrors the shape codex populates:
   {:executed true :tool-events n :command-events m}.

   Only UPGRADES — never overwrites existing self-reported execution evidence."
  [job-id result]
  (let [existing (or (get-in result [:invoke-meta :execution])
                     (get-in result [:invoke-meta "execution"]))
        existing-positive? (or (:executed? existing) (:executed existing)
                               (pos? (long (or (:tool-events existing) 0)))
                               (pos? (long (or (:command-events existing) 0))))]
    (if existing-positive?
      result
      (if-let [evidence (execution-evidence-from-ledger job-id)]
        (update result :invoke-meta
                #(assoc (or % {}) :execution evidence))
        result))))

(defn- agent-requires-execution?
  "Return true when AGENT-ID's declared role requires execution evidence.
   Reads the registered provider and metadata (futon3c.agency.roles), not the
   id's prefix: an id beginning \"codex\" is not evidence of anything."
  [agent-id]
  (roles/requires-execution? agent-id))

(defn- codex-task-no-execution?
  "True when an execution-enforced agent returns a task-mode reply with no evidence.
   Optional REQUIRE-EXECUTION? bypasses metadata lookup for pure tests. JOB-MODE,
   when supplied, is authoritative; prompt inference remains the legacy fallback."
  ([agent-id prompt result]
   (codex-task-no-execution? agent-id prompt result nil))
  ([agent-id prompt result require-execution?]
   (codex-task-no-execution? agent-id prompt result require-execution? nil))
  ([agent-id prompt result require-execution? job-mode]
   (let [text (some-> (:result result) str str/trim)
         {:keys [executed tool-events command-events]} (invoke-execution-evidence result)
         enforced? (if (some? require-execution?)
                     (boolean require-execution?)
                     (agent-requires-execution? agent-id))
         work-mode? (if (some? job-mode)
                      (= "work" (normalize-invoke-job-mode job-mode))
                      (let [p (str (or prompt ""))]
                        (or (boolean (re-find task-mode-re p))
                            (boolean (re-find mission-work-re p)))))]
    (and enforced?
         (string? prompt)
         work-mode?
         (string? text)
         (not (str/blank? text))
         (not (boolean (re-find planning-only-re text)))
         (not executed)
         (zero? tool-events)
         (zero? command-events)))))

(defn- result-error-message
  [result]
  (let [err (:error result)]
    (cond
      (map? err) (str (:error/message err))
      (some? err) (str err)
      :else "")))

(defn- claude-missing-conversation-result?
  [agent-id result]
  (and (not (:ok result))
       (string? agent-id)
       (roles/provider? agent-id :claude)
       (boolean
        (re-find #"No conversation found with session ID:"
                 (result-error-message result)))))

(defn- invoke-agent-with-session-recovery!
  "Invoke AGENT-ID, retrying once for Claude's stale resume-session failure.

   The retry is intentionally narrow. File/incoming session precedence remains
   unchanged for normal invokes; only the Claude CLI's authoritative
   \"No conversation found\" response clears backing continuity."
  [agent-id prompt invoke-options dispatch-id]
  (let [aid (str agent-id)
        invoke-options (assoc (or invoke-options {})
                              :dispatch-id (str dispatch-id))
        context (origin/source {:caller (:caller invoke-options)
                                :surface (get-in (ensure-invoke-jobs-ledger!) [:jobs dispatch-id :surface])
                                :registered-agent? (boolean (reg/get-agent (str (:caller invoke-options))))
                                :source-id dispatch-id})
        invoke! (fn [] (binding [origin/*input* context]
                         (reg/invoke-agent! aid prompt (assoc invoke-options :origin context))))
        first-result (invoke!)]
    (if (claude-missing-conversation-result? aid first-result)
      (let [reset-result (reg/reset-session! aid)]
        (if (:ok reset-result)
          (let [retry-result (invoke!)]
            (cond-> retry-result
              (map? retry-result)
              (assoc :session-recovery
                     {:reason "claude-missing-conversation"
                      :old-session-id (:old-session-id reset-result)})))
          first-result))
      first-result)))

(defn- build-invoke-response
  "Run a direct invoke and convert it to a Ring response map."
  [{:keys [payload agent-id prompt evidence-store]}]
  (let [caller (or (some-> payload :caller str)
                   (some-> payload (get "caller") str)
                   "http-caller")
        surface (or (some-> payload :surface str)
                    (some-> payload (get "surface") str))
        requested-job-id (or (:job-id payload) (get payload "job-id")
                             (:job_id payload) (get payload "job_id"))
        mission-id (or (:mission-id payload) (get payload "mission-id"))
        timeout-ms (some-> (or (:timeout-ms payload) (get payload "timeout-ms"))
                           long)
        model (some-> (or (:model payload) (get payload "model"))
                      str str/trim not-empty)
        ;; E-象-repl-cycle packet 1b: the 象 turn record this invoke renders
        ;; for (form turn-XXXXXX, from POST /api/alpha/xiang/turns); the
        ;; rendered pattern set is written onto exactly that record.
        turn-record-id (payload-turn-record-id payload)
        ev-opts (when mission-id [:mission-id mission-id])
        execution-started? (atom false)
        job-id (create-invoke-job! {:evidence-store evidence-store
                                    :requested-job-id requested-job-id
                                    :agent-id agent-id
                                    :prompt prompt
                                    :caller caller
                                    :surface surface
                                    :model model})]
    (try
      (when-not (mark-invoke-job-running! job-id)
        (throw (ex-info "invoke job is already running or terminal"
                        {:refusal :invoke-job-execution-reuse :job-id job-id})))
      (reset! execution-started? true)
      (register-job-worker! job-id (Thread/currentThread) nil)
      (let [session-id (some-> (reg/get-agent (str agent-id)) :agent/session-id)
            effective-prompt (wrap-agent-facing-surface prompt surface caller agent-id nil session-id
                                                        {:turn-record-id turn-record-id :job-id job-id})
            ;; Announced jobs reach this direct-invoke boundary from the agent's
            ;; turn drainer. Give them the same ledger observability as bell jobs:
            ;; compose with a stream consumer already installed by another surface,
            ;; and restore that exact consumer after this invoke finishes.
            aid (str agent-id)
            prev-sink (reg/get-invoke-event-sink aid)
            _ (reg/set-invoke-event-sink!
               aid
               (fn [event]
                 (try (record-job-stream-event! job-id event) (catch Throwable _))
                 (when prev-sink (try (prev-sink event) (catch Throwable _)))))
            _ (try (record-job-stream-event! job-id {:type "prompt" :text prompt})
                   (catch Throwable _))
            raw-result (try
                         (invoke-agent-with-session-recovery!
                          aid effective-prompt
                          {:timeout-ms timeout-ms :model model
                           :mission-id mission-id :evidence-store evidence-store
                           ;; Requisition-gated seats (kimi) exempt replies
                           ;; to their own bells and remind the caller.
                           :caller caller
                           :inherited-clock (get-in (ensure-invoke-jobs-ledger!)
                                                    [:jobs job-id :inherited-clock])} job-id)
                         (finally
                           (if prev-sink
                             (reg/set-invoke-event-sink! aid prev-sink)
                             (reg/clear-invoke-event-sink! aid))))
            result (maybe-route-surface-writes agent-id raw-result)
            result (enrich-result-with-stream-execution job-id result)
            sid (:session-id result)
            no-evidence? (and (:ok result)
                              (codex-task-no-execution?
                               agent-id effective-prompt result nil
                               (:mode (get-in (ensure-invoke-jobs-ledger!)
                                              [:jobs job-id]))))
            [terminal-state terminal-code terminal-message]
            (classify-terminal result no-evidence?)]
        (apply emit-invoke-evidence! evidence-store caller (str prompt) sid
               (or ev-opts []))
        ;; Record the direct-surface (http/emacs) receipt BEFORE finalize:
        ;; delivery records are first-write-wins (835c39cd0), and finalize's
        ;; caller-not-a-registered-seat poll fallback must only apply when no
        ;; more informative receipt exists.
        (record-http-delivery! {:agent-id agent-id
                                :caller caller
                                :surface surface
                                :job-id job-id
                                :result result})
        (finalize-invoke-job! job-id terminal-state terminal-code terminal-message result sid)
        (record-invoke-reply-absence! turn-record-id result)
        (if no-evidence?
          (json-response 502 {:ok false
                              :error "invoke-no-execution-evidence"
                              :message "codex task-mode reply had no execution evidence"
                              :session-id sid
                              :job-id job-id
                              :invoke-meta (:invoke-meta result)})
          (if (:ok result)
            (do
              (apply emit-invoke-evidence! evidence-store (str agent-id) (str (:result result)) sid
                     (or ev-opts []))
              (json-response 200 (cond-> {:ok true
                                          :job-id job-id
                                          :result (:result result)
                                          :session-id sid}
                                   (:invoke-meta result)
                                   (assoc :invoke-meta (:invoke-meta result))
                                   (:session-recovery result)
                                   (assoc :session-recovery (:session-recovery result)))))
            (let [err (:error result)
                  code (if (map? err) (:error/code err) :invoke-failed)
                  msg (if (map? err) (:error/message err) (str err))]
              (json-response (if (= :agent-not-found code) 404 502)
                             {:ok false
                              :job-id job-id
                              :error (name code)
                              :message msg})))))
      (catch Throwable t
        (if @execution-started?
          (do
            (finalize-invoke-job! job-id "failed" "invoke-error" (.getMessage t) {:ok false} nil)
            (record-invoke-reply-absence!
             turn-record-id
             {:ok false :error {:error/code :invoke-error :error/message (.getMessage t)}})
            (json-response 500 {:ok false
                                :job-id job-id
                                :error "invoke-error"
                                :message (.getMessage t)}))
          (json-response 409 {:ok false
                              :job-id job-id
                              :error "invoke-job-execution-reuse"
                              :message (.getMessage t)})))
      (finally
       (when @execution-started?
         (unregister-job-worker! job-id)
         (finish-controller-execution! job-id)
         ;; Only the execution owner may reset the agent status.
         (try (reg/mark-agent-idle! (str agent-id)) (catch Throwable _)))))))

(defn- run-invoke-job-body!
  "Execute a queued invoke job to terminal state.
   Used by async bell worker and can be reused by other async surfaces.
   Call run-invoke-job! rather than this: the wrapper refuses jobs that already
   reached a terminal state while they sat in the queue."
  [{:keys [job-id agent-id prompt caller surface timeout-ms mission-id evidence-store
           model reasoning-effort warrants note-wake?]}]
  (if-let [grant-refusal
           (let [job (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])]
             (expensive-grant/check-job
              {:caller caller :agent-id agent-id :model model
               :bellback-of (:bellback-of job)}
              {:get-job #(get-in (ensure-invoke-jobs-ledger!) [:jobs (str %)])}))]
    ;; Expensive model without a live session grant: refuse before the job
    ;; starts, in the same terminal shape as the Kimi requisition refusal
    ;; (failed + typed terminal-code; see E-expensive-model-grant).
    (let [message (:error/message grant-refusal)]
      (finalize-invoke-job! job-id "failed" "grant/required" message
                            {:ok false :error grant-refusal} nil)
      {:ok false
       :job-id job-id
       :error "grant/required"
       :message message
       :terminal-state "failed"
       :terminal-code "grant/required"
       :terminal-message message})
    (let [ev-opts (when mission-id [:mission-id mission-id])
          execution-started? (atom false)]
    (try
      (when-not (mark-invoke-job-running! job-id)
        (throw (ex-info "invoke job is already running or terminal"
                        {:refusal :invoke-job-execution-reuse :job-id job-id})))
      (reset! execution-started? true)
      (let [thread (let [bell? (= "bell" (some-> surface str str/trim))
                         job   (when bell? (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id]))]
                     ;; :edge (= job-id) is the join-key, carried on ALL surfaces; bell-router /
                     ;; typed-bell fields stay bell-only and flag-gated as before.
                     (cond-> {:edge job-id}
                       bell? (assoc :bell-id job-id
                                    :in-reply-to (:bellback-of job)
                                    :type (:bell-type job)
                                    :ref (:ref job))
                       ;; Warrant rides the handoff: the reviewer meets the
                       ;; warrant in the delivered turn header (see
                       ;; wrap-surface-header), without searching the registry.
                       (some? warrants) (assoc :warrants warrants)))
            session-id (some-> (reg/get-agent (str agent-id)) :agent/session-id)
            effective-prompt (wrap-agent-facing-surface prompt surface caller agent-id thread session-id)
            ;; Install a ledger-appending event sink for the duration of the
            ;; invoke so bell-seeded turns record text/tool_use events (the
            ;; invoke-stream path installs its own sink; bells had none, so
            ;; they ran unobservably). Composes with and restores any
            ;; existing sink rather than clobbering it.
            aid (str agent-id)
            prev-sink (reg/get-invoke-event-sink aid)
            _ (reg/set-invoke-event-sink!
               aid
               (fn [event]
                 (try (record-job-stream-event! job-id event) (catch Throwable _))
                 (when prev-sink (try (prev-sink event) (catch Throwable _)))))
            ;; Persist the raw caller prompt (not the surface-wrapped one)
            ;; into the job record for D-7 session rehydration.
            _ (try (record-job-stream-event! job-id {:type "prompt" :text prompt})
                   (catch Throwable _))
            raw-result (try
                         (supervise-invoke-future!
                          job-id timeout-ms
                          #(invoke-agent-with-session-recovery!
                            aid effective-prompt
                            {;; NO :timeout-ms here: for a supervised job the
                             ;; caller's response wait is the supervisor's soft
                             ;; cap (overrun + late result finalizes normally).
                             ;; Passing it down made reg/invoke-agent! detach
                             ;; after the response wait and return a timeout
                             ;; error as the turn's result — the job finalized
                             ;; "failed" and the real late result was lost
                             ;; (whistle-timeout-returns-pollable-supervised-job).
                             :model model :reasoning-effort reasoning-effort
                             :note-wake? note-wake?
                             :dispatch-kind (if (= "whistle" (str surface))
                                              :whistle
                                              :bell)
                             :mission-id mission-id :evidence-store evidence-store
                             :caller caller
                             :inherited-clock (get-in (ensure-invoke-jobs-ledger!)
                                                      [:jobs job-id :inherited-clock])}
                            job-id))
                         (finally
                           (if prev-sink
                             (reg/set-invoke-event-sink! aid prev-sink)
                             (reg/clear-invoke-event-sink! aid))))
            result (maybe-route-surface-writes agent-id raw-result)
            result (enrich-result-with-stream-execution job-id result)
            sid (:session-id result)
            no-evidence? (and (:ok result)
                              (codex-task-no-execution?
                               agent-id effective-prompt result nil
                               (:mode (get-in (ensure-invoke-jobs-ledger!)
                                              [:jobs job-id]))))
            [terminal-state terminal-code terminal-message]
            (classify-terminal result no-evidence?)]
        (apply emit-invoke-evidence! evidence-store caller (str prompt) sid
               (or ev-opts []))
        ;; HTTP direct responses are auto-delivered to caller; bell responses are not.
        ;; Record before finalize for the same first-write-wins reason as above.
        (record-http-delivery! {:agent-id agent-id
                                :caller caller
                                :surface surface
                                :job-id job-id
                                :result result})
        (finalize-invoke-job! job-id terminal-state terminal-code terminal-message result sid)
        (when (and (:ok result) (not no-evidence?))
          (apply emit-invoke-evidence! evidence-store (str agent-id) (str (:result result)) sid
                 (or ev-opts [])))
        {:ok true
         :job-id job-id
         :result result
         :session-id sid
         :no-execution-evidence? no-evidence?
         :terminal-state terminal-state
         :terminal-code terminal-code
         :terminal-message terminal-message})
      (catch Throwable t
        (if @execution-started?
          (do
            (finalize-invoke-job! job-id "failed" "invoke-error" (.getMessage t) {:ok false} nil)
            {:ok false
             :job-id job-id
             :error "invoke-error"
             :message (.getMessage t)})
          {:ok false
           :job-id job-id
           :error "invoke-job-execution-reuse"
           :message (.getMessage t)}))
      (finally
       (when @execution-started?
         ;; Only the owner registered for this execution may remove it.
         (unregister-job-worker! job-id)
         (finish-controller-execution! job-id)
         ;; Guarantee: every owned terminal outcome resets agent status.
         (try (reg/mark-agent-idle! (str agent-id)) (catch Throwable _))))))))

(defn- run-invoke-job!
  "Run JOB-ID unless it already ended while queued.

   POST /api/alpha/invoke/jobs/:id/cancel finalizes the ledger row immediately,
   but a queued job also sits in its agent's turn-queue, and the drainer used to
   reach it later and mark it running again — resurrecting a job the operator
   had stopped and putting the seat back to work under a `cancelled` row. The
   state read here is the same single-finalizer ledger the cancel writes."
  [{:keys [job-id agent-id] :as opts}]
  (let [state (some-> (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id]) :state str)]
    (if (or (= "held" state) (terminal-invoke-state? state))
      (do
        (println (str "[invoke] skipping " job-id " for " agent-id
                      ": already " state " before execution began"))
        {:ok false
         :job-id job-id
         :error "invoke-job-already-terminal"
         :state state
         :message (str "Job " job-id " was already " state
                       " when the queue reached it; not run.")})
      (run-invoke-job-body! opts))))

(defn- handle-invoke
  "POST /api/alpha/invoke — invoke a registered agent directly.
   Body: {\"agent-id\": \"claude-1\", \"prompt\": \"hello\",
          \"surface\": \"irc\", \"caller\": \"joe\"}
   Returns the invoke-fn result: {\"ok\": true, \"result\": \"...\", \"session-id\": \"...\"}
   or error: {\"ok\": false, \"error\": \"...\", \"message\": \"...\"}

   When `surface` is provided, an authoritative surface header is prepended
   to the prompt so the agent always knows which surface the current turn
   came from — regardless of what previous turns in the session said.

   This is the direct invocation endpoint — the futon3c equivalent of futon3's
   POST /agency/page. Both Emacs and IRC peripherals route through this.
   Emits evidence entries for both prompt and response (parity with IRC transport)."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            prompt (or (:prompt payload) (get payload "prompt"))
            evidence-store (evidence-store-for-config config)
            invoke-opts {:payload payload
                         :agent-id agent-id
                         :prompt prompt
                         :evidence-store evidence-store}]
        (cond
          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? prompt)
          (json-response 400 {:ok false :err "missing-prompt"
                              :message "prompt is required"})

          (:async-channel request)
          (let [invoked? (atom false)]
            (hk/as-channel request
              {:on-open
               (fn [channel]
                 (when (compare-and-set! invoked? false true)
                   (try
                     (.submit invoke-executor
                              ^Runnable
                              (fn []
                                (try
                                  (hk/send! channel (build-invoke-response invoke-opts))
                                  (catch Throwable t
                                    (println (str "[invoke] async error: " (.getMessage t)))
                                    (flush)
                                    (hk/send! channel
                                              (json-response 500 {:ok false
                                                                  :error "invoke-error"
                                                                  :message (.getMessage t)}))))))
                     (catch Throwable t
                       (println (str "[invoke] async submit error: " (.getMessage t)))
                       (flush)
                       (hk/send! channel
                                 (json-response 503 {:ok false
                                                     :error "invoke-submit-failed"
                                                     :message (.getMessage t)}))))))}))

          :else
          (try
            (build-invoke-response invoke-opts)
            (catch Throwable t
              (println (str "[invoke] sync error: " (.getMessage t)))
              (flush)
              (json-response 500 {:ok false
                                  :error "invoke-error"
                                  :message (.getMessage t)}))))))))


;; -- E-pilot-hop-trigger-wiring §(5): agency hop HTTP endpoints --------------
;;
;; Thin wrappers around futon3c.agency.registry/hop! and hop-back!.  Body:
;;   POST /api/alpha/agency/hop      {"agent-id": "claude-1", "to-peripheral": "street-sweeper"}
;;   POST /api/alpha/agency/hop-back {"agent-id": "claude-1"}
;;
;; Returns the registry result + (best-effort) the emitted hop-event id.

(defn- handle-agency-hop
  [request]
  (try
    (let [body  (parse-json-map (read-body request))
          aid   (some-> (get body :agent-id) str)
          peri  (some-> (get body :to-peripheral) str)]
      (cond
        (str/blank? aid)
        (json-response 400 {:ok false :error "missing-agent-id"})

        (str/blank? peri)
        (json-response 400 {:ok false :error "missing-to-peripheral"})

        :else
        (let [hop! (requiring-resolve 'futon3c.agency.registry/hop!)
              r    (hop! aid peri)]
          (json-response (if (:ok r) 200 409) r))))
    (catch Exception e
      (json-response 500 {:ok false :error (.getMessage e)}))))

(defn- handle-agency-hop-back
  [request]
  (try
    (let [body (parse-json-map (read-body request))
          aid  (some-> (get body :agent-id) str)]
      (if (str/blank? aid)
        (json-response 400 {:ok false :error "missing-agent-id"})
        (let [hop-back! (requiring-resolve 'futon3c.agency.registry/hop-back!)
              r         (hop-back! aid)]
          (json-response (if (:ok r) 200 409) r))))
    (catch Exception e
      (json-response 500 {:ok false :error (.getMessage e)}))))

(defn- bell-type-payload
  [payload]
  (or (:type payload) (get payload "type")
      (:bell-type payload) (get payload "bell-type")
      (:bell_type payload) (get payload "bell_type")))

(defn- bell-ref-payload
  [payload]
  (or (:ref payload) (get payload "ref")
      (:bell-ref payload) (get payload "bell-ref")
      (:bell_ref payload) (get payload "bell_ref")))

(defn- maybe-typed-bell-arse-bridge!
  [config {:keys [bell-type ref prompt caller]}]
  (case bell-type
    :query
    (if ref
      {:ok true :ref ref}
      (let [prompt-str (str prompt)
            result (arse-ask! config {:title (subs prompt-str 0 (min 96 (count prompt-str)))
                                      :question prompt-str
                                      :tags ["typed-bell"]
                                      :author caller})]
        (if (:ok result)
          {:ok true :ref (:thread-id result) :arse result}
          (assoc result :ok false))))

    :answer
    (let [result (arse-answer! config {:thread-id ref
                                       :answer (str prompt)
                                       :author caller})]
      (if (:ok result)
        {:ok true :ref ref :arse result}
        (assoc result :ok false)))

    {:ok true :ref ref}))

(defn- req-query-param [request k]
  (when-let [qs (:query-string request)]
    (some-> (re-find (re-pattern (str "(?:^|&)" (java.util.regex.Pattern/quote k) "=([^&]*)")) qs)
            second
            (java.net.URLDecoder/decode "UTF-8"))))

(defn- agent-in-flight-turn?
  "True when AGENT currently has an in-flight turn (the authoritative busy signal).
   Source of truth: registry-status computes :invoking from ALL turn paths —
   server-side warm-pouch invoke, cold fallback, bell-drained turns, REPL-streamed
   turns, and external codex surfaces. This is the reliable idle signal the elisp
   poller's agent-chat--streaming-started flag was not (E-park-delivery-losses bug 2)."
  [agent]
  (try
    (= :invoking (get-in (reg/registry-status) [:agents (str agent) :status]))
    (catch Throwable _ false)))

(defn- exact-agent-session? [agent session]
  (= (str session) (some-> (reg/get-agent (str agent)) :agent/session-id str)))

(defn- handle-followup-enqueue [request]
  (let [body (parse-json-map (read-body request))
        agent (or (:agent body) (get body "agent"))
        session (or (:session body) (get body "session"))
        type (parse-keyword (or (:type body) (get body "type")))
        dedupe-key (or (:dedupe-key body) (get body "dedupe-key"))
        prompt (or (:prompt body) (get body "prompt"))]
    (cond
      (not (exact-agent-session? agent session))
      (json-response 409 {:ok false :error "agent-session-mismatch"})
      :else
      (try
        (json-response 200 (assoc (followup-queue/enqueue!
                                   (merge (promise-record/fields body)
                                    {:agent agent :session session :type type
                                    :dedupe-key dedupe-key :prompt prompt
                                    :metadata (or (:metadata body) (get body "metadata"))}))
                                  :ok true))
        (catch clojure.lang.ExceptionInfo e
          (json-response 400 (cond-> {:ok false :error "invalid-followup"
                                      :message (.getMessage e)}
                               (:reason (ex-data e)) (assoc :reason (:reason (ex-data e))))))))))

(defn- followup-ready-response
  "The body shared by the single-seat GET and ready batch routes."
  [agent session]
  (let [now (System/currentTimeMillis)
        ttl-ms (try (Long/parseLong (or (dev-config/env "FUTON3C_FOLLOWUP_TTL_MS")
                                        "21600000"))
                    (catch Throwable _ 21600000))
        current? (followup-validity/validator {})]
    (cond
      (agent-in-flight-turn? agent)
      {:ok true :ready [] :withheld true}
      :else
      (let [item (followup-queue/lease-one!
                  agent session
                  (fn [queued]
                    (cond
                      (not (exact-agent-session? (:agent queued) (:session queued)))
                      :revalidation-failed

                      (< (+ (long (or (:created-at-ms queued) 0)) ttl-ms) now)
                      :expired

                      (not (current? queued)) :stale
                      :else true)))]
        {:ok true :ready (if item
                           [(update item :prompt #(attach-notes! agent (:followup-id item) % {:leased? true}))]
                           [])
         :leased (some? item)}))))

(defn- handle-followup-ready [request]
  (json-response 200
                 (followup-ready-response (req-query-param request "agent")
                                          (req-query-param request "session"))))

(defn- handle-followup-ack [request]
  (let [body (parse-json-map (read-body request))
        id (or (:followup-id body) (get body "followup-id"))]
    (if (str/blank? (str id))
      (json-response 400 {:ok false :error "followup-id-required"})
      (json-response 200 {:ok true :acked (boolean (followup-queue/ack! id))}))))

(defn- handle-followup-cancel [request]
  (let [body (parse-json-map (read-body request))
        id (or (:followup-id body) (get body "followup-id"))]
    (if (str/blank? (str id))
      (json-response 400 {:ok false :error "followup-id-required"})
      (json-response 200 {:ok true
                          :cancelled (followup-queue/cancel!
                                      id (or (:reason body) (get body "reason")
                                             :sender-cancelled))}))))

(defn- parked-ready-response
  "The body shared by the single-seat GET and ready batch routes."
  [agent session]
  (if (and (parked-on-enabled?) agent (agent-in-flight-turn? agent))
    ;; Bug 2: agent is mid-turn — withhold items, don't pop. They'll be
    ;; delivered on a later poll when the agent is idle.
    {:ok true :ready [] :withheld true}
    (let [leased (if (and (parked-on-enabled?) agent)
                   (parked-ready-pop! agent (or session ""))
                   nil)]
      {:ok true
       :ready (if leased
                [(update leased :prompt #(attach-notes! agent (:park-id leased) % {:leased? true}))]
                [])
       :leased (some? leased)})))

(defn- handle-parked-ready
  "GET /api/alpha/parked/ready?agent=&session= — poll-and-lease the ready resume
   prompts for a repl buffer (E-park-continuations Car 2b, polling path).

   Bug 2 fix (server-side busy gate): if the agent has an in-flight turn, WITHHOLD
   all ready items (return empty :ready with :withheld true) WITHOUT popping — the
   items are retained and delivered on a later poll when idle. This is the robust
   idle signal: the registry knows whether the session is mid-turn across ALL paths.
   Bug 3 fix (lease): pop is non-destructive — the item is leased until ACKed."
  [request _config]
  (let [agent (req-query-param request "agent")
        session (req-query-param request "session")]
    (json-response 200 (parked-ready-response agent session))))

(defn- handle-ready-batch
  "POST /api/alpha/ready/batch — poll the two ready inboxes once per seat.
   Each per-seat body is exactly the corresponding single-seat GET body."
  [request _config]
  (let [body (parse-json-map (read-body request))
        seats (or (:seats body) (get body "seats"))]
    (if-not (sequential? seats)
      (json-response 400 {:ok false :error "seats-required"})
      (json-response
       200
       {:ok true
        :seats
        (mapv (fn [seat]
                (let [agent (or (:agent seat) (get seat "agent"))
                      session (or (:session seat) (get seat "session"))
                      parked (parked-ready-response agent session)
                      followups (followup-ready-response agent session)]
                  {:agent agent :session session
                   :parked parked :followups followups}))
              seats)}))))

(defn- handle-parked-ready-ack
  "POST /api/alpha/parked/ready/ack — confirm delivery of a leased ready resume
   (clear its lease so it is not redelivered). Body: {\"park-id\":\"...\"} or query
   param ?park-id=. Returns {:ok true :acked bool}."
  [request _config]
  (let [body (parse-json-map (read-body request))
        park-id (or (:park-id body) (get body "park-id")
                    (req-query-param request "park-id"))]
    (cond
      (not (parked-on-enabled?))
      (json-response 503 {:ok false :error "parked-on-disabled"})
      (str/blank? (str park-id))
      (json-response 400 {:ok false :error "park-id-required"})
      :else
      (let [acked (parked-on/ready-ack! park-id)]
        (json-response 200 {:ok true :acked acked})))))

(defn- handle-parked
  "GET /api/alpha/parked?agent=&session=&mode= — outstanding (unreleased) parks.

   The default view remains :within-turn because this endpoint also supplies the
   turn-finalization :more-pending signal.  mode=all is the operator visibility
   view and includes background parks, without letting them defer finalization."
  [request _config]
  (let [agent (req-query-param request "agent")
        session (req-query-param request "session")
        mode (req-query-param request "mode")
        operator-view? (str/blank? (str agent))
        all-modes? (or operator-view?
                       (= "all" (some-> mode str/trim str/lower-case)))
        recs (when (parked-on-enabled?)
               (->> (vals (:records (parked-on/snapshot)))
                    (filter (fn [r] (and (or operator-view?
                                                (= (str (:agent r)) (str agent)))
                                         (or (str/blank? (str session))
                                             (= (str (:session r)) (str session)))
                                         (not (:released? r))
                                         (or all-modes?
                                             (= (or (:mode r) :within-turn)
                                                :within-turn)))))
                    (mapv (fn [r] (merge (select-keys r promise-record/field-keys)
                                  {:id (:id r)
                                   :agent (:agent r)
                                   :session (:session r)
                                   :surface (:surface r)
                                   :awaiting (vec (:awaiting r))
                                   :deadline-ms (:deadline-ms r)
                                   :mode (or (:mode r) :within-turn)})))))
        ;; A ready resume already in the inbox (dep completed, poller not yet fired)
        ;; also means "more is coming" — so the check is race-free even for a fast dep.
        inbox-pending (and (parked-on-enabled?) agent
                           (parked-on/ready-inbox-pending? agent (or session "")
                                                           :within-turn))
        within-turn-pending (some #(= (:mode %) :within-turn) recs)]
    (json-response 200 {:ok true :parked (vec (or recs []))
                        :promise-history (promise-history/stats)
                        :more-pending (boolean (or (and operator-view? (seq recs))
                                                   within-turn-pending
                                                   inbox-pending))})))

(defn- handle-park
  "POST /api/alpha/park — register a continuation (E-repl-continuations Car 2b):
   park AGENT's turn on a JOIN of AWAITING dep-ids; resume once all are terminal.
   Body: {\"agent\":\"claude-1\",\"awaiting\":[\"<bell/job-id>\"...],\"payload\":\"...\",
          \"deadline-ms\":N,\"timer-due-ms\":N,\"budget\":{...}}. Flag-gated."
  [request _config]
  (let [payload (parse-json-map (read-body request))
        timer-result (coerce-epoch-ms
                      (or (:timer-due-ms payload) (get payload "timer-due-ms")))
        deadline-result (coerce-epoch-ms
                         (or (:deadline-ms payload) (get payload "deadline-ms")))]
    (cond
      (not (parked-on-enabled?))
      (json-response 503 {:ok false :error "parked-on-disabled"
                          :message "set FUTON3C_PARKED_ON to enable"})
      (nil? payload)
      (json-response 400 {:ok false :error "invalid-json"
                          :message "Request body must be a JSON object"})
      (str/blank? (str (or (:agent payload) (get payload "agent"))))
      (json-response 400 {:ok false :error "agent-required"})
      ;; E-park-lost-wake: a buffer-surfaced (emacs*) park with no session is
      ;; undeliverable — the ready-inbox is keyed by [agent session] and
      ;; agent-repl-park.el only ever polls with the buffer's real session, so
      ;; the resume would sit under [agent ""] forever while its existence
      ;; suppresses the caller's auto-bellback (auto-bellback-suppressing-park).
      ;; Refuse the state at the boundary instead of accepting a lost wake.
      (and (buffer-surface? (or (:surface payload) (get payload "surface")))
           (str/blank? (str (or (:session payload) (get payload "session")))))
      (json-response 400 {:ok false :error "session-required-for-buffer-park"
                          :message (str "emacs* surfaces deliver resumes only through the "
                                        "ready-inbox keyed by [agent session]; a park with no "
                                        "session can never be delivered (the repl buffer polls "
                                        "with its session id) and would suppress the "
                                        "auto-bellback while waking no one. Pass the parking "
                                        "buffer's session id.")})
      (not (:ok timer-result))
      (json-response 400 {:ok false :error "invalid-timer-due-ms"
                          :message "timer-due-ms must be a non-negative integer or decimal integer string"})
      (not (:ok deadline-result))
      (json-response 400 {:ok false :error "invalid-deadline-ms"
                          :message "deadline-ms must be a non-negative integer or decimal integer string"})
      :else
      (try
        (let [result (parked-on/park!
                    (merge (promise-record/fields payload)
                    {:agent (str (or (:agent payload) (get payload "agent")))
                     :session (or (:session payload) (get payload "session"))
                     :surface (or (:surface payload) (get payload "surface"))
                     :awaiting (or (:awaiting payload) (get payload "awaiting") [])
                     :payload (or (:payload payload) (get payload "payload"))
                     :mode (or (parse-keyword (or (:mode payload) (get payload "mode")))
                               :within-turn)
                     :timer-due-ms (:value timer-result)
                     :deadline-ms (:value deadline-result)
                     :budget (or (:budget payload) (get payload "budget"))})
                    {:ledger-lookup parked-job-lookup :resume! parked-resume!
                     :now-ms (System/currentTimeMillis)})]
        ;; show the new park in the *agents* pane immediately
        (try (bb/project-agents! (reg/registry-status)) (catch Throwable _ nil))
        (json-response 200 (assoc result :ok true)))
        (catch clojure.lang.ExceptionInfo e
          (cond
            (:promise-record/refusal (ex-data e))
            (json-response 400 {:ok false :error "invalid-promise-record"
                                :reason (:reason (ex-data e)) :message (.getMessage e)})

            (= :state-persist-failed (:reason (ex-data e)))
            (json-response 503 {:ok false :error "state-persist-failed"})

            :else (throw e)))))))

(defn- handle-park-cancel
  "POST /api/alpha/park/cancel — withdraw an active or ready-but-unleased park.
   Body: {\"park-id\":..., \"agent\":..., \"session\":..., \"reason\":...}."
  [request _config]
  (if-not (parked-on-enabled?)
    (json-response 503 {:ok false :error "parked-on-disabled"})
    (let [payload (parse-json-map (read-body request))
          value #(or (get payload %) (get payload (name %)))
          park-id (value :park-id)
          agent (value :agent)
          session (value :session)
          reason (value :reason)]
      (cond
        (nil? payload) (json-response 400 {:ok false :error "invalid-json"})
        (str/blank? (str park-id)) (json-response 400 {:ok false :error "park-id-required"})
        (str/blank? (str agent)) (json-response 400 {:ok false :error "agent-required"})
        (str/blank? (str session)) (json-response 400 {:ok false :error "session-required"})
        (str/blank? (str reason)) (json-response 400 {:ok false :error "reason-required"})
        :else
        (try
          (let [result (parked-on/cancel! (str park-id) (str agent) (str session)
                                          (str reason))]
            (try (bb/project-agents! (reg/registry-status)) (catch Throwable _ nil))
            (json-response 200 (assoc result :ok true)))
          (catch clojure.lang.ExceptionInfo e
            (let [reason (:reason (ex-data e))]
              (case reason
                :park/owner-mismatch
                (json-response 403 {:ok false :error "park-owner-mismatch"})
                :park/already-leased
                (json-response 409 {:ok false :error "park-already-leased"})
                :park/not-cancellable
                (json-response 409 {:ok false :error "park-not-cancellable"})
                :state-persist-failed
                (json-response 503 {:ok false :error "state-persist-failed"})
                (throw e)))))))))

(defn complete-park-dep!
  "Mark parked-on DEP-ID complete on behalf of an in-process producer (WM
   click end, WM debugger stop), so an agent can park on events that are not
   invoke jobs. Same release path as POST /api/alpha/park/complete; nil while
   parks are disabled."
  [dep-id result]
  (when (parked-on-enabled?)
    (parked-on/note-completion! dep-id result
                                {:resume! parked-resume!
                                 :now-ms (System/currentTimeMillis)})))

(defn- handle-park-complete
  "POST /api/alpha/park/complete — mark an arbitrary parked-on dependency complete."
  [request _config]
  (if-not (parked-on-enabled?)
    (json-response 503 {:ok false :error "parked-on-disabled"})
    (let [payload (parse-json-map (read-body request))]
      (cond
        (nil? payload)
        (json-response 400 {:ok false :error "invalid-json"})

        (str/blank? (str (or (:dep-id payload) (get payload "dep-id"))))
        (json-response 400 {:ok false :error "dep-id-required"})

        :else
        (let [dep-id (or (:dep-id payload) (get payload "dep-id"))
              result (or (:result payload) (get payload "result"))
              completion (parked-on/note-completion!
                          dep-id result
                          {:resume! parked-resume!
                           :now-ms (System/currentTimeMillis)})
              released (vec (:released completion))]
          (json-response 200 {:ok true
                              :dep-id dep-id
                              :released released
                              :released-count (count released)}))))))

(defn- handle-bell
  "POST /api/alpha/bell — asynchronous fire-and-forget invoke.
   Body: {\"agent-id\":\"codex-1\",\"prompt\":\"...\",\"timeout-ms\":3600000}
   Returns immediately with accepted job-id while execution proceeds on invoke-executor."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            prompt (or (:prompt payload) (get payload "prompt"))
            caller (or (some-> payload :caller str)
                       (some-> payload (get "caller") str)
                       "http-caller")
            surface (or (some-> payload :surface str)
                        (some-> payload (get "surface") str)
                        "bell")
            requested-job-id (or (:job-id payload) (get payload "job-id")
                                 (:job_id payload) (get payload "job_id"))
            harness-present? (contains? payload :harness)
            harness-value (:harness payload)
            harness-error (when harness-present? (harness/refusal harness-value))
            raw-mode (or (:mode payload) (get payload "mode"))
            mode (normalize-invoke-job-mode raw-mode)
            mission-id (or (:mission-id payload) (get payload "mission-id"))
            ;; bell-router: a bell that answers another bell carries its id, so the
            ;; conversation graph correlates the reply (not just auto-bellbacks).
            in-reply-to (or (:in-reply-to payload) (get payload "in-reply-to")
                            (:in_reply_to payload) (get payload "in_reply_to")
                            (:reply-to payload) (get payload "reply-to"))
            raw-bell-type (bell-type-payload payload)
            ;; Warrant rides the handoff (test-registry): validate the optional
            ;; "warrants" vector here; a malformed element is a typed 400 before
            ;; any job is created. ABSENT key means no warrant header and no edge
            ;; status (ordinary handoffs are untouched); an explicit [] means
            ;; :unwarranted (typed, routed to full rerun). Record validation
            ;; stays with the reviewer's check.
            warrant-normalized
            (when-some [raw-warrants (or (:warrants payload) (get payload "warrants"))]
              (warrant/normalize-warrants raw-warrants))
            note? (true? (:note payload))
            typed? (and (typed-bells-enabled?) (or (not note?) raw-bell-type))
            bell-type (when typed? (normalize-bell-type raw-bell-type))
            ref (when typed? (nonblank-str (bell-ref-payload payload)))
            timeout-ms (some-> (or (:timeout-ms payload) (get payload "timeout-ms"))
                               long)
            model (some-> (or (:model payload) (get payload "model"))
                          str str/trim not-empty)
            reasoning-effort
            (some-> (or (:reasoning-effort payload)
                        (get payload "reasoning-effort"))
                    str str/trim not-empty)
            evidence-store (evidence-store-for-config config)]
        (cond
          harness-error
          (json-response 400 {:ok false :err "invalid-harness" :reason harness-error})

          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? prompt)
          (json-response 400 {:ok false :err "missing-prompt"
                              :message "prompt is required"})

          (not (reg/agent-registered? (str agent-id)))
          (json-response 404 {:ok false
                              :error "agent-not-found"
                              :message (str "Agent not registered: " agent-id)})

          (and (some? raw-mode) (nil? mode))
          (json-response 400 {:ok false :err "invalid-invoke-mode"
                              :message "mode must be work or brief"})

          (and (contains? payload :note) (not (boolean? (:note payload))))
          (json-response 400 {:ok false :err "invalid-note"})

          (and typed? (nil? bell-type))
          (json-response 400 {:ok false :err "invalid-bell-type"
                              :message (str "type must be one of "
                                            (str/join ", " (sort (map name allowed-bell-types))))})

          (and typed? (= :answer bell-type) (nil? ref))
          (json-response 400 {:ok false :err "answer-ref-required"
                              :message "type=answer requires ref"})

          (:handoff/refusal warrant-normalized)
          (json-response 400 {:ok false :err "warrant-invalid"
                              :message "warrants must be valid test-registry entries"
                              :field (name (:field warrant-normalized))
                              :value (:value warrant-normalized)})

          (and (nonblank-str requested-job-id)
               (let [existing (get-in (ensure-invoke-jobs-ledger!) [:jobs (nonblank-str requested-job-id)])]
                 (and existing
                      (not= (select-keys existing [:harness])
                            (cond-> {} harness-present?
                              (assoc :harness (harness/normalize harness-value)))))))
          (json-response 409 {:ok false :err "harness-conflict"})

          :else
          (if-let [existing-job (when (and (or typed? note?) (nonblank-str requested-job-id))
                                  (get-in (ensure-invoke-jobs-ledger!)
                                          [:jobs (nonblank-str requested-job-id)]))]
            (json-response 202 {:ok true
                                :accepted true
                                :reused? true
                                :job-id (:job-id existing-job)
                                :state (:state existing-job)
                                :bell-type (:bell-type existing-job)
                                :ref (:ref existing-job)
                                :status-url (str "/api/alpha/invoke/jobs/" (:job-id existing-job))})
            (let [bridge (if typed?
                           (maybe-typed-bell-arse-bridge!
                            config {:bell-type bell-type
                                    :ref ref
                                    :prompt prompt
                                    :caller caller})
                           {:ok true})
                  ref' (:ref bridge)]
              (if-not (:ok bridge)
                (json-response (or (:status bridge) 400)
                               (select-keys bridge [:ok :err :message :thread-id :evidence-id]))
                (let [job-id (create-invoke-job! (cond-> {:evidence-store evidence-store
                                                  :requested-job-id requested-job-id
                                                  :agent-id agent-id
                                                  :prompt prompt
                                                  :caller caller
                                                  :surface surface
                                                  :note? note?
                                                  :mode (if note? "brief" mode)
                                                  :bellback-of (when (bell-router-enabled?) in-reply-to)
                                                  :bell-type (when typed? bell-type)
                                                  :ref (when typed? ref')
                                                  :warrants warrant-normalized}
                                                 harness-present? (assoc :harness (harness/normalize harness-value))))
                      ;; E-agency-work-orders E1: a work bell from a registered
                      ;; agent opens a work order once the job id exists. Never
                      ;; fails the bell (work-orders guards internally).
                      _ (when-not note?
                          (work-orders/maybe-open-order!
                           {:caller caller
                            :debtor (str agent-id)
                            :job-id job-id
                            :prompt prompt
                            :mode mode
                            :registered? (fn [a] (reg/agent-registered? (str a)))
                            :running-job-id-fn (fn [a] (some-> (running-invoke-job-for-agent a) :job-id))}))
                      run-job (fn []
                                (run-invoke-job! {:job-id job-id
                                                  :agent-id agent-id
                                                  :prompt prompt
                                                  :caller caller
                                                  :surface surface
                                                  :warrants warrant-normalized
                                                  :timeout-ms timeout-ms
                                                  :model model
                                                  :reasoning-effort reasoning-effort
                                                  :mission-id mission-id
                                                  :evidence-store evidence-store}))
                      deliver-result (fn [result]
                                       (record-bell-completion-delivery!
                                        job-id caller result))]
                  (try
                    (cond
                      note?
                      (json-response 202 {:ok true :accepted true :job-id job-id
                                          :state "held" :mode "brief"
                                          :status-url (str "/api/alpha/invoke/jobs/" job-id)})

                      (inbox-agent? agent-id)
                      (let [inbox-path (deliver-invoke-job-to-inbox! job-id prompt)]
                        (json-response 202 (cond-> {:ok true
                                                    :accepted true
                                                    :job-id job-id
                                                    :state "delivered"
                                                    :inbox-path inbox-path
                                                    :mode (invoke-job-mode prompt mode)
                                                    :status-url (str "/api/alpha/invoke/jobs/" job-id)}
                                             typed? (assoc :bell-type bell-type
                                                           :ref ref'
                                                           :arse (:arse bridge)))))
                      :else
                      (do
                        (if (turn-queue/drainer-v2-enabled?)
                      ;; Drainer v2: enqueue to the agent's dedicated drainer thread and
                      ;; return — never hold a shared invoke-executor lane for the turn.
                      (let [r (turn-queue/accept-async!
                               {:id job-id
                                :msg-id (str job-id)
                                :to (str agent-id) :from caller :surface surface :prompt prompt
                                :process-fn (fn [_entry]
                                              (binding [turn-queue/*drained-by-outer* true]
                                                (run-job)))
                                :finalize-fn deliver-result})]
                        (when (= :deduped (:status r))
                          (finalize-invoke-job! job-id "deduped" "duplicate-msg-id" nil
                                                {:ok true :deduped true} nil)))
                      ;; Legacy path: run on the shared invoke-executor pool.
                          (.submit invoke-executor
                               ^Runnable
                               (fn [] (deliver-result (run-job)))))
                        (json-response 202 (cond-> {:ok true
                                                :accepted true
                                                :job-id job-id
                                                :state "queued"
                                                :mode (invoke-job-mode prompt mode)
                                                :status-url (str "/api/alpha/invoke/jobs/" job-id)}
                                         typed? (assoc :bell-type bell-type
                                                       :ref ref'
                                                       :arse (:arse bridge))))))
                    (catch Throwable t
                      (finalize-invoke-job! job-id "failed" "invoke-submit-failed" (.getMessage t) {:ok false} nil)
                      (json-response 503 {:ok false
                                          :job-id job-id
                                          :error "invoke-submit-failed"
                                          :message (.getMessage t)}))))))))))))

(defn- handle-invoke-announce
  "POST /api/alpha/invoke/announce — record a canonical queued invoke before any
   external surface announces acceptance.
   Body: {\"agent-id\":\"codex-1\",\"prompt\":\"...\",\"job-id\":\"optional\"}
   Returns immediately with the canonical queued job id and status URL."
  [request config]
  (let [evidence-store (evidence-store-for-config config)
        payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            prompt (or (:prompt payload) (get payload "prompt"))
            caller (or (some-> payload :caller str)
                       (some-> payload (get "caller") str)
                       "http-caller")
            surface (or (some-> payload :surface str)
                        (some-> payload (get "surface") str)
                        "announce")
            raw-mode (or (:mode payload) (get payload "mode"))
            mode (normalize-invoke-job-mode raw-mode)
            model (some-> (or (:model payload) (get payload "model"))
                          str str/trim not-empty)
            requested-job-id (or (:job-id payload) (get payload "job-id")
                                 (:job_id payload) (get payload "job_id"))
            requested-job-id (some-> requested-job-id str str/trim not-empty)
            existing (when requested-job-id
                       (get-in (ensure-invoke-jobs-ledger!)
                               [:jobs requested-job-id]))
            expected-digest (when (and agent-id prompt)
                              (invoke-job-request-digest
                               agent-id prompt caller surface model))]
        (cond
          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? prompt)
          (json-response 400 {:ok false :err "missing-prompt"
                              :message "prompt is required"})

          (and (some? raw-mode) (nil? mode))
          (json-response 400 {:ok false :err "invalid-invoke-mode"
                              :message "mode must be work or brief"})

          (nil? (reg/get-agent (str agent-id)))
          (json-response 404 {:ok false :err "agent-not-found"
                              :message (str "Agent not registered: " agent-id)})

          (and existing
               (or (not= (str agent-id) (:agent-id existing))
                   (not= expected-digest (:request-digest existing))
                   (and mode (not= mode (:mode existing)))))
          (json-response 409 {:ok false :err "announced-job-conflict"
                              :job-id requested-job-id
                              :state (:state existing)})

          :else
          (let [job-id (if existing
                         requested-job-id
                         (create-invoke-job! {:evidence-store evidence-store
                                              :requested-job-id requested-job-id
                                              :agent-id agent-id
                                              :prompt prompt
                                              :caller caller
                                              :surface surface
                                              :mode mode
                                              :model model}))
                queued-jobs (get-in (active-invoke-job-counts)
                                    [(canonical-job-agent-id agent-id) :queued-jobs]
                                    0)
                job (some-> job-id get-invoke-job invoke-job-public-view)]
            (json-response 202 {:ok true
                                :accepted true
                                :reused? (boolean existing)
                                :job-id job-id
                                :state (:state job)
                                :queued-jobs queued-jobs
                                :status-url (str "/api/alpha/invoke/jobs/" job-id)
                                :job job})))))))

(defn- claim-invoke-activation! [job-id]
  (let [claimed (atom nil)]
    (update-invoke-jobs-ledger!
     (fn [ledger]
       (let [state (get-in ledger [:jobs job-id :state])]
         (reset! claimed state)
         (if (= "queued" state)
           (assoc-in ledger [:jobs job-id :state] "activating")
           ledger))))
    @claimed))

(defn- handle-invoke-activate
  "POST /api/alpha/invoke/activate — atomically activate one pre-announced job.
   Returns 202 after executor submission; completion remains authoritative only
   at /api/alpha/invoke/jobs/:id. Repeated activation is idempotent."
  [request config]
  (let [payload (parse-json-map (read-body request))
        agent-id (or (:agent-id payload) (get payload "agent-id"))
        prompt (or (:prompt payload) (get payload "prompt"))
        job-id (or (:job-id payload) (get payload "job-id"))
        caller (or (some-> payload :caller str)
                   (some-> payload (get "caller") str) "http-caller")
        surface (or (some-> payload :surface str)
                    (some-> payload (get "surface") str) "http")
        raw-mode (or (:mode payload) (get payload "mode"))
        mode (normalize-invoke-job-mode raw-mode)
        model (some-> (or (:model payload) (get payload "model"))
                      str str/trim not-empty)
        job (when job-id (get-in (ensure-invoke-jobs-ledger!) [:jobs (str job-id)]))
        expected-digest (when (and agent-id prompt)
                          (invoke-job-request-digest
                           agent-id prompt caller surface model))]
    (cond
      (nil? payload) (json-response 400 {:ok false :error "invalid-json"})
      (or (str/blank? (str agent-id)) (nil? prompt) (str/blank? (str job-id)))
      (json-response 400 {:ok false :error "activation-fields-required"})
      (and (some? raw-mode) (nil? mode))
      (json-response 400 {:ok false :error "invalid-invoke-mode"})
      (nil? job) (json-response 404 {:ok false :error "announced-job-not-found"})
      (not= (str agent-id) (:agent-id job))
      (json-response 409 {:ok false :error "activation-agent-mismatch"})
      (not= expected-digest (:request-digest job))
      (json-response 409 {:ok false :error "activation-request-mismatch"})
      (and mode (not= mode (:mode job)))
      (json-response 409 {:ok false :error "activation-mode-mismatch"})
      (#{"done" "failed" "error" "cancelled" "timeout"} (:state job))
      (json-response 409 {:ok false :error "activation-job-terminal"
                          :state (:state job)})
      :else
      (let [prior-state (claim-invoke-activation! (str job-id))]
        (if (not= "queued" prior-state)
          (json-response 202 {:ok true :accepted true :reused? true
                              :job-id (str job-id) :state prior-state
                              :status-url (str "/api/alpha/invoke/jobs/" job-id)})
          (try
            ;; Activation is an execution ingress, not merely a ledger update.
            ;; It must join the same per-agent FIFO as bells and REPL turns.
            ;; Submitting directly to invoke-executor allowed an externally
            ;; activated turn to own a Codex thread while the REPL drainer
            ;; started a second `codex resume` for that thread.
            (turn-queue/accept-async!
             {:id (str job-id)
              :msg-id (str job-id)
              :to (str agent-id)
              :from caller
              :surface surface
              :prompt prompt
              :process-fn
              (fn [_entry]
                (binding [turn-queue/*drained-by-outer* true
                          turn-queue/*turn-id* (str job-id)]
                  (build-invoke-response
                   {:payload (assoc payload :job-id (str job-id))
                    :agent-id (str agent-id) :prompt prompt
                    :evidence-store (evidence-store-for-config config)})))})
            (json-response 202 {:ok true :accepted true :reused? false
                                :job-id (str job-id) :state "activating"
                                :status-url (str "/api/alpha/invoke/jobs/" job-id)})
            (catch Throwable t
              (finalize-invoke-job! (str job-id) "failed" "invoke-submit-failed"
                                    (.getMessage t) {:ok false} nil)
              (json-response 503 {:ok false :error "invoke-submit-failed"
                                  :job-id (str job-id)}))))))))

(defn repl-through-queue?
  "E2 (turn-delivery-invariants.md): route /invoke-stream (REPL/operator turns) through the
   durable turn-queue + per-agent drainer — same guarantees as a bell (single-writer, durable,
   reply-routed) — instead of a direct invoke on a shared lane. Default TRUE (2026-06-14):
   proven, so it survives a stale-env OOM-resume that doesn't carry the flag; requires
   drainer-v2. Set FUTON3C_REPL_THROUGH_QUEUE=false to force the legacy direct-invoke path."
  []
  (agency-invariants/repl-through-queue-enabled?))

(defn- stamp-turn-event
  "Attach TURN-ID to one SSE/NDJSON event, including terminal events."
  [turn-id event]
  (assoc event :turn-id turn-id))


(defn- queued-turn-activity
  "Human-readable status for a REPL turn that has just been enqueued behind an
   in-flight drain on AGENT-ID: what the agent is working on and where TURN-ID
   sits in the queue. Nil when the turn is at the head with nothing running
   (it will start immediately). Joe, 2026-08-23: the REPL showed a bare
   \"starting 881s\" while codex-15 was busy with another caller's bell — the
   queue position was invisible from the operator seat."
  [agent-id turn-id]
  (try
    (let [queue (get-in (turn-queue/snapshot) [:queues (str agent-id)] [])
          position (let [i (.indexOf ^java.util.List (vec queue) turn-id)]
                     (when (>= i 0) (inc i)))
          job (running-invoke-job-for-agent agent-id)
          agent (reg/get-agent (str agent-id))
          activity (some-> agent :agent/invoke-activity str not-empty)
          running-ms (when-let [s (:started-at job)]
                       (try (- (System/currentTimeMillis)
                               (.toEpochMilli (Instant/parse (str s))))
                            (catch Throwable _ nil)))]
      (when (or job (and position (> position 1)))
        {:type "invoke.activity"
         :activity (str "queued #" (or position "?")
                       (when job
                         (str " behind " (:job-id job)
                              " (from " (or (:caller job) "?")
                              (when running-ms
                                (format ", running %dm%02ds"
                                        (quot running-ms 60000)
                                        (quot (mod running-ms 60000) 1000)))
                              (when activity (str ", " activity))
                              ")")))
         :queue-position position
         :behind-job-id (:job-id job)
         :behind-caller (:caller job)
         :behind-started-at (:started-at job)
         :agent-activity activity}))
    (catch Throwable _ nil)))

(defn invoke-done-event
  "Build the backwards-compatible successful terminal event."
  [result prompt]
  (cond-> {:type "done"
           :ok true
           :result (:result result)
           :session-id (:session-id result)}
    (:invoke-meta result) (assoc :invoke-meta (:invoke-meta result))
    (string? prompt) (assoc :prompt-line prompt)))

(defn- this-turn-prompt-line
  [agent-id session-id turn-id effective-prompt response-text surface]
  (when (= "emacs-repl" (str surface))
    (try
      (when-let [f (some-> (find-ns 'futon3c.dev)
                            (ns-resolve 'context-retrieval-for-delivery!))]
        (f {:agent-id (str agent-id)
            :session-id (str session-id)
            :prompt-str (str effective-prompt)
            :response-text (str response-text)
            :turn-id turn-id
            :bb-opts nil}))
      (catch Throwable _ nil))))

(defn- adopted-invoke-activity
  "Project an orphaned predecessor's activity as waiting status, never as
   a reply or tool event belonging to the waiting request."
  [event]
  (when (= "invoke.activity" (str (:type event)))
    (when-let [activity (some-> (:activity event) str str/trim not-empty)]
      {:type "invoke.activity"
       :activity (str "queued behind the previous turn: " activity)})))

(defn- handle-invoke-stream
  "POST /api/alpha/invoke-stream — streaming invoke via NDJSON.
   Same request body as /invoke. Returns application/x-ndjson with chunked events:
     {\"type\":\"text\",\"text\":\"...\"}
     {\"type\":\"tool_use\",\"tools\":[\"Read\"]}
     {\"type\":\"done\",\"ok\":true,\"result\":\"...\",\"session-id\":\"...\"}
   Authoritative registry progress is emitted as an invoke.activity event.
   The event sink is installed on the agent registry so agent adapters emit
   events as they arrive."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            prompt (or (:prompt payload) (get payload "prompt"))]
        (cond
          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (nil? prompt)
          (json-response 400 {:ok false :err "missing-prompt"
                              :message "prompt is required"})

          :else
          (let [aid (str agent-id)
                !own-sinks (atom #{})]
            (hk/as-channel
             request
             {:on-close (fn [_channel _status]
                          ;; Clear only this channel's own sinks; another
                          ;; stream may hold the agent's sink by now.
                          (doseq [f @!own-sinks]
                            (reg/clear-invoke-event-sink-if! aid f)))
              :on-open
              (fn [channel]
                (let [turn-id (str (or (:turn-id payload) (get payload "turn-id")
                                       (:turn_id payload) (get payload "turn_id")
                                       (str "turn-" (UUID/randomUUID))))
                  ;; Create sink-fn that writes NDJSON lines to the channel
                  sink-fn (fn [event]
                            (try
                              (hk/send! channel
                                (str (json/generate-string
                                      (stamp-turn-event turn-id event)) "\n")
                                false)
                              (catch Throwable _)))
                  _ (swap! !own-sinks conj sink-fn)
                  caller (or (some-> payload :caller str)
                             (some-> payload (get "caller") str)
                             "http-caller")
                  surface (or (some-> payload :surface str)
                              (some-> payload (get "surface") str))
                  mission-id (or (:mission-id payload) (get payload "mission-id"))
                  timeout-ms (some-> (or (:timeout-ms payload) (get payload "timeout-ms"))
                                     long)
                  evidence-store (evidence-store-for-config config)
                  ev-opts (when mission-id [:mission-id mission-id])
                  session-id (some-> (reg/get-agent (str agent-id)) :agent/session-id)
                  ;; E-象-repl-cycle packet 1b: thread the 象 turn record id
                  ;; (from POST /api/alpha/xiang/turns) into the render that
                  ;; builds this prompt, so its pattern set lands on that record.
                  ;; The stream's turn-id is the queue entry id and *turn-id*:
                  ;; the job id the boundary's turn row is keyed on.
                  turn-record-id (payload-turn-record-id payload)
                  effective-prompt (wrap-agent-facing-surface prompt surface caller agent-id nil session-id
                                                              {:turn-record-id turn-record-id :job-id turn-id})
                  ;; Terminal done/error emission from an invoke result — shared by the
                  ;; queued (E2) path and the legacy direct path.
                  emit-terminal!
                  (fn [result]
                    (let [sid (:session-id result)]
                      (apply emit-invoke-evidence! evidence-store caller (str prompt) sid
                             (or ev-opts []))
                      (if (:ok result)
                        (do
                          (apply emit-invoke-evidence! evidence-store (str agent-id) (str (:result result)) sid
                                 (or ev-opts []))
                          (let [started-ns (System/nanoTime)
                                prompt-line (this-turn-prompt-line
                                             agent-id sid turn-id effective-prompt (:result result) surface)
                                wait-ms (/ (- (System/nanoTime) started-ns) 1000000.0)]
                            (sink-fn (cond-> (invoke-done-event result prompt-line)
                                       (= "emacs-repl" (str surface))
                                       (assoc :prompt-line-wait-ms wait-ms)))))
                        (let [_ (record-invoke-reply-absence! turn-record-id result)
                              err (:error result)
                              code (if (map? err) (:error/code err) :invoke-failed)
                              msg (if (map? err) (:error/message err) (str err))]
                          (sink-fn {:type "done" :ok false :error (name code) :message msg})))))]
              ;; Start the chunked response only after its canonical identity is
              ;; known. sink-fn adds that identity to EVERY later event too.
              (hk/send! channel
                        {:status 200
                         :headers {"Content-Type" "application/x-ndjson"
                                   "Cache-Control" "no-cache"
                                   "X-Accel-Buffering" "no"}
                         :body (str (json/generate-string
                                     (stamp-turn-event turn-id {:type "started"})) "\n")}
                        false)
              (if (and (repl-through-queue?) (turn-queue/drainer-v2-enabled?))
                ;; E2: route the REPL/operator turn through the durable turn-queue so it gets
                ;; the SAME guarantees as a bell — single-writer (the agent's drainer, no
                ;; shared-lane race with concurrent bells), durable queue entry, reply streamed
                ;; back to THIS channel. The event sink is installed INSIDE process-fn (drainer
                ;; thread, exclusive to this turn) so a bell drained just before it cannot
                ;; cross-talk onto this channel.
                (try
                  (turn-queue/accept-async!
                   {:id turn-id :msg-id turn-id
                    :to aid :from caller :surface (or surface "repl")
                    :prompt effective-prompt
                    :process-fn
                    (fn [entry]
                      (reg/set-invoke-event-sink! aid sink-fn)
                      (try
                        (binding [turn-queue/*drained-by-outer* true
                                  turn-queue/*turn-id* (:id entry)]
                          (maybe-route-surface-writes
                           agent-id
                           (reg/invoke-agent! aid effective-prompt
                                              {:timeout-ms timeout-ms :turn-id turn-id
                                               :surface surface :mission-id mission-id
                                               :caller caller
                                               :evidence-store evidence-store})))
                        (finally
                          (reg/clear-invoke-event-sink! aid))))
                    :finalize-fn
                    (fn [result]
                      (try
                        (emit-terminal! result)
                        (catch Throwable t
                          (sink-fn {:type "done" :ok false :error "invoke-error"
                                    :message (.getMessage t)}))
                        (finally
                          (hk/close channel)
                          ;; A REPL turn is not an invoke job, so finalize never
                          ;; checks it; Joe's "ok please continue" turns are
                          ;; where the codex chains do most of their work.
                          (note-turn-text! aid (:result result) turn-id
                                           (if (operator-caller? caller) "operator" caller))
                          (*schedule-work-order-check!* (str aid)))))})
                  ;; Tell the operator what the turn is waiting on (if anything).
                  (when-let [ev (queued-turn-activity aid turn-id)]
                    (sink-fn ev))
                  ;; If the predecessor lost its stream, expose only waiting
                  ;; status here. The sink stamps OUR turn-id; predecessor
                  ;; text/tool/done events would be misattributed as our own.
                  (let [adopt-fn (fn [event]
                                   (when-let [activity (adopted-invoke-activity event)]
                                     (sink-fn activity)))]
                    (swap! !own-sinks conj adopt-fn)
                    (reg/adopt-invoke-event-sink! aid adopt-fn))
                  (catch clojure.lang.ExceptionInfo e
                    (sink-fn {:type "done" :ok false
                              :error (name (or (:reason (ex-data e)) :queue-refused))
                              :message (.getMessage e)})
                    (hk/close channel)))
                ;; Legacy (flag OFF / no drainer-v2): direct invoke on a shared lane.
                (.submit invoke-executor
                  ^Runnable
                  (fn []
                    (reg/set-invoke-event-sink! aid sink-fn)
                    (try
                      (binding [turn-queue/*turn-id* turn-id]
                        (emit-terminal!
                         (maybe-route-surface-writes
                          agent-id
                          (reg/invoke-agent! (str agent-id) effective-prompt
                                             {:timeout-ms timeout-ms :turn-id turn-id
                                              :surface surface :mission-id mission-id
                                              :caller caller
                                              :evidence-store evidence-store}))))
                      (catch Throwable t
                        (sink-fn {:type "done" :ok false :error "invoke-error"
                                  :message (.getMessage t)}))
                      (finally
                        (reg/clear-invoke-event-sink! aid)
                        (hk/close channel)
                        (*schedule-work-order-check!* (str agent-id)))))))))})))))))

(defn- invoke-job-terminal-state?
  "Is there nothing further to wait for? Broader than terminal-invoke-state?:
   a settling job is done waiting even though its work has ended only just
   now, and an unrecognised state is treated as terminal so a stream watching
   a job that has vanished closes rather than heartbeating forever.

   The one state this must NOT call terminal is an open one -- which is the
   defect it carried while its literal omitted \"activating\"."
  [state]
  (not (contains? active-invoke-job-states (str state))))

(defn- stream-flag?
  [payload]
  (let [v (or (:stream payload) (get payload "stream"))]
    (cond
      (boolean? v) v
      (string? v) (true? (parse-bool v))
      :else false)))

(defn- send-ndjson!
  [channel event]
  (try
    (hk/send! channel (str (json/generate-string event) "\n") false)
    true
    (catch Throwable _
      false)))

(defn- sanitize-ms
  [v default-ms min-ms max-ms]
  (let [n (cond
            (integer? v) (long v)
            (number? v) (long v)
            (string? v) (parse-long v)
            :else nil)]
    (if (and (number? n) (pos? n))
      (max min-ms (min max-ms n))
      default-ms)))

(defn- handle-whistle-stream*
  "Long-running modem-style whistle with progressive NDJSON updates.
   Emits: started, job-event, heartbeat, done."
  [request config payload]
  (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
        prompt (or (:prompt payload) (get payload "prompt"))
        timeout-ms (some-> (or (:timeout-ms payload) (get payload "timeout-ms")) long)
        caller (or (some-> payload :caller str)
                   (some-> payload (get "caller") str)
                   "http-caller")
        requested-job-id (or (:job-id payload) (get payload "job-id")
                             (:job_id payload) (get payload "job_id"))
        mission-id (or (:mission-id payload) (get payload "mission-id"))
        poll-ms (sanitize-ms (or (:poll-ms payload) (get payload "poll-ms")) 1000 100 10000)
        heartbeat-ms (sanitize-ms (or (:heartbeat-ms payload) (get payload "heartbeat-ms")) 5000 500 60000)
        evidence-store (evidence-store-for-config config)
        ;; Warrant rides the handoff: same validation as handle-bell; the stream
        ;; path refuses malformed warrants before the channel opens.
        warrant-normalized
        (when-some [raw-warrants (or (:warrants payload) (get payload "warrants"))]
          (warrant/normalize-warrants raw-warrants))]
    (cond
      (or (nil? agent-id) (str/blank? (str agent-id)))
      (json-response 400 {:ok false :err "missing-agent-id"
                          :message "agent-id is required"})

      (nil? prompt)
      (json-response 400 {:ok false :err "missing-prompt"
                          :message "prompt is required"})

      (:handoff/refusal warrant-normalized)
      (json-response 400 {:ok false :err "warrant-invalid"
                          :message "warrants must be valid test-registry entries"
                          :field (name (:field warrant-normalized))
                          :value (:value warrant-normalized)})

      :else
      (let [job-id (create-invoke-job! {:evidence-store evidence-store
                                        :requested-job-id requested-job-id
                                        :agent-id agent-id
                                        :prompt prompt
                                        :caller caller
                                        :surface "whistle"
                                        :warrants warrant-normalized})
            mode (invoke-job-mode prompt)
            started-ms (System/currentTimeMillis)
            closed? (atom false)
            delivery-recorded? (atom false)
            mark-delivery!
            (fn [delivered? note]
              (when (compare-and-set! delivery-recorded? false true)
                (record-invoke-job-delivery-by-job-id!
                 job-id
                 {:surface "whistle-stream"
                  :destination (str "caller " caller " (stream)")
                  :delivered? (boolean delivered?)
                  :note (str note)})))]
        (hk/as-channel
         request
         {:on-close
          (fn [_channel _status]
            (reset! closed? true)
            (mark-delivery! false "whistle-stream-client-closed"))
          :on-open
          (fn [channel]
            (let [close-channel!
                (fn []
                  (try
                    (hk/close channel)
                    (catch Throwable _)))]
            (when-not (send-ndjson! channel
                                    {:type "started"
                                     :ok true
                                     :job-id job-id
                                     :state "queued"
                                     :mode mode
                                     :poll-ms poll-ms
                                     :heartbeat-ms heartbeat-ms
                                     :status-url (str "/api/alpha/invoke/jobs/" job-id)})
              (mark-delivery! false "whistle-stream-start-send-failed"))
            (.submit invoke-executor
                     ^Runnable
                     (fn []
                       (run-invoke-job! {:job-id job-id
                                         :agent-id agent-id
                                         :prompt prompt
                                         :caller caller
                                         :surface "whistle"
                                         :warrants warrant-normalized
                                         :timeout-ms timeout-ms
                                         :mission-id mission-id
                                         :evidence-store evidence-store})))
            (.submit invoke-executor
                     ^Runnable
                     (fn []
                       (loop [last-seq 0
                              last-heartbeat-ms started-ms]
                         (if @closed?
                           (close-channel!)
                           (let [job (get-invoke-job job-id)
                                 public-job (when job (invoke-job-public-view job))
                                 state (or (:state public-job) "unknown")
                                 events (:events public-job)
                                 new-events (->> events
                                                 (filter #(> (long (or (:seq %) 0)) (long last-seq)))
                                                 vec)
                                 next-seq (if (seq new-events)
                                            (long (or (:seq (last new-events)) last-seq))
                                            (long last-seq))]
                             (doseq [evt new-events]
                               (when-not (send-ndjson! channel
                                                       {:type "job-event"
                                                        :job-id job-id
                                                        :state state
                                                        :event evt})
                                 (reset! closed? true)))
                             (let [now (System/currentTimeMillis)
                                   terminal? (invoke-job-terminal-state? state)
                                   heartbeat-due? (and (not terminal?)
                                                       (>= (- now last-heartbeat-ms) heartbeat-ms))
                                   sent-heartbeat? (when heartbeat-due?
                                                     (send-ndjson!
                                                      channel
                                                      {:type "heartbeat"
                                                       :job-id job-id
                                                       :state state
                                                       :elapsed-ms (- now started-ms)
                                                       :last-event-seq next-seq}))
                                   next-heartbeat-ms (if heartbeat-due? now last-heartbeat-ms)]
                               (cond
                                 terminal?
                                 (do
                                   (if (send-ndjson! channel
                                                     {:type "done"
                                                      :ok (= "done" state)
                                                      :job-id job-id
                                                      :job public-job})
                                     (mark-delivery! true "whistle-stream-response")
                                     (mark-delivery! false "whistle-stream-send-failed"))
                                   (close-channel!))

                                 (false? sent-heartbeat?)
                                 (do
                                   (reset! closed? true)
                                   (mark-delivery! false "whistle-stream-heartbeat-send-failed")
                                   (close-channel!))

                                 :else
                                 (do
                                   (Thread/sleep poll-ms)
                                   (recur next-seq next-heartbeat-ms)))))))))))})
        ))))

(defn- handle-whistle-stream
  "POST /api/alpha/whistle-stream — NDJSON streaming whistle endpoint."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (handle-whistle-stream* request config payload))))

(defn- handle-whistle
  "POST /api/alpha/whistle — synchronous request-response to a registered agent.
   Body: {\"agent-id\": \"codex-1\", \"prompt\": \"...\", \"timeout-ms\": 3600000}
   Uses the canonical supervised invoke-job engine. At the strict response
   timeout the caller receives a pollable overrun job instead of losing it."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            prompt (or (:prompt payload) (get payload "prompt"))
            timeout-ms (some-> (or (:timeout-ms payload) (get payload "timeout-ms"))
                               long)
            caller (or (some-> payload :caller str)
                       (some-> payload (get "caller") str)
                       "http-caller")
            evidence-store (evidence-store-for-config config)
            warrant-normalized
            (when-some [raw-warrants (or (:warrants payload) (get payload "warrants"))]
              (warrant/normalize-warrants raw-warrants))]
        (if (stream-flag? payload)
          (handle-whistle-stream* request config payload)
          (cond
            (or (nil? agent-id) (str/blank? (str agent-id)))
            (json-response 400 {:ok false :err "missing-agent-id"
                                :message "agent-id is required"})

            (nil? prompt)
            (json-response 400 {:ok false :err "missing-prompt"
                                :message "prompt is required"})

            (:handoff/refusal warrant-normalized)
            (json-response 400 {:ok false :err "warrant-invalid"
                                :message "warrants must be valid test-registry entries"
                                :field (name (:field warrant-normalized))
                                :value (:value warrant-normalized)})

            :else
            (hk/as-channel
             request
             {:on-open
              (fn [channel]
                (.submit invoke-executor
                       ^Runnable
                       (fn []
                         (try
                           (let [wait-ms (long (or timeout-ms default-async-invoke-timeout-ms))
                                 job-id (create-invoke-job! {:evidence-store evidence-store
                                                            :agent-id agent-id
                                                            :prompt prompt
                                                            :caller caller
                                                            :surface "whistle"
                                                            :warrants warrant-normalized
                                                            :sync-reply? true})
                                 completed (promise)
                                 run-job #(run-invoke-job! {:job-id job-id
                                                           :agent-id agent-id
                                                           :prompt prompt
                                                           :caller caller
                                                           :surface "whistle"
                                                           :warrants warrant-normalized
                                                           :timeout-ms wait-ms
                                                           :evidence-store evidence-store})
                                 deliver! #(deliver completed %)]
                             (if (turn-queue/drainer-v2-enabled?)
                               (turn-queue/accept-async!
                                {:id (str job-id)
                                 :msg-id (str job-id)
                                 :to (str agent-id)
                                 :from caller
                                 :surface "whistle"
                                 :prompt prompt
                                 :process-fn (fn [_entry]
                                               (binding [turn-queue/*drained-by-outer* true]
                                                 (run-job)))
                                 :finalize-fn deliver!})
                               (future (deliver! (run-job))))
                             (let [outcome (deref completed wait-ms ::whistle-overrun)]
                               (if (= ::whistle-overrun outcome)
                                 (do
                                   (mark-invoke-job-overrun! job-id wait-ms)
                                   (hk/send! channel
                                             (json-response
                                              504
                                              {:ok false
                                               :error "timeout"
                                               :overrun true
                                               :job-id job-id
                                               :state "overrun"
                                               :status-url (str "/api/alpha/invoke/jobs/" job-id)})))
                                 (let [result (:result outcome)
                                       err (:error result)
                                       code (if (map? err) (:error/code err) :invoke-failed)
                                       msg (if (map? err) (:error/message err) (str err))]
                                   (record-invoke-job-delivery-by-job-id!
                                    job-id
                                    {:surface "whistle"
                                     :destination (str "caller " caller)
                                     :delivered? true
                                     :note (if (:ok result)
                                             "whistle-response"
                                             "whistle-error")})
                                   (hk/send! channel
                                             (if (:ok result)
                                               (json-response
                                                200
                                                (cond-> {:ok true
                                                         :job-id job-id
                                                         :response (:result result)
                                                         :agent-id (str agent-id)
                                                         :session-id (:session-id result)}
                                                  (extract-trace-id (:invoke-meta result))
                                                  (assoc :invoke-trace-id
                                                         (extract-trace-id
                                                          (:invoke-meta result)))))
                                               (json-response
                                                (if (= :agent-not-found code) 404 502)
                                                {:ok false
                                                 :job-id job-id
                                                 :error msg
                                                 :failure-kind (:failure-kind result)
                                                 :error-data (:error-data result)
                                                 :agent-id (str agent-id)})))))))
                           (catch Throwable t
                             (println (str "[whistle] async error: " (.getMessage t)))
                             (flush)
                             (hk/send! channel
                                       (json-response 500 {:ok false
                                                           :error "whistle-error"
                                                           :message (.getMessage t)})))))))})
            ))))))

(defn- handle-irc-send
  "POST /api/alpha/irc/send — send a one-line IRC message via configured relay.
   Body: {\"channel\": \"#futon\", \"text\": \"...\", \"from\": \"codex\"}."
  [request config]
  (let [payload (parse-json-map (read-body request))
        send-fn (:irc-send-fn config)]
    (cond
      (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})

      (not (fn? send-fn))
      (json-response 503 {:ok false :err "irc-unavailable"
                          :message "IRC relay is not configured on this node"})

      :else
      (let [channel (or (:channel payload) (get payload "channel"))
            text (or (:text payload) (get payload "text"))
            from (or (:from payload) (get payload "from") "codex")]
        (cond
          (or (nil? channel) (str/blank? (str channel)))
          (json-response 400 {:ok false :err "missing-channel"
                              :message "channel is required"})

          (or (nil? text) (str/blank? (str text)))
          (json-response 400 {:ok false :err "missing-text"
                              :message "text is required"})

          :else
          (try
            (send-fn (str channel) (str from) (str text))
            (json-response 200 {:ok true
                                :channel (str channel)
                                :from (str from)
                                :text (str text)})
            (catch Exception e
              (json-response 502 {:ok false :err "irc-send-failed"
                                  :message (.getMessage e)}))))))))



(defn- handle-coordination-qa
  "GET /api/alpha/coordination/qa?limit=N — unified mesh misrouting QA."
  [request]
  (let [params (parse-query-params request)
        limit (or (parse-int (get params "limit")) 100)]
    (json-response 200 (mesh-qa/current-report limit))))

(defn- handle-coordination-edges
  "GET /api/alpha/coordination/edges?limit=N — social-layer mesh edges.
   These are projected as outgoing coordination edges for mesh_trace.py; they
   complement the invoke-jobs ledger without replacing it."
  [request config]
  (let [params (parse-query-params request)
        limit (or (parse-int (get params "limit")) 50)
        edges (coordination-ledger/recent-mesh-edges
               limit (evidence-store-for-config config))]
    (json-response 200 {:ok true
                        :count (count edges)
                        :edges edges})))

(defn- handle-coordination-threads
  "GET /api/alpha/coordination/threads?limit=N — the bell conversation graph
   (E-crossed-bells): open bells, who-owes-whom (:by-agent), and A<->B crossings,
   correlated by the explicit :bellback-of. The :crossings list is the actionable
   signal — one side should whistle to reconcile (README-bells-and-whistles.md)."
  [request]
  (let [params (parse-query-params request)
        limit (or (parse-int (get params "limit")) 200)
        graph (bell-router/graph (recent-invoke-jobs limit))]
    (json-response 200 (assoc graph :ok true))))

(defn list-view-events
  "The job LIST omits tool_use :output (the tools' full output). Follow
   buffers render only :previews/:tools, and the outputs were ~85% of each
   poll: 29 Emacs pollers every 10 s parsed up to 850 KB each, ~2 MB/s of
   strings, and Joe's 10 GB Emacs spent 13% of its time in 0.65 s GCs
   (claude-13, 2026-11-16). GET /invoke/jobs/:id keeps the full events;
   ?events=full restores them in the list."
  [job]
  (cond-> job
    (seq (:events job))
    (update :events (fn [es] (mapv #(if (= "tool_use" (some-> (:type %) name))
                                      (dissoc % :output)
                                      %)
                                   es)))))

(defn- handle-invoke-jobs
  "GET /api/alpha/invoke/jobs?limit=N[&agent=ID][&events=full] — list recent
   invoke jobs, optionally only those addressed to agent ID (the window is then
   per agent). tool_use outputs are omitted unless events=full."
  [request]
  (let [params (parse-query-params request)
        limit (or (parse-int (get params "limit")) 20)
        agent-id (some-> (get params "agent") str str/trim not-empty)
        full? (= "full" (get params "events"))
        jobs (->> (recent-invoke-jobs limit agent-id)
                  (mapv invoke-job-public-view)
                  (mapv #(if full? % (list-view-events %))))]
    (json-response 200 (cond-> {:ok true
                                :count (count jobs)
                                :jobs jobs}
                         agent-id (assoc :agent-id agent-id)))))

(defn- handle-invoke-job
  "GET /api/alpha/invoke/jobs/:id — return one invoke-job snapshot."
  [job-id]
  (if-let [job (get-invoke-job job-id)]
    (json-response 200 {:ok true
                        :job (invoke-job-public-view job)})
    (json-response 404 {:ok false
                        :error "invoke-job-not-found"
                        :job-id (str job-id)})))

(defn- handle-ack-invoke-job
  "POST /api/alpha/invoke/jobs/:id/ack — acknowledge consumption of one inbox job."
  [job-id request]
  (let [payload (or (parse-json-map (read-body request)) {})
        note (some-> (or (:note payload) (get payload "note")) str)
        result-text (some-> (or (:result payload) (get payload "result")) str)
        job (get-invoke-job job-id)]
    (cond
      (nil? job)
      (json-response 404 {:ok false
                          :error "invoke-job-not-found"
                          :job-id (str job-id)})

      (nil? (:inbox-path job))
      (json-response 409 {:ok false
                          :error "not-inbox-job"
                          :job-id (str job-id)
                          :state (str (:state job))})

      (not= "delivered" (str (:state job)))
      (json-response 409 {:ok false
                          :error "invoke-job-not-delivered"
                          :job-id (str job-id)
                          :state (str (:state job))})

      :else
      (let [finalized? (finalize-invoke-job!
                        (str job-id) "done" nil nil
                        (cond-> {:ok true}
                          result-text (assoc :result result-text))
                        (:session-id job))]
        (if-not finalized?
          (let [current (get-invoke-job job-id)]
            (json-response 409 {:ok false
                                :error "invoke-job-not-delivered"
                                :job-id (str job-id)
                                :state (str (:state current))}))
          (do
            (record-invoke-job-delivery-by-job-id!
             (str job-id)
             {:surface "inbox"
              :destination (:inbox-path job)
              :delivered? true
              :note "inbox-consumed-ack"})
            ;; An ack IS the liveness signal for a pull-only seat, and the only
            ;; one it can emit. invoke-agent! refuses such a seat before it
            ;; reaches the last-active update, and nothing on the inbox path
            ;; touched it -- so :agent/last-active froze at registration and the
            ;; seat aged monotonically however much traffic it consumed. The
            ;; idle reaper reads last-active, so a busy pull-only seat was
            ;; reapable by construction; claude-clink-1 was reaped mid-watch on
            ;; 2026-08-26 and its bells then failed agent-not-found in silence.
            (try (reg/update-agent! (str (:agent-id job)))
                 (catch Throwable t
                   (println (str "[agency-inbox] last-active touch failed for "
                                 (:agent-id job) ": " (.getMessage t)))))
            (update-invoke-jobs-ledger!
             (fn [ledger]
               (if-let [current (get-in ledger [:jobs (str job-id)])]
                 (assoc-in ledger [:jobs (str job-id)]
                           (append-job-event current "acked" {:note note}))
                 ledger)))
            (try
              (agency-inbox/move-to-consumed! (:inbox-path job) job-id)
              (catch Throwable t
                (println (str "[agency-inbox] consumed-file move failed for " job-id
                              ": " (.getMessage t)))
                (flush)))
            (json-response 200 {:ok true
                                :job-id (str job-id)
                                :state "done"
                                :delivery (:delivery (get-invoke-job job-id))})))))))

(defn- handle-agency-queue
  "GET /api/alpha/agency/queue?all=1 — operator view of the per-agent turn
   queues: pending depth, the queued turns themselves, who is mid-drain, and
   which queues are held. The queue is what the jobs window cannot show: a
   bell sitting behind a slow turn has no job yet."
  [request]
  (let [params (parse-query-params request)
        all? (contains? #{"1" "true" "yes"} (str/lower-case (str (get params "all" ""))))]
    (json-response 200 (assoc (turn-queue/queue-view all?) :ok true))))

(defn- queue-agent-param [request]
  (let [payload (or (parse-json-map (read-body request)) {})]
    {:payload payload
     :agent (some-> (or (:agent payload) (get payload "agent")
                        (:agent-id payload) (get payload "agent-id"))
                    str str/trim not-empty)}))

(defn- handle-agency-queue-hold
  "POST /api/alpha/agency/queue/hold {agent, reason, by, ttl-minutes|ttl-ms}
   — hold a queue. The turn already in flight finishes; nothing new is popped
   until release. Bells keep queueing behind the hold."
  [request]
  (let [{:keys [payload agent]} (queue-agent-param request)]
    (if-not agent
      (json-response 400 {:ok false :error "agent-required"})
      (let [ttl-ms (or (some-> (or (:ttl-ms payload) (get payload "ttl-ms")) str parse-int)
                       (some-> (or (:ttl-minutes payload) (get payload "ttl-minutes"))
                               str parse-int (* 60000)))
            hold (turn-queue/hold!
                  agent
                  {:reason (some-> (or (:reason payload) (get payload "reason")) str str/trim not-empty)
                   :by (some-> (or (:by payload) (get payload "by")) str str/trim not-empty)
                   :ttl-ms ttl-ms})
            pending (count (get-in (turn-queue/snapshot) [:queues agent]))]
        (json-response 200 {:ok true :agent-id agent :hold hold :pending pending})))))

(defn- handle-agency-queue-release
  "POST /api/alpha/agency/queue/release {agent} — lift a hold and wake the
   drainer so the backlog resumes immediately."
  [request]
  (let [{:keys [agent]} (queue-agent-param request)]
    (if-not agent
      (json-response 400 {:ok false :error "agent-required"})
      (json-response 200 (assoc (turn-queue/release! agent) :ok true)))))

(defn- handle-agency-queue-shunt [request]
  (let [{:keys [payload agent]} (queue-agent-param request)]
    (if-not agent
      (json-response 400 {:ok false :error "agent-required"})
      (json-response 200
                     (assoc (turn-queue/shunt!
                             agent {:reason (or (:reason payload) (get payload "reason"))
                                    :by (or (:by payload) (get payload "by"))})
                            :ok true)))))

(defn- handle-agency-queue-consult [request config]
  (let [{:keys [payload agent]} (queue-agent-param request)
        prompt (or (:prompt payload) (get payload "prompt"))
        caller (str (or (:caller payload) (get payload "caller") "joe"))]
    (cond
      (nil? agent) (json-response 400 {:ok false :error "agent-required"})
      (str/blank? (str prompt)) (json-response 400 {:ok false :error "prompt-required"})
      :else
      (try
        (let [turn-id (str "consult-" (UUID/randomUUID))
              session-id (some-> (reg/get-agent agent) :agent/session-id)
              effective-prompt (wrap-agent-facing-surface
                                prompt "operator-consult" caller agent nil session-id)
              result (turn-queue/accept-operator-block!
                      {:id turn-id :msg-id turn-id :to agent :from caller
                       :surface "operator-consult" :prompt effective-prompt
                       :process-fn
                       (fn [entry]
                         (binding [turn-queue/*drained-by-outer* true
                                   turn-queue/*turn-id* (:id entry)]
                           (reg/invoke-agent!
                            agent effective-prompt
                            {:turn-id turn-id :surface "operator-consult"
                             :caller caller
                             :evidence-store (evidence-store-for-config config)})))})]
          (json-response 200 (assoc result :ok (not (contains? result :error))
                                    :turn-id turn-id)))
        (catch clojure.lang.ExceptionInfo e
          (json-response 409 {:ok false :error (name (or (:reason (ex-data e))
                                                         :consult-refused))
                              :message (.getMessage e)}))))))

(defn- handle-agency-queue-retire-shunt [request]
  (let [{:keys [payload agent]} (queue-agent-param request)]
    (if-not agent
      (json-response 400 {:ok false :error "agent-required"})
      (try
        (json-response 200
                       (assoc (turn-queue/retire-shunt!
                               agent {:replacement-turn-id
                                      (or (:replacement-turn-id payload)
                                          (get payload "replacement-turn-id"))
                                      :summary (or (:summary payload) (get payload "summary"))
                                      :by (or (:by payload) (get payload "by"))})
                              :ok true))
        (catch clojure.lang.ExceptionInfo e
          (json-response 409 {:ok false :error (name (or (:reason (ex-data e))
                                                         :retire-shunt-refused))
                              :message (.getMessage e)}))))))

(defn- handle-agency-queue-open-intake [request]
  (let [{:keys [agent]} (queue-agent-param request)]
    (if-not agent
      (json-response 400 {:ok false :error "agent-required"})
      (try
        (json-response 200 (assoc (turn-queue/open-intake! agent) :ok true))
        (catch clojure.lang.ExceptionInfo e
          (json-response 409 {:ok false :error (name (or (:reason (ex-data e))
                                                         :open-intake-refused))
                              :message (.getMessage e)}))))))

(defn- interrupt-agent-process-tree!
  "Best-effort termination of AGENT-ID's live invoke subprocess tree.
   Returns a result map; never throws."
  [agent-id]
  (try
    (require 'futon3c.dev)
    (if-let [interrupt-fn (resolve 'futon3c.dev/interrupt-agent-invoke!)]
      (interrupt-fn (str agent-id))
      {:ok false :error "interrupt-unavailable"})
    (catch Throwable t
      {:ok false :error "interrupt-error" :message (.getMessage t)})))

(defn- handle-cancel-invoke-job
  "POST /api/alpha/invoke/jobs/:id/cancel — end THAT job by explicit request.

   This is the intended way to stop a long-running turn now that the wall-clock
   ceiling is opt-in (see job-ceiling-ms). Order matters: take the terminal
   transition FIRST so this cancellation wins the single-finalizer race, then
   kill the process tree and interrupt the supervising worker. Finalizing after
   the kill would let the worker's own error path record 'failed' instead.

   The kill is at JOB grain: the process tree is destroyed only when the job
   named in the URL is the one the agent is executing (see
   executing-invoke-job-ids-for-agent). Cancelling a queued job therefore ends
   that job and leaves the agent's running turn alone — the F8 slice-7 incident
   (2026-09-05) is the case this refuses."
  [job-id request]
  (let [payload (or (parse-json-map (read-body request)) {})
        caller (or (some-> (or (:caller payload) (get payload "caller")) str str/trim not-empty)
                   "http-caller")
        reason (some-> (or (:reason payload) (get payload "reason")) str str/trim not-empty)
        job (get-invoke-job job-id)]
    (cond
      (nil? job)
      (json-response 404 {:ok false
                          :error "invoke-job-not-found"
                          :job-id (str job-id)})

      (not (contains? active-invoke-job-states (str (:state job))))
      (json-response 409 {:ok false
                          :error "invoke-job-already-terminal"
                          :job-id (str job-id)
                          :state (str (:state job))})

      :else
      (let [agent-id (str (:agent-id job))
            ;; JOB grain, not agent grain. The ledger transition and the worker
            ;; interrupt below are already per-job; the process-tree kill was
            ;; not, and futon3c.dev/interrupt-agent-invoke! has no job to check
            ;; against because its control is registered per agent. So decide
            ;; here: the tree may only be destroyed when the job named in the
            ;; URL is the one — the only one — the agent is executing.
            executing (executing-invoke-job-ids-for-agent agent-id)
            other-executing (vec (remove #(= (str job-id) %) executing))
            owns-process? (and (contains? (set executing) (str job-id))
                               (empty? other-executing))
            message (str "Cancelled by " caller
                         (when reason (str ": " reason)))
            finalized? (finalize-invoke-job!
                        job-id "cancelled" "operator-cancelled" message
                        {:ok false
                         :error {:error/code :cancelled
                                 :error/message message}}
                        (:session-id job))
            interrupt (cond
                        owns-process?
                        (interrupt-agent-process-tree! agent-id)

                        (empty? executing)
                        {:ok false
                         :agent-id agent-id
                         :action :no-executing-job
                         :message (str agent-id " is executing no job; "
                                       job-id " was ended in the ledger without "
                                       "a process interrupt.")}

                        :else
                        {:ok false
                         :agent-id agent-id
                         :action :refused-not-the-executing-job
                         :executing-job-ids other-executing
                         :message (str "Refusing to interrupt " agent-id ": it is "
                                       "executing " (str/join ", " other-executing)
                                       ", not " job-id ". The named job was ended "
                                       "in the ledger; no process was killed.")})
            worker-interrupted? (boolean (interrupt-job-worker! job-id))]
        ;; Only free the seat when nothing else of its own is still running —
        ;; marking it idle mid-turn is how a cancelled duplicate used to hand
        ;; the agent's live turn away to the next queued dispatch.
        (when (empty? other-executing)
          (try (reg/mark-agent-idle! agent-id) (catch Throwable _)))
        (json-response 200 {:ok true
                            :job-id (str job-id)
                            :agent-id agent-id
                            :state "cancelled"
                            :finalized finalized?
                            :worker-interrupted worker-interrupted?
                            :process-interrupted owns-process?
                            :preserved-job-ids other-executing
                            :process-interrupt interrupt})))))

(defn- relay-invoke-delivery-over-ws!
  "Best-effort relay of a delivery receipt to a WS-connected agent node."
  [agent-id invoke-trace-id {:keys [surface destination delivered? note]}]
  (try
    (ws-invoke/send-frame!
     (str agent-id)
     {"type" "invoke_delivery"
      "agent_id" (str agent-id)
      "invoke_trace_id" (str invoke-trace-id)
      "surface" (str (or surface "unknown"))
      "destination" (str (or destination "unknown"))
      "delivered" (boolean delivered?)
      "note" (str (or note ""))})
    (catch Throwable _
      false)))

(defn- handle-invoke-delivery
  "POST /api/alpha/invoke-delivery — record where an invoke reply was delivered.
   Body: {\"agent-id\":\"codex-1\",\"invoke-trace-id\":\"invoke-...\",\"surface\":\"irc\",
          \"destination\":\"#futon as <codex>\",\"delivered\":true,\"note\":\"...\"}."
  [request _config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [agent-id (or (:agent-id payload) (get payload "agent-id"))
            invoke-trace-id (or (:invoke-trace-id payload) (get payload "invoke-trace-id")
                                (:invoke_trace_id payload) (get payload "invoke_trace_id"))
            surface (or (:surface payload) (get payload "surface"))
            destination (or (:destination payload) (get payload "destination"))
            note (or (:note payload) (get payload "note"))
            delivered (let [v (or (:delivered payload) (get payload "delivered"))]
                        (cond
                          (boolean? v) v
                          (string? v) (if-some [b (parse-bool v)] b true)
                          :else true))
            receipt {:surface (str (or surface "unknown"))
                     :destination (str (or destination "unknown"))
                     :delivered? delivered
                     :note (str (or note ""))}]
        (cond
          (or (nil? agent-id) (str/blank? (str agent-id)))
          (json-response 400 {:ok false :err "missing-agent-id"
                              :message "agent-id is required"})

          (or (nil? invoke-trace-id) (str/blank? (str invoke-trace-id)))
          (json-response 400 {:ok false :err "missing-invoke-trace-id"
                              :message "invoke-trace-id is required"})

          :else
          (let [trace-id (str invoke-trace-id)
                aid (str agent-id)
                _ (record-invoke-job-delivery! trace-id receipt)
                record-fn (*resolve-delivery-recorder*)
                local-record
                (if record-fn
                  (try
                    {:attempted? true
                     :recorded? (boolean (record-fn aid trace-id receipt))}
                    (catch Throwable t
                      {:attempted? true
                       :recorded? false
                       :error (.getMessage t)}))
                  {:attempted? false
                   :recorded? false})
                ws-relayed? (when-not (:recorded? local-record)
                              (relay-invoke-delivery-over-ws! aid trace-id receipt))]
            (cond
              (:recorded? local-record)
              (json-response 200 {:ok true
                                  :agent-id aid
                                  :invoke-trace-id trace-id
                                  :recorded true
                                  :relayed false})

              ws-relayed?
              (json-response 200 {:ok true
                                  :agent-id aid
                                  :invoke-trace-id trace-id
                                  :recorded false
                                  :relayed true})

              (:attempted? local-record)
              (json-response 502 {:ok false
                                  :err "invoke-delivery-record-failed"
                                  :message (or (:error local-record)
                                               "delivery receipt could not be written")})

              :else
              (json-response 503 {:ok false
                                  :err "invoke-delivery-unavailable"
                                  :message "invoke delivery recorder not available on this node"}))))))))

(defn- handle-irc-history
  "GET /api/alpha/irc/history — recent IRC messages in chat-friendly format.
   Query params: channel (default #futon), limit (default 50, max 200), since (ISO)."
  [request config]
  (let [params (parse-query-params request)
        channel (or (non-blank-string (get params "channel")) "#futon")
        limit (min (or (parse-int (get params "limit")) 50) 200)
        since (non-blank-string (get params "since"))
        evidence-store (evidence-store-for-config config)
        query (cond-> {:query/subject {:ref/type :thread
                                       :ref/id (str "irc/" channel)}
                       :query/type :forum-post
                       :query/limit limit}
                since (assoc :query/since since))
        entries (estore/query* evidence-store query)
        messages (mapv (fn [e]
                         {:nick (:evidence/author e)
                          :text (get-in e [:evidence/body :text])
                          :at (:evidence/at e)
                          :channel (get-in e [:evidence/body :channel])})
                       entries)]
    (json-response 200 {:ok true
                        :channel channel
                        :count (count messages)
                        :messages messages})))

(defn- handle-agents-list
  "GET /api/alpha/agents — list all registered agents."
  [_config]
  (let [status (reg/registry-status)]
    (json-response 200 {:ok true
                        :count (:count status)
                        :agents (:agents status)})))

(defn- handle-agent-clock
  "GET /api/alpha/agent-clock?agent-id=X&session-id=Y — the live auto-clock for
   that agent session (campaign/mission/excursion + witness). The repl buffer polls
   this on turn-end so its display reflects the durable clock the agent's tool-edits
   feed, instead of a disconnected Emacs-side clock (C-cascade-real D1/O3 sync).
   Without session-id, the agent's registered session is used: clocks are kept
   per session, so the session-less key alone read as unclocked."
  [request]
  (let [params (parse-query-params request)
        agent-id (get params "agent-id")
        session-id (or (not-empty (str/trim (str (get params "session-id"))))
                       (some-> (reg/get-agent (str agent-id)) :agent/session-id str))]
    (if (str/blank? (str agent-id))
      (json-response 400 {:ok false :error "agent-id required"})
      (let [state (clock-store/current-state agent-id session-id)
            clock (:clock state)
            room-binding (hazel-room-binding/room-for-clock clock)]
        (json-response 200 {:ok true
                            :agent-id agent-id
                            :session-id session-id
                            :campaign-id (:campaign-id clock)
                            :mission-id (:mission-id clock)
                            :excursion-id (:excursion-id clock)
                            :ticket-id (:ticket-id clock)
                            :hazel-room-id (:path room-binding)
                            :futon-room-address (:futon-address room-binding)
                            :hazel-room-binding room-binding
                            :witness (:last-auto-clock-witness state)})))))

(declare handle-agent-get*)

(defn- handle-agent-pouch
  "GET /api/alpha/agents/:id/pouch — is this seat running in a warm pouch?
   For the REPL Cooked line (Joe, 2026-08-22): under the joey gate most seats
   are cold even with kangaroo on, and the operator could not see which."
  [agent-id request]
  (let [snap (get (agent-pouch/snapshot) agent-id)
        session-id (some-> (get (parse-query-params request) "session")
                           str str/trim not-empty)
        turns (when session-id
                (agent-pouch/turns-without-operator agent-id session-id))]
    (json-response 200
                   (cond-> {:ok true
                            :agent-id agent-id
                            :kangaroo-enabled (agent-pouch/enabled?)
                            :warm (boolean (:alive? snap))
                            :in-flight (boolean (:in-flight? snap))
                            :joey (:joey? snap)
                            :session-bytes (:session-bytes snap)
                            :turn-count (:turn-count snap)}
                     session-id
                     (assoc :turns-without-operator turns
                            :autorunner (agent-pouch/unwatched-run? agent-id session-id))))))

(declare handle-agent-compact-status)

(defn- handle-agent-get
  "GET /api/alpha/agents/:id — return a single agent's details.
   Also serves GET /api/alpha/agents/:id/pouch and :id/compact/:turn-id: make-handler's agents/(.+) clause
   captures that path in the closure built at startup, and this var is the
   reload-safe point behind it."
  ;; The 2-arity is what make-handler closures built before 2026-11-03 call
  ;; (a :reload does not rebuild them): it serves /pouch without ?session=.
  ([config agent-id] (handle-agent-get config agent-id nil))
  ([_config agent-id request]
   (if-let [[_ aid turn-id] (re-matches #"([^/]+)/compact/([^/]+)" agent-id)]
     ;; GET /api/alpha/agents/:id/compact/:turn-id — routed here for the same
     ;; reason as /pouch.
     (handle-agent-compact-status (enc/decode-uri-component aid)
                                  (enc/decode-uri-component turn-id))
     (if (str/ends-with? agent-id "/pouch")
       (handle-agent-pouch (subs agent-id 0 (- (count agent-id) (count "/pouch"))) request)
       (handle-agent-get* agent-id)))))

(defn- handle-agent-get*
  [agent-id]
  (let [record (reg/get-agent agent-id)
        registered-id (some-> record :agent/id :id/value str)
        status (reg/registry-status)
        agent (when registered-id (get-in status [:agents registered-id]))]
    (if agent
      (json-response 200 {:ok true :agent-id agent-id :agent agent})
      (json-response 404 {:ok false :error (str "Agent not found: " agent-id)}))))

(defn- handle-agent-delete
  "DELETE /api/alpha/agents/:id — deregister an agent."
  [_config agent-id]
  (let [result (reg/unregister-agent! agent-id)]
    (if (:ok result)
      (json-response 200 {:ok true :agent-id agent-id :deregistered true})
      (let [err (:error result)
            code (if (map? err) (:error/code err) :deregister-failed)]
        (json-response (if (= :agent-not-found code) 404 502)
                       {:ok false
                        :error (if (= :agent-not-found code)
                                 (str "Agent not found: " agent-id)
                                 (if (map? err)
                                   (:error/message err)
                                   (str err)))})))))

(defn- handle-agent-reset-session
  "POST /api/alpha/agents/:id/reset-session — clear an agent's session so the
   next invoke starts a fresh conversation. Useful when a session becomes
   poisoned (e.g. invalid tool-use in conversation history)."
  [_config agent-id]
  (let [result (reg/reset-session! agent-id)]
    (if (:ok result)
      (json-response 200 {:ok true
                          :agent-id (:agent-id result)
                          :old-session-id (:old-session-id result)})
      (let [err (:error result)
            code (if (map? err) (:error/code err) :reset-failed)]
        (json-response (if (= :agent-not-found code) 404 502)
                       {:ok false
                        :error (if (= :agent-not-found code)
                                 (str "Agent not found: " agent-id)
                                 (if (map? err)
                                   (:error/message err)
                                   (str err)))})))))

(defn- handle-agent-status
  "POST /api/alpha/agents/:id/status — report external invoke state.
   Body: {\"source\": \"emacs-agent-chat\", \"status\": \"invoking\"|\"idle\",
          \"activity\": \"optional description\", \"session_id\": \"optional\"}
   Emacs (or any surface) calls this to tell the server an agent is busy."
  [_config agent-id request]
  (let [payload (parse-json-map (read-body request))
        source (or (:source payload) (get payload "source") "http-api")
        status-val (or (:status payload) (get payload "status"))
        activity (or (:activity payload) (get payload "activity"))
        session-id (or (:session_id payload) (get payload "session_id")
                       (:session-id payload) (get payload "session-id"))]
    (if (str/blank? (str status-val))
      (json-response 400 {:ok false :err "missing-status"
                          :message "Body must include \"status\": \"invoking\" or \"idle\""})
      (let [result (reg/report-external-invoke!
                    agent-id source
                    (cond-> {:status status-val}
                      activity (assoc :activity activity)
                      session-id (assoc :session-id session-id)))]
        (json-response 200 result)))))

(defn- handle-agent-interrupt-invoke
  "POST /api/alpha/agents/:id/interrupt-invoke — request a best-effort
   interruption of the agent's current local invoke subprocess tree."
  [_config agent-id request]
  (let [payload (or (parse-json-map (read-body request)) {})
        requested-job-id (or (:job-id payload) (get payload "job-id")
                             (:job_id payload) (get payload "job_id"))
        running-job (running-invoke-job-for-agent agent-id)
        running-job-id (some-> running-job :job-id str)
        requested-job-id (some-> requested-job-id str str/trim not-empty)]
    (cond
      (and requested-job-id running-job-id (not= requested-job-id running-job-id))
      (json-response 409 {:ok false
                          :agent-id (str agent-id)
                          :error "running-job-mismatch"
                          :requested-job-id requested-job-id
                          :running-job-id running-job-id})

      :else
      (try
        (require 'futon3c.dev)
        (if-let [interrupt-fn (resolve 'futon3c.dev/interrupt-agent-invoke!)]
          (let [result (interrupt-fn (str agent-id))]
            (json-response (if (:ok result) 200 409)
                           (cond-> (assoc result
                                          :running-job-id running-job-id
                                          ;; The harness control stops between
                                          ;; rounds. Interrupt the registered
                                          ;; HTTP worker too, so a tool that is
                                          ;; already walking files can observe
                                          ;; Thread.interrupted and unwind.
                                          :worker-interrupted
                                          (boolean
                                           (and (:ok result)
                                                running-job-id
                                                (interrupt-job-worker!
                                                 running-job-id))))
                             requested-job-id
                             (assoc :requested-job-id requested-job-id))))
          (json-response 503 {:ok false
                              :agent-id (str agent-id)
                              :error "interrupt-unavailable"
                              :message "local invoke interrupt surface is unavailable"}))
        (catch Throwable t
          (json-response 500 {:ok false
                              :agent-id (str agent-id)
                              :error "interrupt-error"
                              :message (.getMessage t)}))))))

(def ^:private compact-cold-timeout-ms
  ;; Compacting ~500k of context took claude-13 >2 min on 2026-08-22 (the 1M
  ;; auto-compactions in ground control ran 115-184 s), so 120 s answered 202
  ;; on exactly the sessions this exists for. The Emacs caller is async.
  300000)

(defn- compact-turn-queue-busy? [agent-id]
  ;; A cold compaction runs as a turn-queue entry and never flips the registry
  ;; to :invoking, so a second POST while one was draining queued a redundant
  ;; compaction instead of answering 409 (claude-14, 2026-08-23).
  (let [state (turn-queue/snapshot)
        aid (str agent-id)]
    (or (contains? (set (:draining state)) aid)
        (pos? (count (get-in state [:queues aid] []))))))

(defonce ^:private !running-compacts
  ;; agent-id -> turn-id of the compact executing now. pop-next! takes an entry
  ;; off :queues as it starts, so the queue alone cannot see a running compact
  ;; and a POST during one would queue a redundant second compaction.
  (atom {}))

(defonce ^:private !compact-outcomes
  ;; agent-id -> {:turn-id .. :outcome ..} for the agent's latest finished
  ;; compact. A queued compact answers its POST with 202 before it runs, so
  ;; the REPL polls GET .../compact/<turn-id> for the outcome; without this the
  ;; buffer's last word was "[compact] queued" for the whole run and after it
  ;; (claude-13, 2026-11-10).
  (atom {}))

(defn- pending-compact-entry [agent-id]
  (let [state (turn-queue/snapshot)
        aid (str agent-id)]
    (or (some (fn [id]
                (let [entry (get-in state [:entries id])]
                  (when (and (= "compact-control" (:from entry))
                             (= "control" (:surface entry))
                             (= "/compact" (:prompt entry)))
                    entry)))
              (get-in state [:queues aid] []))
        (when-let [id (get @!running-compacts aid)]
          {:id id}))))

(defn- compact-agent-busy? [agent agent-id]
  ;; Job counts cover bell/invoke jobs; an operator turn from the REPL
  ;; (invoke-stream) only shows as registry status :invoking (claude-13 was
  ;; mid-turn with both counts nil, 2026-08-22).
  (or (contains? #{:invoking "invoking"} (:agent/status agent))
      (pos? (+ (long (or (:running-jobs agent) (:agent/running-jobs agent) 0))
               (long (or (:queued-jobs agent) (:agent/queued-jobs agent) 0))))
      (compact-turn-queue-busy? agent-id)))

(defn- compact-witness
  "Did the CLI write a manual compact_boundary for SESSION-ID at/after START-MS?
   Fallback for invoke-fn closures built before the stream parser learned to
   surface compact_result (registered seats keep their old closure across a
   dev.clj reload). Reads the tail of ~/.claude/projects/*/<sid>.jsonl."
  [session-id start-ms]
  (try
    (let [root (claude-projects-root)
          f (->> (.listFiles root)
                 (filter #(.isDirectory ^java.io.File %))
                 (map #(io/file % (str session-id ".jsonl")))
                 (filter #(.exists ^java.io.File %))
                 first)]
      (when f
        (let [len (.length ^java.io.File f)
              from (max 0 (- len 262144))
              raf (java.io.RandomAccessFile. ^java.io.File f "r")
              buf (byte-array (- len from))]
          (try (.seek raf from) (.readFully raf buf) (finally (.close raf)))
          (->> (str/split-lines (String. buf "UTF-8"))
               (filter #(str/includes? % "\"compact_boundary\""))
               (keep #(try (json/parse-string % true) (catch Throwable _ nil)))
               (filter #(= "manual" (get-in % [:compactMetadata :trigger])))
               (filter #(some-> (:timestamp %) java.time.Instant/parse .toEpochMilli
                                (>= (- start-ms 5000))))
               last))))
    (catch Throwable _ nil)))

(defn- cold-compact-result [result start-ms]
  (let [witness (when (nil? (:compact-result result))
                  (compact-witness (:session-id result) start-ms))
        result (cond-> result
                 witness (assoc :compact-result "success"
                                :compact-witness (:compactMetadata witness)))]
    (cond-> {:ok (= "success" (:compact-result result))
             :compact-result (:compact-result result)
             :compact-error (:compact-error result)
             :session-id (:session-id result)
             :usage (:usage result)
             :total-cost-usd (:total-cost-usd result)
             :path "cold"}
      (:compact-witness result) (assoc :compact-witness (:compact-witness result)))))

(def ^:private compact-heartbeat-ms
  ;; voxterm counts an agent chip's activity as live for 120 s (server.py); a
  ;; compaction of a large session runs 2-3 min, so a single stamp at the start
  ;; would blank the chip partway through.
  30000)

(defn- stamp-compacting! [aid]
  (try (reg/update-invoke-activity! aid "compacting context")
       (catch Throwable _ nil)))

(defn- perform-queued-compact! [agent-id entry]
  ;; A compaction bypasses reg/invoke-agent!, so the roster read :idle with no
  ;; activity for its whole run and voxterm's chip went blank; a park resume
  ;; queued behind one looked lost (Joe, 2026-09-12).
  (let [aid (str agent-id)
        done (promise)]
    (swap! !running-compacts assoc aid (:id entry))
    (stamp-compacting! aid)
    (let [heartbeat (future
                      (loop []
                        (when (= ::beat (deref done compact-heartbeat-ms ::beat))
                          (stamp-compacting! aid)
                          (recur))))
          outcome (volatile! {:ok false :error "compaction threw"})]
        (try
          (binding [turn-queue/*drained-by-outer* true
                    turn-queue/*turn-id* (:id entry)]
            (let [warm-result (agent-pouch/compact-pouch! aid {:wait? true})]
              (vreset! outcome
                       (if (not= "no warm pouch" (:error warm-result))
                         (assoc warm-result :path "warm")
                         (let [agent (reg/get-agent aid)
                               invoke-fn (:agent/invoke-fn agent)]
                           (if (fn? invoke-fn)
                             (let [start-ms (System/currentTimeMillis)]
                               (cold-compact-result
                                (invoke-fn "/compact" (:agent/session-id agent)) start-ms))
                             {:ok false :error "no local agent" :path "cold"}))))))
          (finally
            ;; Stop the heartbeat before going idle, so no stamp lands after.
            (deliver done true)
            (try @heartbeat (catch Throwable _ nil))
            (try (reg/mark-agent-idle! aid) (catch Throwable _ nil))
            ;; Record the outcome before clearing the running mark, so a status
            ;; poll never sees the compact as neither running nor done.
            (swap! !compact-outcomes assoc aid
                   {:turn-id (:id entry)
                    :outcome (select-keys @outcome
                                          [:ok :error :path :compact-result
                                           :compact-error :total-cost-usd])})
            (swap! !running-compacts dissoc aid))))))

(defn- compact-turn-state
  "Where compact turn TURN-ID for AGENT-ID stands: queued, running, done, unknown."
  [agent-id turn-id]
  (let [aid (str agent-id)
        done (get @!compact-outcomes aid)]
    (cond
      (= turn-id (:turn-id done)) {:state "done" :turn-id turn-id
                                   :outcome (:outcome done)}
      (= turn-id (get @!running-compacts aid)) {:state "running" :turn-id turn-id}
      (some #{turn-id} (get-in (turn-queue/snapshot) [:queues aid]))
      {:state "queued" :turn-id turn-id}
      :else {:state "unknown" :turn-id turn-id})))

(defn- handle-agent-compact-status
  "GET /api/alpha/agents/:id/compact/:turn-id — state of a queued compact."
  [agent-id turn-id]
  (json-response 200 (assoc (compact-turn-state agent-id turn-id) :ok true)))

(defn- enqueue-compact! [agent-id]
  (let [turn-id (str "compact-" (UUID/randomUUID))]
    (turn-queue/accept-async!
     {:id turn-id
      :msg-id turn-id
      :to (str agent-id)
      :from "compact-control"
      :surface "control"
      :prompt "/compact"
      :process-fn #(perform-queued-compact! agent-id %)
      :finalize-fn
      (fn [result]
        (println
         (str "[compact-control] agent-id=" agent-id
              " turn-id=" turn-id
              " path=" (:path result)
              " compact-result=" (pr-str result))))})))

(defn- handle-agent-compact
  "POST /api/alpha/agents/:id/compact — compact through a warm or cold seat."
  [_config agent-id _request]
  (let [aid (str agent-id)
        pending (pending-compact-entry aid)
        agent (reg/get-agent aid)
        warm (get (agent-pouch/snapshot) aid)
        job-counts (get (active-invoke-job-counts)
                        (canonical-job-agent-id aid) {})
        agent (merge job-counts agent)]
    (cond
      pending
      (json-response 202 {:ok true :queued true :deduped true
                          :turn-id (:id pending) :path "queued"})

      (and (not (:alive? warm)) (not (fn? (:agent/invoke-fn agent))))
      (json-response 404 {:ok false :error "no local agent"})

      :else
      (let [busy? (or (:in-flight? warm) (compact-agent-busy? agent aid))
            state-before (turn-queue/snapshot)
            ;; :ahead counts turns waiting in the queue; the turn being drained
            ;; now is reported apart, since it is often only closing (its reply
            ;; already shown) and "1 ahead" then read as a wait (2026-11-10).
            ahead (count (get-in state-before [:queues aid] []))
            draining? (contains? (set (:draining state-before)) aid)
            {:keys [waiter entry]} (enqueue-compact! aid)
            turn-id (:id entry)]
        (if busy?
          (json-response 202 {:ok true :queued true :turn-id turn-id
                              :ahead ahead :draining draining?
                              :path "queued"})
          (let [result (deref waiter compact-cold-timeout-ms ::compact-timeout)]
            (if (= ::compact-timeout result)
              (json-response 202 {:ok false :error "compaction pending"
                                  :turn-id turn-id :path "queued"})
              ;; mark-terminal! decorates the waiter value with the whole queue
              ;; entry; the client gets the compact outcome only.
              (json-response 200 (dissoc result :turn-queue/status
                                         :turn-queue/entry
                                         :turn-queue/reply-route)))))))))

;; =============================================================================
;; CYDER process endpoints
;; =============================================================================

(defn- handle-processes-list
  "GET /api/alpha/processes — list all registered processes."
  [_config]
  (let [status (cyder/registry-status)]
    (json-response 200 {:ok true
                        :count (:count status)
                        :processes (:processes status)})))

(defn- handle-process-get
  "GET /api/alpha/processes/:id — inspect a single process."
  [_config process-id]
  (let [result (cyder/inspect process-id)]
    (if (:ok result)
      (json-response 200 result)
      (json-response 404 result))))

(defn- handle-process-delete
  "DELETE /api/alpha/processes/:id — stop and deregister a process."
  [_config process-id]
  (let [result (cyder/stop! process-id)]
    (if (:ok result)
      (json-response 200 {:ok true :id process-id :stopped true})
      (json-response 404 result))))

(defn- handle-process-step
  "POST /api/alpha/processes/:id/step — single-step a REPL-like process."
  [_config process-id]
  (let [result (cyder/step! process-id)]
    (if (:ok result)
      (json-response 200 result)
      (json-response (if (re-find #"not registered" (str (:error result))) 404 400)
                     result))))

;; =============================================================================
;; Mission-control endpoints
;; =============================================================================

(defn- compute-portfolio-diff
  "Compute diff between two portfolio snapshots (newest first).
   Returns {:added [...] :removed [...] :changed [...] :summary {...}}."
  [new-snapshot old-snapshot]
  (let [new-missions (:portfolio/missions (:evidence/body new-snapshot))
        old-missions (:portfolio/missions (:evidence/body old-snapshot))
        new-by-id (into {} (map (juxt :mission/id identity)) new-missions)
        old-by-id (into {} (map (juxt :mission/id identity)) old-missions)
        new-ids (set (keys new-by-id))
        old-ids (set (keys old-by-id))
        added (vec (for [id (sort (cset/difference new-ids old-ids))]
                     (get new-by-id id)))
        removed (vec (for [id (sort (cset/difference old-ids new-ids))]
                       (get old-by-id id)))
        changed (vec (for [id (sort (cset/intersection new-ids old-ids))
                           :let [new-status (:mission/status (get new-by-id id))
                                 old-status (:mission/status (get old-by-id id))]
                           :when (not= new-status old-status)]
                       {:mission/id id
                        :old-status old-status
                        :new-status new-status}))
        new-summary (:portfolio/summary (:evidence/body new-snapshot))
        old-summary (:portfolio/summary (:evidence/body old-snapshot))
        new-coverage (:portfolio/coverage (:evidence/body new-snapshot))
        old-coverage (:portfolio/coverage (:evidence/body old-snapshot))]
    {:added added
     :removed removed
     :changed changed
     :new-count (count new-missions)
     :old-count (count old-missions)
     :new-summary new-summary
     :old-summary old-summary
     :new-coverage new-coverage
     :old-coverage old-coverage}))

(defn- handle-mission-control
  "POST /api/alpha/mission-control — multiplexed mission-control RPC.
   Actions: review, status, sessions, step, start, stop, diff.
   Wraps futon3c.mission-control.service functions."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [action (or (:action payload) (get payload "action"))
            evidence-store (evidence-store-for-config config)]
        (case (str action)
          "review"
          (let [author (or (:author payload) (get payload "author"))
                session-id (or (:session-id payload) (get payload "session-id"))
                close? (boolean (or (:close payload) (get payload "close")))
                result (mcs/run-review!
                        {:session-id session-id
                         :author author
                         :close? close?})]
            ;; Emit portfolio snapshot on successful review
            (when (and (:ok result) evidence-store)
              (let [lr (:last-result result)
                    review-data (if (map? lr) (:result lr) {})]
                (when (map? review-data)
                  (emit-review-snapshot! evidence-store author review-data))))
            (json-response 200 result))

          "diff"
          (if-not evidence-store
            (json-response 500 {:ok false :err "no-evidence-store"
                                :message "Evidence store not configured"})
            (let [snapshots (estore/query* evidence-store
                                          {:query/subject {:ref/type :portfolio
                                                           :ref/id "global"}
                                           :query/type :coordination
                                           :query/limit 100})
                  ;; Filter to portfolio-snapshot tagged entries
                  snapshots (->> snapshots
                                 (filter (fn [e]
                                           (let [tags (set (:evidence/tags e))]
                                             (and (contains? tags :review)
                                                  (contains? tags :portfolio-snapshot)))))
                                 (take 2)
                                 vec)]
              (if (< (count snapshots) 2)
                (json-response 200 {:ok true
                                    :diff nil
                                    :message "Not enough review history — run !mc review at least twice"})
                (let [diff (compute-portfolio-diff (first snapshots) (second snapshots))]
                  (json-response 200 {:ok true :diff diff})))))

          "status"
          (json-response 200 (mcs/status))

          "sessions"
          (json-response 200 {:ok true :sessions (mcs/list-sessions)})

          "step"
          (let [session-id (or (:session-id payload) (get payload "session-id"))
                tool (parse-keyword (or (:tool payload) (get payload "tool")))
                args (or (:args payload) (get payload "args") [])]
            (if (or (nil? session-id) (nil? tool))
              (json-response 400 {:ok false :err "missing-params"
                                  :message "step requires session-id and tool"})
              (json-response 200 (mcs/step! session-id tool (vec args)))))

          "start"
          (let [session-id (or (:session-id payload) (get payload "session-id"))
                author (or (:author payload) (get payload "author"))]
            (json-response 200 (mcs/start-session!
                                (cond-> {}
                                  session-id (assoc :session-id session-id)
                                  author (assoc :author author)))))

          "stop"
          (let [session-id (or (:session-id payload) (get payload "session-id"))
                reason (or (:reason payload) (get payload "reason") "stopped via API")]
            (if (nil? session-id)
              (json-response 400 {:ok false :err "missing-session-id"
                                  :message "stop requires session-id"})
              (json-response 200 (mcs/stop-session! session-id reason))))

          ;; default
          (json-response 400 {:ok false :err "unknown-action"
                              :message (str "Unknown action: " action
                                            ". Valid: review, status, sessions, step, start, stop, diff")}))))))

(defn- load-mission-wiring-edn
  "Load a per-mission wiring diagram from holes/missions/.
   Convention: M-foo → foo-wiring.edn or M-foo-wiring.edn"
  [mission-id]
  (let [cwd (System/getProperty "user.dir")
        ;; Try {name}-wiring.edn (strip M- prefix)
        short-name (str/replace (str mission-id) #"^M-" "")
        candidates [(io/file cwd "holes" "missions" (str short-name "-wiring.edn"))
                    (io/file cwd "holes" "missions" (str "M-" short-name "-wiring.edn"))
                    (io/file cwd "holes" "missions" (str mission-id "-wiring.edn"))]]
    (some (fn [^java.io.File f]
            (when (.exists f)
              (try (edn/read-string (slurp f))
                   (catch Exception _ nil))))
          candidates)))

(defn- handle-missions
  "GET /api/alpha/missions — cross-repo mission inventory with per-mission
  turn-count telemetry. Pass include-turn-counts=false when the caller needs
  only the strategic inventory; telemetry is ancillary and can be expensive."
  [request config]
  (let [include-turn-counts? (not= "false"
                                   (get (parse-query-params request)
                                        "include-turn-counts"))
        inventory (mcb/build-inventory)
        turn-counts (when include-turn-counts?
                      (mcb/mission-turn-count-telemetry
                       (evidence-store-for-config config)))
        missions (if turn-counts
                   (mcb/attach-turn-counts inventory turn-counts)
                   inventory)]
    (json-response 200 {:ok true
                        :missions missions
                        :count (count missions)
                        :turn-counts-included? include-turn-counts?
                        :turn-counts turn-counts})))

(defn- handle-meta-preview
  "GET /api/alpha/wm/meta-preview: no task-selection policy is installed."
  []
  (json-response 200 {:absent :no-task-selection-policy}))

(defn- handle-mission-wants
  "GET /api/alpha/wm/mission-wants?id=<mission>&path=<absolute mission doc>
  — the wants the WM would compute selecting that mission, read-only, with
  nothing observed (futon2.aif.mission-wants-view; Joe, 2026-10-25)."
  [request]
  (let [{:strs [id path]} (parse-query-params request)
        code-root "/home/joe/code/"
        rel (when (and (string? path) (str/starts-with? path code-root))
              (subs path (count code-root)))
        [repo doc] (when rel (str/split rel #"/" 2))]
    (if (or (str/blank? id) (str/blank? repo) (str/blank? doc))
      (json-response 400 {:ok false :error :mission-wants-needs-id-and-path
                          :hint "path must be absolute under /home/joe/code/"})
      (try
        (let [view ((requiring-resolve 'futon2.aif.mission-wants-view/mission-wants-view)
                    id {:repo repo :path doc})]
          (json-response 200 {:ok true :view view}))
        (catch Throwable t
          (json-response 503 {:ok false :error :mission-wants-failed
                              :message (ex-message t)}))))))

(defn- handle-meta-latest
  "GET /api/alpha/wm/meta-latest — the newest outer-task-selection receipt a
  real click retained on disk, served without recomputation (Joe, approved
  2026-10-25; the Emacs META browser must not block on a recompute that took
  84 s).  See futon3c.wm.meta-latest."
  []
  (try
    (let [[status body] ((requiring-resolve 'futon3c.wm.meta-latest/response))]
      (json-response status body))
    (catch Throwable t
      (json-response 503 {:ok false :error :meta-latest-failed
                          :message (ex-message t)}))))

(defn- handle-mission-detail
  "GET /api/alpha/missions/:id — single mission info + wiring diagram."
  [_config mission-id]
  (let [missions (mcb/build-inventory)
        mission (first (filter #(= mission-id (:mission/id %)) missions))
        wiring (load-mission-wiring-edn mission-id)]
    (if mission
      (json-response 200 {:ok true
                          :mission mission
                          :wiring wiring})
      (json-response 404 {:ok false
                          :err "mission-not-found"
                          :message (str "No mission found: " mission-id)}))))

(defn- handle-mission-wiring
  "GET /api/alpha/missions/:id/wiring — per-mission wiring diagram."
  [_config mission-id]
  (let [wiring (load-mission-wiring-edn mission-id)]
    (if wiring
      (json-response 200 {:ok true :wiring wiring})
      (json-response 404 {:ok false
                          :err "not-found"
                          :message (str "No wiring diagram for mission " mission-id)}))))

;; =============================================================================
;; Todo endpoints — lightweight task management via evidence entries
;; =============================================================================

(defn- handle-todo
  "POST /api/alpha/todo — lightweight todo management.
   Actions: add, list, done.
   Todos are stored as evidence entries with tags [:todo :pending]."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :err "invalid-json"
                          :message "Request body must be a JSON object"})
      (let [action (or (:action payload) (get payload "action"))
            evidence-store (evidence-store-for-config config)]
        (case (str action)
          "add"
          (let [text (or (:text payload) (get payload "text"))
                author (or (:author payload) (get payload "author") "anonymous")
                todo-id (str "todo-" (java.util.UUID/randomUUID))
                entry {:subject {:ref/type :task :ref/id todo-id}
                       :type :coordination
                       :claim-type :goal
                       :author author
                       :body {:text text}
                       :tags [:todo :pending]}
                result (boundary/append! evidence-store entry)]
            (if (and (map? result) (:evidence/id result))
              (json-response 201 {:ok true
                                  :id todo-id
                                  :evidence-id (:evidence/id result)
                                  :text text})
              (if (:ok result)
                (json-response 201 {:ok true
                                    :id todo-id
                                    :evidence-id (get-in result [:entry :evidence/id])
                                    :text text})
                (json-response 400 {:ok false :err "append-failed"
                                    :error result}))))

          "list"
          (let [author (or (:author payload) (get payload "author"))
                all-goals (estore/query* evidence-store {:query/claim-type :goal})
                pending (->> all-goals
                             (filter (fn [e]
                                       (let [tags (set (:evidence/tags e))]
                                         (and (contains? tags :todo)
                                              (contains? tags :pending)))))
                             (filter (fn [e]
                                       (or (nil? author)
                                           (= author (:evidence/author e))))))
                done-ids (->> (estore/query* evidence-store {:query/claim-type :conclusion})
                              (filter (fn [e]
                                        (let [tags (set (:evidence/tags e))]
                                          (and (contains? tags :todo)
                                               (contains? tags :done)))))
                              (map (fn [e] (get-in e [:evidence/subject :ref/id])))
                              set)
                todos (->> pending
                           (remove (fn [e] (done-ids (get-in e [:evidence/subject :ref/id]))))
                           (map (fn [e]
                                  {:id (get-in e [:evidence/subject :ref/id])
                                   :text (get-in e [:evidence/body :text])
                                   :author (:evidence/author e)
                                   :at (:evidence/at e)}))
                           (sort-by :at)
                           vec)]
            (json-response 200 {:ok true :todos todos :count (count todos)}))

          "done"
          (let [todo-id (or (:id payload) (get payload "id"))
                author (or (:author payload) (get payload "author") "anonymous")]
            (if (or (nil? todo-id) (str/blank? (str todo-id)))
              (json-response 400 {:ok false :err "missing-id"
                                  :message "done requires id"})
              (let [entry {:subject {:ref/type :task :ref/id (str todo-id)}
                           :type :coordination
                           :claim-type :conclusion
                           :author author
                           :body {:completed true}
                           :tags [:todo :done]}
                    result (boundary/append! evidence-store entry)]
                (if (or (:ok result) (:evidence/id result))
                  (json-response 200 {:ok true :id (str todo-id)})
                  (json-response 400 {:ok false :err "append-failed"
                                      :error result})))))

          ;; default
          (json-response 400 {:ok false :err "unknown-action"
                              :message (str "Unknown action: " action ". Valid: add, list, done")}))))))

;; =============================================================================
;; Reflection endpoints — Clojure runtime introspection
;; =============================================================================

(defn- handle-reflect-namespaces
  "GET /api/alpha/reflect/namespaces — list loaded namespaces."
  [request]
  (let [pattern (get-in request [:query-params "pattern"])
        result (if pattern
                 (reflection/list-namespaces pattern)
                 (reflection/list-namespaces))]
    (json-response 200 {:ok true :namespaces result :count (count result)})))

(defn- handle-reflect-ns
  "GET /api/alpha/reflect/ns/:ns — public vars in a namespace."
  [ns-str]
  (let [ns-sym (symbol ns-str)
        result (reflection/reflect-ns ns-sym)]
    (if (:error result)
      (json-response 404 {:ok false :error (:error result)})
      (json-response 200 {:ok true :vars result :count (count result)}))))

(defn- handle-reflect-ns-full
  "GET /api/alpha/reflect/ns/:ns/full — all vars (public + private)."
  [ns-str]
  (let [ns-sym (symbol ns-str)
        result (reflection/reflect-ns-full ns-sym)]
    (if (:error result)
      (json-response 404 {:ok false :error (:error result)})
      (json-response 200 {:ok true :vars result :count (count result)}))))

(defn- handle-reflect-var
  "GET /api/alpha/reflect/var/:ns/:var — full metadata for one var."
  [ns-str var-str]
  (let [ns-sym (symbol ns-str)
        var-sym (symbol var-str)
        result (reflection/reflect-var ns-sym var-sym)]
    (if (:error result)
      (json-response 404 {:ok false :error (:error result)})
      (json-response 200 {:ok true :envelope result}))))

(defn- handle-reflect-deps
  "GET /api/alpha/reflect/deps/:ns — namespace dependency graph."
  [ns-str]
  (let [ns-sym (symbol ns-str)
        result (reflection/reflect-deps ns-sym)]
    (if (:error result)
      (json-response 404 {:ok false :error (:error result)})
      (json-response 200 {:ok true :deps result}))))

(defn- handle-reflect-java-class
  "GET /api/alpha/reflect/java/:class — reflect on a Java class."
  [class-name]
  (let [result (reflection/reflect-java-class class-name)]
    (if (:error result)
      (json-response 404 {:ok false :error (:error result)})
      (json-response 200 {:ok true :class result}))))

;; =============================================================================
;; Enrichment endpoint
;; =============================================================================

(defn- handle-enrich-file
  "GET /api/alpha/enrich/file?path=... — composite enrichment for a source file.
   Queries futon1a hyperedge store for all enrichment layers and returns
   missions, patterns, evidence counts, tensions, and deps per symbol."
  [request _config]
  (let [params (parse-query-params request)
        path (or (get params "path") (get params :path))]
    (if (or (nil? path) (str/blank? (str path)))
      (json-response 400 {:ok false :error "missing-path"
                           :message "path query parameter is required"})
      (let [futon1a-url (or (System/getenv "FUTON_SUBSTRATE_URL")
                            (System/getenv "FUTON1A_URL") "http://localhost:7071")
            result (enrich/enrich-file (str path) {:futon1a-url futon1a-url})]
        (json-response 200 (assoc result :ok true))))))

;; =============================================================================
;; Mission control data endpoints
;; =============================================================================

(defn- handle-mc-backfill
  "POST /api/alpha/mc/backfill — backfill per-mission evidence entries.
   Creates one evidence entry per scanned mission, tagged [:mission :backfill :snapshot].
   Idempotent: skips entries whose IDs already exist."
  [config]
  (let [evidence-store (evidence-store-for-config config)]
    (if-not evidence-store
      (json-response 500 {:ok false :error "no-evidence-store"
                          :message "Evidence store not configured"})
      (try
        (let [entries (mcb/backfill-inventory)
              results (mapv (fn [entry]
                              (let [result (boundary/append! evidence-store entry)]
                                {:id (:evidence/id entry)
                                 :ok (boolean (:ok result))
                                 :skipped (= :duplicate-id (:error/code result))}))
                            entries)
              created (count (filter :ok results))
              skipped (count (filter :skipped results))]
          (json-response 200
            {:ok true
             :count (count entries)
             :created created
             :skipped skipped
             :sample (vec (take 3 entries))}))
        (catch Exception e
          (json-response 500 {:ok false :error "backfill-failed"
                              :message (.getMessage e)}))))))

(defn- handle-mc-sync-mission
  "POST /api/alpha/mc/sync-mission — push-sync a single mission markdown file
   into the evidence store as a versioned snapshot. Request body:
   {\"path\":\"/abs/path/to/M-foo.md\", \"repo\":\"futon6\"} where repo is optional."
  [request config]
  (let [body (read-body request)
        payload (try
                  (some-> body (json/parse-string true))
                  (catch Exception _
                    ::bad-json))
        path (or (:path payload) (get payload "path"))
        repo (or (:repo payload) (get payload "repo"))
        repo-kw (cond
                  (keyword? repo) repo
                  (string? repo) (keyword repo)
                  :else nil)
        evidence-store (evidence-store-for-config config)]
    (cond
      (= ::bad-json payload)
      (json-response 400 {:ok false
                          :error "bad-json"
                          :message "Expected JSON body with a mission path"})

      (or (nil? path) (str/blank? (str path)))
      (json-response 400 {:ok false
                          :error "missing-path"
                          :message "path is required"})

      :else
      (try
        (if-let [mission (mcb/parse-mission-path mcb/default-repo-roots path repo-kw)]
          (let [entry (mcb/mission->sync-evidence mission)
                append-result (when evidence-store
                                (boundary/append! evidence-store entry))
                duplicate? (= :duplicate-id (:error/code append-result))]
            (json-response 200
                           {:ok true
                            :mission mission
                            :evidence/id (:evidence/id entry)
                            :created (boolean (and append-result (:ok append-result)))
                            :skipped duplicate?
                            :stored? (boolean evidence-store)}))
          (json-response 404 {:ok false
                              :error "mission-not-found"
                              :message (str "No mission markdown found at path: " path)}))
        (catch Exception e
          (json-response 500 {:ok false
                              :error "mission-sync-failed"
                              :message (.getMessage e)}))))))

(defn- handle-mc-tensions
  "GET /api/alpha/mc/tensions — export structured tension data.
   Returns typed tension entries pre-shaped for hyperedge creation."
  [_config]
  (try
    (let [result (mcb/build-tension-export)]
      (json-response 200 {:ok true
                          :tensions (:tensions result)
                          :detected-at (:detected-at result)
                          :summary (:summary result)}))
    (catch Exception e
      (json-response 500 {:ok false :error "tension-export-failed"
                          :message (.getMessage e)}))))

(defn- handle-mc-devmaps
  "GET /api/alpha/mc/devmaps — export devmap structural summaries.
   Returns all devmap prototypes with component/edge/port counts."
  [_config]
  (try
    (let [devmaps (mcb/read-all-devmaps
                   (get mcb/default-repo-roots :futon5)
                   mcb/default-repo-roots)]
      (json-response 200 {:ok true
                          :devmaps devmaps
                          :count (count devmaps)}))
    (catch Exception e
      (json-response 500 {:ok false :error "devmap-export-failed"
                          :message (.getMessage e)}))))

(defn- handle-mc-trace
  "GET /api/alpha/mc/trace — trace all tensions through the gate chain.
   Returns per-tension paths with gate results and aggregate stats.
   Optional ?devmap=X to filter to a single devmap."
  [request _config]
  (try
    (let [params (parse-query-params request)
          dm-filter (get params "devmap")
          result (mcb/trace-all-tensions)
          paths (if dm-filter
                  (filterv (fn [p]
                             (let [dm (get-in p [:tension :tension/devmap])]
                               (= dm-filter (when dm (name dm)))))
                           (:paths result))
                  (:paths result))]
      (json-response 200 {:ok true
                          :paths paths
                          :summary (if dm-filter
                                     {:total (count paths)
                                      :filter dm-filter}
                                     (:summary result))
                          :detected-at (:detected-at result)}))
    (catch Exception e
      (json-response 500 {:ok false :error "trace-failed"
                          :message (.getMessage e)}))))

;; =============================================================================
;; Portfolio inference handlers
;; =============================================================================

(defn- handle-portfolio-step
  "POST /api/alpha/portfolio/step — run one AIF step, return recommendation."
  [request config]
  (let [evidence-store (evidence-store-for-config config)
        payload (or (parse-json-map (read-body request)) {})
        opts (cond-> {}
               (contains? payload :emit-evidence)
               (assoc :emit-evidence? (boolean (:emit-evidence payload)))
               (:agenda-id payload)
               (assoc :agenda-id (:agenda-id payload))
               (:claim payload)
               (assoc :claim (:claim payload))
               (:observation-source payload)
               (assoc :observation-source (:observation-source payload)))]
    (try
      (let [result (portfolio/portfolio-step! evidence-store opts)]
        (json-response 200
          {:ok true
           :recommendation (portfolio/format-recommendation result)
           :action (some-> (:action result) name)
           :run-id (get-in result [:run :run-id])
           :agenda-id (get-in result [:run :agenda-id])
           :observation-source (get-in result [:run :observation-source])
           :step-count {:before (get-in result [:run :step-before])
                        :after (get-in result [:run :step-after])}
           :diagnostics (:diagnostics result)
           :abstain (get-in result [:policy :abstain?])
           :evidence (:evidence result)
           :structure (:structure result)}))
      (catch Exception e
        (json-response 500 {:ok false :error "portfolio-step-failed"
                            :message (.getMessage e)})))))

(defn- handle-portfolio-heartbeat
  "POST /api/alpha/portfolio/heartbeat — run heartbeat with bid/clear data."
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:ok false :error "invalid-json"
                          :message "Request body must be a JSON object with heartbeat data"})
      (let [evidence-store (evidence-store-for-config config)
            ;; Parse heartbeat-data from payload, keywordizing effort/outcome/mode
            heartbeat-data
            (cond-> {}
              (:bids payload)
              (assoc :bids (mapv (fn [b]
                                  (cond-> {:action (keyword (:action b))
                                           :mission (:mission b)
                                           :effort (keyword (:effort b))}))
                                (:bids payload)))
              (:clears payload)
              (assoc :clears (mapv (fn [c]
                                    (cond-> {:action (keyword (:action c))
                                             :mission (:mission c)
                                             :effort (keyword (:effort c))
                                             :outcome (keyword (:outcome c))}))
                                  (:clears payload)))
              (:mode-prediction payload)
              (assoc :mode-prediction (keyword (:mode-prediction payload)))
              (:mode-observed payload)
              (assoc :mode-observed (keyword (:mode-observed payload))))
            opts {}]
        (try
          (let [result (portfolio/portfolio-heartbeat! evidence-store heartbeat-data opts)]
            (json-response 200
              {:ok true
               :recommendation (portfolio/format-recommendation result)
               :action (some-> (:action result) name)
               :diagnostics (:diagnostics result)
               :heartbeat (:heartbeat result)}))
          (catch Exception e
            (json-response 500 {:ok false :error "portfolio-heartbeat-failed"
                                :message (.getMessage e)})))))))

(defn- handle-portfolio-state
  "GET /api/alpha/portfolio/state — return current belief state."
  [_config]
  (let [state @portfolio/!state
        mu (:mu state)
        prec (:prec state)]
    (json-response 200
      {:ok true
       :state {:mu mu
               :prec prec
               :mode (:mode mu)
               :urgency (:urgency mu)
               :tau (:tau prec)
               :step-count (:step-count state)
               :pending (:pending state)}})))

;; =============================================================================
;; Invariant Runner
;; =============================================================================

(defn- try-resolve-domain
  "Attempt to resolve a domain's build-db and query-violations fns.
   Returns a domain spec or nil if the namespace can't be loaded."
  [domain-id ns-sym]
  (try
    (require ns-sym)
    (let [build-db (resolve (symbol (str ns-sym) "build-db"))
          qv (resolve (symbol (str ns-sym) "query-violations"))]
      (when (and build-db qv)
        {:domain-id domain-id
         :build-db @build-db
         :query-violations @qv}))
    (catch Exception _ nil)))

(def ^:private invariant-domain-registry
  "All known invariant domains with their logic namespaces."
  [[:agency   'futon3c.agency.logic]
   [:tickle   'futon3c.agents.tickle-logic]
   [:proof    'futon3c.peripheral.proof-logic]
   [:mission  'futon3c.peripheral.mission-logic]
   [:codex    'futon3c.agents.codex-code-logic]
   [:portfolio 'futon3c.portfolio.logic]])

(defn- handle-invariants
  "GET /api/alpha/invariants — run invariant checks across all domains.
   Returns domain reports, violation summary, and obligation counts.

   Each domain's build-db is called with nil input. Domains whose
   build-db requires live state will produce empty results (no false
   positives). This endpoint reports what is structurally checkable
   from the HTTP context."
  [_request _config]
  (try
    (require 'futon3c.logic.invariant-runner)
    (let [run-aggregate (resolve 'futon3c.logic.invariant-runner/run-aggregate)
          domains (vec (keep (fn [[did ns-sym]]
                               (try-resolve-domain did ns-sym))
                             invariant-domain-registry))
          load-profile {}
          aggregate (@run-aggregate load-profile domains)
          {:keys [reports summary]} aggregate]
      (json-response 200
        {:ok true
         :domains (mapv (fn [{:keys [domain-id state has-violations? violations]}]
                          {:domain domain-id
                           :state state
                           :has-violations has-violations?
                           :violation-categories (when has-violations?
                                                   (into {}
                                                         (for [[k v] violations
                                                               :when (seq v)]
                                                           [k (count v)])))})
                        reports)
         :summary summary
         :registry-size (count invariant-domain-registry)
         :resolved-size (count domains)}))
    (catch Exception e
      (json-response 500 {:ok false :error "invariant-check-failed"
                          :message (.getMessage e)}))))

;; =============================================================================
;; Cascade Live R1 (M-cascade-live-causal E2)
;; =============================================================================

(defn- handle-cascade-live-r1
  "GET /api/alpha/cascade-live/r1 — R1's belief over the three axes for every
  seed benefit, computed from the record log. Typed :no-A-table when A.edn is
  missing (never a default table)."
  [_request _config]
  (try
    (let [result (live-r1/answers-json (live-r1/cached-answers))]
      (json-response (if (= :ok (:status result)) 200 503)
                     (assoc result :ok (= :ok (:status result)))))
    (catch Exception e
      (json-response 500 {:ok false :error "cascade-live-r1-failed"
                          :message (.getMessage e)}))))

(defn- handle-missions-reach-benefits
  "GET /api/alpha/cascade-live/invariants/missions-reach-benefits — the
  serving JVM's certificate. Presentation layers consume this record and do
  not repeat its reachability rule."
  [_request _config]
  (try
    (let [produce (requiring-resolve
                   'futon3c.cascade.mission-benefit-invariant/cached-produce)
          certificate (produce)
          ok? (not= :refused (:invariant/status certificate))]
      (json-response (if ok? 200 503) certificate))
    (catch Exception e
      (json-response 503 {:certificate/type :futon/invariant
                          :invariant/id :missions-reach-benefits
                          :invariant/status :refused
                          :invariant/reason :producer-failed
                          :message (.getMessage e)}))))

(defn- handle-cascade-live-record
  "GET /api/alpha/cascade-live/record/:id — one record and the benefits it
  bears on, with how R1 reads it for each (E3 traversal). 404 typed for an
  unknown id."
  [_request _config record-id]
  (try
    (let [v (live-r1/record-view record-id)]
      (if (= :ok (:status v))
        (json-response 200 (assoc v :ok true))
        (json-response 404 (assoc v :ok false :error :unknown-record))))
    (catch Exception e
      (json-response 500 {:ok false :error "cascade-live-record-failed"
                          :message (.getMessage e)}))))

(defn- handle-cascade-live-r1-benefit
  "GET /api/alpha/cascade-live/r1/:benefit — one benefit's answer; 404 typed
  for an unknown benefit id."
  [_request _config benefit-id]
  (try
    (let [result (live-r1/answers-json (live-r1/cached-answers))]
      (if (= :ok (:status result))
        (if-let [answer (get (:benefits result) benefit-id)]
          (json-response 200 (assoc answer :ok true :log-hash (:log-hash result)))
          (json-response 404 {:ok false :error :unknown-benefit
                              :benefit benefit-id}))
        (json-response 503 (assoc result :ok false))))
    (catch Exception e
      (json-response 500 {:ok false :error "cascade-live-r1-failed"
                          :message (.getMessage e)}))))

;; =============================================================================
;; Concept Graph (meme store)
;; =============================================================================

(defn- meme-datasource
  "Get the meme store datasource, or nil if meme.db doesn't exist."
  []
  (let [path (meme-schema/db-path)]
    (when (.exists (io/file path))
      (meme-schema/datasource path))))

(defn- handle-concepts
  "GET /api/alpha/concepts?q=... — query concept graph from meme store.
   Returns entities matching the query with their arrows."
  [request]
  (let [params (:query-string request)
        q (some-> params
                  (str/split #"&")
                  (->> (some (fn [p]
                               (when (str/starts-with? p "q=")
                                 (enc/decode-uri-component (subs p 2)))))))]
    (if-not q
      (json-response 400 {:ok false :error "Missing ?q= parameter"})
      (if-let [ds (meme-datasource)]
        (let [entity (meme-core/find-entity-by-name ds q)
              entities (if entity
                         [entity]
                         ;; Fuzzy: search by LIKE
                         (let [like-pat (str "%" q "%")]
                           (try
                             (meme-jdbc/execute! ds
                               ["SELECT * FROM entities WHERE name LIKE ? LIMIT 20" like-pat]
                               {:builder-fn meme-rs/as-unqualified-maps})
                             (catch Exception _ []))))
              result (mapv (fn [ent]
                             {:entity (select-keys ent [:id :name :kind :description])
                              :arrows (mapv (fn [a] (select-keys a [:id :source_id :target_id :mode :rationale :confidence]))
                                            (meme-arrow/arrows-from ds (:id ent)))
                              :bridges []})
                           entities)]
          (json-response 200 {:ok true :query q :count (count result) :results result}))
        (json-response 503 {:ok false :error "meme.db not available"})))))

(defn- handle-concepts-health
  "GET /api/alpha/concepts/health — meme store health check."
  []
  (if-let [ds (meme-datasource)]
    (let [entity-count (-> (meme-jdbc/execute-one! ds ["SELECT count(*) as cnt FROM entities"]
                             {:builder-fn meme-rs/as-unqualified-maps})
                           :cnt)
          arrow-count (-> (meme-jdbc/execute-one! ds ["SELECT count(*) as cnt FROM arrows"]
                            {:builder-fn meme-rs/as-unqualified-maps})
                          :cnt)]
      (json-response 200 {:ok true
                           :entities entity-count
                           :arrows arrow-count
                           :db-path (meme-schema/db-path)}))
    (json-response 503 {:ok false :error "meme.db not available"})))

;; =============================================================================
;; War Machine — strategic synthesis visualiser backing API
;; =============================================================================
;;
;; The canonical war-machine scan lives in futon2 (futon2.report.war-machine).
;; Exposing it here lets the CLJS web viewer at futon2/web/war-machine share the
;; existing futon3c JVM instead of spinning up a second HTTP server.
;;
;; futon2.report.war-machine returns values with namespaced keys (e.g.
;; :mission/id). Cheshire's default keyword encoder drops the namespace
;; ((name :mission/id) → "id"), which would collide with :id on siblings.
;; stringify-wm-keys preserves namespaces on the wire by emitting "ns/name"
;; for namespaced keywords (the CLJS client re-keywordises via cljs-http's
;; :keywordize-keys default, and (keyword "mission/id") → :mission/id).

(defn stringify-wm-response
  [x]
  (cond
    (map? x)    (into {}
                      (map (fn [[k v]]
                             [(cond
                                (keyword? k) (if (namespace k)
                                               (str (namespace k) "/" (name k))
                                               (name k))
                                :else (str k))
                              (stringify-wm-response v)])
                           x))
    (vector? x) (mapv stringify-wm-response x)
    (seq? x)    (mapv stringify-wm-response x)
    (set? x)    (mapv stringify-wm-response x)
    (keyword? x) (if (namespace x)
                   (str (namespace x) "/" (name x))
                   (name x))
    :else x))

(def stringify-wm-keys stringify-wm-response)

(defn handle-pattern-performance
  "Return the authoritative aggregate of immutable 猴 pattern-use rulings."
  [_request]
  (try
    (json-response
     200 (assoc (pattern-performance/read-performance
                 (:graph-store (pattern-feedback/default-config))
                 (xiang-store/store))
                :ok true))
    (catch Throwable t
      (json-response 503 {:ok false :reason :pattern-performance-unavailable
                          :detail (.getMessage t)}))))

(defn handle-pattern-rejection-cases
  "Return rejected retrieval cases with their original candidate traces."
  [_request]
  (try
    (json-response 200
                   (assoc (pattern-rejection-cases/projection (xiang-store/store))
                          :ok true))
    (catch Throwable t
      (json-response 503 {:ok false :reason :pattern-rejection-cases-unavailable
                          :detail (.getMessage t)}))))

(def ^:private pilot-inhabitations-edn-path
  "/home/joe/code/futon5a/data/pilot-inhabitations.edn")

#_{:clj-kondo/ignore [:unused-private-var]}
(defn- pattern-id->collection-name
  "Pattern-ids in the evidence store are keywords like :iiching/exotype-000.
   The collection name is the keyword's namespace (\"iiching\").  Falls back
   gracefully if pattern-id is a string of the form \"col/name\" or anything
   else (returns nil and the entry is skipped)."
  [pattern-id]
  (cond
    (keyword? pattern-id) (namespace pattern-id)
    (string? pattern-id)
    (let [idx (.indexOf ^String pattern-id "/")]
      (when (pos? idx) (subs pattern-id 0 idx)))
    :else nil))

(defn derive-pattern-activations
  "Walk the live evidence store for `context-retrieval`-tagged entries —
   each represents one A→B turn whose futon3a retrieval surfaced N patterns.
   Each result `.id` in the body is a `collection-name/pattern-name` string;
   count one activation per result per turn, group by collection.

   Returns `{collection-name <activation-count>}`.  Limited to the recent
   window if :days is provided (uses :evidence/at timestamps).  Quiet on
   errors so a malformed evidence store never breaks the war-machine
   endpoint.  Resolves the live store via (mcs/!config :evidence-store) with
   fallback to estore/!store, mirroring handle-aif-stack-live's pattern.

   NOTE: this is the pattern-SURFACED-by-retrieval signal, not a curated
   PSR-application signal.  Per Joe's emacs-repl 2026-05-25 clarification:
   'activation through the tagging that goes on per A→B turn in each turn
   submitted to the evidence landscape.'  Future cycles may layer a more
   discriminating signal (PSR-confirmed-activation vs raw-retrieval) on
   top; v0 surfaces the retrieval count."
  [{:keys [days]}]
  (try
    (let [since-ms (when (and (int? days) (pos? days))
                     (- (System/currentTimeMillis) (* days 24 60 60 1000)))
          live-store (or (:evidence-store @mcs/!config) estore/!store)
          ;; Push the window into the query. Without :query/since this walked
          ;; the ENTIRE context-retrieval history through the backend's
          ;; page-until-exhaustion cursor loop on every 300s WM snapshot —
          ;; 20-60s of store CPU per page, growing with every agent turn —
          ;; and only then filtered to the window in memory. That walk was
          ;; the standing :7073 saturation behind the cohort-44/45 preflight
          ;; and selection timeouts (diagnosed 2026-07-26 via the
          ;; futon1b-request journal). The client-side recent? filter stays
          ;; as a belt over the server-side window.
          entries (estore/query*
                   live-store
                   (cond-> {:query/tags [:context-retrieval]}
                     since-ms
                     (assoc :query/since
                            (str (java.time.Instant/ofEpochMilli since-ms)))))
          recent? (fn [e]
                    (or (nil? since-ms)
                        (when-let [at (:evidence/at e)]
                          (try
                            (let [t (cond
                                      (number? at) (long at)
                                      (string? at) (.toEpochMilli (java.time.Instant/parse at))
                                      :else 0)]
                              (>= t since-ms))
                            (catch Throwable _ true)))))
          ;; :evidence/body has STRING keys (it was deserialised from
          ;; JSON-shaped input that retained literal keys); guard for both
          ;; shapes so the function is robust across body-source conventions.
          results-of (fn [e]
                       (or (get-in e [:evidence/body :results])
                           (get-in e [:evidence/body "results"])))
          collection-of (fn [r]
                          (let [id (or (:id r) (get r "id"))]
                            (cond
                              (keyword? id) (namespace id)
                              (string? id)
                              (let [i (.indexOf ^String id "/")]
                                (when (pos? i) (subs id 0 i)))
                              :else nil)))]
      (->> entries
           (filter recent?)
           (mapcat results-of)
           (keep collection-of)
           frequencies))
    (catch Throwable t
      ;; Stay quiet toward the endpoint (a malformed store must not break
      ;; the WM snapshot) but never SILENTLY quiet: an expensive-read-busy
      ;; rejection here used to render as honest-looking zero activation
      ;; counts (observed 2026-07-26). The tag is greppable in the JVM log.
      (println (str "[wm-activations-degraded] " (.getName (class t)) ": "
                    (.getMessage t)))
      {})))

(defn enrich-patterns-with-activations
  "Given the WM `data` map and a days window, attach an :activations-Nd count
   to each collection in :patterns.collections, plus :activations-window-days
   for the UI to know which window the count covers."
  [data days]
  (if (and (map? data) (map? (:patterns data)))
    (let [activations (derive-pattern-activations {:days days})
          window-key (keyword (str "activations-" days "d"))]
      (update-in data [:patterns :collections]
                 (fn [cols]
                   (mapv (fn [c]
                           (let [collection-key (or (some-> (:id c) name)
                                                    (when (string? (:id c)) (:id c))
                                                    (:name c))
                                 n (long (or (get activations collection-key) 0))]
                             (assoc c
                                    window-key n
                                    :activations-window-days days)))
                         cols))))
    data))

(def ^:private vsatarcs-aif-path
  "/home/joe/code/futon4/docs/vsatarcs-alignment-completeness.aif.edn")

(defn- vsatarcs-processed-event-ids
  "Read VSATARCS bilateral-evidence file and return the set of
   :writer-event-id strings present.  Used to mark Inhabitation Log
   events with their VSATARCS-processed status (Joe's emacs-repl
   request, 2026-05-25: '[E-pilot-vsatarcs-feed] could in principle
   go into the Inhabitation Log so we would know which items had been
   processed for VSATARCS').

   Errors absorbed (returns empty set) so a malformed VSATARCS file
   never breaks the war-machine endpoint."
  []
  (try
    (let [data (-> vsatarcs-aif-path slurp edn/read-string)
          entries (or (:bilateral-evidence data) [])]
      (into #{} (keep :writer-event-id) entries))
    (catch Throwable _ #{})))

(defn- annotate-vsatarcs-status
  "Decorate each pilot-inhabitation event with :vsatarcs-processed? bool."
  [events processed-ids]
  (mapv (fn [ev]
          (assoc ev :vsatarcs-processed?
                 (boolean (contains? processed-ids (:id ev)))))
        events))

(defn derive-pilot-inhabitations
  "Read futon5a/data/pilot-inhabitations.edn and derive the summary block
   the War Machine UI's Inhabitation Log card consumes.  Returns a map with
   :current-inhabitant, :previous-inhabitant, :all-events, :stale?,
   :source-file.  Errors are absorbed into :stale? true with :error message
   so a malformed file never breaks the war-machine endpoint.

   Each event in :all-events / :wip-events / :done-events carries a
   :vsatarcs-processed? flag indicating whether E-pilot-vsatarcs-feed has
   ingested it (cross-referenced via VSATARCS :writer-event-id)."
  []
  (try
    (let [data (-> pilot-inhabitations-edn-path slurp edn/read-string)
          processed-ids (vsatarcs-processed-event-ids)
          events (annotate-vsatarcs-status (vec (:events data)) processed-ids)
          starts (filter #(= :inhabitation-start (:event %)) events)
          ends   (filter #(= :inhabitation-end (:event %)) events)
          latest-by-time (fn [coll]
                           (->> coll
                                (sort-by #(or (:at %) (:at-approx %) ""))
                                last))
          latest-start (latest-by-time starts)
          latest-end   (latest-by-time ends)
          ;; current inhabitant: latest start whose :pilot-agent doesn't
          ;; appear as the agent of a later :inhabitation-end.
          current-active? (and latest-start
                               (or (nil? latest-end)
                                   (> (compare (or (:at latest-start)
                                                   (:at-approx latest-start) "")
                                               (or (:at latest-end)
                                                   (:at-approx latest-end) "")) 0)))
          current-agent (when current-active? (:pilot-agent latest-start))
          previous-agent (when latest-end (:pilot-agent latest-end))
          events-by-agent (fn [agent]
                            (filter #(= agent (:pilot-agent %)) events))
          wip-events (when current-agent
                       (filter #(contains? #{:cycle-in-flight :substrate-creation}
                                           (:event %))
                               (events-by-agent current-agent)))
          done-events (when previous-agent
                        (filter #(= :cycle-complete (:event %))
                                (events-by-agent previous-agent)))]
      {:current-inhabitant  (when current-agent
                              {:agent       current-agent
                               :since       (or (:at latest-start)
                                                (:at-approx latest-start))
                               :wip-cycles  (count wip-events)
                               :wip-events  (vec wip-events)})
       :previous-inhabitant (when previous-agent
                              {:agent       previous-agent
                               :ended-at    (or (:at latest-end)
                                                (:at-approx latest-end))
                               :done-cycles (count done-events)
                               :done-events (vec done-events)})
       :all-events          events
       :stale?              false
       :source-file         pilot-inhabitations-edn-path
       :schema-version      (:schema-version data)})
    (catch Throwable t
      {:stale?      true
       :error       (.getMessage t)
       :source-file pilot-inhabitations-edn-path})))

;; -- WM operator-clear sentinel ------------------------------------------------
;;
;; Operator-side mute for the :stop-the-line override.  When the apparatus
;; emitting :stop-the-line has been miscalibrated (stale snapshot, tier-
;; threshold divergence, etc.) the operator can drop a sentinel file to
;; suppress downstream :stop-the-line propagation until the calibration is
;; corrected.  Band-aid, NOT the proper fix — see
;; futon3c/holes/missions/E-wm-staleness-meta-stop.md.
;;
;; Sentinel shape (edn at ~/code/storage/futon0/wm-operator-clear.edn):
;;   {:cleared-at #inst "..."  ;; when set
;;    :until      #inst "..."  ;; auto-expire
;;    :reason     "..."        ;; one-liner the operator can read later
;;    :cleared-by "..."}
;;
;; Per CLAUDE.md §9 (never silently swallow), the clear is embedded in the
;; response under :operator-clear so the override is visible, not hidden.

(def ^:private wm-operator-clear-path
  (str (System/getProperty "user.home")
       "/code/storage/futon0/wm-operator-clear.edn"))

(defn read-wm-operator-clear
  "Read sentinel iff present and :until is in the future. nil otherwise."
  []
  (try
    (let [f (java.io.File. ^String wm-operator-clear-path)]
      (when (.exists f)
        (let [data (edn/read-string (slurp f))
              until (:until data)
              until-inst (cond
                           (instance? java.util.Date until)
                           (.toInstant ^java.util.Date until)
                           (string? until) (java.time.Instant/parse until)
                           :else nil)]
          (when (and until-inst (.isAfter until-inst (java.time.Instant/now)))
            data))))
    (catch Exception _ nil)))

(defn downgrade-stl-tier
  "Map :stop-the-line tier values down to :high.  No-op on other tiers."
  [tier]
  (cond
    (= :stop-the-line tier)  :high
    (= "stop-the-line" tier) "high"
    :else                    tier))

(defn downgrade-stl-mode
  "Map :stop-the-line judgement mode down to :recovery (informational)."
  [mode]
  (cond
    (= :stop-the-line mode)  :recovery
    (= "stop-the-line" mode) "recovery"
    :else                    mode))

(defn apply-wm-operator-clear
  "If an operator-clear sentinel is active, downgrade :stop-the-line tiers
   across :metabolic-balance / :commit-hygiene and the :judgement :mode so
   the override stops propagating to the UI.  Sentinel embedded under
   :operator-clear (visible, not silent)."
  [{:keys [data judgement] :as bundle}]
  (if-let [clear (read-wm-operator-clear)]
    (let [downgrade-coll (fn [coll]
                           (mapv #(update % :tier downgrade-stl-tier)
                                 (or coll [])))
          data' (-> data
                    (update-in [:metabolic-balance :max-tier] downgrade-stl-tier)
                    (update-in [:metabolic-balance :per-repo] downgrade-coll)
                    (update-in [:metabolic-balance :channels] downgrade-coll)
                    (update-in [:commit-hygiene :max-tier] downgrade-stl-tier)
                    (update-in [:commit-hygiene :queues] downgrade-coll)
                    (assoc :operator-clear clear))
          judgement' (let [m (:mode judgement)]
                       (if (or (= :stop-the-line m) (= "stop-the-line" m))
                         (-> judgement
                             (assoc :mode (downgrade-stl-mode m))
                             (assoc :operator-cleared? true)
                             (assoc :pre-clear-mode m))
                         judgement))]
      {:data data' :judgement judgement'})
    bundle))

(defn wm-response-payload
  "Attach dynamic top-level WM payload fields that are cheap to derive
   outside the heavyweight scan itself.

   In addition to :pilot-inhabitations, enriches :patterns.collections[]
   with per-collection :activations-Nd from PSR evidence-store entries in
   the same days window (M-pattern-application-diagnostic integration,
   2026-05-25 claude-1)."
  [{:keys [data judgement] :as bundle}]
  (let [days (or (get-in data [:window :days])
                 (get-in data [:window "days"])
                 14)
        data' (-> data
                  (assoc :pilot-inhabitations (derive-pilot-inhabitations))
                  (enrich-patterns-with-activations days))]
    (assoc bundle :data data' :judgement judgement)))

(defn wm-scan-age-seconds
  [as-of]
  (when as-of
    (max 0
         (.getSeconds (java.time.Duration/between ^Instant as-of
                                                  (Instant/now))))))

(def ^:private vsatarcs-status-script
  (str (System/getProperty "user.home")
       "/code/futon4/scripts/build-invariant-state-projection.bb"))

(defn- current-vsatarcs-status
  []
  (try
    (if-not (.exists (io/file vsatarcs-status-script))
      {:available? false
       :build {:status :error}
       :error (str "Missing projection script: " vsatarcs-status-script)}
      (let [{:keys [exit out err]} (shell/sh "bb" vsatarcs-status-script "--wm-status")]
        (if (zero? exit)
          (assoc (edn/read-string out) :available? true)
          {:available? false
           :build {:status :error}
           :error (or (not-empty err)
                      (str "VSATARCS status command exited " exit))})))
    (catch Exception e
      {:available? false
       :build {:status :error}
       :error (.getMessage e)})))

(defn- wm-prebuilt-response-body
  "Inject lightweight freshness metadata into a pre-rendered WM JSON body
   without re-encoding the entire 10MB+ payload on every request."
  [snapshot scheduler]
  (let [as-of (:as-of snapshot)
        age (wm-scan-age-seconds as-of)
        vsatarcs-status (current-vsatarcs-status)
        body (:body snapshot)]
    (if (and (string? body) (str/starts-with? body "{"))
      (str "{\"as-of\":" (json/generate-string (some-> as-of str))
           ",\"scan-age-seconds\":" (or age "null")
           ",\"scheduler\":" (json/generate-string scheduler)
           ",\"vsatarcs-status\":" (json/generate-string vsatarcs-status)
           "," (subs body 1))
      (json/generate-string
       (assoc (:payload snapshot)
              "as-of" (some-> as-of str)
              "scan-age-seconds" age
              "scheduler" scheduler
              "vsatarcs-status" vsatarcs-status)))))

(defn- wm-scheduler-autostart? []
  ;; Default OFF.  Reading GET /api/alpha/war-machine used to arm the
  ;; 300-second snapshot scheduler as a side effect (ensure-started! on
  ;; every read), so any viewer, curl, or agent probe silently started a
  ;; recurring tick loop that ran until the JVM restarted and flooded the
  ;; Morning Brief loss ledger with :wm-scheduler-tick failures (288/day
  ;; on 2026-08-01; ghost ticks on 2026-08-23).  Opt in explicitly with
  ;; -Dfuton.wm.scheduler.autostart=true; otherwise the scheduler is only
  ;; started deliberately via futon3c.wm.scheduler/start!.
  (= "true" (System/getProperty "futon.wm.scheduler.autostart")))

(defn- wm-scheduler-ensure-started! []
  (when (wm-scheduler-autostart?)
    (try
      (when-let [f (requiring-resolve 'futon3c.wm.scheduler/ensure-started!)]
        (f))
      (catch Throwable _ nil))))

(defn- wm-scheduler-status-snapshot []
  (try
    (when-let [f (requiring-resolve 'futon3c.wm.scheduler/status)]
      (f))
    (catch Throwable _ nil)))

(defn- wm-scheduler-request-window! [days]
  (try
    (when-let [f (requiring-resolve 'futon3c.wm.scheduler/request-window!)]
      (f days))
    (catch Throwable _ nil)))

(defn- wm-scheduler-snapshot-for-days [days]
  (try
    (when-let [f (requiring-resolve 'futon3c.wm.scheduler/snapshot-for-days)]
      (f days))
    (catch Throwable _ nil)))

(defn- wm-live-recommendation
  [snapshot]
  (let [payload (:payload snapshot)
        judgement (or (:judgement payload)
                      (get payload "judgement"))]
    (when (map? judgement)
      (live-recommendation/project judgement))))

(defn- r14-gamma-summary
  "The selection-gain γ route is DELETED (H3, SPEC-flat-removal-and-cascade-
   decision, 2026-09-17): γ modulated the flat softmax's τ_eff, and the flat
   decision is removed and impossible to run. Its replacement — a learned
   cascade β per context — arrives with H5. Until H5 lands, this slot answers
   a typed :not-yet-wired, never the old gain. The calibration readout below
   is a distinct signal (predicted-vs-realised DISCHARGE over repl-traces) and
   is retained unchanged."
  []
  (let [base {:status :not-yet-wired
              :controller-kind :cascade-beta
              :note (str "selection-gain γ deleted with the flat decision "
                         "(H3, 2026-09-17); the replacement — learned cascade β "
                         "per context — arrives with H5. Until then this route "
                         "answers :not-yet-wired, never the old gain.")}]
    (try
      (let [report ((requiring-resolve 'futon3c.aif.calibration/calibration-report)
                    ((requiring-resolve 'futon3c.aif.calibration/load-evidence)))]
        (assoc base :calibration-signal
               {:paired (:paired-count report)
                :independent (or (:independent-paired-count report) 0)
                :verdict (:verdict report)
                :note "predicted-vs-realised DISCHARGE over repl-traces — a distinct readout, unrelated to the deleted gain feed"}))
      (catch Throwable t (assoc base :calibration-signal {:error (.getMessage t)})))))

(defn- handle-war-machine
  "GET /api/alpha/war-machine[?days=N] — return cached WM JSON snapshot.

   The heavyweight scan runs on a background schedule in
   `futon3c.wm.scheduler`. HTTP reads the cached atom and returns either
   the latest snapshot for the requested day-window or a 503 while the
   background warmup is still in progress.

   Payload now includes :pilot-inhabitations derived from
   futon5a/data/pilot-inhabitations.edn — the War Machine UI's
   Inhabitation Log card (which replaced the static Pilot Contract card per
   M-war-machine-pilot cycle-3, 2026-05-25) reads from this block."
  [request]
  (try
    (let [;; Two-source query-param parsing: the standard Ring form
          ;; (:query-params, populated by wrap-params middleware) AND a
          ;; manual :query-string scan, because the futon3c Ring stack
          ;; does not currently wrap-params here so :query-params is nil.
          qs (or (:query-string request) "")
          days-from-qs (when-let [m (re-find #"(?:^|&)days=([0-9]+)" qs)]
                         (try (Integer/parseInt (second m))
                              (catch NumberFormatException _ nil)))
          days-from-params (let [v (get-in request [:query-params "days"])]
                             (when (string? v)
                               (try (Integer/parseInt v)
                                    (catch NumberFormatException _ nil))))
          days (or days-from-params days-from-qs 14)
          _ (wm-scheduler-ensure-started!)
          snapshot (wm-scheduler-snapshot-for-days days)]
      (if snapshot
        (let [scheduler (wm-scheduler-status-snapshot)
              ;; wm-prebuilt-response-body returns a pre-rendered JSON STRING (to avoid
              ;; re-encoding the 10MB+ payload) — splice the lightweight control
              ;; projections into it rather than assoc'ing onto a map.
              s    (wm-prebuilt-response-body snapshot scheduler)
              recommendation (wm-live-recommendation snapshot)
              body (if (and (string? s) (str/starts-with? s "{"))
                     (str "{\"live-recommendation\":"
                          (json/generate-string recommendation)
                          ",\"r14-gamma\":"
                          (json/generate-string (r14-gamma-summary))
                          "," (subs s 1))
                     s)]
          (-> (json-response 200 body)
              (assoc-in [:headers "Access-Control-Allow-Origin"] "*")))
        (do
          (wm-scheduler-request-window! days)
          (-> (json-response 503
                             {:ok false
                              :error "war-machine-snapshot-unavailable"
                              :days days
                              :retry-after-seconds 60
                              :scheduler (wm-scheduler-status-snapshot)
                              :r14-gamma (r14-gamma-summary)
                              :message "war-machine snapshot not ready yet; background warmup started"})
              (assoc-in [:headers "Access-Control-Allow-Origin"] "*")
              (assoc-in [:headers "Retry-After"] "60")))))
    (catch Exception e
      (json-response 500 {:ok false
                          :error "war-machine-snapshot-read-failed"
                          :message (.getMessage e)}))))

;; =============================================================================
;; AIF+ stack — live projection of the stack's self-model
;; =============================================================================
;;
;; Loads the cached structural prior at futon5a/holes/stories/THE-STACK.aif.edn
;; and overlays live mission status from `mcb/build-inventory'. The output
;; mirrors THE-STACK.aif.edn's shape (so the existing prose generators and
;; the planned War Machine view-mode read the same payload) plus a few
;; metadata fields marking liveness.
;;
;; Cached EDN supplies *structure* (spine selection, conflict definitions,
;; edge topology, frame definitions, cross-leaf relations). Registry supplies
;; *data* (current node statuses for nodes whose :origin resolves to a
;; mission@repo ref).  Spine nodes whose origin is a sorry id retain their
;; cached status — that's a v2 enhancement (query the sorry registry).

(defn- portfolio-scheduler-status-snapshot
  "Best-effort scheduler snapshot for inclusion in the AIF stack response.
   Resolves the scheduler ns lazily so the HTTP handler does not require
   the scheduler at compile time."
  []
  (try
    (when-let [s (requiring-resolve 'futon3c.portfolio-inference.scheduler/status)]
      (s))
    (catch Throwable _ nil)))

(defn- handle-aif-stack-live
  "GET /api/alpha/aif-stack/live — live-projected AIF+ stack self-model.

   Returns the structural prior with live :status overlays applied to
   spine nodes whose :origin resolves to a mission ref.  Each overlaid
   node carries :live-status? true.  Top-level :live? indicates whether
   the mission inventory was reachable; on inventory failure the cached
   stack is returned with :live? false.

   Also embeds a :scheduler block with the recurring AIF tick's period
   and last/next-tick-at so the War Machine UI can derive its own poll
   cadence and freshness thresholds from a single source of truth — see
   M-stack-stereolithography Checkpoint 5 (cadence walk-back)."
  ([_request]
   (handle-aif-stack-live
    _request
    {:evidence-store (or (:evidence-store @mcs/!config)
                         estore/!store)}))
  ([_request config]
   (try
     (let [generate (requiring-resolve 'futon3c.aif.stack-generator/generate-live)
           evidence-store (evidence-store-for-config config)]
       (if generate
         (if-let [stack (generate {:evidence-store evidence-store})]
           (let [scheduler (portfolio-scheduler-status-snapshot)
                 stack-with-sched (cond-> stack
                                    scheduler (assoc :scheduler scheduler))]
             (-> (json-response 200 (stringify-wm-keys stack-with-sched))
                 (assoc-in [:headers "Access-Control-Allow-Origin"] "*")))
           (json-response 503
                          {:ok false
                           :error "stack-generator returned nil"
                           :hint  "check that THE-STACK.aif.edn exists at futon5a/holes/stories/"}))
         (json-response 503
                        {:ok false
                         :error "futon3c.aif.stack-generator not loadable"})))
     (catch Exception e
       (json-response 500 {:ok false
                           :error "aif-stack-generation-failed"
                           :message (.getMessage e)})))))

(defn- handle-show-in-emacs
  "POST /api/alpha/war-machine/show-in-emacs — open a War Machine target in
   the user's running Emacs.

   Body shapes:
     {:kind 'vsatarcs-story' :leaf 'leaf-invariants' :scene-anchor 'optional'}
     {:kind 'workspace-file' :path 'futon3/holes/strategy/globe1-market-interface.devmap'}

   Delegates to `futon3c.aif.emacs-bridge/open-target` via
   requiring-resolve so this transport namespace stays free of subprocess
   dependencies (per I-2)."
  [request]
  (let [body   (parse-json-map (read-body request))
        kind   (some-> (get body :kind) str)
        leaf   (some-> (get body :leaf) str)
        anchor (some-> (get body :scene-anchor) str)
        path   (some-> (get body :path) str)]
    (if (and (str/blank? leaf) (str/blank? path))
      (json-response 400 {:ok false :error "missing-target"
                          :hint "POST {:kind 'vsatarcs-story' :leaf 'leaf-name'} or {:kind 'workspace-file' :path 'futon3/...'}"})
      (try
        (let [opener (requiring-resolve 'futon3c.aif.emacs-bridge/open-target)
              result (opener {:kind kind :leaf leaf :scene-anchor anchor :path path})]
          (cond
            (:ok? result)
            (-> (json-response 200 (select-keys result [:ok? :kind :leaf :path :resolved-path]))
                (assoc-in [:headers "Access-Control-Allow-Origin"] "*"))

            (:emacsclient-missing? result)
            (-> (json-response 503 (assoc result :error "emacsclient-missing"))
                (assoc-in [:headers "Access-Control-Allow-Origin"] "*"))

            (#{"leaf-not-found" "workspace-file-not-found"} (:error result))
            (-> (json-response 404 result)
                (assoc-in [:headers "Access-Control-Allow-Origin"] "*"))

            :else
            (-> (json-response 500 (assoc result :error "emacsclient-failed"))
                (assoc-in [:headers "Access-Control-Allow-Origin"] "*"))))
        (catch Exception e
          (json-response 500 {:ok false
                              :error "show-in-emacs-failed"
                              :message (.getMessage e)}))))))

;; =============================================================================
;; Public API
;; =============================================================================

;; =============================================================================
;; E-wm-operator-lane — operator portal data backbone (claude-7, 2026-06-05).
;;
;; `extra-routes` is the reload-safe route extension point: once the one-time
;; re-mount wires make-handler's :else to call it, NEW routes are added by
;; editing `extra-routes` and a plain Drawbridge reload — no further re-mount.
;; Handlers use requiring-resolve to keep this ns's :require surface unchanged.
;; =============================================================================

(defn- olane-cors [resp]
  (assoc-in resp [:headers "Access-Control-Allow-Origin"] "*"))

(defn- olane-kw->str [x]
  (cond (keyword? x) (name x) (nil? x) nil :else (str x)))

(defn- olane-bulletin-item->json [it]
  {:id       (olane-kw->str (:id it))
   :title    (:title it)
   :why      (:why it)
   :lane     (olane-kw->str (:lane it))
   :source   (olane-kw->str (:source it))
   :target   (olane-kw->str (:target it))
   :salience (:salience it)
   :path     (:path it)
   :repo     (:repo it)
   :unblock-action (:unblock-action it)            ; WM needs-you items: the one concrete clearing step
   :run-id   (:run-id it)})                         ; provenance for WM-emitted items (nil otherwise)

(defn handle-operator-bulletin
  "GET /api/alpha/war-machine/operator-bulletin — the Morning Bulletin projection
   over live forward-model data (E-wm-operator-lane)."
  [_request _config]
  (try
    (let [items ((requiring-resolve 'futon3c.wm.operator-lane-adapter/operator-items))
          build (requiring-resolve 'futon3c.wm.operator-bulletin/build-bulletin)
          b     (build items :date (subs (str (Instant/now)) 0 10))
          body  {:date         (:date b)
                 :generated-at (str (Instant/now))
                 :nag          (mapv olane-bulletin-item->json (:nag b))
                 :brief        (mapv olane-bulletin-item->json (:brief b))
                 :silent-count (:silent-count b)
                 :total        (:total b)}]
      (olane-cors (json-response 200 body)))
    (catch Exception e
      (olane-cors (json-response 500 {:ok false :error "operator-bulletin-failed"
                                      :message (.getMessage e)})))))

(defn handle-forward-model
  "GET /api/alpha/forward-model — raw business forward-model surface (mint.edn)."
  [_request _config]
  (try
    (let [path @(requiring-resolve 'futon3c.wm.operator-lane-adapter/default-mint-path)
          mint ((requiring-resolve 'clojure.edn/read-string) (slurp path))]
      (olane-cors (json-response 200 mint)))
    (catch Exception e
      (olane-cors (json-response 500 {:ok false :error "forward-model-failed"
                                      :message (.getMessage e)})))))

(defn handle-cascade-real
  "GET /api/alpha/cascade-real — a live snapshot of the composing cascade (the
   'real data' the pipeline-pattern-cascade view renders): per-dimension counts,
   cross-dimension shared-node overlaps, honest holes, the canonical spine, and
   :consistent?. CORS-enabled so the file:// HTML can fetch it."
  [_request _config]
  (try
    (let [summary ((requiring-resolve 'futon3c.logic.cascade-real-live/cascade-real-summary))]
      (olane-cors (json-response 200 summary)))
    (catch Exception e
      (olane-cors (json-response 500 {:ok false :error "cascade-real-failed"
                                      :message (.getMessage e)})))))

(defn handle-cascade-real-graph
  "GET /api/alpha/cascade-real/graph — the per-section STRUCTURE (nodes+edges) the
   pipeline-pattern-cascade BODY renders (lineage / clusters / holes / arrows / held +
   the honest patterns gap), so the cascade regenerates from live data instead of the
   hand-built sketch (C-cascade-real §7 DISSOLUTION, Checklist B). CORS-enabled for the
   file:// HTML fetch. Complements /cascade-real (which gives the header metadata)."
  [_request _config]
  (try
    (let [graph ((requiring-resolve 'futon3c.logic.cascade-real-live/cascade-real-graph))]
      (olane-cors (json-response 200 graph)))
    (catch Exception e
      (olane-cors (json-response 500 {:ok false :error "cascade-real-graph-failed"
                                      :message (.getMessage e)})))))

(def ^:private jvm-incident-symbols
  {:incidents 'futon3c.runtime.incidents/incidents
   :health 'futon3c.runtime.incidents/health})

(defn- resolve-jvm-incident-fns
  [ks]
  (let [resolved
        (into {}
              (for [k ks]
                [k (try
                     (requiring-resolve (get jvm-incident-symbols k))
                     (catch Throwable _ nil))]))]
    (when (every? ifn? (vals resolved)) resolved)))

(defn- jvm-incidents-unavailable-response []
  (json-response
   501
   {:ok false
    :err "jvm-incidents-unavailable"
    :message "The serving JVM cannot resolve futon3c.runtime.incidents"}))

(defn handle-jvm-incidents
  "GET /api/alpha/jvm/incidents — newest durable uncaught JVM failures."
  [request]
  (if-let [{read-incidents :incidents}
           (resolve-jvm-incident-fns [:incidents])]
    (let [requested (or (parse-int (get (parse-query-params request) "limit")) 50)
          limit (-> requested (max 0) (min 500))
          records (read-incidents limit)]
      (json-response 200 {:ok true
                          :incidents records
                          :count (count records)}))
    (jvm-incidents-unavailable-response)))

(defn handle-jvm-health
  "GET /api/alpha/jvm/health — current JVM health plus durable incident count."
  [_request]
  (if-let [{health :health} (resolve-jvm-incident-fns [:health])]
    (json-response 200 (assoc (health) :ok true))
    (jvm-incidents-unavailable-response)))

(defn handle-provenance
  "GET /api/alpha/provenance — T-jvm-provenance-before-multi-jvm: this
  JVM states what code it is. Checkout, branch, head sha, dirty flag,
  every path live-loaded since start, port and repo, so two JVMs of the
  same repo can be told apart."
  [config]
  (json-response 200 (assoc (provenance/snapshot config) :ok true)))

(def ^:private morning-brief-symbols
  {:queue-item! 'futon2.aif.morning-brief/queue-item!
   :review! 'futon2.aif.morning-brief/review!
   :addendum! 'futon2.aif.morning-brief/addendum!
   :items 'futon2.aif.morning-brief/items
   :reviews 'futon2.aif.morning-brief/reviews
   :addenda 'futon2.aif.morning-brief/addenda
   :item-objectives 'futon2.aif.morning-brief/item-objectives
   :open-item! 'futon2.aif.morning-brief/open-item!
   :lifecycle-state 'futon2.aif.morning-brief/lifecycle-state})

(defn- resolve-morning-brief-fns
  [ks]
  (let [resolved
        (into {}
              (for [k ks]
                [k (try
                     (requiring-resolve (get morning-brief-symbols k))
                     (catch Throwable _ nil))]))]
    ;; `requiring-resolve` returns Vars, which are invokable but not `fn?`.
    (when (every? ifn? (vals resolved)) resolved)))

(defn- morning-brief-unavailable-response []
  (json-response
   501
   {:ok false
    :err "morning-brief-unavailable"
    :message "The serving JVM cannot resolve futon2.aif.morning-brief; Morning Brief storage is unavailable"}))

(defn- nonblank-string? [x]
  (and (string? x) (not (str/blank? x))))

(defn- duplicate-morning-brief-review-error? [e]
  (or (instance? java.nio.file.FileAlreadyExistsException e)
      (some? (:review-id (ex-data e)))
      (str/includes? (or (.getMessage e) "") "already reviewed")))

(defn handle-morning-brief-review
  "POST /api/alpha/morning-brief/review — append one typed operator review
   through futon2.aif.morning-brief/review!."
  [request]
  (if-let [{review! :review!} (resolve-morning-brief-fns [:review!])]
    (let [payload (parse-json-map (read-body request))
          attempt-id (:attempt-id payload)
          objective (:objective payload)
          answer (:answer payload)
          note (:note payload)
          reviewer (:reviewer payload)]
      (if-not (and payload
                   (every? nonblank-string?
                           [attempt-id objective answer note reviewer]))
        (json-response
         400
         {:ok false
          :err "invalid-morning-brief-review"
          :message "attempt-id, objective, answer, note, and reviewer must be non-blank strings"})
        (try
          (let [review (review! attempt-id (keyword objective) (keyword answer)
                                note reviewer)]
            (json-response 200 {:ok true :review review}))
          (catch Exception e
            (json-response
             (if (duplicate-morning-brief-review-error? e) 409 400)
             {:ok false
              :err (if (duplicate-morning-brief-review-error? e)
                     "morning-brief-review-conflict"
                     "invalid-morning-brief-review")
              :message (or (.getMessage e) "Morning Brief review failed")})))))
    (morning-brief-unavailable-response)))

(defn handle-morning-brief-item
  "POST /api/alpha/morning-brief/item — append one typed machine attempt.

   This is the loss-ledger ingress used when selection fails before the
   full-loop runner can own an attempt."
  [request]
  (if-let [{queue-item! :queue-item!}
           (resolve-morning-brief-fns [:queue-item!])]
    (let [payload (parse-json-map (read-body request))
          attempt-id (:attempt-id payload)
          failure (:failure payload)]
      (if-not (and payload
                   (nonblank-string? attempt-id)
                   (map? failure)
                   (nonblank-string? (:kind failure))
                   (= "selection" (:stage failure)))
        (json-response
         400
         {:ok false
          :err "invalid-morning-brief-item"
          :message "selection failure item requires attempt-id and typed failure"})
        (try
          (json-response 200
                         {:ok true
                          :attempt-id attempt-id
                          :item-ref (queue-item! payload)})
          (catch Exception e
            (json-response 400
                           {:ok false
                            :err "morning-brief-item-write-failed"
                            :message (or (.getMessage e)
                                         "Morning Brief item failed")})))))
    (morning-brief-unavailable-response)))

(defn handle-morning-brief-addendum
  "POST /api/alpha/morning-brief/addendum — append one notebook record
   through futon2.aif.morning-brief/addendum!."
  [request]
  (if-let [{addendum! :addendum!} (resolve-morning-brief-fns [:addendum!])]
    (let [payload (parse-json-map (read-body request))
          attempt-id (:attempt-id payload)
          kind (:kind payload)
          title (:title payload)
          body (:body payload)
          author (:author payload)]
      (if-not (and payload
                   (every? nonblank-string?
                           [attempt-id kind title body author]))
        (json-response
         400
         {:ok false
          :err "invalid-morning-brief-addendum"
          :message "attempt-id, kind, title, body, and author must be non-blank strings"})
        (try
          (json-response 200 {:ok true
                              :addendum (addendum! attempt-id (keyword kind)
                                                   title body author)})
          (catch Exception e
            (json-response 400 {:ok false
                                :err "invalid-morning-brief-addendum"
                                :message (or (.getMessage e)
                                             "Morning Brief addendum failed")})))))
    (morning-brief-unavailable-response)))

(defn handle-morning-brief-pending
  "GET /api/alpha/morning-brief/pending — return items with applicable and
   answered objective sets and sorted addenda, resolved from the canonical
   futon2 store API."
  [_request]
  (if-let [{items :items reviews :reviews addenda :addenda
            item-objectives :item-objectives}
           (resolve-morning-brief-fns [:items :reviews :addenda
                                      :item-objectives])]
    (try
      (let [review-records (reviews)
            addenda-by-attempt
            (->> (addenda)
                 (group-by :attempt-id)
                 (map (fn [[attempt-id records]]
                        [attempt-id (vec (sort-by :created-at records))]))
                 (into {}))
            answered-by-attempt
            (reduce (fn [acc review]
                      (update acc (:attempt-id review) (fnil conj [])
                              (:objective review)))
                    {} review-records)
            item-records
            (mapv (fn [item]
                    (assoc item
                           :applicable-objectives (vec (item-objectives item))
                           :answered-objectives
                           (vec (distinct
                                 (get answered-by-attempt (:attempt-id item) [])))
                           :addenda (get addenda-by-attempt
                                         (:attempt-id item) [])))
                  (items))]
        (json-response 200 {:ok true :items item-records
                            :count (count item-records)}))
      (catch Exception e
        (json-response 500 {:ok false :err "morning-brief-read-failed"
                            :message (.getMessage e)})))
    (morning-brief-unavailable-response)))

(defn handle-morning-brief-open
  "GET one item through the actual Field Desk read boundary. The item identity
   comes from canonical storage; callers cannot submit lifecycle fields."
  [request attempt-id]
  (if-let [{open-item! :open-item! lifecycle-state :lifecycle-state}
           (resolve-morning-brief-fns [:open-item! :lifecycle-state])]
    (try
      (let [consumer (str "field-desk/http:" (or (:remote-addr request) "unknown"))
            opened (open-item! attempt-id consumer)]
        (json-response 200 {:ok true :item (:item opened)
                            :lifecycle (lifecycle-state attempt-id)}))
      (catch clojure.lang.ExceptionInfo e
        (json-response (if (= :duplicate-transition (:reason (ex-data e))) 409 400)
                       {:ok false :err "morning-brief-open-refused"
                        :reason (:reason (ex-data e))
                        :message (.getMessage e)})))
    (morning-brief-unavailable-response)))

(defn handle-wm-strategic-selection
  "POST /api/alpha/war-machine/strategic-selection — run the authoritative
   cache-gated selector for the standalone Futon2 click runner."
  [request]
  (let [payload (parse-json-map (read-body request))
        ranking (:scheduler-habit-ranking payload)]
    (if-not payload
      (json-response
       400
       {:ok false
        :err "invalid-strategic-selection-request"
        :message "scheduler-habit-ranking must be a non-empty vector of mission ids"})
      (try
        ;; Validation authority lives with the selector
        ;; (live-wm-selection/validated-selection) so the in-process
        ;; runner-service caller (M-omni-wm-runner) and this endpoint
        ;; refuse identically — the allow-list is the bounded-autonomy
        ;; boundary (919d975), not a transport nicety.
        (if-let [select
                 (try
                   (requiring-resolve
                    'futon3c.peripheral.live-wm-selection/validated-selection)
                   (catch Throwable _ nil))]
          (try
            (json-response
             200
             {:ok true
              :selection
              (select {:scheduler-habit-ranking ranking
                       :trace-id (:trace-id payload)})})
            (catch clojure.lang.ExceptionInfo e
              (if (= :invalid-strategic-selection-request (:err (ex-data e)))
                (json-response
                 400
                 {:ok false
                  :err "invalid-strategic-selection-request"
                  :message "scheduler-habit-ranking must be a non-empty vector of mission ids"})
                (throw e))))
          (json-response
           503
           {:ok false :err "strategic-selector-unavailable"}))
        (catch Throwable e
          (json-response
           503
           {:ok false
            :err "strategic-selection-failed"
            :message (or (.getMessage e) "Strategic selection failed")
            :data (ex-data e)}))))))

(defn- handle-wm-click-start
  [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:error "invalid-json"})
      (try
        (let [issuer-provenance {:status :present
                                 :identity (if (nonblank-string? (:issuing-caller payload))
                                             (:issuing-caller payload)
                                             :caller-unknown)
                                 :source :wm-click-http-boundary}
              _ (when (and (contains? payload :g-law)
                           (not= "canonical-coapply" (:g-law payload)))
                  (throw (ex-info "Unsupported G law" {:status 400 :error :invalid-g-law})))
              _ (when (and (contains? payload :interpretation-seats)
                           (not (and (vector? (:interpretation-seats payload))
                                     (seq (:interpretation-seats payload))
                                     (every? nonblank-string? (:interpretation-seats payload)))))
                  (throw (ex-info "interpretation-seats must be a nonempty vector of strings"
                                  {:status 400 :error :invalid-interpretation-seats})))
              legacy-opts (cond-> {}
                     (contains? payload :interpretation-seats)
                     (assoc :interpretation-seats (:interpretation-seats payload))
                     (= "canonical-coapply" (:g-law payload))
                     (assoc :g-law :canonical-coapply)

                     (nonblank-string? (:author payload))
                     (assoc :author (:author payload))

                     (nonblank-string? (:reviewer payload))
                     (assoc :reviewer (:reviewer payload))

                     (nonblank-string? (:repair-reviewer payload))
                     (assoc :repair-reviewer (:repair-reviewer payload))

                     (nonblank-string? (:task payload))
                     (assoc :task {:id (:task payload)})

                     (contains? payload :run-id)
                     (assoc :run-id (:run-id payload))

                     (contains? payload :aligned-authority)
                     (assoc :wm/aligned-authority (:aligned-authority payload))

                     (contains? payload :aligned-source-pins)
                     (assoc :wm/aligned-source-pins (:aligned-source-pins payload))

                     (map? (:author-reach-preview payload))
                     (assoc :preclick/author-reach-preview
                            (:author-reach-preview payload))

                     (true? (:replay-recording payload))
                     (assoc :replay-recording? true)

                     (nonblank-string? (:trigger payload))
                     (assoc :trigger (keyword (:trigger payload)))

                     (true? (:measured-acquisition payload))
                     (assoc :measured-acquisition? true)

                     ;; A flight (futon2.aif.flight): the click assembles
                     ;; only the flight's target with the flight's wants.
                     ;; Sent as an EDN string so keyword tokens survive the
                     ;; JSON boundary; read with clojure.edn (no eval).
                     (nonblank-string? (:flight-edn payload))
                     (assoc :flight (let [f (edn/read-string (:flight-edn payload))]
                                      (when-not (and (map? f) (nonblank-string? (:target f))
                                                     (vector? (:wants f)))
                                        (throw (ex-info "flight-edn must be a map with :target and :wants"
                                                        {:status 400 :error :invalid-flight-edn})))
                                      f)))
              _ (when (and (true? (:r10-commissioned payload))
                           (contains? payload :run4-pin-ref))
                  (throw (ex-info "R10 commissioned click cannot carry a RUN4 pin"
                                  {:status 400
                                   :error :r10-commissioned-with-run4-pin-ref})))
              ordinary? (and (not (true? (:r10-commissioned payload)))
                             (not (contains? payload :run4-pin-ref)))
              ;; Ordinary-trigger admission precedes RUN4 reservation, cast
              ;; resolution, click-id allocation, running-state publication,
              ;; worker creation and the ration callback.  The runner repeats
              ;; this same predicate at click! for non-HTTP ordinary callers.
              legacy-opts (if ordinary?
                            ((requiring-resolve
                              'futon3c.wm.runner-service/admit-ordinary-click-trigger!)
                             legacy-opts)
                            legacy-opts)
              legacy-opts ((requiring-resolve
                             'futon3c.wm.runner-service/admit-run-id!)
                            legacy-opts)
              prepared (when (contains? payload :run4-pin-ref)
                         (run4-entry/prepare config (:headers request) payload))
              _ (when (and prepared (not (:ok prepared)))
                  (throw (ex-info "RUN4 click refused" prepared)))
              admission (when prepared
                          (run4-admission/reserve!
                           (get-in config [:run4 :admission-root])
                           (:admission-request prepared)))
              _ (when (and admission (not (:ok admission)))
                  (throw (ex-info "RUN4 attempt admission refused" admission)))]
          (if (and admission (not (:new? admission)))
            (json-response 200 {:run4/admission (:admission admission)})
            (let [commissioned? (true? (:r10-commissioned payload))
                  click! (requiring-resolve
                          (if commissioned?
                            'futon3c.wm.r10-click-adapter/commissioned-click!
                            'futon3c.wm.runner-service/click!))
              base-opts (assoc (merge legacy-opts (:opts prepared))
                                   :issuer-provenance issuer-provenance)
                  base-opts (cond-> base-opts
                              (nonblank-string? (:idempotency-key payload))
                              (assoc :idempotency-key (:idempotency-key payload))
                              ordinary?
                              (assoc :acceptance-payload
                                     (select-keys payload
                                                  [:author :reviewer :repair-reviewer
                                                   :task
                                                   :run-id :trigger :measured-acquisition
                                                   :flight-edn :issuing-caller :g-law :interpretation-seats
                                                   :aligned-authority :aligned-source-pins])))
                  ;; Ordinary clicks without an explicit cast acquire one
                  ;; from the live Agency roster before their ration is
                  ;; consumed. Keep that exact resolved cast through
                  ;; preflight and execution; do not select it twice.
                  base-opts (if (and (not commissioned?) (not prepared))
                              ((requiring-resolve
                                'futon3c.wm.runner-service/prepare-ordinary-click-opts)
                               base-opts)
                              base-opts)
                  opts (cond-> base-opts
                         (and (not commissioned?) (not prepared))
                         (assoc :ordinary-click/issue!
                                (fn [click-id issued-at]
                                  (ordinary-budget/consume!
                                   click-id issued-at
                                   (when (nonblank-string? (:issuing-caller payload))
                                     (:issuing-caller payload))))))
                  ;; A rationed click must not be spent on a run that cannot
                  ;; reach selection for a reason knowable now: every cast
                  ;; seat on the roster and invoke-ready BEFORE the issue
                  ;; callback (and its budget append) can fire.
                  _ (when (and (not commissioned?) (not prepared))
                      (when-let [refusal ((requiring-resolve
                                           'futon3c.wm.runner-service/cast-preflight-refusal)
                                          opts)]
                        (throw (ex-info "WM click refused: a cast seat cannot be invoked"
                                        refusal))))
                  ;; Canonical freshness boundary: this runs after the read-only
                  ;; cast preflight and before click! can consume the ration or
                  ;; start its worker.
                  opts (if (and ordinary? (not prepared))
                         (assoc opts :cast-refresh
                                (mapv
                                 (fn [[role seat]]
                                   (let [reset-at (str (java.time.Instant/now))
                                         reset (reg/reset-session! seat)]
                                     (when-not (:ok reset)
                                       (throw
                                        (ex-info
                                         "WM click refused: a cast seat could not be refreshed"
                                         {:status 409
                                          :error :wm-click-cast-refresh-failed
                                          :role role
                                          :seat seat
                                          :reset-error (:error reset)})))
                                     {:agent-id seat
                                      :role role
                                      :old-session-id (:old-session-id reset)
                                      :carried-before
                                      {:status :absent
                                       :reason :seat-context-state-not-readable-without-invoke}
                                      :reset-at reset-at}))
                                 [[:author (:author opts)]
                                  [:reviewer (:reviewer opts)]
                                  [:repair-reviewer (:repair-reviewer opts)]]))
                         opts)
                  result (if commissioned?
                           (click! {:config config :issuer-provenance issuer-provenance})
                           (click! opts))
                  admission-status
                  (when admission
                    (run4-admission/record-click!
                     (get-in config [:run4 :admission-root])
                     (get-in prepared [:admission-request :attempt-id]) result))
                  response (cond-> result
                             admission-status
                             (assoc :run4/admission admission-status))]
              (if (= :already-running (:rejected result))
                (json-response 409 response)
                (json-response 200 response)))))
        (catch Throwable throwable
          (let [data (ex-data throwable)]
            (json-response (or (:status data) 500)
                           {:error (or (some-> (:error data) name)
                                       "wm-click-start-failed")
                            :message (.getMessage throwable)
                            :details (select-keys data [:authorization :allocated :consumed :renewal
                                                        :unready :cause :trigger :run-id :format
                                                        :run-record :prior-click-ids
                                                        :role :seat :reset-error
                                                        :accepted-triggers])})))))))

(defn- handle-wm-click-status
  [request]
  (try
    (json-response
     200
     (if-let [click-id (get (parse-query-params request) "click-id")]
       ((requiring-resolve 'futon3c.wm.runner-service/click-status) click-id)
       ((requiring-resolve 'futon3c.wm.runner-service/status))))
    (catch Throwable throwable
      (json-response 500
                     {:error "wm-click-status-failed"
                      :message (.getMessage throwable)}))))

(defn- handle-wm-click-child-verdict
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:error "invalid-json"})
      (if-let [field (cond
                       (not (nonblank-string? (:click-id payload))) "click-id"
                       (not (nonblank-string? (:verdict-file payload))) "verdict-file")]
        (json-response 400 {:error "missing-field" :field field})
        (try
          (json-response
           200
           ((requiring-resolve
             'futon3c.wm.runner-service/record-child-verdict!)
            (:click-id payload) (:verdict-file payload)))
          (catch Throwable throwable
            (json-response 500
                           {:error "wm-click-child-verdict-failed"
                            :message (.getMessage throwable)})))))))

(defn- handle-wm-run4-series-step [request config]
  (let [payload (parse-json-map (read-body request))]
    (if (nil? payload)
      (json-response 400 {:error "invalid-json"})
      (try
        (json-response 200
                       (run4-series-service/step! config (:headers request) payload))
        (catch Throwable throwable
          (let [data (ex-data throwable)]
            (json-response (or (:status data) 500)
                           {:error (or (some-> (:error data) name)
                                       "run4-series-step-failed")
                            :reason (some-> (:reason data) name)
                            :message (.getMessage throwable)})))))))

(defn- pattern-card-caller [payload]
  ;; Agency's bell, invoke and cancellation write routes carry the initiating
  ;; identity in the body-level caller field. Pattern-card writes use the same
  ;; boundary; author is derived from it and is never accepted as an override.
  (some-> (or (:caller payload) (get payload "caller")) str str/trim not-empty))

(defn- handle-turn-notice [request]
  (let [payload (parse-json-map (read-body request))
        allowed #{:caller :agent :session :notice-id :kind :effect-id}]
    (cond
      (not (map? payload))
      (json-response 400 {:ok false :reason :invalid-json})

      (seq (remove allowed (keys payload)))
      (json-response 400 {:ok false :reason :unexpected-field})

      (not= "xiang" (some-> (:caller payload) str str/trim))
      (json-response 403 {:ok false :reason :not-xiang})

      (some #(str/blank? (str (% payload))) [:agent :session :notice-id])
      (json-response 400 {:ok false :reason :missing-field})

      (not (#{"unresolved" "effect" "no-grant"} (:kind payload)))
      (json-response 400 {:ok false :reason :invalid-kind})

      (and (= "effect" (:kind payload))
           (not (and (string? (:effect-id payload))
                     (str/starts-with? (:effect-id payload) "act:"))))
      (json-response 400 {:ok false :reason :invalid-effect-id})

      (and (not= "effect" (:kind payload)) (contains? payload :effect-id))
      (json-response 400 {:ok false :reason :unexpected-effect-id})

      :else
      (let [result (turn-notice/publish! (dissoc payload :caller))]
        (json-response 200 {:ok true :result result})))))

(defn- pattern-card-refusal [throwable]
  (let [{:keys [reason status]} (ex-data throwable)
        reason (or reason
                   (when (= 409 status) :idempotency-conflict)
                   (when (= 404 status) :target-absent)
                   :store-failure)
        response-status (cond
                          (= :not-author reason) 403
                          (= :author-mismatch reason) 403
                          (= :not-seat-owner reason) 403
                          (= :not-operator reason) 403
                          (= :no-grant reason) 403
                          (= :target-absent reason) 404
                          (= :idempotency-conflict reason) 409
                          (and status (>= status 500)) 502
                          (= :store-failure reason) 500
                          :else 400)]
    (json-response response-status
                   {:ok false :reason reason :message (.getMessage throwable)})))

(defn- pattern-card-author! [payload]
  (let [caller (pattern-card-caller payload)
        supplied (some-> (or (:author payload) (get payload "author")) str)]
    (when-not caller
      (throw (ex-info "Pattern-card caller is required"
                      {:reason :missing-caller :field :caller})))
    (when (and supplied (not= supplied caller))
      (throw (ex-info "Pattern-card author must equal caller"
                      {:reason :author-mismatch :field :author})))
    caller))

(defn- pattern-card-at [payload]
  (str (or (:at payload) (get payload "at") (Instant/now))))

(defn- pattern-card-idempotency-key [payload]
  (or (:idempotency-key payload) (get payload "idempotency-key")))

(def own-acts-grant-id
  (or (System/getenv "FUTON3C_PATTERN_CARD_OWN_ACTS_GRANT_ID")
      "act:32d338a3-ef31-49d9-b12c-1a17bb486ae2"))

(def xiang-provisional-grant-id
  "Optional override for the inferred-withdrawal grant id. Nil (the default)
   means `provisional-grant-id` finds the caller's grant in futon1b: an env
   var cannot be set in a running JVM, and a value set by alter-var-root
   would be lost on the next reload of this namespace."
  (System/getenv "FUTON3C_XIANG_PROVISIONAL_GRANT_ID"))

(defn- matching-grant-id
  "Find one live grant for CALLER and ACT-KIND. OPTIONS restrict the audience
   and required boolean scope flags. Refuse ambiguity instead of selecting by
   order. This is shared by provisional withdrawals and offers."
  [base caller act-kind {:keys [allow-wildcard? scope-flags]}]
  (let [grantees (cond-> [caller] allow-wildcard? (conj "*"))
        grants (->> grantees
                    (mapcat
                     (fn [grantee]
                       (let [path (str "/api/alpha/hyperedges?type=grant%2Frecord&end="
                                       (java.net.URLEncoder/encode
                                        (str "agent:" grantee) "UTF-8")
                                       "&limit=1000&include-total=false")]
                         (or (try (:hyperedges
                                   (rule-record-store/request! base "GET" path nil))
                                  (catch clojure.lang.ExceptionInfo _ nil))
                             []))))
                    (filter (fn [g]
                              (let [p (:hx/props g)
                                    grantee (:grant/grantee p)
                                    scope (:grant/scope p)]
                                (and (contains? (set grantees) grantee)
                                     (some #{act-kind} (:act-kinds scope))
                                     (every? #(true? (get scope %)) scope-flags)))))
                    (reduce (fn [by-id grant] (assoc by-id (:hx/id grant) grant)) {})
                    vals
                    vec)]
    (case (count grants)
      0 nil
      1 (:hx/id (first grants))
      (throw (ex-info "More than one grant covers this act"
                      {:reason :ambiguous-grant :field :act/stamp
                       :act-kind act-kind :caller caller})))))

(defn- provisional-grant-id
  "The one stored provisional-only withdrawal grant naming CALLER as grantee."
  [base caller]
  (or xiang-provisional-grant-id
      (matching-grant-id base caller :act/withdrawal
                         {:allow-wildcard? false
                          :scope-flags [:provisional-only]})))

(defn- offer-grant-id [base caller]
  (matching-grant-id base caller :offer/record
                     {:allow-wildcard? true :scope-flags [:own-acts-only]}))

(defn- promise-release-grant-id [base caller]
  (matching-grant-id base caller :promise/release
                     {:allow-wildcard? true :scope-flags [:own-acts-only]}))

(defn- pattern-card-stamp [caller]
  (act-stamp/stamp caller caller
                   (if (= "joe" caller)
                     {:operator true}
                     {:grant own-acts-grant-id})
                   :declared))

(defn- publish-pattern-card-write! [result]
  (let [{:keys [agent session]} (:seat result)]
    (pattern-card-provider/publish-card-result!
     agent session (:card-as-of result) (get-in result [:receipt :system-as-of])))
  result)

(defn handle-pattern-card-select
  "Mint a self-authored exact-seat pattern-card selection and publish its
   verified projection to the live prompt cache."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [author (pattern-card-author! payload)
              agent (or (:agent payload) (get payload "agent"))
              ;; Setting a card on another agent's seat is an act on another
              ;; party; like withdrawing one (Decision P10 (2)) it would need a
              ;; grant, which this route does not check. Joe may set any seat.
              _ (when-not (or (= (str agent) author) (= "joe" author))
                  (throw (ex-info "Pattern-card selection must be for the caller's own seat"
                                  {:reason :not-seat-owner :field :agent})))
              record {:kind :pattern-card/selection
                      :author author
                      :agent agent
                      :session (or (:session payload) (get payload "session"))
                      :pattern-id (or (:pattern-id payload) (get payload "pattern-id"))
                      :at (pattern-card-at payload)}
              request {:record record
                       :idempotency-key (pattern-card-idempotency-key payload)}
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              result (pattern-card-cli/write-selection!
                      base
                      request (act-harness/plain "route:futon3c.pattern-card/select")
                      (pattern-card-stamp author))
              selection (:record result)
              presentation-id (or (:presentation payload) (get payload "presentation"))
              presentation
              (or
               (when (string? presentation-id)
                 (try
                   (let [entry (rule-record-store/request!
                                base "GET"
                                (str "/api/alpha/evidence/"
                                     (java.net.URLEncoder/encode presentation-id "UTF-8")) nil)
                         body (let [b (:evidence/body entry)]
                                (if (string? b)
                                  (try (edn/read-string b) (catch Throwable _ nil))
                                  b))
                         field (fn [m k] (or (get m k) (get m (name k))))
                         results (field body :results)
                         entry-at (some-> (:evidence/at entry) str Instant/parse)
                         selection-at (Instant/parse (:at selection))]
                     (when (and (= "context-retrieval" (str (field body :event)))
                                (= (str agent) (str (:evidence/author entry)))
                                (= (str (:session selection))
                                   (str (:evidence/session-id entry)))
                                entry-at (.isBefore entry-at selection-at)
                                (sequential? results))
                       {:ref (:evidence/id entry)
                        :shown-pattern-ids
                        (into [] (keep #(some-> (field % :id) str)) results)}))
                   (catch Throwable _ nil)))
               {:shown-pattern-ids []})
              attestation
              (try
                (let [attester (:author selection)
                      pattern-id (:pattern-id selection)
                      ;; Library patterns have no proposal author, so the key
                      ;; is absent. Draft authorship awaits an authoritative
                      ;; registry.
                      record {:kind :pattern/attestation :schema 1
                              :pattern-id pattern-id :attester attester
                              :at (:at selection)
                              :use {:kind :pattern-card-selection
                                    :ref (:id selection)}
                              :presentation presentation
                              :disposition (attestation-record/disposition
                                            attester pattern-id presentation nil)
                              :act/stamp (:act/stamp selection)
                              :act/harness (:act/harness selection)}
                      written (attestation-record/write!
                               base record (str "attestation:" (:id selection)))]
                  {:written true :record (:record written)
                   :receipt (:receipt written)})
                (catch Throwable e
                  {:written false
                   :error (or (:reason (ex-data e)) :store-failure)}))]
          (json-response 200 (assoc (publish-pattern-card-write! result)
                                    :ok true :attestation attestation)))
        (catch clojure.lang.ExceptionInfo e (pattern-card-refusal e))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- normalize-offer-scope [scope]
  (if (map? scope)
    (cond-> scope
      (vector? (:act-kinds scope))
      (update :act-kinds #(mapv parse-keyword %)))
    scope))

(defn handle-offer
  "Mint an offer authored by CALLER on CALLER's exact seat. The grant is found
   live and the verified record is published to the cache-only prompt provider."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [caller (pattern-card-author! payload)
              supplied-agent (some-> (or (:agent payload) (get payload "agent")) str)
              _ (when (and supplied-agent (not= supplied-agent caller))
                  (throw (ex-info "Offer seat must belong to caller"
                                  {:reason :not-seat-owner :field :agent})))
              session (or (:session payload) (get payload "session"))
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              grant-id (or (offer-grant-id base caller)
                           (throw (ex-info "No grant covers offers by this caller"
                                           {:reason :no-grant :field :act/stamp})))
              raw-options (or (:options payload) (get payload "options"))
              options (when (vector? raw-options)
                        (mapv (fn [option]
                                 {:option/id (or (:id option) (get option "id"))
                                 :option/label (or (:label option) (get option "label"))
                                 :option/scope (normalize-offer-scope
                                                (or (:scope option)
                                                    (get option "scope")))})
                              raw-options))
              until (or (:until payload) (get payload "until"))
              record (cond-> {:kind :offer/record :author caller :addressee "joe"
                              :seat {:agent caller :session session}
                              :at (pattern-card-at payload) :options options}
                       until (assoc :until until))
              offer-request {:record record
                             :idempotency-key (pattern-card-idempotency-key payload)}
              stamp (act-stamp/stamp caller caller {:grant grant-id} :declared)
              result (offer-cli/write!
                      base offer-request
                      (act-harness/plain "route:futon3c.offer") stamp)]
          (json-response 200 (assoc (offer-provider/publish! result) :ok true)))
        (catch clojure.lang.ExceptionInfo e (pattern-card-refusal e))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(declare disclosure-refusal*)
(defn- disclosure-refusal [e]
  (if-let [store-status (let [st (:status (ex-data e))]
                          (when (and (integer? st) (or (= 429 st) (<= 500 st))) st))]
    ;; futon1b refused (e.g. capacity-exhausted): not a fault in the disclosure.
    (json-response 503 {:ok false :reason :store-unavailable
                        :store-status store-status})
    (disclosure-refusal* e)))

(defn- disclosure-refusal* [e]
  (let [reason (or (:reason (ex-data e)) (:refusal (ex-data e)) :invalid-disclosure)
        unavailable? (contains? #{:request-commission-missing
                                  :request-commission-hot-archive-disagreement
                                  :request-commission-digest-mismatch
                                  :request-text-unavailable} reason)
        status (cond
                 (= :invoke-job-missing reason) 404
                 (= :not-the-assignee reason) 403
                 (or unavailable? (contains? #{:orchestrator-unknown
                                               :orchestrator-ambiguous
                                               :idempotency-conflict} reason)) 409
                 :else 400)]
    (json-response status {:ok false
                           :reason (if unavailable? :request-text-unavailable reason)})))

(defn- disclosure-idempotency-key [record]
  (str "disclosure:"
       (UUID/nameUUIDFromBytes
        (.getBytes (pr-str (select-keys record
                                        [:author :source-job :unspecified :chosen
                                         :affects :inside-request]))
                   StandardCharsets/UTF_8))))

(defn- disclosure-edge [edge]
  {:evidence/id (:evidence-id edge)
   :evidence/body {:edge/id (:edge-id edge) :edge/kind (:kind edge)
                   :edge/from (:from edge) :edge/to (:to edge)}})

(defn- disclosure-source-edges [source-job]
  (->> (coordination-ledger/recent-mesh-edges 1000)
       (filter #(and (= source-job (:edge-id %))
                     (= :invoke (:kind %))))
       (mapv disclosure-edge)))

(defn- unique-disclosure-source-edge! [source-job]
  (let [edges (disclosure-source-edges source-job)]
    (when (empty? edges)
      (throw (ex-info "No invoke edge" {:reason :orchestrator-unknown})))
    (when (< 1 (count edges))
      (throw (ex-info "Ambiguous invoke edge"
                      {:reason :orchestrator-ambiguous})))
    (first edges)))

(defn handle-disclosure [request]
  (let [payload (parse-json-map (read-body request))]
    (cond
      (not (map? payload)) (json-response 400 {:ok false :reason :invalid-json})
      (or (contains? payload :at) (contains? payload "at"))
      (json-response 400 {:ok false :reason :caller-supplied-at})
      :else
      (try
        (let [caller (some-> (or (:caller payload) (get payload "caller")) str)
              source-job (some-> (or (:source-job payload)
                                     (get payload "source-job")) str)
              envelope (invoke-job-request-commission source-job)
              prompt (get-in envelope [:commission :prompt])
              _ (when-not (string? prompt)
                  (throw (ex-info "Invoke prompt unavailable"
                                  {:reason :request-text-unavailable})))
              edge (unique-disclosure-source-edge! source-job)
              affects-raw (or (:affects payload) (get payload "affects"))
              affects (when (map? affects-raw)
                        (cond-> {:kind (parse-keyword (or (:kind affects-raw)
                                                         (get affects-raw "kind")))
                                 :id (or (:id affects-raw) (get affects-raw "id"))}
                          (or (:path affects-raw) (get affects-raw "path"))
                          (assoc :path (or (:path affects-raw)
                                           (get affects-raw "path")))))
              record {:kind :disclosure/choice :schema 1 :author caller
                      :at (str (Instant/now)) :source-job source-job
                      :unspecified (or (:unspecified payload) (get payload "unspecified"))
                      :chosen (or (:chosen payload) (get payload "chosen"))
                      :affects affects
                      :inside-request {:basis :source-span
                                       :quote (or (:quote payload) (get payload "quote"))
                                       :text-sha256 (disclosure-record/sha256-text prompt)}
                      :act/stamp (act-stamp/stamp
                                  caller caller
                                  {:dispatch-edge (:evidence/id edge)} :declared)
                      :act/harness (act-harness/plain "route:futon3c.disclosure")}
              _ (disclosure-record/validate-against-source!
                 (assoc record :id "act:pending-mint") prompt [edge])
              result (disclosure-cli/write!
                      (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
                      record (disclosure-idempotency-key record))]
          (json-response 200 (assoc result :ok true)))
        (catch clojure.lang.ExceptionInfo e (disclosure-refusal e))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(declare evidence-entry!)

(defn- evidence-pattern-id [entry]
  (some-> (or (:pattern-id entry) (get-in entry [:evidence/body :selected])
              (get-in entry [:evidence/subject :ref/id]))
          str (str/replace #"^:" "")))

(defn- blocker-evidence! [base evidence-id]
  (try (evidence-entry! base evidence-id)
       (catch clojure.lang.ExceptionInfo e
         (if (= 404 (:status (ex-data e))) nil (throw e)))))

(defn- blocker-idempotency-key [record]
  (str "blocker-escalation:"
       (UUID/nameUUIDFromBytes
        ;; One escalation act per assignee/job. An exact replay reads that act;
        ;; changed content reaches the same key and is a typed conflict.
        (.getBytes (pr-str (select-keys record [:source-job :author]))
                   StandardCharsets/UTF_8))))

(defn- blocker-routing-job-id [act-id]
  (str "invoke-blocker-escalation-"
       (UUID/nameUUIDFromBytes (.getBytes (str act-id) StandardCharsets/UTF_8))))

(defn route-blocker-escalation!
  "Route BLOCKER once to its agent orchestrator; Joe remains on his own surface."
  [config blocker outcome]
  (if (= "joe" (:orchestrator blocker))
    {:status :joe-orchestrator-pending}
    (let [job-id (blocker-routing-job-id (:id blocker))
          existing (or (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])
                       (read-commission-archive job-id))]
      (if existing
        {:status :routed :job-id job-id :existing? true}
        (let [prompt (str (:blocker blocker) "\nPattern tried: " (:pattern-id blocker)
                          "\nPUR outcome: " outcome
                          "\nSource job: " (:source-job blocker))
              evidence-store (evidence-store-for-config config)
              created (create-invoke-job!
                       {:evidence-store evidence-store :requested-job-id job-id
                        :agent-id (:orchestrator blocker) :prompt prompt
                        :caller (:author blocker) :surface "bell"
                        :bellback-of (:source-job blocker) :mode :work})
              run-job #(run-invoke-job! {:job-id created
                                         :agent-id (:orchestrator blocker)
                                         :prompt prompt :caller (:author blocker)
                                         :surface "bell" :evidence-store evidence-store})]
          (.submit invoke-executor
                   ^Runnable #(record-bell-completion-delivery!
                               created (:author blocker) (run-job)))
          {:status :routed :job-id created :existing? false})))))

(defn handle-blocker-escalation [request config]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [caller (some-> (or (:caller payload) (get payload "caller")) str)
              source-job (some-> (or (:source-job payload)
                                     (get payload "source-job")) str)
              edge (unique-disclosure-source-edge! source-job)
              edge-body (:evidence/body edge)
              _ (when-not (= caller (:edge/to edge-body))
                  (throw (ex-info "Caller is not job assignee"
                                  {:reason :not-the-assignee})))
              psr-id (some-> (or (:psr-id payload) (get payload "psr-id")) str)
              pur-id (some-> (or (:pur-id payload) (get payload "pur-id")) str)
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              psr (blocker-evidence! base psr-id)
              pur (blocker-evidence! base pur-id)
              psr-pattern (some-> psr evidence-pattern-id)
              pur-pattern (some-> pur evidence-pattern-id)
              outcome (get-in pur [:evidence/body :outcome])
              outcome-name (some-> outcome str (str/replace #"^:" "") str/lower-case)
              valid? (and psr pur
                          (= :pattern-selection
                             (let [v (:evidence/type psr)]
                               (if (keyword? v) v (parse-keyword v))))
                          (= :pattern-outcome
                             (let [v (:evidence/type pur)]
                               (if (keyword? v) v (parse-keyword v))))
                          (= caller (:evidence/author psr) (:evidence/author pur))
                          (not (str/blank? psr-pattern)) (= psr-pattern pur-pattern)
                          ;; PUR outcomes are free-form (mostly nil or maps), so
                          ;; "not success" would pass a map describing a solve.
                          ;; Require an explicit failure token (DERIVE-2 item 18.1).
                          (string? outcome)
                          (contains? #{"failure" "failed" "blocked" "partial"}
                                     outcome-name))]
          (when-not valid?
            (throw (ex-info "Pattern unblock attempt is not established"
                            {:reason :pattern-unblock-untried})))
          (let [record {:kind :escalation/blocker :schema 1
                        :source-job source-job :author caller
                        :orchestrator (:edge/from edge-body)
                        :blocker (or (:blocker payload) (get payload "blocker"))
                        :at (str (Instant/now)) :psr-id psr-id :pur-id pur-id
                        :pattern-id psr-pattern
                        :act/stamp (act-stamp/stamp
                                    caller caller
                                    {:dispatch-edge (:evidence/id edge)} :declared)
                        :act/harness (act-harness/plain
                                      "route:futon3c.escalation.blocker")}
                _ (blocker-record/validate! (assoc record :id "act:pending-mint"))
                result (blocker-cli/write! base record
                                           (blocker-idempotency-key record))
                routing (route-blocker-escalation! config (:record result) outcome)]
            (json-response 200 (assoc result :ok true :routing routing))))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (if (= :pattern-unblock-untried reason)
              (json-response 422 {:ok false :reason reason})
              (disclosure-refusal e))))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- disclosure-withdrawal-routing-id [withdrawal-id]
  (disclosure-audit/routing-job-id withdrawal-id))

(defn route-disclosure-withdrawal!
  "Create one durable bell job for WITHDRAWAL. A replay sees the deterministic
   job id in the hot ledger or archive and never submits another turn."
  [config disclosure withdrawal]
  (let [job-id (disclosure-withdrawal-routing-id (:id withdrawal))
        existing (or (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])
                     (read-commission-archive job-id))]
    (if existing
      {:job-id job-id :existing? true}
      (let [prompt (str "Disclosure " (:id disclosure) " was withdrawn by its "
                        "orchestrator. Withdrawal: " (:id withdrawal)
                        ". Choice: " (:chosen disclosure)
                        ". Reason: " (:reason withdrawal))
            author (:author disclosure)
            caller (:author withdrawal)
            evidence-store (evidence-store-for-config config)
            created (create-invoke-job!
                     {:evidence-store evidence-store :requested-job-id job-id
                      :agent-id author :prompt prompt :caller caller :surface "bell"
                      :bellback-of (:source-job disclosure) :mode :brief})
            run-job (fn [] (run-invoke-job! {:job-id created :agent-id author
                                             :prompt prompt :caller caller
                                             :surface "bell"
                                             :evidence-store evidence-store}))]
        (try
          (.submit invoke-executor
                   ^Runnable
                   (fn [] (record-bell-completion-delivery!
                           created caller (run-job))))
          {:job-id created :existing? false}
          (catch Throwable e
            (finalize-invoke-job! created "failed" "invoke-submit-failed"
                                  (.getMessage e) {:ok false} nil)
            (throw e)))))))

(defn- withdrawal-record-from-edge [edge]
  (try (pattern-card-record/hyperedge->record edge)
       (catch clojure.lang.ExceptionInfo _ nil)))

(defn handle-disclosure-withdraw [request config]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [caller (some-> (or (:caller payload) (get payload "caller")) str)
              target (some-> (or (:target payload) (get payload "target")) str)
              reason (or (:reason payload) (get payload "reason"))
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              target-edge (disclosure-cli/read-act! base target)
              _ (when-not (= :disclosure/choice (:hx/type target-edge))
                  (throw (ex-info "Disclosure target not found"
                                  {:reason :unknown-disclosure})))
              disclosure (disclosure-record/hyperedge->record target-edge)
              edge (unique-disclosure-source-edge! (:source-job disclosure))
              edges [edge]
              record {:kind :act/withdrawal :author caller :target target
                      :status :effective :basis {:kind :dispatch-edge}
                      :reason reason :at (str (Instant/now))
                      :act/stamp (act-stamp/stamp
                                  caller caller
                                  {:dispatch-edge (:evidence/id edge)} :declared)
                      :act/harness (act-harness/plain
                                    "route:futon3c.disclosure/withdraw")}
              _ (disclosure-record/validate-withdrawal-against-source!
                 (assoc record :id "act:pending-mint") disclosure edges)
              prior (keep withdrawal-record-from-edge
                          (disclosure-cli/withdrawals-for! base target))
              same (some #(when (and (= caller (:author %))
                                     (= reason (:reason %))) %) prior)
              _ (when (and (seq prior) (nil? same))
                  (throw (ex-info "Disclosure was already withdrawn"
                                  {:reason :already-withdrawn})))
              result (if same
                       {:receipt {:ok true :hx/id (:id same) :existing? true
                                  :verified? true}
                        :record same}
                       (disclosure-cli/write-withdrawal!
                        base record (str "disclosure-withdrawal:" target ":" caller ":"
                                         (disclosure-record/sha256-text reason))))
              routing (try
                        (route-disclosure-withdrawal!
                         config disclosure (:record result))
                        (catch Throwable e {:error (.getMessage e)}))]
          (json-response 200
                         (merge result {:ok true
                                        :routed (boolean (:job-id routing))
                                        :routing-job-id (:job-id routing)}
                                (when-let [error (:error routing)]
                                  {:routing-error error}))))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (or (:reason (ex-data e)) :invalid-withdrawal)
                status (case reason
                         :unknown-disclosure 404
                         :not-the-orchestrator 403
                         (:orchestrator-unknown :orchestrator-ambiguous
                          :already-withdrawn) 409
                         400)]
            (json-response status
                           (cond-> {:ok false :reason reason}
                             (= :not-the-orchestrator reason)
                             (assoc :message
                                    "Only the source job's orchestrator may withdraw; author self-withdrawal is out of scope.")))))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn disclosure-audit-job [job-id]
  (or (get-in (ensure-invoke-jobs-ledger!) [:jobs (str job-id)])
      (some-> (read-commission-archive job-id)
              :job-join
              (assoc :job-id (str job-id)))))

(defn disclosure-audit-routing-job [job-id]
  (when-let [job (disclosure-audit-job job-id)]
    (select-keys job [:job-id :agent-id :bellback-of :state])))

(defn- audit-list-hyperedges [base type endpoint]
  (:hyperedges
   (rule-record-store/request!
    base "GET"
    (str "/api/alpha/hyperedges?type="
         (java.net.URLEncoder/encode (subs (str type) 1) "UTF-8")
         "&end=" (java.net.URLEncoder/encode endpoint "UTF-8")
         "&limit=1000&include-total=false") nil)))

(defn- cited-act-ids [text]
  (vec (distinct (re-seq #"(?<![A-Za-z0-9:_-])act:[A-Za-z0-9][A-Za-z0-9:_-]*"
                         (str text)))))

(defn- evidence-all-pages!
  "GET BASE-PATH (an evidence LIST path with its filters and limit) and follow
   cursors to exhaustion. A page cap or a malformed or repeated cursor is a
   typed :truncated-input refusal, never a silently short population."
  [base base-path]
  (let [enc #(java.net.URLEncoder/encode (str %) "UTF-8")]
    (loop [path base-path pages 0 rows [] seen #{}]
      (let [response (rule-record-store/request! base "GET" path nil)
            rows (into rows (:entries response))
            cursor (:next-cursor response)]
        (cond
          (nil? cursor) rows
          (or (>= (inc pages) 20) (contains? seen cursor)
              (not (string? (:at cursor))) (not (string? (:id cursor))))
          (throw (ex-info "Evidence population exceeded its page cap"
                          {:reason :truncated-input :rows (count rows)}))
          :else (recur (str base-path "&cursor-at=" (enc (:at cursor))
                            "&cursor-id=" (enc (:id cursor)))
                       (inc pages) rows (conj seen cursor)))))))

(defn- job-negation-interpretations!
  "Stored interpretation/negation entries whose bound source jobs include JOB-ID."
  [base job-id]
  (->> (evidence-all-pages!
        base (str "/api/alpha/evidence?tags=negation&type="
                  (java.net.URLEncoder/encode "interpretation/negation" "UTF-8")
                  "&limit=1000"))
       (filter #(some #{(str job-id)}
                      (map str (get-in % [:evidence/body :source-jobs]))))
       vec))

(defn- negation-declines! [base]
  (evidence-all-pages!
   base (str "/api/alpha/evidence?tags=negation&type="
             (java.net.URLEncoder/encode "interpretation/negation-decline" "UTF-8")
             "&limit=1000")))

(defn read-disclosure-audit-inputs [job-id]
  (let [base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
        job (disclosure-audit-job job-id)]
    (when-not job
      (throw (ex-info "Invoke job not found" {:reason :unknown-job})))
    (let [report-text (or (:result job) "")
          disclosure-edges (audit-list-hyperedges base :disclosure/choice
                                                  (str "job:" job-id))
          disclosures (mapv disclosure-record/hyperedge->record disclosure-edges)
          withdrawal-edges (vec (mapcat #(audit-list-hyperedges
                                          base :act/withdrawal (:id %))
                                        disclosures))
          withdrawals (into [] (keep withdrawal-record-from-edge) withdrawal-edges)
          ;; P12-5-2 stores 象's negation readings as interpretation/negation
          ;; evidence bound to their source jobs (DERIVE-2 item 16).
          interpretations (job-negation-interpretations! base job-id)
          interpretation-ids (set (map :evidence/id interpretations))
          declines (->> (negation-declines! base)
                        (filter #(contains? interpretation-ids
                                            (get-in % [:evidence/body
                                                       :interpretation-id])))
                        vec)
          routing-jobs (into []
                             (keep (comp disclosure-audit-routing-job
                                         disclosure-audit/routing-job-id :id))
                             withdrawals)
          citations (cited-act-ids report-text)
          cited-stored (keep (fn [id]
                               (when (disclosure-cli/read-act! base id) id))
                             citations)
          stored-act-ids (vec (distinct
                               (concat (map :id disclosures)
                                       (map :id withdrawals) cited-stored)))]
      {:job job-id :report-text report-text :disclosures disclosures
       :withdrawals withdrawals :interpretations interpretations :declines declines
       :routing-jobs routing-jobs :stored-act-ids stored-act-ids
       :basis {:rows {:disclosures (count disclosures)
                      :withdrawals (count withdrawals)
                      :interpretations (count interpretations)
                      :declines (count declines)
                      :routing-jobs (count routing-jobs)
                      :stored-acts (count stored-act-ids)}
               :report-text-available? (contains? job :result)
               :negation-check {:run? true
                                :source {:type :interpretation/negation
                                         :tags [:negation]
                                         :filter {:source-jobs job-id}}}
               :read-at (str (Instant/now))}})))

(defn handle-disclosure-audit [request]
  (let [job-id (get (parse-query-params request) "job")]
    (if (str/blank? job-id)
      (json-response 400 {:ok false :reason :missing-job})
      (try
        (let [inputs (read-disclosure-audit-inputs job-id)]
          (json-response 200 (assoc (disclosure-audit/audit inputs)
                                    :ok true :basis (:basis inputs))))
        (catch clojure.lang.ExceptionInfo e
          (if (= :unknown-job (:reason (ex-data e)))
            (json-response 404 {:ok false :reason :unknown-job})
            (json-response 500 {:ok false :reason :store-failure
                                :message (.getMessage e)})))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- evidence-entry! [base evidence-id]
  (rule-record-store/request!
   base "GET" (str "/api/alpha/evidence/"
                   (java.net.URLEncoder/encode (str evidence-id) "UTF-8")) nil))

(defn- predecessor-delivery-job-id [entry]
  (let [origin (:evidence/origin entry)
        body (:evidence/body entry)]
    (some-> (or (:job-id origin) (get origin "job-id")
                (:source-id origin) (get origin "source-id")
                (:delivery-job-id body) (get body "delivery-job-id"))
            str)))

(defn- assistant-chat-turn? [entry session]
  (let [body (:evidence/body entry)]
    (and (= session (:evidence/session-id entry))
         (= "chat-turn" (str (:event body)))
         (= "assistant" (str (:role body))))))

(defn- previous-agent-turn!
  "Walk the evidence reply chain past auxiliary rows such as turn-commits."
  [base operator]
  (loop [evidence-id (:evidence/in-reply-to operator) depth 0]
    (when (and evidence-id (< depth 20))
      (let [entry (evidence-entry! base evidence-id)]
        (if (assistant-chat-turn? entry (:evidence/session-id operator))
          entry
          (recur (:evidence/in-reply-to entry) (inc depth)))))))

(def ^:dynamic *woken-history-request!*
  (fn [base method path body]
    (rule-record-store/request! base method path body)))

(defn- woken-history!
  "The promise/woken rows for PARK-ID from its bounded operational chain.
   History edges do not carry session ids; the caller already has the exact
   park/promise id stamped on the resumed predecessor."
  [base park-id]
  (let [enc #(java.net.URLEncoder/encode (str %) "UTF-8")
        response (*woken-history-request!*
                  base "GET"
                  (str "/api/alpha/hyperedges?type=" (enc "promise/history-event")
                       "&end=" (enc park-id) "&limit=1000&include-total=false") nil)
        edges (vec (:hyperedges response))]
    ;; futon1b's indexed type+end path has no usable cursor. A full window is
    ;; not proof of exhaustion, so refuse instead of returning a short chain.
    (when (or (>= (count edges) 1000) (:truncated response) (:partial? response)
              (:incomplete response) (:next-cursor response))
      (throw (ex-info "Promise woken history exceeded its bounded read"
                      {:reason :truncated-input :source :promise-woken-history
                       :park-id park-id :rows (count edges)})))
    (->> edges
         (map promise-log/hyperedge->entry)
         (filter #(= :promise/woken (:evidence/type %)))
         vec)))

(defn standing-disclosures-for-job
  "Read JOB-ID's disclosure audit population and return standing choices."
  [job-id]
  (->> (read-disclosure-audit-inputs job-id)
       disclosure-audit/audit
       :disclosures
       (filter #(= :standing (:status %)))
       vec))

(defn read-operator-turn-source-jobs
  "Read an operator turn and its structured predecessor, then resolve source
   jobs and their standing disclosures. Every remote store operation is GET."
  [evidence-id]
  (let [base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
        operator (evidence-entry! base evidence-id)
        previous (previous-agent-turn! base operator)
        _ (when-not (and operator previous)
            (throw (ex-info "Operator turn or predecessor not found"
                            {:reason :turn-chain-not-found})))
        delivery-id (predecessor-delivery-job-id previous)
        delivery-job (when delivery-id (disclosure-audit-job delivery-id))
        previous (cond-> previous
                   (:bellback-of delivery-job)
                   (assoc :bellback-of (:bellback-of delivery-job)))
        park-id (let [source-ref (get-in previous [:evidence/harness :source-ref])]
                  (when (or (= "parked-resume"
                               (some-> previous :evidence/origin :actor str))
                            (some-> source-ref str (str/starts-with? "park-")))
                    (str (or (get-in previous [:evidence/origin :source-id])
                             source-ref))))
        history (if park-id (woken-history! base park-id) [])
        resolved (operator-turn-source/source-jobs-for-turn
                  (assoc operator :chain/previous-agent-id (:evidence/id previous))
                  previous history)
        disclosures (vec
                     (mapcat (fn [job-id]
                               (map #(assoc % :source-job job-id)
                                    (standing-disclosures-for-job job-id)))
                             (:source-jobs resolved)))]
    (assoc resolved :evidence-id evidence-id :disclosures disclosures)))

(defn handle-operator-turn-source-jobs [request]
  (let [evidence-id (get (parse-query-params request) "evidence")]
    (if (str/blank? evidence-id)
      (json-response 400 {:ok false :reason :missing-evidence})
      (try
        (json-response 200 (assoc (read-operator-turn-source-jobs evidence-id)
                                  :ok true))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (or (:reason (ex-data e)) :store-failure)]
            (json-response (case reason :turn-chain-not-found 404
                             :truncated-input 409 500)
                           {:ok false :reason reason})))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- negation-interpretation-id [operator-evidence-id fragment-id]
  (str "interpretation-negation:"
       (UUID/nameUUIDFromBytes
        (.getBytes (str operator-evidence-id "\u0000" fragment-id)
                   StandardCharsets/UTF_8))))

(defn- interpretation-identity [entry]
  (select-keys entry [:evidence/id :evidence/type :evidence/claim-type
                      :evidence/subject :evidence/author :evidence/in-reply-to
                      :evidence/session-id :evidence/tags :evidence/body]))

(defn- existing-evidence! [base evidence-id]
  (try
    (evidence-entry! base evidence-id)
    (catch clojure.lang.ExceptionInfo e
      (if (= 404 (:status (ex-data e))) nil (throw e)))))

(defn- write-negation-interpretation! [base entry]
  (if-let [stored (existing-evidence! base (:evidence/id entry))]
    (if (= (interpretation-identity entry) (interpretation-identity stored))
      {:entry stored :existing? true}
      (throw (ex-info "Negation interpretation idempotency conflict"
                      {:reason :idempotency-conflict})))
    (do
      (rule-record-store/request! base "POST" "/api/alpha/evidence" entry)
      (let [stored (evidence-entry! base (:evidence/id entry))]
        (when-not (= (interpretation-identity entry)
                     (interpretation-identity stored))
          (throw (ex-info "Negation interpretation readback mismatch"
                          {:reason :store-failure})))
        {:entry stored :existing? false}))))

(defn- negation-routing-id [interpretation-id]
  (str "interpretation-negation-routing:"
       (UUID/nameUUIDFromBytes
        (.getBytes (str interpretation-id) StandardCharsets/UTF_8))))

(defn- negation-routing-job-id [interpretation-id]
  (str "invoke-negation-routing-"
       (UUID/nameUUIDFromBytes
        (.getBytes (str interpretation-id) StandardCharsets/UTF_8))))

(defn route-negation-reading!
  "Route a resolved immutable INTERPRETATION to its job's agent orchestrator.
   The job id derives from the interpretation id, so retry cannot make a second
   bell. Joe's own confirmation is deliberately left for P12-5-7."
  [config disclosure interpretation orchestrator]
  (if (= "joe" orchestrator)
    {:status :joe-orchestrator-pending}
    (let [interpretation-id (:evidence/id interpretation)
          job-id (negation-routing-job-id interpretation-id)
          existing (or (get-in (ensure-invoke-jobs-ledger!) [:jobs job-id])
                       (read-commission-archive job-id))]
      (if existing
        {:status :routed :job-id job-id :existing? true}
        (let [fragment (get-in interpretation [:evidence/body :fragment-text])
              target (:id disclosure)
              reason (str "Joe's negation: " fragment)
              withdrawal-body {:caller orchestrator :target target :reason reason}
              decline-body {:caller orchestrator :interpretation-id interpretation-id
                            :reason "Joe's negation is not accepted"}
              prompt (str "Joe said verbatim: " (pr-str fragment) "\n"
                          "Disclosure " target ": " (:chosen disclosure) "\n"
                          "Interpretation: " interpretation-id "\n"
                          "To withdraw it, POST /api/alpha/disclosure/withdraw with exactly:\n"
                          (json/generate-string withdrawal-body) "\n"
                          "To decline, POST /api/alpha/interpretation/negation/decline "
                          "with exactly:\n" (json/generate-string decline-body))
              evidence-store (evidence-store-for-config config)
              created (create-invoke-job!
                       {:evidence-store evidence-store :requested-job-id job-id
                        :agent-id orchestrator :prompt prompt :caller "xiang"
                        :surface "bell" :bellback-of (:source-job disclosure)
                        :mode :work})
              run-job (fn [] (run-invoke-job!
                              {:job-id created :agent-id orchestrator :prompt prompt
                               :caller "xiang" :surface "bell"
                               :evidence-store evidence-store}))]
          (.submit invoke-executor
                   ^Runnable
                   (fn [] (record-bell-completion-delivery!
                           created "xiang" (run-job))))
          {:status :routed :job-id created :existing? false})))))

(defn- write-negation-routing! [base interpretation routing]
  (let [interpretation-id (:evidence/id interpretation)
        entry (origin/stamp
               {:evidence/id (negation-routing-id interpretation-id)
                :evidence/type :interpretation/negation-routing
                :evidence/claim-type :observation
                :evidence/subject {:ref/type :evidence :ref/id interpretation-id}
                :evidence/author "futon3c/negation-route"
                :evidence/in-reply-to interpretation-id
                :evidence/session-id (:evidence/session-id interpretation)
                :evidence/at (str (Instant/now))
                :evidence/tags [:interpretation :negation :routing]
                :evidence/body routing}
               (origin/harness "negation-routing" interpretation-id)
               "futon3c.transport.http")]
    (write-negation-interpretation! base entry)))

(defn- route-new-negation! [config base interpretation]
  (let [resolution (get-in interpretation [:evidence/body :resolution])]
    (when (contains? #{:explicit-id :single-standing} resolution)
      (let [target (get-in interpretation [:evidence/body :target])
            target-edge (disclosure-cli/read-act! base target)
            disclosure (disclosure-record/hyperedge->record target-edge)
            routing
            (try
              (let [edge (unique-disclosure-source-edge! (:source-job disclosure))
                    orchestrator (get-in edge [:evidence/body :edge/from])]
                (assoc (route-negation-reading!
                        config disclosure interpretation orchestrator)
                       :orchestrator orchestrator))
              (catch clojure.lang.ExceptionInfo e
                (let [reason (:reason (ex-data e))]
                  (if (contains? #{:orchestrator-unknown :orchestrator-ambiguous} reason)
                    {:status reason}
                    (throw e)))))]
        (:entry (write-negation-routing!
                 base interpretation
                 (assoc routing :target target
                        :source-job (:source-job disclosure))))))))

(defn handle-negation-interpretation [request config]
  (let [body (parse-json-map (read-body request))
        required [:caller :operator-evidence-id :fragment-id :fragment-text
                  :analysis-version]
        missing (some #(when (or (nil? (get body %))
                                 (and (string? (get body %))
                                      (str/blank? (get body %)))) %)
                      required)]
    (cond
      (nil? body)
      (json-response 400 {:ok false :reason :invalid-json})

      missing
      (json-response 400 {:ok false :reason :missing-field :field missing})

      (not= "xiang" (str (:caller body)))
      (json-response 403 {:ok false :reason :not-interpreter})

      :else
      (try
        (let [base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              operator (evidence-entry! base (:operator-evidence-id body))
              origin-kind (some-> operator :evidence/origin :kind name)
              _ (when-not (= "operator" origin-kind)
                  (throw (ex-info "Evidence is not an operator turn"
                                  {:reason :not-operator-turn})))
              ;; DERIVE-2 item 16.1: a turn with no preceding agent turn has no
              ;; source job; it is stored as :target-unresolved, not refused.
              source (try (read-operator-turn-source-jobs (:operator-evidence-id body))
                          (catch clojure.lang.ExceptionInfo e
                            (if (= :turn-chain-not-found (:reason (ex-data e)))
                              {:source-jobs [] :basis :no-agent-turn :disclosures []}
                              (throw e))))
              resolution (negation-interpretation/resolve-negation-target
                          (select-keys body [:fragment-id :fragment-text :target])
                          (:disclosures source))
              id (negation-interpretation-id (:operator-evidence-id body)
                                             (:fragment-id body))
              interpretation-body
              (cond-> {:source-jobs (:source-jobs source)
                       :basis (:basis source)
                       :resolution (:resolution resolution)
                       :intent :withdraw
                       :fragment-id (:fragment-id body)
                       :fragment-text (:fragment-text body)
                       :analysis-version (:analysis-version body)}
                (:target resolution) (assoc :target (:target resolution))
                (:candidates resolution) (assoc :candidates (:candidates resolution)))
              entry (origin/stamp
                     {:evidence/id id
                      :evidence/type :interpretation/negation
                      :evidence/claim-type :interpretation
                      :evidence/subject {:ref/type :evidence
                                         :ref/id (:operator-evidence-id body)}
                      :evidence/author "xiang"
                      :evidence/in-reply-to (:operator-evidence-id body)
                      :evidence/session-id (:evidence/session-id operator)
                      :evidence/at (str (Instant/now))
                      :evidence/tags [:interpretation :negation]
                      :evidence/body interpretation-body}
                     (origin/harness "negation-interpretation"
                                     (:operator-evidence-id body))
                     "futon3c.transport.http")
              result (write-negation-interpretation! base entry)
              ;; A replay routes when no routing record exists: the process can
              ;; stop between the two writes. The bell id is derived from the
              ;; interpretation id, so this never bells twice.
              routing (or (when (:existing? result)
                            (existing-evidence!
                             base (negation-routing-id (:evidence/id (:entry result)))))
                          (route-new-negation! config base (:entry result)))]
          (json-response (if (:existing? result) 200 201)
                         {:ok true :existing? (:existing? result)
                          :entry (:entry result)
                          :routing (some-> routing :evidence/body)}))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (json-response (case reason
                             :not-operator-turn 403
                             :idempotency-conflict 409
                             :turn-chain-not-found 409
                             :truncated-input 409
                             500)
                           {:ok false :reason reason})))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- negation-decline-id [interpretation-id]
  (str "interpretation-negation-decline:"
       (UUID/nameUUIDFromBytes
        (.getBytes (str interpretation-id) StandardCharsets/UTF_8))))

(defn- effective-disclosure-withdrawal? [base target]
  (some (fn [edge]
          (let [record (withdrawal-record-from-edge edge)]
            (= :effective (or (:status record) (get-in edge [:hx/props :status])))))
        (audit-list-hyperedges base :act/withdrawal target)))

(defn handle-negation-decline [request]
  (let [body (parse-json-map (read-body request))
        caller (some-> (:caller body) str)
        interpretation-id (some-> (:interpretation-id body) str)
        reason (:reason body)]
    (cond
      (not (map? body)) (json-response 400 {:ok false :reason :invalid-json})
      (or (str/blank? caller) (str/blank? interpretation-id))
      (json-response 400 {:ok false :reason :missing-field})
      (or (not (string? reason)) (str/blank? reason))
      (json-response 400 {:ok false :reason :blank-reason})
      :else
      (try
        (let [base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              interpretation (or (existing-evidence! base interpretation-id)
                                 (throw (ex-info "Unknown negation interpretation"
                                                 {:reason :unknown-interpretation})))
              routing-id (negation-routing-id interpretation-id)
              routing-entry (or (existing-evidence! base routing-id)
                                (throw (ex-info "Unknown negation routing"
                                                {:reason :unknown-routing})))
              routing (:evidence/body routing-entry)
              _ (when-not (and (= :routed (:status routing))
                               (= caller (:orchestrator routing)))
                  (throw (ex-info "Caller is not the routed orchestrator"
                                  {:reason :not-orchestrator})))
              target (:target routing)
              _ (when (effective-disclosure-withdrawal? base target)
                  (throw (ex-info "Disclosure already withdrawn"
                                  {:reason :already-withdrawn})))
              entry (origin/stamp
                     {:evidence/id (negation-decline-id interpretation-id)
                      :evidence/type :interpretation/negation-decline
                      :evidence/claim-type :observation
                      :evidence/subject {:ref/type :evidence :ref/id interpretation-id}
                      :evidence/author caller
                      :evidence/in-reply-to interpretation-id
                      :evidence/session-id (:evidence/session-id interpretation)
                      :evidence/at (str (Instant/now))
                      :evidence/tags [:interpretation :negation :decline]
                      :evidence/body {:interpretation-id interpretation-id
                                      :target target
                                      :source-job (:source-job routing)
                                      :reason reason}}
                     (origin/harness "negation-decline" interpretation-id)
                     "futon3c.transport.http")
              result (write-negation-interpretation! base entry)]
          (json-response (if (:existing? result) 200 201)
                         {:ok true :existing? (:existing? result)
                          :entry (:entry result)}))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (json-response (case reason
                             (:unknown-interpretation :unknown-routing) 404
                             :not-orchestrator 403
                             (:already-withdrawn :idempotency-conflict) 409
                             500)
                           {:ok false :reason reason})))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- promise-creation [inputs promise-id]
  (some (fn [row]
          (when (and (contains? obligations/creation-types (:evidence/type row))
                     (= promise-id (or (get-in row [:evidence/body :history/promise-id])
                                       (get-in row [:evidence/body :id])
                                       (get-in row [:evidence/body :followup-id]))))
            (try (:record (promise-history/payload row))
                 (catch Throwable _ nil))))
        (:promise-history inputs)))

(defn- release-refusal [status reason]
  (json-response status {:ok false :reason reason}))

(defn handle-promise-release [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (release-refusal 400 :invalid-json)
      (try
        (let [caller (some-> (or (:caller payload) (get payload "caller")) str)
              promise-id (some-> (or (:promise-id payload) (get payload "promise-id")) str)
              role (some-> (or (:role payload) (get payload "role")) name keyword)
              ;; A release takes effect now. A caller-chosen time could place an
              ;; abandonment before the deadline and hide that the debt lapsed.
              _ (when (or (contains? payload :at) (contains? payload "at"))
                  (throw (ex-info "Release time is set by the server"
                                  {:reason :caller-supplied-at})))
              at-instant (Instant/now)
              _ (when-not (and (not (str/blank? caller)) (not (str/blank? promise-id))
                               (contains? #{:creditor :debtor} role))
                  (throw (ex-info "Invalid promise release" {:reason :invalid-request})))
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              read-at (str (Instant/now))
              inputs (obligations-reader/read-inputs base caller read-at :current)
              rec (or (promise-creation inputs promise-id)
                      (throw (ex-info "Unknown promise" {:reason :unknown-promise})))
              debtor (some-> (:agent rec) str)
              creditor (some-> (:beneficiary rec) str)
              party (if (= :debtor role) debtor creditor)
              _ (when-not (= caller party)
                  (throw (ex-info "Caller is not the named promise party"
                                  {:reason :not-a-party})))
              projection (obligations/obligations-as-of inputs debtor read-at)
              incomplete? (some #(and (= promise-id (:obligation/id %))
                                      (not= :no-beneficiary (:reason %)))
                                (:incomplete projection))
              closed (some #(when (= promise-id (:obligation/id %)) %) (:ignored projection))
              _ (when incomplete?
                  (throw (ex-info "Promise history is incomplete"
                                  {:reason :incomplete-promise})))
              _ (when (and closed (contains? #{:completed :completed-late :released :abandoned}
                                             (:status closed)))
                  (throw (ex-info "Promise is already closed" {:reason :already-closed})))
              grant-id (or (promise-release-grant-id base caller)
                           (throw (ex-info "No grant covers promise release"
                                           {:reason :no-grant})))
              stamp (act-stamp/stamp caller caller {:grant grant-id} :declared)
              eid (promise-history/record!
                   :promise/released rec (.toEpochMilli at-instant)
                   {:release/basis :explicit :release/role role :release/by caller
                    :act/stamp stamp})
              _ (when-not (and (string? eid) (promise-history/await-writes! 5000))
                  (throw (ex-info "Promise release write was not acknowledged"
                                  {:reason :store-failure})))
              stored (promise-log/get-entry eid)
              body (:evidence/body stored)]
          (when-not (and (= eid (:evidence/id stored))
                         (= :promise/released (:evidence/type stored))
                         (= :explicit (:release/basis body))
                         (= role (:release/role body))
                         (= caller (:release/by body))
                         (= stamp (:act/stamp body)))
            (throw (ex-info "Promise release readback mismatch" {:reason :store-failure})))
          (json-response 200 {:ok true :evidence-id eid :promise-id promise-id
                              :status (if (= :creditor role) :released :abandoned)}))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (release-refusal (case reason
                               :unknown-promise 404
                               (:not-a-party :no-grant) 403
                               (:already-closed :incomplete-promise) 409
                               (:store-timeout :store-failure) 504
                               400)
                             reason)))
        (catch Throwable _ (release-refusal 500 :store-failure))))))

(defn- evidence-body-map [entry]
  (let [body (:evidence/body entry)]
    (if (string? body) (try (clojure.edn/read-string body) (catch Throwable _ nil)) body)))

(defn- operator-acceptance-evidence! [base evidence-id agent session text]
  (let [entry (try (rule-record-store/request!
                    base "GET" (str "/api/alpha/evidence/"
                                    (java.net.URLEncoder/encode (str evidence-id) "UTF-8")) nil)
                   (catch Throwable _ nil))
        body (evidence-body-map entry)
        registered-session (some-> (reg/get-agent (str agent)) :agent/session-id str)
        field (fn [m k] (or (get m k) (get m (name k))))]
    (when-not (and entry (= "joe" (:evidence/author entry))
                   (= (str session) registered-session)
                   (= (str session) (str (:evidence/session-id entry)))
                   (= "chat-turn" (str (field body :event)))
                   (= "user" (str (field body :role)))
                   (= (str/trim (str text)) (str/trim (str (field body :text))))
                   ;; Allowlist, not "not harness": park resumes are stored with
                   ;; author "joe" and origin kind harness, and other kinds may exist.
                   (= "operator" (some-> (get-in entry [:evidence/origin :kind]) name)))
      (throw (ex-info "Evidence is not Joe's operator turn for this exact seat"
                      {:reason :evidence-not-operator-turn :field :evidence-id})))
    entry))

(defn- reply-offer!
  "Mint the offer an agent made in prose: the asking paragraphs (🈸, or any
   paragraph ending a sentence with `?`) of the reply that ACCEPTANCE (Joe's
   turn) answers, read from its :evidence/in-reply-to. Nil unless that reply
   is this seat's assistant turn, has an asking paragraph, and the
   agent holds an offer grant. Keyed to the reply, so it is minted once."
  [base acceptance agent session]
  (let [reply-id (:evidence/in-reply-to acceptance)
        reply (when reply-id
                (try (rule-record-store/request!
                      base "GET" (str "/api/alpha/evidence/"
                                      (java.net.URLEncoder/encode (str reply-id) "UTF-8")) nil)
                     (catch Throwable _ nil)))
        body (evidence-body-map reply)
        field (fn [m k] (or (get m k) (get m (name k))))]
    (when (and reply
               (= (str agent) (str (:evidence/author reply)))
               (= (str session) (str (:evidence/session-id reply)))
               (= "chat-turn" (str (field body :event)))
               (= "assistant" (str (field body :role))))
      (when-let [record (agreement-record/reply-offer-record
                         (assoc reply :evidence/body body) (str agent) (str session))]
        (when-let [grant-id (offer-grant-id base (str agent))]
          (:record (offer-cli/write!
                    base {:record record :idempotency-key (str "reply-ask:" reply-id)}
                    (act-harness/plain "route:futon3c.agreement-reply-ask")
                    (act-stamp/stamp (str agent) (str agent) {:grant grant-id} :declared))))))))

(defn- list-hyperedges! [base type endpoint]
  (:hyperedges
   (rule-record-store/request!
    base "GET" (str "/api/alpha/hyperedges?type="
                    (java.net.URLEncoder/encode (subs (str type) 1) "UTF-8")
                    "&end=" (java.net.URLEncoder/encode endpoint "UTF-8")
                    "&limit=1000&include-total=false") nil)))

(declare required-pattern-card-field!)

(defn- publish-agreement-notice!
  [agent session evidence-id kind fields]
  (turn-notice/publish!
   (merge {:agent agent :session session :notice-id (str evidence-id) :kind kind}
          fields)))

(defn- agreement-refusal-id [evidence-id]
  (str "agreement-refusal:"
       (UUID/nameUUIDFromBytes (.getBytes (str evidence-id) StandardCharsets/UTF_8))))

(defn- record-agreement-refusal!
  [base {:keys [agent session text evidence-id parsed reason candidates ambiguous?]}]
  (let [id (agreement-refusal-id evidence-id)
        type (if ambiguous? :agreement/ambiguous :agreement/refused)
        body (cond-> {:acceptance-evidence evidence-id :text text :reason reason
                      :offer-id (:offer-id parsed) :option-id (:option-id parsed)
                      :agent agent :session session}
               ambiguous? (assoc :candidates candidates))
        entry (origin/stamp
               {:evidence/id id :evidence/type type :evidence/claim-type :observation
                :evidence/subject {:ref/type :evidence :ref/id evidence-id}
                :evidence/author "futon3c/agreement-route"
                :evidence/in-reply-to evidence-id :evidence/session-id session
                :evidence/at (str (Instant/now)) :evidence/tags [:agreement]
                :evidence/body body}
               (origin/harness "agreement-route" evidence-id)
               "futon3c.transport.http")]
    (try
      (let [receipt (rule-record-store/request! base "POST" "/api/alpha/evidence" entry)]
        (if (:ok receipt) {:recorded true :record-id id}
            {:recorded false :record-id nil}))
      (catch clojure.lang.ExceptionInfo e
        (if (= 409 (:status (ex-data e)))
          (try
            (let [stored (rule-record-store/request!
                          base "GET" (str "/api/alpha/evidence/"
                                          (java.net.URLEncoder/encode id "UTF-8")) nil)]
              (if (and (= id (:evidence/id stored)) (= type (:evidence/type stored))
                       (= evidence-id (get-in stored [:evidence/body :acceptance-evidence])))
                {:recorded true :record-id id}
                {:recorded false :record-id nil}))
            (catch Throwable _ {:recorded false :record-id nil}))
          {:recorded false :record-id nil}))
      (catch Throwable _ {:recorded false :record-id nil}))))

(defn- grant-bearing-option? [option]
  (let [scope (:option/scope option)]
    (and (:grant-until scope)
         (or (seq (:act-kinds scope)) (seq (:rule-ids scope))))))

(defn- agreement-grant-record [offer option agreement]
  (let [scope (:option/scope option)]
    {:grant/grantor "joe"
     :grant/grantee (:author offer)
     :grant/basis :explicit
     :grant/scope (cond-> {:description (:option/label option)
                           :own-acts-only true}
                    (seq (:act-kinds scope)) (assoc :act-kinds (:act-kinds scope))
                    (seq (:rule-ids scope)) (assoc :rule-ids (:rule-ids scope)))
     :grant/interval {:from (:agreement/at agreement)
                      :until (:grant-until scope)}
     :grant/source {:kind :agreement :offer (:id offer)
                    :agreement (:id agreement)}}))

(defn- agreement-grant-outcome
  [base offer option agreement existing-grant-edges]
  (if-not (grant-bearing-option? option)
    {:grant nil :grant-reason "agreement-only"}
    (let [until (get-in option [:option/scope :grant-until])
          existing (some #(when (= (:id agreement)
                                   (get-in % [:hx/props :grant/source :agreement])) %)
                         existing-grant-edges)]
      (if existing
        {:grant {:id (:hx/id existing) :until until}}
        (try
          (let [record (agreement-grant-record offer option agreement)
                receipt (grant-record/write-with-context!
                         base
                         {:record record
                          :idempotency-key (str "grant:" (:id agreement))}
                         {:records [] :evidence [] :offers [offer]
                          :agreements [agreement]}
                         (act-harness/plain "route:futon3c.agreement-grant"))]
            {:grant {:id (:hx/id receipt) :until until}})
          (catch Throwable _
            {:grant nil :grant-reason "grant-write-failed"}))))))

(defn- agreement-notice-fields [agreement grant-outcome]
  (merge {:agreement-id (:id agreement)
          :offer-id (:agreement/offer agreement)
          :option-id (:agreement/option-id agreement)}
         (if-let [grant (:grant grant-outcome)]
           {:grant-id (:id grant) :grant-until (:until grant)}
           {:grant-reason (:grant-reason grant-outcome)})))

(defn handle-agreement
  "Verify an operator acceptance, resolve it against exact-seat visible offers,
   and mint the immutable agreement."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [agent (required-pattern-card-field! payload :agent)
              session (required-pattern-card-field! payload :session)
              text (required-pattern-card-field! payload :text)
              evidence-id (required-pattern-card-field! payload :evidence-id)
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              evidence (operator-acceptance-evidence! base evidence-id agent session text)
              parsed (or (agreement-record/parse-acceptance text)
                         (throw (ex-info "Text is not a classical acceptance"
                                         {:reason :not-an-acceptance :field :text})))
              offer-edges (list-hyperedges! base :offer/record (str "session:" session))
              offers (keep #(try (offer-record/hyperedge->record %)
                                 (catch Throwable _ nil)) offer-edges)
              related (mapcat (fn [offer]
                                (concat (list-hyperedges! base :act/withdrawal (:id offer))
                                        (list-hyperedges! base :agreement/record (:id offer))))
                              offers)
              records (concat offers
                              (keep #(try
                                       (case (:hx/type %)
                                         :act/withdrawal
                                         (pattern-card-record/hyperedge->record %)
                                         :agreement/record
                                         (agreement-record/hyperedge->record %))
                                       (catch Throwable _ nil)) related))
              at (str (Instant/now))
              existing (some #(when (and (= :agreement/record (:kind %))
                                          (= (str evidence-id)
                                             (str (:agreement/acceptance-evidence %)))) %)
                             records)
              visible (agreement-record/answerable-offers
                       (offer-record/active-offers-as-of
                        records {:agent agent :session session} at)
                       parsed (:evidence/in-reply-to evidence))
              resolution (agreement-record/resolve-acceptance visible parsed)
              ;; No stored offer: the agent may have asked in prose. A 🈸
              ;; paragraph in the reply this turn answers is that offer.
              reply-offer (when (and (nil? existing) (nil? (:offer-id parsed))
                                     (= :no-visible-offer
                                        (get-in resolution [:refused :reason])))
                            (reply-offer! base evidence agent session))
              resolution (if reply-offer
                           (agreement-record/resolve-acceptance
                            {:offers [reply-offer]} parsed)
                           resolution)]
          (cond
            existing
            (let [offer (some #(when (= (:agreement/offer existing) (:id %)) %) offers)
                  option (some #(when (= (:agreement/option-id existing)
                                         (:option/id %)) %) (:options offer))
                  grant-edges (list-hyperedges! base :grant/record (:id existing))
                  grant-outcome (agreement-grant-outcome
                                 base offer option existing grant-edges)]
              (publish-agreement-notice!
               agent session evidence-id "agreement-accepted"
               (agreement-notice-fields existing grant-outcome))
              (json-response 200 (merge {:ok true :record existing
                                         :receipt {:ok true :hx/id (:id existing)
                                                   :no-op? true :verified? true}}
                                        grant-outcome)))

            (:refused resolution)
            (let [reason (get-in resolution [:refused :reason])
                  recorded (record-agreement-refusal!
                            base {:agent agent :session session :text text
                                  :evidence-id evidence-id :parsed parsed :reason reason})]
              (publish-agreement-notice!
               agent session evidence-id "agreement-refused" {:reason reason})
              (json-response 409 (merge {:ok false :reason reason} recorded)))

            (:ambiguous resolution)
            (let [candidates (get-in resolution [:ambiguous :candidates])
                  recorded (record-agreement-refusal!
                            base {:agent agent :session session :text text
                                  :evidence-id evidence-id :parsed parsed
                                  :reason :ambiguous :candidates candidates :ambiguous? true})]
              (publish-agreement-notice!
               agent session evidence-id "agreement-ambiguous"
               {:candidates candidates})
              (json-response 409 (merge {:ok false :reason :ambiguous
                                         :candidates candidates} recorded)))

            :else
            (let [{:keys [offer option]} (:accept resolution)
                  record {:kind :agreement/record
                          :agreement/offer (:id offer)
                          :agreement/acceptance-evidence (:evidence/id evidence)
                          :agreement/option-id (:option/id option)
                          :agreement/scope (:option/scope option)
                          :agreement/offeror (:author offer)
                          :agreement/acceptor "joe" :agreement/at at}
                  key (str (:id offer) ":" (:option/id option) ":" evidence-id)
                  result (agreement-cli/write! base {:record record :idempotency-key key} offer)
                  agreement (:record result)
                  grant-outcome (agreement-grant-outcome base offer option agreement [])]
              (offer-provider/clear! agent session (:id offer))
              (publish-agreement-notice!
               agent session evidence-id "agreement-accepted"
               (agreement-notice-fields agreement grant-outcome))
              (json-response 200 (merge result grant-outcome {:ok true})))))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (if (= :evidence-not-operator-turn reason)
              (json-response 403 {:ok false :reason reason})
              (pattern-card-refusal e))))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- pattern-card-basis [payload]
  (let [basis (or (:basis payload) (get payload "basis"))]
    (if (map? basis)
      {:kind (parse-keyword (or (:kind basis) (get basis "kind")))}
      {:kind (parse-keyword basis)})))

(defn handle-pattern-card-withdraw
  "Mint a withdrawal authored by the body-level Agency caller and publish its
   verified projection to the live prompt cache."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [author (pattern-card-author! payload)
              reverses (or (:reverses payload) (get payload "reverses"))
              record (cond-> {:kind :act/withdrawal
                              :author author
                              :target (or (:target payload) (get payload "target"))
                              :status (parse-keyword (or (:status payload)
                                                        (get payload "status")))
                              :basis (pattern-card-basis payload)
                              :at (pattern-card-at payload)}
                       reverses (assoc :reverses reverses))
              request {:record record
                       :idempotency-key (pattern-card-idempotency-key payload)}
              result (pattern-card-cli/write-withdrawal!
                      (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
                      request (act-harness/plain "route:futon3c.pattern-card/withdraw")
                      (pattern-card-stamp author))]
          (json-response 200 (assoc (publish-pattern-card-write! result) :ok true)))
        (catch clojure.lang.ExceptionInfo e (pattern-card-refusal e))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn- required-pattern-card-field! [payload key]
  (let [value (or (get payload key) (get payload (name key)))]
    (when (or (nil? value) (and (string? value) (str/blank? value)))
      (throw (ex-info "Required provisional-withdrawal field is missing"
                      {:reason :invalid-request :field key})))
    value))

(defn handle-provisional-withdrawal
  "Write Joe's provisional withdrawal inferred by an explicitly granted
   executor. Resolve the exact seat's active card before constructing the act;
   absent grant configuration and unresolved targets fail before any POST."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [caller (required-pattern-card-field! payload :caller)
              base (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
              grant-id (or (provisional-grant-id base caller)
                           (throw (ex-info "No grant covers inferred withdrawals by this caller"
                                           {:reason :no-grant :field :act/stamp})))
              agent (required-pattern-card-field! payload :agent)
              session (required-pattern-card-field! payload :session)
              interpretation-id (required-pattern-card-field! payload :interpretation-id)
              interpretation-version
              (required-pattern-card-field! payload :interpretation-version)
              target-supplied (or (:target payload) (get payload "target"))
              refreshed (pattern-card-provider/refresh-cards! agent session)
              active (get-in refreshed [:result :active])
              active-id (:id active)
              target (if target-supplied
                       (if (= (str target-supplied) (str active-id))
                         target-supplied
                         (throw (ex-info "Target is not the exact seat's active card"
                                         {:reason :target-not-visible :field :target})))
                       (or active-id
                           (throw (ex-info "The exact seat has no active card"
                                           {:reason :target-unresolved :field :target}))))
              at (pattern-card-at payload)
              record {:kind :act/withdrawal
                      :author "joe"
                      :target target
                      :status :provisional
                      :basis {:kind :provisional-interpretation
                              :interpretation-id interpretation-id
                              :interpretation-version interpretation-version}
                      :at at}
              card-request {:record record
                            :idempotency-key (pattern-card-idempotency-key payload)}
              stamp (act-stamp/stamp caller "joe"
                                     {:grant grant-id}
                                     :declared)
              result (pattern-card-cli/write-withdrawal!
                      (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
                      card-request
                      (act-harness/plain "route:futon3c.withdrawal/provisional")
                      stamp)]
          (json-response 200 (assoc (publish-pattern-card-write! result) :ok true)))
        (catch clojure.lang.ExceptionInfo e
          (let [reason (:reason (ex-data e))]
            (if (contains? #{:target-unresolved :target-not-visible} reason)
              (json-response 422 {:ok false :reason reason :message (.getMessage e)})
              (pattern-card-refusal e))))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))

(defn handle-provisional-withdrawal-undo
  "Reverse one visible provisional withdrawal for an exact seat. Joe is the
   only caller; ambiguity is returned to him rather than resolved by recency."
  [request]
  (let [payload (parse-json-map (read-body request))]
    (if-not (map? payload)
      (json-response 400 {:ok false :reason :invalid-json})
      (try
        (let [caller (required-pattern-card-field! payload :caller)
              _ (when-not (= "joe" caller)
                  (throw (ex-info "Only Joe can undo an inferred withdrawal"
                                  {:reason :not-operator :field :caller})))
              agent (required-pattern-card-field! payload :agent)
              session (required-pattern-card-field! payload :session)
              requested-effect (or (:effect payload) (get payload "effect"))
              refreshed (pattern-card-provider/refresh-cards! agent session)
              effects (vec (get-in refreshed [:result :provisional]))
              effect (cond
                       requested-effect
                       (or (some #(when (= (str requested-effect) (str (:id %))) %) effects)
                           (throw (ex-info "The requested provisional effect is not visible"
                                           {:reason :nothing-to-undo :field :effect})))
                       (empty? effects)
                       (throw (ex-info "No provisional withdrawal is visible"
                                       {:reason :nothing-to-undo :field :effect}))
                       (= 1 (count effects)) (first effects)
                       :else
                       (throw (ex-info "More than one provisional withdrawal is visible"
                                       {:reason :ambiguous
                                        :effects (mapv :id effects)})))
              at (pattern-card-at payload)
              record {:kind :act/withdrawal
                      :author "joe"
                      :target (:target effect)
                      :status :effective
                      ;; This is an operator-authorised act on another
                      ;; author's selection, so :grant is more accurate than
                      ;; :self even though Joe's stamp needs no grant lookup.
                      :basis {:kind :grant}
                      :reverses (:id effect)
                      :at at}
              card-request {:record record
                            :idempotency-key (pattern-card-idempotency-key payload)}
              result (pattern-card-cli/write-withdrawal!
                      (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
                      card-request
                      (act-harness/plain "route:futon3c.withdrawal/undo")
                      (act-stamp/stamp "joe" "joe" {:operator true} :declared))]
          (json-response 200 (assoc (publish-pattern-card-write! result) :ok true)))
        (catch clojure.lang.ExceptionInfo e
          (let [{:keys [reason effects]} (ex-data e)]
            (cond
              (= :nothing-to-undo reason)
              (json-response 422 {:ok false :reason reason :message (.getMessage e)})
              (= :ambiguous reason)
              (json-response 409 {:ok false :reason reason :effects effects
                                  :message (.getMessage e)})
              :else (pattern-card-refusal e))))
        (catch Throwable e
          (json-response 500 {:ok false :reason :store-failure
                              :message (.getMessage e)}))))))


;; ---------------------------------------------------------------------------
;; 象 turn pipeline over HTTP (M-象-2000 frontend port). The record, dispatch,
;; reap and publish steps that session-turn-analysis.el ran in Emacs with
;; files and python3 run here against the same store directory, so a client
;; with neither (a browser, an Element widget, the Matrix bridge) can drive
;; them. Every effect is the in-process handler the Emacs side reached over
;; HTTP: the bell, the job ledger, and the withdrawal, negation and notice
;; routes above, called with a synthetic request so their validation is the
;; same validation.

(defonce ^:private !xiang-turn-service (atom nil))

(defn- xiang-synthetic-request [payload]
  {:request-method :post
   :uri "/internal/xiang"
   :headers {"content-type" "application/json"}
   :body (json/generate-string payload)})

(defn- xiang-ring->effect
  "A Ring response as the service's effect result: {:status :json}."
  [response]
  {:status (:status response)
   :json (parse-json-map (:body response))})

(defn- xiang-library-dir []
  (or (System/getenv "FUTON3_LIBRARY_DIR")
      (str (System/getProperty "user.home") "/code/futon3/library")))

(defn- xiang-pattern-source
  "flexiarg content for a canonical pattern id under the library, or nil;
   a path that escapes the library is nil too."
  [pid]
  (try
    (let [lib (.getCanonicalFile (io/file (xiang-library-dir)))
          f (.getCanonicalFile (io/file lib (str pid ".flexiarg")))]
      (when (and (str/starts-with? (.getPath f) (str (.getPath lib) "/")) (.isFile f))
        (slurp f :encoding "UTF-8")))
    (catch Exception _ nil)))

(defn- xiang-vocabulary
  "The live cue vocabulary session-mode saves, else the default."
  []
  (let [path (or (System/getenv "FUTON3C_TURN_VOCABULARY_FILE")
                 (str (System/getProperty "user.home") "/.emacs.d/session-turn-vocabulary.json"))]
    (or (try (when (.exists (io/file path))
               (xiang-record/vocabulary-from-json (json/parse-string (slurp path :encoding "UTF-8"))))
             (catch Exception _ nil))
        xiang-record/default-vocabulary)))

(defn- xiang-preview-script []
  (or (System/getenv "FUTON3C_XIAOXIANG_PREVIEW")
      (str (or (System/getenv "FUTON3C_ROOT") (str (System/getProperty "user.home") "/code/futon3c"))
           "/scripts/xiaoxiang_preview.py")))

(defn- xiang-draft
  "小象's draft for SOURCE-TEXT: `xiaoxiang_preview.py preview -` over stdin,
   about 0.1 s with a built model (a rebuild, at most daily, takes longer).
   Nil when the script is absent, fails, or FUTON3C_XIAOXIANG=0. A helper
   process, not an agent (I-1/I-3)."
  [source-text]
  (let [script (xiang-preview-script)]
    (when (and (not (contains? #{"0" "false" "no" "off"}
                               (some-> (System/getenv "FUTON3C_XIAOXIANG") str/lower-case)))
               (.isFile (io/file script)))
      (try
        (let [p (.start (doto (ProcessBuilder. ["python3" script "preview" "-"])
                          (.redirectErrorStream false)))]
          (with-open [w (io/writer (.getOutputStream p) :encoding "UTF-8")]
            (.write w (str source-text)))
          (let [out (slurp (.getInputStream p) :encoding "UTF-8")
                ok? (.waitFor p 20 java.util.concurrent.TimeUnit/SECONDS)]
            (when (and ok? (zero? (.exitValue p)))
              (let [parsed (json/parse-string out true)]
                (when (sequential? parsed) parsed)))))
        (catch Exception _ nil)))))

(defn- xiang-xlate-script []
  (or (System/getenv "FUTON3C_XLATE")
      (str (or (System/getenv "FUTON3C_ROOT") (str (System/getProperty "user.home") "/code/futon3c"))
           "/scripts/xlate.py")))

(defn- xiang-pattern-candidates
  "BM25 candidates for QUERIES: `xlate.py find-many -n 5` over stdin, one
   process per turn (the index is cached on disk). Nil when the script is
   absent, fails, or FUTON3C_XIANG_CANDIDATES=0. A helper process, not an
   agent (I-1/I-3)."
  [queries]
  (let [script (xiang-xlate-script)]
    (when (and (not (contains? #{"0" "false" "no" "off"}
                               (some-> (System/getenv "FUTON3C_XIANG_CANDIDATES") str/lower-case)))
               (.isFile (io/file script)))
      (try
        (let [p (.start (doto (ProcessBuilder. ["python3" script "find-many" "-n" "5"])
                          (.redirectErrorStream false)))]
          (with-open [w (io/writer (.getOutputStream p) :encoding "UTF-8")]
            (.write w (json/generate-string (vec queries))))
          (let [out (slurp (.getInputStream p) :encoding "UTF-8")
                ok? (.waitFor p 30 java.util.concurrent.TimeUnit/SECONDS)]
            (when (and ok? (zero? (.exitValue p)))
              (let [parsed (json/parse-string out)]
                (when (map? parsed) parsed)))))
        (catch Exception _ nil)))))

(defn- xiang-agent-roster
  "The roster view the turn service reads a seat's mission from. A seat's
   mission is held by the clock store (its current clock), not by the
   registry's :agent/metadata; merge the clock's mission into the metadata
   so turn-service/agent-mission-id finds it. Nil when the seat is unknown."
  [agent-id]
  (when-let [agent (reg/get-agent (str agent-id))]
    (let [clock (try (clock-store/current-clock (str agent-id) (:agent/session-id agent))
                     (catch Exception _ nil))
          mission (some-> (:mission-id clock) str str/trim not-empty)]
      (cond-> agent
        (and mission (not (get-in agent [:agent/metadata :mission-id])))
        (assoc-in [:agent/metadata :mission-id] mission)))))

(defn- resolve-scope-edge-base
  "Env precedence for the scope-edge store: FUTON3C_SCOPE_EDGE_BASE, then
   FUTON_MEMORY_BASE (the one memory-migration variable, Joe 2026-11-12,
   M-repl-circus MEM), then the historical default. Pure so the precedence
   is testable."
  [env]
  (or (get env "FUTON3C_SCOPE_EDGE_BASE")
      (get env "FUTON_MEMORY_BASE")
      "http://127.0.0.1:7073"))

(def ^:private xiang-scope-edge-base
  "Where the classical scope edges are written. Every `xiang/scope` edge so
   far (the lab batch, 2026-10-12..14) is in the minus40 scratch store, and
   its readers (the resume brief footer, the walkthrough, the m40 tools) read
   there; the live store has none. So the default is :7093, not :7073 — the
   switch to :7073 rides FUTON_MEMORY_BASE (set by the MEM migration, gated
   on the lab batch being copied), never an edit here."
  (resolve-scope-edge-base
   (let [env (into {} (System/getenv))
        prop (System/getProperty "FUTON_MEMORY_BASE")]
    ;; A JVM's environment is fixed at start, so a running futon3c cannot be
    ;; switched by exporting FUTON_MEMORY_BASE. The JVM system property of the
    ;; same name wins over the environment: (System/setProperty
    ;; "FUTON_MEMORY_BASE" url) and reload this namespace (claude-13, 11-12).
    (cond-> env prop (assoc "FUTON_MEMORY_BASE" prop)))))

(defn- xiang-post-hyperedge!
  "POST one hyperedge map to the scope-edge store. Returns {:status n :body s};
   the turn service treats 2xx and 409 (known id) as success and never lets a
   failure block settlement."
  [edge]
  (let [client (java.net.http.HttpClient/newHttpClient)
        req (-> (java.net.http.HttpRequest/newBuilder
                 (java.net.URI/create (str xiang-scope-edge-base "/api/alpha/hyperedge")))
                (.timeout (java.time.Duration/ofSeconds 10))
                (.header "Content-Type" "application/json")
                (.header "Accept" "application/json")
                ;; the store's write gate (layer 3) wants a penholder; "api" is
                ;; the one the minus40 follower writes under
                (.header "x-penholder" (or (System/getenv "FUTON3C_SCOPE_EDGE_PENHOLDER") "api"))
                (.POST (java.net.http.HttpRequest$BodyPublishers/ofString
                        (json/generate-string edge)))
                (.build))
        resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp) :body (.body resp)}))

(defn- xiang-turn-service
  "The one service for this JVM, built on first use. Reload-safe: a
   Drawbridge reload of this namespace keeps the running scheduler."
  [config]
  (or (some-> @!xiang-turn-service xiang-turns/start!)
      (let [built (xiang-turns/service
                   {:store (xiang-store/store)
                    :vocabulary (xiang-vocabulary)
                    :draft xiang-draft
                    :agent-roster xiang-agent-roster
                    :recent-agent-turns recent-agent-turns
                    :pattern-candidates xiang-pattern-candidates
                    :skip-routine? (contains? #{"1" "true" "yes"}
                                              (some-> (System/getenv "FUTON3C_XIANG_SKIP_ROUTINE") str/lower-case))
                    :bell! (fn [{:keys [agent-id prompt caller surface mode type]}]
                             (let [{:keys [status body]}
                                   (handle-bell (xiang-synthetic-request
                                                 {:agent-id agent-id :prompt prompt :caller caller
                                                  :surface surface :mode mode :bell-type type})
                                                config)
                                   parsed (parse-json-map body)]
                               (if (and (<= 200 status 299) (:job-id parsed))
                                 {:ok true :job-id (:job-id parsed)}
                                 {:ok false :status status :error (or (:message parsed) (:err parsed) (:error parsed))})))
                    :job-status (fn [job-id] (some-> (get-invoke-job job-id) invoke-job-public-view))
                    :reset-seat! (fn [agent]
                                   ;; reset_seat_if_idle.py: only an idle seat is reset.
                                   (let [agent-rec (reg/get-agent (str agent))]
                                     (when (and agent-rec (not (compact-agent-busy? agent-rec (str agent))))
                                       (reg/reset-session! (str agent)))))
                    :post-withdrawal (fn [payload]
                                       (xiang-ring->effect (handle-provisional-withdrawal (xiang-synthetic-request payload))))
                    :post-negation (fn [payload]
                                     (xiang-ring->effect (handle-negation-interpretation (xiang-synthetic-request payload) config)))
                    :deliver-notice (fn [payload]
                                      (xiang-ring->effect (handle-turn-notice (xiang-synthetic-request payload))))
                    :post-hyperedge! xiang-post-hyperedge!
                    ;; M-象-2000 step 2: every record and reading is also
                    ;; evidence. Duplicate appends are quiet; failures are
                    ;; retried by the service on its store-busy schedule.
                    :evidence! (fn [entry]
                                 (try
                                   (let [receipt (boundary/append! (evidence-store-for-config config) entry)]
                                     (if (:ok receipt)
                                       {:ok true :id (:evidence/id receipt)}
                                       {:ok false
                                        :error/code (:error/code receipt)
                                        :error/message (:error/message receipt)
                                        :idempotent? (boolean (get-in receipt [:invariant/violation :idempotent?]))}))
                                   (catch Exception e
                                     {:ok false :error/message (.getMessage e)})))})]
        (if (compare-and-set! !xiang-turn-service nil built)
          (xiang-turns/start! built)
          (do (xiang-turns/stop! built) @!xiang-turn-service)))))

(defn- handle-diagram-dispatch
  "GET /api/alpha/diagram/dispatch?hours=H (default 3, cap 24) — the
  cross-agent dispatch window as checked string-diagram data (lanes, bells,
  open bells, crossings, law report) for the voxterm Diagram tab."
  [request config]
  (let [params (parse-query-params request)
        hours (max 0.1 (min 24 (or (some-> (get params "hours") parse-double) 3)))
        to (java.time.Instant/now)
        from (.minusSeconds to (long (* hours 3600)))
        from-str (str from)
        since? (fn [s] (try (pos? (compare (str s) from-str))
                            (catch Exception _ true)))
        jobs (->> (recent-invoke-jobs 2000)
                  (filterv #(since? (or (:created-at %)
                                        (some-> (:events %) first :at))))
                  (mapv #(select-keys % [:job-id :caller :agent-id :state
                                         :created-at :started-at :finished-at
                                         :events])))
        svc (try (xiang-turn-service config) (catch Exception _ nil))
        turns (if svc
                (->> (xiang-store/list-records (get-in svc [:config :store]) :limit 1000)
                     (filterv #(since? (get-in % [:record :created_at])))
                     (mapv (fn [{:keys [id record]}]
                             {:id (str id)
                              :record (select-keys record [:turn_id :agent_id :origin
                                                            :created_at :reply_at])})))
                [])]
    (json-response 200 (diagram-ledger/dispatch-response jobs turns from to))))

(defn- xiang-turn-summary [{:keys [id record]}]
  {:id id
   :turn-id (:turn_id record)
   :agent-id (:agent_id record)
   :session-id (:session_id record)
   :created-at (:created_at record)
   :surface (:surface record)
   :evidence-id (:evidence_id record)
   :analysis-status (:analysis_status record)
   :job-id (get-in record [:analysis_dispatch :job_id])
   :source-text (:source_text record)})

(defn- xiang-refusal [^clojure.lang.ExceptionInfo e]
  (let [{:keys [reason] :as data} (ex-data e)
        status (case reason
                 :invalid-analysis 400
                 :invalid-record-id 400
                 :invalid-relationship-resolution 400
                 :invalid-pattern-outcome 400
                 :record-not-found 404
                 :relationship-review-not-found 404
                 :pattern-candidate-not-found 404
                 :analysis-exists 409
                 :relationship-already-resolved 409
                 :turn-not-settled 409
                 :pattern-outcome-exists 409
                 500)]
    (json-response status (merge {:ok false :reason reason :message (.getMessage e)}
                                 (select-keys data [:field :sentence])))))

(defn- xiang-forwarded-user
  "The authenticated user a trusted reverse proxy put in X-Forwarded-User,
   only when FUTON3C_TRUST_FORWARDED_USER is set: without a proxy that strips
   the header from clients, anyone could claim to be anyone."
  [request]
  (when (contains? #{"1" "true" "yes"} (some-> (System/getenv "FUTON3C_TRUST_FORWARDED_USER") str/lower-case))
    (let [u (get-in request [:headers "x-forwarded-user"])]
      (when-not (str/blank? (str u)) (str u)))))

(defn- handle-xiang-record-turn [request config]
  (let [payload (parse-json-map (read-body request))
        text (:text payload)]
    (cond
      (nil? payload) (json-response 400 {:ok false :reason :invalid-json})
      (not (string? text)) (json-response 400 {:ok false :reason :missing-field :field :text})
      (some #(str/blank? (str (get payload %))) [:agent-id :session-id :turn-id])
      (json-response 400 {:ok false :reason :missing-field
                          :field (some #(when (str/blank? (str (get payload %))) %) [:agent-id :session-id :turn-id])})
      (not (contains? #{nil "now" "soon" "later" "none"} (:dispatch payload)))
      (json-response 400 {:ok false :reason :invalid-dispatch})
      (not (contains? #{nil "operator" "agent"} (:origin payload)))
      (json-response 400 {:ok false :reason :invalid-origin})
      (not (contains? #{nil true false} (:analysis-requested payload)))
      (json-response 400 {:ok false :reason :invalid-analysis-requested})
      :else
      (try
        (let [svc (xiang-turn-service config)
              result (xiang-turns/record-turn!
                      svc {:text text
                           :original-text (:original-text payload)
                           :agent-id (str (:agent-id payload))
                           :session-id (str (:session-id payload))
                           :turn-id (str (:turn-id payload))
                           :evidence-id (some-> (:evidence-id payload) str)
                           ;; "acked" or "queued": whether futon1b had the row
                           ;; when the record was made (Emacs outbox, 2026-10-14).
                           :evidence-delivery (some-> (:evidence-delivery payload) str)
                           :campaign-id (some-> (:campaign-id payload) str)
                           :mission-id (some-> (:mission-id payload) str)
                           :excursion-id (some-> (:excursion-id payload) str)
                           :ticket-id (some-> (:ticket-id payload) str)
                           :clocked-target (some-> (:clocked-target payload) str)
                           :auto-clock-witness (:auto-clock-witness payload)
                           :surface (some-> (:surface payload) str)
                           :failed? (boolean (:failed payload))
                           :origin (or (some-> (:origin payload) str) "operator")
                           ;; Who typed it: the proxy's authenticated user when the
                           ;; deployment says to trust it (Caddy in front), else what
                           ;; the transport reports (an MXID, an IRC nick), else nothing.
                           :operator-id (or (xiang-forwarded-user request)
                                            (some-> (:operator-id payload) str))
                           :author (some-> (:author payload) str)
                           ;; The recorder's policy decision (Emacs, M-象-2000):
                           ;; false marks the record "not-requested", which no
                           ;; dispatch, retry or sweep may queue (象-off stays off).
                           :analysis-requested? (when (contains? payload :analysis-requested)
                                                  (constantly (boolean (:analysis-requested payload))))
                           ;; "none": record only, never dispatch to 象 — the bridges'
                           ;; agent replies (xiang_turns.py after_reply; M-象-2000).
                           :dispatch (case (:dispatch payload) "now" :now "soon" :soon "none" :none :later)})]
          (json-response 201 {:ok true :id (:id result) :path (:path result) :record (:record result)
                              :redacted (:redacted result) :dispatch (:dispatch result)
                              ;; Whether 小象's draft finished inside the
                              ;; inline bound.  The frame itself comes from
                              ;; turn_frames.py's shared Python code path.
                              :draft (:draft result)}))
        (catch clojure.lang.ExceptionInfo e (xiang-refusal e))))))

(defn- handle-xiang-turn-action [request config id action]
  (let [svc (xiang-turn-service config)
        payload (or (parse-json-map (read-body request)) {})]
    (try
      (case action
        "happened"
        (let [happened (cond (string? (:summary payload)) (:summary payload)
                             (or (:reply payload) (:commits payload))
                             (cond-> {:reply (:reply payload)
                                      :commits (mapv #(select-keys % [:repo :repo-path :sha :subject :numstat])
                                                     (or (:commits payload) []))}
                               (contains? payload :reply-at) (assoc :reply-at (:reply-at payload)))
                             :else nil)
              result (xiang-turns/attach-happened!
                      svc id happened
                      {:agent-session #(some-> (reg/get-agent (str %)) :agent/session-id)})]
          (json-response (if (= :record-not-found (:reason result)) 404 200)
                         (assoc result :ok (boolean (:dispatched result)))))

        "dispatch"
        (let [result (xiang-turns/dispatch! svc id {:agent (some-> (:agent payload) str)})]
          (json-response (if (= :record-not-found (:reason result)) 404 200)
                         (assoc (dissoc result :response) :ok (boolean (:dispatched result)))))

        "reap"
        (let [result (xiang-turns/reap! svc id {:agent (some-> (:agent payload) str)})]
          (json-response (if (= :record-not-found (:outcome result)) 404 200)
                         (assoc result :ok true)))

        "analysis"
        (let [result (xiang-turns/publish-analysis!
                      svc id payload {:pattern-source xiang-pattern-source})]
          (json-response 201 {:ok true :id id :path (:path result) :analysis (:analysis result)}))

        "draft"
        (let [raw (or (:fragments payload) (:draft payload))
              draft (xiang-turns/store-draft! svc id raw)]
          (json-response 201 {:ok true :id id :draft draft}))

        "resolution"
        (let [result (xiang-turns/resolve-relationship!
                      svc id {:review-evidence-id (some-> (:review-evidence-id payload) str)
                              :resolution (:resolution payload)
                              :witness (:witness payload)})]
          (json-response (if (:idempotent? result) 200 201)
                         {:ok true :id id
                          :resolution (:resolution result)
                          :idempotent (:idempotent? result)}))

        "pattern-outcome"
        (let [result (xiang-turns/record-pattern-outcome!
                      svc id {:pattern-id (some-> (:pattern-id payload) str)
                              :outcome (:outcome payload)
                              :witness (:witness payload)})]
          (json-response (if (:idempotent? result) 200 201)
                         {:ok true :id id
                          :outcome (:outcome result)
                          :idempotent (:idempotent? result)}))

        (json-response 404 {:ok false :reason :unknown-action :action action}))
      (catch clojure.lang.ExceptionInfo e (xiang-refusal e)))))

(defn- xiang-scope-settled* [svc session-id]
  (if-let [fixture (get-in svc [:config :scope-acts session-id])]
    {:acts fixture :records nil}
    (let [store (get-in svc [:config :store])
          settled (->> (xiang-store/list-records store :session-id session-id :limit 10000)
                       (keep (fn [{rid :id r :record}]
                               (let [status (:analysis_status r)]
                                 (when (or (contains? #{"analyzed" "drafted"} status)
                                           (and (= "declared" status)
                                                (contains? #{"agent" "system"} (:origin r))))
                                   {:record r :record-id rid
                                    :reading (if (= "analyzed" status)
                                               (or (xiang-store/read-analysis store rid) {})
                                               {:sentences []})
                                    :reply (or (:reply_text r) "")
                                    :commits (xiang-acts/happened-commits (:happened_summary r))}))))
                       (sort-by #(get-in % [:record :created_at]))
                       vec)]
      {:acts (xiang-acts/session-acts settled) :records settled})))

(defonce ^:private !xiang-scope-settled (atom {}))

(def ^:private xiang-scope-settled-ttl-ms 3000)

(defn- xiang-scope-settled
  "xiang-scope-settled*, kept for three seconds per session. Listing the
   store stats every turn file of every session (0.45 s on 2026-12-03), and
   the scope ledger asks about some twenty turns of one session in a row. A
   turn settled inside the three seconds shows on the next request after
   them. Fixture sessions are never kept."
  [svc session-id]
  (if (get-in svc [:config :scope-acts session-id])
    (xiang-scope-settled* svc session-id)
    (let [now (System/currentTimeMillis)
          hit (get @!xiang-scope-settled session-id)]
      (if (and hit (< (- now (long (:at hit))) (long xiang-scope-settled-ttl-ms)))
        (:value hit)
        (let [value (xiang-scope-settled* svc session-id)]
          (swap! !xiang-scope-settled
                 (fn [m] (assoc (if (>= (count m) 16) {} m)
                                session-id {:at now :value value})))
          value)))))

(defn- xiang-scope-act-view [act]
  (cond-> {:id (:id act)
           :kind (:kind act)
           :text (:text act)
           :side (if (= "operator" (:author act)) "operator" "agent")}
    (contains? act :start) (assoc :start (:start act))
    (contains? act :end) (assoc :end (:end act))))

(defn- handle-xiang-scopes [request config]
  (let [params (parse-query-params request)
        session (get params "session")
        turn (get params "turn")]
    (cond
      (str/blank? session) (json-response 400 {:ok false :reason :missing-field :field "session"})
      (str/blank? turn) (json-response 400 {:ok false :reason :missing-field :field "turn"})
      :else
      (try
        (let [svc (xiang-turn-service config)
              {:keys [acts records]} (xiang-scope-settled svc session)
              ;; turn=latest: the newest operator turn that has acts, so a
              ;; client refreshing before the current turn is analysed (or on
              ;; a harness turn, which never has acts) shows the last settled
              ;; exchange instead of a 404.
              turn (if (= "latest" turn)
                     (or (->> acts (filter #(= "operator" (:author %))) (map :turn) last)
                         turn)
                     turn)
              scoped (xiang-scopes/acts-for-turn acts turn)
              ;; Production reply acts are made by turn-acts from the marked
              ;; paragraphs; add their persisted codepoint spans here for the
              ;; renderer without changing the kernel act representation.
              by-record (into {} (map (juxt :record-id identity) records))
              scoped (mapv (fn [act]
                             (if-let [record (get by-record (:record act))]
                               (if-let [idx (some-> (re-find #"-r-(\d+)$" (:id act)) second parse-long)]
                                 (merge act (select-keys (nth (xiang-record/reply-marks
                                                               (or (:reply_text (:record record)) "")) idx {})
                                                         [:start :end]))
                                 act)
                               act))
                           scoped)]
          (json-response 200 {:ok true :turn turn
                              :edges (xiang-scopes/scope-for-turn acts turn)
                              :acts (mapv xiang-scope-act-view scoped)
                              :rules-version xiang-scopes/version}))
        (catch clojure.lang.ExceptionInfo e
          (if (= :unknown-turn (:reason (ex-data e)))
            (json-response 404 {:ok false :reason :unknown-turn :turn turn})
            (xiang-refusal e)))))))

;; ---------------------------------------------------------------- frames
;; GET /api/alpha/xiang/frames?session=&limit=  — the stepper's frames, one
;; per operator turn of a session, as scripts/turn_frames.py builds them
;; (evidence rows from futon1b plus the turn records on disk). The Emacs
;; stepper runs the same script; a browser page cannot, so the JVM runs it
;; here as a helper process (I-1/I-3), read-only, bounded.

(defn- xiang-frames-script []
  (or (System/getenv "FUTON3C_TURN_FRAMES")
      (str (or (System/getenv "FUTON3C_ROOT") (str (System/getProperty "user.home") "/code/futon3c"))
           "/scripts/turn_frames.py")))

(defn- xiang-frames-argv
  "The command for SESSION's frames; LIMIT (newest N turns) when given."
  [script session limit]
  (cond-> ["python3" "-I" script (str session)]
    limit (conj "--limit" (str limit))))

(defn- run-turn-frames!
  "Run ARGV, waiting up to TIMEOUT-S seconds, draining both streams.
   {:ok true :out s :err s}, or {:ok false :reason :timeout|:script-failed|:exception ...}."
  [argv timeout-s]
  (try
    (let [p (.start (doto (ProcessBuilder. ^java.util.List (vec argv))
                      (.redirectErrorStream false)))
          out-f (future (slurp (.getInputStream p) :encoding "UTF-8"))
          err-f (future (slurp (.getErrorStream p) :encoding "UTF-8"))
          done? (.waitFor p (long timeout-s) java.util.concurrent.TimeUnit/SECONDS)]
      (if-not done?
        (do (.destroyForcibly p)
            (future-cancel out-f) (future-cancel err-f)
            {:ok false :reason :timeout :timeout-s timeout-s})
        (let [out @out-f err @err-f exit (.exitValue p)]
          (if (zero? exit)
            {:ok true :out out :err err}
            {:ok false :reason :script-failed :exit exit
             :err (str/join "\n" (take-last 5 (str/split-lines (str err))))}))))
    (catch Exception e
      {:ok false :reason :exception :err (.getMessage e)})))

(defn- build-xiang-frames [session]
  (let [script (xiang-frames-script)
        r (run-turn-frames! (xiang-frames-argv script session nil) 90)
        frames (when (:ok r)
                 (try (json/parse-string (:out r)) (catch Exception _ ::bad)))]
    (cond
      (not (:ok r)) r
      (or (= ::bad frames) (not (sequential? frames)))
      {:ok false :reason :bad-json :stderr (some-> (:err r) str/trim not-empty)}
      :else {:ok true :frames (vec frames)
             :warnings (some-> (:err r) str/trim not-empty)})))

(defn- schedule-frames-cache! [delay-ms thunk]
  (future
    (when (pos? delay-ms) (Thread/sleep delay-ms))
    (thunk)))

(defn- frames-cache-opts []
  {:runner build-xiang-frames :schedule! schedule-frames-cache!})

;; The service object survives namespace reloads; the keyed listener does too,
;; while its function is replaced with this namespace's current implementation.
(xiang-turns/add-turn-listener!
 ::frames-cache
 (fn [event]
   (frames-cache/invalidate! (:session-id event) (frames-cache-opts))))

(defn- handle-xiang-frames [request _config]
  (let [params (parse-query-params request)
        session (get params "session")
        limit (some-> (get params "limit") parse-long)
        limit (when limit (max 1 (min 500 limit)))
        script (xiang-frames-script)]
    (cond
      (str/blank? session)
      (json-response 400 {:ok false :reason :missing-field :field "session"})

      (not (re-matches #"[A-Za-z0-9_.:-]{1,80}" session))
      (json-response 400 {:ok false :reason :bad-session :session session})

      (not (.isFile (io/file script)))
      (json-response 503 {:ok false :reason :script-missing :script script})

      :else
      (let [t0 (System/nanoTime)
            entry (frames-cache/frames! session (frames-cache-opts))
            elapsed (quot (- (System/nanoTime) t0) 1000000)
            error (:last-error entry)]
        (if-not (:ok entry)
          (json-response (if (= :timeout (:reason error)) 504 502)
                         (merge {:ok false :session session :elapsed-ms elapsed} error))
          (let [all (:frames entry)
                frames (if limit (vec (take-last limit all)) all)]
            (json-response 200
                           (cond-> {:ok true :session session :limit limit
                                    :count (count frames) :frames frames
                                    :elapsed-ms elapsed :version (:version entry)
                                    :built-at (:built-at entry) :cached (:cached entry)
                                    :warnings (:warnings entry)}
                             error (assoc :last-error error)))))))))

(defonce ^:private frames-stream-keepalive-executor
  (doto
   (ScheduledThreadPoolExecutor.
    1
    (reify java.util.concurrent.ThreadFactory
      (newThread [_ runnable]
        (doto (Thread. runnable "xiang-frames-stream-keepalive")
          (.setDaemon true)))))
    (.setRemoveOnCancelPolicy true)))

(def ^:private async-channel-key-field
  ;; http-kit 2.8.1 never runs an HTTP channel's :on-close when the client
  ;; disconnects. decodeHttp builds a fresh AsyncChannel per request and hands
  ;; it to the handler, but the selection key's attachment keeps the channel
  ;; made at accept; closeKey's clientClose therefore reaches a channel with
  ;; no handler. (Probe 2026-10-16: the key's attachment channel was not
  ;; identical to the handler's; a manual clientClose on the handler's channel
  ;; fired; a server-side hk/close fires.) So the keepalive tick reads the
  ;; channel's key through reflection and closes a dead channel itself, which
  ;; runs :on-close and the cleanup there.
  (delay (try (doto (.getDeclaredField org.httpkit.server.AsyncChannel "key")
                (.setAccessible true))
              (catch Throwable _ nil))))

(defn- async-channel-dead?
  "True when CHANNEL's socket is gone although http-kit still reports it open.
   False when the key is valid or when the reflection is unavailable."
  [channel]
  (if-let [^java.lang.reflect.Field f @async-channel-key-field]
    (try (not (.isValid ^java.nio.channels.SelectionKey (.get f channel)))
         (catch Throwable _ false))
    false))

(defn- handle-xiang-frames-stream [request _config]
  (let [params (parse-query-params request)
        session (get params "session")
        limit (some-> (get params "limit") parse-long)
        limit (when limit (max 1 (min 500 limit)))
        last-event-id (some-> (get-in request [:headers "last-event-id"]) parse-long)]
    (cond
      (str/blank? session)
      (json-response 400 {:ok false :reason :missing-field :field "session"})

      (not (re-matches #"[A-Za-z0-9_.:-]{1,80}" session))
      (json-response 400 {:ok false :reason :bad-session :session session})

      :else
      (let [!unsubscribe (atom nil)
            !keepalive (atom nil)
            !closed (atom false)
            cleanup! (fn []
                       (when-let [unsubscribe @!unsubscribe]
                         (unsubscribe)
                         (reset! !unsubscribe nil))
                       (when-let [task @!keepalive]
                         (.cancel ^java.util.concurrent.ScheduledFuture task false)
                         (reset! !keepalive nil)))]
        (hk/as-channel
         request
         {:on-close (fn [_channel _status]
                      (reset! !closed true)
                      (cleanup!))
          :on-open
          (fn [channel]
            (hk/send! channel
                      {:status 200
                       :headers {"Content-Type" "text/event-stream; charset=utf-8"
                                 "Cache-Control" "no-cache"
                                 "X-Accel-Buffering" "no"}
                       :body (frames-stream/sse-event "hello" nil {:session session})}
                      false)
            (reset! !unsubscribe
                    (frames-stream/subscribe!
                     session {:limit limit :last-event-id last-event-id
                              :send! #(hk/send! channel % false)
                              :on-missing #(future (frames-cache/frames! session
                                                                        (frames-cache-opts)))}))
            (reset! !keepalive
                    (.scheduleAtFixedRate
                     frames-stream-keepalive-executor
                     ^Runnable #(if (async-channel-dead? channel)
                                  (hk/close channel)
                                  (hk/send! channel (frames-stream/keepalive) false))
                     25 25 TimeUnit/SECONDS))
            (when @!closed (cleanup!)))})))))

(defn- handle-xiang
  "Routes under /api/alpha/xiang/. Returns a response, or nil for an unknown path."
  [request config]
  (let [method (:request-method request)
        uri (:uri request)]
    (cond
      (and (= :post method) (= "/api/alpha/xiang/turns" uri))
      (handle-xiang-record-turn request config)

      (and (= :get method) (= "/api/alpha/xiang/turns" uri))
      (let [params (parse-query-params request)
            svc (xiang-turn-service config)
            limit (or (some-> (get params "limit") parse-long) 50)]
        (json-response 200 {:ok true
                            :turns (mapv xiang-turn-summary
                                         (xiang-store/list-records (get-in svc [:config :store])
                                                                   :session-id (get params "session")
                                                                   :agent-id (get params "agent")
                                                                   :surface (get params "surface")
                                                                   :limit (max 1 (min 1000 limit))))}))

      (and (= :get method) (= "/api/alpha/xiang/scopes" uri))
      (handle-xiang-scopes request config)

      (and (= :get method) (= "/api/alpha/xiang/frames" uri))
      (handle-xiang-frames request config)

      (and (= :get method) (= "/api/alpha/xiang/frames/stream" uri))
      (handle-xiang-frames-stream request config)


      (and (= :get method) (= "/api/alpha/xiang/agreement" uri))
      (let [params (parse-query-params request)]
        (json-response 200 (assoc (xiang-turns/draft-agreement (xiang-turn-service config)
                                                               :session-id (get params "session")
                                                               :agent-id (get params "agent"))
                                  :ok true)))

      (and (= :get method) (= "/api/alpha/xiang/health" uri))
      (let [svc (xiang-turn-service config)]
        (json-response 200 {:ok true
                            :health (xiang-turns/health svc)
                            :seat (xiang-turns/analysis-seat svc)
                            :benched (:benched @(:state svc))
                            :outstanding (count (:outstanding @(:state svc)))
                            :store (get-in svc [:config :store :dir])}))

      (and (= :get method) (re-matches #"/api/alpha/xiang/turns/([^/]+)" uri))
      (let [[_ raw] (re-find #"/api/alpha/xiang/turns/([^/]+)" uri)
            id (enc/decode-uri-component raw)]
        (try
          (if-let [view (xiang-turns/turn-view (xiang-turn-service config) id)]
            (json-response 200 (assoc view :ok true))
            (json-response 404 {:ok false :reason :record-not-found :id id}))
          (catch clojure.lang.ExceptionInfo e (xiang-refusal e))))

      (and (= :post method) (re-matches #"/api/alpha/xiang/turns/([^/]+)/([a-z-]+)" uri))
      (let [[_ raw action] (re-find #"/api/alpha/xiang/turns/([^/]+)/([a-z-]+)" uri)]
        (handle-xiang-turn-action request config (enc/decode-uri-component raw) action))

      :else nil)))

(defn extra-routes
  "Reload-safe route extension point for E-wm-operator-lane and future routes.
   Returns a response map, or nil to fall through to make-handler's 404."
  [request config]
  (let [method (:request-method request)
        uri    (:uri request)]
    (cond
      ;; Qualified-click admission runs inside this serving JVM so its inert
      ;; replay has exactly the verifier/classpath used by a click.
      (and (= :get method) (= "/api/alpha/wm/author-reach-preview" uri))
      (let [preview (requiring-resolve
                     'futon2.aif.full-loop-runtime/preview-author-reach)]
        (json-response 200 (preview {:run-id (str "preclick-" (java.util.UUID/randomUUID))})))

      ;; Separate admission mutation: Giraffe owns publication; the WM client
      ;; merely advances its pin to the newest verified publication. Keeping
      ;; this separate preserves the GET preview's write-free contract.
      (and (= :post method) (= "/api/alpha/wm/giraffe-pin/refresh" uri))
      (let [refresh! (requiring-resolve
                      'futon2.aif.full-loop-runtime/refresh-giraffe-pin!)]
        (json-response 200 (refresh! {})))

      ;; E-expensive-model-grant: Joe's password-gated session grants. Here
      ;; rather than in make-handler's cond so a plain Drawbridge reload
      ;; activates them.
      (and (= :post method) (= "/api/alpha/expensive-grants" uri))
      (expensive-grant/handle-grant request)

      (and (= :post method) (= "/api/alpha/expensive-grants/revoke" uri))
      (expensive-grant/handle-revoke request)

      (and (= :get method) (= "/api/alpha/expensive-grants" uri))
      (expensive-grant/handle-list request)

      ;; Cascade Live R1 (M-cascade-live-causal E2). Here rather than in
      ;; make-handler's cond so a plain Drawbridge reload activates them.
      (and (= :get method) (= "/api/alpha/cascade-live/r1" uri))
      (handle-cascade-live-r1 request config)

      (and (= :get method)
           (= "/api/alpha/cascade-live/invariants/missions-reach-benefits" uri))
      (handle-missions-reach-benefits request config)

      (and (= :get method) (re-matches #"/api/alpha/cascade-live/record/([^/]+)" uri))
      (let [[_ raw-id] (re-find #"/api/alpha/cascade-live/record/([^/]+)" uri)]
        (handle-cascade-live-record request config (enc/decode-uri-component raw-id)))

      (and (= :get method) (re-matches #"/api/alpha/cascade-live/r1/([^/]+)" uri))
      (let [[_ raw-id] (re-find #"/api/alpha/cascade-live/r1/([^/]+)" uri)]
        (handle-cascade-live-r1-benefit request config
                                        (enc/decode-uri-component raw-id)))

      ;; ArSE multi-turn threads. Here rather than in make-handler's cond so a
      ;; plain Drawbridge reload activates them.
      (and (= :post method) (= "/api/alpha/arse/reply" uri))
      (handle-arse-reply request config)

      (and (= :get method) (re-matches #"/api/alpha/arse/thread/(.+)" uri))
      (let [[_ raw-id] (re-find #"/api/alpha/arse/thread/(.+)" uri)]
        (handle-arse-thread request config (enc/decode-uri-component raw-id)))

      ;; Circus QA for Mojira (CL-43). Here rather than in make-handler's
      ;; cond so a plain Drawbridge reload activates them.
      (and (= :get method) (= "/api/alpha/circus/top-items" uri))
      (let [{:keys [status body]}
            (circus-routes/top-items-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/why-not" uri))
      (let [{:keys [status body]}
            (circus-routes/why-not-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/mission-pattern-scopes" uri))
      (let [{:keys [status body]}
            (circus-routes/mission-pattern-scopes-response (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/mission-related-missions" uri))
      (let [{:keys [status body]}
            (circus-routes/mission-related-missions-response (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/session-related-sessions" uri))
      (let [{:keys [status body]}
            (circus-routes/session-related-sessions-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/turn-related-turns" uri))
      (let [{:keys [status body]}
            (circus-routes/turn-related-turns-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/mission-session-patterns" uri))
      (let [{:keys [status body]}
            (circus-routes/mission-session-patterns-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/herd" uri))
      (let [{:keys [status body]}
            (circus-routes/herd-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/strand" uri))
      (let [{:keys [status body]}
            (circus-routes/strand-response
             (:circus-routes config) (parse-query-params request))]
        (json-response status body))

      (and (= :get method) (= "/api/alpha/circus/navigability" uri))
      (let [{:keys [status body]} (circus-navigability/response)]
        (json-response status body))

      ;; Not under /api/alpha/xiang/: handle-xiang only sees that prefix.
      (and (= :get method) (= "/api/alpha/diagram/dispatch" uri))
      (handle-diagram-dispatch request config)

      (and (= :get method) (= "/api/alpha/obligations" uri))
      (let [params (parse-query-params request)
            agent (get params "agent")
            supplied-at (get params "at")
            at (or supplied-at (str (java.time.Instant/now)))
            mode (if supplied-at :as-of :current)]
        (cond
          (str/blank? agent)
          (json-response 400 {:ok false :reason :missing-agent})

          :else
          (try
            (let [inputs (obligations-reader/read-inputs
                          (or (System/getenv "FUTON1B_URL") "http://127.0.0.1:7073")
                          agent at mode)
                  result (obligations/obligations-as-of inputs agent at)
                  question {:agent agent :at-or-cutoff at
                            :kinds #{:promise :agreement} :mode mode}
                  basis (assoc-in (:basis inputs) [:population :excluded 0 :rows]
                                  (count (:incomplete result)))
                  comparison (answer-population/same-population?
                              question (:population basis))]
              (if (= :same (:status comparison))
                (json-response 200
                               (-> result
                                   (assoc :ok true :as-of at
                                          :basis basis
                                          :ignored-count (count (:ignored result)))
                                   (dissoc :ignored)))
                (json-response 500 {:ok false :reason :population-mismatch
                                    :reasons (:reasons comparison)})))
            (catch clojure.lang.ExceptionInfo e
              (let [{:keys [reason source]} (ex-data e)]
                (cond
                  (= :truncated-input reason)
                  (json-response 409 {:ok false :reason reason :source source})
                  (= :invalid-as-of reason)
                  (json-response 400 {:ok false :reason reason})
                  (= :store-timeout reason)
                  (json-response 504 {:ok false :reason reason :source source})
                  :else
                  (json-response 500 {:ok false :reason :store-failure})))))))

      (and (= :get method) (= "/api/alpha/disclosure/audit" uri))
      (handle-disclosure-audit request)

      (and (= :get method) (= "/api/alpha/operator-turn/source-jobs" uri))
      (handle-operator-turn-source-jobs request)

      (and (= :post method) (= "/api/alpha/interpretation/negation" uri))
      (handle-negation-interpretation request config)

      (and (= :post method) (= "/api/alpha/interpretation/negation/decline" uri))
      (handle-negation-decline request)

      (and (= :get method) (= "/api/alpha/prompt-line" uri))
      (let [params (parse-query-params request)
            agent (get params "agent")
            session (get params "session")]
        (if (or (str/blank? agent) (str/blank? session))
          (json-response 400 {:error "missing-agent-or-session"})
          (json-response 200 (prompt-line/render!
                              {:agent-id agent :session-id session
                               :surface :http}))))

      (and (= :get method) (= "/api/alpha/prompt-line/last" uri))
      (let [params (parse-query-params request)
            agent (get params "agent")
            session (get params "session")]
        (if (or (str/blank? agent) (str/blank? session))
          (json-response 400 {:error "missing-agent-or-session"})
          (if-let [last-render (prompt-line/last-render agent session)]
            (json-response 200 last-render)
            (json-response 404 {:error "prompt-line-render-not-found"}))))

      (and (= :get method) (= "/api/alpha/patterns/performance" uri))
      (handle-pattern-performance request)

      (and (= :get method) (= "/api/alpha/patterns/rejected-cases" uri))
      (handle-pattern-rejection-cases request)

      (and (= :post method) (= "/api/alpha/pattern-card/select" uri))
      (handle-pattern-card-select request)

      (and (= :post method) (= "/api/alpha/offer" uri))
      (handle-offer request)

      (and (= :post method) (= "/api/alpha/disclosure" uri))
      (handle-disclosure request)

      (and (= :post method) (= "/api/alpha/escalation/blocker" uri))
      (handle-blocker-escalation request config)

      (and (= :post method) (= "/api/alpha/disclosure/withdraw" uri))
      (handle-disclosure-withdraw request config)

      (and (= :post method) (= "/api/alpha/promise/release" uri))
      (handle-promise-release request)

      (and (= :post method) (= "/api/alpha/agreement" uri))
      (handle-agreement request)

      (and (= :post method) (= "/api/alpha/pattern-card/withdraw" uri))
      (handle-pattern-card-withdraw request)

      (and (= :post method) (= "/api/alpha/withdrawal/provisional" uri))
      (handle-provisional-withdrawal request)

      (and (= :post method) (= "/api/alpha/withdrawal/undo" uri))
      (handle-provisional-withdrawal-undo request)

      (and (= :post method) (= "/api/alpha/turn-notice" uri))
      (handle-turn-notice request)

      (str/starts-with? uri "/api/alpha/xiang/")
      (or (handle-xiang request config)
          (json-response 404 {:ok false :reason :unknown-route :uri uri}))

      (and (= :post method) (= "/api/alpha/test-registry/check" uri))
      (handle-test-registry-check request config)

      (and (= :post method) (= "/api/alpha/test-registry/currency" uri))
      (handle-test-registry-currency request config)

      (and (= :post method) (= "/api/alpha/test-registry/run" uri))
      (handle-test-registry-run request config)

      (and (= :get method) (= "/api/alpha/test-registry/latest" uri))
      (handle-test-registry-latest request config)

      (and (= :get method) (= "/api/alpha/test-registry/current" uri))
      (handle-test-registry-current request config)

      (and (= :get method) (= "/api/alpha/test-registry/report" uri))
      (handle-test-registry-report request config)

      ;; POST /api/alpha/agents/:id/compact — raw /compact control for a warm
      ;; pouch (handoff 4, 2026-08-22). Lives here, not in make-handler's cond,
      ;; so a plain Drawbridge reload activates it (reload-safe route contract).
      (and (= :post method) (string? uri)
           (str/starts-with? uri "/api/alpha/agents/")
           (str/ends-with? uri "/compact"))
      (let [raw (subs uri (count "/api/alpha/agents/")
                     (- (count uri) (count "/compact")))]
        (handle-agent-compact config (enc/decode-uri-component raw) request))

      (and (= :get method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/submission" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/submission" uri)
            token (get (parse-query-params request) "token")
            result (role-submission/schema job-id token)]
        (cond
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          :else (json-response 409 result)))

      (and (= :post method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/submission" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/submission" uri)
            payload (parse-json-map (read-body request))
            result (when payload
                     (role-submission/submit! job-id (:token payload)
                                              (:payload payload)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          (contains? #{:role-submission-token-mismatch
                       :role-submission-conflict}
                     (:error/code result))
          (json-response 409 result)
          :else (json-response 422 result)))

      (and (= :post method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/memory-search" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/memory-search" uri)
            payload (parse-json-map (read-body request))
            result (when payload
                     (role-memory-search/search!
                      job-id (:token payload) (:query payload)
                      (or (:limit payload) 10)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          (= :role-submission-token-mismatch (:error/code result))
          (json-response 409 result)
          (= :role-memory-search-not-authorized (:error/code result))
          (json-response 403 result)
          :else (json-response 422 result)))

      (and (= :post method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/memory-applicability" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/memory-applicability" uri)
            payload (parse-json-map (read-body request))
            result (when payload
                     (role-memory-search/observe-applicability!
                      job-id (:token payload) (:observation payload)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          (= :role-submission-token-mismatch (:error/code result))
          (json-response 409 result)
          :else (json-response 422 result)))

      (and (= :post method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/memory-caption" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/memory-caption" uri)
            payload (parse-json-map (read-body request))
            result (when payload
                     (role-memory-search/propose-caption!
                      job-id (:token payload) (:caption payload)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          (= :role-submission-token-mismatch (:error/code result))
          (json-response 409 result)
          :else (json-response 422 result)))

      (and (= :post method)
           (re-matches #"/api/alpha/invoke/jobs/[^/]+/memory-caption-review" uri))
      (let [[_ job-id] (re-matches
                        #"/api/alpha/invoke/jobs/([^/]+)/memory-caption-review" uri)
            payload (parse-json-map (read-body request))
            result (when payload
                     (role-memory-search/review-caption!
                      job-id (:token payload) (:review payload)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          (= :role-submission-authority-missing (:error/code result))
          (json-response 404 result)
          (= :role-submission-token-mismatch (:error/code result))
          (json-response 409 result)
          :else (json-response 422 result)))

      ;; Durable activation is deliberately mounted at the reload-safe boundary:
      ;; countdown launch must not require restarting the Agency-routed JVM.
      (and (= :post method) (= "/api/alpha/invoke/activate" uri))
      (handle-invoke-activate request config)

      (and (= :post method) (= "/api/alpha/conductor/action" uri))
      (let [payload (parse-json-map (read-body request))
            agent-id (or (:agent-id payload) (get payload "agent-id"))
            session-id (or (:session-id payload) (get payload "session-id"))
            result (when payload
                     (conductor-surface/execute-action!
                      agent-id session-id
                      {:action-id (or (:action-id payload) (get payload "action-id"))
                       :cycle-id (or (:cycle-id payload) (get payload "cycle-id"))
                       :version (or (:version payload) (get payload "version"))
                       :operation (or (:operation payload) (get payload "operation"))
                       :args (or (:args payload) (get payload "args") [])}))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          :else (json-response 409 result)))

      (and (= :post method) (= "/api/alpha/conductor/open" uri))
      (let [payload (parse-json-map (read-body request))
            result (when payload
                     (conductor-open/open!
                      payload (:conductor-open-options config)))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          :else (json-response 409 result)))

      (and (= :get method) (= "/api/alpha/conductor/status" uri))
      (let [params (parse-query-params request)]
        (json-response 200
                       (conductor-surface/status (get params "agent-id")
                                                 (get params "session-id"))))

      (and (= :post method) (= "/api/alpha/conductor/abandon" uri))
      (let [payload (parse-json-map (read-body request))
            result (when payload
                     (conductor-surface/abandon!
                      (or (:agent-id payload) (get payload "agent-id"))
                      (or (:session-id payload) (get payload "session-id"))
                      (or (:cycle-id payload) (get payload "cycle-id"))
                      (or (:version payload) (get payload "version"))))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          :else (json-response 409 result)))

      (and (= :post method) (= "/api/alpha/conductor/takeover" uri))
      (let [payload (parse-json-map (read-body request))
            result (when payload
                     (conductor-surface/takeover!
                      (or (:agent-id payload) (get payload "agent-id"))
                      (or (:session-id payload) (get payload "session-id"))
                      (or (:cycle-id payload) (get payload "cycle-id"))
                      (or (:version payload) (get payload "version"))))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          :else (json-response 409 result)))

      (and (= :post method) (= "/api/alpha/conductor/resume" uri))
      (let [payload (parse-json-map (read-body request))
            result (when payload
                     (conductor-surface/resume-parked!
                      (or (:agent-id payload) (get payload "agent-id"))
                      (or (:session-id payload) (get payload "session-id"))
                      (or (:cycle-id payload) (get payload "cycle-id"))
                      (or (:version payload) (get payload "version"))))]
        (cond
          (nil? payload) (json-response 400 {:ok false :error/code :invalid-json})
          (:ok result) (json-response 200 result)
          :else (json-response 409 result)))

      ;; Operator queue control (2026-08-11): see what is queued behind an
      ;; agent, hold that queue, release it. Mounted here rather than in
      ;; make-handler's cond so a Drawbridge reload activates it without
      ;; re-mounting the server — the running turn must not be disturbed.
      (and (= :get method) (= "/api/alpha/agency/queue" uri))
      (handle-agency-queue request)

      (and (= :post method) (= "/api/alpha/agency/queue/hold" uri))
      (handle-agency-queue-hold request)

      (and (= :post method) (= "/api/alpha/agency/queue/release" uri))
      (handle-agency-queue-release request)

      (and (= :post method) (= "/api/alpha/agency/queue/shunt" uri))
      (handle-agency-queue-shunt request)

      (and (= :post method) (= "/api/alpha/agency/queue/consult" uri))
      (handle-agency-queue-consult request config)

      (and (= :post method) (= "/api/alpha/agency/queue/retire-shunt" uri))
      (handle-agency-queue-retire-shunt request)

      (and (= :post method) (= "/api/alpha/agency/queue/open-intake" uri))
      (handle-agency-queue-open-intake request)

      (and (= :get method) (= "/api/alpha/jvm/incidents" uri))
      (handle-jvm-incidents request)

      (and (= :get method) (= "/api/alpha/jvm/health" uri))
      (handle-jvm-health request)

      ;; T-jvm-provenance-before-multi-jvm: every JVM states its provenance.
      (and (= :get method) (= "/api/alpha/provenance" uri))
      (handle-provenance config)

      (and (= :post method) (= "/api/alpha/morning-brief/review" uri))
      (handle-morning-brief-review request)

      (and (= :post method) (= "/api/alpha/morning-brief/item" uri))
      (handle-morning-brief-item request)

      (and (= :post method) (= "/api/alpha/morning-brief/addendum" uri))
      (handle-morning-brief-addendum request)

      (and (= :get method) (= "/api/alpha/morning-brief/pending" uri))
      (handle-morning-brief-pending request)

      (and (= :get method)
           (re-matches #"/api/alpha/morning-brief/item/[^/]+" uri))
      (let [[_ attempt-id] (re-matches #"/api/alpha/morning-brief/item/([^/]+)" uri)]
        (handle-morning-brief-open request attempt-id))

      (and (= :post method)
           (= "/api/alpha/war-machine/strategic-selection" uri))
      (handle-wm-strategic-selection request)

      (and (= :post method) (= "/api/alpha/wm/click" uri))
      (handle-wm-click-start request config)

      (and (= :post method) (= "/api/alpha/wm/click/child-verdict" uri))
      (handle-wm-click-child-verdict request)

      (and (= :post method) (= "/api/alpha/wm/run4/series/step" uri))
      (handle-wm-run4-series-step request config)

      (and (= :get method) (= "/api/alpha/wm/click" uri))
      (handle-wm-click-status request)

      (and (= :get method) (= "/api/alpha/wm/meta-preview" uri))
      (handle-meta-preview)

      (and (= :get method) (= "/api/alpha/wm/meta-latest" uri))
      (handle-meta-latest)

      (and (= :get method) (= "/api/alpha/wm/mission-wants" uri))
      (handle-mission-wants request)

      (and (= :get method) (= "/api/alpha/cascade-real/graph" uri))
      (handle-cascade-real-graph request config)

      (and (= :get method) (= "/api/alpha/cascade-real" uri))
      (handle-cascade-real request config)

      (and (= :get method) (= "/api/alpha/war-machine/operator-bulletin" uri))
      (handle-operator-bulletin request config)

      (and (= :get method) (= "/api/alpha/forward-model" uri))
      (handle-forward-model request config)

      (and (= :get method) (= "/api/alpha/coordination/edges" uri))
      (handle-coordination-edges request config)

      (and (= :get method) (= "/api/alpha/coordination/qa" uri))
      (handle-coordination-qa request)

      (and (= :get method) (= "/api/alpha/coordination/threads" uri))
      (handle-coordination-threads request)

      ;; C-cascade-real D1/O3: durable auto-clock for the repl buffer to poll.
      (and (= :get method) (= "/api/alpha/agent-clock" uri))
      (handle-agent-clock request)

      ;; Typed external followups share busy-safe polling semantics with parks,
      ;; but retain their own identity, queue, lease, ACK, and cancellation.
      (and (= :post method) (= "/api/alpha/followups" uri))
      (handle-followup-enqueue request)

      ;; One poll serves both ready inboxes for every visible REPL seat.
      (and (= :post method) (= "/api/alpha/ready/batch" uri))
      (handle-ready-batch request config)

      (and (= :get method) (= "/api/alpha/followups/ready" uri))
      (handle-followup-ready request)

      (and (= :post method) (= "/api/alpha/followups/ready/ack" uri))
      (handle-followup-ack request)

      (and (= :post method) (= "/api/alpha/followups/cancel" uri))
      (handle-followup-cancel request)

      (and (= :post method) (= "/api/alpha/inbox-zero/confirm-attribution" uri))
      (let [body (parse-json-map (read-body request))
            raw-key (or (:path-key body) (get body "path-key"))
            input {:agent (or (:agent body) (get body "agent"))
                   :session (or (:session body) (get body "session"))
                   :response-id (or (:response-id body) (get body "response-id"))
                   :path-key {:repo/id (or (:repo-id raw-key) (get raw-key "repo-id"))
                              :worktree/id (or (:worktree-id raw-key)
                                               (get raw-key "worktree-id"))
                              :path (or (:path raw-key) (get raw-key "path"))}}]
        (try
          (let [confirm! (requiring-resolve
                          'futon3c.inbox-zero.confirm-intake/confirm-attribution!)
                result (confirm! input {})]
            (json-response (if (:ok result) 200 409) result))
          (catch clojure.lang.ExceptionInfo error
            (json-response 400 {:ok false :error (name (:error/type (ex-data error)))
                                :message (.getMessage error)}))))

      ;; M-live-efe-map VERIFY: read-only live join over agents, WM ticks,
      ;; clocks, invoke jobs, and the frozen EFE coordinate set.
      (and (= :get method) (= "/api/alpha/live-efe-map" uri))
      (let [f (requiring-resolve 'futon3c.live-efe-map/build-response)]
        (-> (json-response 200
                           (f {:registry (reg/registry-status)
                               :invoke-jobs (recent-invoke-jobs 200)
                               :evidence-store (evidence-store-for-config config)
                               :wm-limit 25}))
            (assoc-in [:headers "Access-Control-Allow-Origin"] "*")))

      ;; E-repl-continuations Car 2b: register a parked-on continuation.
      (and (= :post method) (= "/api/alpha/park" uri))
      (handle-park request config)

      (and (= :post method) (= "/api/alpha/park/complete" uri))
      (handle-park-complete request config)

      (and (= :post method) (= "/api/alpha/park/cancel" uri))
      (handle-park-cancel request config)

      ;; E-repl-continuations Car 2b: repl buffer polls for ready resumes.
      (and (= :get method) (= "/api/alpha/parked/ready" uri))
      (handle-parked-ready request config)

      ;; E-park-delivery-losses bug 3: ACK a leased ready resume (confirm delivery).
      (and (= :post method) (= "/api/alpha/parked/ready/ack" uri))
      (handle-parked-ready-ack request config)

      ;; E-repl-continuations: outstanding parks (within-turn unification).
      (and (= :get method) (= "/api/alpha/parked" uri))
      (handle-parked request config)

      :else nil)))

(defonce ^:private !installed-handler
  ;; The server retains `installed-handler` across Drawbridge namespace reloads;
  ;; defonce keeps the live target reachable instead of orphaning its atom.
  (atom nil))

(defonce ^:private !handler-builder
  (atom nil))

(defonce ^:private !handler-config
  ;; Private serving construction state. It may contain credentials and must
  ;; never be returned from an HTTP route, status map or log message.
  (atom nil))

(defonce ^:private handler-reconfiguration-lock (Object.))

(declare make-handler)

(def ^:dynamic *restore-clock-decisions?*
  "Whether building a handler restores clock decisions from futon1b. True at
   server start. False for a rebuild of the running handler: the decisions
   are already in clock-store's defonce state, and restoring them reads
   every registered agent's evidence uncached, which held the rebuild lock
   about 20 minutes on 2026-10-04 and left new routes answering 404."
  true)

(defn compose-http-websocket-handler
  "Retain the existing WebSocket handler while rebuilding only HTTP config.

  The factory is captured by the composed handler, so reconfiguration and
  subsequent rebuilds preserve the same WebSocket connections and callbacks."
  [http-handler websocket-handler]
  (let [config (::handler-config (meta http-handler))
        factory (or (::config-builder (meta http-handler)) #(make-handler %))]
    (when-not (and (map? config) (fn? websocket-handler))
      (throw (ex-info "HTTP/WebSocket composition requires captured HTTP config"
                      {:reason :composition-config-unavailable})))
    (letfn [(build [updated]
              (compose-http-websocket-handler (factory updated) websocket-handler))]
      (with-meta
        (fn [request]
          (if (:websocket? request)
            (websocket-handler request)
            (http-handler request)))
        {::handler-config config
         ::config-builder build
         ::rebuild-fn #(build config)}))))

(defn- installed-handler
  [request]
  (if-let [handler @!installed-handler]
    (handler request)
    (json-response 503 {:ok false :error "handler-not-installed"})))

(defn rebuild-handler!
  "Atomically replace the handler served by `start-server!`.

   With no argument, rebuild from the original `make-handler` config captured
   at server installation. With an explicit handler, install that value and
  retain its rebuild function when it was produced by `make-handler`."
  ([]
   (locking handler-reconfiguration-lock
     (if-let [build @!handler-builder]
       (rebuild-handler! (binding [*restore-clock-decisions?* false] (build)))
       (throw (ex-info "installed handler has no rebuild function" {})))))
  ([handler]
   (when-not (fn? handler)
     (throw (ex-info "handler must be invocable" {:handler handler})))
   (locking handler-reconfiguration-lock
     (reset! !installed-handler handler)
     (reset! !handler-builder (::rebuild-fn (meta handler)))
     (reset! !handler-config (::handler-config (meta handler))))
   handler))

(defn reconfigure-handler!
  "Apply a server-owned CONFIG-TRANSFORM to the installed handler config.

  The transform and fresh `make-handler` construction both finish before the
  live handler is swapped. On any exception the handler, config and subsequent
  rebuild source remain unchanged. This is an in-process operator API, not an
  HTTP endpoint. The return value deliberately contains no configuration."
  [config-transform]
  (when-not (fn? config-transform)
    (throw (ex-info "config transform must be invocable"
                    {:reason :config-transform-invalid})))
  (locking handler-reconfiguration-lock
    (let [current @!handler-config]
      (when-not (map? current)
        (throw (ex-info "installed handler has no captured configuration"
                        {:reason :handler-config-unavailable})))
      (let [updated (config-transform current)]
        (when-not (map? updated)
          (throw (ex-info "config transform must return a map"
                          {:reason :handler-config-invalid})))
        (let [factory (or (::config-builder (meta @!installed-handler)) make-handler)
              handler (binding [*restore-clock-decisions?* false] (factory updated))]
          (reset! !installed-handler handler)
          (reset! !handler-builder (::rebuild-fn (meta handler)))
          (reset! !handler-config updated)
          {:ok true
           :status :handler-reconfigured
           :run4-configured? (map? (:run4 updated))})))))

;; ---------------------------------------------------------------------------
;; Bells as 象 turns (E-agency-work-orders W1)
;;
;; A work bell between two registered agents is a request that stays open
;; until answered: it records as a 象 turn (origin "agent", dispatch :none —
;; no reading, no LLM) when the invoke job is created, and the job's done
;; finalize attaches the result as the happened note, which closes the port
;; when the recipient's reply declares a :report or :verify act
;; (futon3c.xiang.turn-acts/answer-bell). Brief bells, auto-bellbacks and
;; unregistered callers record nothing; failed/cancelled/timed-out jobs
;; attach nothing, so a dropped request's port stays open. Both hooks are
;; off the caller's path and never throw into the invoke lifecycle: a
;; failure is logged in the turn service's health and the bell goes on.

(defn- bell-turn-recordable?
  "Whether the invoke job described by M (a creation request or a ledger
   job) opens a 象 port: work mode, one registered agent to another, and not
   an auto-bellback (a bellback never bellbacks, and never opens a port)."
  [m]
  (and (= "work" (invoke-job-mode (:prompt m) (:mode m)))
       (not (auto-bellback-job? m))
       (some? (reg/get-agent (str (:caller m))))
       (some? (reg/get-agent (str (:agent-id m))))))

;; job-id -> 象 record id for the bell turns recorded by this JVM. defonce:
;; survives a Drawbridge reload. A bell recorded before a JVM restart is
;; found by the store scan in `bell-turn-record-id` instead.
(defonce ^:private !bell-turn-ids (atom {}))

(defn- bell-turn-record-id
  "The 象 record id of JOB-ID's bell turn, or nil when none was recorded."
  [svc job-id]
  (or (get @!bell-turn-ids job-id)
      (some (fn [{:keys [id record]}]
              (when (= job-id (:turn_id record)) id))
            (xiang-store/list-records (get-in svc [:config :store]) :limit 500))))

(def ^:dynamic *record-bell-turn!*
  "Test seam for the W1 record hook: when bound, called as (f request
   job-id) instead of the live record-turn! path."
  nil)

(def ^:dynamic *close-bell-turn!*
  "Test seam for the W1 close hook: when bound, called as (f job) instead of
   the live attach-happened! path."
  nil)

(defn- xiang-bell-service []
  (some-> @!handler-config xiang-turn-service))

(defn- maybe-record-bell-turn!
  "Record REQUEST (a freshly created invoke job, id JOB-ID) as a 象 turn
   when it is a work bell between registered agents. Off the request path;
   a failure lands in the service health, the bell goes on."
  [request job-id]
  (when (bell-turn-recordable? request)
    (if-let [f *record-bell-turn!*]
      (f request job-id)
      (future
        (try
          (when-let [svc (xiang-bell-service)]
            (let [{:keys [id]} (xiang-turns/record-turn!
                                svc
                                {:dispatch :none
                                 :origin "agent"
                                 ;; The seat is the RECIPIENT; its session is
                                 ;; known only at finalize, so the record sits
                                 ;; under the placeholder until
                                 ;; attach-happened!'s :agent-session replaces
                                 ;; it (as for REPL first turns).
                                 :agent-id (str (:agent-id request))
                                 :session-id "pending"
                                 :turn-id (str job-id)
                                 :text (str (:prompt request))
                                 :caller (str (:caller request))
                                 ;; Resolved now, as the job context does: the
                                 ;; sender's registered session at ring time.
                                 :caller-session (some-> (reg/get-agent (str (:caller request)))
                                                         :agent/session-id str)})]
              (swap! !bell-turn-ids assoc (str job-id) id)))
          (catch Throwable t
            (try
              (when-let [svc (xiang-bell-service)]
                (xiang-turns/note-health!
                 svc (str job-id ": bell turn not recorded (" (.getMessage t) ")")))
              (catch Throwable _))
            (println (str "[xiang-bells] record-turn! failed for " job-id ": "
                          (.getMessage t)))
            (flush)))))))

(defn- maybe-close-bell-turn!
  "JOB ended done; attach its result as the bell turn's happened note. Only
   jobs that have such a record attach anything — the record lookup, not a
   re-check of registration, is the gate (a caller may have deregistered
   while the job ran). The record future at creation can lose the race
   against a fast job, so a missing record is retried twice off-path before
   giving up. Never throws into finalize."
  [job]
  (if-let [f *close-bell-turn!*]
    (f job)
    (try
      (when-let [svc (xiang-bell-service)]
        (let [job-id (str (:job-id job))
              reply (:result job)
              attempt (fn attempt [tries]
                        (let [id (bell-turn-record-id svc job-id)]
                          (cond
                            (and id (string? reply))
                            (let [r (xiang-turns/attach-happened!
                                     svc id {:reply reply :commits []}
                                     {:agent-session (fn [_] (:session-id job))})]
                              (when (and (= :record-not-found (:reason r)) (pos? tries))
                                ((get-in svc [:config :schedule!])
                                 2 #(attempt (dec tries)))))

                            (and (nil? id) (pos? tries))
                            ((get-in svc [:config :schedule!])
                             2 #(attempt (dec tries)))

                            (nil? id)
                            (xiang-turns/note-health!
                             svc (str job-id ": bell turn record never appeared; port not closed")))))]
          (attempt 2)))
      (catch Throwable t
        (try
          (when-let [svc (xiang-bell-service)]
            (xiang-turns/note-health!
             svc (str (:job-id job) ": bell turn not closed (" (.getMessage t) ")")))
          (catch Throwable _))))))

(defn make-handler
  "Create an HTTP request handler wired to the social pipeline.

   config:
     :registry  — AgentRegistryShape (may include :peripheral-config)
     :patterns  — PatternLibrary

   Returns a Ring handler fn that routes to the social pipeline."
  [config]
  ;; T-jvm-provenance-before-multi-jvm: from the first request on, every
  ;; live load-file into this JVM is recorded and served at
  ;; /api/alpha/provenance. Idempotent across handler rebuilds.
  (provenance/install-load-recording!)
  (let [started-at (Instant/now)
        _ (when *restore-clock-decisions?*
            (when-let [backend (evidence-store-for-config config)]
              (clock-decision/restore-registered! backend)))]
    (with-meta
      (fn [request]
      (try
        (let [method (:request-method request)
              uri (:uri request)]
          (cond
          (and (= :post method) (= "/dispatch" uri))
          (handle-dispatch request config)

          (and (= :post method) (= "/presence" uri))
          (handle-presence request config)

          (and (= :get method) (string? uri) (str/starts-with? uri "/session/"))
          (handle-get-session request config)

          (and (= :post method) (= "/api/alpha/evidence" uri))
          (handle-evidence-create request config)

          (and (= :get method) (= "/api/alpha/evidence" uri))
          (handle-evidence-query request config)

          (and (= :get method) (= "/api/alpha/evidence/count" uri))
          (handle-evidence-count request config)

          ;; Must precede /evidence/:id, which would otherwise treat
          ;; "text-search" as an evidence id.
          (and (= :get method) (= "/api/alpha/evidence/text-search" uri))
          (handle-evidence-text-search request config)

          (and (= :get method) (re-matches #"/api/alpha/evidence/(.+)/chain" uri))
          (let [[_ raw-id] (re-find #"/api/alpha/evidence/(.+)/chain" uri)
                evidence-id (enc/decode-uri-component raw-id)]
            (handle-evidence-chain config evidence-id))

          (and (= :get method) (re-matches #"/api/alpha/evidence/(.+)" uri))
          (let [[_ raw-id] (re-find #"/api/alpha/evidence/(.+)" uri)
                evidence-id (enc/decode-uri-component raw-id)]
            (handle-evidence-entry config evidence-id))

          ;; Walkie-talkie: pattern search
          (and (= :get method) (= "/api/alpha/patterns/search" uri))
          (handle-patterns-search request)

          ;; E-agency-work-orders W1: the work-order ledger
          (and (= :get method) (= "/api/alpha/work-orders" uri))
          (handle-work-orders-list request)

          (and (= :post method)
               (re-matches #"/api/alpha/work-orders/([^/]+)/close" uri))
          (let [[_ raw-id] (re-matches #"/api/alpha/work-orders/([^/]+)/close" uri)]
            (handle-work-order-close request (enc/decode-uri-component raw-id)))

          ;; Walkie-talkie: PSR/PUR/PAR evidence endpoints
          (and (= :post method) (= "/api/alpha/evidence/psr" uri))
          (handle-psr request config)

          (and (= :post method) (= "/api/alpha/evidence/pur" uri))
          (handle-pur request config)

          (and (= :post method) (= "/api/alpha/evidence/par" uri))
          (handle-par request config)

          ;; Walkie-talkie: backpack
          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/backpack/"))
          (let [raw (subs uri (count "/api/alpha/backpack/"))]
            (handle-backpack (enc/decode-uri-component raw)))

          ;; Walkie-talkie: ArSE endpoints
          (and (= :post method) (= "/api/alpha/arse/ask" uri))
          (handle-arse-ask request config)

          (and (= :post method) (= "/api/alpha/arse/answer" uri))
          (handle-arse-answer request config)

          (and (= :get method) (= "/api/alpha/arse/unanswered" uri))
          (handle-arse-unanswered request config)

          (and (= :post method) (= "/api/alpha/invoke" uri))
          (handle-invoke request config)

          (and (= :post method) (= "/api/alpha/invoke/announce" uri))
          (handle-invoke-announce request config)

          (and (= :post method) (= "/api/alpha/bell" uri))
          (handle-bell request config)

          ;; E-pilot-hop-trigger-wiring §(5): agency hop endpoints
          (and (= :post method) (= "/api/alpha/agency/hop" uri))
          (handle-agency-hop request)

          (and (= :post method) (= "/api/alpha/agency/hop-back" uri))
          (handle-agency-hop-back request)

          (and (= :get method) (= "/api/alpha/invoke/jobs" uri))
          (handle-invoke-jobs request)

          (and (= :get method) (re-matches #"/api/alpha/invoke/jobs/([^/]+)" uri))
          (let [[_ raw-id] (re-find #"/api/alpha/invoke/jobs/([^/]+)" uri)
                job-id (enc/decode-uri-component raw-id)]
            (handle-invoke-job job-id))

          (and (= :post method) (= "/api/alpha/invoke/jobs/reap" uri))
          (let [n (reap-stale-invoke-jobs!)]
            (json-response 200 {:ok true :reaped n}))

          (and (= :post method) (re-matches #"/api/alpha/invoke/jobs/([^/]+)/ack" uri))
          (let [[_ raw-id] (re-find #"/api/alpha/invoke/jobs/([^/]+)/ack" uri)
                job-id (enc/decode-uri-component raw-id)]
            (handle-ack-invoke-job job-id request))

          ;; Explicit operator termination — the replacement for the wall-clock
          ;; ceiling (README-agency-cap.md).
          (and (= :post method) (re-matches #"/api/alpha/invoke/jobs/([^/]+)/cancel" uri))
          (let [[_ raw-id] (re-find #"/api/alpha/invoke/jobs/([^/]+)/cancel" uri)
                job-id (enc/decode-uri-component raw-id)]
            (handle-cancel-invoke-job job-id request))

          (and (= :post method) (= "/api/alpha/invoke-stream" uri))
          (handle-invoke-stream request config)

          (and (= :post method) (= "/api/alpha/whistle" uri))
          (handle-whistle request config)

          (and (= :post method) (= "/api/alpha/whistle-stream" uri))
          (handle-whistle-stream request config)

          (and (= :post method) (= "/api/alpha/irc/send" uri))
          (handle-irc-send request config)

          (and (= :post method) (= "/api/alpha/invoke-delivery" uri))
          (handle-invoke-delivery request config)

          (and (= :get method) (= "/api/alpha/irc/history" uri))
          (handle-irc-history request config)

          (and (= :post method) (= "/api/alpha/mission-control" uri))
          (handle-mission-control request config)

          (and (= :post method) (= "/api/alpha/mc/backfill" uri))
          (handle-mc-backfill config)

          (and (= :post method) (= "/api/alpha/mc/sync-mission" uri))
          (handle-mc-sync-mission request config)

          (and (= :get method) (= "/api/alpha/mc/tensions" uri))
          (handle-mc-tensions config)

          (and (= :get method) (= "/api/alpha/mc/devmaps" uri))
          (handle-mc-devmaps config)

          (and (= :get method) (= "/api/alpha/mc/trace" uri))
          (handle-mc-trace request config)

          (and (= :post method) (= "/api/alpha/todo" uri))
          (handle-todo request config)

          ;; Portfolio inference
          (and (= :post method) (= "/api/alpha/portfolio/step" uri))
          (handle-portfolio-step request config)

          (and (= :post method) (= "/api/alpha/portfolio/heartbeat" uri))
          (handle-portfolio-heartbeat request config)

          (and (= :get method) (= "/api/alpha/portfolio/state" uri))
          (handle-portfolio-state config)

          (and (= :get method) (= "/api/alpha/invariants" uri))
          (handle-invariants request config)

          ;; War Machine — strategic synthesis snapshot for the CLJS viewer
          (and (= :get method) (= "/api/alpha/war-machine" uri))
          (handle-war-machine request)

          (and (= :post method)
               (= "/api/alpha/war-machine/strategic-selection" uri))
          (handle-wm-strategic-selection request)

          (and (= :get method) (= "/api/alpha/aif-stack/live" uri))
          (handle-aif-stack-live request config)

          (and (= :post method)
               (= "/api/alpha/war-machine/show-in-emacs" uri))
          (handle-show-in-emacs request)

          (and (= :get method) (= "/api/alpha/missions" uri))
          (handle-missions request config)

          (and (= :get method) (= "/api/alpha/wm/meta-preview" uri))
          (handle-meta-preview)

          (and (= :get method) (= "/api/alpha/wm/meta-latest" uri))
          (handle-meta-latest)

          (and (= :get method) (= "/api/alpha/wm/mission-wants" uri))
          (handle-mission-wants request)

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/missions/")
               (str/ends-with? uri "/wiring"))
          (let [raw (subs uri (count "/api/alpha/missions/")
                         (- (count uri) (count "/wiring")))]
            (handle-mission-wiring config (enc/decode-uri-component raw)))

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/missions/"))
          (let [raw (subs uri (count "/api/alpha/missions/"))]
            (handle-mission-detail config (enc/decode-uri-component raw)))

          (and (= :post method) (= "/api/alpha/agents/auto" uri))
          (handle-agents-auto-register request config)

          (and (= :post method) (= "/api/alpha/agents/restore" uri))
          (handle-agent-restore request config)

          (and (= :post method) (= "/api/alpha/agents" uri))
          (handle-agents-register request config)

          (and (= :post method) (= "/api/alpha/frames/mint-seats" uri))
          (handle-frame-seat-mint request config)

          (and (= :post method) (= "/api/alpha/frames/mint-analyst" uri))
          (handle-analyst-seat-mint request config)

          (and (= :post method) (string? uri)
               (str/starts-with? uri "/api/alpha/agents/")
               (str/ends-with? uri "/rebind"))
          (let [raw (subs uri (count "/api/alpha/agents/")
                         (- (count uri) (count "/rebind")))]
            (handle-agent-rebind config (enc/decode-uri-component raw) request))

          (and (= :post method) (string? uri)
               (str/starts-with? uri "/api/alpha/agents/")
               (str/ends-with? uri "/status"))
          (let [raw (subs uri (count "/api/alpha/agents/")
                         (- (count uri) (count "/status")))]
            (handle-agent-status config (enc/decode-uri-component raw) request))

          (and (= :post method) (string? uri)
               (str/starts-with? uri "/api/alpha/agents/")
               (str/ends-with? uri "/interrupt-invoke"))
          (let [raw (subs uri (count "/api/alpha/agents/")
                         (- (count uri) (count "/interrupt-invoke")))]
            (handle-agent-interrupt-invoke config (enc/decode-uri-component raw) request))

          (and (= :post method) (string? uri)
               (str/starts-with? uri "/api/alpha/agents/")
               (str/ends-with? uri "/reset-session"))
          (let [raw (subs uri (count "/api/alpha/agents/")
                         (- (count uri) (count "/reset-session")))]
            (handle-agent-reset-session config (enc/decode-uri-component raw)))

          (and (= :delete method) (re-matches #"/api/alpha/agents/(.+)" uri))
          (let [[_ agent-id] (re-find #"/api/alpha/agents/(.+)" uri)]
            ;; decode like the reset-session route: 象/猴 ids arrive %-encoded
            (handle-agent-delete config (enc/decode-uri-component agent-id)))

          (and (= :get method) (re-matches #"/api/alpha/agents/(.+)" uri))
          (let [[_ agent-id] (re-find #"/api/alpha/agents/(.+)" uri)]
            (handle-agent-get config agent-id request))

          (and (= :get method) (= "/api/alpha/agents" uri))
          (handle-agents-list config)

          ;; CYDER process endpoints
          (and (= :post method) (string? uri)
               (str/starts-with? uri "/api/alpha/processes/")
               (str/ends-with? uri "/step"))
          (let [raw (subs uri (count "/api/alpha/processes/")
                         (- (count uri) (count "/step")))]
            (handle-process-step config (enc/decode-uri-component raw)))

          (and (= :delete method) (string? uri)
               (re-matches #"/api/alpha/processes/(.+)" uri))
          (let [[_ process-id] (re-find #"/api/alpha/processes/(.+)" uri)]
            (handle-process-delete config (enc/decode-uri-component process-id)))

          (and (= :get method) (string? uri)
               (re-matches #"/api/alpha/processes/(.+)" uri))
          (let [[_ process-id] (re-find #"/api/alpha/processes/(.+)" uri)]
            (handle-process-get config (enc/decode-uri-component process-id)))

          (and (= :get method) (= "/api/alpha/processes" uri))
          (handle-processes-list config)

          ;; Mission inventory endpoint
          ;; Reflection endpoints
          (and (= :get method) (= "/api/alpha/reflect/namespaces" uri))
          (handle-reflect-namespaces request)

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/reflect/ns/")
               (str/ends-with? uri "/full"))
          (let [raw (subs uri (count "/api/alpha/reflect/ns/")
                         (- (count uri) (count "/full")))]
            (handle-reflect-ns-full (enc/decode-uri-component raw)))

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/reflect/ns/"))
          (let [raw (subs uri (count "/api/alpha/reflect/ns/"))]
            (handle-reflect-ns (enc/decode-uri-component raw)))

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/reflect/var/"))
          (let [raw (subs uri (count "/api/alpha/reflect/var/"))
                idx (.indexOf raw "/")]
            (if (pos? idx)
              (handle-reflect-var
                (enc/decode-uri-component (subs raw 0 idx))
                (enc/decode-uri-component (subs raw (inc idx))))
              (json-response 400 {:ok false :error "Expected /api/alpha/reflect/var/:ns/:var"})))

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/reflect/deps/"))
          (let [raw (subs uri (count "/api/alpha/reflect/deps/"))]
            (handle-reflect-deps (enc/decode-uri-component raw)))

          (and (= :get method) (string? uri)
               (str/starts-with? uri "/api/alpha/reflect/java/"))
          (let [raw (subs uri (count "/api/alpha/reflect/java/"))]
            (handle-reflect-java-class (enc/decode-uri-component raw)))

          (and (= :get method) (= "/api/alpha/concepts" uri))
          (handle-concepts request)

          (and (= :get method) (= "/api/alpha/concepts/health" uri))
          (handle-concepts-health)

          (and (= :get method) (= "/api/alpha/enrich/file" uri))
          (handle-enrich-file request config)

          (and (= :get method) (= "/health" uri))
          (handle-health config started-at)

          (and (= :get method) (= "/fulab/encyclopedia/corpuses" uri))
          (handle-encyclopedia-corpuses config)

          (and (= :get method) (re-matches #"/fulab/encyclopedia/([^/]+)/entries" uri))
          (let [[_ corpus] (re-find #"/fulab/encyclopedia/([^/]+)/entries" uri)
                corpus-name (enc/decode-uri-component corpus)]
            (handle-encyclopedia-entries request config corpus-name))

          (and (= :get method) (re-matches #"/fulab/encyclopedia/([^/]+)/entry/(.+)" uri))
          (let [[_ corpus raw-entry-id] (re-find #"/fulab/encyclopedia/([^/]+)/entry/(.+)" uri)
                corpus-name (enc/decode-uri-component corpus)
                entry-id (enc/decode-uri-component raw-entry-id)]
            (handle-encyclopedia-entry config corpus-name entry-id))

          :else
          (or (extra-routes request config)
              (json-response 404 {"error" true
                                  "code" "not-found"
                                  "message" (str "Unknown endpoint: "
                                                (some-> method name str/upper-case)
                                                " " uri)}))))
        (catch clojure.lang.ExceptionInfo e
          (if (and (= :clock/store-busy (:error/code (ex-data e)))
                   (true? (:dispatch/not-created? (ex-data e))))
            (assoc-in (json-response 503 {:ok false :error "clock-store-busy"
                                         :error/code :clock/store-busy
                                         :dispatch/not-created? true})
                      [:headers "Retry-After"] "2")
            (throw e)))
        (catch InterruptedException _
          ;; JVM is tearing down (or a downstream XTDB query thread was
          ;; interrupted). Convert to a clean 503 instead of letting an
          ;; ERROR log + stacktrace surface during graceful shutdown.
          (Thread/interrupted)  ; clear the interrupt flag
          (json-response 503 {:ok false :error "shutting-down"}))))
      {::rebuild-fn #(make-handler config)
       ::handler-config config})))

(defn start-server!
  "Start HTTP server on port. Returns {:server stop-fn :port p :started-at t}.

   Per realtime/verify-after-start (L4, L7): after start(), sleeps briefly
   then probes the port by attempting a TCP connection. Converts silent binding
   failures into immediate, actionable errors.

   Call (:server result) to stop the server (it's the stop function)."
  [handler port]
  (let [!server (atom nil)
        !stopped? (atom false)
        _ (rebuild-handler! handler)
        server (hk/run-server installed-handler {:port port
                                       :legacy-return-value? false
                                       :error-logger (make-http-kit-error-logger !server)})
        _ (reset! !server server)
        stop-fn (fn [& {:keys [timeout] :or {timeout 100}}]
                  ;; Keep `:server` return value as a callable stop fn.
                  ;; Stop is idempotent and suppresses the known http-kit/JDK
                  ;; selector close race (NPE in AbstractSelectableChannel/removeKey).
                  (when (compare-and-set! !stopped? false true)
                    (try
                      (hk/server-stop! server {:timeout timeout})
                      (catch NullPointerException ex
                        (when-not (expected-http-kit-stop-race? ex)
                          (throw ex)))))
                  nil)
        _ (Thread/sleep 100)
        listening? (try
                     (with-open [sock (Socket.)]
                       (.connect sock (InetSocketAddress. "localhost" (int port)) 1000)
                       true)
                     (catch Exception _ false))]
    (if listening?
      (do
        (try (start-parked-on!) (catch Throwable t
                                  (println (str "[parked-on] boot failed: " (.getMessage t)))))
        {:server stop-fn :port port :started-at (str (Instant/now))})
      (do (stop-fn)
          (throw (ex-info "Server started but port is not listening (L7: verify-after-start)"
                          {:port port}))))))
