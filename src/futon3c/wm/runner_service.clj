(ns futon3c.wm.runner-service
  "Single-flight, in-process service for one War Machine durée click.

   The full-loop implementation remains in Futon2. This service owns only
   serving-JVM lifecycle, direct apparatus visibility, and the HTTP-facing
   status projection."
  (:require [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [futon2.aif.c-fold-config :as digest]
            [futon2.data-paths :as data-paths]
            [futon2.aif.meta-injury-store :as injury-store]
            [futon2.aif.load-identity :as load-identity]
            [futon3c.agency.bg-process :as bg-process]
            [futon3c.agency.registry :as reg]
            [futon3c.test-registry.local-port]
            [futon3c.wm.machinery-execution-cohort :as machinery-cohort]
            [futon3c.wm.meta-self-heal-adapters :as self-heal-adapters]
            [futon3c.wm.ordinary-click-budget :as ordinary-budget]
            [futon3c.wm.run4-historical-projection :as run4-historical]
            [futon3c.wm.run4-terminal-projection :as run4-terminal])
  (:import [java.security MessageDigest]
           [java.time Instant]
           [java.util UUID]
           [java.nio ByteBuffer]
           [java.nio.channels FileChannel]
           [java.nio.file Files StandardCopyOption StandardOpenOption]))

(def war-machine-agent-id "war-machine")

(def ordinary-click-triggers
  "The complete trigger vocabulary admitted by the rationed ordinary-click
   entrypoint.  Commissioned clicks have a separate admission contract."
  #{:duree-click-on-demand})

(defn- run4-option? [k]
  (let [field (if (keyword? k) (subs (str k) 1) k)]
    (and (string? field)
         (or (= "run4-pin-ref" field)
             (str/starts-with? field "run4/")
             (contains? #{"run4-attempt-id" "run4-task-pin-text"
                          "run4-task-pin-ports" "run4-trusted-boundary-fn"} field)))))

(defn run4-pin-refusal
  "Check both option maps before projecting or replacing a stored payload.
   Presence alone is sufficient, including a nil or blank pin reference."
  [opts]
  (let [fields (->> [opts (:acceptance-payload opts)]
                    (filter map?)
                    (mapcat keys)
                    (filter run4-option?)
                    distinct
                    vec)]
    (when (seq fields)
      {:status 400 :error :wm-click-run4-pin-refused :fields fields})))

(defn ordinary-hand-target-refusal
  "Check the submitted keys and any retained acceptance payload before
   decoding or replacing either. Even a blank or nil field is supplied."
  [opts]
  (let [payload (:acceptance-payload opts)
        fields (filterv #(or (contains? opts %)
                             (and (map? payload) (contains? payload %)))
                        [:task :flight-edn :flight])]
    (when (seq fields)
      {:status 400 :error :wm-click-hand-target-refused :fields fields})))

(defn admit-ordinary-click-trigger!
  "Return OPTS with its ordinary trigger normalized, or throw before click
   lifecycle state exists.  A missing trigger denotes the ordinary on-demand
   trigger; arbitrary caller keywords are never admitted by default."
  [opts]
  (let [trigger (or (:trigger opts) :duree-click-on-demand)]
    (when-not (contains? ordinary-click-triggers trigger)
      (throw (ex-info "WM ordinary click refused: unsupported trigger"
                      {:status 400
                       :error :wm-click-trigger-unsupported
                       :trigger trigger
                       :accepted-triggers ordinary-click-triggers})))
    (assoc opts :trigger trigger)))

(def initial-status
  {:running? false
   :click-id nil
   :phase nil
   :phase-transition nil
   :phase-at nil
   :attempt-id nil
   :started-at nil
   :last-result nil
   :registry-publication nil})

(defonce !status
  (atom initial-status))

(defonce ^:private !completion
  ;; Completion is deliberately separate from the HTTP status projection.
  ;; Tests and callers may reset or sample !status while the worker is still
  ;; unwinding; that must not erase the only join handle for the actual thread.
  (atom nil))

(defonce ^:private acceptance-lock (Object.))
(defonce ^:private !post-release-retries (atom clojure.lang.PersistentQueue/EMPTY))

(defn configured-paths
  "Resolve click-path authorities from the serving process configuration."
  ([data-root code-root]
   (configured-paths data-root code-root (System/getProperty "user.home")))
  ([data-root code-root home]
   (let [code-root (or (some-> code-root str not-empty) (str (io/file home "code")))
         futon2-data (data-paths/configured-data-root data-root code-root)
         futon2-repo (str (io/file code-root "futon2"))
         futon3c-repo (str (io/file code-root "futon3c"))
         p4ng-repo (str (io/file code-root "p4ng"))]
     {:click-acceptance-dir (str (io/file futon3c-repo "data" "wm-click-acceptances"))
      :click-run-binding-dir (str (io/file futon3c-repo "data" "wm-click-run-bindings"))
      :run-record-dir (str (io/file futon2-data "wm-runs"))
      :run4-terminal-projection-dir
      (str (io/file futon3c-repo "data" "wm-run4-terminal-projections"))
      :run4-historical-projection-dir
      (str (io/file futon3c-repo "data" "wm-run4-historical-projections"))
      :p4ng-repo p4ng-repo
      :futon2-repo futon2-repo
      :route-check-script (str (io/file futon2-repo "scripts" "wm_route_check.py"))})))

(def ^:private configured-serving-paths
  (configured-paths (System/getenv "FUTON2_DATA_ROOT")
                    (System/getenv "FUTON_WM_CODE_ROOT")))

(defonce ^:private !medic-authority-provider
  ;; Application-installed, process-local authority source. Request data can
  ;; neither install nor override it. The nil default preserves default deny.
  (atom {:generation 0 :provider nil}))

(defn install-medic-authority-provider!
  "Install a trusted process-local provider only while the service is idle.
  PROVIDER returns an authority context; it is never serialized."
  [provider]
  (when-not (or (nil? provider) (ifn? provider))
    (throw (ex-info "Medic authority provider must be callable or nil"
                    {:error :meta-medic-authority-provider-invalid})))
  (locking acceptance-lock
    (when (or (:running? @!status) (seq @!post-release-retries)
              (some-> @!completion :thread .isAlive))
      (throw (ex-info "Medic authority provider installation requires idle service"
                      {:error :meta-medic-authority-provider-busy})))
    (swap! !medic-authority-provider
           (fn [{:keys [generation]}]
             {:generation (inc generation) :provider provider}))))

(defn- acquire-medic-authority
  ([opts] (acquire-medic-authority opts ::initial))
  ([opts expected]
  (let [{:keys [generation provider]} @!medic-authority-provider
        ;; Request-supplied contexts, resolutions and derived verifiers are
        ;; always discarded before consulting the application provider.
        clean (dissoc opts :meta-medic-authority-context
                      :meta-medic-authority-resolution
                      :meta-medic-authority-verifier)
        resolved (if provider
                   ((requiring-resolve
                     'futon2.aif.meta-medic-authority/resolve-context)
                    (provider))
                   {:status :absent})
        _ (when (= :refused (:status resolved))
            (throw (ex-info "Medic authority provider refused"
                            {:status 503
                             :error (:reason resolved)
                             :before-ration-spend? true})))
        identity {:generation generation
                  :authority (if (= :ready (:status resolved))
                               (:identity resolved)
                               {:status :absent})}
        resolution (:resolution resolved)
        ;; P1 single shared resolution: when no provider resolution exists we
        ;; must NOT install a deny-all placeholder verifier. The pre-ration
        ;; preflight (meta-self-heal-preflight!) runs BEFORE the runtime, and
        ;; futon2.aif.meta-self-heal-production/medic-authority-verifier
        ;; prefers an opts verifier over the standing resolver — a deny-all
        ;; placeholder here made every no-provider click refuse with
        ;; :meta-self-heal/ledger-unreadable against valid pinned ledger bytes
        ;; (live refusal run 2026-10-31-bc036e43-6bd8-40db-aaa2-2002da1654cd).
        ;; With no verifier installed, every read path composes the standing
        ;; resolver, which is itself fail-closed (unknown/doctored authority
        ;; and tampered bytes refuse).
        verifier (when resolution
                   ((requiring-resolve
                     'futon2.aif.meta-medic-authority/resolution-verifier)
                    resolution))]
    (when (and (not= ::initial expected) (not= expected identity))
      (throw (ex-info "Medic authority changed between admission and worker"
                      {:status 503 :error :meta-medic-authority-context-drift
                       :before-ration-spend? true})))
    (cond-> (assoc clean :meta-medic-authority-identity identity)
      resolution (assoc :meta-medic-authority-resolution resolution
                        :meta-medic-authority-verifier verifier)))))

(defn- assert-provider-current! [opts]
  (let [expected (:meta-medic-authority-identity opts)
        actual-generation (:generation @!medic-authority-provider)]
    (when-not (= (:generation expected) actual-generation)
      (throw (ex-info "Medic authority changed before click admission"
                      {:status 503 :error :meta-medic-authority-context-drift
                       :before-ration-spend? true})))
    true))

(defn- serializable-click-opts [opts]
  (let [clean (-> opts
                  (dissoc :ordinary-click/issue! :phase-log-fn
                          :meta-medic-authority-context
                          :meta-medic-authority-resolution
                          :meta-medic-authority-verifier))]
    (when (or (some fn? (tree-seq coll? seq clean))
              (some #(and (map? %) (or (contains? % :trust)
                                       (contains? % :artifacts)))
                    (tree-seq coll? seq clean)))
      (throw (ex-info "Click acceptance payload contains executable authority material"
                      {:status 400 :error :wm-click-authority-not-serializable
                       :before-ration-spend? true})))
    clean))

(defn- acceptance-payload [opts]
  (serializable-click-opts
   (cond-> (or (:acceptance-payload opts) opts)
     (:meta-medic-authority-identity opts)
     (assoc :meta-medic-authority-identity
            (:meta-medic-authority-identity opts)))))

(declare click!)

(def ^:private post-release-retry-key-fields
  [:injury-id :repair-id :attempt])

(defn- post-release-retry-key [request]
  (when (every? #(some? (get request %)) post-release-retry-key-fields)
    (mapv request post-release-retry-key-fields)))

(defn- enqueue-coalesced-retry
  "PostReleaseRetryCoalescing.enqueue: replace a queued request with the same
  complete transaction key at its first position; distinct and unkeyed
  requests retain FIFO append order."
  [queue request]
  (if-let [request-key (post-release-retry-key request)]
    (let [[coalesced replaced?]
          (reduce (fn [[result replaced?] queued]
                    (if (= request-key (post-release-retry-key queued))
                      (if replaced?
                        [result true]
                        [(conj result request) true])
                      [(conj result queued) replaced?]))
                  [clojure.lang.PersistentQueue/EMPTY false]
                  queue)]
      (if replaced? coalesced (conj coalesced request)))
    (conj queue request)))

(defn- enqueue-post-release-retry! [request]
  (when-let [refusal (run4-pin-refusal request)]
    (throw (ex-info "WM retry refused: RUN4 pin supplied" refusal)))
  (swap! !post-release-retries enqueue-coalesced-retry request)
  request)

(defn- fill-absent
  "Add each identity the caller did not supply. An explicit cast, session or
   worktree in the click options wins; only nil or missing keys are filled."
  [opts identities]
  (reduce-kv (fn [m k v] (if (some? (get m k)) m (assoc m k v)))
             opts identities))

(declare retry-click-status)

(defn- configure-self-heal-ports
  "Click wm-click-c78d0f27 (2026-10-19): the adapter has always resolved the
   cast and repository, but only the port functions were forwarded, so the
   work order reached coordinator/prepare without sessions or a worktree and
   every self-heal click refused there. The identities are forwarded with the
   ports."
  [opts]
  (if (:self-heal-concrete-ports? opts)
    opts
    (let [base (assoc opts
                      :meta-injury-ledger-path
                      (or (:meta-injury-ledger-path opts)
                          (str injury-store/default-root "/ledger.edn"))
                      :meta-repair-transaction-path
                      (or (:meta-repair-transaction-path opts)
                          (str injury-store/default-root "/transaction.edn"))
                      :queue-retry-fn enqueue-post-release-retry!
                      ;; One-click frontier (2026-10-22, futon2 3e17ebedb):
                      ;; read-only durable child status for the coordinator's
                      ;; :retry-click-status-fn port, backed by this service's
                      ;; own acceptance bytes.
                      :retry-click-status-fn retry-click-status)
          resolved (self-heal-adapters/ports base)]
      (if (= :ready (:status resolved))
        ;; F8 (click wm-click-2b1d568c, 2026-10-19): the adapter supplies
        ;; :meta-acceptance-run-fn since F4b, and readiness requires it since
        ;; F4a; it has to be forwarded here or every self-heal click refuses
        ;; :acceptance-run-port.
        (merge (fill-absent base (:work-order-identities resolved))
               ;; M10b-3 (2026-10-20): the adapter also exposes
               ;; :retry-click-id-fn, the minting function the futon2
               ;; coordinator needs to re-queue an inconclusive retry under a
               ;; fresh click id. Forward it or every requeue refuses
               ;; :coordinator/retry-click-id-unavailable.
               (select-keys resolved [:agency-invoke-fn :repair-enact-fn
                                      :repair-retry-fn :meta-diagnosis-fn
                                      :meta-acceptance-fn
                                      :meta-acceptance-review-fn
                                      :meta-acceptance-run-fn
                                      :retry-click-id-fn
                                      :repair-integration-equivalent-fn
                                      :retry-click-status-fn])
               {:self-heal-concrete-ports? true
                :self-heal-serving-readiness (:readiness resolved)})
        (assoc base :self-heal-serving-readiness resolved)))))

(def ^:dynamic *click-acceptance-dir*
  (:click-acceptance-dir configured-serving-paths))

(defn- acceptance-file [click-id]
  (io/file *click-acceptance-dir*
           (str "click-" (str/replace (str click-id) #"[^A-Za-z0-9._-]" "_") ".edn")))

(defn- idempotency-file [key]
  (io/file *click-acceptance-dir* "idempotency" (str (digest/sha256 key) ".edn")))

(defn- atomic-edn! [target value]
  (let [target (io/file target)
        tmp (io/file (.getParentFile target)
                     (str "." (.getName target) "." (UUID/randomUUID) ".tmp"))]
    (io/make-parents target)
    (try
      (with-open [out (java.io.FileOutputStream. tmp)]
        (.write out (.getBytes (str (pr-str value) "\n") "UTF-8"))
        (.sync (.getFD out)))
      (Files/move (.toPath tmp) (.toPath target)
                  (into-array StandardCopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      value
      (finally (Files/deleteIfExists (.toPath tmp))))))

(defn parent-verdict
  "Project the parent's verdict from its exact retained child completion."
  [state]
  (if-not (contains? state :child)
    {:status :not-applicable :reason :no-child}
    (case (get-in state [:child :completion :status])
      :pending {:status :not-checked :reason :child-pending}
      :complete (or (get-in state [:child :completion :verdict])
                    {:status :not-checked :reason :child-verdict-absent})
      {:status :not-checked :reason :child-completion-unreadable
       :completion-status (get-in state [:child :completion :status])})))

(defn- read-click-state [click-id]
  (let [file (acceptance-file click-id)]
    (if (.exists file)
      (try (edn/read-string (slurp file))
           (catch Throwable t
             {:schema :wm/click-state-v1 :click-id click-id :status :invalid
              :reason :click-state-unreadable :message (ex-message t)}))
      {:schema :wm/click-state-v1 :click-id click-id :status :not-found})))

(defn click-status
  "Read the durable state of exactly CLICK-ID. Never consults :last-result."
  [click-id]
  (let [state (read-click-state click-id)]
    (cond-> state
      (contains? state :child) (assoc :parent-verdict (parent-verdict state)))))

(defn- file-sha256-hex
  "Exact SHA256 of FILE's bytes as it lies on disk, lowercase hex. This is
   the evidence-pin digest the futon2 coordinator's observation will cite."
  [^java.io.File file]
  (with-open [in (java.io.FileInputStream. file)]
    (let [digest (MessageDigest/getInstance "SHA-256")
          buf (byte-array 8192)]
      (loop []
        (let [n (.read in buf)]
          (when (pos? n)
            (.update digest buf 0 n)
            (recur))))
      (apply str (map #(format "%02x" %) (.digest digest))))))

(defn- present-run-record-reference? [value]
  (letfn [(present? [v]
            (cond
              (nil? v) false
              (string? v) (not (str/blank? v))
              (coll? v) (boolean (seq v))
              (= :absent v) false
              :else true))
          (walk [v]
            (cond
              (map? v)
              (boolean
               (some (fn [[k child]]
                       (or (and (keyword? k)
                                (str/includes? (name k) "run-record")
                                (not (#{:run-record-status :run-record-absence} k))
                                (present? child))
                           (walk child)))
                     v))
              (coll? v) (boolean (some walk v))
              :else false))]
    (walk value)))

(defn retry-click-status
  "Read-only :retry-click-status-fn port for the futon2 meta-repair
   coordinator (futon2 3e17ebedb): the durable service-side status of one
   meta-retry child click, backed by this service's own acceptance bytes.

   A durably recorded failure of exactly CLICK-ID is reported, as is any
   completed click with a typed runtime-disposition reason that durably records
   the runner returned no run record and contains no conflicting run-record
   reference. In both cases the
   record must carry the :wm/click-state-v1 schema, its stored :click-id
   must match the requested identity, and its status must match the shape. The
   record's own :result flows through verbatim — nothing is synthesized —
   and the :evidence-pin seals the exact acceptance file bytes (SHA256).

   A queued, running, ordinarily completed, not-found, unreadable (torn/garbage)
   record, or one whose stored identity does not match the requested click,
   is not a durable non-success and returns nil; the coordinator then honestly
   leaves the retry :awaiting-retry instead of observing an unsourced
   failure."
  [click-id]
  (let [state (click-status click-id)]
    (when (and (= :wm/click-state-v1 (:schema state))
               (= click-id (:click-id state))
               (or (= :failed (:status state))
                   (and (= :completed (:status state))
                        (keyword? (get-in state [:result :runtime-disposition :reason]))
                        (= :absent (get-in state [:result :run-record-status]))
                        (= :runner-did-not-return-run-record
                           (get-in state [:result :run-record-absence]))
                        (not (present-run-record-reference? state)))))
      (let [file (acceptance-file click-id)]
        (cond-> {:status (:status state)
                 :result (:result state)
                 :evidence-pin {:path (.getPath file)
                                :sha256 (file-sha256-hex file)}}
          (= :completed (:status state))
          (assoc :run-record-status (get-in state [:result :run-record-status])
                 :run-record-absence (get-in state [:result :run-record-absence])
                 :run-record-reference-conflict? false))))))

(defn- persist-click-state! [click-id f]
  (locking acceptance-lock
    (atomic-edn! (acceptance-file click-id) (f (read-click-state click-id)))))

(defn apply-child-verdict
  "Apply a requirements verdict only to an exact completed child whose
   provisional verdict still says that requirements have not run."
  [state verdict]
  (let [child (:child state)
        completion-status (get-in state [:child :completion :status])
        existing (get-in state [:child :completion :verdict])
        refusal (cond
                  (nil? child) {:reason :no-child}
                  (not= :complete completion-status)
                  {:reason :child-not-complete
                   :completion-status completion-status}
                  (not= {:status :not-checked :reason :requirements-not-run}
                        existing)
                  {:reason :verdict-already-recorded :existing existing})]
    (if refusal
      (assoc-in state [:child :verdict-refusal] refusal)
      (-> state
          (assoc-in [:child :completion :verdict] verdict)
          (update :child dissoc :verdict-refusal)))))

(defn- child-verdict-result [click-id state]
  {:click-id click-id
   :child-verdict (get-in state [:child :completion :verdict])
   :verdict-refusal (get-in state [:child :verdict-refusal])
   :parent-verdict (parent-verdict state)})

(defn- canonical-path [path]
  (when (string? path)
    (.getCanonicalPath (io/file path))))

(defn- keywordize-edn-strings
  "`wm_run_alert.py` writes its verdict with every keyword quoted as a string
   (`{\":run-record\" \"...\" \":verdicts\" {\":Q1\" \":holds\"}}`), so read the
   producer's form: a string beginning with a colon is the keyword it names."
  [value]
  (cond
    (map? value) (into {} (map (fn [[k v]] [(keywordize-edn-strings k)
                                           (keywordize-edn-strings v)]))
                       value)
    (sequential? value) (mapv keywordize-edn-strings value)
    (and (string? value) (> (count value) 1) (= \: (first value)))
    (keyword (subs value 1))
    :else value))

(defn record-child-verdict!
  "Carry a requirements sidecar's verdict into its exact completed child.
   The sidecar is retained producer evidence; Q1--Q10 are not recomputed."
  [parent-click-id verdict-file]
  (let [initial (read-click-state parent-click-id)]
    (cond
      ;; An ordinary click remains byte-identical: there is no child record to
      ;; which a refusal could be durably attached.
      (not (contains? initial :child))
      (child-verdict-result parent-click-id
                            (apply-child-verdict initial nil))

      ;; Structural eligibility precedes evidence-file interpretation. A
      ;; pending child, or one with a final verdict, cannot be authorized by
      ;; changing the supplied file.
      (or (not= :complete (get-in initial [:child :completion :status]))
          (not= {:status :not-checked :reason :requirements-not-run}
                (get-in initial [:child :completion :verdict])))
      (child-verdict-result
       parent-click-id
       (persist-click-state! parent-click-id
                             #(apply-child-verdict % nil)))

      :else
      (let [loaded (try
                     {:value (keywordize-edn-strings
                              (edn/read-string (slurp verdict-file)))
                      :canonical-verdict-file (canonical-path verdict-file)}
                     (catch Throwable t {:error t}))]
        (if-let [error (:error loaded)]
          (let [after (persist-click-state!
                       parent-click-id
                       #(assoc-in % [:child :verdict-refusal]
                                  {:reason :verdict-file-unreadable
                                   :message (ex-message error)}))]
            (child-verdict-result parent-click-id after))
          (let [record (:value loaded)
                expected (get-in initial [:child :completion :run-record])
                actual (:run-record record)
                expected-path (try (canonical-path expected)
                                   (catch Throwable _ nil))
                actual-path (try (canonical-path actual)
                                 (catch Throwable _ nil))
                after (persist-click-state!
                       parent-click-id
                       (fn [state]
                         (if (and expected-path actual-path
                                  (= expected-path actual-path))
                           (apply-child-verdict
                            state
                            {:status (if (:conforms record) :passed :failed)
                             :verdicts (:verdicts record)
                             :checked-at (:checked-at record)
                             :verdict-file (:canonical-verdict-file loaded)})
                           (assoc-in state [:child :verdict-refusal]
                                     {:reason :verdict-run-record-mismatch
                                      :child-run-record expected
                                      :verdict-run-record actual}))))]
            (child-verdict-result parent-click-id after)))))))

(defn- bind-child! [parent-click-id retry]
  (persist-click-state!
   parent-click-id
   (fn [state]
     (let [existing (get-in state [:child :click-id])
           attempted (:retry-click retry)]
       (cond
         (and existing (not= existing attempted))
         (assoc state :child-conflict {:existing existing :attempted attempted})

         existing state

         :else
         (assoc state :child
                {:schema :wm/click-child-v1
                 :click-id attempted
                 :repair-id (:repair-id retry)
                 :attempt (:attempt retry)
                 :patch-sha (:patch-sha retry)
                 :completion {:status :pending}
                 :bound-at (str (Instant/now))}))))))

(defn- complete-child! [parent-click-id child-click-id summary]
  (persist-click-state!
   parent-click-id
   (fn [state]
     (if (= child-click-id (get-in state [:child :click-id]))
       (assoc-in state [:child :completion]
                 {:status :complete
                  :completed-at (str (Instant/now))
                  :outcome (:outcome summary)
                  :run-record (:run-record summary)
                  :verdict {:status :not-checked :reason :requirements-not-run}})
       (assoc-in state [:child :completion-mismatch]
                 {:child-click-id child-click-id :outcome (:outcome summary)})))))

(def ^:dynamic *click-run-binding-dir*
  (:click-run-binding-dir configured-serving-paths))

(def ^:dynamic *run-record-dir*
  (:run-record-dir configured-serving-paths))

(def ^:dynamic *run4-terminal-projection-dir*
  (:run4-terminal-projection-dir configured-serving-paths))

(def ^:dynamic *run4-historical-projection-dir*
  (:run4-historical-projection-dir configured-serving-paths))

(def ^:dynamic *resolve-var*
  "Resolver seam for tests. Production always delegates to requiring-resolve."
  requiring-resolve)

(def ^:dynamic *source-readiness*
  "Read-only production source verifier. Isolated runner tests bind their
   explicit readiness dependency; request opts cannot replace this function."
  load-identity/composition-status)

(defn- verify-source-readiness!
  []
  (let [r (try (*source-readiness*)
               (catch Throwable t
                 {:status :unavailable :reason :source-verifier-failed
                  :error-class (.getName (class t))}))]
    (when-not (= :current (:status r))
      (throw (ex-info "WM click source composition is unavailable"
                      {:status 503 :error :wm-click-launch-unavailable
                       :before-ration-spend? true :readiness r})))
    r))

(def ^:dynamic *admission-wait-ms*
  "Maximum time click! holds its caller while the runner has neither admitted
   nor refused the click. The worker remains live after this bound and its
   authoritative state remains observable through status/GET."
  30000)

(def ^:dynamic *before-medic-admission-lock-hook*
  "Hermetic race seam. Production is nil; no external effect is installed."
  nil)

(def ^:dynamic *click-run-binding-persist-stage-hook*
  "Fault-injection seam. Stages are :temp-forced before rename and :renamed
   after authoritative replacement but before directory force."
  nil)

(def ^:dynamic *generate-report-card!*
  "Injection seam around futon2's in-JVM report-card generator."
  (fn [run-record]
    (if-let [generate! (*resolve-var* 'wm-report-card/generate!)]
      (generate! run-record)
      (throw (ex-info "WM report-card generator unavailable"
                      {:reason :report-card-generator-unavailable})))))

(def ^:private publish-chain-command
  (str "cd " (:p4ng-repo configured-serving-paths) " && "
       "./publish-job.py wm-run-cards -- ./publish-wm-runs.py && "
       "./publish-job.py wip-index -- python3 ./publish-wip-index.py && "
       "./publish-job.py wip-nav -- bash ./publish-wip-nav.sh"))

(def ^:dynamic *launch-report-card-publish!*
  "Injection seam for the durable, non-blocking publication launch."
  (fn [run-id]
    (bg-process/launch! {:cmd publish-chain-command
                         :agent-id war-machine-agent-id
                         :label (str "publish WM report card " run-id)
                         :dir (:p4ng-repo configured-serving-paths)})))

(def ^:private route-check-script (:route-check-script configured-serving-paths))

(defn- shell-quote [s] (str "'" (str/replace (str s) "'" "'\\''") "'"))

(def ^:dynamic *launch-route-check!*
  "Injection seam for the durable, non-blocking L2 route certificate launch
  (futon2 scripts/wm_route_check.py writes <binding>.route.edn)."
  (fn [binding-path click-id]
    (bg-process/launch! {:cmd (str "python3 -I " route-check-script
                                   " --binding " (shell-quote binding-path))
                         :agent-id war-machine-agent-id
                         :label (str "route check " click-id)
                         :dir (:futon2-repo configured-serving-paths)})))

(def click-test-reader-env
  "Set in the serving JVM's env, it names the seat that reads a closed want
  click's test (item 7 step 3c-ii); unset or blank, no test is launched."
  "FUTON_WM_TEST_READER_AGENT")

(def ^:dynamic *getenv*
  "Injection seam for the serving process env read at click end."
  (fn [name] (System/getenv name)))

(defn click-test-command
  "The shell command that runs one closed click's test in its own short JVM
  (futon2.aif.want-click-trial-main; it inherits this JVM's env)."
  [run-record-path]
  (str "clojure -M -m futon2.aif.want-click-trial-main " (shell-quote run-record-path)))

(def ^:dynamic *launch-click-test!*
  "Injection seam for the durable, non-blocking click-test launch. AUTHOR,
  the click's resolved author seat, is passed as FUTON_WM_AUTHOR_AGENT: the
  serving JVM's env does not carry it (a click's cast comes from its request
  or the automatic cast), and the test refuses a reader that is the author."
  (fn [run-record-path click-id author]
    (bg-process/launch! (cond-> {:cmd (click-test-command run-record-path)
                                 :agent-id war-machine-agent-id
                                 :label (str "click test " click-id)
                                 :dir (:futon2-repo configured-serving-paths)}
                          (and (string? author) (not (str/blank? author)))
                          (assoc :env {"FUTON_WM_AUTHOR_AGENT" author})))))

(defn launch-click-test-after-close!
  "Launch the test of a closed click beside its route check, only when
  FUTON_WM_TEST_READER_AGENT is set and the click returned a run record
  path; AUTHOR is the click's author seat. Never awaited; the entry itself refuses a click that is not a want
  click. Returns nil when nothing was launched, else the launch or its
  failure; it never throws and never touches the click's result."
  [run-record-path click-id author]
  (let [reader (*getenv* click-test-reader-env)]
    (when (and (string? reader) (not (str/blank? reader))
               (string? run-record-path) (not (str/blank? run-record-path)))
      (try
        {:status :launched
         :job (select-keys (*launch-click-test!* run-record-path click-id author)
                           [:id :pid :out-file :started-at])}
        (catch Throwable throwable
          {:status :failed
           :error-class (.getName (class throwable))
           :message (or (ex-message throwable) (.getName (class throwable)))})))))

(defn status
  "Return the current click service status."
  []
  (assoc @!status
         :ordinary-click-budget
         (try
           ((requiring-resolve 'futon3c.wm.ordinary-click-budget/availability))
           (catch Throwable throwable
             {:status :unavailable
              :reason :budget-status-failed
              :error (or (ex-message throwable)
                         (.getName (class throwable))) }))
         :serving-runner-code
         (try
           (if-let [status-fn (*resolve-var* 'futon3c.wm.code-identity/status)]
             (status-fn)
             {:availability :unavailable :reason :identity-status-unresolvable})
           (catch Throwable throwable
             {:availability :unavailable
              :reason :identity-status-failed
              :error (or (ex-message throwable)
                         (.getName (class throwable)))}))))

(defn- ensure-apparatus!
  [agent-id]
  (or
   (reg/get-agent agent-id)
   (when (= war-machine-agent-id agent-id)
     (when-let [ensure! (*resolve-var*
                         'futon3c.wm.scheduler/ensure-war-machine-agent!)]
       (ensure!)))))

(defn- phase-activity
  [event click-id]
  (str (name (or (:phase event) :unknown))
       " "
       (or (:attempt-id event) click-id)))

(defn- publication-result!
  [click-id stage result]
  (swap! !status
         (fn [current]
           (if (= click-id (:click-id current))
             (assoc current :registry-publication
                    (assoc result :stage stage))
             current))))

(defn- publish-registry!
  "Publish the secondary registry projection after the authoritative service
   transition. Publication failure is loud and recorded, but cannot roll the
   in-process lifecycle backward or replace its terminal result."
  [click-id stage publish!]
  (try
    (publish!)
    (publication-result! click-id stage {:status :published})
    true
    (catch Throwable throwable
      (let [failure {:status :failed
                     :error-class (.getName (class throwable))
                     :cause (or (ex-message throwable)
                                (.getName (class throwable)))}]
        (publication-result! click-id stage failure)
        (binding [*out* *err*]
          (println "[wm-click] registry publication failed"
                   (pr-str (assoc failure
                                  :click-id click-id
                                  :stage stage))))
        false))))

(defn- report-phase!
  [agent-id click-id event]
  ;; The service projection is the lifecycle authority. Cross that boundary
  ;; before attempting the slower, fallible registry publication.
  (swap! !status
         (fn [current]
           (if (= click-id (:click-id current))
             (cond-> (assoc current
                            :phase (:phase event)
                            :phase-transition (:transition event)
                            :phase-at (:at event)
                            :registry-publication
                            {:status :pending :stage :phase})
               (:attempt-id event) (assoc :attempt-id (:attempt-id event)))
             current)))
  (let [activity (phase-activity event click-id)]
    (publish-registry!
     click-id :phase
     (fn []
       (ensure-apparatus! agent-id)
       (reg/update-agent!
        agent-id
        :agent/status :invoking
        :agent/invoke-activity activity
        :agent/invoke-started-at
        (or (:agent/invoke-started-at (reg/get-agent agent-id))
            (Instant/now)))))))

(defn- report-idle!
  [agent-id]
  ;; Clear the runner's legacy external-invoke source as well as the direct
  ;; fields. The runner may keep emitting those harmless duplicate reports;
  ;; the service's close boundary is authoritative for in-process lifecycle.
  (reg/mark-agent-idle! agent-id)
  (reg/clear-external-invoke! agent-id "wm-full-loop"))

(defn- configured-runner-opts
  [opts]
  (let [run-record-dir (:run-record-dir configured-serving-paths)
        ;; The want precision producer deliberately has no local fallback:
        ;; certified zero history requires a census over the serving run
        ;; records.  The service is the natural owner of those production
        ;; paths, so every live click supplies the census and its durable
        ;; cache unless a commissioned caller provides an isolated one.
        bound-opts (-> opts
                       (update :want-selection-census
                               #(or % {:dir run-record-dir
                                       :cache-file
                                       (str (io/file run-record-dir
                                                     "want-selection-census-cache.edn"))
                                       ;; A cache file without an explicit
                                       ;; cold-read bound is a typed census
                                       ;; refusal, not a configured census.
                                       ;; The live producer must be able to
                                       ;; establish its first durable cache;
                                       ;; later runs then read only misses.
                                       :max-uncached-bytes Long/MAX_VALUE}))
                       machinery-cohort/apply-binding
                       configure-self-heal-ports)]
    (try
      ;; Do not load a missing runner while preparing a request: that would
      ;; capture current disk bytes before admission could observe its absence.
      (if-let [config-fn (if (identical? *resolve-var* requiring-resolve)
                          (some-> (find-ns 'futon2.aif.full-loop-runner)
                                  (ns-resolve 'config))
                          (*resolve-var* 'futon2.aif.full-loop-runner/config))]
        (config-fn bound-opts)
        bound-opts)
      (catch Throwable _
        bound-opts))))

(defn prepare-aligned-runner-opts!
  "Validate the specification authority envelope for one worker.

  Futon2 constructs the carrier after its authoritative observations exist
  and before task selection. The service supplies identities and authority;
  it never guesses observation pins or substitutes fixture evidence."
  [click-id opts]
  (let [authority (:wm/aligned-authority opts)]
    (when-not (and (string? (:run-id opts)) (seq (:run-id opts))
                   (string? click-id) (seq click-id)
                   (map? authority)
                   (every? #(and (string? %) (seq %))
                           [(:lean-revision authority)
                            (:hazel-engine-revision authority)
                            (:hazel-rooms-revision authority)]))
      (throw (ex-info "WM aligned authority envelope is incomplete"
                      {:status 409 :error :wm-aligned-authority-incomplete})))
    opts))

(defn meta-self-heal-preflight!
  "Observe self-heal readiness before ordinary click identity allocation.

  An ordinary route retains F2a's typed dedicated-self-heal absence; actual
  readiness failures still refuse before the ration callback."
  [opts]
  (let [configured (assoc opts
                          :meta-injury-ledger-path
                          (or (:meta-injury-ledger-path opts)
                              (str injury-store/default-root "/ledger.edn"))
                          :meta-repair-transaction-path
                          (or (:meta-repair-transaction-path opts)
                              (str injury-store/default-root "/transaction.edn"))
                          :meta-self-heal/readiness-route :ordinary)
        readiness-fn (try
                       (*resolve-var*
                        'futon2.aif.meta-self-heal-production/production-readiness)
                       (catch Throwable _ nil))
        ;; Hermetic service tests replace *resolve-var* with a deliberately
        ;; partial resolver. Production's requiring-resolve must find this
        ;; function; a partial injected resolver may explicitly provide the
        ;; refusal it wants to exercise.
        readiness (if readiness-fn
                    (readiness-fn configured)
                    {:status :ready :reason :injected-partial-resolver})]
    (when (= :refused (:status readiness))
      (throw (ex-info "WM click refused before ration: self-heal is not serviceable"
                      {:status 503
                       :error (:reason readiness)
                       :before-ration-spend? true
                       :readiness readiness})))
    (cond-> configured
      (:self-heal readiness) (assoc :meta-self-heal-readiness
                                    (:self-heal readiness)))))

;; ---------------------------------------------------------------------------
;; Cast preflight. Failed runs never refund a grant, so the endpoint rejects
;; known-bad casts and the runner owns the issue callback after its fresh,
;; authoritative author-readiness observation. On 2026-09-23 a bare POST spent click
;; wm-click-ff7c0384 on default repair-reviewer codex-24, which is on no
;; roster; the run ended :agent-unavailable 45 seconds later and the ledger
;; kept the spend (claude-5's incident report).
;;
;; The readiness rule is the one already in use, not a new one: the runner's
;; own available? requires presence + invoke-ready? + status "idle", and
;; futon2/scripts/wm_click.sh additionally accepts "restored" (the runner
;; wakes restored seats itself; rejecting them blocked every click after any
;; server restart -- codex-15 went accepted -> text in nine seconds from
;; "restored", claude-4 2026-09-19). A BUSY seat is different for the two
;; callers: the script waits, the endpoint has no waiting semantics, so the
;; endpoint refuses with :busy and lets the caller retry.
;; ---------------------------------------------------------------------------

(def ^:dynamic *roster-fn*
  "Roster lookup for cast preflight, one argument (agency-base), returning the
   /api/alpha/agents :agents map. Bound in tests; nil means resolve futon2's
   agent-roster through *resolve-var* at call time, exactly as the runner
   itself would read it."
  nil)

(defn- roster!
  [configured]
  (let [roster-fn (or *roster-fn*
                      (*resolve-var* 'futon2.aif.full-loop-runner/agent-roster))]
    (try
      (or (when roster-fn (roster-fn (:agency-base configured))) {})
      (catch Throwable throwable
        (throw (ex-info "WM click refused: Agency roster unreadable, casting cannot be checked"
                        {:status 503
                         :error :wm-click-roster-unavailable
                         :cause (.getMessage throwable)}))))))

(defn- nonblank-string?
  [value]
  (and (string? value) (not (str/blank? value))))

(def automatic-cast
  "Dedicated execution identities for an ordinary WM click. Explicit
   caller-supplied casts remain authoritative, but an automatic click never
   borrows an operator's interactive helper lane."
  {:author "wm-author" :reviewer "wm-reviewer"})

(defn- available-cast-seats
  [roster]
  (->> roster
       (keep (fn [[seat record]]
               (let [seat (name seat)
                     status (some-> (:status record) name)]
                 (when (and (not= war-machine-agent-id seat)
                            (contains? (set (vals automatic-cast)) seat)
                            (true? (:invoke-ready? record))
                            (contains? #{"idle" "restored"} status))
                   {:seat seat :status status}))))
       ;; Prefer already-idle seats, then make selection reproducible.
       (sort-by (juxt #(if (= "idle" (:status %)) 0 1) :seat))))

(defn prepare-ordinary-click-opts
  "Resolve an ordinary click's execution cast before its ration is spent.

   Explicit/configured identities win. Missing author and reviewer identities
   resolve to the dedicated wm-author and wm-reviewer identities when they are
   invoke-ready. A missing repair reviewer follows the resolved reviewer.
   Ordinary interactive helper lanes are never eligible for automatic casts."
  [opts]
  (let [configured (configured-runner-opts opts)]
    (if (and (nonblank-string? (:author configured))
             (nonblank-string? (:reviewer configured)))
      (cond-> configured
        (not (nonblank-string? (:repair-reviewer configured)))
        (assoc :repair-reviewer (:reviewer configured)))
      (let [available (available-cast-seats (roster! configured))
            explicit-author (when (nonblank-string? (:author configured))
                              (:author configured))
            explicit-reviewer (when (nonblank-string? (:reviewer configured))
                                (:reviewer configured))
            available-ids (set (map :seat available))
            author (or explicit-author
                       (when (contains? available-ids (:author automatic-cast))
                         (:author automatic-cast)))
            reviewer (or explicit-reviewer
                         (when (contains? available-ids (:reviewer automatic-cast))
                           (:reviewer automatic-cast)))]
        (when-not (and author reviewer (not= author reviewer))
          (throw (ex-info "WM click refused: no distinct live execution cast is available"
                          {:status 409
                           :error :wm-click-cast-unavailable
                           :automatic-cast automatic-cast
                           :available-seats (mapv :seat available)
                           :author author
                           :reviewer reviewer})))
        (assoc configured
               :author author
               :reviewer reviewer
               :repair-reviewer (or (when (nonblank-string? (:repair-reviewer configured))
                                      (:repair-reviewer configured))
                                    reviewer))))))

(defn cast-preflight-refusal
  "Resolve the cast exactly as the runner will (same binding + config merge),
   read the roster, and return nil when every seat is invoke-ready -- or a
   typed refusal {:status 409 :error :wm-click-cast-not-invoke-ready
   :unready {role {:seat ... :reason ...}}} naming each offending seat.
   Reasons: :absent (not on the roster), :not-invoke-ready, :busy (registered
   but invoking -- the endpoint refuses rather than waits), or the observed
   status keyword. Only the three cast seats are checked. A missing cast is
   first resolved from the live roster; inability to form two distinct roles
   is itself a typed preflight refusal."
  [opts]
  (let [configured (prepare-ordinary-click-opts opts)
        seats (->> [[:author (:author configured)]
                    [:reviewer (:reviewer configured)]
                    [:repair-reviewer (:repair-reviewer configured)]]
                   (filter (fn [[_ seat]] (and (string? seat)
                                               (not (str/blank? seat))))))]
    (when (seq seats)
      (let [roster (roster! configured)
            unready (into {}
                          (keep (fn [[role seat]]
                                  (let [record (or (get roster (keyword seat))
                                                   (get roster seat))
                                        status (some-> (:status record) name)]
                                    (cond
                                      (nil? record)
                                      [role {:seat seat :reason :absent}]
                                      (not (true? (:invoke-ready? record)))
                                      [role {:seat seat :reason :not-invoke-ready}]
                                      (= "invoking" status)
                                      [role {:seat seat :reason :busy}]
                                      (not (contains? #{"idle" "restored"} status))
                                      [role {:seat seat :reason (keyword (or status "unknown"))}]
                                      :else nil))))
                          seats)]
        (when (seq unready)
          {:status 409 :error :wm-click-cast-not-invoke-ready
           :unready unready})))))

(defn- append-phase!
  [phase-log event]
  (when phase-log
    (io/make-parents phase-log)
    (spit phase-log (str (pr-str event) "\n") :append true)))

(defn- phase-sink
  [agent-id click-id configured]
  (let [delegate (:phase-log-fn configured)
        phase-log (:phase-log configured)]
    (fn [event]
      (report-phase! agent-id click-id event)
      (if delegate
        (delegate event)
        (append-phase! phase-log event)))))

(defn- in-process-selection
  ;; validated-selection, not current-selection: the phase1-4 allow-list is
  ;; the bounded-autonomy boundary (919d975); the in-process path must refuse
  ;; exactly what the HTTP bridge refuses (integration finding, M-omni-wm-runner).
  [request]
  (let [select (*resolve-var*
                'futon3c.peripheral.live-wm-selection/validated-selection)]
    {:ok true
     :selection (select request)}))

(defn- safe-id [x]
  (str/replace (str x) #"[^A-Za-z0-9._-]" "_"))

(defn- existing-run-id-clicks
  "Return prior click ids that observed `run-id`. Legacy v1 bindings used
   top-level :run/id; current records keep the raw value under the explicitly
   observational :run-id-observation carrier. Unreadable binding evidence is
   loud because silently skipping it could falsely certify uniqueness."
  [dir click-id run-id]
  (if (and (string? run-id) (not (str/blank? run-id)) (.exists dir))
    (->> (.listFiles dir)
         (filter #(and (.isFile %)
                       (str/starts-with? (.getName %) "click-run-binding-")
                       (str/ends-with? (.getName %) ".edn")
                       ;; L2 route certificates sit beside their binding as
                       ;; <binding>.route.edn; they are not binding history.
                       (not (str/ends-with? (.getName %) ".route.edn"))))
         (map (fn [file]
                (try
                  (edn/read-string (slurp file))
                  (catch Throwable throwable
                    (throw (ex-info "click-run binding history is unreadable"
                                    {:path (.getAbsolutePath file)}
                                    throwable))))))
         (keep (fn [binding]
                 (let [observed (or (get-in binding
                                            [:run-id-observation :value])
                                    (:run/id binding))]
                   (when (and (= run-id observed)
                              (not= click-id (:click/id binding)))
                     (:click/id binding)))))
         vec)
    []))

(def ^:private canonical-run-id-pattern
  #"\d{4}-\d{2}-\d{2}-[0-9a-f]{8}-[0-9a-f]{4}-[1-5][0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}")

(defn- new-run-id []
  (str (subs (str (Instant/now)) 0 10) "-" (UUID/randomUUID)))

(defn admit-run-id!
  "Validate an explicitly supplied click run id before lifecycle mutation.
  Omission is preserved until atomic click allocation, where the service can
  bind the run and click identities before constructing the aligned carrier."
  [opts]
  (if-not (contains? opts :run-id)
    opts
    (let [run-id (:run-id opts)
          record (io/file *run-record-dir* (str "tick-run-record-" run-id ".edn"))
          prior-clicks (when (and (string? run-id)
                                  (re-matches canonical-run-id-pattern run-id))
                         (existing-run-id-clicks (io/file *click-run-binding-dir*)
                                                 nil run-id))]
      (cond
        (not (and (string? run-id)
                  (re-matches canonical-run-id-pattern run-id)))
        (throw (ex-info "WM click refused: malformed caller run id"
                        {:status 400 :error :wm-click-run-id-malformed
                         :run-id run-id
                         :format :utc-date-plus-rfc4122-uuid}))

        (or (.exists record) (seq prior-clicks))
        (throw (ex-info "WM click refused: caller run id already exists"
                        {:status 409 :error :wm-click-run-id-collision
                         :run-id run-id
                         :run-record (when (.exists record) (.getPath record))
                         :prior-click-ids (vec prior-clicks)}))

        :else opts))))

(defn- persist-click-run-binding!
  [click-id result]
  (let [terminal-projection (run4-terminal/persist!
                             *run4-terminal-projection-dir* click-id result)
        historical-projection (run4-historical/persist!
                               *run4-historical-projection-dir* click-id result)
        run-id (:run/id result)
        run-record-path (:run-record result)
        run-record-text (when run-record-path
                          (try (slurp run-record-path)
                               (catch Throwable _ nil)))
        run-record (when run-record-text
                     (try (edn/read-string run-record-text)
                          (catch Throwable _ nil)))
        _ (when (and terminal-projection
                     (not= (:source-sha256 terminal-projection)
                           (digest/sha256 run-record-text)))
            (throw (ex-info "RUN4 run-record changed before binding publication"
                            {:error :run4-terminal-source-changed})))
        _ (when (and historical-projection
                     (not= (:source-sha256 historical-projection)
                           (digest/sha256 run-record-text)))
            (throw (ex-info "RUN4 historical run-record changed before binding publication"
                            {:error :run4-historical-source-changed})))
        run-record-status
        (cond
          (nil? run-record-path) :absent
          (nil? run-record) :unavailable
          (not= run-id (:run/id run-record)) :identity-mismatch
          (not= click-id (:click/id run-record)) :identity-mismatch
          :else :present)
        dir (io/file *click-run-binding-dir*)
        runtime-disposition (select-keys result [:status :reason :route
                                                 ;; :phase: where the
                                                 ;; coordinator stopped (M4a,
                                                 ;; futon2 dfe565350)
                                                 :phase
                                                 :detail
                                                 :ordinary-selection-called?
                                                 :absent-terms :before-ration-spend?
                                                 :injury-id :repair-id :attempt
                                                 ;; F34: a self-heal click can carry more than
                                                 ;; its terminal attempt; retain prior attempts,
                                                 ;; the loop's stop observation, and bindings.
                                                 :continued-from :continuation :carried-bindings
                                                 ;; what a binding refusal
                                                 ;; mismatched, or why prepare
                                                 ;; refused (click c78d0f27)
                                                 :expected :actual :defects :prepare])
        duplicate-clicks (existing-run-id-clicks dir click-id run-id)
        binding-status
        (cond
          (or (not (string? run-id)) (str/blank? (str run-id))) :absent
          (= :identity-mismatch run-record-status) :identity-mismatch
          (seq duplicate-clicks) :duplicate
          (= :present run-record-status) :verified
          :else :unavailable)
        record (cond-> {:schema :wm-click-run-binding-v1
                        :click/id click-id
                        :attempt/id (:attempt-id result)
                        :outcome (or (:outcome result) :unknown)
                        :binding-status binding-status
                        :run-id-observation
                        (if (= :absent binding-status)
                          {:status :absent
                           :reason :runner-did-not-return-run-id}
                          {:status :present
                           :source :runner-return
                           :value run-id})
                        :run-record-status run-record-status
                        :recorded-at (str (Instant/now))}
                 (:cast-refresh result)
                 (assoc :cast-refresh (:cast-refresh result))

                 run-record-path
                 (assoc :run-record run-record-path)

                 ;; F7 (2026-10-19): a click that META arbitration refused before
                 ;; a run id has its disposition only in the serving process's
                 ;; last-result; the binding is its one durable record, so the
                 ;; disposition is retained here too (click wm-click-576d3263
                 ;; could not be witnessed from its binding).
                 (seq runtime-disposition)
                 (assoc :runtime-disposition runtime-disposition)

                 ;; PROOF-2b ⟨0⟩0: the receipt's digest, copied verbatim from
                 ;; the run record the click already persisted (the runner
                 ;; writes it beside :terminal-receipt); no recomputation.
                 (:terminal-receipt-digest run-record)
                 (assoc :terminal-receipt-digest
                        (:terminal-receipt-digest run-record))

                 (not= :present run-record-status)
                 (assoc :run-record-absence
                        (case run-record-status
                          :absent (or (:run-record-absence result)
                                      :runner-did-not-return-run-record)
                          :unavailable :run-record-unreadable
                          :identity-mismatch :run-record-identity-mismatch))

                 (seq duplicate-clicks)
                 (assoc :duplicate-of-clicks duplicate-clicks)

                 terminal-projection
                 (assoc :run4/terminal-projection terminal-projection)

                 historical-projection
                 (assoc :run4/historical-projection historical-projection))
        target (io/file dir (str "click-run-binding-" (safe-id click-id) ".edn"))
        tmp (io/file dir (str "." (.getName target) "." (UUID/randomUUID) ".tmp"))
        renamed? (volatile! false)]
    (io/make-parents target)
    (try
      (let [bytes (.getBytes (str (pr-str record) "\n") "UTF-8")]
        (with-open [channel (FileChannel/open
                             (.toPath tmp)
                             (into-array StandardOpenOption
                                         [StandardOpenOption/CREATE_NEW
                                          StandardOpenOption/WRITE
                                          StandardOpenOption/TRUNCATE_EXISTING]))]
          (let [buffer (ByteBuffer/wrap bytes)]
            (while (.hasRemaining buffer)
              (.write channel buffer)))
          (.force channel true)))
      (when *click-run-binding-persist-stage-hook*
        (*click-run-binding-persist-stage-hook*
         :temp-forced {:target target :temporary tmp}))
      (Files/move (.toPath tmp) (.toPath target)
                  (into-array StandardCopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      (vreset! renamed? true)
      (when *click-run-binding-persist-stage-hook*
        (*click-run-binding-persist-stage-hook*
         :renamed {:target target :temporary tmp}))
      (with-open [directory (FileChannel/open
                             (.toPath dir)
                             (into-array StandardOpenOption
                                         [StandardOpenOption/READ]))]
        (.force directory true))
      (assoc record
             :path (.getAbsolutePath target)
             :durability :confirmed)
      (catch Throwable throwable
        (if @renamed?
          ;; Atomic replacement is already authoritative. Report the weaker
          ;; durability guarantee without pretending the binding is absent.
          (assoc record
                 :path (.getAbsolutePath target)
                 :durability :unconfirmed
                 :durability-warning
                 {:error-class (.getName (class throwable))
                  :cause (or (ex-message throwable)
                             (.getName (class throwable)))})
          (throw (ex-info "click-run binding persistence failed"
                          {:path (.getAbsolutePath target)
                           :temporary-path (.getAbsolutePath tmp)
                           :committed? false
                           :durability :not-committed
                           :cause (or (ex-message throwable)
                                      (.getName (class throwable)))}
                          throwable))))
      (finally
        (Files/deleteIfExists (.toPath tmp))))))

(defn- write-report-card-sidecar!
  "Record REPORT-CARD for BINDING in its own file beside the binding,
  report-card-<click-id>.edn.  The authoritative click binding is a verified
  receipt and is never rewritten after its durable write; this name does not
  match the click-run-binding- scan.  Atomic and fsynced."
  [binding report-card]
  (let [target (io/file (.getParentFile (io/file (:path binding)))
                        (str "report-card-" (safe-id (:click/id binding)) ".edn"))
        tmp (io/file (.getParentFile target)
                     (str "." (.getName target) "." (UUID/randomUUID) ".tmp"))
        record {:schema :wm-click-report-card-v1
                :click/id (:click/id binding)
                :run-id (get-in binding [:run-id-observation :value])
                :report-card report-card}]
    (try
      (with-open [out (java.io.FileOutputStream. tmp)]
        (.write out (.getBytes (str (pr-str record) "\n") "UTF-8"))
        (.sync (.getFD out)))
      (Files/move (.toPath tmp) (.toPath target)
                  (into-array StandardCopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      (assoc binding :report-card report-card :report-card-path (.getAbsolutePath target))
      (finally (Files/deleteIfExists (.toPath tmp))))))

(defn publish-report-card-after-close!
  "Generate a report card after the close binding exists, then launch the
  durable p4ng publication chain. The outcome is written to a sidecar beside
  the binding (never into it), and failures never escape into the click
  outcome. Returns the binding with :report-card attached in memory only."
  [binding]
  (let [run-id (get-in binding [:run-id-observation :value])
        run-record (:run-record binding)
        url (when run-id
              (str "https://zone.hyperreal.enterprises/wip/wm-runs/" run-id ".html"))]
    (if-not (and (= :verified (:binding-status binding)) run-id run-record)
      (write-report-card-sidecar!
       binding {:status :failed :reason :verified-run-record-unavailable})
      (try
        (let [paths (*generate-report-card!* run-record)
              launch (*launch-report-card-publish!* run-id)]
          (write-report-card-sidecar!
           binding {:status :publication-launched :url url :artifacts paths
                    ;; Launched, not yet published: the p4ng chain records its
                    ;; own outcome on wip/publish-status.html.
                    :publication-job (select-keys launch [:id :pid :out-file :started-at])}))
        (catch Throwable throwable
          (write-report-card-sidecar!
           binding {:status :failed
                    :reason (or (:reason (ex-data throwable))
                                :report-card-generation-or-launch-failed)
                    :error-class (.getName (class throwable))
                    :message (or (ex-message throwable)
                                 (.getName (class throwable)))}))))))

(defn launch-route-check-after-close!
  "Launch the L2 route certificate after the click-state is durably completed,
  because the checker pins that record. Every closed click is covered, refused
  or not (unlike the report card, which needs a verified run record). Never awaited.
  If publish-registry! throws, close-click! deliberately reaches neither the
  completed-state write nor this launch; the close binding still exists but its
  route certificate is absent.
  A launch failure is written to <binding>.route.edn in the script's own
  sidecar shape; the click binding itself is never rewritten."
  [binding]
  (try
    (let [launch (*launch-route-check!* (:path binding) (:click/id binding))]
      (assoc binding :route-check
             {:status :launched
              :job (select-keys launch [:id :pid :out-file :started-at])}))
    (catch Throwable throwable
      (let [failure {:click/id (:click/id binding) :verdict :not-checked
                     :reason "launch-failed"
                     :error-class (.getName (class throwable))
                     :message (or (ex-message throwable) (.getName (class throwable)))
                     :checked-at (str (Instant/now))}]
        (try (spit (str (:path binding) ".route.edn") (str (pr-str failure) "\n"))
             (catch Throwable _ nil))
        (assoc binding :route-check (assoc failure :status :failed))))))

(defn medic-click-disposition?
  "Joe, 2026-10-31, stated twice: medic clicks do not take credits. A click
   whose terminal runtime disposition is on the open-out-of-band medic route
   -- discharged or held -- is one. The producer shapes are pinned:
   futon2.aif.meta-self-heal-production/open-out-of-band-route! returns
   {:status :discharged :route :open-out-of-band-medic ...} on discharge and
   {:status :held :phase :open-out-of-band ...} on every held leg (reason,
   medic-write, artifact-unavailable). Anything else is an ordinary click."
  [result]
  (and (contains? #{:discharged :held} (:status result))
       (or (= :open-out-of-band-medic (:route result))
           (= :open-out-of-band (:phase result)))))

(defn refund-medic-click!
  "Refund one medic-route click at the moment its runtime disposition is
   recorded (result-summary). Exactly-once by ledger design: refund! refuses
   an unknown or already-refunded click id, and both typed refusals are
   reported, never thrown -- the click's terminal outcome is already closed
   and cannot be rewritten by the refund's fate. A click not charged under
   the ordinary authority (commissioned/RUN4) refunds nothing. Returns a
   typed receipt attached to the summary as :medic-refund."
  [click-id result]
  (when (medic-click-disposition? result)
    (try
      {:status :refunded
       :receipt (ordinary-budget/refund!
                 click-id (str (Instant/now)) :runner-service
                 "medic clicks take no credit (Joe 2026-10-31, stated twice)")}
      (catch Throwable t
        (let [data (ex-data t)]
          (cond
            (= :ordinary-click-already-refunded (:error data))
            {:status :already-refunded :click-id click-id}
            (= :ordinary-click-refund-unknown (:error data))
            {:status :not-charged :reason (:error data) :click-id click-id}
            :else {:status :failed
                   :error-class (.getName (class t))
                   :message (or (ex-message t) (.getName (class t)))}))))))

(defn medic-rescue-admissible?
  "Can the open-out-of-band medic route certifiably run NOW? Used only after
   an exhaustion refusal: an active open injury with an admitted out-of-band
   artifact would otherwise be stranded at zero credits, because the click
   that discharges (and thereby refunds) it can never issue. Admissible means
   exactly the triple open-out-of-band-route! itself requires -- a loaded
   durable injury ledger, an open selected injury, and one admitted artifact
   for it -- computed by the same futon2 functions. Fail-closed: any missing
   store, resolver, or open injury is false, so an ordinary click never
   passes the ration on this path."
  [opts]
  (boolean
   (try
     (let [ctx-fn (*resolve-var* 'futon2.aif.meta-self-heal-production/diagnosis-context)
           artifact-fn (*resolve-var* 'futon2.aif.out-of-band-fix/artifact-for)]
       (when (and ctx-fn artifact-fn)
         (let [ctx (ctx-fn (cond-> opts
                             (nil? (:meta-injury-ledger-path opts))
                             (assoc :meta-injury-ledger-path
                                    (str injury-store/default-root "/ledger.edn"))))
               injury-id (or (get-in ctx [:injury-selection :injury-id])
                             (first (sort (keys (get-in ctx
                                                        [:active-injuries :injuries])))))
               entry (some-> (get-in ctx [:active-injuries :injuries injury-id])
                             (assoc :injury-id injury-id))]
           (and (= :loaded (get-in ctx [:durable-ledger :status]))
                (= :open (:state entry))
                (try (some? (artifact-fn (or (:meta-acceptance-root opts)
                                             (str injury-store/default-root
                                                  "/acceptances"))
                                         injury-id))
                     (catch Throwable _ false))))))
     (catch Throwable _ false))))

(defn- medic-rescue-issue!
  "Issue one ordinary click at zero credits through the medic rescue, then
   refund it in the same breath. The charge keeps the ledger's append-only
   shape and history; the immediate refund enforces Joe's rule; both appends
   serialize on the budget's lock. Availability is unchanged by the pair, and
   the click then runs and records its own disposition (whose own refund call
   will typed-refuse :already-refunded -- exactly-once holds)."
  [click-id started-at issuing-caller]
  (let [entry (ordinary-budget/consume!
               click-id started-at (or issuing-caller :caller-unknown)
               {:medic-rescue? true})
        ;; entry is a plain charge map, never a medic disposition, so the
        ;; disposition-time refund cannot fire here; refund explicitly.
        receipt (try
                  {:status :refunded
                   :receipt (ordinary-budget/refund!
                             click-id (str (Instant/now)) :runner-service
                             "medic rescue: issued and refunded at zero credit (Joe 2026-10-31)")}
                  (catch Throwable t
                    {:status :failed :error-class (.getName (class t))}))]
    {:schema :wm/medic-click-rescue-v1
     :click-id click-id
     :charge entry
     :refund receipt}))

(defn- result-summary
  [click-id result fallback-attempt-id]
  (let [medic-refund (refund-medic-click! click-id result)
        binding (persist-click-run-binding! click-id result)
        ;; This hook is deliberately after the close binding's atomic write.
        ;; Generation is local; publication is launched under the durable JVM
        ;; parent and is never awaited by the click.
        binding (try
                  (publish-report-card-after-close! binding)
                  (catch Throwable throwable
                    ;; The click is already closed. Even a secondary binding
                    ;; update failure cannot rewrite its terminal outcome.
                    (assoc binding :report-card
                           {:status :failed
                            :reason :report-card-binding-update-failed
                            :error-class (.getName (class throwable))
                            :message (or (ex-message throwable)
                                         (.getName (class throwable)))})))]
    (cond-> {:click-id click-id
             :attempt-id (or (:attempt-id result) fallback-attempt-id)
             :outcome (or (:outcome result) :unknown)
             ;; META arbitration can consume a click before the ordinary
             ;; runner mints a run id.  Retain its terminal disposition rather
             ;; than collapsing every such result to `outcome :unknown`.
             :runtime-disposition
             (select-keys result [:status :reason :route
                                  :ordinary-selection-called?
                                  :absent-terms :before-ration-spend?
                                  :injury-id :repair-id :attempt
                                  :continued-from :continuation :carried-bindings
                                  :diagnosis-observation
                                  :acceptance-observation])
             :binding-status (:binding-status binding)
             :run-id-observation (:run-id-observation binding)
             :run-record-status (:run-record-status binding)
             :run-binding (:path binding)
             :binding-durability (:durability binding)}
      (:durability-warning binding)
      (assoc :binding-durability-warning (:durability-warning binding))
      (:run-record binding)
      (assoc :run-record (:run-record binding))

      (:run-record-absence binding)
      (assoc :run-record-absence (:run-record-absence binding))

      (:duplicate-of-clicks binding)
      (assoc :duplicate-of-clicks (:duplicate-of-clicks binding))

      (:report-card binding)
      (assoc :report-card (:report-card binding))

      ;; Joe's rule made mechanical: the medic refund's receipt travels with
      ;; the disposition it compensates, so a failed or skipped refund is
      ;; visible in every projection of this click. Skipped entirely for an
      ;; ordinary click (medic-refund is nil).
      medic-refund (assoc :medic-refund medic-refund))))

;; ---------------------------------------------------------------------------
;; Park signals. An agent waiting on a click parks on these dep ids instead of
;; polling (claude-12, 2026-10-09: a monitor loop died with its session and
;; nothing woke anyone at a debugger stop). The generic ids exist because the
;; launcher learns the click id only after firing, and the run id later still.
;; ---------------------------------------------------------------------------

(def click-end-dep "wm-click/end")
(def debugger-stop-dep "wm-debugger/stop")

(defn- signal-park-deps!
  [dep-ids result]
  (try
    (when-let [complete! (*resolve-var* 'futon3c.transport.http/complete-park-dep!)]
      (doseq [dep-id dep-ids]
        (complete! dep-id result)))
    (catch Throwable throwable
      (println "[wm-click] park signal failed" (pr-str dep-ids)
               (.getMessage throwable))
      (flush))))

(defn install-debugger-park-signal!
  "Complete wm-debugger/stop (and wm-debugger/stop/<run-id>) whenever the
   attached debugger registers a new stop. Idempotent: one watch per key."
  []
  ;; A signal must never cost a click: an unresolvable debugger is no watch.
  (when-let [stops-var (try (*resolve-var* 'futon2.aif.wm.debugger/!stops)
                            (catch Throwable _ nil))]
    (add-watch @stops-var ::park-signal
               (fn [_ _ old new]
                 (doseq [[run-id entry] new
                         :when (not (contains? old run-id))]
                   (signal-park-deps!
                    [debugger-stop-dep (str debugger-stop-dep "/" run-id)]
                    (-> (select-keys entry [:run-id :attempt-id :opportunity-id
                                            :phase :condition :stopped-at])
                        (assoc :has-stop-value? (boolean (:has-stop-value? entry))))))))
    :installed))

(defn- watch-pre-admission-stop!
  "The ration admission is a runner phase, so an attached debugger can stop a
   click before admission is decided. click! waits on ADMISSION; release it
   with the stop instead of holding the HTTP caller until a restart."
  [click-id admission]
  (when-let [stops-var (try (*resolve-var* 'futon2.aif.wm.debugger/!stops)
                            (catch Throwable _ nil))]
    (add-watch @stops-var [::pre-admission-stop click-id]
               (fn [_ _ old new]
                 (when-not (realized? admission)
                   (when-let [[_ entry] (first (remove #(contains? old (key %)) new))]
                     (deliver admission
                              {:debugger-stop
                               (select-keys entry [:run-id :phase :condition
                                                   :stopped-at])})))))))

(defn- unwatch-pre-admission-stop!
  [click-id]
  (when-let [stops-var (try (*resolve-var* 'futon2.aif.wm.debugger/!stops)
                            (catch Throwable _ nil))]
    (remove-watch @stops-var [::pre-admission-stop click-id])))

(defn- retry-child-opts
  "Carry parent runtime options into the queued child, replacing click identity.
  The parent's caller-supplied :run-id is dropped: it was reserved for the
  parent click, and the child gets its own from the Futon2 runner."
  ([opts retry] (retry-child-opts opts retry nil))
  ([opts retry parent-click-id]
   ;; Replacing the parent's acceptance payload must not erase a refusal.
   (when-let [refusal (or (run4-pin-refusal opts)
                          (run4-pin-refusal retry)
                          (ordinary-hand-target-refusal opts)
                          (ordinary-hand-target-refusal retry))]
     (throw (ex-info "WM retry refused: caller-supplied target" refusal)))
   (cond-> (-> opts
                      (dissoc :ordinary-click/issue! :idempotency-key :run-id)
                      (assoc :accepted-click-id (:retry-click retry)
                             :idempotency-key (str "meta-retry/" (:retry-click retry))
                             :acceptance-payload retry
                             :meta-repair-retry (select-keys retry
                                                             [:injury-id :repair-id
                                                              :attempt :patch-sha :retry-click])))
     parent-click-id (assoc :parent-click-id parent-click-id))))

(defn- close-click!
  [agent-id click-id result opts]
  (let [fallback-attempt-id (:attempt-id @!status)
        summary (result-summary click-id result fallback-attempt-id)]
    (swap! !status
           (fn [current]
             (if (= click-id (:click-id current))
               (assoc current
                      :running? false
                      :phase nil
                      :attempt-id (:attempt-id summary)
                      :last-result summary
                      :registry-publication {:status :pending :stage :close})
               current)))
    (publish-registry! click-id :close #(report-idle! agent-id))
    (persist-click-state! click-id
                          #(assoc % :status :completed :completed-at (str (Instant/now))
                                  :result summary))
    (when-let [parent-click-id (:parent-click-id opts)]
      (complete-child! parent-click-id click-id summary))
    (let [route-check (:route-check
                       (launch-route-check-after-close!
                        {:path (:run-binding summary) :click/id click-id}))]
      (swap! !status
             (fn [current]
               (if (= click-id (:click-id current))
                 (assoc-in current [:last-result :route-check] route-check)
                 current)))
      (println "[wm-click]" (pr-str (assoc summary :click-id click-id :route-check route-check)))
      ;; Off unless the reader env is set; its outcome is logged only, so the
      ;; click's result and status are the same with it on or off.
      (when-let [click-test (launch-click-test-after-close! (:run-record summary) click-id
                                                                 (:author opts))]
        (println "[wm-click-test]" (pr-str {:click-id click-id :click-test click-test})))
      (flush)
      (signal-park-deps! [click-end-dep (str click-end-dep "/" click-id)]
                         (assoc summary :click-id click-id :route-check route-check)))
    ;; The parent is now durably complete and :running? is false. Only here may
    ;; an enacted META retry become a child click; this avoids recursive
    ;; single-flight acquisition from inside the parent opportunity.
    (when-let [retry (peek @!post-release-retries)]
      (swap! !post-release-retries pop)
      (try
        (let [child-opts (retry-child-opts opts retry click-id)]
          (bind-child! click-id retry)
          (future
            (try
              (click! child-opts)
              (catch Throwable t
                (println "[wm-self-heal] queued retry launch failed" (ex-message t))))))
        (catch clojure.lang.ExceptionInfo e
          (if (contains? #{:wm-click-hand-target-refused :wm-click-run4-pin-refused}
                         (:error (ex-data e)))
            (println "[wm-self-heal] queued retry refused" (pr-str (ex-data e)))
            (throw e)))))))

(defn- fail-click!
  [agent-id click-id throwable]
  (let [attempt-id (:attempt-id @!status)
        summary (cond-> {:attempt-id attempt-id
                         :outcome :service-failed
                         :error (or (.getMessage ^Throwable throwable)
                                    (.getName (class throwable)))}
                  (ex-data throwable) (assoc :error-data (ex-data throwable)))]
    (swap! !status
           (fn [current]
             (if (= click-id (:click-id current))
               (assoc current
                      :running? false
                      :phase nil
                      :last-result summary
                      :registry-publication {:status :pending :stage :failure})
               current)))
    (publish-registry! click-id :failure #(report-idle! agent-id))
    (persist-click-state! click-id
                          #(assoc % :status :failed :completed-at (str (Instant/now))
                                  :result (dissoc summary :error-data)))
    (println "[wm-click]" (pr-str (assoc summary :click-id click-id)))
    (flush)
    (signal-park-deps! [click-end-dep (str click-end-dep "/" click-id)]
                       (-> summary
                           (dissoc :error-data)
                           (assoc :click-id click-id
                                  :error-kind (some-> summary :error-data :error))))))

(defn- run-click!
  [click-id opts completion admission]
  (let [agent-id (or (:wm-agent-id opts) war-machine-agent-id)]
    (try
      (install-debugger-park-signal!)
      (persist-click-state! click-id #(assoc % :status :running
                                             :running-at (str (Instant/now))))
      (watch-pre-admission-stop! click-id admission)
      (let [opts (acquire-medic-authority opts (:meta-medic-authority-identity opts))
            configured (prepare-aligned-runner-opts!
                        click-id (configured-runner-opts opts))
            run! (*resolve-var*
                  'futon2.aif.full-loop-runtime/run-opportunity!)
            runner-opts
            (cond-> (-> configured
                        (dissoc :wm-agent-id :ordinary-click/issue!)
                (assoc :click-id click-id
                       :phase-log-fn
                       (phase-sink agent-id click-id configured)
                       :strategic-selection-invoke-fn
                       in-process-selection))
              (:ordinary-click/issue! opts)
              (assoc :readiness-admitted-fn #(deliver admission :admitted)))]
        (when-not (:ordinary-click/issue! opts) (deliver admission :admitted))
        (let [result (cond-> (run! runner-opts)
                       (:cast-refresh configured)
                       (assoc :cast-refresh (:cast-refresh configured)))]
          (when-not (realized? admission)
            (deliver admission
                     (ex-info "WM click refused before ration admission"
                              {:status 409
                               :error :wm-click-cast-not-admitted
                               :outcome (:outcome result)})))
          (close-click! agent-id click-id result configured)))
      (catch Throwable throwable
        (deliver admission
                 (if (or (realized? admission)
                         (= :ordinary-click-budget-exhausted
                            (:error (ex-data throwable))))
                   throwable
                   (ex-info "WM click refused before ration admission"
                            {:status 409
                             :error :wm-click-cast-not-admitted}
                            throwable)))
        (fail-click! agent-id click-id throwable))
      (finally
        (unwatch-pre-admission-stop! click-id)
        (deliver completion {:status :completed :click-id click-id})))))

(defn await-click!
  "Wait for the worker identified by `click-id`, independently of the mutable
   HTTP status projection. Returns a typed result; it never guesses completion
   from `:running? false`."
  ([click-id]
   (let [{tracked-id :click-id completion :completion} @!completion]
     (if (and completion (= click-id tracked-id))
       @completion
       {:status :not-tracked :click-id click-id})))
  ([click-id timeout-ms]
   (let [{tracked-id :click-id completion :completion thread :thread} @!completion]
     (if (and completion (= click-id tracked-id))
       (deref completion timeout-ms
              {:status :timed-out :click-id click-id :timeout-ms timeout-ms
               :thread-state (some-> ^Thread thread .getState str)
               :thread-at (some-> ^Thread thread .getStackTrace first str)})
       {:status :not-tracked :click-id click-id}))))

(defn click!
  "Start one in-process duration click.

   Returns {:click-id ... :started-at ... :status :queued} immediately after
   durable acceptance. While a click is
   running, returns {:rejected :already-running :click-id ...} without
   starting another thread."
  [opts]
  ;; A retry drops the issue callback. Check the original submission before
  ;; trigger admission, authority lookup and even an idempotency hit.
  (when-let [refusal (or (run4-pin-refusal opts)
                         (ordinary-hand-target-refusal opts))]
    (throw (ex-info "WM click refused: caller-supplied target" refusal)))
  ;; The issue callback identifies the rationed ordinary path.  Validate it
  ;; before reading or mutating !status, allocating an id, publishing registry
  ;; state, starting a worker, or giving the callback any chance to consume.
  (let [opts (if (:ordinary-click/issue! opts)
               (admit-ordinary-click-trigger! opts)
               opts)
        ;; Caller-controlled identity is syntactic admission, not a repair
        ;; authority.  Reject malformed identity before any ledger/port
        ;; preflight can obscure the request's own error.
        opts (admit-run-id! opts)
        opts (acquire-medic-authority (configured-runner-opts opts))
        opts (meta-self-heal-preflight! opts)
        idem (:idempotency-key opts)
        payload (acceptance-payload opts)
        payload-sha (digest/sha256 (pr-str payload))]
    (when *before-medic-admission-lock-hook*
      (*before-medic-admission-lock-hook*))
    (locking acceptance-lock
      (let [idem-file (when (nonblank-string? idem) (idempotency-file idem))
            prior (when (and idem-file (.exists idem-file))
                    (edn/read-string (slurp idem-file)))]
        (if prior
          (if (= payload-sha (:payload-sha256 prior))
            (select-keys (click-status (:click-id prior))
                         [:click-id :started-at :status])
            (throw (ex-info "WM click idempotency key reused with conflicting payload"
                            {:status 409 :error :wm-click-idempotency-conflict
                             :idempotency-key idem :click-id (:click-id prior)})))
          (do
            (assert-provider-current! opts)
            (loop []
            (let [current @!status]
              (if (:running? current)
                {:rejected :already-running :click-id (:click-id current)}
                (let [requested-click-id (:accepted-click-id opts)
                      _ (when (and requested-click-id
                                   (not (nonblank-string? requested-click-id)))
                          (throw (ex-info "WM retry click identity is invalid"
                                          {:status 400 :error :wm-click-id-invalid})))
                      _ (when (and requested-click-id
                                   (not= :not-found (:status (click-status requested-click-id))))
                          (throw (ex-info "WM retry click identity already exists"
                                          {:status 409 :error :wm-click-id-conflict
                                           :click-id requested-click-id})))
                      _ (verify-source-readiness!)
                      click-id (or requested-click-id
                                   (str "wm-click-" (UUID/randomUUID)))
              run-id (or (:run-id opts) (new-run-id))
              started-at (str (Instant/now))
              next-status (assoc current
                                 :running? true
                                 :click-id click-id
                                 :phase :starting
                                 :attempt-id nil
                                 :started-at started-at
                                 :registry-publication nil)]
                  (if-not (compare-and-set! !status current next-status)
                    (recur)
                    (let [completion (promise)
                  admission (promise)
                  accepted {:schema :wm/click-state-v1 :click-id click-id
                            :status :queued :started-at started-at
                            :idempotency-key idem :payload-sha256 payload-sha}
                  _ (atomic-edn! (acceptance-file click-id) accepted)
                  _ (when idem-file
                      (atomic-edn! idem-file
                                   {:schema :wm/click-idempotency-v1
                                    :idempotency-key idem :payload-sha256 payload-sha
                                    :click-id click-id :accepted-at started-at}))
                  _ (when-let [issue! (:ordinary-click/issue! opts)]
                      (try
                        (issue! click-id started-at)
                        (catch Throwable t
                          (if-not (and (= :ordinary-click-budget-exhausted
                                           (:error (ex-data t)))
                                       (medic-rescue-admissible? opts))
                            (do (atomic-edn! (acceptance-file click-id)
                                             (assoc accepted :status :refused
                                                    :refused-at (str (Instant/now))
                                                    :reason (or (:error (ex-data t))
                                                                :ration-charge-failed)))
                                (compare-and-set! !status next-status current)
                                (throw t))
                            ;; Zero-credit medic rescue (Joe: medic clicks
                            ;; take no credits; a stranded admitted
                            ;; out-of-band artifact must still be able to
                            ;; discharge). Ordinary clicks never reach here:
                            ;; the rescue requires the medic-route triple.
                            (let [rescue (medic-rescue-issue!
                                          click-id started-at
                                          (get-in (acceptance-payload opts)
                                                  [:issuing-caller]))]
                              (atomic-edn! (acceptance-file click-id)
                                           (assoc accepted :ration rescue)))))))
                  _ (reset! !completion {:click-id click-id
                                         :completion completion})
                  runnable (bound-fn [] (run-click! click-id (assoc opts :run-id run-id)
                                                    completion admission))
                  thread (Thread. ^Runnable runnable "wm-runner-click")]
              (swap! !completion assoc :thread thread)
              (.setDaemon thread true)
                      (try
                        (.start thread)
                        (select-keys accepted [:click-id :started-at :status])
                (catch Throwable throwable
                  ;; A pre-admission refusal was already closed by the worker;
                  ;; only a failure to start the worker belongs to this path.
                  (when-not (= :wm-click-cast-not-admitted
                               (:error (ex-data throwable)))
                    (try
                      (fail-click! (or (:wm-agent-id opts)
                                       war-machine-agent-id)
                                   click-id throwable)
                      (finally
                        (deliver completion {:status :start-failed
                                             :click-id click-id}))))
                          (throw throwable)))))))))))))))
