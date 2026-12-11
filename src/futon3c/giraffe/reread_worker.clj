(ns futon3c.giraffe.reread-worker
  "One-at-a-time Giraffe reading worker. Not scheduled or started here."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon2.aif.handoff-contract :as handoff]
            [futon3c.giraffe.corpus-generation :as generation]
            [futon3c.giraffe.reread-queue :as queue]))

(def default-max-attempts 3)
(def default-lease-ms (* 45 60 1000))
(def terminal-states #{"done" "failed" "error" "cancelled" "timed-out" "rejected"})

(defn- python-set-values [source constant-name]
  (some->> (re-find (re-pattern (str "(?s)" constant-name "\\s*=\\s*\\{([^}]*)\\}")) source)
           second
           (re-seq #"\"([^\"]+)\"")
           (map second)
           sort
           vec))

;; A combined (link + placement) checker loads its placement vocabularies
;; from JSON beside it rather than from Python literals; read the same files
;; it reads, so the prompt carries the allowed values too.
(defn- placement-contract [checker-path]
  (let [checker (io/file checker-path)
        here (.getParentFile (.getAbsoluteFile checker))
        vocab-file (io/file here "placement-vocabularies.json")
        ways-file (let [beside (io/file here "ways-of-working.json")]
                    (if (.isFile beside)
                      beside
                      (io/file (.. here getParentFile getParentFile)
                               "holes" "excursions" "ways-of-working.json")))]
    (when-not (and (.isFile vocab-file) (.isFile ways-file))
      (throw (ex-info "Giraffe placement vocabularies cannot be read"
                      {:kind :giraffe-reread/checker-schema-unavailable
                       :checker-path (str checker-path)
                       :vocabularies (str vocab-file) :ways (str ways-file)})))
    (let [v (json/parse-string (slurp vocab-file))
          ways (map #(get % "id") (get (json/parse-string (slurp ways-file)) "ways"))
          j (fn [k] (str/join ", " (get v k)))]
      (str "Allowed placement status values: " (j "statuses") ".\n"
           "Allowed WAY values (at most two, most-served first): " (str/join ", " ways) ".\n"
           "Allowed WING values: " (j "wings") ". The wing follows the FIRST way: "
           (str/join "; " (map (fn [[w g]] (str w " -> " g)) (sort (get v "way_wing"))))
           ". With no way, wing is none.\n"
           "Allowed ACTION values: " (j "actions") ", or a value starting with "
           (j "action_prefixes") ".\n"
           "need_goes_to is required when action is one of " (j "need_goes_to_actions")
           " or starts with " (j "need_goes_to_prefixes") "; otherwise null.\n"
           "Allowed BENEFICIARY values: " (j "beneficiaries") ".\n"
           "Allowed CONFIDENCE values: " (j "confidence_levels") ".\n"
           "placement.evidence needs at least two EVIDENCE citations into the source: "
           "one for the way, one for the finish.\n"))))

(defn checker-contract
  "Read the record shapes and vocabularies from CHECKER-PATH itself. The
  generation's checker is the authority that will judge the returned record;
  deriving the prompt from it prevents a second schema copy from drifting."
  [checker-path]
  (let [source (slurp checker-path)
        shapes (second (re-find #"(?s)(EDGE\s+=.*?EVIDENCE\s+=.*?line\.\.line\+5})" source))
        kinds (python-set-values source "KINDS")
        bases (python-set-values source "BASES")
        statuses (python-set-values source "STATUS")]
    (when-not (and shapes (seq kinds) (seq bases) (seq statuses))
      (throw (ex-info "Giraffe checker schema cannot be extracted"
                      {:kind :giraffe-reread/checker-schema-unavailable
                       :checker-path (str checker-path)})))
    (str "The checker-enforced record schema is:\n"
         shapes "\n"
         "Allowed KIND values: " (str/join ", " kinds) ".\n"
         "Allowed basis values: " (str/join ", " bases) ".\n"
         "Allowed status_as_read values: " (str/join ", " statuses) ".\n"
         (when (re-find #"PLACEMENT\s+=" source) (placement-contract checker-path))
         "Use exactly these key names. An empty edges or unresolved list is valid.")))

(defn scratch-path
  "Stable, non-temporary scratch path for REQUEST's reader self-check. The
  worker does not create or consume this file; the contacted reader owns it."
  [request]
  (let [target (-> (str (:target_id request))
                   (str/replace #"[^A-Za-z0-9._-]" "_"))
        sha (subs (str (:source_sha request))
                  0 (min 8 (count (str (:source_sha request)))))]
    (.getAbsolutePath
     (io/file (System/getProperty "user.home") "code" "storage"
              "giraffe-reread-scratch" (str target "-" sha ".jsonl")))))

(defn- shell-quote [value]
  (str "'" (str/replace (str value) "'" "'\"'\"'") "'"))

(defn reading-prompt [request checker-path]
  (let [checker (.getAbsolutePath (io/file checker-path))
        members (.getAbsolutePath (io/file (.getParentFile (io/file checker))
                                           "members.json"))
        scratch (scratch-path request)]
    (str "Read exactly one Giraffe corpus member. Return ONLY one JSON object.\n\n"
         "Target: " (:target_id request) "\n"
         "Source path: " (:source_path request) "\n"
         "Required source sha256: " (:source_sha request) "\n\n"
         "Follow futon2/holes/labs/wm-contract/reconciliation/"
         "Q1-GIRAFFE-FIELD-STALENESS-zai6-2026-10-31.md. "
         "Return fields id, source, status_as_read, purpose, edges, unresolved.\n\n"
         (checker-contract checker) "\n\n"
         "Self-check before answering:\n"
         "1. The only valid edge targets are ids present in " members
         ". Take edge targets only from that members.json; never coin an id. "
         "A name that is not a member id belongs in unresolved with raw_target, "
         "kind, basis, evidence, and reason.\n"
         "   Edges and unresolved entries are links to OTHER work only: a mission, "
         "excursion, ticket or outside project that this item depends on, unblocks, "
         "advances, duplicates or is part of. The item's own completion criteria, "
         "acceptance checks, checklists or 'not met' items are NOT dependencies: do not "
         "record them as edges or unresolved entries (Giraffe reads an unresolved "
         "depends-on as a missing prerequisite and marks the item undetermined).\n"
         "2. Obtain line numbers mechanically with `grep -n` or `nl -ba`; copy each "
         "quote verbatim from that line or the five lines after it. Obtain every "
         "evidence sha256 with `sha256sum` on the cited file.\n"
         "3. Create the scratch directory and write the single JSON record as one line to "
         scratch ". Run exactly:\n   python3 -I " (shell-quote checker) " "
         (shell-quote scratch) "\n"
         "4. Fix every printed problem line, overwrite the scratch record, and rerun until "
         "the checker prints 0 problems. Only then return the record. If you cannot reach "
         "0 problems, return the record anyway with a top-level self_check list containing "
         "every remaining problem line; the checker tolerates extra top-level keys and the "
         "worker will retain the failed attempt visibly.\n\n"
         "Every evidence quote must be verbatim and occur in its stated six-line window; "
         "source.path and source.sha256 must exactly equal the values above. "
         "Do not edit the corpus or mint Giraffe. "
         "The worker reads the result from the finished job; end your turn with the JSON "
         "record and do not bell or whistle anyone.")))

(def reading-contract
  "The reading handoff shares the War Machine's handoff representation:
  one contract value, decoded by the one shared response-json-object rule
  (M-repl-circus amendment, 2026-11-15: the worker's private json-record
  patch was reverted in favour of this)."
  {:id :giraffe/reading :version 1
   :response {:required [:id :source :status_as_read :purpose :edges :unresolved]}
   :validator {:id :giraffe/reading-record :version 1}})

(defn- json-record [text]
  (handoff/response-json-object text))

(defn- job-text [job]
  (some (fn [key]
          (let [value (get job key)]
            (cond
              (and (string? value) (not (str/blank? value))) value
              (map? value) (some #(let [nested (get value %)]
                                    (when (and (string? nested)
                                               (not (str/blank? nested)))
                                      nested))
                                 [:text :answer :content :message])
              :else nil)))
        [:result :answer :reply :output :message]))

(defn parse-record
  "The record map out of a reader's answer TEXT, or nil. Decoded by the
  shared futon2.aif.handoff-contract/response-json-object (see
  reading-contract). Recovery and tests use this after a format-drift fix."
  [text]
  (json-record text))

(defn answer-text
  "The stored answer text of a finished Agency JOB map, or nil."
  [job]
  (job-text job))

(def default-usage-backoff-ms (* 10 60 1000))

(defn usage-failure
  "Read Agency's terminal-message (JSON string or map), not the reader answer.
   Provider reset timestamps without an offset are interpreted as UTC. Missing,
   malformed or elapsed reset times use the bounded fallback backoff."
  [job {:keys [clock usage-backoff-ms]
        :or {clock #(System/currentTimeMillis)
             usage-backoff-ms default-usage-backoff-ms}}]
  (let [message (:terminal-message job)
        text (if (string? message) message (pr-str message))]
    (when (re-find #"(?i)(HTTP\s+429|limit exhausted|rate.?limit|too many requests)" text)
      (let [now (clock)
            timestamp (second (re-find #"(?i)reset at (\d{4}-\d{2}-\d{2}[ T]\d{2}:\d{2}:\d{2})" text))
            reset-ms (when timestamp
                       (try (.toEpochMilli (.toInstant
                                            (java.time.LocalDateTime/parse
                                             (str/replace timestamp " " "T"))
                                            java.time.ZoneOffset/UTC))
                            (catch Exception _ nil)))]
        {:ok false :reason :reader-usage-exhausted
         :retry-at-ms (if (and reset-ms (> reset-ms now)) reset-ms
                         (+ now usage-backoff-ms))}))))

(defn agency-contact
  "Dispatch through the existing Agency bell CLI with an explicit --from,
  poll the returned job, and decode its single JSON record. Intended for the
  later timer; tests inject a contact function and never call Agency."
  [{:keys [reader-seat caller timeout-ms poll-ms]
    :or {caller "giraffe-reread-worker" timeout-ms (* 40 60 1000) poll-ms 2000} :as opts}
   _request prompt]
  (let [sent (shell/sh "python3" "/home/joe/code/futon3c/scripts/agency_send.py"
                       "--from" caller "--to" reader-seat "--kind" "bell"
                       "--mode" "work" :in prompt)
        job-id (some->> (str (:out sent) "\n" (:err sent))
                        (re-find #"invoke-[0-9]+-[0-9]+-[0-9a-f]+"))]
    (if-not (and (zero? (:exit sent)) job-id)
      {:ok false :reason :agency-dispatch-failed}
      (loop [remaining timeout-ms]
        (if (neg? remaining)
          {:ok false :reason :agency-job-timeout :job-id job-id}
          (let [response (try
                           (json/parse-string
                            (slurp (str "http://localhost:7070/api/alpha/invoke/jobs/" job-id))
                            true)
                           (catch Exception _ nil))
                job (or (:job response) response)
                state (some-> (:state job) name)]
            (if (contains? terminal-states state)
              (if-let [usage (usage-failure job opts)]
                (assoc usage :job-id job-id)
                (if (not= "done" state)
                  {:ok false :reason :agency-job-failed :job-id job-id :state state
                   :answer-text (job-text job)}
                  (let [text (job-text job)]
                    (if-let [record (some-> text json-record)]
                      {:ok true :record record :job-id job-id}
                      {:ok false :reason :reader-record-invalid-json :job-id job-id
                       :answer-text text}))))
              (do (Thread/sleep poll-ms)
                  (recur (- remaining poll-ms))))))))))

(defn kimi-contact
  "Dispatch one reading through kimi-task.sh, whose committed excursion is
  the Kimi requisition authority. KIMI-TASK-REPO should be a dedicated repo:
  the script writes before committing, so using canonical futon2 would expose
  a dirty-tree window to WM preflight. Tests inject TASK-RUNNER/JOB-READER and
  COMPLETER and never touch a repository or Agency."
  [{:keys [reader-seat caller kimi-task-repo timeout-ms poll-ms
           task-runner job-reader completer]
    :or {caller "giraffe-reread-worker" timeout-ms (* 40 60 1000) poll-ms 2000} :as opts}
   request prompt]
  (let [packet (java.io.File/createTempFile "giraffe-reread-" ".md")
        default-runner
        (fn [packet-path]
          (let [result (shell/sh "env" (str "KIMI_TASK_REPO=" kimi-task-repo)
                                 "bash" "/home/joe/code/futon3c/scripts/kimi-task.sh"
                                 "--from" caller "--to" reader-seat "--purpose"
                                 (str "Giraffe reading " (:target_id request)) packet-path)
                text (str (:out result) "\n" (:err result))]
            {:ok (zero? (:exit result))
             ;; accept any ledger prefix kimi-task.sh derives (E-kimi-task
             ;; for futon2, E-giraffe-read for the giraffe re-read ledger).
             :task-id (second (re-find #"task=(E-[A-Za-z0-9-]+)" text))
             :job-id (second (re-find #"job=(invoke-[0-9]+-[0-9]+-[0-9a-f]+)" text))}))
        default-reader (fn [job-id]
                         (try (json/parse-string
                               (slurp (str "http://localhost:7070/api/alpha/invoke/jobs/" job-id)) true)
                              (catch Exception _ nil)))
        default-completer (fn [task-id job-id]
                            (shell/sh "env" (str "KIMI_TASK_REPO=" kimi-task-repo)
                                      "bash" "/home/joe/code/futon3c/scripts/kimi-task.sh"
                                      "--complete" task-id job-id))]
    (try
      (spit packet prompt)
      (let [{:keys [ok task-id job-id]} ((or task-runner default-runner) (.getPath packet))]
        (if-not (and ok task-id job-id)
          {:ok false :reason :kimi-requisition-dispatch-failed}
          (loop [remaining timeout-ms]
            (if (neg? remaining)
              {:ok false :reason :agency-job-timeout :job-id job-id :task-id task-id}
              (let [response ((or job-reader default-reader) job-id)
                    job (or (:job response) response)
                    state (some-> (:state job) name)]
                (if (contains? terminal-states state)
                  (let [completion ((or completer default-completer) task-id job-id)
                        completion-ok? (or (nil? (:exit completion))
                                           (zero? (:exit completion)))]
                    (cond
                      (usage-failure job opts)
                      (assoc (usage-failure job opts) :job-id job-id :task-id task-id)

                      (not completion-ok?)
                      {:ok false :reason :kimi-requisition-completion-failed
                       :job-id job-id :task-id task-id}

                      (not= "done" state)
                      {:ok false :reason :agency-job-failed :job-id job-id :state state
                       :answer-text (job-text job)}

                      :else
                      (let [text (job-text job)]
                        (if-let [record (some-> text json-record)]
                          {:ok true :record record :job-id job-id :task-id task-id}
                          {:ok false :reason :reader-record-invalid-json :job-id job-id
                           :answer-text text}))))
                  (do (Thread/sleep poll-ms) (recur (- remaining poll-ms)))))))))
      (finally (.delete packet)))))

(defn record-matches-claim
  "Does RECORD pin the same target and source as REQUEST? Public so the
  recovery pass can re-validate stored answers."
  [record request]
  (and (= (:target_id request) (:id record))
       (= (:source_path request) (get-in record [:source :path]))
       (= (:source_sha request) (get-in record [:source :sha256]))))

(defn- member-scope [dir]
  (into #{} (map (juxt :id #(boolean (:retired %))))
        (json/parse-string (slurp (io/file dir "members.json")) true)))

(defn reuse-candidate
  "Read-only shadow eligibility. A queue landing receipt is the only lookup
  authority; never infer eligibility from a scratch file or a job state."
  [pointer generations-dir request]
  (try
    (if-not (:landed_digest request)
      {:reason :no-landing-receipt}
      (if-let [{:keys [record dir]}
               (generation/landed-replacement
                (or generations-dir (str (.getAbsolutePath (io/file pointer)) ".generations"))
                (:landed_digest request) (:target_id request))]
        (let [base (generation/resolve-generation-path pointer)
              checker (io/file base "check_edges.py")
              previous-checker (io/file dir "check_edges.py")]
          (cond
            (not (record-matches-claim record request)) {:reason :pin-mismatch}
            (not (and (= (generation/file-sha checker) (generation/file-sha previous-checker))
                      (= (checker-contract checker) (checker-contract previous-checker))))
            {:reason :checker-contract-changed}
            (not= (member-scope dir) (member-scope base)) {:reason :member-scope-changed}
            (not (generation/validate-replacement
                  base {:target-id (:target_id request) :source-path (:source_path request)
                        :source-sha (:source_sha request) :old-sha (:old_sha request)} record))
            {:reason :source-changed}
            (not= base (generation/resolve-generation-path pointer)) {:reason :base-changed}
            :else {:reason :eligible :record record}))
        {:reason :landing-record-unavailable}))
    (catch Exception e
      {:reason (or (:kind (ex-data e)) :shadow-check-failed)})))

(defn- semantic-fields [record]
  {:status (:status_as_read record)
   :purpose (:purpose record)
   :edges (into #{} (map #(select-keys % [:kind :to :basis :intended_class :intended-class]))
                (:edges record))
   :unresolved (into #{} (map #(select-keys % [:kind :raw_target :basis])) (:unresolved record))
   :placement (some-> (:placement record) (dissoc :evidence))})

(defn- shadow-report [shadow request contact result elapsed-ms]
  (let [{:keys [reason record]} shadow
        fresh (:record contact)]
    (cond-> {:reason reason :elapsed-ms elapsed-ms
             :target-id (:target_id request) :source-sha (:source_sha request)
             :known-repeat? (boolean (or (:landed_digest request)
                                         (pos? (or (:attempts request) 0))
                                         (pos? (or (:retries request) 0))))}
      record (assoc :comparison
                    (if (and (= :landed (:status result)) (record-matches-claim fresh request))
                      (try
                        (let [prior (semantic-fields record) actual (semantic-fields fresh)]
                          (into [] (remove #(= (prior %) (actual %))) (sort (keys prior))))
                        (catch Exception _ :comparison-failed))
                      :no-landed-comparison)))))

(defn- finish-contact!
  [{:keys [store pointer generations-dir now-ms max-attempts]} request contact]
  (cond
    (= :reader-usage-exhausted (:reason contact))
    {:status :paused :reason :reader-usage-exhausted
     :retry-at-ms (:retry-at-ms contact)
     :request (queue/release-usage-claim! store request now-ms)}

    (not (:ok contact))
    {:status :failed
     :request (queue/settle! store request
                             {:status :failed :reason (or (:reason contact)
                                                         :reader-contact-failed)
                              ;; persist the raw answer with the failure so a later
                              ;; parser fix can recover it (queue column last_answer)
                              :answer-text (:answer-text contact)}
                             now-ms max-attempts)}

    (not (record-matches-claim (:record contact) request))
    {:status :failed
     :request (queue/settle! store request
                             {:status :failed :reason :reader-record-pin-mismatch
                              :answer-text (some-> (:record contact) json/generate-string)}
                             now-ms max-attempts)}

    (not (queue/active-claim? store request))
    {:status :superseded :reason :queue-claim-superseded
     :request (first (queue/requests store {:target-id (:target_id request)}))}

    :else
    (let [published (generation/publish-generation!
                     {:pointer pointer :generations-dir generations-dir
                      :claim {:target-id (:target_id request)
                              :source-path (:source_path request)
                              :source-sha (:source_sha request)
                              :old-sha (:old_sha request)}
                      :replacement (:record contact)})]
      (if (= :published (:status published))
        {:status :landed :publication published
         :request (queue/settle! store request
                                 {:status :landed :digest (:digest published)}
                                 now-ms max-attempts)}
        (let [superseded? (= :giraffe-generation/source-changed (:reason published))
              outcome {:status (if superseded? :superseded :failed)
                       :reason (:reason published)}]
          {:status (:status outcome) :reason (:reason outcome)
           :publication published
           :request (queue/settle! store request outcome now-ms max-attempts)})))))

(defn run-once!
  "Claim and process at most one request. CONTACT-FN receives REQUEST and PROMPT.
  It returns {:ok true :record map} or {:ok false :reason keyword}."
  [{:keys [store pointer generations-dir contact-fn now-ms lease-ms max-attempts
           new-item-cap reader-id reuse-shadow?]
    :or {lease-ms default-lease-ms max-attempts default-max-attempts}}]
  (when-not (and (integer? new-item-cap) (not (neg? new-item-cap)))
    (throw (ex-info "A nonnegative new-item claim cap is required"
                    {:kind :giraffe-reread/new-item-cap-required})))
  (if-let [request (queue/claim! store now-ms lease-ms new-item-cap reader-id)]
    (let [checker (io/file pointer "check_edges.py")
          shadow-start (when reuse-shadow? (System/nanoTime))
          shadow (when reuse-shadow? (reuse-candidate pointer generations-dir request))
          shadow-ms (when shadow (quot (- (System/nanoTime) shadow-start) 1000000))
          contact (contact-fn request (reading-prompt request checker))
          result (finish-contact! {:store store :pointer pointer :generations-dir generations-dir
                                   :now-ms now-ms :max-attempts max-attempts}
                                  request contact)]
      (cond-> result
        shadow (assoc :reuse-shadow (shadow-report shadow request contact result shadow-ms))))
    {:status :idle}))
