(ns futon3c.xiang.turn-service
  "The 象 turn pipeline, server-side: record, dispatch, reap, publish.

   This is the orchestration half of `emacs/session-turn-analysis.el` moved
   into the JVM so that a client with no filesystem and no python3 can drive
   it over HTTP. The states and their transitions are the Emacs ones:

     requested ──dispatch!──▶ requested + job id ──reap!──▶ analyzed
                                                       ├──▶ refused / failed
                                                       ├──▶ (quota) bench the seat,
                                                       │     retry on another
                                                       └──▶ (store busy) retry
                                                             on a bounded schedule

   Every effect that reaches the rest of the stack is injected, so the
   pipeline is testable with no JVM services running and the HTTP layer can
   bind it to the in-process bell and job ledger:

     :bell!          (fn [{:keys [agent-id prompt caller surface mode type]}]
                      -> {:ok true :job-id ..} | {:ok false :status .. :error ..})
     :job-status     (fn [job-id] -> public job view, nil when unknown)
                      (throw = unreachable)
     :post-withdrawal (fn [payload] -> {:status .. :json ..})   POST /withdrawal/provisional
     :post-negation   (fn [payload] -> {:status .. :json ..})   POST /interpretation/negation
     :deliver-notice  (fn [payload] -> {:status .. :json ..})   POST /turn-notice
     :reset-seat!     (fn [agent]) optional; clears the seat's conversation
     :draft           (fn [source-text] -> xiaoxiang_preview.py fragments or nil)
                      optional; run at record time, about 0.1 s
     :pattern-candidates (fn [queries] -> {query [{:id :score :title ..}]} or nil)
                      optional; BM25 per fragment before dispatch, so the seat
                      reads candidates instead of searching
     :agent-roster    (fn [agent-id] -> registry agent map or nil), optional;
                      supplies mission metadata without coupling this service
                      to the live registry
     :skip-routine?   true to record a routine turn (tr/routine-draft?) as
                      \"drafted\" and never queue it; default false until
                      the agreement numbers justify it
     :schedule!       (fn [delay-seconds thunk]) default: a daemon scheduler
     :now-ms          (fn [] ms) default System/currentTimeMillis

   Delivery is not accomplishment: a bell that was accepted leaves the record
   `requested` with its job id, and only a reap or a publication moves it.
   The REPL-side notice (Emacs inserted a system line into the buffer) is not
   delivered here: a web client reads `withdrawal_effects` off the record and
   shows the notice itself, so the record carries no `repl_notice_*` fields
   written by the server."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.registry :as registry]
            [futon3c.arxana.turn-mention-writer :as mention-writer]
            [futon3c.arxana.xiang-interpretations :as interpretations]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.trace :as trace]
            [futon3c.circus.hou-store :as hou-store]
            [futon3c.evidence.invoke-preview :as invoke-preview]
            [futon3c.xiang.reply-target :as rt]
            [futon3c.xiang.relationship-review :as relationship-review]
            [futon3c.xiang.scope-rules :as scope-rules]
            [futon3c.xiang.turn-acts :as turn-acts]
            [futon3c.xiang.turn-record :as tr]
            [futon3c.xiang.turn-store :as ts])
  (:import [java.util.concurrent Executors ScheduledExecutorService TimeUnit ThreadFactory]))

;; ---------------------------------------------------------------------------
;; Construction

(def defaults
  "The Emacs defcustoms, by their Emacs names."
  {:seat "象-sonnet"                            ; Claude Platform primary
   :alternate "象-openai"                        ; OpenAI API, after the pool (Joe, 2026-12-20)
   :pool ["象-1" "象-2" "象-3" "象-4"]           ; Kimi fallback pool
   :pool-primary? false                         ; old deployments may opt back in
   :bench-minutes 60                            ; session-mode-analysis-bench-minutes
   :caller "turn-capture"                       ; session-mode-analysis-caller
   :requisition "M-futon-seams"                 ; session-mode-analysis-requisition
   :reset-every 20                              ; session-mode-analysis-reset-every
   :reap-after 180                              ; session-mode-analysis-reap-after
   :reap-late-after 600                         ; session-mode-analysis-reap-late-after
   :reap-late-tries 6                           ; session-mode-analysis-reap-late-tries
   :store-busy-delays [60 180 600]              ; session-mode-analysis-store-busy-retry-delays
   :notice-max-attempts 5                       ; session-mode-withdrawal-notice-max-attempts
   :settle-evidence-delay 1800                  ; a settled turn waits this long for happened
   :surface "emacs-repl"                        ; agency_send.py --surface default
   :vocabulary tr/default-vocabulary
   :brief-paths tr/default-brief-paths
   ;; M-象-2000 step 2: records and readings are also appended to the
   ;; evidence store. Default no-op so tests and existing callers are
   ;; unaffected; the real append is wired in http.clj's xiang-turn-service.
   :evidence! (fn [_] {:ok true})
   ;; The configured futon1b hyperedge writer.  Scope writes deliberately
   ;; share the runtime's existing writer; this hook is optional for old
   ;; cached services and tests that do not install the substrate.
   :post-hyperedge! nil
   ;; Runs the scope-edge post off the caller's path once a turn is analyzed;
   ;; nil means a plain future. Tests pass (fn [f] (f)) to make it synchronous.
   :scope-async! nil
   ;; How a settled turn's append is run off the caller's path (fn [thunk]); nil
   ;; means on the scheduler at delay 0.
   :evidence-async! nil
   :mentions-enabled? (not= "0" (System/getenv "FUTON3C_TURN_MENTIONS"))
   :mentions-writer! mention-writer/write-turn-mentions!
   :mentions-config nil
   :hou-enabled? (not= "0" (System/getenv "FUTON3C_HOU"))
   :hou-writer! hou-store/write-focus!
   :hou-config nil
   :interpretations-enabled? (not= "0" (System/getenv "FUTON3C_XIANG_INTERPRETATIONS"))
   :interpretation-writer! interpretations/write!
   :interpretation-config nil
   ;; A focus snapshot independently re-reads freshly appended mention
   ;; clusions.  futon1b can acknowledge the append before its entity view is
   ;; visible, so retry the complete audited snapshot rather than weakening
   ;; that read-after-write check.
   :hou-retry-delays [5 30 120 300 600]
   ;; Likewise for the 小象 draft of a turn not dispatched at once.
   :draft-async! nil})

(defn- daemon-scheduler ^ScheduledExecutorService []
  (Executors/newSingleThreadScheduledExecutor
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. r "xiang-turn-service") (.setDaemon true))))))

(defn service
  "Build a service over OPTS (see the namespace doc). :store is required."
  [{:keys [store] :as opts}]
  (when-not store (throw (ex-info "turn-service needs a :store" {:reason :no-store})))
  (let [config (merge defaults opts)
        scheduler (when-not (:schedule! opts) (daemon-scheduler))
        config (cond-> config
                 (not (:now-ms opts)) (assoc :now-ms #(System/currentTimeMillis))
                 scheduler (assoc :schedule!
                                  (fn [delay-s thunk]
                                    (.schedule scheduler ^Runnable thunk (long delay-s) TimeUnit/SECONDS))))]
    {:config config
     :scheduler scheduler
     :state (atom {:dispatch-count 0      ; session-mode--analysis-dispatch-count
                   :benched {}            ; seat -> until-ms
                   :outstanding {}        ; record-id -> [seat at-ms]
                   :health {:state nil :detail nil}
                   :notified-no-grant false})}))

(defn stop!
  "Stop the default scheduler, if this service made one."
  [{:keys [scheduler] :as svc}]
  (when-let [remove-listener! (:session-end-listener @(:state svc))]
    (remove-listener!))
  (when scheduler (.shutdownNow ^ScheduledExecutorService scheduler))
  nil)

(defn- cfg [svc k] (get-in svc [:config k]))

;; Evidence writes (mentions, 猴's focus snapshot and its retries, ports)
;; run off the caller's path. Until 2027-01-01 they shared the one
;; scheduler thread with every turn listener, and 猴's snapshot (HTTP reads
;; of the whole item inventory, ~30 s, over 100 runs in 15 min) held it so
;; long that 驴's :recorded events waited behind it and operator turns went
;; unranked. A service that made its own scheduler now runs them on a
;; second daemon thread; a service given :schedule! (tests) or
;; :evidence-async! keeps using what it was given.
(defonce ^:private evidence-scheduler
  (delay
   (Executors/newSingleThreadScheduledExecutor
    (reify ThreadFactory
      (newThread [_ r]
        (doto (Thread. r "xiang-turn-evidence") (.setDaemon true)))))))

(defn- evidence-later!
  "Run THUNK after DELAY-S seconds on the evidence thread (see above)."
  [svc delay-s thunk]
  (cond
    (cfg svc :evidence-async!) ((cfg svc :schedule!) delay-s thunk)
    (:scheduler svc) (.schedule ^ScheduledExecutorService @evidence-scheduler
                                ^Runnable thunk (long delay-s) TimeUnit/SECONDS)
    :else ((cfg svc :schedule!) delay-s thunk)))

(defn- evidence-async!
  "Run THUNK off the caller's path, never on the listeners' scheduler
  thread when this service owns that thread."
  [svc thunk]
  (if-let [f (cfg svc :evidence-async!)]
    (f thunk)
    (evidence-later! svc 0 thunk)))
(defn- now-ms [svc] ((cfg svc :now-ms)))
(defn- iso [ms] (str (.truncatedTo (java.time.Instant/ofEpochMilli (long ms)) java.time.temporal.ChronoUnit/SECONDS)))

(defn- agent-mission-id
  [svc agent-id]
  (when-let [roster (cfg svc :agent-roster)]
    (try
      (let [agent (roster (str agent-id))]
        (some-> (or (get-in agent [:agent/metadata :mission-id])
                    (get-in agent [:agent/metadata "mission-id"]))
                str str/trim not-empty))
      (catch Exception _ nil))))

(defn- set-health! [svc state detail]
  (swap! (:state svc) assoc :health {:state state :detail detail :at (now-ms svc)})
  nil)

(defonce ^:private !turn-listeners (atom {}))

(defn add-turn-listener!
  "Register keyed F for turn lifecycle events. Re-registering replaces it."
  [key f]
  (swap! !turn-listeners assoc key f)
  nil)

(defn remove-turn-listener! [key]
  (swap! !turn-listeners dissoc key)
  nil)

(defn- notify-turn! [svc {:keys [id] :as event}]
  (when-let [record (ts/read-record (cfg svc :store) id)]
    ;; Trace the raise time; queue wait for an animal = its span start −
    ;; this event's at (M-winged-serpent packet T1).
    (trace/write-line! (now-ms svc)
                       {"kind" "event"
                        "turn" (str id)
                        "event" (some-> (:event event) name)
                        "at" (trace/iso (now-ms svc))})
    (let [event (assoc event :session-id (:session_id record)
                             :agent-id (:agent_id record))]
      (doseq [[key listener] @!turn-listeners]
        ((cfg svc :schedule!) 0
         (fn []
           (try (listener event)
                (catch Throwable t
                  (set-health! svc nil
                               (str id ": turn listener " key " threw: "
                                    (.getMessage t)))))))))))

(defn health [svc] (:health @(:state svc)))

(defn note-health!
  "Record an out-of-band failure DETAIL in the service health (nil state:
   detail only, the pipeline itself is fine). For callers outside the
   pipeline — the bell hooks in transport.http — that must surface a
   failure where it can be seen but never throw into their own path."
  [svc detail]
  (set-health! svc nil detail))

;; ---------------------------------------------------------------------------
;; Seats (session-mode--analysis-seat and friends)

(defn benched? [svc agent]
  (let [until (get-in @(:state svc) [:benched agent])]
    (boolean (and until (< (now-ms svc) until)))))

(defn bench-seat!
  "A pool seat benches the whole pool. Report a refusal once per bench."
  [svc agent & [reason]]
  (let [pool (cfg svc :pool)
        now (now-ms svc)
        until (+ now (* 60000 (cfg svc :bench-minutes)))
        seats (if (some #{agent} pool) pool [agent])
        active? #(> (get-in % [:benched agent] 0) now)
        [old _] (swap-vals! (:state svc)
                           #(if (active? %) %
                              (update % :benched merge (zipmap seats (repeat until)))))]
    (when (and reason (not (active? old)))
      (println "[xiang] bench" agent "until-ms" until (str/replace reason #"[\r\n]+" " ")))
    nil))

(defn- note-dispatch! [svc id seat]
  (swap! (:state svc) assoc-in [:outstanding id] [seat (now-ms svc)]))

(defn- note-done! [svc id]
  (swap! (:state svc) update :outstanding dissoc id))

(defn- seat-load [svc seat]
  (let [cutoff (- (now-ms svc) 3600000)]
    (count (filter (fn [[s at]] (and (= s seat) (> at cutoff)))
                   (vals (:outstanding @(:state svc)))))))

(defn- available-seat [svc excluded]
  (let [pool (sort-by #(seat-load svc %) (cfg svc :pool))
        primary (cfg svc :seat)
        alternate (cfg svc :alternate)
        seats (if (and (seq pool) (cfg svc :pool-primary?))
                (concat pool [alternate primary])
                (concat [primary] pool [alternate]))]
    (first (remove #(or (nil? %) (contains? excluded %) (benched? svc %)) seats))))

(defn other-seat
  "The next eligible seat after AGENT fails."
  [svc agent]
  (available-seat svc #{agent}))

(defn analysis-seat
  "First available analysis seat, or nil while every seat is benched."
  [svc]
  (available-seat svc #{}))

;; ---------------------------------------------------------------------------
;; The happened summary (session-mode--turn-happened-summary)

(def happened-commit-cap 20)

(defn summarize-numstat
  "git numstat TEXT as [added removed files]; binary lines count as files only."
  [text]
  (reduce (fn [[a r f] line]
            (if-let [[_ add rem] (re-matches #"([0-9-]+)\t([0-9-]+)\t.*" line)]
              [(if (= add "-") a (+ a (Long/parseLong add)))
               (if (= rem "-") r (+ r (Long/parseLong rem)))
               (inc f)]
              [a r f]))
          [0 0 0]
          (remove str/blank? (str/split (str text) #"\n"))))

(defn git-numstat
  "`git show --numstat --format= SHA` in REPO-PATH, or nil. Line counts only."
  [repo-path sha]
  (try
    (let [p (.start (doto (ProcessBuilder. ["git" "show" "--numstat" "--format=" (str sha)])
                      (.directory (java.io.File. (str repo-path)))
                      (.redirectErrorStream false)))
          out (slurp (.getInputStream p))]
      (when (zero? (.waitFor p)) out))
    (catch Exception _ nil)))

(defn commit-summary-line
  "One line for COMMIT {:repo :sha :subject :numstat?}: repo, short sha,
   subject, and line counts when :numstat text is present. Never the diff."
  [{:keys [repo sha subject numstat]}]
  (let [sha (str sha)
        short (subs sha 0 (min 8 (count sha)))
        head (str "- " (or repo "?") " " short " " (or subject ""))]
    (if numstat
      (let [[a r f] (summarize-numstat numstat)]
        (str head " (+" a " -" r " over " f " files)"))
      head)))

(defn commit-trailers
  "The git trailers of commit SHA in REPO-PATH as a map of lowercased key to
  the set of its trimmed values ({\"agent-id\" #{\"codex-6\" \"codex-68\"}}: a
  key can repeat, and commits do repeat Agent-Id, Agent-Session and
  Dispatched-By), {} when the commit carries none, nil when git cannot read
  the commit (no repo, bad sha). Only trailers, so a forged body line never
  impersonates one."
  [repo-path sha]
  (try
    (let [p (.start (doto (ProcessBuilder. ["git" "log" "-1" "--format=%(trailers:only)" (str sha)])
                      (.directory (java.io.File. (str repo-path)))
                      (.redirectErrorStream false)))
          out (slurp (.getInputStream p))]
      (when (zero? (.waitFor p))
        (reduce (fn [m line]
                  (if-let [[_ k v] (re-matches #"([A-Za-z0-9_-]+):[ ]?(.*)" (str/trim line))]
                    (update m (str/lower-case k) (fnil conj #{}) (str/trim v))
                    m))
                {} (str/split-lines out))))
    (catch Exception _ nil)))

(defn- placeholder-session? [sid]
  (or (str/blank? (str sid)) (= "pending" (str sid))
      (str/includes? (str sid) "(awaiting session)")))

(defn- own-commit?
  "Do TRAILERS credit the commit to this turn's AGENT (or its SESSION)?
  Own hand: an Agent-Id matches. Same session: an Agent-Session matches. Work
  the agent dispatched: a Dispatched-By names it, as \"agent\" or in the hook's
  usual \"agent/session\" form (the stepper's rewind counts dispatched work as
  the turn's)."
  [agent session trailers]
  (let [agent (some-> agent str)
        dispatcher? (fn [v] (or (= v agent) (str/starts-with? v (str agent "/"))))]
    (boolean
     (when (seq trailers)
       (or (and agent (contains? (get trailers "agent-id") agent))
           (and session (not (placeholder-session? session))
                (contains? (get trailers "agent-session") (str session)))
           (and agent (some dispatcher? (get trailers "dispatched-by"))))))))

(defn filter-turn-commits
  "Split the happened note's COMMITS into the ones the turn's agent made and
  the rest. A commit is kept only when its trailers say so; a commit with no
  trailer (an operator at a terminal) or another seat's is dropped from the
  turn's acts and returned under :excluded with its sha and a reason, so
  nothing disappears silently. Unreadable commits (no repo-path, git error)
  are excluded as :trailers-unreadable, never kept on trust."
  [agent session commits]
  (reduce (fn [acc c]
            (let [sha (str (:sha c))]
              (if (str/blank? sha)
                acc
                (let [trailers (when (:repo-path c) (commit-trailers (:repo-path c) sha))]
                  (cond
                    (nil? trailers)
                    (update acc :excluded conj {:sha sha :reason :trailers-unreadable})
                    (empty? trailers)
                    (update acc :excluded conj {:sha sha :reason :no-trailers})
                    (own-commit? agent session trailers)
                    (update acc :commits conj c)
                    :else
                    (update acc :excluded conj
                            {:sha sha :reason :another-seat
                             :agent-id (str/join "/" (sort (get trailers "agent-id")))}))))))
          {:commits [] :excluded []}
          (or commits [])))

(defn happened-summary
  "The \"What the agent did\" block: the first five reply lines and one line
   per commit (capped). COMMITS may carry :numstat already, or :repo-path so
   it is read here with git."
  [reply commits]
  (let [lines (take 5 (str/split (str (or reply "")) #"\n" -1))
        commits (map (fn [c] (if (and (:repo-path c) (not (:numstat c)) (not (str/blank? (str (:sha c)))))
                               (assoc c :numstat (git-numstat (:repo-path c) (:sha c)))
                               c))
                     commits)
        shown (take happened-commit-cap commits)
        more (- (count commits) (count shown))]
    (str "What the agent did (machine-added context for reading the turn):\n"
         "Reply begins:\n"
         (str/join "\n" lines)
         "\nCommits during the turn (any repo; not necessarily the agent's own):\n"
         (if (seq shown)
           (str (str/join "\n" (map commit-summary-line shown))
                (when (pos? more) (str "\n…and " more " more")))
           "(none)"))))

;; ---------------------------------------------------------------------------
;; Evidence (M-象-2000 step 2: a settled turn is evidence)
;;
;; One entry per turn, written once the turn has settled: the record with
;; its reading (analysed) or its draft (routine). Nothing is written while a
;; turn is in flight, so no reader has to look in the database for a turn
;; that is still being worked on (Joe, 2026-10-04). Turns that settle with
;; no reading -- declared, not-requested (象-off: gone dark) -- are not
;; written. The files stay the source of truth: a failed append never fails
;; or blocks a turn, and the deterministic id makes a retry a quiet
;; duplicate.

(def ^:private copied-record-text-fields
  [:source_text :original_text :reply_text :happened_summary
   :source-text :original-text :reply-text :happened-summary])

(def ^:private record-reference-fields
  "Identity and status fields kept in the evidence packet. Everything else in
   a turn record can carry turn prose: besides the four text fields,
   :sentences, :acts and :alignment quote the operator's sentences and :ports
   re-quotes earlier turns' acts (25 KB on one 2026-11-05 record). The
   canonical turn store, reached by :turn-record-id, holds the rest."
  [:session_id :turn_id :evidence_id :reply_evidence_id :agent_id :mission_id
   :surface :origin :created_at :reply_at :analysis_status :draft_status
   :ports_status :quote_count :offset_unit :version :interpretation_version
   :vocabulary_version :secrets_redacted :tagging_failed
   :session-id :turn-id :evidence-id :reply-evidence-id :agent-id])

(defn- text-witness-key [field suffix]
  (let [field-name (name field)
        separator (if (str/includes? field-name "_") "_" "-")]
    (keyword (str field-name separator suffix))))

(defn- evidence-record-reference
  "Project RECORD to its identity and status fields, with a length and
   SHA-256 witness for each operator/reply text field. The canonical turn
   store remains the text authority."
  [record]
  (reduce
   (fn [kept field]
     (if-let [text (and (string? (get record field)) (get record field))]
       (assoc kept
              (text-witness-key field "chars") (count text)
              (text-witness-key field "sha256") (invoke-preview/prompt-sha256 text))
       kept))
   (select-keys record record-reference-fields)
   copied-record-text-fields))

(defn turn-evidence-entry
  "The evidence entry for settled turn ID: RECORD with the READING that
   settled it (an analysis, or a routine draft) and HOW (:analyzed or
   :drafted). Cites the operator turn's evidence_id when the record has one."
  [id record reading how]
  (cond-> {:evidence-id (str "e-xiang-turn-" id)
           :subject {:ref/type :thread :ref/id id}
           :type :memory
           :claim-type :assert
           :author "xiang-turn-service"
           :body {:turn-record-id id
                  :record (evidence-record-reference record)
                  :reading reading
                  :settled (name how)}
           :tags (cond-> [:xiang-turn (keyword (str "xiang-turn-" (name how)))]
                   (:session_id record) (conj (:session_id record))
                   (:agent_id record) (conj (:agent_id record)))}
    (:session_id record) (assoc :session-id (:session_id record))
    (:evidence_id record) (assoc :in-reply-to (:evidence_id record))))

(declare sha1-hex)

(defn relationship-review-evidence-entries
  "Durable proposed relationship reviews for a settled operator turn.
  Explicit M-/E-/T- mentions are supported here; an evidenced alias resolver
  can supply additional references in a later slice."
  [id record]
  (mapv (fn [{:keys [clocked-work discussed-work evidence] :as review}]
          (cond-> {:evidence-id
                   (str "e-xiang-relationship-"
                        (sha1-hex (str (:evidence_id record) "|" clocked-work "|"
                                       discussed-work "|" (:quote evidence))))
                   :subject {:ref/type :thread :ref/id id}
                   :type :coordination
                   :claim-type :proposal
                   :author "xiang-turn-service"
                   :body (assoc review :turn-record-id id)
                   :tags [:xiang-relationship-review :relationship-review-proposed]}
            (:session_id record) (assoc :session-id (:session_id record))
            (:evidence_id record) (assoc :in-reply-to (:evidence_id record))))
        (relationship-review/relationship-reviews
         {:clocked-target (:clocked_target record)
          :operator-evidence-id (:evidence_id record)
          :operator-text (:source_text record)})))

(declare append-evidence! compute-ports!)

(defn- sha1-hex [s]
  (let [digest (.digest (doto (java.security.MessageDigest/getInstance "SHA-1")
                          (.update (.getBytes (str s) "UTF-8"))))]
    (apply str (map #(format "%02x" (bit-and 0xff %)) digest))))

(defn- scope-hyperedge [record-id by-id {:keys [act within rule]}]
  (let [relation (if (= "OPEN" rule) "closes" "within")
        opener (str within)
        governed (str act)
        confidence (case rule "R3" "high" "R5" "medium" "R4" "low" "R1" "low" "OPEN" "high" "low")]
    {:hx/id (str "hx-xiang-scope-" (sha1-hex (str opener "|" governed "|" relation)))
     :hx/type "xiang/scope"
     :hx/endpoints [opener governed]
     :hx/props {:roles {:opener opener :governed governed}
                :relation relation
                :status "proposed"
                :record (str record-id)
                :labeller "rule"
                :confidence confidence
                :label-set (str "scope-rules/" scope-rules/version)
                :move (str (name (or (:kind (get by-id act)) :unknown)) "/rule")}}))

(defn- post-scope-edges!
  "Best-effort persistence of the classical scope projection.

  The callback is the service's already-configured hyperedge writer. A 409
  is the durable idempotency acknowledgement, not a turn failure."
  [svc record-id acts]
  (when-let [post! (cfg svc :post-hyperedge!)]
    (try
      (let [record (ts/read-record (cfg svc :store) record-id)
            by-id (into {} (map (juxt :id identity) acts))]
        (doseq [edge (map #(scope-hyperedge record-id by-id %)
                          (scope-rules/scope-for-turn acts (:turn_id record)))]
          (let [result (post! edge)
                status (:status result)]
            (when-not (or (:ok result)
                          (and status (<= 200 status 299))
                          (= 409 status))
              (set-health! svc nil (str (:hx/id edge) ": scope hyperedge rejected"))))))
      (catch Throwable t
        (set-health! svc nil
                     (str record-id ": scope hyperedges failed: " (.getMessage t)))))))

(defn- settled-acts [svc record-id]
  (let [store (cfg svc :store)
        record (ts/read-record store record-id)]
    (->> (ts/list-records store :session-id (:session_id record) :limit 50)
         (keep (fn [{rid :id r :record}]
                 (let [status (:analysis_status r)]
                   (when (or (contains? #{"analyzed" "drafted"} status)
                             (and (= "declared" status)
                                  (contains? #{"agent" "system"} (:origin r))))
                     {:record r :record-id rid
                      :reading (if (= "analyzed" status)
                                 (or (ts/read-analysis store rid) {})
                                 {:sentences []})
                      :reply (or (:reply_text r) "")
                      :commits (turn-acts/happened-commits (:happened_summary r))}))))
         (sort-by #(get-in % [:record :created_at]))
         vec
         turn-acts/session-acts)))

(defonce ^:private !announced-readings (atom {}))

(defn- reading-changed?
  "True the first time ID is settled with READING under HOW in this JVM.
   A repeat settle (2026-10-16: the reap on every read of a record whose
   flag stayed `requested`, nine turns every 20 s) announces nothing: the
   listeners rebuild what they show from it, and nothing changed."
  [id reading how]
  (let [sig (hash [how reading])
        [old _] (swap-vals! !announced-readings assoc id sig)]
    (not= (get old id) sig)))

(def ^:private hou-retryable-failures
  #{:invalidEvidence :evidenceChanged :readerFailedAfterRetries})

(defn- on-listener-thread?
  "True when this runs on the listener scheduler thread of a service that
  owns it (see evidence-async!)."
  [svc]
  (and (:scheduler svc) (not (cfg svc :evidence-async!))
       (= "xiang-turn-service" (.getName (Thread/currentThread)))))

(defn- write-hou-with-retry!
  [svc turn delays]
  (if (on-listener-thread? svc)
    ;; 猴's snapshot takes ~30 s; on the listener thread it delays every
    ;; listener's events (2027-01-01). Whoever scheduled it there, move it.
    (evidence-async! svc #(write-hou-with-retry! svc turn delays))
  (activity/with-activity :hou {:turn (str (:id turn))}
    (let [current (assoc (or (ts/read-record (cfg svc :store) (:id turn)) turn)
                       :id (:id turn))
        out (try
              ((cfg svc :hou-writer!)
               (or (cfg svc :hou-config) (hou-store/default-config)) current)
              (catch Exception e
                (if (contains? hou-retryable-failures (:reason (ex-data e)))
                  {:failed (:reason (ex-data e))}
                  (throw e))))]
    (when (and (contains? hou-retryable-failures (:failed out)) (seq delays))
      (let [delay (first delays)]
        (binding [*out* *err*]
          (println "[turn-mentions/hou] retrying" (:id turn) (:failed out)
                   "in" delay "seconds"))
        (evidence-later! svc delay #(write-hou-with-retry! svc turn (next delays)))))
    (when (and (contains? hou-retryable-failures (:failed out)) (empty? delays))
      (hou-store/write-attempt! (or (cfg svc :hou-config) (hou-store/default-config))
                                current :readerFailedAfterRetries :failed))
      out))))

(defn- mention-fields-label [fields]
  (if (= 1 (count fields)) (first fields) (vec fields)))

(defn- record-mentions-failure! [store turn-id fields exception]
  (try
    (activity/record-failure! :hou (str "mentions/" (mention-fields-label fields)))
    (ts/update-record!
     store turn-id
     #(assoc % :mentions_failure
             {:at (str (java.time.Instant/now))
              :field (mention-fields-label fields)
              :error (.getMessage exception)
              :class (.getName (class exception))}))
    (catch Exception receipt-error
      (binding [*out* *err*]
        (println "[turn-mentions] failure receipt failed" turn-id
                 (.getMessage receipt-error))))))

(defn- record-hou-hook-failure! [hou-config turn _exception]
  (try
    (hou-store/write-attempt! hou-config turn :hookException :failed)
    (catch Exception receipt-error
      (binding [*out* *err*]
        (println "[turn-mentions/hou] attempt receipt failed" (:id turn)
                 (.getMessage receipt-error))))))

(defn write-mentions-async!
  "Queue field mentions and, once settled AND replied, focus. Re-read the turn
  on the worker: whichever field lands last triggers the ready snapshot. Ensure
  both fields' mention batches have completed before focus reads their records;
  replay uses the mention writer's deterministic, idempotent message IDs."
  [svc record field]
  (when (or (cfg svc :mentions-enabled?) (cfg svc :hou-enabled?))
    (let [failed (fn [e]
                   (binding [*out* *err*]
                     (println "[turn-mentions/hou] failed" (:id record) field (.getMessage e))))]
      (try
        (evidence-async! svc
         #(try
           (let [mention-cfg (or (cfg svc :mentions-config) (mention-writer/default-config))
                 store (cfg svc :store)
                 current (assoc (or (ts/read-record store (:id record)) record) :id (:id record))
                 ready? (and (cfg svc :hou-enabled?)
                             (= "operator" (or (:origin current) "operator"))
                             (hou-store/settled? current)
                             (hou-store/reply-landed? current))
                 fields (cond
                          ready? [:source_text :reply_text]
                          (and (not= "operator" (or (:origin current) "operator"))
                               (= field :source_text)) []
                          :else [field])
                 mentions-ok?
                 (if-not (cfg svc :mentions-enabled?)
                   true
                   (try
                     (doseq [f fields]
                       ((cfg svc :mentions-writer!) mention-cfg current f))
                     true
                     (catch Exception e
                       (failed e)
                       (record-mentions-failure! store (:id current) fields e)
                       false)))]
             ;; Clear an earlier receipt only when this pass read one: an
             ;; unconditional update rewrote every turn on every pass, and
             ;; threw (skipping 猴) for a turn not yet in the store.
             (when (and mentions-ok? (seq fields) (contains? current :mentions_failure))
               (try
                 (ts/update-record! store (:id current) (fn [r] (dissoc r :mentions_failure)))
                 (catch Exception e (failed e))))
             (when (and mentions-ok? ready?)
               (try
                 (write-hou-with-retry! svc current (cfg svc :hou-retry-delays))
                 (catch Exception e
                   (failed e)
                   (record-hou-hook-failure!
                    (or (cfg svc :hou-config) (hou-store/default-config)) current e)))))
           (catch Exception e (failed e))))
        (catch Exception e (failed e))))))

(defn- settle-evidence!
  "Write settled turn ID as evidence, off the caller's path. The packet
   should carry both the reading and the happened summary, so a turn whose
   reply has not ended yet waits for it, bounded: after
   :settle-evidence-delay it is written without the summary. The record is
   re-read at write time, so a summary that landed in the meantime rides
   along; the deterministic id keeps a second write a quiet duplicate.
   When the packet is complete (reading and happened both present, in
   either arrival order) the turn's ports are (re)computed alongside it."
  [svc id reading how]
  (when (reading-changed? id reading how)
    (write-mentions-async! svc (assoc (ts/read-record (cfg svc :store) id) :id id) :source_text)
    (notify-turn! svc {:event :reading :id id :how how}))
  (let [store (cfg svc :store)
        write! (fn []
                 (evidence-async! svc
                  #(let [record (ts/read-record store id)
                         r (append-evidence! svc (turn-evidence-entry id record reading how)
                                             (cfg svc :store-busy-delays))]
                     (doseq [entry (relationship-review-evidence-entries id record)]
                       (append-evidence! svc entry (cfg svc :store-busy-delays)))
                     ;; A duplicate append (the same settled packet written
                     ;; again) changed nothing a listener could show.
                     (when-not (or (:idempotent? r) (= :duplicate-id (:error/code r)))
                       (notify-turn! svc {:event :settled :id id :how how})))))]
    ;; The scope edges do not wait for the happened summary: they are a
    ;; projection of the reading and the marked replies, both final once the
    ;; turn is analyzed, and their readers (the REPL overlay, the brief) want
    ;; them now, not after :settle-evidence-delay (30 min).
    (when (= :analyzed how)
      ((or (cfg svc :scope-async!) (fn [thunk] (future (thunk))))
       #(post-scope-edges! svc id (settled-acts svc id))))
    (if (:happened_summary (ts/read-record store id))
      (do (write!)
          (evidence-async! svc
           #(compute-ports! svc id)))
      ((cfg svc :schedule!) (cfg svc :settle-evidence-delay) write!))))

(defn append-evidence!
  "Append ENTRY through the :evidence! effect; never throw, never block the
   turn. A failed append is logged in health and retried on the bounded
   DELAYS schedule (the store-busy one); an append that reports itself
   idempotent (a duplicate of an earlier success) is accepted quietly."
  [svc entry delays]
  ;; A service built before step 2 (the JVM's cached one) has no :evidence!:
  ;; skip quietly rather than fail every turn's health.
  (let [result (try ((or (cfg svc :evidence!) (constantly {:ok true})) entry)
                    (catch Exception e {:ok false :error/message (.getMessage e)}))]
    (cond
      (:ok result) result

      (or (:idempotent? result) (= :duplicate-id (:error/code result)))
      result

      ;; The boundary refuses an in-reply-to whose parent it cannot find (an
      ;; operator turn with no evidence row, or whose row has not landed).
      ;; Keep the entry, drop the link: the body still carries the id.
      (and (= :reply-not-found (:error/code result)) (:in-reply-to entry))
      (append-evidence! svc (-> entry
                                (dissoc :in-reply-to)
                                (update :tags conj :xiang-reply-parent-missing))
                        delays)

      (seq delays)
      (do (set-health! svc nil (str (:evidence-id entry) ": evidence append failed ("
                                    (or (:error/message result) (:error/code result) "unknown")
                                    "); retrying in " (first delays) "s"))
          ((cfg svc :schedule!) (first delays)
           (fn [] (append-evidence! svc entry (rest delays))))
          result)

      :else
      (do (set-health! svc :failing
                       (str (:evidence-id entry)
                            ": evidence append failed; the file record is the source of truth"))
          result))))

(def ^:private relationship-resolution-fields
  {:formalized-edge [:relation :edge-evidence-id]
   :reclocked [:new-clock :clock-decision-id]
   :ticket-created [:ticket-id :ticket-evidence-id]
   :completion-revised [:work-id :revision-evidence-id]
   :incidental [:rationale]
   :unresolved [:rationale]})

(defn- required-resolution-witness!
  [resolution witness]
  (when-not (map? witness)
    (throw (ex-info "Relationship resolution requires a witness map"
                    {:reason :invalid-relationship-resolution :field :witness})))
  (doseq [field (cons :resolution-evidence-id
                      (get relationship-resolution-fields resolution))]
    (when (str/blank? (str (get witness field)))
      (throw (ex-info (str "Relationship resolution witness requires " field)
                      {:reason :invalid-relationship-resolution :field field}))))
  witness)

(defn resolve-relationship!
  "Resolve one relationship-review derivable from turn record ID.

  The file record is the source of truth and is updated before the evidence
  append. Repeating the same resolution is idempotent; a different resolution
  for the same review is refused rather than silently rewriting history."
  [svc id {:keys [review-evidence-id resolution witness]}]
  (let [store (cfg svc :store)
        record (or (ts/read-record store id)
                   (throw (ex-info "Turn record not found"
                                   {:reason :record-not-found :id id})))
        resolution (some-> resolution name keyword)
        _ (when-not (contains? relationship-resolution-fields resolution)
            (throw (ex-info "Unknown relationship resolution"
                            {:reason :invalid-relationship-resolution
                             :field :resolution})))
        _ (when (str/blank? (str review-evidence-id))
            (throw (ex-info "Relationship resolution requires review-evidence-id"
                            {:reason :invalid-relationship-resolution
                             :field :review-evidence-id})))
        review (some #(when (= review-evidence-id (:evidence-id %)) %)
                     (relationship-review-evidence-entries id record))
        _ (when-not review
            (throw (ex-info "Review is not derivable from this turn"
                            {:reason :relationship-review-not-found
                             :review-evidence-id review-evidence-id})))
        witness (required-resolution-witness! resolution witness)
        event-id (str "e-xiang-relationship-resolution-"
                      (sha1-hex (str review-evidence-id "|" (name resolution) "|"
                                     (:resolution-evidence-id witness))))
        resolved-at (iso (now-ms svc))
        stored {:evidence_id event-id
                :review_evidence_id review-evidence-id
                :resolution (name resolution)
                :witness witness
                :resolved_at resolved-at}
        existing (some #(when (= review-evidence-id (:review_evidence_id %)) %)
                       (:relationship_resolutions record))]
    (when (and existing (not= event-id (:evidence_id existing)))
      (throw (ex-info "Relationship review already has a different resolution"
                      {:reason :relationship-already-resolved
                       :review-evidence-id review-evidence-id})))
    (when-not existing
      (ts/update-record! store id
                         #(update % :relationship_resolutions (fnil conj []) stored)))
    (let [entry {:evidence-id event-id
                 :in-reply-to review-evidence-id
                 :subject {:ref/type :thread :ref/id id}
                 :type :coordination
                 :claim-type :assert
                 :author "xiang-turn-service"
                 :session-id (:session_id record)
                 :body {:event :relationship-resolution
                        :turn-record-id id
                        :review-evidence-id review-evidence-id
                        :resolution resolution
                        :witness witness
                        :resolved-at resolved-at}
                 :tags [:xiang-relationship-resolution
                        (keyword (str "relationship-resolution-" (name resolution)))]}
          append-result (append-evidence! svc entry (cfg svc :store-busy-delays))]
      {:id id :resolution stored :evidence entry
       :idempotent? (boolean existing) :append append-result})))

(def ^:private pattern-outcome-fields
  {:applied [:use-evidence-id :effect]
   :adapted [:residual-evidence-id :residual-quote :adaptation]
   :rejected [:residual-evidence-id :residual-quote :reason]
   :obvious [:rationale]})

(defn- required-pattern-outcome-witness!
  [outcome witness]
  (when-not (map? witness)
    (throw (ex-info "Pattern outcome requires a witness map"
                    {:reason :invalid-pattern-outcome :field :witness})))
  (doseq [field (cons :outcome-evidence-id (get pattern-outcome-fields outcome))]
    (when (str/blank? (str (get witness field)))
      (throw (ex-info (str "Pattern outcome witness requires " field)
                      {:reason :invalid-pattern-outcome :field field}))))
  witness)

(defn- retrieved-patterns
  [store id pattern-id]
  (->> (ts/read-pattern-candidates store id)
       (mapcat (fn [[query hits]]
                 (for [candidate hits
                       :when (= pattern-id (str (:id candidate)))]
                   {:query (name query)
                    :candidate (select-keys candidate [:id :score :title])})))
       (sort-by :query)
       vec))

(defn record-pattern-outcome!
  "Record what happened to one pattern actually retrieved for a settled turn.

  The candidate sidecar is authoritative: an arbitrary pattern id is refused.
  Repeating an identical outcome is idempotent; changing it is refused so that
  later learning sees an observation history rather than an overwritten label."
  [svc id {:keys [pattern-id outcome witness]}]
  (let [store (cfg svc :store)
        record (or (ts/read-record store id)
                   (throw (ex-info "Turn record not found"
                                   {:reason :record-not-found :id id})))
        _ (when-not (and (contains? #{"analyzed" "drafted"} (:analysis_status record))
                         (:happened_summary record))
            (throw (ex-info "Pattern outcomes require a settled turn"
                            {:reason :turn-not-settled :id id})))
        pattern-id (str pattern-id)
        _ (when (str/blank? pattern-id)
            (throw (ex-info "Pattern outcome requires pattern-id"
                            {:reason :invalid-pattern-outcome :field :pattern-id})))
        outcome (some-> outcome name keyword)
        _ (when-not (contains? pattern-outcome-fields outcome)
            (throw (ex-info "Unknown pattern outcome"
                            {:reason :invalid-pattern-outcome :field :outcome})))
        retrievals (retrieved-patterns store id pattern-id)
        _ (when-not (seq retrievals)
            (throw (ex-info "Pattern was not retrieved for this turn"
                            {:reason :pattern-candidate-not-found :pattern-id pattern-id})))
        witness (required-pattern-outcome-witness! outcome witness)
        event-id (str "e-xiang-pattern-outcome-"
                      (sha1-hex (str id "|" pattern-id "|" (name outcome) "|"
                                     (pr-str (into (sorted-map) witness)))))
        recorded-at (iso (now-ms svc))
        stored {:evidence_id event-id
                :pattern_id pattern-id
                :outcome (name outcome)
                :retrievals retrievals
                :witness witness
                :recorded_at recorded-at}
        existing (some #(when (= pattern-id (:pattern_id %)) %)
                       (:pattern_outcomes record))]
    (when (and existing (not= event-id (:evidence_id existing)))
      (throw (ex-info "Retrieved pattern already has a different outcome"
                      {:reason :pattern-outcome-exists :pattern-id pattern-id})))
    (when-not existing
      (ts/update-record! store id #(update % :pattern_outcomes (fnil conj []) stored)))
    (let [entry {:evidence-id event-id
                 :in-reply-to (:evidence_id record)
                 :subject {:ref/type :thread :ref/id id}
                 :type :coordination
                 :claim-type :assert
                 :author "xiang-turn-service"
                 :session-id (:session_id record)
                 :body {:event :pattern-outcome
                        :turn-record-id id
                        :pattern-id pattern-id
                        :retrievals retrievals
                        :outcome outcome
                        :witness witness
                        :recorded-at recorded-at}
                 :tags [:xiang-pattern-outcome
                        (keyword (str "pattern-outcome-" (name outcome)))]}
          append-result (append-evidence! svc entry (cfg svc :store-busy-delays))]
      {:id id :outcome stored :evidence entry
       :idempotent? (boolean existing) :append append-result})))

;; ---------------------------------------------------------------------------
;; Ports (the HAPPENED / DIDN'T HAPPEN heads-up display)

(def ^:private ports-session-cap 50)

(defn- trim-act-text
  [s]
  (let [s (str/trim (str (or s "")))]
    (if (> (count s) 120) (str (subs s 0 119) "…") s)))

(def ^:private stored-act-keys
  [:id :kind :author :at :to :turn :record :port? :standing? :target
   :carries-out :about :option :sha :repo :subject :start :end :text])

(def ^:private stored-system-act-keys
  (into stored-act-keys [:agent :session :reason :marked_reply_count]))

(defn- stored-act
  "The durable, bounded projection of one adapter act."
  [act]
  (cond-> (select-keys act (if (= "system" (:author act))
                             stored-system-act-keys
                             stored-act-keys))
    (contains? act :text) (update :text trim-act-text)))

(defn- session-end-cursor-path []
  (str (registry/session-end-outbox-path) ".cursor"))

(defn- advance-session-end-cursor!
  [transition-id]
  (let [path (session-end-cursor-path)]
    (io/make-parents path)
    (spit path (str transition-id "\n") :encoding "UTF-8")))

(defn- session-records
  [store session-id]
  (ts/list-records store :session-id session-id :limit 10000))

(defn- marked-reply-count
  [records]
  (reduce + (map #(count (tr/reply-marks (get-in % [:record :reply_text]))) records)))

(defn- last-ported-record
  [records]
  (->> records
       (filter #(map? (get-in % [:record :ports])))
       (sort-by #(get-in % [:record :created_at]))
       last))

(defn- session-act-index
  [records]
  (into {} (for [{:keys [record]} records
                 act (:acts record)]
             [(:id act) act])))

(defn- session-end-record-id
  [transition-id]
  (str "turn-end-" (subs (tr/sha256 transition-id) 0 12)))

(defn- session-end-turn-id
  [{:keys [agent at]}]
  (str agent "-session-end-" (str/replace at #"[:-]" "")))

(defn consume-session-end!
  "Persist one registry session-ended transition and schedule its port
   computation. Deterministic record ids make listener/replay delivery
   idempotent. The durable cursor advances only after the record exists."
  [svc {:keys [id agent old_session new_session reason at] :as transition}]
  (let [store (cfg svc :store)
        record-id (session-end-record-id id)
        records (session-records store old_session)]
    (if (ts/read-record store record-id)
      (do (advance-session-end-cursor! id)
          {:id record-id :created? false})
      (let [turn-id (session-end-turn-id transition)
            marked (marked-reply-count records)
            by-id (session-act-index records)
            open (get-in (last-ported-record records) [:record :ports :still_open])
            targets (->> open
                         (keep (fn [{act-id :act}]
                                 (when (not= "operator" (:author (by-id act-id)))
                                   act-id)))
                         distinct
                         sort
                         vec)
            envelope {:id (str turn-id "-n-0") :kind :notice :author "system"
                      :at at :to agent :agent agent :session old_session
                      :turn turn-id :record record-id :port? false :standing? false
                      :reason reason :marked_reply_count marked}
            lapses (mapv (fn [idx target]
                           {:id (str turn-id "-l-" idx) :kind :lapse :author "system"
                            :at at :target target :agent agent :session old_session
                            :turn turn-id :record record-id :port? false :standing? false})
                         (range) targets)
            mission-id (agent-mission-id svc agent)
            record (cond-> {:origin "system" :analysis_status "declared"
                    :agent_id agent :session_id old_session :created_at at
                    :turn_id turn-id :source_text (str "session ended: " reason)
                    :session_end {:id id :reason reason :new_session new_session}
                    :acts (into [envelope] lapses)}
                     mission-id (assoc :mission_id mission-id))
            written (ts/write-record-id! store record-id record)]
        (advance-session-end-cursor! id)
        ((cfg svc :schedule!) 0
         #(compute-ports! svc record-id {:session-cap 10000}))
        written))))

(defn- replay-session-ends!
  [svc]
  (let [outbox (io/file (registry/session-end-outbox-path))
        cursor-file (io/file (session-end-cursor-path))
        cursor (when (.isFile cursor-file) (str/trim (slurp cursor-file :encoding "UTF-8")))
        transitions (if (.isFile outbox)
                      (->> (str/split-lines (slurp outbox :encoding "UTF-8"))
                           (remove str/blank?)
                           (map #(json/parse-string % true)))
                      [])
        pending (if (str/blank? cursor)
                  transitions
                  (let [after (drop-while #(not= cursor (:id %)) transitions)]
                    (if (seq after) (rest after) transitions)))]
    (doseq [transition pending]
      (consume-session-end! svc transition))
    (count pending)))

(declare reap!)

(defn sweep-requested!
  "Reap once, scheduling nothing more, every `requested` record (newest
   LIMIT) that names a dispatch job. Scheduled reaps live in memory, so a
   restart drops them; `turn-view` settles a record somebody asks about, and
   this settles the rest (E-agency-turn-hardening O3). Returns the outcome
   counts."
  [svc & {:keys [limit] :or {limit 500}}]
  (->> (ts/list-records (cfg svc :store) :limit limit)
       (keep (fn [{:keys [id record]}]
               (when (and (contains? #{nil "requested"} (:analysis_status record))
                          (get-in record [:analysis_dispatch :job_id]))
                 (try (:outcome (reap! svc id {:tries 1}))
                      (catch Throwable _ :error)))))
       frequencies))

(def ^:private boot-sweep-delay-s
  ;; Late enough that the restored turn queues have drained their orphans
  ;; (resume-pending-drainers! at boot), so a lost job reads as failed.
  120)

(defn start!
  "Replay unconsumed registry session-end transitions and subscribe to new
   durable transitions, and schedule one `sweep-requested!`. Safe to call
   more than once for one service."
  [svc]
  (when-not (:session-end-listener @(:state svc))
    (replay-session-ends! svc)
    ((cfg svc :schedule!) boot-sweep-delay-s
     (fn [] (try (let [counts (sweep-requested! svc)]
                   (when (seq counts)
                     (println (str "[xiang] boot sweep of requested turns: " counts))))
                 (catch Throwable t
                   (set-health! svc :failing (str "boot sweep threw " (.getMessage t)))))))
    (let [remove! (registry/add-session-end-listener!
                   #(consume-session-end! svc %))]
      (swap! (:state svc) assoc :session-end-listener remove!)))
  svc)

(defn compute-ports!
  "The settled turn's HAPPENED / DIDN'T HAPPEN: run the turn-acts adapter
   over the session's settled turns (the last `ports-session-cap`, ordered
   by created_at) and store the kernel's answer on ID's record as :ports
   {:closed_this_turn [{:act :kind :text}] :still_open [{:act :kind :text
   :since}]}, each act carrying its paragraph/fragment text trimmed to 120
   characters so the HUD needs no lookup. Also store this record's bounded
   act projection as :acts, from the same successful computation. Drafted
   turns contribute their reply and commit acts but no operator fragments: 小象's parse is
   provisional. Run off the caller's path (the caller schedules this);
   never fails the turn — a failure sets health detail only."
  ([svc id]
   (compute-ports! svc id {}))
  ([svc id {:keys [session-cap] :or {session-cap ports-session-cap}}]
   (try
    (let [store (cfg svc :store)
          record (ts/read-record store id)
          settled (->> (ts/list-records store :session-id (:session_id record)
                                        :limit session-cap)
                       (keep (fn [{rid :id r :record}]
                               (let [status (:analysis_status r)]
                                 ;; Bell turns (origin "agent") settle
                                 ;; "declared" — no reading, ever; their
                                 ;; acts come from the prompt and the marked
                                 ;; reply (E-agency-work-orders W1).
                                 (when (or (contains? #{"analyzed" "drafted"} status)
                                           (and (= "declared" status)
                                                (contains? #{"agent" "system"} (:origin r))))
                                   {:record r
                                    :record-id rid
                                    :reading (if (= status "analyzed")
                                               (or (ts/read-analysis store rid) {})
                                               {:sentences []})
                                    :reply (or (:reply_text r) "")
                                    :commits (turn-acts/happened-commits (:happened_summary r))}))))
                       (sort-by #(get-in % [:record :created_at]))
                       vec)
          acts (turn-acts/session-acts settled)
          by-id (into {} (map (juxt :id identity) acts))
          ports (turn-acts/turn-ports acts (:turn_id record) id)
          in-force (set (:in-force ports))
          session-end (->> settled
                           (keep (fn [{:keys [record]}]
                                   (when (= "system" (:origin record))
                                     (first (:acts record)))))
                           (sort-by :at)
                           last)
          operator-mark (when session-end
                          (if (pos? (long (or (:marked_reply_count session-end) 0)))
                            "orphaned"
                            "unread"))
          record-acts (->> acts
                           (filter #(or (= id (:record %))
                                        (and (nil? (:record %))
                                             (= (:turn_id record) (:turn %)))))
                           (mapv stored-act))
          ;; Same rule as turn-acts/session-acts: only a record whose turn id
          ;; already appeared EARLIER in the settled order gets "@<record-id>".
          duplicate-turn-id? (some #(= (:turn_id record) (get-in % [:record :turn_id]))
                                   (take-while #(not= id (:record-id %)) settled))
          reply-base (if duplicate-turn-id?
                       (str (:turn_id record) "@" id)
                       (:turn_id record))
          reply-paragraphs (turn-acts/reply-paragraphs
                            record (or (:reply_text record) "") reply-base)
          entry (fn [act-id]
                  (let [a (by-id act-id)]
                    {:act act-id
                     :kind (some-> (:kind a) name)
                     :text (trim-act-text (:text a))}))]
      (ts/update-record! store id
                         #(assoc %
                                 :ports_status
                                 {:state "computed"
                                  :reason nil
                                  :computed_at (iso (now-ms svc))
                                  :rules_version turn-acts/rules-version}
                                 :acts record-acts
                                 :reply_paragraphs reply-paragraphs
                                 :standings
                                 {:in_force (:in-force ports)
                                  :adopted_not_applied
                                  (vec (sort (remove in-force (:promulgated ports))))}
                                 :obligations (:obligations ports)
                                 :ports
                                 {:closed_this_turn (mapv entry (:closed-this-turn ports))
                                  :still_open (mapv (fn [{:keys [act since]}]
                                                      (cond-> (assoc (entry act) :since since)
                                                        (and operator-mark
                                                             (= "operator" (:author (by-id act))))
                                                        (assoc :mark operator-mark)))
                                                    (:still-open ports))
                                  :inferred (:inferred ports)})))
      ;; 馬 alignment (futon3c.xiang.ma-reading) listens for :ported and reads
      ;; 象's acts from the GCC, so for an operator turn :ported is raised only
      ;; after the interpretation write has finished (or failed, recorded).
      (if (and (cfg svc :interpretations-enabled?)
               (= "operator" (:origin (ts/read-record (cfg svc :store) id))))
        (evidence-async! svc
         #(let [turn-store (cfg svc :store)
                current (assoc (ts/read-record turn-store id) :id id)
                result (try
                         ((or (cfg svc :interpretation-writer!) interpretations/write!)
                          (or (cfg svc :interpretation-config) (mention-writer/default-config)) current)
                         (catch Throwable e {:failed :interpretation-write-exception
                                             :detail (.getMessage e)}))]
            (try
              (ts/update-record! turn-store id (fn [r]
                                            ;; A retryable failure never replaces a success.
                                            (if (:written (:xiang_interpretations r)) r
                                                (assoc r :xiang_interpretations result))))
              (finally
                ;; Ports are computed and stored, and 象's interpretations
                ;; are written: the turn is ready to be read agent-reply-side.
                (notify-turn! svc {:event :ported :id id})))))
        (notify-turn! svc {:event :ported :id id}))
     (catch Exception e
       (let [reason (if (= :unknown-turn (:reason (ex-data e)))
                      "no-acts"
                      (.getMessage e))]
         (try
           (ts/update-record! (cfg svc :store) id
                              #(assoc % :ports_status
                                      {:state "unknown"
                                       :reason reason
                                       :computed_at (iso (now-ms svc))
                                       :rules_version turn-acts/rules-version}))
           (catch Exception _))
         (set-health! svc nil (str id ": ports not computed (" (.getMessage e) ")")))))))

;; ---------------------------------------------------------------------------
;; Record (session-mode--record-turn via the store)

(declare dispatch! draft!)

(def ^:private inline-draft-timeout-ms
  "How long record-turn! waits for a :soon/:later turn's 小象 draft before
   answering without it and letting the off-path draft finish the job."
  2000)

(defn record-turn!
  "Record one operator turn. OPTS are `tr/make-record`'s, plus :dispatch
   (:later, the default, waits for `attach-happened!`; :soon dispatches on
   the scheduler at delay 0, so the caller is answered at once and the
   reading still starts at send; :now dispatches synchronously, as an
   externally captured turn does; :none records only and marks
   the record \"declared\" — settled without a reading, never dispatched).
   Returns {:id :path :record :dispatch :draft} where :dispatch is the dispatch result or
   :pending/:skipped/:declared/:scheduled, and :draft is true exactly when
   小象's draft was written before this call returned (inline drafts are
   bounded at `inline-draft-timeout-ms`; a slow one continues off-path).
   A turn addressed to the analysis seat itself is recorded, never dispatched."
  [svc {:keys [dispatch agent-id caller caller-session] :or {dispatch :later} :as opts}]
  (let [{:keys [record redacted quotes]} (tr/make-record (merge {:vocabulary (cfg svc :vocabulary)
                                                          :now-ms (now-ms svc)}
                                                         (dissoc opts :dispatch :caller :caller-session)))
        ;; A bell turn (origin "agent") names who sent it; make-record has no
        ;; :caller opt, so it rides here (E-agency-work-orders W1).
        mission-id (agent-mission-id svc agent-id)
        record (cond-> record
                 caller (assoc :caller (str caller))
                 ;; The sender's session when the bell rang (Joe 2026-11-18:
                 ;; trace a bell from the nick to the session active then).
                 caller-session (assoc :caller_session (str caller-session))
                 mission-id (assoc :mission_id mission-id))
        {:keys [id path]} (ts/write-record! (cfg svc :store) record)
        _ (notify-turn! svc {:event :recorded :id id :how nil})
        _ (when (seq quotes) (ts/write-quotes! (cfg svc :store) id quotes))
        ;; Which agent turn this operator turn answers (Joe's `<mark>:`
        ;; pointers), resolved classically against the agent's turns since
        ;; his previous one. Never fails the record.
        _ (when-let [recent (cfg svc :recent-agent-turns)]
            (when (and agent-id (= "operator" (or (:origin record) "operator")))
              (try
                (let [{:keys [replies declared-intents]}
                      (rt/resolve-targets (:source_text record) (recent agent-id))]
                  (when (or (seq replies) (seq declared-intents))
                    (ts/update-record! (cfg svc :store) id
                                       #(assoc % :reply_to {:replies replies
                                                            :declared_intents declared-intents}))))
                (catch Exception _ nil))))
        ;; Off the request path: the caller (Emacs, synchronously) is waiting
        ;; on this response, and a busy futon1b must not hold it up.
        to-seat? (= (cfg svc :seat) agent-id)
        ;; The 小象 draft took 11 s on the live JVM (2026-10-03), past Emacs's
        ;; 10 s wait on this request. A turn dispatched now needs its draft
        ;; first; :soon/:later turns try the draft inline, bounded (M-象-2000:
        ;; it is usually ~0.1 s, and the caller wants it in the response),
        ;; falling back to the off-path draft when the bound is hit. dispatch!
        ;; drafts any record still without one.
        async-draft! (fn [] ((or (cfg svc :draft-async!) #((cfg svc :schedule!) 0 %))
                             #(draft! svc id)))
        [draft timed-out? draft-future]
        (cond
          (= dispatch :now) [(draft! svc id) false nil]
          (contains? #{:soon :later} dispatch)
          (let [f (future (draft! svc id))
                d (deref f inline-draft-timeout-ms ::timeout)]
            (if (identical? ::timeout d)
              ;; Do not cancel: this same future is the async fallback and
              ;; will write the draft when the slow effect completes.
              [nil true f]
              [d false nil]))
          :else [nil false nil])
        ;; On a timeout the off-path draft still happens: for :soon the
        ;; dispatch below drafts the record itself; :later needs the
        ;; scheduled draft, as does any record-only dispatch (:none).
        _ (when (not (contains? #{:now :soon :later} dispatch))
            (async-draft!))
        result (cond
                 to-seat? :skipped
                 (= dispatch :none) (do (ts/update-record! (cfg svc :store) id
                                                           #(assoc % :analysis_status "declared"))
                                        :declared)
                 (= dispatch :now) (dispatch! svc id {})
                 ;; :soon (the Emacs jvm recorder): the reading starts at
                 ;; send, off the request path — POST still answers at once;
                 ;; dispatch! drafts the record itself.
                 (= dispatch :soon) (do (ts/update-record! (cfg svc :store) id
                                                           #(assoc-in % [:analysis_dispatch :scheduled_at] (now-ms svc)))
                                        (if timed-out?
                                          ;; Do not race a second draft through dispatch!.
                                          ;; Once the timed-out draft lands, queue the reading.
                                          (future @draft-future
                                                  ((cfg svc :schedule!) 0 #(dispatch! svc id {})))
                                          ((cfg svc :schedule!) 0 #(dispatch! svc id {})))
                                        :scheduled)
                 :else :pending)]
    {:id id :path path :record (ts/read-record (cfg svc :store) id) :redacted redacted
     :dispatch result :draft (boolean (or draft (ts/read-draft (cfg svc :store) id)))}))

(defn draft!
  "Run the :draft effect over ID's source text and store the draft; nil when
   there is no effect, it returned nothing, or its output did not validate
   (a bad draft is logged in health, never stored)."
  [svc id]
  (when-let [draft-fn (cfg svc :draft)]
    (let [store (cfg svc :store)]
      (when-let [record (ts/read-record store id)]
        (try
          (when-let [raw (draft-fn (:source_text record))]
            (let [draft (tr/validate-draft record raw {:now-ms (now-ms svc)})]
              (ts/write-draft! store id draft)
              draft))
          (catch Exception e
            (set-health! svc nil (str id ": draft rejected: " (.getMessage e)))
            nil))))))

(defn store-draft!
  "Store a draft submitted from outside (the bridge, a widget) for ID."
  [svc id raw]
  (let [store (cfg svc :store)
        record (or (ts/read-record store id)
                   (throw (ex-info "Record not found" {:reason :record-not-found :id id})))
        draft (tr/validate-draft record raw {:now-ms (now-ms svc)})]
    (ts/write-draft! store id draft)
    draft))

(defn attach-happened!
  "Attach what the agent did while answering turn ID. The summary is
   classical (no LLM) and lands at turn finalisation, like the \"Cooked for
   Ns\" line: it never triggers or waits for a reading. Only a turn still
   `requested' with no job — a `files'-era record or a bridge's — is
   dispatched here, as before. On an already settled turn the summary joins
   the reading in the settled evidence packet (idempotent id, off-path).
   HAPPENED is a ready summary string or {:reply TEXT :commits [...]}; the
   reply text is also stored as the record's :reply_text (the input 大象
   reads, and the adapter's source for the reply's marked acts).
   :agent-session, a fn of the agent id, gives the agent's session now; a
   record still under the buffer's placeholder session takes it."
  [svc id happened & [{:keys [agent-session]}]]
  (let [store (cfg svc :store)
        placeholder? (fn [sid] (or (str/blank? (str sid)) (= "pending" sid)
                                   (str/includes? (str sid) "(awaiting session)")))
        ;; A first turn is recorded before the agent has a session, under
        ;; the buffer's placeholder; by the turn's end the session exists.
        ;; Without this the first turn sits in a session of its own and its
        ;; offers are invisible to the next turn's acceptance.
        _ (when agent-session
            (when-let [r (ts/read-record store id)]
              (when (placeholder? (:session_id r))
                (when-let [sid (try (agent-session (:agent_id r)) (catch Exception _ nil))]
                  (when-not (placeholder? sid)
                    (try (ts/update-record! store id #(assoc % :session_id sid))
                         (catch Exception _ nil)))))))
        ;; Whose work is this turn's? The Emacs note lists every commit made
        ;; in any repo while the turn ran; only the ones whose trailers credit
        ;; them to the turn's agent become acts. Foreign and unsigned commits
        ;; are kept on the record under :commits_excluded, never dropped
        ;; silently. (The session fix above ran first, so a first turn's
        ;; session is real here.)
        current (ts/read-record store id)
        {:keys [commits excluded]}
        (if (map? happened)
          (filter-turn-commits (:agent_id current) (:session_id current)
                               (:commits happened))
          {:commits nil :excluded []})
        happened (if (map? happened) (assoc happened :commits commits) happened)
        summary (try (cond (string? happened) happened
                           (map? happened) (happened-summary (:reply happened) (:commits happened))
                           :else nil)
                     (catch Exception _ nil))
        reply (when (map? happened) (:reply happened))
        reply? (and (map? happened) (contains? happened :reply))
        reply-at (when reply?
                   (or (:reply-at happened) (iso (now-ms svc))))]
    (when summary
      (try (ts/update-record! store id #(cond-> (assoc % :happened_summary summary)
                                          reply? (assoc :reply_text reply
                                                        :reply_at reply-at)
                                          reply? (dissoc :reply_absence)
                                          (seq excluded) (assoc :commits_excluded (vec excluded))))
           (catch Exception _ nil)))
    (let [record (ts/read-record store id)
          status (:analysis_status record)]
      (when (and reply? summary (= reply (:reply_text record)) (= reply-at (:reply_at record)))
        (write-mentions-async! svc (assoc record :id id) :reply_text))
      (cond
        (nil? record) {:dispatched false :reason :record-not-found}
        (= (cfg svc :seat) (:agent_id record)) {:dispatched false :reason :addressed-to-seat}
        (contains? #{"analyzed" "drafted"} status)
        (do (settle-evidence! svc id
                              (if (= status "analyzed")
                                (or (ts/read-analysis store id) {})
                                (or (ts/read-draft store id) {}))
                              (keyword status))
            {:dispatched false :reason (keyword status)})
        (contains? #{"declared" "not-requested"} status)
        (do
          ;; A bell turn (origin "agent", dispatch :none) settles without a
          ;; reading: the happened note completes it, and its ports are
          ;; computed here, off the caller's path (E-agency-work-orders W1).
          ;; Operator "declared" records keep the old reading — nothing runs.
          (when (and (= "declared" status) (= "agent" (:origin record)))
            (write-mentions-async! svc (assoc record :id id) :source_text)
            (evidence-async! svc
             #(compute-ports! svc id)))
          {:dispatched false :reason (keyword status)})
        (get-in record [:analysis_dispatch :job_id])
        {:dispatched false :reason :already-dispatched}

        ;; A "soon" dispatch is drafting (11 s live) and has no job id yet: a
        ;; short reply ending inside that window must not dispatch it twice.
        ;; Bounded, so a mark stranded by a JVM restart still lets the turn go.
        (when-let [at (get-in record [:analysis_dispatch :scheduled_at])]
          (< (- (now-ms svc) at) (* 5 60 1000)))
        {:dispatched false :reason :dispatch-scheduled}
        :else (dispatch! svc id {})))))

(defn attach-reply-absence!
  "Record that an operator invoke terminated without a reply. Existing reply
  text wins; attach-happened! removes the receipt if a retry later replies."
  [svc id reason evidence-id]
  (let [store (cfg svc :store)
        reason (if (= "interrupted" (name reason)) "interrupted" "error")]
    (try
      (ts/update-record!
       store (str id)
       (fn [record]
         (if (or (not= "operator" (or (:origin record) "operator"))
                 (contains? record :reply_text))
           record
           (assoc record :reply_absence
                  (cond-> {:reason reason :at (iso (now-ms svc))}
                    evidence-id (assoc :evidence_id (str evidence-id)))))))
      (catch Exception e
        (set-health! svc nil (str id ": reply absence not stored: " (.getMessage e)))
        nil))))

;; ---------------------------------------------------------------------------
;; Dispatch (session-mode--dispatch-analysis)

(declare dispatch-to!)

(defn- schedule-reap! [svc id agent tries store-busy-delays delay-s]
  ((cfg svc :schedule!) delay-s
   (fn [] (try (reap! svc id {:agent agent :tries tries :store-busy-delays store-busy-delays})
               (catch Throwable t
                 (set-health! svc :failing (str id ": reap threw " (.getMessage t)))
                 {:outcome :error :reason (.getMessage t)})))))

(defn dispatch!
  "Ask AGENT (default `analysis-seat`) to interpret the turn recorded as ID.
   Fire and forget: the bell is sent, its job id written onto the record, and
   a reap scheduled. A failed send leaves the record `requested`, which is the
   honest state. Returns {:dispatched bool :agent :job-id :reason}."
  [svc id {:keys [agent store-busy-delays]}]
  (let [store (cfg svc :store)
        agent (or agent (analysis-seat svc))
        path (ts/record-path store id)]
    (if-not (ts/read-record store id)
      {:dispatched false :reason :record-not-found}
      (let [status (:analysis_status (ts/read-record store id))]
        (if (#{"declared" "not-requested"} status)
          ;; Declared (dispatch :none) records are settled without a reading;
          ;; not-requested records were taken while the analysis policy was
          ;; `never' (e.g. 象-off): recorded, but never to be read. Neither may
          ;; be queued by dispatch, retry or sweep.
          {:dispatched false :reason (keyword status)}
      (let [record (ts/read-record store id)
            draft (or (ts/read-draft store id) (draft! svc id))]
        (if (and draft (cfg svc :skip-routine?) (tr/routine-draft? record draft)
                 (contains? #{nil "requested"} (:analysis_status record)))
          ;; Routine: the draft is the reading. Recorded as such, never queued.
          (do (ts/update-record! store id #(assoc % :analysis_status "drafted"))
              (settle-evidence! svc id draft :drafted)
              (set-health! svc nil (str id ": routine, settled by the draft"))
              {:dispatched false :reason :drafted :agent nil})
          (dispatch-to! svc id agent store-busy-delays record draft path))))))))

(defn candidate-queries
  "What to search the library for before dispatch: the draft's fragments
   when there is a draft, else the record's sentences. Short tokens such as
   \"Yes.\" are skipped; BM25 over them returns noise."
  [record draft]
  (->> (if (seq (:fragments draft)) (map :text (:fragments draft)) (map :text (:sentences record)))
       (map str)
       (remove #(< (tr/word-count %) 2))
       distinct
       vec))

(defn find-pattern-candidates!
  "Run the :pattern-candidates effect for ID and store the result; nil when
   there is no effect, nothing to ask, or it failed (logged in health)."
  [svc id record draft]
  (when-let [find (cfg svc :pattern-candidates)]
    (let [queries (candidate-queries record draft)]
      (when (seq queries)
        (try
          (when-let [found (find queries)]
            (when (map? found)
              (ts/write-pattern-candidates! (cfg svc :store) id found)
              found))
          (catch Exception e
            (set-health! svc nil (str id ": pattern candidates failed: " (.getMessage e)))
            nil))))))

(defn- missing-seat? [response]
  (and (= 404 (:status response))
       (re-find #"(?i)agent-not-found|Agent not registered" (str (:error response)))))

(defn- missing-seats [record]
  (let [{:keys [attempts dispatch_failures]} (:analysis_dispatch record)]
    (into (set (keep #(get-in % [:outcome :missing_agent]) attempts))
          (keep #(when (missing-seat? {:status (:http_status %) :error (:error %)})
                   (:agent %)))
          dispatch_failures)))

(defn- dispatch-once!
  [svc id agent store-busy-delays record draft path]
  (let [store (cfg svc :store)
        _ (note-dispatch! svc id agent)
        candidates (find-pattern-candidates! svc id record draft)
        brief-fn (if (= "agent" (:origin record)) tr/agent-brief tr/analysis-brief)
        brief (brief-fn id path (cond-> {:requisition (cfg svc :requisition)
                                        :paths (cfg svc :brief-paths)
                                        :vocabulary (cfg svc :vocabulary)}
                                 draft (assoc :draft draft :draft-path (ts/draft-path store id))
                                 candidates (assoc :candidates candidates
                                                   :candidates-path (ts/pattern-candidates-path store id))))
        reset-every (cfg svc :reset-every)
        count-before (:dispatch-count @(:state svc))
        reset? (and reset-every (>= count-before reset-every) (cfg svc :reset-seat!))
        _ (when reset?
            (try ((cfg svc :reset-seat!) agent) (catch Exception _ nil)))
        response (try ((cfg svc :bell!) {:agent-id agent :prompt brief
                                         :caller (cfg svc :caller)
                                         :surface (cfg svc :surface)
                                         :mode "work" :type "request"})
                      (catch Exception e {:ok false :error (.getMessage e)}))]
        (if (and (:ok response) (:job-id response))
          (let [job-id (str (:job-id response))]
            (swap! (:state svc) assoc :dispatch-count (if reset? 1 (inc count-before)))
            (try (ts/update-record! store id #(assoc-in % [:analysis_dispatch :job_id] job-id))
                 (catch Exception _ nil))
            (schedule-reap! svc id agent nil store-busy-delays (cfg svc :reap-after))
            {:dispatched true :agent agent :job-id job-id})
          (let [reason (str "dispatch to " agent " failed"
                            (when-let [s (:status response)] (str " (http " s ")"))
                            (when-let [e (:error response)] (str ": " e)))]
            (try
              (let [failure {:at (iso (now-ms svc))
                             :agent agent
                             :failure_kind "dispatch/failed"
                             :http_status (when (integer? (:status response))
                                            (:status response))
                             :error (some-> (:error response) str)}]
                (ts/update-record!
                 store id
                 #(update-in % [:analysis_dispatch :dispatch_failures]
                             (fn [history]
                               (->> (conj (vec (or history [])) failure)
                                    (take-last 5) vec)))))
              (catch Exception _ nil))
            ;; No job exists to finish this dispatch. Keeping it outstanding
            ;; would charge the seat-load allocator for an hour for no work.
            (note-done! svc id)
            (when-not (missing-seat? response)
              (set-health! svc :failing reason))
            {:dispatched false :agent agent :reason reason :response response}))))

(defn- dispatch-to!
  [svc id agent store-busy-delays record draft path]
  (let [missing (missing-seats record)]
    (loop [seat (if (contains? missing agent) (available-seat svc missing) agent)
           excluded missing]
      (if-not seat
        {:dispatched false :reason :no-available-seat}
        (let [result (dispatch-once! svc id seat store-busy-delays record draft path)
              response (:response result)]
          (if (missing-seat? response)
            (let [excluded (conj excluded seat)]
              (println "[xiang] skip unregistered seat" seat)
              (if-let [next-seat (available-seat svc excluded)]
                (recur next-seat excluded)
                (do (set-health! svc :failing (:reason result))
                    result)))
            result))))))

;; ---------------------------------------------------------------------------
;; Retry (turn_dispatch_reap.py --retry)

(defn retry!
  "Put ID back to `requested` before re-dispatching it; the old attempt is
   kept under analysis_dispatch.attempts. A \"declared\" record (dispatch
   :none) is settled without a reading and is left alone."
  [svc id]
  (ts/update-record! (cfg svc :store) id
                     (fn [record]
                       (if (= "declared" (:analysis_status record))
                         record
                         (let [disp (or (:analysis_dispatch record) {})
                               old (select-keys disp [:job_id :outcome])
                               disp (cond-> (dissoc disp :job_id :outcome)
                                      (seq old) (update :attempts (fnil conj []) old))]
                           (assoc record :analysis_dispatch disp :analysis_status "requested")))))
  nil)

;; ---------------------------------------------------------------------------
;; Withdrawals (session-mode--process-withdrawals)

(defn- field [record k]
  (let [v (get record k)] (when-not (nil? v) v)))

(defn- post-inferred-withdrawal [svc record-id record fragment-id fragment]
  (let [target (tr/g fragment :target)
        idempotency-key (str record-id ":" fragment-id)]
    (if (nil? target)
      {:fragment_id fragment-id :status 422 :reason "target-unresolved"
       :idempotency_key idempotency-key}
      (let [payload (cond-> {:caller "xiang"
                             :agent (field record :agent_id)
                             :session (field record :session_id)
                             :interpretation-id (or (field record :turn_id) record-id)
                             :interpretation-version (field record :interpretation_version)
                             :idempotency-key idempotency-key}
                      (not= target "seat-active-card") (assoc :target target))
            post (cfg svc :post-withdrawal)
            response (try (if post (post payload) {:status 0 :error "no withdrawal route bound"})
                          (catch Exception e {:status 0 :error (.getMessage e)}))
            body (:json response)
            reason (or (some-> (tr/g body :reason) name) (:error response))
            effect-id (or (tr/g (tr/g body :record) :id) (tr/g body :effect-id))]
        {:fragment_id fragment-id :status (or (:status response) 0)
         :reason reason :effect_id effect-id :idempotency_key idempotency-key}))))

(defn- post-negation-interpretation [svc record fragment-id fragment]
  (let [operator-evidence-id (field record :evidence_id)]
    (if-not (and (string? operator-evidence-id) (not (str/blank? operator-evidence-id)))
      {:fragment_id fragment-id :status 0 :evidence_id nil :resolution nil :reason "no-evidence-id"}
      (let [target (tr/g fragment :target)
            payload (cond-> {:caller "xiang"
                             :operator-evidence-id operator-evidence-id
                             :fragment-id fragment-id
                             :fragment-text (tr/g fragment :text)
                             :analysis-version (field record :interpretation_version)}
                      (and (string? target) (str/starts-with? target "act:")) (assoc :target target))
            post (cfg svc :post-negation)
            response (try (if post (post payload) {:status 0 :error "no negation route bound"})
                          (catch Exception e {:status 0 :error (.getMessage e)}))
            body (:json response)
            entry (tr/g body :entry)
            evidence-id (tr/g entry :evidence/id)
            resolution (tr/g (tr/g entry :evidence/body) :resolution)
            reason (or (some-> (tr/g body :reason) name) (:error response))]
        {:fragment_id fragment-id :status (or (:status response) 0)
         :evidence_id evidence-id :resolution resolution :reason reason}))))

(defn- deliver-notice
  "Publish OUTCOME's header notice once; returns the outcome, changed or not."
  [svc record outcome]
  (if-let [notice (tr/withdrawal-notice outcome)]
    (if (or (:header_notice_published_at outcome) (:header_notice_give_up_reason outcome))
      outcome
      (let [payload (cond-> {:caller "xiang"
                             :agent (:agent_id record) :session (:session_id record)
                             :notice-id (:idempotency_key outcome)
                             :kind (:kind notice)}
                      (:effect_id notice) (assoc :effect-id (:effect_id notice)))
            deliver (cfg svc :deliver-notice)
            response (try (if deliver (deliver payload) {:status 0 :error "no notice route bound"})
                          (catch Exception e {:status 0 :error (.getMessage e)}))
            status (or (:status response) 0)]
        (if (<= 200 status 299)
          (assoc outcome :header_notice_published_at (iso (now-ms svc)))
          (let [attempts (inc (or (:header_notice_attempts outcome) 0))]
            (cond-> (assoc outcome :header_notice_attempts attempts)
              (>= attempts (cfg svc :notice-max-attempts))
              (assoc :header_notice_give_up_reason
                     (str "http-" status (when-let [e (:error response)] (str ":" e)))))))))
    outcome))

(defn process-withdrawals!
  "Apply newly analysed withdraw interpretations for record ID: post each
   as a provisional withdrawal and a negation interpretation (once, by
   fragment id), publish its header notice, and write every outcome onto the
   record. Returns the outcomes written."
  [svc id]
  (let [store (cfg svc :store)
        record (ts/read-record store id)
        analysis (ts/read-analysis store id)]
    (when (and record analysis (= "operator" (:origin record)))
      (let [existing (vec (or (:withdrawal_effects record) []))
            done (set (map :fragment_id existing))
            negations (vec (or (:negation_interpretations record) []))
            negation-done (set (map :fragment_id negations))
            pairs (tr/withdrawal-fragments analysis)
            new-outcomes (vec (for [[fid fragment] pairs :when (not (done fid))]
                                (post-inferred-withdrawal svc id record fid fragment)))
            new-negations (vec (for [[fid fragment] pairs :when (not (negation-done fid))]
                                 (post-negation-interpretation svc record fid fragment)))
            _ (when (and (some #(and (= 403 (:status %)) (= "no-grant" (:reason %))) new-outcomes)
                         (not (:notified-no-grant @(:state svc))))
                (swap! (:state svc) assoc :notified-no-grant true)
                (set-health! svc nil "象: inferred withdrawals are off until Joe's grant exists"))
            all (mapv #(deliver-notice svc record %) (into existing new-outcomes))
            all-negations (into negations new-negations)]
        (when (or (seq new-outcomes) (seq new-negations) (not= all existing))
          (ts/update-record! store id #(assoc % :withdrawal_effects all
                                              :negation_interpretations all-negations)))
        all))))

(defn- handle-analyzed! [svc id]
  (note-done! svc id)
  (let [failure (try (process-withdrawals! svc id) nil (catch Throwable t t))]
    (if failure
      (do (try (ts/update-record! (cfg svc :store) id
                                  #(assoc % :withdrawal_processing_error
                                          {:at (iso (now-ms svc))
                                           :error (.getName (class failure))
                                           :message (subs (str (.getMessage ^Throwable failure))
                                                          0 (min 500 (count (str (.getMessage ^Throwable failure)))))}))
               (catch Exception _ nil))
          (set-health! svc :failing (str id ": withdrawal processing failed")))
      (do (try (ts/update-record! (cfg svc :store) id #(assoc % :withdrawal_processing_error nil))
               (catch Exception _ nil))
          (set-health! svc :ok (str id ": analysed"))))))

;; ---------------------------------------------------------------------------
;; Reap (session-mode--reap-dispatch + turn_dispatch_reap.py --apply)

(defn reap!
  "Ask what became of ID's dispatch and write the answer onto the record.
   OPTS: :agent (the seat it went to), :tries (reaps left; nil = the full
   schedule), :store-busy-delays (remaining redispatch schedule, or
   :exhausted). Returns {:outcome KEYWORD ...} where KEYWORD is one of
   :analyzed :running :refused :failed :unreachable :benched :skipped :store-busy
   :no-job-id :record-not-found."
  [svc id {:keys [agent tries store-busy-delays]}]
  (let [store (cfg svc :store)
        record (ts/read-record store id)]
    (cond
      (nil? record) {:outcome :record-not-found}

      ;; The published analysis is the authority, not the flag.
      (or (ts/analysis-published? store id)
          (not (contains? #{nil "requested"} (:analysis_status record))))
      (do (when (ts/analysis-published? store id)
            ;; The seat's complete() wrote the analysis file but, for nine
            ;; 2026-10-16 turns, not the flag. Every reader of a `requested`
            ;; record reaps it (turn-view), so without the flag the reap,
            ;; the settle and its evidence write repeat on every poll.
            (when (contains? #{nil "requested"} (:analysis_status record))
              (try (ts/update-record! store id #(assoc % :analysis_status "analyzed"))
                   (catch Exception _ nil)))
            (handle-analyzed! svc id)
            ;; The 象 seats publish with session_turn_analysis.py, which
            ;; writes the analysis and the flag itself and never calls
            ;; `publish-analysis!`; the reap is the JVM's first sight of
            ;; the reading. Settle here too (evidence and ports), else
            ;; neither is ever written for those turns (none were from
            ;; 2026-10-04 00:10 until this fix). Idempotent: the entry id
            ;; is deterministic and ports are recomputed whole.
            (settle-evidence! svc id (or (ts/read-analysis store id) {}) :analyzed))
          {:outcome :analyzed :status (:analysis_status (or (ts/read-record store id) record))})

      :else
      (let [job-id (get-in record [:analysis_dispatch :job_id])]
        (if-not job-id
          {:outcome :no-job-id}
          (let [job (try ((cfg svc :job-status) job-id)
                         (catch Exception e {:unreachable (.getMessage e)}))
                {:keys [outcome state reason failure-kind failure-kind-source]}
                (tr/job-outcome job)
                persisted-outcome
                (cond-> {:state state :reason reason}
                  failure-kind
                  (assoc :failure_kind (str/replace-first (str failure-kind) #"^:" "")
                         :failure_kind_source (name failure-kind-source)))
                ;; A reap on read (`turn-view`) carries no :agent, and the
                ;; failover branch below needs one: without it a Kimi 403 was
                ;; written as a plain failure and the pool never benched
                ;; (fourteen turns, 2026-10-16 04:52-05:49Z). The job knows
                ;; the seat it went to.
                agent (or agent (some-> (tr/g job :agent-id) str))
                late-tries (cfg svc :reap-late-tries)
                tries (or tries (+ 3 late-tries))]
            (case outcome
              :unreachable
              (do (set-health! svc :failing (str id ": job status unreachable"))
                  {:outcome :unreachable :reason reason})

              :running
              (if (> tries 1)
                (let [left (dec tries)
                      delay (if (> left late-tries) (cfg svc :reap-after) (cfg svc :reap-late-after))]
                  (schedule-reap! svc id agent left store-busy-delays delay)
                  {:outcome :running :state state :next-reap-s delay :tries-left left})
                {:outcome :running :state state :tries-left 0})

              ;; :refused or :failed
              (cond
                (and agent (contains? #{:provider/quota :provider/auth :provider/unreachable
                                        :agent-not-found} failure-kind))
                (let [missing? (= :agent-not-found failure-kind)
                      excluded (conj (missing-seats record) agent)
                      _ (if missing?
                          (println "[xiang] skip unregistered seat" agent)
                          (bench-seat! svc agent reason))
                      other (available-seat svc excluded)
                      attempt (cond-> persisted-outcome missing? (assoc :missing_agent agent))]
                  (ts/update-record! store id #(assoc-in % [:analysis_dispatch :outcome] attempt))
                  (note-done! svc id)
                  (if other
                    (do (retry! svc id)
                        (let [sent (dispatch! svc id {:agent other})]
                          (if (:dispatched sent)
                            (do (set-health! svc nil (str agent " " reason "; " (:agent sent) " took " id))
                                {:outcome (if missing? :skipped :benched) :agent agent :reason reason})
                            {:outcome :failed :agent (:agent sent) :reason (:reason sent)})))
                    (do (ts/update-record! store id #(assoc % :analysis_status (name outcome)))
                        (set-health! svc :failing (str id ": " reason))
                        {:outcome outcome :state state :reason reason})))

                ;; Transient futon1b admission load: retry on the bounded schedule.
                (and (= :clock/store-busy failure-kind)
                     (not= store-busy-delays :exhausted)
                     (seq (or store-busy-delays (cfg svc :store-busy-delays))))
                (let [delays (or store-busy-delays (cfg svc :store-busy-delays))
                      delay (first delays)
                      remaining (or (seq (rest delays)) :exhausted)]
                  (ts/update-record! store id
                                     #(assoc-in % [:analysis_dispatch :outcome]
                                                persisted-outcome))
                  (set-health! svc nil (str id ": futon1b busy; retrying in " delay "s"))
                  ((cfg svc :schedule!) delay
                   (fn [] (try (retry! svc id)
                               (dispatch! svc id {:agent agent :store-busy-delays remaining})
                               (catch Throwable t
                                 (set-health! svc :failing (str id ": could not prepare store-busy retry: " (.getMessage t)))))))
                  {:outcome :store-busy :retry-in-s delay})

                :else
                (do (ts/update-record! store id
                                       #(-> % (assoc :analysis_status (name outcome))
                                            (assoc-in [:analysis_dispatch :outcome] persisted-outcome)))
                    (note-done! svc id)
                    (set-health! svc :failing (str id ": job refused or failed"))
                    {:outcome outcome :state state :reason reason})))))))))

;; ---------------------------------------------------------------------------
;; Publish (session_turn_analysis.py complete)

(defn publish-analysis!
  "Validate ANALYSIS against record ID and publish it beside the record,
   then process its withdrawals. OPTS :pattern-source and :rnode-contract as
   for `tr/validate-analysis`. Throws ex-info {:reason :invalid-analysis |
   :analysis-exists | :record-not-found}."
  [svc id analysis opts]
  (let [store (cfg svc :store)
        record (or (ts/read-record store id)
                   (throw (ex-info "Record not found" {:reason :record-not-found :id id})))
        canonical (-> (tr/validate-analysis record analysis (assoc opts :now-ms (now-ms svc)))
                      (tr/annotate-with-draft (ts/read-draft store id))
                      (assoc :request_file (ts/record-path store id)
                             :request_sha256 (tr/sha256 (slurp (ts/record-path store id) :encoding "UTF-8"))))
        published (ts/publish-analysis! store id canonical)]
    (settle-evidence! svc id canonical :analyzed)
    (handle-analyzed! svc id)
    (assoc published :analysis canonical)))

;; ---------------------------------------------------------------------------
;; Reading

(defn turn-view
  "Record ID with its analysis and candidates, for a client: {:id :record
   :analysis :candidates :notices}. :notices are the fixed withdrawal notice
   lines a REPL would have shown, derived from withdrawal_effects."
  [svc id]
  (let [store (cfg svc :store)
        record (ts/read-record store id)]
    ;; A record still `requested` with a job id is reaped once here, with no
    ;; follow-up scheduled. Scheduled reaps live in memory and a JVM restart
    ;; drops them, which left four 2026-10-16 turns `requested` behind dead
    ;; jobs while Emacs polled them 225 times; asking settles them instead.
    (when (and record
               (contains? #{nil "requested"} (:analysis_status record))
               (get-in record [:analysis_dispatch :job_id]))
      (try (reap! svc id {:tries 1})
           (catch Throwable t
             (set-health! svc :failing (str id ": reap on read threw " (.getMessage t))))))
    (when-let [record (ts/read-record store id)]
      {:id id
       :record record
       :draft (ts/read-draft store id)
       :pattern_candidates (ts/read-pattern-candidates store id)
       :analysis (ts/read-analysis store id)
       :candidates (ts/read-candidates store id)
       :notices (vec (keep (fn [o] (when-let [n (tr/withdrawal-notice o)]
                                    (assoc n :fragment_id (:fragment_id o))))
                           (:withdrawal_effects record)))})))

(defn draft-agreement
  "How often 象's reading changed 小象's draft, summed over the store's
   analysed records (optionally one :session-id / :agent-id): the
   :draft_agreement counts, plus :drafted (settled without a reading),
   :with-draft and :without-draft record counts. This is the number that
   says whether the LLM pass still earns its cost for a given intent."
  [svc & {:keys [session-id agent-id limit] :or {limit 1000}}]
  (let [store (cfg svc :store)
        records (ts/list-records store :session-id session-id :agent-id agent-id :limit limit)
        analyses (keep (fn [{:keys [id record]}]
                         (when (= "analyzed" (:analysis_status record))
                           [(:draft_agreement (ts/read-analysis store id)) record]))
                       records)]
    {:records (count records)
     :drafted (count (filter #(= "drafted" (get-in % [:record :analysis_status])) records))
     :analysed (count analyses)
     :with-draft (count (filter first analyses))
     :without-draft (count (remove first analyses))
     :totals (reduce (fn [acc [da _]] (merge-with + acc (or da {})))
                     {:agreed 0 :relabelled 0 :resegmented 0 :new 0 :dropped 0 :unsure 0
                      :draft_fragments 0 :published_fragments 0}
                     analyses)}))
