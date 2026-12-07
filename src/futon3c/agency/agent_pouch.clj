(ns futon3c.agency.agent-pouch
  "Persistent warm Claude process pouch.

   One pouch owns one long-lived `claude --print --input-format stream-json`
   process per agent-id. A turn writes one JSON user event to stdin and reads
   stdout until the matching `result` event. Callers keep the cold invoke path as
   fallback; this namespace only manages warm process lifecycle."
  (:require [cheshire.core :as json]
            [futon3c.agency.agent-context :as agent-context]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.job-tree :as job-tree]
            [futon3c.agency.turn-queue :as turn-queue]
            [futon3c.dev.config :as config]
            [futon3c.util.cwd :as cwd]
            [futon3c.util.own-group :as own-group])
  (:import [java.io BufferedReader BufferedWriter InputStreamReader OutputStreamWriter]
           [java.time Instant]
           [java.util.concurrent ArrayBlockingQueue LinkedBlockingQueue
            RejectedExecutionException ThreadFactory ThreadPoolExecutor
            TimeUnit TimeoutException]
           [java.util.concurrent.locks ReentrantLock]))

(defonce ^:private !pouches (atom {}))
(defonce ^:private !registry-lock (Object.))

(def ^:private default-timeout-ms (* 60 60 1000))
(def ^:private default-missing-trailer-grace-ms 90000)
(def ^:private default-idle-ttl-ms (* 30 60 1000))
(def ^:private default-max-warm 8)

(defn- bool-prop-or-env [k default]
  (let [prop (System/getProperty k)]
    (if (some? prop)
      (not (#{"0" "false" "no" "off"} (str/lower-case (str/trim prop))))
      (config/env-bool k default))))

(defn- long-prop-or-env [k default]
  (let [raw (or (System/getProperty k) (config/env k))]
    (try
      (if (str/blank? (str raw))
        default
        (long (Long/parseLong (str/trim (str raw)))))
      (catch Throwable _
        default))))

(defn enabled?
  "Load-dark Kangaroo flag. Default OFF."
  []
  (bool-prop-or-env "FUTON3C_KANGAROO" false))

(defn demux?
  "Load-dark flag for the demultiplexing pouch reader (D6, E-unsolicited-pouch-turns).
   Default OFF; the OFF path is byte-for-byte the original synchronous read."
  []
  (bool-prop-or-env "FUTON3C_POUCH_DEMUX" false))

(defonce ^:private !unsolicited-sink (atom nil))

(def agent-initiated-marker
  "Visible attribution for a pouch turn that no operator turn solicited."
  "[AGENT-INITIATED — NOT A REPLY]")

(defn make-unsolicited-sink
  "Adapt DELIVER! to the `(fn [agent-id turn])` pouch sink contract.
   DELIVER! receives a surface-neutral map whose speaker contains the mandatory
   agent-initiated marker; operator-surface adapters must preserve that speaker."
  [deliver!]
  (fn [agent-id turn]
    (deliver! {:agent-id (str agent-id)
               :session-id (:session-id turn)
               :speaker (str agent-id " " agent-initiated-marker)
               :text (str (:result turn))})))

(defn set-unsolicited-sink!
  "Register (fn [agent-id turn]) for turns the agent took that no feed-turn!
   solicited — a background-task completion re-invoking it. Without a sink
   they are logged. They must never be discarded silently (the old
   drain-pending! behaviour) nor returned to the next caller (the desync)."
  [f]
  (reset! !unsolicited-sink f))

(defonce ^:private unsolicited-delivery-executor
  ;; The demux thread is the pouch's sole stdout reader. It must never execute
  ;; an operator-surface adapter inline: Emacs, a socket, or a test sink may
  ;; block indefinitely. A bounded queue also prevents an unavailable surface
  ;; from turning a burst of autonomous completions into unbounded memory use.
  (ThreadPoolExecutor.
   1 1 0 TimeUnit/MILLISECONDS
   (ArrayBlockingQueue. 256)
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. ^Runnable runnable "pouch-unsolicited-delivery")
         (.setDaemon true))))))

(defn idle-ttl-ms []
  (long-prop-or-env "FUTON3C_KANGAROO_IDLE_TTL_MS" default-idle-ttl-ms))

(defn missing-trailer-grace-ms
  "How long a solicited, text-only assistant event may remain quiescent before
   the demux treats the absent protocol `result` as a missing trailer.

   This is deliberately longer than the observed pause between an intermediate
   prose block and its following tool call. Any later protocol event cancels the
   inference. Set FUTON3C_POUCH_MISSING_TRAILER_GRACE_MS to tune in tests or
   operations."
  []
  (long-prop-or-env "FUTON3C_POUCH_MISSING_TRAILER_GRACE_MS"
                    default-missing-trailer-grace-ms))

(defn max-warm []
  (long-prop-or-env "FUTON3C_KANGAROO_MAX_WARM" default-max-warm))

(defn max-rss-mb
  "Per-pouch RSS ceiling in MB. Long-lived warm pouches grow without bound
   (two kernel-OOM box deaths on 2026-07-04: pouch processes at 12 GB and
   16.4 GB anon RSS); pouches over this ceiling are recycled at the next
   sweep — the cold-fallback path resumes the session from its transcript."
  []
  (long-prop-or-env "FUTON3C_KANGAROO_MAX_RSS_MB" 4096))

;; =============================================================================
;; Joey gate — warm only SMALL sessions; a monster needs an explicit override
;; =============================================================================
;;
;; A pouch keeps the PROCESS warm but cannot keep Anthropic's server-side prompt
;; cache warm (5-min TTL). So warming a giant transcript is a token-cost trap: every
;; turn past the cache window re-prefills the whole history regardless of process
;; warmth. Policy: warm a "joey" (small session) by default; a "monster" (transcript
;; over the threshold) stays COLD unless overridden (allow-monster! / env).
;;
;; "Size" is the live context in tokens (session-context-tokens), not the
;; transcript's bytes: FUTON3C_KANGAROO_JOEY_MAX_BYTES is retired (2026-10-28).

(defn- session-transcript-file
  "SESSION-ID's transcript file (~/.claude/projects/.../<sid>.jsonl), or nil."
  [session-id]
  (let [sid (some-> session-id str str/trim not-empty)]
    (when sid
      (let [projects (io/file (or (System/getenv "FUTON3C_CLAUDE_PROJECTS_ROOT")
                                  (str (System/getProperty "user.home")
                                       "/.claude/projects")))]
        (when (.isDirectory projects)
          (some (fn [d]
                  (let [f (io/file d (str sid ".jsonl"))]
                    (when (.isFile f) f)))
                (.listFiles projects)))))))

(defn session-transcript-bytes
  "Best-effort byte size of SESSION-ID's transcript file
   (~/.claude/projects/.../<sid>.jsonl). nil when not found — a brand-new session
   has no transcript yet. Reported in `snapshot`; NOT the joey measure — file
   size stopped tracking context when Claude Code 2.1.300 (2026-10-15) began
   logging every API request (api-request / api-request-blob / atis-latch /
   cost-state) into the transcript: a 31 MB file held 32 KB of conversation."
  [session-id]
  (some-> (session-transcript-file session-id) .length))

;; =============================================================================
;; Joey measure: the context the model last saw, from Claude Code's own usage
;; =============================================================================

(def ^:private default-joey-max-tokens 200000)

(defn joey-max-tokens []
  (long-prop-or-env "FUTON3C_KANGAROO_JOEY_MAX_TOKENS" default-joey-max-tokens))

(defn usage-context-tokens
  "Context size implied by one Anthropic `usage` map: the prompt the model read
   (uncached + cache-read + cache-written) plus the reply it wrote, which becomes
   prompt on the next turn. nil when USAGE carries none of these."
  [usage]
  (let [ks [:input_tokens :cache_read_input_tokens
            :cache_creation_input_tokens :output_tokens]
        vs (keep #(let [v (get usage %)] (when (number? v) (long v))) ks)]
    (when (seq vs) (reduce + 0 vs))))

(defn- last-assistant-usage-in
  "Usage map of the last model-written `assistant` record in LINES (oldest
   first), ::compacted when a compact_boundary is newer than any such reply
   (the old usage no longer describes the context), or nil. Claude Code's own
   `<synthetic>` replies (\"You're out of usage credits\", interrupts) carry
   all-zero usage and say nothing about the context, so they are skipped."
  [lines]
  (some (fn [line]
          (when (or (str/includes? line "\"assistant\"")
                    (str/includes? line "\"compact_boundary\""))
            (let [rec (try (json/parse-string line true) (catch Exception _ nil))]
              (cond
                (= "compact_boundary" (:subtype rec))
                ::compacted

                (and (= "assistant" (:type rec))
                     (not= "<synthetic>" (get-in rec [:message :model])))
                (get-in rec [:message :usage])))))
        (reverse lines)))

(defn- tail-lines
  "Complete lines in the last N bytes of FILE (the first, possibly partial,
   line is dropped unless the window reaches the start of the file)."
  [^java.io.File file n]
  (with-open [raf (java.io.RandomAccessFile. file "r")]
    (let [len (.length raf)
          start (max 0 (- len n))
          buf (byte-array (- len start))]
      (.seek raf start)
      (.readFully raf buf)
      (let [lines (str/split-lines (String. buf "UTF-8"))]
        (if (zero? start) lines (rest lines))))))

(defn session-context-tokens
  "Tokens in SESSION-ID's live context, read from the usage Claude Code records
   on the newest assistant reply. Reads the transcript from the end, widening
   the window until a reply is found, so a request log after the reply does not
   hide it. nil when there is no transcript, no reply yet (a fresh session), or
   a /compact since the last reply (unknown until the next reply reports it)."
  [session-id]
  (when-let [f (session-transcript-file session-id)]
    (let [len (.length ^java.io.File f)]
      (loop [n (* 1024 1024)]
        (let [usage (last-assistant-usage-in (tail-lines f n))]
          (cond
            (= ::compacted usage) nil
            usage (usage-context-tokens usage)
            (>= n len) nil
            :else (recur (min len (* 4 n)))))))))

(defonce ^:private !monster-allowlist (atom #{}))

(defn allow-monster!
  "Operator override: warm AGENT-ID's pouch even if its session is a monster."
  [agent-id] (swap! !monster-allowlist conj (str agent-id)) true)

(defn disallow-monster! [agent-id] (swap! !monster-allowlist disj (str agent-id)) true)

(defn- env-monster-allowlist
  "Per-agent overrides that survive a JVM restart (the in-memory allowlist does
   not): comma-separated agent ids in FUTON3C_KANGAROO_MONSTER_ALLOWLIST."
  []
  (let [raw (or (System/getProperty "FUTON3C_KANGAROO_MONSTER_ALLOWLIST")
                (config/env "FUTON3C_KANGAROO_MONSTER_ALLOWLIST"))]
    (into #{}
          (comp (map str/trim) (remove str/blank?))
          (str/split (str (or raw "")) #","))))

(defn monster-allowed?
  "True when monsters may be warmed for AGENT-ID — globally (env), per-agent
   durable (env allowlist), or per-agent in-memory (allow-monster!)."
  [agent-id]
  (or (bool-prop-or-env "FUTON3C_KANGAROO_ALLOW_MONSTERS" false)
      (contains? (env-monster-allowlist) (str agent-id))
      (contains? @!monster-allowlist (str agent-id))))

(defn joey-eligible?
  "True when AGENT-ID's SESSION-ID may be warmed: an override is set, the live
   context is at or under joey-max-tokens, or it is unknown (a fresh session is a
   joey until it grows). A monster returns false, keeping the caller on the cold
   path."
  [agent-id session-id]
  (or (monster-allowed? agent-id)
      (let [tokens (session-context-tokens session-id)]
        (or (nil? tokens) (<= (long tokens) (long (joey-max-tokens)))))))

(defonce ^:private !monster-logged (atom #{}))

(defn note-monster-cold!
  "Log once per (agent, session) that a monster is being kept cold, so the decision
   is visible (loud-failure discipline). Returns the context tokens."
  [agent-id session-id]
  (let [tokens (session-context-tokens session-id)
        k [(str agent-id) (some-> session-id str)]]
    (when (and tokens (not (contains? @!monster-logged k)))
      (swap! !monster-logged conj k)
      (println (format "[kangaroo] %s session context %d tokens exceeds joey-max %d — staying COLD (no pouch). Override: (futon3c.agency.agent-pouch/allow-monster! \"%s\")"
                       (str agent-id) (long tokens) (long (joey-max-tokens)) (str agent-id)))
      (flush))
    tokens))

;; -- E-monster-to-joey: shrink a monster with Claude Code's own /compact ------
;;
;; History: until 2026-10-28 this rewrote the cold transcript with
;; scripts/compact_session.py, whose truncate layer budgeted FILE bytes. Once
;; Claude Code 2.1.300 filled the file with its request log, that cut every
;; conversation to its newest exchange on every cold turn. Now a monster is
;; compacted by Claude Code itself (a summary plus a compact_boundary record,
;; same session id), and Agency never edits a transcript.

(defn auto-compact-seat?
  "True when AGENT-ID's roster metadata carries `auto-compact? true`: a seat
   nobody watches, whose session Agency compacts with Claude Code's /compact
   once it passes joey-max-tokens. Every other seat is compacted only by its
   operator: the REPL's turn-end line says \"Compaction recommended (C-c C-z)\"
   at agent-chat-compaction-hint-ctx (200k, emacs/agent-chat.el). The flag lives
   in the seat's metadata, so it shows in GET /api/alpha/agents and survives a
   restart with the saved roster. Set it with `set-auto-compact!`."
  [agent-id]
  (let [get-agent (requiring-resolve 'futon3c.agency.registry/get-agent)
        metadata (:agent/metadata (get-agent (str agent-id)))]
    (true? (if (contains? metadata :auto-compact?)
             (get metadata :auto-compact?)
             (get metadata "auto-compact?")))))

(defn set-auto-compact!
  "Mark AGENT-ID as a seat Agency compacts by itself (ON? true) or one its
   operator compacts (false). Returns the updated metadata, or the registry's
   error."
  [agent-id on?]
  (let [get-agent (requiring-resolve 'futon3c.agency.registry/get-agent)
        update-agent! (requiring-resolve 'futon3c.agency.registry/update-agent!)
        agent (get-agent (str agent-id))]
    (if-not agent
      {:ok false :error (str "Agent not registered: " agent-id)}
      (let [metadata (-> (or (:agent/metadata agent) {})
                         (dissoc "auto-compact?")
                         (assoc :auto-compact? (boolean on?)))
            result (update-agent! (str agent-id) :agent/metadata metadata)]
        (if (false? (:ok result)) result {:ok true :metadata (:agent/metadata result)})))))

(defonce ^:private !compact-failed (atom #{}))
(defonce ^:private !turns-without-operator (atom {}))

(def ^:private current-turn-header-re
  #"(?ms)^--- CURRENT TURN ---[ \t]*\r?\n(.*?)(?:\r?\n---[ \t]*(?:\r?\n|$)|\z)")

(defn- turn-prompt-origin
  "Classify the first CURRENT TURN header as :operator or :non-operator.
   Return nil when PROMPT-STR is a provider/tool continuation with no turn
   envelope. Text after the first block is deliberately ignored, including
   quoted headers."
  [prompt-str]
  (when-let [[_ header] (re-find current-turn-header-re (str prompt-str))]
    (if (re-find #"(?m)^Origin:[ \t]*operator[ \t]*\r?$" header)
      :operator
      :non-operator)))

(defn note-turn-origin!
  "Record one semantic turn for (AGENT-ID, SESSION-ID), resetting the
   consecutive non-operator count on an operator-origin CURRENT TURN header.
   Headerless provider/tool continuations leave the count unchanged. Returns
   the resulting count. Logs once when a run first becomes unwatched (> 5)."
  [agent-id session-id prompt-str]
  (let [k [(str agent-id) (some-> session-id str)]
        origin (turn-prompt-origin prompt-str)
        counts (if origin
                 (swap! !turns-without-operator update k
                        (fn [n] (if (= :operator origin)
                                  0
                                  (inc (long (or n 0))))))
                 @!turns-without-operator)
        n (long (get counts k 0))]
    (when (= 6 n)
      (println (format "[kangaroo] %s %d turns without an operator turn — auto-compact on"
                       (str agent-id) n))
      (flush))
    n))

(defn turns-without-operator
  "Consecutive non-operator turns recorded for (AGENT-ID, SESSION-ID), or 0."
  [agent-id session-id]
  (long (get @!turns-without-operator
             [(str agent-id) (some-> session-id str)] 0)))

(defn unwatched-run?
  "True after more than five consecutive non-operator turns in this session."
  [agent-id session-id]
  (< 5 (turns-without-operator agent-id session-id)))

(declare alive? compact-pouch!)

(defn joey-eligible-or-compact?
  "Called before every turn. When the live context is over joey-max-tokens and
   the seat is marked `auto-compact?` (see auto-compact-seat?) or has run more
   than five turns without an operator turn, compact the session with Claude Code's own /compact:
   inside the agent's warm pouch when it has one (a cold /compact beside a live
   pouch would be undone by the pouch's in-memory context on its next turn),
   otherwise by calling COMPACT! (a zero-argument fn, e.g. a cold invoke of
   \"/compact\"). Success is read back from the transcript: a compact_boundary
   newer than the last reply reads as unknown context, i.e. a joey. A
   compaction that leaves the session over the limit is logged and not retried
   for that (agent, session) in this JVM, so a failing /compact costs one
   attempt, not one per turn.

   Always returns true: size no longer decides warm versus cold. Measured
   2026-10-28, a cold resume of an unedited transcript read 90-96% of its prompt
   from Anthropic's cache, the same as warm turns (84-98%); the cache is keyed
   by request content, not by process. Pouch memory is bounded separately
   (max-warm, max-rss-mb).

   The 2-arity (no COMPACT!) is for invoke fns built before 2026-10-28; it can
   still compact a warm pouch."
  ([agent-id session-id] (joey-eligible-or-compact? agent-id session-id nil))
  ([agent-id session-id compact!]
   (let [sid (some-> session-id str str/trim not-empty)
         aid (str agent-id)
         k [aid sid]]
     (when (and sid (not (joey-eligible? agent-id sid))
                (or (auto-compact-seat? aid) (unwatched-run? aid sid))
                (not (contains? @!compact-failed k)))
       (let [pouch (get @!pouches aid)
             warm? (boolean (and pouch (alive? pouch) (= sid (some-> (:session-id pouch) str))))]
         (when (or warm? (fn? compact!))
           (println (format "[kangaroo] %s session %s context %s tokens over joey-max %d — running /compact (%s)"
                            aid sid (str (session-context-tokens sid)) (long (joey-max-tokens))
                            (if warm? "in its warm pouch" "cold")))
           (flush)
           (try (if warm?
                  (compact-pouch! aid {:wait? true})
                  (compact!))
                (catch Throwable t
                  (println (str "[kangaroo] /compact threw for " sid ": " (.getMessage t)))))
           (when-not (joey-eligible? agent-id sid)
             (swap! !compact-failed conj k)
             (println (format "[kangaroo] /compact left %s session %s at %s tokens — not retrying it this JVM"
                              aid sid (str (session-context-tokens sid))))
             (flush)))))
     true)))

(defn- now-ms [] (System/currentTimeMillis))
(defn- now [] (str (Instant/now)))

(defn- prompt-str [prompt]
  (cond
    (string? prompt) prompt
    (map? prompt) (or (:prompt prompt) (:text prompt) (json/generate-string prompt))
    :else (str prompt)))

(defn- text-from-assistant [event]
  (let [content (get-in event [:message :content])]
    (cond
      (string? content) content
      (sequential? content) (apply str (keep (fn [block]
                                               (when (= "text" (:type block))
                                                 (:text block)))
                                             content))
      :else "")))

(defn- tool-names-from-assistant
  "Tool names invoked in this assistant event (empty when none)."
  [event]
  (let [content (get-in event [:message :content])]
    (when (sequential? content)
      (keep (fn [block]
              (when (= "tool_use" (:type block))
                (:name block)))
            content))))

(defn- no-text-summary
  "Legible stand-in for a turn that produced tool calls but no text. Surfaces the
   tool names so a tool-last turn is inspectable from any surface instead of an
   opaque '[…produced no text response]' (M-agency-hardening, no-text-path
   appendix). Strictly more information than the old placeholder, never less."
  [tool-names]
  (let [names (->> tool-names (remove nil?) distinct vec)]
    (if (seq names)
      (str "[no text — called: " (str/join ", " names) "]")
      "[no text or tool calls in this turn]")))

(defn- empty-error-result
  "An ex-info when result EVENT reports an error for a turn that produced no
   text and called no tools; else nil.

   `claude --resume <id>` for a conversation that does not exist emits no
   assistant events and a result with `is_error` true and
   `errors [\"No conversation found with session ID: …\"]`. Read as an ordinary
   result, that became the placeholder '[no text or tool calls in this turn]'
   and a successful turn, so the invoke layer's stale-session recovery never
   saw the error (claude-1, 2026-11-14: three empty turns, two bells and an
   operator prompt, on session f547b54c). Throwing instead lets feed-turn!'s
   caller fall back cold, where the error surfaces as `:error` and the session
   is reset. A turn that did produce text or tool calls is kept: replaying it
   cold would repeat its side effects."
  [agent-id event text tools]
  (when (and (true? (:is_error event))
             (str/blank? (str text))
             (empty? tools))
    (let [errors (seq (keep #(some-> % str not-empty) (:errors event)))
          msg (if errors
                (str/join "; " errors)
                (str "claude result is_error, subtype " (:subtype event)))]
      (ex-info (str "pouch turn failed: " msg)
               {:agent-id agent-id
                :pouch/error-result? true
                :subtype (:subtype event)
                :errors (vec errors)}))))

(defn- alive? [pouch]
  (boolean (and (:process pouch)
                (.isAlive ^Process (:process pouch)))))

(defn- fail-demux-waiters!
  "Atomically close DEMUX and fail its current owner plus every queued waiter.

   Registration uses the same DEMUX monitor. Therefore shutdown is linear:
   a waiter is either present here and failed, or observes :closed? and never
   registers. There is no third state where it is added after the sole reader
   has exited and can wait forever."
  [demux error]
  (when demux
    (locking demux
      (reset! (:closed? demux) true)
      (when-let [open? (:open? demux)]
        (reset! open? false))
      (.notifyAll ^Object demux)
      ;; The current turn is removed from :waiters at init time. It must stay
      ;; reachable here or eviction can kill the process while leaving the
      ;; invoke promise parked forever (claude-2, 2026-08-06).
      (when-let [owner-atom (:owner demux)]
        (when-let [w @owner-atom]
          (reset! owner-atom nil)
          (deliver (:promise w) {:error error})))
      (when-let [claimed (:claimed demux)]
        (when-let [w @claimed]
          (reset! claimed nil)
          (deliver (:promise w) {:error error})))
      (when-let [riders (:riders demux)]
        (doseq [w @riders] (deliver (:promise w) {:error error}))
        (reset! riders []))
      (let [^LinkedBlockingQueue q (:waiters demux)]
        (loop []
          (when-let [w (.poll q)]
            (deliver (:promise w) {:error error})
            (recur)))))))

(defn- destroy-pouch! [pouch]
  ;; Mark the demux closed and fail its waiters first. Terminate the subprocess
  ;; BEFORE closing its BufferedReader: BufferedReader.close synchronizes with
  ;; readLine and can itself block behind the sole reader thread until the
  ;; process produces output. Process death is what reliably releases readLine.
  (fail-demux-waiters!
   (:demux pouch)
   (ex-info "pouch was evicted while a turn was waiting"
            {:agent-id (:agent-id pouch)}))
  (when-let [w (:writer pouch)]
    (try (.close ^BufferedWriter w) (catch Throwable _)))
  (when-let [p (:process pouch)]
    (try
      (when (.isAlive ^Process p)
        (.destroy ^Process p)
        (when-not (.waitFor ^Process p 200 TimeUnit/MILLISECONDS)
          (.destroyForcibly ^Process p)))
      (catch Throwable _)))
  (when-let [r (:reader pouch)]
    (try (.close ^BufferedReader r) (catch Throwable _))))

(defn evict!
  "Evict AGENT-ID's pouch if present."
  [agent-id]
  (let [aid (str agent-id)]
    (when-let [pouch (get @!pouches aid)]
      (destroy-pouch! pouch)
      (swap! !pouches dissoc aid)
      true)))

(defn clear!
  "Destroy all warm pouches. Intended for tests/dev."
  []
  (doseq [pouch (vals @!pouches)]
    (destroy-pouch! pouch))
  (reset! !pouches {})
  true)

(defn evict-idle!
  "Evict pouches idle longer than TTL-MS. A pouch mid-turn (:in-flight?) is
   never idle, however old its last-used stamp — destroying it would kill the
   live turn. Returns evicted agent ids."
  ([] (evict-idle! (idle-ttl-ms)))
  ([ttl-ms]
   (let [cutoff (- (now-ms) (long ttl-ms))
         evicted (atom [])]
     (doseq [[aid pouch] @!pouches
             :when (and (not (:in-flight? pouch))
                        (< (long (:last-used-ms pouch 0)) cutoff))]
       (when (evict! aid)
         (swap! evicted conj aid)))
     @evicted)))

(defn- pouch-rss-kb
  "Resident set size of POUCH's process in kB via `ps`, or nil when
   unreadable (dead process). NB: Java reads of /proc/<pid>/status throw
   EINVAL in this JVM (verified 2026-07-04), hence the subprocess."
  [pouch]
  (try
    (when-let [p ^Process (:process pouch)]
      (when (.isAlive p)
        (let [ps (.start (ProcessBuilder. ["ps" "-o" "rss=" "-p" (str (.pid p))]))
              out (with-open [r (clojure.java.io/reader (.getInputStream ps))]
                    (slurp r))]
          (.waitFor ps 2000 TimeUnit/MILLISECONDS)
          (some-> (re-find #"\d+" out) parse-long))))
    (catch Throwable _ nil)))

(defn evict-oversized!
  "Evict pouches whose RSS exceeds the ceiling. Mid-turn pouches are never
   killed (same rule as evict-idle!) — a ballooned pouch is recycled at the
   first sweep after its turn ends. Returns [[agent-id rss-mb] ...]."
  ([] (evict-oversized! (max-rss-mb)))
  ([limit-mb]
   (let [limit-kb (* (long limit-mb) 1024)
         evicted (atom [])]
     (doseq [[aid pouch] @!pouches
             :when (not (:in-flight? pouch))]
       (when-let [rss-kb (pouch-rss-kb pouch)]
         (when (> rss-kb limit-kb)
           (println (str "[kangaroo] " aid " pouch over RSS ceiling ("
                         (quot rss-kb 1024) "MB > " limit-mb
                         "MB); recycling — next invoke resumes cold"))
           (when (evict! aid)
             (swap! evicted conj [aid (quot rss-kb 1024)])))))
     @evicted)))

(defn- enforce-cap! []
  (let [limit (max 1 (long (max-warm)))
        pouches (remove (fn [[_ p]] (:in-flight? p)) @!pouches)]
    (when (> (count pouches) limit)
      (doseq [[aid _] (->> pouches
                           (sort-by (fn [[_ p]] (:last-used-ms p 0)))
                           (take (- (count pouches) limit)))]
        (evict! aid)))))

(defn- stderr-drainer [proc sink]
  (future
    (try
      (with-open [r (BufferedReader. (InputStreamReader. (.getErrorStream ^Process proc)))]
        (loop []
          (when-let [line (.readLine r)]
            (swap! sink #(vec (take-last 20 (conj (or % []) line))))
            (recur))))
      (catch Throwable _ nil))))

(defn- spawn-pouch!
  [agent-id {:keys [claude-bin session-id model cwd permission-mode]}]
  (let [aid (str agent-id)
        args (cond-> [(or claude-bin "claude")
                      "--print"
                      "--input-format" "stream-json"
                      "--output-format" "stream-json"
                      "--verbose"
                      "--permission-mode" (or permission-mode "bypassPermissions")]
               model (into ["--model" model])
               (seq (str session-id)) (into ["--resume" (str session-id)]))
        pb (doto (ProcessBuilder. ^java.util.List (own-group/argv args))
             (.redirectInput java.lang.ProcessBuilder$Redirect/PIPE)
             (.redirectOutput java.lang.ProcessBuilder$Redirect/PIPE)
             (.redirectError java.lang.ProcessBuilder$Redirect/PIPE))
        _ (.putAll (.environment pb) (agent-context/agent-env aid session-id))
        _ (when-let [d (cwd/resolve-cwd cwd)] (.directory pb (io/file d)))
        proc (.start pb)
        stderr (atom [])
        pouch {:agent-id aid
               :process proc
               :writer (BufferedWriter. (OutputStreamWriter. (.getOutputStream proc)))
               :reader (BufferedReader. (InputStreamReader. (.getInputStream proc)))
               :lock (ReentrantLock.)
               :session-id session-id
               :claude-bin (or claude-bin "claude")
               :model model
               :cwd cwd
               :permission-mode (or permission-mode "bypassPermissions")
               :spawned-at (now)
               :spawned-at-ms (now-ms)
               :last-used-ms (now-ms)
               :turn-count 0
               :stderr stderr
               ;; Decided once, at spawn: a pouch must not switch read models
               ;; mid-life if the flag is flipped under it.
               :demux (when (demux?)
                        {:waiters (LinkedBlockingQueue.)
                         :turns (atom 0)
                         ;; Every parsed event advances this clock. A delayed
                         ;; missing-trailer check is valid only while its event
                         ;; remains the most recent event for the same turn.
                         :activity-seq (atom 0)
                         ;; Monotone observation clock for task_notification.
                         ;; A waiter records this value when registered so the
                         ;; reader can distinguish "notification already seen,
                         ;; then operator prompt" from "operator prompt queued,
                         ;; then an already-buffered autonomous notification".
                         :notification-seq (atom 0)
                         ;; Unlike a local volatile in demux-loop!, this owner
                         ;; remains reachable by destroy-pouch!/eviction.
                         :owner (atom nil)
                         ;; A waiter whose command_lifecycle `started` arrived
                         ;; while no turn was open: the next init is its turn.
                         :claimed (atom nil)
                         ;; Waiters whose command started inside a turn that
                         ;; already had an owner: Claude answers both in that
                         ;; one turn, so each gets its result.
                         :riders (atom [])
                         ;; Protocol turn state, shared with the stdin writer.
                         ;; `:in-flight?` tracks only a caller-owned turn and
                         ;; therefore misses autonomous turns with no waiter.
                         :open? (atom false)
                         :thread (atom nil)
                         :closed? (atom false)})}]
    (stderr-drainer proc stderr)
    pouch))

(defn- compatible? [pouch {:keys [session-id model cwd claude-bin permission-mode]}]
  (and (or (nil? session-id)
           (= (some-> session-id str) (some-> (:session-id pouch) str)))
       (= (some-> model str) (some-> (:model pouch) str))
       (= (some-> cwd str) (some-> (:cwd pouch) str))
       (= (some-> (or claude-bin "claude") str) (some-> (:claude-bin pouch) str))
       ;; A permission change must not be silently absorbed by a warm pouch:
       ;; claude-2's 2026-08-10 re-registration (default -> bypassPermissions)
       ;; never took effect because the old pouch kept serving.
       (= (str (or permission-mode "bypassPermissions"))
          (str (or (:permission-mode pouch) "bypassPermissions")))))

(defn- ensure-pouch! [agent-id opts]
  (let [aid (str agent-id)]
    (locking !registry-lock
      (evict-idle!)
      (evict-oversized!)
      (let [existing (get @!pouches aid)]
        (if (and existing (alive? existing) (compatible? existing opts))
          existing
          (do
            (when existing (destroy-pouch! existing))
            (let [pouch (spawn-pouch! aid opts)]
              (swap! !pouches assoc aid pouch)
              (enforce-cap!)
              pouch)))))))

(defn- user-line
  "A stream-json user event. With COMMAND-UUID, Claude Code reports this
   line's progress as `command_lifecycle` events carrying that uuid
   (queued, started, completed), which is how the demux knows which turn
   answers it."
  ([prompt] (user-line prompt nil))
  ([prompt command-uuid]
   (json/generate-string
    (cond-> {:type "user"
             :message {:role "user"
                       :content [{:type "text" :text (prompt-str prompt)}]}}
      command-uuid (assoc :uuid command-uuid)))))

(defn- control-line
  ([] (control-line nil))
  ([command-uuid]
   (json/generate-string
    (cond-> {:type "user"
             :message {:role "user" :content "/compact"}}
      command-uuid (assoc :uuid command-uuid)))))

(defn- note-total-cost!
  "Record the CLI's `total_cost_usd` from a result EVENT on AGENT-ID's pouch.
   A stream-json process reports its running total, not the turn's cost
   (a warm compact of claude-15 read $113.95 against a session at ~$95,
   2026-09-12); compact-pouch! subtracts the last total to price itself."
  [agent-id event]
  (let [c (:total_cost_usd event)
        aid (str agent-id)]
    (when (number? c)
      (swap! !pouches
             (fn [m] (cond-> m
                       (contains? m aid)
                       (assoc-in [aid :last-total-cost-usd] c)))))))

(defn- compaction-cost [before after]
  (when (and (number? before) (number? after) (>= after before))
    (- after before)))

(defn- read-turn* [pouch on-event]
  (let [text (StringBuilder.)
        tools (java.util.ArrayList.)
        sid (atom (:session-id pouch))]
    (loop []
      (let [line (.readLine ^BufferedReader (:reader pouch))]
        (when (nil? line)
          (throw (ex-info "pouch process closed stdout before result"
                          {:agent-id (:agent-id pouch)})))
        (if (str/blank? line)
          (recur)
          ;; A pouch's stdout is a JSON-event stream, but it is a
          ;; SUBPROCESS's stdout: whatever the runtime beneath it prints lands
          ;; here too. On 2026-09-07 the JVM exhausted its 4g direct-buffer
          ;; limit, and the resulting "Cannot reserve 309 bytes of direct
          ;; buffer memory" line reached this reader, where an unguarded parse
          ;; threw JsonParseException, killed the regulator tick
          ;; (:live-regulator-tick-threw) and stopped the whole
          ;; jit-all-open-v3 campaign. One stray line must cost one line, not
          ;; the campaign. An unparseable line becomes an event of unknown
          ;; :type, which the case below already answers with (recur).
          ;; Line ~833 of this file has always read its stream this way.
          (let [event (or (try (json/parse-string line true)
                               (catch Throwable _ nil))
                          {:type "pouch/unparseable-line" :raw line})]
            (when on-event
              ;; Observability hook (e.g. surfacing tool activity to the
              ;; registry); a hook failure must never kill the turn.
              (try (on-event event) (catch Throwable _)))
            (case (:type event)
              "assistant"
              (let [t (text-from-assistant event)]
                (when-not (str/blank? t)
                  (.append text t))
                (doseq [n (tool-names-from-assistant event)] (.add tools n))
                (recur))

              "result"
              (do
                (note-total-cost! (:agent-id pouch) event)
                (when-let [ex (empty-error-result (:agent-id pouch) event text tools)]
                  (throw ex))
                (when-let [event-sid (:session_id event)]
                  (reset! sid event-sid))
                {:result (let [s (str text)]
                           (if (str/blank? s)
                             ;; tool-last / no-text turn: surface what was called
                             ;; instead of an opaque placeholder.
                             (no-text-summary (vec tools))
                             s))
                 :session-id @sid
                 :pouch/warm? true
                 :pouch/agent-id (:agent-id pouch)})

              "error"
              (throw (ex-info "pouch stream emitted an error event"
                              {:agent-id (:agent-id pouch) :event event}))

              (recur))))))))

(defn- drain-pending!
  "Discard any stale buffered output on the pouch reader before a new turn.
   Under feed-turn!'s per-pouch lock the process is idle between turns, so
   anything readable here is orphaned output from a prior anomaly (an
   unconsumed `result`). Dropping it guarantees each turn reads ITS OWN
   output — otherwise a single unconsumed result shifts every later response
   one turn behind (M-agency-hardening: warm-pouch response desync, 2026-06-11).
   Returns the number of stale lines dropped (0 in the normal case)."
  [pouch]
  (let [^BufferedReader r (:reader pouch)]
    (loop [n 0]
      (if (.ready r)
        (if (nil? (.readLine r))
          n
          (recur (inc n)))
        n))))

(defn- compact-status-event? [event]
  (and (= "system" (:type event))
       (= "status" (:subtype event))
       (contains? event :compact_result)))

(defn- compaction-event?
  "Does EVENT belong to a `/compact` reply? The CLI announces a compaction with
   system/status \"compacting\", reports it with a status carrying
   :compact_result, and records a system/compact_boundary. No other turn
   emits these."
  [event]
  (and (= "system" (:type event))
       (or (compact-status-event? event)
           (= "compact_boundary" (:subtype event))
           (and (= "status" (:subtype event))
                (= "compacting" (:status event))))))

(defn- read-compact*
  "Read the reply to a `/compact` control line.

   Measured against the claude CLI (2026-09-01, /tmp/compact-probe/probe.py):
   system/status (compaction started) -> ... -> system/status with
   :compact_result -> system/init -> system/compact_boundary -> result with
   num_turns 0. So the compaction's own `result` always FOLLOWS a status that
   carries :compact_result.

   A `result` seen before any such status therefore belongs to a turn that was
   already in flight when the control was written — an agent-initiated turn
   (task notification) that drain-pending! could not tell from stale output
   (claude-1, 2026-09-01 18:24: the drain dropped 142 lines of a report, and
   read-turn* returned that turn's result as the compaction's, so Emacs showed
   a bare `[compact] error` while the CLI compacted for two more minutes and
   the next user turn was fed into the compaction). Consume it, count it, and
   keep reading; the count is reported so the caller can say so."
  [pouch on-event]
  (let [sid (atom (:session-id pouch))
        status (atom nil)
        orphans (atom 0)]
    (loop []
      (let [line (.readLine ^BufferedReader (:reader pouch))]
        (when (nil? line)
          (throw (ex-info "pouch process closed stdout before compact result"
                          {:agent-id (:agent-id pouch)})))
        (if (str/blank? line)
          (recur)
          ;; A pouch's stdout is a JSON-event stream, but it is a
          ;; SUBPROCESS's stdout: whatever the runtime beneath it prints lands
          ;; here too. On 2026-09-07 the JVM exhausted its 4g direct-buffer
          ;; limit, and the resulting "Cannot reserve 309 bytes of direct
          ;; buffer memory" line reached this reader, where an unguarded parse
          ;; threw JsonParseException, killed the regulator tick
          ;; (:live-regulator-tick-threw) and stopped the whole
          ;; jit-all-open-v3 campaign. One stray line must cost one line, not
          ;; the campaign. An unparseable line becomes an event of unknown
          ;; :type, which the case below already answers with (recur).
          ;; Line ~833 of this file has always read its stream this way.
          (let [event (or (try (json/parse-string line true)
                               (catch Throwable _ nil))
                          {:type "pouch/unparseable-line" :raw line})]
            (when on-event
              (try (on-event event) (catch Throwable _)))
            (when (compact-status-event? event)
              (reset! status event))
            (case (:type event)
              "result"
              (do
                (note-total-cost! (:agent-id pouch) event)
                (when-let [event-sid (:session_id event)]
                  (reset! sid event-sid))
                (if @status
                  {:result ""
                   :session-id @sid
                   :pouch/warm? true
                   :pouch/agent-id (:agent-id pouch)
                   :compact/status @status
                   :compact/orphaned-turns @orphans}
                  (do
                    (swap! orphans inc)
                    (println (str "[pouch] " (:agent-id pouch)
                                  " consumed the result of an unsolicited turn"
                                  " while awaiting /compact (" @orphans ")"))
                    (flush)
                    (recur))))

              "error"
              (throw (ex-info "pouch stream emitted an error event"
                              {:agent-id (:agent-id pouch) :event event}))

              (recur))))))))

(defn- read-turn-with-timeout
  "Read one turn, optionally bounded. TIMEOUT-MS nil or non-positive reads
   until the result event arrives. READ-FN (default read-turn*) is the
   reader; compact-pouch! passes read-compact*.

   Unlike the codex adapter this keeps a default bound (see
   default-timeout-ms). The pouch is a persistent stdio protocol: abandoning a
   read leaves an unconsumed `result` that shifts every later turn one behind
   (the desync drain-pending! exists to repair), so removing the bound here
   needs a pouch-level cancel first. Tracked in README-agency-cap.md."
  [pouch timeout-ms on-event & [read-fn]]
  (let [f (future ((or read-fn read-turn*) pouch on-event))
        bound (when (and timeout-ms (pos? (long timeout-ms))) (long timeout-ms))]
    (if-not bound
      @f
      (let [v (deref f bound ::timeout)]
        (if (= v ::timeout)
          (do
            (future-cancel f)
            (throw (TimeoutException. (str "pouch feed timed out after " bound "ms"))))
          v)))))

;; ---------------------------------------------------------------------------
;; Demultiplexing reader (D6 — the single-READER dual of D3's single-writer).
;;
;; The pouch has a second turn source: the agent itself. A background task
;; completing re-invokes it, producing a full turn and its own `result` that no
;; feed-turn! is waiting on (measured 2026-08-03 on claude-11: 23 self-initiated
;; turns against 11 fed). read-turn* returns on the FIRST result it sees, so each
;; unsolicited one shifts every later REPL reply a turn behind.
;;
;; drain-pending! cannot fix this, and not only because "the process is idle
;; between turns" is false. Peeking at a stream you are not continuously
;; consuming cannot distinguish an orphaned COMPLETE turn from an in-flight
;; turn's PARTIAL output — and draining the latter both destroys the agent's
;; work and leaves the next read starting mid-turn. The repair has to be a
;; reader that never stops reading.
;;
;; Correlation (measured against a live pouch, 2026-08-03 — not assumed):
;;
;;    6.6  result  success             <- the fed turn ends
;;   12.9  system  task_notification   <- background task completed
;;   13.0  system  init                <- a NEW turn starts, solicited by nobody
;;   19.3  result  success
;;
;; Every turn opens with `system`/`init`, so turn boundaries are explicit; and an
;; agent-initiated turn is ANNOUNCED by a `system`/`task_notification` emitted
;; between turns. Ownership is therefore decided by the protocol, not by timing:
;; a turn whose init follows a pending task_notification belongs to no waiter.
;;
;; An earlier draft correlated by counting turns seen before the write. It was
;; wrong — the count reflects what the reader has PROCESSED, not what the process
;; has EMITTED, so a turn already sitting in the pipe was invisible and got handed
;; to the next caller: the very bug being fixed. The tests caught it.
;;
;; Assumption worth stating: one pending task_notification is taken to explain one
;; autonomous turn (the flag is reset, not decremented). If a burst of
;; notifications ever produced several distinct turns, the later ones could still
;; be mis-attributed. `system`/`task_started` is NOT a trigger — it occurs inside
;; a turn, when the agent launches the job.
;; ---------------------------------------------------------------------------

(defn- report-unsolicited! [agent-id turn]
  (if-let [f @!unsolicited-sink]
    (try
      (.execute unsolicited-delivery-executor
                ^Runnable
                (fn []
                  (try
                    (f agent-id turn)
                    (catch Throwable t
                      (println (str "[pouch] " agent-id
                                    " unsolicited delivery failed: "
                                    (.getMessage t)))
                      (flush)))))
      (catch RejectedExecutionException _
        (println (str "[pouch] " agent-id
                      " unsolicited delivery queue full — delivery rejected"))
        (flush)))
    (do (println (str "[pouch] " agent-id " unsolicited turn (agent-initiated, no"
                      " waiter): " (subs (str (:result turn))
                                         0 (min 160 (count (str (:result turn)))))))
        (flush))))

(defn- demux-loop!
  "Own the pouch's stdout for the process's whole life: segment it into turns
   and route each to its waiter, or to the unsolicited sink."
  [pouch]
  (let [{:keys [waiters turns notification-seq activity-seq] :as demux}
        (:demux pouch)
        ^BufferedReader r (:reader pouch)
        ^LinkedBlockingQueue q waiters
        aid (:agent-id pouch)
        owner (or (:owner demux) (atom nil))
        claimed (or (:claimed demux) (atom nil))
        riders (or (:riders demux) (atom []))
        ;; Set by the first command_lifecycle event this process emits. From
        ;; then on ownership is read from the events, never inferred.
        lifecycle? (volatile! false)
        text (volatile! (StringBuilder.))
        tools (volatile! (java.util.ArrayList.))
        sid (volatile! (:session-id pouch))
        turn-id (volatile! nil)
        open? (:open? demux)
        agent-initiated? (volatile! false)]
    (letfn [(start-turn! []
              (swap! turns inc)
              ;; Bind at turn START, not at result, so a waiter's on-event
              ;; streams live and only ever sees its own turn's events.
              ;; A pending notification is not enough by itself: if the head
              ;; waiter's line was written AFTER that notification was
              ;; observed, its user input supersedes the notification and owns
              ;; this init. If the notification was observed AFTER the write,
              ;; the init may already have been buffered before the write, so
              ;; preserve it as autonomous (the original one-behind defect).
              ;; The candidate's count is taken when its line is WRITTEN, not
              ;; when it registers: a waiter that queued behind an open turn
              ;; sees every notification that turn absorbed, and comparing
              ;; against its registration count filed its own reply as
              ;; autonomous (claude-16, 2026-11-25: registered at count 5,
              ;; written at 20, waited 38 min). A waiter whose line is not yet
              ;; written (nil) owns no turn at all: nothing it sent opened it.
              (if-let [w @claimed]
                (do (reset! claimed nil)
                    (reset! owner w))
              ;; With lifecycle events, an init that no `started` preceded
              ;; is the agent's own turn: no notification arithmetic.
              (if @lifecycle?
                (reset! owner nil)
              (let [candidate (.peek q)
                    written-seq (some-> candidate :written-seq deref)
                    autonomous? (or (and candidate (nil? written-seq))
                                    (and @agent-initiated?
                                         (or (nil? candidate)
                                             (< (long written-seq)
                                                (long @notification-seq)))))]
                (reset! owner (when-not autonomous? (.poll q))))))
              (vreset! turn-id
                       (if-let [w @owner]
                         (or (:turn-id w)
                             (str "pouch-turn-" (java.util.UUID/randomUUID)))
                         (str "pouch-autonomous-" (java.util.UUID/randomUUID))))
              (vreset! agent-initiated? false)
              (vreset! text (StringBuilder.))
              (vreset! tools (java.util.ArrayList.))
              (reset! open? true))
            (ensure-open! [] (when-not @open? (start-turn!)))
            (claim-compaction! [event]
              ;; A task_notification seen after the compact waiter registered
              ;; makes start-turn! file the compaction as agent-initiated, and
              ;; every later notification keeps the waiter losing turns
              ;; (claude-6, 2026-11-08: compacted at 05:02:08, logged as an
              ;; unsolicited turn, waiter held the turn queue for its 60 min
              ;; timeout). Notification counting cannot tell the turns apart;
              ;; the events can: only a compaction emits compaction events.
              (when (and (nil? @owner)
                         (compaction-event? event)
                         (:compact? (.peek q))
                         (some-> (.peek q) :written-seq deref))
                (when-let [w (.poll q)]
                  (reset! owner w)
                  (vreset! turn-id (:turn-id w)))))
            (take-waiter! [command-uuid]
              (let [w (some #(when (= command-uuid (:command-uuid %)) %) (seq q))]
                (when (and w (.remove q w)) w)))
            (on-lifecycle! [event]
              (vreset! lifecycle? true)
              (let [u (:command_uuid event)]
                (case (str (:state event))
                  "started"
                  (when-let [w (take-waiter! u)]
                    (cond
                      (not @open?) (reset! claimed w)
                      (nil? @owner) (do (reset! owner w)
                                        (vreset! turn-id (:turn-id w)))
                      :else (swap! riders conj w)))
                  ;; A command Claude finished whose waiter never got a turn
                  ;; would otherwise wait forever: fail it now, by name.
                  "completed"
                  (when-let [w (take-waiter! u)]
                    (println (str "[pouch] " aid " command " u
                                  " completed without a turn of its own"))
                    (flush)
                    (deliver (:promise w)
                             {:error (ex-info "pouch command completed without the demux seeing it start"
                                              {:agent-id aid :command-uuid u
                                               :turn-id (:turn-id w)})}))
                  nil)))
            (finish-turn! [event trailer-inferred?]
              (when-let [s (:session_id event)] (vreset! sid s))
              (let [body (str @text)
                    turn (cond->
                           {:result (if (str/blank? body)
                                      (no-text-summary (vec @tools))
                                      body)
                            :session-id @sid
                            :turn-id @turn-id
                            :pouch/warm? true
                            :pouch/agent-id aid}
                           trailer-inferred?
                           (assoc :pouch/trailer-inferred? true))]
                (if-let [w @owner]
                  (deliver (:promise w)
                           (if-let [ex (empty-error-result aid event body @tools)]
                             {:error ex}
                             {:ok turn}))
                  (report-unsolicited! aid turn))
                (doseq [w @riders]
                  (deliver (:promise w) {:ok (assoc turn :turn-id (:turn-id w))}))
                (reset! riders []))
              (reset! owner nil)
              (reset! open? false)
              ;; A feed-line writer may be holding its already-registered
              ;; waiter until this protocol turn closes. Wake it without doing
              ;; any stdin work on the sole stdout reader thread.
              (.notifyAll ^Object demux))
            (emit! [event]
              (when-let [w @owner]
                (when-let [f (:on-event w)]
                  (try (f (assoc event :turn-id @turn-id))
                       (catch Throwable _ nil)))))
            (schedule-missing-trailer! [event event-seq]
              ;; Claude's stream-json process has twice emitted a genuine final
              ;; assistant message but no terminal `result`, leaving the waiter
              ;; and HTTP stream open forever. A text-only event is only a
              ;; candidate: an intermediate paragraph followed by thinking or
              ;; a tool is cancelled by the next event's activity sequence.
              (let [candidate-owner @owner
                    candidate-turn @turn-id]
                (future
                  (Thread/sleep (missing-trailer-grace-ms))
                  (locking demux
                    (when (and @open?
                               (identical? candidate-owner @owner)
                               (= candidate-turn @turn-id)
                               (= event-seq @activity-seq))
                      (println (str "[pouch] " aid " inferred missing result trailer for "
                                    candidate-turn " after "
                                    (missing-trailer-grace-ms) "ms quiescence"))
                      (flush)
                      (emit! {:type "result"
                              :subtype "missing_trailer_inferred"
                              :session_id @sid})
                      (finish-turn! event true)
                      ;; A solicited caller sees :pouch/trailer-inferred? and
                      ;; recycles the pouch in run-pouch-turn!. An autonomous
                      ;; turn has no caller to do that cleanup. Kill it here so
                      ;; a late real trailer cannot become the next turn, and
                      ;; fail any waiter parked behind this open autonomous
                      ;; turn; the invoke layer will retry that waiter cold.
                      (when-not candidate-owner
                        (evict! aid)))))))]
      (try
        (loop []
          (if-let [line (.readLine r)]
            (do
              (when-not (str/blank? line)
                (when-let [event (try (json/parse-string line true)
                                      (catch Throwable _ nil))]
                  (job-tree/observe-event!
                   {:agent-id aid
                    :turn-id @turn-id
                    :root-pid (.pid ^Process (:process pouch))
                    :event event})
                  ;; `rate_limit_event` is status metadata, not evidence that
                  ;; the assistant continued after a text-only final message.
                  ;; Both Claude Code 2.1.322 and 2.1.323 normally put it
                  ;; between final assistant text and the terminal `result`.
                  ;; Advancing the quiescence clock here cancelled the only
                  ;; missing-trailer check, so an omitted result wedged the
                  ;; pouch forever (claude-9/13, 2026-11-13).
                  (let [event-seq (if (= "rate_limit_event" (:type event))
                                    @activity-seq
                                    (swap! activity-seq inc))]
                    (case (:type event)
                    "system"
                    (condp = (str (:subtype event))
                      ;; A fresh --print process can emit init before it has
                      ;; read any user event. That is process metadata, not an
                      ;; autonomous turn: opening a turn here makes the first
                      ;; real waiter wait for a result Claude cannot produce
                      ;; until that waiter's stdin is written. Once a waiter,
                      ;; task notification, or open turn exists, init belongs
                      ;; to that turn. A duplicate init stays with the existing
                      ;; owner rather than polling q again.
                      "init" (cond
                               @open? (emit! event)
                               (or @claimed (.peek q) @agent-initiated?)
                               (do (ensure-open!) (emit! event))
                               :else
                               (when-let [session-id (:session_id event)]
                                 (vreset! sid session-id)))
                      ;; Announced between turns: the next turn to open is the
                      ;; agent answering its own background work unless a user
                      ;; prompt is subsequently registered before that init.
                      "task_notification" (do (swap! notification-seq inc)
                                              (vreset! agent-initiated? true))
                      ;; Between turns, a system event only opens a turn if it
                      ;; is a compaction. Claude Code 2.1.325 sends
                      ;; task_updated, task_started, task_progress and
                      ;; background_tasks_changed after a turn's `result`
                      ;; whenever a background task outlives that turn. Each
                      ;; one used to open an ownerless "autonomous" turn that
                      ;; no `result` would ever close, and the next prompt
                      ;; waited in await-demux-idle! with no limit (claude-13,
                      ;; claude-1, claude-3 on 2026-11-16: the "queued claude").
                      ;; A real autonomous turn is announced by
                      ;; task_notification and opened by its init.
                      (cond
                        @open? (do (claim-compaction! event) (emit! event))
                        (compaction-event? event)
                        (do (ensure-open!) (claim-compaction! event) (emit! event))
                        :else nil))

                    "assistant"
                    (do (ensure-open!)
                        (emit! event)
                        (let [t (text-from-assistant event)]
                          (when-not (str/blank? t)
                            (.append ^StringBuilder @text t)
                            (when (empty? (tool-names-from-assistant event))
                              (schedule-missing-trailer! event event-seq))))
                        (doseq [n (tool-names-from-assistant event)]
                          (.add ^java.util.ArrayList @tools n)))

                    "command_lifecycle"
                    (locking demux
                      (on-lifecycle! event)
                      (when @open? (emit! event)))

                    "result"
                    (locking demux
                      (note-total-cost! aid event)
                      (ensure-open!)
                      (emit! event)
                      (finish-turn! event false))

                      ;; rate_limit_event, user tool_results and other
                      ;; metadata belong to an open turn; on their own they
                      ;; are not evidence that a turn began.
                      (when @open? (emit! event))))))
              (recur))
            ;; stdout closed: fail every outstanding waiter rather than
            ;; leaving them to time out one by one.
            (do (reset! open? false)
                (fail-demux-waiters!
                 (:demux pouch)
                 (ex-info "pouch process closed stdout" {:agent-id aid})))))
        (catch Throwable t
          (fail-demux-waiters! (:demux pouch) t))))))

(defn- ensure-demux! [pouch]
  (let [{:keys [thread]} (:demux pouch)]
    (when (nil? @thread)
      (let [t (doto (Thread. ^Runnable #(demux-loop! pouch)
                             (str "pouch-demux-" (:agent-id pouch)))
                (.setDaemon true))]
        (when (compare-and-set! thread nil t)
          (.start t))))))

(defn- await-demux-idle!
  "Wait until DEMUX has no open protocol turn before writing stdin.

   The waiter is registered before this call. `Object.wait` releases DEMUX's
   monitor, so the sole reader can finish the autonomous turn and notify us.
   Shutdown also clears `:open?`, marks `:closed?`, and notifies; a dead process
   therefore cannot strand the writer."
  [demux timeout-ms]
  (let [deadline (when (and timeout-ms (pos? (long timeout-ms)))
                   (+ (System/currentTimeMillis) (long timeout-ms)))]
    (locking demux
      (loop []
        (cond
          @(:closed? demux)
          (throw (ex-info "pouch stdout closed while a turn awaited stdin"
                          {}))

          (not @(:open? demux))
          true

          (and deadline (<= deadline (System/currentTimeMillis)))
          (throw (TimeoutException.
                  (str "pouch feed timed out after " timeout-ms
                       "ms waiting for the open turn to finish")))

          :else
          (do (.wait ^Object demux
                     (long (if deadline
                             (max 1 (- deadline (System/currentTimeMillis)))
                             0)))
              (recur)))))))

(defn- feed-line-demux!
  "ON path: enqueue a waiter, write LINE, and await THIS turn's result.
   COMPACT? marks the waiter of a `/compact` control: the demux hands it the
   turn that carries compaction events even when that turn opened as
   agent-initiated."
  [pouch line timeout-ms on-event turn-id & {:keys [compact?]}]
  (let [{:keys [waiters closed?] :as demux} (:demux pouch)
        ^LinkedBlockingQueue q waiters
        command-uuid (str (java.util.UUID/randomUUID))
        line (if (fn? line) (line command-uuid) line)]
    (ensure-demux! pouch)
    (let [w {:promise (promise)
             :command-uuid command-uuid
             :on-event on-event
             :turn-id turn-id
             :compact? (boolean compact?)
             :notification-seq @(:notification-seq demux)
             ;; Set just before the write below; see start-turn!. A separate
             ;; key, so demux threads still running pre-reload code keep
             ;; reading :notification-seq as the number they expect.
             :written-seq (atom nil)}]
      ;; Pair with fail-demux-waiters!: close-and-drain and check-and-register
      ;; share one monitor, so a waiter can never appear after shutdown drained
      ;; the queue and the sole reader exited.
      (locking demux
        (when @closed?
          (throw (ex-info "pouch stdout already closed"
                          {:agent-id (:agent-id pouch)})))
        (.add q w))
      (try
        ;; Autonomous turns have no waiter and never set the pouch registry's
        ;; :in-flight? flag. The protocol state is authoritative: do not let
        ;; Claude consume this user event as a queued_command attachment to the
        ;; open turn. Waiting here does not block the demux reader (`wait`
        ;; releases the monitor), and the waiter remains visible to ownership.
        ;; Say so in the activity line: otherwise it keeps the previous step's
        ;; text ("recording its clock in futon1b"), and on 2026-11-16 that
        ;; sent the diagnosis of claude-13's stuck turn to futon1b.
        (when @(:open? demux)
          (try
            ((requiring-resolve 'futon3c.agency.registry/update-invoke-activity!)
             (:agent-id pouch)
             "waiting for an earlier autonomous turn in this pouch to finish")
            (catch Throwable _ nil)))
        (await-demux-idle! demux timeout-ms)
        (reset! (:written-seq w) @(:notification-seq demux))
        (.write ^BufferedWriter (:writer pouch) (str line "\n"))
        (.flush ^BufferedWriter (:writer pouch))
        (catch Throwable t
          (.remove q w)
          (throw t)))
      (let [v (if (and timeout-ms (pos? (long timeout-ms)))
                (deref (:promise w) (long timeout-ms) ::timeout)
                @(:promise w))]
        (cond
          (= ::timeout v)
          (do (.remove q w)
              (throw (TimeoutException.
                      (str "pouch feed timed out after " timeout-ms "ms"))))
          (:error v) (throw (:error v))
          :else (:ok v))))))

(defn- feed-turn-demux! [pouch prompt timeout-ms on-event turn-id]
  (feed-line-demux! pouch #(user-line prompt %) timeout-ms on-event turn-id))

(defn- run-pouch-turn!
  "Run F with the pouch's exclusive turn ownership and bookkeeping.
   WAIT? false returns ::busy rather than waiting for an active turn."
  [agent-id pouch wait? f]
  (let [aid (str agent-id)
        ^ReentrantLock lock (:lock pouch)
        acquired? (if wait? (do (.lock lock) true) (.tryLock lock))]
    (if-not acquired?
      ::busy
      (try
        (when-not (alive? pouch)
          (throw (ex-info "pouch process is not alive" {:agent-id aid})))
        (swap! !pouches
               (fn [m] (cond-> m
                         (contains? m aid)
                         (update aid assoc :in-flight? true :last-used-ms (now-ms)))))
        (when-not (:demux pouch)
          (let [drained (drain-pending! pouch)]
            (when (pos? drained)
              (println (str "[pouch] " aid " drained " drained
                            " stale line(s) before turn — resynced response alignment"))
              (flush))))
        (let [result (f)]
          (swap! !pouches update aid
                 #(when %
                    (assoc %
                           :session-id (:session-id result)
                           :last-used-ms (now-ms)
                           :turn-count (inc (long (:turn-count % 0))))))
          (when (:pouch/trailer-inferred? result)
            (evict! aid))
          result)
        (catch Throwable t
          (evict! aid)
          (throw t))
        (finally
          (swap! !pouches
                 (fn [m] (cond-> m
                           (contains? m aid)
                           (update aid dissoc :in-flight?))))
          (.unlock lock))))))

(defn feed-turn!
  "Feed PROMPT to AGENT-ID's warm pouch and read until the result event.

   Options:
   :claude-bin, :session-id, :model, :cwd, :permission-mode, :timeout-ms,
   :on-event (fn [parsed-event] — called for every stream event; exceptions
   are swallowed so observability can't kill the turn).
   Throws on spawn/feed/read failure so callers can cold-fallback."
  [agent-id prompt {:keys [timeout-ms on-event turn-id] :as opts}]
  (let [pouch (ensure-pouch! agent-id opts)
        timeout (or timeout-ms default-timeout-ms)]
    (run-pouch-turn!
     agent-id pouch true
     (fn []
        (when-not (:demux pouch)
          (.write ^BufferedWriter (:writer pouch) (str (user-line prompt) "\n"))
          (.flush ^BufferedWriter (:writer pouch)))
        (if (:demux pouch)
          (feed-turn-demux! pouch prompt timeout on-event
                            (or turn-id turn-queue/*turn-id*))
          (read-turn-with-timeout pouch timeout on-event))))))

(defn compact-pouch!
  "Send the raw /compact control to an already-warm AGENT-ID pouch.
   By default, refuse an active/contended pouch immediately. `:wait? true` is
   for callers already serialized by the agent turn queue: it waits for the
   pouch lock and rechecks liveness under that ownership."
  [agent-id {:keys [timeout-ms wait?] :as _opts}]
  (let [aid (str agent-id)
        pouch (get @!pouches aid)]
    (cond
      (or (nil? pouch) (not (alive? pouch)))
      {:ok false :error "no warm pouch"}

      (and (:in-flight? pouch) (not wait?))
      {:ok false :error "turn in flight"}

      :else
      (let [status (atom nil)
            result-event (atom nil)
            before-cost (atom nil)
            on-event (fn [event]
                       (when (and (= "system" (:type event))
                                  (= "status" (:subtype event))
                                  (contains? event :compact_result))
                         (reset! status event))
                       (when (= "result" (:type event))
                         (reset! result-event event)))
            timeout (or timeout-ms default-timeout-ms)]
        (try
          (let [result
                (run-pouch-turn!
                 aid pouch (boolean wait?)
                 (fn []
                   ;; Read under the pouch lock, before /compact is written.
                   (reset! before-cost (:last-total-cost-usd (get @!pouches aid)))
                   (if (:demux pouch)
                     (feed-line-demux! pouch control-line timeout on-event
                                       (str "pouch-compact-" (java.util.UUID/randomUUID))
                                       :compact? true)
                     (do
                       (.write ^BufferedWriter (:writer pouch)
                               (str (control-line) "\n"))
                       (.flush ^BufferedWriter (:writer pouch))
                       (read-turn-with-timeout pouch timeout on-event
                                               read-compact*)))))]
            (if (= ::busy result)
              {:ok false :error "turn in flight"}
              (let [compact-result (:compact_result @status)
                    compact-error (:compact_error @status)
                    orphans (long (or (:compact/orphaned-turns result) 0))]
                (cond-> {:ok (= "success" compact-result)
                         :compact-result compact-result
                         :compact-error compact-error
                         :orphaned-turns orphans
                         :session-id (:session-id result)
                         :usage (:usage @result-event)
                         ;; The CLI reports the process's running total; price the
                         ;; compaction as the increase over the last turn's total.
                         :total-cost-usd (compaction-cost @before-cost
                                                          (:total_cost_usd @result-event))
                         :pouch-total-cost-usd (:total_cost_usd @result-event)}
                  ;; Never answer `ok false` without saying why: Emacs renders
                  ;; a reasonless payload as a bare "[compact] error".
                  (nil? compact-result)
                  (assoc :error "no compact status arrived before the result")))))
          (catch Throwable t
            {:ok false :error (.getMessage t)}))))))

(defn snapshot []
  (into {}
        (map (fn [[aid pouch]]
               [aid {:agent-id aid
                     :alive? (alive? pouch)
                     :in-flight? (boolean (:in-flight? pouch))
                     :session-id (:session-id pouch)
                     :spawned-at (:spawned-at pouch)
                     :last-used-ms (:last-used-ms pouch)
                     :turn-count (:turn-count pouch)
                     :pid (try (.pid ^Process (:process pouch))
                               (catch Throwable _ nil))
                     :session-bytes (session-transcript-bytes (:session-id pouch))
                     :joey? (joey-eligible? aid (:session-id pouch))
                     :stderr @(:stderr pouch)}]))
        @!pouches))
