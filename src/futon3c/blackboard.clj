(ns futon3c.blackboard
  "Blackboard — project structured state to Emacs via emacsclient.

   The blackboard gives peripherals a voice: while the agent works inside
   a constrained envelope, the blackboard projects live state onto the
   user's Emacs, making the agent's progress visible without breaking
   the peripheral boundary.

   Two layers:
   1. blackboard! — the primitive. Writes content to a named Emacs buffer
      via emacsclient --eval. Fire-and-forget; failures are logged, not thrown.
   2. render-blackboard — multimethod dispatched on peripheral-id. Each
      peripheral provides an adaptor that maps its internal state to a
      display string. Returns nil to skip projection.

   Blackboard entries can also be recorded as evidence (tagged :blackboard)
   for the evidence landscape — a bit like Clerk notebooks containing
   the results of evaluation.

   Design: emacsclient is the transport. No protocol to design, no
   endpoint to build. Emacs IS the sliding blackboard."
  (:require [clojure.string :as str]
            [cheshire.core :as json]
            [futon3c.evidence.boundary :as boundary]
            [futon3c.emacsclient-policy :as emacs-policy]
            [futon3c.dev.config :as config])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat UUID]
           [java.util.concurrent TimeUnit]))

(declare emit-blackboard-evidence!)

;; =============================================================================
;; Enable/disable — serving JVMs opt in; tests and CLI JVMs default denied
;; =============================================================================

(defn- environment-opted-in? []
  (contains? #{"1" "true" "yes"}
             (some-> (System/getenv "FUTON3C_BLACKBOARD_PROJECT")
                     str/lower-case)))

(def ^:dynamic *enabled*
  "When false, project! is a no-op. Defaults to the serving-JVM-only
   FUTON3C_BLACKBOARD_PROJECT opt-in. Tests may bind true around a projection
   assertion; ordinary test and CLI JVMs cannot reach the operator's Emacs."
  (environment-opted-in?))

(defn- detect-emacs-socket
  "Auto-detect Emacs server socket from the process tree.
   Finds emacsclient processes with -s <socket>, sorted by PID (oldest first).
   If in a tmux session, prefers sockets from emacsclient siblings in the
   same session. Returns the first socket found, or nil."
  []
  (try
    (let [;; Find all emacsclient processes with -s arg, sorted by PID
          proc (-> (ProcessBuilder. ["pgrep" "-a" "emacsclient"])
                   (.redirectErrorStream true)
                   .start)
          output (slurp (.getInputStream proc))
          parsed (->> (str/split-lines output)
                      (keep (fn [line]
                              (when-let [[_ pid] (re-find #"^(\d+)\s" line)]
                                (when-let [[_ socket] (re-find #"-s\s+(\S+)" line)]
                                  {:pid (parse-long pid) :socket socket}))))
                      (sort-by :pid))
          ;; Try to narrow to our tmux session
          session-pids (try
                         (let [p (-> (ProcessBuilder.
                                       ["tmux" "list-panes" "-s" "-F" "#{pane_pid}"])
                                     (.redirectErrorStream true)
                                     .start)
                               out (str/trim (slurp (.getInputStream p)))]
                           (when (zero? (.waitFor p))
                             (set (map parse-long (str/split-lines out)))))
                         (catch Exception _ nil))
          ;; Filter to emacsclient whose PPID is a session pane
          in-session (when session-pids
                       (->> parsed
                            (filter (fn [{:keys [pid]}]
                                      (try
                                        (let [ppid (-> (str "/proc/" pid "/status")
                                                       slurp
                                                       (->> (re-find #"PPid:\s+(\d+)"))
                                                       second
                                                       parse-long)]
                                          (contains? session-pids ppid))
                                        (catch Exception _ false))))))]
      ;; Prefer session-scoped, fall back to all
      (-> (if (seq in-session) in-session parsed)
          first
          :socket))
    (catch Exception _ nil)))

(def !emacs-socket
  "Emacs server socket name. Auto-detected from process tree at load time,
   or set at runtime: (reset! bb/!emacs-socket \"workspace1\").
   Falls back to FUTON3C_EMACS_SOCKET or EMACS_SOCKET_NAME env vars."
  (atom (or (System/getenv "FUTON3C_EMACS_SOCKET")
            (System/getenv "EMACS_SOCKET_NAME")
            (when (emacs-policy/enabled?) (detect-emacs-socket)))))

(defn- env-bool
  "Parse a conservative boolean env var.
   Only explicit false-like values disable the feature."
  [s]
  (not (#{"0" "false" "no" "off"}
        (some-> s str/trim str/lower-case))))

(def !display-agents-window
  "Whether *agents* updates should force-display the side window.
   When false, the buffer is still updated but projected with :no-display.
   Can be toggled at runtime with `set-agents-window-display!`."
  (atom (env-bool (System/getenv "FUTON3C_DISPLAY_AGENTS_WINDOW"))))

(def !external-hud-enabled
  "When true, blackboard buffers update normally but do not auto-display in
   the main Emacs layout. Intended for a dedicated TTY HUD frame."
  (atom (boolean
         (when-let [raw (System/getenv "FUTON3C_EXTERNAL_HUD")]
           (env-bool raw)))))

(defn agents-window-display-enabled?
  "Return true when *agents* should be force-displayed."
  []
  @!display-agents-window)

(defn set-agents-window-display!
  "Enable or disable force-display of the *agents* side window.
   Returns the new boolean state."
  [enabled?]
  (reset! !display-agents-window (boolean enabled?)))

(defn external-hud-enabled?
  "Return true when blackboard HUD buffers should avoid forced GUI popups."
  []
  @!external-hud-enabled)

(defn set-external-hud-enabled!
  "Enable or disable external HUD mode.
   Returns the new boolean state."
  [enabled?]
  (reset! !external-hud-enabled (boolean enabled?)))

;; =============================================================================
;; Emacsclient primitive
;; =============================================================================

(defn- escape-elisp-string
  "Escape a string for embedding in an elisp double-quoted string."
  [s]
  (-> s
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\n" "\\n")))

(defn- emacsclient-bin
  []
  (or (some-> (System/getenv "EMACSCLIENT_BIN") str/trim not-empty)
      "emacsclient"))

(defn- build-emacsclient-cmd
  [elisp socket-override extra-args]
  (let [socket (or socket-override
                   @!emacs-socket
                   (System/getenv "FUTON3C_EMACS_SOCKET")
                   (System/getenv "EMACS_SOCKET_NAME"))
        emacs-bin (emacsclient-bin)
        base (if socket [emacs-bin "-s" socket] [emacs-bin])]
    (-> (into [] base)
        (into (or extra-args []))
        (into ["--eval" elisp]))))

(defn- emacsclient-target-key
  [socket-override]
  (or socket-override
      @!emacs-socket
      (System/getenv "FUTON3C_EMACS_SOCKET")
      (System/getenv "EMACS_SOCKET_NAME")
      ::default))

(def ^:private inline-limit (* 64 1024))
(def ^:private projection-interval-ms 500)
(def ^:private failure-interval-ms 60000)

(defn- utf8 [^String text]
  (.getBytes text StandardCharsets/UTF_8))

(defn- inline? [form]
  (and (< (alength (utf8 form)) inline-limit)
       (not (str/includes? form "\u0000"))))

(defn- with-input-file [text send!]
  ;; File creation happens only once a snapshot wins its lane. The client
  ;; must wait for the eval reply before we can safely remove the file.
  (let [path (Files/createTempFile "futon3c-bb-" ".tmp" (make-array FileAttribute 0))
        quoted (str "\"" (escape-elisp-string (str path)) "\"")]
    (try
      (spit (.toFile path) text :encoding "UTF-8")
      (send! (str "(let ((coding-system-for-read 'utf-8-unix))"
                  "(insert-file-contents " quoted "))")
             (str "(when (file-exists-p " quoted ") (delete-file " quoted "))"))
      (finally
        (Files/deleteIfExists path)))))

(declare reap-emacsclient!)

(defn- execute-client! [form socket async? file?]
  (let [args (build-emacsclient-cmd form socket (when (and async? (not file?)) ["-n"]))]
    (when-not (every? inline? args)
      (throw (ex-info "Blackboard command metadata exceeds the argument limit" {})))
    (let [pb (doto (ProcessBuilder. ^java.util.List args)
               (.redirectErrorStream true))
          _ (when async? (.redirectOutput pb java.lang.ProcessBuilder$Redirect/DISCARD))
          proc (.start pb)]
      (if async?
        ;; Keep the socket serialized even when Emacs is busy.
        (let [exit (.waitFor proc)]
          {:ok (zero? exit) :output (when-not (zero? exit) (str "exit " exit))})
        (try
          (if (.waitFor proc 2 TimeUnit/SECONDS)
            {:ok (zero? (.exitValue proc)) :output (slurp (.getInputStream proc))}
            {:ok false :output "timeout"})
          (finally (reap-emacsclient! proc)))))))

(defn- send-form! [form socket async? file?]
  (if (inline? form)
    (execute-client! form socket async? file?)
    ;; For arbitrary evals and unusually large post-elisp, read the form
    ;; separately and evaluate it in the original buffer.
    (with-input-file form
      (fn [read-file cleanup]
        (execute-client!
         (str "(unwind-protect (eval (with-temp-buffer " read-file
              "(goto-char (point-min)) (read (current-buffer)))) " cleanup ")")
         socket async? true)))))

;; One worker per socket. A lane retains its first deadline and its latest
;; value, so a continuous stream cannot postpone the write indefinitely.
(defonce ^:private !async-emacsclient-queues (atom {}))
(defonce ^:private !panel-writes (atom {}))

(defn- now-ms []
  (quot (System/nanoTime) 1000000))

(defn- log-failure! [panel message]
  (let [now (now-ms)
        last-log (get-in @!panel-writes [panel :last-log])]
    (when (or (nil? last-log) (>= (- now last-log) failure-interval-ms))
      (swap! !panel-writes assoc-in [panel :last-log] now)
      (println (str "[bb] emacsclient failed for " (second panel) ": " message))
      (flush))))

(defn- send-projection! [{:keys [panel content render socket-override sync?]}]
  (let [form (render (str "(insert \"" (escape-elisp-string content) "\")"))
        digest (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256")
                                                  (utf8 form)))
        async? (not sync?)]
    (if (= digest (get-in @!panel-writes [panel :digest]))
      {:ok true :output "unchanged"}
      (try
        (let [result (if (inline? form)
                       (execute-client! form socket-override async? false)
                       (with-input-file content
                         (fn [read-file cleanup]
                           (send-form! (str "(unwind-protect " (render read-file) " " cleanup ")")
                                       socket-override async? true))))]
          (when (:ok result)
            (swap! !panel-writes assoc-in [panel :digest] digest))
          result)
        (finally
          ;; A slow client may have outlasted the next pending window.
          (swap! !panel-writes assoc-in [panel :next-write] (+ (now-ms) projection-interval-ms)))))))

(defn- ready-at [{:keys [due panel]}]
  ;; A raw eval already in the mailbox at reload has no :due.
  (max (or due 0) (get-in @!panel-writes [panel :next-write] 0)))

(defn- next-async-emacsclient! [socket-key]
  (locking !async-emacsclient-queues
    (loop []
      (let [{:keys [order pending]} (get @!async-emacsclient-queues socket-key)
            now (now-ms)
            ready (some #(when (<= (ready-at (pending %)) now) %) order)]
        (cond
          (empty? order)
          (do (swap! !async-emacsclient-queues dissoc socket-key) nil)

          ready
          (let [request (pending ready)]
            (swap! !async-emacsclient-queues update socket-key
                   #(-> %
                        (assoc :running request)
                        (update :order (fn [lanes] (filterv (partial not= ready) lanes)))
                        (update :pending dissoc ready)))
            request)

          :else
          (do
            (.wait !async-emacsclient-queues
                   (long (- (apply min (map ready-at (vals pending))) now)))
            (recur)))))))

(defn- drain-async-emacsclient! [socket-key]
  (loop []
    (when-let [{:keys [panel elisp socket-override done] :as request}
               (next-async-emacsclient! socket-key)]
      (let [result (try
                     (if panel
                       (send-projection! request)
                       (send-form! elisp socket-override true false))
                     (catch Exception e
                       {:ok false :output (or (.getMessage e) (str (class e)))}))]
        (when-not (:ok result)
          (log-failure! (or panel [socket-key :eval]) (:output result)))
        (when done (deliver done result)))
      (recur))))

(defn- enqueue-async-emacsclient! [socket-key lane request]
  (let [[start? done] (locking !async-emacsclient-queues
                 (let [queue (get @!async-emacsclient-queues socket-key)
                       prior (get-in queue [:pending lane])
                       due (or (:due prior)
                               (+ (now-ms) (if (:panel request) projection-interval-ms 0)))
                       value (assoc request :due due :done (or (:done prior) (promise))
                                    :sync? (or (:sync? prior) (:sync? request)))]
                   (swap! !async-emacsclient-queues update socket-key
                          #(cond-> (assoc-in % [:pending lane] value)
                             (not prior) (update :order (fnil conj []) lane)))
                   (.notifyAll !async-emacsclient-queues)
                   [(nil? queue) (:done value)]))]
    (when start? (future (drain-async-emacsclient! socket-key)))
    (if (:sync? request)
      (deref done 3000 {:ok false :output "timeout"})
      {:ok true :output (when-not start? "queued")})))

(defn- reap-emacsclient!
  "Finally-guard for emacsclient processes: force-kill if still alive,
   then wait briefly so the child is reaped and the file descriptors close."
  [proc]
  (when (and proc (.isAlive proc))
    (.destroyForcibly proc)
    (when-not (.waitFor proc 250 java.util.concurrent.TimeUnit/MILLISECONDS)
      (println (str "[bb] emacsclient pid="
                    (try (.pid proc) (catch Throwable _ "?"))
                    " still alive after destroyForcibly"))
      (flush))))

(defn- projections-finished? [socket]
  ;; A synchronous delivery receipt must follow the pending DONE snapshot.
  ;; Otherwise the delayed snapshot can erase the receipt just appended.
  (let [{:keys [running pending]} (get @!async-emacsclient-queues
                                      (emacsclient-target-key socket))
        deadline (+ (now-ms) 2000)]
    (every? #(deref % (max 0 (- deadline (now-ms))) nil)
            (keep :done (cons running (vals pending))))))

(defn- run-emacsclient!
  "Run a one-shot eval synchronously. Actions are never coalesced."
  ([elisp] (run-emacsclient! elisp nil))
  ([elisp socket-override]
   (if-not (emacs-policy/enabled?)
     {:ok false :disabled? true :output "emacsclient disabled"}
     (try
       (if (projections-finished? socket-override)
         (send-form! elisp socket-override false false)
         {:ok false :output "timeout"})
       (catch Exception e
         {:ok false :output (or (.getMessage e) (str (class e)))})))))

(defn- run-emacsclient-async!
  "Queue an idempotent eval or projection on its socket's serialized worker."
  ([elisp] (run-emacsclient-async! elisp nil nil))
  ([elisp socket-override] (run-emacsclient-async! elisp socket-override nil))
  ([elisp socket-override coalesce-key]
   (if-not (emacs-policy/enabled?)
     {:ok false :disabled? true :output "emacsclient disabled"}
     (let [socket-key (emacsclient-target-key socket-override)
           request (if (map? elisp) elisp {:elisp elisp})]
       (enqueue-async-emacsclient!
        socket-key (or coalesce-key ::default)
        (assoc request :socket-override socket-override))))))

(defn blackboard!
  "Project content to a named Emacs buffer.

   buffer-name: e.g. \"*Blackboard*\" or \"*Mission: M-evidence-parity*\"
   content: string to display (plain text or fontified via elisp)

   Options:
   :side    — which side for the window (:right :bottom :left), default :right
   :width   — window width (for :left/:right), default 50
   :height  — window height (for :bottom), default 15
   :slot    — side-window slot index (keeps multiple panels stable)
   :no-display — if true, update buffer but don't force-display it
   :emacs-socket — target a specific Emacs daemon socket (e.g. \"workspace2\")

   Each buffer has its own lane on each socket. Async calls return immediately.
   The latest snapshot in a 500 ms window wins. Identical successful
   projections, including their display options, are skipped.

   Returns {:ok bool :output str}."
  ([buffer-name content]
   (blackboard! buffer-name content {}))
  ([buffer-name content opts]
   (let [buf-escaped (escape-elisp-string buffer-name)
         side (or (:side opts) 'right)
         width (or (:width opts) 50)
         height (or (:height opts) 15)
         slot (if (contains? opts :slot)
                (:slot opts)
                (cond
                  (= buffer-name "*agents*") 0
                  (str/starts-with? buffer-name "*invoke:") 1
                  :else nil))
         display? (not (:no-display opts))
         display-form (when display?
                        (let [slot-form (when (some? slot)
                                          (format " (slot . %s)" slot))]
                          (if (#{:bottom} side)
                            (format "(display-buffer-in-side-window buf '((side . bottom) (window-height . %d)%s))"
                                    height
                                    (or slot-form ""))
                            (format "(display-buffer-in-side-window buf '((side . %s) (window-width . %d)%s))"
                                    (name side)
                                    width
                                    (or slot-form "")))))
         post-elisp (:post-elisp opts)
         render (fn [insert-form]
                  (str "(let ((buf (get-buffer-create \"" buf-escaped "\")))"
                       "(with-current-buffer buf"
                       "(let ((inhibit-read-only t))"
                       ;; Every projection replaces the whole buffer, so undo
                       ;; would keep a copy of each one (27 MB for *processes*,
                       ;; 2027-01-02) and there is no user edit to undo.
                       "(setq buffer-undo-list t)"
                       "(erase-buffer)" insert-form
                       "(goto-char (point-min))"
                       (or post-elisp "")
                       "))"
                       (or display-form "")
                       "nil)"))
         socket (:emacs-socket opts)
         request {:panel [(emacsclient-target-key socket) buffer-name]
                  :content content :render render :sync? (not (:async? opts))}]
     (run-emacsclient-async! request socket buffer-name))))

(defn blackboard-eval!
  "Run arbitrary elisp via emacsclient. For cases where text content
   isn't enough — e.g. opening magit, finding a file, arranging windows.

   Returns {:ok bool :output str}."
  ([elisp]
   (run-emacsclient! elisp))
  ([elisp opts]
   (run-emacsclient! elisp (:emacs-socket opts))))

;; =============================================================================
;; Per-peripheral render adaptors
;; =============================================================================

(defmulti render-blackboard
  "Render peripheral state to a blackboard string.

   Dispatched on peripheral-id (keyword). Each peripheral knows what's
   interesting about its own state. Returns a string, or nil to skip.

   The default implementation returns nil (not all peripherals need one)."
  (fn [peripheral-id _state] peripheral-id))

(defmethod render-blackboard :default [_ _] nil)

;; -----------------------------------------------------------------------------
;; :mission — obligation DAG, current phase, cycle progress
;; -----------------------------------------------------------------------------

(defn- format-obligation
  "Format a single obligation for blackboard display."
  [[id item]]
  (let [status (or (:item/status item) :unknown)
        label (or (:item/label item) (name id))
        status-char (case status
                      :done "+"
                      :partial "~"
                      :open " "
                      :blocked "!"
                      :abandoned "x"
                      "?")]
    (format "  [%s] %-12s %s" status-char (name status) label)))

(defn- format-mission-state
  "Format mission peripheral state for blackboard."
  [state]
  (let [mid (or (:mission-id state) "unknown")
        phase (or (:current-phase state) "setup")
        cycles (:cycles-completed state 0)
        steps (count (:steps state))
        ;; Try to get obligation summary from the latest step results
        latest-obligations (some (fn [{:keys [tool result]}]
                                   (when (and (= tool :mission-load)
                                              (:mission/obligations result))
                                     (:mission/obligations result)))
                                 (reverse (:steps state)))]
    (str "Mission: " mid "\n"
         "Phase: " (name phase) "  Cycles: " cycles "  Steps: " steps "\n"
         (when latest-obligations
           (str "\nObligations:\n"
                (str/join "\n" (map format-obligation latest-obligations))
                "\n")))))

(defmethod render-blackboard :mission [_ state]
  (format-mission-state state))

;; -----------------------------------------------------------------------------
;; :mission-control — portfolio view
;; -----------------------------------------------------------------------------

(defn- format-mission-control-state
  "Format mission-control peripheral state for blackboard."
  [state]
  (let [steps (count (:steps state))
        review (:latest-review state)
        missions (when review (:portfolio/missions review))
        summary (when review (:portfolio/summary review))
        ;; Count by status — missions may be a map {id -> entry} or a seq of entries
        entries (when missions
                  (if (map? missions) (vals missions) (seq missions)))
        by-status (when entries
                    (frequencies (map :mission/status entries)))
        complete (get by-status :complete 0)
        blocked (get by-status :blocked 0)
        in-progress (get by-status :in-progress 0)
        total (if missions (count missions) 0)]
    (str "Mission Control\n"
         "Steps: " steps "\n"
         (when missions
           (str "\nMissions: " total
                " (" complete " complete"
                (when (pos? in-progress) (str ", " in-progress " in-progress"))
                (when (pos? blocked) (str ", " blocked " blocked"))
                ")\n"))
         (when summary
           (str "\n" summary "\n")))))

(defmethod render-blackboard :mission-control [_ state]
  (format-mission-control-state state))

;; -----------------------------------------------------------------------------
;; :alfworld — game state, coordination events
;; -----------------------------------------------------------------------------

(defn- format-alfworld-state
  "Format ALFWorld peripheral state for blackboard."
  [state]
  (let [alf-state (:alfworld-state state)
        step-count (:step-count state 0)
        bells (count (:bells-sent state))
        whistles (count (:whistles-sent state))
        last-obs (or (:last-observation state)
                     (:observation alf-state)
                     "none")
        task-desc (or (:task-description state)
                      (:task alf-state)
                      "unknown")
        score (:score alf-state)
        done? (:done alf-state)
        won? (:won alf-state)]
    (str "ALFWorld\n"
         "Task: " task-desc "\n"
         "Steps: " step-count
         (when score (str "  Score: " score))
         (when done? (str "  " (if won? "WON" "LOST")))
         "\n"
         "Last: " (if (> (count (str last-obs)) 60)
                    (str (subs (str last-obs) 0 57) "...")
                    last-obs) "\n"
         (when (pos? bells)
           (str "Bells: " bells "\n"))
         (when (pos? whistles)
           (str "Whistles: " whistles "\n")))))

(defmethod render-blackboard :alfworld [_ state]
  (format-alfworld-state state))

;; -----------------------------------------------------------------------------
;; :proof — problem state, ledger summary, mode, cycle progress
;; -----------------------------------------------------------------------------

(defn- format-ledger-summary
  "Summarize ledger items by status."
  [steps]
  (let [ledger-result (some (fn [{:keys [tool result]}]
                              (when (and (= tool :ledger-query)
                                         (map? result)
                                         (:items result))
                                (:items result)))
                            (reverse steps))
        items (when ledger-result
                (if (map? ledger-result) (vals ledger-result) ledger-result))
        by-status (when (seq items)
                    (frequencies (map :item/status items)))]
    (when by-status
      (let [total (reduce + (vals by-status))]
        (str total " items: "
             (str/join ", "
                       (keep (fn [[status n]]
                               (when (pos? n) (str n " " (name status))))
                             by-status)))))))

(defn- format-proof-state
  "Format proof peripheral state for blackboard."
  [state]
  (let [problem-id (or (:problem-id state) "unknown")
        phase (or (:current-phase state) "setup")
        cycles (:cycles-completed state 0)
        steps (count (:steps state))
        mode (or (:proof/current-mode state) "SPEC")
        ;; Current cycle info
        current-cycle (some (fn [{:keys [tool result]}]
                              (when (and (= tool :cycle-get) (map? result))
                                result))
                            (reverse (:steps state)))
        blocker (:cycle/blocker-id current-cycle)
        ;; Ledger summary
        ledger-str (format-ledger-summary (:steps state))
        ;; TryHarder
        license (:proof/active-license state)
        falsify? (:proof/falsify-completed? state)]
    (str "Proof: " problem-id "\n"
         "Mode: " (name mode)
         (when falsify? " [FALSIFY done]")
         "  Phase: " (name phase)
         "  Cycles: " cycles "  Steps: " steps "\n"
         (when blocker
           (str "Blocker: " blocker "\n"))
         (when ledger-str
           (str "Ledger: " ledger-str "\n"))
         (when license
           (str "TryHarder: " (:license/id license)
                " target=" (:license/target-claim license)
                " timebox=" (:license/timebox-minutes license) "min\n")))))

(defmethod render-blackboard :proof [_ state]
  (format-proof-state state))

;; -----------------------------------------------------------------------------
;; :problem — APM problem-cycle state, staffing, attempts, live dispatch
;; -----------------------------------------------------------------------------

(defn- problem-phase-order []
  ;; Do not require problem at namespace load time: problem -> cycle ->
  ;; blackboard is the live dependency direction. Resolve only when rendering,
  ;; after the problem peripheral has loaded, while keeping it the single source
  ;; of truth for the phase chain.
  (var-get (requiring-resolve 'futon3c.peripheral.problem/phase-order)))

(defn- staffed [seat]
  (if (and (some? seat) (not (str/blank? (str seat)))) seat "unstaffed"))

(defn- attempt-count [attempts]
  (cond
    (nil? attempts) 0
    (sequential? attempts) (count attempts)
    :else 1))

(defn- indexed-steps [state]
  (mapv (fn [index step] (assoc step ::index index))
        (range) (:steps state)))

(defn- relative-step [step-count index]
  (let [distance (- (dec step-count) index)]
    (cond
      (zero? distance) "now"
      (= 1 distance) "1 step ago"
      :else (str distance " steps ago"))))

(defn- role-dispatches [steps role]
  (let [tool (case role
               :solver :dispatch-solver
               :student :dispatch-student-fresh)]
    (filterv #(= tool (:tool %)) steps)))

(defn- pending-dispatches [steps outputs]
  (mapcat
   (fn [[role attempts]]
     (let [dispatches (role-dispatches steps role)
           completed (attempt-count attempts)]
       (map #(assoc % ::role role) (drop completed dispatches))))
   [[:solver (:solver-attempt outputs)]
    [:student (:student-attempts outputs)]]))

(defn- latest-tool-step [steps tool]
  (some #(when (= tool (:tool %)) %) (reverse steps)))

(def ^:private guide-action-tools
  #{:dispatch-solver :guide-solver :dispatch-student-fresh
    :write-disposition :write-use :promote-artifact})

(defn- latest-guide-step [steps]
  (some #(when (contains? guide-action-tools (:tool %)) %)
        (reverse steps)))

(defn- seat-last-action [role steps outputs completed?]
  (let [step-count (count steps)]
    (case role
      (:solver :student)
      (let [dispatches (role-dispatches steps role)
            attempts (if (= role :solver)
                       (:solver-attempt outputs)
                       (:student-attempts outputs))
            completed (min (attempt-count attempts) (count dispatches))
            pending (when-not completed?
                      (drop completed dispatches))
            pending-step (last pending)
            completed-step (when (pos? completed)
                             (nth dispatches (dec completed)))]
        (cond
          pending-step
          (str "working (job "
               (or (get-in pending-step [:result :job-id]) "unknown") ")")

          (pos? (attempt-count attempts))
          (str "attempt recorded"
               (when completed-step
                 (str " (" (relative-step step-count (::index completed-step))
                      ")")))

          :else nil))

      :guide
      (when-let [step (latest-guide-step steps)]
        (str (name (:tool step)) " ("
             (relative-step step-count (::index step)) ")"))

      :scribe
      (when-let [step (latest-tool-step steps :record-scribe-lanes)]
        (str "record-scribe-lanes ("
             (relative-step step-count (::index step)) ")"))

      :proctor nil)))

(defn- format-seat-activity [seats state outputs completed?]
  (let [steps (indexed-steps state)
        pending (->> (if completed?
                       []
                       (pending-dispatches steps outputs))
                     (sort-by ::index)
                     vec)
        latest-pending (last pending)]
    (str
     "Seat activity:\n"
     (apply str
            (for [role [:solver :guide :student :proctor :scribe]
                  :let [seat (get seats role)
                        staffed? (and (some? seat)
                                      (not (str/blank? (str seat))))
                        action (when staffed?
                                 (seat-last-action role steps outputs
                                                   completed?))]]
              (format "  %-8s %-16s %s\n"
                      (name role) (staffed seat)
                      (or action (if staffed? "quiet" "unstaffed")))))
     "In-flight: "
     (if latest-pending
       (let [role (::role latest-pending)
             seat (staffed (get seats role))
             job-id (or (get-in latest-pending [:result :job-id]) "unknown")]
         (str "awaiting " seat " (job " job-id ")"))
       "quiet")
     "\n")))

(defn- problem-cycle-id [state]
  (or (:current-cycle-id state)
      (some (fn [{:keys [tool result]}]
              (when (= :begin-problem-cycle tool)
                (:cycle/id result)))
            (reverse (:steps state)))))

(defn- short-cycle-id [cycle-id]
  (when cycle-id
    (let [s (str cycle-id)]
      (if (<= (count s) 12) s (subs s (- (count s) 7))))))

(defn- problem-save-version [state]
  (some (fn [{:keys [tool result]}]
          (when (= :problem-save tool)
            (:version result)))
        (reverse (:steps state))))

(defn- frame-id-from-seats [seats]
  (let [staffed-seats (->> (vals seats)
                           (keep #(when-not (str/blank? (str %)) (str %))))
        frame-ids (map #(second (re-find #"^(f\d+)-" %)) staffed-seats)]
    (when (and (seq staffed-seats)
               (every? some? frame-ids)
               (apply = frame-ids))
      (first frame-ids))))

(defn- format-problem-state [state]
  (let [problem-id (or (:problem-id state) "unknown")
        cycle-id (problem-cycle-id state)
        cycle-short (or (short-cycle-id cycle-id) "none")
        save-version (problem-save-version state)
        rendered-step (count (:steps state))
        mode (or (:cycle/mode state) "unknown")
        phases (vec (butlast (problem-phase-order)))
        phase (:current-phase state)
        phase-index (when phase (.indexOf phases phase))
        completed? (and (nil? phase) (pos? (:cycles-completed state 0)))
        phase-label (cond
                      completed? (str "COMPLETED (sentinel): " problem-id "/"
                                      cycle-short)
                      (nil? phase) "setup"
                      (and phase-index (<= 0 phase-index))
                      (str (name phase) " (" (inc phase-index) "/"
                           (count phases) ")")
                      :else (name phase))
        outputs (:cycle/outputs state)
        registration (:registration outputs)
        conductor (:conductor state)
        latest-dispatch
        (some (fn [{:keys [tool result]}]
                (when (#{:dispatch-solver :dispatch-student-fresh} tool)
                  {:tool tool :job-id (:job-id result)
                   :recipient (:ground-control/recipient result)}))
              (reverse (:steps state)))
        latest-student-dispatch
        (some (fn [{:keys [tool result]}]
                (when (= :dispatch-student-fresh tool)
                  (:ground-control/recipient result)))
              (reverse (:steps state)))
        seats {:solver (or (:reg/solver-seat registration)
                           (:solver-seat conductor))
               :guide (or (:reg/guide-seat registration)
                          (:guide conductor) (:agent conductor))
               :student (or (:reg/student-seat registration)
                            (:student conductor) latest-student-dispatch)
               :proctor (or (:reg/proctor-seat registration)
                            (:proctor conductor))
               :scribe (or (:reg/scribe-seat registration)
                           (:scribe conductor))}
        frame-id (or (:reg/frame-id registration)
                     (frame-id-from-seats seats))
        caps (:reg/attempt-caps registration)
        solver-count (attempt-count (:solver-attempt outputs))
        student-count (attempt-count (:student-attempts outputs))]
    (str (when frame-id (str "Frame: " frame-id "  "))
         "Problem: " problem-id
         "  Cycle: " cycle-short
         "  Save: " (if save-version (str "v" save-version) "unsaved")
         "  Rendered-at: step " rendered-step "\n"
         "Mode: " (name mode) "\n"
         "Phase: " phase-label ": "
         (str/join " > " (map name phases)) "\n"
         "Seats: solver=" (staffed (:solver seats))
         "  guide=" (staffed (:guide seats))
         "  student=" (staffed (:student seats))
         "  proctor=" (staffed (:proctor seats))
         "  scribe=" (staffed (:scribe seats)) "\n"
         "Attempts: solver " solver-count "/"
         (or (:s-frontier caps) "?")
         "  student " student-count "/" (or (:s-student caps) "?") "\n"
         (format-seat-activity seats state outputs completed?)
         (when latest-dispatch
           (str "Latest dispatch: " (name (:tool latest-dispatch))
                "  job=" (or (:job-id latest-dispatch) "unknown") "\n")))))

(defmethod render-blackboard :problem [_ state]
  (format-problem-state state))

;; -----------------------------------------------------------------------------
;; :mentor — observation state, trigger status, interventions
;; -----------------------------------------------------------------------------

(defn- format-mentor-state
  "Format mentor peripheral state for blackboard.
   State shape: top-level has :cmap (conversation map), :handle, :problem-id,
   :channel, :interventions, :steps. The cmap holds :map/messages-seen,
   :map/topics, :map/effort, :map/digest, :triggers/fired, :map/last-seen-at."
  [state]
  (let [cmap (or (:cmap state) {})
        seen (get cmap :map/messages-seen 0)
        topics (get cmap :map/topics [])
        effort (get cmap :map/effort {})
        digest (get cmap :map/digest [])
        interventions (or (:interventions cmap) (:interventions state) [])
        int-count (count interventions)
        fired (or (:triggers/fired cmap) #{})
        last-seen (get cmap :map/last-seen-at)
        problem-id (or (:problem-id state)
                       (:mentor/problem cmap) "none")
        channel (or (:channel state)
                    (:mentor/channel cmap)
                    (config/frontiermath-room))
        handle (or (:handle state) (:mentor/handle cmap))
        version (get cmap :mentor/version 0)
        recent-digest (take-last 3 digest)
        recent-interventions (take-last 3 interventions)
        ;; Format last-seen as relative time
        last-seen-rel (when last-seen
                        (try
                          (let [then (.toEpochMilli (java.time.Instant/parse last-seen))
                                secs (quot (- (System/currentTimeMillis) then) 1000)]
                            (cond
                              (< secs 60) (str secs "s ago")
                              (< secs 3600) (str (quot secs 60) "m ago")
                              :else (str (quot secs 3600) "h ago")))
                          (catch Exception _ last-seen)))]
    (str "Mentor"
         (when handle (str " — " handle))
         "\n"
         (str/join (repeat 40 "─")) "\n"
         "Problem: " problem-id
         "  Channel: " channel "\n"
         "Seen: " seen " msgs"
         "  Map v" version "\n"
         (when last-seen-rel
           (str "Last msg: " last-seen-rel "\n"))
         "\n"
         ;; Topics
         (when (seq topics)
           (str "Topics (" (count topics) "):\n"
                (str/join "\n"
                  (map (fn [{:keys [id status by]}]
                         (str "  " (name id) " [" (name (or status :unknown)) "] by " by))
                       topics))
                "\n\n"))
         ;; Effort distribution
         (when (seq effort)
           (str "Effort:\n"
                (str/join "\n"
                  (map (fn [[agent topics]]
                         (let [topic-names (if (set? topics)
                                            (map name topics)
                                            (map name (vec topics)))]
                           (str "  " agent " (" (count topic-names) "): "
                                (str/join ", " (take 4 (sort topic-names)))
                                (when (> (count topic-names) 4) "..."))))
                       (sort-by (comp count val) > effort)))
                "\n\n"))
         ;; Triggers
         "Triggers: " (if (seq fired)
                        (str (count fired) " fired — " (str/join ", " (map name fired)))
                        "none fired")
         "\n"
         ;; Interventions
         "Interventions: " int-count
         (when (seq recent-interventions)
           (str "\n"
                (str/join "\n"
                  (map (fn [{:keys [trigger-id message]}]
                         (str "  [" (name trigger-id) "] "
                              (subs (str message) 0 (min 60 (count (str message))))
                              (when (> (count (str message)) 60) "...")))
                       recent-interventions))))
         "\n"
         ;; Task queue (from tickle-queue, resolved to avoid cyclic dep)
         (try
           (when-let [fmt-fn (resolve 'futon3c.agents.tickle-queue/format-queue)]
             (let [q-str (fmt-fn)]
               (when (and q-str (not (str/blank? q-str)))
                 (str "\n" q-str "\n"))))
           (catch Exception e
             (println "[blackboard] tickle-queue format-queue error:" (.getMessage e))
             nil))
         ;; Recent digest (last 3 conversation entries)
         (when (seq recent-digest)
           (str "\n" (str/join (repeat 40 "─")) "\n"
                "Recent:\n"
                (str/join "\n"
                  (map (fn [{:keys [speaker summary]}]
                         (let [preview (subs (str summary) 0
                                            (min 70 (count (str summary))))]
                           (str "  <" speaker "> " preview
                                (when (> (count (str summary)) 70) "..."))))
                       recent-digest))
                "\n")))))

(defmethod render-blackboard :mentor [_ state]
  (format-mentor-state state))

(defn project-mentor!
  "Project mentor state to the *mentor* blackboard buffer.
   Uses slot 2 (after *agents* slot 0, *invoke* slot 1).
   Reads emacs-socket from state :emacs-socket key, or falls back to
   the agent's registered socket in the registry."
  [state]
  (when *enabled*
    (try
      (when-let [content (render-blackboard :mentor state)]
        (let [socket (or (:emacs-socket state)
                         (try
                           (get-in @(resolve 'futon3c.agency.registry/!registry)
                                   [(:author state) :agent/metadata :emacs-socket])
                           (catch Exception _ nil)))]
          (blackboard! "*mentor*" content
                       (cond-> {:width 55 :slot 2 :async? true}
                         socket (assoc :emacs-socket socket)))
          (emit-blackboard-evidence! :mentor state content))
        nil)
      (catch Throwable _ nil))))

;; -----------------------------------------------------------------------------
;; :arse — ArSE corpus query session
;; -----------------------------------------------------------------------------

(defn- format-arse-state
  "Format ArSE peripheral state for blackboard."
  [state]
  (let [queries (:queries state)
        q-count (count queries)
        problem-id (or (:problem-id state) "—")]
    (str "ArSE — Artificial Stack Exchange\n"
         "Problem: " problem-id
         "  Queries: " q-count "\n"
         (when (seq queries)
           (str "\nRecent queries:\n"
                (str/join "\n"
                  (map (fn [{:keys [query result-count sources]}]
                         (str "  \"" (subs query 0 (min 60 (count query)))
                              (when (> (count query) 60) "...")
                              "\" → " result-count " results"
                              (when sources (str " [" (str/join "," (map name sources)) "]"))))
                       (take-last 5 queries)))))
         "\n")))

(defmethod render-blackboard :arse [_ state]
  (format-arse-state state))

;; -----------------------------------------------------------------------------
;; :tickle — watchdog scan results, stall/page history
;; -----------------------------------------------------------------------------

(defn- format-tickle-conductor
  "Format FM conductor state for the tickle blackboard."
  [conductor]
  (when conductor
    (let [now-ms (System/currentTimeMillis)
          agents (:agents conductor)
          cycles (:cycles conductor 0)
          step-ms (:step-ms conductor)
          last-cycle (:last-cycle conductor)
          problem-id (:problem-id conductor "FM-001")
          rotation (:rotation conductor)
          cooldowns (:cooldowns conductor)
          idx (:idx conductor 0)
          next-agent (when (seq rotation)
                       (nth rotation (mod idx (count rotation))))]
      (str "FM Conductor — " problem-id "\n"
           (str/join (repeat 40 "─")) "\n"
           "Cycles: " cycles
           (when step-ms (str "  Step: " step-ms))
           "\n"
           (if-let [next-at (:next-at conductor)]
             (str "Next:   " next-at "\n")
             "")
           "\n"
           "Agents:\n"
           (if (seq agents)
             (str/join "\n"
               (map (fn [line] (str "  " line)) agents))
             (str/join "\n"
               (map (fn [a]
                      (let [marker (if (= a next-agent) "▶ " "  ")
                            cd-ms (get cooldowns a)
                            cd-text (if cd-ms
                                      (let [ago-s (quot (- now-ms cd-ms) 1000)]
                                        (str "(paged " ago-s "s ago)"))
                                      "ready")]
                        (str "  " marker a " → " cd-text)))
                    rotation)))
           "\n"
           (when last-cycle
             (str "\nLast: " (:target last-cycle) " "
                  (name (or (:action last-cycle) :unknown))
                  (when-let [text (:text last-cycle)]
                    (str "\n  \"" (subs text 0 (min 70 (count text)))
                         (when (> (count text) 70) "...") "\""))
                  (when (:at last-cycle)
                    (let [at-str (str (:at last-cycle))]
                      (str "\n  at " (if (> (count at-str) 19) (subs at-str 11 19) at-str))))
                  "\n"))))))

(defn- format-tickle-watchdog
  "Format tickle watchdog state for blackboard."
  [state]
  (let [cycles (:cycles-completed state 0)
        last-cycle (:last-cycle state)
        history (:recent-history state)
        interval-ms (:interval-ms state)
        threshold-s (:threshold-seconds state)]
    (str "Watchdog\n"
         (str/join (repeat 40 "─")) "\n"
         "Cycles: " cycles
         (when interval-ms (str "  Interval: " (quot interval-ms 1000) "s"))
         (when threshold-s (str "  Threshold: " threshold-s "s"))
         "\n"
         (when last-cycle
           (str "\nLast scan: " (:at last-cycle) "\n"
                "  Scanned: " (:scanned last-cycle 0)
                "  Stalled: " (count (:stalled last-cycle))
                "  Paged: " (count (:paged last-cycle))
                "  Escalated: " (count (:escalated last-cycle))
                "\n"
                (when (seq (:stalled last-cycle))
                  (str "  Stalled agents: " (str/join ", " (:stalled last-cycle)) "\n"))))
         (when (seq history)
           (str "\nRecent (" (count history) " cycles):\n"
                (str/join "\n"
                  (map (fn [{:keys [at stalled paged]}]
                         (str "  " at
                              (if (seq stalled)
                                (str " STALL [" (str/join "," stalled) "]"
                                     (when (seq paged) (str " paged:" (count paged))))
                                " ok")))
                       (reverse history)))
                "\n")))))

(defn- format-tickle-state
  "Format combined tickle state for blackboard.
   State may contain :conductor (FM conductor) and/or :watchdog sections."
  [state]
  (let [conductor (:conductor state)
        watchdog (:watchdog state)
        ;; Backwards compat: if state has :cycles-completed at top level, it's pure watchdog
        pure-watchdog? (and (not conductor) (:cycles-completed state))]
    (str "Tickle\n"
         (str/join (repeat 40 "═")) "\n\n"
         (if pure-watchdog?
           (format-tickle-watchdog state)
           (str (when conductor
                  (str (format-tickle-conductor conductor) "\n"))
                (when watchdog
                  (str (format-tickle-watchdog watchdog) "\n"))
                (when (and (not conductor) (not watchdog) (not pure-watchdog?))
                  "  (no active tickle processes)\n"))))))

(defmethod render-blackboard :tickle [_ state]
  (format-tickle-state state))

;; -----------------------------------------------------------------------------
;; :agents — registered agent status overview
;; -----------------------------------------------------------------------------

(defn- format-elapsed-secs
  "Format seconds as human-readable elapsed time."
  [secs]
  (cond
    (>= secs 3600) (str (quot secs 3600) "h" (mod (quot secs 60) 60) "m")
    (>= secs 60) (str (quot secs 60) "m" (mod secs 60) "s")
    :else (str secs "s")))

(defn- format-relative-time
  "Format an ISO instant string as relative time from now."
  [iso-str now-ms]
  (try
    (let [then (.toEpochMilli (java.time.Instant/parse iso-str))
          secs (quot (- now-ms then) 1000)]
      (cond
        (neg? secs) "just now"
        (< secs 60) (str secs "s ago")
        (< secs 3600) (str (quot secs 60) "m ago")
        (< secs 86400) (str (quot secs 3600) "h ago")
        :else (str (quot secs 86400) "d ago")))
    (catch Exception _ nil)))

(defn- parked-suffix
  "Extra *agents* line(s) under an agent with outstanding parked
   continuations (README-park): one '⧗ parked …' line per record, showing
   age, outstanding/total deps, absolute-deadline countdown, and a payload
   preview. Resolved dynamically (requiring-resolve) and never throws —
   the roster must render even if the parked-on engine is absent. With the
   flag off no parks exist, so this renders nothing."
  [agent-name]
  (try
    (when-let [snap (requiring-resolve 'futon3c.agency.parked-on/snapshot)]
      (let [recs (->> (vals (:records (snap)))
                      (filter #(and (= (str (:agent %)) (str agent-name))
                                    (not (:released? %)))))]
        (when (seq recs)
          (apply str
                 (for [r recs]
                   (let [now (System/currentTimeMillis)
                         outstanding (remove (set (keys (:arrived r))) (:awaiting r))
                         age (format-elapsed-secs
                              (quot (- now (long (or (:parked-at-ms r) now))) 1000))
                         deadline (when-let [d (:deadline-ms r)]
                                    ;; absolute epoch ms (sweep-deadlines! compares to now)
                                    (let [left (quot (- (long d) now) 1000)]
                                      (if (pos? left)
                                        (str ", deadline in " (format-elapsed-secs left))
                                        ", deadline PASSED")))
                         preview (let [p (str (or (:payload r) ""))]
                                   (if (> (count p) 56) (str (subs p 0 56) "…") p))]
                     (str "\n    ⧗ parked " age
                          " on " (count outstanding) "/" (count (:awaiting r)) " dep(s)"
                          deadline
                          (when (seq preview) (str " — " preview)))))))))
    (catch Throwable _ nil)))

(defn vitality-state-path
  "Location written by the existing futon1b vitality timer."
  []
  (str (or (System/getenv "XDG_STATE_HOME")
           (str (System/getProperty "user.home") "/.local/state"))
       "/futon1b/vitality-state.json"))

(defn- long-setting
  [property-name default]
  (try
    (Long/parseLong
     (or (System/getProperty property-name)
         (System/getenv property-name)
         (str default)))
    (catch Throwable _ default)))

(defn vitality-max-age-seconds
  "Age limit expressed as N producer intervals; defaults to three minutes."
  []
  (* (long-setting "FUTON1B_VITALITY_INTERVAL_SECONDS" 60)
     (long-setting "FUTON1B_VITALITY_MISSED_INTERVALS" 3)))

(defn evidence-flow-status
  "Read the sampler's latest persisted result. This never samples futon1b.
   Missing or stale producer output is itself an operator-visible alert."
  ([] (evidence-flow-status (vitality-state-path)
                            (System/currentTimeMillis)
                            (vitality-max-age-seconds)))
  ([path now-ms max-age-seconds]
   (try
     (let [state (json/parse-string (slurp path) true)
           sampled-at (long (or (:sampled_at_epoch state) 0))
           age-seconds (max 0 (quot (- now-ms (* 1000 sampled-at)) 1000))
           record (:latest_record state)
           alerts (vec (or (:alerts record) []))
           alerts (if (> age-seconds max-age-seconds)
                    (conj alerts "no-recent-sample")
                    alerts)]
       {:alerts (vec (distinct alerts))
        :sample-age-seconds age-seconds
        :record record})
     (catch Throwable t
       {:alerts ["no-recent-sample"]
        :sample-age-seconds nil
        :error (or (.getMessage t) (.. t getClass getSimpleName))}))))

(defn- evidence-flow-banner
  []
  (let [{:keys [alerts sample-age-seconds record]} (evidence-flow-status)]
    (when (seq alerts)
      (str "\n\nEVIDENCE FLOW ALERTS"
           (when sample-age-seconds (str " (sample " sample-age-seconds "s old)"))
           ":\n"
           (str/join
            "\n"
            (for [alert alerts]
              (str "  ⚠ " alert
                   (case alert
                     "dual-write-disabled"
                     (when-let [reason (get-in record [:dual_write :reason])]
                       (str " — " reason))
                     "evidence-write-stale"
                     (str " — no accepted write within "
                          (or (get-in record [:evidence_writes :window_seconds]) "?")
                          "s")
                     "no-recent-sample"
                     " — vitality producer is absent or late"
                     nil))))))))

(defn- local-site
  "This box's site code (FUTON3C_SITE property or env), or nil when
   undecorated."
  []
  (some-> (or (System/getProperty "FUTON3C_SITE")
              (System/getenv "FUTON3C_SITE"))
          str/trim
          str/lower-case
          not-empty))

(defn- id-site-prefix
  "Site code embedded in a qualified agent id (lon-claude-1 -> \"lon\")."
  [aid]
  (when-let [[_ site] (re-matches #"(?i)^([a-z][a-z0-9]*)-(?:claude|codex|zai|tickle)-\d+$"
                                  (str aid))]
    (str/lower-case site)))

(defn agent-site
  "Site an agent is homed at, for roster grouping: proxy :home-site metadata
   first, then a site-qualified id prefix, then this box's site. \"?\" when
   nothing is known (undecorated box, unqualified id)."
  [aid info]
  (or (some-> (get-in info [:metadata :home-site]) name str/lower-case not-empty)
      (id-site-prefix (name aid))
      (local-site)
      "?"))

(defn- site-local-name
  "Agent id with its own site prefix stripped for display (lon-claude-1
   shown as claude-1 inside the lon group)."
  [aid site]
  (let [aid (str aid)
        prefix (str site "-")]
    (if (and site (str/starts-with? aid prefix))
      (subs aid (count prefix))
      aid)))

(defn format-agent-status
  "Format agent registry status for blackboard display, grouped by home
   site (roster completeness view, M-federated-agency-hardening): every
   federation point's agents render as `site | name` rows, one block per
   site; an agent is addressable by the bare name within its own site and
   globally as site-name.
   Takes the registry-status map from registry/registry-status."
  [registry-status]
  (let [agents (:agents registry-status)
        ws-connected (vec (or (:ws-connected registry-status) []))
        ws-unregistered (vec (or (:ws-unregistered registry-status) []))
        route-counts (frequencies (map :invoke-route (vals agents)))
        local-count (long (or (get route-counts :local) 0))
        ws-count (long (or (get route-counts :ws) 0))
        unreachable-count (long (or (get route-counts :none) 0))
        invocable-count (+ local-count ws-count)
        now-ms (System/currentTimeMillis)]
    (str "Agents (" (:count registry-status) " registered, "
         invocable-count " invocable: "
         local-count " local, "
         ws-count " ws, "
         unreachable-count " unreachable"
         (when (seq ws-connected)
           (str ", " (count ws-connected) " inbound-ws-connected"))
         ") — rendered "
         (.format (java.time.LocalTime/now)
                  (java.time.format.DateTimeFormatter/ofPattern "HH:mm:ss"))
         "\n"
         (let [row (fn [[aid info]]
                     (let [site (agent-site aid info)
                           status (or (:status info) :idle)
                                type-str (some-> (:type info) name)
                                metadata (:metadata info)
                                remote? (:remote? metadata)
                                route (:invoke-route info)
                                route-label (case route
                                              :local "local"
                                              :ws "ws"
                                              :inbox "inbox"
                                              "unreachable")
                                surface (:surface metadata)
                                lane (:lane metadata)
                                role (:role metadata)
                                ws-bridge? (true? (:ws-bridge? metadata))
                                queued-jobs (long (or (:queued-jobs info) 0))
                                elapsed (when (and (= status :invoking)
                                                   (:invoke-started-at info))
                                          (try
                                            (let [started (.toEpochMilli
                                                            (java.time.Instant/parse
                                                              (:invoke-started-at info)))
                                                  secs (quot (- now-ms started) 1000)]
                                              (format-elapsed-secs secs))
                                            (catch Exception _ nil)))
                                activity (:invoke-activity info)
                                quiet-ms (:invoke-quiet-ms info)
                                readiness (case route
                                            :local "ready"
                                            :ws "ready"
                                            "registered-only")
                                session-id (:session-id info)
                                session-tag (cond
                                              session-id
                                              (str "session=" (subs session-id
                                                                    0 (min 8 (count session-id))))
                                              (and (not remote?) (= route :local))
                                              "no session"
                                              :else nil)
                                last-active-str (format-relative-time
                                                  (:last-active info) now-ms)]
                            (str "  " site " | " (site-local-name (name aid) site)
                                 " [" type-str
                                 (when remote? " remote")
                                 ", " route-label
                                 ;; Annotate ws-bridge only when the agent is
                                 ;; actually invoked via the bridge. A locally
                                 ;; invocable agent (e.g. the laptop's codex-1,
                                 ;; which also exposes an outbound bridge to the
                                 ;; hub) is `local` — the ws-bridge? metadata flag
                                 ;; documents the bridge, it is not the route.
                                 (when (and ws-bridge? (not= route :local)) ", ws-bridge")
                                 (when surface (str ", " surface))
                                 (when lane (str ", lane=" lane))
                                 (when role (str ", role=" role))
                                 "] "
                                 (case status
                                   :invoking
                                   (str "INVOKING via " route-label
                                        (when elapsed (str " (" elapsed ")"))
                                        (when (pos? queued-jobs)
                                          (str " [" queued-jobs " queued]"))
                                        (when activity
                                          (str "\n    " activity))
                                        "\n    "
                                        (:invoke-prompt-preview info))
                                   :idle
                                   (str "idle"
                                        (when (or (pos? queued-jobs) last-active-str)
                                          (str " ("
                                               (str/join
                                                ", "
                                                (remove nil?
                                                        [(when (pos? queued-jobs)
                                                           (str queued-jobs " queued"))
                                                         last-active-str]))
                                               ")"))
                                        " — " readiness
                                        (when session-tag
                                          (str ", " session-tag))
                                        ;; An idle agent with fresh activity is a
                                        ;; live turn the registry lost track of
                                        ;; (2026-08-15: claude-2 mid-turn rendered
                                        ;; as plain idle). Surface it, with age.
                                        (when (and activity quiet-ms
                                                   (< (long quiet-ms) 180000))
                                          (str "\n    ⚠ " activity
                                               " (" (quot (long quiet-ms) 1000)
                                               "s ago, but status=idle)")))
                                   (name status))
                                 (parked-suffix (name aid)))))]
           (->> agents
                (group-by (fn [[aid info]] (agent-site aid info)))
                (sort-by key)
                (map (fn [[_site entries]]
                       (str/join "\n" (map row (sort-by key entries)))))
                (str/join "\n\n")))
         (when (seq ws-unregistered)
           (str "\n\nWS Connected (Unregistered):\n"
                (str/join "\n" (map #(str "  " %) ws-unregistered))))
         (evidence-flow-banner)
         "\n")))

(defn project-agents!
  "Project agent registry status to the *agents* blackboard buffer.
   Sends to ALL known Emacs sockets (extracted from agent metadata)
   so every workspace sees the full agent roster."
  [registry-status]
  (when *enabled*
    (try
      (let [content (format-agent-status registry-status)
            opts (cond-> {:width 60 :slot 0 :async? true}
                   (or (external-hud-enabled?)
                       (not (agents-window-display-enabled?)))
                   (assoc :no-display true))
            sockets (->> (:agents registry-status)
                         (keep (fn [[_ info]] (get-in info [:metadata :emacs-socket])))
                         (into #{})
                         (#(conj % nil)))]
        (doseq [socket sockets]
          (blackboard! "*agents*" content
                       (if socket (assoc opts :emacs-socket socket) opts))))
      (catch Throwable _ nil))))

;; -----------------------------------------------------------------------------
;; :processes — CYDER process registry overview
;; -----------------------------------------------------------------------------

(def ^:private state-value-limit
  "Longest state value, in characters, shown in *processes*."
  400)

(defn- format-state-value
  "V as display text, cut to `state-value-limit`. A daemon's state can hold a
   whole result set: one value was 2 MB on 2027-01-02. *print-length* keeps long
   collections from being printed in full just to be cut."
  [v]
  (let [s (binding [*print-length* 50] (str v))
        n (count s)]
    (if (<= n state-value-limit)
      s
      (str (subs s 0 state-value-limit) "… [cut]"))))

(defn- format-state-lines
  "Format a state map as indented key-value lines for the process buffer.
   Handles vectors (one item per sub-line) and scalars."
  [state-map indent]
  (when (and state-map (map? state-map))
    (->> (dissoc state-map :phase)
         (mapcat (fn [[k v]]
                   (cond
                     (and (sequential? v) (seq v))
                     (into [(str indent (name k) ":")]
                           (map #(str indent "  " (format-state-value %)) v))
                     (some? v)
                     [(str indent (name k) ": " (format-state-value v))]
                     :else nil)))
         (str/join "\n"))))

(def ^:private expected-daemons
  "Process IDs that should normally be running. Shows ✖ DOWN when absent."
  #{"fm-conductor" "tickle-watchdog" "process-watchdog"})

(defn format-process-status
  "Format CYDER process registry for blackboard display.
   Separates running daemons/peripherals (with live state) from
   infrastructure and mission docs. Shows ✖ DOWN for expected processes
   that are missing."
  [registry-entries]
  (let [now-ms (System/currentTimeMillis)
        by-type (group-by :process/type registry-entries)
        ;; Running processes: daemons, peripherals, and headless agent lanes.
        running (concat (get by-type :daemon)
                        (get by-type :peripheral)
                        (get by-type :agent-lane))
        running-ids (set (map :process/id running))
        missing (remove running-ids expected-daemons)
        infra (get (group-by :process/layer registry-entries) :infra)
        missions (get by-type :state-machine)]
    (str "Processes\n"
         (str/join (repeat 40 "─")) "\n"
         ;; Missing expected processes (red warning)
         (when (seq missing)
           (str (str/join "\n"
                  (map #(str "  ✖ " % " DOWN") (sort missing)))
                "\n\n"))
         ;; Running daemons/peripherals with live state
         (if (seq running)
           (str/join "\n\n"
             (map (fn [p]
                    (let [state (when-let [sf (:process/state-fn p)]
                                  (try (sf) (catch Exception _ nil)))
                          last-active (format-relative-time
                                        (str (:process/last-active p))
                                        now-ms)
                          phase (or (:phase state)
                                    (get-in p [:process/metadata :phase]))
                          state-text (format-state-lines state "    ")]
                      (str "  ● " (:process/id p)
                           " [" (name (:process/type p)) "]"
                           (when last-active (str " (" last-active ")"))
                           (when phase (str "\n    phase: " phase))
                           (when (and state-text (not (str/blank? state-text)))
                             (str "\n" state-text)))))
                  running))
           "  (no running daemons)")
         "\n"
         ;; Infrastructure
         (when (seq infra)
           (str "\n" (str/join (repeat 40 "─")) "\n"
                "Infrastructure (" (count infra) ")\n"
                (str/join "\n"
                  (map (fn [p]
                         (let [last-active (format-relative-time
                                            (str (:process/last-active p))
                                            now-ms)]
                           (str "  " (:process/id p)
                                " [" (name (:process/type p)) "]"
                                (when last-active (str " (" last-active ")")))))
                       infra))
                "\n"))
         ;; Missions — just a count, don't clutter
         (when (seq missions)
           (let [active (filter (fn [m]
                                  (let [phase (get-in m [:process/metadata :phase] "")]
                                    (not (re-find #"(?i)done|complete|closed" phase))))
                                missions)]
             (str "\nMissions: " (count active) " active, "
                  (- (count missions) (count active)) " done\n"))))))

(def ^:private processes-highlight-elisp
  "Elisp to apply faces to process buffer status markers after insert."
  (str "(goto-char (point-min))"
       "(while (re-search-forward \"●\" nil t)"
       "  (put-text-property (match-beginning 0) (match-end 0) 'face '(:foreground \"green\")))"
       "(goto-char (point-min))"
       "(while (re-search-forward \"✖[^\n]*\" nil t)"
       "  (put-text-property (match-beginning 0) (match-end 0) 'face '(:foreground \"red\" :weight bold)))"
       "(goto-char (point-min))"
       "(while (re-search-forward \"⚠[^\n]*\" nil t)"
       "  (put-text-property (match-beginning 0) (match-end 0) 'face '(:foreground \"orange\" :weight bold)))"
       "(goto-char (point-min))"))

(defn project-processes!
  "Project CYDER process registry to the *processes* blackboard buffer.
   Reads raw registry entries (not list-processes) so state-fn can provide live data."
  [registry-entries]
  (when *enabled*
    (try
      (let [content (format-process-status registry-entries)
            opts (cond-> {:width 60 :slot 1 :async? true
                          :post-elisp processes-highlight-elisp}
                   (external-hud-enabled?)
                   (assoc :no-display true))]
        (blackboard! "*processes*" content opts))
      (catch Throwable _ nil))))

(def ^:private processes-coalesce-ms 1000)

(defonce ^:private !process-projection (atom {:scheduled? false}))

(defn request-project-processes!
  "Ask for a *processes* projection without doing it on the caller's thread.
   Requests made within `processes-coalesce-ms` of each other produce one
   projection, built from ENTRIES-FN called when it runs, so it shows the
   latest registry.  The CYDER registry watch calls this on every change, and
   each running job's watcher touches the registry twice a second: formatting
   ~550 processes per touch cost about 8 cores with 45 jobs running
   (2027-01-02).  Now the cost is at most one projection per interval."
  [entries-fn]
  (let [[old _] (swap-vals! !process-projection assoc :scheduled? true)]
    (when-not (:scheduled? old)
      (future
        (try
          (Thread/sleep processes-coalesce-ms)
          ;; Clear the flag before reading, so a change during the projection
          ;; schedules another one rather than being lost.
          (swap! !process-projection assoc :scheduled? false)
          (project-processes! (entries-fn))
          (catch Throwable _
            (swap! !process-projection assoc :scheduled? false)))))
    nil))

;; =============================================================================
;; Evidence emission — blackboard "commits"
;; =============================================================================

(defn- emit-blackboard-evidence!
  "Record a blackboard snapshot as evidence. Fire-and-forget — never throws."
  [peripheral-id state content]
  (when-let [store (:evidence-store state)]
    (try
      (boundary/append! store
                      {:evidence/id (str "e-bb-" (UUID/randomUUID))
                       :evidence/subject {:ref/type :peripheral
                                          :ref/id (name peripheral-id)}
                       :evidence/type :coordination
                       :evidence/claim-type :observation
                       :evidence/author (or (:author state) (str (name peripheral-id) "-blackboard"))
                       :evidence/at (str (java.time.Instant/now))
                       :evidence/body {:blackboard (name peripheral-id)
                                       :content content
                                       :session-id (:session-id state)
                                       :step-count (:step-count state)}
                       :evidence/tags [:blackboard (keyword (name peripheral-id))]
                       :evidence/session-id (:session-id state)})
      (catch Throwable _
        nil))))

;; =============================================================================
;; Projection helper — call from step dispatch
;; =============================================================================

(defn project!
  "Project the current peripheral state to the blackboard.

   Called after each step. Renders the peripheral's state via its adaptor,
   then writes to a buffer named after the peripheral. Also emits an
   evidence entry tagged :blackboard — the permanent record.

   No-op when *enabled* is false (tests, non-interactive contexts).
   Never throws — rendering and projection errors are swallowed.
   Returns nil (projection is fire-and-forget)."
  ([peripheral-id state]
   (project! peripheral-id state {}))
  ([peripheral-id state opts]
   (when *enabled*
     (try
       (when-let [content (render-blackboard peripheral-id state)]
         (let [buf-name (str "*" (name peripheral-id) "*")
               opts (merge {:async? true} opts)]
           ;; Problem cycles are independently inspectable and must not contend
           ;; with the APM campaign's authoritative singleton `*problem*`.
           (when (and (= :problem peripheral-id) (problem-cycle-id state))
             (blackboard!
              (str "*problem: " (or (:problem-id state) "unknown") "-"
                   (short-cycle-id (problem-cycle-id state)) "*")
              content opts))
           (when-not (= :problem peripheral-id)
             (blackboard! buf-name content opts))
           (emit-blackboard-evidence! peripheral-id state content)
           nil))
       (catch Throwable _
         nil)))))
