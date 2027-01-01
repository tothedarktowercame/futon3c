;;; claude-repl.el --- Chat with Claude via futon3c API -*- lexical-binding: t; -*-

;; Author: Claude + Joe
;; Description: Emacs chat buffer backed by futon3c's /api/alpha/invoke endpoint.
;; Asynchronous: type, RET, Claude responds without blocking Emacs UI.
;; Routes through the agent registry — same invoke-fn as IRC.
;; Logs every turn to the evidence landscape (same pattern as codex-repl.el).
;;
;; Usage:
;;   (load "/home/joe/code/futon3c/emacs/agent-chat.el")
;;   (load "/home/joe/code/futon3c/emacs/claude-repl.el")
;;   M-x claude-repl

(require 'cl-lib)
(require 'json)
(require 'url)
(require 'futon-url)
(require 'agent-chat)
(require 'agent-chat-invariants)
(load (expand-file-name "futon3c-blackboard.el"
                        (file-name-directory (or load-file-name (buffer-file-name))))
      nil t)

;;; Configuration

(defgroup claude-repl nil
  "Chat with Claude via futon3c API."
  :group 'agent-chat)

(defcustom claude-repl-api-url agent-chat-agency-base-url
  "Base URL for the futon3c API server."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-buffer-name "*claude-repl*"
  "Buffer name used for this Claude REPL instance."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-agent-id "claude-1"
  "Agent ID to invoke via the API."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-session-file "/tmp/futon-session-id"
  "File storing Claude session ID (shared with IRC relay)."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-evidence-url
  (or (getenv "FUTON3C_EVIDENCE_URL")
      (when-let* ((base (getenv "FUTON3C_EVIDENCE_BASE")))
        (format "%s/api/alpha/evidence" (string-remove-suffix "/" base)))
      (format "%s/api/alpha/evidence"
              (string-remove-suffix "/" agent-chat-agency-base-url)))
  "Evidence API endpoint for logging chat turns."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-evidence-log-turns t
  "When non-nil, log user/assistant turns into the evidence API."
  :type 'boolean
  :group 'claude-repl)

(defcustom claude-repl-evidence-timeout 1
  "Timeout in seconds for evidence API requests."
  :type 'number
  :group 'claude-repl)

(defcustom claude-repl-stream-max-time 21600
  "Seconds before the invoke stream's curl gives up, or nil for no limit.
The agent's turn runs on regardless; only this buffer stops hearing it.  The
old 3660-second literal detached claude-7 from a healthy parked/resumed turn
on 2026-11-16.  This matches the supervised-turn allowance in codex-repl."
  :type '(choice (const :tag "No limit" nil) number)
  :group 'claude-repl)

(defcustom claude-repl-drawbridge-url "http://localhost:6768"
  "Drawbridge REPL URL used as a fallback for session reset."
  :type 'string
  :group 'claude-repl)

(defcustom claude-repl-drawbridge-token nil
  "Admin token for Drawbridge REPL.
If nil, reads from .admintoken in the project root at first use."
  :type '(choice (const nil) string)
  :group 'claude-repl)

(defcustom claude-repl-cost-large-context-tokens 200000
  "Context size above which a cold session merits lifecycle advice.
The advice remains informational: the REPL never compacts or resets a session
automatically."
  :type 'integer
  :group 'claude-repl)

(defcustom claude-repl-claude-projects-directory
  (expand-file-name "~/.claude/projects")
  "Directory containing Claude Code session JSONL files."
  :type 'directory
  :group 'claude-repl)

;;; Face (Claude-specific; shared faces are in agent-chat)

(defface claude-repl-claude-face
  '((t :foreground "#8be9fd" :weight bold))
  "Face for Claude."
  :group 'claude-repl)

;;; Workspace detection

(defun claude-repl--workspace ()
  "Return the daemon name if running inside a named daemon, else nil."
  (let ((d (daemonp)))
    (when (stringp d) d)))

;;; Internal state

(defvar-local claude-repl--last-evidence-id nil
  "Last evidence entry ID, used for in-reply-to chaining.")
(defvar-local claude-repl--evidence-session-id nil
  "Session ID associated with `claude-repl--last-evidence-id'.")
(defvar-local claude-repl--last-emitted-session-id nil
  "Last session ID for which a session-start evidence entry was emitted.")
(defvar-local claude-repl--registry-model nil
  "Model read from this agent's registry metadata at attach time.")

;;; Cost awareness

(defun claude-repl--cost-state (context-tokens age-seconds)
  "Estimate input-side cost state for CONTEXT-TOKENS at AGE-SECONDS.
Prices use the Opus 5 list input rate recorded in README-costs.md: a warm
1-hour cache read is $0.50/MTok and a cold 1-hour cache write is $10/MTok.
Output and new prompt tokens are deliberately excluded."
  (let* ((cold (>= age-seconds 3600))
         (rate (if cold 10.0 0.5))
         (cost (* (/ (float context-tokens) 1000000.0) rate))
         (large (>= context-tokens claude-repl-cost-large-context-tokens))
         (advice
          (cond
           ((and cold large)
            "new session if a durable handoff exists; compact if continuing for several turns")
           (cold "continue; compact only if several turns remain")
           (t "continue while the cache is warm"))))
    (list :state (if cold 'cold 'warm)
          :context-tokens context-tokens
          :age-seconds age-seconds
          :next-input-cost cost
          :advice advice)))

(defun claude-repl--session-jsonl (session-id)
  "Return the local Claude JSONL path for SESSION-ID, or nil."
  (when (and session-id
             (file-directory-p claude-repl-claude-projects-directory))
    (car (directory-files-recursively
          claude-repl-claude-projects-directory
          (concat "\\/" (regexp-quote session-id) "\\.jsonl\\'") nil))))

(defun claude-repl--latest-usage-record (path)
  "Return the latest timestamped usage record in JSONL PATH.
Only the final 1 MiB is read, keeping this operation bounded for long-lived
sessions."
  (when (and path (file-readable-p path))
    (with-temp-buffer
      (let* ((size (file-attribute-size (file-attributes path)))
             (start (max 0 (- size (* 1024 1024)))))
        (insert-file-contents path nil start nil)
        (goto-char (point-max))
        (catch 'found
          (while (= (forward-line -1) 0)
            (let ((line (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
              (unless (string-empty-p line)
                (condition-case nil
                    (let* ((record (json-parse-string line :object-type 'alist
                                                       :null-object nil
                                                       :false-object nil))
                           (message (alist-get 'message record))
                           (usage (and (listp message) (alist-get 'usage message)))
                           (timestamp (alist-get 'timestamp record)))
                      (when (and usage timestamp)
                        (throw 'found (cons timestamp usage))))
                  (error nil)))))
          nil)))))

(defun claude-repl--usage-context-tokens (usage)
  "Return active context tokens represented by Claude USAGE."
  (+ (or (alist-get 'input_tokens usage) 0)
     (or (alist-get 'cache_read_input_tokens usage) 0)
     (or (alist-get 'cache_creation_input_tokens usage) 0)))

(defun claude-repl-cost-status ()
  "Report the marginal input-side cost of the next turn in this REPL."
  (interactive)
  (let* ((sid (or agent-chat--session-id (claude-repl--resolve-session-id)))
         (path (claude-repl--session-jsonl sid))
         (record (claude-repl--latest-usage-record path)))
    (unless sid
      (user-error "No Claude session is attached to this REPL"))
    (unless path
      (user-error "No local Claude JSONL found for session %s" sid))
    (unless record
      (user-error "No usage record found in %s" path))
    (let* ((timestamp (car record))
           (usage (cdr record))
           (age (max 0 (- (float-time) (float-time (date-to-time timestamp)))))
           (estimate (claude-repl--cost-state
                      (claude-repl--usage-context-tokens usage) age))
           (text (format "Claude cost: %s, %.0fk context, age %.0fm; next cached-input side ~ $%.2f (list rate, output excluded); %s"
                         (upcase (symbol-name (plist-get estimate :state)))
                         (/ (plist-get estimate :context-tokens) 1000.0)
                         (/ age 60.0)
                         (plist-get estimate :next-input-cost)
                         (plist-get estimate :advice))))
      (message "%s" text)
      text)))

;;; Frame state

(defcustom claude-repl-frame-store-file
  (expand-file-name
   "futon3c/claude-repl.sqlite3"
   (or (getenv "XDG_STATE_HOME")
       (expand-file-name "~/.local/state")))
  "SQLite store used for Claude REPL session/frame metadata."
  :type 'file
  :group 'claude-repl)

(defvar-local claude-repl--frame-table nil
  "Hash table of frame-id -> frame plist for the current REPL buffer.")

(defvar-local claude-repl--frame-order nil
  "Chronological list of frame ids for the current REPL buffer.")

(defvar-local claude-repl--frame-counter 0
  "Monotonic counter used to allocate local Claude frame ids.")

(defvar-local claude-repl--current-frame-id nil
  "Frame id currently receiving live stream events, if any.")

(defvar-local claude-repl--last-frame-id nil
  "Most recent completed or updated frame id.")

(defvar-local claude-repl--store-session-key nil
  "SQLite session key for the current Claude REPL buffer.")

(defvar-local claude-repl--pending-tool-uses nil
  "Alist of tool-use-id -> detail for unresolved tool calls in the current turn.")

(put 'claude-repl--store-session-key 'permanent-local t)

(defvar claude-repl--frame-db nil
  "Global SQLite handle for Claude frame/session storage.")

(defun claude-repl--store-db ()
  "Return initialized SQLite handle for Claude frame/session storage."
  (unless (sqlite-available-p)
    (error "Emacs sqlite support is unavailable"))
  (unless claude-repl--frame-db
    (let ((db-dir (file-name-directory claude-repl-frame-store-file)))
      (when db-dir
        (make-directory db-dir t))
      (setq claude-repl--frame-db (sqlite-open claude-repl-frame-store-file))
      (condition-case nil
          (sqlite-execute claude-repl--frame-db "PRAGMA journal_mode=WAL")
        (error nil))
      (sqlite-execute
       claude-repl--frame-db
       "CREATE TABLE IF NOT EXISTS sessions (
          session_key TEXT PRIMARY KEY,
          created_at TEXT NOT NULL,
          mode TEXT,
          agent_id TEXT,
          transport TEXT,
          session_id TEXT,
          cwd0 TEXT,
          agency_base TEXT,
          evidence_base TEXT,
          metadata_json TEXT
        )")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE TABLE IF NOT EXISTS frames (
          session_key TEXT NOT NULL,
          frame_id TEXT NOT NULL,
          ordinal INTEGER NOT NULL,
          kind TEXT NOT NULL,
          origin TEXT,
          status TEXT,
          started_at TEXT,
          finished_at TEXT,
          updated_at TEXT,
          session_id TEXT,
          cwd TEXT,
          prompt TEXT,
          prompt_preview TEXT,
          assistant_text TEXT,
          tool_event_count INTEGER DEFAULT 0,
          event_count INTEGER DEFAULT 0,
          artifact_count INTEGER DEFAULT 0,
          metadata_json TEXT,
          PRIMARY KEY (session_key, frame_id)
        )")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE TABLE IF NOT EXISTS frame_events (
          session_key TEXT NOT NULL,
          frame_id TEXT NOT NULL,
          ordinal INTEGER NOT NULL,
          at TEXT,
          type TEXT,
          summary TEXT,
          payload_json TEXT
        )")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE TABLE IF NOT EXISTS frame_artifacts (
          session_key TEXT NOT NULL,
          frame_id TEXT NOT NULL,
          ordinal INTEGER NOT NULL,
          kind TEXT,
          label TEXT,
          lang TEXT,
          source TEXT,
          content TEXT
        )")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE INDEX IF NOT EXISTS idx_frames_session_ordinal
          ON frames(session_key, ordinal)")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE INDEX IF NOT EXISTS idx_frame_events_frame
          ON frame_events(session_key, frame_id, ordinal)")
      (sqlite-execute
       claude-repl--frame-db
       "CREATE INDEX IF NOT EXISTS idx_frame_artifacts_frame
          ON frame_artifacts(session_key, frame_id, ordinal)")))
  claude-repl--frame-db)

(defun claude-repl--store-time (time-value)
  "Encode TIME-VALUE as an ISO-like string for SQLite."
  (when time-value
    (format-time-string "%Y-%m-%dT%H:%M:%S%z" time-value)))

(defun claude-repl--json-encodable (value)
  "Return VALUE converted to a form acceptable to `json-serialize'."
  (cond
   ((hash-table-p value) value)
   ((and (listp value) (consp value) (consp (car value)))
    (let ((obj (make-hash-table :test 'equal)))
      (dolist (entry value obj)
        (puthash (format "%s" (car entry))
                 (claude-repl--json-encodable (cdr entry))
                 obj))))
   ((listp value)
    (mapcar #'claude-repl--json-encodable value))
   ((vectorp value)
    (apply #'vector (mapcar #'claude-repl--json-encodable value)))
   (t value)))

(defun claude-repl--json-encode-value (value)
  "Encode VALUE as JSON string, or nil when VALUE is empty."
  (when value
    (json-serialize (claude-repl--json-encodable value))))

(defun claude-repl--session-key ()
  "Return or allocate the SQLite session key for the current buffer."
  (or claude-repl--store-session-key
      (setq claude-repl--store-session-key
            (format "claude-session-%s-%06d"
                    (format-time-string "%Y%m%dT%H%M%S")
                    (random 1000000)))))

(defun claude-repl--store-upsert-session ()
  "Upsert the current buffer's session row into SQLite."
  (condition-case nil
      (let ((db (claude-repl--store-db))
            (session-key (claude-repl--session-key)))
        (sqlite-execute
         db
         "INSERT OR REPLACE INTO sessions
          (session_key, created_at, mode, agent_id, transport,
           session_id, cwd0, agency_base, evidence_base, metadata_json)
          VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
         (list session-key
               (claude-repl--store-time (current-time))
               "repl"
               claude-repl-agent-id
               "agency"
               agent-chat--session-id
               default-directory
               (string-remove-suffix "/" claude-repl-api-url)
               claude-repl-evidence-url
               (claude-repl--json-encode-value
                `(("buffer_name" . ,(buffer-name))
                  ("agent_id" . ,claude-repl-agent-id)
                  ("campaign_id" . ,(agent-chat-normalize-campaign-id
                                      agent-chat--campaign-id))
                  ("mission_id" . ,(agent-chat-normalize-mission-id
                                     agent-chat--mission-id))
                  ("excursion_id" . ,(agent-chat-normalize-excursion-id
                                       agent-chat--excursion-id))
                  ("working_directory" . ,default-directory))))))
    (error nil)))

(defun claude-repl--store-upsert-frame (frame)
  "Persist FRAME plist into SQLite."
  (condition-case nil
      (sqlite-execute
       (claude-repl--store-db)
       "INSERT OR REPLACE INTO frames
        (session_key, frame_id, ordinal, kind, origin, status,
         started_at, finished_at, updated_at, session_id, cwd,
         prompt, prompt_preview, assistant_text,
         tool_event_count, event_count, artifact_count, metadata_json)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
       (list (claude-repl--session-key)
             (plist-get frame :frame/id)
             (or (plist-get frame :frame/index) 0)
             (symbol-name (or (plist-get frame :frame/kind) 'claude-turn))
             (format "%s" (or (plist-get frame :frame/origin) "repl"))
             (format "%s" (or (plist-get frame :status) "unknown"))
             (claude-repl--store-time (plist-get frame :started-at))
             (claude-repl--store-time (plist-get frame :finished-at))
             (claude-repl--store-time (or (plist-get frame :updated-at)
                                          (plist-get frame :started-at)))
             (plist-get frame :session-id)
             (plist-get frame :cwd)
             (plist-get frame :prompt)
             (plist-get frame :prompt-preview)
             (plist-get frame :assistant-text)
             (or (plist-get frame :tool-event-count) 0)
             (length (plist-get frame :events))
             (length (plist-get frame :artifacts))
             (claude-repl--json-encode-value (plist-get frame :metadata))))
    (error nil)))

(defun claude-repl--store-insert-event (frame-id ordinal event)
  "Persist EVENT for FRAME-ID with ORDINAL."
  (condition-case nil
      (sqlite-execute
       (claude-repl--store-db)
       "INSERT INTO frame_events
        (session_key, frame_id, ordinal, at, type, summary, payload_json)
        VALUES (?, ?, ?, ?, ?, ?, ?)"
       (list (claude-repl--session-key)
             frame-id
             ordinal
             (claude-repl--store-time (plist-get event :at))
             (plist-get event :type)
             (plist-get event :summary)
             (claude-repl--json-encode-value (plist-get event :payload))))
    (error nil)))

(defun claude-repl--store-select-rows (sql params)
  "Run SQLite SELECT SQL with PARAMS and return rows."
  (sqlite-select (claude-repl--store-db) sql params))

;;; Frame lifecycle

(defun claude-repl--alloc-frame-id ()
  "Allocate the next frame id for the current buffer."
  (cl-incf claude-repl--frame-counter)
  (format "claude-turn-%d" claude-repl--frame-counter))

(defun claude-repl--ensure-frame-table ()
  "Ensure the frame table exists for this buffer."
  (unless claude-repl--frame-table
    (setq claude-repl--frame-table (make-hash-table :test 'equal))))

(defun claude-repl--open-frame (prompt)
  "Open a new frame for a user turn with PROMPT. Returns frame-id."
  (claude-repl--ensure-frame-table)
  (let* ((frame-id (claude-repl--alloc-frame-id))
         (frame (list :frame/id frame-id
                      :frame/index claude-repl--frame-counter
                      :frame/kind 'claude-turn
                      :frame/origin "repl"
                      :status "streaming"
                      :started-at (current-time)
                      :session-id agent-chat--session-id
                      :campaign-id (agent-chat-normalize-campaign-id
                                    agent-chat--campaign-id)
                      :mission-id (agent-chat-normalize-mission-id
                                   agent-chat--mission-id)
                      :excursion-id (agent-chat-normalize-excursion-id
                                     agent-chat--excursion-id)
                      :cwd default-directory
                      :prompt prompt
                      :prompt-preview (truncate-string-to-width prompt 200)
                      :assistant-text ""
                      :events nil
                      :artifacts nil
                      :tool-event-count 0)))
    (puthash frame-id frame claude-repl--frame-table)
    (push frame-id claude-repl--frame-order)
    (setq claude-repl--current-frame-id frame-id)
    (claude-repl--store-upsert-frame frame)
    frame-id))

(defun claude-repl--frame-add-event (type summary &optional payload)
  "Add an event to the current frame."
  (when-let* ((fid claude-repl--current-frame-id))
    (claude-repl--ensure-frame-table)
    (when-let* ((frame (gethash fid claude-repl--frame-table)))
      (let* ((events (plist-get frame :events))
             (ordinal (length events))
             (event (list :at (current-time) :type type
                          :summary summary :payload payload)))
        (plist-put frame :events (append events (list event)))
        (when (string-prefix-p "tool" type)
          (plist-put frame :tool-event-count
                     (1+ (or (plist-get frame :tool-event-count) 0))))
        (plist-put frame :updated-at (current-time))
        (puthash fid frame claude-repl--frame-table)
        (claude-repl--store-insert-event fid ordinal event)))))

(defun claude-repl--frame-append-text (text)
  "Append TEXT to the current frame's assistant-text."
  (when-let* ((fid claude-repl--current-frame-id))
    (claude-repl--ensure-frame-table)
    (when-let* ((frame (gethash fid claude-repl--frame-table)))
      (plist-put frame :assistant-text
                 (concat (or (plist-get frame :assistant-text) "") text))
      (puthash fid frame claude-repl--frame-table))))

(defun claude-repl--close-frame (&optional status)
  "Close the current frame with STATUS."
  (when-let* ((fid claude-repl--current-frame-id))
    (claude-repl--ensure-frame-table)
    (when-let* ((frame (gethash fid claude-repl--frame-table)))
      (plist-put frame :status (or status "done"))
      (plist-put frame :finished-at (current-time))
      (plist-put frame :updated-at (current-time))
      (puthash fid frame claude-repl--frame-table)
      (claude-repl--store-upsert-frame frame)
      (setq claude-repl--last-frame-id fid)
      (setq claude-repl--current-frame-id nil)
      (setq claude-repl--pending-tool-uses nil)
      (claude-repl--evict-closed-frames))))

(defvar claude-repl-frames-kept 4
  "Closed frames kept in memory per REPL buffer; older ones live in SQLite.
Each frame holds the turn's full assistant text and events, which the store
already has.  Kept for every turn, they were about 110 MB of live heap across
Joe's REPL buffers and lengthened every GC pause (2027-01-01).")

(defun claude-repl--evict-closed-frames ()
  "Drop closed frames beyond the newest `claude-repl-frames-kept'."
  (when (hash-table-p claude-repl--frame-table)
    (let ((kept 0))
      (dolist (fid claude-repl--frame-order)   ; newest first
        (unless (equal fid claude-repl--current-frame-id)
          (when-let* ((frame (gethash fid claude-repl--frame-table)))
            (when (plist-get frame :finished-at)
              (if (< kept claude-repl-frames-kept)
                  (cl-incf kept)
                (remhash fid claude-repl--frame-table)))))))))

(defun claude-repl--get-frame (frame-id)
  "Return frame plist for FRAME-ID, or nil."
  (when claude-repl--frame-table
    (gethash frame-id claude-repl--frame-table)))

;;; Auto-registration

(defun claude-repl--claude-agent-id-p (agent-id)
  "Non-nil if AGENT-ID names a Claude agent, plain or site-qualified.
Matches claude-1, lon-claude-1, chi-claude-1 — so federated remote
claudes are first-class in the REPL picker, idle-finder and recents."
  (and (stringp agent-id)
       (string-match-p "\\`\\(?:[a-z0-9]+-\\)?claude-" agent-id)))

(defun claude-repl--find-idle-agent ()
  "Find an existing idle claude agent from the registry.
Workspace-aware: prefers agents whose emacs-socket matches this
workspace. Never steals an agent bound to a different workspace.
Falls back to unbound idle agents, then returns nil."
  (let* ((my-socket (or (claude-repl--workspace)
                        (and (boundp 'server-name) server-name)))
         (url (concat claude-repl-api-url "/api/alpha/agents"))
         (result (with-temp-buffer
                   (let ((exit (call-process "curl" nil t nil
                                             "-sS" "--max-time" "5" url)))
                     (when (= exit 0)
                       (goto-char (point-min))
                       (condition-case nil
                           (json-parse-buffer :object-type 'alist)
                         (error nil)))))))
    (when-let* ((agents-val (alist-get 'agents result)))
      (let* ((entries (cond
                       ((hash-table-p agents-val)
                        (let (pairs)
                          (maphash (lambda (k v) (push (cons (symbol-name k) v) pairs))
                                   agents-val)
                          pairs))
                       ((listp agents-val)
                        (mapcar (lambda (pair)
                                  (cons (symbol-name (car pair)) (cdr pair)))
                                agents-val))))
             ;; Filter to idle claude agents
             (claude-entries
              (seq-filter
               (lambda (pair)
                 (and (claude-repl--claude-agent-id-p (car pair))
                      (let ((status (alist-get 'status (cdr pair))))
                        (or (null status)
                            (equal status "idle")))))
               entries))
             ;; Partition by socket affinity
             (agent-socket (lambda (pair)
                             (let ((meta (alist-get 'metadata (cdr pair))))
                               (cond
                                ((hash-table-p meta) (gethash "emacs-socket" meta))
                                ((listp meta) (or (alist-get 'emacs-socket meta)
                                                  (alist-get 'emacs_socket meta)))))))
             ;; 1. Agents bound to MY workspace (best match)
             (mine (seq-filter
                    (lambda (pair)
                      (equal (funcall agent-socket pair) my-socket))
                    claude-entries))
             ;; 2. Unbound agents (no emacs-socket set)
             (unbound (seq-filter
                       (lambda (pair)
                         (null (funcall agent-socket pair)))
                       claude-entries))
             ;; Never consider agents bound to OTHER workspaces
             (candidates (or mine unbound))
             (sorted (sort candidates
                           (lambda (a b)
                             (string< (car a) (car b))))))
        (when sorted (caar sorted))))))

(defun claude-repl--rebind-socket (agent-id socket-name)
  "Rebind AGENT-ID's invoke-fn to use SOCKET-NAME for blackboard calls."
  (when socket-name
    (let* ((url (format "%s/api/alpha/agents/%s/rebind"
                        claude-repl-api-url agent-id))
           (json-body (json-serialize `(:emacs-socket ,socket-name))))
      (with-temp-buffer
        (call-process "curl" nil t nil
                      "-sS" "--max-time" "5"
                      "-X" "POST"
                      "-H" "Content-Type: application/json"
                      "-d" json-body url)))))

(defun claude-repl--read-session-id-file (&optional session-file)
  "Return trimmed session id from SESSION-FILE, or nil."
  (let ((sf (or session-file claude-repl-session-file)))
    (when (and sf (file-exists-p sf))
      (let ((sid (string-trim
                  (with-temp-buffer
                    (insert-file-contents-literally sf)
                    (buffer-string)))))
        (unless (string-empty-p sid) sid)))))

(defun claude-repl-find-buffer-by-session-id (session-id)
  "Return the first live Claude REPL buffer whose active session is SESSION-ID."
  (when (and (stringp session-id) (not (string-empty-p session-id)))
    (cl-find-if
     (lambda (buf)
       (and (buffer-live-p buf)
            (with-current-buffer buf
              (and (eq major-mode 'claude-repl-mode)
                   (equal agent-chat--session-id session-id)))))
     (buffer-list))))

(defun claude-repl-find-buffer-by-agent-id (agent-id)
  "Return the first live Claude REPL buffer bound to AGENT-ID."
  (when (and (stringp agent-id) (not (string-empty-p agent-id)))
    (cl-find-if
     (lambda (buf)
       (and (buffer-live-p buf)
            (with-current-buffer buf
              (and (eq major-mode 'claude-repl-mode)
                   (equal claude-repl-agent-id agent-id)))))
     (buffer-list))))

(defun claude-repl--sqlite-column (row index)
  "Return column INDEX from sqlite ROW."
  (cond
   ((vectorp row) (aref row index))
   ((listp row) (nth index row))
   (t nil)))

(defun claude-repl--recent-agent-ids ()
  "Return recently seen Claude agent ids from the local SQLite store."
  (condition-case nil
      (let ((rows (claude-repl--store-select-rows
                   "SELECT agent_id, MAX(created_at) AS last_seen
                    FROM sessions
                    WHERE agent_id LIKE 'claude-%'
                    GROUP BY agent_id
                    ORDER BY last_seen DESC"
                   nil)))
        (cl-loop for row in rows
                 for agent-id = (claude-repl--sqlite-column row 0)
                 when (and (stringp agent-id)
                           (not (string-empty-p agent-id)))
                 collect agent-id))
    (error nil)))

(defun claude-repl--restore-agent (&optional agent-id session-file)
  "Restore AGENT-ID into the live futon3c registry, preserving identity."
  (let* ((resolved-agent-id (or agent-id claude-repl-agent-id))
         (resolved-session-file (or session-file claude-repl-session-file))
         (socket-name (or (claude-repl--workspace)
                          (and (boundp 'server-name) server-name)))
         (session-id (or (claude-repl--read-session-id-file resolved-session-file)
                         agent-chat--session-id))
         (url (concat (string-remove-suffix "/" claude-repl-api-url)
                      "/api/alpha/agents/restore"))
         (payload `((agent-id . ,resolved-agent-id)
                    (type . "claude")
                    (session-id . ,session-id)
                    (campaign-id . ,(agent-chat-normalize-campaign-id
                                     agent-chat--campaign-id))
                    (mission-id . ,(agent-chat-normalize-mission-id
                                    agent-chat--mission-id))
                    (excursion-id . ,(agent-chat-normalize-excursion-id
                                      agent-chat--excursion-id))
                    (cwd . ,default-directory)
                    (session-file . ,resolved-session-file)
                    (emacs-socket . ,socket-name)))
         (response (agent-chat-evidence-request-json "POST" url 10 payload))
         (status (plist-get response :status))
         (parsed (plist-get response :json)))
    (when (and (integerp status) (<= 200 status) (< status 300))
      (when session-id
        (agent-chat-update-session-id session-id))
      (when (stringp resolved-agent-id)
        (setq-local claude-repl-agent-id resolved-agent-id))
      (when (stringp resolved-session-file)
        (setq-local claude-repl-session-file resolved-session-file))
      parsed)))

(defun claude-repl--auto-register ()
  "Find or register a Claude agent on the futon3c server.
First tries to reuse an existing idle claude agent (preserving identity).
Only creates a new one via POST /agents/auto if none are idle.
In both cases, rebinds the agent's socket to this Emacs daemon."
  (let* ((socket-name (or (claude-repl--workspace)
                          (and (boundp 'server-name) server-name)))
         (agent-id
          (or
           ;; First: reuse an existing idle agent
           (claude-repl--find-idle-agent)
           ;; Second: register a new one
           (let* ((url (concat claude-repl-api-url "/api/alpha/agents/auto"))
                  (campaign-id (agent-chat-normalize-campaign-id
                                agent-chat--campaign-id))
                  (mission-id (agent-chat-normalize-mission-id
                               agent-chat--mission-id))
                  (excursion-id (agent-chat-normalize-excursion-id
                                 agent-chat--excursion-id))
                  (json-body (json-serialize
                              (append '(:type "claude")
                                      (when socket-name
                                        `(:emacs-socket ,socket-name))
                                      (when campaign-id
                                        `(:campaign-id ,campaign-id))
                                      (when mission-id
                                        `(:mission-id ,mission-id))
                                      (when excursion-id
                                        `(:excursion-id ,excursion-id)))))
                  (result (with-temp-buffer
                            (let ((exit (call-process "curl" nil t nil
                                                      "-sS" "--max-time" "5"
                                                      "-H" "Content-Type: application/json"
                                                      "-d" json-body url)))
                              (when (= exit 0)
                                (goto-char (point-min))
                                (condition-case nil
                                    (json-parse-buffer :object-type 'alist)
                                  (error nil)))))))
             (when (and result (alist-get 'ok result))
               (alist-get 'agent-id result))))))
    (when (and (stringp agent-id) (not (string-empty-p agent-id)))
      ;; Rebind socket so blackboard targets this Emacs daemon
      (claude-repl--rebind-socket agent-id socket-name)
      (setq-local claude-repl-agent-id agent-id)
      (setq-local claude-repl-session-file
                  (format "/tmp/futon-session-id-%s" agent-id))
      ;; Update displayed session from the agent's session file.
      ;; Capture path before with-temp-buffer (which loses buffer-local binding).
      (let ((sf claude-repl-session-file))
        (when (and (file-exists-p sf)
                   (fboundp 'agent-chat-update-session-id))
          (when-let* ((sid (claude-repl--read-session-id-file sf)))
            (agent-chat-update-session-id sid))))
      (message "claude-repl: registered as %s (socket: %s)" agent-id
               (or socket-name "default"))
      agent-id)))

(defun claude-repl--re-register-current ()
  "Re-register this buffer's current agent-id with the server.
Unlike `claude-repl--auto-register', this never discovers a different
agent — it rebinds the socket for the SAME identity, preserving
session isolation between buffers."
  (let ((agent-id claude-repl-agent-id))
    (when (and (stringp agent-id) (not (string-empty-p agent-id)))
      (when (claude-repl--restore-agent agent-id claude-repl-session-file)
        agent-id))))

;;; Evidence logging

(defun claude-repl--emit-session-start-evidence! (sid)
  "Emit a lightweight session-start evidence entry for SID."
  (agent-chat-emit-session-start-evidence!
   claude-repl-evidence-url
   claude-repl-evidence-timeout
   sid
   'claude-repl--evidence-session-id
   'claude-repl--last-evidence-id
   'claude-repl--last-emitted-session-id
   "claude-repl"
   '("claude" "session-start" "chat"))
  ;; The first user turn is composed before Claude mints a session id.
  ;; Flush it now so session timelines keep a complete user/assistant pair.
  (when-let* ((pending (agent-chat-consume-pending-user-turn)))
    (claude-repl--emit-user-turn-evidence! pending)))

(defun claude-repl--emit-turn-evidence! (role text &optional body-fields forced-id)
  "Emit a turn evidence event for ROLE (\"user\" or \"assistant\") and TEXT."
  (let ((logged? (and claude-repl-evidence-log-turns
                      (agent-chat-evidence-enabled-p claude-repl-evidence-url)))
        evidence-id)
    (setq evidence-id
          (agent-chat-emit-turn-evidence!
           claude-repl-evidence-url
           claude-repl-evidence-timeout
           claude-repl-evidence-log-turns
           agent-chat--session-id
           role
           text
           claude-repl-agent-id
           "emacs-claude-repl"
           '("claude" "chat" "turn")
           'claude-repl--evidence-session-id
           'claude-repl--last-evidence-id
           body-fields
           forced-id))
    (when logged?
      (agent-chat-note-turn-recorded))
    evidence-id))

(defun claude-repl--emit-user-turn-evidence! (text)
  "Emit evidence for user TEXT."
  (if (and (stringp agent-chat--session-id)
           (not (string-empty-p agent-chat--session-id)))
      (progn
        ;; An operator turn starts a new unified turn: in a park chain the
        ;; previous one may never reach a final segment.
        (when (or (equal "operator" (plist-get agent-turn-origin-current :kind))
                  (equal "joe" (plist-get agent-turn-origin-current :actor)))
          (setq agent-chat--unified-turn-id nil
                agent-chat--segment-index 0
                agent-chat--unified-segments nil))
        (claude-repl--emit-turn-evidence! "user" text))
    (agent-chat-stage-pending-user-turn text)))

(defun claude-repl--emit-assistant-turn-evidence! (text)
  "Emit a single, final assistant segment for callback-based responses."
  (claude-repl--emit-assistant-segment-evidence! text t))

(defun claude-repl--new-evidence-id ()
  "Allocate the stable id needed in a segment's own body before posting it."
  (cadr (agent-chat-evidence--ensure-id nil)))

(defun claude-repl--emit-assistant-segment-evidence! (text final)
  "Emit TEXT immediately as one assistant segment.
FINAL says this segment ends the unified turn.  The final row also carries the
blank-line-joined text for consumers which operate on the whole turn."
  (let* ((evidence-id (claude-repl--new-evidence-id))
         (unified-id (or agent-chat--unified-turn-id evidence-id))
         (index (or agent-chat--segment-index 0))
         (segments (append agent-chat--unified-segments (list (or text ""))))
         (unified-text (string-join segments "\n\n"))
         (body-fields `((unified-turn-id . ,unified-id)
                        (segment-index . ,index)
                        (segment-final . ,(if final t :json-false))
                        ,@(when final `((unified-text . ,unified-text)))))
         (written (claude-repl--emit-turn-evidence!
                   "assistant" text body-fields evidence-id)))
    (when written
      (setq agent-chat--unified-turn-id unified-id
            agent-chat--segment-index (1+ index)
            agent-chat--unified-segments segments
            agent-chat--last-assistant-text unified-text)
      (when final
        (setq agent-chat--unified-turn-id nil
              agent-chat--segment-index 0
              agent-chat--unified-segments nil)))
    written))

(defun claude-repl--emit-turn-commits-evidence! ()
  "Emit evidence for commits made during the current Claude turn."
  (agent-chat-emit-turn-commits-evidence!
   claude-repl-evidence-url
   claude-repl-evidence-timeout
   agent-chat--session-id
   claude-repl-agent-id
   "emacs-claude-repl"
   'claude-repl--evidence-session-id
   'claude-repl--last-evidence-id))

;;; Tool overlay popup

(defvar claude-repl--sensor-show-timer nil
  "Idle timer used to debounce tool-overlay popup show.
Cancelled on every sensor fire so rapid cursor traversal across many
tool regions doesn't thrash side-window layout (a single layout
recompute under `display-buffer-in-side-window' / `fit-window-to-buffer'
takes ~40 ms per redisplay; a 650-region scan multiplies that).")

(defun claude-repl--cancel-sensor-show ()
  (when (timerp claude-repl--sensor-show-timer)
    (cancel-timer claude-repl--sensor-show-timer))
  (setq claude-repl--sensor-show-timer nil))

(defun claude-repl--tool-overlay-sensor (window _old-pos action)
  "Cursor sensor for tool overlays. Show popup on enter, hide on leave.
The show is debounced via a short idle timer; rapid cursor traversal
cancels and re-schedules instead of firing a synchronous popup-show
on every redisplay tick."
  (claude-repl--cancel-sensor-show)
  (if (eq action 'entered)
      (setq claude-repl--sensor-show-timer
            (run-with-idle-timer
             0.15 nil
             (lambda ()
               (setq claude-repl--sensor-show-timer nil)
               (when (and (window-live-p window)
                          (eq (current-buffer) (window-buffer window)))
                 (let* ((ovs (overlays-at (point)))
                        (tool-ov (cl-find-if
                                  (lambda (ov)
                                    (overlay-get ov 'agent-chat-tool-details))
                                  ovs))
                        (details (when tool-ov
                                   (overlay-get tool-ov 'agent-chat-tool-details))))
                   (when details
                     (agent-chat-popup-show
                      (claude-repl--format-tool-popup details)
                      "Tool Call")))))))
    (agent-chat-popup-hide)))

(defun claude-repl--format-tool-popup (details)
  "Format tool DETAILS list into popup content."
  (mapconcat
   (lambda (detail)
     (let* ((name (or (alist-get 'name detail) "?"))
            (input (alist-get 'input detail))
            (content (alist-get 'content detail)))
       (concat
        (propertize name 'face 'bold)
        (when input
          (concat
           "\n"
           (claude-repl--format-tool-input-for-popup name input)))
        (when (stringp content)
          (concat
           "\n"
           (propertize "Output:" 'face 'shadow)
           "\n"
           (truncate-string-to-width content 500))))))
   details
   "\n\n"))

(defun claude-repl--format-tool-input-for-popup (tool-name input)
  "Format INPUT alist for popup display, adapted to TOOL-NAME."
  (cond
   ((alist-get 'command input)
    (concat (propertize "$ " 'face 'shadow)
            (alist-get 'command input)))
   ((alist-get 'file_path input)
    (let ((path (alist-get 'file_path input))
          (offset (alist-get 'offset input))
          (limit (alist-get 'limit input)))
      (concat path
              (when (or offset limit)
                (format " [%s%s]"
                        (if offset (format "offset:%s" offset) "")
                        (if limit (format " limit:%s" limit) ""))))))
   ((alist-get 'pattern input)
    (let ((pat (alist-get 'pattern input))
          (path (alist-get 'path input)))
      (concat (propertize "pattern: " 'face 'shadow)
              pat
              (when path (concat "\n" (propertize "in: " 'face 'shadow) path)))))
   ((alist-get 'prompt input)
    (concat (propertize "prompt: " 'face 'shadow)
            (truncate-string-to-width (alist-get 'prompt input) 200)))
   (t
    (let ((pairs nil))
      (dolist (entry input)
        (when (and (consp entry) (stringp (cdr entry)))
          (push (format "%s: %s"
                        (propertize (symbol-name (car entry)) 'face 'shadow)
                        (truncate-string-to-width (cdr entry) 120))
                pairs)))
      (string-join (nreverse pairs) "\n")))))

;;; Tool detail formatting

(defun claude-repl--format-tool-input-preview (input)
  "Return a compact one-line preview of tool INPUT alist."
  (cond
   ((null input) "")
   ;; Bash: show the command
   ((alist-get 'command input)
    (let ((cmd (alist-get 'command input)))
      (truncate-string-to-width cmd 120)))
   ;; Read/Write/Edit: show the file path
   ((alist-get 'file_path input)
    (alist-get 'file_path input))
   ;; Grep/Glob: show the pattern
   ((alist-get 'pattern input)
    (let ((pat (alist-get 'pattern input))
          (path (alist-get 'path input)))
      (if path (format "%s in %s" pat path) pat)))
   ;; Agent: show the prompt preview
   ((alist-get 'prompt input)
    (truncate-string-to-width (alist-get 'prompt input) 100))
   ;; Fallback: first string value
   (t (let ((first-val (cdr (car input))))
        (if (stringp first-val)
            (truncate-string-to-width first-val 100)
          "")))))

(defun claude-repl--format-tool-detail (detail)
  "Format a single tool DETAIL alist as a CLI-style display line."
  (let* ((name (alist-get 'name detail))
         (input (alist-get 'input detail))
         (preview (claude-repl--format-tool-input-preview input)))
    (if (string-empty-p preview)
        (format "[%s]" name)
      (format "[%s] %s" name preview))))

(defun claude-repl--dispatch-clock-id ()
  "Return the most specific buffer clock id for Agency invoke payloads."
  (agent-chat-dispatch-clock-id))

;;; Streaming invoke

(defun claude-repl--new-turn-id ()
  "Return a process-unique id for one REPL request/response stream."
  (format "repl-%s-%s"
          (or claude-repl-agent-id "claude")
          (substring
           (secure-hash 'sha256
                        (format "%s:%s:%s:%s"
                                (float-time) (emacs-pid) (random) (current-time)))
           0 24)))

(defun claude-repl--turn-event-matches-p (expected-turn-id event)
  "Return non-nil when EVENT belongs to EXPECTED-TURN-ID."
  (equal expected-turn-id (alist-get 'turn-id event)))

(defun claude-repl--turn-identity-mode (event)
  "Select identity enforcement from the first EVENT of a response stream.
New servers advertise `turn-id' on `started' and every later event.  A server
from before the turn-identity deployment advertises none; accept that complete
legacy stream during a rolling upgrade instead of withholding every reply."
  (if (alist-get 'turn-id event) 'required 'legacy))

(defun claude-repl--turn-mismatch-marker (expected-turn-id event)
  "Visible marker for EVENT that cannot be attributed to the current prompt."
  (format "[reply for an earlier turn — expected %s, received %s]"
          expected-turn-id (or (alist-get 'turn-id event) "<missing>")))

(defun claude-repl--call-claude-streaming (text callback)
  "Send TEXT to Claude via POST /api/alpha/invoke-stream.
Streams NDJSON events incrementally. Text events are displayed as they
arrive. Tool-use events enter the transcript even before prose. The done event
triggers evidence emission and session-id update.
CALLBACK is called with the final response text on completion."
  (claude-repl--call-claude-streaming-with-retry text callback 0))

(defun claude-repl--call-claude-streaming-with-retry (text callback retry-attempt)
  "Send TEXT to Claude with RETRY-ATTEMPT tracking for agent re-registration."
  (let* ((chat-buffer (current-buffer))
         (turn-id (claude-repl--new-turn-id))
         (url (concat claude-repl-api-url "/api/alpha/invoke-stream"))
         (full-prompt (format "Agent: %s\n\nUser message:\n%s"
                              claude-repl-agent-id text))
         (json-body (json-serialize
                     (append
                      `(:agent-id ,claude-repl-agent-id
                        :prompt ,full-prompt
                        :turn-id ,turn-id
                        :surface "emacs-repl"
                        :caller ,(agent-turn-origin-caller))
                      (when-let ((record-id (and (fboundp 'session-mode--pending-turn-record-id)
                                         (session-mode--pending-turn-record-id))))
                        `(:turn-record-id ,record-id))
                      (when-let* ((clock-id (claude-repl--dispatch-clock-id)))
                        `(:mission-id ,clock-id)))))
         (outbuf (generate-new-buffer " *futon3c-invoke-stream*"))
         (line-buffer "")
         (done-event nil)
         (identity-mismatch nil)
         (turn-identity-mode nil))
    (let ((proc
           (make-process
            :name "futon3c-invoke-stream"
            :buffer outbuf
            :command (append
                      (list "curl" "-N" "-sS")
                      (when claude-repl-stream-max-time
                        (list "--max-time"
                              (number-to-string claude-repl-stream-max-time)))
                      (list "-H" "Content-Type: application/json"
                            "-d" json-body url))
            :noquery t
            :connection-type 'pipe
            :filter
            (lambda (p output)
              ;; Append to process buffer for sentinel
              (when (buffer-live-p (process-buffer p))
                (with-current-buffer (process-buffer p)
                  (goto-char (point-max))
                  (insert output)))
              ;; Split into NDJSON lines
              (setq line-buffer (concat line-buffer output))
             (let ((lines (split-string line-buffer "\n")))
               (setq line-buffer (car (last lines)))
               (dolist (line (butlast lines))
                 (when (not (string-empty-p (string-trim line)))
                   (condition-case nil
                       (let* ((json-obj (json-parse-string
                                         line
                                         :object-type 'alist
                                         :null-object nil
                                         :false-object nil))
                              (type (alist-get 'type json-obj)))
                         ;; The first event is `started'.  It is also the
                         ;; rolling-deployment capability advertisement: once
                         ;; an id is present this stream stays strict.
                         (unless turn-identity-mode
                           (setq turn-identity-mode
                                 (claude-repl--turn-identity-mode json-obj)))
                         (when (buffer-live-p chat-buffer)
                           (with-current-buffer chat-buffer
                             (if (and (eq turn-identity-mode 'required)
                                      (not (claude-repl--turn-event-matches-p
                                            turn-id json-obj)))
                                 (unless identity-mismatch
                                   (setq identity-mismatch
                                         (claude-repl--turn-mismatch-marker
                                          turn-id json-obj))
                                   (agent-chat-insert-message
                                    "system" identity-mismatch))
                               (cond
                              ((equal type "done")
                               ;; The sentinel consumes only this captured,
                               ;; identity-checked terminal event. A done from
                               ;; any earlier stream can never close this turn.
                               (setq done-event json-obj))
                              ((equal type "started")
                               ;; "started" means Agency ACCEPTED the stream,
                               ;; not that the agent is working on it: the turn
                               ;; may sit behind another one (2026-11-07,
                               ;; claude-6 showed "Restoring" for minutes while
                               ;; queued). The server's "thinking" activity at
                               ;; the turn's system/init moves it on.
                               (agent-chat-turnline-update 'queued))
                              ((equal type "invoke.activity")
                               (let ((activity (alist-get 'activity json-obj)))
                                 (when (stringp activity)
                                   (agent-chat-turnline-update
                                    (agent-chat--progress-phase activity)
                                    activity))))
                              ((equal type "text")
                               (let ((txt (alist-get 'text json-obj)))
                                 (agent-chat-turnline-update 'streaming)
                                 (unless agent-chat--streaming-started
                                   (agent-chat-begin-streaming-message "claude"))
                                 (agent-chat-stream-text txt)
                                 (claude-repl--frame-append-text txt)))
                              ((equal type "tool_result")
                               ;; Capture tool output into frame
                               (let* ((results-raw (alist-get 'results json-obj))
                                      (results (when (vectorp results-raw)
                                                 (append results-raw nil))))
                                 (dolist (r results)
                                   (let* ((tid (alist-get 'tool_use_id r))
                                          (content (alist-get 'content r))
                                          (tool-detail (and tid (alist-get
                                                                 tid claude-repl--pending-tool-uses))))
                                     (when tool-detail
                                       (setf (alist-get 'content tool-detail) content))
                                     (claude-repl--frame-add-event
                                      "tool_result"
                                      (format "%s -> %s"
                                              (or (and tool-detail (alist-get 'name tool-detail))
                                                  tid "?")
                                              (truncate-string-to-width (or content "") 80))
                                      (list (cons 'tool_use_id tid)
                                            (cons 'content content)))))))
                              ((equal type "tool_use")
                               (let* ((tools (alist-get 'tools json-obj))
                                      (tool-names
                                       (if (vectorp tools)
                                           (mapconcat #'identity
                                                      (append tools nil) ", ")
                                         (format "%s" tools)))
                                      ;; Extract detail from enriched tool_details
                                      (details-raw (alist-get 'tool_details json-obj))
                                      (details (when (vectorp details-raw)
                                                 (append details-raw nil)))
                                      (tool-text
                                       (if details
                                           (concat "\n"
                                                   (mapconcat
                                                    #'claude-repl--format-tool-detail
                                                    details "\n")
                                                   "\n")
                                         (format "\n[%s]\n" tool-names))))
                                 (agent-chat-turnline-update 'tool tool-names)
                                 ;; Record tool calls into frame
                                 (dolist (d (or details
                                                (mapcar (lambda (n) (list (cons 'name n)))
                                                        (append tools nil))))
                                   (let ((tid (alist-get 'id d)))
                                     (claude-repl--frame-add-event
                                      "tool_use"
                                      (claude-repl--format-tool-detail d)
                                      d)
                                     (when tid
                                       (push (cons tid d)
                                             claude-repl--pending-tool-uses))))
                                 ;; Resumed turns can run many tools before prose.
                                 ;; Start the transcript on the first tool as well.
                                 (unless agent-chat--streaming-started
                                   (agent-chat-begin-streaming-message "claude"))
                                 (let ((start-pos (and agent-chat--streaming-marker
                                                       (marker-position agent-chat--streaming-marker))))
                                   (agent-chat-stream-text tool-text)
                                   (when (and start-pos agent-chat--streaming-marker)
                                     (let ((ov (make-overlay start-pos
                                                             (marker-position agent-chat--streaming-marker))))
                                       (overlay-put ov 'face 'agent-chat-tool-line-face)
                                       (overlay-put ov 'priority 10)
                                       (overlay-put ov 'agent-chat-tool-details
                                                    (or details
                                                        (mapcar (lambda (name)
                                                                  (list (cons 'name name)))
                                                                (append tools nil))))
                                       (overlay-put ov 'help-echo
                                                    (format "Tool: %s" tool-names))
                                       ;; cursor-sensor-functions must be a text property
                                       (put-text-property
                                        start-pos
                                        (marker-position agent-chat--streaming-marker)
                                        'cursor-sensor-functions
                                        (list #'claude-repl--tool-overlay-sensor))))))))))))
                     (error nil))))))
           :sentinel
           (lambda (p _event)
             (when (memq (process-status p) '(exit signal))
               ;; If interrupted, just clean up
               (if (and (eq (process-status p) 'signal)
                        (not (eq agent-chat--pending-process p)))
                   (progn
                     (when (buffer-live-p chat-buffer)
                       (with-current-buffer chat-buffer
                         (when agent-chat--streaming-started
                           (agent-chat-end-streaming-message))))
                     (when (buffer-live-p (process-buffer p))
                       (kill-buffer (process-buffer p))))
                 (condition-case err
                     (let* ((raw (if (buffer-live-p (process-buffer p))
                                     (with-current-buffer (process-buffer p)
                                       (buffer-string))
                                   ""))
                            (retried nil))
                       (when (buffer-live-p (process-buffer p))
                         (kill-buffer (process-buffer p)))
                       (when (buffer-live-p chat-buffer)
                         (with-current-buffer chat-buffer
                          ;; Hold the turn slot until this turn is fully
                          ;; closed.  The evidence posts and turn-end hooks
                          ;; below spin the event loop; with the slot free,
                          ;; the queued-turn watchdog started the next queued
                          ;; turn in the middle, and the
                          ;; `agent-chat--finish-pending-turn' below then
                          ;; cleared that turn's origin.  On 2026-12-20 a
                          ;; queued operator turn reached claude-69 as
                          ;; "From: unknown" with no pattern prompt.
                          (let ((agent-chat--finishing-turn t))
                           (when (eq agent-chat--pending-process p)
                             (setq agent-chat--pending-process nil))
                           (cond
                            ;; Successful done event
                            ((and done-event (alist-get 'ok done-event))
                             (when (fboundp 'agent-chat-note-done-prompt-line)
                               (agent-chat-note-done-prompt-line done-event))
                             (let ((sid (alist-get 'session-id done-event))
                                   (result (or (alist-get 'result done-event)
                                               "[empty response]")))
                               (when sid
                                 (agent-chat-update-session-id sid)
                                 (when claude-repl-session-file
                                   (when-let* ((session-dir (file-name-directory claude-repl-session-file)))
                                     (make-directory session-dir t))
                                   (write-region sid nil claude-repl-session-file nil 'silent))
                                 (claude-repl--emit-session-start-evidence! sid))
                               (if agent-chat--streaming-started
                                   ;; Decide ONCE whether this segment parked (a
                                   ;; unified turn finalizes once, on the continuation).
                                   (let ((continued
                                          (and (functionp agent-chat-turn-continued-fn)
                                               (ignore-errors
                                                 (funcall agent-chat-turn-continued-fn)))))
                                     (agent-chat-end-streaming-message)
                                     ;; Evidence is per segment even when flair and clock
                                     ;; finalization remain deferred across a park chain.
                                     (claude-repl--emit-assistant-segment-evidence!
                                      result (not continued))
                                     (unless continued
                                       (claude-repl--emit-turn-commits-evidence!))
                                     (claude-repl--close-frame "done")
                                     (agent-chat-finish-turn! nil continued)
                                     (goto-char (point-max))
                                     (agent-chat-scroll-to-bottom)
                                     (when (fboundp 'agent-chat--finish-pending-turn)
                                       (agent-chat--finish-pending-turn)))
                                 ;; No streaming happened — use callback for full insert
                                 (funcall callback result))))
                            ;; Error done event — check for agent-not-found
                            (done-event
                             (let ((err-msg (or (alist-get 'message done-event)
                                                (alist-get 'error done-event))))
                               (when agent-chat--streaming-started
                                 (agent-chat-end-streaming-message))
                               (if (and (stringp err-msg)
                                        (string-match-p "not registered\\|agent-not-found" err-msg))
                                   ;; Re-register the SAME agent-id (never auto-discover
                                   ;; a different one, which would cross sessions).
                                   (if (and (= retry-attempt 0)
                                            (claude-repl--re-register-current))
                                       (progn
                                         (message "claude-repl: re-registered %s — retrying..."
                                                  claude-repl-agent-id)
                                         (setq retried t))
                                     (funcall callback (format "[Error: %s]" err-msg)))
                                 (funcall callback (format "[Error: %s]" err-msg)))))
                            ;; No matching done event found (curl error or a
                            ;; terminal event for another turn).
                            (t
                             (when agent-chat--streaming-started
                               (agent-chat-end-streaming-message))
                             (let ((exit-code (process-exit-status p)))
                               (funcall
                                callback
                                (if identity-mismatch
                                    (concat identity-mismatch
                                            " [response withheld from this prompt]")
                                  (format "[curl error (exit %d): %s]"
                                          exit-code
                                          (string-trim
                                           (truncate-string-to-width raw 200))))))))
                           ;; Handle retry
                           (when retried
                             (claude-repl--call-claude-streaming-with-retry
                              text callback (1+ retry-attempt))))
                          ;; Slot released: start the next queued turn now.
                          (when (fboundp 'agent-chat--drain-queued-operator-turns)
                            (agent-chat--drain-queued-operator-turns)))))
                   (error
                    (message "claude-repl streaming sentinel error: %s" (error-message-string err))
                    (when (buffer-live-p chat-buffer)
                      (with-current-buffer chat-buffer
                        (setq agent-chat--pending-process nil)
                        (when agent-chat--streaming-started
                          (agent-chat-end-streaming-message))
                        (agent-chat-remove-thinking)
                        (agent-chat-insert-message
                         "claude"
                         (format "[Sentinel error: %s]" (error-message-string err)))))))))))))
      proc)))

;;; Modeline

(defun claude-repl--build-modeline ()
  "Build dynamic transport modeline for system prompt."
  (let ((transports (list "emacs-chat (active, via /api/alpha/invoke)"))
        (irc-up (agent-chat-irc-available-p)))
    (when irc-up
      (push "irc (#futon :6667, available)" transports))
    (push "cli (claude code)" transports)
    (format "%s Available transports: [%s]. Current: emacs-chat."
            (agent-chat-mission-segment)
            (string-join (reverse transports) ", "))))

;;; Mode

(defvar claude-repl-mode-map
  (make-sparse-keymap))

(define-key claude-repl-mode-map (kbd "RET") #'claude-repl-send-input)
(define-key claude-repl-mode-map (kbd "C-a") #'agent-chat-beginning-of-line)
(define-key claude-repl-mode-map (kbd "<home>") #'agent-chat-beginning-of-line)
(define-key claude-repl-mode-map (kbd "C-l") #'recenter-top-bottom)
(define-key claude-repl-mode-map (kbd "C-c C-c") #'agent-chat-interrupt)
(define-key claude-repl-mode-map (kbd "C-c C-k") #'claude-repl-clear)
(define-key claude-repl-mode-map (kbd "C-c C-n") #'claude-repl-new-session)
(define-key claude-repl-mode-map (kbd "C-c C-$") #'claude-repl-cost-status)
(define-key claude-repl-mode-map (kbd "C-c C-z") #'claude-repl-compact)
(define-key claude-repl-mode-map (kbd "C-c C-m") #'agent-chat-clock-in)
(define-key claude-repl-mode-map (kbd "C-c C-e") #'agent-chat-excurse)
(define-key claude-repl-mode-map (kbd "C-c C-o") #'agent-chat-clock-menu)
(define-key claude-repl-mode-map "🍒" #'agent-chat-clock-menu)
(define-key claude-repl-mode-map (kbd "C-c .") #'agent-chat-mark-menu)
(define-key claude-repl-mode-map (kbd "C-c ,") #'agent-chat-mark-menu-2)
(define-key claude-repl-mode-map (kbd "C-c C-a") #'futon3c-blackboard-toggle-agents-hud)
(define-key claude-repl-mode-map (kbd "C-c M-a") #'futon3c-blackboard-toggle-agents-window-display)
(define-key claude-repl-mode-map (kbd "C-c M-h") #'futon3c-blackboard-toggle-external-hud-mode)

(define-derived-mode claude-repl-mode nil "›"
  "Chat with Claude via futon3c API.
Type after the prompt, RET to send, C-c C-n for fresh session, C-c C-a for the `*agents*' HUD, C-c M-a to toggle persistent popup behavior, C-c M-h to toggle external HUD mode.
\\{claude-repl-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  ;; Logical-line motion is much cheaper than visual-line motion in large,
  ;; wrapped chat buffers with many overlays.
  (setq-local line-move-visual nil)
  (setq-local scroll-conservatively 101)
  (setq-local scroll-margin 0)
  (cursor-sensor-mode 1))

(defun claude-repl-send-input ()
  "Send input to Claude and display response."
  (interactive)
  (claude-repl--assert-session-owned-by-current-agent)
  (agent-chat-send-input
   #'claude-repl--call-claude-streaming
   "claude"
   (list :before-send (lambda (text)
                        (claude-repl--emit-user-turn-evidence! text)
                        (claude-repl--store-upsert-session)
                        (claude-repl--open-frame text))
         :on-response (lambda (text)
                        (claude-repl--emit-assistant-turn-evidence! text)
                        (claude-repl--emit-turn-commits-evidence!)
                        (claude-repl--close-frame "done")))))

(defun claude-repl--compact-outcome-line (status payload)
  "Render compact endpoint STATUS and PAYLOAD as one transcript line."
  (cond
   ((and (= status 200) (eq t (plist-get payload :ok)))
    (format "[compact] ok%s%s — ctx will refresh on the next turn"
            (if-let* ((path (plist-get payload :path)))
                (format " (%s" path)
              "")
            (cond
             ((and (plist-get payload :path)
                   (numberp (plist-get payload :total-cost-usd)))
              (format ", $%.2f)" (plist-get payload :total-cost-usd)))
             ((plist-get payload :path) ")")
             (t ""))))
   ((and (= status 200) (equal "failed" (plist-get payload :compact-result)))
    (format "[compact] failed: %s"
            (or (plist-get payload :compact-error) "unknown failure")))
   ((= status 409)
    "[compact] busy — seat is mid-turn, try again after it finishes")
   ((and (= status 202) (plist-get payload :queued))
    ;; Say only what the server knows: :ahead counts turns still waiting, and
    ;; :draining means a turn is running or closing.  "1 ahead — runs when the
    ;; seat's earlier turns finish" was printed for a turn whose reply was
    ;; already on screen, and the compaction then ran at once (2026-11-10).
    (let* ((turn-id (plist-get payload :turn-id))
           (ahead (plist-get payload :ahead))
           (tag (if turn-id (format " (turn %s)" turn-id) "")))
      (cond
       ((plist-get payload :deduped)
        (format "[compact] already requested%s" tag))
       ((and (numberp ahead) (> ahead 0))
        (format "[compact] queued%s behind %d waiting turn%s"
                tag ahead (if (= ahead 1) "" "s")))
       ((plist-get payload :draining)
        (format "[compact] queued%s — starts when the current turn closes" tag))
       (t (format "[compact] queued%s" tag)))))
   ((= status 202)
    (format "[compact] pending%s — check the next Cooked line"
            (if-let* ((turn-id (plist-get payload :turn-id)))
                (format " (turn %s)" turn-id)
              "")))
   ((= status 404)
    (format "[compact] unavailable: %s"
            (or (plist-get payload :error) "no local agent")))
   ((string-match-p "http 404" (format "%s" (or (plist-get payload :error) "")))
    ;; The route itself is gone (a stale http.clj was load-file'd into the
    ;; shared JVM), not the agent.
    "[compact] route missing on the server — run futon3c/scripts/restore-http-routes.sh, then retry")
   (t
    (format "[compact] error%s"
            (if-let* ((detail (or (plist-get payload :error)
                                  (plist-get payload :compact-error))))
                (format ": %s" detail)
              "")))))

(defun claude-repl--compact-response (transport-status chat-buffer)
  "Handle TRANSPORT-STATUS from an asynchronous compact call for CHAT-BUFFER."
  (let ((response-buffer (current-buffer)))
    (unwind-protect
        (when (buffer-live-p chat-buffer)
          (let (http-status payload)
            (if (plist-get transport-status :error)
                (setq http-status 0
                      payload (list :error
                                    (format "%s" (plist-get transport-status :error))))
              (goto-char (point-min))
              (setq http-status (or (and (boundp 'url-http-response-status)
                                         url-http-response-status)
                                    0))
              (when (re-search-forward "\r?\n\r?\n" nil t)
                (setq payload
                      (condition-case nil
                          (json-parse-string
                           (buffer-substring-no-properties (point) (point-max))
                           :object-type 'plist :null-object nil :false-object nil)
                        (error nil)))))
            (with-current-buffer chat-buffer
              (let ((turn-id (plist-get payload :turn-id)))
                (if (and (= http-status 202) (plist-get payload :queued) turn-id)
                    ;; Queued: the outcome arrives later, so keep the turnline
                    ;; and follow the turn until the server reports it done.
                    (progn
                      (when (claude-repl--compact-turnline-p)
                        (agent-chat-turnline-update 'queued "compaction"))
                      (agent-chat-insert-message
                       "system" (claude-repl--compact-outcome-line http-status payload))
                      (claude-repl--compact-follow-start chat-buffer turn-id))
                  (agent-chat-turnline-finish)
                  (agent-chat-insert-message
                   "system" (claude-repl--compact-outcome-line http-status payload))
                  (when (and (= http-status 200) (eq t (plist-get payload :ok)))
                    (agent-chat-refresh-cost-basis! agent-chat--cost-vendor
                                                    agent-chat--session-id)))))))
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

;;; Following a queued compaction

(defcustom claude-repl-compact-follow-interval 3
  "Seconds between status polls for a queued compaction."
  :type 'number
  :group 'claude-repl)

(defcustom claude-repl-compact-follow-limit 1200
  "Seconds after which a followed compaction is given up on."
  :type 'number
  :group 'claude-repl)

(defvar-local claude-repl--compact-follow nil
  "Plist for the compaction this buffer follows, or nil.
Keys: :turn-id :timer :started-at :announced :unknown :in-flight.")

(defun claude-repl--compact-turnline-p ()
  "Non-nil when the live turnline belongs to a compaction, not a REPL turn."
  (and (memq agent-chat--turnline-phase '(queued compacting))
       (member agent-chat--turnline-detail '("context" "compaction"))))

(defun claude-repl--compact-follow-stop ()
  "Stop following a compaction in this buffer."
  (when-let* ((timer (plist-get claude-repl--compact-follow :timer)))
    (cancel-timer timer))
  (setq claude-repl--compact-follow nil))

(defun claude-repl--compact-follow-start (chat-buffer turn-id)
  "Poll the server for compact TURN-ID and report its outcome in CHAT-BUFFER."
  (with-current-buffer chat-buffer
    (claude-repl--compact-follow-stop)
    (setq claude-repl--compact-follow
          (list :turn-id turn-id :started-at (float-time) :unknown 0
                :timer (run-at-time claude-repl-compact-follow-interval
                                    claude-repl-compact-follow-interval
                                    #'claude-repl--compact-follow-tick
                                    chat-buffer)))))

(defun claude-repl--compact-follow-tick (chat-buffer)
  "Ask the server where CHAT-BUFFER's followed compaction stands."
  (if (not (buffer-live-p chat-buffer))
      nil
    (with-current-buffer chat-buffer
      (let ((follow claude-repl--compact-follow))
        (cond
         ((null follow) nil)
         ((plist-get follow :in-flight) nil)
         ((> (- (float-time) (plist-get follow :started-at))
             claude-repl-compact-follow-limit)
          (claude-repl--compact-follow-stop)
          (when (claude-repl--compact-turnline-p) (agent-chat-turnline-finish))
          (agent-chat-insert-message
           "system" (format "[compact] no outcome after %ds (turn %s) — check the next Cooked line"
                            claude-repl-compact-follow-limit
                            (plist-get follow :turn-id))))
         (t
          (setq claude-repl--compact-follow (plist-put follow :in-flight t))
          (let ((url (format "%s/api/alpha/agents/%s/compact/%s"
                             (string-remove-suffix "/" claude-repl-api-url)
                             (url-hexify-string claude-repl-agent-id)
                             (url-hexify-string (plist-get follow :turn-id))))
                (url-request-method "GET"))
            (condition-case nil
                (url-retrieve url #'claude-repl--compact-follow-response
                              (list chat-buffer (plist-get follow :turn-id)) t t)
              (error
               (setq claude-repl--compact-follow
                     (plist-put claude-repl--compact-follow :in-flight nil)))))))))))

(defun claude-repl--compact-follow-response (transport-status chat-buffer turn-id)
  "Handle a status poll for TURN-ID in CHAT-BUFFER."
  (let ((response-buffer (current-buffer))
        payload)
    (unwind-protect
        (progn
          (unless (plist-get transport-status :error)
            (goto-char (point-min))
            (when (and (boundp 'url-http-response-status)
                       (eql url-http-response-status 200)
                       (re-search-forward "\r?\n\r?\n" nil t))
              (setq payload
                    (condition-case nil
                        (json-parse-string
                         (buffer-substring-no-properties (point) (point-max))
                         :object-type 'plist :null-object nil :false-object nil)
                      (error nil)))))
          (when (buffer-live-p chat-buffer)
            (with-current-buffer chat-buffer
              (when (equal turn-id (plist-get claude-repl--compact-follow :turn-id))
                (setq claude-repl--compact-follow
                      (plist-put claude-repl--compact-follow :in-flight nil))
                (claude-repl--compact-follow-apply
                 (plist-get payload :state) (plist-get payload :outcome))))))
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

(defun claude-repl--compact-follow-apply (state outcome)
  "Report compaction STATE (with OUTCOME when done) in the current buffer."
  (let ((turn-id (plist-get claude-repl--compact-follow :turn-id))
        (streaming (and (boundp 'agent-chat--streaming-started)
                        agent-chat--streaming-started)))
    (cond
     ;; A REPL turn is streaming into the buffer: hold the line until it ends.
     (streaming nil)
     ((equal state "running")
      (unless (plist-get claude-repl--compact-follow :announced)
        (setq claude-repl--compact-follow
              (plist-put claude-repl--compact-follow :announced t))
        (when (claude-repl--compact-turnline-p)
          (agent-chat-turnline-update 'compacting "context"))
        (agent-chat-insert-message
         "system" (format "[compact] running (turn %s)" turn-id))))
     ((equal state "done")
      (claude-repl--compact-follow-stop)
      (when (claude-repl--compact-turnline-p) (agent-chat-turnline-finish))
      (agent-chat-insert-message
       "system" (claude-repl--compact-outcome-line 200 outcome))
      (when (eq t (plist-get outcome :ok))
        (agent-chat-refresh-cost-basis! agent-chat--cost-vendor
                                        agent-chat--session-id)))
     ((equal state "queued") nil)
     (t
      ;; Unknown (server restarted, or an older server without the route).
      (let ((n (1+ (or (plist-get claude-repl--compact-follow :unknown) 0))))
        (if (< n 3)
            (setq claude-repl--compact-follow
                  (plist-put claude-repl--compact-follow :unknown n))
          (claude-repl--compact-follow-stop)
          (when (claude-repl--compact-turnline-p) (agent-chat-turnline-finish))
          (agent-chat-insert-message
           "system" (format "[compact] lost track of turn %s — check the next Cooked line"
                            turn-id))))))))

(defun claude-repl-compact ()
  "Request context compaction for this Claude seat asynchronously.
A compaction is a turn like any other: when the seat is mid-turn (this
buffer's or anyone else's), the server queues it behind that turn and
answers 202 with its turn id instead of refusing."
  (interactive)
  (let* ((chat-buffer (current-buffer))
         (url-request-method "POST")
         (url-request-extra-headers '(("Content-Type" . "application/json")
                                      ("Accept" . "application/json")))
         (url-request-data "{}")
         (url (format "%s/api/alpha/agents/%s/compact"
                      (string-remove-suffix "/" claude-repl-api-url)
                      (url-hexify-string claude-repl-agent-id))))
    (agent-chat-insert-message "system" "[compact] requested…")
    ;; A compaction requested during a live REPL turn queues behind that turn.
    ;; Do not let its cosmetic status line take ownership of (and thereby
    ;; overwrite) the live turn's progress line.  The response/follower paths
    ;; already update or finish the line only when it is recognisably theirs.
    (unless (process-live-p agent-chat--pending-process)
      (agent-chat-turnline-start 'compacting "context"))
    (condition-case err
        (url-retrieve url #'claude-repl--compact-response
                      (list chat-buffer) t t)
      (error
       (agent-chat-turnline-finish 'failed "compaction")
       (agent-chat-insert-message
        "system" (format "[compact] error: %s" (error-message-string err)))))))

(defun claude-repl-clear ()
  "Clear display and re-draw header. Session and agent identity continue."
  (interactive)
  (let ((agent-id claude-repl-agent-id)
        (session-file claude-repl-session-file)
        (ws-applied (and (local-variable-p 'claude-repl--workspace-applied)
                         claude-repl--workspace-applied)))
    (agent-chat-clear
     (lambda ()
       ;; Restore identity before init redraws the buffer
       (setq-local claude-repl-agent-id agent-id)
       (setq-local claude-repl-session-file session-file)
       (when ws-applied
         (setq-local claude-repl--workspace-applied t))
       (claude-repl--init-display)))))

(defun claude-repl--drawbridge-token ()
  "Return the Drawbridge admin token, reading .admintoken if needed."
  (or claude-repl-drawbridge-token
      (let ((f (expand-file-name ".admintoken"
                                 (locate-dominating-file default-directory ".admintoken"))))
        (when (file-exists-p f)
          (setq claude-repl-drawbridge-token
                (string-trim (with-temp-buffer
                               (insert-file-contents f)
                               (buffer-string))))))))

(defun claude-repl--reset-via-api ()
  "Try to reset session via the reset-session HTTP endpoint.
Returns (ok . old-session-id) on success, nil on failure."
  (let* ((url (format "%s/api/alpha/agents/%s/reset-session"
                       claude-repl-api-url claude-repl-agent-id))
         (url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/json")))
         (url-request-data "{}")
         (buffer (condition-case nil
                     (futon-url-retrieve-synchronously url 10)
                   (error nil)))
         (result nil))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char (point-min))
        (when (re-search-forward "\n\n" nil t)
          (condition-case nil
              (let* ((json-obj (json-parse-string
                                (buffer-substring (point) (point-max))
                                :object-type 'alist :null-object nil)))
                (when (alist-get 'ok json-obj)
                  (setq result (cons t (alist-get 'old-session-id json-obj)))))
            (error nil))))
      (kill-buffer buffer))
    result))

(defun claude-repl--reset-via-drawbridge ()
  "Try to reset session via Drawbridge REPL eval.
Returns (ok . old-session-id) on success, nil on failure."
  (let* ((clj-code (format "(let [r (swap-vals! futon3c.agency.registry/!registry update \"%s\" assoc :agent/session-id nil)] (get-in (first r) [\"%s\" :agent/session-id]))"
                           claude-repl-agent-id claude-repl-agent-id))
         (url (format "%s/eval" claude-repl-drawbridge-url))
         (url-request-method "POST")
         (token (claude-repl--drawbridge-token))
         (url-request-extra-headers
          `(("x-admin-token" . ,token)
            ("Content-Type" . "text/plain")))
         (url-request-data (encode-coding-string clj-code 'utf-8))
         (buffer (condition-case nil
                     (futon-url-retrieve-synchronously url 10)
                   (error nil)))
         (result nil))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char (point-min))
        (when (re-search-forward "\n\n" nil t)
          (condition-case nil
              (let* ((json-obj (json-parse-string
                                (buffer-substring (point) (point-max))
                                :object-type 'alist :null-object nil)))
                (when (alist-get 'ok json-obj)
                  (setq result (cons t (alist-get 'value json-obj)))))
            (error nil))))
      (kill-buffer buffer))
    result))

(defun claude-repl-new-session (&optional target)
  "Reset the agent session so the next message starts a fresh conversation.
Useful when a session becomes poisoned (e.g. API rejects the conversation
history). Tries the reset-session endpoint first, falls back to Drawbridge.
With optional TARGET, clock the fresh session into that campaign/mission/
excursion target; nil means no mission."
  (interactive (list (when current-prefix-arg
                       (agent-chat-read-clock-target))))
  (let* ((api-result (claude-repl--reset-via-api))
         (result (or api-result (claude-repl--reset-via-drawbridge)))
         (ok (car result))
         (old-sid (cdr result)))
    ;; Clear local session state regardless of server response
    (setq agent-chat--session-id nil)
    (setq agent-chat--pending-user-turn-text nil)
    (agent-chat-set-clock! target nil t)
    (claude-repl--store-upsert-session)
    (when claude-repl-session-file
      (when (file-exists-p claude-repl-session-file)
        (delete-file claude-repl-session-file)))
    ;; Update the buffer header + turn counts
    (agent-chat--refresh-session-turn-count)
    (agent-chat-insert-message
     "system"
     (cond
      (ok
       (format "[Session reset — was %s. Next message starts fresh%s.]"
               (or old-sid "unknown")
               (if (or agent-chat--campaign-id agent-chat--mission-id agent-chat--excursion-id)
                   (format ", target %s" (agent-chat-mission-label))
                 ", no mission")))
      (t
       (format "[Session reset locally only — could not reach server. Next message may still fail%s.]"
               (if (or agent-chat--campaign-id agent-chat--mission-id agent-chat--excursion-id)
                   (format ", target %s" (agent-chat-mission-label))
                 ", no mission")))))
    (goto-char (point-max))
    (message "claude-repl: session reset (server=%s, was %s)"
             (if ok "yes" "no") (or old-sid "nil"))))

(defun claude-repl--agency-session-id (&optional agent-id)
  "Return the session-id the live agency holds for AGENT-ID, or nil.
Defaults to this buffer's `claude-repl-agent-id'.  Lets a freshly drawn
header recover a session that was established out-of-band (e.g. a
server-side invocation wrote the agent's session file after the buffer
had already drawn its \"awaiting session\" header)."
  (let ((agent-id (or agent-id claude-repl-agent-id)))
    (when (and (stringp agent-id) (not (string-empty-p agent-id)))
      ;; `claude-repl--live-agents-response' parses with :object-type 'plist,
      ;; so the registry is a plist keyed by :<agent-id> keywords.
      (when-let* ((parsed (claude-repl--live-agents-response))
                  (agents (plist-get parsed :agents))
                  (agent (plist-get agents (intern (concat ":" agent-id))))
                  (sid (plist-get agent :session-id)))
        (and (stringp sid) (not (string-empty-p sid)) sid)))))

(defun claude-repl--resolve-session-id ()
  "Resolve this buffer's effective session-id, reconciling stale stores.
Prefer the on-disk session file; if it is absent, fall back to the live
agency registry and persist the recovered id back to the file so the
file-based machinery stays consistent.  Returns nil when no session
exists anywhere yet."
  (or (claude-repl--read-session-id-file claude-repl-session-file)
      (when-let* ((sid (claude-repl--agency-session-id)))
        (when claude-repl-session-file
          (when-let* ((dir (file-name-directory claude-repl-session-file)))
            (make-directory dir t))
          (write-region sid nil claude-repl-session-file nil 'silent))
        sid)))

(defun claude-repl--init-display ()
  "Draw the buffer header and prompt. Does NOT register or change identity.
Used by `claude-repl-clear' to redraw without losing the agent binding."
  (let* ((existing-sid (claude-repl--resolve-session-id))
         (base-title (if (claude-repl--workspace)
                         (format "claude repl [%s]" (claude-repl--workspace))
                       "claude repl"))
         (title (if (and (stringp claude-repl--registry-model)
                         (not (string-empty-p claude-repl--registry-model)))
                    (format "%s · %s" base-title claude-repl--registry-model)
                  base-title)))
    (setq-local agent-chat--cost-vendor "claude")
    (agent-chat-init-buffer
     (list :title title
           :session-id (or existing-sid
                           (format "%s (awaiting session)" claude-repl-agent-id))
           :modeline-fn #'claude-repl--build-modeline
           :face-alist `(("claude" . claude-repl-claude-face))
           :agent-name "claude"
           :agent-id claude-repl-agent-id
           :campaign-id agent-chat--campaign-id
           :mission-id agent-chat--mission-id
           :excursion-id agent-chat--excursion-id
           :clock-change-fn (lambda ()
                              (claude-repl--store-upsert-session)
                              (claude-repl--restore-agent claude-repl-agent-id
                                                          claude-repl-session-file))
           :thinking-text "claude is thinking..."
           :thinking-prop 'claude-repl-thinking
           :evidence-url claude-repl-evidence-url
           :evidence-timeout claude-repl-evidence-timeout))
    (agent-chat-invariants-setup)))

(defun claude-repl--init ()
  "Initialize: register agent, set up workspace, draw buffer.
When running inside a named daemon (e.g. workspace1), use the
workspace name to disambiguate agent-id, session file, and buffer.
Then auto-register with the server and load existing session-id."
  (let ((ws (claude-repl--workspace)))
  ;; Auto-register: ask server for next available claude-N (I-1 compliant).
  ;; Each repl gets its own agent identity. If registration succeeds,
  ;; it sets claude-repl-agent-id. If it fails, keep default (claude-1).
    (claude-repl--auto-register)
  ;; Derive workspace-specific session file for disambiguation
    (when ws
    (unless (local-variable-p 'claude-repl--workspace-applied)
      (setq-local claude-repl-session-file
                  (format "/tmp/futon-session-id-%s" claude-repl-agent-id))
      (setq-local claude-repl--workspace-applied t)))
  (claude-repl--init-display)
  (let* ((sf claude-repl-session-file)
         (existing-sid
          (when (and sf (file-exists-p sf))
            (let ((s (string-trim
                      (with-temp-buffer
                        (insert-file-contents-literally sf)
                        (buffer-string)))))
              (unless (string-empty-p s) s)))))
    (when existing-sid
      (claude-repl--emit-session-start-evidence! existing-sid)))))

(defun claude-repl--fetch-live-claude-agent-ids ()
  "Return sorted registered Claude agent IDs from the live Agency API."
  (let* ((url (concat (string-remove-suffix "/" claude-repl-api-url)
                      "/api/alpha/agents"))
         (result (with-temp-buffer
                   (let ((exit (call-process "curl" nil t nil
                                             "-sS" "--max-time" "5" url)))
                     (when (= exit 0)
                       (goto-char (point-min))
                       (condition-case nil
                           (json-parse-buffer :object-type 'alist)
                         (error nil)))))))
    (when-let* ((agents-val (alist-get 'agents result)))
      (let* ((entries (cond
                       ((hash-table-p agents-val)
                        (let (pairs)
                          (maphash (lambda (k v) (push (cons (symbol-name k) v) pairs))
                                   agents-val)
                          pairs))
                       ((listp agents-val)
                        (mapcar (lambda (pair)
                                  (cons (symbol-name (car pair)) (cdr pair)))
                                agents-val)))))
        (sort
         (cl-loop for (id . agent) in entries
                  when (let ((tp (alist-get 'type agent)))
                         (or (null tp) (equal tp "claude")))
                  collect id)
         #'string<)))))

(defun claude-repl--live-agents-response ()
  "Return parsed live agent registry response, or nil on error."
  (let* ((url (concat (string-remove-suffix "/" claude-repl-api-url)
                      "/api/alpha/agents"))
         (response (agent-chat-evidence-request-json "GET" url 5 nil))
         (status (plist-get response :status))
         (parsed (plist-get response :json)))
    (when (and (integerp status) (<= 200 status) (< status 300))
      parsed)))

(defun claude-repl--registry-model-for-agent (agent-id)
  "Return AGENT-ID's recorded `metadata.model', or nil without disruption.
This deliberately has a short outer timeout: a title label must never make
opening a REPL wait for Agency's ordinary request timeout."
  (condition-case nil
      (with-timeout (0.25 nil)
        (when-let* ((parsed (claude-repl--live-agents-response))
                    (agents (plist-get parsed :agents))
                    (agent (plist-get agents (intern (concat ":" agent-id))))
                    (metadata (plist-get agent :metadata))
                    (model (plist-get metadata :model)))
          (and (stringp model) (not (string-empty-p model)) model)))
    (error nil)))

(defun claude-repl--refresh-registry-model (&optional agent-id)
  "Refresh this buffer's cached registry model for AGENT-ID."
  (setq-local claude-repl--registry-model
              (claude-repl--registry-model-for-agent
               (or agent-id claude-repl-agent-id))))

(defun claude-repl--refresh-displayed-model-title ()
  "Add the cached model to an already drawn first header line."
  (when (and (stringp claude-repl--registry-model)
             (not (string-empty-p claude-repl--registry-model)))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (when (re-search-forward " (session:" (line-end-position) t)
          (let* ((end (match-beginning 0))
                 (current (buffer-substring-no-properties (point-min) end)))
            (unless (string-suffix-p
                     (concat " · " claude-repl--registry-model) current)
              (goto-char end)
              (insert (concat " · " claude-repl--registry-model)))))))))

(defun claude-repl--canonical-agent-for-session-id (session-id)
  "Return the live Claude agent-id currently advertising SESSION-ID."
  (when (and (stringp session-id) (not (string-empty-p session-id)))
    (when-let* ((parsed (claude-repl--live-agents-response))
                (agents (alist-get 'agents parsed)))
      (car
       (sort
        (cl-loop for (agent-id . agent) in agents
                 when (and (claude-repl--claude-agent-id-p agent-id)
                           (equal (alist-get 'session-id agent) session-id))
                 collect agent-id)
        #'string<)))))

(defun claude-repl--assert-session-owned-by-current-agent ()
  "Signal an error when this buffer is a stale duplicate lane for its session."
  (when-let* ((session-id agent-chat--session-id)
              (canonical-agent (claude-repl--canonical-agent-for-session-id session-id)))
    (when (and (stringp canonical-agent)
               (not (equal canonical-agent claude-repl-agent-id)))
      (let ((owner-buffer (claude-repl-find-buffer-by-agent-id canonical-agent)))
        (user-error
         "Session %s is owned by %s%s; this buffer is stale"
         session-id
         canonical-agent
         (if owner-buffer
             (format " (%s)" (buffer-name owner-buffer))
           ""))))))

(defun claude-repl--fetch-claude-agent-ids ()
  "Return Claude agent IDs from the live registry plus recent local history."
  (delete-dups
   (append (claude-repl--fetch-live-claude-agent-ids)
           (claude-repl--recent-agent-ids))))

(defun claude-repl--read-attach-agent-id ()
  "Prompt for a registered Claude agent with completing-read."
  (let* ((agent-ids (claude-repl--fetch-claude-agent-ids))
         (default (or (car agent-ids) "claude-1")))
    (if agent-ids
        (completing-read (format "Attach Claude agent (default %s): " default)
                         agent-ids nil t nil nil default)
      (read-string "Attach Claude agent: " default))))

(defun claude-repl--open-instance (buffer-name &optional api-url agent-id session-file mission)
  "Open or switch to a Claude REPL instance with explicit local settings.
Handles mode init, agent registration, and display setup.
When AGENT-ID is provided, auto-registration is skipped — the caller
\(e.g. `claude-repl-attach-agent') is responsible for display and
socket setup."
  (let ((buf (get-buffer-create buffer-name)))
    (with-current-buffer buf
      (unless (eq major-mode 'claude-repl-mode)
        (claude-repl-mode))
      (setq-local claude-repl-buffer-name buffer-name)
      (when api-url
        (setq-local claude-repl-api-url (string-remove-suffix "/" api-url)))
      (when agent-id
        (setq-local claude-repl-agent-id agent-id)
        ;; Mark as explicitly attached so --init (which runs
        ;; auto-register) never overwrites the caller's agent-id.
        (setq-local claude-repl--workspace-applied t))
      (when session-file
        (setq-local claude-repl-session-file session-file))
      (agent-chat-set-clock! mission nil t)
      ;; Only run full init (registration + display) if buffer is fresh
      ;; and no explicit agent-id was provided.
      (unless (local-variable-p 'claude-repl--workspace-applied)
        (claude-repl--init)))
    (pop-to-buffer buf)
    (goto-char (point-max))
    buf))

;;;###autoload
(defun claude-repl (&optional mission)
  "Start or switch to chat, optionally clocked into a clock target."
  (interactive (list (when current-prefix-arg
                       (agent-chat-read-clock-target))))
  (let* ((ws (claude-repl--workspace))
         (bufname (if ws
                     (format "*claude-repl[%s]*" ws)
                   claude-repl-buffer-name)))
    (claude-repl--open-instance bufname nil nil nil mission)))

(defun claude-repl-reconnect ()
  "Re-register this buffer's agent with the server.
Use after reloading claude-repl.el or when the agent binding is stale."
  (interactive)
  (or (claude-repl--re-register-current)
      (claude-repl--auto-register))
  (message "claude-repl: now %s (session file: %s)"
           claude-repl-agent-id claude-repl-session-file))

;;;###autoload
(defun claude-repl-attach-agent (agent-id)
  "Attach a Claude REPL buffer to the registered agent AGENT-ID.
Fetches live agents from the registry for completion. Skips
auto-registration — binds directly to the named agent."
  (interactive (list (claude-repl--read-attach-agent-id)))
  (let* ((bufname (agent-chat-repl-buffer-name "claude" agent-id))
         (session-file (format "/tmp/futon-session-id-%s" agent-id))
         (buffer (claude-repl--open-instance bufname nil agent-id session-file)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Restore the exact identity if the JVM restart dropped it, and
        ;; refresh the socket binding when it already exists.
        (claude-repl--restore-agent agent-id session-file)
        (claude-repl--refresh-registry-model agent-id)
        (claude-repl--init-display)
        (claude-repl--refresh-displayed-model-title)
        ;; Emit session-start evidence if a session file exists
        (when-let* ((sid (claude-repl--read-session-id-file session-file)))
          (claude-repl--emit-session-start-evidence! sid))))
    (message "claude-repl: attached to %s" agent-id)
    buffer))

(defun claude-repl-connect (agent-id)
  "Open a repl buffer connected to an existing AGENT-ID.
Alias for `claude-repl-attach-agent' for backward compatibility."
  (interactive
   (list (claude-repl--read-attach-agent-id)))
  (claude-repl-attach-agent agent-id))

;;;###autoload
(defun emacs-agency-restore ()
  "Re-open a REPL buffer for every agent registered in the Agency.
After an Emacs crash/OOM the JVM registry survives (and now restores itself),
but Emacs loses its REPL buffers — this reconnects one per registered agent:
claude/fable agents via `claude-repl-attach-agent', codex agents via
`codex-repl-attach-agent'.  Already-open agents are skipped.  Buffers are
created without churning your window layout (switch with \\[switch-to-buffer])."
  (interactive)
  (let* ((parsed (claude-repl--live-agents-response))
         ;; The roster JSON parses to a plist with keyword keys; :agents is itself
         ;; a plist of (:agent-id-keyword agent-data-plist) pairs.
         (agents (plist-get parsed :agents))
         (opened '()) (skipped '()) (failed '()))
    (if (null agents)
        (message "emacs-agency-restore: no agents in the registry (is the JVM up at %s?)"
                 claude-repl-api-url)
      (cl-loop for (k agent) on agents by #'cddr do
        (let* ((agent-id (string-remove-prefix ":" (symbol-name k)))
               (type (and (listp agent) (plist-get agent :type)))
               (claude? (or (equal type "claude")
                            (claude-repl--claude-agent-id-p agent-id)
                            (string-prefix-p "fable-" agent-id))))
          (condition-case err
              (cond
               ((and claude? (claude-repl-find-buffer-by-agent-id agent-id))
                (push agent-id skipped))
               (claude?
                (save-window-excursion (claude-repl-attach-agent agent-id))
                (push agent-id opened))
               ((fboundp 'codex-repl-attach-agent)
                (save-window-excursion (codex-repl-attach-agent agent-id))
                (push agent-id opened))
               (t (push agent-id skipped)))
            (error (push (format "%s(%s)" agent-id (error-message-string err)) failed)))))
      (message "emacs-agency-restore: opened %d [%s]%s%s"
               (length opened) (string-join (reverse opened) " ")
               (if skipped (format " · skipped %d already-open [%s]"
                                   (length skipped) (string-join (reverse skipped) " ")) "")
               (if failed (format " · FAILED: %s" (string-join (reverse failed) "; ")) "")))))

(provide 'claude-repl)
;;; claude-repl.el ends here
