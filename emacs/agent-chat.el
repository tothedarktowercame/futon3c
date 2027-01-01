;;; agent-chat.el --- Shared UI primitives for agent chat buffers -*- lexical-binding: t; -*-

;; Author: Claude + Joe
;; Description: Common faces, buffer state, display, and streaming
;;   infrastructure shared by claude-repl.el (Claude) and codex-repl.el (Codex).

(require 'agent-turn-origin)
(require 'cl-lib)
(require 'browse-url)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'futon-url)
(require 'url-util)

(defconst agent-chat--source-file
  (or load-file-name (buffer-file-name))
  "Path used to recover a stable workspace root for chat rendering.")

;;; Faces

(defgroup agent-chat nil
  "Shared UI for futon3c chat buffers."
  :group 'communication)

(defcustom agent-chat-agency-base-url
  (or (getenv "FUTON3C_AGENCY_BASE")
      (getenv "FUTON3C_SELF_URL")
      (format "http://127.0.0.1:%s" (or (getenv "FUTON3C_PORT") "7070")))
  "Agency base URL used for availability checks in chat headers."
  :type 'string
  :group 'agent-chat)

(defcustom agent-chat-prompt-line-enabled t
  "When non-nil, fetch the bounded Agency prompt-line when inserting a prompt."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-prompt-line-timeout 0.3
  "Maximum seconds to wait for the Agency prompt-line response.
Values above 0.3 are capped at 0.3 so prompt insertion remains bounded."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-large-buffer-threshold (* 1024 1024)
  "Buffer size at which chat history is made cheap to redisplay.
Nil disables automatic degradation.  The default is one MiB."
  :type '(choice (const :tag "Disabled" nil) integer)
  :group 'agent-chat)

(defcustom agent-chat-large-buffer-decorated-tail (* 256 1024)
  "Number of newest characters left decorated in a large chat buffer.
Older text loses renderer-owned faces, display properties, and overlays."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-pager-maximum-size (* 1024 1024)
  "Maximum visible transcript size when `agent-chat-pager-mode' is enabled.
Trimming occurs only at message boundaries.  Removed history remains in a
buffer-local archive and is restored when the mode is disabled."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-turnline-enabled t
  "When non-nil, show one live status line for the current turn.
Completed turns retain only their ordinary searchable Cooked line."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-turnline-update-seconds 1.0
  "Seconds between updates of the one live turnline.
The timer is buffer-local and is cancelled as soon as the turn finishes."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-turnline-animate-compacting t
  "When non-nil, animate the live turnline during context compaction."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-turnline-animate-hidden nil
  "When non-nil, animate a turnline even when its buffer has no visible window."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-turnline-large-buffer-animation-threshold
  agent-chat-large-buffer-threshold
  "Maximum buffer size in which turnline animation is allowed.
Nil means animation has no size limit.  Static phase changes still render."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'agent-chat)

(defcustom agent-chat-turnline-labels
  '((queued . "Queued")
    (restoring . "Restoring")
    (compacting . "Compacting")
    (inferring . "Thinking")
    (tool . "Working")
    (streaming . "Streaming")
    (interrupted . "Interrupted")
    (failed . "Failed"))
  "Display labels for turnline phases.
Changing these labels does not change the underlying phase vocabulary."
  :type '(alist :key-type symbol :value-type string)
  :group 'agent-chat)

(defcustom agent-chat-turnline-complete-label "Cooked"
  "Label used by the frozen final turnline, before \"for DURATION\"."
  :type 'string
  :group 'agent-chat)

(defvar-local agent-chat--turn-tags-suspended-by-size nil
  "Non-nil when this buffer's turn tags were switched off only because the
buffer passed `agent-chat-large-buffer-threshold'.  Its turns are still
captured; switching the tags mode by hand clears this.")

(defvar-local agent-chat--large-buffer-degraded-p nil)
(defvar-local agent-chat--large-buffer-stripped-through 1)
(defvar-local agent-chat-pager-mode nil)
(defvar-local agent-chat--pager-archive nil
  "Propertized history hidden by `agent-chat-pager-mode'.")
(defvar-local agent-chat--pager-trimming nil)
(defvar agent-chat--last-health-probe nil
  "Pair of (TIME . DEAD-CLIENT-COUNT) from the last REPL health probe.")

(defcustom agent-chat-undo-timeout 3
  "Maximum seconds to wait for the operator `undo' route.
Failure falls through to an ordinary agent turn with the original text."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-agreement-timeout 60
  "Seconds to wait in the background for an operator acceptance to be recorded.
The request does not block: the turn goes to the agent at once, and the
outcome line appears in the buffer when the server answers."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-cost-script
  (expand-file-name "../scripts/session-cost.py"
                    (file-name-directory agent-chat--source-file))
  "Path to the session marginal-cost reporter."
  :type 'file
  :group 'agent-chat)

(defcustom agent-chat-irc-host
  (or (getenv "FUTON3C_BIND_HOST") "127.0.0.1")
  "IRC host used for local availability checks."
  :type 'string
  :group 'agent-chat)

(defcustom agent-chat-irc-port
  (let ((raw (getenv "FUTON3C_IRC_PORT")))
    (if (and raw (string-match-p "\\`[0-9]+\\'" raw))
        (string-to-number raw)
      6667))
  "IRC port used for local availability checks."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-evidence-outbox-directory
  (expand-file-name
   "futon3c/evidence-outbox"
   (or (getenv "XDG_STATE_HOME")
       (expand-file-name "~/.local/state")))
  "Private durable queue for chat evidence awaiting server acknowledgement."
  :type 'directory
  :group 'agent-chat)

(defcustom agent-chat-evidence-outbox-retry-seconds 15
  "Seconds between bounded attempts to drain queued chat evidence."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-evidence-outbox-attempt-timeout 75
  "Seconds allowed for an asynchronous outbox delivery attempt.
This is independent of the short interactive evidence timeout. It exceeds the
bounded Futon3c compatibility append path without blocking the Emacs UI."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-evidence-outbox-reply-not-found-max-attempts 8
  "Replay attempts allowed while the server reports the parent entry missing.
A 409 `reply-not-found' is usually transient: the parent turn is still in
flight, or the server was restarting when the child arrived.  Treating it as
permanent on the first attempt strands every later turn in the same reply
chain (2026-08-24: 186 codex turns in one session).  Retry with backoff up
to this many attempts, then retain the record as a terminal failure."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-evidence-outbox-lease-seconds 180
  "Age after which a crashed outbox drainer's filesystem lease may be reclaimed."
  :type 'number
  :group 'agent-chat)

(defface agent-chat-joe-face
  '((t :foreground "#50fa7b" :weight bold))
  "Face for joe."
  :group 'agent-chat)

(defface agent-chat-text-face
  '((t :foreground "#f8f8f2"))
  "Face for message text."
  :group 'agent-chat)

(defface agent-chat-prompt-face
  '((t :foreground "#ffb86c" :weight bold))
  "Face for input prompt."
  :group 'agent-chat)

(defface agent-chat-thinking-face
  '((t :foreground "#6272a4" :slant italic))
  "Face for thinking/progress indicator."
  :group 'agent-chat)

(defface agent-chat-tool-line-face
  '((t :foreground "#ffb86c"))
  "Face for tool-use lines like [Read], [Edit], etc."
  :group 'agent-chat)

(defface agent-chat-turn-flair-face
  '((t :inherit font-lock-comment-face))
  "Face for transcript turn-end rule and duration text."
  :group 'agent-chat)

(defface agent-chat-turn-flair-target-face
  '((t :inherit font-lock-comment-face :weight bold))
  "Face for the clocked-in target label in transcript turn-end flair."
  :group 'agent-chat)

(defface agent-chat-autorunner-face
  '((t :inherit warning :weight bold))
  "Face for an unwatched autorunner notice in transcript turn-end flair."
  :group 'agent-chat)

;;; Buffer state

(defvar-local agent-chat--prompt-marker nil
  "Marker before the separator line. Messages insert here.")

(defvar-local agent-chat--input-start nil
  "Marker at start of user input (after the complete prompt line).")

(defvar-local agent-chat--expected-prompt nil
  "Exact prompt text that must precede pending operator input.")

(defvar-local agent-chat--separator-start nil
  "Marker at start of the separator line above prompt.")

(defvar-local agent-chat--pending-process nil
  "Current in-flight subprocess for this chat buffer.")

(defvar-local agent-chat--session-id nil
  "Current session ID displayed in the buffer header.")

(defvar-local agent-chat--cost-vendor nil
  "Session-cost vendor for this buffer, or nil when unsupported.")
(defvar-local agent-chat--cost-basis nil
  "Most recently parsed session-cost result plist, or nil.")
(defvar-local agent-chat--cost-full-basis nil
  "Most recent full session-cost result, used to retain session totals.")
(defvar-local agent-chat--cost-turns-since-full 0)
(defvar-local agent-chat--cost-last-full-at nil)
(defvar-local agent-chat--cost-refresh-generation 0)
(defvar-local agent-chat--cost-cold-timer nil
  "Timer that re-annotates the Cooked line when the prompt cache goes cold.")
(defvar-local agent-chat--cost-error-reported nil)
(defvar-local agent-chat--cost-full-pending nil)
(defvar-local agent-chat--cost-session-id nil)
(defvar-local agent-chat--modeline-fn nil)
(defvar-local agent-chat--modeline-start nil)
(defvar-local agent-chat--modeline-end nil)

(defvar-local agent-chat--mission-id nil
  "Mission ID clocked into the current chat session, or nil for no mission.")

(defvar-local agent-chat--campaign-id nil
  "Campaign ID clocked into the current chat session, or nil for no campaign.")

(defvar-local agent-chat--excursion-id nil
  "Excursion ID clocked into the current chat session, or nil for no excursion.")

(defvar-local agent-chat--ticket-id nil
  "Ticket ID (T-*) clocked into the current chat session, or nil for none.
Tickets are clock targets (Joe, 2026-09-24): the most specific level, below
the campaign › mission › excursion path.")

(defvar-local agent-chat--hazel-room-id nil
  "Canonical `.hz` path clocked by witnessed Hazel-room edit activity.")

(defvar-local agent-chat--futon-room-address nil
  "Reader-facing FUTON spatial address of the associated Hazel room.")

(defvar-local agent-chat--clock-manual-pending nil
  "Non-nil after an operator clock-in the Agency has not yet seen.
Set by `agent-chat-set-clock!' unless SUPPRESS-CALLBACK; cleared when the next
user turn's evidence (which carries the buffer clock) is emitted.  While set,
`agent-chat--sync-clock-from-server!' does not overwrite the buffer clock: a
clock-in made during a running turn was otherwise replaced by the server's
older clock at that turn's end (claude-5, 2026-11-03, M-ways-of-working).")

(defvar-local agent-chat--clock-change-fn nil
  "Optional function called after the chat clock target changes.")

(defvar-local agent-chat--session-turn-count nil
  "Cached number of evidence chat turns recorded for the current session.")

(defvar-local agent-chat--evidence-url nil
  "Evidence API endpoint used for session turn metrics.")

(defvar-local agent-chat--evidence-timeout 1
  "Timeout (seconds) for evidence API queries.")

(defvar-local agent-chat--evidence-delivery-status nil
  "Visible evidence delivery state for this chat buffer.")

(defvar agent-chat--evidence-outbox-timer nil
  "Process-wide timer that retries durable evidence deliveries.")

(defvar agent-chat--evidence-outbox-process nil
  "Asynchronous curl process currently draining one outbox record.")

(defvar agent-chat--last-evidence-delivery-outcome nil
  "Outcome of the most recent evidence post: acked, queued, or failed.")

(defvar-local agent-chat--text-face 'agent-chat-text-face
  "Per-agent body-text face (set from :text-face at setup;
defaults to the shared agent-chat-text-face).")

(defvar-local agent-chat--face-alist nil
  "Alist mapping speaker name to face, e.g. ((\"claude\" . face)).")

(defvar-local agent-chat--agent-name nil
  "Name of the agent in this buffer (\"claude\" or \"codex\").")

(defvar-local agent-chat--agent-id nil
  "Registry agent-id for walkie-talkie calls (e.g. \"claude-1\", \"codex-1\").
Distinct from agent-name which is the display name.")

;;; REPL buffer names
;;
;; A REPL bound to a numbered agent is named after the agent alone:
;; *claude-2*, *codex-8*, *zai-7* (Joe, 2027-01-01).  Its Codex invoke trace
;; is *invoke: codex-8*, matching Claude's.  Agents whose id is not
;; PROVIDER-N (Codex profile slugs, off-site ids such as ams-claude-2) keep
;; the older *PROVIDER-repl:ID* form, as do the unbound *claude-repl* style
;; buffers.  Readers accept both forms, so buffers opened before the change
;; keep being found; `agent-chat-retitle-repl-buffers' renames them.

(defconst agent-chat-repl-providers '("claude" "codex" "zai" "kimi" "openai")
  "Providers whose REPL buffers follow the naming rule above.")

(defun agent-chat--numbered-agent-id-p (provider agent-id)
  "Non-nil when AGENT-ID is PROVIDER-N."
  (and (stringp agent-id)
       (string-match-p (format "\\`%s-[0-9]+\\'" (regexp-quote provider))
                       agent-id)))

(defun agent-chat-repl-canonical-buffer-name (provider agent-id)
  "Current-form buffer name for PROVIDER's REPL bound to AGENT-ID."
  (if (agent-chat--numbered-agent-id-p provider agent-id)
      (format "*%s*" agent-id)
    (format "*%s-repl:%s*" provider agent-id)))

(defun agent-chat-repl-legacy-buffer-name (provider agent-id)
  "Pre-2027 buffer name for PROVIDER's REPL bound to AGENT-ID."
  (format "*%s-repl:%s*" provider agent-id))

(defun agent-chat-repl-buffer-name (provider agent-id)
  "Buffer name to open for PROVIDER's REPL bound to AGENT-ID.
The current form, unless a buffer under the old name is still live and
none under the new one: then the old name, so an attach reuses that
buffer instead of opening a second one for the same agent."
  (let ((new (agent-chat-repl-canonical-buffer-name provider agent-id))
        (old (agent-chat-repl-legacy-buffer-name provider agent-id)))
    (if (and (not (get-buffer new)) (get-buffer old)) old new)))

(defun agent-chat-repl-invoke-buffer-name (provider agent-id)
  "Invoke trace buffer name for PROVIDER's REPL bound to AGENT-ID.
Follows the same reuse rule as `agent-chat-repl-buffer-name'."
  (let ((new (if (agent-chat--numbered-agent-id-p provider agent-id)
                 (format "*invoke: %s*" agent-id)
               (format "*invoke: %s-repl:%s*" provider agent-id)))
        (old (format "*invoke: %s-repl:%s*" provider agent-id)))
    (if (and (not (get-buffer new)) (get-buffer old)) old new)))

(defun agent-chat-repl-buffer-names (provider agent-id)
  "All names PROVIDER's REPL for AGENT-ID may carry, current form first."
  (delete-dups (list (agent-chat-repl-canonical-buffer-name provider agent-id)
                     (agent-chat-repl-legacy-buffer-name provider agent-id))))

(defun agent-chat-repl-get-buffer (provider agent-id)
  "Live REPL buffer of PROVIDER for AGENT-ID under either name, or nil."
  (seq-some #'get-buffer (agent-chat-repl-buffer-names provider agent-id)))

(defun agent-chat-repl-buffer-parse (name)
  "Parse REPL buffer NAME into (PROVIDER . AGENT-ID), or nil.
Accepts *PROVIDER-repl:ID* and *PROVIDER-N* for a known provider."
  (when (stringp name)
    (cond
     ((string-match "\\`\\*\\([a-z]+\\)-repl:\\([^*]+\\)\\*\\'" name)
      (cons (match-string 1 name) (match-string 2 name)))
     ((and (string-match "\\`\\*\\(\\([a-z]+\\)-[0-9]+\\)\\*\\'" name)
           (member (match-string 2 name) agent-chat-repl-providers))
      (cons (match-string 2 name) (match-string 1 name))))))

(defun agent-chat-repl-buffer-agent-id (&optional name)
  "Agent id encoded in REPL buffer NAME (default: current buffer name)."
  (cdr (agent-chat-repl-buffer-parse (or name (buffer-name)))))

(defun agent-chat--unpad-identification (elt)
  "ELT with every \"%12b\" mode-line construct replaced by \"%b\".
Keeps the string's text properties (face, keymap, help-echo)."
  (cond
   ((and (stringp elt) (string= elt "%12b"))
    (let ((s (copy-sequence "%b")))
      (set-text-properties 0 (length s) (text-properties-at 0 elt) s)
      s))
   ((and (consp elt) (not (eq (car elt) :eval)))
    (mapcar #'agent-chat--unpad-identification elt))
   (t elt)))

(defun agent-chat-unpad-buffer-identification ()
  "Show this buffer's name in the mode line without padding.
Emacs pads the name to 12 columns (\"%12b\"); *claude-2* is 10, so the
mode line showed two blank columns after it."
  (setq-local mode-line-buffer-identification
              (agent-chat--unpad-identification
               mode-line-buffer-identification)))

(dolist (hook '(claude-repl-mode-hook codex-repl-mode-hook zai-repl-mode-hook
                kimi-repl-mode-hook openai-repl-mode-hook))
  (add-hook hook #'agent-chat-unpad-buffer-identification))

(defun agent-chat-retitle-repl-buffers ()
  "Rename live *PROVIDER-repl:PROVIDER-N* buffers to *PROVIDER-N*.
Also renames Codex invoke traces and updates the buffer-local name
variables the REPL modes keep.  Skips a buffer whose new name is taken."
  (interactive)
  (let ((renamed 0) (skipped nil))
    (dolist (buf (buffer-list))
      (let* ((parsed (agent-chat-repl-buffer-parse (buffer-name buf)))
             (provider (car parsed))
             (aid (cdr parsed))
             (new (and parsed
                       (agent-chat-repl-canonical-buffer-name provider aid))))
        (when (and new (not (string= new (buffer-name buf))))
          (if (get-buffer new)
              (push (buffer-name buf) skipped)
            (with-current-buffer buf
              (rename-buffer new)
              (let ((var (intern (format "%s-repl-buffer-name" provider))))
                (when (local-variable-p var)
                  (set var new)))
              (when (and (equal provider "codex")
                         (local-variable-p 'codex-repl-invoke-buffer-name))
                (let* ((old-inv (symbol-value 'codex-repl-invoke-buffer-name))
                       (new-inv (format "*invoke: %s*" aid))
                       (inv (get-buffer old-inv)))
                  (when (and inv (not (get-buffer new-inv)))
                    (with-current-buffer inv (rename-buffer new-inv)))
                  (unless (and inv (get-buffer old-inv))
                    (set 'codex-repl-invoke-buffer-name new-inv)))))
            (setq renamed (1+ renamed))))))
    (message "Retitled %d REPL buffer%s%s" renamed (if (= renamed 1) "" "s")
             (if skipped (format "; skipped (name taken): %s"
                                 (string-join skipped ", "))
               ""))
    renamed))

(defvar-local agent-chat--thinking-text nil
  "The thinking indicator text, e.g. \"claude is thinking...\".")

(defvar-local agent-chat--thinking-property nil
  "Text property symbol used to mark thinking lines.")

(defvar-local agent-chat--turnline-marker nil
  "Marker at the beginning of the one live turnline.")

(defvar-local agent-chat--turnline-timer nil
  "Timer updating the one live turnline, or nil.")

(defvar-local agent-chat--turnline-phase nil)
(defvar-local agent-chat--turnline-detail nil)
(defvar-local agent-chat--turnline-start-time nil)
(defvar-local agent-chat--turnline-frame 0)

(defvar-local agent-chat--turn-start-time nil
  "Epoch time (float) when the current turn started.")

(defvar-local agent-chat--turn-counter 0
  "Monotonic local turn counter for the current chat buffer.")

(defvar-local agent-chat--current-turn-id nil
  "Local turn ID currently in flight.")

(defvar-local agent-chat--last-flair-turn-id nil
  "Turn ID for which turn-end flair was last rendered.")

(defvar-local agent-chat--turn-git-heads nil
  "Git repo HEAD snapshot captured at the start of the current turn.")

(defvar-local agent-chat--on-turn-end nil
  "Function called with elapsed seconds (float) after each turn completes.
Set by agent-chat-invariants or other modules.")

(defvar-local agent-chat-turn-continued-fn nil
  "Function of no args; non-nil return means the just-finished segment PARKED, so
its finalization (flair + clock + evidence) is DEFERRED and it accumulates into the
unified turn.  The continuation finalizes ONCE (E-repl-continuations within-turn).")

(defvar-local agent-chat--accum-elapsed 0
  "Elapsed seconds carried forward into a unified turn (E-repl-continuations
within-turn model): a deferred parked segment banks its time here so the FINAL
segment renders one totaled flair.")

(defvar-local agent-chat--last-flair-elapsed 0
  "Total elapsed rendered by the most recent turn-end flair.  A continuation reads
this when it absorbs that flair, so the unified turn's time keeps accumulating.")

(defvar-local agent-chat--accum-text ""
  "Assistant output carried forward into a unified turn: a park-continuation prepends
the previous segment's text here, so the FINAL segment's turn-evidence embeds the
WHOLE output (E-repl-continuations within-turn model) — the per-turn pattern tag is
built over the unified text, not just the first segment.")

(defvar-local agent-chat--last-assistant-text ""
  "The complete assistant text of the most recent emitted turn-evidence, for a
continuation to carry forward when it absorbs that segment.")

(defvar-local agent-chat--unified-turn-id nil
  "Evidence id of the first assistant segment in the current unified turn.")

(defvar-local agent-chat--segment-index 0
  "Zero-based index of the next assistant segment in the unified turn.")

(defvar-local agent-chat--unified-segments nil
  "Assistant segment texts accumulated for whole-turn consumers.")

(defvar-local agent-chat--insert-message-hook nil
  "Hook called with (NAME TEXT) before inserting a message.
Functions on this hook may modify TEXT by returning a replacement string.
If a function returns nil, the original TEXT is used.")

(defvar-local agent-chat--streaming-marker nil
  "Point marker for appending streamed agent output.")

(defvar-local agent-chat--streaming-started nil
  "Non-nil when streaming output has started for the current turn.")

(defvar-local agent-chat--streaming-origin nil
  "Marker at the beginning of the in-flight streaming chunk.")

(defvar-local agent-chat--streaming-skip-newline nil
  "Internal flag to suppress newline insertion when committing a stream.")

(defvar-local agent-chat--last-evidence-id nil
  "Last evidence entry ID for the current chat buffer.")

(defvar-local agent-chat--last-evidence-id-pending nil
  "Stable id of the current operator turn's evidence row while its delivery
is still queued in the outbox.  The id is deterministic and the outbox
replays the row until futon1b acknowledges it, so a turn record may carry
it marked `queued' instead of nothing (2026-10-14: a slow futon1b left 50
operator records with no evidence id).  `agent-chat--last-evidence-id'
remains the acknowledged id, which acceptance checks require.")

(defvar-local agent-chat--evidence-session-id nil
  "Session ID associated with `agent-chat--last-evidence-id`.")

(defvar-local agent-chat--last-emitted-session-id nil
  "Last session ID for which a session-start evidence entry was emitted.")

(defvar-local agent-chat--pending-user-turn-text nil
  "User turn text staged until a real session ID is available.")

(defvar-local agent-chat-auto-clock-enabled t
  "Non-nil means explicit resolved turn target mentions may auto-clock the buffer.")

(defcustom agent-chat-edit-activity-clock-enabled t
  "Non-nil means repeated saves to C-/M-/E- mission docs may reclock chats."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-edit-activity-clock-threshold 3
  "Number of saves to one C-/M-/E- mission doc required for edit reclocking."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-edit-activity-clock-window-seconds 600
  "Recent-save window, in seconds, for edit-activity reclocking."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-affect-live-enabled t
  "Non-nil means chat-turn evidence triggers the live affect runner.

The runner is best-effort and non-blocking. It refreshes the materialized
affect JSONL / WM summary, but does not participate in request dispatch."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-affect-live-directory "/home/joe/code/futon0"
  "Working directory for `agent-chat-affect-live-command'."
  :type 'directory
  :group 'agent-chat)

(defcustom agent-chat-affect-live-command
  '("clojure" "-M" "-m" "futon0.rhythm.affect"
    "--live" "--limit" "1000" "--max-transitions" "200")
  "Command used to refresh live affect material after a chat turn.

`agent-chat-emit-turn-evidence!' appends `--evidence-url' and the current
evidence URL to this command."
  :type '(repeat string)
  :group 'agent-chat)

(defvar agent-chat--affect-live-process nil
  "Currently running live affect refresh process, or nil.")

(defvar-local agent-chat--last-auto-clock-witness nil
  "Audit witness for the most recent auto-clock promotion.")

(defvar-local agent-chat--creation-clock-watch-timer nil
  "Timer watching for a just-created mission to become clockable.")

(defvar-local agent-chat--edit-activity-last-reclock-target nil
  "Last target ID reclocked by the edit-activity rule in this chat buffer.")

(defvar agent-chat--edit-activity-save-events (make-hash-table :test 'equal)
  "Recent C-/M-/E- mission doc saves keyed by exact clock target ID.")

(defcustom agent-chat-commit-repo-roots nil
  "Git repo roots scanned for commits made during a chat turn.
When nil, immediate futon* repos under ~/code plus the current
`default-directory' git root are scanned."
  :type '(choice (const nil) (repeat directory))
  :group 'agent-chat)

;;; Display

(defun agent-chat-normalize-clock-id (value)
  "Return normalized clock target VALUE string, or nil for no target."
  (let ((s (cond
            ((null value) nil)
            ((symbolp value) (symbol-name value))
            (t (format "%s" value)))))
    (when s
      (let ((trimmed (string-trim s)))
        (unless (or (string-empty-p trimmed)
                    (member (downcase trimmed)
                            '("nil" "none" "no mission" "no-mission")))
          trimmed)))))

(defun agent-chat-normalize-mission-id (mission)
  "Return normalized MISSION string, or nil for no mission."
  (agent-chat-normalize-clock-id mission))

(defun agent-chat-normalize-campaign-id (campaign)
  "Return normalized CAMPAIGN string, or nil for no campaign."
  (agent-chat-normalize-clock-id campaign))

(defun agent-chat-normalize-excursion-id (excursion)
  "Return normalized EXCURSION string, or nil for no excursion."
  (agent-chat-normalize-clock-id excursion))

(defun agent-chat-normalize-ticket-id (ticket)
  "Return normalized TICKET string, or nil for no ticket."
  (agent-chat-normalize-clock-id ticket))

(defun agent-chat-dispatch-clock-id ()
  "Return the most specific buffer clock id for Agency invoke payloads."
  (or (agent-chat-normalize-ticket-id agent-chat--ticket-id)
      (agent-chat-normalize-excursion-id agent-chat--excursion-id)
      (agent-chat-normalize-mission-id agent-chat--mission-id)
      (agent-chat-normalize-campaign-id agent-chat--campaign-id)))

(defun agent-chat--parse-clock-target-string (target &optional inherit-current)
  "Parse TARGET into (:campaign-id C :mission-id M :excursion-id E :ticket-id T).
When INHERIT-CURRENT is non-nil, mission-, excursion- and ticket-only targets
inherit the current parent path."
  (let ((raw (agent-chat-normalize-clock-id target)))
    (cond
     ((null raw) (list :campaign-id nil :mission-id nil :excursion-id nil
                       :ticket-id nil))
     ((string-match-p "\\(?:›\\|>\\|/\\)" raw)
      (let ((campaign nil)
            (mission nil)
            (excursion nil)
            (ticket nil))
        (dolist (part (split-string raw "\\s-*\\(?:›\\|>\\|/\\)\\s-*" t))
          (let ((id (agent-chat-normalize-clock-id part)))
            (cond
             ((and id (string-prefix-p "C-" id)) (setq campaign id))
             ((and id (string-prefix-p "M-" id)) (setq mission id))
             ((and id (string-prefix-p "E-" id)) (setq excursion id))
             ((and id (string-prefix-p "T-" id)) (setq ticket id))
             ((null campaign) (setq campaign id))
             ((null mission) (setq mission id))
             (t (setq excursion id)))))
        (list :campaign-id campaign :mission-id mission :excursion-id excursion
              :ticket-id ticket)))
     ((string-prefix-p "C-" raw)
      (list :campaign-id raw :mission-id nil :excursion-id nil))
     ((string-prefix-p "M-" raw)
      (list :campaign-id (and inherit-current agent-chat--campaign-id)
            :mission-id raw
            :excursion-id nil))
     ((string-prefix-p "E-" raw)
      (list :campaign-id (and inherit-current agent-chat--campaign-id)
            :mission-id (and inherit-current agent-chat--mission-id)
            :excursion-id raw))
     ((string-prefix-p "T-" raw)
      (list :campaign-id (and inherit-current agent-chat--campaign-id)
            :mission-id (and inherit-current agent-chat--mission-id)
            :excursion-id (and inherit-current agent-chat--excursion-id)
            :ticket-id raw))
     (t
      (list :campaign-id nil :mission-id raw :excursion-id nil)))))

(defun agent-chat-parse-clock-target (target &optional inherit-current)
  "Parse TARGET into a campaign/mission/excursion/ticket plist.
TARGET may be a string, symbol, nil, or plist with :campaign-id/:mission-id/
:excursion-id/:ticket-id."
  (cond
   ((and (listp target) (or (plist-member target :campaign-id)
                            (plist-member target :mission-id)
                            (plist-member target :excursion-id)
                            (plist-member target :ticket-id)
                            (plist-member target :hazel-room-id)
                            (plist-member target :futon-room-address)))
    (list :campaign-id (agent-chat-normalize-campaign-id
                        (plist-get target :campaign-id))
          :mission-id (agent-chat-normalize-mission-id
                       (plist-get target :mission-id))
          :excursion-id (agent-chat-normalize-excursion-id
                         (plist-get target :excursion-id))
          :ticket-id (agent-chat-normalize-ticket-id
                      (plist-get target :ticket-id))
          :hazel-room-id (plist-get target :hazel-room-id)
          :futon-room-address (plist-get target :futon-room-address)))
   (t
    (agent-chat--parse-clock-target-string target inherit-current))))

(defun agent-chat-mission-label ()
  "Return display label for the current campaign/mission/excursion/ticket clock-in."
  (let ((parts (delq nil (list agent-chat--campaign-id
                               agent-chat--mission-id
                               agent-chat--excursion-id
                               agent-chat--ticket-id))))
    (if parts
        (concat (cond
                 (agent-chat--futon-room-address
                  (concat agent-chat--futon-room-address " "))
                 (agent-chat--hazel-room-id "F ?.? "))
                (string-join parts " › "))
      (if agent-chat--hazel-room-id
          (format "Hazel %s"
                  (file-name-nondirectory
                   (directory-file-name
                    (file-name-directory agent-chat--hazel-room-id))))
        "no mission"))))

(defun agent-chat-mission-segment ()
  "Return a compact prompt/header segment for the clock-in path."
  (format "[%s]" (agent-chat-mission-label)))

(defun agent-chat--cost-compact-number (number)
  "Render NUMBER compactly for a cost segment."
  (cond ((>= number 1000000) (format "%.1fm" (/ number 1000000.0)))
        ((>= number 1000) (format "%.0fk" (/ number 1000.0)))
        (t (format "%d" number))))

(defun agent-chat--cost-age (seconds)
  "Render SECONDS as a compact age."
  (let ((seconds (max 0 (floor seconds))))
    (cond ((>= seconds 3600) (format "%dh" (/ seconds 3600)))
          ((>= seconds 60) (format "%dm" (/ seconds 60)))
          (t (format "%ds" seconds)))))

(defun agent-chat--cost-model-label (model mult)
  "Return compact MODEL and MULT label."
  (let ((family (seq-find (lambda (name) (string-match-p name (downcase model)))
                          '("opus" "fable" "sonnet" "haiku"))))
    (when family
      (format "%s x%s" family
              (if (= mult (truncate mult))
                  (number-to-string (truncate mult))
                (format "%.2g" mult))))))

(defcustom agent-chat-compaction-hint-ctx 200000
  "Context size (tokens) at or above which the turn-end flair recommends compaction.
Every API call re-reads the whole context, so past this point a tool-heavy turn
costs several dollars of cache reads before it does any work; compacting drops
the context to a summary and pays for itself within a turn.  nil disables."
  :type '(choice (const nil) integer) :group 'agent-chat)

(defun agent-chat-cost-flair-suffix (&optional basis)
  "What the turn that just finished cost, for the \"Cooked for\" line.
BASIS defaults to `agent-chat--cost-basis'.  Returns \"\" when there is no
priced last turn (fresh session, Codex, Zai, script failure)."
  (let* ((basis (or basis agent-chat--cost-basis))
         (usd (plist-get basis :last_turn_usd))
         (calls (plist-get basis :last_turn_calls))
         (ctx (plist-get basis :ctx)))
    (if (not (and (equal (plist-get basis :vendor) "claude") (numberp usd)))
        ""
      (concat
       (format " · ~$%.2f" usd)
       (when (integerp calls)
         (format " (%d call%s" calls (if (= calls 1) "" "s")))
       (when (and (integerp calls) (numberp ctx))
         (format " · ctx %s" (agent-chat--cost-compact-number ctx)))
       (when (integerp calls)
         (let ((label (and (stringp (plist-get basis :model))
                           (numberp (plist-get basis :mult))
                           (agent-chat--cost-model-label
                            (plist-get basis :model) (plist-get basis :mult)))))
           (concat (when label (format " · %s" label)) ")")))
       (when (numberp (plist-get basis :session_usd))
         (format " · session $%.0f" (plist-get basis :session_usd)))
       ;; Process, not cache: a warm POUCH is a live `claude --print` process
       ;; between turns; "no pouch" means every turn is a cold `claude -p --resume`.
       ;; The cache warm/cold shown elsewhere on this line is the 1h prompt-cache
       ;; TTL, which is what sets the cost; the two are independent.
       (pcase (plist-get basis :pouch)
         ("warm" " · pouch")
         ("none" " · no pouch")
         (_ nil))
       (cond
        ((plist-get basis :autorunner)
         (propertize
          (format " →  autorunner (%s turns without you; auto-compact on)"
                  (plist-get basis :turns-without-operator))
          'face 'agent-chat-autorunner-face))
        ((and agent-chat-compaction-hint-ctx (numberp ctx)
              (>= ctx agent-chat-compaction-hint-ctx))
         " →  Compaction recommended (C-c C-z)"))
       (when (and (plist-get basis :cold)
                  (numberp (plist-get basis :per_turn_cold_usd)))
         (format " · cold — resuming costs ~$%.2f"
                 (plist-get basis :per_turn_cold_usd)))))))

(defun agent-chat-turn-flair-suffix ()
  "Dynamic responsibility and cost text for the current Cooked line."
  (concat (agent-chat-cost-flair-suffix)
          (if (fboundp 'futon-bug-feed-segment)
              (futon-bug-feed-segment agent-chat--agent-id)
            "")))

(defun agent-chat--fetch-pouch-state! (buffer generation)
  "Ask the Agency whether BUFFER's agent runs in a warm pouch; annotate on reply.
GENERATION guards against a reply landing after a newer refresh."
  (let ((agent-id (buffer-local-value 'agent-chat--agent-id buffer))
        (session-id (buffer-local-value 'agent-chat--session-id buffer))
        (base (cond ((buffer-local-value 'claude-repl-api-url buffer))
                    (t agent-chat-agency-base-url))))
    (when (and (stringp agent-id) (stringp base))
      (let ((url (concat (format "%s/api/alpha/agents/%s/pouch"
                                 (string-remove-suffix "/" base)
                                 (url-hexify-string agent-id))
                         (if (and (stringp session-id) (not (string-empty-p session-id)))
                             (concat "?session=" (url-hexify-string session-id))
                           ""))))
        (condition-case nil
            (url-retrieve
             url
             (lambda (status)
               (unwind-protect
                   (unless (plist-get status :error)
                     (goto-char (point-min))
                     (when (re-search-forward "^$" nil t)
                       (let ((data (ignore-errors
                                     (json-parse-buffer :object-type 'plist
                                                        :null-object nil :false-object nil))))
                         (when (and data (buffer-live-p buffer))
                           (with-current-buffer buffer
                             (when (and agent-chat--cost-basis
                                        (= generation agent-chat--cost-refresh-generation))
                               (setq agent-chat--cost-basis
                                     (plist-put agent-chat--cost-basis :pouch
                                                (if (plist-get data :warm) "warm" "none")))
                               (setq agent-chat--cost-basis
                                     (plist-put agent-chat--cost-basis :autorunner
                                                (plist-get data :autorunner)))
                               (setq agent-chat--cost-basis
                                     (plist-put agent-chat--cost-basis :turns-without-operator
                                                (plist-get data :turns-without-operator)))
                               (agent-chat--annotate-turn-flair!)))))))
                 (kill-buffer (current-buffer))))
             nil t t)
          (error nil))))))

(defun agent-chat--cost-mark-cold! (buffer)
  "Flip BUFFER's cost basis to cold and re-annotate its Cooked line."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when agent-chat--cost-basis
        (setq agent-chat--cost-basis (plist-put agent-chat--cost-basis :cold t))
        (agent-chat--annotate-turn-flair!)))))

(defun agent-chat--schedule-cold-notice! ()
  "After a refresh, arrange for the Cooked line to say what resuming will cost
once the prompt cache TTL (`:ttl_s' since `:last_turn_at') has elapsed.
The cache is warm for TTL after the last API call; a turn after that rewrites
the whole context at the write rate (README-costs, lever 3), so the number is
worth seeing before you type."
  (when (timerp agent-chat--cost-cold-timer)
    (cancel-timer agent-chat--cost-cold-timer)
    (setq agent-chat--cost-cold-timer nil))
  (let ((warm (plist-get agent-chat--cost-basis :warm_s))
        (ttl (plist-get agent-chat--cost-basis :ttl_s)))
    (when (and (numberp warm) (numberp ttl))
      (if (>= warm ttl)
          (agent-chat--cost-mark-cold! (current-buffer))
        (setq agent-chat--cost-cold-timer
              (run-at-time (+ 2 (- ttl warm)) nil
                           #'agent-chat--cost-mark-cold! (current-buffer)))))))

(defun agent-chat--annotate-turn-flair! ()
  "Append the last-turn cost to the \"Cooked for\" line just before the prompt.
Idempotent: an earlier suffix on the same line is replaced."
  (let ((suffix (agent-chat-turn-flair-suffix))
        (prompt-pos (and (markerp agent-chat--prompt-marker)
                         (marker-position agent-chat--prompt-marker))))
    (when (and prompt-pos (not (string-empty-p suffix)))
      (save-excursion
        (goto-char prompt-pos)
        (let ((limit (max (point-min) (- prompt-pos 4000))))
          (when (and (re-search-backward
                      (format "^%s for [0-9][0-9ms ]*[0-9ms]"
                              (regexp-quote agent-chat-turnline-complete-label))
                      limit t)
                     ;; Only touch a Cooked line that is the flair block's own:
                     ;; the rule line must follow it and the prompt must follow
                     ;; that.  Anything else is transcript text; leave it.
                     (save-excursion
                       (forward-line 1)
                       (and (looking-at-p "^─+ \\*.*\\*$")
                            (progn (forward-line 1) (= (point) prompt-pos)))))
            (let ((inhibit-read-only t)
                  (face (get-text-property (match-beginning 0) 'face)))
              (goto-char (match-end 0))
              (delete-region (point) (line-end-position))
              ;; Append the line's face rather than replacing faces in SUFFIX:
              ;; the autorunner notice carries its own warning face.
              (let ((s (copy-sequence suffix)))
                (when face (add-face-text-property 0 (length s) face t s))
                (insert s)))))))))

;;;###autoload
(defun agent-chat-cost-adopt-buffer ()
  "Enable turn-cost annotation in a REPL buffer created before this code loaded.
New buffers get `agent-chat--cost-vendor' from `agent-chat-init-buffer'; a
buffer that predates a reload lacks it, so turn-end refreshes return early.
This backfills it from the buffer's mode and kicks one refresh, which annotates
the current \"Cooked for\" line."
  (interactive)
  (let ((spec (pcase major-mode
                ('claude-repl-mode (list "claude" 'claude-repl--build-modeline))
                ('codex-repl-mode (list "codex" 'codex-repl--build-modeline))
                ('zai-repl-mode (list nil 'zai-repl--build-modeline))
                ;; Flat-rate coding subscription: modeline only, no cost vendor.
                ('kimi-repl-mode (list nil 'kimi-repl--build-modeline))
                (_ (user-error "Not an agent REPL buffer: %s" major-mode)))))
    (setq-local agent-chat--modeline-fn (cadr spec))
    (setq-local agent-chat--cost-vendor (car spec))
    (if (car spec)
        (progn (agent-chat-refresh-cost-basis! (car spec) agent-chat--session-id)
               (message "agent-chat: cost segment adopted (%s); refresh running" (car spec)))
      (message "agent-chat: %s is unpriced; modeline adopted only" major-mode))))

(defun agent-chat-cost-segment ()
  "Return the current session's compact marginal-cost segment."
  (let* ((basis agent-chat--cost-basis)
         (vendor (plist-get basis :vendor))
         (ctx (plist-get basis :ctx))
         (warm (plist-get basis :warm_s)))
    (if (not (and basis (member vendor '("claude" "codex"))
                  (numberp ctx) (numberp warm)))
        ""
      (let ((parts (list (format "ctx %s" (agent-chat--cost-compact-number ctx))
                         (format "%s %s"
                                 (if (plist-get basis :cold) "cold" "warm")
                                 (agent-chat--cost-age warm)))))
        (when (equal vendor "claude")
          (let ((label (and (stringp (plist-get basis :model))
                            (numberp (plist-get basis :mult))
                            (agent-chat--cost-model-label
                             (plist-get basis :model) (plist-get basis :mult)))))
            (when label (push label parts)))
          (let ((price (if (plist-get basis :cold)
                           (plist-get basis :per_turn_cold_usd)
                         (plist-get basis :per_turn_usd))))
            (when (numberp price)
              (setq parts
                    (append parts
                            (list (format "%s~$%.2f%s"
                                          (if (plist-get basis :cold) "next " "")
                                          price
                                          (if (plist-get basis :cold) "" "/turn")))))))
          (when (and (numberp (plist-get basis :session_usd))
                     (integerp (plist-get basis :turns)))
            (setq parts (append parts
                                (list (format "$%.0f / %dt"
                                              (plist-get basis :session_usd)
                                              (plist-get basis :turns)))))))
        (string-join parts " · ")))))

(defun agent-chat--cost-fail! (buffer detail)
  "Clear cost state in BUFFER and report DETAIL once."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq agent-chat--cost-basis nil)
      (unless agent-chat--cost-error-reported
        (setq agent-chat--cost-error-reported t)
        (message "agent-chat cost basis unavailable: %s" detail))
      (agent-chat--update-modeline-line!)
      (force-mode-line-update t))))

(defun agent-chat--update-modeline-line! ()
  "Refresh the rendered REPL modeline line in the current buffer."
  (when (and (functionp agent-chat--modeline-fn)
             (markerp agent-chat--modeline-start)
             (marker-position agent-chat--modeline-start)
             (markerp agent-chat--modeline-end)
             (marker-position agent-chat--modeline-end))
    (let ((inhibit-read-only t)
          (start (marker-position agent-chat--modeline-start))
          (end (marker-position agent-chat--modeline-end)))
      ;; The modeline is one line.  A region spanning more than that means a
      ;; marker has drifted; re-anchor END to START's line instead of deleting
      ;; whatever lies between them, which once was the whole transcript.
      (save-excursion
        (goto-char start)
        (let ((line-end (line-beginning-position 2)))
          (unless (and (<= start end) (<= end line-end))
            (message "agent-chat: modeline end marker drifted (%d, expected <= %d); re-anchored"
                     end line-end)
            (setq end line-end))))
      (save-excursion
        (delete-region start end)
        (goto-char start)
        (insert (propertize (format "  %s\n" (funcall agent-chat--modeline-fn))
                            'face 'font-lock-comment-face))
        ;; Both markers sit at START after the delete and neither advances on
        ;; insert, so without this the next render inserts a second line.
        (set-marker agent-chat--modeline-end (point))))))

(defun agent-chat--cost-start-process! (buffer vendor sid full generation)
  "Start a FULL or fast cost process for BUFFER, VENDOR and SID."
  (let ((output (generate-new-buffer " *agent-chat-cost*"))
        (command (append (list "python3" agent-chat-cost-script
                               "--session" sid "--vendor" vendor)
                         (unless full (list "--fast")) (list "--json"))))
    (condition-case err
        (make-process
         :name "agent-chat-session-cost" :buffer output :command command
         :noquery t :connection-type 'pipe
         :sentinel
         (lambda (process _event)
           (when (memq (process-status process) '(exit signal))
             (unwind-protect
                 (if (and (= (process-exit-status process) 0)
                          (buffer-live-p buffer))
                     (condition-case parse-err
                         (let ((data (with-current-buffer output
                                       (json-parse-string
                                        (buffer-string) :object-type 'plist
                                        :array-type 'list :null-object nil
                                        :false-object nil))))
                           (with-current-buffer buffer
                             (when (and full (equal sid agent-chat--cost-session-id))
                               (setq agent-chat--cost-full-basis data
                                     agent-chat--cost-last-full-at (float-time)
                                     agent-chat--cost-turns-since-full 0
                                     agent-chat--cost-full-pending nil))
                             (when (= generation agent-chat--cost-refresh-generation)
                               (unless full
                                 (when agent-chat--cost-full-basis
                                   (dolist (key '(:session_usd :turns))
                                     (when (plist-member agent-chat--cost-full-basis key)
                                       (setq data (plist-put data key
                                                             (plist-get agent-chat--cost-full-basis key)))))))
                               (setq agent-chat--cost-basis data
                                     agent-chat--cost-error-reported nil)
                               (agent-chat--annotate-turn-flair!)
                               (agent-chat--schedule-cold-notice!)
                               (agent-chat--fetch-pouch-state! buffer generation)
                               (force-mode-line-update t))))
                       (error (agent-chat--cost-fail!
                               buffer (error-message-string parse-err))))
                   (progn
                     (when (and full (buffer-live-p buffer))
                       (with-current-buffer buffer
                         (setq agent-chat--cost-full-pending nil)))
                     (agent-chat--cost-fail!
                      buffer (string-trim
                              (with-current-buffer output (buffer-string))))))
               (when (buffer-live-p output) (kill-buffer output))))))
      (error
       (kill-buffer output)
       (when (and full (buffer-live-p buffer))
         (with-current-buffer buffer
           (setq agent-chat--cost-full-pending nil)))
       (agent-chat--cost-fail! buffer (error-message-string err))))))

(defun agent-chat-refresh-cost-basis! (vendor sid)
  "Asynchronously refresh the marginal cost basis for VENDOR and SID."
  (when (and (member vendor '("claude" "codex"))
             (stringp sid) (not (string-empty-p sid)))
    (unless (equal sid agent-chat--cost-session-id)
      (setq agent-chat--cost-session-id sid
            agent-chat--cost-basis nil
            agent-chat--cost-full-basis nil
            agent-chat--cost-turns-since-full 0
            agent-chat--cost-last-full-at nil
            agent-chat--cost-full-pending nil))
    (let* ((buffer (current-buffer))
           (generation (cl-incf agent-chat--cost-refresh-generation))
           (full-due (and (not agent-chat--cost-full-pending)
                          (or (null agent-chat--cost-last-full-at)
                              (>= agent-chat--cost-turns-since-full 9)
                              (>= (- (float-time) agent-chat--cost-last-full-at) 300)))))
      (cl-incf agent-chat--cost-turns-since-full)
      (agent-chat--cost-start-process! buffer vendor sid nil generation)
      (when full-due
        (setq agent-chat--cost-full-pending t)
        (agent-chat--cost-start-process! buffer vendor sid t generation)))))

(defun agent-chat--format-duration (seconds)
  "Return a compact duration string for SECONDS."
  (let* ((total (max 0 (floor (or seconds 0))))
         (minutes (/ total 60))
         (secs (% total 60)))
    (if (> minutes 0)
        (format "%dm %02ds" minutes secs)
      (format "%ds" secs))))

(defun agent-chat--turn-flair-width ()
  "Return display width for the transcript turn-end flair."
  ;; `window-max-chars-per-line', not `window-body-width': it subtracts the
  ;; columns taken by `display-line-numbers-mode' and the continuation glyph,
  ;; so the rule does not wrap when line numbers are on (Joe, 2026-09-28).
  (max 40
       (or (when-let* ((win (get-buffer-window (current-buffer))))
             (window-max-chars-per-line win))
           fill-column
           80)))

(defconst agent-chat--prompt-regexp
  "^\\(?:\\$[^[:space:]>]+\\)?> "
  "Tight line-start regexp for a plain or prefixed agent prompt.")

(defun agent-chat--valid-prompt-line-p (value)
  "Return non-nil when VALUE is exactly a supported prompt string."
  (and (stringp value)
       (string-match-p "\\`\\(?:\\$[^[:space:]>]+\\)?> \\'" value)))

(defvar-local agent-chat--prefetched-prompt-line nil
  "Prompt fetched in the background at turn start, applied at turn end.")

(defvar-local agent-chat--done-prompt-line nil
  "This turn's prompt, delivered with the invoke's done event (P7a-1e).
Preferred over `agent-chat--prefetched-prompt-line', which shows the previous
turn's pattern; kept separate so a late prefetch cannot overwrite it.")

(defvar-local agent-chat--shown-offer-ids nil
  "Offer act ids whose structured choices were shown in this buffer.")

(defun agent-chat-note-done-prompt-line (event)
  "Keep the prompt line carried by a done EVENT (an alist), if it is valid.
REPL files call this behind `fboundp', so an older loaded agent-chat is safe."
  (let ((prompt (alist-get 'prompt-line event)))
    (when (agent-chat--valid-prompt-line-p prompt)
      (setq agent-chat--done-prompt-line prompt))))

(defun agent-chat--prompt-line-url ()
  "Return the exact-seat prompt-line URL, or nil when it must not be fetched."
  (when (and agent-chat-prompt-line-enabled
             (stringp agent-chat--agent-id)
             (not (string-empty-p agent-chat--agent-id))
             (stringp agent-chat--session-id)
             (not (string-empty-p agent-chat--session-id))
             (not (equal agent-chat--session-id "pending")))
    (format "%s/api/alpha/prompt-line?agent=%s&session=%s"
            (string-remove-suffix "/" agent-chat-agency-base-url)
            (url-hexify-string agent-chat--agent-id)
            (url-hexify-string agent-chat--session-id))))

(defun agent-chat--parse-prompt-line-payload ()
  "Return a valid prompt-line payload from the current HTTP response, or nil."
  (goto-char (point-min))
  (when (and (boundp 'url-http-response-status)
             (eql url-http-response-status 200)
             (re-search-forward "\r?\n\r?\n" nil t))
    ;; The body arrives as raw UTF-8 octets; decode before parsing
    ;; or a pattern id such as 象/诺必践 renders as mojibake.
    (let* ((json-object-type 'alist)
           (json-array-type 'list)
           (payload (json-read-from-string
                     (decode-coding-string
                      (buffer-substring-no-properties (point) (point-max))
                      'utf-8)))
           (prompt (alist-get 'prompt payload)))
      (when (agent-chat--valid-prompt-line-p prompt) payload))))

(defun agent-chat--parse-prompt-line-response ()
  "Return the valid prompt in the current HTTP response buffer, or nil."
  (when-let* ((payload (agent-chat--parse-prompt-line-payload)))
    (alist-get 'prompt payload)))

(defun agent-chat--show-offer-detail! (payload)
  "Show exact-seat offer detail from prompt-line PAYLOAD once in this buffer."
  (when (and (listp payload) (fboundp 'agent-chat-insert-message))
    (dolist (segment (alist-get 'segments payload))
      (when (equal "offer" (format "%s" (alist-get 'segment/id segment)))
        (let* ((basis (alist-get 'segment/basis segment))
               (scope (alist-get 'scope basis))
               (offer-id (alist-get 'evidence-ref basis))
               (detail (alist-get 'segment/detail segment)))
          (when (and (stringp offer-id)
                     (equal agent-chat--agent-id (alist-get 'agent-id scope))
                     (equal agent-chat--session-id (alist-get 'session-id scope))
                     (listp detail) (cl-every #'stringp detail)
                     (not (member offer-id agent-chat--shown-offer-ids)))
            (push offer-id agent-chat--shown-offer-ids)
            (agent-chat-insert-message "system" (string-join detail "\n"))))))))

(defun agent-chat--fetch-prompt-line ()
  "Fetch the exact-seat prompt-line, or nil on any unavailable condition."
  (when-let* ((url (agent-chat--prompt-line-url)))
    (let ((chat-buffer (current-buffer))
          (url-request-method "GET")
          (timeout (max 0.01 (min 0.3 (or agent-chat-prompt-line-timeout 0.3))))
          response-buffer payload)
      (unwind-protect
          (when (setq response-buffer
                      (url-retrieve-synchronously url t t timeout))
            (with-current-buffer response-buffer
              (setq payload (agent-chat--parse-prompt-line-payload))))
        (when (buffer-live-p response-buffer)
          (kill-buffer response-buffer)))
      (when (and payload (buffer-live-p chat-buffer))
        (with-current-buffer chat-buffer (agent-chat--show-offer-detail! payload)))
      (alist-get 'prompt payload))))

(defun agent-chat--prefetch-prompt-line! ()
  "Fetch the prompt line in the background; turn end applies it without waiting.
The server renders the previous turn's retrieval, which is already known when a
turn starts, so fetching then lets the prompt land with the turn-end flair."
  (setq agent-chat--prefetched-prompt-line nil)
  (when-let* ((url (agent-chat--prompt-line-url)))
    (let ((chat-buffer (current-buffer))
          (url-request-method "GET"))
      (condition-case nil
          (url-retrieve
           url
           (lambda (status)
             (let* ((payload (and (not (plist-get status :error))
                                  (condition-case nil
                                      (agent-chat--parse-prompt-line-payload)
                                    (error nil))))
                    (prompt (alist-get 'prompt payload)))
               (kill-buffer (current-buffer))
               (when (and prompt (buffer-live-p chat-buffer))
                 (with-current-buffer chat-buffer
                   (agent-chat--show-offer-detail! payload)
                   (setq agent-chat--prefetched-prompt-line prompt)))))
           nil t t)
        (error nil)))))

(defun agent-chat--prompt-line ()
  "Return the fetched prompt, failing soft to the historical plain prompt."
  (condition-case nil
      (or (agent-chat--fetch-prompt-line) "> ")
    (error "> ")))

(defun agent-chat--prompt-end-at-point ()
  "Return the end of a prompt beginning at point, or nil."
  (when (looking-at agent-chat--prompt-regexp)
    (match-end 0)))

(defun agent-chat--last-line-p ()
  "Return non-nil when point is on the buffer's last line."
  (= (line-beginning-position)
     (save-excursion (goto-char (point-max)) (line-beginning-position))))

(defun agent-chat--live-prompt-end-at-point ()
  "Return prompt end when point identifies the live prompt, else nil.
An existing input marker permits multiline pending input; without that exact
boundary, only a prompt on the buffer's last line is accepted."
  (when-let* ((end (agent-chat--prompt-end-at-point)))
    (when (or (agent-chat--last-line-p)
              (and (markerp agent-chat--input-start)
                   (= end (marker-position agent-chat--input-start))))
      end)))

(defun agent-chat--insert-prompt (&optional face prompt)
  "Insert PROMPT (default: the rendered prompt line) at point, read-only, in FACE.
Read-only because the prompt is the wall between typed input and the
transcript: \"M-12 M-DEL\" at the input line once killed backward through
\"> \", the turn-end rule and half the Cooked line, leaving claude-10 with no
prompt (2026-09-24).  Not front-sticky, so messages still insert at
`agent-chat--prompt-marker' just before it; rear-nonsticky, so typed input
after it is neither read-only nor prompt-faced.  Face as a TEXT-PROPERTY, not
an overlay: as an overlay it ballooned to span the whole buffer once the
text-face overlays were removed, painting everything prompt-face orange
\(2026-07-02)."
  (let ((start (point))
        (prompt (or prompt (agent-chat--prompt-line))))
    (setq agent-chat--expected-prompt prompt)
    (insert prompt)
    (add-text-properties
     start (point)
     `(face ,(or face 'agent-chat-prompt-face)
       read-only "Agent REPL prompt is read-only; type after its final \"> \""
       rear-nonsticky (face read-only)))))

(defun agent-chat--repair-input-properties! ()
  "Keep prompt-only text properties out of pending operator input.

The prompt's final space can be displaced to the end of pending input when a
command inserts immediately before that read-only character.  The input marker
still identifies the correct text, but point then sits after a read-only space
and further typing fails, making the input look as though it became part of the
prompt.  Prompt protection belongs only before `agent-chat--input-start'; strip
it anywhere at or after that boundary."
  (when-let* ((start (and (markerp agent-chat--input-start)
                          (marker-position agent-chat--input-start))))
    (when (< start (point-max))
      (let ((inhibit-read-only t))
        (remove-list-of-text-properties
         start (point-max) '(read-only rear-nonsticky))))))

(defun agent-chat--repair-live-prompt! ()
  "Restore the protected prompt boundary after the preceding command.

Some whitespace commands bind `inhibit-read-only' and can remove the final
space from the prompt.  Once that happens, subsequent insertion occurs between
the prompt characters (or pushes a protected prompt character through the
pending input).  `read-only' alone therefore cannot maintain the boundary.

The prompt marker and `agent-chat--expected-prompt' identify the authority.
When the text or protection at that position differs, retain every
non-prompt character as operator input, redraw the exact prompt, and put
`agent-chat--input-start' immediately after it."
  (when-let* ((expected (and (stringp agent-chat--expected-prompt)
                             agent-chat--expected-prompt))
              (marker-start (and (markerp agent-chat--prompt-marker)
                                 (marker-position agent-chat--prompt-marker)))
              (start (if (and marker-start
                              (memq (char-after marker-start) '(?$ ?>)))
                         marker-start
                       (and (markerp agent-chat--input-start)
                            (marker-position agent-chat--input-start)
                            (save-excursion
                              (goto-char agent-chat--input-start)
                              (line-beginning-position))))))
    (let* ((end (min (point-max) (+ start (length expected))))
           (intact (and (= (- end start) (length expected))
                        (equal expected
                               (buffer-substring-no-properties start end))
                        (text-property-not-all start end 'read-only nil))))
      (if intact
          (progn
            (unless (markerp agent-chat--input-start)
              (setq agent-chat--input-start (copy-marker end nil)))
            (set-marker agent-chat--input-start end)
            (agent-chat--repair-input-properties!))
        (let ((inhibit-read-only t)
              (input "")
              (prompt-property
               "Agent REPL prompt is read-only; type after its final \"> \""))
          ;; Remove surviving prompt characters wherever a failed edit pushed
          ;; them in the pending-input region.  Ordinary input never carries
          ;; this exact property value.
          (let ((pos start))
            (while (< pos (point-max))
              (unless (equal (get-text-property pos 'read-only)
                             prompt-property)
                (setq input (concat input (string (char-after pos)))))
              (setq pos (1+ pos))))
          (delete-region start (point-max))
          (goto-char start)
          (agent-chat--insert-prompt nil expected)
          (setq agent-chat--input-start (copy-marker (point) nil))
          (insert input)
          (set-marker agent-chat--prompt-marker start)
          (set-marker-insertion-type agent-chat--prompt-marker t))))))

(defun agent-chat-beginning-of-line (&optional n)
  "Move to the start of the input, as C-a does in `shell-mode'.
On the prompt line with point after the prompt, go to just after the
prompt (`agent-chat--input-start'), and stay there if already there.
With point inside the prompt, or on any other line, behave as
`move-beginning-of-line', so the prompt text itself is still reachable by
moving into it first.  N as for `move-beginning-of-line'.

A command rather than a `field' property on the prompt: a field would
also constrain `line-beginning-position' and `beginning-of-line', which
`agent-chat--refresh-prompt-line!' uses to find where the prompt starts."
  (interactive "^p")
  (let ((input-start (and (markerp agent-chat--input-start)
                          (marker-position agent-chat--input-start))))
    (if (and input-start
             (or (null n) (= n 1))
             (>= (point) input-start)
             (= (line-number-at-pos (point)) (line-number-at-pos input-start)))
        (goto-char input-start)
      (move-beginning-of-line n))))

(defun agent-chat--refresh-prompt-line! (&optional prompt)
  "Redraw the live prompt with the prefetched prompt line, keeping input.
The prompt is drawn once when the buffer opens and messages insert above it,
so without this the prefix would never change. The prompt value was fetched at
turn start, so it changes in the same redisplay as the turn-end flair. An offer
marker starts one bounded asynchronous detail read; it never delays redraw.
If the prefetch has not arrived, the prompt
is left as it is.  With PROMPT, draw that instead; turn start uses \"> \" so a
sent turn does not leave the previous pattern on the last line.  The new prompt is inserted
before the old one and the old one then deleted, so the input marker, point and
window points all end up after the new prompt with typed input untouched."
  (when (and (markerp agent-chat--input-start)
             (marker-position agent-chat--input-start))
    ;; The prompt is the text from the start of the input line to input-start.
    ;; In a fresh buffer the prompt marker sits above the separator line, so it
    ;; cannot be used to find the prompt.
    (let* ((end (marker-position agent-chat--input-start))
           (start (save-excursion (goto-char end) (line-beginning-position)))
           (marker-at-start (and (markerp agent-chat--prompt-marker)
                                 (eql (marker-position agent-chat--prompt-marker)
                                      start))))
      (when (and (< start end)
                 (save-excursion
                   (goto-char start)
                   (eql (agent-chat--prompt-end-at-point) end)))
        (let ((new (or prompt agent-chat--done-prompt-line
                       agent-chat--prefetched-prompt-line)))
          (unless prompt
            (setq agent-chat--done-prompt-line nil
                  agent-chat--prefetched-prompt-line nil))
          (unless (or (null new)
                      (equal new (buffer-substring-no-properties start end)))
            (let ((inhibit-read-only t)
                  (face (get-text-property start 'face)))
              (save-excursion
                (goto-char start)
                (agent-chat--insert-prompt face new)
                (delete-region (point) (+ (point) (- end start))))
              ;; An insertion-type-t prompt marker at START rode past the
              ;; new text; put it back.  The separator marker is type nil.
              (when marker-at-start
                (set-marker agent-chat--prompt-marker start)))))))
    ;; A same-turn offer first appears in the done-event prompt as `!`; fetch
    ;; its structured segment asynchronously so Joe sees its choices before
    ;; answering. The exact-seat shown set makes repeated refreshes harmless.
    (agent-chat--repair-input-properties!)
    (when (and agent-chat-prompt-line-enabled
               (save-excursion
                 (goto-char (marker-position agent-chat--input-start))
                 (beginning-of-line)
                 (looking-at-p "^\\$[^[:space:]>]*!.*> ")))
      (agent-chat--prefetch-prompt-line!))))

(defun agent-chat--ensure-prompt-markers! ()
  "Ensure prompt markers are usable, repairing from the live prompt if needed."
  (let (prompt-pos)
    (when-let* ((marker-pos (and (markerp agent-chat--prompt-marker)
                                (marker-position agent-chat--prompt-marker))))
      (save-excursion
        (goto-char marker-pos)
        (cond
         ((agent-chat--live-prompt-end-at-point)
          (setq prompt-pos marker-pos))
         ((looking-at-p "^─+$")
          (forward-line 1)
          (when (agent-chat--live-prompt-end-at-point)
            (setq prompt-pos (line-beginning-position)))))))
    (unless prompt-pos
      ;; The prompt is always the LAST line of the buffer (typed input may follow
      ;; "> " on that line).  A "^> " line anywhere else is a markdown blockquote
      ;; in transcript text; accepting one hijacks the prompt into the middle of
      ;; the transcript (claude-13, 2026-08-22).  If no last-line prompt exists,
      ;; recreate one at the end rather than guess.
      (save-excursion
        (goto-char (point-max))
        (forward-line 0)
        (if (agent-chat--prompt-end-at-point)
            (setq prompt-pos (point))
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (unless (bolp) (insert "\n"))
            (setq prompt-pos (point))
            (agent-chat--insert-prompt)))))
    (when prompt-pos
      (setq agent-chat--prompt-marker (copy-marker prompt-pos t))
      (setq agent-chat--separator-start (copy-marker prompt-pos))
      (set-marker-insertion-type agent-chat--prompt-marker t)
      (save-excursion
        (goto-char prompt-pos)
        (setq agent-chat--input-start
              (copy-marker (or (agent-chat--prompt-end-at-point) prompt-pos) nil)))
      (set-marker-insertion-type agent-chat--input-start nil)))
  (and (markerp agent-chat--prompt-marker)
       (marker-position agent-chat--prompt-marker)))

(defun agent-chat--delete-existing-turn-flair-before-prompt ()
  "Delete an existing Cooked/rule flair block immediately before the prompt."
  (let ((prompt-pos (and (markerp agent-chat--prompt-marker)
                         (marker-position agent-chat--prompt-marker))))
    (when prompt-pos
      (save-excursion
        (goto-char prompt-pos)
        (let ((end prompt-pos)
              (start nil)
              (keep-scanning t))
          (while (and keep-scanning
                      (> (line-beginning-position) (point-min)))
            (forward-line -1)
            (if (or (looking-at-p
                     (format "^%s for "
                             (regexp-quote agent-chat-turnline-complete-label)))
                    (looking-at-p "^─+ \\*.*\\*$")
                    (looking-at-p "^─+$"))
                (setq start (line-beginning-position))
              (setq keep-scanning nil)))
          (when start
            (delete-region start end)
            (set-marker agent-chat--prompt-marker start)
            (when (markerp agent-chat--separator-start)
              (set-marker agent-chat--separator-start start))))))))

(defun agent-chat--insert-turn-end-flair (&optional elapsed)
  "Render the transcript turn-end clock-in flair before the input prompt."
  (when (agent-chat--ensure-prompt-markers!)
    (let* ((inhibit-read-only t)
           (label (format "*%s*" (agent-chat-mission-label)))
           (width (agent-chat--turn-flair-width))
           (rule-count (max 1 (- width (string-width label) 1)))
           (rule (make-string rule-count ?─)))
      (save-excursion
        (goto-char (marker-position agent-chat--prompt-marker))
        (agent-chat--delete-existing-turn-flair-before-prompt)
        (goto-char (marker-position agent-chat--prompt-marker))
        ;; The initial buffer has a plain separator before the prompt.  Once
        ;; turn flair takes over, the marker lives immediately before the
        ;; prompt line and new flair is inserted as transcript text.
        (when (looking-at-p "^─+$")
          (delete-region (line-beginning-position)
                         (min (point-max) (1+ (line-end-position)))))
        (when (numberp elapsed)
          (insert (propertize (format "%s for %s%s\n"
                                      agent-chat-turnline-complete-label
                                      (agent-chat--format-duration elapsed)
                                      (agent-chat-turn-flair-suffix))
                              'face 'agent-chat-turn-flair-face)))
        (insert (propertize rule 'face 'agent-chat-turn-flair-face)
                " "
                (propertize label 'face 'agent-chat-turn-flair-target-face)
                "\n")
        (let ((prompt-start (point)))
          (set-marker agent-chat--prompt-marker prompt-start)
          (when (markerp agent-chat--separator-start)
            (set-marker agent-chat--separator-start prompt-start))
          (set-marker-insertion-type agent-chat--prompt-marker t))))
    (agent-chat--refresh-prompt-line!)))

(defcustom agent-chat-sync-clock-from-server t
  "Non-nil means the repl reflects the agency's durable auto-clock on turn-end.
The agent's tool-edits feed a durable clock server-side (C-cascade-real D1/O3);
this pulls it into the buffer so the displayed mission tracks actual work rather
than a disconnected Emacs-side clock."
  :type 'boolean
  :group 'agent-chat)

(defun agent-chat--sync-clock-from-server! ()
  "Reflect this session's durable agency auto-clock in the buffer (C-cascade-real
D1/O3): on turn-end the repl shows the clock the agent's tool-edits feed, not a
disconnected Emacs-side clock.  Synchronous (fast in-RAM server read, 1s cap) and
failure-isolated; a no-op when disabled or without an agent name.  NOTE: kept
synchronous on purpose — its bounded event-loop spin settles the buffer so the
turn-end flair lands after the response (async'ing it drifted the flair).  The
real freeze was the poller, now async."
  (when (and agent-chat-sync-clock-from-server agent-chat--agent-name)
    (ignore-errors
      (let* ((aid (or agent-chat--agent-id agent-chat--agent-name))
             (sid agent-chat--session-id)
             (url (format "%s/api/alpha/agent-clock?agent-id=%s%s"
                          agent-chat-agency-base-url
                          (url-hexify-string aid)
                          (if (and sid (stringp sid))
                              (format "&session-id=%s" (url-hexify-string sid))
                            "")))
             (resp-buf (futon-url-retrieve-synchronously url 1))
             (body nil))
        (when resp-buf
          (with-current-buffer resp-buf
            (goto-char (point-min))
            (when (search-forward "\n\n" nil t)
              (setq body (buffer-substring-no-properties (point) (point-max)))))
          (kill-buffer resp-buf))
        (when body
          (let* ((data (json-parse-string body :object-type 'alist))
                 (camp (alist-get 'campaign-id data))
                 (mis  (alist-get 'mission-id data))
                 (exc  (alist-get 'excursion-id data))
                 (tkt  (alist-get 'ticket-id data))
                 (room (alist-get 'hazel-room-id data))
                 (address (alist-get 'futon-room-address data))
                 (camp (and (stringp camp) camp))
                 (mis  (and (stringp mis) mis))
                 (exc  (and (stringp exc) exc))
                 (tkt  (and (stringp tkt) tkt))
                 (room (and (stringp room) room))
                 (address (and (stringp address) address)))
            ;; Only apply a non-empty server clock that differs from the buffer's,
            ;; so an unclocked session (or a server with no record) never clobbers.
            (when (and (eq t (alist-get 'ok data))
                       (not agent-chat--clock-manual-pending)
                       (or camp mis exc tkt room address)
                       (not (and (equal camp agent-chat--campaign-id)
                                 (equal mis agent-chat--mission-id)
                                 (equal exc agent-chat--excursion-id)
                                 (equal tkt agent-chat--ticket-id)
                                 (equal room agent-chat--hazel-room-id)
                                 (equal address agent-chat--futon-room-address))))
              (agent-chat-set-clock!
               (list :campaign-id camp :mission-id mis :excursion-id exc
                     :ticket-id tkt :hazel-room-id room
                     :futon-room-address address)
               nil t))))))))

(defun agent-chat-finish-turn! (&optional elapsed continued)
  "Run shared turn-end behavior with optional ELAPSED seconds.
When CONTINUED is non-nil the segment PARKED: DEFER the flair + clock and just bank
the elapsed, so the whole unified turn finalizes ONCE (E-repl-continuations)."
  (unless agent-chat--current-turn-id
    (setq agent-chat--current-turn-id
          (format "%s-turn-%d-%s"
                  (or agent-chat--agent-id agent-chat--agent-name "agent")
                  (or agent-chat--turn-counter 0)
                  (or agent-chat--turn-start-time (float-time)))))
  (agent-chat-turnline-finish)
  (unless (and agent-chat--current-turn-id
               (equal agent-chat--current-turn-id agent-chat--last-flair-turn-id))
    (let ((duration (or elapsed
                        (and agent-chat--turn-start-time
                             (- (float-time) agent-chat--turn-start-time))
                        0)))
      (setq agent-chat--turn-start-time nil)
      (when (functionp agent-chat--on-turn-end)
        (condition-case turn-err
            (funcall agent-chat--on-turn-end duration)
          (error
           (message "agent-chat turn-end hook error: %s"
                    (error-message-string turn-err)))))
      (if continued
          ;; Parked segment of a unified turn: DEFER finalization — no flair, no
          ;; clock read; just bank the elapsed.  The continuation finalizes once.
          (setq agent-chat--accum-elapsed (+ (or agent-chat--accum-elapsed 0) duration))
        ;; Final segment: pull the durable auto-clock (bounded synchronous read whose
        ;; event-loop spin also settles the buffer so the flair lands after the
        ;; response), then render ONE flair with the whole turn's total (D1/O3).
        (agent-chat--sync-clock-from-server!)
        (let ((total (+ (or agent-chat--accum-elapsed 0) duration)))
          (agent-chat--insert-turn-end-flair total)
          (setq agent-chat--last-flair-elapsed total)
          (setq agent-chat--accum-elapsed 0))
        (agent-chat-refresh-cost-basis! agent-chat--cost-vendor
                                        agent-chat--session-id))
      (setq agent-chat--last-flair-turn-id agent-chat--current-turn-id))))

(defun agent-chat-set-clock! (target &optional inherit-current suppress-callback)
  "Clock the current chat buffer into TARGET, or clear with nil/blank.
TARGET may be C-*, M-*, E-*, T-*, or a C-* > M-* > E-* > T-* path.  With
INHERIT-CURRENT, mission-, excursion- and ticket-only targets keep the
current parent path.  When SUPPRESS-CALLBACK is non-nil, do not call
`agent-chat--clock-change-fn'."
  (let ((parsed (agent-chat-parse-clock-target target inherit-current)))
    (setq agent-chat--campaign-id (plist-get parsed :campaign-id))
    (setq agent-chat--mission-id (plist-get parsed :mission-id))
    (setq agent-chat--excursion-id (plist-get parsed :excursion-id))
    (setq agent-chat--ticket-id (plist-get parsed :ticket-id))
    (setq agent-chat--hazel-room-id (plist-get parsed :hazel-room-id))
    (setq agent-chat--futon-room-address (plist-get parsed :futon-room-address)))
  (agent-chat--update-session-header-line)
  (unless suppress-callback
    (setq agent-chat--clock-manual-pending t))
  (when (and (not suppress-callback)
             (functionp agent-chat--clock-change-fn))
    (condition-case clock-err
        (funcall agent-chat--clock-change-fn)
      ((error quit)
       (message "agent-chat clock change callback warning: %s"
                (error-message-string clock-err)))))
  (list :campaign-id agent-chat--campaign-id
        :mission-id agent-chat--mission-id
        :excursion-id agent-chat--excursion-id
        :ticket-id agent-chat--ticket-id))

(defun agent-chat-set-mission! (mission)
  "Clock the current chat buffer into MISSION, or clear with nil/blank."
  (agent-chat-set-clock! mission))

(defun agent-chat-read-clock-target (&optional prompt)
  "Read a campaign/mission/excursion/ticket target from the minibuffer; blank clears it."
  (let ((input (read-string
                (or prompt "Clock target (C-*, M-*, E-*, T-*, C-* > M-* > E-*, blank for no mission): "))))
    (agent-chat-parse-clock-target input t)))

(defun agent-chat-read-mission (&optional prompt)
  "Read a campaign/mission target from the minibuffer; blank means no mission."
  (agent-chat-read-clock-target prompt))

(defun agent-chat-clock-in (target)
  "Clock the current running chat buffer into TARGET.
TARGET may be a campaign, mission, excursion, ticket, path, or blank."
  (interactive (list (agent-chat-read-clock-target)))
  (agent-chat-set-clock! target t)
  (message "clocked in: %s" (agent-chat-mission-label)))

(defun agent-chat-excurse (excursion)
  "Clock an EXCURSION under the current campaign/mission path."
  (interactive (list (agent-chat-normalize-excursion-id
                      (read-string "Excursion (E-*, blank to clear): "))))
  (if excursion
      (agent-chat-set-clock!
       (list :campaign-id agent-chat--campaign-id
             :mission-id agent-chat--mission-id
             :excursion-id excursion)
       t)
    (agent-chat-clear-excursion))
  (message "clocked in: %s" (agent-chat-mission-label)))

(defun agent-chat-clear-excursion ()
  "Clear only the active excursion, preserving campaign/mission."
  (interactive)
  (agent-chat-set-clock!
   (list :campaign-id agent-chat--campaign-id
         :mission-id agent-chat--mission-id
         :excursion-id nil)
   t)
  (message "clocked in: %s" (agent-chat-mission-label)))

(defcustom agent-chat-clock-target-roots nil
  "Repository roots searched for holes clock target completions.
When nil, use the current git root plus futon* directories under ~/code."
  :type '(choice (const nil) (repeat directory))
  :group 'agent-chat)

(defun agent-chat--git-root-for-clock-targets ()
  "Return the current git root for clock target completion, or nil."
  (when (executable-find "git")
    (let ((default-directory (or default-directory "~/")))
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil
                                   "rev-parse" "--show-toplevel"))
          (let ((root (string-trim (buffer-string))))
            (unless (string-empty-p root)
              root)))))))

(defun agent-chat--clock-target-roots ()
  "Return repository roots to search for clock target IDs."
  (let ((roots (append (mapcar #'expand-file-name agent-chat-clock-target-roots)
                       (list (agent-chat--git-root-for-clock-targets))))
        (code-root (expand-file-name "~/code")))
    (when (file-directory-p code-root)
      (dolist (name (directory-files code-root nil "\\`futon"))
        (let ((root (expand-file-name name code-root)))
          (when (file-directory-p root)
            (push root roots)))))
    (delete-dups (delq nil roots))))

(defun agent-chat--clock-target-candidates (kind)
  "Return completion candidates for KIND: `campaign', `mission', `excursion', `ticket'."
  (let* ((dir-name (pcase kind
                     ('campaign "campaigns")
                     ('mission "missions")
                     ('excursion "excursions")
                     ('ticket "tickets")))
         (prefix (pcase kind
                   ('campaign "C-")
                   ('mission "M-")
                   ('excursion "E-")
                   ('ticket "T-")))
         candidates)
    (dolist (root (agent-chat--clock-target-roots))
      ;; scan both holes/<kind>/ (standard) AND holes/ directly (futon7 etc. put
      ;; mission/campaign docs at the top of holes/, not in a subdir)
      (dolist (sub (list (concat "holes/" dir-name) "holes"))
        (let ((dir (and root (expand-file-name sub root))))
          (when (and dir (file-directory-p dir))
            (dolist (file (directory-files dir nil (concat "\\`" prefix "[^.]+")))
              (when (string-match (concat "\\`\\(" (regexp-quote prefix) "[^.]+\\)") file)
                (push (match-string 1 file) candidates)))))))
    (sort (delete-dups candidates) #'string<)))

(defun agent-chat--read-clock-id (kind prompt)
  "Read a clock target ID of KIND with PROMPT."
  (let ((candidates (agent-chat--clock-target-candidates kind)))
    (agent-chat-normalize-clock-id
     (completing-read prompt candidates nil nil))))

(defun agent-chat--explicit-clock-target-tokens (text)
  "Return explicit C-/M-/E-/T- target tokens named in TEXT."
  (let ((start 0)
        tokens)
    (while (string-match
            "\\(?:\\`\\|[^[:alnum:]_-]\\)\\([CMET]-[[:alnum:]_-]+\\)\\(?:\\'\\|[^[:alnum:]_-]\\)"
            text start)
      (push (match-string 1 text) tokens)
      (setq start (match-end 1)))
    (nreverse (delete-dups tokens))))

(defun agent-chat--resolve-auto-clock-token (token)
  "Return (KIND . TOKEN) when TOKEN exists as a clock target, else nil."
  (cond
   ((string-prefix-p "C-" token)
    (when (member token (agent-chat--clock-target-candidates 'campaign))
      (cons 'campaign token)))
   ((string-prefix-p "M-" token)
    (when (member token (agent-chat--clock-target-candidates 'mission))
      (cons 'mission token)))
   ((string-prefix-p "E-" token)
    (when (member token (agent-chat--clock-target-candidates 'excursion))
      (cons 'excursion token)))
   ((string-prefix-p "T-" token)
    (when (member token (agent-chat--clock-target-candidates 'ticket))
      (cons 'ticket token)))))

(defun agent-chat--auto-clock-target-from-text (text)
  "Return a witnessed auto-clock target plist for TEXT, or nil.
The rule is explicit-not-fuzzy: all C-/M-/E-/T- tokens in TEXT must resolve by
exact ID, and at most one target may be named per level."
  (let* ((tokens (agent-chat--explicit-clock-target-tokens text))
         (resolved (delq nil (mapcar #'agent-chat--resolve-auto-clock-token tokens)))
         (unresolved (seq-remove
                      (lambda (token)
                        (assoc token (mapcar (lambda (entry)
                                               (cons (cdr entry) t))
                                             resolved)))
                      tokens))
         campaign mission excursion ticket ambiguous)
    (dolist (entry resolved)
      (pcase (car entry)
        ('campaign
         (if campaign (setq ambiguous t) (setq campaign (cdr entry))))
        ('mission
         (if mission (setq ambiguous t) (setq mission (cdr entry))))
        ('excursion
         (if excursion (setq ambiguous t) (setq excursion (cdr entry))))
        ('ticket
         (if ticket (setq ambiguous t) (setq ticket (cdr entry))))))
    (when (and resolved (null unresolved) (not ambiguous))
      (append (list :campaign-id campaign
                    :mission-id mission
                    :excursion-id excursion)
              ;; Only a named ticket adds the key; other results keep shape.
              (when ticket (list :ticket-id ticket))
              (list :tokens tokens
                    :rule "explicit-resolved-target")))))

(defun agent-chat--clock-target-equal-p (target)
  "Return non-nil when TARGET equals the current buffer clock target."
  (and (equal (plist-get target :campaign-id) agent-chat--campaign-id)
       (equal (plist-get target :mission-id) agent-chat--mission-id)
       (equal (plist-get target :excursion-id) agent-chat--excursion-id)
       (equal (plist-get target :ticket-id) agent-chat--ticket-id)))

(defun agent-chat--normalize-creation-mission-id (mission)
  "Return normalized mission id for creation-clock MISSION."
  (when-let* ((id (agent-chat-normalize-mission-id mission)))
    (if (string-prefix-p "M-" id)
        id
      (concat "M-" id))))

(defun agent-chat--mission-clock-target-exists-p (mission)
  "Return non-nil when MISSION resolves as a filesystem-backed mission target."
  (member mission (agent-chat--clock-target-candidates 'mission)))

(defun agent-chat--cancel-creation-clock-watch! ()
  "Cancel the current buffer's creation-clock watch timer, if any."
  (when (timerp agent-chat--creation-clock-watch-timer)
    (cancel-timer agent-chat--creation-clock-watch-timer))
  (setq agent-chat--creation-clock-watch-timer nil))

(defun agent-chat-creation-clock-mission! (mission &optional source)
  "Clock this buffer into just-created MISSION when it now exists.
This is a distinct post-creation rule, not the mention-based auto-clock rule:
it may switch an already active clock because mission creation is explicit
operator intent, not a passing mention.  Return the audit witness, or nil when
MISSION is not yet a filesystem-backed mission target."
  (interactive (list (agent-chat--read-clock-id 'mission "Created mission M-*: ")
                     "manual-creation-clock"))
  (when-let* ((mission-id (agent-chat--normalize-creation-mission-id mission)))
    (when (agent-chat--mission-clock-target-exists-p mission-id)
      (let ((old-target (agent-chat-mission-label)))
        (agent-chat-set-clock! (list :campaign-id nil
                                     :mission-id mission-id
                                     :excursion-id nil)
                               nil t)
        (setq agent-chat--last-auto-clock-witness
              `((rule . "creation-clock")
                (source . ,(or source "mission-created"))
                (tokens . ,(vector mission-id))
                (old-target . ,old-target)
                (new-target . ,(agent-chat-mission-label))))
        (agent-chat-insert-message
         "system"
         (format "[creation-clock: %s -> %s via %s]"
                 old-target
                 (agent-chat-mission-label)
                 mission-id))
        agent-chat--last-auto-clock-witness))))

(defun agent-chat-watch-creation-clock-mission! (mission &optional source timeout-seconds interval-seconds)
  "Watch for MISSION to be created, then clock this buffer into it.
The watcher resolves through `agent-chat--clock-target-candidates', so it only
fires after the mission exists on disk.  It deliberately does not require the
no-target floor; the creation-clock rule is explicit creation intent."
  (when-let* ((mission-id (agent-chat--normalize-creation-mission-id mission)))
    (agent-chat--cancel-creation-clock-watch!)
    (let* ((buf (current-buffer))
           (started (float-time))
           (timeout (or timeout-seconds 7200))
           (interval (or interval-seconds 5))
           timer)
      (setq timer
            (run-at-time
             0 interval
             (lambda ()
               (if (not (buffer-live-p buf))
                   (cancel-timer timer)
                 (with-current-buffer buf
                   (cond
                    ((agent-chat-creation-clock-mission! mission-id
                                                         (or source "mission-created"))
                     (agent-chat--cancel-creation-clock-watch!))
                    ((> (- (float-time) started) timeout)
                     (agent-chat--cancel-creation-clock-watch!))))))))
      (setq agent-chat--creation-clock-watch-timer timer)
      mission-id)))

(defun agent-chat--explicit-switch-token (text)
  "Return the single →-decorated, resolved C-/M-/E-/T- token in TEXT, or nil.
The → arrow is M-points-de-fuite §1's explicit-override primitive (`→ M-typed-holes`
= switch mission): unlike a bare mention (recognized first-mention, floor-fill
only), → SWITCHES the clock even when one is already active — the thin escape
hatch over the recognition layer.  Requires exactly one →-decorated token, and
it must resolve to an existing target (explicit-not-fuzzy)."
  (let ((start 0) tokens)
    (while (string-match "→[[:space:]]*\\([CMET]-[[:alnum:]_-]+\\)" text start)
      (push (match-string 1 text) tokens)
      (setq start (match-end 1)))
    (setq tokens (delete-dups (nreverse tokens)))
    (when (= (length tokens) 1)
      (let ((tok (car tokens)))
        (when (agent-chat--resolve-auto-clock-token tok) tok)))))

(defun agent-chat--maybe-auto-clock-from-turn (text)
  "Auto-clock from explicit resolved target signals in TEXT (M-points-de-fuite §1).
Two recognition tiers:
- A →-decorated token (`→ E-foo`) is the explicit OVERRIDE: it SWITCHES the clock
  even when one is already active (§1's escape hatch).
- A bare mention only fills the no-target FLOOR (first-mention clock-in); it never
  switches an active clock — a bare mention while clocked is left for turn-level
  mention capture, not promotion.
Switch-on-EDIT (sustained edits to a doc) is handled server-side by the
edit-activity clock (clock-store/clock-lineage); this covers only text signals.
Returns the promotion witness plist, or nil when no promotion happened."
  (when agent-chat-auto-clock-enabled
    (let ((switch-tok (agent-chat--explicit-switch-token text)))
      (cond
       ;; Explicit → override: switch even when already clocked.
       ((and switch-tok
             (not (member switch-tok (list agent-chat--campaign-id
                                           agent-chat--mission-id
                                           agent-chat--excursion-id
                                           agent-chat--ticket-id))))
        (let ((old-target (agent-chat-mission-label)))
          (agent-chat-set-clock! switch-tok t t)  ; inherit-current, suppress-callback
          (setq agent-chat--last-auto-clock-witness
                `((rule . "explicit-switch-arrow")
                  (source . "user-turn-arrow-override")
                  (tokens . [,switch-tok])
                  (old-target . ,old-target)
                  (new-target . ,(agent-chat-mission-label))))
          (agent-chat-insert-message
           "system"
           (format "[auto-clock switch: %s → %s via →%s]"
                   old-target (agent-chat-mission-label) switch-tok))
          agent-chat--last-auto-clock-witness))
       ;; Bare mention: fill the floor only (never switch an active clock).
       ((and (null agent-chat--campaign-id)
             (null agent-chat--mission-id)
             (null agent-chat--excursion-id)
             (null agent-chat--ticket-id))
        (when-let* ((target (agent-chat--auto-clock-target-from-text text)))
          (unless (agent-chat--clock-target-equal-p target)
            (let ((old-target (agent-chat-mission-label)))
              (agent-chat-set-clock! (list :campaign-id (plist-get target :campaign-id)
                                           :mission-id (plist-get target :mission-id)
                                           :excursion-id (plist-get target :excursion-id)
                                           :ticket-id (plist-get target :ticket-id))
                                     nil t)
              (setq agent-chat--last-auto-clock-witness
                    `((rule . ,(plist-get target :rule))
                      (source . "user-turn-explicit-token")
                      (tokens . ,(apply #'vector (plist-get target :tokens)))
                      (old-target . ,old-target)
                      (new-target . ,(agent-chat-mission-label))))
              (agent-chat-insert-message
               "system"
               (format "[auto-clock: %s -> %s via %s]"
                       old-target
                       (agent-chat-mission-label)
                       (string-join (plist-get target :tokens) ", ")))
              agent-chat--last-auto-clock-witness))))))))

(defun agent-chat--edit-activity-file-target (file)
  "Return an exact clock target plist witnessed by saved mission doc FILE.
Only C-/M-/E-/T- markdown files under a holes/ tree are accepted, and the basename
must resolve exactly through `agent-chat--clock-target-candidates'."
  (let* ((path (and file (expand-file-name file)))
         (base (and path (file-name-nondirectory path))))
    (when (and path
               base
               (string-match-p "\\(?:\\`\\|/\\)holes/" path)
               (string-match "\\`\\([CMET]-[^/]+\\)\\.md\\'" base))
      (let* ((id (match-string 1 base))
             (kind (cond
                    ((string-prefix-p "C-" id) 'campaign)
                    ((string-prefix-p "M-" id) 'mission)
                    ((string-prefix-p "E-" id) 'excursion)
                    ((string-prefix-p "T-" id) 'ticket))))
        (when (and kind (member id (agent-chat--clock-target-candidates kind)))
          (list :campaign-id (and (eq kind 'campaign) id)
                :mission-id (and (eq kind 'mission) id)
                :excursion-id (and (eq kind 'excursion) id)
                :ticket-id (and (eq kind 'ticket) id)
                :id id
                :file path))))))

(defun agent-chat--edit-activity-prune-events (now)
  "Drop edit-activity save events outside the configured window at NOW."
  (let ((cutoff (- now agent-chat-edit-activity-clock-window-seconds)))
    (maphash
     (lambda (id events)
       (let ((kept (seq-filter (lambda (event) (>= (car event) cutoff))
                               events)))
         (if kept
             (puthash id kept agent-chat--edit-activity-save-events)
           (remhash id agent-chat--edit-activity-save-events))))
     agent-chat--edit-activity-save-events)))

(defun agent-chat--edit-activity-counts (now)
  "Return recent edit-activity save counts at NOW as ((ID . COUNT) ...)."
  (agent-chat--edit-activity-prune-events now)
  (let (counts)
    (maphash
     (lambda (id events)
       (push (cons id (length events)) counts))
     agent-chat--edit-activity-save-events)
    counts))

(defun agent-chat--edit-activity-dominant-p (target-id now)
  "Return non-nil when TARGET-ID is the clearly dominant recent edit target.
The winner must meet the save threshold and exceed the next target by a
conservative margin.  With the default threshold of 3, alternating edits like
foo/bar/foo/bar/foo do not switch at a transient 3-to-2 edge."
  (let* ((counts (agent-chat--edit-activity-counts now))
         (target-count (or (cdr (assoc target-id counts)) 0))
         (others (seq-remove (lambda (entry) (equal (car entry) target-id))
                             counts))
         (next-count (or (car (sort (mapcar #'cdr others) #'>)) 0))
         (margin (max 1 (1- agent-chat-edit-activity-clock-threshold))))
    (and (>= target-count agent-chat-edit-activity-clock-threshold)
         (>= target-count (+ next-count margin)))))

(defun agent-chat--edit-activity-target-for-id (target)
  "Return clock target plist for exact edit-activity TARGET."
  (list :campaign-id (plist-get target :campaign-id)
        :mission-id (plist-get target :mission-id)
        :excursion-id (plist-get target :excursion-id)
        :ticket-id (plist-get target :ticket-id)))

(defun agent-chat--maybe-edit-activity-reclock (target count)
  "Maybe switch the current chat buffer to edit-activity TARGET with COUNT.
Unlike the explicit mention rule, this may switch an already active clock
because repeated editing is treated as operator intent."
  (let* ((target-id (plist-get target :id))
         (clock-target (agent-chat--edit-activity-target-for-id target)))
    (when (and target-id
               (not (agent-chat--clock-target-equal-p clock-target))
               (not (equal target-id agent-chat--edit-activity-last-reclock-target)))
      (let ((old-target (agent-chat-mission-label)))
        (agent-chat-set-clock! clock-target nil t)
        (setq agent-chat--edit-activity-last-reclock-target target-id)
        (setq agent-chat--last-auto-clock-witness
              `((rule . "edit-activity")
                (source . "repeated-file-edits")
                (file . ,(plist-get target :file))
                (edit-count . ,count)
                (window-seconds . ,agent-chat-edit-activity-clock-window-seconds)
                (old-target . ,old-target)
                (new-target . ,(agent-chat-mission-label))))
        (agent-chat-insert-message
         "system"
         (format "[edit-activity-clock: %s -> %s via %s]"
                 old-target
                 (agent-chat-mission-label)
                 (plist-get target :file)))
        agent-chat--last-auto-clock-witness))))

(defun agent-chat--chat-buffers ()
  "Return live buffers that appear to be agent-chat buffers."
  (seq-filter
   (lambda (buf)
     (and (buffer-live-p buf)
          (buffer-local-boundp 'agent-chat--agent-name buf)
          (buffer-local-value 'agent-chat--agent-name buf)
          (buffer-local-boundp 'agent-chat--prompt-marker buf)
          (markerp (buffer-local-value 'agent-chat--prompt-marker buf))))
   (buffer-list)))

(defun agent-chat--record-edit-activity-save (file &optional now buffers)
  "Record mission doc FILE save and maybe reclock chat BUFFERS.
NOW is an epoch timestamp used by batch smoke checks."
  (when (and agent-chat-edit-activity-clock-enabled
             (> agent-chat-edit-activity-clock-threshold 0)
             (> agent-chat-edit-activity-clock-window-seconds 0))
    (when-let* ((target (agent-chat--edit-activity-file-target file)))
      (let* ((timestamp (or now (float-time)))
             (target-id (plist-get target :id))
             (events (gethash target-id agent-chat--edit-activity-save-events)))
        (puthash target-id
                 (cons (cons timestamp (plist-get target :file)) events)
                 agent-chat--edit-activity-save-events)
        (agent-chat--edit-activity-prune-events timestamp)
        (when (agent-chat--edit-activity-dominant-p target-id timestamp)
          (let ((count (length (gethash target-id
                                        agent-chat--edit-activity-save-events)))
                witnesses)
            (dolist (buf (or buffers (agent-chat--chat-buffers)))
              (when (buffer-live-p buf)
                (with-current-buffer buf
                  (when-let* ((witness (agent-chat--maybe-edit-activity-reclock
                                       target count)))
                    (push witness witnesses)))))
            (nreverse witnesses)))))))

(defun agent-chat--after-save-edit-activity-clock ()
  "After-save hook for edit-activity reclocking from mission docs."
  (when buffer-file-name
    (agent-chat--record-edit-activity-save buffer-file-name)))

(add-hook 'after-save-hook #'agent-chat--after-save-edit-activity-clock)

(defun agent-chat-clock-campaign (campaign)
  "Clock into CAMPAIGN only."
  (interactive (list (agent-chat--read-clock-id 'campaign "Campaign C-*: ")))
  (agent-chat-set-clock! (list :campaign-id campaign
                               :mission-id nil
                               :excursion-id nil)
                         nil t))

(defun agent-chat-clock-mission (mission)
  "Clock into MISSION only."
  (interactive (list (agent-chat--read-clock-id 'mission "Mission M-*: ")))
  (agent-chat-set-clock! (list :campaign-id nil
                               :mission-id mission
                               :excursion-id nil)
                         nil t))

(defun agent-chat-clock-campaign-mission (campaign mission)
  "Clock into CAMPAIGN and MISSION."
  (interactive
   (list (agent-chat--read-clock-id 'campaign "Campaign C-*: ")
         (agent-chat--read-clock-id 'mission "Mission M-*: ")))
  (agent-chat-set-clock! (list :campaign-id campaign
                               :mission-id mission
                               :excursion-id nil)
                         nil t))

(defun agent-chat-clock-campaign-excursion (campaign excursion)
  "Clock into CAMPAIGN and EXCURSION."
  (interactive
   (list (agent-chat--read-clock-id 'campaign "Campaign C-*: ")
         (agent-chat--read-clock-id 'excursion "Excursion E-*: ")))
  (agent-chat-set-clock! (list :campaign-id campaign
                               :mission-id nil
                               :excursion-id excursion)
                         nil t))

(defun agent-chat-clock-mission-excursion (mission excursion)
  "Clock into MISSION and EXCURSION."
  (interactive
   (list (agent-chat--read-clock-id 'mission "Mission M-*: ")
         (agent-chat--read-clock-id 'excursion "Excursion E-*: ")))
  (agent-chat-set-clock! (list :campaign-id nil
                               :mission-id mission
                               :excursion-id excursion)
                         nil t))

(defun agent-chat-clock-excursion (excursion)
  "Clock into EXCURSION under the current campaign/mission path."
  (interactive (list (agent-chat--read-clock-id 'excursion "Excursion E-*: ")))
  (agent-chat-set-clock! (list :campaign-id agent-chat--campaign-id
                               :mission-id agent-chat--mission-id
                               :excursion-id excursion)
                         nil t))

(defun agent-chat-clock-ticket (ticket)
  "Clock into TICKET under the current campaign/mission/excursion path."
  (interactive (list (agent-chat--read-clock-id 'ticket "Ticket T-*: ")))
  (agent-chat-set-clock! (list :campaign-id agent-chat--campaign-id
                               :mission-id agent-chat--mission-id
                               :excursion-id agent-chat--excursion-id
                               :ticket-id ticket)
                         nil t))

(defun agent-chat-clock-clear-excursion ()
  "Clear the active excursion for the hydra, preserving campaign/mission."
  (interactive)
  (agent-chat-set-clock! (list :campaign-id agent-chat--campaign-id
                               :mission-id agent-chat--mission-id
                               :excursion-id nil)
                         nil t))

(defun agent-chat-clock-no-mission ()
  "Clear the entire clock target."
  (interactive)
  (agent-chat-set-clock! nil nil t))

(defun agent-chat-clock-menu ()
  "Show the 🍒 clock-in hydra."
  (interactive)
  (if (and (or (fboundp 'defhydra)
               (require 'hydra nil t))
           (fboundp 'defhydra))
      (progn
        (eval
         '(defhydra agent-chat-clock-hydra
            (:hint nil :color blue)
            "
🍒 Clock target: %(agent-chat-mission-label)

_c_: Campaign              _m_: Mission              _b_: bare Excursion
_p_: Campaign → Mission    _x_: Campaign → Excursion _v_: Mission → Excursion
_t_: Ticket (under path)   _e_: clear Excursion      _n_: no mission
_q_: quit
"
            ("c" agent-chat-clock-campaign)
            ("m" agent-chat-clock-mission)
            ("p" agent-chat-clock-campaign-mission)
            ("x" agent-chat-clock-campaign-excursion)
            ("v" agent-chat-clock-mission-excursion)
            ("b" agent-chat-clock-excursion)
            ("t" agent-chat-clock-ticket)
            ("e" agent-chat-clock-clear-excursion)
            ("n" agent-chat-clock-no-mission)
            ("q" nil)))
        (agent-chat-clock-hydra/body))
    (call-interactively #'agent-chat-clock-in)))

;; --- M-points-de-fuite marks: declare-don't-guess, minted at the keyboard ---
;; v0 vocabulary (M-zaif-harness §Post-PZ1): ✘ correction · ✓ approval, plus
;; 💡 idea-to-explore (provisional — Joe minted the type live, 2026-07-11:
;; "here's an idea to explore that shouldn't be hard to code up"). Lowercase
;; keys insert the bare glyph; uppercase insert the EDN long form
;; (✘ :ref TARGET "why") with point placed at the ref. Roadsigns, revisable
;; (Table-25 stance): grow this table from the operator-turn clustering
;; probe, not a priori.

(defun agent-chat--insert-mark (glyph &optional long?)
  "Insert mark GLYPH at point; with LONG?, the EDN template form."
  (if long?
      (progn (insert "(" glyph " :ref ")
             (save-excursion (insert " \"\")")))
    (insert glyph " ")))

(defun agent-chat-mark-correction () (interactive) (agent-chat--insert-mark "✘"))
(defun agent-chat-mark-approval () (interactive) (agent-chat--insert-mark "✓"))
(defun agent-chat-mark-idea () (interactive) (agent-chat--insert-mark "💡"))
(defun agent-chat-mark-correction-long () (interactive) (agent-chat--insert-mark "✘" t))
(defun agent-chat-mark-approval-long () (interactive) (agent-chat--insert-mark "✓" t))
(defun agent-chat-mark-idea-long () (interactive) (agent-chat--insert-mark "💡" t))

;; --- Second string (C-c ,): the operator-named cluster types, 2026-07-12 ---
;; Shadow tier: tags-only (no labels, no γ events) — visible in the store so
;; usage can argue promotion to the core hydra. Glyphs are claude-5's
;; interpretation, Joe-ratified via "open to your interpretation":
;; 🧭 guidance · ♟ tactics · ⚠ concern · 📌 fact · 👏 encouragement ·
;; 🙏 request · 🌿 extension · 📋 procedural · ⚖ hinge

(defun agent-chat-mark-guidance () (interactive) (agent-chat--insert-mark "🧭"))
(defun agent-chat-mark-tactics () (interactive) (agent-chat--insert-mark "♟"))
(defun agent-chat-mark-concern () (interactive) (agent-chat--insert-mark "⚠"))
(defun agent-chat-mark-fact () (interactive) (agent-chat--insert-mark "📌"))
(defun agent-chat-mark-encouragement () (interactive) (agent-chat--insert-mark "👏"))
(defun agent-chat-mark-request () (interactive) (agent-chat--insert-mark "🙏"))
(defun agent-chat-mark-extension () (interactive) (agent-chat--insert-mark "🌿"))
(defun agent-chat-mark-procedural () (interactive) (agent-chat--insert-mark "📋"))
(defun agent-chat-mark-hinge () (interactive) (agent-chat--insert-mark "⚖"))
(defun agent-chat-mark-guidance-long () (interactive) (agent-chat--insert-mark "🧭" t))
(defun agent-chat-mark-tactics-long () (interactive) (agent-chat--insert-mark "♟" t))
(defun agent-chat-mark-concern-long () (interactive) (agent-chat--insert-mark "⚠" t))
(defun agent-chat-mark-fact-long () (interactive) (agent-chat--insert-mark "📌" t))
(defun agent-chat-mark-encouragement-long () (interactive) (agent-chat--insert-mark "👏" t))
(defun agent-chat-mark-request-long () (interactive) (agent-chat--insert-mark "🙏" t))
(defun agent-chat-mark-extension-long () (interactive) (agent-chat--insert-mark "🌿" t))
(defun agent-chat-mark-procedural-long () (interactive) (agent-chat--insert-mark "📋" t))
(defun agent-chat-mark-hinge-long () (interactive) (agent-chat--insert-mark "⚖" t))

(defvar agent-chat-marks-quota-script
  "/home/joe/code/futon2/holes/labs/M-zaif-harness/marks_quota.clj"
  "The store-truth quota reconciler (targets = real gate constants only).")

(defun agent-chat-marks-quota ()
  "Show mark-quota progress (async; store truth via marks_quota.clj).
Targets trace to real gate constants — 20 = the L3 preregistration,
5 = γ burn-in — never invented points (the gamification guard)."
  (interactive)
  (message "marks quota: querying the store…")
  (let ((buf (generate-new-buffer " *marks-quota*")))
    (make-process
     :name "marks-quota" :buffer buf
     :command (list "bb" agent-chat-marks-quota-script)
     :sentinel (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (let ((out (with-current-buffer (process-buffer proc)
                                (string-trim (buffer-string)))))
                     (kill-buffer (process-buffer proc))
                     (message "%s" out)))))))

(defun agent-chat-mark-menu-2 ()
  "Show the second-string mark hydra (falls back to a char prompt)."
  (interactive)
  (if (and (or (fboundp 'defhydra)
               (require 'hydra nil t))
           (fboundp 'defhydra))
      (progn
        (eval
         '(defhydra agent-chat-mark-hydra-2
            (:hint nil :color blue)
            "
Second string (shadow tier — usage argues promotion; lowercase = glyph, UPPERCASE = long form)

_g_: 🧭 guidance  _t_: ♟ tactics  _c_: ⚠ concern  _f_: 📌 fact  _e_: 👏 encouragement
_r_: 🙏 request   _x_: 🌿 extension  _p_: 📋 procedural  _h_: ⚖ hinge   _?_: quota  _q_: quit
"
            ("g" agent-chat-mark-guidance) ("G" agent-chat-mark-guidance-long)
            ("t" agent-chat-mark-tactics) ("T" agent-chat-mark-tactics-long)
            ("c" agent-chat-mark-concern) ("C" agent-chat-mark-concern-long)
            ("f" agent-chat-mark-fact) ("F" agent-chat-mark-fact-long)
            ("e" agent-chat-mark-encouragement) ("E" agent-chat-mark-encouragement-long)
            ("r" agent-chat-mark-request) ("R" agent-chat-mark-request-long)
            ("x" agent-chat-mark-extension) ("X" agent-chat-mark-extension-long)
            ("p" agent-chat-mark-procedural) ("P" agent-chat-mark-procedural-long)
            ("h" agent-chat-mark-hinge) ("H" agent-chat-mark-hinge-long)
            ("?" agent-chat-marks-quota)
            ("q" nil)))
        (agent-chat-mark-hydra-2/body))
    (let ((c (read-char "2nd string: [g]🧭 [t]♟ [c]⚠ [f]📌 [e]👏 [r]🙏 [x]🌿 [p]📋 [h]⚖ (upcase = long)")))
      (pcase c
        (?g (agent-chat-mark-guidance)) (?G (agent-chat-mark-guidance-long))
        (?t (agent-chat-mark-tactics)) (?T (agent-chat-mark-tactics-long))
        (?c (agent-chat-mark-concern)) (?C (agent-chat-mark-concern-long))
        (?f (agent-chat-mark-fact)) (?F (agent-chat-mark-fact-long))
        (?e (agent-chat-mark-encouragement)) (?E (agent-chat-mark-encouragement-long))
        (?r (agent-chat-mark-request)) (?R (agent-chat-mark-request-long))
        (?x (agent-chat-mark-extension)) (?X (agent-chat-mark-extension-long))
        (?p (agent-chat-mark-procedural)) (?P (agent-chat-mark-procedural-long))
        (?h (agent-chat-mark-hinge)) (?H (agent-chat-mark-hinge-long))))))

(defun agent-chat-mark-menu ()
  "Show the points-de-fuite mark hydra (falls back to a char prompt)."
  (interactive)
  (if (and (or (fboundp 'defhydra)
               (require 'hydra nil t))
           (fboundp 'defhydra))
      (progn
        (eval
         '(defhydra agent-chat-mark-hydra
            (:hint nil :color blue)
            "
Marks (M-points-de-fuite; lowercase = glyph, UPPERCASE = (glyph :ref … \"…\"))

_x_/_X_: ✘ correction   _v_/_V_: ✓ approval   _i_/_I_: 💡 idea-to-explore   _?_: quota   _q_: quit
"
            ("x" agent-chat-mark-correction)
            ("X" agent-chat-mark-correction-long)
            ("v" agent-chat-mark-approval)
            ("V" agent-chat-mark-approval-long)
            ("i" agent-chat-mark-idea)
            ("I" agent-chat-mark-idea-long)
            ("?" agent-chat-marks-quota)
            ("q" nil)))
        (agent-chat-mark-hydra/body))
    (let ((c (read-char "mark: [x]✘ [v]✓ [i]💡 (upcase = long form)")))
      (pcase c
        (?x (agent-chat-mark-correction)) (?X (agent-chat-mark-correction-long))
        (?v (agent-chat-mark-approval)) (?V (agent-chat-mark-approval-long))
        (?i (agent-chat-mark-idea)) (?I (agent-chat-mark-idea-long))))))

(defun agent-chat--git-root (&optional directory)
  "Return git root for DIRECTORY, or nil when DIRECTORY is not in a repo."
  (let ((default-directory (or directory default-directory)))
    (when (executable-find "git")
      (let ((out (with-temp-buffer
                   (when (zerop (call-process "git" nil t nil
                                              "rev-parse" "--show-toplevel"))
                     (string-trim (buffer-string))))))
        (unless (or (null out) (string-empty-p out))
          (file-name-as-directory out))))))

(defun agent-chat--discover-commit-repo-roots ()
  "Return repo roots to scan for commits around a turn."
  (let* ((configured (and agent-chat-commit-repo-roots
                          (mapcar #'file-name-as-directory
                                  agent-chat-commit-repo-roots)))
         (code-dir (expand-file-name "~/code"))
         (futon-roots
          (when (file-directory-p code-dir)
            (cl-loop for path in (directory-files code-dir t "\\`futon[0-9a-z].*")
                     when (file-directory-p (expand-file-name ".git" path))
                     collect (file-name-as-directory path))))
         (current (agent-chat--git-root default-directory)))
    (delete-dups (delq nil (append configured (list current) futon-roots)))))

(defun agent-chat--git-head (repo)
  "Return current HEAD hash for REPO, or nil."
  (let ((default-directory repo))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "rev-parse" "HEAD"))
        (string-trim (buffer-string))))))

(defun agent-chat-start-turn-commit-window! ()
  "Capture git HEADs at the start of the current turn."
  (setq agent-chat--turn-git-heads
        (cl-loop for repo in (agent-chat--discover-commit-repo-roots)
                 for head = (agent-chat--git-head repo)
                 when head collect (cons repo head))))

(defun agent-chat--parse-git-log-records (repo text)
  "Parse git log TEXT for REPO into JSON-encodable commit alists."
  ;; git ends each record with \036 and then a newline, so every record
  ;; after the first began "\n<sha>": trim it, or the sha names nothing.
  (cl-loop for record in (split-string (or text "") "\036" t "[ \t\n\r]+")
           for fields = (split-string record "\037")
           when (>= (length fields) 4)
           collect `((repo . ,(file-name-nondirectory
                               (directory-file-name repo)))
                     (repo-path . ,(directory-file-name repo))
                     (sha . ,(nth 0 fields))
                     (committed-at . ,(nth 1 fields))
                     (author . ,(nth 2 fields))
                     (subject . ,(nth 3 fields)))))

(defun agent-chat--git-commits-after (repo old-head)
  "Return commits in REPO after OLD-HEAD."
  (let ((default-directory repo))
    (with-temp-buffer
      (when (zerop (call-process
                    "git" nil t nil
                    "log" "--reverse"
                    "--format=%H%x1f%cI%x1f%an%x1f%s%x1e"
                    (format "%s..HEAD" old-head)))
        (agent-chat--parse-git-log-records repo (buffer-string))))))

(defun agent-chat-finish-turn-commits ()
  "Return commits made since `agent-chat-start-turn-commit-window!'."
  (let ((commits
         (cl-loop for (repo . old-head) in agent-chat--turn-git-heads
                  for new-head = (agent-chat--git-head repo)
                  when (and new-head (not (equal old-head new-head)))
                  append (agent-chat--git-commits-after repo old-head))))
    (setq agent-chat--turn-git-heads nil)
    commits))

(defun agent-chat-reface-buffer ()
  "Re-apply the per-agent body-text face to existing text.
Body faces are baked as text-properties at insert time, so changing
:text-face (or loading a new definition) does not recolor text already
in the buffer; font-lock will not either, by design. This walks the
buffer and re-propertizes every run still carrying the shared
agent-chat-text-face to the current agent-chat--text-face. Intended for
interactive use after a face change (Joe, 2026-09-23); reads no state
and changes no text, only the face property."
  (interactive)
  (let ((inhibit-read-only t)
        (n 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((start (point))
              (end (min (or (next-single-property-change (point) 'face)
                            (point-max))
                        (or (next-single-property-change (point) 'font-lock-face)
                            (point-max)))))
          ;; Match on either property: refontification strips `face' while
          ;; leaving `font-lock-face', so a run may carry the old face in
          ;; only one of the two.
          (when (or (eq (get-text-property start 'face) 'agent-chat-text-face)
                    (eq (get-text-property start 'font-lock-face)
                        'agent-chat-text-face))
            (agent-chat--bake-face start end agent-chat--text-face)
            (setq n (+ n (- end start))))
          (goto-char end))))
    (message "agent-chat: refaced %d chars to %s"
             n (or agent-chat--text-face 'agent-chat-text-face))))

(defun agent-chat--renderer-overlay-p (overlay)
  "Return non-nil when OVERLAY belongs to chat/session rendering."
  (or (overlay-get overlay 'agent-chat-code)
      (overlay-get overlay 'agent-chat-link)
      (overlay-get overlay 'agent-chat-tool-details)
      (overlay-get overlay 'session-mode-mark)
      (overlay-get overlay 'session-mode-rnode-tag)
      (overlay-get overlay 'session-mode-lexicon)))

(defun agent-chat--delete-renderer-overlays (start end)
  "Delete chat/session renderer overlays between START and END."
  (dolist (overlay (overlays-in start end))
    (when (agent-chat--renderer-overlay-p overlay)
      (delete-overlay overlay))))

(defun agent-chat--strip-rendering (start end)
  "Remove renderer-owned decoration between START and END."
  (when (< start end)
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (buffer-undo-list t))
      (agent-chat--delete-renderer-overlays start end)
      (remove-text-properties
       start end
       '(face nil font-lock-face nil display nil agent-chat-in-fence nil
              mouse-face nil help-echo nil keymap nil follow-link nil
              agent-chat-link-target nil)))))

(defun agent-chat--message-boundary-after (position)
  "Return the first message boundary after POSITION, or nil.
New messages carry an explicit property.  The face-based fallback recognizes
speaker lines in buffers created before that property was introduced."
  (or (text-property-any position (point-max) 'agent-chat-message-start t)
      (save-excursion
        (goto-char position)
        (beginning-of-line)
        (let ((speaker-faces (mapcar #'cdr agent-chat--face-alist))
              found)
          (while (and (not found) (< (point) (point-max)))
            (when (and (bolp)
                       (memq (get-text-property (point) 'face) speaker-faces))
              (setq found (point)))
            (unless found (forward-line 1)))
          found))))

(defun agent-chat-pager-trim ()
  "Hide old complete messages until the visible buffer fits its pager limit."
  (when (and agent-chat-pager-mode
             (not agent-chat--pager-trimming)
             (> (buffer-size) agent-chat-pager-maximum-size))
    (let* ((agent-chat--pager-trimming t)
           (target (+ (point-min)
                      (- (buffer-size) agent-chat-pager-maximum-size)))
           (cut (agent-chat--message-boundary-after target)))
      (when (and cut (> cut (point-min)))
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t)
              (buffer-undo-list t)
              (hidden (buffer-substring (point-min) cut)))
          (setq agent-chat--pager-archive
                (concat agent-chat--pager-archive hidden))
          (delete-region (point-min) cut)
          (setq agent-chat--large-buffer-stripped-through (point-min)))))))

(defun agent-chat-pager-restore ()
  "Restore all history hidden by this buffer's pager."
  (when agent-chat--pager-archive
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (buffer-undo-list t)
          (history agent-chat--pager-archive))
      (setq agent-chat--pager-archive nil)
      (save-excursion
        (goto-char (point-min))
        (insert history)))))

(define-minor-mode agent-chat-pager-mode
  "Keep only a bounded, recent transcript visible in this REPL buffer.
The mode is buffer-local and opt-in.  Turning it off restores all history
hidden since it was enabled, making the full transcript searchable again."
  :lighter " Page"
  (if agent-chat-pager-mode
      (agent-chat-pager-trim)
    (agent-chat-pager-restore)))

(defun agent-chat-maybe-degrade-large-buffer ()
  "Make old history cheap to redisplay once this chat buffer is large.
Markdown fontification, native code decoration, and session-mode tag painting
are disabled buffer-locally.  The newest
`agent-chat-large-buffer-decorated-tail' characters retain their existing
decoration; older history is progressively stripped after completed turns."
  (when agent-chat-pager-mode
    (agent-chat-pager-trim))
  (when (and agent-chat-large-buffer-threshold
             (> (buffer-size) agent-chat-large-buffer-threshold))
    (unless agent-chat--large-buffer-degraded-p
      (setq-local agent-chat--large-buffer-degraded-p t)
      (setq-local agent-chat-fontify-code-natively nil)
      (when (bound-and-true-p font-lock-mode)
        (font-lock-mode -1))
      (when (and (bound-and-true-p session-mode-turn-tags-mode)
                 (fboundp 'session-mode-turn-tags-mode))
        (session-mode-turn-tags-mode -1)
        ;; Only the painting is dropped: the buffer's operator turns stay on
        ;; the record (`session-mode--on-record-p').  Without this the 象
        ;; capture stopped silently once a REPL passed the threshold
        ;; (claude-13 and claude-9, 2026-11-10).
        (setq-local agent-chat--turn-tags-suspended-by-size t))
      ;; Even the retained tail must not carry thousands of native-code or
      ;; tool-detail overlays.  Its baked speaker/body faces remain readable.
      (agent-chat--delete-renderer-overlays (point-min) (point-max)))
    (let ((cutoff (max (point-min)
                       (- (point-max)
                          (max 0 agent-chat-large-buffer-decorated-tail)))))
      (when (> cutoff agent-chat--large-buffer-stripped-through)
        (agent-chat--strip-rendering
         agent-chat--large-buffer-stripped-through cutoff)
        (setq-local agent-chat--large-buffer-stripped-through cutoff)))))

(defun agent-chat--buffer-health (buffer)
  "Return a small redisplay-health record for chat BUFFER."
  (with-current-buffer buffer
    (let ((owned 0)
          (all (overlays-in (point-min) (point-max))))
      (dolist (overlay all)
        (when (agent-chat--renderer-overlay-p overlay)
          (setq owned (1+ owned))))
      (list :buffer (buffer-name)
            :bytes (buffer-size)
            :pager (bound-and-true-p agent-chat-pager-mode)
            :archived-bytes (length agent-chat--pager-archive)
            :degraded agent-chat--large-buffer-degraded-p
            :font-lock (bound-and-true-p font-lock-mode)
            :overlays (length all)
            :renderer-overlays owned))))

(defun agent-chat-large-repl-health ()
  "Show decoration load and recent dead-emacsclient pressure for REPL buffers."
  (interactive)
  (let* ((buffers (seq-filter
                   (lambda (buffer)
                     (with-current-buffer buffer
                       (derived-mode-p 'claude-repl-mode 'codex-repl-mode)))
                   (buffer-list)))
         (now (float-time))
         (window (if (boundp 'server-dead-client-warn-window)
                     server-dead-client-warn-window 300))
         (recent (if (boundp 'server-dead-client--recent)
                     (seq-count (lambda (time) (< (- now time) window))
                                server-dead-client--recent)
                   0))
         (total (if (boundp 'server-dead-client-count)
                    server-dead-client-count 0))
         (previous agent-chat--last-health-probe))
    (with-help-window "*Agent Chat Health*"
      (princ (format "Large-buffer threshold: %S; decorated tail: %d\n"
                     agent-chat-large-buffer-threshold
                     agent-chat-large-buffer-decorated-tail))
      (princ (format "Dead emacsclient replies: %d recent / %d total\n"
                     recent total))
      (if previous
          (princ (format "Since prior probe: %d drops in %.1f minutes\n\n"
                         (- total (cdr previous))
                         (/ (- now (car previous)) 60.0)))
        (princ "Since prior probe: baseline established\n\n"))
      (dolist (buffer buffers)
        (let ((health (agent-chat--buffer-health buffer)))
          (princ
           (format "%s: %dK pager=%s archived=%dK degraded=%s font-lock=%s overlays=%d (renderer=%d)\n"
                   (plist-get health :buffer)
                   (/ (plist-get health :bytes) 1024)
                   (plist-get health :pager)
                   (/ (plist-get health :archived-bytes) 1024)
                   (plist-get health :degraded)
                   (plist-get health :font-lock)
                   (plist-get health :overlays)
                   (plist-get health :renderer-overlays))))))
    (setq agent-chat--last-health-probe (cons now total))))

(defun agent-chat-insert-message (name text)
  "Insert a message from NAME with TEXT above the prompt.
Uses `agent-chat--face-alist' to pick the name face.
Applies faces via overlays so they survive font-lock refontification.
Runs `agent-chat--insert-message-hook' which may transform TEXT."
  (let* ((inhibit-read-only t)
         (face (or (cdr (assoc name agent-chat--face-alist))
                   'agent-chat-joe-face))
         (at-end (>= (point) (marker-position agent-chat--input-start)))
         ;; Run hooks — allow text transformation
         (transformed text))
    (dolist (fn agent-chat--insert-message-hook)
      (when-let* ((result (funcall fn name transformed)))
        (setq transformed result)))
    (save-excursion
      (goto-char (marker-position agent-chat--prompt-marker))
      (let ((name-start (point)))
        (insert (format "%s: " name))
        (put-text-property name-start (min (1+ name-start) (point-max))
                           'agent-chat-message-start t)
        (let ((name-end (point)))
          (insert (format "%s\n\n" transformed))
          (let ((text-end (point)))
            ;; Faces as TEXT-PROPERTIES, not overlays: overlays make redisplay
            ;; O(overlay-count) and accumulate into thousands over a session,
            ;; freezing the buffer for seconds per turn.  Text-props render
            ;; identically at near-zero redisplay cost (E-repl-redisplay, 2026-07-01).
            (agent-chat--bake-face name-start name-end face)
            (agent-chat--bake-face name-end text-end agent-chat--text-face)
            (agent-chat--decorate-markdown-links name-end text-end)
            ;; Highlight tool-use lines in orange.
            ;; Matches: [Read], [Edit], [Bash], [Glob], [Grep], [Write],
            ;; [Agent], [WebFetch], and also "Using Bash", "Reading Files", etc.
            ;; Applied AFTER text-face so it overrides on those lines (what the
            ;; old overlay `priority 10` achieved).
            (save-excursion
              (goto-char name-end)
              (while (re-search-forward
                      "^\\(?:\\[[A-Z][A-Za-z]*\\]\\|\\(?:Using\\|Reading\\|Editing\\|Searching\\|Inspecting\\) [A-Z][A-Za-z]*\\)"
                      text-end t)
                (agent-chat--bake-face (line-beginning-position) (line-end-position)
                                       'agent-chat-tool-line-face)))))))
    (when at-end
      (agent-chat-scroll-to-bottom))
    (agent-chat-maybe-degrade-large-buffer)))

(defun agent-chat-scroll-to-bottom ()
  "Scroll window so input prompt is pinned near the bottom.
Only scrolls when the end of the buffer is already visible in the
window, meaning the user is following the output. If the user has
scrolled away, their view and cursor are left undisturbed."
  (when-let* ((win (get-buffer-window (current-buffer))))
    (when (and (pos-visible-in-window-p (point-max) win)
               (>= (window-point win) (max (point-min) (1- (point-max)))))
      (with-selected-window win
        (recenter -2)))))

;;; Thinking / Progress

(defconst agent-chat--turnline-spinner ["▰▱▱▱" "▱▰▱▱" "▱▱▰▱" "▱▱▱▰"])

(defun agent-chat--turnline-label (phase)
  "Return the configured display label for PHASE."
  (or (alist-get phase agent-chat-turnline-labels)
      (capitalize (symbol-name (or phase 'inferring)))))

(defun agent-chat--turnline-animation-allowed-p ()
  "Return non-nil when animating this buffer is currently cheap enough."
  (and agent-chat-turnline-animate-compacting
       (or agent-chat-turnline-animate-hidden
           (get-buffer-window (current-buffer) 'visible))
       (or (null agent-chat-turnline-large-buffer-animation-threshold)
           (<= (buffer-size)
               agent-chat-turnline-large-buffer-animation-threshold))))

(defun agent-chat--turnline-text ()
  "Render the current live turnline as plain text."
  (let* ((phase (or agent-chat--turnline-phase 'inferring))
         (elapsed (and agent-chat--turnline-start-time
                       (- (float-time) agent-chat--turnline-start-time)))
         (spinner (when (and (eq phase 'compacting)
                             (agent-chat--turnline-animation-allowed-p))
                    (aref agent-chat--turnline-spinner
                          (% agent-chat--turnline-frame
                             (length agent-chat--turnline-spinner)))))
         (parts (delq nil
                      (list (agent-chat--turnline-label phase)
                            spinner
                            (and elapsed (agent-chat--format-duration elapsed))
                            (and (stringp agent-chat--turnline-detail)
                                 (not (string-empty-p agent-chat--turnline-detail))
                                 agent-chat--turnline-detail))))
         (bugs (when (fboundp 'futon-bug-feed-segment)
                 (futon-bug-feed-segment agent-chat--agent-id))))
    (concat (string-join parts " · ") (or bugs ""))))

(defun agent-chat--turnline-delete-live ()
  "Delete the live turnline without scanning historical transcript text."
  (when (and (markerp agent-chat--turnline-marker)
             (marker-position agent-chat--turnline-marker))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position agent-chat--turnline-marker))
        (delete-region (line-beginning-position)
                       (min (point-max) (1+ (line-end-position)))))))
  (when (markerp agent-chat--turnline-marker)
    (set-marker agent-chat--turnline-marker nil))
  (setq agent-chat--turnline-marker nil))

(defun agent-chat--turnline-delete-legacy-progress ()
  "Remove a pre-turnline thinking indicator during a live hot reload."
  (let ((inhibit-read-only t)
        (prop (or agent-chat--thinking-property 'agent-chat-thinking)))
    (save-excursion
      (goto-char (point-min))
      (while-let ((pos (text-property-any (point) (point-max) prop t)))
        (goto-char pos)
        (if (get-text-property pos 'agent-chat-turnline)
            (goto-char (or (next-single-property-change pos prop nil (point-max))
                           (point-max)))
          (delete-region (line-beginning-position)
                         (min (point-max) (1+ (line-end-position)))))))))

(defun agent-chat--turnline-render ()
  "Render or replace the one live turnline immediately before the prompt."
  (when (and agent-chat-turnline-enabled
             (markerp agent-chat--prompt-marker)
             (marker-position agent-chat--prompt-marker))
    (let ((inhibit-read-only t)
          (text (agent-chat--turnline-text))
          (prop (or agent-chat--thinking-property 'agent-chat-thinking))
          (had-live (and (markerp agent-chat--turnline-marker)
                         (marker-position agent-chat--turnline-marker))))
      (agent-chat--turnline-delete-live)
      (unless had-live
        (agent-chat--turnline-delete-legacy-progress))
      (save-excursion
        (goto-char (marker-position agent-chat--prompt-marker))
        (unless (bolp) (insert "\n"))
        (let ((start (point)))
          (insert (propertize (concat text "\n")
                              'face 'agent-chat-thinking-face
                              prop t
                              'agent-chat-turnline t))
          (setq agent-chat--turnline-marker (copy-marker start nil)))))))

(defun agent-chat--turnline-stop-timer ()
  "Cancel this buffer's turnline timer."
  (when (timerp agent-chat--turnline-timer)
    (cancel-timer agent-chat--turnline-timer))
  (setq agent-chat--turnline-timer nil))

(defun agent-chat--turnline-start-timer ()
  "Ensure this buffer has its one live turnline timer."
  (unless (timerp agent-chat--turnline-timer)
    (let ((buffer (current-buffer)))
      (setq agent-chat--turnline-timer
            (run-at-time agent-chat-turnline-update-seconds
                         agent-chat-turnline-update-seconds
                         #'agent-chat--turnline-tick buffer)))))

(defun agent-chat--turnline-tick (buffer)
  "Advance and render BUFFER's live turnline."
  (if (not (buffer-live-p buffer))
      nil
    (with-current-buffer buffer
      (if (null agent-chat--turnline-phase)
          (agent-chat--turnline-stop-timer)
        (when (or (not (eq agent-chat--turnline-phase 'compacting))
                  (agent-chat--turnline-animation-allowed-p))
          (cl-incf agent-chat--turnline-frame))
        ;; Elapsed time remains live even when spinner animation is too costly
        ;; for a hidden or large compaction buffer.
        (agent-chat--turnline-render)))))

(defun agent-chat-turnline-start (&optional phase detail)
  "Start the one live turnline at PHASE with optional DETAIL."
  (when agent-chat-turnline-enabled
    (agent-chat--turnline-stop-timer)
    (agent-chat--turnline-delete-live)
    (setq agent-chat--turnline-phase (or phase 'queued)
          agent-chat--turnline-detail detail
          agent-chat--turnline-start-time (float-time)
          agent-chat--turnline-frame 0)
    (agent-chat--turnline-render)
    (agent-chat--turnline-start-timer)))

(defun agent-chat-turnline-update (phase &optional detail)
  "Move the live turnline to PHASE and optional DETAIL."
  (when agent-chat-turnline-enabled
    (unless agent-chat--turnline-start-time
      (setq agent-chat--turnline-start-time (float-time)))
    (setq agent-chat--turnline-phase phase
          agent-chat--turnline-detail detail)
    (agent-chat--turnline-render)
    (agent-chat--turnline-start-timer)))

(defun agent-chat-turnline-finish (&optional phase detail)
  "Stop and remove the live turnline.
PHASE and DETAIL are rendered once before removal, useful to tests and callers
that briefly display a terminal state.  The durable final state is the Cooked
line inserted by `agent-chat-finish-turn!'."
  (when phase
    (agent-chat-turnline-update phase detail))
  (agent-chat--turnline-stop-timer)
  (agent-chat--turnline-delete-live)
  (setq agent-chat--turnline-phase nil
        agent-chat--turnline-detail nil
        agent-chat--turnline-start-time nil
        agent-chat--turnline-frame 0))

(defun agent-chat--progress-phase (status-text)
  "Infer a conservative turnline phase from legacy STATUS-TEXT."
  (let ((s (downcase (or status-text ""))))
    (cond
     ((string-match-p "compact" s) 'compacting)
     ;; Queue notes first: "queued #2 behind … (from parked-resume …)" contains
     ;; "resum".  These alternations were written "\|" (one backslash), which
     ;; the reader turns into a literal "|", so until 2026-11-07 every activity
     ;; but "compact" fell through to Thinking.
     ((string-match-p "\\`queued\\|in-flight turn" s) 'queued)
     ((string-match-p "restor\\|resum\\|context" s) 'restoring)
     ((string-match-p "bash\\|tool\\|read\\|edit\\|search\\|command\\|using \\|\\`[[:alnum:]_/.-]+: " s) 'tool)
     ((string-match-p "stream\\|preparing response\\|composing response" s) 'streaming)
     ((string-match-p "queue\\|start" s) 'queued)
     (t 'inferring))))

(defun agent-chat-insert-thinking ()
  "Start the live turnline above the prompt."
  (agent-chat-turnline-start 'queued))

(defun agent-chat-remove-thinking ()
  "Remove thinking/progress indicators from the buffer."
  (agent-chat-turnline-finish)
  (let ((inhibit-read-only t)
        (prop (or agent-chat--thinking-property 'agent-chat-thinking))
        (text (or agent-chat--thinking-text "thinking...")))
    ;; Fast path: exact text match
    (save-excursion
      (goto-char (point-min))
      (while (search-forward (concat text "\n") nil t)
        (delete-region (match-beginning 0) (match-end 0))))
    ;; Fallback: remove lines marked with the thinking property
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((next (or (next-single-property-change (point) prop nil (point-max))
                        (point-max))))
          (if (get-text-property (point) prop)
              (let* ((span-start (point))
                     (span-end next)
                     (line-start (line-beginning-position))
                     (line-end (line-end-position)))
                (if (= span-start line-start)
                    (delete-region line-start
                                   (min (point-max) (1+ line-end)))
                  (delete-region span-start
                                 (if (and (< span-end (point-max))
                                          (eq (char-after span-end) ?\n))
                                     (1+ span-end)
                                   span-end))))
            (goto-char next)))))))

(defun agent-chat-update-progress (status-text &optional face)
  "Replace the thinking/progress line with STATUS-TEXT.
Optional FACE overrides `agent-chat-thinking-face'."
  (ignore face)
  (agent-chat-turnline-update (agent-chat--progress-phase status-text)
                              status-text))

(defun agent-chat-begin-streaming-message (name &optional face)
  "Insert NAME prefix above prompt and set streaming marker."
  (let ((inhibit-read-only t)
        (name-face (or face
                       (cdr (assoc name agent-chat--face-alist))
                       'agent-chat-joe-face)))
    (agent-chat--turnline-delete-live)
    (save-excursion
      (goto-char (marker-position agent-chat--prompt-marker))
      (setq agent-chat--streaming-origin (copy-marker (point)))
      (set-marker-insertion-type agent-chat--streaming-origin nil)
      (let ((name-start (point)))
        (insert (format "%s: " name))
        (put-text-property name-start (min (1+ name-start) (point-max))
                           'agent-chat-message-start t)
        (let ((name-end (point)))
          (agent-chat--bake-face name-start name-end name-face)
          (setq agent-chat--streaming-marker (copy-marker (point)))
          (setq agent-chat--streaming-started t))))
    (agent-chat-turnline-update 'streaming)))

(defun agent-chat--bake-face (start end face)
  "Apply FACE from START to END as both `face' and `font-lock-face'.
Refontification strips `face' properties font-lock believes it owns
(jit-lock unfontifies a region before fontifying it), which is how
insert-time faces were silently reverting to the default. It never
touches `font-lock-face', which renders wherever font-lock has not
painted its own `face' — so the baked face survives, while font-lock
keywords (tool lines, markdown) still win where they match."
  (put-text-property start end 'face face)
  (put-text-property start end 'font-lock-face face))

(defun agent-chat-stream-text (text &optional face)
  "Insert TEXT at the streaming marker with FACE or text face."
  (when (and (stringp text)
             (not (string-empty-p text))
             agent-chat--streaming-marker
             (marker-position agent-chat--streaming-marker))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position agent-chat--streaming-marker))
        (let ((start (point)))
          (insert text)
          (agent-chat--bake-face start (point)
                                 (or face agent-chat--text-face))
          (set-marker agent-chat--streaming-marker (point))))
      (agent-chat-scroll-to-bottom))))

(defun agent-chat-end-streaming-message ()
  "Finalize streamed message and clear streaming state."
  (when (and agent-chat--streaming-marker
             (marker-position agent-chat--streaming-marker))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position agent-chat--streaming-marker))
        (unless agent-chat--streaming-skip-newline
          (insert "\n\n")))))
  (when agent-chat--streaming-marker
    (set-marker agent-chat--streaming-marker nil))
  (setq agent-chat--streaming-marker nil
        agent-chat--streaming-origin nil
        agent-chat--streaming-skip-newline nil
        agent-chat--streaming-started nil)
  (agent-chat-maybe-degrade-large-buffer))

(defun agent-chat-finalize-streaming-message (name text)
  "Replace the active streaming chunk with a NAME message containing TEXT."
  (let* ((content (or text ""))
         (start (and agent-chat--streaming-origin
                     (marker-position agent-chat--streaming-origin)))
         (prompt (and (markerp agent-chat--prompt-marker)
                      (marker-position agent-chat--prompt-marker))))
    (when (and start prompt (< start prompt))
      (let ((inhibit-read-only t))
        (delete-region start prompt)))
    (setq agent-chat--streaming-origin nil)
    (let ((agent-chat--streaming-skip-newline t))
      (agent-chat-insert-message name content)
      (agent-chat-end-streaming-message))))

;;; Streaming filter

(defun agent-chat-make-streaming-filter (parse-event-fn chat-buffer)
  "Return a process `:filter' that splits NDJSON lines.
PARSE-EVENT-FN: called with a JSON string, should return a status
string to display, or nil to skip.
CHAT-BUFFER: the chat buffer to update progress in.
The filter also appends raw output to the process buffer for the sentinel."
  (let ((line-buffer ""))
    (lambda (proc output)
      ;; Append to process buffer so sentinel can read full output
      (when (buffer-live-p (process-buffer proc))
        (with-current-buffer (process-buffer proc)
          (goto-char (point-max))
          (insert output)))
      ;; Split into lines and parse
      (setq line-buffer (concat line-buffer output))
      (let ((lines (split-string line-buffer "\n")))
        ;; Last element is incomplete line (or empty string if output ended with \n)
        (setq line-buffer (car (last lines)))
        ;; Process all complete lines
        (dolist (line (butlast lines))
          (when (and (not (string-empty-p (string-trim line)))
                     (buffer-live-p chat-buffer))
            (condition-case nil
                (when-let* ((status (funcall parse-event-fn line)))
                  (with-current-buffer chat-buffer
                    (agent-chat-update-progress status)))
              (error nil))))))))

;;; Walkie-talkie commands (!par, !psr, !pur, etc.)
;;
;; The ! prefix is for walkie-talkie actions — the infrastructure does
;; the tool work (HTTP calls, pattern search, backpack management) and
;; the agent does the judgement work (selecting patterns, writing
;; reflections).  Prompts use plain language to avoid triggering the
;; agent's own slash-command skills.

(defvar-local agent-chat--walkie-talkie-base-url nil
  "Base URL for walkie-talkie HTTP endpoints.
Falls back to `agent-chat-agency-base-url' if nil.")

(defun agent-chat--walkie-talkie-url ()
  "Return the base URL for walkie-talkie endpoints."
  (or agent-chat--walkie-talkie-base-url
      agent-chat-agency-base-url))

(defun agent-chat--walkie-command-p (text)
  "Return (COMMAND . ARGS) if TEXT starts with !, else nil."
  (when (string-match "\\`!\\([a-z]+\\)\\(?:[[:space:]]+\\(.*\\)\\)?\\'" text)
    (cons (match-string 1 text)
          (match-string 2 text))))

(defun agent-chat--extract-conversation ()
  "Extract conversation history from the chat buffer as plain text.
Returns the buffer content up to the separator line."
  (buffer-substring-no-properties
   (point-min)
   (if agent-chat--separator-start
       (marker-position agent-chat--separator-start)
     (point-max))))

;; --- HTTP helpers ---

(defun agent-chat--json-encodable (value)
  "Return VALUE converted to a form acceptable to Emacs JSON encoders.
Booleans and nil must be handled BEFORE the generic symbol case: in Emacs
Lisp `nil' and `t' are symbols, so `(symbol-name nil)' => \"nil\" and
`(symbol-name t)' => \"t\".  Letting those through stamped the literal string
\"nil\" into restore payloads (session-id/mission-id/...), which then poisoned
the roster and crashed invoke on `(subs \"nil\" 0 8)'.  Here `t' maps to JSON
true and nil-valued object keys are OMITTED (server treats missing == null)."
  (cond
   ((hash-table-p value) value)
   ((eq value t) t)
   ((null value) nil)
   ;; JSON false for `json-encode'; `symbol-name' would store ":json-false".
   ((eq value :json-false) :json-false)
   ((symbolp value)
    (symbol-name value))
   ((and (listp value) (consp value) (consp (car value)))
    (let ((obj (make-hash-table :test 'equal)))
      (dolist (entry value obj)
        (unless (null (cdr entry))
          (puthash (format "%s" (car entry))
                   (agent-chat--json-encodable (cdr entry))
                   obj)))))
   ((listp value)
    (mapcar #'agent-chat--json-encodable value))
   ((vectorp value)
    (apply #'vector (mapcar #'agent-chat--json-encodable value)))
   (t value)))

(defun agent-chat--walkie-post (path payload callback)
  "POST PAYLOAD (alist) to PATH under the walkie-talkie base URL.
CALLBACK is called with (STATUS-SYMBOL BODY-STRING).
STATUS-SYMBOL is `ok' or `error'."
  (let* ((url (concat (agent-chat--walkie-talkie-url) path))
         (url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/json")))
         (url-request-data (encode-coding-string
                            (json-serialize (agent-chat--json-encodable payload)) 'utf-8)))
    (url-retrieve
     url
     (lambda (status)
       (if (plist-get status :error)
           (let ((msg (format "%s" (plist-get status :error))))
             (kill-buffer)
             (funcall callback 'error msg))
         (goto-char url-http-end-of-headers)
         (let ((body (buffer-substring-no-properties (point) (point-max))))
           (kill-buffer)
           (funcall callback 'ok body))))
     nil t t)))

(defun agent-chat--walkie-get (path callback)
  "GET PATH under the walkie-talkie base URL.
CALLBACK is called with (STATUS-SYMBOL BODY-STRING)."
  (let ((url (concat (agent-chat--walkie-talkie-url) path)))
    (url-retrieve
     url
     (lambda (status)
       (if (plist-get status :error)
           (progn (kill-buffer)
                  (funcall callback 'error
                           (format "%s" (plist-get status :error))))
         (goto-char url-http-end-of-headers)
         (let ((body (buffer-substring-no-properties (point) (point-max))))
           (kill-buffer)
           (funcall callback 'ok body))))
     nil t t)))

;; --- !par: session reflection ---

(defun agent-chat--par-prompt (&optional hint)
  "Build a reflection prompt from conversation context.
Uses plain language to avoid triggering agent slash-command skills."
  (let ((conversation (agent-chat--extract-conversation)))
    (concat
     "Reflect on this session. Analyze the conversation below and produce "
     "a structured reflection with:\n"
     "- summary: one-line summary of the session\n"
     "- patterns_used: any recurring approaches applied (explicit or inferred)\n"
     "- what_went_well: specific successes (list)\n"
     "- what_could_improve: friction points (list)\n"
     "- suggestions: actionable improvements (list)\n\n"
     "IMPORTANT: Do NOT use any slash commands or tool calls. "
     "Just write the reflection directly as markdown text.\n\n"
     (if hint (format "Summary hint: %s\n\n" hint) "")
     "Conversation:\n"
     "```\n"
     (truncate-string-to-width conversation 8000 nil nil "...")
     "\n```\n\n"
     "Output in readable markdown. Keep it concise — focus on learning, "
     "not narration.")))

(defun agent-chat--handle-par (call-async-fn agent-name hint chat-buffer hooks)
  "Handle !par walkie-talkie command.
Sends a reflection prompt to the agent, displays the result, and
posts it to the evidence landscape as a PAR."
  (let ((prompt (agent-chat--par-prompt hint))
        (on-response (plist-get hooks :on-response))
        (author (or agent-chat--agent-id agent-chat--agent-name agent-name "unknown")))
    (setq agent-chat--pending-process
          (funcall call-async-fn
                   prompt
                   (lambda (response)
                     (when (buffer-live-p chat-buffer)
                       (with-current-buffer chat-buffer
                         (agent-chat-remove-thinking)
                         (agent-chat-insert-message agent-name response)
                         ;; Post to evidence endpoint
                         (agent-chat--walkie-post
                          "/api/alpha/evidence/par"
                          `(:summary ,response :author ,author)
                          (lambda (status body)
                            (when (buffer-live-p chat-buffer)
                              (with-current-buffer chat-buffer
                                (agent-chat-insert-message
                                 "system"
                                 (if (eq status 'ok)
                                     (format "[Reflection logged: %s]"
                                             (string-trim body))
                                   (format "[Failed to log reflection: %s]"
                                           body)))))))
                         (when (functionp on-response)
                           (funcall on-response response))
                         (goto-char (point-max))
                         (agent-chat-scroll-to-bottom))))))))

;; --- !psr: pattern selection ---

(defun agent-chat--psr-select-prompt (query candidates-text)
  "Build a pattern selection prompt from search results.
QUERY is the user's search term. CANDIDATES-TEXT is the formatted
list of matching patterns from the pattern library."
  (let ((conversation (agent-chat--extract-conversation)))
    (concat
     "The user wants to select a working pattern for their current task.\n\n"
     "Search query: " query "\n\n"
     "Matching patterns from the library:\n"
     candidates-text "\n\n"
     "Recent conversation context:\n"
     "```\n"
     (truncate-string-to-width conversation 4000 nil nil "...")
     "\n```\n\n"
     "Pick the SINGLE most relevant pattern from the candidates above. "
     "Reply with EXACTLY this format (no other text before it):\n\n"
     "SELECTED: <pattern-id>\n"
     "CONFIDENCE: high|medium|low\n"
     "RATIONALE: <one paragraph explaining why this pattern fits>\n\n"
     "IMPORTANT: Do NOT use any slash commands or tool calls. "
     "Just write the selection directly as plain text.")))

(defun agent-chat--parse-psr-response (response)
  "Parse SELECTED/CONFIDENCE/RATIONALE from agent response.
Returns alist with :pattern-id :confidence :rationale, or nil on failure."
  (let ((pattern-id nil)
        (confidence nil)
        (rationale nil))
    (when (string-match "SELECTED:[[:space:]]*\\(.+\\)" response)
      (setq pattern-id (string-trim (match-string 1 response))))
    (when (string-match "CONFIDENCE:[[:space:]]*\\(high\\|medium\\|low\\)" response)
      (setq confidence (string-trim (match-string 1 response))))
    (when (string-match "RATIONALE:[[:space:]]*\\(.+\\)" response)
      (setq rationale (string-trim (match-string 1 response))))
    (when pattern-id
      `((:pattern-id . ,pattern-id)
        (:confidence . ,(or confidence "medium"))
        (:rationale . ,(or rationale ""))))))

(defun agent-chat--handle-psr (call-async-fn agent-name query chat-buffer hooks)
  "Handle !psr walkie-talkie command.
Searches the pattern library via HTTP, presents candidates to the
agent for selection, and posts the result as evidence."
  (if (not query)
      (when (buffer-live-p chat-buffer)
        (with-current-buffer chat-buffer
          (agent-chat-remove-thinking)
          (agent-chat-insert-message "system" "[Usage: !psr <search query>]")))
    (let ((on-response (plist-get hooks :on-response))
          (author (or agent-chat--agent-id agent-chat--agent-name agent-name "unknown")))
      (agent-chat--walkie-get
       (format "/api/alpha/patterns/search?q=%s" (url-hexify-string query))
       (lambda (status body)
         (when (buffer-live-p chat-buffer)
           (with-current-buffer chat-buffer
             (if (eq status 'error)
                 (progn
                   (agent-chat-remove-thinking)
                   (agent-chat-insert-message
                    "system" (format "[Pattern search failed: %s]" body)))
               (let ((prompt (agent-chat--psr-select-prompt query body)))
                 (setq agent-chat--pending-process
                       (funcall
                        call-async-fn prompt
                        (lambda (response)
                          (when (buffer-live-p chat-buffer)
                            (with-current-buffer chat-buffer
                              (agent-chat-remove-thinking)
                              (agent-chat-insert-message agent-name response)
                              (let ((parsed (agent-chat--parse-psr-response response)))
                                (if parsed
                                    (agent-chat--walkie-post
                                     "/api/alpha/evidence/psr"
                                     `(:pattern-id ,(alist-get :pattern-id parsed)
                                       :query ,query
                                       :rationale ,(alist-get :rationale parsed)
                                       :confidence ,(alist-get :confidence parsed)
                                       :author ,author)
                                     (lambda (st bd)
                                       (when (buffer-live-p chat-buffer)
                                         (with-current-buffer chat-buffer
                                           (agent-chat-insert-message
                                            "system"
                                            (if (eq st 'ok)
                                                (format "[Pattern selected: %s — %s]"
                                                        (alist-get :pattern-id parsed)
                                                        (string-trim bd))
                                              (format "[Failed to log: %s]" bd)))))))
                                  (agent-chat-insert-message
                                   "system"
                                   "[Could not parse pattern selection from response]")))
                              (when (functionp on-response)
                                (funcall on-response response))
                              (goto-char (point-max))
                              (agent-chat-scroll-to-bottom)))))))))))))))

;; --- !pur: pattern use record ---

(defun agent-chat--pur-prompt (pattern-id)
  "Build a pattern outcome prompt.
PATTERN-ID is the active pattern from the backpack."
  (let ((conversation (agent-chat--extract-conversation)))
    (concat
     "You have been working with the pattern: " pattern-id "\n\n"
     "Review the conversation below and assess the outcome of "
     "applying this pattern.\n\n"
     "Conversation:\n"
     "```\n"
     (truncate-string-to-width conversation 4000 nil nil "...")
     "\n```\n\n"
     "Reply with EXACTLY this format (no other text before it):\n\n"
     "OUTCOME: success|partial|failure\n"
     "ACTIONS: <what was done while using this pattern>\n"
     "PREDICTION-ERROR: low|medium|high\n"
     "NOTES: <brief reflection on how well the pattern fit>\n\n"
     "IMPORTANT: Do NOT use any slash commands or tool calls. "
     "Just write the assessment directly as plain text.")))

(defun agent-chat--parse-pur-response (response)
  "Parse OUTCOME/ACTIONS/PREDICTION-ERROR/NOTES from agent response."
  (let ((outcome nil) (actions nil) (pred-err nil) (notes nil))
    (when (string-match "OUTCOME:[[:space:]]*\\(success\\|partial\\|failure\\)" response)
      (setq outcome (match-string 1 response)))
    (when (string-match "ACTIONS:[[:space:]]*\\(.+\\)" response)
      (setq actions (string-trim (match-string 1 response))))
    (when (string-match "PREDICTION-ERROR:[[:space:]]*\\(low\\|medium\\|high\\)" response)
      (setq pred-err (match-string 1 response)))
    (when (string-match "NOTES:[[:space:]]*\\(.+\\)" response)
      (setq notes (string-trim (match-string 1 response))))
    (when outcome
      `((:outcome . ,outcome)
        (:actions . ,(or actions ""))
        (:prediction-error . ,(or pred-err "medium"))
        (:notes . ,(or notes ""))))))

(defun agent-chat--handle-pur (call-async-fn agent-name _args chat-buffer hooks)
  "Handle !pur walkie-talkie command.
Checks the agent's backpack for an active pattern, asks the agent
to assess the outcome, and posts the result as evidence."
  (let ((on-response (plist-get hooks :on-response))
        (author (or agent-chat--agent-id agent-chat--agent-name agent-name "unknown")))
    ;; Step 1: check backpack
    (agent-chat--walkie-get
     (format "/api/alpha/backpack/%s" (url-hexify-string author))
     (lambda (status body)
       (when (buffer-live-p chat-buffer)
         (with-current-buffer chat-buffer
           (if (eq status 'error)
               (progn
                 (agent-chat-remove-thinking)
                 (agent-chat-insert-message
                  "system" (format "[Backpack check failed: %s]" body)))
             (let* ((parsed (ignore-errors
                              (json-parse-string body :object-type 'alist)))
                    (backpack (alist-get 'backpack parsed))
                    (pattern-id (or (alist-get 'backpack/active-pattern backpack)
                                    (and (hash-table-p backpack)
                                         (gethash "backpack/active-pattern" backpack)))))
               (if (not pattern-id)
                   (progn
                     (agent-chat-remove-thinking)
                     (agent-chat-insert-message
                      "system" "[No active pattern in backpack. Use !psr first.]"))
                 ;; Step 2: ask agent to assess outcome
                 (let ((prompt (agent-chat--pur-prompt pattern-id)))
                   (setq agent-chat--pending-process
                         (funcall call-async-fn
                                  prompt
                                  (lambda (response)
                                    (when (buffer-live-p chat-buffer)
                                      (with-current-buffer chat-buffer
                                        (agent-chat-remove-thinking)
                                        (agent-chat-insert-message agent-name response)
                                        ;; Step 3: parse and post evidence
                                        (let ((result (agent-chat--parse-pur-response response)))
                                          (if result
                                              (agent-chat--walkie-post
                                               "/api/alpha/evidence/pur"
                                               `(:pattern-id ,pattern-id
                                                 :outcome ,(alist-get :outcome result)
                                                 :actions ,(alist-get :actions result)
                                                 :prediction-error ,(alist-get :prediction-error result)
                                                 :author ,author)
                                               (lambda (status body)
                                                 (when (buffer-live-p chat-buffer)
                                                   (with-current-buffer chat-buffer
                                                     (agent-chat-insert-message
                                                      "system"
                                                      (if (eq status 'ok)
                                                          (format "[Outcome recorded for %s: %s — %s]"
                                                                  pattern-id
                                                                  (alist-get :outcome result)
                                                                  (string-trim body))
                                                        (format "[Failed to log outcome: %s]"
                                                                body)))))))
                                            (agent-chat-insert-message
                                             "system"
                                             "[Could not parse outcome from response]")))
                                        (when (functionp on-response)
                                          (funcall on-response response))
                                        (goto-char (point-max))
                                        (agent-chat-scroll-to-bottom))))))))))))))))

;;; Send

(defvar agent-chat-user-speaker "joe"
  "Display name attributed to injected input in `agent-chat-send-input'.
Bind to e.g. \"continuation\" when an auto-resume is injected, so the turn is
not mis-attributed to the human operator.")

(defvar-local agent-chat--pending-turn-origin nil
  "Origin of the currently pending turn: `operator' or `unsolicited'.")

(defvar-local agent-chat--queued-operator-turns nil
  "FIFO of turns captured while another turn is in flight.
Operator turns queue here behind any in-flight turn, and unsolicited
turns queue here behind an in-flight operator turn — each entry keeps its own
:speaker and :origin so nothing is mis-attributed when it drains.")

(defvar-local agent-chat--queued-turn-watchdog nil
  "Timer that promotes accepted queued turns after a dead transport.")

(defcustom agent-chat-queued-turn-watchdog-interval 0.25
  "Seconds between checks for a turn stranded behind a dead process."
  :type 'number
  :group 'agent-chat)

(defun agent-chat--stop-queued-turn-watchdog ()
  "Stop this buffer's queued-turn recovery timer."
  (when (timerp agent-chat--queued-turn-watchdog)
    (cancel-timer agent-chat--queued-turn-watchdog))
  (setq agent-chat--queued-turn-watchdog nil))

(defun agent-chat--queued-turn-watchdog-tick (buffer)
  "Promote BUFFER's oldest accepted turn when no transport is still live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (null agent-chat--queued-operator-turns)
          (agent-chat--stop-queued-turn-watchdog)
        (unless (agent-chat--turn-busy-p)
          (agent-chat--drain-queued-operator-turns))
        (when (null agent-chat--queued-operator-turns)
          (agent-chat--stop-queued-turn-watchdog))))))

(defun agent-chat--ensure-queued-turn-watchdog ()
  "Ensure accepted turns cannot wait indefinitely for another operator send."
  (unless (timerp agent-chat--queued-turn-watchdog)
    (setq agent-chat--queued-turn-watchdog
          (run-at-time agent-chat-queued-turn-watchdog-interval
                       agent-chat-queued-turn-watchdog-interval
                       #'agent-chat--queued-turn-watchdog-tick
                       (current-buffer)))
    (add-hook 'kill-buffer-hook #'agent-chat--stop-queued-turn-watchdog nil t)))

(defcustom agent-chat-queued-turns-file
  (expand-file-name "agent-chat/queued-turns.el" user-emacs-directory)
  "Durable store for turns accepted behind an in-flight turn.
The store contains data only: transport functions and hooks are supplied by
the recreated REPL buffer before a restored turn is drained."
  :type 'file
  :group 'agent-chat)

(defun agent-chat--queue-store-key ()
  "Return the durable queue key for the current agent/session, or nil.
A buffer with no real session yet has no key: \"pending\", or the
\"<agent> (awaiting session)\" placeholder that `cr new' starts with.  Every
fresh buffer for an agent shares that placeholder, so a turn stored under it
was restored into the next new session.  On 2026-11-23 a new claude-12
buffer sent a turn queued on 2026-11-07 as its first message."
  (when (and (stringp agent-chat--agent-id)
             (not (string-empty-p agent-chat--agent-id))
             (stringp agent-chat--session-id)
             (not (string-empty-p agent-chat--session-id))
             (not (equal agent-chat--session-id "pending"))
             (not (string-match-p "(awaiting session)" agent-chat--session-id)))
    (concat agent-chat--agent-id "\0" agent-chat--session-id)))

(defun agent-chat--queue-text-decode (text)
  "Return TEXT as multibyte text.
Older writes left non-ASCII as octal escapes, which `read' returns as a
unibyte string; sent as is, `json-serialize' rejects it."
  (if (and (stringp text)
           (not (multibyte-string-p text))
           (string-match-p "[^[:ascii:]]" text))
      (decode-coding-string text 'utf-8)
    text))

(defun agent-chat--read-queue-store ()
  "Read the durable queued-turn alist, returning nil for an absent store."
  (when (file-readable-p agent-chat-queued-turns-file)
    (condition-case err
        (with-temp-buffer
          (let ((coding-system-for-read 'utf-8-unix))
            (insert-file-contents agent-chat-queued-turns-file))
          (mapcar (lambda (cell)
                    (cons (car cell)
                          (mapcar (lambda (entry)
                                    (if (plist-member entry :text)
                                        (plist-put (copy-sequence entry) :text
                                                   (agent-chat--queue-text-decode
                                                    (plist-get entry :text)))
                                      entry))
                                  (cdr cell))))
                  (read (current-buffer))))
      (error
       (message "agent-chat queued-turn store unreadable: %s"
                (error-message-string err))
       nil))))

(defun agent-chat--write-queue-store (store)
  "Atomically write queued-turn alist STORE."
  (let ((dir (file-name-directory agent-chat-queued-turns-file)))
    (make-directory dir t)
    (let ((temporary (make-temp-file (expand-file-name ".queued-turns-" dir))))
      (unwind-protect
          (progn
            (with-temp-file temporary
              (setq buffer-file-coding-system 'utf-8-unix)
              (let ((print-length nil) (print-level nil))
                (prin1 store (current-buffer))
                (insert "\n")))
            (rename-file temporary agent-chat-queued-turns-file t))
        (when (file-exists-p temporary)
          (delete-file temporary))))))

(defun agent-chat--serializable-queued-turn (entry)
  "Return the data-only durable representation of queued ENTRY."
  (list :text (plist-get entry :text)
        :agent-name (plist-get entry :agent-name)
        :speaker (plist-get entry :speaker)
        :origin (plist-get entry :origin)
        :provenance (copy-tree (plist-get entry :provenance))))

(defun agent-chat--persist-queued-turns ()
  "Persist the current session's accepted queued turns."
  (when-let* ((key (agent-chat--queue-store-key)))
    (let* ((store (agent-chat--read-queue-store))
           (entries (mapcar #'agent-chat--serializable-queued-turn
                            agent-chat--queued-operator-turns))
           (cell (assoc key store)))
      (if entries
          (if cell
              (setcdr cell entries)
            (push (cons key entries) store))
        (setq store (assoc-delete-all key store)))
      (agent-chat--write-queue-store store))))

(defun agent-chat--restore-queued-turns ()
  "Restore this agent/session's data-only accepted FIFO from disk."
  (when-let* ((key (agent-chat--queue-store-key))
              (entries (cdr (assoc key (agent-chat--read-queue-store)))))
    (unless agent-chat--queued-operator-turns
      (setq agent-chat--queued-operator-turns (copy-tree entries)))))

(defun agent-chat--hydrate-queued-transports (call-async-fn agent-name hooks)
  "Attach current transport CALL-ASYNC-FN, AGENT-NAME and HOOKS to restored turns."
  (dolist (entry agent-chat--queued-operator-turns)
    (unless (functionp (plist-get entry :call-async-fn))
      (plist-put entry :call-async-fn call-async-fn)
      (plist-put entry :agent-name (or (plist-get entry :agent-name) agent-name))
      (plist-put entry :hooks hooks))
    (unless (and (markerp (plist-get entry :display-start))
                 (marker-position (plist-get entry :display-start))
                 (markerp (plist-get entry :display-end))
                 (marker-position (plist-get entry :display-end)))
      (agent-chat--insert-queued-display entry))))

(defun agent-chat--insert-queued-display (entry)
  "Show accepted queued ENTRY above the prompt and remember its exact region.
The queued row is presentation only: the ordinary `agent-chat--start-turn'
insertion remains the sole turn/evidence insertion when ENTRY is promoted."
  (when (and (markerp agent-chat--prompt-marker)
             (marker-position agent-chat--prompt-marker))
    (let ((start (copy-marker (marker-position agent-chat--prompt-marker) nil))
          (speaker (or (plist-get entry :speaker) "joe")))
      (agent-chat-insert-message (format "%s (queued)" speaker)
                                 (plist-get entry :text))
      (plist-put entry :display-start start)
      (plist-put entry :display-end
                 (copy-marker (marker-position agent-chat--prompt-marker) nil)))))

(defun agent-chat--remove-queued-display (entry)
  "Remove ENTRY's queued presentation row before promoting the turn."
  (let ((start (plist-get entry :display-start))
        (end (plist-get entry :display-end)))
    (when (and (markerp start) (marker-position start)
               (markerp end) (marker-position end)
               (<= (marker-position start) (marker-position end)))
      (let ((inhibit-read-only t))
        (delete-region (marker-position start) (marker-position end))))
    (when (markerp start) (set-marker start nil))
    (when (markerp end) (set-marker end nil))))

(defun agent-chat--operator-speaker-p (speaker)
  "Non-nil when SPEAKER should be treated as the human operator."
  (equal (or speaker "joe") "joe"))

(defun agent-chat--queue-turn (call-async-fn agent-name hooks text speaker origin)
  "Queue TEXT as a SPEAKER/ORIGIN turn behind the in-flight turn."
  (let ((entry (list :text text
                     :call-async-fn call-async-fn
                     :agent-name agent-name
                     :hooks hooks
                     :speaker speaker
                     :origin origin
                     :provenance (copy-tree (or agent-turn-origin-input
                                                (agent-turn-origin-decide origin speaker))))))
    (setq agent-chat--queued-operator-turns
          (append agent-chat--queued-operator-turns (list entry)))
    (agent-chat--persist-queued-turns)
    (agent-chat--insert-queued-display entry)
    (agent-chat--ensure-queued-turn-watchdog)))

(defun agent-chat--queue-operator-turn (call-async-fn agent-name hooks)
  "Queue current input as an operator turn behind an in-flight turn."
  (let ((text (buffer-substring-no-properties
               (marker-position agent-chat--input-start)
               (point-max))))
    (unless (string-empty-p (string-trim text))
      (delete-region (marker-position agent-chat--input-start) (point-max))
      (agent-chat--queue-turn call-async-fn agent-name hooks
                              (string-trim text) "joe" 'operator)
      (message "%s queued behind the current turn"
               (capitalize agent-name)))))

(defvar-local agent-chat--finishing-turn nil
  "Non-nil while closing a turn's UI, even after its transport has exited.")

(defcustom agent-chat-exited-transport-grace 2.0
  "Seconds an exited transport still holds the turn slot.
Emacs marks a process dead before it runs the process sentinel, and the
sentinel is what closes the turn.  Draining in that gap started the next
queued turn, and the late sentinel then cleared that turn's origin
\(claude-69, 2026-12-20).  After the grace a transport that died without
its sentinel closing the turn no longer blocks the queue."
  :type 'number
  :group 'agent-chat)

(defun agent-chat--exited-transport-pending-p (proc)
  "Non-nil while PROC has exited but may still be awaiting its sentinel."
  (when (and (processp proc) (not (process-live-p proc)))
    (let ((seen (process-get proc 'agent-chat-seen-exited)))
      (unless seen
        (setq seen (float-time))
        (process-put proc 'agent-chat-seen-exited seen))
      (< (- (float-time) seen) agent-chat-exited-transport-grace))))

(defun agent-chat--turn-busy-p ()
  (or agent-chat--finishing-turn
      (process-live-p agent-chat--pending-process)
      (agent-chat--exited-transport-pending-p agent-chat--pending-process)))

(defun agent-chat--drain-queued-operator-turns ()
  "Start the next queued turn (operator or unsolicited), if any."
  (when (and (not (agent-chat--turn-busy-p))
             agent-chat--queued-operator-turns)
    (let* ((entry (car agent-chat--queued-operator-turns))
           (text (plist-get entry :text))
           (call-async-fn (plist-get entry :call-async-fn))
           (agent-name (plist-get entry :agent-name))
           (hooks (plist-get entry :hooks))
           (agent-turn-origin-input (plist-get entry :provenance))
           (speaker (or (plist-get entry :speaker) "joe"))
           (origin (or (plist-get entry :origin) 'operator)))
      (setq agent-chat--queued-operator-turns
            (cdr agent-chat--queued-operator-turns))
      (agent-chat--persist-queued-turns)
      (agent-chat--remove-queued-display entry)
      (agent-chat--start-turn call-async-fn agent-name hooks text speaker origin))))

(defun agent-chat--finish-pending-turn ()
  "Clear pending-turn metadata and drain any queued turn."
  (setq agent-chat--pending-turn-origin nil
        agent-turn-origin-current nil)
  (agent-chat--drain-queued-operator-turns))

(defun agent-chat--complete-turn (finish-ui)
  "Run FINISH-UI while holding the turn slot, then release and drain it.
Turn-end hooks can spin the Emacs event loop; a send arriving then must
queue, even though the previous process is already dead."
  (unwind-protect
      (let ((agent-chat--finishing-turn t))
        (setq agent-chat--pending-process nil)
        (funcall finish-ui))
    (agent-chat--finish-pending-turn)))

(defun agent-chat--finish-agency-stream
    (proc chat-buffer callback response streamed-text-p)
  "Finish PROC's streamed turn, ignoring a superseded or interrupted PROC.
Only call CALLBACK for a reply that wasn't already displayed by the filter."
  (unwind-protect
      (when (buffer-live-p chat-buffer)
        (with-current-buffer chat-buffer
          (when (eq proc agent-chat--pending-process)
            (if streamed-text-p
                (agent-chat--complete-turn
                 (lambda ()
                   (agent-chat-end-streaming-message)
                   (agent-chat-remove-thinking)
                   (agent-chat-finish-turn!)
                   (agent-chat-scroll-to-bottom)))
              (when agent-chat--streaming-started
                (agent-chat-end-streaming-message))
              (funcall callback response)))))
    (when (buffer-live-p (process-buffer proc))
      (kill-buffer (process-buffer proc)))))

(defun agent-chat--start-turn
    (call-async-fn agent-name hooks text speaker origin)
  "Start one chat turn using TEXT attributed to SPEAKER and ORIGIN.
ORIGIN is `operator' for ordinary user turns and `unsolicited' for background
continuations/notifications. Unsolicited turns have their own reply slot and any
operator input arriving while they run is queued for the next turn."
  (let* ((trimmed (string-trim text))
         (walkie (and (agent-chat--operator-speaker-p speaker)
                      (agent-chat--walkie-command-p trimmed)))
         (chat-buffer (current-buffer))
         (before-send (plist-get hooks :before-send))
         (on-response (plist-get hooks :on-response))
         (on-launch-error (plist-get hooks :on-launch-error)))
    (setq agent-turn-origin-current
          (copy-tree (or agent-turn-origin-input
                         (agent-turn-origin-decide origin speaker))))
    (agent-chat-insert-message speaker trimmed)
    ;; Everything from here to the launch is guarded.  A C-g (or a throw)
    ;; before CALL-ASYNC-FN returns is not an `error', so the
    ;; `condition-case' below never saw it: on 2026-11-19 a quit through the
    ;; debugger (debug-on-quit) left codex-17's turn 7 showing "Queued" for
    ;; 50 minutes with nothing sent to Agency and nothing to interrupt.
    (let ((launched nil))
      (unwind-protect
          (progn
	    (when (agent-chat--operator-speaker-p speaker)
	      (agent-chat--maybe-auto-clock-from-turn trimmed))
	    ;; The turn gets its id before anything is emitted for it.  Until
	    ;; 2026-10-14 the counter advanced after :before-send, so the operator's
	    ;; evidence row carried the previous turn's id while the assistant row
	    ;; and the 象 turn record carried the new one: every typed exchange in
	    ;; the store was split across two turn ids (claude-16 session, 10 of 10
	    ;; acknowledged records off by one).
	    (cl-incf agent-chat--turn-counter)
	    (setq agent-chat--current-turn-id
		  (format "%s-turn-%d"
			  (or agent-chat--agent-id agent-name "agent")
			  agent-chat--turn-counter))
	    ;; The evidence hook is synchronous.  It sets this shared acknowledgement
	    ;; only after futon1b has accepted this exact user turn.
	    (setq agent-chat--last-evidence-id nil
		  agent-chat--last-evidence-id-pending nil)
	    (when (functionp before-send)
	      (funcall before-send trimmed))
	    (when (and (agent-chat--operator-speaker-p speaker)
		       (agent-chat--acceptance-command trimmed))
	      (agent-chat--check-acceptance trimmed agent-chat--last-evidence-id
					    agent-chat--last-evidence-id-pending))
	    (setq agent-chat--last-auto-clock-witness nil)
	    (agent-chat-insert-thinking)
	    (agent-chat-start-turn-commit-window!)
	    (agent-chat--refresh-prompt-line! "> ")
	    (setq agent-chat--done-prompt-line nil)
	    (agent-chat--prefetch-prompt-line!)
	    (setq agent-chat--turn-start-time (float-time))
	    (setq agent-chat--pending-turn-origin origin)
	    (redisplay)
	    (condition-case err
		(pcase (car walkie)
		  ("par"
		   (agent-chat--handle-par call-async-fn agent-name
					   (cdr walkie) chat-buffer hooks))
		  ("psr"
		   (agent-chat--handle-psr call-async-fn agent-name
					   (cdr walkie) chat-buffer hooks))
		  ("pur"
		   (agent-chat--handle-pur call-async-fn agent-name
					   (cdr walkie) chat-buffer hooks))
		  (_
		   (setq agent-chat--pending-process
			 (funcall call-async-fn
				  trimmed
				  (lambda (response)
				    (when (buffer-live-p chat-buffer)
				      (with-current-buffer chat-buffer
                                        (agent-chat--complete-turn
                                         (lambda ()
                                           (agent-chat-remove-thinking)
                                           (agent-chat-insert-message agent-name response)
                                           (when (functionp on-response)
                                             (funcall on-response response))
                                           (agent-chat-finish-turn!)
                                           (agent-chat-scroll-to-bottom))))))))))
	      (error
	       (setq agent-chat--pending-process nil)
	       (setq agent-chat--pending-turn-origin nil)
	       (setq agent-chat--turn-git-heads nil)
	       (agent-chat-remove-thinking)
	       (let ((msg (format "[Error launching %s process: %s]"
				  agent-name
				  (error-message-string err))))
		 (agent-chat-insert-message agent-name msg)
		 (when (functionp on-launch-error)
		   (funcall on-launch-error msg)))
	       (agent-chat--drain-queued-operator-turns)))
	    (setq launched t))
        (unless launched
          (agent-chat--abort-unlaunched-turn chat-buffer trimmed speaker))))))

(defun agent-chat--abort-unlaunched-turn (chat-buffer text speaker)
  "Undo the visible half of a turn in CHAT-BUFFER whose launch never finished.
Called when a quit or throw left `agent-chat--start-turn' before the agent
call returned.  Removes the live Queued line, clears the pending-turn state,
says so in the transcript, and for an operator SPEAKER puts TEXT back at an
empty prompt so RET resends it.  Never signals: it runs while a quit unwinds."
  (when (buffer-live-p chat-buffer)
    (with-current-buffer chat-buffer
      (let ((inhibit-quit t))
        (condition-case err
            (let ((operator (agent-chat--operator-speaker-p speaker)))
              (setq agent-chat--pending-process nil
                    agent-chat--pending-turn-origin nil
                    agent-chat--turn-git-heads nil
                    agent-turn-origin-current nil)
              (agent-chat-remove-thinking)
              (let ((restore (and operator
                                  (markerp agent-chat--input-start)
                                  (marker-position agent-chat--input-start)
                                  (string-blank-p
                                   (buffer-substring-no-properties
                                    agent-chat--input-start (point-max))))))
                (agent-chat-insert-message
                 "system"
                 (if restore
                     "[send interrupted in Emacs before it reached the agent; your text is back at the prompt, RET resends it]"
                   (format "[send interrupted in Emacs before it reached the agent; not resent: %s]"
                           text)))
                (when restore
                  (goto-char (point-max))
                  (insert text))))
          (error
           (message "agent-chat: cleanup after interrupted send failed: %s"
                    (error-message-string err))))))))

(defun agent-chat-send-unsolicited-input
    (call-async-fn agent-name text &optional speaker hooks provenance)
  "Start an unsolicited continuation/notification turn with TEXT.
The turn is attributed to SPEAKER (default \"continuation\") and will never
consume the reply slot of a later operator message. If another turn is already
in flight, the unsolicited turn is QUEUED and drains when the current turn
finishes — never signal an error here: the caller (e.g. the park delivery
path) may already have recorded the delivery, so refusing would lose it."
  (let ((agent-turn-origin-input
         (or provenance (agent-turn-origin-decide 'unsolicited speaker))))
    (agent-chat--hydrate-queued-transports call-async-fn agent-name hooks)
    (if (or (agent-chat--turn-busy-p) agent-chat--queued-operator-turns)
        (progn
          (agent-chat--queue-turn call-async-fn agent-name hooks text
                                  (or speaker "continuation") 'unsolicited)
          (agent-chat--drain-queued-operator-turns))
      (agent-chat--start-turn call-async-fn agent-name hooks text
                              (or speaker "continuation") 'unsolicited))))

(defun agent-chat--undo-command (text)
  "Return nil, `undo', or the explicit effect id named by TEXT."
  (let ((normalized (downcase (string-trim text))))
    (setq normalized (replace-regexp-in-string "[.!?,;]+\\'" "" normalized))
    (when (string-match "\\`undo\\(?:[[:space:]]+\\(act:[^[:space:]]+\\)\\)?\\'"
                        normalized)
      (or (match-string 1 normalized) 'undo))))

(defun agent-chat--acceptance-command (text)
  "Return (OFFER-ID . OPTION-ID) when TEXT is a classical acceptance, else nil.
Mirrors `futon3c.agency.agreement-record/parse-acceptance': trim, strip one
trailing . or ! and a leading `🈸:', then exactly `yes', `yes N', `yes act:ID'
or `yes act:ID N'.
Only `yes' is case-insensitive; either id may be nil."
  (let* ((trimmed (string-trim text))
         ;; "🈸:yes" answers an agent's 🈸 paragraph (Joe, 2026-10-01).
         (normalized (string-trim
                      (replace-regexp-in-string
                       "\\`🈸:[[:space:]]*" ""
                       (replace-regexp-in-string "[.!]\\'" "" trimmed))))
         (case-fold-search nil))
    (when (string-match
           (concat "\\`[Yy][Ee][Ss]\\(?:[[:space:]]+\\(?:\\(act:[^[:space:]]+\\)"
                   "\\(?:[[:space:]]+\\([0-9]+\\)\\)?\\|\\([0-9]+\\)\\)\\)?\\'")
           normalized)
      (cons (match-string 1 normalized)
            (or (match-string 2 normalized) (match-string 3 normalized))))))

(defun agent-chat--insert-undo-line (text)
  "Insert one operator undo status line and redraw the prompt."
  (agent-chat-insert-message "system" text)
  (when (and (fboundp 'agent-chat--fetch-prompt-line)
             (fboundp 'agent-chat--refresh-prompt-line!))
    (when-let* ((prompt (agent-chat--fetch-prompt-line)))
      (agent-chat--refresh-prompt-line! prompt))))

(defun agent-chat--agreement-reason (body)
  "Return BODY's reason as display text, without keyword punctuation."
  (let ((reason (plist-get body :reason)))
    (cond ((keywordp reason) (substring (symbol-name reason) 1))
          ((symbolp reason) (symbol-name reason))
          ((stringp reason) reason)
          (t "unknown"))))

(defun agent-chat--insert-note (text)
  "Insert TEXT above the prompt as one dim, indented line.
For short status lines (an acceptance outcome) that should not read as a
message: no name, no blank line after, `shadow' face.  Joe, 2026-10-01:
\"the system messages are a bit in-your-face\"."
  (let ((inhibit-read-only t)
        (at-end (>= (point) (marker-position agent-chat--input-start))))
    (save-excursion
      (goto-char (marker-position agent-chat--prompt-marker))
      (let ((start (point)))
        (insert "  " text "\n")
        (agent-chat--bake-face start (point) 'shadow)))
    (when at-end
      (agent-chat-scroll-to-bottom))))

(defun agent-chat--short-act (id)
  "Return ID shortened to act:XXXXXXXX, or ID unchanged if it is not an act id."
  (if (and (stringp id) (string-match "\\`act:\\([0-9a-f]\\{8\\}\\)" id))
      (concat "act:" (match-string 1 id))
    (or id "?")))

(defun agent-chat--report-acceptance (status body)
  "Insert the one-line outcome of an acceptance request: STATUS and parsed BODY.
The next turn's header carries the full ids, so this line uses short ones."
  (agent-chat--insert-note
   (cond
    ((eql status 200)
     (let* ((record (plist-get body :record))
            ;; JSON null parses as :null, which is non-nil.
            (grant (let ((g (plist-get body :grant)))
                     (and (not (eq g :null)) g))))
       (concat
        (format "✓ agreed: option %s of %s (agreement %s)"
                (or (plist-get record :agreement/option-id) "?")
                (agent-chat--short-act (plist-get record :agreement/offer))
                (agent-chat--short-act (plist-get record :id)))
        (cond (grant
               (format "; grant %s until %s"
                       (agent-chat--short-act (plist-get grant :id))
                       (or (plist-get grant :until) "?")))
              ((equal (plist-get body :grant-reason) "grant-write-failed")
               "; grant write failed")
              (t "")))))
    ((and (eql status 409)
          (equal "ambiguous" (agent-chat--agreement-reason body)))
     "? yes was ambiguous; the agent will ask which")
    ((eql status 409)
     (format "✗ yes not recorded: %s" (agent-chat--agreement-reason body)))
    (t
     (format "✗ yes not checked: %s"
             (cond ((and status (not (eql status 0)) (plist-get body :reason))
                    (format "http %s, %s" status (agent-chat--agreement-reason body)))
                   ((and status (not (eql status 0))) (format "http %s" status))
                   (t "timeout")))))))

(defvar agent-chat--acceptances-awaiting-evidence nil
  "Alist of evidence id -> (BUFFER . TEXT): acceptances whose operator turn
was queued in the evidence outbox when they were typed.  Each is checked
when the outbox acknowledges its row (`agent-chat-evidence--finish-replay').")

(defun agent-chat--check-acceptance (text evidence-id &optional pending-id)
  "Record classical acceptance TEXT backed by EVIDENCE-ID, without blocking.
The request runs in the background and its outcome line is inserted in this
buffer when it returns: on 2026-10-01 the route took 11 s under futon1b load,
so a blocking call either froze Emacs or reported a recorded agreement as
\"not checked\".  TEXT is never consumed or changed.
When the turn's evidence row is only queued (PENDING-ID, no acknowledged
EVIDENCE-ID), the check waits for the outbox to deliver it.  Until
2026-11-18 it reported \"not checked: no evidence id\" although the row
landed seconds later (claude-5 buffer, turn-1bWqsV)."
  (if (and (not (and (stringp evidence-id) (not (string-empty-p evidence-id))))
           (stringp pending-id) (not (string-empty-p pending-id)))
      (progn
        (push (cons pending-id (cons (current-buffer) text))
              agent-chat--acceptances-awaiting-evidence)
        (agent-chat--insert-note "· yes will be checked when its evidence lands"))
    (agent-chat--check-acceptance-now text evidence-id)))

(defun agent-chat--resume-acceptance (evidence-id outcome)
  "Check, or report, the acceptance waiting on EVIDENCE-ID after OUTCOME."
  (when-let* ((entry (assoc evidence-id agent-chat--acceptances-awaiting-evidence)))
    (setq agent-chat--acceptances-awaiting-evidence
          (delq entry agent-chat--acceptances-awaiting-evidence))
    (let ((buffer (cadr entry)) (text (cddr entry)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (eq outcome 'acked)
              (agent-chat--check-acceptance-now text evidence-id)
            (agent-chat--insert-note
             "✗ yes not checked: its evidence was rejected")))))))

(defun agent-chat--check-acceptance-now (text evidence-id)
  "Record acceptance TEXT backed by acknowledged EVIDENCE-ID, without blocking."
  (when-let* ((agent-id (and (stringp agent-chat--agent-id)
                             (not (string-empty-p agent-chat--agent-id))
                             agent-chat--agent-id))
              (session-id (and (stringp agent-chat--session-id)
                               (not (string-empty-p agent-chat--session-id))
                               (not (equal agent-chat--session-id "pending"))
                               agent-chat--session-id)))
    (if (not (and (stringp evidence-id) (not (string-empty-p evidence-id))))
        (agent-chat--insert-note "✗ yes not checked: no evidence id")
      (let ((origin (current-buffer)))
        (agent-chat--agreement-post-async
         (format "%s/api/alpha/agreement"
                 (string-remove-suffix "/" agent-chat-agency-base-url))
         `((agent . ,agent-id) (session . ,session-id)
           (text . ,text) (evidence-id . ,evidence-id))
         (lambda (response)
           (when (buffer-live-p origin)
             (with-current-buffer origin
               (agent-chat--report-acceptance (plist-get response :status)
                                              (plist-get response :json))))))))))

(defun agent-chat--agreement-post-async (url payload callback)
  "POST JSON PAYLOAD to URL in the background; call CALLBACK with a plist.
The plist has :status (0 when no HTTP answer arrived in
`agent-chat-agreement-timeout' seconds) and :json, the parsed body."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json")
                                     ("Accept" . "application/json")))
        (url-request-data (encode-coding-string (json-encode payload) 'utf-8)))
    (futon-url-retrieve
     url agent-chat-agreement-timeout
     (lambda (_status)
       ;; url.el reports a 4xx as :error but still sets the status, so read
       ;; the status and body whenever they are there.
       (let* ((code (or (and (boundp 'url-http-response-status)
                             url-http-response-status)
                        0))
              (body (progn (goto-char (point-min))
                           (when (re-search-forward "\n\n" nil t)
                             (let ((raw (buffer-substring-no-properties
                                         (point) (point-max))))
                               (agent-chat--parse-json-string
                                (if (multibyte-string-p raw) raw
                                  (decode-coding-string raw 'utf-8))))))))
         (unless (string-prefix-p " *temp" (buffer-name))
           (kill-buffer (current-buffer)))
         (funcall callback (list :status code :json body)))))))

(defun agent-chat--maybe-handle-undo (text)
  "Handle exact operator undo TEXT. Return non-nil only when consumed.
HTTP failures, timeouts and :nothing-to-undo deliberately return nil so TEXT
continues through the ordinary agent send path unchanged."
  (when-let* ((command (agent-chat--undo-command text))
              (agent-id (and (stringp agent-chat--agent-id)
                             (not (string-empty-p agent-chat--agent-id))
                             agent-chat--agent-id))
              (session-id (and (stringp agent-chat--session-id)
                               (not (string-empty-p agent-chat--session-id))
                               (not (equal agent-chat--session-id "pending"))
                               agent-chat--session-id))
              (request-fn (and (fboundp 'agent-chat-evidence-request-json)
                               #'agent-chat-evidence-request-json)))
    (let* ((url (format "%s/api/alpha/withdrawal/undo"
                        (string-remove-suffix "/" agent-chat-agency-base-url)))
           (payload `((caller . "joe")
                      (agent . ,agent-id)
                      (session . ,session-id)
                      (idempotency-key
                       . ,(format "emacs-undo:%s:%.0f"
                                  session-id (* 1000 (float-time))))))
           (payload (if (stringp command)
                        (append payload `((effect . ,command)))
                      payload))
           (response (condition-case nil
                         (funcall request-fn "POST" url agent-chat-undo-timeout payload)
                       (error nil)))
           (status (plist-get response :status))
           (body (plist-get response :json)))
      (cond
       ((eql status 200)
        (let ((pattern (plist-get (plist-get (plist-get body :card-as-of) :active)
                                  :pattern-id))
              (reversal (plist-get (plist-get body :record) :id)))
          (agent-chat--insert-undo-line
           (format "undo: %s restored (reversal %s)"
                   (or pattern "pattern card") (or reversal "unknown"))))
        t)
       ;; 409 also means an idempotency conflict; only an ambiguous answer
       ;; is handled here, anything else goes to the agent unchanged.
       ((and (eql status 409)
             (equal "ambiguous" (format "%s" (plist-get body :reason))))
        (agent-chat--insert-undo-line
         (format "undo: ambiguous; name one effect: %s"
                 (mapconcat #'identity (plist-get body :effects) ", ")))
        t)
       (t nil)))))

(defun agent-chat-send-input (call-async-fn agent-name &optional hooks)
  "Generic send: extract input, display it, call CALL-ASYNC-FN.
CALL-ASYNC-FN: (text callback) -> process.
AGENT-NAME: \"claude\" or \"codex\", used for display.
Optional HOOKS plist supports:
  :before-send   (fn text) called after user text is inserted.
  :on-response   (fn text) called after agent response is inserted.
  :on-launch-error (fn text) called when process launch fails.

Walkie-talkie commands (e.g. !par) are intercepted: the agent
generates the content (same as /par on CLI), and the result is
additionally posted to the evidence HTTP endpoint."
  (unless (and (markerp agent-chat--input-start)
               (marker-position agent-chat--input-start))
    ;; The send key can dispatch outside an initialized REPL buffer (e.g. a
    ;; binding reached while a minibuffer prompt is current) — without this
    ;; guard that is a raw marker-position crash (seen live 2026-07-04,
    ;; mid switch-to-buffer).
    (user-error "No agent-chat prompt here — switch to an initialized REPL buffer"))
  (agent-chat--repair-input-properties!)
  ;; Restored entries contain data only.  Reattach this buffer's current
  ;; transport before the oldest accepted turn can be drained.
  (agent-chat--hydrate-queued-transports call-async-fn agent-name hooks)
  (if (or (agent-chat--turn-busy-p)
          agent-chat--queued-operator-turns)
      ;; Unified queueing (Joe, 2026-10-19): operator input queues behind any
      ;; in-flight turn, not only a background/unsolicited one. The refusal
      ;; ("still responding") previously made claude-vs-codex behavior feel
      ;; arbitrary because Claude seats are usually busy on unsolicited turns
      ;; (which already queued) while Codex seats were busy on operator turns
      ;; (which were refused). Execution stays serialized: the drain only
      ;; starts the next queued turn after agent-chat--finish-pending-turn.
      (progn
        (agent-chat--queue-operator-turn call-async-fn agent-name hooks)
        ;; A process can die without reaching its response callback.  In that
        ;; state the buffer-local FIFO used to survive, but a later operator
        ;; send bypassed it and launched immediately.  Recover the oldest
        ;; accepted turn before the new one instead of starving the queue.
        (agent-chat--drain-queued-operator-turns))
    (let ((text (buffer-substring-no-properties
                 (marker-position agent-chat--input-start)
                 (point-max))))
      (when (not (string-empty-p (string-trim text)))
        (if (agent-chat--maybe-handle-undo text)
            (delete-region (marker-position agent-chat--input-start) (point-max))
          (delete-region (marker-position agent-chat--input-start) (point-max))
          (agent-chat--start-turn call-async-fn agent-name hooks text
                                  agent-chat-user-speaker 'operator))))))

(defun agent-chat--handle-par (call-async-fn agent-name hint chat-buffer hooks)
  "Handle !par walkie-talkie command.
Builds a PAR prompt from conversation context, sends it to the agent
via CALL-ASYNC-FN (agent generates the PAR, same as /par on CLI),
and additionally posts the result to the evidence HTTP endpoint.
HINT is the optional user-supplied text after !par.
CHAT-BUFFER is the chat buffer. HOOKS is the hooks plist."
  (let ((par-prompt (agent-chat--par-prompt hint))
        (on-response (plist-get hooks :on-response)))
    (setq agent-chat--pending-process
          (funcall call-async-fn
                   par-prompt
                   (lambda (response)
                     (when (buffer-live-p chat-buffer)
                       (with-current-buffer chat-buffer
                         (agent-chat-remove-thinking)
                         (agent-chat-insert-message agent-name response)
                         ;; Post to evidence endpoint
                         (agent-chat--post-par
                          response
                          (or agent-name "unknown")
                          (lambda (result)
                            (when (buffer-live-p chat-buffer)
                              (with-current-buffer chat-buffer
                                (agent-chat-insert-message
                                 "system"
                                 (format "[PAR logged to evidence landscape: %s]"
                                         (string-trim result)))))))
                         (when (functionp on-response)
                           (funcall on-response response))
                         (goto-char (point-max))
                         (agent-chat-scroll-to-bottom))))))))

;;; Init / Clear

(defun agent-chat-clear (init-fn)
  "Kill pending process, erase buffer, call INIT-FN."
  (let ((proc agent-chat--pending-process))
    (setq agent-chat--pending-process nil)
    (when (process-live-p proc)
      (kill-process proc)))
  (let ((inhibit-read-only t))
    (erase-buffer))
  (funcall init-fn))

(defun agent-chat-init-buffer (config)
  "Initialize a chat buffer with CONFIG plist.
CONFIG keys:
  :title       - buffer title string (e.g. \"futon3c chat\")
  :session-id  - current session ID string
  :modeline-fn - 0-arg function returning modeline string
  :prompt-face - face for the \"> \" prompt
  :face-alist  - alist of (name . face) for speakers
  :text-face   - face for agent body text (default agent-chat-text-face)
  :agent-name  - \"claude\" or \"codex\"
  :agent-id    - registry agent-id (e.g. \"claude-1\") for walkie-talkie
  :campaign-id - optional campaign id clocked into this session
  :mission-id  - optional mission id clocked into this session
  :excursion-id - optional excursion id clocked into this session
  :ticket-id   - optional ticket id clocked into this session
  :clock-change-fn - optional 0-arg function called after clock-in changes
  :thinking-text   - e.g. \"claude is thinking...\"
  :thinking-prop   - symbol for text property"
  (let ((title (plist-get config :title))
        (session-id (plist-get config :session-id))
        (modeline-fn (plist-get config :modeline-fn))
        (prompt-face (or (plist-get config :prompt-face) 'agent-chat-prompt-face))
        (face-alist (plist-get config :face-alist))
        (text-face (or (plist-get config :text-face) 'agent-chat-text-face))
        (agent-name (plist-get config :agent-name))
        (agent-id (plist-get config :agent-id))
        (campaign-id (plist-get config :campaign-id))
        (mission-id (plist-get config :mission-id))
        (excursion-id (plist-get config :excursion-id))
        (ticket-id (plist-get config :ticket-id))
        (clock-change-fn (plist-get config :clock-change-fn))
        (thinking-text (plist-get config :thinking-text))
        (thinking-prop (plist-get config :thinking-prop))
        (evidence-url (plist-get config :evidence-url))
        (evidence-timeout (plist-get config :evidence-timeout)))
    ;; Set buffer-local state
    (setq agent-chat--face-alist
          (append face-alist (list (cons "joe" 'agent-chat-joe-face))))
    (setq agent-chat--text-face text-face)
    (setq agent-chat--agent-name agent-name)
    (setq agent-chat--agent-id agent-id)
    (setq agent-chat--campaign-id (agent-chat-normalize-campaign-id campaign-id))
    (setq agent-chat--mission-id (agent-chat-normalize-mission-id mission-id))
    (setq agent-chat--excursion-id (agent-chat-normalize-excursion-id excursion-id))
    (setq agent-chat--ticket-id (agent-chat-normalize-ticket-id ticket-id))
    (setq agent-chat--clock-change-fn clock-change-fn)
    (setq agent-chat--thinking-text thinking-text)
    (setq agent-chat--thinking-property thinking-prop)
    (setq agent-chat--session-id (or session-id "pending"))
    (agent-chat--restore-queued-turns)
    (setq agent-chat--modeline-fn modeline-fn)
    (setq agent-chat--evidence-url evidence-url)
    (setq agent-chat--evidence-timeout (or evidence-timeout 1))
    (when (and (agent-chat-evidence-enabled-p evidence-url)
               (agent-chat-evidence--queue-files))
      (agent-chat-evidence-start-outbox!))
    (setq-local agent-chat-hide-markup agent-chat-hide-markup-default)
    ;; Insert header
    (insert (propertize (concat title " ") 'face 'bold)
            (propertize (agent-chat--session-header-text)
                        'face 'font-lock-comment-face) "\n")
    (when modeline-fn
      (setq agent-chat--modeline-start (point-marker))
      (insert (propertize (format "  %s\n" (funcall modeline-fn))
                          'face 'font-lock-comment-face))
      ;; Insertion type stays nil: the help line, separator and prompt are
      ;; inserted at this very position next, and a type-t marker rode along
      ;; to point-max, so the first modeline redraw deleted the whole
      ;; transcript (claude-5, 2026-09-24).
      (setq agent-chat--modeline-end (point-marker)))
    (insert (propertize "RET send | C-c C-c interrupt | C-c C-k clear | C-c C-n new session | C-c C-m clock in | C-c C-e excurse | C-c C-o 🍒 clock | C-c . ✘✓💡 marks | C-c , 2nd-string\n\n"
                        'face 'font-lock-comment-face))
    ;; Set markers
    (setq agent-chat--prompt-marker (point-marker))
    (setq agent-chat--separator-start (point-marker))
    (insert (propertize (make-string 72 ?─) 'face 'font-lock-comment-face) "\n")
    (agent-chat--insert-prompt prompt-face)
    (setq agent-chat--input-start (point-marker))
    (set-marker-insertion-type agent-chat--input-start nil)
    ;; Marker advances when messages are inserted
    (set-marker-insertion-type agent-chat--prompt-marker t)
    (add-hook 'post-command-hook #'agent-chat--repair-live-prompt! nil t)
    (agent-chat-enable-markdown-font-lock)
    (goto-char (point-max))
    (agent-chat-scroll-to-bottom)
    (agent-chat--refresh-session-turn-count)))

;;; Session helpers

(defun agent-chat-ensure-session-id (session-file current-id setter-fn)
  "Load session ID from SESSION-FILE if CURRENT-ID is nil.
Calls SETTER-FN with the loaded ID. Does NOT generate new UUIDs
\(that's the caller's responsibility)."
  (unless current-id
    (when (and session-file (file-exists-p session-file))
      (let ((sid (string-trim (with-temp-buffer
                                (insert-file-contents session-file)
                                (buffer-string)))))
        (unless (string-empty-p sid)
          (funcall setter-fn sid))))))

(defun agent-chat--session-header-text ()
  "Return the formatted session header text with turn counts."
  (format "(session: %s%s%s) %s"
          (or agent-chat--session-id "pending")
          (if (numberp agent-chat--session-turn-count)
              (format ", turns: %d" agent-chat--session-turn-count)
            "")
          (if agent-chat--evidence-delivery-status
              (format ", %s" agent-chat--evidence-delivery-status)
            "")
          (agent-chat-mission-segment)))

(defun agent-chat--update-session-header-line ()
  "Refresh the session header line (session id + turns)."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "(session:" (line-end-position 2) t)
        (let ((beg (match-beginning 0))
              (end (line-end-position)))
          (delete-region beg end)
          (insert (propertize (agent-chat--session-header-text)
                              'face 'font-lock-comment-face)))))))

(defun agent-chat-update-session-id (new-id)
  "Update the session ID displayed in the buffer header.
Replaces the `(session: ...)' text in the first line."
  (when (and new-id (not (equal new-id agent-chat--session-id)))
    (setq agent-chat--session-id new-id)
    (agent-chat--refresh-session-turn-count)))

;;; Evidence helpers

(defun agent-chat-evidence-enabled-p (evidence-url)
  "Return non-nil when EVIDENCE-URL is configured."
  (and (stringp evidence-url)
       (not (string-empty-p evidence-url))))

(defun agent-chat-evidence-base-url (evidence-url)
  "Return evidence API base URL without trailing /api/alpha/evidence."
  (let ((value (string-remove-suffix "/" (or evidence-url ""))))
    (replace-regexp-in-string "/api/alpha/evidence\\'" "" value)))

(defun agent-chat--parse-json-string (text)
  "Parse TEXT as JSON plist, or nil on error."
  (when (and (stringp text) (not (string-empty-p text)))
    (condition-case nil
        (json-parse-string text :object-type 'plist)
      (error nil))))

(defun agent-chat-evidence-request-json (method url timeout &optional payload)
  "Send METHOD to URL with JSON PAYLOAD and return plist with :status and :json."
  (let* ((url-request-method method)
         (url-request-extra-headers
          '(("Content-Type" . "application/json")
            ("Accept" . "application/json")))
         (url-request-data (when payload
                             (encode-coding-string
                              (json-encode (agent-chat--json-encodable payload))
                              'utf-8)))
         (request-error nil)
         (buffer (condition-case err
                     (futon-url-retrieve-synchronously url timeout)
                   (error
                    (setq request-error (error-message-string err))
                    nil))))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer
          (goto-char (point-min))
          (let ((status (or (and (boundp 'url-http-response-status)
                                 url-http-response-status)
                            0)))
            (re-search-forward "\n\n" nil 'move)
            (let* ((body (buffer-substring-no-properties (point) (point-max)))
                   (parsed (agent-chat--parse-json-string body)))
              (kill-buffer buffer)
              (list :status status :json parsed))))
      (list :status 0 :error (or request-error "no HTTP response")))))

(defun agent-chat-evidence--ensure-id (payload)
  "Return PAYLOAD with a stable evidence id and its id."
  (let ((id (or (alist-get 'evidence/id payload)
                (alist-get 'evidence-id payload)
                (alist-get 'id payload)
                (format "emacs-%s"
                        (substring
                         (secure-hash
                          'sha256
                          (format "%s/%s/%s/%s"
                                  (float-time) (random) (emacs-pid) (user-uid)))
                         0 32)))))
    ;; Futon3c's JSON compatibility route names this `evidence-id`; direct
    ;; futon1b accepts `id`/`evidence/id`. Carry both with the same value so a
    ;; replay retains identity across either configured endpoint.
    (let ((stable-payload payload))
      (unless (assq 'evidence-id stable-payload)
        (setq stable-payload (cons (cons 'evidence-id id) stable-payload)))
      (unless (or (assq 'id stable-payload)
                  (assq 'evidence/id stable-payload))
        (setq stable-payload (cons (cons 'id id) stable-payload)))
      (list stable-payload id))))

(defun agent-chat-evidence--outbox-path (evidence-id)
  "Return the queue filename for EVIDENCE-ID."
  (expand-file-name (concat (secure-hash 'sha256 evidence-id) ".json")
                    agent-chat-evidence-outbox-directory))

(defun agent-chat-evidence--write-record (path record)
  "Atomically write RECORD as private JSON at PATH."
  (make-directory (file-name-directory path) t)
  (set-file-modes (file-name-directory path) #o700)
  (let ((temporary (make-temp-file
                    (expand-file-name ".evidence-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert (json-encode record))
            (write-region (point-min) (point-max) temporary nil 'silent))
          (set-file-modes temporary #o600)
          (rename-file temporary path t))
      (when (file-exists-p temporary)
        (delete-file temporary)))))

(defun agent-chat-evidence--read-record (path)
  "Read one outbox record from PATH, or nil when corrupt.
Arrays MUST parse as vectors: with :array-type \\='list, a JSON array of
objects re-reads as a list of alists, and `json-encode' then treats the
outer list as an alist — each object's first pair becomes a cons-printed
key like \"(repo . futon2)\". Every turn-commits replay was mangled this
way from 2026-07-25 until found on 2026-07-26; the live first attempts
were unaffected (no disk round-trip), so no data was lost — only replays
failed. Vectors round-trip unambiguously."
  (condition-case err
      (with-temp-buffer
        (insert-file-contents path)
        (json-parse-buffer :object-type 'alist
                           :array-type 'array
                           :null-object nil
                           :false-object nil))
    (error
     (message "Evidence outbox record unreadable (%s): %s"
              path (error-message-string err))
     nil)))

(defun agent-chat-evidence--classify-response (response &optional record)
  "Classify RESPONSE as acked, retry, or failed.
RECORD, when given, is the outbox record whose `attempts' count bounds how
long a `reply-not-found' 409 keeps being retried."
  (let* ((status (or (plist-get response :status) 0))
         (json (plist-get response :json))
         (error-value (plist-get json :error))
         (error-text (and (stringp error-value) error-value))
         (error-code (and (listp error-value)
                          (plist-get error-value :error/code)))
         (duplicate? (and (= status 409)
                          (or (equal "duplicate-id" (plist-get json :err))
                              (and error-text
                                   (string-match-p "duplicate" error-text)))))
         (reply-not-found? (and (= status 409)
                                (or (equal "reply-not-found" (plist-get json :err))
                                    (equal "reply-not-found" error-code))))
         (attempts (or (alist-get 'attempts record) 0)))
    (cond
     ((or (and (<= 200 status) (< status 300)) duplicate?) 'acked)
     ((or (= status 0) (= status 408) (= status 429) (= status 503)
          (>= status 500))
      'retry)
     ((and reply-not-found?
           (< attempts agent-chat-evidence-outbox-reply-not-found-max-attempts))
      'retry)
     (t 'failed))))

(defun agent-chat-evidence--attempt-record (record &optional timeout)
  "Attempt RECORD once and return acked, retry, or failed."
  (let* ((evidence-url (alist-get 'evidence-url record))
         (timeout (or timeout agent-chat-evidence-outbox-attempt-timeout))
         (payload (alist-get 'payload record))
         (url (format "%s/api/alpha/evidence"
                      (agent-chat-evidence-base-url evidence-url)))
         (response (agent-chat-evidence-request-json "POST" url timeout payload)))
    (agent-chat-evidence--classify-response response record)))

(defun agent-chat-evidence--failed-path (path)
  "Return the durable failed-delivery destination for PATH."
  (let ((directory (expand-file-name "failed" agent-chat-evidence-outbox-directory)))
    (make-directory directory t)
    (set-file-modes directory #o700)
    (expand-file-name (file-name-nondirectory path) directory)))

(defun agent-chat-evidence--queue-files ()
  "Return pending outbox record paths."
  (when (file-directory-p agent-chat-evidence-outbox-directory)
    (directory-files agent-chat-evidence-outbox-directory t "\\.json\\'" t)))

(defun agent-chat-evidence--failed-files ()
  "Return terminally failed outbox record paths."
  (let ((directory (expand-file-name "failed" agent-chat-evidence-outbox-directory)))
    (when (file-directory-p directory)
      (directory-files directory t "\\.json\\'" t))))

(defun agent-chat-evidence--repair-broken-reply-chains! ()
  "Splice queued replies around terminally failed outbox records.
Each failed evidence id maps to its own parent.  A queued descendant naming
that failed id is rewritten to the nearest ancestor not present in `failed/',
or becomes a root when none exists.  Its retry budget is reset because earlier
attempts addressed an edge the server can never satisfy."
  (let ((failed-parents (make-hash-table :test #'equal))
        (missing (make-symbol "missing-failed-parent")))
    (dolist (path (agent-chat-evidence--failed-files))
      (when-let* ((record (agent-chat-evidence--read-record path))
                  (payload (alist-get 'payload record))
                  (id (or (alist-get 'id payload)
                          (alist-get 'evidence-id payload)
                          (alist-get 'evidence/id payload))))
        (puthash id (alist-get 'in-reply-to payload) failed-parents)))
    (dolist (path (agent-chat-evidence--queue-files))
      (when-let* ((record (agent-chat-evidence--read-record path))
                  (payload (alist-get 'payload record))
                  (parent (alist-get 'in-reply-to payload)))
        (let ((resolved parent)
              (seen (make-hash-table :test #'equal)))
          (while (and resolved
                      (not (eq (gethash resolved failed-parents missing)
                               missing))
                      (not (gethash resolved seen)))
            (puthash resolved t seen)
            (setq resolved (gethash resolved failed-parents)))
          ;; Corrupt failed-record ancestry must not leave a queued record
          ;; pointing into the same failed cycle.
          (when (and resolved (gethash resolved seen))
            (setq resolved nil))
          (when (not (equal parent resolved))
            (setq payload (assq-delete-all 'in-reply-to payload))
            (when resolved
              (setq payload (cons (cons 'in-reply-to resolved) payload)))
            (setf (alist-get 'payload record) payload)
            (setf (alist-get 'attempts record) 0)
            (setf (alist-get 'next-at record) 0)
            (agent-chat-evidence--write-record path record)))))))

(defcustom agent-chat-evidence-failed-retention-seconds 86400
  "Delete a terminally failed outbox record once it is this many seconds old.
A failed record is one the server refused permanently; it will never be
delivered, so keeping it only keeps a stale \"evidence: N failed\" in every
chat header.  On 2026-09-27 that header reported 31 failures, the oldest from
2026-08-29 (Joe: \"I don't need to see reports on a month-old failure when
starting a new REPL\").  A day leaves time to inspect a fresh failure."
  :type 'integer
  :group 'agent-chat)

(defun agent-chat-evidence--prune-failed! ()
  "Delete failed outbox records older than the retention window."
  (let ((cutoff (- (float-time) agent-chat-evidence-failed-retention-seconds)))
    (dolist (path (agent-chat-evidence--failed-files))
      (when (< (float-time (file-attribute-modification-time
                            (file-attributes path)))
               cutoff)
        (ignore-errors (delete-file path))))))

(defun agent-chat-evidence--drain-lease-path ()
  "Return the cross-Emacs singleton drain lease directory."
  (expand-file-name ".drain-lease" agent-chat-evidence-outbox-directory))

(defun agent-chat-evidence--acquire-drain-lease ()
  "Acquire the cross-Emacs outbox drain lease, reclaiming it only when stale."
  (make-directory agent-chat-evidence-outbox-directory t)
  (let ((lease (agent-chat-evidence--drain-lease-path)))
    (when (file-directory-p lease)
      (let* ((attrs (file-attributes lease))
             (age (and attrs
                       (- (float-time)
                          (float-time (file-attribute-modification-time attrs))))))
        (when (and age (> age agent-chat-evidence-outbox-lease-seconds))
          (delete-directory lease t))))
    (condition-case nil
        (progn
          (make-directory lease nil)
          (set-file-modes lease #o700)
          t)
      (file-already-exists nil))))

(defun agent-chat-evidence--release-drain-lease ()
  "Release this process's cross-Emacs drain lease."
  (let ((lease (agent-chat-evidence--drain-lease-path)))
    (when (file-directory-p lease)
      (delete-directory lease t))))

(defun agent-chat-evidence--read-json-file (path)
  "Read PATH as a JSON plist, returning nil for an absent/invalid body."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents path)
        (agent-chat--parse-json-string (buffer-string)))
    (error nil)))

(defun agent-chat-evidence--curl-status (output)
  "Extract curl's three-digit HTTP status from OUTPUT.
Emacs may append a process-finished notice to the process buffer before the
sentinel runs, so the status is not necessarily the final text."
  (if (and output
           (string-match "\\b\\([0-9][0-9][0-9]\\)\\b" output))
      (string-to-number (match-string 1 output))
    0))

(defun agent-chat-evidence--schedule-retry (path record)
  "Persist a cross-Emacs retry deadline with bounded exponential backoff."
  (let* ((attempts (1+ (or (alist-get 'attempts record) 0)))
         (delay (min 300 (* agent-chat-evidence-outbox-retry-seconds
                            (expt 2 (min attempts 4))))))
    (setf (alist-get 'attempts record) attempts)
    (setf (alist-get 'next-at record) (+ (float-time) delay))
    (agent-chat-evidence--write-record path record)))

(defun agent-chat-evidence--eligible-record ()
  "Return the first (PATH RECORD) whose persisted retry deadline has passed."
  (seq-some
   (lambda (path)
     (when-let* ((record (agent-chat-evidence--read-record path))
                 (next-at (or (alist-get 'next-at record) 0)))
       (when (<= next-at (float-time))
         (list path record))))
   (agent-chat-evidence--queue-files)))

(defun agent-chat-evidence--finish-replay
    (path record response-file process-buffer response)
  "Apply RESPONSE to PATH, clean replay resources, and expose queue state."
  (pcase (agent-chat-evidence--classify-response response record)
    ('acked (when (file-exists-p path) (delete-file path))
            (agent-chat--resume-acceptance
             (cadr (agent-chat-evidence--ensure-id (alist-get 'payload record)))
             'acked))
    ('retry
     (when (file-exists-p path)
       (agent-chat-evidence--schedule-retry path record)))
    ('failed
     (when (file-exists-p path)
       (rename-file path (agent-chat-evidence--failed-path path) t)
       (agent-chat--resume-acceptance
        (cadr (agent-chat-evidence--ensure-id (alist-get 'payload record)))
        'failed)
       (message "Evidence delivery rejected permanently; retained in %s"
                (agent-chat-evidence--failed-path path)))))
  (when (file-exists-p response-file) (delete-file response-file))
  (when (buffer-live-p process-buffer) (kill-buffer process-buffer))
  (setq agent-chat--evidence-outbox-process nil)
  (agent-chat-evidence--release-drain-lease)
  (agent-chat-evidence--refresh-delivery-status)
  ;; Turns now arrive through the queue; deliver the next one at once rather
  ;; than one record per retry period.
  (when (agent-chat-evidence--eligible-record)
    (run-at-time 0 nil #'agent-chat-evidence-drain-outbox!)))

(defun agent-chat-evidence--start-replay! (path record)
  "Asynchronously replay RECORD from PATH without blocking the Emacs UI."
  (let* ((payload (alist-get 'payload record))
         (evidence-url (alist-get 'evidence-url record))
         (url (format "%s/api/alpha/evidence"
                      (agent-chat-evidence-base-url evidence-url)))
         (response-file (make-temp-file "agent-chat-evidence-response-"))
         (process-buffer (generate-new-buffer " *agent-chat-evidence-replay*"))
         (command (list "curl" "--silent" "--show-error"
                        "--connect-timeout" "3"
                        "--max-time" (number-to-string
                                      agent-chat-evidence-outbox-attempt-timeout)
                        "--output" response-file
                        "--write-out" "%{http_code}"
                        "--request" "POST"
                        "--header" "Content-Type: application/json"
                        "--header" "Accept: application/json"
                        "--data-binary" "@-" url)))
    (condition-case err
        (let ((process
               (make-process
                :name "agent-chat-evidence-replay"
                :buffer process-buffer
                :command command
                :connection-type 'pipe
                :noquery t
                :sentinel
                (lambda (proc _event)
                  (when (memq (process-status proc) '(exit signal))
                    (let* ((output (when (buffer-live-p process-buffer)
                                     (with-current-buffer process-buffer
                                       (string-trim (buffer-string)))))
                           (status (agent-chat-evidence--curl-status output))
                           (response `(:status ,status
                                      :json ,(agent-chat-evidence--read-json-file
                                               response-file))))
                      (agent-chat-evidence--finish-replay
                       path record response-file process-buffer response)))))))
          (setq agent-chat--evidence-outbox-process process)
          (process-send-string
           process
           (json-encode (agent-chat--json-encodable payload)))
          (process-send-eof process))
      (error
       (when (file-exists-p response-file) (delete-file response-file))
       (when (buffer-live-p process-buffer) (kill-buffer process-buffer))
       (setq agent-chat--evidence-outbox-process nil)
       (agent-chat-evidence--release-drain-lease)
       (message "Evidence replay could not start: %s" (error-message-string err))))))

(defun agent-chat-evidence--refresh-delivery-status ()
  "Expose global outbox state in every live chat buffer header."
  (agent-chat-evidence--prune-failed!)
  (let ((pending (length (agent-chat-evidence--queue-files)))
        (failed (length (agent-chat-evidence--failed-files))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (local-variable-p 'agent-chat--evidence-url buffer)
          (setq agent-chat--evidence-delivery-status
                (cond
                 ((> failed 0) (format "evidence: %d failed" failed))
                 ((> pending 0) (format "evidence: %d pending" pending))
                 (t nil)))
          (when (and (> (buffer-size) 0)
                     (fboundp 'agent-chat--update-session-header-line))
            (agent-chat--update-session-header-line)))))))

(defun agent-chat-evidence-drain-outbox! ()
  "Start one asynchronous, cross-Emacs-singleton evidence replay."
  (interactive)
  (when (and (not (process-live-p agent-chat--evidence-outbox-process))
             (agent-chat-evidence--acquire-drain-lease))
    (agent-chat-evidence--repair-broken-reply-chains!)
    (if-let* ((candidate (agent-chat-evidence--eligible-record)))
        (agent-chat-evidence--start-replay! (car candidate) (cadr candidate))
      (agent-chat-evidence--release-drain-lease)))
  (agent-chat-evidence--refresh-delivery-status))

(defun agent-chat-evidence-start-outbox! ()
  "Start the singleton evidence outbox replay timer."
  (unless (timerp agent-chat--evidence-outbox-timer)
    (setq agent-chat--evidence-outbox-timer
          (run-at-time 0 agent-chat-evidence-outbox-retry-seconds
                       #'agent-chat-evidence-drain-outbox!))))

(defcustom agent-chat-evidence-post-synchronously nil
  "When non-nil, POST evidence inside the caller and wait up to its timeout.
The default queues the record and lets the asynchronous outbox deliver it.
Every finished agent turn posts evidence; waiting for the reply froze Joe's
Emacs for the full 1 s timeout whenever futon1b was slow, which showed as
\"uninstrumented\" 1000 ms stalls in loop-lag and made Teletype unusable
(2027-01-01)."
  :type 'boolean
  :group 'agent-chat)

(defun agent-chat-evidence-post-entry-id (evidence-url timeout payload)
  "Durably queue PAYLOAD, POST it, and return its stable id.
Unless `agent-chat-evidence-post-synchronously', the POST is left to the
asynchronous outbox and the id is returned at once.
Transport and retryable server failures retain the record for replay. A 409
acknowledges an earlier successful attempt. Permanent 4xx failures are retained
under outbox/failed and return nil."
  (when (agent-chat-evidence-enabled-p evidence-url)
    (pcase-let* ((`(,stable-payload ,evidence-id)
                  (agent-chat-evidence--ensure-id payload))
                 (path (agent-chat-evidence--outbox-path evidence-id))
                 (record `((evidence-url . ,evidence-url)
                           (payload . ,stable-payload)
                           (attempts . 0)
                           (next-at . 0)
                           (queued-at . ,(format-time-string
                                          "%Y-%m-%dT%H:%M:%S%z")))))
      (agent-chat-evidence--write-record path record)
      (setq agent-chat--last-evidence-delivery-outcome
            (if agent-chat-evidence-post-synchronously
                (agent-chat-evidence--attempt-record record timeout)
              'queued))
      (pcase agent-chat--last-evidence-delivery-outcome
        ('acked
         (delete-file path)
         (agent-chat-evidence--refresh-delivery-status)
         evidence-id)
        ('queued
         (agent-chat-evidence-start-outbox!)
         (run-at-time 0 nil #'agent-chat-evidence-drain-outbox!)
         (agent-chat-evidence--refresh-delivery-status)
         evidence-id)
        ('retry
         (agent-chat-evidence-start-outbox!)
         (agent-chat-evidence--refresh-delivery-status)
         (message "Evidence %s queued for durable retry" evidence-id)
         evidence-id)
        ('failed
         (rename-file path (agent-chat-evidence--failed-path path) t)
         (agent-chat-evidence--refresh-delivery-status)
         (message "Evidence %s rejected; retained for inspection" evidence-id)
         nil)))))

(defun agent-chat--mission-body-fields ()
  "Return campaign/mission/excursion/ticket evidence fields for the current buffer."
  (let ((campaign (agent-chat-normalize-campaign-id agent-chat--campaign-id))
        (mission (agent-chat-normalize-mission-id agent-chat--mission-id))
        (excursion (agent-chat-normalize-excursion-id agent-chat--excursion-id))
        (ticket (agent-chat-normalize-ticket-id agent-chat--ticket-id)))
    (append
     (when campaign
       `((campaign-id . ,campaign)
         (clocked-campaign . ,campaign)))
     (when mission
       `((mission-id . ,mission)
         (clocked-mission . ,mission)))
     (when excursion
       `((excursion-id . ,excursion)
         (clocked-excursion . ,excursion)))
     (when ticket
       `((ticket-id . ,ticket)
         (clocked-ticket . ,ticket)))
     (when (or campaign mission excursion ticket)
       `((clocked-target . ,(agent-chat-mission-label))))
     (when agent-chat--last-auto-clock-witness
       `((auto-clock-witness . ,agent-chat--last-auto-clock-witness))))))

(defun agent-chat-evidence-fetch-latest-id (evidence-url timeout sid)
  "Fetch most recent evidence id for session SID."
  (when (and (agent-chat-evidence-enabled-p evidence-url)
             (stringp sid)
             (not (string-empty-p sid)))
    (let* ((url (agent-chat--latest-id-url evidence-url sid))
           (response (agent-chat-evidence-request-json "GET" url timeout nil))
           (status (plist-get response :status)))
      (and (integerp status)
           (<= 200 status)
           (< status 300)
           (agent-chat--first-entry-id (plist-get response :json))))))

(defun agent-chat--first-entry-id (json)
  "The :evidence/id of the first of JSON's :entries, or nil.
`agent-chat--parse-json-string' returns JSON arrays as vectors.  From
2026-03-10 to 2026-09-28 this was read with `listp'/`car', so the latest-id
fetch always came back nil: turns never anchored to the session's newest entry,
and every turn paid for the request anyway."
  (let* ((entries (plist-get json :entries))
         (entry (and (sequencep entries) (> (length entries) 0) (elt entries 0))))
    (and (listp entry) (plist-get entry :evidence/id))))

(defun agent-chat--latest-id-url (evidence-url sid)
  "The URL that asks for the newest evidence entry of session SID."
  (format "%s/api/alpha/evidence?session-id=%s&limit=1"
          (agent-chat-evidence-base-url evidence-url)
          (url-hexify-string sid)))

(defun agent-chat-refresh-evidence-anchor-async! (evidence-url timeout sid session-var last-id-var)
  "Point LAST-ID-VAR at the newest evidence of SID without blocking Emacs.

The answer is applied in the buffer that asked, and only if SESSION-VAR still
names SID and nothing has moved LAST-ID-VAR since the request left: a turn
posted in the meantime is newer than whatever the server reports."
  (when (and (agent-chat-evidence-enabled-p evidence-url)
             (stringp sid)
             (not (string-empty-p sid)))
    (let ((origin (current-buffer))
          (asked-with (symbol-value last-id-var))
          (url-request-method "GET")
          (url-request-extra-headers '(("Accept" . "application/json"))))
      (futon-url-retrieve
       (agent-chat--latest-id-url evidence-url sid)
       timeout
       (lambda (status)
         (let* ((ok (and (not (plist-get status :error))
                         (boundp 'url-http-response-status)
                         (integerp url-http-response-status)
                         (<= 200 url-http-response-status 299)))
                (id (when ok
                      (goto-char (point-min))
                      (when (re-search-forward "\n\n" nil t)
                        (agent-chat--first-entry-id
                         (agent-chat--parse-json-string
                          (buffer-substring-no-properties (point) (point-max))))))))
           (unless (string-prefix-p " *temp" (buffer-name))
             (kill-buffer (current-buffer)))
           (when (and (stringp id) (buffer-live-p origin))
             (with-current-buffer origin
               (when (and (equal sid (symbol-value session-var))
                          (equal asked-with (symbol-value last-id-var)))
                 (set last-id-var id))))))))))

(defun agent-chat-sync-evidence-anchor! (evidence-url timeout sid session-var last-id-var &optional force)
  "Refresh evidence anchor state for SID into SESSION-VAR and LAST-ID-VAR."
  (when (and (stringp sid)
             (not (string-empty-p sid))
             (or force
                 (not (equal sid (symbol-value session-var)))
                 (null (symbol-value last-id-var))))
    (set session-var sid)
    (set last-id-var (agent-chat-evidence-fetch-latest-id evidence-url timeout sid))))

(defun agent-chat-emit-session-start-evidence!
    (evidence-url timeout sid session-var last-id-var last-emitted-var source tags)
  "Emit a lightweight session-start evidence entry for SID."
  (when (and (stringp sid) (not (string-empty-p sid)))
    (unless (equal sid (symbol-value session-var))
      (set session-var sid)
      (set last-id-var nil))
    ;; Only a session this buffer has no evidence anchor for needs the answer
    ;; now, to decide whether to post session-start.  Every later turn just
    ;; re-points the anchor at the session's newest entry, which may have
    ;; been written elsewhere; that happens in the background, because this
    ;; runs at the end of every turn and park resume and used to block Emacs
    ;; for the whole request (13 s under futon1b load, 2026-09-27).
    (if (or (equal sid (symbol-value last-emitted-var))
            (and (stringp (symbol-value last-id-var))
                 (not (string-empty-p (symbol-value last-id-var)))))
        (agent-chat-refresh-evidence-anchor-async!
         evidence-url timeout sid session-var last-id-var)
      (agent-chat-sync-evidence-anchor! evidence-url timeout sid session-var last-id-var t))
    (when (and (not (equal sid (symbol-value last-emitted-var)))
               (not (and (stringp (symbol-value last-id-var))
                         (not (string-empty-p (symbol-value last-id-var)))))
               (agent-chat-evidence-enabled-p evidence-url))
      (let* ((session-source '(:kind "harness" :actor "session-start"))
             (author (if (fboundp 'agent-turn-origin-author)
                         (agent-turn-origin-author session-source)
                       "unknown"))
             (payload `((subject . ((ref/type . "session")
                                   (ref/id . ,sid)))
                       (type . "coordination")
                       (claim-type . "goal")
                       (author . ,author)
                       (origin . ,(agent-turn-origin-stamp
                                   author
                                   "agent-chat/session-start"
                                   session-source))
                       (session-id . ,sid)
                       (body . ,(append `((event . "session-start")
                                          (source . ,source)
                                          (mode . "emacs"))
                                        (agent-chat--mission-body-fields)))
                       (tags . ,(apply #'vector tags)))))
        (when-let* ((new-id (agent-chat-evidence-post-entry-id evidence-url timeout payload)))
          (set last-id-var new-id)
          (set last-emitted-var sid))))
    (unless (and (stringp (symbol-value last-id-var))
                 (not (string-empty-p (symbol-value last-id-var))))
      (agent-chat-sync-evidence-anchor! evidence-url timeout sid session-var last-id-var t))))

(defun agent-chat--maybe-run-affect-live (evidence-url)
  "Best-effort non-blocking refresh of live affect material."
  (when (and agent-chat-affect-live-enabled
             (listp agent-chat-affect-live-command)
             (stringp evidence-url)
             (agent-chat-evidence-enabled-p evidence-url)
             (not (process-live-p agent-chat--affect-live-process)))
    (let* ((default-directory agent-chat-affect-live-directory)
           (command (append agent-chat-affect-live-command
                            (list "--evidence-url" evidence-url))))
      (setq agent-chat--affect-live-process
            (make-process
             :name "agent-chat-affect-live"
             :buffer nil
             :command command
             :noquery t
             :sentinel
             (lambda (proc event)
               (unless (process-live-p proc)
                 (setq agent-chat--affect-live-process nil))
               (unless (string-match-p "\\`finished" event)
                 (message "agent-chat affect live runner: %s"
                          (string-trim event)))))))))

(defcustom agent-chat-surface-markers '(("\N{SPEAKING HEAD IN SILHOUETTE}" . dictated))
  "Alist of (MARKER . SURFACE) prefixes that say how a turn was produced.
voxterm prepends the speaking-head marker to the first chunk of a dictated
turn so the surface is visible in the buffer. It is a property of the turn,
not a word in it, so it is stripped before the text is recorded and the
surface travels as metadata instead."
  :type '(alist :key-type string :value-type symbol)
  :group 'agent-chat)

(defun agent-chat-split-surface-marker (text)
  "Return (SURFACE . STRIPPED) for TEXT, with SURFACE nil when unmarked.
Only a leading marker counts: the same character typed mid-sentence is a
character the operator meant to write."
  (let ((hit (seq-find (lambda (cell) (string-prefix-p (car cell) text))
                       agent-chat-surface-markers)))
    (if hit
        (cons (cdr hit) (string-trim-left (substring text (length (car hit)))))
      (cons nil text))))

(defun agent-chat-emit-turn-evidence!
    (evidence-url timeout log-turns sid role text assistant-author transport tags
                  session-var last-id-var &optional body-fields evidence-id)
  "Emit turn evidence for ROLE and TEXT using the shared evidence helpers."
  (when (and log-turns
             (stringp text)
             (not (string-empty-p (string-trim text)))
             (stringp sid)
             (not (string-empty-p sid))
             (agent-chat-evidence-enabled-p evidence-url))
    (agent-chat-sync-evidence-anchor! evidence-url timeout sid session-var last-id-var)
    ;; A user turn carries the buffer clock to the Agency, so a pending manual
    ;; clock-in is now known there and turn-end sync may resume.
    (let ((manual (and (string= role "user") agent-chat--clock-manual-pending)))
      (when (string= role "user")
        (setq agent-chat--clock-manual-pending nil))
      ;; The Agency lets this turn's buffer clock override the session clock
      ;; only when it is a manual clock-in; otherwise it only fills an empty one.
      (when manual
        (setq body-fields (append body-fields '((clock-manual . t))))))
    (let* ((split (agent-chat-split-surface-marker (string-trim text)))
           (surface (car split))
           (trimmed (cdr split))
           (is-user (string= role "user"))
           (turn-source (if is-user
                            (or agent-turn-origin-evidence-user agent-turn-origin-current)
                          agent-turn-origin-current))
           (is-error (string-prefix-p "[Error" trimmed))
           (claim-type (cond
                        (is-user "question")
                        (is-error "correction")
                        (t "observation")))
           (author (if is-user
                       (if (fboundp 'agent-turn-origin-author)
                           (agent-turn-origin-author
                            turn-source
                            (or (getenv "USER") user-login-name "joe"))
                         "unknown")
                     assistant-author))
           (role-tag (if is-user "user" "assistant"))
           (payload `((subject . ((ref/type . "session")
                                  (ref/id . ,sid)))
                      ,@(when evidence-id `((id . ,evidence-id)))
                      (type . "coordination")
                      (claim-type . ,claim-type)
                      (author . ,author)
                      (origin . ,(agent-turn-origin-stamp
                                  author "agent-chat/turn"
                                  (if is-user
                                      turn-source
                                    (list :kind "agent" :actor assistant-author))))
                      ,@(when (fboundp 'agent-turn-harness-stamp)
                          `((harness . ,(agent-turn-harness-stamp turn-source sid))))
                      (session-id . ,sid)
                      (body . ,(append `((event . "chat-turn")
                                         (transport . ,transport)
                                         (role . ,role)
                                         (turn-id . ,agent-chat--current-turn-id)
                                         (text . ,trimmed))
                                       body-fields
                                       (agent-chat--mission-body-fields)))
                      ;; The surface rides in the tags, not in the body: it is
                      ;; metadata about the turn, and the text stays the text.
                      (tags . ,(apply #'vector
                                      (append tags (list role-tag)
                                              (when surface
                                                (list (symbol-name surface)))))))))
      (when is-user
        (setq agent-turn-origin-evidence-user nil))
      (when (and (stringp (symbol-value last-id-var))
                 (not (string-empty-p (symbol-value last-id-var))))
        (setq payload (append payload
                              `((in-reply-to . ,(symbol-value last-id-var))))))
      (when-let* ((new-id (agent-chat-evidence-post-entry-id evidence-url timeout payload)))
        (set session-var sid)
        (set last-id-var new-id)
        (when is-user
          (setq agent-chat--last-evidence-id-pending new-id))
        (when (eq agent-chat--last-evidence-delivery-outcome 'acked)
          (setq agent-chat--last-evidence-id new-id
                agent-chat--evidence-session-id sid)
          (agent-chat--maybe-run-affect-live evidence-url))
        new-id))))

(defun agent-chat-emit-turn-commits-evidence!
    (evidence-url timeout sid assistant-author transport session-var last-id-var)
  "Emit a turn-commits evidence event for commits made in the current turn."
  (when (and (stringp sid)
             (not (string-empty-p sid))
             (agent-chat-evidence-enabled-p evidence-url))
    (let ((commits (agent-chat-finish-turn-commits)))
      (when commits
        (agent-chat-sync-evidence-anchor! evidence-url timeout sid session-var last-id-var)
        (let* ((body (append `((event . "turn-commits")
                               (transport . ,transport)
                               (turn-id . ,agent-chat--current-turn-id)
                               (commit-count . ,(length commits))
                               (commits . ,(apply #'vector commits)))
                             (agent-chat--mission-body-fields)))
               (tags (append (list transport "turn-commits" "git")
                             (when (or agent-chat--campaign-id
                                       agent-chat--mission-id
                                       agent-chat--excursion-id)
                               (list "target-clocked"))))
               (payload `((subject . ((ref/type . "session")
                                      (ref/id . ,sid)))
                          (type . "coordination")
                          (claim-type . "observation")
                          (author . ,assistant-author)
                          (origin . ,(agent-turn-origin-stamp assistant-author "agent-chat/turn-commits"
                                      (list :kind "agent" :actor assistant-author)))
                          ,@(when (fboundp 'agent-turn-harness-stamp)
                              `((harness . ,(agent-turn-harness-stamp
                                             agent-turn-origin-current sid))))
                          (session-id . ,sid)
                          (body . ,body)
                          (tags . ,(apply #'vector tags)))))
          (when (and (stringp (symbol-value last-id-var))
                     (not (string-empty-p (symbol-value last-id-var))))
            (setq payload (append payload
                                  `((in-reply-to . ,(symbol-value last-id-var))))))
          (when-let* ((new-id (agent-chat-evidence-post-entry-id evidence-url timeout payload)))
            (set session-var sid)
            new-id))))))

(defconst agent-chat--session-turn-limit 1000
  "Maximum number of evidence entries to fetch when counting session turns.")

(defun agent-chat--fetch-session-turn-count (sid)
  "Return number of chat-turn evidence entries for SID, or nil on failure."
  (when (and (agent-chat-evidence-enabled-p agent-chat--evidence-url)
             (stringp sid)
             (not (string-empty-p sid)))
    (let* ((base (agent-chat-evidence-base-url agent-chat--evidence-url))
           (query (format "session-id=%s&limit=%d"
                          (url-hexify-string sid)
                          agent-chat--session-turn-limit))
           (url (format "%s/api/alpha/evidence?%s" base query))
           (response (agent-chat-evidence-request-json
                      "GET" url agent-chat--evidence-timeout))
           (status (plist-get response :status))
           (entries (and (integerp status)
                         (<= 200 status) (< status 300)
                         (plist-get (plist-get response :json) :entries))))
      (when entries
        (cl-loop for entry in entries
                 for body = (plist-get entry :evidence/body)
                 when (and (plist-get body :event)
                           (string= "chat-turn" (plist-get body :event)))
                 count 1)))))

(defun agent-chat--refresh-session-turn-count ()
  "Refresh cached session turn count by querying the evidence API."
  (if (and (stringp agent-chat--session-id)
           (not (string-empty-p agent-chat--session-id))
           (not (string= agent-chat--session-id "pending"))
           (not (string-match-p "(awaiting session)" agent-chat--session-id)))
      (let ((count (agent-chat--fetch-session-turn-count agent-chat--session-id)))
        (setq agent-chat--session-turn-count count)
        (agent-chat--update-session-header-line))
    (setq agent-chat--session-turn-count 0)
    (agent-chat--update-session-header-line)))

(defun agent-chat-note-turn-recorded ()
  "Increment the cached session turn count after emitting evidence."
  (when (stringp agent-chat--session-id)
    (if (numberp agent-chat--session-turn-count)
        (cl-incf agent-chat--session-turn-count)
      (setq agent-chat--session-turn-count 1))
    (agent-chat--update-session-header-line)))

(defun agent-chat-stage-pending-user-turn (text)
  "Remember TEXT as the current user turn until a session ID is known."
  (when (and (stringp text)
             (not (string-empty-p (string-trim text))))
    (setq agent-chat--pending-user-turn-text (string-trim text)
          agent-turn-origin-pending-user
          (copy-tree (or agent-turn-origin-current '(:kind "unknown" :actor "unknown"))))))

(defun agent-chat-consume-pending-user-turn ()
  "Return and clear any staged sessionless user turn text."
  (when agent-chat--pending-user-turn-text
    (setq agent-turn-origin-evidence-user agent-turn-origin-pending-user
          agent-turn-origin-pending-user nil))
  (prog1 agent-chat--pending-user-turn-text
    (setq agent-chat--pending-user-turn-text nil)))

;;; Transport availability checks (shared)

(defun agent-chat-port-open-p (host port)
  "Return non-nil when HOST:PORT accepts a TCP connection."
  (condition-case nil
      (let ((proc (open-network-stream "futon3c-port-check" nil host port)))
        (delete-process proc)
        t)
    (error nil)))

(defun agent-chat--url-host-port (url default-port)
  "Extract host/port from URL, falling back to DEFAULT-PORT when missing."
  (let ((clean (and (stringp url) (string-trim url))))
    (if (and clean
             (string-match
              "\\`[a-zA-Z]+://\\([^/:?#]+\\)\\(?::\\([0-9]+\\)\\)?\\(?:[/?#].*\\)?\\'"
              clean))
        (cons (match-string 1 clean)
              (if-let* ((port (match-string 2 clean)))
                (string-to-number port)
                default-port))
      (cons "127.0.0.1" default-port))))

(defun agent-chat-irc-available-p ()
  "Check if IRC relay is reachable on configured host/port."
  (and (integerp agent-chat-irc-port)
       (> agent-chat-irc-port 0)
       (agent-chat-port-open-p agent-chat-irc-host agent-chat-irc-port)))

(defun agent-chat-agency-available-p ()
  "Check if futon3c agency HTTP server is reachable."
  (pcase-let ((`(,host . ,port)
               (agent-chat--url-host-port agent-chat-agency-base-url 7070)))
    (agent-chat-port-open-p host port)))

;;; Popup display (posframe on GUI, transient window on terminal)

(defcustom agent-chat-popup-timeout 0
  "Seconds before popup auto-hides. 0 means manual dismiss only."
  :type 'number
  :group 'agent-chat)

(defcustom agent-chat-popup-max-width 80
  "Maximum character width for popup frames."
  :type 'integer
  :group 'agent-chat)

(defcustom agent-chat-popup-max-height 20
  "Maximum line height for popup frames."
  :type 'integer
  :group 'agent-chat)

(defvar agent-chat--popup-buffer " *agent-chat-popup*"
  "Buffer name used for transient popup display.")

(defvar agent-chat--popup-window nil
  "Window used for terminal-mode popup fallback.")

(defvar agent-chat--posframe-available
  (require 'posframe nil t)
  "Cached availability of the posframe feature.
The cursor-sensor → tool-overlay-popup path can invoke popup-show /
popup-hide hundreds of times per second; calling `require' each time
costs a load-path scan whose answer never changes between invocations.")

(defun agent-chat-popup-show (text &optional title)
  "Show TEXT in a floating popup near point.
Uses posframe in GUI Emacs, a transient bottom window in terminal.
Optional TITLE appears as a header line."
  (let ((buf (get-buffer-create agent-chat--popup-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (setq-local mode-line-format nil)
        (when title
          (setq-local header-line-format
                      (propertize (format " %s" title) 'face 'bold)))
        ;; Only initialize mode on first creation; re-running special-mode
        ;; fires global-mode-enable hooks (corfu, font-lock, ...) every show.
        (unless (derived-mode-p 'special-mode)
          (special-mode))))
    (if (display-graphic-p)
        ;; GUI: posframe child frame
        (when agent-chat--posframe-available
          (posframe-show buf
                         :position (point)
                         :max-width agent-chat-popup-max-width
                         :max-height agent-chat-popup-max-height
                         :border-width 1
                         :border-color "#555555"
                         :internal-border-width 8
                         :timeout (if (zerop agent-chat-popup-timeout)
                                      0
                                    agent-chat-popup-timeout)))
      ;; Terminal: transient bottom window
      (let ((win (or (and (window-live-p agent-chat--popup-window)
                          agent-chat--popup-window)
                     (display-buffer-in-side-window
                      buf
                      '((side . bottom)
                        (window-height . fit-window-to-buffer)
                        (window-parameters . ((no-other-window . t)
                                              (no-delete-other-windows . t))))))))
        (when (window-live-p win)
          (setq agent-chat--popup-window win)
          (fit-window-to-buffer win agent-chat-popup-max-height 3))))))

(defun agent-chat-popup-hide ()
  "Dismiss the popup."
  (interactive)
  (if (display-graphic-p)
      (when agent-chat--posframe-available
        (posframe-hide agent-chat--popup-buffer))
    (when (window-live-p agent-chat--popup-window)
      (quit-window nil agent-chat--popup-window)
      (setq agent-chat--popup-window nil))))

(defun agent-chat-popup-toggle (text &optional title)
  "Toggle popup display. Show TEXT if hidden, hide if visible."
  (if (if (display-graphic-p)
          (and (require 'posframe nil t)
               (get-buffer agent-chat--popup-buffer)
               (posframe--find-visible-frame
                (get-buffer agent-chat--popup-buffer)))
        (window-live-p agent-chat--popup-window))
      (agent-chat-popup-hide)
    (agent-chat-popup-show text title)))

;;; Interrupt

(defun agent-chat--server-interrupt (agent-id &optional base-url)
  "POST interrupt-invoke to the server for AGENT-ID.
Uses BASE-URL if provided, otherwise `agent-chat-agency-base-url'.
Best-effort: failures are logged but do not block the local interrupt."
  (when (and (stringp agent-id) (not (string-empty-p agent-id)))
    (let ((url (format "%s/api/alpha/agents/%s/interrupt-invoke"
                       (string-remove-suffix "/"
                         (or base-url agent-chat-agency-base-url))
                       agent-id)))
      (make-process
       :name "agent-chat-interrupt"
       :buffer nil
       :command (list "curl" "-sS" "--max-time" "5"
                      "-X" "POST"
                      "-H" "Content-Type: application/json"
                      "-d" "{}" url)
       :noquery t
       :sentinel (lambda (_p event)
                   (when (string-match-p "finished" event)
                     (message "server-side interrupt sent for %s" agent-id)))))))

(defun agent-chat-interrupt ()
  "Interrupt the current in-flight request.
Kills the pending process, sends server-side interrupt to stop the
agent's backing subprocess, removes thinking indicator, and inserts
an [interrupted] message."
  (interactive)
  (if (process-live-p agent-chat--pending-process)
      (let ((proc agent-chat--pending-process))
        (setq agent-chat--pending-process nil)
        (kill-process proc)
        ;; Tell the server to kill the agent's subprocess tree
        (agent-chat--server-interrupt
         agent-chat--agent-id
         (cond ((local-variable-p 'claude-repl-api-url) claude-repl-api-url)
               ((local-variable-p 'codex-repl-api-url) codex-repl-api-url)
               ((local-variable-p 'openai-repl-agency-url) openai-repl-agency-url)
               ((local-variable-p 'kimi-repl-agency-url) kimi-repl-agency-url)
               ((local-variable-p 'zai-repl-agency-url) zai-repl-agency-url)))
        (when agent-chat--streaming-started
          (agent-chat-end-streaming-message))
        (agent-chat-remove-thinking)
        (agent-chat-insert-message
         "system" "[interrupted]")
        ;; Killing the transport bypasses its response callback, which normally
        ;; closes the turn and clears its provenance.  Leaving those fields live
        ;; made the next OpenAI/Kimi/ZAI input look like a continuation of the
        ;; killed UI turn even after the server had accepted the interrupt.
        (agent-chat-finish-turn!)
        (agent-chat--finish-pending-turn)
        (goto-char (point-max))
        (message "%s interrupted" (or agent-chat--agent-name "agent")))
    (message "Nothing to interrupt")))

;;; Markdown font-lock

(defcustom agent-chat-hide-markup nil
  "When non-nil, hide markdown delimiters (backticks, stars, fences).
Delimiters are hidden via the `display' text property — the underlying
text is preserved for copy/paste.  Toggle and `font-lock-flush' to
see the change."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-hide-markup-default t
  "Default local value for `agent-chat-hide-markup` in chat buffers."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-fontify-code-natively t
  "When non-nil, fontify fenced code blocks using their language mode.
Falls back to `agent-chat-markdown-fence' face when the mode is
unavailable."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-code-lang-modes
  '(("clojure" . clojure-mode) ("clj" . clojure-mode)
    ("edn" . clojure-mode) ("elisp" . emacs-lisp-mode)
    ("emacs-lisp" . emacs-lisp-mode) ("python" . python-mode)
    ("bash" . sh-mode) ("shell" . sh-mode) ("sh" . sh-mode)
    ("javascript" . js-mode) ("js" . js-mode)
    ("json" . js-mode) ("ruby" . ruby-mode)
    ("rust" . rust-mode) ("go" . go-mode)
    ("html" . html-mode) ("css" . css-mode)
    ("sql" . sql-mode) ("yaml" . yaml-mode)
    ("markdown" . markdown-mode) ("md" . markdown-mode))
  "Alist mapping fenced-block language tags to major modes."
  :type '(alist :key-type string :value-type symbol)
  :group 'agent-chat)

(defface agent-chat-markdown-bold
  '((t :weight bold))
  "Face for **bold** markdown text."
  :group 'agent-chat)

(defface agent-chat-markdown-italic
  '((t :slant italic))
  "Face for *italic* markdown text."
  :group 'agent-chat)

(defface agent-chat-markdown-code
  '((t :inherit fixed-pitch :background "#3a3a3a" :foreground "#a9dc76"))
  "Face for `inline code` markdown text."
  :group 'agent-chat)

(defface agent-chat-markdown-heading
  '((t :weight bold :foreground "#bd93f9" :height 1.1))
  "Face for # headings."
  :group 'agent-chat)

(defface agent-chat-markdown-fence
  '((t :inherit fixed-pitch :background "#2a2a2a" :foreground "#a9dc76" :extend t))
  "Face for fenced code blocks."
  :group 'agent-chat)

(defface agent-chat-markdown-fence-delimiter
  '((t :foreground "#6272a4"))
  "Face for fence delimiter lines (``` markers) when not hidden."
  :group 'agent-chat)

(defface agent-chat-markdown-link
  '((t :inherit link))
  "Face for markdown links in chat buffers."
  :group 'agent-chat)

;; --- Markup hiding helpers ---

(defun agent-chat--hide-region (start end)
  "Apply display \"\" to START..END when `agent-chat-hide-markup' is non-nil."
  (when agent-chat-hide-markup
    (add-text-properties start end '(display ""))))

;; --- Native code block fontification ---

(defun agent-chat--resolve-lang-mode (lang)
  "Return a major-mode symbol for LANG, or nil if unavailable."
  (when (and lang (not (string-empty-p lang)))
    (let ((mode (or (cdr (assoc (downcase lang) agent-chat-code-lang-modes))
                    (intern (concat (downcase lang) "-mode")))))
      (when (fboundp mode) mode))))

(defun agent-chat--fontify-code-natively (lang code-start code-end)
  "Fontify the region CODE-START..CODE-END using LANG's major mode.
Copies face properties from a temporary fontification buffer back
to the chat buffer as overlays (resilient to font-lock refontification).
Returns non-nil on success."
  (let ((lang-mode (agent-chat--resolve-lang-mode lang)))
    (when lang-mode
      (let* ((code (buffer-substring-no-properties code-start code-end))
             (chat-buf (current-buffer))
             (temp-buf (get-buffer-create
                        (format " *agent-chat-code:%s*" (symbol-name lang-mode)))))
        (with-current-buffer temp-buf
          (let ((inhibit-modification-hooks t))
            (erase-buffer)
            (insert code))
          (unless (eq major-mode lang-mode)
            (delay-mode-hooks (funcall lang-mode)))
          (font-lock-ensure))
        ;; Copy face properties back as overlays
        (let ((pos 1)
              (len (length code)))
          (while (< pos (1+ len))
            (let* ((next (or (with-current-buffer temp-buf
                               (next-single-property-change pos 'face))
                             (1+ len)))
                   (face-val (with-current-buffer temp-buf
                               (get-text-property pos 'face))))
              (when face-val
                (let ((ov (make-overlay (+ code-start (1- pos))
                                        (min code-end (+ code-start (1- next)))
                                        chat-buf)))
                  (overlay-put ov 'face face-val)
                  (overlay-put ov 'agent-chat-code t)))
              (setq pos next))))
        t))))

;; --- Font-lock matcher functions ---

(defun agent-chat--match-heading (limit)
  "Font-lock matcher for # headings.
Groups: 1=prefix (# + space), 2=heading text."
  (re-search-forward (rx bol (group (+ "#") " ") (group (* nonl))) limit t))

(defun agent-chat--match-bold (limit)
  "Font-lock matcher for **bold**.
Groups: 1=open **, 2=text, 3=close **."
  (re-search-forward
   (rx (group "**") (group (+? (not (any "*")))) (group "**"))
   limit t))

(defun agent-chat--match-italic (limit)
  "Font-lock matcher for *italic* (not **bold**).
Groups: 1=preceding-char + open *, 2=text, 3=close * + following-char."
  (let ((found nil))
    (while (and (not found)
                (re-search-forward
                 (rx (group (not (any "*")) "*")
                     (group (+? (not (any "*" "\n"))))
                     (group "*" (not (any "*"))))
                 limit t))
      (unless (and (> (match-beginning 1) 0)
                   (eq (char-before (match-beginning 1)) ?*))
        (setq found t)))
    found))

(defun agent-chat--match-inline-code (limit)
  "Font-lock matcher for \\=`code\\=`.
Groups: 1=open `, 2=text, 3=close `.  Skips fenced regions."
  (let ((found nil))
    (while (and (not found)
                (re-search-forward
                 (rx (group "`") (group (+? (not (any "`" "\n")))) (group "`"))
                 limit t))
      (unless (or (get-text-property (match-beginning 0) 'agent-chat-in-fence)
                  (eq (char-before (match-beginning 1)) ?`)
                  (eq (char-after (match-end 3)) ?`))
        (setq found t)))
    found))

(defun agent-chat--match-link (limit)
  "Font-lock matcher for markdown links.
Groups: 1=label, 2=target. Skips fenced regions."
  (let ((found nil))
    (while (and (not found)
                (re-search-forward
                 (rx "[" (group (+? (not (any "]" "\n"))))
                     "]("
                     (group (+? (not (any ")" "\n"))))
                     ")")
                 limit t))
      (unless (get-text-property (match-beginning 0) 'agent-chat-in-fence)
        (setq found t)))
    found))

(defun agent-chat--match-fence (limit)
  "Font-lock matcher for fenced code blocks.
Groups: 1=opening fence line, 2=language tag, 3=code content, 4=closing fence."
  (re-search-forward
   (rx bol (group "```" (group (* (any alnum "-" "_" "+"))) (* blank) "\n")
       (group (*? anything))
       (group bol "```" (* blank) eol))
   limit t))

;; --- Fontify functions (called as font-lock FACESPEC side effects) ---

(defun agent-chat--fontify-heading ()
  "Apply heading face, optionally hide # prefix.  Return nil."
  (agent-chat--hide-region (match-beginning 1) (match-end 1))
  (add-text-properties (match-beginning 2) (match-end 2)
                        '(face agent-chat-markdown-heading))
  (unless agent-chat-hide-markup
    (add-text-properties (match-beginning 1) (match-end 1)
                          '(face agent-chat-markdown-heading)))
  nil)

(defun agent-chat--fontify-bold ()
  "Apply bold face, optionally hide **.  Return nil."
  (agent-chat--hide-region (match-beginning 1) (match-end 1))
  (agent-chat--hide-region (match-beginning 3) (match-end 3))
  (add-text-properties (match-beginning 2) (match-end 2)
                        '(face agent-chat-markdown-bold))
  nil)

(defun agent-chat--fontify-italic ()
  "Apply italic face, optionally hide *.  Return nil.
Group 1 includes preceding non-* char; group 3 includes following non-* char.
Only hide the * character itself within each group."
  (agent-chat--hide-region (1- (match-end 1)) (match-end 1))
  (agent-chat--hide-region (match-beginning 3) (1+ (match-beginning 3)))
  (add-text-properties (match-beginning 2) (match-end 2)
                        '(face agent-chat-markdown-italic))
  nil)

(defun agent-chat--fontify-inline-code ()
  "Apply code face, optionally hide backticks.  Return nil."
  (agent-chat--hide-region (match-beginning 1) (match-end 1))
  (agent-chat--hide-region (match-beginning 3) (match-end 3))
  (add-text-properties (match-beginning 2) (match-end 2)
                        '(face agent-chat-markdown-code))
  nil)

(defun agent-chat-open-link-at-point ()
  "Open the markdown link target at point, if any."
  (interactive)
  (let ((target (get-text-property (point) 'agent-chat-link-target)))
    (unless (stringp target)
      (user-error "No link at point"))
    (pcase-let ((`(,kind ,path ,line)
                 (agent-chat--parse-link-target target)))
      (cond
       ((eq kind 'file)
        (find-file path)
        (when line
          (goto-char (point-min))
          (forward-line (1- line))))
       ((eq kind 'url)
        (browse-url path))
       (t
        (user-error "Unsupported link target: %s" target))))))

(defun agent-chat--parse-link-target (target)
  "Parse markdown link TARGET.
Return (KIND PATH LINE), where KIND is `file', `url', or nil."
  (cond
   ((and (stringp target)
         (string-match "\\`\\(/[^#]+\\)\\(?:#L\\([0-9]+\\)\\)?\\'" target))
    (list 'file
          (match-string 1 target)
          (when-let* ((line (match-string 2 target)))
            (string-to-number line))))
   ((and (stringp target)
         (string-match-p "\\`https?://" target))
    (list 'url target nil))
   (t
    (list nil target nil))))

(defun agent-chat--workspace-root ()
  "Return the nearest workspace root for the current buffer, or nil."
  (when-let* ((root (or (locate-dominating-file default-directory "AGENTS.md")
                       (when buffer-file-name
                         (locate-dominating-file buffer-file-name "AGENTS.md"))
                       (and agent-chat--source-file
                            (locate-dominating-file agent-chat--source-file
                                                    "AGENTS.md")))))
    (file-name-as-directory (expand-file-name root))))

(defun agent-chat--link-display-text (label target)
  "Return clean display text for markdown link LABEL and TARGET."
  (pcase-let ((`(,kind ,path ,line)
               (agent-chat--parse-link-target target)))
    (cond
     ((eq kind 'file)
      (let* ((root (agent-chat--workspace-root))
             (display-path
              (if (and root
                       (string-prefix-p (file-name-as-directory root) path))
                  (file-relative-name path root)
                (abbreviate-file-name path))))
        (if line
            (format "%s:%d" display-path line)
          display-path)))
     ((eq kind 'url)
      (or label target))
     (t
      (or label target)))))

(defvar agent-chat-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-chat-open-link-at-point)
    (define-key map (kbd "RET") #'agent-chat-open-link-at-point)
    map)
  "Keymap used for markdown links in chat buffers.")

(defun agent-chat--apply-link-properties (start end target &optional display-text)
  "Apply interactive link properties to START..END for TARGET.
When DISPLAY-TEXT is non-nil, render that instead of the raw markdown."
  (dolist (ov (overlays-in start end))
    (when (overlay-get ov 'agent-chat-link)
      (delete-overlay ov)))
  (add-text-properties
   start end
   `(mouse-face highlight
                help-echo ,target
                keymap ,agent-chat-link-map
                follow-link t
                agent-chat-link-target ,target))
  (let ((ov (make-overlay start end)))
    (overlay-put ov 'agent-chat-link t)
    (overlay-put ov 'priority 20)
    (overlay-put ov 'face 'agent-chat-markdown-link)
    (overlay-put ov 'mouse-face 'highlight)
    (overlay-put ov 'help-echo target)
    (overlay-put ov 'keymap agent-chat-link-map)
    (overlay-put ov 'follow-link t)
    (when display-text
      (overlay-put ov 'display display-text))))

(defun agent-chat--decorate-markdown-links (start end)
  "Apply markdown link styling in region START..END."
  (save-excursion
    (goto-char start)
    (while (re-search-forward
            (rx "[" (group (+? (not (any "]" "\n"))))
                "]("
                (group (+? (not (any ")" "\n"))))
                ")")
            end t)
      (let* ((beg (match-beginning 0))
             (fin (match-end 0))
             (label (match-string-no-properties 1))
             (target (match-string-no-properties 2))
             (display-text (agent-chat--link-display-text label target)))
        (agent-chat--apply-link-properties
         beg fin target display-text)))))

(defun agent-chat--fontify-link ()
  "Apply link styling and open behavior to markdown links.  Return nil."
  (let* ((beg (match-beginning 0))
         (fin (match-end 0))
         (label (match-string-no-properties 1))
         (target (match-string-no-properties 2))
         (display-text (agent-chat--link-display-text label target)))
    (agent-chat--apply-link-properties
     beg fin target display-text))
  nil)

(defun agent-chat--fontify-fence ()
  "Fontify fenced code block with native highlighting.  Return nil.
Marks code content with `agent-chat-in-fence' so inline-code matcher
skips it.  Uses overlays for native syntax faces."
  (let ((fence-open-start (match-beginning 1))
        (fence-open-end (match-end 1))
        (lang (match-string-no-properties 2))
        (code-start (match-beginning 3))
        (code-end (match-end 3))
        (fence-close-start (match-beginning 4))
        (fence-close-end (match-end 4)))
    ;; Mark code region so inline-code matcher skips it
    (when (> code-end code-start)
      (add-text-properties code-start code-end '(agent-chat-in-fence t)))
    ;; Remove stale code overlays in this region
    (dolist (ov (overlays-in (or code-start fence-open-start)
                             (or code-end fence-close-end)))
      (when (overlay-get ov 'agent-chat-code)
        (delete-overlay ov)))
    ;; Fence delimiters: hide or dim
    (if agent-chat-hide-markup
        (progn
          (agent-chat--hide-region fence-open-start fence-open-end)
          (agent-chat--hide-region fence-close-start fence-close-end))
      (add-text-properties fence-open-start fence-open-end
                            '(face agent-chat-markdown-fence-delimiter))
      (add-text-properties fence-close-start fence-close-end
                            '(face agent-chat-markdown-fence-delimiter)))
    ;; Code content: native fontification or fence face
    (when (> code-end code-start)
      (add-text-properties code-start code-end
                            '(face agent-chat-markdown-fence))
      (when agent-chat-fontify-code-natively
        (agent-chat--fontify-code-natively lang code-start code-end))))
  nil)

;; --- Font-lock keyword list ---

(defvar agent-chat-markdown-keywords
  '((agent-chat--match-fence (0 (agent-chat--fontify-fence) nil t))
    (agent-chat--match-heading (0 (agent-chat--fontify-heading) nil t))
    (agent-chat--match-bold (0 (agent-chat--fontify-bold) nil t))
    (agent-chat--match-italic (0 (agent-chat--fontify-italic) nil t))
    (agent-chat--match-link (0 (agent-chat--fontify-link) nil t))
    (agent-chat--match-inline-code (0 (agent-chat--fontify-inline-code) nil t)))
  "Font-lock keywords for GFM highlighting with markup hiding and native code.")

(defun agent-chat-enable-markdown-font-lock ()
  "Enable markdown highlighting in the current buffer.
Respects `agent-chat-hide-markup' and `agent-chat-fontify-code-natively'."
  (setq-local font-lock-extra-managed-props '(display agent-chat-in-fence))
  (font-lock-add-keywords nil agent-chat-markdown-keywords t)
  (setq-local font-lock-multiline t)
  (font-lock-mode 1))

;;; Toggle commands

(defun agent-chat-toggle-markup-hiding ()
  "Toggle hiding of markdown delimiters and refontify."
  (interactive)
  (setq agent-chat-hide-markup (not agent-chat-hide-markup))
  (font-lock-flush)
  (message "Markup hiding %s" (if agent-chat-hide-markup "enabled" "disabled")))

;;; Base keymap

(defvar agent-chat-base-map
  (let ((map (make-sparse-keymap)))
    ;; Preserve normal Emacs screen recentering across chat surfaces.
    (define-key map (kbd "C-l") #'recenter-top-bottom)
    (define-key map (kbd "C-c C-k") #'ignore) ;; placeholder, overridden per-mode
    map)
  "Base keymap inherited by chat modes.")

(provide 'agent-chat)
;;; agent-chat.el ends here
