;;; openai-repl.el --- Chat with OpenAI through the Futon Agency -*- lexical-binding: t; -*-

;; Usage:
;;   (load "/home/joe/code/futon3c/emacs/agent-chat.el")
;;   (load "/home/joe/code/futon3c/emacs/openai-repl.el")
;;   M-x openai-repl              — open a fresh Agency-backed OpenAI lane
;;   M-x openai-repl-attach-agent — attach to an already registered openai-N
;;
;; Modelled on zai-repl.el, which it deliberately does NOT copy whole: that
;; file still carries a direct API path (`zai-repl--call-direct') from before
;; ZAI turns always went through Agency.  A OpenAI lane has never had a direct
;; path, so there is none here — every turn is an Agency turn, which is what
;; gives the lane tools, evidence, bells and interrupts.

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'agent-chat)
(require 'agent-chat-invariants)
(declare-function claude-repl--registry-model-for-agent "claude-repl" (agent-id))

;;; Configuration

(defgroup openai-repl nil
  "Chat with OpenAI models through the Futon Agency."
  :group 'agent-chat)

(defcustom openai-repl-buffer-name "*openai-repl*"
  "Buffer name used for the OpenAI REPL instance.
When an Agency-registered agent id is available the buffer will be renamed
to include it (e.g. *openai-repl:openai-2*), matching the other agentic REPLs."
  :type 'string
  :group 'openai-repl)

(defcustom openai-repl-agent-id "openai-api"
  "Agency agent id associated with this OpenAI REPL buffer."
  :type 'string
  :group 'openai-repl)

(defcustom openai-repl-agency-url agent-chat-agency-base-url
  "Base URL for the futon3c Agency API."
  :type 'string
  :group 'openai-repl)

(defcustom openai-repl-session-file nil
  "Optional file storing this OpenAI REPL's local session id."
  :type '(choice (const nil) file)
  :group 'openai-repl)

(defcustom openai-repl-model
  (or (getenv "OPENAI_MODEL") "gpt-6.2-sol")
  "OpenAI model shown in the modeline.
The model a turn actually runs on is the seat's registry model; this is the
display default for a lane that has not reported one. The OpenAI provider
selects Responses for GPT-6.2/6.1 Terra tool loops and retains Chat
Completions for compatible older models."
  :type 'string
  :group 'openai-repl)

;; `defcustom' preserves an already-bound value on reload. Joe's live Emacs
;; had been set to the nonexistent gpt-6.6-sol, so migrate that one known-bad
;; historical value without overriding another deliberate choice.
(when (equal (default-value 'openai-repl-model) "gpt-6.6-sol")
  (setq-default openai-repl-model "gpt-6.2-sol"))

(defcustom openai-repl-turn-timeout-ms 3600000
  "Wall-clock envelope, in ms, requested for one Agency turn.

Sent as `timeout-ms' on /api/alpha/invoke-stream.  Without it the Agency
passes nil and the harness falls back to its five-minute constructor default,
which is meagre for an interactive turn.  Kept below the 3660s curl
--max-time on the same request."
  :type 'integer
  :group 'openai-repl)

;;; Faces and state

(defface openai-repl-openai-face
  '((t :foreground "#33ff33" :weight bold))
  "Face for OpenAI responses.
Terminal green (Joe, 2026-12-11): the openai lane's colour scheme is green
so it reads at a glance as neither Kimi nor Zai nor Claude."
  :group 'openai-repl)

(defface openai-repl-string-face
  '((t :foreground "#66d966"))
  "Face for OpenAI's plain response text (the string body), so it is
distinguishable from the shared agent-chat text face the other harness
REPLs use (Joe, 2026-09-23). Terminal green, dimmer than the speaker face
(Joe, 2026-12-11)."
  :group 'openai-repl)

(defface openai-repl-tool-line-face
  '((t :inverse-video t))
  "Face for tool-use lines in OpenAI REPLs.
Inverse video, matching the other harness-backed REPLs: the shared orange is
claude's."
  :group 'openai-repl)

(defvar-local openai-repl--session-id nil
  "Local display-only session id for this conversation.")

(defvar-local openai-repl--pending-tool-uses nil
  "Alist of tool-call id to display detail for the active Agency turn.")

(defvar-local openai-repl--registry-model nil
  "Model read from this agent's registry metadata at attach time.")

(defvar-local openai-repl--turns 0
  "Completed turns in this buffer, for the modeline.")

(defun openai-repl--refresh-displayed-model-title ()
  "Add the cached model to an already drawn first header line."
  (when (and (stringp openai-repl--registry-model)
             (not (string-empty-p openai-repl--registry-model)))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (when (re-search-forward " (session:" (line-end-position) t)
          (let* ((end (match-beginning 0))
                 (current (buffer-substring-no-properties (point-min) end)))
            (unless (string-suffix-p
                     (concat " · " openai-repl--registry-model) current)
              (goto-char end)
              (insert (concat " · " openai-repl--registry-model)))))))))

;;; Session id helpers

(defun openai-repl--read-session-file ()
  "Return a nonempty session id from `openai-repl-session-file', or nil.
Any read error also yields nil: the id is display-only, so a failed read
must never break buffer setup."
  (condition-case nil
      (when (and (stringp openai-repl-session-file)
                 (file-exists-p openai-repl-session-file))
        (let ((sid (string-trim
                    (with-temp-buffer
                      (let ((coding-system-for-read 'utf-8-unix))
                        (insert-file-contents openai-repl-session-file))
                      (buffer-string)))))
          (and (not (string-empty-p sid)) sid)))
    (error nil)))

(defun openai-repl--new-session-id ()
  "Return a fresh local OpenAI session id."
  (format "openai-local-%s-%06d"
          (format-time-string "%Y%m%dT%H%M%S")
          (random 1000000)))

(defun openai-repl--session-id ()
  "Return or allocate a display-only local session id."
  (or openai-repl--session-id
      (setq openai-repl--session-id
            (or (openai-repl--read-session-file)
                (openai-repl--new-session-id)))))

(defun openai-repl--persist-session-id ()
  "Persist the current local OpenAI session id when configured."
  (when (and (stringp openai-repl-session-file)
             (stringp openai-repl--session-id)
             (not (string-empty-p openai-repl-session-file))
             (not (string-empty-p openai-repl--session-id)))
    (when-let ((dir (file-name-directory openai-repl-session-file)))
      (make-directory dir t))
    (write-region openai-repl--session-id nil openai-repl-session-file nil 'silent)))

(defun openai-repl--dispatch-clock-id ()
  "Return the most specific buffer clock id for Agency invoke payloads."
  (agent-chat-dispatch-clock-id))

;;; Agency streaming

(defun openai-repl--tool-preview (detail)
  "Return a compact display string for a tool-use DETAIL alist."
  (let* ((name (alist-get 'name detail))
         (input (alist-get 'input detail))
         (path (and (listp input)
                    (or (alist-get 'path input)
                        (alist-get 'base_dir input))))
         (cmd (and (listp input) (alist-get 'command input)))
         (pattern (and (listp input) (alist-get 'pattern input)))
         (text (or path cmd pattern "")))
    (if (string-empty-p text)
        (format "[%s]" name)
      (format "[%s] %s" name (truncate-string-to-width text 100)))))

(defun openai-repl--stream-tool-use (json-obj)
  "Render a tool-use event from Agency JSON-OBJ."
  (let* ((tools (alist-get 'tools json-obj))
         (tool-list (cond
                     ((vectorp tools) (append tools nil))
                     ((listp tools) tools)
                     (tools (list (format "%s" tools)))
                     (t nil)))
         (details-raw (alist-get 'tool_details json-obj))
         (details (cond
                   ((vectorp details-raw) (append details-raw nil))
                   ((listp details-raw) details-raw)
                   (t nil)))
         (tool-names (mapconcat (lambda (x) (format "%s" x)) tool-list ", "))
         (tool-text (if details
                        (concat "\n"
                                (mapconcat #'openai-repl--tool-preview details "\n")
                                "\n")
                      (format "\n[%s]\n" tool-names))))
    (dolist (detail details)
      (when-let ((tid (alist-get 'id detail)))
        (push (cons tid detail) openai-repl--pending-tool-uses)))
    (unless agent-chat--streaming-started
      (agent-chat-begin-streaming-message "openai"))
    (agent-chat-stream-text tool-text 'openai-repl-tool-line-face)
    (agent-chat-update-progress
     (format "using %s" (if (string-empty-p tool-names) "tools" tool-names))
     'agent-chat-prompt-face)))

(defun openai-repl--handle-agency-event (json-obj final-text-cell streamed-text-cell)
  "Render one Agency stream JSON-OBJ and update FINAL-TEXT-CELL."
  (let ((type (alist-get 'type json-obj)))
    (cond
     ((equal type "text")
      (let ((txt (or (alist-get 'text json-obj) "")))
        (setcar final-text-cell (concat (car final-text-cell) txt))
        (unless (string-empty-p txt)
          (setcar streamed-text-cell t))
        (unless agent-chat--streaming-started
          (agent-chat-begin-streaming-message "openai"))
        (agent-chat-stream-text txt 'openai-repl-string-face)))
     ((equal type "tool_use")
      (openai-repl--stream-tool-use json-obj))
     ((equal type "tool_result")
      (when agent-chat--streaming-started
        (agent-chat-stream-text "")))
     ((equal type "invoke.activity")
      (let ((activity (or (alist-get 'activity json-obj) "")))
        (cond
         ;; A queued turn streams only "queued #N" until the running turn ends;
         ;; retain the explanatory transcript line for that distinct state.
         ((and (string-match-p "queued" activity)
               (not agent-chat--streaming-started))
          (agent-chat-insert-message
           "system"
           (format "[%s — waiting for the running turn to finish]"
                   (string-trim activity))))
         ;; Tool batches are announced before synchronous execution. Until
         ;; this branch, openai-12 showed "Queued" for a minute while Agency
         ;; truthfully reported m40_find/list_files/mission_context in flight.
         ;; Render every non-queue activity so the prompt line reflects the
         ;; server's last witnessed phase even before tool_result arrives.
         ((not (string-empty-p (string-trim activity)))
          (agent-chat-update-progress (string-trim activity)
                                      'agent-chat-prompt-face)))))
     ((equal type "done")
      (when (fboundp 'agent-chat-note-done-prompt-line)
        (agent-chat-note-done-prompt-line json-obj))
      (when-let ((sid (alist-get 'session-id json-obj)))
        (setq openai-repl--session-id sid)
        (openai-repl--persist-session-id))
      (setq openai-repl--turns (1+ openai-repl--turns))
      (unless (alist-get 'ok json-obj)
        (setcar final-text-cell
                (format "[openai invoke failed: %s]"
                        (or (alist-get 'message json-obj)
                            (alist-get 'error json-obj)
                            "unknown error"))))
      (when (and (string-empty-p (car final-text-cell))
                 (alist-get 'result json-obj))
        (setcar final-text-cell (alist-get 'result json-obj)))))))

(defun openai-repl--call-agency-streaming (text callback)
  "Send TEXT through Agency /api/alpha/invoke-stream and stream the response."
  (let* ((chat-buffer (current-buffer))
         (url (concat (string-remove-suffix "/" openai-repl-agency-url)
                      "/api/alpha/invoke-stream"))
         (json-body (json-serialize
                     (append
                      `(:agent-id ,openai-repl-agent-id
                        :prompt ,text
                        :surface "emacs-repl"
                        :timeout-ms ,openai-repl-turn-timeout-ms
                        :caller ,(agent-turn-origin-caller))
                      (when-let ((clock-id (openai-repl--dispatch-clock-id)))
                        `(:mission-id ,clock-id)))))
         (outbuf (generate-new-buffer " *openai-repl-stream*"))
         (line-buffer "")
         (final-text-cell (list ""))
         (streamed-text-cell (list nil)))
    (setq openai-repl--pending-tool-uses nil)
    (make-process
     :name "openai-repl-stream"
     :buffer outbuf
     :command (list "curl" "-N" "-sS" "--max-time" "3660"
                    "-H" "Content-Type: application/json"
                    "-d" json-body url)
     :noquery t
     :connection-type 'pipe
     :filter
     (lambda (p output)
       (when (buffer-live-p (process-buffer p))
         (with-current-buffer (process-buffer p)
           (goto-char (point-max))
           (insert output)))
       (setq line-buffer (concat line-buffer output))
       (let ((lines (split-string line-buffer "\n")))
         (setq line-buffer (car (last lines)))
         (dolist (line (butlast lines))
           (when (and (not (string-empty-p (string-trim line)))
                      (buffer-live-p chat-buffer))
             (condition-case nil
                 (let ((json-obj (json-parse-string
                                  line
                                  :object-type 'alist
                                  :array-type 'list
                                  :null-object nil
                                  :false-object nil)))
                   (with-current-buffer chat-buffer
                     (openai-repl--handle-agency-event
                      json-obj final-text-cell streamed-text-cell)))
               (error nil))))))
     :sentinel
     (lambda (p _event)
       (when (memq (process-status p) '(exit signal))
         (when (buffer-live-p chat-buffer)
           (with-current-buffer chat-buffer
             (when agent-chat--streaming-started
               (agent-chat-end-streaming-message))
             (if (car streamed-text-cell)
                 (progn
                   (agent-chat-remove-thinking)
                   (agent-chat-finish-turn!)
                   (agent-chat-scroll-to-bottom))
               (funcall callback (car final-text-cell)))))
         (when (buffer-live-p (process-buffer p))
           (kill-buffer (process-buffer p))))))))

(defun openai-repl--call (text callback)
  "Send TEXT to the OpenAI lane and call CALLBACK with assistant text."
  (openai-repl--call-agency-streaming text callback))

;;; Mode

(defvar openai-repl-mode-map
  (make-sparse-keymap))

(define-key openai-repl-mode-map (kbd "RET") #'openai-repl-send-input)
(define-key openai-repl-mode-map (kbd "C-a") #'agent-chat-beginning-of-line)
(define-key openai-repl-mode-map (kbd "<home>") #'agent-chat-beginning-of-line)
(define-key openai-repl-mode-map (kbd "C-l") #'recenter-top-bottom)
(define-key openai-repl-mode-map (kbd "C-c C-c") #'agent-chat-interrupt)
(define-key openai-repl-mode-map (kbd "C-c C-k") #'openai-repl-clear)
(define-key openai-repl-mode-map (kbd "C-c C-n") #'openai-repl-new-session)
(define-key openai-repl-mode-map (kbd "C-c C-f") #'agent-chat-reface-buffer)
(define-key openai-repl-mode-map (kbd "C-c C-m") #'agent-chat-clock-in)
(define-key openai-repl-mode-map (kbd "C-c C-e") #'agent-chat-excurse)
(define-key openai-repl-mode-map (kbd "C-c C-o") #'agent-chat-clock-menu)
(define-key openai-repl-mode-map (kbd "C-c .") #'agent-chat-mark-menu)
(define-key openai-repl-mode-map (kbd "C-c ,") #'agent-chat-mark-menu-2)

(defvar openai-repl--font-lock-keywords
  ;; Highlighting must come FROM font-lock: applying face text-properties at
  ;; insert time loses to refontification, which strips properties it thinks
  ;; it owns (diagnosed in the zai lane, 2026-07-04).
  '(("^\\[[a-z_].*$" 0 'openai-repl-tool-line-face t)
    ;; Tool preview on the same line as a follow-mode name prefix
    ;; ("openai-1⇐claude-4: [run_shell …") — color the bracketed part.
    ("⇐[^:\n]*: \\(\\[[a-z_].*\\)$" 1 'openai-repl-tool-line-face t)))

(define-derived-mode openai-repl-mode nil "OPENAI-REPL"
  "Chat with a OpenAI Agency lane."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local line-move-visual nil)
  (setq-local scroll-conservatively 101)
  (setq-local scroll-margin 0)
  ;; KEYWORDS-ONLY is the t: with no font-lock-defaults, font-lock also runs
  ;; syntactic fontification under the standard syntax table, which paints
  ;; every double-quoted span of OpenAI's prose font-lock-string-face (green in
  ;; Joe's theme) over the yellow body face. Chat prose is not code.
  (setq-local font-lock-defaults '(openai-repl--font-lock-keywords t)))

(defun openai-repl--build-modeline ()
  "Build OpenAI REPL modeline text."
  (format "%s Agency: %s/api/alpha/invoke-stream | lane: %s | model: %s | turns: %d"
          (agent-chat-mission-segment)
          (string-remove-suffix "/" openai-repl-agency-url)
          openai-repl-agent-id
          (or openai-repl--registry-model openai-repl-model)
          openai-repl--turns))

(defun openai-repl--init-display ()
  "Draw the OpenAI REPL header and prompt."
  ;; OpenAI Platform is pay-per-token credits, but agent-chat has no OpenAI
  ;; price table: leave the cost vendor unset rather than price it wrongly.
  (setq-local agent-chat--cost-vendor nil)
  (agent-chat-init-buffer
   ;; The title names the numbered lane (openai-1, openai-2, ...) so several
   ;; openai REPL buffers are distinguishable — Joe, 2026-12-11: "no
   ;; numbering scheme" on a lane that hid its agent id.
   (list :title (if (and (stringp openai-repl--registry-model)
                         (not (string-empty-p openai-repl--registry-model)))
                    (format "openai repl · %s · %s"
                            openai-repl-agent-id
                            openai-repl--registry-model)
                  (format "openai repl · %s" openai-repl-agent-id))
         :session-id (openai-repl--session-id)
         :modeline-fn #'openai-repl--build-modeline
         :face-alist `(("openai" . openai-repl-openai-face))
         :text-face 'openai-repl-string-face
         :agent-name "openai"
         :agent-id openai-repl-agent-id
         :campaign-id agent-chat--campaign-id
         :mission-id agent-chat--mission-id
         :excursion-id agent-chat--excursion-id
         :thinking-text "openai is thinking..."
         :thinking-prop 'openai-repl-thinking))
  (agent-chat-invariants-setup))

(defun openai-repl-send-input ()
  "Send input to the OpenAI lane and display the response."
  (interactive)
  (agent-chat-send-input #'openai-repl--call "openai"))

(defun openai-repl-clear ()
  "Clear display and redraw the current OpenAI session."
  (interactive)
  (agent-chat-clear #'openai-repl--init-display))

(defun openai-repl-new-session (&optional target)
  "Start a fresh OpenAI conversation.
With prefix argument, prompt for a clock TARGET."
  (interactive (list (when current-prefix-arg
                       (agent-chat-read-clock-target))))
  (setq openai-repl--session-id nil)
  (setq openai-repl--turns 0)
  (when (and openai-repl-session-file
             (file-exists-p openai-repl-session-file))
    (delete-file openai-repl-session-file))
  (agent-chat-set-clock! target nil t)
  (agent-chat-clear #'openai-repl--init-display)
  (openai-repl--persist-session-id)
  (agent-chat-insert-message "system" "[new OpenAI session]")
  (goto-char (point-max)))

;;; Registration and attachment

(defun openai-repl--auto-register ()
  "Register a fresh Agency OpenAI lane.
Return a plist containing its agent and session binding."
  (let* ((session-id (openai-repl--new-session-id))
         (url (concat (string-remove-suffix "/" openai-repl-agency-url)
                      "/api/alpha/agents/auto"))
         (payload (json-serialize
                   (append `(:type "openai"
                             :session-id ,session-id
                             :model ,openai-repl-model
                             :cwd ,(expand-file-name default-directory))
                           (when agent-chat--campaign-id
                             `(:campaign-id ,agent-chat--campaign-id))
                           (when agent-chat--mission-id
                             `(:mission-id ,agent-chat--mission-id))
                           (when agent-chat--excursion-id
                             `(:excursion-id ,agent-chat--excursion-id)))))
         (buffer (generate-new-buffer " *openai-repl-register*")))
    (unwind-protect
        (let ((status (call-process "curl" nil buffer nil
                                    "-sS" "--max-time" "10"
                                    "-H" "Content-Type: application/json"
                                    "-X" "POST" "-d" payload url)))
          (unless (zerop status)
            (user-error "Agency OpenAI registration failed (curl exit %s)" status))
          (with-current-buffer buffer
            (goto-char (point-min))
            (let* ((response (json-parse-buffer :object-type 'alist
                                                :array-type 'list
                                                :null-object nil
                                                :false-object nil))
                   (ok (alist-get 'ok response))
                   (agent-id (alist-get 'agent-id response))
                   (session-file (alist-get 'session-file response)))
              (unless (and ok (stringp agent-id) (stringp session-file))
                (user-error "Agency OpenAI registration rejected: %s"
                            (or (alist-get 'message response) response)))
              (list :agent-id agent-id
                    :session-id session-id
                    :model openai-repl-model
                    :session-file session-file))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

;;;###autoload
(defun openai-repl--open-instance (buffer-name agent-id session-file &optional target session-id)
  "Open a named OpenAI REPL BUFFER-NAME bound to Agency AGENT-ID.
SESSION-FILE stores the local session id.  TARGET optionally clocks the buffer
into a campaign, mission, or excursion."
  (let ((buf (get-buffer-create buffer-name)))
    (pop-to-buffer buf)
    (unless (eq major-mode 'openai-repl-mode)
      (openai-repl-mode))
    (setq-local openai-repl-buffer-name buffer-name)
    (setq-local openai-repl-agent-id agent-id)
    (setq-local openai-repl-session-file session-file)
    (when (and (stringp session-id)
               (not (string-empty-p session-id)))
      (setq-local openai-repl--session-id session-id))
    (when target
      (agent-chat-set-clock! target nil t))
    (unless (and (markerp agent-chat--prompt-marker)
                 (marker-position agent-chat--prompt-marker))
      (openai-repl--init-display)
      (openai-repl--persist-session-id))
    buf))

(defun openai-repl--open-agency (buffer-name &optional target)
  "Open an Agency-backed OpenAI BUFFER-NAME."
  (let ((buffer (get-buffer-create buffer-name))
        final-name)
    (with-current-buffer buffer
      (unless (eq major-mode 'openai-repl-mode)
        (openai-repl-mode))
      (setq-local openai-repl-buffer-name buffer-name)
      (when target
        (agent-chat-set-clock! target nil t))
      (unless (local-variable-p 'openai-repl-agent-id)
        (let ((binding (openai-repl--auto-register)))
          (setq-local openai-repl-agent-id (plist-get binding :agent-id))
          (setq-local openai-repl-session-file (plist-get binding :session-file))
          (setq-local openai-repl--session-id (plist-get binding :session-id))
          (setq-local openai-repl--registry-model (plist-get binding :model))
          ;; Name the buffer to include the agent id like other agentic REPLs.
          (setq final-name (format "*openai-repl:%s*" openai-repl-agent-id))
          (when (and final-name (not (string= final-name (buffer-name))))
            (rename-buffer final-name)
            (setq-local openai-repl-buffer-name final-name))))
      (unless (and (markerp agent-chat--prompt-marker)
                   (marker-position agent-chat--prompt-marker))
        (openai-repl--init-display)
        (openai-repl--persist-session-id)))
    (pop-to-buffer (or final-name buffer))
    (goto-char (point-max))
    (current-buffer)))

;;;###autoload
(defun openai-repl (&optional target)
  "Open an Agency-backed OpenAI REPL buffer.
With prefix argument, prompt for a clock TARGET."
  (interactive (list (when current-prefix-arg
                       (agent-chat-read-clock-target))))
  (openai-repl--open-agency openai-repl-buffer-name target))

(defun openai-repl--roster-openai-ids ()
  "Registered OpenAI agent ids from the Agency roster, or nil on failure."
  (condition-case nil
      (let* ((url (concat (string-remove-suffix "/" openai-repl-agency-url)
                          "/api/alpha/agents"))
             (data (with-temp-buffer
                     (call-process "curl" nil t nil "-sS" "--max-time" "5" url)
                     (goto-char (point-min))
                     (json-parse-buffer :object-type 'alist)))
             ids)
        (dolist (pair (alist-get 'agents data) (nreverse ids))
          (let ((id (symbol-name (car pair))))
            (when (or (equal (alist-get 'type (cdr pair)) "openai")
                      (string-prefix-p "openai" id))
              (push id ids)))))
    (error nil)))

(defun openai-repl--read-attach-agent-id ()
  "Prompt for a registered OpenAI agent with completion."
  (let* ((agent-ids (openai-repl--roster-openai-ids))
         (default (or (car agent-ids) "openai-1")))
    (if agent-ids
        (completing-read (format "Attach OpenAI agent (default %s): " default)
                         agent-ids nil t nil nil default)
      (read-string "Attach OpenAI agent: " default))))

(defun openai-repl--attach-registered-agent (agent-id)
  "Attach to registered OpenAI AGENT-ID."
  (let ((agent-id (string-trim agent-id)))
    (when (string-empty-p agent-id)
      (user-error "OpenAI agent id cannot be empty"))
    (let ((all-openai-ids (openai-repl--roster-openai-ids)))
      (unless all-openai-ids
        (user-error "Cannot verify OpenAI agent: Agency roster unavailable"))
      (unless (member agent-id all-openai-ids)
        (user-error "%s is not a registered OpenAI agent" agent-id)))
    (let* ((buffer-name (format "*openai-repl:%s*" agent-id))
           (_model-cache
            (with-current-buffer (get-buffer-create buffer-name)
              (unless (eq major-mode 'openai-repl-mode)
                (openai-repl-mode))
              (setq-local openai-repl--registry-model
                          (and (fboundp 'claude-repl--registry-model-for-agent)
                               (claude-repl--registry-model-for-agent agent-id)))))
           (buffer
            (openai-repl--open-instance
             buffer-name
             agent-id
             (format "/tmp/futon-openai-session-id-%s" agent-id))))
      (message "openai-repl: attached to %s" agent-id)
      (with-current-buffer buffer
        (openai-repl--refresh-displayed-model-title))
      buffer)))

;;;###autoload
(defun openai-repl-attach-agent (agent-id)
  "Attach a OpenAI REPL buffer to Agency AGENT-ID (e.g. \"openai-1\").
Fetches live OpenAI agents from the Agency roster for completion.
The buffer is named *openai-repl:AGENT-ID* and shares the agent's server-side
session file, so it attaches to the same identity the Agency invokes."
  (interactive (list (openai-repl--read-attach-agent-id)))
  (openai-repl--attach-registered-agent agent-id))

;;;###autoload
(defalias 'openai-repl-for-agent #'openai-repl-attach-agent
  "Compatibility alias for `openai-repl-attach-agent'.")

(provide 'openai-repl)
;;; openai-repl.el ends here
