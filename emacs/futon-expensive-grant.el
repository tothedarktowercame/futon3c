;;; futon-expensive-grant.el --- Joe's grant/revoke for expensive models -*- lexical-binding: t; -*-

;; E-expensive-model-grant: a job on an expensive model (*-astra,
;; claude-fable-*) runs only while its dispatcher's session holds a grant.
;; These two commands are how Joe signs off, and how he takes it back.
;;
;; Everything is asynchronous through `futon-url-retrieve' (futon-url.el):
;; granting starts with a roster fetch whose callback does the prompting, so
;; Emacs never blocks.  The password is read with `read-passwd', lives only
;; inside the call, and is wiped with `clear-string' as soon as the request
;; body exists; the body string is wiped in the callback.  Neither reaches
;; the echo area, *Messages*, or a retained variable.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'futon-url)

(defgroup futon-expensive-grant nil
  "Grant and revoke expensive-model sessions (E-expensive-model-grant)."
  :group 'futon)

(defcustom futon-expensive-grant-base-url "http://localhost:7070"
  "Base URL of the local Agency."
  :type 'string
  :group 'futon-expensive-grant)

(defconst futon-expensive-grant--timeout 10
  "Deadline in seconds for each Agency request.")

(defun futon-expensive-grant--url (path)
  "The Agency URL for PATH."
  (concat futon-expensive-grant-base-url path))

(defun futon-expensive-grant--parse-response (buffer)
  "Return (STATUS-CODE . BODY-ALIST) for the HTTP response in BUFFER.
BODY-ALIST is nil when the body is not JSON.  Kills BUFFER."
  (unwind-protect
      (with-current-buffer buffer
        (goto-char (point-min))
        (let ((code (when (re-search-forward "^HTTP/[0-9.]+ \\([0-9]+\\)" nil t)
                      (string-to-number (match-string 1))))
              (json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (goto-char (point-min))
          (cons code
                (when (re-search-forward "^\r?$" nil t)
                  (condition-case nil
                      (json-read)
                    (error nil))))))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(defun futon-expensive-grant--get (path callback)
  "GET PATH asynchronously.
CALLBACK gets (STATUS-CODE . BODY) or (:error . STATUS)."
  (futon-url-retrieve
   (futon-expensive-grant--url path)
   futon-expensive-grant--timeout
   (lambda (status)
     (if (plist-get status :error)
         (funcall callback (cons :error status))
       (funcall callback (futon-expensive-grant--parse-response (current-buffer)))))))

(defun futon-expensive-grant--post (path body-string callback)
  "POST BODY-STRING to PATH asynchronously; CALLBACK as in `...--get'.
The caller's BODY-STRING is wiped with `clear-string' once CALLBACK has run."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json")))
        (url-request-data body-string))
    (futon-url-retrieve
     (futon-expensive-grant--url path)
     futon-expensive-grant--timeout
     (lambda (status)
       (unwind-protect
           (if (plist-get status :error)
               (funcall callback (cons :error status))
             (funcall callback (futon-expensive-grant--parse-response (current-buffer))))
         ;; The request is done; the encoded body must not outlive it.
         (clear-string body-string))))))

(defun futon-expensive-grant--roster-ids (body)
  "Agent ids from a GET /api/alpha/agents BODY (an id-keyed map)."
  (when-let* ((agents (alist-get 'agents body)))
    (sort (mapcar (lambda (pair) (symbol-name (car pair))) agents)
          #'string<)))

(defun futon-expensive-grant--live-grant-agent-ids (body)
  "Agent ids with a live grant from a GET /api/alpha/expensive-grants BODY."
  (let (ids)
    (dolist (grant (alist-get 'grants body))
      ;; json.el parses null to nil here, so a live grant reads as no value.
      (when (null (alist-get 'revoked-at grant))
        (push (alist-get 'agent-id grant) ids)))
    (sort (delete-dups (delq nil ids)) #'string<)))

(defun futon-expensive-grant--message-outcome (action outcome)
  "One-line message for ACTION (\"Granted\"/\"Revoked\") and OUTCOME cons."
  (pcase outcome
    (`(:error . ,status)
     (message "%s failed: %S" action status))
    (`(,code . ,body)
     (cond
      ((and (eq code 200) (alist-get 'ok body))
       (if-let* ((grant (alist-get 'grant body)))
           (message "Granted %s session %s%s"
                    (alist-get 'agent-id grant) (alist-get 'session-id grant)
                    (if-let* ((n (alist-get 'uses-left grant)))
                        (format " for %d job%s" n (if (= n 1) "" "s"))
                      ""))
         (message "%s: %s grant(s) revoked" action (alist-get 'revoked body))))
      (t
       (message "%s refused: %s (%s)"
                action
                (or (alist-get 'err body) code)
                (or (alist-get 'message body) "no message")))))))

;;;###autoload
(defun futon-grant-expensive-one ()
  "Grant an agent's current session ONE expensive-model job.
The grant revokes itself once the gate has admitted that job, so there
is nothing to turn off afterwards.  Otherwise as `futon-grant-expensive'."
  (interactive)
  (futon-grant-expensive 1))

;;;###autoload
(defun futon-grant-expensive (&optional uses)
  "Grant an agent's current session permission to run expensive models.

Fetches the roster asynchronously, prompts for the agent, reads Joe's
password with `read-passwd', and POSTs both to the Agency.  The password
string is wiped as soon as the request body is built.  With USES (a
positive integer; interactively, a numeric prefix argument) the grant
admits that many jobs and then revokes itself."
  (interactive (list (and current-prefix-arg
                          (prefix-numeric-value current-prefix-arg))))
  (futon-expensive-grant--get
   "/api/alpha/agents"
   (lambda (outcome)
     (if (eq (car outcome) :error)
         (futon-expensive-grant--message-outcome "Roster fetch" outcome)
       (let ((ids (futon-expensive-grant--roster-ids (cdr outcome))))
         (if (null ids)
             (message "Grant: no agents on the roster")
           ;; This runs in url.el's process sentinel, where quitting is
           ;; inhibited; without this, C-g at the prompts would not cancel.
           (let* ((inhibit-quit nil)
                  (agent-id (completing-read "Grant expensive models to: " ids nil t))
                  (password (read-passwd (format "Grant password for %s: " agent-id)))
                  (body (encode-coding-string
                         (json-encode `(("agent-id" . ,agent-id)
                                        ("password" . ,password)
                                        ,@(when (and (integerp uses) (> uses 0))
                                            `(("uses" . ,uses)))))
                         'utf-8)))
             ;; The password's job is done; it must not linger in memory.
             (clear-string password)
             (setq password nil)
             (futon-expensive-grant--post
              "/api/alpha/expensive-grants" body
              (lambda (result)
                (futon-expensive-grant--message-outcome "Grant" result))))))))))

;;;###autoload
(defun futon-revoke-expensive ()
  "Revoke an agent's live expensive-model grants.  No password needed."
  (interactive)
  (futon-expensive-grant--get
   "/api/alpha/expensive-grants"
   (lambda (outcome)
     (if (eq (car outcome) :error)
         (futon-expensive-grant--message-outcome "Grant list" outcome)
       (let ((ids (futon-expensive-grant--live-grant-agent-ids (cdr outcome))))
         (if (null ids)
             (message "Revoke: no live grants")
           (let* ((inhibit-quit nil)     ; sentinel context: let C-g cancel
                  (agent-id (completing-read "Revoke expensive models from: " ids nil t))
                  (body (encode-coding-string
                         (json-encode `(("agent-id" . ,agent-id)))
                         'utf-8)))
             (futon-expensive-grant--post
              "/api/alpha/expensive-grants/revoke" body
              (lambda (result)
                (futon-expensive-grant--message-outcome "Revoke" result))))))))))

;;;###autoload
(defun futon-grant-revoke-all ()
  "Revoke every live expensive-model grant, after one confirmation.
Lists the agents holding a live grant, asks once, then POSTs one revoke
per agent.  No password needed.  A job already admitted keeps running;
the gate refuses the next one."
  (interactive)
  (futon-expensive-grant--get
   "/api/alpha/expensive-grants"
   (lambda (outcome)
     (if (eq (car outcome) :error)
         (futon-expensive-grant--message-outcome "Grant list" outcome)
       (let ((ids (futon-expensive-grant--live-grant-agent-ids (cdr outcome))))
         (cond
          ((null ids) (message "Revoke all: no live grants"))
          ((let ((inhibit-quit nil))     ; sentinel context: let C-g cancel
             (not (y-or-n-p (format "Revoke expensive models from %s? "
                                    (string-join ids ", ")))))
           (message "Revoke all: cancelled, nothing revoked"))
          (t
           (dolist (agent-id ids)
             (futon-expensive-grant--post
              "/api/alpha/expensive-grants/revoke"
              (encode-coding-string (json-encode `(("agent-id" . ,agent-id))) 'utf-8)
              (lambda (result)
                (futon-expensive-grant--message-outcome
                 (format "Revoke %s" agent-id) result)))))))))))

(provide 'futon-expensive-grant)
;;; futon-expensive-grant.el ends here
