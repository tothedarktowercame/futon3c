;;; circus-trace.el --- One compilation per operator turn -*- lexical-binding: t; -*-

;; M-winged-serpent, circus-trace packet T2 (Joe 2027-01-01): gather and
;; reason about end-to-end per-turn traces "captured in a circus-trace
;; mode (e.g. we could use compilation-history like we do with the War
;; Machine)".
;;
;; When `circus-trace-mode' is on, the Circus modeline poll
;; (`circus-modeline-after-poll-hook') hands each NEW operator turn id to
;; `compilation-start' of scripts/circus_trace_turn.py, so the
;; compilation-history DB records one compilation per turn — duration
;; from the trace follow, exit code 0 = settled clean, 1 = settled with a
;; failed span, 2 = timed out — exactly as the WM's clicks are recorded
;; (futon2/emacs/wm-qualified-click.el).  The compilation buffer is
;; renamed to *circus-trace: turn-XXXX* and never pops a window.
;;
;; The mode REFUSES to turn on when compilation-history-mode is off (as
;; `wm-qualified-click-ready-p' gates a click): without it the run would
;; leave no row.  It does not turn compilation-history-mode on silently.
;;
;; Never blocks Joe's Emacs: all HTTP stays inside circus-modeline's
;; existing asynchronous poll; this file only reacts to its result.

(require 'compile)

;; compilation-history is a straight package in Joe's Emacs; declared
;; here so this file byte-compiles without it on the load path.
(defvar compilation-history-mode)
(defvar compilation-history-db-file)
;; Defined by the define-minor-mode below; referenced by --on-poll first.
(defvar circus-trace-mode)

(defgroup circus-trace nil
  "One compilation-history compilation per operator turn."
  :group 'tools)

(defcustom circus-trace-script
  "/home/joe/code/futon3c/scripts/circus_trace_turn.py"
  "The turn-following script; one compilation per operator turn."
  :type 'file
  :group 'circus-trace)

(defcustom circus-trace-repo-root "/home/joe/code/futon3c"
  "Working directory of the trace compilation (its compilation-directory)."
  :type 'directory
  :group 'circus-trace)

(defcustom circus-trace-timeout-s 900
  "Hard cap on one turn's follow; the script exits 2 past it."
  :type 'integer
  :group 'circus-trace)

(defcustom circus-trace-max-concurrent 4
  "Most concurrent trace processes; turns beyond it are skipped and logged."
  :type 'integer
  :group 'circus-trace)

(defvar circus-trace--traced (make-hash-table :test #'equal)
  "Turn ids already handled this Emacs session: t = traced, `skipped' =
dropped at the concurrency bound.")

(defvar circus-trace--running 0
  "Trace compilations currently in flight.")

(defun circus-trace--ready-p ()
  "Return non-nil when compilation history can record a turn's trace."
  (and (bound-and-true-p compilation-history-mode)
       (boundp 'compilation-history-db-file)
       (file-writable-p compilation-history-db-file)))

(defun circus-trace--start (turn-id)
  "Start the trace compilation for TURN-ID; return its buffer.
No window pops.  compilation-history-mode names and records the buffer
first; the rename afterwards only changes what Joe sees."
  (let* ((default-directory circus-trace-repo-root)
         (command (format "python3 %s %s --timeout-s %d"
                          (shell-quote-argument circus-trace-script)
                          (shell-quote-argument turn-id)
                          circus-trace-timeout-s))
         (display-buffer-overriding-action '(display-buffer-no-window . nil))
         (buffer (compilation-start command)))
    (setq circus-trace--running (1+ circus-trace--running))
    (with-current-buffer buffer
      (rename-buffer (generate-new-buffer-name
                      (format "*circus-trace: %s*" turn-id)))
      (add-hook 'compilation-finish-functions
                (lambda (_buf _msg)
                  (setq circus-trace--running
                        (max 0 (1- circus-trace--running))))
                nil t))
    buffer))

(defun circus-trace--on-poll (data)
  "Maybe start a trace for DATA's latest operator turn.
Called from `circus-modeline-after-poll-hook' after each successful
poll; must be fast and never block."
  (when (and circus-trace-mode (circus-trace--ready-p))
    (when-let* ((turn (alist-get 'turn data))
                (id (alist-get 'id turn))
                ((stringp id))
                ((not (gethash id circus-trace--traced))))
      (if (>= circus-trace--running circus-trace-max-concurrent)
          (progn
            (puthash id 'skipped circus-trace--traced)
            (message "circus-trace: %s skipped (%d traces running)"
                     id circus-trace--running))
        (puthash id t circus-trace--traced)
        (circus-trace--start id)))))

;;;###autoload
(define-minor-mode circus-trace-mode
  "Trace each new operator turn as one compilation-history compilation.

The Circus poll starts scripts/circus_trace_turn.py for every operator
turn id not already traced this session, so the history DB records the
turn's end-to-end duration and exit code (0 clean, 1 a failed span,
2 timeout).  Requires `compilation-history-mode': the mode refuses to
turn on without it."
  :global t
  :lighter " CircusTrace"
  (if circus-trace-mode
      (if (circus-trace--ready-p)
          (add-hook 'circus-modeline-after-poll-hook #'circus-trace--on-poll)
        (setq circus-trace-mode nil)
        (user-error "circus-trace-mode needs compilation-history-mode on (and a writable compilation-history-db-file); not starting"))
    (remove-hook 'circus-modeline-after-poll-hook #'circus-trace--on-poll)))

(provide 'circus-trace)
;;; circus-trace.el ends here
