;;; hazel-notice-pilot.el --- First Hazel structural editing trial -*- lexical-binding: t; -*-

(require 'json)
(require 'subr-x)
(require 'hazel-mode)
(require 'haz-transient)

(defgroup hazel-notice-pilot nil "Hazel Notice structural editing trial." :group 'tools)

(defcustom hazel-notice-pilot-room
  (expand-file-name "~/code/futon3c/holes/types/cascade-live/substrate3-notice.hz")
  "The Notice room. Rooms live in futon3c holes/types (Joe, 2026-12-22);
`hazel-notice-pilot-root' is the Hazel engine checkout only."
  :type 'file :group 'hazel-notice-pilot)

(defcustom hazel-notice-pilot-root (expand-file-name "~/hazel/")
  "Hazel checkout with the built CLI and the bundled Notice demo."
  :type 'directory)

(defconst hazel-notice-pilot--fill-code
  "fun expected -> fun observed -> if expected == observed then 0 else 1")

(defvar-local hazel-notice-pilot--state nil)
(defvar-local hazel-notice-pilot--log nil)
(defvar-local hazel-notice-pilot--job nil)
(defvar-local hazel-notice-pilot--notice nil)

(defvar-keymap hazel-notice-pilot-mode-map
  "n" #'hazel-notice-pilot-target
  "f" #'hazel-notice-pilot-fill
  "s" #'hazel-notice-pilot-try-stale
  "g" #'hazel-notice-pilot-reset
  "C-c C-m" #'haz-dispatch)
;; Also install this when reloading over a pre-hazel-mode pilot.
(keymap-set hazel-notice-pilot-mode-map "C-c C-f" #'hazel-notice-pilot-fill)

(haz-define-tuning notice-pilot
  :groups
  (("Notice pilot"
    ("g" "Refresh / reset" hazel-notice-pilot-reset)
    ("f" "Fill fixture hole" hazel-notice-pilot-fill)
    ("s" "Try stale fixture edit" hazel-notice-pilot-try-stale))))

(define-derived-mode hazel-notice-pilot-mode hazel-mode "Hazel Notice"
  "Read-only projection of the Hazel Notice fixture, with explicit edits."
  (setq-local truncate-lines nil
              haz-tunings '(notice-pilot)))

(defun hazel-notice-pilot-target ()
  "Jump to the pilot's known binding, not a Hazel structural cursor."
  (interactive)
  (goto-char (point-min))
  (when (re-search-forward "^let prediction_error = " nil t)
    (when (search-forward "¿" (line-end-position) t) (backward-char))))

(defun hazel-notice-pilot--draw ()
  (let ((inhibit-read-only t) (state hazel-notice-pilot--state))
    (hazel-mode-clear-projection)
    (erase-buffer)
    (insert (propertize "Hazel · Notice structural editing pilot\n" 'face 'bold)
            "C-c C-m: controls   q: quit\n"
            "Target: prediction_error (replace its right-hand side)\n\n")
    (when hazel-notice-pilot--notice
      (insert hazel-notice-pilot--notice "\n\n"))
    (when state
      (insert (format "Accepted state · revision %s\nValue: %s\nOpen holes: %s\n\n"
                      (plist-get state :revision) (plist-get state :value)
                      (if (eq (plist-get state :open_holes) t) "yes" "no")))
      (hazel-mode-insert-projection
       state (list (list "prediction_error" hazel-notice-pilot--fill-code "Notice fixture")))
      (insert "\n"))
    (hazel-notice-pilot-target)))

(defun hazel-notice-pilot--step (revision code)
  (list :op "step" :expected_revision revision :tool "update_definition"
        :args (list :path "prediction_error" :code code)))

(defun hazel-notice-pilot--projection (row)
  (let ((rev (plist-get row :revision)) (program (plist-get row :program))
        (value (plist-get row :value)) (holes (plist-get row :open_holes)))
    (unless (and (natnump rev) (stringp program) (stringp value)
                 (memq holes '(t :false)))
      (error "Missing Hazel projection: %S" row))
    (list :revision rev :program program :value value :open_holes holes
          :open (plist-get row :open))))

(defun hazel-notice-pilot--handle (kind step rows)
  (pcase kind
    ('reset
     (unless (and (= (length rows) 1)
                  (equal (plist-get (car rows) :status) "observed")
                  (eql (plist-get (car rows) :revision) 0))
       (error "Hazel did not observe revision 0: %S" rows))
     (setq hazel-notice-pilot--state (hazel-notice-pilot--projection (car rows))
           hazel-notice-pilot--log nil
           hazel-notice-pilot--notice "Observed the original fixture."))
    ((or 'fill 'stale)
     (let* ((n (length hazel-notice-pilot--log))
            (base (nth n rows)) (reply (nth (1+ n) rows))
            (after (nth (+ n 2) rows))
            (rev (plist-get hazel-notice-pilot--state :revision)))
       (unless (and (= (length rows) (+ n 3))
                    (equal (plist-get base :status) "observed")
                    (equal (hazel-notice-pilot--projection base) hazel-notice-pilot--state)
                    (equal (plist-get after :status) "snapshot"))
         (error "Hazel replay did not reproduce the displayed baseline; reset to start over"))
       (pcase (plist-get reply :status)
         ("accepted"
          (unless (and (eq kind 'fill) (eql (plist-get reply :revision) (1+ rev))
                       (equal (hazel-notice-pilot--projection reply)
                              (hazel-notice-pilot--projection after)))
            (error "Unexpected Hazel acceptance; not retaining candidate"))
          (setq hazel-notice-pilot--state (hazel-notice-pilot--projection after)
                hazel-notice-pilot--log (append hazel-notice-pilot--log (list step))
                hazel-notice-pilot--notice "Hazel accepted the fill."))
         ("refused"
          (unless (and (eql (plist-get reply :revision) rev)
                       (equal (hazel-notice-pilot--projection after) hazel-notice-pilot--state))
            (error "Could not verify that Hazel left the state unchanged"))
          (setq hazel-notice-pilot--notice
                (format "Hazel refused%s: %s — %s\nSnapshot confirms revision %d is unchanged."
                        (if (eq kind 'stale) " the stale edit" " the fill")
                        (plist-get reply :code) (plist-get reply :message) rev)))
         (_ (error "Unexpected reply from Hazel: %S" reply)))))))

(defun hazel-notice-pilot--run (kind &optional step)
  (when hazel-notice-pilot--job (user-error "A Hazel request is already running"))
  (let* ((default-directory (file-name-as-directory (expand-file-name hazel-notice-pilot-root)))
         (view (current-buffer))
         (ops (if step (append hazel-notice-pilot--log
                               (list '(:op "observe") step '(:op "snapshot")))
                '((:op "observe"))))
         (input (concat (mapconcat #'json-serialize ops "\n") "\n"))
         (output (generate-new-buffer " *Hazel Notice output*"))
         proc)
    (condition-case err
        (progn
          (setq proc
                (make-process
                 :name "hazel-notice" :buffer output :connection-type 'pipe
                 :coding 'utf-8-unix :noquery t
                 :command (list (expand-file-name "hazel" default-directory)
                                "--built" "headless-session" hazel-notice-pilot-room "-")
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal failed))
                     (unwind-protect
                         (when (buffer-live-p view)
                           (with-current-buffer view
                             (when (eq hazel-notice-pilot--job process)
                               (setq hazel-notice-pilot--job nil)
                               (condition-case failure
                                   (if (and (eq (process-status process) 'exit)
                                            (zerop (process-exit-status process)))
                                       (hazel-notice-pilot--handle
                                        kind step (with-current-buffer output (hazel-mode--read-rows)))
                                     (error "CLI exit %s: %s" (process-exit-status process)
                                            (with-current-buffer output (string-trim (buffer-string)))))
                                 (error (setq hazel-notice-pilot--notice
                                              (format "Hazel request failed: %s (displayed state retained)"
                                                      (error-message-string failure)))))
                               (hazel-notice-pilot--draw))))
                       (when (buffer-live-p output) (kill-buffer output)))))))
          (setq hazel-notice-pilot--job proc
                hazel-notice-pilot--notice "Waiting for Hazel…")
          (hazel-notice-pilot--draw)
          (process-send-string proc input)
          (process-send-eof proc))
      (error
       (setq hazel-notice-pilot--job nil)
       (when (and proc (process-live-p proc)) (delete-process proc))
       (when (buffer-live-p output) (kill-buffer output))
       (setq hazel-notice-pilot--notice (error-message-string err))
       (hazel-notice-pilot--draw)))))

(defun hazel-notice-pilot-reset ()
  "Observe a fresh copy of Notice; discard the edit only on success."
  (interactive)
  (hazel-notice-pilot--run 'reset))

(defun hazel-notice-pilot-fill ()
  "Ask Hazel to fill the known Notice hole from the displayed revision."
  (interactive)
  (unless (eq (plist-get hazel-notice-pilot--state :open_holes) t)
    (user-error "No displayed open hole to fill (g resets the pilot)"))
  (hazel-notice-pilot--run
   'fill (hazel-notice-pilot--step (plist-get hazel-notice-pilot--state :revision)
                                  hazel-notice-pilot--fill-code)))

(defun hazel-notice-pilot-try-stale ()
  "Try an alternate edit using revision 0, after a fill was accepted."
  (interactive)
  (unless hazel-notice-pilot--log (user-error "Fill the hole first with f"))
  (hazel-notice-pilot--run 'stale (hazel-notice-pilot--step 0 "0")))

;;;###autoload
(defun hazel-notice-pilot ()
  "Open the disposable Notice pilot without writing to the Hazel fixture."
  (interactive)
  (let ((buffer (get-buffer-create "*Hazel Notice*")))
    (with-current-buffer buffer
      (cond
       ((not (derived-mode-p 'hazel-notice-pilot-mode)) (hazel-notice-pilot-mode))
       ;; Older pilot buffers predate the tuning and the shared font-lock
       ;; and query surface.  The tuning membership is the migration marker
       ;; now that the room no longer sets the hazel-mode command variables.
       ((and (not hazel-notice-pilot--job)
             (or (not (memq 'notice-pilot haz-tunings))
                 (not (eq (car font-lock-defaults) 'hazel-mode--font-lock))))
        (let ((state hazel-notice-pilot--state) (log hazel-notice-pilot--log)
              (notice hazel-notice-pilot--notice))
          (hazel-notice-pilot-mode)
          (setq hazel-notice-pilot--state state hazel-notice-pilot--log log
                hazel-notice-pilot--notice notice)
          (hazel-notice-pilot--draw))))
      (unless (or hazel-notice-pilot--state hazel-notice-pilot--job)
        (hazel-notice-pilot-reset)))
    (pop-to-buffer buffer)))

(provide 'hazel-notice-pilot)
;;; hazel-notice-pilot.el ends here
