;;; hazel-commons-review.el --- Review the synthetic Commons Release fixture -*- lexical-binding: t; -*-

(require 'button)
(require 'hazel-mode)
(require 'haz-transient)

(defcustom hazel-commons-review-hazel-root (expand-file-name "~/hazel/")
  "Checkout containing the built Hazel CLI."
  :type 'directory :group 'hazel)

(defconst hazel-commons-review--directory
  (expand-file-name "../holes/excursions/right-action-combiners/commons-release/"
                    (file-name-directory (or load-file-name buffer-file-name))))
(defconst hazel-commons-review--source
  (expand-file-name "commons-release.hz" hazel-commons-review--directory))
(defconst hazel-commons-review--variants
  '((permit "Permit only" "fill.ndjson")
    (bypass "Always true" "always-true.ndjson")))
(defconst hazel-commons-review--panel "*Hazel Commons Review*")
(defconst hazel-commons-review--program "*Hazel Commons Program*")

(defvar-local hazel-commons-review--variant 'permit)
(defvar-local hazel-commons-review--job nil)
(defvar-local hazel-commons-review--rows nil)
(defvar-local hazel-commons-review--replayed nil)
(defvar-local hazel-commons-review--error nil)

(defun hazel-commons-review-source-p ()
  "Whether this is the known Commons Release source file."
  (and buffer-file-name (equal (file-name-nondirectory buffer-file-name) "commons-release.hz")
       (file-equal-p buffer-file-name hazel-commons-review--source)))

(defun hazel-commons-review--log (&optional variant)
  (expand-file-name (nth 2 (assq (or variant hazel-commons-review--variant)
                                 hazel-commons-review--variants))
                    hazel-commons-review--directory))

(defun hazel-commons-review--projection (row)
  (mapcar (lambda (key) (plist-get row key)) '(:revision :program :value :open_holes :open)))

(defun hazel-commons-review--check (rows)
  (pcase-let ((`(,base ,step ,snapshot) rows))
    (unless (and (= (length rows) 3)
                 (equal (mapcar (lambda (row) (plist-get row :status)) rows)
                        '("looked" "accepted" "snapshot"))
                 (equal (mapcar (lambda (row) (plist-get row :revision)) rows) '(0 1 1))
                 (cl-every (lambda (row) (and (stringp (plist-get row :program))
                                             (stringp (plist-get row :value))
                                             (memq (plist-get row :open_holes) '(t :false))
                                             (vectorp (plist-get row :open)))) rows)
                 (equal (hazel-commons-review--projection step)
                        (hazel-commons-review--projection snapshot)))
      (error "Expected looked r0, accepted r1 and matching snapshot r1; got %S"
             (mapcar (lambda (row) (or (plist-get row :code) (plist-get row :status))) rows)))
    (list base snapshot)))

(defun hazel-commons-review--outcomes (value)
  "Read the exact tuple display used by this fixture, or return nil."
  (let ((pair "(case_name=\"\\([a-z-]+\\)\", outcome=\"\\([a-z-]+\\)\")")
        (pos 1) pairs)
    (when (string-prefix-p "[" value)
      (while (and (string-match pair value pos) (= (match-beginning 0) pos))
        (push (cons (match-string 1 value) (match-string 2 value)) pairs)
        (setq pos (match-end 0))
        (when (string-prefix-p ", " (substring value pos)) (cl-incf pos 2)))
      (when (and pairs (equal (substring value pos) "]")) (nreverse pairs)))))

(defvar-keymap hazel-commons-review-panel-mode-map
  "v" #'hazel-commons-review-toggle
  "g" #'hazel-commons-review-rerun
  "l" #'hazel-commons-review-open-log)

(define-derived-mode hazel-commons-review-panel-mode special-mode "Commons Review"
  "Inspect synthetic Commons Release cases and replay controls."
  (setq-local truncate-lines nil))

;; Until P4 retires hazel-menu, its "h" HUD verb and this tuning's "h"
;; coexist: hazel-menu reads the same predicate, so they never disagree.
(haz-define-tuning commons-source
  :groups
  (("Commons Release"
    ("h" "Open Commons review HUD" hazel-commons-review
     :if hazel-commons-review-source-p))))

(haz-define-tuning commons-review
  :groups
  (("Commons Release"
    ("g" "Refresh / rerun" hazel-commons-review-rerun)
    ("v" "Baseline / recorded replay" hazel-commons-review-toggle))))

(defvar-keymap hazel-commons-review-program-mode-map
  "C-c C-m" #'haz-dispatch)

(define-derived-mode hazel-commons-review-program-mode hazel-mode "Commons Program"
  "Show the selected Commons Release projection."
  (setq-local haz-tunings '(commons-review)))

(defun hazel-commons-review--maybe-enable-source-tuning ()
  "Enable the commons-source tuning on the Commons Release source file."
  (when (hazel-commons-review-source-p)
    (setq-local haz-tunings (cons 'commons-source haz-tunings))))

(add-hook 'hazel-mode-hook #'hazel-commons-review--maybe-enable-source-tuning)

(defun hazel-commons-review--button (label action)
  (insert-text-button label 'follow-link t 'action (lambda (_) (funcall action))))

(defun hazel-commons-review--draw ()
  "Draw from the sidebar buffer's current run."
  (let* ((inhibit-read-only t)
         (base (car hazel-commons-review--rows))
         (after (cadr hazel-commons-review--rows))
         (replayed hazel-commons-review--replayed)
         (row (if replayed after base))
         (variant hazel-commons-review--variant))
    (erase-buffer)
    (insert (propertize "Commons Release\n" 'face 'bold)
            "Synthetic exercise · no release authority\n\n")
    (dolist (entry hazel-commons-review--variants)
      (pcase-let ((`(,key ,label ,_) entry))
        (if (eq key variant)
            (insert (propertize (concat "[" label "]") 'face 'bold))
          (hazel-commons-review--button label (lambda () (hazel-commons-review--run key))))
        (insert "   ")))
    (insert "\n")
    (hazel-commons-review--button (file-name-nondirectory (hazel-commons-review--log))
                                  #'hazel-commons-review-open-log)
    (insert "  ·  look → fill → snapshot\n\n")
    (cond
     (hazel-commons-review--job (insert "Running Hazel…\n"))
     (hazel-commons-review--error (insert "Replay not available: " hazel-commons-review--error "\n"))
     (row
      (insert (format "Program pane: %s r%d\n" (if replayed "Replay" "Baseline") (plist-get row :revision)))
      (hazel-commons-review--button (if replayed "Show baseline" "Show replay")
                                    #'hazel-commons-review-toggle)
      (insert (format "  (v)\nOpen holes: %s\n"
                      (if (eq t (plist-get row :open_holes)) "yes" "no")))
      (dolist (name (append (plist-get row :open) nil)) (insert "  " name "\n"))
      (insert (propertize "\nReplay outcomes · r1\n" 'face 'bold))
      (let* ((value (plist-get after :value)) (cases (hazel-commons-review--outcomes value)))
        (if cases
            (dolist (case cases)
              (insert (propertize (car case) 'face 'font-lock-variable-name-face)
                      "  →  " (cdr case) "\n"))
          (insert value "\n")))))
    (insert "\ng  Rerun · l  Inspect log · q  Hide sidebar\n"
            "Replay is disposable; no source or log is rewritten.\n")
    (goto-char (point-min))
    (with-current-buffer (get-buffer-create hazel-commons-review--program)
      (unless (eq major-mode 'hazel-commons-review-program-mode)
        (hazel-commons-review-program-mode))
      (hazel-mode-clear-projection)
      (erase-buffer)
      (if row
          (progn
            (insert (format "Commons Release · %s r%d\nC-c C-m: controls\n\n"
                            (if replayed "replay" "baseline") (plist-get row :revision)))
            (hazel-mode-insert-projection row))
        (insert "No projection available. See the Commons Review sidebar.\n"))
      (goto-char (point-min)))))

(defun hazel-commons-review--panel ()
  (let ((panel (get-buffer-create hazel-commons-review--panel)))
    (with-current-buffer panel
      (unless (eq major-mode 'hazel-commons-review-panel-mode)
        (hazel-commons-review-panel-mode)))
    panel))

(defun hazel-commons-review--run (variant)
  (with-current-buffer (hazel-commons-review--panel)
    (when hazel-commons-review--job (user-error "A Commons replay is already running"))
    (let* ((panel (current-buffer))
           (default-directory (file-name-as-directory hazel-commons-review-hazel-root))
           (log (hazel-commons-review--log variant))
           (output (generate-new-buffer " *Hazel Commons replay*")))
      (setq hazel-commons-review--variant variant
            hazel-commons-review--rows nil hazel-commons-review--error nil)
      (condition-case err
          (setq hazel-commons-review--job
                (make-process
                 :name "hazel-commons-review" :buffer output :connection-type 'pipe
                 :coding 'utf-8-unix :noquery t
                 :command (list (expand-file-name "hazel" default-directory) "--built" "headless-session"
                                hazel-commons-review--source log)
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal failed))
                     (unwind-protect
                         (when (buffer-live-p panel)
                           (with-current-buffer panel
                             (when (eq process hazel-commons-review--job)
                               (setq hazel-commons-review--job nil)
                               (condition-case failure
                                   (progn
                                     (unless (and (eq (process-status process) 'exit)
                                                  (zerop (process-exit-status process)))
                                       (error "Hazel exited %s" (process-exit-status process)))
                                     (setq hazel-commons-review--rows
                                           (hazel-commons-review--check
                                            (with-current-buffer output (hazel-mode--read-rows)))))
                                 (error (setq hazel-commons-review--error (error-message-string failure))))
                               (hazel-commons-review--draw))))
                       (kill-buffer output))))))
        (error (kill-buffer output)
               (setq hazel-commons-review--error (error-message-string err))))
      (hazel-commons-review--draw))))

(defun hazel-commons-review-toggle ()
  "Switch the program pane between the observed baseline and replay snapshot."
  (interactive)
  (with-current-buffer (hazel-commons-review--panel)
    (unless hazel-commons-review--rows (user-error "No completed Commons replay"))
    (setq hazel-commons-review--replayed (not hazel-commons-review--replayed))
    (hazel-commons-review--draw)))

(defun hazel-commons-review-open-log ()
  "Open the selected fixture log read-only, without replacing either review pane."
  (interactive)
  (let* ((log (with-current-buffer (hazel-commons-review--panel) (hazel-commons-review--log)))
         (buffer (find-file-noselect log)))
    (with-current-buffer buffer (read-only-mode 1))
    (select-window (display-buffer-in-side-window buffer '((side . bottom) (window-height . 0.24))))))

(defun hazel-commons-review-rerun ()
  "Rerun the selected log against the saved Commons Release source."
  (interactive)
  (with-current-buffer (hazel-commons-review--panel)
    (hazel-commons-review--run hazel-commons-review--variant)))

;;;###autoload
(defun hazel-commons-review ()
  "Open the two-pane Commons Release review using the saved synthetic fixture."
  (interactive)
  (let* ((panel (hazel-commons-review--panel))
         (main (if (window-parameter (selected-window) 'window-side)
                   (window-main-window)
                 (selected-window))))
    (with-current-buffer panel
      (if (zerop (buffer-size)) (hazel-commons-review-rerun) (hazel-commons-review--draw)))
    (set-window-buffer main (get-buffer hazel-commons-review--program))
    (display-buffer-in-side-window panel '((side . right) (slot . 24) (window-width . 0.40)))
    (select-window main)))

(provide 'hazel-commons-review)
;;; hazel-commons-review.el ends here
