;;; hazel-wm-room.el --- Inspect a Cascade Live WM limit room -*- lexical-binding: t; -*-

(require 'button)
(require 'browse-url)
(require 'hazel-mode)
(require 'haz-transient)

(defcustom hazel-wm-room-root (expand-file-name "~/storage/cascade-live/")
  "Root of the Cascade Live metadata and checked-in room artifacts."
  :type 'directory :group 'hazel)
(defcustom hazel-wm-room-hazel-root (expand-file-name "~/hazel/")
  "Checkout containing the built Hazel CLI."
  :type 'directory :group 'hazel)
(defconst hazel-wm-room--id "scan-more-than-one-key")
(defconst hazel-wm-room--program "*Hazel WM Program*")
(defconst hazel-wm-room--panel "*Hazel WM Room*")
(defvar-local hazel-wm-room--job nil)
(defvar-local hazel-wm-room--data nil)
(defvar-local hazel-wm-room--view 'baseline)

(defface hazel-wm-room-open-face
  '((((background light)) :background "#fcebf2" :extend t :weight bold)
    (((background dark)) :background "#3a2531" :extend t :weight bold))
  "Band for the historical room's open-hole baseline." :group 'hazel)
(defface hazel-wm-room-context-face
  '((((background light)) :background "#e5eafb" :extend t :weight bold)
    (((background dark)) :background "#252d46" :extend t :weight bold))
  "Band for recorded Cascade Live context." :group 'hazel)

(defconst hazel-wm-room--control-hint
  "C-;: room controls   C-c C-m: terminal fallback")

(defvar-keymap hazel-wm-room-panel-mode-map
  "g" #'hazel-wm-room-refresh
  "C-c C-m" #'haz-dispatch "C-c C-q" #'hazel-mode-query
  "TAB" #'forward-button "<backtab>" #'backward-button "RET" #'push-button)

(haz-define-tuning wm-room
  :groups
  (("WM room"
    ("g" "Refresh / rerun" hazel-wm-room-refresh)
    ("v" "Baseline / recorded replay" hazel-wm-room-toggle-view))))

(defun hazel-wm-room--setup-controls ()
  (setq-local haz-tunings '(wm-room)))

(define-derived-mode hazel-wm-room-panel-mode special-mode "Hazel WM Review"
  "Display WM page metadata and jump to holes in the program pane."
  (hazel-wm-room--setup-controls))

(defvar-keymap hazel-wm-room-program-mode-map
  "g" #'hazel-wm-room-refresh
  "C-c C-m" #'haz-dispatch)

;; Also migrate the keymaps in an already-running Emacs.  Do not rebind
;; another room's `v', or attach controller keys to the global map.
(dolist (map (list hazel-wm-room-panel-mode-map hazel-wm-room-program-mode-map))
  (keymap-unset map "v" t)
  (keymap-set map "C-;" #'hazel-wm-room-controls))

(declare-function hazel-wm-room-hydra/body "hazel-wm-room")

(defun hazel-wm-room-controls ()
  "Open the WM room's Hydra, falling back to the contextual Transient."
  (interactive)
  (unless (derived-mode-p 'hazel-wm-room-panel-mode 'hazel-wm-room-program-mode)
    (user-error "Open the War Machine room before using its controls"))
  (if (or (fboundp 'hazel-wm-room-hydra/body) (require 'hydra nil t))
      (progn
        (unless (fboundp 'hazel-wm-room-hydra/body)
          (eval '(defhydra hazel-wm-room-hydra (:hint nil :color blue)
                   "\nWar Machine room   _v_ baseline / replay   _g_ rerun   _q_ quit\n"
                   ("v" hazel-wm-room-toggle-view)
                   ("g" hazel-wm-room-refresh)
                   ("q" nil))))
        (hazel-wm-room-hydra/body))
    (call-interactively #'haz-dispatch)))

(define-derived-mode hazel-wm-room-program-mode hazel-mode "Hazel WM"
  "Show the printed WM room without editing it."
  (hazel-wm-room--setup-controls))

(defun hazel-wm-room--json (file)
  (json-parse-string (decode-coding-string (hazel-mode--file-bytes file) 'utf-8-unix)
                     :object-type 'plist :array-type 'list :false-object :false))

(defun hazel-wm-room--context ()
  (let* ((registry (expand-file-name "wm-joins/open-limits.json" hazel-wm-room-root))
         (index (hazel-wm-room--json (expand-file-name "rooms.json" hazel-wm-room-root)))
         (entry (seq-find (lambda (x) (equal (plist-get x :id) hazel-wm-room--id))
                          (plist-get index :rooms)))
         (limit (seq-find (lambda (x) (equal (plist-get x :id) hazel-wm-room--id))
                          (plist-get (hazel-wm-room--json registry) :limits)))
         (dir (expand-file-name (concat "wm-limits/" hazel-wm-room--id "/") hazel-wm-room-root))
         (manifest (hazel-wm-room--json (expand-file-name "manifest.json" dir))))
    (unless (and entry limit
                 (equal (plist-get manifest :id) hazel-wm-room--id)
                 (equal (expand-file-name (plist-get entry :room)) (directory-file-name dir))
                 (equal (file-name-as-directory (expand-file-name (plist-get limit :room))) dir)
                 (equal (plist-get entry :anchor) (plist-get manifest :page_anchor)))
      (error "WM index, page row, and manifest do not agree"))
    (list :dir dir :registry registry :limit limit :manifest manifest)))

(defun hazel-wm-room--jump (name)
  "Select the program pane and visit the exact named hole NAME."
  (let ((buffer (get-buffer hazel-wm-room--program)) position)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (unless (re-search-forward (concat "^let " (regexp-quote name) " = \\(¿\\)") nil t)
          (user-error "No projected hole named %s" name))
        (setq position (match-beginning 1))))
    (if-let* ((window (get-buffer-window buffer (selected-frame))))
        (select-window window)
      (pop-to-buffer buffer))
    (goto-char position)))

(defun hazel-wm-room--file-link (label file)
  (insert-text-button label 'follow-link t 'action (lambda (_) (find-file-read-only file))))

(defun hazel-wm-room--draw (&optional failure)
  (let* ((data hazel-wm-room--data) (view hazel-wm-room--view)
         (row (plist-get data (if (eq view 'baseline) :baseline :replayed)))
         (limit (plist-get data :limit)) (manifest (plist-get data :manifest))
         (dir (plist-get data :dir)) (inhibit-read-only t))
    (setq hazel-mode--observation row)
    (with-current-buffer (get-buffer-create hazel-wm-room--program)
      (unless (eq major-mode 'hazel-wm-room-program-mode) (hazel-wm-room-program-mode))
      (hazel-mode-clear-projection)
      (erase-buffer)
      (setq header-line-format (concat "WM · " hazel-wm-room--control-hint))
      (if row (hazel-mode-insert-projection row) (insert "No Hazel result yet; see the review pane.\n"))
      (goto-char (point-min)))
    (erase-buffer)
    (insert (propertize "War Machine · Scan more than one key\n" 'face 'hazel-wm-room-context-face)
            hazel-wm-room--control-hint "\n"
            "In controls: v switches baseline / replay.   TAB/RET: links\n\n")
    (cond
     (failure (insert "Room unavailable: " failure "\n"))
     ((not row) (insert "Running the saved room replay…\n"))
     (t
      (let ((anchor (plist-get manifest :page_anchor))
            (holes (append (plist-get row :open) nil))
            (baseline (eq view 'baseline)))
        (insert (propertize
                 (format "%s · revision %d · %s\n"
                         (if baseline "Baseline before replay" "After recorded replay")
                         (plist-get row :revision)
                         (if (eq (plist-get row :open_holes) t) "open holes" "no open holes"))
                 'face (if baseline 'hazel-wm-room-open-face 'hazel-wm-room-context-face)))
        (dolist (name holes)
          (let* ((spec (seq-find (lambda (x) (equal (plist-get x :id) name)) (plist-get manifest :holes)))
                 (short (string-remove-prefix "scan_more_than_one_key_" name)))
            (insert "  ")
            (insert-text-button short 'follow-link t 'help-echo name 'action (lambda (_) (hazel-wm-room--jump name)))
            (when spec
              (insert " · " (plist-get spec :kind)
                      (if (eq (plist-get spec :evidence_required) t) " (evidence required)" "")))
            (insert "\n")))
        (when (and (not baseline) (string-match "\\`(\"\\([^\"]+\\)\"" (plist-get row :value)))
          (insert "Hazel's replay result: " (match-string 1 (plist-get row :value)) "\n"))
        (insert "\n" (propertize "Cascade Live page context\n" 'face 'hazel-wm-room-context-face)
                "Stage: " (plist-get limit :at) "\n"
                "Recorded standing: " (if (plist-get limit :closed-by) "closed" "open") "\n"
                (plist-get limit :line) "\n"
                "Still left: " (plist-get limit :left) "\n\n")
        (insert-text-button "Cascade Live page row" 'follow-link t
                            'action (lambda (_) (browse-url (concat "https://zone.hyperreal.enterprises/wip/cascade-live.html#" anchor))))
        (insert "  ·  ")
        (hazel-wm-room--file-link "Page metadata" (plist-get data :registry))
        (insert "\n")
        (hazel-wm-room--file-link "Room manifest" (expand-file-name "manifest.json" dir))
        (insert "  ·  ")
        (hazel-wm-room--file-link "Decision" (expand-file-name "decision.md" dir))
        (insert "  ·  ")
        (hazel-wm-room--file-link "Recorded ops" (expand-file-name "ops.ndjson" dir))
        (insert "\n\nRead-only replay; no room or registry files are changed.\n"))))
    (goto-char (point-min))))

(defun hazel-wm-room--finish (data rows)
  (let ((first (car rows)) (last (car (last rows))))
    (unless (and (equal (plist-get first :status) "looked") (eql (plist-get first :revision) 0)
                 (equal (plist-get last :status) "looked")
                 (> (plist-get last :revision) 0)
                 (= (length rows) (+ 2 (plist-get last :revision)))
                 (cl-every (lambda (row) (equal (plist-get row :status) "accepted")) (butlast (cdr rows))))
      (error "Recorded replay did not produce a baseline, accepted steps and a final observation"))
    (setq hazel-wm-room--data (append data (list :baseline first :replayed last)))
    (hazel-wm-room--draw)))

(defun hazel-wm-room--panel-buffer ()
  (let ((panel (get-buffer-create hazel-wm-room--panel)))
    (with-current-buffer panel
      (unless (eq major-mode 'hazel-wm-room-panel-mode) (hazel-wm-room-panel-mode)))
    panel))

(defun hazel-wm-room-refresh ()
  "Replay the saved room into an ephemeral process, without saving changes."
  (interactive)
  (with-current-buffer (hazel-wm-room--panel-buffer)
    (when hazel-wm-room--job (user-error "WM replay is already running"))
    (let* ((panel (current-buffer)) (default-directory hazel-wm-room-hazel-root)
           (output (generate-new-buffer " *Hazel WM replay*")))
      (setq hazel-wm-room--data nil hazel-wm-room--view 'baseline)
      (hazel-wm-room--draw)
      (condition-case err
          (let* ((data (hazel-wm-room--context)) (dir (plist-get data :dir)))
            (setq hazel-wm-room--job
                  (make-process
                   :name "hazel-wm-room" :buffer output :connection-type 'pipe :noquery t
                   :coding 'utf-8-unix
                   :command (list (expand-file-name "hazel" default-directory) "--built" "headless-session"
                                  (expand-file-name "room.hz" dir) (expand-file-name "ops.ndjson" dir))
                   :sentinel
                   (lambda (process _event)
                     (when (memq (process-status process) '(exit signal failed))
                       (unwind-protect
                           (when (buffer-live-p panel)
                             (with-current-buffer panel
                               (when (eq process hazel-wm-room--job)
                                 (setq hazel-wm-room--job nil)
                                 (condition-case failure
                                     (progn
                                       (unless (and (eq (process-status process) 'exit)
                                                    (zerop (process-exit-status process)))
                                         (error "Hazel exited %s" (process-exit-status process)))
                                       (hazel-wm-room--finish data (with-current-buffer output (hazel-mode--read-rows))))
                                   (error (hazel-wm-room--draw (error-message-string failure)))))))
                         (kill-buffer output)))))))
        (error (kill-buffer output) (hazel-wm-room--draw (error-message-string err)))))))

(defun hazel-wm-room-toggle-view ()
  "Toggle between the hole-bearing source baseline and the recorded replay."
  (interactive)
  (with-current-buffer (hazel-wm-room--panel-buffer)
    (unless hazel-wm-room--data (user-error "No reviewed WM replay yet"))
    (setq hazel-wm-room--view (if (eq hazel-wm-room--view 'baseline) 'replayed 'baseline))
    (hazel-wm-room--draw)))

(defun hazel-wm-room--prepare ()
  "Prepare room without selecting a window."
  (let ((panel (hazel-wm-room--panel-buffer)))
    (with-current-buffer panel
      (cond
       ((zerop (buffer-size)) (hazel-wm-room-refresh))
       ((and hazel-wm-room--data (not hazel-wm-room--job)
             (not (save-excursion (goto-char (point-min)) (forward-line 1)
                                  (looking-at (regexp-quote hazel-wm-room--control-hint)))))
        (hazel-wm-room--draw))))
    panel))

;;;###autoload
(defun hazel-wm-room ()
  "Open one real WM-limit room in Hazel mode with its page metadata."
  (interactive)
  (let* ((panel (hazel-wm-room--prepare))
         (program (get-buffer hazel-wm-room--program))
         (main (or (get-buffer-window program (selected-frame))
                   (seq-find (lambda (w) (not (window-parameter w 'window-side))) (window-list)))))
    (set-window-buffer main program)
    (display-buffer-in-side-window panel '((side . right) (slot . 23) (window-width . 0.43)))
    (select-window main)))

(provide 'hazel-wm-room)
;;; hazel-wm-room.el ends here
