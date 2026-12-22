;;; hazel-cascade-review.el --- Review one pinned Cascade Live room -*- lexical-binding: t; -*-

(require 'button)
(require 'cl-lib)
(require 'hazel-notice-pilot)
(require 'haz-transient)

(defconst hazel-cascade-review--room
  ;; WM rooms live in futon2 (Joe, 2026-12-22); the Hazel root is the engine only.
  "/home/joe/code/futon2/holes/types/wm/wm-aligned-build-current-v1.hz")
(defconst hazel-cascade-review--room-sha256
  "3fb821feec911f383f5e5a49eb07da548764672a308521d37fe19af10c5cad2e")
(defconst hazel-cascade-review--event
  "wm-hazel-transition-2026-12-16T214428Z-d83fcaf6")
(defconst hazel-cascade-review--registry-dir
  (expand-file-name "~/code/futon4/holes/missions/M-formal-cascade-live/"))

(defvar-local hazel-cascade-review--job nil)
(defvar-keymap hazel-cascade-review-mode-map
  "g" #'hazel-cascade-review-refresh
  "C-c C-m" #'haz-dispatch)

(haz-define-tuning cascade-review
  :groups
  (("Cascade review"
    ("g" "Refresh" hazel-cascade-review-refresh))))

(define-derived-mode hazel-cascade-review-mode hazel-mode "Hazel Cascade Review"
  "Read-only review of one pinned Hazel manifest and its registry transition."
  (setq-local haz-tunings '(cascade-review)))

(defun hazel-cascade-review--transition (ledger)
  (with-temp-buffer
    (insert-file-contents ledger)
    (goto-char (point-min))
    (unless (search-forward (concat "\"" hazel-cascade-review--event "\"") nil t)
      (error "Pinned transition missing from registry ledger"))
    (let* ((entry (json-parse-string
                   (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                   :object-type 'plist))
           (receipt (plist-get entry :path)))
      (unless (and (equal (plist-get entry :event_id) hazel-cascade-review--event)
                   (equal (plist-get entry :kind) "holder-transition")
                   (equal (plist-get entry :holder_id) "wm/hazel-alignment")
                   (equal (plist-get entry :content_digest)
                          (secure-hash 'sha256 (hazel-mode--file-bytes receipt))))
        (error "Pinned holder receipt did not match registry"))
      entry)))

(defun hazel-cascade-review--link (label path)
  (insert-text-button label 'follow-link t 'help-echo path
                      'action (lambda (_) (find-file-read-only path))))

(defun hazel-cascade-review--result (row)
  ;; These tuple positions are specific to the SHA-pinned manifest, not a
  ;; convention for interpreting other Hazel rooms or holder receipts.
  (let* ((view (hazel-notice-pilot--projection row))
         (value (plist-get view :value))
         (parts (and (string-match "\\`(\\(.*\\))\\'" value)
                     (split-string (match-string 1 value) ", " t))))
    (unless (and (equal (plist-get row :status) "observed")
                 (eql (plist-get view :revision) 0)
                 (= (length parts) 12))
      (error "Unexpected result for the pinned manifest: %S" row))
    (list view parts)))

(defun hazel-cascade-review--draw (ledger transition room &optional row failure)
  (let ((inhibit-read-only t))
    (hazel-mode-clear-projection)
    (erase-buffer)
    (insert (propertize "Cascade Live · War Machine Hazel review\n" 'face 'bold)
            "Pinned review only · C-c C-m: controls · TAB/RET: source links · q: quit\n\n")
    (when transition
      (insert (format "Cascade Live registered standing: %s · %s\nRoom: %s\n"
                      (plist-get transition :standing) (plist-get transition :revision)
                      (plist-get transition :successor_node))
              "Scope: directional Hazel-to-Lean alignment and build accounting, not live-run certification.\n"
              "Same holder, preceding room revision: " (plist-get transition :predecessor_revision) "\n")
      (hazel-cascade-review--link "Holder receipt" (plist-get transition :path))
      (insert "  |  ") (hazel-cascade-review--link "Registry ledger" ledger)
      (insert "  |  ")
      (hazel-cascade-review--link "Governing mission" (expand-file-name "../M-formal-cascade-live.md" hazel-cascade-review--registry-dir))
      (insert "\n")
      (hazel-cascade-review--link "Mission–benefit alignment (predecessor, not this revision)"
                                  (expand-file-name "wm-room-mission-benefit-v1.json" hazel-cascade-review--registry-dir))
      (insert "\n\n"))
    (cond
     (row
      (pcase-let ((`(,view ,parts) (hazel-cascade-review--result row)))
        (insert (propertize "Fresh Hazel observation of pinned source\n" 'face 'bold)
                (format "Open holes: %s · runtime_ready: %s · greenlight: %s\n"
                        (if (eq t (plist-get view :open_holes)) "yes" "no")
                        (nth 10 parts) (nth 11 parts))
                (format "Obligations: %s total · %s discharged · %s reduced · %s residual · %s blocked\n"
                        (nth 2 parts) (nth 3 parts) (nth 4 parts) (nth 5 parts) (nth 6 parts))
                (format "Runtime witnesses: %s present · %s missing\n\n" (nth 7 parts) (nth 8 parts))))
      (hazel-cascade-review--link "Pinned source file" room)
      (insert "\n\n")
      (hazel-mode-insert-projection row)
      (insert "\n"))
     (failure (insert "Review unavailable: " failure "\n"))
     (t (insert "Waiting for Hazel…\n")))
    (goto-char (point-min))))

(defun hazel-cascade-review-refresh ()
  "Observe only the SHA-pinned WM manifest, using the built Hazel CLI."
  (interactive)
  (when hazel-cascade-review--job (user-error "Hazel is already running"))
  (let* ((default-directory (file-name-as-directory (expand-file-name hazel-notice-pilot-root)))
         (room (expand-file-name hazel-cascade-review--room default-directory))
         (ledger (expand-file-name "registry-ledger-v1.jsonl" hazel-cascade-review--registry-dir))
         (view (current-buffer))
         transition output ops proc)
    (condition-case err
        (let ((bytes (hazel-mode--file-bytes room)))
          (unless (equal (secure-hash 'sha256 bytes) hazel-cascade-review--room-sha256)
            (error "Manifest differs from the pinned source; no Hazel observation run"))
          (setq transition (hazel-cascade-review--transition ledger)
                ops (make-temp-file "hazel-review-" nil ".ndjson" "{\"op\":\"observe\"}\n")
                output (generate-new-buffer " *Hazel Cascade output*"))
          (hazel-cascade-review--draw ledger transition room)
          ;; Pass the exact bytes we hashed as source, not a second read of
          ;; the working-tree file. The temporary commands file is observe-only.
          (setq proc
                (make-process
                 :name "hazel-cascade-review" :buffer output :connection-type 'pipe
                 :coding '(utf-8-unix . no-conversion) :noquery t
                 :command (list (expand-file-name "hazel" default-directory)
                                "--built" "headless-session" "-" ops)
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal failed))
                     (unwind-protect
                         (when (buffer-live-p view)
                           (with-current-buffer view
                             (when (eq process hazel-cascade-review--job)
                               (setq hazel-cascade-review--job nil)
                               (condition-case failure
                                   (let ((rows (with-current-buffer output (hazel-mode--read-rows))))
                                     (unless (and (= (length rows) 1)
                                                  (eq (process-status process) 'exit)
                                                  (zerop (process-exit-status process)))
                                       (error "Hazel did not complete a single observation (exit %d)"
                                              (process-exit-status process)))
                                     (hazel-cascade-review--draw ledger transition room (car rows)))
                                 (error (hazel-cascade-review--draw ledger transition room nil
                                                                    (error-message-string failure)))))))
                       (when (buffer-live-p output) (kill-buffer output))
                       (when (file-exists-p ops) (delete-file ops)))))))
          (setq hazel-cascade-review--job proc)
          (process-send-string proc bytes)
          (process-send-eof proc))
      (error
       (setq hazel-cascade-review--job nil)
       (when (and proc (process-live-p proc)) (delete-process proc))
       (when (buffer-live-p output) (kill-buffer output))
       (when (and ops (file-exists-p ops)) (delete-file ops))
       (hazel-cascade-review--draw ledger transition room nil (error-message-string err))))))

;;;###autoload
(defun hazel-cascade-review ()
  "Open the read-only War Machine review, without updating Cascade Live."
  (interactive)
  (let ((buffer (get-buffer-create "*Hazel Cascade Review*")))
    (with-current-buffer buffer
      (when (or (not (derived-mode-p 'hazel-cascade-review-mode))
                ;; Buffers made by an older definition predate the tuning;
                ;; migrate them exactly once (re-running the mode refreshes,
                ;; which respawns Hazel).  The tuning membership is the marker
                ;; now that the room no longer sets the command variable.
                (and (not hazel-cascade-review--job)
                     (or (not (memq 'cascade-review haz-tunings))
                         (not (eq (car font-lock-defaults) 'hazel-mode--font-lock)))))
        (hazel-cascade-review-mode)
        (hazel-cascade-review-refresh)))
    (pop-to-buffer buffer)))

(provide 'hazel-cascade-review)
;;; hazel-cascade-review.el ends here
