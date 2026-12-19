;;; hazel-cascade-review-test.el --- Pinned room review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-cascade-review)

(ert-deftest hazel-cascade-review-distinguishes-registered-and-runtime-state ()
  (save-window-excursion
    (unwind-protect
        (progn
          (call-interactively #'hazel-cascade-review)
          (with-current-buffer "*Hazel Cascade Review*"
            (let ((deadline (+ (float-time) 10)))
              (while (and hazel-cascade-review--job (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should-not hazel-cascade-review--job)
            (should buffer-read-only)
            (should (eq (key-binding "g") #'hazel-cascade-review-refresh))
            (should (string-match-p "standing: conformant · 2026-12-16/d83fcaf6" (buffer-string)))
            (should (string-match-p "Open holes: no · runtime_ready: false · greenlight: false" (buffer-string)))
            (should (string-match-p "54 discharged · 0 reduced · 9 residual" (buffer-string)))
            (should (string-match-p "2 present · 1 missing" (buffer-string)))
            (should (string-match-p "predecessor, not this revision" (buffer-string)))
            (should (string-match-p "let greenlight =" (buffer-string)))
            (should (next-button (point-min)))))
      (when (get-buffer "*Hazel Cascade Review*") (kill-buffer "*Hazel Cascade Review*")))))

(ert-deftest hazel-cascade-review-refuses-source-drift ()
  (let* ((hazel-notice-pilot-root (make-temp-file "hazel-altered-root-" t))
         (room (expand-file-name hazel-cascade-review--room hazel-notice-pilot-root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory room) t)
          (with-temp-file room (insert "true\n"))
          (with-temp-buffer
            (hazel-cascade-review-mode)
            (hazel-cascade-review-refresh)
            (should-not hazel-cascade-review--job)
            (should (string-match-p "Manifest differs from the pinned source" (buffer-string)))
            (should-not (string-match-p "Fresh Hazel observation" (buffer-string)))))
      (delete-directory hazel-notice-pilot-root t))))

(ert-deftest hazel-cascade-review-menu-is-a-haz-tuning ()
  "C-c C-m in the review buffer is haz-dispatch with the cascade-review tuning."
  (require 'haz-transient)
  (with-temp-buffer
    (hazel-cascade-review-mode)
    (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
    (should (equal haz-tunings '(cascade-review)))
    ;; Building the groups errors if any key is claimed twice.
    (should (haz--dispatch-groups))
    (call-interactively #'haz-dispatch)
    (unwind-protect
        (progn
          (should (eq (lookup-key transient--transient-map "g")
                      #'hazel-cascade-review-refresh))
          (should (lookup-key transient--transient-map "n"))
          (should (lookup-key transient--transient-map "p")))
      (transient--do-exit))))

(defvar hazel-cascade-review-test--runs nil
  "Count of hazel-cascade-review-mode runs in the migration test.")

(defun hazel-cascade-review-test--count-mode ()
  (setq hazel-cascade-review-test--runs
        (1+ hazel-cascade-review-test--runs)))

(ert-deftest hazel-cascade-review-migrates-stale-buffers-once ()
  "A buffer from an older definition is migrated (mode re-run) once;
a current buffer is entered without migrating."
  (require 'haz-transient)
  (let ((hazel-cascade-review-test--runs 0))
    (unwind-protect
        (progn
          (advice-add 'hazel-cascade-review-mode :before
                      #'hazel-cascade-review-test--count-mode)
          (cl-letf (((symbol-function 'hazel-cascade-review-refresh)
                     (lambda () nil)))
            (with-current-buffer (get-buffer-create "*Hazel Cascade Review*")
              (hazel-cascade-review-mode)
              (setq hazel-cascade-review-test--runs 0)
              ;; Simulate a buffer made by an older definition: no tuning.
              (setq haz-tunings nil)
              (hazel-cascade-review)
              (should (= hazel-cascade-review-test--runs 1))
              (should (memq 'cascade-review haz-tunings))
              (hazel-cascade-review)
              (should (= hazel-cascade-review-test--runs 1)))))
      (advice-remove 'hazel-cascade-review-mode
                     #'hazel-cascade-review-test--count-mode)
      (when (get-buffer "*Hazel Cascade Review*")
        (kill-buffer "*Hazel Cascade Review*")))))

;;; hazel-cascade-review-test.el ends here
