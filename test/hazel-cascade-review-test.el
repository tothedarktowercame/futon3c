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

;;; hazel-cascade-review-test.el ends here
