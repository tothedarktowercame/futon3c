;;; hazel-commons-review-test.el --- Commons replay HUD tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-commons-review)

(defun hazel-commons-review-test--await ()
  (with-current-buffer (hazel-commons-review--panel)
    (with-timeout (10 (ert-fail "Timed out waiting for Hazel"))
      (while hazel-commons-review--job
        (accept-process-output hazel-commons-review--job 0.1)))
    (should-not hazel-commons-review--error)
    (should (= (length hazel-commons-review--rows) 2))))

(ert-deftest hazel-commons-review-compares-real-cli-variants ()
  (skip-unless (file-executable-p (expand-file-name "hazel" hazel-commons-review-hazel-root)))
  (unwind-protect
      (progn
        (hazel-commons-review--run 'permit)
        (hazel-commons-review-test--await)
        (with-current-buffer hazel-commons-review--panel
          (should (string-search "no-decision  →  hold-locally" (buffer-string)))
          (should (string-search "local-refusal  →  hold-locally" (buffer-string)))
          (should (eq (plist-get (car hazel-commons-review--rows) :open_holes) t)))
        (with-current-buffer hazel-commons-review--program
          (should (= 0 (plist-get hazel-mode--observation :revision)))
          (should (= 1 (length (hazel-mode--hole-positions))))
          (hazel-commons-review-toggle)
          (should (= 1 (plist-get hazel-mode--observation :revision)))
          (should-not (hazel-mode--hole-positions)))
        (hazel-commons-review--run 'bypass)
        (hazel-commons-review-test--await)
        (with-current-buffer hazel-commons-review--panel
          (should (string-search "no-decision  →  eligible-in-model" (buffer-string)))
          (should (string-search "local-refusal  →  eligible-in-model" (buffer-string)))
          (should (string-search "no-export-requested  →  not-applicable" (buffer-string)))))
    (dolist (name (list hazel-commons-review--panel hazel-commons-review--program))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest hazel-commons-review-refuses-inconsistent-snapshot ()
  (let* ((base '(:status "looked" :revision 0 :program "¿" :value "?" :open_holes t :open ["x"]))
         (step '(:status "accepted" :revision 1 :program "true" :value "true" :open_holes :false :open []))
         (snapshot (plist-put (copy-sequence step) :status "snapshot")))
    (should (equal (hazel-commons-review--check (list base step snapshot)) (list base snapshot)))
    (should-error (hazel-commons-review--check
                   (list base step (plist-put snapshot :value "false"))))))

(provide 'hazel-commons-review-test)
