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

(ert-deftest hazel-commons-review-menu-is-a-haz-tuning ()
  "C-c C-m in the program pane is haz-dispatch with the commons-review tuning."
  (require 'haz-transient)
  (skip-unless (file-executable-p (expand-file-name "hazel" hazel-commons-review-hazel-root)))
  (unwind-protect
      (progn
        (hazel-commons-review--run 'permit)
        (hazel-commons-review-test--await)
        (with-current-buffer hazel-commons-review--program
          (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
          (should (equal haz-tunings '(commons-review)))
          ;; Building the groups errors if any key is claimed twice.
          (should (haz--dispatch-groups))
          (call-interactively #'haz-dispatch)
          (unwind-protect
              (progn
                (should (eq (lookup-key transient--transient-map "g")
                            #'hazel-commons-review-rerun))
                (should (eq (lookup-key transient--transient-map "v")
                            #'hazel-commons-review-toggle))
                (should (lookup-key transient--transient-map "n"))
                (should (lookup-key transient--transient-map "p")))
            (transient--do-exit))))
    (dolist (name (list hazel-commons-review--panel hazel-commons-review--program))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest hazel-commons-source-tuning-follows-the-source-file ()
  "The Commons source file gets the HUD verb h; another .hz file does not.
Since P4 retired the .hz -> hazel-mode auto-mode entry, find-file puts
both buffers in haz-mode, and the tuning hook runs from haz-mode-hook."
  (require 'haz-transient)
  (let ((other (make-temp-file "commons-other" nil ".hz" "let x = ¿ in x\n")))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect hazel-commons-review--source)
            (should (eq major-mode 'haz-mode))
            (should (memq 'commons-source haz-tunings))
            (should (hazel-commons-review-source-p))
            (call-interactively #'haz-dispatch)
            (unwind-protect
                (should (eq (lookup-key transient--transient-map "h")
                            #'hazel-commons-review))
              (transient--do-exit)))
          (with-current-buffer (find-file-noselect other)
            (should (eq major-mode 'haz-mode))
            (should-not (memq 'commons-source haz-tunings))
            (should-not (hazel-commons-review-source-p))
            (call-interactively #'haz-dispatch)
            (unwind-protect
                (should-not (lookup-key transient--transient-map "h"))
              (transient--do-exit))))
      (dolist (file (list hazel-commons-review--source other))
        (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer)))
      (delete-file other))))

(provide 'hazel-commons-review-test)
