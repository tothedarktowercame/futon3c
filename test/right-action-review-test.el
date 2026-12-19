;;; right-action-review-test.el --- Tests for review navigation -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'right-action-review)

(ert-deftest right-action-review-dispatch-shows-declared-standing-and-residuals ()
  (save-window-excursion
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Review Account(FUTON)")))
      (right-action--completion-dispatch)
      (unwind-protect
          (progn
            (should (derived-mode-p 'right-action-review-mode))
            (should buffer-read-only)
            (should (search-forward "[historical]" nil t))
            (should (search-forward "WM-overnight" nil t))
            (should (search-forward "overnight-run — open" (line-end-position) t)))
        (kill-buffer (current-buffer))))))

(ert-deftest right-action-review-links-land-on-the-source-heading ()
  (save-window-excursion
    (right-action-review--visit "RIGHT-ACTION-FUTON-ACCOUNT-V0.md" nil "Q11/Q18")
    (unwind-protect
        (progn
          (should buffer-read-only)
          (should (looking-at "## Q11 / Q18"))
          (right-action-review--visit "RIGHT-ACTION-FUTON-ACCOUNT-V0.md" "`IZ-restore`")
          (should (string-search "`IZ-restore`" (buffer-substring (line-beginning-position) (line-end-position))))
          (right-action-review--visit "RIGHT-ACTION-FUTON-ACCOUNT-V0.md#q03--hazel-rooms-as-an-operator-surface")
          (should (looking-at "## Q03")))
      (kill-buffer (current-buffer)))))

(ert-deftest right-action-review-reading-button-opens-real-hazel-input ()
  (save-window-excursion
    (right-action-review-account)
    (let ((review (current-buffer)))
      (unwind-protect
          (progn
            (should (search-forward "Arthur [source]" nil t))
            (button-activate (button-at (match-beginning 0)))
            (should (derived-mode-p 'hazel-mode))
            (should buffer-read-only)
            (should-not hazel-mode--observation)
            (should-not hazel-mode--projection-start)
            (should (looking-at " +lens=\"Arthur\""))
            (save-excursion
              (goto-char (point-min))
              (should (re-search-forward "^type " nil t))
              (font-lock-ensure)
              (should (eq (get-text-property (line-beginning-position) 'face)
                          'font-lock-keyword-face)))
            (should (search-forward "id=\"IZ-restore\"" nil t))
            (should (search-forward "check(focus)" nil t)))
        (when-let* ((input (get-buffer "*Right Action Hazel Input*"))) (kill-buffer input))
        (kill-buffer review)))))

(ert-deftest right-action-review-summary-links-an-open-question-to-hazel ()
  (save-window-excursion
    (right-action-review-account)
    (let ((review (current-buffer)))
      (unwind-protect
          (progn
            (should (search-forward "[Summary]" nil t))
            (button-activate (button-at (match-beginning 0)))
            (should buffer-read-only)
            (let ((summary (current-buffer)))
              (should (search-forward "[Arthur: composition]" nil t))
              (should (eq (button-get (button-at (match-beginning 0)) 'face) 'right-action-summary-facet))
              (save-window-excursion
                (button-activate (button-at (match-beginning 0)))
                (should (looking-at "### Arthur — recursive composition")))
              (set-buffer summary))
            (should (search-forward "The operator reports that Inbox Zero is not routinely used [Simondon: recurrence] and that" nil t))
            (should (search-forward "The account leaves open" nil t))
            (should (search-forward "[Cybersyn: escalation]" nil t))
            (should (search-forward "[Benefit and harm: persistence]" nil t))
            (should (search-forward "which work can be restored" nil t))
            (should (eq (button-get (button-at (match-beginning 0)) 'face) 'default))
            (button-activate (button-at (match-beginning 0)))
            (should (derived-mode-p 'hazel-mode))
            (should (looking-at " +id=\"IZ-restore\"")))
        (dolist (name '("*Right Action Summary*" "*Right Action Hazel Input*"))
          (when (get-buffer name) (kill-buffer name)))
        (kill-buffer review)))))

(ert-deftest right-action-review-ci-delegates-to-existing-target ()
  (let ((right-action-hazel-root "/tmp/Hazel checkout"))
    (cl-letf (((symbol-function 'compilation-start)
               (lambda (command mode name)
                 (should (file-exists-p (expand-file-name "Makefile" default-directory)))
                 (should (equal command (concat "make check-futon-account HAZEL_ROOT="
                                                (shell-quote-argument right-action-hazel-root))))
                 (should (eq mode 'compilation-mode))
                 (should (equal (funcall name mode) "*Right Action Account CI*")))))
      (right-action-review-run-ci))))
