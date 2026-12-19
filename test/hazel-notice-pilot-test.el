;;; hazel-notice-pilot-test.el --- Notice pilot integration test -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-notice-pilot)

(defun hazel-notice-pilot-test--await ()
  (let ((deadline (+ (float-time) 10)))
    (while (and hazel-notice-pilot--job (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not hazel-notice-pilot--job)
    (should-not (string-match-p "failed" hazel-notice-pilot--notice))))

(ert-deftest hazel-notice-pilot-real-cli-loop ()
  (let* ((hazel-notice-pilot-root
          (or (getenv "HAZEL_NOTICE_TEST_ROOT") hazel-notice-pilot-root))
         (source (expand-file-name "demo/substrate3-notice.hz" hazel-notice-pilot-root))
         (before (with-temp-buffer (insert-file-contents source) (buffer-string))))
    (save-window-excursion
      (unwind-protect
          (progn
            (call-interactively #'hazel-notice-pilot)
            (with-current-buffer "*Hazel Notice*"
              (hazel-notice-pilot-test--await)
              (should buffer-read-only)
              (should (= (plist-get hazel-notice-pilot--state :revision) 0))
              (should (eq (plist-get hazel-notice-pilot--state :open_holes) t))
              (call-interactively (key-binding "n"))
              (should (eq (char-after) ?¿))
              (should-error (call-interactively (key-binding "s")) :type 'user-error)
              (call-interactively (key-binding "f"))
              (hazel-notice-pilot-test--await)
              (should (= (plist-get hazel-notice-pilot--state :revision) 1))
              (should (eq (plist-get hazel-notice-pilot--state :open_holes) :false))
              (should (equal (plist-get hazel-notice-pilot--state :value) "(true, true, 1)"))
              (let ((state hazel-notice-pilot--state) (log hazel-notice-pilot--log))
                (call-interactively (key-binding "s"))
                (hazel-notice-pilot-test--await)
                (should (string-match-p "revision_conflict" (buffer-string)))
                (should (eq state hazel-notice-pilot--state))
                (should (eq log hazel-notice-pilot--log)))
              (call-interactively (key-binding "g"))
              (hazel-notice-pilot-test--await)
              (should (= (plist-get hazel-notice-pilot--state :revision) 0))
              (should-not hazel-notice-pilot--log)))
        (when (get-buffer "*Hazel Notice*") (kill-buffer "*Hazel Notice*"))))
    (should (equal before (with-temp-buffer (insert-file-contents source) (buffer-string))))))

(ert-deftest hazel-notice-pilot-menu-is-a-haz-tuning ()
  "C-c C-m opens haz-dispatch showing the notice-pilot tuning.
The three verbs resolve to the room's commands in the menu's own
keymap, the built-in n/p are present, and building the groups signals
no duplicate key."
  (require 'haz-transient)
  (save-window-excursion
    (unwind-protect
        (progn
          (hazel-notice-pilot)
          (with-current-buffer "*Hazel Notice*"
            (hazel-notice-pilot-test--await)
            (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
            (should (equal haz-tunings '(notice-pilot)))
            ;; Building the groups errors if any key is claimed twice.
            (let ((groups (haz--dispatch-groups)))
              (should (seq-find (lambda (group) (equal (aref group 0) "Navigate"))
                                groups))
              (should (seq-find (lambda (group) (equal (aref group 0) "Notice pilot"))
                                groups)))
            (call-interactively #'haz-dispatch)
            (unwind-protect
                (progn
                  (should (eq (lookup-key transient--transient-map "g")
                              #'hazel-notice-pilot-reset))
                  (should (eq (lookup-key transient--transient-map "f")
                              #'hazel-notice-pilot-fill))
                  (should (eq (lookup-key transient--transient-map "s")
                              #'hazel-notice-pilot-try-stale))
                  (should (lookup-key transient--transient-map "n"))
                  (should (lookup-key transient--transient-map "p")))
              (transient--do-exit))))
      (when (get-buffer "*Hazel Notice*")
        (kill-buffer "*Hazel Notice*")))))

(provide 'hazel-notice-pilot-test)
;;; hazel-notice-pilot-test.el ends here
