;;; hazel-mode-test.el --- Hazel presentation and Reazon tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-mode)
(require 'hazel-reazon)
(require 'hazel-notice-pilot-test)

(ert-deftest hazel-mode-highlights-and-navigates-only-the-printed-program ()
  (with-temp-buffer
    (hazel-mode)
    (let ((inhibit-read-only t))
      (insert "Summary says let and ¿\n")
      (hazel-mode-insert-projection '(:program "let x = \"¿\" in ¿ + ¿")))
    (font-lock-ensure)
    (should-not (get-text-property (point-min) 'face))
    (should (eq (get-text-property hazel-mode--projection-start 'face) 'font-lock-keyword-face))
    (let* ((holes (hazel-mode--hole-positions)) (first (car holes)) (second (cadr holes)))
      (should (= (length holes) 2))
      (should (eq (get-text-property first 'face) 'hazel-hole-face))
      (goto-char (point-min))
      (call-interactively (key-binding (kbd "M-n")))
      (should (= (point) first))
      (call-interactively (key-binding (kbd "M-p")))
      (should (= (point) second)))))

(ert-deftest hazel-mode-selects-mode-for-hz-files ()
  ;; Since P4 retired the shim's .hz -> hazel-mode entry, haz.el's own
  ;; .hz -> haz-mode entry applies.
  (with-temp-buffer
    (setq buffer-file-name "/tmp/hazel-auto-mode-test.hz")
    (set-auto-mode)
    (should (eq major-mode 'haz-mode))
    (should buffer-read-only)))

(ert-deftest hazel-mode-highlights-directly-visited-source-without-an-observation ()
  (with-temp-buffer
    (setq buffer-file-name "/tmp/hazel-font-lock-test.hz")
    (insert "let x = \"¿\" in ¿")
    (hazel-mode)
    (font-lock-ensure)
    (should buffer-read-only)
    (should (eq (get-text-property (point-min) 'face) 'font-lock-keyword-face))
    (goto-char (point-min))
    (search-forward "¿")
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-string-face))
    (search-forward "¿")
    (should (eq (get-text-property (1- (point)) 'face) 'hazel-hole-face))
    (should-not hazel-mode--observation)
    (should-not (hazel-mode--hole-positions))
    (should-error (hazel-mode-query "named holes") :type 'user-error)))

(ert-deftest hazel-mode-opens-nearby-log-read-only-and-chooses-between-variants ()
  (let* ((directory (make-temp-file "hazel-log-test-" t))
         (fill (expand-file-name "fill.ndjson" directory))
         (variant (expand-file-name "variant.ndjson" directory)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (setq buffer-file-name (expand-file-name "source.hz" directory))
            (hazel-mode)
            (should-error (hazel-mode-open-nearby-log) :type 'user-error)
            (make-directory (expand-file-name "not-a-file.ndjson" directory))
            (write-region "{\"op\":\"look\"}\n" nil fill)
            (save-current-buffer
              (hazel-mode-open-nearby-log)
              (should (equal buffer-file-name fill))
              (should buffer-read-only)
              (should (equal (buffer-string) "{\"op\":\"look\"}\n")))
            (write-region "{\"op\":\"snapshot\"}\n" nil variant)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt names &rest _)
                         (should (equal names '("fill.ndjson" "variant.ndjson")))
                         "variant.ndjson")))
              (hazel-mode-open-nearby-log)
              (should (equal buffer-file-name variant))
              (should buffer-read-only))))
      (dolist (file (list fill variant))
        (when-let* ((buffer (get-file-buffer file)))
          (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest hazel-reazon-distinguishes-named-holes-from-open-status ()
  (should (equal (hazel-reazon-query "named holes" '(:open ["a" "b"]) nil)
                 '("a" "b")))
  (should-not (hazel-reazon-query "named holes" '(:open [] :open_holes t) nil))
  (should (equal (hazel-reazon-query "open-hole status" '(:open [] :open_holes t) nil)
                 '("open holes"))))

(ert-deftest hazel-mode-suggestion-is-advisory-until-hazel-accepts-fill ()
  (save-window-excursion
    (unwind-protect
        (progn
          (hazel-notice-pilot)
          (with-current-buffer "*Hazel Notice*"
            (hazel-notice-pilot-test--await)
            (should (derived-mode-p 'hazel-mode))
            (should (eq (key-binding (kbd "C-c C-q")) #'hazel-mode-query))
            (let ((state hazel-notice-pilot--state) (before (buffer-string)))
              (should (string-match-p "prediction_error.*not applied"
                                      (hazel-mode-query "fill suggestions")))
              (should (equal before (buffer-string)))
              (should (eq state hazel-notice-pilot--state))
              (should-not hazel-notice-pilot--log)
              (should-not hazel-notice-pilot--job))
            (call-interactively (key-binding (kbd "C-c C-f")))
            (hazel-notice-pilot-test--await)
            (should (= (plist-get hazel-mode--observation :revision) 1))
            ;; Reopening a buffer created by the earlier pilot migrates its
            ;; display, not its accepted state or operation log.
            (setq-local font-lock-defaults nil)
            (hazel-notice-pilot)
            (should (eq (car font-lock-defaults) 'hazel-mode--font-lock))
            (should (= (plist-get hazel-mode--observation :revision) 1))
            (should (= (length hazel-notice-pilot--log) 1))
            (should (string-match-p "r1: none" (hazel-mode-query "fill suggestions")))
            (should (string-match-p "r1: no open holes" (hazel-mode-query "open-hole status")))))
      (when (get-buffer "*Hazel Notice*") (kill-buffer "*Hazel Notice*")))))

;;; hazel-mode-test.el ends here
