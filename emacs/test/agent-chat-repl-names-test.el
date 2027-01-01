;;; agent-chat-repl-names-test.el --- REPL buffers are named *PROVIDER-N* -*- lexical-binding: t; -*-
(require 'ert)
(require 'agent-chat)

(defmacro agent-chat-repl-names-test--with-buffers (names &rest body)
  "Create buffers NAMES, run BODY, then kill every buffer BODY left behind."
  (declare (indent 1))
  `(let ((before (buffer-list)))
     (unwind-protect
         (progn (mapc #'get-buffer-create ,names) ,@body)
       (dolist (b (buffer-list))
         (unless (memq b before) (kill-buffer b))))))

(ert-deftest agent-chat-repl-names-numbered-agents ()
  (should (equal "*claude-2*" (agent-chat-repl-buffer-name "claude" "claude-2")))
  (should (equal "*codex-8*" (agent-chat-repl-buffer-name "codex" "codex-8")))
  (should (equal "*invoke: codex-8*"
                 (agent-chat-repl-invoke-buffer-name "codex" "codex-8"))))

(ert-deftest agent-chat-repl-names-other-ids-keep-old-form ()
  ;; profile slugs, runtime-lane agents and off-site ids are not PROVIDER-N
  (should (equal "*codex-repl:work*" (agent-chat-repl-buffer-name "codex" "work")))
  (should (equal "*claude-repl:fable-1*"
                 (agent-chat-repl-buffer-name "claude" "fable-1")))
  (should (equal "*claude-repl:ams-claude-2*"
                 (agent-chat-repl-buffer-name "claude" "ams-claude-2")))
  (should (equal "*invoke: codex-repl:work*"
                 (agent-chat-repl-invoke-buffer-name "codex" "work"))))

(ert-deftest agent-chat-repl-names-reuse-live-legacy-buffer ()
  ;; attaching while the old-named buffer is open must not open a second one
  (agent-chat-repl-names-test--with-buffers
      '("*claude-repl:claude-90*" "*invoke: codex-repl:codex-90*")
    (should (equal "*claude-repl:claude-90*"
                   (agent-chat-repl-buffer-name "claude" "claude-90")))
    (should (equal "*invoke: codex-repl:codex-90*"
                   (agent-chat-repl-invoke-buffer-name "codex" "codex-90")))
    (should (eq (get-buffer "*claude-repl:claude-90*")
                (agent-chat-repl-get-buffer "claude" "claude-90")))))

(ert-deftest agent-chat-repl-names-parse-both-forms ()
  (should (equal '("claude" . "claude-2")
                 (agent-chat-repl-buffer-parse "*claude-2*")))
  (should (equal '("claude" . "claude-2")
                 (agent-chat-repl-buffer-parse "*claude-repl:claude-2*")))
  (should (equal '("codex" . "work")
                 (agent-chat-repl-buffer-parse "*codex-repl:work*")))
  (should-not (agent-chat-repl-buffer-parse "*scratch*"))
  (should-not (agent-chat-repl-buffer-parse "*Messages-2*"))
  (should-not (agent-chat-repl-buffer-parse "*invoke: claude-2*")))

(ert-deftest agent-chat-repl-names-retitle-renames-live-buffers ()
  (agent-chat-repl-names-test--with-buffers
      '("*claude-repl:claude-91*" "*codex-repl:codex-91*"
        "*invoke: codex-repl:codex-91*" "*codex-repl:work*")
    (with-current-buffer "*claude-repl:claude-91*"
      (setq-local claude-repl-buffer-name "*claude-repl:claude-91*"))
    (with-current-buffer "*codex-repl:codex-91*"
      (setq-local codex-repl-buffer-name "*codex-repl:codex-91*")
      (setq-local codex-repl-invoke-buffer-name "*invoke: codex-repl:codex-91*"))
    (should (>= (agent-chat-retitle-repl-buffers) 2))
    (should (get-buffer "*claude-91*"))
    (should-not (get-buffer "*claude-repl:claude-91*"))
    (should (equal "*claude-91*"
                   (buffer-local-value 'claude-repl-buffer-name
                                       (get-buffer "*claude-91*"))))
    (should (get-buffer "*invoke: codex-91*"))
    (should-not (get-buffer "*invoke: codex-repl:codex-91*"))
    (should (equal "*invoke: codex-91*"
                   (buffer-local-value 'codex-repl-invoke-buffer-name
                                       (get-buffer "*codex-91*"))))
    ;; a profile buffer is not PROVIDER-N and keeps its name
    (should (get-buffer "*codex-repl:work*"))))

(ert-deftest agent-chat-repl-names-retitle-skips-taken-name ()
  (agent-chat-repl-names-test--with-buffers
      '("*claude-repl:claude-92*" "*claude-92*")
    (agent-chat-retitle-repl-buffers)
    (should (get-buffer "*claude-repl:claude-92*"))
    (should (get-buffer "*claude-92*"))))

(ert-deftest agent-chat-repl-names-mode-line-not-padded ()
  ;; "%12b" padded *claude-2* (10 columns) with two blank columns
  (with-temp-buffer
    (setq-local mode-line-buffer-identification
                (list (propertize "%12b" 'face 'mode-line-buffer-id)
                      '(:eval (when nil "%12b"))))
    (agent-chat-unpad-buffer-identification)
    (let ((first (car mode-line-buffer-identification)))
      (should (equal "%b" first))
      (should (eq 'mode-line-buffer-id (get-text-property 0 'face first))))
    ;; :eval forms are code, not mode-line strings: left alone
    (should (equal '(:eval (when nil "%12b"))
                   (cadr mode-line-buffer-identification)))))

;;; agent-chat-repl-names-test.el ends here
