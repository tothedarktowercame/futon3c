;;; openai-repl-test.el --- Tests for openai-repl -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(setq load-prefer-newer t)
(require 'openai-repl)

(ert-deftest openai-repl-load-migrates-nonexistent-historical-model ()
  (setq-default openai-repl-model "gpt-6.6-sol")
  ;; An extensionless load honors `load-prefer-newer'; loading the path from
  ;; `locate-library' would explicitly select the stale .elc in this tree.
  (load "openai-repl" nil 'nomessage)
  (should (equal (default-value 'openai-repl-model) "gpt-6.2-sol")))

(ert-deftest openai-repl-auto-register-binds-the-requested-model-to-the-seat ()
  "The provider model is a seat property, not a decorative per-turn label."
  (let (curl-args)
    (cl-letf (((symbol-function 'openai-repl--new-session-id)
               (lambda () "openai-local-test"))
              ((symbol-function 'call-process)
               (lambda (_program _infile destination _display &rest args)
                 (setq curl-args args)
                 (with-current-buffer destination
                   (insert "{\"ok\":true,\"agent-id\":\"openai-9\",\"session-file\":\"/tmp/openai-9\"}"))
                 0)))
      (let ((openai-repl-model "gpt-6.2-sol")
            (default-directory "/home/joe/code/futon4/"))
        (let ((binding (openai-repl--auto-register)))
          (should (equal (plist-get binding :model) "gpt-6.2-sol"))
          (let* ((data-index (cl-position "-d" curl-args :test #'equal))
                 (payload (json-parse-string (nth (1+ data-index) curl-args)
                                             :object-type 'alist)))
            (should (equal (alist-get 'type payload) "openai"))
            (should (equal (alist-get 'model payload) "gpt-6.2-sol"))
            (should (equal (alist-get 'cwd payload)
                           "/home/joe/code/futon4/"))))))))

(ert-deftest openai-repl-invoke-does-not-pretend-to-change-the-seat-model ()
  (let (command)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq command (plist-get args :command))
                 'fake-process)))
      (with-temp-buffer
        (openai-repl-mode)
        (setq-local openai-repl-agent-id "openai-9")
        (openai-repl--call-agency-streaming "inspect" #'ignore))
      (let* ((data-index (cl-position "-d" command :test #'equal))
             (payload (json-parse-string (nth (1+ data-index) command)
                                         :object-type 'alist)))
        (should (equal (alist-get 'agent-id payload) "openai-9"))
        (should-not (assq 'model payload))))))

(ert-deftest openai-repl-renders-active-server-phase-before-tool-results ()
  (let (progress)
    (cl-letf (((symbol-function 'agent-chat-update-progress)
               (lambda (text face) (setq progress (list text face)))))
      (with-temp-buffer
        (openai-repl-mode)
        (openai-repl--handle-agency-event
         '((type . "invoke.activity")
           (activity . "m40_find + list_files + mission_context"))
         (list "") (list nil)))
      (should (equal progress
                     '("m40_find + list_files + mission_context"
                       agent-chat-prompt-face))))))

(ert-deftest openai-repl-interrupt-closes-the-ui-turn-before-resuming ()
  (let (server-url finished-turn finished-pending killed)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'kill-process) (lambda (_process) (setq killed t)))
              ((symbol-function 'agent-chat--server-interrupt)
               (lambda (_agent-id base-url) (setq server-url base-url)))
              ((symbol-function 'agent-chat-end-streaming-message) #'ignore)
              ((symbol-function 'agent-chat-remove-thinking) #'ignore)
              ((symbol-function 'agent-chat-insert-message) (lambda (&rest _)))
              ((symbol-function 'agent-chat-finish-turn!)
               (lambda (&rest _) (setq finished-turn t)))
              ((symbol-function 'agent-chat--finish-pending-turn)
               (lambda () (setq finished-pending t))))
      (with-temp-buffer
        (openai-repl-mode)
        (setq-local agent-chat--pending-process 'fake-process)
        (setq-local agent-chat--agent-id "openai-9")
        (setq-local openai-repl-agency-url "http://agency.example:7070")
        (agent-chat-interrupt))
      (should killed)
      (should (equal server-url "http://agency.example:7070"))
      (should finished-turn)
      (should finished-pending))))

(provide 'openai-repl-test)
;;; openai-repl-test.el ends here
