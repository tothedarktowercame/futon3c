;;; agent-chat-aborted-send-test.el --- A quit during send leaves no ghost turn -*- lexical-binding: t; -*-

;; 2026-11-19: a C-g through the debugger during a codex-17 send left the
;; turn showing "Queued" for 50 minutes with nothing sent.  A quit is not an
;; `error', so the launch `condition-case' never cleaned up.

(require 'ert)
(require 'cl-lib)
(require 'agent-chat)

(defmacro agent-chat-aborted-send-test--with-repl (&rest body)
  "A chat buffer with a transcript line and an empty prompt."
  `(with-temp-buffer
     (let ((agent-chat-turnline-enabled t)
           (agent-chat-turnline-update-seconds 60))
       (insert "transcript line\n")
       (setq agent-chat--prompt-marker (copy-marker (point)))
       (agent-chat--insert-prompt nil "> ")
       (setq agent-chat--input-start (copy-marker (point)))
       (setq-local agent-chat--thinking-property 'test-thinking)
       (cl-letf (((symbol-function 'agent-chat--maybe-auto-clock-from-turn) #'ignore)
                 ((symbol-function 'agent-chat-start-turn-commit-window!) #'ignore)
                 ((symbol-function 'agent-chat--prefetch-prompt-line!) #'ignore)
                 ((symbol-function 'redisplay) #'ignore))
         (unwind-protect
             (progn ,@body)
           (agent-chat-turnline-finish))))))

(defun agent-chat-aborted-send-test--start (call-async-fn)
  "Start an operator turn \"hello codex\" with CALL-ASYNC-FN, absorbing a quit."
  (condition-case nil
      (agent-chat--start-turn call-async-fn "codex" nil "hello codex" "joe" 'operator)
    (quit 'quit)))

(ert-deftest agent-chat-quit-before-launch-clears-the-queued-line ()
  (agent-chat-aborted-send-test--with-repl
   (should (eq 'quit
               (agent-chat-aborted-send-test--start
                (lambda (_text _cb) (signal 'quit nil)))))
   (should-not agent-chat--turnline-phase)
   (should-not (string-match-p "Queued" (buffer-string)))
   (should-not agent-chat--pending-turn-origin)
   (should (string-match-p "send interrupted in Emacs" (buffer-string)))
   ;; The text is back at the prompt, ready for RET.
   (should (equal "hello codex"
                  (buffer-substring-no-properties agent-chat--input-start
                                                  (point-max))))))

(ert-deftest agent-chat-quit-keeps-newly-typed-input ()
  (agent-chat-aborted-send-test--with-repl
   (agent-chat-aborted-send-test--start
    (lambda (_text _cb)
      (goto-char (point-max))
      (insert "typed meanwhile")
      (signal 'quit nil)))
   (should (equal "typed meanwhile"
                  (buffer-substring-no-properties agent-chat--input-start
                                                  (point-max))))
   (should (string-match-p "not resent: hello codex" (buffer-string)))))

(ert-deftest agent-chat-successful-launch-is-untouched ()
  (agent-chat-aborted-send-test--with-repl
   (let ((proc (start-process "agent-chat-test-sleep" nil "sleep" "5")))
     (unwind-protect
         (progn
           (agent-chat--start-turn (lambda (_text _cb) proc)
                                   "codex" nil "hello codex" "joe" 'operator)
           (should (eq proc agent-chat--pending-process))
           (should (eq 'queued agent-chat--turnline-phase))
           (should-not (string-match-p "send interrupted" (buffer-string))))
       (delete-process proc)))))

(provide 'agent-chat-aborted-send-test)
;;; agent-chat-aborted-send-test.el ends here
