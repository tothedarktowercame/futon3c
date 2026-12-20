;;; claude-repl-turn-slot-test.el --- Queued turns keep their origin -*- lexical-binding: t; -*-
;;
;; 2026-12-20 (claude-69): three operator turns queued behind a running turn.
;; The third reached Agency with caller "unknown" and so lost its pattern
;; prompt, although its evidence row said operator/joe.  The claude-repl
;; sentinel released the turn slot before closing the turn; its evidence posts
;; spin the event loop, the queued-turn watchdog started the next turn in that
;; gap, and the sentinel's `agent-chat--finish-pending-turn' then cleared the
;; new turn's origin.  A process that has exited but whose sentinel has not run
;; yet left the same gap.

(require 'ert)
(require 'cl-lib)
(require 'claude-repl)

(defun claude-repl-turn-slot-test--queue (calls)
  "Queue one operator turn whose transport pushes its caller onto CALLS."
  (agent-chat--queue-turn
   (lambda (text _callback)
     (set calls (cons (cons text (agent-turn-origin-caller)) (symbol-value calls)))
     nil)
   "claude" nil "queued operator turn" "joe" 'operator))

(ert-deftest claude-repl-sentinel-holds-slot-while-closing-turn ()
  "A watchdog tick during the sentinel's evidence post must not start the
queued turn; the turn starts after the sentinel and keeps its origin."
  (with-temp-buffer
    (let ((agent-chat-prompt-line-enabled nil))
      (cl-letf (((symbol-function 'agent-chat--refresh-session-turn-count) #'ignore))
        (agent-chat-init-buffer
         (list :title "turn slot test" :session-id "sid-test"
               :modeline-fn (lambda () "") :agent-name "claude"
               :agent-id "claude-test" :face-alist nil
               :thinking-text "thinking..." :thinking-prop 'turn-slot-test))))
    (let ((calls-sym (make-symbol "calls"))
          (agent-chat-queued-turn-watchdog-interval 3600)
          sentinel filter output-buffer started-during-sentinel)
      (set calls-sym nil)
      (unwind-protect
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest args)
                       (setq sentinel (plist-get args :sentinel)
                             filter (plist-get args :filter)
                             output-buffer (plist-get args :buffer))
                       'test-process))
                    ((symbol-function 'process-buffer) (lambda (_) output-buffer))
                    ((symbol-function 'process-status) (lambda (_) 'exit))
                    ((symbol-function 'process-live-p) (lambda (_) nil))
                    ((symbol-function 'claude-repl--new-turn-id) (lambda () "t1"))
                    ((symbol-function 'agent-chat-update-session-id) #'ignore)
                    ((symbol-function 'claude-repl--emit-session-start-evidence!) #'ignore)
                    ((symbol-function 'agent-chat-end-streaming-message) #'ignore)
                    ((symbol-function 'claude-repl--emit-turn-commits-evidence!) #'ignore)
                    ((symbol-function 'claude-repl--close-frame) #'ignore)
                    ((symbol-function 'agent-chat-finish-turn!) #'ignore)
                    ((symbol-function 'agent-chat-scroll-to-bottom) #'ignore)
                    ((symbol-function 'agent-chat-start-turn-commit-window!) #'ignore)
                    ((symbol-function 'agent-chat-insert-thinking) #'ignore)
                    ((symbol-function 'agent-chat--refresh-prompt-line!) #'ignore)
                    ((symbol-function 'agent-chat--prefetch-prompt-line!) #'ignore)
                    ((symbol-function 'agent-chat--persist-queued-turns) #'ignore)
                    ((symbol-function 'redisplay) #'ignore)
                    ;; The evidence post spins the event loop: the watchdog
                    ;; timer fires inside it.
                    ((symbol-function 'claude-repl--emit-assistant-segment-evidence!)
                     (lambda (&rest _)
                       (agent-chat--queued-turn-watchdog-tick (current-buffer))
                       (setq started-during-sentinel (symbol-value calls-sym)))))
            (setq agent-turn-origin-current '(:kind "operator" :actor "joe"))
            (claude-repl--call-claude-streaming "running turn" #'ignore)
            (setq agent-chat--pending-process 'test-process)
            (claude-repl-turn-slot-test--queue calls-sym)
            (funcall filter 'test-process
                     "{\"type\":\"started\",\"turn-id\":\"t1\"}\n")
            (setq agent-chat--streaming-started t)
            (funcall filter 'test-process
                     "{\"type\":\"done\",\"ok\":true,\"turn-id\":\"t1\",\"result\":\"reply\"}\n")
            (funcall sentinel 'test-process "finished\n")
            (should-not started-during-sentinel)
            (should (equal (symbol-value calls-sym)
                           '(("queued operator turn" . "joe"))))
            ;; The queued turn is now running: its origin must still be set.
            (should (equal "joe" (plist-get agent-turn-origin-current :actor))))
        (agent-chat--stop-queued-turn-watchdog)
        (when (buffer-live-p output-buffer) (kill-buffer output-buffer))))))

(ert-deftest agent-chat-exited-transport-holds-slot-until-grace ()
  "An exited process whose sentinel may not have run still holds the slot."
  (with-temp-buffer
    (let ((proc (make-process :name "turn-slot-test" :command '("true")
                              :sentinel #'ignore :noquery t)))
      (while (process-live-p proc) (accept-process-output proc 0.05))
      (setq agent-chat--pending-process proc)
      (let ((agent-chat-exited-transport-grace 60))
        (should (agent-chat--turn-busy-p)))
      (let ((agent-chat-exited-transport-grace 0))
        (should-not (agent-chat--turn-busy-p))))))

;;; claude-repl-turn-slot-test.el ends here
