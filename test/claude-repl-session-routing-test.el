;;; claude-repl-session-routing-test.el --- Session routing tests for claude-repl -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-chat)
(require 'claude-repl)

(ert-deftest claude-repl-compact-posts-during-live-turn ()
  ;; Joe, 2026-09-12: compaction queues like any other turn; the server orders
  ;; it behind the live one, so the buffer must not refuse to send it.
  (with-temp-buffer
    (let (posted)
      (setq claude-repl-api-url "http://agency.test:7070"
            claude-repl-agent-id "claude-15"
            agent-chat--pending-process 'pretend-process)
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'agent-chat-insert-message) (lambda (&rest _)))
                ((symbol-function 'url-retrieve)
                 (lambda (url &rest _) (setq posted url) 'request-process)))
        (should (eq 'request-process (claude-repl-compact)))
        (should (equal posted
                       "http://agency.test:7070/api/alpha/agents/claude-15/compact"))))))

(ert-deftest claude-repl-compact-posts-to-the-seat-control-url ()
  (with-temp-buffer
    (let (request)
      (setq claude-repl-api-url "http://agency.test:7070/"
            claude-repl-agent-id "claude seat/16"
            agent-chat--pending-process nil)
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) nil))
                ((symbol-function 'agent-chat-insert-message) (lambda (&rest _)))
                ((symbol-function 'url-retrieve)
                 (lambda (url callback cbargs &rest _)
                   (setq request (list url url-request-method url-request-data
                                       callback cbargs))
                   'request-process)))
        (should (eq 'request-process (claude-repl-compact)))
        (should (equal (car request)
                       "http://agency.test:7070/api/alpha/agents/claude%20seat%2F16/compact"))
        (should (equal (cadr request) "POST"))
        (should (equal (caddr request) "{}"))))))

(ert-deftest claude-repl-compact-renders-endpoint-statuses ()
  (should (equal (claude-repl--compact-outcome-line
                  200 '(:ok t :path "cold" :total-cost-usd 0.09))
                 "[compact] ok (cold, $0.09) — ctx will refresh on the next turn"))
  (should (equal (claude-repl--compact-outcome-line
                  200 '(:ok nil :compact-result "failed"
                        :compact-error "Not enough messages to compact."))
                 "[compact] failed: Not enough messages to compact."))
  (should (equal (claude-repl--compact-outcome-line
                  409 '(:ok nil :error "turn in flight"))
                 "[compact] busy — seat is mid-turn, try again after it finishes"))
  (should (equal (claude-repl--compact-outcome-line
                  202 '(:ok nil :turn-id "compact-123"))
                 "[compact] pending (turn compact-123) — check the next Cooked line"))
  (should (equal (claude-repl--compact-outcome-line
                  202 '(:ok t :queued t :turn-id "compact-7" :ahead 2 :draining t :path "queued"))
                 "[compact] queued (turn compact-7) behind 2 waiting turns"))
  ;; The 2026-11-10 case: nothing waiting, the previous turn still closing.
  (should (equal (claude-repl--compact-outcome-line
                  202 '(:ok t :queued t :turn-id "compact-8" :ahead 0 :draining t :path "queued"))
                 "[compact] queued (turn compact-8) — starts when the current turn closes"))
  (should (equal (claude-repl--compact-outcome-line
                  202 '(:ok t :queued t :deduped t :turn-id "compact-7" :path "queued"))
                 "[compact] already requested (turn compact-7)"))
  (should (equal (claude-repl--compact-outcome-line
                  404 '(:ok nil :error "no local agent"))
                 "[compact] unavailable: no local agent")))

(ert-deftest claude-repl-compact-success-refreshes-cost-asynchronously ()
  (let ((chat-buffer (generate-new-buffer " *compact-chat-test*"))
        (response-buffer (generate-new-buffer " *compact-response-test*"))
        inserted refreshed)
    (unwind-protect
        (progn
          (with-current-buffer chat-buffer
            (setq agent-chat--cost-vendor "claude"
                  agent-chat--session-id "sid-compact"))
          (with-current-buffer response-buffer
            (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n"
                    "{\"ok\":true,\"path\":\"cold\",\"total-cost-usd\":0.09}")
            (setq-local url-http-response-status 200)
            (cl-letf (((symbol-function 'agent-chat-insert-message)
                       (lambda (speaker text) (setq inserted (list speaker text))))
                      ((symbol-function 'agent-chat-refresh-cost-basis!)
                       (lambda (vendor sid) (setq refreshed (list vendor sid)))))
              (claude-repl--compact-response nil chat-buffer)))
          (should (equal inserted
                         '("system" "[compact] ok (cold, $0.09) — ctx will refresh on the next turn")))
          (should (equal refreshed '("claude" "sid-compact"))))
      (when (buffer-live-p chat-buffer) (kill-buffer chat-buffer))
      (when (buffer-live-p response-buffer) (kill-buffer response-buffer)))))

(ert-deftest claude-repl-cost-state-distinguishes-warm-and-cold ()
  (let ((claude-repl-cost-large-context-tokens 200000))
    (let ((warm (claude-repl--cost-state 400000 3599))
          (cold (claude-repl--cost-state 400000 3600)))
      (should (eq (plist-get warm :state) 'warm))
      (should (= (plist-get warm :next-input-cost) 0.2))
      (should (string-match-p "cache is warm" (plist-get warm :advice)))
      (should (eq (plist-get cold :state) 'cold))
      (should (= (plist-get cold :next-input-cost) 4.0))
      (should (string-match-p "durable handoff" (plist-get cold :advice))))))

(ert-deftest claude-repl-usage-context-tokens-sums-billing-fields ()
  (should (= 600
             (claude-repl--usage-context-tokens
              '((input_tokens . 100)
                (cache_read_input_tokens . 200)
                (cache_creation_input_tokens . 300))))))

(ert-deftest claude-repl-latest-usage-record-ignores-non-usage-lines ()
  (let ((path (make-temp-file "claude-repl-cost-")))
    (unwind-protect
        (progn
          (with-temp-file path
            (insert "{\"timestamp\":\"2026-08-19T10:00:00Z\",\"message\":{\"usage\":{\"input_tokens\":123}}}\n")
            (insert "{\"timestamp\":\"2026-08-19T10:01:00Z\",\"type\":\"progress\"}\n"))
          (let ((record (claude-repl--latest-usage-record path)))
            (should (equal (car record) "2026-08-19T10:00:00Z"))
            (should (= (alist-get 'input_tokens (cdr record)) 123))))
      (delete-file path))))

(ert-deftest claude-repl-turn-identity-is-exact ()
  (should (claude-repl--turn-event-matches-p
           "turn-1" '((type . "done") (turn-id . "turn-1"))))
  (should-not (claude-repl--turn-event-matches-p
               "turn-1" '((type . "done") (turn-id . "turn-0"))))
  (should-not (claude-repl--turn-event-matches-p
               "turn-1" '((type . "done")))))

(ert-deftest claude-repl-turn-mismatch-is-visible ()
  (let ((marker (claude-repl--turn-mismatch-marker
                 "turn-current" '((turn-id . "turn-earlier")))))
    (should (string-match-p "reply for an earlier turn" marker))
    (should (string-match-p "turn-current" marker))
    (should (string-match-p "turn-earlier" marker))))

(ert-deftest claude-repl-turn-identity-negotiates-rolling-deployment ()
  (should (eq 'required
              (claude-repl--turn-identity-mode
               '((type . "started") (turn-id . "turn-new")))))
  (should (eq 'legacy
              (claude-repl--turn-identity-mode '((type . "started")))))
  ;; A strict stream still rejects missing or foreign ids; only a stream whose
  ;; first event advertised no capability takes the compatibility path.
  (should-not (claude-repl--turn-event-matches-p
               "turn-new" '((type . "done")))))

(ert-deftest claude-repl-finds-buffer-by-session-id ()
  (let ((buf-a (generate-new-buffer " *claude-session-a*"))
        (buf-b (generate-new-buffer " *claude-session-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-a")
            (setq-local claude-repl-agent-id "claude-a"))
          (with-current-buffer buf-b
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-b")
            (setq-local claude-repl-agent-id "claude-b"))
          (should (eq (claude-repl-find-buffer-by-session-id "sid-a") buf-a))
          (should (eq (claude-repl-find-buffer-by-session-id "sid-b") buf-b))
          (should-not (claude-repl-find-buffer-by-session-id "sid-missing")))
      (when (buffer-live-p buf-a) (kill-buffer buf-a))
      (when (buffer-live-p buf-b) (kill-buffer buf-b)))))

(ert-deftest claude-repl-finds-buffer-by-agent-id ()
  (let ((buf-a (generate-new-buffer " *claude-agent-a*"))
        (buf-b (generate-new-buffer " *claude-agent-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-a")
            (setq-local claude-repl-agent-id "claude-a"))
          (with-current-buffer buf-b
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-b")
            (setq-local claude-repl-agent-id "claude-b"))
          (should (eq (claude-repl-find-buffer-by-agent-id "claude-a") buf-a))
          (should (eq (claude-repl-find-buffer-by-agent-id "claude-b") buf-b))
          (should-not (claude-repl-find-buffer-by-agent-id "claude-missing")))
      (when (buffer-live-p buf-a) (kill-buffer buf-a))
      (when (buffer-live-p buf-b) (kill-buffer buf-b)))))

(ert-deftest claude-repl-stale-duplicate-buffer-is-rejected-before-send ()
  (let ((owner (generate-new-buffer " *claude-owner*"))
        (stale (generate-new-buffer " *claude-stale*")))
    (unwind-protect
        (progn
          (with-current-buffer owner
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-shared")
            (setq-local claude-repl-agent-id "claude-2"))
          (with-current-buffer stale
            (claude-repl-mode)
            (setq-local agent-chat--session-id "sid-shared")
            (setq-local claude-repl-agent-id "claude-6")
            (cl-letf (((symbol-function 'claude-repl--live-agents-response)
                       (lambda ()
                         '((agents . (("claude-2" . ((session-id . "sid-shared")))
                                      ("claude-6" . ((session-id . "sid-shared")))))))))
              (should-error (claude-repl--assert-session-owned-by-current-agent)
                            :type 'user-error))))
      (when (buffer-live-p owner) (kill-buffer owner))
      (when (buffer-live-p stale) (kill-buffer stale)))))

(ert-deftest claude-repl-backfills-first-user-turn-on-session-start ()
  (with-temp-buffer
    (claude-repl-mode)
    (setq-local claude-repl-evidence-url "http://example.test/api/alpha/evidence")
    (setq-local claude-repl-evidence-log-turns t)
    (let (payloads)
      (cl-letf (((symbol-function 'agent-chat-evidence-enabled-p)
                 (lambda (_url) t))
                ((symbol-function 'agent-chat-evidence-fetch-latest-id)
                 (lambda (&rest _) nil))
                ((symbol-function 'agent-chat-evidence-post-entry-id)
                 (lambda (_url _timeout payload)
                   (push payload payloads)
                   (format "e-%d" (length payloads)))))
        (claude-repl--emit-user-turn-evidence! "hello from first turn")
        (should (equal agent-chat--pending-user-turn-text
                       "hello from first turn"))
        (setq-local agent-chat--session-id "sid-1")
        (claude-repl--emit-session-start-evidence! "sid-1")
        (should-not agent-chat--pending-user-turn-text)
        (should (= 2 (length payloads)))
        (let ((session-start (seq-find (lambda (payload)
                                         (equal "session-start"
                                                (alist-get 'event
                                                           (alist-get 'body payload))))
                                       payloads))
              (user-turn (seq-find (lambda (payload)
                                     (equal "chat-turn"
                                            (alist-get 'event
                                                       (alist-get 'body payload))))
                                   payloads)))
          (should session-start)
          (should user-turn)
          (should (equal "sid-1" (alist-get 'session-id user-turn)))
          (should (equal "user" (alist-get 'role (alist-get 'body user-turn))))
          (should (equal "hello from first turn"
                         (alist-get 'text (alist-get 'body user-turn)))))))))

(ert-deftest claude-repl-compact-follow-reports-running-then-outcome ()
  ;; A queued compaction used to leave "[compact] queued" as the buffer's last
  ;; word for its whole run and after it (claude-13, 2026-11-10).
  (with-temp-buffer
    (let (inserted refreshed)
      (cl-letf (((symbol-function 'agent-chat-insert-message)
                 (lambda (_name text) (push text inserted)))
                ((symbol-function 'agent-chat-refresh-cost-basis!)
                 (lambda (&rest args) (push args refreshed))))
        (setq claude-repl--compact-follow
              (list :turn-id "compact-9" :started-at (float-time) :unknown 0))
        (claude-repl--compact-follow-apply "queued" nil)
        (should-not inserted)
        (claude-repl--compact-follow-apply "running" nil)
        (claude-repl--compact-follow-apply "running" nil)
        (should (equal inserted '("[compact] running (turn compact-9)")))
        (claude-repl--compact-follow-apply
         "done" '(:ok t :path "warm" :total-cost-usd 0.38))
        (should (equal (car inserted)
                       "[compact] ok (warm, $0.38) — ctx will refresh on the next turn"))
        (should refreshed)
        (should-not claude-repl--compact-follow)))))

(ert-deftest claude-repl-compact-follow-gives-up-after-repeated-unknown ()
  (with-temp-buffer
    (let (inserted)
      (cl-letf (((symbol-function 'agent-chat-insert-message)
                 (lambda (_name text) (push text inserted))))
        (setq claude-repl--compact-follow
              (list :turn-id "compact-10" :started-at (float-time) :unknown 0))
        (claude-repl--compact-follow-apply "unknown" nil)
        (claude-repl--compact-follow-apply nil nil)
        (should-not inserted)
        (should claude-repl--compact-follow)
        (claude-repl--compact-follow-apply "unknown" nil)
        (should (equal inserted
                       '("[compact] lost track of turn compact-10 — check the next Cooked line")))
        (should-not claude-repl--compact-follow)))))

(ert-deftest claude-repl-compact-does-not-overwrite-live-turnline ()
  (with-temp-buffer
    (let ((agent-chat--pending-process 'live-turn)
          inserted
          started)
      (cl-letf (((symbol-function 'process-live-p)
                 (lambda (process) (eq process 'live-turn)))
                ((symbol-function 'agent-chat-insert-message)
                 (lambda (name text) (push (list name text) inserted)))
                ((symbol-function 'agent-chat-turnline-start)
                 (lambda (&rest args) (setq started args)))
                ((symbol-function 'url-retrieve)
                 (lambda (&rest _args) 'compact-request)))
        (claude-repl-compact)
        (should (equal inserted '(("system" "[compact] requested…"))))
        (should-not started)))))

(ert-deftest claude-repl-compact-follow-holds-outcome-while-a-turn-streams ()
  (with-temp-buffer
    (let (inserted)
      (cl-letf (((symbol-function 'agent-chat-insert-message)
                 (lambda (_name text) (push text inserted))))
        (setq claude-repl--compact-follow
              (list :turn-id "compact-11" :started-at (float-time) :unknown 0))
        (setq-local agent-chat--streaming-started t)
        (claude-repl--compact-follow-apply "done" '(:ok t :path "warm"))
        (should-not inserted)
        (should claude-repl--compact-follow)))))
