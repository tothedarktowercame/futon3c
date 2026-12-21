;;; futon-expensive-grant-test.el --- ERT for futon-expensive-grant -*- lexical-binding: t; -*-

;; Batch: emacs -Q --batch -l test/futon-expensive-grant-test.el \
;;   -f ert-run-tests-batch-and-exit
;;
;; Stubs `futon-url-retrieve' (synchronously answering from a fixture table)
;; and `read-passwd', so no Agency and no tty are involved.

(require 'ert)
(require 'cl-lib)
(require 'json)
(add-to-list 'load-path (expand-file-name "../emacs" (file-name-directory load-file-name)))
(require 'futon-expensive-grant)

(defvar feg-test--calls nil
  "List of (:url :method :headers :data-copy :data-ref) per stubbed request.")

(defun feg-test--fake-retrieve (responses)
  "A `futon-url-retrieve' stub answering from RESPONSES.
RESPONSES maps a URL substring to (CODE . JSON-TEXT).  Calls the callback
synchronously in a buffer holding the fabricated response, as url.el does."
  (lambda (url _timeout callback)
    (push (list :url url
                :method url-request-method
                :headers url-request-extra-headers
                :data-copy (and url-request-data (copy-sequence url-request-data))
                :data-ref url-request-data)
          feg-test--calls)
    (let ((entry (cl-find-if (lambda (e) (string-match-p (regexp-quote (car e)) url))
                             responses)))
      (unless entry
        (error "feg-test: no fake response for %s" url))
      (let ((buf (generate-new-buffer " *feg-test-response*")))
        (with-current-buffer buf
          (insert (format "HTTP/1.1 %d X\r\nContent-Type: application/json\r\n\r\n%s"
                          (car (cdr entry)) (cdr (cdr entry))))
          (funcall callback nil))))))

(defun feg-test--zeroed-p (s)
  "True when every character of string S is zero."
  (and (stringp s) (cl-every #'zerop (append s nil))))

(defmacro feg-test--with-stubs (responses password chosen &rest body)
  "Run BODY with the HTTP and prompting stubs in place.
PASSWORD is a string `read-passwd' returns (its identity is preserved so the
test can check it was wiped).  CHOSEN is what `completing-read' returns."
  (declare (indent 3))
  `(let ((feg-test--calls nil)
         (feg-test--messages nil)
         (feg-test--completions nil))
     (cl-letf (((symbol-function 'futon-url-retrieve)
                (feg-test--fake-retrieve ,responses))
               ((symbol-function 'read-passwd)
                (lambda (&rest _) ,password))
               ((symbol-function 'completing-read)
                (lambda (prompt collection &rest _)
                  (push (list prompt collection) feg-test--completions)
                  ,chosen))
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) feg-test--messages))))
       ,@body
       (list :calls feg-test--calls
             :messages feg-test--messages
             :completions feg-test--completions))))

(ert-deftest feg-grant-posts-typed-password-and-wipes-it ()
  (let* ((password (copy-sequence "s3cret-pass"))
         (result (feg-test--with-stubs
                  '(("/api/alpha/agents" . (200 . "{\"ok\":true,\"agents\":{\"codex-1\":{},\"claude-99\":{}}}"))
                    ("/api/alpha/expensive-grants" . (200 . "{\"ok\":true,\"grant\":{\"agent-id\":\"claude-99\",\"session-id\":\"sess-a\"}}")))
                  password "claude-99"
                  (futon-grant-expensive)))
         (calls (plist-get result :calls))
         (post (cl-find-if (lambda (c) (equal "POST" (plist-get c :method))) calls)))
    ;; (a) the grant POST hit the right URL with the right JSON
    (should post)
    (should (string-suffix-p "/api/alpha/expensive-grants" (plist-get post :url)))
    (should (equal '(("Content-Type" . "application/json")) (plist-get post :headers)))
    (let ((body (json-read-from-string
                 (decode-coding-string (plist-get post :data-copy) 'utf-8))))
      (should (equal "claude-99" (alist-get 'agent-id body)))
      (should (equal "s3cret-pass" (alist-get 'password body))))
    (should (equal '("Granted claude-99 session sess-a")
                   (plist-get result :messages)))
    ;; (b) the password string was wiped once the body was built...
    (should (feg-test--zeroed-p password))
    ;; ...and the encoded body was wiped after the request completed.
    (should (feg-test--zeroed-p (plist-get post :data-ref)))))

(ert-deftest feg-grant-bad-password-messages-err-not-password ()
  (let* ((password (copy-sequence "s3cret-pass"))
         (result (feg-test--with-stubs
                  '(("/api/alpha/agents" . (200 . "{\"ok\":true,\"agents\":{\"claude-99\":{}}}"))
                    ("/api/alpha/expensive-grants" . (403 . "{\"ok\":false,\"err\":\"bad-password\",\"error/message\":\"wrong password\"}")))
                  password "claude-99"
                  (futon-grant-expensive)))
         (messages (plist-get result :messages)))
    ;; (c) the refusal names bad-password and never the password
    (should (= 1 (length messages)))
    (should (string-match-p "bad-password" (car messages)))
    (should-not (string-match-p "s3cret" (car messages)))
    (should (feg-test--zeroed-p password))))

(ert-deftest feg-revoke-posts-agent-id-and-needs-no-password ()
  ;; read-passwd must not be called: the stub errors if it is.
  (cl-letf (((symbol-function 'read-passwd)
             (lambda (&rest _) (error "revoke must not read a password"))))
    (let* ((result (feg-test--with-stubs
                    '(("/api/alpha/expensive-grants/revoke" . (200 . "{\"ok\":true,\"revoked\":1}"))
                      ("/api/alpha/expensive-grants" . (200 . "{\"ok\":true,\"grants\":[{\"agent-id\":\"claude-99\",\"session-id\":\"sess-a\",\"revoked-at\":null},{\"agent-id\":\"codex-1\",\"session-id\":\"s-old\",\"revoked-at\":\"2026-12-13T00:00:00Z\"}]}")))
                    nil "claude-99"
                    (futon-revoke-expensive)))
           (calls (plist-get result :calls))
           (completions (plist-get result :completions)))
      ;; (d) only the live grant's agent is offered
      (should (equal '("claude-99") (cadr (car completions))))
      (let ((post (cl-find-if (lambda (c) (equal "POST" (plist-get c :method))) calls)))
        (should post)
        (should (string-suffix-p "/api/alpha/expensive-grants/revoke" (plist-get post :url)))
        (let ((body (json-read-from-string
                     (decode-coding-string (plist-get post :data-copy) 'utf-8))))
          (should (equal "claude-99" (alist-get 'agent-id body)))
          (should-not (alist-get 'password body))))
      (should (equal '("Revoke: 1 grant(s) revoked") (plist-get result :messages))))))

;; Two live grants and one already revoked: one revoke POST per live agent,
;; none for the revoked one, and none at all when Joe answers no.
(defconst feg-test--two-live
  '(("/api/alpha/expensive-grants/revoke" . (200 . "{\"ok\":true,\"revoked\":1}"))
    ("/api/alpha/expensive-grants" . (200 . "{\"ok\":true,\"grants\":[{\"agent-id\":\"claude-99\",\"session-id\":\"sess-a\",\"revoked-at\":null},{\"agent-id\":\"codex-1\",\"session-id\":\"s-old\",\"revoked-at\":\"2026-12-13T00:00:00Z\"},{\"agent-id\":\"codex-7\",\"session-id\":\"s7\",\"revoked-at\":null}]}"))))

(defun feg-test--revoked-ids (calls)
  (sort (mapcar (lambda (c)
                  (alist-get 'agent-id
                             (json-read-from-string
                              (decode-coding-string (plist-get c :data-copy) 'utf-8))))
                (cl-remove-if-not (lambda (c) (equal "POST" (plist-get c :method))) calls))
        #'string<))

(ert-deftest feg-revoke-all-posts-once-per-live-agent ()
  (cl-letf (((symbol-function 'read-passwd)
             (lambda (&rest _) (error "revoke must not read a password")))
            ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
    (let ((result (feg-test--with-stubs feg-test--two-live nil nil
                    (futon-grant-revoke-all))))
      (should (equal '("claude-99" "codex-7")
                     (feg-test--revoked-ids (plist-get result :calls))))
      (should-not (plist-get result :completions)))))

(ert-deftest feg-revoke-all-declined-posts-nothing ()
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
    (let ((result (feg-test--with-stubs feg-test--two-live nil nil
                    (futon-grant-revoke-all))))
      (should-not (feg-test--revoked-ids (plist-get result :calls)))
      (should (equal '("Revoke all: cancelled, nothing revoked")
                     (plist-get result :messages))))))

(provide 'futon-expensive-grant-test)
;;; futon-expensive-grant-test.el ends here
