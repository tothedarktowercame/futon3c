;;; circus-trace-test.el --- circus-trace-mode gating and bookkeeping -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'circus-trace)

(defvar compilation-history-mode)
(defvar compilation-history-db-file)
;; Defined by circus-modeline, not required here.
(defvar circus-modeline-after-poll-hook nil)

(defun circus-trace-test--data (turn-id)
  "An activity-poll alist whose latest operator turn is TURN-ID."
  `((turn (id . ,turn-id) (turn-label . ,turn-id))))

(defmacro circus-trace-test--with-state (&rest body)
  "Run BODY with fresh trace bookkeeping and a writable fake history DB."
  `(let ((circus-trace--traced (make-hash-table :test #'equal))
         (circus-trace--running 0)
         (circus-trace-max-concurrent 4)
         (compilation-history-mode t)
         (compilation-history-db-file
          (make-temp-file "circus-trace-test-db"))
         (circus-trace-mode t))
     (unwind-protect
         (progn ,@body)
       (when (file-exists-p compilation-history-db-file)
         (delete-file compilation-history-db-file)))))

(ert-deftest circus-trace-new-turn-starts-exactly-one-compilation ()
  (circus-trace-test--with-state
   (let ((starts nil))
     (cl-letf (((symbol-function 'compilation-start)
                (lambda (command)
                  (push command starts)
                  (get-buffer-create "*circus-trace-test-comp*"))))
       (circus-trace--on-poll (circus-trace-test--data "turn-AAAA"))
       (should (= 1 (length starts)))
       (should (string-match-p "circus_trace_turn.py" (car starts)))
       (should (string-match-p "turn-AAAA" (car starts)))
       ;; The same id again starts none.
       (circus-trace--on-poll (circus-trace-test--data "turn-AAAA"))
       (should (= 1 (length starts)))
       ;; A different id starts one more.
       (circus-trace--on-poll (circus-trace-test--data "turn-BBBB"))
       (should (= 2 (length starts)))))))

(ert-deftest circus-trace-mode-refuses-without-compilation-history ()
  (let ((compilation-history-mode nil)
        (circus-trace-mode nil)
        (compilation-history-db-file
         (make-temp-file "circus-trace-test-db")))
    (unwind-protect
        (progn
          (should-error (circus-trace-mode 1) :type 'user-error)
          (should (null circus-trace-mode))
          (should (null (memq #'circus-trace--on-poll
                              circus-modeline-after-poll-hook))))
      (delete-file compilation-history-db-file))))

(ert-deftest circus-trace-concurrency-bound-skips-and-logs ()
  (circus-trace-test--with-state
   (let ((circus-trace-max-concurrent 2)
         (circus-trace--running 2)
         (starts nil))
     (cl-letf (((symbol-function 'compilation-start)
                (lambda (_command)
                  (push t starts)
                  (get-buffer-create "*circus-trace-test-comp2*"))))
       (circus-trace--on-poll (circus-trace-test--data "turn-CCCC"))
       (should (null starts))
       (should (eq 'skipped (gethash "turn-CCCC" circus-trace--traced)))
       ;; A skipped turn is not retried every poll.
       (circus-trace--on-poll (circus-trace-test--data "turn-CCCC"))
       (should (null starts))))))

(ert-deftest circus-trace-finish-frees-a-slot ()
  (circus-trace-test--with-state
   (let ((circus-trace--running 3)
         (buffer (get-buffer-create "*circus-trace-test-finish*")))
     (with-current-buffer buffer
       (add-hook 'compilation-finish-functions
                 (lambda (_buf _msg)
                   (setq circus-trace--running
                         (max 0 (1- circus-trace--running))))
                 nil t)
       (run-hook-with-args 'compilation-finish-functions buffer "finished\n"))
     (should (= 2 circus-trace--running)))))

(provide 'circus-trace-test)
;;; circus-trace-test.el ends here
