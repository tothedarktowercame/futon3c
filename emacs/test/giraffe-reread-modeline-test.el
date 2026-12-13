;;; giraffe-reread-modeline-test.el --- 颈 segment against a planted queue -*- lexical-binding: t; -*-
(require 'ert)
(require 'giraffe-reread-modeline)

(defun grm-test--db (rows)
  "A temp queue holding ROWS of (state claimed-by updated-seconds-ago)."
  (let* ((f (make-temp-file "reread" nil ".sqlite"))
         (db (sqlite-open f))
         (now (* 1000 (float-time))))
    (sqlite-execute db "CREATE TABLE reread_requests (target_id, state, claimed_by,
      requested_at_ms, updated_at_ms, last_error)")
    (dolist (r rows)
      (let ((ms (truncate (- now (* 1000 (nth 2 r))))))
        (sqlite-execute db "INSERT INTO reread_requests VALUES ('E-x',?,?,?,?,NULL)"
                        (list (nth 0 r) (nth 1 r) ms ms))))
    (sqlite-close db)
    f))

(defmacro grm-test--with (rows &rest body)
  (declare (indent 1))
  `(let ((giraffe-reread-modeline-db (grm-test--db ,rows)))
     (unwind-protect (let ((st (giraffe-reread-modeline--stats))) ,@body)
       (delete-file giraffe-reread-modeline-db))))

(ert-deftest grm-idle-shows-last-landing ()
  (grm-test--with '(("landed" "颈-1" 240))
    (should (equal " 颈✓4m" (substring-no-properties (giraffe-reread-modeline--render st))))))

(ert-deftest grm-claim-and-queue ()
  (grm-test--with '(("claimed" "颈-1" 120) ("pending" nil 60) ("pending" nil 30))
    (should (equal " 颈▶2m +2" (substring-no-properties (giraffe-reread-modeline--render st))))))

(ert-deftest grm-stuck-claim-goes-orange ()
  "The case the monitor is for: a reading claimed 40 min ago and still running."
  (grm-test--with '(("claimed" "颈-1" 2400))
    (should (equal '(:foreground "orange")
                   (get-text-property 1 'face (giraffe-reread-modeline--render st))))))

(ert-deftest grm-recent-failure-goes-red-old-one-does-not ()
  (grm-test--with '(("failed" "颈-1" 600) ("failed" "颈-1" 7200) ("landed" "颈-1" 60))
    (let ((s (giraffe-reread-modeline--render st)))
      (should (equal " 颈✓60s ✗1" (substring-no-properties s)))
      (should (eq 'bold (plist-get (get-text-property 1 'face s) :weight))))))

(ert-deftest grm-unreadable-db ()
  (let ((giraffe-reread-modeline-db "/nonexistent/requests.sqlite"))
    (should (equal " 颈?" (substring-no-properties
                            (giraffe-reread-modeline--render (giraffe-reread-modeline--stats)))))))

(provide 'giraffe-reread-modeline-test)
