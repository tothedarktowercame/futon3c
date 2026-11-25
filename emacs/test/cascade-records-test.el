;;; cascade-records-test.el --- Planted cases for cascade-records.el -*- lexical-binding: t; -*-
;; Runs the real script against a temp log dir (never the live one).
(require 'ert)
(require 'json)
(load (expand-file-name "../cascade-records.el" (file-name-directory (or load-file-name buffer-file-name))))

(defun cascade-records-test--dir ()
  (let* ((dir (make-temp-file "cascade-records-test" t))
         (fx (let ((json-object-type 'alist) (json-key-type 'symbol))
               (json-read-file (expand-file-name "../scripts/cascade_records_b17.json"
                                                 (file-name-directory cascade-records-script))))))
    (with-temp-file (expand-file-name "types.json" dir) (insert (json-encode (alist-get 'types fx))))
    dir))

(defconst cascade-records-test--o1
  '((type . "agent opens artifact") (at . "2026-05-23") (modality . "verified")
    (sentence . ((subject . "agent:jarohen") (verb . "opens")
                 (object . "artifact:github.com/xtdb/xtdb/issues/5637")))
    (roles . ((about . ["benefit:B17"])))
    (evidence . ((pin . "https://api.github.com/repos/xtdb/xtdb/issues/5637")))))

(ert-deftest cascade-records-append-then-exists ()
  (let ((dir (cascade-records-test--dir)))
    (unwind-protect
        (let ((a (cascade-records-append-record cascade-records-test--o1 "joe" dir))
              (b (cascade-records-append-record cascade-records-test--o1 "wm" dir)))
          (should (equal (alist-get 'status a) "appended"))
          (should (equal (alist-get 'status b) "exists"))
          (should (equal (alist-get 'id a) (alist-get 'id b)))
          (should (file-exists-p (expand-file-name "joe.jsonl" dir)))
          (should-not (alist-get 'r1 a)))          ; not the live log: no recompute
      (delete-directory dir t))))

(ert-deftest cascade-records-refusal-carries-the-reason ()
  (let ((dir (cascade-records-test--dir)))
    (unwind-protect
        (let ((r (cascade-records-append-record
                  (cons '(modality . "argued") (assq-delete-all 'modality (copy-alist cascade-records-test--o1)))
                  "joe" dir)))
          (should (equal (alist-get 'status r) "refused"))
          (should (string-match-p "reliability" (alist-get 'why r)))
          (should-not (file-exists-p (expand-file-name "joe.jsonl" dir))))
      (delete-directory dir t))))

(ert-deftest cascade-records-timeout-is-failure ()
  (let ((dir (cascade-records-test--dir))
        (cascade-records-timeout 0.001))
    (unwind-protect
        (should (equal (alist-get 'status (cascade-records-append-record cascade-records-test--o1 "joe" dir))
                       "failed"))
      (delete-directory dir t))))
;;; cascade-records-test.el ends here
