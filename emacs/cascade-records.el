;;; cascade-records.el --- Append a record to Cascade Live's record log -*- lexical-binding: t; -*-

;; Joe's entry point to the record log (M-cascade-live-causal; claude-5, 2026-11-25).
;; Writers append records, never beliefs; R1 is recomputed from the log.  This file builds one
;; record and hands it to the same entry point every writer uses,
;; futon3c/scripts/cascade_records.py append, which validates it (declared type, endpoint
;; prefixes, modality and reliability, the absence rule), computes its content-hash id, appends
;; it to <writer>.jsonl, and recomputes R1 when the log is the live one.  Nothing is validated
;; here that the script does not validate: a refusal comes back with the script's reason.
;;
;;   M-x cascade-records-append   prompts for one record and appends it as `cascade-records-writer'
;;   M-x cascade-records-bpw      shows ※ b p w for a benefit

(require 'json)
(require 'subr-x)

(defvar cascade-records-script
  (expand-file-name "../scripts/cascade_records.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The record log's entry point.")

(defvar cascade-records-dir (expand-file-name "~/storage/cascade-live/records")
  "The record log directory (types.json, A/, <writer>.jsonl).")

(defvar cascade-records-writer "joe"
  "Who the records appended from this Emacs are written as.")

(defvar cascade-records-timeout 60
  "Seconds before the append (including R1's recompute) counts as failed.")

(defun cascade-records--run (args &optional input)
  "Run the script with ARGS, INPUT on stdin; return (EXIT . STDOUT).  Times out as failure."
  (with-temp-buffer
    (let* ((process-environment process-environment)
           (exit (if input
                     (let ((in (make-temp-file "cascade-record" nil ".json" input)))
                       (unwind-protect
                           (apply #'call-process "timeout" in t nil
                                  (number-to-string cascade-records-timeout)
                                  "python3" cascade-records-script args)
                         (delete-file in)))
                   (apply #'call-process "timeout" nil t nil
                          (number-to-string cascade-records-timeout)
                          "python3" cascade-records-script args))))
      (cons exit (buffer-string)))))

(defun cascade-records-append-record (record &optional writer dir)
  "Append RECORD (an alist) as WRITER to DIR.  Return the script's reply as an alist.
The reply's `status' is \"appended\", \"exists\" or \"refused\" (with `why'); after an append
to the live log it carries `r1' (or `r1-error').  A timeout or crash returns status \"failed\"."
  (let* ((res (cascade-records--run
               (list "append" "--writer" (or writer cascade-records-writer)
                     "--dir" (or dir cascade-records-dir))
               (json-encode record)))
         (out (string-trim (cdr res))))
    (condition-case nil
        (let ((json-object-type 'alist) (json-key-type 'symbol))
          (json-read-from-string (car (last (split-string out "\n" t)))))
      (error `((status . "failed") (exit . ,(car res)) (output . ,out))))))

(defun cascade-records--types (dir)
  (let ((json-object-type 'alist) (json-key-type 'string))
    (json-read-file (expand-file-name "types.json" dir))))

(defun cascade-records--endpoint (prompt kind)
  (let ((v (read-string (format "%s (%s:...): " prompt kind))))
    (if (string-prefix-p (concat kind ":") v) v (concat kind ":" v))))

(defun cascade-records-append ()
  "Prompt for one record and append it to the live log as `cascade-records-writer'."
  (interactive)
  (let* ((types (cascade-records--types cascade-records-dir))
         (type (completing-read "Sentence type: " (mapcar #'car types) nil t))
         (ty (cdr (assoc type types)))
         (subject (cascade-records--endpoint "Subject" (alist-get "subject-kind" ty nil nil #'equal)))
         (object (cascade-records--endpoint "Object" (alist-get "object-kind" ty nil nil #'equal)))
         (from (read-string "Event date (YYYY-MM-DD): " (format-time-string "%F")))
         (to (read-string "...to (blank for one date): "))
         (modality (completing-read "Modality: " '("verified" "argued") nil t))
         (reliability (when (equal modality "argued")
                        `((value . ,(read-number "Reliability (0-1): "))
                          (origin . ,(read-string "Reliability origin: " "placeholder")))))
         (absent (y-or-n-p "Is this an absence (nothing seen)? "))
         (absence (when absent
                    `((source . ,(cascade-records--endpoint "Source searched" "source"))
                      (searched . ((from . ,(read-string "Searched from: "))
                                   (to . ,(read-string "Searched to: ")))))))
         (about (read-string "About benefit(s), space-separated (benefit:B..), blank for none: "))
         (product (read-string "Product (product:...), blank for none: "))
         (pin (read-string "Evidence pin (URL, sha, doc@rev): "))
         (note (read-string "Note (optional): "))
         (roles (append (unless (string-empty-p about) `((about . ,(vconcat (split-string about)))))
                        (unless (string-empty-p product) `((product . ,product)))))
         (record (append `((type . ,type)
                           (sentence . ((subject . ,subject)
                                        (verb . ,(alist-get "verb" ty nil nil #'equal))
                                        (object . ,object)))
                           (at . ,(if (string-empty-p to) from `((from . ,from) (to . ,to))))
                           (modality . ,modality)
                           (evidence . ((pin . ,pin))))
                         (when reliability `((reliability . ,reliability)))
                         (when absent `((polarity . "absent") (absence . ,absence)))
                         (when roles `((roles . ,roles)))
                         (unless (string-empty-p note) `((note . ,note)))))
         (reply (cascade-records-append-record record)))
    (message "cascade-records: %s%s"
             (alist-get 'status reply)
             (cond ((alist-get 'why reply) (format " — %s" (alist-get 'why reply)))
                   ((alist-get 'r1-error reply) (format "; R1 recompute failed: %s"
                                                        (alist-get 'r1-error reply)))
                   (t (format " %s" (substring (or (alist-get 'id reply) "") 0
                                               (min 12 (length (or (alist-get 'id reply) ""))))))))
    reply))

(defun cascade-records-bpw (benefit)
  "Show ※ b p w for BENEFIT (e.g. benefit:B17): products that bear on it, ways, context."
  (interactive "sBenefit (benefit:B..): ")
  (let ((res (cascade-records--run (list "bpw" benefit "--dir" cascade-records-dir))))
    (with-current-buffer (get-buffer-create "*cascade ※ b p w*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (cdr res))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

(provide 'cascade-records)
;;; cascade-records.el ends here
