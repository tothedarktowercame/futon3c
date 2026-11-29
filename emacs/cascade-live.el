;;; cascade-live.el --- Read R1 and its records from the running futon3c JVM -*- lexical-binding: t; -*-

;; M-cascade-live-causal, evidence bar E3 ("traversable"): from Emacs, against the JVM,
;; not a log file.  `cascade-live-r1' shows one benefit's R1 over the three axes as the
;; JVM computes it (GET /api/alpha/cascade-live/r1/:benefit); each record it used or
;; could not read is a button to the record (GET /api/alpha/cascade-live/record/:id),
;; and each benefit the record bears on is a button back to that benefit's R1.
;; Read only.  Appending records stays with cascade-records.el.
;; Names: the mode, its map and the refresh command are cascade-live-r1-*, so this file and
;; claude-5's Org view (~/notes/claude-5/cascade-live/cascade-live.el, M-x cascade-live, which
;; also defines cascade-live-mode and cascade-live-refresh) can be loaded together (claude-14,
;; 2026-11-29: loading both made one overwrite the other).

;;; Code:

(require 'json)
(require 'url)
(require 'button)
(require 'subr-x)

(defvar cascade-live-base "http://localhost:7070/api/alpha/cascade-live"
  "Base URL of the Cascade Live routes on the futon3c JVM.")

(defvar-local cascade-live--refresh nil
  "Thunk that redraws the current cascade-live buffer.")

(defun cascade-live--get (path)
  "GET PATH under `cascade-live-base'; return the JSON body as an alist.
Signals an error naming the status when the JVM refuses."
  (let ((url-request-method "GET")
        (url-show-status nil))
    (with-current-buffer (url-retrieve-synchronously (concat cascade-live-base path) t t 30)
      (unwind-protect
          (progn
            (goto-char (point-min))
            (let ((status (and (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)")
                               (string-to-number (match-string 1)))))
              (re-search-forward "\n\n" nil 'move)
              (let ((body (json-parse-buffer :object-type 'alist :array-type 'list
                                             :null-object nil :false-object :false)))
                (unless (eql status 200)
                  (error "cascade-live %s: %s %s" path status
                         (or (alist-get 'error body) (alist-get 'status body) "")))
                body)))
        (kill-buffer)))))

(defun cascade-live--benefit-ids ()
  "Benefit ids the JVM answers for."
  (mapcar (lambda (c) (symbol-name (car c)))
          (alist-get 'benefits (cascade-live--get "/r1"))))

(defun cascade-live--ratio (cell)
  "\"3/7 (0.429)\" from a {ratio, value} CELL."
  (format "%-7s %.3f" (alist-get 'ratio cell) (alist-get 'value cell)))

(defun cascade-live--bar (cell)
  (make-string (round (* 30 (alist-get 'value cell))) ?#))

(defun cascade-live--buffer (name thunk)
  "Show buffer NAME drawn by THUNK; `g' redraws from the JVM."
  (with-current-buffer (get-buffer-create name)
    (cascade-live-r1-mode)
    (setq cascade-live--refresh thunk)
    (cascade-live-r1-refresh)
    (pop-to-buffer (current-buffer))))

(defun cascade-live-r1-refresh ()
  "Redraw this buffer from the JVM."
  (interactive)
  (let ((inhibit-read-only t) (pt (point)))
    (erase-buffer)
    (funcall cascade-live--refresh)
    (goto-char (min pt (point-max)))))

(defun cascade-live--record-button (id &optional suffix)
  (insert "  ")
  (insert-text-button (substring id 0 12)
                      'action (lambda (_) (cascade-live-record id))
                      'help-echo id 'follow-link t)
  (when suffix (insert "  " suffix))
  (insert "\n"))

;;;###autoload
(defun cascade-live-r1 (benefit)
  "Show BENEFIT's R1 over the three axes, as the futon3c JVM computes it now."
  (interactive (list (completing-read "Benefit: " (cascade-live--benefit-ids) nil t)))
  (cascade-live--buffer
   (format "*cascade-live %s*" benefit)
   (lambda ()
     (let ((a (cascade-live--get (concat "/r1/" (url-hexify-string benefit)))))
       (insert (format "R1 for %s  (served by the futon3c JVM; g to re-ask)\n" benefit))
       (insert (format "log %s  calibration %s\n\n"
                       (substring (or (alist-get 'log-hash a) "?") 0 12)
                       (string-join (alist-get 'calibration a) ", ")))
       (if (alist-get 'status a)
           (insert (format "refused: %s\n" (alist-get 'reason a)))
         (dolist (axis '(avail reach habit))
           (insert (format "%s\n" axis))
           (dolist (kv (alist-get axis (alist-get 'marginals a)))
             (insert (format "  %-11s %s %s\n" (car kv) (cascade-live--ratio (cdr kv))
                             (cascade-live--bar (cdr kv)))))
           (insert "\n")))
       (insert (format "used (%d)\n" (length (alist-get 'used a))))
       (dolist (id (alist-get 'used a)) (cascade-live--record-button id))
       (insert (format "\nunread (%d)\n" (length (alist-get 'unread a))))
       (dolist (u (alist-get 'unread a))
         (cascade-live--record-button (alist-get 'id u) (format "%s" (alist-get 'reason u))))))))

;;;###autoload
(defun cascade-live-record (id)
  "Show record ID and how R1 reads it for each benefit it bears on."
  (interactive "sRecord id: ")
  (cascade-live--buffer
   (format "*cascade-live record %s*" (substring id 0 (min 12 (length id))))
   (lambda ()
     (let* ((v (cascade-live--get (concat "/record/" (url-hexify-string id))))
            (r (alist-get 'record v))
            (s (alist-get 'sentence r))
            (pin (alist-get 'pin (alist-get 'evidence r))))
       (insert (format "%s %s %s\n" (alist-get 'subject s) (alist-get 'verb s) (alist-get 'object s)))
       (insert (format "type %s · %s · at %s · recorded %s by %s%s\n"
                       (alist-get 'type r) (alist-get 'modality r) (alist-get 'at r)
                       (alist-get 'recorded-at r) (alist-get 'source r)
                       (if (eq (alist-get 'retracted? v) t) " · RETRACTED" "")))
       (when pin
         (insert "pin ")
         (if (string-match-p "\\`https?://" pin)
             (insert-text-button pin 'action (lambda (_) (browse-url pin)) 'follow-link t)
           (insert pin))
         (insert "\n"))
       (insert (format "id %s\n\nbears on\n" id))
       (dolist (b (alist-get 'bears-on v))
         (let ((bid (alist-get 'benefit b)) (rd (alist-get 'reading b)))
           (insert "  ")
           (insert-text-button bid 'action (lambda (_) (cascade-live-r1 bid)) 'follow-link t)
           (insert (if rd
                       (format "  reads %s = %s at r %s, %s (%s)\n"
                               (alist-get 'axis rd) (alist-get 'value rd)
                               (alist-get 'ratio (alist-get 'r rd))
                               (alist-get 'polarity rd) (alist-get 'calibration rd))
                     (format "  unread: %s\n" (alist-get 'unread b))))))
       (insert "\nrecord\n")
       (insert (json-encode r))
       (insert "\n")))))

(defvar cascade-live-r1-mode-map
  (let ((m (make-sparse-keymap)))
    (set-keymap-parent m button-buffer-map)
    (define-key m "g" #'cascade-live-r1-refresh)
    (define-key m "b" #'cascade-live-r1)
    (define-key m "q" #'quit-window)
    m))

(define-derived-mode cascade-live-r1-mode special-mode "Cascade-Live"
  "Read-only views of R1 and records served by the futon3c JVM.
\\{cascade-live-r1-mode-map}")

(provide 'cascade-live-r1)
;;; cascade-live.el ends here
