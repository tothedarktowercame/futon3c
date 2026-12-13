;;; giraffe-reread-modeline.el --- 颈: Giraffe reread queue in the modeline -*- lexical-binding: t; -*-

;; One modeline segment for the Giraffe reread service (颈 seats).  Reads
;; the service's SQLite queue read-only, once a minute, never on redisplay.
;;
;;   颈✓4m          nothing waiting; last landing 4 min ago
;;   颈▶2m +3       a reading claimed 2 min ago, 3 more waiting
;;   颈✗2           2 failures in the last hour (red)
;;
;; Orange when a claim or the oldest waiting item is older than
;; `giraffe-reread-modeline-slow'.  mouse-1 lists the latest requests.

;;; Code:

(require 'cl-lib)

(defcustom giraffe-reread-modeline-db
  (expand-file-name "~/.local/state/futon3c/giraffe-reread/requests.sqlite")
  "The reread queue database."
  :type 'file :group 'session-mode)

(defcustom giraffe-reread-modeline-slow 1800
  "Seconds after which a claim or a waiting item shows orange."
  :type 'integer :group 'session-mode)

(defvar giraffe-reread-modeline--text nil "Segment text, refreshed by the timer.")
(defvar giraffe-reread-modeline--timer nil)

(defun giraffe-reread-modeline--query (sql)
  (let ((db (sqlite-open giraffe-reread-modeline-db t)))
    (unwind-protect (sqlite-select db sql) (sqlite-close db))))

(defun giraffe-reread-modeline--ago (ms)
  "Compact age of epoch-millisecond MS."
  (if (null ms) "—"
    (let ((s (- (float-time) (/ ms 1000.0))))
      (cond ((< s 90) (format "%ds" (round s)))
            ((< s 5400) (format "%dm" (round (/ s 60))))
            ((< s 172800) (format "%dh" (round (/ s 3600))))
            (t (format "%dd" (round (/ s 86400))))))))

(defun giraffe-reread-modeline--stats ()
  "Plist of queue facts, or nil when the database cannot be read."
  (ignore-errors
    (let* ((hour-ago (* 1000 (- (float-time) 3600)))
           (row (car (giraffe-reread-modeline--query
                      (format "SELECT
  (SELECT count(*) FROM reread_requests WHERE state='pending'),
  (SELECT min(requested_at_ms) FROM reread_requests WHERE state='pending'),
  (SELECT min(updated_at_ms) FROM reread_requests WHERE state='claimed'),
  (SELECT group_concat(DISTINCT claimed_by) FROM reread_requests WHERE state='claimed'),
  (SELECT max(updated_at_ms) FROM reread_requests WHERE state='landed'),
  (SELECT count(*) FROM reread_requests WHERE state='failed' AND updated_at_ms > %d)"
                              (truncate hour-ago))))))
      (cl-destructuring-bind (pending oldest claimed-at claimers landed-at failed) row
        (list :pending pending :oldest oldest :claimed-at claimed-at
              :claimers claimers :landed-at landed-at :failed failed)))))

(defun giraffe-reread-modeline--render (st)
  "Segment for stats plist ST (nil means unreadable)."
  (if (null st)
      (propertize " 颈?" 'face '(:foreground "orange")
                  'help-echo "Giraffe reread queue unreadable")
    (let* ((now-ms (* 1000 (float-time)))
           (slow (* 1000 giraffe-reread-modeline-slow))
           (claimed (plist-get st :claimed-at))
           (pending (plist-get st :pending))
           (failed (plist-get st :failed))
           (late (or (and claimed (> (- now-ms claimed) slow))
                     (and (plist-get st :oldest) (> (- now-ms (plist-get st :oldest)) slow))))
           (text (concat " 颈"
                         (if claimed
                             (concat "▶" (giraffe-reread-modeline--ago claimed))
                           (concat "✓" (giraffe-reread-modeline--ago (plist-get st :landed-at))))
                         (if (> pending 0) (format " +%d" pending) "")
                         (if (> failed 0) (format " ✗%d" failed) ""))))
      (propertize text
                  'face (cond ((> failed 0) '(:foreground "red" :weight bold))
                              (late '(:foreground "orange"))
                              (t nil))
                  'mouse-face 'mode-line-highlight
                  'local-map (let ((m (make-sparse-keymap)))
                               (define-key m [mode-line mouse-1] #'giraffe-reread-modeline-list)
                               m)
                  'help-echo (format "Giraffe reread (颈)\nreading now: %s\nwaiting: %d\nlast landed: %s ago\nfailed last hour: %d\nmouse-1: latest requests"
                                     (or (plist-get st :claimers) "none") pending
                                     (giraffe-reread-modeline--ago (plist-get st :landed-at))
                                     failed)))))

(defun giraffe-reread-modeline-refresh ()
  "Re-read the queue and redraw the segment."
  (interactive)
  (setq giraffe-reread-modeline--text
        (giraffe-reread-modeline--render (giraffe-reread-modeline--stats)))
  (force-mode-line-update t))

(defun giraffe-reread-modeline-list ()
  "Show the 20 most recently updated reread requests."
  (interactive)
  (let ((rows (giraffe-reread-modeline--query
               "SELECT updated_at_ms, state, claimed_by, target_id, coalesce(last_error,'')
                  FROM reread_requests ORDER BY updated_at_ms DESC LIMIT 20")))
    (with-current-buffer (get-buffer-create "*颈 reread*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%-6s %-10s %-8s %s\n" "age" "state" "seat" "target"))
        (dolist (r rows)
          (insert (format "%-6s %-10s %-8s %s %s\n"
                          (giraffe-reread-modeline--ago (nth 0 r)) (nth 1 r)
                          (or (nth 2 r) "") (nth 3 r)
                          (if (string-empty-p (nth 4 r)) ""
                            (truncate-string-to-width (nth 4 r) 60)))))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

;;;###autoload
(define-minor-mode giraffe-reread-modeline-mode
  "Show the Giraffe reread queue (颈) in the modeline."
  :global t :group (quote session-mode)
  (when giraffe-reread-modeline--timer (cancel-timer giraffe-reread-modeline--timer))
  (setq giraffe-reread-modeline--timer nil)
  (setq global-mode-string (delete '(:eval giraffe-reread-modeline--text)
                                   (if (listp global-mode-string) global-mode-string
                                     (list global-mode-string))))
  (when giraffe-reread-modeline-mode
    (add-to-list 'global-mode-string '(:eval giraffe-reread-modeline--text) t)
    (setq giraffe-reread-modeline--timer
          (run-with-timer 0 60 #'giraffe-reread-modeline-refresh))))

(provide 'giraffe-reread-modeline)
;;; giraffe-reread-modeline.el ends here
