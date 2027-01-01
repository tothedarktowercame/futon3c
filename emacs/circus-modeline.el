;;; circus-modeline.el --- the REPL Circus as one mode-line block -*- lexical-binding: t; -*-

;; Joe, 2027-01-01: "get all of the REPL Circus animals represented in the
;; modeline in one block, so that they light up when the corresponding agent
;; is active.  That way I can monitor circus performance."
;;
;;   驴象狗馬猴颈蜴
;;
;; 蜴 (M-winged-serpent) mines new turn analyses into 驴's pattern graph
;; every 10 minutes (futon3c.circus.serpent).  Each glyph is
;;   bold green   running now, or ran since the last poll
;;   red          its latest run, or its work on the latest turn, failed
;;   orange       its work on the latest turn is pending after 15 minutes
;;   plain        worked in the last 15 minutes
;;   grey         idle
;; 象 also keeps the old lighter's meaning for this buffer: struck through
;; while turns are captured but not sent (象-off, the Codex autorunner), red
;; while interpretation is failing, and the 象 trace's coloured ! marks.
;; 颈 is read from the Giraffe reread queue (giraffe-reread-modeline.el).
;;
;; Data: GET /api/alpha/circus/activity (futon3c.circus.routes), polled
;; asynchronously every `circus-modeline-interval' seconds, one request at a
;; time; never on redisplay.  `C-c l ? c' explains the block.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'url)

(defvar session-mode--analysis-health)
(defvar session-mode--analysis-health-detail)
(defvar session-mode--xiang-off)
(defvar codex-repl--autorunner-enabled)
(defvar giraffe-reread-modeline--text)
(declare-function giraffe-reread-modeline--stats "giraffe-reread-modeline")
(declare-function xiang-trace--modeline-segment "xiang-trace")

(defcustom circus-modeline-url "http://127.0.0.1:7070/api/alpha/circus/activity"
  "Where the Circus activity is read."
  :type 'string :group 'session-mode)

(defcustom circus-modeline-interval 10
  "Seconds between polls."
  :type 'number :group 'session-mode)

(defcustom circus-modeline-late-after 900
  "Seconds after which a pending turn step shows orange (the 15-minute
service level of E-circus-in-practice)."
  :type 'integer :group 'session-mode)

(defconst circus-modeline-animals
  '((lu      "驴" "donkey: patterns for operator turns" "驴-" lu)
    (xiang   "象" "elephant: reading of operator turns" "象-" nil)
    (dog     "狗" "dog: memories for agent turns"       nil dog)
    (ma      "馬" "horse: tensions on agent replies"    "馬-" ma)
    (hou     "猴" "monkey: operator focus"              nil hou)
    (giraffe "颈" "neck: Giraffe rereads"               "颈-" nil)
    (serpent "蜴" "winged serpent: keeps 驴's pattern graph current" nil serpent))
  "Key, glyph, gloss, seat prefix and activity key, in mode-line order.")

(defconst circus-modeline-colours
  '((active  (:foreground "green yellow" :weight bold) "running now, or ran since the last poll")
    (failed  (:foreground "red" :weight bold)          "the latest run, or its work on the latest turn, failed")
    (late    (:foreground "orange")                    "its work on the latest turn is pending after 15 minutes")
    (worked  nil                                       "worked in the last 15 minutes")
    (idle    (:foreground "gray45")                    "idle"))
  "State, face and meaning; read by the block and by `circus-modeline-explain'.")

(defvar circus-modeline--data nil "The last parsed response (alist), or nil.")
(defvar circus-modeline--error nil "The last poll error, or nil.")
(defvar circus-modeline--polled-at nil "`float-time' of the last good poll.")
(defvar circus-modeline--previous-at nil "`float-time' of the poll before it.")
(defvar circus-modeline--busy nil "Non-nil while a request is out.")
(defvar circus-modeline--timer nil)
(defvar circus-modeline--giraffe nil
  "Reread-queue stats read at the last poll; never read on redisplay.")

(defvar circus-modeline--map
  (let ((m (make-sparse-keymap)))
    (define-key m [mode-line mouse-1] #'circus-modeline-explain)
    m))

;;; Polling

(defvar circus-modeline-after-poll-hook nil
  "Abnormal hook run with the parsed activity alist after each successful
poll (e.g. circus-trace-mode).  Runs inside the url-retrieve callback:
hook functions must never block.")

(defun circus-modeline--handle (status buffer)
  "Parse the response in BUFFER; STATUS is `url-retrieve''s."
  (unwind-protect
      (condition-case err
          (if-let* ((e (plist-get status :error)))
              (setq circus-modeline--error (format "%s" e))
            (with-current-buffer buffer
              (goto-char (point-min))
              (re-search-forward "\r?\n\r?\n" nil t)
              (setq circus-modeline--data
                    (json-parse-buffer :object-type 'alist :array-type 'list
                                       :null-object nil :false-object nil)
                    circus-modeline--error nil
                    circus-modeline--previous-at circus-modeline--polled-at
                    circus-modeline--polled-at (float-time))
              ;; circus-trace-mode hangs off this hook; a hook failure must
              ;; look like a hook failure, not a poll failure.
              (condition-case hook-err
                  (run-hook-with-args 'circus-modeline-after-poll-hook
                                      circus-modeline--data)
                (error (setq circus-modeline--error
                             (format "after-poll hook: %s"
                                     (error-message-string hook-err)))))))
        (error (setq circus-modeline--error (error-message-string err))))
    (setq circus-modeline--busy nil)
    (when (buffer-live-p buffer) (kill-buffer buffer))
    (force-mode-line-update t)))

(defun circus-modeline-poll ()
  "Ask for the Circus activity once, asynchronously."
  (interactive)
  (setq circus-modeline--giraffe
        (and (fboundp 'giraffe-reread-modeline--stats)
             (ignore-errors (giraffe-reread-modeline--stats))))
  (unless circus-modeline--busy
    (setq circus-modeline--busy (float-time))
    (condition-case err
        (let ((url-request-method "GET"))
          (url-retrieve circus-modeline-url
                        (lambda (status)
                          (circus-modeline--handle status (current-buffer)))
                        nil t t))
      (error (setq circus-modeline--busy nil
                   circus-modeline--error (error-message-string err)))))
  ;; A request that never answered must not stop the polling for good.
  (when (and circus-modeline--busy (> (- (float-time) circus-modeline--busy) 60))
    (setq circus-modeline--busy nil)))

;;; State of one animal

(defun circus-modeline--get (alist &rest keys)
  "Walk ALIST by KEYS (symbols)."
  (let ((v alist))
    (dolist (k keys v) (setq v (and (listp v) (alist-get k v))))))

(defun circus-modeline--seats (prefix)
  "Seat rows whose id starts with PREFIX."
  (and prefix
       (cl-remove-if-not (lambda (s) (string-prefix-p prefix (or (alist-get 'id s) "")))
                         (alist-get 'seats circus-modeline--data))))

(defvar circus-modeline--time-cache (make-hash-table :test 'equal)
  "ISO timestamp string -> epoch seconds.
Every build of the block compares each seat's `last_active' per animal; with
hundreds of seats that was thousands of `date-to-time' parses per build, and
the parses were a large share of the garbage in Joe's Emacs (memory profile,
2027-01-01 17:46).")

(defun circus-modeline--seconds (at)
  "Epoch seconds of ISO timestamp AT, parsed once; signals on a bad AT."
  (or (gethash at circus-modeline--time-cache)
      (progn
        (when (> (hash-table-count circus-modeline--time-cache) 4096)
          (clrhash circus-modeline--time-cache))
        (puthash at (float-time (date-to-time at)) circus-modeline--time-cache))))

(defun circus-modeline--turn-age ()
  "Seconds since the latest turn was recorded, or nil."
  (when-let* ((at (circus-modeline--get circus-modeline--data 'turn 'recorded)))
    (ignore-errors (- (float-time) (circus-modeline--seconds at)))))

(defun circus-modeline--state (row)
  "Return (STATE . FACTS) for animal ROW of `circus-modeline-animals'.
FACTS is a list of strings for the tooltip."
  (pcase-let* ((`(,key ,_glyph ,_gloss ,prefix ,akey) row)
               (act (and akey (circus-modeline--get circus-modeline--data 'animals akey)))
               (seats (circus-modeline--seats prefix))
               (busy-seats (cl-remove-if-not (lambda (s) (equal (alist-get 'status s) "invoking")) seats))
               (turn (circus-modeline--get circus-modeline--data 'turn 'statuses key))
               (tstatus (alist-get 'status turn))
               (recent (alist-get 'recent act))
               (last-end (alist-get 'last-end-ms act))
               (since-poll (and last-end circus-modeline--previous-at
                                (> (/ last-end 1000.0) circus-modeline--previous-at)))
               (seat-ages (delq nil (mapcar (lambda (s)
                                              (when-let* ((at (alist-get 'last-active s)))
                                                (ignore-errors
                                                  (- (float-time) (circus-modeline--seconds at)))))
                                            seats)))
               (seat-since-poll (and circus-modeline--previous-at
                                     (cl-some (lambda (a) (< a (- (float-time) circus-modeline--previous-at)))
                                              seat-ages)))
               (seat-recent (cl-some (lambda (a) (< a circus-modeline-late-after)) seat-ages))
               (last-pair (car (last recent)))
               (gst (and (eq key 'giraffe) circus-modeline--giraffe))
               (g-failed (and gst (> (or (plist-get gst :failed) 0) 0)))
               (g-claimed (and gst (plist-get gst :claimed-at)))
               (g-landed (and gst (plist-get gst :landed-at)))
               (age (circus-modeline--turn-age))
               (facts
                (delq nil
                      (list
                       (when act (format "in flight: %d; last 15 min: %d runs, %d failed"
                                         (or (alist-get 'in-flight act) 0) (length recent)
                                         (cl-count-if-not #'cadr recent)))
                       (when-let* ((err (circus-modeline--get act 'last-outcome 'error)))
                         (format "last error: %s" err))
                       (when seats
                         (format "seats: %s"
                                 (mapconcat (lambda (s) (format "%s %s" (alist-get 'id s) (alist-get 'status s)))
                                            seats ", ")))
                       (when turn (format "latest turn: %s%s" tstatus
                                          (if (alist-get 'field turn)
                                              (format " (%s)" (alist-get 'field turn)) "")))
                       (when gst (format "reread queue: %d waiting, %d failed in the hour%s"
                                         (or (plist-get gst :pending) 0) (or (plist-get gst :failed) 0)
                                         (if g-claimed " — reading now" "")))))))
    (cons
     (cond
      ((or (> (or (alist-get 'in-flight act) 0) 0) busy-seats since-poll seat-since-poll g-claimed)
       'active)
      ((or (and last-pair (not (cadr last-pair))) (equal tstatus "failed") g-failed) 'failed)
      ((and (equal tstatus "pending") age (> age circus-modeline-late-after)) 'late)
      ((or recent seat-recent (equal tstatus "done")
           (and g-landed (< (- (* 1000 (float-time)) g-landed) (* 1000 circus-modeline-late-after))))
       'worked)
      (t 'idle))
     facts)))

;;; Drawing

(defun circus-modeline--xiang-local ()
  "This buffer's 象 lighter state: `off', `failing' or nil."
  (cond ((or (bound-and-true-p session-mode--xiang-off)
             (bound-and-true-p codex-repl--autorunner-enabled))
         'off)
        ((eq (bound-and-true-p session-mode--analysis-health) 'failing) 'failing)))

(defun circus-modeline--glyph (row)
  (pcase-let* ((`(,key ,glyph ,gloss ,_ ,_) row)
               (`(,state . ,facts) (circus-modeline--state row))
               (local (and (eq key 'xiang) (circus-modeline--xiang-local)))
               (face (copy-sequence (nth 1 (assq state circus-modeline-colours)))))
    (when (eq local 'failing) (setq face (list :foreground "red" :weight 'bold)))
    (when (eq local 'off) (setq face (append face (list :strike-through t))))
    (propertize glyph
                'face face
                'mouse-face 'mode-line-highlight
                'local-map circus-modeline--map
                'help-echo
                (concat (format "%s %s — %s" glyph gloss
                                (nth 2 (assq state circus-modeline-colours)))
                        (mapconcat (lambda (f) (concat "\n  " f)) facts "")
                        (pcase local
                          ('off "\n  this buffer: turns are captured, not sent")
                          ('failing (format "\n  this buffer: interpretation is failing%s"
                                            (if (bound-and-true-p session-mode--analysis-health-detail)
                                                (concat " — " session-mode--analysis-health-detail) ""))))
                        "\nmouse-1: explain the block (C-c l ? c)"))))

(defvar circus-modeline--segment-cache (make-hash-table :test #'equal)
  "Block strings already built, keyed by everything the block depends on.")

(defvar circus-modeline--segment-cache-epoch nil
  "The poll and time bucket the cache was built for.")

(defun circus-modeline--segment ()
  "The block, built at most once per poll, 5 s and buffer-local state.
The mode line evaluates this for every window on every redisplay.  Built
afresh each time it allocated 17,000 conses and 458 strings per call, about
80% of the desk Emacs's allocation, with a 1.1 s collection every 2-3 s
(claude-3, 2027-01-01)."
  (let ((epoch (list circus-modeline--polled-at circus-modeline--error
                     (floor (float-time) 5))))
    (unless (equal epoch circus-modeline--segment-cache-epoch)
      (clrhash circus-modeline--segment-cache)
      (setq circus-modeline--segment-cache-epoch epoch))
    (let ((key (list (circus-modeline--xiang-local)
                     (and (fboundp 'xiang-trace--modeline-segment)
                          (ignore-errors (xiang-trace--modeline-segment))))))
      (or (gethash key circus-modeline--segment-cache)
          (puthash key (circus-modeline--segment-1)
                   circus-modeline--segment-cache)))))

(defun circus-modeline--segment-1 ()
  "Build the block, e.g. \" 驴象狗馬猴颈蜴\"."
  (if (and (null circus-modeline--data) circus-modeline--error)
      (propertize " 驴象狗馬猴颈蜴?" 'face '(:foreground "gray45")
                  'help-echo (concat "Circus activity unreadable: " circus-modeline--error))
    (concat " "
            (mapconcat
             (lambda (row)
               (concat (circus-modeline--glyph row)
                       (if (and (eq (car row) 'xiang) (fboundp 'xiang-trace--modeline-segment))
                           (or (ignore-errors (xiang-trace--modeline-segment)) "")
                         "")))
             circus-modeline-animals "")
            (if circus-modeline--error
                (propertize "?" 'help-echo (concat "last poll failed: " circus-modeline--error))
              ""))))

;;; Explainer

(defun circus-modeline-explain ()
  "Explain the Circus block and show each animal's state now (`C-c l ? c')."
  (interactive)
  (with-help-window "*Circus*"
    (with-current-buffer standard-output
      (insert "The REPL Circus in the mode line\n\nColours:\n")
      (dolist (c circus-modeline-colours)
        (insert "  " (propertize "象" 'face (nth 1 c))
                (format "  %-7s %s\n" (car c) (nth 2 c))))
      (insert "  " (propertize "象" 'face '(:strike-through t))
              "  struck   this buffer captures turns but does not send them\n")
      (insert "\n象 keeps the 象 trace's ! marks after it (C-c l ? x explains them).\n"
              "蜴 runs a pass every 10 minutes; red means a pass failed or a\n"
              "shrunken graph was refused (M-winged-serpent).\n\nNow:\n")
      (dolist (row circus-modeline-animals)
        (pcase-let ((`(,state . ,facts) (circus-modeline--state row)))
          (insert "  " (propertize (nth 1 row) 'face (nth 1 (assq state circus-modeline-colours)))
                  (format " %-7s %s\n" state (nth 2 row)))
          (dolist (f facts) (insert "             " f "\n"))))
      (when-let* ((turn (alist-get 'turn circus-modeline--data)))
        (insert (format "\nLatest operator turn: %s (%s), session %s, recorded %s\n"
                        (alist-get 'id turn) (alist-get 'turn-label turn)
                        (alist-get 'session turn) (alist-get 'recorded turn))))
      (insert (format "Last poll: %s%s\n"
                      (if circus-modeline--polled-at
                          (format "%ds ago" (round (- (float-time) circus-modeline--polled-at)))
                        "never")
                      (if circus-modeline--error (concat "; error: " circus-modeline--error) ""))))))

;;; Mode

(defvar circus-modeline--saved-xiang-lighter nil)

;;;###autoload
(define-minor-mode circus-modeline-mode
  "Show the REPL Circus (驴象狗馬猴颈蜴) as one block in the mode line.
Replaces the separate 象 lighter and 颈 segment while on."
  :global t :group 'session-mode
  (when circus-modeline--timer (cancel-timer circus-modeline--timer))
  (setq circus-modeline--timer nil)
  (let ((gms (if (listp global-mode-string) global-mode-string (list global-mode-string)))
        (entry '(:eval (circus-modeline--segment)))
        (giraffe '(:eval giraffe-reread-modeline--text))
        (xiang (assq 'session-mode-turn-tags-mode minor-mode-alist)))
    (setq gms (delete entry gms))
    (if circus-modeline-mode
        (progn
          (setq gms (append (delete giraffe gms) (list entry)))
          (when (and xiang (not circus-modeline--saved-xiang-lighter))
            (setq circus-modeline--saved-xiang-lighter (cdr xiang))
            (setcdr xiang '(""))))
      (when (and (boundp 'giraffe-reread-modeline-mode) giraffe-reread-modeline-mode)
        (setq gms (append gms (list giraffe))))
      (when (and xiang circus-modeline--saved-xiang-lighter)
        (setcdr xiang circus-modeline--saved-xiang-lighter)
        (setq circus-modeline--saved-xiang-lighter nil)))
    (setq global-mode-string gms))
  (when circus-modeline-mode
    (setq circus-modeline--timer
          (run-with-timer 0 circus-modeline-interval #'circus-modeline-poll)))
  (force-mode-line-update t))

(provide 'circus-modeline)
;;; circus-modeline.el ends here
