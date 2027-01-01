;;; repl-frame-eviction-test.el --- REPL frames leave memory once stored -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'claude-repl)
(require 'codex-repl)

;; Joe's Emacs, 2027-01-01: every closed turn's frame (full assistant text
;; and events) stayed in a per-buffer table, about 110 MB of live heap across
;; the REPL buffers, which lengthened every GC pause.  The SQLite store
;; already holds each frame.

(ert-deftest claude-repl-keeps-only-the-newest-closed-frames ()
  (let* ((dir (make-temp-file "claude-frames-" t))
         (claude-repl-frame-store-file (expand-file-name "frames.sqlite3" dir)))
    (with-temp-buffer
      (setq-local claude-repl--frame-db nil)
      (unwind-protect
          (let ((ids nil))
            (dotimes (i 10)
              (push (claude-repl--open-frame (format "prompt %d" i)) ids)
              (claude-repl--frame-append-text (make-string 1000 ?x))
              (claude-repl--close-frame "done"))
            (let ((open (claude-repl--open-frame "still streaming")))
              (should (= (hash-table-count claude-repl--frame-table)
                         (1+ claude-repl-frames-kept)))
              ;; The newest closed frames and the open one stay.
              (dolist (fid (seq-take ids claude-repl-frames-kept))
                (should (claude-repl--get-frame fid)))
              (should-not (claude-repl--get-frame (car (last ids))))
              (should (claude-repl--get-frame open))
              ;; The store still has every closed turn.
              (should (= 10 (caar (claude-repl--store-select-rows
                                   "SELECT count(*) FROM frames WHERE status = 'done'"
                                   nil))))))
        (when claude-repl--frame-db (sqlite-close claude-repl--frame-db))
        (delete-directory dir t)))))

(ert-deftest codex-repl-evicted-frames-come-back-from-the-store ()
  (let* ((dir (make-temp-file "codex-frames-" t))
         (codex-repl-frame-store-file (expand-file-name "frames.sqlite3" dir))
         (codex-repl--frame-db nil))
    (with-temp-buffer
      (unwind-protect
          (progn
            (codex-repl--reset-frame-registry)
            (codex-repl--session-key)
            (dotimes (i 12)
              (codex-repl--frame-put
               (list :frame/id (codex-repl--frame-id-at i) :frame/index i
                     :frame/kind 'codex-turn :status "done"
                     :started-at (current-time) :finished-at (current-time)
                     :prompt (format "prompt %d" i)
                     :prompt-preview (format "prompt %d" i)
                     :assistant-text (make-string 1000 ?y))))
            (should (<= (hash-table-count codex-repl--frame-table)
                        (+ 4 codex-repl-frames-kept)))
            (should (gethash (codex-repl--frame-id-at 11) codex-repl--frame-table))
            (should-not (gethash (codex-repl--frame-id-at 0) codex-repl--frame-table))
            ;; An evicted frame is read back from SQLite.
            (let ((old (codex-repl--frame-get (codex-repl--frame-id-at 0))))
              (should old)
              (should (equal (plist-get old :prompt) "prompt 0")))
            (should (= 12 (length codex-repl--frame-order))))
        (when codex-repl--frame-db (sqlite-close codex-repl--frame-db))
        (delete-directory dir t)))))

(ert-deftest codex-repl-keeps-frames-without-a-store ()
  (with-temp-buffer
    (codex-repl--reset-frame-registry)
    (setq codex-repl--store-session-key nil)
    (dotimes (i 12)
      (codex-repl--frame-put
       (list :frame/id (codex-repl--frame-id-at i) :status "done"
             :finished-at (current-time) :prompt "p")))
    (should (= 12 (hash-table-count codex-repl--frame-table)))))

;;; repl-frame-eviction-test.el ends here
