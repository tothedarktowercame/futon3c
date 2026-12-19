;;; hazel-wm-room-test.el --- Cascade Live hole-bearing room test -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-wm-room)
(require 'haz-transient)

(ert-deftest hazel-wm-room-controls-are-local-with-transient-fallback ()
  (let ((global (lookup-key (current-global-map) (kbd "C-;"))))
    (with-temp-buffer
      (dolist (mode '(hazel-wm-room-panel-mode hazel-wm-room-program-mode))
        (funcall mode)
        (should (eq (key-binding (kbd "C-;")) #'hazel-wm-room-controls))
        (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
        (should-not (lookup-key (current-local-map) (kbd "v")))
        (should (eq (lookup-key (current-global-map) (kbd "C-;")) global)))
      (let ((real-require (symbol-function 'require)) ran)
        (cl-letf (((symbol-function 'fboundp)
                   (let ((real-bound (symbol-function 'fboundp)))
                     (lambda (name) (and (not (eq name 'hazel-wm-room-hydra/body)) (funcall real-bound name)))))
                  ((symbol-function 'require)
                   (lambda (feature &rest args)
                     (unless (eq feature 'hydra) (apply real-require feature args))))
                  ((symbol-function 'haz-dispatch) (lambda () (interactive) (setq ran t))))
          (hazel-wm-room-controls)
          (should ran))))))

(ert-deftest hazel-wm-room-keeps-baseline-distinct-from-replay-and-page-standing ()
  (let* ((dir (plist-get (hazel-wm-room--context) :dir))
         (paths (mapcar (lambda (name) (expand-file-name name dir)) '("room.hz" "ops.ndjson")))
         (pins (mapcar (lambda (p) (secure-hash 'sha256 (hazel-mode--file-bytes p))) paths)))
    (save-window-excursion
      (unwind-protect
          (progn
            (hazel-wm-room)
            (let* ((main (selected-window)) (panel (get-buffer-window hazel-wm-room--panel)))
              (should (derived-mode-p 'hazel-mode))
              (should buffer-read-only)
              (should (eq (window-parameter panel 'window-side) 'right))
              (with-current-buffer (window-buffer panel)
                (let ((deadline (+ (float-time) 15)))
                  (while (and hazel-wm-room--job (< (float-time) deadline))
                    (accept-process-output nil 0.05)))
                (should-not hazel-wm-room--job)
                (should (= (length (plist-get hazel-mode--observation :open)) 7))
                (should (string-match-p "Baseline before replay · revision 0 · open holes" (buffer-string)))
                (should (string-match-p "Recorded standing: closed" (buffer-string)))
                (should (string-match-p "four kinds of outcome are not declared in Lean" (buffer-string))))
              (with-selected-window panel
                (button-activate (next-button (point-min)))
                (should (eq (selected-window) main))
                (should (= (char-after) ?¿)))
              (hazel-wm-room-toggle-view)
              (with-current-buffer (window-buffer main)
                (should (= (plist-get hazel-mode--observation :revision) 7))
                (should-not (hazel-mode--hole-positions)))
              (with-current-buffer (window-buffer panel)
                (should (string-match-p "Hazel's replay result: closed-in-lean" (buffer-string))))
              (hazel-wm-room-toggle-view)
              (with-current-buffer (window-buffer main)
                (should (= (length (hazel-mode--hole-positions)) 7)))))
        (dolist (name (list hazel-wm-room--program hazel-wm-room--panel))
          (when (get-buffer name) (kill-buffer name)))))
    (should (equal pins (mapcar (lambda (p) (secure-hash 'sha256 (hazel-mode--file-bytes p))) paths)))))

(ert-deftest hazel-wm-room-panel-menu-is-a-haz-tuning ()
  "The panel's menu shows the wm-room tuning and no built-ins."
  (save-window-excursion
    (unwind-protect
        (progn
          (hazel-wm-room)
          (with-current-buffer (window-buffer (get-buffer-window hazel-wm-room--panel))
            (let ((deadline (+ (float-time) 15)))
              (while (and hazel-wm-room--job (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should-not (derived-mode-p 'haz-mode))
            (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
            (should (equal haz-tunings '(wm-room)))
            (call-interactively #'haz-dispatch)
            (unwind-protect
                (progn
                  (should (eq (lookup-key transient--transient-map "g")
                              #'hazel-wm-room-refresh))
                  (should (eq (lookup-key transient--transient-map "v")
                              #'hazel-wm-room-toggle-view))
                  ;; No built-in Navigate group outside haz-mode.
                  (should-not (lookup-key transient--transient-map "n")))
              (transient--do-exit))))
      (dolist (name (list hazel-wm-room--program hazel-wm-room--panel))
        (when (get-buffer name) (kill-buffer name))))))

(ert-deftest hazel-wm-room-program-menu-is-a-haz-tuning ()
  "The program buffer's menu shows the tuning, built-ins and Query.
The projection draws the observation into this buffer, so haz.el's
built-in Query group appears here."
  (save-window-excursion
    (unwind-protect
        (progn
          (hazel-wm-room)
          (let ((panel (get-buffer-window hazel-wm-room--panel)))
            (with-current-buffer (window-buffer panel)
              (let ((deadline (+ (float-time) 15)))
                (while (and hazel-wm-room--job (< (float-time) deadline))
                  (accept-process-output nil 0.05)))))
          (with-current-buffer hazel-wm-room--program
            (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch))
            (should (equal haz-tunings '(wm-room)))
            (should hazel-mode--observation)
            ;; Building the groups errors if any key is claimed twice.
            (should (haz--dispatch-groups))
            (call-interactively #'haz-dispatch)
            (unwind-protect
                (progn
                  (should (eq (lookup-key transient--transient-map "g")
                              #'hazel-wm-room-refresh))
                  (should (eq (lookup-key transient--transient-map "v")
                              #'hazel-wm-room-toggle-view))
                  (should (lookup-key transient--transient-map "n"))
                  (should (lookup-key transient--transient-map "p"))
                  (should (eq (lookup-key transient--transient-map "r")
                              #'haz-query)))
              (transient--do-exit))))
      (dolist (name (list hazel-wm-room--program hazel-wm-room--panel))
        (when (get-buffer name) (kill-buffer name))))))

;;; hazel-wm-room-test.el ends here
