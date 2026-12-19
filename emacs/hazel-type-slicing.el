;;; hazel-type-slicing.el --- Two directions of a Hazel type mismatch -*- lexical-binding: t; -*-

(require 'button)
(require 'hazel-mode)
(require 'haz-transient)

(declare-function hazel-incubator-definition "hazel-incubator-review" ())

(defcustom hazel-type-slicing-hazel-root (expand-file-name "~/hazel/")
  "Checkout containing the built Hazel CLI."
  :type 'directory :group 'hazel)

(defconst hazel-type-slicing--dir
  (expand-file-name "../holes/excursions/right-action-combiners/type-slices/"
                    (file-name-directory (or load-file-name buffer-file-name))))
(defconst hazel-type-slicing--cases
  '(("Mismatch" "mismatch" "analyze"
     "Arthur's assembly has fitted ports. The Simondon consumer instead expects a Coherence record. Neither field of that record can be supplied by port fit.")
    ("Synthesis · what the expression provides" "synthesized" "analyze"
     "Keep Arthur's producer and remove the Simondon context. The deliberate Int annotation makes Hazel report the actual type coming from the producer.")
    ("Analysis · what the context requires" "expected" "analyze"
     "Keep Simondon's annotated consumer and remove Arthur's producer. Put 0 at the call site as a deliberate probe: Hazel reports the expected type, Coherence, whose fields are defined above.")
    ("Context with a hole" "hole" "analyze"
     "Replace the diagnostic probe with ¿. The partial program analyzes without a static type error; the hole is still unresolved and is not a witness.")
    ("Two synthetic witnesses" "witnesses" "run"
     "Both supplied records have the right shape. With the same port fit, bypassing refusal yields false and preserving it yields true in this small predicate. These are synthetic inputs, not observations of either pilot or a benefit judgment.")))
(defconst hazel-type-slicing--program "*Hazel Type Slice Program*")
(defconst hazel-type-slicing--panel "*Hazel Type Slice Review*")
(defvar-local hazel-type-slicing--job nil)
(defvar-local hazel-type-slicing--selected nil)

(haz-define-tuning type-slicing
  :groups
  (("Type slicing"
    ("g" "Refresh" hazel-type-slicing-refresh)
    ("c" "Choose model case" hazel-type-slicing-choose))))

(defun hazel-type-slicing--controls ()
  (setq-local haz-tunings '(type-slicing)))

(defvar-keymap hazel-type-slicing-panel-mode-map
  "c" #'hazel-type-slicing-choose "g" #'hazel-type-slicing-refresh
  "C-c C-m" #'haz-dispatch
  "TAB" #'forward-button "<backtab>" #'backward-button "RET" #'push-button)
(define-derived-mode hazel-type-slicing-panel-mode special-mode "Hazel Slice Review"
  "Display the direction, diagnostic, and controls of the type-slicing demo."
  (hazel-type-slicing--controls))

(defvar-keymap hazel-type-slicing-program-mode-map
  "c" #'hazel-type-slicing-choose "g" #'hazel-type-slicing-refresh
  "C-c C-m" #'haz-dispatch)
(define-derived-mode hazel-type-slicing-program-mode hazel-mode "Hazel Slice"
  "Show a hand-selected type-slicing example as a read-only Hazel projection."
  (hazel-type-slicing--controls))

(defun hazel-type-slicing--panel-buffer ()
  (let ((panel (get-buffer-create hazel-type-slicing--panel)))
    (with-current-buffer panel
      (unless (eq major-mode 'hazel-type-slicing-panel-mode) (hazel-type-slicing-panel-mode)))
    panel))

(defun hazel-type-slicing--draw-panel (case response)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Arthur / Simondon · bidirectional type slicing\n" 'face 'bold)
            "c: choose view   g: recheck   C-c C-m: controls\n\n"
            (propertize (concat (car case) "\n") 'face 'font-lock-keyword-face)
            (nth 3 case) "\n\n"
            (or response "Waiting for Hazel…") "\n\n"
            "Hand-selected projections; diagnostics and evaluation are Hazel's.\n\n")
    (insert-text-button "Browse original Incubator definitions" 'follow-link t
                        'action (lambda (_)
                                  ;; The Incubator review lives in the private futon7 repo.
                                  (unless (require 'hazel-incubator-review nil t)
                                    (user-error "The Incubator review (futon7/emacs) is not on load-path"))
                                  (call-interactively #'hazel-incubator-definition)))
    (insert "\n")
    (insert-text-button "Design note (synthesis and checking)" 'follow-link t
                        'action (lambda (_)
                                  (find-file-read-only
                                   (expand-file-name "../../RIGHT-ACTION-TYPE-THEORY-V0.md" hazel-type-slicing--dir))))
    (insert "\n")
    (goto-char (point-min))))

(defun hazel-type-slicing--diagnostic (case process stdout stderr)
  (let ((code (process-exit-status process)))
    (cond
     ((not (eq (process-status process) 'exit)) (format "Hazel process stopped (%s)." code))
     ((and (equal (nth 2 case) "analyze") (zerop code))
      "Hazel analyze: no static errors. An explicit hole is not a completed value.")
     ((and (equal (nth 2 case) "run") (zerop code))
      (with-current-buffer stdout
        (concat "Hazel run:\n" (car (last (split-string (buffer-string) "\n" t))))))
     (t
      (with-current-buffer stderr
        (let ((text (string-trim (buffer-string))))
          (if (string-empty-p text) (format "Hazel exited %d without a diagnostic." code) text)))))))

(defun hazel-type-slicing--check (case)
  (with-current-buffer (hazel-type-slicing--panel-buffer)
    (when hazel-type-slicing--job (user-error "Hazel is already checking this room"))
    (let* ((panel (current-buffer))
           (default-directory (file-name-as-directory (expand-file-name hazel-type-slicing-hazel-root)))
           (source (expand-file-name (concat (nth 1 case) ".hz") hazel-type-slicing--dir))
           (bytes (hazel-mode--file-bytes source))
           (output (generate-new-buffer " *Hazel slice stdout*"))
           (diagnostics (generate-new-buffer " *Hazel slice stderr*"))
           proc)
      (setq hazel-type-slicing--selected case)
      (with-current-buffer (get-buffer-create hazel-type-slicing--program)
        (unless (eq major-mode 'hazel-type-slicing-program-mode) (hazel-type-slicing-program-mode))
        (let ((inhibit-read-only t))
          (hazel-mode-clear-projection)
          (erase-buffer)
          (setq header-line-format "Hazel type-slicing demo · c: choose view · g: recheck")
          (hazel-mode-insert-projection (list :program (decode-coding-string bytes 'utf-8-unix)))
          ;; This is a source projection backed by analyze/run, not an NDJSON
          ;; observation, so do not offer it to Reazon as an editor revision.
          (setq hazel-mode--observation nil)
          (goto-char (point-min))))
      (hazel-type-slicing--draw-panel case nil)
      (condition-case err
          (progn
            (setq proc
                  (make-process :name "hazel-type-slice" :buffer output :stderr diagnostics
                                :connection-type 'pipe :noquery t :coding '(utf-8-unix . no-conversion)
                                :command (list (expand-file-name "hazel" default-directory)
                                               "--built" (nth 2 case) "-")
                                :sentinel
                                (lambda (process _event)
                                  (when (memq (process-status process) '(exit signal failed))
                                    (unwind-protect
                                        (when (buffer-live-p panel)
                                          (with-current-buffer panel
                                            (when (eq process hazel-type-slicing--job)
                                              (setq hazel-type-slicing--job nil)
                                              (hazel-type-slicing--draw-panel
                                               case (hazel-type-slicing--diagnostic case process output diagnostics)))))
                                      (kill-buffer output) (kill-buffer diagnostics))))))
            (setq hazel-type-slicing--job proc)
            (process-send-string proc bytes)
            (process-send-eof proc))
        (error
         (setq hazel-type-slicing--job nil)
         (when (and proc (process-live-p proc)) (delete-process proc))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p diagnostics) (kill-buffer diagnostics))
         (hazel-type-slicing--draw-panel case (error-message-string err)))))))

(defun hazel-type-slicing-choose ()
  "Select a hand-chosen projection to check with Hazel."
  (interactive)
  (let* ((name (completing-read "Type slice: " hazel-type-slicing--cases nil t))
         (case (assoc name hazel-type-slicing--cases)))
    (unless case (user-error "Choose a type-slicing view"))
    (hazel-type-slicing--check case)))

(defun hazel-type-slicing-refresh ()
  "Run Hazel again for the current projection."
  (interactive)
  (hazel-type-slicing--check (or (with-current-buffer (hazel-type-slicing--panel-buffer)
                                  hazel-type-slicing--selected)
                                (car hazel-type-slicing--cases))))

(defun hazel-type-slicing--prepare ()
  (let ((panel (hazel-type-slicing--panel-buffer)))
    (with-current-buffer panel
      (unless hazel-type-slicing--selected (hazel-type-slicing-refresh)))
    panel))

;;;###autoload
(defun hazel-type-slicing ()
  "Open the Arthur / Simondon type-slicing room in two panes."
  (interactive)
  (let* ((panel (hazel-type-slicing--prepare))
         (program (get-buffer hazel-type-slicing--program))
         (main (or (get-buffer-window program (selected-frame))
                   (seq-find (lambda (w) (not (window-parameter w 'window-side))) (window-list)))))
    (set-window-buffer main program)
    (display-buffer-in-side-window panel '((side . right) (slot . 23) (window-width . 0.43)))
    (select-window main)))

(provide 'hazel-type-slicing)
;;; hazel-type-slicing.el ends here
