;;; hazel-mode.el --- Read-only Hazel structural projections -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'font-lock)
(require 'json)

(defun hazel-mode--file-bytes (path)
  "Read exact bytes of PATH for provenance checks."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(defun hazel-mode--read-rows ()
  "Read NDJSON response rows in the current buffer, skipping CLI startup diagnostics."
  (goto-char (point-min))
  (let (rows)
    (while (re-search-forward "^{.*}$" nil t)
      (push (json-parse-string (match-string-no-properties 0)
                               :object-type 'plist :false-object :false)
            rows))
    (nreverse rows)))

(defgroup hazel nil "Hazel structural editing projections." :group 'languages)

(defface hazel-hole-face
  '((t :inherit warning :weight bold :underline t))
  "Face for explicit hole markers in Hazel's printed program.")

(defvar-local hazel-mode--observation nil)
(defvar-local hazel-mode--projection-start nil)
(defvar-local hazel-mode--projection-end nil)
(defvar-local hazel-mode--source-only nil
  "Non-nil for generated plain source without an accepted observation.")
(defvar-local hazel-mode--candidate-fills nil)
(defvar-local hazel-mode-refresh-command nil)
(defvar-local hazel-mode-fill-command nil)
(defvar-local hazel-mode-stale-command nil)
(defvar-local hazel-mode-source-command nil)
(defvar-local hazel-mode-case-command nil)
(defvar-local hazel-mode-residual-command nil)
(defvar-local hazel-mode-room-view-command nil)

(defun hazel-mode-dispatch ()
  "Open the contextual controls for the current Hazel room."
  (interactive)
  (unless (require 'hazel-menu nil t) (user-error "Hazel's Transient menu is not on load-path"))
  (call-interactively #'hazel-menu))

(declare-function hazel-menu "hazel-menu" ())

(defun hazel-mode--nearby-logs ()
  "Return readable sibling NDJSON files, without inferring a pairing."
  (when (and buffer-file-name (string-suffix-p ".hz" buffer-file-name))
    (let ((directory (file-name-directory buffer-file-name)))
      (when (file-accessible-directory-p directory)
        (cl-remove-if-not (lambda (file)
                            (and (file-regular-p file) (file-readable-p file)))
                          (directory-files directory t "\\.ndjson\\'"))))))

(defun hazel-mode-open-nearby-log ()
  "Visit a nearby NDJSON file read-only.  Do not run it or infer a pairing."
  (interactive)
  (let* ((logs (hazel-mode--nearby-logs))
         (file (cond
                ((null logs) (user-error "No readable .ndjson files beside this .hz file"))
                ((null (cdr logs)) (car logs))
                (t (let* ((names (mapcar #'file-name-nondirectory logs))
                          (name (completing-read "Inspect nearby NDJSON: " names nil t)))
                     (expand-file-name name (file-name-directory (car logs))))))))
    (find-file-read-only file)))

;; A light ML-family presentation (cf. Reason mode), not a parser or refmt.
;; Match strings before individual words so a printed "¿" is not a jump target.
(defconst hazel-mode--tokens
  (concat "\\(\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\)"
          "\\|\\_<\\(" (regexp-opt '("let" "in" "fun" "if" "then" "else" "case" "end" "type")) "\\)\\_>"
          "\\|\\_<\\(" (regexp-opt '("true" "false")) "\\)\\_>"
          "\\|\\(¿\\)"))

(defun hazel-mode--match-token (limit)
  (when (and hazel-mode--projection-start hazel-mode--projection-end
             (< (point) hazel-mode--projection-end)
             (< hazel-mode--projection-start limit))
    (goto-char (max (point) hazel-mode--projection-start))
    (let ((case-fold-search nil))
      (re-search-forward hazel-mode--tokens (min limit hazel-mode--projection-end) t))))

(defun hazel-mode--font-lock-match-token (limit)
  "Highlight a projection or plain Hazel source up to LIMIT."
  (if (and (not hazel-mode--projection-start)
           (or hazel-mode--source-only
               (and (eq major-mode 'hazel-mode) buffer-file-name)))
      (let ((case-fold-search nil))
        (re-search-forward hazel-mode--tokens limit t))
    (hazel-mode--match-token limit)))

(defconst hazel-mode--font-lock
  '((hazel-mode--font-lock-match-token
     (1 font-lock-string-face nil t)
     (2 font-lock-keyword-face nil t)
     (3 font-lock-constant-face nil t)
     (4 'hazel-hole-face nil t))))

(defvar-keymap hazel-mode-map
  "M-n" #'hazel-mode-next-hole
  "M-p" #'hazel-mode-previous-hole
  "C-c C-q" #'hazel-mode-query)
(keymap-set hazel-mode-map "C-c C-m" #'hazel-mode-dispatch)

;;;###autoload
(define-derived-mode hazel-mode special-mode "Hazel"
  "Read-only major mode for Hazel projections and visited source files.

Highlighting is lexical, not based on a local AST. In a generated view,
highlighting and hole jumps are restricted to the printed projection.
Visiting a source file provides highlighting but no accepted observation.
Commands in a derived mode may submit edits to Hazel; typing directly into
the view never edits the program.

\\{hazel-mode-map}"
  :group 'hazel
  (setq-local font-lock-defaults '(hazel-mode--font-lock t)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.hz\\'" . hazel-mode))

(defun hazel-mode-clear-projection ()
  "Clear the projection metadata before a derived view redraws."
  (setq hazel-mode--observation nil
        hazel-mode--candidate-fills nil
        hazel-mode--projection-start nil
        hazel-mode--projection-end nil
        hazel-mode--source-only nil))

(defun hazel-mode-insert-source (program)
  "Insert PROGRAM with lexical highlighting and no structural observation."
  (hazel-mode-clear-projection)
  (setq hazel-mode--source-only t)
  (let ((start (point)))
    (insert program)
    (font-lock-flush start (point))))

(defun hazel-mode-insert-projection (observation &optional candidates)
  "Insert the printed program from OBSERVATION, with optional CANDIDATES.
CANDIDATES are declared suggestions for this view, not edits or verdicts."
  (setq hazel-mode--observation observation
        hazel-mode--source-only nil
        hazel-mode--candidate-fills candidates
        hazel-mode--projection-start (point))
  (insert (plist-get observation :program))
  (setq hazel-mode--projection-end (point))
  (font-lock-flush hazel-mode--projection-start hazel-mode--projection-end))

(defun hazel-mode--hole-positions ()
  (save-excursion
    (when hazel-mode--projection-start
      (goto-char hazel-mode--projection-start)
      (let (holes)
        (while (hazel-mode--match-token hazel-mode--projection-end)
          (when (match-beginning 4) (push (match-beginning 4) holes)))
        (nreverse holes)))))

(defun hazel-mode--jump-hole (direction)
  (let* ((from (point)) (holes (hazel-mode--hole-positions))
         (target (cl-find-if (if (> direction 0) (lambda (p) (> p from))
                               (lambda (p) (< p from)))
                             (if (> direction 0) holes (reverse holes)))))
    (unless holes (user-error "No hole markers in the current projection"))
    (goto-char (or target (if (> direction 0) (car holes) (car (last holes)))))))

(defun hazel-mode-next-hole ()
  "Move to the next visible hole marker, wrapping at the end."
  (interactive)
  (hazel-mode--jump-hole 1))

(defun hazel-mode-previous-hole ()
  "Move to the previous visible hole marker, wrapping at the beginning."
  (interactive)
  (hazel-mode--jump-hole -1))

(declare-function hazel-reazon-query "hazel-reazon" (question observation candidates))

(defun hazel-mode-query (question)
  "Ask Reazon QUESTION about the accepted observation, without editing it."
  (interactive
   (list (completing-read "Ask Reazon about Hazel: "
                          '("open-hole status" "named holes" "fill suggestions") nil t)))
  (unless hazel-mode--observation (user-error "No accepted Hazel projection to query"))
  (unless (require 'hazel-reazon nil t) (user-error "Hazel's Reazon extension is not on load-path"))
  (let ((answers (hazel-reazon-query question hazel-mode--observation hazel-mode--candidate-fills)))
    (message "Reazon · %s · r%s: %s"
             question (plist-get hazel-mode--observation :revision)
             (if answers
                 (if (equal question "fill suggestions")
                     (mapconcat (lambda (candidate)
                                  (format "%s ← %s [%s; not applied]"
                                          (nth 0 candidate) (nth 1 candidate) (nth 2 candidate)))
                                answers "; ")
                   (mapconcat #'identity answers ", "))
               "none"))))

(provide 'hazel-mode)
;;; hazel-mode.el ends here
