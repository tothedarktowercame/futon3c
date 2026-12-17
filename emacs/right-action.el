;;; right-action.el --- Inspect typed right-action accounts -*- lexical-binding: t; -*-

;; This is a read-only first client for the right-action Hazel fixtures.  Hazel
;; remains the checking authority; this file only runs a pinned room and
;; projects its returned account into an Emacs buffer.

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'tabulated-list)
(require 'subr-x)

(defgroup right-action nil
  "Inspect typed socio-technical action accounts."
  :group 'tools)

(defcustom right-action-hazel-root "/home/joe/hazel"
  "Directory containing the checked Hazel executable."
  :type 'directory)

(defcustom right-action-benefit-path-room
  "/home/joe/code/futon3c/holes/excursions/right-action-combiners/benefit-path-v0.hz"
  "Pinned Hazel room used by the first right-action client."
  :type 'file)

(defcustom right-action-benefit-path-operations
  "/home/joe/code/futon3c/holes/excursions/right-action-combiners/look.ndjson"
  "Read-only Hazel operations used by the first right-action client."
  :type 'file)

(defcustom right-action-type-theory-file
  "/home/joe/code/futon3c/holes/excursions/RIGHT-ACTION-TYPE-THEORY-V0.md"
  "Current non-authoritative right-action type-theory design."
  :type 'file)

(defconst right-action--residual-names
  '("path-observation" "participant-confirmation" "harm-review"))

(defun right-action--protocol-events (text)
  "Return Hazel protocol JSON objects from TEXT.

Hazel may write unrelated parser diagnostics to stdout.  A protocol event is
a complete line beginning and ending with braces."
  (delq nil
        (mapcar
         (lambda (line)
           (when (and (string-prefix-p "{" line)
                      (string-suffix-p "}" line))
             (json-parse-string line :object-type 'alist)))
         (split-string text "\n" t))))

(defun right-action--looked-value (events)
  "Return the unique checked Hazel value from EVENTS."
  (let ((looked (seq-filter
                 (lambda (event)
                   (equal (alist-get 'status event) "looked"))
                 events)))
    (unless (= (length looked) 1)
      (error "Expected one Hazel looked event, got %d" (length looked)))
    (let ((event (car looked)))
      (when (eq t (alist-get 'open_holes event))
        (error "Hazel returned open language holes"))
      (unless (equal (alist-get 'open event) [])
        (error "Hazel returned open terms: %S" (alist-get 'open event)))
      (alist-get 'value event))))

(defun right-action--case-fragments (value)
  "Split Hazel VALUE into case tuple fragments."
  (let ((start 0) fragments)
    (while (string-match "case_name=\\\"" value start)
      (let* ((begin (match-beginning 0))
             (next (string-match "case_name=\\\"" value (match-end 0))))
        (push (substring value begin (or next (length value))) fragments)
        (setq start (or next (length value)))))
    (nreverse fragments)))

(defun right-action--parse-benefit-cases (value)
  "Parse the checked benefit-path Hazel VALUE into tabulated rows."
  (mapcar
   (lambda (fragment)
     (unless (string-match "case_name=\\\"\\([^\"]+\\)\\\"" fragment)
       (error "Hazel case has no identity"))
     (let* ((case-name (match-string 1 fragment))
            (residuals (seq-filter
                        (lambda (name)
                          (string-match-p (regexp-quote (format "\"%s\"" name))
                                          fragment))
                        right-action--residual-names))
            (certified (string-match-p "benefit_certified=true" fragment)))
       (list case-name
             (vector case-name
                     "proposed-benefit-path"
                     (if residuals (string-join residuals ", ") "none")
                     (if certified "yes" "no")))))
   (right-action--case-fragments value)))

(define-derived-mode right-action-account-mode tabulated-list-mode
  "Right-Action"
  "Mode for inspecting checked right-action accounts."
  (setq tabulated-list-format
        [("Case" 34 t)
         ("Synthesized contribution" 27 t)
         ("Typed residuals" 62 t)
         ("Certified" 10 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun right-action--run-hazel ()
  "Run the pinned read-only benefit-path room and return stdout."
  (dolist (path (list right-action-hazel-root
                      right-action-benefit-path-room
                      right-action-benefit-path-operations))
    (unless (file-exists-p path)
      (user-error "Right-action input does not exist: %s" path)))
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory right-action-hazel-root))
          (process-environment (cons "OPAMSWITCH=hazel-5.2" process-environment)))
      (unless (zerop
               (process-file "opam" nil t nil
                             "exec" "--" "./hazel" "--built"
                             "headless-session"
                             right-action-benefit-path-room
                             right-action-benefit-path-operations))
        (error "Hazel benefitPath replay failed: %s" (string-trim (buffer-string))))
      (buffer-string))))

;;;###autoload
(defun right-action-run-benefit-path ()
  "Run and display the checked synthetic benefitPath account."
  (interactive)
  (let* ((events (right-action--protocol-events (right-action--run-hazel)))
         (value (right-action--looked-value events))
         (rows (right-action--parse-benefit-cases value)))
    (with-current-buffer (get-buffer-create "*Right action: benefitPath*")
      (right-action-account-mode)
      (setq tabulated-list-entries rows)
      (tabulated-list-print t)
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

;;;###autoload
(defun right-action-open-type-theory ()
  "Open the current right-action type-theory design object."
  (interactive)
  (find-file right-action-type-theory-file))

(defun right-action--completion-dispatch ()
  "Fallback dispatcher when Transient is unavailable."
  (pcase (completing-read "Right action: "
                          '("Inspect benefitPath" "Open type theory")
                          nil t)
    ("Inspect benefitPath" (right-action-run-benefit-path))
    ("Open type theory" (right-action-open-type-theory))))

(defun right-action--ensure-transient ()
  "Define the right-action Transient lazily and return non-nil on success."
  (when (require 'transient nil t)
    (unless (fboundp 'right-action-transient)
      (eval
       '(transient-define-prefix right-action-transient ()
          "Inspect right-action theory through checked projections."
          [["Checked accounts"
            ("b" "Run benefitPath" right-action-run-benefit-path)]
           ["Design objects"
            ("t" "Open type theory" right-action-open-type-theory)]])))
    t))

;;;###autoload
(defun right-action-dispatch ()
  "Open the right-action Transient or a completion fallback."
  (interactive)
  (if (right-action--ensure-transient)
      (call-interactively #'right-action-transient)
    (right-action--completion-dispatch)))

(provide 'right-action)
;;; right-action.el ends here
