;;; right-action-review.el --- Review claims and pending obligations -*- lexical-binding: t; -*-

(require 'button)
(require 'compile)
(require 'json)
(require 'hazel-mode)
(require 'right-action)

(defconst right-action-review--account "RIGHT-ACTION-FUTON-ACCOUNT-V0.md")
(defconst right-action-review--ledger "right-action-combiners/futon-account/account.json")
(defconst right-action-review--buffer "*Right Action Review*")

(defun right-action-review--directory ()
  (file-name-directory (expand-file-name right-action-type-theory-file)))

(defun right-action-review--read ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name right-action-review--ledger
                                            (right-action-review--directory)))
    (json-parse-buffer :object-type 'alist :array-type 'list)))

(defun right-action-review--slug (s)
  "Compute the slug for the account's existing Markdown headings."
  (replace-regexp-in-string
   " " "-" (replace-regexp-in-string "[^[:alnum:] _-]" "" (downcase s))))

(defun right-action-review--visit (reference &optional needle queue-id)
  (pcase-let* ((`(,file . ,anchors) (split-string reference "#"))
               (path (expand-file-name file (right-action-review--directory)))
               (anchor (car anchors)))
    (unless (file-readable-p path) (user-error "Review source not readable: %s" path))
    (find-file-read-only path)
    (when (or anchor needle queue-id)
      (push-mark (point) t)
      (goto-char (point-min))
      (let ((found
             (cond
              (needle (and (search-forward needle nil t) (line-beginning-position)))
              (t
               (catch 'heading
                 (while (re-search-forward "^#+ +\\(.+\\)$" nil t)
                   (let ((heading (match-string-no-properties 1)))
                     (when (or (and anchor (equal anchor (right-action-review--slug heading)))
                               (and queue-id
                                    (string-prefix-p (concat queue-id "·")
                                                     (replace-regexp-in-string " " "" heading))))
                       (throw 'heading (line-beginning-position))))))))))
        (goto-char (or found (point-min)))
        (unless found (message "Source opened, but the review location was not found"))))))

(defun right-action-review--link (label reference &optional needle queue-id)
  (insert-text-button label 'follow-link t 'help-echo (or needle reference)
                      'action (lambda (_) (right-action-review--visit reference needle queue-id))))

(defun right-action-review--emit (option subject)
  (let ((script (expand-file-name "right-action-combiners/futon-account/check.py"
                                  (right-action-review--directory))))
    (with-temp-buffer
      (let ((status (call-process "python3" nil '(t t) nil script option subject)))
        (unless (equal status 0)
          (user-error "Could not project account entry: %s" (string-trim (buffer-string))))
        (buffer-string)))))

(defun right-action-review--hazel (subject field value)
  "Display the CI checker applied to SUBJECT and focus FIELD=VALUE."
  (let ((program (right-action-review--emit "--emit-program" subject))
        (buffer (get-buffer-create "*Right Action Hazel Input*")))
    (with-current-buffer buffer
      (hazel-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (hazel-mode-insert-source program)
        (setq-local header-line-format (concat subject " · Hazel source · not evaluated here"))
        (goto-char (point-min))
        (when (search-forward "let focus : Entry =" nil t)
          (let ((entry-start (line-beginning-position)))
            (if (and field (search-forward (concat field "=" (json-serialize value)) nil t))
                (beginning-of-line)
              (goto-char entry-start))))))
    (pop-to-buffer buffer)))

(defun right-action-review--hazel-link (label subject field value &optional plain)
  (insert-text-button label 'follow-link t 'help-echo "Inspect the generated Hazel CI input"
                      'face (if plain 'default 'button)
                      'action (lambda (_) (right-action-review--hazel subject field value))))

(defface right-action-summary-facet
  '((t :weight bold :underline nil))
  "Face for short theory facet labels in an account summary."
  :group 'right-action)

(defun right-action-review--summary (subject)
  "Display the controlled paragraph for SUBJECT, linked to the Hazel fields."
  (let ((data (json-parse-string (right-action-review--emit "--emit-summary-json" subject)
                                 :object-type 'alist :array-type 'list :null-object nil))
        (buffer (get-buffer-create "*Right Action Summary*")))
    (with-current-buffer buffer
      (special-mode)
      (visual-line-mode 1)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize subject 'face 'bold) "  " (alist-get 'scope data)
                "\nRendered account · facet labels open theory; TAB/RET on prose opens Hazel\n\n")
        (dolist (segment (alist-get 'segments data))
          (let* ((text (alist-get 'text segment))
                 (field (alist-get 'field segment))
                 (lens (alist-get 'lens segment))
                 (facet (alist-get 'facet segment))
                 (module (assoc lens right-action-theory-vocabulary-v0)))
            (when (and module facet)
              ;; Grouped clauses can carry their separator at the start of TEXT.
              ;; The inline label owns that boundary in the annotated view.
              (unless (memq (char-before) '(nil ?\s ?\t ?\n)) (insert " "))
              (insert-text-button (format "[%s: %s]" (nth 1 module) facet) 'follow-link t
                                  'face 'right-action-summary-facet
                                  'help-echo "Open the question and residual vocabulary in the type theory"
                                  'action (lambda (_) (right-action-open-theory-module lens)))
              (insert " ")
              (setq text (string-trim-left text)))
            (if field (right-action-review--hazel-link text subject field (alist-get 'value segment) t)
              (insert text))))
        (insert "\n\n")
        (insert-text-button "Back to account review" 'follow-link t 'face 'right-action-summary-facet
                            'action (lambda (_) (right-action-review-account)))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun right-action-review--entry (entry)
  (let* ((subject (alist-get 'subject entry))
         (queue-id (car (split-string subject ":"))))
    (right-action-review--link (propertize subject 'face 'bold)
                               right-action-review--account nil queue-id)
    (insert "  " (alist-get 'scope entry) "  ")
    (right-action-review--hazel-link "[Hazel entry]" subject nil nil)
    (insert "  ")
    (insert-text-button "[Summary]" 'follow-link t 'help-echo "Show aligned controlled text"
                        'action (lambda (_) (right-action-review--summary subject)))
    (insert "\n  Readings to check\n")
    (dolist (j (alist-get 'judgments entry))
      (insert "    ")
      (right-action-review--hazel-link
       (format "%s [%s]" (alist-get 'lens j) (alist-get 'standing j)) subject "lens" (alist-get 'lens j))
      (insert "  source: ")
      (right-action-review--link (alist-get 'source j) (alist-get 'source j))
      (insert "\n"))
    (insert "  Obligations / non-claims\n")
    (unless (alist-get 'residuals entry) (insert "    (none declared)\n"))
    (dolist (r (alist-get 'residuals entry))
      (let* ((id (alist-get 'id r))
             (with (alist-get 'close_with r))
             (receipt (seq-find (lambda (w) (equal with (alist-get 'id w))) (alist-get 'receipts entry))))
        (insert "    ")
        (right-action-review--hazel-link id subject "id" id)
        (insert (format "  %s / %s — " (alist-get 'lens r) (alist-get 'kind r)))
        (if (equal with "") (insert "open")
          (insert "discharge proposed: ")
          (if receipt (right-action-review--link with (alist-get 'source receipt))
            (insert with " (receipt absent)")))
        (insert "  ")
        (right-action-review--link "[account note]" right-action-review--account (format "`%s`" id))
        (insert "\n")))
    (insert "\n")))

(defvar-keymap right-action-review-mode-map
  "g" #'right-action-review-account
  "v" #'right-action-review-run-ci
  "u" #'right-action-open-uptake-queue
  "TAB" #'forward-button "<backtab>" #'backward-button "RET" #'push-button)

(define-derived-mode right-action-review-mode special-mode "Right Action Review"
  "Review account standing and proposed discharges without changing records.")

;;;###autoload
(defun right-action-review-account ()
  "Review the persisted ledger against its sources and open obligations."
  (interactive)
  (let ((entries (right-action-review--read))
        (buffer (get-buffer-create right-action-review--buffer)))
    (with-current-buffer buffer
      (right-action-review-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Account(FUTON) · review" 'face 'bold)
                "\ng refresh · v run Hazel CI · u uptake queue · TAB/RET follow links\n\n"
                "Readings and obligation IDs open Hazel; source and account-note links open the record.\n"
                "Standing below is declared in the ledger, not checked by opening this view.\n"
                "QA: check the scoped reading against its source; name any correction or missing witness.\n"
                "CI checks admissibility, not operator acceptance. Nothing here records approval.\n\n")
        (right-action-review--link "Account narrative" right-action-review--account)
        (insert "  ·  ")
        (right-action-review--link "Non-claims beyond the ledger"
                                  (concat right-action-review--account "#non-claims-a-view-of-what-an-account-still-needs"))
        (insert "  ·  ")
        (right-action-review--link "Ledger" right-action-review--ledger)
        (insert "\n\n")
        (mapc #'right-action-review--entry entries)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

;;;###autoload
(defun right-action-review-run-ci ()
  "Run the existing Account(FUTON) CI target in a separate compilation buffer."
  (interactive)
  (let* ((default-directory (locate-dominating-file (right-action-review--directory) "Makefile"))
         (root (expand-file-name right-action-hazel-root)))
    (unless default-directory (user-error "Account checkout Makefile not found"))
    (compilation-start (concat "make check-futon-account HAZEL_ROOT=" (shell-quote-argument root))
                       'compilation-mode (lambda (_) "*Right Action Account CI*"))))

(provide 'right-action-review)
;;; right-action-review.el ends here
