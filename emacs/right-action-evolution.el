;;; right-action-evolution.el --- Finite Hazel-checked construction search -*- lexical-binding: t; -*-

(require 'button)
(require 'hazel-mode)
(require 'right-action)

(defconst right-action-evolution--fixture
  (expand-file-name "../holes/excursions/right-action-combiners/construction-search-prefix.hz"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defconst right-action-evolution--alphabet
  '("work-events" "trace" "public-evidence" "funded-care"))
(defconst right-action-evolution--seeds
  '(("work-events" "public-evidence") ("public-evidence" "funded-care")))
(defconst right-action-evolution--residuals
  '("work-events-before-trace" "trace-before-public-evidence" "authority-for-funded-care"))

(defun right-action-evolution--term (term)
  (if (stringp term)
      (progn
        (unless (member term right-action-evolution--alphabet) (error "Unsupported gene: %s" term))
        (subst-char-in-string ?- ?_ term))
    (format "combine(%s)(%s)" (right-action-evolution--term (cadr term))
            (right-action-evolution--term (caddr term)))))

(defun right-action-evolution--mutations (genes)
  "Insert, delete, or swap adjacent genes; each primitive occurs at most once."
  (let (variants)
    (cl-loop for i from 0 to (length genes) do
             (let ((before (seq-take genes i)) (after (nthcdr i genes)))
               (dolist (gene right-action-evolution--alphabet)
                 (unless (member gene genes)
                   (push (append before (list gene) after) variants)))
               (when (and after (cdr genes)) (push (append before (cdr after)) variants))
               (when (cdr after)
                 (push (append before (list (cadr after) (car after)) (cddr after)) variants))))
    (nreverse variants)))

(defun right-action-evolution--program (population authority)
  (let ((prefix (with-temp-buffer
                  (insert-file-contents right-action-evolution--fixture)
                  (buffer-string))))
    (unless (string-match (rx line-start "[]" (optional "\n") string-end) prefix)
      (error "Construction fixture has no final batch position"))
    (concat (substring prefix 0 (match-beginning 0)) "[\n"
            (mapconcat #'identity
                       (cl-loop for item in population for i from 0 collect
                                (format "  check(%s)(\"%d\")(%s)" (if authority "true" "false") i
                                        (right-action-evolution--term
                                         (right-action--nested-construction (car item)))))
                       ",\n")
            "\n]\n")))

(defun right-action-evolution--parse (value population)
  "Decode the whole expected flat tuple result; reject missing or reordered rows."
  (let* ((bool "\\(true\\|false\\)")
         (pair (concat "(case_name=\"\\([0-9]+\\)\", evidence=" bool ", care=" bool
                       ", missing_events=" bool ", missing_trace=" bool ", missing_authority=" bool ")"))
         (pos 1) (case-fold-search nil))
    (unless (string-prefix-p "[" value) (error "Hazel did not return a candidate list"))
    (prog1
        (cl-loop for (genes parent mutation) in population for i from 0 collect
                 (progn
                   (unless (and (string-match pair value pos) (= (match-beginning 0) pos)
                                (equal (number-to-string i) (match-string 1 value)))
                     (error "Missing or malformed Hazel candidate %d" i))
                   (setq pos (+ (match-end 0) (if (< i (1- (length population))) 2 0)))
                   (when (and (< i (1- (length population)))
                              (not (equal (substring value (- pos 2) pos) ", ")))
                     (error "Malformed Hazel candidate separator"))
                   (list :id i :genes genes :parent parent :mutation mutation
                         :evidence (equal "true" (match-string 2 value)) :care (equal "true" (match-string 3 value))
                         :residuals (cl-loop for kind in right-action-evolution--residuals for n from 4
                                             when (equal (match-string n value) "true") collect kind))))
      (unless (equal (substring value pos) "]") (error "Extra data in Hazel candidate list")))))

(defun right-action-evolution--evaluate (population authority)
  (let ((source (right-action-evolution--program population authority))
        (room (make-temp-file "right-action-search-" nil ".hz"))
        (log (make-temp-file "right-action-search-" nil ".ndjson")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region source nil room nil 'silent)
            (write-region "{\"op\":\"look\"}\n" nil log nil 'silent))
          (with-temp-buffer
            (let* ((default-directory (file-name-as-directory right-action-hazel-root))
                   (executable (expand-file-name "hazel" default-directory)))
              (unless (eq 0 (process-file executable nil t nil "--built" "headless-session" room log))
                (error "Hazel construction batch failed: %s" (string-trim (buffer-string))))
              (goto-char (point-min))
              (let* ((rows (hazel-mode--read-rows)) (row (car rows)))
                (unless (and (= (length rows) 1) (equal (plist-get row :status) "looked")
                             (eql (plist-get row :revision) 0) (eq (plist-get row :open_holes) :false)
                             (equal (plist-get row :open) []) (stringp (plist-get row :program)))
                  (error "Hazel did not return a closed batch observation"))
                (list :observation row :entries (right-action-evolution--parse (plist-get row :value) population))))))
      (delete-file room)
      (delete-file log))))

(defun right-action-evolution--order (entry)
  ;; Rank only after reading Hazel output. Equal scores keep input order.
  (list (length (plist-get entry :residuals))
        (- (+ (if (plist-get entry :evidence) 1 0) (if (plist-get entry :care) 1 0)))
        (length (plist-get entry :genes))))

(defun right-action-evolution--before-p (a b)
  (cl-loop for x in (right-action-evolution--order a) for y in (right-action-evolution--order b)
           when (/= x y) return (< x y)))

(defun right-action-evolution--next (selected)
  (let ((seen (make-hash-table :test #'equal)) population)
    (dolist (entry selected)
      (let ((genes (plist-get entry :genes)))
        (puthash genes t seen)
        (push (list genes genes 'retained) population)))
    (dolist (entry selected)
      (let ((genes (plist-get entry :genes)))
        (dolist (child (right-action-evolution--mutations genes))
          (unless (gethash child seen)
            (puthash child t seen)
            (push (list child genes (cond ((> (length child) (length genes)) 'insert)
                                         ((< (length child) (length genes)) 'delete)
                                         (t 'swap))) population)))))
    (nreverse population)))

(defun right-action-evolution--run (authority &optional seed)
  (let ((population (mapcar (lambda (genes) (list genes nil 'seed))
                            (delete-dups (append (and seed (list seed)) right-action-evolution--seeds))))
        history)
    (dotimes (generation 3 (nreverse history))
      (message "Hazel construction search: generation %d/3" (1+ generation))
      (let* ((batch (right-action-evolution--evaluate population authority))
             (ranked (cl-stable-sort (plist-get batch :entries) #'right-action-evolution--before-p))
             (selected (seq-take ranked 3)))
        (push (list generation batch ranked selected) history)
        (setq population (right-action-evolution--next selected))))))

(defvar-local right-action-evolution--authority nil)
(defvar-local right-action-evolution--seed nil)

(defun right-action-evolution-compare-authority ()
  "Replay the same search seeds with the other synthetic authority input."
  (interactive)
  (let ((authority (not right-action-evolution--authority))
        (seed right-action-evolution--seed))
    (right-action-evolution--draw (right-action-evolution--run authority seed) authority seed)))

(defvar-keymap right-action-evolution-mode-map
  "a" #'right-action-evolution-compare-authority
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(define-derived-mode right-action-evolution-mode special-mode "Right-Action-Evolution"
  "Browse a finite construction search and its Hazel observations.")

(defun right-action-evolution--show-program (row generation &optional id)
  (let ((buffer (get-buffer-create "*Right Action Search · Hazel*")))
    (with-current-buffer buffer
      (hazel-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Hazel check batch · generation %d\n\n" generation))
        (hazel-mode-insert-projection row)
        (goto-char (point-min))
        (when id
          (let ((pattern (format "^[ \t]*check([^)]*)(\"%d\")" id)))
            (unless (re-search-forward pattern nil t) (error "No printed candidate %d" id))
            (beginning-of-line)))))
    (let ((window (display-buffer-in-side-window buffer '((side . right) (slot . 25) (window-width . 0.45)))))
      (set-window-point window (with-current-buffer buffer (point))))))

(defun right-action-evolution--render-genes (genes)
  (right-action--render-term (right-action--nested-construction genes)))

(defun right-action-evolution--draw (history authority seed)
  (with-current-buffer (get-buffer-create "*Right Action Construction Search*")
    (right-action-evolution-mode)
    (setq right-action-evolution--authority authority right-action-evolution--seed seed)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize "Right Action · Hazel-checked construction search\n" 'face 'bold)
              "Design target: public evidence + funded care\n"
              (format "Authority input (fixed): %s\n" (if authority "assumed in synthetic comparison" "not supplied"))
              "Order: fewer Hazel residual kinds → more target ports → fewer stages. Keep 3.\n"
              "Mutations: insert · delete · adjacent swap. No backlog writes or outcome forecasts.\n")
      (let* ((last (car (last history)))
             (best (car (nth 3 last))))
        (insert (format "Final leader: %s\nBoth target ports reached without residuals: %s\n"
                        (right-action-evolution--render-genes (plist-get best :genes))
                        (if (and (plist-get best :evidence) (plist-get best :care)
                                 (not (plist-get best :residuals))) "yes (model only)" "no"))))
      (insert "✓ kept · TAB / RET: inspect exact Hazel check · a: replay with other authority assumption\n\n")
      (dolist (item history)
        (pcase-let ((`(,generation ,batch ,ranked ,selected) item))
          (insert (propertize (format "Generation %d · %d checked   " generation (length ranked)) 'face 'bold))
          (insert-text-button "Show Hazel batch" 'follow-link t 'action
                              (lambda (_) (right-action-evolution--show-program
                                           (plist-get batch :observation) generation)))
          (insert "\n")
          (dolist (entry ranked)
            (let ((id (plist-get entry :id)))
              (insert (if (memq entry selected) "  ✓ " "  · "))
              (insert-text-button (right-action-evolution--render-genes (plist-get entry :genes))
                                  'follow-link t 'action
                                  (lambda (_) (right-action-evolution--show-program
                                               (plist-get batch :observation) generation id)))
              (insert "\n"))
            (insert (format "      %s · evidence %s / care %s · residuals: %s\n"
                            (plist-get entry :mutation) (if (plist-get entry :evidence) "yes" "no")
                            (if (plist-get entry :care) "yes" "no")
                            (or (and (plist-get entry :residuals) (string-join (plist-get entry :residuals) ", ")) "none")))
            (when-let* ((parent (plist-get entry :parent)))
              (unless (eq (plist-get entry :mutation) 'retained)
                (insert "      from " (right-action-evolution--render-genes parent) "\n"))))
          (insert "\n")))
      (goto-char (point-min))))
  (pop-to-buffer "*Right Action Construction Search*"))

;;;###autoload
(defun right-action-evolve-constructions (authority)
  "Run three generations of the disposable Hazel construction search."
  (interactive
   (list (equal (completing-read "Authority input: " '("Not supplied" "Assumed (synthetic comparison)")
                                 nil t nil nil "Not supplied")
                "Assumed (synthetic comparison)")))
  (let ((seed (and (boundp 'right-action-construction-seed) right-action-construction-seed)))
    (when (and seed (or (not (cl-every (lambda (gene) (member gene right-action-evolution--alphabet)) seed))
                        (not (= (length seed) (length (delete-dups (copy-sequence seed)))))))
      (user-error "Search seeds need distinct work-events, trace, public-evidence or funded-care stages"))
    (right-action-evolution--draw (right-action-evolution--run authority seed) authority seed)))

(provide 'right-action-evolution)
;;; right-action-evolution.el ends here
