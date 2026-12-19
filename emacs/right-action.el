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

(defconst right-action-grammar-v0
  '((:subject
     ("action" . "an action or proposed intervention")
     ("place" . "a recursive social or technical place")
     ("composition" . "a combination of components or practices")
     ("relation" . "a relation among holders, resources, or effects"))
    (:question
     ("combines-as" . "Arthur: recursive technical composition")
     ("concretizes-as" . "Simondon: coherence and associated milieu")
     ("coordinates-as" . "Cybersyn: viable recursive coordination")
     ("affords-conviviality" . "Illich: access, control, and dependency")
     ("governs" . "Ostrom: situated and nested governance")
     ("affects-need" . "Max-Neef: holder-specific satisfier effects")
     ("uses-participant-knowledge" . "Lucas: participation in useful alternatives")
     ("participates-in-federation" . "Mondragon: education, enterprise, solidarity")
     ("moves-phase" . "AIF/Xiaoxiang: inference and action transition")
     ("contributes-to-benefit" . "causal benefit and harm account"))
    (:expectation
     ("synthesize" . "ask what account the sources support")
     ("check" . "check a supplied expectation and expose residuals"))
    (:projection
     ("account" . "show the warranted typed account")
     ("residuals" . "show missing or conflicting obligations")
     ("sources" . "show the pinned sources and provenance")
     ("history" . "show recorded observations across revisions")))
  "Browsable vocabulary for right-action sentence construction.

This is a client vocabulary derived from the v0 design object, not a canonical
schema and not evidence that a constructed sentence has been checked.")

(defconst right-action-construction-primitives-v0
  '(("work-events" :provides (work-events) :requires ()
     :vector ((composability . 1) (concretization . 0) (evidence . 0) (maintenance . 0)))
    ("trace" :provides (audit-trail) :requires (work-events)
     :vector ((composability . 1) (concretization . 0) (evidence . 1) (maintenance . 0)))
    ("public-evidence" :provides (public-evidence) :requires (audit-trail)
     :vector ((composability . 1) (concretization . 0) (evidence . 2) (maintenance . 0)))
    ("community-authority" :provides (authority) :requires ()
     :vector ((composability . 1) (concretization . 0) (evidence . 0) (maintenance . 0)))
    ("funded-care" :provides (maintenance) :requires (authority)
     :vector ((composability . 1) (concretization . 1) (evidence . 0) (maintenance . 2)))
    ("shock-buffer" :provides (resilience) :requires (maintenance)
     :vector ((composability . 1) (concretization . 1) (evidence . 0) (maintenance . 1))))
  "Finite exploratory primitives for the first nested-construction demo.

The vectors order and explain a synthetic search; they are not probabilities,
empirical measurements, benefit magnitudes, or certificates of right action.")

(defconst right-action--diagnostic-axes
  '(composability concretization evidence maintenance))

(defun right-action--primitive (name)
  "Return the declared construction primitive NAME or refuse it."
  (or (assoc name right-action-construction-primitives-v0)
      (user-error "Undeclared construction primitive: %s" name)))

(defun right-action--combine (left right)
  "Create a nested, ordered recombination of LEFT and RIGHT."
  `(:combine ,left ,right))

(defun right-action--construction-leaves (term)
  "Return primitive names in nested construction TERM."
  (cond ((stringp term) (right-action--primitive term) (list term))
        ((and (listp term) (eq (car term) :combine) (= (length term) 3))
         (append (right-action--construction-leaves (cadr term))
                 (right-action--construction-leaves (caddr term))))
        (t (user-error "Malformed right-action construction: %S" term))))

(defun right-action--nested-construction (names)
  "Turn non-empty primitive NAMES into a left-associated construction."
  (unless names (user-error "A construction needs at least one primitive"))
  (seq-reduce #'right-action--combine (cdr names) (car names)))

(defun right-action--sum-vector (leaves)
  "Return the non-scalar diagnostic vector for LEAVES."
  (mapcar
   (lambda (axis)
     (cons axis
           (apply #'+
                  (mapcar (lambda (leaf)
                            (or (alist-get axis
                                           (plist-get (cdr (right-action--primitive leaf))
                                                      :vector))
                                0))
                          leaves))))
   right-action--diagnostic-axes))

(defun right-action--construction-account (term)
  "Synthesize an exploratory account for nested construction TERM."
  (let* ((leaves (right-action--construction-leaves term))
         (provided (delete-dups
                    (apply #'append
                           (mapcar (lambda (leaf)
                                     (copy-sequence
                                      (plist-get (cdr (right-action--primitive leaf))
                                                 :provides)))
                                   leaves))))
         (required (delete-dups
                    (apply #'append
                           (mapcar (lambda (leaf)
                                     (copy-sequence
                                      (plist-get (cdr (right-action--primitive leaf))
                                                 :requires)))
                                   leaves))))
         (holes (seq-remove (lambda (requirement) (memq requirement provided)) required))
         (synergies
          (delq nil
                (list (when (and (memq 'audit-trail provided)
                                 (memq 'public-evidence provided))
                        'inspectable-work)
                      (when (and (memq 'authority provided)
                                 (memq 'maintenance provided))
                        'authorized-care)
                      (when (and (memq 'maintenance provided)
                                 (memq 'resilience provided))
                        'maintained-resilience)))))
    `((schema . "right-action-construction-account/v0")
      (term . ,term) (leaves . ,leaves) (provides . ,provided)
      (holes . ,holes) (concretizations . ,synergies)
      (diagnostic-vector . ,(right-action--sum-vector leaves))
      (standing . "synthetic-exploration-not-certified"))))

(defun right-action--render-term (term)
  "Render nested construction TERM without erasing its structure."
  (if (stringp term) term
    (format "(%s ⊕ %s)" (right-action--render-term (cadr term))
            (right-action--render-term (caddr term)))))

(autoload 'right-action-evolve-constructions "right-action-evolution" nil t)
(defvar-local right-action-construction-seed nil)
(defvar-keymap right-action-construction-mode-map
  "e" #'right-action-evolve-constructions)
(keymap-set right-action-construction-mode-map "e" #'right-action-evolve-constructions)

(define-derived-mode right-action-construction-mode special-mode
  "Right-Action-Construction"
  "Mode for inspecting a nested exploratory construction account.")

;;;###autoload
(defun right-action-compose-construction (names)
  "Compose primitive NAMES and display holes, synergies, and diagnostics."
  (interactive
   (list (completing-read-multiple
          "Primitives (in construction order): "
          (mapcar #'car right-action-construction-primitives-v0) nil t)))
  (let* ((term (right-action--nested-construction names))
         (account (right-action--construction-account term)))
    (with-current-buffer (get-buffer-create "*Right action construction*")
      (right-action-construction-mode)
      (setq right-action-construction-seed (copy-sequence names))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (right-action--render-term term) "\n\n")
        (insert "Standing: synthetic-exploration-not-certified\n")
        (insert "Diagnostic vector (not a scalar score):\n")
        (dolist (entry (alist-get 'diagnostic-vector account))
          (insert (format "  %-16s %d\n" (car entry) (cdr entry))))
        (insert (format "\nTyped holes: %s\n"
                        (if (alist-get 'holes account)
                            (mapconcat #'symbol-name (alist-get 'holes account) ", ")
                          "none")))
        (insert (format "Concretizations: %s\n"
                        (if (alist-get 'concretizations account)
                            (mapconcat #'symbol-name
                                       (alist-get 'concretizations account) ", ")
                          "none")))
        (insert "\nThese declared synergies are exploratory rewrite results, not observed outcomes.\n"
                "e: use this construction as a seed for the bounded Hazel experiment\n"))
      (goto-char (point-min))
      (display-buffer (current-buffer)))
    account))

(defun right-action--grammar-options (slot)
  "Return the declared options for grammar SLOT."
  (or (alist-get slot right-action-grammar-v0)
      (error "Unknown right-action grammar slot: %S" slot)))

(defun right-action--grammar-value-p (slot value)
  "Return non-nil when VALUE is declared for grammar SLOT."
  (assoc value (right-action--grammar-options slot)))

(defun right-action--sentence (subject question expectation projection)
  "Construct a typed client sentence from four declared grammar values."
  (dolist (pair `((:subject . ,subject) (:question . ,question)
                  (:expectation . ,expectation) (:projection . ,projection)))
    (unless (right-action--grammar-value-p (car pair) (cdr pair))
      (user-error "Undeclared %s value: %s" (car pair) (cdr pair))))
  `((schema . "right-action-sentence/v0")
    (subject . ,subject)
    (question . ,question)
    (expectation . ,expectation)
    (projection . ,projection)
    (standing . "constructed-not-checked")))

(defun right-action--render-sentence (sentence)
  "Render SENTENCE in the shared judgment notation."
  (format "Γ ; %s ⊢ %s ⇒ %s ▹ %s"
          (alist-get 'question sentence)
          (alist-get 'subject sentence)
          (alist-get 'expectation sentence)
          (alist-get 'projection sentence)))

(defun right-action--read-grammar-value (slot prompt)
  "Read one declared SLOT value using PROMPT."
  (completing-read prompt (mapcar #'car (right-action--grammar-options slot))
                   nil t))

(define-derived-mode right-action-sentence-mode special-mode "Right-Action-Sentence"
  "Mode for inspecting a constructed, not-yet-checked action sentence.")

;;;###autoload
(defun right-action-compose-sentence (subject question expectation projection)
  "Interactively construct and display a socio-technical action sentence."
  (interactive
   (list (right-action--read-grammar-value :subject "Subject kind: ")
         (right-action--read-grammar-value :question "Question/module: ")
         (right-action--read-grammar-value :expectation "Direction: ")
         (right-action--read-grammar-value :projection "Projection: ")))
  (let ((sentence (right-action--sentence subject question expectation projection)))
    (with-current-buffer (get-buffer-create "*Right action sentence*")
      (right-action-sentence-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (right-action--render-sentence sentence) "\n\n")
        (insert "Standing: constructed-not-checked\n")
        (insert "This sentence selects a question; it does not certify an action.\n\n")
        (dolist (slot '((subject . :subject) (question . :question)
                        (expectation . :expectation) (projection . :projection)))
          (let* ((value (alist-get (car slot) sentence))
                 (meaning (cdr (assoc value (right-action--grammar-options (cdr slot))))))
            (insert (format "%-12s %-28s %s\n" (capitalize (symbol-name (car slot)))
                            value meaning)))))
      (goto-char (point-min))
      (display-buffer (current-buffer)))
    sentence))

(defconst right-action-theory-vocabulary-v0
  '(("Arthur" "Arthur" "combine-as" "recursive combination · compatibility · complementarity")
    ("Simondon" "Simondon" "concretizes-as" "antagonism · corrective artifice · associated milieu · recurrence")
    ("Cybersyn" "Cybersyn" "coordinates-as" "variety · channel · escalation · autonomy boundary")
    ("Illich" "Illich" "affords conviviality" "access · user control · dependency · monopoly · limits")
    ("Ostrom" "Ostrom" "governs" "rule fit · monitoring · conflict · revision · nesting")
    ("MaxNeef" "Max-Neef" "affects need" "holder-specific need · satisfier · synergy · inhibition")
    ("Lucas" "Lucas" "uses participant knowledge" "participation · alternative purpose · production knowledge")
    ("Mondragon" "Mondragón" "participates in federation" "education · member authority · capital · maintenance")
    ("AIF" "AIF/Xiaoxiang" "moves phase" "observation · belief · selection · enactment · assurance")
    ("BenefitHarm" "Benefit and harm" "contributes to outcome" "counterfactual · confirmation · persistence · harm review"))
  "Design terms indexed from section 3 of the Right Action type theory.
Labels only: not a canonical sigil table or an executable theory ontology.")

(defun right-action-open-theory-module (id)
  "Visit the source judgment and residual vocabulary for module ID."
  (let* ((spec (assoc id right-action-theory-vocabulary-v0))
         (heading (nth 1 spec)))
    (unless heading (user-error "No theory vocabulary for %s" id))
    (find-file-read-only right-action-type-theory-file)
    (goto-char (point-min))
    (unless (re-search-forward (concat "^### " (regexp-quote heading) " — ") nil t)
      (user-error "Theory heading not found: %s" heading))
    (beginning-of-line)))

(defun right-action-theory-vocabulary-visit ()
  "Visit the type-theory judgment on the current vocabulary row."
  (interactive)
  (right-action-open-theory-module
   (or (tabulated-list-get-id) (user-error "No theory row here"))))

(defvar-keymap right-action-theory-vocabulary-mode-map
  "RET" #'right-action-theory-vocabulary-visit
  "g" #'right-action-browse-grammar)

(define-derived-mode right-action-theory-vocabulary-mode tabulated-list-mode
  "Right-Action-Theory"
  "Browse proposed theory distinctions, not runtime claims."
  (setq tabulated-list-format [("Module" 19 t) ("Judgment" 28 t) ("Design vocabulary" 80 nil)])
  (setq tabulated-list-padding 2)
  (setq-local mode-line-process '(" [design terms · RET source · g grammar]"))
  (tabulated-list-init-header))

;;;###autoload
(defun right-action-browse-theory-vocabulary ()
  "Browse theory-specific distinctions and their source judgments."
  (interactive)
  (with-current-buffer (get-buffer-create "*Right action theory vocabulary*")
    (right-action-theory-vocabulary-mode)
    (setq tabulated-list-entries
          (mapcar (lambda (row) (list (car row) (vconcat (cdr row))))
                  right-action-theory-vocabulary-v0))
    (tabulated-list-print t)
    (goto-char (point-min))
    (display-buffer (current-buffer))))

(defvar-keymap right-action-grammar-mode-map
  "m" #'right-action-browse-theory-vocabulary)

(define-derived-mode right-action-grammar-mode tabulated-list-mode
  "Right-Action-Grammar"
  "Mode for browsing the sentence skeleton, not the theory vocabulary."
  (setq-local mode-line-process '(" [sentence slots · m theory vocabulary]"))
  (setq tabulated-list-format [("Slot" 16 t) ("Token" 30 t) ("Meaning" 68 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;;###autoload
(defun right-action-browse-grammar ()
  "Browse every declared v0 sentence component and its meaning."
  (interactive)
  (with-current-buffer (get-buffer-create "*Right action grammar*")
    (right-action-grammar-mode)
    (setq tabulated-list-entries
          (cl-loop for entry in right-action-grammar-v0
                   for slot = (car entry)
                   for options = (cdr entry)
                   append (cl-loop for option in options
                                   for token = (car option)
                                   for meaning = (cdr option)
                                   collect (list (format "%s/%s" slot token)
                                                 (vector (substring (symbol-name slot) 1)
                                                         token meaning)))))
    (tabulated-list-print t)
    (goto-char (point-min))
    (display-buffer (current-buffer))))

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

;;;###autoload
(defun right-action-open-extension-guide ()
  "Open the browse, critique and extend guide for the disposable commons room."
  (interactive)
  (let ((guide (expand-file-name "right-action-combiners/commons-release/README.md"
                                 (file-name-directory right-action-type-theory-file))))
    (unless (file-readable-p guide) (user-error "Right-action extension guide not found: %s" guide))
    (find-file-read-only guide)))

;;;###autoload
(defun right-action-open-hazel-crosswalk ()
  "Open the read-only implementation audit for the right-action Hazel layer."
  (interactive)
  (let ((file (expand-file-name "RIGHT-ACTION-HAZEL-CROSSWALK-V0.md"
                                (file-name-directory right-action-type-theory-file))))
    (unless (file-readable-p file) (user-error "Right-action crosswalk not found: %s" file))
    (find-file-read-only file)))

;;;###autoload
(defun right-action-open-uptake-queue ()
  "Open the investigation queue for uptake of existing FUTON features."
  (interactive)
  (let ((file (expand-file-name "RIGHT-ACTION-UPTAKE-QUEUE-V0.md"
                                (file-name-directory right-action-type-theory-file))))
    (unless (file-readable-p file) (user-error "Uptake queue not found: %s" file))
    (find-file-read-only file)))

(autoload 'right-action-review-account "right-action-review" nil t)
(autoload 'right-action-review-run-ci "right-action-review" nil t)

(defun right-action--completion-dispatch ()
  "Fallback dispatcher when Transient is unavailable."
  (pcase (completing-read "Right action: "
                          '("Compose construction" "Compose sentence" "Browse grammar"
                            "Inspect benefitPath" "Evolve Hazel constructions" "Open type theory"
                            "Open Hazel crosswalk" "Open uptake queue" "Open extension guide"
                            "Review Account(FUTON)" "Run Account CI" "Browse theory vocabulary")
                          nil t)
    ("Compose construction" (call-interactively #'right-action-compose-construction))
    ("Compose sentence" (call-interactively #'right-action-compose-sentence))
    ("Browse grammar" (right-action-browse-grammar))
    ("Inspect benefitPath" (right-action-run-benefit-path))
    ("Evolve Hazel constructions" (call-interactively #'right-action-evolve-constructions))
    ("Open type theory" (right-action-open-type-theory))
    ("Open Hazel crosswalk" (right-action-open-hazel-crosswalk))
    ("Open uptake queue" (right-action-open-uptake-queue))
    ("Open extension guide" (right-action-open-extension-guide))
    ("Review Account(FUTON)" (right-action-review-account))
    ("Run Account CI" (right-action-review-run-ci))
    ("Browse theory vocabulary" (right-action-browse-theory-vocabulary))))

(declare-function haz-dispatch-with-tunings "haz-transient" (tunings))

(defun right-action--ensure-transient ()
  "Register right-action as a haz.el tuning; return non-nil on success."
  (when (and (require 'haz-transient nil t)
             (fboundp 'haz-dispatch-with-tunings))
    (eval
     '(haz-define-tuning right-action
        :groups
        (("Sentence grammar"
          ("c" "Compose sentence" right-action-compose-sentence)
          ("g" "Browse sentence slots" right-action-browse-grammar)
          ("m" "Browse theory vocabulary" right-action-browse-theory-vocabulary)
          ("N" "Nested construction" right-action-compose-construction))
         ("Checked accounts"
          ("b" "Run benefitPath" right-action-run-benefit-path)
          ("e" "Evolve Hazel constructions" right-action-evolve-constructions))
         ("Review"
          ("a" "Review claims and non-claims" right-action-review-account)
          ("v" "Run Account CI" right-action-review-run-ci))
         ("Design objects"
          ("t" "Open type theory" right-action-open-type-theory)
          ("i" "Index: Hazel implementation crosswalk" right-action-open-hazel-crosswalk)
          ("u" "Open uptake queue" right-action-open-uptake-queue)
          ("x" "Extend: commons example" right-action-open-extension-guide)))))
    t))

;;;###autoload
(defun right-action-dispatch ()
  "Open the right-action menu through haz.el, or a completion fallback."
  (interactive)
  (if (right-action--ensure-transient)
      (haz-dispatch-with-tunings '(right-action))
    (right-action--completion-dispatch)))

(provide 'right-action)
;;; right-action.el ends here
