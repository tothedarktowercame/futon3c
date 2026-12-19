;;; right-action-test.el --- Tests for right-action.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(load-file "/home/joe/code/futon3c/emacs/right-action.el")

(defconst right-action-test--value
  "[(case_name=\"proposed-only\", contribution=(kind=\"proposed-benefit-path\"), residuals=[\"path-observation\"] ++ [\"participant-confirmation\"] ++ [\"harm-review\"], benefit_certified=false), (case_name=\"checked-benefit-path\", contribution=(kind=\"proposed-benefit-path\"), residuals=[] ++ [] ++ [], benefit_certified=true)]")

(ert-deftest right-action-protocol-ignores-non-json-diagnostics ()
  (let* ((text (concat "SLOW PARSE: unrelated diagnostic\n"
                       "{\"status\":\"looked\",\"value\":\"ok\",\"open\":[],\"open_holes\":false}\n"))
         (events (right-action--protocol-events text)))
    (should (= 1 (length events)))
    (should (equal "ok" (right-action--looked-value events)))))

(ert-deftest right-action-parses-typed-residuals-and-certification ()
  (let ((rows (right-action--parse-benefit-cases right-action-test--value)))
    (should (= 2 (length rows)))
    (should (equal
             ["proposed-only" "proposed-benefit-path"
              "path-observation, participant-confirmation, harm-review" "no"]
             (cadr (assoc "proposed-only" rows))))
    (should (equal
             ["checked-benefit-path" "proposed-benefit-path" "none" "yes"]
             (cadr (assoc "checked-benefit-path" rows))))))

(ert-deftest right-action-refuses-open-hazel-holes ()
  (should-error
   (right-action--looked-value
    (list '((status . "looked") (value . "x") (open . []) (open_holes . t))))))

(ert-deftest right-action-runner-populates-inspection-buffer ()
  (let ((event (json-serialize
                `((status . "looked")
                  (value . ,right-action-test--value)
                  (open . [])
                  (open_holes . :false)))))
    (cl-letf (((symbol-function 'right-action--run-hazel)
               (lambda () event))
              ((symbol-function 'display-buffer) #'ignore))
      (right-action-run-benefit-path)
      (with-current-buffer "*Right action: benefitPath*"
        (should (= 2 (length tabulated-list-entries)))
        (should (derived-mode-p 'right-action-account-mode))))))

(ert-deftest right-action-completion-fallback-routes-to-theory ()
  (let (opened)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Open type theory"))
              ((symbol-function 'right-action-open-type-theory)
               (lambda () (setq opened t))))
      (right-action--completion-dispatch)
      (should opened))))

(ert-deftest right-action-fallback-opens-commons-guide-read-only ()
  (save-window-excursion
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Open extension guide")))
      (right-action--completion-dispatch)
      (unwind-protect
          (progn
            (should buffer-read-only)
            (should (string-suffix-p "commons-release/README.md" buffer-file-name))
            (should (string-match-p "may_release" (buffer-string))))
        (kill-buffer (current-buffer))))))

(ert-deftest right-action-fallback-opens-hazel-crosswalk-read-only ()
  (save-window-excursion
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Open Hazel crosswalk")))
      (right-action--completion-dispatch)
      (unwind-protect
          (progn
            (should buffer-read-only)
            (should (string-suffix-p "RIGHT-ACTION-HAZEL-CROSSWALK-V0.md" buffer-file-name))
            (should (string-search "Theory-to-code crosswalk" (buffer-string))))
        (kill-buffer (current-buffer))))))

(ert-deftest right-action-uptake-queue-opens-read-only ()
  (save-window-excursion
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Open uptake queue")))
      (right-action--completion-dispatch)
      (unwind-protect
          (progn
            (should buffer-read-only)
            (should (string-suffix-p "RIGHT-ACTION-UPTAKE-QUEUE-V0.md" buffer-file-name))
            (should (string-search "Coverage tail" (buffer-string))))
        (kill-buffer (current-buffer))))))

(ert-deftest right-action-theory-vocabulary-distinguishes-theory-from-sentence-slots ()
  (save-window-excursion
    (right-action-browse-grammar)
    (with-current-buffer "*Right action grammar*"
      (should (= 20 (length tabulated-list-entries)))
      (should (eq (key-binding (kbd "m")) 'right-action-browse-theory-vocabulary)))
    (right-action-browse-theory-vocabulary)
    (with-current-buffer "*Right action theory vocabulary*"
      (should (= 10 (length tabulated-list-entries)))
      (should (assoc "Simondon" tabulated-list-entries))
      (should (search-forward "associated milieu" nil t)))
    (dolist (row right-action-theory-vocabulary-v0)
      (right-action-open-theory-module (car row))
      (should (looking-at (regexp-quote (concat "### " (nth 1 row) " — ")))))))

(ert-deftest right-action-grammar-has-all-ten-question-modules ()
  (should (= 10 (length (right-action--grammar-options :question))))
  (should (right-action--grammar-value-p :question "concretizes-as"))
  (should (right-action--grammar-value-p :question "contributes-to-benefit")))

(ert-deftest right-action-sentence-is-deterministic-and-explicitly-unchecked ()
  (let ((sentence (right-action--sentence
                   "composition" "concretizes-as" "check" "residuals")))
    (should (equal "right-action-sentence/v0" (alist-get 'schema sentence)))
    (should (equal "constructed-not-checked" (alist-get 'standing sentence)))
    (should (equal "Γ ; concretizes-as ⊢ composition ⇒ check ▹ residuals"
                   (right-action--render-sentence sentence)))))

(ert-deftest right-action-sentence-refuses-undeclared-token ()
  (should-error
   (right-action--sentence "composition" "certifies-right-action"
                           "check" "residuals")
   :type 'user-error))

(ert-deftest right-action-composer-displays-meaning-and-standing ()
  (cl-letf (((symbol-function 'display-buffer) #'ignore))
    (right-action-compose-sentence
     "place" "governs" "synthesize" "sources")
    (with-current-buffer "*Right action sentence*"
      (should (derived-mode-p 'right-action-sentence-mode))
      (should (string-match-p "constructed-not-checked" (buffer-string)))
      (should (string-match-p "Ostrom: situated and nested governance"
                              (buffer-string))))))

(ert-deftest right-action-browser-enumerates-every-declared-token ()
  (cl-letf (((symbol-function 'display-buffer) #'ignore))
    (right-action-browse-grammar)
    (with-current-buffer "*Right action grammar*"
      (should (= (apply #'+ (mapcar (lambda (entry) (length (cdr entry)))
                                     right-action-grammar-v0))
                 (length tabulated-list-entries))))))

(ert-deftest right-action-nested-recombination-preserves-order-and-structure ()
  (let ((term (right-action--nested-construction
               '("work-events" "trace" "public-evidence"))))
    (should (equal '(:combine (:combine "work-events" "trace") "public-evidence")
                   term))
    (should (equal "((work-events ⊕ trace) ⊕ public-evidence)"
                   (right-action--render-term term)))))

(ert-deftest right-action-construction-exposes-missing-authority ()
  (let* ((term (right-action--nested-construction '("funded-care" "shock-buffer")))
         (account (right-action--construction-account term)))
    (should (equal '(authority) (alist-get 'holes account)))
    (should (member 'maintained-resilience (alist-get 'concretizations account)))
    (should (equal "synthetic-exploration-not-certified"
                   (alist-get 'standing account)))))

(ert-deftest right-action-concretization-requires-both-components ()
  (let ((only-trace (right-action--construction-account "trace"))
        (combined (right-action--construction-account
                   (right-action--combine "trace" "public-evidence"))))
    (should-not (member 'inspectable-work (alist-get 'concretizations only-trace)))
    (should (member 'inspectable-work (alist-get 'concretizations combined)))))

(ert-deftest right-action-construction-refuses-unknown-leaf ()
  (should-error (right-action--construction-account "magic-bloom-machine")
                :type 'user-error))

(ert-deftest right-action-construction-display-refuses-scalar-certification ()
  (cl-letf (((symbol-function 'display-buffer) #'ignore))
    (right-action-compose-construction
     '("work-events" "trace" "public-evidence" "community-authority"
       "funded-care" "shock-buffer"))
    (with-current-buffer "*Right action construction*"
      (should (string-match-p "Diagnostic vector (not a scalar score)"
                              (buffer-string)))
      (should (string-match-p "synthetic-exploration-not-certified"
                              (buffer-string)))
      (should-not (string-match-p "right action certified" (buffer-string))))))

;;; right-action-test.el ends here
