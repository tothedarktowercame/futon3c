;;; right-action-tuning-test.el --- right-action as a haz.el tuning -*- lexical-binding: t; -*-

;; Run from the repository root:
;;   emacs -Q --batch -L emacs -L /home/joe/code/haz.el \
;;     -L $(ls -d ~/.emacs.d/elpa/reazon-*) \
;;     -l test/right-action-tuning-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'transient)
(load-file "/home/joe/code/futon3c/emacs/right-action.el")

;; The key -> command layout right-action had as a private Transient,
;; kept here as the contract the haz.el tuning must preserve.
(defconst right-action-tuning-test--layout
  '(("c" . right-action-compose-sentence)
    ("g" . right-action-browse-grammar)
    ("m" . right-action-browse-theory-vocabulary)
    ("N" . right-action-compose-construction) ; was "n" until 2026-12-19
    ("b" . right-action-run-benefit-path)
    ("e" . right-action-evolve-constructions)
    ("a" . right-action-review-account)
    ("v" . right-action-review-run-ci)
    ("t" . right-action-open-type-theory)
    ("i" . right-action-open-hazel-crosswalk)
    ("u" . right-action-open-uptake-queue)
    ("x" . right-action-open-extension-guide)))

(ert-deftest right-action-dispatch-offers-the-same-keys-through-haz ()
  (skip-unless (require 'haz-transient nil t))
  (with-temp-buffer
    ;; Any buffer, not a haz-mode buffer: no Hazel built-ins appear.
    (right-action-dispatch)
    (unwind-protect
        (dolist (binding right-action-tuning-test--layout)
          (should (eq (lookup-key transient--transient-map (car binding))
                      (cdr binding))))
      (transient--do-exit))))

(ert-deftest right-action-dispatch-falls-back-without-haz ()
  (let ((require-calls nil) (browsed nil))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _)
                 (push feature require-calls)
                 nil))                ; haz-transient is "not loadable"
              ((symbol-function 'completing-read)
               (lambda (_prompt _collection &rest _) "Browse grammar"))
              ((symbol-function 'right-action-browse-grammar)
               (lambda () (setq browsed t))))
      ;; require of haz-transient fails: the fallback path is taken.
      (right-action-dispatch)
      (should (memq 'haz-transient require-calls))
      (should browsed))))

(ert-deftest right-action-tuning-coexists-with-haz-mode-built-ins ()
  (skip-unless (require 'haz nil t))
  ;; "Nested construction" moved from n to N (Joe, 2026-12-19) so that
  ;; right-action can be enabled inside a haz-mode buffer: n/p stay the
  ;; built-in hole jumps and the menu builds without a duplicate key.
  (right-action--ensure-transient)
  (with-temp-buffer
    (haz-mode)
    (setq haz-tunings '(right-action))
    (let ((keys (mapcan (lambda (group)
                          (mapcar #'car (append (cdr (append group nil)) nil)))
                        (haz--dispatch-groups))))
      (should (member "n" keys))
      (should (member "N" keys))
      (should (= (length keys) (length (delete-dups (copy-sequence keys))))))))

(provide 'right-action-tuning-test)
;;; right-action-tuning-test.el ends here
