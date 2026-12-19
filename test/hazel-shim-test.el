;;; hazel-shim-test.el --- Pin the hazel-mode -> haz.el aliasing -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-mode)
(require 'haz-transient)

(ert-deftest hazel-shim-buffer-local-aliases-share-haz-bindings ()
  "A room's buffer-local setq of the hazel-mode-- name is haz's binding.
haz.el's own menu code keys on `haz--observation': the built-in Query
group appears exactly when it is non-nil, which is what a room sets
through the alias."
  (with-temp-buffer
    (hazel-mode)
    ;; The mode is derived from haz-mode, so haz's predicates fire.
    (should (derived-mode-p 'haz-mode))
    (setq hazel-mode--observation
          '(:program "let x = ¿ in x" :revision 0 :open ("x") :open_holes t))
    (should (eq hazel-mode--observation haz--observation))
    (should (seq-find (lambda (group) (equal (car group) "Query"))
                      (haz--builtin-groups)))
    (setq hazel-mode--observation nil)
    (should-not (seq-find (lambda (group) (equal (car group) "Query"))
                          (haz--builtin-groups))))
  ;; The projection-state vars are the same binding too: insert through
  ;; the aliased function and read both names.
  (with-temp-buffer
    (hazel-mode)
    (let ((inhibit-read-only t))
      (hazel-mode-insert-projection '(:program "let x = ¿ in x" :revision 0)))
    (should (eq hazel-mode--projection-start haz--projection-start))
    (should (eq hazel-mode--projection-end haz--projection-end))
    (should (eq hazel-mode--candidate-fills haz--candidate-fills))
    (should (eq hazel-mode--source-only haz--source-only))))

(provide 'hazel-shim-test)
;;; hazel-shim-test.el ends here
