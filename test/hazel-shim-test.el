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

(ert-deftest hazel-shim-reazon-names-are-haz-reazon-functions ()
  "The hazel-reazon- names call the haz-reazon definitions themselves."
  (require 'hazel-reazon)
  (let ((chase (lambda (sym)
                 ;; Follow symbol forwarding; nil (void function) stops the
                 ;; chase so a dropped alias fails here instead of hanging.
                 (let ((def (symbol-function sym)))
                   (while (and def (symbolp def))
                     (setq def (symbol-function def)))
                   def))))
    (should (eq (funcall chase 'hazel-reazon-query)
                (funcall chase 'haz-reazon-query)))
    (should (eq (funcall chase 'hazel-reazon--membero)
                (funcall chase 'haz-reazon--membero)))
    (should (eq (funcall chase 'hazel-reazon--suggestiono)
                (funcall chase 'haz-reazon--suggestiono))))
  ;; And they answer the same, on data.
  (should (equal (hazel-reazon-query "named holes"
                                     '(:open ("x") :open_holes t) nil)
                 (haz-reazon-query "named holes"
                                   '(:open ("x") :open_holes t) nil))))

(ert-deftest hazel-shim-dispatch-is-haz-dispatch-and-hazel-menu-is-gone ()
  "C-c C-m in a hazel-mode buffer is haz-dispatch, inherited from
haz-mode-map; loading every room never pulls in the retired hazel-menu."
  (with-temp-buffer
    (hazel-mode)
    (should (eq (key-binding (kbd "C-c C-m")) #'haz-dispatch)))
  (dolist (feature '(hazel-reazon hazel-notice-pilot hazel-cascade-review
                     hazel-commons-review hazel-type-slicing hazel-wm-room))
    (require feature))
  (should-not (featurep 'hazel-menu)))

(provide 'hazel-shim-test)
;;; hazel-shim-test.el ends here
