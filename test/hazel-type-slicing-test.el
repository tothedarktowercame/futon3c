;;; hazel-type-slicing-test.el --- Actual Hazel diagnostics and witnesses -*- lexical-binding: t; -*-

(require 'ert)
(require 'hazel-type-slicing)

(ert-deftest hazel-type-slicing-separates-synthesis-context-and-model-check ()
  (save-window-excursion
    (unwind-protect
        (progn
          (hazel-type-slicing)
          (should (derived-mode-p 'hazel-mode))
          (should buffer-read-only)
          (should (eq (window-parameter (get-buffer-window hazel-type-slicing--panel) 'window-side) 'right))
          (let ((expectations '("Expecting type Coherence but got inconsistent type ports_fit=Bool, route=String"
                                "Expecting type Int but got inconsistent type ports_fit=Bool, route=String"
                                "Expecting type Coherence but got inconsistent type Int"
                                "Hazel analyze: no static errors"
                                "(ports_fit=true, bypass_coherent=false, governed_coherent=true)")))
            (dolist (case hazel-type-slicing--cases)
              (unless (eq case (car hazel-type-slicing--cases)) (hazel-type-slicing--check case))
              (with-current-buffer hazel-type-slicing--panel
                (let ((until (+ (float-time) 20)))
                  (while (and hazel-type-slicing--job (< (float-time) until))
                    (accept-process-output nil 0.05)))
                (should-not hazel-type-slicing--job)
                (should (string-match-p (regexp-quote (pop expectations)) (buffer-string))))
              (when (equal (nth 1 case) "hole")
                (with-current-buffer hazel-type-slicing--program
                  (should (= (length (hazel-mode--hole-positions)) 1)))))))
      (dolist (name (list hazel-type-slicing--panel hazel-type-slicing--program))
        (when (get-buffer name) (kill-buffer name))))))

;;; hazel-type-slicing-test.el ends here
