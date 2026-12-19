;;; right-action-evolution-test.el --- Hazel search checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'right-action-evolution)

(ert-deftest right-action-evolution-refuses-extra-or-misbound-case-results ()
  (let* ((population '((("work-events") nil seed)))
         (fields "evidence=true, care=false, missing_events=false, missing_trace=false, missing_authority=false")
         (good (format "[(case_name=\"0\", %s)]" fields)))
    (should (plist-get (car (right-action-evolution--parse good population)) :evidence))
    (should-error (right-action-evolution--parse (format "[(case_name=\"1\", %s)]" fields) population))
    (should-error (right-action-evolution--parse (concat good " extra") population))))

(ert-deftest right-action-evolution-real-replay-finds-assumption-sensitive-constructions ()
  (skip-unless (file-executable-p (expand-file-name "hazel" right-action-hazel-root)))
  (let* ((unavailable (right-action-evolution--run nil))
         (assumed (right-action-evolution--run t))
         (last-unavailable (nth 2 unavailable))
         (best-unavailable (car (nth 3 last-unavailable)))
         (best-assumed (car (nth 3 (nth 2 assumed)))))
    (should (equal (mapcar #'car unavailable) '(0 1 2)))
    (should (eq (plist-get best-unavailable :evidence) t))
    (should-not (plist-get best-unavailable :care))
    (should (seq-some (lambda (entry)
                        (and (member "funded-care" (plist-get entry :genes))
                             (member "authority-for-funded-care" (plist-get entry :residuals))))
                      (nth 2 last-unavailable)))
    (should (eq (plist-get best-assumed :evidence) t))
    (should (eq (plist-get best-assumed :care) t))
    (should-not (plist-get best-assumed :residuals))
    (should (plist-get best-assumed :parent))
    (should-not (equal (plist-get best-assumed :genes) (plist-get best-assumed :parent)))
    (save-window-excursion
      (unwind-protect
          (progn
            (right-action-evolution--draw unavailable nil nil)
            (should buffer-read-only)
            (goto-char (point-min))
            (search-forward "(work-events ⊕ public-evidence)")
            (button-activate (button-at (1- (point))))
            (with-current-buffer "*Right Action Search · Hazel*"
              (should (derived-mode-p 'hazel-mode))
              (should (looking-at "  check(false)(\"0\")"))))
        (dolist (name '("*Right Action Construction Search*" "*Right Action Search · Hazel*"))
          (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))))

(provide 'right-action-evolution-test)
