;;; hazel-menu.el --- Contextual controls for Hazel views -*- lexical-binding: t; -*-

(require 'hazel-mode)
(require 'transient)
(require 'hazel-commons-review)

(defun hazel-menu--can-query-p () hazel-mode--observation)
(defun hazel-menu--can-refresh-p () hazel-mode-refresh-command)
(defun hazel-menu--can-fill-p () hazel-mode-fill-command)
(defun hazel-menu--can-test-stale-p () hazel-mode-stale-command)
(defun hazel-menu--can-follow-source-p () hazel-mode-source-command)
(defun hazel-menu--can-choose-case-p () hazel-mode-case-command)
(defun hazel-menu--can-choose-residual-p () hazel-mode-residual-command)
(defun hazel-menu--can-toggle-room-view-p () hazel-mode-room-view-command)

(defun hazel-menu-refresh () (interactive) (call-interactively hazel-mode-refresh-command))
(defun hazel-menu-fill () (interactive) (call-interactively hazel-mode-fill-command))
(defun hazel-menu-try-stale () (interactive) (call-interactively hazel-mode-stale-command))
(defun hazel-menu-follow-source () (interactive) (call-interactively hazel-mode-source-command))
(defun hazel-menu-choose-case () (interactive) (call-interactively hazel-mode-case-command))
(defun hazel-menu-choose-residual () (interactive) (call-interactively hazel-mode-residual-command))
(defun hazel-menu-toggle-room-view () (interactive) (call-interactively hazel-mode-room-view-command))

(transient-define-prefix hazel-menu ()
  "Control the current Hazel projection."
  [["Navigate / query"
    ("n" "Next visible hole" hazel-mode-next-hole)
    ("p" "Previous visible hole" hazel-mode-previous-hole)
    ("l" "Inspect nearby NDJSON" hazel-mode-open-nearby-log :if hazel-mode--nearby-logs)
    ("r" "Ask Reazon" hazel-mode-query :if hazel-menu--can-query-p)]
   ["Review"
    ("h" "Open Commons review HUD" hazel-commons-review :if hazel-commons-review-source-p)
    ("g" "Refresh / reset" hazel-menu-refresh :if hazel-menu--can-refresh-p)
    ("v" "Baseline / recorded replay" hazel-menu-toggle-room-view :if hazel-menu--can-toggle-room-view-p)
    ("c" "Choose model case" hazel-menu-choose-case :if hazel-menu--can-choose-case-p)
    ("e" "Inspect missing evidence / residual" hazel-menu-choose-residual :if hazel-menu--can-choose-residual-p)
    ("a" "Follow alignment to submission" hazel-menu-follow-source :if hazel-menu--can-follow-source-p)]
   ["Submit to Hazel"
    ("f" "Fill fixture hole" hazel-menu-fill :if hazel-menu--can-fill-p)
    ("s" "Try stale fixture edit" hazel-menu-try-stale :if hazel-menu--can-test-stale-p)]])

(provide 'hazel-menu)
;;; hazel-menu.el ends here
