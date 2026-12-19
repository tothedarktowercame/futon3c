;;; hazel-mode.el --- Thin compatibility layer over haz.el -*- lexical-binding: t; -*-

;; futon3c's Hazel rooms predate haz.el
;; (https://github.com/tothedarktowercame/haz.el), which
;; was extracted from this file and has grown since (the hole glyph
;; display and per-hole menu, haz-transient tunings).  This file keeps
;; the `hazel-mode-' names the rooms and their tests use working, while
;; the code itself lives in haz.el.  New work should use the `haz-'
;; names directly.

;;; Code:

(require 'haz)
(require 'cl-lib)

(defgroup hazel nil
  "Hazel structural editing projections (compat group; see `haz')."
  :group 'languages)

;;;; Faces

;; Same face as `haz-hole-face' under its historical name.  Rooms only
;; compare the symbol (`eq'), so an alias keeps both display and tests.
(put 'hazel-hole-face 'face-alias 'haz-hole-face)

;;;; Function aliases (behaviour identical modulo the prefix)

(defalias 'hazel-mode--file-bytes #'haz-file-bytes
  "Alias for `haz-file-bytes'.")
(defalias 'hazel-mode--read-rows #'haz-read-rows
  "Alias for `haz-read-rows'.")
(defalias 'hazel-mode--nearby-logs #'haz--nearby-logs
  "Alias for `haz--nearby-logs'.")
(defalias 'hazel-mode-open-nearby-log #'haz-open-nearby-log
  "Alias for `haz-open-nearby-log'.")
(defalias 'hazel-mode--match-token #'haz--match-token
  "Alias for `haz--match-token'.")
(defalias 'hazel-mode--font-lock-match-token #'haz--font-lock-match-token
  "Alias for `haz--font-lock-match-token'.")
(defalias 'hazel-mode-clear-projection #'haz-clear-projection
  "Alias for `haz-clear-projection'.")
(defalias 'hazel-mode-insert-source #'haz-insert-source
  "Alias for `haz-insert-source'.")
(defalias 'hazel-mode-insert-projection #'haz-insert-projection
  "Alias for `haz-insert-projection'.")
(defalias 'hazel-mode--hole-positions #'haz--hole-positions
  "Alias for `haz--hole-positions'.")
(defalias 'hazel-mode--jump-hole #'haz--jump-hole
  "Alias for `haz--jump-hole'.")
(defalias 'hazel-mode-next-hole #'haz-next-hole
  "Alias for `haz-next-hole'.")
(defalias 'hazel-mode-previous-hole #'haz-previous-hole
  "Alias for `haz-previous-hole'.")
(defalias 'hazel-mode-query #'haz-query
  "Alias for `haz-query'.")

;;;; Buffer-local state (aliased: rooms read and write these directly)

;; `defvaralias' shares the variable cell, including buffer-local
;; bindings: a room's buffer-local `setq' of `hazel-mode--observation'
;; is the same binding as `haz--observation' in that buffer.
(defvaralias 'hazel-mode--observation 'haz--observation
  "Alias for `haz--observation'.")
(defvaralias 'hazel-mode--projection-start 'haz--projection-start
  "Alias for `haz--projection-start'.")
(defvaralias 'hazel-mode--projection-end 'haz--projection-end
  "Alias for `haz--projection-end'.")
(defvaralias 'hazel-mode--source-only 'haz--source-only
  "Alias for `haz--source-only'.")
(defvaralias 'hazel-mode--candidate-fills 'haz--candidate-fills
  "Alias for `haz--candidate-fills'.")

;;;; Per-room command slots (kept until the rooms move to haz tunings)

(defvar-local hazel-mode-refresh-command nil)
(defvar-local hazel-mode-fill-command nil)
(defvar-local hazel-mode-stale-command nil)
(defvar-local hazel-mode-source-command nil)
(defvar-local hazel-mode-case-command nil)
(defvar-local hazel-mode-residual-command nil)
(defvar-local hazel-mode-room-view-command nil)

(declare-function hazel-menu "hazel-menu" ())

(defun hazel-mode-dispatch ()
  "Open the contextual controls for the current Hazel room."
  (interactive)
  (unless (require 'hazel-menu nil t)
    (user-error "Hazel's Transient menu is not on load-path"))
  (call-interactively #'hazel-menu))

;;;; Font lock

;; Rooms check (eq (car font-lock-defaults) 'hazel-mode--font-lock), so
;; the keyword list keeps its historical NAME.  Group 4 keeps the
;; historical face symbol so room tests comparing `eq' pass, while the
;; display glyph and keymap come from haz.el.
(defun hazel-mode--hole-face-spec ()
  "`haz--hole-face-spec' with the historical face symbol."
  (if (equal haz-hole-glyph "¿")
      `(face hazel-hole-face keymap ,haz-hole-map)
    `(face hazel-hole-face display ,haz-hole-glyph keymap ,haz-hole-map)))

(defconst hazel-mode--font-lock
  '((hazel-mode--font-lock-match-token
     (1 font-lock-string-face nil t)
     (2 font-lock-keyword-face nil t)
     (3 font-lock-constant-face nil t)
     (4 (hazel-mode--hole-face-spec) nil t)))
  "Font lock for hazel-mode buffers; group 4 uses the aliased face.")

;;;; Mode

(defvar-keymap hazel-mode-map
  "M-n" #'hazel-mode-next-hole
  "M-p" #'hazel-mode-previous-hole
  "C-c C-q" #'hazel-mode-query
  "C-c C-m" #'hazel-mode-dispatch)

;;;###autoload
(define-derived-mode hazel-mode haz-mode "Hazel"
  "Read-only major mode for Hazel projections and visited source files.
Thin layer over `haz-mode'; see hazel-mode.el's header.

\\{hazel-mode-map}"
  :group 'hazel
  (setq-local font-lock-defaults '(hazel-mode--font-lock t)))

;;;###autoload
;; .hz files open in hazel-mode, not haz-mode, so that C-c C-m keeps the
;; room verbs of hazel-menu (e.g. the Commons review HUD on
;; commons-release.hz) until the rooms move to haz tunings.
(add-to-list 'auto-mode-alist '("\\.hz\\'" . hazel-mode))

(provide 'hazel-mode)
;;; hazel-mode.el ends here
