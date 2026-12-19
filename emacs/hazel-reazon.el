;;; hazel-reazon.el --- Thin compatibility layer over haz-reazon -*- lexical-binding: t; -*-

;; futon3c's rooms predate haz.el (github.com/tothedarktowercame/haz.el);
;; the Reazon relations were extracted there unchanged.  This file keeps
;; the `hazel-reazon-' names working as aliases; the relations live in
;; haz-reazon.  New work should use the `haz-' names directly.

;;; Code:

(require 'haz-reazon)

(defalias 'hazel-reazon--membero 'haz-reazon--membero
  "Alias for `haz-reazon--membero'.")

(defalias 'hazel-reazon--suggestiono 'haz-reazon--suggestiono
  "Alias for `haz-reazon--suggestiono'.")

(defalias 'hazel-reazon-query #'haz-reazon-query
  "Alias for `haz-reazon-query'.")

(provide 'hazel-reazon)
;;; hazel-reazon.el ends here
