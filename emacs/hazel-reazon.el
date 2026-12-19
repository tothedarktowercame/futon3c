;;; hazel-reazon.el --- Reazon queries over Hazel observations -*- lexical-binding: t; -*-

(require 'reazon)

(reazon-defrel hazel-reazon--membero (item items)
  "Relate ITEM to an element of the finite list ITEMS."
  (reazon-fresh (head tail)
    (reazon-conso head tail items)
    (reazon-conde
     ((reazon-== head item))
     ((hazel-reazon--membero item tail)))))

(reazon-defrel hazel-reazon--suggestiono (open candidates suggestion)
  "A declared SUGGESTION is available only when the observation is open."
  (reazon-== open t)
  (hazel-reazon--membero suggestion candidates))

(defun hazel-reazon-query (question observation candidates)
  "Run QUESTION over OBSERVATION and its declared CANDIDATES.
No query calls Hazel, changes a revision, or checks a proposed fill."
  (let ((open (plist-get observation :open_holes))
        (names (append (plist-get observation :open) nil)))
    (pcase question
      ("open-hole status"
       (reazon-run* q
         (reazon-conde ((reazon-== open t) (reazon-== q "open holes"))
                       ((reazon-== open :false) (reazon-== q "no open holes")))))
      ("named holes" (reazon-run* q (hazel-reazon--membero q names)))
      ("fill suggestions" (reazon-run* q (hazel-reazon--suggestiono open candidates q)))
      (_ (user-error "Unknown Reazon question: %s" question)))))

(provide 'hazel-reazon)
;;; hazel-reazon.el ends here
