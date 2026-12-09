;;; bizmodel-explore.el --- Walk a federation of co-ops, one kind of business at a time -*- lexical-binding: t; -*-

;;; Commentary:
;; M-x bizmodel-explore
;;
;; A front end to futon3c.bizmodel.explore (M-implementation-reconsidered).
;; The buffer shows the federation serving some kinds of business, what the
;; checks on its composed model find, and the kinds it could enter next with
;; what each would take.  Nothing is stored: every screen is computed in the
;; futon3c JVM from the composed models, through Drawbridge.
;;
;;   RET  enter the kind at point (or, on a served kind, show its terms)
;;   t    terms for the kind at point: incumbent's contract against the co-op's
;;   u    undo the last kind entered
;;   r    start again from one kind
;;   l    set or clear the levy co-ops pay the platform
;;   m    market runs from the first kind served, under different undertakings
;;   g    refresh
;;   q    quit

;;; Code:

(require 'json)
(require 'subr-x)
(require 'drawbridge-eval)

(defvar-local bizmodel-explore--served nil "Kinds served, in the order entered.")
(defvar-local bizmodel-explore--levy nil "Levy per unit of capability, or nil.")

(defun bizmodel-explore--call (form)
  "Evaluate the Clojure FORM, a string, in the JVM and return its value parsed."
  (let* ((code (format "(do (require 'futon3c.bizmodel.explore) (futon3c.bizmodel.explore/b64 %s))" form))
         (raw (drawbridge-eval code 20)))
    (json-parse-string (decode-coding-string (base64-decode-string raw) 'utf-8)
                       :object-type 'alist :array-type 'list :null-object nil :false-object nil)))

(defun bizmodel-explore--clj-strings (strings)
  (concat "[" (mapconcat #'prin1-to-string strings " ") "]"))

(defun bizmodel-explore--view (served levy)
  (bizmodel-explore--call
   (format "(futon3c.bizmodel.explore/view %s :levy %s)"
           (bizmodel-explore--clj-strings served) (if levy (number-to-string levy) "nil"))))

(defun bizmodel-explore--adds (adds)
  (mapconcat (lambda (a) (format "%s +%.1f" (nth 0 a) (nth 1 a))) adds ", "))

(defun bizmodel-explore--insert-view (view)
  "Insert VIEW, the alist returned by futon3c.bizmodel.explore/view."
  (let-alist view
    (insert (propertize "Federation of operating co-ops" 'face 'bold) "\n\n")
    (insert (format "Platform: %.1f units of capability kept, %.0f operating hours a month\n"
                    .platform.units .platform.hours))
    (insert (format "Levy on co-ops: %s\n\n" (if .levy (format "%.2f per unit of capability used" .levy) "none")))
    (insert (propertize "Serving" 'face 'bold) "\n")
    (dolist (s .served)
      (let-alist s
        (insert (propertize
                 (format "  %-13s leaving the incumbent costs %.1f months of fee; leaving the co-op %.1f\n"
                         .kind .exit-incumbent .exit-coop)
                 'bizmodel-kind .kind 'bizmodel-served t))))
    (insert "\n" (propertize "Checks on the composed model" 'face 'bold) "\n")
    (insert (if (> .checks.one-sided 0)
                (format "  %d agreements promise something and get nothing back, e.g.\n    %s\n"
                        .checks.one-sided .checks.one-sided-example)
              "  every agreement has something promised in return\n"))
    (insert (format "  %d conflicting terms; %d obligations with no or-else\n"
                    (length .checks.conflicts) (length .checks.unenforced)))
    (dolist (c .checks.conflicts)
      (insert (format "    %s\n      against: %s\n" (nth 0 c) (nth 1 c))))
    (insert "\n" (propertize "Could enter next, least extra to build first" 'face 'bold) "\n")
    (if (null .candidates)
        (insert "  (every kind is served)\n")
      (dolist (c .candidates)
        (let-alist c
          (insert (propertize
                   (format "  %-13s +%.1f of %.1f   %s\n" .kind .extra .whole
                           (bizmodel-explore--adds .adds))
                   'bizmodel-kind .kind)))))
    (insert "\nRET enter kind · t terms · m market runs · u undo · r restart · l levy · g refresh · q quit\n")))

(defun bizmodel-explore-refresh ()
  "Recompute and redraw the buffer."
  (interactive)
  (let ((view (bizmodel-explore--view bizmodel-explore--served bizmodel-explore--levy))
        (inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (bizmodel-explore--insert-view view)
    (goto-char (point-min))
    (forward-line (1- line))))

(defun bizmodel-explore--kind-at-point ()
  (or (get-text-property (line-beginning-position) 'bizmodel-kind)
      (user-error "No kind of business on this line")))

(defun bizmodel-explore-enter ()
  "Enter the kind at point; on a kind already served, show its terms."
  (interactive)
  (let ((kind (bizmodel-explore--kind-at-point)))
    (if (get-text-property (line-beginning-position) 'bizmodel-served)
        (bizmodel-explore-terms)
      (setq bizmodel-explore--served (append bizmodel-explore--served (list kind)))
      (bizmodel-explore-refresh))))

(defun bizmodel-explore-undo ()
  "Leave the kind entered last."
  (interactive)
  (setq bizmodel-explore--served (butlast bizmodel-explore--served))
  (bizmodel-explore-refresh))

(defun bizmodel-explore-restart (kind)
  "Start again, serving only KIND."
  (interactive
   (list (completing-read "First kind of business: "
                          (bizmodel-explore--call "(futon3c.bizmodel.federation/kinds)") nil t)))
  (setq bizmodel-explore--served (list kind))
  (bizmodel-explore-refresh))

(defun bizmodel-explore-levy (levy)
  "Set the LEVY co-ops pay the platform per unit of capability; empty clears it."
  (interactive (list (read-string "Levy per unit of capability (empty for none): ")))
  (setq bizmodel-explore--levy (unless (string-empty-p (string-trim levy)) (string-to-number levy)))
  (bizmodel-explore-refresh))

(defun bizmodel-explore--insert-terms (terms)
  "Insert TERMS, the alist returned by futon3c.bizmodel.explore/terms."
  (let-alist terms
    (insert (propertize (format "Terms for a %s" .kind) 'face 'bold) "\n")
    (dolist (side `(("With the incumbent" . ,.incumbent) ("With the co-op" . ,.coop)))
      (let-alist (cdr side)
        (insert "\n" (propertize (car side) 'face 'bold) "\n")
        (dolist (s .terms) (insert "  " s "\n"))
        (insert (format "  Leaving costs %.1f months of fee, because:\n" .months))
        (dolist (w .why) (insert "    - " w "\n"))))))

(defun bizmodel-explore-terms ()
  "Show the incumbent's terms and the co-op's for the kind at point."
  (interactive)
  (let* ((kind (bizmodel-explore--kind-at-point))
         (terms (bizmodel-explore--call (format "(futon3c.bizmodel.explore/terms %S)" kind))))
    (with-current-buffer (get-buffer-create "*bizmodel terms*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (bizmodel-explore--insert-terms terms)
        (goto-char (point-min)))
      (special-mode)
      (visual-line-mode 1)
      (display-buffer (current-buffer)))))

(defun bizmodel-explore--insert-market (market)
  "Insert MARKET, the alist returned by futon3c.bizmodel.explore/market."
  (let-alist market
    (insert (propertize (format "Market runs starting from the %s" .start) 'face 'bold) "\n\n")
    (insert (format "Read off the models: the incumbent charges %.1f a month, the co-op %.1f;\n" .derived.fee .derived.price))
    (insert (format "a customer takes %.1f hours a month to serve; the platform takes %.0f.\n" .derived.run-h .derived.own-platform-h))
    (insert (format "Leaving the incumbent costs up to %.1f months left on the term, plus %.1f months\n" .derived.term .derived.unrelieved))
    (insert (format "to rebuild what it may withhold. A business counts %.0f months of saving.\n\n" .horizon))
    (insert (format "%-48s %-8s %5s %9s %7s %8s %10s\n" "" "outcome" "kinds" "customers" "covers" "2nd kind" "fund low"))
    (dolist (r .rows)
      (let-alist r
        (insert (format "%-48s %-8s %5d %9d %7s %8s %10.0f\n" .scenario .outcome .kinds .customers
                        (if .covers-month (format "m%d" .covers-month) "never")
                        (if .second-kind-month (format "m%d" .second-kind-month) "-")
                        (or .fund-low 0)))))
    (insert "\ncovers: first month the co-ops cover the platform's cost. 2nd kind: month it is entered.\n")
    (insert "\n" (propertize "Who the fund belongs to, if ownership follows recorded work" 'face 'bold) "\n")
    (insert (format "(co-ops migrate history and catalogue; fund at the end %.0f)\n\n" .allocation.fund))
    (insert (format "%-28s %10s   %-18s   %-18s\n" "" "hours" "all work recorded" "platform work half recorded"))
    (dolist (r .allocation.rows)
      (let-alist r
        (insert (format "%-28s %10.0f   %5.1f%% %10.0f   %5.1f%% %10.0f\n" .agent .hours
                        (* 100 .share) .amount (* 100 .share-half) .amount-half))))))

(defun bizmodel-explore-market ()
  "Show market runs from the first kind served, under different undertakings."
  (interactive)
  (let* ((start (or (car bizmodel-explore--served) "fruit stall"))
         (market (bizmodel-explore--call (format "(futon3c.bizmodel.explore/market %S)" start))))
    (with-current-buffer (get-buffer-create "*bizmodel market*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (bizmodel-explore--insert-market market)
        (goto-char (point-min)))
      (special-mode)
      (setq truncate-lines t)
      (display-buffer (current-buffer)))))

(defvar bizmodel-explore-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'bizmodel-explore-enter)
    (define-key map (kbd "t") #'bizmodel-explore-terms)
    (define-key map (kbd "u") #'bizmodel-explore-undo)
    (define-key map (kbd "r") #'bizmodel-explore-restart)
    (define-key map (kbd "l") #'bizmodel-explore-levy)
    (define-key map (kbd "m") #'bizmodel-explore-market)
    (define-key map (kbd "g") #'bizmodel-explore-refresh)
    map)
  "Keymap for `bizmodel-explore-mode'.")

(define-derived-mode bizmodel-explore-mode special-mode "Bizmodel"
  "Walk a federation of operating co-ops, one kind of business at a time."
  (setq truncate-lines t))

;;;###autoload
(defun bizmodel-explore ()
  "Open the federation explorer, starting from the fruit stall."
  (interactive)
  (let ((buf (get-buffer-create "*bizmodel*")))
    (with-current-buffer buf
      (bizmodel-explore-mode)
      (unless bizmodel-explore--served
        (setq bizmodel-explore--served (list "fruit stall")))
      (bizmodel-explore-refresh))
    (pop-to-buffer buf)))

(provide 'bizmodel-explore)

;;; bizmodel-explore.el ends here
