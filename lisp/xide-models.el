;;; xide-models.el --- Models & usage panel  -*- lexical-binding: t; -*-

;;; Commentary:
;; Linked providers with 14-day token sparklines, today/month usage,
;; spend, remote credit and budget meters; the model tree of the active
;; provider; offline providers as clickable chips.  RET on a provider
;; links it, RET on a model switches the focused agent to it.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-provider)
(require 'xide-agent)

(defcustom xide-models-show-all-models nil
  "When non-nil list models of every linked provider, not just the active one."
  :group 'xide
  :type 'boolean)

(defvar xide-models-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'xide-models-act)
    (define-key m [mouse-1] #'xide-models-mouse-act)
    (define-key m (kbd "l") #'xide-login)
    ;; not r or a: those are C-c a keys (send region, open XIDE)
    (define-key m (kbd "f") #'xide-fetch-models)
    (define-key m (kbd "*") #'xide-models-toggle-all)
    (define-key m (kbd "g") #'xide-models-refresh)
    m))

(define-derived-mode xide-models-mode special-mode "XIDE-Models"
  "Providers, models and usage.
\\{xide-models-mode-map}"
  (xide-ui-setup-buffer)
  (setq-local mode-line-format (xide-ui-mode-line))
  (setq-local header-line-format
              '(:eval (xide-ui-panel-header
                       'models "LINK" 'violet
                       (xide-p (format "%d online"
                                       (seq-count (lambda (c) (xide-provider-ready-p (car c)))
                                                  xide-providers))
                               'dim)))))

(defun xide-models--daily (id days)
  "Token totals of provider ID for the last DAYS days (oldest first)."
  (let (out)
    (dotimes (i days)
      (let ((date (format-time-string "%Y-%m-%d" (time-subtract nil (* i 86400)))))
        (push (let ((v (xide-usage-sum (lambda (k) (and (eq (nth 0 k) id) (equal (nth 2 k) date))))))
                (+ (aref v 0) (aref v 1) (aref v 2)))
              out)))
    out))

(defvar xide-cc-account)
(defvar xide-cc-quota)

(defun xide-models--until (epoch)
  "Compact time left until EPOCH seconds."
  (if (not (numberp epoch)) ""
    (let ((s (max 0 (- epoch (float-time)))))
      (cond ((< s 3600) (format "%dm" (/ s 60)))
            ((< s 86400) (format "%dh%02dm" (/ s 3600) (/ (mod (truncate s) 3600) 60)))
            (t (format "%dd%dh" (/ s 86400) (/ (mod (truncate s) 86400) 3600)))))))

(defun xide-models--quota-line (label used reset)
  (insert "   " (xide-p (format "%-5s" label) 'dim)
          (xide-meter used 12)
          (xide-p (format " %3.0f%%" (* 100 used)) (cond ((> used 0.9) 'red) ((> used 0.7) 'amber) (t 'fg)))
          (xide-p (format "  ↻ %s" (xide-models--until reset)) 'dim) "\n"))

(defun xide-models--plan (id)
  "Subscription details for Claude Code provider ID."
  (let ((plan (alist-get 'subscriptionType xide-cc-account))
        (q xide-cc-quota))
    (insert "   " (xide-chip (upcase (or plan "claude.ai")) 'bg 'violet)
            (xide-p "  subscription · no API key" 'dim) "\n")
    (if (plist-get q :time)
        (progn
          (when (plist-get q :five-hour)
            (xide-models--quota-line "5h" (plist-get q :five-hour) (plist-get q :five-hour-reset)))
          (when (plist-get q :seven-day)
            (xide-models--quota-line "week" (plist-get q :seven-day) (plist-get q :seven-day-reset)))
          (unless (member (plist-get q :status) '(nil "allowed"))
            (insert "   " (xide-p (format "✗ limit reached (%s)" (plist-get q :status)) 'red) "\n")))
      (insert "   " (xide-p "quota shows after the first turn" 'faint) "\n"))
    (ignore id)))

(defun xide-models--provider (id active today month)
  "Insert the block of linked provider ID."
  (let* ((state (xide-provider-state id))
         (d (xide-usage-sum (lambda (k) (and (eq (nth 0 k) id) (equal (nth 2 k) today)))))
         (m (xide-usage-sum (lambda (k) (and (eq (nth 0 k) id) (string-prefix-p month (nth 2 k))))))
         (budget (alist-get id xide-provider-budgets))
         (is-active (and active (eq (xide-agent-provider active) id)))
         (start (point)))
    (insert " " (xide-p (if is-active "◆" "◇") (if is-active 'cyan 'violet) :weight 'bold) " "
            (xide-p (xide-provider-name id) (if is-active 'cyan 'fg) :weight 'bold)
            (xide-align 16 t) (xide-spark (xide-models--daily id 14) 'violet 'cyan) "\n")
    (insert "   " (xide-p "today " 'dim)
            (xide-p (xide-format-tokens (+ (aref d 0) (aref d 1) (aref d 2))) 'fg)
            (xide-p "  month " 'dim)
            (xide-p (xide-format-tokens (+ (aref m 0) (aref m 1) (aref m 2))) 'fg)
            (if (> (aref m 3) 0) (xide-p (format "  $%.2f" (aref m 3)) 'lime) "")
            "\n")
    (when (eq (xide-provider-get id :protocol) 'claude-code)
      (xide-models--plan id))
    (when (plist-get state :balance)
      (insert "   " (xide-p "credit " 'dim)
              (xide-p (format "%s%.2f" (or (plist-get state :currency) "") (plist-get state :balance))
                      'amber :weight 'bold)
              "\n"))
    (let ((used (plist-get state :used)) (limit (plist-get state :limit)))
      (cond
       (budget
        (insert "   " (xide-meter (/ (aref m 3) budget) 14)
                (xide-p (format " %3.0f%% of $%s/mo" (* 100 (/ (aref m 3) budget)) budget) 'dim) "\n"))
       ((and used (numberp limit) (> limit 0))
        (insert "   " (xide-meter (/ used limit) 14)
                (xide-p (format " $%.2f / $%.2f" used limit) 'dim) "\n"))
       (used (insert "   " (xide-p (format "used $%.2f" used) 'dim) "\n"))))
    (when-let* ((e (or (plist-get state :error) (plist-get state :balance-error))))
      (insert "   " (xide-p (concat "✗ " (xide-truncate e (- (xide-ui-width) 6))) 'red) "\n"))
    (put-text-property start (point) 'xide-provider id)
    (when (or xide-models-show-all-models is-active)
      (let* ((models (xide-provider-pinned-models id)) (n (length models)) (i 0))
        (dolist (model models)
          (setq i (1+ i))
          (let* ((s (point))
                 (fam (and (xide-provider-get id :families) (xide-model-family model)))
                 (members (if fam (cons (car fam) (mapcar #'car (cddr fam))) (list model)))
                 (cur (and is-active (member (xide-agent-model active) members)))
                 ;; a pinned version is shown next to its family
                 (shown (if (and cur (not (equal (xide-agent-model active) model)))
                            (format "%s · %s" model (xide-model-label (xide-agent-model active)))
                          model))
                 (mu (xide-usage-sum (lambda (k) (and (eq (nth 0 k) id) (member (nth 1 k) members)
                                                      (string-prefix-p month (nth 2 k)))))))
            (insert "   " (xide-p (if (= i n) "└─" "├─") 'faint)
                    (if cur (xide-p "▶ " 'lime :weight 'bold) "  ")
                    (xide-p (xide-truncate shown (- (xide-ui-width) 18)) (if cur 'lime 'dim)
                            :weight (if cur 'bold 'normal))
                    (if (> (aref mu 4) 0)
                        (concat (xide-align 8 t)
                                (xide-p (format "%7s" (xide-format-tokens
                                                       (+ (aref mu 0) (aref mu 1) (aref mu 2))))
                                        'dim))
                      "")
                    "\n")
            (add-text-properties s (point) `(xide-provider ,id xide-model ,model
                                                           mouse-face ,(xide-hover)))))))
    (insert "\n")))

(defun xide-models--summary ()
  "One-line summary while folded."
  (let* ((a (xide-active-agent))
         (tot (xide-usage-sum (lambda (k) (equal (nth 2 k) (format-time-string "%Y-%m-%d"))))))
    (insert " " (if a (xide-p (concat "▶ " (xide-agent-model a)) 'lime :weight 'bold)
                  (xide-p "no model" 'dim))
            (xide-p (format "  Σ %s tok" (xide-format-tokens (+ (aref tot 0) (aref tot 1) (aref tot 2))))
                    'cyan)
            (if (> (aref tot 3) 0) (xide-p (format "  $%.2f" (aref tot 3)) 'lime) ""))))

(defvar xide-models--asked nil "Non-nil once the providers were asked for your credit.")

(defun xide-models--render ()
  "Render the models panel."
  ;; your credit shows only here: asked for (and your keys looked up) once
  ;; you look at it, not each time XIDE opens
  (unless xide-models--asked
    (setq xide-models--asked t)
    (run-with-idle-timer 1 nil #'xide-refresh-all-balances))
  (let* ((today (format-time-string "%Y-%m-%d"))
         (month (format-time-string "%Y-%m"))
         (active (xide-active-agent))
         (ready (seq-filter (lambda (c) (xide-provider-ready-p (car c))) xide-providers))
         (offline (seq-remove (lambda (c) (xide-provider-ready-p (car c))) xide-providers)))
    (when ready
      (xide-section "LINKED" 'cyan)
      (dolist (cell ready) (xide-models--provider (car cell) active today month)))
    (when offline
      (xide-section "OFFLINE" 'dim "⏎ to link")
      (let ((col 1) (w (xide-ui-width)))
        (insert " ")
        (dolist (cell offline)
          (let* ((label (concat "○ " (xide-provider-name (car cell))))
                 (len (+ 3 (string-width label))))
            (when (> (+ col len) w) (insert "\n ") (setq col 1))
            (let ((s (point)))
              (insert (xide-chip label 'dim 'bg-alt :weight 'normal))
              (add-text-properties s (point) `(xide-provider ,(car cell) mouse-face ,(xide-hover))))
            (insert " ")
            (setq col (+ col len))))
        (insert "\n")))
    (let ((tot (xide-usage-sum (lambda (k) (equal (nth 2 k) today)))))
      (insert "\n " (xide-p "Σ today " 'dim)
              (xide-p (xide-format-tokens (+ (aref tot 0) (aref tot 1) (aref tot 2))) 'cyan :weight 'bold)
              (xide-p " tok" 'dim)
              (if (> (aref tot 3) 0) (xide-p (format "  $%.2f" (aref tot 3)) 'lime) "")
              "\n\n " (xide-key "l" "link") " " (xide-key "g" "credit") " "
              (xide-key "f" "fetch") " " (xide-key "*" "all") "\n"))))

(defun xide-models-act ()
  "Link the provider at point, or switch the focused agent to its model."
  (interactive)
  (let ((prov (get-text-property (point) 'xide-provider))
        (model (get-text-property (point) 'xide-model)))
    (cond
     ((null prov) nil)
     ((not (xide-provider-ready-p prov)) (xide-login prov))
     (model
      (let ((a (or (xide-active-agent) (user-error "No focused agent"))))
        (xide-agent-set-model a prov model)
        (xide-invalidate 'models 'agents)))
     (t (xide-refresh-balance prov) (xide-fetch-models prov)))))

(defun xide-models-mouse-act (event)
  "Act on the line clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (xide-models-act))

(defun xide-models-refresh ()
  "Refresh credit and re-render."
  (interactive)
  (xide-refresh-all-balances)
  (xide-render-panel 'models))

(defun xide-models-toggle-all ()
  "Toggle listing models of all providers."
  (interactive)
  (setq xide-models-show-all-models (not xide-models-show-all-models))
  (xide-render-panel 'models))

(provide 'xide-models)
;;; xide-models.el ends here
