;;; xide-list.el --- Agents panel (always visible)  -*- lexical-binding: t; -*-

;;; Commentary:
;; The agent roster, rendered as neon cards instead of table rows:
;; a left accent bar per card, animated status glyphs, right-aligned
;; timers and a token sparkline.  Groups: AWAITING INPUT / ACTIVE /
;; STANDBY.  Click or RET selects the agent; every other panel follows.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)

(declare-function xide-select-agent "xide")
(declare-function xide-new-agent "xide")
(declare-function xide-kill-agent "xide")
(declare-function xide-agent-place "xide")

(defvar xide-list-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'xide-list-select)
    (define-key m [mouse-1] #'xide-list-mouse-select)
    (define-key m (kbd "n") #'xide-new-agent)
    (define-key m (kbd "k") #'xide-list-kill)
    (define-key m (kbd "s") #'xide-list-stop)
    (define-key m (kbd "y") #'xide-list-approve)
    (define-key m (kbd "N") #'xide-list-deny)
    (define-key m (kbd "r") #'xide-list-rename)
    (define-key m (kbd "g") #'xide-list-refresh)
    (define-key m (kbd "j") #'xide-list-next)
    (define-key m (kbd "p") #'xide-list-prev)
    (define-key m (kbd "<down>") #'xide-list-next)
    (define-key m (kbd "<up>") #'xide-list-prev)
    m))

(define-derived-mode xide-list-mode special-mode "XIDE-Agents"
  "Roster of XIDE agents.
\\{xide-list-mode-map}"
  (xide-ui-setup-buffer)
  (setq-local mode-line-format nil)
  (setq-local header-line-format
              '(:eval (xide-ui-panel-header
                       'agents "AGENTS" 'cyan
                       (let ((n (seq-count (lambda (a) (eq (xide-agent-status a) 'waiting))
                                           xide--agents)))
                         (if (> n 0) (xide-p (format "◉ %d waiting" n) (xide-pulse 'magenta 'red 12))
                           (xide-p (format "%d online" (length xide--agents)) 'dim)))))))

(defvar xide-list--seen-waiting nil
  "Agents that were waiting at the previous render.")

(defun xide-list--waiting ()
  "Waiting agents, the one waiting longest first."
  (sort (seq-filter (lambda (a) (eq (xide-agent-status a) 'waiting)) xide--agents)
        (lambda (x y) (< (or (xide-agent-updated x) 0) (or (xide-agent-updated y) 0)))))

(defun xide-list--summary ()
  "One-line roster while folded: glyph + name per agent."
  (insert " ")
  (let ((waiting (xide-list--waiting)))
    (setq xide-list--seen-waiting waiting)
   (dolist (a (append waiting (seq-difference xide--agents waiting)))
    (let ((s (point)))
      (insert (xide-status-glyph (xide-agent-status a)) " "
              (if (memq a waiting)
                  (xide-chip (xide-agent-name a) 'bg (if (xide-blink-p) 'magenta 'red))
                (xide-p (xide-agent-name a) (if (eq a (xide-active-agent)) 'cyan 'dim)
                        :weight (if (eq a (xide-active-agent)) 'bold 'normal)))
              "  ")
      (add-text-properties s (point) `(xide-agent ,a mouse-face highlight))))))

(defun xide-list--card (a active)
  "Insert the card of agent A; ACTIVE is the selected agent."
  (let* ((st (xide-agent-status a))
         (sel (eq a active))
         (wait (eq st 'waiting))
         (on (and wait (xide-blink-p)))
         (bar (cond (wait (xide-p "┃" (if on 'magenta 'red) :weight 'bold))
                    (t (xide-p (if sel "┃" "│") (if sel 'cyan 'faint) :weight 'bold))))
         (start (point))
         (detail (or (xide-agent-detail a) (downcase (xide-status-label st))))
         (w (xide-ui-width)))
    ;; line 1: glyph, name, timer
    (insert " " bar " " (xide-status-glyph st) " "
            (xide-p (xide-truncate (xide-agent-name a) (- w 14))
                    (if sel 'cyan 'fg) :weight 'bold)
            (xide-align 7 t)
            (xide-p (format "%6s" (xide-format-duration (xide-agent-elapsed a)))
                    (if (eq st 'working) 'amber 'dim))
            "\n")
    ;; line 2: project ⎇ branch
    (let ((pl (xide-agent-place a)))
      (insert " " bar "   "
              (xide-p (xide-truncate (car pl) (- w 18)) 'blue)
              (if (string-empty-p (or (cdr pl) "")) ""
                (concat (xide-p " ⎇ " 'faint)
                        (xide-p (xide-truncate (cdr pl) (max 6 (- w 10 (length (car pl))))) 'lime)))
              "\n"))
    ;; line 3: model · mode
    (insert " " bar "   "
            (xide-p (xide-truncate (xide-model-label (xide-agent-model a)) (- w 16)) 'violet)
            (xide-p " ∙ " 'faint)
            (xide-p (symbol-name (xide-agent-mode a))
                    (xide-mode-color (xide-agent-mode a)))
            (if (xide-agent-effective-effort a)
                (concat (xide-p " ∙ " 'faint) (xide-p (format "⚡%s" (xide-agent-effective-effort a)) 'dim))
              "")
            "\n")
    ;; line 3: what it is doing
    (insert " " bar "   "
            (pcase st
              ('waiting (concat (xide-p "▲ " (xide-pulse 'magenta 'red 12) :weight 'bold)
                                (xide-p (xide-truncate detail (- w 16)) 'magenta)
                                (if (xide-agent-pending-call a)
                                    (concat "  " (xide-key "y" "") (xide-p "/" 'faint) (xide-key "N" ""))
                                  "")))
              ('working (xide-p (concat "» " (xide-truncate detail (- w 8))) 'amber))
              ('error (xide-p (concat "✗ " (xide-truncate detail (- w 8))) 'red))
              (_ (xide-p (concat "· " (xide-truncate detail (- w 8))) 'dim)))
            "\n")
    ;; line 4: sparkline of output tokens per response + totals
    (when (xide-agent-spark a)
      (insert " " bar "   " (xide-spark (xide-agent-spark a) 'violet 'cyan)
              (xide-p (format "  %s↑ %s↓" (xide-format-tokens (xide-agent-tokens-in a))
                              (xide-format-tokens (xide-agent-tokens-out a)))
                      'dim)
              (if (> (xide-agent-cost a) 0) (xide-p (format " $%.2f" (xide-agent-cost a)) 'lime) "")
              "\n"))
    (add-text-properties start (point) `(xide-agent ,a mouse-face highlight
                                                    help-echo "click to focus this agent"))
    (cond
     ;; Waiting cards blink: a magenta wash toggled every half second.
     (wait (add-face-text-property
            start (point)
            `(:background ,(if on (xide-mix 'bg 'magenta 0.28) (xide-mix 'bg 'magenta 0.08)) :extend t)
            t))
     (sel (add-face-text-property start (point) `(:background ,(xide-c 'bg-hi) :extend t) t)))
    (insert "\n")))

(defun xide-list--pinned (waiting active)
  "Insert the blinking NEEDS YOU strip with the WAITING agents at the very top."
  (let ((on (xide-blink-p)))
    (let ((s (point)))
      (insert " " (xide-p (if on "◉" "○") 'magenta :weight 'bold) " "
              (xide-chip (format "NEEDS YOU %d" (length waiting))
                         'bg (if on 'magenta 'red))
              (xide-align 7 t) (xide-key "y" "") (xide-p "/" 'faint) (xide-key "N" "") "\n")
      ;; Append, so the chip keeps its own colors.
      (add-face-text-property s (point)
                              `(:background ,(xide-mix 'bg 'magenta (if on 0.18 0.06)) :extend t)
                              t))
    (insert "\n")
    (dolist (a waiting) (xide-list--card a active))))

(defun xide-list--render ()
  "Render the roster.  The logo stays on top; waiting agents come right below it."
  (xide-ui-insert-logo)
  (let* ((count (lambda (s) (seq-count (lambda (a) (eq (xide-agent-status a) s)) xide--agents)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting))
         (nd (- (length xide--agents) nw nq)))
    (insert " " (xide-chip (format "⚙ %d" nw) 'bg (if (> nw 0) 'amber 'faint))
            " " (xide-chip (format "◉ %d" nq) 'bg (if (> nq 0) (xide-pulse 'magenta 'red 12) 'faint))
            " " (xide-chip (format "✓ %d" nd) 'bg (if (> nd 0) 'lime 'faint))
            (xide-align 9 t) (xide-p (format-time-string "%H:%M:%S") 'dim) "\n"))
  (let ((waiting (xide-list--waiting)))
    ;; A newly waiting agent pulls the roster back to the top.
    (when (seq-some (lambda (a) (not (memq a xide-list--seen-waiting))) waiting)
      (setq xide-render-scroll-top t))
    (setq xide-list--seen-waiting waiting)
    (when waiting
      (insert "\n")
      (xide-list--pinned waiting (xide-active-agent))))
  (if (null xide--agents)
      (insert "\n" (xide-p "   no agents online\n" 'dim)
              "   " (xide-key "n" "spawn an agent") "\n")
    (let ((active (xide-active-agent)))
      (dolist (g (seq-remove (lambda (g) (eq (car g) 'waiting)) xide-status-groups))
        (let ((members (seq-filter (lambda (a) (eq (xide-status-group (xide-agent-status a)) (car g)))
                                   xide--agents)))
          (when members
            (xide-section (nth 1 g) (nth 2 g) (format "%d" (length members)))
            (dolist (a members) (xide-list--card a active)))))))
  (insert "\n " (xide-key "n" "new") "  " (xide-key "⏎" "focus") "  " (xide-key "s" "stop")
          "  " (xide-key "k" "kill") "\n"))

(defun xide-list--agent-at-point ()
  "Agent on the current line."
  (or (get-text-property (point) 'xide-agent)
      (get-text-property (line-beginning-position) 'xide-agent)))

(defun xide-list-select ()
  "Focus the agent at point."
  (interactive)
  (if-let* ((a (xide-list--agent-at-point)))
      (xide-select-agent a)
    (message "No agent on this line")))

(defun xide-list-mouse-select (event)
  "Focus the agent clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when (xide-list--agent-at-point) (xide-list-select)))

(defun xide-list--target ()
  (or (xide-list--agent-at-point) (xide-active-agent) (user-error "No agent selected")))

(defun xide-list-kill ()
  "Destroy the agent at point."
  (interactive)
  (xide-kill-agent (xide-list--target)))

(defun xide-list-stop ()
  "Stop the agent at point."
  (interactive)
  (xide-agent-stop (xide-list--target)))

(defun xide-list-approve ()
  "Approve the pending action of the agent at point."
  (interactive)
  (xide-agent-approve (xide-list--target)))

(defun xide-list-deny ()
  "Deny the pending action of the agent at point."
  (interactive)
  (xide-agent-deny (xide-list--target) (read-string "Reason (optional): ")))

(defun xide-list-rename ()
  "Rename the agent at point."
  (interactive)
  (let ((a (xide-list--target)))
    (setf (xide-agent-name a) (read-string "New name: " (xide-agent-name a)))
    (xide-agent-save-later a)
    (xide-invalidate 'agents)))

(defun xide-list-refresh ()
  "Re-render the roster."
  (interactive)
  (xide-render-panel 'agents))

(defun xide-list--move (dir)
  (let ((cur (xide-list--agent-at-point)) (start (point)) found)
    (while (and (not found) (= 0 (forward-line dir)) (not (eobp)))
      (let ((a (xide-list--agent-at-point)))
        (when (and a (not (eq a cur))) (setq found a))))
    (if (not found)
        (goto-char start)
      (while (and (not (bobp))
                  (eq (get-text-property (line-beginning-position 0) 'xide-agent) found))
        (forward-line -1)))))

(defun xide-list-next () "Next agent." (interactive) (xide-list--move 1))
(defun xide-list-prev () "Previous agent." (interactive) (xide-list--move -1))

(provide 'xide-list)
;;; xide-list.el ends here
