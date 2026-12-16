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
(declare-function xide-pipeline-strip "xide-pipeline")
(declare-function xide-spawn-subagent "xide-pipeline")
(declare-function xide-run-pipeline "xide-pipeline")
(declare-function xide-pipeline-cancel "xide-pipeline")
(declare-function xide-forward-report "xide-pipeline")
(declare-function xide-pipeline-format "xide-pipeline")
(declare-function xide-set-auto-pipeline "xide-pipeline")

(defvar xide-list-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'xide-list-select)
    (define-key m [mouse-1] #'xide-list-mouse-select)
    (define-key m (kbd "n") #'xide-new-agent)
    (define-key m (kbd "x") #'xide-list-kill)
    (define-key m (kbd "K") #'xide-list-kill)
    (define-key m (kbd "s") #'xide-list-stop)
    (define-key m (kbd "y") #'xide-list-approve)
    (define-key m (kbd "N") #'xide-list-deny)
    (define-key m (kbd "r") #'xide-list-rename)
    (define-key m (kbd "g") #'xide-list-refresh)
    (define-key m (kbd "j") #'xide-list-next)
    (define-key m (kbd "k") #'xide-list-prev)
    (define-key m (kbd "a") #'xide-spawn-subagent)
    (define-key m (kbd "p") #'xide-run-pipeline)
    (define-key m (kbd "c") #'xide-pipeline-cancel)
    (define-key m (kbd "A") #'xide-set-auto-pipeline)
    (define-key m (kbd "F") #'xide-forward-report)
    (define-key m (kbd "<down>") #'xide-list-next)
    (define-key m (kbd "<up>") #'xide-list-prev)
    m))

(define-derived-mode xide-list-mode special-mode "XIDE-Agents"
  "Roster of XIDE agents.
\\{xide-list-mode-map}"
  (xide-ui-setup-buffer)
  ;; the highlighted card is the cursor
  (setq-local cursor-type nil)
  (add-hook 'post-command-hook #'xide-list--track-cursor nil t)
  (add-hook 'xide-after-render-hook #'xide-list--restore-cursor nil t)
  (add-hook 'window-selection-change-functions #'xide-list--selection-changed nil t)
  (setq-local mode-line-format (xide-ui-mode-line))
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
      (add-text-properties s (point) `(xide-agent ,a mouse-face ,(xide-hover)))))))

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
    (add-text-properties start (point) `(xide-agent ,a mouse-face ,(xide-hover)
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

;;;; Cockpit fleet: rounded cards

(defun xide-list--badge (st)
  "Outlined status badge for status ST."
  (pcase st
    ('working (xide-badge (concat (xide-spinner-char) " RUNNING") 'cyan))
    ('waiting (xide-badge "⚠ WAITING" (if (xide-blink-p) 'red 'rose)))
    ('error (xide-badge "✗ ERROR" 'red))
    ('stopped (xide-badge "■ STOPPED" 'dim))
    ('idle (xide-badge "○ IDLE" 'dim))
    (_ (xide-badge "✔ DONE" 'lime))))

(defun xide-list--provider-tag (a)
  "Short provider tag of A, like CLAUDE."
  (let ((p (xide-agent-provider a)))
    (if (memq p '(claude-code anthropic)) "CLAUDE"
      (upcase (car (split-string (xide-provider-name p) "[ /(]" t))))))

(defun xide-list--pipeline-line (a)
  "Card row with the stages of A's pipeline, or nil.
Roles of one stage run in parallel and are joined by +."
  (when (plist-get (xide-agent-pipeline a) :stages)
    (let ((status (plist-get (xide-agent-pipeline a) :status)))
      (concat (xide-p "PIPE: " 'dim)
              (mapconcat
               (lambda (stage)
                 (mapconcat
                  (lambda (s)
                    (pcase (cadr s)
                      ('pass (xide-p (concat (car s) " ✔") 'lime))
                      ('fail (xide-p (concat (car s) " ✗") 'red))
                      ('running (xide-p (concat (car s) " " (xide-spinner-char)) 'cyan :weight 'bold))
                      ('parent (xide-p (concat "⟲ " (car s)) 'amber))
                      (_ (xide-p (concat (car s) " ○") 'faint))))
                  stage (xide-p " + " 'violet)))
               (xide-pipeline-strip a) (xide-p " → " 'faint))
              (pcase status
                ('done (xide-p "  ✔ DONE" 'lime :weight 'bold))
                ('failed (xide-p "  ✗ STOPPED" 'red :weight 'bold))
                ('cancelled (xide-p "  ■ CANCELLED" 'dim))
                (_ ""))))))

(defun xide-list--cockpit-card (a active &optional child kids)
  "Insert agent A as a rounded fleet card; ACTIVE is the selected agent.
CHILD draws it as a subagent hanging off its parent's tree like the
`tree' command: `mid' for ├──, `last' for └──.  KIDS non-nil means A
has subagents below it, so its card opens into the tree."
  (let* ((st (xide-agent-status a))
         (sel (eq a active))
         (wait (eq st 'waiting))
         (col (cond (wait (xide-pulse 'red 'magenta 12)) (sel (xide-mix 'blue 'base 0.25))
                    (child (xide-mix 'edge 'violet 0.3)) (t 'edge)))
         (trunk (xide-mix 'edge 'violet 0.6))
         ;; tree glyphs: the trunk runs down the parent's left border
         (pass (xide-p " │  " trunk))
         (lead (pcase child ('mid pass) ('last "    ") (_ " ")))
         (tlead (pcase child
                  ('mid (xide-p " ├──" trunk))
                  ('last (xide-p " └──" trunk))
                  (_ " ")))
         (w (xide-ui-width))
         (inner (- w 5 (1- (string-width lead))))
         (start (point))
         (badge (xide-list--badge st))
         ;; line 1: ▶ name [CLAUDE]           [⚡ RUNNING]
         (spec (xide-agent-role-spec a))
         (role (if spec (concat (plist-get spec :label) " ") ""))
         (room (- inner (string-width badge) (string-width role) 3))
         (shown (if spec (car (last (split-string (xide-agent-name a) "/"))) (xide-agent-name a)))
         (shown (if (and spec (equal (upcase shown) (plist-get spec :label))) "" shown))
         (tag (let ((tg (concat " [" (xide-list--provider-tag a) "]")))
                ;; the provider tag goes first when the column is narrow
                (if (and (not spec) (<= (+ (string-width shown) (string-width tg)) room)) tg "")))
         (name (xide-truncate shown (max 4 room)))
         ;; cards are filled a step above the panel; the selected one floats higher
         (xide-ui-box-fill (if sel 'float (xide-mix 'base 'bg 0.6))))
    (insert (xide-box-edge w col t (if child pass " ")))
    (insert (xide-box-line
             w col
             (concat (xide-p (if sel "▶ " "  ") 'blue :weight 'bold)
                     (if spec (xide-p role (plist-get spec :color) :weight 'bold) "")
                     (xide-p name 'fg :weight 'bold)
                     (xide-p tag 'violet))
             badge tlead (if child "┤" nil)))
    ;; line 2: TASK: ▮▮▯ 24% | CTX: ▮▮ 46% | 14m22s
    (let* ((tp (xide-agent-task-progress a))
           (tf (and tp (/ (float (car tp)) (max 1 (cdr tp)))))
           (cf (xide-agent-context-fraction a))
           (sep (xide-p " │ " 'faint)))
      (insert (xide-box-line
               w col
               (concat (xide-p "TASK: " 'dim)
                       (if tp
                           (concat (xide-bar tf 5 'cyan)
                                   (xide-p (format " %d/%d" (car tp) (cdr tp)) 'fg))
                         (xide-p "—" 'faint))
                       sep (xide-p "CTX: " 'dim)
                       (if cf
                           (concat (xide-bar cf 5 (cond ((> cf 0.85) 'red) ((> cf 0.6) 'amber) (t 'lime)))
                                   (xide-p (format " %d%%" (round (* 100 cf))) 'fg))
                         (xide-p "—" 'faint))
                       sep
                       (xide-p (xide-format-duration (xide-agent-elapsed a))
                               (if (eq st 'working) 'amber 'dim)))
               nil lead)))
    ;; line 3: branch: wt/x | file (+148 -29) - a subagent shows its verdict
    (if child
        (let ((v (and (memq st '(done idle stopped)) (xide-agent-verdict a))))
          (insert (xide-box-line
                   w col
                   (concat (xide-p "verdict: " 'dim)
                           (pcase v
                             ('pass (xide-p "✔ PASS" 'lime :weight 'bold))
                             ('fail (xide-p "✗ FAIL" 'red :weight 'bold))
                             (_ (xide-p (if (eq st 'working) "pending" "—") 'faint)))
                           (xide-p (concat "  · " (xide-model-label (xide-agent-model a))) 'violet)
                           (if (eq v 'fail) (concat "  " (xide-hint "F" "send to parent")) ""))
                   nil lead)))
    (let* ((pl (xide-agent-place a))
           (br (if (string-empty-p (or (cdr pl) "")) (car pl) (cdr pl)))
           (d (xide-agent-delta a))
           (focus (xide-agent-focus a))
           (stats (if (> (+ (car d) (cdr d)) 0)
                      (concat (xide-p " (" 'faint) (xide-p (format "+%d" (car d)) 'lime)
                              " " (xide-p (format "-%d" (cdr d)) 'red) (xide-p ")" 'faint))
                    ""))
           (brw (min (string-width br) (max 6 (/ inner 2)))))
      (insert (xide-box-line
               w col
               (concat (xide-p "branch: " 'dim)
                       (xide-p (xide-truncate br brw) 'lime)
                       (if focus
                           (concat (xide-p " │ " 'faint)
                                   (xide-p (xide-truncate (file-name-nondirectory focus)
                                                          (max 4 (- inner brw 20)))
                                           'fg)
                                   stats)
                         stats))
               nil lead))))
    (when-let* ((pipe (and (not child) (xide-list--pipeline-line a))))
      (insert (xide-box-line w col pipe nil lead)))
    (when-let* ((auto (and (not child) (xide-agent-auto-pipeline a))))
      (insert (xide-box-line w col
                             (concat (xide-p "AUTO: " 'dim)
                                     (xide-p (concat "⛓ " (xide-pipeline-format auto)) 'violet)
                                     (xide-p " after each change" 'faint))
                             nil lead)))
    ;; line 4: what needs attention or is going on
    (let ((detail (or (xide-agent-detail a) "")))
      (pcase st
        ('waiting
         (insert (xide-box-line
                  w col
                  (concat (xide-p "⚠ " 'red :weight 'bold)
                          (xide-p (xide-truncate detail (- inner 22)) 'rose))
                  (if (xide-agent-pending-call a) (xide-hints "y" "allow" "N" "deny") "")
                  lead)))
        ('working
         (insert (xide-box-line
                  w col
                  (xide-p (concat "» " (xide-truncate (or (xide-agent-current-task a) detail)
                                                      (- inner 2)))
                          'amber)
                  nil lead)))
        ('error
         (insert (xide-box-line w col (xide-p (concat "✗ " (xide-truncate detail (- inner 2))) 'red)
                                nil lead)))))
    (insert (xide-box-edge w col nil lead (and kids "├")))
    (add-text-properties start (point) `(xide-agent ,a mouse-face ,(xide-hover)
                                                    help-echo "RET / click: focus this agent"))
    (when (and wait (xide-blink-p))
      (add-face-text-property start (point)
                              `(:background ,(xide-mix 'bg 'red 0.10) :extend t) t))))

(defun xide-list--cockpit-render ()
  "Render the fleet as cockpit cards: waiting agents first, then by number."
  (let* ((count (lambda (s) (seq-count (lambda (a) (eq (xide-agent-status a) s)) xide--agents)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting))
         (nd (- (length xide--agents) nw nq))
         (waiting (xide-list--waiting))
         (active (xide-active-agent)))
    (insert " " (truncate-string-to-width
                 (concat
                  (xide-p (format "UNITS %d" (length xide--agents)) 'fg :weight 'bold)
                  (xide-p "  ·  " 'faint) (xide-p (format "%d running" nw) (if (> nw 0) 'cyan 'dim))
                  (xide-p "  ·  " 'faint)
                  (xide-p (format "%d waiting" nq) (if (> nq 0) (xide-pulse 'red 'magenta 12) 'dim)
                          :weight (if (> nq 0) 'bold 'normal))
                  (xide-p "  ·  " 'faint) (xide-p (format "%d idle" nd) 'dim))
                 (1- (xide-ui-width)) nil nil "…")
            "\n")
    (when (seq-some (lambda (a) (not (memq a xide-list--seen-waiting))) waiting)
      (setq xide-render-scroll-top t))
    (setq xide-list--seen-waiting waiting)
    (if (null xide--agents)
        (insert "\n" (xide-p "   no agents in the fleet\n\n" 'dim)
                "   " (xide-hint "n" "spawn an agent") "\n")
      ;; each parent with its subagents below it; trees that wait for you first
      (let* ((by-age (lambda (x y) (< (or (xide-agent-created x) 0) (or (xide-agent-created y) 0))))
             (roots (sort (seq-remove #'xide-agent-parent-agent xide--agents) by-age))
             (tree-waits (lambda (r) (or (memq r waiting)
                                         (seq-some (lambda (c) (memq c waiting))
                                                   (xide-agent-children r))))))
        (dolist (r (append (seq-filter tree-waits roots) (seq-remove tree-waits roots)))
          (let ((kids (xide-agent-children r)))
            (xide-list--cockpit-card r active nil kids)
            (while kids
              (xide-list--cockpit-card (car kids) active (if (cdr kids) 'mid 'last))
              (setq kids (cdr kids)))))))
    (insert "\n " (xide-hints-fill (1- (xide-ui-width)) " "
                                   "j/k" "Navigate" "⏎" "Focus PTY" "n" "New"
                                   "a" "Subagent" "p" "Pipeline" "A" "Auto" "F" "Report ⇡"
                                   "G" "Worktree" "s" "Stop" "x" "Kill" "q" "Quit")
            "\n")))

(defun xide-list--render ()
  "Render the roster.  The logo stays on top; waiting agents come right below it."
  (if (xide-cockpit-p) (xide-list--cockpit-render) (xide-list--classic-render)))

(defun xide-list--classic-render ()
  "Render the classic roster: logo, status chips, grouped cards."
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
          "  " (xide-key "x" "kill") "\n"))

;;;; Cursor: the whole card under point is highlighted

(defvar-local xide-list--cursor nil "Agent whose card holds the cursor.")
(defvar-local xide-list--cursor-ov nil "Overlay highlighting that card.")

(defun xide-list--card-bounds (agent)
  "(START . END) of AGENT's card in the current buffer, or nil."
  (let ((pos (text-property-any (point-min) (point-max) 'xide-agent agent)))
    (when pos
      (cons pos (or (next-single-property-change pos 'xide-agent) (point-max))))))

(defun xide-list--highlight ()
  "Highlight the card of `xide-list--cursor' while the roster has focus."
  (let ((b (and xide-list--cursor
                (eq (window-buffer (selected-window)) (current-buffer))
                (xide-list--card-bounds xide-list--cursor))))
    (if (not b)
        (when xide-list--cursor-ov (delete-overlay xide-list--cursor-ov))
      (unless (overlayp xide-list--cursor-ov)
        (setq xide-list--cursor-ov (make-overlay 1 1))
        (overlay-put xide-list--cursor-ov 'priority -50))
      (overlay-put xide-list--cursor-ov 'face
                   `(:background ,(xide-mix 'bg 'cyan 0.13) :extend t))
      (move-overlay xide-list--cursor-ov (car b) (cdr b) (current-buffer)))))

(defun xide-list--track-cursor ()
  "After a command: the card under point becomes the cursor."
  (setq xide-list--cursor (xide-list--agent-at-point))
  (xide-list--highlight))

(defun xide-list--restore-cursor ()
  "After a render: keep the cursor on its agent, even if cards moved."
  (when (and xide-list--cursor (not (eq (xide-list--agent-at-point) xide-list--cursor)))
    (when-let* ((b (xide-list--card-bounds xide-list--cursor)))
      (goto-char (car b))
      (dolist (w (get-buffer-window-list (current-buffer) nil t))
        (set-window-point w (car b)))))
  (xide-list--highlight))

(defun xide-list--selection-changed (_win)
  "Show the highlight only while the roster's window is selected."
  (xide-list--highlight))

(defun xide-list--agent-at-point ()
  "Agent on the current line."
  (or (get-text-property (point) 'xide-agent)
      (get-text-property (line-beginning-position) 'xide-agent)))

(declare-function xide-focus-chat "xide")

(defun xide-list-select ()
  "Focus the agent at point.  In the cockpit, jump into its console."
  (interactive)
  (if-let* ((a (xide-list--agent-at-point)))
      (progn (xide-select-agent a)
             (when (and (xide-cockpit-p) (called-interactively-p 'any))
               (xide-focus-chat)))
    (message "No agent on this line")))

(defun xide-list-mouse-select (event)
  "Focus the agent clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when-let* ((a (xide-list--agent-at-point))) (xide-select-agent a)))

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

(defun xide-list-next ()
  "Next agent." (interactive) (xide-list--move 1) (xide-list--track-cursor))
(defun xide-list-prev ()
  "Previous agent." (interactive) (xide-list--move -1) (xide-list--track-cursor))

(provide 'xide-list)
;;; xide-list.el ends here
