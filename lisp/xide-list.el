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
(require 'xide-mission)

(declare-function xide-chat-call-text "xide-chat")
(declare-function xide-chat--wrap-cell "xide-chat")
(declare-function xide-select-agent "xide")
(declare-function xide-new-agent "xide")
(declare-function xide-open-project "xide")
(declare-function xide-close-project "xide")
(declare-function xide-kill-agent "xide")
(declare-function xide-stop "xide")
(declare-function xide-resume "xide")
(declare-function xide-rename-agent "xide")
(declare-function xide-remote "xide-remote")
(declare-function xide-map-export-mermaid "xide-map")
(declare-function xide-agent-place "xide")
(declare-function xide-pipeline-strip "xide-pipeline")
(declare-function xide-spawn-subagent "xide-pipeline")
(declare-function xide-run-pipeline "xide-pipeline")
(declare-function xide-forward-report "xide-pipeline")
(declare-function xide-pipeline-format "xide-pipeline")
(declare-function xide-pipeline-auto "xide-pipeline")
(declare-function xide-pipeline-only-check-p "xide-pipeline")
(declare-function xide-pipeline-check-state "xide-pipeline")
(declare-function xide-check-command "xide-pipeline")
(declare-function xide-check "xide-check")
(declare-function xide-set-auto-pipeline "xide-pipeline")
(declare-function xide-lead "xide-lead")
(declare-function xide-undo "xide-undo")
(declare-function xide-review "xide-review")
(declare-function xide-merge "xide-review")

(defvar xide-list-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'xide-list-select)
    (define-key m (kbd "TAB") #'xide-list-toggle-card)
    (define-key m (kbd "?") #'xide-toggle-key-hints)
    (define-key m [mouse-1] #'xide-list-mouse-select)
    ;; A key here does what C-c a and the same key do (xide.el), on the
    ;; agent or mission at point.  Not C, G, P or U: every panel shows
    ;; the chat, git, map and models panels with those.
    (define-key m (kbd "n") #'xide-new-agent)
    (define-key m (kbd "k") #'xide-list-kill)
    (define-key m (kbd "K") #'xide-list-kill)
    (define-key m (kbd "S") #'xide-list-stop)
    (define-key m (kbd "y") #'xide-list-approve)
    (define-key m (kbd "N") #'xide-list-deny)
    (dotimes (i 9) (define-key m (kbd (number-to-string (1+ i))) #'xide-list-choose))
    (define-key m (kbd "L") #'xide-list-rename)
    (define-key m (kbd "g") #'xide-list-refresh)
    (define-key m (kbd "A") #'xide-spawn-subagent)
    (define-key m (kbd "v") #'xide-run-pipeline)
    (define-key m (kbd "O") #'xide-set-auto-pipeline)
    (define-key m (kbd "!") #'xide-check)
    (define-key m (kbd "F") #'xide-forward-report)
    (define-key m (kbd "R") #'xide-remote)
    (define-key m (kbd "x") #'xide-map-export-mermaid)
    (define-key m (kbd "D") #'xide-mission-review)
    (define-key m (kbd "B") #'xide-mission-build)
    (define-key m (kbd "T") #'xide-list-resume)
    (define-key m (kbd "Z") #'xide-list-undo)
    (define-key m (kbd "d") #'xide-list-review)
    (define-key m (kbd "E") #'xide-mission-replan)
    (define-key m (kbd "V") #'xide-mission-verify)
    (define-key m (kbd "+") #'xide-mission-continue)
    (define-key m (kbd "J") #'xide-list-merge)
    (define-key m (kbd "M") #'xide-mission-new)
    (define-key m (kbd "I") #'xide-mission-import-plan)
    (define-key m (kbd "h") #'xide-lead)
    (define-key m (kbd "]") #'xide-list-next-project)
    (define-key m (kbd "[") #'xide-list-prev-project)
    (define-key m (kbd "o") #'xide-open-project)
    (define-key m (kbd "X") #'xide-close-project)
    (define-key m (kbd "<down>") #'xide-list-next)
    (define-key m (kbd "<up>") #'xide-list-prev)
    m))

(define-derived-mode xide-list-mode special-mode "XIDE-Agents"
  "Roster of XIDE agents.
\\{xide-list-mode-map}"
  (xide-ui-setup-buffer)
  ;; no gap between lines: the cards' side borders are drawn solid
  (setq-local line-spacing 0)
  ;; the highlighted card is the cursor
  (setq-local cursor-type nil)
  (add-hook 'post-command-hook #'xide-list--track-cursor nil t)
  (add-hook 'xide-after-render-hook #'xide-list--restore-cursor nil t)
  (add-hook 'window-selection-change-functions #'xide-list--selection-changed nil t)
  (setq-local mode-line-format (xide-ui-mode-line))
  (xide-ui-title-bar
   '(:eval (xide-ui-panel-header
            'agents "AGENTS" 'cyan
            ;; the fleet's size; how it is doing is the line under the title
            (xide-p (format "%d unit%s" (length xide--agents) (if (= (length xide--agents) 1) "" "s")) 'dim)))))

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
      (insert (xide-status-glyph (xide-agent-look a)) " "
              (if (memq a waiting)
                  (xide-chip (xide-agent-name a) 'bg (if (xide-blink-p) 'magenta 'red))
                (xide-p (xide-agent-name a) (if (eq a (xide-active-agent)) 'cyan 'dim)
                        :weight (if (eq a (xide-active-agent)) 'bold 'normal)))
              "  ")
      (add-text-properties s (point) `(xide-agent ,a mouse-face ,(xide-hover)))))))

;;;; What an agent waits for, on the fleet

(defun xide-list--lines (text width n)
  "TEXT as at most N lines of WIDTH columns; the last ends in … if more follows."
  (let* ((width (max 10 width)) (most (* 2 n width))
         (more (> (length text) most))
         (lines (mapcan (lambda (l)
                          (let ((l (xide-agent-flat l)))
                            (unless (string-empty-p l)
                              (xide-chat--wrap-cell l width (vconcat (mapcar #'char-width l))))))
                        (split-string (if more (substring text 0 most) text) "\n"))))
    (when (nthcdr n lines) (setq more t lines (seq-take lines n)))
    (when (and more lines)
      (setcar (last lines) (xide-truncate (concat (car (last lines)) " …") width)))
    (or lines (list ""))))

(defun xide-list--need (a w)
  "What agent A waits for, as lines at most W columns wide.
\(LINES OPTION-LINES HINTS): what it wants to do, or what it asks you."
  (or (xide-list--question a w)
      (let* ((call (xide-agent-pending-call a)) (plan (xide-agent-plan call)))
        (list (xide-list--lines (cond ((plist-get call :by)
                                       (format "%s (asked by %s)" (xide-chat-call-text call) (plist-get call :by)))
                                      (plan (concat "Plan: " (xide-agent-plan-title plan)))
                                      (call (xide-chat-call-text call))
                                      (t (string-remove-prefix "asks: " (or (xide-agent-detail a) ""))))
                                w 3)
              nil
              (cond (plan '("⏎" "read" "y" "approve" "N" "deny"))
                    (call '("y" "allow" "N" "deny"))
                    ((xide-agent-asked a) '("⏎" "answer")))))))

(defun xide-list--question (a w)
  "What agent A asks you, as lines at most W columns wide, or nil.
\(QUESTION-LINES OPTION-LINES HINTS): one question at a time, the next
that needs an answer, or the one you are choosing options of.  The
numbers are keys: see `xide-list-choose'."
  (when-let* ((call (xide-agent-asking a)))
    (let* ((qs (xide-agent-questions call)) (choosing (plist-get call :choosing))
           (at (or choosing (xide-agent-question-at call)))
           (next (and choosing (xide-agent-unanswered call)))
           (answered (xide-agent-answered-p call))
           (picked (car (aref (plist-get call :answers) at)))
           (words (cdr (aref (plist-get call :answers) at)))
           (n 0) options
           (text (concat (if (cdr qs) (format "%d/%d " (1+ at) (length qs)) "")
                         (xide-agent-flat (alist-get 'question (nth at qs))))))
      (pcase-dolist (`(,i ,j ,o) (xide-agent-options call))
        (setq n (1+ n))
        (when (= i at)
          (let ((on (memq j picked)) (label (xide-truncate (or (alist-get 'label o) "") (max 8 (- w 6)))))
            (push (concat (xide-hint (number-to-string n) "")
                          (xide-p (if on (concat label " ✔") label) (if on 'lime 'fg)
                                  :weight (if on 'bold 'normal)))
                  options))))
      (when words (push (xide-p (concat "✎ " (xide-truncate words (max 8 (- w 2)))) 'lime :weight 'bold) options))
      (list (xide-list--lines text w 4)
            (nreverse options)
            (append (cond (next '("y" "next")) (answered '("y" "send"))) '("N" "skip" "⏎" "answer"))))))

(defun xide-list--insert-rows (w col indent mark face lines hints &optional options)
  "Insert rows of a card W wide, bordered in COL: LINES in FACE behind MARK.
INDENT goes before each; the rows OPTIONS come below.  The keys HINTS
stand beside a single line that leaves them room, else below it all."
  (let* ((room (- w 9 (string-width indent)))
         (keys (and hints (split-string (apply #'xide-hints-fill (+ room 2) "" hints) "\n")))
         ;; two columns of air before the keys: ⚠ is wider than a column,
         ;; and the keys' boxes reach out
         (beside (and keys (null (cdr keys)) (null (cdr lines)) (null options)
                      (<= (+ (string-width (car lines)) 2 (string-width (car keys))) room)))
         ;; where the text starts behind MARK: a card's own text does in column 4
         (at (+ 4 (string-width indent) (xide-ui-text-cols mark t))))
    (dolist (l lines)
      (insert (xide-box-line w col (concat indent mark (xide-p l face)) (if beside (car keys) "")))
      (setq mark (xide-align at)))
    (dolist (o options) (insert (xide-box-line w col (concat indent "   " o))))
    (unless beside (dolist (k keys) (insert (xide-box-line w col indent k))))))

(defun xide-list--insert-need (a w col &optional indent)
  "Insert rows of a card W wide, bordered in COL, with what agent A waits for.
INDENT goes before each."
  (let* ((indent (or indent "")) (xide-ui-mute nil) (face (xide-sem 'attn)))
    (pcase-let ((`(,lines ,options ,hints) (xide-list--need a (- w 9 (string-width indent)))))
      (xide-list--insert-rows w col indent (xide-p "⚠ " face :weight 'bold) face lines hints options))))

(defun xide-list--card (a active)
  "Insert the card of agent A; ACTIVE is the selected agent."
  (let* ((st (xide-agent-look a))
         (sel (eq a active))
         (wait (eq st 'waiting))
         (on (and wait (xide-blink-p)))
         (bar (cond (wait (xide-p "┃" (if on 'magenta 'red) :weight 'bold))
                    (t (xide-p (if sel "┃" "│") (if sel 'cyan 'faint) :weight 'bold))))
         (start (point))
         (detail (or (and (xide-agent-left-p a) (xide-agent-background-text a))
                     (xide-agent-detail a) (downcase (xide-status-label st))))
         (w (xide-ui-width)))
    ;; line 1: glyph, name, timer
    (insert " " bar " " (xide-status-glyph st) " "
            (xide-p (xide-truncate (xide-agent-name a) (- w 14))
                    (if sel 'cyan 'fg) :weight 'bold)
            (xide-align 7 t)
            (xide-p (format "%6s" (xide-list--time a)) (if (eq st 'working) 'amber 'dim))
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
              ('waiting
               (pcase-let* ((next (concat "\n " bar "     "))
                            (`(,lines ,options ,_) (xide-list--need a (- w 10)))
                            (keys (if (and (xide-agent-pending-call a) (null options))
                                      (concat (xide-key "y" "") (xide-p "/" 'faint) (xide-key "N" "")))))
                 (concat (xide-p "▲ " (xide-pulse 'magenta 'red 12) :weight 'bold)
                         (string-join (append (mapcar (lambda (l) (xide-p l 'magenta)) lines) options) next)
                         (cond ((null keys) "")
                               ((<= (+ (string-width (car (last lines))) 2 (string-width keys)) (- w 10))
                                (concat "  " keys))
                               (t (concat next keys))))))
              ('working (xide-p (concat "» " (xide-truncate detail (- w 8))) 'amber))
              ((or 'offline 'held)
               (xide-p (concat (xide-status-icon st) " " (xide-truncate (xide-agent-wait-note a) (- w 8))) (xide-sem 'attn)))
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
  "Status badge for status ST: a tinted label, no outline."
  (pcase st
    ('working (xide-badge (concat (xide-spinner-char) " RUNNING") (xide-sem 'busy)))
    ;; the one loud badge: it needs you
    ('waiting (xide-badge "⚠ WAITING" (xide-pulse 'amber (xide-mix 'amber 'dim 0.35) 12)))
    ('error (xide-badge "✗ ERROR" (xide-sem 'err)))
    ('stopped (xide-badge "■ STOPPED" 'dim))
    ('idle (xide-badge "○ IDLE" 'dim))
    ((or 'offline 'held) (xide-badge (concat (xide-status-icon st) " " (xide-status-label st)) (xide-sem 'attn)))
    (_ (xide-badge "✔ DONE" (xide-sem 'ok)))))

(defun xide-list--time (a)
  "How long agent A is at its turn, or how long ago that was, in short.
Empty while it waits for the network or a usage limit: nothing ticks then."
  (if (memq (xide-agent-look a) '(offline held)) "" (xide-format-duration (xide-agent-elapsed a))))

(defun xide-list--held (agents)
  "The first of AGENTS to go on, when they are at work, but all have to wait:
for a usage limit to be reset, or for the network."
  (unless (seq-some (lambda (a) (eq (xide-agent-look a) 'working)) agents)
    (or (car (seq-sort-by #'xide-agent-held-until #'< (seq-filter #'xide-agent-held-until agents)))
        (seq-find #'xide-agent-offline-p agents))))

(defun xide-list--sign (agents)
  "The sign of what AGENTS are at: a spinner, unless they all have to wait."
  (if-let* ((a (xide-list--held agents))) (xide-status-icon (xide-agent-look a)) (xide-spinner-char)))

(defun xide-list--provider-tag (a)
  "Short provider tag of A, like CLAUDE."
  (let ((p (xide-agent-provider a)))
    (if (memq p '(claude-code anthropic)) "CLAUDE"
      (upcase (car (split-string (xide-provider-name p) "[ /(]" t))))))

(defun xide-list--check-line (a room)
  "How the project's check of A's work stands, in ROOM columns, or nil.
Only when A's pipeline does nothing else."
  (when-let* ((state (xide-pipeline-check-state a)))
    (let ((end (concat " " (pcase (car state)
                             ('running (xide-p (xide-spinner-char) (xide-sem 'busy) :weight 'bold))
                             ('pass (xide-p "✔" (xide-sem 'ok)))
                             ('fail (xide-p "✗" 'red))
                             ('cancelled (xide-p "■" 'dim))
                             ('parent (xide-p "⟲" (xide-sem 'busy)))
                             (_ (xide-p "○" 'faint)))
                       " " (xide-p (cdr state) (if (eq (car state) 'fail) 'red 'dim))))
          (command (xide-agent-flat (or (plist-get (plist-get (xide-agent-pipeline a) :check) :command)
                                        (xide-check-command a) ""))))
      ;; short of room, the command is cut first
      (concat (xide-p (xide-truncate command (max 6 (- room (string-width end)))) 'fg) end))))

(defun xide-list--pipeline-line (a)
  "Card row with the stages of A's pipeline, or nil.
Roles of one stage run in parallel and are joined by +."
  (when (plist-get (xide-agent-pipeline a) :stages)
    (let ((status (plist-get (xide-agent-pipeline a) :status)))
      (concat (xide-p "pipe " 'dim)
              (mapconcat
               (lambda (stage)
                 (mapconcat
                  (lambda (s)
                    (pcase (cadr s)
                      ('pass (xide-p (concat (car s) " ✔") (xide-sem 'ok)))
                      ('fail (xide-p (concat (car s) " ✗") 'red))
                      ('running (xide-p (concat (car s) " " (xide-list--sign (xide-agent-children a))) (xide-sem 'busy)
                                        :weight 'bold))
                      ('parent (xide-p (concat "⟲ " (car s)) (xide-sem 'busy)))
                      (_ (xide-p (concat (car s) " ○") 'faint))))
                  stage (xide-p " + " 'faint)))
               (xide-pipeline-strip a) (xide-p " → " 'faint))
              (pcase status
                ('done (xide-p "  ✔ DONE" (xide-sem 'ok) :weight 'bold))
                ('failed (xide-p "  ✗ STOPPED" 'red :weight 'bold))
                ('cancelled (xide-p "  ■ CANCELLED" 'dim))
                (_ ""))))))

(defvar xide-list--expanded nil
  "Top-level agents whose cards were opened with TAB in the cockpit fleet.")

(defun xide-list--tree (r)
  "Top-level agent R, its subagents and theirs (a mission's workers have checks)."
  (cons r (xide-agent-descendants r)))

(defun xide-list--forced-open-p (r active waiting)
  "Non-nil when R's card must stay open: ACTIVE or one of WAITING is in its
tree, or it is a mission that needs you."
  (or (xide-list--mission-waits-p r)
      (seq-some (lambda (x) (or (eq x active) (memq x waiting))) (xide-list--tree r))))

;;;; Missions on the fleet

(defun xide-list--mission-needs-you (planner)
  "What PLANNER's mission needs from you, as (TEXT . KEYS), or nil."
  (when-let* ((m (xide-agent-mission planner)))
    (let* ((items (plist-get m :items))
           (stuck (seq-filter (lambda (it) (memq (plist-get it :state) '(blocked failed))) items)))
      (pcase (plist-get m :status)
        ('review (cons (concat "plan ready: " (xide-count (length items) "item")) '("D" "review, B build")))
        ('failed (cons (or (plist-get m :note) "stopped")
                       (if (plist-get m :asked) '("⏎" "reply" "T" "ask again")
                         '("E" "re-plan" "+" "continue" "V" "verify again"))))
        ('done (if (plist-get m :merged-into)
                   (cons (format "merged into %s" (plist-get m :merged-into)) '("+" "continue"))
                 (cons "verified" '("J" "merge" "+" "continue"))))
        (_ (cond
            ((and stuck
                  (not (seq-find (lambda (it) (memq (plist-get it :state) '(running checking merging)))
                                 items)))
             (cons (format "item %s %s: %s" (plist-get (car stuck) :id) (plist-get (car stuck) :state)
                           (or (plist-get (car stuck) :note) ""))
                   ;; RET on this line opens the stuck worker, to answer it
                   (if (eq (plist-get (car stuck) :state) 'blocked)
                       '("⏎" "reply" "y" "ok" "E" "re-plan")
                     '("T" "retry" "y" "ok" "E" "re-plan"))))
            ;; nobody works on it (Emacs restarted, an agent was stopped)
            ((not (seq-some (lambda (a) (memq (xide-agent-status a) '(working waiting)))
                            (xide-list--tree planner)))
             (cons "paused" '("T" "resume")))))))))

(defun xide-list--mission-waits-p (planner)
  "Non-nil when PLANNER's mission needs you.
Once it is merged it only offers to be continued."
  (and (xide-list--mission-needs-you planner)
       (not (plist-get (xide-agent-mission planner) :merged-into))))

(defun xide-list--mission-badge (planner)
  "Status badge of PLANNER's mission card."
  (let* ((tree (xide-list--tree planner)) (held (xide-list--held tree))
         (busy (seq-some (lambda (a) (eq (xide-agent-status a) 'working)) tree)))
    (pcase (plist-get (xide-agent-mission planner) :status)
      ((and (or 'planning 'building 'verifying) (guard held)) (xide-list--badge (xide-agent-look held)))
      ('planning (xide-badge (concat (xide-spinner-char) " PLANNING") (xide-sem 'busy)))
      ('review (xide-badge "⚠ REVIEW" (xide-pulse 'amber (xide-mix 'amber 'dim 0.35) 12)))
      ((or 'building 'verifying)
       (if busy (xide-badge (concat (xide-spinner-char) " BUILDING") (xide-sem 'busy))
         (xide-badge "■ PAUSED" 'dim)))
      ('done (xide-badge "✔ VERIFIED" (xide-sem 'ok)))
      ('cancelled (xide-badge "■ CANCELLED" 'dim))
      (_ (xide-badge "✗ FAILED" (xide-sem 'err))))))

(defun xide-list--mission-strip (planner width)
  "PLAN ✔ → BUILD 2/4 → MERGE 1/4 → VERIFY, colored by state.
A list of rows of at most WIDTH columns: one, where need be without the
counts of what is done or without the arrows; else two."
  (let* ((arrow (xide-p " → " 'faint))
         (sign (xide-list--sign (xide-list--tree planner)))
         (stages (lambda (short)
                   (mapcar (lambda (s)
                             (let ((name (if (and short (eq (cadr s) 'pass)) (car (split-string (car s))) (car s))))
                               (pcase (cadr s)
                                 ('pass (xide-p (concat name " ✔") (xide-sem 'ok)))
                                 ('fail (xide-p (concat name " ✗") 'red :weight 'bold))
                                 ('running (xide-p (concat name " " sign) (xide-sem 'busy) :weight 'bold))
                                 ('waiting (xide-p (concat name " ⚠") (xide-sem 'attn) :weight 'bold))
                                 (_ (xide-p name 'faint)))))
                           (xide-mission-stage-text planner)))))
    (or (seq-some (lambda (way)
                    (let ((row (string-join (funcall stages (car way)) (cdr way))))
                      (and (<= (string-width row) width) (list row))))
                  `((nil . ,arrow) (t . ,arrow) (t . " ")))
        (pcase-let ((`(,plan ,build ,merge ,verify) (funcall stages nil)))
          (list (concat plan arrow build) (concat (substring arrow 1) merge arrow verify))))))

(defun xide-list--waits (a)
  "That agent A waits, in a word: for the network, or until when."
  (let ((until (xide-agent-held-until a)))
    (xide-p (if until (concat "◷ " (xide-format-clock until)) "↻ offline") (xide-sem 'attn) :weight 'bold)))

(defun xide-list--item-state (item worker)
  "ITEM's state as a short colored word."
  (pcase (plist-get item :state)
    ('pending (if (plist-get item :deps)
                  (xide-p (format "◷ after %s" (string-join (plist-get item :deps) ",")) 'dim)
                (xide-p "◷ queued" 'dim)))
    ('running (pcase (and worker (xide-agent-look worker))
                ('waiting (xide-p "⚠ needs you" (xide-sem 'attn) :weight 'bold))
                ((or 'offline 'held) (xide-list--waits worker))
                (_ (xide-p (concat (xide-spinner-char) " building") (xide-sem 'busy)))))
    ('checking (xide-p (concat (xide-list--sign (and worker (xide-list--tree worker))) " checking") (xide-sem 'busy)))
    ('passed (xide-p "✔ passed" (xide-sem 'ok)))
    ('merging (xide-p (concat (xide-spinner-char) " merging") (xide-sem 'attn)))
    ('merged (xide-p "✔ merged" (xide-sem 'ok)))
    ('blocked (xide-p "⛔ blocked" (xide-sem 'attn) :weight 'bold))
    (_ (xide-p "✗ failed" (xide-sem 'err) :weight 'bold))))

(defun xide-list--item-row (item planner active w col last)
  "Card row of mission ITEM of PLANNER, then a row per check of its worker.
Returns a list of (AGENT START . END), one per clickable row."
  (let* ((start (point))
         (worker (xide-agent-by-id (plist-get item :agent)))
         (tier (if worker (substring (xide-model-label (xide-agent-model worker)) 0 1)
                 (pcase (plist-get item :tier) ('chore "S") (_ "O"))))
         (kids (and worker (xide-agent-children worker)))
         (right (xide-p (if worker (xide-list--time worker) "") 'dim))
         (rows nil) (inner (- w 6))
         (state (xide-list--item-state item worker))
         ;; short of room, the model's letter goes, then part of the name,
         ;; then the time: how it stands can be read
         (wide (>= inner 37))
         (cols (if wide 14 (max 8 (min 14 (- inner 16)))))
         (label (xide-truncate (format "%s %s" (plist-get item :id) (plist-get item :branch)) cols)))
    (ignore planner)
    (insert (xide-box-line
             w col
             (concat (xide-p (if last "└" "├") 'faint)
                     (if (and worker (eq worker active)) (xide-p "▶ " 'blue :weight 'bold) (xide-p "─ " 'faint))
                     (xide-p (format (format "%%-%ds" cols) label) (if (and worker (eq worker active)) 'blue 'fg)
                             :weight (if (and worker (eq worker active)) 'bold 'normal))
                     " " (if wide (concat (xide-tag tier 'violet) "  ") "")
                     state)
             (if (or wide (< (+ 5 cols (string-width state) (string-width right)) inner)) right "")))
    (when (and worker (xide-agent-pending-call worker))
      (xide-list--insert-need worker w col (xide-p (if (and last (null kids)) "  " "│ ") 'faint)))
    (when worker (push (cons worker (cons start (point))) rows))
    ;; the worker's own subagents (review, test...), one row each under it
    (let ((rest kids))
      (while rest
        (push (cons (car rest)
                    (xide-list--sub-row (car rest) active w col (null (cdr rest))
                                        (xide-p (if last "   " "│  ") 'faint)))
              rows)
        (setq rest (cdr rest))))
    (nreverse rows)))

(defun xide-list--glyph (st)
  "One-character mark of status ST for a fleet row."
  (pcase st
    ('working (xide-p (xide-spinner-char) (xide-sem 'busy) :weight 'bold))
    ('waiting (xide-p "⚠" (xide-sem 'attn) :weight 'bold))
    ('error (xide-p "✗" 'red :weight 'bold))
    ('stopped (xide-p "■" 'dim))
    ('idle (xide-p "○" 'faint))
    ((or 'offline 'held) (xide-p (xide-status-icon st) (xide-sem 'attn) :weight 'bold))
    (_ (xide-p "✔" (xide-sem 'ok)))))

(defun xide-list--kids (a)
  "Subagents of A that are rows of its card, oldest first.
A mission's workers are not: they are its items."
  (let ((mission (xide-agent-mission a)))
    (seq-remove (lambda (c) (and mission (eq (xide-agent-role c) 'worker)))
                (xide-agent-children a))))

(defun xide-list--sub-label (c)
  "Short label of subagent C: its role, like REVIEW."
  (let ((spec (xide-agent-role-spec c)))
    (if spec (plist-get spec :label) (car (last (split-string (xide-agent-name c) "/"))))))

(defun xide-list--sub-color (c)
  "Color of subagent C's role."
  (ignore c)
  'fg)

(defun xide-list--sub-state (c)
  "Outcome of subagent C as a short colored word: ✔ pass, ⠋ running…"
  (let* ((st (xide-agent-look c))
         (v (and (memq st '(done idle stopped)) (xide-agent-verdict c))))
    (cond ((eq st 'waiting) (xide-p "⚠ needs you" (xide-sem 'attn) :weight 'bold))
          ((eq st 'working) (xide-p (concat (xide-spinner-char) " running") (xide-sem 'busy)))
          ((memq st '(offline held)) (xide-list--waits c))
          ((eq st 'error) (xide-p "✗ error" (xide-sem 'err) :weight 'bold))
          ((eq v 'pass) (xide-p "✔ pass" (xide-sem 'ok)))
          ((eq v 'fail) (xide-p "✗ fail" (xide-sem 'err) :weight 'bold))
          ((eq st 'done) (xide-p "✔ done" (xide-sem 'ok)))
          ((eq st 'stopped) (xide-p "■ stopped" 'dim))
          (t (xide-p "○ idle" 'faint)))))

(defun xide-list--sub-chip (c)
  "Tiny tag for subagent C on a closed row: role initial and outcome, like R✔."
  (let* ((st (xide-agent-look c))
         (v (and (memq st '(done idle stopped)) (xide-agent-verdict c)))
         (mark (cond ((eq st 'waiting) (cons "⚠" (xide-sem 'attn)))
                     ((eq st 'working) (cons (xide-spinner-char) (xide-sem 'busy)))
                     ((memq st '(offline held)) (cons (xide-status-icon st) (xide-sem 'attn)))
                     ((memq st '(error)) (cons "✗" (xide-sem 'err)))
                     ((eq v 'pass) (cons "✔" (xide-sem 'ok)))
                     ((eq v 'fail) (cons "✗" (xide-sem 'err)))
                     ((eq st 'done) (cons "✔" (xide-sem 'ok)))
                     (t (cons "○" 'dim)))))
    (xide-tag (concat (substring (xide-list--sub-label c) 0 1) (car mark)) (cdr mark))))

(defun xide-list--sub-row (c active w col last &optional indent)
  "Card row of subagent C inside its parent's card W wide with border COL.
LAST non-nil: it is the last one (└).  INDENT goes before the tree
mark (a mission worker's checks sit under its item).  Returns the
inserted region."
  (let* ((start (point)) (time (xide-list--time c)) (model (xide-model-label (xide-agent-model c)))
         (right (xide-p (if (string-empty-p time) model (concat model " · " time)) 'dim)))
    ;; short of room, the model goes and the time stays
    (when (> (+ 3 8 (string-width (or indent "")) (string-width (xide-list--sub-state c)) 3
                (string-width right))
             (- w 6))
      (setq right (xide-p time 'dim)))
    (insert (xide-box-line
             w col
             (concat (or indent "")
                     (xide-p (if last "└" "├") 'faint)
                     ;; the selected one: ├▶ in place of ├─, so the columns stay put
                     (if (eq c active) (xide-p "▶ " 'blue :weight 'bold) (xide-p "─ " 'faint))
                     (if (eq c active)
                         (xide-p (format "%-7s" (xide-list--sub-label c)) 'blue :weight 'bold)
                       (xide-p (format "%-7s" (xide-list--sub-label c)) (xide-list--sub-color c)))
                     " " (xide-list--sub-state c))
             right))
    (when (eq (xide-agent-status c) 'waiting)
      (xide-list--insert-need c w col (concat (or indent "") (xide-p (if last "  " "│ ") 'faint))))
    (cons start (point))))

(defun xide-list--led (lead)
  "How many agents LEAD keeps track of: the other top-level agents of its
project, missions apart."
  (seq-count (lambda (a) (and (equal (xide-agent-home a) (xide-agent-home lead))
                              (not (eq a lead))
                              (not (xide-agent-parent-agent a))
                              (not (xide-agent-mission a))
                              (not (eq (xide-agent-role a) 'lead))))
             xide--agents))

(defun xide-list--progress (a room)
  "How far agent A is: its tasks done, and how full its context is.
Short of ROOM columns the bars get shorter, then they go."
  (let* ((tp (xide-agent-task-progress a)) (cf (xide-agent-context-fraction a))
         (level (and cf (cond ((> cf 0.85) 'err) ((> cf 0.6) 'attn) (t 'ok))))
         (part (lambda (name frac color text cells)
                 (concat (xide-p name 'dim)
                         (if (not frac) (xide-p "—" 'faint)
                           (concat (if cells (concat (xide-bar frac cells (xide-sem color)) " ") "")
                                   ;; its bar gone, a context that fills up is seen all the same
                                   (xide-p text (if (or cells (memq color '(busy ok))) 'fg (xide-sem color))))))))
         (row (lambda (sep task ctx)
                (concat (funcall part "task " (and tp (/ (float (car tp)) (max 1 (cdr tp)))) 'busy
                                 (and tp (format "%d/%d" (car tp) (cdr tp))) task)
                        (xide-p sep 'faint)
                        (funcall part "ctx " cf level (and cf (format "%d%%" (round (* 100 cf)))) ctx)))))
    (or (seq-some (lambda (way) (let ((text (apply row way))) (and (<= (string-width text) room) text)))
                  '(("  ·  " 5 5) (" · " 5 5) (" · " 3 3) (" · " nil 3)))
        (funcall row " · " nil nil))))

(defun xide-list--cockpit-card (a active)
  "Insert top-level agent A as an open fleet card; ACTIVE is the selected agent.
Its subagents are rows at the bottom of the card, one each; clicking
one (or RET on it) opens that subagent."
  (let* ((st (xide-agent-look a))
         (mission (xide-agent-mission a))
         (kids (xide-list--kids a))
         (tree (xide-list--tree a))
         (sel (memq active tree))
         (wait (or (seq-some (lambda (x) (eq (xide-agent-status x) 'waiting)) tree)
                   (xide-list--mission-waits-p a)))
         ;; the rim: blue when selected, a quiet amber when it needs you
         (col (cond (sel (xide-mix 'blue 'base 0.25)) (wait (xide-mix 'amber 'edge 0.45)) (t 'edge)))
         (w (xide-ui-width))
         (inner (- w 6))
         (start (point))
         (badge (if mission (xide-list--mission-badge a) (xide-list--badge st)))
         ;; line 1: ▶ name [CLAUDE]           [⚡ RUNNING]
         (room (- inner (string-width badge) 3))
         (shown (xide-agent-name a))
         (lead (eq (xide-agent-role a) 'lead))
         (tag (let ((tg (concat " [" (if lead "LEAD" (xide-list--provider-tag a)) "]")))
                ;; the provider tag goes first when the column is narrow
                (if (<= (+ (string-width shown) (string-width tg)) room) tg "")))
         (name (xide-truncate shown (max 4 room)))
         (subs nil)
         ;; cards are filled a step above the panel; the selected one floats higher
         ;; one that waits for you has a hint of amber
         (xide-ui-box-fill (cond (wait (xide-mix (if sel 'float 'base) 'amber 0.05))
                                 (sel 'float)
                                 (t (xide-mix 'base 'bg 0.6))))
         ;; the cards that are not selected step back a little; their badge and
         ;; what they ask of you stay bright
         (xide-ui-mute (unless sel 0.15)))
    (insert (xide-box-edge w col t))
    (insert (xide-box-line
             w col
             (concat (xide-p (if (eq a active) "▶ " "  ") 'blue :weight 'bold)
                     (xide-p name 'fg :weight 'bold)
                     (xide-p tag (if lead 'cyan 'dim)))
             badge))
    ;; a mission's card: its goal and cost, from which branch
    (when mission
      (let ((cost (format "$%.2f" (xide-mission-cost a))))
        (insert (xide-box-line
                 w col
                 (concat (xide-p "goal " 'dim)
                         (xide-p (xide-truncate (car (split-string (or (plist-get mission :goal) "") "\n"))
                                                (- inner 7 (string-width cost)))
                                 'fg))
                 (xide-p cost 'dim))))
      (when-let* ((from (plist-get mission :from)))
        (insert (xide-box-line w col (concat (xide-p "continues " 'dim) (xide-p from 'fg)) ""))))
    ;; line 2: task ▮▮▯ 2/5  ·  ctx ▮▮ 46%  ·  14m22s
    (unless mission
    (let ((time (xide-list--time a)))
      (insert (xide-box-line
               w col (xide-list--progress a (- inner 1 (max 3 (length time))))
               ;; every time in the fleet ends on one column
               (xide-p time 'dim))))
    ;; line 3 of a lead: whom it leads
    (when lead
      (let* ((n (xide-count (xide-list--led a) "agent")) (br (or (cdr (xide-agent-place a)) ""))
             (sep (if (<= (+ (length n) (string-width br) 15) inner) "  ·  " " · ")))
        (insert (xide-box-line
                 w col
                 (concat (xide-p "leads " 'dim) (xide-p n 'fg) (xide-p sep 'faint) (xide-p "on " 'dim)
                         (xide-p (xide-truncate br (max 4 (- inner (length n) (length sep) 10))) 'fg))))))
    ;; line 3: on wt/x  ·  file  +148 −29
    (unless lead
    (let* ((pl (xide-agent-place a))
           (br (if (string-empty-p (or (cdr pl) "")) (car pl) (cdr pl)))
           (d (xide-agent-delta a))
           (file (and (xide-agent-focus a) (file-name-nondirectory (xide-agent-focus a))))
           (stats (if (> (+ (car d) (cdr d)) 0)
                      (concat "  " (xide-p (format "+%d" (car d)) 'lime)
                              " " (xide-p (format "−%d" (cdr d)) 'red))
                    ""))
           ;; both whole if there is room, else half of it each, or what the
           ;; other one leaves
           (room (- inner 4 (string-width stats)))
           (brw (string-width br)) (fw (if file (string-width file) 0))
           (sep (cond ((not file) "") ((<= (+ brw 5 fw) room) "  ·  ") (t " · "))))
      (setq room (- room (string-width sep))
            brw (min brw (max 6 (- room fw) (/ room 2))))
      (insert (xide-box-line
               w col
               (concat (xide-p "on " 'dim) (xide-p (xide-truncate br brw) 'fg)
                       (xide-p sep 'faint) (if file (xide-p (xide-truncate file (max 4 (- room brw))) 'fg) "")
                       stats))))))
    ;; the pipeline's stages, while some have not started yet (the others are rows below)
    (if (xide-pipeline-only-check-p a)
        (when-let* ((check (xide-list--check-line a (- inner 7))))
          (insert (xide-box-line w col (concat (xide-p "check " 'dim) check))))
      (when-let* ((pipe (xide-list--pipeline-line a)))
        (when (or (null kids)
                  (seq-some (lambda (stage)
                              (seq-some (lambda (s) (or (equal (car s) "CHECK")
                                                        (not (memq (cadr s) '(pass fail running parent)))))
                                        stage))
                            (xide-pipeline-strip a)))
          (insert (xide-box-line w col pipe)))))
    ;; (of the project's check alone, which all its agents have, nothing is said)
    (when-let* ((auto (xide-pipeline-auto a)) ((not (equal auto '(check)))))
      (let ((stages (concat "⛓ " (xide-pipeline-format auto))) (when " after each change"))
        (insert (xide-box-line w col
                               (concat (xide-p "auto " 'dim) (xide-p stages 'fg)
                                       (if (<= (+ 6 (string-width stages) (length when)) inner) (xide-p when 'faint) ""))))))
    ;; a mission: its stages, an item per row, and what it needs from you
    (when mission
      (dolist (row (xide-list--mission-strip a (1- inner))) (insert (xide-box-line w col row)))
      (let ((rest (plist-get mission :items)))
        (while rest
          (let ((r (xide-list--item-row (car rest) a active w col (and (null (cdr rest)) (null kids)))))
            (setq subs (append (reverse r) subs)))
          (setq rest (cdr rest))))
      (when-let* ((need (xide-list--mission-needs-you a)))
        (let* ((line (point))
               (stuck (seq-some (lambda (it) (and (memq (plist-get it :state) '(blocked failed))
                                                  (xide-agent-by-id (plist-get it :agent))))
                                (plist-get mission :items)))
               (done (eq (plist-get mission :status) 'done))
               (face (if done (xide-sem 'ok) (xide-sem 'attn)))
               (xide-ui-mute nil))
          (xide-list--insert-rows w col "" (xide-p (if done "✔ " "⚠ ") face :weight 'bold) face
                                  (xide-list--lines (car need) (- inner 3) 3) (cdr need))
          ;; a stuck item: RET here opens its worker, to answer it
          (when (and stuck (not (eq (plist-get mission :status) 'done)))
            (push (cons stuck (cons line (point))) subs)))))
    ;; line 4: what needs attention or is going on
    (let ((detail (or (xide-agent-detail a) "")))
      (pcase st
        ('waiting (xide-list--insert-need a w col))
        ('working
         (insert (xide-box-line w col (xide-p (concat "» " (xide-truncate (xide-agent-doing a) (- inner 2))) (xide-sem 'busy)))))
        ((or 'offline 'held)
         (insert (xide-box-line w col (xide-p (concat (xide-status-icon st) " " (xide-truncate (xide-agent-wait-note a) (- inner 2)))
                                              (xide-sem 'attn)))))
        ;; a mission says by itself how it goes on (above)
        ((or 'error 'stopped)
         (let* ((err (eq st 'error)) (face (if err 'red 'dim)))
           (when (or err (not mission))
             (xide-list--insert-rows w col "" (xide-p (if err "✗ " "■ ") face) face
                                     (xide-list--lines detail (- inner 3) 3)
                                     (and (not mission) (xide-agent-resumable-p a) '("T" "continue")))))))
      ;; through, but for a server it started, say
      (when (xide-agent-left-p a)
        (xide-list--insert-rows w col "" (xide-p "⚙ " 'dim) 'dim
                                (list (xide-truncate (xide-agent-background-text a) (- inner 3)))
                                '("S" "stop"))))
    ;; subagents: one row each, like the `tree' command
    (let ((rest kids))
      (while rest
        (push (cons (car rest) (xide-list--sub-row (car rest) active w col (null (cdr rest)))) subs)
        (setq rest (cdr rest))))
    (insert (xide-box-edge w col nil))
    (add-text-properties start (point) `(xide-agent ,a mouse-face ,(xide-hover)
                                                    help-echo "RET / click: focus this agent"))
    (dolist (s subs)
      (add-text-properties (cadr s) (cddr s)
                           `(xide-sub ,(car s) mouse-face ,(xide-hover)
                                      help-echo "RET / click: open this subagent")))))

(defun xide-list--row (a)
  "Insert top-level agent A as a closed one-line row of the fleet.
Its subagents show as tiny tags (R✔ T✗); TAB opens the full card."
  (let* ((xide-ui-mute 0.1)
         (st (xide-agent-look a))
         (kids (xide-agent-children a))
         (w (xide-ui-width))
         (d (xide-agent-delta a))
         ;; a mission whose agents all have to wait
         (held (and (xide-agent-mission a) (xide-list--held (xide-list--tree a))))
         (until (and held (xide-agent-held-until held)))
         (right (xide-p (xide-list--time (or held a)) 'dim))
         (middle (cond ((xide-agent-mission a)
                        (let ((cur (seq-find (lambda (x) (memq (cadr x) '(running waiting fail)))
                                             (xide-mission-stage-text a))))
                          (xide-p (if cur (car cur) (symbol-name (plist-get (xide-agent-mission a) :status)))
                                  (xide-sem 'busy))))
                       ((memq st '(offline held)) (xide-p (xide-agent-wait-note a t) (xide-sem 'attn)))
                       ((memq (car (xide-pipeline-check-state a)) '(running fail)) (xide-list--check-line a (- w 30)))
                       (kids (mapconcat #'xide-list--sub-chip kids " "))
                       ((eq st 'working) (xide-p (xide-agent-doing a) 'dim))
                       ((eq st 'error) (xide-p (or (xide-agent-detail a) "") 'red))
                       ((xide-agent-left-p a) (xide-p (concat "⚙ " (xide-agent-background-text a)) 'dim))
                       ((eq (xide-agent-role a) 'lead)
                        (let ((n (xide-list--led a)))
                          (xide-p (format "leads %d agent%s" n (if (= n 1) "" "s")) 'dim)))
                       ((> (+ (car d) (cdr d)) 0)
                        (concat (xide-p (format "+%d" (car d)) 'lime) " "
                                (xide-p (format "−%d" (cdr d)) 'red)))
                       (t "")))
         (room (- w 8 (string-width right)))
         (name (xide-truncate (xide-agent-name a) (max 4 (min (string-width (xide-agent-name a))
                                                              (- room 4)))))
         (mroom (- room (string-width name) 2))
         (middle (cond ((> (string-width middle) mroom)
                        (if (> mroom 3) (truncate-string-to-width middle mroom nil nil "…") ""))
                       ((and until (<= (+ (string-width middle) 12) mroom))
                        (concat middle (xide-p (concat " until " (xide-format-clock until)) (xide-sem 'attn))))
                       (t middle)))
         (start (point)))
    (insert "  " (xide-list--glyph (if held (xide-agent-look held) st)) " "
            (xide-p name (if (memq st '(idle stopped)) 'dim 'fg) :weight 'bold)
            "  " middle
            (xide-align (- w 3 (string-width right))) right
            ;; rows breathe a little; the cards are drawn without gaps
            (propertize "\n" 'line-spacing 0.3))
    (add-text-properties start (point)
                         `(xide-agent ,a mouse-face ,(xide-hover)
                                      help-echo "RET / click: focus this agent - TAB: open its card"))))

(defun xide-list--accordion (roots active waiting)
  "Insert top-level agents ROOTS as open cards or one-line rows.
Those that wait for you (or whose subagents do) come first, then the
busy ones, then the rest by age.  ACTIVE is the selected agent, WAITING
the agents that wait."
  (let* ((by-age (lambda (x y) (< (or (xide-agent-created x) 0) (or (xide-agent-created y) 0))))
         (roots (sort (copy-sequence roots) by-age))
         (in-tree (lambda (r pred) (seq-some pred (xide-list--tree r))))
         (waits (seq-filter (lambda (r) (funcall in-tree r (lambda (x) (memq x waiting)))) roots))
         (busy (seq-filter (lambda (r) (and (not (memq r waits))
                                            (funcall in-tree r (lambda (x) (eq (xide-agent-status x)
                                                                               'working)))))
                           roots))
         ;; the project's lead heads its section (C-c a h)
         (lead (seq-find (lambda (r) (eq (xide-agent-role r) 'lead)) roots))
         (waits (delq lead waits))
         (busy (delq lead busy))
         (prev nil))
    (dolist (r (append (and lead (list lead)) waits busy
                       (seq-remove (lambda (r) (or (eq r lead) (memq r waits) (memq r busy)))
                                   roots)))
      (let ((open (or (xide-list--forced-open-p r active waiting)
                      (memq r xide-list--expanded))))
        ;; air around the open cards; the one-line rows sit together
        (when (and prev (or open (eq prev 'card)))
          (insert (propertize "\n" 'face '(:height 0.5))))
        (if open (xide-list--cockpit-card r active) (xide-list--row r))
        (setq prev (if open 'card 'row))))))

;;;; Projects: one section each

(defvar xide-list-folded nil
  "Projects whose section in the fleet is folded to one line.")

(defun xide-list--homes ()
  "Projects shown in the fleet: the open ones in the order they were
opened, then those of agents that belong to no open project."
  (let ((out (copy-sequence xide-projects)))
    (dolist (a (reverse xide--agents))
      (let ((h (xide-agent-home a)))
        (when (and h (not (member h out))) (setq out (append out (list h))))))
    out))

(defun xide-list--project-stats (home)
  "Counts of project HOME, right-aligned in its title: ▶ busy ⚠ waiting N agents."
  (let* ((all (seq-filter (lambda (a) (equal (xide-agent-home a) home)) xide--agents))
         (n (seq-count (lambda (a) (not (xide-agent-parent-agent a))) all))
         (looks (mapcar #'xide-agent-look all))
         (nw (seq-count (lambda (look) (eq look 'working)) looks))
         (nh (seq-count (lambda (look) (memq look '(offline held))) looks))
         (nq (seq-count (lambda (look) (eq look 'waiting)) looks)))
    (concat (if (> nw 0) (xide-p (format "▶ %d  " nw) (xide-sem 'busy)) "")
            (if (> nh 0) (xide-p (format "◷ %d  " nh) (xide-sem 'attn)) "")
            (if (> nq 0) (xide-p (format "⚠ %d  " nq) (xide-sem 'attn) :weight 'bold) "")
            (xide-p (format "%d agent%s" n (if (= n 1) "" "s")) 'dim))))

(defun xide-list--project-head (home folded)
  "Insert the title of project HOME's section; FOLDED means it is one line.
The title reads ▾ ■ name, with the project's counts on the right and a
hairline under it while the section is open."
  (let* ((w (xide-ui-width))
         (cur (equal home xide-project))
         (stats (xide-list--project-stats home))
         (name (xide-truncate (or (xide-project-name home) "?")
                              (max 6 (- w 8 (string-width stats)))))
         (start (point)))
    (insert " " (xide-p (if folded "▸ " "▾ ") 'faint)
            (xide-project-mark home) " "
            (xide-p name (if cur 'fg (xide-mix 'fg 'dim 0.3)) :weight 'bold)
            (xide-align (- w 3 (string-width stats))) stats "\n")
    (if folded
        (let* ((roots (seq-filter (lambda (a) (and (equal (xide-agent-home a) home)
                                                   (not (xide-agent-parent-agent a))))
                                  xide--agents))
               (needy (seq-find (lambda (a) (and (equal (xide-agent-home a) home)
                                                 (eq (xide-agent-status a) 'waiting)))
                                xide--agents))
               (glyphs (mapconcat (lambda (r) (xide-list--glyph (xide-agent-look r))) roots " ")))
          (insert "     " glyphs
                  (if needy
                      (concat "   " (xide-p (xide-truncate (concat (xide-agent-name needy) " needs you")
                                                           (max 6 (- w 9 (string-width glyphs))))
                                           (xide-sem 'attn)))
                    "")
                  "\n"))
      (let ((rule (xide-align (1- w))))
        (add-face-text-property 0 (length rule)
                                `(:underline (:color ,(xide-mix 'faint 'base 0.3) :position t))
                                t rule)
        (insert " " rule (propertize "\n" 'line-spacing 0.2))))
    (add-text-properties start (point)
                         `(xide-head ,home mouse-face ,(xide-hover)
                                     help-echo ,(concat (abbreviate-file-name home)
                                                        "\nTAB / click: fold or unfold - n: new agent here")))))

(defun xide-list--project-section (home active waiting)
  "Insert project HOME's section: its title, then its agents unless folded."
  (let ((folded (member home xide-list-folded))
        (roots (seq-filter (lambda (a) (and (equal (xide-agent-home a) home)
                                            (not (xide-agent-parent-agent a))))
                           xide--agents)))
    (xide-list--project-head home folded)
    (unless folded
      (if roots
          (xide-list--accordion roots active waiting)
        (insert "   " (xide-p "no agents  " 'faint) (xide-hint "n" "spawn one") "\n"))
      (insert (propertize "\n" 'face '(:height 0.6))))))

(defun xide-list--cockpit-render ()
  "Render the fleet like an accordion.
With several projects open, each has a section with its title; TAB on
a title folds the section to one line.  In a section (or the whole
fleet), top-level agents that wait for you (or whose subagents do) come
first, then the busy ones, then the rest by age.  The selected agent's
card and the cards that wait for you are open, with a row per subagent;
TAB opens or closes any other; the others are one line each."
  (let* ((looks (mapcar #'xide-agent-look xide--agents))
         (count (lambda (&rest which) (seq-count (lambda (look) (memq look which)) looks)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting)) (nh (funcall count 'offline 'held))
         (nd (- (length xide--agents) nw nq nh))
         (waiting (xide-list--waiting))
         (active (xide-active-agent))
         (homes (xide-list--homes))
         (line (lambda (sep &optional short)
                 (concat
                  (if (cdr homes) (concat (xide-p (format "%d projects" (length homes)) 'fg) sep) "")
                  (xide-p (format "%d running" nw) (if (> nw 0) (xide-sem 'busy) 'dim))
                  sep
                  (xide-p (format "%d waiting" nq) (if (> nq 0) (xide-sem 'attn) 'dim)
                          :weight (if (> nq 0) 'bold 'normal))
                  ;; (for the network, or a usage limit)
                  (if (> nh 0) (concat sep (xide-p (format "%d held" nh) (xide-sem 'attn))) "")
                  (if (and short (> nh 0)) "" (concat sep (xide-p (format "%d idle" nd) 'dim))))))
         (summary (funcall line (xide-p "  ·  " 'faint))))
    ;; tighter dots when the line would not fit, and then less of it
    (dolist (short '(nil t))
      (when (> (string-width summary) (1- (xide-ui-width)))
        (setq summary (funcall line (xide-p " · " 'faint) short))))
    (insert " " (truncate-string-to-width summary (1- (xide-ui-width)) nil nil "…")
            (propertize "\n" 'line-spacing 0.3))
    (when (seq-some (lambda (a) (not (memq a xide-list--seen-waiting))) waiting)
      (setq xide-render-scroll-top t))
    (setq xide-list--seen-waiting waiting)
    (cond
     ((cdr homes)
      (dolist (h homes)
        (insert "\n")
        (xide-list--project-section h active waiting)))
     ((null xide--agents)
      (insert "\n" (xide-p "   no agents in the fleet\n\n" 'dim)
              "   " (xide-hint "n" "spawn an agent") "\n"))
     (t (xide-list--accordion (seq-remove #'xide-agent-parent-agent xide--agents) active waiting)))
    (insert "\n " (apply #'xide-hints-fill (1- (xide-ui-width)) " "
                         (if xide-show-all-keys
                             '("↑/↓" "Navigate" "[ ]" "Project" "⏎" "Focus PTY" "TAB" "Open"
                               "n" "New" "A" "Subagent" "v" "Checks" "O" "Auto checks" "!" "Test" "F" "Report ⇡"
                               "G" "Worktree" "M" "Mission" "h" "Lead" "o" "Open project" "X" "Close project"
                               "S" "Stop" "T" "Continue" "Z" "Undo" "k" "Kill" "q" "Quit" "?" "Fewer keys")
                           (if (cdr homes)
                               '("⏎" "Focus" "TAB" "Open" "[ ]" "Project" "?" "Keys")
                             '("⏎" "Focus" "TAB" "Open" "?" "Keys"))))
            "\n")))

(declare-function xide-chat-refresh-composers "xide-chat")

(defun xide-toggle-key-hints ()
  "Show all key hints under the fleet and the input box, or only the everyday ones."
  (interactive)
  (setq xide-show-all-keys (not xide-show-all-keys))
  (xide-render-panel 'agents)
  (when (fboundp 'xide-chat-refresh-composers) (xide-chat-refresh-composers))
  (xide-flash (format "XIDE: %s key hints" (if xide-show-all-keys "all" "everyday"))))

(defvar xide-list--cursor)

(defun xide-list-toggle-card ()
  "Open or close the card of the agent at point (cockpit fleet).
The selected agent's card and those waiting for you stay open."
  (interactive)
  (if-let* ((home (xide-list--head-at-point)))
      (xide-list-toggle-project home)
  (let* ((a (or (xide-list--agent-at-point) (user-error "No agent on this line")))
         (r (or (xide-agent-parent-agent a) a)))
    (cond ((memq r xide-list--expanded)
           (setq xide-list--expanded (delq r xide-list--expanded)))
          ((xide-list--forced-open-p r (xide-active-agent) (xide-list--waiting))
           (message "The selected agent and those waiting for you stay open"))
          (t (push r xide-list--expanded)))
    (setq xide-list--cursor r)
    (xide-render-panel 'agents))))

(declare-function xide--save-state-later "xide")

(defun xide-list-toggle-project (home)
  "Fold or unfold project HOME's section of the fleet."
  (setq xide-list-folded (if (member home xide-list-folded)
                             (delete home xide-list-folded)
                           (append xide-list-folded (list home))))
  (setq xide-list--cursor home)
  (xide-render-panel 'agents)
  (xide--save-state-later))

(defun xide-list--render ()
  "Render the roster.  The logo stays on top; waiting agents come right below it."
  (if (xide-cockpit-p) (xide-list--cockpit-render) (xide-list--classic-render)))

(defun xide-list--classic-render ()
  "Render the classic roster: logo, status chips, grouped cards."
  (xide-ui-insert-logo)
  (let* ((looks (mapcar #'xide-agent-look xide--agents))
         (count (lambda (&rest which) (seq-count (lambda (look) (memq look which)) looks)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting)) (nh (funcall count 'offline 'held))
         (nd (- (length xide--agents) nw nq nh)))
    (insert " " (xide-chip (format "⚙ %d" nw) 'bg (if (> nw 0) 'amber 'faint))
            (if (> nh 0) (concat " " (xide-chip (format "◷ %d" nh) 'bg (xide-sem 'attn))) "")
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
  (insert "\n " (xide-keys "  " "n" "new" "⏎" "focus" "S" "stop" "k" "kill") "\n"))

;;;; Cursor: the whole card under point is highlighted

(defvar-local xide-list--cursor nil "Agent whose card holds the cursor.")
(defvar-local xide-list--cursor-ov nil "Overlay highlighting that card.")

(defun xide-list--card-bounds (agent)
  "(START . END) of AGENT's card (or row) in the current buffer, or nil.
AGENT may also be a project root: the bounds of its section's title."
  (let* ((prop (cond ((stringp agent) 'xide-head)
                     ((text-property-any (point-min) (point-max) 'xide-sub agent) 'xide-sub)
                     (t 'xide-agent)))
         (pos (text-property-any (point-min) (point-max) prop agent)))
    (when pos
      (cons pos (or (next-single-property-change pos prop) (point-max))))))

(defvar-local xide-list--cursor-bars nil
  "Overlays drawing the cursor's bar down the left of its card.")

(defun xide-list--highlight ()
  "Highlight the card of `xide-list--cursor' while the roster has focus.
On a terminal the card gets a tinted backdrop.  Drawn cards (see
`xide-ui-cards-p') keep their rounded shape: a bar runs down their left
side instead."
  (let ((b (and xide-list--cursor
                (eq (window-buffer (selected-window)) (current-buffer))
                (xide-list--card-bounds xide-list--cursor)))
        (gfx (xide-ui-cards-p)))
    (mapc #'delete-overlay xide-list--cursor-bars)
    (setq xide-list--cursor-bars nil)
    (if (not b)
        (when xide-list--cursor-ov (delete-overlay xide-list--cursor-ov))
      (unless (overlayp xide-list--cursor-ov)
        (setq xide-list--cursor-ov (make-overlay 1 1))
        (overlay-put xide-list--cursor-ov 'priority -50))
      (overlay-put xide-list--cursor-ov 'face
                   (unless gfx `(:background ,(xide-mix 'bg 'cyan 0.13) :extend t)))
      (move-overlay xide-list--cursor-ov (car b) (cdr b) (current-buffer))
      (when gfx
        (save-excursion
          (goto-char (car b))
          (while (< (point) (cdr b))
            (let ((o (make-overlay (point) (1+ (point)))))
              (overlay-put o 'display (xide-p "▐" 'cyan))
              (push o xide-list--cursor-bars))
            (forward-line 1)))))))

(defun xide-list--track-cursor ()
  "After a command: the card under point becomes the cursor."
  (setq xide-list--cursor (xide-list--thing-at-point))
  (xide-list--highlight))

(defun xide-list--restore-cursor ()
  "After a render: keep the cursor on its agent, even if cards moved."
  (when (and xide-list--cursor (not (equal (xide-list--thing-at-point) xide-list--cursor)))
    (when-let* ((b (xide-list--card-bounds xide-list--cursor)))
      (goto-char (car b))
      (dolist (w (get-buffer-window-list (current-buffer) nil t))
        (set-window-point w (car b)))))
  (xide-list--highlight))

(defun xide-list--selection-changed (_win)
  "Show the highlight only while the roster's window is selected."
  (xide-list--highlight))

(defun xide-list--agent-at (pos)
  "Agent shown at POS: a subagent's row inside a card, else the card's agent."
  (or (get-text-property pos 'xide-sub) (get-text-property pos 'xide-agent)))

(defun xide-list--agent-at-point ()
  "Agent on the current line."
  (or (xide-list--agent-at (point))
      (xide-list--agent-at (line-beginning-position))))

(defun xide-list--head-at-point ()
  "Project whose section title is on the current line, or nil."
  (or (get-text-property (point) 'xide-head)
      (get-text-property (line-beginning-position) 'xide-head)))

(defun xide-list--thing-at-point ()
  "Agent or project title (its root) on the current line."
  (or (xide-list--agent-at-point) (xide-list--head-at-point)))

(defun xide-list-project-at-point ()
  "Project of the section title or agent on the current line, or nil."
  (or (xide-list--head-at-point)
      (when-let* ((a (xide-list--agent-at-point))) (xide-agent-home a))))

(declare-function xide-focus-chat "xide")
(declare-function xide--read-refusal "xide")
(declare-function xide-deny "xide")
(declare-function xide-chat-answer "xide-chat")

(defun xide-list-select ()
  "Focus the agent at point.  In the cockpit, jump into its console."
  (interactive)
  (if-let* ((a (xide-list--agent-at-point)))
      (progn (xide-select-agent a)
             (when (and (xide-cockpit-p) (called-interactively-p 'any))
               (xide-focus-chat)))
    (if-let* ((home (xide-list--head-at-point)))
        (xide-list-toggle-project home)
      (message "No agent on this line"))))

(defun xide-list-mouse-select (event)
  "Focus the agent clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (if-let* ((a (xide-list--agent-at-point)))
      (xide-select-agent a)
    (when-let* ((home (xide-list--head-at-point))) (xide-list-toggle-project home))))

(defun xide-list--target ()
  (or (xide-list--agent-at-point) (xide-active-agent) (user-error "No agent selected")))

(defun xide-list-kill ()
  "Destroy the agent at point; on a mission's card, the whole mission."
  (interactive)
  (let ((a (xide-list--target)))
    (if (xide-agent-mission a) (xide-mission-delete a) (xide-kill-agent a))))

(defun xide-list-stop ()
  "Stop what the agent at point is doing: its turn, or else its checks."
  (interactive)
  (xide-stop (xide-list--target)))

(defun xide-list-resume ()
  "Let the agent at point carry on after it was stopped or failed.
On a mission: retry its failed items, continue its interrupted agents."
  (interactive)
  (xide-resume (xide-list--target)))

(defun xide-list-undo (&optional again)
  "Take back what the agent at point changed in its last turn.
AGAIN, a prefix argument: bring back what was taken back last."
  (interactive "P")
  (xide-undo (xide-list--target) again))

(defun xide-list-review (&optional last)
  "Show what the agent at point has changed, to review it.
LAST, a prefix argument: only what it changed in its last turn."
  (interactive "P")
  (xide-review (xide-list--target) (and last 'turn)))

(defun xide-list-merge (&optional ask)
  "Merge what the agent or mission at point has done into your branch.
ASK, a prefix argument: into which one."
  (interactive "P")
  (xide-merge (xide-list--target) (and ask 'ask)))

(defun xide-list-approve ()
  "Approve the pending action of the agent at point.
When it asks you questions: go on to the next one, or send your answers.
On a mission with a blocked or failed item and nothing to approve, mark
the item OK."
  (interactive)
  (let* ((a (xide-list--target)) (p (xide-mission-planner-of a)) (call (xide-agent-asking a)))
    (cond ((and p (not (xide-agent-pending-call a)) (xide-mission--stuck-item p))
           (call-interactively #'xide-mission-item-ok))
          ((not call) (xide-agent-approve a))
          ((and (plist-get call :choosing) (xide-agent-unanswered call))
           (plist-put call :choosing nil)
           (xide-agent--emit a 'question call))
          (t (xide-chat-answer a)))))

(defun xide-list-deny ()
  "Deny the pending action of the agent at point, or skip its question."
  (interactive)
  (apply #'xide-deny (xide--read-refusal (xide-list--target))))

(defun xide-list-choose (arg)
  "Choose the option of the number you typed, if the agent at point asks you.
Else the digit starts a numeric argument, with ARG as for `digit-argument'."
  (interactive "P")
  (let* ((a (xide-list--agent-at-point)) (call (and a (xide-agent-asking a))))
    (if call (xide-agent-choose a (xide-agent-number-typed call) call)
      (digit-argument arg))))

(defun xide-list-rename ()
  "Rename the agent at point."
  (interactive)
  (xide-rename-agent (xide-list--target)))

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
                  (eq (xide-list--agent-at (line-beginning-position 0)) found))
        (forward-line -1)))))

(defun xide-list--move-project (dir)
  "Go to the next (DIR 1) or previous (DIR -1) project title."
  (let ((start (point)) (here (xide-list--head-at-point)) found)
    (while (and (not found) (= 0 (forward-line dir)) (not (eobp)))
      (let ((h (xide-list--head-at-point)))
        (when (and h (not (equal h here))) (setq found h))))
    (if found
        (while (and (not (bobp)) (equal (get-text-property (line-beginning-position 0) 'xide-head) found))
          (forward-line -1))
      (goto-char start)
      (message "No more projects"))))

(defun xide-list-next-project ()
  "Next project's section." (interactive) (xide-list--move-project 1) (xide-list--track-cursor))
(defun xide-list-prev-project ()
  "Previous project's section." (interactive) (xide-list--move-project -1) (xide-list--track-cursor))

(defun xide-list-next ()
  "Next agent." (interactive) (xide-list--move 1) (xide-list--track-cursor))
(defun xide-list-prev ()
  "Previous agent." (interactive) (xide-list--move -1) (xide-list--track-cursor))

(provide 'xide-list)
;;; xide-list.el ends here
