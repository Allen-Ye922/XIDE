;;; xide-chat.el --- Chat console for the focused agent  -*- lexical-binding: t; -*-

;;; Commentary:
;; One buffer per agent: a read-only transcript followed by an editable
;; prompt (like a shell).  No boxes: every message carries a colored
;; accent bar through `line-prefix' / `wrap-prefix', so even soft-wrapped
;; lines keep their rail.  The header line is a row of chips: animated
;; status, agent, provider/model and mode (click to switch), token meter.
;; Streaming tokens are inserted directly at an output marker.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-provider)
(require 'xide-agent)
(require 'diff-mode)

(defvar xide-chat--buffers (make-hash-table :test #'eq :weakness 'key)
  "Agent -> chat buffer, so streaming never scans `buffer-list'.")

(defvar-local xide-chat--agent nil "Agent of this chat buffer.")
(defvar-local xide-chat--out nil "Marker where transcript text is inserted.")
(defvar-local xide-chat--input nil "Marker at the start of the prompt area.")
(defvar-local xide-chat--state nil "Current streaming block: nil, text, thinking or tool.")
(defvar-local xide-chat--history nil "Input history (newest first).")
(defvar-local xide-chat--history-pos -1)

(declare-function xide-toggle-git "xide")
(declare-function xide-spawn-subagent "xide-pipeline")
(declare-function xide-run-pipeline "xide-pipeline")
(declare-function xide-forward-report "xide-pipeline")
(declare-function xide-set-auto-pipeline "xide-pipeline")
(declare-function xide-pipeline-format "xide-pipeline")

(defun xide-chat--auto-chip (a)
  "Clickable chip of top-level agent A's automatic pipeline setting."
  (if (xide-agent-parent a) ""
    (let ((auto (xide-agent-auto-pipeline a)))
      (concat " "
              (propertize (xide-chip (concat "⛓ " (if auto (xide-pipeline-format auto) "auto off"))
                                     (if auto 'violet 'dim) 'bg-hi :weight 'normal)
                          'mouse-face 'mode-line-highlight
                          'help-echo "Pipeline run automatically after each change - click to choose (C-c C-o)"
                          'local-map (xide-ui-button-map #'xide-set-auto-pipeline))))))

(defvar xide-chat-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-c") #'xide-chat-send)
    (define-key m (kbd "C-c C-k") #'xide-chat-stop)
    (define-key m (kbd "C-c C-m") #'xide-switch-model)
    (define-key m (kbd "C-c C-t") #'xide-cycle-mode)
    (define-key m (kbd "C-c C-e") #'xide-cycle-effort)
    (define-key m (kbd "C-c C-y") #'xide-approve)
    (define-key m (kbd "C-c C-n") #'xide-deny)
    (define-key m (kbd "C-c C-a") #'xide-approve-always)
    ;; Bound directly: `visual-line-mode' remaps the usual commands first.
    (define-key m (kbd "C-a") #'xide-chat-beginning-of-line)
    (define-key m (kbd "<home>") #'xide-chat-beginning-of-line)
    (define-key m (kbd "M-p") #'xide-chat-previous-input)
    (define-key m (kbd "M-n") #'xide-chat-next-input)
    (define-key m (kbd "C-c C-z") #'xide-chat-fold)
    (define-key m (kbd "C-c C-s") #'xide-spawn-subagent)
    (define-key m (kbd "C-c C-p") #'xide-run-pipeline)
    (define-key m (kbd "C-c C-f") #'xide-forward-report)
    (define-key m (kbd "C-c C-o") #'xide-set-auto-pipeline)
    m)
  "Keymap of `xide-chat-mode'.")

(defconst xide-chat--font-lock
  `(("^```.*$" . '(:foreground ,(xide-c 'dim)))
    ("`[^`\n]+`" . '(:foreground ,(xide-c 'amber)))
    ("\\*\\*[^*\n]+\\*\\*" . '(:weight bold :foreground ,(xide-c 'fg)))
    ("^#+ .*$" . '(:foreground ,(xide-c 'magenta) :weight bold))))

(define-derived-mode xide-chat-mode text-mode "XIDE-Chat"
  "Chat with an XIDE agent.
\\{xide-chat-mode-map}"
  (xide-ui-setup-buffer)
  (setq-local font-lock-defaults '(xide-chat--font-lock t))
  (setq-local header-line-format '(:eval (xide-chat--header)))
  (setq-local mode-line-format nil)
  (setq-local word-wrap t)
  (setq-local truncate-lines nil)
  (visual-line-mode 1))

(declare-function xide-switch-model "xide")
(declare-function xide-cycle-mode "xide")
(declare-function xide-choose-mode "xide")
(declare-function xide-cycle-effort "xide")
(declare-function xide-choose-effort "xide")
(declare-function xide-approve "xide")
(declare-function xide-deny "xide")
(declare-function xide-approve-always "xide")

(declare-function xide-agent-place "xide")

(defun xide-chat--model-chip (a)
  "Clickable model chip of agent A."
  (propertize (xide-chip (let ((r (plist-get (xide-agent-cc a) :resolved)))
                           (format "%s ▸ %s%s" (xide-provider-name (xide-agent-provider a))
                                   (xide-model-label (xide-agent-model a))
                                   (if (and r (not (equal r (xide-agent-model a))))
                                       (format " ⇢ %s" (let ((l (xide-model-label r)))
                                                         (if (equal l r) (string-remove-prefix "claude-" r) l)))
                                     "")))
                         'violet 'bg-hi :weight 'normal)
              'mouse-face 'mode-line-highlight
              'help-echo (format "%s - click to switch (C-c C-m)" (xide-agent-model a))
              'local-map (xide-ui-button-map #'xide-switch-model)))

(defun xide-chat--mode-chip (a)
  "Clickable mode chip of agent A."
  (propertize (xide-chip (upcase (symbol-name (xide-agent-mode a)))
                         (xide-mode-color (xide-agent-mode a))
                         'bg-hi)
              'mouse-face 'mode-line-highlight
              'help-echo (format "%s - click to choose (C-c C-t cycles)"
                                 (alist-get (xide-agent-mode a) xide-modes))
              'local-map (xide-ui-button-map #'xide-choose-mode)))

(defun xide-chat--effort-chip (a)
  "Clickable effort chip of agent A."
  (let* ((e (xide-agent-effective-effort a))
         (none (null (xide-model-efforts (xide-agent-model a)))))
    (propertize (xide-chip (format "⚡%s" (cond (none "—") (e (symbol-name e)) (t "auto")))
                           (pcase e ('max 'red) ('xhigh 'magenta) ('high 'amber)
                                  ('medium 'lime) ('low 'cyan) (_ 'dim))
                           'bg-hi :weight 'normal)
                'mouse-face 'mode-line-highlight
                'help-echo (if none
                               (format "%s has no effort setting"
                                       (xide-model-label (xide-agent-model a)))
                             (format "Effort: %s - click to choose (C-c C-e cycles)"
                                     (alist-get e xide-efforts)))
                'local-map (xide-ui-button-map #'xide-choose-effort))))

(defun xide-chat--cockpit-header (a)
  "Cockpit header of the console of agent A:
◉ PTY // name [RUNNING] │ git:(branch) │ model mode effort … tokens."
  (let* ((st (xide-agent-status a))
         (col (pcase st ('working 'cyan) ('waiting (xide-pulse 'red 'magenta 12))
                     ('error 'red) ('done 'lime) (_ 'dim)))
         (label (pcase st ('working "RUNNING") ('waiting "WAITING") ('error "ERROR")
                       ('done "DONE") ('stopped "STOPPED") (_ "IDLE")))
         (br (cdr (xide-agent-place a)))
         (sep (xide-p " │ " 'edge)))
    (concat
     " " (xide-p "◉" col :weight 'bold) " "
     (xide-p "PTY // " 'cyan :weight 'bold)
     (xide-p (xide-agent-name a) 'fg :weight 'bold) " "
     (xide-p (concat "[" (if (eq st 'working) (concat (xide-spinner-char) " ") "") label "]")
             col :weight 'bold)
     (if (string-empty-p (or br "")) ""
       (concat sep (propertize (concat (xide-p "git:(" 'dim) (xide-p br 'lime) (xide-p ")" 'dim))
                               'mouse-face 'mode-line-highlight
                               'help-echo "mouse-1: show / hide the worktree panel (C-c a g)"
                               'local-map (xide-ui-button-map #'xide-toggle-git))))
     sep
     (xide-chat--model-chip a) " " (xide-chat--mode-chip a) " " (xide-chat--effort-chip a)
     (xide-chat--auto-chip a)
     (let ((usage (concat (xide-p (format "%s↑ %s↓" (xide-format-tokens (xide-agent-tokens-in a))
                                          (xide-format-tokens (xide-agent-tokens-out a)))
                                  'dim)
                          (if (> (xide-agent-cost a) 0)
                              (xide-p (format " $%.3f" (xide-agent-cost a)) 'lime)
                            ""))))
       (concat (xide-align (+ 2 (string-width usage)) t) usage)))))

(defun xide-chat--header ()
  "Header line chips for the buffer's agent."
  (let ((a xide-chat--agent))
    (cond
     ((not a) " XIDE")
     ((xide-cockpit-p) (xide-ui-focus-bar (xide-chat--cockpit-header a) 'cyan))
     (t
      (let* ((st (xide-agent-status a))
             (col (xide-status-color st)))
        (xide-ui-focus-bar
         (xide-chat--clickable-header
         (concat
         " "
         (propertize
          (concat
           (xide-p (if (xide-panel-folded-p 'chat) "▸" "▾") 'cyan :weight 'bold) " "
           (xide-chip (concat (if (eq st 'working) (xide-spinner-char) (xide-status-icon st))
                              " " (xide-status-label st))
                      'bg (if (eq st 'waiting) (xide-pulse 'magenta 'red 12) col))
           " "
           (xide-p (xide-agent-name a) 'cyan :weight 'bold))
          'local-map xide-ui-header-map 'help-echo "mouse-1: fold / unfold the chat")
         "  " (xide-chat--model-chip a)
         " " (xide-chat--mode-chip a)
         " " (xide-chat--effort-chip a)
         (xide-chat--auto-chip a)
         (xide-align 26 t)
         (xide-p (format "%s↑ %s↓" (xide-format-tokens (xide-agent-tokens-in a))
                         (xide-format-tokens (xide-agent-tokens-out a)))
                 'dim)
         (if (> (xide-agent-cost a) 0) (xide-p (format "  $%.3f" (xide-agent-cost a)) 'lime) "")
         ;; Trailing filler so the click target reaches the right edge.
         (xide-align 0 t)))
         'cyan))))))

(defun xide-chat--clickable-header (s)
  "Make every part of header S fold/unfold the chat on click.
Segments that already carry their own map (model and mode chips) keep it."
  (let ((i 0) (n (length s)))
    (while (< i n)
      (let ((j (next-single-property-change i 'local-map s n)))
        (unless (get-text-property i 'local-map s)
          (add-text-properties i j (list 'local-map xide-ui-header-map
                                         'help-echo "mouse-1: fold / unfold the chat")
                               s))
        (setq i j))))
  s)

;;;; Buffer

(defun xide-chat--find (agent)
  "Existing live chat buffer of AGENT."
  (let ((b (gethash agent xide-chat--buffers)))
    (and (buffer-live-p b) b)))

(defun xide-chat-buffer (agent)
  "Chat buffer of AGENT, created (and rebuilt from history) on demand."
  (or (xide-chat--find agent)
      (with-current-buffer (generate-new-buffer (format "*xide: %s*" (xide-agent-name agent)))
        (xide-chat-mode)
        (setq xide-chat--agent agent)
        (puthash agent (current-buffer) xide-chat--buffers)
        (let ((inhibit-read-only t))
          (if (xide-cockpit-p)
              (insert "\n " (xide-grad "◉ PTY SESSION" 'magenta 'cyan :weight 'bold) " "
                      (xide-p "// " 'faint) (xide-p (xide-agent-name agent) 'fg :weight 'bold) "  "
                      (xide-p (xide-chat--short-dir (xide-agent-root agent)) 'dim) "\n")
            (insert "\n " (xide-grad "◢◤ SESSION" 'cyan 'magenta :weight 'bold) " "
                    (xide-p (xide-agent-name agent) 'fg :weight 'bold) "  "
                    (xide-p (abbreviate-file-name (xide-agent-root agent)) 'dim) "\n"))
          (setq xide-chat--out (point-marker))
          (if (xide-cockpit-p)
              (insert "\n" (xide-p (make-string 64 ?─) 'edge) "\n "
                      (xide-hints "C-c C-c" "Send" "C-c C-k" "Abort" "M-p" "History"
                                  "C-c C-z" "Fleet")
                      "\n" (xide-p "claude" 'lime :weight 'bold) (xide-p " > " 'magenta :weight 'bold))
            (insert "\n" (xide-grad (make-string 48 ?━) 'magenta 'bg) "\n"
                    (xide-p " ⟨C-c C-c⟩ transmit  ⟨C-c C-k⟩ abort  ⟨M-p⟩ history" 'faint) "\n"
                    (xide-p "❯ " 'magenta :weight 'bold)))
          ;; Only now let the marker advance, so it stays above the prompt.
          (set-marker-insertion-type xide-chat--out t)
          (add-text-properties (point-min) (point) '(read-only t front-sticky (read-only)))
          (put-text-property (1- (point)) (point) 'rear-nonsticky t)
          (setq xide-chat--input (point-marker)))
        (xide-chat--replay agent)
        (goto-char (point-max))
        (current-buffer))))

(defmacro xide-chat--at-out (agent &rest body)
  "Run BODY in AGENT's chat buffer with point at the output marker."
  (declare (indent 1))
  `(when-let* ((buf (xide-chat--find ,agent)))
     (with-current-buffer buf
       (let ((inhibit-read-only t))
         (save-excursion
           (goto-char xide-chat--out)
           (let ((start (point)))
             ,@body
             (add-text-properties start (point) '(read-only t front-sticky (read-only)))))))))

;;;; Rails and blocks

(defun xide-chat--rail (glyph color)
  "A rail prefix string: GLYPH in COLOR."
  (xide-p glyph color :weight 'bold))

(defun xide-chat--put (agent text rail)
  "Insert TEXT into AGENT's transcript on RAIL (a prefix string or nil)."
  (xide-chat--at-out agent
    (insert (if rail
                (propertize text 'line-prefix rail 'wrap-prefix rail)
              text))))

(defun xide-chat--bol (agent)
  "Make sure AGENT's transcript ends at a line start."
  (xide-chat--at-out agent
    (unless (bolp) (insert "\n"))))

(defun xide-chat--user-rail () (xide-chat--rail "▌ " 'blue))
(defun xide-chat--ai-rail ()
  (if (xide-cockpit-p) "  " (xide-chat--rail "▎ " (xide-mix 'cyan 'bg 0.35))))

(defun xide-chat--tool-prefix ()
  "What goes before a tool line in the transcript."
  (if (xide-cockpit-p) (xide-p "  ↳ " 'faint) "  "))
(defun xide-chat--warn-rail () (xide-chat--rail "┃ " 'magenta))

(defun xide-chat--tool-style (name)
  "(VERB . COLOR) for tool NAME."
  (pcase name
    ("read_file" '("READ" . cyan)) ("list_files" '("LIST" . cyan))
    ("grep" '("GREP" . cyan)) ("edit_file" '("EDIT" . amber))
    ("write_file" '("WRITE" . amber)) ("run_shell" '("SHELL" . violet))
    ("ask_user" '("ASK" . magenta))
    ("TodoWrite" '("TODO" . violet)) ("TaskCreate" '("TASK+" . violet))
    ((or "TaskUpdate" "TaskList" "TaskGet") '("TASK" . violet))
    (_ (cons (upcase (or name "?")) 'dim))))

(defun xide-chat--tool-line (call)
  "Propertized one-line rendering of tool CALL."
  (let* ((in (plist-get call :input))
         (style (xide-chat--tool-style (plist-get call :name)))
         (target (pcase (plist-get call :name)
                   ((or "read_file" "edit_file" "write_file") (alist-get 'path in))
                   ("list_files" (or (alist-get 'path in) "."))
                   ("grep" (format "/%s/ %s" (alist-get 'pattern in) (or (alist-get 'path in) "")))
                   ("run_shell" (concat "$ " (alist-get 'command in)))
                   ("ask_user" (alist-get 'question in))
                   ("TodoWrite"
                    (let ((ts (append (alist-get 'todos in) nil)))
                      (format "%d tasks, %d done" (length ts)
                              (seq-count (lambda (x) (equal (alist-get 'status x) "completed")) ts))))
                   ("TaskCreate" (or (alist-get 'subject in) (alist-get 'description in)))
                   ("TaskUpdate" (format "#%s%s" (alist-get 'taskId in)
                                         (if (alist-get 'status in)
                                             (concat " → " (alist-get 'status in)) "")))
                   (_ (xide-truncate (if (consp in)
                                         (mapconcat (lambda (kv) (format "%s" (cdr kv))) in " ")
                                       (format "%s" in))
                                     70))))
         (purpose (alist-get 'purpose in)))
    (concat (if (xide-cockpit-p) "" (xide-p "⟫ " (cdr style)))
            (xide-p (format "%-5s" (car style)) (cdr style) :weight 'bold)
            " " (xide-p (or target "") 'fg)
            (if (and purpose (member (plist-get call :name) '("edit_file" "write_file")))
                (xide-p (concat "  #" purpose) 'magenta)
              ""))))

(defun xide-chat--diff-preview (call rail)
  "Short preview of the change CALL would make, on RAIL."
  (let ((in (plist-get call :input))
        (clip (lambda (s n)
                (let ((ls (split-string (or s "") "\n")))
                  (if (> (length ls) n)
                      (append (seq-take ls n) (list (format "… %d lines" (length ls))))
                    ls))))
        (line (lambda (sign l color)
                (propertize (concat (xide-p sign color :weight 'bold) " " (xide-p l color) "\n")
                            'line-prefix rail 'wrap-prefix rail))))
    (pcase (plist-get call :name)
      ("edit_file"
       (concat (mapconcat (lambda (l) (funcall line "−" l 'red))
                          (funcall clip (alist-get 'old_string in) 15) "")
               (mapconcat (lambda (l) (funcall line "+" l 'lime))
                          (funcall clip (alist-get 'new_string in) 25) "")))
      ("write_file"
       (mapconcat (lambda (l) (funcall line "+" l 'lime)) (funcall clip (alist-get 'content in) 20) ""))
      ("run_shell"
       (propertize (concat (xide-p (concat "why: " (or (alist-get 'purpose in) "")) 'dim) "\n")
                   'line-prefix rail 'wrap-prefix rail))
      (_ ""))))

(defun xide-chat--button (label fg bg action help)
  "Insert a chip button LABEL running ACTION."
  (insert-text-button (concat " " label " ")
                      'action (lambda (_) (funcall action))
                      'follow-link t 'help-echo help
                      'face `(:foreground ,(xide-c fg) :background ,(xide-c bg) :weight bold))
  (insert " "))

(defun xide-chat--show-approval (agent call)
  "Show the approval card for CALL of AGENT."
  (xide-chat--bol agent)
  (let ((rail (xide-chat--warn-rail)))
    (xide-chat--at-out agent
      (insert "\n")
      (insert (propertize (concat (xide-p "▲ APPROVAL REQUIRED" 'magenta :weight 'bold) "\n")
                          'line-prefix rail))
      (insert (propertize (concat (xide-chat--tool-line call) "\n") 'line-prefix rail 'wrap-prefix rail))
      (insert (xide-chat--diff-preview call rail))
      (let ((s (point)))
        (xide-chat--button "y APPROVE" 'bg 'lime (lambda () (xide-agent-approve agent))
                           "Run it (C-c C-y)")
        (xide-chat--button "a ALWAYS" 'bg 'cyan (lambda () (xide-agent-approve agent t))
                           "Never ask again for this tool in this agent (C-c C-a)")
        (xide-chat--button "n DENY" 'bg 'red (lambda () (xide-agent-deny agent))
                           "Refuse (C-c C-n) - or just type new instructions")
        (put-text-property s (point) 'line-prefix rail))
      (insert "\n"))))

(defun xide-chat--usage-line (result)
  "Right-aligned usage summary of RESULT."
  (let ((u (plist-get result :usage)))
    (when (and u (> (+ (plist-get u :in) (plist-get u :out)) 0))
      (concat (xide-align 2)
              (xide-p (format "%s↑ %s↓" (xide-format-tokens (+ (plist-get u :in) (plist-get u :cache-read)))
                              (xide-format-tokens (plist-get u :out)))
                      'faint)
              (if (plist-get result :cost) (xide-p (format "  $%.4f" (plist-get result :cost)) 'faint) "")
              "\n"))))

(defun xide-chat--user-block (agent text)
  (if (xide-cockpit-p)
      (xide-chat--shell-block agent text)
    (xide-chat--user-block-1 agent text)))

(defun xide-chat--short-dir (dir)
  "DIR as a shell prompt shows it: ~/a/b, or …/parent/name when long."
  (let* ((d (abbreviate-file-name (directory-file-name dir)))
         (parts (split-string d "/")))
    (if (<= (length d) 32) d
      (concat "…/" (string-join (last parts 2) "/")))))

(defun xide-chat--shell-block (agent text)
  "Cockpit: the user's prompt as a shell command line ~/dir $ claude \"TEXT\"."
  (let ((rail "  "))
    (xide-chat--put agent "\n" nil)
    (xide-chat--put agent
                    (concat (xide-p (xide-chat--short-dir (xide-agent-root agent)) 'blue :weight 'bold)
                            (xide-p " $ " 'magenta :weight 'bold)
                            (xide-p "claude " 'lime :weight 'bold)
                            (propertize (xide-p (concat "\"" text "\"") 'fg)
                                        'line-prefix rail 'wrap-prefix rail)
                            (xide-align 9 t) (xide-p (format-time-string "%H:%M:%S") 'faint)
                            "\n")
                    nil)))

(defun xide-chat--user-block-1 (agent text)
  (let ((rail (xide-chat--user-rail)))
    (xide-chat--put agent "\n" nil)
    (xide-chat--put agent (concat (xide-p "❯ YOU" 'blue :weight 'bold)
                                  (xide-align 8 t) (xide-p (format-time-string "%H:%M:%S") 'faint)
                                  "\n")
                    rail)
    (xide-chat--put agent (concat (xide-p text 'fg) "\n") rail)))

(defun xide-chat--ai-header (agent)
  (if (xide-cockpit-p)
      (xide-chat--put agent "\n" nil)
    (xide-chat--ai-header-1 agent)))

(defun xide-chat--bullet (agent)
  "Cockpit: start an assistant paragraph with a bullet."
  (when (xide-cockpit-p)
    (xide-chat--put agent (xide-p "• " 'cyan :weight 'bold) (xide-chat--ai-rail))))

(defun xide-chat--ai-header-1 (agent)
  (xide-chat--put agent "\n" nil)
  (xide-chat--put agent (concat (xide-p "◢ " 'cyan) (xide-p (upcase (xide-agent-model agent)) 'cyan :weight 'bold)
                                "\n")
                  (xide-chat--ai-rail)))

(defun xide-chat--render-message (agent m)
  "Insert neutral message M of AGENT (used to rebuild transcripts)."
  (pcase (plist-get m :role)
    ('user (xide-chat--user-block agent (plist-get m :text)))
    ('assistant
     (xide-chat--ai-header agent)
     (let ((tx (plist-get m :text)))
       (unless (string-empty-p (or tx ""))
         (xide-chat--bullet agent)
         (xide-chat--put agent (concat tx "\n") (xide-chat--ai-rail))))
     (dolist (c (plist-get m :calls))
       (xide-chat--put agent (concat (xide-chat--tool-prefix) (xide-chat--tool-line c) "\n") nil)))
    ('tool
     (dolist (r (plist-get m :results))
       (when (plist-get r :error)
         (xide-chat--put agent (concat "    " (xide-p (concat "✗ " (xide-truncate (plist-get r :content) 120))
                                                     'red)
                                       "\n")
                         nil))))))

(defun xide-chat--replay (agent)
  "Rebuild AGENT's transcript from its history."
  (dolist (m (xide-agent-messages agent))
    (xide-chat--render-message agent m))
  (when-let* ((call (xide-agent-pending-call agent)))
    (xide-chat--show-approval agent call)))

;;;; Events

(defun xide-chat--on-event (agent event &rest args)
  "Render AGENT EVENT with ARGS into its chat buffer."
  (when (xide-chat--find agent)
    (pcase event
      ('user (xide-chat--bol agent) (xide-chat--user-block agent (car args)))
      ('assistant-start (xide-chat--set-state agent nil))
      ('thinking
       (unless (eq (xide-chat--get-state agent) 'thinking)
         (xide-chat--bol agent)
         (unless (xide-chat--get-state agent) (xide-chat--ai-header agent))
         (xide-chat--put agent (concat (xide-p "⣿ thinking…" 'violet :slant 'italic) "\n")
                         (xide-chat--ai-rail))
         (xide-chat--set-state agent 'thinking)))
      ('text
       (unless (eq (xide-chat--get-state agent) 'text)
         (xide-chat--bol agent)
         (unless (eq (xide-chat--get-state agent) 'thinking) (xide-chat--ai-header agent))
         (xide-chat--bullet agent)
         (xide-chat--set-state agent 'text))
       (xide-chat--put agent (car args) (xide-chat--ai-rail)))
      ('tool-start
       (unless (xide-chat--get-state agent) (xide-chat--ai-header agent))
       (xide-chat--set-state agent 'tool))
      ('assistant-end
       (xide-chat--bol agent)
       (when-let* ((line (xide-chat--usage-line (car args))))
         (xide-chat--put agent line nil)))
      ('tool-call
       (xide-chat--bol agent)
       (xide-chat--put agent (concat (xide-chat--tool-prefix) (xide-chat--tool-line (car args)) "\n")
                       nil))
      ('tool-result
       (let ((content (nth 1 args)) (errorp (nth 2 args)) (call (car args)))
         (cond
          (errorp (xide-chat--put agent (concat "    " (xide-p (concat "✗ " (xide-truncate content 200)) 'red) "\n")
                                  nil))
          ((equal (plist-get call :name) "run_shell")
           (let ((rail (xide-p "    │ " 'faint)))
             (xide-chat--put agent (concat (xide-p (string-join (last (split-string content "\n") 8) "\n") 'dim)
                                           "\n")
                             rail)))
          ((member (plist-get call :name) '("edit_file" "write_file"))
           (xide-chat--put agent (concat "    " (xide-p (if (xide-cockpit-p) "✔ " "✓ ") 'lime :weight 'bold)
                                         (xide-p content 'dim) "\n")
                           nil)))))
      ('approval (xide-chat--show-approval agent (car args)))
      ('info (xide-chat--bol agent)
             (xide-chat--put agent
                             (if (xide-cockpit-p)
                                 (concat "  " (xide-p "[INFO]" 'cyan :weight 'bold) " "
                                         (xide-p (car args) 'dim) "\n")
                               (concat "  " (xide-p (concat "· " (car args)) 'dim) "\n"))
                             nil))
      ('error (xide-chat--bol agent)
              (xide-chat--put agent
                              (if (xide-cockpit-p)
                                  (concat "  " (xide-p "[ERROR]" 'red :weight 'bold) " "
                                          (xide-p (car args) 'red) "\n")
                                (concat "  " (xide-chip "ERROR" 'bg 'red) " "
                                        (xide-p (car args) 'red) "\n"))
                              nil))
      ('status
       (with-current-buffer (xide-chat--find agent) (force-mode-line-update)))
      ('destroyed (kill-buffer (xide-chat--find agent))))))

(defun xide-chat--get-state (agent)
  (when-let* ((b (xide-chat--find agent))) (buffer-local-value 'xide-chat--state b)))

(defun xide-chat--set-state (agent st)
  (when-let* ((b (xide-chat--find agent)))
    (with-current-buffer b (setq xide-chat--state st))))

(add-hook 'xide-agent-event-functions #'xide-chat--on-event)

(defun xide-chat--animate ()
  "Refresh header lines of visible chats whose agent is busy."
  (dolist (w (window-list nil 'no-mini))
    (let ((a (buffer-local-value 'xide-chat--agent (window-buffer w))))
      (when (and a (memq (xide-agent-status a) '(working waiting)))
        (with-current-buffer (window-buffer w) (force-mode-line-update))))))

(add-hook 'xide-ui-animate-hook #'xide-chat--animate)

;;;; Input

(defun xide-chat--input-text ()
  "Current prompt text."
  (string-trim (buffer-substring-no-properties xide-chat--input (point-max))))

(defun xide-chat-beginning-of-line (&optional n)
  "Move to the start of the line, or of the input after the prompt.
On the prompt line (\"claude > \") stop where your input starts, never
before the prompt.  N as in `move-beginning-of-line'."
  (interactive "^p")
  (let ((input (and xide-chat--input (marker-position xide-chat--input)))
        (start (point)))
    (if (bound-and-true-p visual-line-mode)
        (beginning-of-visual-line n)
      (move-beginning-of-line n))
    ;; Crossing the input start backwards from inside the input means we
    ;; went onto the prompt: stop right after it.
    (when (and input (< (point) input) (>= start input))
      (goto-char input))))

(defun xide-chat-send ()
  "Transmit the prompt to the agent."
  (interactive)
  (unless xide-chat--agent (user-error "Not an XIDE chat buffer"))
  (let ((text (xide-chat--input-text)))
    (when (string-empty-p text) (user-error "Empty prompt"))
    (push text xide-chat--history)
    (setq xide-chat--history-pos -1)
    (let ((inhibit-read-only t)) (delete-region xide-chat--input (point-max)))
    (xide-agent-send xide-chat--agent text)))

(declare-function xide-toggle-fold "xide")

(defun xide-chat-fold ()
  "Fold/unfold the chat panel."
  (interactive)
  (xide-toggle-fold 'chat))

(defun xide-chat-stop ()
  "Abort the agent of this buffer."
  (interactive)
  (xide-agent-stop xide-chat--agent))

(defun xide-chat--recall (delta)
  (let ((n (+ xide-chat--history-pos delta)))
    (when (and (>= n 0) (< n (length xide-chat--history)))
      (setq xide-chat--history-pos n)
      (let ((inhibit-read-only t))
        (delete-region xide-chat--input (point-max))
        (goto-char (point-max))
        (insert (nth n xide-chat--history))))))

(defun xide-chat-previous-input () "Previous prompt." (interactive) (xide-chat--recall 1))
(defun xide-chat-next-input () "Next prompt." (interactive) (xide-chat--recall -1))

(provide 'xide-chat)
;;; xide-chat.el ends here
