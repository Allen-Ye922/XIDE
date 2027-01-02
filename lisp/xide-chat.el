;;; xide-chat.el --- Chat console for the focused agent  -*- lexical-binding: t; -*-

;;; Commentary:
;; Two buffers per agent: a read-only transcript, and the input box docked
;; under its window.  No boxes: every message carries a colored
;; accent bar through `line-prefix' / `wrap-prefix', so even soft-wrapped
;; lines keep their rail.  The header line is a row of chips: animated
;; status, agent, provider/model and mode (click to switch), token meter.
;; Streaming tokens are inserted directly at an output marker.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-provider)
(require 'xide-agent)

(defvar xide-chat--buffers (make-hash-table :test #'eq :weakness 'key)
  "Agent -> chat buffer, so streaming never scans `buffer-list'.")

(defvar xide-chat--inputs (make-hash-table :test #'eq :weakness 'key)
  "Agent -> its input buffer.")

(defvar-local xide-chat--agent nil "Agent of this chat buffer.")
(defvar-local xide-chat--out nil "Marker where transcript text is inserted.")
(defvar-local xide-chat--input nil "Input box: marker where the typed text starts.")
(defvar-local xide-chat--state nil "Current streaming block: nil, text, thinking or tool.")
(defvar-local xide-chat--history nil "Input history (newest first).")
(defvar-local xide-chat--history-pos -1)
(defvar-local xide-chat--unsent nil "What you were writing when you went back in the history.")
(defvar-local xide-chat--top-ov nil "Input box: overlay with the card's top edge.")
(defvar-local xide-chat--text-ov nil "Input box: overlay over what you typed, for the indent of its lines.")
(defvar-local xide-chat--bottom-ov nil "Input box: overlay with placeholder, key hints, bottom edge.")
(defvar-local xide-chat--other-ovs nil "Input box: such edges for its other windows, when several show it.")
(defvar-local xide-chat--card-ov nil "Input box: overlay that paints the card.")
(defvar-local xide-chat--composer-timer nil "Pending refresh of the input box.")
(defvar-local xide-chat--box-heights nil
  "Input box: (WINDOW . HEIGHT) of its text in those it was drawn for, in pixels.")
(defvar-local xide-chat--box-room nil "Input box: (WINDOW . ROOM) of those it was drawn for (see `xide-chat--room').")
(defvar-local xide-chat--box-offers nil
  "Input box: what the key it was drawn with does (see `xide-chat--offers').")
(defvar-local xide-chat--last nil
  "Kind of the last block: user, prose, tool, note, approval or footer.")
(defvar-local xide-chat--transient nil "(BEG END GLYPH) markers of the transient line, or nil.")
(defvar-local xide-chat--pretty nil "Marker: prose before it has been styled.")
(defvar-local xide-chat--fence nil "Non-nil inside a fenced code block of the prose.")
(defvar-local xide-chat--table nil "Starts of the rows of the table being read, newest first.")
(defvar-local xide-chat--group nil "Last line of merged calls: (VERB BEG END TARGETS), or nil.")
(defvar-local xide-chat--calls nil
  "Tool call id -> (MARKER . CALL), until its result is in.
MARKER is at the end of the call's line.")
(defvar-local xide-chat--card nil
  "The approval that waits for you: (CALL BEG END OVERLAY...), or nil.
Its card is from BEG to END; the overlays set it off.")
(defvar-local xide-chat--asking nil
  "The call whose questions stand at the end of the transcript, or nil.
Their card comes after `xide-chat--out': what else is said meanwhile
goes above it.  So does the card of a plan, see `xide-chat--asks'.")
(defvar-local xide-chat--plan-beg nil "Marker: where the last plan handed in starts.")
(defvar-local xide-chat--turn nil "Stats of the open turn: plist, or nil between turns.")
(defvar-local xide-chat--undo-at nil
  "(TURN . MARKER): where the line under TURN is to offer to take it back, or nil.
TURN is one of `xide-agent-turns': git has yet to see what it changed.")
(defvar-local xide-chat--prose-beg nil "Marker: where the text of the open prose block starts.")
(defvar-local xide-chat--fold nil "Overlay folding the open prose block, while it streams.")


(declare-function xide-toggle-git "xide")
(declare-function xide-spawn-subagent "xide-pipeline")
(declare-function xide-run-pipeline "xide-pipeline")
(declare-function xide-forward-report "xide-pipeline")
(declare-function xide-set-auto-pipeline "xide-pipeline")
(declare-function xide-pipeline-format "xide-pipeline")
(declare-function xide-pipeline-auto "xide-pipeline")
(declare-function xide-pipeline--checks-p "xide-pipeline")
(declare-function xide-check-command "xide-pipeline")
(declare-function xide-check-running-p "xide-pipeline")
(declare-function xide-check "xide-check")
(defvar xide-checks)

(defun xide-chat--auto-chip (a)
  "Clickable chip of agent A's automatic pipeline setting; nil for a subagent."
  (unless (xide-agent-parent a)
    (let ((auto (xide-pipeline-auto a)))
      (propertize (xide-tag (concat "⛓ " (if auto (xide-pipeline-format auto) "auto off"))
                            (if auto 'violet 'dim))
                  'mouse-face 'mode-line-highlight
                  'help-echo "Pipeline run automatically after each change - click to choose (C-c C-o)"
                  'local-map (xide-ui-button-map #'xide-set-auto-pipeline)))))

(defvar xide-chat-common-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-c") #'xide-chat-send)
    ;; one chord; RET stays a newline (a terminal may not tell C-RET from RET)
    (define-key m (kbd "C-<return>") #'xide-chat-send)
    (define-key m (kbd "C-c ?") #'xide-toggle-key-hints)
    (define-key m (kbd "C-c C-k") #'xide-chat-stop)
    (define-key m (kbd "C-c C-r") #'xide-chat-resume)
    (define-key m (kbd "C-c C-u") #'xide-chat-undo)
    (define-key m (kbd "C-c C-d") #'xide-chat-review)
    (define-key m (kbd "C-c C-m") #'xide-switch-model)
    (define-key m (kbd "C-c C-t") #'xide-cycle-mode)
    (define-key m (kbd "C-c C-e") #'xide-cycle-effort)
    (define-key m (kbd "C-c C-y") #'xide-approve)
    (define-key m (kbd "C-c C-n") #'xide-deny)
    (define-key m (kbd "C-c C-a") #'xide-approve-always)
    ;; an option of the question on the screen, by its number
    (dotimes (i 9) (define-key m (kbd (format "C-c %d" (1+ i))) #'xide-chat-choose))
    ;; Bound directly: `visual-line-mode' remaps the usual commands first.
    (define-key m (kbd "C-a") #'xide-chat-beginning-of-line)
    (define-key m (kbd "<home>") #'xide-chat-beginning-of-line)
    (define-key m (kbd "M-p") #'xide-chat-previous-input)
    (define-key m (kbd "M-n") #'xide-chat-next-input)
    (define-key m (kbd "C-c C-z") #'xide-chat-fold)
    (define-key m (kbd "C-c C-s") #'xide-spawn-subagent)
    (define-key m (kbd "C-c C-b") #'xide-btw)
    (define-key m (kbd "C-c C-p") #'xide-run-pipeline)
    (define-key m (kbd "C-c C-f") #'xide-forward-report)
    (define-key m (kbd "C-c C-o") #'xide-set-auto-pipeline)
    (define-key m (kbd "C-c C-v") #'xide-check)
    m)
  "Keys of both the chat's transcript and its input box.")

(defvar xide-chat-mode-map
  (let ((m (make-sparse-keymap)))
    (set-keymap-parent m xide-chat-common-map)
    ;; typing in the transcript goes to the input box
    (define-key m [remap self-insert-command] #'xide-chat-type-in-input)
    (define-key m (kbd "RET") #'xide-chat-goto-input)
    (define-key m (kbd "TAB") #'xide-chat-toggle-long)
    (define-key m (kbd "<tab>") #'xide-chat-toggle-long)
    (define-key m [remap scroll-up-command] #'xide-chat-scroll-up)
    (define-key m [remap mouse-drag-region] #'xide-chat-press)
    m)
  "Keymap of `xide-chat-mode' (the transcript).")

(defvar mwheel-scroll-up-function)
(defvar mwheel-scroll-down-function)

(define-derived-mode xide-chat-mode fundamental-mode "XIDE-Chat"
  "Chat with an XIDE agent.
\\{xide-chat-mode-map}"
  ;; words as in prose, but no `text-mode': a spell checker or a ruler that
  ;; you turn on for the texts you write would go over all that comes in
  :syntax-table text-mode-syntax-table
  (xide-ui-setup-buffer 'main)
  (setq-local filter-buffer-substring-function #'xide-chat--copied)
  ;; a transcript is never edited: undo would only keep a copy of what
  ;; streams in and of every restyling
  (setq buffer-read-only t)
  (buffer-disable-undo)
  ;; The transcript is styled as it arrives (`xide-chat--prettify'): font
  ;; lock must not strip those faces when it fontifies.
  (setq-local font-lock-defaults '(nil t))
  (setq-local font-lock-unfontify-region-function #'ignore)
  (xide-ui-title-bar '(:eval (xide-chat--header)))
  (setq-local mode-line-format (xide-ui-mode-line))
  ;; following the output scrolls line by line, never by half a window
  (setq-local scroll-conservatively 101)
  ;; a window that Emacs puts back as it was (after a prompt, in another
  ;; tab) is at the end again if it was: that place moves with what came
  (setq-local window-point-insertion-type t)
  ;; the cursor you type with is in the input box: none here unless selected
  (setq-local cursor-in-non-selected-windows nil)
  (setq-local scroll-margin 0)
  (setq-local mwheel-scroll-up-function #'xide-chat-scroll-up)
  (add-hook 'window-buffer-change-functions #'xide-chat--shown nil t)
  (add-hook 'isearch-mode-hook #'xide-chat--search-begins nil t)
  (add-hook 'isearch-update-post-hook #'xide-chat--search-moved nil t)
  (add-hook 'isearch-mode-end-hook #'xide-chat--search-ended nil t)
  (xide-ui-wrap))

(declare-function xide-switch-model "xide")
(declare-function xide-toggle-key-hints "xide-list")
(declare-function xide-cycle-mode "xide")
(declare-function xide-choose-mode "xide")
(declare-function xide-cycle-effort "xide")
(declare-function xide-choose-effort "xide")
(declare-function xide-approve "xide")
(declare-function xide-deny "xide")
(declare-function xide-approve-always "xide")

(declare-function xide-agent-place "xide")
(declare-function xide-view-file "xide-float")

(defun xide-chat--model-chip (a &optional short)
  "Clickable model chip of agent A.  SHORT: without who serves the model."
  (propertize (xide-tag (let ((r (plist-get (xide-agent-cc a) :resolved)))
                           (format "%s%s%s" (if short "" (concat (xide-provider-name (xide-agent-provider a)) " ▸ "))
                                   (xide-model-label (xide-agent-model a))
                                   (if (and r (not (equal r (xide-agent-model a))))
                                       (format " ⇢ %s" (let ((l (xide-model-label r)))
                                                         (if (equal l r) (string-remove-prefix "claude-" r) l)))
                                     "")))
                         'violet)
              'mouse-face 'mode-line-highlight
              'help-echo (format "%s - click to switch (C-c C-m)" (xide-agent-model a))
              'local-map (xide-ui-button-map #'xide-switch-model)))

(defun xide-chat--mode-chip (a)
  "Clickable mode chip of agent A."
  (propertize (xide-tag (upcase (symbol-name (xide-agent-mode a)))
                        (xide-mode-color (xide-agent-mode a)))
              'mouse-face 'mode-line-highlight
              'help-echo (format "%s - click to choose (C-c C-t cycles)"
                                 (alist-get (xide-agent-mode a) xide-modes))
              'local-map (xide-ui-button-map #'xide-choose-mode)))

(defun xide-chat--effort-chip (a)
  "Clickable effort chip of agent A."
  (let* ((e (xide-agent-effective-effort a))
         (none (null (xide-model-efforts (xide-agent-model a)))))
    (propertize (xide-tag (format "⚡ %s" (cond (none "—") (e (symbol-name e)) (t "auto")))
                           (pcase e ('max 'red) ('xhigh 'magenta) ('high 'amber)
                                  ('medium 'lime) ('low 'cyan) (_ 'dim)))
                'mouse-face 'mode-line-highlight
                'help-echo (if none
                               (format "%s has no effort setting"
                                       (xide-model-label (xide-agent-model a)))
                             (format "Effort: %s - click to choose (C-c C-e cycles)"
                                     (alist-get e xide-efforts)))
                'local-map (xide-ui-button-map #'xide-choose-effort))))

(defun xide-chat--usage (a)
  "Tokens that agent A has read and written, and what they cost."
  (concat (xide-p (format "%s↑ %s↓" (xide-format-tokens (xide-agent-tokens-in a))
                          (xide-format-tokens (xide-agent-tokens-out a)))
                  'dim)
          (if (> (xide-agent-cost a) 0) (xide-p (format " $%.3f" (xide-agent-cost a)) 'lime) "")))

(defun xide-chat--header-room ()
  "Columns for this chat's title bar beside FOCUS and the cockpit's round corners."
  (- (or (xide-ui-cols) 80) (if (xide-ui-focused-p) 10 1) (if (xide-cockpit-p) 2 0)))

(defun xide-chat--fit-title (head parts sep usage order)
  "HEAD, then PARTS, SEP apart, and USAGE at the right edge: a chat's title.
PARTS are (KEY TEXT...), shown with their first TEXT, or not if it is nil.
When the title bar has no room for all of it, USAGE goes first and then
what ORDER names, key by key: the part shows its next, shorter TEXT or,
after its last, goes too.  So nothing is cut off."
  (let* ((parts (seq-filter #'cadr parts)) (gap (string-width sep))
         (cols (lambda (p) (if (cdr p) (+ (string-width (cadr p)) gap) 0)))
         (width (apply #'+ (string-width head) (- gap) (mapcar cols parts)))
         (room (xide-chat--header-room))
         (tokens (<= (+ width 3 (string-width usage)) room)))
    (while (and order (> width room))
      (when-let* ((p (assq (pop order) parts)))
        (setq width (- width (funcall cols p)))
        (setcdr p (cddr p))
        (setq width (+ width (funcall cols p)))))
    (concat head (mapconcat #'cadr (seq-filter #'cdr parts) sep)
            (if tokens (concat (xide-align (+ 2 (string-width usage)) t) usage) ""))))

(defun xide-chat--cockpit-header (a)
  "Cockpit header of the console of agent A:
PTY // name  ✓ DONE   ~/dir · git:(branch) · model · MODE · ⚡effort ·
⛓auto … tokens.
Only the status is a filled pill (with FOCUS in front of it); the rest is
plain text, the context the agent works in.  When the window is too
narrow for all of it, the least needed parts go first (tokens, auto
pipeline, effort, mode, branch, model, folder, then PTY), so nothing is
cut off.  A name too long for what is left is cut short: you see the
status all the same."
  (let* ((st (xide-agent-look a))
         (col (if (eq st 'waiting) (xide-pulse 'amber (xide-mix 'amber 'dim 0.35) 12) (xide-status-color st)))
         (sign (pcase st ('working (xide-spinner-char)) ((or 'done 'offline 'held) (xide-status-icon st))))
         (br (cdr (xide-agent-place a)))
         (name (xide-agent-name a))
         (status (concat "  " (xide-pill (concat sign (and sign " ") (xide-status-label st)) col t) "  "))
         (left (- (xide-chat--header-room) 1 (string-width status))))
    (xide-chat--fit-title
     (concat " " (if (> (+ 7 (string-width name)) left) "" (xide-p "PTY // " 'dim))
             (xide-p (xide-truncate name (max 4 left)) 'fg :weight 'bold)
             status)
     (list (list 'dir (xide-p (let ((d (xide-chat--short-dir (xide-agent-root a))))
                                (if (<= (length d) 20) d
                                  (concat "…/" (file-name-nondirectory d))))
                              'dim))
           (list 'branch (and (not (string-empty-p (or br "")))
                              (propertize (xide-tag (concat "git:(" br ")") 'dim)
                                          'mouse-face 'mode-line-highlight
                                          'help-echo "mouse-1: show / hide the worktree panel (C-c a g)"
                                          'local-map (xide-ui-button-map #'xide-toggle-git))))
           (list 'model (xide-chat--model-chip a))
           (list 'mode (xide-chat--mode-chip a))
           (list 'effort (xide-chat--effort-chip a))
           (list 'auto (xide-chat--auto-chip a)))
     (xide-p " · " 'faint) (xide-chat--usage a)
     '(auto effort mode branch model dir))))

(defun xide-chat--classic-header (a)
  "Title bar of the chat with agent A in the classic layout:
▾  ✓ DONE  name  provider ▸ model MODE ⚡effort ⛓auto … tokens.
The chat's column is narrow there, with the fleet and the links in sight
beside it: after the tokens the first to go is who serves the model, the
last what it may do unasked; then the state is its sign alone, before the
name is cut short."
  (let* ((st (xide-agent-look a))
         (sign (if (eq st 'working) (xide-spinner-char) (xide-status-icon st)))
         (chip (lambda (s) (xide-chip s 'bg (if (eq st 'waiting) (xide-pulse 'magenta 'red 12) (xide-status-color st)))))
         (name (xide-truncate (xide-agent-name a) (max 4 (- (xide-chat--header-room) 7)))))
    (xide-chat--fit-title
     (concat " " (xide-p (if (xide-panel-folded-p 'chat) "▸" "▾") 'cyan :weight 'bold) " ")
     (list (list 'state (funcall chip (concat sign " " (xide-status-label st))) (funcall chip sign))
           (list 'name (xide-p name 'cyan :weight 'bold))
           (list 'model (concat " " (xide-chat--model-chip a)) (concat " " (xide-chat--model-chip a t)))
           (list 'mode (xide-chat--mode-chip a))
           (list 'effort (xide-chat--effort-chip a))
           (list 'auto (xide-chat--auto-chip a)))
     " " (xide-chat--usage a)
     '(model auto effort model mode state))))

(defun xide-chat--header ()
  "Header line chips for the buffer's agent (fonts measured once).
Made again only when what it shows may have changed (the agent's state,
the window, the focus); its spinner and pulse move in place.  Redisplay
asks for it many times a second while the agent streams."
  (let ((a xide-chat--agent))
    (xide-ui-cached-title
     (list (and a (xide-agent-tick a)) (xide-panel-folded-p 'chat))
     (lambda () (xide-ui-with-metrics (xide-chat--header-1))))))

(defun xide-chat--header-1 ()
  "Header line chips for the buffer's agent."
  (let ((a xide-chat--agent))
    (cond
     ((not a) " XIDE")
     ((xide-cockpit-p) (xide-ui-focus-bar (xide-chat--cockpit-header a) 'cyan))
     (t (xide-ui-focus-bar
         ;; the blank at the end: a click works up to the right edge
         (xide-chat--clickable-header (concat (xide-chat--classic-header a) (xide-align 0 t)))
         'cyan)))))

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
        ;; the transcript is styled as it arrives: font lock (turned on by
        ;; `global-font-lock-mode') would only watch every insertion
        (when (bound-and-true-p font-lock-mode) (font-lock-mode -1))
        (setq xide-chat--agent agent
              default-directory (file-name-as-directory (xide-agent-root agent)))
        (puthash agent (current-buffer) xide-chat--buffers)
        ;; a chat made again (after it was killed): its input box shows its focus
        (let ((in (gethash agent xide-chat--inputs)) (chat (current-buffer)))
          (when (buffer-live-p in)
            (with-current-buffer in (setq xide-ui-focus-proxy chat))))
        (let ((inhibit-read-only t))
          (if (xide-cockpit-p)
              ;; the header above names the agent and its folder: no title here
              (insert "")
            (insert "\n " (xide-grad "◢◤ SESSION" 'cyan 'magenta :weight 'bold) " "
                    (xide-p (xide-agent-name agent) 'fg :weight 'bold) "  "
                    (xide-p (abbreviate-file-name (xide-agent-root agent)) 'dim) "\n"))
          (setq xide-chat--out (point-marker))
          ;; The transcript grows at its end; the input box is another buffer,
          ;; docked under the chat's window (see `xide-chat-input-buffer').
          (set-marker-insertion-type xide-chat--out t))
        (setq xide-chat--last 'header)    ; the first block keeps a blank line under the title
        (xide-chat--replay agent)
        (goto-char (point-max))
        (current-buffer))))

(defun xide-chat--end-in-sight-p (w)
  "Non-nil when window W shows the end of this chat, all of its last row."
  (pos-visible-in-window-p (point-max) w))

(defun xide-chat--end-drawn ()
  "What `window-end' is, at least, where the end of this chat is in sight.
It is the beginning of the folded reply that it ends with: one line stands
for all of that."
  (let ((fold (seq-find (lambda (o) (and (overlay-get o 'xide-fold) (not (overlay-get o 'xide-open))))
                        (overlays-at (max 1 (1- (point-max)))))))
    (if fold (overlay-start fold) (point-max))))

(defvar-local xide-chat--clicked nil
  "Where a click left the cursor and the window's start in this chat: markers.
Nil when that was scrolled back, or when what you clicked on is to read.")

(defun xide-chat--end-to-edge (w)
  "Show the end of this chat at the lower edge of window W.
There it is while the chat goes on by itself, not above blank space."
  (with-selected-window w
    (save-excursion
      (goto-char (point-max))
      (recenter -1)
      (unless (pos-visible-in-window-p) (recenter -2)))))

(defun xide-chat--follows-p (w)
  "Non-nil when window W of this chat goes on with what the agent writes.
It does while its end is in sight; scrolled back to read, be it by a notch
of the wheel, it stays where it is.  In the window that you are in it is
the cursor that counts: moved somewhere, to copy or to search, it stays,
unless a mere click put it there."
  (or (>= (window-point w) xide-chat--out)
      ;; (a prompt or a tab may bring that back after you left the chat)
      (and xide-chat--clicked (not (region-active-p))
           (= (window-point w) (car xide-chat--clicked))
           (= (window-start w) (cdr xide-chat--clicked)))
      (unless (memq w (list (selected-window) (minibuffer-selected-window)))
        ;; (when its end was not even begun when Emacs last drew it, there is
        ;; no need to lay out the whole window for each thing that comes)
        (and (>= (window-end w) (xide-chat--end-drawn)) (xide-chat--end-in-sight-p w)))))

(defun xide-chat-press (event)
  "Begin a click, or a drag, in the transcript (EVENT)."
  (interactive "e")
  (let* ((w (posn-window (event-start event)))
         (follows (with-current-buffer (window-buffer w) (xide-chat--follows-p w))))
    (setq this-command 'mouse-drag-region)
    (mouse-drag-region event)
    (with-current-buffer (window-buffer w)
      (setq xide-chat--clicked
            (and follows (cons (copy-marker (window-point w)) (copy-marker (window-start w))))))))

(defun xide-chat--following ()
  "The windows of this chat that go on with what the agent writes now.
Their cursor moves to the end: words that you marked there, and left, are
no longer marked, or you would copy all that came since with them."
  (let ((windows (seq-filter #'xide-chat--follows-p (get-buffer-window-list nil nil t))))
    (when (and (mark t)
               (not (eq (window-buffer (or (minibuffer-selected-window) (selected-window)))
                        (current-buffer)))
               (seq-some (lambda (w) (< (window-point w) xide-chat--out)) windows))
      (let ((select-active-regions nil)) (deactivate-mark))
      (set-marker (mark-marker) nil))
    windows))

(defmacro xide-chat--at-out (agent &rest body)
  "Run BODY in AGENT's chat buffer with point at the output marker."
  (declare (indent 1))
  `(when-let* ((buf (xide-chat--find ,agent)))
     (with-current-buffer buf
       ;; windows (and point) at the end follow the new text
       (let ((inhibit-read-only t)
             (follow (xide-chat--following))
             (here (>= (point) xide-chat--out)))
         (save-excursion
           (goto-char xide-chat--out)
           ,@body)
         (when here (goto-char (point-max)))
         (dolist (w follow) (set-window-point w (point-max)))))))

;; A marker costs a little with every insertion and every redisplay, for as
;; long as its buffer lives (or until the next garbage collection, once
;; nothing refers to it).  With one kept per tool call, a long day's
;; transcript took 20 times as long to follow as a new one.  So each one
;; is let go as soon as it has served.

(defun xide-chat--release (&rest markers)
  "Let go of MARKERS (those that are markers)."
  (dolist (m markers) (when (markerp m) (set-marker m nil))))

(defun xide-chat--move-marker (marker pos)
  "MARKER moved to POS, or a new one there when there is none yet."
  (if (markerp marker) (set-marker marker pos (current-buffer)) (copy-marker pos)))

;;;; Transcript layout
;;
;; A turn reads top to bottom, on three columns:
;;
;;  ▌ ❯ your prompt, on a tinted band                          21:32
;;
;;     ● The assistant's prose, wrapped under its first word, with
;;       `code`, **bold**, lists, headings and fenced blocks styled.
;;
;;       · Read   src/a.py, src/b.py, tests/test_a.py
;;       ✎ Edit   src/a.py  · fix rounding                  ✔ +2 −1
;;       $ Run    pytest -q
;;                │ 8 passed in 0.41s
;;
;;     ✔ done · 6 tools · 1 file · 38k↑ 590↓ · 12s ──────────────
;;
;; Reads are quiet and consecutive ones share a line; edits and commands
;; stand out.  "thinking…" is a transient line that goes away as soon as
;; something else arrives, and the usage of a turn is summed up once, in
;; its footer.

(defconst xide-chat--bullet-col "   " "Prefix of the line that carries the prose bullet.")

(defvar xide-chat--rails (make-hash-table :test #'equal)
  "Rails made by `xide-chat--rail', by width and color.")

(defun xide-chat--rail (width)
  "Line prefix WIDTH columns wide with the turn's guide line in it.
The line runs down under the bullets, from the first block of the
agent's answer to the footer of the turn, like an editor's outline
guide, so what the agent thought, did and concluded reads as one.
Made once: every piece of streamed text carries one."
  (let* ((c (xide-mix 'bg 'faint 0.55))
         (key (cons width c)))
    (or (gethash key xide-chat--rails)
        (progn
          (when (> (hash-table-count xide-chat--rails) 64) (clrhash xide-chat--rails))
          (puthash key (concat "   " (xide-p "│" c) (make-string (max 0 (- width 4)) ?\s))
                   xide-chat--rails)))))

(defun xide-chat--half-rail ()
  "Line prefix of the gap between two blocks of one answer: half a line.
The guide line runs on through it at the same place: in a graphical
frame it is drawn as a 1-pixel strip, its offset and height measured in
the font's own width and height, so it stays put when the text is zoomed.
On a terminal the gap is a whole line with the usual guide."
  (if (not (display-graphic-p))
      (xide-chat--rail 4)
    (concat (propertize " " 'display '(space :width (3.5 . width) :height (0.5 . height)))
            (propertize " " 'display '(space :width (1) :height (0.5 . height))
                        'face `(:background ,(xide-mix 'bg 'faint 0.55))))))

(defun xide-chat--text-col ()
  "Prefix of prose lines: aligned with the text after the bullet."
  (xide-chat--rail 5))

(defun xide-chat--result-col ()
  "Prefix of tool output: under the tool's target."
  (xide-chat--rail 14))

(defun xide-chat--put (agent text &optional prefix wrap)
  "Insert TEXT into AGENT's transcript with line PREFIX and WRAP prefix."
  (xide-chat--at-out agent
    (insert (if (or prefix wrap)
                (propertize text 'line-prefix (or prefix "") 'wrap-prefix (or wrap prefix ""))
              text))))

(defun xide-chat--bol (agent)
  "Make sure AGENT's transcript ends at a line start."
  (xide-chat--at-out agent
    (unless (bolp) (insert "\n"))))

(defmacro xide-chat--in (agent &rest body)
  "Run BODY in AGENT's chat buffer, if it has one."
  (declare (indent 1))
  `(when-let* ((buf (xide-chat--find ,agent)))
     (with-current-buffer buf ,@body)))

(defun xide-chat--open (agent kind)
  "Start a block of KIND: on a new line, after a blank line between blocks."
  (xide-chat--clear-transient agent)
  (xide-chat--bol agent)
  (xide-chat--in agent
    (let ((last xide-chat--last))
      (setq xide-chat--last kind)
      (when (and last (not (and (eq kind last) (memq kind '(tool note)))))
        ;; inside an answer the guide line runs on through the gap
        (if (and xide-chat--turn (not (memq kind '(user)))
                 (not (memq last '(user header footer))))
            (xide-chat--put agent (propertize "\n" 'face '(:height 0.5)) (xide-chat--half-rail))
          (xide-chat--put agent "\n"))))))

;;;; Transient "thinking…" line

(defun xide-chat--show-transient (agent label &optional sign)
  "Show a spinner and LABEL on a transient line at the end of AGENT's chat.
With SIGN that in place of a spinner: nothing goes on."
  (xide-chat--in agent
    (unless xide-chat--transient
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char xide-chat--out)
          (let ((beg (copy-marker (point))))
            (unless (bolp) (insert "\n"))
            (insert (xide-chat--text-col))
            (let ((glyph (copy-marker (point))))
              (insert (xide-p (or sign (xide-spinner-char)) (if sign (xide-sem 'attn) 'violet) :weight 'bold) " "
                      (xide-p (if (< (length label) 20) label
                                (truncate-string-to-width label (max 20 (- (xide-chat--table-cols) 8)) nil nil "…"))
                              (if sign (xide-sem 'attn) 'violet) :slant 'italic)
                      "\n")
              (setq xide-chat--transient (list beg (copy-marker (point)) glyph label)))))))))

(defun xide-chat--transient-label (agent)
  "What the transient line of AGENT's chat says, if it has one."
  (xide-chat--in agent (nth 3 xide-chat--transient)))

(defun xide-chat--clear-transient (agent)
  "Remove AGENT's transient line."
  (xide-chat--in agent
    (when xide-chat--transient
      (let ((inhibit-read-only t))
        (delete-region (nth 0 xide-chat--transient) (nth 1 xide-chat--transient)))
      (apply #'xide-chat--release xide-chat--transient)
      (setq xide-chat--transient nil))))

(defun xide-chat--spin ()
  "Advance the spinner of this buffer's transient line."
  (when-let* ((g (nth 2 xide-chat--transient)))
    (let ((inhibit-read-only t) (face (get-text-property g 'face)))
      (save-excursion
        (goto-char g)
        (delete-char 1)
        (insert (propertize (xide-spinner-char) 'face face))))))

;;;; Prose

(defun xide-chat--begin-prose (agent)
  "Prose comes next in AGENT's transcript, in the block that is open."
  (xide-chat--in agent
    (setq xide-chat--pretty (xide-chat--move-marker xide-chat--pretty xide-chat--out)
          xide-chat--prose-beg (xide-chat--move-marker xide-chat--prose-beg xide-chat--out)
          xide-chat--fold nil
          xide-chat--fence nil xide-chat--table nil))
  (xide-chat--set-state agent 'text))

(defun xide-chat--prose (agent chunk)
  "Append streamed prose CHUNK to AGENT's transcript."
  (unless (eq (xide-chat--get-state agent) 'text)
    (xide-chat--open agent 'prose)
    (xide-chat--put agent (xide-p "● " 'cyan :weight 'bold)
                    xide-chat--bullet-col (xide-chat--text-col))
    (xide-chat--begin-prose agent))
  (xide-chat--clear-transient agent)
  (xide-chat--put agent chunk (xide-chat--text-col))
  (xide-chat--in agent (xide-chat--fold-long))
  (xide-chat--in agent
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char xide-chat--out)
        (when (search-backward "\n" xide-chat--pretty t)
          (xide-chat--prettify xide-chat--pretty (1+ (point)))
          (set-marker xide-chat--pretty (1+ (point))))))))

(defun xide-chat--close-prose (agent)
  "End AGENT's prose block: style its last line, start a fresh line."
  (when (eq (xide-chat--get-state agent) 'text)
    (xide-chat--in agent
      (let ((inhibit-read-only t))
        (when (and xide-chat--pretty (< xide-chat--pretty xide-chat--out))
          (xide-chat--prettify xide-chat--pretty xide-chat--out))
        (when xide-chat--table
          (save-excursion (xide-chat--align-table)))))
    (xide-chat--bol agent)
    (xide-chat--in agent (xide-chat--fold-freeze))
    (xide-chat--set-state agent nil)))

;;;; Long replies fold
;;
;; A reply longer than `xide-chat-fold-long' lines shows its first
;; `xide-chat-fold-keep' lines and a line "▸ 42 more lines"; a click on
;; it (or TAB in the transcript) shows the rest, and "▴ show less" under
;; it folds it again.  It folds while it streams, so it never floods the
;; console.

(defcustom xide-chat-fold-long 24
  "Replies longer than this many lines are folded in the console; nil: never."
  :group 'xide
  :type '(choice (const :tag "Never" nil) integer))

(defcustom xide-chat-fold-keep 10
  "Lines a folded reply still shows."
  :group 'xide
  :type 'integer)

(defvar xide-chat-fold-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mouse-1] #'xide-chat-fold-click)
    (define-key m [mouse-2] #'xide-chat-fold-click)
    (define-key m (kbd "RET") #'xide-chat-toggle-long)
    (define-key m (kbd "<return>") #'xide-chat-toggle-long)
    m)
  "Keys on the line that opens or closes a folded reply.")

(defvar-local xide-chat--fold-searched nil "The fold that a search (C-s) opened, if any.")
(defvar-local xide-chat--search-from nil "The window that a search of this chat began in, if another.")
(defvar-local xide-chat--search-at nil
  "Where a search of this chat that is on began: at its `end', or `back' in it.")

(defun xide-chat--fold-long ()
  "Fold the open prose block once it is longer than `xide-chat-fold-long'.
Its overlay grows with the text that streams in; the label follows."
  (cond
   (xide-chat--fold (xide-chat--fold-render xide-chat--fold))
   ((and xide-chat-fold-long xide-chat--prose-beg
         (> (count-lines xide-chat--prose-beg xide-chat--out) xide-chat-fold-long))
    (let ((start (save-excursion (goto-char xide-chat--prose-beg)
                                 (forward-line xide-chat-fold-keep)
                                 (point))))
      ;; rear-advance: the text streamed in at its end joins it
      (setq xide-chat--fold (make-overlay start xide-chat--out nil nil t))
      (overlay-put xide-chat--fold 'xide-fold t)
      ;; not over what you are reading, have marked or just found there
      (overlay-put xide-chat--fold 'xide-open
                   (seq-some (lambda (w) (and (> (window-end w) start) (not (xide-chat--follows-p w))))
                             (get-buffer-window-list nil nil t)))
      (xide-chat--fold-render xide-chat--fold)))))

(defun xide-chat--fold-freeze ()
  "The open prose block is complete: its fold stops growing."
  (when (overlayp xide-chat--fold)
    (let ((o (make-overlay (overlay-start xide-chat--fold) (overlay-end xide-chat--fold))))
      (overlay-put o 'xide-fold t)
      (overlay-put o 'xide-open (overlay-get xide-chat--fold 'xide-open))
      (when (eq xide-chat--fold-searched xide-chat--fold) (setq xide-chat--fold-searched o))
      (delete-overlay xide-chat--fold)
      (xide-chat--fold-render o)))
  (setq xide-chat--fold nil))

(defun xide-chat--fold-render (o)
  "Draw fold O: its label while closed, a \"show less\" line while open.
Nothing to do when neither its state nor its count of lines changed, nor
whether the last one is complete."
  (let* ((n (count-lines (overlay-start o) (overlay-end o)))
         (state (list n (overlay-get o 'xide-open) (eq (char-before (overlay-end o)) ?\n))))
    (unless (equal (overlay-get o 'xide-drawn) state)
      (overlay-put o 'xide-drawn state)
      (xide-chat--fold-draw o n))))

(defun xide-chat--fold-draw (o n)
  "Draw fold O over N lines."
  (let ((button (lambda (text)
                  (propertize text 'mouse-face 'highlight 'keymap xide-chat-fold-map
                              'help-echo "click or TAB: show all / show less"))))
    (if (overlay-get o 'xide-open)
        (progn
          (overlay-put o 'display nil)
          (overlay-put o 'keymap nil)
          (overlay-put o 'after-string
                       ;; (in line with the text, and of its size: Emacs takes
                       ;; both from the small blank line that comes after it)
                       (let* ((col (xide-chat--text-col))
                              (s (concat (if (eq (char-before (overlay-end o)) ?\n) "" "\n")
                                         (propertize
                                          (concat (xide-align (string-width col))
                                                  (funcall button (concat (xide-p "▴ " 'blue :weight 'bold)
                                                                          (xide-p "show less" 'dim)))
                                                  "\n")
                                          'line-prefix col))))
                         (add-face-text-property 0 (length s) 'default t s)
                         s)))
      (overlay-put o 'after-string nil)
      (overlay-put o 'keymap xide-chat-fold-map)
      (overlay-put o 'display
                   (concat (funcall button
                                    (concat (xide-p "▸ " 'blue :weight 'bold)
                                            (xide-p (format "%d more line%s" n (if (= n 1) "" "s"))
                                                    'fg)
                                            (xide-p "  ·  click or TAB to show all" 'dim)))
                           "\n")))))

(defun xide-chat--fold-at (pos)
  "The fold at POS: the one around it or ending there, else the last before it."
  (let ((folds (seq-filter (lambda (o) (overlay-get o 'xide-fold))
                           (overlays-in (point-min) (point-max)))))
    (or (seq-find (lambda (o) (and (<= (overlay-start o) pos) (<= pos (overlay-end o)))) folds)
        (car (sort (seq-filter (lambda (o) (< (overlay-end o) pos)) folds)
                   (lambda (x y) (> (overlay-end x) (overlay-end y))))))))

(defun xide-chat-toggle-long (&optional pos)
  "Show all of the folded reply at point (or POS), or fold it again."
  (interactive)
  (let ((o (xide-chat--fold-at (or pos (point)))))
    (if (not o)
        (message "No long reply here")
      (xide-chat--fold-set o (not (overlay-get o 'xide-open)))
      (setq xide-chat--clicked nil)
      (goto-char (overlay-start o)))))

(defun xide-chat--fold-set (o open)
  "Show all of fold O, or fold it unless OPEN."
  (when (overlay-buffer o)
    (overlay-put o 'xide-open open)
    (xide-chat--fold-render o)))

(defun xide-chat--search-moved ()
  "A search (C-s) went on: show all of the folded reply that it found, meanwhile."
  (let ((o (and isearch-other-end
                (seq-find (lambda (o) (overlay-get o 'xide-fold))
                          (overlays-in (min (point) isearch-other-end)
                                       (max (point) isearch-other-end))))))
    (unless (eq o xide-chat--fold-searched)
      (when xide-chat--fold-searched (xide-chat--fold-set xide-chat--fold-searched nil))
      (setq xide-chat--fold-searched (and o (not (overlay-get o 'xide-open)) o))
      (when xide-chat--fold-searched (xide-chat--fold-set o t)))))

(defun xide-chat--search-begins ()
  "A search starts (or goes on, after M-e): remember where it began."
  (unless xide-chat--search-at
    (setq xide-chat--search-at (if (>= (point) xide-chat--out) 'end 'back))))

(defun xide-chat--search-ended ()
  "A search is over: if you gave it up, all is as it was.
The reply that it opened folds again, and the chat goes on at its end."
  (unless isearch-suspended             ; (M-e edits what is searched for)
    (when isearch-mode-end-hook-quit
      (when xide-chat--fold-searched (xide-chat--fold-set xide-chat--fold-searched nil))
      (when (eq xide-chat--search-at 'end) (goto-char (point-max)))
      (when (window-live-p xide-chat--search-from)
        (save-current-buffer (select-window xide-chat--search-from))))
    (setq xide-chat--fold-searched nil
          xide-chat--search-at nil
          xide-chat--search-from nil)))

(defun xide-chat-fold-click (event)
  "Show all of the folded reply clicked with EVENT, or fold it again."
  (interactive "e")
  (let* ((posn (event-start event))
         (win (posn-window posn)))
    (with-selected-window win
      (xide-chat-toggle-long (posn-point posn)))))

(defun xide-chat--hide (beg end)
  "Hide markup between BEG and END."
  (put-text-property beg end 'display ""))

(defun xide-chat--cut-pair (mark pos)
  "The two hidden MARKs around POS in its line, (START . START), if any."
  (save-excursion
    (goto-char pos)
    (let ((eol (line-end-position)) (open nil)
          (next (lambda (end)
                  (let (at)
                    (while (and (not at) (search-forward mark end t))
                      (when (equal (get-text-property (match-beginning 0) 'display) "")
                        (setq at (match-beginning 0))))
                    at))))
      (goto-char (line-beginning-position))
      (while-let ((at (funcall next pos))) (setq open (and (not open) at)))
      (goto-char pos)
      (when-let* ((open) (close (funcall next eol))) (cons open close)))))

(defun xide-chat--copied (beg end &optional delete)
  "What is copied of the transcript between BEG and END: the text, as it came.
Not how it looks: in a file of yours that would show the chat's guide
lines, and hide marks that are in the file.  When a hidden pair is cut its
half is left out: you choose the words of a command, and the mouse takes
the mark behind them along.  DELETE is for Emacs."
  (when (> beg end) (cl-rotatef beg end))
  (let ((halves nil) (text nil))
    ;; (Emacs asks for it in the middle of any change of the buffer while
    ;; words are marked in it)
    (save-match-data
      (dolist (mark '("`" "**"))
        (when-let* ((pair (xide-chat--cut-pair mark beg)) ((<= (+ (cdr pair) (length mark)) end)))
          (push (cons (- (cdr pair) beg) (length mark)) halves))
        (when-let* ((pair (xide-chat--cut-pair mark end)) ((>= (car pair) beg)))
          (push (cons (- (car pair) beg) (length mark)) halves))))
    (setq text (substring-no-properties (buffer-substring--filter beg end delete)))
    ;; from the last one to the first
    (pcase-dolist (`(,at . ,len) (nreverse (sort halves #'car-less-than-car)) text)
      (setq text (concat (substring text 0 at) (substring text (+ at len)))))))

(defconst xide-chat--row-re "[ \t]*|.*|[ \t]*$" "A markdown table row.")
(defconst xide-chat--rule-re "[ \t]*|[-:| \t]*-[-:| \t]*|[ \t]*$"
  "The rule under a markdown table's header.")

(defun xide-chat--prettify (beg end)
  "Lightly style the markdown of complete prose lines between BEG and END.
The text stays as it is; markup characters are only hidden."
  (save-excursion
    (goto-char beg)
    (setq end (copy-marker end))
    (while (< (point) end)
      (let ((row (and (not xide-chat--fence) (looking-at xide-chat--row-re))))
        ;; a table is lined up once its last row is in
        (when (and xide-chat--table (not row))
          (save-excursion (xide-chat--align-table)))
        (when row (push (point-marker) xide-chat--table)))
      (let ((lb (point)) (le (min end (line-end-position))))
        (cond
         ((looking-at "[ \t]*```")
          (setq xide-chat--fence (not xide-chat--fence))
          (add-face-text-property lb le `(:foreground ,(xide-c 'faint)) t))
         (xide-chat--fence
          (add-face-text-property lb (min end (1+ le))
                                  `(:foreground ,(xide-c 'fg)
                                                :background ,(xide-mix 'bg 'bg-hi 0.7) :extend t)
                                  t))
         (t
          (when (looking-at "\\(#+\\)[ \t]+")
            (xide-chat--hide (match-beginning 0) (match-end 0))
            (add-face-text-property (match-end 0) le `(:foreground ,(xide-c 'cyan) :weight bold) t))
          (when (looking-at "[ \t]*\\([-*+]\\)[ \t]")
            (put-text-property (match-beginning 1) (match-end 1) 'display
                               (xide-p "•" 'cyan :weight 'bold)))
          (when (looking-at "[ \t]*\\([0-9]+[.)]\\)[ \t]")
            (add-face-text-property (match-beginning 1) (match-end 1)
                                    `(:foreground ,(xide-c 'cyan) :weight bold) t))
          (save-excursion
            (while (re-search-forward "`\\([^`\n]+\\)`" le t)
              (xide-chat--hide (match-beginning 0) (match-beginning 1))
              (xide-chat--hide (match-end 1) (match-end 0))
              (add-face-text-property (match-beginning 1) (match-end 1)
                                      `(:foreground ,(xide-c 'amber)
                                                    :background ,(xide-mix 'bg 'bg-hi 0.8))
                                      t)))
          (xide-chat--link-paths lb le)
          (save-excursion
            (while (re-search-forward "\\*\\*\\([^*\n]+\\)\\*\\*" le t)
              (xide-chat--hide (match-beginning 0) (match-beginning 1))
              (xide-chat--hide (match-end 1) (match-end 0))
              ;; key figures stand out: **10.6x**, **8,898,497**
              (add-face-text-property (match-beginning 1) (match-end 1)
                                      `(:foreground ,(xide-c (if (string-match-p
                                                                  "[0-9]" (match-string 1))
                                                                 'blue 'fg))
                                                    :weight bold)
                                      t)))))
        (forward-line 1)))
    (set-marker end nil)))

;;;; Files in the transcript: click to view them
;;
;; Paths of files the agent read, edited or wrote, and paths that appear
;; in its prose, in your prompts (@src/a.py) and in command output, are
;; links: a click (or RET) shows the file in the floating viewer, an
;; edit at the place it changed, `src/a.py:42' at line 42.

(defvar xide-chat-file-map
  (let ((m (make-sparse-keymap)))
    ;; both buttons: with `mouse-1-click-follows-link' Emacs may hand a
    ;; left click over as mouse-2 (whose default pastes the selection)
    (define-key m [mouse-1] #'xide-chat-open-file)
    (define-key m [mouse-2] #'xide-chat-open-file)
    (define-key m (kbd "RET") #'xide-chat-open-file)
    (define-key m (kbd "<return>") #'xide-chat-open-file)
    m)
  "Keys on a file link in the transcript.")

(defun xide-chat--file-button (text path &optional hint line)
  "TEXT as a link to file PATH (relative to the agent's folder).
HINT is text the file contains where to look (an edit's new text),
LINE a line number."
  (let ((s (copy-sequence text)))
    (xide-chat--make-link s 0 (length s) path hint line)
    s))

(defun xide-chat--make-link (obj beg end path &optional hint line)
  "Make BEG..END of OBJ (a string, or nil for the buffer) a link to PATH."
  (add-text-properties beg end
                       (list 'xide-file path 'xide-file-hint hint 'xide-file-line line
                             'mouse-face 'highlight 'keymap xide-chat-file-map
                             'help-echo (format "%s%s - click or RET: view it"
                                                path (if line (format ":%d" line) "")))
                       obj)
  (add-face-text-property beg end `(:underline (:color ,(xide-c 'faint) :style line)) t obj))

(defconst xide-chat--path-re
  (concat "\\(?:^\\|[^[:alnum:]_./~@-]\\)@?"
          "\\([~/.]?[[:alnum:]_.~/+-]*[[:alnum:]_+-]\\.[[:alnum:]]+"
          "\\|[~.]?[[:alnum:]_.~+-]*/[[:alnum:]_./+-]*[[:alnum:]_+-]/?\\)"
          "\\(?::\\([0-9]+\\)\\)?")
  "Something that may be a file path: one with an extension or a slash.
Group 1 is the path, group 2 a line number after it.")

(defun xide-chat--agent-root ()
  "Folder the current chat's paths are relative to."
  (file-name-as-directory
   (if xide-chat--agent (xide-agent-root xide-chat--agent) default-directory)))

(defun xide-chat--link-paths (beg end)
  "Make the paths of existing files between BEG and END links."
  (let ((root (xide-chat--agent-root)))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward xide-chat--path-re end t)
        (let ((pb (match-beginning 1)) (pe (match-end 1))
              (path (match-string-no-properties 1))
              (line (and (match-beginning 2) (string-to-number (match-string 2))))
              (le (match-end 0)))
          (unless (get-text-property pb 'xide-file)
            (when (and (not (string-match-p "\\`\\.*\\'" path)) ; not just dots
                       (not (string-match-p "://" (buffer-substring-no-properties
                                                   (line-beginning-position) pe)))
                       (file-exists-p (expand-file-name path root)))
              (xide-chat--make-link nil pb (if line le pe) path nil line)))
          ;; the next path may start right after this one's last character
          (goto-char (max (1+ pb) (1- le))))))))

(defun xide-chat--hint-line (file hint)
  "Line of FILE where HINT (an edit's new text) starts, or nil."
  (when-let* ((first (seq-find (lambda (l) (not (string-blank-p l)))
                               (split-string (or hint "") "\n"))))
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (goto-char (point-min))
        (when (search-forward (string-trim first) nil t)
          (line-number-at-pos))))))

(defun xide-chat-open-file (&optional event)
  "Show the file of the link at point (or clicked, EVENT) in the floating viewer."
  (interactive (list last-nonmenu-event))
  (let* ((mouse (and (mouse-event-p event) (event-start event)))
         (buf (if mouse (window-buffer (posn-window mouse)) (current-buffer)))
         (pos (if mouse (posn-point mouse) (point))))
    (with-current-buffer buf
      (let ((path (get-text-property pos 'xide-file)))
        (unless path (user-error "No file here"))
        (let ((file (expand-file-name path (xide-chat--agent-root))))
          (unless (file-exists-p file) (user-error "%s is gone" path))
          (xide-view-file file (or (get-text-property pos 'xide-file-line)
                                   (and (not (file-directory-p file))
                                        (xide-chat--hint-line
                                         file (get-text-property pos 'xide-file-hint))))))))))

;;;; Tables: quiet rules, columns that fit the window
;;
;; A markdown table is drawn once its last row is in.  Its columns are as
;; wide as their widest cell when the window has room for that.  When it
;; has not, columns give up width where that adds the fewest lines (not
;; below a word while another column can still give), and a cell longer
;; than its column goes on, inside it, on the next lines: a row stays one
;; row, its cells side by side and the bars straight.  The bars are put
;; at their columns (`:align-to'), so text whose characters are not
;; exactly one or two columns wide (Chinese, in most fonts) does not push
;; them out of line.  When a chat's window gets wider or narrower, or the
;; text is zoomed, its tables are drawn again for the new width.

(defvar-local xide-chat--tables nil
  "Tables of this transcript, newest first (see `xide-chat--align-table').")
(defvar-local xide-chat--cols nil
  "Columns of the window this transcript was fitted to.")
(defvar xide-chat--last-cols nil
  "Columns of the chat window seen last: tables of chats off screen use them.")

(defconst xide-chat--table-min '(6 5 4)
  "Columns a narrowed table column keeps at least: three Chinese characters.
Fewer, down to two of them, only if the table then fits.")

(defconst xide-chat--no-line-start (append "，。、；：！？）》」』】,.;:!?)]}%…" nil)
  "Characters a line of a table cell does not start with.")
(defconst xide-chat--no-line-end (append "（《「『【([{" nil)
  "Characters a line of a table cell does not end with.")

(defun xide-chat--row-cells (bol)
  "Cells of the table row at BOL: list of (PIPE CBEG CEND), left to right.
PIPE is the bar before the cell; CBEG..CEND its text, trimmed.  A bar
written \\| is text, not a bar.  The closing bar of the row is not a cell."
  (save-excursion
    (goto-char bol)
    (let ((eol (line-end-position)) pipes cells)
      (while (search-forward "|" eol t)
        (unless (eq (char-before (1- (point))) ?\\)
          (push (1- (point)) pipes)))
      (setq pipes (nreverse pipes))
      (while (cdr pipes)
        (let ((p (car pipes)) (q (cadr pipes)))
          (goto-char (1+ p)) (skip-chars-forward " \t" q)
          (let ((cb (point)))
            (goto-char q) (skip-chars-backward " \t" cb)
            (push (list p cb (point)) cells)))
        (setq pipes (cdr pipes)))
      (nreverse cells))))

(defun xide-chat--cell-text (beg end)
  "Text of the table cell between BEG and END, styles and links kept.
The backslash of a bar written \\| is hidden."
  (let ((s (buffer-substring beg end)) (i 0))
    (while (setq i (string-search "\\|" s i))
      (put-text-property i (1+ i) 'display "" s)
      (setq i (+ i 2)))
    s))

(defvar xide-chat--cjk-cols nil
  "(FONT . COLUMNS): how many columns a Chinese character is drawn in FONT.")

(defun xide-chat--cjk-cols ()
  "Columns a Chinese (Japanese, Korean) character takes as drawn.
Two on a terminal.  In a graphical frame, what the font makes of it:
often less than two, so a table need not leave room it does not use."
  (if (not (and (display-graphic-p) (fboundp 'string-pixel-width))) 2
    (let ((font (face-font 'default)))
      (if (equal (car xide-chat--cjk-cols) font) (cdr xide-chat--cjk-cols)
        (let* ((x (string-pixel-width (make-string 10 ?x)))
               (c (and (> x 0) (/ (string-pixel-width (make-string 10 ?中)) (float x)))))
          (cdr (setq xide-chat--cjk-cols
                     (cons font (if (and c (> c 0.5) (< c 4)) c 2)))))))))

(defun xide-chat--char-cols (s)
  "Columns each character of S takes as drawn, as a vector.
Hidden markup takes none; text drawn as another string takes that
string's width, counted on its first character.  Chinese, Japanese and
Korean characters take what the font makes of them (`xide-chat--cjk-cols')."
  (let* ((n (length s)) (v (make-vector n 0)) (i 0) (cjk nil))
    (while (< i n)
      (let ((next (next-single-property-change i 'display s n))
            (d (get-text-property i 'display s)))
        (if (stringp d)
            (aset v i (string-width d))
          (while (< i next)
            (let* ((ch (aref s i)) (w (char-width ch)))
              (aset v i (if (and (= w 2)
                                 (memq (aref char-script-table ch) '(han kana hangul cjk-misc bopomofo)))
                            (or cjk (setq cjk (xide-chat--cjk-cols)))
                          w)))
            (setq i (1+ i))))
        (setq i next)))
    v))

(defun xide-chat--break-p (s i)
  "Non-nil when a line of cell text S may end before its character I.
That is after a space, or after the slashes, dashes or underscores
within a word (paths and names, but not the dashes of --all), or next to
a wide (Chinese) character; not before closing punctuation, nor after
opening punctuation."
  (let ((a (aref s (1- i))) (b (aref s i)))
    (and (not (memq b '(?\s ?\t)))
         (not (memq b xide-chat--no-line-start))
         (not (memq a xide-chat--no-line-end))
         (or (memq a '(?\s ?\t))
             (> (char-width b) 1) (> (char-width a) 1)
             (and (memq a '(?/ ?- ?_)) (not (eq a b))
                  (let ((k (1- i)))
                    (while (and (> k 0) (eq (aref s (1- k)) a)) (setq k (1- k)))
                    (and (> k 0) (not (memq (aref s (1- k)) '(?\s ?\t))))))))))

(defun xide-chat--wrap-cell (s width &optional cols)
  "Lines of cell text S at most WIDTH columns wide: a list of substrings.
A word that does not fit goes on to the next line; only a word wider
than WIDTH is broken.  COLS holds the columns each character takes, if
not those of `xide-chat--char-cols'."
  (let* ((cols (or cols (xide-chat--char-cols s))) (n (length s))
         (start 0) (i 0) (w 0) (brk nil) (lines nil))
    (while (< i n)
      (let ((c (aref cols i)))
        (if (and (> (+ w c) (+ width 0.01)) (> c 0) (> i start))
            ;; no room for this character: the line ends before it if it
            ;; may, else at the last break, else (a word wider than the
            ;; column) right here
            (let ((cut (if (or (memq (aref s i) '(?\s ?\t)) (xide-chat--break-p s i))
                           i
                         (or brk i))))
              (push (string-trim-right (substring s start cut)) lines)
              (setq start cut)
              (while (and (< start n) (memq (aref s start) '(?\s ?\t)))
                (setq start (1+ start)))
              (setq i (max i start) brk nil w 0)
              (let ((k start))
                (while (< k i) (setq w (+ w (aref cols k)) k (1+ k)))))
          (when (and (> i start) (xide-chat--break-p s i)) (setq brk i))
          (setq w (+ w c) i (1+ i)))))
    (nreverse (cons (substring s start) lines))))

(defun xide-chat--cell-paras (s)
  "Cell text S cut where it says <br>: a list of strings."
  (let ((out nil) (start 0) (case-fold-search t))
    (while (string-match "[ \t]*<br[ \t]*/?>[ \t]*" s start)
      (push (substring s start (match-beginning 0)) out)
      (setq start (match-end 0)))
    (nreverse (cons (substring s start) out))))

(defun xide-chat--cell-measure (s)
  "(WIDTHS . WORD) of cell text S: the widths of its paragraphs, and the
width of its widest piece that a line cannot break."
  (let ((widths nil) (word 0))
    (dolist (p (xide-chat--cell-paras s))
      (let ((cols (xide-chat--char-cols p)) (w 0) (run 0))
        (dotimes (i (length p))
          (let ((c (aref cols i)))
            (setq w (+ w c))
            (if (memq (aref p i) '(?\s ?\t))
                (setq run 0)
              (when (and (> i 0) (xide-chat--break-p p i)) (setq run 0))
              (setq run (+ run c) word (max word run)))))
        (push w widths)))
    (cons (nreverse widths) word)))

(defun xide-chat--cell-lines (m width)
  "Lines, about, of a cell measured M (`xide-chat--cell-measure') WIDTH wide."
  (let ((n 0))
    (dolist (p (car m) n)
      (setq n (+ n (max 1 (ceiling p (max 1 width))))))))

(defun xide-chat--table-widths (meas room)
  "Column widths of a table whose cells measure MEAS, in ROOM columns.
MEAS holds a list of cell measures (`xide-chat--cell-measure') per row.
Columns are as wide as their widest cell when the table then fits.
Otherwise it is narrowed one column at a time, where that adds the
fewest lines: not below the column's widest word while another column
can still give, never below what `xide-chat--table-min' allows."
  (let* ((k (apply #'max 1 (mapcar #'length meas)))
         (natural (make-vector k 0)) (words (make-vector k 0)))
    (dolist (row meas)
      (let ((i 0))
        (dolist (m row)
          (aset natural i (max (aref natural i) (ceiling (- (apply #'max 0 (car m)) 0.01))))
          (aset words i (max (aref words i) (ceiling (- (cdr m) 0.01))))
          (setq i (1+ i)))))
    (let* ((w (copy-sequence natural))
           ;; a space either side of each cell, a bar between two cells
           (excess (- (apply #'+ (append w nil)) (- room (1- (* 3 k)))))
           (rows (vconcat (mapcar #'vconcat meas)))
           (heights (make-vector (length rows) 1))
           (least (or (seq-find (lambda (n)
                                  (<= (apply #'+ (1- (* 3 k)) (mapcar (lambda (x) (min x n)) natural)) room))
                                xide-chat--table-min)
                      (car xide-chat--table-min))))
      (when (> excess 0)
        (dotimes (r (length rows))
          (let ((row (aref rows r)))
            (dotimes (i (length row))
              (aset heights r (max (aref heights r)
                                   (xide-chat--cell-lines (aref row i) (aref w i)))))))
        (while (> excess 0)
          (let (pick pick-cost pick-whole)
            (dotimes (i k)
              (let ((wi (aref w i)))
                (when (> wi (min (aref natural i) least))
                  (let ((whole (> wi (aref words i))) (cost 0))
                    (dotimes (r (length rows))
                      (let ((row (aref rows r)))
                        (when (< i (length row))
                          (setq cost (+ cost (max 0 (- (xide-chat--cell-lines (aref row i) (1- wi))
                                                       (aref heights r))))))))
                    (when (or (null pick)
                              (and whole (not pick-whole))
                              (and (eq whole pick-whole)
                                   (or (< cost pick-cost)
                                       (and (= cost pick-cost) (> wi (aref w pick))))))
                      (setq pick i pick-cost cost pick-whole whole))))))
            (if (not pick)
                (setq excess 0)         ; nothing left to give: it stays wider
              (aset w pick (1- (aref w pick)))
              (setq excess (1- excess))
              (dotimes (r (length rows))
                (let ((row (aref rows r)))
                  (when (< pick (length row))
                    (aset heights r (max (aref heights r)
                                         (xide-chat--cell-lines (aref row pick)
                                                                (aref w pick)))))))))))
      (append w nil))))

(defun xide-chat--table-rule (indent widths)
  "The thin line under a table's header, after INDENT, for columns WIDTHS."
  (concat indent (propertize (mapconcat (lambda (w) (make-string (+ w 2) ?─)) widths "┼")
                             'face `(:foreground ,(xide-c 'edge)))))

(defun xide-chat--table-row (cells widths lead indent header)
  "Text of a table row: CELLS in columns WIDTHS, on as many lines as the
longest cell needs.  The table starts at column LEAD of the window (line
prefix and INDENT included); the bars are put at their columns from
there.  HEADER cells are bold.  The outer bars are hidden."
  (let* ((k (length widths))
         (cols (let ((i -1))
                 (mapcar (lambda (w)
                           (setq i (1+ i))
                           (mapcan (lambda (p) (xide-chat--wrap-cell p w))
                                   (xide-chat--cell-paras (or (nth i cells) ""))))
                         widths)))
         (h (apply #'max 1 (mapcar #'length cols)))
         (bar (propertize "|" 'display (propertize "│" 'face `(:foreground ,(xide-c 'edge)))))
         (hide (propertize "|" 'display ""))
         (lines nil))
    (dotimes (j h)
      (let ((col 0) (parts nil))
        (push indent parts)
        (push hide parts)
        (dotimes (i k)
          (let ((seg (or (nth j (nth i cols)) "")))
            (when header
              (setq seg (copy-sequence seg))
              (add-face-text-property 0 (length seg) `(:foreground ,(xide-c 'fg) :weight bold)
                                      t seg))
            (push " " parts)
            (push seg parts)
            (setq col (+ col (nth i widths) 2))
            (if (= i (1- k))
                (progn (push " " parts) (push hide parts))
              (push (propertize " " 'display `(space :align-to (,(+ lead col) . width))) parts)
              (push bar parts)
              (setq col (1+ col)))))
        (push (apply #'concat (nreverse parts)) lines)))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun xide-chat--window-cols ()
  "Columns of text in the narrowest window showing this chat, or nil."
  (let ((ws (get-buffer-window-list (current-buffer) nil t)))
    (and ws (apply #'min (mapcar (lambda (w) (1- (or (xide-ui-cols w) 81))) ws)))))

(defun xide-chat--table-cols ()
  "Columns to draw this chat's tables for: those of its narrowest window,
else the ones it was drawn for, else those of the chat seen last."
  (let ((c (xide-chat--window-cols)))
    ;; (a chat fitted to other columns is so until `xide-chat--tables-check')
    (when c (setq xide-chat--cols (or xide-chat--cols c) xide-chat--last-cols c))
    (or c xide-chat--cols xide-chat--last-cols 79)))

(defun xide-chat--table-draw (tbl cols &optional again)
  "Draw table TBL for a window COLS columns wide, row by row in place.
Unless AGAIN, a table whose columns come out as they are stays as it is."
  (let ((widths (xide-chat--table-widths (plist-get tbl :meas)
                                         (- cols (plist-get tbl :lead)))))
    (plist-put tbl :cols cols)
    (when (or again (not (equal widths (plist-get tbl :widths))))
      (plist-put tbl :widths widths)
      (let* ((rows (plist-get tbl :rows))
             (header (and (eq (cadr rows) 'rule) (car rows)))
             (props (list 'line-prefix (plist-get tbl :line-prefix)
                          'wrap-prefix (plist-get tbl :wrap-prefix)))
             (inhibit-read-only t)
             (pos (marker-position (plist-get tbl :start))))
        (save-excursion
          (while (and rows pos)
            (let* ((spec (pop rows))
                   (v (get-text-property pos 'xide-table-row))
                   (end (next-single-property-change pos 'xide-table-row nil (point-max))))
              (if (not (and (eq (car-safe v) tbl) (eq (cdr v) spec)))
                  (setq pos nil)        ; not where it was drawn: leave it be
                (if (eq spec 'rule)
                    (put-text-property pos end 'display
                                       (xide-chat--table-rule (plist-get tbl :indent) widths))
                  (let ((text (xide-chat--table-row spec widths (plist-get tbl :lead)
                                                    (plist-get tbl :indent) (eq spec header))))
                    (add-text-properties 0 (length text) (append props (list 'xide-table-row v))
                                         text)
                    (goto-char pos)
                    (delete-region pos end)
                    (insert text)
                    (setq end (point))))
                (setq pos (and (< end (point-max)) (1+ end)))))))))))

(defun xide-chat--align-table ()
  "Draw the table whose row starts `xide-chat--table' holds, newest first.
The bars become faint lines (the outer ones vanish), the header turns
bold and its rule thin, and the columns fit the window."
  (let ((starts (nreverse xide-chat--table)))
    (setq xide-chat--table nil)
    (when starts
      (let* ((first (car starts))
             (indent (save-excursion
                       (goto-char first)
                       (make-string (skip-chars-forward " \t" (line-end-position)) ?\s)))
             (rows (mapcar (lambda (s)
                             (save-excursion
                               (goto-char s)
                               (if (looking-at xide-chat--rule-re) 'rule
                                 (mapcar (lambda (c) (xide-chat--cell-text (nth 1 c) (nth 2 c)))
                                         (xide-chat--row-cells s)))))
                           starts))
             (wp (or (get-text-property first 'wrap-prefix) ""))
             (tbl (list :start (copy-marker first) :rows rows
                        :meas (mapcar (lambda (r) (mapcar #'xide-chat--cell-measure r))
                                      (seq-filter #'consp rows))
                        :indent indent :lead (+ (string-width wp) (length indent))
                        :line-prefix (get-text-property first 'line-prefix) :wrap-prefix wp
                        :cols nil :widths nil)))
        (let ((inhibit-read-only t))
          (cl-mapc (lambda (s spec)
                     (save-excursion
                       (goto-char s)
                       (put-text-property s (line-end-position) 'xide-table-row (cons tbl spec))))
                   starts rows))
        (push tbl xide-chat--tables)
        (xide-chat--table-draw tbl (xide-chat--table-cols) t)
        (apply #'xide-chat--release starts)))))

(defun xide-chat--fit-step (pos &optional room)
  "Make the step on POS's line fit one row, with ROOM columns left behind it.
Its label goes, then directories do: …/ stands for the first ones of the
longest path.  The text stays whole, for the link, a search and a copy."
  (save-excursion
    (goto-char pos)
    (let* ((inhibit-read-only t) (beg (line-beginning-position)) (end (line-end-position))
           (at (text-property-not-all beg end 'xide-step nil))
           (over (and at (- (+ (string-width (or (get-text-property beg 'line-prefix) ""))
                               (string-width (buffer-substring-no-properties beg end)) (or room 0))
                            (xide-chat--table-cols))))
           (paths nil) longest)
      (while (and at (< at end))
        (let ((next (next-single-property-change at 'xide-step nil end))
              (part (get-text-property at 'xide-step)))
          (when (and part (get-text-property at 'display)) ; cut before: whole again
            (remove-text-properties at next '(display nil))
            (put-text-property at next 'face (get-text-property (1- next) 'face)))
          (when (and part (> over 0))
            (let ((text (buffer-substring-no-properties at next)))
              (if (eq part 'path)
                  ;; (it is shown from its FROMth letter on, COLS wide)
                  (push (list at text 0 (xide-path-cols text)) paths)
                (put-text-property at next 'display "")
                (cl-decf over (string-width text)))))
          (setq at next)))
      (while (when (and paths (> over 0))
               (setq longest nil)
               (dolist (p paths longest)
                 (when (and (or (null longest) (> (nth 3 p) (nth 3 longest)))
                            (xide-path-inner (nth 1 p) (nth 2 p)))
                   (setq longest p))))
        (pcase-let* ((`(,_ ,text ,from ,cols) longest)
                     (from (xide-path-inner text from)) (less (+ 2 (xide-path-cols text from))))
          (setf (nthcdr 2 longest) (list from less))
          (cl-decf over (- cols less))))
      (pcase-dolist (`(,at ,_ ,from ,_) paths)
        (when (> from 0)
          ;; the face is that of what is shown only: Emacs 29 underlines the
          ;; rest of a row that ends before a display string
          (let ((shown (propertize "…/" 'face (get-text-property at 'face))))
            (add-text-properties at (+ at from) (list 'face nil 'display shown))))))))

(defun xide-chat--fit-steps ()
  "Fit the steps of this chat to its window again (`xide-chat--fit-step')."
  (let ((pos (point-max)))
    (while (setq pos (previous-single-property-change pos 'xide-step))
      (when (get-text-property pos 'xide-step)
        (xide-chat--fit-step pos)
        (setq pos (save-excursion (goto-char pos) (line-beginning-position)))))))

(defun xide-chat--relayout-tables (cols)
  "Draw this chat's tables again for a window COLS columns wide."
  (setq xide-chat--cols cols)
  (let ((changed nil))
    (dolist (tbl xide-chat--tables)
      (unless (eql (plist-get tbl :cols) cols)
        (let ((before (plist-get tbl :widths)))
          (xide-chat--table-draw tbl cols)
          (unless (equal before (plist-get tbl :widths)) (setq changed t)))))
    ;; a folded reply counts its lines again
    (when changed
      (dolist (o (overlays-in (point-min) (point-max)))
        (when (overlay-get o 'xide-fold) (xide-chat--fold-render o))))))

(defvar xide-chat--tables-timer nil "Timer of a pending `xide-chat--tables-check'.")

(defun xide-chat--tables-check ()
  "Fit the chats on screen to their windows, whose size changed.
Tables are drawn again for another width; and a window that now has room
for more of a chat than was in it shows more, not blank space below."
  (setq xide-chat--tables-timer nil)
  (let ((done nil))
    (dolist (w (window-list-1 nil 'nomini t))
      (let ((b (window-buffer w)))
        (unless (memq b done)
          (push b done)
          (with-current-buffer b
            (when (derived-mode-p 'xide-chat-mode)
              (when-let* ((c (xide-chat--window-cols)))
                (setq xide-chat--last-cols c)
                (unless (eql c xide-chat--cols)
                  (if xide-chat--tables
                      (xide-chat--relayout-tables c)
                    (setq xide-chat--cols c))
                  (xide-chat--fit-steps))))))
        (with-current-buffer b
          (when (and (derived-mode-p 'xide-chat-mode)
                     (> (window-start w) (point-min))
                     (xide-chat--end-in-sight-p w) (xide-chat--follows-p w))
            (xide-chat--end-to-edge w)))))))

(defun xide-chat--tables-soon (&rest _)
  "Check soon whether the chats on screen still fit (`xide-chat--tables-check').
Run when windows change size or buffer and when XIDE zooms: a window
being dragged wider is checked once, when it stops."
  (when (timerp xide-chat--tables-timer) (cancel-timer xide-chat--tables-timer))
  (setq xide-chat--tables-timer (run-with-timer 0.2 nil #'xide-chat--tables-check)))

(add-hook 'window-size-change-functions #'xide-chat--tables-soon)
(add-hook 'window-buffer-change-functions #'xide-chat--tables-soon)
(add-hook 'xide-ui-zoom-hook #'xide-chat--tables-soon)

;;;; Tools

(defun xide-chat--tool-style (name)
  "(ICON VERB COLOR LOUD) for tool NAME; LOUD tools are drawn bright."
  (pcase name
    ;; steps of the work, a shade under the prose: the files they touch and
    ;; their diffs carry the color, a question for you is amber
    ("read_file" '("·" "Read" faint nil)) ("list_files" '("·" "List" faint nil))
    ("grep" '("·" "Search" faint nil))
    ("edit_file" '("✎" "Edit" dim t)) ("write_file" '("✎" "Write" dim t))
    ("run_shell" '("$" "Run" dim t)) ("ask_user" '("?" "Ask" amber t))
    ("ExitPlanMode" '("☰" "Plan" amber t))
    ;; what it asks a language server in your Emacs (xide-code.el)
    ("definition" '("·" "Find" faint nil)) ("references" '("·" "Uses" faint nil))
    ("diagnostics" '("·" "Errors" faint nil))
    ("ToolSearch" '("·" "Tools" faint nil))
    ;; a subagent of Claude Code's own: how far it is stands behind it
    ((or "Agent" "Task") '("◇" "Agent" dim t))
    ((or "TodoWrite" "TaskCreate" "TaskUpdate" "TaskList" "TaskGet") '("☰" "Tasks" faint nil))
    ;; a lead's tools (xide-lead.el): looking is quiet, acting on agents is not
    ("fleet" '("◆" "Fleet" faint nil)) ("agent_log" '("·" "Log" faint nil))
    ("agent_diff" '("·" "Diff" faint nil)) ("merge_preview" '("⇢" "Merge?" dim nil))
    ("wait_for_agents" '("◷" "Wait" dim nil))
    ("tell_agent" '("➜" "Tell" dim t)) ("stop_agent" '("■" "Stop" dim t))
    ("merge_agents" '("⇢" "Merge" dim t))
    (_ (list "·" (or name "tool") 'dim nil))))

(defun xide-chat--names (v)
  "Agent names V (a vector, a list or one string) as one string."
  (if (stringp v) v (mapconcat (lambda (x) (format "%s" x)) v ", ")))

(defun xide-chat--tool-target (call)
  "What CALL works on, as one short string."
  (let ((in (plist-get call :input)))
    (pcase (plist-get call :name)
      ((or "read_file" "edit_file" "write_file") (alist-get 'path in))
      ("list_files" (or (alist-get 'path in) "."))
      ("grep" (string-trim (format "/%s/ %s" (alist-get 'pattern in) (or (alist-get 'path in) ""))))
      ("run_shell" (alist-get 'command in))
      ("ask_user" (or (alist-get 'label in) (alist-get 'question in)))
      ("ExitPlanMode" (xide-agent-plan-title (format "%s" (or (alist-get 'plan in) ""))))
      ((or "definition" "references") (format "%s" (or (alist-get 'symbol in) "")))
      ("diagnostics" (or (alist-get 'path in) "in its changes"))
      ;; select:mcp__xide__references,WebFetch -> references, WebFetch
      ("ToolSearch" (let ((query (format "%s" (or (alist-get 'query in) ""))))
                      (if (not (string-prefix-p "select:" query)) (xide-truncate query 70)
                        (mapconcat (lambda (name) (replace-regexp-in-string "\\`mcp__.+?__" "" (string-trim name)))
                                   (split-string (substring query 7) "," t) ", "))))
      ((or "Agent" "Task")
       (let ((type (alist-get 'subagent_type in)))
         (concat (xide-truncate (xide-agent-flat (or (alist-get 'description in) (alist-get 'prompt in) "")) 70)
                 (if (member type '(nil "" "general-purpose")) "" (format " (%s)" type)))))
      ("TodoWrite"
       (let ((ts (append (alist-get 'todos in) nil)))
         (format "%s, %d done" (xide-count (length ts) "task")
                 (seq-count (lambda (x) (equal (alist-get 'status x) "completed")) ts))))
      ("TaskCreate" (or (alist-get 'subject in) (alist-get 'description in)))
      ("TaskUpdate" (format "#%s%s" (alist-get 'taskId in)
                            (if (alist-get 'status in) (concat " → " (alist-get 'status in)) "")))
      ("fleet" "every agent")
      ((or "agent_log" "agent_diff" "stop_agent") (format "%s" (or (alist-get 'agent in) "")))
      ;; one line: an approval shows the whole message under it
      ("tell_agent" (format "%s: %s" (or (alist-get 'agent in) "")
                            (xide-truncate (string-trim (replace-regexp-in-string
                                                         "[\n\r]+" " " (format "%s" (or (alist-get 'message in) ""))))
                                           40)))
      ((or "merge_preview" "merge_agents")
       (concat (xide-chat--names (alist-get 'agents in))
               (if (alist-get 'into in) (format " → %s" (alist-get 'into in)) "")))
      ("wait_for_agents" (xide-chat--names (alist-get 'agents in)))
      (_ (xide-truncate (if (consp in)
                            (mapconcat (lambda (kv) (format "%s" (cdr kv))) in " ")
                          (format "%s" (or in "")))
                        70)))))

(defun xide-chat-call-text (call)
  "What CALL does, in a few words, like Run npm test or Edit src/form.tsx."
  (format "%s %s" (nth 1 (xide-chat--tool-style (plist-get call :name)))
          (or (ignore-errors (xide-chat--tool-target call)) "")))

(defun xide-chat--tool-line (call &optional targets)
  "One line for CALL; TARGETS, when given, are the merged targets of a read group."
  (pcase-let* ((`(,icon ,verb ,color ,loud) (xide-chat--tool-style (plist-get call :name)))
               (filep (member (plist-get call :name) '("read_file" "edit_file" "write_file")))
               (link (lambda (tg)
                       (if (and filep tg (not (string-empty-p tg)))
                           (let ((s (xide-chat--file-button
                                     tg tg (and (equal (plist-get call :name) "edit_file")
                                                (alist-get 'new_string (plist-get call :input))))))
                             ;; one that leads out of the agent's folder always shows whole
                             (if (string-match-p "\\`\\(?:[/~]\\|\\.\\./\\)" tg) s
                               (propertize s 'xide-step 'path)))
                         (or tg ""))))
               (target (if targets
                           (let* ((shown (seq-take targets 4))
                                  (more (- (length targets) (length shown))))
                             (concat (mapconcat link shown ", ")
                                     (if (> more 0) (format ", +%d more" more) "")))
                         (funcall link (xide-chat--tool-target call))))
               (purpose (and (member (plist-get call :name) '("edit_file" "write_file"))
                             (alist-get 'purpose (plist-get call :input)))))
    (concat (xide-p icon color) " "
            (xide-p (format "%-6s" verb) color) " "
            (let ((s (copy-sequence target)))
              (add-face-text-property 0 (length s)
                                      `(:foreground ,(xide-c (if loud (xide-mix 'fg 'dim 0.25) 'dim)))
                                      t s)
              s)
            (if purpose (propertize (xide-p (concat "  · " purpose) 'faint) 'xide-step 'label) ""))))

(defun xide-chat--merge-key (call)
  "Verb under which CALL shares a line with the calls just before it, or nil."
  (and (not (nth 3 (xide-chat--tool-style (plist-get call :name))))
       (nth 1 (xide-chat--tool-style (plist-get call :name)))))

(defun xide-chat--set-group (group)
  "GROUP is this transcript's last line of merged calls now (nil: none)."
  (xide-chat--release (nth 1 xide-chat--group) (nth 2 xide-chat--group))
  (setq xide-chat--group group))

(defvar-local xide-chat--subs nil
  "Subagents that are out: (CALL-ID . OVERLAY), behind the step that sent each.")

(defun xide-chat--forget-call (agent &optional id)
  "The result of call ID of AGENT is in (nil: no more results come)."
  (xide-chat--in agent
    (when xide-chat--calls
      (if (null id)
          (progn (maphash (lambda (_ cell) (xide-chat--release (car cell))) xide-chat--calls)
                 (clrhash xide-chat--calls)
                 (mapc (lambda (sub) (delete-overlay (cdr sub))) xide-chat--subs)
                 (setq xide-chat--subs nil))
        (xide-chat--release (car (gethash id xide-chat--calls)))
        (remhash id xide-chat--calls)))))

(defun xide-chat--sub-step (agent call now)
  "Say behind the step CALL of AGENT how far the subagent it sent out is.
NOW is a plist, see `xide-cc--sent-out'.  What changes all the time is no
part of the text; how it ended is."
  (let* ((id (plist-get call :id)) (n (or (plist-get now :steps) 0)) (end (plist-get now :end))
         (secs (plist-get now :seconds)) (steps (and (> n 0) (xide-count n "step"))))
    (xide-chat--in agent
      (when-let* ((m (and xide-chat--calls (car (gethash id xide-chat--calls)))) ((marker-buffer m)))
        (let ((o (cdr (assoc id xide-chat--subs))))
          (cond
           (end (when o (delete-overlay o))
                (setq xide-chat--subs (assoc-delete-all id xide-chat--subs)))
           (steps
            (unless o
              (push (cons id (setq o (make-overlay m m))) xide-chat--subs))
            (let ((room (save-excursion
                          (goto-char m)
                          (- (or (xide-chat--table-cols) 80) 6 (string-width steps)
                             (string-width (or (get-text-property (line-beginning-position) 'line-prefix) ""))
                             (string-width (buffer-substring-no-properties (line-beginning-position) m)))))
                  (doing (plist-get now :now)))
              ;; (one row, whatever it does: what is below stays where it is)
              (overlay-put o 'after-string
                           (xide-p (concat "  " steps
                                           (if (and doing (> room 8)) (concat " · " (xide-truncate (xide-agent-flat doing) room)) ""))
                                   'faint))))))))
    (when end
      (xide-chat--append-to-call
       agent id
       (concat "  " (pcase end
                      ("completed" (xide-p "✔" (xide-sem 'ok) :weight 'bold))
                      ((or "stopped" "killed") (xide-p "■ stopped" 'dim))
                      (_ (xide-p (concat "✗ " end) 'red)))
               (xide-p (mapconcat (lambda (s) (concat " " s))
                                  (delq nil (list steps (and steps secs "·") (and secs (xide-format-duration secs)))) "")
                       'dim)))
      (xide-chat--forget-call agent id))))

(defun xide-chat--tool (agent call)
  "Show tool CALL of AGENT: quiet reads in a row share one line."
  (xide-chat--close-prose agent)
  (xide-chat--clear-transient agent)
  (xide-chat--in agent
    (unless xide-chat--calls (setq xide-chat--calls (make-hash-table :test #'equal)))
    (when xide-chat--turn (cl-incf (plist-get xide-chat--turn :tools))))
  (let* ((g (xide-chat--in agent xide-chat--group))
         (merge (and g (xide-chat--merge-key call)
                     (equal (nth 0 g) (xide-chat--merge-key call))
                     (xide-chat--in agent (= (nth 2 g) xide-chat--out))
                     (not (xide-chat--in agent xide-chat--transient)))))
    (if merge
        (let ((targets (append (nth 3 g) (list (xide-chat--tool-target call)))))
          (xide-chat--in agent
            (let ((inhibit-read-only t))
              (delete-region (nth 1 g) (nth 2 g))))
          (xide-chat--put agent (concat (xide-chat--tool-line call targets) "\n")
                          (xide-chat--text-col) (xide-chat--result-col))
          (xide-chat--in agent
            (let ((inhibit-read-only t)) (xide-chat--link-paths (nth 1 g) xide-chat--out))
            (xide-chat--fit-step (nth 1 g)))
          (xide-chat--in agent
            (setf (nth 3 xide-chat--group) targets)
            (set-marker (nth 2 xide-chat--group) xide-chat--out)))
      (xide-chat--open agent 'tool)
      (let ((beg (xide-chat--in agent (copy-marker xide-chat--out))))
        (xide-chat--put agent (xide-chat--tool-line call) (xide-chat--text-col) (xide-chat--result-col))
        ;; paths in a command or a search: links too
        (xide-chat--in agent
          (let ((inhibit-read-only t)) (xide-chat--link-paths beg xide-chat--out))
          ;; (with room for its mark: a row does not change once you read it)
          (xide-chat--fit-step beg (string-width (xide-chat--edit-mark call)))
          (when (plist-get call :id)
            (puthash (plist-get call :id) (cons (copy-marker xide-chat--out) call) xide-chat--calls)))
        (xide-chat--put agent "\n")
        (xide-chat--in agent
          (if (xide-chat--merge-key call)
              (xide-chat--set-group
               (list (xide-chat--merge-key call) beg (copy-marker xide-chat--out)
                     (list (xide-chat--tool-target call))))
            (xide-chat--set-group nil)
            (when (xide-agent-plan call)
              (setq xide-chat--plan-beg (xide-chat--move-marker xide-chat--plan-beg beg)))
            (xide-chat--release beg)))
        (when-let* ((plan (xide-agent-plan call))) (xide-chat--plan agent call plan))))))

(defun xide-chat--plan (agent call plan)
  "Show PLAN, which CALL of AGENT hands in, under its step.
It is there to be read: all of it, until you have answered to it."
  (let ((xide-chat-fold-long
         (and (or (eq (xide-agent-mode agent) 'yolo) ; (nobody is asked about it)
                  (seq-some (lambda (m) (seq-some (lambda (r) (equal (plist-get r :id) (plist-get call :id)))
                                                  (plist-get m :results)))
                            (xide-agent-messages agent)))
              xide-chat-fold-long))
        ;; its heading stands in the step
        (text (string-trim (replace-regexp-in-string "\\`[ \t\n\r]*#+[ \t].*" "" plan) "[ \t\r]*\n+")))
    (unless (string-empty-p text)
      (xide-chat--open agent 'prose)
      (xide-chat--begin-prose agent)
      (xide-chat--prose agent (concat (string-trim-right text) "\n"))
      (xide-chat--close-prose agent))))

(defun xide-chat--count-lines (s)
  (if (or (null s) (string-empty-p s)) 0 (length (split-string (string-trim-right s "\n") "\n"))))

(defun xide-chat--edit-mark (call)
  "What is put behind the step of CALL once it is done, \"\" if it is no edit."
  (let* ((in (plist-get call :input))
         (lines (lambda (key sign color)
                  (xide-p (format "%s%d" sign (xide-chat--count-lines (alist-get key in))) color)))
         ;; added first, then removed: like the fleet cards and the git panel
         (stat (pcase (plist-get call :name)
                 ("write_file" (funcall lines 'content "+" 'lime))
                 ("edit_file" (concat (funcall lines 'new_string "+" 'lime) " "
                                      (funcall lines 'old_string "−" 'red))))))
    (if stat (concat "  " (xide-p "✔" (xide-sem 'ok) :weight 'bold) " " stat) "")))

(defun xide-chat--append-to-call (agent id text)
  "Put TEXT at the end of the line of call ID; nil when that line is gone."
  (xide-chat--in agent
    (when-let* ((cell (and xide-chat--calls id (gethash id xide-chat--calls)))
                (m (car cell)))
      (when (marker-buffer m)
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char m)
            (insert (propertize text 'wrap-prefix (get-text-property (1- m) 'wrap-prefix)))
            (xide-chat--fit-step m)))
        t))))

(defun xide-chat--tool-result (agent call content errorp)
  "Show the result CONTENT of CALL (ERRORP when it failed)."
  (let* ((id (plist-get call :id))
         (known (xide-chat--in agent (and xide-chat--calls id (cdr (gethash id xide-chat--calls)))))
         (name (or (plist-get call :name) (plist-get known :name))) said)
    (cond
     ;; what you said to its plan is a message of yours like any other
     ((setq said (and errorp (xide-agent-plan-remarks content)))
      (xide-chat--user-block agent said (and (xide-chat--in agent (plist-get xide-chat--turn :start))
                                             (format-time-string "%H:%M"))))
     ((and (equal name "ExitPlanMode") (or (not errorp) (equal content xide-agent-plan-refused)))
      (xide-chat--append-to-call agent id (concat "  " (if errorp (xide-p "✗ not approved" 'red)
                                                         (xide-p "✔ approved" (xide-sem 'ok))))))
     ;; (that you skipped a question is told to the model as an error)
     ((and errorp (not (equal content xide-agent-no-answer)))
      (xide-chat--open agent 'tool)
      (xide-chat--put agent (concat (xide-p (concat "✗ " (xide-truncate (string-trim (or content "")) 200)) 'red)
                                    "\n")
                      (xide-chat--result-col)))
     ((equal name "run_shell")
      (let ((out (string-trim-right (or content ""))))
        (if (or (string-empty-p out)
                ;; (what it says then is for the model)
                (string-prefix-p "Command running in background with ID: " out))
            (xide-chat--append-to-call agent id (concat "  " (if (string-empty-p out) (xide-p "✔" 'lime :weight 'bold)
                                                               (xide-p "⚙ in the background" 'dim))))
          (xide-chat--open agent 'tool)
          (let ((beg (xide-chat--in agent (copy-marker xide-chat--out))))
            (xide-chat--put agent
                            (concat (xide-p (string-join (last (split-string out "\n") 8) "\n") 'dim) "\n")
                            (concat (xide-chat--result-col) (xide-p "│ " 'faint)))
            (xide-chat--in agent
              (let ((inhibit-read-only t))
                (xide-chat--link-paths beg xide-chat--out))
              (xide-chat--release beg))))))
     ((equal (plist-get (or known call) :cc-name) "AskUserQuestion")
      (xide-chat--open agent 'tool)
      (xide-chat--put agent (concat (xide-chat--answers (or known call) (or content "")) "\n")
                      (xide-chat--result-col)))
     ;; what a lead's merge or message did: a few lines under its step
     ((member name '("merge_preview" "merge_agents" "tell_agent" "stop_agent" "wait_for_agents"))
      (let ((out (string-trim (or content ""))))
        (unless (string-empty-p out)
          (xide-chat--open agent 'tool)
          (xide-chat--put agent
                          (concat (xide-p (string-join (seq-take (split-string out "\n") 12) "\n") 'dim) "\n")
                          (concat (xide-chat--result-col) (xide-p "│ " 'faint))))))
     ((member name '("edit_file" "write_file"))
      (unless (xide-chat--append-to-call agent id (xide-chat--edit-mark (or known call)))
        (xide-chat--open agent 'tool)
        (xide-chat--put agent (concat (xide-p (if (xide-cockpit-p) "✔ " "✓ ") 'lime :weight 'bold)
                                      (xide-p (or content "") 'dim) "\n")
                        (xide-chat--result-col)))))
    ;; (a subagent goes on after that: see `xide-chat--sub-step')
    (unless (or (null id) (and (not errorp) (member name '("Agent" "Task"))))
      (xide-chat--forget-call agent id))))

;;;; Approval

(defun xide-chat--first-lines (s n)
  "List of the first N lines of S (nil: none), and how many more there are."
  (let ((ls (and s (not (string-empty-p s)) (split-string (string-remove-suffix "\n" s) "\n"))))
    (if (> (length ls) n) (append (seq-take ls n) (list (format "… %d more lines" (- (length ls) n)))) ls)))

(defun xide-chat--clip-lines (s n)
  "The first N lines of S, and how many more there are, as one string."
  (string-join (xide-chat--first-lines (string-trim-right s) n) "\n"))

(defun xide-chat--diff-preview (call rail)
  "Short preview of the change CALL would make, on RAIL."
  (let ((in (plist-get call :input))
        (line (lambda (sign l color)
                (propertize (concat (xide-p sign color :weight 'bold) " " (xide-p l color) "\n")
                            'line-prefix rail 'wrap-prefix rail))))
    (pcase (plist-get call :name)
      ("edit_file"
       (concat (mapconcat (lambda (l) (funcall line "−" l 'red))
                          (xide-chat--first-lines (alist-get 'old_string in) 15) "")
               (mapconcat (lambda (l) (funcall line "+" l 'lime))
                          (xide-chat--first-lines (alist-get 'new_string in) 25) "")))
      ("write_file"
       (mapconcat (lambda (l) (funcall line "+" l 'lime)) (xide-chat--first-lines (alist-get 'content in) 20) ""))
      ("run_shell"
       (propertize (concat (xide-p (concat "why: " (or (alist-get 'purpose in) "")) 'dim) "\n")
                   'line-prefix rail 'wrap-prefix rail))
      ;; a lead's message to an agent: all of it, before it goes
      ("tell_agent"
       (mapconcat (lambda (l) (propertize (concat (xide-p l 'fg) "\n") 'line-prefix rail 'wrap-prefix rail))
                  (xide-chat--first-lines (format "%s" (or (alist-get 'message in) "")) 20) ""))
      (_ ""))))

(defun xide-chat--button (label fg bg action help)
  "Insert a chip button LABEL running ACTION."
  ;; (no-break spaces: in a narrow window it goes to the next row as a whole)
  (insert-text-button (string-replace " " "\u00a0" (concat " " label " "))
                      'action (lambda (_) (funcall action))
                      'follow-link t 'help-echo help
                      'face (xide-ui--on-color bg fg))
  (insert " "))

(defun xide-chat--band (color &optional indent)
  "Left band prefix in COLOR, on a tint of COLOR, with INDENT columns after it."
  (propertize (concat " ▌ " (make-string (or indent 0) ?\s))
              'face `(:foreground ,(xide-c color) :background ,(xide-mix 'bg color 0.10)
                                  :weight bold)))

(defun xide-chat--user-bg ()
  "Backdrop of your messages: a few percent lighter than the console."
  (xide-mix 'bg 'fg 0.08))

(defun xide-chat--user-band (&optional height)
  "Left edge of your messages: a blue bar on their backdrop.
With HEIGHT, the edge of a thin padding line: the backdrop only."
  (propertize (if height "   " " ▌ ")
              'face `(:foreground ,(xide-c 'blue) :background ,(xide-chat--user-bg)
                                  :weight bold ,@(and height (list :height height)))))

(defun xide-chat--user-tint (s)
  "S on the full-width backdrop of your messages."
  (let ((s (copy-sequence s)))
    (add-face-text-property 0 (length s) `(:background ,(xide-chat--user-bg) :extend t) t s)
    s))

(defun xide-chat--user-pad ()
  "A thin line of your message's backdrop: air above and below its text."
  (propertize "\n" 'face `(:background ,(xide-chat--user-bg) :extend t :height 0.5)))

(defun xide-chat--tint (s color)
  "S on a full-width tint of COLOR."
  (let ((s (copy-sequence s)))
    (add-face-text-property 0 (length s) `(:background ,(xide-mix 'bg color 0.10) :extend t) t s)
    s))

(defconst xide-chat--approval-title "▲ APPROVAL REQUIRED" "Start of an approval's card.")

(defun xide-chat--show-approval (agent call)
  "Show the approval card for CALL of AGENT.
Its text is that of a step like the others, but for the title and the
buttons.  What sets it off lies over that: see `xide-chat--approval-done'."
  (xide-chat--close-prose agent)
  (xide-chat--open agent 'approval)
  (let* ((col (xide-chat--text-col)) (tint `(:background ,(xide-mix 'bg 'magenta 0.10) :extend t))
         (guard (cdr (xide-agent--guard agent call))) (by (plist-get call :by))
         (part (lambda (indent text)
                 (let* ((s (point)) (rail (xide-chat--band 'magenta indent))
                        (o (progn (insert text) (make-overlay s (point) nil t))))
                   (overlay-put o 'face tint)
                   (overlay-put o 'line-prefix rail)
                   (overlay-put o 'wrap-prefix rail)
                   o))))
    (xide-chat--at-out agent
      (let* ((beg (copy-marker (point)))
             (head (funcall part 2 (propertize
                                    (concat (xide-p xide-chat--approval-title 'magenta :weight 'bold) "   "
                                            (xide-chat--tool-line call) "\n"
                                            (and by (xide-p (format "asked by its subagent: %s\n" by) 'dim))
                                            (and guard (concat (xide-p (concat "⚠ " guard) 'amber :weight 'bold) "\n")))
                                    'line-prefix col 'wrap-prefix col)))
             (body (funcall part 4 (xide-chat--diff-preview call (concat col "  "))))
             (s (point)))
        ;; (an answer for its own call only: a click may come late)
        (xide-chat--button "y APPROVE" 'bg 'lime (lambda () (xide-agent-approve agent nil call))
                           "Run it (C-c C-y)")
        (xide-chat--button "a ALWAYS" 'bg 'cyan (lambda () (xide-agent-approve agent t call))
                           (if guard "Never ask again for this file, nor for others in the project (C-c C-a)"
                             "Never ask again for this tool in this agent (C-c C-a)"))
        (xide-chat--button "n DENY" 'bg 'red (lambda () (xide-agent-deny agent nil call))
                           "Refuse (C-c C-n) - or just type new instructions")
        (insert "\n")
        (add-face-text-property s (point) tint t)
        (dolist (p '(line-prefix wrap-prefix)) (put-text-property s (point) p (xide-chat--band 'magenta 2)))
        (setq xide-chat--card (list call beg (copy-marker (point)) head body))))))

(defun xide-chat--approval-done (agent)
  "Once AGENT waits for its approval no more, the card is a step like others.
It says whether you approved, and has no buttons."
  (xide-chat--in agent
    (pcase-let ((`(,call ,beg ,end ,head ,body) xide-chat--card))
      (when (and call (not (eq call (xide-agent-pending-call agent))))
        (setq xide-chat--card nil)
        (let ((inhibit-read-only t) (col (xide-chat--text-col)))
          (save-excursion
            ;; the lines between stay where they are: you may be reading them
            (delete-region (overlay-end body) end)
            (goto-char beg)
            (delete-char (length xide-chat--approval-title))
            (insert (propertize (if (plist-get call :approved) (xide-p "✔ approved" (xide-sem 'ok))
                                  (xide-p "✗ not approved" 'red))
                                'line-prefix col 'wrap-prefix col))))
        (delete-overlay head)
        (delete-overlay body)
        (xide-chat--release beg end)))))

;;;; Questions with options
;;
;; What Claude Code asks you to choose stands on a card at the end of the
;; transcript, right above the input box, until it has your answer: click
;; an option, press C-c and its number, or type the number, or your own
;; words, in the box.  Then the card goes, and question and answer are a
;; line of the transcript.

(defvar xide-chat-question-map
  (let ((m (make-sparse-keymap)))
    (dolist (k '([mouse-1] [mouse-2] "\r" [return])) (define-key m k #'xide-chat-pick))
    m)
  "Keys on a row of a question's card.")

(defun xide-chat--insert-question (call)
  "Insert the card of the questions CALL asks you at point."
  (let* ((tint `(:background ,(xide-mix 'bg 'amber 0.10)))
         (pad (lambda (n) (propertize (make-string n ?\s) 'face tint)))
         (rail (concat (xide-chat--band 'amber) (funcall pad 2)))
         (qs (xide-agent-questions call)) (answers (plist-get call :answers))
         (left (length (xide-agent-unanswered call)))
         (at (xide-agent-question-at call))
         (digits (if (> (length (xide-agent-options call)) 9) 2 1))
         ;; what stands under an option starts below its label
         (under (concat rail (funcall pad (+ digits 4))))
         (start (point)) (n 0) (i 0)
         (line (lambda (s &optional wrap)
                 (insert (propertize (concat s "\n") 'line-prefix rail 'wrap-prefix (or wrap rail)))))
         ;; a row that chooses PICK (see `xide-chat-pick') when it is clicked
         (row (lambda (cap on text pick help)
                (let ((s (point)))
                  (funcall line (concat (funcall pad 1)
                                        (xide-chip cap (if on 'bg 'amber) (if on 'lime (xide-mix 'bg 'amber 0.26)))
                                        " " text)
                           under)
                  (add-text-properties s (1- (point))
                                       `(xide-pick ,pick mouse-face (:background ,(xide-mix 'bg 'amber 0.22))
                                                   help-echo ,help keymap ,xide-chat-question-map)))))
         (gap (lambda () (insert (propertize "\n" 'face '(:height 0.5)
                                             'line-prefix (propertize "   " 'face `(:height 0.5 ,@tint)))))))
    (funcall line (concat (xide-p (if (cdr qs) (format "? %d QUESTIONS" (length qs)) "? QUESTION")
                                  'amber :weight 'bold)
                          (cond ((null (cdr qs)) (xide-p (concat "   " (alist-get 'header (car qs))) 'dim))
                                ((< left (length qs)) (xide-p (format "   %d answered" (- (length qs) left)) 'dim))
                                (t ""))))
    (dolist (q qs)
      (let* ((cell (aref answers i)) (words (cdr cell)) (head (or (alist-get 'header q) "")) (here i))
        (when (> i 0) (funcall gap))
        (funcall line (concat (if (or (null (cdr qs)) (string-empty-p head)) ""
                                (xide-p (concat head "  ") 'amber))
                              (xide-p (alist-get 'question q) 'fg :weight 'bold)
                              (if (xide-agent-multi-p q) (xide-p "  any number of these" 'dim) "")))
        (seq-do-indexed
         (lambda (o j)
           (setq n (1+ n))
           (let ((on (memq j (car cell))) (desc (or (alist-get 'description o) ""))
                 (sketch (string-trim-right (or (alist-get 'preview o) "")))
                 (edge (concat under (xide-p "│ " 'faint :background (plist-get tint :background)))))
             (funcall row (format (if (= digits 2) "%2d" "%d") n) on
                      (concat (xide-p (or (alist-get 'label o) "") (if on 'lime 'fg) :weight 'bold)
                              (if on (xide-p " ✔" 'lime :weight 'bold) "")
                              (if (string-empty-p desc) "" (xide-p (concat "  " desc) 'dim)))
                      n (format "%s: C-c %d, or type %d" (if on "Take it back" "Choose this") n n))
             (unless (string-empty-p sketch)
               (insert (propertize (concat (xide-p (xide-chat--clip-lines sketch 40) 'dim) "\n")
                                   'line-prefix edge 'wrap-prefix edge)))))
         (alist-get 'options q))
        ;; what you type answers this one
        (funcall row (format (if (= digits 2) "%2s" "%s") "…") words
                 (cond (words (xide-p (concat words " ✔") 'lime :weight 'bold))
                       ((and (= at here) (or (> left 0) (null (cdr qs)) (plist-get call :at)))
                        (xide-p "or your own answer: type it below" 'dim))
                       (t (xide-p "or your own answer" 'dim)))
                 (cons 'words here) (if words "Change what you wrote" "Type your own answer to this one"))
        (setq i (1+ i))))
    (funcall gap)
    (let ((s (point)))
      ;; one choice is an answer by itself: there is nothing to send then
      (when (or (cdr qs) (xide-agent-multi-p (car qs)))
        (xide-chat--button (if (and (> left 0) (< left (length qs)))
                               (format "y SEND %d OF %d" (- (length qs) left) (length qs))
                             "y SEND")
                           'bg (if (> left 0) 'dim 'lime)
                           (lambda () (xide-chat-answer xide-chat--agent))
                           "Send what you chose (C-c C-y, or C-c C-c in the empty input box)"))
      (xide-chat--button "n SKIP" 'bg 'dim (lambda () (xide-agent-deny xide-chat--agent nil call))
                         "Leave it to the agent (C-c C-n)")
      (put-text-property s (point) 'line-prefix rail)
      (insert "\n"))
    (add-face-text-property start (point) `(,@tint :extend t) t)))

(defun xide-chat--insert-plan (call)
  "Insert the card under the plan that CALL hands in: what becomes of it."
  (let* ((agent xide-chat--agent) (modes (xide-agent-plan-modes agent)) (start (point))
         (rail (xide-chat--band 'amber 2))
         (help (lambda (mode key)
                 (format "It goes on in %s mode (%s): %s" mode key (alist-get mode xide-modes)))))
    (insert (xide-p "▲ THE PLAN WAITS FOR YOU" 'amber :weight 'bold)
            (xide-p "   approve it, or type what to change" 'dim) "\n")
    ;; (an answer for its own call only: a click may come late)
    (xide-chat--button (concat "y APPROVE, " (upcase (xide-agent-plan-go (car modes)))) 'bg 'lime
                       (lambda () (xide-agent-approve agent nil call)) (funcall help (car modes) "C-c C-y"))
    (xide-chat--button (concat "a APPROVE, " (upcase (xide-agent-plan-go (cadr modes)))) 'bg 'cyan
                       (lambda () (xide-agent-approve agent t call)) (funcall help (cadr modes) "C-c C-a"))
    (xide-chat--button "n NOT THIS PLAN" 'bg 'red (lambda () (xide-agent-deny agent nil call))
                       "Nothing is changed (C-c C-n) - or just type what to change")
    (insert "\n")
    (add-text-properties start (point) `(line-prefix ,rail wrap-prefix ,rail))
    (add-face-text-property start (point) `(:background ,(xide-mix 'bg 'amber 0.10) :extend t) t)))

(defun xide-chat--asks (agent)
  "The call of AGENT that has a card of its own until you answer it, or nil:
what it asks you, or its plan."
  (let ((call (xide-agent-pending-call agent)))
    (and (or (xide-agent-questions call) (xide-agent-plan call)) call)))

(defun xide-chat--card-from-top (w)
  "Show what waits for you at the end of this chat from its top in window W.
Nil, and nothing is done, when W has room for all of it, or nothing waits."
  (when xide-chat--asking
    (let ((top (or (and (xide-agent-plan xide-chat--asking) xide-chat--plan-beg
                        (marker-position xide-chat--plan-beg))
                   (1+ xide-chat--out))))
      (when (> (cdr (window-text-pixel-size w top (point-max))) (window-body-height w t))
        (set-window-point w top)
        (set-window-start w top)
        t))))

(defun xide-chat--shown (w)
  "A chat has come into window W: what waits for you there shows from its top."
  (with-current-buffer (window-buffer w) (xide-chat--card-from-top w)))

(defun xide-chat--show-question (agent)
  "Show the card of what AGENT asks you, as your answers are now.
It asks questions, or whether to carry out its plan.  Once it asks you
nothing, take the card away."
  (xide-chat--in agent
    (when-let* ((call (xide-chat--asks agent)) ((not (eq call xide-chat--asking))))
      (xide-chat--clear-transient agent)
      (xide-chat--close-prose agent))
    (let* ((inhibit-read-only t) (call (xide-chat--asks agent))
           (again (and call (eq call xide-chat--asking)))
           (out (marker-position xide-chat--out)) (here (point))
           (views (mapcar (lambda (w) (list w (window-start w) (window-point w)))
                          (append (xide-chat--following)
                                  ;; you have read the plan: now what comes of it
                                  (and (not again) (xide-agent-plan xide-chat--asking) xide-chat--plan-beg
                                       (seq-filter (lambda (w) (>= (window-start w) xide-chat--plan-beg))
                                                   (get-buffer-window-list nil nil t)))))))
      (delete-region out (point-max))
      (when call
        (set-marker-insertion-type xide-chat--out nil)
        (save-excursion
          (goto-char out)
          (insert (propertize "\n" 'face '(:height 0.5) 'line-prefix (xide-chat--half-rail)))
          (if (xide-agent-plan call) (xide-chat--insert-plan call) (xide-chat--insert-question call)))
        (set-marker-insertion-type xide-chat--out t))
      (setq xide-chat--asking call)
      (when (>= here out) (goto-char (if again (min here (point-max)) (point-max))))
      ;; windows at the end stay there, one that shows the card shows the same
      ;; part of it when it is drawn again
      (pcase-dolist (`(,w ,start ,pt) views)
        (cond (again (set-window-point w (min pt (point-max)))
                     (set-window-start w start t))
              ;; what is higher than the window is read from its top
              ((xide-chat--card-from-top w))
              (t (set-window-point w (point-max))))))
    ;; the input box says how to answer
    (when-let* ((in (gethash agent xide-chat--inputs)))
      (when (buffer-live-p in) (with-current-buffer in (xide-chat--composer-soon))))))

(defun xide-chat--answers (call content)
  "CONTENT, what you answered to CALL (QUESTION → ANSWER, a line each), in color."
  (let ((qs (mapcar (lambda (q) (concat (xide-agent-flat (alist-get 'question q)) " → "))
                    (xide-agent-questions call))))
    (mapconcat (lambda (line)
                 (if-let* ((q (seq-find (lambda (q) (string-prefix-p q line)) qs)))
                     (concat (xide-p (substring q 0 -2) 'dim) (xide-p "→ " 'amber)
                             (xide-p (substring line (length q)) 'fg :weight 'bold))
                   (xide-p (if (equal line xide-agent-no-answer) "skipped" line) 'dim)))
               (split-string content "\n") "\n")))

(defun xide-chat-pick (&optional event)
  "Choose the option you clicked on (EVENT), or the one at point.
On the row for your own words: go and type them."
  (interactive (list last-nonmenu-event))
  (let* ((mouse (mouse-event-p event)) (pos (and mouse (event-start event)))
         (buf (if mouse (window-buffer (posn-window pos)) (current-buffer)))
         (pick (get-text-property (if mouse (posn-point pos) (point)) 'xide-pick buf))
         (agent (buffer-local-value 'xide-chat--agent buf))
         (call (buffer-local-value 'xide-chat--asking buf)))
    (pcase pick
      ((pred integerp) (xide-agent-choose agent pick call))
      (`(words . ,i)
       (let ((words (xide-agent-answer-in-words agent i call)))
         (with-current-buffer buf
           (xide-chat-goto-input)
           (when words
             (unless (string-empty-p (xide-chat--input-text)) (insert "\n"))
             (insert words))))))))

(defun xide-chat-choose ()
  "Choose the option of the number you typed, or take it back."
  (interactive)
  (let* ((agent (or xide-chat--agent (user-error "Not an XIDE chat buffer"))) (call (xide-agent-asking agent)))
    (xide-agent-choose agent (if call (xide-agent-number-typed call) 0) call)))

(defun xide-chat-answer (agent)
  "Give AGENT the answers you chose; ask first when a question has none."
  (let* ((call (or (xide-agent-asking agent) (user-error "%s asks you nothing" (xide-agent-name agent))))
         (n (length (xide-agent-questions call)))
         (left (length (xide-agent-unanswered call))))
    (when (and (< 0 left n)
               (not (y-or-n-p (format "%d of %d questions %s no answer yet.  Send the others? "
                                      left n (if (= left 1) "has" "have")))))
      (user-error "Not sent"))
    (xide-agent-answer agent call)))

;;;; Turns

(defun xide-chat--short-dir (dir)
  "DIR as a shell prompt shows it: ~/a/b, or …/parent/name when long."
  (let* ((d (abbreviate-file-name (directory-file-name dir)))
         (parts (split-string d "/")))
    (if (<= (length d) 32) d
      (concat "…/" (string-join (last parts 2) "/")))))

(defun xide-chat--user-block (agent text &optional time)
  "Open a turn with the user's TEXT on a tinted band, TIME on the right."
  (xide-chat--close-prose agent)
  (xide-chat--end-turn agent nil)
  (xide-chat--open agent 'user)
  (xide-chat--in agent
    (xide-chat--set-group nil)
    (setq xide-chat--turn (list :start (and time (float-time)) :tools 0 :files nil
                                :in 0 :out 0 :cost 0)))
  ;; a /btw side thread opens with a long briefing: show only the question
  (when (and (eq (xide-agent-role agent) 'btw) (string-prefix-p "Side question (/btw)" text)
             (string-match "\nQuestion:\n" text))
    (setq text (concat "/btw " (substring text (match-end 0)))))
  (let* ((band (xide-chat--user-band))
         (lines (split-string (string-trim-right text) "\n"))
         (first (concat (xide-p "❯ " 'blue :weight 'bold)
                        (xide-p (car lines) 'fg :weight 'bold)
                        ;; (in a row that is no line's first, nothing is aligned)
                        (if time (concat "  " (xide-align 7 t) (xide-p time 'dim)) "")
                        "\n"))
         (rest (mapconcat (lambda (l) (concat (xide-p l 'fg :weight 'bold) "\n")) (cdr lines) "")))
    (let ((beg (xide-chat--in agent (copy-marker xide-chat--out))))
      (xide-chat--put agent (xide-chat--user-pad) (xide-chat--user-band 0.5) (xide-chat--user-band 0.5))
      ;; further lines stand under the first one, as they did in the input box
      (let ((under (concat band (xide-chat--user-tint "  "))))
        (xide-chat--put agent (xide-chat--user-tint first) band under)
        (unless (string-empty-p rest)
          (xide-chat--put agent (xide-chat--user-tint rest) under under)
          ;; what a check has printed: you have a link to it, too
          (when (string-prefix-p "Report from your project's check" text)
            (xide-chat--in agent
              (let ((o (make-overlay (- xide-chat--out (length rest)) xide-chat--out)))
                (overlay-put o 'xide-fold t)
                (xide-chat--fold-render o))))))
      (xide-chat--put agent (xide-chat--user-pad) (xide-chat--user-band 0.5) (xide-chat--user-band 0.5))
      (xide-chat--in agent
        (let ((inhibit-read-only t))
          (xide-chat--link-paths beg xide-chat--out))
        (xide-chat--release beg)))))

(defun xide-chat--end-turn (agent status)
  "Close AGENT's open turn with a one-line summary; STATUS is how it ended."
  (when-let* ((turn (xide-chat--in agent xide-chat--turn)))
    (xide-chat--close-prose agent)
    (xide-chat--open agent 'footer)
    (xide-chat--in agent (setq xide-chat--turn nil) (xide-chat--set-group nil))
    (let* ((tools (plist-get turn :tools))
           (files (length (plist-get turn :files)))
           (parts (delq nil
                        (list
                         (and (> tools 0) (format "%d tool%s" tools (if (= tools 1) "" "s")))
                         (and (> files 0) (format "%d file%s changed" files (if (= files 1) "" "s")))
                         (and (> (+ (plist-get turn :in) (plist-get turn :out)) 0)
                              (format "%s↑ %s↓" (xide-format-tokens (plist-get turn :in))
                                      (xide-format-tokens (plist-get turn :out))))
                         (and (> (plist-get turn :cost) 0) (format "$%.3f" (plist-get turn :cost)))
                         (and (plist-get turn :start)
                              (xide-format-duration (- (float-time) (plist-get turn :start))))
                         ;; a server, say: it stays until you stop it
                         (and (xide-agent-left-p agent)
                              (xide-truncate (xide-agent-background-text agent) 60))))))
      (pcase-let ((`(,label ,color) (pcase status
                                      ('error (list "✗ failed" (xide-sem 'err)))
                                      ('stopped '("■ stopped" dim))
                                      ('nil (list "✔" (xide-sem 'ok)))
                                      (_ (list "✔ done" (xide-sem 'ok))))))
        (xide-chat--put agent
                        (concat (xide-p label color :weight 'bold)
                                ;; as bright as the tool steps above it
                                (if parts (xide-p (concat " · " (string-join parts " · ")) 'dim) ""))
                        xide-chat--bullet-col)
        (xide-chat--in agent
          (xide-chat--release (cdr xide-chat--undo-at))
          (let ((done (car (xide-agent-turns agent))))
            (setq xide-chat--undo-at (and (plist-get done :open) (cons done (copy-marker xide-chat--out))))))
        (xide-chat--put agent
                        (concat " "
                                (propertize " " 'display '(space :align-to (- right 1))
                                            ;; (a terminal draws it in the text's color)
                                            'face `(:strike-through ,(xide-c 'edge) :foreground ,(xide-c 'edge)))
                                "\n")
                        xide-chat--bullet-col)))))

(defun xide-chat--link (label help action)
  "A link behind a line: LABEL, which stays in one piece, with HELP.
It calls ACTION."
  (concat (xide-p " · " 'dim)
          (make-text-button (string-replace " " "\u00a0" label) nil 'action (lambda (_) (funcall action)) 'follow-link t
                            'help-echo help 'face `(:foreground ,(xide-c 'cyan)))))

(defun xide-chat--undo-link (agent turn again)
  "A link that takes back what TURN of AGENT changed; AGAIN: brings it back."
  (xide-chat--link (if again "↷ bring back" "↶ undo")
                   (if again "Bring back what was taken back (C-u C-c C-u)" "Take back what this turn changed (C-c C-u)")
                   (lambda () (xide-undo agent again turn))))

(defun xide-chat--offer-undo (agent turn)
  "TURN of AGENT has changed something: the line under it offers to show it.
It offers to take it back, too, if that can be done."
  (xide-chat--in agent
    (when (eq turn (car xide-chat--undo-at))
      (let ((at (cdr xide-chat--undo-at)) (inhibit-read-only t))
        (setq xide-chat--undo-at nil)
        (save-excursion
          (goto-char at)
          (insert (propertize (concat (when (xide-undo-shows-p turn)
                                        (xide-chat--link "◈ diff" "Show what this turn changed, to review it (C-u C-c C-d)"
                                                         (lambda () (xide-review agent turn))))
                                      (unless (plist-get turn :lost) (xide-chat--undo-link agent turn nil)))
                              'line-prefix xide-chat--bullet-col 'wrap-prefix xide-chat--bullet-col)))
        (xide-chat--release at)))))

(defun xide-chat--undone (agent turn said again)
  "Say in AGENT's chat what of TURN was taken back, or AGAIN, brought back.
SAID is what `xide-undo' has done."
  (let* ((done (plist-get said :done)) (stay (seq-group-by #'cdr (plist-get said :stay)))
         (staged (seq-intersection done (plist-get said :staged)))
         (line (lambda (text) (xide-p (concat "\n  " text) 'dim))))
    (xide-chat--close-prose agent)
    (xide-chat--open agent 'note)
    (xide-chat--put
     agent
     (concat (xide-p (if again "↷ " "↶ ") 'cyan)
             (xide-p (format (cond ((and done (plist-get turn :piece)) (if again "Put back in: %s" "Took out: %s"))
                                   ((and done again) "Brought back “%s”: %s") (done "Took back “%s”: %s")
                                   (stay "Nothing of “%s” has changed%s") (t "“%s”: its files are as they were before it%s"))
                             (plist-get turn :text) (xide-undo--files done 8))
                     'dim)
             (when (and done (not again)) (xide-chat--undo-link agent turn t))
             (mapconcat (lambda (group)
                          (funcall line (format "left alone: %s — %s" (xide-undo--files (mapcar #'car (cdr group)) 8) (car group))))
                        stay "")
             (unless again
               (concat (mapconcat (lambda (c) (funcall line (format "the commit “%s” stays" c))) (plist-get turn :commits) "")
                       (when staged (funcall line (format "still staged: %s" (xide-undo--files staged 8))))))
             "\n")
     (xide-chat--text-col) (concat (xide-chat--text-col) "  "))))

(defun xide-chat--wake (agent why)
  "AGENT, which was done, begins a turn by itself, because of WHY, or nil."
  (xide-chat--end-turn agent nil)
  (xide-chat--in agent
    (setq xide-chat--turn (list :start (float-time) :tools 0 :files nil :in 0 :out 0 :cost 0)))
  (when why (xide-chat--note agent why)))

(defun xide-chat--note (agent text &optional errorp)
  "A short line: TEXT as info, or as an error when ERRORP."
  (xide-chat--close-prose agent)
  (xide-chat--open agent 'note)
  (if errorp
      (xide-chat--put agent (xide-chat--tint (concat (xide-p "✗ " 'red :weight 'bold) (xide-p text 'red) "\n")
                                             'red)
                      (xide-chat--band 'red) (xide-chat--band 'red 2))
    (let ((text (copy-sequence text)))
      ;; (a link in it keeps its color)
      (add-face-text-property 0 (length text) `(:foreground ,(xide-c 'dim)) t text)
      (xide-chat--put agent (concat (xide-p "ℹ " 'cyan) text "\n") (xide-chat--text-col) (concat (xide-chat--text-col) "  ")))))

;;;; Rebuilding a transcript

(defun xide-chat--render-message (agent m)
  "Insert neutral message M of AGENT (used to rebuild transcripts)."
  (pcase (plist-get m :role)
    ('user (xide-chat--user-block agent (plist-get m :text)))
    ('assistant
     (let ((tx (plist-get m :text)))
       (unless (string-empty-p (string-trim (or tx "")))
         (xide-chat--prose agent (concat (string-trim-right tx) "\n"))
         (xide-chat--close-prose agent)))
     (dolist (c (plist-get m :calls)) (xide-chat--tool agent c)))
    ('tool
     (dolist (r (plist-get m :results))
       (xide-chat--in agent
         ;; for the line under the turn (now nothing is `touched')
         (when-let* (((and xide-chat--turn xide-chat--calls (not (plist-get r :error))))
                     (call (cdr (gethash (plist-get r :id) xide-chat--calls)))
                     ((member (plist-get call :name) '("edit_file" "write_file")))
                     (file (alist-get 'path (plist-get call :input))))
           (cl-pushnew (if (file-name-absolute-p file) (xide-agent-relpath agent file) file)
                       (plist-get xide-chat--turn :files) :test #'equal)))
       (xide-chat--tool-result agent (list :id (plist-get r :id) :name (plist-get r :name))
                               (plist-get r :content) (plist-get r :error))))))

(defcustom xide-chat-replay-limit 60
  "Messages a transcript shows when it is drawn again from the history.
After a restart each transcript is drawn from its agent's saved history,
about a millisecond a message: a long one starts at a turn near its
end, under a line that shows the earlier messages when you ask (RET or
a click).  nil: always all of them."
  :group 'xide
  :type '(choice (const :tag "All" nil) integer))

(defvar xide-chat-earlier-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mouse-1] #'xide-chat-show-earlier)
    (define-key m [mouse-2] #'xide-chat-show-earlier)
    (define-key m (kbd "RET") #'xide-chat-show-earlier)
    (define-key m (kbd "<return>") #'xide-chat-show-earlier)
    m)
  "Keys on the line that shows a transcript's earlier messages.")

(defun xide-chat--replay-start (msgs)
  "How many of MSGS a transcript drawn again leaves out (`xide-chat-replay-limit').
It starts at a question of yours when there is one near the cut: tool
results without the calls they answer read badly."
  (let ((n (length msgs)) (lim xide-chat-replay-limit))
    (if (or (null lim) (<= n lim)) 0
      (let* ((i (- n lim)) (rest (nthcdr i msgs)))
        (while (and rest (not (eq (plist-get (car rest) :role) 'user)))
          (setq i (1+ i) rest (cdr rest)))
        (if rest i (- n lim))))))

(defvar-local xide-chat--skipped 0 "Messages of the history this transcript leaves out.")

(defvar xide-chat--replay-mark nil
  "While a transcript is drawn again: (INDEX . POS), POS then set to where
message INDEX of the history starts.")

(defun xide-chat--replay (agent)
  "Rebuild AGENT's transcript from its history (its end, if it is long)."
  (let* ((msgs (xide-agent-messages agent))
         (skip (xide-chat--replay-start msgs))
         (i skip))
    (xide-chat--in agent (setq xide-chat--skipped skip))
    (when (> skip 0)
      (xide-chat--in agent
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char xide-chat--out)
            (insert (propertize
                     (concat (xide-chat--text-col)
                             (xide-p "▴ " 'blue :weight 'bold)
                             (xide-p (format "%d earlier message%s" skip (if (= skip 1) "" "s")) 'fg)
                             (xide-p "  ·  click or RET to show them" 'dim)
                             "\n")
                     'mouse-face 'highlight 'keymap xide-chat-earlier-map
                     'help-echo "click or RET: show the whole history"))))))
    (dolist (m (nthcdr skip msgs))
      (when (eql i (car xide-chat--replay-mark))
        (setcdr xide-chat--replay-mark (xide-chat--in agent (marker-position xide-chat--out))))
      (xide-chat--render-message agent m)
      (setq i (1+ i))))
  (if (memq (xide-agent-status agent) '(working waiting))
      (xide-chat--close-prose agent)
    (xide-chat--end-turn agent nil))
  (when-let* ((call (xide-agent-pending-call agent)))
    (if (xide-chat--asks agent) (xide-chat--show-question agent)
      (xide-chat--show-approval agent call))))

(defun xide-chat-show-earlier (&optional event)
  "Draw this transcript again with the whole history of its agent.
EVENT: the click that asked, in the transcript it was in."
  (interactive (list (and (mouse-event-p last-nonmenu-event) last-nonmenu-event)))
  (let* ((from (if event (window-buffer (posn-window (event-start event))) (current-buffer)))
         (agent (or (buffer-local-value 'xide-chat--agent from) (user-error "Not an XIDE chat")))
         ;; not its input box, when you are there
         (old (xide-chat-buffer agent))
         (name (buffer-name old))
         (wins (get-buffer-window-list old nil t))
         (mark (list (buffer-local-value 'xide-chat--skipped old)))
         (new (progn
                ;; made anew beside the old one, which then makes way
                (remhash agent xide-chat--buffers)
                (let ((xide-chat-replay-limit nil) (xide-chat--replay-mark mark))
                  (xide-chat-buffer agent)))))
    (dolist (w wins)
      (let ((d (window-dedicated-p w)))
        (set-window-dedicated-p w nil)
        (set-window-buffer w new)
        (set-window-dedicated-p w d)
        ;; the messages shown before stay in view, the earlier ones above them
        (when (cdr mark)
          (set-window-point w (cdr mark))
          (with-selected-window w (recenter -1)))))
    (kill-buffer old)
    (with-current-buffer new (rename-buffer name))
    new))

;;;; Events

(defcustom xide-chat-stream-delay 0.1
  "Streamed text goes into the transcript in batches, this often (seconds).
A reply streams in a few words at a time; drawing each piece on its own
costs more than it shows.  nil: every piece at once."
  :group 'xide
  :type '(choice (const :tag "Every piece at once" nil) number))

(defvar-local xide-chat--queued nil "Streamed text not in the transcript yet, newest first.")
(defvar xide-chat--queued-agents nil "Agents whose chat has streamed text waiting.")
(defvar xide-chat--stream-timer nil)

(defun xide-chat--queue-text (agent s)
  "Keep streamed text S of AGENT for the next batch."
  (xide-chat--in agent (push s xide-chat--queued))
  (unless (memq agent xide-chat--queued-agents) (push agent xide-chat--queued-agents))
  (let ((wait (xide-after-frames 1 xide-chat-stream-delay)))
    (unless (xide-timer-on-p xide-chat--stream-timer wait)
      (setq xide-chat--stream-timer (run-with-timer wait nil #'xide-chat--flush-text)))))

(defun xide-chat--flush-text (&optional agent)
  "Put the streamed text that waits into AGENT's transcript, or every one's."
  (if agent
      (when-let* ((q (xide-chat--in agent (prog1 xide-chat--queued (setq xide-chat--queued nil)))))
        (setq xide-chat--queued-agents (delq agent xide-chat--queued-agents))
        (xide-chat--prose agent (mapconcat #'identity (nreverse q) "")))
    (when xide-chat--stream-timer (cancel-timer xide-chat--stream-timer))
    (setq xide-chat--stream-timer nil)
    (dolist (a (prog1 (nreverse xide-chat--queued-agents) (setq xide-chat--queued-agents nil)))
      (xide-chat--flush-text a))))

(defun xide-chat--on-event (agent event &rest args)
  "Render AGENT EVENT with ARGS into its chat buffer."
  ;; (its chat may not have been shown yet)
  (when (eq event 'unsent) (xide-chat--give-back agent (car args)))
  (when (xide-chat--find agent)
    ;; what streamed before this event goes first
    (unless (memq event '(text step touched)) (xide-chat--flush-text agent))
    (pcase event
      ('step (xide-chat--sub-step agent (nth 0 args) (nth 1 args)))
      ;; for the line under the turn: its subagents' files, too
      ('touched (when (eq (nth 1 args) 'edit)
                  (xide-chat--in agent
                    (when xide-chat--turn
                      (cl-pushnew (car args) (plist-get xide-chat--turn :files) :test #'equal)))))
      ('wake (xide-chat--wake agent (car args)))
      ('background (xide-chat--box-keys agent))
      ('user (xide-chat--user-block agent (car args) (format-time-string "%H:%M")))
      ('assistant-start nil)
      ('thinking
       (unless (eq (xide-chat--get-state agent) 'text)
         (xide-chat--show-transient agent "thinking…")))
      ('text (if xide-chat-stream-delay
                 (xide-chat--queue-text agent (car args))
               (xide-chat--prose agent (car args))))
      ('tool-start (xide-chat--close-prose agent))
      ('tool-call (xide-chat--tool agent (car args)))
      ('tool-result (xide-chat--tool-result agent (nth 0 args) (nth 1 args) (nth 2 args)))
      ('assistant-end
       (xide-chat--close-prose agent)
       (xide-chat--in agent
         (when-let* ((turn xide-chat--turn)
                     (u (plist-get (car args) :usage)))
           (cl-incf (plist-get xide-chat--turn :in) (+ (plist-get u :in) (or (plist-get u :cache-read) 0)))
           (cl-incf (plist-get xide-chat--turn :out) (plist-get u :out))
           (when (plist-get (car args) :cost)
             (cl-incf (plist-get xide-chat--turn :cost) (plist-get (car args) :cost))))))
      ((and 'approval (guard (xide-agent-plan (car args)))) (xide-chat--show-question agent))
      ('approval (xide-chat--clear-transient agent) (xide-chat--show-approval agent (car args)))
      ('question (xide-chat--show-question agent))
      ('kept (xide-chat--offer-undo agent (car args)))
      ('undone (apply #'xide-chat--undone agent args))
      ('info (xide-chat--note agent (car args))
             (when xide-checks (xide-chat--show-check agent)))
      ('pipeline (xide-chat--show-check agent))
      ('error (xide-chat--note agent (car args) t))
      ('status
       ;; answered, or the turn was stopped: its card goes
       (when-let* ((asking (xide-chat--in agent xide-chat--asking)))
         ;; (in another mode its plan has other buttons)
         (when (or (not (xide-chat--asks agent)) (xide-agent-plan asking))
           (xide-chat--show-question agent)))
       (xide-chat--approval-done agent)
       (pcase (car args)
         ('working
          ;; the line under the turn says what it waits for: the network, your
          ;; plan, or what it sent out
          (let* ((held (xide-agent-wait-note agent))
                 (waits (or held (and (xide-agent-sent-out-p agent) (xide-agent-background-text agent))))
                 (says (xide-chat--transient-label agent)))
            (unless (if waits (equal says waits) (member says '(nil "working…" "thinking…")))
              (xide-chat--clear-transient agent))
            (cond (waits (xide-chat--show-transient agent waits (and held (xide-status-icon (xide-agent-look agent)))))
                  ((not (or (eq (xide-chat--get-state agent) 'text)
                            (not (xide-chat--in agent xide-chat--turn))))
                   (xide-chat--show-transient agent "working…")))))
         ((or 'done 'error 'stopped 'idle)
          (xide-chat--clear-transient agent)
          (xide-chat--end-turn agent (car args))
          (xide-chat--forget-call agent))
         (_ (xide-chat--clear-transient agent)))
       (xide-chat--box-keys agent))
      ((or 'destroyed 'unloaded)
       (xide-chat--leave-console agent)
       (when-let* ((in (gethash agent xide-chat--inputs)))
         (when (buffer-live-p in) (kill-buffer in)))
       (kill-buffer (xide-chat--find agent))))))

(defun xide-chat--show-check (agent)
  "While AGENT's work is being checked, a line under its last turn says so."
  (unless (memq (xide-agent-status agent) '(working waiting))
    (let ((says (and (xide-pipeline--checks-p agent)
                     (concat (if (xide-check-running-p agent) "check: " "check waits for its turn: ")
                             (xide-agent-flat (or (xide-check-command agent) ""))))))
      (unless (equal says (xide-chat--transient-label agent))
        (xide-chat--clear-transient agent)
        (when says (xide-chat--show-transient agent says))))))

(defun xide-chat--offers (agent)
  "What a key under AGENT's input box does for its state now, or nil.
`resume': its turn was stopped or failed.  `try': it waits for a usage
limit to be reset.  `stop': it is through, but for a command that it
started."
  (cond ((xide-agent-held-until agent) 'try) ((xide-agent-resumable-p agent) 'resume) ((xide-agent-left-p agent) 'stop)))

(defun xide-chat--box-keys (agent)
  "Have the keys under AGENT's input box offer what goes with its state.
An agent at work changes its status with every step it takes: as a rule
there is nothing to do."
  (when-let* ((in (gethash agent xide-chat--inputs)))
    (when (and (buffer-live-p in)
               (not (eq (buffer-local-value 'xide-chat--box-offers in) (xide-chat--offers agent))))
      (with-current-buffer in (xide-chat--composer-soon)))))

(defun xide-chat--leave-console (agent)
  "AGENT goes: the console is empty until it gets the next one.
Emacs would put any buffer of yours there, as it does for a buffer that
is killed.  The input box's window stays too: you may be typing in it."
  (dolist (chat (get-buffer-window-list (xide-chat--find agent) nil t))
    (when (eq (window-parameter chat 'xide-panel) 'chat)
      (dolist (w (delq nil (list chat (xide-chat-dock-window chat))))
        (let ((dedicated (window-dedicated-p w)))
          (set-window-dedicated-p w nil)
          (set-window-buffer w (xide-panel-buffer 'chat t))
          (set-window-dedicated-p w dedicated))))))

(defun xide-chat--get-state (agent)
  (when-let* ((b (xide-chat--find agent))) (buffer-local-value 'xide-chat--state b)))

(defun xide-chat--set-state (agent st)
  (when-let* ((b (xide-chat--find agent)))
    (with-current-buffer b (setq xide-chat--state st))))

(add-hook 'xide-agent-event-functions #'xide-chat--on-event)

(defun xide-chat--animate ()
  "Put what streamed into the transcripts; turn the visible busy ones' spinners."
  (when xide-chat--queued-agents (xide-chat--flush-text))
  (dolist (w (window-list nil 'no-mini))
    (let ((a (buffer-local-value 'xide-chat--agent (window-buffer w))))
      (when (and a (or (memq (xide-agent-look a) '(working waiting)) (and xide-checks (xide-check-running-p a))))
        (unless (xide-ui-panels-turn-p)
          (with-current-buffer (window-buffer w) (xide-chat--spin)))
        ;; its title bar has a spinner or a pulse: they move with the next frame
        (setq xide--mode-lines-dirty t)))))

(add-hook 'xide-ui-animate-hook #'xide-chat--animate)

;;;; Input box: its own buffer, docked under the chat
;;
;; The prompt is typed in a small buffer of its own, shown in a window
;; docked under the chat's window.  So it never moves: the transcript
;; scrolls (or is scrolled back) above it, and the box keeps its place
;; and its height, which follows the text size when XIDE is zoomed.

(defcustom xide-chat-input-max-height 0.4
  "Most of the chat's height the input box may take, as a fraction."
  :group 'xide
  :type 'number)

(defconst xide-chat--searches
  '(isearch-forward isearch-backward isearch-forward-regexp isearch-backward-regexp)
  "Commands that search the chat from an empty input box.")

(defvar xide-chat-input-mode-map
  (let ((m (make-sparse-keymap)))
    (set-keymap-parent m xide-chat-common-map)
    (define-key m (kbd "@") #'xide-chat-insert-file)
    (define-key m [remap scroll-up-command] #'xide-chat-input-scroll-up)
    (define-key m [remap scroll-down-command] #'xide-chat-input-scroll-down)
    (define-key m [remap split-window-right] #'xide-chat-split-right)
    (define-key m [remap split-window-below] #'xide-chat-split-below)
    (define-key m [remap previous-line] #'xide-chat-input-up)
    (define-key m [remap delete-window] #'xide-chat-delete-window)
    (define-key m [remap delete-other-windows] #'xide-chat-delete-other-windows)
    (dolist (c xide-chat--searches) (define-key m `[remap ,c] #'xide-chat-input-search))
    m)
  "Keymap of `xide-chat-input-mode'.")

(define-derived-mode xide-chat-input-mode fundamental-mode "XIDE-Input"
  "Where you type to an XIDE agent; \\[xide-chat-send] sends.
Type @ to pick a file to mention.
\\{xide-chat-input-mode-map}"
  (xide-ui-setup-buffer 'dock)
  (setq-local header-line-format nil)
  (setq-local mode-line-format nil)
  ;; the card spans the window; a hairline fringe each side, since with
  ;; none Emacs keeps the last column for its continuation glyph
  (setq-local left-fringe-width 1)
  (setq-local right-fringe-width 1)
  (xide-ui-wrap)
  ;; a text higher than the box: the line you write is its last one, not its
  ;; middle one, nor the only one in sight when there is nothing in it yet
  (setq-local scroll-conservatively 101)
  (add-hook 'pre-redisplay-functions #'xide-chat--box-scrolls nil t)
  (add-hook 'window-scroll-functions #'xide-chat--box-scrolled nil t)
  (setq-local scroll-margin 0)
  (setq-local mwheel-scroll-up-function #'xide-chat-input-scroll-up)
  (setq-local mwheel-scroll-down-function #'xide-chat-input-scroll-down)
  (add-hook 'post-command-hook #'xide-chat--composer-now nil t)
  ;; a new line begins under the text of the one above, and after the first
  ;; one without the blank that the prompt begins with
  (add-hook 'electric-indent-functions
            (lambda (_) (and (save-excursion (forward-line -1) (bobp)) 'no-indent)) nil t)
  (xide-chat--no-completion))

(defun xide-chat--box-scrolls (_)
  "Say whether Emacs is to show the whole row of the cursor in this input box.
Where lines are cut off instead of wrapped, or moved aside, it may find the
cursor's place only in a row below the hints.  When that is not in sight as
a whole, Emacs 31 tries without end to scroll to it."
  (setq-local make-cursor-line-fully-visible
              (not (seq-some (lambda (w) (or (< (window-total-width w) truncate-partial-width-windows)
                                             (/= 0 (window-hscroll w))))
                             (get-buffer-window-list nil nil t)))))

(defun xide-chat--box-scrolled (w start)
  "Emacs scrolls W, with this input box, to START: no further than your line.
It takes the hints below for a part of that, and goes past it to show them
where the box has no room for both."
  (when (= start (point-max))
    (save-excursion
      (goto-char start)
      (let ((line (pos-bol)))
        (when (< line start)
          (forward-char -1)             ; (not from among the hints)
          (vertical-motion 0 w)
          ;; (from the part of a line that is cut off, to the one before it)
          (set-window-start w (max line (point)) t)
          ;; that is final: Emacs 31 would try again, without end
          (setq-local make-cursor-line-fully-visible nil))))))

(defun xide-chat--no-completion ()
  "Typing in the input box stays plain: no completion pops up as you type."
  (setq-local completion-at-point-functions nil)
  (setq-local company-idle-delay nil)
  (setq-local corfu-auto nil)
  (setq-local ac-auto-start nil)
  ;; global modes are turned on after the major mode: turn them off then
  (add-hook 'after-change-major-mode-hook #'xide-chat--completion-off 90)
  (xide-chat--completion-off))

(defun xide-chat--completion-off ()
  "Turn off completion popups in the current buffer if it is an input box."
  (when (derived-mode-p 'xide-chat-input-mode)
    (dolist (m '(company-mode corfu-mode auto-complete-mode completion-preview-mode))
      (when (and (fboundp m) (boundp m) (symbol-value m))
        (funcall m -1)))))

(defun xide-chat-input-buffer (agent)
  "The input box of AGENT's chat, created on demand."
  (let ((b (gethash agent xide-chat--inputs)))
    (if (buffer-live-p b) b
      (with-current-buffer (generate-new-buffer (format "*xide-input: %s*" (xide-agent-name agent)))
        (xide-chat-input-mode)
        (setq xide-chat--agent agent)
        (setq default-directory (file-name-as-directory (xide-agent-root agent)))
        (setq xide-ui-focus-proxy (xide-chat-buffer agent))
        (puthash agent (current-buffer) xide-chat--inputs)
        (let ((inhibit-read-only t))
          (insert (xide-p " ❯ " 'blue :weight 'bold))
          ;; (a field: going back or deleting by words stops after it)
          (add-text-properties (point-min) (point)
                               '(read-only t front-sticky (read-only) rear-nonsticky t field xide-prompt))
          (setq xide-chat--input (point-marker))
          (setq xide-chat--text-ov (make-overlay (point) (point) nil nil t))
          (setq xide-chat--top-ov (xide-chat--new-edge t) xide-chat--bottom-ov (xide-chat--new-edge nil))
          ;; the card: a lighter backdrop under the prompt and what is typed
          (setq xide-chat--card-ov (make-overlay (point-min) (point) nil nil t))
          (overlay-put xide-chat--card-ov 'priority -10)
          ;; what you had not sent when Emacs exited, or its project was closed
          (when (xide-agent-unsent agent) (insert (xide-agent-unsent agent)))
          (setf (xide-agent-unsent agent) nil))
        ;; an undo with nothing typed took the prompt away
        (setq buffer-undo-list nil)
        (add-hook 'after-change-functions #'xide-chat--composer-changed nil t)
        (add-hook 'kill-buffer-hook #'xide-chat--forget-input nil t)
        (xide-chat--refresh-composer)
        (goto-char (point-max))
        (current-buffer)))))

(defun xide-chat--new-edge (top)
  "An overlay for the TOP edge of this input box, or for what is below its text."
  (let ((o (if top (make-overlay (point-min) (point-min))
             (make-overlay (point-max) (point-max) nil t t))))
    ;; What you compose with an input method (拼音) is an overlay's string
    ;; until you choose the word: an after-string on macOS, a before-string
    ;; in X.  A before-string of high priority comes after both; this one
    ;; hid them.
    (unless top (overlay-put o 'priority 100))
    (overlay-put o 'xide-edge t)
    o))

(defun xide-chat--forget-input ()
  "The input box is being killed: forget it."
  (when xide-chat--agent (remhash xide-chat--agent xide-chat--inputs)))

(defun xide-chat--input-of (&optional buf)
  "The input box that goes with BUF (default: the current buffer)."
  (with-current-buffer (or buf (current-buffer))
    (cond ((derived-mode-p 'xide-chat-input-mode) (current-buffer))
          (xide-chat--agent (xide-chat-input-buffer xide-chat--agent)))))

(defun xide-chat-typed (agent)
  "What you have typed for AGENT and not sent; empty when that is nothing."
  (let ((in (gethash agent xide-chat--inputs)))
    (if (buffer-live-p in) (with-current-buffer in (xide-chat--input-text)) "")))

(defun xide-chat--give-back (agent text)
  "Put TEXT, which you sent AGENT and it was never given, into its input box.
It goes ahead of what you are writing there."
  (with-current-buffer (xide-chat-input-buffer agent)
    ;; also of what you come back to from the history
    (unless (= xide-chat--history-pos -1)
      (setq xide-chat--unsent (string-join (remove "" (list text xide-chat--unsent)) "\n\n")))
    (if (> (point-max) xide-chat--input)
        (save-excursion (goto-char xide-chat--input) (insert text "\n\n"))
      (goto-char (point-max))
      (insert text)
      (dolist (w (get-buffer-window-list nil nil t)) (set-window-point w (point)))))
  (xide-chat--note agent "What you had queued is back in the input box"))

(defun xide-chat--composer-hints (width)
  "Key hints shown under the input line, wrapped to WIDTH columns.
Only the everyday ones, unless `xide-show-all-keys' (C-c ? switches)."
  (setq xide-chat--box-offers (and xide-chat--agent (xide-chat--offers xide-chat--agent)))
  (apply #'xide-hints-fill width "   "
         (append
          (when-let* ((call (and xide-chat--agent (xide-agent-asking xide-chat--agent))))
            (let ((n (length (xide-agent-options call))))
              (list (if (> n 1) (format "C-c 1-%d" n) "C-c 1") "Choose" "C-c C-n" "Skip")))
          (pcase xide-chat--box-offers
            ('resume '("C-c C-r" "Continue"))
            ('try '("C-c C-r" "Try now"))
            ('stop '("C-c C-k" "Stop what still runs")))
          (if xide-show-all-keys
              (append '("C-c C-c" "Send" "@" "File" "C-c C-k" "Abort" "C-c C-d" "Diff" "C-c C-u" "Undo" "C-c C-v" "Test" "M-p" "History")
                      (and (xide-cockpit-p) '("C-c C-z" "Fleet"))
                      '("C-c ?" "Fewer keys"))
            '("C-c C-c" "Send" "@" "File" "C-c ?" "Keys")))))

(defun xide-chat--card-bg ()
  "Backdrop of the input card: lifted, with a hint of the accent, in focus."
  (if (xide-ui-has-focus-p) (xide-mix 'bg-hi 'blue 0.06) (xide-c 'float)))

(defun xide-chat--on-card (str)
  "STR (overlay text of the input box) on the card's backdrop."
  (let ((s (copy-sequence str)))
    (add-face-text-property 0 (length s) `(:background ,(xide-chat--card-bg) :extend t) t s)
    s))

(defvar xide-chat--accent-bands (make-hash-table :test #'equal)
  "Cache of the input card's top edges: key -> image.")

(defun xide-chat--accent-band (w inner outer focused)
  "Top edge of the input card, W pixels wide: INNER rounded into OUTER.
A line of light runs along it, with a soft glow under it: cyan to blue
to violet like the logo, fading out at both ends, so the box stands
apart from the conversation above it.  Full strength while FOCUSED,
half otherwise."
  (let* ((r xide-ui-corner-radius)
         (key (list w r inner outer focused)))
    (when (> (hash-table-count xide-chat--accent-bands) 200) (clrhash xide-chat--accent-bands))
    (or (gethash key xide-chat--accent-bands)
        (puthash
         key
         (let ((a (if focused 1.0 0.5)))
           (create-image
            (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>
<defs><linearGradient id='g' x1='0' y1='0' x2='1' y2='0'>
<stop offset='0' stop-color='%s' stop-opacity='0'/>
<stop offset='0.12' stop-color='%s' stop-opacity='%.2f'/>
<stop offset='0.5' stop-color='%s' stop-opacity='%.2f'/>
<stop offset='0.88' stop-color='%s' stop-opacity='%.2f'/>
<stop offset='1' stop-color='%s' stop-opacity='0'/>
</linearGradient></defs>
<rect width='%d' height='%d' fill='%s'/>
<rect x='1' y='1' width='%.2f' height='%d' rx='%d' ry='%d' fill='%s'/>
<rect x='1' y='1' width='%.2f' height='%d' rx='%d' ry='%d' fill='none' stroke='url(#g)' stroke-width='5' opacity='0.22'/>
<rect x='1' y='1' width='%.2f' height='%d' rx='%d' ry='%d' fill='none' stroke='url(#g)' stroke-width='2'/>
</svg>"
                    w r
                    (xide-c 'cyan) (xide-c 'cyan) a (xide-c 'blue) a (xide-c 'violet) a (xide-c 'violet)
                    w r outer
                    (- w 2) (* 3 r) r r inner
                    (- w 2) (* 3 r) r r
                    (- w 2) (* 3 r) r r)
            'svg t :ascent 'center :scale 1))
         xide-chat--accent-bands))))

(defun xide-chat--card-edge (top win)
  "A thin line of the input card: its top edge (TOP non-nil) or bottom.
In a graphical frame it is one image as wide as the text of window WIN,
its ends rounded into the frame's color; on a terminal, a plain line of
the card's color."
  (let ((bg (xide-chat--card-bg)))
    (if (not (and win (xide-ui-can-round-p)))
        (propertize " \n" 'face `(:background ,bg :extend t))
      (let ((out (xide-ui-layer-bg)))
        ;; a line is taller than the image: the rest takes the color that
        ;; continues it - the card under the top edge, the frame under the bottom
        (propertize (concat (propertize " " 'display
                                        (if top
                                            (xide-chat--accent-band (window-body-width win t) bg out
                                                                    (xide-ui-has-focus-p))
                                          (xide-ui--band top (window-body-width win t) bg out)))
                            "\n")
                    'face `(:background ,(if top bg out) :height ,(xide-ui-strip-height)))))))

(defun xide-chat--paint-card ()
  "Give the input card its colors (again: the palette may have changed)."
  (when (overlayp xide-chat--card-ov)
    (overlay-put xide-chat--card-ov 'face `(:background ,(xide-chat--card-bg) :extend t)))
  (when (overlayp xide-chat--text-ov)
    ;; further input lines line up under the first one, after "❯ "
    (let ((indent (xide-chat--on-card "   ")))
      (overlay-put xide-chat--text-ov 'line-prefix indent)
      (overlay-put xide-chat--text-ov 'wrap-prefix indent)))
  ;; what you compose is on the card, too (its string has the frame's color)
  (when (facep 'ns-working-text-face)
    (face-remap-set-base 'ns-working-text-face `(:background ,(xide-chat--card-bg)) 'ns-working-text-face)))

(defun xide-chat--answer-hints (call)
  "What the empty input box says while CALL asks you, the longest first."
  (let ((header (and (not (xide-agent-plan call))
                     (alist-get 'header (nth (xide-agent-question-at call) (xide-agent-questions call))))))
    (cond ((xide-agent-plan call)
           '("What to change in the plan  (C-c C-y approves it)" "What to change in the plan…" "What to change…"))
          ((and (null (xide-agent-unanswered call)) (null (plist-get call :at)))
           '("C-c C-c sends your answers  (or add a word)" "C-c C-c sends your answers"))
          ((and (cdr (xide-agent-questions call)) header (not (string-empty-p header)))
           (list (format "%s: a number, or your own answer…" header) (format "%s: your answer…" header)))
          (t '("A number, or your own answer…" "Your answer…")))))

(defun xide-chat--placeholder (room)
  "What the empty input box says, in at most ROOM columns.
A narrow window drops the asides first, then the end of the agent's
name: the line never wraps under the prompt."
  (let* ((ask (format "Ask %s…" (if xide-chat--agent (xide-agent-name xide-chat--agent) "the agent")))
         (btw (not (and xide-chat--agent (eq (xide-agent-role xide-chat--agent) 'btw))))
         ;; as bright as the labels of the keys below it
         (style (lambda (s) (xide-p s (xide-mix 'faint 'dim 0.6) :slant 'italic)))
         (call (and xide-chat--agent (xide-chat--asks xide-chat--agent)))
         (text (cond ((seq-find (lambda (s) (<= (xide-ui-text-cols (funcall style s)) room))
                                (if call (xide-chat--answer-hints call)
                                  (list (format "%s  (@ adds a file%s)" ask
                                                (if btw ", /btw asks on the side" ""))
                                        (format "%s  (@ adds a file)" ask)
                                        ask))))
                     ((>= room 2) (truncate-string-to-width ask room nil nil "…")))))
    ;; the cursor shows on its first character: on the input line
    (if text
        ;; (no `wrap-prefix' for the moment until it is made shorter: Emacs 29
        ;; never comes to an end with one in a string when the window has no
        ;; room for a letter behind it, and takes all the memory there is)
        (propertize (funcall style text) 'cursor t
                    ;; (redisplay looks at this each time)
                    'display '(when (xide-chat--composing-p) . (space :width 1)))
      (propertize " " 'cursor t))))

(defun xide-chat--composing-p ()
  "Non-nil while an input method shows what you compose at the end of the box."
  (seq-some (lambda (o)
              (and (not (overlay-get o 'xide-edge))
                   (or (overlay-get o 'after-string) (overlay-get o 'before-string))))
            (overlays-in (point-max) (point-max))))

(defun xide-chat--refresh-composer (&optional _)
  "Redraw this input box: placeholder, key hints, edges; fit its windows."
  (setq xide-chat--composer-timer nil)
  (when (and (overlayp xide-chat--top-ov) (overlay-buffer xide-chat--top-ov))
    (xide-chat--paint-card)
    (let* ((wins (get-buffer-window-list nil nil t)) (win (car wins)))
      (setq xide-chat--box-room (mapcar (lambda (w) (cons w (xide-chat--room w))) wins))
      (mapc #'delete-overlay xide-chat--other-ovs)
      (setq xide-chat--other-ovs nil)
      (xide-chat--draw-box win xide-chat--top-ov xide-chat--bottom-ov (cdr wins))
      ;; in a second frame, say: each window has edges of its own width
      (dolist (w (cdr wins))
        (let ((top (xide-chat--new-edge t)) (bottom (xide-chat--new-edge nil)))
          (setq xide-chat--other-ovs (append (list top bottom) xide-chat--other-ovs))
          (xide-chat--draw-box w top bottom t)))
      (setq xide-chat--box-heights
            (mapcar (lambda (w) (cons w (xide-chat--text-height w))) wins))
      (mapc #'xide-chat--fit-dock wins))))

(defun xide-chat--draw-box (win top bottom several)
  "Draw this input box for window WIN, in its edges, overlays TOP and BOTTOM.
With SEVERAL they are seen in no other window."
  (let* ((width (or (xide-ui-cols win) 80))
         (empty (= (marker-position xide-chat--input) (point-max)))
         ;; after the prompt " ❯ ", with a column to spare, like the hints
         (placeholder (if empty (xide-chat--placeholder (- width 4)) "")))
    (dolist (o (list top bottom)) (overlay-put o 'window (and several win)))
    (overlay-put top 'before-string (xide-chat--card-edge t win))
    (overlay-put bottom 'before-string
                 (concat (xide-chat--on-card
                          ;; the cursor at the end stays on the input line,
                          ;; not past the hints on the card's edge
                          ;; the box's own lines breathe; the buffer has no
                          ;; line spacing, so its bottom edge ends on the
                          ;; window's last pixel, level with the panels beside it
                          (let ((nl (propertize "\n" 'line-spacing 0.15)))
                            (concat (if empty placeholder
                                      (concat
                                       ;; (an empty line has no text to have a prefix)
                                       (propertize "   " 'display '(when (not (eq (char-before (point-max)) ?\n)) . ""))
                                       (propertize " " 'cursor t)))
                                    nl "   " (xide-chat--composer-hints (- width 4)) nl)))
                         (xide-chat--card-edge nil win)))))

(defun xide-chat-refresh-composers ()
  "Redraw every input box (soon)."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (derived-mode-p 'xide-chat-input-mode) (xide-chat--composer-soon)))))

(defun xide-chat--composers-refocus ()
  "The focus moved: redraw the input boxes, whose card shows it."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (derived-mode-p 'xide-chat-input-mode) (xide-chat--composer-soon)))))

(defun xide-chat--composer-soon ()
  "Refresh the input box of the current buffer shortly (coalesced)."
  (when-let* ((in (xide-chat--input-of)))
    (with-current-buffer in
      (unless xide-chat--composer-timer
        (setq xide-chat--composer-timer
              (run-with-timer 0.03 nil
                              (lambda ()
                                (when (buffer-live-p in)
                                  (with-current-buffer in (xide-chat--refresh-composer))))))))))

(defun xide-chat--composer-now ()
  "After a command: the cursor is where you can type, never in the prompt.
And the input box has its new height before it is drawn: else it would
scroll, and show the rest of the text a moment later."
  (let ((start (marker-position xide-chat--input)))
    (when (< (point) start) (goto-char start))
    ;; what you selected can be deleted, also when you began in the prompt
    (when (and (mark t) (< (mark t) start)) (set-marker (mark-marker) start)))
  (when (timerp xide-chat--composer-timer)
    (cancel-timer xide-chat--composer-timer)
    (xide-chat--refresh-composer))
  ;; what scrolls it (C-l) hides no text that there is room for
  (let* ((w (selected-window)) (height (alist-get w xide-chat--box-heights)))
    (when (and height (eq (window-buffer w) (current-buffer)) (> (window-start w) (point-min))
               (<= (+ height (xide-chat--top-edge-missed w)) (window-body-height w t)))
      (set-window-start w (point-min) t))))

(defun xide-chat--room (d)
  "Room of the input box in window D: its width, and its height with the chat's."
  (let ((chat (window-parameter d 'xide-dock-of)))
    (cons (window-body-width d t)
          (+ (window-pixel-height d) (if (window-live-p chat) (window-pixel-height chat) 0)))))

(defun xide-chat--on-resize (frame)
  "`window-size-change-functions': redraw input boxes of FRAME that have
other room (half screen to full screen, say): their edges and hints were
drawn for the old width, and a long text had its part of the old height."
  (dolist (w (window-list frame 'no-mini))
    (with-current-buffer (window-buffer w)
      (when (derived-mode-p 'xide-chat-input-mode)
        (let ((room (xide-chat--room w)))
          (unless (equal room (alist-get w xide-chat--box-room))
            (setf (alist-get w xide-chat--box-room) room)
            (xide-chat--composer-soon)))))))

(defun xide-chat--text-height (win)
  "Height of this input box's text in WIN, up to that of its frame.
A box that long is as high as it gets: the rest of a long paste is not
measured again with each key you type after it."
  (cdr (window-text-pixel-size win (point-min) (point-max) nil (frame-pixel-height (window-frame win)))))

(declare-function xide-cc-writing "xide-claude-code")

(defun xide-chat--writing ()
  "You are writing in this input box: its agent gets ready for the message.
Not for a side question: that one goes to an agent of its own."
  (let ((start (marker-position xide-chat--input)))
    (unless (or (= start (point-max)) (null xide-chat--agent)
                (string-prefix-p (buffer-substring-no-properties start (min (point-max) (+ start 4))) "/btw"))
      (xide-cc-writing xide-chat--agent))))

(defun xide-chat--composer-changed (beg _end _len)
  "Typing in the input: update the placeholder and the box's height.
Only when they may change: the box was or is now empty, or its text is
higher or lower, by a line, or by the 汉字 that are the first in theirs.
Plain typing costs nothing more."
  (when (and xide-chat--input (>= beg xide-chat--input))
    ;; what puts in a snippet narrows the buffer to it
    (save-restriction
      (widen)
      (xide-chat--writing)
      (let ((wins (get-buffer-window-list nil nil t)))
        ;; all that was in sight of a long text went
        (dolist (w wins)
          (when (= (window-start w) (point-max)) (set-window-start w (point-min) t)))
        (when (or (= beg xide-chat--input)
                  (= (marker-position xide-chat--input) (point-max))
                  ;; (in a second frame it may wrap elsewhere)
                  (seq-some (lambda (w) (not (eql (xide-chat--text-height w)
                                                  (alist-get w xide-chat--box-heights))))
                            wins))
          (xide-chat--composer-soon))))))

;;;; Scrolling and searching
;;
;; The cursor is in the input box nearly all the time, and what one wants to
;; scroll or to search is the chat above it: that works from there, too.

(defun xide-chat-to-end (agent)
  "Show the end of AGENT's chat, where what you say to it comes."
  (when-let* ((buf (xide-chat--find agent)))
    (with-current-buffer buf
      (goto-char (point-max))
      (dolist (w (get-buffer-window-list buf nil t)) (set-window-point w (point-max))))))

(defun xide-chat-scroll-up (&optional lines)
  "Scroll this chat on by LINES, or by a page, and no further than to its end.
There the window goes on with what the agent writes."
  (interactive "^P")
  (let* ((on (> (prefix-numeric-value lines) 0))
         (place (lambda () (list (window-start) (window-vscroll nil t))))
         (before (funcall place)))
    (unless (and on (xide-chat--end-in-sight-p nil)) (scroll-up-command lines))
    (when (xide-chat--end-in-sight-p nil)
      (xide-chat--end-to-edge (selected-window))
      (unless (region-active-p) (goto-char (point-max))))
    ;; (the wheel goes on until it hears this)
    (when (and on (equal (funcall place) before)) (signal 'end-of-buffer nil))))

(dolist (p '(scroll-command isearch-scroll)) (put 'xide-chat-scroll-up p t))

(defun xide-chat--input-scroll (lines here there)
  "Scroll by LINES with HERE what you write, when the box does not show it all.
Else, or at the end of it, scroll with THERE the other window: the chat,
or the floating viewer that lies over it."
  (or (and (or (> (window-start) (point-min)) (not (pos-visible-in-window-p (point-max))))
           (condition-case nil (progn (funcall here lines) t)
             ((beginning-of-buffer end-of-buffer) nil)))
      (funcall (or (command-remapping there) there) lines)))

(defun xide-chat-input-scroll-up (&optional lines)
  "In the input box: scroll the chat on by LINES, or by a page.
A text that the box does not show all of comes first."
  (interactive "^P")
  (xide-chat--input-scroll lines #'scroll-up-command #'scroll-other-window))

(defun xide-chat-input-scroll-down (&optional lines)
  "In the input box: scroll the chat back by LINES, or by a page.
A text that the box does not show all of comes first."
  (interactive "^P")
  (xide-chat--input-scroll lines #'scroll-down-command #'scroll-other-window-down))

(defun xide-chat-input-search ()
  "In the input box: search it, or the chat while there is nothing in it.
Give the search up, and you are back in the box."
  (interactive)
  (let ((box (selected-window)) (chat (window-parameter nil 'xide-dock-of)))
    (when (and (window-live-p chat) (string-empty-p (xide-chat--input-text))
               ;; (not under the viewer)
               (not (command-remapping 'scroll-other-window)))
      (let ((at-end (with-current-buffer (window-buffer chat) (xide-chat--follows-p chat))))
        (select-window chat)
        (when at-end (goto-char (point-max))))
      (setq xide-chat--search-from box))
    (call-interactively (or (car (memq this-original-command xide-chat--searches)) #'isearch-backward))))

;;;; The dock: the input box's window, under the chat's

(defun xide-chat-dock-window (win)
  "The input box's window docked under chat window WIN, or nil."
  (let ((d (window-parameter win 'xide-dock)))
    (and (window-live-p d) (eq (window-parameter d 'xide-dock-of) win) d)))

(defun xide-chat--untied-dock (win input)
  "The window under chat window WIN that shows INPUT, its box, and has no chat.
Or that says it has another one: the windows of a new tab or frame are
copies, and a copy of a box names the chat of the one it was made from."
  (let* ((d (and (window-combined-p win) (window-next-sibling win))) ; (not the one beside it)
         (of (and (window-live-p d) (window-parameter d 'xide-dock-of))))
    (and (window-live-p d) (eq (window-buffer d) input)
         (not (and (window-live-p of) (eq (xide-chat-dock-window of) d)))
         d)))

(defun xide-chat--dock-lines ()
  "Starting height of a dock, in lines: the box with one line of input."
  (+ 4 (if (> xide-ui-zoom 0) xide-ui-zoom 0)))

(defun xide-chat-dock (win)
  "Dock the input box of the chat shown in WIN under it.  Return its window."
  (let* ((agent (buffer-local-value 'xide-chat--agent (window-buffer win)))
         (input (and agent (xide-chat-input-buffer agent)))
         (d (xide-chat-dock-window win)))
    (when input
      (unless d
        (setq d (or (xide-chat--untied-dock win input)
                    (if-let* ((side (window-parameter win 'window-side)))
                        ;; side windows cannot be split: the box is the next slot down
                        (with-selected-frame (window-frame win)
                          (display-buffer-in-side-window
                           input `((side . ,side)
                                   (slot . ,(+ (or (window-parameter win 'window-slot) 0) 0.5))
                                   (window-height . ,(xide-side-size (xide-chat--dock-lines)))
                                   (dedicated . t))))
                      (let ((window-combination-limit t)) ; chat and box: one pair
                        (ignore-errors (split-window win (- (xide-chat--dock-lines)) 'below))))))
        (when d
          (set-window-parameter win 'xide-dock d)
          (set-window-parameter d 'xide-dock-of win)
          (set-window-parameter d 'no-delete-other-windows (window-parameter win 'no-delete-other-windows))))
      (when d
        (unless (eq (window-buffer d) input)
          (set-window-dedicated-p d nil)
          (set-window-buffer d input))
        (set-window-dedicated-p d t)
        (set-window-fringes d 1 1)
        (set-window-scroll-bars d 0 nil 0 nil)
        (with-current-buffer input (xide-chat--refresh-composer))
        d))))

(defvar xide-chat--counts-start 'unknown
  "Non-nil when Emacs counts what an overlay shows before the start of a
text in the height of that text.  Emacs 30 and 31 do not.")

(defun xide-chat--top-edge-missed (d)
  "Pixels by which the text of dock window D is higher than Emacs says.
That is the top edge of its card, where Emacs does not count it."
  (when (eq xide-chat--counts-start 'unknown)
    (setq xide-chat--counts-start
          (with-temp-buffer
            (insert "x")
            (let ((bare (cdr (buffer-text-pixel-size))))
              (overlay-put (make-overlay 1 1) 'before-string "x\n")
              (> (cdr (buffer-text-pixel-size)) bare)))))
  (cond (xide-chat--counts-start 0)
        ((xide-ui-can-round-p) xide-ui-corner-radius)
        (t (with-selected-window d (default-line-height)))))

(defun xide-chat--fit-dock (d)
  "Give dock window D the height of its input box, up to a part of the chat's."
  (when (and (window-live-p d) (window-parameter d 'xide-dock-of))
    (let* ((most (floor (* xide-chat-input-max-height (cdr (xide-chat--room d)))))
           (need (+ (cdr (window-text-pixel-size d (point-min) (point-max) nil (1+ most)))
                    (xide-chat--top-edge-missed d)))
           (delta (- (min need most) (window-body-height d t))))
      (window-preserve-size d nil nil)
      (unless (zerop delta)
        (let ((window-resize-pixelwise t))
          (ignore-errors (window-resize d delta nil t t))))
      (window-preserve-size d nil t)
      ;; it may have scrolled while the box was lower, or its text longer: from
      ;; the start again it scrolls no further than it has to
      (when (or (<= need most) (= (window-point d) (point-max)))
        (set-window-start d (point-min) t)))))

(defun xide-chat-sync-docks (&optional frame)
  "Every chat window of FRAME gets its input box docked under it.
A box whose chat window is gone, or shows something else, goes too, and
one that a window of its own shows gets its chat: a new frame or tab does,
made where the cursor nearly always is, and a frame with only that left.
Run from `window-buffer-change-functions': whatever puts a chat in a
window, the box follows."
  (let ((frame (if (framep frame) frame (selected-frame))))
    (when (frame-live-p frame)
      (dolist (w (window-list frame 'no-mini))
        (when (window-live-p w)
          (let ((of (window-parameter w 'xide-dock-of)))
            (cond
             (of
              (unless (and (window-live-p of)
                           (eq (window-parameter of 'xide-dock) w)
                           (buffer-local-value 'xide-chat--agent (window-buffer of))
                           (with-current-buffer (window-buffer of) (derived-mode-p 'xide-chat-mode)))
                ;; (a copy has its own chat just above it)
                (unless (when-let* ((above (window-prev-sibling w)) ((window-live-p above))
                                    (agent (buffer-local-value 'xide-chat--agent (window-buffer above))))
                          (and (eq w (xide-chat--untied-dock above (xide-chat-input-buffer agent)))
                               (xide-chat-dock above)))
                  (cond ((not (eq w (frame-root-window frame))) (xide-chat-undock w))
                        ;; all that there is in its frame: never another
                        ;; agent's box, which you would type to
                        (t (set-window-parameter w 'xide-dock-of nil)
                           (xide-chat--above-box w))))))
             ((with-current-buffer (window-buffer w) (derived-mode-p 'xide-chat-mode))
              (let ((d (xide-chat-dock-window w))
                    (want (xide-chat-input-buffer
                           (buffer-local-value 'xide-chat--agent (window-buffer w)))))
                (unless (and d (eq (window-buffer d) want))
                  (xide-chat-dock w))))
             ((eq (buffer-local-value 'major-mode (window-buffer w)) 'xide-chat-input-mode)
              (xide-chat--above-box w)))))))))

(defun xide-chat--above-box (w)
  "W shows an input box that belongs to no chat's window: show its chat above.
\(Unless there is one just above, which takes the box back.)"
  (let* ((agent (buffer-local-value 'xide-chat--agent (window-buffer w)))
         (chat (and agent (xide-chat-buffer agent)))
         (above (window-prev-sibling w)))
    (unless (or (not chat) (and (window-live-p above) (eq (window-buffer above) chat)))
      (set-window-dedicated-p w nil)
      (set-window-buffer w chat)
      (let ((d (xide-chat-dock w)) (frame (window-frame w)))
        (when (and d (eq w (frame-selected-window frame)))
          (set-frame-selected-window frame d))))))

(defvar xide--unpinned)

(defun xide-chat-undock (d)
  "Close dock window D (or, if it is the last window, show something else)."
  (when (window-live-p d)
    (let ((of (window-parameter d 'xide-dock-of)))
      (when (and (window-live-p of) (eq (xide-chat-dock-window of) d))
        (set-window-parameter of 'xide-dock nil))
      (set-window-parameter d 'xide-dock-of nil))
    (set-window-dedicated-p d nil)
    (unless (let ((xide--unpinned t)) (ignore-errors (delete-window d) t))
      (set-window-buffer d (other-buffer)))))

(defun xide-chat-undock-all ()
  "Close every input box window."
  (dolist (f (frame-list))
    (dolist (w (window-list f 'no-mini))
      (when (window-parameter w 'xide-dock-of) (xide-chat-undock w)))))

(add-hook 'window-buffer-change-functions #'xide-chat-sync-docks)

(defun xide-chat-dock-or-chat (win)
  "WIN, or the pair of it and its docked input box (to split or size as one)."
  (if (xide-chat-dock-window win) (window-parent win) win))

(declare-function xide--user-buffer "xide")

(defun xide-chat-split-right (&optional side)
  "Split the console, this input box with the chat above it, in two.
The new window, on the right (or on SIDE), shows the buffer of your own
that you were in last.  The box by itself would become two half ones."
  (interactive)
  (let ((chat (window-parameter nil 'xide-dock-of)) (side (or side 'right)))
    (if (or (not (window-live-p chat)) (window-parameter chat 'window-side))
        (split-window nil nil side)
      (let ((new (split-window (xide-chat-dock-or-chat chat) nil side)))
        (set-window-buffer new (xide--user-buffer))
        (set-window-prev-buffers new nil)   ; (it has had the box's buffer)
        new))))

(defun xide-chat-split-below ()
  "Like `xide-chat-split-right', with the new window below."
  (interactive)
  (xide-chat-split-right 'below))

(defun xide-chat-delete-window ()
  "Close the window of the chat above this input box, and the box with it.
The box by itself would come back."
  (interactive)
  (let ((chat (window-parameter nil 'xide-dock-of)))
    (delete-window (and (window-live-p chat) chat))))

(defun xide-chat-delete-other-windows ()
  "Close the other windows, but not the chat above this input box."
  (interactive)
  (let* ((chat (window-parameter nil 'xide-dock-of)) (chat (and (window-live-p chat) chat))
         (stays (and chat (window-parameter chat 'no-delete-other-windows))))
    (when chat (set-window-parameter chat 'no-delete-other-windows t))
    (unwind-protect (delete-other-windows)
      (when chat (set-window-parameter chat 'no-delete-other-windows stays)))))

;;;; Input

(defun xide-chat--input-text ()
  "Current prompt text (of the input box that goes with this buffer)."
  (with-current-buffer (xide-chat--input-of)
    (string-trim (buffer-substring-no-properties xide-chat--input (point-max)))))

(defun xide-chat-goto-input ()
  "Select the input box of this chat, its window, and go to the end."
  (interactive)
  (let* ((in (or (xide-chat--input-of) (user-error "Not an XIDE chat")))
         (w (or (get-buffer-window in)
                (and (derived-mode-p 'xide-chat-mode)
                     (xide-chat-dock (selected-window))))))
    (if (window-live-p w) (select-window w) (pop-to-buffer in))
    (goto-char (point-max))))

(defun xide-chat-input-up ()
  "In the input box: go up a line, in the column that the cursor is in.
From the end of the text Emacs would go to the first one: it takes the
column from where the hints below the text end."
  (interactive)
  (setq this-command 'previous-line)    ; (it is for the command after it)
  (let ((hints (mapcar (lambda (o) (cons o (overlay-get o 'before-string)))
                       (and (eobp) (seq-filter (lambda (o) (overlay-get o 'xide-edge))
                                               (overlays-in (point-max) (point-max)))))))
    (pcase-dolist (`(,o) hints) (overlay-put o 'before-string nil))
    (unwind-protect (call-interactively #'previous-line)
      (pcase-dolist (`(,o . ,s) hints) (overlay-put o 'before-string s)))))

(defun xide-chat-type-in-input (n)
  "Typed in the transcript: carry on in the input box (insert N times)."
  (interactive "p")
  (xide-chat-goto-input)
  (if (eq last-command-event ?@) (xide-chat-insert-file)
    (self-insert-command n last-command-event)))

(defun xide-chat-beginning-of-line (&optional n)
  "Move to the start of the line, or of the input after the prompt.
On the prompt line (\"❯ \") stop where your input starts, never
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

(defun xide-chat-insert-file ()
  "Mention a file: insert @ and the path of a file you pick.
The picker starts in the agent's folder and paths inside it are
relative.  Cancel with \\[keyboard-quit] to keep a plain @; after a
letter or digit (an e-mail address), @ is just @."
  (interactive)
  (unless (derived-mode-p 'xide-chat-input-mode) (xide-chat-goto-input))
  (if (and (> (point) (marker-position xide-chat--input))
           (string-match-p "[[:alnum:]]" (string (char-before))))
      (insert "@")
    (let* ((root (xide-chat--agent-root))
           (file (condition-case nil
                     (progn (xide--made-now root)
                            (read-file-name "@ file: " root nil t))
                   (quit nil))))
      (when (and file (not (string-empty-p file)))
        (let* ((abs (expand-file-name file root))
               (rel (if (xide--in-dir-p abs root) (file-relative-name abs root)
                      (abbreviate-file-name abs)))
               (rel (if (and (file-directory-p abs) (not (string-suffix-p "/" rel)))
                        (concat rel "/") rel)))
          (insert (xide-p (concat "@" (if (string-match-p " " rel) (format "\"%s\"" rel) rel))
                          'cyan)
                  " ")))
      (unless (and file (not (string-empty-p file))) (insert "@")))))

(defun xide-chat-send ()
  "Transmit the prompt to the agent."
  (interactive)
  (let ((in (xide-chat--input-of)))
    (unless (and in xide-chat--agent) (user-error "Not an XIDE chat buffer"))
    (with-current-buffer in
      (let* ((text (xide-chat--input-text)) (asking (xide-agent-asking xide-chat--agent))
             (btw (and (string-match "\\`/btw\\(?:[ \t\n]+\\|\\'\\)" text)
                       (string-trim (substring text (match-end 0)))))
             (clear (lambda () (let ((inhibit-read-only t)) (delete-region xide-chat--input (point-max))))))
        (when (equal btw "") (user-error "Usage: /btw QUESTION"))
        (cond
         ((string-empty-p text)
          ;; what you chose on the card is all you have to say
          (if asking (xide-chat-answer xide-chat--agent) (user-error "Empty prompt")))
         ;; a letter that a button of the card shows means that button
         ((and (member text '("y" "a" "n")) (not asking) (xide-agent-pending-call xide-chat--agent))
          (funcall clear)
          (if (equal text "n") (xide-agent-deny xide-chat--agent)
            (xide-agent-approve xide-chat--agent (equal text "a"))))
         (t
          ;; an answer that cannot be stays in the box
          (when (and asking (null btw)) (xide-agent-answer-text xide-chat--agent text))
          (push text xide-chat--history)
          (setq xide-chat--history-pos -1)
          (funcall clear)
          (if (and btw (not (eq (xide-agent-role xide-chat--agent) 'btw)))
              (xide-btw xide-chat--agent btw)
            (xide-chat-to-end xide-chat--agent)
            ;; inside a side thread, /btw just carries it on
            (when (or btw (not asking)) (xide-agent-send xide-chat--agent (or btw text))))))))))

;;;; Side questions (/btw)

(declare-function xide-btw-spawn "xide-pipeline")
(declare-function xide-float-show "xide-float")
(declare-function xide-float-mode "xide-float")
(declare-function xide-active-agent "xide")

(defun xide-btw (agent question)
  "Ask QUESTION on the side, without interrupting AGENT.
A read-only subagent answers it in the floating viewer (Claude Code:
in a fork of AGENT's session, so it knows the whole conversation); AGENT
carries on and its own conversation stays as it was.  Type follow-ups
in the viewer's input box.  In a chat, \"/btw QUESTION\" does the same."
  (interactive
   (let ((a (or xide-chat--agent (xide-active-agent) (user-error "No agent selected"))))
     (list a (read-string (format "/btw (%s): " (xide-agent-name a))))))
  (when (string-empty-p (string-trim question)) (user-error "Usage: /btw QUESTION"))
  (let ((child (xide-btw-spawn agent (string-trim question))))
    (xide-btw-show child)
    child))

(defun xide-btw-show (child)
  "Show side thread CHILD in the floating viewer, its input box selected."
  (let* ((buf (xide-chat-buffer child))
         (win (xide-float-show
               buf (concat (xide-p "✦ BTW // " 'rose :weight 'bold)
                           (xide-p (xide-agent-name child) 'fg :weight 'bold)
                           (xide-p "   asked on the side; the agent carries on" 'dim)))))
    (with-current-buffer (xide-chat-input-buffer child) (xide-float-mode 1))
    (when (window-live-p win)
      (with-selected-window win (goto-char (point-max)))
      (let ((d (or (xide-chat-dock-window win)
                   (xide-chat-dock win))))
        (when (window-live-p d) (select-window d) (goto-char (point-max)))))
    win))

(declare-function xide-toggle-fold "xide")

(defun xide-chat-fold ()
  "Fold/unfold the chat panel."
  (interactive)
  (xide-toggle-fold 'chat))

(defun xide-chat-stop ()
  "Stop what the agent of this buffer is doing: its turn, or else its checks."
  (interactive)
  (xide-stop (or xide-chat--agent (user-error "Not an XIDE chat"))))

(declare-function xide-resume "xide")
(declare-function xide-stop "xide")

(defun xide-chat-resume ()
  "Let the agent of this buffer carry on after it was stopped or failed."
  (interactive)
  (xide-resume xide-chat--agent))

(declare-function xide-undo "xide-undo")
(declare-function xide-undo--files "xide-undo")
(declare-function xide-undo-shows-p "xide-undo")

(defun xide-chat-undo (&optional again)
  "Take back what the agent of this buffer changed in its last turn.
AGAIN, a prefix argument: bring back what was taken back last."
  (interactive "P")
  (xide-undo (or xide-chat--agent (user-error "Not an XIDE chat")) again))

(declare-function xide-review "xide-review")

(defun xide-chat-review (&optional last)
  "Show what the agent of this buffer has changed, to review it.
LAST, a prefix argument: only what it changed in its last turn."
  (interactive "P")
  (xide-review (or xide-chat--agent (user-error "Not an XIDE chat")) (and last 'turn)))

(defun xide-chat--recall (delta)
  "Put the prompt DELTA steps further back in the history in the input box.
On this side of the newest one is what you were writing."
  (with-current-buffer (or (xide-chat--input-of) (user-error "Not an XIDE chat"))
    (let ((n (+ xide-chat--history-pos delta)))
      (when (and (>= n -1) (< n (length xide-chat--history)))
        (when (= xide-chat--history-pos -1)
          (setq xide-chat--unsent (buffer-substring-no-properties xide-chat--input (point-max))))
        (setq xide-chat--history-pos n)
        (let ((inhibit-read-only t))
          (delete-region xide-chat--input (point-max))
          (goto-char (point-max))
          (insert (if (= n -1) xide-chat--unsent (nth n xide-chat--history))))))))

(defun xide-chat-previous-input () "Previous prompt." (interactive) (xide-chat--recall 1))
(defun xide-chat-next-input () "Next prompt." (interactive) (xide-chat--recall -1))

(provide 'xide-chat)
;;; xide-chat.el ends here
