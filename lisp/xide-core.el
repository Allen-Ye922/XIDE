;;; xide-core.el --- Core state, faces and panel scheduler for XIDE  -*- lexical-binding: t; -*-

;;; Commentary:
;; Shared state for XIDE (AI agent IDE on Emacs): customization group,
;; faces, the agent registry, and the panel registry + lazy refresh
;; scheduler.  Panels are only rendered when they are visible and dirty,
;; and all invalidations are coalesced into one idle-timer flush, so the
;; UI stays responsive no matter how chatty the agents are.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup xide nil
  "Lightweight AI agent IDE built on Emacs."
  :group 'tools
  :prefix "xide-")

(defcustom xide-data-directory (locate-user-emacs-file "xide/")
  "Directory where XIDE keeps usage statistics and saved agents."
  :type 'directory)

(defconst xide-version "0.2.1" "Version of XIDE.")

;; On MS-Windows Emacs talks to subprocesses in the ANSI code page (GBK,
;; Shift-JIS...), but git and Claude Code speak UTF-8: without this,
;; non-ASCII file names, diffs and replies come out garbled.
(when (eq system-type 'windows-nt)
  (dolist (prog '("git" "claude" "curl" "rg"))
    (add-to-list 'process-coding-system-alist
                 (cons (format "\\(\\`\\|[/\\\\]\\)%s\\(\\.exe\\)?\\'" prog)
                       '(utf-8 . utf-8-unix)))))

(defcustom xide-style 'cockpit
  "Overall look of XIDE.
`cockpit': a HUD bar on top, the agent fleet and the worktree telemetry
in a left column of cards, and the focused agent's console (the PTY)
in the main window.  `classic': two side columns of panels.
Takes effect for panels and chat buffers created afterwards, so set it
before \\[xide]."
  :type '(choice (const :tag "Cyber-cockpit" cockpit) (const :tag "Classic columns" classic)))

(defun xide-cockpit-p ()
  "Non-nil when XIDE uses the cockpit layout."
  (eq xide-style 'cockpit))

(defcustom xide-refresh-delay 0.08
  "Idle seconds before dirty panels are re-rendered."
  :type 'number)

(defcustom xide-refresh-busy-interval 0.3
  "A panel redrawn because agents moved is redrawn at most this often (seconds).
Agents at work send many events a second; your own actions redraw at once."
  :type 'number)

;;;; Faces

(defface xide-header '((t :inherit bold :height 1.05))
  "Panel titles.")
(defface xide-section '((t :inherit font-lock-comment-face :weight bold))
  "Section separators inside panels.")
(defface xide-dim '((t :inherit shadow))
  "Secondary text.")
(defface xide-key '((t :inherit help-key-binding))
  "Key hints.")
(defface xide-active '((t :inherit highlight :extend t))
  "The active agent line.")
(defface xide-status-working '((t :foreground "#e5a50a" :weight bold))
  "Agent is working.")
(defface xide-status-waiting '((t :foreground "#e01b24" :weight bold))
  "Agent waits for user interaction.")
(defface xide-status-done '((t :foreground "#26a269"))
  "Agent finished its turn.")
(defface xide-status-error '((t :inherit error))
  "Agent failed.")
(defface xide-modified '((t :foreground "#e66100" :weight bold))
  "Files modified by the agent.")
(defface xide-read '((t :foreground "#3584e4"))
  "Files read by the agent.")
(defface xide-feature '((t :foreground "#9141ac" :weight bold))
  "Feature labels in the project map.")
(defface xide-user '((t :foreground "#1c71d8" :weight bold))
  "User prompts in chat.")
(defface xide-assistant '((t :foreground "#26a269" :weight bold))
  "Assistant headers in chat.")
(defface xide-tool '((t :inherit font-lock-comment-face))
  "Tool calls in chat.")

;;;; Agents registry (the struct lives in xide-agent.el)

(defvar xide--agents nil
  "All live agents, newest first.")

(defvar xide--active-agent nil
  "The agent every panel follows.")

(defun xide-active-agent ()
  "Return the active agent or nil."
  (and xide--active-agent (memq xide--active-agent xide--agents)
       xide--active-agent))

;;;; Status helpers

(defconst xide-status-groups
  '((waiting "AWAITING INPUT" magenta)
    (working "ACTIVE" amber)
    (finished "STANDBY" cyan))
  "Agent groups shown in the list: (GROUP LABEL COLOR).")

(defun xide-status-group (status)
  "Map an agent STATUS symbol to a display group."
  (pcase status
    ('waiting 'waiting)
    ('working 'working)
    (_ 'finished)))

(defun xide-status-face (status)
  "Face for STATUS."
  (pcase status
    ('waiting 'xide-status-waiting)
    ('working 'xide-status-working)
    ('error 'xide-status-error)
    (_ 'xide-status-done)))

(defun xide-status-icon (status)
  "Short static icon for STATUS."
  (pcase status
    ('waiting "◉") ('working "⚙") ('error "✗") ('stopped "■")
    ('idle "○") ('offline "↻") ('held "◷") (_ "✓")))

(defun xide-status-label (status)
  "Human label for STATUS."
  (pcase status
    ('waiting "WAITING") ('working "RUNNING") ('error "ERROR")
    ('stopped "STOPPED") ('idle "IDLE") ('offline "OFFLINE") ('held "LIMIT") (_ "DONE")))

;;;; Panel registry

(cl-defstruct xide-panel
  name            ; symbol
  title           ; string
  buffer-name     ; string
  render          ; function of no args, called in the panel buffer
  summary         ; optional one-line renderer used while folded
  mode            ; major mode function
  side slot size  ; display-buffer-in-side-window parameters
  (dirty t)       ; t: draw at the next flush; `later': see `xide-invalidate-later'
  (hideable t))

(defvar xide--panels nil
  "Alist (NAME . xide-panel) in registration order.")

(defvar xide--hidden-panels nil
  "Panel names the user has hidden.")

(defvar xide--folded nil
  "Panel names folded down to their title bar.")

(defun xide-panel-folded-p (name)
  "Non-nil when panel NAME is folded."
  (memq name xide--folded))

(defvar xide--layout-active nil
  "Non-nil while the IDE layout is shown.")

(defun xide-register-panel (name &rest props)
  "Register panel NAME with PROPS (see `xide-panel')."
  (let ((panel (apply #'make-xide-panel :name name props)))
    (setf (alist-get name xide--panels) panel)
    panel))

(defun xide-panel (name)
  "Return panel struct NAME."
  (alist-get name xide--panels))

(defun xide-panel-buffer (name &optional create)
  "Return buffer of panel NAME, creating it when CREATE."
  (let* ((panel (xide-panel name))
         (bname (xide-panel-buffer-name panel)))
    (or (get-buffer bname)
        (when create
          (with-current-buffer (get-buffer-create bname)
            (when (xide-panel-mode panel) (funcall (xide-panel-mode panel)))
            ;; drawn again and again, never edited: undo would only keep
            ;; a copy of each old drawing
            (buffer-disable-undo)
            (setq-local buffer-read-only t)
            (setq-local truncate-lines t)
            (setq-local cursor-in-non-selected-windows nil)
            (current-buffer))))))

(defun xide-side-size (size &optional horizontal)
  "What gives a new side window SIZE lines (columns when HORIZONTAL).
SIZE may be a fraction of the frame.  The window keeps the size it has
where there is no room: for a mere number, `display-buffer' fails in a
narrow frame that is split, and what was to be shown is there by half."
  (lambda (w)
    (when (window-combined-p w horizontal)
      (let ((want (if (integerp size) size
                    (round (* size (window-total-size (frame-root-window w) horizontal))))))
        (ignore-errors
          (window-resize w (- want (window-total-size w horizontal)) horizontal 'safe))))))

(defun xide-panel-visible-p (name)
  "Non-nil when panel NAME is displayed in some window."
  (let ((buf (xide-panel-buffer name)))
    (and buf (get-buffer-window buf t))))

(defvar xide-ui--metrics)
(defvar xide--flush-timer nil)
(defvar xide--later-timer nil)
(defvar xide--rendered-at nil "Alist: panel name -> `float-time' it was last drawn.")
(defvar xide--mode-lines-dirty nil "Non-nil: the next flush updates every mode line.")

(defun xide--schedule-flush ()
  (unless xide--flush-timer
    (setq xide--flush-timer
          (run-with-idle-timer xide-refresh-delay nil #'xide--flush))))

(defvar xide-ui-generation 0
  "Changes when everything is to be drawn again (palette, zoom, layout):
title bars cached from before are stale then.")

(defun xide-invalidate (&rest names)
  "Mark panels NAMES dirty (all panels when NAMES is nil) and schedule a flush."
  (unless names (setq xide-ui-generation (1+ xide-ui-generation)))
  (dolist (cell xide--panels)
    (when (or (null names) (memq (car cell) names))
      (setf (xide-panel-dirty (cdr cell)) t)))
  (xide--schedule-flush))

(defvar xide-ui-animate-pause)
(defvar xide-clock nil
  "Seconds between two frames of the animation while it runs, else nil.")

(defun xide-frames-p ()
  "Non-nil while the animation's frames follow each other: you are idle.
A frame also draws what agents did since the last one, so that all of it
takes one redisplay; timers of their own then only wait in case none comes."
  (let ((idle (and xide-clock (current-idle-time))))
    (and idle (>= (float-time idle) xide-ui-animate-pause))))

(defun xide-after-frames (n seconds)
  "SECONDS, or as long as the next N frames take if they come and it is more."
  (if (xide-frames-p) (max seconds (* (+ n 0.25) xide-clock)) seconds))

(defun xide--panel-wait (name)
  "Seconds until panel NAME may be drawn again for what agents did."
  (let ((since (- (float-time) (alist-get name xide--rendered-at 0))))
    ;; (before it was drawn: the clock was set back)
    (if (< since 0) 0 (- xide-refresh-busy-interval since))))

(defun xide-timer-on-p (timer seconds)
  "Non-nil when TIMER, if any, goes off in SECONDS or little more.
One that has longer to go is cancelled: the computer's clock was set back
since it was set, and it would wait for as long."
  (and timer
       (or (< (float-time (time-subtract (timer--time timer) nil)) (1+ seconds))
           (progn (cancel-timer timer) nil))))

(defun xide--flush-in (wait)
  "Schedule a flush in WAIT seconds, unless one is already on its way."
  (setq wait (+ (max wait 0) (xide-after-frames 2 0)))
  (cond ((<= wait 0) (xide--schedule-flush))
        ((not (xide-timer-on-p xide--later-timer wait))
         (setq xide--later-timer
               (run-with-timer wait nil (lambda ()
                                          (setq xide--later-timer nil)
                                          (xide--schedule-flush)))))))

(defun xide-invalidate-later (&rest names)
  "Like `xide-invalidate', for what agents did: a panel drawn less than
`xide-refresh-busy-interval' ago waits for the rest of it, also when
another panel is drawn meanwhile.  Events of busy agents come by the
dozen a second; their panels need not."
  (let ((wait nil))
    (dolist (cell xide--panels)
      (when (or (null names) (memq (car cell) names))
        ;; one that is to be drawn at once stays so
        (unless (xide-panel-dirty (cdr cell)) (setf (xide-panel-dirty (cdr cell)) 'later))
        (let ((w (xide--panel-wait (car cell)))) (setq wait (min w (or wait w))))))
    (when wait (xide--flush-in wait))))

(defun xide-update-mode-lines-later ()
  "Update every mode line with the next flush, once for many events."
  (setq xide--mode-lines-dirty t)
  (xide--flush-in 0))

(defun xide-update-mode-lines ()
  "Have every mode line and title bar drawn again, and nothing but those.
`force-mode-line-update' also has the buffer it is called in laid out
again from its first line on screen to its last: call it in one that is
on none."
  (setq xide--mode-lines-dirty nil)
  (with-temp-buffer (force-mode-line-update t)))

(defun xide--flush-mode-lines ()
  "Draw the mode lines and title bars at once when they are due.
On their own that is cheap; in one redisplay with text that changed,
every window would be laid out again."
  (when xide--mode-lines-dirty
    (xide-update-mode-lines)
    (redisplay)))

(defun xide--flush ()
  "Draw what is due: mode lines, and the visible dirty panels."
  (xide--flush-mode-lines)
  (xide--flush-panels))

(defun xide--flush-panels ()
  "Render every visible dirty panel whose turn it is."
  (when xide--flush-timer (cancel-timer xide--flush-timer))
  (when xide--later-timer (cancel-timer xide--later-timer))
  (setq xide--flush-timer nil xide--later-timer nil)
  (let ((next nil))
    (dolist (cell xide--panels)
      (let ((panel (cdr cell)))
        (when (and (xide-panel-dirty panel)
                   (xide-panel-visible-p (car cell)))
          (let ((wait (if (eq (xide-panel-dirty panel) 'later) (xide--panel-wait (car cell)) 0)))
            (if (<= wait 0) (xide-render-panel (car cell))
              (setq next (min wait (or next wait))))))))
    (when next (xide--flush-in next))))

(defvar-local xide--drawn-width nil
  "Panel: width in pixels of the window it was last drawn for.")

(defun xide--panels-on-resize (frame)
  "`window-size-change-functions': draw FRAME's panels for their new width.
Else they keep the old one until something happens in them."
  (dolist (cell xide--panels)
    (when-let* ((buf (xide-panel-buffer (car cell)))
                (drawn (buffer-local-value 'xide--drawn-width buf))
                (w (get-buffer-window buf frame)))
      (unless (= drawn (window-body-width w t)) (xide-invalidate (car cell))))))

(defvar xide-after-render-hook nil
  "Run in a panel buffer after it was rendered and point was restored.
Panels add to it buffer-locally.")

(defvar-local xide-render-scroll-top nil
  "Set by a renderer to scroll its windows back to the top after rendering.")

(defconst xide--item-properties
  '(xide-sub xide-agent xide-head                              ; fleet
    xide-git-file xide-git-commit                              ; git
    xide-map-file xide-map-dir xide-arch-group xide-arch-paths ; map
    xide-model xide-provider)                                  ; models
  "Text properties that tell what a line of a panel is about, finest first.")

(defun xide--same-item-p (a b)
  "Non-nil when A and B, values of such a property, are the same item."
  (or (eq a b) (and (or (stringp a) (consp a)) (equal a b))))

(defun xide--panel-place (pos)
  "Where POS is in the current panel: (LINE COLUMN PROPERTY VALUE OFFSET).
PROPERTY and VALUE name the item its line is about (nil: none), OFFSET
is the number of lines from the item's first one."
  (save-excursion
    (goto-char pos)
    (let* ((line (line-number-at-pos)) (col (current-column))
           (at (lambda (p) (or (get-text-property pos p)
                               (get-text-property (line-beginning-position) p))))
           (prop (seq-find at xide--item-properties))
           (value (and prop (funcall at prop)))
           (beg (if (or (null prop) (xide--same-item-p (get-text-property (line-beginning-position) prop)
                                                       value))
                    (line-beginning-position)
                  pos)))
      (when prop
        (while (and (> beg (point-min))
                    (xide--same-item-p (get-text-property (1- beg) prop) value))
          (setq beg (previous-single-property-change beg prop nil (point-min)))))
      (list line col prop value (- line (line-number-at-pos beg))))))

(defun xide--panel-find (place)
  "Where PLACE (see `xide--panel-place') is in the panel now drawn anew.
That is the same item, even if it moved, so that a key never acts on
another one than the one you put the cursor on.  Shown more than once,
it is the one nearest to the old line; gone, the old line itself."
  (pcase-let ((`(,line ,col ,prop ,value ,offset) place)
              (best nil) (off most-positive-fixnum))
    (when prop
      (let ((pos (point-min)))
        (while pos
          (when (xide--same-item-p (get-text-property pos prop) value)
            (let ((d (abs (- (+ (line-number-at-pos pos) offset) line))))
              (when (< d off) (setq best pos off d))))
          (setq pos (next-single-property-change pos prop)))))
    (save-excursion
      (if (not best)
          (progn (goto-char (point-min)) (forward-line (1- line)))
        (goto-char best)
        (forward-line offset)
        (unless (< (point) (or (next-single-property-change best prop) (point-max)))
          (goto-char best)))
      (move-to-column col)
      (point))))

(defun xide-render-panel (name)
  "Render panel NAME now, keeping point and scroll of its windows.
Point stays on the item it is on (see `xide--panel-find')."
  (let* ((panel (xide-panel name))
         (buf (xide-panel-buffer name t)))
    (setf (xide-panel-dirty panel) nil)
    (setf (alist-get name xide--rendered-at) (float-time))
    (with-current-buffer buf
      (let* ((inhibit-read-only t)
             (here (xide--panel-place (point)))
             (wins (mapcar (lambda (w)
                             (list w (xide--panel-place (window-point w))
                                   (line-number-at-pos (window-start w))))
                           (get-buffer-window-list buf nil t))))
        ;; (that of the frame with the keyboard, as `xide-ui-cols' has it)
        (when wins (setq xide--drawn-width (window-body-width (get-buffer-window buf t) t)))
        (erase-buffer)
        (condition-case err
            ;; measure the fonts once for the whole panel (see xide-ui.el)
            (let ((xide-ui--metrics (list t)))
              (funcall (if (and (xide-panel-folded-p name) (xide-panel-summary panel))
                           (xide-panel-summary panel)
                         (xide-panel-render panel)))
              (xide-mark-animated))
          (error (insert (format "\n  render error: %S\n" err))))
        (goto-char (xide--panel-find here))
        (pcase-dolist (`(,w ,place ,top) wins)
          ;; not the panel you are in: there it would lose your place
          (if (and xide-render-scroll-top (not (eq w (selected-window))))
              (progn (set-window-start w (point-min) t)
                     (set-window-point w (point-min)))
            (let* ((pt (xide--panel-find place))
                   ;; scrolled down, what you look at stays where it is
                   (top (if (= top 1) 1 (max 1 (+ top (- (line-number-at-pos pt) (car place)))))))
              (set-window-start w (save-excursion (goto-char (point-min))
                                                  (forward-line (1- top)) (point))
                                t)
              (set-window-point w pt))))
        (setq xide-render-scroll-top nil)
        (run-hooks 'xide-after-render-hook)))))

;;;; Colors that move: drawn once, recolored in place
;;
;; A pulsing color (`xide-pulse') is a color string that carries its
;; RECIPE, (FUNCTION . ARGS) giving the color of the current animation
;; frame.  After a panel is drawn its text in such colors is marked, and
;; each frame only that text is recolored: the rest of the panel, and its
;; redisplay, stay untouched.

(defun xide-animated-color (recipe)
  "The color RECIPE gives now, carrying RECIPE to make it again."
  (propertize (apply (car recipe) (cdr recipe)) 'xide-recipe recipe))

(defun xide-color-recipe (color)
  "Recipe of COLOR when it moves, else nil."
  (and (stringp color) (> (length color) 0) (get-text-property 0 'xide-recipe color)))

(defun xide--face-animated-p (face)
  "Non-nil when FACE (a face property value) has a color that moves."
  (cond ((stringp face) (xide-color-recipe face))
        ((consp face) (or (xide--face-animated-p (car face))
                          (xide--face-animated-p (cdr face))))))

(defun xide--face-now (face)
  "FACE with each color that moves set to its current frame."
  (cond ((stringp face) (let ((r (xide-color-recipe face))) (if r (xide-animated-color r) face)))
        ((consp face) (cons (xide--face-now (car face)) (xide--face-now (cdr face))))
        (t face)))

(defun xide-mark-animated ()
  "Mark the text of the current buffer whose colors move (see above)."
  (let ((pos (point-min)) (end (point-max)) next)
    (while (< pos end)
      (setq next (next-single-property-change pos 'face nil end))
      (when (xide--face-animated-p (get-text-property pos 'face))
        (put-text-property pos next 'xide-animated t))
      (setq pos next))))

(defun xide-reanimate (buffer)
  "Recolor the moving colors of BUFFER for the current frame, in place."
  (with-current-buffer buffer
    (let ((inhibit-read-only t) (buffer-undo-list t) (inhibit-modification-hooks t)
          (pos (point-min)) (end (point-max)) next)
      (while (and (< pos end)
                  (setq pos (text-property-not-all pos end 'xide-animated nil)))
        (setq next (min (next-single-property-change pos 'face nil end)
                        (next-single-property-change pos 'xide-animated nil end)))
        (put-text-property pos next 'face (xide--face-now (get-text-property pos 'face)))
        (setq pos next)))))

;;;; Asking

(defun xide-width-table ()
  "Widths of characters in which the signs XIDE draws with (─ │ ● …) are narrow.
In a Chinese, Japanese or Korean locale Emacs has them two columns wide;
terminals draw them in one, and so do the fonts of a frame."
  (let ((table char-width-table))
    (while (char-table-parent table) (setq table (char-table-parent table)))
    table))

(defun xide--choice-table (rows)
  "Completion table of ROWS, lists (NAME [DETAILS [MARK]]), in their order.
You type a NAME.  DETAILS and MARK are only shown, after it and before
it, in columns: with those in it, no name you typed was one, and the
spaces of the columns, each of which Emacs takes for the end of a word,
made it try for a minute what one character too many might mean."
  (let* ((names (mapcar #'car rows))
         (by-name (make-hash-table :test #'equal :size (length rows)))
         (mark (lambda (row) (if (nth 2 row) (concat (nth 2 row) " ") "")))
         (wide (lambda (row) (let ((char-width-table (xide-width-table)))
                               (string-width (concat (funcall mark row) (car row))))))
         (column nil)
         (after (lambda (name)
                  (let ((row (gethash name by-name)))
                    (if (null (nth 1 row)) ""
                      (unless column
                        (setq column (min 40 (apply #'max 0 (mapcar wide (seq-filter #'cadr rows))))))
                      (concat (make-string (+ 3 (max 0 (- column (funcall wide row)))) ?\s)
                              (propertize (nth 1 row) 'face 'completions-annotations)))))))
    (dolist (row rows) (puthash (car row) row by-name))
    (lambda (str pred action)
      (if (eq action 'metadata)
          `(metadata
            ;; their order in every completion UI
            (display-sort-function . identity)
            (cycle-sort-function . identity)
            (annotation-function . ,after)
            (affixation-function
             . ,(lambda (names)
                  (mapcar (lambda (n) (list n (funcall mark (gethash n by-name)) (funcall after n))) names))))
        (complete-with-action action names str pred)))))

(defun xide--read-row (prompt rows must default)
  "Ask with PROMPT for one of ROWS (see `xide--choice-table'): its name.
RET alone takes DEFAULT, which the prompt tells.  MUST is as for
`completing-read'."
  (let ((completion-ignore-case t)
        ;; any part of it will do
        (completion-styles (append completion-styles '(substring)))
        (completions-format (if (seq-some #'cadr rows) 'one-column completions-format)))
    (completing-read (format-prompt prompt default) (xide--choice-table rows) nil must nil nil default)))

(defun xide-read-choice (prompt choices &optional named default)
  "Ask with PROMPT for one of CHOICES: its VALUE.
They are lists (NAME VALUE [DETAILS [MARK]]); see `xide--choice-table'.
RET alone takes the one whose value is DEFAULT, or else the first one.
NAMED: it takes none, for what you would not want to do to the wrong one."
  (let ((times (make-hash-table :test #'equal)) (values (make-hash-table :test #'equal)) rows first)
    (dolist (c choices) (cl-incf (gethash (car c) times 0)))
    (dolist (c choices)
      ;; two of one name: neither of them is meant by the name alone
      (let ((name (car c)) (n 0))
        (when (> (gethash name times) 1)
          (while (progn (setq name (format "%s<%d>" (car c) (cl-incf n)))
                        (or (gethash name times) (gethash name values)))))
        (puthash name c values)
        (when (and default (null first) (equal (nth 1 c) default)) (setq first name))
        (push (cons name (cddr c)) rows)))
    (setq rows (nreverse rows))
    (let ((name (xide--read-row prompt rows t (unless named (or first (caar rows))))))
      (nth 1 (or (gethash name values) (user-error "Nothing chosen"))))))

;;;; Small rendering helpers

(defun xide-insert-key-hints (&rest pairs)
  "Insert key hints from PAIRS of (KEY . DESCRIPTION)."
  (insert " ")
  (dolist (p pairs)
    (insert (propertize (car p) 'face 'xide-key) " "
            (propertize (cdr p) 'face 'xide-dim) "  "))
  (insert "\n"))

(defun xide-insert-section (title)
  "Insert a section separator TITLE."
  (insert (propertize (format " ── %s " title) 'face 'xide-section)
          (propertize (make-string 3 ?─) 'face 'xide-section) "\n"))

(defun xide-count (n noun)
  "N NOUN, plural when N is not 1: 3 files."
  (format "%d %s%s" n noun (if (= n 1) "" "s")))

(defun xide-format-tokens (n)
  "Compact token count N."
  (cond ((null n) "0")
        ((>= n 1000000) (format "%.1fM" (/ n 1000000.0)))
        ((>= n 1000) (format "%.1fk" (/ n 1000.0)))
        (t (number-to-string n))))

(defun xide-format-duration (secs)
  "Compact duration SECS."
  (setq secs (max 0 (floor secs)))
  (cond ((< secs 60) (format "%ds" secs))
        ((< secs 3600) (format "%dm" (/ secs 60)))
        ((< secs 86400) (format "%dh%02dm" (/ secs 3600) (/ (% secs 3600) 60)))
        (t (format "%dd" (/ secs 86400)))))

(defun xide-format-when (time)
  "TIME, an epoch to come, in words: \"at 14:20\", \"Mon 06:44\", \"on Jan 4, 06:44\".
Not \"tomorrow\": it may be that day, and the words still stand there."
  (let ((system-time-locale "C") (now (float-time)))
    (format-time-string (cond ((equal (format-time-string "%F" time) (format-time-string "%F" now)) "at %H:%M")
                              ((< (- time now) (* 6 86400)) "%a %H:%M")
                              (t "on %b %-d, %H:%M"))
                        time)))

(defun xide-format-clock (time)
  "TIME, an epoch to come: 14:20, or Mon 06:44 when it is a day or more away."
  ;; (only plain letters in the format: where no locale is set, others break)
  (let ((system-time-locale "C"))
    (format-time-string (if (< (- time (float-time)) 86400) "%H:%M" "%a %H:%M") time)))

(defun xide-truncate (s n)
  "Truncate string S to N columns with an ellipsis; S itself when it fits.
Columns are counted a character at a time (`char-width'), in one pass
that stops at the cut.  `string-width', which `truncate-string-to-width'
also calls on the whole text, looks for composed characters at each
one: in a graphical frame milliseconds for a long reply that is not
plain ASCII.  A composed emoji counts as its parts, a little wide."
  (let* ((s (or s "")) (len (length s)) (i 0) (w 0)
         (ew (string-width "…")) (room (- n ew)) (cut nil))
    (while (and (< i len) (<= w n))
      (let ((cw (char-width (aref s i))))
        (when (and (not cut) (> (+ w cw) room)) (setq cut i))
        (setq w (+ w cw) i (1+ i))))
    (cond ((<= w n) s)
          ((< n 1) "")
          ((<= n ew) (truncate-string-to-width s n nil nil "…"))
          (t (concat (substring s 0 cut) "…")))))

(defun xide-path-cols (path &optional from)
  "Columns that PATH takes, or what is behind its first FROM characters.
Most have a column for each letter: nothing is to be measured then."
  (if (= (string-bytes path) (length path)) (- (length path) (or from 0))
    (string-width path from)))

(defun xide-path-inner (path from)
  "Where PATH goes on behind the first directory after FROM, nil at the last name."
  (let ((slash (string-search "/" path from)))
    (and slash (< (1+ slash) (length path)) (1+ slash)))) ; (a directory ends with one)

(defun xide-truncate-path (path n)
  "PATH cut to N columns: its first directories go, as in …/login/form.tsx.
What the file is called goes last."
  (let* ((from 0) (cols (xide-path-cols path)) next)
    (while (and (> (+ cols (if (= from 0) 0 2)) n) (setq next (xide-path-inner path from)))
      (setq from next cols (xide-path-cols path from)))
    (cond ((and (= from 0) (<= cols n)) path)
          ((and (> from 0) (<= (+ 2 cols) n)) (concat "…/" (substring path from)))
          (t (xide-truncate (substring path from) n)))))

(defun xide-path-shown (path n)
  "PATH as `xide-truncate-path' cuts it to N columns, for text that is searched.
Directories that go are only not shown: a search and a copy find them."
  (let* ((cut (xide-truncate-path path n)) (inner (string-remove-prefix "…/" cut)))
    (if (or (eq cut path) (equal inner cut) (not (string-suffix-p inner path))) cut
      (concat (propertize (substring path 0 (- (length inner))) 'display "…/") inner))))

(defun xide-pad (s n)
  "Truncate or pad S to exactly N columns."
  (truncate-string-to-width (or s "") n nil ?\s "…"))

;;;; JSON

(defun xide-json-encode (obj)
  "OBJ as a JSON string: alists and plists, vectors as arrays, strings, numbers.
The result is a multibyte string, safe to embed in other JSON.
JSON cannot carry a raw byte or half a character, which the output of a
tool may hold: each becomes a replacement character."
  (let ((s (condition-case nil (json-serialize obj :null-object :null :false-object :false)
             (wrong-type-argument
              (json-serialize (xide--clean-strings obj) :null-object :null :false-object :false)))))
    (if (multibyte-string-p s) s (decode-coding-string s 'utf-8-unix t))))

(defun xide--clean-strings (obj)
  "OBJ, its strings without what is not Unicode."
  (cond ((stringp obj)
         (concat (mapcar (lambda (c) (if (or (<= #xd800 c #xdfff) (> c #x10ffff)) #xfffd c))
                         (if (multibyte-string-p obj) obj (decode-coding-string obj 'utf-8-unix)))))
        ((vectorp obj) (vconcat (mapcar #'xide--clean-strings obj)))
        ((hash-table-p obj)
         (let ((h (make-hash-table :test #'equal)))
           (maphash (lambda (k v) (puthash (xide--clean-strings k) (xide--clean-strings v) h)) obj)
           h))
        ((proper-list-p obj) (mapcar #'xide--clean-strings obj))
        ((consp obj) (cons (car obj) (xide--clean-strings (cdr obj))))
        (t obj)))

(defun xide-json-decode (str)
  "Parse JSON STR into alists and vectors."
  (json-parse-string str :object-type 'alist :array-type 'array
                     :null-object nil :false-object :false))

(defun xide-alist-path (obj &rest keys)
  "Walk OBJ (alist/vector) through KEYS (symbols or integers)."
  (dolist (k keys obj)
    (setq obj (cond ((null obj) nil)
                    ((integerp k) (and (vectorp obj) (< k (length obj)) (aref obj k)))
                    (t (alist-get k obj))))))

;;;; Git helpers (synchronous, for quick queries only)

(defvar xide-git-slow (cons 0 "")
  "The last git command that held Emacs up for a second or more: (WHEN . WHAT).
The phones notice, and the log of their connections says why.")

(defvar xide--exiting nil "Non-nil while Emacs exits: nothing new begins.")

(defconst xide--git-options '("--no-optional-locks" "-c" "core.quotePath=false")
  "Options for each git command.
File names come as they are, not \\344\\270\\255.py.  And a look at the files
an agent works on does not lock the index: its `git add' would fail.")

(defvar xide--answers)                  ; further down, with `xide--aside'

(defun xide--call-git (destination args)
  "Run git ARGS in `default-directory', its output to DESTINATION.
Return its exit code, as `call-process' does.  Emacs waits for it, but
not within `xide--aside'."
  (cond
   ((not (file-directory-p default-directory))
    ;; a worktree that was deleted, say: git fails, Emacs should not
    (when (eq destination t) (insert "no such folder: " default-directory))
    128)
   (xide--answers
    (let* ((dir default-directory) (env process-environment)
           (said (xide--await (cl-list* dir destination (getenv "GIT_INDEX_FILE") args)
                              (lambda (answer)
                                (let ((default-directory dir) (process-environment env))
                                  (xide--git-start destination args answer))))))
      (insert (cdr said))
      (car said)))
   (t
    (let ((start (float-time))
          (coding-system-for-read (or coding-system-for-read 'utf-8-unix)))
      (prog1 (apply #'call-process "git" nil destination nil (append xide--git-options args))
        (xide--git-took start args))))))

(defun xide--git-took (start args)
  "Emacs waited for git ARGS since START: see `xide-git-slow'."
  (when (> (- (float-time) start) 1)
    (setq xide-git-slow (cons (float-time) (concat "git " (car args))))))

(defun xide--git (dir &rest args)
  "Run git ARGS in DIR; return trimmed output, or nil on failure."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory dir)))
      (when (eql 0 (xide--call-git '(t nil) args))
        (string-trim-right (buffer-string))))))

(defun xide--git-said (dir args)
  "Run git ARGS in DIR: (EXIT-CODE . OUTPUT), with what it complains of."
  (with-temp-buffer
    (let* ((default-directory (file-name-as-directory dir)) (code (xide--call-git t args)))
      (cons code (string-trim (buffer-string))))))

(defun xide--git-lines (dir &rest args)
  "Output lines of git ARGS in DIR."
  (let ((out (apply #'xide--git dir args)))
    (and out (not (string-empty-p out)) (split-string out "\n"))))

(defconst xide--emacs-files "\\(?:\\`\\|/\\)\\(?:\\.#[^/]*\\|#[^/]*#\\|[^/]*~\\)\\'"
  "The names of what Emacs keeps beside a file that you edit: no work of anybody.")

(defun xide--git-status-lines (said)
  "The lines of git status --porcelain, which SAID that.
Without what Emacs keeps beside a new file, or one that you edit."
  (seq-remove (lambda (l) (and (string-prefix-p "?? " l) (string-match-p xide--emacs-files (substring l 3))))
              (split-string (or said "") "\n" t)))

;; Before a worktree goes: what only it has.

(defconst xide--git-loose '("status" "--porcelain" "--untracked-files=normal" "--ignore-submodules=none")
  "Git arguments that list all that is not committed.
Also what you have set git not to mention: new files, say.")

(defconst xide--git-inner
  '("submodule" "--quiet" "foreach" "--recursive"
    "test -z \"$(git rev-list -n 1 HEAD --branches --not --remotes --tags; git stash list -n 1)\" || echo \"$sm_path\"")
  "Git arguments that tell of other repositories in a worktree.
The submodules that have commits which were not pushed; and it fails
when there is one that is no submodule.")

(defun xide--git-inner-why (said)
  "What a worktree has that would be lost with it, or nil.
Git SAID that to `xide--git-inner' there: see `xide--git-said'."
  (let ((out (cdr said)))
    (cond ((not (eql 0 (car said)))
           (if (string-match "path '\\([^'\n]+\\)'" out) (format "%s is a git repository of its own" (match-string 1 out))
             (concat "git submodule: " (truncate-string-to-width (replace-regexp-in-string "[\n ]+" " " out) 120))))
          ((not (string-empty-p out))
           (format "there are commits in %s that were not pushed" (string-join (split-string out "\n" t) ", "))))))

;; What asks git one thing after the other reads best as a plain function.
;; But each answer takes a while, in a large repository above all, and
;; Emacs is not to stand still until it has them all.

(defvar xide--answers nil
  "What is known to the function that `xide--aside' calls, a hash table; else nil.
Its keys are what was asked, its values lists of the answer.")

(defun xide--aside (fn then)
  "Call FN, which asks git, then THEN with its value, or nil and its error.
FN reads as if git answered at once, but Emacs does not wait: where an
answer is not there yet, FN ends, git is asked in the background, and
FN is called again from its beginning, until it has all it asks for.
So git runs each of its commands once, and asked the same again it says
the same; all else that FN does, it does several times.  What is to be
done once, THEN does."
  (let ((answers (make-hash-table :test #'equal)) go)
    (setq go (lambda ()
               (let* (value err
                      (open (catch 'xide--await
                              (let ((xide--answers answers))
                                (condition-case e (setq value (funcall fn))
                                  (error (setq err e))))
                              nil)))
                 (if open (xide--ask open answers go)
                   (funcall then value err)))))
    (funcall go)))

(defun xide--await (question start)
  "The answer to QUESTION, for a function that `xide--aside' calls.
Unless it is known, that function ends here, and START is called, once,
with a function that takes the answer."
  (if-let* ((answer (gethash question xide--answers))) (car answer)
    (throw 'xide--await (list (cons question start)))))

(defun xide--await-each (fn list)
  "The values of FN for the elements of LIST.
What they have to wait for in `xide--aside', they wait for side by side."
  (let (values open)
    (dolist (x list)
      (let* (there (got (catch 'xide--await (prog1 (funcall fn x) (setq there t)))))
        (if there (push got values) (setq open (append open got)))))
    (when open (throw 'xide--await (cl-delete-duplicates open :key #'car :test #'equal)))
    (nreverse values)))

(defun xide--ask (questions answers then)
  "Have QUESTIONS answered into the table ANSWERS, then call THEN.
They are conses as in `xide--await'.  As many are at work at a time as
this machine has processors."
  (let ((left (length questions)) next)
    (setq next (lambda ()
                 (when-let* ((q (pop questions)))
                   (funcall (cdr q) (lambda (answer)
                                      (puthash (car q) (list answer) answers)
                                      (if (zerop (cl-decf left)) (funcall then) (funcall next)))))))
    (dotimes (_ (max 2 (num-processors))) (funcall next))))

(defun xide--git-process (destination args out sentinel)
  "Start git ARGS with SENTINEL; what it says comes into the buffer OUT.
Unless DESTINATION is t, its complaints go to a process of their own,
which goes with OUT: see `xide--call-git'."
  (let* ((coding-system-for-read 'utf-8-unix)
         (stderr (unless (eq destination t)
                   (make-pipe-process :name "xide-git-stderr" :buffer out :noquery t
                                      :filter #'ignore :sentinel #'ignore)))
         (p (make-process :name "xide-git" :buffer out :noquery t :connection-type 'pipe
                          :command (append '("git") xide--git-options args)
                          :stderr stderr :sentinel sentinel)))
    (process-put p 'stderr stderr)
    ;; it has nothing to read (and may be over already)
    (ignore-errors (process-send-eof p))
    p))

(defun xide--git-start (destination args then)
  "Run git ARGS in the background, then THEN with (EXIT-CODE . OUTPUT).
OUTPUT is what goes to DESTINATION: see `xide--call-git'."
  (let ((out (generate-new-buffer " *xide-git*" t)))
    (condition-case err
        (xide--git-process destination args out
                           (lambda (p _e)
                             (unless (process-live-p p)
                               (let ((said (if (buffer-live-p out) (with-current-buffer out (buffer-string)) "")))
                                 (when (buffer-live-p out) (kill-buffer out))
                                 (funcall then (cons (process-exit-status p) said))))))
      (error (kill-buffer out)
             (funcall then (cons 128 (error-message-string err)))))))

(defun xide--git-each (asks)
  "What git says to each of ASKS, lists (DIR ARG...): a list, as from `xide--git'.
No answer depends on another, so git is asked side by side; Emacs waits
for all of them."
  (if (or xide--answers (null (cdr asks)))
      (xide--await-each (lambda (ask) (apply #'xide--git ask)) asks)
    ;; (most of the time goes into starting git, not into its work)
    (apply #'append (mapcar #'xide--git-beside (seq-partition asks 8)))))

(defun xide--git-beside (asks)
  "What `xide--git-each' does with ASKS, a few that run at the same time."
  (let ((start (float-time)) outs)
    (unwind-protect
        (let ((processes
               (mapcar (lambda (ask)
                         (let ((default-directory (file-name-as-directory (car ask)))
                               (out (generate-new-buffer " *xide-git*" t)))
                           (push out outs)
                           (and (file-directory-p default-directory)
                                (ignore-errors (xide--git-process nil (cdr ask) out #'ignore)))))
                       asks)))
          (mapcar (lambda (p)
                    (when p
                      ;; for git alone, and without timers: nothing else happens meanwhile
                      (while (process-live-p p)
                        (accept-process-output p 0.1 nil 1)
                        (accept-process-output (process-get p 'stderr) 0 nil 1))
                      (while (accept-process-output p 0 nil 1))
                      (when (eql 0 (process-exit-status p))
                        (with-current-buffer (process-buffer p) (string-trim-right (buffer-string))))))
                  processes))
      ;; (`C-g' ends those that still run)
      (mapc #'kill-buffer outs)
      (xide--git-took start (cdar asks)))))

(defun xide--branch-ref (branch)
  "BRANCH as git is told of it: a tag may have its name, and would come first.
\"HEAD\" and the id of a commit stay what they are."
  (let ((case-fold-search nil))
    (if (string-match-p "\\`\\(?:HEAD\\|[0-9a-f]\\{40,\\}\\)\\'" branch) branch
      (concat "refs/heads/" branch))))

(defun xide--nul-parts (out)
  "The parts of OUT, which a program printed with a NUL after each.
What it had to say in between (of a folder it may not read, for example)
ends with a newline, and is left out."
  (delete "" (mapcar (lambda (p) (if (string-search "\n" p) (car (last (split-string p "\n"))) p))
                     (split-string out "\0"))))

(defun xide--files-command (root)
  "Command that lists the files of ROOT, for `xide--files-listed'."
  (cond ((locate-dominating-file root ".git")
         '("git" "ls-files" "-co" "--exclude-standard" "--deduplicate" "-z"))
        ;; find.exe on Windows searches text, it does not list files
        ((eq system-type 'windows-nt)
         (list shell-file-name shell-command-switch "dir /s /b /a-d"))
        (t '("find" "." "-type" "f" "-not" "-path" "*/.git/*" "-print0"))))

(defun xide--files-listed (root out)
  "Files of ROOT, relative to it, in OUT, what `xide--files-command' printed."
  (if (string-search "\0" out)
      (mapcar (lambda (p) (string-remove-prefix "./" p)) (xide--nul-parts out))
    ;; dir on Windows: whole paths, a line each
    (delq nil (mapcar (lambda (p)
                        (let ((p (string-replace "\\" "/" p)))
                          (and (string-prefix-p root p t) (substring p (length root)))))
                      (split-string out "[\r\n]+" t)))))

(defvar xide--places (make-hash-table :test #'equal)
  "Folder -> (GIT . what `xide--in-git' returns), GIT being the .git it has.")

(defun xide--in-git (dir)
  "Where DIR is in git: (TOP PREFIX COMMON), or nil when it is in no repository.
TOP is the main repository, the shared one when DIR is in a worktree;
PREFIX is DIR as seen from its work tree, \"\" or \"sub/\"; COMMON is where
git keeps the repository.  Git is asked once, and again when DIR has
another .git: to start it takes its time, on Windows above all."
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         (git (xide--dot-git dir))
         (known (gethash dir xide--places)))
    (if (and git (equal git (car known))) (cdr known)
      (let* ((ask '("rev-parse" "--path-format=absolute" "--git-common-dir"))
             (said (and git (apply #'xide--git-lines dir (append ask '("--show-toplevel" "--show-prefix")))))
             ;; (in a bare one there is no work tree to tell of)
             (common (or (car said) (apply #'xide--git dir ask)))
             (repo (and common (directory-file-name common)))
             (here (and repo
                        (list (file-name-as-directory (if (string-suffix-p "/.git" repo) (file-name-directory repo)
                                                        (or (nth 1 said) dir)))
                              (or (nth 2 said) "") (file-name-as-directory common)))))
        (if (and git here) (puthash dir (cons git here) xide--places) (remhash dir xide--places))
        here))))

(defun xide--dot-git (dir)
  "The .git of the work tree DIR is in, and when it was written; or nil.
That of a repository is a folder, which stays: no time is told then."
  (when-let* ((at (locate-dominating-file dir ".git")) (file (expand-file-name ".git" at)))
    (cons file (unless (file-directory-p file)
                 (file-attribute-modification-time (file-attributes file))))))

(defun xide--worktree-of (dir top)
  "Git made DIR, a worktree of the repository at TOP: `xide--in-git' need not ask."
  (pcase-let ((`(,repo ,_ ,common) (xide--in-git top)) (git (xide--dot-git dir)))
    (when (and git (string-suffix-p "/.git/" (or common "")))
      (puthash (file-name-as-directory (expand-file-name dir)) (list git repo "" common) xide--places))))

(defun xide--repo-top (dir)
  "Main repository of DIR (the shared repo when DIR is a worktree), or nil."
  (car (xide--in-git dir)))

(defun xide--home-in (wt home)
  "The project in HOME as WT, a worktree of its repository, has it.
WT itself when the project is the whole repository, or when the branch
checked out in WT lacks the project's folder."
  (let* ((sub (or (nth 1 (xide--in-git home)) ""))
         (dir (expand-file-name sub wt)) (m (xide--making wt)))
    (file-name-as-directory
     (if (cond ((string-empty-p sub))
               ;; its files are not there yet: git knows what comes
               (m (equal (xide--git home "cat-file" "-t" (concat (xide--branch-ref (nth 2 m)) ":" (directory-file-name sub))) "tree"))
               (t (file-directory-p dir)))
         dir wt))))

;;;; Worktrees that git is still writing
;;
;; Git writes every file of a new worktree, which takes seconds in a large
;; repository.  It does so in the background (`xide--worktree-make').  The
;; agent that works there is made at once, and what you tell it waits
;; until its files are there.  Till then nobody asks git about them: it
;; would call every file deleted.

(defvar xide--making nil
  "The worktrees git is writing: lists (DIR PROCESS BRANCH FUNCTION...).
Each FUNCTION is called when git is done: see `xide--when-made'.  What
went wrong then is in the place of PROCESS.")

(defun xide--making (dir)
  "The entry in `xide--making' of the worktree DIR is in; nil if there is none."
  (when xide--making
    (let ((dir (file-name-as-directory (expand-file-name dir))))
      (seq-find (lambda (m) (string-prefix-p (car m) dir)) xide--making))))

(defun xide--when-made (dir fn)
  "Call FN once the files in DIR are there: now, or when git has written them.
Its argument is nil, or what git said when it could not."
  (if-let* ((m (xide--making dir))) (nconc m (list fn))
    (funcall fn nil)))

(defun xide--made-now (dir &optional enough)
  "Wait until the files in DIR are there, if git is still writing them.
Return nil, or what git said when it could not.  With ENOUGH, a
function, wait only until it returns non-nil."
  (if xide--answers (xide--await (list 'made dir) (lambda (answer) (xide--when-made dir answer)))
    (when-let* ((m (xide--making dir)) (p (nth 1 m)))
      (with-temp-message (unless enough (format "Git still writes %s..." (abbreviate-file-name (car m))))
        ;; for git alone, and without timers: nothing else happens on the way
        (while (and (process-live-p p) (not (and enough (funcall enough))))
          (accept-process-output p (if enough 0.01 1) nil 1)))
      ;; while others have something to say, Emacs does not tell of its end
      (when (and (memq m xide--making) (not (process-live-p p)))
        (while (accept-process-output p 0 nil 1))
        (let ((tell (process-sentinel p)))
          (set-process-sentinel p #'ignore)
          (funcall tell p "finished\n")))
      (unless (memq m xide--making) (nth 1 m)))))

;;;; Projects
;;
;; A project is the root folder of a product.  One XIDE can have several
;; open; each keeps its own agents and UI state under
;; <xide-data-directory>/projects/<key>/.

(defvar xide-projects nil
  "Roots of the projects open in this XIDE, in the order they were opened.")

(defvar xide-project nil
  "The current project: the focused agent's, else the one opened last.
nil before a project is chosen.")

(defun xide-dir (dir)
  "Canonical form of directory DIR (symlinks resolved, trailing slash)."
  (file-name-as-directory (file-truename (expand-file-name dir))))

(defun xide-project-of (dir)
  "Project root that DIR belongs to: its main git repository, else DIR."
  (xide-dir (or (xide--repo-top dir) dir)))

(defun xide-project-name (&optional root)
  "Short name of project ROOT (default: the current project)."
  (let ((r (or root xide-project)))
    (and r (file-name-nondirectory (directory-file-name r)))))

(defvar xide--project-keys (make-hash-table :test #'equal)
  "(XIDE-DATA-DIRECTORY . ROOT) -> what `xide--project-key' found.")

(defun xide--plain-key (root)
  "Path of project ROOT in plain letters.
That of another project may come out the same: ~/登录 and ~/支付 do,
and so do ~/a/b and ~/a-b."
  (replace-regexp-in-string "[^A-Za-z0-9._-]+" "-" (string-trim (directory-file-name root) "/" "/")))

(defun xide--project-key (root)
  "Name of the folder with the data of project ROOT: its path in plain letters.
When another project has that one, some digits tell them apart."
  (let* ((root (xide-dir root)) (id (cons xide-data-directory root)))
    (or (gethash id xide--project-keys)
        (let* ((base (expand-file-name "projects/" xide-data-directory))
               (plain (xide--plain-key root))
               (own (concat plain "-" (substring (sha1 (encode-coding-string root 'utf-8-emacs)) 0 8)))
               (other (plist-get (xide-read-sexp (expand-file-name (concat plain "/project.eld") base)) :root)))
          (puthash id (if (or (file-exists-p (expand-file-name own base))
                              (and other (not (xide--same-dir-p other root))))
                          own plain)
                   xide--project-keys)))))

(defun xide--same-dir-p (a b)
  "Non-nil when A and B are one directory, however each is written.
\(`file-equal-p' compares the times of their last change as well: now and
then it says no while a program makes files there.)"
  (let* ((a (xide-dir a)) (b (xide-dir b)) (id (lambda (dir) (file-attribute-file-identifier (file-attributes dir)))))
    (or (equal a b)
        (and (file-directory-p a) (file-directory-p b) (equal (funcall id a) (funcall id b))))))

(defun xide--in-dir-p (file dir)
  "Non-nil when FILE is in the directory DIR, which exists, or is DIR.
Links count as what they lead to, as for `file-in-directory-p', which
now and then says no while a program makes files in DIR."
  (and (file-directory-p dir) (string-prefix-p (xide-dir dir) (xide-dir file))))

(defun xide-project-dir (root)
  "Data directory of project ROOT (created on demand, with its index entry)."
  (let ((d (file-name-as-directory
            (expand-file-name (xide--project-key root)
                              (expand-file-name "projects" xide-data-directory)))))
    (unless (file-exists-p (expand-file-name "project.eld" d))
      (make-directory d t)
      (xide-write-sexp (expand-file-name "project.eld" d)
                       (list :root (abbreviate-file-name (xide-dir root)) :opened 0)))
    d))

(defvar xide--project-settings (make-hash-table :test #'equal)
  "(XIDE-DATA-DIRECTORY . ROOT) -> what project.eld says of that project, once read.")

(defun xide-project-get (root key)
  "What is kept under KEY with the project ROOT: :root, :opened, :check.
The fleet asks with every card that it draws: the file is read once."
  (let* ((id (cons xide-data-directory root)) (known (gethash id xide--project-settings 'unread)))
    (when (eq known 'unread)
      (setq known (xide-read-sexp (expand-file-name (format "projects/%s/project.eld" (xide--project-key root))
                                                    xide-data-directory)))
      (puthash id known xide--project-settings))
    (plist-get known key)))

(defun xide-project-put (root &rest kvs)
  "Keep KVS, a plist, with the project ROOT; what else is kept with it stays."
  (let* ((file (expand-file-name "project.eld" (xide-project-dir root)))
         (pl (or (xide-read-sexp file) (list :root (abbreviate-file-name (xide-dir root))))))
    (while kvs (setq pl (plist-put pl (pop kvs) (pop kvs))))
    (xide-write-sexp file pl)
    ;; (ROOT may be known by another name, too)
    (clrhash xide--project-settings)))

(defun xide-known-projects ()
  "Projects XIDE has data for, newest first.
Each entry is (ROOT OPENED-TIME AGENT-COUNT)."
  (let ((dir (expand-file-name "projects" xide-data-directory)) out)
    (when (file-directory-p dir)
      (dolist (d (directory-files dir t "\\`[^.]"))
        (let ((pl (xide-read-sexp (expand-file-name "project.eld" d))))
          (when (plist-get pl :root)
            (push (list (plist-get pl :root) (or (plist-get pl :opened) 0)
                        (length (and (file-directory-p (expand-file-name "agents" d))
                                     (directory-files (expand-file-name "agents" d) nil "\\.eld\\'"))))
                  out)))))
    (sort out (lambda (a b) (> (nth 1 a) (nth 1 b))))))

(defun xide-data-file (name)
  "Return absolute path of NAME inside `xide-data-directory', creating dirs."
  (let ((f (expand-file-name name xide-data-directory)))
    (make-directory (file-name-directory f) t)
    f))

(defmacro xide--no-lock (&rest body)
  "Run BODY, which writes files, without Emacs's file locks.
XIDEs side by side write some files at the same moment.  The one that
finds the other's lock would stop and ask what to do, and every agent
in it would wait for the answer."
  (declare (indent 0) (debug t))
  `(let ((create-lockfiles nil)) ,@body))

(defun xide--tmp-file (file)
  "Name of a file next to FILE to write it in; not the one of another Emacs."
  (format "%s.%d.tmp" file (emacs-pid)))

(defun xide-write-sexp (file sexp)
  "Write SEXP to FILE atomically."
  (let ((tmp (xide--tmp-file file))
        (create-lockfiles nil)
        (print-length nil) (print-level nil) (print-circle nil)
        ;; known: no scan of the whole text for a coding system that fits
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file tmp
      (set-buffer-file-coding-system 'utf-8-unix)
      (insert ";; -*- mode: lisp-data; coding: utf-8 -*-\n")
      (prin1 sexp (current-buffer)))
    (rename-file tmp file t)))

(defun xide-read-sexp (file)
  "Read one sexp from FILE or nil."
  (when (file-readable-p file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (read (current-buffer)))
      (error nil))))

(provide 'xide-core)
;;; xide-core.el ends here
