;;; xide.el --- Lightweight AI agent IDE on top of Emacs  -*- lexical-binding: t; -*-

;; Author: Yang Lu
;; Version: 0.2.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, ai, convenience

;;; Commentary:
;; XIDE turns Emacs into a light multi-agent IDE:
;;
;;   ┌ Agents ─────┐                        ┌ Chat (active agent) ─┐
;;   │ (always on) │                        │ model · mode · tokens │
;;   ├ Models/usage┤     your code          │                       │
;;   ├ Project map ┤     (normal windows)   ├ Git ──────────────────┤
;;   └─────────────┘                        └───────────────────────┘
;;
;; Every panel is a side window, so C-x 1 and your normal window
;; workflow keep working in the middle.  Selecting an agent re-targets all
;; panels.  All panels except the agent list can be hidden/shown.
;;
;; Entry points: `xide' (open), `xide-new-agent', `xide-login'.
;; Bind `xide-command-map' to a prefix, e.g.
;;   (global-set-key (kbd "C-c a") xide-command-map)

;;; Code:

;; All at once, without stopping to collect garbage on the way: with a
;; frame to look through, that takes longer than the loading itself.
(eval-and-compile
  (let ((gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024))))
    (mapc #'require '(xide-core xide-ui xide-provider xide-agent xide-claude-code xide-chat
                      xide-list xide-models xide-git xide-map xide-hud xide-pipeline
                      xide-mission xide-lead xide-remote xide-float xide-undo project))))

(defcustom xide-panel-layout nil
  "Where panels go: (PANEL SIDE SLOT HEIGHT-FRACTION).
SIDE is left, right, top or bottom.  nil means the layout of
`xide-style' (see `xide-cockpit-layout' and `xide-classic-layout').
In the cockpit the chat is not a side panel: it lives in the main window."
  :group 'xide
  :type '(choice (const :tag "Default of the style" nil)
                 (repeat (list symbol symbol integer number))))

(defconst xide-classic-layout
  '((agents left 0 0.40)
    (models left 1 0.22)
    (map    left 2 0.38)
    (chat   right 0 0.62)
    (git    right 1 0.38))
  "Classic layout: two columns of panels.")

(defconst xide-cockpit-layout
  '((hud    top 0 4)
    (agents left 0 0.62)
    (git    left 1 0.38)
    (models left 2 0.30)
    (map    left 3 0.30))
  "Cockpit layout: HUD on top, fleet and telemetry on the left.
A HEIGHT above 1 is a number of lines.")

(defun xide--layout ()
  "The panel layout in effect."
  (or xide-panel-layout
      (if (xide-cockpit-p) xide-cockpit-layout xide-classic-layout)))

(defcustom xide-left-width 38
  "Width of the left panel column (classic style)."
  :group 'xide
  :type 'integer)

(defcustom xide-cockpit-left-width 0.34
  "Width of the cockpit's left column: columns, or a fraction of the frame.
With a fraction it has 48 columns at least; where that leaves less than
60 for the console it gives way, down to 36, and in a frame of less than
60 columns to three fifths of it."
  :group 'xide
  :type 'number)

(defcustom xide-right-width 86
  "Width of the right panel column."
  :group 'xide
  :type 'integer)

(defun xide--side-width (side &optional frame yours)
  "Width of the panel column on SIDE of FRAME, in columns.
The console keeps 60 columns beside it, in the classic style your files
keep 30, as far as the panels do not get too narrow for that.
YOURS, when you dragged the column wider or narrower: the width you gave
it, and how many columns were left between the two sides then.  It has
that width again wherever the frame has the room."
  (let* ((cols (window-total-width (frame-root-window frame)))
         (left (cadr (assq 'left (xide--columns (or frame (selected-frame))))))
         (middle (if (xide-cockpit-p) 60 30))
         ;; what the column on the other side takes
         (other (cond ((not (eq side 'left)) (max xide-left-width (if left (window-total-width left) 0)))
                      ((xide-cockpit-p) 0)
                      (t 30)))
         (own (cond ((not (eq side 'left)) (min xide-right-width (max 30 (- cols other 30))))
                    ((not (xide-cockpit-p)) xide-left-width)
                    ((integerp xide-cockpit-left-width) xide-cockpit-left-width)
                    (t (max (min 36 (round (* 0.6 cols))) (min 48 (- cols middle))
                            (round (* xide-cockpit-left-width cols)))))))
    (if (not yours) own
      (min (car yours) (max own (- cols other (min middle (cdr yours))))))))

(defcustom xide-initially-hidden-panels nil
  "Panels hidden when XIDE opens, e.g. (models).
nil means the style's default: the cockpit opens with only the fleet and
the console, and shows the worktree panel (git), the models and the map
when you ask for them (`xide-toggle-git' and friends)."
  :group 'xide
  :type '(repeat symbol))

(defcustom xide-theme 'xide-cyber
  "Theme enabled when XIDE opens, so editor buffers blend with the panels.
Set to nil to keep your own theme (panels keep their console backdrop)."
  :group 'xide
  :type '(choice (const :tag "Keep my theme" nil) symbol))

(defcustom xide-frame-style t
  "When non-nil, restyle window seams.
Classic: thin 1px seams.  Cockpit: dark gaps with a thin edge, so every
panel reads as its own card."
  :group 'xide
  :type 'boolean)

(defconst xide--lisp-dir (file-name-directory (or load-file-name buffer-file-name)))

(defvar xide--saved-look nil
  "How Emacs looked before XIDE restyled it, restored by `xide-quit'.")

(defconst xide--styled-faces
  '((window-divider :foreground) (window-divider-first-pixel :foreground)
    (window-divider-last-pixel :foreground) (internal-border :background)
    (vertical-border :foreground) (vertical-border :background))
  "Global face attributes the cockpit frame style changes.")

(defcustom xide-hide-menu-bar t
  "When non-nil, the cockpit hides the frame's menu bar and tool bar.
The HUD is then the top of the frame.  They come back when XIDE quits.
\\[menu-bar-open] (F10) still opens the menus."
  :group 'xide
  :type 'boolean)

(defconst xide--styled-frame-params
  '(internal-border-width ns-appearance ns-transparent-titlebar menu-bar-lines tool-bar-lines
    min-width min-height buffer-predicate)
  "Frame parameters the frame style changes.")

(defun xide--save-look ()
  "Remember the user's own look, once, before XIDE changes it."
  (unless xide--saved-look
    (setq xide--saved-look
          (list :theme-was-on (and xide-theme (custom-theme-enabled-p xide-theme))
                :frame-title-format frame-title-format
                :divider-mode (bound-and-true-p window-divider-mode)
                :vars (mapcar (lambda (v) (cons v (symbol-value v)))
                              '(window-divider-default-right-width
                                window-divider-default-bottom-width
                                window-divider-default-places
                                use-dialog-box))
                :faces (mapcar (lambda (f) (list (car f) (cadr f)
                                                 (face-attribute (car f) (cadr f) nil)))
                               xide--styled-faces)
                ;; the backgrounds a frame has without XIDE
                :frame-faces (mapcar (lambda (f) (cons f (face-attribute f :background)))
                                     '(default fringe))
                :frames nil)))
  ;; each frame XIDE opens on
  (let ((frame (selected-frame)))
    (unless (assq frame (plist-get xide--saved-look :frames))
      (setq xide--saved-look
            (plist-put xide--saved-look :frames
                       (cons (cons frame (mapcar (lambda (p) (cons p (frame-parameter frame p)))
                                                 xide--styled-frame-params))
                             (plist-get xide--saved-look :frames)))))))

(defun xide--restore-look ()
  "Undo `xide--apply-frame-style' and the frame title: back to plain Emacs."
  (when-let* ((s xide--saved-look)
              ;; the frame stays as large as it is
              (frame-inhibit-implied-resize t))
    (setq xide--saved-look nil)
    (advice-remove 'tty-color-approximate #'xide-ui--nearest-color)
    (clear-face-cache)
    (when (and xide-theme (not (plist-get s :theme-was-on))
               (custom-theme-enabled-p xide-theme))
      (disable-theme xide-theme))
    (setq frame-title-format (plist-get s :frame-title-format))
    (dolist (v (plist-get s :vars)) (set (car v) (cdr v)))
    (window-divider-mode (if (plist-get s :divider-mode) 1 -1))
    (dolist (f (plist-get s :faces))
      (set-face-attribute (nth 0 f) nil (nth 1 f) (nth 2 f)))
    (remove-hook 'after-make-frame-functions #'xide--speak-utf-8)
    (mapc #'xide--speak-as-before (terminal-list))
    (pcase-dolist (`(,frame . ,params) (plist-get s :frames))
      (when (frame-live-p frame)
        (dolist (f (plist-get s :frame-faces))
          (set-face-background (car f) (cdr f) frame))
        (dolist (p params)
          (when (or (cdr p) (frame-parameter frame (car p)))
            (set-frame-parameter frame (car p) (cdr p))))))
    ;; (a menu bar comes back with the next redisplay)
    (redisplay)))

(defcustom xide-gc-cons-threshold (* 32 1024 1024)
  "`gc-cons-threshold' while XIDE is open, in bytes; nil leaves yours alone.
Emacs's default, 800 KB, is made for editing text.  With five agents
streaming it collects garbage ten times a second, which takes as much
time as everything else together.  A higher value of yours stays as it
is, and \\[xide-quit] puts yours back."
  :group 'xide
  :type '(choice (const :tag "Leave mine alone" nil) integer))

(defvar xide--gc-before nil
  "`gc-cons-threshold' before XIDE raised it, or nil when it has not.")

(defvar xide--gc-timer nil
  "Timer that sees to the garbage while you pause (`xide--gc-when-idle').")

(defun xide--raise-gc-threshold ()
  "Collect garbage less often while XIDE is open (`xide-gc-cons-threshold')."
  (when (and xide-gc-cons-threshold (< gc-cons-threshold xide-gc-cons-threshold))
    (setq xide--gc-before gc-cons-threshold
          gc-cons-threshold xide-gc-cons-threshold))
  (when xide--gc-before
    (xide--gc-when-idle #'xide--collect-garbage t)))

(defun xide--gc-when-idle (function repeat)
  "Call FUNCTION once you pause, if REPEAT each time, and no other for this."
  (when xide--gc-timer (cancel-timer xide--gc-timer))
  (setq xide--gc-timer (run-with-idle-timer 1 repeat function)))

(defun xide--lower-gc-threshold ()
  "Do `xide--restore-gc-threshold' once you pause.
Emacs collects garbage as soon as the threshold is low again, and leaving
XIDE would take ten times as long."
  (when xide--gc-before
    (xide--gc-when-idle #'xide--restore-gc-threshold nil)))

(defun xide--restore-gc-threshold ()
  "Undo `xide--raise-gc-threshold', unless it was set anew since."
  (when (and xide--gc-before (eql gc-cons-threshold xide-gc-cons-threshold))
    (setq gc-cons-threshold xide--gc-before))
  (when xide--gc-timer (cancel-timer xide--gc-timer))
  (setq xide--gc-before nil xide--gc-timer nil))

(defun xide--collect-garbage ()
  "Collect garbage while you pause, once half of what calls for it is there.
It takes some 50 ms, and one of your next keys would have to wait for it.
While you work in another program nothing waits, so it is left to Emacs."
  (when (and xide--gc-timer (not (xide-ui-away-p))
             (>= (float-time (or (current-idle-time) 0)) 1))
    (garbage-collect-maybe 2)))

(defun xide--apply-frame-style ()
  "Enable `xide-theme' and slim window seams.
The frame stays as large as it is, and where it is: the room of the bars
goes to the text.  Else Emacs asks for a new size with each of them, and
waits for the window system to give it, up to a tenth of a second."
  (let ((frame-inhibit-implied-resize t)) (xide--apply-frame-style-1)))

;; Where no locale is set, in a container or over some ssh logins, Emacs
;; takes the terminal for an ASCII one: ─ came out as \u2500 or ?, and a
;; Chinese letter that you typed was three Meta keys.

(defun xide--speak-utf-8 (frame)
  "Write FRAME's terminal in UTF-8, and read it so, if nothing says what it is."
  (when-let* ((top (tty-top-frame frame))
              ((null (terminal-coding-system frame))))
    (set-terminal-parameter frame 'xide-read-as
                            (list (keyboard-coding-system frame)
                                  (with-selected-frame top (nth 2 (current-input-mode)))))
    (xide--terminal-coding frame 'utf-8-unix 'utf-8-unix)))

(defun xide--speak-as-before (terminal)
  "Undo `xide--speak-utf-8', unless TERMINAL was set anew since."
  (pcase-let ((`(,keyboard ,meta) (terminal-parameter terminal 'xide-read-as)))
    (set-terminal-parameter terminal 'xide-read-as nil)
    (when (and keyboard (eq (terminal-coding-system terminal) 'utf-8-unix))
      (xide--terminal-coding terminal nil keyboard)
      (set-input-meta-mode meta terminal))))

(defun xide--terminal-coding (terminal coding keyboard)
  "Write TERMINAL in CODING and read it in KEYBOARD, and leave others alone."
  (let ((default-terminal-coding-system nil) (keyboard-coding-system nil))
    (set-keyboard-coding-system keyboard terminal)
    (set-terminal-coding-system coding terminal t))
  (let ((top (tty-top-frame terminal)))
    ;; (while it is suspended, Emacs cannot write to it)
    (when (frame-visible-p top) (redraw-frame top))))

(defun xide--apply-frame-style-1 ()
  "Do what `xide--apply-frame-style' says."
  (xide--save-look)
  (mapc #'xide--speak-utf-8 (frame-list))
  (add-hook 'after-make-frame-functions #'xide--speak-utf-8)
  ;; The panels keep their size: in a frame too small for them all, Emacs
  ;; would make it larger each time that it puts windows back, by `C-x t o'
  ;; say, and can crash if the mouse moves just then (30 and 31 with GTK).
  (set-frame-parameter nil 'min-width 1)
  (set-frame-parameter nil 'min-height 1)
  (set-frame-parameter nil 'buffer-predicate #'xide--your-buffer-p)
  (unless (advice-member-p #'xide-ui--nearest-color 'tty-color-approximate)
    (advice-add 'tty-color-approximate :around #'xide-ui--nearest-color)
    (clear-face-cache))
  (when xide-theme
    (add-to-list 'custom-theme-load-path xide--lisp-dir)
    (unless (custom-theme-enabled-p xide-theme)
      (load-theme xide-theme t)))
  (when xide-frame-style
    (let ((cockpit (xide-cockpit-p)))
      (setq window-divider-default-right-width (if cockpit 10 1)
            window-divider-default-bottom-width (if cockpit 10 1)
            window-divider-default-places t)
      (when cockpit
        (set-face-attribute 'window-divider nil :foreground (xide-c 'gap))
        ;; no seams: each panel is a filled card on the near-black frame
        (set-face-attribute 'window-divider-first-pixel nil :foreground (xide-c 'gap))
        (set-face-attribute 'window-divider-last-pixel nil :foreground (xide-c 'gap))
        (set-face-attribute 'internal-border nil :background (xide-c 'gap))
        ;; on a terminal the seam is a column of `|': make it a dark gap too
        (set-face-attribute 'vertical-border nil
                            :foreground (xide-c 'gap) :background (xide-c 'gap))
        (set-frame-parameter nil 'internal-border-width 10)
        (set-face-background 'default (xide-c 'gap) (selected-frame))
        (set-face-background 'fringe (xide-c 'gap) (selected-frame))
        ;; the HUD is the top of the frame: no light menu strip above it
        (when xide-hide-menu-bar
          (set-frame-parameter nil 'menu-bar-lines 0)
          (set-frame-parameter nil 'tool-bar-lines 0))))
    (window-divider-mode 1)
    (when (eq window-system 'ns)
      ;; Dark, transparent macOS title bar so the frame has no light strip.
      (set-frame-parameter nil 'ns-appearance 'dark)
      (set-frame-parameter nil 'ns-transparent-titlebar t))))

;;;###autoload
(defun xide-set-tone (tone)
  "Switch XIDE's color TONE (`deep', `soft' or `neon') everywhere, right away."
  (interactive
   (list (intern (xide--read-row "Tone" (mapcar (lambda (p) (list (symbol-name (car p)))) xide-ui-palettes) t
                                 (symbol-name (if (eq xide-ui-tone 'deep) 'soft 'deep))))))
  (setq xide-ui-tone tone)
  (xide-ui-apply-faces)
  (when (and xide-theme (custom-theme-enabled-p xide-theme))
    ;; The theme's faces are computed from the palette when its file loads.
    (disable-theme xide-theme)
    (load-theme xide-theme t))
  (when xide--layout-active (xide--apply-frame-style))
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when xide-ui--remaps (xide-ui-recolor-buffer))
      (when (derived-mode-p 'xide-sbs-mode) (xide-sbs-render))))
  (when (frame-live-p xide-float--frame)
    (set-face-background 'child-frame-border (xide-mix 'bg 'blue 0.35) xide-float--frame)
    (set-frame-parameter xide-float--frame 'background-color (xide-c 'bg))
    (set-face-background 'fringe (xide-c 'bg) xide-float--frame))
  (xide-invalidate)
  (xide-remote-page-changed)
  (message "XIDE tone: %s" tone))

(defcustom xide-notify-function #'xide-notify-message
  "Function called with (AGENT TEXT) when an agent needs you."
  :group 'xide
  :type 'function)

;;;; Panel registration

(defun xide--chat-placeholder-render ()
  (insert "\n\n")
  (if (and (display-images-p) (image-type-available-p 'svg))
      ;; three lines high, but never wider than the window
      (let* ((win (get-buffer-window (current-buffer) t))
             (room (if win (- (window-body-width win t) (* 5 (default-font-width))) 600)))
        (insert "   " (xide-logo nil (max 1.0 (min 3.0 (/ room (* 3.0 (default-font-height)))))) "\n"))
    (dolist (l xide-ui-logo)
      (insert "   " (xide-grad l 'cyan 'magenta :weight 'bold) "\n")))
  (let ((key (if (xide-cockpit-p) #'xide-hint #'xide-key)))
    (insert "\n\n   " (xide-ui--rows (- (or (xide-ui-cols) 80) 4) "   " "   "
                                     (list (funcall key "n" "spawn an agent")
                                           (if xide--agents (funcall key "⏎" "focus one on the left")
                                             (funcall key "o" "open a project"))))
            "\n")))

(defun xide--placeholder-header ()
  "Title bar of the console while it has no agent."
  (xide-ui-focus-bar (concat " " (if (< (xide-chat--header-room) 23) "" (xide-p "PTY // " 'dim))
                             (xide-p "no channel open" 'dim))
                     'cyan))

(xide-register-panel 'agents :title "Agents" :buffer-name "*xide-agents*"
                     :render #'xide-list--render :summary #'xide-list--summary
                     :mode #'xide-list-mode :hideable nil)
(xide-register-panel 'models :title "Models" :buffer-name "*xide-models*"
                     :render #'xide-models--render :summary #'xide-models--summary
                     :mode #'xide-models-mode)
(xide-register-panel 'map :title "Project map" :buffer-name "*xide-map*"
                     :render #'xide-map--render :summary #'xide-map--summary
                     :mode #'xide-map-mode)
(xide-register-panel 'git :title "Git" :buffer-name "*xide-git*"
                     :render #'xide-git--render :summary #'xide-git--summary
                     :mode #'xide-git-mode)
(xide-register-panel 'hud :title "HUD" :buffer-name "*xide-hud*"
                     :render #'xide-hud--render :mode #'xide-hud-mode)
(xide-register-panel 'chat :title "Chat" :buffer-name "*xide-chat*"
                     :render #'xide--chat-placeholder-render :mode #'xide--placeholder-mode)

(defvar xide--placeholder-mode-map (make-sparse-keymap)
  "Keys of the console while it has no agent; more at the end of this file.")

(defun xide-focus-fleet ()
  "Go to the fleet, to choose an agent there."
  (interactive)
  (when-let* ((w (xide--panel-window 'agents))) (select-window w)))

(define-derived-mode xide--placeholder-mode special-mode "XIDE"
  "Empty chat slot.
\\{xide--placeholder-mode-map}"
  (xide-ui-setup-buffer 'main)
  (xide-ui-title-bar '(:eval (xide--placeholder-header)))
  (setq-local mode-line-format (xide-ui-mode-line)))

;;;; Windows

(defvar xide--opening nil
  "Non-nil while `xide' puts its panels on the selected frame.")

(defun xide--frames ()
  "Frames that have XIDE's panels: one, unless you opened XIDE on another too."
  (seq-filter (lambda (f) (and (eq f (xide-float--parent f)) (xide-float--cockpit-frame-p f)))
              (frame-list)))

(defun xide--frame ()
  "Frame that has XIDE's panels, or the selected one if none has.
You may be in another: in the floating viewer, or where you edit."
  (let ((here (xide-float--parent)))
    (cond ((or xide--opening (xide-float--cockpit-frame-p here)) here)
          ((car (xide--frames)))
          (t here))))

(defun xide--to-frame ()
  "Go to the frame that has XIDE's panels.
From the floating viewer, that closes it: it covers them."
  (when (and (xide-float-live-p) (eq (selected-frame) xide-float--frame))
    (xide-float-close))
  (let ((f (xide--frame)))
    (unless (eq f (selected-frame)) (select-frame-set-input-focus f))))

(defun xide--ensure-layout ()
  "Go to XIDE's panels; open XIDE if no frame has them (any more)."
  (xide--to-frame)
  (unless (and xide--layout-active (xide-float--cockpit-frame-p (selected-frame))) (xide)))

(defun xide--panel-window (name &optional frame)
  "Window showing panel NAME, in FRAME or else in XIDE's."
  (seq-find (lambda (w) (eq (window-parameter w 'xide-panel) name))
            (window-list (or frame (xide--frame)) 'no-mini)))

(defun xide--panel-display-buffer (name)
  "Buffer that panel NAME should display."
  (if (and (eq name 'chat) (xide-active-agent))
      (xide-chat-buffer (xide-active-agent))
    (xide-panel-buffer name t)))

(defun xide--main-window ()
  "The largest ordinary (non-side) window of XIDE's frame."
  (let (best)
    (dolist (w (window-list (xide--frame) 'no-mini) best)
      (unless (window-parameter w 'window-side)
        (when (or (null best)
                  (> (* (window-total-width w) (window-total-height w))
                     (* (window-total-width best) (window-total-height best))))
          (setq best w))))))

(defun xide--show-chat-main ()
  "Cockpit: show the focused agent's console (the PTY) in the main window."
  (let* ((buf (xide--panel-display-buffer 'chat))
         (win (let ((w (xide--panel-window 'chat)))
                (if (and (window-live-p w) (not (window-parameter w 'window-side))) w
                  (xide--main-window)))))
    (when win
      (unless (eq (window-buffer win) buf)
        (set-window-dedicated-p win nil)
        (set-window-buffer win buf))
      (set-window-parameter win 'xide-panel 'chat)
      ;; C-x 1 elsewhere leaves it (and its input box, which copies this)
      (set-window-parameter win 'no-delete-other-windows t)
      (set-window-fringes win xide-ui-padding xide-ui-padding)
      (when (and (eq buf (xide-panel-buffer 'chat))
                 (xide-panel-dirty (xide-panel 'chat)))
        (xide-render-panel 'chat))
      (xide--dock-input win))
    win))

(defun xide--dock-input (win)
  "WIN shows a chat: dock its input box under it (or close a stale one)."
  (if (with-current-buffer (window-buffer win) (derived-mode-p 'xide-chat-mode))
      (xide-chat-dock win)
    (when-let* ((d (xide-chat-dock-window win))) (xide-chat-undock d))))

(defun xide--show-panel (name)
  "Display panel NAME in its side window."
  (with-selected-frame (xide--frame)
    (if (and (eq name 'chat) (not (assq 'chat (xide--layout))))
        (xide--show-chat-main)
      (xide--show-side-panel name))))

(defun xide--show-side-panel (name)
  "Display panel NAME in its side window (see `xide--layout')."
  (pcase-let* ((`(,_ ,side ,slot ,height) (assq name (xide--layout)))
               (buf (xide--panel-display-buffer name))
               (width (xide--side-width side))
               (win (let ((w (xide--panel-window name)))
                      ;; a cockpit console left in an ordinary window is not ours
                      (if (and w (not (window-parameter w 'window-side)))
                          (progn (set-window-parameter w 'xide-panel nil) nil)
                        w))))
    (if (window-live-p win)
        (unless (eq (window-buffer win) buf)
          (set-window-dedicated-p win nil)
          (set-window-buffer win buf)
          (set-window-dedicated-p win 'side))
      (setq win (display-buffer-in-side-window
                 buf `((side . ,(or side 'left)) (slot . ,(or slot 0))
                       (window-width . ,(xide-side-size width t))
                       (window-height . ,(xide-side-size (or height 0.3)))
                       (preserve-size . ,(if (memq side '(top bottom)) '(nil . t) '(t . nil)))
                       (window-parameters . ((xide-panel . ,name)
                                             ;; nothing to do for the keyboard there
                                             ,@(when (eq name 'hud) '((no-other-window . t)))
                                             (no-delete-other-windows . t))))))
      (when win
        (set-window-parameter win 'xide-panel name)
        (set-window-fringes win xide-ui-padding xide-ui-padding)
        (set-window-scroll-bars win 0 nil 0 nil)
        ;; a file tree that is there gets its width back when XIDE goes
        (dolist (w (window-list nil 'no-mini))
          (when (and (eq (window-parameter w 'window-side) side)
                     (not (seq-some (lambda (p) (window-parameter w p)) '(xide-panel xide-dock-of xide-was))))
            (set-window-parameter w 'xide-was (window-total-width w))))
        (unless xide--opening (xide--fit-columns (selected-frame)))))
    (when (and (eq buf (xide-panel-buffer name))
               (xide-panel-dirty (xide-panel name)))
      (xide-render-panel name))
    (when (and (eq name 'chat) (window-live-p win)) (xide--dock-input win))
    win))

(defvar xide--unpinned nil
  "Non-nil while XIDE rearranges its windows: pinned ones may go.")

(defun xide--hide-panel (name)
  "Delete the side window of panel NAME."
  (when-let* ((w (xide--panel-window name)))
    (when (and (window-live-p w) (window-parameter w 'window-side))
      (let ((xide--unpinned t))
        (when-let* ((d (xide-chat-dock-window w))) (xide-chat-undock d))
        (delete-window w)))))

;;;; Pinned panels: the cockpit's own windows stay

(defcustom xide-pinned-panels '(hud agents chat)
  "Panels whose windows stay open while XIDE is on.
\\[delete-window], \\[delete-other-windows], `q' (`quit-window'), \\[kill-buffer] and
\\[previous-buffer] leave them (and the chat's input box) alone; XIDE
itself still rearranges them, and \\[xide-quit] closes them as usual."
  :group 'xide
  :type '(repeat symbol))

(defun xide--pinned-window-p (window)
  "Non-nil when WINDOW is a pinned panel's (or its input box's).
Not to who ignores window parameters, like \\[tab-new], which has all
windows go and is left with a sliver of the last one else."
  (and xide--layout-active (not xide--unpinned) (not ignore-window-parameters) (window-live-p window)
       (let ((of (window-parameter window 'xide-dock-of)))
         (memq (window-parameter (if (window-live-p of) of window) 'xide-panel)
               xide-pinned-panels))))

(defun xide--pinned-refuse ()
  "Say that a pinned panel stays."
  (message "%s" (substitute-command-keys
                 "XIDE: this panel stays open (`xide-pinned-panels'); \\[xide-quit] leaves XIDE")))

(defun xide--pinned-delete-window (orig &optional window)
  "Around `delete-window' (ORIG WINDOW): a pinned panel stays.
A chat goes with its input box.  When a panel goes, a folded one beside
it takes its lines, and is folded again if there is a third to have them.
With only windows that keep their height beside it, Emacs fails to delete
one, or miscounts its lines, and a terminal may crash for that."
  (let* ((w (window-normalize-window window))
         (frame (window-frame w))
         (side (and (window-parameter w 'xide-panel) (window-parameter w 'window-side)))
         (box (xide-chat-dock-window w)))
    (if (xide--pinned-window-p w) (xide--pinned-refuse)
      (when side
        (dolist (x (window-list frame 'no-mini))
          (when (and (window-parameter x 'xide-panel) (eq (window-parameter x 'window-side) side))
            (window-preserve-size x nil nil))))
      (let* ((here (selected-window))
             (last (and (memq here (list w box))
                        (car (sort (delq w (delq box (window-list frame 'no-mini)))
                                   (lambda (a b) (> (window-use-time a) (window-use-time b))))))))
        (when box (xide-chat-undock box))
        (condition-case err (funcall orig w)
          (error (when-let* ((d (and box (xide-chat-dock w))))
                   (when (eq here box) (select-window d)))
                 (signal (car err) (cdr err))))
        ;; Emacs never goes back to an input box, as it shows nothing but
        ;; that, but to the chat above it
        (when (and last (eq (selected-window) (window-parameter last 'xide-dock-of)))
          (select-window last)))
      ;; XIDE's own rearranging ends with that
      (when (and side xide--layout-active (not xide--unpinned))
        (with-selected-frame frame (xide--balance-side side))))))

(defun xide--pinned-quit-window (orig &optional kill window)
  "Around `quit-window' (ORIG KILL WINDOW): a pinned panel stays."
  (if (xide--pinned-window-p (window-normalize-window window))
      (xide--pinned-refuse)
    (funcall orig kill window)))

(defun xide--pinned-switch (orig &rest args)
  "Around `switch-to-prev-buffer' and next (ORIG ARGS).
A pinned panel keeps its buffer: \\[previous-buffer] does not replace it.
A window made for a buffer, beside the console, goes with that, as the
floating viewer does, unless there is one to go back to."
  (let ((w (window-normalize-window (car args))))
    (cond ((xide--pinned-window-p w) (xide--pinned-refuse))
          ((not (and (cadr args) (window-parameter w 'xide-beside) (not (xide-float--back-p w))
                     (eq (window-deletable-p w) t)))
           (apply orig args))
          ;; (`bury-buffer' names no window; others that come here do this themselves)
          ((null (car args)) (delete-window w)))))

(defun xide--pinned-kill-query ()
  "`kill-buffer-query-functions': \\[kill-buffer] keeps a pinned panel's buffer."
  (not (and (memq this-command '(kill-buffer kill-current-buffer kill-this-buffer
                                             kill-buffer-and-window))
            (seq-some #'xide--pinned-window-p (get-buffer-window-list nil nil t))
            (progn (xide--pinned-refuse) t))))

(defun xide--unpinned-state-put (orig state &optional window &rest args)
  "Around `window-state-put' (ORIG STATE WINDOW ARGS): no panel is in its way.
\\[tab-next] in a copy of a frame (\\[clone-frame]) makes the other tab's
windows beside the selected one, and deletes that.  Kept, a pinned panel
was left there, two columns wide; beside a side window none can be made."
  (when (and (not window) (xide--own-buffer-p (window-buffer)))
    (set-window-parameter nil 'window-side nil))
  (let ((xide--unpinned t)) (apply orig state window args)))

(defun xide--split-with-box (orig &optional window &rest args)
  "Around `split-window' (ORIG WINDOW ARGS): a chat goes with its input box.
What is opened below a chat, or beside it, does not come between the two."
  (let* ((chat (window-normalize-window window))
         (pair (if (or xide--unpinned (window-parameter chat 'window-side)) chat
                 (xide-chat-dock-or-chat chat)))
         (new (apply orig pair args)))
    ;; (it has the buffer of the selected window)
    (unless (eq pair chat) (set-window-buffer new (window-buffer chat)))
    new))

(advice-add 'split-window :around #'xide--split-with-box)
(advice-add 'window-state-put :around #'xide--unpinned-state-put)
(advice-add 'delete-window :around #'xide--pinned-delete-window)
(advice-add 'quit-window :around #'xide--pinned-quit-window)
(advice-add 'switch-to-prev-buffer :around #'xide--pinned-switch)
(advice-add 'switch-to-next-buffer :around #'xide--pinned-switch)
(add-hook 'kill-buffer-query-functions #'xide--pinned-kill-query)

(defconst xide--folded-height 2
  "Total height of a folded panel: title bar + one summary line.")

(defun xide--balance-side (side)
  "Lay out the visible panels on SIDE.
Folded panels shrink to their title bar plus a one-line summary; the
others share the remaining height by their configured fractions."
  (let* ((wins (delq nil (mapcar (lambda (c)
                                   (when (eq (nth 1 c) side)
                                     (let ((w (xide--panel-window (car c))))
                                       (and (window-live-p w) (list w (nth 3 c) (car c))))))
                                 (sort (copy-sequence (xide--layout))
                                       (lambda (a b) (< (nth 2 a) (nth 2 b))))))))
    (dolist (x wins)
      (window-preserve-size (car x) nil nil))
    (when (cdr wins)
      (let* ((total (apply #'+ (mapcar (lambda (x) (window-total-height (car x))) wins)))
             (open (seq-remove (lambda (x) (xide-panel-folded-p (nth 2 x))) wins))
             (avail (- total (* xide--folded-height (- (length wins) (length open)))))
             (fsum (max 0.01 (apply #'+ (mapcar #'cadr open))))
             (targets (mapcar (lambda (x)
                                (if (xide-panel-folded-p (nth 2 x)) xide--folded-height
                                  (max 4 (round (* avail (/ (cadr x) fsum))))))
                              wins))
             (window-min-height 1))
        ;; Each resize trades lines with a neighbor, so walk every window
        ;; (folded ones first, so their lines are released early) until stable.
        (let ((order (append (cl-remove-if-not (lambda (p) (xide-panel-folded-p (nth 2 (car p))))
                                               (cl-mapcar #'cons wins targets))
                             (cl-remove-if (lambda (p) (xide-panel-folded-p (nth 2 (car p))))
                                           (cl-mapcar #'cons wins targets)))))
          (cl-loop repeat 4
                   for changed = nil
                   do (dolist (p order)
                        ;; Clamp to what Emacs allows: a window with a header
                        ;; line cannot go below its own minimum size.
                        (let* ((w (caar p))
                               (want (- (cdr p) (window-total-height w)))
                               (delta (if (= want 0) 0 (window-resizable w want nil t))))
                          (unless (= delta 0)
                            (setq changed t)
                            (ignore-errors (window-resize w delta nil t)))))
                   while changed))))
    (dolist (x wins)
      (when (xide-panel-folded-p (nth 2 x))
        (window-preserve-size (car x) nil t)))))

(defun xide-toggle-fold (name)
  "Fold panel NAME down to its title bar, or unfold it."
  (interactive
   (list (or (window-parameter (selected-window) 'xide-panel)
             (xide-read-choice "Fold panel" (mapcar (lambda (c) (list (symbol-name (car c)) (car c))) xide--panels) t))))
  (cond
   ((and (eq name 'chat) (not (assq 'chat (xide--layout))))
    ;; The cockpit console never folds: C-c C-z goes back to the fleet.
    (xide-focus-fleet))
   ((eq name 'hud) nil)
   (t (xide--toggle-fold-1 name))))

(defun xide--toggle-fold-1 (name)
  "Fold or unfold side panel NAME."
  (setq xide--folded (if (memq name xide--folded) (delq name xide--folded)
                       (cons name xide--folded)))
  (xide-invalidate name)
  (when-let* ((cell (assq name (xide--layout))))
    (xide--balance-side (nth 1 cell)))
  (let ((w (xide--panel-window name)))
    (when (window-live-p w)
      (if (eq name 'chat)
          (with-selected-window w
            (goto-char (point-max))
            (recenter -1))
        (xide-render-panel name)
        (set-window-start w 1))
      (xide-update-mode-lines))))

(defun xide-header-toggle (event)
  "Fold/unfold the panel whose title bar was clicked (EVENT)."
  (interactive "e")
  (let* ((win (posn-window (event-start event)))
         (name (and (windowp win) (window-parameter win 'xide-panel))))
    (when name (xide-toggle-fold name))))

(defun xide--balance ()
  "Balance both panel columns."
  (xide--balance-side 'left)
  (xide--balance-side 'right)
  (xide--fit-columns (xide--frame)))

;;;; The width of the columns

(defun xide--columns (frame)
  "The panels of FRAME's columns: an alist (SIDE WINDOW...)."
  (let ((columns nil))
    (dolist (w (window-list frame 'no-mini) columns)
      (let ((side (and (window-parameter w 'xide-panel) (window-parameter w 'window-side))))
        (when (memq side '(left right)) (push w (alist-get side columns)))))))

(defvar xide--fitted nil
  "The frames with XIDE's columns, as these stood when last seen to.
An alist FRAME -> (ROOT-WINDOW SIZE (WINDOW NOTE . PIXELS)...): a window
of each column, with its width.  SIZE is what the widths depend on, in
pixels: (WIDTH-OF-FRAME . WIDTH-OF-LETTER).  NOTE, `xide-fit' among the
parameters of all windows of a column, is (SIZE . YOURS): the size that
it was made for, and what you made of it if you dragged it (YOURS as for
`xide--side-width').  It comes back with the windows - from a tab, a
register, or when the minibuffer closes - and tells then whether they
are from a frame of another width.")

(defun xide--column (window)
  "All of the column at the side of the frame that WINDOW is in, as a window."
  (while (and (window-parent window) (not (window-combined-p window t)))
    (setq window (window-parent window)))
  window)

(defun xide--set-column-width (window width)
  "Give the column at the side that WINDOW is in WIDTH columns.
What is between the two sides shares the difference, in proportion."
  (let* ((column (xide--column window)) (window-resize-pixelwise t)
         (by (- (* width (frame-char-width (window-frame window))) (window-pixel-width column)))
         ;; (a file tree in it may say that it never changes its width, but
         ;; in a frame that gets too narrow for all Emacs has changed it)
         (ignore (if (window-size-fixed-p column t 'preserved) t 'preserved)))
    (unless (or (zerop by) (not (window-combined-p column t)))
      (ignore-errors
        (window-resize column (window-resizable column by t ignore t) t ignore t)))))

(defun xide--fit-columns (frame)
  "Give FRAME's columns the widths they would have if XIDE were opened there.
The fleet of a full screen left the chat 29 columns in half of one.  One
that you dragged has the width you gave it, where there is room for it.
Those that were made for a frame like this are left alone."
  ;; windows that a register brings back, or a copy of a frame, say: nothing
  ;; holds the HUD's height there, and it may come from a higher frame
  (when-let* ((hud (xide--panel-window 'hud frame)))
    (unless (window-preserved-size hud) (xide--fit-hud frame)))
  (let* ((root (frame-root-window frame))
         (size (cons (window-pixel-width root) (frame-char-width frame)))
         (columns (xide--columns frame))
         (between (lambda ()
                    (apply #'- (window-total-width root)
                           (mapcar (lambda (c) (window-total-width (cadr c))) columns))))
         (notes (mapcar
                 (lambda (c)
                   (or (seq-some (lambda (w) (window-parameter w 'xide-fit)) (cdr c))
                       ;; a file tree of a fixed width was there already
                       (and (window-size-fixed-p (xide--column (cadr c)) t 'preserved)
                            (cl-list* nil (window-total-width (cadr c)) (funcall between)))))
                 columns)))
    ;; twice: one may have to wait for what the other gives up
    (dotimes (_ 2)
      (cl-mapc (lambda (c note)
                 (unless (equal (car note) size)
                   (xide--set-column-width (cadr c) (xide--side-width (car c) frame (cdr note)))))
               columns notes))
    (setf (alist-get frame xide--fitted)
          (cl-list*
           root size
           (cl-mapcar
            (lambda (c note)
              (let* ((w (cadr c)) (width (window-pixel-width w))
                     (was (alist-get w (cddr (alist-get frame xide--fitted)))))
                (cond ((not (equal (car note) size)) (setq note (cons size (cdr note))))
                      ;; the same windows in the same frame, but not as wide
                      ((and was (eq (car was) note) (/= (cdr was) width))
                       (setq note (cl-list* size (window-total-width w) (funcall between)))))
                (dolist (w (cdr c))
                  (set-window-parameter w 'xide-fit note)
                  (window-preserve-size w t t))
                (cl-list* w note width)))
            columns notes)))))

(defun xide--watch-columns (&rest _)
  "`pre-redisplay-function': fit the columns of frames that need it.
Before anything is drawn: a chat that is a strip of 5 columns, if only for
a moment, keeps Emacs 29 busy for good."
  (pcase-dolist (`(,frame ,root ,size . ,columns) xide--fitted)
    (cond ((not (frame-live-p frame)) (setq xide--fitted (assq-delete-all frame xide--fitted)))
          ((and (eq root (frame-root-window frame))
                (= (car size) (window-pixel-width root)) (= (cdr size) (frame-char-width frame))
                (seq-every-p (lambda (c)
                               (and (window-live-p (car c))
                                    (eq (window-parameter (car c) 'xide-fit) (cadr c))
                                    (= (window-pixel-width (car c)) (cddr c))))
                             columns)))
          (t (xide--fit-columns frame)))))

(defun xide--notice-columns (frame)
  "`window-buffer-change-functions': from now on watch FRAME's columns too.
They came with \\[clone-frame], say."
  (when (and (not (assq frame xide--fitted)) (xide--columns frame))
    (xide--fit-columns frame)))

(defun xide-display-main (buffer)
  "Show BUFFER in the main (non-panel) area and select it.  Return the window.
In the cockpit the console keeps its window: BUFFER goes beside it."
  (let ((win (xide--beside-chat buffer)))
    (if win (progn (select-window win) win)
      (xide--display-main-1 buffer))))

(defun xide--split-below (chat)
  "Split the console CHAT and its input box; return the new window below them.
It gets half of their lines, or in a low frame what they can do without.
nil: there is no room at all."
  (let* ((pair (xide-chat-dock-or-chat chat)) (box (xide-chat-dock-window chat))
         (spare (- (window-total-height pair) (if box (window-total-height box) 0) 4)))
    (or (ignore-errors (split-window pair nil 'below))
        (let ((window-min-height 2))
          (ignore-errors (split-window pair (- (max 3 spare)) 'below))))))

(defun xide--beside-chat (buffer &optional alist)
  "Cockpit: show BUFFER next to the console.  Return its window, not selected.
That is another window of yours, or a new one: to the right, or below
where that would leave two narrow strips.  A new one goes away again with
`quit-window', or when BUFFER is killed.  nil: no console, or no room.
ALIST is what `display-buffer' was asked for, such as the height."
  (let ((chat (xide--panel-window 'chat)))
    (when (and (window-live-p chat) (not (assq 'chat (xide--layout)))
               (eq (window-frame chat) (selected-frame))
               (not (eq buffer (window-buffer chat))))
      (let* ((cols (window-total-width chat))
             (others (seq-remove (lambda (w) (or (eq w chat) (window-dedicated-p w)
                                                 (window-parameter w 'window-side)
                                                 (window-parameter w 'xide-dock-of)))
                                 (window-list nil 'no-mini)))
             (old (car (sort others (lambda (a b) (> (window-use-time a) (window-use-time b))))))
             ;; (the console and its input box are split together)
             (win (cond (old)
                        ((< cols 90) (xide--split-below chat))
                        (t (ignore-errors (split-window (xide-chat-dock-or-chat chat) (- (floor (* 0.45 cols))) 'right))))))
        (when win
          (window--display-buffer buffer win (if old 'reuse 'window) alist)
          (unless old (set-window-parameter win 'xide-beside t))
          win)))))

(defun xide--display-main-1 (buffer)
  "Show BUFFER in the most recently used ordinary window and select it."
  (let ((win (or (get-mru-window nil nil nil)
                 (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                           (window-list nil 'no-mini)))))
    (if (and win (not (window-parameter win 'window-side)))
        (progn (set-window-buffer win buffer) (select-window win) win)
      (let ((w (display-buffer buffer '(display-buffer-use-some-window))))
        (when w (select-window w))
        w))))

;;;; Project session
;;
;; One XIDE can work on several projects.  `xide' asks for the first one
;; (or reopens those that were open last time); `xide-open-project' adds
;; more.  Each project brings back its own agents, which carry their
;; project as their `home'.  The current project, `xide-project', is the
;; focused agent's: new agents go there unless you say otherwise.

(defvar xide--state nil "UI state of the session, saved across sessions (plist).")

(defvar xide--project-focus nil
  "Alist (ROOT . AGENT-ID): the agent last focused in each open project.")

(defcustom xide-spawn-arguments nil
  "Extra command-line arguments for an Emacs started by `xide-open-project'."
  :type '(repeat string) :group 'xide)

(defcustom xide-restore-projects t
  "Non-nil means `xide' reopens the projects that were open last time.
nil means it asks for one project, like the first time."
  :type 'boolean :group 'xide)

(defun xide--lock-file (root) (expand-file-name "lock.eld" (xide-project-dir root)))

(defun xide--lock-owner (root)
  "PID of another live Emacs that has project ROOT open, or nil."
  (let* ((pl (xide-read-sexp (xide--lock-file root)))
         (pid (plist-get pl :pid)) (name (plist-get pl :comm)))
    (and (integerp pid) (/= pid (emacs-pid))
         (equal (plist-get pl :host) (system-name))
         ;; after a crash the number may be another program's
         (when-let* ((is (process-attributes pid)))
           (or (null name) (equal name (alist-get 'comm is))))
         pid)))

(defun xide--release-lock (&optional root)
  "Drop this Emacs's lock on project ROOT (default: every open project)."
  (dolist (r (if root (list root) xide-projects))
    (let ((f (xide--lock-file r)))
      (when (equal (plist-get (xide-read-sexp f) :pid) (emacs-pid))
        (ignore-errors (delete-file f))))))

(defun xide--local-dir-p (dir)
  "Non-nil if DIR is a folder of this computer: agents run here.
Whether a remote one is there is not asked: that may take long, or fail."
  (and (not (file-remote-p dir)) (file-directory-p dir)))

(defun xide--read-project (&optional prompt)
  "Choose a project root: XIDE projects first, then other known projects."
  (let* ((here (when-let* ((pr (project-current))) (project-root pr)))
         (xide-ps (xide-known-projects))
         (norm (lambda (d) (file-name-as-directory (abbreviate-file-name (expand-file-name d)))))
         (open (mapcar norm xide-projects))
         (roots (delete-dups
                 (mapcar norm
                         (seq-filter #'xide--local-dir-p
                                     (append (and here (not (file-remote-p here))
                                                  (list (xide-project-of here)))
                                             (mapcar #'car xide-ps)
                                             (and (fboundp 'project-known-project-roots)
                                                  (project-known-project-roots)))))))
         (info (lambda (r)
                 (let ((p (seq-find (lambda (x) (equal (funcall norm (car x)) r)) xide-ps)))
                   (cond ((member r open) "open")
                         ((null p) "")
                         ((> (nth 2 p) 0) (format "%d agent%s" (nth 2 p) (if (= (nth 2 p) 1) "" "s")))
                         (t "no agents")))))
         (cands (append (mapcar (lambda (r)
                                  (list (file-name-nondirectory (directory-file-name r)) r
                                        (format "%-10s %s" (funcall info r) r)))
                                ;; most recently used XIDE project first, unless we are inside one;
                                ;; projects already open come last
                                (let* ((recent (and xide-ps (funcall norm (car (car xide-ps)))))
                                       (rs (if (and recent (not here) (member recent roots))
                                               (cons recent (remove recent roots))
                                             roots)))
                                  (append (seq-remove (lambda (r) (member r open)) rs)
                                          (seq-filter (lambda (r) (member r open)) rs))))
                        '(("+ other directory..." nil)))))
    (file-name-as-directory
     (expand-file-name (or (xide-read-choice (or prompt "XIDE project") cands)
                           (read-directory-name "Project root folder: " (or here "~/") nil t))))))

(defun xide--session-file ()
  "File of the session state: which projects are open, folded, focused."
  (expand-file-name "session.eld" xide-data-directory))

(defun xide--title ()
  "Frame title prefix: the current project, and how many more are open."
  (if xide-project
      (format "XIDE · %s%s — " (xide-project-name)
              (if (cdr xide-projects) (format " +%d" (1- (length xide-projects))) ""))
    "XIDE — "))

(defun xide--open-project (root &optional quiet)
  "Open project ROOT in this XIDE, load its agents and make it current.
A project that is already open just becomes current.  QUIET means skip
a project another XIDE has open instead of asking; return nil then."
  (when (file-remote-p root)
    (user-error "XIDE works on folders of this computer (start it over there for %s)" root))
  (unless (file-directory-p root) (user-error "No such directory: %s" root))
  (let ((root (xide-dir root)))
    (if (member root xide-projects)
        (setq xide-project root)
      (let ((pid (xide--lock-owner root)))
        (when (and pid quiet) (setq root nil))
        (when (and pid (not quiet)
                   (not (yes-or-no-p (format "%s is already open in another XIDE (pid %d).  Open it here too? "
                                             (xide-project-name root) pid))))
          (user-error "Cancelled")))
      (when root
        (xide-write-sexp (xide--lock-file root)
                         (list :pid (emacs-pid) :host (system-name)
                               :comm (alist-get 'comm (process-attributes (emacs-pid)))))
        (add-hook 'kill-emacs-hook #'xide--release-lock)
        (xide-project-put root :root (abbreviate-file-name root) :opened (float-time))
        (run-with-idle-timer 1 nil #'xide--remember-project root)
        (let ((before (length xide--agents)))
          (xide-agent-load-all root)
          (dolist (r (delete-dups (mapcar #'xide-agent-root xide--agents)))
            (xide-git--note-branch r))
          (setq xide--agent-counter (length xide--agents))
          (setq xide-projects (append xide-projects (list root))
                xide-project root)
          (let* ((st (ignore-errors (xide-read-sexp (xide--state-file root))))
                 (mine (seq-filter (lambda (a) (equal (xide-agent-home a) root)) xide--agents))
                 (focus (or (xide-agent-by-id (plist-get st :active)) (car mine))))
            (when (and focus (member focus mine)) (xide-select-agent focus)))
          (xide--save-state-later)
          (xide-invalidate)
          ;; one of them may have waited for you all the while
          (when (xide--busy-p) (xide-ui-start))
          (let ((n (- (length xide--agents) before)))
            (message "XIDE: %s - %d agent%s restored" (xide-project-name root)
                     n (if (= n 1) "" "s"))))))
    root))

(defun xide--remember-project (root)
  "Put ROOT on the list of projects that Emacs knows (`C-x p p')."
  (ignore-errors
    (when-let* ((pr (project-current nil root)))
      (xide--no-lock (project-remember-project pr)))))

(defun xide--restore-session ()
  "Reopen the projects that were open when XIDE last ran.
Returns non-nil if any came back."
  (when xide-restore-projects
    (let* ((st (ignore-errors (xide-read-sexp (xide--session-file))))
           (roots (seq-filter #'xide--local-dir-p (plist-get st :projects))))
      (dolist (r roots)
        (condition-case err
            (unless (xide--open-project r t)
              (message "XIDE: %s is open in another XIDE - not reopened here" r))
          ;; the others still come back
          (error (message "XIDE: %s did not open: %s" r (error-message-string err)))))
      (when xide-projects
        (setq xide--state st)
        (when (boundp 'xide-list-folded)
          (setq xide-list-folded (seq-filter (lambda (r) (member r xide-projects))
                                             (plist-get st :folded))))
        (when-let* ((a (xide-agent-by-id (plist-get st :active)))) (xide-select-agent a))
        t))))

(defun xide--ensure-project ()
  "Make sure this XIDE has a project, asking for it if needed."
  (unless xide-project
    (xide--setup)
    (xide--open-project
     (if (or noninteractive (not (called-interactively-p 'any)))
         ;; Programmatic use: take the project of the focused agent, if any.
         (if (xide-active-agent) (xide-agent-home (xide-active-agent))
           (or (seq-some #'xide-agent-home xide--agents) (xide--read-project)))
       (xide--read-project))))
  xide-project)

(defun xide--saved-projects ()
  "Projects of the last session that could be reopened."
  (and xide-restore-projects
       (seq-filter #'xide--local-dir-p
                   (plist-get (ignore-errors (xide-read-sexp (xide--session-file))) :projects))))

;;;###autoload
(defun xide (&optional root)
  "Open XIDE.  With ROOT, open that project in it too.
The first time, the projects that were open last time come back (see
`xide-restore-projects'), or you choose one.  All agents of a project
that were not destroyed come back, with their conversations.  Use
`xide-open-project' to add another project."
  (interactive (list (and (not xide-projects)
                          (progn (xide--setup)
                                 (unless (xide--saved-projects) (xide--read-project))))))
  (xide--setup)
  (when (eq (selected-frame) xide-float--frame) (xide-float-close))
  (xide--save-look)
  (xide--raise-gc-threshold)
  (xide-remote-maybe-start)
  (cond (root (xide--open-project root))
        ((null xide-projects)
         (or (xide--restore-session) (xide--ensure-project))))
  (xide--apply-frame-style)
  (setq frame-title-format '((:eval (xide--title)) "%b"))
  ;; A question after a mouse click is asked in the minibuffer too.  In a
  ;; dialog box it would hold up all of Emacs, the agents and the phones.
  (setq use-dialog-box nil)
  (setq xide--layout-active t)
  (xide-ui-start)
  (xide-float-other-start)
  (let ((xide--opening t))
    (dolist (cell (xide--layout))
      (let ((name (car cell)))
        (unless (and (memq name xide--hidden-panels) (xide-panel-hideable (xide-panel name)))
          (xide--show-panel name))))
    (unless (assq 'chat (xide--layout))
      (unless (memq 'chat xide--hidden-panels) (xide--show-chat-main))
      (xide-hud-start)))
  (xide--fit-hud)
  (xide--balance)
  (xide-invalidate)
  (unless (xide-active-agent)
    ;; a project just opened without agents stays current: `n' spawns there
    (let ((cur xide-project))
      (when xide--agents
        (xide-select-agent (or (seq-find (lambda (a) (equal (xide-agent-home a) cur)) xide--agents)
                               (car xide--agents))))
      (when cur (setq xide-project cur)))))

(defun xide-open-project (root &optional new-emacs)
  "Open project ROOT in this XIDE, next to the projects already open.
With a prefix argument (NEW-EMACS), open it in a new XIDE (a new Emacs)."
  (interactive (list (xide--read-project "Open project in XIDE") current-prefix-arg))
  (let ((root (xide-dir root)))
    (if (not new-emacs)
        (xide root)
      (xide--save-all)
      (let ((emacs (expand-file-name invocation-name invocation-directory))
            (lisp (file-name-directory (locate-library "xide"))))
        (apply #'call-process emacs nil 0 nil
               (append xide-spawn-arguments
                       (list "--eval"
                             (format "(progn (add-to-list 'load-path %S) (require 'xide) (setq xide-data-directory %S) (xide %S))"
                                     lisp xide-data-directory root)))))
      (message "Opening %s in a new XIDE..." (xide-project-name root)))))

(defun xide--read-open-project (prompt)
  "Choose one of the open projects with PROMPT; the current one first."
  (unless xide-projects (user-error "No project is open"))
  (xide-read-choice prompt
                    (mapcar (lambda (r) (list (xide-project-name r) r (abbreviate-file-name r)))
                            (cons xide-project (remove xide-project xide-projects)))))

(defun xide-close-project (root)
  "Close project ROOT: its agents are saved and leave the fleet.
They come back, with their conversations, when you open it again.
Agents still working are stopped (you are asked first)."
  (interactive (list (or (and (derived-mode-p 'xide-list-mode)
                              (xide-list-project-at-point))
                         (xide--read-open-project "Close project"))))
  (let* ((root (xide-dir root))
         (mine (seq-filter (lambda (a) (equal (xide-agent-home a) root)) xide--agents))
         (busy (seq-filter (lambda (a) (memq (xide-agent-status a) '(working waiting))) mine)))
    (unless (member root xide-projects) (user-error "%s is not open" (xide-project-name root)))
    (when (and (called-interactively-p 'any)
               (not (yes-or-no-p
                     (if busy
                         (format "%d agent%s still at work in %s - stop %s and close the project? "
                                 (length busy) (if (cdr busy) "s are" " is") (xide-project-name root)
                                 (if (cdr busy) "them" "it"))
                       (format "Close %s (%d agent%s)? " (xide-project-name root)
                               (length mine) (if (= (length mine) 1) "" "s"))))))
      (user-error "Cancelled"))
    (xide--save-state)
    (xide-agent--halt mine)
    (mapc #'xide-agent-unload mine)
    (xide--release-lock root)
    (setq xide-projects (delete root xide-projects)
          xide--project-focus (assoc-delete-all root xide--project-focus)
          xide-list-folded (delete root xide-list-folded))
    (when (equal xide-project root) (setq xide-project (car (last xide-projects))))
    (unless (xide-active-agent)
      (when-let* ((a (or (xide-agent-by-id (cdr (assoc xide-project xide--project-focus)))
                         (seq-find (lambda (a) (equal (xide-agent-home a) xide-project)) xide--agents)
                         (car xide--agents))))
        (xide-select-agent a)))
    (xide--save-state)
    (xide-invalidate)
    (xide-update-mode-lines)
    (message "XIDE: closed %s" (xide-project-name root))))

(defun xide-quit ()
  "Leave XIDE: hide every panel and give Emacs back its own look.
Your theme, window seams and frame title come back; agents keep running
in the background and `xide' brings everything back."
  (interactive)
  (when (xide-float-live-p) (xide-float-close))
  (setq xide--layout-active nil
        xide--fitted nil)
  (xide-hud-stop)
  (xide-float-other-stop)
  (xide-chat-undock-all)
  ;; the panels may be on another frame than the one you are in, or on two
  (dolist (f (cl-adjoin (selected-frame) (xide--frames)))
    (with-selected-frame f
      ;; (in a frame that became too small for its windows Emacs may refuse
      ;; to delete one: below it is tried again, without the others)
      (dolist (cell xide--panels) (ignore-errors (xide--hide-panel (car cell))))
      (dolist (w (window-list nil 'no-mini))
        (dolist (p '(xide-panel xide-beside no-delete-other-windows)) (set-window-parameter w p nil))
        (when (xide--own-buffer-p (window-buffer w))
          (set-window-dedicated-p w nil)
          (unless (and (window-parameter w 'window-side)
                       (ignore-errors (delete-window w) t))
            (set-window-buffer w (xide--user-buffer)))))
      (dolist (w (window-list nil 'no-mini))
        (when-let* ((was (window-parameter w 'xide-was)))
          (set-window-parameter w 'xide-was nil)
          (xide--set-column-width w was)))))
  (xide--lower-gc-threshold)
  (xide--restore-look))

(defun xide--own-buffer-p (buf)
  "Non-nil if BUF is one of XIDE's consoles or panels."
  (string-match-p "\\`\\*xide[-:]" (buffer-name buf)))

(defun xide--your-buffer-p (buffer)
  "`buffer-predicate' of XIDE's frames: may a window go to BUFFER by itself?
Not to one of XIDE's own, which has its place - a window of yours became
a second input box - unless this window had it before."
  (let ((yours (alist-get 'buffer-predicate (alist-get (selected-frame) (plist-get xide--saved-look :frames)))))
    (and (or (not (xide--own-buffer-p buffer)) (assq buffer (window-prev-buffers)))
         (or (memq yours '(nil xide--your-buffer-p)) (funcall yours buffer)))))

(defun xide--user-buffer ()
  "The most recent buffer of the user's own, for windows XIDE leaves."
  (or (seq-find (lambda (b) (not (or (xide--own-buffer-p b)
                                     (string-prefix-p " " (buffer-name b))
                                     (minibufferp b))))
                (buffer-list))
      (get-scratch-buffer-create)))

(defun xide--yours-in-client-frame (orig &rest args)
  "Around ORIG (ARGS), which makes a frame for emacsclient: none of XIDE's in it.
It shows the current buffer until what you asked for is there.  For an
input box its chat came along then, and took half of that frame."
  (with-current-buffer (if (xide--own-buffer-p (current-buffer)) (xide--user-buffer) (current-buffer))
    (apply orig args)))

(dolist (f '(server-create-tty-frame server-create-window-system-frame))
  (advice-add f :around #'xide--yours-in-client-frame))

(defun xide-toggle-panel (name)
  "Show or hide panel NAME (the agent list cannot be hidden)."
  (interactive
   (list (xide-read-choice "Panel" (mapcar (lambda (c) (list (symbol-name (car c)) (car c)))
                                           (seq-filter (lambda (c) (xide-panel-hideable (cdr c))) xide--panels))
                           t)))
  (unless (xide-panel-hideable (xide-panel name))
    (user-error "The agent roster is always on"))
  (when xide--layout-active (xide--to-frame))
  (when (and (memq name xide-pinned-panels) (xide--panel-window name)
             (not (eq name 'chat)))
    (user-error "XIDE: %s stays open (`xide-pinned-panels')" name))
  (if (and (eq name 'chat) (not (assq 'chat (xide--layout))))
      ;; The cockpit console is the main window: toggling just jumps to it.
      (xide-focus-chat)
    (xide--toggle-panel-1 name)))

(defun xide--toggle-panel-1 (name)
  "Show or hide side panel NAME."
  (if (xide--panel-window name)
      (progn (xide--hide-panel name) (cl-pushnew name xide--hidden-panels))
    (setq xide--hidden-panels (delq name xide--hidden-panels))
    (xide--ensure-layout)
    (xide--show-panel name))
  (xide--balance))

(defun xide-toggle-chat () "Toggle the chat panel." (interactive) (xide-toggle-panel 'chat))
(defun xide-toggle-git () "Toggle the git panel." (interactive) (xide-toggle-panel 'git))
(defun xide-toggle-map () "Toggle the project map." (interactive) (xide-toggle-panel 'map))
(defun xide-toggle-models () "Toggle the models/usage panel." (interactive) (xide-toggle-panel 'models))

;;;; Agents

(defun xide--state-file (&optional root)
  "UI state file of project ROOT (default: the current project)."
  (let ((r (or root xide-project)))
    (if r (expand-file-name "state.eld" (xide-project-dir r))
      (expand-file-name "state.eld" xide-data-directory))))

(defun xide--save-state ()
  "Remember the open projects and the focused agents, for the next session."
  (ignore-errors
    (dolist (r xide-projects)
      (when-let* ((id (cdr (assoc r xide--project-focus))))
        (xide-write-sexp (xide--state-file r) (list :active id))))
    (xide-write-sexp (xide--session-file)
                     (list :projects xide-projects
                           :folded (bound-and-true-p xide-list-folded)
                           :active (and (xide-active-agent) (xide-agent-id (xide-active-agent)))))))

(defvar xide--save-state-timer nil)

(defun xide--save-state-later ()
  "Save the state (see `xide--save-state') once Emacs has been idle a little."
  (unless (memq xide--save-state-timer timer-idle-list)
    (setq xide--save-state-timer (run-with-idle-timer 1 nil #'xide--save-state))))

(defun xide-select-agent (agent)
  "Make AGENT active: every panel follows it."
  (unless (eq agent xide--active-agent)
    (setq xide--active-agent agent)
    (xide--save-state-later))
  (setq xide--active-agent agent)
  ;; the focused agent's project is the current one
  (let ((home (xide-agent-home agent)))
    (when home
      (setq xide-project home)
      (setf (alist-get home xide--project-focus nil nil #'equal) (xide-agent-id agent))
      (when (member home xide-list-folded)
        (setq xide-list-folded (delete home xide-list-folded)))))
  (let ((root (xide-agent-root agent)))
    (let ((data (xide-git-data root)))
      (when (or (null data) (> (- (float-time) (plist-get data :time)) 3))
        (xide-git-refresh-soon root 0.05))))
  (when (and xide--layout-active (not (memq 'chat xide--hidden-panels)))
    (xide--show-panel 'chat))
  (xide-invalidate))

;;;; Projects and branches

(defcustom xide-worktree-directory nil
  "Where XIDE creates git worktrees for new branches.
nil means next to the repository: <repo>-xide-<branch>."
  :type '(choice (const :tag "Next to the repository" nil) directory) :group 'xide)

(defun xide--place (dir)
  "(PROJECT-NAME . BRANCH) for DIR; BRANCH is nil outside git."
  (let ((top (xide--repo-top dir)))
    (cons (file-name-nondirectory (directory-file-name (or top dir)))
          (and top (xide-git--branch dir)))))

(defun xide-agent-place (agent)
  "Fill in (once) and return AGENT's (PROJECT . BRANCH)."
  (unless (xide-agent-project agent)
    (let ((pl (if (file-directory-p (xide-agent-root agent))
                  (xide--place (xide-agent-root agent))
                (cons (file-name-nondirectory (directory-file-name (xide-agent-root agent))) nil))))
      (setf (xide-agent-project agent) (car pl)
            (xide-agent-branch agent) (or (cdr pl) ""))))
  (cons (xide-agent-project agent) (xide-agent-branch agent)))

(defun xide--new-agent-home ()
  "Project a new agent goes to, for `xide-new-agent'.
With a prefix argument you choose (and may open another project);
in the fleet, the project of the section at point; else the current one."
  (cond ((or current-prefix-arg (null xide-projects))
         (xide--open-project (xide--read-project "Project of the new agent")))
        ((and (derived-mode-p 'xide-list-mode) (xide-list-project-at-point)))
        (t xide-project)))

(defun xide--fresh-name (base)
  "BASE-N with the smallest N no live agent is called yet."
  (let ((n 1))
    (while (seq-find (lambda (a) (equal (xide-agent-name a) (format "%s-%d" base n))) xide--agents)
      (cl-incf n))
    (format "%s-%d" base n)))

(defun xide--default-root ()
  "Project root guess for new agents."
  (or (when-let* ((pr (project-current))) (project-root pr))
      (when buffer-file-name (vc-root-dir))
      default-directory))

(defun xide--worktrees (said)
  "Alist (BRANCH . DIR) of the worktrees that git worktree list --porcelain SAID."
  (let (out dir)
    (dolist (l (split-string (or said "") "\n"))
      (cond ((string-prefix-p "worktree " l)
             (setq dir (substring l 9))
             ;; of a submodule git names the folder .git/modules/NAME instead
             (unless (file-exists-p (expand-file-name ".git" dir))
               (setq dir (or (xide--git dir "rev-parse" "--show-toplevel") dir)))
             (setq dir (file-name-as-directory dir)))
            ((string-prefix-p "branch refs/heads/" l) (push (cons (substring l 18) dir) out))))
    (nreverse out)))

(defun xide--new-worktree-dir (top branch)
  "Fresh directory for a worktree of TOP on BRANCH."
  (let* (;; ASCII: not every build tool takes other letters in its path
         (slug (string-trim-right (replace-regexp-in-string "[^A-Za-z0-9._-]+" "-" branch) "-+"))
         (base (expand-file-name (format "%s-xide-%s" (file-name-nondirectory (directory-file-name top)) slug)
                                 (or xide-worktree-directory
                                     (file-name-directory (directory-file-name top)))))
         (dir base) (i 1))
    (while (file-exists-p dir) (setq dir (format "%s-%d" base (cl-incf i))))
    dir))

(defun xide--worktree-add (top dir &rest args)
  "git worktree add DIR ARGS in TOP; signal a user error on failure."
  (with-temp-buffer
    (let ((default-directory top))
      (unless (eql 0 (xide--call-git t (cl-list* "worktree" "add" dir args)))
        (user-error "git worktree failed: %s" (string-trim (buffer-string))))))
  (file-name-as-directory dir))

(defun xide--worktree-make (top dir branch &optional from &rest options)
  "Make a worktree of TOP on BRANCH in DIR, a new folder; return DIR.
FROM: BRANCH is a new one, which starts there.  OPTIONS are more options
of git worktree add.  Git writes the files in the background, and what
needs them waits (see `xide--when-made').  What it finds wrong before
that is a user error, and leaves nothing behind."
  (let* ((dir (file-name-as-directory dir)) (m (list dir nil branch)))
    ;; the name is taken from now on
    (make-directory dir t)
    (push m xide--making)
    (condition-case err
        (setf (nth 1 m) (xide--run `("git"
                                     ;; thousands of files are there in half the time when
                                     ;; each processor writes some (unless you set it)
                                     ,@(and (xide-git--many-files-p top) (not (xide--git top "config" "checkout.workers"))
                                            '("-c" "checkout.workers=0"))
                                     "worktree" "add" ,@options ,@(and from (list "-b" branch))
                                     ,(directory-file-name dir) ,(or from branch))
                                   top (lambda (out code) (xide--worktree-made m out code))))
      (error (xide--worktree-made m (error-message-string err) nil)))
    ;; git says at once what is wrong; else DIR soon is a worktree on BRANCH
    (xide--made-now dir (lambda () (equal (xide-git--head dir) branch)))
    (when (stringp (nth 1 m)) (user-error "git worktree failed: %s" (nth 1 m)))
    (xide--worktree-of dir top)
    dir))

(defun xide--worktree-remove (top dir)
  "Remove DIR, a worktree of TOP, with all that is in it.
Return nil, or what git said when it could not."
  (car (xide--worktrees-remove top (list dir))))

(declare-function xide-check-gone "xide-check")

(defun xide--worktrees-remove (top dirs)
  "Remove DIRS, worktrees of TOP, with all that is in them.
Return a list: for each nil, or what git said when it could not.  To
delete the files can take seconds (what npm installed, say): a folder is
moved out of the way, git forgets it, and its files go in the background."
  (xide-cc-gone dirs)
  (when (bound-and-true-p xide-checks) (xide-check-gone dirs))
  (let* ((inhibit-quit t)               ; no folder is left moved
         (dirs (mapcar (lambda (d) (directory-file-name (expand-file-name d))) dirs))
         (gone (mapcar (lambda (d)
                         (let ((to (make-temp-name (expand-file-name ".xide-gone-" (file-name-directory d)))))
                           (and (not (eq system-type 'windows-nt)) (file-directory-p d)
                                (ignore-errors (rename-file d to) t)
                                to)))
                       dirs))
         (forget (lambda (d) (list "worktree" "remove" "--force" d))))
    (cl-mapcar (lambda (d to said)
                 (cond (said (when to (xide--delete-folder to)) nil)
                       ;; a locked one, say: it stays, and git says why
                       (t (when to (rename-file to d))
                          (when (file-directory-p d)
                            (let ((again (xide--git-said top (funcall forget d))))
                              (unless (eql 0 (car again)) (cdr again)))))))
               dirs gone (xide--git-each (mapcar (lambda (d) (cons top (funcall forget d))) dirs)))))

(defun xide--delete-folder (dir)
  "Delete DIR and what is in it in the background, even if Emacs exits meanwhile."
  (let ((default-directory (file-name-directory dir)))
    (make-process :name "xide-delete" :buffer nil :noquery t :connection-type 'pipe
                  :command (list "/bin/sh" "-c" "trap '' HUP; exec rm -rf -- \"$0\"" dir)
                  :sentinel (lambda (p _e)
                              (unless (or (process-live-p p) (not (file-exists-p dir)))
                                (message "XIDE: could not delete all of %s" (abbreviate-file-name dir)))))))

(defun xide--worktree-again (agent)
  "Make AGENT's worktree, whose folder is gone, again from its branch."
  (let ((wt (directory-file-name (xide-agent-worktree agent)))
        (branch (or (xide-agent-branch agent) ""))
        (top (or (xide--repo-top (xide-agent-home agent)) (error "%s is gone" (xide-agent-worktree agent)))))
    (when (member branch '("" "HEAD")) (error "%s is gone, and no branch is known of it" wt))
    ;; git still counts it
    (xide--git top "worktree" "remove" "--force" wt)
    (xide--worktree-make top wt branch)
    (xide-agent--emit agent 'info (format "Its worktree was gone: git writes it again from branch %s" branch))))

(defun xide--worktree-made (m out code)
  "Git is done with the worktree M of `xide--making': it said OUT, exit code CODE."
  (when (memq m xide--making)
    (setq xide--making (delq m xide--making))
    (let* ((dir (car m))
           (out (string-trim (replace-regexp-in-string "^Preparing worktree .*\n?" "" out)))
           (out (if (string-empty-p out) (format "git exited with code %s" code) out))
           ;; git takes away what it could not finish; a hook of yours that
           ;; fails (post-checkout) comes after the files
           (err (unless (file-exists-p (expand-file-name ".git" dir)) out)))
      (setf (nth 1 m) err)
      (cond (err (ignore-errors (delete-directory dir)))
            ((not (eql code 0)) (message "XIDE: git made the worktree %s, but said: %s" (abbreviate-file-name dir) out)))
      (when (and (not err) (xide-git--many-files-p dir)) (xide--worktree-settle dir))
      (dolist (fn (nthcdr 3 m))
        (condition-case-unless-debug e (funcall fn err)
          (error (message "XIDE: %s" (error-message-string e)))))
      (when-let* ((a (xide-active-agent)) (root (xide-agent-root a)) ((string-prefix-p dir root)))
        (xide-git-refresh-soon root 0.05)
        (xide-invalidate 'map)))))

(defun xide--worktree-settle (dir)
  "Have git look once more at the files of DIR, which it has just written.
It noted them in the very second in which it wrote them, so it cannot
tell whether one was changed right after: each look at DIR, an agent's
too, would read them all again, until git notes them anew."
  (run-at-time 1.1 nil (lambda ()
                         ;; (not while git merges there: one at a time notes them)
                         (when (and (file-directory-p dir) (not (assoc dir xide-mission--jobs)))
                           (xide--run '("git" "status" "--porcelain" "--untracked-files=no") dir #'ignore)))))

(defun xide--branches (top)
  "What branches repository TOP has: (LOCALS REMOTES WORKTREES).
LOCALS and REMOTES are lists (NAME WHEN SUBJECT), the last changed first;
WORKTREES is as from `xide--worktrees'."
  (let ((git (xide--git-each
              `((,top "for-each-ref" "--sort=-committerdate"
                      "--format=%(refname)\t%(committerdate:relative)\t%(subject)" "refs/heads" "refs/remotes")
                (,top "worktree" "list" "--porcelain"))))
        locals remotes)
    (dolist (l (split-string (or (nth 0 git) "") "\n" t))
      (let* ((row (split-string l "\t")) (ref (car row)) (name (replace-regexp-in-string "\\`refs/[^/]+/" "" ref)))
        (cond ((string-prefix-p "refs/heads/" ref) (push (cons name (cdr row)) locals))
              ((and (string-search "/" name) (not (string-suffix-p "/HEAD" name)))
               (push (cons name (cdr row)) remotes)))))
    (setq locals (nreverse locals))
    (list locals
          ;; (one that is here already is not worth a line)
          (seq-remove (lambda (r) (assoc (replace-regexp-in-string "\\`[^/]+/" "" (car r)) locals))
                      (nreverse remotes))
          (xide--worktrees (nth 1 git)))))

(defun xide--read-branch (top &optional home)
  "Choose where to work in repository TOP, for the project in HOME.
Return (DIR BRANCH CREATED).  When CREATED is non-nil, XIDE is to make a
worktree for it: DIR is then a function that does and returns where it is.
Before the first commit there is nothing to branch off: it is TOP then."
  (let ((branches (xide--branches top)) (here (xide-git--branch top)))
    (if (or (equal here "HEAD") (assoc here (car branches)) (xide--git top "rev-parse" "--verify" "--quiet" "HEAD"))
        (apply #'xide--read-branch-of top home branches)
      (list top (or here (xide--git top "symbolic-ref" "--short" "HEAD")) nil))))

(defun xide--read-branch-of (top home locals remotes all)
  "As `xide--read-branch' with TOP and HOME.
TOP has the branches LOCALS and REMOTES and the worktrees ALL: see
`xide--branches'."
  (let* ((local-names (mapcar #'car locals))
         ;; git still knows those whose folder you deleted
         (wts (seq-filter (lambda (w) (file-directory-p (cdr w))) all))
         ;; HOME may be a worktree itself, on another branch than TOP
         (cur (xide-git--branch (or home top)))
         (new "+ new branch (own worktree)")
         (row (lambda (r remote)
                (pcase-let* ((`(,name ,when ,subject) r) (wt (cdr (assoc name wts))))
                  (list name (list name remote)
                        (format "%-14s %s"
                                (cond (remote "remote")
                                      ((and wt (equal (expand-file-name wt) (expand-file-name top))) "checked out")
                                      (wt "in worktree")
                                      (t when))
                                (xide-truncate (or subject "") 40))
                        (cond (remote "☁") (wt "●") (t "○"))))))
         (cands (append (list (list new 'new))
                        (mapcar (lambda (r) (funcall row r nil)) locals)
                        (mapcar (lambda (r) (funcall row r t)) remotes)))
         ;; BRANCH's worktree, made with ARGS of `xide--worktree-make' - later
         (make (lambda (branch &rest args)
                 (list (lambda ()
                         (apply #'xide--worktree-make top (xide--new-worktree-dir top branch) branch args))
                       branch t)))
         (pick (xide-read-choice "Branch" cands nil (if (member cur local-names) (list cur nil) 'new))))
    (pcase pick
      ('new
       (let* ((name (read-string "New branch name: "
                                 (format "xide/%s-%d" (file-name-nondirectory (directory-file-name top))
                                         (1+ xide--agent-counter))))
              (base (xide--read-row (format "Branch %s off from" name) (mapcar #'list local-names) t cur)))
         (when (member name local-names) (user-error "Branch %s already exists - pick it from the list" name))
         (funcall make name (xide--branch-ref base))))
      (`(,name nil)
       (cond ((cdr (assoc name wts))
              (list (cdr (assoc name wts)) name nil)) ; already checked out somewhere: work there
             ((assoc name all) (funcall make name nil "--force"))
             (t (funcall make name))))
      (`(,rname t)
       (let ((name (replace-regexp-in-string "\\`[^/]+/" "" rname)))
         (funcall make name (concat "refs/remotes/" rname) "--track"))))))

(defun xide--pick-provider ()
  "Default provider for a new agent, logging in when needed."
  (cond ((xide-provider-ready-p xide-default-provider) xide-default-provider)
        ((seq-find #'xide-provider-ready-p (mapcar #'car xide-providers)))
        (t (let ((p (xide-read-provider "No provider linked yet - link one")))
             (xide-login p) p))))

;;;###autoload
(defun xide-new-agent (&optional dir branch name)
  "Create a new agent in this XIDE's project; choose the branch it works on.
The branch can be a new one (XIDE creates a git worktree for it, so the
agent never disturbs your own checkout) or any existing local or remote
branch: one that is already checked out is worked on in place, others
get their own worktree.  Non-interactively, use DIR, BRANCH and NAME as is."
  (interactive)
  (xide--setup)
  (let* ((ask (called-interactively-p 'any))
         (home (if ask
                   (xide--new-agent-home)
                 (or (and dir (car (member (xide-project-of dir) xide-projects)))
                     xide-project (and dir (xide-project-of dir)))))
         (top (xide--repo-top home))
         (spot (cond (dir (list dir branch nil))
                     (top (xide--read-branch top home))
                     (t (list home nil nil))))
         (project (xide-project-name home))
         (br (nth 1 spot))
         (default-name (if (and br (not (member br '("main" "master" "trunk" "develop" "HEAD"))))
                           (replace-regexp-in-string "\\`xide/" "" br)
                         (xide--fresh-name project)))
         (name (cond (name)
                     (ask (xide--read-name "Agent name: " default-name))
                     (t default-name)))
         (provider (xide--pick-provider))
         (model (let ((m (if (eq provider xide-default-provider) xide-default-model
                           (car (xide-provider-models provider)))))
                  (if ask (xide--read-model provider m) m)))
         (effort (if ask (xide--read-effort xide-default-effort model) xide-default-effort))
         (mode (if ask (xide--read-mode xide-default-mode name) xide-default-mode))
         ;; its worktree last: `C-g' at a question leaves nothing behind
         (place (if (functionp (car spot)) (funcall (car spot)) (car spot)))
         ;; the project may be a folder inside a bigger repository
         (root (cond (dir) (top (xide--home-in place home)) (t place)))
         (agent (xide-agent-create :name name :root root :home home
                                   :provider provider :model model :mode mode
                                   :worktree (and (nth 2 spot) place)
                                   :project project :branch (or br ""))))
    (setf (xide-agent-effort agent) effort)
    (cl-incf xide--agent-counter)
    (unless xide--layout-active (xide))
    (xide-select-agent agent)
    (xide-focus-chat)
    (message "Agent %s on %s%s · %s · %s · ⚡%s - type the task, C-c C-c to send"
             name project (if br (format " ⎇ %s" br) "")
             model mode (xide--effort-name effort))
    agent))

(defun xide-focus-chat ()
  "Jump to the input area of the active agent's chat."
  (interactive)
  (unless (xide-active-agent) (user-error "No focused agent"))
  (setq xide--hidden-panels (delq 'chat xide--hidden-panels))
  (xide--ensure-layout)
  (let ((w (xide--show-panel 'chat)))
    (when w
      (select-window (or (xide-chat-dock-window w) w))
      (goto-char (point-max)))))

(defun xide-switch-agent ()
  "Choose the active agent with completion.
RET alone goes to the next one."
  (interactive)
  (unless xide--agents (user-error "No agents"))
  (let ((a (xide--read-agent "Agent" t)))
    (xide--to-frame)
    (xide-select-agent a)))

(defun xide-next-waiting ()
  "Select the next agent waiting for you."
  (interactive)
  (let* ((waiting (seq-filter (lambda (a) (eq (xide-agent-status a) 'waiting)) xide--agents))
         (cur (xide-active-agent))
         (next (or (cadr (memq cur waiting)) (car waiting))))
    (if next (progn (xide-select-agent next) (xide-focus-chat))
      (message "No agent is waiting for you"))))

(defun xide-kill-agent (agent)
  "Destroy AGENT (asks first); a mission's planner, the whole mission."
  (interactive (list (or (xide-active-agent) (user-error "No focused agent"))))
  (if (xide-agent-mission agent) (xide-mission-delete agent)
  (when (yes-or-no-p (format "%sDestroy agent %s? " (xide-agent-not-sent-note agent) (xide-agent-name agent)))
    (let ((wt (xide-agent-worktree agent))
          (kids (xide-agent-descendants agent)))
      (when wt (xide--made-now wt))
      (when (and kids (yes-or-no-p (format "%sAlso destroy its %d subagent%s? " (apply #'xide-agent-not-sent-note kids)
                                           (length kids) (if (cdr kids) "s" ""))))
        (xide-agent--halt (cons agent kids))
        (mapc #'xide-agent-destroy kids))
      (xide-agent-destroy agent)
      (when wt (xide-cc-gone (list wt)))
      (when (and wt (file-directory-p wt)
                 ;; a subagent may have stayed, or another agent moved in
                 (not (seq-some (lambda (a) (string-prefix-p (xide-dir wt) (xide-dir (xide-agent-root a))))
                                xide--agents))
                 (yes-or-no-p (format "Also remove worktree %s%s? " wt (xide--worktree-says wt))))
        (when-let* ((err (xide--worktree-remove (or (xide--repo-top wt) wt) wt)))
          (message "XIDE: %s stays: %s" (abbreviate-file-name wt) err))))
    (when (xide-active-agent) (xide-select-agent (xide-active-agent)))
    (xide-invalidate))))

(defun xide--worktree-says (wt)
  "What you are told of the worktree WT before it goes: what only it has."
  (let* ((git (xide--git-each (list (cons wt xide--git-loose) (cons wt xide--git-inner))))
         (n (length (split-string (or (car git) "") "\n" t)))
         (says (delq nil (list (when (> n 0) (format "%s with uncommitted changes" (xide-count n "file")))
                               (unless (equal (nth 1 git) "") (xide--git-inner-why (xide--git-said wt xide--git-inner)))))))
    (if says (format " (%s)" (string-join says "; ")) "")))

(defun xide--target-agent ()
  "Active agent, or the first one waiting for approval."
  (let ((a (xide-active-agent)))
    (if (and a (xide-agent-pending-call a)) a
      (or (seq-find #'xide-agent-pending-call xide--agents)
          a (user-error "No focused agent")))))

(defun xide-approve ()
  "Approve the pending action, or send what you chose of the options.
On a mission with nothing waiting for approval but a blocked or failed
item, mark that item OK."
  (interactive)
  (let* ((a (xide-active-agent)) (p (and a (xide-mission-planner-of a))))
    (if (and p (not (xide-agent-pending-call a)) (xide-mission--stuck-item p))
        (call-interactively #'xide-mission-item-ok)
      (let ((a (xide--target-agent)))
        (cond ((not (xide-agent-asking a)) (xide-agent-approve a))
              ((or (xide-agent-answered-p (xide-agent-asking a))
                   (eq a (bound-and-true-p xide-chat--agent)))
               (xide-chat-answer a))
              ;; nothing chosen yet: that is done in its chat
              (t (xide-select-agent a)
                 (xide-focus-chat)
                 (message "%s asks you: press C-c and a number, or type your answer"
                          (xide-agent-name a))))))))

(defun xide-stop (&optional agent)
  "Stop what AGENT (default: the focused one) is doing: its turn, or
else its checks (pipeline)."
  (interactive)
  (let ((a (or agent (xide-active-agent) (user-error "No focused agent"))))
    (cond ((memq (xide-agent-status a) '(working waiting)) (xide-agent-stop a))
          ((xide-pipeline-running-p a) (xide-pipeline-cancel a))
          ((and (xide-agent-parent-agent a) (xide-pipeline-running-p (xide-agent-parent-agent a)))
           (xide-pipeline-cancel (xide-agent-parent-agent a)))
          ;; a command that it left running
          ((xide-agent-left-p a) (xide-agent-stop a))
          (t (user-error "%s is not doing anything" (xide-agent-name a))))))

(defun xide-resume (&optional agent)
  "Let AGENT (default: the focused one) carry on after it was stopped or failed.
For an agent of a mission under way, the whole mission carries on: see
`xide-mission-resume'."
  (interactive)
  (let* ((a (or agent (xide-active-agent) (user-error "No focused agent")))
         (p (xide-mission-planner-of a)))
    (xide-chat-to-end a)
    (cond ((and p (or (memq (plist-get (xide-agent-mission p) :status)
                            '(planning review building verifying failed))
                      (not (xide-agent-resumable-p a))))
           (xide-mission-resume p))
          ((not (xide-agent-try-now a)) (xide-agent-resume a)))))

(defun xide--read-name (prompt name)
  "Read an agent's name with PROMPT, NAME to begin with; none is the same as NAME."
  (let ((new (string-trim (read-string prompt name))))
    (if (string-empty-p new) name new)))

(defun xide-rename-agent (&optional agent)
  "Rename AGENT (default: the focused one)."
  (interactive)
  (let ((a (or agent (xide-active-agent) (user-error "No focused agent"))))
    (setf (xide-agent-name a) (xide--read-name "New name: " (xide-agent-name a)))
    (xide-agent-save-later a)
    (xide-invalidate 'agents)))
(defun xide-approve-always ()
  "Approve and stop asking for this tool.
A plan: approve it, to be carried out in the other mode that its card names."
  (interactive)
  (xide-agent-approve (xide--target-agent) t))
(defun xide-deny (reason agent call)
  "Deny the pending action with REASON, or leave a question without an answer.
It is CALL, which AGENT asked about when you began to type the reason."
  (interactive (xide--read-refusal (xide--target-agent)))
  (xide-agent-deny agent reason call))

(defun xide--read-refusal (agent)
  "Ask why you deny what AGENT asks about; return (REASON AGENT CALL).
A question is just skipped."
  (let ((call (xide-agent--asked-call agent nil)))
    (list (cond ((xide-agent-asking agent) "")
                ((xide-agent-plan call) (read-string "What to change in the plan (optional): "))
                (t (read-string "Reason (optional): ")))
          agent call)))

(defun xide--pick (what choices current &optional others)
  "Pick a WHAT from CHOICES, an alist of (NAME . DESCRIPTION) in display order.
CURRENT, or else the first one, is what RET takes.  OTHERS: a name that
is not among them will do, once it is confirmed with another RET.
Returns the chosen NAME (a string)."
  (let* ((default (or current (caar choices)))
         (name (xide--read-row what (mapcar (lambda (c) (list (car c) (cdr c))) choices)
                               (if others 'confirm t) default)))
    (if (string-empty-p name) (user-error "Nothing chosen") name)))

(defun xide--efforts-note (model)
  "Short note on the effort levels MODEL accepts, or nil if it takes all."
  (let ((e (xide-model-efforts model)))
    (cond ((null e) "no effort setting")
          ((equal e xide-effort-levels) nil)
          (t (format "effort %s" (mapconcat #'symbol-name e "/"))))))

(defun xide--read-claude-model (what current)
  "Pick a Claude family, a WHAT, then one of its versions; CURRENT preselected.
Returns the family alias (always the newest version) or a model id."
  (let* ((fams xide-claude-model-families)
         (cur-fam (car (xide-model-family current)))
         (name (xide--pick what
                           (mapcar (lambda (f)
                                     (cons (car f)
                                           (concat (nth 1 f)
                                                   (when (cddr f)
                                                     (format "  [%s]"
                                                             (mapconcat (lambda (v) (string-trim-left (nth 1 v) "[A-Za-z]+ "))
                                                                        (cddr f) " · "))))))
                                   fams)
                           ;; (a model id that is not in the list stays, too)
                           (or cur-fam current (car (car fams))) t))
         (fam (assoc name fams))
         (versions (cddr fam)))
    ;; (one that is not in the list: a model id, say)
    (if (not versions) name
      (let* ((latest (format "latest %s" (car fam)))
             (pick (xide--pick (format "%s version" (capitalize (car fam)))
                               (cons (cons latest (format "always the newest - now %s" (nth 1 (car versions))))
                                     (mapcar (lambda (v)
                                               (cons (nth 1 v)
                                                     (concat (car v)
                                                             (when-let* ((n (xide--efforts-note (car v))))
                                                               (concat "  · " n)))))
                                             versions))
                               ;; (the version it has may be another family's)
                               (if (assoc current versions) (xide-model-label current) latest))))
        (if (equal pick latest) (car fam)
          (car (seq-find (lambda (v) (equal (nth 1 v) pick)) versions)))))))

(defun xide--read-model (provider &optional current)
  "Pick a model of PROVIDER, CURRENT preselected."
  (let ((what (format "%s model" (xide-provider-name provider))))
    (if (xide-provider-get provider :families)
        (xide--read-claude-model what current)
      (xide--pick what
                  (mapcar (lambda (m) (cons m (xide-model-description m)))
                          (xide-provider-models provider))
                  current t))))

(defun xide--effort-name (e) (if e (symbol-name e) "default"))

(defun xide--read-effort (&optional current model)
  "Pick an effort level (nil = model default), CURRENT preselected.
Only the levels MODEL accepts are offered."
  (let ((allowed (if model (xide-model-efforts model) xide-effort-levels)))
    (if (null allowed)
        (progn (message "%s has no effort setting" (xide-model-label model)) nil)
      (let ((name (xide--pick (format "Effort%s" (if model (format " for %s" (xide-model-label model)) ""))
                              (mapcar (lambda (e) (cons (xide--effort-name (car e)) (cdr e)))
                                      (seq-filter (lambda (e) (or (null (car e)) (memq (car e) allowed)))
                                                  xide-efforts))
                              (xide--effort-name (xide-effort-for-model current model)))))
        (unless (equal name "default") (intern name))))))

(defun xide--read-mode (&optional current name)
  "Pick a mode, CURRENT preselected; confirm `yolo' for agent NAME."
  (let ((mode (intern (xide--pick "Mode"
                                  (mapcar (lambda (m) (cons (symbol-name (car m)) (cdr m))) xide-modes)
                                  (symbol-name (or current xide-default-mode))))))
    (when (and (eq mode 'yolo)
               (not (yes-or-no-p (format "%s: run every edit and command without asking? "
                                         (or name "This agent")))))
      (user-error "Mode not changed"))
    mode))

(defun xide-switch-model ()
  "Change provider/model of the active agent."
  (interactive)
  (let* ((agent (or (xide-active-agent) (user-error "No focused agent")))
         (provider (xide-read-provider nil t (xide-agent-provider agent)))
         (model (xide--read-model provider (and (eq provider (xide-agent-provider agent))
                                                (xide-agent-model agent)))))
    (xide-agent-set-model agent provider model)
    (xide-invalidate 'agents 'models)))

(defun xide--set-mode (agent mode)
  "Switch AGENT to MODE, confirming the ones that skip approval."
  (when (and (eq mode 'yolo)
             (not (yes-or-no-p (format "%s: run every edit and command without asking? "
                                       (xide-agent-name agent)))))
    (user-error "Mode not changed"))
  (xide-agent-set-mode agent mode)
  (message "XIDE mode: %s - %s" mode (alist-get mode xide-modes))
  (xide-invalidate 'agents))

(defun xide-choose-mode ()
  "Pick the active agent's mode from a list."
  (interactive)
  (let ((agent (or (xide-active-agent) (user-error "No focused agent"))))
    ;; `xide--read-mode' already confirmed yolo
    (let ((mode (xide--read-mode (xide-agent-mode agent) (xide-agent-name agent))))
      (xide-agent-set-mode agent mode)
      (message "XIDE mode: %s - %s" mode (alist-get mode xide-modes))
      (xide-invalidate 'agents))))

(defun xide-cycle-mode (&optional choose)
  "Cycle the active agent's mode through `xide-safe-modes'.
With CHOOSE (prefix arg), pick any mode from a list."
  (interactive "P")
  (if choose (xide-choose-mode)
    (let* ((agent (or (xide-active-agent) (user-error "No focused agent")))
           (modes xide-safe-modes))
      (xide--set-mode agent (or (cadr (memq (xide-agent-mode agent) modes)) (car modes))))))

(defun xide-choose-effort ()
  "Pick the active agent's effort level from a list."
  (interactive)
  (let* ((agent (or (xide-active-agent) (user-error "No focused agent")))
         (effort (xide--read-effort (xide-agent-effort agent) (xide-agent-model agent))))
    (xide-agent-set-effort agent effort)
    (message "XIDE effort: %s - %s" (xide--effort-name effort) (alist-get effort xide-efforts))
    (xide-invalidate 'agents)))

(defun xide-cycle-effort (&optional choose)
  "Cycle the active agent's effort level.  With CHOOSE, pick from a list."
  (interactive "P")
  (if choose (xide-choose-effort)
    (let* ((agent (or (xide-active-agent) (user-error "No focused agent")))
           (levels (cons nil (xide-model-efforts (xide-agent-model agent))))
           (effort (car (cdr (memq (xide-agent-effort agent) levels)))))
      (xide-agent-set-effort agent effort)
      (message "XIDE effort: %s - %s" (xide--effort-name effort) (alist-get effort xide-efforts))
      (xide-invalidate 'agents))))

;;;; Mode line + notifications

(defvar xide--mode-line-map (make-mode-line-mouse-map 'mouse-1 #'xide-next-waiting)
  "Click on the mode line's AI[...]: jump to a waiting agent.")

(defun xide-mode-line ()
  "Compact global status of agents."
  (when xide--agents
    (let* ((looks (mapcar #'xide-agent-look xide--agents))
           (some (lambda (sign face &rest which)
                   (let ((n (seq-count (lambda (look) (memq look which)) looks)))
                     (and (> n 0) (propertize (format "%s%d" sign n) 'face face)))))
           (signs (delq nil (list (funcall some "⚙" 'xide-status-working 'working)
                                  (funcall some "◷" 'xide-status-waiting 'offline 'held)
                                  (funcall some "◉" 'xide-status-waiting 'waiting)))))
      (when signs
        (propertize (concat " AI[" (string-join signs " ") "]")
                    'help-echo "XIDE agents - click to jump to a waiting agent"
                    'mouse-face 'mode-line-highlight
                    'local-map xide--mode-line-map)))))

(defvar xide--mode-line-entry '(:eval (xide-mode-line)))

(defun xide-notify-message (agent text)
  "Default notifier: echo area message about AGENT with TEXT, on one line."
  (let ((start (format "XIDE ◉ %s needs you: " (xide-agent-name agent))) (end "  (C-c a w to jump)"))
    (message "%s%s%s" start
             (xide-truncate (string-remove-prefix "asks: " text)
                            (max 30 (- (frame-width) (string-width start) (string-width end) 1)))
             end)))

(defvar xide--console-timer nil "Runs `xide--fill-console' once all that go are gone.")

(defun xide--on-event (agent event &rest args)
  "Central event dispatcher for AGENT EVENT ARGS."
  (pcase event
    ('status
     (when (xide--busy-p) (xide-ui-start))
     ;; at work it says so with every step it takes; any other status is news
     (funcall (if (eq (car args) 'working) #'xide-invalidate-later #'xide-invalidate)
              'agents 'hud)
     (when (eq agent (xide-active-agent)) (xide-invalidate-later 'models))
     (xide-update-mode-lines-later)
     (when (and (eq (car args) 'waiting) xide-notify-function)
       (funcall xide-notify-function agent (or (nth 1 args) ""))))
    ('assistant-end (xide-invalidate-later 'agents 'models 'hud))
    ((or 'context 'tasks 'touched 'question 'background) (xide-invalidate-later 'agents))
    ('pipeline (when xide-checks (xide-ui-start))
               (xide-invalidate-later 'agents))
    ((or 'destroyed 'unloaded)
     (unless xide--console-timer
       (setq xide--console-timer (run-at-time 0 nil #'xide--fill-console)))
     (xide-invalidate) (xide-update-mode-lines))))

(add-hook 'xide-agent-event-functions #'xide--on-event)

(defun xide--fill-console ()
  "Show the focused agent in the console if the one there is gone.
When none is left, the input box's window goes."
  (setq xide--console-timer nil)
  (when-let* ((w (and xide--layout-active (xide--panel-window 'chat))))
    (when (eq (window-buffer w) (xide-panel-buffer 'chat))
      (if (xide-active-agent) (xide-select-agent (xide-active-agent))
        (xide--show-panel 'chat)))))

(defvar xide--setup-done nil)

(defun xide--setup ()
  "One-time initialization: load saved agents and usage, install hooks."
  (unless xide--setup-done
    (setq xide--setup-done t)
    (make-directory xide-data-directory t)
    (xide-usage-load)
    (xide-agent-migrate-legacy)
    (setq xide--hidden-panels (xide--default-hidden-panels))
    (unless (member xide--mode-line-entry global-mode-string)
      (setq global-mode-string (append (or global-mode-string '("")) (list xide--mode-line-entry))))
    ;; `winner-undo', a register or `tab-duplicate' bring windows back, or
    ;; copies of them: panels and input boxes are still known as such then,
    ;; and panels also in a frame that a register or a tab brings back (the
    ;; notes of an input box are windows, which cannot be written down)
    (dolist (p '((xide-panel . writable) (xide-fit . writable) (xide-dock . t) (xide-dock-of . t)))
      (add-to-list 'window-persistent-parameters p))
    ;; the frames of your last session, from `desktop-save-mode': there are
    ;; no panels yet, and what has the window of one now is yours
    (dolist (f (frame-list))
      (dolist (w (window-list f 'no-mini)) (set-window-parameter w 'xide-panel nil)))
    (add-hook 'after-save-hook #'xide-git--after-save)
    (add-hook 'after-save-hook #'xide-undo--saved)
    (add-hook 'text-scale-mode-hook #'xide-ui--on-text-scale)
    (add-hook 'xide-ui-zoom-hook #'xide--after-zoom)
    (add-hook 'window-selection-change-functions #'xide-ui-update-focus)
    (add-hook 'xide-ui-focus-change-hook #'xide-chat--composers-refocus)
    (add-hook 'window-buffer-change-functions #'xide-ui-update-focus)
    (add-hook 'window-size-change-functions #'xide-chat--on-resize)
    (add-hook 'window-size-change-functions #'xide--panels-on-resize)
    (add-hook 'window-size-change-functions #'xide-ui--wrap-frame)
    (add-hook 'window-buffer-change-functions #'xide-ui--wrap-frame)
    (add-hook 'after-make-frame-functions #'xide-ui--dress-frame)
    (mapc #'xide-ui--dress-frame (frame-list))
    (add-hook 'window-buffer-change-functions #'xide--notice-columns)
    (add-function :before pre-redisplay-function #'xide--watch-columns)
    (add-hook 'minibuffer-setup-hook #'xide-ui-update-focus)
    (add-hook 'minibuffer-exit-hook #'xide-ui-update-focus)
    (add-hook 'kill-emacs-hook #'xide--exit)
    (add-hook 'kill-emacs-query-functions #'xide--confirm-kill-emacs)
    (setq xide-ui-busy-function #'xide--busy-p)
    (add-hook 'xide-ui-animate-hook #'xide--animate)
    (xide-cc-refresh-account)))

(defun xide--default-hidden-panels ()
  "Panels hidden when XIDE opens.
That is `xide-initially-hidden-panels', or else the style's own default."
  (copy-sequence (or xide-initially-hidden-panels
                     (and (xide-cockpit-p) '(git models map)))))

(defun xide--fit-hud (&optional frame)
  "Give the HUD exactly the height of its lines (they grow when zoomed in).
That of FRAME, or else of XIDE's."
  (when-let* ((w (xide--panel-window 'hud frame)))
    (when (window-live-p w)
      (with-current-buffer (window-buffer w) (xide-render-panel 'hud))
      (let* ((need (cdr (window-text-pixel-size w nil nil nil nil nil)))
             (delta (- need (window-body-height w t))))
        (window-preserve-size w nil nil)
        (unless (zerop delta)
          (ignore-errors (window-resize w delta nil t t)))
        (window-preserve-size w nil t)))))

(declare-function xide-chat--composer-soon "xide-chat")
(declare-function xide-chat--composers-refocus "xide-chat")
(declare-function xide-chat--on-resize "xide-chat")

(defun xide--after-zoom ()
  "XIDE's text size changed: draw every panel again at the new size."
  (when xide--layout-active
    (xide--fit-hud)
    (xide--balance)
    (dolist (cell xide--panels)
      (when (xide-panel-visible-p (car cell)) (xide-render-panel (car cell)))))
  (dolist (b (buffer-list))
    (with-current-buffer b
      (cond ((derived-mode-p 'xide-chat-input-mode) (xide-chat--composer-soon))
            ((derived-mode-p 'xide-sbs-mode) (xide-sbs-render))))))

(defun xide-zoom-in (&optional n)
  "Make all of XIDE's text N steps larger."
  (interactive "p")
  (xide-ui-set-zoom (+ xide-ui-zoom (or n 1))))

(defun xide-zoom-out (&optional n)
  "Make all of XIDE's text N steps smaller."
  (interactive "p")
  (xide-ui-set-zoom (- xide-ui-zoom (or n 1))))

(defun xide-zoom-reset ()
  "Back to XIDE's normal text size."
  (interactive)
  (xide-ui-set-zoom 0))

(defun xide--busy-p ()
  "Non-nil while an agent works or asks you, or a check runs, and XIDE shows.
One that waits for the network or a usage limit does neither."
  (and xide--layout-active
       (or xide-checks (seq-some (lambda (a) (memq (xide-agent-look a) '(working waiting))) xide--agents))))

(defun xide--animate ()
  "Per-frame work: spinners turn and pulses move, in place.
Drawing a panel again is what animation would cost, so the fleet and
the map are not: only their moving characters and colors change.  The
classic fleet's waiting cards blink in their text: that one is drawn
again, every other frame.  The times on the cards tick each second."
  (when (xide-ui-panels-turn-p)
    (if (and (not (xide-cockpit-p))
             (seq-some (lambda (a) (eq (xide-agent-status a) 'waiting)) xide--agents))
        (xide-invalidate 'agents)
      (dolist (name '(agents map))
        (when-let* ((buf (xide-panel-buffer name)))
          (when (get-buffer-window buf t)
            (xide-ui-respin buf)
            (xide-reanimate buf)))))
    (when-let* ((buf (xide-panel-buffer 'agents)))
      (when (and (get-buffer-window buf t)
                 (> (- (float-time) (alist-get 'agents xide--rendered-at 0)) 1.0)
                 (or xide-checks (seq-some (lambda (a) (eq (xide-agent-look a) 'working)) xide--agents)))
        (xide-invalidate-later 'agents)))
    ;; what they write leaves some, also while you only read
    (xide--collect-garbage)))

(defcustom xide-confirm-kill-emacs t
  "Non-nil: ask before quitting Emacs while agents are busy.
Their Claude Code or HTTP processes end with Emacs, so a turn in
progress is interrupted (it can be resumed by asking again later).
Closing an emacsclient frame of a daemon does not ask: the agents
keep running there."
  :group 'xide
  :type 'boolean)

(defun xide--confirm-kill-emacs ()
  "Ask before Emacs exits while agents are working or waiting for you.
So it does while a command still runs that one of them started.
For `kill-emacs-query-functions'; non-nil means go ahead."
  (let* ((state (lambda (a) (or (car (memq (xide-agent-status a) '(working waiting)))
                                (and (xide-agent-left-p a) 'left))))
         (busy (seq-filter state xide--agents))
         (names (lambda (st)
                  (let ((ns (mapcar #'xide-agent-name (seq-filter (lambda (a) (eq (funcall state a) st)) busy))))
                    (and ns (concat (string-join (seq-take ns 3) ", ")
                                    (if (> (length ns) 3) (format " +%d" (- (length ns) 3)) "")))))))
    (or (not xide-confirm-kill-emacs) (null busy)
        (yes-or-no-p
         (format "XIDE: %d agent%s still busy (%s).  Quitting Emacs interrupts %s.  Quit anyway? "
                 (length busy) (if (= (length busy) 1) " is" "s are")
                 (string-join (delq nil (list (let ((w (funcall names 'working)))
                                                (and w (concat "working: " w)))
                                              (let ((w (funcall names 'waiting)))
                                                (and w (concat "waiting for you: " w)))
                                              (let ((w (funcall names 'left)))
                                                (and w (concat "a command still runs: " w)))))
                              "; ")
                 (if (= (length busy) 1) "it" "them"))))))

(defun xide--await-git (seconds)
  "Let git finish what it is doing in the background, for at most SECONDS.
A merge that ended with Emacs would leave files of both sides behind.
What was to come after it does not begin any more."
  (let* ((end (+ (float-time) seconds))
         (ps (delq nil (append (mapcar #'cadr xide--making) (mapcar #'cdr xide-mission--jobs))))
         (tell (mapcar (lambda (p) (cons p (process-sentinel p))) ps))
         said)
    ;; Emacs may stay after all: you type `C-g' here, or what else is to be
    ;; done before it exits fails.  Then git is heard again, and all goes on.
    (run-at-time 0 nil (lambda ()
                         (setq xide--exiting nil)
                         (pcase-dolist (`(,p . ,fn) tell)
                           (set-process-sentinel p fn)
                           (unless (process-live-p p) (funcall fn p "finished\n")))))
    (dolist (p ps) (set-process-sentinel p #'ignore))
    (dolist (p ps)
      (while (and (process-live-p p) (< (float-time) end))
        (unless (or (accept-process-output p 0.3 nil 1) said (not (process-live-p p)))
          (setq said (message "Git still finishes what it is doing for XIDE...")))))))

(defun xide--exit ()
  "Emacs exits: leave everything as it should be found."
  (setq xide--exiting t)
  (xide--await-git 5)
  (xide-mission--cut-short)
  (dolist (m (bound-and-true-p xide-lead--merging))
    (when (plist-get m :undo) (ignore-errors (funcall (plist-get m :undo)))))
  (xide--save-all)
  (xide-undo--clean)
  ;; What agents run ends with them.  Elsewhere a signal tells Claude Code
  ;; that Emacs is gone; on Windows its commands would go on for good.
  (dolist (a xide--agents)
    (let ((p (xide-agent-proc a)))
      (when (and (xide-agent-cc-p a) (process-live-p p)
                 (or (memq (xide-agent-status a) '(working waiting)) (xide-agent-left-p a)))
        (xide-cc--terminate p))))
  ;; The same signal for what has a process group of its own in a command.
  ;; (Not for git's hooks: should Emacs stay after all, git goes on.)
  (dolist (p (process-list))
    (when (and (process-live-p p) (string-match-p "\\`xide-\\(?:run\\|check\\)\\>" (process-name p))
               (not (equal (car (process-command p)) "git")))
      (dolist (its (xide--started p)) (ignore-errors (signal-process (car its) 'SIGHUP))))))

(defun xide--save-all ()
  "Persist agents and usage."
  (dolist (a xide--agents) (ignore-errors (xide-agent-save a)))
  (xide--save-state)
  (ignore-errors (xide--usage-save)))

;;;; Send code to an agent

(defcustom xide-send-max-lines 1500
  "Largest selection `xide-send-region' sends without asking."
  :type 'integer :group 'xide)

(defun xide--read-agent (prompt &optional next)
  "Choose an agent with PROMPT; the focused agent is the default.
With NEXT, the one after it in the list is."
  (let* ((active (xide-active-agent))
         (from (memq active xide--agents))
         (order (cond ((null from) xide--agents)
                      (next (append (cdr from) (butlast xide--agents (length from)) (list active)))
                      ;; focused agent first, so RET picks it
                      (t (cons active (remq active xide--agents))))))
    (unless order (user-error "No agents - create one with C-c a n"))
    (xide-read-choice prompt
                      (mapcar (lambda (a)
                                (let ((status (xide-agent-look a)))
                                  (list (xide-agent-name a) a
                                        (format "%-8s %s" (xide-status-label status)
                                                (abbreviate-file-name (xide-agent-root a)))
                                        (propertize (xide-status-icon status) 'face (xide-status-face status)))))
                              order))))

(defun xide--code-block (beg end agent)
  "Fenced block of BEG..END with its file and line range, paths relative to AGENT."
  (let* ((file buffer-file-name)
         (root (file-name-as-directory (expand-file-name (xide-agent-root agent))))
         (where (cond ((null file) (format "buffer %s" (buffer-name)))
                      ((string-prefix-p root (expand-file-name file)) (file-relative-name file root))
                      (t (abbreviate-file-name file))))
         (l1 (line-number-at-pos beg))
         (l2 (line-number-at-pos (if (and (> end beg) (eq (char-before end) ?\n)) (1- end) end)))
         (lang (string-remove-suffix "-ts" (string-remove-suffix "-mode" (symbol-name major-mode))))
         (code (buffer-substring-no-properties beg end)))
    (format "File: %s (lines %d-%d)\n```%s\n%s%s```"
            where l1 l2 lang code (if (string-suffix-p "\n" code) "" "\n"))))

(defun xide--send-region-restart ()
  "Replace a pending minibuffer prompt with a fresh `xide-send-region'.
Called when the command runs while a prompt (typically the previous
send's) is still open: closes that prompt, then restarts on the current
selection, instead of failing with \"minibuffer while in minibuffer\"."
  (let ((win (selected-window))
        (buf (current-buffer))
        (pt (copy-marker (point)))
        (mk (and (use-region-p) (copy-marker (mark))))
        (arg current-prefix-arg))
    (run-at-time 0 nil
                 (lambda ()
                   (when (and (window-live-p win) (buffer-live-p buf))
                     (select-window win)
                     (switch-to-buffer buf nil t)
                     (goto-char pt)
                     (when mk (push-mark mk t t))
                     (let ((current-prefix-arg arg))
                       (call-interactively #'xide-send-region)))))
    (abort-recursive-edit)))

(defun xide-send-region (beg end agent question &optional edit)
  "Send the code between BEG and END to AGENT with QUESTION.
Without an active region the function at point is sent.  With a prefix
argument (EDIT), put the message in the agent's chat input instead, so
you can edit it before transmitting with C-c C-c."
  (interactive
   (let* ((_ (when (active-minibuffer-window) (xide--send-region-restart)))
          (bounds (if (use-region-p) (cons (region-beginning) (region-end))
                    ;; a panel or the prompt is no function
                    (or (and (not (xide--own-buffer-p (current-buffer)))
                             (bounds-of-thing-at-point 'defun))
                        (user-error "Select some code first"))))
          (agent (xide--read-agent
                  (format "Send %s to agent"
                          (xide-count (count-lines (car bounds) (cdr bounds)) "line"))))
          (q (if current-prefix-arg ""
               (read-string "Ask (RET = analyze this code): " nil nil
                            "Analyze this code: explain what it does and point out bugs, risks and possible improvements."))))
     (list (car bounds) (cdr bounds) agent q current-prefix-arg)))
  (let ((n (count-lines beg end)))
    (when (and (> n xide-send-max-lines)
               (not (y-or-n-p (format "Selection has %d lines.  Send anyway? " n))))
      (user-error "Cancelled")))
  (let ((text (concat (if (string-empty-p question) "" (concat question "\n\n"))
                      (xide--code-block beg end agent))))
    (when (fboundp 'pulse-momentary-highlight-region)
      (pulse-momentary-highlight-region beg end))
    (deactivate-mark)
    (unless xide--layout-active (save-selected-window (xide)))
    (unless (eq agent (xide-active-agent)) (xide-select-agent agent))
    (setq xide--hidden-panels (delq 'chat xide--hidden-panels))
    (when (xide-panel-folded-p 'chat) (xide-toggle-fold 'chat))
    (cond
     (edit
      (let ((w (xide--show-panel 'chat)))
        (with-current-buffer (xide-chat-input-buffer agent)
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert "\n\n" text)
            (goto-char (marker-position xide-chat--input))
            (dolist (win (get-buffer-window-list nil nil t)) (set-window-point win (point)))))
        (when w (select-window (or (xide-chat-dock-window w) w))))
      (message "Edit your question above the code, then C-c C-c"))
     (t
      (xide--sure-to-send agent)
      (save-selected-window (xide--show-panel 'chat))
      (let ((busy (eq (xide-agent-status agent) 'working)))
        (xide-chat-to-end agent)
        (xide-agent-reply agent text)
        (message "Sent %s to %s%s" (xide-count (count-lines beg end) "line") (xide-agent-name agent)
                 (if busy " (queued after the current turn)" "")))))))

(defun xide--sure-to-send (agent)
  "Ask before something is sent to AGENT, if that waits for you.
An error when you say no."
  (when (and (xide-agent-pending-call agent)
             (not (y-or-n-p (format (cond ((xide-agent-asking agent)
                                           "%s asks you a question; this is taken as your answer.  Send? ")
                                          ((xide-agent-plan (xide-agent-pending-call agent))
                                           "The plan of %s waits; this is taken as what to change in it.  Send? ")
                                          (t "%s is waiting for approval; sending rejects that action.  Send? "))
                                    (xide-agent-name agent)))))
    (user-error "Cancelled")))

(defun xide--context-menu (menu _click)
  "Add \"Send to XIDE agent\" to the right-click MENU when code is selected."
  (when (and (use-region-p) (not (derived-mode-p 'xide-chat-mode)) xide--agents)
    (define-key-after menu [xide-send-region]
      '(menu-item "Send selection to XIDE agent..." xide-send-region))
    (define-key-after menu [xide-send-region-edit]
      '(menu-item "Send selection to XIDE chat input..."
                  (lambda () (interactive)
                    (let ((current-prefix-arg '(4))) (call-interactively #'xide-send-region))))))
  menu)
(add-hook 'context-menu-functions #'xide--context-menu)

;;;; Keymap

;; (loaded when you look at an agent's changes for the first time)
(autoload 'xide-review "xide-review" nil t)
(autoload 'xide-merge "xide-review" nil t)
;; (when a project's check runs for the first time)
(autoload 'xide-check "xide-check" nil t)
(dolist (f '(xide-check-ask xide-check-start xide-check-stop xide-check-line xide-check-report))
  (autoload f "xide-check"))

(defvar xide-command-map (make-sparse-keymap)
  "Prefix keymap for XIDE commands.")
;; Outside the `defvar', so that loading a newer XIDE into a running
;; Emacs brings its new keys too.
;; A letter here means the same in every panel that binds it alone (the
;; fleet: on the agent at point), so a panel's own keys use other letters.
;; Panels show and hide each other with C G P U, which leaves c g p u to
;; each panel.  Free here, for panels: B D E H K L Q V W f j + .
(let ((m xide-command-map))
    (define-key m (kbd "a") #'xide)
    (define-key m (kbd "q") #'xide-quit)
    (define-key m (kbd "n") #'xide-new-agent)
    (define-key m (kbd "s") #'xide-switch-agent)
    (define-key m (kbd "w") #'xide-next-waiting)
    (define-key m (kbd "i") #'xide-focus-chat)
    (define-key m (kbd "k") #'xide-kill-agent)
    (define-key m (kbd "l") #'xide-login)
    (define-key m (kbd "m") #'xide-switch-model)
    ;; C-u t / C-u e choose from a list
    (define-key m (kbd "t") #'xide-cycle-mode)
    (define-key m (kbd "e") #'xide-cycle-effort)
    (define-key m (kbd "y") #'xide-approve)
    (define-key m (kbd "Y") #'xide-approve-always)
    (define-key m (kbd "N") #'xide-deny)
    (define-key m (kbd "c") #'xide-toggle-chat)
    (define-key m (kbd "g") #'xide-toggle-git)
    (define-key m (kbd "p") #'xide-toggle-map)
    (define-key m (kbd "u") #'xide-toggle-models)
    (define-key m (kbd "x") #'xide-map-export-mermaid)
    (define-key m (kbd "z") #'xide-toggle-fold)
    (define-key m (kbd "r") #'xide-send-region)
    (define-key m (kbd "o") #'xide-open-project)
    (define-key m (kbd "X") #'xide-close-project)
    (define-key m (kbd "M") #'xide-mission-new)
    (define-key m (kbd "I") #'xide-mission-import-plan)
    (define-key m (kbd "R") #'xide-remote)
    (define-key m (kbd "A") #'xide-spawn-subagent)
    (define-key m (kbd "b") #'xide-btw)
    ;; the project's lead: one agent that keeps track of the others
    (define-key m (kbd "h") #'xide-lead)
    ;; not P or C: in every panel those show the map and the chat
    (define-key m (kbd "v") #'xide-run-pipeline)
    (define-key m (kbd "S") #'xide-stop)
    (define-key m (kbd "T") #'xide-resume)
    (define-key m (kbd "Z") #'xide-undo)
    (define-key m (kbd "d") #'xide-review)
    (define-key m (kbd "J") #'xide-merge)
    (define-key m (kbd "F") #'xide-forward-report)
    (define-key m (kbd "O") #'xide-set-auto-pipeline)
    (define-key m (kbd "!") #'xide-check)
    (define-key m (kbd "`") #'xide-terminal)
    (define-key m (kbd "$") #'xide-terminal)
    (define-key m (kbd "=") #'xide-zoom-in)
    (define-key m (kbd "-") #'xide-zoom-out)
    (define-key m (kbd "0") #'xide-zoom-reset))
(fset 'xide-command-map xide-command-map)

;; Panels share the panel toggles.
(dolist (map (list xide-list-mode-map xide-models-mode-map xide-git-mode-map xide-map-mode-map
                   xide--placeholder-mode-map))
  (define-key map (kbd "C") #'xide-toggle-chat)
  (define-key map (kbd "G") #'xide-toggle-git)
  (define-key map (kbd "P") #'xide-toggle-map)
  (define-key map (kbd "U") #'xide-toggle-models)
  (define-key map (kbd "i") #'xide-focus-chat)
  (define-key map (kbd "w") #'xide-next-waiting)
  (define-key map (kbd "q") #'xide-quit)
  (define-key map (kbd "z") #'xide-toggle-fold)
  (define-key map (kbd "`") #'xide-terminal))

;; The console without an agent, which has the keyboard when you open a
;; new project: all that needs none.
(let ((map xide--placeholder-mode-map))
  (dolist (key '("n" "o" "X" "h" "M" "I" "R" "l"))
    (define-key map (kbd key) (lookup-key xide-command-map (kbd key))))
  (define-key map (kbd "g") #'xide-list-refresh)
  (define-key map (kbd "RET") #'xide-focus-fleet))

(provide 'xide)
;;; xide.el ends here
