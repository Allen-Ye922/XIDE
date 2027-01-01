;;; xide-float.el --- Floating viewer and side-by-side diffs  -*- lexical-binding: t; -*-

;;; Commentary:
;; Files and diffs opened from XIDE's panels show up in a floating
;; window centered over the frame (an Emacs child frame; in a terminal a
;; second frame, which covers all of the screen), so the cockpit stays in
;; place underneath.  Diffs are drawn side by side: old version on the
;; left, new on the right, with line numbers, changed lines tinted and
;; the changed part of each line emphasized.
;;
;; With `xide-float-viewer' nil the same buffers go beside the console.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'text-property-search)

(declare-function xide-display-main "xide")
(declare-function xide--beside-chat "xide")
(declare-function xide-agent-remarks "xide-agent")
(defvar diff-mode-map)

(defcustom xide-float-viewer t
  "Non-nil: show files and diffs in a floating window centered over the frame.
In a terminal it covers all of it.  nil: beside the console."
  :group 'xide
  :type 'boolean)

(defcustom xide-float-size '(0.84 . 0.84)
  "Size of the floating viewer as (WIDTH-FRACTION . HEIGHT-FRACTION) of the frame."
  :group 'xide
  :type '(cons number number))

(defcustom xide-sbs-tint 1.0
  "Strength of the colors marking removed and added lines in side-by-side diffs.
1.0 is the default; lower is softer, higher is stronger."
  :group 'xide
  :type 'number)

(defcustom xide-float-close-on-leave t
  "Non-nil: the floating viewer closes when you go back to the frame below."
  :group 'xide
  :type 'boolean)

;;;; The floating frame

(defvar xide-float--frame nil
  "The viewer's frame: a child frame, or in a terminal one that covers all.")
(defvar xide-float--return nil "Window that was selected before the viewer opened.")
(defvar xide-float--below nil
  "Window of the frame below that kept the keyboard as the viewer was shown.
Nil once the viewer has had it, and while you choose in the minibuffer.")
(defvar xide-float--shown 0 "When something was last shown in the viewer (`float-time').")

(defun xide-float-available-p ()
  "Non-nil when the viewer has a frame of its own."
  (and xide-float-viewer (not noninteractive)))

(defun xide-float-live-p ()
  "Non-nil when the floating viewer is open."
  (and (frame-live-p xide-float--frame)
       (if (display-graphic-p xide-float--frame) (frame-visible-p xide-float--frame)
         ;; a terminal shows one of its frames
         (eq (tty-top-frame xide-float--frame) xide-float--frame))))

(defun xide-float--parent (&optional frame)
  "The frame that FRAME (default: the selected one) floats over, or FRAME."
  (let ((f (or frame (selected-frame))))
    (or (frame-parent f) (frame-parameter f 'delete-before) f)))

(defun xide-float--make (parent)
  "Create the viewer's frame over PARENT: a child frame that floats.
In a terminal it is an ordinary one, all that you see, which goes with
PARENT as a child frame does."
  (if (display-graphic-p parent) (xide-float--make-child parent)
    (with-current-buffer (get-buffer-create " *xide-nothing*")
      (make-frame `((delete-before . ,parent) (minibuffer . t) (name . "xide-float")
                    (menu-bar-lines . 0) (tab-bar-lines . 0) (tab-bar-lines-keep-state . t)
                    (desktop-dont-save . t) (buffer-predicate . xide-float--other-p))))))

(defun xide-float--make-child (parent)
  "Create the viewer's child frame over PARENT."
  (let ((f (make-frame
            `((parent-frame . ,parent)
              (minibuffer . ,(minibuffer-window parent))
              (name . "xide-float") (title . "xide-float")
              (undecorated . t) (no-other-frame . t) (skip-taskbar . t)
              (visibility . nil) (desktop-dont-save . t) (unsplittable . t)
              (child-frame-border-width . 2) (internal-border-width . 0)
              (left-fringe . 10) (right-fringe . 10)
              (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
              (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
              (tab-bar-lines-keep-state . t)
              (no-special-glyphs . t)
              (buffer-predicate . xide-float--other-p)
              (background-color . ,(xide-c 'bg)) (foreground-color . ,(xide-c 'fg))
              (font . ,(frame-parameter parent 'font))))))
    (set-face-background 'child-frame-border (xide-mix 'bg 'blue 0.35) f)
    (set-face-background 'fringe (xide-c 'bg) f)
    f))

(defun xide-float--place (f parent)
  "Size F after `xide-float-size' and center it over PARENT.
Over its windows, that is: the minibuffer under them stays in view, even
grown to a list of candidates (vertico, ivy...)."
  (when (display-graphic-p f)
    (let* ((pw (frame-pixel-width parent))
           (edges (window-pixel-edges (frame-root-window parent)))
           (top (nth 1 edges))
           (ph (- (nth 3 edges) top))
           (w (round (* (car xide-float-size) pw)))
           (h (round (* (cdr xide-float-size) ph))))
      (set-frame-size f w h t)
      (set-frame-position f (max 0 (/ (- pw w) 2)) (max 0 (+ top (/ (- ph h) 2)))))))

(defvar-local xide-float--title nil "Title of the buffer in the viewer.")
(defvar-local xide-float--size nil "`xide-float-size' that the buffer was shown with.")

(defun xide-float--back-p (window)
  "Non-nil when WINDOW, the viewer's, can go back to a buffer shown before.
Not to those that you came back from."
  (seq-some (lambda (e) (and (buffer-live-p (car e)) (not (eq (car e) (window-buffer window)))
                             (not (memq (car e) (window-next-buffers window)))))
            (window-prev-buffers window)))

(defun xide-float--window ()
  "The window of the floating viewer, which has to be open."
  (if (xide-float-live-p) (frame-first-window xide-float--frame)
    (user-error "The floating viewer is not open")))

(defun xide-float-back ()
  "Go back to what the floating viewer showed before."
  (interactive)
  (with-selected-window (xide-float--window) (previous-buffer)))

(defun xide-float--title-for (room)
  "Title of the current buffer, in ROOM columns.
What it says behind a file's name goes first, then that file's first
directories (the name has the property `xide-path')."
  (let* ((title (or xide-float--title (xide-p (buffer-name) 'fg :weight 'bold)))
         (at (and (> (string-width title) room) (text-property-any 0 (length title) 'xide-path t title))))
    (if (null at) (xide-truncate title room)
      (concat (substring title 0 at)
              (propertize (xide-truncate-path
                           (substring title at (next-single-property-change at 'xide-path title (length title)))
                           (- room (string-width title 0 at)))
                          'face (get-text-property at 'face title))))))

(defun xide-float--header ()
  "Header line of the floating viewer."
  (let* ((back (and (xide-float--back-p (selected-window))
                    (propertize (xide-p " ◂ back " 'violet :weight 'bold)
                                'mouse-face 'mode-line-highlight
                                'help-echo "Back to what was shown before (C-x <left>)"
                                'local-map (xide-ui-button-map #'xide-float-back))))
         (close (propertize (xide-p " ✕ close " 'red :weight 'bold)
                            'mouse-face 'mode-line-highlight 'help-echo "Close (q / C-c q)"
                            'local-map (xide-ui-button-map #'xide-float-close)))
         (main (propertize (xide-p " ⤢ main " 'cyan :weight 'bold)
                           'mouse-face 'mode-line-highlight
                           'help-echo "Move to the main window (C-c o)"
                           'local-map (xide-ui-button-map #'xide-float-to-main)))
         (changed (if (and buffer-file-name (buffer-modified-p)) (xide-p "  ● modified" 'amber) ""))
         (right (if back 29 20)))
    (concat " " (xide-float--title-for (- (or (xide-ui-cols (selected-window)) 80) right 2 (string-width changed)))
            changed (xide-align right t) back (and back " ") main " " close)))

(defvar xide-float-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c q") #'xide-float-close)
    (define-key m (kbd "C-c o") #'xide-float-to-main)
    m)
  "Keys of buffers shown in the floating viewer.")

(define-minor-mode xide-float-mode
  "Buffer shown in XIDE's floating viewer.
\\{xide-float-mode-map}"
  :lighter " ⧉")

(defun xide-float-show (buffer &optional title line noselect)
  "Show BUFFER in the floating viewer with TITLE, at LINE.  Return its window.
NOSELECT: show it without moving the keyboard there (`display-buffer'
semantics; the caller selects it when it wants to), except in a terminal,
where nothing else is in sight.  With no viewer it goes beside the console."
  (with-current-buffer buffer
    (setq xide-float--title title
          xide-float--size xide-float-size)
    (xide-float-mode 1))
  ;; (in a terminal it covers the frame that would keep the keyboard)
  (unless (or (display-graphic-p) (xide-float-live-p)) (setq noselect nil))
  (if (not (xide-float-available-p))
      (let ((w (xide-display-main buffer)))
        (when (and w line) (xide-float--goto w line))
        w)
    (let* ((parent (xide-float--parent))
           (f (if (and (frame-live-p xide-float--frame)
                       (eq (xide-float--parent xide-float--frame) parent))
                  xide-float--frame
                (when (frame-live-p xide-float--frame)
                  (if (display-graphic-p xide-float--frame) (delete-frame xide-float--frame)
                    (xide-float--hide)))
                (setq xide-float--frame (xide-float--make parent))))
           ;; a chat shown here before has its input box docked under it
           (win (let ((w (frame-first-window f)))
                  (delete-other-windows w)
                  w))
           (open (xide-float-live-p)) (prev (window-prev-buffers win)))
      (unless open
        (setq xide-float--return (selected-window)))
      (setq xide-float--below (and noselect (not (eq (selected-frame) f)) (not (active-minibuffer-window))
                                   (selected-window)))
      (xide-float--place f parent)
      (set-window-dedicated-p win nil)
      (set-window-buffer win buffer)
      ;; what you open from within the viewer can go back to what it was
      ;; opened from; from the panels it begins anew, and a preview while
      ;; you choose in the minibuffer leaves no trace
      (unless (and open (eq (selected-frame) f))
        (set-window-prev-buffers win (and open (active-minibuffer-window) prev)))
      (set-window-parameter win 'header-line-format '(:eval (xide-float--header)))
      ;; in place of the title bar that a buffer of XIDE's has
      (set-window-parameter win 'tab-line-format 'none)
      (set-window-parameter win 'mode-line-format 'none)
      (when (display-graphic-p f)
        ;; shown, not selected: showing the frame must not take the keyboard
        ;; (from a prompt you are typing in, say) - nor may the pointer, which
        ;; an X display without a window manager has the keyboard follow
        (set-frame-parameter f 'no-focus-on-map (and noselect t))
        (redirect-frame-focus f (and noselect (not (eq (selected-frame) f)) parent))
        (make-frame-visible f))
      (unless noselect
        (select-frame-set-input-focus f)
        (select-window win))
      (setq xide-float--shown (float-time))
      (when line (xide-float--goto win line))
      win)))

(defun xide-float--goto (win line)
  "Put WIN's point on LINE and center it."
  (with-selected-window win
    (goto-char (point-min))
    (forward-line (1- line))
    (recenter)))

(defun xide-float--hide ()
  "Take the viewer off the screen, with nothing in it.
A buffer in a window that nobody sees still counts as shown: a terminal
moved to the main window kept to the size that it had here."
  (let ((w (frame-first-window xide-float--frame)))
    (dolist (buf (append (mapcar #'window-buffer (window-list xide-float--frame 'no-mini))
                         (mapcar #'car (window-prev-buffers w))))
      (when (buffer-live-p buf)
        (with-current-buffer buf (when xide-float-mode (xide-float-mode -1)))))
    (when (display-graphic-p xide-float--frame) (make-frame-invisible xide-float--frame t))
    (delete-other-windows w)
    (set-window-dedicated-p w nil)
    (set-window-buffer w (get-buffer-create " *xide-nothing*"))
    (unless (display-graphic-p xide-float--frame) (xide-float--drop))))

(defun xide-float--drop ()
  "In a terminal: put the frame under the viewer back, and delete the viewer's.
\\[delete-frame] there would go to it, and \\[other-frame] does."
  (let* ((f xide-float--frame) (under (xide-float--parent f))
         (cols (- (frame-total-cols f) (frame-total-cols under)))
         (lines (- (frame-total-lines f) (frame-total-lines under))))
    ;; (when you suspended Emacs, `C-z', and the terminal has another size
    ;; since, Emacs tells only the frame on top)
    (unless (= 0 cols lines)
      (set-frame-size under (+ (frame-width under) cols) (+ (frame-height under) lines)))
    ;; a terminal shows the frame that was selected there last; one whose
    ;; frame on top is deleted breaks `with-selected-window' for all of Emacs
    (cond ((eq f (selected-frame)) (select-frame under))
          ((xide-float-live-p) (with-selected-frame under (redraw-frame))))
    (setq xide-float--frame nil)
    ;; (who leaves a buffer there, `kill-buffer' say, still has its window)
    (run-at-time 0 nil (lambda () (when (frame-live-p f) (delete-frame f))))))

(defun xide-float-close ()
  "Close the floating viewer (or quit the window when there is none)."
  (interactive)
  ;; with the viewer open, only the viewer closes - whichever frame has the
  ;; keyboard (quitting the selected window would put some other buffer,
  ;; often the viewer's own, into the console's window)
  (if (not (xide-float-live-p))
      (progn (when xide-float-mode (xide-float-mode -1))
             (quit-window))
    (let ((parent (xide-float--parent xide-float--frame)))
      (xide-float--hide)
      (select-frame-set-input-focus parent))
    (when (window-live-p xide-float--return)
      (select-window xide-float--return))))

(defun xide-float-to-main ()
  "Move the viewer's buffer to the main window and close the viewer."
  (interactive)
  ;; (a buffer shown without a floating frame has the keys, too)
  (let* ((win (when (or (xide-float-live-p) (not xide-float-mode)) (xide-float--window)))
         (buf (if win (window-buffer win) (current-buffer)))
         (pt (if win (window-point win) (point))))
    (xide-float-close)
    (let ((w (xide-display-main buf)))
      (when w (set-window-point w pt)))))

(defun xide-float--on-select (&optional _frame)
  "Close the viewer when the frame below it gets the focus back.
One that was shown without the keyboard (help, the output of a command)
stays until you go to another window there."
  (cond
   ((not (frame-live-p xide-float--frame)))
   ((not (display-graphic-p xide-float--frame))
    (when (and xide-float-close-on-leave (not (active-minibuffer-window))
               (eq (frame-terminal) (frame-terminal xide-float--frame))
               (not (eq (selected-frame) xide-float--frame)))
      (xide-float--hide)))
   ((not (xide-float-live-p))
    ;; closed, and chosen by an event that was on its way: nobody sees what
    ;; you type there
    (when (eq (selected-frame) xide-float--frame)
      (select-frame-set-input-focus (frame-parent xide-float--frame))
      (when (active-minibuffer-window) (select-window (active-minibuffer-window)))))
   ((eq (selected-frame) xide-float--frame)
    ;; chosen, with a click say: from now on the keys typed at it are its own
    (setq xide-float--below nil)
    (when (frame-focus xide-float--frame) (redirect-frame-focus xide-float--frame nil))
    ;; a command may select its window and leave the keyboard where
    ;; it was (`info' does, since Emacs 30)
    (when (eq (frame-focus-state (frame-parent xide-float--frame)) t)
      (select-frame-set-input-focus xide-float--frame)))
   ((and xide-float-close-on-leave
         (eq (selected-frame) (xide-float--parent xide-float--frame))
         (not (eq (selected-window) xide-float--below))
         (not (active-minibuffer-window)))
    (xide-float--hide))))

(add-hook 'window-selection-change-functions #'xide-float--on-select)

;; Shown without the keyboard, the viewer covers the window you type in:
;; the keys that act on another window act on it.  And whoever has the
;; keyboard, its own two keys are there: a command that shows a buffer and
;; then sets its major mode (M-x shell) turns `xide-float-mode' off again.

(defun xide-float--shown-key (command &optional any)
  "Binding of COMMAND in the frame under the viewer, there only while that is open.
ANY: also in the viewer, when it has the keyboard."
  (list 'menu-item "" command
        :filter (lambda (c) (and (xide-float-live-p) (not (minibufferp))
                                 (eq (xide-float--parent) (xide-float--parent xide-float--frame))
                                 (or any (not (eq (selected-frame) xide-float--frame))) c))))

(defvar xide-float-shown-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c q") (xide-float--shown-key #'xide-float-close t))
    (define-key m (kbd "C-c o") (xide-float--shown-key #'xide-float-to-main t))
    (define-key m [remap delete-window] (xide-float--shown-key #'xide-float-close))
    (define-key m [remap delete-other-windows] (xide-float--shown-key #'xide-float-close))
    (define-key m [remap mouse-drag-region] (xide-float--shown-key #'xide-float-click))
    (define-key m [remap other-window] (xide-float--shown-key #'xide-float-enter))
    (define-key m [remap scroll-other-window] (xide-float--shown-key #'xide-float-scroll))
    (define-key m [remap scroll-other-window-down] (xide-float--shown-key #'xide-float-scroll-down))
    (define-key m [remap handle-switch-frame] (xide-float--shown-key #'xide-float-switch-frame t))
    m)
  "Keys while the viewer is open; most of them only where it has not the keyboard.")

(defun xide-float-switch-frame (event)
  "`handle-switch-frame' (EVENT) while the floating viewer is open.
Emacs notes at which frame each key was typed, and goes back to that with
it.  Typed on while a file was opening, text landed in the agent's input
box, and in a terminal the file was gone again."
  (interactive "^e")
  (if (and (eq (selected-frame) xide-float--frame)
           (eq (cadr event) (xide-float--parent xide-float--frame))
           ;; nobody types at a frame that the terminal does not show; and a
           ;; window manager may be late with the press that is over, a tap
           ;; on a link, and has the viewer open
           (or (not (display-graphic-p xide-float--frame))
               (<= 0 (- (float-time) xide-float--shown) 0.5)))
      (when (display-graphic-p xide-float--frame) (select-frame-set-input-focus xide-float--frame))
    (handle-switch-frame event)))

(defun xide-float--only-frame (args)
  "ARGS of `delete-other-frames', which in the viewer means the frame under it.
Up to Emacs 30 it never ends there: it goes on until it is back at the
viewer's frame, which `next-frame' passes by."
  (let ((frame (or (car args) (selected-frame))))
    (if (and (frame-live-p xide-float--frame) (eq frame xide-float--frame))
        (cons (xide-float--parent frame) (cdr args))
      args)))

(advice-add 'delete-other-frames :filter-args #'xide-float--only-frame)

(defun xide-float-enter ()
  "Give the keyboard to the floating viewer."
  (interactive)
  (let ((w (xide-float--window)))
    (select-frame-set-input-focus xide-float--frame)
    (select-window w)))

(defun xide-float-click (event)
  "Do what a click (EVENT) does, and close the floating viewer if it is below it."
  (interactive "e")
  (let* ((w (posn-window (event-start event)))
         ;; (a chat has its own way with a click)
         (press (and (windowp w)
                     (with-current-buffer (window-buffer w) (local-key-binding [remap mouse-drag-region])))))
    (unless (and (windowp w) (eq (window-frame w) xide-float--frame)) (xide-float-close))
    (setq this-command 'mouse-drag-region)
    (funcall (or press #'mouse-drag-region) event)))

(defun xide-float-scroll (&optional lines)
  "Scroll the floating viewer up by LINES, or by nearly its height."
  (interactive "^P")
  (with-selected-window (xide-float--window) (scroll-up-command lines)))

(defun xide-float-scroll-down (&optional lines)
  "Scroll the floating viewer down by LINES, or by nearly its height."
  (interactive "^P")
  (with-selected-window (xide-float--window) (scroll-down-command lines)))

(defconst xide-float--shown-maps (list (cons t xide-float-shown-map))
  "Our entry of `emulation-mode-map-alists', while XIDE is on.")

;;;; Every other buffer floats while the cockpit is on
;;
;; While XIDE's panels are on a frame, a buffer that is not XIDE's own and
;; would be shown there - a file, help, a shell, magit, a backtrace -
;; opens in the floating viewer instead of taking one of the cockpit's
;; windows.  One entry in `display-buffer-alist' does it, plus
;; `switch-to-buffer-obey-display-actions' so that `C-x b' and `C-x C-f'
;; go through it too (see `xide-float-other-start').

(defcustom xide-float-other-buffers t
  "Non-nil: while XIDE is on a frame, other buffers open floating over it.
Any buffer that is not XIDE's own and would be shown in that frame opens
in the floating viewer, so the cockpit's windows keep their places.
`C-c o' (or ⤢ main) moves it into the layout when you want it there;
`C-c q' closes it; `q' where it quits a window (help, dired...) goes
back to what was there before, or closes it."
  :group 'xide
  :type 'boolean)

(defcustom xide-float-other-exclude
  '("\\`\\*Completions\\*" "\\`\\*Ido Completions\\*" "\\`\\*Calc" "\\`\\*helm")
  "Regexps of buffer names that are shown as usual, never floating.
Buffers whose names start with a space (internal ones: which-key,
transient...) and XIDE's own buffers never float either."
  :group 'xide
  :type '(repeat regexp))

(defvar xide--layout-active)

(defun xide-float--cockpit-frame-p (frame)
  "Non-nil when FRAME (or the frame it floats over) shows XIDE's panels."
  (let ((f (xide-float--parent frame)))
    (seq-some (lambda (w) (window-parameter w 'xide-panel))
              (window-list f 'no-mini))))

(defun xide-float--other-buffer-p (buffer-or-name action)
  "`display-buffer-alist' condition: should BUFFER-OR-NAME float?
ACTION is the caller's; a side window, another frame (\\[find-file-other-frame])
or a tab asked for by name is left alone."
  (let ((buf (get-buffer buffer-or-name)))
    (and xide-float-other-buffers xide--layout-active buf
         (let ((name (buffer-name buf)))
           (not (or (string-prefix-p " " name)
                    ;; XIDE's own go to their panels - but a preview while
                    ;; you choose (consult) floats like any other
                    (and (string-match-p "\\`\\*xide[-:]" name)
                         (not (active-minibuffer-window)))
                    (minibufferp buf)
                    (seq-some (lambda (re) (string-match-p re name)) xide-float-other-exclude))))
         (not (assq 'side (cdr-safe action)))
         (not (seq-intersection (ensure-list (car-safe action))
                                '(display-buffer-pop-up-frame display-buffer-in-tab display-buffer-in-new-tab)))
         (xide-float--cockpit-frame-p (selected-frame)))))

(defun xide-float--keep-focus (orig frame &rest args)
  "Around `select-frame-set-input-focus' (ORIG FRAME ARGS).
While you choose in the minibuffer, a preview put in the viewer (consult
shows each candidate) leaves the keyboard at the prompt."
  (unless (and xide-float-other-buffers
               (frame-live-p xide-float--frame) (eq frame xide-float--frame)
               (active-minibuffer-window)
               (not (eq (window-frame (active-minibuffer-window)) frame)))
    (apply orig frame args)))

(advice-add 'select-frame-set-input-focus :around #'xide-float--keep-focus)

;; helm, by default, deletes the other windows of the frame (the cockpit's
;; chat) and selects its own list - no good in the viewer either, where
;; the keyboard leaves the prompt.  It has a popup frame of its own.
(declare-function helm-display-buffer-in-own-frame "helm-core")

(defun xide-float--helm-display (orig buffer &optional resume)
  "Around `helm-default-display-buffer' (ORIG, BUFFER, RESUME).
Over the cockpit, helm shows its list in a frame of its own."
  (if (and xide-float-other-buffers xide--layout-active (display-graphic-p)
           (fboundp 'helm-display-buffer-in-own-frame)
           (xide-float--cockpit-frame-p (selected-frame)))
      (helm-display-buffer-in-own-frame buffer resume)
    (funcall orig buffer resume)))

(with-eval-after-load 'helm-core
  (advice-add 'helm-default-display-buffer :around #'xide-float--helm-display))

(defun xide-float-display-buffer (buffer alist)
  "`display-buffer' action: BUFFER in the floating viewer, not selected.
\(`pop-to-buffer' then selects it, `display-buffer' leaves it be.)
In a terminal the viewer covers all you see, so there it has the keyboard
too, and only what a command of yours shows opens it.  Anything else goes
beside the console, as high as ALIST says if it does, and so does
everything when there is no viewer."
  (if (and (xide-float-available-p)
           (or (display-graphic-p) (xide-float-live-p)
               (and this-command (not (active-minibuffer-window)))))
      (xide-float-show buffer nil nil t)
    (xide--beside-chat buffer alist)))

(defconst xide-float--alist-entry
  '(xide-float--other-buffer-p (xide-float-display-buffer))
  "Our entry of `display-buffer-alist'.")

(defvar xide-float--saved-obey nil
  "`switch-to-buffer-obey-display-actions' before XIDE turned it on: (VALUE).")

(defun xide-float-other-start ()
  "Let other buffers float while XIDE is on (`xide-float-other-buffers')."
  (unless (member xide-float--alist-entry display-buffer-alist)
    (push xide-float--alist-entry display-buffer-alist))
  (unless xide-float--saved-obey
    (setq xide-float--saved-obey (list switch-to-buffer-obey-display-actions)))
  (add-to-list 'emulation-mode-map-alists 'xide-float--shown-maps)
  (setq switch-to-buffer-obey-display-actions t))

(defun xide-float-other-stop ()
  "Undo `xide-float-other-start': buffers go where they used to."
  (setq display-buffer-alist (delete xide-float--alist-entry display-buffer-alist)
        emulation-mode-map-alists (delq 'xide-float--shown-maps emulation-mode-map-alists))
  (when xide-float--saved-obey
    (setq switch-to-buffer-obey-display-actions (car xide-float--saved-obey)
          xide-float--saved-obey nil)))

;; Leaving a buffer in the viewer - `q' in help, dired, magit..., C-x k -
;; goes back to what it was opened from, there: the file whose diff or
;; whose function's help you looked at.  With nothing left to go back to,
;; the viewer closes; Emacs would show some other buffer in it.

(defun xide-float--window-p (window)
  "Non-nil when WINDOW is the viewer's, and its only one."
  (and (frame-live-p xide-float--frame) (eq (window-frame window) xide-float--frame)
       (null (cdr (window-list xide-float--frame 'no-mini)))))

(defun xide-float--other-p (buffer)
  "Non-nil when the viewer may go to BUFFER by itself (`buffer-predicate').
XIDE's own buffers have their places, unless they were shown here."
  (or (not (string-match-p "\\`\\*xide[-:]" (buffer-name buffer)))
      ;; (a copy of its frame asks too, when it is closed)
      (and (frame-live-p xide-float--frame)
           (assq buffer (window-prev-buffers (frame-first-window xide-float--frame))))))

(defun xide-float--prev-buffer (orig &optional window bury-or-kill)
  "Around `switch-to-prev-buffer': with nothing to go back to, the viewer closes.
What it goes back to has its own size (a terminal's is smaller).
ORIG, WINDOW and BURY-OR-KILL as for `switch-to-prev-buffer'."
  (let ((w (window-normalize-window window t)))
    (cond ((not (xide-float--window-p w)) (funcall orig window bury-or-kill))
          ((or (not bury-or-kill) (xide-float--back-p w))
           (when bury-or-kill
             ;; or it would go forward again, to one you came back from
             (let ((next (window-next-buffers w)))
               (set-window-next-buffers w nil)
               (set-window-prev-buffers w (seq-remove (lambda (e) (memq (car e) next))
                                                      (window-prev-buffers w)))))
           (prog1 (funcall orig window bury-or-kill)
             (let ((xide-float-size (or (buffer-local-value 'xide-float--size (window-buffer w))
                                        xide-float-size)))
               (xide-float--place xide-float--frame (xide-float--parent xide-float--frame)))))
          (t
           ;; a shell that ends closes it too, whatever you do meanwhile
           (if (eq (selected-frame) xide-float--frame) (xide-float-close) (xide-float--hide))
           (window-buffer w)))))

(advice-add 'switch-to-prev-buffer :around #'xide-float--prev-buffer)

(defun xide-float--quit-window (orig &optional kill window)
  "Around `quit-window': in the viewer, go back or close it.
ORIG, KILL and WINDOW as for `quit-window'."
  (let* ((w (window-normalize-window window)) (buf (window-buffer w)))
    (if (not (and (frame-live-p xide-float--frame) (eq (window-frame w) xide-float--frame)))
        (funcall orig kill window)
      (if (xide-float--window-p w) (switch-to-prev-buffer w 'bury) (xide-float-close))
      (with-current-buffer buf (xide-float-mode -1))
      (if kill (kill-buffer buf) (bury-buffer buf)))))

(advice-add 'quit-window :around #'xide-float--quit-window)

(defun xide-float--delete-window (orig &optional window)
  "Around `delete-window': \\[delete-window] in the viewer closes it.
Its one window cannot be deleted; anywhere else ORIG deletes WINDOW."
  (let ((w (window-normalize-window window)))
    (if (and (xide-float--window-p w) (xide-float-live-p))
        (xide-float-close)
      (funcall orig window))))

(advice-add 'delete-window :around #'xide-float--delete-window)

;;;; Viewing files

(defun xide-view-file (file &optional line)
  "Show FILE (at LINE) in the floating viewer; it stays editable."
  (unless (file-exists-p file)
    (user-error "%s is not there (any more)" (abbreviate-file-name file)))
  (let* ((buf (find-file-noselect file))
         (root (locate-dominating-file file ".git"))
         (name (if root
                   (concat (file-name-nondirectory (directory-file-name root)) "/"
                           (file-relative-name file root))
                 (abbreviate-file-name file))))
    (xide-float-show buf
                     (concat (xide-p "◉ FILE // " 'cyan :weight 'bold)
                             (propertize (xide-p name 'fg :weight 'bold) 'xide-path t)
                             (if line (xide-p (format ":%d" line) 'dim) ""))
                     line)))

;;;; Floating terminal

(defcustom xide-terminal-backend 'auto
  "Terminal of `xide-terminal': `vterm', `eat', `term' (built in),
`shell' (built in, `shell-mode' over pipes), or `auto'.
`auto' takes the first of vterm, eat and term that is installed; on
MS-Windows, which has no pseudo-terminals, it takes `shell' running
`xide-terminal-windows-shell'."
  :group 'xide
  :type '(choice (const auto) (const vterm) (const eat) (const term) (const shell)))

(defcustom xide-terminal-windows-shell nil
  "Shell of the `shell' terminal on MS-Windows; nil: `shell-file-name' (cmd).
For PowerShell, set it to \"powershell\" and `explicit-powershell-args'
to (\"-NoLogo\" \"-Command\" \"-\")."
  :group 'xide
  :type '(choice (const :tag "cmd" nil) file))

(defcustom xide-terminal-size '(0.72 . 0.62)
  "Size of the floating terminal: (WIDTH-FRACTION . HEIGHT-FRACTION) of the frame."
  :group 'xide
  :type '(cons number number))

(declare-function vterm "ext:vterm")
(declare-function term-mode "term")
(declare-function term-exec "term")
(declare-function term-char-mode "term")
(defvar explicit-shell-file-name)
(declare-function eat "ext:eat")
(declare-function shell "shell")
(declare-function xide-active-agent "xide-core")
(declare-function xide-agent-root "xide-agent")
(defvar xide-project)

(defun xide-terminal--backend ()
  "The terminal backend to use."
  (if (not (eq xide-terminal-backend 'auto)) xide-terminal-backend
    (cond ((eq system-type 'windows-nt) 'shell)
          ((require 'vterm nil t) 'vterm)
          ((require 'eat nil t) 'eat)
          (t 'term))))

(defun xide-terminal--dir ()
  "Where a new terminal starts: the focused agent's tree, else the project."
  (let ((a (xide-active-agent)))
    (file-name-as-directory
     (expand-file-name (or (and a (xide-agent-root a)) xide-project default-directory)))))

(defun xide-terminal--live-p (buf)
  "Non-nil when BUF is a terminal whose shell still runs."
  (and (buffer-live-p buf) (process-live-p (get-buffer-process buf))))

(defun xide-terminal--start (dir name)
  "Start a terminal in DIR in a buffer called NAME, without showing it."
  (let ((default-directory dir))
    (pcase (xide-terminal--backend)
      ('vterm (save-window-excursion (vterm name)))
      ('eat (save-window-excursion
              (let ((buf (eat)))
                (with-current-buffer buf (rename-buffer name t))
                buf)))
      ('shell
       (let ((buf (get-buffer-create name))
             (explicit-shell-file-name
              (if (eq system-type 'windows-nt)
                  (or xide-terminal-windows-shell shell-file-name)
                (or (bound-and-true-p explicit-shell-file-name)
                    (getenv "ESHELL") shell-file-name))))
         (save-window-excursion (shell buf))
         buf))
      (_ (require 'term)
         (let* ((shell (or (bound-and-true-p explicit-shell-file-name)
                         (getenv "ESHELL") shell-file-name))
                (buf (get-buffer-create name)))
           (with-current-buffer buf
             (unless (derived-mode-p 'term-mode) (term-mode))
             (term-exec buf name shell nil nil)
             (term-char-mode))
           buf)))))

(defconst xide-terminal--ansi
  '((black . faint) (red . red) (green . lime) (yellow . amber)
    (blue . blue) (magenta . violet) (cyan . cyan) (white . fg))
  "The eight ANSI colors and the palette colors that draw them.")

(defvar ansi-term-color-vector)

(defun xide-terminal--face (name bright)
  "Face for ANSI color NAME (BRIGHT variant when non-nil), from the palette."
  (let* ((face (intern (format "xide-term-%s%s" (if bright "bright-" "") name)))
         (pal (alist-get name xide-terminal--ansi))
         (c (if bright (xide-mix pal "#ffffff" 0.25) (xide-c pal))))
    (make-face face)
    (set-face-attribute face nil :foreground c :background c)
    face))

(defun xide-terminal--colors ()
  "Draw the current terminal's ANSI colors from XIDE's palette.
The stock ones (pure blue directories, say) are hard to read on it."
  (let ((faces (append (mapcar (lambda (c) (xide-terminal--face (car c) nil)) xide-terminal--ansi)
                       (mapcar (lambda (c) (xide-terminal--face (car c) t)) xide-terminal--ansi))))
    ;; term looks colors up in this vector (it ignores face remapping)
    (when (derived-mode-p 'term-mode)
      (setq-local ansi-term-color-vector (vconcat '(term) faces)))
    ;; vterm and eat inherit theirs from the ansi-color faces
    (let ((i 0))
      (dolist (bright '(nil t))
        (dolist (c xide-terminal--ansi)
          (let ((ansi (intern (format "ansi-color-%s%s" (if bright "bright-" "") (car c))))
                (f (nth i faces)))
            (when (facep ansi)
              (face-remap-add-relative ansi :foreground (face-foreground f)
                                       :background (face-background f))))
          (setq i (1+ i))))))
  (face-remap-add-relative 'default :background (xide-c 'bg) :foreground (xide-c 'fg)))

(defvar-local xide-terminal--of nil
  "Folder this terminal was opened for, wherever its shell went since.")
(put 'xide-terminal--of 'permanent-local t)

;; `C-c' is the escape key of Emacs's own terminal, and what follows it
;; there is what follows `C-x' elsewhere: `C-c a' asked for an abbrev, and
;; the key that opened the terminal did not hide it.
(defvar xide-terminal-map (make-sparse-keymap)
  "XIDE's commands in its terminals, on the `C-c' key they have elsewhere.")
(add-to-list 'minor-mode-map-alist (cons 'xide-terminal--of xide-terminal-map))

(defun xide-terminal--size (orig process windows)
  "ORIG's size for the terminal of PROCESS in WINDOWS, those with room for one.
Where there is none for a single column, Emacs's own terminal never ends
to wrap its lines."
  (funcall orig process (seq-filter (lambda (w) (> (window-max-chars-per-line w) 9)) windows)))

(defun xide-terminal--setup (dir)
  "Make the current buffer, a new terminal, XIDE's terminal of DIR."
  (setq xide-terminal--of dir)
  (dolist (commands (list 'xide-command-map (bound-and-true-p xide-command-map)))
    (dolist (key (and commands (where-is-internal commands (list global-map))))
      (when (and (> (length key) 1) (eq (aref key 0) ?\C-c))
        (define-key xide-terminal-map key 'xide-command-map))))
  ;; left to right throughout: else Emacs looks back, for each line that is
  ;; written, to where the "paragraph" began, which in a long output is its
  ;; first line (20,000 lines took half a minute, and it heard no key)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (setq-local bidi-inhibit-bpa t)
  ;; (without a locale Emacs's own terminal shows the bytes of ─ and 中)
  (setq-local locale-coding-system (or locale-coding-system 'utf-8-unix))
  (xide-ui-undisturbed)
  (when (derived-mode-p 'term-mode)
    (add-function :around (local 'window-adjust-process-window-size-function) #'xide-terminal--size))
  (xide-terminal--colors))

(defun xide-terminal--buffer (dir)
  "The terminal of DIR: the running one, or a new one."
  (let ((of-dir (seq-filter (lambda (b) (equal (buffer-local-value 'xide-terminal--of b) dir))
                            (buffer-list))))
    (or (seq-find #'xide-terminal--live-p of-dir)
        (let ((kill-buffer-query-functions nil))
          (unless (file-directory-p dir) (user-error "No such folder: %s" dir))
          (mapc #'kill-buffer of-dir)
          (let ((buf (xide-terminal--start
                      dir (generate-new-buffer-name
                           (format "*xide-term: %s*"
                                   (file-name-nondirectory (directory-file-name dir)))))))
            (with-current-buffer buf (xide-terminal--setup dir))
            buf)))))

(defun xide-terminal--shown ()
  "The terminal buffer the floating viewer shows now, or nil."
  (when (xide-float-live-p)
    (let ((buf (window-buffer (frame-first-window xide-float--frame))))
      (and (buffer-local-value 'xide-terminal--of buf) buf))))

;;;###autoload
(defun xide-terminal (&optional dir)
  "Toggle a terminal floating in the middle of the frame.
It starts in the focused agent's working tree (or the project); with a
prefix argument, ask for DIR.  Hiding it keeps the shell running: the
next call brings the same one back.  \\[xide-float-close] hides it too."
  (interactive (list (and current-prefix-arg
                          (read-directory-name "Terminal in: " (xide-terminal--dir)))))
  (if (and (null dir) (xide-terminal--shown))
      (quit-window nil (frame-first-window xide-float--frame))
    (let* ((dir (file-name-as-directory (expand-file-name (or dir (xide-terminal--dir)))))
           (buf (xide-terminal--buffer dir))
           (xide-float-size xide-terminal-size))
      (xide-float-show buf (concat (xide-p "$ TERMINAL // " 'violet :weight 'bold)
                                   (propertize (xide-p (abbreviate-file-name dir) 'fg :weight 'bold)
                                               'xide-path t))))))

;;;; Side-by-side diffs

(defun xide-sbs--untabify (s)
  "S with tabs expanded to 8-column stops."
  (if (not (string-search "\t" s)) s
    (let ((out "") (col 0))
      (dolist (ch (string-to-list s) out)
        (if (eq ch ?\t)
            (let ((n (- 8 (% col 8))))
              (setq out (concat out (make-string n ?\s)) col (+ col n)))
          (setq out (concat out (string ch)) col (+ col (char-width ch))))))))

(defun xide-sbs--path (name &optional side)
  "File NAME of a diff's header, without the SIDE (\"a/\" or \"b/\") before it.
Git quotes unusual names, and ends one that has spaces with a tab."
  (string-remove-prefix
   (or side "")
   (if (string-prefix-p "\"" name)
       (condition-case nil (car (read-from-string name)) (error name))
     (replace-regexp-in-string "\t.*\\'" "" name))))

(defun xide-sbs-parse (text)
  "Parse unified diff TEXT into (PREAMBLE . FILES).
A file is a plist (:path :old-path :status :binary :added :removed :hunks);
a hunk is (:header :rows), a row is (OLD-NO OLD NEW-NO NEW KIND) with KIND
one of context, change, del or add.  What is from :at to :end of TEXT is
the file's, or the hunk's; :bare are the numbers of the lines of a hunk,
old and new ones, that end without a newline."
  (let (files file hunks hunk rows dels adds o n preamble (in-preamble t) bare (at 0) (next 0) from)
    (cl-labels
        ((flush ()
           (let ((ds (nreverse dels)) (as (nreverse adds)))
             (while (or ds as)
               (let ((d (pop ds)) (a (pop as)))
                 (push (list (car d) (cdr d) (car a) (cdr a)
                             (cond ((and d a) 'change) (d 'del) (t 'add)))
                       rows))))
           (setq dels nil adds nil))
         (end-hunk ()
           (when hunk
             (flush)
             (push (list :header hunk :rows (nreverse rows) :at from :end at :bare bare) hunks)
             (setq hunk nil rows nil bare nil)))
         (end-file ()
           (end-hunk)
           (when file
             (push (append file (list :hunks (nreverse hunks) :end at)) files)
             (setq file nil hunks nil))))
      (dolist (l (split-string (string-remove-suffix "\n" text) "\n"))
        (setq at next next (+ next (length l) 1))
        (cond
         ((string-prefix-p "diff --git " l)
          (end-file)
          (setq in-preamble nil)
          (setq file (list :path (if (string-match " \\(b/.*\\|\"b/.*\"\\)\\'" l)
                                     (xide-sbs--path (match-string 1 l) "b/")
                                   l)
                           :status 'modified :added 0 :removed 0 :at at)))
         ((and (null hunk) (string-prefix-p "--- " l))
          (unless file
            (setq in-preamble nil
                  file (list :path nil :status 'modified :added 0 :removed 0 :at at)))
          (if (string-match-p "/dev/null" l) (plist-put file :status 'new)
            (plist-put file :old-path (xide-sbs--path (substring l 4) "a/"))))
         ((and (null hunk) file (string-prefix-p "+++ " l))
          (if (string-match-p "/dev/null" l) (plist-put file :status 'deleted)
            (plist-put file :path (xide-sbs--path (substring l 4) "b/"))))
         ((and file (string-match "\\`@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)" l))
          (end-hunk)
          (setq hunk l from at
                o (string-to-number (match-string 1 l))
                n (string-to-number (match-string 2 l))))
         ((and file (null hunk) (string-match-p "\\`Binary files" l))
          (plist-put file :binary t))
         ;; (an empty one has no other line that says so)
         ((and file (null hunk) (string-match "\\`\\(new\\|deleted\\) file mode " l))
          (plist-put file :status (intern (match-string 1 l))))
         ((and file (null hunk) (string-prefix-p "rename to " l))
          (plist-put file :status 'renamed)
          (plist-put file :path (xide-sbs--path (substring l 10))))
         ((and file (null hunk)) nil)   ; index, mode lines
         (in-preamble (push l preamble))
         ((null hunk) nil)
         ((string-prefix-p "-" l)
          (push (cons o (substring l 1)) dels)
          (plist-put file :removed (1+ (plist-get file :removed)))
          (cl-incf o))
         ((string-prefix-p "+" l)
          (push (cons n (substring l 1)) adds)
          (plist-put file :added (1+ (plist-get file :added)))
          (cl-incf n))
         ((string-prefix-p "\\" l)
          ;; of the line before it
          (setq bare (cond (adds (cons (car bare) (1- n))) (dels (cons (1- o) (cdr bare))) (t (cons (1- o) (1- n))))))
         (t (flush)
            (let ((s (if (string-empty-p l) "" (substring l 1))))
              (push (list o s n s 'context) rows))
            (cl-incf o) (cl-incf n))))
      (setq at (length text))
      (end-file))
    (cons (string-trim-right (string-join (nreverse preamble) "\n"))
          (nreverse files))))

(defun xide-sbs--cell (text width face &optional start end changed)
  "TEXT fitted to WIDTH columns with FACE; from START to END it has CHANGED, too."
  (let* ((s (xide-sbs--untabify (or text "")))
         (s (truncate-string-to-width s width nil ?\s "…"))
         (s (propertize s 'face face)))
    (when (and start (< start (min end (length s))))
      (add-face-text-property start (min end (length s)) changed nil s))
    s))

(defun xide-sbs--changed-span (a b)
  "(START-A END-A START-B END-B): the part of strings A and B that differ."
  (let* ((la (length a)) (lb (length b))
         (p 0) (s 0))
    (while (and (< p la) (< p lb) (eq (aref a p) (aref b p))) (cl-incf p))
    (while (and (< s (- la p)) (< s (- lb p))
                (eq (aref a (- la s 1)) (aref b (- lb s 1))))
      (cl-incf s))
    (list p (- la s) p (- lb s))))

(defvar-local xide-sbs--text nil "Diff text of this buffer.")
(defvar-local xide-sbs--root nil "Directory the diff's paths are relative to.")
(defvar-local xide-sbs--refresh nil "Function that fetches the diff text again, or nil.")
(defvar-local xide-sbs--width nil "Width the buffer was last rendered for.")
(defvar-local xide-sbs--head nil "How many lines the keys take, at the top.")

;; What an agent has changed you can review here: see xide-review.el.

(defvar-local xide-sbs--review nil
  "What the diff is about when you can review it, a plist with an :agent; or nil.")
(defvar-local xide-sbs--notes nil
  "What you have said of the diff: a table, or nil.
Its keys are files and rows of `xide-sbs-parse', and t for what is about
neither; its values are lists of remarks.")
(defvar-local xide-sbs--out nil
  "What you took out of the files: plists with the :file, its :rows, or t for all
of it, and the :turn that brings it back.")
(defvar-local xide-sbs--gone nil "The rows and files that are in `xide-sbs--out': a table, or nil.")

(autoload 'xide-review--notes "xide-review")
(autoload 'xide-review--drawn "xide-review")
(autoload 'xide-review-remark "xide-review" nil t)
(autoload 'xide-review-take-out "xide-review" nil t)
(autoload 'xide-review-send "xide-review" nil t)
(autoload 'xide-review-merge "xide-review" nil t)
(autoload 'xide-review-base "xide-review" nil t)

(defun xide-sbs--agent ()
  "The agent whose work you can review here, or nil."
  (car (memq (plist-get xide-sbs--review :agent) xide--agents)))

(defun xide-sbs--faces ()
  "Faces of the side-by-side view, as an alist."
  (let* ((colors (display-color-cells))
         (text (if (<= colors 16) (xide-c 'fg) (xide-mix 'fg 'dim 0.22))))
    ;; The nearest that a terminal with 256 colors has to a tint is a gray;
    ;; of 8 or 16 the green is bright.
    (cl-flet ((tint (color f &optional few)
                (if (and few (<= colors 256)) few
                  (xide-mix 'bg color (min 1.0 (* f xide-sbs-tint))))))
      `((ctx :foreground ,text)
        (del :foreground ,text :background ,(tint 'red 0.17 "#5f0000"))
        (add :foreground ,(if (<= colors 16) (xide-c 'bg) text)
             :background ,(tint 'lime 0.14 "#005f00"))
        ;; the part of a line that differs
        (del-part :background ,(tint 'red 0.32 "#870000"))
        (add-part :background ,(tint 'lime 0.28 "#008700"))
        ;; taken out of the file again
        (gone :foreground ,(xide-c 'faint) :strike-through t)
        (none :background ,(tint 'faint 0.20))))))

(defvar-local xide-sbs--only nil "Path of the one file shown, or nil for the overview.")
(defvar-local xide-sbs--all nil "Non-nil: show every file's diff one after another.")

(defvar-local xide-sbs--parsed nil "The diff that was parsed last, and into what: (TEXT . PARSED).")

(defun xide-sbs--parse ()
  "This buffer's diff, parsed (see `xide-sbs-parse'): once, not on every key."
  (unless (and xide-sbs--parsed (eq (car xide-sbs--parsed) xide-sbs--text))
    (setq xide-sbs--parsed (cons xide-sbs--text (xide-sbs-parse (or xide-sbs--text "")))))
  (cdr xide-sbs--parsed))

(defun xide-sbs--files ()
  "Files of this buffer's diff, parsed."
  (cdr (xide-sbs--parse)))

(defun xide-sbs--view (files)
  "What to draw for FILES: `list', `file' or `all'."
  (cond ((< (length files) 2) 'all)
        ((and xide-sbs--only
              (seq-find (lambda (f) (equal (plist-get f :path) xide-sbs--only)) files))
         'file)
        (xide-sbs--all 'all)
        (t 'list)))

(defvar xide-sbs-pick-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mouse-1] #'xide-sbs-mouse-pick)
    (define-key m [mouse-2] #'xide-sbs-mouse-pick)
    m)
  "Clicks on an entry of the changed-files list.")

(defvar xide-sbs-back-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mouse-1] #'xide-sbs-list)
    (define-key m [mouse-2] #'xide-sbs-list)
    m)
  "Clicks on the \"◂ FILES\" link of a single-file diff.")

(defun xide-sbs--status-mark (status)
  "One letter and color for STATUS."
  (pcase status
    ('new '("A" lime)) ('deleted '("D" red)) ('renamed '("R" violet)) (_ '("M" amber))))

(defun xide-sbs--insert-list (files)
  "Insert the clickable list of changed FILES."
  (let* ((title (format " CHANGED FILES (%d)" (length files)))
         (help "   click or RET to see a file's diff, f to find one by name")
         (tails nil)
         (fit (lambda (short) ; what is said of the files, and the room which that leaves for their names
                (setq tails (mapcar (lambda (f)
                                      (let ((n (xide-sbs--remarks f)))
                                        (concat (if (= n 0) "" (xide-p (concat "  ▌ " (if short (number-to-string n) (xide-count n "remark"))) 'amber))
                                                (xide-sbs--gone-mark (xide-sbs--gone-p f) short))))
                                    files))
                (max 12 (- xide-sbs--width 22 (apply #'max 0 (mapcar #'length tails))))))
         (room (funcall fit nil))
         (room (if (seq-some (lambda (f) (> (xide-path-cols (or (plist-get f :path) "?")) room)) files) (funcall fit t) room))
         (cols (lambda (path) (xide-path-cols (xide-truncate-path path room))))
         (wide (apply #'max 10 (mapcar (lambda (f) (funcall cols (or (plist-get f :path) "?"))) files))))
    (insert (xide-p title 'cyan :weight 'bold)
            (if (> (+ (length title) (length help)) xide-sbs--width) "" (xide-p help 'dim))
            "\n\n")
    (let ((i 0))
      (dolist (f files)
        (cl-incf i)
        (let* ((path (or (plist-get f :path) "?"))
               (mark (xide-sbs--status-mark (plist-get f :status)))
               (s (point)))
          (insert (xide-p (format " %3d  " i) 'faint)
                  (xide-p (car mark) (cadr mark) :weight 'bold) "  "
                  (xide-p (xide-path-shown path room) 'fg :weight 'bold)
                  (make-string (- (+ wide 2) (funcall cols path)) ?\s)
                  (if (plist-get f :binary) (xide-p "binary" 'dim)
                    (concat (xide-p (format "%5s" (format "+%d" (plist-get f :added))) 'lime)
                            " "
                            (xide-p (format "%-5s" (format "-%d" (plist-get f :removed))) 'red)))
                  (pop tails) "\n")
          (add-text-properties s (1- (point))
                               (list 'xide-sbs-pick path 'xide-sbs-file path
                                     'mouse-face (xide-hover)
                                     'help-echo "mouse-1 / RET: show this file's diff"
                                     'keymap xide-sbs-pick-map)))))
    (insert "\n")))

(defun xide-sbs--gone-p (f &optional rows)
  "Whether you took out the file F, or ROWS of it: t, `partly' or nil."
  (when xide-sbs--gone
    (let* ((all (gethash f xide-sbs--gone))
           (changed (unless all (seq-remove (lambda (r) (eq (nth 4 r) 'context))
                                            (or rows (mapcan (lambda (h) (copy-sequence (plist-get h :rows))) (plist-get f :hunks))))))
           (gone (seq-count (lambda (r) (gethash r xide-sbs--gone)) changed)))
      (cond (all t) ((= gone 0) nil) ((= gone (length changed)) t) (t 'partly)))))

(defun xide-sbs--gone-mark (gone &optional short)
  "What is said of a change that is GONE: see `xide-sbs--gone-p'.
SHORT: in a word."
  (if (not gone) ""
    (xide-p (concat "  ✗ " (cond ((eq gone t) (if short "out" "taken out")) (short "partly") (t "partly taken out"))) 'red :weight 'bold)))

(defun xide-sbs--remarks (f)
  "How many remarks you have made on the file F."
  (if (not xide-sbs--notes) 0
    (let ((n (length (gethash f xide-sbs--notes))))
      (dolist (h (plist-get f :hunks) n)
        (dolist (r (plist-get h :rows)) (cl-incf n (length (gethash r xide-sbs--notes))))))))

(defun xide-sbs--insert-notes (key)
  "Insert what you have said of KEY: see `xide-sbs--notes'."
  (when xide-sbs--notes
    (dolist (remark (gethash key xide-sbs--notes))
      (insert (xide-review--drawn remark xide-sbs--width key)))))

(defun xide-sbs--insert-file (f col face)
  "Insert the side-by-side diff of file F with columns COL wide, FACE alist lookup."
  (let* ((start (point)) (path (plist-get f :path)) (name (or path "?"))
         (counts (concat "  " (xide-p (format "+%d" (plist-get f :added)) 'lime :weight 'bold)
                         " " (xide-p (format "-%d" (plist-get f :removed)) 'red :weight 'bold) "  "))
         (status (xide-p (format "[%s]" (plist-get f :status)) 'amber))
         (gone (xide-sbs--gone-mark (xide-sbs--gone-p f)))
         (room (- xide-sbs--width 3 (length counts) (length gone))))
    ;; as in the Git panel: a word where the path fits beside it, else a letter
    (when (> (xide-path-cols name) (- room (length status)))
      (setq status (apply #'xide-p (xide-sbs--status-mark (plist-get f :status)))))
    (insert (xide-p " ▌ " 'magenta :weight 'bold)
            (xide-p (xide-path-shown name (- room (length status))) 'fg :weight 'bold)
            counts status gone "\n")
    (add-face-text-property start (point) `(:background ,(xide-c 'bg-hi) :extend t) t)
    (add-text-properties start (point) (list 'xide-sbs-file path 'xide-sbs-filehead t))
    (xide-sbs--insert-notes f)
    (when (plist-get f :binary)
      (insert (xide-p "      binary file\n" 'dim)))
    (dolist (h (plist-get f :hunks))
      (let* ((hs (point)) (header (plist-get h :header)) (rows (plist-get h :rows)) (gone (xide-sbs--gone-p f rows))
             ;; the line of the new file we have come to: what is gone was after it
             (at (if (string-match " \\+\\([0-9]+\\)" header) (string-to-number (match-string 1 header)) 1)))
        (insert (xide-p "  ⋯" 'violet) (xide-sbs--gone-mark gone) (xide-p (concat (if gone "  " " ") header) 'violet) "\n")
        ;; RET on a hunk opens the file at its first change
        (add-text-properties hs (point)
                             (list 'xide-sbs-hunk t 'xide-sbs-in h 'xide-sbs-file path
                                   'xide-sbs-line
                                   (let ((line at))
                                     (seq-some (lambda (r) (setq line (or (nth 2 r) line))
                                                 (and (not (eq (nth 4 r) 'context)) line))
                                               rows))))
        (dolist (r rows)
          (pcase-let* ((`(,on ,ot ,nn ,nt ,kind) r)
                       (gone (and gone (not (eq kind 'context)) (or (eq gone t) (gethash r xide-sbs--gone))))
                       (`(,os ,oe ,ns ,ne)
                        (cond (gone (let ((s (xide-sbs--untabify (or nt "")))) ; its text, without what is blank around it
                                      (list nil nil (string-match-p "[^ ]" s) (length (string-trim-right s)))))
                              ((eq kind 'change) (xide-sbs--changed-span ot nt))))
                       (lf (funcall face (pcase kind ('context 'ctx) ('add 'none) (_ (if gone 'ctx 'del)))))
                       (rf (funcall face (pcase kind ('context 'ctx) ('del 'none) (_ (if gone 'ctx 'add)))))
                       (num (lambda (x k) (xide-p (if x (format "%4d " x) "     ")
                                                  (if (eq k 'context) 'faint 'dim))))
                       (rs (point)))
            (insert (funcall num on kind)
                    (xide-sbs--cell (and on ot) col lf os oe (funcall face 'del-part))
                    (xide-p "│" 'edge)
                    (funcall num nn kind)
                    (xide-sbs--cell (and nn nt) col rf ns ne (funcall face (if gone 'gone 'add-part)))
                    "\n")
            (setq at (or nn at))
            (add-text-properties rs (point) (list 'xide-sbs-file path 'xide-sbs-line at))
            (xide-sbs--insert-notes r)))))
    (insert "\n")))

(defun xide-sbs--here ()
  "Signal an error unless this is a diff's buffer.
\\[execute-extended-command] offers the commands that draw it in every other buffer
too: they put the diff in place of a file you had open, or of your prompt."
  (unless (derived-mode-p 'xide-sbs-mode) (user-error "No side-by-side diff here")))

(defun xide-sbs--hints (view files)
  "The keys of the VIEW that shows FILES, for `xide-hints-fill'."
  (let* ((agent (and files (xide-sbs--agent))) (remarks (and agent (length (xide-agent-remarks agent))))
         (act (and agent (append '("c" "remark" "x" "take out")
                                 (unless (eql remarks 0) (list "C-c C-c" (concat "send " (xide-count remarks "remark"))))
                                 (when (plist-get xide-sbs--review :target)
                                   (list "J" "merge" "b" (if (plist-get xide-sbs--review :what) "all changes" "uncommitted")))))))
    (pcase view
      ('list `("RET" "open" "f" "find file" "/" "search" "a" "all diffs" ,@act
               "u" "unified" "g" "refresh" "q" "close"))
      ('file `("l" "file list" "N/P" "next/prev file" "n/p" "hunk" ,@act
               "/" "search" "f" "find file" "RET" "edit" "q" "close"))
      (_ `(,@(and (> (length files) 1) '("l" "file list")) "n/p" "hunk" "N/P" "file" ,@act
           "/" "search" "RET" "open" "u" "unified" "g" "refresh" "q" "close")))))

(defun xide-sbs-render ()
  "Render the diff of this buffer for its window's width.
A diff of several files opens on the list of changed files; a file
picked from it is shown alone (`xide-sbs--only'), and `a' shows them all."
  (let* ((inhibit-read-only t)
         (win (get-buffer-window (current-buffer) t))
         (w (max 60 (1- (or (xide-ui-cols win) 160))))
         (col (/ (- w 11) 2))
         (faces (xide-sbs--faces))
         (face (lambda (k) (cdr (assq k faces))))
         (parsed (xide-sbs--parse))
         (files (cdr parsed))
         (view (xide-sbs--view files))
         ;; you stay on the line that you are on
         (at (if win (window-point win) (point))) (head (or xide-sbs--head 0))
         (column (save-excursion (goto-char at) (- at (line-beginning-position))))
         (line (- (count-lines (point-min) (- at column)) head))
         (top (and win (- (count-lines (point-min) (window-start win)) head))))
    (setq xide-sbs--width w
          xide-sbs--notes (when-let* ((agent (xide-sbs--agent)) ((xide-agent-remarks agent))) (xide-review--notes agent files))
          xide-sbs--gone (and xide-sbs--out (make-hash-table :test #'eq)))
    (dolist (out xide-sbs--out)
      (let ((rows (plist-get out :rows)))
        (dolist (key (if (eq rows t) (list (plist-get out :file)) rows)) (puthash key out xide-sbs--gone))))
    (erase-buffer)
    (insert " " (apply #'xide-hints-fill (1- w) " " (xide-sbs--hints view files)) "\n\n")
    (setq xide-sbs--head (count-lines (point-min) (point)))
    (xide-sbs--insert-notes t)
    (pcase view
      ('file
       (let* ((paths (mapcar (lambda (f) (plist-get f :path)) files))
              (i (1+ (seq-position paths xide-sbs--only)))
              (s (point)))
         (insert (xide-p " ◂ FILES" 'cyan :weight 'bold))
         (add-text-properties s (point)
                              (list 'mouse-face (xide-hover) 'help-echo "Back to the file list (l)"
                                    'keymap xide-sbs-back-map))
         (insert (xide-p (format "  %d/%d  " i (length files)) 'dim))
         (insert (xide-p (xide-path-shown xide-sbs--only (- w (current-column))) 'fg :weight 'bold)
                 "\n\n")
         (xide-sbs--insert-file (seq-find (lambda (f) (equal (plist-get f :path) xide-sbs--only))
                                          files)
                                col face)))
      (_
       (unless (string-empty-p (car parsed))
         (insert (propertize (concat (car parsed) "\n") 'face `(:foreground ,(xide-c 'dim))) "\n"))
       (when (null files)
         (insert (xide-p "  no changes\n" 'dim)))
       (if (eq view 'list)
           (xide-sbs--insert-list files)
         (dolist (f files) (xide-sbs--insert-file f col face)))))
    (let ((to (lambda (line) (goto-char (point-min)) (forward-line (max 0 (+ line xide-sbs--head))) (point))))
      (when win
        ;; (from the top, where the keys are, it is from the top again)
        (set-window-start win (if (= (+ top head) 0) (point-min) (funcall to top)) t))
      (funcall to line)
      (forward-char (min column (- (line-end-position) (point))))
      (when win (set-window-point win (point))))))

(defun xide-sbs--resize (win)
  "Re-render when WIN's width changed."
  (with-current-buffer (window-buffer win)
    (when (and xide-sbs--width
               (/= xide-sbs--width (max 60 (1- (or (xide-ui-cols win) 160)))))
      (xide-sbs-render))))

(defvar xide-sbs-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "q") #'xide-float-close)
    (define-key m [escape] #'xide-float-close)
    (define-key m (kbd "n") #'xide-sbs-next-hunk)
    (define-key m (kbd "p") #'xide-sbs-prev-hunk)
    (define-key m (kbd "N") #'xide-sbs-next-file)
    (define-key m (kbd "P") #'xide-sbs-prev-file)
    (define-key m (kbd "RET") #'xide-sbs-visit)
    (define-key m (kbd "u") #'xide-sbs-unified)
    (define-key m (kbd "g") #'xide-sbs-refresh)
    (define-key m (kbd "l") #'xide-sbs-list)
    (define-key m (kbd "a") #'xide-sbs-show-all)
    (define-key m (kbd "f") #'xide-sbs-find-file)
    (define-key m (kbd "/") #'isearch-forward)
    (define-key m (kbd "?") #'isearch-backward)
    (define-key m (kbd "c") #'xide-review-remark)
    (define-key m (kbd "x") #'xide-review-take-out)
    (define-key m (kbd "b") #'xide-review-base)
    (define-key m (kbd "C-c C-c") #'xide-review-send)
    (define-key m (kbd "J") #'xide-review-merge)
    m)
  "Keymap of `xide-sbs-mode'.")

(define-derived-mode xide-sbs-mode special-mode "XIDE-Diff"
  "Side-by-side diff: old on the left, new on the right.
\\{xide-sbs-mode-map}"
  (xide-ui-setup-buffer 'main)
  (setq-local line-spacing nil)
  (setq-local truncate-lines t)
  (setq-local mode-line-format nil)
  (add-hook 'window-size-change-functions #'xide-sbs--resize nil t))

(defun xide-sbs--move (prop dir)
  "Move to the next line carrying PROP in direction DIR."
  (let ((pos (point)) found)
    (save-excursion
      (forward-line dir)
      (while (and (not found) (not (if (> dir 0) (eobp) (bobp))))
        (if (get-text-property (point) prop) (setq found (point))
          (forward-line dir))))
    (if found (goto-char found) (goto-char pos) (message "No more"))
    (when found (recenter 3))))

(defun xide-sbs--item ()
  "Text property of what this view is a row of: files listed, or hunks."
  (if (eq (xide-sbs--view (xide-sbs--files)) 'list) 'xide-sbs-pick 'xide-sbs-hunk))

(defun xide-sbs--start ()
  "Point on the first file listed, or the first hunk.
The page is still shown from the top, where the key hints are."
  (goto-char (or (next-single-property-change (point-min) (xide-sbs--item)) (point-min)))
  (when-let* ((w (get-buffer-window (current-buffer))))
    (set-window-start w (point-min))))

(defun xide-sbs-next-hunk ()
  "Next hunk; in the list of changed files, next file."
  (interactive)
  (xide-sbs--move (xide-sbs--item) 1))
(defun xide-sbs-prev-hunk ()
  "Previous hunk; in the list of changed files, previous file."
  (interactive)
  (xide-sbs--move (xide-sbs--item) -1))
(defun xide-sbs--step-file (dir)
  "Next (DIR 1) or previous (DIR -1) file: switch files when one is shown alone."
  (if (eq (xide-sbs--view (xide-sbs--files)) 'file)
      (let* ((paths (mapcar (lambda (f) (plist-get f :path)) (xide-sbs--files)))
             (i (+ dir (seq-position paths xide-sbs--only))))
        (if (and (>= i 0) (< i (length paths)))
            (xide-sbs-open (nth i paths))
          (message (if (> dir 0) "Last file" "First file"))))
    (xide-sbs--move (if (eq (xide-sbs--view (xide-sbs--files)) 'list) 'xide-sbs-pick
                      'xide-sbs-filehead)
                    dir)))

(defun xide-sbs-next-file () "Next file." (interactive) (xide-sbs--step-file 1))
(defun xide-sbs-prev-file () "Previous file." (interactive) (xide-sbs--step-file -1))

(defun xide-sbs-open (path)
  "Show only the diff of PATH."
  (setq xide-sbs--only path)
  (xide-sbs-render)
  (xide-sbs--start))

(defun xide-sbs-list ()
  "Back to the list of changed files, on the file that was shown."
  (interactive)
  (xide-sbs--here)
  (let ((was xide-sbs--only))
    (setq xide-sbs--only nil xide-sbs--all nil)
    (xide-sbs-render)
    (goto-char (point-min))
    (if (< (length (xide-sbs--files)) 2)
        (message "Only one file changed")
      (let ((m (and was (text-property-search-forward 'xide-sbs-pick was t))))
        (goto-char (if m (prop-match-beginning m)
                     (or (next-single-property-change (point-min) 'xide-sbs-pick)
                         (point-min))))))))

(defun xide-sbs-show-all ()
  "Show the diffs of every file, one after another."
  (interactive)
  (xide-sbs--here)
  (setq xide-sbs--only nil xide-sbs--all t)
  (xide-sbs-render)
  (goto-char (point-min)))

(defun xide-sbs-find-file (path)
  "Jump to the diff of PATH, chosen by name with completion."
  (interactive
   (let ((paths (delq nil (mapcar (lambda (f) (plist-get f :path)) (xide-sbs--files)))))
     (unless paths (user-error "No files in this diff"))
     (list (xide--read-row (format "File (%d changed)" (length paths)) (mapcar #'list paths) t
                           (or (get-text-property (point) 'xide-sbs-file) (car paths))))))
  (if (eq (xide-sbs--view (xide-sbs--files)) 'all)
      (let ((m (save-excursion
                 (goto-char (point-min))
                 (let (found)
                   (while (and (not found)
                               (setq found (text-property-search-forward 'xide-sbs-file path t)))
                     (unless (get-text-property (prop-match-beginning found) 'xide-sbs-filehead)
                       (setq found nil)))
                   found))))
        (when m (goto-char (prop-match-beginning m)) (recenter 3)))
    (xide-sbs-open path)))

(defun xide-sbs-mouse-pick (event)
  "Show the diff of the file clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (xide-sbs-visit))

(defun xide-sbs-visit ()
  "Show the diff of the listed file at point, or open the file at this line."
  (interactive)
  (let ((pick (get-text-property (point) 'xide-sbs-pick))
        (file (get-text-property (point) 'xide-sbs-file))
        (line (get-text-property (point) 'xide-sbs-line)))
    (cond (pick (xide-sbs-open pick))
          (file (xide-view-file (expand-file-name file xide-sbs--root) line))
          (t (user-error "No file on this line")))))

(defun xide-sbs-unified ()
  "Show this diff as a classic unified diff."
  (interactive)
  (xide-sbs--here)
  (let ((text xide-sbs--text) (root xide-sbs--root)
        (buf (get-buffer-create (concat (buffer-name) " (unified)"))))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer) (insert text))
      (diff-mode)
      (setq default-directory (file-name-as-directory root))
      (setq buffer-read-only t)
      (use-local-map (let ((m (make-sparse-keymap)))
                       (set-keymap-parent m diff-mode-map)
                       ;; back to the two sides
                       (define-key m (kbd "q") #'quit-window)
                       (define-key m (kbd "u") #'quit-window)
                       m)))
    (xide-float-show buf (with-current-buffer (current-buffer) xide-float--title))))

(defun xide-sbs-refresh ()
  "Fetch the diff again."
  (interactive)
  (xide-sbs--here)
  (if xide-sbs--refresh (funcall xide-sbs--refresh)
    (xide-sbs-render)))

(defun xide-sbs--tidy ()
  "Kill the diffs that were looked at longest ago, but for the last five.
Each takes one or two megabytes, and you look at many in a day."
  (dolist (b (nthcdr 5 (seq-filter (lambda (b) (string-prefix-p "*xide-diff: " (buffer-name b)))
                                   (buffer-list))))
    (unless (get-buffer-window b t) (kill-buffer b))))

(defun xide-view-diff (text title root &optional refresh review again)
  "Show unified diff TEXT side by side in the floating viewer.
TITLE names it, paths are relative to ROOT, REFRESH fetches it again.
REVIEW: see `xide-sbs--review'.  AGAIN: it is what REFRESH has fetched,
so you stay where you are in it."
  (let ((buf (get-buffer-create (format "*xide-diff: %s*" title))) files a r)
    (with-current-buffer buf
      (unless (derived-mode-p 'xide-sbs-mode) (xide-sbs-mode))
      (unless (or again (equal text xide-sbs--text)) ; another diff: start on its file list
        (setq xide-sbs--only nil xide-sbs--all nil))
      (setq xide-sbs--text text
            xide-sbs--root root
            xide-sbs--refresh refresh
            xide-sbs--review review
            xide-sbs--out nil
            default-directory (file-name-as-directory root)
            files (xide-sbs--files)
            a (apply #'+ (mapcar (lambda (f) (plist-get f :added)) files))
            r (apply #'+ (mapcar (lambda (f) (plist-get f :removed)) files)))
      (unless again
        (let ((inhibit-read-only t)) (erase-buffer))
        (goto-char (point-min))))
    (let ((win (xide-float-show
                buf
                (concat (xide-p "◈ DIFF // " 'magenta :weight 'bold)
                        (propertize (xide-p title 'fg :weight 'bold) 'xide-path t)
                        (xide-p (format "  %d file%s  " (length files) (if (= (length files) 1) "" "s"))
                                'dim)
                        (xide-p (format "+%d" a) 'lime :weight 'bold) " "
                        (xide-p (format "-%d" r) 'red :weight 'bold)))))
      (with-current-buffer buf
        (if (window-live-p win)
            (with-selected-window win
              (xide-sbs-render)
              (unless again (xide-sbs--start)))
          (xide-sbs-render)))
      (xide-sbs--tidy)
      win)))

(provide 'xide-float)
;;; xide-float.el ends here
