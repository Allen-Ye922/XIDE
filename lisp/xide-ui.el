;;; xide-ui.el --- Cyber TUI rendering engine for XIDE panels  -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs as a TUI graphics engine: neon palette, per-character color
;; gradients, sparklines, block meters, braille spinners, pulsing glyphs,
;; key "chips", fading rules and right-aligned columns via display
;; `space :align-to' (so layouts reflow with the window width).
;;
;; Panels get a dark backdrop through buffer-local face remapping, so the
;; console look is independent of your editing theme.  Animation runs on a
;; single timer, only while some agent is busy, and only re-renders
;; visible panels on idle time - typing never competes with it.

;;; Code:

(require 'xide-core)
(require 'face-remap)
(require 'svg)

(defconst xide-ui-palettes
  '((deep
     ;; Restrained deep space.  Backdrops make the layers instead of divider
     ;; lines: `gap' (the frame, near black), `base' (side panels), `bg'
     ;; (the console) and `float' (the composer and the selected card).  Accents are kept for
     ;; focus, titles, states and numbers that matter.
     ;; `base' sits a little under `bg': the side panels are a recessed dock,
     ;; the console the work surface
     (gap . "#060709") (base . "#0e1115") (bg . "#171b22") (float . "#20252e")
     (bg-alt . "#1b1f27") (bg-hi . "#272d38")
     (fg . "#d1d7e0") (dim . "#768390") (faint . "#4d5566")
     (blue . "#58a6ff") (cyan . "#39c5bb") (lime . "#3fb950")
     (amber . "#d29922") (violet . "#a371f7") (magenta . "#d26fb0")
     (red . "#f0626a") (rose . "#e5848f") (edge . "#2d333e"))
    (soft
     ;; Muted, low-glare: text about 8:1 against the backdrop instead of 13:1,
     ;; accents desaturated so color still separates things without glowing.
     (base . "#0f131c") (bg . "#161b26") (float . "#1f2636")
     (bg-alt . "#1b2130") (bg-hi . "#252d3f")
     (fg . "#aab3c5") (dim . "#69738a") (faint . "#343d51")
     (cyan . "#7db4c2") (magenta . "#c28fb5") (lime . "#9dbb84")
     (amber . "#d2ae79") (red . "#cf8389") (violet . "#a497cf")
     (blue . "#81a3d1") (rose . "#d29aa4") (edge . "#323b4e") (gap . "#10141c"))
    (neon
     (base . "#05080f") (bg . "#070b14") (float . "#111a2e")
     (bg-alt . "#0d1424") (bg-hi . "#14203a")
     (fg . "#c8d4f2") (dim . "#5a6a8e") (faint . "#28344f")
     (cyan . "#00e5ff") (magenta . "#ff2bd6") (lime . "#9dff3a")
     (amber . "#ffb300") (red . "#ff3b6b") (violet . "#9b7bff")
     (blue . "#3d9bff") (rose . "#ff6b8b") (edge . "#2a3556") (gap . "#03050b")))
  "Built-in color tones of the XIDE console.")

(defcustom xide-ui-tone 'deep
  "Color tone of XIDE: `deep' (layered deep space), `soft' (muted) or `neon'.
Use \\[xide-set-tone] to switch while XIDE runs."
  :group 'xide
  :type '(choice (const :tag "Deep" deep) (const :tag "Soft" soft) (const :tag "Neon" neon)))

(defcustom xide-ui-palette nil
  "Your own colors, overriding the tone's: an alist like ((fg . \"#b0b8c8\")).
Names: base bg float bg-alt bg-hi fg dim faint cyan magenta lime amber red
violet blue rose edge gap."
  :group 'xide
  :type '(alist :key-type symbol :value-type color))

(defvar-local xide-ui-layer 'base
  "Layer of the current XIDE buffer: `base' (side panels), `main' (chat).
Each layer has its own backdrop, a step lighter than the one below.
`dock' (the chat's input box) sits on the frame's own color, at the
chat's text size.")

(defvar-local xide-ui-focus-proxy nil
  "Buffer whose focus this one shares, or nil.
The chat's input box and its transcript are one panel: the focus of
either marks both.")

(defcustom xide-ui-mono-fonts '("Berkeley Mono" "JetBrains Mono" "Maple Mono"
                                "Cascadia Mono" "Cascadia Code" "Consolas")
  "Monospaced fonts for agent output, code and input, best first.
The first one installed is used in XIDE's buffers; when none is, they
keep your default font.  nil: always keep it."
  :group 'xide
  :type '(repeat string))

(defcustom xide-ui-sans-fonts '("Inter" "SF Pro Display" "SF Pro Text" "Helvetica Neue"
                                "Segoe UI" "Noto Sans" "DejaVu Sans")
  "Proportional fonts for titles, the status bar and key hints, best first.
Only in graphical frames.  nil: titles stay monospaced."
  :group 'xide
  :type '(repeat string))

(defcustom xide-ui-layer-heights '((base . 0.9) (hud . 0.86) (main . 1.0))
  "Text size of each layer relative to the chat (graphical frames only).
Side panels are a little smaller than the conversation, the status
bar smaller still."
  :group 'xide
  :type '(alist :key-type symbol :value-type number))

(defcustom xide-ui-padding 14
  "Pixels of padding at the left and right edges of XIDE's windows."
  :group 'xide
  :type 'integer)

(defcustom xide-ui-animate t
  "Animate spinners and pulses while agents are busy."
  :group 'xide
  :type 'boolean)

(defcustom xide-ui-frame-interval 0.12
  "Seconds between animation frames."
  :group 'xide
  :type 'number)

(defun xide-c (name)
  "Palette color NAME (a symbol) or NAME itself when it is a string."
  (if (stringp name) name
    (or (alist-get name xide-ui-palette)
        (alist-get name (alist-get xide-ui-tone xide-ui-palettes))
        (alist-get name (alist-get 'deep xide-ui-palettes))
        "#ffffff")))

;;;; Terminals that have few colors
;;
;; Over ssh Emacs knows of 256, even if your terminal has more, and inside
;; tmux often of 8.

(defun xide-ui--nearest-color (emacs rgb &optional frame)
  "The color of FRAME's terminal nearest to RGB, be it a gray.
EMACS, `tty-color-approximate' itself, takes no gray for a color with a
hint of another one: of the near-black backdrops it made navy blue, and
bright green where there are 8 colors."
  (let ((colors (tty-color-alist frame)))
    (or (if (<= (length colors) 16)
            (xide-ui--one-of-few emacs rgb frame)
          ;; the first 16 are not what Emacs thinks they are: they are your
          ;; terminal's own
          (xide-ui--nearest rgb (lambda (i) (> i 15)) colors))
        (funcall emacs rgb frame))))

(defun xide-ui--nearest (rgb ok colors)
  "The one of COLORS nearest to RGB whose index is OK, a function."
  (let ((r (ash (car rgb) -8)) (g (ash (cadr rgb) -8)) (b (ash (nth 2 rgb) -8))
        (best nil) (least most-positive-fixnum))
    (dolist (c colors)
      (when (and (cddr c) (funcall ok (cadr c)))
        (let* ((dr (- r (ash (nth 2 c) -8))) (dg (- g (ash (nth 3 c) -8))) (db (- b (ash (nth 4 c) -8)))
               (far (+ (* dr dr) (* dg dg) (* db db))))
          (when (< far least) (setq least far best c)))))
    best))

(defun xide-ui--one-of-few (emacs rgb frame)
  "The color for RGB on the terminal of FRAME, which has 8 or 16, or nil.
Backdrops, and the tints of cards, are black, gray text is a gray that
can be read on it, and for the others EMACS decides: of the pure color,
or the red of what went wrong would be magenta."
  (pcase-let* ((`(,r ,g ,b) (mapcar (lambda (v) (ash v -8)) rgb))
               (low (min r g b)) (high (max r g b)) (tint (- high low)))
    (cond
     ((= tint 0) nil)
     ((< high 76) (tty-color-by-index 0 frame))
     ;; the palette's own grays are a little blue
     ((< tint (cond ((<= r g b) (max 40 (/ high 4))) ((>= high 110) (max 30 (/ high 4))) (t 22)))
      (xide-ui--nearest rgb (lambda (i) (memq i '(7 8 15))) (tty-color-alist frame)))
     ((and (< high 110) (< tint 90)) (tty-color-by-index 0 frame))
     (t (let ((c (funcall emacs (mapcar (lambda (v) (- v (ash low 7))) rgb) frame)))
          ;; (and dark blue on black is hard to read)
          (if (eq (cadr c) 4) (tty-color-by-index 6 frame) c))))))

(defun xide-ui--on-color (color text &rest more)
  "Face of what is written in the dark TEXT on a solid COLOR, and MORE of it.
It is bold, but for a terminal with 8 or 16 colors: most of them show
bold black as gray, on a gray chip as nothing."
  `(:foreground ,(xide-c text) :background ,(xide-c color)
                :weight ,(if (<= (display-color-cells) 16) 'normal 'bold) ,@more))

(defcustom xide-show-all-keys nil
  "Non-nil: show every key hint under the fleet and the input box.
nil shows only the everyday ones; `?' in the fleet and \\[xide-toggle-key-hints]
in the input box switch."
  :group 'xide
  :type 'boolean)

(defun xide-flash (text &optional seconds)
  "Show TEXT in the echo area and clear it after SECONDS (default 1.5).
For short feedback that should not stay at the bottom of the screen."
  (message "%s" text)
  (run-with-timer (or seconds 1.5) nil
                  (lambda () (when (equal (current-message) text) (message nil)))))

(defvar xide-ui-mute nil
  "When a number, text drawn with `xide-p' is faded that much into the backdrop.
Bound while drawing what should not draw the eye, like the cards of the
agents that are not selected.")

(defun xide-p (str color &rest props)
  "STR with foreground COLOR and extra face PROPS (e.g. :weight bold)."
  (propertize str 'face `(:foreground ,(if xide-ui-mute
                                            (xide-mix color (xide-ui-layer-bg) xide-ui-mute)
                                          (xide-c color))
                                      ,@props)))

;;;; Status colors
;;
;; Few loud colors, each with one meaning: amber is "needs you" (waiting,
;; approvals), red is "broke" (errors, failures), a quiet teal is "fine"
;; (done, passed, SYS OK).  Work in progress is a muted blue, idle is grey;
;; the rest of the text is the palette's greys.

(defun xide-sem (what)
  "Color for WHAT: `attn' (needs you), `err', `ok', `busy' or `idle'."
  (pcase what
    ('attn (xide-c 'amber))
    ('err (xide-c 'red))
    ('ok (xide-mix 'cyan 'dim 0.3))
    ('busy (xide-mix 'blue 'dim 0.35))
    (_ (xide-c 'dim))))

(defun xide-chip (label fg bg &rest props)
  "LABEL as a solid chip with FG on BG."
  (propertize (concat " " label " ") 'face (apply #'xide-ui--on-color bg fg props)))

(defun xide-key (key label)
  "Key hint: KEY cap followed by a dim LABEL."
  (concat (propertize key 'face (xide-ui--on-color 'dim 'bg)) (xide-p (concat " " label) 'dim)))

(defun xide-keys (gap &rest pairs)
  "Key hints from PAIRS (KEY LABEL KEY LABEL ...), GAP apart, for a panel.
They take as many rows as its window needs."
  (xide-ui--rows (1- (xide-ui-width)) gap " "
                 (cl-loop for (key label) on pairs by #'cddr collect (xide-key key label))))

(defun xide-ui--rows (width gap indent items)
  "ITEMS, strings GAP apart, in rows of at most WIDTH columns.
Rows after the first start with INDENT; newlines join them."
  (let (rows row)
    (dolist (item items)
      (if (and row (> (+ (xide-ui-text-cols row) (length gap) (xide-ui-text-cols item)) width))
          (setq rows (cons row rows) row item)
        (setq row (if row (concat row gap item) item))))
    (string-join (nreverse (if row (cons row rows) rows)) (concat "\n" indent))))

(defun xide-ui-layer-bg ()
  "Backdrop color of the current buffer's layer (see `xide-ui-layer')."
  (xide-c (pcase xide-ui-layer ('main 'bg) ('float 'float) ((or 'hud 'dock) 'gap) (_ 'base))))

(defun xide-ui-title-bg ()
  "Backdrop of the title strip of the current buffer's panel."
  (xide-mix (xide-ui-layer-bg) 'float (if (eq xide-ui-layer 'main) 0.45 0.55)))

(defun xide-pill (label color &optional solid)
  "LABEL as a soft pill: COLOR text on a tint of COLOR, with a thin rim.
SOLID fills it with COLOR instead, for the few labels that must shout.
The rim is drawn inside the cells, so a pill is as wide as its text."
  (let* ((c (xide-c color))
         (bg (if solid c (xide-mix (xide-ui-layer-bg) c 0.13)))
         (rim (if solid c (xide-mix (xide-ui-layer-bg) c 0.3))))
    (propertize (concat " " label " ")
                'face (if solid
                          (xide-ui--on-color c (xide-ui-layer-bg) :box `(:line-width (-1 . -1) :color ,rim))
                        `(:foreground ,c :background ,bg :weight bold
                                      :box (:line-width (-1 . -1) :color ,rim))))))

(defun xide-tag (label color)
  "LABEL as quiet context: grey text with a hint of COLOR, no backdrop.
For settings shown next to a status pill: only the pills are filled, so
the status keeps the eye and the context reads as plain text."
  (propertize label 'face `(:foreground ,(xide-mix 'dim color 0.3))))

(defvar xide-ui--metrics nil
  "While a panel or a title bar is drawn: font sizes measured so far.
\(t . ALIST), ALIST mapping a buffer to (COLUMN-PX . LINE-PX); nil when
nothing is being drawn.  `default-font-width' and `default-font-height'
resolve the buffer's face remapping on every call, and a panel needs
them hundreds of times: see `xide-ui-with-metrics'.")

(defmacro xide-ui-with-metrics (&rest body)
  "Run BODY measuring each buffer's font only once."
  (declare (indent 0) (debug t))
  `(let ((xide-ui--metrics (or xide-ui--metrics (list t)))) ,@body))

(defun xide-ui--metrics ()
  "(COLUMN-PX . LINE-PX) of the current buffer's text, cached while drawing."
  (or (cdr (assq (current-buffer) (cdr xide-ui--metrics)))
      (let ((m (cons (max 1 (default-font-width)) (default-font-height))))
        (when xide-ui--metrics
          (push (cons (current-buffer) m) (cdr xide-ui--metrics)))
        m)))

(defun xide-ui--line-px ()
  "Height of one line of the current buffer's text, in pixels."
  (cdr (xide-ui--metrics)))

(defun xide-ui--col-px ()
  "Width of one column of the current buffer's text, in pixels, or nil.
Accounts for text scaling, so columns match what is drawn; nil on a
terminal, where a column is a column."
  (and (display-graphic-p) (car (xide-ui--metrics))))

(defun xide-align (col &optional from-right)
  "Whitespace stretching to column COL (from the right edge when FROM-RIGHT).
Columns are of the current buffer's text: when it is zoomed in, so is COL.
On a terminal `right' is past the line between two windows, and the last
column is for Emacs's `$'."
  (let* ((px (xide-ui--col-px))
         (to (cond (px (list (* col px)))
                   ((and from-right (> col 0)) (1+ col))
                   (t col))))
    (propertize " " 'display `(space :align-to ,(if from-right `(- right ,to) to)))))

;;;; Color math

(defun xide-ui--rgb (hex)
  (list (string-to-number (substring hex 1 3) 16)
        (string-to-number (substring hex 3 5) 16)
        (string-to-number (substring hex 5 7) 16)))

(defvar xide-ui--mixes (make-hash-table :test #'equal :size 512)
  "Colors `xide-mix' has blended: (A B F) -> \"#rrggbb\".")

(defun xide-mix (a b f)
  "Blend colors A and B by fraction F (0 = A, 1 = B).
Blends are remembered (by the colors they start from, so a new palette
gets new ones): every frame of a panel asks for the same few hundred.
A blend with a color that moves (`xide-pulse') moves with it."
  (let ((ra (xide-color-recipe a)) (rb (xide-color-recipe b)))
    (if (or ra rb)
        (xide-animated-color (list #'xide-ui--mix-now (or ra a) (or rb b) f))
      (xide-ui--mix a b f))))

(defun xide-ui--mix-now (a b f)
  "`xide-mix' of A and B, either of which may be a recipe, at this frame."
  (xide-ui--mix (if (consp a) (apply (car a) (cdr a)) a)
                (if (consp b) (apply (car b) (cdr b)) b)
                f))

(defun xide-ui--mix (a b f)
  "Blend of fixed colors A and B by F (see `xide-mix')."
  (let* ((ca (xide-c a)) (cb (xide-c b))
         (key (list ca cb f)))
    (or (gethash key xide-ui--mixes)
        (let ((f (max 0.0 (min 1.0 f))))
          (when (> (hash-table-count xide-ui--mixes) 4000)
            (clrhash xide-ui--mixes))
          (puthash key
                   (apply #'format "#%02x%02x%02x"
                          (cl-mapcar (lambda (x y) (round (+ x (* f (- y x)))))
                                     (xide-ui--rgb ca) (xide-ui--rgb cb)))
                   xide-ui--mixes)))))

(defun xide-grad (str from to &rest props)
  "STR with a per-character gradient FROM -> TO plus face PROPS."
  (let* ((n (length str)) (out (copy-sequence str)))
    (dotimes (i n)
      (put-text-property i (1+ i) 'face
                         `(:foreground ,(xide-mix from to (if (> n 1) (/ (float i) (1- n)) 0))
                                       ,@props)
                         out))
    out))

;;;; Projects

(defconst xide-project-hues '(blue violet cyan rose lime)
  "Palette colors that mark the open projects, in the order they were opened.")

(defun xide-project-color (root)
  "Color marking project ROOT: a muted hue, so it never reads as a state."
  (let ((i (or (cl-position root xide-projects :test #'equal)
               (abs (sxhash-equal root)))))
    (xide-mix (nth (mod i (length xide-project-hues)) xide-project-hues) 'dim 0.25)))

(defun xide-project-mark (root)
  "The small square in project ROOT's color."
  (propertize "■" 'face `(:foreground ,(xide-project-color root))))

;;;; Widgets

(defun xide-ui-cols (&optional window)
  "Columns of the current buffer's text that fit in WINDOW's body, or nil.
WINDOW defaults to the window showing the buffer.  Zoomed-in text is
wider, so fewer columns fit."
  (let ((w (or window (get-buffer-window (current-buffer) t))))
    (when (window-live-p w)
      (let ((px (xide-ui--col-px)))
        (if px (/ (window-body-width w t) px) (window-body-width w))))))

(defun xide-ui-width ()
  "Usable width of the window showing the current buffer, in its own columns."
  (max 20 (1- (or (xide-ui-cols) 40))))

(defun xide-rule (width color &optional char)
  "A neon rule WIDTH long fading from COLOR into the background."
  (if (< width 2) ""
    (concat (xide-grad (make-string (1- width) (or char ?━)) color 'faint)
            (xide-p "╸" 'faint))))

(defun xide-section (title color &optional extra)
  "Insert a section header TITLE in COLOR with optional EXTRA text."
  (let* ((head (concat (xide-p " ◈ " color :weight 'bold)
                       (xide-p title color :weight 'bold)
                       (if extra (concat " " (xide-p extra 'dim)) "")
                       " "))
         (w (- (xide-ui-width) (string-width head))))
    (insert "\n" head (xide-rule (max 3 w) color) "\n")))

(defconst xide-ui--spark-chars "▁▂▃▄▅▆▇█")

(defun xide-spark (values &optional from to)
  "Sparkline for VALUES, colored from FROM (low) to TO (high)."
  (if (null values) ""
    (let ((mx (max 1 (apply #'max values))) (out ""))
      (dolist (v values out)
        (let* ((f (/ (float (or v 0)) mx))
               (i (min 7 (floor (* f 7.99)))))
          (setq out (concat out (xide-p (string (aref xide-ui--spark-chars (if (> v 0) i 0)))
                                        (if (> v 0) (xide-mix (or from 'violet) (or to 'cyan) f)
                                          'faint)))))))))

(defun xide-meter (frac width &optional color)
  "Block meter ▰▱ for FRAC (0..1) WIDTH long."
  (let* ((frac (max 0.0 (min 1.0 frac)))
         (n (round (* frac width)))
         (col (or color (cond ((> frac 0.9) 'red) ((> frac 0.7) 'amber) (t 'lime)))))
    (concat (xide-grad (make-string n ?▰) 'cyan col)
            (xide-p (make-string (- width n) ?▱) 'faint))))

(defun xide-diffbar (added removed width)
  "Bar of WIDTH cells showing ADDED vs REMOVED lines."
  (let* ((a (or added 0)) (r (or removed 0)) (tot (+ a r)))
    (if (= tot 0) (xide-p (make-string width ?·) 'faint)
      (let* ((cells (min width tot))
             (na (round (* cells (/ (float a) tot))))
             (na (cond ((and (> a 0) (= na 0)) 1)
                       ((and (> r 0) (= na cells)) (1- cells))
                       (t na)))
             (nr (- cells na)))
        (concat (xide-p (make-string na ?▮) 'lime)
                (xide-p (make-string nr ?▮) 'red)
                (xide-p (make-string (- width na nr) ?▯) 'faint))))))

(defun xide-hover ()
  "A fresh `mouse-face' value for one clickable item.
Emacs highlights the whole run of adjacent text whose `mouse-face' is
`eq', so items that touch (cards, file rows) each need their own value,
or hovering one lights up all of them."
  (list :background (xide-c 'bg-hi)))

;;;; Cockpit widgets

(defun xide-hint (key label)
  "Cockpit key hint: KEY on a small key cap, then LABEL in the title font."
  (let ((bg (xide-ui-layer-bg)))
    (concat (propertize (concat " " key " ")
                        'face `(:foreground ,(xide-mix 'dim 'fg 0.45)
                                            :background ,(xide-mix bg 'faint 0.32)
                                            :box (:line-width (-1 . -1)
                                                              :color ,(xide-mix bg 'faint 0.6))))
            " " (xide-sans label :foreground (xide-mix 'faint 'dim 0.6)))))

(defun xide-hints (&rest pairs)
  "A line of cockpit key hints from PAIRS (KEY LABEL KEY LABEL ...)."
  (let (out)
    (while pairs
      (push (xide-hint (pop pairs) (pop pairs)) out))
    (string-join (nreverse out) "  ")))

(defvar xide-ui-zoom)                   ; further down, with the buffer chrome

(defvar xide-ui--text-cols (make-hash-table :test #'equal)
  "Widths `xide-ui-text-cols' measured: by text, faces and zoom.
Kept small: a key holds its text's properties, and live data is what
each garbage collection walks through.")

(defun xide-ui-text-cols (str &optional exact)
  "Columns STR takes as drawn: text in the title font is measured in pixels.
Measuring lays the text out in a buffer of its own: the result is kept,
panels ask for the same labels each time they are drawn.  With EXACT,
part of a column counts as that part, not as a whole one."
  (if (and (xide-ui--font xide-ui-sans-fonts) (fboundp 'string-pixel-width))
      (let* ((key (list (substring-no-properties str) (object-intervals str)
                        xide-ui-zoom (frame-char-width) xide-ui-generation))
             (cols (or (gethash key xide-ui--text-cols)
                       (progn
                         (when (> (hash-table-count xide-ui--text-cols) 128) (clrhash xide-ui--text-cols))
                         (puthash key (/ (string-pixel-width str) (float (max 1 (string-pixel-width " "))))
                                  xide-ui--text-cols)))))
        (if exact cols (ceiling cols)))
    (string-width str)))

(defun xide-hints-fill (width indent &rest pairs)
  "Key hints from PAIRS packed into lines at most WIDTH columns wide.
Lines after the first start with INDENT; they are joined by newlines."
  (xide-ui--rows width "  " indent
                 (cl-loop for (key label) on pairs by #'cddr collect (xide-hint key label))))

(defun xide-bar (frac cells &optional color)
  "Segment bar ▮▯ of CELLS for FRAC (0..1) in COLOR."
  (let* ((frac (max 0.0 (min 1.0 (or frac 0))))
         ;; a sliver shows as one segment, but not one that reads as 0%
         (n (if (>= frac 0.005) (max 1 (round (* frac cells))) 0)))
    (concat (xide-p (make-string n ?▮) (or color 'cyan))
            (xide-p (make-string (- cells n) ?▯) 'faint))))

(defun xide-badge (label color)
  "LABEL as a status badge of COLOR, like ✔ DONE: COLOR text on a tint of
COLOR, with no rim - the card around it is the only frame."
  (let ((c (xide-c color)))
    (propertize (concat " " label " ")
                'face `(:foreground ,c :background ,(xide-mix (xide-ui-layer-bg) c 0.13)
                                    :weight bold))))

(defvar xide-ui-box-fill nil
  "When non-nil, the backdrop color inside the cards being drawn.")

(defun xide-ui--fill (str)
  "STR on `xide-ui-box-fill', when that is set (behind its own colors)."
  (if (not xide-ui-box-fill) str
    (let ((s (copy-sequence str)))
      (add-face-text-property 0 (length s) `(:background ,(xide-c xide-ui-box-fill)) t s)
      s)))

(defvar xide-ui--card-images (make-hash-table :test #'equal)
  "Cache of the images that draw card borders: key -> image.")

(defun xide-ui-cards-p ()
  "Non-nil when cards get drawn borders: rounded, exactly around their fill.
In a graphical frame with SVG; elsewhere they are box-drawing characters,
which sit in the middle of their cells."
  (and (display-graphic-p) (image-type-available-p 'svg) (xide-ui--col-px) t))

(defun xide-ui--card-image (kind cols border fill)
  "Image of a card's border piece KIND, COLS columns wide, one line high.
KIND is `top' or `bottom' (an edge with its two rounded corners), or
`left' or `right' (one cell of a side).  The line is in color BORDER and
runs down the middle of the outer cells, like a box-drawing character;
inside it the card is FILL (nil: none); outside it the image is
transparent, so the panel's own backdrop shows."
  (let* ((cw (xide-ui--col-px))
         (h (xide-ui--line-px))
         (w (* cols cw))
         (bc (xide-c border))
         (fc (if fill (xide-c fill) "none"))
         (key (list kind w cw h bc fc)))
    (when (> (hash-table-count xide-ui--card-images) 2000)
      (clrhash xide-ui--card-images))
    (or (gethash key xide-ui--card-images)
        (puthash
         key
         (let* ((svg (svg-create w h))
                (xl (+ (/ cw 2) 0.5))            ; the left line, mid-cell
                (xr (+ (- w cw) (/ cw 2) 0.5))   ; the right one
                (ym (+ (/ h 2) 0.5))
                (r (min 7 (/ h 2.0))))
           (pcase kind
             ('top (svg-rectangle svg xl ym (- xr xl) (* 2 h) :rx r :ry r
                                  :fill fc :stroke bc :stroke-width 1))
             ('bottom (svg-rectangle svg xl (- ym (* 2 h)) (- xr xl) (* 2 h) :rx r :ry r
                                     :fill fc :stroke bc :stroke-width 1))
             ('left (svg-rectangle svg xl 0 (- w xl) h :fill fc)
                    (svg-line svg xl 0 xl h :stroke bc :stroke-width 1))
             ('right (svg-rectangle svg 0 0 (- w (- cw xl)) h :fill fc)
                     (svg-line svg (- w (- cw xl)) 0 (- w (- cw xl)) h :stroke bc :stroke-width 1)))
           (svg-image svg :ascent 'center :scale 1))
         xide-ui--card-images))))

(defun xide-ui--card-piece (kind cols border text)
  "TEXT drawn as the card border piece KIND (see `xide-ui--card-image')."
  (propertize text 'display (xide-ui--card-image kind cols border xide-ui-box-fill)))

(defun xide-box-edge (width color top &optional lead corner)
  "Top (TOP non-nil) or bottom edge of a rounded card WIDTH columns wide.
LEAD (default one space) goes before the card, to indent it.  CORNER
replaces the left corner character (on a terminal)."
  (let* ((lead (or lead " "))
         (cols (- width (string-width lead))))
    (concat lead
            (if (xide-ui-cards-p)
                (xide-ui--card-piece (if top 'top 'bottom) cols color (make-string (max 2 cols) ?─))
              (xide-ui--fill
               (xide-p (concat (or corner (if top "╭" "╰"))
                               (make-string (max 0 (- cols 2)) ?─)
                               (if top "╮" "╯"))
                       color)))
            "\n")))

(defun xide-box-line (width color content &optional right lead left)
  "One card row WIDTH wide: borders in COLOR around CONTENT.
RIGHT, if given, is aligned against the right border.  LEAD as in
`xide-box-edge'; LEFT replaces the left border character (on a terminal)."
  (let* ((lead (or lead " "))
         (gfx (xide-ui-cards-p))
         ;; two columns of air inside each border
         (body (concat
                "  "
                ;; never past the right border: zoomed-in text needs more room
                (let ((room (- width (string-width lead) 5
                               (if right (1+ (string-width right)) 1))))
                  (if (> (string-width content) room)
                      (truncate-string-to-width content (max 1 room) nil nil "…")
                    content))
                (if right
                    (concat (xide-align (- width 3 (string-width right))) right)
                  "")
                (xide-align (1- width)))))
    (concat lead
            (if gfx
                (concat (xide-ui--card-piece 'left 1 color "│")
                        (xide-ui--fill body)
                        (xide-ui--card-piece 'right 1 color "│"))
              (xide-ui--fill (concat (xide-p (or left "│") color) body (xide-p "│" color))))
            "\n")))

;;;; Animation

(defvar xide-ui--frame 0 "Animation frame counter.")
(defconst xide-ui--spinner ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

(defun xide-spinner (&optional color)
  "Current spinner glyph in COLOR."
  (xide-p (xide-spinner-char) (or color 'amber) :weight 'bold))

(defun xide-spinner-char ()
  "Current spinner glyph, marked so `xide-ui-respin' can turn it in place."
  (propertize (aref xide-ui--spinner (% xide-ui--frame (length xide-ui--spinner)))
              'xide-spin t))

(defun xide-ui-respin (buffer)
  "Turn every spinner glyph of BUFFER to the current frame, in place.
Far cheaper than drawing the panel again: one character each, the rest
of the buffer (and its redisplay) untouched."
  (with-current-buffer buffer
    (let ((inhibit-read-only t)
          (buffer-undo-list t)
          (inhibit-modification-hooks t)
          (ch (aref xide-ui--spinner (% xide-ui--frame (length xide-ui--spinner))))
          (pos (point-min)))
      (save-excursion
        (while (setq pos (text-property-any pos (point-max) 'xide-spin t))
          (let ((props (text-properties-at pos)))
            (goto-char pos)
            (unless (equal (char-to-string (char-after)) ch)
              (delete-char 1)
              (insert (apply #'propertize ch props)))
            (setq pos (1+ pos))))))))

(defun xide-pulse (a b &optional period)
  "Color oscillating between A and B every PERIOD frames.
It carries how to make it again: a panel drawn with it is recolored
in place each frame (`xide-reanimate'), not drawn again."
  (xide-animated-color (list #'xide-ui--pulse-now a b (or period 16))))

(defun xide-ui--pulse-now (a b p)
  "The color between A and B of a pulse of P frames, at this frame."
  (let* ((x (/ (float (% xide-ui--frame p)) p))
         (f (- 1 (abs (- (* 2 x) 1)))))
    (xide-mix a b f)))

(defun xide-blink-p (&optional period)
  "Non-nil during the \"on\" half of a hard blink of PERIOD frames."
  (let ((p (or period 8)))
    (< (% xide-ui--frame p) (/ p 2))))

(defvar xide-ui--timer nil)
(defvar xide-ui-busy-function #'ignore
  "Function returning non-nil while something should animate.")
(defvar xide-ui-animate-hook nil
  "Functions run on every animation frame while busy.")

(defcustom xide-ui-animate-pause 0.3
  "Animation skips its frames until you stop typing for this many seconds.
So a keystroke never waits for a panel being redrawn."
  :group 'xide
  :type 'number)

(defcustom xide-ui-frame-interval-away 0.25
  "Seconds between animation frames while you work in another program.
What agents write and do is drawn with them, so half as often as when
you are here (`xide-ui-frame-interval').  nil: no difference."
  :group 'xide
  :type '(choice (const :tag "As when you are here" nil) number))

(defun xide-ui-away-p ()
  "Non-nil while another program has the keyboard.
Not every window system tells who has it: keys and clicks here say so too."
  (and (> (float-time (or (current-idle-time) 0)) 5)
       (not (if (display-graphic-p)
                (seq-some (lambda (f) (and (display-graphic-p f) (frame-focus-state f)))
                          (frame-list))
              (frame-focus-state)))))

(defun xide-ui--interval ()
  "Seconds between two animation frames, as things are now."
  (if (and xide-ui-frame-interval-away (xide-ui-away-p))
      (max xide-ui-frame-interval xide-ui-frame-interval-away)
    xide-ui-frame-interval))

(defun xide-ui--tick ()
  "One frame: spinners turn, pulses move, and what agents did is drawn.
Title bars move with every frame.  A window whose text changes is laid
out whole again, so the panels and the chat take turns."
  (let ((start (float-time)) (idle (current-idle-time)) (timer xide-ui--timer))
    (unwind-protect
        (cond ((not (and xide-ui-animate (funcall xide-ui-busy-function)))
               ;; nothing moves: do not wake the computer eight times a second
               (xide-ui-stop))
              ((or (null idle) (>= (float-time idle) xide-ui-animate-pause))
               (setq xide-ui--frame (1+ xide-ui--frame))
               (xide--flush-mode-lines)
               (run-hooks 'xide-ui-animate-hook)
               (when (and (xide-ui-panels-turn-p) (or xide--flush-timer xide--later-timer))
                 (xide--flush-panels))))
      ;; (it may have been stopped meanwhile)
      (when (and timer (eq timer xide-ui--timer))
        (xide-ui--next (- (float-time) start))))))

(defun xide-ui--next (took)
  "Have the next frame come, after one that TOOK so many seconds to draw.
Frames get a third of the time at most, so they are fewer on a slow
computer.  Each has a timer of its own: one that repeats would always be
due where a frame takes longer than `xide-ui-frame-interval', and Emacs
would do nothing else any more, nor hear a key."
  (let ((took (max 0 (min took 1))))    ; (the computer may have slept, or its clock been set)
    (when xide-ui--timer (cancel-timer xide-ui--timer))
    (setq xide-clock (max (xide-ui--interval) (* 3 took))
          xide-ui--timer (run-with-timer (- xide-clock took) nil #'xide-ui--tick))))

(defun xide-ui-panels-turn-p ()
  "Non-nil in the frames that move the panels, nil in those for the chats."
  (zerop (% xide-ui--frame 2)))

(defun xide-ui-start ()
  "Start the animation clock, which stands while nothing is busy."
  (unless (xide-timer-on-p xide-ui--timer (or xide-clock 0)) (xide-ui--next 0)))

(defun xide-ui-stop ()
  "Stop the animation clock."
  (when xide-ui--timer (cancel-timer xide-ui--timer))
  (setq xide-ui--timer nil xide-clock nil))

;;;; Buffer chrome

(defvar xide-ui-zoom 0
  "Text scale of every XIDE buffer, in `text-scale-mode' steps.")
(defvar xide-ui-zoom-hook nil "Run after XIDE's zoom changed: re-layout.")
(defvar xide-ui--zoom-syncing nil "Non-nil while the zoom is being spread.")
(defvar-local xide-ui--header-zoom nil "Remapping that scales this buffer's header line.")

(defvar-local xide-ui--remaps nil "Face remappings made by `xide-ui-setup-buffer'.")
(defvar-local xide-ui--gui nil "Non-nil when those are for a graphical frame.")
(defvar-local xide-ui--focus-remap nil
  "Face remapping that tints this buffer while it has the focus.")

(defvar xide-ui--fonts (make-hash-table :test #'equal)
  "Cache: list of font names -> the first one installed, or `none'.")

(defun xide-ui--font (names)
  "First installed font family of NAMES, or nil (graphical frames only)."
  (when (and names (display-graphic-p))
    (let ((hit (gethash names xide-ui--fonts)))
      (unless hit
        (setq hit (or (seq-find (lambda (f) (find-font (font-spec :family f))) names) 'none))
        (puthash names hit xide-ui--fonts))
      (and (stringp hit) hit))))

(defun xide-sans (str &rest props)
  "STR in XIDE's proportional title font, with face PROPS on top.
On a terminal, or with no such font installed, it keeps the default font."
  (let ((fam (xide-ui--font xide-ui-sans-fonts)))
    (if (and fam (not props)) (propertize str 'face `(:family ,fam))
      (let ((s (copy-sequence str)))
        (when fam (add-face-text-property 0 (length s) `(:family ,fam) t s))
        (when props (add-face-text-property 0 (length s) props nil s))
        s))))

(defun xide-ui-recolor-buffer ()
  "(Re)apply the console backdrop of the current buffer from the palette."
  (mapc #'face-remap-remove-relative xide-ui--remaps)
  (let* ((bg (xide-ui-layer-bg))
         (gui (display-graphic-p))
         (mono (xide-ui--font xide-ui-mono-fonts))
         (height (and gui (alist-get (if (eq xide-ui-layer 'dock) 'main xide-ui-layer)
                                     xide-ui-layer-heights))))
    (setq xide-ui--gui gui)
    (setq xide-ui--remaps
          (list
           (apply #'face-remap-add-relative 'default :background bg :foreground (xide-c 'fg)
                  (append (and mono (list :family mono))
                          (and height (/= height 1.0) (list :height height))))
           (face-remap-add-relative 'fringe :background bg)
           (apply #'face-remap-add-relative 'header-line
                  :background (xide-ui-title-bg) :foreground (xide-c 'fg)
                                    ;; a clean 1-pixel dark line between the title
                                    ;; bar and the panel's body (on its last row)
                                    :underline (and gui `(:color ,(xide-c 'gap) :position t))
                                    :overline nil :inherit nil
                                    (append (and height (/= height 1.0) (list :height height))
                                    ;; a little air above and below the title
                                    (list :box (and gui (not (xide-ui-rounded-p))
                                                    `(:line-width (1 . 6)
                                                                      :color ,(xide-ui-title-bg))))))
           ;; by its own name: Emacs 29 does not always see that the face it
           ;; inherits from, `mode-line', is another one here
           (face-remap-add-relative 'mode-line-active :background (xide-c 'bg-alt)
                                    :foreground (xide-c 'dim) :box nil)
           (face-remap-add-relative 'mode-line-inactive :background bg
                                    :foreground (xide-c 'faint) :box nil)
           (face-remap-add-relative 'hl-line :background (xide-c 'bg-hi))
           (face-remap-add-relative 'highlight :background (xide-c 'bg-hi)
                                    :foreground (xide-c 'blue))))
    ;; the base remaps above now come first: put the focus tint back on top
    (when xide-ui--focus-remap
      (setq xide-ui--focus-remap nil)
      (xide-ui--apply-focus t))))

;;;; Rounded panels
;;
;; Windows have square corners, so a cockpit panel gets its rounded ones
;; drawn: small SVG images in the frame's color at the ends of its title
;; strip (top corners) and of a thin strip under it (bottom corners).

(defcustom xide-ui-corner-radius 10
  "Radius in pixels of the cockpit panels' corners; 0 keeps them square.
Only in graphical frames that can show SVG images."
  :group 'xide
  :type 'integer)

(defvar xide-ui-show-focus)

(defvar xide-ui--corners (make-hash-table :test #'equal)
  "Cache: (KIND W H INNER OUTER) -> corner image.")

(defun xide-ui-can-round-p ()
  "Non-nil when rounded corners can be drawn here (a graphical frame)."
  (and (> xide-ui-corner-radius 0) (display-graphic-p) (image-type-available-p 'svg)))

(defun xide-ui-rounded-p ()
  "Non-nil when the current buffer's panel gets rounded corners."
  (and (xide-cockpit-p) (memq xide-ui-layer '(base main)) (xide-ui-can-round-p)))

(defun xide-ui--corner (kind h inner outer)
  "Corner KIND (tl tr bl br) H pixels high: INNER rounded into OUTER."
  (let* ((w xide-ui-corner-radius)
         (key (list kind w h inner outer)))
    (or (gethash key xide-ui--corners)
        (puthash key
                 (let ((svg (svg-create w h))
                       (x (if (memq kind '(tl bl)) 0 (- (* 2 w))))
                       (y (if (memq kind '(tl tr)) 0 (- h (* 3 h)))))
                   (svg-rectangle svg 0 0 w h :fill outer)
                   (svg-rectangle svg x y (* 3 w) (* 3 h) :rx w :ry w :fill inner)
                   (svg-image svg :ascent 'center :scale 1))
                 xide-ui--corners))))

(defun xide-ui--band (top w inner outer)
  "A strip W pixels wide, one corner radius high, of a card's TOP or bottom edge:
INNER with both ends rounded into OUTER."
  (let* ((r xide-ui-corner-radius)
         (key (list (if top 'band-top 'band-bottom) w r inner outer)))
    (or (gethash key xide-ui--corners)
        (puthash key
                 (let ((svg (svg-create w r)))
                   (svg-rectangle svg 0 0 w r :fill outer)
                   (svg-rectangle svg 0 (if top 0 (- (* 2 r))) w (* 3 r) :rx r :ry r :fill inner)
                   (svg-image svg :ascent 'center :scale 1))
                 xide-ui--corners))))

(defun xide-ui--corner-pair (left right h inner)
  "Strings that put corners LEFT and RIGHT, H high, at a strip's two ends.
The right one is aligned against the window's edge, past the fringe."
  (let* ((outer (xide-c 'gap))
         (win (get-buffer-window (current-buffer) t))
         (rf (or (and win (cadr (window-fringes win))) 0)))
    (cons (propertize " " 'display (xide-ui--corner left h inner outer))
          (concat (propertize " " 'display
                              `(space :align-to (+ right (,(- rf xide-ui-corner-radius)))))
                  (propertize " " 'display (xide-ui--corner right h inner outer))))))

(defun xide-ui-title-height ()
  "Pixel height of a panel's title strip."
  (+ (xide-ui--line-px) 12))

(defun xide-ui-round-title (bar bg)
  "Title strip BAR (backdrop BG) with rounded top corners, when they apply."
  (if (not (xide-ui-rounded-p)) bar
    (let ((c (xide-ui--corner-pair 'tl 'tr (xide-ui-title-height) bg)))
      (concat (car c) bar (cdr c)))))

(defun xide-ui-has-focus-p ()
  "Non-nil when the current buffer has the keyboard and shows it."
  (and xide-ui-show-focus (eq (xide-ui--focus-key (current-buffer)) (xide-ui--focused-buffer))))

(defun xide-ui-focus-bg ()
  "Backdrop of the current buffer while it has the focus: a shade lighter."
  (xide-mix (xide-ui-layer-bg) 'float 0.35))

(defun xide-ui-body-bg ()
  "Backdrop of the current buffer's body, focus tint included."
  (if (xide-ui-has-focus-p) (xide-ui-focus-bg) (xide-ui-layer-bg)))

(defun xide-ui-strip-height ()
  "Font height (a `:height') of a line that holds images of one corner radius.
As tall as they are, not less: Emacs sets aside room for a window full of
the smallest letters in use.  A font one pixel high costs some 75 MB in a
window of 1600x1000 pixels, and the time to clear it."
  (max 0.3 (min 0.6 (/ (* 0.9 xide-ui-corner-radius) (max 1 (xide-ui--line-px))))))

(defvar-local xide-ui--strip-cache nil "(KEY . STRING): this buffer's last bottom strip.")

(defun xide-ui-bottom-strip ()
  "The strip under a rounded panel: its two bottom corners.
Kept while nothing it is drawn from changed: it is a mode line, asked
for at each redisplay of its window."
  (if (not (xide-ui-rounded-p)) ""
    (let* ((bg (xide-ui-body-bg))
           (key (cons bg (xide-ui-title-key))))
      (if (equal key (car xide-ui--strip-cache)) (cdr xide-ui--strip-cache)
        (let* ((c (xide-ui--corner-pair 'bl 'br xide-ui-corner-radius bg))
               (s (propertize (concat (car c) (cdr c))
                              'face `(:background ,bg :height ,(xide-ui-strip-height)))))
          (setq xide-ui--strip-cache (cons key s))
          s)))))

(defun xide-ui-mode-line ()
  "`mode-line-format' of an XIDE panel: the bottom of a rounded card, or none."
  (and (> xide-ui-corner-radius 0) (display-graphic-p) (xide-cockpit-p)
       '(:eval (xide-ui-bottom-strip))))

;;;; Focus: which panel has the keyboard

(defcustom xide-ui-show-focus t
  "When non-nil, mark the panel that has the keyboard focus.
Its title bar gets a FOCUS label on a tinted bar and its backdrop
turns a shade lighter, so you always see where your keys go."
  :group 'xide
  :type 'boolean)

(defvar xide-ui-focus-change-hook nil
  "Run after the focus tint moved to another buffer.")

(defun xide-ui-focused-p ()
  "Non-nil when the header or mode line being drawn is the focused window's."
  (and xide-ui-show-focus
       (or (mode-line-window-selected-p)
           ;; the keyboard is in a buffer standing in for this one (its input
           ;; box); while a line is drawn, the window that really has the
           ;; keyboard is the "old" selected one
           (let* ((w (or (minibuffer-selected-window) (old-selected-window)))
                  (sel (and (window-live-p w) (window-buffer w))))
             (and sel (not (eq sel (current-buffer)))
                  (eq (xide-ui--focus-key sel) (current-buffer))
                  ;; not in another frame that shows this chat, too
                  (memq (window-parameter w 'xide-dock-of) (list nil (selected-window))))))))

(defun xide-ui-focus-bar (bar color)
  "BAR, a header line string, marked as focused in COLOR when it is.
Adds a FOCUS pill in front; the bar keeps its neutral color.
Cockpit panels get their rounded top corners here."
  (if (not (xide-ui-focused-p))
      (xide-ui-round-title bar (xide-ui-title-bg))
    ;; the FOCUS pill says it; the bar itself keeps the neutral title color,
    ;; so no colored band sits on top of the panel's text
    (let* ((bg (xide-ui-title-bg))
           (s (concat " " (xide-pill "FOCUS" color t) bar (xide-align 0 t))))
      (add-face-text-property 0 (length s) `(:background ,bg) t s)
      (xide-ui-round-title s bg))))

(defun xide-ui--focus-key (buf)
  "The buffer whose focus BUF shows: its `xide-ui-focus-proxy', or itself."
  (let ((p (buffer-local-value 'xide-ui-focus-proxy buf)))
    (if (buffer-live-p p) p buf)))

(defun xide-ui--focused-buffer ()
  "Buffer that has the keyboard (the one under the minibuffer while it is used).
A buffer standing in for another (see `xide-ui-focus-proxy') gives that one."
  (xide-ui--focus-key (window-buffer (or (minibuffer-selected-window) (selected-window)))))

(defun xide-ui--apply-focus (on)
  "Tint the current XIDE buffer when ON, else remove the tint."
  (cond ((and on (not xide-ui--focus-remap))
         (setq xide-ui--focus-remap
               (face-remap-add-relative 'default :background (xide-ui-focus-bg))))
        ((and (not on) xide-ui--focus-remap)
         (face-remap-remove-relative xide-ui--focus-remap)
         (setq xide-ui--focus-remap nil))))

(defun xide-ui-update-focus (&rest _)
  "Move the focus tint to the XIDE buffer that has the keyboard.
Of several frames with XIDE, it is drawn for the one that this is in:
its width and its kind (an Emacs server may have a window on your desk
and a terminal over ssh)."
  (let ((focused (xide-ui--focused-buffer)) (gui (display-graphic-p)) (other nil))
    (dolist (b (buffer-list))
      (with-current-buffer b
        (when xide-ui--remaps
          (unless (eq xide-ui--gui gui)
            (setq other t)
            (xide-ui-recolor-buffer))
          (xide-ui--apply-focus (and xide-ui-show-focus
                                     ;; the input box keeps the frame's color
                                     (not (eq xide-ui-layer 'dock))
                                     (eq (xide-ui--focus-key b) focused))))))
    (if other (xide-invalidate) (xide--panels-on-resize (selected-frame))))
  (run-hooks 'xide-ui-focus-change-hook)
  (xide-update-mode-lines))

(defvar tab-line-exclude)

(defun xide-ui--copied (beg end &optional delete)
  "What is copied of XIDE's view between BEG and END: its text, not its looks.
DELETE is for Emacs."
  (substring-no-properties (buffer-substring--filter beg end delete)))

(declare-function xide--panel-window "xide")

(defun xide-ui--window-to-scroll ()
  "What \\[scroll-other-window] scrolls in XIDE's windows: the chat, not the HUD."
  (let ((w (or (window-parameter nil 'xide-dock-of) (xide--panel-window 'chat))))
    (if (and (window-live-p w) (not (eq w (selected-window)))) w (next-window nil 'lambda))))

(defun xide-ui-setup-buffer (&optional layer)
  "Give the current buffer the console backdrop of LAYER, at XIDE's zoom.
LAYER is `base' (the default: side panels), `main' (the chat) or `hud'."
  (setq xide-ui-layer (or layer 'base))
  ;; `global-tab-line-mode' keeps off (see `xide-ui-title-bar')
  (setq-local tab-line-exclude t)
  (xide-ui-undisturbed)
  (xide-ui-recolor-buffer)
  ;; (the input box has your text, with its colors)
  (unless (eq xide-ui-layer 'dock)
    (setq-local filter-buffer-substring-function #'xide-ui--copied))
  (setq-local cursor-type 'bar)
  ;; cards have no scroll bar down their side
  (setq-local vertical-scroll-bar nil)
  (setq-local horizontal-scroll-bar nil)
  ;; (a no-break space, of a French text say, is a space like the others)
  (setq-local nobreak-char-display nil)
  (setq-local other-window-scroll-default #'xide-ui--window-to-scroll)
  ;; left to right throughout: redisplay need not look back for each
  ;; paragraph's direction (it costs most in a long transcript)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (setq-local bidi-inhibit-bpa t)
  ;; the conversation breathes; lists and the status bar stay compact
  ;; (the input box spaces its own lines: spacing under its bottom edge
  ;; would lift the box above the panels' bottom line)
  (setq-local line-spacing (pcase xide-ui-layer ('main 0.25) ('dock 0) (_ 0.08)))
  ;; padding at the window edges (fringes show nothing in XIDE's buffers)
  (setq-local left-fringe-width xide-ui-padding)
  (setq-local right-fringe-width xide-ui-padding)
  ;; a blank bitmap, not nil: with nil Emacs draws `$' and `\\' in the text
  (when (fboundp 'define-fringe-bitmap)
    (unless (get 'xide-ui-blank 'fringe)
      (define-fringe-bitmap 'xide-ui-blank [0] 1 1))
    (setq-local fringe-indicator-alist
                (mapcar (lambda (e)
                          (cons (car e) (and (cdr e)
                                             (if (consp (cdr e))
                                                 (mapcar (lambda (_) 'xide-ui-blank) (cdr e))
                                               'xide-ui-blank))))
                        (default-value 'fringe-indicator-alist))))
  (xide-ui--zoom-here xide-ui-zoom))

;;;; Zoom: all of XIDE at one text size

(defun xide-ui--zoom-here (amount)
  "Scale the current buffer's text and header line to AMOUNT steps."
  (let ((xide-ui--zoom-syncing t))
    (unless (eql (bound-and-true-p text-scale-mode-amount) amount)
      (text-scale-set amount)))
  (when xide-ui--header-zoom
    (face-remap-remove-relative xide-ui--header-zoom)
    (setq xide-ui--header-zoom nil))
  (unless (zerop amount)
    ;; text-scale-mode scales the body only: title bars follow the same step
    (setq xide-ui--header-zoom
          (face-remap-add-relative 'header-line
                                   :height (expt text-scale-mode-step amount))))
  (xide-ui--undisturb))

(defvar-local xide-ui--wraps nil "Non-nil in a buffer that `xide-ui-wrap' wraps.")

(defun xide-ui-wrap ()
  "Wrap the lines of the current buffer at words, where there is room to.
Chinese and Japanese have no blanks between words: a line of them ends
after any character, but not before a comma."
  (require 'kinsoku)
  (setq-local word-wrap-by-category t)
  (setq xide-ui--wraps t)
  (xide-ui-undisturbed))

(defun xide-ui-undisturbed ()
  "Keep off the current buffer what you have turned on for the files you edit.
Line numbers take the columns of cards that are as wide as their window, a
ruler runs through them, and the blanks that you see marked are theirs."
  ;; (and what you have chosen by your locale)
  (setq-local char-width-table (xide-width-table))
  ;; your own hooks come after this, and a global mode at any time
  (dolist (hook '(after-change-major-mode-hook display-line-numbers-mode-hook
                  display-fill-column-indicator-mode-hook visual-line-mode-hook))
    (add-hook hook #'xide-ui--undisturb 90 t))
  (xide-ui--undisturb))

(defun xide-ui--undisturb ()
  "See to what `xide-ui-undisturbed' and `xide-ui-wrap' say, here and now.
In a window with less than 18 columns of text lines are cut off instead of
wrapped: where no letter fits behind the indent of a wrapped line (16
columns for the output of a command) Emacs 29 never comes to an end, and
takes all the memory there is."
  (setq-local display-line-numbers nil)
  (setq-local display-fill-column-indicator nil)
  (setq-local show-trailing-whitespace nil)
  (cond ((not xide-ui--wraps) (when visual-line-mode (visual-line-mode -1)))
        ;; (`global-visual-line-mode' takes it from all buffers when it ends)
        ((not (or visual-line-mode (eq this-command 'visual-line-mode))) (visual-line-mode 1))
        (t (setq-local truncate-partial-width-windows
                       (ceiling (+ (* 18 (expt text-scale-mode-step (max 0 xide-ui-zoom)))
                                   (/ (* 2 xide-ui-padding) 7.0)))))))

(defvar-local xide-ui--cut nil "Non-nil in a buffer whose lines `xide-ui--wrap-frame' cuts.")

(defun xide-ui--wrap-frame (frame)
  "See to the limit of `xide-ui-wrap' in the windows that are as wide as FRAME.
Emacs looks at `truncate-partial-width-windows' in the others only."
  (dolist (w (window-list frame 'no-mini))
    (with-current-buffer (window-buffer w)
      (when xide-ui--wraps
        (let ((cut (seq-some (lambda (w) (and (window-full-width-p w)
                                              (< (window-total-width w) truncate-partial-width-windows)))
                             (get-buffer-window-list nil nil t))))
          (unless (eq cut xide-ui--cut)
            (setq xide-ui--cut cut truncate-lines cut)))))))

(defun xide-ui--dress-frame (frame)
  "See that XIDE's buffers in the new FRAME have no scroll bar there, either.
Before Emacs 31 its window has the scroll bar and the fringes of any other
frame, not its buffer's.  And that they do not come there by themselves:
\\[kill-buffer] in a file of yours showed an input box."
  (unless (frame-parameter frame 'buffer-predicate)
    (set-frame-parameter frame 'buffer-predicate 'xide--your-buffer-p))
  (dolist (w (window-list frame 'no-mini))
    (when (buffer-local-value 'xide-ui--remaps (window-buffer w))
      (set-window-buffer w (window-buffer w)))))

(defun xide-ui-set-zoom (amount)
  "Zoom every XIDE buffer to AMOUNT steps, then let XIDE lay itself out again."
  (setq xide-ui-zoom amount)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when xide-ui--remaps (xide-ui--zoom-here amount))))
  (mapc #'xide-ui--wrap-frame (frame-list))
  (run-hooks 'xide-ui-zoom-hook))

(defun xide-ui--on-text-scale ()
  "`text-scale-mode-hook': zooming one XIDE buffer zooms all of XIDE.
So \\[text-scale-adjust] (or the mouse wheel, or Cmd +/-) in any panel
keeps the panels, the HUD and their title bars at one size."
  (when (and xide-ui--remaps (not xide-ui--zoom-syncing))
    (xide-ui-set-zoom (if text-scale-mode text-scale-mode-amount 0))))

(declare-function xide-header-toggle "xide")

(defvar xide-ui-header-map
  (let ((m (make-sparse-keymap)))
    (define-key m [tab-line mouse-1] #'xide-header-toggle)
    (define-key m [tab-line down-mouse-1] #'ignore)
    m)
  "Keymap of clickable panel title bars.")

(defvar xide-ui--button-maps (make-hash-table :test #'equal)
  "FN -> its keymap made by `xide-ui-button-map'.")

(defun xide-ui-button-map (fn)
  "Keymap that runs FN on a click in a header or mode line.
The press is swallowed: otherwise Emacs starts dragging the header line
and the click never arrives.  Made once per FN: title bars ask often."
  (or (gethash fn xide-ui--button-maps)
      (puthash fn
               (let ((m (make-sparse-keymap)))
                 (dolist (where '(tab-line header-line mode-line))
                   (define-key m (vector where 'mouse-1) fn)
                   (define-key m (vector where 'down-mouse-1) #'ignore))
                 m)
               xide-ui--button-maps)))

(defun xide-ui-fold-glyph (name color)
  "Clickable ▾/▸ toggle for panel NAME in COLOR."
  (propertize (xide-p (if (xide-panel-folded-p name) "▸" "▾") color :weight 'bold)
              'local-map xide-ui-header-map 'mouse-face 'mode-line-highlight
              'help-echo "mouse-1: fold / unfold this panel"))

(defcustom xide-ui-cockpit-titles
  '((agents "logo AGENT FLEET" amber)
    (git "◈ WORKTREE DIFF & TELEMETRY" cyan)
    (models "◇ MODELS & QUOTA" violet)
    (map "◇ PROJECT MAP" magenta))
  "Panel titles of the cockpit layout: (PANEL TITLE COLOR).
TITLE may start with a one-character glyph, or with \"logo\" for the
XIDE logo's tile."
  :group 'xide
  :type '(repeat (list symbol string symbol)))

(defun xide-ui-title-bar (form)
  "Show FORM, a mode line construct, as the title bar of the current buffer.
It is the window's tab line, not its header line, though it looks like
one: up to Emacs 30 a window with a header line and no tab line is laid
out again from its first character to its last each time a title bar is
to be updated, 3 ms for a long conversation, and a tenth of that so."
  (face-remap-set-base 'tab-line 'header-line)
  (setq-local header-line-format nil)
  (setq-local tab-line-format form))

(defun xide-ui-title-key ()
  "What a title bar drawn for the current buffer depends on besides its
own content: its window's width, the focus, zoom, palette and layout.
Redisplay asks for title bars many times a second; this is what tells
whether the last one can be shown again."
  (let ((w (get-buffer-window (current-buffer) t)))
    (list (and w (window-body-width w t)) (and w (window-fringes w))
          (xide-ui-focused-p) xide-ui-zoom (bound-and-true-p text-scale-mode-amount)
          xide-ui-layer xide-ui-tone xide-style xide-ui-generation
          ;; and once in a while anyway, for what nothing above tells
          (floor (float-time) 2))))

(defun xide-ui-animate-string (s)
  "S with its spinners turned and its pulsing colors moved to this frame.
\(A cached title bar: only its moving parts change.)  Colors change in
place, S itself; for another character it takes another string, since
Emacs 31 only lets ASCII ones be replaced in one."
  (let ((n (length s)) (i 0)
        (ch (aref (aref xide-ui--spinner (% xide-ui--frame (length xide-ui--spinner))) 0)))
    (while (< i n)
      (let ((j (next-property-change i s n)))
        (when (and (get-text-property i 'xide-spin s) (not (eq (aref s i) ch)))
          (setq s (concat (substring s 0 i)
                          (apply #'propertize (make-string (- j i) ch) (text-properties-at i s))
                          (substring s j))))
        (let ((face (get-text-property i 'face s)))
          (when (xide--face-animated-p face)
            (put-text-property i j 'face (xide--face-now face) s)))
        (setq i j)))
    s))

(defvar-local xide-ui--title-cache nil "(KEY . STRING): the last title bar of this buffer.")

(defun xide-ui-cached-title (key make)
  "The title bar of the current buffer for KEY, made with MAKE when new.
KEY is what the bar shows; `xide-ui-title-key' is added to it."
  (let ((key (cons key (xide-ui-title-key))))
    (if (equal key (car xide-ui--title-cache))
        (setcdr xide-ui--title-cache (xide-ui-animate-string (cdr xide-ui--title-cache)))
      (let ((s (funcall make)))
        (setq xide-ui--title-cache (cons key s))
        s))))

(defun xide-ui-panel-header (name title color &optional right)
  "Title bar of panel NAME: TITLE in COLOR, RIGHT text (fonts measured once).
See `xide-ui-panel-header-1'."
  (xide-ui-cached-title
   (list name title color (and right (substring-no-properties right)) (xide-panel-folded-p name)
         (and (string-prefix-p "logo " (or (car (alist-get name xide-ui-cockpit-titles)) ""))
              (xide-logo-led)))
   (lambda () (xide-ui-with-metrics (xide-ui-panel-header-1 name title color right)))))

(defun xide-ui--title-words (words right room draw)
  "The title that DRAW makes of WORDS, or of the first of them.
They are as many as leave RIGHT of ROOM columns for the text at the other
end of the bar: a title loses whole words, never a part of one."
  (let (title)
    (while (progn (setq title (funcall draw (string-join words " ")))
                  (and (cdr words) (> (+ (xide-ui-text-cols title t) 1 right) room)))
      (setq words (butlast words (if (equal (car (last words 2)) "&") 2 1))))
    title))

(defun xide-ui-panel-header-1 (name title color &optional right)
  "Title bar of panel NAME: fold toggle, TITLE in COLOR, RIGHT text.
The whole bar is clickable and folds/unfolds the panel.  The cockpit
layout uses its own titles (`xide-ui-cockpit-titles'): the glyph in
the panel's color, the words in the title font, no rule - the panels'
backdrops already set them apart; RIGHT sits against the right edge.
Where not all of it fits, the title is shortened, then RIGHT."
  (let* ((folded (xide-panel-folded-p name))
         (cockpit (xide-cockpit-p))
         (spec (and cockpit (alist-get name xide-ui-cockpit-titles)))
         (title (if spec (car spec) title))
         (color (if spec (cadr spec) color))
         (cut (lambda (cols)
                (if right (propertize (xide-truncate (substring-no-properties right) (max 4 (floor cols)))
                                      'face (get-text-property 0 'face right))
                  "")))
         (bar
          (if cockpit
              (let* ((parts (split-string title " "))
                     (glyph (and (cdr parts)
                                 (cond ((equal (car parts) "logo") (xide-logo nil 1.0 t))
                                       ((= (string-width (car parts)) 1)
                                        (xide-p (car parts) color :weight 'bold)))))
                     (head (concat " " (xide-p (if folded "▸" "▾") 'faint :weight 'bold) " "
                                   (if glyph (concat glyph " ") "")))
                     (win (get-buffer-window (current-buffer) t)) (px (xide-ui--col-px))
                     ;; the bar starts at the window's edge, before the text does
                     (cols (if (and win px)
                               (/ (- (+ (or (car (window-fringes win)) 0) (window-body-width win t))
                                     xide-ui-corner-radius)
                                  (float px))
                             (or (xide-ui-cols) 40)))
                     (room (- cols (string-width head) 1 (if (xide-ui-focused-p) 8 0)))
                     (words (xide-ui--title-words
                             (if glyph (cdr parts) parts) (string-width (or right "")) room
                             (lambda (words) (xide-sans words :foreground (xide-c (if folded 'dim 'fg))
                                                        :weight 'bold))))
                     (r (funcall cut (- room 1 (xide-ui-text-cols words t)))))
                (concat head words (if right (concat (xide-align (+ 1 (string-width r)) t) r) "")))
            (let* ((room (- (or (xide-ui-cols) 40) (string-width title) 8 (if (xide-ui-focused-p) 9 0)))
                   (r (funcall cut (- room 2))))
              (concat " " (xide-p (if folded "▸" "▾") color :weight 'bold) " "
                      (xide-chip title 'bg (if folded (xide-mix color 'bg 0.35) color)) " "
                      (xide-rule (max 2 (- room (string-width r))) (if folded 'faint color) ?─)
                      (if right (concat " " r) ""))))))
    (add-text-properties 0 (length bar)
                         (list 'local-map xide-ui-header-map
                               'help-echo "mouse-1: fold / unfold this panel")
                         bar)
    (xide-ui-focus-bar bar color)))

;;;; The logo
;;
;; A prompt in a rounded tile, "❯x_", next to a monoline XIDE.  The
;; underscore is the fleet's status light (`xide-logo-led').  Drawn as
;; SVG with no text, so it looks the same whatever fonts are installed;
;; a terminal gets the same marks as text.

(declare-function xide-agent-status "xide-agent")

(defun xide-logo-led ()
  "Color of the logo's status light: how the fleet is doing."
  (let ((st (mapcar #'xide-agent-status xide--agents)))
    (cond ((memq 'error st) 'red)
          ((memq 'waiting st) 'amber)
          ((memq 'working st) 'blue)
          (t 'lime))))

(defun xide-logo-svg (led height &optional mark-only)
  "SVG of the XIDE logo, HEIGHT pixels high, its light in color LED.
MARK-ONLY: just the tile, without the word."
  (format "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d 24' width='%d' height='%d'>
<defs><linearGradient id='g' x1='0' y1='0' x2='1' y2='1'>
<stop offset='0' stop-color='%s'/><stop offset='1' stop-color='%s'/></linearGradient></defs>
<rect x='1' y='1' width='22' height='22' rx='6' fill='%s' stroke='url(#g)' stroke-width='1.3'/>
<path d='M5.5 8 L9 12 L5.5 16' fill='none' stroke='%s' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'/>
<path d='M11.5 8.5 L16.5 15.5 M16.5 8.5 L11.5 15.5' stroke='%s' stroke-width='2' stroke-linecap='round'/>
<rect x='11.5' y='17.5' width='6' height='1.8' rx='0.9' fill='%s'/>%s</svg>"
          (if mark-only 24 72) (if mark-only height (* 3 height)) height
          (xide-c 'cyan) (xide-c 'violet) (xide-c 'float)
          (xide-c 'cyan) (xide-c 'fg) (xide-c led)
          (if mark-only ""
            (format "
<g fill='none' stroke='%s' stroke-width='2.1' stroke-linecap='round' stroke-linejoin='round'>
<path d='M32 6 L41 18 M41 6 L32 18'/><path d='M45.5 6 V18'/>
<path d='M50 6 V18 H52.5 A6 6 0 0 0 58.5 12 A6 6 0 0 0 52.5 6 Z'/>
<path d='M70 6 H63 V18 H70 M63 12 H68.5'/></g>" (xide-c 'fg)))))

(defvar xide-ui--logos (make-hash-table :test #'equal)
  "Logo strings made by `xide-logo', by everything they are made from.")

(defun xide-logo (&optional led scale mark-only)
  "The XIDE logo as a string: an image SCALE times the text height, or,
where images cannot be shown, the same marks as text.  LED colors its
status light (default: the fleet's, `xide-logo-led').  MARK-ONLY: just
the \"❯x_\" tile."
  (let ((led (or led (xide-logo-led))))
    (if (and (display-images-p) (image-type-available-p 'svg))
        (let* ((h (round (* (or scale 1.4) (xide-ui--line-px))))
               (w (if mark-only h (* 3 h)))
               (cols (ceiling w (float (car (xide-ui--metrics)))))
               (key (list led h cols mark-only (xide-c led) (xide-c 'cyan) (xide-c 'fg) (xide-c 'float))))
          ;; the same image object each time: no new SVG text, a quick cache hit
          (copy-sequence
           (or (gethash key xide-ui--logos)
               (let* ((word (if mark-only "❯x_" "XIDE"))
                      ;; the text underneath reads like the logo and is as wide as
                      ;; the image, so searches and width sums still work
                      (text (concat word (make-string (max 0 (- cols (string-width word))) ?\s))))
                 (when (> (hash-table-count xide-ui--logos) 64) (clrhash xide-ui--logos))
                 (puthash key
                          (propertize text 'display
                                      (create-image (xide-logo-svg led h mark-only) 'svg t :ascent 'center)
                                      'help-echo (concat "XIDE " xide-version))
                          xide-ui--logos)))))
      (concat (xide-p "❯" 'cyan :weight 'bold) (xide-p "x" 'fg :weight 'bold)
              (xide-p "_" led :weight 'bold)
              (if mark-only "" (concat " " (xide-p "XIDE" 'fg :weight 'bold)))))))

(defconst xide-ui-logo
  '("▀▄▀ █ █▀▄ █▀▀"
    "█ █ █ █▄▀ ██▄")
  "Block-letter logo.")

(defun xide-ui-insert-logo ()
  "Insert the logo with a tagline (block letters on a terminal)."
  (if (and (display-images-p) (image-type-available-p 'svg))
      (insert " " (xide-logo nil 1.8)
              (if (bound-and-true-p xide-project)
                  (concat (xide-p "  ⌂ " 'dim)
                          (xide-p (xide-truncate (xide-project-name) 18) 'fg :weight 'bold))
                (xide-p "  agent cockpit" 'dim))
              "\n")
  (let ((shift (xide-pulse 'cyan 'magenta 40)))
    (let ((tight (propertize "\n" 'line-spacing 0)))
      (insert " " (xide-grad (nth 0 xide-ui-logo) shift 'magenta :weight 'bold) tight
              " " (xide-grad (nth 1 xide-ui-logo) 'cyan shift :weight 'bold)
              (if (bound-and-true-p xide-project)
                  (concat (xide-p "  ⌂ " 'dim)
                          (xide-p (xide-truncate (xide-project-name) 18) 'fg :weight 'bold))
                (xide-p "  agent//ops" 'dim))
              "\n")))))

(defun xide-ago (str)
  "Compress git relative dates like \"2 hours ago\" to \"2h\"."
  (if (and str (string-match "\\([0-9]+\\) \\(second\\|minute\\|hour\\|day\\|week\\|month\\|year\\)" str))
      (concat (match-string 1 str)
              (pcase (match-string 2 str)
                ("second" "s") ("minute" "m") ("hour" "h") ("day" "d")
                ("week" "w") ("month" "mo") ("year" "y")))
    (or str "")))

;;;; Status visuals

(defun xide-status-color (status)
  "Color of STATUS (see `xide-sem')."
  (pcase status
    ('working (xide-sem 'busy)) ((or 'waiting 'offline 'held) (xide-sem 'attn)) ('error (xide-sem 'err))
    ('stopped (xide-sem 'idle)) ('idle (xide-sem 'idle)) (_ (xide-sem 'ok))))

(defun xide-status-glyph (status)
  "Animated glyph for STATUS."
  (pcase status
    ('working (xide-spinner 'amber))
    ('waiting (xide-p "◉" (xide-pulse 'magenta 'red 12) :weight 'bold))
    ('error (xide-p "✗" 'red :weight 'bold))
    ('stopped (xide-p "■" 'dim))
    ('idle (xide-p "○" 'dim))
    ((or 'offline 'held) (xide-p (xide-status-icon status) (xide-sem 'attn) :weight 'bold))
    (_ (xide-p "✓" 'lime :weight 'bold))))

(defun xide-ui-apply-faces ()
  "Recolor XIDE's named faces from `xide-ui-palette'."
  (dolist (spec `((xide-header :foreground ,(xide-c 'cyan) :weight bold)
                  (xide-section :foreground ,(xide-c 'violet) :weight bold)
                  (xide-dim :foreground ,(xide-c 'dim))
                  (xide-key :foreground ,(xide-c 'bg) :background ,(xide-c 'dim))
                  (xide-active :background ,(xide-c 'bg-hi) :extend t)
                  (xide-status-working :foreground ,(xide-c 'amber) :weight bold)
                  (xide-status-waiting :foreground ,(xide-c 'magenta) :weight bold)
                  (xide-status-done :foreground ,(xide-c 'lime))
                  (xide-status-error :foreground ,(xide-c 'red) :weight bold)
                  (xide-modified :foreground ,(xide-c 'amber) :weight bold)
                  (xide-read :foreground ,(xide-c 'cyan))
                  (xide-feature :foreground ,(xide-c 'magenta) :weight bold)
                  (xide-user :foreground ,(xide-c 'blue) :weight bold)
                  (xide-assistant :foreground ,(xide-c 'cyan) :weight bold)
                  (xide-tool :foreground ,(xide-c 'dim))))
    (apply #'set-face-attribute (car spec) nil (cdr spec))))

(xide-ui-apply-faces)

(provide 'xide-ui)
;;; xide-ui.el ends here
