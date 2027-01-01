;;; xide-cyber-theme.el --- Neon console theme matching the XIDE panels  -*- lexical-binding: t; -*-

;;; Commentary:
;; A dark theme derived from `xide-ui-palette', so source buffers, the
;; mode line, the minibuffer and window seams blend with the XIDE panels.
;; The editor sits one shade above the panel backdrop: same family,
;; readable separation, no hard white/black cut.

;;; Code:

(require 'xide-ui)

(deftheme xide-cyber "Neon console theme for XIDE.")

(let* ((bg      (xide-mix 'bg 'bg-alt 0.55))   ; editor: a touch lighter than panels
       (bg-alt  (xide-c 'bg-alt))
       (bg-hi   (xide-c 'bg-hi))
       (panel   (xide-c 'bg))
       (fg      (xide-c 'fg))
       (dim     (xide-c 'dim))
       (faint   (xide-c 'faint))
       (cyan    (xide-c 'cyan))
       (magenta (xide-c 'magenta))
       (lime    (xide-c 'lime))
       (amber   (xide-c 'amber))
       (red     (xide-c 'red))
       (violet  (xide-c 'violet))
       (blue    (xide-c 'blue))
       (seam    (xide-mix 'faint 'bg 0.3))
       ;; the nearest that a terminal with 256 colors has to a tint is a gray
       (tint (lambda (color f few &rest more)
               `((((min-colors 257)) (:background ,(xide-mix 'bg color f) :foreground ,(xide-c color) ,@more))
                 (((min-colors 88)) (:background ,few :foreground ,(xide-c color) ,@more))
                 (t (:foreground ,(xide-c color) ,@more)))))
       ;; and 8 or 16 colors have nothing for a mark but the text's, turned round
       (mark (lambda (color &rest more)
               `((((min-colors 88)) (:background ,color ,@more)) (t (:inverse-video t ,@more))))))
  (custom-theme-set-faces
   'xide-cyber
   ;; base
   `(default ((t (:background ,bg :foreground ,fg))))
   `(cursor ((t (:background ,magenta))))
   `(fringe ((t (:background ,bg :foreground ,faint))))
   `(region ,(funcall mark (xide-mix 'bg-hi 'violet 0.25) :extend t))
   `(secondary-selection ((t (:background ,bg-hi))))
   `(hl-line ((t (:background ,(xide-mix bg 'bg-hi 0.6) :extend t))))
   `(highlight ((t (:background ,bg-hi :foreground ,cyan))))
   `(shadow ((t (:foreground ,dim))))
   `(link ((t (:foreground ,cyan :underline t))))
   `(link-visited ((t (:foreground ,violet :underline t))))
   `(minibuffer-prompt ((t (:foreground ,cyan :weight bold))))
   `(error ((t (:foreground ,red :weight bold))))
   `(warning ((t (:foreground ,amber :weight bold))))
   `(success ((t (:foreground ,lime :weight bold))))
   `(escape-glyph ((t (:foreground ,amber))))
   `(trailing-whitespace ((t (:background ,(xide-mix 'bg 'red 0.35)))))
   `(match ,(funcall mark (xide-mix 'bg 'amber 0.35) :foreground fg))
   `(isearch ((((min-colors 88)) (:background ,amber :foreground ,panel :weight bold))
              (t (:background ,amber :foreground ,panel))))
   `(lazy-highlight ,(funcall mark (xide-mix 'bg 'cyan 0.3) :foreground fg))
   `(isearch-fail ((t (:background ,(xide-mix 'bg 'red 0.4)))))
   `(show-paren-match ,(funcall mark (xide-mix 'bg 'magenta 0.35) :foreground fg :weight 'bold))
   `(show-paren-mismatch ((t (:background ,red :foreground ,panel))))
   `(tooltip ((t (:background ,bg-alt :foreground ,fg))))
   ;; frame chrome
   `(mode-line ((t (:background ,bg-hi :foreground ,fg :box (:line-width 4 :color ,bg-hi)))))
   `(mode-line-inactive ((t (:background ,bg-alt :foreground ,dim :box (:line-width 4 :color ,bg-alt)))))
   `(mode-line-highlight ((t (:foreground ,cyan :box nil))))
   `(mode-line-buffer-id ((t (:foreground ,cyan :weight bold))))
   `(mode-line-emphasis ((t (:foreground ,magenta :weight bold))))
   `(header-line ((t (:background ,bg-alt :foreground ,fg))))
   `(vertical-border ((t (:foreground ,seam))))
   `(window-divider ((t (:foreground ,seam))))
   `(window-divider-first-pixel ((t (:foreground ,seam))))
   `(window-divider-last-pixel ((t (:foreground ,seam))))
   `(internal-border ((t (:background ,panel))))
   `(child-frame-border ((t (:background ,faint))))
   `(scroll-bar ((t (:background ,panel :foreground ,faint))))
   `(tool-bar ((t (:background ,panel :foreground ,fg))))
   `(line-number ((t (:background ,bg :foreground ,faint))))
   `(line-number-current-line ((t (:background ,bg :foreground ,cyan :weight bold))))
   `(vertical-border ((t (:foreground ,seam))))
   ;; syntax
   `(font-lock-keyword-face ((t (:foreground ,magenta :weight bold))))
   `(font-lock-builtin-face ((t (:foreground ,blue))))
   `(font-lock-function-name-face ((t (:foreground ,cyan))))
   `(font-lock-function-call-face ((t (:foreground ,(xide-mix 'cyan 'fg 0.4)))))
   `(font-lock-variable-name-face ((t (:foreground ,(xide-mix 'fg 'amber 0.35)))))
   `(font-lock-variable-use-face ((t (:foreground ,fg))))
   `(font-lock-type-face ((t (:foreground ,violet))))
   `(font-lock-constant-face ((t (:foreground ,amber))))
   `(font-lock-number-face ((t (:foreground ,amber))))
   `(font-lock-string-face ((t (:foreground ,lime))))
   `(font-lock-doc-face ((t (:foreground ,(xide-mix 'lime 'dim 0.5) :slant italic))))
   `(font-lock-comment-face ((t (:foreground ,dim :slant italic))))
   `(font-lock-comment-delimiter-face ((t (:foreground ,faint))))
   `(font-lock-preprocessor-face ((t (:foreground ,blue))))
   `(font-lock-negation-char-face ((t (:foreground ,red))))
   `(font-lock-warning-face ((t (:foreground ,amber :weight bold))))
   `(font-lock-property-name-face ((t (:foreground ,(xide-mix 'cyan 'fg 0.5)))))
   `(font-lock-operator-face ((t (:foreground ,(xide-mix 'magenta 'fg 0.5)))))
   `(font-lock-bracket-face ((t (:foreground ,dim))))
   `(font-lock-delimiter-face ((t (:foreground ,dim))))
   `(font-lock-escape-face ((t (:foreground ,amber))))
   `(font-lock-regexp-grouping-backslash ((t (:foreground ,amber))))
   `(font-lock-regexp-grouping-construct ((t (:foreground ,magenta))))
   ;; completion
   `(completions-common-part ((t (:foreground ,cyan :weight bold))))
   `(completions-first-difference ((t (:foreground ,magenta :weight bold))))
   `(completions-annotations ((t (:foreground ,dim :slant italic))))
   ;; diff
   `(diff-added ,(funcall tint 'lime 0.12 "#005f00" :extend t))
   `(diff-removed ,(funcall tint 'red 0.12 "#5f0000" :extend t))
   `(diff-changed ((t (:background ,(xide-mix 'bg 'amber 0.12) :foreground ,amber :extend t))))
   `(diff-refine-added ,(funcall tint 'lime 0.3 "#008700" :weight 'bold))
   `(diff-refine-removed ,(funcall tint 'red 0.3 "#870000" :weight 'bold))
   `(diff-header ((t (:background ,bg-alt :foreground ,fg))))
   `(diff-file-header ((t (:background ,bg-alt :foreground ,cyan :weight bold))))
   `(diff-hunk-header ((t (:background ,bg-alt :foreground ,violet))))
   `(diff-indicator-added ((t (:foreground ,lime :weight bold))))
   `(diff-indicator-removed ((t (:foreground ,red :weight bold))))
   ;; compilation / grep
   `(compilation-info ((t (:foreground ,cyan))))
   `(compilation-line-number ((t (:foreground ,amber))))
   `(compilation-error ((t (:foreground ,red :weight bold))))
   `(compilation-warning ((t (:foreground ,amber))))
   ;; magit (if present)
   `(magit-section-highlight ((t (:background ,(xide-mix bg 'bg-hi 0.6) :extend t))))
   `(magit-section-heading ((t (:foreground ,magenta :weight bold))))
   `(magit-branch-local ((t (:foreground ,cyan))))
   `(magit-branch-remote ((t (:foreground ,lime))))
   `(magit-hash ((t (:foreground ,violet))))
   `(magit-diff-added ,(funcall tint 'lime 0.10 "#005f00" :extend t))
   `(magit-diff-removed ,(funcall tint 'red 0.10 "#5f0000" :extend t))
   `(magit-diff-added-highlight ,(funcall tint 'lime 0.16 "#005f00" :extend t))
   `(magit-diff-removed-highlight ,(funcall tint 'red 0.16 "#5f0000" :extend t))
   `(magit-diff-context-highlight ((t (:background ,(xide-mix bg 'bg-hi 0.4) :extend t))))
   `(magit-diff-hunk-heading ((t (:background ,bg-alt :foreground ,violet :extend t))))
   `(magit-diff-hunk-heading-highlight ((t (:background ,bg-hi :foreground ,violet :extend t)))))
  (custom-theme-set-variables
   'xide-cyber
   `(ansi-color-names-vector [,panel ,red ,lime ,amber ,blue ,magenta ,cyan ,fg])))

;;;###autoload
(when load-file-name
  (add-to-list 'custom-theme-load-path (file-name-directory load-file-name)))

(provide-theme 'xide-cyber)
;;; xide-cyber-theme.el ends here
