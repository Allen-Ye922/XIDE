;;; xide-hud.el --- Cockpit HUD bar  -*- lexical-binding: t; -*-

;;; Commentary:
;; The strip across the top of the cockpit: brand, fleet size and
;; states, the focused agent, plan quota, and the health of this Emacs
;; (CPU from the change in its CPU time, memory from its resident set).
;; It re-renders every `xide-hud-interval' seconds while visible, but once
;; a minute when nothing goes on.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)

(defvar xide-cc-quota)
(declare-function xide--busy-p "xide")

(defcustom xide-hud-interval 2.0
  "Seconds between HUD refreshes."
  :group 'xide
  :type 'number)

;; It has no keys: a click there leaves the keyboard where it is, and
;; `other-window' passes it by.
(defvar xide-hud-mode-map
  (let ((m (make-sparse-keymap)))
    (dolist (click '(down-mouse-1 mouse-1 drag-mouse-1 double-mouse-1 triple-mouse-1))
      (define-key m (vector click) #'ignore))
    m)
  "Keymap of the HUD.")

(define-derived-mode xide-hud-mode special-mode "XIDE-HUD"
  "Status strip of the XIDE cockpit."
  (xide-ui-setup-buffer 'hud)
  (setq-local line-spacing nil)
  (setq-local mode-line-format nil)
  (setq-local header-line-format nil)
  (setq-local cursor-type nil))

(defvar xide-hud--cpu nil "Last sample: (WALL-SECONDS . CPU-SECONDS).")
(defvar xide-hud--cpu-pct nil "CPU use of this Emacs between the last two samples, in percent.")
(defvar xide-hud--attrs nil "Attributes of this Emacs at the last sample.")

(defun xide-hud--sample ()
  "Attributes of this Emacs; its CPU use goes to `xide-hud--cpu-pct'.
Looked up once per `xide-hud-interval', not each time an agent has the
HUD drawn: on Windows it takes a walk through all processes."
  (let* ((now (float-time)) (past (and xide-hud--cpu (- now (car xide-hud--cpu)))))
    (when (or (null past) (> past (* 0.8 xide-hud-interval)))
      (setq xide-hud--attrs (ignore-errors (process-attributes (emacs-pid))))
      (let ((cpu (float-time (or (alist-get 'time xide-hud--attrs) 0))))
        (when (and past (> cpu 0))
          (setq xide-hud--cpu-pct (* 100 (/ (- cpu (cdr xide-hud--cpu)) past))))
        (setq xide-hud--cpu (cons now cpu))))
    xide-hud--attrs))

(defun xide-hud--segments ()
  "The HUD's segments: (LEFT . RIGHT), each a list, left to right.
LEFT is the brand and the fleet, RIGHT the system's telemetry."
  (let* ((attrs (xide-hud--sample))
         (looks (mapcar #'xide-agent-look xide--agents))
         (count (lambda (&rest which) (seq-count (lambda (look) (memq look which)) looks)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting)) (nh (funcall count 'offline 'held))
         (ne (funcall count 'error))
         (a (xide-active-agent))
         (rss (alist-get 'rss attrs))
         (quota (delq nil (list (xide-hud--quota "5H " :five-hour) (xide-hud--quota "WK " :seven-day)))))
    (cons
     (delq nil
           (list
            (concat (xide-logo nil 1.4)
                    (xide-hud--label "  AGENT COCKPIT ")
                    (xide-sans (concat " v" xide-version) :foreground (xide-c 'faint)))
            (concat (xide-hud--label "FLEET ")
                    (xide-p (format "%d active" (length xide--agents)) 'fg :weight 'bold)
                    (if (> nw 0) (xide-p (format "  ▶ %d" nw) (xide-sem 'busy)) "")
                    (if (> nh 0) (xide-p (format "  ◷ %d" nh) (xide-sem 'attn)) "")
                    (if (> nq 0) (xide-p (format "  ⚠ %d" nq) (xide-sem 'attn) :weight 'bold) ""))
            (and a (concat (xide-hud--label "PTY ")
                           (xide-p (xide-truncate (xide-agent-name a) 18) 'fg)))
            (and (bound-and-true-p xide-project)
                 (concat (xide-hud--label "⌂ ")
                         (if (cdr xide-projects) (concat (xide-project-mark xide-project) " ") "")
                         (xide-p (xide-project-name) 'fg)
                         (if (cdr xide-projects)
                             (xide-p (format " +%d" (1- (length xide-projects))) 'dim)
                           "")))))
     (delq nil
           (list
            (if (> ne 0) (xide-p (format "SYS %d ERR" ne) (xide-sem 'err) :weight 'bold)
              (concat (xide-hud--quiet "SYS ") (xide-p "OK" (xide-mix (xide-sem 'ok) 'dim 0.35))))
            (and quota (string-join quota "  "))
            (concat (xide-hud--quiet "CPU ")
                    (xide-p (if xide-hud--cpu-pct (format "%d%%" (round xide-hud--cpu-pct)) "--") 'dim))
            (concat (xide-hud--quiet "MEM ")
                    (xide-p (if rss (format "%dMB" (round (/ rss 1024.0))) "--") 'dim))
            (xide-hud--quiet (format "Emacs %s" emacs-version)))))))

(declare-function xide-cc-quota-of "xide-claude-code")

(defun xide-hud--quota (label window)
  "How much of your plan's WINDOW is used, after LABEL; nil when that is not known.
All of it: also when it is reset."
  (pcase (and (bound-and-true-p xide-cc-quota) (xide-cc-quota-of window))
    (`(,used . ,reset)
     (concat (xide-hud--quiet label)
             (xide-p (concat (format "%d%%" (round (* 100 used)))
                             (and reset (>= used 1) (concat " ↻ " (xide-format-clock reset))))
                     (if (> used 0.8) (xide-sem 'attn) 'dim))))))

(defun xide-hud--quiet (s)
  "S as a telemetry label: a step under the fleet's, seldom looked at."
  (xide-sans s :foreground (xide-c 'faint)))

(defun xide-hud--label (s)
  "S as a quiet HUD label, in the title font."
  (xide-sans s :foreground (xide-c 'dim)))

(defun xide-hud--render ()
  "Render the HUD: brand and fleet on the left, telemetry against the right
edge, air in between.  When it does not fit, telemetry goes first (from
its right end), then the fleet's segments from the end."
  (let* ((w (xide-ui-width))
         (air (propertize " \n" 'face '(:height 0.45)))
         (segs (xide-hud--segments))
         (left (car segs)) (right (cdr segs))
         (sep "     ")
         (width (lambda () (+ (xide-ui-text-cols (string-join left sep))
                              (if right (+ 6 (xide-ui-text-cols (string-join right sep))) 0)))))
    (while (and right (> (funcall width) (- w 3)))
      (setq right (butlast right)))
    (while (and (cdr left) (> (funcall width) (- w 3)))
      (setq left (butlast left)))
    (insert air " "
            (string-join left sep)
            (if right
                (let ((r (string-join right sep)))
                  (concat (xide-align (+ 2 (xide-ui-text-cols r)) t) r))
              "")
            "\n" (string-trim-right air "\n"))))

(defvar xide-hud--timer nil)

(defun xide-hud--tick ()
  "Draw the HUD again: once a minute while nobody works, nor you.
What agents do and what you choose shows in it at once anyway."
  (when (and (xide-panel-visible-p 'hud)
             (or (xide--busy-p)
                 (< (float-time (or (current-idle-time) 0)) 10)
                 (> (- (float-time) (alist-get 'hud xide--rendered-at 0)) 60)))
    (xide-invalidate-later 'hud)))

(defun xide-hud-start ()
  "Refresh the HUD periodically."
  (unless xide-hud--timer
    (setq xide-hud--timer (run-with-timer xide-hud-interval xide-hud-interval #'xide-hud--tick))))

(defun xide-hud-stop ()
  "Stop refreshing the HUD."
  (when xide-hud--timer (cancel-timer xide-hud--timer) (setq xide-hud--timer nil)))

(provide 'xide-hud)
;;; xide-hud.el ends here
