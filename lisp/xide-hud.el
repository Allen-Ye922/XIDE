;;; xide-hud.el --- Cockpit HUD bar  -*- lexical-binding: t; -*-

;;; Commentary:
;; The strip across the top of the cockpit: brand, fleet size and
;; states, the focused agent, plan quota, and the health of this Emacs
;; (CPU from the change in its CPU time, memory from its resident set).
;; It re-renders every `xide-hud-interval' seconds while visible.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)

(defvar xide-cc-quota)

(defcustom xide-hud-interval 2.0
  "Seconds between HUD refreshes."
  :group 'xide
  :type 'number)

(define-derived-mode xide-hud-mode special-mode "XIDE-HUD"
  "Status strip of the XIDE cockpit."
  (xide-ui-setup-buffer 'hud)
  (setq-local line-spacing nil)
  (setq-local mode-line-format nil)
  (setq-local header-line-format nil)
  (setq-local cursor-type nil))

(defvar xide-hud--cpu nil "Last sample: (WALL-SECONDS . CPU-SECONDS).")
(defvar xide-hud--cpu-pct nil "CPU use of this Emacs since the last sample, in percent.")

(defun xide-hud--sample ()
  "Update `xide-hud--cpu-pct'; return the attributes of this Emacs."
  (let* ((attrs (ignore-errors (process-attributes (emacs-pid))))
         (cpu (and (alist-get 'time attrs) (float-time (alist-get 'time attrs))))
         (now (float-time)))
    (when cpu
      (when (and xide-hud--cpu (> (- now (car xide-hud--cpu)) 0.5))
        (setq xide-hud--cpu-pct
              (* 100 (/ (- cpu (cdr xide-hud--cpu)) (- now (car xide-hud--cpu))))))
      (when (or (null xide-hud--cpu) (> (- now (car xide-hud--cpu)) 0.5))
        (setq xide-hud--cpu (cons now cpu))))
    attrs))

(defun xide-hud--segments ()
  "The HUD's segments: (LEFT . RIGHT), each a list, left to right.
LEFT is the brand and the fleet, RIGHT the system's telemetry."
  (let* ((attrs (xide-hud--sample))
         (count (lambda (s) (seq-count (lambda (a) (eq (xide-agent-status a) s)) xide--agents)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting))
         (ne (funcall count 'error))
         (a (xide-active-agent))
         (q (and (boundp 'xide-cc-quota) xide-cc-quota))
         (rss (alist-get 'rss attrs)))
    (cons
     (delq nil
           (list
            (concat (xide-logo nil 1.4)
                    (xide-hud--label "  AGENT COCKPIT ")
                    (xide-sans (concat " v" xide-version) :foreground (xide-c 'faint)))
            (concat (xide-hud--label "FLEET ")
                    (xide-p (format "%d active" (length xide--agents)) 'fg :weight 'bold)
                    (if (> nw 0) (xide-p (format "  ▶ %d" nw) (xide-sem 'busy)) "")
                    (if (> nq 0) (xide-p (format "  ⚠ %d" nq) (xide-sem 'attn) :weight 'bold) ""))
            (and a (concat (xide-hud--label "PTY ")
                           (xide-p (xide-truncate (xide-agent-name a) 18) 'fg)))
            (and (bound-and-true-p xide-project)
                 (concat (xide-hud--label "⌂ ") (xide-p (xide-project-name) 'fg)))))
     (delq nil
           (list
            (if (> ne 0) (xide-p (format "SYS %d ERR" ne) (xide-sem 'err) :weight 'bold)
              (concat (xide-hud--label "SYS ") (xide-p "OK" (xide-sem 'ok) :weight 'bold)))
            (and q (plist-get q :five-hour)
                 (concat (xide-hud--label "5H ")
                         (xide-p (format "%d%%" (round (* 100 (plist-get q :five-hour))))
                                 (if (> (plist-get q :five-hour) 0.8) (xide-sem 'attn) 'fg))
                         (if (plist-get q :seven-day)
                             (concat (xide-hud--label "  WK ")
                                     (xide-p (format "%d%%" (round (* 100 (plist-get q :seven-day))))
                                             (if (> (plist-get q :seven-day) 0.8) (xide-sem 'attn) 'fg)))
                           "")))
            (concat (xide-hud--label "CPU ")
                    (xide-p (if xide-hud--cpu-pct (format "%d%%" (round xide-hud--cpu-pct)) "--") 'fg))
            (concat (xide-hud--label "MEM ")
                    (xide-p (if rss (format "%dMB" (round (/ rss 1024.0))) "--") 'fg))
            (xide-hud--label (format "Emacs %s" emacs-version)))))))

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
  (when (xide-panel-visible-p 'hud) (xide-invalidate 'hud)))

(defun xide-hud-start ()
  "Refresh the HUD periodically."
  (unless xide-hud--timer
    (setq xide-hud--timer (run-with-timer xide-hud-interval xide-hud-interval #'xide-hud--tick))))

(provide 'xide-hud)
;;; xide-hud.el ends here
