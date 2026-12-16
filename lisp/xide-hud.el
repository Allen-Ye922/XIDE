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
  (xide-ui-setup-buffer)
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
  "The HUD's segments, left to right."
  (let* ((attrs (xide-hud--sample))
         (count (lambda (s) (seq-count (lambda (a) (eq (xide-agent-status a) s)) xide--agents)))
         (nw (funcall count 'working)) (nq (funcall count 'waiting))
         (ne (funcall count 'error))
         (a (xide-active-agent))
         (q (and (boundp 'xide-cc-quota) xide-cc-quota))
         (rss (alist-get 'rss attrs)))
    (delq nil
          (list
           (concat (xide-p "⚡ " 'amber)
                   (xide-grad "XIDE // CYBER-COCKPIT" 'magenta 'cyan :weight 'bold)
                   (xide-p (concat " v" xide-version) 'dim))
           (concat (xide-p "FLEET: " 'dim)
                   (xide-p (format "%d ACTIVE" (length xide--agents)) 'fg :weight 'bold)
                   (if (> nw 0) (xide-p (format "  ▶%d" nw) 'cyan) "")
                   (if (> nq 0) (xide-p (format "  ⚠%d" nq) (xide-pulse 'red 'magenta 12) :weight 'bold) ""))
           (and a (concat (xide-p "[" 'faint)
                          (xide-p (format "PTY: %s" (xide-truncate (xide-agent-name a) 18)) 'magenta)
                          (xide-p "]" 'faint)))
           (and (bound-and-true-p xide-project)
                (concat (xide-p "⌂ " 'dim) (xide-p (xide-project-name) 'fg)))
           (if (> ne 0) (xide-p (format "SYS: %d ERR" ne) 'red :weight 'bold)
             (concat (xide-p "SYS: " 'dim) (xide-p "OK" 'lime :weight 'bold)))
           (and q (plist-get q :five-hour)
                (concat (xide-p "5H: " 'dim)
                        (xide-p (format "%d%%" (round (* 100 (plist-get q :five-hour))))
                                (if (> (plist-get q :five-hour) 0.8) 'red 'fg))
                        (if (plist-get q :seven-day)
                            (concat (xide-p " · WK: " 'dim)
                                    (xide-p (format "%d%%" (round (* 100 (plist-get q :seven-day))))
                                            (if (> (plist-get q :seven-day) 0.8) 'red 'fg)))
                          "")))
           (concat (xide-p "CPU: " 'dim)
                   (xide-p (if xide-hud--cpu-pct (format "%d%%" (round xide-hud--cpu-pct)) "--") 'fg))
           (concat (xide-p "MEM: " 'dim)
                   (xide-p (if rss (format "%dMB" (round (/ rss 1024.0))) "--") 'fg))
           (xide-p (format "EMACS %s" emacs-version) 'violet)))))

(defun xide-hud--render ()
  "Render the HUD: a gradient frame around one line of segments."
  (let* ((w (xide-ui-width))
         (edge (lambda (l r)
                 (concat " " (xide-grad (concat l (make-string (max 0 (- w 3)) ?━) r)
                                        'magenta 'cyan)
                         "\n"))))
    (insert (funcall edge "┏" "┓"))
    (insert " " (xide-p "┃" 'magenta) " "
            (let ((segs (xide-hud--segments)) (sep (xide-p " │ " 'edge)))
              ;; zoomed in or narrow: drop segments from the end until it fits
              (while (and (cdr segs) (> (string-width (mapconcat #'identity segs sep)) (- w 5)))
                (setq segs (butlast segs)))
              (mapconcat #'identity segs sep))
            (xide-align (1- w)) (xide-p "┃" 'cyan) "\n")
    (insert (string-trim-right (funcall edge "┗" "┛") "\n"))))

(defvar xide-hud--timer nil)

(defun xide-hud--tick ()
  (when (xide-panel-visible-p 'hud) (xide-invalidate 'hud)))

(defun xide-hud-start ()
  "Refresh the HUD periodically."
  (unless xide-hud--timer
    (setq xide-hud--timer (run-with-timer xide-hud-interval xide-hud-interval #'xide-hud--tick))))

(provide 'xide-hud)
;;; xide-hud.el ends here
