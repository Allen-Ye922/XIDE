;;; xide-demo-env.el --- Demo environment: mock model, demo look  -*- lexical-binding: t; -*-

;; Loaded by xide-demo.el, and by every extra XIDE the demo opens with
;; `xide-open-project' (C-c a o), so those get the mock model too.

(defvar xide-demo--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))
(add-to-list 'load-path (expand-file-name "lisp" xide-demo--root))
(require 'xide)

(setq inhibit-startup-screen t)
(global-set-key (kbd "C-c a") 'xide-command-map)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(global-hl-line-mode 1)
(context-menu-mode 1)
(fido-vertical-mode 1)
(when (display-graphic-p)
  (set-face-attribute 'default nil :height 130)
  (toggle-frame-maximized))

;;;; Mock model server

(defvar xide-demo--port nil)
(let ((out "")
      ;; it thinks for a moment, as a real one does: one that answers at
      ;; once changes files before git has seen how they were (see "Taking
      ;; back a turn" in the README)
      (process-environment (cons "XIDE_MOCK_THINK=0.5" process-environment)))
  (make-process :name "xide-mock" :noquery t
                :command (list "python3" "-u" (expand-file-name "test/mock_server.py" xide-demo--root))
                :filter (lambda (_p s) (setq out (concat out s))))
  (let ((end (+ (float-time) 10)))
    (while (and (not (string-match "\\([0-9]+\\)" out)) (< (float-time) end))
      (accept-process-output nil 0.05)))
  (setq xide-demo--port (string-to-number (match-string 1 out))))

(add-to-list 'xide-providers
             `(mock :name "Mock (demo)" :protocol anthropic
                    :url ,(format "http://127.0.0.1:%d" xide-demo--port)
                    :no-auth t :models ("mock-a" "mock-slow")))
(add-to-list 'xide-model-prices '("mock-a" 3.0 15.0))
(add-to-list 'xide-model-prices '("mock-slow" 3.0 15.0))
(setq xide-default-provider 'mock xide-default-model "mock-a")

;; Extra XIDEs opened from the demo start from this same environment.
(setq xide-spawn-arguments
      (list "-Q" "-l" (expand-file-name "demo/xide-demo-env.el" xide-demo--root)))

;;; xide-demo-env.el ends here
