;;; xide-demo-claude.el --- XIDE on your Claude Code subscription  -*- lexical-binding: t; -*-

;; Usage:  emacs -Q -l demo/xide-demo-claude.el
;;
;; Real Claude Code (your claude.ai Pro/Max login, no API key) on a
;; throw-away project "shop".  Two agents on the haiku model, to keep
;; quota use small:
;;   fix-test   edit mode, effort low - stops for your approval (y)
;;   add-docs   smart mode, effort medium - Claude Code's safety check
;;              decides what runs without asking
;; Click the model / mode / ⚡effort chips in the chat header to change them.
;; Your real ~/.emacs.d/xide is not touched.

(add-to-list 'load-path (expand-file-name "../lisp" (file-name-directory (or load-file-name buffer-file-name))))
(require 'xide)

(setq inhibit-startup-screen t)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(set-face-attribute 'default nil :height 130)
(fido-vertical-mode 1)
(context-menu-mode 1)
(toggle-frame-maximized)

(setq xide-data-directory (file-name-as-directory (make-temp-file "xide-claude-demo-data" t))
      xide-default-provider 'claude-code
      xide-default-model "haiku")

(defun xide-demo-claude--repo ()
  (let ((dir (file-name-as-directory (expand-file-name "shop" (make-temp-file "xide-claude-demo" t)))))
    (make-directory dir t)
    (let ((default-directory dir))
      (dolist (f '(("cart.py" . "def total(items):\n    \"\"\"Sum of price * qty.\"\"\"\n    return sum(i['price'] for i in items)\n\n\ndef discount(amount, pct):\n    return amount - amount * pct / 100\n")
                   ("test_cart.py" . "from cart import total\n\n\ndef test_total():\n    assert total([{'price': 2, 'qty': 3}]) == 6\n")
                   ("README.md" . "# shop\n")))
        (with-temp-file (car f) (insert (cdr f))))
      (dolist (args '(("init" "-q" "-b" "main") ("add" ".") ("commit" "-q" "-m" "init")))
        (apply #'call-process "git" nil nil nil "-c" "user.email=demo@xide" "-c" "user.name=demo" args)))
    (xide-dir dir)))

(let ((repo (xide-demo-claude--repo)))
  (xide repo)
  (run-with-timer
   2 nil
   (lambda ()
     (let ((a1 (xide-new-agent repo "main" "fix-test"))
           (a2 (xide-new-agent repo "main" "add-docs")))
       (setf (xide-agent-mode a1) 'edit (xide-agent-effort a1) 'low
             (xide-agent-mode a2) 'smart (xide-agent-effort a2) 'medium)
       (xide-agent-send a1 "test_cart.py fails: total() ignores qty. Fix total() in cart.py. Keep the reply to one sentence.")
       (xide-agent-send a2 "Add a one-line docstring to discount() in cart.py. Keep the reply to one sentence.")
       (xide-select-agent a1)
       (xide-display-main (find-file-noselect (expand-file-name "cart.py" repo)))
       (message "XIDE on Claude Code: fix-test asks for approval (y); click model / mode / ⚡effort in the chat header")))))

;;; xide-demo-claude.el ends here
