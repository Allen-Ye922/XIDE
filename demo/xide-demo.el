;;; xide-demo.el --- Try XIDE without an API key  -*- lexical-binding: t; -*-

;; Usage:  emacs -Q -l demo/xide-demo.el
;;
;; Starts a local mock model, creates two throw-away products ("billing"
;; and "shop-api"), and opens XIDE on both: billing with three agents on
;; three branches, in different states, and shop-api with an agent saved
;; by an earlier session.  Each project has its own section in the fleet
;; (TAB on its title folds it).  Your real ~/.emacs.d/xide is not touched.

(load (expand-file-name "xide-demo-env.el" (file-name-directory (or load-file-name buffer-file-name))))

(setq xide-data-directory (file-name-as-directory (make-temp-file "xide-demo-data" t)))

(defun xide-demo--git (&rest args)
  (apply #'call-process "git" nil nil nil "-c" "user.email=demo@xide" "-c" "user.name=demo" args))

(defun xide-demo--repo (name)
  "A throw-away git repository called NAME."
  (let ((dir (file-name-as-directory (expand-file-name name (make-temp-file "xide-demo" t)))))
    (make-directory dir t)
    (let ((default-directory dir))
      (dolist (f '(("hello.py" . "import os\n\n\nclass Greeter:\n    def greet(self, who):\n        return f\"hi {who}\"\n\n\ndef answer():\n    x = 0\n    return 1\n")
                   ("src/api/server.py" . "def handle(req):\n    return 200\n")
                   ("src/api/routes.py" . "ROUTES = []\n")
                   ("src/core/model.py" . "class Model:\n    pass\n")
                   ("src/ui/app.js" . "export function render() {\n  return null;\n}\n")
                   ("tests/test_hello.py" . "from hello import answer\n\ndef test_answer():\n    assert answer() == 2\n")
                   ("README.md" . "# demo\n")))
        (make-directory (file-name-directory (expand-file-name (car f))) t)
        (with-temp-file (car f) (insert (cdr f))))
      (xide-demo--git "init" "-q" "-b" "main")
      (xide-demo--git "add" ".")
      (xide-demo--git "commit" "-q" "-m" "init project")
      (with-temp-file "src/core/model.py" (insert "class Model:\n    name = 'm'\n"))
      (xide-demo--git "commit" "-q" "-am" "add model name")
      (xide-demo--git "branch" "feature/invoice-pdf")
      (xide-demo--git "branch" "fix/rounding"))
    (xide-dir dir)))

(let* ((billing (xide-demo--repo "billing"))
       (shop (xide-demo--repo "shop-api")))
  ;; shop-api: a finished agent saved by an earlier session
  (xide-agent-save (xide-agent-create :name "add-cart" :root shop :home shop
                                      :provider 'mock :model "mock-a"))
  (setq xide--agents nil)
  ;; this XIDE works on billing
  (xide billing)
  (let* ((top (xide--repo-top billing))
         (a1 (xide-new-agent (xide--worktree-add top (xide--new-worktree-dir top "fix/rounding") "fix/rounding")
                             "fix/rounding" "fix-return"))
         (a2 (xide-new-agent billing "main" "auto-refactor"))
         (a3 (xide-new-agent (xide--worktree-add top (xide--new-worktree-dir top "feature/invoice-pdf")
                                                 "feature/invoice-pdf")
                             "feature/invoice-pdf" "slow-worker")))
    (setf (xide-agent-mode a1) 'edit
          (xide-agent-mode a2) 'auto
          (xide-agent-mode a3) 'auto
          (xide-agent-model a3) "mock-slow")
    ;; edit mode: stops and waits for your approval of edit_file
    (xide-agent-send a1 "test_answer is failing - fix the return value of answer()")
    ;; auto mode: runs to completion, leaving a feature map + git diff
    (xide-agent-send a2 "make answer() return 2")
    ;; slow model: you can watch it stream and work for ~15s
    (xide-agent-send a3 "fix the return value of answer()")
    ;; a second project, in the same XIDE
    (xide-open-project shop)
    (run-with-timer
     1.5 nil                            ; by then fix-return has something to approve
     (lambda ()
       (xide-select-agent a2)
       ;; the cockpit keeps the main window for the console
       (unless (xide-cockpit-p)
         (xide-display-main (find-file-noselect (expand-file-name "hello.py" (xide-agent-root a2)))))
       (message "XIDE demo on billing: fix-return awaits approval (C-c C-y).  C-c a n new agent, C-c a o open another project")))))

;;; xide-demo.el ends here
