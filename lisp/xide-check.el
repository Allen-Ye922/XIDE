;;; xide-check.el --- XIDE runs the project's check  -*- lexical-binding: t; -*-

;;; Commentary:

;; A project can have a check: a command that tells whether it is in
;; order, `make test' say.  You give it once, with C-c a !, which also runs
;; it on the work of the focused agent.  From then on XIDE runs it by
;; itself after each turn in which an agent of the project changed files.
;; When it fails, the agent gets the end of its output, and after that turn
;; it runs again (see xide-pipeline.el).  No model has a part in it: a
;; check that passes costs no tokens.
;;
;; It is not to be felt in Emacs, however much it does and prints.  It
;; gives way to other programs (`nice'), writes into a file that nobody
;; reads in the meantime, and one check runs at a time.
;;
;; The files hold still while it runs: it waits until no agent is at work
;; in its folder, and begins anew when one goes on there.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)
(require 'xide-pipeline)
(require 'xide-undo)
(require 'compile)

(declare-function xide-chat--link "xide-chat")
(declare-function xide-float-show "xide-float")
(declare-function xide-float-close "xide-float")
(declare-function xide-mission-continue "xide-mission")

(defcustom xide-check-timeout 600
  "Seconds that the check of a project may take.
Then it is stopped, and has failed."
  :group 'xide
  :type 'natnum)

(defcustom xide-check-parallel 1
  "How many checks may run at a time, of agents that have folders of their own.
The others wait for their turn."
  :group 'xide
  :type 'natnum)

(defcustom xide-check-output-limit 12000
  "Characters of a failed check's output that the agent gets, from its end."
  :group 'xide
  :type 'natnum)

(defvar xide-check--max-log (* 100 1024 1024) "Bytes of output after which a check is stopped.")

;;;; The command

(defvar xide-check--history nil "Commands that you gave.")

(defun xide-check--guess (dir)
  "A command that may check the project in the folder DIR, or nil."
  (let* ((there (lambda (name) (file-exists-p (expand-file-name name dir))))
         (says (lambda (name re)
                 (when (funcall there name)
                   (with-temp-buffer
                     (ignore-errors (insert-file-contents (expand-file-name name dir) nil 0 500000))
                     (re-search-forward re nil t))))))
    (cond ((seq-some (lambda (name) (funcall says name "^test[ \t]*:")) '("GNUmakefile" "makefile" "Makefile")) "make test")
          ;; (what `npm init' writes is none)
          ((funcall says "package.json" "\"test\"[ \t]*:[ \t]*\"\\(?:[^e]\\|e[^c]\\)")
           ;; some would wait for changes, else, for ever
           (concat "CI=true " (cond ((funcall there "pnpm-lock.yaml") "pnpm") ((funcall there "yarn.lock") "yarn") (t "npm")) " test"))
          ((funcall there "Cargo.toml") "cargo test")
          ((funcall there "go.mod") "go test ./...")
          ((funcall there "gradlew") "./gradlew test")
          ((or (seq-some there '("pytest.ini" "conftest.py" "tests/conftest.py")) (funcall says "pyproject.toml" "pytest")) "pytest"))))

(defun xide-check-ask (home)
  "Ask for the command that checks the project HOME, and keep it.
Return it, or nil when you give none."
  (let* ((now (xide-project-get home :check))
         (command (string-trim (read-string (format "Command that checks %s, in the agent's folder (empty: none): "
                                                    (xide-project-name home))
                                            (or now (xide-check--guess home)) 'xide-check--history))))
    (when (string-empty-p command) (setq command nil))
    (unless (equal command now)
      (xide-project-put home :check command)
      ;; what was changed before this is no reason to run it
      (dolist (a xide--agents)
        (when (and (equal (xide-agent-home a) home) (not (xide-agent-parent a)))
          (xide-pipeline--put a :edits (xide-agent-edit-count a) :due nil))))
    command))

(defun xide-check--target (agent)
  "Whose work is checked for AGENT: that of its parent, when they share a folder."
  (let ((parent (xide-agent-parent-agent agent)))
    (if (and parent (equal (xide-agent-root parent) (xide-agent-root agent))) (xide-check--target parent) agent)))

;;;###autoload
(defun xide-check (agent &optional change)
  "Run the check of the project on the work of AGENT, the focused one.
In the fleet, that is the one at point.  The first time you are asked for
the command, `make test' say.  From then on XIDE also runs it by itself,
after each turn in which an agent of the project changed files, and sends
the agent the end of its output when it fails.

With a prefix argument, CHANGE, give another command, or none: that ends
it.  \\[xide-set-auto-pipeline] turns it off for one agent.

What fails when you run it is only shown to you, with a link that sends
it to the agent."
  (interactive (list (xide-check--target (or (xide--agent-here) (user-error "No agent"))) current-prefix-arg))
  (let* ((home (xide-agent-home agent)) (had (xide-check-command agent)) (name (xide-agent-name agent))
         (command (if (or change (not had)) (xide-check-ask home) had)))
    (cond ((and (not command) had) (message "%s is not checked any more" (xide-project-name home)))
          ((not command) (user-error "No command, no check"))
          ((xide-pipeline--checks-p agent) (user-error "%s's work is being checked" name))
          (t (xide-pipeline-start agent '(check) t)
             (message "%s%s" (if (eq (xide-agent-status agent) 'working) (format "%s: %s, once its turn is over" name command)
                               (format "%s: %s" name command))
                      (if (equal command had) ""
                        (format " - and from now on after each turn that changes files in %s" (xide-project-name home))))))))

;;;; Running it
;;
;; `xide-checks' has a plist for each check that runs or waits:
;;
;; :agent    whose work it is about; nil once nobody wants to know any more
;; :then     a function that is told how it went
;; :dir      the folder that it runs in
;; :process  there while it runs; `none' when it could not begin
;; :since    when it began (`float-time')
;; :ticks    how often `xide-check--tick' has seen it run
;; :again    it was stopped because the files changed, and begins anew
;; :stopped  why it was stopped for good
;;
;; How it went is a plist as well, which the agent keeps in its pipeline:
;; :command, :since and how long it :took, its exit :code, nil when it was
;; :stopped, which says why, and :broken when it could not run at all.

(defvar xide-check--timer nil "Looks at the checks that run, now and then.")

(defun xide-check-start (agent then)
  "Run the project's check on AGENT's work, when its turn comes.
THEN is told how it went: see the comment above."
  (setq xide-checks (append xide-checks (list (list :agent agent :then then :dir (xide-dir (xide-agent-work-dir agent))))))
  (add-hook 'xide-agent-event-functions #'xide-check--on-event t)
  (xide-check--go))

(defun xide-check-stop (agent)
  "AGENT's check is not wanted any more."
  (dolist (check (copy-sequence xide-checks))
    (when (eq (plist-get check :agent) agent)
      (plist-put check :agent nil)
      (plist-put check :then nil)
      (if (process-live-p (plist-get check :process)) (xide-check--interrupt check)
        (setq xide-checks (delq check xide-checks)))))
  (xide-check--go))

(defun xide-check--go ()
  "Begin with the checks whose turn it is."
  (dolist (check (copy-sequence xide-checks))
    (when (and (memq check xide-checks) (not (plist-get check :process))
               (< (seq-count (lambda (c) (plist-get c :process)) xide-checks) (max 1 xide-check-parallel))
               (not (xide-check--in-the-way (plist-get check :dir))))
      (xide-check--run check)))
  (let ((runs (seq-some (lambda (c) (plist-get c :process)) xide-checks)))
    (cond ((and runs (not xide-check--timer)) (setq xide-check--timer (run-at-time 5 5 #'xide-check--tick)))
          ((and xide-check--timer (not runs)) (cancel-timer xide-check--timer) (setq xide-check--timer nil))))
  (unless xide-checks (remove-hook 'xide-agent-event-functions #'xide-check--on-event)))

(defun xide-check--at-p (agent dir)
  "Non-nil when AGENT may change files in the folder DIR, or in one around it."
  (and (not (eq (xide-agent-mode agent) 'chat)) (not (xide-agent-read-only-p agent)) (not (eq (xide-agent-role agent) 'lead))
       (let ((root (xide-dir (xide-agent-root agent)))) (or (string-prefix-p root dir) (string-prefix-p dir root)))))

(defun xide-check--in-the-way (dir)
  "Non-nil while a check in the folder DIR has to wait.
One is running there, or an agent is at work there.  One that waits, for
you or for a usage limit, leaves the files as they are; and what the check
writes is not to be taken for its work, by `xide-undo'."
  (or (seq-some (lambda (c) (and (plist-get c :process) (equal (plist-get c :dir) dir))) xide-checks)
      (seq-some (lambda (a) (and (pcase (xide-agent-look a) ('working t) ((or 'waiting 'offline 'held) nil) (_ (xide-undo--open a)))
                                 (xide-check--at-p a dir)))
                xide--agents)))

;; The shell stays until the command is over (`exit' sees to it that it does
;; not become that command): it has the pipe to Emacs open.  Were that closed
;; while the process lives, Emacs would look at it over and over again, and
;; take all of a processor for that.
(defconst xide-check--script "nice -n 10 \"$0\" \"$@\" </dev/null >\"$XIDE_CHECK_LOG\" 2>&1; exit $?"
  "What the shell runs, given the program and its arguments: that command.
It gives way to other programs, and writes into a file.")

(defun xide-check--path ()
  "PATH for a check: that of Emacs, and then where programs often are.
An Emacs that was started from the Dock of a Mac knows few places."
  (let ((path (or (getenv "PATH") "")))
    (dolist (dir '("~/.local/bin" "~/.cargo/bin" "/opt/homebrew/bin" "/usr/local/bin") path)
      (let ((dir (expand-file-name dir)))
        (when (and (file-directory-p dir) (not (member dir (split-string path path-separator))))
          (setq path (concat path path-separator dir)))))))

(defun xide-check--run (check)
  "Begin with CHECK."
  (let* ((agent (plist-get check :agent)) (dir (plist-get check :dir)) (command (xide-check-command agent))
         (log (xide-check-log agent)))
    (setq check (plist-put (plist-put (plist-put check :since (float-time)) :ticks 0) :command command))
    (condition-case err
        (progn
          (unless command (error "the project has no command for it any more"))
          (unless (file-directory-p dir) (error "%s is not there" (abbreviate-file-name dir)))
          ;; what a test prints is for you alone
          (with-file-modes #o600 (let ((coding-system-for-write 'utf-8-unix)) (write-region "" nil log nil 'silent)))
          (let ((default-directory dir)
                (process-environment (append (list (concat "XIDE_CHECK_LOG=" log) (concat "PATH=" (xide-check--path))) process-environment)))
            (plist-put check :process
                       (make-process :name "xide-check" :noquery t :connection-type 'pipe
                                     :command (list "/bin/sh" "-c" xide-check--script shell-file-name shell-command-switch command)
                                     :sentinel (lambda (p _) (unless (process-live-p p) (xide-check--ended check p))))))
          (xide-agent--emit agent 'pipeline))
      (error (plist-put check :process 'none)
             (run-at-time 0 nil #'xide-check--over check :broken (error-message-string err))))))

(defun xide-check--ended (check process)
  "The PROCESS of CHECK has ended."
  (when (memq check xide-checks)
    ;; what it had started, and left behind when it was stopped
    (when (or (plist-get check :again) (plist-get check :stopped) (null (plist-get check :agent))) (xide--kill process))
    (cond ((null (plist-get check :agent)) (setq xide-checks (delq check xide-checks)) (xide-check--go))
          ((plist-get check :again)
           (plist-put check :process nil)
           (plist-put check :again nil)
           (xide-agent--emit (plist-get check :agent) 'pipeline)
           (xide-check--go))
          ((plist-get check :stopped) (xide-check--over check :stopped (plist-get check :stopped)))
          (t (let ((code (process-exit-status process)))
               (apply #'xide-check--over check :code code
                      ;; the shell says so; `make' has codes of its own
                      (pcase code
                        (126 '(:broken "it may not be run (exit code 126)"))
                        (127 '(:broken "a command was not found (exit code 127)")))))))))

(defun xide-check--over (check &rest how)
  "CHECK is over: say HOW it went to who wants to know."
  (when (memq check xide-checks)
    (setq xide-checks (delq check xide-checks))
    (let ((since (or (plist-get check :since) (float-time))) (then (plist-get check :then)))
      (unwind-protect
          (when then
            (funcall then (append (list :command (plist-get check :command) :since since :took (- (float-time) since)) how)))
        (xide-check--go)))))

(defun xide-check--interrupt (check)
  "End the process of CHECK as \\`C-c' would, and for good if that does not do.
It has some time to tidy up: to stop a server that the tests use, say."
  (let ((p (plist-get check :process)))
    (when (process-live-p p)
      (let ((started (xide--started p)))
        (interrupt-process p)
        ;; what has a group of its own, as `timeout' has, hands it on
        (pcase-dolist (`(,id . ,its) started)
          (when (eql id (alist-get 'pgrp its)) (ignore-errors (signal-process id 'SIGINT)))))
      (run-at-time 5 nil (lambda () (when (process-live-p p) (xide--kill p)))))))

(defun xide-check-gone (dirs)
  "End the checks in DIRS, or below, at once: these folders go now.
What still wrote there would leave half of them behind."
  (let ((dirs (mapcar #'xide-dir dirs)) (end (+ (float-time) 1)) killed)
    (dolist (check (copy-sequence xide-checks))
      (when (seq-some (lambda (dir) (string-prefix-p dir (plist-get check :dir))) dirs)
        (when (processp (plist-get check :process))
          (push (plist-get check :process) killed)
          (xide--kill (car killed)))
        (xide-check--over check :stopped "its folder is gone")))
    ;; (a signal needs a moment, and so does each look)
    (while (and (seq-some #'xide--started killed) (< (float-time) end)))))

(defun xide-check--tick ()
  "Stop the checks that take too long, or print without end.
Time in which the computer sleeps does not count."
  (dolist (check xide-checks)
    (when (and (process-live-p (plist-get check :process)) (not (plist-get check :again)) (not (plist-get check :stopped)))
      (plist-put check :ticks (1+ (plist-get check :ticks)))
      (when-let* ((agent (plist-get check :agent))
                  (why (cond ((>= (* 5 (plist-get check :ticks)) xide-check-timeout)
                              (concat "stopped after " (xide-format-duration xide-check-timeout)))
                             ((> (or (file-attribute-size (file-attributes (xide-check-log agent))) 0) xide-check--max-log)
                              (format "stopped at %d MB of output" (/ xide-check--max-log 1048576))))))
        (plist-put check :stopped why)
        (xide-check--interrupt check)))))

(defun xide-check--on-event (agent event &rest args)
  "While there are checks: AGENT, at EVENT, is in their way, or no longer."
  (pcase event
    ((or (and 'tool-call (guard (xide-undo-acts-p agent (car args))))
         (and 'touched (guard (eq (nth 1 args) 'edit)))
         ;; you have allowed it what it waited for
         (and 'status (guard (and (eq (car args) 'working) (eq (xide-agent-look agent) 'working)
                                  (plist-get (xide-undo--open agent) :acted))))
         ;; or you changed its files yourself
         'undone)
     (dolist (check xide-checks)
       (when (and (process-live-p (plist-get check :process)) (plist-get check :agent)
                  (not (plist-get check :again)) (not (plist-get check :stopped))
                  (xide-check--at-p agent (plist-get check :dir)))
         (plist-put check :again t)
         (xide-check--interrupt check))))
    ('status (pcase (xide-agent-look agent)
               ('working)
               ((or 'waiting 'offline 'held) (run-at-time 0 nil #'xide-check--go))
               (_ (xide-undo-when-over agent (lambda (_) (xide-check--go))))))
    ((or 'destroyed 'unloaded) (run-at-time 0 nil #'xide-check--go))))

;;;; How it went

(defun xide-check--says (how)
  "What to say of a check that went HOW: make test · exit code 2 · 14s."
  (let ((time (xide-format-duration (or (plist-get how :took) 0))))
    (string-join (delq nil (list (xide-truncate (xide-agent-flat (or (plist-get how :command) "the check")) 60)
                                 (cond ((plist-get how :broken) (concat "could not run: " (plist-get how :broken)))
                                       ((plist-get how :stopped))
                                       ((not (eql (plist-get how :code) 0)) (format "exit code %s" (plist-get how :code))))
                                 (unless (or (plist-get how :broken) (plist-get how :stopped)) time)))
                 " · ")))

(defun xide-check-line (agent how &optional plain)
  "The line in AGENT's chat on its check, which went HOW; PLAIN: without links."
  (let ((good (eql (plist-get how :code) 0)))
    (concat (xide-p (if good "✔ " "✗ ") (xide-sem (if good 'ok 'err)) :weight 'bold)
            (xide-check--says how)
            (unless (or good plain)
              (concat (xide-chat--link "output" "Show what it printed" (lambda () (xide-check-show agent)))
                      (cond ((or (not (xide-pipeline--get agent :by-hand)) (plist-get how :broken)) nil)
                            ((xide-agent-mission agent)
                             (xide-chat--link "fix it in a new mission" "Go on from what this one has built; you can say more of it first"
                                              (lambda () (xide-check-send agent how))))
                            (t (xide-chat--link (format "send to %s" (xide-agent-name agent))
                                                "Have the agent fix that; then the check runs again"
                                                (lambda () (xide-check-send agent how))))))))))

(defun xide-check-send (agent how)
  "Have AGENT fix what its check, which you ran and which went HOW, has found.
For a mission that is the goal of a new one."
  (unless (memq agent xide--agents) (user-error "That agent is gone"))
  (unless (and (equal (plist-get how :since) (plist-get (xide-pipeline--get agent :check) :since))
               (eq (xide-pipeline--get agent :status) 'failed) (xide-pipeline--get agent :by-hand))
    (user-error "There is a newer check of %s's work, or it has this one" (xide-agent-name agent)))
  (if (xide-agent-mission agent) (xide-mission-continue agent (xide-check-report agent how))
    (when (memq (xide-agent-status agent) '(working waiting)) (user-error "%s is at work: send it after that" (xide-agent-name agent)))
    (xide-pipeline--put agent :status 'running :note nil :by-hand nil)
    (xide-pipeline--fix-round agent '(check))
    (message "%s: fix what fails" (xide-agent-name agent))))

(defun xide-check--tidy ()
  "Make the output in this buffer what one would see of it in a terminal."
  (goto-char (point-min))
  (while (search-forward "\r" nil t)
    (if (eq (char-after) ?\n) (delete-char -1)
      ;; written over, like a count that goes up
      (delete-region (line-beginning-position) (point))))
  (goto-char (point-min))
  (while (re-search-forward "\e\\(?:\\[[0-?]*[ -/]*[@-~]\\|\\][^\a\e\n]*\\(?:\a\\|\e\\\\\\)\\|[()#].\\|[^][()#]\\)\\|[\0-\b\v\f\x0e-\x1f\x7f]" nil t)
    (replace-match "" t t)))

(defun xide-check--insert (agent n)
  "Insert the last N characters or so of what AGENT's check has printed.
It begins with a line.  Return non-nil when that is not all of it."
  (let* ((log (xide-check-log agent)) (size (or (file-attribute-size (file-attributes log)) 0)) (from (max 0 (- size (* 3 n)))))
    (when (file-readable-p log)
      (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents log nil from size))
      (let ((cut (lambda (to)
                   (goto-char (max (point-min) to))
                   (forward-line 1)
                   ;; (it may be one long line)
                   (when (>= (point) (point-max)) (goto-char (max (point-min) to)))
                   (delete-region (point-min) (point))
                   t)))
        (let ((cutp (and (> from 0) (funcall cut (point-min)))))
          (xide-check--tidy)
          (goto-char (point-max))
          (skip-chars-backward " \t\n")
          (delete-region (point) (point-max))
          (if (> (buffer-size) n) (funcall cut (- (point-max) n)) cutp))))))

(defun xide-check-report (agent how)
  "What AGENT is told of its check, which went HOW: it has failed.
For a mission it is a goal."
  (with-temp-buffer
    (let* ((cut (xide-check--insert agent xide-check-output-limit)) (output (buffer-string)) (fence "```") (mission (xide-agent-mission agent)))
      (while (string-search fence output) (setq fence (concat fence "`")))
      (concat (format (if mission "Fix what this mission has built: the project's check, `%s`, fails (%s)."
                        "Report from your project's check: `%s` failed (%s).  XIDE ran it on your changes.")
                      (plist-get how :command)
                      (or (plist-get how :stopped)
                          (format "exit code %s, after %s" (plist-get how :code) (xide-format-duration (plist-get how :took)))))
              (if (string-empty-p output) "  It printed nothing."
                (format "  %s:\n\n%s\n%s\n%s"
                        (if cut (format "The end of its output, all of which is in %s" (xide-check-log agent)) "Its output")
                        fence output fence))
              (if mission "\n"
                (concat "\n\nFix what your changes broke; XIDE then runs the check again.  If it failed before them, too, or for a reason "
                        "that has nothing to do with them, change nothing and say so."))))))

;;;; Its output, to look at

(defvar xide-check-output-mode-map
  (let ((m (make-sparse-keymap)))
    ;; (also where a line has keys of its own)
    (define-key m [remap compile-goto-error] #'xide-check-visit)
    (define-key m (kbd "n") #'compilation-next-error)
    (define-key m (kbd "p") #'compilation-previous-error)
    (define-key m (kbd "g") #'xide-check-refresh)
    (define-key m (kbd "q") #'xide-float-close)
    m)
  "Keys in the output of a check.")

(defvar-local xide-check--of nil "The agent whose check has printed this.")

(define-derived-mode xide-check-output-mode compilation-mode "XIDE-Check"
  "What a check has printed.  The places that it names can be visited.
\\{xide-check-output-mode-map}"
  (setq-local compilation-error-screen-columns nil)
  (setq-local next-error-highlight nil))

(defun xide-check-show (agent)
  "Show what the check of AGENT's work has printed, or its last megabyte."
  (interactive (list (xide-check--target (or (xide--agent-here) (user-error "No agent")))))
  (unless (file-exists-p (xide-check-log agent)) (user-error "There is no output of a check of %s's work" (xide-agent-name agent)))
  (let ((buf (get-buffer-create (format "*xide-check: %s*" (xide-agent-name agent)))))
    (with-current-buffer buf
      (xide-check-output-mode)
      (setq xide-check--of agent default-directory (file-name-as-directory (xide-agent-work-dir agent)))
      (xide-check-refresh))
    (let ((win (xide-float-show buf (concat (xide-p "▣ CHECK // " 'cyan :weight 'bold) (xide-p (xide-agent-name agent) 'fg :weight 'bold)))))
      (when (window-live-p win) (set-window-point win (with-current-buffer buf (point)))))))

(defun xide-check-refresh ()
  "Read the output again: the check may still run."
  (interactive)
  (let ((inhibit-read-only t) (agent xide-check--of))
    (erase-buffer)
    (when (xide-check--insert agent 1000000) (goto-char (point-min)) (insert "… what came before this is left out …\n"))
    (goto-char (point-max))
    (insert "\n")
    (set-buffer-modified-p nil)))

(defun xide-check-visit (&optional event)
  "Show the place that the line at point names, or the one clicked on: EVENT."
  (interactive (list (and (mouse-event-p last-input-event) last-input-event)))
  (let ((display-buffer-overriding-action
         (list (lambda (buf _)
                 (xide-float-show buf (concat (xide-p "◉ FILE // " 'cyan :weight 'bold) (xide-p (buffer-name buf) 'fg :weight 'bold)))))))
    (compile-goto-error event)))

(provide 'xide-check)
;;; xide-check.el ends here
