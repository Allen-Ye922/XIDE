;;; xide-boot.el --- Start XIDE in the Windows bundle  -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded by the bundled Emacs's site-start.el, before the user's own
;; init file.  It
;;
;;  - byte-compiles XIDE once per version into %LOCALAPPDATA%\XIDE (the
;;    install folder may be read-only) and puts it on `load-path';
;;  - sets the C-c a keys and autoloads, as README's "Install" does;
;;  - tunes Emacs for Windows (pipes, fonts, UTF-8);
;;  - understands `--xide [DIR]' on the command line (what XIDE.exe and
;;    the Explorer "Open in XIDE" entry pass): open the cockpit, on DIR
;;    when given;
;;  - when git or Claude Code is missing, shows a page that installs them.
;;
;; Without `--xide' this is a plain Emacs with XIDE one key away.

;;; Code:

(defconst xide-boot-root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "Root of the bundle: the folder holding XIDE.exe, emacs\\ and xide\\.")

(defconst xide-boot-source (expand-file-name "xide/lisp/" xide-boot-root)
  "XIDE's Lisp sources in the bundle.")

;;;; Windows tuning

(defvar w32-pipe-read-delay)
(defvar w32-pipe-buffer-size)

(when (eq system-type 'windows-nt)
  ;; Stream agent output as it arrives, in big reads.
  (setq w32-pipe-read-delay 0
        w32-pipe-buffer-size (* 64 1024)
        read-process-output-max (* 1024 1024))
  ;; The panels are full of symbols (❯ ▮ ◈ ✔): don't let font caches thrash.
  (setq inhibit-compacting-font-caches t)
  (prefer-coding-system 'utf-8)
  (when (fboundp 'set-fontset-font)
    (set-fontset-font t 'symbol "Segoe UI Symbol" nil 'append)
    (set-fontset-font t 'emoji "Segoe UI Emoji" nil 'append)))

;;;; Compiled copy

(defun xide-boot--cache-dir ()
  "Where the compiled copy goes: one per version of the sources and of Emacs."
  (let ((hash (with-temp-buffer
                (set-buffer-multibyte nil)
                (dolist (f (directory-files xide-boot-source t "\\.el\\'"))
                  (insert-file-contents-literally f))
                (substring (secure-hash 'sha1 (current-buffer)) 0 12))))
    (expand-file-name
     (format "XIDE/lisp-%s-emacs-%s/" hash emacs-version)
     (or (getenv "LOCALAPPDATA") (getenv "APPDATA") user-emacs-directory))))

(defun xide-boot--compiled-dir ()
  "Directory of a compiled XIDE, compiling it the first time; nil on failure."
  (let* ((dir (xide-boot--cache-dir))
         (stamp (expand-file-name ".complete" dir)))
    (if (file-exists-p stamp) dir
      (ignore-errors
        (message "XIDE: first start, compiling (a few seconds)...")
        (when (file-directory-p dir) (delete-directory dir t))
        (make-directory dir t)
        (dolist (f (directory-files xide-boot-source t "\\.el\\'"))
          (copy-file f dir t))
        ;; In a separate Emacs, so a compile error can't break this one.
        (apply #'call-process (expand-file-name invocation-name invocation-directory)
               nil nil nil "-Q" "--batch" "-L" dir "-f" "batch-byte-compile"
               (directory-files dir t "\\.el\\'"))
        (when (= (length (directory-files dir nil "\\.elc\\'"))
                 (length (directory-files dir nil "\\.el\\'")))
          (write-region "" nil stamp nil 'silent)
          (message nil)
          dir)))))

(add-to-list 'load-path (or (xide-boot--compiled-dir) xide-boot-source))

;;;; Keys (what README's Install section puts in init.el)

(autoload 'xide "xide" nil t)
(autoload 'xide-open-project "xide" nil t)
(autoload 'xide-command-map "xide" nil nil 'keymap)
(global-set-key (kbd "C-c a") 'xide-command-map)
(context-menu-mode 1)

;;;; Prerequisites

(declare-function xide-claude-program "xide-claude-code")

(defun xide-boot--git () (executable-find "git"))

(defun xide-boot--claude ()
  (require 'xide-claude-code)
  (xide-claude-program))

(defun xide-boot--run (title &rest command)
  "Run COMMAND in a buffer called TITLE, then re-check the prerequisites."
  (let ((buf (get-buffer-create (format "*XIDE setup: %s*" title))))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (special-mode))
    (display-buffer buf)
    (make-process
     :name title :buffer buf :command command :noquery t
     :sentinel (lambda (p _e)
                 (unless (process-live-p p)
                   (with-current-buffer (process-buffer p)
                     (let ((inhibit-read-only t))
                       (goto-char (point-max))
                       (insert (format "\n[%s %s]\n" title
                                       (if (zerop (process-exit-status p))
                                           "finished" "failed")))))
                   (xide-boot--refresh-path)
                   (xide-boot-setup))))))

(defun xide-boot--refresh-path ()
  "Pick up PATH changes an installer made, from the registry."
  (when (eq system-type 'windows-nt)
    (let ((read (lambda (key)
                  (with-temp-buffer
                    (when (eql 0 (call-process "reg" nil t nil "query" key "/v" "Path"))
                      (goto-char (point-min))
                      (and (re-search-forward "REG_\\(?:EXPAND_\\)?SZ +\\(.*\\)$" nil t)
                           (substitute-env-vars
                            (replace-regexp-in-string "%\\([^%]+\\)%" "${\\1}"
                                                      (string-trim (match-string 1))))))))))
      (let* ((sys (funcall read "HKLM\\SYSTEM\\CurrentControlSet\\Control\\Session Manager\\Environment"))
             (usr (funcall read "HKCU\\Environment"))
             (dirs (delete-dups
                    (append (split-string (or (getenv "PATH") "") ";" t)
                            (split-string (or sys "") ";" t)
                            (split-string (or usr "") ";" t)
                            (list (expand-file-name ".local/bin" (getenv "USERPROFILE")))))))
        (setenv "PATH" (mapconcat #'identity dirs ";"))
        (setq exec-path (append (mapcar #'file-name-as-directory dirs)
                                (list exec-directory)))))))

(defun xide-boot-setup (&optional force)
  "Check that git and Claude Code are installed; offer to install what is not.
Shows nothing when both are there, unless FORCE."
  (interactive (list t))
  (let ((git (xide-boot--git))
        (claude (ignore-errors (xide-boot--claude))))
    (if (and git claude (not force))
        (when (get-buffer "*XIDE setup*") (kill-buffer "*XIDE setup*"))
      (with-current-buffer (get-buffer-create "*XIDE setup*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (propertize "XIDE setup\n\n" 'face '(:height 1.4 :weight bold)))
          (insert "XIDE runs agents through the Claude Code CLI, which needs Git for Windows.\n\n")
          (insert (if git (format "  ✔ git          %s\n" git) "  ✘ git          not found\n"))
          (unless git
            (insert "                 ")
            (insert-button "Install with winget"
                           'action (lambda (_)
                                     (xide-boot--run "git" "winget" "install" "--id" "Git.Git" "-e"
                                                     "--source" "winget" "--accept-package-agreements"
                                                     "--accept-source-agreements")))
            (insert "  or download it from ")
            (insert-button "git-scm.com" 'action (lambda (_) (browse-url "https://git-scm.com/download/win")))
            (insert "\n"))
          (insert (if claude (format "  ✔ Claude Code  %s\n" claude) "  ✘ Claude Code  not found\n"))
          (unless claude
            (insert "                 ")
            (insert-button "Install Claude Code"
                           'action (lambda (_)
                                     (xide-boot--run "claude" "powershell" "-NoProfile"
                                                     "-ExecutionPolicy" "Bypass" "-Command"
                                                     "irm https://claude.ai/install.ps1 | iex")))
            (insert "  runs in PowerShell: irm https://claude.ai/install.ps1 | iex\n"))
          (insert "\nWhen both are installed, press ")
          (insert-button "Open XIDE" 'action (lambda (_) (kill-buffer "*XIDE setup*") (call-interactively #'xide)))
          (insert " (or C-c a a) and sign in with C-c a l.\n")
          (insert "This page comes back with M-x xide-boot-setup.\n"))
        (special-mode)
        (goto-char (point-min)))
      (pop-to-buffer-same-window "*XIDE setup*"))))

;;;; `--xide [DIR]'

(defun xide-boot--start (&optional dir)
  "Open the cockpit (on DIR when given), or the setup page if something is missing."
  (if (not (and (xide-boot--git) (ignore-errors (xide-boot--claude))))
      (xide-boot-setup)
    (if dir (xide dir) (call-interactively #'xide))))

(defun xide-boot--switch (_switch)
  "Handle `--xide [DIR]' once Emacs has started."
  (setq inhibit-startup-screen t)
  (let ((dir (and command-line-args-left
                  (not (string-prefix-p "-" (car command-line-args-left)))
                  (file-directory-p (car command-line-args-left))
                  (expand-file-name (pop command-line-args-left)))))
    (add-hook 'window-setup-hook (lambda () (xide-boot--start dir)) 90)))

(add-to-list 'command-switch-alist '("--xide" . xide-boot--switch))
;; The switch is handled after the init file: hide the splash screen and
;; open the frame maximized (the cockpit needs the room) right away.
(when (member "--xide" command-line-args)
  (setq inhibit-startup-screen t)
  (add-to-list 'initial-frame-alist '(fullscreen . maximized))
  (add-to-list 'default-frame-alist '(tool-bar-lines . 0)))

(provide 'xide-boot)
;;; xide-boot.el ends here
