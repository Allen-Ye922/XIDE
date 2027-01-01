;;; xide-git.el --- Git panel for the focused agent's project  -*- lexical-binding: t; -*-

;;; Commentary:
;; Branch chips, a DELTA list of changed files with +/- bars (files the
;; focused agent touched are tagged), and a TIMELINE drawn from
;; `git log --graph' with neon lanes.  Three git commands run in
;; parallel as async processes; refreshes are triggered by agent edits,
;; saves and focus changes - never by polling - and many triggers make
;; one refresh.  Nothing is read while no panel shows it.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)
(require 'xide-float)

(declare-function xide-display-main "xide")
(declare-function magit-status-setup-buffer "magit-status")

(defcustom xide-git-log-count 40
  "Number of commits shown in the git panel."
  :group 'xide
  :type 'integer)

(defvar xide-git--cache (make-hash-table :test #'equal)
  "Project root -> plist (:branch :files :log :numstat :time).")
(defvar xide-git--gen (make-hash-table :test #'equal)
  "Project root -> generation of the newest refresh.")
(defvar xide-git--timers (make-hash-table :test #'equal)
  "Project root -> timer of its next refresh.")
(defvar xide-git--reads (make-hash-table :test #'equal)
  "Project root -> (BEGAN . SECONDS) of its newest refresh.
SECONDS, how long it took, is nil while it runs.")
(defvar xide-git--stale (make-hash-table :test #'equal)
  "Project roots whose data may have changed since it was read.")

(defcustom xide-git-refresh-interval 2.0
  "While agents work, git is asked about a project at most this often (seconds).
In a large repository, where git takes its time, less often still.  What
you do yourself in the git panel shows at once."
  :group 'xide
  :type 'number)

(defvar xide-git-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'xide-git-visit)
    (define-key m [mouse-1] #'xide-git-mouse-visit)
    ;; not o, s or m: those are C-c a keys (open project, switch agent, model)
    (define-key m (kbd "f") #'xide-git-open-file)
    (define-key m (kbd "SPC") #'xide-git-stage)
    (define-key m (kbd "u") #'xide-git-unstage)
    (define-key m (kbd "V") #'xide-git-magit)
    (define-key m (kbd "d") #'xide-git-full-diff)
    (define-key m (kbd "g") #'xide-git-refresh-now)
    m))

(define-derived-mode xide-git-mode special-mode "XIDE-Git"
  "Git status of the focused agent's project.
\\{xide-git-mode-map}"
  (xide-ui-setup-buffer)
  (setq-local mode-line-format (xide-ui-mode-line))
  (xide-ui-title-bar
   '(:eval (xide-ui-panel-header
            'git "GIT" 'lime
            (let ((root (xide-git--root)))
              (and root (xide-p (file-name-nondirectory (directory-file-name root)) 'dim)))))))

(defun xide-git--root ()
  "Root of the focused agent."
  (when-let* ((a (xide-active-agent))) (xide-agent-root a)))

(defconst xide-git--command
  '("git" "--no-pager" "--no-optional-locks" "-c" "core.quotePath=false" "-c" "core.safecrlf=false")
  "Git as XIDE reads from it: file names as they are, no warnings between.")

(defconst xide-git--diff-form
  '("--no-ext-diff" "--no-color" "--no-relative" "--src-prefix=a/" "--dst-prefix=b/")
  "Options that make git's diffs plain ones, whatever your configuration says.")

(defun xide-git--top (root)
  "Top folder of the work tree ROOT is in: ROOT itself, as a rule."
  (if-let* ((top (locate-dominating-file root ".git")))
      (file-name-as-directory (expand-file-name top))
    root))

(defun xide-git--here (path root top)
  "PATH, which git gives from TOP, as seen from ROOT.
The project may be a folder inside a bigger repository."
  (if (equal root top) path
    (file-relative-name (concat top path) root)))

(defun xide-git--parse-status (out &optional root top)
  "Parse `git status --porcelain=v1 -b -z' OUT into (BRANCH-INFO . FILES).
The paths of FILES are as seen from ROOT, a folder of the work tree TOP."
  (let ((parts (xide--nul-parts out)) branch files)
    (while parts
      (let ((l (pop parts)))
        (cond ((string-prefix-p "## " l) (setq branch (substring l 3)))
              ((> (length l) 3)
               (let ((xy (substring l 0 2)))
                 ;; the name it had comes after the one it has
                 (when (string-match-p "[RC]" xy) (pop parts))
                 (push (list :xy xy :path (xide-git--here (substring l 3) root top)) files))))))
    (cons branch (nreverse files))))

(defun xide-git--parse-numstat (out &optional root top)
  "Parse `git diff --numstat -z' OUT into a hash path -> (ADDED . REMOVED).
The paths are as seen from ROOT, a folder of the work tree TOP."
  (let ((h (make-hash-table :test #'equal)) (parts (xide--nul-parts out)))
    (while parts
      (let ((p (split-string (pop parts) "\t")))
        (when (nth 2 p)
          (let ((path (if (string-empty-p (nth 2 p))
                          (progn (pop parts) (pop parts)) ; renamed: OLD, NEW
                        (string-join (nthcdr 2 p) "\t"))))
            (when path
              (puthash (xide-git--here path root top) (cons (nth 0 p) (nth 1 p)) h))))))
    h))

(defun xide-git--parse-log (out)
  "Parse `git log --graph' OUT into (GRAPH HASH AGE SUBJECT REFS) lists."
  (mapcar (lambda (l)
            (if-let* ((i (string-search "\x1e" l)))
                (cons (substring l 0 i) (split-string (substring l (1+ i)) "\x1f"))
              (list l)))
          (split-string out "\n" t)))

(defun xide-git-refresh (root)
  "Refresh git data of ROOT asynchronously."
  (when (and root (file-directory-p root) (xide--git-repo-p root) (not (xide--making root)))
    (let* ((gen (1+ (gethash root xide-git--gen 0)))
           (read (list (float-time)))
           (top (xide-git--top root))
           (parts (list nil nil nil))
           (pending 3) (failed nil)
           (finish
            (lambda (i out code)
              (setf (nth i parts) (if (eql code 0) out ""))
              (when (and (= i 0) (not (eql code 0))) (setq failed (string-trim out)))
              (when (and (= (cl-decf pending) 0)
                         (= gen (gethash root xide-git--gen)))
                (setcdr read (- (float-time) (car read)))
                (let* ((st (xide-git--parse-status (or (nth 0 parts) "") root top))
                       (num (xide-git--parse-numstat (or (nth 2 parts) "") root top)))
                  (puthash root
                           (list :branch (car st)
                                 :files (mapcar (lambda (f)
                                                  (let ((n (gethash (plist-get f :path) num)))
                                                    (if n (plist-put f :num n) f)))
                                                (cdr st))
                                 :log (xide-git--parse-log (or (nth 1 parts) ""))
                                 :numstat num
                                 :error failed
                                 :time (float-time))
                           xide-git--cache)
                  (xide-git--note-branch root)
                  (xide-invalidate 'git 'map))))))
      (puthash root gen xide-git--gen)
      (puthash root read xide-git--reads)
      (remhash root xide-git--stale)
      (cl-flet ((ask (i &rest args)
                  (xide--run (append xide-git--command args) root
                             (lambda (out code) (funcall finish i out code)) 20)))
        (ask 0 "status" "--porcelain=v1" "-b" "-z")
        (ask 1 "log" "--graph" "--all" "--no-color" "-n" (number-to-string xide-git-log-count)
             "--format=%x1e%h%x1f%ar%x1f%s%x1f%D")
        (apply #'ask 2 "diff" "HEAD" "--numstat" "-z" xide-git--diff-form)))))

(defun xide-git--own-file (name root)
  "Git's file NAME (HEAD, index) for the work tree ROOT is in, found without git."
  (let* ((top (xide-git--top root)) (git (expand-file-name ".git" top)))
    (unless (file-directory-p git)      ; a worktree: a file that names it
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents git))
        (when (looking-at "gitdir: \\(.+\\)")
          (setq git (expand-file-name (match-string 1) top)))))
    (expand-file-name name git)))

(defun xide-git--common (git)
  "The git folder that GIT, one of a work tree, shares with others: GIT, as a rule."
  (let ((file (expand-file-name "commondir" git)))
    (if (not (file-exists-p file)) git
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
        (file-name-as-directory (expand-file-name (string-trim (buffer-string)) git))))))

(defun xide-git--head (root)
  "Branch checked out in ROOT, read from its .git without running git.
\"HEAD\" when it is on none, nil when that does not tell."
  (ignore-errors
    (let* ((file (xide-git--own-file "HEAD" root)) (git (file-name-directory file))
           (text (lambda (file &optional bytes)
                   (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file nil 0 bytes))
                     (buffer-string))))
           (head (funcall text file)))
      (cond ((string-match "\\`ref: refs/heads/\\(.+\\)" head)
             (let* ((branch (match-string 1 head))
                    ;; all worktrees have their branches in one place
                    (ref (expand-file-name (concat "refs/heads/" branch) (xide-git--common git))))
               ;; a branch may be another name of the one that is checked out
               (unless (or (equal branch ".invalid") (equal (ignore-errors (funcall text ref 4)) "ref:"))
                 branch)))
            ((and (string-match-p "\\`[0-9a-f]\\{40\\}" head) (not (file-symlink-p file))) "HEAD")))))

(defun xide-git--branch (root)
  "Branch checked out in ROOT, \"HEAD\" when it is on none; nil outside git."
  (or (xide-git--head root) (xide--git root "rev-parse" "--abbrev-ref" "HEAD")))

(defun xide-git--merging-p (root)
  "The commit that is being merged in the work tree ROOT is in, or nil."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents (xide-git--own-file "MERGE_HEAD" root))
      (buffer-substring (point-min) (line-end-position)))))

(defvar xide-git--many-files 500000
  "Bytes of git's index from which on a work tree has many files.
It holds about a hundred for each: these are some 5000.")

(defun xide-git--many-files-p (root)
  "Non-nil when git knows thousands of files in the work tree ROOT is in."
  (> (or (ignore-errors (file-attribute-size (file-attributes (xide-git--own-file "index" root)))) 0)
     xide-git--many-files))

(defun xide-git--note-branch (root)
  "Another branch may be checked out in ROOT: its agents' cards say which."
  (when-let* ((here (seq-filter (lambda (a) (equal (xide-agent-root a) root)) xide--agents))
              (branch (xide-git--head root)))
    (dolist (a here)
      ;; none yet: `xide-agent-place' finds it, and the project's name
      (unless (or (null (xide-agent-branch a)) (equal (xide-agent-branch a) branch))
        (setf (xide-agent-branch a) branch)
        (xide-agent-save-later a)
        (xide-invalidate 'agents)
        (xide-update-mode-lines)))))

(defun xide-git--shown-p (root)
  "Non-nil when a panel on screen shows the git data of ROOT."
  (and (equal root (xide-git--root))
       (or (xide-panel-visible-p 'git) (xide-panel-visible-p 'map))))

(defun xide-git--reading-p (root)
  "Non-nil while git is being asked about ROOT.
Its commands have 20 seconds: after 30 the answer does not come any more."
  (let ((read (gethash root xide-git--reads)))
    (and read (null (cdr read)) (< (- (float-time) (car read)) 30))))

(defun xide-git--rest (root)
  "Seconds until ROOT may be read again for what agents did.
However slow git is there, it rests three quarters of the time."
  (pcase (gethash root xide-git--reads)
    ('nil 0)
    (`(,_ . nil) xide-git-refresh-interval) ; still at it
    (`(,began . ,took) (- (+ began took (max xide-git-refresh-interval (* 3 took)))
                          (float-time)))))

(defun xide-git-refresh-soon (root &optional delay)
  "Refresh ROOT in DELAY seconds (default 0.8): once, however often it is asked.
It also waits for `xide-git-refresh-interval' to pass and for a pause in
your typing.  While no panel shows ROOT it is only marked: the panel
that shows it next asks again (`xide-git--freshen')."
  (when (and root (xide--git-repo-p root) (not (xide--making root)))
    (puthash root t xide-git--stale)
    (cond ((not (xide-git--shown-p root))
           (dolist (cell xide--panels)
             (when (memq (car cell) '(git map)) (setf (xide-panel-dirty (cdr cell)) t))))
          ((not (gethash root xide-git--timers))
           ;; Not an idle timer that each call sets back: while you watch
           ;; the agents Emacs is idle, and then such a timer runs at once,
           ;; each time.
           (puthash root (run-with-timer (max (or delay 0.8) (xide-git--rest root)) nil
                                         #'run-with-idle-timer 0.3 nil #'xide-git--refresh-due root)
                    xide-git--timers)))))

(defun xide-git--refresh-due (root)
  "The wait of `xide-git-refresh-soon' for ROOT is over."
  (remhash root xide-git--timers)
  (cond ((not (gethash root xide-git--stale)))       ; refreshed by hand meanwhile
        ((or (xide-git--reading-p root) (not (xide-git--shown-p root)))
         (xide-git-refresh-soon root))
        (t (xide-git-refresh root))))

(defun xide-git--freshen (root)
  "A panel is drawing ROOT's git data: read it again if it is out of date."
  (when (gethash root xide-git--stale) (xide-git-refresh-soon root 0.05)))

(defun xide-git-data (root)
  "Cached git data for ROOT (may be nil)."
  (gethash root xide-git--cache))

;;;; Rendering

(defconst xide-git--lane-colors '(cyan magenta lime amber violet blue))

(defun xide-git--graph (graph head)
  "Neon version of a `git log --graph' prefix GRAPH; HEAD marks the HEAD commit."
  (let ((out "") (i 0))
    (dolist (ch (string-to-list graph) out)
      (let ((col (nth (% (/ i 2) (length xide-git--lane-colors)) xide-git--lane-colors)))
        (setq out
              (concat out
                      (pcase ch
                        (?* (if head (xide-p "◉" 'magenta :weight 'bold) (xide-p "◆" col)))
                        (?| (xide-p "│" col))
                        (?/ (xide-p "╱" col))
                        (?\\ (xide-p "╲" col))
                        ((or ?_ ?-) (xide-p "─" col))
                        (?. (xide-p "┄" col))
                        (_ (string ch)))))
        (setq i (1+ i))))))

(defun xide-git--status-glyph (xy)
  "Colored glyph for porcelain status XY."
  (let ((x (aref xy 0)) (y (aref xy 1)))
    (cond ((string= xy "??") (xide-p "?" 'dim))
          ((or (eq x ?A) (eq y ?A)) (xide-p "A" 'lime :weight 'bold))
          ((or (eq x ?D) (eq y ?D)) (xide-p "D" 'red :weight 'bold))
          ((or (eq x ?R) (eq y ?R)) (xide-p "R" 'violet :weight 'bold))
          ((not (eq x ?\s)) (xide-p "●" 'lime :weight 'bold))   ; staged
          (t (xide-p "M" 'amber :weight 'bold)))))

(defun xide-git--summary ()
  "One-line summary while folded."
  (let* ((root (xide-git--root))
         (data (and root (xide-git-data root))))
    (when data
      (xide-git--freshen root)
      (let* ((branch (replace-regexp-in-string "\\.\\.\\..*\\| \\[.*" ""
                                               (or (plist-get data :branch) "")))
             (files (plist-get data :files))
             (head (nth 1 (seq-find #'cdr (plist-get data :log)))))
        (insert " " (xide-p (concat "⎇ " branch) 'magenta :weight 'bold)
                (xide-p (format "  %d changed" (length files)) (if files 'amber 'lime))
                (if head (xide-p (concat "  " head) 'violet) ""))))))

(defun xide-git--tag (xy)
  "Cockpit tag for porcelain status XY, like [modified]."
  (let ((x (aref xy 0)) (y (aref xy 1)))
    (cond ((string= xy "??") (xide-p "[new]" 'cyan))
          ((or (eq x ?A) (eq y ?A)) (xide-p "[added]" 'lime))
          ((or (eq x ?D) (eq y ?D)) (xide-p "[deleted]" 'red))
          ((or (eq x ?R) (eq y ?R)) (xide-p "[renamed]" 'violet))
          ((not (eq x ?\s)) (xide-p "[staged]" 'lime))
          (t (xide-p "[modified]" 'amber)))))

(defun xide-git--insert-files (files touched w)
  "Insert the changed FILES in rows of W columns; TOUCHED is the agent's table.
How a file changed is said in words, or shown as a bar in the classic
style, where that leaves room for every path; else by a letter alone."
  (let* ((cockpit (xide-cockpit-p)) (minus (if cockpit "-" "−")) (added 0) (removed 0) (more (if cockpit 0 8))
         (ai (lambda (path) (and touched (plist-get (gethash path touched) :edits))))
         (room (lambda (path end) (- w 5 end (if (funcall ai path) 4 0))))
         counts end full)
    (dolist (f files)
      (when-let* ((num (plist-get f :num)))
        (setq added (max added (1+ (length (car num)))) removed (max removed (1+ (length (cdr num))))))
      (when cockpit (setq more (max more (length (xide-git--tag (plist-get f :xy)))))))
    ;; the columns from the right edge at which the counts start
    (setq counts (+ added 1 removed 1) end (+ counts 1 more)
          full (seq-every-p (lambda (f) (let ((path (plist-get f :path)))
                                          (<= (xide-path-cols path) (funcall room path end))))
                            files))
    (unless full (setq end counts))
    (dolist (f files)
      (let* ((path (plist-get f :path)) (num (plist-get f :num)) (xy (plist-get f :xy)) (by-agent (funcall ai path))
             (line (concat "  " (if (and full cockpit) (xide-p "•" (if by-agent 'magenta 'dim))
                                  (xide-git--status-glyph xy))
                           " "
                           (xide-p (xide-truncate-path path (max 8 (funcall room path (if (or full num) end 0))))
                                   (cond (cockpit (if by-agent 'fg 'dim)) (by-agent 'amber) (t 'fg))
                                   :weight (if by-agent 'bold 'normal))
                           (and by-agent (xide-p " ◂ai" 'magenta))
                           (and (or full num) (xide-align end t))
                           (and num (xide-p (string-pad (concat "+" (car num)) added nil t) 'lime))
                           (and num (xide-p (string-pad (concat minus (cdr num)) (1+ removed) nil t) 'red))
                           (and full (if num " " (make-string (1+ counts) ?\s)))
                           (and full (cond (cockpit (xide-git--tag xy))
                                           (num (xide-diffbar (string-to-number (car num)) (string-to-number (cdr num)) 8))
                                           (t (xide-p "new" 'dim))))
                           "\n")))
        ;; (put in at one go: each piece of its own takes time, and there may be a thousand rows)
        (add-text-properties 0 (length line) `(xide-git-file ,path mouse-face ,(xide-hover)) line)
        (insert line)))))

(defun xide-git--cockpit-render (agent _root data)
  "Cockpit telemetry of ROOT (git DATA) for AGENT."
  (let* ((branch (or (plist-get data :branch) ""))
         (name (replace-regexp-in-string "\\.\\.\\..*\\| \\[.*" "" branch))
         (upstream (and (string-match "\\.\\.\\.\\([^ ]+\\)" branch) (match-string 1 branch)))
         (ahead (and (string-match "ahead \\([0-9]+\\)" branch) (match-string 1 branch)))
         (behind (and (string-match "behind \\([0-9]+\\)" branch) (match-string 1 branch)))
         (files (plist-get data :files))
         (touched (and agent (xide-agent-touched agent)))
         (w (xide-ui-width))
         (sum-a 0) (sum-r 0))
    (dolist (f files)
      (when-let* ((n (plist-get f :num)))
        (cl-incf sum-a (string-to-number (car n)))
        (cl-incf sum-r (string-to-number (cdr n)))))
    (let* ((marks (concat (if ahead (xide-p (concat "  ↑" ahead) 'amber) "")
                          (if behind (xide-p (concat "  ↓" behind) 'blue) "")))
           (room (- w 10 (string-width marks))) (where (format " (%s)" (or upstream "local"))))
      (insert "\n " (xide-p "BRANCH : " 'dim) (xide-p (xide-truncate name (max 8 room)) 'lime :weight 'bold)
              (if (<= (+ (string-width name) (string-width where)) room) (xide-p where 'dim) "")
              marks "\n"))
    (let* ((delta (concat " " (xide-p "DELTA  : " 'dim)
                          (xide-p (format "+%d" sum-a) 'lime :weight 'bold) " "
                          (xide-p (format "-%d" sum-r) 'red :weight 'bold)
                          (xide-p (format "  (%s)" (xide-count (length files) "file")) 'dim)))
           (cells (min 12 (- w (string-width delta) 2))))
      (insert delta
              (if (and (> (+ sum-a sum-r) 0) (> cells 3)) (concat "  " (xide-diffbar sum-a sum-r cells)) "")
              "\n"))
    (insert "\n " (xide-p "TOUCHED FILES:" 'fg :weight 'bold) "\n")
    (if (null files)
        (insert "   " (xide-p "✔ working tree clean" 'lime) "\n")
      (xide-git--insert-files files touched w))
    (insert "\n " (xide-p "RECENT COMMITS:" 'fg :weight 'bold) "\n")
    (let ((n 0))
      (dolist (c (plist-get data :log))
        (when (and (cdr c) (< n 6))
          (cl-incf n)
          (let ((s (point)))
            (insert "  " (xide-p (if (= n 1) "◉ " "◆ ") (if (= n 1) 'magenta 'violet))
                    (xide-p (nth 1 c) 'violet) " "
                    (xide-p (xide-truncate (nth 3 c) (max 10 (- w 11 (length (nth 1 c))))) 'fg)
                    (xide-align 5 t) (xide-p (format "%4s" (xide-ago (nth 2 c))) 'dim) "\n")
            (add-text-properties s (point) `(xide-git-commit ,(nth 1 c) mouse-face ,(xide-hover)))))))
    (insert "\n " (xide-hints-fill (1- (xide-ui-width)) " " "d" "Full Diff" "⏎" "Diff" "SPC" "Stage"
                                   "V" "Magit" "G" "Hide")
            "\n")))

(defun xide-git--render ()
  "Render the git panel."
  (let* ((agent (xide-active-agent))
         (root (xide-git--root))
         (data (and root (xide-git-data root))))
    (when data (xide-git--freshen root))
    (cond
     ((null root) (insert "\n" (xide-p "   no focused agent\n" 'dim)))
     ((not (file-directory-p root))
      (insert "\n" (xide-p (concat "   this folder is gone: " (abbreviate-file-name root) "\n") 'red)))
     ((not (xide--git-repo-p root))
      (insert "\n" (xide-p (concat "   not a git repository: " (abbreviate-file-name root) "\n") 'dim)))
     ((null data)
      (insert "\n   " (xide-spinner 'lime) (xide-p " scanning…\n" 'dim))
      (unless (xide-git--reading-p root) (xide-git-refresh root)))
     ((plist-get data :error)
      (insert "\n" (xide-p (concat "   git: " (string-replace "\n" "\n   " (plist-get data :error)) "\n")
                           'red)))
     ((xide-cockpit-p) (xide-git--cockpit-render agent root data))
     (t
      (let* ((branch (or (plist-get data :branch) ""))
             (name (replace-regexp-in-string "\\.\\.\\..*\\| \\[.*" "" branch))
             (ahead (and (string-match "ahead \\([0-9]+\\)" branch) (match-string 1 branch)))
             (behind (and (string-match "behind \\([0-9]+\\)" branch) (match-string 1 branch))))
        (insert "\n " (xide-chip (xide-truncate (concat "⎇ " name)
                                               (- (xide-ui-width) 4 (if ahead (+ 4 (length ahead)) 0)
                                                  (if behind (+ 4 (length behind)) 0)))
                                'bg 'magenta)
                (if ahead (concat " " (xide-chip (concat "↑" ahead) 'bg 'amber)) "")
                (if behind (concat " " (xide-chip (concat "↓" behind) 'bg 'blue)) "")
                "\n"))
      (let* ((files (plist-get data :files))
             (touched (and agent (xide-agent-touched agent)))
             (sum-a 0) (sum-r 0))
        (dolist (f files)
          (when-let* ((n (plist-get f :num)))
            (cl-incf sum-a (string-to-number (car n)))
            (cl-incf sum-r (string-to-number (cdr n)))))
        (xide-section "DELTA" 'amber
                      (if files (format "%s  +%d −%d" (xide-count (length files) "file") sum-a sum-r) "clean"))
        (if (null files)
            (insert (xide-p "   ✓ working tree clean\n" 'lime))
          (xide-git--insert-files files touched (xide-ui-width))))
      (xide-section "TIMELINE" 'violet)
      (let ((first t))
        (dolist (c (plist-get data :log))
          (let ((s (point)))
            (if (null (cdr c))
                (insert "  " (xide-git--graph (car c) nil) "\n")
              (let ((refs (nth 4 c)))
                (insert "  " (xide-git--graph (nth 0 c) (and first (string-match-p "HEAD" (or refs ""))))
                        (xide-p (nth 1 c) 'violet) " "
                        (xide-p (xide-truncate (nth 3 c) (max 10 (- (xide-ui-width) 9 (length (nth 0 c))
                                                                    (length (nth 1 c)))))
                                'fg)
                        (xide-align 5 t)
                        (xide-p (format "%4s" (xide-ago (nth 2 c))) 'dim)
                        "\n")
                (when (and refs (not (string-empty-p refs)))
                  (let* ((lane (concat "  " (xide-git--graph (string-replace "*" "|" (nth 0 c)) nil)))
                         (room (max 10 (- (xide-ui-width) 1 (length lane)))))
                    (insert lane
                            (xide-ui--rows
                             room " " lane
                             (mapcar (lambda (ref)
                                       (xide-chip (xide-truncate (string-replace "HEAD -> " "▶" ref) (- room 2))
                                                  'bg (if (string-match-p "HEAD" ref) 'cyan 'faint)
                                                  :weight 'normal))
                                     (split-string refs ", " t)))
                            "\n")))
                (setq first nil)
                (add-text-properties s (point) `(xide-git-commit ,(nth 1 c) mouse-face ,(xide-hover))))))))
      (insert "\n " (xide-keys "  " "⏎" "diff" "SPC" "stage" "u" "unstage" "V" "magit") "\n")))))

;;;; Actions

(defun xide-git--show (title argv root)
  "Run ARGV in ROOT and show its output as a side-by-side diff named TITLE."
  (xide--run argv root
             (lambda (out _c)
               ;; the paths in a diff are from the top of the repository
               (xide-view-diff out title (xide-git--top root)
                               (lambda () (xide-git--show title argv root))))
             30))

(defun xide-git-visit ()
  "Show the diff of the file or commit at point."
  (interactive)
  (let ((root (xide-git--root))
        (file (get-text-property (point) 'xide-git-file))
        (commit (get-text-property (point) 'xide-git-commit)))
    (cond
     (file
      (if (string-prefix-p "?" (or (plist-get (seq-find (lambda (f) (equal (plist-get f :path) file))
                                                         (plist-get (xide-git-data root) :files))
                                               :xy)
                                   ""))
          (xide-view-file (expand-file-name file root))
        (xide-git--show file (append xide-git--command '("diff" "HEAD") xide-git--diff-form
                                     (list "--" file))
                        root)))
     (commit
      ;; a merge: what it brought into the branch
      (xide-git--show (concat "commit " commit)
                      (append xide-git--command '("show" "-p" "-m" "--first-parent")
                              xide-git--diff-form (list commit "--"))
                      root)))))

(defun xide-git-full-diff ()
  "Show the whole uncommitted diff of the focused project."
  (interactive)
  (let ((root (or (xide-git--root) (user-error "No focused agent"))))
    (xide-git--show "working tree vs HEAD"
                    (append xide-git--command '("diff" "HEAD") xide-git--diff-form) root)))

(defun xide-git-mouse-visit (event)
  "Visit what was clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (xide-git-visit))

(defun xide-git-open-file ()
  "Open the file at point."
  (interactive)
  (when-let* ((file (get-text-property (point) 'xide-git-file)))
    (xide-view-file (expand-file-name file (xide-git--root)))))

(defun xide-git--file-cmd (args)
  (let ((file (get-text-property (point) 'xide-git-file))
        (root (xide-git--root)))
    (unless file (user-error "Point is not on a file"))
    (xide--run (append (list "git") args (list "--" file)) root
               (lambda (out c)
                 (unless (eql c 0) (message "git: %s" (string-trim out)))
                 (xide-git-refresh root)))))

(defun xide-git-stage () "Stage file at point." (interactive) (xide-git--file-cmd '("add")))
(defun xide-git-unstage () "Unstage file at point." (interactive)
       (xide-git--file-cmd '("restore" "--staged")))

(defun xide-git-magit ()
  "Open magit (or vc-dir) for the focused project."
  (interactive)
  (let ((root (or (xide-git--root) default-directory)))
    (unless (and (file-directory-p root) (xide--git-repo-p root))
      (user-error "Not a git repository: %s" (abbreviate-file-name root)))
    (xide--made-now root)
    (if (require 'magit nil t)
        (let ((default-directory root))
          (xide-display-main (save-window-excursion (magit-status-setup-buffer root)
                                                    (current-buffer))))
      (vc-dir root))))

(defun xide-git-refresh-now ()
  "Refresh the git panel."
  (interactive)
  (xide-git-refresh (xide-git--root)))

;;;; Triggers

(defun xide-git--on-event (agent event &rest args)
  (pcase event
    ('user (xide-git--note-branch (xide-agent-root agent)))
    ('touched (when (eq (nth 1 args) 'edit)
                (xide-git-refresh-soon (xide-agent-root agent))))
    ('undone (xide-git-refresh-soon (xide-agent-root agent)))
    ('tool-result (when (equal (plist-get (car args) :name) "run_shell")
                    (xide-git--note-branch (xide-agent-root agent))
                    (xide-git-refresh-soon (xide-agent-root agent))))))

(add-hook 'xide-agent-event-functions #'xide-git--on-event)

(defun xide-git--after-save ()
  (when-let* ((root (xide-git--root)))
    (when (and buffer-file-name (string-prefix-p (expand-file-name root)
                                                 (expand-file-name buffer-file-name)))
      (xide-git-refresh-soon root 1.0))))

(provide 'xide-git)
;;; xide-git.el ends here
