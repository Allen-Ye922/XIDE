;;; xide-lead.el --- One agent that keeps track of the others  -*- lexical-binding: t; -*-

;;; Commentary:
;; A project's lead (C-c a h) is an agent that writes no code: it keeps
;; track of the project's other agents for you.  Ask it how far they got,
;; or to merge their work into your branch.  It sees and acts through
;; tools XIDE gives it:
;;
;;   fleet            every agent: what it was asked, its status, its task
;;                    list, its edits, its branch against the target branch,
;;                    its checks and the end of its last reply; the
;;                    project's missions, a line each
;;   agent_log        one agent's recent conversation
;;   agent_diff       one agent's changes against the target branch
;;   merge_preview    what merging agents would bring, and the conflicts
;;   wait_for_agents  a message to the lead once those agents end their turn
;;   tell_agent       a message to an agent (queued while it works)     asks
;;   stop_agent       stop an agent's turn                              asks
;;   merge_agents     commit and merge agents' work into the target     asks
;;
;; The last three ask for your approval like any tool (C-c C-a allows one
;; for good; yolo never asks).  merge_agents never pushes.  It leaves
;; agents at work alone, commits only in worktrees XIDE made, stops when
;; the target's checkout has uncommitted changes, and aborts a merge that
;; conflicts, so the target branch stays as it was.
;;
;; On Claude Code the tools are an MCP server inside Emacs: the CLI gets
;; --mcp-config with a server of type "sdk" and sends its MCP messages as
;; control requests on the pipe XIDE already reads, as the Agent SDK does.
;; No port is opened.  Other providers get the same tools in XIDE's own
;; tool loop.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'xide-core)
(require 'xide-agent)
(require 'xide-pipeline)
(require 'xide-mission)

(declare-function xide-select-agent "xide")
(declare-function xide-focus-chat "xide")
(declare-function xide-chat-buffer "xide-chat")
(declare-function xide--worktree-add "xide")
(declare-function xide--worktree-remove "xide")
(declare-function xide--new-worktree-dir "xide")
(declare-function xide-list-project-at-point "xide-list")
(declare-function xide-chat--tool-target "xide-chat")
(declare-function xide-model-label "xide-provider")
(declare-function xide--fresh-name "xide")

(defgroup xide-lead nil
  "The lead: one agent per project that keeps track of the others."
  :group 'xide)

(defcustom xide-lead-log-limit 1500
  "Characters of each message that `agent_log' shows the lead."
  :type 'integer :group 'xide-lead)

(defcustom xide-lead-diff-limit 20000
  "Characters of diff that `agent_diff' shows the lead."
  :type 'integer :group 'xide-lead)

;;;; Who is who

(defun xide-lead-p (agent)
  "Non-nil when AGENT is a project's lead."
  (eq (xide-agent-role agent) 'lead))

(defun xide-lead-of (home)
  "The lead of project HOME, or nil."
  (seq-find (lambda (a) (and (xide-lead-p a) (equal (xide-agent-home a) home))) xide--agents))

(defun xide-lead--agents (lead)
  "The agents LEAD keeps track of: the other top-level agents of its
project, oldest first.  Missions are apart: they run their own workers."
  (let ((home (xide-agent-home lead)))
    (sort (seq-filter (lambda (a) (and (equal (xide-agent-home a) home)
                                       (not (xide-lead-p a))
                                       (not (xide-agent-parent-agent a))
                                       (not (xide-agent-mission a))))
                      xide--agents)
          (lambda (x y) (< (or (xide-agent-created x) 0) (or (xide-agent-created y) 0))))))

(defun xide-lead--missions (lead)
  "The mission planners of LEAD's project."
  (seq-filter (lambda (a) (and (equal (xide-agent-home a) (xide-agent-home lead))
                               (xide-agent-mission a)))
              xide--agents))

(defun xide-lead--find (lead name &optional any)
  "The agent of LEAD's project called NAME; with ANY, a subagent of one too.
Signal an error that names the agents when there is none."
  (let* ((tops (xide-lead--agents lead))
         (all (if any (append tops (seq-mapcat #'xide-agent-descendants tops)) tops))
         (name (string-trim (format "%s" (or name "")))))
    (or (seq-find (lambda (a) (equal (xide-agent-name a) name)) all)
        (seq-find (lambda (a) (eq t (compare-strings (xide-agent-name a) nil nil name nil nil t))) all)
        (error "No agent called \"%s\" here; the agents are: %s" name
               (if tops (mapconcat #'xide-agent-name tops ", ") "none")))))

(defun xide-lead--names (v)
  "Agent names in V: a vector or list of strings, or one string."
  (let ((names (seq-remove (lambda (s) (string-empty-p (string-trim s)))
                           (mapcar (lambda (x) (format "%s" x))
                                   (cond ((stringp v) (list v)) ((vectorp v) (append v nil)) (t v))))))
    (or names (error "Name at least one agent"))))

;;;; Words

(defun xide-lead--flat (s n)
  "S on one line, cut after N characters."
  (let ((s (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or s "")))))
    (if (> (length s) n) (concat (substring s 0 n) "…") s)))

(defun xide-lead--tail (s n)
  "The last N characters of S, on one line."
  (let ((s (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or s "")))))
    (if (> (length s) n) (concat "…" (substring s (- (length s) n))) s)))

(defun xide-lead--clip (s n)
  "S cut after N characters, its lines kept."
  (let ((s (string-trim (or s ""))))
    (if (> (length s) n) (format "%s… (%d more characters)" (substring s 0 n) (- (length s) n)) s)))

(defun xide-lead--count (n word)
  "N WORD, plural when N is not 1: 3 files."
  (format "%d %s%s" n word (if (= n 1) "" "s")))

(defconst xide-lead--from "Message from %s, this project's lead agent, on the user's behalf:\n%s"
  "How `tell_agent' heads a message: the lead's name, then the message.")

(defun xide-lead--title (a)
  "The first line of what agent A was first asked, for commit messages."
  (let* ((first (car (xide-subagent--user-texts a)))
         (lines (split-string (or first "") "\n" t "[ \t]+")))
    ;; a task the lead handed on: its first line is the lead's heading
    (when (and (cdr lines) (string-match-p "\\`Message from .*lead agent" (car lines)))
      (setq lines (cdr lines)))
    (if lines (xide-lead--flat (car lines) 60) "its work")))

(defun xide-lead--call-text (call)
  "What tool CALL does, in a few words."
  (let ((target (ignore-errors (xide-chat--tool-target call))))
    (string-trim (format "%s %s" (plist-get call :name) (xide-lead--flat target 160)))))

(defun xide-lead--status (a)
  "Agent A's state, in words."
  (let ((age (xide-format-duration (xide-agent-elapsed a)))
        (detail (xide-agent-detail a)))
    (pcase (xide-agent-status a)
      ('working
       (if (xide-agent-offline-p a)
           (format "working, but waiting %s for the network to come back" age)
         (format "working for %s%s" age
                 (if (and detail (not (string-empty-p detail)))
                     (format " (%s)" (xide-lead--flat detail 80)) ""))))
      ('waiting
       (let ((call (xide-agent-pending-call a)))
         (cond ((xide-agent-questions call)
                (format "waiting for the user to answer: %s"
                        (xide-lead--flat (xide-agent-question-text call) 200)))
               (call (format "waiting for the user to approve %s" (xide-lead--call-text call)))
               ((xide-agent-asked a)
                (format "waiting for the user to answer: %s" (xide-lead--flat (xide-agent-asked a) 200)))
               (t (format "waiting for the user%s"
                          (if detail (concat ": " (xide-lead--flat detail 120)) ""))))))
      ('done (format "done, idle for %s" age))
      ('idle (if (xide-agent-history a) (format "idle for %s" age) "idle, never given a task"))
      ('error (format "stopped with an error %s ago: %s" age (xide-lead--flat detail 160)))
      ('stopped (format "stopped by the user %s ago" age))
      (st (format "%s" st)))))

(defun xide-lead--edited (a)
  "The files agent A edited, sorted."
  (let (files)
    (maphash (lambda (rel pl) (when (plist-get pl :edits) (push rel files))) (xide-agent-touched a))
    (sort files #'string<)))

(defun xide-lead--checks (a)
  "Agent A's checks (its subagents, side questions apart) and how they did."
  (let ((cs (seq-remove (lambda (c) (plist-get (xide-agent-role-spec c) :side)) (xide-agent-children a))))
    (and cs
         (mapconcat
          (lambda (c)
            (format "%s %s"
                    (if (xide-agent-role c) (xide-subagent--label (xide-agent-role c)) (xide-agent-name c))
                    (pcase (xide-agent-status c)
                      ('working "running") ('waiting "waiting for the user") ('error "error")
                      (st (pcase (xide-agent-verdict c)
                            ('pass "pass") ('fail "fail") (_ (symbol-name st)))))))
          cs ", "))))

;;;; Git

(defun xide-lead--top (lead)
  "The repository of LEAD's project, or nil."
  (xide--repo-top (xide-agent-home lead)))

(defun xide-lead--target (lead &optional into)
  "The branch LEAD merges into: INTO, else the branch of the project's folder."
  (let ((top (or (xide-lead--top lead)
                 (error "Project %s is not a git repository" (xide-project-name (xide-agent-home lead)))))
        (into (and into (string-trim (format "%s" into)))))
    (if (and into (not (string-empty-p into)))
        (if (xide--git top "rev-parse" "--verify" "--quiet" (concat "refs/heads/" into)) into
          (error "There is no branch %s; the branches are: %s" into
                 (string-join (xide--git-lines top "for-each-ref" "--format=%(refname:short)" "refs/heads")
                              ", ")))
      (let ((b (xide--git (xide-agent-home lead) "rev-parse" "--abbrev-ref" "HEAD")))
        (if (member b '(nil "HEAD"))
            (error "The project's folder is on no branch: name the branch to merge into")
          b)))))

(defun xide-lead--git (a target top)
  "Agent A's work in git, against branch TARGET of the repository TOP.
A plist: :dir its worktree, :branch, :xide when XIDE made that worktree
for A, :dirty the lines of git status, :ahead and :behind TARGET in
commits.  nil when A's folder is gone or not in git."
  (xide--made-now (xide-agent-root a))
  (let* ((root (xide-agent-root a))
         (lines (and (file-directory-p root)
                     (xide--git-lines root "rev-parse" "--show-toplevel" "--abbrev-ref" "HEAD"))))
    (when (= (length lines) 2)
      (let* ((dir (file-name-as-directory (car lines)))
             (branch (cadr lines))
             (counts (and target (not (member branch (list "HEAD" target)))
                          (xide--git top "rev-list" "--left-right" "--count"
                                     (concat target "..." branch))))
             (lr (and counts (split-string counts)))
             (wt (xide-agent-worktree a)))
        (list :dir dir :branch branch
              :xide (and wt (file-directory-p wt) (file-equal-p wt dir))
              :dirty (xide--git-lines dir "status" "--porcelain")
              :behind (and lr (string-to-number (car lr)))
              :ahead (and lr (string-to-number (cadr lr))))))))

(defun xide-lead--dirty-text (dirty)
  "How many files there are in DIRTY, lines of git status, as words."
  (let ((new (seq-count (lambda (l) (string-prefix-p "??" l)) dirty)))
    (format "%s uncommitted%s" (xide-lead--count (length dirty) "file")
            (if (> new 0) (format " (%d new)" new) ""))))

(defun xide-lead--git-text (g target)
  "One line about the git facts G of an agent, against TARGET."
  (let* ((dirty (plist-get g :dirty))
         (unc (if dirty (xide-lead--dirty-text dirty) "nothing uncommitted"))
         (where (abbreviate-file-name (plist-get g :dir)))
         (branch (plist-get g :branch)))
    (cond
     ((equal branch "HEAD") (format "git: on no branch (detached HEAD) in %s; %s" where unc))
     ((equal branch target) (format "git: works on %s directly, in %s; %s" target where unc))
     ((null target) (format "git: branch %s in %s; %s" branch where unc))
     (t (format "git: branch %s in %s (%s); %s ahead of %s, %d behind; %s%s"
                branch where (if (plist-get g :xide) "its XIDE worktree" "a folder XIDE did not make")
                (xide-lead--count (or (plist-get g :ahead) 0) "commit") target (or (plist-get g :behind) 0) unc
                (if (and (eql 0 (plist-get g :ahead)) (null dirty))
                    (format ": everything it has is in %s" target)
                  ""))))))

;;;; The tools that look

(defun xide-lead--fleet (lead)
  "The report of LEAD's project: its agents, then its missions."
  (let* ((home (xide-agent-home lead))
         (top (xide-lead--top lead))
         (target (and top (ignore-errors (xide-lead--target lead))))
         (tdir (and target (xide-mission--checked-out top target)))
         (agents (xide-lead--agents lead))
         (missions (xide-lead--missions lead)))
    (concat
     (format "Project %s (%s).\n" (xide-project-name home) (abbreviate-file-name home))
     (cond ((not top) "Not a git repository: there are no branches to merge.\n")
           ((not target) "The project's folder is on no branch (detached HEAD).\n")
           (t (format "Target branch: %s, %s.\n" target
                      (if (not tdir) "not checked out anywhere"
                        (let ((n (length (xide--git-lines tdir "status" "--porcelain" "--untracked-files=no"))))
                          (format "checked out in %s, %s" (abbreviate-file-name tdir)
                                  (if (> n 0)
                                      (format "%s uncommitted (merges wait until they are committed)"
                                              (xide-lead--count n "file"))
                                    "clean")))))))
     (if agents
         (format "\n%s:\n" (xide-lead--count (length agents) "agent"))
       "\nNo other agents in this project.\n")
     (mapconcat (lambda (a) (xide-lead--summary a target top)) agents "")
     (if missions
         (concat "\nMissions (they run their own workers):\n"
                 (mapconcat #'xide-lead--mission-line missions "\n") "\n")
       ""))))

(defun xide-lead--summary (a target top)
  "What the lead is told about agent A in the fleet report."
  (let* ((texts (xide-subagent--user-texts a))
         (tp (xide-agent-task-progress a))
         (cur (xide-agent-current-task a))
         (files (xide-lead--edited a))
         (d (xide-agent-delta a))
         (g (and top (xide-lead--git a target top)))
         (checks (xide-lead--checks a))
         (reply (xide-agent-last-report a)))
    (concat
     (format "\n## %s: %s\n" (xide-agent-name a) (xide-lead--status a))
     (format "model %s, mode %s, cost $%.2f\n"
             (or (ignore-errors (xide-model-label (xide-agent-model a))) (xide-agent-model a))
             (xide-agent-mode a) (or (xide-agent-cost a) 0))
     (if texts (format "asked: %s\n" (xide-lead--flat (car texts) 300)) "")
     (if (cdr texts) (format "latest request: %s\n" (xide-lead--flat (car (last texts)) 300)) "")
     (if tp (format "tasks: %d/%d done%s\n" (car tp) (cdr tp)
                    (if cur (format ", now: %s" (xide-lead--flat cur 100)) ""))
       "")
     (if files
         (format "edited %s (+%d -%d): %s%s\n" (xide-lead--count (length files) "file") (car d) (cdr d)
                 (string-join (seq-take files 8) ", ")
                 (if (> (length files) 8) (format ", +%d more" (- (length files) 8)) ""))
       "")
     (if g (concat (xide-lead--git-text g target) "\n") "")
     (if checks (format "checks: %s\n" checks) "")
     (if (string-empty-p reply) "" (format "last reply: %s\n" (xide-lead--tail reply 500))))))

(defun xide-lead--mission-line (p)
  "Mission planner P in a line."
  (let ((m (xide-agent-mission p)))
    (format "- %s: %s; goal: %s%s"
            (plist-get m :name)
            (mapconcat (lambda (s) (format "%s" (car s))) (xide-mission-stage-text p) " → ")
            (xide-lead--flat (plist-get m :goal) 120)
            (if (plist-get m :merged-into) (format "; merged into %s" (plist-get m :merged-into)) ""))))

(defun xide-lead--log (lead name n)
  "The last N messages of agent NAME, its task list and what it waits for."
  (let* ((a (xide-lead--find lead name t))
         (n (max 1 (min 40 (if (integerp n) n 8))))
         (msgs (seq-filter (lambda (m) (memq (plist-get m :role) '(user assistant)))
                           (xide-agent-messages a)))
         (shown (last msgs n))
         (tasks (xide-agent-tasks a)))
    (concat
     (format "%s: %s\n" (xide-agent-name a) (xide-lead--status a))
     (if tasks
         (concat "tasks:\n"
                 (mapconcat (lambda (tk)
                              (format "  [%s] %s" (pcase (plist-get tk :status)
                                                    ("completed" "x") ("in_progress" ">") (_ " "))
                                      (plist-get tk :subject)))
                            tasks "\n")
                 "\n")
       "")
     (if (> (length msgs) (length shown))
         (format "(%s left out)\n" (xide-lead--count (- (length msgs) (length shown)) "earlier message"))
       "")
     (if (null msgs) "No conversation yet.\n" "")
     (mapconcat
      (lambda (m)
        (if (eq (plist-get m :role) 'user)
            (format "\n> USER\n%s\n" (xide-lead--clip (plist-get m :text) xide-lead-log-limit))
          (let ((tx (string-trim (or (plist-get m :text) ""))))
            (concat (if (string-empty-p tx) ""
                      (format "\n> %s\n%s\n" (xide-agent-name a) (xide-lead--clip tx xide-lead-log-limit)))
                    (mapconcat (lambda (c) (format "  · %s\n" (xide-lead--call-text c)))
                               (plist-get m :calls) "")))))
      shown ""))))

(defun xide-lead--new-files (dir files room)
  "The text of the new FILES in DIR, while ROOM characters are left."
  (let ((out nil))
    (dolist (f files)
      (when (> room 200)
        (let* ((path (expand-file-name f dir))
               (text (and (file-regular-p path)
                          (with-temp-buffer
                            (insert-file-contents path nil 0 (min room 8000))
                            (unless (save-excursion (goto-char (point-min)) (search-forward "\0" nil t))
                              (buffer-string))))))
          (when text
            (let ((chunk (format "\n--- new file %s\n%s\n" f text)))
              (push chunk out)
              (cl-decf room (length chunk)))))))
    (apply #'concat (nreverse out))))

(defun xide-lead--diff (lead name into)
  "Agent NAME's changes against INTO (default the target branch)."
  (let* ((a (xide-lead--find lead name t))
         (top (or (xide-lead--top lead) (error "The project is not a git repository")))
         (target (xide-lead--target lead into))
         (g (or (xide-lead--git a target top)
                (error "%s's folder is gone or not in the repository" (xide-agent-name a))))
         (dir (plist-get g :dir))
         (base (or (xide--git dir "merge-base" target "HEAD")
                   (error "%s has no history in common with %s" (xide-agent-name a) target)))
         (stat (or (xide--git dir "diff" "--stat" base) ""))
         (diff (or (xide--git dir "diff" base) ""))
         (new (xide--git-lines dir "ls-files" "--others" "--exclude-standard"))
         (limit xide-lead-diff-limit))
    (concat
     (format "%s on %s, against %s (committed and uncommitted):\n"
             (xide-agent-name a) (plist-get g :branch) target)
     (if (string-empty-p stat) "no changes to tracked files\n" (concat stat "\n"))
     (if new (format "new files, not in git yet: %s\n" (string-join new ", ")) "")
     (if (> (length diff) limit)
         (format "\n%s\n… %d more characters of diff left out\n" (substring diff 0 limit) (- (length diff) limit))
       (if (string-empty-p diff) "" (concat "\n" diff "\n")))
     (xide-lead--new-files dir new (- limit (length diff))))))

;;;; Merging

(defun xide-lead--busy-in (dir a)
  "An agent at work in DIR other than A itself (one of A's subagents, say)."
  (seq-find (lambda (x) (and (not (eq x a))
                             (memq (xide-agent-status x) '(working waiting))
                             (file-in-directory-p (xide-agent-root x) dir)))
            xide--agents))

(defun xide-lead--row (a target top)
  "Whether agent A's work can be merged into TARGET now.
A plist with :agent and :name, :why when it cannot, and the facts of
`xide-lead--git'."
  (let* ((g (xide-lead--git a target top))
         (dirty (plist-get g :dirty))
         ;; as git status marks them
         (unmerged (seq-count (lambda (l) (string-match-p "\\`\\(?:U.\\|.U\\|AA\\|DD\\) " l)) dirty))
         (why
          (cond
           ((null g) "its folder is gone or not in the repository")
           ((eq (xide-agent-status a) 'working) "it is still working")
           ((eq (xide-agent-status a) 'waiting) "it is waiting for the user")
           ((when-let* ((x (xide-lead--busy-in (plist-get g :dir) a)))
              (format "%s is still at work in its folder" (xide-agent-name x))))
           ((> unmerged 0)
            (format "%s with unresolved conflicts in %s: tell it to finish that merge first"
                    (xide-lead--count unmerged "file") (abbreviate-file-name (plist-get g :dir))))
           ((equal (plist-get g :branch) "HEAD") "its folder is on no branch (detached HEAD)")
           ((equal (plist-get g :branch) target)
            (format "it works on %s directly, so its changes are there already%s" target
                    (if dirty (format " (%s not committed)" (xide-lead--count (length dirty) "file")) "")))
           ((and dirty (not (plist-get g :xide)))
            (format "%s uncommitted in %s, a folder XIDE did not make: commit them there first"
                    (xide-lead--count (length dirty) "file") (abbreviate-file-name (plist-get g :dir))))
           ((and (null dirty) (eql 0 (plist-get g :ahead)))
            (format "nothing new: %s already has everything on %s" target (plist-get g :branch))))))
    (append (list :agent a :name (xide-agent-name a)) (and why (list :why why)) g)))

(defconst xide-lead--as-xide '("-c" "user.name=XIDE" "-c" "user.email=xide@localhost")
  "Git arguments that sign the commits a preview makes: no branch gets them.")

(defun xide-lead--work-commit (row)
  "A commit with everything ROW's agent has, committed or not, for a preview.
It is made with an index of its own: the worktree, its index and every
branch stay as they are.  nil when git cannot make it."
  (if (not (plist-get row :dirty)) (plist-get row :branch)
    (let* ((dir (plist-get row :dir))
           (index (xide--git dir "rev-parse" "--path-format=absolute" "--git-path" "index"))
           ;; a merge it has resolved but not committed
           (other (xide--git dir "rev-parse" "-q" "--verify" "MERGE_HEAD"))
           (tmp (make-temp-name (expand-file-name "xide-index-" temporary-file-directory))))
      (unwind-protect
          (let ((process-environment (cons (concat "GIT_INDEX_FILE=" tmp) process-environment)))
            ;; The real one knows what is unchanged: git reads only the rest.
            ;; By its time git tells that a file may have changed right after.
            (when (and index (file-exists-p index)) (copy-file index tmp nil t))
            (when-let* ((tree (and (xide--git dir "add" "-A") (xide--git dir "write-tree"))))
              (apply #'xide--git dir (append xide-lead--as-xide (list "commit-tree" tree "-m" "preview" "-p" "HEAD")
                                             (and other (list "-p" other))))))
        (when (file-exists-p tmp) (delete-file tmp))))))

(defun xide-lead--merge-tree (top base commit)
  "Merging COMMIT into BASE, done in git's object store only: (CONFLICTS
. TREE).  CONFLICTS is nil, the files that would conflict, or `unknown'
when git cannot tell (merge-tree --write-tree needs git 2.38); TREE is
the merged tree when it is clean."
  (let* ((r (xide-mission--git top "merge-tree" "--write-tree" "--name-only" "--no-messages" base commit))
         (lines (split-string (cdr r) "\n" t)))
    (pcase (car r)
      (0 (cons nil (car lines)))
      (1 (cons (or (delete-dups (cdr lines)) 'unknown) nil))
      (_ (cons 'unknown nil)))))

(defun xide-lead--preview-row (row target top base prior)
  "What merging ROW's agent into TARGET would bring, in a line.
The agents PRIOR are merged before it, one at a time, as merge_agents
does: BASE is TARGET as they leave it, a commit (or TARGET itself).
Returns (LINE . BASE), BASE as ROW's merge would leave it in turn."
  (if-let* ((commit (unless (plist-get row :why) (xide-lead--work-commit row))))
    (let* ((dirty (plist-get row :dirty))
           (stat (string-trim (or (xide--git top "diff" "--shortstat" (concat target "..." commit)) "")))
           ;; committing its work on top keeps BASE an ancestor
           (ff (and (xide--git top "merge-base" "--is-ancestor" base (plist-get row :branch)) t))
           (mt (xide-lead--merge-tree top base commit))
           (conflicts (car mt)))
      (cons
       (format "✓ %s: branch %s, %s%s; %s; %s; %s"
               (plist-get row :name) (plist-get row :branch)
               (xide-lead--count (or (plist-get row :ahead) 0) "commit")
               (if dirty (format " + %s, committed first" (xide-lead--dirty-text dirty)) "")
               (if (string-empty-p stat) "no changes" stat)
               (if ff "fast-forward" "a merge commit")
               (pcase conflicts
                 ('nil "no conflicts")
                 ('unknown "conflicts unknown (git 2.38 or newer can tell)")
                 ((guard (null prior))
                  (format "CONFLICTS in %s: tell the agent to merge %s into its branch first"
                          (string-join conflicts ", ") target))
                 ;; agents merged before it: the conflict may be with their work
                 (_ (format "CONFLICTS in %s once %s %s in: merge %s first, then tell the agent to merge %s into its branch"
                            (string-join conflicts ", ") (string-join prior ", ") (if (cdr prior) "are" "is")
                            (if (cdr prior) "them" "it") target))))
       (cond (conflicts base)        ; that merge would be aborted
             (ff commit)
             ;; the merge commit, in the object store only: no branch moves
             ((apply #'xide--git top (append xide-lead--as-xide (list "commit-tree" (cdr mt) "-p" base "-p" commit
                                                                      "-m" "preview"))))
             (t base))))
    (cons (format "✗ %s: cannot be merged now: %s" (plist-get row :name)
                  (or (plist-get row :why)
                      (format "git cannot commit the work in %s (git add -A fails there)"
                              (abbreviate-file-name (plist-get row :dir)))))
          base)))

(defun xide-lead--preview (lead names into)
  "What merging the agents NAMES into INTO would do, without doing it."
  (let* ((top (or (xide-lead--top lead) (error "The project is not a git repository")))
         (target (xide-lead--target lead into))
         (tdir (xide-mission--checked-out top target))
         (tdirty (and tdir (xide--git-lines tdir "status" "--porcelain" "--untracked-files=no")))
         (rows (mapcar (lambda (n) (xide-lead--row (xide-lead--find lead n) target top))
                       (xide-lead--names names)))
         (base target) (prior nil) (lines nil))
    (dolist (row rows)
      (let ((r (xide-lead--preview-row row target top base (reverse prior))))
        (push (car r) lines)
        (unless (equal (cdr r) base) (push (plist-get row :name) prior))
        (setq base (cdr r))))
    (concat
     (format "Merging into %s%s, one agent at a time in this order:\n" target
             (if tdir (format " (checked out in %s)" (abbreviate-file-name tdir)) " (not checked out)"))
     (if tdirty
         (format "! %s has %s uncommitted in %s: merge_agents refuses until they are committed or stashed.\n"
                 target (xide-lead--count (length tdirty) "file") (abbreviate-file-name tdir))
       "")
     (string-join (nreverse lines) "\n")
     "\n")))

(defun xide-lead--merge-into (top tdir target branch message ff old)
  "Merge BRANCH into TARGET; nil when it worked, else why not.
TDIR is TARGET's checkout, or nil.  FF: TARGET is an ancestor of BRANCH.
OLD is TARGET's commit before.  A merge that fails is aborted, so TARGET
is left as it was."
  (cond
   (tdir
    (let ((r (xide-mission--git tdir "merge" "--no-edit" "-m" message branch)))
      (if (eql 0 (car r))
          (progn
            ;; buffers of the files that changed show the merged text
            (dolist (f (xide--git-lines tdir "diff" "--name-only" old "HEAD"))
              (xide--revert-visiting (expand-file-name f tdir)))
            nil)
        (let ((files (xide--git-lines tdir "diff" "--name-only" "--diff-filter=U")))
          (when (eql 0 (car (xide-mission--git tdir "rev-parse" "-q" "--verify" "MERGE_HEAD")))
            (xide-mission--git tdir "merge" "--abort"))
          (if files
              (format "conflict in %s; the merge was aborted, %s is as it was"
                      (string-join files ", ") target)
            (format "git merge failed (%s); %s is as it was"
                    (xide-lead--flat (cdr r) 200) target))))))
   ;; not checked out anywhere: move the branch, or merge in a scratch worktree
   (ff (let ((r (xide-mission--git top "update-ref" (concat "refs/heads/" target) branch old)))
         (unless (eql 0 (car r)) (format "git update-ref failed: %s" (xide-lead--flat (cdr r) 200)))))
   (t (let ((tmp (ignore-errors
                   (xide--worktree-add top (xide--new-worktree-dir top (concat target "-merge")) target))))
        (if (not tmp) (format "could not check out %s in a worktree to merge there" target)
          (unwind-protect (xide-lead--merge-into top tmp target branch message nil old)
            (xide--worktree-remove top tmp)))))))

(defun xide-lead--merge-row (row target top tdir message)
  "Merge ROW's agent into TARGET; return a line saying how it went.
TDIR is TARGET's checkout, or nil.  Work left uncommitted in the
agent's XIDE worktree is committed first, with MESSAGE or a message
made of its first request."
  (let* ((a (plist-get row :agent)) (name (plist-get row :name))
         (dir (plist-get row :dir)) (branch (plist-get row :branch))
         (title (xide-lead--title a))
         (committed nil))
    (catch 'done
      (when (plist-get row :dirty)
        (let ((err (xide-mission--commit
                    dir (if (and (stringp message) (not (string-empty-p (string-trim message))))
                            (string-trim message)
                          (format "%s: %s" name title)))))
          (when err
            (throw 'done (format "✗ %s: not merged: committing its work failed: %s" name (xide-lead--flat err 200))))
          (setq committed (xide--git dir "rev-parse" "--short" "HEAD"))))
      (let* ((old (xide--git top "rev-parse" target))
             (n (string-to-number (or (xide--git top "rev-list" "--count" (concat target ".." branch)) "0")))
             (ff (and (xide--git top "merge-base" "--is-ancestor" target branch) t))
             (err (xide-lead--merge-into top tdir target branch (format "Merge %s: %s" branch title) ff old)))
        (if err
            (format "✗ %s: not merged: %s%s" name err
                    (if committed (format " (its work was committed on %s as %s)" branch committed) ""))
          (format "✓ %s: merged %s into %s, %s (%s)%s" name branch target (xide-lead--count n "commit")
                  (if ff "fast-forward" "merge commit")
                  (if committed (format "; its uncommitted work was committed first as %s" committed) "")))))))

(defun xide-lead--merge (lead names into messages)
  "Merge the agents NAMES into INTO, one at a time, in that order.
MESSAGES are commit messages for their uncommitted work, in the same order."
  (let* ((top (or (xide-lead--top lead) (error "The project is not a git repository")))
         (target (xide-lead--target lead into))
         (tdir (xide-mission--checked-out top target))
         (agents (mapcar (lambda (n) (xide-lead--find lead n)) (xide-lead--names names)))
         (messages (cond ((vectorp messages) (append messages nil)) ((stringp messages) (list messages))
                         (t messages))))
    (when-let* ((dirty (and tdir (xide--git-lines tdir "status" "--porcelain" "--untracked-files=no"))))
      (error "%s has %s uncommitted in %s: commit or stash them first.  Nothing was merged"
             target (xide-lead--count (length dirty) "file") (abbreviate-file-name tdir)))
    (let ((lines nil) (i 0))
      (dolist (a agents)
        (let ((row (xide-lead--row a target top)))
          (push (if (plist-get row :why)
                    (format "✗ %s: not merged: %s" (plist-get row :name) (plist-get row :why))
                  (xide-lead--merge-row row target top tdir (nth i messages)))
                lines))
        (cl-incf i))
      (concat (string-join (nreverse lines) "\n") "\nNothing was pushed."))))

;;;; The tools that act

(defun xide-lead--tell (lead name message)
  "Send agent NAME the MESSAGE from LEAD."
  (let ((a (xide-lead--find lead name))
        (message (string-trim (format "%s" (or message "")))))
    (when (string-empty-p message) (error "The message is empty"))
    (when (xide-agent-pending-call a)
      (error "%s waits for %s: the user decides first.  Nothing was sent" (xide-agent-name a)
             (string-remove-prefix "waiting for " (xide-lead--status a))))
    (let ((busy (eq (xide-agent-status a) 'working)))
      (xide-agent-send a (format xide-lead--from (xide-agent-name lead) message))
      (if busy
          (format "Queued: %s is working and reads it when its turn ends." (xide-agent-name a))
        (format "Sent: %s is on it." (xide-agent-name a))))))

(defun xide-lead--stop (_lead a)
  "Stop agent A's turn."
  (if (not (memq (xide-agent-status a) '(working waiting)))
      (format "%s was not working (%s): nothing to stop." (xide-agent-name a) (xide-lead--status a))
    (xide-agent-stop a)
    (format "Stopped %s; its conversation is kept, and a message carries it on." (xide-agent-name a))))

;;;; Waiting for agents

(defvar xide-lead--watches nil
  "What leads wait for: plists (:lead ID :ids IDS :names NAMES :left IDS).
:left holds the agents still at work; when none is, the lead is told.")

(defun xide-lead--wait (lead names)
  "Tell LEAD once the agents NAMES have ended their turn."
  (let* ((agents (seq-uniq (mapcar (lambda (n) (xide-lead--find lead n t)) (xide-lead--names names)) #'eq))
         (busy (seq-filter (lambda (a) (eq (xide-agent-status a) 'working)) agents))
         (idle (seq-remove (lambda (a) (memq a busy)) agents)))
    (when busy
      (push (list :lead (xide-agent-id lead) :ids (mapcar #'xide-agent-id busy)
                  :names (mapcar #'xide-agent-name busy) :left (mapcar #'xide-agent-id busy))
            xide-lead--watches))
    (concat
     (if busy
         (format "XIDE will send you a message when %s %s ended %s turn.  End your turn now; do not poll.\n"
                 (string-join (mapcar #'xide-agent-name busy) ", ")
                 (if (cdr busy) "have" "has") (if (cdr busy) "their" "its"))
       "")
     (mapconcat (lambda (a) (format "%s is not working: %s.\n" (xide-agent-name a) (xide-lead--status a)))
                idle ""))))

(defun xide-lead--on-event (agent event &rest _)
  "Note that AGENT ended its turn (EVENT); tell the leads waiting for it
once the other agents they wait for have too."
  (when (and xide-lead--watches
             (or (memq event '(destroyed unloaded))
                 (and (eq event 'status) (not (eq (xide-agent-status agent) 'working)))))
    (let ((id (xide-agent-id agent)) (ready nil))
      (dolist (w xide-lead--watches)
        (when (member id (plist-get w :left))
          (plist-put w :left (remove id (plist-get w :left)))
          (unless (plist-get w :left) (push w ready))))
      (dolist (w ready)
        (setq xide-lead--watches (delq w xide-lead--watches))
        ;; not from inside another agent's event
        (run-at-time 0 nil #'xide-lead--report w)))))

(add-hook 'xide-agent-event-functions #'xide-lead--on-event)

(defun xide-lead--report (w)
  "Tell the lead of watch W how the agents it waited for ended their turn."
  (when-let* ((lead (xide-agent-by-id (plist-get w :lead))))
    (xide-agent-send
     lead
     (concat "XIDE: the agents you waited for have ended their turn.\n"
             (mapconcat
              (lambda (pair)
                (let ((a (xide-agent-by-id (car pair))))
                  (if (not a)
                      (format "- %s: gone (destroyed, or its project was closed)" (cdr pair))
                    (let ((r (xide-agent-last-report a)))
                      (format "- %s: %s%s" (cdr pair) (xide-lead--status a)
                              (if (string-empty-p r) "" (format ". Last reply: %s" (xide-lead--tail r 400))))))))
              (cl-mapcar #'cons (plist-get w :ids) (plist-get w :names))
              "\n"))
     ;; these are not your words: what the lead asks you stays yours to answer
     t)))

;;;; The tools

(defconst xide-lead--tools
  (let ((agent '(agent (type . "string") (description . "The agent's name, as fleet shows it")))
        (agents '(agents (type . "array") (items . ((type . "string")))
                         (description . "Agent names, as fleet shows them, in merge order")))
        (into '(into (type . "string")
                     (description . "The branch to merge into; by default the one checked out in the project's folder"))))
    (list
     (list "fleet"
           "Every agent of the project you lead: what it was asked, its status, its task list, the files it \
edited, its branch against the target branch (commits ahead and behind, uncommitted files), its checks and \
the end of its last reply; then the project's missions.  Call it again for each new question: it changes."
           (xide--schema nil nil) 'read)
     (list "agent_log"
           "One agent's recent conversation (its requests, its replies, the tools it ran), its task list and \
what it waits for."
           (xide--schema (list agent '(messages (type . "integer")
                                                (description . "How many recent messages, 8 by default")))
                         '("agent"))
           'read)
     (list "agent_diff"
           "One agent's changes against the target branch, committed and uncommitted, new files included."
           (xide--schema (list agent into) '("agent")) 'read)
     (list "merge_preview"
           "What merging the agents' work into the target branch would do, without doing it.  Like \
merge_agents it takes them one at a time in the order given, each after the ones before it: for each agent the \
commits and uncommitted files that come in, the lines changed, fast-forward or merge commit, the files that \
would conflict, or why it cannot be merged now."
           (xide--schema (list agents into) '("agents")) 'read)
     (list "wait_for_agents"
           "Have XIDE send you a message when these agents have ended their turn (done, stopped, failed, or \
waiting for the user).  Then end your turn: the message starts your next one."
           (xide--schema (list agents) '("agents")) 'read)
     (list "tell_agent"
           "Send an agent a message in the user's name: a task, a correction, a question.  An agent at work \
reads it when its turn ends.  The user approves each message."
           (xide--schema (list agent '(message (type . "string") (description . "What to tell it")))
                         '("agent" "message"))
           'act)
     (list "stop_agent"
           "Stop an agent's turn; its conversation is kept.  The user approves it."
           (xide--schema (list agent) '("agent")) 'act)
     (list "merge_agents"
           "Merge the agents' work into the target branch, one agent at a time, in the order given.  Work an \
agent left uncommitted in its XIDE worktree is committed first.  Agents still at work are left alone; nothing \
is merged while the target's checkout has uncommitted changes; a conflict aborts that agent's merge and leaves \
the target branch as it was.  Never pushes.  The user approves it: call merge_preview first."
           (xide--schema (list agents into
                               '(messages (type . "array") (items . ((type . "string")))
                                          (description . "Commit messages for the agents' uncommitted work, \
one per agent in the same order (optional)")))
                         '("agents"))
           'act)))
  "The lead's tools: (NAME DESCRIPTION SCHEMA KIND).
KIND `read' runs without asking; `act' asks for approval.")

(defun xide-lead-tools (lead)
  "The tools LEAD has in its mode."
  (pcase (xide-agent-mode lead)
    ('chat nil)
    ('plan (seq-filter (lambda (tl) (eq (nth 3 tl) 'read)) xide-lead--tools))
    (_ xide-lead--tools)))

(defun xide-lead-tool-kind (name)
  "`read' or `act' for the lead's tool NAME, nil for another tool."
  (nth 3 (assoc name xide-lead--tools)))

(defun xide-lead-call (lead name args)
  "Run LEAD's tool NAME with ARGS (an alist): (TEXT . ERRORP)."
  (condition-case err
      (cons (let ((g (lambda (k) (alist-get k args))))
              (pcase name
                ("fleet" (xide-lead--fleet lead))
                ("agent_log" (xide-lead--log lead (funcall g 'agent) (funcall g 'messages)))
                ("agent_diff" (xide-lead--diff lead (funcall g 'agent) (funcall g 'into)))
                ("merge_preview" (xide-lead--preview lead (funcall g 'agents) (funcall g 'into)))
                ("wait_for_agents" (xide-lead--wait lead (funcall g 'agents)))
                ("tell_agent" (xide-lead--tell lead (funcall g 'agent) (funcall g 'message)))
                ("stop_agent" (xide-lead--stop lead (xide-lead--find lead (funcall g 'agent))))
                ("merge_agents" (xide-lead--merge lead (funcall g 'agents) (funcall g 'into)
                                                  (funcall g 'messages)))
                (_ (error "No tool %s" name))))
            nil)
    (error (cons (error-message-string err) t))))

;;;; The MCP server, for Claude Code

(defconst xide-lead-mcp-server "xide"
  "Name of the lead's MCP server: Claude Code calls its tools mcp__xide__NAME.")

(defun xide-lead-mcp-config ()
  "The --mcp-config of a lead's Claude Code: one server inside XIDE."
  (xide-json-encode `((mcpServers . ((,(intern xide-lead-mcp-server)
                                      . ((type . "sdk") (name . ,xide-lead-mcp-server))))))))

(defun xide-lead-allowed-tools ()
  "Claude Code names of the lead's tools that run without asking."
  (mapconcat (lambda (tl) (format "mcp__%s__%s" xide-lead-mcp-server (car tl)))
             (seq-filter (lambda (tl) (eq (nth 3 tl) 'read)) xide-lead--tools)
             ","))

(defun xide-lead-mcp (lead msg)
  "The JSON-RPC answer (an alist) to MCP message MSG from LEAD's Claude Code."
  (let* ((id (alist-get 'id msg))
         (method (alist-get 'method msg))
         (ok (lambda (result) `((jsonrpc . "2.0") (id . ,id) (result . ,result)))))
    (pcase method
      ("initialize"
       (funcall ok `((protocolVersion . ,(or (xide-alist-path msg 'params 'protocolVersion) "2025-06-18"))
                     (capabilities . ((tools . ,(make-hash-table))))
                     (serverInfo . ((name . ,xide-lead-mcp-server) (version . ,xide-version))))))
      ("tools/list"
       ;; alwaysLoad: Claude Code would otherwise hide the tools behind its
       ;; ToolSearch, and the lead would have to look for them first
       (funcall ok `((tools . ,(vconcat (mapcar (lambda (tl) `((name . ,(nth 0 tl)) (description . ,(nth 1 tl))
                                                                 (inputSchema . ,(nth 2 tl))
                                                                 (_meta . ((anthropic/alwaysLoad . t)))))
                                                (xide-lead-tools lead)))))))
      ("tools/call"
       (let* ((name (xide-alist-path msg 'params 'name))
              (res (if (assoc name (xide-lead-tools lead))
                       (xide-lead-call lead name (xide-alist-path msg 'params 'arguments))
                     (cons (format "No tool %s in %s mode" name (xide-agent-mode lead)) t))))
         (funcall ok `((content . [((type . "text") (text . ,(car res)))])
                       (isError . ,(if (cdr res) t :false))))))
      ("ping" (funcall ok (make-hash-table)))
      ;; a notification: nothing to answer, but the control request wants an ack
      ((guard (null id)) `((jsonrpc . "2.0") (result . ,(make-hash-table))))
      (_ `((jsonrpc . "2.0") (id . ,id)
           (error . ((code . -32601) (message . ,(format "Method not found: %s" method)))))))))

;;;; The lead's instructions

(defun xide-lead-system-prompt (lead)
  "The instructions of LEAD."
  (let ((home (xide-agent-home lead)))
    (concat
     (format "You are the lead of the XIDE project %s (%s).  " (xide-project-name home) home)
     "The user's other agents each work on a task of their own, most on their own git branch and worktree.  "
     "You keep track of them for the user and manage them; you do not write code yourself.

Your tools, from XIDE:
- fleet: every agent of the project: what it was asked, its status, its task list, the files it edited, its \
branch against the target branch, its checks and the end of its last reply; then the project's missions.
- agent_log, agent_diff: one agent's recent conversation, or its changes.
- tell_agent: a message to an agent.  stop_agent: stop its turn.
- merge_preview, merge_agents: what merging agents' work into the target branch would bring, and doing it.
- wait_for_agents: XIDE tells you when agents have ended their turn.

How you work:
- Answer from what the tools return, never from memory: the agents move on all the time, so call fleet again \
for each new question.
- The target branch is the one checked out in the project's folder, unless the user names another (main, \
master...).
- Before merge_agents, call merge_preview and tell the user what comes in.  Merge only agents whose work is \
done.  merge_agents commits what an agent left uncommitted in its XIDE worktree, merges one agent at a time and \
never pushes; a conflict aborts that merge and leaves the target branch as it was.
- A conflict is best solved by the agent that wrote the code: tell it to merge the target branch into its own \
branch, resolve the conflicts and commit; then wait_for_agents and merge it again.
- Do not run tests or builds, and do not ask agents to, unless the user asks: the user runs the tests.
- Never approve or deny another agent's action, and do not message an agent that waits for the user's \
approval: say what it waits for; the user decides.
- Missions run their own workers: report on them, do not manage their workers.
- Be brief: a line or two per agent; the user reads you in a narrow panel or on a phone.
- Reply in the language the user writes in.
")))

;;;; Opening the lead

(defun xide-lead--name (home)
  "A name for HOME's new lead: lead, unless an agent is called so already."
  (if (seq-find (lambda (a) (equal (xide-agent-name a) "lead")) xide--agents)
      (let ((base (format "lead-%s" (xide-project-name home))))
        (if (seq-find (lambda (a) (equal (xide-agent-name a) base)) xide--agents)
            (xide--fresh-name base) base))
    "lead"))

(defun xide-lead--create (home)
  "Create the lead of project HOME."
  (let* ((provider (or (bound-and-true-p xide-default-provider) 'claude-code))
         (me (or (xide-tier-model provider (xide-subagent-tier 'lead))
                 (cons xide-default-model xide-default-effort)))
         (lead (xide-agent-create
                :name (xide-lead--name home) :root home :home home
                :provider provider :model (car me) :effort (cdr me)
                :mode (or (plist-get (alist-get 'lead xide-subagent-roles) :mode) 'edit)
                :role 'lead :project (xide-project-name home)
                :branch (or (xide--git home "rev-parse" "--abbrev-ref" "HEAD") ""))))
    lead))

;;;###autoload
(defun xide-lead (&optional home)
  "Open the lead of project HOME (default: the current one).
It is made the first time.
The lead is an agent that keeps track of the project's other agents:
ask it how far they got, or to merge their work into your branch."
  (interactive (list (or (and (derived-mode-p 'xide-list-mode) (xide-list-project-at-point))
                         xide-project)))
  (let* ((home (or home xide-project (user-error "Open a project first")))
         (old (xide-lead-of home))
         (lead (or old (xide-lead--create home))))
    (xide-select-agent lead)
    ;; in its console, made first: a note goes only to a console that is there
    (unless old
      (when (fboundp 'xide-chat-buffer) (xide-chat-buffer lead))
      (xide-agent--emit lead 'info
                        (format "Lead of %s: ask how the agents are doing, or have their work merged.  It writes no code; what it does to the agents asks you first."
                                (xide-project-name home))))
    (when (called-interactively-p 'any)
      (xide-focus-chat)
      (message "Lead of %s (%s): ask it how the agents are doing, or to merge them"
               (xide-project-name home) (xide-model-label (xide-agent-model lead))))
    lead))

(provide 'xide-lead)
;;; xide-lead.el ends here
