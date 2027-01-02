;;; xide-mission.el --- Plan, build in parallel, merge, verify  -*- lexical-binding: t; -*-

;;; Commentary:
;; A mission takes one goal through four stages:
;;
;;  PLAN    a planner agent (the `plan' tier, read-only) explores the code
;;          and splits the goal into items: each with its own branch,
;;          scope, dependencies, acceptance criteria and job tier.  You
;;          review and edit the plan before anything is built.
;;  BUILD   every item gets a git worktree on branch xide/<mission>/<item>
;;          and a worker agent of its tier (`code' or `chore'), at most
;;          `xide-mission-parallel' at a time; an item whose dependencies
;;          are merged starts from the integration branch.  When a worker
;;          is done, its checks run (`xide-mission-checks', the ordinary
;;          pipeline: findings go back to the worker to fix).  No agent
;;          runs the tests unless `xide-mission-run-tests' is set.
;;  MERGE   items that pass are committed and merged, one at a time, into
;;          the branch xide/<mission>/integrate; a conflict is handed to a
;;          merge agent (the `code' tier) in the integration worktree.
;;  VERIFY  a verify agent (the `plan' tier) checks the merged result
;;          against the plan's acceptance criteria.
;;
;; Merging into your own branch is always left to you.  The mission state
;; lives in the planner's `mission' slot and is saved with it.  The
;; workers, the merge agent and the verify agent are the planner's
;; subagents; their own checks are the workers' subagents.

;;; Code:

(require 'xide-core)
(require 'xide-agent)
(require 'xide-pipeline)
(require 'xide-ui)

(declare-function xide--worktree-add "xide")
(declare-function xide--worktree-make "xide")
(declare-function xide-lead--merging-p "xide-lead")
(declare-function xide-git--branch "xide-git")
(declare-function xide-git--merging-p "xide-git")
(declare-function xide--worktree-remove "xide")
(declare-function xide--worktrees "xide")
(declare-function xide--worktrees-remove "xide")
(declare-function xide-cc-gone "xide-claude-code")
(declare-function xide-check-gone "xide-check")
(declare-function xide--new-worktree-dir "xide")
(declare-function xide-select-agent "xide")
(declare-function xide-float-show "xide-float")
(declare-function xide-float-close "xide-float")
(declare-function xide-float-live-p "xide-float")
(declare-function xide-list--agent-at-point "xide-list")
(defvar xide-notify-function)

(defgroup xide-mission nil
  "Missions: plan, build in parallel, merge, verify."
  :group 'xide)

(defcustom xide-mission-parallel 3
  "How many items of a mission are built at the same time."
  :type 'integer)

(defcustom xide-mission-worker-mode 'auto
  "Mode of mission workers: `auto' applies edits and asks before commands
other than read-only git (see the worker role's :shell); tests and builds
run without asking only when `xide-mission-run-tests' is set."
  :type 'symbol)

(defcustom xide-mission-run-tests nil
  "Non-nil lets mission agents run the project's tests themselves.
Nil (the default): you run the tests by hand.  Workers, the merge agent
and the verify agent are told not to run them and check by reading the
code, and the `test' stage is dropped from `xide-mission-checks'."
  :type 'boolean)

(defcustom xide-mission-checks '((code (review test)) (chore review))
  "Checks run on a finished item, by its tier: (TIER . STAGES).
STAGES as in `xide-pipeline-start'; (review test) as one element runs
both in parallel.  A tier with no entry, or nil stages, has no checks.
The `test' stage runs only when `xide-mission-run-tests' is non-nil.
Then the project's own check, the stage `check', comes first, if it has
one (see `xide-check').  No agent runs that, XIDE does: with `check' in a
list here it runs in any case."
  :type '(alist :key-type symbol :value-type sexp))

(defun xide-mission--checks (tier &optional worker)
  "The check stages for TIER, a list, without `test' unless tests run.
WORKER: whose work they are for, and so whose project's check."
  (let* ((stages (alist-get tier xide-mission-checks)) (stages (if (listp stages) stages (list stages)))
         (check (and worker (xide-check-command worker)))
         (stages (if (and check xide-mission-run-tests (not (memq 'check (flatten-tree stages)))) (cons 'check stages) stages))
         (out (append (unless xide-mission-run-tests '(test)) (unless check '(check)))))
    (delq nil (mapcar (lambda (st)
                        (if (listp st)
                            (let ((l (seq-difference st out #'eq)))
                              (if (cdr l) l (car l)))
                          (unless (memq st out) st)))
                      stages))))

(defconst xide-mission--no-tests
  "Do not run the tests, builds or the program: the user runs them by hand."
  "Told to mission agents when `xide-mission-run-tests' is nil.")

(defcustom xide-mission-report-limit 1500
  "Characters of each worker's report the verify agent is given."
  :type 'integer)

;;;; State
;;
;; The planner's `mission' slot, a plist:
;;   :status  planning / review / building / verifying / done / failed / cancelled
;;   :name    the mission's slug, used in branch names
;;   :goal    what the user asked for
;;   :base    branch the mission starts from
;;   :contracts  interfaces every worker relies on (text)
;;   :items   list of item plists:
;;            :id :title :branch :scope :deps :tier :task :accept :test
;;            :state  pending running checking passed merging merged blocked failed
;;            :agent  worker id     :worktree  its directory
;;            :note   why it is blocked or failed
;;            :at     `merge' when it failed there: its work is done
;;   :integrate (BRANCH . DIR)   :merger agent id of a running merge
;;   :verifier agent id          :note  why it stopped
;;   :asked   the planner was asked again for its plan block
;;   :plan-at how many messages the planner had when its plan was taken
;;   :stale   worktrees of items that were built again

(defun xide-mission (agent) "AGENT's mission plist, or nil." (xide-agent-mission agent))

(defun xide-mission--get (agent key) (plist-get (xide-agent-mission agent) key))

(defun xide-mission--put (agent &rest kvs)
  "Set KVS in AGENT's mission, save it and redraw."
  (let ((m (copy-sequence (xide-agent-mission agent))))
    (while kvs (setq m (plist-put m (pop kvs) (pop kvs))))
    (setf (xide-agent-mission agent) m)
    (xide-agent-save-later agent)
    (xide-agent--emit agent 'pipeline)))

(defun xide-mission--item (agent id)
  (seq-find (lambda (it) (equal (plist-get it :id) id)) (xide-mission--get agent :items)))

(defun xide-mission--set-item (agent id &rest kvs)
  "Set KVS in item ID of AGENT's mission."
  (xide-mission--put
   agent :items
   (mapcar (lambda (it)
             (if (not (equal (plist-get it :id) id)) it
               (let ((it (copy-sequence it)) (kv kvs))
                 (while kv (setq it (plist-put it (pop kv) (pop kv))))
                 it)))
           (xide-mission--get agent :items))))

(defun xide-mission--fail (planner id note &optional at)
  "Item ID of PLANNER's mission failed because of NOTE, in stage AT."
  (let ((note (string-trim (replace-regexp-in-string "[ \t\n]+" " " note))))
    (xide-mission--set-item planner id :state 'failed :note note :at at)
    (xide-mission--notify planner (format "item %s stopped: %s" id note))))

(defun xide-mission--all-merged-p (planner)
  "Non-nil when PLANNER's mission has a plan and every item of it is merged."
  (let ((items (xide-mission--get planner :items)))
    (and items (seq-every-p (lambda (it) (eq (plist-get it :state) 'merged)) items))))

(defun xide-mission-planner-of (agent)
  "The planner whose mission AGENT works for (AGENT itself for a planner)."
  (cond ((xide-agent-mission agent) agent)
        ((when-let* ((p (xide-agent-parent-agent agent)))
           (and (xide-agent-mission p) p)))))

(defun xide-mission-item-of (agent)
  "The mission item worker AGENT builds, or nil."
  (when-let* ((p (and (eq (xide-agent-role agent) 'worker) (xide-mission-planner-of agent))))
    (seq-find (lambda (it) (equal (plist-get it :agent) (xide-agent-id agent)))
              (xide-mission--get p :items))))

(defun xide-mission--git (dir &rest args)
  "Run git ARGS in DIR: (EXIT-CODE . OUTPUT)."
  (xide--git-said dir args))

(defvar xide-mission--jobs nil
  "What git is doing in the background, as conses (DIR . PROCESS).")

(defun xide-mission--git-then (then dir &rest args)
  "Run git ARGS in DIR in the background, then THEN with (EXIT-CODE . OUTPUT).
While Emacs exits, nothing new begins."
  (unless xide--exiting (xide-mission--git-start then dir args)))

(defun xide-mission--git-start (then dir args)
  "What `xide-mission--git-then' does with THEN, DIR and ARGS.
Return the process, or nil when there is none."
  (let ((job (list dir)))
    (push job xide-mission--jobs)
    (condition-case err
        (setcdr job (xide--run (append '("git" "-c" "core.quotePath=false") args) dir
                               (lambda (out code)
                                 (setq xide-mission--jobs (delq job xide-mission--jobs))
                                 (funcall then (cons code (string-trim out))))))
      ;; the folder is gone, say
      (error (setq xide-mission--jobs (delq job xide-mission--jobs))
             (funcall then (cons 128 (error-message-string err)))
             nil))))

(defvar xide-mission--patience 10
  "Seconds that git gets to finish in a worktree that is to go.")

(defun xide-mission--await-git (dirs)
  "Wait until git is done in DIRS: they are to go.
A hook of yours that takes longer than `xide-mission--patience' is
ended; return the folders where that was so."
  (let ((end (+ (float-time) xide-mission--patience)) ended job)
    (while (setq job (seq-find (lambda (j) (member (car j) dirs)) xide-mission--jobs))
      (when (> (float-time) end)
        ;; its group: the hook too.  Told so, git takes away its locks
        (if (member (car job) ended) (delete-process (cdr job))
          (ignore-errors (signal-process (- (process-id (cdr job))) 'SIGTERM))
          (push (car job) ended))
        (setq end (+ (float-time) 3)))
      (accept-process-output nil 0.05))
    ended))

(defun xide-mission--notify (planner text)
  "Tell the user about PLANNER's mission: TEXT."
  (xide-agent--emit planner 'info (concat "Mission: " text))
  (when (bound-and-true-p xide-notify-function)
    (funcall xide-notify-function planner text)))

;;;; The plan

(defun xide-mission--slug (s &optional fallback)
  "S as a part of a branch's name: its letters and digits, of any language.
FALLBACK (default: \"\") when it has none."
  (let ((x (downcase (replace-regexp-in-string "[^[:alnum:]._]+" "-" (string-trim s)))))
    ;; Windows passes on only the letters that its settings know
    (when (and (eq system-type 'windows-nt)
               (unencodable-char-position 0 (length x) locale-coding-system nil x))
      (setq x (replace-regexp-in-string "[^[:ascii:]]+" "-" x)))
    ;; a sentence may come without spaces
    (when (> (string-width x) 40)
      (setq x (truncate-string-to-width x 40))
      (when (string-match "\\`\\(.\\{20,\\}\\)-" x) (setq x (match-string 1 x))))
    ;; git refuses ".." and ".lock" at the end
    (setq x (replace-regexp-in-string "\\.\\.+" "." (replace-regexp-in-string "[-.]*-[-.]*" "-" x))
          x (replace-regexp-in-string "\\.lock\\'" "-lock" (string-trim x "[-.]+" "[-.]+")))
    (if (string-empty-p x) (or fallback "") x)))

(defun xide-mission-planner-prompt (name goal home base &optional prior changed)
  "First message of the planner of mission NAME on GOAL in HOME from BASE.
PRIOR, if given, tells what the earlier mission this one continues did.
CHANGED are files in HOME that are not committed as they are."
  (concat
   (format "You are the planner of the XIDE mission \"%s\" in %s (a git repository; the mission starts from branch %s).\n\n"
           name home base)
   (if prior (concat prior "\n\n") "")
   (if changed
       (format "Not committed here, so the workers will not have it (they start from the last commit of %s): %s%s.  \
Put what they need of it into their tasks, or say in your summary that it should be committed first.\n\n"
               base (string-join (seq-take changed 20) ", ")
               (if (> (length changed) 20) (format " and %d more" (- (length changed) 20)) ""))
     "")
   "Goal:\n" goal "\n\n"
   "Explore the code (read-only: you cannot change files).  Then split the work into items that \
separate agents build in parallel, each on its own git branch; XIDE merges the branches one by one.\n"
   "- Make items independent: give each its own files (its scope), so the merges do not conflict.\n"
   "- When items must share an interface, define it exactly in \"contracts\" (names, signatures, \
data shapes), or make a first item that creates it and let the others depend on it.\n"
   "- Prefer 2 to 6 items.  Tier \"code\" is for real programming (a strong model); \"chore\" for \
mechanical work such as docs, config or simple renames (a cheaper model).\n"
   "- Each item's task must stand on its own: its worker sees the goal, the contracts and a one-line \
summary of the other items, nothing else.\n"
   "- Give each item acceptance criteria that can be checked by reading the code or running a command, \
and the command that runs its tests, if there is one.\n\n"
   "Write a short summary for the user first.  End your reply with the plan in exactly this form \
(JSON in a fenced block tagged xide-plan):\n\n"
   "```xide-plan\n"
   "{\"contracts\": \"...\",\n"
   " \"items\": [{\"id\": \"1\", \"title\": \"...\", \"branch\": \"short-slug\", \"scope\": \"paths it owns\",\n"
   "            \"deps\": [], \"tier\": \"code\", \"task\": \"what to do, in detail\",\n"
   "            \"accept\": \"acceptance criteria\", \"test\": \"test command, or empty\"}]}\n"
   "```\n"))

(defun xide-mission--str (v)
  "V as a trimmed string."
  (cond ((null v) "") ((eq v :null) "") ((stringp v) (string-trim v))
        ((numberp v) (number-to-string v))
        ((listp v) (mapconcat #'xide-mission--str v "\n"))
        (t (format "%s" v))))

(defun xide-mission--check (items)
  "Normalize ITEMS and check them: unique ids and branches, known
dependencies, no cycles, known tiers.  Signal an error otherwise."
  (let ((ids (mapcar (lambda (it) (plist-get it :id)) items)))
    (unless items (error "The plan has no items"))
    (unless (= (length ids) (length (delete-dups (copy-sequence ids))))
      (error "Two items have the same id"))
    (dolist (it items)
      (when (string-empty-p (plist-get it :id)) (error "An item has no id"))
      (unless (memq (plist-get it :tier) '(code chore))
        (error "Item %s: tier must be code or chore" (plist-get it :id)))
      (dolist (d (plist-get it :deps))
        (unless (member d ids) (error "Item %s depends on unknown item %s" (plist-get it :id) d))))
    (let ((branches (mapcar (lambda (it) (plist-get it :branch)) items)))
      (unless (= (length branches) (length (delete-dups (copy-sequence branches))))
        (error "Two items have the same branch")))
    ;; cycles: repeatedly take the items whose dependencies are all taken
    (let ((done nil) (left items) progress)
      (while left
        (setq progress nil)
        (dolist (it left)
          (when (seq-every-p (lambda (d) (member d done)) (plist-get it :deps))
            (push (plist-get it :id) done)
            (setq left (delq it left) progress t)))
        (unless progress (error "The dependencies of items %s form a cycle"
                                (mapconcat (lambda (it) (plist-get it :id)) left ", ")))))
    items))

(defun xide-mission--item-from (pl)
  "A plan item from plist PL (parsed JSON or the review buffer)."
  (list :id (xide-mission--str (plist-get pl :id))
        :title (xide-mission--str (plist-get pl :title))
        :branch (seq-find (lambda (b) (not (string-empty-p b)))
                          (mapcar (lambda (v) (xide-mission--slug (xide-mission--str v)))
                                  (list (plist-get pl :branch) (plist-get pl :title)
                                        (concat "item-" (xide-mission--str (plist-get pl :id))))))
        :scope (xide-mission--str (plist-get pl :scope))
        :deps (let ((d (plist-get pl :deps)))
                (mapcar #'xide-mission--str (if (listp d) d (split-string (xide-mission--str d) "[ ,]+" t))))
        :tier (intern (downcase (let ((tr (xide-mission--str (plist-get pl :tier))))
                                  (if (string-empty-p tr) "code" tr))))
        :task (xide-mission--str (plist-get pl :task))
        :accept (xide-mission--str (plist-get pl :accept))
        :test (xide-mission--str (plist-get pl :test))
        :state 'pending))

(defun xide-mission-parse-plan (text)
  "The plan in the last xide-plan block of TEXT: (CONTRACTS . ITEMS), or nil."
  (let (json (start 0))
    (while (string-match "```[ \t]*xide-plan[ \t]*\n\\(\\(?:.\\|\n\\)*?\\)\n[ \t]*```" text start)
      (setq json (match-string 1 text) start (match-end 0)))
    (when json
      (let* ((pl (json-parse-string json :object-type 'plist :array-type 'list
                                    :null-object nil :false-object nil))
             (items (mapcar #'xide-mission--item-from (plist-get pl :items))))
        (cons (xide-mission--str (plist-get pl :contracts)) (xide-mission--check items))))))

;;;; Starting a mission

(defun xide-mission--branches (top)
  "The names of the branches of the repository at TOP."
  (xide--git-lines top "for-each-ref" "--format=%(refname:lstrip=2)" "refs/heads"))

(defun xide-mission--check-base (top base &optional branches)
  "BASE, which a mission in the repository at TOP is to start from.
Signal a clear error unless it names a commit.  One of the BRANCHES does;
a repository without commits has a branch, by name, but no commit to
branch from.  What is no branch (a tag, say) becomes the commit's id."
  (cond ((member base (cons "HEAD" branches)) base)
        ((xide--git top "rev-parse" "--verify" "--quiet" (concat base "^{commit}")))
        (t (user-error "Branch %s has no commits yet; commit once first (git add -A && git commit -m init --allow-empty)"
                       base))))

(defun xide-mission--fresh-slug (taken name)
  "NAME, numbered if one of the branches TAKEN is xide/NAME or xide/NAME/..."
  (let ((n 1) (slug name))
    ;; to git a branch is a file, and the branches under it need a folder there
    (when (member "xide" taken)
      (user-error "Rename the branch xide first (git branch -m xide NEW): git cannot make xide/%s/... beside it" name))
    (while (seq-some (lambda (b) (string-match-p (format "\\`xide/%s\\(?:/\\|\\'\\)" (regexp-quote slug)) b)) taken)
      (setq slug (format "%s-%d" name (cl-incf n))))
    slug))

(defun xide-mission--integration (top name base)
  "Make the worktree that mission NAME merges in, from BASE: (BRANCH . DIR)."
  (let* ((branch (format "xide/%s/integrate" name)) (dir (xide--new-worktree-dir top branch)))
    (cons branch
          (if (member branch (xide-mission--branches top))
              ;; only its folder was removed
              (xide--worktree-make top dir branch nil "--force")
            (xide--worktree-make top dir branch (xide--branch-ref base))))))

(defun xide-mission--planner (home top slug base status goal &optional from)
  "Create the planner of mission SLUG on GOAL in HOME, a project of repository TOP.
The mission is in STATUS, starts from branch BASE and continues the one
of planner FROM, if given.  The planner reads what the workers start
from: when HOME has other code than BASE checked out, that is the
worktree the mission is merged in later."
  (let* ((provider (or (bound-and-true-p xide-default-provider) 'claude-code))
         (me (or (xide-tier-model provider 'plan) (cons xide-default-model xide-default-effort)))
         (ig (unless (or (and (equal (xide-git--branch home) base) (not (equal base "HEAD")))
                         (equal (xide--git home "rev-parse" "HEAD") (xide--git top "rev-parse" (xide--branch-ref base))))
               (xide-mission--integration top slug base)))
         (planner (xide-agent-create :name (concat "mission-" slug)
                                     :root (if ig (xide--home-in (cdr ig) home) home) :home home
                                     :provider provider :model (car me) :effort (cdr me)
                                     :mode 'edit :role 'planner
                                     :project (xide-project-name home) :branch (if ig (car ig) base))))
    (setf (xide-agent-mission planner)
          (list :status status :name slug :goal goal :base base :items nil
                :integrate ig :from (and from (xide-mission--get from :name))))
    (xide-agent-save-later planner)
    planner))

;;;###autoload
(defun xide-mission-start (goal &optional name base home from)
  "Start a mission on GOAL: a planner splits it into items built in parallel.
NAME is the mission's short name (used in branch names), BASE the branch
it starts from, HOME the project (default: the current one).  FROM is the
planner of an earlier mission this one continues: its planner is told
what that mission did."
  (let* ((home (or home xide-project (user-error "Open a project first")))
         (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
         (branches (xide-mission--branches top))
         (base (xide-mission--check-base top (or base (xide-git--branch home)) branches))
         ;; a fresh branch prefix: xide/<slug>/...
         (slug (xide-mission--fresh-slug branches (xide-mission--slug (or name goal) "mission"))))
    (when (string-empty-p (string-trim goal)) (user-error "No goal"))
    (let* ((planner (xide-mission--planner home top slug base 'planning goal from))
           (root (xide-agent-root planner))
           ;; (a worktree of its own is as BASE is)
           (changed (unless (xide-mission--get planner :integrate)
                      (mapcar (lambda (l) (substring l 3)) (xide--git-lines root "status" "--porcelain")))))
      (xide-agent-send planner (xide-mission-planner-prompt
                                slug goal root base (and from (xide-mission--prior from base)) changed))
      (when changed
        (xide-agent--emit planner 'info
                          (format "Mission: %d file%s here %s not committed; its workers start without that"
                                  (length changed) (if (cdr changed) "s" "") (if (cdr changed) "are" "is"))))
      planner)))

;;;; Importing a plan

;;;###autoload
(defun xide-mission-import-plan (file &optional name base home)
  "Start a mission from the plan saved in FILE, without a planner.
FILE is plan text as shown by \\`D' on a mission card (`## ID' sections).
The mission is ready to build: review it with \\`D' or build it with \\`B'.
NAME is the mission's short name, BASE the branch it starts from."
  (interactive
   (let* ((home (or xide-project (user-error "Open a project first (C-c a a)")))
          (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
          (file (read-file-name "Plan file: " nil nil t))
          (name (read-string "Mission name: "
                             (xide-mission--slug (file-name-base file))))
          (cur (xide-git--branch home))
          (base (xide--read-row "Start from branch" (mapcar #'list (xide-mission--branches top)) t cur)))
     (list file name base home)))
  (let* ((home (or home xide-project (user-error "Open a project first")))
         (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
         (parsed (condition-case err
                     (xide-mission-parse-text
                      (with-temp-buffer (insert-file-contents file) (buffer-string)))
                   (error (user-error "Plan %s: %s" (abbreviate-file-name file)
                                      (error-message-string err)))))
         (items (cddr parsed)))
    (unless items (user-error "No items in %s (each item starts with \"## ID\")" file))
    (let* ((branches (xide-mission--branches top))
           (base (xide-mission--check-base top (or base (xide-git--branch home)) branches))
           (slug (xide-mission--fresh-slug
                  branches (xide-mission--slug (or name (file-name-base file)) "mission")))
           (goal (if (string-empty-p (car parsed)) (format "Plan from %s" (file-name-nondirectory file))
                   (car parsed)))
           (planner (xide-mission--planner home top slug base 'review goal)))
      (xide-mission-apply-plan planner goal (cadr parsed) items)
      (when (called-interactively-p 'any)
        (xide-select-agent planner)
        (message "Mission %s: plan imported (%s); D reviews it, B builds it" slug (xide-count (length items) "item")))
      planner)))

;;;; Entering the goal in a buffer
;;
;; The buffer has two buttons, Start and Cancel, the mission's name and
;; start branch as fields, and the goal under a line.  The mission it is
;; for is kept in `xide-mission--goal-for' as well as in the buffer: a
;; hook of yours that resets the buffer's mode cannot lose it.

(defvar-local xide-mission--goal-home nil "Project the mission goal buffer is for.")
(defvar-local xide-mission--goal-from nil
  "Planner of the earlier mission the goal buffer's mission continues.")
(put 'xide-mission--goal-home 'permanent-local t)
(put 'xide-mission--goal-from 'permanent-local t)

(defvar xide-mission--goal-for nil
  "(HOME . FROM) of the goal buffer last opened.")

(defvar xide-mission-goal-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-c") #'xide-mission-goal-submit)
    (define-key m (kbd "C-c C-k") #'xide-mission-goal-cancel)
    m))

(define-derived-mode xide-mission-goal-mode text-mode "XIDE-Goal"
  "Write a mission's goal, then press its Start button.
\\{xide-mission-goal-mode-map}"
  (setq-local char-width-table (xide-width-table)))

(defconst xide-mission--goal-rule "──── goal "
  "Start of the line above the goal in the goal buffer.")

(define-button-type 'xide-mission-button 'face nil 'follow-link t)

(defun xide-mission--goal-button (label color action help)
  "Insert a button LABEL in COLOR that runs ACTION."
  (let ((face `(:foreground ,(xide-c color) :background ,(xide-mix (xide-ui-layer-bg) color 0.16)
                            :weight bold :underline nil
                            :box (:line-width (-1 . -1) :color ,(xide-mix (xide-ui-layer-bg) color 0.5)))))
    ;; a type without a face of its own: the `button' face would show
    ;; through once font lock clears `face'; font lock paints it instead
    (insert-text-button (concat " " label " ")
                        :type 'xide-mission-button
                        'action (lambda (_) (funcall action))
                        'help-echo help
                        'face face 'font-lock-face face)))

(defun xide-mission--default-base (home from)
  "Branch a mission in the project HOME starts from, continuing FROM.
FROM's merged branch while it exists, else the branch checked out in HOME."
  (let ((ig (and from (car (xide-mission--get from :integrate)))))
    (if (and ig (member ig (xide-mission--branches home))) ig
      (xide-git--branch home))))

(defun xide-mission--next-name (from)
  "Name for a mission continuing FROM: thing-2 and thing give thing.
It is numbered when the mission starts (thing-2, thing-3)."
  (replace-regexp-in-string "-[0-9]+\\'" "" (xide-mission--get from :name)))

(defun xide-mission--check-merged (planner)
  "Signal a user error unless PLANNER's mission has merged something."
  (unless (seq-some (lambda (it) (eq (plist-get it :state) 'merged)) (xide-mission--get planner :items))
    (user-error "Mission %s has nothing merged yet (it is %s)"
                (xide-mission--get planner :name) (xide-mission--get planner :status))))

(defun xide-mission-continue-with (from goal)
  "Start a mission on GOAL that continues FROM, with the default name and branch."
  (xide-mission--check-merged from)
  (when (string-empty-p (string-trim goal)) (user-error "No goal"))
  (let ((home (xide-agent-home from)))
    (xide-mission-start (string-trim goal) (xide-mission--next-name from)
                        (xide-mission--default-base home from) home from)))

(defun xide-mission--goal-fill (home from)
  "Write the goal buffer's frame for a mission in HOME (continuing FROM)."
  (let* ((base (xide-mission--default-base home from))
         (name (if from (xide-mission--next-name from) ""))
         (start (point)))
    (xide-mission--goal-button "▶ Start mission" 'cyan
                               (lambda () (xide-mission--goal-start home from))
                               "Start the mission: its planner reads the code and writes a plan")
    (insert "  ")
    (xide-mission--goal-button "✕ Cancel" 'dim #'xide-mission-goal-cancel
                               "Close; the text is kept for next time")
    (insert "\n"
            (propertize
             (concat
              (if from
                  (format "Continue mission %s: write what to improve or add next, under the line.\nIts planner is told the earlier goal, its items and the verify report.\n"
                          (xide-mission--get from :name))
                (format "New mission in %s: write the goal under the line; several lines are fine.\n"
                        (xide-project-name home)))
              "An empty name is taken from the goal; the branch is where the mission starts.\n")
             'face `(:foreground ,(xide-c 'dim)))
            "\n")
    (add-text-properties start (point) '(read-only t front-sticky t rear-nonsticky t))
    (insert (format "name:   %s\nbranch: %s\n" name base))
    (let ((p (point)))
      (insert (propertize (concat xide-mission--goal-rule (make-string 40 ?─)) 'face `(:foreground ,(xide-c 'faint)))
              "\n")
      (add-text-properties p (1- (point)) '(read-only t rear-nonsticky t))
      (add-text-properties (1- (point)) (point) '(read-only t rear-nonsticky t)))))

(defun xide-mission--goal-fields ()
  "The goal buffer's (NAME BRANCH GOAL), as written."
  (save-excursion
    (goto-char (point-min))
    (let* ((rule (or (search-forward (concat "\n" xide-mission--goal-rule) nil t)
                     (user-error "The goal buffer has lost its line; close it and start again")))
           (head (buffer-substring-no-properties (point-min) rule))
           (field (lambda (key)
                    (and (string-match (format "^%s:[ \t]*\\(.*\\)$" key) head)
                         (string-trim (match-string 1 head)))))
           (goal (buffer-substring-no-properties (line-beginning-position 2) (point-max))))
      (list (funcall field "name") (funcall field "branch")
            (string-trim
             (mapconcat #'identity
                        (seq-remove (lambda (l) (string-prefix-p "#" l)) (split-string goal "\n"))
                        "\n"))))))

;;;###autoload
(defun xide-mission-new (&optional from)
  "Write the goal of a new mission in a buffer, then press Start.
The buffer has a Start and a Cancel button, the name and the start
branch as fields, and the goal under the line.  FROM is the planner of
an earlier mission the new one continues."
  (interactive)
  (let* ((home (or (and from (xide-agent-home from)) xide-project
                   (user-error "Open a project first (C-c a a)")))
         (buf (get-buffer-create "*xide-mission-goal*")))
    (unless (xide--repo-top home) (user-error "A mission needs a git repository"))
    (with-current-buffer buf
      (unless (eq major-mode 'xide-mission-goal-mode) (xide-mission-goal-mode))
      ;; a draft is kept, unless it was written for another mission
      (unless (and (> (buffer-size) 0) (eq from xide-mission--goal-from)
                   (equal home xide-mission--goal-home)
                   (save-excursion (goto-char (point-min))
                                   (search-forward xide-mission--goal-rule nil t)))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (xide-mission--goal-fill home from))
        ;; what you undo is what you wrote, not what was there
        (setq buffer-undo-list nil))
      (setq xide-mission--goal-home home
            xide-mission--goal-from from
            xide-mission--goal-for (cons home from))
      (goto-char (point-max)))
    (if (fboundp 'xide-float-show)
        (xide-float-show buf (if from (format "Continue %s" (xide-mission--get from :name)) "Mission goal"))
      (pop-to-buffer buf))))

(defun xide-mission--prior (planner base)
  "What PLANNER's mission did, told to a mission that continues it from BASE."
  (let* ((ig (car (xide-mission--get planner :integrate)))
         (v (xide-agent-by-id (xide-mission--get planner :verifier)))
         (report (and v (xide-agent-last-report v))))
    (concat
     (format "This mission continues the earlier mission \"%s\"%s.  "
             (xide-mission--get planner :name)
             (if ig (format " (its result is on branch %s)" ig) ""))
     (if (and ig (equal base ig))
         "You start from that result: its work is in the code you read.\n"
       (format "You start from %s; check in the code how much of the earlier work it has.\n" base))
     "\nThe earlier goal:\n" (or (xide-mission--get planner :goal) "") "\n\n"
     "Its items:\n"
     (mapconcat (lambda (it) (format "- %s %s: %s" (plist-get it :id) (plist-get it :title)
                                     (plist-get it :state)))
                (xide-mission--get planner :items) "\n")
     (if (string-empty-p (or report "")) ""
       (concat "\n\nThe earlier verify report:\n"
               (xide-truncate report xide-mission-report-limit)))
     "\n\nPlan only the new goal below.  Do not redo work that is done; build on it.")))

(defun xide-mission-continue (planner &optional goal)
  "Start a new mission that carries on from PLANNER's mission.
You write what to improve or add; the new planner is told the earlier
goal, its items and its verify report, and starts by default from the
earlier mission's merged branch.  GOAL: what is written there already."
  (interactive (list (xide-mission--target)))
  (let ((st (xide-mission--get planner :status)))
    (xide-mission--check-merged planner)
    (unless (or (eq st 'done)
                (y-or-n-p (format "Mission %s is %s, not verified.  Continue from what is merged? "
                                  (xide-mission--get planner :name) st)))
      (user-error "Cancelled"))
    (xide-mission-new planner)
    (when goal
      (with-current-buffer "*xide-mission-goal*"
        (goto-char (point-max))
        (insert goal)))))

(defun xide-mission--goal-close (buf &optional kill)
  "Close the window showing the goal buffer BUF; KILL it too."
  (let ((win (get-buffer-window buf t)))
    (cond ((and win (fboundp 'xide-float-live-p) (xide-float-live-p)
                (eq (window-frame win) (bound-and-true-p xide-float--frame)))
           (xide-float-close))
          ((window-live-p win) (ignore-errors (quit-window nil win)))))
  (when kill (kill-buffer buf)))

(defun xide-mission-goal-cancel ()
  "Close the goal buffer without starting a mission (the text is kept)."
  (interactive)
  (xide-mission--goal-close (get-buffer-create "*xide-mission-goal*")))

(defun xide-mission-goal-submit ()
  "Start the mission written in the goal buffer (its Start button)."
  (interactive)
  (let ((for (if xide-mission--goal-home
                 (cons xide-mission--goal-home xide-mission--goal-from)
               xide-mission--goal-for)))
    (unless (car for) (user-error "No mission goal is open (C-c a M writes one)"))
    (xide-mission--goal-start (car for) (cdr for))))

(defun xide-mission--goal-start (home from)
  "Start the mission written in the goal buffer, in HOME, continuing FROM."
  (let ((buf (or (get-buffer "*xide-mission-goal*") (user-error "No mission goal is open"))))
    (with-current-buffer buf
      (pcase-let* ((from (and from (memq from xide--agents) from))
                   (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
                   (`(,name ,base ,goal) (xide-mission--goal-fields))
                   (branches (xide-mission--branches top)))
        (when (string-empty-p goal) (user-error "Write the goal under the line first"))
        (when (string-empty-p (or base "")) (user-error "Write the start branch after \"branch:\""))
        (unless (member base branches)
          (user-error "No branch %s here; branches: %s" base (string-join branches ", ")))
        (let* ((name (if (string-empty-p (or name ""))
                         (xide-mission--slug (string-join (seq-take (split-string goal) 4) "-"))
                       name))
               (planner (xide-mission-start goal name base home from)))
          (xide-mission--goal-close buf t)
          (xide-select-agent planner)
          (message "Mission %s: the planner is reading the code; you review its plan before anything is built"
                   (xide-mission--get planner :name))
          planner)))))

;;;; Reviewing the plan

(defvar-local xide-mission--review-planner nil "Planner whose plan this buffer edits.")
(put 'xide-mission--review-planner 'permanent-local t)

(defvar xide-mission-review-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-c") #'xide-mission-review-dispatch)
    (define-key m (kbd "C-c C-k") #'xide-mission-review-close)
    m))

(define-derived-mode xide-mission-review-mode text-mode "XIDE-Plan"
  "Edit a mission's plan; \\[xide-mission-review-dispatch] builds it.
\\{xide-mission-review-mode-map}"
  (setq-local char-width-table (xide-width-table))
  (setq-local font-lock-defaults
              '((("^## .*$" . font-lock-function-name-face)
                 ("^#.*$" . font-lock-comment-face)
                 ("^\\(title\\|branch\\|tier\\|deps\\|scope\\|test\\|accept\\|task\\|contracts\\|goal\\):"
                  . font-lock-keyword-face))))
  (setq-local truncate-lines nil))

(defun xide-mission--indent (s)
  (mapconcat (lambda (l) (concat "  " l)) (split-string (or s "") "\n") "\n"))

(defun xide-mission-plan-text (planner)
  "PLANNER's plan as editable text."
  (let ((m (xide-mission planner)))
    (concat
     (format "# Mission %s, from branch %s.  Edit freely, then press Build plan.\n"
             (plist-get m :name) (plist-get m :base))
     "# An item is a \"## ID\" heading and its fields; delete an item by deleting its section.\n"
     "# tier: code (strong model) or chore (cheaper model).  deps: ids, separated by spaces.\n\n"
     "goal:\n" (xide-mission--indent (plist-get m :goal)) "\n\n"
     "contracts:\n" (xide-mission--indent (plist-get m :contracts)) "\n\n"
     (mapconcat
      (lambda (it)
        (concat (format "## %s\n" (plist-get it :id))
                (format "title: %s\nbranch: %s\ntier: %s\ndeps: %s\nscope: %s\ntest: %s\n"
                        (plist-get it :title) (plist-get it :branch) (plist-get it :tier)
                        (string-join (plist-get it :deps) " ") (plist-get it :scope)
                        (plist-get it :test))
                (if (eq (plist-get it :state) 'pending) ""
                  (format "# %s - already started; changes to it are ignored\n" (plist-get it :state)))
                "accept:\n" (xide-mission--indent (plist-get it :accept)) "\n"
                "task:\n" (xide-mission--indent (plist-get it :task)) "\n"))
      (plist-get m :items) "\n"))))

(defun xide-mission--fields (text)
  "Fields of TEXT: \"key: value\" lines, or \"key:\" and indented lines."
  (let (out key)
    (dolist (line (split-string text "\n"))
      (cond ((string-prefix-p "#" line))
            ((string-match "\\`\\([a-z]+\\):[ \t]*\\(.*\\)\\'" line)
             (setq key (intern (concat ":" (match-string 1 line))))
             (setq out (plist-put out key (match-string 2 line))))
            ((and key (string-match "\\`  ?\\(.*\\)\\'" line))
             (let ((old (plist-get out key)))
               (setq out (plist-put out key (if (string-empty-p old) (match-string 1 line)
                                              (concat old "\n" (match-string 1 line)))))))))
    out))

(defun xide-mission-parse-text (text)
  "Plan edited as TEXT: (GOAL CONTRACTS . ITEMS)."
  (let* ((parts (split-string text "^## " ))
         (head (xide-mission--fields (car parts)))
         (items (mapcar (lambda (sec)
                          (let* ((nl (or (string-search "\n" sec) (length sec)))
                                 (pl (xide-mission--fields (substring sec nl))))
                            (xide-mission--item-from
                             (plist-put pl :id (string-trim (substring sec 0 nl))))))
                        (cdr parts))))
    (cons (string-trim (or (plist-get head :goal) ""))
          (cons (string-trim (or (plist-get head :contracts) ""))
                (xide-mission--check items)))))

(defun xide-mission-review (planner)
  "Show PLANNER's plan for review; its Build plan button builds it."
  (interactive (list (xide-mission--target)))
  (unless (memq (xide-mission--get planner :status) '(review building))
    (user-error "No plan to review yet (the mission is %s)" (xide-mission--get planner :status)))
  (let ((buf (get-buffer-create (format "*xide-plan: %s*" (xide-mission--get planner :name)))))
    (with-current-buffer buf
      (xide-mission-review-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; the buttons know their planner: nothing is lost if the mode is reset
        (xide-mission--goal-button "▶ Build plan" 'cyan
                                   (lambda () (xide-mission--build-reviewed planner buf))
                                   "Build the plan as written here")
        (insert "  ")
        (xide-mission--goal-button "✕ Close" 'dim (lambda () (xide-mission--goal-close buf t))
                                   "Close; the mission waits until you build it")
        (insert "\n")
        (add-text-properties (point-min) (point) '(read-only t front-sticky t rear-nonsticky t))
        (insert (xide-mission-plan-text planner))
        (goto-char (point-min))
        (forward-line 1))
      (setq xide-mission--review-planner planner buffer-undo-list nil)
      (set-buffer-modified-p nil))
    (if (fboundp 'xide-float-show)
        (xide-float-show buf (format "Plan · %s" (xide-mission--get planner :name)))
      (pop-to-buffer buf))))

(defun xide-mission-review-close ()
  "Close the plan; the mission waits until you build it."
  (interactive)
  (unless (derived-mode-p 'xide-mission-review-mode) (user-error "Not a plan buffer"))
  (xide-mission--goal-close (current-buffer) t))

(defun xide-mission-review-dispatch ()
  "Take the edited plan and build it (its Build plan button)."
  (interactive)
  (xide-mission--build-reviewed
   (or xide-mission--review-planner (user-error "Not a plan buffer"))
   (current-buffer)))

(defun xide-mission--build-reviewed (planner buf)
  "Build PLANNER's plan as edited in BUF."
  (let ((parsed (condition-case err
                    (xide-mission-parse-text (with-current-buffer buf
                                               (buffer-substring-no-properties (point-min) (point-max))))
                  (error (user-error "Plan: %s" (error-message-string err))))))
    (unless (memq planner xide--agents) (user-error "The mission's planner is gone"))
    (xide-mission-apply-plan planner (car parsed) (cadr parsed) (cddr parsed))
    (xide-mission--goal-close buf t)
    (xide-mission-dispatch planner)
    (xide-mission--announce-build planner)))

(defun xide-mission--announce-build (planner)
  "Tell what building PLANNER's plan did: workers started, or why not."
  (let ((n (length (xide-agent-children planner)))
        (note (xide-mission--get planner :note)))
    (message "Mission %s: %s%s"
             (xide-mission--get planner :name)
             (if (eq (xide-mission--get planner :status) 'failed) "build failed" 
               (format "building - %d worker%s started (RET on an item in the fleet opens its console)"
                       n (if (= n 1) "" "s")))
             (if note (format " - %s" note) ""))))

(defun xide-mission-build (planner)
  "Build PLANNER's plan as it is, without opening it first."
  (interactive (list (xide-mission--target)))
  (unless (eq (xide-mission--get planner :status) 'review)
    (user-error "Nothing to build: the mission is %s (D reviews a plan, T resumes)"
                (xide-mission--get planner :status)))
  (xide-mission-dispatch planner)
  (xide-mission--announce-build planner))

(defun xide-mission-apply-plan (planner goal contracts items)
  "Make GOAL, CONTRACTS and ITEMS PLANNER's plan.
Items already started keep their state, branch and worker."
  (let* ((old (xide-mission--get planner :items))
         (items (mapcar (lambda (it)
                          (let ((was (seq-find (lambda (o) (equal (plist-get o :id) (plist-get it :id))) old)))
                            (if (and was (not (eq (plist-get was :state) 'pending))) was it)))
                        items))
         ;; what is merged or under way stays part of the mission even if the new plan forgets it
         (kept (seq-remove (lambda (o) (or (eq (plist-get o :state) 'pending)
                                           (seq-find (lambda (it) (equal (plist-get it :id) (plist-get o :id)))
                                                     items)))
                           old))
         (items (append kept items)))
    (xide-mission--put planner :goal (if (string-empty-p goal) (xide-mission--get planner :goal) goal)
                       :contracts contracts :items items)))

;;;; Building

(defun xide-mission--top (planner &optional gone)
  "The repository of PLANNER's project.
When there is none any more: an error, or with GONE where it was."
  (let ((home (xide-agent-home planner)))
    (or (xide--repo-top home)
        (if gone home (error "%s is not a git repository" home)))))

(defun xide-mission--integrate (planner &optional soon)
  "(BRANCH . DIR) of PLANNER's integration worktree, created on first use.
SOON: its files may be there later."
  (let ((ig (xide-mission--get planner :integrate)))
    (when (and ig (not soon)) (xide--made-now (cdr ig)))
    (unless (and ig (file-directory-p (cdr ig)))
      (setq ig (xide-mission--integration (xide-mission--top planner) (xide-mission--get planner :name)
                                          (xide-mission--get planner :base)))
      (xide-mission--put planner :integrate ig)
      (when-let* ((err (and (not soon) (xide--made-now (cdr ig)))))
        (error "git worktree failed: %s" err)))
    ig))

(defun xide-mission-dispatch (planner)
  "Start building PLANNER's plan."
  (interactive (list (xide-mission--target)))
  (unless (xide-mission--get planner :items) (user-error "The plan has no items"))
  (xide-mission--put planner :status 'building :note nil)
  (xide-mission--integrate planner t)
  (xide-mission-advance planner))

(defun xide-mission--worker-prompt (planner item)
  "First message of the worker of ITEM in PLANNER's mission."
  (let ((m (xide-mission planner)))
    (concat
     (format "You are a worker of the XIDE mission \"%s\": one of several agents that build parts of one goal \
in parallel, each on its own git branch.  XIDE merges the branches when their checks pass.\n\n"
             (plist-get m :name))
     "Mission goal:\n" (plist-get m :goal) "\n\n"
     "The whole plan (other workers build the other items):\n"
     (mapconcat (lambda (it)
                  (format "- %s %s%s%s" (plist-get it :id) (plist-get it :title)
                          (if (plist-get it :deps) (format " (after %s)" (string-join (plist-get it :deps) ", ")) "")
                          (if (eq it item) "   <- yours" "")))
                (plist-get m :items) "\n")
     "\n\n"
     (if (string-empty-p (or (plist-get m :contracts) "")) ""
       (concat "Contracts every worker relies on (do not change them):\n" (plist-get m :contracts) "\n\n"))
     (format "YOUR ITEM: %s %s\n" (plist-get item :id) (plist-get item :title))
     (format "Branch %s, in %s\n" (plist-get item :git-branch) (plist-get item :worktree))
     (if (string-empty-p (plist-get item :scope)) ""
       (format "Scope (what you own): %s\n" (plist-get item :scope)))
     "\nTask:\n" (plist-get item :task) "\n"
     (if (string-empty-p (plist-get item :accept)) ""
       (concat "\nAcceptance criteria:\n" (plist-get item :accept) "\n"))
     (cond ((string-empty-p (plist-get item :test)) "")
           (xide-mission-run-tests (format "\nTests: `%s`\n" (plist-get item :test)))
           (t (format "\nTests (the user runs them, not you): `%s`\n" (plist-get item :test))))
     "\nRules:\n"
     (if xide-mission-run-tests "" (concat "- " xide-mission--no-tests "\n"))
     "- Change only what your item needs, within your scope.  Others change the rest at the same time.\n"
     "- Do not commit, merge or switch branches: XIDE commits your work when its checks pass.\n"
     "- If the item cannot be done as planned (a contract is wrong, something it needs is missing), \
stop and end your reply with one line: BLOCKED: <why>\n"
     (if xide-mission-run-tests
         "Otherwise end with VERDICT: PASS once the acceptance criteria are met and the tests pass.\n"
       "Otherwise end with VERDICT: PASS once the acceptance criteria are met.\n"))))

(defun xide-mission--start-item (planner item taken)
  "Create ITEM's worktree and worker, and send it its task.
TAKEN are the branches that are there already."
  (let* ((top (xide-mission--top planner))
         (ig (xide-mission--integrate planner t))
         (branch (let* ((b (format "xide/%s/%s" (xide-mission--get planner :name) (plist-get item :branch)))
                        (n 1) (x b))
                   ;; an item built again after a new plan gets a fresh branch
                   (while (member x taken) (setq x (format "%s-%d" b (cl-incf n))))
                   x))
         ;; after its dependencies, an item starts from what has been merged
         (from (xide--branch-ref (if (plist-get item :deps) (car ig) (xide-mission--get planner :base))))
         (wt (xide--worktree-make top (xide--new-worktree-dir top branch) branch from))
         (root (xide--home-in wt (xide-agent-home planner)))
         (me (xide-subagent-model planner 'worker (plist-get item :tier)))
         (item (plist-put (plist-put (copy-sequence item) :worktree wt) :git-branch branch))
         (worker (xide-agent-create
                  :name (format "%s/%s" (xide-agent-name planner) (plist-get item :branch))
                  :provider (xide-agent-provider planner) :model (car me) :effort (cdr me)
                  :mode xide-mission-worker-mode
                  :root root :home (xide-agent-home planner) :worktree wt
                  :project (xide-agent-project planner) :branch branch
                  :parent (xide-agent-id planner) :role 'worker)))
    (xide-mission--set-item planner (plist-get item :id) :state 'running :agent (xide-agent-id worker)
                            :worktree wt :git-branch branch :note nil)
    (xide-agent-send worker (xide-mission--worker-prompt planner item))
    worker))

(defun xide-mission--blocked-reason (agent)
  "The BLOCKED: reason in AGENT's last report, or nil."
  (let ((r (xide-agent-last-report agent)))
    (when (string-match "^[ *_]*BLOCKED:[ *_]*\\(.*\\)$" r)
      (let ((why (string-trim (match-string 1 r))))
        (if (string-empty-p why) "no reason given" why)))))

;;;; Merging

(defun xide-mission--conflicts (dir)
  "Files in DIR with conflicts that are not resolved yet."
  ;; (git diff would look at every file)
  (xide-mission--unmerged (xide--git dir "ls-files" "--unmerged")))

(defun xide-mission--unmerged (out)
  "The files that git ls-files --unmerged, which said OUT, tells of."
  (delete-dups (delq nil (mapcar (lambda (l) (when (string-match "\\`[0-7]+ [0-9a-f]+ [1-3]\t" l)
                                               (substring l (match-end 0))))
                                 (split-string (or out "") "\n" t)))))

(defun xide-mission--staged (said re)
  "The files in SAID, what git diff --raw says, of which the line there matches RE.
RE is for what comes before the name."
  (delq nil (mapcar (lambda (l) (when (string-match (concat "\\`:" re "[^\t]*\t\\(.+\\)") l) (match-string 1 l))) (split-string said "\n" t))))

(defun xide-mission--inner (dir said)
  "A folder in DIR of which a commit would have a link, and none of its files.
It is a git repository of its own, and no submodule.  Git SAID what is
staged, as git diff --raw does; nil when there is none."
  (when-let* ((links (xide-mission--staged said "[0-7]+ 160000 ")))
    (car (seq-difference links (mapcar (lambda (l) (replace-regexp-in-string "\\`[^ ]+ " "" l))
                                       (xide--git-lines dir "config" "--file" ".gitmodules" "--get-regexp"
                                                        "^submodule\\..*\\.path$"))))))

(defun xide-mission--commit (dir message &optional later)
  "Commit everything in DIR with MESSAGE.  Return nil, or the error.
What was staged there before is that again after an error.
With LATER, a function, git does it in the background, and LATER is
called with that: a large repository, or a hook of yours that checks
each commit, takes it seconds."
  (let* (result was
         (done (or later (lambda (err) (setq result err))))
         (git (lambda (then &rest args)
                (if later (apply #'xide-mission--git-then then dir args)
                  (funcall then (apply #'xide-mission--git dir args)))))
         (fail (lambda (why)
                 (if (not was) (funcall done why)
                   (funcall git (lambda (_) (funcall done why)) "read-tree" "-m" was))))
         (commit (lambda ()
                   (funcall git (lambda (r) (if (eql 0 (car r)) (funcall done nil) (funcall fail (cdr r))))
                            "commit" "-q" "-m" message)))
         (look (lambda (r)
                 (let ((inner (and (eql 1 (car r)) (xide-mission--inner dir (cdr r))))
                       (ours (and (eql 1 (car r)) (seq-filter (lambda (f) (string-match-p xide--emacs-files f))
                                                              (xide-mission--staged (cdr r) "0+ ")))))
                   (cond ((eql 0 (car r)) (funcall done nil)) ; nothing to commit
                         (inner (funcall fail (format "%s is a git repository of its own, and git would take none of its \
files: delete %s/.git, or have git ignore it" inner inner)))
                         ;; of a file that you edit there: that it is you, say
                         (ours (let ((more (length> (split-string (cdr r) "\n" t) (length ours))))
                                 (apply git (lambda (_) (if more (funcall commit) (funcall done nil)))
                                        "--literal-pathspecs" "rm" "-q" "--cached" "--" ours)))
                         (t (funcall commit)))))))
    (funcall
     git
     (lambda (r)
       (if-let* ((files (xide-mission--unmerged (cdr r))))
           ;; adding them would commit the marks in them, too
           (funcall done (format "unresolved conflicts in %s" (string-join files ", ")))
         (funcall git (lambda (r)
                        (when (and (eql 0 (car r)) (string-match-p "\\`[0-9a-f]\\{40,\\}\\'" (cdr r))) (setq was (cdr r)))
                        (funcall git (lambda (r)
                                       (if (not (eql 0 (car r))) (funcall fail (cdr r))
                                         (funcall git look "diff" "--cached" "--raw" "--no-renames" "--exit-code")))
                                 "add" "-A"))
                  "write-tree")))
     "ls-files" "--unmerged")
    result))

(defun xide-mission--end-merge (dir)
  "End a merge under way in DIR: commit it if it is resolved, else abort it."
  (when (xide-git--merging-p dir)
    (unless (and (not (xide-mission--conflicts dir))
                 (eql 0 (car (xide-mission--git dir "commit" "-q" "--no-edit"))))
      (xide-mission--git dir "merge" "--abort"))))

(defun xide-mission--in-p (dir commit &optional into)
  "Non-nil when COMMIT is part of INTO (default: what is checked out in DIR)."
  (eql 0 (car (xide-mission--git dir "merge-base" "--is-ancestor" commit (or into "HEAD")))))

;; What goes into a branch of yours (a mission, or an agent's work that the
;; lead merges) is merged in git's object store.  Only the result comes into
;; the folder where that branch is checked out, as a fast-forward: a
;; conflict touches none of your files, what you have changed or staged
;; there stays, and for a branch that is checked out nowhere git need not
;; write thousands of files first.  Your hooks and settings go before that:
;; where one has a say in a merge, git merges in the folder.

(defconst xide-mission--merge-settings
  "^(commit\\.gpgsign|core\\.hookspath|merge\\.(ff|log|verifysignatures)|branch\\..*\\.mergeoptions|hook\\..*)$"
  "The settings of git that have a say in a merge.")

(defun xide-mission--merge-rules (top dir &optional said)
  "What you have set for merges in DIR, a work tree of the repository TOP.
t for a setting that git merge has to see to, `hooks' when hooks of
yours look at each merge commit; else the options that git commit-tree
needs, if any.  SAID is what git config --get-regexp says there of
`xide-mission--merge-settings', if it is known."
  (let* ((set (mapcar (lambda (l) (string-match "\\`\\([^ ]+\\) ?\\(.*\\)" l) (cons (match-string 1 l) (match-string 2 l)))
                      (split-string (or said (xide--git top "config" "--get-regexp" xide-mission--merge-settings) "") "\n" t)))
         ;; (the last one counts)
         (hooks (cdr (assoc "core.hookspath" (reverse set)))) (sign (assoc "commit.gpgsign" (reverse set)))
         ;; (that of husky, .husky/_, has a stub for every hook: yours are next to it)
         (hooks (if hooks (expand-file-name (replace-regexp-in-string "/_/?\\'" "" hooks) dir)
                  (expand-file-name "hooks" (nth 2 (xide--in-git top))))))
    (cond ((seq-find (lambda (s) (string-match-p "\\`\\(?:merge\\|branch\\)\\." (car s))) set) t)
          ((or (seq-find (lambda (s) (string-prefix-p "hook." (car s))) set)
               (seq-find (lambda (hook) (file-exists-p (expand-file-name hook hooks)))
                         '("pre-merge-commit" "prepare-commit-msg" "commit-msg")))
           'hooks)
          ((and sign (member (downcase (cdr sign)) '("" "true" "yes" "on" "1"))) '("-S")))))

(defun xide-mission--merge-tree (dir base commit)
  "Merging COMMIT into BASE, done in git's object store only: (CONFLICTS . TREE).
CONFLICTS is nil, the files that would conflict, or `unknown' when git
cannot tell (merge-tree --write-tree needs git 2.38, and TREE is nil then);
TREE is what git merge would write in DIR, with the marks of conflicts."
  (let* ((r (xide-mission--git dir "merge-tree" "--write-tree" "--name-only" "--no-messages" base commit))
         (lines (split-string (cdr r) "\n" t)))
    (pcase (car r)
      (0 (cons nil (car lines)))
      (1 (cons (or (delete-dups (cdr lines)) 'unknown) (car lines)))
      (_ (cons 'unknown nil)))))

(defun xide-mission--unsaved (dir)
  "The lines of git status for what is not committed in DIR, new files apart."
  (xide--git-lines dir "status" "--porcelain" "--untracked-files=no"))

(defun xide-mission--merge-aside (dir old tip message rules)
  "The commit that a branch at the commit OLD is to go to when TIP is merged.
That is TIP itself when it has all of OLD, else a new one with MESSAGE,
which is on no branch yet; when there are conflicts, a list of the files
instead.  nil: git has to merge in a work tree, as RULES, those of DIR,
say so (see `xide-mission--merge-rules'), or as it is older than 2.38."
  (cond ((eq rules t) nil)
        ((xide-mission--in-p dir old tip) tip)
        (t (pcase (xide-mission--merge-tree dir old tip)
             (`(,(and (pred consp) files) . ,_) files)
             ((guard (eq rules 'hooks)) nil)
             (`(nil . ,tree) (apply #'xide--git dir "commit-tree" tree "-p" old "-p" tip "-m" message rules))))))

;; Git puts a branch's file in the place of one of yours that it ignores,
;; without a word.  (Where yours is just not in git, it stops.)  So XIDE
;; looks first.  Git can be told to stop there, too, but only in a
;; fast-forward (--no-overwrite-ignore).

(defun xide-mission--adds (dir commit)
  "What asks git in DIR for the files that are new in COMMIT: (DIR . ARGS)."
  (list dir "diff" "--name-only" "-z" "--no-renames" "--ignore-submodules" "--diff-filter=A" (concat "HEAD..." commit)))

(defun xide-mission--in-the-way (dir commit &optional said)
  "Why COMMIT is not to be merged in DIR, or nil: a file of yours is in the way.
Git ignores that file, and COMMIT has another of its name.  SAID is what
git says to `xide-mission--adds', if it is known."
  (let ((top (file-name-as-directory dir)) (folders (make-hash-table :test #'equal)) (there nil))
    (dolist (name (xide--nul-parts (or said (apply #'xide--git (xide-mission--adds dir commit)) "")))
      ;; what is there of its name, from the left: folders, or something else
      (let ((parts (split-string name "/")) (at ""))
        (while parts
          (setq at (concat at (pop parts)))
          (let ((type (or (gethash at folders)
                          (let ((attrs (file-attributes (concat top at))))
                            (cond ((null attrs) 'none) ((not (eq t (file-attribute-type attrs))) 'file)
                                  (t (puthash at 'folder folders)))))))
            (cond ((eq type 'none) (setq parts nil))
                  ((or (eq type 'file) (null parts)) (push at there) (setq parts nil))
                  (t (setq at (concat at "/"))))))))
    (when-let* ((ignored (seq-some (lambda (names)
                                     (car (xide--nul-parts (or (apply #'xide--git dir "--literal-pathspecs" "ls-files" "-z" "-o" "-i"
                                                                      "--exclude-standard" "--" names)
                                                               ""))))
                                   (seq-partition (nreverse there) 200))))
      (format "your %s in %s, which git ignores, would be overwritten: move it away first" ignored (abbreviate-file-name dir)))))

(defun xide-mission--move-branch (top branch commit)
  "Move BRANCH of the repository TOP, which is checked out nowhere, to COMMIT.
Return nil, or why git does not: you are rebasing it, say."
  (let ((r (xide-mission--git top "branch" "-f" "--no-track" branch commit)))
    (unless (eql 0 (car r)) (format "git branch failed (%s)" (cdr r)))))

(defun xide-mission--merge-then (then dir commit &rest options)
  "Have git merge COMMIT in DIR, with OPTIONS, in the background.
THEN is called as by `xide-mission--git-then', and with the time from
which on git may have written something there.  When Emacs exits
meanwhile, see `xide-mission--cut-short'."
  (let* ((start (xide-mission--merge-start))
         (p (apply #'xide-mission--git-then (lambda (r) (funcall then r start))
                   dir "merge" (append options (list commit)))))
    (when p (process-put p 'xide-merge (cons commit start)))))

(defun xide-mission--merge-start ()
  "The time from which on the files that git writes now are dated.
Some file systems count in steps of two seconds."
  (time-subtract nil 2))

(defun xide-mission--merge-why (dir commit start said &optional cut)
  "Why git, which SAID so, did not merge COMMIT in DIR, in words.
What it has left there since START goes: see `xide-mission--unmerge',
also for CUT.  A merge of your own that is under way there stays."
  (let* ((now (xide--git dir "rev-parse" "-q" "--verify" "MERGE_HEAD"))
         (own (and now (equal now (xide--git dir "rev-parse" "-q" "--verify" (concat commit "^{commit}")))))
         (files (and own (xide-mission--conflicts dir))))
    (cond (files (xide-mission--git dir "merge" "--abort"))
          ((or own (not now))
           (xide-mission--unmerge dir commit start (if own 'made (and cut 'cut)))
           (when own (xide-mission--git dir "merge" "--quit"))))
    (if files (xide-mission--conflict-text files) (format "git merge failed (%s)" said))))

(defun xide-mission--conflict-text (files)
  "What is said of a merge that conflicts in FILES."
  (concat "conflict in " (string-join files ", ")))

(defun xide-mission--unmerge (dir commit start state)
  "Take back what git has written in DIR since START to merge COMMIT.
It was not merged: a hook refused it, say.  Only its files go back, and
only those that are as git wrote them: what you have changed or staged
meanwhile stays, where git merge --abort would take it along.  STATE:
`made' when git had written all, `cut' when it was ended on the way (a
file may be there in part), nil when it gave up by itself."
  (let* ((path (lambda (file) (expand-file-name file dir)))
         ;; lists (CHANGE FILE), CHANGE a line as from git diff --raw
         (ask (lambda (command &rest args)
                (seq-partition (xide--nul-parts (or (apply #'xide--git dir command "--raw" "-z" "--no-renames" "--no-abbrev" args) ""))
                               2)))
         (staged (funcall ask "diff-index" "--cached" "HEAD"))
         (tree (cdr (xide-mission--merge-tree dir "HEAD" commit)))
         ;; (git before 2.38 only says what COMMIT has changed)
         (files (if tree (funcall ask "diff-tree" "-r" "HEAD" tree) (funcall ask "diff" (concat "HEAD..." commit))))
         ;; staged like that, git had written it: a hook was at it
         (state (if (seq-some (lambda (f) (member f staged)) files) 'made state))
         (names (make-hash-table :test #'equal))
         ;; lists (FILE NEW BACK): whether HEAD lacks it, and whether it goes back
         (rows (progn
                 (dolist (f files) (puthash (cadr f) t names))
                 (mapcar
                  (pcase-lambda (`(,change ,file))
                    (pcase-let ((`(,before ,_ ,_ ,blob) (split-string change " ")) (at (file-attributes (funcall path file))))
                      (list file (equal before ":000000")
                            (cond ((null at) 'gone)
                                  ((or (eq t (file-attribute-type at)) (time-less-p (file-attribute-modification-time at) start))
                                   nil)
                                  ((eq state 'cut) 'written)
                                  (t blob)))))
                  (if (or tree (not (eq state 'made))) files
                    (seq-filter (lambda (f) (gethash (cadr f) names)) staged)))))
         (some (lambda (which) (seq-partition (seq-filter which rows) 200)))
         (each (lambda (new all &rest args)
                 (dolist (rs (funcall some (lambda (r) (and (eq (nth 1 r) new) (or all (nth 2 r))))))
                   (apply #'xide-mission--git dir "--literal-pathspecs" (append args (list "--") (mapcar #'car rs)))))))
    ;; is the text still the one that git wrote?
    (dolist (rs (funcall some (lambda (r) (stringp (nth 2 r)))))
      (let ((ids (apply #'xide--git-lines dir "hash-object" "--" (mapcar #'car rs))))
        (dolist (r rs) (setf (nth 2 r) (and (equal (pop ids) (nth 2 r)) 'written)))))
    ;; (else it refused before it wrote anything)
    (when (or state (seq-find (lambda (r) (eq (nth 2 r) 'written)) rows))
      (funcall each t (eq state 'made) "rm" "-q" "-f" "--cached" "--ignore-unmatch")
      (pcase-dolist (`(,file ,new ,back) rows)
        (when (and new back)
          (delete-file (funcall path file))
          ;; and the folders that were made for it
          (while (and (setq file (file-name-directory (directory-file-name file)))
                      (ignore-errors (delete-directory (funcall path file)) t)))))
      (funcall each nil (eq state 'made) "restore" "--staged")
      (funcall each nil nil "restore"))))

(defun xide-mission--cut-short ()
  "Emacs exits: a merge that git has not done by now is ended and taken back."
  (pcase-dolist (`(,dir . ,p) xide-mission--jobs)
    (pcase-let ((`(,commit . ,start) (and p (process-get p 'xide-merge))) (live (and p (process-live-p p))))
      (when commit
        (when live
          ;; a hook of yours takes long: end both, and git takes away its locks
          (ignore-errors (signal-process (- (process-id p)) 'SIGTERM))
          (dotimes (_ 20) (when (process-live-p p) (accept-process-output p 0.05 nil 1))))
        (unless (and (not (process-live-p p)) (eql 0 (process-exit-status p)))
          (xide-mission--merge-why dir commit start "" live))))))

(defun xide-mission--work (item)
  "The commit with all of ITEM's work, or nil when there is no such commit.
Its worker is told to stay on its branch, but may have left it."
  (let* ((wt (plist-get item :worktree)) (name (plist-get item :git-branch))
         (branch (unless (equal (xide-git--branch wt) name) ; the rule
                   (xide--git wt "rev-parse" "-q" "--verify" (concat "refs/heads/" name)))))
    (cond ((or (null branch) (xide-mission--in-p wt branch)) (xide--git wt "rev-parse" "HEAD"))
          ((xide-mission--in-p wt "HEAD" branch) branch))))

(defvar xide-mission--merges (make-hash-table :test #'eq :weakness 'key)
  "Planner -> t while git commits and merges an item of its mission.")

(defun xide-mission--merge-item (planner item)
  "Commit ITEM's work and merge it into the integration branch.
Git does so in the background; the mission goes on when it is done."
  (let* ((wt (plist-get item :worktree))
         (committed (lambda (err)
                      (xide--aside (lambda () (unless err (xide-mission--work item)))
                                   (lambda (tip failed)
                                     (xide-mission--merge-step
                                      planner item #'xide-mission--committed
                                      (or err (and failed (error-message-string failed))) tip))))))
    (puthash planner t xide-mission--merges)
    (if (not (file-directory-p wt)) (funcall committed "its worktree is gone")
      (xide-mission--commit wt (format "%s: %s" (xide-mission--get planner :name) (plist-get item :title))
                            committed))))

(defun xide-mission--merge-step (planner item step &rest args)
  "Git did its part of merging ITEM: call STEP with PLANNER, ITEM and ARGS.
It returns non-nil when git has more to do; else the mission goes on."
  ;; the mission may be deleted by now, or its project closed
  (unless (and (memq planner xide--agents) (not (eq (xide-mission--get planner :status) 'cancelled))
               (condition-case err (apply step planner item args)
                 (error (xide-mission--fail planner (plist-get item :id) (error-message-string err) 'merge)
                        nil)))
    (remhash planner xide-mission--merges)
    (xide-mission--advance-soon planner)))

(defun xide-mission--committed (planner item err tip)
  "Merge ITEM's work, the commit TIP, unless to commit it failed with ERR."
  (let ((id (plist-get item :id)) (branch (plist-get item :git-branch)))
    (cond
     (err (xide-mission--fail planner id (concat "commit failed: " err)) nil)
     ((null tip)
      (xide-mission--fail planner id (format "its worktree is not on branch %s, which has other commits" branch))
      nil)
     (t
      (let ((dir (cdr (xide-mission--integrate planner))))
        ;; left by a merge agent that is gone: one merge at a time
        (xide-mission--end-merge dir)
        (xide-mission--merge-then
         (lambda (r start)
           ;; whatever it says of itself
           (xide--aside (lambda () (if (eql 0 (car r)) (xide-mission--in-p dir tip) (xide-mission--conflicts dir)))
                        (lambda (how _err)
                          (xide-mission--merge-step planner item #'xide-mission--merge-over tip r how start))))
         dir tip "--no-ff" "--no-edit" "-m" (format "Merge %s: %s" branch (plist-get item :title)))
        t)))))

(defun xide-mission--merge-over (planner item tip r how start)
  "Git merged TIP, ITEM's work, with result R (EXIT-CODE . OUTPUT).
HOW: whether TIP is in there now, or the files in conflict when git failed.
START is as in `xide-mission--merge-then'."
  (let ((id (plist-get item :id)) (dir (cdr (xide-mission--integrate planner)))
        (files (unless (eql 0 (car r)) how)))
    (cond
     ((and (eql 0 (car r)) how)
      (xide-mission--merged planner item))
     ((and files (equal (xide-git--merging-p dir) tip))
      (xide-mission--set-item planner id :state 'merging :tip tip)
      (xide-mission--start-merger planner item files))
     (t
      (xide-mission--merge-why dir tip start "")
      (xide-mission--end-merge dir)
      (xide-mission--fail planner id (concat "merge failed: " (if (equal (cdr r) "") "git was ended" (cdr r))) 'merge)))
    nil))

(defun xide-mission--merged (planner item)
  "ITEM of PLANNER's mission is in the integration branch."
  (xide-mission--put planner :merged-into nil)
  (xide-mission--set-item planner (plist-get item :id) :state 'merged :note nil)
  (xide-agent--emit planner 'info (format "Mission: merged %s %s" (plist-get item :id) (plist-get item :title))))

(defun xide-mission--start-merger (planner item files)
  "Start a merge agent for ITEM's conflicts, in FILES of the integration worktree."
  (let* ((ig (xide-mission--integrate planner))
         (me (xide-subagent-model planner 'merge))
         (agent (xide-agent-create
                 :name (xide-subagent--name planner 'merge)
                 :provider (xide-agent-provider planner) :model (car me) :effort (cdr me)
                 :mode 'auto :root (xide--home-in (cdr ig) (xide-agent-home planner))
                 :home (xide-agent-home planner)
                 :project (xide-agent-project planner) :branch (car ig)
                 :parent (xide-agent-id planner) :role 'merge)))
    (xide-mission--put planner :merger (xide-agent-id agent))
    (xide-agent-send
     agent
     (concat
      (format "You resolve a merge conflict of the XIDE mission \"%s\" in %s, on branch %s.\n"
              (xide-mission--get planner :name) (cdr ig) (car ig))
      (format "Branch %s (item %s: %s) is being merged and conflicts in:\n%s\n\n"
              (plist-get item :git-branch) (plist-get item :id) (plist-get item :title)
              (mapconcat (lambda (f) (concat "- " f)) files "\n"))
      "Mission goal:\n" (xide-mission--get planner :goal) "\n\n"
      (if (string-empty-p (or (xide-mission--get planner :contracts) "")) ""
        (concat "Contracts:\n" (xide-mission--get planner :contracts) "\n\n"))
      "Keep the intent of both sides.  Resolve every conflict, "
      (if xide-mission-run-tests "run the tests if the project has them, "
        (concat "check the result by reading it (" xide-mission--no-tests "), "))
      "then `git add` the files and `git commit --no-edit` to finish the merge.  Do not touch other branches.\n"
      "End with VERDICT: PASS when the merge is committed, VERDICT: FAIL if it cannot be resolved.\n"))
    agent))

(defun xide-mission--merger-ended (planner item agent)
  "The merge agent AGENT (nil: it is gone) of ITEM is done: is ITEM merged?
Whatever it says, or did instead: git tells."
  (let ((dir (cdr (xide-mission--integrate planner))))
    (xide-mission--put planner :merger nil)
    (xide-mission--end-merge dir)
    (if (xide-mission--in-p dir (or (plist-get item :tip) (plist-get item :git-branch)))
        (xide-mission--merged planner item)
      (xide-mission--fail planner (plist-get item :id)
                          (if agent (format "%s could not resolve the merge" (xide-agent-name agent))
                            "the merge agent is gone")
                          'merge))))

;;;; Verifying

(defun xide-mission--start-verifier (planner)
  "Start the verify agent on the merged result."
  (let* ((ig (xide-mission--integrate planner))
         (base (xide-mission--get planner :base))
         (stat (or (xide--git (cdr ig) "diff" "--stat" (concat (xide--branch-ref base) "...HEAD")) ""))
         (me (xide-subagent-model planner 'verify))
         (agent (xide-agent-create
                 :name (xide-subagent--name planner 'verify)
                 :provider (xide-agent-provider planner) :model (car me) :effort (cdr me)
                 :mode 'edit :root (xide--home-in (cdr ig) (xide-agent-home planner))
                 :home (xide-agent-home planner)
                 :project (xide-agent-project planner) :branch (car ig)
                 :parent (xide-agent-id planner) :role 'verify)))
    (xide-mission--put planner :status 'verifying :verifier (xide-agent-id agent))
    (xide-agent-send
     agent
     (concat
      (format "You verify the XIDE mission \"%s\": its items were built in parallel and merged into branch %s, \
in %s.  Check the merged result against the plan.  Do not modify any file.\n\n"
              (xide-mission--get planner :name) (car ig) (cdr ig))
      "Mission goal:\n" (xide-mission--get planner :goal) "\n\n"
      (if (string-empty-p (or (xide-mission--get planner :contracts) "")) ""
        (concat "Contracts:\n" (xide-mission--get planner :contracts) "\n\n"))
      "Items:\n"
      (mapconcat
       (lambda (it)
         (let ((w (xide-agent-by-id (plist-get it :agent))))
           (concat (format "## %s %s\n" (plist-get it :id) (plist-get it :title))
                   (if (string-empty-p (plist-get it :accept)) ""
                     (concat "Acceptance criteria:\n" (plist-get it :accept) "\n"))
                   (if (or (string-empty-p (plist-get it :test)) (not xide-mission-run-tests)) ""
                     (format "Tests: `%s`\n" (plist-get it :test)))
                   (if w (concat "Worker's report:\n"
                                 (xide-truncate (xide-agent-last-report w) xide-mission-report-limit) "\n")
                     ""))))
       (xide-mission--get planner :items) "\n")
      (format "\nChanges against %s (git diff --stat):\n%s\n\n" base stat)
      (if xide-mission-run-tests
          "Check every acceptance criterion by reading the code and running the tests.  "
        (concat "Check every acceptance criterion by reading the code.  " xide-mission--no-tests "  "))
      "Also look for what \
the separate branches may have broken together: mismatched interfaces, duplicated work, missing wiring.  \
List each criterion as met or not met, then the problems you found with file:line.\n"
      "End with VERDICT: PASS when every criterion is met and nothing is broken, VERDICT: FAIL otherwise.\n"))
    agent))

;;;; The engine

(defun xide-mission--busy-p (agent)
  (and agent (memq (xide-agent-status agent) '(working waiting))))

(defun xide-mission--ready-p (planner item)
  "Non-nil when every dependency of ITEM is merged."
  (seq-every-p (lambda (d) (eq (plist-get (xide-mission--item planner d) :state) 'merged))
               (plist-get item :deps)))

(defun xide-mission-advance (planner)
  "Move PLANNER's mission on as far as it can go now."
  (when (and (memq planner xide--agents) (xide-mission planner))
    (pcase (xide-mission--get planner :status)
      ;; in review its planner may have changed the plan, as you told it to
      ((or 'planning 'review) (xide-mission--advance-planning planner))
      ;; you answered the planner that gave no plan, or the verify agent
      ('failed
       (cond ((xide-mission--get planner :asked)
              (when (xide-mission--busy-p planner)
                (xide-mission--put planner :status 'planning :asked nil :note nil)))
             ((xide-mission--busy-p (xide-agent-by-id (xide-mission--get planner :verifier)))
              (xide-mission--put planner :status 'verifying :note nil))))
      ('building (xide-mission--advance-building planner))
      ('verifying
       (let ((v (xide-agent-by-id (xide-mission--get planner :verifier))))
         (cond ((null v) (xide-mission--put planner :status 'failed :note "the verify agent is gone"))
               ((xide-mission--busy-p v))
               ((not (eq (xide-agent-status v) 'done)))
               ((eq (xide-agent-verdict v) 'pass)
                (xide-mission--put planner :status 'done :note "verified")
                (xide-mission--notify planner (format "verified - branch %s is ready to merge"
                                                      (car (xide-mission--get planner :integrate)))))
               (t (xide-mission--put planner :status 'failed :note "verify found problems")
                  (xide-mission--notify planner "verify found problems - read its report"))))))))

(defun xide-mission--advance-planning (planner)
  "Take the plan in PLANNER's reply, if it is a new one."
  (let ((said (length (xide-agent-messages planner))))
    (when (and (eq (xide-agent-status planner) 'done)
               (not (eql said (xide-mission--get planner :plan-at))))
      (let ((plan (condition-case err (xide-mission-parse-plan (xide-agent-last-report planner))
                    (error (cons 'error (error-message-string err))))))
        (cond
         ((and plan (not (eq (car plan) 'error)))
          (xide-mission-apply-plan planner "" (car plan) (cdr plan))
          (xide-mission--put planner :status 'review :asked nil :plan-at said)
          (xide-mission--notify planner (format "plan ready (%s) - review it (D on its card)"
                                                (xide-count (length (cdr plan)) "item"))))
         ;; you only asked it something, or its new plan is no good: the plan stays
         ((eq (xide-mission--get planner :status) 'review)
          (xide-mission--put planner :plan-at said)
          (when plan (xide-mission--notify planner (format "its new plan is not valid: %s" (cdr plan)))))
         ((not (xide-mission--get planner :asked))
          (xide-mission--put planner :asked t)
          (xide-mission--ask-plan planner (if plan (format "Your plan block is not valid: %s." (cdr plan))
                                            "Your reply has no plan block.")))
         (t (xide-mission--put planner :status 'failed :note "the planner gave no valid plan")
            (xide-mission--notify planner "the planner gave no valid plan")))))))

(defun xide-mission--ask-plan (planner why)
  "Ask PLANNER for its plan again, because of WHY."
  (xide-agent-send planner
                   (concat why "  Reply with the whole plan again, as JSON in a ```xide-plan fenced block, "
                           "in the form given at the start.")))

(defun xide-mission--advance-building (planner)
  (let ((changed t) (guard 0))
    ;; each pass may change states that let another move on
    (while (and changed (< (cl-incf guard) 50))
      (setq changed nil)
      (dolist (item (xide-mission--get planner :items))
        (let* ((id (plist-get item :id))
               (w (xide-agent-by-id (plist-get item :agent))))
          (pcase (plist-get item :state)
            ((and (or 'running 'checking 'blocked) (guard (null w)))
             (xide-mission--fail planner id "its worker is gone")
             (setq changed t))
            ('running
             (cond ((xide-mission--busy-p w))
                   ((memq (xide-agent-status w) '(error stopped))
                    (xide-mission--fail planner id (format "worker %s" (xide-agent-status w)))
                    (setq changed t))
                   ((xide-mission--blocked-reason w)
                    (xide-mission--set-item planner id :state 'blocked :note (xide-mission--blocked-reason w))
                    (xide-mission--notify planner (format "item %s is blocked: %s" id
                                                          (xide-mission--blocked-reason w)))
                    (setq changed t))
                   ((eq (xide-agent-status w) 'done)
                    (let ((stages (xide-mission--checks (plist-get item :tier) w)))
                      (if (not stages)
                          (xide-mission--set-item planner id :state 'passed)
                        (xide-mission--set-item planner id :state 'checking)
                        (xide-pipeline-start w stages)))
                    (setq changed t))))
            ((or 'blocked 'failed)
             ;; you answered its worker: the item is under way again, or
             ;; its answer is here already
             (when (or (xide-mission--busy-p w)
                       (and (eq (plist-get item :state) 'blocked)
                            (eq (xide-agent-status w) 'done) (not (xide-mission--blocked-reason w))))
               (xide-mission--set-item planner id :state 'running :note nil)
               (setq changed t)))
            ('checking
             (pcase (plist-get (xide-agent-pipeline w) :status)
               ('done (xide-mission--set-item planner id :state 'passed) (setq changed t))
               ((or 'failed 'cancelled)
                (xide-mission--fail planner id (or (plist-get (xide-agent-pipeline w) :note) "checks failed"))
                (setq changed t))))
            ('merging
             (let ((m (xide-agent-by-id (xide-mission--get planner :merger))))
               (unless (xide-mission--busy-p m)
                 (xide-mission--merger-ended planner item m)
                 (setq changed t))))))))
    ;; one merge at a time, in plan order
    (unless (or (gethash planner xide-mission--merges)
                (seq-find (lambda (it) (eq (plist-get it :state) 'merging)) (xide-mission--get planner :items)))
      (when-let* ((it (seq-find (lambda (it) (eq (plist-get it :state) 'passed))
                                (xide-mission--get planner :items))))
        (xide-mission--merge-item planner it)))
    ;; start what is ready, up to the limit
    (let (taken)
      (dolist (it (xide-mission--get planner :items))
        (when (and (eq (plist-get it :state) 'pending)
                   (< (seq-count (lambda (x) (memq (plist-get x :state) '(running checking)))
                                 (xide-mission--get planner :items))
                      xide-mission-parallel)
                   (xide-mission--ready-p planner it))
          (condition-case err
              ;; (git is asked once for all that start)
              (let ((branches (or taken (xide-mission--branches (xide-mission--top planner)))))
                (setq taken (cons (xide-agent-branch (xide-mission--start-item planner it branches)) branches)))
            (error (setq taken nil)
                   (xide-mission--fail planner (plist-get it :id) (error-message-string err)))))))
    ;; everything merged: verify
    (when (and (eq (xide-mission--get planner :status) 'building) (xide-mission--all-merged-p planner))
      (xide-mission--start-verifier planner))))

(defvar xide-mission--pending nil "Planners to advance once the current event is handled.")

(defun xide-mission--advance-soon (planner)
  "Move PLANNER's mission on once the current event is handled."
  (unless xide-mission--pending (run-at-time 0 nil #'xide-mission--advance-pending))
  (push planner xide-mission--pending))

(defun xide-mission--advance-pending ()
  (let ((ps (delete-dups xide-mission--pending)))
    (setq xide-mission--pending nil)
    (dolist (p ps)
      (condition-case err (xide-mission-advance p)
        (error (message "XIDE mission %s: %s" (xide-agent-name p) (error-message-string err)))))))

(defun xide-mission--on-event (agent event &rest _)
  "Advance the mission AGENT works for after a status or pipeline EVENT.
Also when AGENT is deleted."
  (when (memq event '(status pipeline destroyed))
    (let ((p (or (xide-mission-planner-of agent)
                 ;; a check of a worker: its grandparent plans
                 (when-let* ((w (xide-agent-parent-agent agent)))
                   (and (eq (xide-agent-role w) 'worker) (xide-mission-planner-of w))))))
      (when (and p (memq (xide-mission--get p :status) '(planning review building verifying failed))
                 ;; the planner's own redraws are not news
                 (not (and (eq agent p) (eq event 'pipeline))))
        (xide-mission--advance-soon p)))))

(add-hook 'xide-agent-event-functions #'xide-mission--on-event)

;;;; Commands

(defun xide-mission--target ()
  "The mission's planner at point in the fleet, or of the focused agent."
  (or (seq-some (lambda (a) (and a (xide-mission-planner-of a)))
                (list (and (derived-mode-p 'xide-list-mode)
                           (fboundp 'xide-list--agent-at-point) (xide-list--agent-at-point))
                      (xide-active-agent)))
      (let ((ps (seq-filter #'xide-agent-mission xide--agents)))
        (if (cdr ps)
            (xide-read-choice "Mission" (mapcar (lambda (p) (list (xide-agent-name p) p)) ps))
          (car ps)))
      (user-error "No mission (C-c a M starts one)")))

(defun xide-mission-resume (planner)
  "Carry PLANNER's mission on: retry failed items, continue interrupted agents.
Those that wait for a usage limit see whether it is reset."
  (interactive (list (xide-mission--target)))
  (xide-agent-try-now planner)
  (pcase (xide-mission--get planner :status)
    ('planning (unless (xide-mission--busy-p planner)
                 (xide-agent-carry-on planner "Continue: finish the plan and end with the xide-plan block.")))
    ('review (xide-mission-review planner))
    ;; there is no plan
    ((and 'failed (guard (xide-mission--get planner :asked)))
     (xide-mission--put planner :status 'planning :asked nil :note nil)
     (xide-mission--ask-plan planner "Your last reply has no valid plan block."))
    ((or 'building 'failed)
     (when (eq (xide-mission--get planner :status) 'failed)
       (xide-mission--put planner :status 'building :note nil))
     (dolist (it (xide-mission--get planner :items))
       (let* ((w (xide-agent-by-id (plist-get it :agent))) (state (plist-get it :state)))
         (pcase (if (and (null w) (memq state '(running checking blocked))) 'failed state)
           ('failed
            (let ((wt (plist-get it :worktree)))
              (cond
               ((not (and wt (file-directory-p wt)))
                (xide-mission--set-item planner (plist-get it :id) :state 'pending :agent nil :note nil))
               ;; its work is done: merge it again
               ((eq (plist-get it :at) 'merge)
                (xide-mission--set-item planner (plist-get it :id) :state 'passed :note nil))
               ((null w) (xide-mission--start-over planner it))
               (t (xide-mission--set-item planner (plist-get it :id) :state 'running :note nil)
                  (xide-agent-carry-on w (format "The previous attempt stopped: %s.  Finish your item; end with VERDICT: PASS or BLOCKED: <why>."
                                                 (or (plist-get it :note) "it failed")))))))
           ('blocked
            (unless (xide-mission--busy-p w)
              (xide-mission--set-item planner (plist-get it :id) :state 'running :note nil)
              (xide-agent-carry-on w "Try your item again.  If you are still blocked, say what you need: \
BLOCKED: <what>.  Else finish it and end with VERDICT: PASS.")))
           ('running (when (eq (xide-agent-status w) 'stopped)
                       (xide-agent-carry-on w "Continue your item.")))
           ('checking (unless (xide-pipeline-running-p w)
                        (xide-mission--set-item planner (plist-get it :id) :state 'running)))
           ('merging (let ((m (xide-agent-by-id (xide-mission--get planner :merger))))
                       (cond ((null m) (xide-mission--set-item planner (plist-get it :id) :state 'passed))
                             ((memq (xide-agent-status m) '(stopped error))
                              (xide-agent-carry-on m "Continue: resolve the conflicts and commit the merge."))))))))
     (xide-mission-advance planner))
    ('verifying (let ((v (xide-agent-by-id (xide-mission--get planner :verifier))))
                  (cond ((null v) (xide-mission--start-verifier planner))
                        ((xide-mission--busy-p v)
                         (message "%s is still at work" (xide-agent-name v)))
                        ((eq (xide-agent-status v) 'done) (xide-mission-advance planner))
                        (t (xide-agent-carry-on v "Continue the verification.")))))
    (st (message "The mission is %s" st))))

(defun xide-mission--start-over (planner item)
  "Queue ITEM of PLANNER's mission to be built anew, on a branch of its own.
Its worktree is kept until the mission is deleted."
  (when-let* ((wt (plist-get item :worktree)))
    (xide-mission--put planner :stale (cons wt (xide-mission--get planner :stale))))
  (xide-mission--set-item planner (plist-get item :id) :state 'pending :agent nil :worktree nil :note nil))

(defun xide-mission--stuck-item (planner)
  "The blocked or failed item of PLANNER's mission you mean: the one whose
worker is at point or focused, the only one, or one you choose."
  (let* ((stuck (seq-filter (lambda (it) (memq (plist-get it :state) '(blocked failed)))
                            (xide-mission--get planner :items)))
         (here (seq-some (lambda (a) (and a (xide-mission-item-of a)))
                         (list (and (derived-mode-p 'xide-list-mode) (fboundp 'xide-list--agent-at-point)
                                    (xide-list--agent-at-point))
                               (xide-active-agent)))))
    (cond ((null stuck) (user-error "No item of mission %s is blocked or failed"
                                    (xide-mission--get planner :name)))
          ((and here (member (plist-get here :id) (mapcar (lambda (it) (plist-get it :id)) stuck)))
           (plist-get here :id))
          ((null (cdr stuck)) (plist-get (car stuck) :id))
          (t (xide-read-choice "Item" (mapcar (lambda (it)
                                                (list (format "%s %s" (plist-get it :id) (plist-get it :title))
                                                      (plist-get it :id) (symbol-name (plist-get it :state))))
                                              stuck))))))

(defun xide-mission--item-checks (item)
  "The check stages that ITEM can go through.
None without its worker: nobody would fix what they find."
  (when-let* ((worker (xide-agent-by-id (plist-get item :agent)))) (xide-mission--checks (plist-get item :tier) worker)))

(defun xide-mission--item-ok (planner id &optional skip-checks)
  "Let item ID of PLANNER's mission go on with its worker's work as it is.
Its checks run first, unless SKIP-CHECKS or it has none; then it is
merged like any other.  Returns `checking' or `passed'."
  (let* ((item (or (xide-mission--item planner id) (user-error "No item %s" id)))
         (w (xide-agent-by-id (plist-get item :agent))))
    (unless (memq (plist-get item :state) '(blocked failed))
      (user-error "Item %s is %s, not blocked or failed" id (plist-get item :state)))
    (unless (file-directory-p (or (plist-get item :worktree) ""))
      (user-error "Item %s has no work to keep: T starts it again" id))
    (when (xide-mission--busy-p w) (user-error "Its worker is still at work"))
    (unless (eq (xide-mission--get planner :status) 'building)
      (xide-mission--put planner :status 'building :note nil))
    (let ((stages (unless skip-checks (xide-mission--item-checks item))))
      (if (not stages)
          (xide-mission--set-item planner id :state 'passed :note nil)
        (xide-mission--set-item planner id :state 'checking :note nil)
        (xide-pipeline-start w stages))
      (xide-mission--notify planner (format "item %s marked OK%s" id
                                            (if stages ", checking it" "")))
      (xide-mission-advance planner)
      (if stages 'checking 'passed))))

(defun xide-mission-item-ok (planner id &optional skip-checks)
  "Mark item ID of PLANNER's mission OK: it goes on to be merged.
For a blocked item whose worker did all it could, or a failed one you
accept as it is.  You choose whether its checks run first."
  (interactive
   (let* ((p (xide-mission--target))
          (id (xide-mission--stuck-item p))
          (it (xide-mission--item p id))
          (checks (xide-mission--item-checks it))
          (q (format "Item %s (%s) %s: " id (plist-get it :title) (plist-get it :state))))
     (if (null checks)
         (if (y-or-n-p (concat q "merge it as it is? ")) (list p id t) (keyboard-quit))
       (pcase (car (read-multiple-choice
                    q '((?c "check, then merge" "run its checks first")
                        (?m "merge as it is" "skip the checks")
                        (?q "cancel"))))
         (?c (list p id nil))
         (?m (list p id t))
         (_ (keyboard-quit))))))
  (pcase (xide-mission--item-ok planner id skip-checks)
    ('checking (message "Item %s: checking, then merging" id))
    (_ (message "Item %s: merging" id))))

(defun xide-mission-replan (planner)
  "Ask PLANNER for a new plan, given the blocked and failed items."
  (interactive (list (xide-mission--target)))
  (let* ((stuck (seq-filter (lambda (it) (memq (plist-get it :state) '(blocked failed)))
                            (xide-mission--get planner :items)))
         (v (xide-agent-by-id (xide-mission--get planner :verifier)))
         (ig (xide-mission--get planner :integrate)))
    (unless (or stuck (and v (eq (xide-mission--get planner :status) 'failed) (xide-mission--all-merged-p planner)))
      (user-error "Nothing went wrong in mission %s (it is %s): tell its planner what to change instead"
                  (xide-mission--get planner :name) (xide-mission--get planner :status)))
    (xide-mission--put planner :status 'planning :asked nil :note nil)
    (xide-agent-send
     planner
     (concat (if stuck
                 (concat "Some items could not be built as planned:\n"
                         (mapconcat (lambda (it) (format "- %s %s: %s - %s" (plist-get it :id) (plist-get it :title)
                                                         (plist-get it :state) (or (plist-get it :note) "")))
                                    stuck "\n"))
               (concat "Every item is merged.  This is what the verify agent found:\n"
                       (xide-truncate (xide-agent-last-report v) xide-mission-report-limit)))
             "\n\nItems already merged (keep their ids; they stay as they are"
             (if ig (format "; their code is on branch %s: git show %s:FILE, or read it in %s"
                            (car ig) (car ig) (cdr ig))
               "")
             "):\n"
             (mapconcat (lambda (it) (format "- %s %s" (plist-get it :id) (plist-get it :title)))
                        (seq-filter (lambda (it) (eq (plist-get it :state) 'merged))
                                    (xide-mission--get planner :items))
                        "\n")
             "\n\nRevise the plan (new contracts or items as needed; give a changed item a new id"
             (if stuck "" ", and let an item that fixes merged work depend on the merged item")
             ") and end with the whole plan as a ```xide-plan block."))
    ;; the blocked ones start over under the new plan; their old worktrees
    ;; go at cleanup, their workers now
    (dolist (it stuck)
      (when-let* ((w (xide-agent-by-id (plist-get it :agent))))
        (mapc #'xide-agent-destroy (xide-agent-children w))
        (xide-agent-destroy w))
      (xide-mission--start-over planner it))))

(defun xide-mission-verify (planner)
  "Run the verify agent on PLANNER's merged result again."
  (interactive (list (xide-mission--target)))
  (let ((v (xide-agent-by-id (xide-mission--get planner :verifier))))
    (when (xide-mission--busy-p v) (user-error "%s is still at work" (xide-agent-name v)))
    (when (or (eq (xide-mission--get planner :status) 'planning) (not (xide-mission--all-merged-p planner)))
      (user-error "Mission %s is not all merged yet (it is %s)"
                  (xide-mission--get planner :name) (xide-mission--get planner :status)))
    (xide-mission--start-verifier planner)))

(defun xide-mission--checked-out (top branch &optional said)
  "Directory where BRANCH is checked out in the repository at TOP, or nil.
SAID is what git worktree list --porcelain says there, if it is known."
  (let ((all (xide--worktrees (or said (xide--git top "worktree" "list" "--porcelain")))))
    (when-let* ((dir (cdr (or (assoc branch all)
                              ;; it may only be another name of the one that is
                              (assoc (xide--git top "symbolic-ref" "-q" "--short" (concat "refs/heads/" branch)) all)))))
      (directory-file-name dir))))

(defun xide-mission--merge-in (dir commit &rest options)
  "Have git merge COMMIT in the checkout DIR, with OPTIONS.
Return nil, or why it did not."
  (let* ((start (xide-mission--merge-start))
         (r (apply #'xide-mission--git dir "merge" (append options (list commit)))))
    (unless (eql 0 (car r)) (xide-mission--merge-why dir commit start (cdr r)))))

(defun xide-mission--lead-merges (planner)
  "Refuse to merge PLANNER's mission while git merges for the project's lead."
  (when (and (fboundp 'xide-lead--merging-p) (xide-lead--merging-p (xide-agent-home planner)))
    (user-error "The lead is merging in this project: try again when it is done")))

(defun xide-mission-merge-preview (planner &optional into)
  "What merging PLANNER's integrate branch into INTO would do, as a plist.
:ig :into :ahead :ff :stat :dir :here :old :tip :rules.  Signals a user
error when it cannot be done: nothing merged, branch gone, nothing new,
or uncommitted changes in INTO's checkout."
  (xide-mission--lead-merges planner)
  (let* ((name (xide-mission--get planner :name))
         (ig (or (car (xide-mission--get planner :integrate))
                 (user-error "Mission %s has nothing merged yet" name)))
         (top (xide-mission--top planner))
         (into (or into (xide-mission--get planner :base)))
         (tip (lambda (b) (list top "rev-parse" "--verify" "--quiet" (concat "refs/heads/" b))))
         (between (concat (xide--branch-ref into) "..." (xide--branch-ref ig)))
         (git (xide--git-each (list (funcall tip ig) (funcall tip into)
                                    (list top "rev-list" "--left-right" "--count" between)
                                    (list top "diff" "--stat" between)
                                    (list top "worktree" "list" "--porcelain")
                                    (list top "config" "--get-regexp" xide-mission--merge-settings)))))
    (unless (nth 0 git) (user-error "Branch %s is gone (cleaned up?)" ig))
    (unless (nth 1 git) (user-error "No branch %s" into))
    (pcase-let ((`(,behind ,ahead) (mapcar #'string-to-number (split-string (or (nth 2 git) "0 0"))))
                (dir (xide-mission--checked-out top into (or (nth 4 git) ""))))
      (when (= ahead 0) (user-error "%s already has everything in %s" into ig))
      (when (and dir (xide-mission--unsaved dir))
        (user-error "%s has uncommitted changes in %s: commit or stash them first"
                    into (abbreviate-file-name dir)))
      (list :ig ig :into into :ahead ahead :ff (= behind 0) :stat (or (nth 3 git) "")
            :dir dir :here (and dir (xide-git--branch dir)) :old (nth 1 git) :tip (nth 0 git)
            :rules (xide-mission--merge-rules top (or dir top) (or (nth 5 git) ""))))))

(defun xide-mission--merge-text (pv)
  "One line telling what the merge preview PV does."
  (format "Merge %s into %s: %d commit%s, %s."
          (plist-get pv :ig) (plist-get pv :into) (plist-get pv :ahead)
          (if (= (plist-get pv :ahead) 1) "" "s")
          (if (plist-get pv :ff) "fast-forward" "a merge commit")))

(defun xide-mission--merge-do (planner pv)
  "Do the merge previewed as PV for PLANNER.  Return PV."
  (let* ((top (xide-mission--top planner))
         (ig (plist-get pv :ig)) (into (plist-get pv :into))
         (dir (plist-get pv :dir)) (old (plist-get pv :old)) (tip (plist-get pv :tip)) (rules (plist-get pv :rules))
         (message (format "Merge mission %s: %s" (xide-mission--get planner :name)
                          (car (split-string (or (xide-mission--get planner :goal) "") "\n"))))
         new why)
    (xide-mission--lead-merges planner)
    (let ((git (xide--git-each (cons (list top "rev-parse" (concat "refs/heads/" ig) (concat "refs/heads/" into))
                                     (and dir (list (xide-mission--adds dir tip)))))))
      ;; what was shown is what gets merged
      (unless (and (equal (car git) (concat tip "\n" old)) (equal (and dir (xide-git--branch dir)) (plist-get pv :here)))
        (user-error "%s or %s moved since you looked: look again" ig into))
      (when-let* ((dir) (why (xide-mission--in-the-way dir tip (cadr git))))
        (user-error "Nothing was merged: %s" why)))
    (setq new (if (and (plist-get pv :ff) (not (eq rules t))) tip
                (xide-mission--merge-aside (or dir top) old tip message rules))
          why (cond
               ((consp new) (xide-mission--conflict-text new))
               ((and dir new) (xide-mission--merge-in dir new "--ff-only" "--no-overwrite-ignore"))
               ;; (git merge would take it apart, and not always put it together again)
               ((and dir (xide-mission--unsaved dir)) "you have changed files there since you looked")
               (dir (xide-mission--merge-in dir ig "--no-edit" "-m" message))
               (new (xide-mission--move-branch top into new))
               (t (let ((tmp (xide--worktree-add top (xide--new-worktree-dir top (concat into "-merge")) into)))
                    (unwind-protect (xide-mission--merge-in tmp ig "--no-edit" "-m" message)
                      (xide--worktree-remove top tmp))))))
    (when why
      (user-error "%s; nothing was changed.  Merge it by hand (git merge %s)"
                  (replace-regexp-in-string "\\`conflict" "Conflict" why t) ig))
    ;; buffers of changed files show the merged text
    (when dir
      (dolist (f (xide--git-lines dir "diff" "--name-only" old "HEAD"))
        (xide--revert-visiting (expand-file-name f dir))))
    (xide-mission--put planner :merged-into into)
    (xide-mission--notify planner (format "merged into %s" into))
    pv))

(defun xide-mission-merge (planner &optional into)
  "Merge PLANNER's integrate branch into INTO (default: the start branch).
`ask' asks which one.  Shows what comes in and asks first.  Stops without
changing anything when INTO's checkout has uncommitted changes or the
merge conflicts.  Fast-forwards when it can, else makes a merge commit.
Never pushes."
  (interactive (list (xide-mission--target) 'ask))
  (let ((name (xide-mission--get planner :name))
        (into (if (not (eq into 'ask)) into
                (xide--read-row "Merge into branch" (mapcar #'list (xide-mission--branches (xide-mission--top planner))) t
                                (xide-mission--get planner :base)))))
    (unless (or (eq (xide-mission--get planner :status) 'done)
                (y-or-n-p (format "Mission %s is %s, not verified.  Merge it anyway? "
                                  name (xide-mission--get planner :status))))
      (user-error "Cancelled"))
    (let ((pv (xide-mission-merge-preview planner into))
          (buf (get-buffer-create "*xide-mission-merge*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (xide-mission--merge-text pv) "\n\n" (plist-get pv :stat) "\n")
          (goto-char (point-min))
          (special-mode)))
      (if (fboundp 'xide-float-show)
          (xide-float-show buf (format "Merge %s" name) nil t)
        (display-buffer buf))
      (unwind-protect
          (unless (yes-or-no-p (format "%sMerge %s into %s? " (let ((doubt (xide-check-doubt planner))) (if doubt (concat doubt ".  ") ""))
                                       (plist-get pv :ig) (plist-get pv :into)))
            (user-error "Cancelled"))
        (when (fboundp 'xide-float-close) (ignore-errors (xide-float-close))))
      (xide-mission--merge-do planner pv)
      (message "Mission %s merged into %s (%s); nothing was pushed"
               name (plist-get pv :into) (if (plist-get pv :ff) "fast-forward" "merge commit")))))

(defun xide-mission--worktrees (planner &optional gone)
  "The worktree directories of PLANNER's mission that still exist.
With GONE those that do not."
  (seq-filter (lambda (d) (and d (progn (xide--made-now d) (not (eq (file-directory-p d) gone)))))
              (delete-dups (append (list (cdr (xide-mission--get planner :integrate)))
                                   (mapcar (lambda (it) (plist-get it :worktree))
                                           (xide-mission--get planner :items))
                                   (xide-mission--get planner :stale)))))

(defun xide-mission--own-branches (planner)
  "Branches of PLANNER's mission: (ALL . those with work that is not in yours)."
  (let* ((ask (lambda (&rest args)
                `(,(xide-mission--top planner t) "for-each-ref" "--format=%(refname:lstrip=2)" ,@args
                  ,(format "refs/heads/xide/%s/" (xide-mission--get planner :name)))))
         (git (xide--git-each (list (funcall ask)
                                    (funcall ask "--merged" (xide--branch-ref (xide-mission--into planner))))))
         (all (split-string (or (nth 0 git) "") "\n" t)))
    (cons all (seq-difference all (split-string (or (nth 1 git) "") "\n" t)))))

(defun xide-mission--into (planner)
  "Your branch that PLANNER's mission is merged into, or started from."
  (or (xide-mission--get planner :merged-into) (xide-mission--get planner :base)))

(defun xide-mission--uncommitted (dirs)
  "Those of DIRS where something is not committed."
  (delq nil (cl-mapcar (lambda (d said) (unless (member said '(nil "")) d))
                       dirs (xide--git-each (mapcar (lambda (d) (cons d xide--git-loose)) dirs)))))

(defun xide-mission--only-there (dirs)
  "What would be lost with each of DIRS, worktrees where all is committed, or nil."
  (cl-mapcar (lambda (d inner)
               (cond ((and (member (xide-git--branch d) '(nil "HEAD"))
                           (xide--git d "rev-parse" "HEAD")
                           (null (xide--git-lines d "for-each-ref" "--count=1" "--contains" "HEAD" "refs/heads")))
                      "its work is on no branch")
                     ((not (equal inner "")) (xide--git-inner-why (xide--git-said d xide--git-inner)))))
             dirs (xide--git-each (mapcar (lambda (d) (cons d xide--git-inner)) dirs))))

(defun xide-mission--uncommitted-text (dirs)
  "What the question before DIRS are removed says of work not committed in them."
  (let ((n (length (xide-mission--uncommitted dirs))))
    (if (= n 0) ""
      (format " (%d with uncommitted work, which is committed to %s first)" n
              (if (= n 1) "its branch" "their branches")))))

(defun xide-mission--remove-worktrees (planner dirs)
  "Remove DIRS, worktrees of PLANNER's mission; what is in them is committed first.
Return those that stay because that failed, as (DIR . WHY)."
  (xide-cc-gone dirs)
  (when (bound-and-true-p xide-checks) (xide-check-gone dirs))
  (let* ((top (xide-mission--top planner t)) (kept nil)
         (keep (lambda (d why) (push (cons d (xide-truncate (car (split-string why "\n")) 200)) kept)))
         (remove (lambda (dirs)
                   (let ((gone nil))
                     (cl-mapc (lambda (d why) (if why (funcall keep d why) (push d gone))) dirs (xide-mission--only-there dirs))
                     (cl-mapc (lambda (d why) (when why (funcall keep d why))) gone (xide--worktrees-remove top gone))))))
    ;; the branch of one whose folder you deleted is free again, too
    (when (xide-mission--worktrees planner t) (xide-mission--git top "worktree" "prune"))
    (when-let* ((ig (cdr (xide-mission--get planner :integrate))))
      (when (member ig dirs) (xide-mission--end-merge ig)))
    (let ((loose (xide-mission--uncommitted dirs)))
      ;; each goes right after it was looked at
      (funcall remove (seq-difference dirs loose))
      (dolist (d loose)
        (if-let* ((r (xide-mission--commit d (format "%s: left uncommitted" (xide-mission--get planner :name)))))
            (funcall keep d (concat "its work could not be committed: " r))
          (funcall remove (list d)))))
    (nreverse kept)))

(defun xide-mission--remove-branches (planner branches unmerged)
  "Delete BRANCHES of PLANNER's mission; you are asked about those in UNMERGED.
Return those that stay."
  (let ((top (xide-mission--top planner t))
        (gone (if (and unmerged
                       (not (yes-or-no-p (format "%d branch%s of %s hold%s work that is not in %s: delete %s too? "
                                                 (length unmerged) (if (cdr unmerged) "es" "")
                                                 (xide-mission--get planner :name) (if (cdr unmerged) "" "s")
                                                 (xide-mission--into planner) (if (cdr unmerged) "them" "it")))))
                  (seq-difference branches unmerged)
                branches)))
    (when gone (apply #'xide-mission--git top "branch" "-D" gone))
    (seq-difference branches gone)))

(defun xide-mission--left-text (dirs branches)
  "What is said of the worktrees DIRS, as (DIR . WHY), and the BRANCHES that stay."
  (concat (if branches (format "; kept %s" (string-join branches ", ")) "")
          (mapconcat (lambda (d) (format "; kept %s: %s" (abbreviate-file-name (car d)) (cdr d))) dirs "")))

(defun xide-mission-delete (planner)
  "Delete PLANNER's mission: all its agents, its worktrees and its branches.
Work that is not committed is committed to its branch first, and the
branches whose work is not in yours yet are kept unless you say so."
  (interactive (list (xide-mission--target)))
  (let* ((name (xide-mission--get planner :name))
         (agents (cons planner (xide-agent-descendants planner)))
         (dirs (xide-mission--worktrees planner))
         (loose (xide-mission--uncommitted-text dirs))
         (branches (xide-mission--own-branches planner)))
    (when (yes-or-no-p (format "%sDelete mission %s: %d agent%s, %d worktree%s%s%s? "
                               (apply #'xide-agent-not-sent-note agents) name (length agents) (if (cdr agents) "s" "")
                               (length dirs) (if (= (length dirs) 1) "" "s") loose
                               (if (and (car branches) (null (cdr branches)) (string-empty-p loose))
                                   (format ", %d branch%s (all in %s)" (length (car branches))
                                           (if (cdar branches) "es" "") (xide-mission--into planner))
                                 "")))
      ;; it does not go on while its agents end
      (xide-mission--put planner :status 'cancelled)
      ;; it went on while you thought about it
      (setq agents (cons planner (xide-agent-descendants planner)) dirs (xide-mission--worktrees planner))
      ;; children first, so that none is left without its parent
      (xide-agent--halt agents)
      (mapc #'xide-agent-destroy (reverse agents))
      (let* ((ended (xide-mission--await-git dirs))
             (left (append (mapcar (lambda (d) (cons d "git was still at work there")) ended)
                           (xide-mission--remove-worktrees planner (seq-difference dirs ended))))
             (branches (xide-mission--own-branches planner)))
        (message "Mission %s deleted%s" name
                 (xide-mission--left-text
                  left (xide-mission--remove-branches planner (car branches) (cdr branches)))))
      (xide-invalidate))))

(defun xide-mission-cleanup (planner)
  "Remove PLANNER's worktrees (and, if you say so, its branches).
Work that is not committed is committed to its branch first."
  (interactive (list (xide-mission--target)))
  (let ((name (xide-mission--get planner :name)) (dirs (xide-mission--worktrees planner)))
    (when (or (seq-some #'xide-mission--busy-p (xide-agent-descendants planner))
              (gethash planner xide-mission--merges))
      (user-error "Agents of mission %s are still at work" name))
    (when (yes-or-no-p (format "Remove the %s%s of mission %s? " (xide-count (length dirs) "worktree")
                               (xide-mission--uncommitted-text dirs) name))
      (let* ((left (xide-mission--remove-worktrees planner dirs))
             (branches (xide-mission--own-branches planner)))
        (message "Mission %s cleaned up%s" name
                 (xide-mission--left-text
                  left (if (yes-or-no-p (format "Also delete its branches xide/%s/*? " name))
                           (xide-mission--remove-branches planner (car branches) (cdr branches))
                         (car branches))))))))

;;;; Display

(defun xide-mission-stage-text (planner)
  "PLANNER's mission as a stage strip: PLAN ✔ → BUILD 2/4 → MERGE 1/4 → VERIFY."
  (let* ((m (xide-mission planner))
         (st (plist-get m :status))
         (items (plist-get m :items))
         (n (length items))
         (built (seq-count (lambda (it) (memq (plist-get it :state) '(passed merging merged))) items))
         (merged (seq-count (lambda (it) (eq (plist-get it :state) 'merged)) items))
         (no-plan (and (eq st 'failed) (plist-get m :asked)))
         (before (or no-plan (memq st '(planning review)))))
    (list (list "PLAN" (cond (no-plan 'fail) ((eq st 'planning) 'running) ((eq st 'review) 'waiting) (t 'pass)))
          (list (format "BUILD %d/%d" built n)
                (cond (before 'pending) ((= built n) 'pass) (t 'running)))
          (list (format "MERGE %d/%d" merged n)
                (cond (before 'pending) ((= merged n) 'pass)
                      ((> built merged) 'running) (t 'pending)))
          (list "VERIFY" (pcase st ('verifying 'running) ('done 'pass)
                                ('failed (if (and (plist-get m :verifier) (not no-plan)) 'fail 'pending))
                                (_ 'pending))))))

(defun xide-mission-cost (planner)
  "Dollars spent by PLANNER, its subagents and theirs."
  (apply #'+ 0.0 (mapcar (lambda (a) (or (xide-agent-cost a) 0.0))
                         (cons planner (xide-agent-descendants planner)))))

(provide 'xide-mission)
;;; xide-mission.el ends here
