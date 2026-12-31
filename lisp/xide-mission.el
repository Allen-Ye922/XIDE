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

(require 'json)
(require 'xide-core)
(require 'xide-agent)
(require 'xide-pipeline)
(require 'xide-ui)

(declare-function xide--worktree-add "xide")
(declare-function xide--new-worktree-dir "xide")
(declare-function xide--save-state "xide")
(declare-function xide-select-agent "xide")
(declare-function xide-focus-chat "xide")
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
The `test' stage runs only when `xide-mission-run-tests' is non-nil."
  :type '(alist :key-type symbol :value-type sexp))

(defun xide-mission--checks (tier)
  "The check stages for TIER, a list, without `test' unless tests run."
  (let ((stages (alist-get tier xide-mission-checks)))
    (setq stages (if (listp stages) stages (list stages)))
    (if xide-mission-run-tests stages
      (delq nil (mapcar (lambda (st)
                          (if (listp st)
                              (let ((l (remq 'test st)))
                                (if (cdr l) l (car l)))
                            (unless (eq st 'test) st)))
                        stages)))))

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
;;   :integrate (BRANCH . DIR)   :merger agent id of a running merge
;;   :verifier agent id          :note  why it stopped
;;   :asked   the planner was asked again for its plan block
;;   :stale   worktrees of items that were built again after a new plan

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
  (with-temp-buffer
    (let* ((default-directory (file-name-as-directory dir))
           (code (xide--call-git t args)))
      (cons code (string-trim (buffer-string))))))

(defun xide-mission--notify (planner text)
  "Tell the user about PLANNER's mission: TEXT."
  (xide-agent--emit planner 'info (concat "Mission: " text))
  (when (bound-and-true-p xide-notify-function)
    (funcall xide-notify-function planner text)))

;;;; The plan

(defun xide-mission--slug (s)
  (let ((x (downcase (replace-regexp-in-string "[^A-Za-z0-9._]+" "-" (string-trim s)))))
    (string-trim x "[-.]+" "[-.]+")))

(defun xide-mission-planner-prompt (name goal home base &optional prior)
  "First message of the planner of mission NAME on GOAL in HOME from BASE.
PRIOR, if given, tells what the earlier mission this one continues did."
  (concat
   (format "You are the planner of the XIDE mission \"%s\" in %s (a git repository; the mission starts from branch %s).\n\n"
           name home base)
   (if prior (concat prior "\n\n") "")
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
      (when (string-empty-p (plist-get it :branch)) (error "Item %s has no branch" (plist-get it :id)))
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
        :branch (xide-mission--slug (xide-mission--str (or (plist-get pl :branch) (plist-get pl :title))))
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
  (xide--git-lines top "for-each-ref" "--format=%(refname:short)" "refs/heads"))

(defun xide-mission--check-base (top base)
  "Signal a clear error unless BASE names a commit in the repository at TOP.
A repository without commits has branch names but no commit to branch from."
  (unless (xide--git top "rev-parse" "--verify" "--quiet" (concat base "^{commit}"))
    (user-error "Branch %s has no commits yet; commit once first (git add -A && git commit -m init --allow-empty)"
                base)))

(defun xide-mission--fresh-slug (top name)
  "NAME, numbered if branches xide/NAME/... already exist in the repository at TOP."
  (let ((taken (xide-mission--branches top)) (n 1) (slug name))
    (while (seq-some (lambda (b) (string-prefix-p (format "xide/%s/" slug) b)) taken)
      (setq slug (format "%s-%d" name (cl-incf n))))
    slug))

;;;###autoload
(defun xide-mission-start (goal &optional name base home from)
  "Start a mission on GOAL: a planner splits it into items built in parallel.
NAME is the mission's short name (used in branch names), BASE the branch
it starts from, HOME the project (default: the current one).  FROM is the
planner of an earlier mission this one continues: its planner is told
what that mission did."
  (let* ((home (or home xide-project (user-error "Open a project first")))
         (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
         (base (or base (xide--git top "rev-parse" "--abbrev-ref" "HEAD")))
         (name (xide-mission--slug (or name goal)))
         ;; a fresh branch prefix: xide/<slug>/...
         (slug (progn (xide-mission--check-base top base)
                      (xide-mission--fresh-slug top name))))
    (when (string-empty-p (string-trim goal)) (user-error "No goal"))
    (let* ((provider (or (bound-and-true-p xide-default-provider) 'claude-code))
           (me (or (xide-tier-model provider 'plan) (cons xide-default-model xide-default-effort)))
           (planner (xide-agent-create :name (concat "mission-" slug) :root home :home home
                                       :provider provider :model (car me) :effort (cdr me)
                                       :mode 'edit :role 'planner
                                       :project (xide-project-name home) :branch base)))
      (setf (xide-agent-mission planner)
            (list :status 'planning :name slug :goal goal :base base :items nil
                  :from (and from (xide-mission--get from :name))))
      (xide-agent-save-later planner)
      (xide-agent-send planner (xide-mission-planner-prompt
                                slug goal home base (and from (xide-mission--prior from base))))
      (when (called-interactively-p 'any)
        (xide-select-agent planner)
        (message "Mission %s: the planner (%s) is reading the code; you review its plan before anything is built"
                 slug (xide-model-label (car me))))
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
          (cur (xide--git top "rev-parse" "--abbrev-ref" "HEAD"))
          (base (completing-read "Start from branch: " (xide-mission--branches top) nil t nil nil cur)))
     (list file name base home)))
  (let* ((home (or home xide-project (user-error "Open a project first")))
         (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
         (base (or base (xide--git top "rev-parse" "--abbrev-ref" "HEAD")))
         (parsed (condition-case err
                     (xide-mission-parse-text
                      (with-temp-buffer (insert-file-contents file) (buffer-string)))
                   (error (user-error "Plan %s: %s" (abbreviate-file-name file)
                                      (error-message-string err)))))
         (items (cddr parsed)))
    (unless items (user-error "No items in %s (each item starts with \"## ID\")" file))
    (xide-mission--check-base top base)
    (let* ((slug (xide-mission--fresh-slug
                  top (xide-mission--slug (or name (file-name-base file)))))
           (goal (if (string-empty-p (car parsed)) (format "Plan from %s" (file-name-nondirectory file))
                   (car parsed)))
           (provider (or (bound-and-true-p xide-default-provider) 'claude-code))
           (me (or (xide-tier-model provider 'plan) (cons xide-default-model xide-default-effort)))
           (planner (xide-agent-create :name (concat "mission-" slug) :root home :home home
                                       :provider provider :model (car me) :effort (cdr me)
                                       :mode 'edit :role 'planner
                                       :project (xide-project-name home) :branch base)))
      (setf (xide-agent-mission planner)
            (list :status 'review :name slug :goal goal :base base :items nil))
      (xide-mission-apply-plan planner goal (cadr parsed) items)
      (xide-agent-save-later planner)
      (when (called-interactively-p 'any)
        (xide-select-agent planner)
        (message "Mission %s: plan imported (%d items); D reviews it, B builds it" slug (length items)))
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
\\{xide-mission-goal-mode-map}")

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

(defun xide-mission--default-base (top from)
  "Branch a mission in the repository at TOP starts from, continuing FROM.
FROM's merged branch while it exists, else the branch checked out at TOP."
  (let ((ig (and from (car (xide-mission--get from :integrate)))))
    (if (and ig (member ig (xide-mission--branches top))) ig
      (xide--git top "rev-parse" "--abbrev-ref" "HEAD"))))

(defun xide-mission--next-name (from)
  "Name for a mission continuing FROM: thing-2 and thing give thing.
It is numbered when the mission starts (thing-2, thing-3)."
  (replace-regexp-in-string "-[0-9]+\\'" "" (xide-mission--get from :name)))

(defun xide-mission-continue-with (from goal)
  "Start a mission on GOAL that continues FROM, with the default name and branch."
  (unless (xide-mission--get from :integrate)
    (user-error "Mission %s has nothing merged yet" (xide-mission--get from :name)))
  (when (string-empty-p (string-trim goal)) (user-error "No goal"))
  (let ((top (xide-mission--top from)))
    (xide-mission-start (string-trim goal) (xide-mission--next-name from)
                        (xide-mission--default-base top from) (xide-agent-home from) from)))

(defun xide-mission--goal-fill (home from top)
  "Write the goal buffer's frame for a mission in HOME (continuing FROM)."
  (let* ((base (xide-mission--default-base top from))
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
                        (xide-project-name top)))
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
         (top (or (xide--repo-top home) (user-error "A mission needs a git repository")))
         (buf (get-buffer-create "*xide-mission-goal*")))
    (with-current-buffer buf
      (unless (eq major-mode 'xide-mission-goal-mode) (xide-mission-goal-mode))
      ;; a draft is kept, unless it was written for another mission
      (unless (and (> (buffer-size) 0) (eq from xide-mission--goal-from)
                   (equal home xide-mission--goal-home)
                   (save-excursion (goto-char (point-min))
                                   (search-forward xide-mission--goal-rule nil t)))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (xide-mission--goal-fill home from top)))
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

(defun xide-mission-continue (planner)
  "Start a new mission that carries on from PLANNER's mission.
You write what to improve or add; the new planner is told the earlier
goal, its items and its verify report, and starts by default from the
earlier mission's merged branch."
  (interactive (list (xide-mission--target)))
  (let ((st (xide-mission--get planner :status)))
    (unless (xide-mission--get planner :integrate)
      (user-error "Mission %s has nothing merged yet (it is %s)" (xide-mission--get planner :name) st))
    (unless (or (eq st 'done)
                (y-or-n-p (format "Mission %s is %s, not verified.  Continue from what is merged? "
                                  (xide-mission--get planner :name) st)))
      (user-error "Cancelled"))
    (xide-mission-new planner)))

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
      (setq xide-mission--review-planner planner)
      (set-buffer-modified-p nil))
    (if (fboundp 'xide-float-show)
        (xide-float-show buf (format "Plan · %s" (xide-mission--get planner :name)))
      (pop-to-buffer buf))))

(defun xide-mission-review-close ()
  "Close the plan; the mission waits until you build it."
  (interactive)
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
         ;; work already merged stays part of the mission even if the new plan forgets it
         (kept (seq-filter (lambda (o) (and (eq (plist-get o :state) 'merged)
                                            (not (seq-find (lambda (it) (equal (plist-get it :id) (plist-get o :id)))
                                                           items))))
                           old))
         (items (append kept items)))
    (xide-mission--put planner :goal (if (string-empty-p goal) (xide-mission--get planner :goal) goal)
                       :contracts contracts :items items)))

;;;; Building

(defun xide-mission--top (planner)
  (or (xide--repo-top (xide-agent-home planner))
      (error "%s is not a git repository" (xide-agent-home planner))))

(defun xide-mission--rel (planner)
  "The project's folder inside its repository (\".\" usually)."
  (file-relative-name (xide-agent-home planner) (xide-mission--top planner)))

(defun xide-mission--integrate (planner)
  "(BRANCH . DIR) of PLANNER's integration worktree, created on first use."
  (or (let ((ig (xide-mission--get planner :integrate)))
        (and ig (file-directory-p (cdr ig)) ig))
      (let* ((top (xide-mission--top planner))
             (branch (format "xide/%s/integrate" (xide-mission--get planner :name)))
             (dir (xide--worktree-add top (xide--new-worktree-dir top branch)
                                      "-b" branch (xide-mission--get planner :base))))
        (xide-mission--put planner :integrate (cons branch dir))
        (cons branch dir))))

(defun xide-mission-dispatch (planner)
  "Start building PLANNER's plan."
  (interactive (list (xide-mission--target)))
  (unless (xide-mission--get planner :items) (user-error "The plan has no items"))
  (xide-mission--put planner :status 'building :note nil)
  (xide-mission--integrate planner)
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

(defun xide-mission--start-item (planner item)
  "Create ITEM's worktree and worker, and send it its task."
  (let* ((top (xide-mission--top planner))
         (ig (xide-mission--integrate planner))
         (branch (let* ((b (format "xide/%s/%s" (xide-mission--get planner :name) (plist-get item :branch)))
                        (taken (xide-mission--branches top)) (n 1) (x b))
                   ;; an item built again after a new plan gets a fresh branch
                   (while (member x taken) (setq x (format "%s-%d" b (cl-incf n))))
                   x))
         ;; after its dependencies, an item starts from what has been merged
         (from (if (plist-get item :deps) (car ig) (xide-mission--get planner :base)))
         (wt (xide--worktree-add top (xide--new-worktree-dir top branch) "-b" branch from))
         (root (file-name-as-directory (expand-file-name (xide-mission--rel planner) wt)))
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

(defun xide-mission--commit (dir message)
  "Commit everything in DIR with MESSAGE.  Return nil, or the error."
  (xide-mission--git dir "add" "-A")
  (if (eql 0 (car (xide-mission--git dir "diff" "--cached" "--quiet"))) nil
    (let ((r (xide-mission--git dir "commit" "-q" "-m" message)))
      (unless (eql 0 (car r)) (cdr r)))))

(defun xide-mission--merge-item (planner item)
  "Commit ITEM's work and merge its branch into the integration branch."
  (let* ((id (plist-get item :id))
         (ig (xide-mission--integrate planner))
         (err (xide-mission--commit (plist-get item :worktree)
                                    (format "%s: %s" (xide-mission--get planner :name) (plist-get item :title)))))
    (if err
        (xide-mission--set-item planner id :state 'failed :note (concat "commit failed: " err))
      (let ((r (xide-mission--git (cdr ig) "merge" "--no-ff" "--no-edit" "-m"
                                  (format "Merge %s: %s" (plist-get item :git-branch) (plist-get item :title))
                                  (plist-get item :git-branch))))
        (cond
         ((eql 0 (car r))
          (xide-mission--set-item planner id :state 'merged)
          (xide-agent--emit planner 'info (format "Mission: merged %s %s" id (plist-get item :title))))
         ((xide--git-lines (cdr ig) "diff" "--name-only" "--diff-filter=U")
          (xide-mission--set-item planner id :state 'merging)
          (xide-mission--start-merger planner item))
         (t
          (xide-mission--git (cdr ig) "merge" "--abort")
          (xide-mission--set-item planner id :state 'failed :note (concat "merge failed: " (cdr r)))))))))

(defun xide-mission--start-merger (planner item)
  "Start a merge agent for ITEM's conflicts in the integration worktree."
  (let* ((ig (xide-mission--integrate planner))
         (files (xide--git-lines (cdr ig) "diff" "--name-only" "--diff-filter=U"))
         (me (xide-subagent-model planner 'merge))
         (agent (xide-agent-create
                 :name (xide-subagent--name planner 'merge)
                 :provider (xide-agent-provider planner) :model (car me) :effort (cdr me)
                 :mode 'auto :root (file-name-as-directory (expand-file-name (xide-mission--rel planner) (cdr ig)))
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

(defun xide-mission--merger-ended (planner agent)
  "The merge agent AGENT is done: was the merge finished?"
  (let* ((ig (xide-mission--integrate planner))
         (id (plist-get (seq-find (lambda (it) (eq (plist-get it :state) 'merging))
                                  (xide-mission--get planner :items))
                        :id)))
    (xide-mission--put planner :merger nil)
    (when id
      (when (and (eql 0 (car (xide-mission--git (cdr ig) "rev-parse" "-q" "--verify" "MERGE_HEAD")))
                 (not (xide--git-lines (cdr ig) "diff" "--name-only" "--diff-filter=U")))
        ;; resolved but not committed
        (xide-mission--git (cdr ig) "commit" "-q" "--no-edit"))
      (if (eql 0 (car (xide-mission--git (cdr ig) "rev-parse" "-q" "--verify" "MERGE_HEAD")))
          (progn (xide-mission--git (cdr ig) "merge" "--abort")
                 (xide-mission--set-item planner id :state 'failed
                                         :note (format "%s could not resolve the merge" (xide-agent-name agent))))
        (xide-mission--set-item planner id :state 'merged)))))

;;;; Verifying

(defun xide-mission--start-verifier (planner)
  "Start the verify agent on the merged result."
  (let* ((ig (xide-mission--integrate planner))
         (base (xide-mission--get planner :base))
         (stat (or (xide--git (cdr ig) "diff" "--stat" (concat base "...HEAD")) ""))
         (me (xide-subagent-model planner 'verify))
         (agent (xide-agent-create
                 :name (xide-subagent--name planner 'verify)
                 :provider (xide-agent-provider planner) :model (car me) :effort (cdr me)
                 :mode 'edit :root (file-name-as-directory (expand-file-name (xide-mission--rel planner) (cdr ig)))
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
      ('planning (xide-mission--advance-planning planner))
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
  (unless (xide-mission--busy-p planner)
    (when (eq (xide-agent-status planner) 'done)
      (let ((plan (condition-case err (xide-mission-parse-plan (xide-agent-last-report planner))
                    (error (cons 'error (error-message-string err))))))
        (cond
         ((and plan (not (eq (car plan) 'error)))
          (xide-mission-apply-plan planner "" (car plan) (cdr plan))
          (xide-mission--put planner :status 'review :asked nil)
          (xide-mission--notify planner (format "plan ready (%d items) - review it (D on its card)"
                                                (length (cdr plan)))))
         ((not (xide-mission--get planner :asked))
          (xide-mission--put planner :asked t)
          (xide-agent-send planner
                           (concat (if plan (format "Your plan block is not valid: %s.  " (cdr plan))
                                     "Your reply has no plan block.  ")
                                   "Reply with the whole plan again, as JSON in a ```xide-plan fenced block, "
                                   "in the form given at the start.")))
         (t (xide-mission--put planner :status 'failed :note "the planner gave no valid plan")
            (xide-mission--notify planner "the planner gave no valid plan")))))))

(defun xide-mission--advance-building (planner)
  (let ((changed t) (guard 0))
    ;; each pass may change states that let another move on
    (while (and changed (< (cl-incf guard) 50))
      (setq changed nil)
      (dolist (item (xide-mission--get planner :items))
        (let* ((id (plist-get item :id))
               (w (xide-agent-by-id (plist-get item :agent))))
          (pcase (plist-get item :state)
            ('running
             (cond ((null w) (xide-mission--set-item planner id :state 'failed :note "worker is gone")
                    (setq changed t))
                   ((xide-mission--busy-p w))
                   ((memq (xide-agent-status w) '(error stopped))
                    (xide-mission--set-item planner id :state 'failed
                                            :note (format "worker %s" (xide-agent-status w)))
                    (xide-mission--notify planner (format "item %s stopped" id))
                    (setq changed t))
                   ((xide-mission--blocked-reason w)
                    (xide-mission--set-item planner id :state 'blocked :note (xide-mission--blocked-reason w))
                    (xide-mission--notify planner (format "item %s is blocked: %s" id
                                                          (xide-mission--blocked-reason w)))
                    (setq changed t))
                   ((eq (xide-agent-status w) 'done)
                    (let ((stages (xide-mission--checks (plist-get item :tier))))
                      (if (not stages)
                          (xide-mission--set-item planner id :state 'passed)
                        (xide-mission--set-item planner id :state 'checking)
                        (xide-pipeline-start w stages)))
                    (setq changed t))))
            ('blocked
             ;; you answered its worker: the item is under way again, or
             ;; its answer is here already
             (when (or (xide-mission--busy-p w)
                       (and (eq (xide-agent-status w) 'done) (not (xide-mission--blocked-reason w))))
               (xide-mission--set-item planner id :state 'running :note nil)
               (setq changed t)))
            ('checking
             (pcase (plist-get (xide-agent-pipeline w) :status)
               ('done (xide-mission--set-item planner id :state 'passed) (setq changed t))
               ((or 'failed 'cancelled)
                (xide-mission--set-item planner id :state 'failed
                                        :note (or (plist-get (xide-agent-pipeline w) :note) "checks failed"))
                (xide-mission--notify planner (format "item %s failed its checks" id))
                (setq changed t))))
            ('merging
             (let ((m (xide-agent-by-id (xide-mission--get planner :merger))))
               (cond ((null m) (xide-mission--set-item planner id :state 'failed :note "merge agent is gone")
                      (setq changed t))
                     ((xide-mission--busy-p m))
                     (t (xide-mission--merger-ended planner m) (setq changed t)))))))))
    ;; one merge at a time, in plan order
    (unless (seq-find (lambda (it) (eq (plist-get it :state) 'merging)) (xide-mission--get planner :items))
      (when-let* ((it (seq-find (lambda (it) (eq (plist-get it :state) 'passed))
                                (xide-mission--get planner :items))))
        (xide-mission--merge-item planner it)
        (when (eq (plist-get (xide-mission--item planner (plist-get it :id)) :state) 'merged)
          (xide-mission--advance-building planner))))
    ;; start what is ready, up to the limit
    (let ((items (xide-mission--get planner :items)))
      (dolist (it items)
        (when (and (eq (plist-get it :state) 'pending)
                   (< (seq-count (lambda (x) (memq (plist-get x :state) '(running checking)))
                                 (xide-mission--get planner :items))
                      xide-mission-parallel)
                   (xide-mission--ready-p planner it))
          (condition-case err (xide-mission--start-item planner it)
            (error (xide-mission--set-item planner (plist-get it :id) :state 'failed
                                           :note (error-message-string err)))))))
    ;; everything merged: verify
    (when (and (eq (xide-mission--get planner :status) 'building)
               (seq-every-p (lambda (it) (eq (plist-get it :state) 'merged)) (xide-mission--get planner :items)))
      (xide-mission--start-verifier planner))))

(defvar xide-mission--pending nil "Planners to advance once the current event is handled.")

(defun xide-mission--advance-pending ()
  (let ((ps (delete-dups xide-mission--pending)))
    (setq xide-mission--pending nil)
    (dolist (p ps)
      (condition-case err (xide-mission-advance p)
        (error (message "XIDE mission %s: %s" (xide-agent-name p) (error-message-string err)))))))

(defun xide-mission--on-event (agent event &rest _)
  "Advance the mission AGENT works for after a status or pipeline EVENT."
  (when (memq event '(status pipeline))
    (let ((p (or (xide-mission-planner-of agent)
                 ;; a check of a worker: its grandparent plans
                 (when-let* ((w (xide-agent-parent-agent agent)))
                   (and (eq (xide-agent-role w) 'worker) (xide-mission-planner-of w))))))
      (when (and p (memq (xide-mission--get p :status) '(planning building verifying))
                 ;; the planner's own redraws are not news
                 (not (and (eq agent p) (eq event 'pipeline))))
        (unless xide-mission--pending (run-at-time 0 nil #'xide-mission--advance-pending))
        (push p xide-mission--pending)))))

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
            (let ((names (mapcar (lambda (p) (cons (xide-agent-name p) p)) ps)))
              (cdr (assoc (completing-read "Mission: " names nil t) names)))
          (car ps)))
      (user-error "No mission (C-c a M starts one)")))

(defun xide-mission-resume (planner)
  "Carry PLANNER's mission on: retry failed items, continue interrupted agents."
  (interactive (list (xide-mission--target)))
  (pcase (xide-mission--get planner :status)
    ('planning (unless (xide-mission--busy-p planner)
                 (xide-agent-send planner "Continue: finish the plan and end with the xide-plan block.")))
    ('review (xide-mission-review planner))
    ((or 'building 'failed)
     (when (eq (xide-mission--get planner :status) 'failed)
       (xide-mission--put planner :status 'building :note nil))
     (dolist (it (xide-mission--get planner :items))
       (let ((w (xide-agent-by-id (plist-get it :agent))))
         (pcase (plist-get it :state)
           ('failed
            (if (and w (file-directory-p (or (plist-get it :worktree) "")))
                (progn
                  (xide-mission--set-item planner (plist-get it :id) :state 'running :note nil)
                  (xide-agent-send w (format "The previous attempt stopped: %s.  Finish your item; end with VERDICT: PASS or BLOCKED: <why>."
                                             (or (plist-get it :note) "it failed"))))
              (xide-mission--set-item planner (plist-get it :id) :state 'pending :agent nil :note nil)))
           ('blocked
            (when (and w (not (xide-mission--busy-p w)))
              (xide-mission--set-item planner (plist-get it :id) :state 'running :note nil)
              (xide-agent-send w "Try your item again.  If you are still blocked, say what you need: \
BLOCKED: <what>.  Else finish it and end with VERDICT: PASS.")))
           ('running (when (and w (eq (xide-agent-status w) 'stopped))
                       (xide-agent-send w "Continue your item.")))
           ('checking (when (and w (not (xide-pipeline-running-p w)))
                        (xide-mission--set-item planner (plist-get it :id) :state 'running))))))
     (xide-mission-advance planner))
    ('verifying (let ((v (xide-agent-by-id (xide-mission--get planner :verifier))))
                  (if (and v (eq (xide-agent-status v) 'stopped))
                      (xide-agent-send v "Continue the verification.")
                    (xide-mission--start-verifier planner))))
    (st (message "The mission is %s" st))))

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
          (t (let ((names (mapcar (lambda (it) (cons (format "%s %s (%s)" (plist-get it :id) (plist-get it :title)
                                                             (plist-get it :state))
                                                     (plist-get it :id)))
                                  stuck)))
               (cdr (assoc (completing-read "Item: " names nil t) names)))))))

(defun xide-mission--item-ok (planner id &optional skip-checks)
  "Let item ID of PLANNER's mission go on with its worker's work as it is.
Its checks run first, unless SKIP-CHECKS or it has none; then it is
merged like any other.  Returns `checking' or `passed'."
  (let* ((item (or (xide-mission--item planner id) (user-error "No item %s" id)))
         (w (xide-agent-by-id (plist-get item :agent))))
    (unless (memq (plist-get item :state) '(blocked failed))
      (user-error "Item %s is %s, not blocked or failed" id (plist-get item :state)))
    (unless (and w (file-directory-p (or (plist-get item :worktree) "")))
      (user-error "Item %s has no work to keep: R starts it again" id))
    (when (xide-mission--busy-p w) (user-error "Its worker is still at work"))
    (unless (eq (xide-mission--get planner :status) 'building)
      (xide-mission--put planner :status 'building :note nil))
    (let ((stages (and (not skip-checks) (xide-mission--checks (plist-get item :tier)))))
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
          (checks (xide-mission--checks (plist-get it :tier)))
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
  (let ((stuck (seq-filter (lambda (it) (memq (plist-get it :state) '(blocked failed)))
                           (xide-mission--get planner :items))))
    (xide-mission--put planner :status 'planning :asked nil)
    (xide-agent-send
     planner
     (concat "Some items could not be built as planned:\n"
             (mapconcat (lambda (it) (format "- %s %s: %s - %s" (plist-get it :id) (plist-get it :title)
                                             (plist-get it :state) (or (plist-get it :note) "")))
                        stuck "\n")
             "\n\nItems already merged (keep their ids; they stay as they are):\n"
             (mapconcat (lambda (it) (format "- %s %s" (plist-get it :id) (plist-get it :title)))
                        (seq-filter (lambda (it) (eq (plist-get it :state) 'merged))
                                    (xide-mission--get planner :items))
                        "\n")
             "\n\nRevise the plan (new contracts or items as needed; give a changed item a new id) "
             "and end with the whole plan as a ```xide-plan block."))
    ;; the blocked ones start over under the new plan; their old worktrees
    ;; go at cleanup, their workers now
    (dolist (it stuck)
      (when (plist-get it :worktree)
        (xide-mission--put planner :stale (cons (plist-get it :worktree) (xide-mission--get planner :stale))))
      (when-let* ((w (xide-agent-by-id (plist-get it :agent))))
        (mapc #'xide-agent-destroy (xide-agent-children w))
        (xide-agent-destroy w))
      (xide-mission--set-item planner (plist-get it :id) :state 'pending :agent nil :worktree nil))))

(defun xide-mission-verify (planner)
  "Run the verify agent on PLANNER's merged result again."
  (interactive (list (xide-mission--target)))
  (unless (xide-mission--get planner :integrate) (user-error "Nothing merged yet"))
  (xide-mission--start-verifier planner))

(defun xide-mission--checked-out (top branch)
  "Directory where BRANCH is checked out in the repository at TOP, or nil."
  (let (dir found)
    (dolist (l (xide--git-lines top "worktree" "list" "--porcelain"))
      (cond ((string-prefix-p "worktree " l) (setq dir (substring l 9)))
            ((equal l (concat "branch refs/heads/" branch)) (setq found (or found dir)))))
    found))

(defun xide-mission--merge-in (dir branch message)
  "Merge BRANCH in the checkout DIR with MESSAGE; on a conflict abort, signal."
  (let ((r (xide-mission--git dir "merge" "--no-edit" "-m" message branch)))
    (unless (eql 0 (car r))
      (let ((files (xide--git-lines dir "diff" "--name-only" "--diff-filter=U")))
        (xide-mission--git dir "merge" "--abort")
        (user-error "%s; nothing was changed.  Merge it by hand (git merge %s)"
                    (if files (format "Conflict in %s" (string-join files ", "))
                      (format "git merge failed: %s" (cdr r)))
                    branch)))))

(defun xide-mission-merge-preview (planner &optional into)
  "What merging PLANNER's integrate branch into INTO would do, as a plist.
:ig :into :ahead :ff :stat :dir :old :tip.  Signals a user error when it
cannot be done: nothing merged, branch gone, nothing new, or uncommitted
changes in INTO's checkout."
  (let* ((name (xide-mission--get planner :name))
         (ig (or (car (xide-mission--get planner :integrate))
                 (user-error "Mission %s has nothing merged yet" name)))
         (top (xide-mission--top planner))
         (into (or into (xide-mission--get planner :base))))
    (unless (xide--git top "rev-parse" "--verify" "--quiet" (concat "refs/heads/" ig))
      (user-error "Branch %s is gone (cleaned up?)" ig))
    (unless (xide--git top "rev-parse" "--verify" "--quiet" (concat "refs/heads/" into))
      (user-error "No branch %s" into))
    (let* ((ahead (xide--git top "rev-list" "--count" (concat into ".." ig)))
           (dir (xide-mission--checked-out top into)))
      (when (equal ahead "0")
        (user-error "%s already has everything in %s" into ig))
      (when (and dir (xide--git-lines dir "status" "--porcelain" "--untracked-files=no"))
        (user-error "%s has uncommitted changes in %s: commit or stash them first"
                    into (abbreviate-file-name dir)))
      (list :ig ig :into into :ahead (string-to-number ahead)
            :ff (and (xide--git top "merge-base" "--is-ancestor" into ig) t)
            :stat (or (xide--git top "diff" "--stat" (concat into "..." ig)) "")
            :dir dir
            :old (xide--git top "rev-parse" into)
            :tip (xide--git top "rev-parse" ig)))))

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
         (dir (plist-get pv :dir)) (old (plist-get pv :old))
         (message (format "Merge mission %s: %s" (xide-mission--get planner :name)
                          (car (split-string (or (xide-mission--get planner :goal) "") "\n")))))
    ;; what was shown is what gets merged
    (unless (and (equal (xide--git top "rev-parse" ig) (plist-get pv :tip))
                 (equal (xide--git top "rev-parse" into) old))
      (user-error "%s or %s moved since you looked: look again" ig into))
    (cond
     (dir (xide-mission--merge-in dir ig message)
          ;; buffers of changed files show the merged text
          (dolist (f (xide--git-lines dir "diff" "--name-only" old "HEAD"))
            (xide--revert-visiting (expand-file-name f dir))))
     ;; not checked out anywhere: move the branch, or merge in a scratch worktree
     ((plist-get pv :ff)
      (let ((r (xide-mission--git top "update-ref" (concat "refs/heads/" into) ig old)))
        (unless (eql 0 (car r)) (user-error "git update-ref failed: %s" (cdr r)))))
     (t (let ((tmp (xide--worktree-add top (xide--new-worktree-dir top (concat into "-merge")) into)))
          (unwind-protect (xide-mission--merge-in tmp ig message)
            (xide-mission--git top "worktree" "remove" "--force" tmp)))))
    (xide-mission--put planner :merged-into into)
    (xide-mission--notify planner (format "merged into %s" into))
    pv))

(defun xide-mission-merge (planner &optional into)
  "Merge PLANNER's integrate branch into INTO (default: the start branch).
Shows what comes in and asks first.  Stops without changing anything
when INTO's checkout has uncommitted changes or the merge conflicts.
Fast-forwards when it can, else makes a merge commit.  Never pushes."
  (interactive
   (let* ((p (xide-mission--target))
          (top (xide-mission--top p)))
     (list p (completing-read "Merge into branch: " (xide-mission--branches top) nil t nil nil
                              (xide-mission--get p :base)))))
  (let ((name (xide-mission--get planner :name)))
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
          (unless (yes-or-no-p (format "Merge %s into %s? " (plist-get pv :ig) (plist-get pv :into)))
            (user-error "Cancelled"))
        (when (fboundp 'xide-float-close) (ignore-errors (xide-float-close))))
      (xide-mission--merge-do planner pv)
      (message "Mission %s merged into %s (%s); nothing was pushed"
               name (plist-get pv :into) (if (plist-get pv :ff) "fast-forward" "merge commit")))))

(defun xide-mission--worktrees (planner)
  "The worktree directories of PLANNER's mission that still exist."
  (seq-filter (lambda (d) (and d (file-directory-p d)))
              (delete-dups (append (list (cdr (xide-mission--get planner :integrate)))
                                   (mapcar (lambda (it) (plist-get it :worktree))
                                           (xide-mission--get planner :items))
                                   (xide-mission--get planner :stale)))))

(defun xide-mission-delete (planner)
  "Delete PLANNER's mission: all its agents, its worktrees and its branches.
Branches whose work is not in your branch yet are kept unless you say so."
  (interactive (list (xide-mission--target)))
  (let* ((name (xide-mission--get planner :name))
         (agents (cons planner (xide-agent-descendants planner)))
         (top (xide-mission--top planner))
         (dirs (xide-mission--worktrees planner))
         (prefix (format "xide/%s/" name))
         (into (or (xide-mission--get planner :merged-into) (xide-mission--get planner :base)))
         (branches (seq-filter (lambda (b) (string-prefix-p prefix b)) (xide-mission--branches top)))
         (unmerged (seq-remove (lambda (b) (and into (eql 0 (car (xide-mission--git top "merge-base" "--is-ancestor"
                                                                                       b into)))))
                               branches)))
    (when (yes-or-no-p (format "Delete mission %s: %d agent%s, %d worktree%s%s? "
                               name (length agents) (if (cdr agents) "s" "")
                               (length dirs) (if (= (length dirs) 1) "" "s")
                               (if (and branches (null unmerged))
                                   (format ", %d branch%s (all in %s)" (length branches)
                                           (if (cdr branches) "es" "") into)
                                 "")))
      ;; children first, so that none is left without its parent
      (dolist (a (reverse agents)) (xide-agent-destroy a))
      (dolist (d dirs) (xide-mission--git top "worktree" "remove" "--force" d))
      (xide-mission--git top "worktree" "prune")
      (let ((gone (if (and unmerged
                           (not (yes-or-no-p (format "%d branch%s of %s hold%s work that is not in %s: delete %s too? "
                                                     (length unmerged) (if (cdr unmerged) "es" "")
                                                     name (if (cdr unmerged) "" "s") (or into "your branch")
                                                     (if (cdr unmerged) "them" "it")))))
                      (seq-difference branches unmerged)
                    branches)))
        (dolist (b gone) (xide-mission--git top "branch" "-D" b))
        (message "Mission %s deleted%s" name
                 (if (< (length gone) (length branches))
                     (format "; kept %s" (string-join (seq-difference branches gone) ", "))
                   "")))
      (xide-invalidate))))

(defun xide-mission-cleanup (planner)
  "Remove PLANNER's worktrees (and, if you say so, its branches)."
  (interactive (list (xide-mission--target)))
  (let* ((top (xide-mission--top planner))
         (dirs (delq nil (append (list (cdr (xide-mission--get planner :integrate)))
                                 (mapcar (lambda (it) (plist-get it :worktree))
                                         (xide-mission--get planner :items))
                                 (xide-mission--get planner :stale))))
         (prefix (format "xide/%s/" (xide-mission--get planner :name))))
    (when (yes-or-no-p (format "Remove the %d worktrees of mission %s? " (length dirs)
                               (xide-mission--get planner :name)))
      (dolist (d dirs)
        (when (file-directory-p d) (xide-mission--git top "worktree" "remove" "--force" d)))
      (when (yes-or-no-p (format "Also delete its branches %s*? " prefix))
        (dolist (b (xide-mission--branches top))
          (when (string-prefix-p prefix b) (xide-mission--git top "branch" "-D" b))))
      (message "Mission %s cleaned up" (xide-mission--get planner :name)))))

;;;; Display

(defun xide-mission-stage-text (planner)
  "PLANNER's mission as a stage strip: PLAN ✔ → BUILD 2/4 → MERGE 1/4 → VERIFY."
  (let* ((m (xide-mission planner))
         (st (plist-get m :status))
         (items (plist-get m :items))
         (n (length items))
         (built (seq-count (lambda (it) (memq (plist-get it :state) '(passed merging merged))) items))
         (merged (seq-count (lambda (it) (eq (plist-get it :state) 'merged)) items)))
    (list (list "PLAN" (pcase st ('planning 'running) ('review 'waiting) (_ 'pass)))
          (list (format "BUILD %d/%d" built n)
                (cond ((memq st '(planning review)) 'pending) ((= built n) 'pass) (t 'running)))
          (list (format "MERGE %d/%d" merged n)
                (cond ((memq st '(planning review)) 'pending) ((= merged n) 'pass)
                      ((> built merged) 'running) (t 'pending)))
          (list "VERIFY" (pcase st ('verifying 'running) ('done 'pass)
                                ('failed (if (plist-get m :verifier) 'fail 'pending)) (_ 'pending))))))

(defun xide-mission-cost (planner)
  "Dollars spent by PLANNER, its subagents and theirs."
  (let ((sum 0.0) (todo (list planner)))
    (while todo
      (let ((a (pop todo)))
        (cl-incf sum (or (xide-agent-cost a) 0.0))
        (setq todo (append todo (xide-agent-children a)))))
    sum))

(provide 'xide-mission)
;;; xide-mission.el ends here
