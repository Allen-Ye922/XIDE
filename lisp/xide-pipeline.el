;;; xide-pipeline.el --- Subagents and pipelines  -*- lexical-binding: t; -*-

;;; Commentary:
;; A task is a pipeline: the agent that writes the code (the parent)
;; plus subagents that check its work - a read-only reviewer, a test
;; writer, a debugger, a security auditor, a docs writer...  Each
;; subagent is an ordinary XIDE agent (its own console and Claude Code
;; session) working in the parent's directory, started with a prompt
;; that carries the parent's task, the files it changed and the reports
;; of earlier stages.  Every subagent ends with "VERDICT: PASS|FAIL".
;;
;; Every agent XIDE starts on its own runs on the model of its job's
;; tier (`xide-model-tiers'): `plan' (planning, design, the final check
;; of a mission), `code' (writing code, debugging, merges), `review'
;; (reviews and audits) and `chore' (tests, docs, explanations, side
;; questions).  `same' means the parent's model.

;; A pipeline is a list of stages; a stage is one role or several roles
;; that run in parallel, e.g. ((review security) test).  On FAIL a role
;; does what its :on-fail says: send the report back to the parent to
;; fix, run another role first (test -> debug), or stop; then the roles
;; that failed run again.  `xide-pipeline-max-fixes' bounds the loops.
;;
;; A parent agent can also run its pipeline automatically after every
;; turn in which it changed files (`xide-set-auto-pipeline').  Off by
;; default; it is chosen per agent.

;; One stage is no subagent: `check' is a command of the project's own,
;; `make test' say, that tells whether it is in order.  You set it
;; once (C-c a !), and XIDE runs it (xide-check.el), which costs no
;; tokens: by itself after each turn in which an agent changed files,
;; before the agent's other automatic stages.  When it fails, the agent
;; gets the end of the output, like a reviewer's report.

;;; Code:

(require 'xide-core)
(require 'xide-agent)

(declare-function xide-select-agent "xide")
(declare-function xide-undo-when-over "xide-undo")
(declare-function xide-check-ask "xide-check")
(declare-function xide-check-start "xide-check")
(declare-function xide-check-stop "xide-check")
(declare-function xide-check-line "xide-check")
(declare-function xide-check-report "xide-check")
(defvar xide-notify-function)

(defcustom xide-pipeline-default '(review test)
  "Stages offered by default when a pipeline starts.
A stage is a role or a list of roles that run in parallel."
  :group 'xide
  :type '(repeat (choice symbol (repeat symbol))))

(defcustom xide-pipeline-max-fixes 2
  "How many fix rounds a pipeline may take before it gives up."
  :group 'xide
  :type 'integer)

(defcustom xide-pipeline-report-limit 4000
  "Characters of each earlier report passed to the next stage."
  :group 'xide
  :type 'integer)

(defcustom xide-model-tiers
  '((claude-code (plan "claude-fable-5-2" high) (code "claude-opus-5-6" xhigh)
                 (review "claude-opus-5-6" high) (chore "claude-sonnet-5-6" medium))
    (anthropic (plan "claude-fable-5-2" high) (code "claude-opus-5-6" xhigh)
               (review "claude-opus-5-6" high) (chore "claude-sonnet-5-6" medium)))
  "Model and effort of each job tier, per provider.
Entries are (PROVIDER (TIER MODEL EFFORT)...).  Tiers: `plan' (plans,
designs, the final check of a mission), `code' (writing code, debugging,
merges), `review' (reviews and audits), `chore' (tests, docs, the rest).
A provider missing here, or a tier missing for it, uses the parent's
model and effort."
  :group 'xide
  :type '(alist :key-type symbol :value-type (repeat (list symbol string symbol))))

(defcustom xide-subagent-role-tiers
  '((review . review) (security . review) (debug . code)
    (test . chore) (docs . chore) (explain . chore) (btw . chore)
    (planner . plan) (verify . plan) (merge . code) (lead . chore)
    (custom . same))
  "Job tier of each subagent role (see `xide-model-tiers').
A role's own :tier in `xide-subagent-roles' wins over this.  A mission
worker takes the tier its plan item names."
  :group 'xide
  :type '(alist :key-type symbol :value-type symbol))

(defun xide-tier-model (provider tier)
  "(MODEL . EFFORT) of job TIER on PROVIDER, or nil (use the parent's).
The old tier names `mid' and `cheap' mean `review' and `chore'."
  (let* ((tier (pcase tier ('mid 'review) ('cheap 'chore) (_ tier)))
         (cell (and (not (eq tier 'same))
                    (assq tier (alist-get provider xide-model-tiers)))))
    (and cell (cons (nth 1 cell) (nth 2 cell)))))

;;;; Prompts

(defun xide-subagent--stage-roles ()
  "Roles that can be pipeline stages or picked as subagents (no :side ones)."
  (seq-remove (lambda (r) (plist-get (cdr r) :side)) xide-subagent-roles))

(defun xide-subagent--label (role)
  "Tag of ROLE, like REVIEW."
  (or (plist-get (alist-get role xide-subagent-roles) :label) (upcase (symbol-name role))))

(defun xide-pipeline--role-p (role)
  "Non-nil when ROLE can be a stage: that of a subagent, or the project's check."
  (or (eq role 'check) (assq role (xide-subagent--stage-roles))))

(defun xide-pipeline--on-fail (role)
  "What a FAIL of ROLE does: see `xide-subagent-roles'."
  (if (eq role 'check) 'parent (plist-get (alist-get role xide-subagent-roles) :on-fail)))

(defun xide-subagent--user-texts (agent)
  "User messages of AGENT, oldest first."
  (delq nil (mapcar (lambda (m) (and (eq (plist-get m :role) 'user) (plist-get m :text)))
                    (xide-agent-messages agent))))

(defun xide-subagent--changed-files (parent)
  "Lines \"path (+A -R)\" for files PARENT edited."
  (let (out)
    (maphash (lambda (path pl)
               (when-let* ((edits (plist-get pl :edits)))
                 (push (format "- %s (+%d -%d)%s" path
                               (apply #'+ (mapcar (lambda (e) (or (plist-get e :added) 0)) edits))
                               (apply #'+ (mapcar (lambda (e) (or (plist-get e :removed) 0)) edits))
                               (let ((ps (delete-dups (delq nil (mapcar (lambda (e) (plist-get e :purpose))
                                                                        edits)))))
                                 (if ps (format "  [%s]" (string-join ps ", ")) "")))
                       out)))
             (xide-agent-touched parent))
    (sort out #'string<)))

(defun xide-subagent-prompt (parent role &optional extra reports)
  "First message of a ROLE subagent of PARENT.
EXTRA is the user's own instructions, REPORTS a list of (LABEL VERDICT TEXT)."
  (let* ((spec (alist-get role xide-subagent-roles))
         (users (seq-remove (lambda (u) (string-prefix-p "Report from your " u))
                            (xide-subagent--user-texts parent)))
         (files (xide-subagent--changed-files parent)))
    (concat
     (format "You are the %s subagent of the XIDE agent \"%s\": one stage of a pipeline that checks and completes its work.\n"
             (xide-subagent--label role) (xide-agent-name parent))
     (format "You work in the same directory as the parent: %s\n" (xide-agent-root parent))
     "Other subagents may be working there at the same time: touch only what your job needs.\n\n"
     (if users
         (concat "The parent's task:\n" (xide-truncate (car users) 1500) "\n"
                 (if (cdr users)
                     (concat "\nIts latest instruction:\n" (xide-truncate (car (last users)) 800) "\n")
                   ""))
       "The parent has not been given a task yet.\n")
     "\n"
     (if files
         (concat "Files the parent changed:\n" (string-join files "\n") "\n")
       "The parent has not recorded edits.\n")
     "Run `git status` and `git diff` to see the exact changes.\n"
     (if reports
         (concat "\nReports from earlier stages:\n"
                 (mapconcat (lambda (r)
                              (format "--- %s (%s) ---\n%s\n" (nth 0 r)
                                      (pcase (nth 1 r) ('pass "PASS") ('fail "FAIL") (_ "no verdict"))
                                      (xide-truncate (nth 2 r) xide-pipeline-report-limit)))
                            reports ""))
       "")
     "\nYour job:\n" (plist-get spec :prompt) "\n"
     (if (and extra (not (string-empty-p extra)))
         (concat "\nInstructions from the user:\n" extra "\n")
       "")
     "\nEnd your reply with exactly one line: VERDICT: PASS or VERDICT: FAIL\n")))

;;;; Spawning

(defun xide-subagent--name (parent role)
  "Name for a new ROLE subagent of PARENT, like \"api/review-2\"."
  (let* ((label (downcase (xide-subagent--label role)))
         (taken (mapcar #'xide-agent-name xide--agents))
         (name (format "%s/%s" (xide-agent-name parent) label))
         (n 1))
    (while (member name taken)
      (setq name (format "%s/%s-%d" (xide-agent-name parent) label (cl-incf n))))
    name))

(defun xide-subagent--mode (parent role)
  "Mode for a ROLE subagent of PARENT."
  (let ((m (plist-get (alist-get role xide-subagent-roles) :mode)))
    (if (and m (not (eq m 'inherit))) m
      (let ((pm (xide-agent-mode parent)))
        ;; a subagent that has to act needs tools
        (if (memq pm '(chat plan)) 'edit pm)))))

(defun xide-subagent-tier (role)
  "Model tier of ROLE: cheap, mid or same."
  (or (plist-get (alist-get role xide-subagent-roles) :tier)
      (alist-get role xide-subagent-role-tiers)
      'same))

(defun xide-subagent-model (parent role &optional tier)
  "(MODEL . EFFORT) for a ROLE subagent of PARENT (TIER overrides the role's)."
  (or (xide-tier-model (xide-agent-provider parent) (or tier (xide-subagent-tier role)))
      (cons (xide-agent-model parent) (xide-agent-effort parent))))

(defun xide-subagent-spawn (parent role &optional extra reports)
  "Create a ROLE subagent of PARENT and send it its task.  Return it.
EXTRA and REPORTS go into its prompt (see `xide-subagent-prompt')."
  (let* ((me (xide-subagent-model parent role))
         (child (xide-agent-create
                 :name (xide-subagent--name parent role)
                 :provider (xide-agent-provider parent) :model (car me) :effort (cdr me)
                 :mode (xide-subagent--mode parent role)
                 :root (xide-agent-root parent) :home (xide-agent-home parent)
                 :project (xide-agent-project parent) :branch (xide-agent-branch parent)
                 :parent (xide-agent-id parent) :role role)))
    (xide-agent--emit parent 'info (format "Subagent %s started (%s)" (xide-agent-name child)
                                           (xide-model-label (car me))))
    (xide-agent-send child (xide-subagent-prompt parent role extra reports))
    child))

(defun xide-subagent--report-block (child)
  "CHILD's last report, headed by its role."
  (format "Report from your %s subagent (%s):\n\n%s"
          (xide-subagent--label (xide-agent-role child)) (xide-agent-name child)
          (xide-agent-last-report child)))

(defun xide-subagent-forward (children &optional note)
  "Send the last reports of CHILDREN (a subagent or a list) to their parent.
NOTE replaces the default request.  Return the parent."
  (let* ((children (if (listp children) children (list children)))
         (parent (or (xide-agent-parent-agent (car children))
                     (user-error "%s has no parent" (xide-agent-name (car children))))))
    (dolist (c children)
      (when (string-empty-p (xide-agent-last-report c))
        (user-error "%s has no report yet" (xide-agent-name c))))
    (xide-agent-send parent
                     (concat (mapconcat #'xide-subagent--report-block children "\n\n")
                             "\n\n"
                             (or note "Address the findings that need a fix, then summarize what you changed."))
                     ;; what the parent asks you meanwhile stays yours to answer
                     t)
    parent))

;;;; Pipeline engine
;;
;; State, in the parent's `pipeline' slot (a plist, saved with it):
;;   :status   running / done / failed / cancelled
;;   :stages   list of stages; a stage is a list of (ROLE . VERDICT) that
;;             run in parallel, VERDICT nil until that role ran
;;   :pos      index of the current stage
;;   :children alist ROLE -> subagent id (a role's subagent is reused)
;;   :await    alist AGENT-ID -> ARMED of the turns the pipeline waits
;;             for; ARMED once that agent was seen working
;;   :fixes    fix rounds taken
;;   :reports  latest (LABEL VERDICT TEXT) per role
;;   :phase    `parent' while waiting for the parent, `stage' while the
;;             stage's subagents run
;;   :edits    the parent's edit count when the pipeline last ran
;;   :note     why it stopped
;;   :check    how the project's check went last: a plist, see xide-check.el
;;   :by-hand  you asked for it, to see: nothing goes back to the parent
;;   :due      a turn changed files, and the automatic stages did not run yet
;;   :auto     it began by itself
;;   :unread   what it has sent the parent and waits in its queue
;;
;; In :await the project's check has the id `check'.

(defun xide-pipeline--get (parent key)
  (plist-get (xide-agent-pipeline parent) key))

(defun xide-pipeline--put (parent &rest kvs)
  (let ((pl (copy-sequence (xide-agent-pipeline parent))))
    (while kvs (setq pl (plist-put pl (pop kvs) (pop kvs))))
    (setf (xide-agent-pipeline parent) pl)
    (xide-agent-save-later parent)
    (xide-agent--emit parent 'pipeline)))

(defun xide-pipeline-running-p (parent)
  "Non-nil while PARENT's pipeline runs."
  (eq (xide-pipeline--get parent :status) 'running))

(defun xide-pipeline-normalize (stages)
  "STAGES as a list of role lists: (review (a b)) -> ((review) (a b))."
  (mapcar (lambda (s) (if (listp s) s (list s))) stages))

(defun xide-pipeline-format (stages)
  "STAGES as text, like review+security,test."
  (mapconcat (lambda (s) (mapconcat #'symbol-name (if (listp s) s (list s)) "+"))
             stages ","))

(defun xide-pipeline-parse (text)
  "Stages from TEXT like \"review+security, test\"."
  (delq nil (mapcar (lambda (part)
                      (let ((roles (mapcar #'intern (split-string part "[+ ]+" t))))
                        (if (cdr roles) roles (car roles))))
                    (split-string text "[,;]+" t "[ \t]+"))))

(defun xide-agent-edit-count (agent)
  "How many edits AGENT has made."
  (let ((n 0))
    (maphash (lambda (_k pl) (cl-incf n (length (plist-get pl :edits)))) (xide-agent-touched agent))
    n))

(defun xide-pipeline--await (parent agents)
  "Make PARENT's pipeline wait for the current or next turn of AGENTS.
One of them may be `check', the project's check."
  (xide-pipeline--put parent :await
                      (mapcar (lambda (a)
                                (if (eq a 'check) (list a)
                                  (cons (xide-agent-id a)
                                        (and (memq (xide-agent-status a) '(working waiting)) t))))
                              agents)))

(defun xide-pipeline-only-check-p (parent)
  "Non-nil when PARENT's pipeline is nothing but the project's check."
  (when-let* ((stages (xide-pipeline--get parent :stages)))
    (seq-every-p (lambda (stage) (equal (mapcar #'car stage) '(check))) stages)))

(defun xide-pipeline-start (parent stages &optional by-hand)
  "Run pipeline STAGES on PARENT's work.
A stage is a role, or a list of roles that run in parallel; the role
`check' is the project's own check.  BY-HAND: you want to see how that
goes, and a failure is not sent to PARENT."
  (when (xide-pipeline-running-p parent)
    (user-error "%s already runs a pipeline (cancel it first)" (xide-agent-name parent)))
  (let ((groups (xide-pipeline-normalize stages)))
    (unless groups (user-error "No stages"))
    (dolist (g groups)
      (dolist (r g)
        (unless (xide-pipeline--role-p r) (user-error "Unknown role: %s" r)))
      (unless (= (length g) (length (delete-dups (copy-sequence g))))
        (user-error "A role appears twice in one stage")))
    (setf (xide-agent-pipeline parent)
          (list :status 'running :stages (mapcar (lambda (g) (mapcar #'list g)) groups) :pos 0
                :children (xide-pipeline--get parent :children)
                :fixes 0 :reports nil :edits (xide-agent-edit-count parent) :by-hand by-hand :began (float-time)
                :last-check (or (xide-pipeline--get parent :check) (xide-pipeline--get parent :last-check))))
    (unless (xide-pipeline-only-check-p parent)
      (xide-agent--emit parent 'info (format "Pipeline: %s" (xide-pipeline-strip-text parent))))
    (if (memq (xide-agent-status parent) '(working waiting))
        ;; checks start when the parent's current turn ends
        (progn (xide-pipeline--put parent :phase 'parent)
               (xide-pipeline--await parent (list parent)))
      (xide-pipeline--run-stage parent))
    parent))

(defun xide-pipeline--child (parent role)
  "Live subagent PARENT's pipeline uses for ROLE."
  (xide-agent-by-id (alist-get role (xide-pipeline--get parent :children))))

(defun xide-pipeline--run-stage (parent)
  "Start every role of the current stage of PARENT's pipeline, in parallel."
  (let* ((pos (xide-pipeline--get parent :pos))
         (stage (nth pos (xide-pipeline--get parent :stages)))
         (reports (xide-pipeline--get parent :reports))
         agents)
    (dolist (cell (assq-delete-all 'check (copy-sequence stage)))
      (let* ((role (car cell))
             (child (xide-pipeline--child parent role)))
        (if (and child (not (memq (xide-agent-status child) '(working waiting))))
            (xide-agent-send child
                             (concat "The code may have changed since your last report.  Check again from scratch.\n\n"
                                     (xide-subagent-prompt parent role nil reports)))
          (setq child (xide-subagent-spawn parent role nil reports))
          (xide-pipeline--put parent :children
                              (cons (cons role (xide-agent-id child))
                                    (assq-delete-all role (copy-alist (xide-pipeline--get parent :children))))))
        (push child agents)))
    (when (assq 'check stage) (push 'check agents))
    (xide-pipeline--put parent :phase 'stage)
    (xide-pipeline--await parent (nreverse agents))
    (when (assq 'check stage)
      ;; it may make files, which are not the turn's: git sees those first
      (xide-undo-when-over parent (lambda (_) (xide-pipeline--check parent))))))

(defun xide-pipeline--stop (parent status note)
  "End PARENT's pipeline with STATUS and NOTE."
  (when (xide-pipeline--checks-p parent) (xide-check-stop parent))
  ;; what it has found, and PARENT has not read yet
  (setf (xide-agent-inputs parent) (seq-difference (xide-agent-inputs parent) (xide-pipeline--get parent :unread) #'eq))
  (xide-pipeline--put parent :status status :await nil :note note
                      :edits (xide-agent-edit-count parent))
  (let ((check (xide-pipeline-only-check-p parent)))
    ;; how the check went is said already
    (unless (and check (or (eq status 'done) (xide-pipeline--get parent :by-hand)))
      (xide-agent--emit parent 'info (if check (format "Check %s: %s" (if (eq status 'failed) "failed" "stopped") note)
                                       (format "Pipeline %s: %s - %s"
                                               (if (eq status 'done) "done" (symbol-name status))
                                               (xide-pipeline-strip-text parent) note)))
      (when (and (memq status '(done failed)) (bound-and-true-p xide-notify-function))
        (funcall xide-notify-function parent (if check (concat "check failed: " note) (format "pipeline %s: %s" status note)))))))

;;;; The project's check, a stage that is a command

(defvar xide-checks nil "The checks that run, or wait for their turn, oldest first: see xide-check.el.")

(defun xide-check-command (agent)
  "The command that checks the project of AGENT, or nil."
  (when-let* ((home (xide-agent-home agent))) (xide-project-get home :check)))

(defun xide-check-running-p (agent)
  "When the check of AGENT's work that runs now began, or nil."
  (seq-some (lambda (c) (and (eq (plist-get c :agent) agent) (plist-get c :process) (not (plist-get c :again)) (plist-get c :since)))
            xide-checks))

(defun xide-pipeline--checks-p (parent)
  "Non-nil while PARENT's pipeline waits for the project's check."
  (and (xide-pipeline-running-p parent) (assq 'check (xide-pipeline--get parent :await)) t))

(defun xide-pipeline--changed-since-p (parent time)
  "Non-nil when PARENT or a subagent of it has changed files since TIME."
  (seq-some (lambda (a)
              (or (seq-some (lambda (turn)
                              (and (> (plist-get turn :time) time) (or (plist-get turn :acted) (not (plist-get turn :open)))))
                            (xide-agent-turns a))
                  (catch 'yes
                    (maphash (lambda (_ pl)
                               (when (> (or (plist-get (car (last (plist-get pl :edits))) :time) 0) time) (throw 'yes t)))
                             (xide-agent-touched a)))))
            (cons parent (xide-agent-children parent))))

(defun xide-pipeline--check (parent)
  "Run the project's check, which PARENT's pipeline waits for."
  (when (and (memq parent xide--agents) (xide-pipeline--checks-p parent))
    (xide-check-start parent (lambda (how) (xide-pipeline--checked parent how)))))

(defun xide-pipeline--checked (parent how)
  "The project's check, which PARENT's pipeline waited for, is over: HOW it went."
  (xide-pipeline--put parent :check how :await (assq-delete-all 'check (copy-sequence (xide-pipeline--get parent :await))))
  (xide-agent--emit parent 'info (xide-check-line parent how))
  (when (xide-pipeline--get parent :by-hand) (message "%s: %s" (xide-agent-name parent) (xide-check-line parent how t)))
  (cond ((plist-get how :broken) (xide-pipeline--stop parent 'failed (concat "the check could not run: " (plist-get how :broken))))
        ((null (xide-pipeline--get parent :await)) (xide-pipeline--stage-ended parent))))

(defun xide-pipeline--hand-back (parent failed)
  "Send PARENT what the roles FAILED have found, for it to fix."
  (let ((children (mapcar (lambda (r) (xide-pipeline--child parent r)) (remq 'check failed)))
        (before (xide-agent-inputs parent)))
    (if (not (memq 'check failed)) (xide-subagent-forward children)
      (xide-agent-send parent
                       (string-join (cons (xide-check-report parent (xide-pipeline--get parent :check))
                                          (mapcar #'xide-subagent--report-block children))
                                    "\n\n")
                       t))
    (xide-pipeline--put parent :unread (seq-difference (xide-agent-inputs parent) before #'eq))))

(defun xide-pipeline--fix-round (parent failed)
  "PARENT fixes what the roles FAILED of the stage have found; then they run again."
  (let ((stages (xide-pipeline--get parent :stages)) (next (1+ (xide-pipeline--get parent :pos))))
    (xide-pipeline--put parent :fixes (1+ (xide-pipeline--get parent :fixes)) :pos next :phase 'parent
                        :stages (append (seq-take stages next) (list (mapcar #'list failed)) (seq-drop stages next)))
    (xide-pipeline--hand-back parent failed)
    (xide-pipeline--await parent (list parent))))

(defun xide-pipeline--stage-ended (parent)
  "Every turn PARENT's pipeline waited for has ended well: move on."
  (let* ((pos (xide-pipeline--get parent :pos))
         (stages (copy-tree (xide-pipeline--get parent :stages)))
         (stage (nth pos stages)))
    (if (eq (xide-pipeline--get parent :phase) 'parent)
        ;; the parent's turn or fix ended: now the stage
        (xide-pipeline--run-stage parent)
      (let ((reports (xide-pipeline--get parent :reports))
            failed)
        (dolist (cell stage)
          (let* ((check (and (eq (car cell) 'check) (xide-pipeline--get parent :check)))
                 (child (xide-pipeline--child parent (car cell)))
                 (v (cond (check (if (eql (plist-get check :code) 0) 'pass 'fail))
                          ((and child (xide-agent-verdict child)))
                          (t 'pass)))
                 (label (xide-subagent--label (car cell))))
            (setcdr cell v)
            (setq reports (append (seq-remove (lambda (r) (equal (car r) label)) reports)
                                  (list (list label v (cond (check (format "XIDE ran the project's check: `%s`." (plist-get check :command)))
                                                            (child (xide-agent-last-report child))
                                                            (t ""))))))
            (when (eq v 'fail) (push (car cell) failed))))
        (setq failed (nreverse failed))
        ;; what changed since the project's check, which there may not have
        ;; been yet, is checked in the end
        (when (and (null failed) (null (nthcdr (1+ pos) stages))
                   (let ((check (xide-pipeline--get parent :check)))
                     (and (or check (memq 'check (flatten-tree (xide-pipeline-auto parent))))
                          (xide-pipeline--changed-since-p
                           parent (or (plist-get check :since) (xide-pipeline--get parent :began) (float-time))))))
          (setq stages (append stages (list (list (list 'check))))))
        (xide-pipeline--put parent :stages stages :reports reports)
        (let* ((fixes (mapcar (lambda (r) (unless (xide-pipeline--get parent :by-hand) (xide-pipeline--on-fail r)))
                              failed))
               (rerun (mapcar #'list failed))
               (later (seq-drop stages (1+ pos))))
          (cond
           ((null failed)
            (if (null later)
                (xide-pipeline--stop parent 'done "all stages passed")
              (xide-pipeline--put parent :pos (1+ pos))
              (xide-pipeline--run-stage parent)))
           ((memq nil fixes)
            (xide-pipeline--stop parent 'failed
                                 (format "%s failed" (mapconcat #'xide-subagent--label failed ", "))))
           ((>= (xide-pipeline--get parent :fixes) xide-pipeline-max-fixes)
            (xide-pipeline--stop parent 'failed
                                 (format "%s still failing after %s"
                                         (mapconcat #'xide-subagent--label failed ", ")
                                         (xide-count xide-pipeline-max-fixes "fix round"))))
           ;; the parent fixes every finding, then the failed roles run again
           ((memq 'parent fixes) (xide-pipeline--fix-round parent failed))
           (t
            ;; the fixing roles run next, then the failed roles again
            (xide-pipeline--put parent :fixes (1+ (xide-pipeline--get parent :fixes))
                                :pos (1+ pos)
                                :stages (append (seq-take stages (1+ pos))
                                                (list (mapcar #'list (delete-dups fixes)))
                                                (list rerun) later))
            (xide-pipeline--run-stage parent))))))))

(defun xide-pipeline--on-event (agent event &rest args)
  "Advance pipelines waiting for AGENT (EVENT with ARGS)."
  (pcase event
    ('status
     (when (and (eq (car args) 'stopped) (xide-pipeline-running-p agent)) (xide-pipeline--halted agent))
     (let ((id (xide-agent-id agent)))
       (dolist (p xide--agents)
         (when-let* ((cell (and (xide-pipeline-running-p p)
                                (assoc id (xide-pipeline--get p :await)))))
           (pcase (car args)
             ((or 'working 'waiting)
              (unless (cdr cell)
                (xide-pipeline--put p :await
                                    (cons (cons id t)
                                          (assoc-delete-all id (copy-alist (xide-pipeline--get p :await)))))))
             ((and st (or 'done 'error 'stopped))
              (when (cdr cell)
                (let ((rest (assoc-delete-all id (copy-alist (xide-pipeline--get p :await)))))
                  (xide-pipeline--put p :await rest)
                  ;; leave the event handler before sending anything
                  (cond ((not (eq st 'done))
                         (xide-pipeline--soon p #'xide-pipeline--stop 'failed
                                              (format "%s ended with %s" (xide-agent-name agent) st)))
                        (rest)
                        ((and (eq p agent) (xide-pipeline--next-checks-p p))
                         (xide-undo-when-over p (lambda (did) (xide-pipeline--parent-ended p did))))
                        (t (xide-pipeline--soon p #'xide-pipeline--stage-ended)))))))))
       ;; a parent with an automatic pipeline that changed files this turn
       (when (and (memq (car args) '(done error stopped)) (xide-pipeline-auto agent))
         (if (xide-check-command agent)
             (xide-undo-when-over agent (lambda (did) (xide-pipeline--turn-over agent did)))
           (when (and (eq (car args) 'done) (xide-pipeline--edited-p agent))
             (run-at-time 0 nil #'xide-pipeline--auto-start agent))))))
    ;; what it checks is not there any more
    ((and 'undone (guard (and (not (plist-get (car args) :piece)) (not (nth 2 args))
                              (xide-pipeline--checks-p agent) (xide-pipeline-only-check-p agent))))
     (xide-pipeline--stop agent 'cancelled "its changes were taken back"))
    ((and 'unloaded (guard (xide-pipeline--checks-p agent))) (xide-check-stop agent))
    ('destroyed
     (when (xide-pipeline--checks-p agent) (xide-check-stop agent))
     (dolist (p xide--agents)
       (when (and (xide-pipeline-running-p p)
                  (assoc (xide-agent-id agent) (xide-pipeline--get p :await)))
         (xide-pipeline--stop p 'failed (format "%s was destroyed" (xide-agent-name agent))))))))

(add-hook 'xide-agent-event-functions #'xide-pipeline--on-event)

(defun xide-pipeline--soon (parent fn &rest args)
  "Call FN with PARENT and ARGS once the current event is handled.
Not when PARENT has gone by then, with the agent whose turn ended."
  (run-at-time 0 nil (lambda () (when (memq parent xide--agents) (apply fn parent args)))))

(defun xide-pipeline-auto (agent)
  "What runs after each turn in which AGENT changed files: stages, or nil.
First the project's check, if it has one, then what you chose for AGENT;
nothing for a subagent, a mission and the lead, and where you chose that."
  (let ((own (xide-agent-auto-pipeline agent)) (check (xide-check-command agent)))
    (cond ((or (eq own 'off) (not (or own check)) (xide-agent-parent agent) (xide-agent-mission agent)
               (eq (xide-agent-role agent) 'lead))
           nil)
          ((eq (and check t) (and (memq 'check (flatten-tree own)) t)) own)
          (check (cons 'check own))
          ;; the project has none any more
          (t (delq nil (mapcar (lambda (s) (if (listp s) (remq 'check s) (unless (eq s 'check) s))) own))))))

(defun xide-pipeline--edited-p (agent)
  "Non-nil when AGENT has edited files since its checks ran."
  (> (xide-agent-edit-count agent) (or (xide-pipeline--get agent :edits) 0)))

(defun xide-pipeline--auto-start (parent &optional stages)
  "Start PARENT's automatic pipeline unless something else started meanwhile.
STAGES: these instead."
  (when-let* (((memq parent xide--agents))
              ((eq (xide-agent-status parent) 'done))
              ((not (xide-pipeline-running-p parent)))
              (stages (or stages (xide-pipeline-auto parent))))
    (unless (equal stages '(check)) (xide-agent--emit parent 'info "Changes made: running the automatic pipeline"))
    (xide-pipeline-start parent stages)
    (xide-pipeline--put parent :auto t)))

(defun xide-pipeline--turn-over (agent did)
  "AGENT's turn is over, in a project with a check.
What its commands changed is checked as well as what it edited, but for
that alone no subagent starts.  DID: see `xide-undo-when-over'."
  (when (and (memq agent xide--agents) (not (xide-pipeline-running-p agent)))
    (let ((edited (xide-pipeline--edited-p agent)))
      (when (or edited (eq did 'changed) (xide-pipeline--get agent :due))
        ;; stopped, or at work again on a message that had waited: after that
        (if (not (eq (xide-agent-status agent) 'done)) (xide-pipeline--put agent :due t)
          (xide-pipeline--auto-start agent (unless edited '(check))))))))

(defun xide-pipeline--halted (parent)
  "PARENT was stopped: so is its pipeline.
Nothing goes on until you say so: no check that fails and no reviewer
has PARENT work again.  What was still to run on its work does so after
the next turn that PARENT ends by itself, if it runs by itself."
  (let* ((at-it (eq (xide-pipeline--get parent :phase) 'stage)) (due (and at-it (xide-pipeline--get parent :auto)))
         (alone (xide-pipeline-only-check-p parent)))
    ;; (what you run yourself is for you alone)
    (unless (and at-it (xide-pipeline--get parent :by-hand))
      (xide-pipeline--stop parent 'cancelled (format "%s was stopped" (xide-agent-name parent)))
      (when due (xide-pipeline--put parent :due t :edits (and alone (xide-agent-edit-count parent)))))))

(defun xide-pipeline--next-checks-p (parent)
  "Non-nil when the project's check runs once PARENT's turn is over."
  (and (eq (xide-pipeline--get parent :phase) 'parent)
       (assq 'check (nth (xide-pipeline--get parent :pos) (xide-pipeline--get parent :stages)))))

(defun xide-pipeline--parent-ended (parent did)
  "PARENT's turn is over, which the project's check has waited for.
DID: see `xide-undo-when-over'.  When PARENT only had something to say of
what failed, it would fail again."
  (when (and (memq parent xide--agents) (xide-pipeline-running-p parent) (xide-pipeline--next-checks-p parent)
             (null (xide-pipeline--get parent :await)))
    (if (and (null did) (> (xide-pipeline--get parent :fixes) 0)
             (equal (nth (xide-pipeline--get parent :pos) (xide-pipeline--get parent :stages)) '((check))))
        (xide-pipeline--stop parent 'failed (format "%s has changed nothing" (xide-agent-name parent)))
      (xide-pipeline--stage-ended parent))))

;;;; Display

(defun xide-pipeline-strip (parent)
  "PARENT's pipeline as a list of stages, each a list of (LABEL STATE).
STATE is pass, fail, running, parent (the parent's turn or fix comes
first) or pending."
  (let ((pos (xide-pipeline--get parent :pos))
        (running (xide-pipeline-running-p parent))
        (on-parent (assoc (xide-agent-id parent) (xide-pipeline--get parent :await)))
        (i -1))
    (mapcar (lambda (stage)
              (cl-incf i)
              (mapcar (lambda (cell)
                        (list (xide-subagent--label (car cell))
                              (cond ((cdr cell) (cdr cell))
                                    ((not (and running (= i pos))) 'pending)
                                    (on-parent 'parent)
                                    ;; (it may have to wait for its turn)
                                    ((and (eq (car cell) 'check) (not (xide-check-running-p parent))) 'pending)
                                    (t 'running))))
                      stage))
            (xide-pipeline--get parent :stages))))

(defun xide-pipeline-check-state (parent)
  "How the project's check of PARENT's work stands: (STATE . TEXT), or nil.
Only when its pipeline does nothing else, and not while PARENT goes on
after an earlier one.  STATE is running, pending, parent, pass, fail or
cancelled; TEXT says more of it."
  (when (xide-pipeline-only-check-p parent)
    (let ((how (xide-pipeline--get parent :check)) (fixes (xide-pipeline--get parent :fixes))
          (since (xide-check-running-p parent)))
      (pcase (xide-pipeline--get parent :status)
        ('running (cond (since (cons 'running (xide-format-duration (- (float-time) since))))
                        ((eq (xide-pipeline--get parent :phase) 'stage) '(pending . "waits for its turn"))
                        ((> fixes 0) (cons 'parent (format "fix %d/%d" fixes xide-pipeline-max-fixes)))
                        (t '(pending . "after this turn"))))
        ((guard (memq (xide-agent-status parent) '(working waiting))) nil)
        ('done (cons 'pass (xide-format-duration (plist-get how :took))))
        ('cancelled '(cancelled . "stopped"))
        (_ (cons 'fail (cond ((plist-get how :broken) "could not run")
                             ((plist-get how :stopped))
                             ((plist-get how :code) (format "exit %s" (plist-get how :code)))
                             (t (or (xide-pipeline--get parent :note) "")))))))))

(defun xide-check-doubt (agent &optional good)
  "What to say of the project's check before AGENT's work is merged, or nil.
With GOOD non-nil, also when it has passed."
  (if (xide-pipeline--checks-p agent) "Its check still runs"
    (when-let* ((how (or (xide-pipeline--get agent :check) (xide-pipeline--get agent :last-check)))
                (passed (if (eql (plist-get how :code) 0) 'yes 'no))
                ((or good (eq passed 'no))))
      (format "`%s` %s%s" (xide-truncate (xide-agent-flat (plist-get how :command)) 40)
              (cond ((eq passed 'yes) "passed") ((plist-get how :broken) "could not run on it") (t "failed on it"))
              (if (xide-pipeline--changed-since-p agent (or (plist-get how :since) 0)) ", before its last changes" "")))))

(defun xide-check-prompt (agent)
  "What AGENT is told of the project's check, if that runs by itself; else nil."
  (when (memq 'check (flatten-tree (xide-pipeline-auto agent)))
    (format "After each turn in which you change files, XIDE itself runs `%s` and sends you the end of the output \
if it fails.  You need not run all of it yourself; run single tests where they help you."
            (xide-check-command agent))))

(defun xide-pipeline-strip-text (parent)
  "PARENT's pipeline as plain text, like REVIEW ✔ + SECURITY ✔ → TEST ✗."
  (mapconcat (lambda (stage)
               (mapconcat (lambda (s) (format "%s %s" (car s)
                                              (pcase (cadr s) ('pass "✔") ('fail "✗") ('running "…")
                                                     ('parent "⟲") (_ "○"))))
                          stage " + "))
             (xide-pipeline-strip parent) " → "))

;;;; Commands

(defun xide--agent-here ()
  "The agent at point, in the fleet, or else the focused one."
  (or (get-text-property (point) 'xide-sub) (get-text-property (point) 'xide-agent) (xide-active-agent)
      (user-error "No agent selected")))

(defun xide--pipeline-target ()
  "The agent a pipeline command works on: the one at point in the
fleet, or the focused one; a subagent stands for its parent."
  (let ((a (xide--agent-here)))
    (or (xide-agent-parent-agent a) a)))

(defun xide--read-role (prompt)
  "Choose a subagent role with PROMPT."
  (xide-read-choice prompt
                    (mapcar (lambda (r)
                              (list (symbol-name (car r)) (car r)
                                    (format "%-5s %s" (xide-subagent-tier (car r)) (plist-get (cdr r) :doc))))
                            (xide-subagent--stage-roles))))

(defun xide--check-stages (stages)
  "Signal an error unless every role in STAGES exists."
  (dolist (r (flatten-tree stages))
    (unless (xide-pipeline--role-p r) (user-error "Unknown role: %s" r)))
  stages)

(defun xide--read-stages (prompt default)
  "Read pipeline stages with PROMPT; DEFAULT is a stage list."
  (let* ((def (xide-pipeline-format default))
         (text (read-string (format "%s (roles: check %s; a+b runs in parallel) [%s]: "
                                    prompt (mapconcat (lambda (r) (symbol-name (car r)))
                                                      (xide-subagent--stage-roles) " ")
                                    def)
                            nil nil def)))
    (xide--check-stages (xide-pipeline-parse text))))

(defun xide-spawn-subagent (parent role &optional extra)
  "Start a ROLE subagent for PARENT, with your EXTRA instructions."
  (interactive
   (let* ((parent (xide--pipeline-target))
          (role (xide--read-role (format "Subagent for %s" (xide-agent-name parent)))))
     (list parent role
           (read-string (if (eq role 'custom) "Instructions: " "Extra instructions (optional): ")))))
  (when (and (eq role 'custom) (string-empty-p (or extra "")))
    (user-error "A custom subagent needs instructions"))
  (let ((child (xide-subagent-spawn parent role extra)))
    (when (called-interactively-p 'any) (xide-select-agent child))
    child))

(defun xide-run-pipeline (parent stages)
  "Run a pipeline of subagent STAGES on PARENT's work."
  (interactive
   (let ((parent (xide--pipeline-target)))
     (list parent (xide--read-stages (format "Pipeline for %s" (xide-agent-name parent))
                                     (let ((auto (xide-pipeline-auto parent)))
                                       (if (equal auto '(check)) (cons 'check xide-pipeline-default)
                                         (or auto xide-pipeline-default)))))))
  (when (memq 'check (flatten-tree stages))
    (or (xide-check-command parent) (xide-check-ask (xide-agent-home parent))
        (user-error "%s has no check command" (xide-project-name (xide-agent-home parent)))))
  (xide-pipeline-start parent stages)
  (message "Pipeline on %s: %s" (xide-agent-name parent) (xide-pipeline-strip-text parent)))

(defconst xide-pipeline-presets
  '("review" "review,test" "review+security,test" "review+security,test,docs")
  "Stage lists offered when choosing an automatic pipeline.")

(defun xide-set-auto-pipeline (parent stages)
  "Run pipeline STAGES automatically after each turn in which PARENT
changes files.  STAGES nil turns it off.  Where the project has a check
of its own, that comes first, unless you turn all of it off."
  (interactive
   (let* ((parent (xide--pipeline-target))
          (cur (xide-pipeline-auto parent))
          (check (xide-check-command parent))
          (choice (xide--read-row
                   (format "Automatic pipeline for %s (now %s)" (xide-agent-name parent)
                           (if cur (xide-pipeline-format cur) "off"))
                   (mapcar #'list (append '("off") (when check '("check"))
                                          (mapcar (lambda (p) (if check (concat "check," p) p)) xide-pipeline-presets)
                                          '("custom...")))
                   t (cond ((not check) (if cur "off" (xide-pipeline-format xide-pipeline-default)))
                           ((not cur) "check")
                           ((equal cur '(check)) (xide-pipeline-format (cons 'check xide-pipeline-default)))
                           (t "check")))))
     (list parent
           (cond ((equal choice "off") nil)
                 ((equal choice "custom...") (xide--read-stages "Stages" (or cur xide-pipeline-default)))
                 (t (xide-pipeline-parse choice))))))
  (xide--check-stages stages)
  (setf (xide-agent-auto-pipeline parent) (or stages (and (xide-check-command parent) 'off)))
  ;; only changes made from now on trigger it
  (xide-pipeline--put parent :edits (xide-agent-edit-count parent) :due nil)
  (let ((now (if-let* ((auto (xide-pipeline-auto parent))) (xide-pipeline-format auto) "off")))
    (xide-agent--emit parent 'info (format "Automatic pipeline: %s" now))
    (xide-agent--emit parent 'status (xide-agent-status parent) (xide-agent-detail parent))
    (message "%s: automatic pipeline %s" (xide-agent-name parent) now)))

(defun xide-pipeline-cancel (parent)
  "Cancel PARENT's pipeline; its subagents stay."
  (interactive (list (xide--pipeline-target)))
  (unless (xide-pipeline-running-p parent)
    (user-error "%s runs no pipeline" (xide-agent-name parent)))
  (xide-pipeline--stop parent 'cancelled "cancelled by you"))

(defun xide-forward-report (child)
  "Send subagent CHILD's last report to its parent."
  (interactive
   (list (let ((a (or (get-text-property (point) 'xide-agent) (xide-active-agent))))
           (if (and a (xide-agent-parent a)) a
             (user-error "Select a subagent")))))
  (let ((parent (xide-subagent-forward child)))
    (message "Sent %s's report to %s" (xide-agent-name child) (xide-agent-name parent))))

;;;; Side questions (/btw)
;;
;; "/btw QUESTION" in a chat asks something on the side: a read-only
;; `btw' subagent answers it while the agent carries on, and nothing of
;; it enters the agent's own conversation.  With Claude Code the side
;; thread starts as a fork of the agent's session, so it knows everything
;; the agent knows; other providers get the recent conversation as text.

(defcustom xide-btw-context-limit 12000
  "Characters of the agent's conversation given to a /btw side thread
when its session cannot be forked (providers other than Claude Code)."
  :group 'xide
  :type 'integer)

(defun xide-btw--context (parent)
  "PARENT's recent conversation as text, oldest first, at most
`xide-btw-context-limit' characters."
  (let ((left xide-btw-context-limit) parts)
    (catch 'full
      (dolist (m (reverse (xide-agent-messages parent)))
        (let ((role (plist-get m :role))
              (tx (string-trim (or (plist-get m :text) ""))))
          (when (and (memq role '(user assistant)) (not (string-empty-p tx)))
            (let ((s (format "[%s] %s" (if (eq role 'user) "user" "agent") tx)))
              (when (> (length s) left)
                (when (> left 200)
                  (push (concat "[…] " (substring s (- (length s) left))) parts))
                (throw 'full nil))
              (setq left (- left (length s)))
              (push s parts))))))
    (string-join parts "\n\n")))

(defun xide-btw-prompt (parent question &optional forked)
  "First message of a /btw side thread of PARENT asking QUESTION.
FORKED: the thread continues a copy of PARENT's session."
  (let ((ctx (and (not forked) (xide-btw--context parent))))
    (concat
     ;; never start with "/": Claude Code would take it for a slash command
     ;; (it has a /btw of its own) and end the turn without asking the model
     (format "Side question (/btw) from the user about the work of the XIDE agent \"%s\". "
             (xide-agent-name parent))
     (if forked
         "You are a copy of its session, started only to answer this; the agent itself carries on with its task in parallel.\n"
       (concat "The agent carries on with its task in parallel.\n"
               (format "You work in its directory: %s\n" (xide-agent-root parent))
               (if (and ctx (not (string-empty-p ctx)))
                   (concat "\nIts conversation so far (most recent last):\n" ctx "\n")
                 "")))
     "\n" (plist-get (alist-get 'btw xide-subagent-roles) :prompt) "\n"
     "\nQuestion:\n" question)))

(defun xide-btw-spawn (parent question)
  "Start a /btw side thread of PARENT answering QUESTION.  Return it.
A finished earlier side thread of PARENT is removed first."
  (dolist (c (xide-agent-children parent))
    (when (and (eq (xide-agent-role c) 'btw)
               (not (memq (xide-agent-status c) '(working waiting))))
      (xide-agent-destroy c)))
  (let* ((me (xide-subagent-model parent 'btw))
         (fork (and (xide-agent-cc-p parent) (xide-agent-session parent)))
         (child (xide-agent-create
                 :name (xide-subagent--name parent 'btw)
                 :provider (xide-agent-provider parent) :model (car me) :effort (cdr me)
                 :mode (xide-subagent--mode parent 'btw)
                 :root (xide-agent-root parent) :home (xide-agent-home parent)
                 :project (xide-agent-project parent) :branch (xide-agent-branch parent)
                 :parent (xide-agent-id parent) :role 'btw)))
    (when fork
      (setf (xide-agent-cc child) (plist-put (xide-agent-cc child) :fork-from fork)))
    (xide-agent-send child (xide-btw-prompt parent question fork))
    child))

(provide 'xide-pipeline)
;;; xide-pipeline.el ends here
