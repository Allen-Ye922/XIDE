;;; xide-agent.el --- Agents: tool loop, approvals, change tracking  -*- lexical-binding: t; -*-

;;; Commentary:
;; An agent is a conversation with one model plus a set of tools that act
;; on a project directory.  The loop is fully asynchronous:
;;
;;   user text -> stream model turn -> tool calls? -> (approval?) -> run
;;   tools (async processes) -> stream next turn ... -> done / waiting
;;
;; Every edit is recorded with the file, line, enclosing symbol and the
;; `purpose' (feature label) the model supplies, which feeds the project
;; map panel.  UI modules subscribe to `xide-agent-event-functions'.

;;; Code:

(require 'xide-core)
(require 'xide-provider)

(defcustom xide-modes
  '((chat . "Chat only - no tools")
    (plan . "Plan - read-only exploration, no changes")
    (edit . "Supervised - edits and commands need approval")
    (auto . "Autopilot - edits applied, commands need approval")
    (smart . "Smart - Claude Code's safety check runs safe actions, asks for risky ones")
    (yolo . "Full auto - every edit and command runs without asking"))
  "Agent modes and their descriptions."
  :group 'xide
  :type '(alist :key-type symbol :value-type string))

(defcustom xide-safe-modes '(chat plan edit auto smart)
  "Modes `xide-cycle-mode' steps through; others are picked explicitly."
  :group 'xide
  :type '(repeat symbol))

(defcustom xide-efforts
  '((nil . "model default")
    (low . "fastest, fewest tokens - quick questions")
    (medium . "balanced")
    (high . "thorough - most coding work")
    (xhigh . "extra thorough - hard bugs, long tasks")
    (max . "everything it has - heaviest on quota"))
  "Effort levels: how hard the model thinks, and so how many tokens it uses."
  :group 'xide
  :type '(alist :key-type symbol :value-type string))

(defcustom xide-default-effort nil
  "Effort for new agents: nil (model default) or a key of `xide-efforts'."
  :group 'xide
  :type '(choice (const nil) symbol))

(defcustom xide-default-mode 'edit
  "Mode for new agents."
  :group 'xide
  :type 'symbol)

(defcustom xide-default-provider 'claude-code
  "Provider for new agents.
`claude-code' uses your Claude subscription through the Claude Code CLI."
  :group 'xide
  :type 'symbol)

(defcustom xide-default-model "default"
  "Model for new agents (\"default\" lets Claude Code choose for your plan)."
  :group 'xide
  :type 'string)

(defcustom xide-auto-approve-shell nil
  "When non-nil, `auto' mode runs shell commands without asking."
  :group 'xide
  :type 'boolean)

(defcustom xide-max-tool-rounds 60
  "Maximum model<->tool round trips per user message before pausing."
  :group 'xide
  :type 'integer)

(defcustom xide-shell-timeout 180
  "Seconds before a shell command run by an agent is killed."
  :group 'xide
  :type 'integer)

(defcustom xide-tool-output-limit 30000
  "Maximum characters of tool output sent back to the model."
  :group 'xide
  :type 'integer)

(defcustom xide-agents-use-language-server t
  "Let agents ask the language servers that run in your Emacs.
When you work on a project with eglot or lsp-mode, its agents can ask
there where a symbol is defined, what uses it, and what is wrong in a
file.  They only look, so they never ask you; XIDE starts no server."
  :group 'xide
  :type 'boolean)

(defcustom xide-system-prompt-extra nil
  "Extra text appended to every agent system prompt."
  :group 'xide
  :type '(choice (const nil) string))

(defconst xide-read-only-refusal
  "Refused: this subagent is read-only and must not modify files.  Report the change you would make instead."
  "Tool result for a write attempted by a read-only subagent.")

(defvar xide-agent-event-functions nil
  "Abnormal hook run with (AGENT EVENT &rest ARGS).
EVENTS: status, user, begins, assistant-start, text, thinking, tool-start,
assistant-end, tool-call, tool-result, step, approval, question, touched,
background, wake, info, error, unsent, kept, undone, destroyed, unloaded.")

(cl-defstruct (xide-agent (:constructor xide-agent--create) (:copier nil))
  id name provider model mode root
  (status 'idle) detail
  history                  ; its messages, or the file they are in: see `xide-agent-messages'
  proc                     ; current curl / tool process
  (gen 0)                  ; bumped on stop; stale callbacks are ignored
  queue                    ; tool calls not yet executed this round
  results                  ; tool results of this round (newest first)
  asked                    ; question from ask_user in this round
  (touched (make-hash-table :test #'equal)) ; relpath -> plist
  features                 ; ((PURPOSE . (RELPATH ...)) ...) in order
  focus                    ; relpath the agent touched last
  created updated turn-start
  (tokens-in 0) (tokens-out 0) (cost 0.0)
  inputs                   ; what waits for the end of its turn: see `xide-agent--queue-input'
  allow                    ; what you always allow: tool names, and files (see `xide-agent--guard')
  (rounds 0)
  spark                    ; output tokens of recent responses (newest last)
  worktree                 ; worktree dir XIDE created for this agent, if any
  project                  ; project name (main repository for worktrees)
  branch                   ; git branch the agent works on
  home                     ; root of the XIDE project the agent belongs to
  session                  ; Claude Code session id (subscription agents)
  effort                   ; nil or a key of `xide-efforts'
  tasks                    ; the agent's task list: plists (:id :subject :status)
  ctx                      ; tokens in the context window at the last request
  ctx-window               ; size of the model's context window, when known
  parent                   ; id of the agent this one is a subagent of
  role                     ; subagent role, a key of `xide-subagent-roles'
  pipeline                 ; pipeline state of a parent agent (see xide-pipeline.el)
  auto-pipeline            ; stages run automatically after turns that change files
  mission                  ; mission state of a planner agent (see xide-mission.el)
  turns                    ; what its last turns changed: see xide-undo.el
  remarks                  ; what you have to say of its changes: see xide-review.el
  unsent                   ; what you wrote it and it was not given, until its input box has that
  known-verdict            ; saved with the history: see `xide-agent-verdict'
  cc                       ; Claude Code runtime state (not saved)
  net                      ; what this turn waits for: see `xide-agent--offline', `xide-agent--hold'
  (holds 0))               ; how often it went on by itself after a usage limit (neither is saved)

(defun xide-agent-messages (agent)
  "The conversation of AGENT: neutral messages, oldest first.
That of an agent from an earlier session is read from its file when it
is first asked for.  Most are not looked at in a session: they cost
neither the time to read them all when XIDE opens, nor the memory."
  (declare (gv-setter (lambda (msgs) `(setf (xide-agent-history ,agent) ,msgs))))
  (if (xide-agent--unread-p agent) (xide-agent--read-history agent)
    (xide-agent-history agent)))

(defun xide-agent--unread-p (agent)
  "Non-nil while AGENT's conversation, which is not empty, is in its file only."
  (stringp (xide-agent-history agent)))

(defvar xide-agent--ticks (make-hash-table :test #'eq :weakness 'key)
  "Agent -> count of its events, streamed text not counted.")

(defun xide-agent-tick (agent)
  "A number that changes whenever AGENT's state may have, for caches of
what is drawn from it.  Streamed text alone does not change it."
  (gethash agent xide-agent--ticks 0))

(defun xide-agent--emit (agent event &rest args)
  "Run event hooks for AGENT."
  (unless (memq event '(text thinking))
    (puthash agent (1+ (gethash agent xide-agent--ticks 0)) xide-agent--ticks))
  ;; a panel that fails to show something must not hold up the agent
  (run-hook-wrapped 'xide-agent-event-functions
                    (lambda (f)
                      (condition-case-unless-debug err (apply f agent event args)
                        (error (message "XIDE: %s failed at %s: %s" f event (error-message-string err))))
                      nil)))

;; The reply being written, as far as it has come, until it is in the
;; agent's messages: the phones show it.

(defvar xide-agent--pieces (make-hash-table :test #'eq :weakness 'key)
  "Agent -> the pieces of the reply it is writing, newest first.")

(defun xide-agent--wrote (agent s)
  "AGENT's reply goes on with S."
  (unless (string-empty-p s) (push s (gethash agent xide-agent--pieces)))
  (xide-agent--emit agent 'text s))

(defun xide-agent-text-so-far (agent)
  "The reply AGENT is writing, joined; \"\" when it writes none."
  (mapconcat #'identity (reverse (gethash agent xide-agent--pieces)) ""))

(defun xide-agent--text-over (agent)
  "What AGENT was writing is in its messages now, or given up."
  (remhash agent xide-agent--pieces))

(defun xide-agent--fail (agent err)
  "AGENT's turn ends with the error ERR, a string."
  (xide-agent--emit agent 'error err)
  ;; the panels have one line for it
  (xide-agent--set-status agent 'error (xide-truncate (replace-regexp-in-string "[ \t\n]+" " " err) 80)))

(defmacro xide-agent--or-fail (agent &rest body)
  "Go on with AGENT's turn: BODY.  An error in it ends the turn.
In a process's sentinel nobody else would see it, and the agent would
look busy for ever."
  (declare (indent 1) (debug t))
  `(condition-case-unless-debug err (progn ,@body)
     (error (xide-agent--fail ,agent (error-message-string err)))))

(defun xide-agent--set-status (agent status &optional detail)
  "Set AGENT STATUS with optional DETAIL."
  (setf (xide-agent-status agent) status
        (xide-agent-detail agent) detail
        (xide-agent-updated agent) (float-time))
  (xide-agent--emit agent 'status status detail)
  (xide-agent-save-later agent))

(defun xide-agent-work-dir (agent)
  "The folder that AGENT's work is in.
That of a mission's planner is what the mission has put together so far."
  (let ((together (cdr (plist-get (xide-agent-mission agent) :integrate))))
    (if (and together (file-directory-p together)) (file-name-as-directory together) (xide-agent-root agent))))

;; What a Claude Code agent has running in the background is kept by
;; xide-claude-code.el, see "Work in the background" there.

(defun xide-agent-background (agent)
  "What AGENT has running in the background, oldest first.
Plists: :what it is, :command if it is a command, no subagent, :since when."
  (plist-get (xide-agent-cc agent) :background))

(defun xide-agent-sent-out-p (agent)
  "Non-nil while only what AGENT sent out is at work, and its model rests.
A message to AGENT need not wait then.  (Where its turn itself waits, for
the network or a usage limit, it does: that turn comes first.)"
  (and (memq (xide-agent-look agent) '(working waiting))
       (plist-get (xide-agent-cc agent) :over)))

(defun xide-agent-left-p (agent)
  "Non-nil when AGENT is through, and a command that it started still runs."
  (and (xide-agent-background agent) (not (memq (xide-agent-status agent) '(working waiting)))))

(defun xide-agent-background-names (agent)
  "The names of what AGENT has running in the background, as one string."
  (mapconcat (lambda (b) (plist-get b :what)) (xide-agent-background agent) ", "))

(defun xide-agent-background-text (agent)
  "What AGENT has running in the background, in a few words, or nil."
  (when-let* ((bs (xide-agent-background agent)))
    (let ((n (length bs)) (commands (seq-every-p (lambda (b) (plist-get b :command)) bs)))
      (concat (if (> n 1) (format "%d " n) "")
              (cond ((not commands) "in the background: ") ((> n 1) "still run: ") (t "still runs: "))
              (xide-agent-background-names agent)))))

(defun xide-agent-doing (agent)
  "What AGENT, which is at work, does now, in a few words."
  (or (and (xide-agent-sent-out-p agent) (xide-agent-background-text agent))
      (xide-agent-current-task agent)
      (xide-agent-detail agent) ""))

(defun xide-agent-elapsed (agent)
  "Seconds since the current turn started (or since last update)."
  (- (float-time) (or (if (eq (xide-agent-status agent) 'working)
                          (xide-agent-turn-start agent)
                        (xide-agent-updated agent))
                      (float-time))))

;;;; Tools

(defun xide--schema (props required)
  "JSON schema object with PROPS alist and REQUIRED names."
  `((type . "object") (properties . ,props) (required . ,(vconcat required))))

(defconst xide--tools
  (list
   (list "read_file" "Read a text file of the project. Returns lines prefixed with line numbers."
         (xide--schema '((path (type . "string") (description . "Path relative to the project root"))
                         (offset (type . "integer") (description . "1-based first line (optional)"))
                         (limit (type . "integer") (description . "Maximum lines, default 2000")))
                       '("path"))
         'read)
   (list "list_files" "List files tracked in the project (respects .gitignore)."
         (xide--schema '((path (type . "string") (description . "Sub directory, default the root")))
                       nil)
         'read)
   (list "grep" "Search file contents with an extended regular expression."
         (xide--schema '((pattern (type . "string") (description . "Regex"))
                         (path (type . "string") (description . "Sub directory or file, optional")))
                       '("pattern"))
         'read)
   (list "edit_file" "Replace exactly one occurrence of old_string with new_string in a file."
         (xide--schema '((path (type . "string"))
                         (old_string (type . "string") (description . "Exact text to replace; must be unique in the file"))
                         (new_string (type . "string"))
                         (purpose (type . "string") (description . "Short label of the feature/behavior this change implements. Reuse the same label for all edits of one feature.")))
                       '("path" "old_string" "new_string" "purpose"))
         'write)
   (list "write_file" "Create or overwrite a file with the given content."
         (xide--schema '((path (type . "string"))
                         (content (type . "string"))
                         (purpose (type . "string") (description . "Short label of the feature this file implements")))
                       '("path" "content" "purpose"))
         'write)
   (list "run_shell" "Run a shell command in the project root (tests, builds, git...)."
         (xide--schema '((command (type . "string"))
                         (purpose (type . "string") (description . "Why you run it")))
                       '("command" "purpose"))
         'shell)
   (list "ask_user" "Ask the user a question and stop until they answer."
         (xide--schema '((question (type . "string"))) '("question"))
         'ask))
  "Tool definitions: (NAME DESCRIPTION SCHEMA KIND).")

(defvar xide-lead--tools)
(declare-function xide-lead-tools "xide-lead")
(declare-function xide-lead-call "xide-lead")
(declare-function xide-lead-system-prompt "xide-lead")

;; xide-code.el is loaded where there is a language server, a moment
;; after it came: what it tells by itself is heard from then on.
(defvar xide-code--tools)
(autoload 'xide-code-tools "xide-code")
(autoload 'xide-code-call "xide-code")
(autoload 'xide-code-instructions "xide-code")
(dolist (client '(eglot lsp-mode))
  (with-eval-after-load client
    (run-with-idle-timer 0.5 nil (lambda () (when xide-agents-use-language-server (require 'xide-code nil t))))))

(defun xide-agent--own-tools (agent)
  "The tools that AGENT has besides the usual ones: (NAME DESC SCHEMA KIND).
Those of a project's lead in its mode (xide-lead.el); for others those
that ask a language server, where one runs (xide-code.el)."
  (cond ((eq (xide-agent-role agent) 'lead) (and (fboundp 'xide-lead-tools) (xide-lead-tools agent)))
        ((eq (xide-agent-mode agent) 'chat) nil)
        ((and xide-agents-use-language-server (or (featurep 'eglot) (featurep 'lsp-mode)))
         (xide-code-tools agent))))

(defun xide-agent--call-own (agent name args done)
  "Run NAME, one of AGENT's own tools, with ARGS; call DONE with (RESULT ERRORP).
That may be later, or never when the turn is over by then."
  (funcall (if (eq (xide-agent-role agent) 'lead) #'xide-lead-call #'xide-code-call) agent name args done))

(defun xide-agent--tools (agent)
  "Tool specs (NAME DESC SCHEMA) available to AGENT in its mode."
  (let ((kinds (pcase (xide-agent-mode agent)
                 ('chat nil)
                 ('plan '(read ask))
                 (_ (if (xide-agent-read-only-p agent) '(read shell ask)
                      '(read write shell ask))))))
    (mapcar (lambda (tl) (seq-take tl 3))
            (append (seq-filter (lambda (tl) (memq (nth 3 tl) kinds)) xide--tools)
                    (xide-agent--own-tools agent)))))

(defun xide-agent--tool-kind (name)
  "Kind symbol of tool NAME: the lead's tools are `read' or `act'."
  (nth 3 (or (assoc name xide--tools)
             (and (boundp 'xide-lead--tools) (assoc name xide-lead--tools))
             (and (boundp 'xide-code--tools) (assoc name xide-code--tools)))))

(defun xide-agent--needs-approval (agent call)
  "Non-nil when CALL by AGENT must be approved by the user."
  (let ((name (plist-get call :name)))
    (and (not (eq (xide-agent-mode agent) 'yolo))
         (or (xide-agent--guard agent call)
             (and (not (member name (xide-agent-allow agent)))
                  (not (and (equal name "run_shell")
                            (xide-agent-shell-ok-p agent (alist-get 'command (plist-get call :input)))))
                  (pcase (xide-agent--tool-kind name)
                    ('write (eq (xide-agent-mode agent) 'edit))
                    ('shell (not (and (memq (xide-agent-mode agent) '(auto smart)) xide-auto-approve-shell)))
                    ;; the lead acting on other agents: always yours to approve
                    ('act t)
                    (_ nil)))))))

(defconst xide-agent--command-files
  "\\(?:\\`\\|/\\)\\(?:\\.git\\|\\.claude\\|\\.mcp\\.json\\)\\(?:/\\|\\'\\)"
  "Files of a project that hold commands which git and Claude Code run.")

(defun xide-agent--guard (agent call)
  "Why the file that CALL of AGENT names is no ordinary one, or nil.
The answer is (FILE . WHY).  Such a call is asked about also where
others of its kind are not, in every mode but yolo, until you always
allow that very file."
  (let* ((in (plist-get call :input)) (name (plist-get call :name)) (cc (plist-get call :cc-request))
         (write (or (equal name "NotebookEdit") (eq (xide-agent--tool-kind name) 'write)))
         (path (or (alist-get 'path in) (alist-get 'notebook_path in)))
         (root (xide-agent-root agent))
         (file (and (stringp path)
                    ;; what Claude Code reads is never asked about; XIDE's own
                    ;; tools refuse a path that itself says it leads out
                    (if cc (and write (expand-file-name path root))
                      (ignore-errors (xide-agent--path agent path)))))
         (why (ignore-errors            ; links in a circle: nothing to open
                (cond ((not file) nil)
                      ;; a repository can hold a link to any file of yours
                      ((not (xide--in-dir-p file root)) "outside the project")
                      ((and write (let ((case-fold-search t))
                                    (string-match-p xide-agent--command-files
                                                    (file-relative-name (file-truename file)
                                                                        (file-truename root)))))
                       "programs take commands from it")
                      (cc (plist-get call :cc-reason))))))
    (and why (not (member file (xide-agent-allow agent))) (cons file why))))

(defun xide-agent--refusal (agent call)
  "Why AGENT may not make CALL at all, or nil.
A reply may still ask for what the agent's mode offered when it began."
  (let ((name (plist-get call :name)))
    (cond
     ;; no tool at all: `xide-agent--exec' says so
     ((not (xide-agent--tool-kind name)) nil)
     ((assoc name (xide-agent--tools agent)) nil)
     ((memq (xide-agent-mode agent) '(chat plan))
      (format "Not done: %s is not available in %s mode, which the user chose meanwhile."
              name (xide-agent-mode agent)))
     (t xide-read-only-refusal))))

(defun xide-agent--system-prompt (agent)
  "System prompt for AGENT."
  (if (and (eq (xide-agent-role agent) 'lead) (fboundp 'xide-lead-system-prompt))
      (concat (xide-lead-system-prompt agent) (or xide-system-prompt-extra ""))
  (concat
   "You are an autonomous software engineering agent running inside XIDE, "
   "a lightweight IDE built on Emacs.\n"
   "Project root: " (xide-agent-root agent) " (tool paths are relative to it).\n"
   "Mode: " (symbol-name (xide-agent-mode agent)) " - "
   (alist-get (xide-agent-mode agent) xide-modes) "\n\n"
   (pcase (xide-agent-mode agent)
     ('chat "You have no tools in this mode; answer directly.\n")
     ('plan "You may only read and search. Investigate, then present a concrete plan; do not try to modify anything.\n")
     (_ (concat
         "Guidelines:\n"
         "- Look before you edit: use list_files, grep and read_file.\n"
         "- Prefer edit_file with a unique old_string; use write_file only for new files or full rewrites.\n"
         "- Every edit_file / write_file call needs `purpose`: a short label of the feature or behavior "
         "the change implements (e.g. \"token refresh\", \"dark mode toggle\"). Use the identical label "
         "for all edits that belong to the same feature; the IDE groups changes by it.\n"
         "- Some actions need the user's approval; a denied action comes back as an error - adapt, do not retry blindly.\n"
         "- When you need a decision from the user, call ask_user.\n"
         (if-let* ((check (and (fboundp 'xide-check-prompt) (xide-check-prompt agent)))) (concat "- " check "\n") ""))))
   "- Keep prose concise: the user reads you in a narrow Emacs panel. "
   "Reply in the language the user writes in.\n"
   (or xide-system-prompt-extra ""))))

;;;; Paths & files

(defun xide-agent--path (agent path)
  "Absolute path for PATH inside AGENT's root; error when it escapes."
  (let* ((root (file-name-as-directory (expand-file-name (xide-agent-root agent))))
         (full (expand-file-name (or path ".") root)))
    (unless (or (string-prefix-p root full)
                (equal (file-name-as-directory full) root))
      (error "Path is outside the project: %s" path))
    full))

(defun xide-agent--path-arg (agent path)
  "PATH inside AGENT's root, relative to it, for a program run there.
A model may name a path like an option: put it after \"--\" or \"./\"."
  (directory-file-name
   (file-relative-name (xide-agent--path agent path) (expand-file-name (xide-agent-root agent)))))

(defun xide-agent-relpath (agent file)
  "FILE relative to AGENT root (symlinks in either path are resolved)."
  (let ((root (xide-agent-root agent)))
    (if (string-prefix-p (expand-file-name root) (expand-file-name file))
        (file-relative-name file root)
      (file-relative-name (file-truename file) (file-truename root)))))

(defun xide--limit (s)
  "Truncate tool output S to `xide-tool-output-limit'."
  (if (> (length s) xide-tool-output-limit)
      (concat (substring s 0 xide-tool-output-limit)
              (format "\n... [truncated, %d more characters]"
                      (- (length s) xide-tool-output-limit)))
    s))

(defun xide--clip (s n)
  "S, its middle left out when it is longer than N characters.
What a command says at its end, such as which test failed, matters most."
  (if (<= (length s) n) s
    (let ((head (/ n 4)))
      (concat (substring s 0 head)
              (format "\n… %d characters left out …\n" (- (length s) n))
              (substring s (- (length s) (- n head)))))))

(defconst xide--symbol-regexps
  '("^[ \t]*\\(?:export[ \t]+\\)?\\(?:default[ \t]+\\)?\\(?:pub\\(?:([a-z]+)\\)?[ \t]+\\|async[ \t]+\\|static[ \t]+\\|public[ \t]+\\|private[ \t]+\\|protected[ \t]+\\|abstract[ \t]+\\|final[ \t]+\\|override[ \t]+\\|unsafe[ \t]+\\)*\\(?:def\\|class\\|function\\*?\\|fn\\|interface\\|struct\\|enum\\|trait\\|impl\\|module\\|object\\|type\\|record\\|protocol\\|extension\\)[ \t]+\\([A-Za-z_$][A-Za-z0-9_$.:<>]*\\)"
    "^func[ \t]+\\(?:([^)]*)[ \t]*\\)?\\([A-Za-z_][A-Za-z0-9_]*\\)"
    "^(\\(?:cl-\\)?def[a-z-]*\\*?[ \t]+'?\\([^ \t\n()]+\\)"
    "^[ \t]*\\(?:export[ \t]+\\)?\\(?:const\\|let\\|var\\)[ \t]+\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t]*=[ \t]*\\(?:async[ \t]*\\)?\\(?:([^)]*)\\|[A-Za-z_$]+\\)[ \t]*=>"
    "^[A-Za-z_][A-Za-z0-9_ \t*&<>:,]*[ \t*&]\\([A-Za-z_][A-Za-z0-9_:~]*\\)[ \t]*([^;\n]*$")
  "Regexps whose group 1 names a definition (language agnostic heuristics).")

(defun xide--symbol-at-line ()
  "Definition name on the current line or nil."
  (let ((case-fold-search nil))
    (cl-loop for re in xide--symbol-regexps
             ;; a huge expression may be too much for the matcher
             when (ignore-errors (looking-at re)) return (match-string-no-properties 1))))

(defun xide--enclosing-symbol (line)
  "Nearest definition at or above LINE in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (let ((limit 400) found)
      (while (and (not found) (> limit 0))
        (setq found (xide--symbol-at-line))
        (setq limit (1- limit))
        (when (= (forward-line -1) -1) (setq limit 0)))
      found)))

(defun xide--symbols-in-range (start lines)
  "Definitions on lines START..START+LINES plus the one enclosing START."
  (save-excursion
    (let (syms)
      (when-let* ((enc (xide--enclosing-symbol start))) (push enc syms))
      (goto-char (point-min))
      (forward-line (1- start))
      (dotimes (_ (min lines 2000))
        (when-let* ((s (xide--symbol-at-line))) (push s syms))
        (forward-line 1))
      (seq-take (delete-dups (nreverse syms)) 8))))

(defun xide-agent--write (start file coding)
  "Write START, a string or nil for this buffer, to FILE encoded by CODING.
Emacs must not stop to ask: not about the lock another Emacs holds, nor
about its buffer on a file that git or another program changed."
  (when-let* ((buf (find-buffer-visiting file)))
    (with-current-buffer buf (set-visited-file-modtime)))
  (let ((coding-system-for-write coding))
    (xide--no-lock (write-region start nil file nil 'silent))))

(defun xide--revert-visiting (file)
  "Revert an unmodified buffer visiting FILE.  Return non-nil on conflict.
It stays as it is when FILE is gone: that is said, and no error."
  (when-let* ((buf (find-buffer-visiting file)))
    (with-current-buffer buf
      (if (buffer-modified-p) t
        (condition-case err (revert-buffer :ignore-auto :noconfirm :preserve-modes)
          (error (message "XIDE: %s: %s" (buffer-name) (error-message-string err))))
        nil))))

(defun xide-agent--touch (agent rel kind &optional record)
  "Record that AGENT touched REL with KIND (`read' or `edit') and RECORD."
  (let* ((tbl (xide-agent-touched agent))
         (pl (gethash rel tbl)))
    (pcase kind
      ('read (setq pl (plist-put pl :reads (1+ (or (plist-get pl :reads) 0)))))
      ('edit (setq pl (plist-put pl :edits (append (plist-get pl :edits) (list record))))
             (let* ((purpose (or (plist-get record :purpose) "unlabeled"))
                    (cell (assoc purpose (xide-agent-features agent))))
               (if cell
                   (unless (member rel (cdr cell)) (setcdr cell (append (cdr cell) (list rel))))
                 (setf (xide-agent-features agent)
                       (append (xide-agent-features agent) (list (list purpose rel))))))))
    (setq pl (plist-put pl :last (float-time)))
    (puthash rel pl tbl)
    (setf (xide-agent-focus agent) rel)
    (xide-agent--emit agent 'touched rel kind)))

(defun xide--count-lines (s)
  "Number of lines in S."
  (if (string-empty-p s) 0 (1+ (cl-count ?\n (string-trim-right s "\n")))))

(defun xide-tool--read-file (agent in)
  "Implement read_file."
  (let* ((file (xide-agent--path agent (alist-get 'path in)))
         (offset (max 1 (or (alist-get 'offset in) 1)))
         (limit (or (alist-get 'limit in) 2000)))
    (unless (file-regular-p file) (error "No such file: %s" (alist-get 'path in)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (forward-line (1- offset))
      (let ((n offset) (out nil) (count 0))
        (while (and (not (eobp)) (< count limit))
          (push (format "%6d\t%s" n (buffer-substring-no-properties
                                     (line-beginning-position) (line-end-position)))
                out)
          (setq n (1+ n) count (1+ count))
          (forward-line 1))
        (xide-agent--touch agent (xide-agent-relpath agent file) 'read)
        (concat (string-join (nreverse out) "\n")
                (unless (eobp) (format "\n... (file continues; use offset %d)" n)))))))

(defun xide-tool--not-in (coding text)
  "Position of the first character of TEXT that CODING cannot write, or nil.
A file of ASCII alone, or of bytes that are no text, takes any."
  (unless (memq (coding-system-base coding) '(undecided no-conversion raw-text))
    (unencodable-char-position 0 (length text) coding nil text)))

(defun xide-tool--edit-file (agent in)
  "Implement edit_file."
  (let* ((file (xide-agent--path agent (alist-get 'path in)))
         (old (alist-get 'old_string in))
         (new (or (alist-get 'new_string in) ""))
         (rel (xide-agent-relpath agent file)))
    (unless (file-regular-p file) (error "No such file: %s" rel))
    (unless (and (stringp old) (not (string-empty-p old)))
      (error "old_string must be a non-empty string"))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((coding last-coding-system-used)
            (case-fold-search nil)
            (count 0) pos)
        (goto-char (point-min))
        (while (search-forward old nil t)
          (setq count (1+ count))
          (unless pos (setq pos (match-beginning 0))))
        (cond ((= count 0) (error "old_string not found in %s" rel))
              ((> count 1) (error "old_string occurs %d times in %s; include more context" count rel)))
        (when-let* ((at (xide-tool--not-in coding new)))
          (error "%s is encoded as %s, which has no \"%c\": nothing was changed" rel
                 (coding-system-base coding) (aref new at)))
        (goto-char pos)
        (let ((line (line-number-at-pos)))
          (delete-region pos (+ pos (length old)))
          (insert new)
          (xide-agent--write nil file coding)
          (let ((rec (list :purpose (alist-get 'purpose in) :line line
                           :added (xide--count-lines new) :removed (xide--count-lines old)
                           :symbols (xide--symbols-in-range line (max 1 (xide--count-lines new)))
                           :time (float-time))))
            (xide-agent--touch agent rel 'edit rec)
            (when (xide--revert-visiting file)
              (xide-agent--emit agent 'info (format "Warning: %s has unsaved changes in Emacs" rel)))
            (format "Edited %s at line %d (-%d +%d lines)." rel line
                    (plist-get rec :removed) (plist-get rec :added))))))))

(defun xide-tool--coding (was content)
  "Coding system for CONTENT in a file that was read with WAS.
The file keeps its line ends, and its encoding if that has everything
CONTENT needs."
  (let ((eol (coding-system-eol-type was)))
    (coding-system-change-eol-conversion
     (if (or (memq (coding-system-base was) '(undecided no-conversion raw-text))
             (xide-tool--not-in was content))
         'utf-8
       was)
     (if (integerp eol) eol 0))))

(defun xide-tool--write-file (agent in)
  "Implement write_file."
  (let* ((file (xide-agent--path agent (alist-get 'path in)))
         (content (or (alist-get 'content in) ""))
         (rel (xide-agent-relpath agent file))
         (existed (file-exists-p file))
         (coding 'utf-8-unix)
         (old-lines 0))
    (when existed
      (with-temp-buffer
        (insert-file-contents file)
        (setq old-lines (count-lines (point-min) (point-max))
              coding (xide-tool--coding last-coding-system-used content))))
    (make-directory (file-name-directory file) t)
    (xide-agent--write (if (eq (coding-system-eol-type coding) 1)
                           (string-replace "\r\n" "\n" content)
                         content)
                       file coding)
    (with-temp-buffer
      (insert content)
      (let ((rec (list :purpose (alist-get 'purpose in) :line 1
                       :added (xide--count-lines content) :removed old-lines
                       :symbols (xide--symbols-in-range 1 (xide--count-lines content))
                       :new (not existed) :time (float-time))))
        (xide-agent--touch agent rel 'edit rec)))
    (xide--revert-visiting file)
    (format "%s %s (%d lines)." (if existed "Overwrote" "Created") rel
            (xide--count-lines content))))

(defconst xide--run-keep 8000000
  "Characters of a command's output that are kept, half from each end.")

(defconst xide--run-max 100000000
  "Characters of output after which a command is stopped.")

(defun xide--run (argv dir callback &optional timeout)
  "Run ARGV asynchronously in DIR; call CALLBACK with (OUTPUT EXIT-CODE).
It has nothing to read, and is killed after TIMEOUT seconds.  Of a huge
output the middle is left out, and a command that prints without end is
stopped: Emacs has to hold it all."
  (let* ((buf (generate-new-buffer " *xide-run*"))
         (default-directory (file-name-as-directory dir))
         ;; git writes names in UTF-8 everywhere; and names that end with a
         ;; NUL (-z, -print0) look like binary data to Emacs
         (coding-system-for-read (or coding-system-for-read
                                     (and (member (car argv) '("git" "find")) 'utf-8-unix)))
         (timer nil) (total 0) (kept nil) (note nil)
         (half (/ xide--run-keep 2))
         (proc (make-process
                :name "xide-run" :buffer buf :command argv
                :connection-type 'pipe :noquery t
                :filter
                (lambda (p chunk)
                  (when (buffer-live-p buf)
                    (with-current-buffer buf
                      (goto-char (point-max))
                      (insert chunk)
                      (setq total (+ total (length chunk)))
                      (when (> (buffer-size) (* 2 xide--run-keep))
                        (delete-region (1+ half) (- (point-max) half))
                        (setq kept t))))
                  (when (and (> total xide--run-max) (process-live-p p))
                    (setq note (format "[stopped: more than %d MB of output]" (/ xide--run-max 1000000)))
                    (xide--kill p)))
                :sentinel
                (lambda (p _e)
                  (unless (process-live-p p)
                    (when timer (cancel-timer timer))
                    (let ((out (if (buffer-live-p buf)
                                   (with-current-buffer buf
                                     (when kept
                                       (let ((n (- total (buffer-size))))
                                         (goto-char (1+ half))
                                         (insert (format "\n[%d characters left out]\n" n))))
                                     (when note (goto-char (point-max)) (insert "\n" note))
                                     (buffer-string))
                                 "")))
                      (when (buffer-live-p buf) (kill-buffer buf))
                      (funcall callback out (process-exit-status p))))))))
    (when timeout
      (setq timer (run-at-time timeout nil
                               (lambda () (when (process-live-p proc)
                                            (setq note (format "[killed after %ss timeout]" timeout))
                                            (xide--kill proc))))))
    ;; it may be over already
    (ignore-errors (process-send-eof proc))
    proc))

;; What runs a command is a shell with a process group of its own, and a
;; signal goes to that group.  But `timeout', say, makes another one for what
;; it runs, which would go on.  (To look at a process takes 0.03 ms, so all
;; of them are looked at only to stop something.)

(defun xide--started (process)
  "What PROCESS has started and still runs: a list of (ID . ATTRIBUTES).
That is what has its session.  One that began a session of its own is
there for others, too: the daemon of a build tool, say.  Where the system
does not tell the session (macOS), it is what descends from PROCESS, now
or when this was asked before."
  (unless (eq system-type 'windows-nt)
    (let* ((default-directory temporary-file-directory) (id (process-id process)) (ids (list id)) found new
           (before (process-get process :started))
           (all (delq nil (mapcar (lambda (n)
                                    (let ((its (and (/= n id) (process-attributes n))))
                                      (and its (not (equal (alist-get 'state its) "Z")) (cons n its))))
                                  (list-system-processes)))))
      (while (setq new (seq-filter
                        (lambda (p)
                          (and (not (memql (car p) ids))
                               (if (assq 'sess (cdr p)) (eql (alist-get 'sess (cdr p)) id)
                                 (or (memql (alist-get 'ppid (cdr p)) ids)
                                     (equal (alist-get 'start (cdr p)) (alist-get 'start (alist-get (car p) before) 0))))))
                        all))
        (setq found (append new found) ids (append (mapcar #'car new) ids)))
      (process-put process :started found)
      found)))

(defun xide--kill (process)
  "Kill PROCESS and all that it has started; it may have ended by now."
  (let ((id (process-id process)) (default-directory temporary-file-directory) done new)
    ;; (unless its number is another's already)
    (when (or (process-live-p process) (not (process-attributes id)))
      (setq new (xide--started process))
      (unless (eq system-type 'windows-nt) (ignore-errors (signal-process (- id) 'SIGKILL)))
      ;; one that was about to start another has done so: then that, too
      (while (and new (length< done 5000))
        (dolist (p new) (push (car p) done) (ignore-errors (signal-process (car p) 'SIGKILL)))
        (setq new (seq-remove (lambda (p) (memql (car p) done)) (xide--started process)))))
    (when (process-live-p process) (delete-process process))))

(defun xide--no-input (argv)
  "ARGV made to read from /dev/null.
An empty pipe does for most programs, but rg without a path searches
that instead of the folder."
  (if (eq system-type 'windows-nt) argv
    (append '("/bin/sh" "-c" "exec \"$0\" \"$@\" </dev/null") argv)))

(defun xide--git-repo-p (dir)
  "Non-nil when DIR is inside a git work tree."
  (locate-dominating-file dir ".git"))

(defun xide-tool--async (agent in name done)
  "Run async tool NAME for AGENT with input IN; call DONE (RESULT ERRORP)."
  (let* ((root (xide-agent-root agent))
         (gen (xide-agent-gen agent))
         (argv
          (pcase name
            ("list_files"
             (let ((p (xide-agent--path-arg agent (alist-get 'path in))))
               (if (xide--git-repo-p root)
                   (list "git" "-c" "core.quotePath=false" "ls-files" "-co" "--exclude-standard" "--" p)
                 (if (eq system-type 'windows-nt)
                     ;; find.exe on Windows searches text, it does not list files
                     (list shell-file-name shell-command-switch
                           (concat "dir /s /b /a-d " (shell-quote-argument p)))
                   (list "find" (if (equal p ".") p (concat "./" p))
                         "-type" "f" "-not" "-path" "*/.git/*")))))
            ("grep"
             (let ((p (xide-agent--path-arg agent (alist-get 'path in))) (pat (alist-get 'pattern in)))
               (cond ((executable-find "rg")
                      (list "rg" "-n" "--no-heading" "-S" "-e" pat "--" p))
                     ((xide--git-repo-p root)
                      (list "git" "grep" "-n" "-I" "-E" "-e" pat "--" p))
                     ((eq system-type 'windows-nt)
                      (list "git" "grep" "--no-index" "-n" "-I" "-E" "-e" pat "--" p))
                     (t (list "grep" "-rnIE" "-e" pat "--" p)))))
            ("run_shell"
             (xide--no-input
              (list shell-file-name shell-command-switch (alist-get 'command in))))))
         (timeout (if (equal name "run_shell") xide-shell-timeout 30)))
    (setf (xide-agent-proc agent)
          (xide--run argv root
                     (lambda (out code)
                       (when (= gen (xide-agent-gen agent))
                         (setf (xide-agent-proc agent) nil)
                         (if (equal name "run_shell")
                             (funcall done (format "%s\n[exit code %s]"
                                                   (xide--clip out xide-tool-output-limit) code)
                                      (not (eql code 0)))
                           (let ((lines (split-string out "\n" t)))
                             (funcall done
                                      (xide--limit
                                       (cond ((null lines) "(no matches)")
                                             ((> (length lines) 400)
                                              (concat (string-join (seq-take lines 400) "\n")
                                                      (format "\n... %d more lines" (- (length lines) 400))))
                                             (t (string-join lines "\n"))))
                                      nil)))))
                     timeout))))

(defun xide-agent--exec (agent call done)
  "Execute tool CALL for AGENT; call DONE with (RESULT ERRORP)."
  (let* ((in (plist-get call :input))
         (name (plist-get call :name))
         (at-once t)
         ;; DONE goes on with the agent's turn: what fails there is no
         ;; result of this call, which has only one
         (r (condition-case err
                (pcase name
                  ("read_file" (list (xide--limit (xide-tool--read-file agent in)) nil))
                  ("edit_file" (list (xide-tool--edit-file agent in) nil))
                  ("write_file" (list (xide-tool--write-file agent in) nil))
                  ((or "list_files" "grep" "run_shell") (xide-tool--async agent in name done) nil)
                  ;; git or a language server may take its time for them
                  ((guard (assoc name (xide-agent--own-tools agent)))
                   (let (result)
                     (xide-agent--call-own agent name in
                                           (lambda (text errorp)
                                             (setq result (list (xide--limit text) errorp))
                                             (unless at-once (apply done result))))
                     result))
                  (_ (list (format "Unknown tool: %s" name) t)))
              (error (list (error-message-string err) t)))))
    (setq at-once nil)
    (when r (apply done r))))

;;;; The loop

(defun xide-agent--request (agent)
  "Stream the next model turn for AGENT."
  (let ((gen (xide-agent-gen agent)) (p (xide-agent-proc agent)))
    ;; the CLI of the model that it had would stay, and nobody could stop it
    (when (and (processp p) (process-get p :settings)) (xide-cc-leave agent))
    (xide-agent--text-over agent)
    (xide-agent--set-status agent 'working "thinking...")
    (xide-agent--emit agent 'assistant-start)
    (xide-net--watch-start)
    (condition-case err
        (setf (xide-agent-proc agent)
              (xide-chat-stream
               :provider (xide-agent-provider agent)
               :model (xide-agent-model agent)
               :effort (xide-agent-effective-effort agent)
               :system (xide-agent--system-prompt agent)
               :messages (xide-agent-messages agent)
               :tools (xide-agent--tools agent)
               :on-text (lambda (s) (when (= gen (xide-agent-gen agent))
                                      (xide-agent--wrote agent s)))
               :on-thinking (lambda (s) (when (= gen (xide-agent-gen agent))
                                          (xide-agent--emit agent 'thinking s)))
               :on-tool-start (lambda (n) (when (= gen (xide-agent-gen agent))
                                            (setf (xide-agent-detail agent) (format "calling %s..." n))
                                            (xide-agent--emit agent 'tool-start n)))
               :on-done (lambda (result)
                          (when (= gen (xide-agent-gen agent))
                            (xide-agent--or-fail agent (xide-agent--on-response agent result))))))
      (error (xide-agent--fail agent (error-message-string err))))))

(defun xide-agent--on-response (agent result)
  "Handle a finished model turn RESULT for AGENT."
  (setf (xide-agent-proc agent) nil)
  (xide-agent--text-over agent)
  (let ((u (plist-get result :usage)))
    (cl-incf (xide-agent-tokens-in agent)
             (+ (plist-get u :in) (plist-get u :cache-read) (plist-get u :cache-write)))
    (cl-incf (xide-agent-tokens-out agent) (plist-get u :out))
    (cl-incf (xide-agent-cost agent) (or (plist-get result :cost) 0.0))
    (let ((ctx (+ (plist-get u :in) (plist-get u :cache-read) (plist-get u :cache-write))))
      (when (> ctx 0) (setf (xide-agent-ctx agent) ctx)))
    (setf (xide-agent-spark agent)
          (last (append (xide-agent-spark agent) (list (plist-get u :out))) 24)))
  (let ((err (plist-get result :error))
        (calls (plist-get result :calls)))
    (xide-agent--emit agent 'assistant-end result)
    (unless (plist-get result :net) (xide-agent--net-ok agent))
    (cond
     ;; Cut off by the network: what came of the reply is dropped (it is
     ;; asked for again once the network is back).
     ((plist-get result :net)
      (unless (xide-agent--offline agent err) (xide-agent--fail agent err)))
     (err
      ;; the text that came before it is shown, so it stays in the history;
      ;; its calls and the rest may be cut short
      (unless (string-empty-p (plist-get result :text))
        (setf (xide-agent-messages agent)
              (append (xide-agent-messages agent)
                      (list (list :role 'assistant :text (plist-get result :text)
                                  :provider (xide-agent-provider agent))))))
      (xide-agent--fail agent err))
     (t
      (setf (xide-agent-messages agent)
            (append (xide-agent-messages agent)
                    (list (list :role 'assistant :text (plist-get result :text)
                                :calls calls :raw (plist-get result :raw)
                                :provider (xide-agent-provider agent)))))
      (when (equal (plist-get result :stop) "refusal")
        (xide-agent--emit agent 'info "The model declined this request (stop_reason: refusal)"))
      (when (member (plist-get result :stop) '("max_tokens" "length"))
        (xide-agent--emit agent 'info "Output hit max_tokens and was truncated"))
      (if calls
          (progn
            (setf (xide-agent-queue agent) calls
                  (xide-agent-results agent) nil
                  (xide-agent-asked agent) nil)
            (cl-incf (xide-agent-rounds agent))
            (xide-agent--next-tool agent))
        (xide-agent--turn-finished agent))))))

(defun xide-agent--turn-finished (agent)
  "Finish AGENT's turn, or start the next queued input."
  (unless (xide-agent--next-input agent)
    (xide-agent--set-status agent 'done "turn complete")))

(defun xide-agent--flush-results (agent)
  "Append this round's tool results to AGENT history."
  (when (xide-agent-results agent)
    (setf (xide-agent-messages agent)
          (append (xide-agent-messages agent)
                  (list (list :role 'tool :results (reverse (xide-agent-results agent))))))
    (setf (xide-agent-results agent) nil)))

(defun xide-agent--add-result (agent call content errorp)
  "Record CONTENT for CALL and drop it from AGENT's queue."
  (push (list :id (plist-get call :id) :name (plist-get call :name)
              :content (if (string-empty-p content) "(empty)" content) :error errorp)
        (xide-agent-results agent))
  (setf (xide-agent-queue agent) (delq call (xide-agent-queue agent)))
  (xide-agent--emit agent 'tool-result call content errorp))

(defun xide-agent--next-tool (agent)
  "Run the next queued tool call of AGENT, or continue the conversation."
  (let ((call (car (xide-agent-queue agent))))
    (cond
     ((null call)
      (xide-agent--flush-results agent)
      (cond
       ((xide-agent-asked agent)
        (xide-agent--set-status agent 'waiting (concat "asks: " (xide-agent-asked agent))))
       ((>= (xide-agent-rounds agent) xide-max-tool-rounds)
        (xide-agent--emit agent 'info "Tool round limit reached - send any message to continue")
        (xide-agent--set-status agent 'waiting "round limit reached"))
       ((xide-agent--next-input agent))
       (t (xide-agent--request agent))))
     ((equal (plist-get call :name) "ask_user")
      (let ((q (or (alist-get 'question (plist-get call :input)) "?")))
        (setf (xide-agent-asked agent) q)
        (xide-agent--emit agent 'tool-call call)
        (xide-agent--add-result agent call "The question was shown to the user; their answer arrives as the next user message." nil)
        (xide-agent--next-tool agent)))
     ((xide-agent--refusal agent call)
      (xide-agent--emit agent 'tool-call call)
      (xide-agent--add-result agent call (xide-agent--refusal agent call) t)
      (xide-agent--next-tool agent))
     ((xide-agent--needs-approval agent call)
      (xide-agent--set-status agent 'waiting (xide-agent--approval-text call))
      (xide-agent--emit agent 'approval call))
     (t (xide-agent--run-call agent call)))))

(defun xide-agent--run-call (agent call)
  "Execute CALL now and continue AGENT's loop."
  (let ((gen (xide-agent-gen agent)))
    (setf (xide-agent-status agent) 'working
          (xide-agent-detail agent) (format "running %s" (plist-get call :name)))
    (xide-agent--emit agent 'status 'working (xide-agent-detail agent))
    (xide-agent--emit agent 'tool-call call)
    (xide-agent--exec agent call
                      (lambda (content errorp)
                        (when (= gen (xide-agent-gen agent))
                          (xide-agent--or-fail agent
                            (xide-agent--add-result agent call content errorp)
                            (xide-agent--next-tool agent)))))))

(declare-function xide-cc-start-turn "xide-claude-code")
(declare-function xide-cc-approve "xide-claude-code")
(declare-function xide-cc-deny "xide-claude-code")
(declare-function xide-cc-deny-all "xide-claude-code")
(declare-function xide-cc-stop "xide-claude-code")
(declare-function xide-cc-leave "xide-claude-code")
(declare-function xide-cc-stop-background "xide-claude-code")
(declare-function xide-cc-retire "xide-claude-code")
(declare-function xide-cc-take-unheard "xide-claude-code")
(declare-function xide-cc--with-unheard "xide-claude-code")
(declare-function xide-cc-settings-changed "xide-claude-code")
(declare-function xide-cc-mode-changed "xide-claude-code")

(defun xide-agent-cc-p (agent)
  "Non-nil when AGENT runs on Claude Code (your Claude subscription)."
  (eq (xide-provider-get (xide-agent-provider agent) :protocol) 'claude-code))

(declare-function xide-undo-news "xide-undo")
(declare-function xide-check-prompt "xide-pipeline")

(defun xide-agent--start-turn (agent text)
  "Start a new user turn of AGENT with TEXT."
  (let* ((cc (xide-agent-cc-p agent))
         ;; (Claude Code's own commands go by themselves)
         (news (unless (and cc (string-prefix-p "/" text)) (xide-undo-news agent)))
         (message (append (list :role 'user :text text) (and news (list :news news)))))
    (setf (xide-agent-messages agent) (append (xide-agent-messages agent) (list message))
          (xide-agent-rounds agent) 0
          (xide-agent-holds agent) 0
          (xide-agent-turn-start agent) (float-time))
    ;; a reply that a stop cut short was not part of this
    (xide-agent--text-over agent)
    (xide-agent--emit agent 'user text)
    (setq text (xide--user-text message))
    ;; its CLI does not start before its files are there: it has not heard this
    (when cc (xide-cc--with-unheard agent text))
    (xide-agent--with-files agent (lambda ()
                                    (if cc (xide-cc-start-turn agent text)
                                      (xide-agent--emit agent 'begins)
                                      (xide-agent--request agent))))))

(declare-function xide--worktree-again "xide")

(defun xide-agent--with-files (agent go)
  "Go on with AGENT's turn, by calling GO, once its files are there.
Git may still be writing its worktree.  One whose folder is gone is made
again first."
  (let* ((wt (xide-agent-worktree agent)) (gen (xide-agent-gen agent))
         (err (and wt (not (file-directory-p wt))
                   (condition-case err (progn (xide--worktree-again agent) nil)
                     (error (error-message-string err))))))
    (cond (err (xide-agent--fail agent err))
          ((not (xide--making (xide-agent-root agent))) (funcall go))
          (t (xide-agent--set-status agent 'working "git writes its worktree...")
             (xide--when-made (xide-agent-root agent)
                              (lambda (err)
                                ;; unless you stopped it meanwhile
                                (when (= gen (xide-agent-gen agent))
                                  (if err (xide-agent--fail agent (concat "git worktree failed: " err))
                                    (xide-agent--or-fail agent (funcall go))))))))))

(defun xide-agent-pending-call (agent)
  "Tool call of AGENT waiting for approval, if any."
  (and (eq (xide-agent-status agent) 'waiting)
       (car (xide-agent-queue agent))))

(defun xide-agent--queue-input (agent text &optional report)
  "TEXT to AGENT waits until its turn ends: its next one, if it is stopped.
REPORT: it is not you who wrote it.  Stopping AGENT gives you back what
you wrote (see `xide-agent-stop'); a report goes on waiting."
  (setf (xide-agent-inputs agent) (append (xide-agent-inputs agent) (list (cons text report))))
  (xide-agent-save-later agent)
  (xide-agent--emit agent 'info
                    (format "Queued (%d) - sent when its %sturn ends: %s" (length (xide-agent-inputs agent))
                            (if (eq (xide-agent-status agent) 'stopped) "next " "")
                            (xide-truncate (xide-agent-flat text) 100)))
  ;; waiting for the network, or for your plan: see whether it is back right now
  (if (xide-agent-held-until agent) (unless report (xide-agent-try-now agent))
    (xide-agent-net-check-now agent)))

(defun xide-agent--yours (agent)
  "What you wrote AGENT and waits for the end of its turn, as one text."
  (mapconcat #'car (seq-remove #'cdr (xide-agent-inputs agent)) "\n\n"))

(defun xide-agent-not-sent (agent)
  "All that you wrote for AGENT and it was not given, or nil.
That is what waits for the end of its turn, and what is in its input box."
  (when-let* ((texts (remove "" (list (or (xide-agent-unsent agent) "") (xide-agent--yours agent)
                                      (if (fboundp 'xide-chat-typed) (xide-chat-typed agent) "")))))
    (string-join texts "\n\n")))

(defun xide-agent-not-sent-note (&rest agents)
  "What you are told, before AGENTS go, of what you wrote for them, or \"\"."
  (let* ((n (apply #'+ (mapcar (lambda (a) (length (xide-agent-remarks a))) agents)))
         (what (delq nil (list (and (> n 0) (xide-count n "remark")) (and (seq-some #'xide-agent-not-sent agents) "a message")))))
    (if what (format "%s not sent%s.  " (string-join what " and ") (if (cdr agents) "" " to it")) "")))

(defun xide-agent--next-input (agent)
  "Start a turn of AGENT with what waits for it, if anything does."
  (when-let* ((next (pop (xide-agent-inputs agent))))
    (xide-agent--start-turn agent (car next))
    t))

(defun xide-agent-send (agent text &optional later)
  "Send user TEXT to AGENT.
What you type goes through `xide-agent-reply', which knows an answer
from a message: one that finds AGENT asking you a question waits for the
end of the turn.  LATER: it is not you who wrote it (a report, say), so
it waits as well when AGENT waits for something else from you."
  (cond
   ((xide-agent-asking agent) (xide-agent--queue-input agent text later))
   ;; its CLI can take it; what a subagent asks you, it goes on asking
   ((xide-agent-sent-out-p agent) (xide-agent--start-turn agent text))
   ((or (eq (xide-agent-status agent) 'working)
        (plist-get (xide-agent-pending-call agent) :by)
        (and later (eq (xide-agent-status agent) 'waiting)))
    (xide-agent--queue-input agent text later))
   ((plist-get (xide-agent-pending-call agent) :cc-request)
    ;; what you say to a plan goes back with it, and its turn goes on
    (if (xide-agent-plan (xide-agent-pending-call agent)) (xide-agent-deny agent text)
      ;; Answered instead of approving: deny, and send the message once the
      ;; session has finished reacting to that.
      (setf (xide-agent-inputs agent) (append (xide-agent-inputs agent) (list (list text))))
      (xide-cc-deny-all agent "The user sent a new message instead; stop and read it.")))
   ((xide-agent-pending-call agent)
    ;; The user answered instead of approving: reject the pending calls.
    (dolist (c (xide-agent-queue agent))
      (xide-agent--add-result agent c "The user did not approve this action and sent a new message instead." t))
    (xide-agent--flush-results agent)
    (xide-agent--start-turn agent text))
   (t
    (xide-agent--flush-results agent)
    (setf (xide-agent-asked agent) nil)
    (xide-agent--start-turn agent text))))

(defun xide-agent--asked-call (agent call)
  "The tool call AGENT asks you about.
CALL is the one you answer, when that is known: another may be asked
about by now."
  (let ((now (xide-agent-pending-call agent)))
    (unless now (user-error "%s has nothing awaiting approval" (xide-agent-name agent)))
    (when (and call (not (equal (plist-get call :id) (plist-get now :id))))
      (user-error "Answered already: %s asks about something else now" (xide-agent-name agent)))
    now))

(defun xide-agent-approve (agent &optional always call)
  "Approve AGENT's pending tool call.  With ALWAYS, auto-approve that tool.
CALL, if given, is the one you mean: it is an error if AGENT asks about
another.  A plan is approved to be carried out, in the first of the
modes that `xide-agent-plan-modes' gives, or with ALWAYS in the other."
  (let ((call (xide-agent--asked-call agent call)))
    (when (xide-agent-questions call)
      (user-error "%s asks you a question: choose an answer, or type one" (xide-agent-name agent)))
    (when (and always (not (xide-agent-plan call)))
      ;; a file that is asked about all the same is allowed by itself
      (when-let* ((guard (xide-agent--guard agent call)))
        (push (car guard) (xide-agent-allow agent)))
      (cl-pushnew (plist-get call :name) (xide-agent-allow agent) :test #'equal))
    (plist-put call :approved t)
    ;; a call goes to who made it: the agent may have another model by now
    (if (plist-get call :cc-request)
        (progn (xide-agent--emit agent 'status 'working nil) (xide-cc-approve agent call always))
      (xide-agent--run-call agent call))))

(defun xide-agent-deny (agent &optional reason call)
  "Deny AGENT's pending tool call, telling the model REASON.
A question is left without an answer.  CALL as for `xide-agent-approve'."
  (let ((call (xide-agent--asked-call agent call)))
    (if (plist-get call :cc-request)
        (xide-cc-deny agent call reason)
      (xide-agent--add-result agent call
                              (concat "The user denied this action."
                                      (if (and reason (not (string-empty-p reason)))
                                          (concat " Reason: " reason) ""))
                              t)
      (setf (xide-agent-status agent) 'working)
      (xide-agent--next-tool agent))))

;;;; Plans
;;
;; In plan mode Claude Code changes nothing.  It hands in its plan with a
;; tool of its own, ExitPlanMode, and waits.  Such a call waits in the
;; queue like one to approve.  Approved, the agent goes on in a mode in
;; which it may change files; what you say instead goes back with the plan,
;; and it hands in another one.

(defun xide-agent-plan (call)
  "The plan that CALL hands in, or nil when it is another call.
Not that of a subagent: it is no mode of the agent's that it ends."
  (and (equal (plist-get call :cc-name) "ExitPlanMode") (not (plist-get call :by))
       (let ((plan (alist-get 'plan (plist-get call :cc-input))))
         (if (and (stringp plan) (string-match-p "[^ \t\n\r]" plan)) plan
           "(Claude Code did not say what the plan is)"))))

(defun xide-agent-plan-title (plan)
  "What PLAN is about: its first line, without the marks of a heading."
  (string-trim (replace-regexp-in-string "\\`#+[ \t]*\\|[`*]+" ""
                                         (or (car (split-string plan "[\n\r]+" t "[ \t]+")) ""))))

(defun xide-agent-plan-modes (agent)
  "The modes that AGENT may go on in once you approve its plan: (FIRST OTHER).
FIRST is the one it worked in before it planned, or `auto' for one that
began with the plan.  One of the two asks you before each edit."
  (let* ((mode (xide-agent-mode agent))
         (first (cond ((not (memq mode '(plan chat))) mode) ; (it planned unasked)
                      ((plist-get (xide-agent-cc agent) :worked))
                      ((memq xide-default-mode '(smart yolo)) xide-default-mode)
                      (t 'auto))))
    (list first (if (eq first 'edit) 'auto 'edit))))

(defun xide-agent-plan-go (mode)
  "What approving a plan means when the agent goes on in MODE, in a few words."
  (pcase mode ('auto "apply edits") ('edit "ask before edits") ('smart "smart mode")
         ('yolo "full auto") (_ (symbol-name mode))))

(defconst xide-agent-plan-refused
  "The user did not approve this plan.  Change nothing: end your turn, and wait for what they say."
  "What the model is told when you refuse its plan without a word.")

(defconst xide-agent--plan-remarks
  '("The user read this plan and did not approve it yet.  They say:\n\n"
    . "\n\nGo by that.  You are still in plan mode: change no file, and hand in the plan again once it is right.")
  "What the model is told before and after your words about its plan.")

(defun xide-agent-plan-answer (words)
  "What the model is told when you do not approve its plan, but say WORDS."
  (if (string-empty-p (string-trim (or words ""))) xide-agent-plan-refused
    (concat (car xide-agent--plan-remarks) words (cdr xide-agent--plan-remarks))))

(defun xide-agent-plan-remarks (content)
  "Your words about a plan that CONTENT, a tool's result, tells the model, or nil."
  (pcase-let ((`(,before . ,after) xide-agent--plan-remarks))
    (and (stringp content) (string-prefix-p before content)
         (string-remove-suffix after (substring content (length before))))))

;;;; Questions with options
;;
;; Claude Code asks you with a tool of its own, AskUserQuestion: one to
;; four questions, each with two to four options.  You choose one, or any
;; number where the question says so, or answer in your own words.  Such a
;; call waits in the queue like one to approve.  What you answered so far
;; is kept in it, so that every view of the agent shows the same, until it
;; goes to Claude Code, all questions at once.  The options are numbered
;; from 1 through all questions of a call: a number is one option.

(declare-function xide-cc-answer "xide-claude-code")

(defconst xide-agent-no-answer
  "The user skipped this question.  Go on with what you think is best, and say what you chose."
  "What the model is told when you leave its questions without an answer.")

(defun xide-agent-questions (call)
  "The questions CALL asks you, as alists; nil when it is one to approve."
  (let ((qs (and (equal (plist-get call :cc-name) "AskUserQuestion")
                 (alist-get 'questions (plist-get call :cc-input)))))
    (and (vectorp qs)
         (seq-every-p (lambda (q) (and (consp q) (stringp (alist-get 'question q))
                                       (vectorp (alist-get 'options q))))
                      qs)
         (append qs nil))))

(defun xide-agent-flat (s)
  "S on one line."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " s)))

(declare-function xide-chat-call-text "xide-chat")

(defun xide-agent--approval-text (call)
  "What CALL wants to do, on one line, as it is told where it cannot be seen."
  (if-let* ((plan (xide-agent-plan call)))
      (concat "approve the plan: " (xide-truncate (xide-agent-plan-title plan) 200))
    (concat "approve " (xide-truncate (xide-agent-flat (xide-chat-call-text call)) 200))))

(defun xide-agent-question-text (call)
  "All that CALL asks you, on one line."
  (mapconcat (lambda (q) (xide-agent-flat (alist-get 'question q))) (xide-agent-questions call) "  "))

(defun xide-agent-asking (agent)
  "The call with which AGENT asks you questions now, or nil."
  (let ((call (xide-agent-pending-call agent)))
    (and (xide-agent-questions call) call)))

(defun xide-agent--asking-call (agent call)
  "The call with which AGENT asks you; CALL as for `xide-agent-approve'."
  (unless (xide-agent-asking agent) (user-error "%s asks you nothing" (xide-agent-name agent)))
  (xide-agent--asked-call agent call))

(defun xide-agent-multi-p (question)
  "Non-nil when any number of QUESTION's options may be chosen."
  (eq (alist-get 'multiSelect question) t))

(defun xide-agent-options (call)
  "The options of CALL's questions, in the order of their numbers from 1:
\(QUESTION INDEX OPTION), QUESTION and INDEX counted from 0."
  (apply #'append
         (seq-map-indexed (lambda (q i) (seq-map-indexed (lambda (o j) (list i j o)) (alist-get 'options q)))
                          (xide-agent-questions call))))

;; :answers of the call: a vector with a cell (PICKED . TEXT) per question,
;; the options chosen (counted from 0) and your own words.  :choosing is the
;; question of which you chose an option last, if it takes more of them.

(defun xide-agent-answer-to (call i)
  "What you answered so far to question I of CALL, or nil."
  (pcase-let ((`(,picked . ,text) (aref (plist-get call :answers) i))
              (options (alist-get 'options (nth i (xide-agent-questions call)))))
    (and (or picked text)
         (string-join (append (mapcar (lambda (j) (alist-get 'label (aref options j)))
                                      (sort (copy-sequence picked) #'<))
                              (and text (list text)))
                      ", "))))

(defun xide-agent-unanswered (call)
  "The questions of CALL without an answer yet, counted from 0."
  (seq-remove (lambda (i) (xide-agent-answer-to call i))
              (number-sequence 0 (1- (length (plist-get call :answers))))))

(defun xide-agent-answered-p (call)
  "Non-nil when you answered at least one question of CALL."
  (< (length (xide-agent-unanswered call)) (length (xide-agent-questions call))))

(defun xide-agent-question-at (call)
  "The question of CALL that what you type answers, counted from 0.
The one you chose for that, else the first without an answer, else the
last, whose answer your words then complete."
  (or (plist-get call :at) (car (xide-agent-unanswered call))
      (1- (length (plist-get call :answers)))))

(defun xide-agent-number-typed (call)
  "The number of an option of CALL that you type, the last key its first digit.
With 10 options or more, a second digit may follow within a second."
  (let* ((digit (- (event-basic-type last-command-event) ?0))
         (more (- (length (xide-agent-options call)) (* 10 digit)))
         (next (and (>= more 0) (read-event (format "%d-" digit) nil 1))))
    (cond ((and (integerp next) (<= ?0 next (+ ?0 (min 9 more)))) (+ (* 10 digit) (- next ?0)))
          (t (when next (push next unread-command-events))
             digit))))

(defun xide-agent-choose (agent number &optional call)
  "Choose option NUMBER of what AGENT asks you; chosen already, take it back.
When all it asks is to choose one option, that is the answer.  CALL as
for `xide-agent-approve'."
  (let* ((call (xide-agent--asking-call agent call))
         (qs (xide-agent-questions call)))
    (pcase-let* ((`(,i ,j . ,_) (or (and (> number 0) (nth (1- number) (xide-agent-options call)))
                                    (user-error "There is no option %d" number)))
                 (cell (aref (plist-get call :answers) i))
                 (multi (xide-agent-multi-p (nth i qs))))
      (setcar cell (cond ((memq j (car cell)) (remq j (car cell)))
                         (multi (cons j (car cell)))
                         (t (list j))))
      ;; one answer: an option or your words
      (unless multi (setcdr cell nil))
      (plist-put call :at nil)
      (plist-put call :choosing (and multi i))
      (if (or multi (cdr qs))
          (xide-agent--emit agent 'question call)
        (xide-agent-answer agent call)))))

(defun xide-agent-answer-in-words (agent i &optional call)
  "Have what you type answer question I of what AGENT asks you.
Words you gave it before are taken back and returned, to be changed.
CALL as for `xide-agent-approve'."
  (let* ((call (xide-agent--asking-call agent call))
         (cell (aref (plist-get call :answers) i)))
    (unless (xide-agent-multi-p (nth i (xide-agent-questions call))) (setcar cell nil))
    (plist-put call :at i)
    (plist-put call :choosing nil)
    (prog1 (cdr cell)
      (setcdr cell nil)
      (xide-agent--emit agent 'question call))))

(defun xide-agent--options-named (call text)
  "The options of CALL that TEXT names, as (QUESTION . INDEX), or nil.
TEXT is a label of the question it answers, or numbers: \"2\", \"1, 3\"."
  (let* ((at (xide-agent-question-at call))
         (labels (mapcar (lambda (o) (or (alist-get 'label o) ""))
                         (alist-get 'options (nth at (xide-agent-questions call)))))
         (options (xide-agent-options call))
         (numbers (and (string-match-p "\\`[0-9]+\\(?:[ \t,;，、]+[0-9]+\\)*[.)]?\\'" text)
                       ;; "How many?  1, 2, 4": there a 3 is no third option
                       (not (seq-some (lambda (l) (string-match-p "\\`[0-9.,]+\\'" l)) labels))
                       (mapcar #'string-to-number (split-string text "[^0-9]+" t)))))
    (if-let* ((j (seq-position labels text #'string-equal-ignore-case)))
        (list (cons at j))
      (and numbers (<= 1 (apply #'min numbers)) (<= (apply #'max numbers) (length options))
           (mapcar (lambda (n) (let ((o (nth (1- n) options))) (cons (car o) (cadr o))))
                   (delete-dups numbers))))))

(defun xide-agent-answer-text (agent text)
  "Answer what AGENT asks you with TEXT, which you typed.
Numbers and labels choose options, other words are the answer to the
question of `xide-agent-question-at'.  Once no question is without an
answer, they go to AGENT."
  (let* ((call (xide-agent--asking-call agent nil))
         (answers (plist-get call :answers))
         (named (xide-agent--options-named call text)))
    (if (not named)
        (let ((cell (aref answers (xide-agent-question-at call))))
          (setcdr cell (if (cdr cell) (concat (cdr cell) ", " text) text)))
      (seq-do-indexed
       (lambda (q i)
         (when-let* ((js (mapcar #'cdr (seq-filter (lambda (o) (eql (car o) i)) named))))
           (when (and (cdr js) (not (xide-agent-multi-p q)))
             (user-error "Choose one: %s" (alist-get 'question q)))))
       (xide-agent-questions call))
      (pcase-dolist (`(,i . ,j) named)
        (let ((cell (aref answers i)))
          (if (xide-agent-multi-p (nth i (xide-agent-questions call)))
              (cl-pushnew j (car cell))
            (setcar cell (list j))
            (setcdr cell nil)))))
    (plist-put call :at nil)
    (plist-put call :choosing nil)
    (if (xide-agent-unanswered call)
        (xide-agent--emit agent 'question call)
      (xide-agent-answer agent call))))

(defun xide-agent-answer (agent &optional call)
  "Give AGENT your answers to what it asks you.
A question without one stays without.  CALL as for `xide-agent-approve'."
  (let* ((call (xide-agent--asking-call agent call))
         (answers (delq nil (seq-map-indexed
                             (lambda (q i)
                               (when-let* ((a (xide-agent-answer-to call i)))
                                 (cons (alist-get 'question q) a)))
                             (xide-agent-questions call)))))
    (unless answers (user-error "Choose an answer first, or type one"))
    (xide-cc-answer agent call answers)))

(defun xide-agent-reply (agent text)
  "Give AGENT the TEXT you typed: a message, or your answer to what it asks."
  (if (xide-agent-asking agent) (xide-agent-answer-text agent text) (xide-agent-send agent text)))

;;;; Stopping

(defun xide-agent-stop (agent &optional back)
  "Stop whatever AGENT is doing, keeping its history consistent.
What you wrote it meanwhile, to be sent when this turn ends, is yours
again: it goes back into its input box, or to BACK, a function.
If AGENT is done, only a command that it left running stops."
  (if (xide-agent-left-p agent) (xide-cc-stop-background agent)
    (xide-agent--stop agent back)))

(defun xide-agent--stop (agent back)
  "Stop AGENT, as `xide-agent-stop' does, with BACK."
  (cl-incf (xide-agent-gen agent))
  (xide-agent--net-clear agent)
  (let ((p (xide-agent-proc agent)))
    ;; a CLI may still run for an agent that has another model by now
    (cond ((or (xide-agent-cc-p agent) (and (processp p) (process-get p :settings)))
           (xide-cc-stop agent))
          ((process-live-p p) (if (process-get p :xide-net) (delete-process p) (xide--kill p)))))
  (setf (xide-agent-proc agent) nil)
  (dolist (c (xide-agent-queue agent))
    (xide-agent--add-result agent c "Cancelled by the user." t))
  (xide-agent--flush-results agent)
  (let ((yours (xide-agent--yours agent)))
    (setf (xide-agent-inputs agent) (seq-filter #'cdr (xide-agent-inputs agent)))
    (xide-agent--emit agent 'info "Stopped")
    (cond ((string-empty-p yours))
          (back (funcall back yours))
          (t (xide-agent--emit agent 'unsent yours))))
  (xide-agent--set-status agent 'stopped "stopped by user"))

;;;; Stopped: carry on

(defcustom xide-resume-prompt
  "Your work was interrupted before it was finished.  Continue the task from where you stopped.  Check what is already done before redoing anything."
  "What an agent that was stopped is told when you let it carry on."
  :group 'xide
  :type 'string)

(defun xide-agent-resumable-p (agent)
  "Non-nil when AGENT's last turn did not end by itself and can carry on:
it was stopped (by you, or because Emacs closed), or it failed."
  (and (memq (xide-agent-status agent) '(stopped error))
       ;; (a conversation starts with your message)
       (or (xide-agent--unread-p agent)
           (seq-some (lambda (m) (eq (plist-get m :role) 'user)) (xide-agent-messages agent)))))

(defun xide-agent-resume (agent)
  "Let AGENT carry on with the turn that was stopped, or that failed."
  (unless (xide-agent-resumable-p agent)
    (user-error "%s has no stopped turn to continue" (xide-agent-name agent)))
  (xide-agent-carry-on agent xide-resume-prompt))

(defun xide-agent-carry-on (agent text)
  "Send AGENT TEXT, which has it go on with what it was asked for before.
Claude Code keeps the conversation in its session.  Stopped before it
had read the request it knows nothing of it: that is sent again instead."
  (xide-agent-send agent (or (and (xide-agent-cc-p agent)
                                  (or (xide-cc-take-unheard agent)
                                      (and (not (xide-agent-session agent))
                                           (xide-agent--request-text agent))))
                             text)))

(defun xide-agent--request-text (agent)
  "What you last asked AGENT for; to carry on is no request of its own."
  (plist-get (seq-find (lambda (m) (and (eq (plist-get m :role) 'user)
                                        (not (equal (plist-get m :text) xide-resume-prompt))))
                       (reverse (xide-agent-messages agent)))
             :text))

;;;; Network loss: wait for the network, then carry on
;;
;; A turn whose request fails because the network is down (no DNS, no
;; route, a connection cut off) does not end in an error: the agent stays
;; at work, offline, and a light check (a HEAD request to its API) asks
;; every few seconds whether the network is back.  When it is, the turn
;; carries on by itself: an API agent asks again for the reply that was
;; cut off; a Claude Code agent resumes its session, told to continue.
;; A request that has gone silent is checked the same way: when the
;; network is down, it is given up and the agent waits for the network.

(declare-function xide-cc-continue "xide-claude-code")

(defcustom xide-net-resume t
  "Non-nil: a turn cut off by a network failure carries on by itself.
The agent waits, offline, until its API answers again, then continues.
nil: the turn ends with the error; you send a message to continue."
  :group 'xide
  :type 'boolean)

(defcustom xide-net-max-resumes 5
  "Times in a row a turn may carry on after network failures.
The count starts again whenever the model answers.  Past it, the turn
ends with the error: then something other than the network is wrong."
  :group 'xide
  :type 'integer)

(defcustom xide-net-check-intervals '(5 10 15 30)
  "Seconds between checks of the network while an agent waits for it.
The last one repeats."
  :group 'xide
  :type '(repeat number))

(defcustom xide-net-stall-seconds 90
  "Seconds of silence from the model after which the network is checked.
If it is down, the request is given up and the agent waits for the
network: a dead connection is otherwise noticed only after ten minutes.
While the network works a silent model is left alone (it may be
thinking).  nil: never check."
  :group 'xide
  :type '(choice (const :tag "Never" nil) number))

(defcustom xide-net-continue-prompt
  "The connection to the API was lost and your work was interrupted.  The connection is back: continue the task from where you stopped.  Check what is already done before redoing anything."
  "What a Claude Code agent is told when it carries on after a network failure."
  :group 'xide
  :type 'string)

(defvar xide-net--probes nil "Network checks under way: ((URL . CALLBACKS) ...).")

(defun xide-net-probe (url callback)
  "Check whether the server of URL can be reached; call CALLBACK with the answer.
Any HTTP response counts, an error status too: the network works.  It
never blocks Emacs, and checks of the same URL at once share one request."
  (if-let* ((cell (assoc url xide-net--probes)))
      (push callback (cdr cell))
    (let ((cell (list url callback))
          ;; run from a timer, in any buffer: its directory may be gone
          ;; (a deleted worktree), and then no process could start
          (default-directory (if (file-directory-p temporary-file-directory)
                                 temporary-file-directory
                               "/")))
      (push cell xide-net--probes)
      (condition-case nil
          (make-process
           :name "xide-net-check" :buffer nil :noquery t :connection-type 'pipe
           :command (list xide-curl-program "-sS" "-I" "-o" null-device
                          "--connect-timeout" "8" "--max-time" "12" url)
           :filter #'ignore
           :sentinel (lambda (p _e)
                       (unless (process-live-p p)
                         (xide-net--answer cell (eq (process-exit-status p) 0)))))
        (error (xide-net--answer cell nil))))))

(defvar xide-net--reached (make-hash-table :test #'equal)
  "URL -> t once a check reached it, else when one last tried in vain.
Behind a gateway, a proxy or a firewall that only Claude Code's own
settings know a way through, a check never gets an answer: then it says
nothing about the network.")

(defun xide-net--tells-p (url)
  "Non-nil when a check of URL can tell whether the network works."
  (eq (gethash url xide-net--reached) t))

(defun xide-net--note (url ok)
  "Keep whether a check of URL got an answer, OK."
  (unless (xide-net--tells-p url)
    (puthash url (or ok (float-time)) xide-net--reached)))

(defun xide-net--answer (cell ok)
  "Tell the callbacks of network check CELL its answer OK."
  (setq xide-net--probes (delq cell xide-net--probes))
  (dolist (cb (reverse (cdr cell)))
    (condition-case err (funcall cb ok)
      (error (message "XIDE network check: %S" err)))))

(defun xide-agent--net-url (agent)
  "Where AGENT's model is reached: scheme, host and port of its API."
  (let ((env (getenv "ANTHROPIC_BASE_URL")))
    (pcase (xide-url-parts (if (xide-agent-cc-p agent)
                               (if (and env (not (string-empty-p env))) env "https://api.anthropic.com")
                             (xide-provider-get (xide-agent-provider agent) :url)))
      (`(,scheme ,host ,port) (format "%s://%s%s/" scheme host (if port (concat ":" port) ""))))))

(defun xide-agent--net-local-p (url)
  "Non-nil when URL is on this machine: the network is not why it fails."
  (let ((h (or (nth 1 (xide-url-parts url)) "")))
    (or (member h '("localhost" "::1" "[::1]")) (string-prefix-p "127." h))))

(defun xide-agent-offline-p (agent)
  "Non-nil while AGENT waits for the network to come back: since when."
  (and (eq (xide-agent-status agent) 'working)
       (plist-get (xide-agent-net agent) :since)))

(defconst xide-agent-offline-note "offline · carries on when the network is back"
  "What an agent that waits for the network shows.")

(defun xide-agent--net-put (agent &rest kvs)
  "Set keys KVS of AGENT's network state."
  (let ((pl (xide-agent-net agent)))
    (while kvs (setq pl (plist-put pl (pop kvs) (pop kvs))))
    (setf (xide-agent-net agent) pl)))

(defun xide-agent--net-clear (agent)
  "Forget AGENT's network failures, and stop waiting for the network."
  (when-let* ((tm (plist-get (xide-agent-net agent) :timer))) (cancel-timer tm))
  (setf (xide-agent-net agent) nil))

(defun xide-agent--net-ok (agent)
  "AGENT's model answered: its network failures are behind it.
So is the usage limit, if one had refused it."
  (when (and (xide-agent-net agent) (not (xide-agent-offline-p agent)))
    (let ((limit (plist-get (xide-agent-net agent) :limit)))
      (xide-agent--net-clear agent)
      (when limit (xide-agent--limit-gone limit)))))

(defun xide-agent--net-asks (agent)
  "AGENT asks its model now, whatever it waits for: it waits no longer."
  (when-let* ((net (xide-agent-net agent)))
    (when (plist-get net :timer) (cancel-timer (plist-get net :timer)))
    (xide-agent--net-put agent :timer nil :since nil :until nil)))

(defun xide-agent--offline (agent err)
  "AGENT's request failed with ERR because the network is down.
Keep the turn: wait until the API answers again, then carry on.  Return
nil when it may not (see `xide-net-resume'); the caller ends the turn."
  (let ((url (xide-agent--net-url agent))
        (resumes (or (plist-get (xide-agent-net agent) :resumes) 0)))
    (cond
     ((not (and xide-net-resume url (not (xide-agent--net-local-p url))))
      nil)
     ((>= resumes xide-net-max-resumes)
      (xide-agent--net-clear agent)
      (xide-agent--emit agent 'info (format "The connection failed %d times in a row: giving up"
                                            (1+ resumes)))
      nil)
     (t
      (when-let* ((tm (plist-get (xide-agent-net agent) :timer))) (cancel-timer tm))
      (xide-agent--net-put agent :since (float-time) :timer nil :checks 0 :until nil)
      (xide-agent--emit agent 'info (format "Offline (%s): this turn carries on by itself once the network is back"
                                            (xide-truncate (string-trim err) 100)))
      (xide-agent--set-status agent 'working "offline: waits for the network")
      (xide-agent--net-schedule agent)
      t))))

(defun xide-agent--net-schedule (agent)
  "Check the network for AGENT after the next interval."
  (let* ((n (or (plist-get (xide-agent-net agent) :checks) 0))
         (delay (or (nth n xide-net-check-intervals) (car (last xide-net-check-intervals)) 10)))
    (xide-agent--net-put agent :timer (run-with-timer delay nil #'xide-agent--net-check
                                                      agent (xide-agent-gen agent)))))

(defun xide-agent--net-check (agent gen)
  "See whether AGENT's API answers again; carry on when it does.
GEN: the agent's generation when the check was planned (a stop ends it)."
  (when (and (= gen (xide-agent-gen agent)) (xide-agent-offline-p agent))
    (xide-agent--net-put agent :timer nil
                         :checks (1+ (or (plist-get (xide-agent-net agent) :checks) 0)))
    (let ((url (xide-agent--net-url agent)))
      (xide-net-probe url
                      (lambda (ok)
                        (xide-net--note url ok)
                        (when (and (= gen (xide-agent-gen agent)) (xide-agent-offline-p agent))
                          (cond (ok (xide-agent--net-resume agent))
                                ((xide-agent--net-try-p agent) (xide-agent--net-resume agent t))
                                ;; one check at a time: a message sent meanwhile asked for one too
                                ((not (plist-get (xide-agent-net agent) :timer))
                                 (xide-agent--net-schedule agent)))))))))

(defun xide-agent-net-check-now (agent)
  "If AGENT waits for the network, check it now rather than later."
  (when (xide-agent-offline-p agent)
    (when-let* ((tm (plist-get (xide-agent-net agent) :timer))) (cancel-timer tm))
    (xide-agent--net-put agent :timer nil)
    (xide-agent--net-check agent (xide-agent-gen agent))))

(defvar xide-net--try-after 30
  "Seconds after which a turn is tried though its API cannot be checked.")

(defun xide-agent--net-try-p (agent)
  "Non-nil when it is time to try AGENT's turn although no check got through:
no check ever did, so the network may well be back.  Each try waits
twice as long as the one before."
  (let ((net (xide-agent-net agent)))
    (and (not (xide-net--tells-p (xide-agent--net-url agent)))
         (< (or (plist-get net :tries) 0) xide-net-max-resumes)
         (>= (- (float-time) (plist-get net :since))
             (* xide-net--try-after (expt 2 (or (plist-get net :tries) 0)))))))

(defun xide-agent--net-resume (agent &optional try)
  "The network is back: carry on with AGENT's turn.
TRY: nobody knows, see whether it is."
  (let ((since (plist-get (xide-agent-net agent) :since))
        (key (if try :tries :resumes)))
    (xide-agent--net-put agent :since nil :timer nil
                         key (1+ (or (plist-get (xide-agent-net agent) key) 0)))
    (xide-agent--emit agent 'info (if try "XIDE cannot check this connection itself: trying again"
                                    (format "Network is back (offline for %s): continuing"
                                            (xide-format-duration (- (float-time) since)))))
    (if (xide-agent-cc-p agent)
        (xide-cc-continue agent)
      (xide-agent--request agent))))

;; A connection can die without a word: a router that restarts, a laptop
;; that changes networks.  Its request then waits for data that never
;; comes, ten minutes or more.  Requests stay silent that long only when
;; something is wrong, so after `xide-net-stall-seconds' the network is
;; checked: if it is down, the request is given up and the agent waits.

(defvar xide-net--watch nil "Timer looking for silent requests while agents work.")
(defvar xide-net--watch-interval 15 "Seconds between looks for silent requests.")

(defun xide-net--watch-start ()
  "Look for silent requests while agents are at work."
  (when (and xide-net-resume xide-net-stall-seconds (not xide-net--watch))
    (setq xide-net--watch (run-with-timer xide-net--watch-interval xide-net--watch-interval
                                          #'xide-net--watch-tick))))

(defun xide-net--watch-tick ()
  "Check the silent requests of the agents at work; stop when none is."
  (let ((busy nil))
    (dolist (a xide--agents)
      (when (and (eq (xide-agent-look a) 'working) xide-net-stall-seconds)
        (setq busy t)
        (xide-agent--net-learn a)
        (xide-agent--net-stall-check a)))
    (unless busy
      (cancel-timer xide-net--watch)
      (setq xide-net--watch nil))))

(defun xide-agent--net-learn (agent)
  "See in good time whether AGENT's API can be checked at all."
  (let* ((url (xide-agent--net-url agent))
         (last (and url (gethash url xide-net--reached))))
    (when (and url (not (eq last t)) (not (xide-agent--net-local-p url))
               (> (- (float-time) (or last 0)) 600))
      (xide-net-probe url (lambda (ok) (xide-net--note url ok))))))

(defun xide-agent--net-silent-p (p)
  "Non-nil when process P waits for the model and has been silent too long:
since it last heard from it, and since the network was last found working."
  (and (process-live-p p) (process-get p :xide-net)
       (> (- (float-time) (max (or (process-get p :xide-last) 0)
                               (or (process-get p :xide-checked) 0)))
          xide-net-stall-seconds)))

(defun xide-agent--net-stall-check (agent)
  "If AGENT's request has been silent too long, check the network.
When the network is down, give the request up and wait for it."
  (let ((p (xide-agent-proc agent))
        (url (xide-agent--net-url agent)))
    (when (and (xide-agent--net-silent-p p) (not (process-get p :xide-checking))
               url (not (xide-agent--net-local-p url)))
      (process-put p :xide-checking t)
      (xide-net-probe
       url
       (lambda (ok)
         (process-put p :xide-checking nil)
         (xide-net--note url ok)
         (cond
          ;; the network works, or nobody can tell: the model may be
          ;; thinking, look again later
          ((or ok (not (xide-net--tells-p url))) (process-put p :xide-checked (float-time)))
          ((and (eq (xide-agent-proc agent) p) (eq (xide-agent-status agent) 'working)
                (xide-agent--net-silent-p p))
           (xide-agent--net-abort
            agent (format "no data for %s and the network is down"
                          (xide-format-duration (- (float-time) (process-get p :xide-last))))))))))))

(defun xide-agent--net-abort (agent err)
  "Give up AGENT's request, silent because of the network (ERR); wait for it."
  (let ((p (xide-agent-proc agent)) (runs (xide-agent-background-names agent)))
    ;; what its process still says is ignored
    (cl-incf (xide-agent-gen agent))
    ;; (a CLI needs a moment to end what it has started)
    (if (and (processp p) (process-get p :settings)) (xide-cc-stop agent)
      (setf (xide-agent-proc agent) nil)
      (when (process-live-p p) (delete-process p)))
    (unless (string-empty-p runs) (xide-agent--emit agent 'info (concat "Stopped: " runs))))
  (xide-agent--emit agent 'assistant-end nil)
  (unless (xide-agent--offline agent err) (xide-agent--fail agent err)))

;;;; Your plan's usage limit: wait until it is reset, then carry on
;;
;; Claude Code runs on your plan: so much in five hours, and so much in a
;; week.  Past that it refuses, and says when the limit is reset.  The turn
;; stays open until then, as it does while the network is down: what comes
;; after it in a mission or a pipeline waits as well.  Meanwhile nothing
;; runs, nothing is asked and nothing moves: there is one timer.

(defcustom xide-limit-resumes 3
  "How often a turn carries on by itself after a usage limit of your plan.
Claude Code says when the limit is reset.  If that is within a day, the
agent waits for it, and then goes on.  After so many times in one turn,
and where it takes longer, the turn ends with the error, until you have
it continue.  With 0 no agent waits."
  :group 'xide
  :type 'integer)

(defcustom xide-limit-continue-prompt
  "Your usage limit was reached and your work was interrupted.  The limit has been reset: continue the task from where you stopped.  Check what is already done before redoing anything."
  "What a Claude Code agent is told when it carries on after a usage limit."
  :group 'xide
  :type 'string)

(defvar xide-agent--limit-margin 5
  "Seconds after the reset of a usage limit at which the first agent goes on.
The clock here is hardly that much ahead.")

(defun xide-agent-held-until (agent)
  "Until when AGENT waits for a usage limit of your plan to be reset, or nil."
  (and (eq (xide-agent-status agent) 'working)
       (plist-get (xide-agent-net agent) :until)))

(defun xide-agent-look (agent)
  "AGENT's status, as it is shown.
One that is at work may have to wait: `offline' for the network, `held'
for a usage limit to be reset.  Then nothing goes on, so nothing moves."
  (cond ((xide-agent-held-until agent) 'held)
        ((xide-agent-offline-p agent) 'offline)
        (t (xide-agent-status agent))))

(defun xide-agent-wait-note (agent &optional short)
  "What AGENT waits for, if `xide-agent-look' says that it does, else nil.
SHORT: with the time well to the front, for a narrow place."
  (if-let* ((until (xide-agent-held-until agent)))
      (format "%s · usage limit" (if short (concat "until " (xide-format-clock until))
                                   (concat "resumes " (xide-format-when until))))
    (and (xide-agent-offline-p agent) xide-agent-offline-note)))

(defun xide-agent--hold (agent until limit err)
  "AGENT was refused because of a usage LIMIT, which is reset at UNTIL, or nil.
ERR is what Claude Code says.  Keep the turn, and carry on with it then.
Return nil when it may not (see `xide-limit-resumes'); the caller ends it."
  (let ((now (float-time)) (n (xide-agent-holds agent)))
    (when (and until (< n xide-limit-resumes) (< (- until now) 86400))
      ;; reset by now, and refused all the same: the clock here is ahead, say
      (when (<= until now) (setq until (+ now (* 60 (expt 3 n)))))
      (when-let* ((tm (plist-get (xide-agent-net agent) :timer))) (cancel-timer tm))
      ;; each that goes on starts a program: one after the other
      (let ((before (seq-count (lambda (a) (eql (xide-agent-held-until a) until)) (remq agent xide--agents))))
        (xide-agent--net-put agent :since nil :until until :limit (or limit t)
                             :timer (run-at-time (seconds-to-time (+ until xide-agent--limit-margin (* 2 before)))
                                                 nil #'xide-agent--limit-over agent (xide-agent-gen agent))))
      ;; (once: the end of a command that it had started makes it ask again)
      (unless (eql until (plist-get (xide-agent-net agent) :told))
        (xide-agent--net-put agent :told until)
        (xide-agent--emit agent 'info (format "%s: this turn carries on by itself %s (C-c C-r: try now)"
                                              (car (split-string (string-trim err) " · ")) (xide-format-when until))))
      (xide-agent--set-status agent 'working (concat "usage limit: resumes " (xide-format-when until)))
      t)))

(defun xide-agent--limit-over (agent gen)
  "The usage limit that AGENT waits for should be reset: carry on.
GEN: the agent's generation when that was planned (a stop ends it)."
  (when (and (= gen (xide-agent-gen agent)) (xide-agent-held-until agent))
    (cl-incf (xide-agent-holds agent))
    (xide-agent--limit-try agent "The usage limit is reset: continuing")))

(defun xide-agent--limit-try (agent why)
  "Carry on with the turn of AGENT, which waits for a usage limit.  Say WHY."
  (xide-agent--net-asks agent)
  (xide-agent--net-put agent :told nil)
  (xide-agent--emit agent 'info why)
  (if (xide-agent-cc-p agent)
      (xide-cc-continue agent xide-limit-continue-prompt)
    (xide-agent--request agent)))

(defun xide-agent--limit-gone (limit)
  "An agent that waited for LIMIT has an answer: the others need not wait."
  (let ((n 0))
    (dolist (a xide--agents)
      (when (and (xide-agent-held-until a) (equal (plist-get (xide-agent-net a) :limit) limit))
        (cancel-timer (plist-get (xide-agent-net a) :timer))
        (xide-agent--net-put a :timer (run-at-time (* 2 n) nil #'xide-agent--limit-over a (xide-agent-gen a)))
        (cl-incf n)))))

(defun xide-agent-try-now (agent)
  "If AGENT, or an agent of its, waits for a usage limit, see if it is reset.
One tries for each limit: when it has an answer, the others go on, too.
Non-nil when one does."
  (let (tried)
    (dolist (a (cons agent (xide-agent-descendants agent)) tried)
      (let ((limit (and (xide-agent-held-until a) (plist-get (xide-agent-net a) :limit))))
        (when (and limit (not (member limit tried)))
          (push limit tried)
          (xide-agent--limit-try a "Trying again"))))))

;;;; Creation, switching

(defvar xide--agent-counter 0)

(defvar xide-agent--id-digits nil
  "Number at the end of the newest agent's id: they count up from a random one.")

(defun xide-agent--new-id ()
  "An id for a new agent: the time, and four digits that no other has, or
had, who was made in the same second, as a mission's workers are."
  (let (id)
    (while (or (null id) (xide-agent-by-id id))
      (setq xide-agent--id-digits (if xide-agent--id-digits (mod (1+ xide-agent--id-digits) 65536)
                                    (random 65536))
            id (format "%s-%04x" (format-time-string "%Y%m%d%H%M%S") xide-agent--id-digits)))
    id))

(cl-defun xide-agent-create (&key name provider model mode root worktree project branch home
                                  parent role effort)
  "Create and register a new agent.
PARENT (an agent id) and ROLE make it a subagent."
  (let ((agent (xide-agent--create
                :id (xide-agent--new-id)
                :name (or name (format "agent-%d" (cl-incf xide--agent-counter)))
                :provider (or provider xide-default-provider)
                :model (or model xide-default-model)
                :mode (or mode xide-default-mode)
                :effort (or effort xide-default-effort)
                :parent parent :role role
                :root (file-name-as-directory (expand-file-name root))
                :worktree worktree :project project :branch branch
                :home (if home (xide-dir home) (or xide-project (xide-project-of root)))
                :created (float-time) :updated (float-time))))
    (push agent xide--agents)
    (xide-agent--emit agent 'status 'idle nil)
    (xide-agent-save-later agent)
    agent))

(defun xide-agent--ahead-p (agent)
  "Non-nil when a Claude Code CLI waits for a message to AGENT."
  (let ((p (xide-agent-proc agent)))
    (and (processp p) (process-get p :ahead) t)))

(defun xide-agent-set-model (agent provider model)
  "Switch AGENT to PROVIDER/MODEL (history is kept)."
  (setf (xide-agent-provider agent) provider
        (xide-agent-model agent) model)
  ;; the resolved model id belongs to the old choice
  (when (xide-agent-cc agent)
    (setf (xide-agent-cc agent) (plist-put (xide-agent-cc agent) :resolved nil)))
  (when (xide-agent--ahead-p agent) (xide-cc-settings-changed agent))
  (xide-agent--emit agent 'info (format "Model -> %s / %s" (xide-provider-name provider) model))
  (if (not (xide-agent-held-until agent))
      (xide-agent--emit agent 'status (xide-agent-status agent) (xide-agent-detail agent))
    ;; the usage limit may be that of the model it had.  (Its answer says
    ;; nothing about that limit: see `xide-agent--net-ok')
    (xide-agent--net-put agent :limit nil)
    (xide-agent--limit-try agent "Trying again"))
  (xide-agent-save-later agent))

(defun xide-agent-set-mode (agent mode)
  "Switch AGENT to MODE."
  (setf (xide-agent-mode agent) mode)
  (if (xide-agent--ahead-p agent) (xide-cc-settings-changed agent)
    (let ((p (xide-agent-proc agent)))
      (when (and (processp p) (process-get p :settings)) (xide-cc-mode-changed agent))))
  (xide-agent--emit agent 'info (format "Mode -> %s: %s" mode (alist-get mode xide-modes)))
  (xide-agent--emit agent 'status (xide-agent-status agent) (xide-agent-detail agent))
  (xide-agent-save-later agent))

(defun xide-mode-color (mode)
  "Palette colour for agent MODE."
  (pcase mode ('auto 'magenta) ('edit 'blue) ('plan 'amber) ('smart 'lime) ('yolo 'red) (_ 'dim)))

(defun xide-agent-effective-effort (agent)
  "AGENT's effort as its current model can take it (nil = model default)."
  (xide-effort-for-model (xide-agent-effort agent) (xide-agent-model agent)))

(defun xide-agent-set-effort (agent effort)
  "Set AGENT's EFFORT (nil = model default); used from the next turn."
  (setf (xide-agent-effort agent) effort)
  (when (xide-agent--ahead-p agent) (xide-cc-settings-changed agent))
  (xide-agent--emit agent 'info (format "Effort -> %s: %s" (or effort "default")
                                        (alist-get effort xide-efforts)))
  (xide-agent--emit agent 'status (xide-agent-status agent) (xide-agent-detail agent))
  (xide-agent-save-later agent))

;;;; Cockpit telemetry: context fill, task progress, diff totals

(defun xide-agent-context-window (agent)
  "Context window of AGENT's model in tokens (reported by Claude Code, or a guess)."
  (or (xide-agent-ctx-window agent)
      (let ((m (or (plist-get (xide-agent-cc agent) :resolved) (xide-agent-model agent) "")))
        (if (or (string-match-p "haiku-4\\|haiku-3\\|claude-3" m)
                (not (string-match-p "claude\\|opus\\|sonnet\\|fable\\|haiku\\|default" m)))
            200000
          1000000))))

(defun xide-agent-context-fraction (agent)
  "How full AGENT's context window is (0..1), or nil before the first request."
  (when-let* ((n (xide-agent-ctx agent)))
    (min 1.0 (/ (float n) (max 1 (xide-agent-context-window agent))))))

(defun xide-agent-task-progress (agent)
  "(DONE . TOTAL) over AGENT's task list, or nil when it has none."
  (let ((ts (xide-agent-tasks agent)))
    (when ts
      (cons (seq-count (lambda (x) (equal (plist-get x :status) "completed")) ts)
            (length ts)))))

(defun xide-agent-current-task (agent)
  "Subject of the task AGENT is working on, if any."
  (plist-get (seq-find (lambda (x) (equal (plist-get x :status) "in_progress"))
                       (xide-agent-tasks agent))
             :subject))

(defun xide-agent-delta (agent)
  "(ADDED . REMOVED) lines over every edit AGENT made."
  (let ((a 0) (r 0))
    (maphash (lambda (_k pl)
               (dolist (e (plist-get pl :edits))
                 (cl-incf a (or (plist-get e :added) 0))
                 (cl-incf r (or (plist-get e :removed) 0))))
             (xide-agent-touched agent))
    (cons a r)))

(defun xide-agent-update-tasks (agent name input &optional result)
  "Update AGENT's task list from task tool NAME with INPUT (alist).
RESULT is the tool's output text, used to learn the id of a new task.
Understands TodoWrite (the whole list) and TaskCreate / TaskUpdate."
  (let ((ts (xide-agent-tasks agent))
        (changed t))
    (pcase name
      ("TodoWrite"
       (setq ts (mapcar (lambda (td)
                          (list :id nil
                                :subject (or (alist-get 'content td) (alist-get 'subject td) "")
                                :status (or (alist-get 'status td) "pending")))
                        (append (alist-get 'todos input) nil))))
      ("TaskCreate"
       (let ((id (if (and result (string-match "#\\([0-9]+\\)" result))
                     (match-string 1 result)
                   (number-to-string (1+ (length ts))))))
         (unless (seq-find (lambda (x) (equal (plist-get x :id) id)) ts)
           (setq ts (append ts (list (list :id id
                                           :subject (or (alist-get 'subject input)
                                                        (alist-get 'description input) "")
                                           :status "pending")))))))
      ("TaskUpdate"
       (let* ((id (format "%s" (or (alist-get 'taskId input) (alist-get 'id input) "")))
              (st (alist-get 'status input))
              (cell (seq-find (lambda (x) (equal (plist-get x :id) id)) ts)))
         (cond ((null cell) (setq changed nil))
               ((equal st "deleted") (setq ts (delq cell ts)))
               (t (when st (plist-put cell :status st))
                  (when (alist-get 'subject input)
                    (plist-put cell :subject (alist-get 'subject input)))))))
      (_ (setq changed nil)))
    (when changed
      (setf (xide-agent-tasks agent) (copy-sequence ts))
      (xide-agent--emit agent 'tasks)
      (xide-agent-save-later agent))))

;;;; Subagent roles

(defcustom xide-subagent-roles
  `((review
     :label "REVIEW" :color violet :read-only t :mode edit
     :shell "\\`git +\\(diff\\|log\\|show\\|status\\|blame\\)\\b"
     :on-fail parent
     :doc "Read-only code review of the parent's changes"
     :prompt "Review the parent's changes for correctness bugs, unhandled edge cases, \
security problems, and unclear code.  Do not modify any file.  List each finding \
with its severity (blocker / should-fix / nit), file:line, the problem, and the fix. \
Use VERDICT: FAIL only when at least one blocker or should-fix finding exists.")
    (test
     :label "TEST" :color lime :mode auto
     :shell ,(concat "\\`\\(python3? +-m +pytest\\|pytest\\|npm +\\(run +\\)?test\\|"
                     "yarn +test\\|pnpm +test\\|go +test\\|cargo +test\\|make +\\(test\\|check\\)\\|"
                     "mvn +test\\|gradle +test\\|bundle +exec +rspec\\|"
                     "git +\\(diff\\|status\\|log\\)\\)\\b")
     :on-fail debug
     :doc "Write tests for the parent's changes and run them"
     :prompt "Write or extend automated tests that cover the parent's changes, using \
the project's existing test framework, style and layout.  Run them.  Change only \
test files: if the code under test is wrong, leave it and report the failure with \
the exact failing test and output.  VERDICT: PASS only when every test you ran passes.")
    (debug
     :label "DEBUG" :color red :mode inherit
     :shell "\\`git +\\(diff\\|status\\|log\\)\\b"
     :doc "Find the root cause of a failure and fix it"
     :prompt "Something failed (see the reports above, or reproduce it).  Find the \
root cause before changing anything, then fix it with the smallest correct change. \
Re-run the failing check.  VERDICT: PASS only when it passes.")
    (security
     :label "SECURITY" :color amber :read-only t :mode edit
     :shell "\\`git +\\(diff\\|log\\|show\\|status\\)\\b"
     :on-fail parent
     :doc "Read-only security audit of the parent's changes"
     :prompt "Audit the parent's changes for security problems: injection, unsafe \
deserialization, path traversal, secrets in code, missing authorization, unsafe \
defaults.  Do not modify any file.  Report each issue with file:line, impact and fix. \
VERDICT: FAIL when any exploitable issue exists.")
    (docs
     :label "DOCS" :color blue :mode auto
     :shell "\\`git +\\(diff\\|status\\|log\\)\\b"
     :doc "Update docs and comments for the parent's changes"
     :prompt "Update the documentation affected by the parent's changes: README, \
docstrings, comments and changelog, in the project's existing style.  Do not change \
behavior.  VERDICT: PASS when the docs match the code.")
    (explain
     :label "EXPLAIN" :color cyan :read-only t :mode edit
     :shell "\\`git +\\(diff\\|log\\|show\\|status\\)\\b"
     :doc "Explain the parent's changes for a human reviewer"
     :prompt "Explain the parent's changes for a human reviewer: what changed and \
why, how the pieces fit, the risky parts, and what to check by hand.  Do not modify \
any file.  End with VERDICT: PASS.")
    ;; yolo: a side question never stops to wait for you.  Being read-only,
    ;; it gets no tools that edit files; its shell commands run without asking.
    (btw
     :label "BTW" :color rose :read-only t :mode yolo :side t
     :shell "\\`git +\\(diff\\|log\\|show\\|status\\|blame\\)\\b"
     :doc "A side question, answered without interrupting (/btw in the chat)"
     :prompt "Answer the user's side question briefly and directly.  Read files or \
run read-only git commands only when the answer needs them.  Do not modify any file \
and do not carry on with the agent's task.")
    ;; a project's lead (C-c a h, xide-lead.el): no parent; it writes no
    ;; code, and its own tools to look at and manage the other agents
    ;; ask first when they act on them
    (lead
     :label "LEAD" :color cyan :read-only t :mode edit :side t
     :shell "\\`git +\\(diff\\|log\\|show\\|status\\|branch\\|worktree +list\\)\\b"
     :doc "Keeps track of the project's agents and merges their work (C-c a h)"
     :prompt "")
    (planner
     :label "PLAN" :color violet :read-only t :mode edit :side t :mission t
     :shell "\\`\\(git +\\(diff\\|log\\|show\\|status\\|blame\\|branch\\|ls-files\\)\\|ls\\|grep\\|rg\\|wc\\|head\\|cat\\)\\b"
     :doc "Plans a mission and splits it into items (C-c a M)"
     :prompt "")
    (worker
     :label "WORK" :color blue :mode auto :side t :mission t
     :shell ,(concat "\\`\\(python3? +-m +pytest\\|pytest\\|npm +\\(run +\\)?test\\|"
                     "yarn +test\\|pnpm +test\\|go +test\\|cargo +\\(test\\|build\\|check\\)\\|"
                     "make\\|git +\\(diff\\|status\\|log\\|show\\)\\)\\b")
     :doc "Builds one item of a mission on its own branch"
     :prompt "")
    (merge
     :label "MERGE" :color amber :mode auto :side t :mission t
     :shell "\\`\\(make\\|git +\\(diff\\|status\\|log\\|show\\|add\\|commit\\)\\)\\b"
     :doc "Resolves the conflicts of a mission's merge"
     :prompt "")
    (verify
     :label "VERIFY" :color cyan :read-only t :mode edit :side t :mission t
     :shell ,(concat "\\`\\(python3? +-m +pytest\\|pytest\\|npm +\\(run +\\)?test\\|"
                     "yarn +test\\|pnpm +test\\|go +test\\|cargo +test\\|make\\|"
                     "git +\\(diff\\|log\\|show\\|status\\)\\)\\b")
     :doc "Checks a mission's merged result against its plan"
     :prompt "")
    (custom
     :label "AGENT" :color magenta :mode inherit
     :doc "A subagent with your own instructions"
     :prompt ""))
  "Subagent roles: (ROLE . PLIST).
PLIST keys:
:label     tag shown on cards
:color     palette color of the tag
:mode      mode of the subagent, or `inherit' (the parent's)
:read-only non-nil: every file write is refused automatically
:shell     regexp of shell commands run without asking
:on-fail   in a pipeline, what a FAIL does: `parent' (send the report to
           the parent to fix, then run this stage again), another role
           (run that role, then this stage again), or nil (stop)
:side      non-nil: not a pipeline stage; started on its own (like /btw)
:mission   a mission role: its test and build commands ask first unless
           `xide-mission-run-tests' is set
:doc       one-line description for the picker
:prompt    the role's instructions"
  :group 'xide
  :type '(alist :key-type symbol :value-type plist))

(defun xide-agent-role-spec (agent)
  "Role plist of AGENT, or nil when it is not a subagent."
  (and (xide-agent-role agent) (alist-get (xide-agent-role agent) xide-subagent-roles)))

(defun xide-agent-read-only-p (agent)
  "Non-nil when AGENT must not write files."
  (plist-get (xide-agent-role-spec agent) :read-only))

(defvar xide-mission-run-tests)

(defconst xide-agent--runner-re
  (concat "\\`\\(python3? +-m +pytest\\|pytest\\|npm +\\(run +\\)?test\\|"
          "yarn +test\\|pnpm +test\\|go +\\(test\\|build\\|run\\)\\|"
          "cargo +\\(test\\|build\\|check\\|run\\)\\|make\\|mvn\\|gradle\\|"
          "bundle +exec +rspec\\)\\b")
  "Commands that run tests, builds or the program.")

(defun xide-agent--shell-words (command)
  "The words of shell COMMAND as its program gets them.
nil unless it runs one program and nothing else: a separator, a line
break, a redirection, an expansion or a parenthesis outside quotes is
for the shell, and may run something more."
  (with-temp-buffer
    (insert (string-trim command))
    (goto-char (point-min))
    (let ((words nil) (word nil) (ok t))
      (while (and ok (not (eobp)))
        (let ((bit (cond
                    ((looking-at "[ \t]+") nil)
                    ;; HEAD@{1}, HEAD^{tree}; other braces expand
                    ((looking-at "\\(?:[@^]{[[:alnum:]/_-]*}\\|[][:nonascii:][:alnum:]_./:@%+=,^~*?!#-]\\)+")
                     (replace-regexp-in-string "[*?]" (lambda (c) (propertize c 'xide-glob t))
                                               (match-string 0) t t))
                    ((looking-at "'\\([^']*\\)'") (match-string 1))
                    ((looking-at "\"\\(\\(?:[^\"$`\\]\\|\\\\[^\"$`\\\n]\\|$[|)]\\)*$?\\)\"")
                     (match-string 1))
                    (t (setq ok nil)))))
          (when ok
            (goto-char (match-end 0))
            (if bit (setq word (concat word bit))
              (when word (push word words))
              (setq word nil)))))
      (when word (push word words))
      (and ok (nreverse words)))))

(defun xide-agent--harmless-words-p (words)
  "Non-nil when no option among WORDS turns a reading command into another.
Git writes the output of a diff to a file with --output, rg runs a
program on each file with --pre, and `git branch' does more than list.
A file can have such an option for its name: no pattern may bring it in."
  (and (not (seq-some (lambda (w) (string-match-p "\\`--\\(?:outp\\|pre\\(?:=\\|\\'\\)\\|hostname-bin\\)" w))
                      words))
       (not (and (member (car words) '("git" "rg"))
                 (seq-some (lambda (w) (and (text-property-any 0 (length w) 'xide-glob t w)
                                            (or (string-prefix-p "-" w) (get-text-property 0 'xide-glob w))))
                           ;; what comes after it is no option
                           (seq-take words (or (seq-position words "--") (length words))))))
       (or (not (equal (seq-take words 2) '("git" "branch")))
           (let ((opts (seq-filter (lambda (w) (string-prefix-p "-" w)) (cddr words))))
             (and (seq-every-p
                   (lambda (w)
                     (string-match-p
                      (concat "\\`\\(?:-[arvi]+\\|--\\(?:all\\|remotes\\|list\\|verbose\\|show-current\\|ignore-case"
                              "\\|\\(?:no-\\)?\\(?:color\\|column\\|abbrev\\|contains\\|merged\\)\\(?:=.*\\)?"
                              "\\|\\(?:sort\\|format\\|points-at\\)\\(?:=.*\\)?\\)\\)\\'")
                      w))
                   opts)
                  ;; a name makes a branch, unless it is to be listed
                  (or (= (length opts) (length (cddr words)))
                      (seq-some (lambda (w)
                                  (string-match-p "\\`--\\(?:list\\'\\|\\(?:no-\\)?\\(?:contains\\|merged\\)\\|points-at\\)" w))
                                opts)))))))

(defun xide-agent-shell-ok-p (agent command)
  "Non-nil when AGENT's role lets it run shell COMMAND without asking.
Commands that run more than one program or write files never qualify,
nor do test and build commands of mission agents unless
`xide-mission-run-tests' is set."
  (let* ((spec (xide-agent-role-spec agent))
         (re (plist-get spec :shell)))
    (and re (stringp command)
         (string-match-p re (string-trim command))
         ;; on Windows an API agent's commands go to cmd.exe, which quotes
         ;; and expands in its own way; Claude Code brings a Bash
         (not (and (eq system-type 'windows-nt) (not (xide-agent-cc-p agent))
                   (string-match-p "['();&|<>^%\n\r]" command)))
         (when-let* ((words (xide-agent--shell-words command)))
           (xide-agent--harmless-words-p words))
         (not (and (plist-get spec :mission)
                   (not (bound-and-true-p xide-mission-run-tests))
                   (string-match-p xide-agent--runner-re (string-trim command)))))))

(defun xide-agent-parent-agent (agent)
  "The parent agent of AGENT, if it is a live subagent."
  (and (xide-agent-parent agent) (xide-agent-by-id (xide-agent-parent agent))))

(defun xide-agent-children (agent)
  "Live subagents of AGENT, oldest first."
  (sort (seq-filter (lambda (a) (equal (xide-agent-parent a) (xide-agent-id agent))) xide--agents)
        (lambda (x y) (< (or (xide-agent-created x) 0) (or (xide-agent-created y) 0)))))

(defun xide-agent-descendants (agent)
  "AGENT's subagents, theirs, and so on: parents before their children."
  (let ((out nil) (todo (xide-agent-children agent)))
    (while todo
      (let ((a (pop todo)))
        (push a out)
        (setq todo (append todo (xide-agent-children a)))))
    (nreverse out)))

(defun xide-agent-last-report (agent)
  "Everything AGENT wrote since the last user message, as one string."
  (let (texts)
    (catch 'done
      (dolist (m (reverse (xide-agent-messages agent)))
        (pcase (plist-get m :role)
          ('user (throw 'done nil))
          ('assistant (let ((tx (plist-get m :text)))
                        (unless (string-empty-p (or tx "")) (push tx texts)))))))
    (string-trim (string-join texts "\n\n"))))

(defun xide-agent-verdict (agent)
  "`pass' or `fail' from the VERDICT line of AGENT's last report, or nil.
The fleet shows it for each subagent: it is saved with them, so that
their conversations need not be read for it."
  (let ((known (and (xide-agent--unread-p agent) (xide-agent-known-verdict agent))))
    (if known (car (memq known '(pass fail)))
      ;; saved by an older XIDE: once is enough
      (when (xide-agent--unread-p agent) (xide-agent-save-later agent))
      (let ((r (xide-agent-last-report agent)) v (start 0))
        (while (string-match "VERDICT:[ *_]*\\(PASS\\|FAIL\\)" r start)
          (setq v (match-string 1 r) start (match-end 0)))
        (and v (if (equal v "PASS") 'pass 'fail))))))

(defun xide-agent-by-id (id)
  "Agent with ID."
  (seq-find (lambda (a) (equal (xide-agent-id a) id)) xide--agents))

;;;; Persistence

(defvar xide--dirty-agents nil)
(defvar xide--save-timer nil)

(defun xide--agent-file (agent)
  "Save file of AGENT, inside its project's data directory."
  (let ((dir (expand-file-name "agents" (xide-project-dir (xide-agent-home agent)))))
    (make-directory dir t)
    (expand-file-name (format "%s.eld" (xide-agent-id agent)) dir)))

(defun xide-agent-migrate-legacy ()
  "Move agents saved by older versions (one flat folder) into their projects."
  (let ((dir (expand-file-name "agents" xide-data-directory)))
    (when (file-directory-p dir)
      (dolist (f (directory-files dir t "\\.eld\\'"))
        (let ((pl (xide-read-sexp f)))
          (when (and pl (plist-get pl :root))
            (let* ((home (or (plist-get pl :home) (xide-project-of (plist-get pl :root))))
                   (pdir (xide-project-dir home))
                   (adir (expand-file-name "agents" pdir)))
              (make-directory adir t)
              (xide-write-sexp (expand-file-name (file-name-nondirectory f) adir)
                               (plist-put pl :home home))
              (delete-file f)))))
      (ignore-errors (delete-directory dir)))))

(defcustom xide-agent-save-interval 20
  "While an agent works, its state is written at most this often (seconds).
Not after every streamed event; the end of a turn is written at once.
Claude Code keeps the conversation itself, so little is lost if Emacs
dies in between."
  :type 'number :group 'xide)

;; An agent is saved in two files: ID.eld holds its state, ID.messages
;; its history, one message after the other.  A save adds the messages
;; that are new to the history: its cost is what changed, not how long
;; the agent has worked.

(defun xide--agent-log-file (file)
  "History file that goes with the agent save FILE."
  (concat (file-name-sans-extension file) ".messages"))

(defun xide--agent-check-file (file)
  "What the last check of the work of the agent with the save FILE has printed."
  (concat (file-name-sans-extension file) ".check"))

(defun xide-check-log (agent)
  "The file with what the last check of AGENT's work has printed."
  (xide--agent-check-file (xide--agent-file agent)))

(defvar xide--agent-logged (make-hash-table :test #'eq :weakness 'key)
  "Agent -> (COUNT . LAST): its first COUNT messages, LAST the last of
them, are in its history file.")

(defun xide--write-sexps (file sexps &optional append)
  "Write SEXPS to FILE one after the other; with APPEND add them at its end.
A whole write goes through a temporary file, so FILE is never half new."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (dolist (s sexps) (prin1 s (current-buffer)) (insert "\n"))
      (xide--no-lock
        (if append
            (write-region nil nil file t 0)
          (let ((tmp (xide--tmp-file file)))
            (write-region nil nil tmp nil 0)
            (rename-file tmp file t)))))))

(defun xide--read-sexps (file)
  "The sexps in FILE, and whether it was read to its end: (SEXPS . WHOLE).
A write cut short leaves a broken last one: it is left out."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (goto-char (point-min))
    (let ((out nil) (whole t))
      (while (and whole (progn (skip-chars-forward " \t\n\r") (not (eobp))))
        (condition-case nil (push (read (current-buffer)) out)
          (error (setq whole nil))))
      (cons (nreverse out) whole))))

(defun xide-agent--read-history (agent)
  "Read AGENT's messages from its history file, and return them."
  (let* ((file (xide-agent-history agent))
         (log (if (file-exists-p file) (xide--read-sexps file) (list nil)))
         (msgs (car log)))
    ;; read whole: the next save only adds to it
    (when (cdr log)
      (puthash agent (cons (length msgs) (car (last msgs))) xide--agent-logged))
    (setf (xide-agent-history agent) msgs)))

(defun xide-agent--log-messages (agent file)
  "Bring AGENT's history FILE up to date with its messages.
The messages it lacks are added at its end; it is written whole when
the history is not what it holds followed by new messages."
  ;; not read in this session: nothing was said, FILE has it all
  (unless (equal (xide-agent-history agent) file)
    (let* ((msgs (xide-agent-messages agent))
           (st (gethash agent xide--agent-logged))
           (n (car st)))
      (if (and st (file-exists-p file)
               (or (= n 0) (eq (nth (1- n) msgs) (cdr st))))
          (when-let* ((new (nthcdr n msgs)))
            (xide--write-sexps file new t))
        (xide--write-sexps file msgs))
      (puthash agent (cons (length msgs) (car (last msgs))) xide--agent-logged))))

(defvar xide--agent-saved (make-hash-table :test #'eq :weakness 'key)
  "Agent -> `float-time' it was last written.")
(defvar xide--save-wake nil "Timer that brings back agents whose save waits.")

(defun xide-agent-save-later (agent)
  "Schedule AGENT to be written to disk."
  (cl-pushnew agent xide--dirty-agents)
  (unless xide--save-timer
    (setq xide--save-timer (run-with-idle-timer 2 nil #'xide-agent-save-dirty))))

(defun xide-agent-save-dirty ()
  "Write the dirty agents; one at work waits until its last write is old enough."
  (setq xide--save-timer nil)
  (let ((now (float-time)) (wait nil))
    (dolist (a xide--dirty-agents)
      (when (memq a xide--agents)
        (let ((left (- xide-agent-save-interval (- now (gethash a xide--agent-saved 0)))))
          (if (and (eq (xide-agent-status a) 'working) (> left 0))
              (push (cons a left) wait)
            (xide-agent-save a)))))
    (setq xide--dirty-agents (mapcar #'car wait))
    (when (and wait (not xide--save-wake))
      (setq xide--save-wake
            (run-with-timer (apply #'min (mapcar #'cdr wait)) nil
                            (lambda ()
                              (setq xide--save-wake nil)
                              (when (and xide--dirty-agents (not xide--save-timer))
                                (setq xide--save-timer
                                      (run-with-idle-timer 2 nil #'xide-agent-save-dirty)))))))))

(defun xide-agent-save (agent)
  "Write AGENT to disk: its state, and the messages its history lacks."
  (puthash agent (float-time) xide--agent-saved)
  (let ((file (xide--agent-file agent)) touched)
    (maphash (lambda (k v) (push (cons k v) touched)) (xide-agent-touched agent))
    ;; the history first: the state never names messages that are not there
    (xide-agent--log-messages agent (xide--agent-log-file file))
    (xide-write-sexp
     file
     (list :version 2
           :id (xide-agent-id agent) :name (xide-agent-name agent)
           :provider (xide-agent-provider agent) :model (xide-agent-model agent)
           :mode (xide-agent-mode agent) :root (xide-agent-root agent)
           :status (xide-agent-status agent) :detail (xide-agent-detail agent)
           ;; in the history file (an older XIDE sees no messages)
           :messages nil :history t
           :queue (xide-agent-queue agent) :results (xide-agent-results agent)
           :asked (xide-agent-asked agent)
           :touched touched :features (xide-agent-features agent)
           :focus (xide-agent-focus agent)
           :created (xide-agent-created agent) :updated (xide-agent-updated agent)
           :tokens-in (xide-agent-tokens-in agent) :tokens-out (xide-agent-tokens-out agent)
           :cost (xide-agent-cost agent) :allow (xide-agent-allow agent)
           :spark (xide-agent-spark agent)
           :worktree (xide-agent-worktree agent)
           :project (xide-agent-project agent) :branch (xide-agent-branch agent)
           :home (xide-agent-home agent) :session (xide-agent-session agent)
           :effort (xide-agent-effort agent)
           :tasks (xide-agent-tasks agent) :ctx (xide-agent-ctx agent)
           :ctx-window (xide-agent-ctx-window agent)
           :parent (xide-agent-parent agent) :role (xide-agent-role agent)
           :verdict (and (xide-agent-parent agent) (or (xide-agent-verdict agent) 'none))
           :pipeline (xide-agent-pipeline agent)
           :auto-pipeline (xide-agent-auto-pipeline agent)
           :mission (xide-agent-mission agent)
           :turns (xide-agent-turns agent) :remarks (xide-agent-remarks agent)
           :unsent (xide-agent-not-sent agent)))))

(defun xide-agent--from-plist (pl)
  "Rebuild an agent from saved plist PL."
  (let ((agent (xide-agent--create
                :id (plist-get pl :id) :name (plist-get pl :name)
                :provider (plist-get pl :provider) :model (plist-get pl :model)
                :mode (plist-get pl :mode) :root (plist-get pl :root)
                :status (plist-get pl :status) :detail (plist-get pl :detail)
                :history (plist-get pl :messages)
                :queue (plist-get pl :queue) :results (plist-get pl :results)
                :asked (plist-get pl :asked)
                :features (plist-get pl :features) :focus (plist-get pl :focus)
                :created (plist-get pl :created) :updated (plist-get pl :updated)
                :tokens-in (or (plist-get pl :tokens-in) 0)
                :tokens-out (or (plist-get pl :tokens-out) 0)
                :cost (or (plist-get pl :cost) 0.0)
                :allow (plist-get pl :allow) :spark (plist-get pl :spark)
                :worktree (plist-get pl :worktree)
                :project (plist-get pl :project) :branch (plist-get pl :branch)
                :session (plist-get pl :session) :effort (plist-get pl :effort)
                :tasks (plist-get pl :tasks) :ctx (plist-get pl :ctx)
                :ctx-window (plist-get pl :ctx-window)
                ;; (ids were not always unlike: one got that of its parent)
                :parent (and (not (equal (plist-get pl :parent) (plist-get pl :id))) (plist-get pl :parent))
                :role (plist-get pl :role)
                :known-verdict (plist-get pl :verdict)
                :pipeline (plist-get pl :pipeline)
                :auto-pipeline (plist-get pl :auto-pipeline)
                :mission (plist-get pl :mission)
                ;; (one that Emacs did not see the end of cannot be taken back)
                :turns (seq-remove (lambda (turn) (plist-get turn :open)) (plist-get pl :turns))
                :remarks (plist-get pl :remarks) :unsent (plist-get pl :unsent)
                :home (if (plist-get pl :home) (xide-dir (plist-get pl :home))
                        (xide-project-of (plist-get pl :root))))))
    (dolist (cell (plist-get pl :touched))
      (puthash (car cell) (cdr cell) (xide-agent-touched agent)))
    ;; A pipeline cannot outlive the Emacs that ran it.
    (when (eq (plist-get (xide-agent-pipeline agent) :status) 'running)
      (setf (xide-agent-pipeline agent)
            (plist-put (plist-put (copy-sequence (xide-agent-pipeline agent)) :status 'failed)
                       :note "interrupted (Emacs restarted)")))
    ;; A turn that was running when Emacs exited cannot be resumed, nor
    ;; one that waits for an answer to a CLI that is gone.
    (when (or (eq (xide-agent-status agent) 'working)
              (plist-get (xide-agent-pending-call agent) :cc-request))
      (dolist (c (xide-agent-queue agent))
        (push (list :id (plist-get c :id) :name (plist-get c :name)
                    :content "Interrupted (Emacs restarted)." :error t)
              (xide-agent-results agent)))
      (setf (xide-agent-queue agent) nil)
      (xide-agent--flush-results agent)
      (setf (xide-agent-status agent) 'stopped
            (xide-agent-detail agent) "interrupted by restart"))
    agent))

(defun xide-agent--sort-homes (home)
  "Give each agent saved with those of project HOME to its own project.
Projects whose paths look the same in plain letters shared a folder
once (see `xide--project-key').  Return what was read of those that
stay: ((FILE . PLIST) ...)."
  (let ((dir (expand-file-name (format "projects/%s/agents/" (xide--plain-key (xide-dir home)))
                               xide-data-directory))
        (stay nil))
    (when (file-directory-p dir)
      (dolist (f (directory-files dir t "\\.eld\\'"))
        (let* ((pl (xide-read-sexp f)) (its (plist-get pl :home))
               (to (if its (expand-file-name "agents/" (xide-project-dir its)) dir)))
          (if (equal to dir) (push (cons f pl) stay)
            (make-directory to t)
            (dolist (f (list f (xide--agent-log-file f) (xide--agent-check-file f)))
              (when (file-exists-p f) (rename-file f to t)))))))
    stay))

(defun xide-agent-load-all (&optional home)
  "Load the saved agents of project HOME (default: the current project).
Agents already registered are kept as they are."
  (let* ((home (or home xide-project (user-error "No XIDE project chosen")))
         (dir (expand-file-name "agents" (xide-project-dir home)))
         (known (xide-agent--sort-homes home)))
    (when (file-directory-p dir)
      (dolist (f (directory-files dir t "\\.eld\\'"))
        (let ((pl (if-let* ((cell (assoc f known))) (cdr cell) (xide-read-sexp f))))
          (when (and pl (plist-get pl :id) (not (xide-agent-by-id (plist-get pl :id))))
            (when (plist-get pl :history)
              ;; what was said is read when it is asked for
              (let ((lf (xide--agent-log-file f)))
                (when (> (or (file-attribute-size (file-attributes lf)) 0) 0)
                  (setq pl (plist-put pl :messages lf)))))
            (when-let* ((a (ignore-errors (xide-agent--from-plist pl))))
              (push a xide--agents)))))
      (setq xide--agents (sort xide--agents
                               (lambda (a b) (> (or (xide-agent-created a) 0)
                                                (or (xide-agent-created b) 0))))))))

(defun xide-agent--halt (agents)
  "Stop those of AGENTS that are at work.
Several are to go: what each of them runs takes its time to end, so all
are stopped before the first one goes (see `xide-agent--end').  What you
had queued for them is saved with those that are."
  (dolist (a agents)
    (when (memq (xide-agent-status a) '(working waiting))
      (ignore-errors
        (xide-agent-stop a (lambda (yours) (setf (xide-agent-unsent a) (string-join (delq nil (list (xide-agent-unsent a) yours)) "\n\n"))))))))

(defun xide-agent--end (agent)
  "AGENT goes: stop its turn, or what waits for a message to it."
  (xide-agent--halt (list agent))
  ;; (it may have been at work there when it got another provider's model)
  (when (or (xide-agent-cc-p agent) (xide-agent-cc agent)) (ignore-errors (xide-cc-retire agent))))

(defun xide-agent--focus-after (agent)
  "Who has the focus after AGENT: its parent, or the next in its project.
The first of all, if there is none."
  (let ((peers (seq-filter (lambda (a) (and (equal (xide-agent-home a) (xide-agent-home agent))
                                            (null (xide-agent-parent-agent a))))
                           xide--agents)))
    (or (xide-agent-parent-agent agent)
        (cadr (memq agent peers)) (cadr (memq agent (reverse peers)))
        (car (remq agent xide--agents)))))

(defun xide-agent-destroy (agent)
  "Stop AGENT, forget it and delete its saved state."
  (xide-agent--end agent)
  (when (eq xide--active-agent agent) (setq xide--active-agent (xide-agent--focus-after agent)))
  (setq xide--agents (delq agent xide--agents))
  (setq xide--dirty-agents (delq agent xide--dirty-agents))
  (let ((f (xide--agent-file agent)))
    (dolist (f (list f (xide--agent-log-file f) (xide--agent-check-file f)))
      (when (file-exists-p f) (delete-file f))))
  (xide-agent--emit agent 'destroyed))

(defun xide-agent-unload (agent)
  "Save AGENT and take it out of this session; its saved state stays.
It comes back when its project is opened again.  If it is at work, it
is stopped first."
  (xide-agent--end agent)
  (ignore-errors (xide-agent-save agent))
  (setq xide--agents (delq agent xide--agents))
  (setq xide--dirty-agents (delq agent xide--dirty-agents))
  (when (eq xide--active-agent agent) (setq xide--active-agent nil))
  (xide-agent--emit agent 'unloaded))

(provide 'xide-agent)
;;; xide-agent.el ends here
