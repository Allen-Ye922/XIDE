;;; xide-claude-code.el --- Agents powered by your Claude subscription  -*- lexical-binding: t; -*-

;;; Commentary:
;; Runs XIDE agents on the Claude Code CLI, which signs in with your
;; claude.ai subscription (Pro / Max) - no API key involved.
;;
;; One XIDE agent = one Claude Code session.  A turn starts
;;   claude -p --input-format stream-json --output-format stream-json
;;          --permission-prompt-tool stdio [--resume SESSION] ...
;; in the agent's directory.  Its JSON event stream is translated into the
;; usual XIDE agent events, so the chat, map and git panels work the same:
;;   stream_event deltas           -> streamed text / thinking
;;   assistant tool_use            -> "⟫ EDIT file" lines, change tracking
;;   control_request can_use_tool  -> AWAITING INPUT, answered with y / N
;;   result                        -> token usage, end of turn
;;   rate_limit_event              -> the plan's 5-hour / weekly quota
;;   background_tasks_changed      -> what goes on while the model rests
;;   session_state_changed         -> end of a turn that sent something out
;; The process exits when the turn ends (idle agents cost nothing); the
;; next turn - even after an Emacs restart - continues with --resume.  It
;; starts when you begin to write (see `xide-claude-start-ahead').

;;; Code:

(require 'xide-core)
(require 'xide-provider)
(require 'xide-agent)

(defcustom xide-claude-program nil
  "Claude Code executable.  nil means search the usual places."
  :type '(choice (const :tag "Auto-detect" nil) file) :group 'xide)

(defcustom xide-claude-extra-args nil
  "Extra arguments for every Claude Code run (e.g. (\"--fallback-model\" \"sonnet\"))."
  :type '(repeat string) :group 'xide)

(defcustom xide-claude-feature-prompt
  "You are running inside XIDE, an Emacs IDE that maps your changes to features.
Before you change files, write one line of the form
Feature: <short name of the feature or fix>
and repeat it whenever you move on to a different feature."
  "Appended to Claude Code's system prompt so edits can be grouped by feature."
  :type 'string :group 'xide)

;;;; Finding the CLI and the account

(defun xide-claude-program ()
  "Path of the Claude Code CLI, or nil."
  (or (and xide-claude-program (file-executable-p xide-claude-program) xide-claude-program)
      (executable-find "claude")
      (seq-find #'file-executable-p
                (if (eq system-type 'windows-nt)
                    ;; `~' is %APPDATA% in Emacs; Claude Code installs under the profile.
                    (let ((home (or (getenv "USERPROFILE") "~")))
                      (list (expand-file-name ".local/bin/claude.exe" home)
                            (expand-file-name ".claude/local/claude.exe" home)))
                  (list (expand-file-name "~/.local/bin/claude")
                        (expand-file-name "~/.claude/local/claude")
                        "/opt/homebrew/bin/claude" "/usr/local/bin/claude")))
      ;; Orca ships its own copy; use the newest one as a last resort.
      (let ((dir (expand-file-name "~/Library/Application Support/orca/agent-runtimes/claude")))
        (when (file-directory-p dir)
          (seq-find #'file-executable-p
                    (mapcar (lambda (v) (expand-file-name "claude" v))
                            (sort (directory-files dir t "\\`[0-9]")
                                  (lambda (a b) (version< (file-name-nondirectory b)
                                                          (file-name-nondirectory a))))))))))

(defun xide-claude-install-command ()
  "The shell command that installs Claude Code on this system."
  (if (eq system-type 'windows-nt)
      "in PowerShell: irm https://claude.ai/install.ps1 | iex"
    "curl -fsSL https://claude.ai/install.sh | bash"))

(defvar xide-cc-account nil
  "Result of `claude auth status' (alist), or nil when unknown.")
(defvar xide-cc-quota nil
  "Latest plan usage from Claude Code: plist (:five-hour U :five-hour-reset T
:seven-day U :seven-day-reset T :status S :until T :time TIME), U in 0..1.
:until is when it stops to refuse, if that is what :status says.")

(defun xide-cc-quota-of (window)
  "How much of your plan is used in WINDOW, `:five-hour' or `:seven-day'.
A cell (USED . RESET), USED in 0..1, RESET when that is over, or nil where
it is not known.  After that none is used, as far as we know."
  (when-let* ((used (plist-get xide-cc-quota window)))
    (let ((reset (plist-get xide-cc-quota (if (eq window :five-hour) :five-hour-reset :seven-day-reset))))
      (if (and reset (<= reset (float-time))) (list 0) (cons used reset)))))

(defun xide-cc-logged-in-p ()
  (eq (alist-get 'loggedIn xide-cc-account) t))

(defun xide-cc-refresh-account (&optional callback)
  "Ask the CLI who is signed in; then call CALLBACK with no arguments."
  (let ((prog (xide-claude-program)))
    (if (not prog)
        (progn (setq xide-cc-account nil) (when callback (funcall callback)))
      (let ((out ""))
        (make-process
         :name "xide-claude-auth" :noquery t :connection-type 'pipe
         :command (list prog "auth" "status")
         :filter (lambda (_p s) (setq out (concat out s)))
         :sentinel (lambda (p _e)
                     (unless (process-live-p p)
                       (setq xide-cc-account (ignore-errors (xide-json-decode out)))
                       (xide-invalidate 'models)
                       (when callback (funcall callback)))))))))

(defun xide-cc-ready-p ()
  "Non-nil when Claude Code is installed and signed in."
  (and (xide-claude-program) (xide-cc-logged-in-p)))

(defun xide-cc-login ()
  "Sign Claude Code in with your claude.ai account (opens the browser)."
  (let ((prog (or (xide-claude-program)
                  (user-error (concat "Claude Code is not installed: " (xide-claude-install-command))))))
    (xide-cc-refresh-account
     (lambda ()
       (if (xide-cc-logged-in-p)
           (message "XIDE: Claude Code already signed in (%s plan)"
                    (or (alist-get 'subscriptionType xide-cc-account) "claude.ai"))
         (message "XIDE: sign in to Claude in your browser - Emacs comes back when done")
         (make-process
          :name "xide-claude-login" :noquery t :connection-type 'pipe
          :command (list prog "auth" "login")
          :sentinel (lambda (p _e)
                      (unless (process-live-p p)
                        (xide-cc-refresh-account
                         (lambda ()
                           (xide--return-to-emacs)
                           (message (if (xide-cc-logged-in-p)
                                        (format "XIDE: Claude Code linked (%s plan)"
                                                (or (alist-get 'subscriptionType xide-cc-account) "claude.ai"))
                                      "XIDE: Claude sign-in did not finish"))))))))))))

(defun xide-cc-agent-p (agent)
  "Non-nil when AGENT runs on Claude Code."
  (eq (xide-provider-get (xide-agent-provider agent) :protocol) 'claude-code))

;;;; Per-agent runtime state (not saved)

(defun xide-cc--state (agent)
  (let ((st (xide-agent-cc agent)))
    (if (plist-get st :calls) st
      ;; may hold keys set before the first turn, like :fork-from
      (setf (xide-agent-cc agent)
            (append (list :buf nil :calls (make-hash-table :test #'equal) :feature nil :seq 0)
                    st)))))

(defun xide-cc--get (agent key) (plist-get (xide-cc--state agent) key))
(defun xide-cc--put (agent key val)
  (setf (xide-agent-cc agent) (plist-put (xide-cc--state agent) key val)))

;;;; Tool translation: Claude Code names -> XIDE names

(defun xide-cc--rel (agent file)
  (if (and file (file-name-absolute-p file)) (xide-agent-relpath agent file) file))

(defconst xide-cc--own "mcp__xide__"
  "How Claude Code's names for XIDE's own tools begin.")

(defun xide-cc--call (agent id name input)
  "XIDE call plist for Claude Code tool NAME with INPUT (alist)."
  (let* ((g (lambda (k) (alist-get k input)))
         (path (xide-cc--rel agent (funcall g 'file_path)))
         (pair
          (pcase name
            ("Read" (cons "read_file" `((path . ,path))))
            ("Edit" (cons "edit_file" `((path . ,path) (old_string . ,(funcall g 'old_string))
                                        (new_string . ,(funcall g 'new_string)))))
            ("MultiEdit" (let ((e (and (vectorp (funcall g 'edits)) (aref (funcall g 'edits) 0))))
                           (cons "edit_file" `((path . ,path) (old_string . ,(alist-get 'old_string e))
                                               (new_string . ,(alist-get 'new_string e))))))
            ("Write" (cons "write_file" `((path . ,path) (content . ,(funcall g 'content)))))
            ("Bash" (cons "run_shell" `((command . ,(funcall g 'command))
                                        (purpose . ,(funcall g 'description)))))
            ("Grep" (cons "grep" `((pattern . ,(funcall g 'pattern))
                                   (path . ,(xide-cc--rel agent (funcall g 'path))))))
            ("Glob" (cons "list_files" `((path . ,(funcall g 'pattern)))))
            ;; questions with options; the short labels stand for them where
            ;; there is one line
            ((and "AskUserQuestion"
                  (let qs (xide-agent-questions (list :cc-name name :cc-input input)))
                  (guard qs))
             (cons "ask_user"
                   `((question . ,(mapconcat (lambda (q) (alist-get 'question q)) qs "\n"))
                     (label . ,(mapconcat #'identity (delq nil (mapcar (lambda (q) (alist-get 'header q)) qs))
                                          " · ")))))
            ;; tools from XIDE's own MCP server: their own names
            ((and (pred (string-prefix-p xide-cc--own)) (guard (assoc (substring name (length xide-cc--own)) (xide-agent--own-tools agent))))
             (cons (substring name (length xide-cc--own)) input))
            (_ (cons name input)))))
    (let ((feature (xide-cc--get agent :feature)))
      (when (and feature (member (car pair) '("edit_file" "write_file")))
        (setcdr pair (append (cdr pair) `((purpose . ,feature))))))
    (list :id id :name (car pair) :input (cdr pair) :cc-name name :cc-input input)))

(defun xide-cc--kind (call)
  (pcase (plist-get call :name)
    ;; XIDE's own that only look; a lead's that act on agents ask
    ((guard (string-prefix-p xide-cc--own (or (plist-get call :cc-name) "")))
     (if (eq (xide-agent--tool-kind (plist-get call :name)) 'read) 'read 'other))
    ((or "edit_file" "write_file" "NotebookEdit") 'write)
    ("run_shell" 'shell)
    ((or "read_file" "grep" "list_files") 'read)
    ;; Bookkeeping of the agent's own task list: nothing to approve.  Nor is
    ;; it to have tools shown that it has.
    ((or "TodoWrite" "TaskCreate" "TaskUpdate" "TaskList" "TaskGet" "TaskOutput" "ToolSearch") 'read)
    (_ 'other)))

;;;; Change tracking for the map

(defun xide-cc--plan-file-p (agent file)
  "Non-nil when FILE is where Claude Code keeps AGENT's plan: none of its work."
  (and (string-match-p "/\\.claude[^/]*/plans/[^/]+\\.md\\'" file)
       (not (xide--in-dir-p file (xide-agent-root agent)))))

(defun xide-cc--track (agent call did)
  "Record a successful CALL in AGENT's feature map.
DID is what Claude Code says that it did: made a file, or wrote over one."
  (let* ((in (plist-get call :cc-input))
         (file (alist-get 'file_path in)))
    (when (and file (file-name-absolute-p file) (not (xide-cc--plan-file-p agent file)))
      (let ((rel (xide-agent-relpath agent file)))
        (pcase (plist-get call :name)
          ("read_file" (xide-agent--touch agent rel 'read))
          ((or "edit_file" "write_file")
           (let* ((write (equal (plist-get call :name) "write_file"))
                  (new (or (if write (alist-get 'content in)
                             (alist-get 'new_string (plist-get call :input)))
                           ""))
                  (old (or (if write (alist-get 'originalFile did)
                             (alist-get 'old_string (plist-get call :input)))
                           ""))
                  (rec nil))
             (when (file-readable-p file)
               (with-temp-buffer
                 (insert-file-contents file)
                 (goto-char (point-min))
                 (let ((line (if (and (not write) (not (string-empty-p new)) (search-forward new nil t))
                                 (line-number-at-pos (match-beginning 0))
                               1)))
                   (setq rec (list :purpose (or (xide-cc--get agent :feature)
                                                (xide-cc--get agent :turn-label))
                                   :line line :added (xide--count-lines new)
                                   :removed (xide--count-lines old)
                                   :symbols (xide--symbols-in-range line (max 1 (xide--count-lines new)))
                                   :new (or (equal (alist-get 'type did) "create")
                                            ;; (an edit may make a file, too)
                                            (and (not write) (equal (alist-get 'originalFile did) "")))
                                   :time (float-time))))))
             (when rec
               (xide-agent--touch agent rel 'edit rec)
               (when (xide--revert-visiting file)
                 (xide-agent--emit agent 'info (format "Warning: %s has unsaved changes in Emacs" rel)))))))))))

;;;; Talking to the process

(defun xide-cc--send (agent obj)
  (let ((p (xide-agent-proc agent)))
    (when (process-live-p p)
      (process-send-string p (concat (xide-json-encode obj) "\n")))))

(defun xide-cc--mcp-args (agent)
  "What AGENT's CLI is told of the tools that XIDE has for it.
They come from an MCP server inside XIDE, over the pipe to the CLI, and
those that only look run without asking."
  (when-let* ((tools (xide-agent--own-tools agent)))
    (list "--mcp-config" (xide-json-encode '((mcpServers . ((xide . ((type . "sdk") (name . "xide")))))))
          "--allowedTools" (mapconcat (lambda (tl) (concat xide-cc--own (car tl)))
                                      (seq-filter (lambda (tl) (eq (nth 3 tl) 'read)) tools) ","))))

(defun xide-cc--mcp (agent req then)
  "Call THEN with the JSON-RPC answer to the MCP message in control request REQ.
The CLI talks to an MCP server of type \"sdk\" this way.  There is one,
\"xide\", for an agent that has tools from XIDE (`xide-agent--own-tools').
The answer of a tool may come later."
  (let* ((msg (alist-get 'message req)) (id (alist-get 'id msg)) (method (alist-get 'method msg))
         (lead (eq (xide-agent-role agent) 'lead)) (tools (xide-agent--own-tools agent))
         (say (lambda (key what) (funcall then `((jsonrpc . "2.0") (id . ,(or id :null)) (,key . ,what)))))
         (no (lambda (fmt what) (funcall say 'error `((code . -32601) (message . ,(format fmt what)))))))
    (if (not (and (equal (alist-get 'server_name req) "xide") (or lead tools)))
        (funcall no "Server %s not found" (alist-get 'server_name req))
      (pcase method
        ("initialize"
         (funcall say 'result `((protocolVersion . ,(or (xide-alist-path msg 'params 'protocolVersion) "2025-06-18"))
                                (capabilities . ((tools . ,(make-hash-table))))
                                (serverInfo . ((name . "xide") (version . ,xide-version)))
                                ,@(unless lead `((instructions . ,(xide-code-instructions agent)))))))
        ("tools/list"
         ;; alwaysLoad: Claude Code would otherwise hide the tools behind its
         ;; ToolSearch, and the lead would have to look for them first.  Other
         ;; agents find theirs that way, when they need them: so they cost no
         ;; tokens, and a server that comes later does not change the prompt
         (funcall say 'result
                  `((tools . ,(vconcat (mapcar (lambda (tl)
                                                 `((name . ,(nth 0 tl)) (description . ,(nth 1 tl)) (inputSchema . ,(nth 2 tl))
                                                   ,(if lead '(_meta . ((anthropic/alwaysLoad . t)))
                                                      '(annotations . ((readOnlyHint . t))))))
                                               tools))))))
        ("tools/call"
         (let ((name (xide-alist-path msg 'params 'name))
               (done (lambda (text errorp)
                       (funcall say 'result `((content . [((type . "text") (text . ,text))])
                                              (isError . ,(if errorp t :false)))))))
           (if (assoc name tools) (xide-agent--call-own agent name (xide-alist-path msg 'params 'arguments) done)
             (funcall done (format "No tool %s in %s mode" name (xide-agent-mode agent)) t))))
        ("ping" (funcall say 'result (make-hash-table)))
        ;; a notification: nothing to answer, but the control request wants an ack
        ((guard (null id)) (funcall then `((jsonrpc . "2.0") (result . ,(make-hash-table)))))
        (_ (funcall no "Method not found: %s" method))))))

(defun xide-cc--answer (agent call allow &optional message)
  "Answer the permission request behind CALL."
  (xide-cc--send
   agent
   `((type . "control_response")
     (response . ((subtype . "success")
                  (request_id . ,(plist-get call :cc-request))
                  (response . ,(if allow
                                   `((behavior . "allow")
                                     (updatedInput . ,(or (plist-get call :cc-as-sent) (plist-get call :cc-input)
                                                          (make-hash-table)))
                                     ;; its plan is approved: in which mode it goes on
                                     ,@(when (xide-agent-plan call)
                                         `((updatedPermissions
                                            . [((type . "setMode") (destination . "session")
                                                (mode . ,(xide-cc--permission-mode (xide-agent-mode agent))))]))))
                                 `((behavior . "deny") (message . ,(or message "The user denied this action.")))))))))
  (setf (xide-agent-queue agent) (delq call (xide-agent-queue agent))))

(defun xide-cc--reason (agent req)
  "What makes the permission request REQ of AGENT's CLI a special one, or nil.
An edit is asked about also when edits are accepted, if it changes a
file outside the project or one that programs take commands from (git's
hooks, the shell's start-up files), or if a rule of yours says so."
  (let ((type (alist-get 'decision_reason_type req)) (why (alist-get 'decision_reason req))
        (proc (xide-agent-proc agent)))
    (cond ((equal type "safetyCheck") "programs take commands from it")
          ((and why (not (member type '("mode" "other")))) why)
          ;; one that accepts edits by itself asks about no ordinary one
          ((and proc (memq (car (process-get proc :settings)) '(auto smart)))
           (or why "Claude Code does not accept it by itself")))))

(defun xide-cc--verdict (agent call)
  "What AGENT's role and mode say to CALL: t to run it, a message to
refuse it with, or nil to ask the user."
  (let ((kind (xide-cc--kind call)) (mode (xide-agent-mode agent)))
    (cond
     ;; only you can answer it, in every mode
     ((xide-agent-questions call) nil)
     ((and (xide-agent-read-only-p agent) (eq kind 'write)) xide-read-only-refusal)
     ((and (eq kind 'shell)
           (xide-agent-shell-ok-p agent (alist-get 'command (plist-get call :input))))
      t)
     ((or (eq mode 'yolo) (eq kind 'read)) t)
     ;; leave to edit is for ordinary files
     ((and (eq kind 'write) (xide-agent--guard agent call)) nil)
     (t (or (and (member (plist-get call :name) (xide-agent-allow agent)) t)
            (and (memq mode '(auto smart)) (eq kind 'write)))))))

(defun xide-cc--ask-next (agent)
  "Ask the user about the first call of AGENT that waits for an answer.
Claude Code asks about several at once when they may run side by side:
each waits for its turn, unless what you said meanwhile settles it."
  (let (call verdict)
    (while (and (setq call (car (xide-agent-queue agent)))
                (setq verdict (xide-cc--verdict agent call)))
      (xide-cc--answer agent call (eq verdict t) (and (stringp verdict) verdict)))
    (when call
      (let ((qs (xide-agent-questions call)))
        (xide-agent--set-status agent 'waiting
                                (if qs (concat "asks: " (xide-agent-question-text call))
                                  (xide-agent--approval-text call)))
        (xide-agent--emit agent (if qs 'question 'approval) call)))))

(defun xide-cc--permission-mode (mode)
  "Claude Code --permission-mode for XIDE MODE."
  (pcase mode
    ('plan "plan")
    ('auto "acceptEdits")
    ('smart "auto")
    ('yolo "bypassPermissions")
    (_ "default")))

(declare-function xide-check-prompt "xide-pipeline")
(declare-function xide-lead-system-prompt "xide-lead")

(defun xide-cc--args (agent)
  (let ((model (xide-agent-model agent))
        (session (xide-agent-session agent))
        (lead (and (eq (xide-agent-role agent) 'lead) (fboundp 'xide-lead-system-prompt))))
    (append
     (list "-p" "--output-format" "stream-json" "--input-format" "stream-json"
           "--verbose" "--include-partial-messages"
           "--permission-prompt-tool" "stdio"
           "--permission-mode" (xide-cc--permission-mode (xide-agent-mode agent))
           "--append-system-prompt"
           (if lead (xide-lead-system-prompt agent)
             (concat xide-claude-feature-prompt
                     (when-let* ((check (and (fboundp 'xide-check-prompt) (xide-check-prompt agent)))) (concat "\n" check)))))
     (when (eq (xide-agent-mode agent) 'chat) (list "--tools" ""))
     (xide-cc--mcp-args agent)
     ;; read-only subagents: the CLI does not even offer the write tools
     (when (xide-agent-read-only-p agent)
       (list "--disallowedTools" "Edit,Write,MultiEdit,NotebookEdit"))
     (when (and model (not (member model '("" "default")))) (list "--model" model))
     (when-let* ((e (xide-agent-effective-effort agent))) (list "--effort" (symbol-name e)))
     (cond (session (list "--resume" session))
           ;; a /btw side thread starts as a copy of its parent's session
           ((xide-cc--get agent :fork-from)
            (list "--resume" (xide-cc--get agent :fork-from) "--fork-session")))
     xide-claude-extra-args)))

(defun xide-cc--spawn (agent)
  "Start the Claude Code process of AGENT for a new turn."
  (let* ((prog (or (xide-claude-program)
                   (error "Claude Code is not installed (%s)" (xide-claude-install-command))))
         (gen (xide-agent-gen agent))
         (stderr (generate-new-buffer " *xide-claude-stderr*"))
         (default-directory (file-name-as-directory (xide-agent-root agent)))
         (process-environment
          ;; it says when nothing comes back to it any more (see `xide-cc--over')
          (cons "CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS=1"
                (seq-remove (lambda (e) (string-prefix-p "CLAUDECODE=" e)) process-environment)))
         (proc (make-process
                :name (format "xide-claude-%s" (xide-agent-name agent))
                :command (cons prog (xide-cc--args agent))
                :connection-type 'pipe :noquery t :coding 'utf-8 :stderr stderr
                :filter (lambda (p chunk)
                          ;; when it last said something (see `xide-net-stall-seconds')
                          (process-put p :xide-last (float-time))
                          (when (= gen (xide-agent-gen agent)) (xide-cc--filter agent chunk p)))
                :sentinel (lambda (p _e)
                            (unless (process-live-p p)
                              (when (and (= gen (xide-agent-gen agent))
                                         (eq (xide-agent-proc agent) p))
                                (setf (xide-agent-proc agent) nil)
                                (xide-cc--forget-background agent)
                                ;; it cannot even wait: the message will say why
                                (when (and (process-get p :ahead) (not (process-get p :ending)))
                                  (xide-cc--put agent :no-ahead t))
                                ;; told to exit after its turn: no surprise
                                (when (and (memq (xide-agent-look agent) '(working waiting))
                                           (not (process-get p :ending)))
                                  (let ((msg (string-trim
                                              (with-current-buffer stderr
                                                (buffer-substring (max (point-min) (- (point-max) 400))
                                                                  (point-max))))))
                                    (xide-agent--emit agent 'error
                                                      (format "Claude Code exited%s"
                                                              (if (string-empty-p msg) "" (concat ": " msg))))
                                    (xide-agent--set-status agent 'error "Claude Code exited"))))
                              (kill-buffer stderr)
                              ;; what waited for that (see `xide-cc--ending')
                              (when-let* ((then (process-get p :then))) (funcall then)))))))
    (xide-cc--put agent :buf nil)
    ;; it waits for the model until it runs a tool (see `xide-cc--tools')
    (process-put proc :xide-net t)
    (process-put proc :xide-last (float-time))
    (process-put proc :settings (xide-cc--settings agent))
    (setf (xide-agent-proc agent) proc)))

(defun xide-cc--settings (agent)
  "What a running CLI of AGENT cannot be told any more: its mode and so on."
  (list (xide-agent-mode agent) (xide-agent-model agent) (xide-agent-effective-effort agent)))

(defun xide-cc-start-turn (agent text &optional continuing)
  "Send TEXT to AGENT's Claude Code session (starting the process if needed).
It goes out once no CLI of AGENT is ending any more; only the message
waits for that, not Emacs.  CONTINUING: TEXT carries on with a turn the
network cut off; the turn keeps what it was about."
  ;; a message that waited for the turn before it finds that one's CLI:
  ;; another mode chosen meanwhile needs a new one
  (let ((p (xide-agent-proc agent)))
    (when (and (process-live-p p)
               (not (and (equal (process-get p :settings) (xide-cc--settings agent))
                         ;; started ahead: all it was told is as it would be now
                         (member (process-get p :ahead) (list nil (xide-cc--start-key agent)))))
               (not (xide-cc--retune agent p)))
      (xide-cc-leave agent)))
  ;; (a subagent may still wait for your answer)
  (unless (xide-agent-pending-call agent)
    (xide-agent--set-status agent 'working "thinking..."))
  (if-let* ((old (xide-cc--ending agent)))
      (let ((gen (xide-agent-gen agent)))
        (process-put old :then (lambda ()
                                 ;; unless you stopped it meanwhile
                                 (when (= gen (xide-agent-gen agent))
                                   (xide-cc-start-turn agent text continuing))))
        (run-at-time 3 nil (lambda () (when (process-live-p old) (delete-process old)))))
    (xide-cc--put agent :stopping nil)
    (xide-cc--put agent :cut-off nil)
    (xide-cc--use-ahead agent)
    (unless continuing
      (xide-agent--emit agent 'begins)
      (xide-cc--put agent :turn-label (xide-truncate (car (split-string (or (xide-agent--request-text agent) text) "\n")) 48))
      (setq text (xide-cc--with-unheard agent text))
      (xide-cc--put agent :turn-text text)
      (xide-cc--put agent :feature nil))
    ;; what it goes back to once a plan of it is approved
    (unless (memq (xide-agent-mode agent) '(plan chat)) (xide-cc--put agent :worked (xide-agent-mode agent)))
    (xide-cc--begins agent)
    (xide-cc--put agent :retrying nil)
    (xide-net--watch-start)
    (condition-case err
        (progn
          (unless (process-live-p (xide-agent-proc agent)) (xide-cc--spawn agent))
          (xide-cc--tools agent nil)
          (xide-cc--send agent `((type . "user")
                                 (message . ((role . "user") (content . ,text))))))
      (error (xide-agent--fail agent (error-message-string err))))))

;;;; Started ahead of the message
;;
;; Claude Code takes its time to start: a tenth of a second by itself, a
;; second or more where MCP servers and SessionStart hooks start with it.
;; So the CLI of an agent at rest starts when you begin to write to it,
;; and your message finds it ready.  Until then it asks the API nothing.

(defcustom xide-claude-start-ahead 120
  "Seconds for which a Claude Code CLI waits for the message you write, or nil.
When you begin to write to an agent at rest, its CLI is started, with
your MCP servers and SessionStart hooks: the message then goes out at
once.  One at a time waits so (some 60 MB); it sends nothing to the API,
and ends when you have not typed for this long.  nil: a CLI is started
only when there is a message to send."
  :type '(choice (const :tag "Start with the message" nil) (number :tag "Seconds")) :group 'xide)

(defvar xide-cc--ahead nil "The CLI (a process) that was last started ahead of a message.")
(defvar xide-cc--ahead-typed 0 "When you last typed to an agent at rest (a float time).")
(defvar xide-cc--ahead-soon nil "Timer that is about to start a CLI ahead.")
(defvar xide-cc--ahead-end nil "Timer that ends the CLI started ahead if no message comes.")

(defun xide-cc--start-key (agent)
  "All that AGENT's CLI is told when it starts."
  (cons (xide-agent-root agent) (xide-cc--args agent)))

(defun xide-cc--rests-p (agent)
  "Non-nil when AGENT runs on Claude Code and has no turn under way."
  (and (xide-agent-cc-p agent) (not (memq (xide-agent-status agent) '(working waiting)))))

(defun xide-cc-writing (agent)
  "You are writing to AGENT: get its CLI ready for the message.
Called with each key you type."
  (when (and xide-claude-start-ahead (xide-cc--rests-p agent))
    (setq xide-cc--ahead-typed (float-time))
    (unless (or xide-cc--ahead-soon (xide-cc--get agent :no-ahead)
                ;; git still writes its worktree: a key later
                (xide--making (xide-agent-root agent))
                (let ((p (xide-agent-proc agent))) (and (process-live-p p) (not (process-get p :ending)))))
      ;; what you typed is on the screen first
      (setq xide-cc--ahead-soon (run-at-time 0.05 nil #'xide-cc--start-ahead agent)))))

(defun xide-cc--start-ahead (agent)
  "Start the CLI of AGENT, which is at rest, ahead of its next message."
  (setq xide-cc--ahead-soon nil)
  (when (and (xide-cc--rests-p agent) (memq agent xide--agents) (not (xide-cc--get agent :no-ahead)))
    (if-let* ((old (xide-cc--ending agent)))
        (process-put old :then (lambda () (xide-cc--start-ahead agent)))
      (unless (process-live-p (xide-agent-proc agent))
        (xide-cc--drop-ahead)
        (condition-case nil
            (let ((p (xide-cc--spawn agent)))
              (process-put p :ahead (xide-cc--start-key agent))
              (setq xide-cc--ahead p)
              (xide-cc--ahead-watch))
          ;; the message will say what is wrong
          (error (xide-cc--put agent :no-ahead t)))))))

(defun xide-cc--ahead-watch ()
  "End the CLI started ahead once you have not typed for a while."
  (when xide-cc--ahead-end (cancel-timer xide-cc--ahead-end))
  (setq xide-cc--ahead-end nil)
  (when (and (process-live-p xide-cc--ahead) (process-get xide-cc--ahead :ahead))
    (let ((left (- (+ xide-cc--ahead-typed (or xide-claude-start-ahead 0)) (float-time))))
      (if (> left 0)
          (setq xide-cc--ahead-end (run-at-time left nil #'xide-cc--ahead-watch))
        (xide-cc--drop-ahead)))))

(defun xide-cc--drop-ahead (&optional agent)
  "End the CLI that waits for a message, if any; with AGENT, only AGENT's.
Return non-nil if there was one."
  (let ((p xide-cc--ahead))
    (when (and (process-live-p p) (process-get p :ahead) (not (process-get p :ending))
               (or (null agent) (eq p (xide-agent-proc agent))))
      (setq xide-cc--ahead nil)
      (xide-cc--hang-up p)
      t)))

(defun xide-cc-settings-changed (agent)
  "AGENT has another model, mode or effort: a CLI that waits has the old ones.
You are writing a message then, so another takes its place, once you
have made your choice: the next mode may be a key away."
  (when (xide-cc--drop-ahead agent)
    (when xide-cc--ahead-soon (cancel-timer xide-cc--ahead-soon))
    (setq xide-cc--ahead-soon (run-at-time 0.5 nil #'xide-cc--start-ahead agent))))

(defvar xide-cc--leaving nil
  "CLIs that end after their agents went: (PROCESS ID FOLDER).
ID is the agent's, FOLDER the one they run in.")

(defun xide-cc-retire (agent)
  "AGENT, at rest, goes: its CLIs end, and nobody waits for them.
That takes them a quarter of a second, and seconds without a network.
Who needs their folder does wait (see `xide-cc-gone')."
  (xide-cc--put agent :no-ahead t)
  (xide-cc--drop-ahead agent)
  ;; one whose commands still run would go on for as long as they do
  (when (and (xide-cc--get agent :background) (process-live-p (xide-agent-proc agent)))
    (xide-cc--terminate (xide-agent-proc agent)))
  (dolist (p (list (xide-agent-proc agent) (xide-cc--get agent :stopping)))
    (when (process-live-p p)
      (push (list p (xide-agent-id agent) (xide-agent-root agent)) xide-cc--leaving)
      (run-at-time 3 nil (lambda ()
                           (setq xide-cc--leaving (assq-delete-all p xide-cc--leaving))
                           (when (process-live-p p) (delete-process p)))))))

(defun xide-cc-gone (dirs)
  "Wait until no CLI of an agent that is gone runs in one of DIRS.
They go next, say: it may still write there, and Windows keeps a folder
that a program is in."
  (pcase-dolist (`(,p ,_ ,root) xide-cc--leaving)
    (when (seq-some (lambda (d) (string-prefix-p (xide-dir d) (xide-dir root))) dirs)
      (unless (xide-cc--ends-p p) (delete-process p)))))

(defun xide-cc--use-ahead (agent)
  "AGENT's next message is here: what was started ahead for it goes to work."
  (xide-cc--put agent :no-ahead nil)
  (let ((p (xide-agent-proc agent)))
    (when (and (process-live-p p) (process-get p :ahead))
      (process-put p :ahead nil)
      (setq xide-cc--ahead nil)
      (xide-cc--ahead-watch)
      (dolist (ev (nreverse (process-get p :early))) (xide-cc--event agent ev))
      (process-put p :early nil))))

(defun xide-cc--early (agent proc ev)
  "Handle EV, which PROC, AGENT's CLI, says before it has a message."
  (pcase (alist-get 'type ev)
    ;; it gets to know a lead's tools as it starts
    ("control_request" (xide-cc--event agent ev))
    ;; it cannot go on: its session is gone, say.  The one that is started
    ;; with the message finds out the same
    ("result" (process-put proc :ending t) (xide-cc--put agent :no-ahead t))
    ;; a session without a message in it cannot be resumed: not noted yet
    (_ (process-put proc :early (cons ev (process-get proc :early))))))

(defun xide-cc--with-unheard (agent text)
  "TEXT to AGENT, after what its CLI was told before and did not read.
That is so where you stopped it at once, or where it did not start.  A
slash command goes by itself: within a message it would be none."
  (unless (string-prefix-p "/" text)
    (when-let* ((before (xide-cc--get agent :unheard)))
      ;; said again, it is said once
      (setq text (if (string-suffix-p (concat "\n\n" text) (concat "\n\n" before)) before
                   (concat before "\n\n" text))))
    (xide-cc--put agent :unheard text))
  text)

(defun xide-cc-take-unheard (agent)
  "Return, once, what AGENT's CLI was told and had not read when it ended."
  (prog1 (xide-cc--get agent :unheard) (xide-cc--put agent :unheard nil)))

(defun xide-cc-continue (agent &optional prompt)
  "Carry on with AGENT's turn, which was cut off: resume its session.
It is told PROMPT, or that the network failed.  Claude Code kept the
turn's request in the session; without a session yet, the request is sent
again."
  (let ((prompt (or prompt xide-net-continue-prompt)))
    (xide-cc-start-turn agent (if (xide-agent-session agent) prompt
                                (or (xide-cc--get agent :turn-text) prompt))
                        t)))

(defun xide-cc--tools (agent ids &optional done)
  "Tool calls IDS of AGENT start to run; with DONE, they are over.
While a tool runs, the CLI's silence is no sign of a dead connection."
  (let ((open (xide-cc--get agent :tools)))
    (dolist (id ids) (setq open (if done (delete id open) (cons id open))))
    (xide-cc--put agent :tools open)
    (when-let* ((p (xide-agent-proc agent)))
      (process-put p :xide-net (null open))
      (process-put p :xide-last (float-time)))))

(defun xide-cc--net-error-p (ev)
  "Non-nil when result EV failed because the API could not be reached."
  (let ((kind (alist-get 'api_error ev)))
    (if (stringp kind)
        (member kind '("connection_failed" "request_timeout"))
      ;; Claude Code before it said why: only the message tells
      (string-match-p (concat "\\`\\(?:API Error:? *(?\\)?\\(?:Connection error\\|Request timed out"
                              "\\|Unable to connect\\|Can't reach\\|Connection \\(?:refused\\|dropped\\|reset\\)\\)")
                      (or (alist-get 'result ev) "")))))

(defun xide-cc--limit-p (agent ev)
  "Non-nil when result EV of AGENT failed because of a usage limit of your plan."
  (let ((kind (alist-get 'api_error ev)))
    (if (stringp kind) (equal kind "usage_limit_reached")
      ;; Claude Code before it said why
      (and (xide-cc--get agent :limit) (string-match-p "\\blimit\\b" (or (alist-get 'result ev) ""))))))

(defun xide-cc--answered (agent detail)
  "AGENT has what it waited for from you, and is at work again, with DETAIL.
Ask about the next call that waits."
  (xide-agent--set-status agent 'working
                          ;; its model may be through with its turn: a subagent asked
                          (or (and (xide-cc--get agent :over) (xide-agent-background-text agent)) detail))
  (xide-cc--ask-next agent))

(defun xide-cc-approve (agent call &optional other)
  "Let AGENT's CLI run CALL; ask about the next one that waits.
When CALL is its plan, AGENT goes on in the first mode that
`xide-agent-plan-modes' gives, or in the OTHER one."
  (let ((mode (and (xide-agent-plan call) (nth (if other 1 0) (xide-agent-plan-modes agent)))))
    (when mode
      (xide-cc--put agent :worked mode)
      (unless (eq mode (xide-agent-mode agent)) (xide-agent-set-mode agent mode)))
    (xide-cc--answer agent call t)
    (xide-cc--answered agent (if mode "carrying out its plan" (format "running %s" (plist-get call :name))))))

(defun xide-cc--refusal (reason)
  "What the model is told when the user refuses a call because of REASON."
  (concat "The user denied this action."
          (if (and reason (not (string-empty-p reason))) (concat " Reason: " reason) "")))

(defun xide-cc-answer (agent call answers)
  "Give AGENT's CLI your ANSWERS to the questions of CALL.
They are an alist (QUESTION . ANSWER).  Ask about the next call that waits."
  (let ((given (make-hash-table :test #'equal))
        (input (or (plist-get call :cc-as-sent) (plist-get call :cc-input))))
    (pcase-dolist (`(,question . ,answer) answers) (puthash question answer given))
    (plist-put call :cc-as-sent (cons (cons 'answers given) (assq-delete-all 'answers (copy-sequence input)))))
  (xide-cc--answer agent call t)
  (xide-cc--answered agent "continuing..."))

(defun xide-cc-deny (agent call reason)
  "Refuse CALL of AGENT because of REASON; ask about the next one that waits."
  (xide-cc--answer agent call nil
                   (cond ((xide-agent-questions call) xide-agent-no-answer)
                         ((xide-agent-plan call) (xide-agent-plan-answer reason))
                         (t (xide-cc--refusal reason))))
  (xide-cc--answered agent "continuing..."))

(defun xide-cc-deny-all (agent reason)
  "Refuse every call of AGENT that waits for an answer because of REASON.
Not those of its subagents, which do not hear what you say to AGENT."
  (dolist (c (seq-remove (lambda (c) (plist-get c :by)) (xide-agent-queue agent)))
    (xide-cc--answer agent c nil (xide-cc--refusal reason)))
  (xide-cc--answered agent "continuing..."))

(defun xide-cc-stop (agent)
  "Stop AGENT's Claude Code turn; the session stays resumable."
  (let ((p (xide-agent-proc agent)))
    (setf (xide-agent-proc agent) nil (xide-agent-queue agent) nil)
    (xide-cc--forget-background agent)
    (when (process-live-p p)
      (xide-cc--put agent :stopping p)
      (xide-cc--terminate p))))

(defun xide-cc--terminate (proc)
  "End PROC, a Claude Code CLI at work, and the command it runs.
Killed at once, the CLI would leave its command running: it gets a
moment to end both."
  (process-put proc :ending t)
  (ignore-errors
    (if (eq system-type 'windows-nt)
        ;; no such signal there: /T takes along what the CLI started
        (call-process "taskkill" nil 0 nil "/T" "/F" "/PID" (number-to-string (process-id proc)))
      ;; its group: `claude' may be a script that runs the CLI
      (signal-process (- (process-id proc)) 'SIGTERM)))
  (run-at-time 3 nil (lambda () (when (process-live-p proc) (delete-process proc)))))

;;;; Work in the background
;;
;; The subagents that Claude Code sends out run in the background, and so
;; does a command that the model starts that way.  The model ends its turn
;; meanwhile.  Once one of them is through, Claude Code tells the model,
;; which goes on by itself.  So while a subagent is out the agent is at
;; work, although its model rests: what the subagent wants to do is asked
;; here, and a message to the agent goes out at once, as its CLI can take
;; it.  The turn is over when Claude Code says so.  (Told to exit before, a
;; CLI cannot ask any more, and the next message would end it with all
;; that it has going.)
;;
;; A command does not hold the agent up: it may be a server, which runs
;; until somebody stops it.  The agent is done, and its CLI stays, with
;; the command, until that ends, you stop it, or the agent goes.

(defcustom xide-claude-command-wait 600
  "Seconds that others wait for the commands an agent left running.
An agent is done when its model is, also while a command that it started
in the background goes on, like a server.  But what comes next in a
mission or a pipeline needs to find its work finished: there an agent is
done once it gave its verdict, or its commands are through, or after
this time, and what then still runs is stopped."
  :type 'number :group 'xide)

;; In an agent's state (`xide-cc--get'): :background, what it has running
;; (see `xide-agent-background'); :over, a cell while its model is through
;; with its turn and its CLI stays, the cdr a timer that waits for it to go
;; on; :subs, what its subagents are called, by id; :ended, what was
;; through last; :cut-off, with what to tell it to go on with a turn that
;; waited, when it went on by itself with something else.  Of its CLI, a
;; process: :tells, it says when nothing comes back to it any more;
;; :sent-out, it had something in the background.

(defun xide-cc--begins (agent)
  "AGENT's model begins a turn, or AGENT has no CLI any more."
  (when-let* ((tm (cdr (xide-cc--get agent :over)))) (cancel-timer tm))
  (xide-cc--put agent :over nil)
  (xide-cc--put agent :tools nil))

(defun xide-cc--forget-background (agent)
  "Nothing that AGENT had running in the background goes on."
  (xide-cc--begins agent)
  (xide-cc--put agent :subs nil)
  (when (xide-cc--get agent :background)
    (xide-cc--put agent :background nil)
    (xide-agent--emit agent 'background)))

(defun xide-cc--unless-it-goes-on (agent seconds fn)
  "Call FN with AGENT unless its model begins a turn within SECONDS."
  (let ((over (xide-cc--get agent :over)))
    (when (cdr over) (cancel-timer (cdr over)))
    (setcdr over (run-at-time seconds nil (lambda ()
                                            (when (eq over (xide-cc--get agent :over))
                                              (funcall fn agent)))))))

(defun xide-cc--background (agent tasks)
  "TASKS, a vector of alists, is all that AGENT has running in the background now."
  (let ((had (xide-cc--get agent :background)) (p (xide-agent-proc agent)))
    ;; (an older CLI would not say when it is through with them)
    (when (and p (process-get p :tells))
      (when (> (length tasks) 0) (process-put p :sent-out t))
      (xide-cc--put agent :background
                    (mapcar (lambda (task)
                              (let ((id (alist-get 'task_id task)))
                                (or (seq-find (lambda (b) (equal (plist-get b :id) id)) had)
                                    (list :id id :what (xide-agent-flat (or (alist-get 'description task) ""))
                                          :command (equal (alist-get 'task_type task) "local_bash")
                                          :since (float-time)))))
                            tasks))
      (xide-agent--emit agent 'background)
      (when (xide-cc--get agent :over) (xide-cc--rests agent)))))

(defun xide-cc--rests (agent)
  "AGENT's model rests: say what goes on meanwhile."
  (let ((text (xide-agent-background-text agent)))
    (cond ((not text)
           ;; the model hears at once that the last one is through, and goes on
           (xide-cc--unless-it-goes-on agent 3 #'xide-cc--settle))
          ((eq (xide-agent-status agent) 'working) (xide-agent--set-status agent 'working text)))))

(defun xide-cc--over (agent)
  "AGENT's model is through with its turn.  So is AGENT, unless more is to come."
  (let ((p (xide-agent-proc agent)))
    (if (not (and (process-live-p p) (process-get p :sent-out)))
        (progn (xide-cc--forget-background agent)
               (xide-cc--settle agent))
      (xide-cc--put agent :over (list t))
      ;; silence is no sign of a dead connection now
      (process-put p :xide-net nil)
      (xide-cc--rests agent))))

(defun xide-cc--awaited-p (agent)
  "Non-nil when something else goes on as soon as AGENT is done."
  (and (not (eq (xide-agent-role agent) 'btw))
       (or (xide-agent-parent agent) (xide-agent-mission agent)
           (eq (plist-get (xide-agent-pipeline agent) :status) 'running))))

(defun xide-cc--settle (agent &optional late)
  "Nothing comes back to AGENT's model by itself any more: its turn is over.
Commands may still run: their CLI stays, unless something else has to go
on with AGENT's work.  LATE: that has waited for them long enough."
  (let ((left (xide-agent-background agent)) (awaited (xide-cc--awaited-p agent)))
    (cond
     ;; the turn is not over: XIDE carries on with it, once it can
     ((memq (xide-agent-look agent) '(offline held))
      (unless left
        (xide-cc--begins agent)
        (xide-cc--end-process agent)))
     ((and left awaited (not late) (not (xide-agent-verdict agent)))
      (xide-cc--unless-it-goes-on agent xide-claude-command-wait (lambda (a) (xide-cc--settle a t))))
     (t
      (when (and left late)
        (xide-agent--emit agent 'info (format "Stopped after %s: %s" (xide-format-duration xide-claude-command-wait)
                                              (xide-agent-background-names agent))))
      (when (or awaited (not left))
        (xide-cc--begins agent)
        (xide-cc--end-process agent))
      (when (memq (xide-agent-status agent) '(working waiting))
        (xide-agent--set-status agent 'done "turn complete"))))))

(defun xide-cc--wakes (agent)
  "AGENT's model goes on by itself: something in the background is through."
  ;; it hears of that only: the turn that waits is still to be done
  (pcase (xide-agent-look agent)
    ('held (xide-cc--put agent :cut-off xide-limit-continue-prompt))
    ('offline (xide-cc--put agent :cut-off xide-net-continue-prompt)))
  (xide-cc--begins agent)
  (xide-cc--tools agent nil)
  (xide-agent--net-asks agent)
  (pcase (xide-agent-status agent)
    ;; a subagent still asks you something
    ('waiting nil)
    (st (unless (eq st 'working)
          (setf (xide-agent-turn-start agent) (float-time))
          (xide-agent--emit agent 'wake (xide-cc--get agent :ended)))
        (xide-net--watch-start)
        (xide-agent--set-status agent 'working "thinking...")))
  (xide-cc--put agent :ended nil))

(defun xide-cc-stop-background (agent)
  "End what AGENT, which is done, left running in the background."
  (let ((what (xide-agent-background-names agent)))
    (cl-incf (xide-agent-gen agent))
    (xide-cc-stop agent)
    (xide-agent--emit agent 'info (concat "Stopped: " what))))

(defun xide-cc-leave (agent)
  "AGENT goes on without the CLI that it has: that ends, and all it runs."
  (let ((runs (xide-agent-background-names agent)) (p (xide-agent-proc agent)))
    (xide-cc--end-process agent)
    (xide-cc--put agent :stopping p)
    (unless (string-empty-p runs) (xide-agent--emit agent 'info (concat "Stopped: " runs)))))

(defconst xide-cc--strict-first '(plan edit auto smart yolo)
  "The modes, each letting a CLI do more by itself than the one before.")

(defun xide-cc--tell-mode (agent proc mode)
  "Tell PROC, AGENT's CLI, to go on in MODE, now."
  (let ((id (format "xide-mode-%x" (random #x10000000))))
    (process-put proc :mode-asked id)
    (process-put proc :settings (cons mode (cdr (process-get proc :settings))))
    (xide-cc--send agent `((type . "control_request") (request_id . ,id)
                           (request . ((subtype . "set_permission_mode")
                                       (mode . ,(xide-cc--permission-mode mode))))))))

(defun xide-cc-mode-changed (agent)
  "AGENT has another mode: a stricter one holds for its CLI at once.
It may be at work, or go on by itself when what it left running ends.
One that lets it do more can wait for the next message, unless this CLI
was made stricter before: you may step through the modes."
  (let* ((p (xide-agent-proc agent)) (had (and (processp p) (car (process-get p :settings))))
         (mode (xide-agent-mode agent))
         ;; its tools cannot be taken from it: it asks before it uses them
         (now (if (eq mode 'chat) 'edit mode)))
    (when (and (process-live-p p) (not (process-get p :ending)) (not (process-get p :ahead))
               (memq had xide-cc--strict-first) (not (eq had now))
               ;; the answer to its plan says in which mode it goes on
               (not (seq-some #'xide-agent-plan (xide-agent-queue agent)))
               (or (process-get p :mode-asked) (memq had (memq now xide-cc--strict-first))))
      (xide-cc--tell-mode agent p now))))

(defun xide-cc--mode-answer (agent ev)
  "EV is what AGENT's CLI says to a request.  Where it refuses the mode
that it was told last (`smart' is not there for every model), it asks
before all it does, and XIDE answers as AGENT's mode says."
  (let ((p (xide-agent-proc agent)) (r (alist-get 'response ev)))
    (when (and (processp p) (equal (alist-get 'subtype r) "error")
               (equal (alist-get 'request_id r) (process-get p :mode-asked))
               (not (eq (car (process-get p :settings)) 'edit)))
      (xide-cc--tell-mode agent p 'edit))))

(defun xide-cc--retune (agent proc)
  "Tell PROC, AGENT's CLI, which mode, model and effort AGENT has now.
Non-nil if that will do.  Another CLI, with what it is told as it
starts, is as good, unless this one has something going."
  (pcase-let ((`(,mode ,model ,effort) (process-get proc :settings))
              (`(,mode1 ,model1 ,effort1) (xide-cc--settings agent))
              (tell (lambda (&rest request)
                      (xide-cc--send agent `((type . "control_request") (request_id . ,(format "xide-%x" (random #x10000000)))
                                             (request . ,request))))))
    (when (and (process-get proc :sent-out) (not (process-get proc :ending))
               ;; (which tools it has is settled as it starts)
               (not (memq 'chat (list mode mode1))))
      (unless (eq mode mode1)
        (funcall tell '(subtype . "set_permission_mode") `(mode . ,(xide-cc--permission-mode mode1))))
      (unless (equal model model1)
        (funcall tell '(subtype . "set_model")
                 `(model . ,(if (member model1 '(nil "")) "default" model1))))
      (unless (eq effort effort1)
        (funcall tell '(subtype . "apply_flag_settings")
                 `(settings . ((effortLevel . ,(if effort1 (symbol-name effort1) :null))))))
      (process-put proc :settings (xide-cc--settings agent))
      t)))

(defun xide-cc--sent-out (agent ev)
  "EV is how far something has come that AGENT started: a subagent, say."
  (let ((id (alist-get 'task_id ev)) (kind (alist-get 'subtype ev)) (u (alist-get 'usage ev)))
    (pcase kind
      ("task_started"
       (xide-cc--put agent :subs (cons (cons id (alist-get 'description ev)) (xide-cc--get agent :subs))))
      ("task_notification"
       (xide-cc--put agent :subs (assoc-delete-all id (xide-cc--get agent :subs)))
       ;; what the model goes on with, if it has ended its turn
       (when (seq-some (lambda (b) (equal (plist-get b :id) id)) (xide-cc--get agent :background))
         (xide-cc--put agent :ended (and (not (eq (alist-get 'summary_is_report ev) t)) (alist-get 'summary ev))))))
    (when-let* ((call (gethash (or (alist-get 'tool_use_id ev) "") (xide-cc--get agent :calls)))
                ((member (plist-get call :cc-name) '("Agent" "Task"))))
      (xide-agent--emit agent 'step call
                        (list :steps (alist-get 'tool_uses u)
                              :now (and (equal kind "task_progress") (alist-get 'description ev))
                              :seconds (and (numberp (alist-get 'duration_ms u)) (/ (alist-get 'duration_ms u) 1000.0))
                              :end (and (equal kind "task_notification") (or (alist-get 'status ev) "completed")))))))

(defun xide-cc--subagent (agent ev)
  "Handle EV, what a subagent of AGENT did or got.
Its steps are not AGENT's own: in the chat they are counted on the step
that sent it out.  The files it changes are AGENT's work all the same."
  (let ((calls (xide-cc--get agent :calls)))
    (seq-doseq (b (let ((c (xide-alist-path ev 'message 'content))) (if (vectorp c) c [])))
      (pcase (alist-get 'type b)
        ("tool_use"
         (puthash (alist-get 'id b) (xide-cc--call agent (alist-get 'id b) (alist-get 'name b) (alist-get 'input b))
                  calls))
        ("tool_result"
         (let* ((id (alist-get 'tool_use_id b)) (call (gethash id calls)))
           (remhash id calls)
           (when (and call (not (eq (alist-get 'is_error b) t)))
             (xide-cc--track agent call (let ((did (alist-get 'tool_use_result ev))) (and (consp did) did))))))))))

;;;; Event stream

(defun xide-cc--filter (agent chunk &optional proc)
  "Handle CHUNK of the event stream of AGENT's CLI, PROC: a JSON event per line.
A line that comes in several reads (a big tool result) waits in pieces
and is joined once, when it is complete: its cost stays its length."
  (let ((pending (let ((b (xide-cc--get agent :buf)))
                   (if (stringp b) (and (> (length b) 0) (list b)) b)))
        (lines nil) (start 0) nl)
    (while (setq nl (string-search "\n" chunk start))
      (let ((piece (substring chunk start nl)))
        (push (if (not pending) piece
                (prog1 (apply #'concat (nreverse (cons piece pending)))
                  (setq pending nil)))
              lines))
      (setq start (1+ nl)))
    ;; kept before the events run: one of them may start the next turn
    (xide-cc--put agent :buf (if (< start (length chunk))
                                 (cons (substring chunk start) pending)
                               pending))
    (dolist (line (nreverse lines))
      (unless (string-match-p "\\`[ \t\r]*\\'" line)
        (let ((ev (ignore-errors (xide-json-decode line))))
          ;; an approved input goes back as it came: with its nulls, which
          ;; are nothing in EV
          (when (and (equal (alist-get 'type ev) "control_request") (string-search "null" line))
            (push (cons 'as-sent (xide-alist-path (json-parse-string line :object-type 'alist :false-object :false)
                                                  'request 'input))
                  ev))
          (when ev
            (condition-case err
                (if (and proc (process-get proc :ahead)) (xide-cc--early agent proc ev)
                  (xide-cc--event agent ev))
              (error (message "XIDE claude event error: %S" err)))))))))

(defun xide-cc--label (agent line)
  "Take LINE as AGENT's feature label when it is \"Feature: ...\"."
  (when (string-match "\\`[ *_#]*Feature:[ *_]*\\(.+?\\)[ *_]*\\'" line)
    (xide-cc--put agent :feature (string-trim (match-string 1 line)))))

(defun xide-cc--may-be-label-p (line)
  "Non-nil while the start of LINE could still become \"Feature:\"."
  (let* ((i (or (string-match-p "[^ *_#]" line) (length line)))
         (rest (substring line i (min (length line) (+ i 8)))))
    (string-prefix-p rest "Feature:")))

(defun xide-cc--text (agent s)
  "Stream text S; pick up \"Feature: ...\" labels on the way.
The open line is kept only while it may be a label: a paragraph is one
long line, and copying it again for each piece would cost its square."
  (let ((acc (or (xide-cc--get agent :line) "")) (start 0) nl)
    (while (setq nl (string-search "\n" s start))
      (when (stringp acc) (xide-cc--label agent (concat acc (substring s start nl))))
      (setq acc "" start (1+ nl)))
    (when (stringp acc)
      (setq acc (concat acc (substring s start)))
      (if (xide-cc--may-be-label-p acc)
          (xide-cc--label agent acc)
        (setq acc 'skip)))
    (xide-cc--put agent :line acc))
  (xide-agent--wrote agent s))

(defcustom xide-claude-result-keep 4000
  "Characters of a tool's output kept in an agent's history.
Claude Code keeps the whole conversation itself (the next turn resumes
it): XIDE's copy is only shown, and of a command what is shown is its
last lines.  A longer output keeps its start and its end.  So a file
read or a long test run does not weigh on saving, loading and memory.
An agent moved to a model of another provider sends that model this
history: such outputs come with their middle left out."
  :type '(choice (const :tag "Keep everything" nil) integer) :group 'xide)

(defun xide-cc--clip (s)
  "Tool output S as kept in the history (see `xide-claude-result-keep')."
  (if xide-claude-result-keep (xide--clip s xide-claude-result-keep) s))

(defun xide-cc--content-string (c)
  (cond ((stringp c) c)
        ((vectorp c) (mapconcat (lambda (b) (or (alist-get 'text b) "")) c "\n"))
        (t "")))

(defun xide-cc--answers-given (call result)
  "What you answered to the questions of CALL, a line each, or nil.
RESULT is what Claude Code keeps of it; the model reads a sentence."
  (when-let* (((equal (plist-get call :cc-name) "AskUserQuestion"))
              ((consp result))
              (answers (alist-get 'answers result)))
    (mapconcat (lambda (cell) (xide-agent-flat (format "%s → %s" (car cell) (cdr cell)))) answers "\n")))

(defun xide-cc--event (agent ev)
  ;; at work on the message: it has read it, and keeps it in its session
  (when (and (xide-cc--get agent :unheard)
             (equal (xide-cc--get agent :unheard) (xide-cc--get agent :turn-text))
             ;; (its subagents do not get it)
             (not (alist-get 'parent_tool_use_id ev))
             (or (member (alist-get 'type ev) '("stream_event" "assistant" "user" "result"))
                 (equal (alist-get 'subtype ev) "init")))
    (xide-cc--put agent :unheard nil))
  (pcase (alist-get 'type ev)
    ("system"
     (pcase (alist-get 'subtype ev)
       ("init"
        (let ((sid (alist-get 'session_id ev)))
          ;; the model id an alias like "opus" or "default" resolved to
          (when-let* ((m (alist-get 'model ev)))
            (unless (equal m (xide-cc--get agent :resolved))
              (xide-cc--put agent :resolved m)
              (xide-agent--emit agent 'status (xide-agent-status agent) (xide-agent-detail agent))))
          (unless (equal sid (xide-agent-session agent))
            (setf (xide-agent-session agent) sid)
            (xide-agent-save-later agent)))
        ;; a turn that it begins by itself
        (when (xide-cc--get agent :over) (xide-cc--wakes agent)))
       ;; it goes on in another mode: you approved its plan, say
       ("status"
        (let ((p (xide-agent-proc agent)) (mode (alist-get 'permissionMode ev)))
          (when (and mode (processp p) (not (eq (xide-agent-mode agent) 'chat))
                     (equal mode (xide-cc--permission-mode (xide-agent-mode agent))))
            (process-put p :settings (cons (xide-agent-mode agent) (cdr (process-get p :settings)))))))
       ("background_tasks_changed" (xide-cc--background agent (alist-get 'tasks ev)))
       ((or "task_started" "task_progress" "task_notification") (xide-cc--sent-out agent ev))
       ("session_state_changed"
        (when-let* ((p (xide-agent-proc agent))) (process-put p :tells t))
        (when (and (equal (alist-get 'state ev) "idle") (xide-cc--get agent :over))
          (xide-cc--settle agent)))
       ;; the request failed and Claude Code tries again by itself
       ("api_retry"
        (when (eq (xide-agent-status agent) 'working)
          (let ((code (alist-get 'error_status ev)) (reset (xide-alist-path ev 'usage_limit 'resets_at)))
            (xide-cc--put agent :retrying t)
            (xide-agent--set-status
             agent 'working
             ;; (you had it wait by itself for a usage limit: CLAUDE_CODE_RETRY_WATCHDOG)
             (if reset (concat "usage limit: resumes " (xide-format-when reset))
               (format "%s - retry %s/%s" (if code (format "API error %s" code) "API unreachable")
                       (alist-get 'attempt ev) (alist-get 'max_retries ev)))))))))
    ("rate_limit_event"
     (let* ((info (alist-get 'rate_limit_info ev))
            (w (alist-get 'unifiedWindows info)))
       ;; what refuses AGENT now: when it is reset, and which limit it is
       (xide-cc--put agent :limit (and (equal (alist-get 'status info) "rejected")
                                       (cons (alist-get 'resetsAt info) (alist-get 'rateLimitType info))))
       (setq xide-cc-quota
             (list :five-hour (xide-alist-path w 'five_hour 'utilization)
                   :five-hour-reset (xide-alist-path w 'five_hour 'resetsAt)
                   :seven-day (xide-alist-path w 'seven_day 'utilization)
                   :seven-day-reset (xide-alist-path w 'seven_day 'resetsAt)
                   :status (alist-get 'status info) :until (alist-get 'resetsAt info)
                   :time (float-time)))
       (xide-invalidate 'models)))
    ("stream_event"
     (let ((e (alist-get 'event ev)))
       (pcase (alist-get 'type e)
         ("message_start"
          ;; the API answers
          (xide-agent--net-ok agent)
          (when (xide-cc--get agent :retrying)
            (xide-cc--put agent :retrying nil)
            (xide-agent--set-status agent 'working "thinking..."))
          (xide-agent--text-over agent)
          (xide-cc--put agent :line "")
          ;; Everything the model sees this request = how full the context is.
          (let* ((u (xide-alist-path e 'message 'usage))
                 (n (+ (or (alist-get 'input_tokens u) 0)
                       (or (alist-get 'cache_creation_input_tokens u) 0)
                       (or (alist-get 'cache_read_input_tokens u) 0))))
            (when (> n 0)
              (setf (xide-agent-ctx agent) n)
              (xide-agent--emit agent 'context n)))
          (xide-agent--emit agent 'assistant-start))
         ("content_block_start"
          (let ((b (alist-get 'content_block e))
                (prev (car (gethash agent xide-agent--pieces))))
            ;; a new text block starts on its own line
            (when (and (equal (alist-get 'type b) "text")
                       prev (not (string-suffix-p "\n" prev)))
              (xide-cc--text agent "\n"))
            (when (equal (alist-get 'type b) "tool_use")
              ;; (what it waits for may be a call before this one)
              (unless (eq (xide-agent-status agent) 'waiting)
                (setf (xide-agent-detail agent) (format "calling %s..." (alist-get 'name b))))
              (xide-agent--emit agent 'tool-start (alist-get 'name b)))))
         ("content_block_delta"
          (let ((d (alist-get 'delta e)))
            (pcase (alist-get 'type d)
              ("text_delta" (xide-cc--text agent (alist-get 'text d)))
              ("thinking_delta" (xide-agent--emit agent 'thinking (alist-get 'thinking d)))))))))
    ((and (or "assistant" "user") (guard (alist-get 'parent_tool_use_id ev)))
     (xide-cc--subagent agent ev))
    ;; Claude Code's own word that a request failed (the result says it
    ;; again): what streamed before is not part of the conversation.
    ((and "assistant" (guard (eq (alist-get 'is_api_error_message ev) t)))
     (xide-agent--text-over agent))
    ("assistant"
     (let ((calls nil))
       (seq-doseq (b (or (xide-alist-path ev 'message 'content) []))
         (when (equal (alist-get 'type b) "tool_use")
           (let ((call (xide-cc--call agent (alist-get 'id b) (alist-get 'name b) (alist-get 'input b))))
             (puthash (plist-get call :id) call (xide-cc--get agent :calls))
             (push call calls)
             (xide-agent--emit agent 'tool-call call))))
       (when calls
         (xide-cc--tools agent (mapcar (lambda (c) (plist-get c :id)) calls)))
       (let ((text (xide-agent-text-so-far agent)))
         (when (or calls (not (string-empty-p text)))
           (setf (xide-agent-messages agent)
                 (append (xide-agent-messages agent)
                         (list (list :role 'assistant :text text :calls (nreverse calls)
                                     :provider (xide-agent-provider agent)))))
           (xide-agent--text-over agent)))))
    ("user"
     (let ((results nil))
       (seq-doseq (b (let ((c (xide-alist-path ev 'message 'content))) (if (vectorp c) c [])))
         (when (equal (alist-get 'type b) "tool_result")
           (let* ((id (alist-get 'tool_use_id b))
                  (call (or (gethash id (xide-cc--get agent :calls)) (list :id id :name "tool")))
                  (said (xide-cc--content-string (alist-get 'content b)))
                  ;; (your own words stay whole)
                  (content (if (xide-agent-plan-remarks said) said
                             (xide-cc--clip (or (xide-cc--answers-given call (alist-get 'tool_use_result ev)) said))))
                  (errorp (eq (alist-get 'is_error b) t)))
             (push (list :id id :name (plist-get call :name) :content content :error errorp) results)
             (xide-agent--emit agent 'tool-result call
                               (if (and (not errorp) (member (plist-get call :name) '("edit_file" "write_file")))
                                   (format "%s %s" (if (equal (plist-get call :name) "write_file") "Wrote" "Edited")
                                           (alist-get 'path (plist-get call :input)))
                                 content)
                               errorp)
             (unless errorp
               (xide-cc--track agent call (let ((did (alist-get 'tool_use_result ev))) (and (consp did) did)))
               (when (member (plist-get call :cc-name) '("TodoWrite" "TaskCreate" "TaskUpdate"))
                 (xide-agent-update-tasks agent (plist-get call :cc-name)
                                          (plist-get call :cc-input) content))))))
       (when results
         (xide-cc--tools agent (mapcar (lambda (r) (plist-get r :id)) results) t)
         (setf (xide-agent-messages agent)
               (append (xide-agent-messages agent) (list (list :role 'tool :results (nreverse results)))))
         (when (eq (xide-agent-status agent) 'working)
           (setf (xide-agent-detail agent) "thinking...")
           (xide-agent--emit agent 'status 'working "thinking...")))))
    ;; an MCP message for the server inside XIDE, answered as the Agent
    ;; SDK answers it
    ("control_response" (xide-cc--mode-answer agent ev))
    ((and "control_request" (guard (equal (xide-alist-path ev 'request 'subtype) "mcp_message")))
     (let ((p (xide-agent-proc agent)))
       (xide-cc--mcp agent (alist-get 'request ev)
                     (lambda (answer)
                       ;; the turn that asked may be over by now
                       (when (eq p (xide-agent-proc agent))
                         (xide-cc--send
                          agent `((type . "control_response")
                                  (response . ((subtype . "success") (request_id . ,(alist-get 'request_id ev))
                                               (response . ((mcp_response . ,answer))))))))))))
    ("control_request"
     (let ((req (alist-get 'request ev)) (rid (alist-get 'request_id ev)))
       (if (not (equal (alist-get 'subtype req) "can_use_tool"))
           ;; Nothing else is expected; answer so the CLI never hangs.
           (xide-cc--send agent `((type . "control_response")
                                  (response . ((subtype . "success") (request_id . ,rid)
                                               (response . ,(make-hash-table))))))
         (let* ((id (alist-get 'tool_use_id req))
                (tool (alist-get 'tool_name req))
                (known (and id (gethash id (xide-cc--get agent :calls))))
                ;; its own copy: what is noted on it is not for the history
                (call (append (list :cc-request rid)
                              ;; Claude Code puts right questions that came as a string
                              (or (and (not (equal tool "AskUserQuestion")) known)
                                  (xide-cc--call agent (or id rid) tool (alist-get 'input req)))
                              nil)))
           (setq call (plist-put call :cc-input (alist-get 'input req)))
           (setq call (plist-put call :cc-as-sent (alist-get 'as-sent ev)))
           (setq call (plist-put call :cc-reason (xide-cc--reason agent req)))
           ;; not AGENT's model but a subagent of it
           (when-let* ((sub (alist-get 'agent_id req)))
             (setq call (plist-put call :by (or (cdr (assoc sub (xide-cc--get agent :subs))) "a subagent"))))
           (when-let* ((qs (xide-agent-questions call)))
             (setq call (plist-put call :answers (vconcat (mapcar (lambda (_) (list nil)) qs)))))
           (let ((verdict (xide-cc--verdict agent call)))
             (if verdict
                 (xide-cc--answer agent call (eq verdict t) (and (stringp verdict) verdict))
               (setf (xide-agent-queue agent) (append (xide-agent-queue agent) (list call)))
               (unless (cdr (xide-agent-queue agent)) (xide-cc--ask-next agent))))))))
    ;; Claude Code gave the call up: there is nothing left to approve
    ("control_cancel_request"
     (when-let* ((call (seq-find (lambda (c) (equal (plist-get c :cc-request) (alist-get 'request_id ev)))
                                 (xide-agent-queue agent))))
       (let ((asked (eq call (xide-agent-pending-call agent))))
         (setf (xide-agent-queue agent) (delq call (xide-agent-queue agent)))
         (when asked (xide-cc--answered agent "continuing...")))))
    ("result"
     (let* ((u (alist-get 'usage ev))
            (in (or (alist-get 'input_tokens u) 0))
            (cr (or (alist-get 'cache_read_input_tokens u) 0))
            (cw (or (alist-get 'cache_creation_input_tokens u) 0))
            (out (or (alist-get 'output_tokens u) 0))
            (sid (alist-get 'session_id ev)))
       (when (and sid (not (equal sid (xide-agent-session agent))))
         (setf (xide-agent-session agent) sid))
       ;; modelUsage: {"<model>": {..., "contextWindow": N}}
       (let ((win (seq-some (lambda (cell) (alist-get 'contextWindow (cdr cell)))
                            (alist-get 'modelUsage ev))))
         (when (and (integerp win) (> win 0))
           (setf (xide-agent-ctx-window agent) win)))
       (cl-incf (xide-agent-tokens-in agent) (+ in cr cw))
       (cl-incf (xide-agent-tokens-out agent) out)
       (setf (xide-agent-spark agent) (last (append (xide-agent-spark agent) (list out)) 24))
       (xide-usage-record (xide-agent-provider agent) (or (xide-agent-model agent) "default")
                          in out cr cw)
       (xide-agent--emit agent 'assistant-end
                         (list :usage (list :in in :out out :cache-read cr :cache-write cw)))
       (let ((out (seq-some (lambda (b) (not (plist-get b :command))) (xide-cc--get agent :background))))
         ;; what a subagent that is still out asks you stays a question
         (setf (xide-agent-queue agent)
               (and out (seq-filter (lambda (c) (plist-get c :by)) (xide-agent-queue agent))))
         (xide-cc--put agent :tools nil)
         (cond
          ((xide-cc--session-gone-p ev) (xide-cc--start-over agent))
          ((eq (alist-get 'is_error ev) t)
           (let ((msg (or (alist-get 'result ev)
                          (and (> (length (alist-get 'errors ev)) 0)
                               (mapconcat (lambda (e) (format "%s" e)) (alist-get 'errors ev) "\n"))
                          (alist-get 'subtype ev) "error")))
             (if out
                 ;; they go on, and once they are back so does it
                 (progn (xide-agent--emit agent 'error msg) (xide-cc--over agent))
               ;; (a command that it started goes on, and tells it of its end)
               (if (xide-cc--get agent :background) (xide-cc--put agent :over (list t))
                 (xide-cc--end-process agent))
               ;; the network is down, or your plan is used up for now: the
               ;; turn waits for it, then carries on
               (unless (cond ((xide-cc--net-error-p ev) (xide-agent--offline agent msg))
                             ((xide-cc--limit-p agent ev)
                              (let ((limit (xide-cc--get agent :limit)))
                                (xide-agent--hold agent (car limit) (cdr limit) msg))))
                 (xide-agent--fail agent msg)))))
          ((xide-cc--get agent :cut-off) (xide-cc-continue agent (xide-cc--get agent :cut-off)))
          ((xide-agent--next-input agent))
          (t (xide-cc--over agent))))))))

(defun xide-cc--session-gone-p (ev)
  "Non-nil when result EV says that there is no session to resume.
Claude Code deletes its sessions, by default after 30 days."
  (or (equal (alist-get 'startup_failure_reason ev) "resume_target_not_found")
      ;; before it gave a reason
      (seq-some (lambda (e) (and (stringp e) (string-prefix-p "No conversation found with session ID" e)))
                (alist-get 'errors ev))))

(defun xide-cc--start-over (agent)
  "Send the message of AGENT's turn again, in a new session."
  (xide-cc--end-process agent)
  (setf (xide-agent-session agent) nil)
  (xide-cc--put agent :fork-from nil)
  (xide-agent--emit agent 'info "Claude Code no longer has this conversation: a new one starts, which does not know what was said before")
  (let ((asked (xide-agent--request-text agent)) (sent (xide-cc--get agent :turn-text)))
    ;; more than what you asked last, when a stop had cut off what came before
    (xide-cc-start-turn agent (if (and asked sent (string-suffix-p asked sent)) sent
                                (or asked sent "")))))

(defun xide-cc--hang-up (proc)
  "Let PROC, a CLI that has nothing to do, exit."
  (when (process-live-p proc)
    (process-put proc :ending t)
    (process-send-eof proc)))

(defun xide-cc--end-process (agent)
  "Let AGENT's CLI exit now that its turn is over; the next turn resumes it."
  (let ((p (xide-agent-proc agent)))
    ;; told that nothing more comes, it would wait for its commands
    (if (not (and (process-live-p p) (xide-cc--get agent :background))) (xide-cc--hang-up p)
      (xide-cc--terminate p)
      (xide-cc--forget-background agent))))

(defun xide-cc--ends-p (proc)
  "Wait up to three seconds for PROC, a CLI told to exit; non-nil if it does."
  (let ((end (+ (float-time) 3)))
    ;; for it alone, and without timers: nothing else happens meanwhile
    (while (and (process-live-p proc) (< (float-time) end))
      (accept-process-output proc 0.05 nil 1)))
  (not (process-live-p proc)))

(defun xide-cc--ending (agent)
  "A CLI of AGENT that its last turn, or a stop, told to exit, and still runs.
A message sent to it would be lost, and a new CLI reads the session that
it still writes.  Its :then, a function, is called when it is gone."
  (seq-find (lambda (p) (and (process-live-p p) (process-get p :ending)))
            (append (list (xide-agent-proc agent) (xide-cc--get agent :stopping))
                    ;; its project was closed, and is open again
                    (mapcar #'car (seq-filter (lambda (l) (equal (nth 1 l) (xide-agent-id agent)))
                                              xide-cc--leaving)))))

(provide 'xide-claude-code)
;;; xide-claude-code.el ends here
