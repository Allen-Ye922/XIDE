;;; xide-remote.el --- Control XIDE from a phone -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; A small web server and a page made for a phone: what needs you
;; (approvals, questions, errors, missions), the fleet, each agent's
;; conversation, and a box to answer.  It listens on 127.0.0.1 only; reach
;; it from the phone through Tailscale (`tailscale serve' gives it HTTPS) or
;; an SSH tunnel.
;;
;;   M-x xide-remote     the remote panel: start, pair a phone, devices
;;   C-c a R             the same
;;
;; Pairing: the panel shows a one-time code (10 minutes); type it on the
;; page and the phone gets its own token, stored on the phone; only its
;; hash is kept here.  A device can be read-only.  Every action from a
;; phone is written to remote.log and shown in the agent's console.
;;
;; The phones talk to a relay (xide-relay.el), a small process of its own
;; that answers them also while this Emacs is busy.  This file is the other
;; side: it tells the relay what the fleet looks like, coalesced, and does
;; what the phones ask for.  The two talk over a local connection opened
;; with a secret only they know; when the relay ends it is started again,
;; and when it cannot start, its code runs here.
;;
;; While the server runs, XIDE keeps the machine from sleeping when an
;; agent works or waits for you, and for a while after
;; (`xide-remote-inhibit-sleep'), and can push a short notification through
;; ntfy (`xide-remote-ntfy-topic') - only "NAME needs you", never code or
;; conversation.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xide-core)
(require 'xide-relay)
(require 'xide-agent)
(require 'xide-provider)
(require 'xide-ui)
(require 'xide-mission)
(require 'xide-list)
(require 'xide-chat)
(require 'xide-map)

(declare-function xide-resume "xide")
(declare-function xide-undo-when-over "xide-undo" (agent then))
(declare-function xide-cc--verdict "xide-claude-code" (agent call))
(declare-function xide-cc-writing "xide-claude-code" (agent))
(declare-function xide-float-show "xide-float" (buffer &optional title line noselect))
(declare-function xide--restore-session "xide" ())

(defgroup xide-remote nil
  "Control XIDE from a phone."
  :group 'xide)

(defcustom xide-remote-port 8765
  "Port of the remote server."
  :type 'integer)

(defcustom xide-remote-host "127.0.0.1"
  "Address the remote server listens on.
Keep 127.0.0.1 and let `tailscale serve' (or an SSH tunnel) bring the
phone in: it adds HTTPS, which the page needs to be installed on an
iPhone's home screen.  \"0.0.0.0\" opens it to your whole network,
unencrypted."
  :type 'string)

(defcustom xide-remote-url nil
  "Address the phone opens, e.g. \"https://box.tail1234.ts.net\".
Shown when pairing and used by notifications to open the agent.  nil:
asked from Tailscale when it runs, else the local address."
  :type '(choice (const nil) string))

(defcustom xide-remote-relay t
  "Non-nil: a small process of its own (this Emacs in batch mode) answers the
phones, also while XIDE is busy, and then tells them so.  nil: Emacs
answers them itself, when it can; so it does when the process cannot start."
  :type 'boolean)

(defcustom xide-remote-start-with-xide 'paired
  "When the remote server starts with XIDE.
`paired' (the default): once a phone has been paired.  t: always.
nil: only from the remote panel (`xide-remote', then c)."
  :type '(choice (const :tag "Once a phone is paired" paired)
                 (const :tag "Always" t)
                 (const :tag "Never" nil)))

(defcustom xide-remote-ntfy-topic nil
  "ntfy topic for notifications on the phone, or nil for none.
Anyone who knows the topic can read it: use a long random name (the
remote panel makes one).  Notifications only say which agent needs you."
  :type '(choice (const nil) string))

(defcustom xide-remote-ntfy-server "https://ntfy.sh"
  "ntfy server; your own if you run one."
  :type 'string)

(defcustom xide-remote-notify '(approval question error done mission)
  "What to notify: `approval', `question' (or any other wait), `error',
`done' (a top-level agent finished a long turn) and `mission' (a
mission needs you or is verified)."
  :type '(set (const approval) (const question) (const error) (const done) (const mission)))

(defcustom xide-remote-notify-done-after 30
  "Notify a finished turn only when it ran at least this many seconds."
  :type 'integer)

(defcustom xide-remote-notify-away 60
  "Notify only when Emacs had no input for this many seconds.
You are at the keyboard otherwise: what needs you then is told once you
are away, if it still does.  nil: always notify."
  :type '(choice (const nil) integer))

(defcustom xide-remote-inhibit-sleep t
  "Keep the machine awake while the remote server runs: a phone cannot
reach, nor wake, a computer that sleeps.
t: when an agent works or waits for you, while a phone is connected, and
for `xide-remote-awake-after' minutes more.  `always': all the time.
Uses systemd-inhibit (Linux) or caffeinate (macOS)."
  :type '(choice (const :tag "While it is used from a phone" t)
                 (const :tag "Always" always) (const :tag "Never" nil)))

(defcustom xide-remote-awake-after 60
  "Minutes the machine stays awake once the agents are done and no phone looks.
Only while nobody types in Emacs: at the computer, you decide when it
sleeps.  Without this it would go to sleep as the last agent finishes."
  :type 'integer)

(defcustom xide-remote-transcript-length 40
  "Messages of an agent's conversation the phone is sent."
  :type 'integer)

;;;; State

(defvar xide-remote--on nil "Non-nil while the remote server is wanted.")
(defvar xide-remote--relay nil "The relay's process; t: its code runs in this Emacs.")
(defvar xide-remote--door nil "Where the relay's process connects, until it did.")
(defvar xide-remote--link nil "The connection to the relay's process.")
(defvar xide-remote--port-state nil "t: the phones can connect; a string: why not.")
(defvar xide-remote--failures 0 "Times in a row the relay ended soon after its start.")
(defvar xide-remote--quiet 0 "Beats of `xide-remote--ping-timer' without a word from the relay.")
(defvar xide-remote--beaten 0 "When the last of those beats was.")
(defvar xide-remote--relay-said "" "The last the relay's process printed.")
(defvar xide-remote--phones nil "Phones connected now: (DEVICE-ID AWAKE).")
(defvar xide-remote--watched nil "Ids of the agents whose conversation a phone shows.")
(defvar xide-remote--devices nil
  "Paired devices: plists (:id :name :hash :control :created :seen).")
(defvar xide-remote--devices-time nil "When their file was changed that they were read from, or written to.")
(defvar xide-remote--pairing nil "The open pairing: (:code :control :expires :tries).")
(defvar xide-remote--timer nil "Pending broadcast.")
(defvar xide-remote--due 0 "When the pending broadcast goes out.")
(defvar xide-remote--sent 0 "When the last one went out.")
(defvar xide-remote--stale nil "Non-nil when the fleet may have changed since.")
(defvar xide-remote--changed nil "Agent ids changed since the last broadcast.")
(defvar xide-remote--wrote nil "Ids of agents that a phone shows and that went on writing since.")
(defvar xide-remote--texts nil "What they write, as the relay has it: (ID . TEXT).")
(defvar xide-remote--ping-timer nil)
(defvar xide-remote--inhibitor nil "The process keeping the machine awake.")
(defvar xide-remote--inhibit-failed nil)
(defvar xide-remote--last-use 0 "When an agent last worked, or a phone was last here.")
(defvar xide-remote--tailscale nil
  "What Tailscale last said of this machine, a plist: its address (:url), its
:state, when its key :expires, and whether it :serves the phones here.")
(defvar xide-remote--notes nil "The last lines about the phones' connections, newest first.")
(defvar xide-remote--late 0 "Until when Emacs was last known to keep the phones waiting.")
(defvar xide-remote--last-status (make-hash-table :test #'equal)
  "Agent id -> status seen last, to notify on transitions.")
(defvar xide-remote--mission-needs (make-hash-table :test #'equal)
  "Planner id -> what its mission needed last.")
(defvar xide-remote--notified (make-hash-table :test #'equal)
  "Notification key -> time sent, against repeats.")
(defvar xide-remote--held nil
  "Notifications that wait until you are away, by key: the arguments of
`xide-remote--notify'.")
(defvar xide-remote--unchecked nil
  "Agents that have finished a turn whose check is not over: (AGENT . BEGAN).
The phone hears of it after that.")
(defvar xide-remote--seen-dirty nil)
(defvar xide-remote--answered (make-hash-table :test #'equal)
  "Answers to the phones' actions, by the id each phone gave the action:
(TIME . JSON), or (TIME . doing) until it is done.  An action sent again,
its answer lost on the way, is answered again but not done twice.")
(defvar xide-remote--rid nil "Key in `xide-remote--answered' of the action being done.")
(defvar xide-remote--open nil "Number of the question being answered, until it is.")

(defconst xide-remote--code-chars "ABCDEFGHJKMNPQRSTUVWXYZ23456789")
(defconst xide-remote--reply-length 8000 "Columns a phone gets of a reply.")
(defconst xide-remote--plan-length 40000 "Columns a phone gets of a plan that waits for you: all of it.")

(defun xide-remote--dir ()
  "Directory of the page's files."
  (expand-file-name "../remote/" (file-name-directory
                                  (or (locate-library "xide-remote") load-file-name
                                      buffer-file-name))))

;;;; Devices

(defun xide-remote--devices-file () (xide-data-file "remote-devices.eld"))

(defun xide-remote--devices-changed ()
  "When the devices file was changed last, or nil without one."
  (file-attribute-modification-time (file-attributes (xide-remote--devices-file))))

(defun xide-remote--load-devices ()
  (setq xide-remote--devices-time (xide-remote--devices-changed)
        xide-remote--devices (xide-read-sexp (xide-remote--devices-file))))

(defun xide-remote--save-devices ()
  (setq xide-remote--seen-dirty nil)
  (xide-write-sexp (xide-remote--devices-file) xide-remote--devices)
  (ignore-errors (set-file-modes (xide-remote--devices-file) #o600))
  (setq xide-remote--devices-time (xide-remote--devices-changed)))

(defun xide-remote--sync-devices ()
  "Take the paired devices from their file if another XIDE changed it.
One that is revoked there must not get in here, nor be written back."
  (when-let* ((changed (xide-remote--devices-changed)))
    (unless (equal changed xide-remote--devices-time)
      (xide-remote--load-devices)
      (xide-remote--tell-devices)
      (xide-remote--panel-refresh))))

(defun xide-remote--random-bytes (n)
  "N random bytes as a unibyte string."
  (let ((s ""))
    (while (< (length s) n)
      (setq s (concat s (or ;; 32 from the system, by way of GnuTLS
                            (ignore-errors (secure-hash 'sha256 'iv-auto 32 nil t))
                            ;; a build without it (since Emacs 30, no part of a device is read)
                            (ignore-errors
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally "/dev/urandom" nil 0 32)
                                (and (= (buffer-size) 32) (buffer-string))))
                            ;; nor /dev/urandom: hash what is unpredictable enough here
                            (secure-hash 'sha256 (format "%s%s%s%s%s" (random) (float-time)
                                                         (emacs-pid) (garbage-collect) s)
                                         nil nil t)))))
    (substring s 0 n)))

(defun xide-remote--random-hex (n)
  "N random bytes in hex."
  (mapconcat (lambda (b) (format "%02x" b)) (xide-remote--random-bytes n) ""))

(defun xide-remote--hash (token) (secure-hash 'sha256 token))

(defun xide-remote--new-code ()
  "A pairing code: 8 letters and digits that cannot be mistaken."
  (let ((n (length xide-remote--code-chars)))
    (apply #'string (mapcar (lambda (b) (aref xide-remote--code-chars (% b n)))
                            (xide-remote--random-bytes 8)))))

(defun xide-remote--norm-code (s)
  (upcase (replace-regexp-in-string "[^A-Za-z0-9]" "" (or s ""))))

;;;; JSON

(defun xide-remote--s (v)
  "V as a plain string (\"\" for nil)."
  (cond ((null v) "") ((stringp v) (substring-no-properties v))
        ((symbolp v) (symbol-name v)) (t (format "%s" v))))

(defalias 'xide-remote--json #'xide-json-encode)

(defun xide-remote--questions (call)
  "What CALL asks you to choose, as a plist."
  (let* ((qs (xide-agent-questions call)) (q (nth (xide-agent-question-at call) qs)) (n 0))
    (list :kind "question" :call (xide-remote--s (plist-get call :id))
          ;; for a page from before, which shows a text and takes a reply
          :text (concat (xide-remote--s (alist-get 'question q)) "\n\n"
                        (mapconcat #'identity
                                   (delq nil (mapcar (lambda (o)
                                                       (setq n (1+ n))
                                                       (and (eq (nth (car o) qs) q)
                                                            (format "%d. %s" n (xide-remote--s
                                                                                (alist-get 'label (nth 2 o))))))
                                                     (xide-agent-options call)))
                                   "\n"))
          :questions
          (vconcat
           (mapcar (lambda (q)
                     (list :question (xide-remote--s (alist-get 'question q))
                           :header (xide-remote--s (alist-get 'header q))
                           :multi (if (xide-agent-multi-p q) t :false)
                           :options (vconcat
                                     (mapcar (lambda (o)
                                               (list :label (xide-remote--s (alist-get 'label o))
                                                     :description (xide-remote--s (alist-get 'description o))
                                                     :preview (xide-chat--clip-lines
                                                               (xide-remote--s (alist-get 'preview o)) 60)))
                                             (alist-get 'options q)))))
                   qs)))))

(defun xide-remote--waiting (a)
  "What agent A waits for, as a plist, or :null."
  (let ((call (xide-agent-pending-call a)))
    (cond
     ((xide-agent-asking a) (xide-remote--questions call))
     (call
      (let* ((in (plist-get call :input))
             (name (plist-get call :name))
             (lines (lambda (sign s n) (mapcar (lambda (l) (concat sign l)) (xide-chat--first-lines s n)))))
        (list :kind "approval"
              :call (xide-remote--s (plist-get call :id))
              :tool name
              :verb (nth 1 (xide-chat--tool-style name))
              :plan (xide-remote--s (when-let* ((plan (xide-agent-plan call)))
                                      (xide-truncate plan xide-remote--plan-length)))
              ;; what approving it means, and what the other button does
              :go (vconcat (and (xide-agent-plan call)
                                (mapcar #'xide-agent-plan-go (xide-agent-plan-modes a))))
              :target (xide-remote--s (if (equal name "tell_agent")
                                          (alist-get 'agent in)
                                        (or (xide-chat--tool-target call)
                                            (ignore-errors
                                              (xide-truncate (json-serialize (plist-get call :cc-input)) 400)))))
              :command (xide-remote--s (and (equal name "run_shell") (alist-get 'command in)))
              ;; the lead's message to an agent, sent in your name: all of it
              :message (xide-remote--s (and (equal name "tell_agent")
                                            (string-join (xide-chat--first-lines (alist-get 'message in) 40) "\n")))
              :purpose (xide-remote--s (alist-get 'purpose in))
              :guard (xide-remote--s (cdr (xide-agent--guard a call)))
              ;; the subagent of Claude Code's own that asks
              :by (xide-remote--s (plist-get call :by))
              :diff (vconcat
                     (pcase name
                       ("edit_file"
                        (append (funcall lines "-" (alist-get 'old_string in) 30)
                                (funcall lines "+" (alist-get 'new_string in) 60)))
                       ("write_file" (funcall lines "+" (alist-get 'content in) 60)))))))
     ((eq (xide-agent-status a) 'waiting)
      (if (xide-agent-asked a)
          (list :kind "question" :text (xide-remote--s (xide-agent-asked a)))
        (list :kind "waiting" :text (xide-remote--s (xide-agent-detail a)))))
     ((eq (xide-agent-status a) 'error)
      (list :kind "error" :text (xide-remote--s (xide-agent-detail a))))
     (t :null))))

(defun xide-remote--mission (p)
  "PLANNER P's mission as a plist."
  (let* ((m (xide-agent-mission p))
         (need (ignore-errors (xide-list--mission-needs-you p)))
         (keys (cdr need)) actions)
    (while keys
      (let ((act (pcase (car keys) ((or "D" "B") "build") ("T" "resume") ("E" "replan") ("V" "verify")
                   ("J" "merge") ("+" "continue"))))
        (when act (push (list :action act :label (xide-remote--s (cadr keys))) actions)))
      (setq keys (cddr keys)))
    (list :name (xide-remote--s (plist-get m :name))
          :goal (xide-remote--s (plist-get m :goal))
          :status (xide-remote--s (plist-get m :status))
          :needs (if need (xide-remote--s (car need)) :null)
          :actions (vconcat (nreverse actions))
          :stages (vconcat (mapcar (lambda (s) (list :label (xide-remote--s (car s))
                                                     :state (xide-remote--s (cadr s))))
                                   (ignore-errors (xide-mission-stage-text p))))
          :branch (xide-remote--s (car (plist-get m :integrate)))
          :base (xide-remote--s (plist-get m :base))
          :merged (if (plist-get m :merged-into) (xide-remote--s (plist-get m :merged-into)) :null)
          :from (if (plist-get m :from) (xide-remote--s (plist-get m :from)) :null)
          :cost (or (ignore-errors (xide-mission-cost p)) 0.0)
          :items (vconcat
                  (mapcar (lambda (it)
                            (list :id (xide-remote--s (plist-get it :id))
                                  :title (xide-remote--s (plist-get it :title))
                                  :tier (xide-remote--s (plist-get it :tier))
                                  :state (xide-remote--s (plist-get it :state))
                                  :note (xide-remote--s (plist-get it :note))
                                  :deps (vconcat (mapcar #'xide-remote--s (plist-get it :deps)))
                                  :task (xide-remote--s (xide-truncate (plist-get it :task) 600))
                                  :agent (xide-remote--s (plist-get it :agent))
                                  :checks (if (xide-mission--item-checks it) t :false)))
                          (plist-get m :items))))))

(defun xide-remote--pipe (a)
  "A's pipeline for the phone, or :null: its stages - each the roles
that run together, with their state - and how it ended."
  (if (not (plist-get (xide-agent-pipeline a) :stages)) :null
    (list :status (xide-remote--s (plist-get (xide-agent-pipeline a) :status))
          :stages (vconcat
                   (mapcar (lambda (stage)
                             (vconcat (mapcar (lambda (s) (list :label (xide-remote--s (car s))
                                                                :state (xide-remote--s (cadr s))))
                                              stage)))
                           (xide-pipeline-strip a))))))

(defun xide-remote--agent (a)
  "Agent A as a plist for the phone.
Each agent has the same fields, always: of one that it knows, the phone
gets those that changed."
  (list :id (xide-agent-id a)
        :name (xide-remote--s (xide-agent-name a))
        :home (xide-remote--s (xide-agent-home a))
        :project (xide-remote--s (xide-project-name (xide-agent-home a)))
        :parent (if (xide-agent-parent-agent a) (xide-agent-parent a) :null)
        :role (xide-remote--s (xide-agent-role a))
        ;; a subagent: its tag (REVIEW, TEST...) and the VERDICT of its last report
        :label (if (xide-agent-parent a) (xide-remote--s (xide-list--sub-label a)) :null)
        :verdict (let ((v (and (xide-agent-parent a)
                               (memq (xide-agent-status a) '(done idle stopped))
                               (xide-agent-verdict a))))
                   (if v (symbol-name v) :null))
        ;; its own subagents, as rows of its card in the fleet
        :kids (vconcat (mapcar #'xide-agent-id (xide-list--kids a)))
        :pipe (xide-remote--pipe a)
        ;; (not the project's check alone, which all its agents have)
        :auto (let ((auto (xide-pipeline-auto a))) (if (or (null auto) (equal auto '(check))) :null (xide-pipeline-format auto)))
        :status (xide-remote--s (xide-agent-status a))
        ;; at work, but waiting for the network to come back
        :offline (if (xide-agent-offline-p a) t :false)
        ;; ... or for a usage limit of your plan to be reset: until when
        :held (or (xide-agent-held-until a) :null)
        ;; its turn was stopped or failed: it can carry on
        :resumable (if (xide-agent-resumable-p a) t :false)
        :detail (xide-remote--s (xide-agent-detail a))
        ;; it is through, but a command that it started still runs
        :left (xide-remote--s (and (xide-agent-left-p a) (xide-agent-background-text a)))
        :task (xide-remote--s (and (not (xide-agent-sent-out-p a)) (ignore-errors (xide-agent-current-task a))))
        :model (xide-remote--s (ignore-errors (xide-model-label (xide-agent-model a))))
        :modelId (xide-remote--s (xide-agent-model a))
        :provider (xide-remote--s (xide-agent-provider a))
        :effort (xide-remote--s (xide-agent-effective-effort a))
        :mode (xide-remote--s (xide-agent-mode a))
        :branch (xide-remote--s (xide-agent-branch a))
        :cost (or (xide-agent-cost a) 0.0)
        :updated (or (xide-agent-updated a) 0)
        :started (or (xide-agent-turn-start a) 0)
        :waiting (xide-remote--waiting a)
        ;; what it reads when its turn ends
        :queued (vconcat (mapcar (lambda (c) (xide-remote--s (xide-truncate (car c) 1000))) (xide-agent-inputs a)))
        :mission (if (xide-agent-mission a) (xide-remote--mission a) :null)))

(defun xide-remote--model (id &optional label)
  "Model ID as a plist for the phone, shown as LABEL."
  (let ((e (xide-model-efforts id)))
    (list :id id :label (or label (xide-model-label id))
          :efforts (vconcat (mapcar #'symbol-name e)))))

(defun xide-remote--provider (p)
  "Provider P and the models an agent on it can switch to, in groups."
  (list :id (symbol-name p) :name (xide-remote--s (xide-provider-name p))
        :groups
        (vconcat
         (if (xide-provider-get p :families)
             (mapcar (lambda (f)
                       (list :label (if (cddr f) (capitalize (car f)) "Other")
                             :models (vconcat
                                      (cons (xide-remote--model
                                             (car f)
                                             (if (cddr f)
                                                 (format "%s (newest: %s)" (capitalize (car f)) (nth 1 (nth 2 f)))
                                               (car f)))
                                            (mapcar (lambda (v) (xide-remote--model (car v) (nth 1 v)))
                                                    (cddr f))))))
                     xide-claude-model-families)
           (list (list :label (xide-remote--s (xide-provider-name p))
                       :models (vconcat (mapcar #'xide-remote--model (xide-provider-models p)))))))))

(defun xide-remote--agent-json (a)
  "Agent A as JSON.  Something wrong in one agent does not hide the others."
  (condition-case err (xide-remote--json (xide-remote--agent a))
    (error (xide-remote--json
            (list :id (xide-agent-id a) :name (xide-remote--s (xide-agent-name a))
                  :home (xide-remote--s (xide-agent-home a)) :project "" :parent :null :role "" :label :null
                  :verdict :null :kids [] :pipe :null :auto :null
                  :status (xide-remote--s (xide-agent-status a)) :offline :false :held :null :resumable :false
                  :detail (format "not shown: %s" (error-message-string err)) :left "" :task "" :model "" :modelId ""
                  :provider "" :effort "" :mode "" :branch "" :cost 0.0 :updated 0 :started 0
                  :waiting :null :queued [] :mission :null)))))

(defun xide-remote--rest ()
  "What a phone gets besides the agents: the projects, modes and models."
  (list :version xide-version
        :projects (vconcat (mapcar (lambda (r) (list :root r :name (xide-remote--s (xide-project-name r))))
                                   (bound-and-true-p xide-projects)))
        :modes (vconcat (mapcar (lambda (m) (list :id (symbol-name (car m)) :label (cdr m))) xide-modes))
        :efforts (vconcat (mapcar (lambda (e) (list :id (xide-remote--s (car e)) :label (cdr e))) xide-efforts))
        :providers (vconcat (delq nil (mapcar (lambda (p) (ignore-errors (xide-remote--provider p)))
                                              (delete-dups (mapcar #'xide-agent-provider xide--agents)))))))

(defun xide-remote--messages (a)
  "The last messages of agent A, as plists."
  (let ((msgs (last (xide-agent-messages a) xide-remote-transcript-length)) (answers nil) (out nil))
    (dolist (m msgs)
      (dolist (r (plist-get m :results)) (push (cons (plist-get r :id) r) answers)))
    (dolist (m msgs)
      ;; something odd in one message does not hide the others
      (condition-case err
          (pcase (plist-get m :role)
            ('user (push (list :role "user" :text (xide-remote--s (xide-truncate (plist-get m :text) 4000))) out))
            ('assistant
             (let ((tx (plist-get m :text)))
               (unless (string-empty-p (or tx ""))
                 (push (list :role "assistant" :text (xide-remote--s (xide-truncate tx xide-remote--reply-length)))
                       out)))
             (dolist (c (plist-get m :calls))
               (let* ((result (cdr (assoc (plist-get c :id) answers))) (plan (xide-agent-plan c))
                      (answer (and (xide-agent-questions c) (plist-get result :content)))
                      (target (or (xide-chat--tool-target c) ""))
                      (verb (xide-remote--s (nth 1 (xide-chat--tool-style (plist-get c :name))))))
                 (cond
                  ;; (one that waits for you stands on its card)
                  ((and plan (equal (plist-get c :id) (plist-get (xide-agent-pending-call a) :id))))
                  (plan
                   (push (list :role "assistant" :text (xide-remote--s (xide-truncate plan xide-remote--reply-length))) out)
                   (when result
                     (push (if-let* ((said (xide-agent-plan-remarks (plist-get result :content))))
                               (list :role "user" :text (xide-remote--s (xide-truncate said 4000)))
                             (list :role "tool" :verb verb :text (if (plist-get result :error) "not approved" "approved")))
                           out)))
                  ((and answer (not (equal answer xide-agent-no-answer)))
                   ;; what you answered to it, a line per question
                   (dolist (l (split-string answer "\n"))
                     (push (list :role "tool" :verb verb :text (xide-remote--s (xide-truncate l 1000)) :whole t) out)))
                  (t (push (list :role "tool" :verb verb
                                 :text (xide-remote--s (xide-truncate (if answer (concat target ": skipped") target) 300)))
                           out)))))))
        (error (push (list :role "tool" :verb "not shown" :text (error-message-string err)) out))))
    (nreverse out)))

;;;; Answering the phones

(defun xide-remote--send-json (n code obj)
  "Answer question N with CODE and OBJ."
  (let ((json (xide-remote--json obj)))
    (when (eql n xide-remote--open)
      (setq xide-remote--open nil)
      (when xide-remote--rid
        (if (= code 200) (puthash xide-remote--rid (cons (float-time) json) xide-remote--answered)
          ;; refused: sent again, it is tried again
          (remhash xide-remote--rid xide-remote--answered))))
    (xide-remote--tell (list 'answer n code json))))

(defun xide-remote--error (n code msg)
  (xide-remote--send-json n code (list :error msg)))

(defun xide-remote--body (body)
  "BODY parsed as a JSON object (alist)."
  (if (string-empty-p (string-trim (or body ""))) nil
    (condition-case nil (json-parse-string body :object-type 'alist :null-object nil :false-object nil)
      (error (user-error "Bad JSON")))))

(defun xide-remote--asked (n method path id body)
  "Answer question N of the device with ID: METHOD PATH, BODY as JSON.
An action may carry `rid', an id the phone gives it: sent again with the
same id (its answer was lost on the way), it is answered, not done again.
With `again' it is you who sent it again: if the agent was stopped since
it took the message, it takes it once more."
  (let ((dev (seq-find (lambda (d) (equal (plist-get d :id) id)) xide-remote--devices))
        (xide-remote--open n) (xide-remote--rid nil))
    (when dev
      (plist-put dev :seen (float-time))
      (setq xide-remote--seen-dirty t))
    (condition-case err
        (let* ((in (xide-remote--body body))
               (rid (alist-get 'rid in))
               (key (and dev (equal method "POST") (stringp rid) (<= 8 (length rid) 64) (concat id "/" rid)))
               (done (and key (gethash key xide-remote--answered))))
          (when (and done (alist-get 'again in) (not (eq (cdr done) 'doing)))
            (let ((a (xide-agent-by-id (nth 2 (split-string path "/" t)))))
              (when (and a (eq (xide-agent-status a) 'stopped)) (setq done nil))))
          (cond
           ((and (null id) (equal path "/api/pair")) (xide-remote--pair-request n in))
           ((not dev) (xide-remote--error n 401 "not paired"))
           ((eq (cdr done) 'doing) (xide-remote--error n 503 "It is being done"))
           (done (setq xide-remote--open nil)
                 (xide-remote--tell (list 'answer n 200 (cdr done))))
           (t (when key
                ;; for a day: a phone may sleep before it sends it again
                (maphash (lambda (k v) (when (> (- (float-time) (car v)) 86400) (remhash k xide-remote--answered)))
                         xide-remote--answered)
                (puthash key (cons (float-time) 'doing) xide-remote--answered)
                (setq xide-remote--rid key))
              (xide-remote--api n method path dev in)))
          (when xide-remote--open (error "No answer to %s %s" method path)))
      (user-error (xide-remote--error n 400 (error-message-string err)))
      ((error quit) (message "XIDE remote: %s" (error-message-string err))
       (xide-remote--error n 500 (error-message-string err))))))

(defun xide-remote--pair-request (n in)
  "Exchange a pairing code for a token."
  (let ((p xide-remote--pairing))
    (cond
     ((or (null p) (> (float-time) (plist-get p :expires)))
      (setq xide-remote--pairing nil)
      (xide-remote--error n 403 "No pairing is open: run M-x xide-remote-pair in Emacs"))
     ((not (equal (xide-remote--norm-code (alist-get 'code in)) (plist-get p :code)))
      (if (>= (cl-incf (plist-get p :tries)) 5)
          (progn (setq xide-remote--pairing nil)
                 (xide-remote--panel-refresh)
                 (message "XIDE remote: pairing closed after 5 wrong codes")
                 (xide-remote--error n 403 "Too many wrong codes: pair again in Emacs"))
        (xide-remote--error n 403 "Wrong code")))
     (t
      (let* ((token (xide-remote--random-hex 32))
             (name (xide-truncate (string-trim (or (alist-get 'name in) "")) 40))
             (dev (list :id (xide-remote--random-hex 4)
                        :name (if (string-empty-p name) "phone" name)
                        :hash (xide-remote--hash token)
                        :control (plist-get p :control)
                        :created (float-time) :seen (float-time))))
        (setq xide-remote--pairing nil)
        (xide-remote--sync-devices)
        (setq xide-remote--devices (append xide-remote--devices (list dev)))
        (xide-remote--save-devices)
        (xide-remote--tell-devices)
        (xide-remote--log dev "paired" nil (if (plist-get dev :control) "control" "read-only"))
        (message "XIDE remote: %s paired" (plist-get dev :name))
        (xide-remote--panel-refresh)
        (xide-remote--send-json n 200 (list :token token :name (plist-get dev :name)
                                            :control (if (plist-get dev :control) t :false))))))))

(defun xide-remote--api (n method path dev in)
  "Answer question N, METHOD PATH with request body IN, for device DEV."
  (let ((parts (split-string path "/" t)))   ; ("api" "agent" ID ACTION)
    (pcase (cons method (cdr parts))
      (`("GET" "mission" ,id "merge")
       (let ((p (xide-agent-by-id id)))
         (if (not (and p (xide-agent-mission p)))
             (xide-remote--error n 404 "no such mission")
           (let ((pv (xide-mission-merge-preview p)))
             (xide-remote--send-json
              n 200 (list :text (xide-mission--merge-text pv)
                          :into (plist-get pv :into) :ig (plist-get pv :ig)
                          :ahead (plist-get pv :ahead) :ff (if (plist-get pv :ff) t :false)
                          :stat (plist-get pv :stat)
                          :old (plist-get pv :old) :tip (plist-get pv :tip)))))))
      (`("GET" "agent" ,id)
       (let ((a (xide-agent-by-id id)))
         (if a (xide-remote--send-json n 200 (list :agent (xide-remote--agent a)
                                                   :messages (vconcat (xide-remote--messages a))))
           (xide-remote--error n 404 "no such agent"))))
      (`("GET" "map" ,id)
       (let ((a (xide-agent-by-id id)))
         (if (not a) (xide-remote--error n 404 "no such agent")
           (xide-remote--send-json
            n 200 (append (list :agent (xide-agent-name a))
                          (xide-arch-json (xide-agent-root a) (xide-map--activity a)
                                          (xide-agent-features a)))))))
      (`("POST" "map" ,id "draw")
       (let ((a (xide-agent-by-id id)))
         (cond
          ((not (plist-get dev :control)) (xide-remote--error n 403 "This device is read-only"))
          ((not a) (xide-remote--error n 404 "no such agent"))
          ((xide-arch-running-p (xide-agent-root a)) (xide-remote--error n 409 "It is being drawn"))
          (t (xide-arch-generate (xide-agent-root a))
             (xide-remote--log dev "map draw" a (xide-agent-root a))
             (xide-remote--send-json n 200 (list :ok t :text "Claude Code is reading the project"))))))
      (`("POST" ,(or "agent" "mission") ,id ,action)
       (let ((a (xide-agent-by-id id)))
         (cond
          ((not (plist-get dev :control))
           (xide-remote--error n 403 "This device is read-only"))
          ((not a) (xide-remote--error n 404 "no such agent"))
          ((equal (nth 1 parts) "mission")
           (xide-remote--mission-action n dev a action in))
          (t (xide-remote--agent-action n dev a action in)))))
      (_ (xide-remote--error n 404 "not found")))))

(defun xide-remote--answers (call given)
  "What a phone says you answered to CALL, as kept in it.
GIVEN has the options picked (counted from 0) and a text for each question."
  (let* ((qs (xide-agent-questions call))
         (answers
          (and (vectorp given) (= (length given) (length qs))
               (cl-mapcar
                (lambda (q g)
                  (let ((picked (append (alist-get 'picked g) nil)) (words (string-trim (or (alist-get 'text g) ""))))
                    (unless (and (seq-every-p #'natnump picked)
                                 (< (apply #'max 0 picked) (length (alist-get 'options q)))
                                 (or (null (cdr picked)) (xide-agent-multi-p q)))
                      (user-error "The question has no such options"))
                    (cons (delete-dups picked) (and (not (string-empty-p words)) words))))
                qs given))))
    (unless (seq-some (lambda (c) (or (car c) (cdr c))) answers) (user-error "Choose an answer, or type one"))
    (vconcat answers)))

(defun xide-remote--agent-action (n dev a action in)
  "Do ACTION on agent A for device DEV."
  (let ((call (xide-agent-pending-call a)) (asking (xide-agent-asking a))
        (text (string-trim (or (alist-get 'text in) ""))))
    (pcase action
      ((or "approve" "always" "deny" "answer")
       (cond
        ((not call) (xide-remote--error n 409 "Nothing is waiting for approval any more"))
        ((or (not (equal (xide-remote--s (plist-get call :id)) (alist-get 'call in)))
             ;; a question is answered or skipped, another call is not
             (if asking (member action '("approve" "always")) (equal action "answer")))
         (xide-remote--error n 409 "The request changed: look again"))
        ((equal action "answer")
         (plist-put call :answers (xide-remote--answers call (alist-get 'answers in)))
         (xide-remote--log dev action a
                           (xide-agent-flat (mapconcat (lambda (i) (or (xide-agent-answer-to call i) "-"))
                                                       (number-sequence 0 (1- (length (plist-get call :answers))))
                                                       "; ")))
         (xide-agent--emit a 'info (format "📱 Answered from %s" (plist-get dev :name)))
         (xide-agent-answer a call)
         (xide-remote--send-json n 200 (list :ok t)))
        (t
         (let ((what (xide-remote--s (or (xide-chat--tool-target call) (plist-get call :name)))))
           (xide-remote--log dev action a what)
           (xide-agent--emit a 'info (format "📱 %s from %s: %s"
                                             (pcase action
                                               ("deny" (cond (asking "Skipped")
                                                             ((and (xide-agent-plan call) (not (string-empty-p text)))
                                                              "Sent back")
                                                             (t "Denied")))
                                               ((and "always" (guard (not (xide-agent-plan call)))) "Always allowed")
                                               (_ "Approved"))
                                             (plist-get dev :name) (xide-truncate what 80)))
           (if (equal action "deny")
               (xide-agent-deny a (unless (string-empty-p text) text))
             (xide-agent-approve a (equal action "always")))
           (xide-remote--send-json n 200 (list :ok t))))))
      ("writing"
       ;; its Claude Code gets ready while you write
       (when (xide-agent-cc-p a) (xide-cc-writing a))
       (xide-remote--send-json n 200 (list :ok t)))
      ("send"
       (cond
        ((string-empty-p text) (xide-remote--error n 400 "Empty message"))
        ;; it was written before the phone knew of the question (a page from
        ;; before does not say so, and has no other way to answer)
        ((and asking (alist-get 'message in))
         (xide-remote--error n 409 (format "%s has just asked you a question: look at it first" (xide-agent-name a))))
        (t (xide-remote--log dev "send" a text)
           (xide-agent-reply a text)
           (xide-remote--send-json n 200 (list :ok t)))))
      ("mode"
       (let ((mode (and (stringp (alist-get 'mode in)) (intern (alist-get 'mode in))))
             (call (xide-agent-pending-call a)))
         (if (not (assq mode xide-modes))
             (xide-remote--error n 400 "No such mode")
           (xide-agent-set-mode a mode)
           (xide-remote--log dev "mode" a (symbol-name mode))
           (xide-agent--emit a 'info (format "📱 Mode -> %s from %s" mode (plist-get dev :name)))
           ;; what waits and the new mode lets through goes on now
           (let ((go (and call (eq (xide-agent-status a) 'waiting)
                          (xide-remote--mode-allows a call))))
             (when go
               (xide-remote--log dev "approve" a "(mode)")
               (xide-agent-approve a))
             (xide-remote--send-json n 200 (list :ok t :approved (if go t :false)))))))
      ("model"
       (let ((model (alist-get 'model in)))
         (if (not (and (stringp model)
                       (member model (xide-provider-models (xide-agent-provider a)))))
             (xide-remote--error n 400 "No such model")
           (xide-agent-set-model a (xide-agent-provider a) model)
           (xide-remote--log dev "model" a model)
           (xide-agent--emit a 'info (format "📱 Model -> %s from %s" (xide-model-label model)
                                             (plist-get dev :name)))
           (xide-invalidate 'agents 'models)
           ;; the effort it keeps, as the new model takes it
           (xide-remote--send-json
            n 200 (list :ok t :effort (xide-remote--s (xide-agent-effective-effort a)))))))
      ("effort"
       (let* ((name (alist-get 'effort in))
              (effort (and (stringp name) (not (string-empty-p name)) (intern name))))
         (if (not (or (null effort) (memq effort (xide-model-efforts (xide-agent-model a)))))
             (xide-remote--error n 400 "This model has no such effort")
           (xide-agent-set-effort a effort)
           (xide-remote--log dev "effort" a (or name "default"))
           (xide-agent--emit a 'info (format "📱 Effort -> %s from %s" (or effort "default")
                                             (plist-get dev :name)))
           (xide-invalidate 'agents)
           (xide-remote--send-json n 200 (list :ok t)))))
      ("stop"
       (cond
        ((or (memq (xide-agent-status a) '(working waiting)) (and (xide-agent-left-p a) (not (xide-pipeline-running-p a))))
         (xide-remote--log dev "stop" a nil)
         ;; what you had queued goes back into the box of the phone that
         ;; stopped it (a page from before cannot take it)
         (let (unsent)
           (xide-agent-stop a (and (alist-get 'back in)
                                   (lambda (text)
                                     (setq unsent text)
                                     (xide-agent--emit a 'info
                                                       (format "📱 What was queued is back in the box on %s: %s"
                                                               (plist-get dev :name)
                                                               (xide-truncate (xide-agent-flat text) 100))))))
           (xide-remote--send-json n 200 (list :ok t :unsent (xide-remote--s unsent)))))
        ;; only the checks of its work are still at it
        ((xide-pipeline-running-p a)
         (xide-remote--log dev "stop" a nil)
         (xide-pipeline-cancel a)
         (xide-remote--send-json n 200 (list :ok t)))
        (t (xide-remote--error n 409 "It is done already"))))
      ("resume"
       (if (not (xide-agent-resumable-p a))
           (xide-remote--error n 409 "It has no stopped turn to continue")
         (xide-remote--log dev "resume" a nil)
         (xide-resume a)
         (xide-remote--send-json n 200 (list :ok t))))
      (_ (xide-remote--error n 404 "unknown action")))))

(defun xide-remote--mode-allows (agent call)
  "Non-nil when AGENT would run CALL without asking, in the mode it is in now."
  (if (plist-get call :cc-request)
      (eq (xide-cc--verdict agent call) t)
    (not (or (xide-agent--refusal agent call) (xide-agent--needs-approval agent call)))))

(defun xide-remote--mission-action (n dev planner action in)
  "Do mission ACTION on PLANNER for device DEV, with request body IN."
  (unless (xide-agent-mission planner) (user-error "Not a mission"))
  (let ((say (lambda (what)
               (xide-remote--log dev (concat "mission " action) planner what)
               (xide-agent--emit planner 'info (format "📱 mission %s from %s%s" action (plist-get dev :name)
                                                       (if what (concat ": " what) ""))))))
    (pcase action
      ("merge"
       (if (not (eq (xide-mission--get planner :status) 'done))
           (xide-remote--error n 409 "Only a verified mission is merged from the phone")
         ;; merge what the phone was shown, nothing newer
         (let* ((pv (xide-mission-merge-preview planner (alist-get 'into in)))
                (pv (plist-put (plist-put pv :tip (alist-get 'tip in)) :old (alist-get 'old in))))
           (xide-mission--merge-do planner pv)
           (funcall say (format "%s into %s" (plist-get pv :ig) (plist-get pv :into)))
           (xide-remote--send-json n 200 (list :ok t :text (format "Merged into %s" (plist-get pv :into)))))))
      ("ok"
       ;; a blocked or failed item, taken as it is
       (let* ((id (xide-remote--s (alist-get 'item in)))
              (skip (eq (alist-get 'skip in) t))
              (st (xide-mission--item-ok planner id skip)))
         (funcall say (format "item %s%s" id (if skip " (no checks)" "")))
         (xide-remote--send-json n 200 (list :ok t :text (if (eq st 'checking)
                                                             (format "Item %s: checking, then merging" id)
                                                           (format "Item %s: merging" id))))))
      ("continue"
       (let* ((goal (string-trim (or (alist-get 'goal in) "")))
              (next (if (string-empty-p goal) (user-error "Write what to do next")
                      (xide-mission-continue-with planner goal))))
         (funcall say goal)
         (xide-remote--send-json n 200 (list :ok t :id (xide-agent-id next)
                                             :text (format "Mission %s started" (xide-mission--get next :name))))))
      (_
       (let ((fn (pcase action
                   ("build" #'xide-mission-build)
                   ("resume" #'xide-mission-resume)
                   ("replan" #'xide-mission-replan)
                   ("verify" #'xide-mission-verify))))
         (if (not fn) (xide-remote--error n 404 "unknown action")
           (funcall say nil)
           (funcall fn planner)
           (xide-remote--send-json n 200 (list :ok t))))))))

(defun xide-remote--log (dev action agent detail)
  "Append a line to remote.log."
  (let ((line (format "%s  %-10s %-14s %s %s\n" (format-time-string "%F %T")
                      (xide-truncate (plist-get dev :name) 10) action
                      (if agent (xide-agent-name agent) "-")
                      (replace-regexp-in-string "\n" "⏎" (or detail "")))))
    (ignore-errors
      (xide--no-lock (write-region line nil (xide-data-file "remote.log") t 'silent)))))

;;;; Live updates

(defun xide-remote--send-fleet (&optional changed)
  "Tell the relay the fleet as it is; CHANGED: agents whose conversation moved.
The conversations among them that a phone shows go along."
  (xide-remote--tell
   (list 'fleet (float-time) (xide-remote--json (xide-remote--rest))
         (mapcar (lambda (a) (cons (xide-agent-id a) (xide-remote--agent-json a))) xide--agents)
         changed
         (mapcar #'xide-remote--talk (seq-intersection changed xide-remote--watched)))))

(defun xide-remote--talk (id)
  "The conversation of agent ID for the relay: ((ID . TEXT) MESSAGE...).
The messages are JSON.  TEXT is the reply it is writing."
  (let* ((a (xide-agent-by-id id)) (text (if a (xide-remote--writes a) "")))
    (setf (alist-get id xide-remote--texts nil nil #'equal) text)
    (cons (cons id text) (and a (mapcar #'xide-remote--json (xide-remote--messages a))))))

(defun xide-remote--writes (a)
  "The reply agent A is writing, as a phone will show it once it is complete."
  (let ((s (xide-remote--s (xide-truncate (xide-agent-text-so-far a) xide-remote--reply-length))))
    ;; there and back: what JSON cannot carry is gone
    (if (string-empty-p s) s (json-parse-string (xide-remote--json s)))))

(defun xide-remote--send-written (id)
  "Send what agent ID wrote since the last time."
  (when-let* ((had (assoc id xide-remote--texts)) (a (xide-agent-by-id id)))
    (let ((text (xide-remote--writes a)))
      (cond ((equal text (cdr had)))
            ((string-prefix-p (cdr had) text)
             (xide-remote--tell (list 'more id (substring text (length (cdr had)))))
             (setcdr had text))
            ;; it is complete, a message now
            (t (xide-remote--tell (cons 'talk (xide-remote--talk id))))))))

(defun xide-remote--broadcast (&optional written)
  "Send what changed to the phones.
WRITTEN: only what agents wrote, unless the fleet may have changed too."
  (when (timerp xide-remote--timer) (cancel-timer xide-remote--timer))
  (setq xide-remote--timer nil xide-remote--sent (float-time))
  (when (or xide-remote--stale (not written))
    (setq xide-remote--stale nil)
    (xide-remote--send-fleet (prog1 xide-remote--changed (setq xide-remote--changed nil))))
  (mapc #'xide-remote--send-written (prog1 xide-remote--wrote (setq xide-remote--wrote nil))))

(defun xide-remote--schedule (&optional written)
  "Send what changed: at once, but five times a second at most.
WRITTEN: agents only went on writing.
While no phone looks, only so often that the relay has something to show
when one comes and Emacs is busy."
  (unless written (setq xide-remote--stale t))
  (let* ((now (float-time)) (gap (if (seq-some #'cadr xide-remote--phones) 0.2 10))
         ;; the last one may seem to be yet to come: the clock was set back
         (due (max (+ now 0.05) (min (+ now gap) (+ xide-remote--sent gap)))))
    (when (or (null xide-remote--timer) (< due (- xide-remote--due 0.05)))
      (when xide-remote--timer (cancel-timer xide-remote--timer))
      (setq xide-remote--due due
            xide-remote--timer (run-with-timer (- due now) nil #'xide-remote--broadcast t)))))

(defun xide-remote--mark (id)
  "Note that the conversation of agent ID, or its map, changed."
  (unless (member id xide-remote--changed) (push id xide-remote--changed)))

(defun xide-remote--arch-changed (root)
  "Phones showing the diagram of ROOT's repository get it again."
  (let ((key (xide-arch--key root)))
    (dolist (a xide--agents)
      (when (equal (xide-arch--key (xide-agent-root a)) key)
        (xide-remote--mark (xide-agent-id a))))
    (xide-remote--schedule)))

(defun xide-remote--on-event (agent event &rest args)
  "Follow AGENT's EVENT: refresh phones, notify, keep the machine awake."
  (when xide-remote--on
    (pcase event
      ;; of what it writes only the phones that show it hear
      ('text (let ((id (xide-agent-id agent)))
               (when (member id xide-remote--watched)
                 (cl-pushnew id xide-remote--wrote :test #'equal)
                 (xide-remote--schedule t))))
      ((or 'thinking 'step))
      (_ (xide-remote--mark (xide-agent-id agent))
         (xide-remote--schedule)))
    (when (memq event '(status destroyed unloaded pipeline))
      (xide-remote--update-inhibit)
      (pcase event
        ('status (xide-remote--status-changed agent (car args)))
        ('pipeline (xide-remote--checks-over agent))
        (_ (setq xide-remote--unchecked (assq-delete-all agent xide-remote--unchecked))))
      (xide-remote--missions-changed))))

;;;; The relay

(defun xide-remote--tell (msg)
  "Tell the relay MSG, a list."
  (cond ((eq xide-remote--relay t) (xide-relay-receive msg))
        ;; one that does not take it in time is dropped, and started again
        ((process-live-p xide-remote--link) (xide-relay-write xide-remote--link (xide-relay-line msg)))))

(defun xide-remote--from-relay (msg)
  "Do what MSG, a list from the relay, says.
A question is always answered, whatever goes wrong: while it is not, the
phones are told that XIDE is busy."
  (setq xide-remote--quiet 0)
  (pcase msg
    (`(ask ,n ,time ,method ,path ,id ,body)
     (xide-remote--kept-waiting time)
     (xide-remote--asked n method path id body))
    (`(ping ,n ,time ,fleet)
     (xide-remote--kept-waiting time)
     (when fleet
       (condition-case err (xide-remote--broadcast)
         (error (message "XIDE remote: the fleet did not go out: %s" (error-message-string err)))))
     (xide-remote--tell (list 'answer n)))
    (`(watch ,ids)
     (let ((new (seq-difference ids xide-remote--watched)))
       (setq xide-remote--watched ids
             xide-remote--texts (seq-filter (lambda (x) (member (car x) ids)) xide-remote--texts))
       (dolist (id new) (xide-remote--tell (cons 'talk (xide-remote--talk id))))))
    (`(phones ,phones)
     (setq xide-remote--phones phones)
     (xide-remote--phones-seen)
     ;; one looks: what waited for that goes out
     (when xide-remote--timer (xide-remote--schedule t))
     (xide-remote--update-inhibit)
     (xide-remote--panel-refresh))
    (`(note ,id ,text)
     (xide-remote--note (plist-get (seq-find (lambda (d) (equal (plist-get d :id) id)) xide-remote--devices) :name)
                        text))
    ('(listening)
     (setq xide-remote--port-state t)
     ;; it may have waited long for another XIDE to leave the port
     (xide-remote--sync-devices)
     (xide-remote--panel-refresh))
    (`(no-port ,why)
     (setq xide-remote--port-state (format "port %d: %s" xide-remote-port why))
     (message "XIDE remote: %s; trying again" xide-remote--port-state)
     (xide-remote--panel-refresh))))

(defun xide-remote--kept-waiting (time)
  "Note it when the relay asked something at TIME and it is long ago:
Emacs was busy, and the phones saw that."
  (let* ((now (float-time)) (late (- now time)))
    (when (and (> late 5) (> time xide-remote--late))
      (setq xide-remote--late now)
      (ignore-errors
        (xide-remote--note "Emacs" (format "was busy for %d s%s" late
                                           (if (> (+ (car xide-git-slow) 5) time)
                                               (format " (%s)" (cdr xide-git-slow)) "")))))))

(defun xide-remote--phones-seen ()
  "The phones that look now were seen now."
  (dolist (d xide-remote--devices)
    (when (member (list (plist-get d :id) t) xide-remote--phones)
      (plist-put d :seen (float-time))
      (setq xide-remote--seen-dirty t))))

(defun xide-remote--note (who text)
  "Add a line about a connection, WHO and TEXT, to remote-connections.log."
  (let ((file (xide-data-file "remote-connections.log"))
        (line (format "%s  %-12s %s" (format-time-string "%F %T") (xide-truncate (or who "?") 12)
                      (replace-regexp-in-string "[\n\r]" " " (xide-truncate text 200)))))
    (setq xide-remote--notes (seq-take (cons line xide-remote--notes) 50))
    (ignore-errors
      ;; the last ones are enough
      (when (> (or (file-attribute-size (file-attributes file)) 0) 200000)
        (rename-file file (concat file ".old") t))
      (xide--no-lock (write-region (concat line "\n") nil file t 'silent)))
    (xide-remote--panel-refresh)))

(defvar xide-remote--source nil
  "The files of the page as they were when the relay started: (NAME . TEXT).
An update of XIDE changes them, but not the relay that runs: the page it
serves stays one that knows how to talk to it, in other colors too.")

(defun xide-remote--files ()
  "What the relay needs to serve the page: (files VERSION FILES)."
  (let* ((text (lambda (name)
                 (or (cdr (assoc name xide-remote--source))
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name name (xide-remote--dir)))
                       (setf (alist-get name xide-remote--source nil nil #'equal) (buffer-string))))))
         (logo (xide-logo-svg 'lime 64 t))
         (html (thread-last (funcall text "index.html")
                            (string-replace "@LOGO@" (concat "data:image/svg+xml;base64,"
                                                             (base64-encode-string logo t)))
                            (string-replace
                             "/*PALETTE*/"
                             (mapconcat (lambda (k) (format "--%s:%s;" k (xide-c k)))
                                        '(gap base bg float bg-hi edge fg dim faint blue cyan lime amber
                                              violet magenta red rose)
                                        ""))))
         ;; a page that is open sees by it that there is a newer one
         (version (substring (secure-hash 'sha1 (encode-coding-string html 'utf-8-unix)) 0 10)))
    (list 'files version
          (list
           (list "/" "text/html; charset=utf-8" (string-replace "@PAGE@" version html))
           (list "/sw.js" "text/javascript; charset=utf-8" (funcall text "sw.js"))
           (list "/icon.svg" "image/svg+xml" logo)
           (list "/icon.png" "image/png"
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally (expand-file-name "icon.png" (xide-remote--dir)))
                   (base64-encode-string (buffer-string) t))
                 'base64)
           (list "/manifest.webmanifest" "application/manifest+json"
                 (xide-remote--json
                  (list :name "XIDE" :short_name "XIDE" :start_url "./" :scope "./" :display "standalone"
                        :background_color (xide-c 'gap) :theme_color (xide-c 'gap)
                        :icons (vector (list :src "icon.png" :sizes "180x180" :type "image/png")
                                       (list :src "icon.svg" :sizes "any" :type "image/svg+xml")))))))))

(defun xide-remote-page-changed ()
  "Give the phones the page anew: the colors changed."
  (when xide-remote--on (xide-remote--tell (xide-remote--files))))

(defun xide-remote--tell-devices ()
  "Tell the relay who may connect."
  (xide-remote--tell (list 'devices (mapcar (lambda (d) (list :id (plist-get d :id) :name (plist-get d :name)
                                                              :hash (plist-get d :hash)
                                                              :control (and (plist-get d :control) t)))
                                            xide-remote--devices))))

(defun xide-remote--tell-all ()
  "Tell the relay all it needs before it listens."
  (xide-remote--sync-devices)
  (setq xide-remote--source nil)
  (xide-remote--tell (xide-remote--files))
  (xide-remote--tell-devices)
  (xide-remote--broadcast))

(defun xide-remote--start-relay ()
  "Start the relay's process.  It connects back here, with a secret."
  (let* ((secret (xide-remote--random-hex 32))
         (default-directory (file-name-as-directory (expand-file-name xide-data-directory)))
         (emacs (expand-file-name invocation-name invocation-directory))
         (args (list "-Q" "--batch" "-l" (file-name-sans-extension (locate-library "xide-relay"))
                     "-f" "xide-relay-main")))
    (setq xide-remote--port-state "starting" xide-remote--quiet 0 xide-remote--relay-said ""
          xide-remote--door
          (make-network-process :name "xide-remote" :server 1 :host "127.0.0.1" :service t :family 'ipv4
                                :coding 'binary :noquery t :sentinel #'ignore
                                :filter (lambda (p chunk) (xide-remote--from-door p chunk secret)))
          xide-remote--relay
          (make-process :name "xide-relay" :buffer nil :noquery t :connection-type 'pipe
                        ;; Emacs in batch mode dies of writing to a phone that
                        ;; has just gone, unless SIGPIPE is ignored
                        :command (if (eq system-type 'windows-nt) (cons emacs args)
                                   (append (list "/bin/sh" "-c" "trap '' PIPE; exec \"$0\" \"$@\"" emacs) args))
                        :filter (lambda (_ s) (setq xide-remote--relay-said
                                                    (let ((all (concat xide-remote--relay-said s)))
                                                      (substring all (max 0 (- (length all) 500))))))
                        :sentinel #'xide-remote--relay-ended))
    (process-put xide-remote--relay :started (float-time))
    ;; when it has ended already, `xide-remote--relay-ended' goes on from there
    (ignore-errors
      (process-send-string xide-remote--relay
                           (format "%S\n" (list (process-contact xide-remote--door :service) secret
                                                (cons 'xide-relay-write-limit xide-relay-write-limit)
                                                (cons 'xide-relay-busy-after xide-relay-busy-after)
                                                (cons 'xide-relay-ping-interval xide-relay-ping-interval)))))))

(defun xide-remote--from-door (proc chunk secret)
  "PROC connected and says CHUNK: the relay if it knows SECRET."
  (if (eq proc xide-remote--link)
      (xide-relay-lines proc chunk (lambda (l) (xide-remote--from-relay (xide-relay-read l))))
    (let ((said (concat (process-get proc :said) chunk)))
      (process-put proc :said said)
      (cond
       ((string-prefix-p (concat secret "\n") said)
        (setq xide-remote--link proc)
        ;; nobody else is waited for
        (delete-process xide-remote--door)
        (condition-case err
            (progn (xide-remote--tell-all)
                   (xide-remote--tell (list 'listen xide-remote-host xide-remote-port)))
          (error (setq xide-remote--port-state (error-message-string err))
                 (message "XIDE remote: %s" xide-remote--port-state)
                 (xide-remote--panel-refresh)))
        (xide-remote--from-door proc (substring said (1+ (length secret))) secret))
       ((not (string-prefix-p said secret)) (delete-process proc))))))

(defun xide-remote--relay-ended (proc _event)
  "The relay's process PROC ended: start it again, if it is wanted."
  (when (and (not (process-live-p proc)) (eq proc xide-remote--relay))
    (mapc (lambda (p) (when (processp p) (delete-process p))) (list xide-remote--link xide-remote--door))
    (setq xide-remote--relay nil xide-remote--link nil xide-remote--phones nil xide-remote--watched nil
          xide-remote--port-state "starting")
    (when xide-remote--on
      (setq xide-remote--failures
            (if (> (- (float-time) (process-get proc :started)) 60) 1 (1+ xide-remote--failures)))
      (xide-remote--note "relay" (format "ended (%s)%s: started again" (process-exit-status proc)
                                         (let ((said (string-trim xide-remote--relay-said)))
                                           (if (string-empty-p said) "" (concat ", " said)))))
      (run-with-timer (if (= xide-remote--failures 1) 0 1) nil #'xide-remote--relay-again))))

(defun xide-remote--relay-again ()
  "Start the relay again; after three failures, answer the phones here."
  (when (and xide-remote--on (null xide-remote--relay))
    (condition-case err
        (if (< xide-remote--failures 4) (xide-remote--start-relay) (xide-remote--serve-here))
      (error (setq xide-remote--port-state (error-message-string err))
             (message "XIDE remote: %s; trying again" xide-remote--port-state)
             (run-with-timer 10 nil #'xide-remote--relay-again)))
    (xide-remote--panel-refresh)))

(defun xide-remote--serve-here ()
  "Answer the phones from this Emacs, without a process of its own."
  (setq xide-relay-tell #'xide-remote--from-relay
        xide-remote--relay t)
  (condition-case err
      (progn (xide-remote--tell-all)
             (xide-relay-listen xide-remote-host xide-remote-port)
             (setq xide-remote--port-state t))
    (error (setq xide-remote--relay nil)
           (signal (car err) (cdr err)))))

(defun xide-remote--beat ()
  "Every 15 seconds: the relay is well, the phones here were seen, the machine
stays awake."
  ;; When Emacs was busy for long, its timers make up for what they missed
  ;; before it reads what the relay said meanwhile: that is one beat.
  (when (> (- (float-time) xide-remote--beaten) 10)
    (setq xide-remote--beaten (float-time))
    (cl-incf xide-remote--quiet))
  (when (and (processp xide-remote--relay) (> xide-remote--quiet 4))
    ;; it stands still
    (delete-process xide-remote--relay))
  (xide-remote--sync-devices)
  ;; an agent renamed, a project opened: no event tells of that
  (when (seq-some #'cadr xide-remote--phones) (xide-remote--schedule))
  (xide-remote--notify-held)
  (xide-remote--phones-seen)
  (when xide-remote--seen-dirty (xide-remote--save-devices))
  (xide-remote--update-inhibit))

;;;; Notifications

(defun xide-remote--away-p ()
  (or (null xide-remote-notify-away)
      (let ((idle (current-idle-time)))
        (and idle (>= (float-time idle) xide-remote-notify-away)))))

(defun xide-remote--agent-need (agent)
  "What AGENT needs you for: `approval', `question', `error', or nil."
  (pcase (xide-agent-status agent)
    ('waiting (if (and (xide-agent-pending-call agent) (not (xide-agent-asking agent))) 'approval 'question))
    ('error 'error)))

(defun xide-remote--status-changed (agent status)
  "Notify AGENT's move to STATUS when it is news."
  (let* ((id (xide-agent-id agent))
         (old (gethash id xide-remote--last-status)))
    (puthash id status xide-remote--last-status)
    (unless (eq old status)
      (let ((name (xide-agent-name agent))
            (top (not (xide-agent-parent-agent agent))))
        (pcase status
          ((or 'waiting 'error)
           (when-let* ((need (xide-remote--agent-need agent)))
             (xide-remote--notify need agent
                                  (format (pcase need
                                            ('approval "%s needs approval")
                                            ('question (if (xide-agent-asking agent) "%s asks you a question"
                                                         "%s is waiting for you"))
                                            (_ "%s stopped with an error"))
                                          name)
                                  4 (lambda () (eq (xide-remote--agent-need agent) need)))))
          ('done
           (let ((began (or (xide-agent-turn-start agent) (float-time))))
             (when (and top (not (xide-agent-mission agent))
                        (>= (- (float-time) began) xide-remote-notify-done-after))
               (if (not (xide-check-command agent)) (xide-remote--finished agent began)
                 ;; the project's check may send it back to work: it begins right after this
                 (xide-undo-when-over agent (lambda (_) (run-at-time 0 nil #'xide-remote--unless-checked agent began))))))))))))

(defun xide-remote--unless-checked (agent began)
  "Say that AGENT has finished what BEGAN then, or wait for its check."
  (cond ((not (memq agent xide--agents)))
        ((xide-pipeline-running-p agent)
         (unless (assq agent xide-remote--unchecked) (push (cons agent began) xide-remote--unchecked)))
        ((eq (xide-agent-status agent) 'done) (xide-remote--finished agent began))))

(defun xide-remote--checks-over (agent)
  "Say that AGENT has finished, if its pipeline was all that it waited for."
  (when-let* ((waits (assq agent xide-remote--unchecked)) ((not (xide-pipeline-running-p agent))))
    (setq xide-remote--unchecked (delq waits xide-remote--unchecked))
    (when (and (eq (xide-agent-status agent) 'done) (not (eq (plist-get (xide-agent-pipeline agent) :status) 'cancelled)))
      (xide-remote--finished agent (cdr waits)
                             (if-let* ((check (xide-pipeline-check-state agent)))
                                 (format "%s %s" (xide-truncate (xide-agent-flat (or (xide-check-command agent) "the check")) 40)
                                         (if (eq (car check) 'pass) "✔" (concat "✗ " (cdr check))))
                               (xide-pipeline-strip-text agent))))))

(defun xide-remote--finished (agent began &optional checks)
  "Notify that AGENT has finished what BEGAN then; CHECKS: how those went."
  (xide-remote--notify 'done agent (concat (format "%s finished (%s)" (xide-agent-name agent) (xide-format-duration (- (float-time) began)))
                                           (when checks (concat " · " checks)))
                       3))

(defun xide-remote--missions-changed ()
  "Notify missions that now need you."
  (dolist (p xide--agents)
    (when (xide-agent-mission p)
      (let* ((need (ignore-errors (car (xide-list--mission-needs-you p))))
             (id (xide-agent-id p)))
        (unless (equal need (gethash id xide-remote--mission-needs))
          (puthash id need xide-remote--mission-needs)
          ;; not when paused, nor once merged (you did that)
          (when (and need (not (equal need "paused")) (not (xide-mission--get p :merged-into)))
            (xide-remote--notify 'mission p
                                 (format "Mission %s: %s" (xide-mission--get p :name)
                                         (if (eq (xide-mission--get p :status) 'done) "verified"
                                           "needs you"))
                                 4 (lambda () (equal (gethash id xide-remote--mission-needs) need)))))))))

(defun xide-remote--click-url (agent)
  (when-let* ((base (xide-remote--public-url)))
    (concat (string-remove-suffix "/" base) "/#agent=" (xide-agent-id agent))))

(defun xide-remote--notify (kind agent text priority &optional still)
  "Push TEXT about AGENT to the phone, if KIND is wanted, once you are away.
STILL, a function, says whether it still holds: while you are not away,
or right after another push of the kind, the push waits as long as it
does.  Without STILL there is none then."
  (let ((key (format "%s/%s" (xide-agent-id agent) kind)))
    (when (and xide-remote-ntfy-topic (memq kind xide-remote-notify))
      (if (and (xide-remote--away-p)
               (> (- (float-time) (gethash key xide-remote--notified 0)) 20))
          (progn
            (puthash key (float-time) xide-remote--notified)
            (xide-remote-ntfy text nil priority (xide-remote--click-url agent)
                              (pcase kind ('error "x") ('done "white_check_mark") (_ "bell"))))
        (when still
          (setf (alist-get key xide-remote--held nil nil #'equal)
                (list kind agent text priority still)))))))

(defun xide-remote--notify-held ()
  "Push what waited until you are away, as far as it still holds."
  (pcase-dolist (`(,_ . ,args) (prog1 (reverse xide-remote--held) (setq xide-remote--held nil)))
    (when (and (memq (nth 1 args) xide--agents) (funcall (nth 4 args)))
      (apply #'xide-remote--notify args))))

(defun xide-remote-ntfy (text &optional title priority click tag)
  "Publish TEXT to `xide-remote-ntfy-topic'."
  (when xide-remote-ntfy-topic
    (xide-http :url xide-remote-ntfy-server :headers '("Content-Type: application/json")
               :body (xide-remote--json
                      (append (list :topic xide-remote-ntfy-topic :message text
                                    :title (or title "XIDE") :priority (or priority 3))
                              (and tag (list :tags (vector tag)))
                              (and click (list :click click))))
               :on-done (lambda (status err)
                          (when (or err (not (eql status 200)))
                            (message "XIDE remote: ntfy failed: %s" (or err (format "HTTP %s" status))))))))

;;;; Keeping the machine awake

(defun xide-remote--inhibit-command ()
  (cond ((executable-find "systemd-inhibit")
         '("systemd-inhibit" "--what=sleep:idle" "--who=XIDE" "--why=Agents work, or a phone may look"
           "--mode=block" "sleep" "infinity"))
        ((executable-find "caffeinate") '("caffeinate" "-i"))))

(defun xide-remote--stay-awake-p ()
  "Non-nil when the machine must not go to sleep now."
  (let ((now (float-time)) (idle (current-idle-time))
        (used (or (seq-some #'cadr xide-remote--phones) (bound-and-true-p xide-checks)
                  (seq-some (lambda (a) (memq (xide-agent-status a) '(working waiting))) xide--agents))))
    (when used (setq xide-remote--last-use now))
    (and xide-remote--on xide-remote-inhibit-sleep
         (or used (eq xide-remote-inhibit-sleep 'always)
             ;; you may look again, or the phone just said that it is done
             (and idle (> (float-time idle) 60)
                  (< (- now xide-remote--last-use) (* 60 xide-remote-awake-after)))))))

(defun xide-remote--update-inhibit ()
  "Hold the machine awake, or let it go."
  (let ((stay (xide-remote--stay-awake-p)))
    (cond
     ((and stay (not (process-live-p xide-remote--inhibitor)) (not xide-remote--inhibit-failed))
      (when-let* ((argv (xide-remote--inhibit-command)))
        (setq xide-remote--inhibitor
              (make-process :name "xide-inhibit" :command argv :noquery t
                            :buffer nil :connection-type 'pipe
                            :sentinel (lambda (p _e)
                                        (unless (or (process-live-p p) (memq (process-exit-status p) '(0 9 15)))
                                          (setq xide-remote--inhibit-failed t)
                                          (message "XIDE remote: cannot keep the machine awake (%s exited %d)"
                                                   (car argv) (process-exit-status p))
                                          (xide-remote--panel-refresh)))))))
     ((and (not stay) (process-live-p xide-remote--inhibitor))
      (delete-process xide-remote--inhibitor)
      (setq xide-remote--inhibitor nil)))))

;;;; Commands

(defun xide-remote--public-url ()
  "Where the phone reaches the server."
  (or xide-remote-url (plist-get xide-remote--tailscale :url)))

(defun xide-remote--tailscale-program ()
  "Tailscale's command.  On a Mac it is often not in `exec-path'."
  (or (executable-find "tailscale")
      (seq-find #'file-executable-p '("/usr/local/bin/tailscale" "/opt/homebrew/bin/tailscale"
                                      "/Applications/Tailscale.app/Contents/MacOS/Tailscale"))))

(defun xide-remote--ask-tailscale ()
  "Ask Tailscale about this machine; the panel shows the answer when it comes."
  (when-let* ((ts (xide-remote--tailscale-program)))
    (let* ((default-directory temporary-file-directory)
           (ask (lambda (args fn)
                  (let ((out ""))
                    (ignore-errors
                      (make-process :name "xide-tailscale" :buffer nil :noquery t :connection-type 'pipe
                                    :command (cons ts args) :stderr nil
                                    :filter (lambda (_ s) (setq out (concat out s)))
                                    :sentinel (lambda (p _)
                                                (unless (process-live-p p)
                                                  (when (eq 0 (process-exit-status p)) (funcall fn out))
                                                  (xide-remote--panel-refresh)))))))))
      (funcall ask '("status" "--json")
               (lambda (out)
                 (let* ((st (ignore-errors (json-parse-string out :object-type 'alist :null-object nil)))
                        (self (alist-get 'Self st))
                        (dns (string-remove-suffix "." (or (alist-get 'DNSName self) ""))))
                   (setq xide-remote--tailscale
                         (thread-first xide-remote--tailscale
                                       (plist-put :url (unless (string-empty-p dns) (concat "https://" dns)))
                                       (plist-put :state (alist-get 'BackendState st))
                                       (plist-put :expires (ignore-errors
                                                             (float-time (date-to-time (alist-get 'KeyExpiry self))))))))))
      (funcall ask '("serve" "status" "--json")
               (lambda (out)
                 (setq xide-remote--tailscale
                       (plist-put xide-remote--tailscale :serves
                                  (if (string-search (format ":%d" xide-remote-port) out) 'yes 'no))))))))

(defun xide-remote-running-p ()
  "Non-nil when the server is on."
  xide-remote--on)

;;;###autoload
(defun xide-remote-start ()
  "Start the remote server."
  (interactive)
  (unless xide-remote--on
    ;; started on its own (a daemon with no frame): bring the projects back
    (when (and (null xide-projects) (fboundp 'xide--restore-session))
      (condition-case err (xide--restore-session)
        (error (message "XIDE remote: projects not restored: %s" (error-message-string err)))))
    (xide-remote--load-devices)
    (setq xide-remote--failures 0 xide-remote--phones nil xide-remote--watched nil xide-remote--on t)
    (condition-case err
        (if xide-remote-relay (xide-remote--start-relay) (xide-remote--serve-here))
      (error (setq xide-remote--on nil)
             (signal (car err) (cdr err))))
    (add-hook 'xide-agent-event-functions #'xide-remote--on-event)
    (add-hook 'xide-arch-changed-functions #'xide-remote--arch-changed)
    (dolist (a xide--agents) (puthash (xide-agent-id a) (xide-agent-status a) xide-remote--last-status))
    (dolist (a xide--agents)
      (when (xide-agent-mission a)
        (puthash (xide-agent-id a) (ignore-errors (car (xide-list--mission-needs-you a)))
                 xide-remote--mission-needs)))
    (setq xide-remote--inhibit-failed nil)
    (xide-remote--update-inhibit)
    (setq xide-remote--ping-timer (run-with-timer 15 15 #'xide-remote--beat))
    (unless xide-remote-url (xide-remote--ask-tailscale))
    (message "XIDE remote on http://%s:%d" xide-remote-host xide-remote-port))
  (xide-remote--panel-refresh))

(defun xide-remote-maybe-start ()
  "Start the server as XIDE starts, as `xide-remote-start-with-xide' says.
A failure (the port is taken) is only a message: XIDE opens anyway."
  (when (and xide-remote-start-with-xide (not (xide-remote-running-p))
             (or (eq xide-remote-start-with-xide t)
                 (progn (xide-remote--load-devices) xide-remote--devices)))
    (condition-case err (xide-remote-start)
      (error (message "XIDE remote did not start: %s" (error-message-string err))))))

(defun xide-remote-stop ()
  "Stop the remote server; phones disconnect."
  (interactive)
  (let ((relay xide-remote--relay))
    (xide-remote--tell '(bye "off"))
    (setq xide-remote--on nil xide-remote--relay nil)
    (dolist (timer (list xide-remote--ping-timer xide-remote--timer))
      (when (timerp timer) (cancel-timer timer)))
    ;; the relay ends as its link does, having told the phones
    (dolist (p (list xide-remote--link xide-remote--door)) (when (processp p) (delete-process p)))
    (when (processp relay)
      (run-with-timer 3 nil (lambda () (when (process-live-p relay) (delete-process relay))))))
  (setq xide-remote--ping-timer nil xide-remote--timer nil xide-remote--link nil xide-remote--door nil
        xide-remote--phones nil xide-remote--watched nil xide-remote--port-state nil
        xide-remote--wrote nil xide-remote--texts nil xide-remote--held nil)
  (remove-hook 'xide-agent-event-functions #'xide-remote--on-event)
  (remove-hook 'xide-arch-changed-functions #'xide-remote--arch-changed)
  (xide-remote--update-inhibit)
  (when xide-remote--seen-dirty
    (xide-remote--sync-devices)
    (xide-remote--save-devices))
  (xide-remote--panel-refresh)
  (message "XIDE remote stopped"))

;;;###autoload
(defun xide-remote-pair (&optional read-only)
  "Open a pairing for a new phone: it types the code shown.
With prefix argument READ-ONLY, the phone can look but not act."
  (interactive "P")
  (xide-remote-start)
  (setq xide-remote--pairing (list :code (xide-remote--new-code) :control (not read-only)
                                   :expires (+ (float-time) 600) :tries 0))
  (xide-remote))

(defun xide-remote-revoke (id)
  "Forget the device with ID; its phone must pair again."
  (interactive
   (list (let ((choices (mapcar (lambda (d) (list (format "%s (%s)" (plist-get d :name) (plist-get d :id))
                                                  (plist-get d :id)))
                                xide-remote--devices)))
           (unless choices (user-error "No paired devices"))
           (xide-read-choice "Revoke device" choices t))))
  (xide-remote--sync-devices)
  (let ((d (seq-find (lambda (d) (equal (plist-get d :id) id)) xide-remote--devices)))
    (setq xide-remote--devices (delq d xide-remote--devices))
    (xide-remote--save-devices)
    ;; its open page is cut off
    (xide-remote--tell-devices)
    (when d (xide-remote--log d "revoked" nil nil))
    (xide-remote--panel-refresh)))

(defun xide-remote-new-topic ()
  "Set `xide-remote-ntfy-topic' to a new random topic and save it."
  (interactive)
  (customize-save-variable 'xide-remote-ntfy-topic (concat "xide-" (xide-remote--random-hex 12)))
  (xide-remote--panel-refresh)
  (message "Subscribe to %s in the ntfy app" xide-remote-ntfy-topic))

(defun xide-remote-test-notification ()
  "Send a test notification."
  (interactive)
  (unless xide-remote-ntfy-topic (user-error "Set a topic first (t in the remote panel)"))
  (xide-remote-ntfy "Notifications from XIDE work" "XIDE" 3 (xide-remote--public-url) "tada")
  (message "Sent to %s" xide-remote-ntfy-topic))

;;;; The panel

(defvar xide-remote-panel-mode-map
  (let ((m (make-sparse-keymap)))
    ;; not s, n, t or d: those are C-c a keys for agents
    (define-key m (kbd "c") #'xide-remote-toggle)
    (define-key m (kbd "p") #'xide-remote-pair)
    (define-key m (kbd "D") #'xide-remote-revoke)
    (define-key m (kbd "L") #'xide-remote-new-topic)
    (define-key m (kbd "B") #'xide-remote-test-notification)
    (define-key m (kbd "g") #'xide-remote-refresh)
    m))

(define-derived-mode xide-remote-panel-mode special-mode "XIDE-Remote"
  "The remote panel: server, pairing and devices."
  (xide-ui-wrap))

(defun xide-remote-toggle ()
  "Start or stop the server."
  (interactive)
  (if (xide-remote-running-p) (xide-remote-stop) (xide-remote-start)))

(defun xide-remote--qr (url)
  "URL as a QR code to insert, or nil without qrencode."
  (when-let* ((qr (executable-find "qrencode")))
    (if (and (display-images-p) (image-type-available-p 'svg))
        (with-temp-buffer
          (when (eq 0 (call-process qr nil '(t nil) nil "-t" "SVG" "-m" "2" "-s" "6" "-o" "-" url))
            (propertize " " 'display (create-image (buffer-string) 'svg t))))
      (with-temp-buffer
        (when (eq 0 (call-process qr nil '(t nil) nil "-t" "UTF8" "-m" "2" url))
          (buffer-string))))))

(defun xide-remote--panel-refresh ()
  "Redraw the remote panel, if it is shown."
  (when-let* ((buf (get-buffer "*XIDE remote*")))
    (with-current-buffer buf
      (let* ((inhibit-read-only t) (pt (point))
             (url (xide-remote--public-url)) (ts xide-remote--tailscale)
             (h (lambda (s) (xide-p s 'amber :weight 'bold)))
             (d (lambda (s) (xide-p s 'dim)))
             ;; what is too long for the window goes on behind the label
             (row (lambda (label &rest strings)
                    (insert (propertize (concat label (apply #'concat strings) "\n")
                                        'wrap-prefix (make-string (string-width label) ?\s)))))
             (serve (format "tailscale serve --bg %d" xide-remote-port)))
        (erase-buffer)
        (funcall row (concat (funcall h "XIDE REMOTE") "  ")
                 (cond ((not xide-remote--on) (xide-p "○ off" 'dim))
                       ((eq xide-remote--port-state t)
                        (xide-p (format "● on  %s:%d · %d connected" xide-remote-host xide-remote-port
                                        (length xide-remote--phones))
                                'lime))
                       (t (xide-p (format "◌ %s" xide-remote--port-state) 'amber)))
                 (if (and (eq xide-remote--relay t) xide-remote-relay)
                     (xide-p "  its own process does not start: phones wait while Emacs is busy" 'amber)
                   ""))
        (insert "\n")
        (funcall row (funcall d "Phone opens  ")
                 (or url (xide-p (if (xide-remote--tailscale-program) "asking Tailscale..."
                                   (format "no Tailscale found: http://%s:%d" xide-remote-host xide-remote-port))
                                 'amber)))
        ;; what stands in the way on this machine
        (let ((days (and (plist-get ts :expires) (/ (- (plist-get ts :expires) (float-time)) 86400)))
              (bad (lambda (fmt &rest args) (funcall row "             " (xide-p (apply #'format fmt args) 'red)))))
          (cond
           ((and (plist-get ts :state) (not (equal (plist-get ts :state) "Running")))
            (funcall bad "Tailscale is not connected here (%s): tailscale up" (plist-get ts :state)))
           ((eq (plist-get ts :serves) 'no)
            (funcall bad "Tailscale does not pass the phone on to XIDE yet; once:  %s" serve))
           ((not (or xide-remote-url (plist-get ts :serves)))
            (funcall row "             " (funcall d (concat "on this machine once:  " serve)))))
          (when (and days (< days 14))
            (funcall bad "Tailscale's key of this machine expires in %d days: then no phone gets here" days)))
        (insert "\n")
        (let ((p xide-remote--pairing))
          (when (and p (> (plist-get p :expires) (float-time)))
            (let ((c (plist-get p :code)))
              (insert (funcall h "PAIR A PHONE") (funcall d (format "  (%s, closes in %d min)"
                                                                    (if (plist-get p :control) "can act" "read-only")
                                                                    (ceiling (- (plist-get p :expires) (float-time)) 60)))
                      "\n"
                      (if url "  1. Open the address above in Safari, or scan it:\n"
                        "  1. Open the address above in Safari\n"))
              (when-let* ((qr (and url (xide-remote--qr url)))) (insert "\n" qr "\n\n"))
              (insert "  2. Share → Add to Home Screen, then open XIDE from the home screen\n"
                      "  3. Type the code   "
                      (xide-p (concat (substring c 0 4) " " (substring c 4)) 'cyan :weight 'bold :height 1.6)
                      "\n\n"))))
        (insert (funcall h "DEVICES") "\n")
        (if (null xide-remote--devices)
            (insert (funcall d "  none yet: p pairs a phone\n"))
          (dolist (dv xide-remote--devices)
            (let ((id (plist-get dv :id)))
              (insert (format "  %-18s %-10s seen %s ago%s\n" (plist-get dv :name)
                              (if (plist-get dv :control) "can act" "read-only")
                              (xide-format-duration (- (float-time) (or (plist-get dv :seen) 0)))
                              (cond ((member (list id t) xide-remote--phones) (xide-p "  ● online" 'lime))
                                    ((assoc id xide-remote--phones) (xide-p "  ◌ asleep" 'dim))
                                    (t "")))))))
        (when xide-remote--notes
          (insert "\n" (funcall h "CONNECTIONS") (funcall d "  remote-connections.log has them all") "\n")
          (dolist (l (seq-take xide-remote--notes 5)) (insert (funcall d (concat "  " l)) "\n")))
        (insert "\n")
        (funcall row (concat (funcall h "NOTIFICATIONS") "  ")
                 (if xide-remote-ntfy-topic
                     (concat "ntfy topic " (xide-p xide-remote-ntfy-topic 'cyan)
                             (funcall d (format "  (%s)" xide-remote-ntfy-server)))
                   (funcall d "off: L makes a topic, then subscribe to it in the ntfy app")))
        (funcall row (concat (funcall h "STAY AWAKE") "     ")
                 (cond ((not xide-remote-inhibit-sleep) (funcall d "off: a phone cannot reach a computer that sleeps"))
                       (xide-remote--inhibit-failed
                        (xide-p "not allowed by the system: see README (Remote control)" 'red))
                       ((process-live-p xide-remote--inhibitor) (xide-p "holding" 'lime))
                       ((not (xide-remote--inhibit-command)) (funcall d "no systemd-inhibit / caffeinate"))
                       (t (funcall d "while agents work or a phone looks")))
                 (if (and xide-remote-inhibit-sleep (not (eq xide-remote-inhibit-sleep 'always)))
                     (funcall d (format ", and %d min after" xide-remote-awake-after))
                   ""))
        (insert "\n"
                (xide-hints-fill (1- (xide-ui-width)) "" "c" "Server on/off" "p" "Pair" "C-u p" "Pair read-only"
                                 "D" "Revoke" "L" "New topic" "B" "Test" "g" "Refresh" "q" "Close")
                "\n")
        (goto-char (min pt (point-max)))))))

(defun xide-remote-refresh ()
  "Ask Tailscale again how this machine is, and redraw the panel."
  (interactive)
  (unless xide-remote-url (xide-remote--ask-tailscale))
  (xide-remote--panel-refresh))

;;;###autoload
(defun xide-remote ()
  "Show the remote panel."
  (interactive)
  (let ((buf (get-buffer-create "*XIDE remote*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'xide-remote-panel-mode) (xide-remote-panel-mode)))
    (xide-remote-refresh)
    (if (fboundp 'xide-float-show)
        (select-window (xide-float-show buf "REMOTE"))
      (pop-to-buffer buf))
    ;; (now that it has a window to fill)
    (xide-remote--panel-refresh)))

(provide 'xide-remote)
;;; xide-remote.el ends here
