;;; xide-remote.el --- Control XIDE from a phone -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; A small web server inside Emacs, and a page made for a phone: what
;; needs you (approvals, questions, errors, missions), the fleet, each
;; agent's conversation, and a box to answer.  It listens on 127.0.0.1
;; only; reach it from the phone through Tailscale (`tailscale serve'
;; gives it HTTPS) or an SSH tunnel.
;;
;;   M-x xide-remote     the remote panel: start, pair a phone, devices
;;   C-c a R             the same
;;
;; Pairing: the panel shows a one-time code (10 minutes); type it on the
;; page and the phone gets its own token, stored on the phone; only its
;; hash is kept here.  A device can be read-only.  Every action from a
;; phone is written to remote.log and shown in the agent's console.
;;
;; While the server runs, XIDE keeps the machine from sleeping when an
;; agent works or waits for you (`xide-remote-inhibit-sleep'), and can
;; push a short notification through ntfy (`xide-remote-ntfy-topic') -
;; only "NAME needs you", never code or conversation.
;;
;; The protocol: JSON over HTTP, plus Server-Sent Events on /api/events
;; for live updates (a `state' event with the whole fleet, coalesced, and
;; a `ping' every `xide-remote-ping-interval' seconds, so that the page
;; knows its stream still works).  A phone that stops reading (asleep with
;; the page open) is dropped after `xide-remote-write-limit': Emacs never
;; waits for it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'xide-core)
(require 'xide-agent)
(require 'xide-provider)
(require 'xide-ui)
(require 'xide-mission)
(require 'xide-list)
(require 'xide-chat)
(require 'xide-map)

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

(defcustom xide-remote-start-with-xide 'paired
  "When the remote server starts with XIDE.
`paired' (the default): once a phone has been paired.  t: always.
nil: only from the remote panel (`xide-remote', then s)."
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
You are at the keyboard otherwise.  nil: always notify."
  :type '(choice (const nil) integer))

(defcustom xide-remote-inhibit-sleep t
  "Non-nil: while the remote server runs, keep the machine awake when an
agent works or waits for you.  Uses systemd-inhibit (Linux) or
caffeinate (macOS)."
  :type 'boolean)

(defcustom xide-remote-transcript-length 40
  "Messages of an agent's conversation the phone is sent."
  :type 'integer)

(defvar xide-remote-write-limit 2
  "Seconds a phone's connection may take to take what is sent to it.
Past it the connection is dropped: a phone that stopped reading (asleep,
out of reach) would otherwise hold Emacs, keys and all, until it reads.")

(defvar xide-remote-ping-interval 15
  "Seconds between the heartbeats of the phones' streams.
A page that hears nothing for 2.5 times as long opens a new stream.")

;;;; State

(defvar xide-remote--server nil "The listening process.")
(defvar xide-remote--streams nil "Open event streams (client processes).")
(defvar xide-remote--devices nil
  "Paired devices: plists (:id :name :hash :control :created :seen).")
(defvar xide-remote--pairing nil "The open pairing: (:code :control :expires :tries).")
(defvar xide-remote--timer nil "Pending broadcast.")
(defvar xide-remote--changed nil "Agent ids changed since the last broadcast.")
(defvar xide-remote--ping-timer nil)
(defvar xide-remote--inhibitor nil "The process keeping the machine awake.")
(defvar xide-remote--inhibit-failed nil)
(defvar xide-remote--last-status (make-hash-table :test #'equal)
  "Agent id -> status seen last, to notify on transitions.")
(defvar xide-remote--mission-needs (make-hash-table :test #'equal)
  "Planner id -> what its mission needed last.")
(defvar xide-remote--notified (make-hash-table :test #'equal)
  "Notification key -> time sent, against repeats.")
(defvar xide-remote--seen-dirty nil)
(defvar xide-remote--sending nil "Non-nil while the fleet goes to the phones' streams.")
(defvar xide-remote--answered (make-hash-table :test #'equal)
  "Answers to the phones' actions, by the id each phone gave the action:
(TIME . ANSWER).  An action sent again, its answer lost on the way, is
answered again but not done twice.")
(defvar xide-remote--rid nil
  "(PROC . KEY) while the action PROC asks for is done: KEY is its key in
`xide-remote--answered'.")

(defconst xide-remote--max-request (* 256 1024))
(defconst xide-remote--code-chars "ABCDEFGHJKMNPQRSTUVWXYZ23456789")

(defun xide-remote--dir ()
  "Directory of the page's files."
  (expand-file-name "../remote/" (file-name-directory
                                  (or (locate-library "xide-remote") load-file-name
                                      buffer-file-name))))

;;;; Devices

(defun xide-remote--devices-file () (xide-data-file "remote-devices.eld"))

(defun xide-remote--load-devices ()
  (setq xide-remote--devices (xide-read-sexp (xide-remote--devices-file))))

(defun xide-remote--save-devices ()
  (setq xide-remote--seen-dirty nil)
  (xide-write-sexp (xide-remote--devices-file) xide-remote--devices)
  (ignore-errors (set-file-modes (xide-remote--devices-file) #o600)))

(defun xide-remote--random-bytes (n)
  "N random bytes as a unibyte string."
  (or (ignore-errors
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally "/dev/urandom" nil 0 n)
          (and (= (buffer-size) n) (buffer-string))))
      ;; no /dev/urandom (Windows): hash what is unpredictable enough here
      (let ((s ""))
        (while (< (length s) n)
          (setq s (concat s (secure-hash 'sha256 (format "%s%s%s%s%s" (random) (float-time)
                                                         (emacs-pid) (garbage-collect) s)
                                         nil nil t))))
        (substring s 0 n))))

(defun xide-remote--random-hex (n)
  "N random bytes in hex."
  (mapconcat (lambda (b) (format "%02x" b)) (xide-remote--random-bytes n) ""))

(defun xide-remote--hash (token) (secure-hash 'sha256 token))

(defun xide-remote--device-of (token)
  "The device TOKEN belongs to, or nil."
  (and (stringp token) (> (length token) 20)
       (let ((h (xide-remote--hash token)))
         (seq-find (lambda (d) (equal (plist-get d :hash) h)) xide-remote--devices))))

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

(defun xide-remote--json (obj)
  "OBJ as a JSON string (plists with keyword keys, vectors as arrays)."
  (json-serialize obj :null-object :null :false-object :false))

(defun xide-remote--waiting (a)
  "What agent A waits for, as a plist, or :null."
  (let ((call (xide-agent-pending-call a)))
    (cond
     (call
      (let* ((in (plist-get call :input))
             (name (plist-get call :name))
             (clip (lambda (s n)
                     (let ((ls (split-string (or s "") "\n")))
                       (if (> (length ls) n)
                           (append (seq-take ls n) (list (format "… %d more lines" (- (length ls) n))))
                         ls)))))
        (list :kind "approval"
              :call (xide-remote--s (plist-get call :id))
              :tool name
              :verb (nth 1 (xide-chat--tool-style name))
              :target (xide-remote--s (if (equal name "tell_agent")
                                          (alist-get 'agent in)
                                        (or (xide-chat--tool-target call)
                                            (ignore-errors
                                              (xide-truncate (json-serialize (plist-get call :cc-input)) 400)))))
              :command (xide-remote--s (and (equal name "run_shell") (alist-get 'command in)))
              ;; the lead's message to an agent, sent in your name: all of it
              :message (xide-remote--s (and (equal name "tell_agent")
                                            (string-join (funcall clip (alist-get 'message in) 40) "\n")))
              :purpose (xide-remote--s (alist-get 'purpose in))
              :diff (vconcat
                     (pcase name
                       ("edit_file"
                        (append (mapcar (lambda (l) (concat "-" l)) (funcall clip (alist-get 'old_string in) 30))
                                (mapcar (lambda (l) (concat "+" l)) (funcall clip (alist-get 'new_string in) 60))))
                       ("write_file"
                        (mapcar (lambda (l) (concat "+" l)) (funcall clip (alist-get 'content in) 60))))))))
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
                                  :checks (if (xide-mission--checks (plist-get it :tier)) t :false)))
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
  "Agent A as a plist for the phone."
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
        :auto (if (xide-agent-auto-pipeline a) (xide-pipeline-format (xide-agent-auto-pipeline a)) :null)
        :status (xide-remote--s (xide-agent-status a))
        ;; at work, but waiting for the network to come back
        :offline (if (xide-agent-offline-p a) t :false)
        :detail (xide-remote--s (xide-agent-detail a))
        :task (xide-remote--s (ignore-errors (xide-agent-current-task a)))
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

(defun xide-remote--state (&optional changed)
  "The whole fleet; CHANGED: ids of agents whose conversation moved."
  (list :now (float-time)
        :version xide-version
        :ping xide-remote-ping-interval
        :projects (vconcat (mapcar (lambda (r) (list :root r :name (xide-remote--s (xide-project-name r))))
                                   (bound-and-true-p xide-projects)))
        :agents (vconcat (mapcar #'xide-remote--agent xide--agents))
        :modes (vconcat (mapcar (lambda (m) (list :id (symbol-name (car m)) :label (cdr m))) xide-modes))
        :efforts (vconcat (mapcar (lambda (e) (list :id (xide-remote--s (car e)) :label (cdr e))) xide-efforts))
        :providers (vconcat (mapcar #'xide-remote--provider
                                    (delete-dups (mapcar #'xide-agent-provider xide--agents))))
        :changed (vconcat changed)))

(defun xide-remote--transcript (a)
  "The last messages of agent A."
  (let ((msgs (last (xide-agent-messages a) xide-remote-transcript-length)) out)
    (dolist (m msgs)
      (pcase (plist-get m :role)
        ('user (push (list :role "user" :text (xide-remote--s (xide-truncate (plist-get m :text) 4000))) out))
        ('assistant
         (let ((tx (plist-get m :text)))
           (unless (string-empty-p (or tx ""))
             (push (list :role "assistant" :text (xide-remote--s (xide-truncate tx 8000))) out)))
         (dolist (c (plist-get m :calls))
           (push (list :role "tool"
                       :verb (xide-remote--s (nth 1 (xide-chat--tool-style (plist-get c :name))))
                       :text (xide-remote--s (xide-truncate (or (xide-chat--tool-target c) "") 300)))
                 out)))))
    (list :agent (xide-remote--agent a) :messages (vconcat (nreverse out)))))

;;;; HTTP

(defun xide-remote--reason (code)
  (pcase code (200 "OK") (400 "Bad Request") (401 "Unauthorized") (403 "Forbidden")
         (404 "Not Found") (409 "Conflict") (413 "Payload Too Large") (_ "Error")))

(defun xide-remote--write (proc &rest strings)
  "Send STRINGS to PROC, or drop PROC when it does not take them in time.
Emacs waits until a connection takes all it is sent, and a phone that
stops reading never does: `xide-remote-write-limit' ends the wait.
Non-nil when all was sent."
  (and (process-live-p proc)
       (or (condition-case nil
               (with-timeout (xide-remote-write-limit nil)
                 (dolist (s strings) (process-send-string proc s))
                 t)
             (error nil))
           (progn (delete-process proc) nil))))

(defun xide-remote--send (proc code type body &optional headers)
  "Answer PROC with CODE, content TYPE and BODY, then close."
  (when (process-live-p proc)
    (let ((b (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body)))
      (process-put proc :done t)
      (when (xide-remote--write
             proc (concat (format "HTTP/1.1 %d %s\r\n" code (xide-remote--reason code))
                          "Content-Type: " type "\r\n"
                          (format "Content-Length: %d\r\n" (length b))
                          "Cache-Control: no-store\r\nConnection: close\r\n"
                          "X-Content-Type-Options: nosniff\r\nReferrer-Policy: no-referrer\r\n"
                          (or headers "") "\r\n")
             b)
        (process-send-eof proc)))))

(defun xide-remote--send-json (proc code obj)
  (when (and (eq proc (car xide-remote--rid)) (= code 200))
    (let ((now (float-time)))
      ;; ten minutes are enough to send it again
      (maphash (lambda (k v) (when (> (- now (car v)) 600) (remhash k xide-remote--answered)))
               xide-remote--answered)
      (puthash (cdr xide-remote--rid) (cons now obj) xide-remote--answered)))
  (xide-remote--send proc code "application/json; charset=utf-8" (xide-remote--json obj)))

(defun xide-remote--error (proc code msg)
  (xide-remote--send-json proc code (list :error msg)))

(defun xide-remote--filter (proc chunk)
  "Collect a request on PROC; answer it once complete."
  (unless (process-get proc :done)
    (let ((buf (concat (or (process-get proc :in) "") chunk)))
      (process-put proc :in buf)
      (if (> (length buf) xide-remote--max-request)
          (xide-remote--error proc 413 "request too large")
        (when-let* ((hend (string-search "\r\n\r\n" buf)))
          (let* ((lines (split-string (substring buf 0 hend) "\r\n"))
                 (start (split-string (car lines) " "))
                 (headers (delq nil (mapcar (lambda (l)
                                              (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)" l)
                                                (cons (downcase (match-string 1 l)) (match-string 2 l))))
                                            (cdr lines))))
                 (len (string-to-number (or (cdr (assoc "content-length" headers)) "0")))
                 (body (substring buf (+ hend 4))))
            (when (>= (length body) len)
              (process-put proc :done t)
              (condition-case err
                  (xide-remote--handle proc (car start) (or (cadr start) "/") headers
                                       (decode-coding-string (substring body 0 len) 'utf-8))
                (user-error (process-put proc :done nil)
                            (xide-remote--error proc 400 (error-message-string err)))
                (error (process-put proc :done nil)
                       (message "XIDE remote: %s" (error-message-string err))
                       (xide-remote--error proc 500 (error-message-string err)))))))))))

(defun xide-remote--sentinel (proc _event)
  (unless (process-live-p proc)
    (setq xide-remote--streams (delq proc xide-remote--streams))))

(defun xide-remote--query (path)
  "PATH split into (PATH . ALIST of query parameters)."
  (let* ((i (string-search "?" path))
         (q (and i (substring path (1+ i)))))
    (cons (if i (substring path 0 i) path)
          (and q (mapcar (lambda (kv)
                           (let ((p (split-string kv "=")))
                             (cons (url-unhex-string (car p))
                                   (decode-coding-string
                                    (url-unhex-string (replace-regexp-in-string "\\+" " " (or (cadr p) "")))
                                    'utf-8))))
                         (split-string q "&" t))))))

(defun xide-remote--auth (headers query)
  "The device a request comes from, or nil."
  (let ((h (cdr (assoc "authorization" headers))))
    (xide-remote--device-of
     (or (and h (string-match "\\`Bearer +\\(.+\\)" h) (match-string 1 h))
         (cdr (assoc "t" query))))))

(defun xide-remote--body (body)
  "BODY parsed as a JSON object (alist)."
  (if (string-empty-p (string-trim body)) nil
    (condition-case nil (json-parse-string body :object-type 'alist :null-object nil :false-object nil)
      (error (user-error "Bad JSON")))))

(defun xide-remote--handle (proc method path headers body)
  "Answer request METHOD PATH on PROC."
  (pcase-let* ((`(,path . ,query) (xide-remote--query path))
               (dev (xide-remote--auth headers query)))
    (when dev
      (plist-put dev :seen (float-time))
      (setq xide-remote--seen-dirty t))
    (pcase (list method path)
      ((or `("GET" "/") `("GET" "/index.html")) (xide-remote--page proc))
      (`("GET" "/manifest.webmanifest")
       (xide-remote--send proc 200 "application/manifest+json"
                          (xide-remote--json
                           (list :name "XIDE" :short_name "XIDE" :start_url "./" :scope "./"
                                 :display "standalone"
                                 :background_color (xide-c 'gap) :theme_color (xide-c 'gap)
                                 :icons (vector (list :src "icon.png" :sizes "180x180" :type "image/png")
                                                (list :src "icon.svg" :sizes "any" :type "image/svg+xml"))))))
      (`("GET" "/icon.png")
       (xide-remote--send proc 200 "image/png"
                          (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally (expand-file-name "icon.png" (xide-remote--dir)))
                            (buffer-string))
                          "Cache-Control: max-age=86400\r\n"))
      (`("GET" "/sw.js")
       (xide-remote--send proc 200 "text/javascript; charset=utf-8"
                          (with-temp-buffer
                            (insert-file-contents (expand-file-name "sw.js" (xide-remote--dir)))
                            (buffer-string))))
      (`("GET" "/icon.svg")
       (xide-remote--send proc 200 "image/svg+xml" (xide-logo-svg (xide-logo-led) 64 t)))
      (`("POST" "/api/pair") (xide-remote--pair-request proc (xide-remote--body body)))
      (_
       (cond
        ((not (string-prefix-p "/api/" path)) (xide-remote--error proc 404 "not found"))
        ((not dev) (xide-remote--error proc 401 "not paired"))
        (t (xide-remote--api proc method path dev (xide-remote--body body))))))))

(defun xide-remote--page (proc)
  "Send the page, in the current palette."
  (let ((html (with-temp-buffer
                (insert-file-contents (expand-file-name "index.html" (xide-remote--dir)))
                (buffer-string)))
        (vars (mapconcat (lambda (k) (format "--%s:%s;" k (xide-c k)))
                         '(gap base bg float bg-hi edge fg dim faint blue cyan lime amber violet magenta red rose)
                         "")))
    (setq html (string-replace "/*PALETTE*/" vars html))
    (xide-remote--send proc 200 "text/html; charset=utf-8" html
                       (concat "Content-Security-Policy: default-src 'self'; script-src 'self' 'unsafe-inline'; "
                               "style-src 'self' 'unsafe-inline'; img-src 'self' data:; connect-src 'self'\r\n"))))

(defun xide-remote--pair-request (proc in)
  "Exchange a pairing code for a token."
  (let ((p xide-remote--pairing))
    (cond
     ((or (null p) (> (float-time) (plist-get p :expires)))
      (setq xide-remote--pairing nil)
      (xide-remote--error proc 403 "No pairing is open: run M-x xide-remote-pair in Emacs"))
     ((not (equal (xide-remote--norm-code (alist-get 'code in)) (plist-get p :code)))
      (if (>= (cl-incf (plist-get p :tries)) 5)
          (progn (setq xide-remote--pairing nil)
                 (xide-remote--panel-refresh)
                 (message "XIDE remote: pairing closed after 5 wrong codes")
                 (xide-remote--error proc 403 "Too many wrong codes: pair again in Emacs"))
        (xide-remote--error proc 403 "Wrong code")))
     (t
      (let* ((token (xide-remote--random-hex 32))
             (name (xide-truncate (string-trim (or (alist-get 'name in) "")) 40))
             (dev (list :id (xide-remote--random-hex 4)
                        :name (if (string-empty-p name) "phone" name)
                        :hash (xide-remote--hash token)
                        :control (plist-get p :control)
                        :created (float-time) :seen (float-time))))
        (setq xide-remote--pairing nil)
        (setq xide-remote--devices (append xide-remote--devices (list dev)))
        (xide-remote--save-devices)
        (xide-remote--log dev "paired" nil (if (plist-get dev :control) "control" "read-only"))
        (message "XIDE remote: %s paired" (plist-get dev :name))
        (xide-remote--panel-refresh)
        (xide-remote--send-json proc 200 (list :token token :name (plist-get dev :name)
                                               :control (if (plist-get dev :control) t :false))))))))

(defun xide-remote--api (proc method path dev in)
  "Answer an authenticated API request.
An action may carry `rid', an id the phone gives it: sent again with the
same id (its answer was lost on the way), it is answered, not done again."
  (let* ((parts (split-string path "/" t))   ; ("api" "agent" ID ACTION)
         (rid (alist-get 'rid in))
         (key (and (equal method "POST") (stringp rid) (<= 8 (length rid) 64)
                   (concat (plist-get dev :id) "/" rid)))
         (done (and key (gethash key xide-remote--answered)))
         (xide-remote--rid (and key (cons proc key))))
    (pcase (cons method (cdr parts))
      ((guard done)
       (xide-remote--send proc 200 "application/json; charset=utf-8" (xide-remote--json (cdr done))))
      (`("GET" "state")
       (xide-remote--send-json proc 200 (append (xide-remote--state)
                                                (list :device (list :name (plist-get dev :name)
                                                                    :control (if (plist-get dev :control) t :false))))))
      (`("GET" "events") (xide-remote--open-stream proc dev))
      (`("GET" "mission" ,id "merge")
       (let ((p (xide-agent-by-id id)))
         (if (not (and p (xide-agent-mission p)))
             (xide-remote--error proc 404 "no such mission")
           (let ((pv (xide-mission-merge-preview p)))
             (xide-remote--send-json
              proc 200 (list :text (xide-mission--merge-text pv)
                             :into (plist-get pv :into) :ig (plist-get pv :ig)
                             :ahead (plist-get pv :ahead) :ff (if (plist-get pv :ff) t :false)
                             :stat (plist-get pv :stat)
                             :old (plist-get pv :old) :tip (plist-get pv :tip)))))))
      (`("GET" "agent" ,id)
       (let ((a (xide-agent-by-id id)))
         (if a (xide-remote--send-json proc 200 (xide-remote--transcript a))
           (xide-remote--error proc 404 "no such agent"))))
      (`("GET" "map" ,id)
       (let ((a (xide-agent-by-id id)))
         (if (not a) (xide-remote--error proc 404 "no such agent")
           (xide-remote--send-json
            proc 200 (append (list :agent (xide-agent-name a))
                             (xide-arch-json (xide-agent-root a) (xide-map--activity a)
                                             (xide-agent-features a)))))))
      (`("POST" "map" ,id "draw")
       (let ((a (xide-agent-by-id id)))
         (cond
          ((not (plist-get dev :control)) (xide-remote--error proc 403 "This device is read-only"))
          ((not a) (xide-remote--error proc 404 "no such agent"))
          ((xide-arch-running-p (xide-agent-root a)) (xide-remote--error proc 409 "It is being drawn"))
          (t (xide-arch-generate (xide-agent-root a))
             (xide-remote--log dev "map draw" a (xide-agent-root a))
             (xide-remote--send-json proc 200 (list :ok t :text "Claude Code is reading the project"))))))
      (`("POST" ,(or "agent" "mission") ,id ,action)
       (let ((a (xide-agent-by-id id)))
         (cond
          ((not (plist-get dev :control))
           (xide-remote--error proc 403 "This device is read-only"))
          ((not a) (xide-remote--error proc 404 "no such agent"))
          ((equal (nth 1 parts) "mission")
           (xide-remote--mission-action proc dev a action in))
          (t (xide-remote--agent-action proc dev a action in)))))
      (_ (xide-remote--error proc 404 "not found")))))

(defun xide-remote--agent-action (proc dev a action in)
  "Do ACTION on agent A for device DEV."
  (let ((call (xide-agent-pending-call a))
        (text (string-trim (or (alist-get 'text in) ""))))
    (pcase action
      ((or "approve" "always" "deny")
       (cond
        ((not call) (xide-remote--error proc 409 "Nothing is waiting for approval any more"))
        ((not (equal (xide-remote--s (plist-get call :id)) (alist-get 'call in)))
         (xide-remote--error proc 409 "The request changed: look again"))
        (t
         (let ((what (xide-remote--s (or (xide-chat--tool-target call) (plist-get call :name)))))
           (xide-remote--log dev action a what)
           (xide-agent--emit a 'info (format "📱 %s from %s: %s"
                                             (pcase action ("deny" "Denied") ("always" "Always allowed")
                                                    (_ "Approved"))
                                             (plist-get dev :name) (xide-truncate what 80)))
           (if (equal action "deny")
               (xide-agent-deny a (unless (string-empty-p text) text))
             (xide-agent-approve a (equal action "always")))
           (xide-remote--send-json proc 200 (list :ok t))))))
      ("send"
       (if (string-empty-p text)
           (xide-remote--error proc 400 "Empty message")
         (xide-remote--log dev "send" a text)
         (xide-agent-send a text)
         (xide-remote--send-json proc 200 (list :ok t))))
      ("mode"
       (let ((mode (and (stringp (alist-get 'mode in)) (intern (alist-get 'mode in))))
             (call (xide-agent-pending-call a)))
         (if (not (assq mode xide-modes))
             (xide-remote--error proc 400 "No such mode")
           (xide-agent-set-mode a mode)
           (xide-remote--log dev "mode" a (symbol-name mode))
           (xide-agent--emit a 'info (format "📱 Mode -> %s from %s" mode (plist-get dev :name)))
           ;; what waits and the new mode lets through goes on now
           (let ((go (and call (eq (xide-agent-status a) 'waiting)
                          (xide-remote--mode-allows mode call))))
             (when go
               (xide-remote--log dev "approve" a "(mode)")
               (xide-agent-approve a))
             (xide-remote--send-json proc 200 (list :ok t :approved (if go t :false)))))))
      ("model"
       (let ((model (alist-get 'model in)))
         (if (not (and (stringp model)
                       (member model (xide-provider-models (xide-agent-provider a)))))
             (xide-remote--error proc 400 "No such model")
           (xide-agent-set-model a (xide-agent-provider a) model)
           (xide-remote--log dev "model" a model)
           (xide-agent--emit a 'info (format "📱 Model -> %s from %s" (xide-model-label model)
                                             (plist-get dev :name)))
           (xide-invalidate 'agents 'models)
           ;; the effort it keeps, as the new model takes it
           (xide-remote--send-json
            proc 200 (list :ok t :effort (xide-remote--s (xide-agent-effective-effort a)))))))
      ("effort"
       (let* ((name (alist-get 'effort in))
              (effort (and (stringp name) (not (string-empty-p name)) (intern name))))
         (if (not (or (null effort) (memq effort (xide-model-efforts (xide-agent-model a)))))
             (xide-remote--error proc 400 "This model has no such effort")
           (xide-agent-set-effort a effort)
           (xide-remote--log dev "effort" a (or name "default"))
           (xide-agent--emit a 'info (format "📱 Effort -> %s from %s" (or effort "default")
                                             (plist-get dev :name)))
           (xide-invalidate 'agents)
           (xide-remote--send-json proc 200 (list :ok t)))))
      ("stop"
       (xide-remote--log dev "stop" a nil)
       (xide-agent-stop a)
       (xide-remote--send-json proc 200 (list :ok t)))
      (_ (xide-remote--error proc 404 "unknown action")))))

(defun xide-remote--mode-allows (mode call)
  "Non-nil when an agent in MODE would run CALL without asking."
  (pcase mode
    ('yolo t)
    ((or 'auto 'smart) (eq (xide-agent--tool-kind (plist-get call :name)) 'write))
    (_ nil)))

(defun xide-remote--mission-action (proc dev planner action in)
  "Do mission ACTION on PLANNER for device DEV, with request body IN."
  (unless (xide-agent-mission planner) (user-error "Not a mission"))
  (let ((say (lambda (what)
               (xide-remote--log dev (concat "mission " action) planner what)
               (xide-agent--emit planner 'info (format "📱 mission %s from %s%s" action (plist-get dev :name)
                                                       (if what (concat ": " what) ""))))))
    (pcase action
      ("merge"
       (if (not (eq (xide-mission--get planner :status) 'done))
           (xide-remote--error proc 409 "Only a verified mission is merged from the phone")
         ;; merge what the phone was shown, nothing newer
         (let* ((pv (xide-mission-merge-preview planner (alist-get 'into in)))
                (pv (plist-put (plist-put pv :tip (alist-get 'tip in)) :old (alist-get 'old in))))
           (xide-mission--merge-do planner pv)
           (funcall say (format "%s into %s" (plist-get pv :ig) (plist-get pv :into)))
           (xide-remote--send-json proc 200 (list :ok t :text (format "Merged into %s" (plist-get pv :into)))))))
      ("ok"
       ;; a blocked or failed item, taken as it is
       (let* ((id (xide-remote--s (alist-get 'item in)))
              (skip (eq (alist-get 'skip in) t))
              (st (xide-mission--item-ok planner id skip)))
         (funcall say (format "item %s%s" id (if skip " (no checks)" "")))
         (xide-remote--send-json proc 200 (list :ok t :text (if (eq st 'checking)
                                                                (format "Item %s: checking, then merging" id)
                                                              (format "Item %s: merging" id))))))
      ("continue"
       (let* ((goal (string-trim (or (alist-get 'goal in) "")))
              (next (if (string-empty-p goal) (user-error "Write what to do next")
                      (xide-mission-continue-with planner goal))))
         (funcall say goal)
         (xide-remote--send-json proc 200 (list :ok t :id (xide-agent-id next)
                                                :text (format "Mission %s started" (xide-mission--get next :name))))))
      (_
       (let ((fn (pcase action
                   ("build" #'xide-mission-build)
                   ("resume" #'xide-mission-resume)
                   ("replan" #'xide-mission-replan)
                   ("verify" #'xide-mission-verify))))
         (if (not fn) (xide-remote--error proc 404 "unknown action")
           (funcall say nil)
           (funcall fn planner)
           (xide-remote--send-json proc 200 (list :ok t))))))))

(defun xide-remote--log (dev action agent detail)
  "Append a line to remote.log."
  (let ((line (format "%s  %-10s %-14s %s %s\n" (format-time-string "%F %T")
                      (xide-truncate (plist-get dev :name) 10) action
                      (if agent (xide-agent-name agent) "-")
                      (replace-regexp-in-string "\n" "⏎" (or detail "")))))
    (ignore-errors
      (write-region line nil (xide-data-file "remote.log") t 'silent))))

;;;; Live updates

(defun xide-remote--event-string (event data)
  (encode-coding-string (format "event: %s\ndata: %s\n\n" event data) 'utf-8))

(defun xide-remote--open-stream (proc dev)
  "Turn PROC into an event stream for DEV."
  (process-put proc :device dev)
  (when (xide-remote--write
         proc (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-store\r\n"
                      "Connection: keep-alive\r\nX-Accel-Buffering: no\r\n\r\nretry: 3000\n\n")
         (xide-remote--event-string "state" (xide-remote--json (xide-remote--state))))
    (push proc xide-remote--streams)
    (xide-remote--panel-refresh)))

(defun xide-remote--to-streams (msg)
  "Send MSG to every open stream; drop those that do not take it.
Not twice at once: waiting for a slow phone runs timers, and so this."
  (unless xide-remote--sending
    (let ((xide-remote--sending t))
      (dolist (p (copy-sequence xide-remote--streams))
        (if (memq (process-get p :device) xide-remote--devices)
            (xide-remote--write p msg)
          ;; a revoked device loses its stream
          (delete-process p)))
      (setq xide-remote--streams (seq-filter #'process-live-p xide-remote--streams))
      t)))

(defun xide-remote--broadcast ()
  "Send the fleet to every open stream."
  (setq xide-remote--timer nil)
  (let ((sent xide-remote--changed))
    (cond
     ((null xide-remote--streams) (setq xide-remote--changed nil))
     ((xide-remote--to-streams
       (xide-remote--event-string
        "state" (xide-remote--json (xide-remote--state (delete-dups (copy-sequence sent))))))
      ;; what changed while it went out goes with the next one
      (setq xide-remote--changed (butlast xide-remote--changed (length sent))))
     ;; the streams are busy with the last one: this one goes after it
     (t (xide-remote--schedule 0.5)))))

(defun xide-remote--ping ()
  "Tell the phones the server is there: a page that hears nothing takes a
new stream.  Save the devices when they were seen."
  (xide-remote--to-streams (xide-remote--event-string "ping" (format "{\"now\":%.3f}" (float-time))))
  (when xide-remote--seen-dirty (xide-remote--save-devices)))

(defun xide-remote--schedule (delay)
  (unless xide-remote--timer
    (setq xide-remote--timer (run-with-timer delay nil #'xide-remote--broadcast))))

(defun xide-remote--arch-changed (root)
  "Phones showing the diagram of ROOT's repository get it again."
  (let ((key (xide-arch--key root)))
    (dolist (a xide--agents)
      (when (equal (xide-arch--key (xide-agent-root a)) key)
        (push (xide-agent-id a) xide-remote--changed)))
    (xide-remote--schedule 0.3)))

(defun xide-remote--on-event (agent event &rest args)
  "Follow AGENT's EVENT: refresh phones, notify, keep the machine awake."
  (when (process-live-p xide-remote--server)
    (push (xide-agent-id agent) xide-remote--changed)
    (xide-remote--schedule (if (memq event '(text thinking)) 1.0 0.3))
    (when (memq event '(status destroyed unloaded pipeline))
      (xide-remote--update-inhibit)
      (when (eq event 'status) (xide-remote--status-changed agent (car args)))
      (xide-remote--missions-changed))))

;;;; Notifications

(defun xide-remote--away-p ()
  (or (null xide-remote-notify-away)
      (let ((idle (current-idle-time)))
        (and idle (>= (float-time idle) xide-remote-notify-away)))))

(defun xide-remote--status-changed (agent status)
  "Notify AGENT's move to STATUS when it is news."
  (let* ((id (xide-agent-id agent))
         (old (gethash id xide-remote--last-status)))
    (puthash id status xide-remote--last-status)
    (unless (eq old status)
      (let ((name (xide-agent-name agent))
            (top (not (xide-agent-parent-agent agent))))
        (pcase status
          ('waiting
           (if (xide-agent-pending-call agent)
               (xide-remote--notify 'approval agent (format "%s needs approval" name) 4)
             (xide-remote--notify 'question agent (format "%s is waiting for you" name) 4)))
          ('error (xide-remote--notify 'error agent (format "%s stopped with an error" name) 4))
          ('done
           (let ((took (- (float-time) (or (xide-agent-turn-start agent) (float-time)))))
             (when (and top (not (xide-agent-mission agent))
                        (>= took xide-remote-notify-done-after))
               (xide-remote--notify 'done agent (format "%s finished (%s)" name
                                                        (xide-format-duration took))
                                    3)))))))))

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
                                 4)))))))

(defun xide-remote--click-url (agent)
  (when-let* ((base (xide-remote--public-url)))
    (concat (string-remove-suffix "/" base) "/#agent=" (xide-agent-id agent))))

(defun xide-remote--notify (kind agent text priority)
  "Push TEXT about AGENT to the phone, if KIND is wanted and you are away."
  (let ((key (format "%s/%s" (xide-agent-id agent) kind)))
    (when (and xide-remote-ntfy-topic (memq kind xide-remote-notify)
               (xide-remote--away-p)
               (> (- (float-time) (gethash key xide-remote--notified 0)) 20))
      (puthash key (float-time) xide-remote--notified)
      (xide-remote-ntfy text (format "XIDE · %s" (or (xide-project-name (xide-agent-home agent)) ""))
                        priority (xide-remote--click-url agent)
                        (pcase kind ('error "x") ('done "white_check_mark") (_ "bell"))))))

(defun xide-remote-ntfy (text &optional title priority click tag)
  "Publish TEXT to `xide-remote-ntfy-topic'."
  (when xide-remote-ntfy-topic
    (let ((url-request-method "POST")
          (url-request-extra-headers '(("Content-Type" . "application/json")))
          (url-request-data
           (encode-coding-string
            (xide-remote--json
             (append (list :topic xide-remote-ntfy-topic :message text
                           :title (or title "XIDE") :priority (or priority 3))
                     (and tag (list :tags (vector tag)))
                     (and click (list :click click))))
            'utf-8)))
      (ignore-errors
        (url-retrieve xide-remote-ntfy-server
                      (lambda (status)
                        (when (plist-get status :error)
                          (message "XIDE remote: ntfy failed: %s" (plist-get status :error)))
                        (kill-buffer (current-buffer)))
                      nil t t)))))

;;;; Keeping the machine awake

(defun xide-remote--inhibit-command ()
  (cond ((executable-find "systemd-inhibit")
         '("systemd-inhibit" "--what=sleep:idle" "--who=XIDE" "--why=Agents are working"
           "--mode=block" "sleep" "infinity"))
        ((executable-find "caffeinate") '("caffeinate" "-i"))))

(defun xide-remote--update-inhibit ()
  "Hold the machine awake while an agent works or waits."
  (let ((busy (and xide-remote-inhibit-sleep (process-live-p xide-remote--server)
                   (seq-some (lambda (a) (memq (xide-agent-status a) '(working waiting))) xide--agents))))
    (cond
     ((and busy (not (process-live-p xide-remote--inhibitor)) (not xide-remote--inhibit-failed))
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
     ((and (not busy) (process-live-p xide-remote--inhibitor))
      (delete-process xide-remote--inhibitor)
      (setq xide-remote--inhibitor nil)))))

;;;; Commands

(defun xide-remote--public-url ()
  "Where the phone reaches the server."
  (or xide-remote-url
      (when-let* ((ts (executable-find "tailscale")))
        (with-temp-buffer
          (when (eq 0 (ignore-errors (call-process ts nil t nil "status" "--json")))
            (goto-char (point-min))
            (when-let* ((self (alist-get 'Self (ignore-errors (json-parse-buffer :object-type 'alist))))
                        (dns (alist-get 'DNSName self)))
              (and (stringp dns) (not (string-empty-p dns))
                   (concat "https://" (string-remove-suffix "." dns)))))))))

(defun xide-remote-running-p () (process-live-p xide-remote--server))

;;;###autoload
(defun xide-remote-start ()
  "Start the remote server."
  (interactive)
  (unless (xide-remote-running-p)
    ;; started on its own (a daemon with no frame): bring the projects back
    (when (and (null xide-projects) (fboundp 'xide--restore-session))
      (condition-case err (xide--restore-session)
        (error (message "XIDE remote: projects not restored: %s" (error-message-string err)))))
    (xide-remote--load-devices)
    (setq xide-remote--server
          (make-network-process :name "xide-remote" :server t
                                :host xide-remote-host :service xide-remote-port
                                :family 'ipv4 :coding 'binary :noquery t
                                :filter #'xide-remote--filter
                                :sentinel #'xide-remote--sentinel))
    (add-hook 'xide-agent-event-functions #'xide-remote--on-event)
    (add-hook 'xide-arch-changed-functions #'xide-remote--arch-changed)
    (dolist (a xide--agents) (puthash (xide-agent-id a) (xide-agent-status a) xide-remote--last-status))
    (dolist (a xide--agents)
      (when (xide-agent-mission a)
        (puthash (xide-agent-id a) (ignore-errors (car (xide-list--mission-needs-you a)))
                 xide-remote--mission-needs)))
    (setq xide-remote--inhibit-failed nil)
    (xide-remote--update-inhibit)
    (setq xide-remote--ping-timer (run-with-timer xide-remote-ping-interval xide-remote-ping-interval
                                                  #'xide-remote--ping))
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
  (when (timerp xide-remote--ping-timer) (cancel-timer xide-remote--ping-timer))
  (when (timerp xide-remote--timer) (cancel-timer xide-remote--timer))
  (setq xide-remote--ping-timer nil xide-remote--timer nil)
  (mapc #'delete-process xide-remote--streams)
  (setq xide-remote--streams nil)
  (when (process-live-p xide-remote--server) (delete-process xide-remote--server))
  (setq xide-remote--server nil)
  (remove-hook 'xide-agent-event-functions #'xide-remote--on-event)
  (remove-hook 'xide-arch-changed-functions #'xide-remote--arch-changed)
  (xide-remote--update-inhibit)
  (when xide-remote--seen-dirty (xide-remote--save-devices))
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
   (list (let ((choices (mapcar (lambda (d) (cons (format "%s (%s)" (plist-get d :name) (plist-get d :id))
                                                  (plist-get d :id)))
                                xide-remote--devices)))
           (unless choices (user-error "No paired devices"))
           (cdr (assoc (completing-read "Revoke device: " choices nil t) choices)))))
  (let ((d (seq-find (lambda (d) (equal (plist-get d :id) id)) xide-remote--devices)))
    (setq xide-remote--devices (delq d xide-remote--devices))
    (xide-remote--save-devices)
    (dolist (p xide-remote--streams)
      (when (eq (process-get p :device) d) (delete-process p)))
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
    ;; not s, n or t: those are C-c a keys for agents
    (define-key m (kbd "c") #'xide-remote-toggle)
    (define-key m (kbd "p") #'xide-remote-pair)
    (define-key m (kbd "d") #'xide-remote-revoke)
    (define-key m (kbd "L") #'xide-remote-new-topic)
    (define-key m (kbd "B") #'xide-remote-test-notification)
    (define-key m (kbd "g") #'xide-remote--panel-refresh)
    m))

(define-derived-mode xide-remote-panel-mode special-mode "XIDE-Remote"
  "The remote panel: server, pairing and devices."
  (setq-local truncate-lines t))

(defun xide-remote-toggle ()
  "Start or stop the server."
  (interactive)
  (if (xide-remote-running-p) (xide-remote-stop) (xide-remote-start)))

(defun xide-remote--qr (url)
  "URL as a QR code to insert, or nil without qrencode."
  (when-let* ((qr (executable-find "qrencode")))
    (if (and (display-images-p) (image-type-available-p 'svg))
        (with-temp-buffer
          (when (eq 0 (call-process qr nil t nil "-t" "SVG" "-m" "2" "-s" "6" "-o" "-" url))
            (propertize " " 'display (create-image (buffer-string) 'svg t))))
      (with-temp-buffer
        (when (eq 0 (call-process qr nil t nil "-t" "UTF8" "-m" "2" url))
          (buffer-string))))))

(defun xide-remote--panel-refresh ()
  "Redraw the remote panel, if it is shown."
  (interactive)
  (when-let* ((buf (get-buffer "*XIDE remote*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t) (pt (point))
            (url (xide-remote--public-url))
            (h (lambda (s) (xide-p s 'amber :weight 'bold)))
            (d (lambda (s) (xide-p s 'dim))))
        (erase-buffer)
        (insert (funcall h "XIDE REMOTE") "  "
                (if (xide-remote-running-p)
                    (xide-p (format "● on  127.0.0.1:%d · %d connected" xide-remote-port
                                    (length xide-remote--streams))
                            'lime)
                  (xide-p "○ off" 'dim))
                "\n\n")
        (insert (funcall d "Phone opens  ")
                (or url (xide-p (format "no Tailscale found: http://%s:%d" xide-remote-host xide-remote-port)
                                'red))
                "\n")
        (unless xide-remote-url
          (insert (funcall d (concat "             on this machine once:  tailscale serve --bg "
                                     (number-to-string xide-remote-port) "\n"))))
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
            (insert (format "  %-18s %-10s seen %s ago%s\n" (plist-get dv :name)
                            (if (plist-get dv :control) "can act" "read-only")
                            (xide-format-duration (- (float-time) (or (plist-get dv :seen) 0)))
                            (if (seq-find (lambda (p) (eq (process-get p :device) dv)) xide-remote--streams)
                                (xide-p "  ● online" 'lime) "")))))
        (insert "\n" (funcall h "NOTIFICATIONS") "  "
                (if xide-remote-ntfy-topic
                    (concat "ntfy topic " (xide-p xide-remote-ntfy-topic 'cyan)
                            (funcall d (format "  (%s)" xide-remote-ntfy-server)))
                  (funcall d "off: L makes a topic, then subscribe to it in the ntfy app"))
                "\n")
        (insert (funcall h "STAY AWAKE") "     "
                (cond ((not xide-remote-inhibit-sleep) (funcall d "off"))
                      (xide-remote--inhibit-failed
                       (xide-p "not allowed by the system: see README (Remote control)" 'red))
                      ((process-live-p xide-remote--inhibitor) (xide-p "holding: agents at work" 'lime))
                      ((xide-remote--inhibit-command) (funcall d "while agents work"))
                      (t (funcall d "no systemd-inhibit / caffeinate")))
                "\n\n"
                (funcall d "c server on/off   p pair   C-u p pair read-only   d revoke   L new topic   B test   g refresh   q close")
                "\n")
        (goto-char (min pt (point-max)))))))

;;;###autoload
(defun xide-remote ()
  "Show the remote panel."
  (interactive)
  (let ((buf (get-buffer-create "*XIDE remote*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'xide-remote-panel-mode) (xide-remote-panel-mode)))
    (xide-remote--panel-refresh)
    (if (fboundp 'xide-float-show)
        (select-window (xide-float-show buf "REMOTE"))
      (pop-to-buffer buf))))

(provide 'xide-remote)
;;; xide-remote.el ends here
