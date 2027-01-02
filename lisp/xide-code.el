;;; xide-code.el --- Agents ask the language server of your Emacs  -*- lexical-binding: t; -*-

;;; Commentary:
;; Where you work on a project with a language server (eglot, or
;; lsp-mode), it knows where each symbol is defined, what uses it, and
;; what is wrong in a file.  The project's agents can ask it, with three
;; tools:
;;
;;   definition    where a symbol is defined, and the code there
;;   references    every place that uses it
;;   diagnostics   the errors and warnings in the files that the agent has
;;                 edited, or in a file that it names
;;
;; They only look, so they never ask you.  XIDE starts no server for them:
;; where none runs, the agents hear of no such tools, and it costs nothing.
;;
;; Emacs never waits for an answer: the server is asked in the background,
;; and a long answer is gone through a few milliseconds at a time.  A file
;; that no buffer has open is shown to the server for that moment, without
;; making a buffer.
;;
;; An agent in a worktree of its own asks the server of the project's own
;; folder.  It hears that, and gets the lines as they are in its worktree.
;; What it has changed there the server does not see: it has no
;; `diagnostics', unless a server runs in that worktree, too.
;;
;; `xide-agents-use-language-server' turns this off.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'xide-core)
(require 'xide-agent)

(defvar eglot--servers-by-project)
(defvar eglot--recent-changes)
(defvar eglot--track-changes)
(defvar flymake-mode)
(defvar flymake-list-only-diagnostics)
(defvar major-mode-remap-alist)
(declare-function jsonrpc-running-p "jsonrpc")
(declare-function jsonrpc-async-request "jsonrpc")
(declare-function jsonrpc-notify "jsonrpc")
(declare-function jsonrpc--next-request-id "jsonrpc")
(declare-function eglot--capabilities "eglot")
(declare-function eglot--server-info "eglot")
(declare-function eglot--managed-buffers "eglot")
(declare-function eglot--project "eglot")
(declare-function eglot--major-modes "eglot")
(declare-function eglot--languages "eglot")
(declare-function eglot--language-id "eglot")
(declare-function eglot--lookup-mode "eglot")
(declare-function eglot--path-to-uri "eglot")
(declare-function eglot-path-to-uri "eglot")
(declare-function eglot--signal-textDocument/didChange "eglot")
(declare-function eglot--track-changes-fetch "eglot")
(declare-function eglot-handle-notification "eglot")
(declare-function project-root "project")
(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-data "flymake")
(declare-function flymake-diagnostic-text "flymake")
(declare-function flymake-diagnostic-type "flymake")
(declare-function flymake-diagnostic-beg "flymake")
(declare-function major-mode-remap "files")

(defvar lsp--session)
(defvar lsp--cur-workspace)
(defvar lsp--delayed-requests)
(defvar lsp-language-id-configuration)
(declare-function lsp-session-folder->servers "lsp-mode")
(declare-function lsp--workspace-status "lsp-mode")
(declare-function lsp--workspace-proc "lsp-mode")
(declare-function lsp--workspace-buffers "lsp-mode")
(declare-function lsp--workspace-client "lsp-mode")
(declare-function lsp--workspace-diagnostics "lsp-mode")
(declare-function lsp--workspace-work-done-tokens "lsp-mode")
(declare-function lsp--workspace-server-capabilities "lsp-mode")
(declare-function lsp--workspace-registered-server-capabilities "lsp-mode")
(declare-function lsp--registered-capability-method "lsp-mode")
(declare-function lsp--client-server-id "lsp-mode")
(declare-function lsp--client-major-modes "lsp-mode")
(declare-function lsp--client-activation-fn "lsp-mode")
(declare-function lsp--path-to-uri "lsp-mode")
(declare-function lsp--flush-delayed-changes "lsp-mode")
(declare-function lsp-request-async "lsp-mode")
(declare-function lsp-cancel-request-by-token "lsp-mode")
(declare-function lsp-notify "lsp-mode")

(defconst xide-code-wait 10
  "Seconds to wait for a language server to answer an agent.")

(defconst xide-code-most-lines 200
  "As many places as an agent gets to see of one symbol.")

(defconst xide-code-most-files 40
  "As many files as are read to show the places in them.")

(defconst xide-code-most-bytes 1000000
  "A file that is bigger is not read for an agent.")

(defconst xide-code-most-sent 300000
  "A file that is bigger, and that no buffer has open, is not sent to a server.
Emacs stands still for 20 ms with each 64 kB that it sends.")

(defconst xide-code-most-unread 16000
  "As many bytes as a server is sent before it has to show that it listens.")

;;;; One call of an agent

(defvar xide-code--call nil
  "The call of an agent that is being answered: (END UNDO RETRIES).
END gets the answer; UNDO are functions that run once it is there;
RETRIES counts how often a server had to be asked once more.")

(defun xide-code--answer (text)
  "TEXT is what the agent gets."
  (funcall (car xide-code--call) (string-trim-right text) nil))

(defun xide-code--later (fn)
  "FN, for something that comes later in the same call.
What fails in it is the answer: no agent waits for ever."
  (let ((call xide-code--call))
    (lambda (&rest args)
      (when (car call)
        (let ((xide-code--call call))
          (condition-case err (apply fn args)
            (error (when (car call) (funcall (car call) (error-message-string err) t)))))))))

(defun xide-code--each (items fn then)
  "Call FN with each of ITEMS, then THEN with what it returned, in order.
Emacs is free for you again every few milliseconds."
  (let (got step)
    (setq step (xide-code--later
                (lambda ()
                  (let ((end (+ (float-time) 0.006)))
                    (while (and items (< (float-time) end)) (push (funcall fn (pop items)) got))
                    (if items (run-at-time 0 nil step) (funcall then (nreverse got)))))))
    (funcall step)))

(defun xide-code--until (pred then)
  "Call THEN once PRED says so, which gets the seconds that have passed."
  (let ((start (float-time)) look)
    (setq look (xide-code--later
                (lambda () (if (funcall pred (- (float-time) start)) (funcall then) (run-at-time 0.05 nil look)))))
    (funcall look)))

;;;; The servers

(cl-defstruct (xide-code--server (:constructor xide-code--server (kind conn root)) (:copier nil))
  "A language server that runs in this Emacs."
  kind                                  ; `eglot' or `lsp' (lsp-mode)
  conn                                  ; what stands for it there
  root)                                 ; the folder of its project

(defun xide-code--all ()
  "The language servers that run in this Emacs and are ready."
  (let (all)
    (when (and (featurep 'eglot) (hash-table-p (bound-and-true-p eglot--servers-by-project)))
      (maphash (lambda (project conns)
                 (dolist (conn conns)
                   (when (ignore-errors (and (jsonrpc-running-p conn) (eglot--capabilities conn)))
                     (push (xide-code--server 'eglot conn (project-root project)) all))))
               eglot--servers-by-project))
    (when (and (featurep 'lsp-mode) (bound-and-true-p lsp--session))
      (maphash (lambda (folder conns)
                 (dolist (conn conns)
                   (when (and (eq (lsp--workspace-status conn) 'initialized) (process-live-p (lsp--workspace-proc conn)))
                     (push (xide-code--server 'lsp conn folder) all))))
               (lsp-session-folder->servers lsp--session)))
    ;; one on another machine sees other files
    (seq-remove (lambda (s) (file-remote-p (xide-code--server-root s))) (nreverse all))))

(defun xide-code--servers (agent)
  "The language servers that know AGENT's code: (AWAY SERVER...), or nil.
AWAY is nil when they look at the agent's own folder.  Else it is the
project's own, which they look at, and the agent has a worktree of it."
  (when-let* ((all (xide-code--all)))
    (let* ((root (xide-agent-root agent)) (home (xide-agent-home agent))
           (near (lambda (dir)
                   (let ((top (file-exists-p (expand-file-name ".git" dir))))
                     (seq-uniq (seq-filter (lambda (s)
                                             (let ((its (xide-code--server-root s)))
                                               (or (xide--in-dir-p its dir)
                                                   ;; a folder in the server's project, but no checkout of its own
                                                   (and (not top) (xide--in-dir-p dir its)))))
                                           all)
                               (lambda (a b) (eq (xide-code--server-conn a) (xide-code--server-conn b))))))))
      (or (when-let* ((here (funcall near root))) (cons nil here))
          (when (and home (not (xide--same-dir-p root home)))
            (when-let* ((there (funcall near home))) (cons home there)))))))

(defun xide-code--lsp-p (server) (eq (xide-code--server-kind server) 'lsp))

(defun xide-code--get (obj &rest path)
  "What is in OBJ, a JSON object, at PATH, a list of keywords."
  (dolist (key path obj)
    (setq obj (cond ((hash-table-p obj) (gethash (substring (symbol-name key) 1) obj))
                    ((listp obj) (plist-get obj key))))))

(defun xide-code--able (server key &optional method)
  "What SERVER says that it can do under KEY, a keyword.
It may also have said later that it can do METHOD."
  (let* ((conn (xide-code--server-conn server)) (lsp (xide-code--lsp-p server))
         (v (xide-code--get (if lsp (lsp--workspace-server-capabilities conn) (eglot--capabilities conn)) key)))
    (or (and (not (eq v :json-false)) v)
        (and lsp method
             (seq-some (lambda (r) (equal (lsp--registered-capability-method r) method))
                       (lsp--workspace-registered-server-capabilities conn))))))

(defun xide-code--name (server)
  "The program that SERVER is, or nil when it has not said so."
  (let ((conn (xide-code--server-conn server)))
    (if (xide-code--lsp-p server) (symbol-name (lsp--client-server-id (lsp--workspace-client conn)))
      (ignore-errors (xide-code--get (eglot--server-info conn) :name)))))

(defun xide-code--buffer (server file)
  "The buffer of FILE that SERVER has open, or nil."
  (when-let* ((b (find-buffer-visiting file))) (and (memq b (xide-code--buffers server)) b)))

(defun xide-code--buffers (server)
  "The buffers whose files SERVER has open."
  (let ((conn (xide-code--server-conn server)))
    (seq-filter #'buffer-live-p (if (xide-code--lsp-p server) (lsp--workspace-buffers conn) (eglot--managed-buffers conn)))))

(defun xide-code--mode (file)
  "The major mode that FILE would be in, by its name."
  (let* ((case-fold-search nil) (mode (assoc-default file auto-mode-alist #'string-match)))
    (when (consp mode) (setq mode (car mode)))
    (cond ((not (and mode (symbolp mode))) nil)
          ((fboundp 'major-mode-remap) (major-mode-remap mode))
          (t (alist-get mode (bound-and-true-p major-mode-remap-alist) mode)))))

(defun xide-code--id (server mode file)
  "How SERVER calls the language of FILE, which is in MODE.
nil when it has no business with that."
  (let ((conn (xide-code--server-conn server)))
    (cond
     ((xide-code--lsp-p server)
      (let ((client (lsp--workspace-client conn)))
        (when (if-let* ((own (lsp--client-activation-fn client)))
                  ;; it looks at the buffer, too
                  (with-temp-buffer (let ((buffer-file-name file) (major-mode mode)) (ignore-errors (funcall own file mode))))
                (memq mode (lsp--client-major-modes client)))
          (cdr (seq-find (lambda (it) (if (stringp (car it)) (string-match-p (car it) file) (eq (car it) mode)))
                         lsp-language-id-configuration)))))
     ((fboundp 'eglot--languages)
      (cl-loop for (m . id) in (eglot--languages conn) when (provided-mode-derived-p mode m) return id))
     ;; Emacs 29 has one id for all that a server does
     ((seq-some (lambda (m) (provided-mode-derived-p mode m)) (eglot--major-modes conn))
      (or (ignore-errors (nth 1 (eglot--lookup-mode mode))) (eglot--language-id conn))))))

(defun xide-code--language (server file)
  "How SERVER calls the language of FILE; nil when it has no business with it."
  (let* ((ext (file-name-extension file))
         ;; (a file like it may be in a mode of your choice)
         (like (and ext (seq-find (lambda (b) (equal (file-name-extension (or (buffer-file-name b) "")) ext))
                                  (xide-code--buffers server))))
         (mode (if like (buffer-local-value 'major-mode like) (xide-code--mode file))))
    (and mode (xide-code--id server mode file))))

(defun xide-code--languages (server)
  "The languages that SERVER knows, as it calls them."
  (let ((conn (xide-code--server-conn server)))
    (cond ((xide-code--lsp-p server)
           (seq-uniq (delq nil (mapcar (lambda (b) (xide-code--language server (buffer-file-name b))) (xide-code--buffers server)))))
          ((fboundp 'eglot--languages) (seq-uniq (mapcar #'cdr (eglot--languages conn))))
          (t (list (eglot--language-id conn))))))

(defun xide-code--said (servers)
  "SERVERS in words: which programs they are, and what they know."
  (mapconcat (lambda (s)
               (let ((name (xide-code--name s)) (langs (string-join (xide-code--languages s) ", ")))
                 (if (member name (list nil langs)) langs (format "%s (%s)" name langs))))
             servers "; "))

;;;; Asking them

(defvar xide-code--muted nil
  "Servers whose log is off while an answer is on its way: (CONN COUNT SIZE).")

(defun xide-code--mute (conn on)
  "Keep the log of CONN, one of eglot's, off while an answer is to come.
ON says that one more is, else it is there.  Emacs 29 takes 150 ms to
write 1000 places down in its log: you would feel it."
  (when (< emacs-major-version 30)
    (let ((it (assq conn xide-code--muted)) (size '-events-buffer-scrollback-size))
      (cond ((and on it) (cl-incf (nth 1 it)))
            (on (push (list conn 1 (slot-value conn size)) xide-code--muted)
                (setf (slot-value conn size) 0))
            ((and it (<= (cl-decf (nth 1 it)) 0))
             (setf (slot-value conn size) (nth 2 it))
             (setq xide-code--muted (delq it xide-code--muted)))))))

(defvar xide-code--unread (make-hash-table :test #'eq :weakness 'key)
  "Server -> how many bytes it has been sent since it last answered.")

(defun xide-code--ask (server method params then)
  "Send SERVER the request METHOD with PARAMS; call THEN when it has answered.
THEN gets the result; or nil, what went wrong, and whether that is that
there was no answer."
  (let* ((conn (xide-code--server-conn server)) (lsp (xide-code--lsp-p server)) (then (xide-code--later then)) timer over id
         (call xide-code--call)
         (end (lambda (result &optional wrong late)
                (unless over
                  (setq over t)
                  (when timer (cancel-timer timer))
                  (unless lsp (xide-code--mute conn nil))
                  (unless late (puthash conn 0 xide-code--unread))
                  (funcall then result wrong late))))
         (wrong (lambda (e)
                  (if (or over (not (memql (xide-code--get e :code) '(-32801 -32802))) (> (cl-incf (nth 2 call)) 5))
                      (funcall end nil (or (xide-code--get e :message) "it failed"))
                    ;; something changed while it was at it: once more
                    (setq over t)
                    (when timer (cancel-timer timer))
                    (unless lsp (xide-code--mute conn nil))
                    (run-at-time 0.2 nil (let ((xide-code--call call))
                                           (xide-code--later (lambda () (xide-code--ask server method params then))))))))
         (late (lambda ()
                 (unless over
                   ;; it need not go on with it: it is there for you, too
                   (ignore-errors (if lsp (lsp-cancel-request-by-token id) (xide-code--tell server "$/cancelRequest" (list :id id)))))
                 (funcall end nil (format "it has not answered for %d seconds" xide-code-wait) t))))
    (condition-case err
        (if lsp
            (let ((lsp--cur-workspace conn))
              (setq id (make-symbol "xide") timer (run-at-time xide-code-wait nil late))
              (lsp-request-async method params (lambda (results) (funcall end (cdar results)))
                                 :mode 'detached :no-merge t :error-handler wrong :cancel-token id))
          (xide-code--mute conn t)
          (jsonrpc-async-request conn (intern (concat ":" method)) params
                                 :success-fn end :error-fn wrong :timeout xide-code-wait :timeout-fn late)
          (setq id (jsonrpc--next-request-id conn)))
      (error (funcall end nil (error-message-string err))))))

(defun xide-code--tell (server method params)
  "Send SERVER the notification METHOD with PARAMS."
  (let ((conn (xide-code--server-conn server)))
    (if (xide-code--lsp-p server) (let ((lsp--cur-workspace conn)) (lsp-notify method params))
      (jsonrpc-notify conn (intern (concat ":" method)) params))))

(defun xide-code--when-free (server file then)
  "Call THEN once SERVER can be sent the text of FILE.
A pipe holds some 64 kB.  If a server that is at work is sent more than
that, Emacs stands still until it reads on, for a minute if it has to.
So it is asked something first that every server turns down at once, if
it listens.  THEN gets nil, or what is wrong when there is no answer."
  (let ((conn (xide-code--server-conn server)) (bytes (or (file-attribute-size (file-attributes file)) 0)))
    (if (< (cl-incf (gethash conn xide-code--unread 0) bytes) xide-code-most-unread) (funcall then nil)
      (xide-code--ask server "$/xide/listening" nil
                      (lambda (_result wrong late)
                        (unless late (puthash conn bytes xide-code--unread))
                        (funcall then (and late wrong)))))))

(defun xide-code--uri (server file)
  "How SERVER calls FILE."
  ;; the very name that it was opened with
  (when-let* ((b (xide-code--buffer server file))) (setq file (buffer-file-name b)))
  (cond ((xide-code--lsp-p server) (let ((lsp--cur-workspace (xide-code--server-conn server))) (lsp--path-to-uri file)))
        ((fboundp 'eglot-path-to-uri) (eglot-path-to-uri file))
        (t (eglot--path-to-uri file))))

(defun xide-code--path (uri)
  "The file that URI stands for; URI itself when it is no file."
  (if (not (string-prefix-p "file://" uri)) uri
    (let ((path (decode-coding-string (url-unhex-string (substring uri 7)) 'utf-8)))
      (expand-file-name (if (eq system-type 'windows-nt) (string-remove-prefix "/" path) path)))))

(defun xide-code--read (file)
  "The text of FILE, as a language server reads it."
  ;; (Emacs would wait for ever at a named pipe, and not even hear `C-g')
  (unless (file-regular-p file) (error "%s is not an ordinary file" (file-name-nondirectory file)))
  (when (> (or (file-attribute-size (file-attributes file)) 0) xide-code-most-bytes)
    (error "%s is too big for this (more than %d kB)" (file-name-nondirectory file) (/ xide-code-most-bytes 1000)))
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
    (buffer-string)))

(defun xide-code--text (server file)
  "FILE as SERVER has it: as in the buffer that has it open, or on disk."
  (if-let* ((b (xide-code--buffer server file)))
      (with-current-buffer b (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
    (xide-code--read file)))

(defvar xide-code--told (make-hash-table :test #'equal)
  "File -> (TIME CONN DIAGNOSTICS VERSION BEFORE...), as its server last told.
VERSION is the file's that it looked at, nil when it does not say so;
BEFORE are the times when it told of it earlier, two at most.")

(defvar xide-code--open nil
  "Files that agents have shown to a server: (CONN URI COUNT).")

(defvar xide-code--closed nil
  "Files of late that are shown no longer: (FILE . TIME).")

(defvar xide-code--version 0
  "Number of files shown so far: each showing is a version of its own.")

(defvar-local xide-code--reverted nil
  "When the buffer's file was last read anew.")
(put 'xide-code--reverted 'permanent-local t)

(defun xide-code--note-revert () (setq xide-code--reverted (float-time)))
(add-hook 'after-revert-hook #'xide-code--note-revert)

(defun xide-code--show (server file then)
  "Have SERVER look at FILE as it is now, for as long as the call lasts.
Call THEN with what `xide-code--show-now' returns, or with what is in
the way: a string, or nil when FILE is too big for it."
  (if (and (not (xide-code--buffer server file)) (> (or (file-attribute-size (file-attributes file)) 0) xide-code-most-sent))
      (funcall then nil)
    (xide-code--when-free
     server file
     (lambda (wrong)
       (funcall then (or wrong (condition-case err (xide-code--show-now server file) (error (error-message-string err)))))))))

(defun xide-code--show-now (server file)
  "Have SERVER look at FILE as it is now, for as long as the call lasts.
Return (SINCE . AGAIN): from when on it tells what is wrong in this
version of FILE (0: it may have told long ago), and whether it may take
back first what it told of the one before."
  (let ((now (float-time)) (b (xide-code--buffer server file)))
    (if b
        (with-current-buffer b
          ;; one that an agent changed by a command, not with its own tools
          (unless (or (buffer-modified-p) (verify-visited-file-modtime b)) (xide--revert-visiting file))
          (cond ((xide-code--flush server) (cons now nil))
                ;; eglot closes the file and opens it anew; lsp-mode sends the change
                (xide-code--reverted (cons xide-code--reverted (not (xide-code--lsp-p server))))
                (t (cons 0 nil))))
      (let* ((conn (xide-code--server-conn server)) (uri (xide-code--uri server file)) (name (file-truename file))
             (at (seq-find (lambda (o) (and (eq (car o) conn) (equal (nth 1 o) uri))) xide-code--open))
             (closed (cdr (assoc name xide-code--closed))))
        (if at (cl-incf (nth 2 at))
          (xide-code--tell server "textDocument/didOpen"
                           `(:textDocument (:uri ,uri :languageId ,(or (xide-code--language server file) "")
                                            :version ,(cl-incf xide-code--version) :text ,(xide-code--read file))))
          (push (setq at (list conn uri 1)) xide-code--open))
        (push (lambda ()
                (when (<= (cl-decf (nth 2 at)) 0)
                  (setq xide-code--open (delq at xide-code--open)
                        xide-code--closed (cons (cons name (float-time)) (seq-take (assoc-delete-all name xide-code--closed) 20)))
                  ;; you may have opened it meanwhile: then it stays
                  (unless (or (not (xide-code--alive-p conn)) (xide-code--buffer server file))
                    (ignore-errors (xide-code--tell server "textDocument/didClose" `(:textDocument (:uri ,uri)))))))
              (nth 1 xide-code--call))
        (cons now (and closed (< (- now closed) 3) (<= (car (or (gethash name xide-code--told) '(0))) closed)))))))

(defun xide-code--flush (server)
  "Send SERVER what has changed in this buffer; return non-nil if something has."
  (if (xide-code--lsp-p server)
      (when (seq-some (lambda (it) (eq (nth 1 it) (current-buffer))) (bound-and-true-p lsp--delayed-requests))
        (lsp--flush-delayed-changes) t)
    ;; Emacs 30 hears of a change a moment after it
    (when (bound-and-true-p eglot--track-changes) (eglot--track-changes-fetch eglot--track-changes))
    (when (bound-and-true-p eglot--recent-changes) (eglot--signal-textDocument/didChange) t)))

(defun xide-code--alive-p (conn)
  "Non-nil when the server CONN still runs."
  (if (processp (ignore-errors (lsp--workspace-proc conn))) (process-live-p (lsp--workspace-proc conn))
    (ignore-errors (jsonrpc-running-p conn))))

;; What a server is at, like reading the project when it has just started.
;; Until that is done it may not know all.

(defvar xide-code--at-work (make-hash-table :test #'eq :weakness 'key)
  "Server of eglot's -> what it is at: a list of (TOKEN TIME TITLE).")

(defun xide-code--progress (conn token value)
  "The server CONN says with VALUE how far it is with what TOKEN stands for."
  (let* ((all (gethash conn xide-code--at-work)) (it (assoc token all)) (title (xide-code--get value :title)))
    (puthash conn (if (equal (xide-code--get value :kind) "end") (delq it all)
                    (cons (list token (float-time) (or title (nth 2 it) "work")) (delq it all)))
             xide-code--at-work)))

(with-eval-after-load 'eglot
  (cl-defmethod eglot-handle-notification :extra "xide" :after
    (server (_method (eql '$/progress)) &key token value &allow-other-keys)
    "Keep in mind that it is at work."
    (xide-code--progress server token value)))

(defun xide-code--busy (server)
  "What SERVER says that it is at, like \"Indexing\", or nil."
  (let ((conn (xide-code--server-conn server)) title)
    (if (xide-code--lsp-p server)
        (maphash (lambda (_ value) (setq title (or (xide-code--get value :title) "work"))) (lsp--workspace-work-done-tokens conn))
      ;; (not for ever: some forget to say that they are done)
      (setq title (nth 2 (seq-find (lambda (it) (< (- (float-time) (nth 1 it)) 60)) (gethash conn xide-code--at-work)))))
    title))

;;;; Places

(defun xide-code--units (server string)
  "How long STRING is for SERVER, which counts in what it agreed on."
  (pcase (xide-code--able server :positionEncoding)
    ("utf-8" (string-bytes string))
    ("utf-32" (length string))
    (_ (+ (length string) (cl-count-if (lambda (c) (> c #xffff)) string)))))

(defun xide-code--parts (symbol)
  "The names in SYMBOL: Cart and total for Cart.total() or `Cart::total'."
  (split-string (replace-regexp-in-string "(.*\\'" "" (format "%s" (or symbol ""))) "::\\|->\\|[].#/:`[ \t\n]" t))

(defun xide-code--word (symbol)
  "The name that SYMBOL ends in."
  (or (car (last (xide-code--parts symbol))) ""))

(defun xide-code--spots (server text word line)
  "Where WORD stands in TEXT, as positions for SERVER, the likeliest first.
That is the nearest to LINE, from 1; without it the first in the file,
comments last."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((name (regexp-quote word)) (part "[[:alnum:]_$]") (n 0) (from (point-min)) case-fold-search spots)
      (while (and (re-search-forward name nil t) (length< spots 500))
        (let ((b (match-beginning 0)))
          (if (or (looking-at-p part) (and (> b (point-min)) (save-excursion (goto-char (1- b)) (looking-at-p part))))
              (goto-char (1+ b))
            (save-excursion
              (goto-char b) (beginning-of-line)
              (setq n (+ n (count-lines from (point))) from (point))
              (push (cons (cond (line (abs (- n (1- line))))
                                ((looking-at-p "[ \t]*\\(?://\\|#\\|;\\|--\\|/?\\*\\)") 1)
                                (t 0))
                          (list :line n :character (xide-code--units server (buffer-substring (point) b))))
                    spots)))))
      (mapcar #'cdr (seq-sort-by #'car #'< (nreverse spots))))))

(defun xide-code--places (result)
  "RESULT of a server, one or more locations, as (FILE FIRST LAST WHOLE).
The lines are from 1.  WHOLE says that LAST is the end of a definition."
  (let ((files (make-hash-table :test #'equal)) places)
    (dolist (l (cond ((vectorp result) (append result nil))
                     ((or (hash-table-p result) (keywordp (car-safe result))) (list result))
                     (t result)))
      (let* ((uri (or (xide-code--get l :targetUri) (xide-code--get l :uri)))
             (range (or (xide-code--get l :targetSelectionRange) (xide-code--get l :range)))
             (all (xide-code--get l :targetRange))
             (first (xide-code--get range :start :line)))
        (when (and uri first)
          (push (list (or (gethash uri files) (puthash uri (xide-code--path uri) files))
                      (1+ (if all (min first (xide-code--get all :start :line)) first))
                      (1+ (or (xide-code--get (or all range) :end :line) first))
                      (and all t))
                places))))
    (delete-dups (nreverse places))))

(defun xide-code--at (server file word line uses then)
  "Ask SERVER where WORD in FILE, near LINE if that is given, is defined.
With USES, where it is used.  Call THEN with the places, or nil and what
is in the way.  A word in a comment stands for nothing, so it asks at a
few places until there is an answer."
  (xide-code--show
   server file
   (lambda (shown)
     ;; (many know a file that is too big to be shown, too: they have read it)
     (if (stringp shown) (funcall then nil shown)
       (let ((spots (seq-take (xide-code--spots server (xide-code--text server file) word line) 4))
             (uri (xide-code--uri server file)) (end (+ (float-time) xide-code-wait))
             (method (if uses "textDocument/references" "textDocument/definition")) wrong next)
         (setq next (lambda ()
                      (if (or (null spots) (> (float-time) end)) (funcall then nil wrong)
                        (xide-code--ask server method
                                        `(:textDocument (:uri ,uri) :position ,(pop spots)
                                          ,@(and uses '(:context (:includeDeclaration t))))
                                        (lambda (result err &rest _)
                                          (if-let* ((places (xide-code--places result))) (funcall then places nil)
                                            (when err (setq wrong err))
                                            (funcall next)))))))
         (if spots (funcall next) (funcall then nil (format "\"%s\" does not occur in that file" word))))))))

(defun xide-code--named (servers symbol then)
  "Call THEN with what SERVERS know under the name SYMBOL.
That is a list of (SERVER PLACE NAME OF), OF being what it is part of;
and, when there is none, a few names that are like it, and what went
wrong, if something did."
  (let* ((word (xide-code--word symbol)) (of (car (last (butlast (xide-code--parts symbol)))))
         (left (seq-filter (lambda (s) (xide-code--able s :workspaceSymbolProvider "workspace/symbol")) servers))
         found like wrong next)
    (setq next
          (lambda ()
            (if-let* ((server (pop left)))
                (xide-code--ask
                 server "workspace/symbol"
                 ;; rust-analyzer finds types alone, unless asked so
                 `(:query ,(if (string-prefix-p "rust" (or (xide-code--name server) "")) (concat word "#") word))
                 (lambda (result err &rest _)
                   (when err (setq wrong err))
                   (dolist (s (append result nil))
                     (let* ((name (format "%s" (xide-code--get s :name))) (in (xide-code--get s :containerName))
                            (place (car (xide-code--places (xide-code--get s :location)))))
                       (if (equal (xide-code--word name) word)
                           (when place
                             (push (list server place name (if (stringp in) in "") (eql 13 (xide-code--get s :kind))) found))
                         (when (length< like 5) (cl-pushnew name like :test #'equal)))))
                   (funcall next)))
              ;; a variable of some function is not what one asks for by name alone
              (dolist (keep (list (lambda (f) (not (nth 4 f)))
                                  (lambda (f) (and of (string-match-p (concat "\\_<" (regexp-quote of) "\\_>")
                                                                      (concat (nth 3 f) " " (nth 2 f)))))))
                (when-let* ((some (seq-filter keep found))) (setq found some)))
              (funcall then (seq-uniq (nreverse found) (lambda (a b) (equal (nth 1 a) (nth 1 b)))) (nreverse like) wrong))))
    (funcall next)))

;;;; In the agent's own words: its paths, its lines

(defun xide-code--shown-path (agent away file)
  "How AGENT is told of FILE, a path that the server gave.
The same as for its own tools: from its folder, when it is in there."
  (let ((root (or away (xide-agent-root agent))))
    (if (and (file-name-absolute-p file) (xide--in-dir-p file root))
        (file-relative-name (file-truename file) (file-truename root))
      file)))

(defun xide-code--lines (text)
  "TEXT as a vector of its lines."
  (vconcat (split-string text "\n")))

(defun xide-code--near (n lines test)
  "The line of LINES, a vector, nearest to N, from 1, of which TEST is true."
  (cl-loop for d from 0 to (max n (length lines))
           do (dolist (at (if (zerop d) (list n) (list (- n d) (+ n d))))
                (when (and (<= 1 at (length lines)) (funcall test (aref lines (1- at)))) (cl-return at)))))

(defun xide-code--with-word (word)
  "A function that says whether a line has WORD in it, by itself."
  (let ((re (concat "\\(?:\\`\\|[^[:alnum:]_$]\\)" (regexp-quote word) "\\(?:\\'\\|[^[:alnum:]_$]\\)")))
    (lambda (line) (let (case-fold-search) (string-match-p re line)))))

(defun xide-code--into (theirs mine n word)
  "Line N of THEIRS, the lines that a server has, in MINE, those of the agent.
It is the same line, or the one with WORD that is nearest; nil when
there is neither."
  (when-let* ((line (and (<= 1 n (length theirs)) (aref theirs (1- n)))))
    (or (xide-code--near n mine (lambda (s) (equal s line)))
        (xide-code--near n mine (xide-code--with-word word)))))

(defun xide-code--files (agent away places word then)
  "Call THEN with PLACES of WORD by file, for AGENT: (PATH LINES . PLACES).
LINES is the vector of the file's lines, nil for one that is not read.
Where the server sees something else than the agent's own files, a
buffer that you have not saved or the folder AWAY, the places are as in
the agent's; what is not in those is left out."
  (let ((by (make-hash-table :test #'equal)) (read 0) files)
    (dolist (p places)
      (unless (gethash (car p) by) (push (car p) files))
      (push p (gethash (car p) by)))
    (xide-code--each
     (nreverse files)
     (lambda (file)
       (let* ((path (xide-code--shown-path agent away file)) (places (seq-sort-by #'cadr #'< (gethash file by)))
              (mine (if (or (null away) (file-name-absolute-p path)) file (expand-file-name path (xide-agent-root agent))))
              (get (lambda (f) (ignore-errors (xide-code--lines (xide-code--read f)))))
              (b (find-buffer-visiting file))
              (theirs (cond ((> (cl-incf read) xide-code-most-files) nil)
                            ((and b (buffer-modified-p b))
                             (with-current-buffer b
                               (save-restriction (widen) (xide-code--lines (buffer-substring-no-properties (point-min) (point-max))))))
                            (t (funcall get file))))
              (own (if (and (equal mine file) (not (and b (buffer-modified-p b)))) theirs (and theirs (funcall get mine)))))
         (if (eq own theirs) (cons path (cons own places))
           (when-let* ((at (delq nil (mapcar (lambda (p)
                                               (when-let* ((n (xide-code--into theirs own (nth 1 p) word)))
                                                 (list file n (+ n (- (nth 2 p) (nth 1 p))) (nth 3 p))))
                                             places))))
             (cons path (cons own (seq-uniq at)))))))
     (lambda (files) (funcall then (delq nil files))))))

(defun xide-code--own (agent word then)
  "Call THEN with WORD in the files that AGENT has edited, as text.
It gets a list like the one from `xide-code--files'."
  (xide-code--each (seq-take (xide-code--edited agent) xide-code-most-files)
                   (lambda (file)
                     (let* ((lines (ignore-errors (xide-code--lines (xide-code--read file)))) (has (xide-code--with-word word))
                            (places (cl-loop for s across lines for n from 1 when (funcall has s) collect (list file n n))))
                       (and places (cons (xide-agent-relpath agent file) (cons lines places)))))
                   (lambda (files) (funcall then (delq nil files)))))

(defun xide-code--line (lines n)
  "Line N of LINES, for an agent to read."
  (let ((s (if (and lines (<= 1 n (length lines))) (string-trim-right (aref lines (1- n)) "[ \t\r]+") "")))
    (if (length> s 200) (concat (substring s 0 200) "…") s)))

(defun xide-code--end (lines first)
  "Where the definition on line FIRST of LINES ends, going by how it is indented."
  (let* ((indent (lambda (s) (string-match "[^ \t]\\|\\'" s)))
         (own (funcall indent (xide-code--line lines first))) (n first) (end first) (more t))
    (while (and more (< n (length lines)) (< n (+ first 2000)))
      (cl-incf n)
      (let ((s (xide-code--line lines n)))
        (cond ((string-empty-p s))
              ((> (funcall indent s) own) (setq end n))
              ;; what closes it; a list of arguments may end so, and the rest follow
              ((string-match-p "\\`[ \t]*[])}]" s) (setq end n more (string-match-p "[:{(]\\'\\|->" s)))
              ((string-match-p "\\`[ \t]*\\(?:end\\b\\|{\\)" s) (setq end n more (string-match-p "{" s)))
              (t (setq more nil)))))
    end))

(defun xide-code--away-said (away)
  "What an agent in a worktree of its own has to know of an answer."
  (if away "(From the project's own folder, which is what the language server sees; the lines are those of your worktree.)\n\n"
    ""))

(defun xide-code--definition (agent away places word)
  "Answer AGENT with PLACES, where WORD is defined, and the code there."
  (xide-code--files
   agent away places word
   (lambda (files)
     (let ((all (seq-mapcat #'cddr files)))
       (xide-code--answer
        (if (null files) "It is not in your worktree: only in the project's own folder."
          (concat
           (xide-code--away-said away)
           (mapconcat
            (lambda (f)
              (pcase-let ((`(,path ,lines . ,places) f))
                (mapconcat
                 (lambda (p)
                   (pcase-let* ((`(,_ ,first ,last ,whole) p)
                                (end (cond ((or (null lines) (nthcdr 3 all)) first) (whole last) (t (xide-code--end lines first))))
                                (shown (min end (+ first 39))))
                     (concat (format "%s:%d\n" path first)
                             (if lines (mapconcat (lambda (n) (format "%6d\t%s" n (xide-code--line lines n))) (number-sequence first shown) "\n") "")
                             (if (< shown end) (format "\n  ... to line %d" end) ""))))
                 places "\n\n")))
            (seq-take files 20) "\n\n"))))))))

(defun xide-code--uses-said (files)
  "FILES, as from `xide-code--files', with the lines there."
  (let ((left xide-code-most-lines) rest)
    (concat
     (mapconcat
      (lambda (f)
        (pcase-let ((`(,path ,lines . ,places) f))
          (if (or (null lines) (<= left 0)) (progn (push (format "%s (%d)" path (length places)) rest) "")
            (let ((some (seq-take places left)))
              (cl-decf left (length some))
              (concat path "\n"
                      (mapconcat (lambda (p) (format "%6d\t%s\n" (nth 1 p) (string-trim-left (xide-code--line lines (nth 1 p)))))
                                 some "")
                      (if (length< some (length places)) (format "  ... and %d more here\n" (- (length places) (length some))) "")
                      "\n")))))
      files "")
     (if rest (format "And in: %s%s\n" (string-join (seq-take (nreverse rest) 100) ", ") (if (nthcdr 100 rest) ", ..." "")) ""))))

(defun xide-code--references (agent away places word)
  "Answer AGENT with PLACES, where WORD is used, by file.
What an agent in a worktree has edited there the server does not see:
those files are searched for the word instead."
  (xide-code--files
   agent away places word
   (lambda (files)
     (let* ((edited (and away (mapcar (lambda (f) (xide-agent-relpath agent f)) (xide-code--edited agent))))
            (files (seq-remove (lambda (f) (member (car f) edited)) files))
            (n (apply #'+ (mapcar (lambda (f) (length (cddr f))) files)))
            (said (concat (xide-code--away-said away)
                          (if files (format "%s in %s\n\n%s" (xide-count n "place") (xide-count (length files) "file")
                                            (xide-code--uses-said files))
                            "")))
            (end (lambda (own)
                   (xide-code--answer
                    (cond (own (format "%sIn files that you have edited, every line with that name:\n\n%s" said (xide-code--uses-said own)))
                          (files said)
                          (t "It is used only in the project's own folder, not in your worktree."))))))
       (if away (xide-code--own agent word end) (funcall end nil))))))

(defun xide-code--several (agent away found symbol)
  "What AGENT is told when SYMBOL is the name of all of FOUND."
  (concat (format "There are %d symbols called \"%s\".  Give `path` and `line` of the one you mean:\n" (length found) symbol)
          (mapconcat (lambda (f)
                       (pcase-let ((`(,_ ,place ,name ,in . ,_) f))
                         (format "%s:%d  %s%s\n" (xide-code--shown-path agent away (car place)) (nth 1 place) name
                                 (if (string-empty-p in) "" (format "  (in %s)" in)))))
                     (seq-take found 30) "")
          (if (nthcdr 30 found) (format "... and %d more\n" (- (length found) 30)) "")))

;;;; What is wrong in a file

;; Most servers tell by themselves what is wrong in a file, some time after
;; it was opened or changed.  When one is closed, many take back at once
;; what they said: they tell that nothing is wrong.  Eglot closes a file
;; that is read anew and opens it again, so the first that is heard of it
;; then may be just that, and no verdict.

(defun xide-code--published (conn uri diagnostics version)
  "The server CONN tells by itself what is wrong in VERSION of the file URI."
  (when (> (hash-table-count xide-code--told) 2000)
    ;; what is of no use to anyone
    (maphash (lambda (f told)
               (unless (and (xide-code--alive-p (nth 1 told)) (or (length> (nth 2 told) 0) (> (car told) (- (float-time) 60))))
                 (remhash f xide-code--told)))
             xide-code--told))
  (when-let* ((file (ignore-errors (file-truename (xide-code--path uri)))))
    (pcase-let ((`(,last ,_ ,_ ,_ . ,before) (gethash file xide-code--told)))
      (puthash file `(,(float-time) ,conn ,diagnostics ,version ,@(and last (list last)) ,@(seq-take before 1)) xide-code--told))))

(with-eval-after-load 'eglot
  (cl-defmethod eglot-handle-notification :extra "xide" :after
    (server (_method (eql 'textDocument/publishDiagnostics)) &key uri diagnostics version &allow-other-keys)
    "Keep them for the agents."
    (unless (file-remote-p (project-root (eglot--project server))) (xide-code--published server uri diagnostics version))))

(defun xide-code--published-lsp (conn params)
  "The same for lsp-mode: PARAMS are those of the notification from CONN."
  (xide-code--published conn (xide-code--get params :uri) (xide-code--get params :diagnostics) (xide-code--get params :version)))

(with-eval-after-load 'lsp-mode
  (advice-add 'lsp--on-diagnostics :after #'xide-code--published-lsp))

(defun xide-code--settled (file since again)
  "Non-nil when a server has told what is wrong in FILE as it is from SINCE.
It is `early' when that may be the one that only takes back what was
told before, which comes first where AGAIN is non-nil."
  (pcase-let ((`(,last ,_ ,diagnostics ,version . ,before) (gethash file xide-code--told)))
    (when (and last (> last since))
      ;; more may come right after it
      (if (and (> (- (float-time) last) 0.15)
               (or (not again) version (length> diagnostics 0) (and before (> (car before) since))))
          t
        'early))))

(defun xide-code--flymake (d)
  "D, a diagnostic of flymake's, as a language server would say it."
  (let ((data (flymake-diagnostic-data d)) (at (flymake-diagnostic-beg d)))
    (or (and (listp data) (alist-get 'eglot-lsp-diag data))
        (list :severity (pcase (flymake-diagnostic-type d)
                          ((or :error 'eglot-error) 1) ((or :warning 'eglot-warning) 2) (_ 3))
              :message (flymake-diagnostic-text d)
              ;; in a file that no buffer has open it is (LINE . COLUMN)
              :range (list :start (list :line (1- (if (consp at) (car at) (line-number-at-pos at t)))))))))

(defun xide-code--heard (server file)
  "What is wrong in FILE as far as SERVER has told: a list, or `unknown'."
  (let ((conn (xide-code--server-conn server)) (told (gethash file xide-code--told)) (b (xide-code--buffer server file)))
    (cond ((and told (eq (nth 1 told) conn)) (append (nth 2 told) nil))
          ;; before this was loaded
          ((xide-code--lsp-p server) (or (gethash file (lsp--workspace-diagnostics conn)) (if b nil 'unknown)))
          ((and b (boundp 'flymake-mode) (buffer-local-value 'flymake-mode b))
           (with-current-buffer b (mapcar #'xide-code--flymake (flymake-diagnostics))))
          (t 'unknown))))

(defun xide-code--nudge (server file)
  "Have SERVER look once more at FILE, which it has open from eglot or from here.
It hears of a new version, with the same text in it."
  (let ((b (xide-code--buffer server file)) version)
    (unless (and b (or (xide-code--lsp-p server) (with-current-buffer b (xide-code--flush server))))
      (if (not b) (setq version (cl-incf xide-code--version))
        (with-current-buffer b
          (let ((its (if (boundp 'eglot--docver) 'eglot--docver 'eglot--versioned-identifier)))
            (setq version (set its (1+ (symbol-value its)))))))
      (xide-code--tell server "textDocument/didChange"
                       `(:textDocument (:uri ,(xide-code--uri server file) :version ,version)
                         :contentChanges [(:text ,(xide-code--text server file))])))))

(defvar xide-code--saved (make-hash-table :test #'equal)
  "File -> (CONN . TIME): the server that heard of its last change on disk.")

(defun xide-code--save (server file)
  "Tell SERVER that FILE has been saved, if it wants to know and has not heard.
Some look closer then: rust-analyzer runs cargo check."
  (let ((sync (xide-code--able server :textDocumentSync)) (b (xide-code--buffer server file))
        (now (cons (xide-code--server-conn server) (file-attribute-modification-time (file-attributes file)))))
    (when (and (if (hash-table-p sync) (gethash "save" sync)
                 (and (consp sync) (plist-member sync :save) (not (eq (plist-get sync :save) :json-false))))
               (not (and b (buffer-modified-p b)))
               (not (equal now (gethash file xide-code--saved))))
      (puthash file now xide-code--saved)
      (xide-code--tell server "textDocument/didSave" `(:textDocument (:uri ,(xide-code--uri server file))))
      t)))

(defun xide-code--pull (server files then)
  "Ask SERVER what is wrong in each of FILES; call THEN with an alist.
That holds the diagnostics of each, or a string when it has none to give."
  (let ((left (length files)) got)
    (if (null files) (funcall then nil)
      (dolist (f files)
        (xide-code--ask server "textDocument/diagnostic" `(:textDocument (:uri ,(xide-code--uri server f)))
                        (lambda (result err &rest _)
                          (push (cons f (or err (append (xide-code--get result :items) nil))) got)
                          (when (zerop (cl-decf left)) (funcall then got))))))))

(defun xide-code--all-of (pulled heard)
  "What is wrong in a file: PULLED, which a server was asked, and HEARD.
Each is a list, or something else when nothing is known.  What is in
both counts once."
  (if (not (and (listp pulled) (listp heard))) (if (listp pulled) pulled (if (listp heard) heard pulled))
    (let ((key (lambda (d) (list (xide-code--get d :range :start :line) (or (xide-code--get d :code) (xide-code--get d :message))))))
      (append heard (seq-remove (lambda (d) (seq-some (lambda (h) (equal (funcall key h) (funcall key d))) heard)) pulled)))))

(defvar xide-code--silent (make-hash-table :test #'eq :weakness 'key)
  "Server -> when it was last waited for in full, and said nothing of a file.
Those for Lua and Haskell never say that nothing is wrong: for a while
there is no need to wait for them so long again.")

(defun xide-code--diagnose (server files then)
  "Find out what is wrong in FILES, which SERVER knows; call THEN with it.
Their names are the true ones.  THEN gets an alist from each file to its
diagnostics, a list, or to a string that says why there are none."
  (let* ((pulls (and (xide-code--able server :diagnosticProvider "textDocument/diagnostic") t)) (left files) waits saved nudged next
         (conn (xide-code--server-conn server)) (silent (< (- (float-time) (gethash conn xide-code--silent 0)) 600))
         ;; one that waits to be asked may never tell by itself
         (state (lambda (w)
                  (if (or pulls (stringp (cdr w)) (zerop (cadr w))) t (xide-code--settled (car w) (cadr w) (cddr w)))))
         (settled (lambda (secs)
                    (when (and (not nudged) (> secs 0.6))
                      (setq nudged t)
                      ;; it told once that nothing is wrong: what does it say of a change after that?
                      (dolist (w waits)
                        (when (eq (funcall state w) 'early)
                          (xide-code--when-free server (car w)
                                                (lambda (wrong)
                                                  (unless wrong
                                                    (xide-code--nudge server (car w))
                                                    (setcdr w (cons (float-time) nil))))))))
                    (let ((busy (xide-code--busy server)))
                      (or (> secs (* xide-code-wait (cond (busy 3) (silent 0.3) (t 1))))
                          ;; what it does when a file is saved takes a moment to begin
                          (and (not busy) (or (not saved) (> secs 0.5))
                               (seq-every-p (lambda (w) (eq (funcall state w) t)) waits))))))
         (end (lambda (pulled)
                (funcall then
                         (mapcar (lambda (w)
                                   (let* ((f (car w)) (state (funcall state w)) (heard (if state (xide-code--heard server f) 'unknown))
                                          (all (if pulls (xide-code--all-of (alist-get f pulled nil nil #'equal) heard) heard)))
                                     (cond ((null state) (unless silent (puthash conn (float-time) xide-code--silent)))
                                           ((and (consp (cdr w)) (> (cadr w) 0) (eq state t) (null all)) (remhash conn xide-code--silent)))
                                     (cons f (cond ((stringp (cdr w)) (cdr w))
                                                   ((null state)
                                                    "no errors reported, but not that all is well either (some language servers never say so)")
                                                   ((eq all 'unknown) "nothing is known of it")
                                                   ((and (null all) (eq state 'early)) "nothing wrong so far")
                                                   (t all)))))
                                 (reverse waits))))))
    (setq next (lambda ()
                 (if-let* ((f (pop left)))
                     (xide-code--show server f (lambda (shown)
                                                 (push (cons f (or shown (format "too big for the language server here (more than %d kB)"
                                                                                 (/ xide-code-most-sent 1000))))
                                                       waits)
                                                 (when (and (consp shown) (xide-code--save server f)) (setq saved t))
                                                 (funcall next)))
                   (xide-code--until settled
                                     (lambda ()
                                       (xide-code--pull server (and pulls (mapcar #'car (seq-filter (lambda (w) (consp (cdr w))) waits)))
                                                        end))))))
    (funcall next)))

(defun xide-code--edited (agent)
  "The files that AGENT has edited, the latest first."
  (let (files)
    (maphash (lambda (rel pl)
               (when (plist-get pl :edits)
                 (let ((file (expand-file-name rel (xide-agent-root agent))))
                   (when (file-regular-p file) (push (cons (or (plist-get pl :last) 0) file) files)))))
             (xide-agent-touched agent))
    (mapcar #'cdr (seq-sort-by #'car #'> files))))

(defun xide-code--wrongs (diagnostics)
  "The errors and warnings in DIAGNOSTICS: (LINE ERRORP TEXT), sorted."
  (seq-sort-by
   #'car #'<
   (delq nil
         (mapcar (lambda (d)
                   (let ((severity (or (xide-code--get d :severity) 1)) (code (xide-code--get d :code)) (source (xide-code--get d :source)))
                     (when (<= severity 2)
                       (list (1+ (or (xide-code--get d :range :start :line) 0)) (= severity 1)
                             (concat (xide-truncate (string-join (split-string (format "%s" (xide-code--get d :message)) "[ \t\n\u00a0]+" t) " ")
                                                    600)
                                     (let ((by (string-join (delq nil (list source (and code (format "%s" code)))) " ")))
                                       (if (string-empty-p by) "" (format " [%s]" by))))))))
                 diagnostics))))

(defun xide-code--wrong-said (path diagnostics lines)
  "DIAGNOSTICS of PATH in words, or nil when nothing is wrong.
LINES are those of the file."
  (if (stringp diagnostics) (format "%s: %s\n" path diagnostics)
    (let* ((all (xide-code--wrongs diagnostics)) (errors (seq-count #'cadr all)) (some (seq-take all 50)))
      (when all
        (concat path ": " (string-join (delq nil (list (and (> errors 0) (xide-count errors "error"))
                                                       (and (length> all errors) (xide-count (- (length all) errors) "warning"))))
                                       ", ")
                "\n"
                (mapconcat (lambda (w)
                             (format "%6d\t%s: %s\n\t%s\n" (car w) (if (nth 1 w) "error" "warning") (nth 2 w)
                                     (string-trim-left (xide-code--line lines (car w)))))
                           some "")
                (if (nthcdr 50 all) (format "  ... and %d more\n" (- (length all) 50)) ""))))))

(defun xide-code--elsewhere (agent files)
  "Files of AGENT other than FILES that Emacs knows to have errors: (FILE . N)."
  (let ((root (file-name-as-directory (file-truename (xide-agent-root agent)))) (seen (copy-sequence files)) found)
    (cl-flet ((look (file diagnostics)
                (unless (or (not (string-prefix-p root file)) (member file seen))
                  (push file seen)
                  (let ((n (seq-count #'cadr (xide-code--wrongs diagnostics)))) (when (> n 0) (push (cons file n) found))))))
      (maphash (lambda (file told) (when (xide-code--alive-p (nth 1 told)) (look file (append (nth 2 told) nil)))) xide-code--told)
      ;; what was told before this was loaded
      (pcase-dolist (`(,file . ,ds) (bound-and-true-p flymake-list-only-diagnostics))
        (when (stringp file) (look (expand-file-name file) (ignore-errors (mapcar #'xide-code--flymake ds))))))
    (sort found (lambda (a b) (string< (car a) (car b))))))

(defun xide-code--in-folder (path knows)
  "The files in the folder PATH that a server KNOWS, a predicate.
Of those further down only the ones that a server has told of."
  (let* ((dir (file-name-as-directory (file-truename path))) (in (seq-filter knows (directory-files dir t "\\`[^.]" t))) below)
    (maphash (lambda (f _) (when (and (string-prefix-p dir f) (funcall knows f)) (push f below))) xide-code--told)
    (setq in (sort in #'string<) below (sort (seq-difference below in) #'string<))
    ;; (a folder may be called like a file)
    (let ((some (seq-filter #'file-regular-p (append (seq-take in 200) below)))) (append some (nthcdr 200 in)))))

(defun xide-code--diagnostics (agent servers path)
  "Answer AGENT with what is wrong in PATH, or in the files that it edited.
SERVERS are those to ask."
  (let* ((folder (and path (file-directory-p path))) (by (make-hash-table :test #'equal))
         (knows (lambda (f)
                  (let* ((like (or (file-name-extension f) (file-name-nondirectory f))) (s (gethash like by 'new)))
                    (if (not (eq s 'new)) s (puthash like (seq-find (lambda (s) (xide-code--language s f)) servers) by)))))
         (files (cond (folder (xide-code--in-folder path knows))
                      (path (xide-code--for servers path) (list (file-truename path)))
                      (t (mapcar #'file-truename (xide-code--edited agent)))))
         (known (seq-filter knows files)) (other (seq-remove knows files)) (some (seq-take known 20)) (left servers) got next
         (names (lambda (fs) (concat (mapconcat (lambda (f) (xide-code--shown-path agent nil f)) (seq-take fs 15) ", ")
                                     (if (nthcdr 15 fs) ", ..." "")))))
    (if (null known)
        (xide-code--answer
         (cond (folder (format "No files for a language server in there: there is %s" (xide-code--said servers)))
               (files (format "No language server for the files that you edited: there is %s" (xide-code--said servers)))
               (t "You have not edited any file yet.  Name one with `path`.")))
      (setq next
            (lambda ()
              (if-let* ((server (pop left)))
                  (if-let* ((mine (seq-filter (lambda (f) (eq (funcall knows f) server)) some)))
                      (xide-code--diagnose server mine (lambda (result) (setq got (append got result)) (funcall next)))
                    (funcall next))
                (xide-code--each
                 got (lambda (g)
                       (let* ((f (car g)) (path (xide-code--shown-path agent nil f)) (b (find-buffer-visiting f))
                              (own (and b (buffer-modified-p b) (xide-code--buffer (funcall knows f) f))))
                         (when own (setq path (concat path " (as it is in the user's editor, with changes not saved)")))
                         (cons path (xide-code--wrong-said
                                     path (cdr g) (and (consp (cdr g))
                                                       (ignore-errors (xide-code--lines (xide-code--text (funcall knows f) f))))))))
                 (lambda (said)
                   (xide-code--answer
                    (concat
                     (mapconcat (lambda (s) (or (cdr s) "")) said "")
                     (pcase (mapcar #'car (seq-remove #'cdr said))
                       ('nil "")
                       (`(,path) (format "%s: nothing wrong\n" path))
                       (clean (format "Nothing wrong in %d files: %s\n" (length clean) (string-join clean ", "))))
                     (if (nthcdr 20 known) (format "Not looked at: %s.  Name one with `path`.\n" (funcall names (nthcdr 20 known))) "")
                     (if other (format "No language server for: %s\n" (funcall names other)) "")
                     (if-let* ((more (and (not path) (xide-code--elsewhere agent (mapcar #'car got)))))
                         (format "\nErrors in files that you have not edited: %s%s\n"
                                 (mapconcat (lambda (m) (format "%s (%d)" (xide-code--shown-path agent nil (car m)) (cdr m)))
                                            (seq-take more 15) ", ")
                                 (if (nthcdr 15 more) ", ..." ""))
                       ""))))))))
      (funcall next))))

;;;; The tools

(defconst xide-code--tools
  (let ((symbol '(symbol (type . "string") (description . "Its name, like computeTotal or Cart.total")))
        (path '(path (type . "string") (description . "A file in which it occurs, if you know one: finds just the one meant there")))
        (line '(line (type . "integer") (description . "The line there, if it means several things in that file"))))
    (list
     (list "definition"
           "Where a symbol is defined, and the code there. Asks the language server in the user's editor, so it \
follows imports and types, also into libraries."
           (xide--schema (list symbol path line) '("symbol"))
           'read)
     (list "references"
           "Every use of a symbol in the project, with its line. Asks the language server in the user's editor: \
no other symbols of that name, no comments or strings, as grep would find."
           (xide--schema (list symbol path line) '("symbol"))
           'read)
     (list "diagnostics"
           "The errors and warnings that the language server in the user's editor finds: in the files you have \
edited, or in the file or folder that you name. Needs no build."
           (xide--schema '((path (type . "string") (description . "A file or folder; default: the files you have edited")))
                         nil)
           'read)))
  "What agents can ask a language server: (NAME DESCRIPTION SCHEMA KIND).")

(defvar xide-code--offered (make-hash-table :test #'eq :weakness 'key)
  "Agent -> t, or `away', when it has the tools.
It keeps them, server or not: without them its model would have to read
the conversation anew.")

(defun xide-code-tools (agent)
  "The tools with which AGENT can ask a language server, like `xide--tools'.
nil when none has run for its project."
  (when-let* ((at (xide-code--servers agent))) (puthash agent (if (car at) 'away t) xide-code--offered))
  (pcase (gethash agent xide-code--offered)
    ('nil nil)
    ;; no `diagnostics' where the server does not see what the agent changes
    ('away (butlast xide-code--tools))
    (_ xide-code--tools)))

(defun xide-code-instructions (agent)
  "What AGENT hears of its tools for a language server, beside what they do."
  (pcase-let ((`(,away . ,servers) (xide-code--servers agent)))
    (concat "The user's editor runs a language server for this project"
            (if servers (format ": %s" (xide-code--said servers)) "")
            (if away (format ".  It sees the project's own folder, %s, not your worktree"
                             (directory-file-name (abbreviate-file-name away)))
              "")
            ".  `definition` and `references` find a symbol and its uses in one call, where a text search finds \
other things of that name, too."
            (if away "" "  After you have changed code, `diagnostics` tells what is wrong in it, without a build."))))

(defun xide-code--path-of (agent away path)
  "The file or folder that AGENT calls PATH, as the server has it, or nil."
  (when (and (stringp path) (not (string-blank-p path)))
    (let* ((mine (xide-agent--path agent path))
           (file (if away (expand-file-name (xide-agent-relpath agent mine) away) mine)))
      (cond ((file-exists-p file) file)
            ;; one that it made in its worktree: the name has to do
            ((and away (file-exists-p mine)) nil)
            (t (error "No such file: %s" path))))))

(defun xide-code--for (servers file)
  "The one of SERVERS that knows FILE; an error when there is none."
  (or (seq-find (lambda (s) (xide-code--language s file)) servers)
      (error "No language server for %s here: there is %s" (file-name-nondirectory file) (xide-code--said servers))))

(defun xide-code--find (servers symbol file line uses then)
  "Ask SERVERS where SYMBOL is defined or, with USES, used.
It is the one in FILE, near LINE, or the one of that name.  Call THEN
with the places, or nil and what there is to tell: a string, or a list
like the one from `xide-code--named'."
  (let ((word (xide-code--word symbol))
        (none (lambda (fmt wrong) (format "%s%s" (format fmt symbol) (if wrong (format ": %s" wrong) "")))))
    (when (string-empty-p word) (error "Name a symbol"))
    (if file
        (xide-code--at (xide-code--for servers file) file word line uses
                       (lambda (places wrong)
                         (funcall then places (and (not places) (funcall none "Nothing found for \"%s\" there" wrong)))))
      (xide-code--named
       servers symbol
       (lambda (found like wrong)
         (pcase found
           ('nil (funcall then nil
                          (if wrong (format "The language server could not look for \"%s\": %s" word wrong)
                            (concat (format "The language server knows no symbol called \"%s\"" word)
                                    (if like (format "; it knows %s" (string-join like ", ")) "")
                                    ".  With `path`, a file in which it occurs, more can be found."))))
           ((guard (not uses)) (funcall then (mapcar #'cadr found) nil))
           (`((,server ,place . ,_))
            (xide-code--at server (car place) word (nth 1 place) t
                           (lambda (places wrong)
                             (funcall then places (and (not places) (funcall none "No uses of \"%s\" found" wrong))))))
           (_ (funcall then nil found))))))))

(defun xide-code--run (agent name args)
  "Answer AGENT's call of NAME with ARGS."
  (pcase-let* ((`(,away . ,servers) (xide-code--servers agent)) (uses (equal name "references"))
               (symbol (alist-get 'symbol args)) (word (xide-code--word symbol))
               (line (let ((n (alist-get 'line args))) (and (integerp n) n))))
    (unless servers (error "No language server runs in the user's editor for this project any more"))
    (if (equal name "diagnostics")
        (if away (error "The language server does not see your worktree, only the project's own folder")
          (xide-code--diagnostics agent servers (xide-code--path-of agent nil (alist-get 'path args))))
      (let ((file (xide-code--path-of agent away (alist-get 'path args))))
        ;; the line is one in its own file
        (when (and away file line)
          (setq line (or (ignore-errors
                           (xide-code--into (xide-code--lines (xide-code--read (xide-agent--path agent (alist-get 'path args))))
                                            (xide-code--lines (xide-code--read file)) line word))
                         line)))
        (xide-code--until
         ;; one that is still reading the project does not know all yet
         (lambda (secs) (or (> secs xide-code-wait) (not (seq-some #'xide-code--busy servers))))
         (lambda ()
           (xide-code--find
            servers symbol file line uses
            (lambda (places said)
              (cond (places (funcall (if uses #'xide-code--references #'xide-code--definition) agent away places word))
                    ((consp said) (xide-code--answer (xide-code--several agent away said symbol)))
                    ;; it may be new in its worktree
                    (away (xide-code--own agent word
                                          (lambda (own) (if own (xide-code--references agent away nil word) (xide-code--answer said)))))
                    (t (xide-code--answer said)))))))))))

(defun xide-code-call (agent name args done)
  "Run AGENT's tool NAME, one of `xide-code--tools', with ARGS, an alist.
Call DONE with (RESULT ERRORP), now or later; not when the turn is over
by then."
  (let* ((gen (xide-agent-gen agent)) (call (list nil nil 0)) timer)
    (setcar call (lambda (text errorp)
                   (setcar call nil)
                   (cancel-timer timer)
                   (mapc #'funcall (nth 1 call))
                   (when (= gen (xide-agent-gen agent))
                     (let ((busy (seq-some #'xide-code--busy (cdr (xide-code--servers agent)))))
                       (funcall done (if busy (format "%s\n\n(The language server is still at it: %s.  It may know more later.)" text busy)
                                       text)
                                errorp)))))
    (setq timer (run-at-time (* 5 xide-code-wait) nil
                             (lambda () (when (car call) (funcall (car call) "The language server has not answered" t)))))
    (let ((xide-code--call call)) (funcall (xide-code--later #'xide-code--run) agent name args))))

(provide 'xide-code)
;;; xide-code.el ends here
