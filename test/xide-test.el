;;; xide-test.el --- Tests for XIDE  -*- lexical-binding: t; -*-

;; Run: make test (see run.el).  In this Emacs alone:
;; emacs -Q --batch -L lisp -l test/xide-test.el -f ert-run-tests-batch-and-exit
;; Every test runs by itself, whichever ran before it.

(require 'ert)

;; A home of their own: yours has your projects and settings, git's too,
;; and what XIDE keeps
(when noninteractive
  (setenv "HOME" (make-temp-file "xide-home" t))
  (setq user-emacs-directory "~/.emacs.d/"))

;; and the same widths and encodings, whatever your locale is
(when noninteractive (set-language-environment "UTF-8"))

;; XIDE loads the last two with their first use.  What they put into a hook
;; is to be there before any test, as `xide-test--afresh' puts hooks back.
(require 'xide)
(require 'xide-check)
(require 'xide-review)

(defvar auth-sources)                   ; loaded with its first use: bound here before that

(defvar xide-test--dir (file-name-directory (or load-file-name buffer-file-name)))
(defvar xide-test--server nil)
(defvar xide-test--port nil)
(defvar xide-test--log nil)

(defun xide-test--wait (pred &optional timeout)
  "Spin the event loop until PRED is non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))) value)
    (while (not (or (setq value (funcall pred)) (>= (float-time) end)))
      (accept-process-output nil 0.05))
    value))

(defun xide-test--start-server ()
  (unless (process-live-p xide-test--server)
    (setq xide-test--log (make-temp-file "xide-mock-log"))
    (let ((process-environment (cons (concat "XIDE_MOCK_LOG=" xide-test--log) process-environment))
          (out ""))
      (setq xide-test--server
            (make-process :name "xide-mock" :noquery t
                          :command (list "python3" "-u" (expand-file-name "mock_server.py" xide-test--dir))
                          :filter (lambda (_p s) (setq out (concat out s)))))
      (xide-test--wait (lambda () (string-match "\\([0-9]+\\)" out)) 10)
      (setq xide-test--port (string-to-number (match-string 1 out))))))

(defvar xide-test--new nil "What this Emacs was like before the first test: see `xide-test--afresh'.")

(defun xide-test--variables ()
  "XIDE's variables and all hooks, as conses of the variable and its value."
  (let (all)
    (mapatoms (lambda (v)
                (when (and (string-match-p "\\`xide-\\|-\\(?:hook\\|functions\\)\\'" (symbol-name v))
                           (default-boundp v) (not (eq v 'xide-test--new)))
                  (push (cons v (xide-test--copy (default-value v))) all))))
    all))

(defun xide-test--copy (value)
  "A copy of VALUE, if a test can change it without setting the variable."
  (cond ((hash-table-p value) (copy-hash-table value))
        ((or (functionp value) (keymapp value)) value)
        (t (copy-tree value))))

(defun xide-test--afresh (&rest _)
  "Put this Emacs back to what it was before the first test.
So a test does not find what others left behind, whichever ran before it."
  (if (not xide-test--new)
      (setq xide-test--new (list (xide-test--variables) (buffer-list) (copy-sequence timer-list)
                                 (copy-sequence timer-idle-list) global-mode-string))
    (pcase-let ((`(,variables ,buffers ,timers ,idle ,mode-line) xide-test--new))
      (dolist (p (process-list))
        (set-process-sentinel p #'ignore)
        (delete-process p))
      (setq timer-list (copy-sequence timers) timer-idle-list (copy-sequence idle)
            global-mode-string mode-line)
      (xide--restore-look)
      (xide--restore-gc-threshold)
      (mapc #'disable-theme custom-enabled-themes)
      (when (fboundp 'auth-source-forget-all-cached) (auth-source-forget-all-cached))
      (let ((ignore-window-parameters t)) (delete-other-windows))
      (pcase-dolist (`(,parameter . ,_) (window-parameters)) (set-window-parameter nil parameter nil))
      (set-window-dedicated-p nil nil)
      (set-window-buffer nil (car buffers))
      (dolist (b (buffer-list))
        (unless (memq b buffers)
          (with-current-buffer b (set-buffer-modified-p nil))
          (let ((kill-buffer-query-functions nil)) (kill-buffer b))))
      (pcase-dolist (`(,variable . ,value) variables) (set-default variable (xide-test--copy value))))))

;; not in the Emacs you work in
(when noninteractive (advice-add 'ert-run-test :before #'xide-test--afresh))

(defun xide-test--free-port ()
  "A port of this machine that nothing uses.
It is none of those that the system hands out itself: another test that
runs meanwhile could get it before it is used here."
  (cl-loop for port = (+ 20000 (random 12000))
           for p = (ignore-errors (make-network-process :name "xide-free-port" :server t :host "127.0.0.1" :service port))
           when p do (delete-process p) and return port))

(defun xide-test--repo ()
  "Create a temp git repo with hello.py."
  (let ((dir (file-name-as-directory (make-temp-file "xide-repo" t))))
    (let ((default-directory dir))
      (with-temp-file "hello.py" (insert "import os\n\ndef answer():\n    x = 0\n    return 1\n"))
      (make-directory "src")
      (with-temp-file "src/util.js" (insert "export function helper() {\n  return 3;\n}\n"))
      (call-process "git" nil nil nil "init" "-q")
      (call-process "git" nil nil nil "add" ".")
      (call-process "git" nil nil nil "-c" "user.email=t@t" "-c" "user.name=t"
                    "commit" "-q" "-m" "init"))
    dir))

(defmacro xide-test--with-env (&rest body)
  "Run BODY with a sandboxed data dir and mock providers.
They answer once `xide-test--start-server' has run: a test that talks to
a model calls it first.  The Claude Code CLI is the mock too, not yours."
  `(let* ((xide-data-directory (file-name-as-directory (make-temp-file "xide-data" t)))
          (xide--agents nil) (xide--active-agent nil)
          (xide-project nil) (xide-projects nil) (xide--state nil)
          (xide--project-focus nil) (xide-list-folded nil)
          (xide-style 'classic)
          (xide-claude-program (expand-file-name "mock_claude.py" xide-test--dir))
          ;; streamed text at once: tests look at the transcript right after
          (xide-chat-stream-delay nil)
          (frame-title-format frame-title-format)
          (xide--usage nil) (xide--usage-loaded t) (xide--usage-unsaved nil)
          (xide-providers
           `((claude-code :name "Claude Code" :protocol claude-code :families t)
             (mockant :name "MockAnt" :protocol anthropic
                      :url ,(format "http://127.0.0.1:%d" (or xide-test--port 0)) :env "XIDE_TEST_KEY"
                      :models ("mock-a"))
             (mockoai :name "MockOAI" :protocol openai
                      :url ,(format "http://127.0.0.1:%d/v1" (or xide-test--port 0)) :env "XIDE_TEST_KEY"
                      :models ("mock-o"))))
          (xide-model-prices '(("mock-a" 1.0 2.0)))
          ;; the phones: answered by this Emacs, without a process of its own
          (xide-remote-relay nil) (xide-remote--notes nil) (xide-remote--tailscale nil)
          (xide-net--reached (make-hash-table :test #'equal))
          (process-environment (cons "XIDE_TEST_KEY=sk-test-123" process-environment)))
     (clrhash xide--key-cache)
     ,@body))

;;;; Unit tests

(ert-deftest xide-test-json-conversion ()
  (let* ((msgs (list (list :role 'user :text "hi")
                     (list :role 'assistant :text "" :calls (list (list :id "t1" :name "read_file"
                                                                       :input '((path . "a")))))
                     (list :role 'tool :results (list (list :id "t1" :name "read_file"
                                                            :content "x" :error t)))
                     (list :role 'user :text "more")))
         (ant (xide--anthropic-messages msgs 'p))
         (oai (xide--openai-messages "sys" msgs)))
    ;; tool_result and following user text are merged into one user message
    (should (= (length ant) 3))
    (should (equal (alist-get 'role (aref ant 2)) "user"))
    (should (= (length (alist-get 'content (aref ant 2))) 2))
    (should (string-match-p "\"is_error\":true" (xide-json-encode ant)))
    (should (= (length oai) 5))
    (should (equal (alist-get 'role (aref oai 3)) "tool"))
    (should (string-match-p "\"arguments\":\"{\\\\\"path\\\\\":\\\\\"a\\\\\"}\""
                            (xide-json-encode oai)))))

(ert-deftest xide-test-empty-input-serializes-as-object ()
  (let ((ant (xide--anthropic-messages
              (list (list :role 'assistant :text "" :calls (list (list :id "t" :name "list_files" :input nil))))
              'p)))
    (should (string-match-p "\"input\":{}" (xide-json-encode ant)))))

(ert-deftest xide-test-symbol-detection ()
  (with-temp-buffer
    (insert "class Foo:\n    def bar(self):\n        x = 1\n        return x\n"
            "func (s *Server) Handle(w http.ResponseWriter) {\n  a := 1\n}\n"
            "(defun my-fn ()\n  (+ 1 2))\n"
            "const go = async (a) => {\n  return a;\n};\n"
            "static int compute(int a, int b) {\n  return a+b;\n}\n")
    (should (equal (xide--enclosing-symbol 3) "bar"))
    (should (equal (xide--enclosing-symbol 6) "Handle"))
    (should (equal (xide--enclosing-symbol 9) "my-fn"))
    (should (equal (xide--enclosing-symbol 11) "go"))
    (should (equal (xide--enclosing-symbol 14) "compute"))))

(ert-deftest xide-test-tools-and-tracking ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "t" :root repo :provider 'mockant :model "mock-a")))
     (should (string-match-p "     5\treturn 1\\|     5\t    return 1"
                             (xide-tool--read-file a '((path . "hello.py")))))
     (should-error (xide-tool--read-file a '((path . "../etc/passwd"))))
     (xide-tool--edit-file a '((path . "hello.py") (old_string . "x = 0")
                               (new_string . "x = 1\n    y = 2") (purpose . "feat A")))
     (should-error (xide-tool--edit-file a '((path . "hello.py") (old_string . "nope")
                                             (new_string . "") (purpose . "p"))))
     (xide-tool--write-file a '((path . "src/new.py") (content . "def created():\n    pass\n")
                                (purpose . "feat A")))
     (let ((pl (gethash "hello.py" (xide-agent-touched a))))
       (should (= (plist-get pl :reads) 1))
       (should (equal (plist-get (car (plist-get pl :edits)) :symbols) '("answer"))))
     (should (equal (xide-agent-features a) '(("feat A" "hello.py" "src/new.py"))))
     (should (equal (xide-agent-focus a) "src/new.py"))
     ;; async grep / list
     (let (res)
       (xide-tool--async a '((pattern . "helper")) "grep" (lambda (r _e) (setq res r)))
       (should (xide-test--wait (lambda () res)))
       (should (string-match-p "src/util.js:1" res)))
     (let (res)
       (xide-tool--async a nil "list_files" (lambda (r _e) (setq res r)))
       (should (xide-test--wait (lambda () res)))
       (should (string-match-p "src/new.py" res))))))

;;;; End-to-end against the mock server

(defun xide-test--run-scenario (provider model)
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "e2e" :root repo :provider provider :model model
                                :mode 'edit))
          (events nil)
          (xide-agent-event-functions
           (cons (lambda (_a ev &rest _) (push ev events)) xide-agent-event-functions)))
     (xide-chat-buffer a)
     (xide-agent-send a "make answer return 2")
     ;; read_file runs without approval, then edit_file needs approval
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting))))
     (should (equal (plist-get (xide-agent-pending-call a) :name) "edit_file"))
     (should (string-match-p "return 1" (with-temp-buffer
                                          (insert-file-contents (expand-file-name "hello.py" repo))
                                          (buffer-string))))
     (xide-agent-approve a)
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done))))
     (should (string-match-p "return 2" (with-temp-buffer
                                          (insert-file-contents (expand-file-name "hello.py" repo))
                                          (buffer-string))))
     ;; history: user, assistant(read), tool, assistant(edit), tool, assistant(final)
     (should (equal (mapcar (lambda (m) (plist-get m :role)) (xide-agent-messages a))
                    '(user assistant tool assistant tool assistant)))
     (should (equal (xide-agent-features a) '(("fix return value" "hello.py"))))
     (should (> (xide-agent-tokens-out a) 0))
     (should (memq 'approval events))
     ;; transcript got the streamed text
     (with-current-buffer (xide-chat-buffer a)
       (let ((transcript (buffer-substring-no-properties (point-min) xide-chat--out)))
         (should (string-match-p "Done: answer() now returns 2" transcript))
         (should (string-match-p "✔ approved +✎ Edit +hello\\.py" transcript)))
       ;; input area stays empty and editable
       (should (equal (xide-chat--input-text) ""))
       (with-current-buffer (xide-chat-input-buffer a)
         (goto-char (point-max))
         (insert "next"))
       (should (equal (xide-chat--input-text) "next")))
     ;; panels render without error
     (setq xide--active-agent a)
     (xide-git-refresh repo)
     (should (xide-test--wait (lambda () (xide-git-data repo))))
     (xide-map-load repo)
     (should (xide-test--wait (lambda () (gethash repo xide-map--files))))
     (dolist (p '(agents models git map))
       (xide-render-panel p)
       (with-current-buffer (xide-panel-buffer p)
         (should-not (string-match-p "render error" (buffer-string)))))
     (with-current-buffer (xide-panel-buffer 'map)
       (should (string-match-p "◆ fix return value" (buffer-string)))
       (should (string-match-p "ƒ answer" (buffer-string))))
     (with-current-buffer (xide-panel-buffer 'git)
       (should (string-match-p "hello.py ◂ai" (buffer-string))))
     (with-current-buffer (xide-panel-buffer 'agents)
       (should (string-match-p "e2e" (buffer-string))))
     (should (string-match-p "flowchart LR" (xide-map-mermaid a)))
     ;; persistence round trip
     (xide-agent-save a)
     (setq xide--agents nil)
     (xide-agent-load-all (xide-agent-home a))
     (let ((b (car xide--agents)))
       (should (equal (xide-agent-name b) "e2e"))
       (should (= (length (xide-agent-messages b)) 6))
       (should (gethash "hello.py" (xide-agent-touched b))))
     a)))

(ert-deftest xide-test-e2e-anthropic ()
  (let ((a (xide-test--run-scenario 'mockant "mock-a")))
    ;; replayed thinking blocks keep their signature; key sent in header
    (let* ((lines (with-temp-buffer (insert-file-contents xide-test--log)
                                    (split-string (buffer-string) "\n" t)))
           (last (json-parse-string (car (last lines)) :object-type 'alist)))
      (should (string-match-p "sig123" (car (last lines))))
      (should (equal (alist-get 'x-api-key (alist-get 'headers last)) "sk-test-123"))
      (should (alist-get 'cache_control (alist-get 'body last))))
    (should (> (xide-agent-cost a) 0))))

(ert-deftest xide-test-e2e-openai ()
  (xide-test--run-scenario 'mockoai "mock-o"))

(ert-deftest xide-test-calls-without-an-id ()
  "The calls of one answer stay apart, and each has an id, whatever is left out.
Gemini gave neither an index nor an id: two calls were one, read_fileread_file."
  (let* ((calls (lambda (&rest chunks)
                  (let* ((begun nil)
                         (stream (xide--openai-assembler
                                  (list :text #'ignore :thinking #'ignore :tool-start (lambda (n) (push n begun))))))
                    (dolist (c chunks)
                      (funcall (car stream)
                               (xide-json-decode (format "{\"choices\":[{\"index\":0,\"delta\":{\"tool_calls\":[%s]}}]}" c))))
                    (let ((out (plist-get (funcall (cdr stream)) :calls)))
                      (should (equal (reverse begun) (mapcar (lambda (c) (plist-get c :name)) out)))
                      out))))
         (said (lambda (out) (mapcar (lambda (c) (cons (plist-get c :name) (cdar (plist-get c :input)))) out)))
         (ids (lambda (out) (mapcar (lambda (c) (plist-get c :id)) out)))
         (whole "{\"id\":\"\",\"type\":\"function\",\"function\":{\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"%s\\\"}\"}}")
         (a (format whole "a.py")) (b (format whole "b.py")))
    ;; one after the other, and together
    (dolist (out (list (funcall calls a b) (funcall calls (concat a "," b))))
      (should (equal (funcall said out) '(("read_file" . "a.py") ("read_file" . "b.py"))))
      (should-not (member "" (funcall ids out)))
      (should-not (member nil (funcall ids out)))
      (should (= (length (seq-uniq (funcall ids out))) 2)))
    ;; in pieces: what comes empty later does not take away what was given
    (let ((out (funcall calls
                        "{\"index\":0,\"id\":\"one\",\"function\":{\"name\":\"grep\",\"arguments\":\"\"}}"
                        "{\"index\":1,\"id\":\"two\",\"function\":{\"name\":\"grep\",\"arguments\":\"{\\\"pat\"}}"
                        "{\"index\":0,\"id\":\"\",\"function\":{\"name\":\"\",\"arguments\":\"{\\\"pattern\\\":\\\"x\\\"}\"}}"
                        "{\"index\":1,\"id\":null,\"function\":{\"arguments\":\"tern\\\":\\\"y\\\"}\"}}")))
      (should (equal (funcall said out) '(("grep" . "x") ("grep" . "y"))))
      (should (equal (funcall ids out) '("one" "two"))))
    ;; nor is a further piece without an index a call of its own
    (let ((out (funcall calls "{\"id\":\"one\",\"function\":{\"name\":\"grep\"}}"
                        "{\"function\":{\"arguments\":\"{\\\"pat\"}}"
                        "{\"function\":{\"arguments\":\"tern\\\":\\\"x\\\"}\"}}")))
      (should (equal (funcall said out) '(("grep" . "x"))))
      (should (equal (funcall ids out) '("one"))))))

(ert-deftest xide-test-http-error ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "err" :root repo :provider 'mockant :model "mock-error")))
     (xide-agent-send a "hi")
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'error))))
     (should (string-match-p "401" (xide-agent-detail a))))))

(ert-deftest xide-test-stop-and-deny ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "s" :root repo :provider 'mockant :model "mock-a")))
     (xide-agent-send a "go")
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting))))
     ;; typing a new message instead of approving rejects the edit
     (xide-agent-send a "never mind, do not change it")
     (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done)))))
     (xide-agent-stop a)
     (should (eq (xide-agent-status a) 'stopped))
     ;; history stays well-formed: every assistant tool call has a result
     (let ((msgs (xide-agent-messages a)))
       (cl-loop for (m next) on msgs
                when (plist-get m :calls)
                do (should (eq (plist-get next :role) 'tool)))))))

(ert-deftest xide-test-stop-gives-back ()
  "What you wrote an agent at work, and it has not read, is yours again when
you stop it.  A report waits for the end of its next turn."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'claude-code :model "default" :mode 'edit))
           (box (lambda () (with-current-buffer (xide-chat-input-buffer a) (xide-chat--input-text))))
           (at (lambda () (with-current-buffer (xide-chat-input-buffer a) (- (point) xide-chat--input))))
           (shown (lambda () (with-current-buffer (xide-chat-buffer a) (buffer-substring-no-properties (point-min) (point-max)))))
           (starts (lambda ()
                     (xide-agent-send a "stall: wait")
                     (should (xide-test--wait (lambda () (not (string-empty-p (xide-agent-text-so-far a)))) 10))))
           (dev '(:id "d1" :name "phone" :control t)) (answers nil))
      ;; its chat was not shown yet
      (funcall starts)
      (xide-agent-reply a "first\nof two")
      (xide-agent-send a "chat: a report" t)
      (xide-agent-reply a "second")
      (should (equal (plist-get (xide-remote--agent a) :queued) ["first\nof two" "chat: a report" "second"]))
      (xide-agent-stop a)
      (should (equal (funcall box) "first\nof two\n\nsecond"))
      (should (= (funcall at) (length (funcall box))))
      (should (equal (xide-agent-inputs a) '(("chat: a report" . t))))
      (should (equal (plist-get (xide-remote--agent a) :queued) ["chat: a report"]))
      (should (string-match-p "back in the input box" (funcall shown)))
      ;; it goes ahead of what you write there, and the cursor stays in that
      (with-current-buffer (xide-chat-input-buffer a)
        (delete-region xide-chat--input (point-max))
        (insert "a draft")
        (backward-char 2))
      (funcall starts)
      (xide-agent-reply a "third")
      (should (string-match-p "Queued (2) - sent when its turn ends: third" (funcall shown)))
      (xide-agent-stop a)
      (should (equal (funcall box) "third\n\na draft"))
      (should (= (funcall at) (length "third\n\na dra")))
      ;; stopped from a phone, it goes back to that one: not to a page that cannot take it
      (cl-letf (((symbol-function 'xide-remote--log) #'ignore)
                ((symbol-function 'xide-remote--send-json) (lambda (_n code obj) (push (cons code obj) answers))))
        (funcall starts)
        (xide-agent-reply a "fourth")
        (xide-remote--agent-action 1 dev a "stop" '((back . t)))
        (should (equal (pop answers) '(200 :ok t :unsent "fourth")))
        (should (equal (funcall box) "third\n\na draft"))
        (should (string-match-p "back in the box on phone: fourth" (funcall shown)))
        (funcall starts)
        (xide-agent-reply a "fifth")
        (xide-remote--agent-action 1 dev a "stop" nil)
        (should (equal (pop answers) '(200 :ok t :unsent "")))
        (should (equal (funcall box) "fifth\n\nthird\n\na draft")))
      ;; nothing but the report was still to be read: it follows the next turn
      (xide-agent-send a "chat: go on")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (equal (seq-filter (lambda (s) (string-match-p "go on\\|report" s)) (xide-subagent--user-texts a))
                     '("chat: go on" "chat: a report")))
      (should-not (xide-agent-inputs a))
      ;; an agent that goes takes it along
      (funcall starts)
      (xide-agent-reply a "sixth")
      (xide-agent--halt (list a))
      (should (eq (xide-agent-status a) 'stopped))
      (should (string-prefix-p "fifth" (funcall box)))))))

(ert-deftest xide-test-report-is-no-answer ()
  "A report does not answer what an agent on an API asks you: it comes after."
  (xide-test--start-server)
  (xide-test--with-env
   (let ((a (xide-agent-create :name "s" :root (xide-test--repo) :provider 'mockant :model "mock-a" :mode 'yolo)))
     (setf (xide-agent-status a) 'working
           (xide-agent-queue a) (list (list :id "q" :name "ask_user" :input '((question . "Which port?")))))
     (xide-agent--next-tool a)
     (xide-agent-send a "a report" t)
     (should (eq (xide-agent-status a) 'waiting))
     (should (equal (xide-agent-asked a) "Which port?"))
     (xide-agent-reply a "8765")
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
     (should (equal (xide-subagent--user-texts a) '("8765" "a report"))))))

(ert-deftest xide-test-resume-api ()
  "A stopped API agent carries on, its history well-formed; others are refused."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "s" :root repo :provider 'mockant :model "mock-a")))
     ;; never asked anything: nothing to continue
     (should-error (xide-resume a) :type 'user-error)
     (xide-agent-send a "go")
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting))))
     (should-error (xide-resume a) :type 'user-error)
     (xide-agent-stop a)
     (should (xide-agent-resumable-p a))
     (xide-resume a)
     (should (eq (xide-agent-status a) 'working))
     (let ((m (car (last (xide-agent-messages a)))))
       (should (eq (plist-get m :role) 'user))
       (should (equal (plist-get m :text) xide-resume-prompt)))
     (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done)))))
     (cl-loop for (m next) on (xide-agent-messages a)
              when (and (plist-get m :calls) next)
              do (should (eq (plist-get next :role) 'tool)))
     ;; from the phone: only a stopped one
     (let (answer)
       (cl-letf (((symbol-function 'xide-remote--log) #'ignore)
                 ((symbol-function 'xide-remote--send-json) (lambda (_n code _o) (setq answer code)))
                 ((symbol-function 'xide-remote--error) (lambda (_n code _text) (setq answer code))))
         (xide-agent-stop a)
         (xide-remote--agent-action 1 nil a "resume" nil)
         (should (equal answer 200))
         (should (eq (xide-agent-status a) 'working))
         (xide-remote--agent-action 2 nil a "resume" nil)
         (should (equal answer 409))))
     (xide-agent-stop a))))

(ert-deftest xide-test-resume-claude ()
  "T on a stopped Claude Code agent goes on in the same session, and the
fleet, the input box and the phone offer it only then."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit))
           (hints (lambda () (with-current-buffer (xide-chat-input-buffer a)
                               (substring-no-properties (xide-chat--composer-hints 200)))))
           (card (lambda () (with-temp-buffer (xide-list--cockpit-card a a) (buffer-string)))))
      (xide-chat-buffer a)
      (xide-agent-send a "stall: write the report")
      (should (xide-test--wait (lambda () (xide-agent-session a)) 10))
      (should-not (string-match-p "Continue" (funcall hints)))
      (should (eq (plist-get (xide-remote--agent a) :resumable) :false))
      (let ((session (xide-agent-session a)))
        (xide-agent-stop a)
        (should (string-match-p "C-c C-r.*Continue" (funcall hints)))
        (should (string-match-p "stopped by user.*continue" (funcall card)))
        (should (eq (plist-get (xide-remote--agent a) :resumable) t))
        (cl-letf (((symbol-function 'xide-list--agent-at-point) (lambda () a)))
          (call-interactively (lookup-key xide-list-mode-map "T")))
        (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done))) 10))
        (should (equal (xide-agent-session a) session))
        (should (equal (cadr (member "--resume" (nth 1 (xide-test--claude-runs log)))) session))
        (should-not (string-match-p "Continue" (funcall hints))))
      (xide-agent-stop a)
      ;; stopped before there was a session: the request itself goes again
      (let ((b (xide-agent-create :name "early" :root repo :provider 'claude-code :model "default"
                                  :mode 'edit)))
        (xide-agent-send b "chat: hello")
        (xide-agent-stop b)
        (should-not (xide-agent-session b))
        (with-current-buffer (xide-chat-buffer b) (call-interactively (key-binding (kbd "C-c C-r"))))
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done)) 10))
        (should (equal (mapcar (lambda (m) (plist-get m :text)) (xide-agent-messages b))
                       '("chat: hello" "chat: hello" "turn 1 of this session"))))))))

(ert-deftest xide-test-stopped-unheard ()
  "What a stop keeps Claude Code from reading reaches it with what comes next."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((a (xide-agent-create :name "cc" :root (xide-test--repo) :provider 'claude-code :model "default"
                                 :mode 'edit))
           (told nil) (send (symbol-function 'xide-cc--send))
           (turn (lambda (what) (xide-agent-send a what)
                   (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10)))))
      (cl-letf (((symbol-function 'xide-net-probe) #'ignore)
                ((symbol-function 'xide-cc--send)
                 (lambda (agent obj)
                   (when (equal (alist-get 'type obj) "user") (push (xide-alist-path obj 'message 'content) told))
                   (funcall send agent obj))))
        (funcall turn "chat: one")
        ;; stopped at once: its session does not have it
        (xide-agent-send a "chat: two")
        (xide-agent-stop a)
        (funcall turn "and three")
        (should (equal (car told) "chat: two\n\nand three"))
        ;; stopped twice
        (dolist (s '("chat: four" "five")) (xide-agent-send a s) (xide-agent-stop a))
        (funcall turn "six")
        (should (equal (car told) "chat: four\n\nfive\n\nsix"))
        ;; T has it sent once, and nothing about going on
        (xide-agent-send a "chat: seven")
        (xide-agent-stop a)
        (xide-agent-resume a)
        (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
        (should (equal (car told) "chat: seven"))
        ;; so does saying the same again; a slash command goes by itself
        (dolist (s '("chat: eight" "and more")) (xide-agent-send a s) (xide-agent-stop a))
        (funcall turn "/cost")
        (should (equal (car told) "/cost"))
        (funcall turn "and more")
        (should (equal (car told) "chat: eight\n\nand more"))
        ;; read, and then stopped: the session has it
        (xide-agent-send a "stall: nine")
        (should (xide-test--wait (lambda () (string-match-p "Starting" (xide-agent-text-so-far a))) 10))
        (xide-agent-stop a)
        (funcall turn "chat: ten")
        (should (equal (car told) "chat: ten"))
        ;; the network was gone: what carries on with the turn is no message of yours
        (xide-agent-send a "net: write the report")
        (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
        (xide-cc-continue a)
        (should (xide-test--wait (lambda () (equal (car told) xide-net-continue-prompt)) 10))
        (xide-agent-stop a)
        (funcall turn "chat: eleven")
        (should (equal (car told) "chat: eleven"))
        ;; the session is gone, too: all of it goes to the new one
        (xide-agent-send a "chat: twelve")
        (xide-agent-stop a)
        (let ((process-environment (cons (concat "XIDE_MOCK_GONE=" (xide-agent-session a)) process-environment)))
          (funcall turn "thirteen"))
        (should (equal (seq-take told 2) '("chat: twelve\n\nthirteen" "chat: twelve\n\nthirteen"))))))))

(ert-deftest xide-test-resume-mission ()
  "T on an agent of a mission under way carries the mission on; once the
mission is over, a stopped agent of it goes on by itself."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (p (xide-agent-create :name "m" :root repo :provider 'mockant :model "mock-a"))
          (w (xide-agent-create :name "w" :root repo :provider 'mockant :model "mock-a"))
          calls)
     (setf (xide-agent-mission p) (list :status 'building)
           (xide-agent-parent w) (xide-agent-id p)
           (xide-agent-messages w) (list (list :role 'user :text "go"))
           (xide-agent-status w) 'stopped)
     (cl-letf (((symbol-function 'xide-mission-resume) (lambda (x) (push (list 'mission x) calls)))
               ((symbol-function 'xide-agent-resume) (lambda (x) (push (list 'agent x) calls))))
       (xide-resume w)
       (setf (xide-agent-mission p) (list :status 'done))
       (xide-resume w))
     (should (equal calls (list (list 'agent w) (list 'mission p)))))))

(ert-deftest xide-test-fold-panels ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil)
          (a (xide-agent-create :name "fold" :root repo :provider 'mockant :model "mock-a")))
     (delete-other-windows)
     (xide)
     (xide-select-agent a)
     (xide--flush)
     (let* ((w (xide--panel-window 'git))
            (before (window-total-height w)))
       (xide-toggle-fold 'git)
       (should (xide-panel-folded-p 'git))
       (should (= (window-total-height (xide--panel-window 'git)) xide--folded-height))
       (should (> (window-total-height (xide--panel-window 'chat)) before))
       (with-selected-window (xide--panel-window 'git)
         (let ((bar (xide-ui-panel-header 'git "GIT" 'lime)))
           (should (string-match-p "▸" bar))
           (should (eq (get-text-property 3 'local-map bar) xide-ui-header-map))))
       (xide-toggle-fold 'git)
       (should-not (xide-panel-folded-p 'git))
       (should (> (window-total-height (xide--panel-window 'git)) xide--folded-height)))
     ;; the always-on roster folds too (it just cannot be hidden)
     (xide-toggle-fold 'agents)
     (with-current-buffer (xide-panel-buffer 'agents)
       (should (string-match-p "fold" (buffer-string))))
     (xide-toggle-fold 'agents)
     (xide-quit))))

(ert-deftest xide-test-folded-beside-one-that-goes ()
  "A folded panel keeps its height, but not from the one beside it that goes:
Emacs could not delete that one's window then, whoever asked."
  (dolist (style '(classic cockpit))
    (xide-test--with-env
     (let ((xide-style style) (xide-cockpit-left-width 34) (all '(git map models)))
       (xide-test--with-layout
        (dolist (n all) (unless (xide--panel-window n) (xide-toggle-panel n)))
        (dolist (n (cons 'agents all)) (unless (xide-panel-folded-p n) (xide-toggle-fold n)))
        ;; its key, C-x 0 and q in it
        (dolist (go (list #'xide-toggle-panel (lambda (n) (delete-window (xide--panel-window n)))
                          (lambda (n) (quit-window nil (xide--panel-window n)))))
          (dolist (n all)
            (funcall go n)
            (should-not (xide--panel-window n)))
          (dolist (n all) (xide--toggle-panel-1 n)))
        ;; what is left is folded still, where another one has the room
        (xide-toggle-fold 'map)
        (let ((kept 'none))
          ;; (only in a real window does Emacs fail where one keeps its height)
          (xide--pinned-delete-window
           (lambda (w)
             (setq kept (seq-filter (lambda (n) (window-preserved-size (xide--panel-window n))) '(agents models map)))
             (delete-window w))
           (xide--panel-window 'models))
          (should-not kept))
        (should (= (window-total-height (xide--panel-window 'agents)) xide--folded-height))
        (should (> (window-total-height (xide--panel-window 'map)) xide--folded-height))
        ;; the HUD has no keys: C-x o does not stop there, and a click leaves you where you are
        (let ((hud (xide--panel-window 'hud)))
          (should (eq (and hud t) (eq style 'cockpit)))
          (should (or (not hud) (window-parameter hud 'no-other-window))))
        (should (eq (lookup-key xide-hud-mode-map [mouse-1]) #'ignore)))))))

(ert-deftest xide-test-waiting-pinned ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil)
          (a (xide-agent-create :name "calm" :root repo :provider 'mockant :model "mock-a"))
          (b (xide-agent-create :name "needy" :root repo :provider 'mockant :model "mock-a")))
     (delete-other-windows)
     (xide)
     (xide-select-agent a)
     (xide--flush)
     (let ((w (xide--panel-window 'agents)))
       (with-selected-window w (goto-char (point-max)) (set-window-start w (line-beginning-position)))
       (setf (xide-agent-status b) 'waiting)
       (xide-render-panel 'agents)
       (with-current-buffer (xide-panel-buffer 'agents)
         (let ((txt (buffer-string)))
           ;; the logo stays first; the waiting agent comes right after it,
           ;; above every other card
           (should (string-match-p "NEEDS YOU 1" txt))
           (should (string-match-p (concat "⌂ " (regexp-quote (xide-project-name))) txt))
           (should (< (string-search "⌂" txt) (string-search "NEEDS YOU" txt)))
           (should (< (string-search "needy" txt) (string-search "calm" txt)))))
       ;; a newly waiting agent scrolls the roster back to the top
       (should (= (window-start w) 1)))
     (setf (xide-agent-status b) 'idle)
     (xide-quit))))

(ert-deftest xide-test-send-region ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil)
          (other (xide-agent-create :name "other" :root repo :provider 'mockant :model "mock-a"))
          (a (xide-agent-create :name "reviewer" :root repo :provider 'mockant :model "mock-a"
                                :mode 'edit)))
     (delete-other-windows)
     (xide-select-agent other)
     (with-current-buffer (find-file-noselect (expand-file-name "hello.py" repo))
       (goto-char (point-min)) (forward-line 2)
       (let ((beg (point)))
         (goto-char (point-max))
         ;; send: goes to the chosen agent, which becomes the focused one
         (xide-send-region beg (point) a "Why does it return 1?")
         (should (eq (xide-active-agent) a))
         (let ((msg (plist-get (car (xide-agent-messages a)) :text)))
           (should (string-prefix-p "Why does it return 1?" msg))
           (should (string-match-p "File: hello.py (lines 3-5)" msg))
           (should (string-match-p "```python\ndef answer():\n    x = 0\n    return 1\n```" msg)))
         (should-not (xide-agent-messages other))
         (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done)))))
         (xide-agent-stop a)
         ;; C-u variant: lands in the chat input instead of being sent
         (xide-send-region beg (point) other "" t)
         (should-not (xide-agent-messages other))
         (with-current-buffer (xide-chat-buffer other)
           (should (string-match-p "File: hello.py (lines 3-5)" (xide-chat--input-text))))))
     (xide-quit))))

(defun xide-test--lines (table)
  "What `completing-read' lists for TABLE: an alist of (LINE . NAME)."
  (let ((names (all-completions "" table))
        (shown (completion-metadata-get (completion-metadata "" table nil) 'affixation-function)))
    (mapcar (lambda (row) (cons (concat (nth 1 row) (car row) (nth 2 row)) (car row)))
            (if shown (funcall shown names) (mapcar #'list names)))))

(defun xide-test--pick (rx)
  "A `completing-read' stand-in choosing the candidate whose line matches RX."
  (lambda (_prompt table &rest _)
    (or (cdr (seq-find (lambda (line) (string-match-p rx (car line))) (xide-test--lines table)))
        (error "No candidate matches %s" rx))))

(ert-deftest xide-test-branch-picker ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (top (xide--repo-top repo))
          (main (xide--git repo "rev-parse" "--abbrev-ref" "HEAD"))
          (xide-worktree-directory (make-temp-file "xide-wt" t)))
     (xide--git repo "branch" "old-work")
     ;; the checked-out branch is worked on in place
     (cl-letf (((symbol-function 'completing-read) (xide-test--pick (concat "^● " main " "))))
       (should (equal (xide--read-branch top) (list top main nil))))
     ;; an existing branch that is not checked out gets its own worktree
     (cl-letf (((symbol-function 'completing-read) (xide-test--pick "^○ old-work ")))
       (pcase-let ((`(,make ,br ,created) (xide--read-branch top)))
         (should (equal br "old-work"))
         (should created)
         ;; made once every question is answered, not before
         (should-not (directory-files xide-worktree-directory nil "xide"))
         (let ((dir (funcall make)))
           (should (equal (xide--git dir "rev-parse" "--abbrev-ref" "HEAD") "old-work"))
           ;; git writes its files in the background
           (should-not (xide--made-now dir))
           (should (file-exists-p (expand-file-name "hello.py" dir))))))
     ;; ...and once it is checked out there, picking it again reuses that worktree
     (cl-letf (((symbol-function 'completing-read) (xide-test--pick "^● old-work .*in worktree")))
       (should-not (nth 2 (xide--read-branch top)))
       ;; you deleted its folder, which git still counts: it gets another
       (delete-directory (car (xide--read-branch top)) t))
     (cl-letf (((symbol-function 'completing-read) (xide-test--pick "^○ old-work ")))
       (let ((dir (funcall (car (xide--read-branch top)))))
         (should (equal (xide--git dir "rev-parse" "--abbrev-ref" "HEAD") "old-work"))))
     ;; a new branch: name it, branch it off the current one
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt cands &rest _)
                  (if (string-prefix-p "Branch (" prompt) "+ new branch (own worktree)" main)))
               ((symbol-function 'read-string) (lambda (&rest _) "feat/login")))
       (pcase-let* ((`(,make ,br ,created) (xide--read-branch top)) (dir (funcall make)))
         (should (equal br "feat/login"))
         (should created)
         (should (equal (xide--git dir "rev-parse" "--abbrev-ref" "HEAD") "feat/login"))
         ;; an agent there knows its project and branch
         (let ((a (xide-new-agent dir br)))
           (should (equal (xide-agent-place a)
                          (cons (file-name-nondirectory (directory-file-name top)) "feat/login")))
           (xide-quit)))))))

(ert-deftest xide-test-branch-picker-anywhere ()
  "Branches as they are before the first commit, on none, in a clone, in a
bare repository and beside a tag of the same name."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (tmp (xide-dir (make-temp-file "xide-any" t)))
          (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD"))
          (xide-worktree-directory (expand-file-name "made" tmp))
          (at (lambda (name) (file-name-as-directory (expand-file-name name tmp))))
          (asked nil)
          ;; what is read for TOP when you pick the line that matches RX
          (pick (lambda (top rx)
                  (setq asked nil)
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (_prompt cands _pred _must _init _hist &optional default)
                               (setq asked (list (mapcar #'car (xide-test--lines cands)) default))
                               (funcall (xide-test--pick rx) nil cands))))
                    (xide--read-branch top))))
          (made (lambda (place) (let ((dir (funcall (car place)))) (should (nth 2 place)) (should-not (xide--made-now dir)) dir))))
     ;; before the first commit there is only the folder itself
     (make-directory (funcall at "new"))
     (xide-test--git (funcall at "new") "init" "-q")
     (xide-test--git (funcall at "new") "symbolic-ref" "HEAD" "refs/heads/主干")
     (should (equal (funcall pick (funcall at "new") "x") (list (funcall at "new") "主干" nil)))
     (should-not asked)
     ;; its name is read as git writes it, whatever you write yourself
     (with-coding-priority '(chinese-gbk)
       (should (equal (xide-git--branch (funcall at "new")) "主干")))
     ;; so on a branch that begins anew
     (xide-test--git repo "branch" "side")
     (xide-test--git repo "checkout" "-q" "--orphan" "pages")
     (should (equal (funcall pick repo "x") (list repo "pages" nil)))
     (should-not asked)
     ;; on none you are asked
     (xide-test--git repo "checkout" "-q" "-f" "--detach" base)
     (should (equal (xide--git (funcall made (funcall pick repo "^○ side ")) "rev-parse" "--abbrev-ref" "HEAD") "side"))
     (should (equal (cadr asked) "+ new branch (own worktree)"))
     ;; a remote's branch that is here already is not listed twice
     (xide-test--git repo "branch" "far/away")
     (xide-test--git repo "checkout" "-q" base)
     (xide-test--git repo "clone" "-q" "." (funcall at "clone"))
     (xide-test--git (funcall at "clone") "tag" "origin/far/away")
     (let ((dir (funcall made (funcall pick (funcall at "clone") "^☁ origin/far/away "))))
       (should (equal (mapcar (lambda (l) (string-join (seq-take (split-string l) 2) " ")) (cdar asked))
                      (list (concat "● " base) "☁ origin/far/away" "☁ origin/side")))
       (should (string-match-p " checked out .* init\\'" (cadar asked)))
       (should (equal (cadr asked) base))
       (should (equal (xide--git dir "rev-parse" "--symbolic-full-name" "HEAD" "@{upstream}")
                      "refs/heads/far/away\nrefs/remotes/origin/far/away")))
     ;; in a bare repository no branch is checked out, whatever its HEAD says
     (dolist (bare '("bare.git" "hidden/.git"))
       (xide-test--git repo "clone" "-q" "--bare" "." (funcall at bare))
       (let* ((top (funcall at (string-remove-suffix "/.git" bare))) (dir (funcall made (funcall pick top (concat "^○ " base " ")))))
         (should-not (file-equal-p dir top))
         (should (file-exists-p (expand-file-name "hello.py" dir)))
         ;; once it is, you work there
         (should (equal (seq-take (funcall pick top (concat "^● " base " ")) 3) (list dir base nil)))))
     ;; a new branch starts from the branch, not from a tag with its name
     (xide-test--git repo "tag" base)
     (xide-test--git repo "commit" "-q" "--allow-empty" "-m" "later")
     (cl-letf (((symbol-function 'completing-read) (lambda (prompt &rest _) (if (string-prefix-p "Branch (" prompt) "+ new branch (own worktree)" base)))
               ((symbol-function 'read-string) (lambda (&rest _) "fresh")))
       (let ((dir (funcall made (xide--read-branch repo))))
         (should (equal (xide--git dir "log" "-1" "--format=%s") "later"))
         (should (equal (xide-git--branch dir) "fresh")))))))

(defun xide-test--gate (gate)
  "Shell code that waits for the file GATE; for good, were its folder to go."
  (format "while [ ! -e '%s' ] && [ -d '%s' ]; do sleep 0.02; done"
          gate (directory-file-name (file-name-directory gate))))

(defmacro xide-test--with-gate (&rest body)
  "BODY in a repository, REPO, on branch BASE, where git waits for OPEN.
Until (funcall OPEN), it does not finish a worktree; with an argument
that is what it finds wrong with one of the files."
  `(let* ((repo (xide-dir (xide-test--repo)))
          (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
          (open (lambda (&optional wrong) (write-region (or wrong "") nil gate nil 'silent)))
          (xide-worktree-directory (make-temp-file "xide-wts" t))
          (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))
     (xide-test--write repo ".gitattributes" "gated.txt filter=gate\n" "gated.txt" "through\n")
     (xide-test--git repo "add" ".")
     (xide-test--git repo "commit" "-qm" "gated")
     (xide-test--git repo "config" "filter.gate.required" "true")
     (xide-test--git repo "config" "filter.gate.clean" "cat")
     (xide-test--git repo "config" "filter.gate.smudge"
                     (format "%s; if [ -s '%s' ]; then cat '%s' >&2; exit 1; fi; cat"
                             (xide-test--gate gate) gate gate))
     (setq xide-project repo xide-projects (list repo))
     ,@body))

(ert-deftest xide-test-worktree-in-background ()
  "An agent is there before git has written its worktree: what you tell it
waits for the files, and until then nobody asks git about them."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-gate
    ;; what is without src/ has the name of a branch, too
    (let ((process-environment (append xide-test--somebody process-environment)))
      (xide-test--git repo "tag" "side" (xide--git repo "commit-tree" "-m" "bare" (xide--git repo "hash-object" "-w" "-t" "tree" "--stdin"))))
    (let* ((make (lambda (branch) (xide--worktree-make repo (xide--new-worktree-dir repo branch) branch base)))
           (agent (lambda (branch)
                    (let ((dir (funcall make branch)))
                      (xide-agent-create :name branch :root dir :worktree dir :home repo :branch branch
                                         :provider 'claude-code :mode 'auto))))
           (a (funcall agent "side")) (dir (xide-agent-root a)) told)
      (xide-select-agent a)
      ;; git is at it: the name and the branch are taken
      (should (xide--making (expand-file-name "src/" dir)))
      (should (equal (xide-git--head dir) "side"))
      (should-not (equal (xide--new-worktree-dir repo "side") (directory-file-name dir)))
      (should (equal (xide--home-in dir (expand-file-name "src/" repo)) (expand-file-name "src/" dir)))
      (xide--when-made dir (lambda (err) (push (or err 'there) told)))
      ;; it would call every file deleted
      (xide-git-refresh dir)
      (xide-git-refresh-soon dir 0)
      (switch-to-buffer (xide-panel-buffer 'map t))
      (xide--flush)
      (should (string-match-p "indexing…" (buffer-string)))
      (should-not (or (xide-git--reading-p dir) (gethash dir xide-git--stale) (gethash dir xide-map--loading)))
      (let ((xide-cc--ahead-soon nil))
        (xide-cc-writing a)
        (should-not xide-cc--ahead-soon))
      (xide-agent-send a "chat: one")
      (should (eq (xide-agent-status a) 'working))
      (should (string-match-p "worktree" (xide-agent-detail a)))
      ;; stopped meanwhile, that is over; the next message waits again
      (xide-agent-stop a)
      (xide-agent-send a "chat: two")
      (should-not (xide-test--wait (lambda () (or told (xide-agent-proc a))) 0.2))
      (funcall open)
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done))))
      (should (equal told '(there)))
      ;; Claude Code had not heard of the first one either
      (should (equal (xide-cc--get a :turn-text) "chat: one\n\nchat: two"))
      ;; and the map shows its files
      (should (xide-test--wait (lambda () (xide--flush) (string-match-p "gated\\.txt" (buffer-string)))))
      (should (string-match-p "turn 1\\b" (xide-agent-last-report a)))
      (should (equal (xide-test--text "gated.txt" dir) "through\n"))
      (should-not (xide--making dir))
      ;; its folder is gone: made again from its branch
      (delete-directory dir t)
      (xide-agent-send a "chat: three")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done))))
      (should (string-match-p "turn 2\\b" (xide-agent-last-report a)))
      (should (equal (xide-git--head dir) "side"))
      (should (equal (xide-test--text "gated.txt" dir) "through\n"))
      ;; git fails on the way: the message says why, and can be sent again
      (delete-file gate)
      (let* ((b (funcall agent "other")) (dir (xide-agent-root b)))
        (xide-agent-send b "chat: one")
        (funcall open "no such object\n")
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'error))))
        (should (string-match-p "\\`git worktree failed: no such object error: " (xide-agent-detail b)))
        (should-not (file-exists-p dir))
        (funcall open)
        (xide-agent-resume b)
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done))))
        (should (string-match-p "turn 1\\b" (xide-agent-last-report b)))
        ;; it has a session now, which does not know what git kept from it
        (delete-file gate)
        (delete-directory dir t)
        (xide-agent-send b "chat: two")
        (funcall open "no such object\n")
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'error))))
        (funcall open)
        (xide-agent-resume b)
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done))))
        (should (equal (xide-cc--get b :turn-text) "chat: two")))
      ;; what is wrong from the start is an error, and leaves nothing
      (let ((new (xide--new-worktree-dir repo "x")))
        (should (string-match-p "side" (cadr (should-error (xide--worktree-make repo new "side") :type 'user-error))))
        (should (string-match-p "nowhere" (cadr (should-error (xide--worktree-make repo new "x" "nowhere") :type 'user-error))))
        (should-not (file-exists-p new))
        (should-not xide--making)
        ;; a hook of yours that fails does not undo it
        (xide-test--write repo ".git/hooks/post-checkout" "#!/bin/sh\necho no lfs\nexit 2\n")
        (set-file-modes (expand-file-name ".git/hooks/post-checkout" repo) #o755)
        (let ((inhibit-message t)) (should-not (xide--made-now (xide--worktree-make repo new "x" base))))
        (should (equal (xide-test--text "gated.txt" new) "through\n")))
      ;; to wait for it works also while another process has much to say
      (let ((loud (make-process :name "loud" :command '("sh" "-c" "while :; do echo loud; done")
                                :noquery t :connection-type 'pipe :filter #'ignore)))
        (unwind-protect
            (let ((dir (funcall make "third")) told)
              (xide--when-made dir (lambda (_) (setq told t)))
              (should-not (xide--made-now dir))
              (should (and told (not (xide--making dir)) (xide-test--text "gated.txt" dir))))
          (delete-process loud)))))))

(ert-deftest xide-test-worktree-many-files ()
  "Git writes a worktree of thousands of files side by side, and notes them
once more after that: else each git status would read them all again."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (xide-worktree-directory (make-temp-file "xide-wts" t))
          (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")) (run (symbol-function 'xide--run)) ran
          (make (lambda (branch many)
                  (let* ((xide-git--many-files (if many 0 xide-git--many-files))
                         (dir (xide--worktree-make repo (xide--new-worktree-dir repo branch) branch base)))
                    (should-not (xide--made-now dir))
                    (should (equal (xide-test--text "hello.py" dir) (xide-test--text "hello.py" repo)))
                    dir)))
          (second (lambda (file) (time-convert (file-attribute-modification-time (file-attributes file)) 'integer))))
     (cl-letf (((symbol-function 'xide--run)
                (lambda (argv dir &rest more) (push (cons dir argv) ran) (apply run argv dir more))))
       (let* ((few (funcall make "few" nil)) (many (funcall make "many" t))
              ;; what you set yourself counts
              (yours (progn (xide-test--git repo "config" "checkout.workers" "1") (funcall make "yours" t)))
              (index (xide-git--own-file "index" many)))
         (should (equal (mapcar (lambda (r) (and (member "checkout.workers=0" r) t)) (reverse ran)) '(nil t nil)))
         ;; gone by then: no error
         (should-not (xide--worktree-remove repo yours))
         (setq ran nil)
         (should (xide-test--wait (lambda () (> (funcall second index) (funcall second (expand-file-name "hello.py" many)))) 5))
         (should-not (xide-test--wait (lambda () (cdr ran)) 0.1))
         (should (equal (mapcar #'car ran) (list many)))
         (should-not (file-exists-p (concat index ".lock")))
         (should (equal (xide--git many "status" "--porcelain") ""))
         (should (file-directory-p few)))))))

(ert-deftest xide-test-worktree-removed-at-once ()
  "A worktree is out of the way at once; its files are deleted afterwards."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (xide-worktree-directory (make-temp-file "xide-wts" t))
          (dir (xide--worktree-add repo (xide--new-worktree-dir repo "side") "-b" "side")))
     (xide-test--write dir "node_modules/a/b.js" "x")
     (should-not (xide--worktree-remove repo dir))
     (should-not (file-exists-p dir))
     ;; git has forgotten it: its branch is free
     (xide--worktree-add repo (directory-file-name dir) "side")
     (should (xide-test--wait (lambda () (equal (directory-files xide-worktree-directory nil "[^.]")
                                                (list (file-name-nondirectory (directory-file-name dir)))))))
     ;; a locked one stays as it is
     (xide-test--git repo "worktree" "lock" (directory-file-name dir))
     (should (string-match-p "lock" (xide--worktree-remove repo dir)))
     (should (equal (xide--git dir "status" "--porcelain") ""))
     (should (file-exists-p (expand-file-name "hello.py" dir))))))

(ert-deftest xide-test-resume-session ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (other (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil))
     ;; first session on REPO: two agents, the second one focused
     (xide--open-project repo)
     (let ((a (xide-agent-create :name "first" :root repo :provider 'mockant :model "mock-a"))
           (b (xide-agent-create :name "second" :root repo :provider 'mockant :model "mock-a")))
       (setf (xide-agent-messages b) (list (list :role 'user :text "remember me")))
       (xide-select-agent a)
       (xide-select-agent b))
     ;; an agent of another project, saved by another XIDE
     (xide-agent-save (xide-agent-create :name "elsewhere" :root other :home other
                                         :provider 'mockant :model "mock-a"))
     (xide--save-all)
     (xide--release-lock)
     ;; the project list knows both, with their agent counts
     (let ((known (mapcar (lambda (p) (cons (xide-dir (car p)) (nth 2 p))) (xide-known-projects))))
       (should (equal (cdr (assoc (xide-dir repo) known)) 2))
       (should (equal (cdr (assoc (xide-dir other) known)) 1)))
     ;; "restart" and reopen REPO: only its agents return, the focused one first
     (setq xide--agents nil xide--active-agent nil xide--state nil xide-project nil
           xide-projects nil xide--project-focus nil)
     (delete-other-windows)
     (xide repo)
     (should (equal (sort (mapcar #'xide-agent-name xide--agents) #'string<) '("first" "second")))
     (should (equal (xide-agent-name (xide-active-agent)) "second"))
     (should (equal (plist-get (car (xide-agent-messages (xide-active-agent))) :text) "remember me"))
     (with-current-buffer (xide-chat-buffer (xide-active-agent))
       (should (string-match-p "remember me" (buffer-string))))
     ;; new agents belong to this XIDE's project, even on a worktree elsewhere
     (let* ((wt (xide--worktree-add repo (make-temp-name (expand-file-name "xide-wt-" temporary-file-directory))
                                    "-b" "side"))
            (c (xide-new-agent wt "side")))
       (should (equal (xide-agent-home c) (xide-dir repo)))
       (should (string-prefix-p (xide-project-dir repo) (xide--agent-file c))))
     (xide-quit))))

(ert-deftest xide-test-usage-two-xides ()
  ;; two XIDEs (two Emacs sessions) share usage.eld without losing counts
  (xide-test--with-env
   (xide-usage-record 'mockant "mock-a" 100 10)
   (xide--usage-save)
   ;; the "other" XIDE writes its own record meanwhile
   (let ((xide--usage nil) (xide--usage-unsaved nil))
     (xide-usage-record 'mockant "mock-a" 5 1)
     (xide--usage-save))
   (xide-usage-record 'mockant "mock-a" 1000 100)
   (xide--usage-save)
   (let ((v (cdar (xide-read-sexp (xide--usage-file)))))
     (should (= (aref v 0) 1105))
     (should (= (aref v 1) 111))
     (should (= (aref v 4) 3)))))

(ert-deftest xide-test-login-picks-key-from-clipboard ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((auth-sources (list (make-temp-file "xide-auth" nil ".authinfo")))
          (xide-providers
           (cons `(mockkey :name "MockKey" :protocol openai
                           :url ,(format "http://127.0.0.1:%d/v1" xide-test--port)
                           :login-url "https://keys.example/new"
                           :key-regexp "sk-test-[0-9]\\{6\\}" :models ("m"))
                 xide-providers))
          (opened nil)
          (clip "sk-test-000000")         ; an old key already on the clipboard
          (start (float-time)))
     (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url)))
               ((symbol-function 'xide--clipboard)
                (lambda () (if (> (float-time) (+ start 0.6)) "  sk-test-123456\n" clip)))
               ;; the user never types: the prompt just waits
               ((symbol-function 'read-passwd)
                (lambda (&rest _) (while t (accept-process-output nil 0.05)))))
       (xide-login 'mockkey))
     (should (equal opened "https://keys.example/new"))
     (should (equal (gethash 'mockkey xide--key-cache) "sk-test-123456"))
     (should (string-match-p "sk-test-123456"
                             (with-temp-buffer (insert-file-contents (car auth-sources)) (buffer-string)))))))

(ert-deftest xide-test-login-openrouter-oauth ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((auth-sources (list (make-temp-file "xide-auth" nil ".authinfo")))
          (xide-providers
           (cons `(mockor :name "MockRouter" :protocol openai :oauth openrouter
                          :url ,(format "http://127.0.0.1:%d/v1" xide-test--port)
                          :oauth-url "https://router.example/auth"
                          :oauth-exchange ,(format "http://127.0.0.1:%d/api/v1/auth/keys" xide-test--port)
                          :models ("m"))
                 xide-providers))
          (page ""))
     (cl-letf (((symbol-function 'browse-url)
                (lambda (url &rest _)
                  ;; the "browser": the user signs in, the site redirects to our callback
                  (should (string-match "callback_url=\\([^&]+\\)" url))
                  (should (string-match-p "code_challenge_method=S256" url))
                  (let* ((cb (url-unhex-string (match-string 1 url)))
                         (port (string-to-number (car (last (split-string (car (split-string cb "/callback")) ":"))))))
                    (should (string-prefix-p "http://localhost:" cb))
                    (let ((c (make-network-process
                              :name "browser" :host "127.0.0.1" :service port :noquery t
                              :filter (lambda (_p s) (setq page (concat page s))))))
                      (process-send-string c "GET /callback?code=good-code HTTP/1.1\r\nHost: localhost\r\n\r\n"))))))
       (xide-login 'mockor)
       (should (xide-test--wait (lambda () (gethash 'mockor xide--key-cache)) 5)))
     (should (equal (gethash 'mockor xide--key-cache) (concat "sk-or-v1-" (apply #'concat (make-list 32 "ab")))))
     (should (string-match-p "XIDE linked" page))
     (should-not (process-live-p xide--oauth-server)))))

(defmacro xide-test--with-claude (&rest body)
  "Run BODY with the mock Claude Code CLI; `log' holds its argument log."
  `(let* ((log (make-temp-file "xide-mock-claude"))
          (xide-claude-program (expand-file-name "mock_claude.py" xide-test--dir))
          (process-environment (cons (concat "XIDE_MOCK_CLAUDE_LOG=" log) process-environment))
          (xide-cc-quota nil) (xide-cc-account nil))
     ,@body))

(defun xide-test--claude-runs (log)
  "Argument lists of the mock CLI runs recorded in LOG."
  (with-temp-buffer
    (insert-file-contents log)
    (mapcar (lambda (l) (append (json-parse-string l :array-type 'list) nil))
            (split-string (string-trim (buffer-string)) "\n" t))))

(ert-deftest xide-test-claude-code-agent ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit)))
      ;; signed in through the CLI, nothing stored by XIDE
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (should (xide-provider-ready-p 'claude-code))
      (xide-chat-buffer a)
      ;; the file is open in Emacs (through the symlinked path)
      (find-file-noselect (expand-file-name "hello.py" repo))
      ;; edit mode: Claude Code asks before editing -> AWAITING INPUT
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting)) 10))
      (should (equal (plist-get (xide-agent-pending-call a) :name) "edit_file"))
      (should (string-match-p "return 1" (with-temp-buffer (insert-file-contents (expand-file-name "hello.py" repo))
                                                           (buffer-string))))
      (xide-agent-approve a)
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (string-match-p "return 2" (with-temp-buffer (insert-file-contents (expand-file-name "hello.py" repo))
                                                           (buffer-string))))
      ;; the open buffer was refreshed, and the chat shows a short result
      (with-current-buffer (find-buffer-visiting (expand-file-name "hello.py" repo))
        (should (string-match-p "return 2" (buffer-string))))
      (with-current-buffer (xide-chat-buffer a)
        ;; the edit's result sits on its own line: ✔ and lines removed/added
        (should (string-match-p "✎ Edit +hello.py.*✔ \\+1 −1" (buffer-string))))
      ;; the map knows the feature and the file, from the "Feature:" line
      (should (equal (xide-agent-features a) '(("fix return value" "hello.py"))))
      (should (member "answer" (plist-get (car (plist-get (gethash "hello.py" (xide-agent-touched a)) :edits))
                                          :symbols)))
      ;; session, plan quota, tokens
      (should (stringp (xide-agent-session a)))
      (should (equal (plist-get xide-cc-quota :five-hour) 0.42))
      (should (= (xide-agent-tokens-out a) 50))
      (with-current-buffer (xide-chat-buffer a)
        (let ((tr (buffer-substring-no-properties (point-min) xide-chat--out)))
          (should (string-match-p "Done: answer() now returns 2" tr))
          ;; text blocks are not glued together
          (should (string-match-p "fix return value\n" tr))
          (should-not (string-match-p "valueLet" tr))
          (should (string-match-p "✔ approved +✎ Edit +hello\\.py" tr))
          (should-not (string-match-p "APPROVAL REQUIRED\\|y.APPROVE" tr))))
      (let ((run (seq-find (lambda (r) (member "-p" r)) (xide-test--claude-runs log))))
        (should (equal (cadr (member "--permission-mode" run)) "default"))
        (should (member "stdio" run))
        (should-not (member "--model" run))
        (should-not (member "--resume" run)))
      ;; the next turn continues the same session (also after a restart)
      (let ((sid (xide-agent-session a)))
        (xide-agent-save a)
        (setq xide--agents nil)
        (xide-agent-load-all (xide-agent-home a))
        (let ((b (car xide--agents)))
          (should (equal (xide-agent-session b) sid))
          (xide-agent-send b "chat: still there?")
          (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done)) 10))
          (should (equal (cadr (member "--resume" (car (last (xide-test--claude-runs log))))) sid))
          (should (string-match-p "turn 2 of this session"
                                  (plist-get (car (last (xide-agent-messages b))) :text)))))))))

(ert-deftest xide-test-claude-code-modes ()
  (xide-test--with-env
   (xide-test--with-claude
    ;; deny: the file stays as it is
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "no" :root repo :provider 'claude-code :model "sonnet" :mode 'edit)))
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting)) 10))
      (xide-agent-deny a "not now")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (string-match-p "return 1" (with-temp-buffer (insert-file-contents (expand-file-name "hello.py" repo))
                                                           (buffer-string))))
      (should (equal (cadr (member "--model" (car (xide-test--claude-runs log)))) "sonnet")))
    ;; auto: edits are accepted without asking
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "auto" :root repo :provider 'claude-code :mode 'auto)))
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (string-match-p "return 2" (with-temp-buffer (insert-file-contents (expand-file-name "hello.py" repo))
                                                           (buffer-string))))
      (should (equal (cadr (member "--permission-mode" (car (last (xide-test--claude-runs log))))) "acceptEdits")))
    ;; chat: no tools at all
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "chat" :root repo :provider 'claude-code :mode 'chat)))
      (xide-agent-send a "chat: hello")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (equal (cadr (member "--tools" (car (last (xide-test--claude-runs log))))) ""))))))

(ert-deftest xide-test-claude-code-effort-and-modes ()
  (xide-test--with-env
   (xide-test--with-claude
    ;; yolo: bypassPermissions, and any prompt that still comes is allowed
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "yolo" :root repo :provider 'claude-code
                                 :model "opus" :mode 'yolo)))
      (xide-agent-set-effort a 'xhigh)
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (string-match-p "return 2" (with-temp-buffer (insert-file-contents (expand-file-name "hello.py" repo))
                                                           (buffer-string))))
      (let ((run (car (last (xide-test--claude-runs log)))))
        (should (equal (cadr (member "--permission-mode" run)) "bypassPermissions"))
        (should (equal (cadr (member "--effort" run)) "xhigh"))
        (should (equal (cadr (member "--model" run)) "opus"))
        ;; the header shows what the alias resolved to
        (with-current-buffer (xide-chat-buffer a)
          (should (string-match-p "opus ⇢ Opus 5\\.6" (substring-no-properties (format "%s" (xide-chat--header)))))
          ;; switching model drops the stale resolved id
          (xide-agent-set-model a 'claude-code "haiku")
          (should-not (string-match-p "⇢" (substring-no-properties (format "%s" (xide-chat--header)))))))
      ;; effort is saved with the agent
      (xide-agent-save a)
      (setq xide--agents nil)
      (xide-agent-load-all repo)
      (should (eq (xide-agent-effort (car xide--agents)) 'xhigh)))
    ;; smart: Claude Code's auto mode; what it asks about still needs you
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "smart" :root repo :provider 'claude-code :mode 'smart)))
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting)) 10))
      (let ((run (car (last (xide-test--claude-runs log)))))
        (should (equal (cadr (member "--permission-mode" run)) "auto"))
        (should-not (member "--effort" run)))
      (xide-agent-approve a)
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))))))

(ert-deftest xide-test-effort-and-mode-pickers ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "p" :root repo :provider 'mockant :model "mock-a" :mode 'smart)))
     (xide-select-agent a)
     ;; cycling never lands on yolo
     (dotimes (_ (* 2 (length xide-modes)))
       (xide-cycle-mode)
       (should-not (eq (xide-agent-mode a) 'yolo)))
     ;; yolo must be confirmed
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
       (should-error (xide--set-mode a 'yolo) :type 'user-error))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
       (xide--set-mode a 'yolo))
     (should (eq (xide-agent-mode a) 'yolo))
     (should-not (xide-agent--needs-approval a (list :name "run_shell")))
     ;; effort cycles default -> low -> ... -> max -> default
     (should (null (xide-agent-effort a)))
     (xide-cycle-effort)
     (should (eq (xide-agent-effort a) 'low))
     (dotimes (_ 4) (xide-cycle-effort))
     (should (eq (xide-agent-effort a) 'max))
     (xide-cycle-effort)
     (should (null (xide-agent-effort a)))
     ;; the picker shows descriptions and keeps the catalog order
     (let ((completing-read-function
            (lambda (_p table &rest _)
              (let ((md (funcall table "" nil 'metadata)))
                (should (string-match-p "heaviest on quota"
                                        (funcall (alist-get 'annotation-function (cdr md)) "max")))
                (should (equal (car (all-completions "" table)) "default")))
              "high")))
       (xide-choose-effort))
     (should (eq (xide-agent-effort a) 'high))
     ;; the API request carries it as output_config.effort
     (should (string-match-p "\"effort\":\"high\""
                             (nth 2 (xide--build-request 'mockant "mock-a" "sys" nil nil
                                                         (xide-agent-effort a))))))))

(ert-deftest xide-test-new-agent-asks-model-effort-mode ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (main (xide--git repo "rev-parse" "--abbrev-ref" "HEAD"))
          (xide-default-provider 'claude-code)
          (asked nil))
     (xide--open-project repo)
     (cl-letf (((symbol-function 'xide-provider-ready-p) (lambda (&rest _) t))
               ((symbol-function 'read-string) (lambda (&rest _) "picker"))
               ((symbol-function 'completing-read)
                (lambda (prompt _table &rest args)
                  (push prompt asked)
                  (cond ((string-prefix-p "Branch" prompt) main)
                        ((string-match-p "model (" prompt)
                         ;; the configured default model is preselected
                         (should (equal (nth 4 args) "default"))
                         "opus")
                        ((string-match-p "Opus version" prompt) "Opus 5.5")
                        ((string-prefix-p "Effort" prompt) "xhigh")
                        ((string-prefix-p "Mode" prompt) "plan")))))
       (let ((a (call-interactively #'xide-new-agent)))
         (should (equal (xide-agent-model a) "claude-opus-5-5"))
         (should (eq (xide-agent-effort a) 'xhigh))
         (should (eq (xide-agent-mode a) 'plan))
         (should (seq-find (lambda (p) (string-match-p "model (default default)" p)) asked))
         (xide-quit))))))

(ert-deftest xide-test-ret-alone ()
  "RET alone at a prompt with a choice takes what is there now, or the first
one, never nothing: an agent was left without a provider and a model."
  (xide-test--with-env
   (xide-test--with-layout
    (let ((xide-remote--devices '((:id "d1" :name "phone"))) (answer nil) (match nil))
      (setf (xide-agent-effort a) 'high)
      (cl-letf (((symbol-function 'xide-provider-ready-p) #'always)
                ((symbol-function 'xide-remote--sync-devices) (lambda () (ert-fail "Revoked")))
                ((symbol-function 'remhash) (lambda (&rest _) (ert-fail "Unlinked")))
                (completing-read-function
                 (lambda (_prompt _table _pred must _initial _hist def &rest _) (setq match must) (or answer def ""))))
        (let ((settings (lambda () (list (xide-agent-provider a) (xide-agent-model a) (xide-agent-mode a) (xide-agent-effort a)))))
          (should (equal (funcall settings) '(mockant "mock-a" edit high)))
          (dolist (c '(xide-switch-model xide-choose-mode xide-choose-effort)) (call-interactively c))
          (should (equal (funcall settings) '(mockant "mock-a" edit high))))
        (should (eq (xide-read-provider) (caar xide-providers)))
        ;; what you would not want to do to the wrong one
        (dolist (c '(xide-logout xide-remote-revoke xide-toggle-panel xide-toggle-fold))
          (should-error (call-interactively c) :type 'user-error))
        ;; a model has a name that XIDE does not know yet, the rest has not
        (setq answer "claude-new-1")
        (should (equal (xide--read-model 'claude-code nil) "claude-new-1"))
        (should (equal (xide--read-model 'mockant nil) "claude-new-1"))
        (should (eq match 'confirm))
        (setq answer nil)
        (should (equal (xide--read-model 'claude-code "claude-new-1") "claude-new-1"))
        (should (equal (xide--read-model 'claude-code "claude-opus-5-5") "claude-opus-5-5"))
        ;; a version of another family than the one it has: the newest
        (let ((completing-read-function (lambda (prompt _t _p _m _i _h def &rest _) (if (string-search "model" prompt) "haiku" def))))
          (should (equal (xide--read-model 'claude-code "claude-opus-5-5") "haiku")))
        (setq answer "plan")
        (should (eq (xide--read-mode) 'plan))
        (should (eq match t)))
      ;; a name erased is the one it had
      (dolist (new '((" two " . "two") ("" . "two") ("  " . "two")))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (car new)))) (xide-rename-agent a))
        (should (equal (xide-agent-name a) (cdr new))))))))

(ert-deftest xide-test-header-chips-clickable ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "c" :root repo :provider 'claude-code :model "opus")))
     (with-current-buffer (xide-chat-buffer a)
       (let ((h (xide-chat--header)))
         (dolist (cmd '(xide-switch-model xide-choose-mode xide-choose-effort))
           (let ((pos (seq-find (lambda (i)
                                  (let ((m (get-text-property i 'local-map h)))
                                    (and (keymapp m) (eq (lookup-key m [header-line mouse-1]) cmd))))
                                (number-sequence 0 (1- (length h))))))
             (should pos)
             ;; the press must be swallowed, or Emacs drags the header line
             ;; and the click never arrives
             (should (eq (lookup-key (get-text-property pos 'local-map h)
                                     [header-line down-mouse-1])
                         #'ignore)))))))))

(ert-deftest xide-test-model-versions ()
  (xide-test--with-env
   ;; family, then version
   (let ((answers '("sonnet" "Sonnet 4.6")) (prompts nil))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt _table &rest _) (push prompt prompts) (pop answers))))
       (should (equal (xide--read-model 'claude-code "default") "claude-sonnet-4-6"))
       (should (string-match-p "Sonnet version" (car prompts)))))
   ;; "latest" keeps the alias, so it follows new releases
   (let ((answers '("opus" "latest opus")))
     (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers))))
       (should (equal (xide--read-model 'claude-code nil) "opus"))))
   ;; default has no versions: one step
   (let ((answers '("default")))
     (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers))))
       (should (equal (xide--read-model 'claude-code nil) "default"))))
   ;; the current version is preselected in both steps
   (let ((defaults nil) (answers '("haiku" "Haiku 4.5")))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p _t _pr _rm _i _h def &rest _) (push def defaults) (pop answers))))
       (xide--read-model 'claude-code "claude-haiku-4-5")
       (should (equal (reverse defaults) '("haiku" "Haiku 4.5")))))
   (should (equal (xide-model-label "claude-opus-4-5") "Opus 4.5"))
   (should (equal (xide-model-label "opus") "opus"))
   ;; Opus 5.6 is the newest Opus, with every effort level; 5.5 stays on offer
   (let (names note)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt table &rest _)
                  (if (not (string-match-p "version" prompt)) "opus"
                    (let ((ann (alist-get 'annotation-function (cdr (funcall table "" nil 'metadata)))))
                      (setq names (all-completions "" table)
                            note (funcall ann "latest opus"))
                      "Opus 5.6")))))
       (should (equal (xide--read-model 'claude-code nil) "claude-opus-5-6")))
     (should (equal (seq-take names 3) '("latest opus" "Opus 5.6" "Opus 5.5")))
     (should (string-match-p "now Opus 5\\.6" note)))
   (should (equal (xide-model-label "claude-opus-5-6") "Opus 5.6"))
   (should (equal (xide-model-efforts "claude-opus-5-6") xide-effort-levels))
   (should (equal (xide-model-label "claude-sonnet-5-6") "Sonnet 5.6"))
   (should (equal (xide-model-efforts "claude-sonnet-5-6") xide-effort-levels))
   (should (equal (nth 2 (xide-model-family "sonnet")) '("claude-sonnet-5-6" "Sonnet 5.6")))
   (should (member "claude-sonnet-4-6" (xide-provider-models 'claude-code)))
   ;; retired versions are not offered
   (should-not (member "claude-sonnet-4-5" (xide-provider-models 'claude-code)))
   ;; effort follows what each version accepts
   (should (null (xide-model-efforts "claude-haiku-4-5")))
   (should (equal (xide-model-efforts "claude-opus-4-5") '(low medium high)))
   (should (eq (xide-effort-for-model 'max "claude-opus-4-5") 'high))
   (should (eq (xide-effort-for-model 'xhigh "claude-opus-4-6") 'high))
   (should (null (xide-effort-for-model 'high "claude-haiku-4-5")))
   (should (eq (xide-effort-for-model 'xhigh "opus") 'xhigh))
   ;; the effort picker offers only what the model takes
   (let (offered)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p table &rest _) (setq offered (all-completions "" table)) "medium")))
       (xide--read-effort nil "claude-opus-4-5"))
     (should (equal offered '("default" "low" "medium" "high"))))
   (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "Should not ask"))))
     (should (null (xide--read-effort 'high "claude-haiku-4-5"))))))

;; Opus 5.6 and Sonnet 5.6 are what XIDE picks on its own: on the
;; Anthropic API's list (the 5.5 models still offered), priced, with
;; refusal fallbacks, and the models of the jobs
(ert-deftest xide-test-model-defaults ()
  (let ((models (plist-get (alist-get 'anthropic xide-providers) :models)))
    (should (equal (car models) "claude-opus-5-6"))
    (should (equal (seq-take (member "claude-sonnet-5-6" models) 2)
                   '("claude-sonnet-5-6" "claude-sonnet-5-5")))
    (should (member "claude-opus-5-5" models)))
  (should (equal (xide-model-price "claude-opus-5-6") '(4.0 20.0)))
  (should (equal (xide-model-price "claude-sonnet-5-6") '(2.0 10.0)))
  (dolist (m '("claude-opus-5-6" "claude-sonnet-5-6"))
    (should (member m xide-anthropic-fallback-models)))
  (dolist (p '(claude-code anthropic))
    (should (equal (xide-tier-model p 'code) '("claude-opus-5-6" . xhigh)))
    (should (equal (xide-tier-model p 'review) '("claude-opus-5-6" . high)))
    (should (equal (xide-tier-model p 'chore) '("claude-sonnet-5-6" . medium))))
  ;; OpenRouter writes versions with dots, and its prices are found
  (should (equal (car (plist-get (alist-get 'openrouter xide-providers) :models))
                 "anthropic/claude-sonnet-5.6"))
  (should (equal (xide-model-price "anthropic/claude-sonnet-5.6") '(2.0 10.0))))

(ert-deftest xide-test-claude-code-pinned-version ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "v" :root repo :provider 'claude-code
                                 :model "claude-haiku-4-5" :mode 'chat)))
      ;; Haiku 4.5 has no effort setting: --effort is not sent
      (xide-agent-set-effort a 'high)
      (xide-agent-send a "chat: hi")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (let ((run (car (last (xide-test--claude-runs log)))))
        (should (equal (cadr (member "--model" run)) "claude-haiku-4-5"))
        (should-not (member "--effort" run)))
      (with-current-buffer (xide-chat-buffer a)
        (let ((h (substring-no-properties (format "%s" (xide-chat--header)))))
          (should (string-match-p "Haiku 4\\.5" h))
          (should (string-match-p "⚡ —" h))))
      ;; Opus 4.5 caps effort at high
      (xide-agent-set-model a 'claude-code "claude-opus-4-5")
      (xide-agent-set-effort a 'max)
      (xide-agent-send a "chat: again")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (equal (cadr (member "--effort" (car (last (xide-test--claude-runs log))))) "high"))))))

(ert-deftest xide-test-migrate-legacy ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (old (expand-file-name "agents/20240101-abcd.eld" xide-data-directory)))
     (make-directory (file-name-directory old) t)
     (xide-write-sexp old (list :version 1 :id "20240101-abcd" :name "legacy" :provider 'mockant
                                :model "mock-a" :mode 'edit :root repo :status 'done))
     (xide-agent-migrate-legacy)
     (should-not (file-exists-p old))
     (xide-agent-load-all repo)
     (should (equal (mapcar #'xide-agent-name xide--agents) '("legacy"))))))

(ert-deftest xide-test-fetch-models ()
  (xide-test--start-server)
  (xide-test--with-env
   (clrhash xide--fetched-models)
   (xide-fetch-models 'mockoai t)
   (should (xide-test--wait (lambda () (gethash 'mockoai xide--fetched-models))))
   (should (member "mock-model-b" (xide-provider-models 'mockoai)))))

;;;; Cockpit

(ert-deftest xide-test-cockpit-layout ()
  (xide-test--with-env
   (let* ((xide-style 'cockpit)
          (xide-cockpit-left-width 34)  ; the batch frame is only 80 columns
          (repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil)
          (_ (xide--setup))             ; hides the style's own choice, the first time
          (xide--hidden-panels '(models map))
          (a (xide-agent-create :name "alpha" :root repo :provider 'mockant :model "mock-a"))
          (b (xide-agent-create :name "beta" :root repo :provider 'mockant :model "mock-a")))
     (delete-other-windows)
     (unwind-protect
         (xide-test--cockpit-checks repo a b)
       (xide-quit)
       (delete-other-windows)))))

(defun xide-test--cockpit-checks (repo a b)
  "Body of `xide-test-cockpit-layout' for agents A and B in REPO."
     (xide)
     (xide-select-agent a)
     (xide--flush)
     ;; HUD on top, fleet + telemetry on the left, the console in the main window
     (should (eq (window-parameter (xide--panel-window 'hud) 'window-side) 'top))
     (should (eq (window-parameter (xide--panel-window 'agents) 'window-side) 'left))
     (should (eq (window-parameter (xide--panel-window 'git) 'window-side) 'left))
     (let ((chat (xide--panel-window 'chat)))
       (should (window-live-p chat))
       (should-not (window-parameter chat 'window-side))
       (should (eq (window-buffer chat) (xide-chat-buffer a)))
       ;; a file opens beside the console, which keeps its window
       (let ((w (xide-display-main (find-file-noselect (expand-file-name "hello.py" repo)))))
         (should-not (eq w chat))
         (should (eq (window-buffer chat) (xide-chat-buffer a))))
       ;; switching agents swaps the console in place
       (xide-select-agent b)
       (should (eq (window-buffer chat) (xide-chat-buffer b))))
     (xide-render-panel 'hud)
     (with-current-buffer (xide-panel-buffer 'hud)
       (let ((txt (buffer-string)))
         (should (string-match-p "XIDE.*AGENT COCKPIT" txt))
         (should (string-match-p "FLEET 2 active" txt))
         ;; segments that do not fit are dropped from the end: no line overflows
         (let ((w (window-body-width (get-buffer-window (current-buffer)))))
           (dolist (l (split-string txt "\n"))
             (should (<= (string-width l) w))))))
     ;; fleet cards: numbers, badges, waiting first
     (setf (xide-agent-status b) 'waiting)
     (xide-render-panel 'agents)
     (with-current-buffer (xide-panel-buffer 'agents)
       (let ((txt (buffer-string)))
         (should (string-match-p "alpha" txt))
         (should (string-match-p "beta" txt))
         ;; no fleet numbers
         (should-not (string-match-p "#0[0-9]" txt))
         (should (string-match-p "⚠ WAITING" txt))
         (should (string-match-p "task " txt))
         (should (string-match-p "ctx " txt))
         (should (string-match-p "╭" txt))
         (should (< (string-search "beta" txt) (string-search "alpha" txt))))
       ;; hovering one card highlights only that card: adjacent cards must not
       ;; share an `eq' mouse-face, or Emacs lights up the whole run
       (let ((fa (get-text-property (string-search "alpha" (buffer-string)) 'mouse-face))
             (fb (get-text-property (string-search "beta" (buffer-string)) 'mouse-face)))
         (should fa)
         (should-not (eq fa fb))))
     (setf (xide-agent-status b) 'idle)
     ;; the fleet is an accordion: the selected agent's card is open, the
     ;; others are one row each, with a tag per subagent
     (let ((r (xide-agent-create :name "alpha/review" :root repo :provider 'mockant :model "mock-a"
                                 :parent (xide-agent-id a) :role 'review))
           (tt (xide-agent-create :name "alpha/test" :root repo :provider 'mockant :model "mock-a"
                                  :parent (xide-agent-id a) :role 'test)))
       (xide-select-agent b)
       (xide-render-panel 'agents)
       (with-current-buffer (xide-panel-buffer 'agents)
         (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
           (should (string-match-p "^  ○ alpha +R○ +T○" txt))
           (should-not (string-match-p "REVIEW" txt))
           (should (string-match-p "▶ beta" txt)))
         ;; TAB opens a closed card, with a row per subagent; TAB again closes it
         (goto-char (point-min))
         (search-forward "alpha")
         (xide-list-toggle-card)
         (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
           (should (string-match-p "├─ REVIEW +○ idle" txt))
           (should (string-match-p "└─ TEST +○ idle" txt))
           (should (< (string-search "alpha" txt) (string-search "├─ REVIEW" txt)
                      (string-search "└─ TEST" txt))))
         ;; a subagent's row is its own target: RET there opens the subagent
         (goto-char (point-min))
         (search-forward "├─ REVIEW")
         (should (eq (xide-list--agent-at-point) r))
         (let ((bnd (xide-list--card-bounds r)))
           (should (= 1 (count-lines (car bnd) (cdr bnd)))))
         (xide-list-select)
         (should (eq (xide-active-agent) r))
         ;; closed again with TAB, it stays open while one of its subagents is selected
         (xide-list-toggle-card)
         (should-not (memq a xide-list--expanded))
         (xide-render-panel 'agents)
         (should (string-match-p "├▶ REVIEW" (buffer-substring-no-properties (point-min) (point-max)))))
       (xide-select-agent a)
       (xide-agent-destroy r) (xide-agent-destroy tt))
     ;; navigating highlights the whole card, and the highlight follows the
     ;; agent when the cards move
     (with-selected-window (xide--panel-window 'agents)
       (xide-render-panel 'agents)
       (goto-char (point-min))
       (xide-list-next)
       (let ((first (xide-list--agent-at-point)))
         (should first)
         (let ((ov xide-list--cursor-ov)
               (b (xide-list--card-bounds first)))
           (should (overlayp ov))
           (should (= (overlay-start ov) (car b)))
           (should (= (overlay-end ov) (cdr b)))
           ;; it spans several lines: the whole card
           (should (> (count-lines (car b) (cdr b)) 2)))
         (xide-list-next)
         (let ((second (xide-list--agent-at-point)))
           (should (and second (not (eq second first))))
           (should (= (overlay-start xide-list--cursor-ov)
                      (car (xide-list--card-bounds second))))
           ;; the other agent starts waiting and jumps to the top
           (setf (xide-agent-status first) 'idle (xide-agent-status second) 'idle)
           (setf (xide-agent-status first) 'waiting)
           (xide-render-panel 'agents)
           (should (eq (xide-list--agent-at-point) second))
           (should (= (overlay-start xide-list--cursor-ov)
                      (car (xide-list--card-bounds second))))
           (setf (xide-agent-status first) 'idle)
           (xide-list-prev)
           (should (eq (xide-list--agent-at-point) first)))))
     ;; leaving the roster hides the highlight
     (select-window (xide--panel-window 'chat))
     (with-current-buffer (xide-panel-buffer 'agents)
       (xide-list--highlight)
       (should-not (overlay-buffer xide-list--cursor-ov)))
     ;; the console never folds: C-c C-z goes back to the fleet
     (xide-toggle-fold 'chat)
     (should (eq (selected-window) (xide--panel-window 'agents)))
     (xide-render-panel 'git)
     (xide-test--wait (lambda () (xide-git-data repo)) 5)
     (xide-render-panel 'git)
     (with-current-buffer (xide-panel-buffer 'git)
       (should (string-match-p "BRANCH : " (buffer-string)))
       (should (string-match-p "TOUCHED FILES:" (buffer-string)))))

(ert-deftest xide-test-cockpit-tasks-and-context ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((xide-style 'cockpit)
           (repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit)))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (xide-chat-buffer a)
      (xide-agent-send a "tasks: plan the work")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      ;; the task tools run without asking and fill the task list
      (should (equal (mapcar (lambda (x) (list (plist-get x :id) (plist-get x :subject)
                                               (plist-get x :status)))
                             (xide-agent-tasks a))
                     '(("1" "Write tests" "completed") ("2" "Ship it" "in_progress"))))
      (should (equal (xide-agent-task-progress a) '(1 . 2)))
      (should (equal (xide-agent-current-task a) "Ship it"))
      ;; context = input + cache tokens of the last request, window from modelUsage
      (should (= (xide-agent-ctx a) 5003))
      (should (= (xide-agent-ctx-window a) 200000))
      (should (< (abs (- (xide-agent-context-fraction a) 0.025)) 0.001))
      ;; saved with the agent
      (xide-agent-save a)
      (setq xide--agents nil)
      (xide-agent-load-all (xide-agent-home a))
      (should (equal (xide-agent-task-progress (car xide--agents)) '(1 . 2)))
      ;; prompt band, task calls on one line, prose, then the turn's footer
      (with-current-buffer (xide-chat-buffer a)
        (let ((tr (buffer-substring-no-properties (point-min) xide-chat--out)))
          (should (string-match-p "❯ tasks: plan the work" tr))
          (should (string-match-p "☰ Tasks +Write tests, Ship it, #1 → completed, #2 → in_progress\n" tr))
          (should (string-match-p "● Two tasks planned" tr))
          (should (string-match-p "✔ done · 4 tools" tr))
          ;; the line after it is a quiet one on a terminal too
          (goto-char (point-min))
          (search-forward "✔ done · 4 tools")
          (let ((line (get-text-property (1- (line-end-position)) 'face)))
            (should (equal (plist-get line :strike-through) (xide-c 'edge)))
            (should (equal (plist-get line :foreground) (xide-c 'edge))))))))))

;;;; Subagents and pipelines

(ert-deftest xide-test-pipeline-review-test-debug ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (xide-notify-function nil)
           (a (xide-agent-create :name "impl" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit)))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (xide-chat-buffer a)
      (xide-agent-send a "chat: implement it")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      ;; review -> test; test fails once -> debug -> test again
      (xide-pipeline-start a '(review test))
      (should (xide-test--wait (lambda () (not (xide-pipeline-running-p a))) 20))
      (should (eq (plist-get (xide-agent-pipeline a) :status) 'done))
      (should (equal (xide-pipeline-strip-text a) "REVIEW ✔ → TEST ✗ → DEBUG ✔ → TEST ✔"))
      (let* ((kids (xide-agent-children a))
             (review (seq-find (lambda (c) (eq (xide-agent-role c) 'review)) kids))
             (test (seq-find (lambda (c) (eq (xide-agent-role c) 'test)) kids)))
        ;; one subagent per role, reused for the second test round
        (should (equal (mapcar #'xide-agent-role kids) '(review test debug)))
        (should (equal (xide-agent-name review) "impl/review"))
        (should (equal (xide-agent-root review) (xide-agent-root a)))
        ;; the reviewer is read-only: its edit was refused, the file is untouched
        (should (string-match-p "x = 0" (with-temp-buffer
                                          (insert-file-contents (expand-file-name "hello.py" repo))
                                          (buffer-string))))
        (should (eq (xide-agent-verdict review) 'pass))
        ;; the tester's pytest run was allowed without asking
        (should (eq (xide-agent-verdict test) 'pass))
        ;; prompts carry the parent's task, and later stages get earlier reports
        (let ((first (plist-get (car (xide-agent-messages test)) :text))
              (second (car (last (xide-subagent--user-texts test)))))
          (should (string-match-p "implement it" first))
          (should (string-match-p "--- REVIEW (PASS) ---" first))
          (should (string-match-p "--- DEBUG (PASS) ---" second)))
        ;; the read-only flag reaches the CLI too
        (let ((run (seq-find (lambda (r) (member "--disallowedTools" r))
                             (xide-test--claude-runs log))))
          (should run)))
      ;; the parent's console shows the outcome
      (with-current-buffer (xide-chat-buffer a)
        (should (string-match-p "Pipeline done" (buffer-string))))))))

(ert-deftest xide-test-pipeline-fix-by-parent ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (xide-notify-function nil)
           (a (xide-agent-create :name "impl" :root repo :provider 'claude-code :model "default"
                                 :mode 'auto)))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      ;; a FAIL from a role with :on-fail parent goes back to the parent,
      ;; which fixes it; then the stage runs again
      (xide-pipeline-start a '(security))
      (should (xide-test--wait (lambda () (not (xide-pipeline-running-p a))) 20))
      (should (eq (plist-get (xide-agent-pipeline a) :status) 'done))
      (should (equal (xide-pipeline-strip-text a) "SECURITY ✗ → SECURITY ✔"))
      (should (string-match-p "Report from your SECURITY subagent"
                              (car (xide-subagent--user-texts a))))
      (should (string-match-p "SQL injection" (car (xide-subagent--user-texts a))))
      ;; the parent really worked on it (the mock edits hello.py)
      (should (string-match-p "return 2" (with-temp-buffer
                                           (insert-file-contents (expand-file-name "hello.py" repo))
                                           (buffer-string))))))))

(ert-deftest xide-test-pipeline-parallel-and-cheap-models ()
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (xide-notify-function nil)
           (events nil)
           (spy (lambda (ag ev &rest args)
                  (when (and (eq ev 'status) (xide-agent-role ag))
                    (push (list (xide-agent-role ag) (car args)) events))))
           (a (xide-agent-create :name "impl" :root repo :provider 'claude-code :model "opus"
                                 :mode 'auto)))
      (setf (xide-agent-effort a) 'high)
      (add-hook 'xide-agent-event-functions spy)
      (unwind-protect
          (progn
            (xide-cc-refresh-account)
            (should (xide-test--wait #'xide-cc-ready-p 5))
            ;; review and security in parallel, then test
            (xide-pipeline-start a (xide-pipeline-parse "review+security, test"))
            (should (xide-test--wait (lambda () (not (xide-pipeline-running-p a))) 30))
            (should (eq (plist-get (xide-agent-pipeline a) :status) 'done))
            (should (equal (xide-pipeline-strip-text a)
                           "REVIEW ✔ + SECURITY ✗ → SECURITY ✔ → TEST ✗ → DEBUG ✔ → TEST ✔")))
        (remove-hook 'xide-agent-event-functions spy))
      ;; both roles of the first stage were running at the same time
      (let ((ev (reverse events)))
        (should (< (seq-position ev '(security working))
                   (seq-position ev '(review done)))))
      ;; models by job: reviews and debugging on Opus, tests and docs on Sonnet
      (let ((by (lambda (r) (seq-find (lambda (c) (eq (xide-agent-role c) r)) (xide-agent-children a)))))
        (should (equal (xide-agent-model (funcall by 'review)) "claude-opus-5-6"))
        (should (eq (xide-agent-effort (funcall by 'review)) 'high))
        (should (equal (xide-agent-model (funcall by 'test)) "claude-sonnet-5-6"))
        (should (eq (xide-agent-effort (funcall by 'test)) 'medium))
        (should (equal (xide-agent-model (funcall by 'debug)) "claude-opus-5-6"))
        (should (eq (xide-agent-effort (funcall by 'debug)) 'xhigh)))
      (should (seq-find (lambda (r) (equal (cadr (member "--model" r)) "claude-sonnet-5-6"))
                        (xide-test--claude-runs log)))
      (should (equal (car (xide-subagent-model a 'docs)) "claude-sonnet-5-6"))
      (should (equal (car (xide-subagent-model a 'verify)) "claude-fable-5-2"))
      ;; the old tier names still work; a custom role keeps the parent's model
      (should (equal (car (xide-tier-model 'claude-code 'cheap)) "claude-sonnet-5-6"))
      (should (equal (car (xide-subagent-model a 'custom)) "opus"))))))

(ert-deftest xide-test-auto-pipeline ()
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (xide-notify-function nil)
           (a (xide-agent-create :name "impl" :root repo :provider 'claude-code :model "default"
                                 :mode 'auto)))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      ;; off by default: a turn with changes starts nothing
      (should-not (xide-agent-auto-pipeline a))
      (xide-agent-send a "chat: hello")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (sit-for 0.2)
      (should-not (xide-agent-pipeline a))
      ;; chosen for this agent
      (xide-set-auto-pipeline a '(review))
      (should (equal (xide-agent-auto-pipeline a) '(review)))
      (xide-agent-send a "make answer return 2")   ; edits hello.py
      (should (xide-test--wait (lambda () (eq (plist-get (xide-agent-pipeline a) :status) 'done)) 20))
      (should (equal (xide-pipeline-strip-text a) "REVIEW ✔"))
      ;; a turn without changes does not run it again
      (let ((n (length (xide-agent-messages (car (xide-agent-children a))))))
        (xide-agent-send a "chat: thanks")
        (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
        (sit-for 0.3)
        (should (= n (length (xide-agent-messages (car (xide-agent-children a))))))
        (should-not (xide-pipeline-running-p a)))
      ;; saved with the agent; turning it off
      (xide-agent-save a)
      (should (equal (plist-get (xide-read-sexp (xide--agent-file a)) :auto-pipeline) '(review)))
      (xide-set-auto-pipeline a nil)
      (should-not (xide-agent-auto-pipeline a))))))

(ert-deftest xide-test-pipeline-parse ()
  (should (equal (xide-pipeline-parse "review+security, test") '((review security) test)))
  (should (equal (xide-pipeline-parse "review") '(review)))
  (should (equal (xide-pipeline-format '((review security) test)) "review+security,test"))
  (should (equal (xide-pipeline-normalize '((review security) test)) '((review security) (test)))))

(ert-deftest xide-test-subagent-rules ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (p (xide-agent-create :name "impl" :root repo :provider 'mockant :model "mock-a" :mode 'yolo))
          (r (xide-agent-create :name "impl/review" :root repo :provider 'mockant :model "mock-a"
                                :mode 'edit :parent (xide-agent-id p) :role 'review)))
     (should (xide-agent-read-only-p r))
     (should-not (xide-agent-read-only-p p))
     ;; read-only subagents are not even offered the write tools
     (should-not (assoc "edit_file" (xide-agent--tools r)))
     (should (assoc "edit_file" (xide-agent--tools p)))
     ;; allowlisted commands run without asking; chained ones never do
     (should (xide-agent-shell-ok-p r "git diff HEAD"))
     (should-not (xide-agent-shell-ok-p r "git diff; rm -rf /"))
     (should-not (xide-agent-shell-ok-p r "rm -rf build"))
     (should-not (xide-agent--needs-approval r '(:name "run_shell" :input ((command . "git status")))))
     (should (xide-agent--needs-approval r '(:name "run_shell" :input ((command . "make install")))))
     ;; debug inherits the parent's mode; tree helpers
     (should (eq (xide-subagent--mode p 'debug) 'yolo))
     (should (eq (xide-agent-parent-agent r) p))
     (should (equal (xide-agent-children p) (list r)))
     ;; the verdict is the last VERDICT line of the last turn
     (setf (xide-agent-messages r)
           (list (list :role 'user :text "go")
                 (list :role 'assistant :text "VERDICT: PASS was the old one")
                 (list :role 'assistant :text "found a bug\nVERDICT: FAIL")))
     (should (eq (xide-agent-verdict r) 'fail))
     ;; saved and restored as a subagent
     (xide-agent-save r)
     (setq xide--agents nil)
     (xide-agent-load-all (xide-agent-home p))
     (let ((r2 (seq-find (lambda (x) (xide-agent-role x)) xide--agents)))
       (should (eq (xide-agent-role r2) 'review))
       (should (equal (xide-agent-parent r2) (xide-agent-id p)))))))

(ert-deftest xide-test-btw ()
  "/btw asks on the side: a read-only fork of the session, the agent untouched."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit))
           shown)
      (cl-letf (((symbol-function 'xide-btw-show) (lambda (c) (push c shown))))
        (xide-agent-send a "chat: hello")
        (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
        (let ((sid (xide-agent-session a))
              (msgs (length (xide-agent-messages a)))
              (in (xide-chat-input-buffer a)))
          ;; typed in the chat's input box
          (with-current-buffer in
            (goto-char (point-max))
            (insert "/btw")
            (should-error (xide-chat-send) :type 'user-error)
            ;; a bare /btw is refused and stays in the box
            (should (equal (xide-chat--input-text) "/btw"))
            (insert " what does answer() return?")
            (xide-chat-send)
            (should (equal (xide-chat--input-text) "")))
          (let ((c (car shown)))
            (should (eq (xide-agent-role c) 'btw))
            (should (equal (xide-agent-name c) "cc/btw"))
            (should (eq (xide-agent-parent-agent c) a))
            (should (xide-agent-read-only-p c))
            (should (xide-test--wait (lambda () (eq (xide-agent-status c) 'done)) 10))
            ;; Claude Code: a fork of the agent's session, write tools withheld
            (let ((run (car (last (xide-test--claude-runs log)))))
              (should (equal (cadr (member "--resume" run)) sid))
              (should (member "--fork-session" run))
              (should (string-match-p "Edit" (cadr (member "--disallowedTools" run)))))
            (should (string-match-p (concat "fork of " sid)
                                    (plist-get (car (last (xide-agent-messages c))) :text)))
            (should (string-match-p "what does answer() return\\?"
                                    (plist-get (car (last (xide-agent-messages c))) :text)))
            (should-not (equal (xide-agent-session c) sid))
            ;; its transcript shows the question, not the briefing
            (with-current-buffer (xide-chat-buffer c)
              (should (string-match-p "❯ /btw what does answer() return\\?" (buffer-string)))
              (should-not (string-match-p "side question from the user" (buffer-string))))
            ;; the agent's own conversation and session are untouched
            (should (= (length (xide-agent-messages a)) msgs))
            (should (equal (xide-agent-session a) sid))
            (should (eq (xide-agent-status a) 'done))
            ;; /btw inside the side thread carries it on, in its own session
            (with-current-buffer (xide-chat-input-buffer c)
              (goto-char (point-max))
              (insert "/btw chat: and why?")
              (xide-chat-send))
            (should (= (length shown) 1))
            (should (xide-test--wait
                     (lambda () (string-match-p "turn 2 of this session"
                                                (or (plist-get (car (last (xide-agent-messages c))) :text) "")))
                     10))
            ;; once it has its own session, a restart resumes that one
            (let ((args (xide-cc--args c)))
              (should (equal (cadr (member "--resume" args)) (xide-agent-session c)))
              (should-not (member "--fork-session" args)))
            ;; a new /btw replaces the finished side thread
            (xide-btw a "another one")
            (should (= (length shown) 2))
            (should-not (memq c xide--agents))
            (should (equal (mapcar #'xide-agent-role (xide-agent-children a)) '(btw)))
            (should (xide-test--wait (lambda () (eq (xide-agent-status (car shown)) 'done)) 10))))
        ;; btw is no pipeline stage and not in the subagent picker
        (should-not (assq 'btw (xide-subagent--stage-roles)))
        (should-error (xide--check-stages '(review btw)) :type 'user-error))))))

(ert-deftest xide-test-btw-never-waits ()
  "A side question runs in yolo: a command it runs does not stop to ask
you, and it still has no tool that edits files."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit))
           (seen nil)
           (watch (lambda (agent event &rest args)
                    (when (and (eq event 'status) (eq (xide-agent-role agent) 'btw))
                      (push (car args) seen)))))
      (cl-letf (((symbol-function 'xide-btw-show) #'ignore))
        (add-hook 'xide-agent-event-functions watch)
        (unwind-protect
            (progn
              (let ((c (xide-btw a "run: ls -la")))
                (should (eq (xide-agent-mode c) 'yolo))
                (should (xide-test--wait (lambda () (eq (xide-agent-status c) 'done)) 10))
                (should-not (memq 'waiting seen))
                ;; the command ran, and it answered
                (should (seq-some (lambda (m) (seq-some (lambda (cl) (equal (plist-get cl :name) "run_shell"))
                                                        (plist-get m :calls)))
                                  (xide-agent-messages c)))
                (should (string-match-p "Side answer" (plist-get (car (last (xide-agent-messages c))) :text)))
                ;; Claude Code asks nothing, and the edit tools stay withheld
                (let ((run (car (last (xide-test--claude-runs log)))))
                  (should (equal (cadr (member "--permission-mode" run)) "bypassPermissions"))
                  (should (string-match-p "Edit" (cadr (member "--disallowedTools" run))))))
              ;; edit, the default it had before, stopped there for you
              (setq seen nil)
              (let* ((xide-subagent-roles
                      (cons (cons 'btw (plist-put (copy-sequence (alist-get 'btw xide-subagent-roles)) :mode 'edit))
                            xide-subagent-roles))
                     (c (xide-btw a "run: ls -la")))
                (should (xide-test--wait (lambda () (eq (xide-agent-status c) 'waiting)) 10))
                (xide-agent-approve c)
                (should (xide-test--wait (lambda () (eq (xide-agent-status c) 'done)) 10))))
          (remove-hook 'xide-agent-event-functions watch)))
      ;; on an API provider too: commands without asking, no tool that edits
      (let ((c (xide-agent-create :name "cc/btw-api" :root repo :provider 'mockant :model "mock-a"
                                  :mode (xide-subagent--mode a 'btw) :parent (xide-agent-id a) :role 'btw)))
        (should (eq (xide-agent-mode c) 'yolo))
        (should-not (xide-agent--needs-approval c '(:name "run_shell" :input ((command . "ls -la")))))
        (should-not (seq-intersection '("edit_file" "write_file") (mapcar #'car (xide-agent--tools c)))))))))

(ert-deftest xide-test-network-classify ()
  "Which failures are the network's, and where the network is checked."
  ;; what Claude Code 2.1 says when it cannot reach the API
  (should (xide-cc--net-error-p '((api_error . "connection_failed")
                                  (result . "API Error: Can't reach the API server"))))
  (should (xide-cc--net-error-p '((api_error . "request_timeout") (result . "Request timed out."))))
  ;; a reply the server cut, a bad key, an overloaded API: not the network
  (should-not (xide-cc--net-error-p '((api_error . "unexpected_response")
                                      (result . "API Error: Connection error."))))
  (should-not (xide-cc--net-error-p '((api_error_status . 401)
                                      (result . "Invalid API key · Fix external API key"))))
  (should-not (xide-cc--net-error-p '((api_error_status . 529)
                                      (result . "API Error: Repeated 529 Overloaded errors"))))
  ;; an older Claude Code: only its words tell
  (should (xide-cc--net-error-p '((result . "API Error: Connection error."))))
  (should (xide-cc--net-error-p '((result . "API Error (Request timed out.)"))))
  (should-not (xide-cc--net-error-p '((result . "API Error: 500 Internal server error"))))
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-providers (cons '(oai :name "O" :protocol openai :url "https://api.openai.com/v1")
                                xide-providers))
          (cc (xide-agent-create :name "cc" :root repo :provider 'claude-code))
          (o (xide-agent-create :name "o" :root repo :provider 'oai :model "gpt"))
          (m (xide-agent-create :name "m" :root repo :provider 'mockant :model "mock-a")))
     (let ((process-environment (cons "ANTHROPIC_BASE_URL" process-environment)))
       (should (equal (xide-agent--net-url cc) "https://api.anthropic.com/")))
     (let ((process-environment (cons "ANTHROPIC_BASE_URL=https://gw.example.com:8443/v1"
                                      process-environment)))
       (should (equal (xide-agent--net-url cc) "https://gw.example.com:8443/")))
     (should (equal (xide-agent--net-url o) "https://api.openai.com/"))
     (should-not (xide-agent--net-local-p (xide-agent--net-url o)))
     ;; a server on this machine that does not answer is not the network
     (should (xide-agent--net-local-p (xide-agent--net-url m)))
     (should (xide-agent--net-local-p "http://localhost:11434/"))
     (should-not (xide-agent--offline m "curl: (7) Failed to connect"))
     (should-not (xide-agent-offline-p m)))))

(ert-deftest xide-test-network-resume ()
  "Claude Code gave up reaching the API: the turn waits for the network,
then carries on by itself in the same session."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit))
           (xide-net-check-intervals '(0.05))
           (process-environment (cons "ANTHROPIC_BASE_URL" process-environment))
           (up nil) (probes nil) (infos nil)
           (watch (lambda (_a event &rest args) (when (eq event 'info) (push (car args) infos))))
           (said (lambda () (mapcar (lambda (m) (plist-get m :text))
                                    (seq-filter (lambda (m) (memq (plist-get m :role) '(user assistant)))
                                                (xide-agent-messages a)))))
           (transcript (lambda () (with-current-buffer (xide-chat-buffer a)
                                    (buffer-substring-no-properties (point-min) (point-max))))))
      (cl-letf (((symbol-function 'xide-net-probe)
                 (lambda (url cb) (push url probes) (run-with-timer 0.01 nil cb up))))
        (add-hook 'xide-agent-event-functions watch)
        (unwind-protect
            (progn
              (xide-chat-buffer a)
              (xide-agent-send a "net: write the report")
              (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
              (should (eq (xide-agent-status a) 'working))
              (should (string-prefix-p "Offline (API Error: Can't reach the API server" (car infos)))
              ;; what had streamed of the reply is not kept
              (should (equal (funcall said) '("net: write the report")))
              ;; the chat says so, and the phone
              (should (string-match-p (regexp-quote xide-agent-offline-note) (funcall transcript)))
              (should (eq (plist-get (xide-remote--agent a) :offline) t))
              ;; its API is checked again and again while the network is down
              (should (xide-test--wait (lambda () (>= (length probes) 3)) 5))
              (should (equal (car probes) "https://api.anthropic.com/"))
              (should (xide-agent-offline-p a))
              ;; a message sent meanwhile waits for the turn
              (xide-agent-send a "chat: and then this")
              (should (equal (xide-agent-inputs a) '(("chat: and then this"))))
              ;; back: the same session goes on, told why; then the message
              (setq up t)
              (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
              (should (string-prefix-p "Network is back" (seq-find (lambda (s) (string-prefix-p "Network" s))
                                                                   infos)))
              (let ((runs (xide-test--claude-runs log)))
                (should (= (length runs) 2))
                (should (equal (cadr (member "--resume" (nth 1 runs))) (xide-agent-session a))))
              (should (equal (funcall said)
                             '("net: write the report" "Picked up where I left off (turn 2)"
                               "chat: and then this" "turn 3 of this session")))
              (should-not (xide-agent-net a))
              (should-not (string-match-p (regexp-quote xide-agent-offline-note) (funcall transcript)))
              (should (eq (plist-get (xide-remote--agent a) :offline) :false))
              ;; stopped while it waits: no more checks, it stays stopped
              (setq up nil)
              (xide-agent-send a "net: again")
              (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
              (xide-agent-stop a)
              (should (eq (xide-agent-status a) 'stopped))
              (should-not (xide-agent-net a))
              (setq up t probes nil)
              (xide-test--wait #'ignore 0.3)
              (should (eq (xide-agent-status a) 'stopped))
              (should-not probes)
              ;; an older Claude Code says it in words only
              (setq up nil)
              (xide-agent-send a "oldnet: once more")
              (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
              (setq up t)
              (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
              ;; turned off: the error ends the turn, as it used to
              (let ((xide-net-resume nil))
                (xide-agent-send a "net: no waiting")
                (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'error)) 10))
                (should (string-match-p "Can't reach" (xide-agent-detail a)))))
          (remove-hook 'xide-agent-event-functions watch)))))))

(ert-deftest xide-test-network-resume-api ()
  "An API agent cut off by the network asks again once it is back; what
streamed of the cut-off reply is dropped.  It gives up when it keeps failing."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (live (format "http://127.0.0.1:%d" xide-test--port))
          (dead (format "http://127.0.0.1:%d" (xide-test--free-port)))
          (xide-net-check-intervals '(0.05))
          (up nil) (probes 0)
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a" :mode 'yolo))
          (url (lambda (u) (plist-put (cdr (assq 'mockant xide-providers)) :url u))))
     ;; the mock server is on this machine: as if it were not
     (cl-letf (((symbol-function 'xide-agent--net-local-p) #'ignore)
               ((symbol-function 'xide-net-probe)
                (lambda (_url cb) (cl-incf probes) (run-with-timer 0.01 nil cb up))))
       ;; no connection at all
       (funcall url dead)
       (xide-agent-send a "make answer return 2")
       (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
       (should (xide-test--wait (lambda () (>= probes 2)) 5))
       ;; back: the request goes out again, and the turn runs to its end
       (funcall url live)
       (setq up t)
       (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
       (should (equal (mapcar (lambda (m) (plist-get m :role)) (xide-agent-messages a))
                      '(user assistant tool assistant tool assistant)))
       ;; a reply cut off midway: what came of it is dropped, and asked again
       (setq up nil)
       (xide-agent-send a (format "again CUT-%d" (random 1000000)))
       (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 10))
       (setq up t)
       (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
       (should (equal (last (mapcar (lambda (m) (plist-get m :text)) (xide-agent-messages a)))
                      '("Done: answer() now returns 2.")))
       (should-not (seq-find (lambda (m) (string-match-p "Half an ans" (or (plist-get m :text) "")))
                             (xide-agent-messages a)))
       ;; it keeps failing although the API seems to answer: it gives up
       (funcall url dead)
       (xide-agent-send a "and once more")
       (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'error)) 15))
       (should (string-match-p "curl: (7)" (xide-agent-detail a)))
       (should-not (xide-agent-net a))))))

(ert-deftest xide-test-network-stall ()
  "A reply gone silent is left alone while the network works; when the
network is down it is given up, and the turn carries on once it is back.
A running tool is never suspected."
  (xide-test--with-env
   (xide-test--with-claude
    (when xide-net--watch (cancel-timer xide-net--watch) (setq xide-net--watch nil))
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'edit))
           (xide-net-check-intervals '(0.05))
           (xide-net-stall-seconds 0.3)
           (xide-net--watch-interval 0.1)
           (up t) (probes 0))
      (cl-letf (((symbol-function 'xide-net-probe)
                 (lambda (_url cb) (cl-incf probes) (run-with-timer 0.01 nil cb up))))
        (unwind-protect
            (progn
              (xide-agent-send a "stall: think hard")
              (should (xide-test--wait (lambda () (> probes 0)) 5))
              (let ((p (xide-agent-proc a)))
                ;; the network works: the silent reply is left alone
                (xide-test--wait #'ignore 0.3)
                (should (process-live-p p))
                (should (eq (xide-agent-status a) 'working))
                (should-not (xide-agent-offline-p a))
                ;; it is down: the reply is given up, and the turn waits
                (setq up nil)
                (should (xide-test--wait (lambda () (xide-agent-offline-p a)) 5))
                (should (xide-test--wait (lambda () (not (process-live-p p))) 2)))
              (setq up t)
              (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
              (should (equal (plist-get (car (last (xide-agent-messages a))) :text)
                             "Picked up where I left off (turn 2)"))
              ;; while a tool runs, silence is no sign of a dead connection
              (let ((p (make-process :name "xide-test-sleep" :command '("sleep" "5") :noquery t)))
                (setf (xide-agent-proc a) p)
                (process-put p :xide-net t)
                (xide-cc--event a '((type . "assistant")
                                    (message (content . [((type . "tool_use") (id . "t9") (name . "Bash")
                                                          (input (command . "make test")))]))))
                (should-not (process-get p :xide-net))
                (xide-cc--event a '((type . "user")
                                    (message (content . [((type . "tool_result") (tool_use_id . "t9")
                                                          (content . "ok"))]))))
                (should (process-get p :xide-net))
                (delete-process p)
                (setf (xide-agent-proc a) nil)))
          (when xide-net--watch (cancel-timer xide-net--watch) (setq xide-net--watch nil))))))))

(ert-deftest xide-test-btw-context ()
  "Without a session to fork, the side thread gets the recent conversation."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (p (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a")))
     (setf (xide-agent-messages p)
           (list (list :role 'user :text "first task")
                 (list :role 'assistant :text "working on it")
                 (list :role 'tool :text "tool noise")
                 (list :role 'user :text (make-string 300 ?z))
                 (list :role 'assistant :text "latest reply")))
     (let ((pr (xide-btw-prompt p "why?")))
       (should (string-match-p "\\[user\\] first task\n\n\\[agent\\] working on it" pr))
       (should-not (string-match-p "tool noise" pr))
       (should (< (string-search "[agent] latest reply" pr) (string-search "Question:" pr)))
       (should (string-suffix-p "Question:\nwhy?" pr))
       (should (string-match-p (regexp-quote (xide-agent-root p)) pr)))
     ;; the oldest messages go first when it is too long
     (let ((xide-btw-context-limit 330))
       (let ((ctx (xide-btw--context p)))
         (should (<= (length ctx) 340))
         (should-not (string-match-p "first task" ctx))
         (should (string-suffix-p "[agent] latest reply" ctx))))
     ;; a forked thread needs none of it
     (should-not (string-match-p "first task" (xide-btw-prompt p "why?" "sid"))))))

(ert-deftest xide-test-confirm-kill-emacs ()
  "Quitting Emacs asks first while agents are busy."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
          (b (xide-agent-create :name "b" :root repo :provider 'mockant :model "mock-a"))
          asked (answer nil))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (push q asked) answer)))
       ;; nothing busy: no question
       (should (xide--confirm-kill-emacs))
       (should-not asked)
       (setf (xide-agent-status a) 'working (xide-agent-status b) 'waiting)
       (should-not (xide--confirm-kill-emacs))
       (should (string-match-p "2 agents are still busy (working: a; waiting for you: b)" (car asked)))
       (setq answer t)
       (should (xide--confirm-kill-emacs))
       ;; it can be turned off
       (setq asked nil)
       (let ((xide-confirm-kill-emacs nil)) (should (xide--confirm-kill-emacs)))
       (should-not asked)))))

(ert-deftest xide-test-logo ()
  "The HUD logo's light follows the fleet; terminals get it as text."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
          (b (xide-agent-create :name "b" :root repo :provider 'mockant :model "mock-a")))
     (should (eq (xide-logo-led) 'lime))
     (setf (xide-agent-status a) 'working)
     (should (eq (xide-logo-led) 'blue))
     (setf (xide-agent-status b) 'waiting)
     (should (eq (xide-logo-led) 'amber))
     (setf (xide-agent-status b) 'error)
     (should (eq (xide-logo-led) 'red))
     (let ((svg (xide-logo-svg 'amber 20)))
       (should (string-match-p "width='60' height='20'" svg))
       (should (string-match-p (regexp-quote (xide-c 'amber)) svg)))
     ;; no images here (batch): the same marks as text
     (should (equal (substring-no-properties (xide-logo 'lime)) "❯x_ XIDE"))
     (should (equal (substring-no-properties (xide-logo 'lime nil t)) "❯x_"))
     (should (string-match-p "viewBox='0 0 24 24' width='16' height='16'"
                             (xide-logo-svg 'lime 16 t))))))

(defconst xide-test--diff
  "commit abc123
Author: Dev <dev@example.com>

    Fix things

diff --git a/src/app.py b/src/app.py
index 111..222 100644
--- a/src/app.py
+++ b/src/app.py
@@ -1,4 +1,5 @@
 import os
-x = 1
+x = 2
+y = 3
 def f():
\treturn x
diff --git a/new.txt b/new.txt
new file mode 100644
--- /dev/null
+++ b/new.txt
@@ -0,0 +1 @@
+hello
"
  "A git show output with two files.")

(ert-deftest xide-test-sbs-parse ()
  (let* ((parsed (xide-sbs-parse xide-test--diff))
         (files (cdr parsed))
         (app (car files))
         (rows (plist-get (car (plist-get app :hunks)) :rows)))
    (should (string-match-p "Fix things" (car parsed)))
    (should (= (length files) 2))
    (should (equal (plist-get app :path) "src/app.py"))
    (should (= (plist-get app :added) 2))
    (should (= (plist-get app :removed) 1))
    ;; The removed line pairs with the first added line; the second stands alone.
    (should (equal (nth 1 rows) '(2 "x = 1" 2 "x = 2" change)))
    (should (equal (nth 2 rows) '(nil nil 3 "y = 3" add)))
    (should (equal (nth 3 rows) '(3 "def f():" 4 "def f():" context)))
    (should (eq (plist-get (nth 1 files) :status) 'new))
    (should (equal (xide-sbs--changed-span "x = 1" "x = 2") '(4 5 4 5)))
    ;; where each part is in the text
    (let ((of (lambda (part) (substring xide-test--diff (plist-get part :at) (plist-get part :end)))))
      (should (equal (apply #'concat (mapcar of files))
                     (substring xide-test--diff (string-search "diff --git" xide-test--diff))))
      (should (string-prefix-p "@@ -1,4 +1,5 @@" (funcall of (car (plist-get app :hunks)))))))
  ;; which lines have no newline after them; what an empty file is
  (let ((files (cdr (xide-sbs-parse "diff --git a/a b/a
--- a/a
+++ b/a
@@ -1,2 +1,2 @@
 one
-two
\\ No newline at end of file
+2
\\ No newline at end of file
@@ -7 +7,2 @@
 seven
+eight
\\ No newline at end of file
diff --git a/b b/b
new file mode 100644
index 0000000..e69de29
diff --git a/c b/c
deleted file mode 100644
index e69de29..0000000
"))))
    (should (equal (mapcar (lambda (h) (plist-get h :bare)) (plist-get (car files) :hunks)) '((2 . 2) (nil . 8))))
    (should (equal (mapcar (lambda (f) (list (plist-get f :path) (plist-get f :status) (plist-get f :hunks))) (cdr files))
                   '(("b" new nil) ("c" deleted nil))))))

(defun xide-test--face-keys ()
  "Attributes of the faces that the current buffer's text has, display strings too."
  (let ((keys nil))
    (letrec ((look (lambda (face)
                     (cond ((keywordp (car-safe face))
                            (cl-loop for k in face by #'cddr do (cl-pushnew k keys)))
                           ((consp face) (mapc look face)))))
             (text (lambda (obj at end)
                     (while (< at end)
                       (funcall look (get-text-property at 'face obj))
                       (let ((shown (get-text-property at 'display obj)))
                         (when (stringp shown) (funcall text shown 0 (length shown))))
                       (setq at (next-property-change at obj end))))))
      (funcall text nil (point-min) (point-max)))
    keys))

;; A diff's faces had an attribute of XIDE's own, :emph.  Emacs logged that
;; each time it drew one: a little scrolling filled *Messages* with it.
(ert-deftest xide-test-faces-are-faces ()
  "The text that XIDE draws has only attributes that Emacs knows."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (known (mapcar #'car face-attribute-name-alist))
          (a (xide-agent-create :name "look" :root repo :home repo :provider 'mockant :model "mock-a"))
          (look (lambda ()
                  (let ((keys (xide-test--face-keys)))
                    (should (memq :foreground keys))
                    (should-not (seq-difference keys (append known '(:family :foundry :width :height :inherit))))))))
     (with-current-buffer (window-buffer (xide-view-diff xide-test--diff "commit abc123" repo))
       (funcall look)
       (xide-sbs-show-all)
       (funcall look)
       ;; what is different in a line stands out
       (let ((faces (xide-sbs--faces)))
         (goto-char (point-min))
         (search-forward "x = 1")
         (should (member (alist-get 'del-part faces) (ensure-list (get-text-property (1- (point)) 'face))))
         (should-not (member (alist-get 'del-part faces) (ensure-list (get-text-property (- (point) 2) 'face))))
         (search-forward "x = 2")
         (should (member (alist-get 'add-part faces) (ensure-list (get-text-property (1- (point)) 'face))))))
     (setq xide--active-agent a)
     (dolist (xide-style '(cockpit classic))
       (dolist (panel '(agents git models map))
         (xide-render-panel panel)
         (with-current-buffer (xide-panel-buffer panel) (funcall look))))
     (with-current-buffer (xide-chat-buffer a)
       (xide-agent--emit a 'user "look at src/app.py")
       (xide-agent--emit a 'text "# One\n- `two` **three** [four](a.b)\n\n```py\nx = 1\n```\n| a | b |\n|---|---|\n| 1 | 2 |\nDone.\n")
       (xide-agent--emit a 'tool-call (list :id "1" :name "edit_file" :input '((path . "src/app.py") (old_string . "a") (new_string . "b"))))
       (xide-agent--emit a 'tool-result (list :id "1" :name "edit_file") "ok" nil)
       (xide-agent--emit a 'assistant-end nil)
       (funcall look)))))

(ert-deftest xide-test-viewer-in-a-narrow-window ()
  "What a diff says behind a path, its keys and the viewer's buttons stay in
sight: of a long path the first directories go."
  (xide-test--with-env
   (let* ((root (make-temp-file "xide-sbs" t)) (cols 68) (long "src/components/checkout/summary/PaymentMethodSelector.tsx")
          (diff (replace-regexp-in-string "src/app.py" long xide-test--diff t t))
          (rows (lambda ()
                  (let ((rows (xide-test--drawn (point-min) (point-max))))
                    (dolist (r rows) (should (<= (string-width r) (1- cols))))
                    rows)))
          (row (lambda (text) (seq-find (lambda (r) (string-search text r)) (funcall rows)))))
     (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
       (with-current-buffer (window-buffer (xide-view-diff diff "commit abc123" root))
         (should (equal (funcall row "…/") "   1  M  …/checkout/summary/PaymentMethodSelector.tsx     +2 -1   "))
         (should (equal (funcall row "new.txt") (concat "   2  A  new.txt" (make-string 42 ?\s) "+1 -0   ")))
         (should (string-match-p "\\` CHANGED FILES (2)\\'" (funcall row "CHANGED")))
         ;; all the keys, in two rows
         (should (equal (length (seq-filter (lambda (r) (string-match-p "refresh\\|close" r)) (funcall rows))) 1))
         (should (string-search "close" (nth 1 (funcall rows))))
         (xide-sbs-show-all)
         (should (equal (funcall row "▌ …") " ▌ …/checkout/summary/PaymentMethodSelector.tsx  +2 -1  M"))
         (should (equal (funcall row "▌ n") " ▌ new.txt  +1 -0  [new]"))
         (xide-sbs-open long)
         (should (equal (funcall row "◂ FILES") " ◂ FILES  1/2  …/checkout/summary/PaymentMethodSelector.tsx"))
         ;; a search, or a copy, has all of it
         (goto-char (point-min))
         (should (search-forward (concat " ◂ FILES  1/2  " long) nil t))
         ;; with more room
         (setq cols 120)
         (xide-sbs--resize (selected-window))
         (should (equal (funcall row "▌ ") (concat " ▌ " long "  +2 -1  [modified]")))
         (xide-sbs-list)
         (should (string-search "find one by name" (funcall row "CHANGED")))
         (should (string-search (concat "M  " long "  ") (funcall row long))))
       ;; the title: what is behind the path goes, then directories; any other
       ;; one is cut at its end
       (with-temp-buffer
         (xide-view-file (progn (xide-test--write root long "1\n") (expand-file-name long root)) 12)
         (insert "2")
         (dolist (back '(nil t))
           (cl-letf (((symbol-function 'xide-float--back-p) (lambda (_) back)))
             (dolist (c '(60 68 90 400))
               (setq cols c)
               (let* ((bar (xide-float--header)) (gap (text-property-not-all 0 (length bar) 'display nil bar))
                      (right (pcase (get-text-property gap 'display bar) (`(space :align-to (- right ,n)) n))))
                 ;; it ends where the buttons begin, and they fit there
                 (should (<= (string-width bar 0 gap) (- cols right)))
                 (should (<= (string-width bar (1+ gap)) right))
                 (should (string-suffix-p (pcase c (400 ":12  ● modified") (90 "/PaymentMethodSelector.tsx  ● modified")
                                            (_ "…  ● modified"))
                                          (substring-no-properties bar 0 gap)))))))
         (set-buffer-modified-p nil))
       (with-temp-buffer
         (let ((title (lambda (width) (setq cols width) (substring-no-properties (xide-float--title-for (- cols 22)))))
               (path (propertize "src/login/form.tsx" 'xide-path t 'face 'bold)))
           (setq xide-float--title (concat "FILE // " path ":12"))
           (should (equal (mapcar title '(51 50 45 40 36)) '("FILE // src/login/form.tsx:12" "FILE // src/login/form.tsx" "FILE // …/form.tsx" "FILE // …/form.tsx" "FILE // form.…")))
           (should (equal (get-text-property 8 'face (xide-float--title-for 20)) 'bold))
           (setq xide-float--title "Plan · the whole checkout")
           (should (equal (mapcar title '(47 46 20)) '("Plan · the whole checkout" "Plan · the whole checko…" ""))))))
     (delete-directory root t))))

(ert-deftest xide-test-sbs-view ()
  (xide-test--with-env
    (let* ((root (make-temp-file "xide-sbs" t))
           (win (xide-view-diff xide-test--diff "commit abc123" root)))
      (unwind-protect
          (let ((buf (window-buffer win)))
            ;; Batch has no child frames: the viewer falls back to the main window.
            (should (window-live-p win))
            (with-current-buffer buf
              (should (derived-mode-p 'xide-sbs-mode))
              (should xide-float-mode)
              ;; Two files: the viewer opens on the list of changed files,
              ;; RET right away opens the first, n and p go from one to the other
              (should (equal (get-text-property (window-point win) 'xide-sbs-pick) "src/app.py"))
              (goto-char (point-min))
              (should (search-forward "CHANGED FILES (2)" nil t))
              (should-not (search-forward "x = 1" nil t))
              (goto-char (point-min))
              (xide-sbs-next-file)
              (should (equal (get-text-property (point) 'xide-sbs-pick) "src/app.py"))
              (xide-sbs-next-hunk)
              (should (equal (get-text-property (point) 'xide-sbs-pick) "new.txt"))
              (xide-sbs-prev-hunk)
              (should (equal (get-text-property (point) 'xide-sbs-pick) "src/app.py"))
              (xide-sbs-next-file)
              (should (equal (get-text-property (point) 'xide-sbs-pick) "new.txt"))
              ;; RET shows that file's diff alone
              (xide-sbs-visit)
              (should (equal xide-sbs--only "new.txt"))
              (goto-char (point-min))
              (should (search-forward "hello" nil t))
              (goto-char (point-min))
              (should-not (search-forward "x = 1" nil t))
              ;; N/P switch files; l goes back to the list, on that file
              (xide-sbs-prev-file)
              (should (equal xide-sbs--only "src/app.py"))
              (xide-sbs-list)
              (should-not xide-sbs--only)
              (should (equal (get-text-property (point) 'xide-sbs-pick) "src/app.py"))
              ;; f finds a file by name
              (xide-sbs-find-file "new.txt")
              (should (equal xide-sbs--only "new.txt"))
              ;; a: every diff one after another, as before
              (xide-sbs-show-all)
              (goto-char (point-min))
              (should (search-forward "x = 1" nil t))
              ;; Old text on the left, new text on the same row on the right.
              (should (string-match-p "x = 1.*│.*x = 2"
                                      (buffer-substring (line-beginning-position)
                                                        (line-end-position))))
              (should (equal (get-text-property (point) 'xide-sbs-file) "src/app.py"))
              (should (= (get-text-property (point) 'xide-sbs-line) 2))
              (goto-char (point-min))
              (xide-sbs-next-hunk)
              (should (get-text-property (point) 'xide-sbs-hunk))
              (xide-sbs-next-file)
              (should (equal (get-text-property (point) 'xide-sbs-file) "new.txt"))
              (xide-sbs-find-file "src/app.py")
              (should (get-text-property (point) 'xide-sbs-filehead))
              (should (equal (get-text-property (point) 'xide-sbs-file) "src/app.py"))
              ;; the same diff again keeps the view; another diff starts on its list
              (xide-view-diff xide-test--diff "commit abc123" root)
              (should xide-sbs--all)
              (xide-view-diff (replace-regexp-in-string "hello" "bye" xide-test--diff)
                              "commit abc123" root)
              (should-not xide-sbs--all)
              (goto-char (point-min))
              ;; the keys of a view use what was parsed as it was opened
              (cl-letf (((symbol-function 'xide-sbs-parse) (lambda (_) (error "Parsed again"))))
                (xide-sbs-open "new.txt")
                (should (search-forward "bye" nil t))
                (xide-sbs-prev-file)
                (xide-sbs-list)))
            ;; the last few are kept, and the one you look at
            (dotimes (i 8) (xide-view-diff xide-test--diff (format "commit %d" i) root))
            (should-not (buffer-live-p buf))
            (should (equal (sort (delq nil (mapcar (lambda (b) (and (string-prefix-p "*xide-diff: " (buffer-name b))
                                                                    (buffer-name b)))
                                                   (buffer-list)))
                                 #'string<)
                           (mapcar (lambda (i) (format "*xide-diff: commit %d*" i)) '(3 4 5 6 7))))
            (let ((other (split-window)) (old (get-buffer "*xide-diff: commit 3*")))
              (set-window-buffer other old)
              (dotimes (i 8) (xide-view-diff xide-test--diff (format "commit 1%d" i) root))
              (should (eq (window-buffer other) old))
              (should-not (get-buffer "*xide-diff: commit 4*"))
              (delete-window other)))
        (dolist (b (buffer-list)) (when (string-prefix-p "*xide-diff: " (buffer-name b)) (kill-buffer b)))
        (delete-directory root t)))))

;; RET opens the file where the diff is: at the first change of the hunk
;; n goes to (it opened at line 1), and at a removed line's place in the file
;; as it is now, whatever was added above it.
(ert-deftest xide-test-sbs-lines ()
  (xide-test--with-env
    (let ((buf (window-buffer (xide-view-diff "diff --git a/f b/f
--- a/f
+++ b/f
@@ -1,2 +1,4 @@
 one
+two
+three
 four
@@ -10,4 +12,3 @@ def x():
 ten
 eleven
-twelve
 thirteen
@@ -20,2 +21,0 @@
-gone
-gone too
" "lines" temporary-file-directory)))
          (line (lambda (text) (goto-char (point-min)) (search-forward text)
                  (get-text-property (line-beginning-position) 'xide-sbs-line))))
      (unwind-protect
          (with-current-buffer buf
            (should (equal (mapcar line '("@@ -1,2" "two" "four" "@@ -10,4" "eleven" "twelve" "thirteen"
                                          "@@ -20,2" "gone too"))
                           '(2 2 4 13 13 13 14 21 21))))
        (kill-buffer buf)))))

(ert-deftest xide-test-view-file ()
  (xide-test--with-env
    (let* ((file (make-temp-file "xide-view" nil ".txt" "one\ntwo\nthree\n"))
           (win (xide-view-file file 3)))
      (unwind-protect
          (with-current-buffer (window-buffer win)
            (should (equal buffer-file-name file))
            (should xide-float-mode)
            (should (= (line-number-at-pos (window-point win)) 3))
            (with-selected-window win (xide-float-close))
            (should-not xide-float-mode))
        (kill-buffer (get-file-buffer file))
        (delete-file file)))))

(ert-deftest xide-test-tone ()
  (let ((xide-ui-tone 'soft) (xide-ui-palette nil))
    (should (equal (xide-c 'fg) (alist-get 'fg (alist-get 'soft xide-ui-palettes))))
    (with-temp-buffer
      (xide-ui-setup-buffer)
      (should (= (length xide-ui--remaps) 7))
      (let ((xide-theme nil))
        (xide-set-tone 'neon)
        (should (equal (xide-c 'cyan) "#00e5ff"))
        ;; Recoloring replaces the remappings instead of piling them up.
        (should (= (length xide-ui--remaps) 7))
        (xide-set-tone 'soft)))
    (let ((xide-ui-palette '((fg . "#123456"))))
      (should (equal (xide-c 'fg) "#123456"))
      (should (equal (xide-c 'bg) (alist-get 'bg (alist-get 'soft xide-ui-palettes))))))
  (xide-ui-apply-faces))

(ert-deftest xide-test-quit-restores-look ()
  "Leaving XIDE gives Emacs back its own theme, seams and frame title."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme 'xide-cyber) (xide-frame-style t)
          (xide-style 'cockpit)
          (use-dialog-box t)
          (frame-title-format "my-emacs %b")
          (divider (face-attribute 'window-divider :foreground nil))
          (themes custom-enabled-themes))
     (window-divider-mode -1)
     (delete-other-windows)
     (set-frame-parameter nil 'menu-bar-lines 1)
     (xide repo)
     (should (custom-theme-enabled-p 'xide-cyber))
     (require 'diff-mode)
     ;; (of 256 colors the nearest to a tint is a gray, of 8 it is black)
     (cl-flet ((spec (face colors)
                 (cl-letf (((symbol-function 'display-color-cells) (lambda (&optional _) colors)))
                   (face-spec-choose (cadr (assq 'xide-cyber (get face 'theme-face)))))))
       (should (equal (mapcar (lambda (n) (plist-get (spec 'diff-added n) :background)) '(16777216 256 8))
                      (list (xide-mix 'bg 'lime 0.12) "#005f00" nil)))
       (should (equal (plist-get (spec 'diff-refine-removed 256) :background) "#870000"))
       (dolist (mark '(region match lazy-highlight show-paren-match))
         (should (stringp (plist-get (spec mark 256) :background)))
         (should (plist-get (spec mark 8) :inverse-video)))
       (should-not (plist-get (spec 'isearch 8) :weight)))
     ;; the HUD is the top of the frame: no menu bar while XIDE runs
     (should (eql (frame-parameter nil 'menu-bar-lines) 0))
     (should window-divider-mode)
     (should-not (equal frame-title-format "my-emacs %b"))
     ;; no dialog boxes: Emacs reads nothing while one is open
     (should-not use-dialog-box)
     ;; nor does the frame grow for the panels
     (should (frame-parameter nil 'min-width))
     (should (advice-member-p #'xide-ui--nearest-color 'tty-color-approximate))
     (xide-quit)
     (should-not (advice-member-p #'xide-ui--nearest-color 'tty-color-approximate))
     (should use-dialog-box)
     (should-not (or (frame-parameter nil 'min-width) (frame-parameter nil 'min-height)))
     (should-not (custom-theme-enabled-p 'xide-cyber))
     (should (equal custom-enabled-themes themes))
     (should-not window-divider-mode)
     (should (equal frame-title-format "my-emacs %b"))
     (should (eql (frame-parameter nil 'menu-bar-lines) 1))
     (should (equal (face-attribute 'window-divider :foreground nil) divider))
     (should-not (seq-some (lambda (w) (xide--own-buffer-p (window-buffer w)))
                           (window-list nil 'no-mini)))
     ;; and coming back restyles again, the frame's title too
     (xide)
     (should-not (equal frame-title-format "my-emacs %b"))
     (should (custom-theme-enabled-p 'xide-cyber))
     (xide-quit)
     (should-not (custom-theme-enabled-p 'xide-cyber)))))

(defun xide-test--tty-colors (cells)
  "The table of colors that Emacs has for a terminal with CELLS of them."
  (let ((n -1) (steps '(0 95 135 175 215 255)))
    (cl-flet ((color (r g b) (setq n (1+ n)) (list (format "color-%d" n) n (* 257 r) (* 257 g) (* 257 b))))
      (append
       (cl-loop for (r g b) in '((0 0 0) (205 0 0) (0 205 0) (205 205 0) (0 0 238) (205 0 205) (0 205 205)
                                 (229 229 229))
                collect (color r g b))
       (and (> cells 8)
            (cl-loop for (r g b) in '((127 127 127) (255 0 0) (0 255 0) (255 255 0) (92 92 255) (255 0 255)
                                      (0 255 255) (255 255 255))
                     collect (color r g b)))
       (and (> cells 16)
            (append (cl-loop for r in steps append
                             (cl-loop for g in steps append (cl-loop for b in steps collect (color r g b))))
                    (cl-loop for v from 8 to 238 by 10 collect (color v v v))))))))

(defmacro xide-test--with-colors (cells &rest body)
  "BODY as if on a terminal with CELLS colors.
\\=`(shown COLOR)' is the index of the one that XIDE takes for COLOR."
  (declare (indent 1))
  `(let ((table (xide-test--tty-colors ,cells)))
     (cl-letf (((symbol-function 'tty-color-alist) (lambda (&optional _) table))
               ((symbol-function 'display-color-cells) (lambda (&optional _) ,cells)))
       (cl-flet ((shown (c) (cadr (xide-ui--nearest-color (symbol-function 'tty-color-approximate)
                                                          (color-values-from-color-spec (xide-c c))))))
         ,@body))))

(ert-deftest xide-test-terminal-colors ()
  "In a terminal with 256 colors the backdrops are grays, each a step
lighter than the one below, and the lines of a diff red and green."
  (let ((xide-ui-palette nil))
    (xide-test--with-colors 256
      (let ((xide-ui-tone 'deep))
        (should (equal (mapcar #'shown '(gap base bg float bg-hi)) '(232 233 234 235 236)))
        ;; the text on them can be read, and accents stay what they are
        (should (> (shown 'faint) 238))
        (dolist (c '(blue cyan lime amber violet magenta red)) (should (< (shown c) 232)))
        ;; (the first 16 are what the terminal says they are)
        (dolist (c '("#cd0000" "#000000" "#e5e5e5")) (should (> (shown c) 15))))
      (dolist (xide-ui-tone '(soft neon))
        (let ((backdrops (mapcar #'shown '(gap base bg float))))
          (should (>= (apply #'min backdrops) 232))
          (should (equal backdrops (sort (copy-sequence backdrops) #'<)))))
      (let ((faces (xide-sbs--faces)))
        (should (equal (mapcar (lambda (f) (shown (plist-get (alist-get f faces) :background)))
                               '(del del-part add add-part))
                       '(52 88 22 28))))
      (should (eq (plist-get (xide-ui--on-color 'lime 'bg) :weight) 'bold)))
    (cl-letf (((symbol-function 'display-color-cells) (lambda (&optional _) 16777216)))
      (should (equal (plist-get (alist-get 'add (xide-sbs--faces)) :background) (xide-mix 'bg 'lime 0.14))))))

(ert-deftest xide-test-terminal-few-colors ()
  "With 8 colors, as in tmux, or 16 the backdrops are black, not green,
gray text can be read on them, and red is red."
  (let ((xide-ui-palette nil))
    (dolist (cells '(8 16))
      (xide-test--with-colors cells
        (dolist (xide-ui-tone '(deep soft neon))
          (dolist (c `(gap base bg bg-alt bg-hi float ,(xide-mix 'bg 'amber 0.10) ,(xide-mix 'base 'magenta 0.3)
                           ,(xide-mix 'float 'blue 0.13) ,(xide-mix 'bg 'lime 0.14)))
            (should (eq (shown c) 0)))
          (dolist (c '(fg dim faint)) (should-not (memq (shown c) '(0 4))))
          (should (eq (shown 'fg) 7))
          (should (memq (shown 'red) '(1 9)))
          (should (memq (shown 'amber) '(1 3 9 11)))
          ;; white on red, black on green
          (let ((faces (xide-sbs--faces)))
            (should (equal (mapcar (lambda (f) (mapcar (lambda (k) (shown (plist-get (alist-get (car f) faces) k)))
                                                       (cdr f)))
                                   '((del :foreground :background) (del-part :background)
                                     (add :foreground :background) (add-part :background)))
                           '((7 1) (1) (0 2) (2))))))
        (let ((xide-ui-tone 'deep))
          (should (equal (mapcar #'shown '(dim faint)) (if (= cells 8) '(7 7) '(8 8))))
          (should (equal (mapcar (lambda (c) (% (shown c) 8)) '(lime amber magenta cyan)) '(2 3 5 6)))
          ;; dark blue would be hard to read
          (should-not (eq (shown (xide-mix 'dim 'violet 0.3)) 4))
          ;; what is gray, and nothing else, Emacs knows itself
          (should (eq (shown "#4d4d4d") (if (= cells 8) 0 8))))
        ;; most of these terminals show bold black as gray, on gray as nothing
        (should (eq (plist-get (xide-ui--on-color 'dim 'bg) :weight) 'normal))
        (dolist (s (list (xide-chip "x" 'bg 'dim) (xide-pill "x" 'dim t) (xide-key "x" "y")
                         (with-temp-buffer (xide-chat--button "x" 'bg 'dim #'ignore "") (buffer-string))))
          (should (eq (plist-get (get-text-property 0 'face s) :weight) 'normal)))))))

(ert-deftest xide-test-chat-beginning-of-line ()
  "C-a on the prompt line stops where the input starts, not before the prompt."
  (with-temp-buffer
    (insert "transcript\nclaude > ")
    (setq-local xide-chat--input (point-marker))
    (insert "fix the parser\nsecond line")
    (goto-char (point-max))
    (xide-chat-beginning-of-line 1)          ; second input line: real line start
    (should (bolp))
    (forward-line -1) (end-of-line)
    (xide-chat-beginning-of-line 1)          ; prompt line: input start
    (should (= (point) xide-chat--input))
    (xide-chat-beginning-of-line 1)          ; again: stays there
    (should (= (point) xide-chat--input))
    (goto-char (point-min)) (end-of-line)
    (xide-chat-beginning-of-line 1)          ; transcript: as usual
    (should (bobp))
    (visual-line-mode 1)                     ; the chat wraps long lines
    (goto-char xide-chat--input) (end-of-line)
    (xide-chat-beginning-of-line 1)
    (should (= (point) xide-chat--input)))
  ;; visual-line-mode remaps C-a: the chat's own binding must still win
  (with-temp-buffer
    (xide-chat-mode)
    (visual-line-mode 1)
    (should (eq (key-binding (kbd "C-a")) #'xide-chat-beginning-of-line))
    (should (eq (key-binding (kbd "<home>")) #'xide-chat-beginning-of-line))))

(ert-deftest xide-test-cockpit-worktree-on-demand ()
  "The cockpit opens without the worktree panel; G / C-c a g toggles it."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit)
          (xide-initially-hidden-panels nil)
          (xide--hidden-panels (xide--default-hidden-panels)))
     (should (memq 'git xide--hidden-panels))
     (delete-other-windows)
     (xide repo)
     (should (xide--panel-window 'agents))
     (should-not (xide--panel-window 'git))
     (xide-toggle-git)
     (should (xide--panel-window 'git))
     (xide-toggle-git)
     (should-not (xide--panel-window 'git))
     (should (xide--panel-window 'agents))
     (xide-quit))))

(ert-deftest xide-test-multi-project ()
  "Several projects in one XIDE: sections in the fleet, fold, close, restore."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((ra (xide-dir (xide-test--repo)))
          (rb (xide-dir (xide-test--repo)))
          (xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit)
          (fleet (lambda ()
                   (xide-render-panel 'agents)
                   (with-current-buffer (xide-panel-buffer 'agents) (buffer-string)))))
     (delete-other-windows)
     (xide ra)
     (let ((a1 (xide-agent-create :name "alpha" :root ra :provider 'mockant :model "mock-a")))
       (should (equal (xide-agent-home a1) ra))
       ;; a second project opens in the same XIDE and becomes current
       (xide-open-project rb)
       (should (equal xide-projects (list ra rb)))
       (should (equal xide-project rb))
       (let ((b1 (xide-agent-create :name "beta" :root rb :provider 'mockant :model "mock-a")))
         (should (equal (xide-agent-home b1) rb))
         ;; focusing an agent makes its project current; new agents follow DIR's project
         (xide-select-agent a1)
         (should (equal xide-project ra))
         (should (equal (xide-agent-home (xide-new-agent rb nil "gamma")) rb))
         (xide-select-agent a1)
         (should (equal (xide--fresh-name (xide-project-name ra)) (concat (xide-project-name ra) "-1")))
         ;; one section per project, in the order they were opened
         (let ((txt (funcall fleet)))
           (should (string-match-p "2 projects" txt))
           (should (< (string-search (xide-project-name ra) txt) (string-search "alpha" txt)
                      (string-search (xide-project-name rb) txt) (string-search "beta" txt))))
         ;; a folded section is one line; focusing one of its agents unfolds it
         (with-current-buffer (xide-panel-buffer 'agents)
           (goto-char (point-min))
           (xide-list-next-project)
           (xide-list-next-project)
           (should (equal (xide-list--head-at-point) rb))
           (xide-list-toggle-card))
         (should (member rb xide-list-folded))
         (should-not (string-match-p "beta" (funcall fleet)))
         (xide-select-agent b1)
         (should-not (member rb xide-list-folded))
         (should (string-match-p "beta" (funcall fleet)))
         ;; closing a project saves its agents and takes them out of the fleet
         (xide-close-project rb)
         (should (equal xide-projects (list ra)))
         (should (equal xide-project ra))
         (should-not (memq b1 xide--agents))
         (should (eq (xide-active-agent) a1))
         (should (file-exists-p (xide--agent-file b1)))
         (xide-open-project rb)
         (should (equal (sort (mapcar #'xide-agent-name xide--agents) #'string<)
                        '("alpha" "beta" "gamma")))
         (xide--save-all)
         (xide-quit)
         ;; next session: both projects come back, the focused agent too
         (xide--release-lock)
         (setq xide--agents nil xide--active-agent nil xide-project nil
               xide-projects nil xide--project-focus nil)
         (xide)
         (should (equal xide-projects (list ra rb)))
         (should (equal (xide-agent-name (xide-active-agent)) "beta"))
         (xide-quit))))))

(ert-deftest xide-test-mission-plan-format ()
  "A plan parses from the planner's block and round-trips through the review text."
  (let* ((text (concat "Summary.\n```xide-plan\n"
                       "{\"contracts\": \"c\", \"items\": [{\"id\": 1, \"title\": \"A\", \"branch\": \"Part A\","
                       " \"deps\": [], \"tier\": \"code\", \"task\": \"do a\\nwell\", \"accept\": \"ok\", \"test\": \"make\"},"
                       " {\"id\": \"2\", \"title\": \"B\", \"deps\": [\"1\"], \"tier\": \"chore\", \"task\": \"b\"}]}\n```\n"))
         (plan (xide-mission-parse-plan text))
         (items (cdr plan)))
    (should (equal (car plan) "c"))
    (should (equal (mapcar (lambda (it) (plist-get it :id)) items) '("1" "2")))
    (should (equal (plist-get (car items) :branch) "part-a"))
    (should (equal (plist-get (cadr items) :branch) "b"))
    (should (equal (plist-get (cadr items) :deps) '("1")))
    ;; Tests are the user's unless `xide-mission-run-tests'.
    (let ((xide-mission-checks '((code (review test)) (chore review) (x test))))
      (let ((xide-mission-run-tests nil))
        (should (equal (xide-mission--checks 'code) '(review)))
        (should (equal (xide-mission--checks 'chore) '(review)))
        (should (equal (xide-mission--checks 'x) nil)))
      (let ((xide-mission-run-tests t))
        (should (equal (xide-mission--checks 'code) '((review test))))))
    (let ((w (xide-agent--create :role 'worker)))
      (let ((xide-mission-run-tests nil))
        (should (xide-agent-shell-ok-p w "git diff"))
        (should-not (xide-agent-shell-ok-p w "make test"))
        (should-not (xide-agent-shell-ok-p w "pytest -q")))
      (let ((xide-mission-run-tests t))
        (should (xide-agent-shell-ok-p w "make test"))))
    (should (eq (plist-get (cadr items) :tier) 'chore))
    ;; the review text gives the same plan back, edits included
    (let ((p (xide-agent--create :id "x" :name "m")))
      (setf (xide-agent-mission p) (list :name "m" :base "main" :goal "g" :contracts "c" :items items))
      (let* ((txt (replace-regexp-in-string "^title: B$" "title: Bee" (xide-mission-plan-text p)))
             (back (xide-mission-parse-text txt)))
        (should (equal (car back) "g"))
        (should (equal (cadr back) "c"))
        (should (equal (plist-get (car (cddr back)) :task) "do a\nwell"))
        (should (equal (plist-get (cadr (cddr back)) :title) "Bee"))
        (should (equal (plist-get (cadr (cddr back)) :deps) '("1")))))
    ;; broken plans are refused
    (should-error (xide-mission--check (list (list :id "1" :branch "a" :tier 'code :deps '("2")))))
    (should-error (xide-mission--check
                   (list (list :id "1" :branch "a" :tier 'code :deps '("2"))
                         (list :id "2" :branch "b" :tier 'code :deps '("1")))))
    (should-error (xide-mission--check (list (list :id "1" :branch "a" :tier 'big :deps nil))))
    (should-not (xide-mission-parse-plan "no plan here"))))

(ert-deftest xide-test-mission-keys ()
  "The fleet's mission keys survive the panel toggles every panel shares."
  (dolist (k '(("D" . xide-mission-review) ("B" . xide-mission-build) ("T" . xide-list-resume)
               ("E" . xide-mission-replan) ("V" . xide-mission-verify) ("J" . xide-list-merge)
               ("+" . xide-mission-continue) ("M" . xide-mission-new) ("y" . xide-list-approve)
               ("k" . xide-list-kill) ("A" . xide-spawn-subagent) ("O" . xide-set-auto-pipeline)
               ("C" . xide-toggle-chat) ("G" . xide-toggle-git)))
    (should (eq (lookup-key xide-list-mode-map (kbd (car k))) (cdr k))))
  (should (eq (lookup-key xide-map-mode-map (kbd "D")) #'xide-map-arch-draw))
  (should (eq (lookup-key xide-map-mode-map (kbd "P")) #'xide-toggle-map)))

(ert-deftest xide-test-keys-agree ()
  "A key alone in a panel does what C-c a and that key does, or C-c a leaves it free.
Only c g p u differ: C-c a uses them to show the panels, which do that
with C G P U, so a panel keeps them for itself."
  (let ((same '((xide-list-kill . xide-kill-agent) (xide-list-stop . xide-stop)
                (xide-list-resume . xide-resume) (xide-list-undo . xide-undo)
                (xide-list-approve . xide-approve) (xide-list-deny . xide-deny)
                (xide-list-rename . xide-rename-agent)
                (xide-list-review . xide-review) (xide-list-merge . xide-merge)))
        bad)
    (dolist (m '(xide-list-mode-map xide-map-mode-map xide-git-mode-map xide-models-mode-map
                 xide-remote-panel-mode-map xide--placeholder-mode-map))
      (map-keymap
       (lambda (ev def)
         (when (and (characterp ev) (not (memq ev '(?c ?g ?p ?u))))
           (let ((g (lookup-key xide-command-map (vector ev))))
             (when (and (commandp g) (not (eq g def)) (not (eq (alist-get def same) g)))
               (push (format "%s: %c is %s, C-c a %c is %s" m ev def ev g) bad)))))
       ;; its own keys, not the ones every special-mode buffer has (digits, q)
       (let ((own (copy-keymap (symbol-value m)))) (set-keymap-parent own nil) own)))
    (should-not bad))
  ;; and the panels show each other with the same keys everywhere
  (dolist (m (list xide-list-mode-map xide-map-mode-map xide-git-mode-map xide-models-mode-map
                   xide--placeholder-mode-map))
    (should (eq (lookup-key m "C") #'xide-toggle-chat))
    (should (eq (lookup-key m "P") #'xide-toggle-map))))

;; The console has the keyboard when you open a new project: the keys it
;; names did nothing there.  And without its agent it showed any buffer.
(ert-deftest xide-test-console-without-agent ()
  (xide-test--with-env
   (let* ((xide-style 'cockpit) (xide-cockpit-left-width 34) (xide-theme nil) (xide-frame-style nil)
          (repo (xide-dir (xide-test--repo))) (other (xide-dir (xide-test--repo)))
          (new (lambda (name root &rest args)
                 (apply #'xide-agent-create :name name :root root :home root
                        :provider 'mockant :model "mock-a" args)))
          (console (lambda () (buffer-name (window-buffer (xide--panel-window 'chat)))))
          (box (lambda () (xide-chat-dock-window (xide--panel-window 'chat))))
          (soon (lambda () (when xide--console-timer (accept-process-output nil 0.02) (xide--flush))))
          refused)
     (delete-other-windows)
     (unwind-protect
         (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                   ((symbol-function 'xide--pinned-refuse) (lambda () (setq refused t))))
           (xide repo)
           (xide--flush)
           (should (equal (funcall console) "*xide-chat*"))
           (should (eq (selected-window) (xide--panel-window 'chat)))
           (with-current-buffer (window-buffer)
             (should (string-match-p "n +spawn an agent +o +open a project" (buffer-string)))
             (should (string-match-p "PTY // no channel open" (xide--placeholder-header)))
             (dolist (key '("n" "o" "X" "h" "M" "I" "R" "l"))
               (should (eq (key-binding key) (lookup-key xide-command-map key))))
             (call-interactively (key-binding (kbd "RET"))))
           (should (eq (selected-window) (xide--panel-window 'agents)))
           ;; an agent goes: the next of its project follows, a subagent's
           ;; parent, not the newest of all
           (let* ((a (funcall new "a" repo)) (one (funcall new "one" repo :parent (xide-agent-id a)))
                  (x (funcall new "x" other)) (two (funcall new "two" repo :parent (xide-agent-id a)))
                  (b (funcall new "b" repo)))
             (xide-select-agent b)
             (xide--flush)
             (should (equal (funcall console) "*xide: b*"))
             (xide-kill-agent b)
             (should (eq (xide-active-agent) a))
             (should (equal (funcall console) "*xide: a*"))
             ;; the input box's window stays, and the keyboard in it
             (dolist (kid (list one two))
               (xide-select-agent kid)
               (select-window (funcall box))
               (xide-agent-destroy kid)
               (should (eq (xide-active-agent) a))
               (should (equal (funcall console) "*xide-chat*"))
               (funcall soon)
               (should (equal (funcall console) "*xide: a*"))
               (should (eq (selected-window) (funcall box)))
               (should (equal (buffer-name (window-buffer)) "*xide-input: a*")))
             ;; the last of its project; then the last of all
             (xide-kill-agent a)
             (should (eq (xide-active-agent) x))
             (xide-kill-agent x)
             (funcall soon)
             (should (equal (funcall console) "*xide-chat*"))
             (should-not (funcall box)))
           ;; its project is closed
           (xide-select-agent (funcall new "c" repo))
           (should (equal (funcall console) "*xide: c*"))
           (xide-close-project repo)
           (funcall soon)
           (should (equal (funcall console) "*xide-chat*"))
           (should-not refused)
           ;; what you had put there yourself stays
           (let ((y (funcall new "y" other)) (z (funcall new "z" other)))
             (xide-select-agent y)
             (set-window-buffer (xide--panel-window 'chat) "*scratch*")
             (xide-agent-destroy y)
             (funcall soon)
             (should (eq (xide-active-agent) z))
             (should (equal (funcall console) "*scratch*"))))
       (xide-quit)
       (delete-other-windows)))))

(ert-deftest xide-test-mission ()
  "A mission: plan, review, build in parallel, merge (with a conflict), verify."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-notify-function nil)
           (xide-default-provider 'claude-code)
           (xide-mission-checks '((code review) (chore review)))
           (xide-worktree-directory (make-temp-file "xide-wts" t))
           (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                          "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                        process-environment))
           (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))
      (xide--open-project repo)
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (let ((p (xide-mission-start "Build the thing" "thing")))
        ;; the planner plans on the plan tier, read-only
        (should (equal (xide-agent-model p) "claude-fable-5-2"))
        (should (xide-agent-read-only-p p))
        (should (xide-test--wait (lambda () (eq (xide-mission--get p :status) 'review)) 20))
        (should (= (length (xide-mission--get p :items)) 3))
        ;; nothing is built before you say so
        (should-not (xide-agent-children p))
        (xide-mission-dispatch p)
        (should (xide-test--wait (lambda () (memq (xide-mission--get p :status) '(done failed))) 90))
        (should (eq (xide-mission--get p :status) 'done))
        (should (seq-every-p (lambda (it) (eq (plist-get it :state) 'merged)) (xide-mission--get p :items)))
        (let* ((ig (xide-mission--get p :integrate))
               (worker (lambda (id) (xide-agent-by-id (plist-get (xide-mission--item p id) :agent))))
               (kids (xide-agent-children p))
               (read (lambda (f) (with-temp-buffer (insert-file-contents (expand-file-name f (cdr ig)))
                                                   (buffer-string)))))
          (should (equal (car ig) "xide/thing/integrate"))
          ;; every item's work is merged; the conflict on hello.py was resolved
          (should (string-match-p "built by 1" (funcall read "item-1.txt")))
          (should (string-match-p "built by 3" (funcall read "item-3.txt")))
          (should (string-match-p "# item 1" (funcall read "hello.py")))
          (should (string-match-p "# item 3" (funcall read "hello.py")))
          (should-not (string-match-p "<<<<<<<" (funcall read "hello.py")))
          (should (seq-find (lambda (c) (eq (xide-agent-role c) 'merge)) kids))
          ;; item 2 waited for item 1 and started from the merged result
          (should (string-match-p "saw core: True" (funcall read "item-2.txt")))
          ;; models by job: code on Opus, chores on Sonnet, the check on Fable
          (should (equal (xide-agent-model (funcall worker "1")) "claude-opus-5-6"))
          (should (equal (xide-agent-model (funcall worker "3")) "claude-sonnet-5-6"))
          (should (equal (xide-agent-model (seq-find (lambda (c) (eq (xide-agent-role c) 'verify)) kids))
                         "claude-fable-5-2"))
          ;; each worker's work was checked
          (should (seq-find (lambda (c) (eq (xide-agent-role c) 'review))
                            (xide-agent-children (funcall worker "1"))))
          ;; your own branch is untouched
          (should (equal (xide--git repo "rev-parse" "--abbrev-ref" "HEAD") base))
          (should-not (file-exists-p (expand-file-name "item-1.txt" repo)))
          ;; the fleet card shows the stages and the items
          (cl-letf (((symbol-function 'xide-ui-width) (lambda () 76)))
            (with-temp-buffer
              (xide-list--cockpit-card p nil)
              (should (string-match-p "PLAN ✔ → BUILD 3/3 ✔ → MERGE 3/3 ✔ → VERIFY ✔" (buffer-string)))
              (should (string-match-p "2 api" (buffer-string)))
              (should (string-match-p "✔ verified +J +merge" (buffer-string)))
              (should (string-match-p "J +merge" (buffer-string)))
              ;; each worker's checks are rows of their own under its item, and open on RET
              (let* ((rev (seq-find (lambda (c) (eq (xide-agent-role c) 'review))
                                    (xide-agent-children (funcall worker "1"))))
                     (pos (text-property-any (point-min) (point-max) 'xide-sub rev)))
                (should pos)
                (save-excursion
                  (goto-char pos)
                  (should (string-match-p "[│ ]  [├└]─ REVIEW +✔ pass"
                                          (buffer-substring (line-beginning-position)
                                                            (line-end-position))))))))
          ;; C continues it: a new mission from the merged branch, told what was done
          (let (sent next)
            (cl-letf (((symbol-function 'xide-agent-send) (lambda (_a text) (setq sent text)))
                      ((symbol-function 'xide-float-show) (lambda (b &rest _) (set-buffer b)))
                      ((symbol-function 'read-string) (lambda (&rest _) (error "No prompt expected")))
                      ((symbol-function 'completing-read) (lambda (&rest _) (error "No prompt expected"))))
              (with-temp-buffer
                (xide-mission-continue p)
                (should (eq major-mode 'xide-mission-goal-mode))
                (should (string-match-p "Continue mission thing" (buffer-string)))
                ;; the name and the branch are fields, filled in
                (should (string-match-p "^name: +thing$" (buffer-string)))
                (should (string-match-p "^branch: +xide/thing/integrate$" (buffer-string)))
                ;; the frame is read-only, the goal is not
                (goto-char (point-min))
                (should-error (insert "x") :type 'text-read-only)
                (goto-char (point-max))
                (insert "Add a fourth item")
                ;; a hook that resets the buffer's mode loses nothing
                (xide-mission-goal-mode)
                (kill-all-local-variables)
                ;; an empty goal or a branch that is not there: nothing starts
                (let ((n (length xide--agents)))
                  (save-excursion
                    (goto-char (point-min))
                    (re-search-forward "^branch: +\\(.*\\)$")
                    (let ((inhibit-read-only t)) (replace-match "nope" t t nil 1)))
                  (should (string-match-p "No branch nope"
                                          (cadr (should-error (xide-mission-goal-submit) :type 'user-error))))
                  (save-excursion
                    (goto-char (point-min))
                    (re-search-forward "^branch: +\\(.*\\)$")
                    (replace-match "xide/thing/integrate" t t nil 1))
                  (should (= (length xide--agents) n)))
                ;; the Start button starts it and closes the buffer
                (goto-char (point-min))
                (let ((b (next-button (point-min) t)))
                  (should (string-match-p "Start mission" (button-label b)))
                  (button-activate b))
                (should-not (get-buffer "*xide-mission-goal*"))))
            (setq next (seq-find (lambda (a) (equal (xide-mission--get a :from) "thing"))
                                 (seq-filter #'xide-agent-mission xide--agents)))
            (should next)
            (should (equal (xide-mission--get next :name) "thing-2"))
            (should (equal (xide-mission--get next :base) "xide/thing/integrate"))
            (should (equal (xide-mission--get next :goal) "Add a fourth item"))
            (should (string-match-p "continues the earlier mission \"thing\"" sent))
            (should (string-match-p "Build the thing" sent))
            (should (string-match-p "- 2 API on core: merged" sent))
            (should (string-match-p "earlier verify report" sent))
            (should (string-match-p "Goal:\nAdd a fourth item" sent))
            (cl-letf (((symbol-function 'xide-ui-width) (lambda () 76)))
              (with-temp-buffer
                (xide-list--cockpit-card p nil)
                (should (string-match-p "\\+ +continue" (buffer-string))))
              (with-temp-buffer
                (xide-list--cockpit-card next nil)
                (should (string-match-p "continues thing" (buffer-string)))))
            (xide-agent-destroy next))
          ;; G merges the integrate branch into yours, after showing what comes in
          (let* ((tip (xide--git repo "rev-parse" "xide/thing/integrate"))
                 (start (xide--git repo "rev-parse" base))
                 (wts (lambda () (length (xide--git-lines repo "worktree" "list"))))
                 (commit-on
                  (lambda (branch file text)
                    (xide--git repo "branch" branch start)
                    (let ((d (make-temp-file "xide-side" t)))
                      (delete-directory d)
                      (xide--git repo "worktree" "add" d branch)
                      (with-temp-file (expand-file-name file d) (insert text))
                      (should (xide--git d "add" file))
                      (should (xide--git d "commit" "-qm" "side"))
                      (xide--git repo "worktree" "remove" "--force" d))))
                 (n (funcall wts)))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'xide-float-show) #'ignore))
              ;; not into a checkout with uncommitted changes
              (with-temp-file (expand-file-name "hello.py" repo) (insert "dirty\n"))
              (should (string-match-p "uncommitted"
                                      (cadr (should-error (xide-mission-merge p base) :type 'user-error))))
              (xide--git repo "checkout" "--" "hello.py")
              ;; a conflict changes nothing
              (funcall commit-on "side-c" "hello.py" "something else\n")
              (let ((before (xide--git repo "rev-parse" "side-c")))
                (should (string-match-p "Conflict in hello.py"
                                        (cadr (should-error (xide-mission-merge p "side-c") :type 'user-error))))
                (should (equal (xide--git repo "rev-parse" "side-c") before)))
              (should (= (funcall wts) n))
              ;; a branch not checked out that moved on: a merge commit, made aside
              (funcall commit-on "side-m" "side.txt" "side\n")
              (xide-mission-merge p "side-m")
              (should (xide--git repo "merge-base" "--is-ancestor" tip "side-m"))
              (should (xide--git repo "cat-file" "-e" "side-m:side.txt"))
              (should (string-match-p "Merge mission thing" (xide--git repo "log" "-1" "--format=%s" "side-m")))
              (should (= (funcall wts) n))
              ;; your checked-out branch: a fast-forward, the files are there
              (xide-mission-merge p base)
              (should (equal (xide--git repo "rev-parse" "HEAD") tip))
              (should (file-exists-p (expand-file-name "item-1.txt" repo)))
              (should (equal (xide-mission--get p :merged-into) base))
              (should (string-match-p "already has"
                                      (cadr (should-error (xide-mission-merge p base) :type 'user-error)))))
            (cl-letf (((symbol-function 'xide-ui-width) (lambda () 76)))
              (with-temp-buffer
                (xide-list--cockpit-card p nil)
                (should (string-match-p (concat "merged into " base) (buffer-string)))
                (should-not (string-match-p "J +merge" (buffer-string))))))
          ;; the phone: merge and continue a verified mission
          (let ((xide-remote-port (xide-test--free-port))
                (xide-remote-inhibit-sleep nil)
                (xide-remote-ntfy-topic nil)
                (xide-remote--devices nil)
                (start (xide--git repo "rev-parse" "HEAD~0"))
                (path (concat "/api/mission/" (xide-agent-id p) "/"))
                token sent)
            (unwind-protect
                (cl-letf (((symbol-function 'xide-agent-send) (lambda (_a text) (setq sent text))))
                  (xide-remote-start)
                  (xide-remote-pair)
                  (setq token (alist-get 'token (cdr (xide-test--http
                                                       "POST" "/api/pair" nil
                                                       (list :code (plist-get xide-remote--pairing :code)
                                                             :name "phone")))))
                  (let* ((st (cdr (xide-test--http "GET" "/api/state" token)))
                         (me (seq-find (lambda (a) (equal (alist-get 'id a) (xide-agent-id p)))
                                       (alist-get 'agents st)))
                         (m (alist-get 'mission me)))
                    (should (equal (alist-get 'merged m) base))
                    (should (equal (mapcar (lambda (x) (alist-get 'action x)) (alist-get 'actions m))
                                   '("continue"))))
                  ;; merged already: the preview says so
                  (let ((r (xide-test--http "GET" (concat path "merge") token)))
                    (should (equal (car r) 400))
                    (should (string-match-p "already has" (alist-get 'error (cdr r)))))
                  ;; into another branch: preview, then exactly that, or nothing
                  (xide--git repo "branch" "phone" start)
                  (xide--git repo "update-ref" "refs/heads/phone" (xide--git repo "rev-parse" "HEAD~3"))
                  (let* ((old (xide--git repo "rev-parse" "phone"))
                         (tip (xide--git repo "rev-parse" "xide/thing/integrate")))
                    (should (equal (car (xide-test--http "POST" (concat path "merge") token
                                                         (list :into "phone" :tip "0000" :old old)))
                                   400))
                    (should (equal (xide--git repo "rev-parse" "phone") old))
                    (should (equal (car (xide-test--http "POST" (concat path "merge") token
                                                         (list :into "phone" :tip tip :old old)))
                                   200))
                    (should (equal (xide--git repo "rev-parse" "phone") tip)))
                  ;; continue: a new mission from what was merged
                  (should (equal (car (xide-test--http "POST" (concat path "continue") token '(:goal "")))
                                 400))
                  (let* ((r (xide-test--http "POST" (concat path "continue") token '(:goal "Polish it")))
                         (next (xide-agent-by-id (alist-get 'id (cdr r)))))
                    (should (equal (car r) 200))
                    (should (equal (xide-mission--get next :from) "thing"))
                    (should (equal (xide-mission--get next :goal) "Polish it"))
                    (should (string-match-p "continues the earlier mission" sent))
                    (xide-agent-destroy next))
                  (should (string-match-p "mission continue" (with-temp-buffer
                                                                (insert-file-contents (xide-data-file "remote.log"))
                                                                (buffer-string)))))
              (xide-remote-stop)))
          ;; cleaning up removes the worktrees and the branches
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (xide-mission-cleanup p))
          (should-not (file-directory-p (cdr ig)))
          (should-not (seq-find (lambda (b) (string-prefix-p "xide/thing/" b))
                                (xide-mission--branches repo)))))))))

(ert-deftest xide-test-mission-blocked ()
  "A blocked item stops there; a new plan rebuilds it and keeps what was merged."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-notify-function nil)
           (xide-default-provider 'claude-code)
           (xide-mission-checks nil)
           (xide-worktree-directory (make-temp-file "xide-wts" t))
           (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                          "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                        process-environment)))
      (xide--open-project repo)
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (let ((p (xide-mission-start "Build the thing" "stuck")))
        (should (xide-test--wait (lambda () (eq (xide-mission--get p :status) 'review)) 20))
        ;; edited in review: item 3 cannot be done
        (xide-mission-apply-plan p "" (xide-mission--get p :contracts)
                                 (mapcar (lambda (it) (if (equal (plist-get it :id) "3")
                                                          (plist-put (copy-sequence it) :task "BLOCK ME")
                                                        it))
                                         (xide-mission--get p :items)))
        (xide-mission-dispatch p)
        (should (xide-test--wait
                 (lambda () (and (eq (plist-get (xide-mission--item p "3") :state) 'blocked)
                                 (eq (plist-get (xide-mission--item p "2") :state) 'merged)))
                 60))
        (should (eq (xide-mission--get p :status) 'building))
        (should (equal (plist-get (xide-mission--item p "3") :note) "core.txt cannot hold words"))
        (should (string-match-p "item 3 blocked" (car (xide-list--mission-needs-you p))))
        ;; re-plan: the planner revises; merged items stay merged
        (xide-mission-replan p)
        (should (xide-test--wait (lambda () (eq (xide-mission--get p :status) 'review)) 20))
        (should (eq (plist-get (xide-mission--item p "1") :state) 'merged))
        (should (eq (plist-get (xide-mission--item p "3") :state) 'pending))
        (xide-mission-dispatch p)
        (should (xide-test--wait (lambda () (memq (xide-mission--get p :status) '(done failed))) 60))
        (should (eq (xide-mission--get p :status) 'done))
        (should (file-exists-p (expand-file-name "item-3.txt" (cdr (xide-mission--get p :integrate)))))
        ;; x deletes it: every agent and worktree; its work is not in main, so the branches stay
        (let ((dirs (xide-mission--worktrees p))
              (n (length (xide-agent-descendants p)))
              (asked nil))
          (should (> n 3))
          (should dirs)
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (q) (push q asked) (not (string-match-p "not in" q)))))
            (xide-mission-delete p))
          (should (string-match-p "Delete mission stuck: [0-9]+ agents" (car (last asked))))
          (should (string-match-p "not in" (car asked)))
          (should-not (seq-find (lambda (a) (string-prefix-p "mission-stuck" (xide-agent-name a))) xide--agents))
          (should-not (memq p xide--agents))
          (should-not (seq-some #'file-directory-p dirs))
          (should (member "xide/stuck/integrate" (xide-mission--branches repo)))))))))

(ert-deftest xide-test-mission-unblock ()
  "A blocked item goes on when you answer its worker, or when you mark it OK
(in Emacs or from the phone); a merged mission is deleted with its branches."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-notify-function nil)
           (xide-default-provider 'claude-code)
           (xide-mission-checks '((code review) (chore review)))
           (xide-worktree-directory (make-temp-file "xide-wts" t))
           (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                          "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                        process-environment))
           (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))
      (xide--open-project repo)
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (let* ((p (xide-mission-start "Build the thing" "unb"))
             (worker (lambda (id) (xide-agent-by-id (plist-get (xide-mission--item p id) :agent))))
             (state (lambda (id) (plist-get (xide-mission--item p id) :state))))
        (should (xide-test--wait (lambda () (eq (xide-mission--get p :status) 'review)) 20))
        ;; every item is blocked
        (xide-mission-apply-plan p "" (xide-mission--get p :contracts)
                                 (mapcar (lambda (it) (plist-put (copy-sequence it) :task "BLOCK ME"))
                                         (xide-mission--get p :items)))
        (xide-mission-dispatch p)
        (should (xide-test--wait (lambda () (and (eq (funcall state "1") 'blocked)
                                                 (eq (funcall state "3") 'blocked)))
                                 30))
        ;; the card says what to do, and RET on that line opens the stuck worker
        (should (equal (cdr (xide-list--mission-needs-you p)) '("⏎" "reply" "y" "ok" "E" "re-plan")))
        (cl-letf (((symbol-function 'xide-ui-width) (lambda () 76)))
          (with-temp-buffer
            (xide-list--cockpit-card p nil)
            (goto-char (point-min))
            (search-forward "blocked: core.txt")
            (should (memq (get-text-property (point) 'xide-sub) (list (funcall worker "1") (funcall worker "3"))))))
        ;; only a blocked or failed item can be marked OK
        (should-error (xide-mission--item-ok p "2") :type 'user-error)
        ;; 1. answer item 3's worker: it is under way again, then checked and merged
        (xide-agent-send (funcall worker "3") "Unblock: one word per line is fine. item 3")
        ;; sent at once, while its CLI is still exiting after the last turn: not lost
        (should (xide-test--wait (lambda () (eq (funcall state "3") 'merged)) 30))
        (should (seq-find (lambda (c) (eq (xide-agent-role c) 'review))
                          (xide-agent-children (funcall worker "3"))))
        ;; 2. mark item 1 OK in Emacs (y, with nothing to approve): its checks
        ;; run, then it is merged; item 2 starts
        (let ((xide--active-agent (funcall worker "1")))
          (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?c "check, then merge"))))
            (call-interactively #'xide-approve)))
        (should (memq (funcall state "1") '(checking passed merging merged)))
        (should (xide-test--wait (lambda () (eq (funcall state "2") 'blocked)) 30))
        (should (eq (funcall state "1") 'merged))
        ;; 3. item 2 from the phone, without its checks
        (let ((xide-remote-port (xide-test--free-port))
              (xide-remote-inhibit-sleep nil)
              (xide-remote-ntfy-topic nil)
              (xide-remote--devices nil)
              (path (concat "/api/mission/" (xide-agent-id p) "/ok"))
              token)
          (unwind-protect
              (progn
                (xide-remote-start)
                (xide-remote-pair)
                (setq token (alist-get 'token (cdr (xide-test--http
                                                     "POST" "/api/pair" nil
                                                     (list :code (plist-get xide-remote--pairing :code)
                                                           :name "phone")))))
                (let* ((st (cdr (xide-test--http "GET" "/api/state" token)))
                       (me (seq-find (lambda (a) (equal (alist-get 'id a) (xide-agent-id p)))
                                     (alist-get 'agents st)))
                       (it (seq-find (lambda (it) (equal (alist-get 'id it) "2"))
                                     (alist-get 'items (alist-get 'mission me)))))
                  (should (equal (alist-get 'state it) "blocked"))
                  (should (eq (alist-get 'checks it) t)))
                (should (equal (car (xide-test--http "POST" path token '(:item "1"))) 400))
                (let ((r (xide-test--http "POST" path token '(:item "2" :skip t))))
                  (should (equal (car r) 200))
                  (should (equal (alist-get 'text (cdr r)) "Item 2: merging")))
                (should (string-match-p "mission ok .*item 2 (no checks)"
                                        (with-temp-buffer
                                          (insert-file-contents (xide-data-file "remote.log"))
                                          (buffer-string)))))
            (xide-remote-stop)))
        (should (xide-test--wait (lambda () (memq (xide-mission--get p :status) '(done failed))) 60))
        (should (eq (xide-mission--get p :status) 'done))
        (should (file-exists-p (expand-file-name "item-3.txt" (cdr (xide-mission--get p :integrate)))))
        ;; not into the middle of what git merges for the lead
        (let ((pv (xide-mission-merge-preview p)) (xide-lead--merging (list (list :home (xide-agent-home p)))))
          (should-error (xide-mission-merge-preview p) :type 'user-error)
          (should-error (xide-mission--merge-do p pv) :type 'user-error))
        ;; merged into main: x deletes the mission and all its branches without asking twice
        (xide-mission--merge-do p (xide-mission-merge-preview p))
        (let ((asked 0))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_q) (cl-incf asked) t)))
            (with-temp-buffer
              (xide-list-mode)
              (cl-letf (((symbol-function 'xide-list--target) (lambda () p)))
                (xide-list-kill))))
          (should (= asked 1)))
        (should-not (memq p xide--agents))
        (should-not (seq-find (lambda (a) (string-prefix-p "mission-unb" (xide-agent-name a))) xide--agents))
        (should-not (seq-find (lambda (b) (string-prefix-p "xide/unb/" b)) (xide-mission--branches repo)))
        (should (file-exists-p (expand-file-name "item-3.txt" repo)))
        (should (equal (xide--git repo "rev-parse" "--abbrev-ref" "HEAD") base)))))))

;;;; Remote control

(defun xide-test--http (method path &optional token body)
  "METHOD PATH on the remote server: (STATUS . parsed JSON)."
  (let* ((data (if body (encode-coding-string (json-serialize body) 'utf-8) ""))
         (out "")
         (p (make-network-process
             :name "xide-test-http" :host "127.0.0.1" :service xide-remote-port
             :coding 'binary :noquery t
             :filter (lambda (_p s) (setq out (concat out s)))
             :sentinel #'ignore)))
    (process-send-string
     p (concat (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Type: application/json\r\n" method path)
               (if token (format "Authorization: Bearer %s\r\n" token) "")
               (format "Content-Length: %d\r\n\r\n" (length data))))
    (process-send-string p data)
    (let ((end (+ (float-time) 10)))
      (while (and (process-live-p p) (< (float-time) end))
        (accept-process-output p 0.05)))
    (delete-process p)
    (let ((i (string-search "\r\n\r\n" out)))
      (cons (and (string-match "\\`HTTP/1.1 \\([0-9]+\\)" out) (string-to-number (match-string 1 out)))
            (and i (ignore-errors
                     (json-parse-string (decode-coding-string (substring out (+ i 4)) 'utf-8)
                                        :object-type 'alist :null-object nil :false-object nil)))))))

(ert-deftest xide-test-remote ()
  "A paired phone sees the fleet and approves; strangers and read-only phones cannot."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-remote-port (xide-test--free-port))
           (xide-remote-url "https://box.example.ts.net")
           (xide-remote-inhibit-sleep nil)
           (xide-remote-ntfy-topic "xide-test")
           (xide-remote-notify-away nil)
           (xide-remote-notify-done-after 0)
           (xide-remote--devices nil)
           (xide-remote--notified (make-hash-table :test #'equal))
           (xide-remote--last-status (make-hash-table :test #'equal))
           (sent nil))
      (cl-letf (((symbol-function 'xide-remote-ntfy)
                 (lambda (text &optional _title _prio click _tag) (push (cons text click) sent))))
        (xide--open-project repo)
        (xide-cc-refresh-account)
        (should (xide-test--wait #'xide-cc-ready-p 5))
        (unwind-protect
            (let ((a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                        :mode 'edit))
                  token)
              (xide-chat-buffer a)
              ;; XIDE does not start the server for someone who never paired a phone
              (let ((xide-remote-start-with-xide 'paired))
                (xide-remote-maybe-start)
                (should-not (xide-remote-running-p)))
              (xide-remote-start)
              ;; nobody gets in without pairing; codes are one-time and limited
              (should (equal (car (xide-test--http "GET" "/api/state")) 401))
              (should (equal (car (xide-test--http "GET" "/api/state" "0123456789abcdef0123456789")) 401))
              (should (equal (car (xide-test--http "POST" "/api/pair" nil '(:code "ABCD"))) 403))
              (xide-remote-pair)
              (let ((code (plist-get xide-remote--pairing :code)))
                (should (equal (car (xide-test--http "POST" "/api/pair" nil '(:code "WRONG"))) 403))
                (let ((r (xide-test--http "POST" "/api/pair" nil
                                          (list :code (downcase (concat (substring code 0 4) " " (substring code 4)))
                                                :name "iPhone app"))))
                  (should (equal (car r) 200))
                  (setq token (alist-get 'token (cdr r))))
                (should (equal (car (xide-test--http "POST" "/api/pair" nil (list :code code))) 403)))
              (should (= (length token) 64))
              ;; only the hash is kept
              (should-not (string-search token (with-temp-buffer
                                                 (insert-file-contents (xide-remote--devices-file))
                                                 (buffer-string))))
              ;; the page and the fleet
              (should (equal (car (xide-test--http "GET" "/manifest.webmanifest")) 200))
              ;; the service worker that says "Can't reach XIDE" when Emacs is away
              (should (equal (car (xide-test--http "GET" "/sw.js")) 200))
              (let ((st (cdr (xide-test--http "GET" "/api/state" token))))
                (should (equal (alist-get 'name (alist-get 'device st)) "iPhone app"))
                (should (equal (alist-get 'status (aref (alist-get 'agents st) 0)) "idle")))
              ;; the agent asks to edit: the phone sees the change and approves it
              (xide-agent-send a "make answer return 2")
              (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'waiting)) 10))
              (should (equal (car (car sent)) "cc needs approval"))
              (should (equal (cdr (car sent)) (concat "https://box.example.ts.net/#agent=" (xide-agent-id a))))
              (let* ((st (cdr (xide-test--http "GET" "/api/state" token)))
                     (w (alist-get 'waiting (aref (alist-get 'agents st) 0))))
                (should (equal (alist-get 'kind w) "approval"))
                (should (equal (alist-get 'target w) "hello.py"))
                (should (member "-return 1" (append (alist-get 'diff w) nil)))
                (should (member "+return 2" (append (alist-get 'diff w) nil)))
                ;; an approval for a call that is not the pending one is refused
                (should (equal (car (xide-test--http "POST" (format "/api/agent/%s/approve" (xide-agent-id a))
                                                     token '(:call "other")))
                               409))
                (should (equal (car (xide-test--http "POST" (format "/api/agent/%s/approve" (xide-agent-id a))
                                                     token (list :call (alist-get 'call w))))
                               200)))
              (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
              (should (string-match-p "return 2" (with-temp-buffer
                                                   (insert-file-contents (expand-file-name "hello.py" repo))
                                                   (buffer-string))))
              (should (string-match-p "\\`cc finished ([0-9]+s)\\'" (car (car sent))))
              ;; the conversation, and the trace in the log and the console
              (let ((tr (cdr (xide-test--http "GET" (concat "/api/agent/" (xide-agent-id a)) token))))
                (should (equal (alist-get 'text (aref (alist-get 'messages tr) 0)) "make answer return 2")))
              (with-temp-buffer
                (insert-file-contents (xide-data-file "remote.log"))
                (should (string-match-p "iPhone app approve +cc hello.py" (buffer-string))))
              (with-current-buffer (xide-chat-buffer a)
                (should (string-search "📱 Approved from iPhone app: hello.py" (buffer-string))))
              ;; a read-only phone looks but cannot act
              (xide-remote-pair t)
              (let ((ro (alist-get 'token (cdr (xide-test--http "POST" "/api/pair" nil
                                                                (list :code (plist-get xide-remote--pairing :code)
                                                                      :name "iPad"))))))
                (should (equal (car (xide-test--http "GET" "/api/state" ro)) 200))
                (should (equal (car (xide-test--http "POST" (format "/api/agent/%s/send" (xide-agent-id a))
                                                     ro '(:text "hi")))
                               403))
                ;; revoked: shut out
                (xide-remote-revoke (plist-get (car (last xide-remote--devices)) :id))
                (should (equal (car (xide-test--http "GET" "/api/state" ro)) 401)))
              ;; Unicode both ways
              (should (equal (car (xide-test--http "POST" (format "/api/agent/%s/send" (xide-agent-id a))
                                                   token '(:text "改成返回 3 ✓")))
                             200))
              (should (seq-find (lambda (m) (equal (plist-get m :text) "改成返回 3 ✓"))
                                (xide-agent-messages a)))
              (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done))) 10))
              ;; the mode, from the phone: what waits and the new mode allows goes on
              (should (member "yolo" (mapcar (lambda (m) (alist-get 'id m))
                                             (alist-get 'modes (cdr (xide-test--http "GET" "/api/state" token))))))
              (let ((url (format "/api/agent/%s/mode" (xide-agent-id a))))
                (should (equal (car (xide-test--http "POST" url token '(:mode "nope"))) 400))
                (should (eq (xide-agent-mode a) 'edit))
                (when (eq (xide-agent-status a) 'waiting)
                  ;; plan lets nothing through: the edit still waits
                  (let ((r (xide-test--http "POST" url token '(:mode "plan"))))
                    (should (equal (car r) 200))
                    (should-not (alist-get 'approved (cdr r))))
                  (should (eq (xide-agent-status a) 'waiting))
                  ;; auto lets edits through: the waiting edit is approved
                  (let ((r (xide-test--http "POST" url token '(:mode "auto"))))
                    (should (equal (car r) 200))
                    (should (eq (alist-get 'approved (cdr r)) t)))
                  (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10)))
                (should (eq (xide-agent-mode a) 'auto))
                (should-not (alist-get 'approved (cdr (xide-test--http "POST" url token '(:mode "yolo")))))
                (should (eq (xide-agent-mode a) 'yolo))
                (with-current-buffer (xide-chat-buffer a)
                  (should (string-search "📱 Mode -> yolo from iPhone app" (buffer-string))))
                (with-temp-buffer
                  (insert-file-contents (xide-data-file "remote.log"))
                  (should (string-match-p "iPhone app mode +cc yolo" (buffer-string)))))
              ;; the model and the effort, from the phone
              (let* ((st (cdr (xide-test--http "GET" "/api/state" token)))
                     (me (seq-find (lambda (x) (equal (alist-get 'id x) (xide-agent-id a)))
                                   (alist-get 'agents st)))
                     (prov (seq-find (lambda (p) (equal (alist-get 'id p) (alist-get 'provider me)))
                                     (alist-get 'providers st)))
                     (ids (mapcan (lambda (g) (mapcar (lambda (m) (alist-get 'id m)) (alist-get 'models g)))
                                  (append (alist-get 'groups prov) nil)))
                     (murl (format "/api/agent/%s/model" (xide-agent-id a)))
                     (eurl (format "/api/agent/%s/effort" (xide-agent-id a))))
                (should (member "opus" ids))
                (should (member "claude-opus-4-5" ids))
                ;; the newest Opus is offered first, before the one it replaces
                (should (equal (cadr (member "opus" ids)) "claude-opus-5-6"))
                (should (member "claude-opus-5-5" ids))
                (should (equal (cadr (member "sonnet" ids)) "claude-sonnet-5-6"))
                (should (member "max" (mapcar (lambda (e) (alist-get 'id e)) (alist-get 'efforts st))))
                (should (equal (car (xide-test--http "POST" murl token '(:model "nope"))) 400))
                (should (equal (car (xide-test--http "POST" eurl token '(:effort "xhigh"))) 200))
                (should (eq (xide-agent-effort a) 'xhigh))
                ;; Opus 4.5 tops out at high: the phone is told what it gets
                (let ((r (xide-test--http "POST" murl token '(:model "claude-opus-4-5"))))
                  (should (equal (car r) 200))
                  (should (equal (alist-get 'effort (cdr r)) "high")))
                (should (equal (xide-agent-model a) "claude-opus-4-5"))
                (should (equal (car (xide-test--http "POST" eurl token '(:effort "max"))) 400))
                (should (equal (car (xide-test--http "POST" eurl token '(:effort ""))) 200))
                (should-not (xide-agent-effort a))
                (let ((me (seq-find (lambda (x) (equal (alist-get 'id x) (xide-agent-id a)))
                                    (alist-get 'agents (cdr (xide-test--http "GET" "/api/state" token))))))
                  (should (equal (alist-get 'modelId me) "claude-opus-4-5"))
                  (should (equal (alist-get 'model me) "Opus 4.5")))
                (with-current-buffer (xide-chat-buffer a)
                  (should (string-search "📱 Model -> Opus 4.5 from iPhone app" (buffer-string)))))
              (xide-agent-stop a)
              ;; ... but does once one is, so a restart does not leave the phone blank
              (xide-remote-stop)
              (let ((xide-remote-start-with-xide nil))
                (xide-remote-maybe-start)
                (should-not (xide-remote-running-p)))
              (let ((xide-remote-start-with-xide 'paired))
                (xide-remote-maybe-start)
                (should (xide-remote-running-p))))
          (xide-remote-stop)))))))

(ert-deftest xide-test-remote-devices-shared ()
  "Several XIDEs share the paired phones: one that is revoked in another
XIDE gets in nowhere, and nobody writes it back."
  (xide-test--with-env
   (let* ((xide-remote-port (xide-test--free-port)) (xide-remote-inhibit-sleep nil)
          (xide-remote--devices nil) (xide-remote--devices-time nil) (xide-remote--seen-dirty nil)
          (xide-remote--beaten 0) (xide-remote--quiet 0)
          (lost (xide-remote--random-hex 32)) (kept (xide-remote--random-hex 32))
          (dev (lambda (id token) (list :id id :name id :hash (xide-remote--hash token) :control t)))
          (file (xide-remote--devices-file))
          (code (lambda (token) (car (xide-test--http "GET" "/api/up" token))))
          (names (lambda () (mapcar (lambda (d) (plist-get d :name)) (xide-read-sexp file)))))
     (unwind-protect
         (progn
           (xide-write-sexp file (list (funcall dev "lost" lost)))
           (xide-remote-start)
           (should (eql (funcall code lost) 200))
           ;; the other XIDE revokes it and pairs a new one
           (xide-write-sexp file (list (funcall dev "new" kept)))
           (set-file-times file (time-add nil 5))
           ;; what this one waits to write: when it saw the phone last
           (setq xide-remote--seen-dirty t)
           (xide-remote--beat)
           (should (eql (funcall code lost) 401))
           (should (eql (funcall code kept) 200))
           (should (equal (funcall names) '("new")))
           ;; the port is ours after a long wait: who may use it now?
           (xide-write-sexp file (list (funcall dev "newer" kept)))
           (set-file-times file (time-add nil 9))
           (xide-remote--from-relay '(listening))
           (should (equal (mapcar (lambda (d) (plist-get d :name)) xide-remote--devices) '("newer")))
           ;; to revoke one leaves alone what the other XIDE did meanwhile
           (xide-write-sexp file (list (funcall dev "newer" kept) (funcall dev "newest" lost)))
           (set-file-times file (time-add nil 13))
           (xide-remote-revoke "newer")
           (should (equal (funcall names) '("newest")))
           ;; the file is gone for a moment (a network drive): nobody is cut off
           (delete-file file)
           (setq xide-remote--seen-dirty nil)
           (xide-remote--beat)
           (should (eql (funcall code lost) 200)))
       (xide-remote-stop)))))

(ert-deftest xide-test-remote-notifications ()
  "What needs you while you are at the keyboard is pushed once you are
away, if it still does; only names go out."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a"))
          (p (xide-agent-create :name "mission-x" :root repo :provider 'mockant :model "mock-a"))
          (xide-remote--on t) (xide-remote-ntfy-topic "t") (xide-remote-inhibit-sleep nil)
          (xide-remote--notified (make-hash-table :test #'equal)) (xide-remote--held nil)
          (xide-remote--last-status (make-hash-table :test #'equal))
          (xide-remote--mission-needs (make-hash-table :test #'equal))
          (xide-remote--devices nil) (xide-remote--devices-time nil)
          (xide-agent-event-functions (list #'xide-remote--on-event))
          (away nil) (sent nil)
          (texts (lambda () (prog1 (nreverse (mapcar (lambda (m) (alist-get 'message m)) sent)) (setq sent nil))))
          (asks (lambda (id)
                  (setf (xide-agent-queue a) (list (list :id id :name "edit_file" :input '((path . "hello.py")))))
                  (xide-agent--set-status a 'waiting "approve edit_file?")))
          (works (lambda () (setf (xide-agent-queue a) nil) (xide-agent--set-status a 'working "thinking..."))))
     (setf (xide-agent-mission p) (list :status 'building :name "x" :goal "g" :base "main" :items nil))
     (cl-letf (((symbol-function 'xide-remote--away-p) (lambda () away))
               ((symbol-function 'xide-remote--schedule) #'ignore)
               ((symbol-function 'xide-http)
                (lambda (&rest args) (push (json-parse-string (plist-get args :body) :object-type 'alist) sent))))
       ;; it asks while you are there, and still when you are gone: told once
       (funcall asks "c1")
       (xide-remote--beat)
       (should-not sent)
       (setq away t)
       (xide-remote--beat)
       (xide-remote--beat)
       (should (= (length sent) 1))
       (should (equal (alist-get 'title (car sent)) "XIDE"))
       (should-not (string-search (xide-project-name repo) (format "%S" sent)))
       (should (equal (funcall texts) '("api needs approval")))
       ;; right after that one it asks again: told, but not in the same breath
       (funcall works)
       (funcall asks "c2")
       (should-not sent)
       (clrhash xide-remote--notified)
       (xide-remote--beat)
       (should (equal (funcall texts) '("api needs approval")))
       ;; you answered it, and left then: no word of it
       (setq away nil)
       (clrhash xide-remote--notified)
       (funcall works)
       (funcall asks "c3")
       (funcall works)
       ;; ... but it failed since, and the mission wants you
       (xide-agent--set-status a 'error "boom")
       (xide-mission--put p :status 'review)
       (xide-agent--set-status p 'done "turn complete")
       (setq away t)
       (xide-remote--beat)
       (should (equal (funcall texts) '("api stopped with an error" "Mission x: needs you")))
       ;; a turn that ended before you left is no news later; an agent that is gone neither
       (setq away nil)
       (clrhash xide-remote--notified)
       (funcall works)
       (setf (xide-agent-turn-start a) (- (float-time) 100))
       (xide-agent--set-status a 'done "turn complete")
       (xide-mission--put p :status 'building)
       (xide-agent--set-status p 'waiting "asks: Which port?")
       (xide-agent-destroy p)
       (setq away t)
       (xide-remote--beat)
       (should-not (funcall texts))))))

(ert-deftest xide-test-remote-actions ()
  "Stop comes too late for an agent that is done; a new mode approves only
what it would have let through itself."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (outside (make-temp-file "xide-outside"))
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a" :mode 'edit))
          (dev '(:id "d1" :name "phone" :control t)) (answers nil) (approved nil)
          (act (lambda (action &optional in)
                 (setq answers nil)
                 (xide-remote--agent-action 1 dev a action in)
                 (car answers)))
          (waits (lambda (name input &rest more)
                   (setf (xide-agent-queue a) (list (append (list :id "c1" :name name :input input) more)))
                   (xide-agent--set-status a 'waiting "approve?"))))
     (cl-letf (((symbol-function 'xide-remote--send-json) (lambda (_ code obj) (push (cons code obj) answers)))
               ((symbol-function 'xide-agent-approve)
                (lambda (x &rest _) (push (plist-get (xide-agent-pending-call x) :input) approved)
                  (setf (xide-agent-queue x) nil)
                  (xide-agent--set-status x 'working "thinking..."))))
       (xide-agent--set-status a 'done "turn complete")
       (should (= (car (funcall act "stop")) 409))
       (should (eq (xide-agent-status a) 'done))
       (xide-agent--set-status a 'working "thinking...")
       (should (= (car (funcall act "stop")) 200))
       (should (eq (xide-agent-status a) 'stopped))
       ;; auto lets an edit through, but not out of the project, nor to a git hook
       (make-symbolic-link outside (expand-file-name "link.txt" repo))
       (pcase-dolist (`(,path . ,more) `(("link.txt") (".git/hooks/pre-commit") ("../other.txt" :cc-request "r")
                                         ("package.json" :cc-request "r" :cc-reason "a rule of yours")))
         (xide-agent-set-mode a 'edit)
         (apply waits "write_file" `((path . ,path) (content . "x")) more)
         (should-not (equal (plist-get (xide-remote--waiting a) :guard) ""))
         (should (eq (plist-get (cdr (funcall act "mode" '((mode . "auto")))) :approved) :false))
         (should (eq (xide-agent-status a) 'waiting)))
       ;; nor does a mode that edits nothing
       (xide-agent-set-mode a 'edit)
       (funcall waits "write_file" '((path . "hello.py") (content . "x")))
       (should (equal (plist-get (xide-remote--waiting a) :guard) ""))
       (should (eq (plist-get (cdr (funcall act "mode" '((mode . "plan")))) :approved) :false))
       (should-not approved)
       (xide-agent-set-mode a 'edit)
       (funcall waits "write_file" '((path . "hello.py") (content . "x")))
       (should (eq (plist-get (cdr (funcall act "mode" '((mode . "auto")))) :approved) t))
       (should (equal (mapcar (lambda (in) (alist-get 'path in)) approved) '("hello.py")))
       ;; a command waits for you still; yolo asks about nothing
       (funcall waits "run_shell" '((command . "make")))
       (should (eq (plist-get (cdr (funcall act "mode" '((mode . "smart")))) :approved) :false))
       (should (eq (plist-get (cdr (funcall act "mode" '((mode . "yolo")))) :approved) t)))
     (delete-file outside))))

(ert-deftest xide-test-remote-random ()
  "Tokens and codes come from the system's random numbers."
  (cl-letf* ((weak nil) ((symbol-function 'random) (lambda (&rest _) (setq weak t) 4)))
    (dolist (n '(4 8 32 40))
      (let ((a (xide-remote--random-bytes n)) (b (xide-remote--random-bytes n)))
        (should (= (length a) (length b) n))
        (should-not (multibyte-string-p a))
        (should-not (equal a b))))
    (should-not weak))
  (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'" (xide-remote--random-hex 32)))
  (should (string-match-p "\\`[A-Z2-9]\\{8\\}\\'" (xide-remote--new-code))))

(ert-deftest xide-test-remote-subagents ()
  "The phone gets an agent's subagents as its card shows them: oldest
first, with their tag, how they did, and the pipeline's stages."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (mk (lambda (name &rest kv)
                (apply #'xide-agent-create :name name :root repo :provider 'mockant :model "mock-a" kv)))
          (p (funcall mk "api"))
          (r (funcall mk "api/review" :parent (xide-agent-id p) :role 'review))
          (tt (funcall mk "api/test" :parent (xide-agent-id p) :role 'test))
          (b (funcall mk "api/btw" :parent (xide-agent-id p) :role 'btw))
          ;; what the phone gets, through JSON
          (seen (lambda (a)
                  (json-parse-string (xide-remote--agent-json a) :object-type 'alist :array-type 'list
                                     :null-object nil))))
     (setf (xide-agent-created r) 1.0 (xide-agent-created tt) 2.0 (xide-agent-created b) 3.0)
     ;; the review passed, the tests run, the side question waits
     (setf (xide-agent-messages r) (list (list :role 'user :text "review it")
                                         (list :role 'assistant :text "Looks right.\n**VERDICT: PASS**"))
           (xide-agent-status r) 'done
           (xide-agent-status tt) 'working
           (xide-agent-status b) 'waiting)
     (setf (xide-agent-pipeline p) (list :status 'running :pos 1 :stages '(((review . pass)) ((test) (security))))
           (xide-agent-auto-pipeline p) '(review (test security)))
     (let ((me (funcall seen p)))
       (should (equal (alist-get 'kids me) (mapcar #'xide-agent-id (list r tt b))))
       (should-not (alist-get 'parent me))
       (should-not (alist-get 'label me))
       (should (equal (alist-get 'auto me) "review,test+security"))
       (let ((pipe (alist-get 'pipe me)))
         (should (equal (alist-get 'status pipe) "running"))
         (should (equal (mapcar (lambda (st) (mapcar (lambda (s) (cons (alist-get 'label s) (alist-get 'state s))) st))
                                (alist-get 'stages pipe))
                        '((("REVIEW" . "pass")) (("TEST" . "running") ("SECURITY" . "running")))))))
     (let ((rv (funcall seen r)))
       (should (equal (alist-get 'parent rv) (xide-agent-id p)))
       (should (equal (alist-get 'label rv) "REVIEW"))
       (should (equal (alist-get 'verdict rv) "pass"))
       (should (equal (alist-get 'kids rv) nil))
       (should-not (alist-get 'pipe rv)))
     ;; nothing is concluded while it works or waits
     (should (equal (alist-get 'label (funcall seen tt)) "TEST"))
     (should-not (alist-get 'verdict (funcall seen tt)))
     (should (equal (alist-get 'label (funcall seen b)) "BTW"))
     (should-not (alist-get 'verdict (funcall seen b)))
     (setf (xide-agent-messages r) (append (xide-agent-messages r)
                                           (list (list :role 'user :text "again")
                                                 (list :role 'assistant :text "A bug.\nVERDICT: FAIL"))))
     (should (equal (alist-get 'verdict (funcall seen r)) "fail"))
     ;; a parent gone: its subagent stands on its own
     (xide-agent-destroy p)
     (let ((rv (funcall seen r)))
       (should rv)
       (should-not (alist-get 'parent rv)))
     ;; a mission: its workers are its items, not rows; a worker's checks are its own
     (let* ((pl (funcall mk "ship"))
            (w (funcall mk "ship/work" :parent (xide-agent-id pl) :role 'worker))
            (wr (funcall mk "ship/work/review" :parent (xide-agent-id w) :role 'review))
            (v (funcall mk "ship/verify" :parent (xide-agent-id pl) :role 'verify)))
       (setf (xide-agent-mission pl) (list :name "ship" :goal "Ship it" :status 'building :items nil))
       (should (equal (alist-get 'kids (funcall seen pl)) (list (xide-agent-id v))))
       (should (equal (alist-get 'kids (funcall seen w)) (list (xide-agent-id wr))))
       (should (equal (alist-get 'parent (funcall seen w)) (xide-agent-id pl)))
       (should (equal (alist-get 'label (funcall seen w)) "WORK"))))))

(defun xide-test--phone-stream (token filter)
  "A phone's live stream from the remote server over HTTP, read by FILTER."
  (let ((p (make-network-process :name "xide-test-phone" :host "127.0.0.1" :service xide-remote-port
                                 :family 'ipv4 :coding 'binary :noquery t :filter filter :sentinel #'ignore)))
    (process-send-string p (format "GET /api/events?t=%s HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" token))
    p))

(ert-deftest xide-test-remote-stalled-phone ()
  "A phone that stops reading its stream (asleep, the page open) is
dropped after `xide-relay-write-limit': nobody waits for it, and the
other phones keep getting the fleet, and its heartbeat."
  :tags '(slow)
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil)
          (xide-relay-write-limit 0.5)
          (xide-relay-ping-interval 0.3)
          (xide-remote--devices nil) (xide-remote--changed nil)
          (token (xide-remote--random-hex 32))
          (got 0) (head "") (tail "") awake asleep)
     ;; a fleet that weighs, so that a stream fills up soon
     (dotimes (i 30)
       (setf (xide-agent-detail (xide-agent-create :name (format "agent-%d" i) :root repo
                                                   :provider 'mockant :model "mock-a"))
             (make-string 1500 ?x)))
     (unwind-protect
         (progn
           (xide-remote-start)
           (setq xide-remote--devices
                 (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t
                             :created (float-time) :seen (float-time))))
           (xide-remote--tell-devices)
           (setq awake (xide-test--phone-stream
                        token (lambda (_p s)
                                (cl-incf got (length s))
                                (when (< (length head) 2000) (setq head (concat head s)))
                                (setq tail (let ((all (concat tail s)))
                                             (substring all (max 0 (- (length all) 20000)))))))
                 asleep (xide-test--phone-stream token #'ignore))
           (should (xide-test--wait (lambda () (= (length xide-relay--streams) 2)) 5))
           ;; the heartbeat, which the page hears (a comment it would not), and its pace
           (should (xide-test--wait (lambda () (string-search "event: ping\ndata: {\"now\":" tail)) 4))
           (should (string-match "\"ping\":\\([0-9.]+\\)" head))
           (should (< (abs (- (string-to-number (match-string 1 head)) 0.3)) 1e-6))
           ;; one phone falls asleep: it reads nothing more
           (stop-process asleep)
           (let ((sleeping (car (seq-find (lambda (s) (equal (plist-get (process-contact (car s) t) :remote)
                                                             (process-contact asleep :local)))
                                          xide-relay--streams)))
                 (slowest 0) (n 0))
             (should sleeping)
             (with-timeout (20 (ert-fail "The others wait for the phone that sleeps"))
               (while (and (process-live-p sleeping) (< (cl-incf n) 3000))
                 (xide-remote--mark (xide-agent-id (car xide--agents)))
                 (let ((t0 (float-time)))
                   (xide-remote--broadcast)
                   (setq slowest (max slowest (- (float-time) t0))))
                 (accept-process-output nil 0)))
             ;; dropped, after half a second
             (should-not (process-live-p sleeping))
             (should (< slowest 1.5))
             (should (equal (length xide-relay--streams) 1)))
           ;; the phone that reads gets the fleet still
           (let ((before got))
             (xide-remote--broadcast)
             (should (xide-test--wait (lambda () (> got before)) 3))))
       (xide-remote-stop)
       (dolist (p (list awake asleep)) (when (processp p) (delete-process p)))))))

;; A phone's page as the server sees it: a WebSocket.  What it hears is
;; collected in the property :heard of its process.
(defun xide-test--phone (&optional token &rest hello)
  "Open a WebSocket to the remote server; with TOKEN say hello, and HELLO."
  (let ((p (make-network-process :name "xide-test-phone" :host "127.0.0.1" :service xide-remote-port
                                 :family 'ipv4 :coding 'binary :noquery t :sentinel #'ignore
                                 :filter #'xide-test--phone-filter)))
    (process-send-string p (concat "GET /api/ws HTTP/1.1\r\nHost: box.example.ts.net\r\nUpgrade: websocket\r\n"
                                   "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
                                   "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"))
    (xide-test--wait (lambda () (process-get p :head)) 5)
    (when token (xide-test--say p (append (list :t "hello" :token token) hello)))
    p))

(defun xide-test--phone-filter (p chunk)
  "Collect the messages in CHUNK, after the head of the answer."
  (let ((in (concat (process-get p :in) chunk)) i (more t))
    (when (and (not (process-get p :head)) (setq i (string-search "\r\n\r\n" in)))
      (process-put p :head (substring in 0 i))
      (setq in (substring in (+ i 4))))
    (while (and more (process-get p :head))
      (let* ((n (length in)) (len (and (>= n 2) (aref in 1)))
             (ext (pcase len (126 2) (127 8) (_ 0))))
        (when (and len (> ext 0) (>= n (+ 2 ext)))
          (setq len 0)
          (dotimes (k ext) (setq len (+ (* 256 len) (aref in (+ 2 k))))))
        (setq more (and len (>= n (+ 2 ext len))))
        (when more
          (let ((op (logand (aref in 0) 15)) (data (substring in (+ 2 ext) (+ 2 ext len))))
            (push (decode-coding-string data 'utf-8) (process-get p :raw))
            (process-put p :heard
                         (append (process-get p :heard)
                                 (list (if (= op 1)
                                           (json-parse-string (decode-coding-string data 'utf-8) :object-type 'alist
                                                              :array-type 'list :null-object nil :false-object nil)
                                         (list (cons t op) (cons 'data data))))))
            (setq in (substring in (+ 2 ext len)))))))
    (process-put p :in in)))

(defun xide-test--say (p msg &optional op)
  "Send MSG, a plist, from phone P as a frame of type OP, masked as a browser does."
  (let* ((data (if (stringp msg) msg (encode-coding-string (json-serialize msg) 'utf-8)))
         (n (length data)) (mask [7 99 200 31]))
    (process-send-string
     p (concat (unibyte-string (logior #x80 (or op 1)))
               (if (< n 126) (unibyte-string (logior 128 n))
                 (unibyte-string (logior 128 126) (ash n -8) (logand n 255)))
               (apply #'unibyte-string (append mask nil))
               (apply #'unibyte-string (seq-map-indexed (lambda (b i) (logxor b (aref mask (logand i 3)))) data))))))

(defun xide-test--hear (p type &optional timeout)
  "The next message of TYPE phone P hears, or nil.  Those before it are dropped."
  (let ((here (lambda () (seq-drop-while (lambda (m) (not (equal (alist-get t m) type)))
                                         (process-get p :heard)))))
    (when (xide-test--wait here (or timeout 5))
      (let ((found (funcall here)))
        (process-put p :heard (cdr found))
        (car found)))))

(ert-deftest xide-test-remote-socket ()
  "Over a WebSocket a phone gets the fleet once, then only what is new,
the next piece when it has taken the last."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil)
          (xide-remote--devices nil) (xide-remote--changed nil)
          (token (xide-remote--random-hex 32))
          (mk (lambda (name) (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a")))
          (a (funcall mk "api")) (b (funcall mk "web"))
          (texts (lambda (talk) (mapcar (lambda (h) (alist-get 'text (alist-get (intern h) (alist-get 'new talk))))
                                        (alist-get 'list talk))))
          (say-more (lambda (text)
                      (setf (xide-agent-messages a)
                            (append (xide-agent-messages a) (list (list :role 'assistant :text text))))
                      (xide-remote--mark (xide-agent-id a))
                      (xide-remote--broadcast)))
          phone phone2 hashes rest)
     (setf (xide-agent-messages a) (list (list :role 'user :text "改一下") (list :role 'assistant :text "two"))
           ;; a frame of more than 64 KB
           (xide-agent-detail b) (make-string 70000 ?x))
     (unwind-protect
         (progn
           ;; (it was turned on before, and XIDE updated since)
           (setq xide-remote--source '(("index.html" . "an older page")))
           (xide-remote-start)
           (setq xide-remote--devices (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t)))
           (xide-remote--tell-devices)
           (setq xide-remote--source nil)
           ;; not a WebSocket; a stranger
           (should (equal (car (xide-test--http "GET" "/api/ws")) 400))
           (setq phone (xide-test--phone "0123456789abcdef0123456789"))
           (should (equal (alist-get 'why (xide-test--hear phone "bye")) "unpaired"))
           (should (xide-test--wait (lambda () (not (process-live-p phone)))))
           ;; one that says something else first
           (setq phone (xide-test--phone))
           (xide-test--say phone '(:t "ping"))
           (should (xide-test--wait (lambda () (not (process-live-p phone)))))
           (should-not (process-get phone :heard))
           ;; let in: who it is, the page's version, the fleet and the conversation it shows
           (setq phone (xide-test--phone token :tab "t1" :watch (list :id (xide-agent-id a))))
           (should (string-search "Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" (process-get phone :head)))
           (let ((w (xide-test--hear phone "welcome")))
             (should (equal (alist-get 'name (alist-get 'device w)) "phone"))
             (should (equal (alist-get 'page w) (nth 1 (xide-remote--files)))))
           (let* ((up (xide-test--hear phone "up")) (fleet (alist-get 'fleet up)))
             (setq hashes (alist-get 'agents fleet) rest (alist-get 'restHash fleet))
             (should (equal (mapcar #'car hashes) (mapcar #'xide-agent-id xide--agents)))
             (should (= (length (alist-get 'new fleet)) 2))
             (should (alist-get 'modes (alist-get 'rest fleet)))
             (xide-test--say phone (list :t "ack" :n (alist-get 'n up))))
           (let ((up (xide-test--hear phone "up")))
             (should (equal (funcall texts (alist-get 'talk up)) '("改一下" "two")))
             (should-not (alist-get 'fleet up))
             ;; not taken yet: nothing more is sent, however much happens
             (setf (xide-agent-detail b) "tests pass")
             (funcall say-more "three")
             (funcall say-more "four")
             (should-not (xide-test--hear phone "up" 0.3))
             (xide-test--say phone (list :t "ack" :n (alist-get 'n up))))
           ;; then all of that at once, and only that
           (let* ((up (xide-test--hear phone "up")) (fleet (alist-get 'fleet up)))
             (should (equal (mapcar (lambda (x) (alist-get 'detail (cdr x))) (alist-get 'new fleet)) '("tests pass")))
             (should-not (alist-get 'rest fleet))
             (should (equal (funcall texts (alist-get 'talk up)) '(nil nil "three" "four")))
             (setq hashes (alist-get 'agents fleet))
             (xide-test--say phone (list :t "ack" :n (alist-get 'n up))))
           ;; nothing new, nothing sent (this page is from before: a reply that
           ;; is being written it cannot show)
           (xide-agent--wrote a "not yet")
           (xide-remote--broadcast)
           (should-not (xide-test--hear phone "up" 0.3))
           (xide-test--say phone '(:t "ping"))
           (should (xide-test--hear phone "pong"))
           (xide-test--say phone "abc" 9)
           (should (equal (alist-get 'data (xide-test--hear phone 10)) "abc"))
           ;; requests, their answers by number
           (xide-test--say phone '(:t "req" :id 7 :p "api/agent/nobody"))
           (xide-test--say phone (list :t "req" :id 8 :p (format "api/agent/%s/mode" (xide-agent-id b))
                                       :b '(:mode "yolo")))
           (should (equal (alist-get 's (xide-test--hear phone "res")) 404))
           (let ((res (xide-test--hear phone "res")))
             (should (equal (list (alist-get 'id res) (alist-get 's res)) '(8 200))))
           (should (eq (xide-agent-mode b) 'yolo))
           (let ((up (xide-test--hear phone "up")))
             (setq hashes (alist-get 'agents (alist-get 'fleet up)))
             (xide-test--say phone (list :t "ack" :n (alist-get 'n up))))
           ;; back on a new socket: the old one is closed, what it has is not sent again
           (setq phone2 (xide-test--phone token :tab "t1" :agents (vconcat (mapcar #'vconcat hashes)) :rest rest))
           (should (xide-test--hear phone2 "welcome"))
           (should (xide-test--wait (lambda () (not (process-live-p phone)))))
           (should-not (xide-test--hear phone2 "up" 0.3))
           (should (equal xide-remote--phones '(("d1" t))))
           ;; an agent gone; the diagram it shows
           (xide-test--say phone2 (list :t "watch" :map (xide-agent-id b)))
           (xide-agent-destroy a)
           (xide-remote--broadcast)
           (let ((up (xide-test--hear phone2 "up")))
             (should (equal (mapcar #'car (alist-get 'agents (alist-get 'fleet up))) (list (xide-agent-id b))))
             (should-not (alist-get 'new (alist-get 'fleet up)))
             (xide-test--say phone2 (list :t "ack" :n (alist-get 'n up))))
           (xide-test--say phone2 '(:t "ping"))
           (xide-test--hear phone2 "pong")
           (xide-remote--mark (xide-agent-id b))
           (xide-remote--broadcast)
           (should (eq (alist-get 'map (xide-test--hear phone2 "up")) t))
           ;; revoked: cut off
           (xide-remote-revoke "d1")
           (should (equal (alist-get 'why (xide-test--hear phone2 "bye")) "unpaired"))
           (should (xide-test--wait (lambda () (not (process-live-p phone2)))))
           (should-not xide-remote--phones))
       (xide-remote-stop)
       (dolist (p (list phone phone2)) (when (processp p) (delete-process p)))))))

(defun xide-test--page-js (parts after &optional before)
  "Run PARTS of the page's script, between BEFORE and AFTER; what it prints.
A part is (FROM . TO), regexps for the starts of two lines."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "index.html" (xide-remote--dir)))
    (let ((js (mapconcat (lambda (part)
                           (goto-char (point-min))
                           (re-search-forward (concat "^" (car part)))
                           (buffer-substring (match-beginning 0)
                                             (progn (re-search-forward (concat "^" (cdr part))) (match-beginning 0))))
                         parts "")))
      (erase-buffer)
      (insert (or before "") js after))
    (let ((coding-system-for-write 'utf-8-unix) (coding-system-for-read 'utf-8-unix))
      (should (equal 0 (call-process-region (point-min) (point-max) "node" t t nil "-"))))
    (buffer-string)))

(ert-deftest xide-test-remote-live ()
  "A phone sees a reply as it is written, and gets of all else what is different."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil) (xide-remote-transcript-length 3)
          (xide-remote--devices nil) (xide-remote--changed nil)
          (token (xide-remote--random-hex 32))
          (mk (lambda (name) (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a")))
          (a (funcall mk "api")) (b (funcall mk "web"))
          (ida (xide-agent-id a)) (idb (xide-agent-id b))
          (say (lambda (role text)
                 (setf (xide-agent-messages a)
                       (append (xide-agent-messages a) (list (list :role role :text text))))))
          (complete (lambda ()
                      (funcall say 'assistant (xide-agent-text-so-far a))
                      (xide-agent--text-over a)))
          phone fleets
          (next (lambda ()
                  "The next update, taken; soon."
                  (let ((up (xide-test--hear phone "up" 2)))
                    (should up)
                    (xide-test--say phone (list :t "ack" :n (alist-get 'n up)))
                    up)))
          ;; an agent in the fleet of an update: what it says of it
          (of (lambda (id what up) (nth 1 (alist-get (intern id) (alist-get what (alist-get 'fleet up))))))
          (text (lambda (what up) (alist-get 'text (alist-get what up))))
          (have (lambda () (vconcat (mapcar (lambda (m) (xide-relay--hash (xide-remote--json m)))
                                            (xide-remote--messages a))))))
     (funcall say 'user "改一下")
     (unwind-protect
         (progn
           (xide-remote-start)
           (setq xide-remote--devices (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t)))
           (xide-remote--tell-devices)
           (setq phone (xide-test--phone token :v 2 :tab "t1" :watch (list :id ida)))
           (let ((up (funcall next)))
             (should (equal (alist-get 'order (alist-get 'fleet up)) (mapcar #'xide-agent-id xide--agents)))
             (should (equal (alist-get 'name (funcall of ida 'new up)) "api"))
             (should-not (alist-get 'agents (alist-get 'fleet up))))
           (let ((up (funcall next)))
             (should (= (length (alist-get 'list (alist-get 'talk up))) 1))
             (should (equal (funcall text 'text up) "")))
           (should (xide-test--wait (lambda () xide-remote--phones)))
           ;; what it writes comes in pieces, and nothing else with them
           (xide-agent--wrote a "One ")
           (let ((up (funcall next)))
             (should (equal (funcall text 'text up) "One "))
             (should-not (or (assq 'fleet up) (assq 'talk up))))
           (cl-letf (((symbol-function 'xide-remote--send-fleet) (lambda (&rest _) (setq fleets t))))
             (xide-agent--wrote a "zwei ")
             (xide-agent--wrote a "三\n")
             (let ((up (funcall next)))
               (should (equal (funcall text 'more up) "zwei 三\n"))
               (should-not (or fleets (assq 'fleet up) (assq 'talk up) (assq 'text up)))))
           ;; what one writes that no phone shows is not sent, nor is a thought
           (xide-agent--wrote b "not shown")
           (xide-agent--emit a 'thinking "hm")
           (should-not (or xide-remote--timer (xide-test--hear phone "up" 0.3)))
           ;; it is complete: a message, of which the phone has the start; of
           ;; the agent what changed
           (xide-agent--wrote a "four")
           (funcall complete)
           (xide-agent--set-status a 'done "all of it")
           (let* ((up (funcall next)) (talk (alist-get 'talk up)))
             (should (equal (alist-get 'detail (funcall of ida 'set up)) "all of it"))
             (should-not (or (assq 'name (funcall of ida 'set up)) (funcall of idb 'set up)
                             (alist-get 'order (alist-get 'fleet up)) (alist-get 'new (alist-get 'fleet up))))
             (should (equal (alist-get 'from talk) '(0 1)))
             (should (equal (mapcar #'cdr (alist-get 'new talk)) '(((role . "assistant") (more . "four")))))
             (should (equal (funcall text 'text up) "")))
           ;; the list goes on: its first ones go
           (funcall say 'user "x")
           (funcall say 'assistant "y")
           (xide-agent--emit a 'info "x")
           (let ((talk (alist-get 'talk (funcall next))))
             (should (equal (alist-get 'from talk) '(1 1)))
             (should (= (length (alist-get 'list talk)) 2)))
           ;; to another agent and back: what that one writes is told from its start
           (xide-agent--wrote a "not")
           (should (equal (funcall text 'text (funcall next)) "not"))
           (xide-test--say phone (list :t "watch" :id idb))
           (let ((up (funcall next)))
             (should (assq 'talk up))
             (should (equal (funcall text 'text up) "not shown")))
           (xide-test--say phone (list :t "watch" :id ida))
           (should (equal (funcall text 'text (funcall next)) "not"))
           ;; it goes to the fleet and back while a message is on its way to it:
           ;; what it says it has is not so by then, and it gets them all
           (let ((back (lambda (has)
                         "What is on its way as the phone, which HAS that, does so; what comes then."
                         (let ((up (xide-test--hear phone "up" 2)))
                           (should up)
                           (xide-test--say phone '(:t "watch"))
                           (xide-test--say phone (list :t "watch" :id ida :have has))
                           (xide-test--say phone (list :t "ack" :n (alist-get 'n up)))
                           (list up (funcall next)))))
                 (had (funcall have)))
             (funcall say 'user "z")
             (xide-agent--emit a 'info "x")
             (pcase-let ((`(,first ,then) (funcall back had)))
               (should (equal (alist-get 'from (alist-get 'talk first)) '(1 2)))
               (should-not (assq 'from (alist-get 'talk then)))
               (should (= (length (alist-get 'new (alist-get 'talk then))) 3)))
             ;; one that brings no message changes nothing of what it has
             (xide-agent--set-status b 'done "over there")
             (pcase-let ((`(,first ,then) (funcall back (funcall have))))
               (should-not (assq 'talk first))
               (should (equal (funcall text 'text then) "not"))
               (should-not (assq 'talk then))))
           (xide-agent--text-over a)
           ;; one is gone
           (xide-agent-destroy b)
           (let ((fleet (alist-get 'fleet (funcall next))))
             (should (equal (alist-get 'order fleet) (list ida)))
             (should-not (or (alist-get 'new fleet) (alist-get 'set fleet))))
           ;; a reply given up, and another
           (xide-agent--wrote a "One is not")
           (should (equal (funcall text 'text (funcall next)) "One is not"))
           (xide-agent--text-over a)
           (xide-agent--wrote a (concat "One more: \"\\\0<é" (string #x3fff80) "|"))
           (let ((said (funcall text 'text (funcall next))))
             (should (string-match-p "\\`One more: \"\\\\\0<é.?|\\'" said))
             ;; a byte that is no text does not make it another one each time
             (should (equal said (xide-remote--writes a))))
           ;; the page's own script has all that
           (when (executable-find "node")
             (should
              (equal (xide-test--page-js
                      '(("const F = " . "// -+ the line to XIDE"))
                      (format "const S = {agent: %s};
for (const m of [%s]) {
  if (m.fleet) takeFleet(m.fleet);
  if (m.talk) takeTalk(m.talk);
  if (m.text) takeText(m.text);
  if (m.more) takeText(m.more, true);
}
const has = JSON.stringify([S.state.agents, S.detail.messages, S.detail.text]);
if (has !== JSON.stringify(%s)) process.stdout.write(has);"
                              (json-serialize ida) (string-join (reverse (process-get phone :raw)) ",\n")
                              (xide-remote--json (vector (vconcat (mapcar #'xide-remote--agent xide--agents))
                                                         (vconcat (xide-remote--messages a))
                                                         (xide-remote--writes a)))))
                     "")))
           ;; back with what it had: that is not sent again
           (let ((hash (xide-relay--hash (xide-remote--agent-json a)))
                 (rest (xide-relay--hash (xide-remote--json (xide-remote--rest)))))
             (setq phone (xide-test--phone token :v 2 :tab "t1" :agents (vector (vector ida hash)) :rest rest
                                           :watch (list :id ida :have (funcall have))))
             (let ((up (funcall next)))
               (should (string-prefix-p "One more" (funcall text 'text up)))
               (should-not (or (assq 'fleet up) (assq 'talk up)))))
           (xide-agent--set-status a 'done "again")
           (should (equal (mapcar #'car (funcall of ida 'set (funcall next))) '(detail updated)))
           ;; the agent is another one meanwhile
           (setq phone (xide-test--phone token :v 2 :tab "t1" :agents (vector (vector ida "0123456789"))))
           (should (equal (alist-get 'name (funcall of ida 'new (funcall next))) "api"))
           ;; all this goes out at once, but not all the time
           (should (<= (- xide-remote--due xide-remote--sent) 0.21))
           (setq xide-remote--sent (- (float-time) 1))
           (xide-remote--schedule)
           (should (< (- xide-remote--due (float-time)) 0.06))
           ;; also when the clock was set back, by as much as you like
           (setq xide-remote--sent (+ (float-time) 600) xide-remote--due (+ xide-remote--sent 0.2))
           (xide-remote--schedule)
           (should (< (- xide-remote--due (float-time)) 0.21))
           (cancel-timer xide-remote--timer)
           (let ((xide-remote--timer nil) (xide-remote--phones '(("d1" nil))))
             (xide-remote--schedule)
             (should (> (- xide-remote--due (float-time)) 8))
             (cancel-timer xide-remote--timer))
           (setq xide-remote--timer nil))
       (xide-remote-stop)
       (when (processp phone) (delete-process phone))))))

(ert-deftest xide-test-remote-writing ()
  "Claude Code starts when you begin to write on the phone, if that may do anything."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (xide-remote-port (xide-test--free-port))
           (xide-remote-inhibit-sleep nil) (xide-remote--devices nil)
           (token (xide-remote--random-hex 32)) (looks (xide-remote--random-hex 32))
           (a (xide-agent-create :name "one" :root repo :provider 'claude-code :model "default" :mode 'edit))
           (api (xide-agent-create :name "two" :root repo :provider 'mockant :model "mock-a"))
           (writes (lambda (agent token)
                     (car (xide-test--http "POST" (format "/api/agent/%s/writing" (xide-agent-id agent)) token '(:x 1))))))
      (unwind-protect
          (progn
            (xide-remote-start)
            (setq xide-remote--devices
                  (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t)
                        (list :id "d2" :name "ipad" :hash (xide-remote--hash looks) :control nil)))
            (xide-remote--tell-devices)
            (should (equal (funcall writes a looks) 403))
            (should (equal (funcall writes api token) 200))
            (should-not (xide-test--wait (lambda () (or (xide-agent-proc a) (xide-agent-proc api))) 0.3))
            (should (equal (funcall writes a token) 200))
            (should (xide-test--wait (lambda () (xide-agent--ahead-p a)) 5))
            (should-not (file-exists-p (xide-data-file "remote.log")))
            ;; the message goes to that one
            (let ((p (xide-agent-proc a)))
              (should (equal (car (xide-test--http "POST" (format "/api/agent/%s/send" (xide-agent-id a)) token
                                                   '(:text "chat: one")))
                             200))
              (should (eq (xide-agent-proc a) p)))
            (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
            (should (equal (xide-agent-last-report a) "turn 1 of this session"))
            (should (= (length (xide-test--claude-runs log)) 1))
            ;; complete, it writes no more
            (should (equal (xide-agent-text-so-far a) "")))
        (xide-remote-stop))))))

(ert-deftest xide-test-text-so-far ()
  "The reply an agent is writing: until it is a message, or you say something else."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((a (xide-agent-create :name "a" :root (xide-test--repo) :provider 'mockant :model "mock-a" :mode 'auto))
          (all "") (same t)
          (xide-agent-event-functions
           (list (lambda (_ event &rest args)
                   (when (eq event 'text)
                     (setq all (concat all (car args))
                           same (and same (string-suffix-p (xide-agent-text-so-far a) all))))))))
     (xide-agent-send a "chat: hello")
     (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
     (should (and same (not (string-empty-p all))))
     (should (equal (xide-agent-text-so-far a) ""))
     (xide-agent--wrote a "cut")
     (xide-agent--wrote a "")
     (xide-agent--wrote a " short")
     (xide-agent-stop a)
     (should (equal (xide-agent-text-so-far a) "cut short"))
     (cl-letf (((symbol-function 'xide-agent--with-files) #'ignore)) (xide-agent-send a "chat: again"))
     (should (equal (xide-agent-text-so-far a) "")))))

(ert-deftest xide-test-relay-files ()
  "A phone gets the page packed, and not again while it is the same."
  (skip-unless (executable-find "gzip"))
  (let* ((port (xide-test--free-port)) (xide-relay--files (make-hash-table :test #'equal)) (xide-relay--page nil)
         (page (apply #'concat (make-list 100 "<p>页面 of XIDE</p>\n"))) (bytes (encode-coding-string page 'utf-8-unix))
         (dir (make-temp-file "xide-git" t)) (gzip (executable-find "gzip"))
         (ask (lambda (path &rest headers) ; (CODE HEADERS BODY)
                (let ((p (make-network-process :name "xide-test-http" :host "127.0.0.1" :service port :coding 'binary
                                               :noquery t :sentinel #'ignore
                                               :filter (lambda (p s) (process-put p :out (concat (process-get p :out) s))))))
                  (process-send-string p (concat (string-join (cons (concat "GET " path " HTTP/1.1") headers) "\r\n") "\r\n\r\n"))
                  (should (xide-test--wait (lambda () (not (process-live-p p)))))
                  (let* ((out (process-get p :out)) (end (string-search "\r\n\r\n" out)))
                    (list (string-to-number (substring out 9 12)) (substring out 0 end) (substring out (+ end 4)))))))
         (packed (lambda (answer) ; what is packed in it, or nil
                   (when (string-search "\r\nContent-Encoding: gzip" (nth 1 answer))
                     (should (< (length (nth 2 answer)) 300))
                     (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert (nth 2 answer))
                       (should (zlib-decompress-region (point-min) (point-max)))
                       (buffer-string)))))
         (tag nil))
    (unwind-protect
        (progn
          (xide-relay-receive `(files "v1" (("/" "text/html; charset=utf-8" ,page) ("/icon.png" "image/png" "UE5H" base64))))
          (xide-relay-listen "127.0.0.1" port)
          (pcase-let ((`(,code ,headers ,body) (funcall ask "/" "Host: xide.ts.net")))
            (should (equal (list code body) (list 200 bytes)))
            (should (string-search (format "\r\nContent-Length: %d\r\n" (length bytes)) headers))
            (should (string-search "\r\nCache-Control: no-cache\r\n" headers))
            (should (string-search "wss://xide.ts.net" headers))
            (should (string-match "\r\nETag: \\(.*\\)\r\n" headers))
            (setq tag (match-string 1 headers)))
          ;; (the packed page is that alone, not also a warning about this)
          (with-environment-variables (("GZIP" "-9"))
            (dotimes (_ 2) (should (equal (funcall packed (funcall ask "/" "Accept-Encoding: gzip, br")) bytes))))
          ;; it has that one
          (pcase-let ((`(,code ,headers ,body) (funcall ask "/" "Accept-Encoding: gzip" (concat "If-None-Match: " tag))))
            (should (equal (list code body) '(304 "")))
            (should-not (string-search "Content-Length" headers))
            (should (string-search tag headers)))
          (should (equal (nth 2 (funcall ask "/icon.png" "Accept-Encoding: gzip")) "PNG"))
          ;; what is not a file is not kept
          (should (string-search "\r\nCache-Control: no-store\r\n" (nth 1 (funcall ask "/api/state"))))
          ;; other colors: another page.  Git for Windows has a gzip that is not in the PATH
          (make-directory (expand-file-name "cmd" dir))
          (make-directory (expand-file-name "usr/bin" dir) t)
          (make-symbolic-link gzip (expand-file-name "usr/bin/gzip" dir))
          (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (when (equal name "git") (expand-file-name "cmd/git" dir)))))
            (xide-relay-receive `(files "v2" (("/" "text/html; charset=utf-8" ,(concat page "2")))))
            (should (equal (funcall packed (funcall ask "/" "Accept-Encoding: gzip" (concat "If-None-Match: " tag)))
                           (concat bytes "2"))))
          ;; and where there is none at all, it goes as it is
          (cl-letf (((symbol-function 'executable-find) #'ignore))
            (xide-relay-receive `(files "v1" (("/" "text/html; charset=utf-8" ,page))))
            (dotimes (_ 2) (should (equal (seq-elt (funcall ask "/" "Accept-Encoding: gzip") 2) bytes)))))
      (xide-relay-stop "off")
      (delete-directory dir t))))

(ert-deftest xide-test-relay-busy ()
  "While Emacs does not answer, the relay lets the phones in, shows them
the last it had and says that Emacs is busy."
  :tags '(slow)
  (let* ((xide-remote-port (xide-test--free-port))
         (xide-relay-busy-after 1)
         (token (make-string 64 ?a)) (told nil)
         (xide-relay-tell (lambda (m) (push m told)))
         (asked (lambda (kind) (seq-find (lambda (m) (eq (car m) kind)) told)))
         (all-asked-at (lambda (time) (maphash (lambda (_ a) (setf (car a) time)) xide-relay--asks)))
         phone http)
    (unwind-protect
        (progn
          (xide-relay-receive '(files "v1" (("/" "text/html; charset=utf-8" "<p>page</p>"))))
          (xide-relay-receive (list 'devices (list (list :id "d1" :name "phone" :control t
                                                         :hash (secure-hash 'sha256 token)))))
          (xide-relay-receive '(fleet 5.0 "{\"projects\":[]}" (("a1" . "{\"id\":\"a1\"}")) nil nil))
          (xide-relay-listen "127.0.0.1" xide-remote-port)
          (setq phone (xide-test--phone token :tab "t1" :note "page opened: iPhone app"))
          (should (equal (alist-get 'busy (xide-test--hear phone "welcome")) 0))
          (should (equal (alist-get 'agents (alist-get 'fleet (xide-test--hear phone "up"))) (list (list "a1" (xide-relay--hash "{\"id\":\"a1\"}")))))
          (should (equal (funcall asked 'note) '(note "d1" "page opened: iPhone app")))
          (should (equal (funcall asked 'phones) '(phones (("d1" t)))))
          ;; Emacs was asked how the fleet is now, and does not say
          (should (funcall asked 'ping))
          (should (>= (alist-get 'for (xide-test--hear phone "busy" 4)) 1))
          (should (>= (alist-get 'busy (cdr (xide-test--http "GET" "/api/up" token))) 1))
          (let ((st (cdr (xide-test--http "GET" "/api/state" token))))
            (should (equal (alist-get 'id (aref (alist-get 'agents st) 0)) "a1"))
            (should (>= (alist-get 'busy st) 1)))
          ;; what is asked meanwhile waits for it
          (xide-test--say phone '(:t "req" :id 3 :p "api/agent/a1/send" :b (:text "你好" :rid "12345678")))
          (should (xide-test--wait (lambda () (funcall asked 'ask))))
          (pcase-let ((`(ask ,n ,_ ,method ,path ,id ,body) (funcall asked 'ask)))
            (should (equal (list method path id) '("POST" "/api/agent/a1/send" "d1")))
            (should (equal (alist-get 'text (json-parse-string body :object-type 'alist)) "你好"))
            (should-not (xide-test--hear phone "res" 0.2))
            (xide-relay-receive (list 'answer n 200 "{\"ok\":true}"))
            (should (equal (alist-get 'id (xide-test--hear phone "res")) 3)))
          ;; over HTTP nobody waits longer than a browser does
          (setq http (make-network-process :name "xide-test-http" :host "127.0.0.1" :service xide-remote-port
                                           :coding 'binary :noquery t :sentinel #'ignore
                                           :filter (lambda (p s) (process-put p :out (concat (process-get p :out) s)))))
          (process-send-string http (format "GET /api/agent/a1 HTTP/1.1\r\nAuthorization: Bearer %s\r\n\r\n" token))
          (should (xide-test--wait (lambda () (equal (nth 4 (funcall asked 'ask)) "/api/agent/a1"))))
          (funcall all-asked-at (- (float-time) 30))
          (should (xide-test--wait (lambda () (string-prefix-p "HTTP/1.1 503" (or (process-get http :out) "")))))
          (should (string-search "XIDE is busy" (process-get http :out)))
          ;; all answered: no longer busy
          (dolist (n (hash-table-keys xide-relay--asks)) (xide-relay-receive (list 'answer n)))
          (process-put phone :heard (seq-filter (lambda (m) (equal (alist-get 'for m) 0)) (process-get phone :heard)))
          (should (xide-test--hear phone "busy"))
          ;; a phone that says nothing is asleep; after five minutes it is forgotten
          (setf (xide-relay-phone-heard (car xide-relay--phones)) (- (float-time) 100))
          (should (xide-test--wait (lambda () (equal (funcall asked 'phones) '(phones (("d1" nil)))))))
          (setf (xide-relay-phone-heard (car xide-relay--phones)) (- (float-time) 301))
          (should (xide-test--wait (lambda () (not (process-live-p phone)))))
          ;; XIDE quits: the phones are told
          (setq phone (xide-test--phone token :tab "t1"))
          (should (xide-test--hear phone "welcome"))
          (xide-relay-receive '(bye "closed"))
          (should (equal (alist-get 'why (xide-test--hear phone "bye")) "closed"))
          (should (xide-test--wait (lambda () (not (process-live-p phone))))))
      (xide-relay-stop "off")
      (dolist (p (list phone http)) (when (processp p) (delete-process p))))))

(ert-deftest xide-test-remote-relay ()
  "The relay is a process of its own: it answers while this Emacs is busy,
starts again when it ends, waits for the port, and ends with the server."
  :tags '(slow)
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote-relay t)
          (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil) (xide-remote-url "https://box.example.ts.net")
          (xide-remote--devices nil) (xide-remote--changed nil)
          (token (xide-remote--random-hex 32))
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a"))
          (listening (lambda () (eq xide-remote--port-state t)))
          ;; `call-process' holds this Emacs up until curl is done
          (curl (lambda (path &optional who)
                  (with-temp-buffer
                    (call-process "curl" nil t nil "-s" "-m" "9" "-w" "\n%{http_code}"
                                  "-H" (concat "Authorization: Bearer " (or who token))
                                  (format "http://127.0.0.1:%d%s" xide-remote-port path))
                    (goto-char (point-min))
                    (let ((json (ignore-errors (json-parse-buffer :object-type 'alist :array-type 'list))))
                      (cons (progn (goto-char (point-max)) (beginning-of-line) (read (current-buffer))) json)))))
          (taken (make-network-process :name "xide-test-taken" :server t :host "127.0.0.1" :family 'ipv4
                                       :service xide-remote-port :noquery t))
          phone relay)
     (unwind-protect
         (progn
           (xide-write-sexp (xide-remote--devices-file)
                            (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t)))
           (xide-remote-start)
           (should (processp xide-remote--relay))
           ;; another program has the port: said, and tried until it is free
           (should (xide-test--wait (lambda () (and (stringp xide-remote--port-state)
                                                    (string-search "in use" xide-remote--port-state)))
                                    20))
           (delete-process taken)
           (should (xide-test--wait listening 10))
           ;; Emacs waits for curl, the relay answers it: that it is there, and the last fleet
           (should (equal (funcall curl "/api/up") '(200 (busy . 0))))
           (let ((st (funcall curl "/api/state")))
             (should (equal (car st) 200))
             (should (equal (alist-get 'name (car (alist-get 'agents (cdr st)))) "api")))
           (should (equal (car (funcall curl "/")) 200))
           (should (equal (car (funcall curl "/api/state" "0123456789abcdef0123456789")) 401))
           ;; over the socket, through the relay to Emacs and back
           (setq phone (xide-test--phone token :tab "t1" :watch (list :id (xide-agent-id a))))
           (should (xide-test--hear phone "up"))
           (xide-test--say phone (list :t "req" :id 1 :p (format "api/agent/%s/mode" (xide-agent-id a))
                                       :b '(:mode "plan")))
           (should (equal (alist-get 's (xide-test--hear phone "res")) 200))
           (should (eq (xide-agent-mode a) 'plan))
           ;; phones that go away while they are answered do not end it
           (setq relay xide-remote--relay)
           (dotimes (_ 20)
             (let ((p (make-network-process :name "xide-test-gone" :host "127.0.0.1" :service xide-remote-port
                                            :coding 'binary :noquery t)))
               (process-send-string p "GET / HTTP/1.1\r\n\r\n")
               (delete-process p)))
           (should (equal (funcall curl "/api/up") '(200 (busy . 0))))
           (should (eq relay xide-remote--relay))
           ;; it dies: another takes its place, and the log says so
           (signal-process (process-id relay) 9)
           (should (xide-test--wait (lambda () (and (not (eq relay xide-remote--relay)) (funcall listening))) 20))
           (should (string-search "ended (9): started again" (car xide-remote--notes)))
           (should (equal (funcall curl "/api/up") '(200 (busy . 0))))
           ;; the server is turned off: the relay ends, the port is free
           (setq relay xide-remote--relay phone (xide-test--phone token :tab "t1"))
           (should (xide-test--hear phone "welcome"))
           (xide-remote-stop)
           (should (equal (alist-get 'why (xide-test--hear phone "bye")) "off"))
           (should (xide-test--wait (lambda () (not (process-live-p relay))) 5))
           (should-not (equal (car (funcall curl "/api/up")) 200)))
       (xide-remote-stop)
       (dolist (p (list phone taken)) (when (processp p) (delete-process p)))))))

(ert-deftest xide-test-remote-relay-fails ()
  "When the relay's process does not start, this Emacs answers the phones."
  :tags '(slow)
  (xide-test--with-env
   (let* ((xide-remote-relay t) (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil) (xide-remote-url "https://box.example.ts.net")
          (xide-remote--devices nil)
          (invocation-directory invocation-directory))
     (unwind-protect
         (progn
           ;; it may be gone before it is told what to do
           (cl-letf (((symbol-function 'process-send-string) (lambda (&rest _) (error "No longer connected"))))
             (setq invocation-directory "/nonexistent/")
             (xide-remote-start))
           (should (xide-remote-running-p))
           (should (xide-test--wait (lambda () (eq xide-remote--relay t)) 15))
           (should (eq xide-remote--port-state t))
           (should (equal (car (xide-test--http "GET" "/")) 200))
           (should (equal (car (xide-test--http "GET" "/api/state")) 401)))
       (xide-remote-stop)))))

(ert-deftest xide-test-remote-odd-text ()
  "What JSON cannot carry (raw bytes, half a character), or an agent that
cannot be shown, does not keep the fleet from the phones."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote--changed nil)
          (mk (lambda (name) (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a")))
          (a (funcall mk "odd")) (b (funcall mk "broken")) (c (funcall mk "fine"))
          (parse (lambda (s) (json-parse-string s :object-type 'alist :array-type 'list :null-object nil
                                                :false-object nil)))
          (sent nil))
     (setf (xide-agent-detail a) (concat "caf" (string (unibyte-char-to-multibyte #xe9)) " " (string #xd83d) " 好")
           (xide-agent-messages a) (list (list :role 'user :text "\351t\351")
                                         (list :role 'assistant :text (string ?o ?k #xdc00))
                                         ;; a message that cannot be read
                                         (list :role 'assistant :text 'nonsense)))
     (let ((me (funcall parse (xide-remote--agent-json a))))
       (should (equal (alist-get 'detail me) "caf\ufffd \ufffd 好")))
     (cl-letf* ((real (symbol-function 'xide-remote--waiting))
                ((symbol-function 'xide-remote--waiting)
                 (lambda (x) (if (eq x b) (error "Something odd") (funcall real x))))
                ((symbol-function 'xide-remote--tell) (lambda (m) (push m sent)))
                (xide-remote--watched (list (xide-agent-id a))))
       (xide-remote--mark (xide-agent-id a))
       (xide-remote--broadcast)
       (pcase-let ((`(fleet ,_ ,rest ,agents ,changed ,talks) (car sent)))
         (should (alist-get 'modes (funcall parse rest)))
         (should (equal changed (list (xide-agent-id a))))
         (let ((by-name (mapcar (lambda (x) (let ((j (funcall parse (cdr x)))) (cons (alist-get 'name j) j))) agents)))
           (should (= (length by-name) 3))
           (should (equal (alist-get 'detail (cdr (assoc "broken" by-name))) "not shown: Something odd"))
           ;; with the fields that every agent has: a phone gets those that changed
           (should (seq-set-equal-p (mapcar #'car (cdr (assoc "broken" by-name)))
                                    (mapcar #'car (cdr (assoc "fine" by-name)))))
           (should (equal (alist-get 'status (cdr (assoc "fine" by-name))) (symbol-name (xide-agent-status c)))))
         (let ((msgs (mapcar parse (cdr (car talks)))))
           (should (equal (alist-get 'text (nth 0 msgs)) "\ufffdt\ufffd"))
           (should (equal (alist-get 'text (nth 1 msgs)) "ok\ufffd"))
           (should (equal (alist-get 'verb (nth 2 msgs)) "not shown"))))
       ;; and the line it goes over takes everything back as it was
       (should (equal (xide-relay-read (string-trim-right (xide-relay-line (car sent)) "\n")) (car sent)))))))

(ert-deftest xide-test-remote-always-answers ()
  "Whatever goes wrong, what the relay asks is answered: a question left
open would make the phones say for good that XIDE is busy."
  (xide-test--with-env
   (let ((xide-remote--devices (list (list :id "d1" :name "phone" :control t)))
         (xide-remote--late 0) (sent nil))
     (cl-letf (((symbol-function 'xide-remote--tell) (lambda (m) (push m sent)))
               ;; the fleet cannot be told, the log not written
               ((symbol-function 'xide-remote--rest) (lambda () (error "Something odd")))
               ((symbol-function 'xide-remote--note) (lambda (&rest _) (error "No space left"))))
       (xide-remote--from-relay (list 'ping 1 (- (float-time) 60) t))
       (should (equal sent '((answer 1))))
       (dolist (api (list (lambda (&rest _) (error "Broken")) (lambda (&rest _) (signal 'quit nil)) #'ignore))
         (setq sent nil)
         (cl-letf (((symbol-function 'xide-remote--api) api))
           (xide-remote--from-relay (list 'ask 2 (- (float-time) 60) "GET" "/api/agent/x" "d1" "")))
         (should (equal (mapcar (lambda (m) (seq-take m 3)) sent) '((answer 2 500))))))
     ;; what it needs to listen cannot be told: the panel says why
     (let ((xide-remote--link nil) (xide-remote--port-state "starting")
           (xide-remote--door (make-pipe-process :name "xide-test-door" :noquery t))
           (link (make-pipe-process :name "xide-test-link" :noquery t)))
       (cl-letf (((symbol-function 'xide-remote--files) (lambda () (error "No page"))))
         (xide-remote--from-door link "secret\n" "secret"))
       (should (equal xide-remote--port-state "No page"))
       (delete-process link)))))

(ert-deftest xide-test-remote-awake ()
  "The computer stays awake while agents work or a phone looks, and a while
after, unless you sit there."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote--on t) (xide-remote-inhibit-sleep t) (xide-remote-awake-after 60)
          (xide-remote--phones nil) (xide-remote--last-use 0)
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a"))
          (idle 600))
     (cl-letf (((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle)))))
       (setf (xide-agent-status a) 'done)
       (should-not (xide-remote--stay-awake-p))
       (setf (xide-agent-status a) 'working)
       (should (xide-remote--stay-awake-p))
       ;; just finished: the phone hears of it, and may look
       (setf (xide-agent-status a) 'done)
       (should (xide-remote--stay-awake-p))
       ;; you type here: sleep is up to you
       (setq idle 5)
       (should-not (xide-remote--stay-awake-p))
       (setq idle 600 xide-remote--last-use (- (float-time) 3700))
       (should-not (xide-remote--stay-awake-p))
       (let ((xide-remote-inhibit-sleep 'always)) (should (xide-remote--stay-awake-p)))
       ;; a page that is open but asleep does not count, one that looks does
       (setq xide-remote--phones '(("d1" nil)))
       (should-not (xide-remote--stay-awake-p))
       (setq xide-remote--phones '(("d1" nil) ("d2" t)))
       (should (xide-remote--stay-awake-p))
       (let ((xide-remote-inhibit-sleep nil)) (should-not (xide-remote--stay-awake-p)))
       (let ((xide-remote--on nil)) (should-not (xide-remote--stay-awake-p)))))))

(ert-deftest xide-test-remote-beat ()
  "A relay that stands still is ended (and started again); not because this
Emacs was busy and its timers make up for that."
  (let* ((xide-remote--on t) (xide-remote--devices nil) (xide-remote--seen-dirty nil)
         (xide-remote-inhibit-sleep nil) (xide-remote--quiet 0) (xide-remote--beaten 0)
         (xide-remote--relay (make-process :name "xide-test-relay" :command '("sleep" "60") :noquery t))
         (relay xide-remote--relay))
    (unwind-protect
        (progn
          (dotimes (_ 10) (xide-remote--beat))
          (should (= xide-remote--quiet 1))
          (dotimes (_ 3) (setq xide-remote--beaten 0) (xide-remote--beat))
          (should (process-live-p relay))
          (xide-remote--from-relay '(ping 1 1 nil))
          (should (= xide-remote--quiet 0))
          (dotimes (_ 5) (setq xide-remote--beaten 0) (xide-remote--beat))
          (should-not (process-live-p relay)))
      (delete-process relay))))

(ert-deftest xide-test-remote-panel ()
  "The remote panel says what stands between the phone and this computer:
Tailscale, as it is now, and how the connections went."
  (xide-test--with-env
   (let* ((bin (make-temp-file "xide-bin" t))
          (exec-path (cons bin exec-path))
          (ts (expand-file-name "tailscale" bin))
          (xide-remote-url nil) (xide-remote-ntfy-topic nil) (xide-remote--pairing nil)
          (xide-remote--on t) (xide-remote--relay nil) (xide-remote--port-state t) (xide-remote-port 8765)
          (xide-remote--late 0) (xide-git-slow (cons 0 ""))
          (xide-remote--phones '(("d1" t) ("d2" nil)))
          (xide-remote--devices (list (list :id "d1" :name "iPhone app" :control t :seen (float-time))
                                      (list :id "d2" :name "iPad" :seen (float-time))))
          (log (xide-data-file "remote-connections.log"))
          (answer (lambda (state expires serves)
                    (with-temp-file ts
                      (insert "#!/bin/sh\ncase \"$1\" in\n"
                              (format "status) echo '{\"BackendState\":\"%s\",\"Self\":{\"DNSName\":\"box.tail1.ts.net.\",\"KeyExpiry\":\"%s\"}}';;\n"
                                      state (format-time-string "%FT%TZ" (+ (float-time) (* 86400 expires)) t))
                              (format "serve) echo '{\"Web\":{\"box.tail1.ts.net:443\":{\"Handlers\":{\"/\":{\"Proxy\":\"http://127.0.0.1:%s\"}}}}}';;\n"
                                      serves)
                              "esac\n"))
                    (set-file-modes ts #o755)))
          (shows (lambda (text) (with-current-buffer "*XIDE remote*" (string-search text (buffer-string)))))
          (after (lambda (text) (xide-remote-refresh) (xide-test--wait (lambda () (funcall shows text)) 5))))
     (unwind-protect
         (progn
           (with-current-buffer (get-buffer-create "*XIDE remote*") (xide-remote-panel-mode))
           (funcall answer "Running" 100 "8765")
           (should (funcall after "https://box.tail1.ts.net"))
           (should (xide-test--wait (lambda () (eq (plist-get xide-remote--tailscale :serves) 'yes)) 5))
           (should (funcall shows "2 connected"))
           (should (string-match-p "iPhone app .*● online" (with-current-buffer "*XIDE remote*" (buffer-string))))
           (should (string-match-p "iPad .*◌ asleep" (with-current-buffer "*XIDE remote*" (buffer-string))))
           (dolist (bad '("not connected here" "does not pass" "expires in" "on this machine once"))
             (should-not (funcall shows bad)))
           (funcall answer "Stopped" 100 "8765")
           (should (funcall after "Tailscale is not connected here (Stopped): tailscale up"))
           (funcall answer "Running" 5.5 "3000")
           (should (funcall after "does not pass the phone on to XIDE yet; once:  tailscale serve --bg 8765"))
           (should (xide-test--wait (lambda () (funcall shows "expires in 5 days")) 5))
           ;; the connections: what the phone says, and when Emacs kept it waiting and why
           (xide-remote--from-relay '(note "d1" "back after 6 s, try 2; the screen was off for 90 s"))
           (should (funcall shows "back after 6 s"))
           (let ((asked (- (float-time) 9)))
             (setq xide-git-slow (cons (- (float-time) 1) "git merge"))
             (xide-remote--kept-waiting asked)
             (should (string-search "was busy for 9 s (git merge)" (car xide-remote--notes)))
             ;; once, though more was asked meanwhile
             (xide-remote--kept-waiting (1+ asked))
             (xide-remote--kept-waiting (- (float-time) 1))
             (should (= (length xide-remote--notes) 2)))
           (should (= 2 (with-temp-buffer (insert-file-contents log) (count-lines (point-min) (point-max)))))
           ;; kept short
           (write-region (make-string 200001 ?x) nil log nil 'silent)
           (xide-remote--note "phone" "one\nmore")
           (should (< (file-attribute-size (file-attributes log)) 200))
           (should (file-exists-p (concat log ".old")))
           (should (string-suffix-p "one more" (car xide-remote--notes)))
           ;; in a narrow viewer: all keys, in rows that fit, and a long line
           ;; goes on behind its label
           (with-current-buffer "*XIDE remote*"
             (should-not truncate-lines)
             (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) 70))) (xide-remote-refresh))
             (should (string-search "\n c  Server on/off   p  Pair   C-u p  Pair read-only   D  Revoke\n L  New topic"
                                    (buffer-string)))
             (goto-char (point-max))
             (search-backward " c  Server on/off")
             (while (not (eobp))
               (should (<= (- (line-end-position) (point)) 69))
               (forward-line 1))
             (search-backward "NOTIFICATIONS")
             (should (equal (get-text-property (point) 'wrap-prefix) (make-string 15 ?\s)))))
       (kill-buffer "*XIDE remote*")
       (delete-directory bin t)))))

(ert-deftest xide-test-remote-page ()
  "The page carries its version and XIDE's colors; other colors, another version."
  (let* ((files (xide-remote--files)) (html (nth 2 (assoc "/" (nth 2 files)))))
    (should (string-search (format "PAGE = \"%s\"" (nth 1 files)) html))
    (should (string-search (concat "--lime:" (xide-c 'lime)) html))
    (dolist (left '("@PAGE@" "@LOGO@" "/*PALETTE*/")) (should-not (string-search left html)))
    (should (equal (nth 1 files) (nth 1 (xide-remote--files))))
    (let ((xide-ui-tone (if (eq xide-ui-tone 'deep) 'soft 'deep)))
      (should-not (equal (nth 1 files) (nth 1 (xide-remote--files)))))
    ;; an update of XIDE does not change the page that the relay has
    (let ((xide-remote--source '(("index.html" . "as it was") ("sw.js" . "this, too"))))
      (should (equal (mapcar (lambda (path) (nth 2 (assoc path (nth 2 (xide-remote--files))))) '("/" "/sw.js"))
                     '("as it was" "this, too"))))))

(ert-deftest xide-test-remote-page-script ()
  "The page's script is one that a browser reads: an error in it, and the page is empty."
  (skip-unless (executable-find "node"))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "index.html" (xide-remote--dir)))
    (let ((scripts 0) (coding-system-for-write 'utf-8-unix))
      (while (re-search-forward "^<script>$" nil t)
        (let ((beg (point)) (end (progn (re-search-forward "^</script>$") (match-beginning 0))))
          (cl-incf scripts)
          ;; as `script -', not as a module: what a script in a page is
          (should (equal (with-output-to-string
                           (call-process-region beg end "node" nil (list standard-output t) nil
                                                "--input-type=commonjs" "--check" "-"))
                         ""))))
      (should (= scripts 1)))))

(ert-deftest xide-test-remote-page-line ()
  "What the page makes of its line to XIDE, where a WebSocket of a test cannot tell."
  (skip-unless (executable-find "node"))
  ;; an agent you tap before XIDE has answered the page's hello: that socket is told, too
  (should (equal (xide-test--page-js
                  '(("const watching = " . "function hello(") ("function watch()" . "// Over HTTP"))
                  "watch(); L.ws = L.dials.shift(); watch(); process.stdout.write(said.join(' '));"
                  "const S = {agent: 'a2'}, T = new Map([['a2', {list: ['h1']}]]), said = [];
const showTalk = () => {}, loadTalk = () => said.push('http');
const socket = (name, readyState) => ({readyState, send: s => said.push(name + s)});
const L = {ws: null, dials: [socket('open', 1), socket('opening', 0)]};\n")
                 (mapconcat #'identity (make-list 2 "open{\"t\":\"watch\",\"id\":\"a2\",\"have\":[\"h1\"]}") " ")))
  ;; what you had queued comes back when you stop the agent, ahead of what you write;
  ;; what you sent goes, but not what you typed meanwhile
  (should (equal (xide-test--page-js
                  '(("function checking(" . "// the checks of a pipeline") ("async function act(" . "async function missionAct("))
                  "(async () => {
  await act('a1', 'stop'); print();
  document.activeElement = box; box.value = S.drafts.a1 = 'queued'; await act('a1', 'send'); print();
  await act('a1', 'resume'); print();
  process.stdout.write(asked.join(' ') + ' ' + told.join());
})();"
                  "const box = {dataset: {draft: 'a1'}, value: 'draft', closest: () => true}, asked = [], told = [];
const S = {drafts: {a1: 'draft'}, rids: {}, pending: new Set(), calmAt: 9}, CSS = {escape: s => s}, $ = () => box;
const document = {querySelectorAll: () => [box]}, grow = t => t.grown = t.value, confirm = () => true;
const byId = id => ({id, name: 'api'}), actKey = (id, action) => id + action, rid = () => ({rid: 'r1'}), toast = t => told.push(t);
const sync = () => {}, update = () => {}, leaveBox = () => {}, typing = () => false;
const api = async (path, body) => {
  asked.push(path + JSON.stringify(body));
  if (body.text) { box.value += ' more'; S.drafts.a1 += ' more'; }
  return {ok: true, unsent: body.back ? 'queued' : undefined};
};
const print = () => process.stdout.write(JSON.stringify([box.value, box.grown, S.drafts.a1, S.calmAt]) + '\\n');\n")
                 ;; (what you send is drawn at once, though you have just touched the page)
                 "[\"queued\\n\\ndraft\",\"queued\\n\\ndraft\",\"queued\\n\\ndraft\",9]
[\"more\",\"more\",\"more\",0]
[\"more\",\"more\",\"more\",0]
api/agent/a1/stop{\"back\":true} api/agent/a1/send{\"text\":\"queued\",\"message\":true,\"rid\":\"r1\"} api/agent/a1/resume{} Stopped,Sent,Continuing"))
  ;; a message whose answer was lost: XIDE may have it.  Stopped, it is not in
  ;; the box twice; you send it again, and XIDE is told that; once the box was
  ;; empty, the same words are a message of their own
  (should (equal (xide-test--page-js
                  '(("function checking(" . "// the checks of a pipeline") ("function rid(" . "async function missionAct(") ("document.addEventListener(\"input\"" . "// You write to agent A"))
                  "(async () => {
  const type = text => { box.value = text; on({target: box}); }, print = () => said.push(JSON.stringify(box.value));
  type('go on'); await act('a1', 'send'); print();
  await act('a1', 'stop'); print();
  type('go on'); up = true; await act('a1', 'send'); print();
  type('go on'); up = false; await act('a1', 'send'); type(''); type('go on'); up = true; await act('a1', 'send');
  type('other words'); up = false; await act('a1', 'send'); type('other words, longer'); await act('a1', 'stop'); print();
  process.stdout.write(said.join('\\n'));
})();"
                  "let up = false, ids = 0, on;
const box = {dataset: {draft: 'a1'}, value: '', closest: () => true}, said = [];
const S = {drafts: {}, rids: {}, pending: new Set(), calmAt: 9}, CSS = {escape: s => s}, $ = () => box;
const document = {querySelectorAll: () => [box], addEventListener: (_, f) => on = f}, grow = () => {}, confirm = () => true;
const byId = id => ({id, name: 'api'}), actKey = (id, action) => id + action, newId = () => 'n' + ++ids, toast = () => {};
const sync = () => {}, update = () => {}, writing = () => {}, leaveBox = () => {}, typing = () => false;
const api = async (path, body) => {
  if (body.back) return {ok: true, unsent: 'first\\n\\ngo on'};
  said.push([body.text, body.rid, body.again || ''].join(' '));
  if (!up) throw Object.assign(new Error('Offline'), {down: true});
  return {ok: true};
};\n")
                 "go on n1 \n\"go on\"\n\"first\\n\\ngo on\"\ngo on n1 true\n\"\"\ngo on n2 \ngo on n3 \nother words n4 \n\"first\\n\\ngo on\\n\\nother words, longer\""))
  ;; what an XIDE from before tells, which was updated since but not started again
  (should (equal (xide-test--page-js
                  '(("const F = " . "const T = ") ("function fleetChanged" . "function takeTalk"))
                  "const names = () => S.state.agents.map(a => a.name).join();
takeFleet({now: 1, at: 1, agents: [['a1', 'h1'], ['a2', 'h2']], new: {a1: {name: 'api'}, a2: {name: 'web'}}, rest: {}, restHash: 'r'});
process.stdout.write(names() + ' ');
takeFleet({now: 2, at: 2, agents: [['a2', 'h3'], ['a1', 'h1']], new: {a2: {name: 'site'}}});
process.stdout.write(names() + ' ' + JSON.stringify(F.order));"
                  "const S = {};\n")
                 "api,web site,api [[\"a2\",\"h3\"],[\"a1\",\"h1\"]]")))

(ert-deftest xide-test-remote-page-tables ()
  "The page shows a markdown table as one, its text whole and never as a
tag, and gives what characters draw the room of its columns."
  (skip-unless (executable-find "node"))
  (let* ((html (lambda (&rest lines)
                 "What the page's own script makes of LINES."
                 (xide-test--page-js '(("const esc = " . "const S = ") ("// -+ what agents write" . "// -+ what needs you"))
                                     (format "process.stdout.write(md(%s))"
                                             (xide-json-encode (string-join lines "\n"))))))
         ;; its rows, each the texts of its cells
         (rows (lambda (html)
                 (mapcar (lambda (tr) (mapcar (lambda (c) (replace-regexp-in-string "<[^>]*>" "" c))
                                              (butlast (split-string tr "</t[hd]>"))))
                         (butlast (split-string html "</tr>"))))))
    (let ((h (funcall html "结果：" "| 文件 | 说明 | n |" "|:--|:-:|--:|" "| `a|b` | x \\| y<br>z | 1 |"
                      "| <img src=x> | **粗** |" "| - | - | - |" "完")))
      (should (string-prefix-p "<p>结果：</p><div class=\"tbl\"><table><thead>" h))
      (should (string-suffix-p "</table></div><p>完</p>" h))
      (should (equal (cons '("结果：文件" "说明" "n") (cdr (funcall rows h)))
                     '(("结果：文件" "说明" "n") ("a|b" "x | yz" "1") ("&lt;img src=x&gt;" "粗" "") ("-" "-" "-"))))
      (should (string-search "<td class=\"mid short\">x | y<br>z</td><td class=\"right short\">1</td>" h)))
    ;; without outer bars, without a header, cut off; and what is none
    (should (equal (funcall rows (funcall html "a | b" "--|--" "1 | 2")) '(("a" "b") ("1" "2"))))
    (should-not (string-search "<th" (funcall html "| a | b |" "| c | d |")))
    (should (equal (funcall rows (funcall html "| a | b |" "|---|---|" "| c | d…")) '(("a" "b") ("c" "d…"))))
    (should (equal (funcall html "a | b" "|x|" "c") "<p>a | b<br>|x|<br>c</p>"))
    ;; drawn: Chinese and boxes are marked, for the room they lack
    (let ((h (funcall html "```" "│ 名称 │ ✅ │" "```")))
      (should (equal h (concat "<pre class=\"grid box\"><span class=\"b\">│</span> <span class=\"w\">名称</span> "
                               "<span class=\"b\">│</span> <span class=\"c2\">✅</span> <span class=\"b\">│</span></pre>"))))
    (should (string-prefix-p "<pre class=\"grid\">" (funcall html "```" "make      # all" "make test # 测试" "```")))
    ;; other code goes on below where it is too long
    (should (equal (funcall html "```" "Ends.  Two spaces." "+   if (a || b)" "```") "<pre>Ends.  Two spaces.\n+   if (a || b)</pre>"))
    (should (equal (funcall html "```py" "a = 1  # one" "b = 2  # two" "```") "<pre>a = 1  # one\nb = 2  # two</pre>"))))

(ert-deftest xide-test-remote-page-draws ()
  "The page draws only the parts of it that changed; the others stay as they
are, with what you selected in them."
  (skip-unless (executable-find "node"))
  (should
   (equal
    (split-string
     (xide-test--page-js
      '(("const template = " . "// The page as it is now"))
      "
const app = new E(), msg = (key, was, ...parts) => ({cls: 'msg', key, was, parts});
function step(...parts) {
  const fresh = [];
  moves = 0;
  const changed = draw(app, parts, fresh);
  console.log(changed ? 'drawn' : 'as it was', app.children.map(String).join(' '), fresh.length, moves);
}
step('a', 'b', 'c');
step('a', false, 'b', 'c');
step('b', 'c', 'd');
step('d', 'b', 'c');
step('x', 'y', 'x', 'y', 'x');
step('y', 'x', 'y', 'x', 'z');
step('head', {parts: ['1', msg('writes', null, 'p', 'q')]});
const inner = app.children[1], live = inner.children[1];
step('head 2', {parts: ['1', msg('m', 'writes', 'p', 'q and more'), msg('writes', null, 'p')]});
console.log(app.children[1] === inner && inner.children[1] === live);"
      "let moves = 0;
class E {
  constructor(html) { this.html = html; this.children = []; }
  get firstElementChild() { return this.children[0] || null; }
  get nextElementSibling() { const all = this.up.children; return all[all.indexOf(this) + 1] || null; }
  set innerHTML(html) { this.content = {firstElementChild: new E(html)}; }
  toString() { return this.html || `(${this.children.join(' ')})`; }
  remove() { this.up.children.splice(this.up.children.indexOf(this), 1); this.up = null; }
  insertBefore(e, at) {
    if (e.up) e.remove();
    this.children.splice(at ? this.children.indexOf(at) : this.children.length, 0, e);
    e.up = this; moves++;
  }
}
const document = {createElement: () => new E()};
")
     "\n" t)
    '("drawn a b c 3 3"
      "as it was a b c 0 0"
      "drawn b c d 1 1"                 ; one gone, one new
      "drawn d b c 0 1"
      "drawn x y x y x 5 5"
      "drawn y x y x z 1 1"             ; of some alike none is put elsewhere
      "drawn head (1 (p q)) 6 6"
      "drawn head 2 (1 (p q and more) (p)) 4 4" ; complete, it stays in its place
      "true"))))

(ert-deftest xide-test-remote-sent-once ()
  "A phone's message sent again with the same id, its answer lost on the
way, is answered but not taken twice."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-remote-port (xide-test--free-port))
          (xide-remote-inhibit-sleep nil)
          (xide-remote--devices nil)
          (xide-remote--answered (make-hash-table :test #'equal))
          (token (xide-remote--random-hex 32))
          (other (xide-remote--random-hex 32))
          (a (xide-agent-create :name "api" :root repo :provider 'mockant :model "mock-a"))
          (url (format "/api/agent/%s/send" (xide-agent-id a)))
          (taken nil))
     (cl-letf (((symbol-function 'xide-agent-send) (lambda (_a text) (push text taken))))
       (unwind-protect
           (progn
             (xide-remote-start)
             (setq xide-remote--devices
                   (list (list :id "d1" :name "phone" :hash (xide-remote--hash token) :control t)
                         (list :id "d2" :name "ipad" :hash (xide-remote--hash other) :control t)))
             (xide-remote--tell-devices)
             (dotimes (_ 2)
               (should (equal (xide-test--http "POST" url token '(:text "改一下" :rid "6f1c0e2a-1"))
                              '(200 (ok . t)))))
             (should (equal taken '("改一下")))
             ;; a new message, even with the same words; another phone's ids are its own
             (should (equal (car (xide-test--http "POST" url token '(:text "改一下" :rid "6f1c0e2a-2"))) 200))
             (should (equal (car (xide-test--http "POST" url other '(:text "改一下" :rid "6f1c0e2a-1"))) 200))
             ;; no id (an older page): taken each time
             (should (equal (car (xide-test--http "POST" url token '(:text "again"))) 200))
             (should (equal (car (xide-test--http "POST" url token '(:text "again"))) 200))
             (should (equal (reverse taken) '("改一下" "改一下" "改一下" "again" "again")))
             ;; you send it again: when the agent was stopped since, it takes it once more
             (let ((again '(:text "改一下" :rid "6f1c0e2a-1" :again t)) (n (length taken)))
               (dolist (st '(working done error))
                 (setf (xide-agent-status a) st)
                 (should (equal (car (xide-test--http "POST" url token again)) 200)))
               (setf (xide-agent-status a) 'stopped)
               ;; (the page itself, which had no answer yet, does not mean that)
               (should (equal (car (xide-test--http "POST" url token '(:text "改一下" :rid "6f1c0e2a-1"))) 200))
               (should (= (length taken) n))
               (should (equal (car (xide-test--http "POST" url token again)) 200))
               (should (= (length taken) (1+ n)))
               (setf (xide-agent-status a) 'working)
               (should (equal (car (xide-test--http "POST" url token again)) 200))
               (should (= (length taken) (1+ n)))
               (setf (xide-agent-status a) 'idle))
             ;; a refused one is not kept: sent again, it is tried again
             (should (equal (car (xide-test--http "POST" url token '(:text "" :rid "6f1c0e2a-3"))) 400))
             (should (equal (car (xide-test--http "POST" url token '(:text "now" :rid "6f1c0e2a-3"))) 200))
             (should (equal (car taken) "now"))
             ;; sent again while the first is still being done: try later
             (let ((n (length taken)) second)
               (cl-letf (((symbol-function 'xide-agent-send)
                          (lambda (_a text)
                            (push text taken)
                            (unless second
                              (setq second (xide-test--http "POST" url token '(:text "slow" :rid "6f1c0e2a-4")))))))
                 (should (equal (car (xide-test--http "POST" url token '(:text "slow" :rid "6f1c0e2a-4"))) 200)))
               (should (equal (car second) 503))
               (should (= (length taken) (1+ n)))
               (should (equal (car (xide-test--http "POST" url token '(:text "slow" :rid "6f1c0e2a-4"))) 200))
               (should (= (length taken) (1+ n)))))
         (xide-remote-stop))))))

(ert-deftest xide-test-chat-fold-long ()
  "A long reply folds while it streams; TAB shows all of it and folds it again."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-chat-fold-long 24) (xide-chat-fold-keep 10)
          (a (xide-agent-create :name "long" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (fold (lambda () (seq-find (lambda (o) (overlay-get o 'xide-fold))
                                     (overlays-in (point-min) (point-max))))))
     (with-current-buffer (xide-chat-buffer a)
       (funcall emit 'user "explain")
       (funcall emit 'text "short answer\n")
       (funcall emit 'tool-call (list :id "1" :name "read_file" :input '((path . "a.py"))))
       (should-not (funcall fold))           ; short replies stay as they are
       ;; 20 lines: not folded yet
       (dotimes (i 20) (funcall emit 'text (format "line %d\n" i)))
       (should-not (funcall fold))
       ;; past 24 lines it folds, while it still streams
       (dotimes (i 20) (funcall emit 'text (format "line %d\n" (+ 20 i))))
       (let ((o (funcall fold)))
         (should o)
         ;; the first 10 lines stay, the rest is behind the label
         (should (string-prefix-p "line 10" (buffer-substring-no-properties
                                              (overlay-start o) (overlay-end o))))
         (should (string-match-p "▸ 30 more lines" (overlay-get o 'display)))
         (funcall emit 'text "line 40\n")
         (should (string-match-p "▸ 31 more lines" (overlay-get o 'display))))
       (funcall emit 'assistant-end (list :usage (list :in 10 :out 10 :cache-read 0)))
       (funcall emit 'status 'done nil)
       (let ((o (funcall fold)))
         ;; once the reply is complete the fold stops growing: the footer is outside
         (should-not (string-match-p "done" (buffer-substring-no-properties
                                              (overlay-start o) (overlay-end o))))
         (goto-char (overlay-start o))
         (xide-chat-toggle-long)
         (should (overlay-get o 'xide-open))
         (should-not (overlay-get o 'display))
         ;; in a row of its own, in line with the text, and as large: the blank
         ;; line that comes after it is half as high
         (let* ((s (overlay-get o 'after-string)) (at (string-match "▴ show less\n\\'" s)))
           (should (equal (substring-no-properties s 0 at) " "))
           (should (equal (get-text-property 0 'line-prefix s) (xide-chat--text-col)))
           (dotimes (i (length s)) (should (memq 'default (ensure-list (get-text-property i 'face s))))))
         ;; TAB from inside the reply folds it again
         (goto-char (+ (overlay-start o) 20))
         (xide-chat-toggle-long)
         (should-not (overlay-get o 'xide-open))
         (should (string-match-p "▸ 31 more lines" (overlay-get o 'display))))))))

(ert-deftest xide-test-chat-less-while-it-writes ()
  "\"show less\" has a row of its own also below a line that is not complete."
  (xide-test--with-env
   (let* ((xide-chat-fold-long 24) (xide-chat-fold-keep 10)
          (a (xide-agent-create :name "long" :root (xide-test--repo) :provider 'mockant :model "mock-a"))
          (says (lambda (text) (xide-agent--emit a 'text text) (xide-chat--flush-text a)))
          (less (lambda () (substring-no-properties
                            (overlay-get (seq-find (lambda (o) (overlay-get o 'xide-fold)) (overlays-in (point-min) (point-max)))
                                         'after-string)))))
     (with-current-buffer (xide-chat-buffer a)
       (dotimes (i 30) (funcall says (format "line %d\n" i)))
       (xide-chat-toggle-long)
       (should (equal (funcall less) " ▴ show less\n"))
       (funcall says "and a last")
       (should (equal (funcall less) "\n ▴ show less\n"))
       (funcall says " line\n")
       (should (equal (funcall less) " ▴ show less\n"))))))

(ert-deftest xide-test-chat-counts-what-changed ()
  "The line below a turn counts the files that were changed, not the tries."
  (xide-test--with-env
   (let* ((a (xide-agent-create :name "n" :root (xide-test--repo) :provider 'mockant :model "mock-a"))
          (id 0)
          (edit (lambda (path result denied)
                  (let ((call (list :id (number-to-string (cl-incf id)) :name "edit_file"
                                    :input `((path . ,path) (old_string . "1") (new_string . "2")))))
                    (xide-agent--emit a 'tool-call call)
                    (unless denied (xide-agent--emit a 'touched path 'edit))
                    (xide-agent--emit a 'tool-result call result denied))))
          (end (lambda ()
                 (xide-agent--emit a 'status 'done nil)
                 (with-current-buffer (xide-chat-buffer a)
                   (save-excursion (goto-char (point-max)) (search-backward "✔ done")
                                   (buffer-substring-no-properties (point) (line-end-position)))))))
     (xide-chat-buffer a)
     (xide-agent--emit a 'user "go")
     (funcall edit "a.py" "The user denied this" t)
     (should (string-prefix-p "✔ done · 1 tool · 0s" (funcall end)))
     (xide-agent--emit a 'user "again")
     (funcall edit "a.py" "The user denied this" t)
     (dolist (path '("a.py" "b.py" "a.py")) (funcall edit path "ok" nil))
     (should (string-prefix-p "✔ done · 4 tools · 2 files changed" (funcall end)))
     ;; drawn again from what is saved, it says the same
     (let* ((n 0) (calls (mapcar (lambda (path) (list :id (format "s%d" (cl-incf n)) :name (if (= n 2) "write_file" "edit_file") :input `((path . ,path))))
                                 (list "a.py" "b.py" (expand-file-name "a.py" (xide-agent-root a)) "c.py"))))
       (kill-buffer (xide-chat-buffer a))
       (setf (xide-agent-messages a)
             (list (list :role 'user :text "again") (list :role 'assistant :text "" :calls calls)
                   (list :role 'tool :results (mapcar (lambda (c) (list :id (plist-get c :id) :name (plist-get c :name) :content "ok"
                                                                        :error (equal (plist-get c :id) "s4")))
                                                      calls))))
       (with-current-buffer (xide-chat-buffer a)
         (should (string-search "✔ · 4 tools · 2 files changed" (buffer-string))))))))

(ert-deftest xide-test-chat-transcript-layout ()
  "Blocks are spaced, reads share a line, thinking is transient, a footer ends the turn."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "lay" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (call (lambda (id name input) (list :id id :name name :input input))))
     (with-current-buffer (xide-chat-buffer a)
       (funcall emit 'user "fix it")
       (funcall emit 'thinking "...")
       (should (string-match-p "thinking…" (buffer-string)))
       (funcall emit 'text "Look at `answer()` **first**.\n- one\n")
       (should-not (string-match-p "thinking…" (buffer-string)))
       (funcall emit 'tool-call (funcall call "1" "read_file" '((path . "a.py"))))
       (funcall emit 'tool-call (funcall call "2" "read_file" '((path . "b.py"))))
       (funcall emit 'tool-call (funcall call "3" "edit_file"
                                        '((path . "a.py") (old_string . "x") (new_string . "y\nz"))))
       (funcall emit 'touched "a.py" 'edit)
       (funcall emit 'tool-result (funcall call "3" "edit_file" nil) "Edited a.py" nil)
       (funcall emit 'tool-call (funcall call "4" "run_shell" '((command . "pytest"))))
       (funcall emit 'tool-result (funcall call "4" "run_shell" nil) "2 passed" nil)
       (funcall emit 'assistant-end (list :usage (list :in 1000 :out 20 :cache-read 0)))
       (funcall emit 'status 'done nil)
       (let ((tr (buffer-substring-no-properties (point-min) xide-chat--out)))
         (should (string-match-p "❯ fix it" tr))
         (should (string-match-p "\n\n● Look at" tr))
         ;; two reads, one line; the edit's result on the edit's line
         (should (string-match-p "· Read +a.py, b.py\n✎ Edit +a.py  ✔ \\+2 −1\n\\$ Run +pytest\n2 passed\n" tr))
         (should (string-match-p "\n\n✔ done · 4 tools · 1 file changed · 1.0k↑ 20↓" tr))
         (should-not (string-match-p "thinking\\|working" tr)))
       ;; markdown: markers hidden, code styled
       (goto-char (point-min))
       (search-forward "`answer")
       (should (equal (get-text-property (1- (match-beginning 0)) 'display) nil))
       (should (equal (get-text-property (match-beginning 0) 'display) ""))
       (search-forward "**first")
       (should (equal (get-text-property (match-beginning 0) 'display) ""))
       ;; a rebuilt transcript reads the same
       (let ((live (buffer-substring-no-properties (point-min) xide-chat--out)))
         (kill-buffer)
         (setf (xide-agent-messages a)
               (list (list :role 'user :text "fix it")
                     (list :role 'assistant :text "Look at `answer()` **first**.\n- one"
                           :calls (list (funcall call "1" "read_file" '((path . "a.py")))
                                        (funcall call "2" "read_file" '((path . "b.py")))))))
         (with-current-buffer (xide-chat-buffer a)
           (let ((tr (buffer-substring-no-properties (point-min) xide-chat--out)))
             (should (string-match-p "· Read +a.py, b.py\n" tr))
             (should (string-match-p "\n\n✔ · 2 tools" tr))
             (should (string-match-p "❯ fix it" live)))))))))

(defun xide-test--drawn (beg end)
  "Lines between BEG (a line start) and END as Emacs draws them, without
their line prefixes: display strings in place, `:align-to' spaces as
wide as they come out (counted from the window's edge, prefix included)."
  (let ((lines nil) (p beg)
        (pre (string-width (or (get-text-property beg 'line-prefix) "")))
        (line ""))
    (while (< p end)
      (let* ((next (min (next-single-property-change p 'display nil end)
                        (save-excursion (goto-char p) (if (search-forward "\n" end t) (point) end))))
             (d (get-text-property p 'display)))
        (cond
         ((stringp d) (setq line (concat line (substring-no-properties d))))
         ((eq (car-safe d) 'space)
          (let ((to (plist-get (cdr d) :align-to)))
            (setq line (concat line (make-string (max 0 (- (if (consp to) (car to) to)
                                                           pre (string-width line)))
                                                 ?\s)))))
         (t (let ((s (buffer-substring-no-properties p next)))
              (if (not (string-suffix-p "\n" s))
                  (setq line (concat line s))
                (push (concat line (substring s 0 -1)) lines)
                (setq line ""
                      pre (string-width (or (get-text-property next 'line-prefix) "")))))))
        (setq p next)))
    (when (> (length line) 0) (push line lines))
    (nreverse lines)))

(defun xide-test--bars (line)
  "Columns of the bars and crossings of table LINE."
  (let ((out nil) (col 0))
    (dolist (c (append line nil))
      (when (memq c '(?│ ?┼)) (push col out))
      (setq col (+ col (char-width c))))
    (nreverse out)))

(ert-deftest xide-test-chat-tables ()
  "Markdown tables are lined up with quiet rules; bold figures stand out."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "tab" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args))))
     (with-current-buffer (xide-chat-buffer a)
       (setq-local xide-chat--cols 100)
       (funcall emit 'user "compare")
       (funcall emit 'text "| Metric | Before | After |\n|---|---|---|\n")
       (funcall emit 'text "| Speed | 1.0x | **10.6x** |\n| Drift per 1k | 8,898,497 | 0 |\n")
       (funcall emit 'text "Done: **10.6x** faster.\n")
       (funcall emit 'assistant-end (list :usage (list :in 10 :out 2 :cache-read 0)))
       (goto-char (point-min))
       (search-forward "Metric")
       (let ((tbl (xide-test--drawn (line-beginning-position)
                                    (save-excursion (forward-line 4) (point)))))
         ;; columns line up; outer bars vanish, inner ones are thin lines
         (should (string-match-p " Metric       │ Before    │ After \\'" (nth 0 tbl)))
         (should (string-match-p "\\`─+┼─+┼─+\\'" (nth 1 tbl)))
         (should (equal " Speed        │ 1.0x      │ 10.6x " (nth 2 tbl)))
         (should (equal " Drift per 1k │ 8,898,497 │ 0 " (nth 3 tbl)))
         ;; the crossings of the rule sit under the bars
         (should (equal (xide-test--bars (nth 1 tbl)) (xide-test--bars (nth 2 tbl))))
         (should (equal (xide-test--bars (nth 0 tbl))
                        (mapcar (lambda (c) (+ c 2)) (xide-test--bars (nth 2 tbl))))))
       (search-forward "10.6x** faster")
       (should (equal (plist-get (get-text-property (- (point) 12) 'face) :foreground)
                      (xide-c 'blue)))))))

(ert-deftest xide-test-chat-table-cells ()
  "Cell text breaks into lines between words, Chinese characters, after
dashes and slashes; not before closing punctuation."
  (should (equal (xide-chat--wrap-cell "aaaa bbbb" 6) '("aaaa" "bbbb")))
  (should (equal (xide-chat--wrap-cell "aaaa bbbb" 9) '("aaaa bbbb")))
  (should (equal (xide-chat--wrap-cell "流式文字批量插入" 8) '("流式文字" "批量插入")))
  (should (equal (xide-chat--wrap-cell "你好，世界" 4) '("你" "好，" "世界")))
  (should (equal (xide-chat--wrap-cell "abcdefghij" 4) '("abcd" "efgh" "ij")))
  (should (equal (xide-chat--wrap-cell "xide-chat-stream" 10) '("xide-chat-" "stream")))
  (should (equal (xide-chat--wrap-cell "see lisp/xide-chat.el" 12) '("see lisp/" "xide-chat.el")))
  ;; the signs that begin a word stay with it
  (should (equal (xide-chat--wrap-cell "npm test -- --coverage" 14) '("npm test --" "--coverage")))
  (should (equal (xide-chat--wrap-cell "cat /etc/hosts" 9) '("cat /etc/" "hosts")))
  (should (equal (xide-chat--wrap-cell "cat /etc/hosts" 7) '("cat" "/etc/" "hosts")))
  (should (equal (xide-chat--wrap-cell "mcp__github__issue" 6) '("mcp__" "github" "__" "issue")))
  (should (equal (xide-chat--wrap-cell "https://example.com/" 12) '("https://" "example.com/")))
  (should (equal (xide-chat--wrap-cell "ab cd__ef" 6) '("ab" "cd__ef")))
  ;; hidden markup takes no room
  (let ((s (concat (propertize "**" 'display "") "粗体" (propertize "**" 'display "") "字")))
    (should (equal (mapcar #'substring-no-properties (xide-chat--wrap-cell s 6))
                   '("**粗体**字"))))
  ;; as wide as the widest cell when it fits; else narrowed, keeping words whole
  (let ((meas (list (mapcar #'xide-chat--cell-measure '("name" "a fairly long description here")))))
    (should (equal (xide-chat--table-widths meas 80) '(4 30)))
    (should (equal (xide-chat--table-widths meas 25) '(4 16)))
    (should (equal (xide-chat--cell-measure "a<br>longer line") '((1 11) . 6))))
  ;; narrower than three Chinese characters only if the table then fits
  (let ((meas (list (make-list 5 (xide-chat--cell-measure "some words in a cell")))))
    (should (equal (xide-chat--table-widths meas (+ 14 30)) '(6 6 6 6 6)))
    (should (= (apply #'+ (xide-chat--table-widths meas (+ 14 24))) 24))
    (should (equal (xide-chat--table-widths meas (+ 14 20)) '(4 4 4 4 4)))
    (should (equal (xide-chat--table-widths meas (+ 14 19)) '(6 6 6 6 6)))))

(ert-deftest xide-test-chat-table-fit ()
  "A table wider than its window keeps its rows: cells too long for their
column go on, inside it, on the next lines; the bars stay straight.  It
is drawn again when the window gets wider."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "fit" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (long "保存一个 agent 的历史，随消息变多而越来越慢")
          (drawn (lambda ()
                   (goto-char (point-min))
                   (search-forward "操作")
                   (xide-test--drawn (line-beginning-position)
                                     (save-excursion (search-forward "Done") (line-beginning-position))))))
     (with-current-buffer (xide-chat-buffer a)
       (setq-local xide-chat--cols 50)
       (funcall emit 'user "compare")
       (funcall emit 'text (concat "| 操作 | 优化前 | 优化后 |\n|---|---|---|\n"
                                   "| " long " | 41ms，而且随历史变长 | 1.2ms |\n"
                                   "| HUD | 2.5ms | 0.4ms |\n"
                                   "| `a\\|b` | x<br>y | z |\n"
                                   "Done.\n"))
       (funcall emit 'assistant-end (list :usage (list :in 10 :out 2 :cache-read 0)))
       (let* ((lines (funcall drawn))
              (bars (xide-test--bars (nth 2 lines))))
         ;; every line fits (the first one, after the bullet, has a shorter
         ;; prefix); every bar of every line is in the same place
         (should (<= (+ 3 (string-width (car lines))) 50))
         (dolist (l (cdr lines))
           (should (<= (+ 5 (string-width l)) 50)))
         (dolist (l (cdr lines))
           (should (equal (xide-test--bars l) bars)))
         ;; the long cell's text is all there, down its column
         (should (equal (replace-regexp-in-string
                         "[ \n]" ""
                         (mapconcat (lambda (l) (car (split-string l "│")))
                                    (seq-take-while (lambda (l) (not (string-match-p "HUD" l)))
                                                    (cddr lines))
                                    ""))
                        (replace-regexp-in-string " " "" long)))
         ;; a short row stays on one line; \| is a bar in the text; <br> breaks
         (should (equal (seq-count (lambda (l) (string-match-p "HUD" l)) lines) 1))
         (should (seq-find (lambda (l) (string-match-p "a|b +│ x +│ z" l)) lines))
         (should (seq-find (lambda (l) (string-match-p "^ +│ y +│" l)) lines))
         ;; wider: each row on one line
         (xide-chat--relayout-tables 120)
         (let ((wide (funcall drawn)))
           (should (= (length wide) 6))
           (should (seq-find (lambda (l) (string-match-p (concat long " +│ 41ms") l)) wide)))
         ;; and back
         (xide-chat--relayout-tables 50)
         (should (equal (funcall drawn) lines))
         ;; shown in a window: drawn for that window's width
         (save-window-excursion
           (set-window-buffer (selected-window) (current-buffer))
           (xide-chat--tables-check)
           (let ((cols (1- (window-body-width))))
             (should (equal xide-chat--cols cols))
             (should (equal (plist-get (car xide-chat--tables) :cols) cols))
             (dolist (l (cdr (funcall drawn)))
               (should (<= (+ 5 (string-width l)) cols))))))))))

(ert-deftest xide-test-chat-steps-fit ()
  "A step takes one row where that can be: its label goes, then directories,
those of the longest path first.  The text stays whole, and comes back
on screen when the chat gets wider."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "steps" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (call (lambda (id name &rest input) (list :id id :name name :input input)))
          (form "src/components/login/form.tsx") (pay "src/components/checkout/PaymentMethod.tsx")
          (row (lambda (words)
                 (goto-char (point-min))
                 (search-forward words)
                 (car (xide-test--drawn (line-beginning-position) (1+ (line-end-position)))))))
     (with-current-buffer (xide-chat-buffer a)
       (setq-local xide-chat--cols 46)
       (funcall emit 'user "go")
       (funcall emit 'tool-call (funcall call "1" "read_file" (cons 'path form)))
       (should (equal (funcall row "· Read") (concat "· Read   " form)))
       (funcall emit 'tool-call (funcall call "2" "read_file" (cons 'path pay)))
       (should (equal (funcall row "· Read") "· Read   …/form.tsx, …/PaymentMethod.tsx"))
       ;; (there is room for its mark from the start: the row does not change then)
       (let ((edit (funcall call "3" "edit_file" (cons 'path form) '(old_string . "a") '(new_string . "b\nc")
                            '(purpose . "Round the totals"))))
         (funcall emit 'tool-call edit)
         (should (equal (funcall row "✎ Edit") "✎ Edit   …/login/form.tsx"))
         (funcall emit 'tool-result edit "ok" nil)
         (should (equal (funcall row "✎ Edit") "✎ Edit   …/login/form.tsx  ✔ +2 −1")))
       ;; what leads out of the project, and a command, show whole
       (funcall emit 'tool-call (funcall call "4" "write_file" '(path . "/etc/nginx/sites-available/shop.conf")))
       (should (equal (funcall row "✎ Write") "✎ Write  /etc/nginx/sites-available/shop.conf"))
       (funcall emit 'tool-call (funcall call "5" "run_shell" (cons 'command (concat "npx eslint " form))))
       (should (equal (funcall row "$ Run") (concat "$ Run    npx eslint " form)))
       ;; the text is whole: what is copied, and the link on the part shown
       (funcall row "✎ Edit")
       (should (equal (filter-buffer-substring (line-beginning-position) (line-end-position))
                      (concat "✎ Edit   " form "  · Round the totals  ✔ +2 −1")))
       (search-forward "src/")
       (let ((from (match-beginning 0)))
         (should (equal (get-text-property from 'xide-file) form))
         ;; what is not shown has no face: Emacs 29 would draw its line to the edge
         (should-not (get-text-property from 'face))
         (should (assq :underline (get-text-property 0 'face (get-text-property from 'display))))
         ;; wider: all of it
         (setq xide-chat--cols 100)
         (xide-chat--fit-steps)
         (should (equal (funcall row "✎ Edit") (concat "✎ Edit   " form "  · Round the totals  ✔ +2 −1")))
         (should (equal (funcall row "· Read") (concat "· Read   " form ", " pay)))
         (should-not (get-text-property from 'display))
         (should (equal (get-text-property from 'face) (get-text-property (+ from 28) 'face)))
         ;; the longest path first, and only as far as it takes
         (pcase-dolist (`(,cols ,words ,now)
                        `((80 "· Read" ,(concat "· Read   " form ", …/checkout/PaymentMethod.tsx"))
                          (72 "· Read" "· Read   …/components/login/form.tsx, …/checkout/PaymentMethod.tsx")
                          (50 "✎ Edit" "✎ Edit   …/components/login/form.tsx  ✔ +2 −1")
                          (49 "✎ Edit" "✎ Edit   …/login/form.tsx  ✔ +2 −1")
                          ;; narrower than the name: that is not cut
                          (20 "· Read" "· Read   …/form.tsx, …/PaymentMethod.tsx")))
           (setq xide-chat--cols cols)
           (xide-chat--fit-steps)
           (should (equal (funcall row words) now))))
       ;; an edit that a window narrowed meanwhile: its mark comes on the same row
       (let ((edit (funcall call "6" "edit_file" '(path . "src/components/login/index.ts") '(old_string . "a") '(new_string . "b"))))
         (setq xide-chat--cols 80)
         (funcall emit 'tool-call edit)
         (setq xide-chat--cols 46)
         (xide-chat--fit-steps)
         (should (string-match-p " src/components/login/index.ts\\'" (funcall row "index.ts")))
         (funcall emit 'tool-result edit "ok" nil)
         (should (string-match-p "  …/login/index.ts  ✔ \\+1 −1\\'" (funcall row "index.ts"))))))))

(ert-deftest xide-test-chat-fitted-again ()
  "A chat that is written to while its window changes size is fitted to it all."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "grow" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (table "| file | what it does in this project |\n|---|---|\n| a.py | the answer to everything there is |\n")
          (path "src/components/login/form.tsx"))
     (with-current-buffer (xide-chat-buffer a)
       (setq-local xide-chat--cols 100)
       (funcall emit 'user "go")
       (funcall emit 'text (concat table "Done.\n"))
       (funcall emit 'tool-call (list :id "1" :name "read_file" :input (list (cons 'path path))))
       (save-window-excursion
         (delete-other-windows)
         (set-window-buffer (split-window-right 40) (current-buffer))
         ;; before it is looked at again, more comes in: that fits already
         (funcall emit 'text (concat table "Done too.\n"))
         (let ((cols (xide-chat--window-cols)))
           (should (< cols 40))
           (should (equal (mapcar (lambda (tbl) (plist-get tbl :cols)) xide-chat--tables) (list cols 100)))
           (xide-chat--tables-check)
           (should (equal (mapcar (lambda (tbl) (plist-get tbl :cols)) xide-chat--tables) (list cols cols)))
           (goto-char (point-min))
           (search-forward "src/")
           (should (equal (get-text-property (match-beginning 0) 'display) "…/"))))))))

(ert-deftest xide-test-rounded-corners ()
  "Corner images are SVGs of the right size, cached; terminals get none."
  (skip-unless (image-type-available-p 'svg))
  (let* ((xide-ui-corner-radius 10)
         (img (xide-ui--corner 'tr 31 "#171b22" "#060709")))
    (should (eq (car img) 'image))
    (should (eq (plist-get (cdr img) :type) 'svg))
    (should (string-match-p "width=\"10\" height=\"31\"" (plist-get (cdr img) :data)))
    (should (eq img (xide-ui--corner 'tr 31 "#171b22" "#060709")))
    ;; the composer's edges: one strip as wide as the text, rounded at both ends
    (should (string-match-p "width=\"480\" height=\"10\""
                            (plist-get (cdr (xide-ui--band nil 480 "#20252e" "#171b22")) :data))))
  ;; the lines they stand on have small letters, but none so small that
  ;; Emacs makes room for a window full of them (75 MB for one pixel)
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (dolist (line '(12 22 60))
        (cl-letf (((symbol-function 'xide-ui-can-round-p) #'always)
                  ((symbol-function 'xide-ui-rounded-p) #'always)
                  ((symbol-function 'xide-ui--line-px) (lambda () line)))
          (setq xide-ui--strip-cache nil)
          (dolist (s (list (xide-ui-bottom-strip) (xide-chat--card-edge t (selected-window)) (xide-chat--card-edge nil (selected-window))))
            (should (<= 0.3 (plist-get (get-text-property 0 'face s) :height) 0.6)))))))
  ;; batch Emacs is a terminal: square panels, no strip under them
  (with-temp-buffer
    (should-not (xide-ui-rounded-p))
    (should-not (xide-ui-mode-line))
    (should (equal (xide-ui-round-title "bar" "#000000") "bar"))))

(ert-deftest xide-test-floating-terminal ()
  "One running terminal per directory, reused, drawn in the palette's colors."
  (xide-test--with-env
   (let* ((repo (file-name-as-directory (xide-test--repo)))
          (xide-terminal-backend 'term)
          (buf (xide-terminal--buffer repo)))
     (unwind-protect
         (progn
           (should (xide-terminal--live-p buf))
           (should (string-match-p "\\`\\*xide-term: " (buffer-name buf)))
           (should (equal (buffer-local-value 'default-directory buf) repo))
           ;; asked again: the same shell, not a new one
           (should (eq (xide-terminal--buffer repo) buf))
           ;; term reads its colors from this vector: ours, from the palette
           (with-current-buffer buf
             (should (local-variable-p 'ansi-term-color-vector))
             (should (equal (face-foreground (aref ansi-term-color-vector 5)) (xide-c 'blue)))
             ;; a sliver of a window gives it no size: term, told that it has
             ;; no column, wraps its lines without end
             (let ((size (lambda () (funcall window-adjust-process-window-size-function
                                             (get-buffer-process buf) (list (selected-window))))))
               (should (consp (funcall size)))
               (cl-letf (((symbol-function 'window-max-chars-per-line) (lambda (&rest _) 1)))
                 (should-not (funcall size))))))
       (let ((kill-buffer-query-functions nil)) (kill-buffer buf))))))

(ert-deftest xide-test-terminal-keys ()
  "XIDE's commands are in its terminals on the key they have elsewhere, and
what is written there is not looked at from its first line on."
  (xide-test--with-env
   (let* ((repo (file-name-as-directory (xide-test--repo))) (xide-terminal-backend 'term)
          (global-map (copy-keymap global-map)) (old (current-global-map)) (xide-terminal-map (make-sparse-keymap))
          (minor-mode-map-alist (cons (cons 'xide-terminal--of xide-terminal-map) minor-mode-map-alist)) buf)
     (define-key global-map (kbd "C-c") (make-sparse-keymap))
     (define-key global-map (kbd "C-x") (copy-keymap ctl-x-map))
     (define-key global-map (kbd "C-c a") 'xide-command-map)
     (define-key global-map (kbd "C-c v") xide-command-map)
     (define-key global-map (kbd "C-x y") 'xide-command-map)
     (define-key global-map [f9] 'xide-command-map)
     (use-global-map global-map)
     (unwind-protect
         (with-current-buffer (setq buf (xide-terminal--buffer repo))
           ;; not what follows C-x a and C-x v
           (dolist (k '("C-c a g" "C-c v g")) (should (eq (key-binding (kbd k)) #'xide-toggle-git)))
           ;; the other keys are the terminal's
           (dolist (k '("C-x" "w")) (should (eq (key-binding (kbd k)) #'term-send-raw)))
           (should (eq (key-binding (kbd "C-c C-c")) (lookup-key term-raw-map (kbd "C-c C-c"))))
           (should-not (lookup-key xide-terminal-map [f9]))
           (should (eq bidi-paragraph-direction 'left-to-right)))
       (use-global-map old)
       (let ((kill-buffer-query-functions nil)) (when buf (kill-buffer buf)))))))

(ert-deftest xide-test-chat-composer ()
  "The input box is a buffer of its own on a floating card; hints are overlays."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "comp" :root repo :provider 'mockant :model "mock-a")))
     (with-current-buffer (xide-chat-input-buffer a)
       (should (derived-mode-p 'xide-chat-input-mode))
       (should (eq xide-ui-focus-proxy (xide-chat-buffer a)))
       (xide-chat--refresh-composer)
       ;; the card: a lighter backdrop from the prompt to the end, typing included
       (should (equal (plist-get (overlay-get xide-chat--card-ov 'face) :background)
                      (xide-c 'float)))
       (should (= (overlay-start xide-chat--card-ov) (point-min)))
       (should (= (overlay-end xide-chat--card-ov) (point-max)))
       (should (string-match-p "Ask comp…" (overlay-get xide-chat--bottom-ov 'before-string)))
       (should (string-match-p "C-c C-c" (overlay-get xide-chat--bottom-ov 'before-string)))
       ;; none of it is in the buffer text, so none of it is sent
       (should (equal (buffer-substring-no-properties (point-min) (point-max)) " ❯ "))
       (goto-char (point-max))
       (insert "hello")
       (xide-chat--refresh-composer)
       (should (equal (xide-chat--input-text) "hello"))
       (should (= (overlay-end xide-chat--card-ov) (point-max)))
       (should-not (string-match-p "Ask comp" (overlay-get xide-chat--bottom-ov 'before-string)))
       ;; no completion pops up while typing
       (should-not completion-at-point-functions)
       (should (local-variable-p 'company-idle-delay)))
     ;; the transcript holds no prompt: it ends with the conversation
     (with-current-buffer (xide-chat-buffer a)
       (should (= xide-chat--out (point-max)))
       (should (equal (xide-chat--input-text) "hello")))
     ;; sent from the box: the text goes, the box empties
     (with-current-buffer (xide-chat-input-buffer a)
       (xide-chat-send)
       (should (equal (xide-chat--input-text) ""))
       (should (equal (car xide-chat--history) "hello"))))))

;; What an input method composes (拼音) is a string of an overlay at the
;; cursor, until you choose the word.  The box's own string, at the same place
;; when you write at the end, hid it: always in X, on macOS in an empty box.
(ert-deftest xide-test-input-method ()
  (xide-test--with-env
   (let ((a (xide-agent-create :name "comp" :root (xide-test--repo) :provider 'mockant :model "mock-a"))
         (compose (lambda (string how)
                    (let ((o (make-overlay (point) (point)))) (overlay-put o how string) o)))
         (hidden (lambda ()              ; is the hint of the empty box?
                   (let ((s (overlay-get xide-chat--bottom-ov 'before-string)))
                     (pcase (and (string-match "Ask comp" s) (get-text-property (match-beginning 0) 'display s))
                       (`(when ,condition . ,_) (eval condition))
                       (_ 'none))))))
     (with-current-buffer (xide-chat-input-buffer a)
       (dolist (text '("" "one" "two\nlines"))
         (delete-region xide-chat--input (point-max))
         (goto-char (point-max))
         (insert text)
         (xide-chat--refresh-composer)
         ;; Emacs shows after-strings first, then before-strings, the higher priority last
         (should (= (overlay-start xide-chat--bottom-ov) (overlay-end xide-chat--bottom-ov) (point-max)))
         (should (> (overlay-get xide-chat--bottom-ov 'priority) 0))
         (should-not (overlay-get xide-chat--bottom-ov 'after-string))
         (dolist (o (overlays-in (point-min) (point-max)))
           (unless (= (overlay-start o) (point-min) (overlay-end o))
             (should (eq (and (overlay-get o 'before-string) t) (eq o xide-chat--bottom-ov)))))
         ;; "Ask comp…" goes meanwhile, as in any box
         (dolist (how '(after-string before-string))
           (should-not (xide-chat--composing-p))
           (should (memq (funcall hidden) '(nil none)))
           (let ((o (funcall compose "ni hao" how)))
             (should (xide-chat--composing-p))
             (should (eq (and (funcall hidden) t) t))
             (should (eq (eq (funcall hidden) 'none) (not (string-empty-p text))))
             (delete-overlay o)))
         ;; in the middle of the text it is not in the way
         (unless (string-empty-p text)
           (backward-char)
           (let ((o (funcall compose "ni hao" 'after-string)))
             (should-not (xide-chat--composing-p))
             (delete-overlay o))))))))

(ert-deftest xide-test-chat-placeholder-fits ()
  "The empty input box's hint stays on its line: in a narrow window the
asides go first, then the end of the agent's name."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "auto-refactor" :root repo :provider 'mockant :model "mock-a")))
     (with-current-buffer (xide-chat-input-buffer a)
       (should (equal (xide-chat--placeholder 80)
                      "Ask auto-refactor…  (@ adds a file, /btw asks on the side)"))
       (should (equal (xide-chat--placeholder 50) "Ask auto-refactor…  (@ adds a file)"))
       (should (equal (xide-chat--placeholder 20) "Ask auto-refactor…"))
       (should (equal (xide-chat--placeholder 10) "Ask auto-…"))
       (should (equal (xide-chat--placeholder 1) " "))
       ;; the cursor shows on it, on the input line
       (dolist (room '(50 1)) (should (get-text-property 0 'cursor (xide-chat--placeholder room))))
       ;; Emacs 29 never comes to an end with a string that has a prefix of
       ;; its own when the window has no room for a letter behind that
       (xide-chat--refresh-composer)
       (dolist (o (overlays-in (point-min) (point-max)))
         (dolist (p '(before-string after-string))
           (let ((s (or (overlay-get o p) "")))
             (should-not (text-property-not-all 0 (length s) 'wrap-prefix nil s)))))
       ;; a side question has no /btw of its own
       (setf (xide-agent-role a) 'btw)
       (should (equal (xide-chat--placeholder 80) "Ask auto-refactor…  (@ adds a file)"))
       (setf (xide-agent-role a) nil)
       ;; drawn in a narrow window: prompt and hint fit on one line
       (save-window-excursion
         (delete-other-windows)
         (split-window-right 40)
         (set-window-buffer (selected-window) (current-buffer))
         (xide-chat--refresh-composer)
         (let ((line (car (split-string (overlay-get xide-chat--bottom-ov 'before-string) "\n"))))
           (should (string-prefix-p "Ask auto-refactor…" line))
           (should (< (+ 3 (string-width line)) (window-body-width)))))))))

(ert-deftest xide-test-chat-file-links ()
  "Files in the transcript are links that open in the floating viewer."
  (xide-test--with-env
   (let* ((repo (file-name-as-directory (xide-test--repo)))
          (a (xide-agent-create :name "lnk" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args)))
          (call (lambda (id name input) (list :id id :name name :input input)))
          (opened nil))
     (cl-letf (((symbol-function 'xide-view-file)
                (lambda (file &optional line) (setq opened (list file line)))))
       (with-current-buffer (xide-chat-buffer a)
         (funcall emit 'user "look at @src/util.js please")
         (funcall emit 'tool-call (funcall call "1" "read_file" '((path . "hello.py"))))
         (funcall emit 'tool-call (funcall call "2" "edit_file"
                                          '((path . "hello.py") (old_string . "return 1")
                                            (new_string . "return 2"))))
         (funcall emit 'tool-call (funcall call "3" "run_shell" '((command . "node src/util.js"))))
         (funcall emit 'text "Changed `hello.py:5` and src/util.js, not foo.py or e.g. this.\n")
         (funcall emit 'status 'done nil)
         (let ((open-at (lambda (rx)
                          (goto-char (point-min))
                          (re-search-forward rx)
                          (goto-char (match-beginning 1))
                          (setq opened nil)
                          (xide-chat-open-file)
                          opened)))
           ;; the prompt's @mention
           (should (equal (funcall open-at "@\\(src/util.js\\)")
                          (list (expand-file-name "src/util.js" repo) nil)))
           ;; a read: the file from the top
           (should (equal (funcall open-at "Read +\\(hello.py\\)")
                          (list (expand-file-name "hello.py" repo) nil)))
           ;; RET opens it too: the link's keymap wins over the console's
           (should (eq (key-binding (kbd "RET")) #'xide-chat-open-file))
           ;; a click: mouse-1, and mouse-2 too (a left click on a link may
           ;; arrive as mouse-2, whose default pastes the selection)
           (let ((km (get-text-property (point) 'keymap)))
             (should (eq (lookup-key km [mouse-1]) #'xide-chat-open-file))
             (should (eq (lookup-key km [mouse-2]) #'xide-chat-open-file)))
           (let ((pt (point)))
             (set-window-buffer (selected-window) (current-buffer))
             (setq opened nil)
             (goto-char (point-min))
             (xide-chat-open-file (list 'mouse-2 (list (selected-window) pt '(0 . 0) 0)))
             (should (equal opened (list (expand-file-name "hello.py" repo) nil)))
             (goto-char pt))
           ;; an edit: where the new text is (the file still says "return 1": not found)
           (goto-char (point-min)) (re-search-forward "Edit +\\(hello.py\\)")
           (should (equal (get-text-property (match-beginning 1) 'xide-file-hint) "return 2"))
           (should (= (xide-chat--hint-line (expand-file-name "hello.py" repo) "def answer():") 3))
           ;; prose: path:line goes to the line; plain words and missing files are no links
           (should (equal (funcall open-at "`\\(hello.py\\):5`")
                          (list (expand-file-name "hello.py" repo) 5)))
           (should (equal (funcall open-at "node \\(src/util.js\\)")
                          (list (expand-file-name "src/util.js" repo) nil)))
           (should (equal (funcall open-at "and \\(src/util.js\\)")
                          (list (expand-file-name "src/util.js" repo) nil)))
           (goto-char (point-min)) (search-forward "foo.py")
           (should-not (get-text-property (1- (point)) 'xide-file))
           (goto-char (point-min)) (search-forward "e.g")
           (should-not (get-text-property (1- (point)) 'xide-file))))))))

(ert-deftest xide-test-chat-copied ()
  "What is copied of an answer is its text.  In a file it brought the guide
lines of the chat along and hid the marks that were in the file, and a
command chosen with the mouse, up to its last letter, had a ` behind it."
  (xide-test--with-env
   (let* ((a (xide-agent-create :name "a" :root (xide-test--repo))) (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (region (lambda (from to)
                    (goto-char (point-max))
                    (or (search-backward "Run" nil t) (goto-char (point-min)))
                    (list (progn (search-forward from) (match-beginning 0)) (progn (goto-char (match-beginning 0)) (search-forward to)))))
          (copied (lambda (from &optional to)
                    (apply #'copy-region-as-kill (funcall region from (or to from)))
                    (should-not (next-property-change 0 (car kill-ring)))
                    (should-not (text-properties-at 0 (car kill-ring)))
                    (car kill-ring))))
     (with-current-buffer (xide-chat-buffer a)
       (xide-agent--emit a 'text "Run `make test` in **the project**, or `make all`\n\n| a | b |\n|---|---|\n| `x` | y |\n\nSo `one` and\n```\necho `date`\n```\n")
       (xide-agent--emit a 'assistant-end nil)
       ;; whole pairs stay
       (dolist (text '("`make test` in **the project**" "Run `make test`" "test" "| `x` | y |" "Run "
                       "date`"))        ; (those marks you see)
         (should (equal (funcall copied text) text)))
       ;; the half of one that is cut does not
       (pcase-dolist (`(,from ,to ,text)
                      '(("make test`" nil "make test") ("the project**" nil "the project") ("Run `" nil "Run ")
                        ("`make test` in **" nil "`make test` in ") ("test` in **the" nil "test in the")
                        ("test`" "all`" "test in **the project**, or `make all`")
                        ("make all`" "a | b" "make all\n\n| a | b") ("| y |" "one" "| y |\n\nSo one")))
         (should (equal (funcall copied from to) text)))
       ;; from its end to its start, and C-w, which takes nothing away here
       (apply #'copy-region-as-kill (nreverse (funcall region "make test`" "make test`")))
       (should (equal (car kill-ring) "make test"))
       (setq kill-ring nil)
       (should-error (apply #'kill-region (funcall region "make test`" "make test`")) :type 'buffer-read-only)
       (should (equal (car kill-ring) "make test"))
       (funcall copied "`make test`"))
     ;; the other views too, but not the box you write in
     (with-current-buffer (xide-panel-buffer 'agents t)
       (let ((inhibit-read-only t)) (insert (propertize "seen" 'display "drawn" 'face 'bold)))
       (should (equal (funcall copied "seen") "seen")))
     (with-current-buffer (xide-chat-input-buffer a)
       (insert (xide-p "@a.py" 'cyan))
       (kill-region xide-chat--input (point))
       (should (get-text-property 0 'face (car kill-ring)))))))

(ert-deftest xide-test-chat-input-dock ()
  "The input box is docked under the chat's window, stays there, and follows it."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit)
          (a (xide-agent-create :name "dock" :root repo :provider 'mockant :model "mock-a"))
          (b (xide-agent-create :name "dock2" :root repo :provider 'mockant :model "mock-a")))
     (delete-other-windows)
     (xide)
     (xide-select-agent a)
     (let* ((chat (xide--panel-window 'chat))
            (d (xide-chat-dock-window chat)))
       (should (window-live-p d))
       (should (eq (window-buffer d) (xide-chat-input-buffer a)))
       (should (window-dedicated-p d))
       ;; right under the chat, as wide
       (should (= (window-top-line d) (+ (window-top-line chat) (window-total-height chat))))
       (should (= (window-total-width d) (window-total-width chat)))
       ;; as high as its card: the top edge, and what ends each line under it
       (with-current-buffer (window-buffer d)
         (let ((inhibit-read-only t))
           (insert "x")
           (xide-chat--refresh-composer)
           (should (= (window-body-height d)
                      (1+ (seq-count (lambda (c) (eq c ?\n)) (overlay-get xide-chat--bottom-ov 'before-string)))))
           (delete-region xide-chat--input (point-max))))
       ;; jumping to the chat lands in the box; typing in the transcript too
       (xide-focus-chat)
       (should (eq (selected-window) d))
       (with-current-buffer (xide-chat-buffer a)
         (should (eq (key-binding "x") #'xide-chat-type-in-input)))
       (with-selected-window chat
         (let ((last-command-event ?x)) (xide-chat-type-in-input 1)))
       (should (eq (selected-window) d))
       (should (equal (xide-chat--input-text) "x"))
       (with-current-buffer (xide-chat-input-buffer a)
         (let ((inhibit-read-only t)) (delete-region xide-chat--input (point-max))))
       ;; output streaming into the transcript leaves the box as it is
       (let ((h (window-total-height d)))
         (dotimes (i 40) (xide-chat--put a (format "line %d\n" i)))
         (should (= (window-total-height d) h))
         (should (eq (selected-window) d)))
       ;; another agent: the box follows the chat
       (xide-select-agent b)
       (should (eq (window-buffer (xide-chat-dock-window chat)) (xide-chat-input-buffer b)))
       ;; quitting closes it
       (xide-quit)
       (should-not (seq-find (lambda (w) (window-parameter w 'xide-dock-of))
                             (window-list nil 'no-mini)))))))

(ert-deftest xide-test-chat-at-file ()
  "@ picks a file from the agent's folder and mentions it by relative path."
  (xide-test--with-env
   (let* ((repo (file-name-as-directory (xide-test--repo)))
          (a (xide-agent-create :name "at" :root repo :provider 'mockant :model "mock-a")))
     (with-current-buffer (xide-chat-input-buffer a)
       (goto-char (point-max))
       (cl-letf (((symbol-function 'read-file-name)
                  (lambda (_prompt dir &rest _)
                    (should (equal (file-name-as-directory dir) repo))
                    (expand-file-name "hello.py" dir))))
         (insert "look at ")
         (xide-chat-insert-file))
       (should (equal (xide-chat--input-text) "look at @hello.py"))
       ;; after a letter, @ is just @ (an address)
       (insert "mail me")
       (xide-chat-insert-file)
       (should (string-suffix-p "me@" (xide-chat--input-text)))
       ;; cancelled: a plain @ stays
       (insert " ")
       (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) (signal 'quit nil))))
         (xide-chat-insert-file))
       (should (string-suffix-p " @" (xide-chat--input-text)))))))

(ert-deftest xide-test-zoom-together ()
  "Zooming one XIDE buffer zooms them all, title bars included; cards never overflow."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "z" :root repo :provider 'mockant :model "mock-a"))
          (xide-ui-zoom 0)
          (chat (xide-chat-buffer a))
          (other (with-current-buffer (get-buffer-create "*xide-test-panel*")
                   (xide-ui-setup-buffer) (current-buffer)))
          (plain (get-buffer-create "*not-xide*")))
     (unwind-protect
         (progn
           (add-hook 'text-scale-mode-hook #'xide-ui--on-text-scale)
           (with-current-buffer chat (text-scale-set 2))
           (should (= xide-ui-zoom 2))
           (with-current-buffer other
             (should (= text-scale-mode-amount 2))
             (should xide-ui--header-zoom))
           (with-current-buffer plain (should-not (bound-and-true-p text-scale-mode)))
           ;; a buffer made later starts at the same size
           (with-current-buffer (get-buffer-create "*xide-test-late*")
             (xide-ui-setup-buffer)
             (should (= text-scale-mode-amount 2)))
           (xide-zoom-reset)
           (with-current-buffer other
             (should (= text-scale-mode-amount 0))
             (should-not xide-ui--header-zoom)))
       (remove-hook 'text-scale-mode-hook #'xide-ui--on-text-scale)
       (setq xide-ui-zoom 0)
       (mapc #'kill-buffer (list other plain (get-buffer "*xide-test-late*")))))
   ;; content too wide for a card is cut, the right border stays put
   (let ((line (xide-box-line 20 'edge (make-string 40 ?x) (xide-badge "OK" 'lime))))
     (should (string-match-p "…" line))
     (should (<= (string-width (substring-no-properties line 0 (string-match "…" line))) 16)))
   ;; hints wrap to the width
   (let ((s (xide-hints-fill 30 " " "a" "Alpha" "b" "Beta" "c" "Gamma" "d" "Delta")))
     (dolist (l (split-string s "\n"))
       (should (<= (string-width l) 31))))))

;; Animation frames must stay cheap: spinners turn in place, colors are
;; blended once, and nothing animates while the user types.
(ert-deftest xide-test-cheap-animation ()
  (let ((xide-ui--frame 0))
    (with-temp-buffer
      (insert "a " (propertize (xide-spinner-char) 'face 'bold 'xide-marker 7) " b")
      (let ((before (buffer-string)))
        (setq xide-ui--frame 3)
        (xide-ui-respin (current-buffer))
        (should (equal (buffer-substring-no-properties 1 (point-max))
                       (concat "a " (aref xide-ui--spinner 3) " b")))
        ;; the glyph keeps its properties, the rest is untouched
        (should (eq (get-text-property 3 'face) 'bold))
        (should (eq (get-text-property 3 'xide-marker) 7))
        (should (get-text-property 3 'xide-spin))
        (should (= (length before) (length (buffer-string))))))
    ;; the same blend is the same string
    (should (eq (xide-mix 'amber 'dim 0.35) (xide-mix 'amber 'dim 0.35)))
    (should (equal (xide-mix "#000000" "#ffffff" 0.5) "#808080"))
    ;; while keys come in, frames are skipped
    (let ((xide-ui-animate t) (xide-ui--frame 0)
          (xide-ui-busy-function (lambda () t)))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () (seconds-to-time 0.05))))
        (xide-ui--tick)
        (should (= xide-ui--frame 0)))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () (seconds-to-time 1))))
        (xide-ui--tick)
        (should (= xide-ui--frame 1))))
    ;; the clock stands while no agent is busy, and after you left XIDE
    (xide-test--with-env
     (let* ((xide-ui-animate t) (xide-ui--timer nil) (xide--layout-active t)
            (xide-ui-busy-function #'xide--busy-p)
            (a (xide-agent-create :name "a" :root (xide-test--repo) :provider 'mockant :model "mock-a")))
       (should-not xide-ui--timer)
       (dolist (s '(working waiting))
         (xide-agent--set-status a s)
         (xide-ui--tick)
         (should (timerp xide-ui--timer))
         (xide-agent--set-status a 'done)
         (xide-ui--tick)
         (should-not xide-ui--timer))
       (xide-agent--set-status a 'working)
       (setq xide--layout-active nil)
       (xide-ui--tick)
       (should-not xide-ui--timer)
       (xide-agent--set-status a 'waiting)
       (should-not xide-ui--timer)))))

;; A title bar is its window's tab line: with a header line Emacs 29 and
;; 30 lay the whole window out again whenever a title bar moves.
(ert-deftest xide-test-title-bars ()
  (xide-test--with-env
   (xide-test--with-layout
    (let ((mine (lambda (name) (let ((b (xide-panel-buffer name))) (and b (buffer-live-p b) b)))))
      (dolist (b (cons (xide-chat-buffer a) (mapcar mine '(agents git map models))))
        (with-current-buffer b
          (should tab-line-format)
          (should-not header-line-format)
          ;; it looks like a header line
          (should (equal (cdr (assq 'tab-line face-remapping-alist)) '(header-line)))
          (should (assq 'header-line face-remapping-alist))
          ;; the edge under it, in the window with the keyboard
          (should (equal (plist-member (cadr (assq 'mode-line-active face-remapping-alist)) :box)
                         '(:box nil)))
          (pcase-exhaustive tab-line-format
            (`(:eval ,form) (should (string-match-p "[^ ]" (eval form t)))))))
      ;; no scroll bar cuts off the right edge of a card
      (dolist (b (list (xide-chat-buffer a) (xide-chat-input-buffer a) (funcall mine 'agents)))
        (should (equal (list nil nil) (list (buffer-local-value 'vertical-scroll-bar b)
                                            (buffer-local-value 'horizontal-scroll-bar b)))))
      ;; none of XIDE's buffers gets the tabs of `global-tab-line-mode'
      (require 'tab-line)
      (dolist (b (list (xide-chat-buffer a) (xide-chat-input-buffer a) (funcall mine 'agents)))
        (with-current-buffer b
          (let ((title tab-line-format))
            (tab-line-mode--turn-on)
            (should (equal tab-line-format title)))))
      ;; a click folds the panel
      (let* ((w (get-buffer-window (funcall mine 'agents)))
             (title (with-current-buffer (funcall mine 'agents)
                      (xide-ui-panel-header 'agents "AGENTS" 'cyan)))
             (map (get-text-property (text-property-any 0 (length title) 'local-map xide-ui-header-map title)
                                     'local-map title)))
        (should (eq (lookup-key map [tab-line down-mouse-1]) #'ignore))
        (should-not (xide-panel-folded-p 'agents))
        (funcall (lookup-key map [tab-line mouse-1]) `(mouse-1 (,w tab-line (10 . 5) 0)))
        (should (xide-panel-folded-p 'agents))
        (funcall (lookup-key map [tab-line mouse-1]) `(mouse-1 (,w tab-line (10 . 5) 0)))
        (should-not (xide-panel-folded-p 'agents)))))))

;; The title bar of an agent at work is made once; then only its spinner
;; turns and its colors move.  (Emacs 31 does not let a string's character
;; be replaced by another that is not ASCII: the bar was blank there.)
(ert-deftest xide-test-title-bar-moves ()
  ;; in a wide window, and in one with room for the state's sign alone
  (pcase-dolist (`(,style ,cols) '((cockpit nil) (classic nil) (cockpit 44) (classic 24)))
    (xide-test--with-env
     (let* ((xide-style style) (xide-ui--frame 0)
            (a (xide-agent-create :name "名字" :root (xide-test--repo) :provider 'mockant :model "mock-a")))
       (xide-agent--set-status a 'working)
       (cl-letf (((symbol-function 'xide-ui-title-key) (lambda () 'the-same))
                 ((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
         (with-current-buffer (xide-chat-buffer a)
           (let ((first (copy-sequence (xide-chat--header))))
             (should (eq (equal cols 24) (not (string-search "RUNNING" first))))
             (dolist (frame '(1 2 11 12))
               (setq xide-ui--frame frame)
               (cl-letf (((symbol-function 'xide-chat--header-1) (lambda () (error "Made again"))))
                 (let ((now (xide-chat--header)))
                   (should (string-search (aref xide-ui--spinner (% frame 10)) now))
                   (should (string-search "名字" now))
                   (should (= (length now) (length first)))
                   ;; one character is another; its properties and the rest stay
                   (should (= 1 (seq-count #'identity (seq-mapn (lambda (x y) (/= x y)) now first))))
                   (should (equal-including-properties
                            (xide-test--still now) (xide-test--still first)))))))))))))

(defun xide-test--still (title)
  "TITLE without what moves in it: a spinner's character, pulsing colors."
  (let ((s (copy-sequence title)) (i 0))
    (while (< i (length s))
      (when (get-text-property i 'xide-spin s)
        (setq s (concat (substring s 0 i) (apply #'propertize "*" (text-properties-at i s))
                        (substring s (1+ i)))))
      (when (xide--face-animated-p (get-text-property i 'face s))
        (put-text-property i (1+ i) 'face 'moving s))
      (setq i (1+ i)))
    s))

;; The frames of the animation also draw what agents did since the last
;; one, all in one redisplay.  Other timers only do it when none comes.
(ert-deftest xide-test-frames-draw-it-all ()
  (xide-test--with-env
   (xide-test--with-layout
    (let ((orig (symbol-function 'xide-render-panel)) (drawn 0) (idle 10)
          (xide-ui-animate t) (xide-ui-frame-interval-away nil)
          (xide-chat-stream-delay 0.05) (xide-refresh-busy-interval 0.05)
          (due (lambda (timer since) (float-time (time-subtract (timer--time timer) since)))) now
          (chat (lambda () (with-current-buffer (xide-chat-buffer a) (buffer-string)))))
      (cl-letf (((symbol-function 'xide-render-panel)
                 (lambda (name) (when (eq name 'agents) (cl-incf drawn)) (funcall orig name)))
                ((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle))))
                ((symbol-function 'xide-ui--next) (symbol-function 'xide-ui--next)))
        (xide-agent--emit a 'user "go")
        (xide-agent--set-status a 'working)
        (xide--flush)
        (should (equal xide-clock xide-ui-frame-interval))
        ;; no frame comes by itself here: the clock is wound up by hand
        (cancel-timer xide-ui--timer)
        (fset 'xide-ui--next #'ignore)
        (setq now (current-time))
        (xide-agent--emit a 'text "streamed words\n")
        (should (> (funcall due xide-chat--stream-timer now) xide-clock))
        (should-not (string-match-p "streamed words" (funcall chat)))
        (xide-ui--tick)
        (should (string-match-p "streamed words" (funcall chat)))
        (should-not xide-chat--stream-timer)
        ;; the panels' turn is every other frame
        (dotimes (_ 2) (sleep-for 0.06) (xide--flush))
        (should-not xide--later-timer)
        (sleep-for 0.06)
        (setq drawn 0 now (current-time))
        (xide-agent--set-status a 'working "reading...")
        (should (> (funcall due xide--later-timer now) (* 2 xide-clock)))
        (xide-ui--tick)
        (xide-ui--tick)
        (should (= drawn 1))
        (should-not (or xide--later-timer xide--flush-timer))
        ;; you type: frames wait, the timers do not
        (setq idle 0.1)
        (let ((frame xide-ui--frame))
          (xide-agent--emit a 'text "while you type\n")
          (should (<= (funcall due xide-chat--stream-timer nil) 0.05))
          (xide-ui--tick)
          (should (= xide-ui--frame frame))
          (should-not (string-match-p "while you type" (funcall chat)))
          (should (xide-test--wait (lambda () (string-match-p "while you type" (funcall chat))) 2)))
        ;; you send something: nothing waits for a frame either
        (setq idle nil)
        (when xide--flush-timer (cancel-timer xide--flush-timer) (setq xide--flush-timer nil))
        (sleep-for 0.06)
        (xide-agent--set-status a 'working "sent")
        (should xide--flush-timer)
        ;; nor does news: it is done, it waits for you
        (xide--flush)
        (setq idle 10)
        (dolist (news '(waiting done))
          (xide-agent--set-status a news)
          (should xide--flush-timer)
          (xide--flush))
        (xide-ui--tick)
        (should-not xide-clock))))))

;; The computer's clock was set back by an hour: what was on its way would
;; have taken an hour longer, and nothing moved, in the chat either.
(ert-deftest xide-test-clock-set-back ()
  (xide-test--with-env
   (xide-test--with-layout
    (let* ((timers '(xide-chat--stream-timer xide--later-timer xide-ui--timer)) old
           (xide-ui-animate t) (xide-chat-stream-delay 0.05)
           (work (lambda (step)
                   (xide-agent--emit a 'text step)
                   (xide-agent--set-status a 'working step)
                   (mapcar #'symbol-value timers))))
      (unwind-protect
          (progn
            (xide-agent--emit a 'user "go")
            (xide-agent--set-status a 'working)
            (xide--flush)
            (dolist (var timers)
              (when (symbol-value var) (cancel-timer (symbol-value var)))
              (push (set var (run-with-timer 3600 nil #'ignore)) old))
            (let ((new (funcall work "reading...")))
              (dolist (timer new) (should (< (float-time (time-subtract (timer--time timer) nil)) 2)))
              (dolist (timer old) (should-not (memq timer timer-list)))
              ;; one that is on its way stays
              (should (equal (funcall work "writing...") new))))
        (xide-ui-stop))))))

;; Slower while you work in another program.
(ert-deftest xide-test-animation-away ()
  (let ((xide-ui-animate t) (xide-ui--timer nil) (xide-clock nil) (xide-ui--frame 0)
        (xide-ui-frame-interval 0.12) (xide-ui-frame-interval-away 0.5)
        (xide-ui-animate-hook nil) (xide-ui-busy-function #'always) (idle 60) (focus nil))
    (cl-letf (((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle))))
              ((symbol-function 'frame-focus-state) (lambda (&optional _) focus)))
      (unwind-protect
          (let ((rate (lambda () (xide-ui--tick) xide-clock)))
            (setq focus t)
            (xide-ui-start)
            (should (= (funcall rate) 0.12))
            (setq focus nil)
            (should (= (funcall rate) 0.5))
            ;; a terminal that cannot tell
            (setq focus 'unknown)
            (should (= (funcall rate) 0.12))
            ;; nobody said that Emacs has the keyboard, but you just used it
            (setq focus nil idle 2)
            (should (= (funcall rate) 0.12))
            (setq idle 60)
            (should (= (funcall rate) 0.5))
            (let ((xide-ui-frame-interval-away nil)) (should (= (funcall rate) 0.12))))
        (xide-ui-stop)))))

;; On a slow computer a frame may take longer than the interval.  Emacs then
;; did nothing but frames: a timer that repeats was always due.
(ert-deftest xide-test-slow-frames ()
  (let* ((xide-ui-animate t) (xide-ui--timer nil) (xide-clock nil) (xide-ui--frame 0) (took 0.06) (broken nil) end
         (xide-ui-frame-interval 0.02) (xide-ui-frame-interval-away nil) (xide-ui-busy-function #'always)
         (xide-ui-animate-hook (list (lambda ()
                                       (let ((from (float-time))) (while (< (setq end (float-time)) (+ from took))))
                                       (when broken (error "Broken")))))
         ;; from the end of the last frame: this computer may be busy
         (wait (lambda () (- (float-time (timer--time xide-ui--timer)) end)))
         (clocks (lambda () (seq-count (lambda (timer) (eq (timer--function timer) 'xide-ui--tick)) timer-list))))
    (unwind-protect
        (progn
          (xide-ui-start)
          (with-timeout (4 (ert-fail "Nothing but frames"))
            (while (< xide-ui--frame 3) (accept-process-output nil 0.01)))
          ;; a third of the time is theirs, at most
          (should (>= xide-clock 0.18))
          (should (>= (funcall wait) 0.1))
          ;; an error in one does not stop the clock
          (setq broken t took 0)
          (should-error (xide-ui--tick))
          (should (= xide-clock 0.02))
          (should (= (funcall clocks) 1))
          ;; the computer slept while one was drawn, or its clock was set back
          (dolist (seconds '(36000 -36000))
            (xide-ui--next seconds)
            (should (< (abs (funcall wait)) 3))
            (should (= (funcall clocks) 1)))
          ;; you leave XIDE while one is drawn, and come back
          (setq xide-ui-animate-hook '(xide-ui-stop))
          (xide-ui--tick)
          (should (= (funcall clocks) 0))
          (xide-ui-start)
          (setq xide-ui-animate-hook '(xide-ui-stop xide-ui-start))
          (xide-ui--tick)
          (should (= (funcall clocks) 1)))
      (xide-ui-stop))))

;; While the cockpit is on, other buffers open floating; XIDE's own
;; buffers, internal ones and completion lists do not; leaving restores.
(ert-deftest xide-test-other-buffers-float ()
  (let ((display-buffer-alist '(("x" display-buffer-same-window)))
        (switch-to-buffer-obey-display-actions nil)
        (xide-float--saved-obey nil)
        (xide--layout-active t)
        (xide-float-other-buffers t))
    (cl-letf (((symbol-function 'xide-float-available-p) (lambda () t))
              ((symbol-function 'xide-float--cockpit-frame-p) (lambda (_) t)))
      (xide-float-other-start)
      (xide-float-other-start)                ; twice: one entry, value kept
      (should (equal (car display-buffer-alist) xide-float--alist-entry))
      (should (= (length display-buffer-alist) 2))
      (should switch-to-buffer-obey-display-actions)
      (let ((file (get-buffer-create "notes.txt"))
            (mine (get-buffer-create "*xide: alpha*"))
            (internal (get-buffer-create " *which-key*"))
            (comp (get-buffer-create "*Completions*")))
        (unwind-protect
            (progn
              (should (xide-float--other-buffer-p file nil))
              (should (xide-float--other-buffer-p "notes.txt" '(nil)))
              (should-not (xide-float--other-buffer-p mine nil))
              (should-not (xide-float--other-buffer-p internal nil))
              (should-not (xide-float--other-buffer-p comp nil))
              ;; a side window asked for by name stays a side window
              (should-not (xide-float--other-buffer-p
                           file '(display-buffer-in-side-window (side . bottom))))
              ;; and C-x 5 f and C-x t f are for another frame and a tab
              (should-not (xide-float--other-buffer-p file display-buffer--other-frame-action))
              (should-not (xide-float--other-buffer-p file '((display-buffer-in-tab) (inhibit-same-window))))
              (should-not (xide-float--other-buffer-p file '(display-buffer-in-new-tab)))
              (should (xide-float--other-buffer-p file '(display-buffer-same-window)))
              (should (xide-float--other-buffer-p file t))
              (let ((xide-float-other-buffers nil))
                (should-not (xide-float--other-buffer-p file nil)))
              (let ((xide--layout-active nil))
                (should-not (xide-float--other-buffer-p file nil))))
          (mapc #'kill-buffer (list file mine internal comp))))
      (xide-float-other-stop)
      (should (equal display-buffer-alist '(("x" display-buffer-same-window))))
      (should-not switch-to-buffer-obey-display-actions))))

;; C-RET sends from the input box, like C-c C-c; RET stays a newline.
(ert-deftest xide-test-ctrl-return-sends ()
  (with-temp-buffer
    (xide-chat-input-mode)
    (should (eq (key-binding (kbd "C-<return>")) #'xide-chat-send))
    (should (eq (key-binding (kbd "C-c C-c")) #'xide-chat-send))
    (should-not (eq (key-binding (kbd "RET")) #'xide-chat-send))))

;; half screen -> full screen: the input box is drawn again for the new width
(ert-deftest xide-test-composer-follows-resize ()
  (xide-test--with-env
   (should (memq #'xide-chat--on-resize
                 (progn (xide--setup) (default-value 'window-size-change-functions))))
   (let ((buf (generate-new-buffer "*xide-test-input*"))
         (asked 0))
     (unwind-protect
         (cl-letf (((symbol-function 'xide-chat--composer-soon)
                    (lambda () (setq asked (1+ asked)))))
           (with-current-buffer buf (xide-chat-input-mode))
           (save-window-excursion
             (set-window-buffer (selected-window) buf)
             (xide-chat--on-resize (selected-frame))
             (should (= asked 1))
             ;; same width again: nothing to redraw
             (xide-chat--on-resize (selected-frame))
             (should (= asked 1))
             ;; another width, or height
             (with-current-buffer buf
               (let ((here (cdr (assq (selected-window) xide-chat--box-room))))
                 ;; or the same in a window that it was not drawn for
                 (dolist (drawn (list (cons (selected-window) (cons 1 (cdr here)))
                                      (cons (selected-window) (cons (car here) 1)) (cons 'another here)))
                   (setq xide-chat--box-room (list drawn) asked 0)
                   (xide-chat--on-resize (selected-frame))
                   (should (= asked 1)))))))
       (kill-buffer buf)))))

;; Choosing a buffer with helm, vertico/consult or ivy over the cockpit:
;; previews float but leave the keyboard at the prompt; helm uses its own
;; popup frame instead of deleting the cockpit's windows.
(ert-deftest xide-test-float-while-choosing ()
  (let ((xide--layout-active t)
        (xide-float-other-buffers t)
        (mine (get-buffer-create "*xide: alpha*"))
        (helm (get-buffer-create "*helm mini*"))
        (mini nil))
    (unwind-protect
        (cl-letf (((symbol-function 'xide-float-available-p) (lambda () t))
                  ((symbol-function 'xide-float--cockpit-frame-p) (lambda (_) t))
                  ((symbol-function 'active-minibuffer-window) (lambda () mini)))
          ;; helm's list never goes into the viewer
          (should-not (xide-float--other-buffer-p helm nil))
          (should-not (xide-float--other-buffer-p mine nil))
          ;; while choosing, a preview of XIDE's own buffers floats too
          (setq mini (minibuffer-window))
          (should (xide-float--other-buffer-p mine nil))
          ;; ...and does not take the keyboard from the prompt
          (let* ((focused nil)
                 (orig (lambda (f &rest _) (setq focused f)))
                 (xide-float--frame (selected-frame)))
            (cl-letf (((symbol-function 'window-frame) (lambda (&optional _) 'elsewhere)))
              (xide-float--keep-focus orig (selected-frame))
              (should-not focused)
              (setq mini nil)
              (xide-float--keep-focus orig (selected-frame))
              (should (eq focused (selected-frame))))))
      (kill-buffer mine) (kill-buffer helm)))
  ;; helm over the cockpit pops up in a frame of its own
  (let ((xide--layout-active t) (xide-float-other-buffers t) (used nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'xide-float--cockpit-frame-p) (lambda (_) t))
              ((symbol-function 'helm-display-buffer-in-own-frame)
               (lambda (&rest _) (setq used 'own))))
      (xide-float--helm-display (lambda (&rest _) (setq used 'default)) "*helm*")
      (should (eq used 'own))
      (let ((xide--layout-active nil))
        (xide-float--helm-display (lambda (&rest _) (setq used 'default)) "*helm*")
        (should (eq used 'default))))))

;; C-c q with the viewer open closes only the viewer: quitting the selected
;; window instead put the viewer's buffer into the console's window.
(ert-deftest xide-test-float-close-only-viewer ()
  (let ((quit nil) (hidden nil) (xide-float--return nil))
    (cl-letf (((symbol-function 'quit-window) (lambda (&rest _) (setq quit t)))
              ((symbol-function 'xide-float--hide) (lambda () (setq hidden t)))
              ((symbol-function 'frame-parent) (lambda (&rest _) nil)))
      (cl-letf (((symbol-function 'xide-float-live-p) (lambda () t)))
        (xide-float-close)
        (should hidden)
        (should-not quit))
      ;; no viewer (shown in the main window instead): quit that window
      (setq hidden nil)
      (cl-letf (((symbol-function 'xide-float-live-p) (lambda () nil)))
        (xide-float-close)
        (should quit)
        (should-not hidden))))
  ;; C-x 0 anywhere but the viewer deletes the window as usual
  (let ((xide-float--frame nil) (deleted nil))
    (xide-float--delete-window (lambda (&optional w) (setq deleted (or w t))))
    (should deleted)))

;; What a command only shows (help, the output of M-!) closed at once where
;; the command had read something in the minibuffer before.
(ert-deftest xide-test-float-shown-stays ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((input (selected-window)) (other (split-window))
           (frame (selected-frame)) (selected frame) (mini nil) (open t) redirected (typing nil) keyboard
           (xide-float--frame 'viewer) (xide-float--below input) (xide-float-close-on-leave t)
           (emulation-mode-map-alists emulation-mode-map-alists) (display-buffer-alist display-buffer-alist)
           (switch-to-buffer-obey-display-actions nil) (xide-float--saved-obey nil)
           (keys (lambda () (list (key-binding (kbd "C-c q")) (key-binding (kbd "C-x 1"))
                                  (command-remapping 'other-window) (command-remapping 'scroll-other-window)))))
      (cl-letf (((symbol-function 'xide-float-live-p) (lambda () open))
                ((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'frame-live-p) (lambda (f) (and f t)))
                ((symbol-function 'selected-frame) (lambda () selected))
                ((symbol-function 'frame-parent) (lambda (&optional f) (and (eq f 'viewer) frame)))
                ((symbol-function 'frame-parameter) #'ignore)
                ((symbol-function 'frame-focus) (lambda (&optional _) frame))
                ((symbol-function 'active-minibuffer-window) (lambda () mini))
                ((symbol-function 'redirect-frame-focus) (lambda (f to) (push (list f to) redirected)))
                ((symbol-function 'frame-focus-state) (lambda (&optional _) typing))
                ((symbol-function 'select-frame-set-input-focus) (lambda (f &rest _) (push f keyboard)))
                ((symbol-function 'xide-float--hide) (lambda () (setq open nil))))
        (with-temp-buffer
          (should-not (memq 'xide-float-close (funcall keys)))
          (xide-float-other-start)
          ;; the keys of where you type act on it
          (should (equal (funcall keys) '(xide-float-close xide-float-close xide-float-enter xide-float-scroll)))
          ;; (not those of another frame)
          (setq selected 'second)
          (should (equal (funcall keys) '(nil delete-other-windows nil nil)))
          (setq selected frame)
          ;; back from the minibuffer, in the same window
          (xide-float--on-select)
          (should open)
          ;; in another one
          (select-window other)
          (setq mini t)
          (xide-float--on-select)
          (should open)
          (setq mini nil)
          (xide-float--on-select)
          (should-not open)
          (should-not (memq 'xide-float-close (funcall keys)))
          ;; chosen: the keys typed at it are its own, but for its own two
          ;; (M-x shell sets its mode after showing the buffer, which turns
          ;; `xide-float-mode' off), and going back closes it
          (select-window input)
          (setq open t selected 'viewer)
          (xide-float--on-select)
          (should (equal redirected '((viewer nil))))
          (should-not keyboard)
          (should (equal (funcall keys) '(xide-float-close delete-other-windows nil nil)))
          ;; chosen by a command that left the keyboard below (`info'): it follows
          (setq typing t)
          (xide-float--on-select)
          (should (equal keyboard '(viewer)))
          (setq selected frame)
          (xide-float--on-select)
          (should-not open)
          ;; XIDE is off
          (setq open t)
          (xide-float-other-stop)
          (should-not (memq 'xide-float-close (funcall keys))))))))

;; Each key goes back to the frame that it was typed at.  What you typed on
;; while a file was opening landed in the agent's input box, and in a terminal
;; the file was gone again.  And where a tap on a link was over, and the viewer
;; open, before the window manager was done with the press, the frame below
;; came up once more and closed it.
(ert-deftest xide-test-float-keys-typed-early ()
  (should (eq (lookup-key global-map [switch-frame]) 'handle-switch-frame))
  (let ((xide-float--frame 'viewer) (emulation-mode-map-alists '(xide-float--shown-maps))
        (selected 'viewer) (graphic t) (open t) (said nil))
    (cl-letf (((symbol-function 'xide-float-live-p) (lambda () open))
              ((symbol-function 'display-graphic-p) (lambda (&optional _) graphic))
              ((symbol-function 'selected-frame) (lambda () selected))
              ((symbol-function 'xide-float--parent) (lambda (&optional f) (if (eq f 'other) f 'cockpit)))
              ((symbol-function 'handle-switch-frame) (lambda (event) (interactive "e") (push (cadr event) said)))
              ((symbol-function 'select-frame-set-input-focus) (lambda (f &rest _) (push f said))))
      (let ((goes (lambda (to seconds)
                    (setq xide-float--shown (- (float-time) seconds) said nil)
                    (funcall (or (command-remapping 'handle-switch-frame) 'handle-switch-frame)
                             (list 'switch-frame to))
                    said)))
        (should (equal (funcall goes 'cockpit 0.1) '(viewer)))
        ;; you went there; or the clock was set back
        (should (equal (funcall goes 'cockpit 0.7) '(cockpit)))
        (should (equal (funcall goes 'cockpit -60) '(cockpit)))
        (should (equal (funcall goes 'other 0.1) '(other)))
        (setq selected 'cockpit)
        (should (equal (funcall goes 'viewer 0.1) '(viewer)))
        ;; in a terminal nobody types at a frame that it does not show
        (setq selected 'viewer graphic nil)
        (should (equal (funcall goes 'cockpit 7) nil))
        (should (equal (funcall goes 'other 0.1) '(other)))
        (setq open nil)
        (should (equal (funcall goes 'cockpit 0.1) '(cockpit)))))))

;; An event that was on its way (a click, the frame that comes up) chose the
;; viewer after it had closed: what you typed went to a frame nobody sees.
(ert-deftest xide-test-float-closed-but-chosen ()
  (save-window-excursion
    (let ((xide-float--frame 'viewer) (mini nil) (keyboard nil) (to nil))
      (cl-letf (((symbol-function 'xide-float-live-p) #'ignore)
                ((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'frame-live-p) #'always)
                ((symbol-function 'selected-frame) (lambda () 'viewer))
                ((symbol-function 'frame-parent) (lambda (&optional _) 'cockpit))
                ((symbol-function 'active-minibuffer-window) (lambda () mini))
                ((symbol-function 'select-window) (lambda (w &rest _) (setq to w)))
                ((symbol-function 'select-frame-set-input-focus) (lambda (f &rest _) (push f keyboard))))
        (xide-float--on-select)
        (should (equal (list keyboard to) '((cockpit) nil)))
        ;; back to what a command asks you
        (setq mini 'prompt)
        (xide-float--on-select)
        (should (equal (list keyboard to) '((cockpit cockpit) prompt))))
      ;; and C-x 5 1 in it keeps XIDE's frame (up to Emacs 30 it never ended)
      (should (advice-member-p #'xide-float--only-frame 'delete-other-frames))
      (cl-letf (((symbol-function 'frame-live-p) #'always)
                ((symbol-function 'frame-parent) (lambda (&optional _) 'cockpit))
                ((symbol-function 'selected-frame) (lambda () to)))
        (setq to 'viewer)
        (should (equal (mapcar #'xide-float--only-frame '((nil t) () (other nil)))
                       '((cockpit t) (cockpit) (other nil))))
        (setq to 'other)
        (should (equal (xide-float--only-frame '(nil t)) '(nil t)))))))

;; What is opened from within the viewer goes back to what it was opened
;; from: C-x k showed some other buffer there, one of XIDE's own say, and q
;; in the diff of a file closed the file too.
(ert-deftest xide-test-float-goes-back ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((win (selected-window)) (xide-float--frame (selected-frame)) (parent 'panels) (selected 'panels)
           (open nil) (mini nil) (size nil) (xide-float--return nil) (xide-float--below nil)
           (names '("file" "help" "*xide-diff: x*" "other"))
           (shown (lambda () (and open (buffer-name (window-buffer win)))))
           (show (lambda (name) (xide-float-show (get-buffer name)) (setq selected xide-float--frame) (funcall shown))))
      (mapc #'get-buffer-create names)
      (unwind-protect
          (cl-letf (((symbol-function 'xide-float-available-p) (lambda () t))
                    ((symbol-function 'xide-float-live-p) (lambda () open))
                    ((symbol-function 'display-graphic-p) #'always)
                    ((symbol-function 'xide-float--parent) (lambda (&optional _) parent))
                    ((symbol-function 'frame-parent) (lambda (&optional _) parent))
                    ((symbol-function 'frame-live-p) (lambda (_) t))
                    ((symbol-function 'selected-frame) (lambda () selected))
                    ((symbol-function 'active-minibuffer-window) (lambda () mini))
                    ((symbol-function 'xide-float--place) (lambda (&rest _) (setq size xide-float-size)))
                    ((symbol-function 'redirect-frame-focus) #'ignore)
                    ((symbol-function 'select-frame-set-input-focus) (lambda (f &rest _) (setq selected f)))
                    ((symbol-function 'make-frame-visible) (lambda (&rest _) (setq open t)))
                    ((symbol-function 'make-frame-invisible) (lambda (&rest _) (setq open nil))))
            (set-frame-parameter nil 'buffer-predicate #'xide-float--other-p)
            ;; a file, and help from there: q goes back to the file, C-x k then closes
            (let ((xide-float-size '(0.5 . 0.4))) (should (equal (funcall show "file") "file")))
            (should-not (xide-float--back-p win))
            (should (equal (funcall show "help") "help"))
            (should (equal size xide-float-size))
            (should (xide-float--back-p win))
            (quit-window)
            (should (equal (funcall shown) "file"))
            (should (equal size '(0.5 . 0.4)))
            (should (buffer-live-p (get-buffer "help")))
            (kill-buffer "file")
            (should-not open)
            (should (eq selected 'panels))
            (should-not (buffer-local-value 'xide-float-mode (get-buffer "help")))
            ;; from a diff to a file and back, by C-x <left> and by C-x k
            (get-buffer-create "file")
            (funcall show "*xide-diff: x*")
            (funcall show "file")
            (xide-float-back)
            (should (equal (funcall shown) "*xide-diff: x*"))
            (should-not (xide-float--back-p win))
            ;; (one you came back from is not one to go back to)
            (funcall show "help")
            (funcall show "other")
            (xide-float-back)
            (quit-window)
            (should (equal (funcall shown) "*xide-diff: x*"))
            (funcall show "file")
            (kill-buffer "file")
            (should (equal (funcall shown) "*xide-diff: x*"))
            ;; C-c q closes it all at once: hidden, it shows nothing (a
            ;; terminal kept its size to it), and its buffers are plain ones
            (funcall show "other")
            (xide-float-close)
            (should-not open)
            (should-not (member (buffer-name (window-buffer win)) names))
            (dolist (b (delq nil (mapcar #'get-buffer names)))
              (should-not (buffer-local-value 'xide-float-mode b)))
            ;; another time begins anew
            (dolist (offered '(t nil))
              (setq mini offered)
              (funcall show "help")
              (setq mini nil)
              (should-not (xide-float--back-p win))
              (xide-float-close))
            (funcall show "help")
            ;; so does one opened from the panels while it is open...
            (setq selected 'panels)
            (funcall show "other")
            (should-not (xide-float--back-p win))
            ;; ...and what you are only offered in the minibuffer leaves no trace
            (funcall show "*xide-diff: x*")
            (setq mini t selected 'panels)
            (funcall show "help")
            (setq mini nil)
            (should (equal (mapcar #'car (window-prev-buffers win)) (list (get-buffer "other"))))
            (quit-window)
            (should (equal (funcall shown) "other"))
            ;; a shell that ends while you are elsewhere takes nothing but the viewer
            (setq selected 'panels)
            (cl-letf (((symbol-function 'select-frame-set-input-focus) (lambda (&rest _) (error "Took the keyboard"))))
              (kill-buffer "other"))
            (should-not open))
        (set-frame-parameter nil 'buffer-predicate nil)
        (dolist (b (mapcar #'get-buffer names)) (when b (kill-buffer b)))))))

;; The HUD, the fleet and the console (with its input box) stay open while
;; XIDE is on: C-x 0, q, C-x k and C-x <left> leave them alone.
(ert-deftest xide-test-pinned-panels ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((xide--layout-active t)
           (chat (selected-window))
           (box (split-window chat nil 'below))
           (other (split-window box nil 'below))
           (buf (get-buffer-create "*xide-test-pinned*")))
      (unwind-protect
          (progn
            (set-window-buffer chat buf)
            (set-window-parameter chat 'xide-panel 'chat)
            (set-window-parameter box 'xide-dock-of chat)
            (should (xide--pinned-window-p chat))
            (should (xide--pinned-window-p box))
            (should-not (xide--pinned-window-p other))
            (delete-window chat)
            (should (window-live-p chat))
            (delete-window box)
            (should (window-live-p box))
            (quit-window nil chat)
            (should (eq (window-buffer chat) buf))
            (switch-to-prev-buffer chat)
            (should (eq (window-buffer chat) buf))
            (let ((this-command 'kill-buffer))
              (should-not (with-current-buffer buf (xide--pinned-kill-query))))
            (let ((this-command 'xide-remove-agent))
              (should (with-current-buffer buf (xide--pinned-kill-query))))
            ;; any other window goes as usual
            (delete-window other)
            (should-not (window-live-p other))
            ;; a new tab has its own windows
            (should (string-match-p "stays open" (or (delete-window chat) "")))
            (let ((tab-bar-show nil))
              (select-window chat)
              (tab-bar-new-tab)
              (should (= (length (window-list)) 1))
              (should (eq (current-buffer) buf))
              (tab-bar-close-tab)
              (should (window-live-p box)))
            ;; XIDE itself may rearrange; after leaving, nothing is pinned
            (let ((xide--unpinned t)) (should-not (xide--pinned-window-p chat)))
            (let ((xide--layout-active nil))
              (should-not (xide--pinned-window-p chat))
              (delete-window box)
              (should-not (window-live-p box))))
        (kill-buffer buf)))))

;;;; The project's check

(defmacro xide-test--with-check (command &rest body)
  "BODY as in `xide-test--with-undo', in a project that COMMAND checks.
\(over) waits until nothing is checked any more, and returns how that
ended; (told) is what A has been told, the last one first, and (notes)
what its chat says of checks.  (reports TEXT) makes that the stand-in's
answer to a check that failed."
  (declare (indent 1))
  `(xide-test--with-undo
    (let* ((xide-checks nil) (notes nil) (told nil) (calls nil) (xide-project (xide-dir repo))
           (xide-notify-function (lambda (agent text) (push (cons (xide-agent-name agent) text) calls)))
           (xide-agent-event-functions
            (append xide-agent-event-functions
                    (list (lambda (agent event &rest args)
                            (when (and (eq event 'info) (string-match-p "\\`[✔✗]\\|\\`Check\\|\\`Pipeline" (car args)))
                              (push (cons (xide-agent-name agent)
                                          ;; (the seconds are not what these tests are about)
                                          (replace-regexp-in-string " · [0-9]+s" " · 0s" (string-replace "\u00a0" " " (substring-no-properties (car args)))))
                                    notes))))))
           (process-environment (cons (concat "XIDE_MOCK_REPORT=" hold ".report") process-environment)))
      (setenv "XIDE_MOCK_REPORT" nil)
      (when ,command (xide-project-put xide-project :check ,command))
      (cl-flet* ((status (&optional agent) (plist-get (xide-agent-pipeline (or agent a)) :status))
                 (over (&optional agent)
                   (until (lambda () (not (or xide-checks (xide-pipeline-running-p (or agent a)) (xide-undo--open (or agent a))
                                              (memq (xide-agent-status (or agent a)) '(working waiting))))))
                   (status agent))
                 (told () (reverse (xide-subagent--user-texts a)))
                 (notes (&optional name) (mapcar #'cdr (if name (seq-filter (lambda (n) (equal (car n) name)) notes) notes)))
                 (reports (text) (setenv "XIDE_MOCK_REPORT" text)))
        (ignore calls #'over #'told #'notes #'reports #'status)
        ,@body))))

(ert-deftest xide-test-check-runs-by-itself ()
  "After a turn that changed files; what fails goes to the agent, and runs again."
  (xide-test--with-check "echo ran >> \"$LOG\"; grep 'return 2' hello.py || { echo 'FAILED answer'; exit 3; }"
    (let* ((ran (concat hold ".ran")) (runs (lambda () (if (file-exists-p ran) (length (split-string (sh (concat "cat " ran)))) 0))))
      (setenv "LOG" ran)
      ;; it only talks, only looks, or runs what changes nothing
      (dolist (text '("chat: hi" "sh:true" "sh:cat hello.py"))
        (xide-agent-send a text)
        (until (lambda () (and (eq (xide-agent-status a) 'done) (not (xide-undo--open a)))))
        (sit-for 0.05)
        (should-not (xide-pipeline-running-p a)))
      (should (= (funcall runs) 0))
      ;; a command changes something: the agent has to do more, and does
      (turn a "echo x > x")
      (should (equal (xide-agent-pipeline a) (xide-agent-pipeline a)))
      (should (eq (over) 'done))
      (should (= (funcall runs) 2))
      (should (equal (sh "grep return hello.py") "    return 2\n"))
      (should (string-match-p (concat "\\`Report from your project's check: `echo ran .*` failed (exit code 3, after [0-9]s)\\.  XIDE ran it on your changes\\."
                                      "  Its output:\n\n```\nFAILED answer\n```\n\nFix what your changes broke")
                              (car (told))))
      (should (= (length (told)) 5))
      (pcase (notes)
        (`(,good ,bad) (should (string-match-p "\\`✔ echo ran .* · 0s\\'" good))
         (should (string-match-p "\\`✗ echo ran .* · exit code 3 · 0s · output\\'" bad)))
        (other (ert-fail other)))
      (should-not calls)
      (should (string-search "Report from your project's check" (xide-test--shown a)))
      ;; an edit is a change, too, and nothing else is in the way
      (turn a "echo y > y")
      (should (eq (over) 'done))
      (should (= (funcall runs) 3))
      (should (= (length (told)) 6))
      ;; the agent knows
      (should (string-search "XIDE itself runs `echo ran" (nth 1 (member "--append-system-prompt" (car (last (xide-test--claude-runs log)))))))
      ;; what it does not see of itself is not in the way of `xide-undo'
      (should (equal (plist-get (undo a) :done) '("y")))
      ;; not for this one any more
      (xide-set-auto-pipeline a nil)
      (turn a "echo z > z")
      (should-not (xide-pipeline-running-p a))
      (should (= (funcall runs) 3))
      (should-not (xide-check-prompt a))
      (xide-set-auto-pipeline a '(check))
      (turn a "echo zz > z")
      (should (eq (over) 'done))
      (should (= (funcall runs) 4)))))

(ert-deftest xide-test-check-gives-up ()
  "An agent that cannot mend it is not asked for ever; one that says why is not asked again."
  (xide-test--with-check "echo no; exit 1"
    (reports "sh:echo more >> x")
    (turn a "echo x > x")
    (should (eq (over) 'failed))
    (should (= (length (told)) (1+ xide-pipeline-max-fixes)))
    (should (= (length (notes)) (+ 2 xide-pipeline-max-fixes)))
    (should (equal (car (notes)) "Check failed: CHECK still failing after 2 fix rounds"))
    (should (equal calls '(("one" . "check failed: CHECK still failing after 2 fix rounds"))))
    ;; the next turn is a new chance
    (setq calls nil notes nil)
    (reports "chat: that failed before, too")
    (turn a "echo y > y")
    (should (eq (over) 'failed))
    (should (equal (notes) '("Check failed: one has changed nothing" "✗ echo no; exit 1 · exit code 1 · 0s · output")))
    (should (= (length (told)) (+ 3 xide-pipeline-max-fixes)))
    (should (= (length calls) 1))
    ;; what is the matter with the check itself is not the agent's business
    (setq calls nil notes nil)
    (xide-project-put xide-project :check "no-such-program --all")
    (turn a "echo z > z")
    (should (eq (over) 'failed))
    (should (= (length (told)) (+ 4 xide-pipeline-max-fixes)))
    (should (equal (notes) '("Check failed: the check could not run: a command was not found (exit code 127)"
                             "✗ no-such-program --all · could not run: a command was not found (exit code 127) · output")))
    (should (= (length calls) 1))))

(ert-deftest xide-test-check-by-hand ()
  "You say what checks the project once; what you find with it goes to the agent if you say so."
  (xide-test--with-check nil
    (let* ((asked nil) (answer "grep 'return 2' hello.py") (said nil) (file (expand-file-name "project.eld" (xide-project-dir repo)))
           (xide--active-agent a))
      (xide-project-put repo :opened 7.5)
      (sh "printf 'all:\\n\\ttrue\\ntest: all\\n' > Makefile")
      (cl-letf (((symbol-function 'read-string) (lambda (prompt &optional initial &rest _) (push (list prompt initial) asked) answer))
                ((symbol-function 'message) (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
        (turn a "echo x > x")
        (should-not (xide-pipeline-running-p a))
        (call-interactively #'xide-check)
        (should (string-match-p "\\`Command that checks .*, in the agent's folder" (caar asked)))
        (should (equal (nth 1 (car asked)) "make test"))
        (should (string-match-p "\\`one: grep .* - and from now on after each turn that changes files in " (car said)))
        (should (eq (over) 'failed))
        (should (equal (plist-get (xide-read-sexp file) :check) answer))
        (should (equal (plist-get (xide-read-sexp file) :opened) 7.5))
        (should (equal (notes) '("✗ grep 'return 2' hello.py · exit code 1 · 0s · output · send to one")))
        (should (string-match-p "\\`one: ✗ grep 'return 2' hello.py · exit code 1 · [0-9]s\\'" (car said)))
        (should (= (length (told)) 1))
        (should-not calls)
        ;; its links
        (let ((how (plist-get (xide-agent-pipeline a) :check)))
          (should-error (xide-check-send a (plist-put (copy-sequence how) :since 1)) :type 'user-error)
          (xide-check-send a how)
          (should (eq (over) 'done))
          (should (string-search "It printed nothing." (car (told))))
          (should-error (xide-check-send a how) :type 'user-error))
        (should (equal (sh "grep return hello.py") "    return 2\n"))
        ;; again, without a question; while it is at work, after that
        (setq asked nil)
        (begin a "echo y > y")
        (call-interactively #'xide-check)
        (should (string-match-p "\\`one: grep .*, once its turn is over\\'" (car said)))
        (should (equal (xide-pipeline-check-state a) '(pending . "after this turn")))
        (should-error (xide-check a) :type 'user-error)
        (end a)
        (should (eq (over) 'done))
        (should-not asked)
        ;; another command, or none
        (setq answer "true")
        (xide-check a t)
        (should (equal (nth 1 (car asked)) "grep 'return 2' hello.py"))
        (should (eq (over) 'done))
        (setq answer "")
        (xide-check a t)
        (should (string-match-p "is not checked any more" (car said)))
        (should-not (xide-check-command a))
        (should-not (xide-pipeline-auto a))
        (should-error (xide-check a) :type 'user-error)
        (turn a "echo z > z")
        (should-not (xide-pipeline-running-p a))))))

(ert-deftest xide-test-check-holds-still ()
  "No check while an agent is at work in the same folder; one that is disturbed begins anew."
  ;; (without the trap, a shell goes on when the `sleep' has just ended)
  (xide-test--with-check "trap 'exit 1' INT; echo ran >> \"$LOG\"; echo junk > junk; while [ -e \"$LOG.hold\" ]; do sleep 0.02; done; cat by-*"
    (let* ((ran (concat hold ".ran")) (runs (lambda () (if (file-exists-p ran) (length (split-string (sh (concat "cat " ran)))) 0)))
           (b (funcall new "two")))
      (setenv "LOG" ran)
      (write-region "" nil ran nil 'quiet)
      (begin b "echo b > by-b")
      (xide-agent-send a "write:by-a")
      (until (lambda () (eq (xide-agent-status a) 'done)))
      (until (lambda () xide-checks))
      (sit-for 0.2)
      (should (= (funcall runs) 0))
      (should (equal (xide-pipeline-check-state a) '(pending . "waits for its turn")))
      (should (string-search "waits for its turn" (xide-test--shown a)))
      (write-region "" nil (concat ran ".hold") nil 'quiet)
      ;; the other one is through: now one check after the other
      (end b)
      (until (lambda () (= (funcall runs) 1)))
      (until (lambda () (= (length xide-checks) 2)))
      (should (= (seq-count (lambda (c) (plist-get c :process)) xide-checks) 1))
      (should (eq (car (xide-pipeline-check-state a)) 'running))
      (should (eq (car (xide-pipeline-check-state b)) 'pending))
      ;; what the check has made is nobody's work
      (should (equal (mapcar #'car (plist-get (car (xide-agent-turns b)) :own)) nil))
      (should-not (string-search "junk" (sh (format "git diff-tree -r --name-only %s %s" (plist-get (car (xide-agent-turns b)) :before)
                                                    (plist-get (car (xide-agent-turns b)) :after)))))
      ;; it reads: that is not in the way.  It writes: once more, when it is over
      (xide-agent-send b "chat: hm")
      (until (lambda () (and (eq (xide-agent-status b) 'done) (not (xide-undo--open b)))))
      (should (= (funcall runs) 1))
      (xide-agent-send b "sh:echo bb >> by-b; sleep 0.3")
      (until (lambda () (not (plist-get (car xide-checks) :process))))
      (should (eq (xide-agent-status b) 'working))
      (should (= (funcall runs) 1))
      (delete-file (concat ran ".hold"))
      (should (eq (over a) 'done))
      (should (eq (over b) 'done))
      (should (= (funcall runs) 3))
      (should (string-search "b\nbb" (with-temp-buffer (insert-file-contents (xide-check-log a)) (buffer-string))))
      (should-not (memq #'xide-check--on-event xide-agent-event-functions))
      (should-not xide-check--timer))))

(ert-deftest xide-test-check-stops ()
  "You stop it, or it takes too long or prints too much: nothing of it goes on."
  (xide-test--with-check "sleep 97 & echo $! > \"$LOG\"; echo begun; sleep 98"
    (let* ((pid (concat hold ".pid"))
           (begun (lambda () (until (lambda () (and (file-exists-p pid) (string-match-p "[0-9]" (sh (concat "cat " pid))))))))
           (alive (lambda ()
                    (let ((its (process-attributes (string-to-number (sh (concat "cat " pid))))))
                      (and its (not (equal (alist-get 'state its) "Z"))))))
           (gone (lambda () (until (lambda () (not (funcall alive)))))))
      (setenv "LOG" pid)
      (turn a "echo x > x")
      (funcall begun)
      (should (funcall alive))
      (should (string-match-p "sleep 97 .*" (or (xide-chat--transient-label a) "")))
      ;; Emacs has nothing to do with it
      (let ((cpu (lambda () (float-time (get-internal-run-time)))))
        (should (< (- (- (funcall cpu) (progn (sleep-for 0.5) (funcall cpu)))) 0.2)))
      (xide-stop a)
      (should (eq (status) 'cancelled))
      (should (equal (car (notes)) "Check stopped: cancelled by you"))
      (should-not (xide-chat--transient-label a))
      (funcall gone)
      (until (lambda () (null xide-checks)))
      ;; what it is about is taken back: no question, and it stops
      (delete-file pid)
      (turn a "echo y > y")
      (funcall begun)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (ert-fail p))))
        (should (equal (plist-get (undo a) :done) '("y"))))
      (should (eq (status) 'cancelled))
      (funcall gone)
      ;; too long
      (delete-file pid)
      (reports "chat: so it is")
      (let ((xide-check-timeout 5))
        (turn a "echo z > z")
        (funcall begun)
        (xide-check--tick)
        (should (eq (over) 'failed)))
      (funcall gone)
      (should (equal (cadr (notes)) "✗ sleep 97 & echo $! > \"$LOG\"; echo begun; sleep 98 · stopped after 5s · output"))
      (should (string-search "failed (stopped after 5s)" (car (told))))
      ;; too much
      (delete-file pid)
      (let ((xide-check--max-log 3))
        (turn a "echo zz > z")
        (funcall begun)
        (until (lambda () (> (file-attribute-size (file-attributes (xide-check-log a))) 3)))
        (xide-check--tick)
        (should (eq (over) 'failed)))
      (funcall gone)
      (should (string-search "stopped at 0 MB of output" (cadr (notes))))
      ;; its agent goes
      (delete-file pid)
      (turn a "echo w > w")
      (funcall begun)
      (let ((log (xide-check-log a)))
        (should (file-exists-p log))
        (should (equal (file-modes log) #o600))
        (xide-agent-destroy a)
        (should-not (file-exists-p log)))
      (funcall gone)
      (until (lambda () (null xide-checks))))))

(ert-deftest xide-test-check-stops-what-it-started ()
  "`timeout' puts what it runs into a process group of its own: that ends, too."
  (skip-unless (executable-find "timeout"))
  (let* ((test "sh -c 'trap \"$ONINT\" INT; echo $$ >> \"$LOG\"; top=$PWD; while :; do mkdir -p \"$top/out\"; date > \"$top/out/x\"; sleep 0.01; done'")
         (attributes (symbol-function 'process-attributes))
         (alive (lambda (ids) (seq-filter (lambda (id) (let ((its (funcall attributes id))) (and its (not (equal (alist-get 'state its) "Z"))))) ids))))
    ;; (macOS does not tell the session of a process)
    (dolist (sess '(t nil))
      (cl-letf (((symbol-function 'process-attributes) (lambda (id) (if sess (funcall attributes id) (assq-delete-all 'sess (funcall attributes id))))))
        (xide-test--with-check (format "timeout 50 %s; echo over" test)
          (let* ((log (concat hold ".log")) (bye (concat hold ".bye"))
                 (ids (lambda () (and (file-exists-p log) (mapcar #'string-to-number (split-string (sh (concat "cat " log)))))))
                 (begun (lambda (n) (until (lambda () (length= (funcall ids) n)))))
                 (gone (lambda () (until (lambda () (null xide-checks))) (should-not (funcall alive (funcall ids))))))
            (setenv "LOG" log)
            (setenv "ONINT" (format "echo bye >> %s; exit 1" bye))
            (turn a "echo x > x")
            (funcall begun 1)
            ;; the agent goes on: it begins anew, and runs once.  It may tidy up
            (turn a "echo y > y")
            (funcall begun 2)
            (should (equal (funcall alive (funcall ids)) (last (funcall ids))))
            (should (file-exists-p bye))
            (xide-stop a)
            (funcall gone)
            (should (equal (string-trim (sh (concat "cat " bye))) "bye\nbye"))
            ;; its folder goes: at once, though it would rather stay
            (setenv "ONINT" ":")
            (let* ((xide-worktree-directory (file-name-as-directory (make-temp-file "xide-wts" t)))
                   (wt (expand-file-name "side" xide-worktree-directory)))
              (sh (format "cd %s && git worktree add -q -b side %s" repo wt))
              (let ((b (xide-agent-create :name "two" :root wt :home repo :worktree wt :branch "side"
                                          :provider 'claude-code :model "default" :mode 'yolo)))
                (turn b "echo x > x")
                (funcall begun 3)
                (until (lambda () (file-exists-p (expand-file-name "out/x" wt))))
                (cl-letf (((symbol-function 'yes-or-no-p) #'always) ((symbol-function 'xide-select-agent) #'ignore))
                  (xide-kill-agent b))
                (funcall gone)
                (until (lambda () (null (directory-files xide-worktree-directory nil "[^.]"))))
                (should (length= (split-string (sh (format "cd %s && git worktree list" repo)) "\n" t) 1))))))))))

(ert-deftest xide-test-check-stays-stopped ()
  "However you stop an agent, it does not go back to work by itself afterwards."
  (xide-test--with-check "echo ran >> \"$LOG\"; while [ -e \"$LOG.hold\" ]; do sleep 0.02; done; test -e fixed || { echo FAILED; exit 1; }"
    (require 'xide-remote)
    (let* ((ran (concat hold ".ran")) (holds (concat ran ".hold")) (dev (list :id "d1" :name "phone" :scope "act"))
           (lead (xide-agent-create :name "lead" :root repo :provider 'claude-code :model "default" :role 'lead))
           (runs (lambda () (length (split-string (sh (concat "cat " ran))))))
           (begins (lambda (command)
                     (write-region "" nil holds nil 'quiet)
                     (turn a command)
                     (until (lambda () (xide-check-running-p a)))))
           ;; (what its CLI has not heard goes with your next message)
           (asked (lambda (text)
                    (xide-agent-send a (concat "stall: " text))
                    (until (lambda () (string-search "Starting" (or (xide-agent-text-so-far a) ""))))))
           ;; it was told TEXTS, the last one last, and nothing comes after that
           (rests (lambda (status &rest texts)
                    (when (file-exists-p holds) (delete-file holds))
                    (until (lambda () (and (null xide-checks) (not (xide-undo--open a)))))
                    (sit-for 0.1)
                    (should (eq (xide-agent-status a) status))
                    (should-not (xide-pipeline-running-p a))
                    (should-not (xide-agent-inputs a))
                    (should (equal (last (reverse (told)) (length texts)) texts)))))
      (setenv "LOG" ran)
      ;; its turn is over, and its check runs
      (funcall begins "echo 1 > x")
      (with-current-buffer (xide-chat-buffer a) (call-interactively (key-binding (kbd "C-c C-k"))))
      (should (equal (car (notes)) "Check stopped: cancelled by you"))
      (funcall rests 'done "sh:echo 1 > x")
      (funcall begins "echo 2 > x")
      (cl-letf (((symbol-function 'xide-remote--log) #'ignore) ((symbol-function 'xide-remote--send-json) #'ignore))
        (xide-remote--agent-action 1 dev a "stop" '((back . t))))
      (funcall rests 'done "sh:echo 2 > x")
      (funcall begins "echo 3 > x")
      (should (equal (xide-lead--stop lead a) "Stopped the checks of one's work."))
      (funcall rests 'done "sh:echo 3 > x")
      (should (string-match-p "\\`one was not working (done, .*): nothing to stop\\.\\'" (xide-lead--stop lead a)))
      (should-error (with-current-buffer (xide-chat-buffer a) (xide-chat-stop)) :type 'user-error)
      (should (eq (xide-agent-status a) 'done))
      ;; it is at your next message meanwhile.  What it had done is checked
      ;; once it has gone on, and is through
      (funcall begins "echo 4 > x")
      (funcall asked "what is this?")
      (xide-stop a)
      (should (eq (status) 'cancelled))
      (should (equal (car (notes)) "Check stopped: one was stopped"))
      (funcall rests 'stopped "sh:echo 4 > x" "stall: what is this?")
      (let ((n (funcall runs)))
        (reports "sh:echo > fixed")
        (xide-agent-send a "chat: thanks")
        (should (eq (over) 'done))
        (should (= (funcall runs) (+ n 2))))
      (should (string-prefix-p "Report from your project's check" (car (told))))
      ;; the one that you run yourself goes on: it is for you alone
      (sh "rm fixed")
      (write-region "" nil holds nil 'quiet)
      (xide-check a)
      (until (lambda () (xide-check-running-p a)))
      (funcall asked "what now?")
      (xide-stop a)
      (should (xide-check-running-p a))
      (let ((last (car (told))))
        (funcall rests 'stopped last))
      (should (eq (status) 'failed))
      (sh "touch fixed")
      ;; it has failed, and the report waits for the end of your next message
      (funcall begins "rm fixed")
      (funcall asked "and this?")
      (delete-file holds)
      (until (lambda () (xide-agent-inputs a)))
      (let ((n (funcall runs)))
        (xide-stop a)
        (funcall rests 'stopped "sh:rm fixed" "stall: and this?")
        (xide-agent-send a "chat: hello")
        (until (lambda () (eq (xide-agent-status a) 'done)))
        (funcall rests 'done "stall: and this?" "chat: hello")
        (should (= (funcall runs) n)))
      ;; what its reviewer finds is for you to read
      (xide-pipeline-start a '(security))
      (let ((child (car (xide-agent-children a))))
        (funcall asked "once more")
        (xide-stop a)
        (should (eq (status) 'cancelled))
        (until (lambda () (eq (xide-agent-status child) 'done)))
        (should (eq (xide-agent-verdict child) 'fail))
        (funcall rests 'stopped "chat: hello" "stall: once more"))
      ;; where that had begun by itself, it does so again
      (xide-set-auto-pipeline a '(review))
      (write-region "" nil holds nil 'quiet)
      (xide-agent-send a "return 2, please")
      (until (lambda () (xide-check-running-p a)))
      (should-not (xide-pipeline--edited-p a))
      (xide-agent-stop a)
      (should (xide-pipeline--get a :due))
      (should (xide-pipeline--edited-p a))
      (funcall rests 'stopped))))

(ert-deftest xide-test-check-in-a-pipeline ()
  "The check comes first and costs nothing; what changed after it is checked in the end."
  (xide-test--with-check "echo ran >> \"$LOG\""
    (let* ((ran (concat hold ".ran")) (verdicts (list "VERDICT: FAIL" "VERDICT: PASS")) (edits t)
           (labels (lambda () (mapcar (lambda (stage) (mapcar #'car stage)) (plist-get (xide-agent-pipeline a) :stages)))))
      (setenv "LOG" ran)
      (cl-letf (((symbol-function 'xide-agent-last-report) (lambda (_) (or (car verdicts) "")))
                ((symbol-function 'xide-agent-verdict)
                 (lambda (_) (if (string-search "FAIL" (pop verdicts)) 'fail 'pass))))
        (xide-set-auto-pipeline a '(review))
        (should (equal (xide-pipeline-auto a) '(check review)))
        ;; a command that changed files: no model looks at that
        (turn a "echo x > x")
        (should (eq (over) 'done))
        (should (equal (funcall labels) '((check))))
        ;; an edit: both, and the check once more, for what was mended
        (xide-agent-send a "return 2, please")
        (until (lambda () (and (eq (xide-agent-status a) 'done) (> (xide-agent-edit-count a) 0))))
        (should (eq (over) 'done))
        (should (equal (funcall labels) '((check) (review) (review) (check))))
        (should (= (length (split-string (sh (concat "cat " ran)))) 3))
        ;; the reviewer knows that it passed
        (should (string-search "--- CHECK (PASS) ---\nXIDE ran the project's check: `echo ran"
                               (xide-subagent-prompt a 'review nil (plist-get (xide-agent-pipeline a) :reports))))
        (ignore edits)))))

(ert-deftest xide-test-check-of-a-mission ()
  "You check what it has built; where tests may run, each item is checked before it is merged."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo))) (xide-checks nil) (xide-notify-function nil) (xide-default-provider 'claude-code) notes asked
           (xide-mission-checks nil) (xide-mission-run-tests t) (xide-mission-worker-mode 'yolo)
           (xide-worktree-directory (make-temp-file "xide-wts" t))
           (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t" "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t"
                                          "XIDE_MOCK_REPORT=sh:echo x > fixed")
                                        process-environment))
           (xide-agent-event-functions
            (append xide-agent-event-functions
                    (list (lambda (agent event &rest args)
                            (when (and (eq event 'info) (string-match-p "\\`[✔✗]" (car args)))
                              (push (cons agent (string-replace "\u00a0" " " (substring-no-properties (car args)))) notes)))))))
      (xide--open-project repo)
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (xide-project-put repo :check "test -e fixed")
      (let* ((p (xide-mission-start "Build the thing" "thing")) (w (lambda (id) (xide-test--item p id 'worker)))
             (said (lambda (agent) (mapcar #'cdr (seq-filter (lambda (n) (eq (car n) agent)) notes)))))
        (should (xide-test--wait (lambda () (eq (xide-mission--get p :status) 'review)) 20))
        (xide-mission-dispatch p)
        (should (xide-test--wait (lambda () (memq (xide-mission--get p :status) '(done failed))) 60))
        (should (eq (xide-mission--get p :status) 'done))
        ;; the first one had to mend it, the one that began with its work had not
        (should (equal (funcall said (funcall w "1")) '("✔ test -e fixed · 0s" "✗ test -e fixed · exit code 1 · 0s · output")))
        (should (equal (funcall said (funcall w "2")) '("✔ test -e fixed · 0s")))
        (should (string-search "Report from your project's check: `test -e fixed` failed"
                               (car (last (xide-subagent--user-texts (funcall w "1"))))))
        ;; (an agent of a mission does not check by itself, as XIDE does that in its turn)
        (should-not (xide-pipeline-auto (funcall w "1")))
        (should-not (xide-pipeline-auto p))
        ;; by hand, in the folder where all of it is
        (xide-check p)
        (should (xide-test--wait (lambda () (not (xide-pipeline-running-p p))) 10))
        (should (equal (funcall said p) '("✔ test -e fixed · 0s")))
        (should-not (xide-check-doubt p))
        (xide-project-put repo :check "ls; grep 4 item-*")
        (xide-check p)
        (should (xide-test--wait (lambda () (not (xide-pipeline-running-p p))) 10))
        (should (equal (car (funcall said p)) "✗ ls; grep 4 item-* · exit code 1 · 0s · output · fix it in a new mission"))
        (should (eq (xide-mission--get p :status) 'done))
        (cl-letf (((symbol-function 'xide-ui-width) (lambda () 76)))
          (with-temp-buffer
            (xide-list--cockpit-card p nil)
            (should (string-match-p "check ls; grep 4 item-\\* ✗ exit 1" (buffer-string)))
            (should (string-match-p "✔ verified +J +merge" (buffer-string)))))
        ;; before it is merged you hear of that
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (push q asked) nil)) ((symbol-function 'xide-float-show) #'ignore))
          (should-error (xide-mission-merge p) :type 'user-error)
          (should (string-match-p "\\``ls; grep 4 item-\\*` failed on it\\.  Merge xide/thing/integrate into " (car asked))))
        ;; its link begins a mission that goes on from there
        (cl-letf (((symbol-function 'xide-float-show) (lambda (b &rest _) (set-buffer b))))
          (with-temp-buffer
            (xide-check-send p (plist-get (xide-agent-pipeline p) :check))
            (should (eq major-mode 'xide-mission-goal-mode))
            (should (string-match-p "^branch: +xide/thing/integrate$" (buffer-string)))
            (should (string-match-p (concat "Fix what this mission has built: the project's check, `ls; grep 4 item-\\*`, fails (exit code 1, after [0-9]s)\\.  Its output:\n\n"
                                            "```\n\\(?:.*\n\\)*item-1.txt\n\\(?:.*\n\\)*```\n\\'")
                                    (buffer-string)))
            (kill-buffer)))
        ;; the order of things, and what is left out
        (let ((checks (lambda (run-tests stages &optional none)
                        (xide-project-put repo :check (unless none "true"))
                        (let ((xide-mission-run-tests run-tests) (xide-mission-checks (list (cons 'code stages)))) (xide-mission--checks 'code (funcall w "1"))))))
          (should (equal (funcall checks t '(review)) '(check review)))
          (should (equal (funcall checks t '((review test))) '(check (review test))))
          (should (equal (funcall checks t '((review check) test)) '((review check) test)))
          (should (equal (funcall checks t '((review test)) t) '((review test))))
          (should (equal (funcall checks t nil) '(check)))
          (should (equal (funcall checks nil '((review test))) '(review)))
          (should (equal (funcall checks nil nil) nil))
          ;; no agent runs that one: it is there when you put it there
          (should (equal (funcall checks nil '(check (review test))) '(check review)))
          (should (equal (funcall checks nil '(check (review test)) t) '(review)))))))))

(ert-deftest xide-test-check-before-a-merge ()
  "Who merges hears of a check that failed, also after other checks."
  (xide-test--with-check "! grep -q broken hello.py"
    (let* ((b (xide-test--lead-agent (xide-dir repo) "two" "side")) asked (xide-worktree-directory (make-temp-file "xide-wts" t)))
      (unwind-protect
          (progn
            (setf (xide-agent-provider b) 'claude-code (xide-agent-model b) "default" (xide-agent-mode b) 'yolo)
            (should-not (xide-lead--checks b))
            (reports "chat: I see")
            (turn b "echo broken >> hello.py")
            (until (lambda () (eq (xide-pipeline--get b :status) 'failed)))
            (should (equal (xide-lead--checks b) "`! grep -q broken hello.py` failed on it"))
            (cl-letf (((symbol-function 'read-multiple-choice) (lambda (q &rest _) (push q asked) '(?q))))
              (should-error (xide-merge b) :type 'user-error)
              (should (string-match-p "\\``! grep -q broken hello.py` failed on it\\.  Merge two into " (car asked))))
            ;; another pipeline does not hide that; what it changes is checked in the end
            (cl-letf (((symbol-function 'xide-subagent-spawn)
                       (lambda (parent role &rest _)
                         (let ((child (or (xide-pipeline--child parent role)
                                          (funcall new "reviewer" :role role :parent (xide-agent-id parent)))))
                           (setf (xide-agent-root child) (xide-agent-root parent))
                           (xide-agent-send child "chat: VERDICT") child)))
                      ((symbol-function 'xide-agent-verdict) (lambda (_) 'pass)))
              (xide-pipeline-start b '(review) t)
              (until (lambda () (not (xide-pipeline-running-p b))))
              (should (eq (status b) 'done))
              (should (equal (xide-lead--checks b) "`! grep -q broken hello.py` failed on it, REVIEW pass"))
              (begin b "sed -i '/broken/d' hello.py")
              (xide-pipeline-start b '(review) t)
              (end b)
              (until (lambda () (not (xide-pipeline-running-p b))))
              (should (equal (mapcar (lambda (stage) (mapcar #'car stage)) (xide-pipeline--get b :stages)) '((review) (check))))
              (should (eq (status b) 'done))
              (should (equal (xide-lead--checks b) "`! grep -q broken hello.py` passed, REVIEW pass"))
              (should-not (xide-check-doubt b))
              ;; what came after it was not checked, as you have turned that off
              (xide-set-auto-pipeline b nil)
              (turn b "echo more >> hello.py")
              (should (equal (xide-lead--checks b) "`! grep -q broken hello.py` passed, before its last changes, REVIEW pass"))
              (should-not (xide-check-doubt b))
              (plist-put (xide-pipeline--get b :check) :code 1)
              (should (equal (xide-check-doubt b) "`! grep -q broken hello.py` failed on it, before its last changes"))))
        (delete-directory xide-worktree-directory t)))))

(ert-deftest xide-test-check-on-the-phone ()
  "The phone hears once that an agent has finished: when its check is over."
  (xide-test--with-check "test -e fixed"
    (require 'xide-remote)
    (let* ((sent nil) (xide-remote--on t) (xide-remote-ntfy-topic "t") (xide-remote-notify-away nil) (xide-remote-notify-done-after 0)
           (xide-remote--notified (make-hash-table :test #'equal)) (xide-remote--last-status (make-hash-table :test #'equal))
           (xide-remote--held nil) (xide-remote--unchecked nil)
           (xide-agent-event-functions (cons #'xide-remote--on-event xide-agent-event-functions))
           (said (lambda () (sit-for 0.05) (clrhash xide-remote--notified) (prog1 (reverse sent) (setq sent nil)))))
      (cl-letf (((symbol-function 'xide-remote--schedule) #'ignore) ((symbol-function 'xide-remote--update-inhibit) #'ignore)
                ((symbol-function 'xide-remote-ntfy) (lambda (text &rest _) (push (replace-regexp-in-string "([0-9]+s)" "(0s)" text) sent))))
        ;; it goes back to work, and then is through
        (reports "sh:echo ok > fixed")
        (turn a "echo x > x")
        (should (eq (over) 'done))
        (should (equal (funcall said) '("one finished (0s) · test -e fixed ✔")))
        ;; it has changed nothing: there is no check
        (turn a "true")
        (should (equal (funcall said) '("one finished (0s)")))
        ;; it cannot mend it
        (reports "chat: that has nothing to do with me")
        (turn a "rm fixed")
        (should (eq (over) 'failed))
        (should (equal (funcall said) '("one finished (0s) · test -e fixed ✗ exit 1")))
        ;; you have stopped it: you know
        (xide-project-put repo :check "sleep 30")
        (turn a "echo y > y")
        (until (lambda () (xide-check-running-p a)))
        (should (assq a xide-remote--unchecked))
        (xide-stop a)
        (until (lambda () (null xide-checks)))
        (should-not (funcall said))
        ;; no check, as ever
        (xide-project-put repo :check nil)
        (turn a "echo z > z")
        (should (equal (funcall said) '("one finished (0s)")))
        (should-not xide-remote--unchecked)))))

(ert-deftest xide-test-check-report ()
  "The agent gets the end of the output, as a terminal would show it."
  (xide-test--with-check "make test"
    (let* ((how (list :command "make test" :code 2 :took 74 :since 1)) (log (xide-check-log a))
           (report (lambda (text &optional limit)
                     (let ((coding-system-for-write 'utf-8-unix) (xide-check-output-limit (or limit 12000)))
                       (write-region text nil log nil 'quiet)
                       (let ((said (xide-check-report a how)))
                         (should (string-prefix-p "Report from your project's check: `make test` failed (exit code 2, after 1m).  " said))
                         (should (string-suffix-p "change nothing and say so." said))
                         (and (string-match "```+\n\\(\\(?:.\\|\n\\)*?\\)\n```" said) (match-string 1 said)))))))
      (should (equal (funcall report "a\nb\n\n\n") "a\nb"))
      (should (equal (funcall report "\e[1;31mred\e[0m\e[K \e]0;title\a\e]8;;http://x\e\\link\e]8;;\e\\\e(B\n 10%\r 50%\r100%\ndone\r\nbell\a\b.\n")
                     "red link\n100%\ndone\nbell."))
      (should (equal (funcall report "") nil))
      ;; the end of it, from the start of a line
      (let ((long (mapconcat (lambda (i) (format "line %d 测试" i)) (number-sequence 1 2000) "\n")))
        (should (string-match-p "\\`line 19[0-9][0-9] 测试\n\\(.*\n\\)*line 2000 测试\\'" (funcall report long 400)))
        (should (<= (length (funcall report long 400)) 400))
        (should (string-search (format "The end of its output, all of which is in %s:" log) (let ((xide-check-output-limit 400)) (xide-check-report a how)))))
      (should (= (length (funcall report (make-string 5000 ?x) 300)) 300))
      ;; a fence in it does not end it
      (write-region "```\ncode\n```\n" nil log nil 'quiet)
      (should (string-search "\n````\n```\ncode\n```\n````\n" (xide-check-report a how)))
      ;; what was no text can be sent all the same
      (let ((coding-system-for-write 'binary)) (write-region "a\xff\xfe b\n" nil log nil 'quiet))
      (should (string-search "b" (xide-json-encode (list :text (xide-check-report a how))))))))

(ert-deftest xide-test-check-guess ()
  "The first time, a command is there to confirm."
  (let ((dir (file-name-as-directory (make-temp-file "xide-guess" t))))
    (cl-flet ((with (&rest files)
                (dolist (f (directory-files dir t "[^.]")) (if (file-directory-p f) (delete-directory f t) (delete-file f)))
                (while files
                  (let ((f (expand-file-name (pop files) dir)))
                    (make-directory (file-name-directory f) t)
                    (write-region (pop files) nil f nil 'quiet)))
                (xide-check--guess dir)))
      (should-not (with "README" "x"))
      (should (equal (with "Makefile" "all:\n\ttrue\ntest: all\n\ttrue\n") "make test"))
      (should-not (with "Makefile" "all:\n\ttrue\n"))
      (should (equal (with "package.json" "{\"scripts\": {\"test\": \"jest\"}}") "CI=true npm test"))
      (should (equal (with "package.json" "{\"scripts\": {\"test\": \"vitest\"}}" "pnpm-lock.yaml" "") "CI=true pnpm test"))
      (should-not (with "package.json" "{\"scripts\": {\"test\": \"echo \\\"Error: no test specified\\\" && exit 1\"}}"))
      (should (equal (with "Cargo.toml" "") "cargo test"))
      (should (equal (with "go.mod" "") "go test ./..."))
      (should (equal (with "tests/conftest.py" "") "pytest"))
      (should (equal (with "pyproject.toml" "[tool.pytest.ini_options]\n") "pytest"))
      (should-not (with "pyproject.toml" "[project]\n")))
    (delete-directory dir t)))

(provide 'xide-test)
;;; xide-test.el ends here

(ert-deftest xide-test-mission-import-plan ()
  "A saved plan text becomes a mission that is ready to build; an empty repo is refused."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (xide-notify-function nil)
          (xide-default-provider 'claude-code)
          (file (make-temp-file "xide-plan" nil ".txt")))
     (with-temp-file file
       (insert "# Mission old, from branch main.\n\ngoal:\n  Build the thing\n\ncontracts:\n  none\n\n"
               "## 1\ntitle: Core\nbranch: core\ntier: code\ndeps: \nscope: core.py\ntest: none\naccept:\n  core exists\ntask:\n  write core.py\n\n"
               "## 2\ntitle: Docs\nbranch: docs\ntier: chore\ndeps: 1\nscope: README\ntest: none\naccept:\n  docs exist\ntask:\n  write docs\n"))
     (xide--open-project repo)
     (let ((p (xide-mission-import-plan file "imported")))
       (should (eq (xide-mission--get p :status) 'review))
       (should (equal (xide-mission--get p :goal) "Build the thing"))
       (should (equal (mapcar (lambda (it) (plist-get it :id)) (xide-mission--get p :items)) '("1" "2")))
       (should (equal (plist-get (xide-mission--item p "2") :deps) '("1")))
       (should-not (xide-agent-children p))
       ;; D shows it with a Build plan button, which builds what you edited,
       ;; even after a hook of yours reset the buffer's mode
       (let (built)
         (cl-letf (((symbol-function 'xide-float-show) (lambda (b &rest _) (set-buffer b)))
                   ((symbol-function 'xide-mission-dispatch) (lambda (pl) (setq built pl))))
           (with-temp-buffer
             (xide-mission-review p)
             (let ((buf (current-buffer)))
               (should (string-match-p "Build plan" (buffer-string)))
               (goto-char (point-min))
               (should-error (insert "x") :type 'text-read-only)
               (re-search-forward "^title: Core$")
               (insert " edited")
               (xide-mission-review-mode)
               (kill-all-local-variables)
               (button-activate (next-button (point-min) t))
               (should-not (buffer-live-p buf)))))
         (should (eq built p))
         (should (equal (plist-get (xide-mission--item p "1") :title) "Core edited"))))
     ;; a file without items is refused
     (with-temp-file file (insert "goal:\n  nothing\n"))
     (should-error (xide-mission-import-plan file "empty") :type 'user-error)
     ;; a repository without commits is refused with a hint
     (let ((empty (make-temp-file "xide-empty" t)))
       (call-process "git" nil nil nil "-C" empty "init" "-q")
       (should-error (xide-mission--check-base empty "main") :type 'user-error)))))

(ert-deftest xide-test-arch ()
  "A drawn architecture: checked paths, cached, the agent's work laid over it, on the phone."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-arch--cache (make-hash-table :test #'equal))
           (xide-arch--jobs (make-hash-table :test #'equal))
           (xide-arch--keys (make-hash-table :test #'equal))
           (xide-arch--heads (make-hash-table :test #'equal))
           (xide-arch-mmdc "/nonexistent")
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"
                                 :mode 'auto))
           (changed 0)
           (xide-arch-changed-functions (list (lambda (_r) (cl-incf changed)))))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      (xide-chat-buffer a)
      (setq xide--active-agent a)
      ;; the agent edits hello.py under a feature
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (xide-map-load repo)
      (should (xide-test--wait (lambda () (gethash repo xide-map--files))))
      ;; nothing drawn yet: the panel says how
      (should-not (xide-arch-get repo))
      (xide-render-panel 'map)
      (with-current-buffer (xide-panel-buffer 'map)
        (should (string-match-p "ARCHITECTURE" (buffer-string)))
        (should (string-match-p "no diagram yet: D draw it" (buffer-string))))
      ;; draw it: one run, and one more to fix the paths that are not there
      (xide-arch-generate repo)
      (should (xide-arch-running-p repo))
      (should-error (xide-arch-generate repo) :type 'user-error)
      (xide-render-panel 'map)
      (with-current-buffer (xide-panel-buffer 'map)
        (should (string-match-p "reading the project" (buffer-string))))
      (should (xide-test--wait (lambda () (xide-arch-get repo)) 10))
      (let* ((runs (seq-filter (lambda (r) (equal (cadr (member "--output-format" r)) "json"))
                               (xide-test--claude-runs log)))
             (d (xide-arch-get repo))
             (g (plist-get d :graph)))
        (should (= (length runs) 2))
        (should (equal (cadr (member "--tools" (car runs))) "Read,Glob,Grep"))
        (should-not (member "--resume" (car runs)))
        (should (equal (cadr (member "--resume" (cadr runs))) "arch-1"))
        (should (= (plist-get d :cost) 0.5))
        (should (equal (plist-get d :commit) (xide--git repo "rev-parse" "HEAD")))
        ;; wrong paths, the component left without any and its edge are gone
        (should (equal (mapcar (lambda (c) (plist-get c :id)) (xide-arch-components g)) '("entry" "util")))
        (should (equal (plist-get (xide-arch-component g "entry") :paths) '("hello.py")))
        (should (equal (plist-get (xide-arch-component g "util") :paths) '("src/")))
        (should (equal (plist-get g :edges) '((:from "entry" :to "util" :label "uses"))))
        (should (> changed 1))
        ;; kept on disk for every worktree of the repository
        (clrhash xide-arch--cache)
        (should (equal (plist-get (xide-arch-get repo) :graph) g))
        ;; the panel: components, the agent's edit on its component, the feature's component
        (xide-render-panel 'map)
        (with-current-buffer (xide-panel-buffer 'map)
          (let ((s (buffer-string)))
            (should (string-match-p "ARCHITECTURE 2 parts" s))
            (should (string-match-p "Entry point ●1" s))
            (should (string-match-p "→ Utilities" s))
            (should (string-match-p "┃ ⬡ Entry point" s))
            (should-not (string-match-p "redraw" s)))
          ;; RET on a component opens its file; TAB folds a group
          (goto-char (point-min))
          (search-forward "Entry point ●")
          (let (opened)
            (cl-letf (((symbol-function 'xide-view-file) (lambda (f &optional _l) (setq opened f))))
              (xide-map-visit))
            (should (equal opened (expand-file-name "hello.py" repo))))
          (goto-char (point-min))
          (search-forward "LIBRARY")
          (xide-map-toggle)
          (should-not (string-match-p "└─ Utilities" (buffer-string))))
        ;; Mermaid: groups, the edge, the edited component marked
        (let ((m (xide-arch-mermaid g (xide-map--activity a))))
          (should (string-match-p "subgraph g_app\\[\"App\"\\]" m))
          (should (string-match-p "c_entry -->|\"uses\"| c_util" m))
          (should (string-match-p "class c_entry edited" m)))
        ;; without mmdc, x shows the source of both graphs
        (xide-map-export-mermaid)
        (with-current-buffer (format "*xide-graph: %s*" (xide-agent-name a))
          (should (string-prefix-p "◈ ARCHITECTURE // " xide-float--title)) ; (floating, like the picture)
          (should (string-match-p "Architecture (" (buffer-string)))
          (should (string-match-p "class c_entry edited" (buffer-string)))
          (should (string-match-p "fix return value" (buffer-string))))
        ;; a new commit makes it old
        (let ((default-directory repo))
          (call-process "git" nil nil nil "-c" "user.email=t@t" "-c" "user.name=t"
                        "commit" "-q" "-am" "two"))
        (clrhash xide-arch--heads)
        (should (xide-arch-stale-p repo t))
        (should-not (xide-arch--head (expand-file-name "gone/" repo)))
        ;; (the panel does not wait for git, and is drawn again when it has answered)
        (clrhash xide-arch--heads)
        (let ((before changed))
          (should-not (xide-arch-stale-p repo))
          (should (xide-test--wait (lambda () (> changed before)))))
        (should (xide-arch-stale-p repo))
        (xide-render-panel 'map)
        (with-current-buffer (xide-panel-buffer 'map)
          (should (string-match-p "the code moved since: D redraw" (buffer-string))))
        ;; the phone: the diagram with the agent's work, drawn again only from a control device
        (let ((xide-remote-port (xide-test--free-port))
              (xide-remote-inhibit-sleep nil)
              (xide-remote-ntfy-topic nil)
              (xide-remote--devices nil)
              token ro)
          (unwind-protect
              (progn
                (xide-remote-start)
                (cl-flet ((pair (read-only)
                            (xide-remote-pair read-only)
                            (alist-get 'token (cdr (xide-test--http
                                                    "POST" "/api/pair" nil
                                                    (list :code (plist-get xide-remote--pairing :code)
                                                          :name "phone"))))))
                  (setq token (pair nil) ro (pair t)))
                (let* ((r (xide-test--http "GET" (concat "/api/map/" (xide-agent-id a)) token))
                       (j (cdr r))
                       (c (aref (alist-get 'comps (aref (alist-get 'groups j) 0)) 0)))
                  (should (equal (car r) 200))
                  (should (equal (alist-get 'agent j) "cc"))
                  (should (eq (alist-get 'drawn j) t))
                  (should (eq (alist-get 'stale j) t))
                  (should (equal (alist-get 'summary j) "A tiny demo: a script and a helper library."))
                  (should (equal (alist-get 'label c) "Entry point"))
                  (should (= (alist-get 'edits c) 1))
                  (should (equal (alist-get 'label (aref (alist-get 'to c) 0)) "Utilities"))
                  (should (equal (alist-get 'comps (aref (alist-get 'features j) 0)) ["Entry point"])))
                (should (equal (car (xide-test--http "GET" "/api/map/nobody" token)) 404))
                (should (equal (car (xide-test--http "POST" (concat "/api/map/" (xide-agent-id a) "/draw") ro))
                               403))
                (should (equal (car (xide-test--http "POST" (concat "/api/map/" (xide-agent-id a) "/draw") token))
                               200))
                ;; two runs: also when the first has ended and the second not begun
                (cl-letf (((symbol-function 'process-live-p) #'ignore)) (should (xide-arch-running-p repo)))
                (should (equal (car (xide-test--http "POST" (concat "/api/map/" (xide-agent-id a) "/draw") token))
                               409))
                (should (xide-test--wait (lambda () (not (xide-arch-stale-p repo))) 10))
                (should-not (xide-arch-running-p repo))
                (should (string-match-p "map draw"
                                        (with-temp-buffer (insert-file-contents (xide-data-file "remote.log"))
                                                          (buffer-string)))))
            (xide-remote-stop)))
        ;; whatever goes wrong with an answer, it is over and says why
        (cl-letf (((symbol-function 'xide-arch--clean) (lambda (&rest _) (error "Something odd"))))
          (xide-arch-generate repo)
          (should (xide-test--wait (lambda () (not (xide-arch-running-p repo))) 10))
          (should (equal (plist-get (xide-arch-job repo) :error) "Something odd"))))))))

;; An agent's history is a file of its own: a save adds what is new to it.
(ert-deftest xide-test-agent-history ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "hist" :root repo :provider 'mockant :model "mock-a"))
          (file (xide--agent-file a))
          (log (xide--agent-log-file file))
          (bytes (lambda () (with-temp-buffer (insert-file-contents-literally log) (buffer-string))))
          (texts (lambda (b) (mapcar (lambda (m) (plist-get m :text)) (xide-agent-messages b))))
          (reload (lambda ()
                    (setq xide--agents nil)
                    (xide-agent-load-all (xide-agent-home a))
                    (car xide--agents))))
     (setf (xide-agent-messages a) (list (list :role 'user :text "one")
                                         (list :role 'assistant :text "two\n\"quoted\" ünïcode")))
     (xide-agent-save a)
     ;; the state names no messages: they are in the history file
     (should (plist-get (xide-read-sexp file) :history))
     (should-not (plist-get (xide-read-sexp file) :messages))
     (let ((old (funcall bytes)))
       ;; a save adds the new message at the end and leaves the rest as it is
       (setf (xide-agent-messages a) (append (xide-agent-messages a) (list (list :role 'user :text "three"))))
       (xide-agent-save a)
       (should (string-prefix-p old (funcall bytes)))
       (should (> (length (funcall bytes)) (length old)))
       ;; nothing new, nothing added
       (let ((now (funcall bytes)))
         (xide-agent-save a)
         (should (equal (funcall bytes) now))))
     (let ((b (funcall reload)))
       (should (equal (xide-agent-messages b) (xide-agent-messages a)))
       ;; read whole: the next save adds to it
       (setf (xide-agent-messages b) (append (xide-agent-messages b) (list (list :role 'user :text "four"))))
       (xide-agent-save b)
       (should (equal (funcall texts (funcall reload)) '("one" "two\n\"quoted\" ünïcode" "three" "four"))))
     ;; a history that is not the old one and new messages is written again
     (let ((b (car xide--agents)))
       (setf (xide-agent-messages b) (list (list :role 'user :text "fresh")))
       (xide-agent-save b)
       (should (equal (funcall texts (funcall reload)) '("fresh"))))
     ;; a write cut short: the broken message is left out, the next save mends the file
     (write-region "(:role assistant :text \"cut" nil log t 0)
     (let ((b (funcall reload)))
       (should (equal (funcall texts b) '("fresh")))
       (setf (xide-agent-messages b) (append (xide-agent-messages b) (list (list :role 'user :text "after"))))
       (xide-agent-save b)
       (should (equal (funcall texts (funcall reload)) '("fresh" "after"))))
     ;; saved by an older XIDE: the messages are in the state file
     (xide-write-sexp file (list :version 1 :id (xide-agent-id a) :name "hist" :provider 'mockant
                                 :model "mock-a" :mode 'edit :root repo :home (xide-agent-home a)
                                 :status 'done :messages (list (list :role 'user :text "old"))))
     (delete-file log)
     (let ((b (funcall reload)))
       (should (equal (funcall texts b) '("old")))
       (xide-agent-save b)
       (should (file-exists-p log))
       (should (equal (funcall texts (funcall reload)) '("old"))))
     ;; destroyed: both files go
     (xide-agent-destroy (car xide--agents))
     (should-not (file-exists-p file))
     (should-not (file-exists-p log)))))

;; What an agent said in an earlier session is read when it is asked for,
;; not when XIDE opens; what shows all agents does not ask for it.
(ert-deftest xide-test-history-on-demand ()
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (home (xide-dir repo))
          (say (lambda (a &rest texts)
                 (setf (xide-agent-messages a)
                       (append (xide-agent-messages a)
                               (seq-map-indexed (lambda (s i) (list :role (if (cl-evenp i) 'user 'assistant) :text s))
                                                texts)))))
          (texts (lambda (a) (mapcar (lambda (m) (plist-get m :text)) (xide-agent-messages a))))
          (make (lambda (name &rest slots)
                  (let ((a (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a")))
                    (setf (xide-agent-status a) (or (plist-get slots :status) 'done)
                          (xide-agent-parent a) (plist-get slots :parent)
                          (xide-agent-role a) (plist-get slots :role))
                    a)))
          (reload (lambda ()
                    (mapc #'xide-agent-save xide--agents)
                    (setq xide--agents nil)
                    (xide-agent-load-all home)))
          (named (lambda (name) (seq-find (lambda (a) (equal (xide-agent-name a) name)) xide--agents)))
          (log (lambda (a) (xide--agent-log-file (xide--agent-file a))))
          (bytes (lambda (file) (with-temp-buffer (insert-file-contents-literally file) (buffer-string))))
          (reads 0)
          (read-sexps (symbol-function 'xide--read-sexps)))
     (cl-letf (((symbol-function 'xide--read-sexps)
                (lambda (file) (cl-incf reads) (funcall read-sexps file))))
       (let* ((boss (funcall make "boss" :status 'stopped))
              (new (funcall make "new" :status 'idle))
              (checks (mapcar (lambda (c) (funcall make (car c) :parent (xide-agent-id boss) :role 'review))
                              '(("good") ("bad") ("silent")))))
         (funcall say boss "do it" "half of it")
         (cl-mapc (lambda (c s) (funcall say c "check it" s)) checks
                  '("fine\nVERDICT: PASS" "VERDICT: PASS\nno, wait\nVERDICT: FAIL" "I looked at it"))
         (funcall reload)
         (should (= (length xide--agents) 5))
         (setq xide-projects (list home) xide-project home
               boss (funcall named "boss") new (funcall named "new"))
         ;; the fleet, what a phone and the lead get of all agents
         (with-temp-buffer (xide-list--render)
                           (should (string-match-p "boss" (buffer-string))))
         (should (eq (plist-get (xide-remote--agent boss) :resumable) t))
         (should (equal (mapcar (lambda (n) (plist-get (xide-remote--agent (funcall named n)) :verdict))
                                '("good" "bad" "silent"))
                        '("pass" "fail" :null)))
         (should (string-match-p "pass" (xide-lead--checks boss)))
         (should-not (xide-agent-resumable-p new))
         (should-not (xide-agent-messages new))
         (should (= reads 0))
         ;; saved without having been read: its history stays as it is
         (let ((old (funcall bytes (funcall log boss)))
               (inode (lambda () (file-attribute-inode-number (file-attributes (funcall log boss)))))
               (was nil))
           (setf (xide-agent-name boss) "chief")
           (funcall reload)
           (setq boss (funcall named "chief"))
           (should (equal (funcall bytes (funcall log boss)) old))
           (should (eq (xide-agent-verdict (funcall named "bad")) 'fail))
           (should (= reads 0))
           ;; read once, then kept; what is said next is added to it
           (should (equal (funcall texts boss) '("do it" "half of it")))
           (funcall say boss "go on")
           (should (= reads 1))
           (setq was (funcall inode))
           (xide-agent-save boss)
           (should (string-prefix-p old (funcall bytes (funcall log boss))))
           ;; (not written anew)
           (should (equal (funcall inode) was)))
         (funcall reload)
         (setq reads 0 boss (funcall named "chief"))
         ;; also when the first thing in this session is to say something
         (funcall say boss "and on")
         (should (equal (funcall texts boss) '("do it" "half of it" "go on" "and on")))
         (should (= reads 1))
         ;; what a check says next counts, not the verdict saved with it
         (let ((good (funcall named "good")))
           (funcall say good "again" "VERDICT: FAIL")
           (should (eq (xide-agent-verdict good) 'fail)))
         ;; emptied without having been read
         (setf (xide-agent-messages (funcall named "silent")) nil)
         (funcall reload)
         (should-not (xide-agent-messages (funcall named "silent")))
         (should (eq (xide-agent-verdict (funcall named "good")) 'fail))
         ;; saved by an XIDE that did not keep the verdicts: read once for all
         (let* ((bad (funcall named "bad")) (file (xide--agent-file bad)))
           (setq xide--agents nil)
           (let ((pl (xide-read-sexp file)))
             (cl-remf pl :verdict)
             (xide-write-sexp file pl))
           (xide-agent-load-all home)
           (setq reads 0 xide--dirty-agents nil bad (funcall named "bad"))
           (should (eq (xide-agent-verdict bad) 'fail))
           (should (eq (xide-agent-verdict bad) 'fail))
           (should (= reads 1))
           (should (memq bad xide--dirty-agents))
           (funcall reload)
           (setq reads 0)
           (should (eq (xide-agent-verdict (funcall named "bad")) 'fail))
           (should (= reads 0)))
         ;; Emacs closed in the middle of its turn: the calls get an answer
         (setq boss (funcall named "chief"))
         (setf (xide-agent-status boss) 'working
               (xide-agent-queue boss) (list (list :id "t1" :name "bash" :input nil)))
         (funcall reload)
         (setq boss (funcall named "chief"))
         (should (eq (xide-agent-status boss) 'stopped))
         (should (equal (funcall texts boss) '("do it" "half of it" "go on" "and on" nil)))
         (should (equal (plist-get (car (plist-get (car (last (xide-agent-messages boss))) :results)) :id) "t1")))))))

(ert-deftest xide-test-url-parts ()
  (require 'url-parse)
  (dolist (url '("https://api.anthropic.com" "https://API.Example.com/v1" "http://localhost:11434/v1"
                 "http://[::1]:99/x" "https://u:p@h.example:8443/v1?x=1#y" "https://u@h.example"
                 "https://h.example:/v1" "https://h.example?x" "https://h.example#x"
                 "" "api.example.com/v1" "localhost:11434/v1"))
    (let ((u (url-generic-parse-url url)))
      (should (equal (xide-url-parts url)
                     (and (url-type u) (url-host u)
                          (list (url-type u) (url-host u)
                                (and (url-portspec u) (number-to-string (url-portspec u)))))))))
  (should-not (xide-url-parts nil)))

;; The providers are asked for your credit once you look at the panel that
;; shows it, not each time XIDE opens: that looks up all your keys.
(ert-deftest xide-test-credit-when-looked-at ()
  (xide-test--with-env
   (let ((asks (lambda () (seq-count (lambda (tm) (eq (timer--function tm) #'xide-refresh-all-balances))
                                     timer-idle-list))))
     (xide--setup)
     (should (= (funcall asks) 0))
     (dotimes (_ 2) (with-temp-buffer (xide-models--render)))
     (should (= (funcall asks) 1)))))

;; Loading XIDE brings in little of Emacs: what only some need waits for them.
(ert-deftest xide-test-loads-little ()
  (with-temp-buffer
    (let ((process-environment (cons "XIDE_RELAY=" process-environment)))
      (should (equal 0 (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                     "-Q" "--batch" "-L" (file-name-directory (locate-library "xide")) "-l" "xide" "--eval"
                                     "(princ (list 'loaded (seq-filter #'featurep '(auth-source eieio json url-parse url-vars diff-mode vc smerge-mode comint tramp)) gc-cons-threshold))"))))
    (should (string-match-p (format "(loaded nil %d)" (default-toplevel-value 'gc-cons-threshold))
                            (buffer-string)))))

;; While an agent works its state is written at most every
;; `xide-agent-save-interval' seconds; the end of its turn at once.
(ert-deftest xide-test-agent-ids ()
  "No two agents have one id, also of those made in the same second.
\(One with the id of its parent was its own subagent: Emacs hung for good.)"
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (xide-agent--id-digits nil)
          (new (lambda (name &optional parent)
                 (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a" :parent parent)))
          (at "20270101005204") a b c)
     (cl-letf (((symbol-function 'format-time-string) (lambda (&rest _) at))
               ((symbol-function 'random) (lambda (&optional _) 65533)))
       (setq a (funcall new "a") b (funcall new "b" (xide-agent-id a)) c (funcall new "c" (xide-agent-id b)))
       (should (equal (mapcar #'xide-agent-id (list a b c)) (mapcar (lambda (n) (concat at n)) '("-fffd" "-fffe" "-ffff"))))
       ;; nor one who has gone: its subagents would be the new one's
       (let ((gone (funcall new "gone")))
         (should (equal (xide-agent-id gone) (concat at "-0000")))
         (xide-agent-destroy gone)
         (should (equal (xide-agent-id (funcall new "new")) (concat at "-0001"))))
       ;; one that is taken, as by an agent saved by another Emacs, is passed over
       (setq xide-agent--id-digits 65531)
       (should (equal (xide-agent-id (funcall new "more")) (concat at "-fffc")))
       (should (equal (xide-agent-id (funcall new "most")) (concat at "-0000"))))
     (setf (xide-agent-cost a) 1.0 (xide-agent-cost b) nil (xide-agent-cost c) 0.25)
     (should (equal (xide-agent-descendants a) (list b c)))
     (should (= (xide-mission-cost a) 1.25))
     ;; one that was saved with its parent's
     (pcase-dolist (`(,parent ,kept) '(("x" nil) ("y" "y") (nil nil)))
       (should (equal (xide-agent-parent (xide-agent--from-plist (list :id "x" :name "x" :root repo :parent parent)))
                      kept))))))

(ert-deftest xide-test-save-while-working ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "busy" :root repo :provider 'mockant :model "mock-a"))
          (saved nil))
     (cl-letf (((symbol-function 'xide-agent-save) (lambda (ag) (push ag saved))))
       (let ((xide--dirty-agents (list a)) (xide--save-timer nil) (xide--save-wake nil))
         (setf (xide-agent-status a) 'working)
         (puthash a (float-time) xide--agent-saved)
         (xide-agent-save-dirty)
         (should-not saved)
         (should (memq a xide--dirty-agents))
         (should (timerp xide--save-wake))
         (cancel-timer xide--save-wake)
         (setq xide--save-wake nil)
         ;; written long ago: now
         (puthash a (- (float-time) 60) xide--agent-saved)
         (xide-agent-save-dirty)
         (should (equal saved (list a)))
         (should-not xide--dirty-agents)
         ;; done: at once
         (setq saved nil xide--dirty-agents (list a))
         (setf (xide-agent-status a) 'done)
         (puthash a (float-time) xide--agent-saved)
         (xide-agent-save-dirty)
         (should (equal saved (list a))))))))

;; Claude Code's stream: a line may come in several reads, and several
;; lines in one; long tool output keeps its start and end.
(ert-deftest xide-test-cc-stream-lines ()
  (let* ((a (xide-agent--create :id "t" :name "t"))
         (seen nil)
         (line (lambda (n) (json-serialize `((type . "n") (n . ,n))))))
    (cl-letf (((symbol-function 'xide-cc--event) (lambda (_ ev) (push (alist-get 'n ev) seen))))
      (let ((l1 (funcall line 1)) (l2 (funcall line 2)) (l3 (funcall line 3)))
        (xide-cc--filter a (substring l1 0 5))
        (xide-cc--filter a (substring l1 5 9))
        (should-not seen)
        (xide-cc--filter a (concat (substring l1 9) "\n\n  \n" l2 "\n" (substring l3 0 3)))
        (should (equal (reverse seen) '(1 2)))
        (xide-cc--filter a (concat (substring l3 3) "\n"))
        (should (equal (reverse seen) '(1 2 3)))
        (should-not (xide-cc--get a :buf))))
    ;; "Feature: ..." labels are found across pieces; long lines are not kept
    (cl-letf (((symbol-function 'xide-agent--emit) #'ignore))
      (dolist (s '("Intro text that is long " "and goes on.\n**Feat" "ure:** Login page\nmore"))
        (xide-cc--text a s))
      (should (equal (xide-cc--get a :feature) "Login page"))
      (should (eq (xide-cc--get a :line) 'skip))
      (should (equal (xide-agent-text-so-far a)
                     "Intro text that is long and goes on.\n**Feature:** Login page\nmore")))
    (let* ((xide-claude-result-keep 40)
           (c (xide-cc--clip (concat (make-string 100 ?a) (make-string 100 ?z)))))
      (should (string-prefix-p (concat (make-string 10 ?a) "\n") c))
      (should (string-suffix-p (concat "\n" (make-string 30 ?z)) c))
      (should (string-match-p "160 characters left out" c))
      (should (equal (xide-cc--clip "short") "short")))))

;; Streamed text is put in the transcript in batches; any other event
;; puts what streamed before it first.
(ert-deftest xide-test-chat-stream-batches ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-chat-stream-delay 0.05)
          (a (xide-agent-create :name "batch" :root repo :provider 'mockant :model "mock-a"))
          (emit (lambda (&rest args) (apply #'xide-agent--emit a args))))
     (with-current-buffer (xide-chat-buffer a)
       (funcall emit 'user "go")
       (funcall emit 'text "first ")
       (funcall emit 'text "words\n")
       (should-not (string-match-p "first words" (buffer-string)))
       (funcall emit 'tool-call (list :id "1" :name "read_file" :input '((path . "zz.py"))))
       (should (string-match-p "first words\\(.\\|\n\\)*zz\\.py" (buffer-string)))
       (funcall emit 'text "more text\n")
       (should (xide-test--wait (lambda () (string-match-p "more text" (buffer-string))) 2))))))

;; A long history is drawn again from near its end; the rest on request.
(ert-deftest xide-test-chat-replay-limit ()
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (xide-chat-replay-limit 6)
          (a (xide-agent-create :name "long-history" :root repo :provider 'mockant :model "mock-a")))
     (when-let* ((b (xide-chat--find a))) (kill-buffer b))
     (setf (xide-agent-messages a)
           (cl-loop for i below 10
                    append (list (list :role 'user :text (format "question %d" i))
                                 (list :role 'assistant :text (format "answer %d" i))))
           (xide-agent-status a) 'done)
     (let ((b (xide-chat-buffer a)))
       (with-current-buffer b
         ;; the last three turns, under a line for the 14 messages before them
         (should (string-match-p "14 earlier messages" (buffer-string)))
         (should (string-match-p "question 7" (buffer-string)))
         (should-not (string-match-p "question 6" (buffer-string)))
         (goto-char (point-min))
         (search-forward "earlier messages")
         (should (eq (get-text-property (point) 'keymap) xide-chat-earlier-map))
         (call-interactively #'xide-chat-show-earlier))
       (should-not (buffer-live-p b))
       (with-current-buffer (xide-chat-buffer a)
         (should (equal (buffer-name) "*xide: long-history*"))
         (should (string-match-p "question 0\\(.\\|\n\\)*answer 9" (buffer-string)))
         (should-not (string-match-p "earlier messages" (buffer-string))))))))

;;;; Agents at work leave Emacs alone

(defconst xide-test--terminal
  "import fcntl, os, pty, select, struct, termios
master, slave = pty.openpty()
fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 160, 0, 0))
print(os.ttyname(slave), flush=True)
while master in select.select([master, 0], [], [])[0]: os.read(master, 65536)"
  "A terminal, in Python: says its name, then reads what is written to it.
It is a process of its own, for one that nobody reads fills up, and then
Emacs waits for good.  It ends with the Emacs that started it.")

(defmacro xide-test--with-terminal (&rest body)
  "BODY in a frame of a terminal of its own, 160 columns by 40 lines.
In the frame that a batch Emacs has, no text is ever in sight."
  `(let* ((name "") (before (selected-frame)) (frame nil)
          (terminal (ignore-errors
                      (make-process :name "terminal" :command (list "python3" "-c" xide-test--terminal)
                                    :connection-type 'pipe :noquery t
                                    :filter (lambda (_ text) (setq name (concat name text)))))))
     (skip-unless (and terminal (xide-test--wait (lambda () (string-suffix-p "\n" name)))))
     (unwind-protect
         (progn
           (setq frame (make-frame (list '(window-system) (cons 'tty (string-trim name)) '(tty-type . "vt100"))))
           (select-frame frame)
           ,@body)
       (when (frame-live-p before) (select-frame before))
       (when (frame-live-p frame) (delete-frame frame))
       (delete-process terminal))))

(defmacro xide-test--with-layout (&rest body)
  "BODY with REPO, agent A selected in it, and the classic layout on screen."
  `(let* ((repo (xide-test--repo))
          (xide-theme nil) (xide-frame-style nil)
          (a (xide-agent-create :name "busy" :root repo :provider 'mockant :model "mock-a")))
     (delete-other-windows)
     (unwind-protect
         (progn (xide) (xide-select-agent a) (xide--flush) ,@body)
       (xide-quit)
       (delete-other-windows))))

(ert-deftest xide-test-windows-of-the-cockpit ()
  "The console splits with its input box; copies of the windows are known."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-style 'cockpit) (xide-theme nil) (xide-frame-style nil) (repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (file (find-file-noselect (expand-file-name "hello.py" repo)))
           (names (lambda ()
                    (sort (mapcar (lambda (w)
                                    (cond ((window-parameter w 'xide-panel) (symbol-name (window-parameter w 'xide-panel)))
                                          ((window-live-p (window-parameter w 'xide-dock-of)) "box")
                                          (t (buffer-name (window-buffer w)))))
                                  (window-list nil 'no-mini))
                          #'string<)))
           (cockpit '("agents" "box" "chat" "hud")))
      (delete-other-windows)
      (switch-to-buffer file)
      (unwind-protect
          (progn
            (xide repo)
            (xide-select-agent a)
            (xide-focus-chat)
            (redisplay)
            (should (equal (funcall names) cockpit))
            ;; C-x 3 and C-x 2 in the input box: the file beside or below both
            (dolist (key '("C-x 3" "C-x 2"))
              (let* ((box (selected-window)) (chat (window-parameter box 'xide-dock-of))
                     (new (call-interactively (key-binding (kbd key)))))
                (should (eq (selected-window) box))
                (should (eq (window-buffer new) file))
                (should (equal (funcall names) (sort (cons (buffer-name file) (copy-sequence cockpit)) #'string<)))
                (should (= (window-total-width box) (window-total-width chat)))
                (if (equal key "C-x 3")
                    (should (= (window-total-height new) (+ (window-total-height box) (window-total-height chat))))
                  (should (equal (list (window-left-column new) (window-total-width new))
                                 (list (window-left-column box) (window-total-width box)))))
                (delete-window new)
                (redisplay)))
            ;; copies of the windows, made as `tab-duplicate' does: one box, all panels
            (let ((ignore-window-parameters t) (window--sides-inhibit-check t))
              (window-state-put (window-state-get)))
            (redisplay)
            (should (equal (funcall names) cockpit))
            (should (window-live-p (xide-chat-dock-window (xide--panel-window 'chat))))
            ;; as they were before, with a box that had gone meanwhile
            (let ((before (current-window-configuration)) (box (xide-chat-dock-window (xide--panel-window 'chat))))
              (xide-chat-undock-all)
              (should (equal (funcall names) (remove "box" cockpit)))
              (set-window-configuration before)
              (should (equal (funcall names) cockpit))
              (should (eq box (xide-chat-dock-window (xide--panel-window 'chat)))))
            ;; one that XIDE does not know is no reason to stay
            (let ((w (split-window (xide-chat-dock-or-chat (xide--panel-window 'chat)) nil 'right)))
              (set-window-buffer w (xide-chat-input-buffer a))
              (set-window-dedicated-p w t))
            (xide-quit)
            (should-not (seq-some (lambda (w) (xide--own-buffer-p (window-buffer w))) (window-list nil 'no-mini))))
        (xide-quit)
        (delete-other-windows)
        (kill-buffer file))))))

(ert-deftest xide-test-small-frames ()
  "XIDE opens and closes in a frame of any size, split or not, without an error."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a")) (failed nil))
      (xide repo)
      (xide-select-agent a)
      (xide-quit)
      (dolist (style '(cockpit classic))
        (setq xide-style style xide--hidden-panels (xide--default-hidden-panels))
        (dolist (size '((160 . 40) (100 . 30) (80 . 24) (64 . 38) (50 . 12) (40 . 9)))
          (set-frame-size nil (car size) (cdr size))
          (dolist (split '(ignore split-window-right split-window-below))
            (delete-other-windows)
            (ignore-errors (funcall split))
            (condition-case err (xide) (error (push (list 'open style size split err) failed)))
            (redisplay)
            (condition-case err (xide-quit) (error (push (list 'leave style size split err) failed)))
            (when (seq-some (lambda (w) (or (window-parameter w 'xide-panel) (xide--own-buffer-p (window-buffer w))))
                            (window-list nil 'no-mini))
              (push (list 'left-over style size split) failed)))))
      (should-not failed)
      ;; Emacs may refuse to delete a window: one leaves all the same
      (xide)
      (cl-letf* ((n 0) (delete (symbol-function 'delete-window))
                 ((symbol-function 'delete-window)
                  (lambda (&optional w) (if (= 1 (cl-incf n)) (error "Deletion failed") (funcall delete w)))))
        (xide-quit)
        (should (> n 1)))
      (should-not (seq-some (lambda (w) (window-parameter w 'window-side)) (window-list nil 'no-mini)))
      (delete-other-windows)))))

(ert-deftest xide-test-chat-in-two-frames ()
  "C-x 5 2 in the input box: another frame with the chat, and a box under it.
Each box has edges and hints for its own width, and is as high as its text."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (xide-show-all-keys t)
           (repo (xide-test--repo)) (second nil) box
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (in (xide-chat-input-buffer a))
           (edges (lambda (&optional w)
                    (with-current-buffer in
                      (seq-filter (lambda (o) (and (overlay-get o 'xide-edge)
                                                   (or (null w) (memq (overlay-get o 'window) (list nil w)))))
                                  (overlays-in (point-min) (1+ (point-max)))))))
           (rows (lambda (w) ; of hints
                   (seq-count (lambda (c) (eq c ?\n))
                              (overlay-get (seq-find (lambda (o) (> (overlay-start o) 1)) (funcall edges w))
                                           'before-string))))
           (fits (lambda (w)
                   (with-current-buffer in
                     (= (window-body-height w t) (+ (xide-chat--text-height w) (xide-chat--top-edge-missed w))))))
           (focused (lambda (w) (with-selected-window w (xide-ui-focused-p)))))
      (xide repo)
      (xide-select-agent a)
      (xide-focus-chat)
      (redisplay)
      (setq box (selected-window))
      (should (eq (window-buffer box) in))
      (should (= (length (funcall edges)) 2))
      (should (funcall focused (window-parameter box 'xide-dock-of)))
      (unwind-protect
          (progn
            ;; (in batch mode Emacs 31 crashes when it makes a frame for a
            ;; buffer that shows a face as another one, as XIDE's do)
            (setq second (with-current-buffer "*scratch*" (make-frame)))
            (set-window-buffer (frame-root-window second) in)
            (select-frame second)
            (redisplay)
            (let* ((its (frame-selected-window second)) (chat (window-parameter its 'xide-dock-of)))
              (should (eq (window-buffer its) in))
              (should (eq (window-buffer chat) (xide-chat-buffer a)))
              (should (= (length (window-list second 'nomini)) 2))
              (set-window-buffer (split-window (window-parent its) 40 'right) "*scratch*")
              (redisplay)
              (should (funcall focused chat))
              (should-not (funcall focused (window-parameter box 'xide-dock-of)))
              (should-not (with-current-buffer in (xide-chat--composing-p)))
              (insert "one\ntwo\nthree")
              (with-current-buffer in (xide-chat--refresh-composer))
              (should (= (length (funcall edges)) 4))
              (dolist (w (list box its))
                (should (= (length (funcall edges w)) 2))
                (should (funcall fits w)))
              (should (> (funcall rows its) (funcall rows box)))
              ;; drawn again for a window that it was not drawn for
              (should (equal (mapcar #'car (buffer-local-value 'xide-chat--box-room in)) (list its box)))
              (delete-frame second)
              (setq second nil)
              (with-current-buffer in (xide-chat--refresh-composer))
              (should (= (length (funcall edges)) 2))
              (should-not (seq-some (lambda (o) (overlay-get o 'window)) (funcall edges)))
              (should (funcall fits box))))
        (when (frame-live-p second) (delete-frame second))
        (xide-quit)
        (delete-other-windows))))))

(defun xide-test--windows-add-up (&optional w)
  "W (default: the root window) is as large as what is in it, all the way down.
Emacs crashes in a terminal where it is not."
  (let* ((w (or w (frame-root-window))) (down (window-top-child w))
         (c (or down (window-left-child w))) (sum 0) (ok t))
    (while c
      (cl-incf sum (if down (window-total-height c) (window-total-width c)))
      (setq ok (and ok (xide-test--windows-add-up c)
                    (if down (= (window-total-width c) (window-total-width w))
                      (= (window-total-height c) (window-total-height w))))
            c (window-next-sibling c)))
    (and ok (or (zerop sum) (= sum (if down (window-total-height w) (window-total-width w)))))))

(defmacro xide-test--with-cockpit (&rest body)
  "BODY in the cockpit, in a terminal: agent A, its input BOX selected.
CHAT is the window above that, IN and OUT are the buffers in the two,
MINE is one of yours, and (KEY \"C-x 0\") does what that key does."
  `(xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (in (xide-chat-input-buffer a)) (out (xide-chat-buffer a))
           (mine (find-file-noselect (expand-file-name "hello.py" repo))) chat box
           (key (lambda (k)
                  (setq last-command this-command this-command (key-binding (kbd k)))
                  (prog1 (call-interactively this-command) (redisplay)))))
      (delete-other-windows)
      (switch-to-buffer mine)
      (unwind-protect
          (progn
            (xide repo) (xide-select-agent a) (xide-focus-chat) (redisplay)
            (setq box (selected-window) chat (window-parameter box 'xide-dock-of))
            (should (equal (list (window-buffer box) (window-buffer chat)) (list in out)))
            ;; (in batch mode Emacs 31 crashes when it makes a frame for a
            ;; buffer that shows a face as another one, as XIDE's do)
            (dolist (b (buffer-list)) (with-current-buffer b (kill-local-variable 'face-remapping-alist)))
            ,@body)
        (xide-quit)
        (delete-other-windows)
        (kill-buffer mine)))))

;; A line of Chinese ended only at a blank: "5." stood alone on its line, for
;; the sentence behind it did not fit there.
(ert-deftest xide-test-chinese-fills-its-lines ()
  "A line ends after any Chinese character in the chat and its box, but not
before a comma."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a")))
     (dolist (buffer (list (xide-chat-buffer a) (xide-chat-input-buffer a)))
       (with-current-buffer buffer
         (should (and word-wrap word-wrap-by-category))
         (dolist (c (string-to-list "补上，、；。")) (should (aref (char-category-set c) ?|)))
         (dolist (c (string-to-list "，、；。")) (should (aref (char-category-set c) ?>))))))))

;; Line numbers in every card pushed its right edge out of the window, and a
;; ruler ran down the chat.
(ert-deftest xide-test-modes-for-your-files ()
  "What you turn on for the files you edit keeps off XIDE's own buffers."
  (xide-test--with-env
   (let* ((modes '(global-display-line-numbers-mode global-display-fill-column-indicator-mode
                   global-visual-line-mode))
          (turn (lambda (arg) (dolist (m modes) (funcall m arg))))
          (blanks (default-value 'show-trailing-whitespace))
          (hook (lambda () (display-line-numbers-mode 1) (setq show-trailing-whitespace t)))
          (text-mode-hook (list hook)) (special-mode-hook (list hook))
          (own (lambda ()
                 (let ((all (seq-filter (lambda (b) (string-prefix-p "*xide" (buffer-name b))) (buffer-list))))
                   (should (> (length all) 3))
                   (dolist (b all)
                     (with-current-buffer b
                       (should-not (or display-line-numbers display-fill-column-indicator
                                       show-trailing-whitespace))
                       ;; the chat and its box wrap, where there is room
                       (if (derived-mode-p 'xide-chat-mode 'xide-chat-input-mode)
                           (should (equal (list visual-line-mode truncate-lines truncate-partial-width-windows)
                                          '(t nil 22)))
                         (should-not visual-line-mode)
                         (should truncate-lines))))))))
     (unwind-protect
         (progn
           (setq-default show-trailing-whitespace t)
           (funcall turn 1)
           (xide-test--with-cockpit
            (funcall own)
            (funcall turn -1)
            (funcall own)
            ;; turned on while XIDE is there
            (funcall turn 1)
            (funcall own)
            (with-current-buffer mine
              (should (and display-line-numbers display-fill-column-indicator visual-line-mode
                           show-trailing-whitespace)))
            ;; the windows are looked after without an error
            (xide-ui--wrap-frame frame)
            (with-current-buffer in
              (run-hook-with-args 'pre-redisplay-functions box)
              (should make-cursor-line-fully-visible)
              ;; your own word on it counts
              (let ((this-command 'visual-line-mode))
                (call-interactively this-command)
                (should-not visual-line-mode)
                (run-hook-with-args 'pre-redisplay-functions box)
                (call-interactively this-command)
                (should visual-line-mode)
                (run-hook-with-args 'pre-redisplay-functions box)))
            ;; no spell checker goes over what comes in
            (should-not (provided-mode-derived-p 'xide-chat-mode 'text-mode))
            (with-current-buffer out (should (eq (char-syntax ?') ?w)))
            ;; a terminal has as many columns as its programs think
            (with-temp-buffer
              (text-mode)
              (should display-line-numbers)
              (xide-terminal--setup temporary-file-directory)
              (should-not (or display-line-numbers visual-line-mode)))))
       (funcall turn -1)
       (setq-default show-trailing-whitespace blanks)))))

;; The edges of cards came out as `$$' there, and the chat, its tables and
;; the fleet beside it stood askew.
(ert-deftest xide-test-signs-in-a-chinese-locale ()
  "In a Chinese locale XIDE's rows are as wide as in any other.
Emacs then has ─ │ ● … two columns wide; terminals draw them in one."
  (let ((plain nil))
    (dolist (locale '(nil zh_CN))
      (unwind-protect
          (xide-test--with-env
           (when locale (use-cjk-char-width-table locale))
           (xide-test--with-cockpit
            (xide-agent--emit a 'user "“这个” …")
            (xide-agent--emit a 'text "好 — 看：\n\n| 文件 | b |\n|---|---|\n| → … | × 1 |\n\n● 完\n")
            (xide-agent--emit a 'status 'done nil)
            (xide-chat--flush-text a)
            (xide--flush)
            (redisplay)
            (let ((rows (mapcar (lambda (w)
                                  (with-selected-window w
                                    (goto-char (point-min))
                                    (let ((wide (list major-mode)))
                                      (while (not (eobp))
                                        (push (car (window-text-pixel-size w (point) (line-end-position))) wide)
                                        (forward-line 1))
                                      (nreverse wide))))
                                (delq box (window-list frame 'no-mini)))))
              (should (> (length rows) 2))
              (if locale (should (equal rows plain)) (setq plain rows)))
            (with-current-buffer in (should (= (string-width "“好” ……") 7)))
            ;; your own files are as Emacs has them
            (with-current-buffer mine (should (= (string-width "─") (if locale 2 1))))
            (with-temp-buffer
              (xide-mission-goal-mode)
              (should (= (string-width "─") 1)))))
        (use-default-char-width-table)))))

;; In a container, or over some ssh logins, no locale is set.  Emacs then took
;; the terminal for an ASCII one: every ─ came out as \u2500 or ?.
(ert-deftest xide-test-terminal-without-a-locale ()
  "A terminal that nothing is known of is written and read in UTF-8 by XIDE.
One of another encoding stays so, and each is given back as it was."
  (xide-test--with-env
   (with-environment-variables (("LC_ALL" nil) ("LC_CTYPE" nil) ("LANG" nil))
     (let* ((default-terminal-coding-system nil) (default-keyboard-coding-system nil) (keyboard-coding-system nil)
            (xide-theme nil) (xide-frame-style nil) (repo (xide-test--repo))
            (now (lambda () (list (terminal-coding-system) (keyboard-coding-system) (nth 2 (current-input-mode)))))
            ;; what Emacs gives a new terminal
            (new (lambda () (list default-terminal-coding-system default-keyboard-coding-system keyboard-coding-system)))
            (plain '(nil no-conversion nil)) (utf-8 '(utf-8-unix utf-8-unix 0)))
       (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a")
       (xide-test--with-terminal
        (let ((first frame) (for-new (funcall new)))
          (should (equal (funcall now) plain))
          (xide repo)
          (should (equal (funcall now) utf-8))
          ;; one that comes later, with emacsclient say
          (xide-test--with-terminal
           (should (equal (funcall now) utf-8))
           (should (equal (funcall new) for-new))
           ;; what the programs in XIDE's terminal write
           (with-temp-buffer
             (let ((locale-coding-system nil))
               (xide-terminal--setup temporary-file-directory)
               (should (eq locale-coding-system 'utf-8-unix))))
           (with-selected-frame first (xide-quit))
           (should (equal (funcall now) plain)))
          (should (equal (funcall now) plain))
          (should (equal (funcall new) for-new))
          (xide-test--with-terminal (should (equal (funcall now) plain)))
          ;; yours to choose, before or meanwhile
          (let ((default-terminal-coding-system nil)) (set-terminal-coding-system 'latin-1-unix))
          (xide repo)
          (should (eq (terminal-coding-system) 'latin-1-unix))
          (xide-quit)
          (should (eq (terminal-coding-system) 'latin-1-unix))
          (let ((default-terminal-coding-system nil)) (set-terminal-coding-system nil))
          (xide repo)
          (should (equal (funcall now) utf-8))
          (let ((default-terminal-coding-system nil)) (set-terminal-coding-system 'latin-1-unix))
          (xide-quit)
          (should (eq (terminal-coding-system) 'latin-1-unix))))))))

(ert-deftest xide-test-chat-window-closes ()
  "C-x 0 in a second window with the chat, or in the box there, closes both.
Emacs did not (\"Deletion failed\"), or counted the lines wrong, and
then a terminal crashed: a box keeps its height."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((home (length (window-list nil 'nomini)))
          (chats (lambda () (seq-filter (lambda (w) (eq (window-buffer w) out)) (window-list nil 'nomini)))))
      (dolist (from-box '(nil t))
        ;; the same chat three times: one above the other in the right half
        (select-window box)
        (let* ((right (funcall key "C-x 3")) (below (split-window right nil 'below)))
          (dolist (w (list right below)) (set-window-buffer w out))
          (redisplay)
          (should (= (length (window-list nil 'nomini)) (+ home 4)))
          (should (xide-test--windows-add-up))
          (dolist (n '(2 1))
            (let ((w (car (last (sort (remq chat (funcall chats))
                                      (lambda (a b) (< (window-top-line a) (window-top-line b))))))))
              (select-window w)
              (when from-box (select-window (xide-chat-dock-window w)))
              (funcall key "C-x 0")
              (should-not (window-live-p w))
              (should (= (length (funcall chats)) n))
              (should (= (length (window-list nil 'nomini)) (+ home (* 2 (1- n)))))
              (should (xide-test--windows-add-up))))
          ;; back where one types
          (should (eq (selected-window) box))))
      ;; the cockpit's own stay
      (dolist (w (list box chat)) (select-window w) (funcall key "C-x 0"))
      (should (= (length (window-list nil 'nomini)) home))
      ;; (also when something else goes that says it is the chat's box)
      (select-window box)
      (let ((copy (funcall key "C-x 3")))
        (set-window-parameter copy 'xide-dock-of chat)
        (xide-chat-undock copy)
        (should-not (window-live-p copy))
        (should (eq (xide-chat-dock-window chat) box)))
      ;; and so do the two where there is nothing else
      (let ((second (make-frame)))
        (unwind-protect
            (progn
              (set-window-buffer (frame-root-window second) out)
              (select-frame second)
              (redisplay)
              (let ((d (xide-chat-dock-window (frame-first-window second))))
                (select-window d)
                (should-error (funcall key "C-x 0"))
                (redisplay)
                (should (eq (window-buffer) in))
                (should (equal (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window))) (list out in)))))
          (select-frame frame)
          (delete-frame second)))))))

(ert-deftest xide-test-box-shows-what-you-write ()
  "A text higher than the input box: its lines down to the one you write.
When that one was still empty it was the only one in sight."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((lines (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
           (press (lambda (k)
                    (funcall key k)
                    (run-hooks 'post-command-hook)
                    (redisplay)
                    (should (pos-visible-in-window-p (point) box))
                    (should (> (window-body-height box) 9))
                    ;; (below its last line there are the hints, in three rows)
                    (should (<= 0 (- (window-body-height box)
                                     (- (1+ (line-number-at-pos (point-max))) (line-number-at-pos (window-start box))))
                                3)))))
      (dolist (text (list lines (concat lines "\n")))
        (kill-new text)
        ;; the second time the box is as high as it gets already
        (dolist (k '("C-y" "C-y" "RET" "RET")) (funcall press k)))))))

(ert-deftest xide-test-box-takes-lines-as-typed ()
  "RET in the input box: no blank before the new line, its own indentation later.
\"  \" of the prompt was taken for the indentation of the first line."
  (xide-test--with-env
   (xide-test--with-cockpit
    (electric-indent-mode 1)
    (insert "def f():")
    (funcall key "RET")
    (insert "    return 1")
    (funcall key "RET")
    (insert "x")
    (should (equal (xide-chat--input-text) "def f():\n    return 1\n    x")))))

(ert-deftest xide-test-box-up-from-the-end ()
  "<up> from the end of a text stays in its column, <down> comes back to it.
Emacs took the column from where the hints below the text end."
  (xide-test--with-env
   (xide-test--with-cockpit
    (insert "one and two\nthree and four\nfive six")
    (redisplay)
    (let ((hints (lambda () (overlay-get xide-chat--bottom-ov 'before-string))) (emacs (symbol-function 'previous-line))
          (seen nil))
      ;; (in batch mode Emacs finds the column without looking at the screen)
      (cl-letf (((symbol-function 'previous-line)
                 (lambda (&rest _) (interactive) (push (funcall hints) seen) (call-interactively emacs))))
        (funcall key "<up>")
        (should (equal seen '(nil)))
        ;; (for the next key it was Emacs's command, which keeps the column)
        (should (eq this-command 'previous-line))
        (should (equal (list (line-number-at-pos) (current-column)) '(2 8)))
        (should (funcall hints))
        (save-excursion (funcall key "<up>"))
        (should (car seen))))
    (funcall key "<down>")
    (should (eobp))
    ;; what is below the text is there again
    (should (string-match-p "Send" (overlay-get xide-chat--bottom-ov 'before-string))))))

(ert-deftest xide-test-box-in-two-widths ()
  "One input box in two windows: it is as high as its text needs in each."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((right (funcall key "C-x 3")) (second nil)
           (high (lambda () (run-hooks 'post-command-hook) (redisplay)
                   (mapcar #'window-body-height (list box second)))))
      (set-window-buffer right out)
      (redisplay)
      (setq second (xide-chat-dock-window right))
      (window-resize right -12 t)
      (select-window box)
      (should (< (window-body-width second) (- (window-body-width box) 20)))
      (xide-chat--refresh-composer)
      (let ((empty (funcall high)))
        (insert "some")
        (should (equal (funcall high) empty))
        ;; a text that is one row here, and two there
        (insert (apply #'concat (make-list (/ (window-body-width second) 5) " word")))
        (should (equal (funcall high) (list (car empty) (1+ (cadr empty)))))
        ;; a letter that needs no row costs no drawing of the box
        (insert "s")
        (should-not xide-chat--composer-timer)
        (delete-region xide-chat--input (point-max))
        (should (equal (funcall high) empty)))))))

(ert-deftest xide-test-box-empty-last-line ()
  "The cursor on an empty last line of the box stands where its text begins.
Such a line has no character that could have the prefix of the others."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((blank (lambda ()             ; what stands before the cursor there
                   (let* ((s (overlay-get xide-chat--bottom-ov 'before-string)) (at (text-property-any 0 (length s) 'cursor t s)))
                     (pcase (and (> at 0) (get-text-property 0 'display s))
                       (`(when ,condition . "") (unless (eval condition) (substring-no-properties s 0 at)))
                       ('nil (substring-no-properties s 0 at)))))))
      (insert "one")
      (run-hooks 'post-command-hook)
      (should-not (funcall blank))
      (funcall key "RET")
      (run-hooks 'post-command-hook)
      (should (equal (funcall blank) (make-string (string-width (overlay-get xide-chat--text-ov 'line-prefix)) ?\s)))
      (insert "two")
      (should-not (funcall blank))))))

(ert-deftest xide-test-box-alone-with-its-chat ()
  "C-x 1 in an input box leaves it and the chat above it, in any window.
In a second frame the chat of another agent went, and you typed to that one."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((two (xide-agent-create :name "two" :root repo :provider 'mockant :model "mock-a"))
           (pair (list (xide-chat-buffer two) (xide-chat-input-buffer two)))
           (home (mapcar #'window-buffer (window-list nil 'nomini box)))
           (shown (lambda () (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window))))))
      (dolist (b pair) (with-current-buffer b (kill-local-variable 'face-remapping-alist)))
      ;; a second chat in the cockpit: what is beside goes, and the cockpit's own stays
      (let ((right (funcall key "C-x 3")))
        (set-window-buffer right (car pair))
        (redisplay)
        (select-window (xide-chat-dock-window right))
        (should (eq (window-buffer) (cadr pair)))
        (funcall key "C-x 1")
        (should (window-live-p right))
        (should (equal (window-buffer right) (car pair)))
        (should (equal (window-buffer) (cadr pair)))
        (should-not (window-parameter right 'no-delete-other-windows))
        (funcall key "C-x 0")
        (should (equal (mapcar #'window-buffer (window-list nil 'nomini box)) home)))
      ;; a second frame, with a file beside the chat; by its key, and by its name
      (dolist (close (list (lambda () (funcall key "C-x 1")) #'delete-other-windows))
        (let ((second (make-frame)))
          (unwind-protect
              (progn
                (set-window-buffer (frame-root-window second) (car pair))
                (select-frame second)
                (redisplay)
                (set-window-buffer (split-window (frame-root-window) nil 'right) mine)
                (redisplay)
                (should (equal (length (funcall shown)) 3))
                (select-window (xide-chat-dock-window (frame-first-window)))
                (funcall close)
                (redisplay)
                (should (equal (funcall shown) pair))
                (should (eq (window-buffer) (cadr pair)))
                (should (eq (window-parameter nil 'xide-dock-of) (frame-first-window))))
            (select-frame frame)
            (delete-frame second))))))))

(ert-deftest xide-test-new-frame-dresses-its-windows ()
  "The windows of a new frame get the edges that XIDE's buffers ask for.
Before Emacs 31 they have the frame's: a chat there had a scroll bar."
  (xide-test--with-env
   (xide-test--with-cockpit
    (should (memq #'xide-ui--dress-frame after-make-frame-functions))
    (with-current-buffer out (should xide-ui--remaps))
    ;; (a terminal has none of these edges: what counts is the call)
    (let ((file (split-window box nil 'right)) (dressed nil))
      (set-window-dedicated-p file nil)
      (set-window-buffer file mine)
      (cl-letf (((symbol-function 'set-window-buffer) (lambda (w buffer &rest _) (push (list w buffer) dressed))))
        (xide-ui--dress-frame frame))
      (should (member (list chat out) dressed))
      ;; yours is as you have it
      (should-not (assq file dressed))
      (delete-window file)))))

(ert-deftest xide-test-chat-reads-back ()
  "Scrolled back, be it by one notch, a chat stays where it is, at no cost.
Words that you marked in it and left are not marked any more once it goes
on: M-w copied everything that had come since."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((xide-chat-fold-long nil) (transient-mark-mode t) (n 0) (asked 0)
           (says (lambda (lines)
                   (dotimes (_ lines) (xide-agent--emit a 'text (format "line %d\n" (cl-incf n))))
                   (xide-chat--flush-text a)
                   (redisplay)))
           (at-end (lambda () (= (window-point chat) (with-current-buffer out (point-max)))))
           (mark-words (lambda ()
                         (select-window chat)
                         (goto-char (point-max))
                         (recenter -9)  ; (room for what comes)
                         (forward-line -3)
                         (push-mark (+ (point) 4) t t)
                         (redisplay)
                         (should (region-active-p)))))
      (funcall says 99)
      (should (funcall at-end))
      ;; a notch of the wheel: the last row is cut by the edge
      (with-selected-window chat (forward-line -3))
      (redisplay)
      (with-current-buffer out
        (should (xide-chat--follows-p chat))
        (cl-letf (((symbol-function 'pos-visible-in-window-p) (lambda (_ _ &optional partially) partially)))
          (should-not (xide-chat--follows-p chat))))
      ;; far back: what comes is put in without a look at the window
      (with-selected-window chat (goto-char (point-min)) (set-window-start nil (point-min)))
      (redisplay)
      (cl-letf (((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) (cl-incf asked) nil)))
        (funcall says 3))
      (should (= asked 0))
      (should (= (window-point chat) 1))
      ;; words marked in it: while you are there they stay, and so does the chat
      (funcall mark-words)
      (let ((words (list (point) (mark))))
        (funcall says 1)
        (should (equal (list (point) (mark)) words))
        ;; (in a prompt opened from there, too)
        (cl-letf (((symbol-function 'minibuffer-selected-window) (lambda () chat))
                  ((symbol-function 'selected-window) #'minibuffer-window))
          (funcall says 1))
        (with-current-buffer out (should (equal (list (window-point chat) (mark t)) words)))
        ;; (and when another window with this chat goes on)
        (select-window box)
        (let ((w (funcall key "C-x 3")))
          (set-window-buffer w out)
          (redisplay)
          (with-selected-window w (goto-char (point-max)) (recenter -9) (forward-line -1))
          (select-window chat)
          (redisplay)
          (funcall says 1)
          (should (= (window-point w) (point-max)))
          (should (equal (list (point) (mark)) words))
          (delete-window w)
          (redisplay)))
      ;; you left: it goes on, and nothing is marked
      (funcall mark-words)
      (select-window box)
      (redisplay)
      (funcall says 1)
      (should (funcall at-end))
      (with-current-buffer out
        (should-not (or mark-active (mark t)))
        ;; (a mark that no words end at yet stays)
        (set-marker (mark-marker) 9))
      (funcall says 1)
      (should (funcall at-end))
      (with-current-buffer out (should (= (mark t) 9)))))))

(ert-deftest xide-test-chat-in-a-window-put-back ()
  "After a prompt, or back in this tab, a chat goes on if it did before.
Emacs puts the windows back as they were, and the cursor where the end was
then: taken for reading back, the chat stood still from there on."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((xide-chat-fold-long nil) (n 0)
           (says (lambda (lines)
                   (dotimes (_ lines) (xide-agent--emit a 'text (format "line %d\n" (cl-incf n))))
                   (xide-chat--flush-text a)
                   (redisplay)))
           (at-end (lambda ()
                     (with-current-buffer out
                       (and (= (window-point chat) (point-max)) (xide-chat--end-in-sight-p chat))))))
      (funcall says 60)
      (dolist (in (list box chat))
        (select-window in)
        (should (funcall at-end))
        (let ((before (current-window-configuration)))
          (funcall says 30)
          (set-window-configuration before)
          (redisplay)
          (should (funcall at-end))
          (funcall says 2)
          (should (funcall at-end))))
      ;; one that you had scrolled back is as you left it
      (select-window box)
      (with-selected-window chat (goto-char (point-min)) (set-window-start nil (point-min)) (forward-line 3))
      (redisplay)
      (let ((before (current-window-configuration)) (was (list (window-start chat) (window-point chat))))
        (funcall says 5)
        (set-window-configuration before)
        (funcall says 1)
        (should (equal (list (window-start chat) (window-point chat)) was)))))))

(ert-deftest xide-test-chat-around-a-fold ()
  "A chat that ends with a folded reply goes on, also when you clicked in it.
A reply that gets long does not fold over what you are reading in it."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((n 0)
           (says (lambda (lines)
                   (dotimes (_ lines) (xide-agent--emit a 'text (format "line %d\n" (cl-incf n))))
                   (xide-chat--flush-text a)
                   (redisplay)))
           (fold (lambda ()
                   (with-current-buffer out
                     (seq-find (lambda (o) (overlay-get o 'xide-fold)) (overlays-in (1- (point-max)) (point-max))))))
           (at-end (lambda ()
                     (with-current-buffer out
                       (and (= (window-point chat) (point-max)) (xide-chat--end-in-sight-p chat))))))
      (dolist (ended '(nil t))
        (funcall says 30)
        (when ended (xide-agent--emit a 'assistant-end nil) (redisplay))
        (should (and (funcall fold) (not (overlay-get (funcall fold) 'xide-open))))
        (set-window-point chat (window-start chat))
        (redisplay)
        (funcall says 12)
        (should (funcall at-end))
        (xide-agent--emit a 'assistant-end nil))
      ;; you read line 15, then it gets long
      (setq n 0)
      (funcall says 20)
      (should-not (funcall fold))
      (select-window chat)
      (search-backward "line 15")
      (redisplay)
      (funcall says 20)
      (should (looking-at "line 15"))
      (should (pos-visible-in-window-p))
      (should (overlay-get (funcall fold) 'xide-open))
      (should-not (overlay-get (funcall fold) 'display))
      (xide-agent--emit a 'assistant-end nil)
      (should (overlay-get (funcall fold) 'xide-open))
      ;; nobody is there: as ever
      (goto-char (point-max))
      (select-window box)
      (redisplay)
      (funcall says 30)
      (should (overlay-get (funcall fold) 'display))))))

(ert-deftest xide-test-search-from-the-box-goes-on ()
  "C-r in the empty box, given up: the chat goes on if its end was in sight."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((isearch-lazy-highlight nil) (search-slow-speed -1))
      (dotimes (i 9) (xide-agent--emit a 'text (format "line %d\n" i)))
      (redisplay)
      ;; (the cursor above it, as after a notch of the wheel)
      (with-selected-window chat (forward-line -2))
      (redisplay)
      (let ((this-original-command #'isearch-backward)) (call-interactively #'xide-chat-input-search))
      (should (eq (selected-window) chat))
      (isearch-process-search-string "line 3" "line 3")
      (should (looking-at "line 3"))
      (should (eq (condition-case nil (isearch-cancel) (quit 'quit)) 'quit))
      (should (eq (selected-window) box))
      (should (= (window-point chat) (with-current-buffer out (point-max))))))))

(ert-deftest xide-test-marked-while-it-writes ()
  "What is marked in a chat does not disturb what is written to it.
Emacs asks for the marked words in the middle of a change."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((transient-mark-mode t) (select-active-regions t))
      (xide-agent--emit a 'user "go")
      (xide-agent--emit a 'text "see `this` and `that`\n\nthe **last** line has `code` and **more** of it")
      (xide-chat--flush-text a)
      (select-window chat)
      (goto-char (point-min))
      (search-forward "see `")
      (push-mark (+ (point) 4) t t)
      (should (equal (funcall region-extract-function nil) "this"))
      (xide-agent--emit a 'assistant-end (list :usage (list :in 1000 :out 20 :cache-read 0)))
      (xide-agent--emit a 'status 'done nil)
      (should (string-match-p "^✔ done · .*1.0k↑ 20↓" (buffer-string)))
      ;; the words that a change looked for are still known after it
      (string-match "b\\(c\\)" "abcd")
      (xide-chat--copied (point) (mark))
      (should (equal (match-data) '(1 3 2 3)))))))

(ert-deftest xide-test-viewer-in-a-terminal ()
  "In a terminal the viewer is a frame that covers all: what you close leaves
the cockpit as it was, and no frame behind."
  (xide-test--with-env
   (xide-test--with-cockpit
    (cl-letf* (((symbol-function 'xide-float-available-p) (lambda () xide-float-viewer))
               (frames (length (frame-list)))
               (layout (lambda () (mapcar (lambda (w) (list (window-buffer w) (window-edges w))) (window-list nil 'nomini box))))
               (home (funcall layout))
               (viewer (lambda () ; what is in it, if all of the screen is that
                         (let ((w (selected-window)))
                           (and (xide-float-live-p) (eq (tty-top-frame) (selected-frame)) (not (eq (selected-frame) frame))
                                (= (length (window-list nil 'nomini)) 1)
                                (equal (list (window-total-width w) (window-total-height w)) '(160 39))
                                (window-buffer w)))))
               (closed (lambda ()
                         (redisplay)
                         (should (eq (selected-window) box))
                         (should (eq (tty-top-frame) frame))
                         (should-not (xide-float-live-p))
                         (should (equal (funcall layout) home))
                         (should (xide-test--wait (lambda () (= (length (frame-list)) frames)))))))
      (dolist (close (list (lambda () (xide-float-close))
                           (lambda () (call-interactively #'quit-window))
                           (lambda () (kill-buffer "*shown*"))
                           (lambda () (funcall key "C-x 0"))
                           (lambda () (other-frame 1))
                           (lambda () (select-window box))))
        ;; (shown without the keyboard, it has that all the same: nothing
        ;; else is in sight)
        (dolist (noselect '(nil t))
          (xide-float-show (get-buffer-create "*shown*") "SHOWN" nil noselect)
          (redisplay)
          (should (eq (funcall viewer) (get-buffer "*shown*")))
          (funcall close)
          (funcall closed)))
      ;; your files and help open there as well, when a command shows them
      (funcall key "C-h e")
      (should (eq (funcall viewer) (messages-buffer)))
      (switch-to-buffer mine)
      (should (eq (funcall viewer) mine))
      (should (eq (key-binding "q") #'self-insert-command))
      ;; (it is over the cockpit, and no second one)
      (should (equal (xide--frames) (list frame)))
      ;; and then anything does
      (let ((this-command nil)) (display-buffer (get-buffer-create "*shown*")))
      (should (eq (funcall viewer) (get-buffer "*shown*")))
      (xide-float-close)
      (funcall closed)
      ;; what nobody asked for just now, or while you choose, is beside the console
      (dolist (how '(timer choosing))
        (cl-letf (((symbol-function 'active-minibuffer-window) (if (eq how 'choosing) #'minibuffer-window #'ignore)))
          (let* ((this-command (and (eq how 'choosing) 'find-file)) (w (display-buffer mine)))
            (should (eq (window-frame w) frame))
            (should-not (xide-float-live-p))
            (should (window-parameter w 'xide-beside))
            (delete-window w))))
      ;; you may leave it open; it is not what you see then
      (let ((xide-float-close-on-leave nil))
        (xide-float-show mine)
        (let ((f (selected-frame)))
          (select-frame frame)
          (redisplay)
          (should (frame-live-p f))
          (should-not (xide-float-live-p))
          (xide-float-show mine)
          (should (eq (funcall viewer) mine))
          (should (eq (selected-frame) f)))
        (xide-float-close))
      (funcall closed)
      ;; suspended, and resumed in a terminal of another size, Emacs tells
      ;; only the frame on top
      (dolist (size '((120 . 30) (160 . 40)))
        (xide-float-show mine)
        (set-frame-size nil (car size) (cdr size))
        (xide-float-close)
        (redisplay)
        (should (equal (cons (frame-width frame) (frame-height frame)) size))
        (should (xide-test--windows-add-up)))
      (funcall closed)
      ;; its frame goes with the one under it
      (let ((second (make-frame)))
        (select-frame second)
        (xide-float-show (get-buffer-create "*shown*") "SHOWN")
        (should (= (length (frame-list)) (+ frames 2)))
        (select-frame frame)
        (redisplay)
        (select-frame second)
        (xide-float-show (get-buffer-create "*shown*") "SHOWN")
        (let ((f (selected-frame)))
          (select-frame frame)
          (delete-frame second)
          (should-not (frame-live-p f))))
      (funcall closed)
      (kill-buffer "*shown*")))))

(ert-deftest xide-test-beside-the-chat ()
  "Without a viewer, what opens goes beside the console, which keeps its room:
on the right, or below where there would be two narrow strips.  Close it,
and its window goes too; one of yours is used, and stays."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((home (length (window-list nil 'nomini))) (b (get-buffer-create "*shown*"))
          (pair (lambda () (window-edges (window-parent chat)))))
      (should-not (xide-float-available-p))
      (dolist (cols '(160 80))
        (set-frame-size nil cols 40)
        (redisplay)
        (let ((before (funcall pair)))
          (dolist (close (list (lambda () (funcall key "q")) (lambda () (kill-buffer b)) (lambda () (funcall key "C-x 0"))))
            (setq b (get-buffer-create "*shown*"))
            (with-current-buffer b (special-mode))
            (xide-float-show b "SHOWN")
            (redisplay)
            (let ((w (selected-window)) (now (funcall pair)))
              (should (eq (window-buffer w) b))
              (should (= (length (window-list nil 'nomini)) (1+ home)))
              ;; (left top right bottom)
              (if (= cols 160)
                  (progn (should (equal (window-edges w) (list (nth 2 now) (nth 1 before) (nth 2 before) (nth 3 before))))
                         (should (< 40 (window-total-width w) (window-total-width chat))))
                (should (equal (window-edges w) (list (nth 0 before) (nth 3 now) (nth 2 before) (nth 3 before)))))
              (funcall close)
              (redisplay)
              (should-not (window-live-p w))
              (should (equal (funcall pair) before))
              (should (eq (selected-window) box))))))
      ;; you get back to where you opened it from
      (let ((fleet (get-buffer-window "*xide-agents*")))
        (select-window fleet)
        (xide-float-show b "SHOWN")
        (should (eq (window-buffer) b))
        (funcall key "q")
        (should (eq (selected-window) fleet))
        (select-window box))
      ;; not selected where nobody asks for that
      (setq b (get-buffer-create "*shown*"))
      (let ((w (xide--beside-chat b)))
        (should (eq (selected-window) box))
        (should (eq (window-buffer w) b))
        (with-selected-window w (previous-buffer))
        (should-not (xide--own-buffer-p (window-buffer w)))
        (delete-window w))
      (let ((w (xide--beside-chat b)) (this-command 'some-command))
        (with-selected-window w (bury-buffer))
        (should-not (window-live-p w)))
      ;; one that you gave to its buffer keeps that
      (let* ((w (xide--beside-chat b)) (more (get-buffer-create "*more*")) (other nil))
        (set-window-dedicated-p w t)
        (setq other (xide--beside-chat more))
        (should (window-live-p other))
        (should-not (eq other w))
        (should (and (eq (window-buffer w) b) (window-dedicated-p w)))
        (delete-window other)
        (delete-window w)
        (kill-buffer more))
      (bury-buffer b)
      ;; a window of yours
      (let ((w (funcall key "C-x 3")))
        (should (eq (window-buffer w) mine))
        (should (eq (xide-float-show b "SHOWN") w))
        (should (eq (selected-window) w))
        (funcall key "q")
        (should (eq (window-buffer w) mine))
        (funcall key "C-x 0"))
      ;; once you left XIDE, it is a window as any other
      (select-window (xide--beside-chat b))
      (xide-quit)
      (should (eq (window-buffer) b))
      (delete-other-windows)
      (bury-buffer)
      (should-not (eq (window-buffer) b))
      (kill-buffer b)))))

(ert-deftest xide-test-below-the-chat-in-a-low-frame ()
  "In a low terminal, too, what a timer shows - a warning - goes below the chat.
It took the window of the chat and its box, and with that the keyboard."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((shown (lambda () (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window)))))
          (pair (lambda () (list (window-edges chat) (window-edges box)))))
      (dolist (size '((80 . 40) (80 . 24) (80 . 18) (60 . 15) (60 . 12)))
        (set-frame-size nil (car size) (cdr size))
        (redisplay)
        (run-hooks 'post-command-hook)  ; (the box has its part of fewer lines)
        (redisplay)
        (let ((home (funcall shown)) (before (funcall pair)))
          (dolist (close '(quit-window kill-buffer))
            (let* ((this-command nil) (b (get-buffer-create "*told*"))
                   (w (display-buffer b '(nil (window-height . 3)))))
              (redisplay)
              (should (equal (funcall shown) (append home (list b))))
              (should (eq (window-next-sibling (window-parent chat)) w))
              (should (eq (selected-window) box))
              (should (eq (xide-chat-dock-window chat) box))
              ;; as high as was asked for, or as there is room
              (should (<= 2 (window-total-height w) (if (> (cdr size) 15) 4 3)))
              (should (<= (if (> (cdr size) 12) 2 1) (window-body-height chat)))
              (should (xide-test--windows-add-up))
              (if (eq close 'kill-buffer) (kill-buffer b)
                (with-selected-window w (quit-window)))
              (redisplay)
              (should (equal (funcall shown) home))
              (run-hooks 'post-command-hook)
              (redisplay)
              (should (equal (funcall pair) before))))))))))

(ert-deftest xide-test-your-window-stays-yours ()
  "A window of yours beside the console never goes to a buffer of XIDE's own by
itself - there it became a second input box - nor to one you keep out."
  (let ((no (generate-new-buffer "keep-out")))
    (unwind-protect
        (xide-test--with-env
         (xide-test--with-cockpit
          (xide-quit)
          (set-frame-parameter nil 'buffer-predicate (lambda (b) (not (eq b no))))
          (xide) (xide-focus-chat) (redisplay)
          (let ((w (call-interactively (key-binding (kbd "C-x 3")))) (seen nil))
            (select-window w)
            (dotimes (i 60)
              (pcase (% i 4)
                (0 (previous-buffer)) (1 (bury-buffer)) (2 (next-buffer))
                (_ (let ((b (get-buffer-create "*passing*")))
                     (set-window-buffer w b) (kill-buffer b))))
              (push (window-buffer w) seen))
            (should (> (length (seq-uniq seen)) 1))
            (should-not (seq-filter #'xide--own-buffer-p seen))
            (should-not (memq no seen))
            ;; one that you had there yourself
            (let ((own (get-buffer-create "*xide-notes*")))
              (set-window-buffer w own)
              (set-window-buffer w mine)
              (previous-buffer)
              (should (eq (window-buffer w) own))
              (kill-buffer own)))
          (xide-quit)
          (should-not (funcall (frame-parameter nil 'buffer-predicate) no))))
      (kill-buffer no))))

(ert-deftest xide-test-box-by-itself ()
  "An input box that a window of its own shows gets its chat above it, in a new
tab say, where the cursor comes from the box; one put back without what ties
it to its chat is that one's again."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((shown (lambda () (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window)))))
           (home (funcall shown))
           (tied (lambda (w) ; W is a chat's window, with its box below it
                   (let ((d (xide-chat-dock-window w)))
                     (and d (eq d (window-next-sibling w)) (eq (window-buffer d) in) (window-dedicated-p d)
                          ;; (the hints in two rows where it is narrow)
                          (= (window-total-height d) (if (< (window-body-width d) 42) 5 4)))))))
      ;; C-x t 2 and C-x t 0
      (tab-bar-new-tab)
      (redisplay)
      (should (equal (funcall shown) (list out in)))
      (should (funcall tied (frame-first-window)))
      (should (eq (window-buffer) in))
      (tab-bar-close-tab)
      (redisplay)
      (should (equal (funcall shown) home))
      (should (eq (window-buffer) in))
      (should (funcall tied (xide--panel-window 'chat)))
      ;; C-x b of it in a window of yours
      (setq box (selected-window))
      (let ((w (funcall key "C-x 3")))
        (set-window-buffer w in)
        (set-window-dedicated-p w t)    ; as in a tab from another frame
        (redisplay)
        (should (eq (selected-window) box))
        (should (funcall tied w))
        (should (= (length (window-list nil 'nomini)) (+ 2 (length home))))
        (delete-window w)
        (redisplay)
        (should (equal (funcall shown) home)))
      ;; two of them side by side: one beside a chat is not the one below it
      (let* ((w (funcall key "C-x 3")) (v (split-window w nil 'right)))
        (dolist (x (list w v)) (set-window-buffer x in))
        (redisplay)
        (dolist (x (list w v)) (should (funcall tied x)))
        (set-window-buffer v mine)
        (redisplay)
        (set-window-buffer v in)        ; (beside the chat and its box)
        (redisplay)
        (should (funcall tied v))
        (dolist (x (list v w)) (delete-window x))
        (redisplay)
        (should (equal (funcall shown) home)))
      ;; C-x 2 in the chat: the new window gets a box, and takes nobody's
      (let* ((c (xide--panel-window 'chat)) (its (xide-chat-dock-window c)) (w (split-window c nil 'below)))
        (redisplay)
        (should (eq (window-buffer w) out))
        (should (eq (xide-chat-dock-window c) its))
        (should (funcall tied w))
        (delete-window w)
        (redisplay)
        (should (equal (funcall shown) home)))
      ;; the windows of a tab that came from another frame: no parameters left
      (let ((ignore-window-parameters t) (window--sides-inhibit-check t))
        (window-state-put (window-state-get nil 'writable)))
      (should-not (seq-some (lambda (w) (window-parameter w 'xide-dock-of)) (window-list nil 'nomini)))
      (redisplay)
      (should (equal (funcall shown) home))
      (should (funcall tied (get-buffer-window out)))
      (should (xide-test--windows-add-up))))))

(ert-deftest xide-test-chat-and-its-box-together ()
  "What opens below a chat, or beside it, does not come between the two.
In a new tab, or a second frame, a file did: you typed to the agent below
it.  Closed there, it does not leave its window to one of XIDE's buffers."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((shown (lambda () (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window)))))
           (home (funcall shown))
           (opens (lambda ()
                    (let ((b (generate-new-buffer "passing")))
                      (redisplay)
                      (should (equal (funcall shown) (list out in)))
                      (should (eq (window-buffer) in))
                      (switch-to-buffer b)
                      (redisplay)
                      (should (equal (funcall shown) (list out in b)))
                      (should (eq (window-buffer) b))
                      (kill-buffer b)
                      (redisplay)
                      (should (= (length (funcall shown)) 3))
                      (should-not (xide--own-buffer-p (window-buffer)))))))
      (tab-bar-new-tab)
      (funcall opens)
      (tab-bar-close-tab)
      ;; (a frame shows at first what the one it is made from does)
      (let ((second (make-frame)))
        (unwind-protect (progn (select-frame second) (funcall opens))
          (select-frame frame)
          (delete-frame second)))
      (redisplay)
      (should (equal (funcall shown) home))
      ;; C-x 2 and C-x 3 in the transcript; of 9 rows the new one gets them all
      (dolist (split (list (lambda () (funcall key "C-x 2")) (lambda () (funcall key "C-x 3"))
                           (lambda () (should (= (window-total-height (split-window chat -9)) 9)))))
        (select-window chat)
        (funcall split)
        (redisplay)
        (should (equal (seq-difference (funcall shown) home) nil))
        (should (equal (last (funcall shown) 4) (list out in out in)))
        (should (eq (xide-chat-dock-window chat) box))
        (delete-window (car (last (window-list nil 'nomini (frame-first-window)) 2)))
        (redisplay)
        (should (equal (funcall shown) home)))))))

(ert-deftest xide-test-tab-of-another-frame ()
  "In a copy of the frame another tab takes the place of all windows.
Emacs makes its windows beside the one you are in, and deletes that: a
pinned panel stayed there, two columns wide, or kept the tab from coming."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((shown (lambda ()
                    (sort (mapcar (lambda (w) (list (buffer-name (window-buffer w))
                                                    (window-total-width w) (window-total-height w)))
                                  (window-list nil 'nomini))
                          (lambda (a b) (string< (car a) (car b))))))
           (home (funcall shown))
           (copy (window-state-get (frame-root-window)))            ; what `clone-frame' takes
           (tab (window-state-get (frame-root-window) 'writable)))  ; what a tab keeps
      (should (= (length home) 4))
      (dolist (row home)
        (window-state-put copy (frame-root-window) 'safe)
        (should (equal (funcall shown) home))
        (select-window (get-buffer-window (car row)))
        (should (or (window-parameter nil 'xide-panel) (window-parameter nil 'xide-dock-of)))
        (window-state-put tab nil 'safe)
        (redisplay)
        (should (equal (funcall shown) home))
        (should (xide-test--windows-add-up)))))))

(ert-deftest xide-test-panels-from-a-register ()
  "Windows that a register puts back in a frame are XIDE's panels there.
Nothing told them from windows of yours: they stayed when you left XIDE."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((windows (lambda () (window-list nil 'nomini (frame-first-window))))
           (names (lambda () (mapcar (lambda (w) (window-parameter w 'xide-panel)) (funcall windows))))
           (high (lambda () (window-total-height (car (funcall windows)))))
           (home (funcall names)) (hud (funcall high))
           (saved (window-state-get (frame-root-window) 'writable)) ; (what `C-x r f' keeps)
           (second (make-frame)))
      (should (equal (seq-take home 3) '(hud agents chat)))
      (unwind-protect
          (progn
            (select-frame second)
            (dolist (lines '(40 24 60)) ; the HUD has as many lines in any frame
              (set-frame-size nil 160 lines)
              (window-state-put saved (frame-root-window) 'safe)
              (redisplay)
              (should (equal (funcall names) home))
              (should (= (funcall high) hud))
              (xide-toggle-git)
              (redisplay)
              (should (equal (seq-take (funcall names) 3) '(hud agents git)))
              (should (= (funcall high) hud))
              (xide-toggle-git)
              (should (xide-test--windows-add-up)))
            (xide-quit)
            (dolist (f (list second frame))
              (should-not (seq-filter (lambda (w) (xide--own-buffer-p (window-buffer w))) (window-list f 'nomini)))))
        (select-frame frame)
        (delete-frame second))))))

(ert-deftest xide-test-viewer-in-two-terminals ()
  "The viewer goes to the terminal that you type in; the other one shows its
cockpit again, and nothing of Emacs breaks over a frame that has gone."
  (xide-test--with-env
   (xide-test--with-cockpit
    (cl-letf* (((symbol-function 'xide-float-available-p) (lambda () xide-float-viewer))
               (one frame) (b (get-buffer-create "*shown*")))
      (with-current-buffer "*scratch*"
        (xide-test--with-terminal
         (xide repo)
         (redisplay)
         (xide-float-show b "SHOWN")
         (redisplay)
         (let ((its (selected-frame)))
           (should-not (memq its (list one frame)))
           (should (eq (tty-top-frame one) one))
           ;; back at the first one, with the viewer on the second still
           (select-frame one)
           (redisplay)
           (should (eq (tty-top-frame frame) its))
           (xide-float-show b "SHOWN")
           (redisplay)
           (should (eq (tty-top-frame one) (selected-frame)))
           (should (eq (tty-top-frame frame) frame))
           (should (xide-test--wait (lambda () (not (frame-live-p its)))))
           (with-selected-window (frame-first-window frame) (should (eq (selected-frame) frame)))
           (xide-float-close)
           (should (eq (selected-window) box))
           (select-frame frame))))
      (select-frame one)
      (kill-buffer b)))))

(ert-deftest xide-test-viewer-closed-but-copied ()
  "In a copy of the viewer's frame buffers can be killed when that has gone.
Every `with-temp-buffer' failed there, and with it saving the agents."
  (xide-test--with-terminal
   (let ((xide-float--frame (make-frame)) (own (get-buffer-create "*xide-x*")) temp)
     (delete-frame xide-float--frame)
     (unwind-protect
         (progn
           (set-frame-parameter nil 'buffer-predicate #'xide-float--other-p)
           (switch-to-buffer own)
           (with-temp-buffer (setq temp (current-buffer)) (insert "x"))
           (should-not (buffer-live-p temp))
           (should-not (xide-float--other-p own)))
       (set-frame-parameter nil 'buffer-predicate nil)
       (kill-buffer own)))))

(ert-deftest xide-test-terminal-rows-fit ()
  "On a terminal no row of a panel is wider than its window has room for:
Emacs would put a `$' over its last character.  Key hints take a row more."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (repo (xide-test--repo)) (checked nil)
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (b (xide-agent-create :name "b" :root repo :provider 'mockant :model "mock-a")))
      (xide-test--write repo "hello.py" "def answer():\n    return 3\n")
      (setf (xide-agent-status b) 'working (xide-agent-turn-start b) (- (float-time) 12600))
      (dolist (style '(classic cockpit))
        (setq xide-style style xide--hidden-panels nil)
        (xide repo)
        (xide-select-agent a)
        (xide-git-refresh repo)
        (xide-test--wait (lambda () (with-current-buffer (xide-panel-buffer 'git)
                                      (string-match-p "hello.py" (buffer-string)))))
        (dolist (panel '(agents git models map))
          (when-let* ((w (xide--panel-window panel)))
            (xide-render-panel panel)
            (with-selected-window w
              (goto-char (point-min))
              (while (not (eobp))
                (let ((wide (car (window-text-pixel-size w (point) (line-end-position) 1000))))
                  (unless (= wide 0) (cl-pushnew (cons style panel) checked :test #'equal))
                  (when (> wide (1- (window-body-width w)))
                    (ert-fail (list style panel wide (window-body-width w)
                                    (buffer-substring-no-properties (point) (line-end-position))))))
                (forward-line 1)))))
        (xide-quit)
        (delete-other-windows))
      (dolist (seen '((classic . agents) (classic . git) (classic . map) (classic . models) (cockpit . agents)))
        (should (member seen checked)))))))

(ert-deftest xide-test-columns-follow-frame ()
  "In a frame that got wider or narrower the columns are as if opened there."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (widths (lambda ()
                     (mapcar (lambda (p) (and (xide--panel-window p) (window-total-width (xide--panel-window p))))
                             '(agents chat git))))
           (resize (lambda (cols) (set-frame-size nil cols 40) (redisplay))))
      (xide repo)
      (xide-select-agent a)
      (xide-quit)
      (dolist (style '(cockpit classic))
        (setq xide-style style xide--hidden-panels (xide--default-hidden-panels))
        (let ((fresh (mapcar (lambda (cols)
                               (set-frame-size nil cols 40)
                               (delete-other-windows)
                               (xide)
                               (redisplay)
                               (prog1 (cons cols (funcall widths)) (xide-quit)))
                             '(200 160 110 90))))
          (should (equal (mapcar (lambda (cols) (nth 1 (assq cols fresh))) '(160 110 90))
                         ;; in a narrow frame the console has more of it
                         (if (eq style 'cockpit) (list (round (* 0.34 160)) 48 36) '(38 38 38))))
          ;; (the frame gets its size after XIDE, from your init file say)
          (set-frame-size nil 80 40)
          (xide)
          (dolist (cols '(160 90 200 110 160))
            (funcall resize cols)
            (should (equal (cons cols (funcall widths)) (assq cols fresh))))
          ;; made smaller in another tab, then back: it stays that small
          (let ((here (current-window-configuration)))
            (let ((ignore-window-parameters t)) (delete-other-windows))
            (set-window-dedicated-p nil nil)
            (switch-to-buffer "*scratch*")
            (set-frame-size nil 100 8)
            (redisplay)
            (set-window-configuration here)
            (should (equal (cons (frame-width) (frame-height)) '(100 . 8)))
            (funcall resize 100)
            (should (= (nth 0 (funcall widths)) (if (eq style 'cockpit) 40 38))))
          ;; one that you made narrower or wider stays
          (funcall resize 160)
          (adjust-window-trailing-edge (xide--panel-window 'agents) -8 t)
          (redisplay)
          (let ((yours (nth 0 (funcall widths))))
            (should (= yours (- (nth 1 (assq 160 fresh)) 8)))
            (funcall resize 200)
            (should (= (nth 0 (funcall widths)) yours))
            ;; until XIDE is opened again
            (xide-quit)
            (should-not xide--fitted)
            (xide)
            (redisplay)
            (should (equal (cons 200 (funcall widths)) (assq 200 fresh)))
            (funcall resize 110)
            (should (equal (cons 110 (funcall widths)) (assq 110 fresh))))
          (xide-quit)
          (delete-other-windows)))))))

(ert-deftest xide-test-columns-dragged ()
  "A column that you dragged gives way in a narrower frame, and comes back.
Your file beside the console keeps its share; windows that come back from
a frame of another width, with `C-g' or a tab, fit before they are seen."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let* ((fleet (xide--panel-window 'agents)) (seen nil) (old nil)
           (widths (lambda () (list (window-total-width fleet) (window-total-width (window-parent chat)))))
           (resize (lambda (cols) (set-frame-size nil cols 40) (redisplay) (funcall widths))))
      (with-current-buffer out
        (add-hook 'window-size-change-functions (lambda (w) (push (window-total-width w) seen)) nil t))
      (should (equal (funcall widths) '(54 106)))
      (setq old (current-window-configuration))
      (adjust-window-trailing-edge fleet 20 t)
      (redisplay)
      (should (equal (funcall widths) '(74 86)))
      (setq seen nil)
      ;; the console keeps 60 columns, as far as the fleet has 36
      (should (equal (funcall resize 120) '(60 60)))
      (should (equal (funcall resize 90) '(36 54)))
      (should (equal (funcall resize 160) '(74 86)))
      (should (equal (funcall resize 200) '(74 126)))
      ;; (and no other width was there when it was drawn)
      (should (equal (delete-dups seen) '(126 86 54 60)))
      (should (equal (funcall resize 160) '(74 86)))
      ;; the prompt closes, and the windows of before come back
      (let ((wide (current-window-configuration)))
        (should (equal (funcall resize 90) '(36 54)))
        (set-window-configuration wide)
        (redisplay)
        (should (equal (funcall widths) '(36 54)))
        (should (equal (funcall resize 160) '(74 86)))
        ;; by hand, back to what it was
        (adjust-window-trailing-edge fleet -20 t)
        (redisplay)
        (should (equal (funcall widths) '(54 106)))
        ;; windows just as wide, which you had dragged then: it is seen now too
        (set-window-configuration old)
        (redisplay)
        (should (equal (funcall widths) '(54 106)))
        ;; a console that you made narrower than that yourself
        (adjust-window-trailing-edge fleet 60 t)
        (redisplay)
        (should (equal (funcall resize 90) '(44 46)))
        (should (equal (funcall resize 160) '(114 46)))
        (set-window-configuration old)
        (redisplay))
      ;; a file of yours beside the console, twice to half a screen and back
      (let* ((right (funcall key "C-x 3")) (halves (list (window-total-width chat) (window-total-width right))))
        (should (< (abs (apply #'- halves)) 2))
        (dolist (cols '(90 160 90 160)) (funcall resize cols)
          (should (< (abs (- (window-total-width chat) (window-total-width right))) 3)))
        (should (equal (list (window-total-width chat) (window-total-width right)) halves))
        (should (= (window-total-width fleet) 54)))
      (should (xide-test--windows-add-up))))))

(ert-deftest xide-test-columns-with-a-tree ()
  "A file tree that stands at the left keeps its width, or gets it back."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (repo (xide-test--repo)) (tree (get-buffer-create "*a tree*"))
           (widths (lambda ()
                     (mapcar #'window-total-width (list (get-buffer-window tree) (xide--panel-window 'agents))))))
      (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a")
      (dolist (style '(cockpit classic))
        (dolist (fixed '(t nil))
          (delete-other-windows)
          (set-frame-size nil 160 40)
          (with-current-buffer tree (setq window-size-fixed (and fixed 'width)))
          (display-buffer-in-side-window tree '((side . left) (slot . -5) (window-width . 30)))
          (redisplay)
          (should (= (window-total-width (get-buffer-window tree)) 30))
          (let ((xide-style style) (wide (cond (fixed 30) ((eq style 'cockpit) 54) (t 38))))
            (setq xide--hidden-panels (xide--default-hidden-panels))
            (xide repo)
            (redisplay)
            (should (equal (funcall widths) (list wide wide)))
            (when (eq style 'cockpit) (xide-toggle-map) (should (xide--panel-window 'map)))
            (dolist (cols '(80 160))
              (set-frame-size nil cols 40)
              (redisplay)
              (should (equal (funcall widths) (make-list 2 (if (and (= cols 80) (= wide 54)) 36 wide)))))
            (xide-quit)
            (redisplay)
            (should (= (window-total-width (get-buffer-window tree)) 30)))))
      (delete-other-windows)
      (kill-buffer tree)))))

(ert-deftest xide-test-windows-too-narrow-to-wrap ()
  "In a window hardly wider than the indent of wrapped lines they are cut:
Emacs 29 was busy for good where no letter fits behind it."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((rows (lambda ()
                  (with-selected-window chat
                    (save-excursion
                      (goto-char (point-min))
                      (search-forward "xxx")
                      (count-screen-lines (pos-bol) (pos-bol 2) nil chat))))))
      (xide-agent--emit a 'text (concat (make-string 60 ?x) "\n"))
      (xide-chat--flush-text a)
      (dolist (cols '(160 60 40 24 160))
        (set-frame-size nil cols 40)
        (redisplay)
        ;; (the same chat may be in a wide window too)
        (should-not (buffer-local-value 'truncate-lines out))
        (pcase cols
          (160 (should (= (funcall rows) 1)))
          ;; (the console has 24 columns)
          (60 (should (> (funcall rows) 2)))
          (_ (should (= (funcall rows) 1)))))
      ;; as wide as its frame: Emacs looks at another variable then
      (let ((second (make-frame)))
        (unwind-protect
            (let ((cut (lambda () (list (buffer-local-value 'truncate-lines in) (buffer-local-value 'truncate-lines out)))))
              (select-frame second)
              (set-window-buffer nil out)
              (dolist (cols '(160 20 40))
                (set-frame-size nil cols 40)
                (redisplay)
                (should (equal (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window))) (list out in)))
                (should (window-full-width-p))
                (should (equal (funcall cut) (make-list 2 (= cols 20)))))
              ;; larger text needs more room
              (unwind-protect
                  (progn
                    (xide-ui-set-zoom 5)
                    (should (> (buffer-local-value 'truncate-partial-width-windows out) 45))
                    (should (equal (funcall cut) '(t t))))
                (xide-ui-set-zoom 0))
              (should (equal (funcall cut) '(nil nil)))
              (should (< (buffer-local-value 'truncate-partial-width-windows in) 24))
              ;; what you have set yourself stays
              (with-current-buffer out (setq truncate-lines t))
              (set-frame-size nil 100 40)
              (redisplay)
              (should (equal (funcall cut) '(nil t))))
          (select-frame frame)
          (delete-frame second)))))))

(ert-deftest xide-test-box-too-narrow-to-scroll ()
  "Where its lines are cut, the input box scrolls no row whole into sight.
Emacs 31 tried to without end, with the cursor below the hints."
  (xide-test--with-env
   (xide-test--with-cockpit
    (let ((whole (lambda ()
                   (redisplay)
                   (buffer-local-value 'make-cursor-line-fully-visible in))))
      (dolist (cols '(160 60 40 24 160))
        (set-frame-size nil cols 40)
        (should (eq (funcall whole) (> cols 40))))
      ;; wide again, but still moved aside
      (set-window-hscroll box 4)
      (should-not (funcall whole))
      (set-window-hscroll box 0)
      (should (funcall whole))
      ;; narrow in another window only
      (let ((second (make-frame)))
        (unwind-protect
            (progn
              (select-frame second)
              (set-window-buffer nil in)
              (set-frame-size nil 20 40)
              (should-not (funcall whole)))
          (select-frame frame)
          (delete-frame second)))
      (should (funcall whole))))))

(ert-deftest xide-test-low-box-shows-your-line ()
  "In a box too low for your line and the hints, the line you write is in sight.
Emacs takes the hints for a part of it, and scrolled past it to show them."
  (xide-test--with-env
   (xide-test--with-cockpit
    (dolist (size '((60 . 12) (60 . 15) (80 . 18) (160 . 40)))
      (set-frame-size nil (car size) (cdr size))
      (delete-region xide-chat--input (point-max))
      (dotimes (i 9)
        (insert (format "%sline %d" (if (= i 0) "" "\n") (1+ i)))
        (run-hooks 'post-command-hook)
        (redisplay)
        (let ((first (line-number-at-pos (window-start box))) (high (window-body-height box)))
          (should (eq (char-before (window-start box)) (and (> first 1) ?\n)))
          (should (pos-visible-in-window-p (1- (point)) box))
          ;; no row is empty but those of the hints: three, or four where they wrap
          (should (<= high (+ (- (+ i 2) first) 4)))))))))

(ert-deftest xide-test-copied-box-keeps-the-cursor ()
  "In a new tab or frame made from the input box, you are in the box there.
In the classic style what you typed went into your file beside it."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (repo (xide-test--repo))
           (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
           (in (xide-chat-input-buffer a))
           (pairs (lambda ()
                    (mapcar (lambda (w)
                              (let ((chat (window-parameter w 'xide-dock-of)))
                                (list (eq (window-frame chat) (window-frame w)) (eq (xide-chat-dock-window chat) w)
                                      (eq (window-prev-sibling w) chat))))
                            (seq-filter (lambda (w) (eq (window-buffer w) in)) (window-list nil 'nomini)))))
           (paired '((t t t))) (here (selected-frame)))
      (dolist (style '(classic cockpit))
        (let ((xide-style style))
          (delete-other-windows)
          (switch-to-buffer (find-file-noselect (expand-file-name "hello.py" repo)))
          (setq xide--hidden-panels (xide--default-hidden-panels))
          (xide repo) (xide-select-agent a) (xide-focus-chat) (redisplay)
          (should (and (eq (window-buffer) in) (equal (funcall pairs) paired)))
          (dolist (b (buffer-list)) (with-current-buffer b (kill-local-variable 'face-remapping-alist)))
          ;; what `clone-frame' does, without the colors that end Emacs 31 here
          (let ((windows (window-state-get (frame-root-window))) (copy (make-frame)))
            (select-frame copy)
            (window-state-put windows (frame-root-window) 'safe)
            (redisplay)
            (should (and (eq (window-buffer) in) (equal (funcall pairs) paired)))
            ;; (its columns are seen to as well)
            (dolist (cols '(100 160))
              (set-frame-size nil cols 40)
              (redisplay)
              (should (= (window-total-width (xide--panel-window 'agents)) (xide--side-width 'left))))
            (select-frame here)
            (redisplay)
            (should (and (eq (window-buffer) in) (equal (funcall pairs) paired)))
            (delete-frame copy)
            (redisplay)
            (should (and (eq (window-buffer) in) (equal (funcall pairs) paired))))
          (xide-quit)))
      (delete-other-windows)))))

(ert-deftest xide-test-narrow-console ()
  "In a frame as Emacs opens it, 80 columns, nothing is cut off or broken."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (repo (xide-test--repo))
           (console (lambda () (xide--panel-window 'chat)))
           ;; (`vertical-motion' knows no word wrap in batch mode)
           (row (lambda () (nth 1 (pos-visible-in-window-p (point) nil t)))))
      (set-frame-size nil 80 30)
      (xide repo)
      (redisplay)
      (should (= (window-total-width (xide--panel-window 'agents)) 36))
      (with-selected-window (funcall console)
        (should (string-match-p "no channel open" (eval (cadr tab-line-format) t)))
        ;; keys that do not fit beside each other are below each other
        (pcase-dolist (`(,cols . ,rows) '((44 . 1) (24 . 2)))
          (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
            (let ((lines (split-string (with-temp-buffer (xide--chat-placeholder-render) (buffer-string)) "\n" t)))
              (should (= (seq-count (lambda (l) (string-match-p "spawn an agent\\|open a project" l)) lines) rows))
              (should (<= (apply #'max (mapcar #'string-width lines)) cols))))))
      (let ((call '(:id "1" :name "run_command" :input ((command . "make"))))
            (a (xide-agent-create :name "the-agent-that-writes-the-release-notes" :root repo :provider 'mockant
                                  :model "mock-a" :mode 'edit)))
        (xide-select-agent a)
        (setf (xide-agent-queue a) (list call))
        (xide-agent--set-status a 'waiting)
        (with-current-buffer (xide-chat-buffer a) (xide-chat--show-approval a call))
        (redisplay)
        (with-selected-window (funcall console)
          ;; its state is in sight, whatever its name
          (let ((title (substring-no-properties (xide-chat--cockpit-header a))))
            (should (string-match-p "\\` the-agent-[^ ]*…  .*WAITING" title))
            (should (<= (string-width (string-trim-right title)) (xide-chat--header-room))))
          ;; a button that has no room beside the last one is below it, whole
          (let (rows)
            (dolist (cols '(80 72 64))
              (set-frame-size nil cols 30)
              (redisplay)
              (let (all)
                (goto-char (point-min))
                (while-let ((b (next-button (point))))
                  (goto-char (button-start b))
                  (when (string-match-p "APPROVE\\|ALWAYS\\|DENY" (button-label b))
                    (push (funcall row) all)
                    (should (car all))
                    (should (= (car all) (progn (goto-char (1- (button-end b))) (funcall row)))))
                  (goto-char (button-end b)))
                (should (= (length all) 3))
                (push (length (seq-uniq all)) rows)))
            (should (equal (nreverse rows) '(1 2 2))))))
      (xide-quit)
      (delete-other-windows)))))

(ert-deftest xide-test-drawn-for-the-frame-in-use ()
  "XIDE in two frames is drawn for the one with the keyboard.
Of a graphical frame and a terminal, too (an Emacs server may have both)."
  (xide-test--with-env
   (xide-test--with-terminal
    (let* ((xide-theme nil) (xide-frame-style nil) (xide-style 'cockpit) (repo (xide-test--repo)) (wide frame)
           (drawn (lambda () (buffer-local-value 'xide--drawn-width (xide-panel-buffer 'agents))))
           (here (lambda () (redisplay) (xide--flush)
                   (should (= (funcall drawn)
                              (window-body-width (get-buffer-window (xide-panel-buffer 'agents) (selected-frame)) t))))))
      (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a")
      (xide repo)
      (funcall here)
      (with-current-buffer "*scratch*"  ; (see `xide-test-chat-in-two-frames')
        (xide-test--with-terminal
         (let ((narrow frame))
           (set-frame-size narrow 80 30)
           (xide)
           (dolist (f (list narrow wide narrow))
             (select-frame f)
             (funcall here)))))
      (select-frame wide)
      (redisplay)
      ;; the keyboard goes to a frame of the other kind, and back
      (let ((xide-ui-generation 0) (recolor (symbol-function 'xide-ui-recolor-buffer)) done)
        (cl-letf (((symbol-function 'xide-ui-recolor-buffer)
                   (lambda () (push xide-ui-layer done) (funcall recolor)))
                  ((symbol-function 'find-font) #'ignore))
          (pcase-dolist (`(,gui . ,layers) '((nil) (t base dock hud main) (t) (nil base dock hud main)))
            (setq done nil)
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) gui))) (xide-ui-update-focus))
            (should (equal (seq-uniq (sort done #'string<)) layers))
            ;; the hairline under a title is for graphical frames: a terminal
            ;; would underline the title itself
            (with-current-buffer (xide-panel-buffer 'agents)
              (should (eq gui (and (string-match-p ":underline (:color" (format "%S" face-remapping-alist)) t))))))
        (should (= xide-ui-generation 2)))
      (xide-quit)
      (delete-other-windows)))))

(ert-deftest xide-test-panel-title-room ()
  "A panel's title bar is cut by whole words, then its project's name.
\(A long name pushed the round corner out of the window.)"
  (xide-test--with-env
   (let ((case-fold-search nil) (long "customer-portal-frontend-2026") cols focus)
     (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
               ((symbol-function 'xide-ui-focused-p) (lambda () focus)))
       (dolist (xide-style '(cockpit classic))
         (dolist (focused '(nil t))
           (setq focus focused)
           (dolist (right (list "repo" long ""))
             (let ((before -1))
               (dolist (c (number-sequence 30 90))
                 (setq cols c)
                 (let* ((bar (xide-ui-panel-header-1 'git "GIT" 'lime (xide-p right 'dim)))
                        (s (substring-no-properties bar))
                        (words (and (string-match "◈ \\([A-Z&]+\\(?: [A-Z&]+\\)*\\)" s) (match-string 1 s)))
                        (name (and (string-match "[a-z][-a-z0-9]*…?" s) (match-string 0 s)))
                        (shown (+ (length words) (length name))))
                   ;; all of it is in the window, with air between the two
                   (should (<= (string-width s) c))
                   (when (eq xide-style 'cockpit)
                     (should (member words '("WORKTREE DIFF & TELEMETRY" "WORKTREE DIFF" "WORKTREE"))))
                   (if (equal right "") (should-not name)
                     (should (string-prefix-p (string-remove-suffix "…" name) right))
                     ;; one that is cut has the color of the rest to its end
                     (let ((at (string-search name s)))
                       (should (equal (get-text-property (+ at (length name) -1) 'face bar)
                                      (get-text-property at 'face bar)))))
                   ;; nothing is cut that would fit, and more room shows no less
                   (should (>= shown before))
                   (setq before shown)
                   (when (= c 90)
                     (should (equal (or name "") right))
                     (when (eq xide-style 'cockpit) (should (equal words "WORKTREE DIFF & TELEMETRY")))))))
             ;; a name is whole as soon as there is room for it beside one word
             (when (and (eq xide-style 'cockpit) (equal right long))
               (setq cols (+ (length " ▾ ◈ WORKTREE ") (length long) 1 (if focus 8 0)))
               (should (string-search long (xide-ui-panel-header-1 'git "GIT" 'lime (xide-p right 'dim))))
               (cl-decf cols)
               (should-not (string-search long (xide-ui-panel-header-1 'git "GIT" 'lime (xide-p right 'dim))))))))))))

(ert-deftest xide-test-classic-title-room ()
  "The title bar of a chat shows the tokens where there is room for them."
  (xide-test--with-env
   (let* ((xide-style 'classic) cols focus
          (a (xide-agent-create :name "a" :root (xide-test--repo) :provider 'mockant :model "mock-a")))
     (setf (xide-agent-tokens-in a) 115 (xide-agent-tokens-out a) 50)
     (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
               ((symbol-function 'xide-ui-focused-p) (lambda () focus)))
       (with-current-buffer (xide-chat-buffer a)
         (dolist (f '(nil t))
           (setq focus f cols 200)
           (let* ((title (lambda () (substring-no-properties (xide-chat--header-1)))) (s (funcall title))
                  (rest (string-width (substring s 0 (string-match " +115↑ 50↓" s)))))
             (should (string-suffix-p "auto off" (substring s 0 (string-match " +115↑ 50↓" s))))
             (dolist (c (number-sequence 60 200))
               (setq cols c s (funcall title))
               (should (string-match-p "auto off" s))
               ;; with air before them and after (two columns), or not at all
               (let ((air (- c rest (string-width "115↑ 50↓") 2)))
                 (if (string-match-p "115↑" s) (should (>= air 2))
                   (should (< air 3))))))))))))

(ert-deftest xide-test-classic-title-whole ()
  "In the classic style, too, a chat's title bar shows what has room, whole.
\(The rest was cut off at the window's edge: the last item at any width,
in a narrow column the agent's name.)"
  (xide-test--with-env
   (let* ((xide-style 'classic) (repo (xide-test--repo)) cols focus
          (agent (lambda (name) (xide-agent-create :name name :root repo :provider 'claude-code :model "opus" :mode 'edit)))
          (title (lambda () (string-trim-right (substring-no-properties (xide-chat--header-1)))))
          (model "opus ⇢ Opus 5.6") (a (funcall agent "search-paging"))
          ;; from the narrowest window to the widest
          (titles (list "◉  search-paging"
                        "◉ WAITING  search-paging"
                        "◉ WAITING  search-paging EDIT"
                        (concat "◉ WAITING  search-paging  " model " EDIT")
                        (concat "◉ WAITING  search-paging  " model " EDIT ⚡ auto")
                        (concat "◉ WAITING  search-paging  " model " EDIT ⚡ auto ⛓ auto off")
                        (concat "◉ WAITING  search-paging  Claude Code ▸ " model " EDIT ⚡ auto ⛓ auto off")
                        (concat "◉ WAITING  search-paging  Claude Code ▸ " model " EDIT ⚡ auto ⛓ auto off 21.4k↑ 590↓"))))
     (setf (xide-agent-cc a) (list :resolved "claude-opus-5-6")
           (xide-agent-tokens-in a) 21400 (xide-agent-tokens-out a) 590)
     (xide-agent--set-status a 'waiting)
     (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
               ((symbol-function 'xide-ui-focused-p) (lambda () focus)))
       (with-current-buffer (xide-chat-buffer a)
         (dolist (f '(nil t))
           (setq focus f)
           (let ((before -1))
             (dolist (c (number-sequence 24 130))
               (setq cols c)
               (let* ((s (funcall title)) (from (string-search "◉" s)) (n (seq-position titles (substring s from))))
                 (should (< (string-width s) c))
                 ;; the name is cut short when nothing else is left to go
                 (unless n
                   (should (string-match-p "\\`◉  search-?[a-z]*…\\'" (substring s from)))
                   (setq n -1))
                 ;; more room shows no less, and nothing goes that has room
                 (should (>= n before))
                 (setq before n)
                 (when-let* ((next (nth (1+ n) titles)))
                   (should (> (+ from (string-width next) 5) c)))))
             (should (= before (1- (length titles)))))))
       ;; whatever it is called and does
       (dolist (name '("给搜索接口加上分页并补上测试" "release-notes-for-the-spring-campaign"))
         (let ((a (funcall agent name)))
           (with-current-buffer (xide-chat-buffer a)
             (dolist (st '(working done error stopped idle))
               (xide-agent--set-status a st)
               (dolist (c (number-sequence 27 130 9))
                 (setq cols c)
                 (let ((s (funcall title)))
                   (should (< (string-width s) c))
                   (should (string-search (substring name 0 2) s))))))))
       ;; and while there is no agent
       (setq cols 30)
       (let ((s (string-trim-right (substring-no-properties (xide--placeholder-header)))))
         (should (string-suffix-p "no channel open" s))
         (should (< (string-width s) 30)))))))

(ert-deftest xide-test-classic-smaller-frame ()
  "The columns leave room for files or the console in a frame that is no wide one."
  (let ((xide-style 'classic) (xide-left-width 38) (xide-right-width 86))
    (dolist (c '((200 . 86) (154 . 86) (153 . 85) (138 . 70) (100 . 32) (80 . 30)))
      (cl-letf (((symbol-function 'window-total-width) (lambda (&rest _) (car c))))
        (should (= (xide--side-width 'left) 38))
        (should (= (xide--side-width 'right) (cdr c))))))
  ;; the cockpit leaves room for the console, in a tiny frame too
  (let ((xide-style 'cockpit) (xide-cockpit-left-width 0.34))
    (dolist (c '((200 . 68) (120 . 48) (100 . 40) (80 . 36) (60 . 36) (50 . 30) (30 . 18)))
      (cl-letf (((symbol-function 'window-total-width) (lambda (&rest _) (car c))))
        (should (= (xide--side-width 'left) (cdr c)))))))

(ert-deftest xide-test-panels-new-width ()
  "Panels are drawn for the width that they have now, though nobody works."
  (xide-test--with-env
   (xide-test--with-terminal
    (xide-test--with-layout
     (let* ((w (xide--panel-window 'agents)) (panel (xide-panel 'agents))
            (text (lambda () (with-current-buffer (xide-panel-buffer 'agents) (buffer-string)))))
       (redisplay)
       (xide--flush)
       (redisplay)
       (should-not (xide-panel-dirty panel))
       (dolist (by '(-6 12))
         (let ((was (window-body-width w)) (drawn (funcall text)))
           (window-resize w by t 'safe)
           (redisplay)
           (should (= (window-body-width w) (+ was by)))
           (should (xide-panel-dirty panel))
           (xide--flush)
           (should-not (equal-including-properties drawn (funcall text)))
           (redisplay)
           (should-not (xide-panel-dirty panel))))
       ;; another height is no reason
       (window-resize w (if (window-resizable-p w -3) -3 3) nil 'safe)
       (redisplay)
       (should-not (xide-panel-dirty panel)))))))

;; Every status event also updates the mode lines, which flushes at once:
;; that must not draw the panels before their turn.
(ert-deftest xide-test-busy-panels-wait ()
  (xide-test--with-env
   (xide-test--with-layout
    (let ((orig (symbol-function 'xide-render-panel)) (drawn 0) (xide-refresh-busy-interval 60))
      (cl-letf (((symbol-function 'xide-render-panel)
                 (lambda (name) (when (eq name 'agents) (cl-incf drawn)) (funcall orig name))))
        (xide-invalidate 'agents)
        (xide--flush)
        (should (= drawn 1))
        (dotimes (_ 20)
          (xide-agent--emit a 'status 'working "thinking...")
          (xide--flush))
        (should (= drawn 1))
        ;; its turn is not forgotten
        (should (timerp xide--later-timer))
        ;; what you do yourself shows at once
        (xide-invalidate 'agents)
        (xide--flush)
        (should (= drawn 2))
        (xide-agent--emit a 'status 'working "reading...")
        (xide--flush)
        (should (= drawn 2))
        ;; and what waited comes when it is due
        (let ((xide-refresh-busy-interval 0)) (xide--flush))
        (should (= drawn 3))
        ;; the clock was set back: that is not a reason to wait
        (setf (alist-get 'agents xide--rendered-at) (+ (float-time) 600))
        (xide-agent--emit a 'status 'working "writing...")
        (xide--flush)
        (should (= drawn 4)))))))

(ert-deftest xide-test-git-refresh-once ()
  "Many edits make one refresh, and none while no panel shows git."
  :tags '(slow)
  (xide-test--with-env
   (let ((orig (symbol-function 'xide-git-refresh)) (reads 0) (xide-git-refresh-interval 0.6)
         ;; batch Emacs is never idle; while you watch agents it always is
         (idle (lambda (_secs _repeat fn &rest args) (apply fn args))))
     (cl-letf (((symbol-function 'xide-git-refresh)
                (lambda (root) (cl-incf reads) (funcall orig root)))
               ((symbol-function 'run-with-idle-timer) idle))
       (xide-test--with-layout
        (let* ((root (xide-agent-root a))
               (settled (lambda () (and (xide-git-data root) (not (xide-git--reading-p root))
                                        (not (gethash root xide-git--timers)))))
               (burst (lambda () (dotimes (_ 30)
                                   (xide-agent--emit a 'touched "hello.py" 'edit)
                                   (accept-process-output nil 0.002)))))
          (should (xide-panel-visible-p 'git))
          (should (xide-test--wait settled))
          (setq reads 0)
          (funcall burst)
          (should (xide-test--wait settled))
          (should (= reads 1))
          ;; again only when some time has passed since the last one
          (let ((end (+ (car (gethash root xide-git--reads)) (cdr (gethash root xide-git--reads)))))
            (xide-git-refresh-soon root 0)
            (should (xide-test--wait settled))
            (should (= reads 2))
            (should (>= (- (car (gethash root xide-git--reads)) end) 0.55)))
          ;; nobody looks: nothing runs, until the panel is shown again
          (xide--hide-panel 'git)
          (xide--hide-panel 'map)
          (funcall burst)
          (sleep-for 0.7)
          (accept-process-output nil 0.05)
          (should (= reads 2))
          (should (gethash root xide-git--stale))
          (xide--show-panel 'git)
          (should (xide-test--wait (lambda () (and (= reads 3) (funcall settled)))))
          (should-not (gethash root xide-git--stale))))))))

(ert-deftest xide-test-chat-markers-let-go ()
  "A tool call keeps no marker once its result is in: each one slows its chat."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "marks" :root repo :provider 'mockant :model "mock-a"))
          (call (lambda (id name) (list :id id :name name :input '((path . "hello.py") (new_string . "a\nb")
                                                                   (command . "ls")))))
          (marks nil))
     (with-current-buffer (xide-chat-buffer a)
       (xide-agent--emit a 'user "go")
       (dolist (c (list (funcall call "1" "edit_file") (funcall call "2" "run_shell")
                        (funcall call "3" "read_file") (funcall call "4" "edit_file")))
         (xide-agent--emit a 'tool-call c)
         (push (car (gethash (plist-get c :id) xide-chat--calls)) marks)
         (should (marker-buffer (car marks)))
         (xide-agent--emit a 'tool-result c (if (equal (plist-get c :name) "run_shell") "" "ok") nil)
         (should-not (gethash (plist-get c :id) xide-chat--calls)))
       (should-not (seq-some #'marker-buffer marks))
       ;; the results stand on the lines of their calls
       (should (string-match-p "Edit +hello\\.py  ✔ \\+2" (buffer-string)))
       (should (string-match-p "Run +ls  ✔" (buffer-string)))
       ;; reads in a row still share a line
       (xide-agent--emit a 'tool-call (funcall call "5" "read_file"))
       (xide-agent--emit a 'tool-call (list :id "6" :name "read_file" :input '((path . "src/util.js"))))
       (should (string-match-p "Read +hello\\.py, src/util\\.js" (buffer-string)))
       ;; stopped before the result came: let go too
       (setq marks (car (gethash "5" xide-chat--calls)))
       (should (marker-buffer marks))
       (setf (xide-agent-status a) 'stopped)
       (xide-agent--emit a 'status 'stopped "stopped by user")
       (should-not (marker-buffer marks))
       (should (= (hash-table-count xide-chat--calls) 0))))))

(ert-deftest xide-test-composer-at-rest ()
  "Agents at work do not have the input box drawn; a stopped one does."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "box" :root repo :provider 'mockant :model "mock-a"))
          (in (progn (xide-chat-buffer a) (xide-chat-input-buffer a)))
          (due (lambda () (buffer-local-value 'xide-chat--composer-timer in))))
     (setf (xide-agent-messages a) (list (list :role 'user :text "go")))
     (should (xide-test--wait (lambda () (not (funcall due)))))
     (setf (xide-agent-status a) 'working)
     (dotimes (_ 5) (xide-agent--emit a 'status 'working "thinking..."))
     (should-not (funcall due))
     (setf (xide-agent-status a) 'stopped)
     (xide-agent--emit a 'status 'stopped "stopped by user")
     (should (funcall due))
     (should (xide-test--wait (lambda () (not (funcall due)))))
     (should (eq (buffer-local-value 'xide-chat--box-offers in) 'resume))
     (setf (xide-agent-status a) 'working)
     (xide-agent--emit a 'status 'working "thinking...")
     (should (funcall due)))))

(ert-deftest xide-test-long-paste ()
  "Typing after a long paste does not count all of its lines again."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "paste" :root repo :provider 'mockant :model "mock-a")))
     (save-window-excursion
       (switch-to-buffer (xide-chat-input-buffer a))
       (goto-char (point-max))
       (insert "one")
       (let ((one (xide-chat--text-height (selected-window)))) ; with the card's edges and the hints
         (insert "\ntwo\nthree")
         (should (= (xide-chat--text-height (selected-window)) (+ one 2))))
       (insert (apply #'concat (make-list 5000 "line\n")))
       (should (<= (xide-chat--text-height (selected-window)) (frame-pixel-height)))))))

(ert-deftest xide-test-input-prompt ()
  "The cursor never stays in the prompt of the input box, where all you type is
refused, and what you can select there you can delete."
  (xide-test--with-env
   (let ((in (xide-chat-input-buffer (xide-agent-create :name "a" :root (xide-test--repo)))) (transient-mark-mode t))
     (save-window-excursion
       (switch-to-buffer in)
       ;; keys pressed after "hello world", and what is there once you typed an x
       (pcase-dolist (`(,keys . ,text)
                      '(("M-<" . "xhello world") ("C-p" . "xhello world") ("C-u 20 C-b" . "xhello world")
                        ("M-b M-b M-b" . "xhello world") ("C-M-b C-M-b C-M-b" . "xhello world") ("C-a C-a" . "xhello world")
                        ("C-x h DEL" . "x") ("C-x h C-w" . "x") ("C-SPC M-< C-w" . "x") ("C-S-<backspace>" . "x")
                        ("M-DEL M-DEL M-DEL" . "x") ("M-DEL M-DEL M-DEL C-y" . "hello worldx")))
         (delete-region xide-chat--input (point-max))
         (insert "hello world")
         ;; (some say that they are at the beginning)
         (ignore-errors (execute-kbd-macro (kbd keys)))
         (execute-kbd-macro "x")
         (should (equal (cons keys (xide-chat--input-text)) (cons keys text))))
       ;; begun with the mouse on the prompt
       (push-mark 2 t t)
       (run-hooks 'post-command-hook)
       (execute-kbd-macro (kbd "DEL"))
       (should (equal (buffer-string) " ❯ "))))))

(ert-deftest xide-test-undo-what-you-wrote ()
  "In a buffer that XIDE fills for you to write in, you undo what you wrote:
undoing more emptied it, and an input box without its prompt takes no text."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (a (xide-agent-create :name "a" :root repo)))
     (setf (xide-agent-mission a) (list :name "m" :status 'review :plan "# Plan" :items nil))
     (setq xide-project (xide-dir repo))
     (cl-letf (((symbol-function 'xide-float-show) #'ignore))
       (dolist (make (list (lambda () (xide-chat-input-buffer a))
                           (lambda () (xide-mission-new) (get-buffer "*xide-mission-goal*"))
                           (lambda () (xide-mission-review a) (get-buffer "*xide-plan: m*"))))
         (with-current-buffer (funcall make)
           (let ((there (buffer-string)))
             (should-not (string-empty-p there))
             (dolist (typed '(nil "more"))
               (goto-char (point-max))
               (when typed (undo-boundary) (insert typed) (undo-boundary) (setq last-command nil) (undo))
               (should (equal (buffer-string) there))
               (let ((last-command (and typed 'undo)))
                 (should-error (undo) :type 'user-error))
               (should (equal (buffer-string) there))))
           (kill-buffer)))))))

(ert-deftest xide-test-input-history ()
  "M-p shows the prompts before, and M-n in the end what you were writing."
  (xide-test--with-env
   (let ((in (xide-chat-input-buffer (xide-agent-create :name "a" :root (xide-test--repo)))))
     (save-window-excursion
       (switch-to-buffer in)
       (let ((after (lambda (keys) (execute-kbd-macro (kbd keys)) (xide-chat--input-text))))
         (insert "new")
         ;; nothing was sent yet
         (should (equal (funcall after "M-p") "new"))
         (setq xide-chat--history '("two" "one"))
         (should (equal (mapcar after '("M-p" "M-p" "M-p" "M-n" "M-n" "M-n")) '("two" "one" "one" "two" "new" "new")))
         (should (equal (funcall after "x M-p M-n") "newx"))
         ;; what you had queued comes back while you look at them: it is there with what you were writing
         (funcall after "M-p M-p")
         (xide-chat--give-back xide-chat--agent "queued")
         (should (equal (xide-chat--input-text) "queued\n\none"))
         (should (equal (funcall after "M-n M-n") "queued\n\nnewx"))
         (delete-region xide-chat--input (point-max))
         (funcall after "M-p")
         (xide-chat--give-back xide-chat--agent "queued")
         (funcall after "M-n")
         (should (equal (buffer-substring-no-properties xide-chat--input (point-max)) "queued"))
         ;; and a snippet, put in with the buffer narrowed to it, counts as any other text
         (let ((lines (cdar xide-chat--box-heights)))
           (save-restriction (narrow-to-region (point) (point)) (insert "\none\nmore"))
           (should (memq #'xide-chat--composer-changed after-change-functions))
           (should (xide-test--wait (lambda () (= (cdar xide-chat--box-heights) (+ lines 2))) 2))))))))

;; You read back in a chat, and return to its end: from there it goes on with
;; what the agent writes, wherever your cursor is.  A click is no reading.
(ert-deftest xide-test-chat-follows ()
  (xide-test--with-env
   (xide-test--with-terminal (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (box (xide-chat-dock-window w)) (n 0)
           (xide-chat-fold-long nil) (transient-mark-mode t)
           (says (lambda (&optional lines)
                   (dotimes (_ (or lines 1)) (xide-agent--emit a 'text (format "line %d\n" (cl-incf n))))))
           (end (lambda () (with-selected-window w (goto-char (point-max)) (recenter -1) (point))))
           (scroll (lambda (lines) (set-window-start w (save-excursion (goto-char (window-start w))
                                                                       (forward-line lines) (point)))))
           (follows (lambda ()
                      ;; the window's own point, and the buffer's
                      (funcall says)
                      (= (window-point w) (with-current-buffer (window-buffer w) (point-max)))))
           (click (lambda (pos &optional viewer)
                    (cl-letf (((symbol-function 'mouse-drag-region)
                               (lambda (event) (select-window (posn-window (event-start event))) (goto-char pos))))
                      (set-buffer (window-buffer w))
                      (should (eq (key-binding [down-mouse-1]) #'xide-chat-press))
                      (funcall (if viewer #'xide-float-click #'xide-chat-press)
                               `(down-mouse-1 (,w ,pos (0 . 0) 0)))))))
      (funcall says 60)
      (select-window box)
      (funcall end)
      (should (funcall follows))
      ;; scrolled back it stays, also with the end only a line away
      (funcall end)
      (with-selected-window w (goto-char (window-start)) (set-window-start nil (point-min)))
      (let ((was (window-point w)))
        (should-not (funcall follows))
        (should (= (window-point w) was)))
      ;; back at the end by the wheel, the cursor higher up: it goes on
      (funcall end)
      (set-window-point w (window-start w))
      (should (with-current-buffer (window-buffer w) (xide-chat--end-in-sight-p w)))
      (should (funcall follows))
      ;; in it yourself, to copy or to search: it stays where your cursor is
      (funcall end)
      (select-window w)
      (goto-char (window-start))
      (should-not (funcall follows))
      (goto-char (point-max))
      (should (funcall follows))
      ;; a click is not enough, also when what is above changes (the card you clicked on)
      (funcall end)
      (let ((pos (window-start w)))
        (select-window box)
        (funcall click pos)
        (should (eq (current-buffer) (window-buffer w)))
        (should (eq (selected-window) w))
        (let ((inhibit-read-only t)) (save-excursion (goto-char (point-min)) (insert "more\n")))
        (should (= (window-point w) (+ pos 5)))
        (should (funcall follows)))
      ;; one that closes the viewer over the chat, neither
      (funcall end)
      (let ((closed 0))
        (cl-letf (((symbol-function 'xide-float-close) (lambda (&rest _) (cl-incf closed))))
          (funcall click (window-start w) t))
        (should (= closed 1))
        (should (< (window-point w) (point-max)))
        (should (funcall follows)))
      ;; you left it after the click, and a prompt or a tab brings that back
      (funcall end)
      (funcall click (window-start w))
      (select-window box)
      (let ((before (current-window-configuration)))
        (funcall says 60)
        (set-window-configuration before)
        (should-not (with-current-buffer (window-buffer w) (xide-chat--end-in-sight-p w)))
        (should (funcall follows)))
      ;; but with text marked, or scrolled, or in a chat that did not go on, it is
      (dolist (then (list (lambda () (push-mark (point-min) t t))
                          (lambda () (funcall scroll -3))
                          (lambda () (goto-char (1+ (point))))))
        (funcall end)
        (funcall click (window-start w))
        (funcall then)
        (should-not (funcall follows))
        (deactivate-mark))
      (funcall end)
      (goto-char (point-min))
      (set-window-start w (point-min))
      (funcall click (point-min))
      (should-not (funcall follows))
      ;; and so it is on a long reply, which you open to read
      (funcall end)
      (let ((xide-chat-fold-long 24)) (funcall says))
      (funcall end)
      (let ((fold (seq-find (lambda (o) (overlay-get o 'xide-fold)) (overlays-in (point-min) (point-max)))))
        (funcall click (overlay-start fold))
        (xide-chat-toggle-long)
        (should (overlay-get fold 'xide-open))
        (should (= (point) (overlay-start fold)))
        (should-not (funcall follows))))))))

;; Said while you read back, your own words are in sight, and the reply.
(ert-deftest xide-test-chat-to-end ()
  (xide-test--with-env
   (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (box (xide-chat-dock-window w)) (sent nil) (xide-chat-fold-long nil)
           (back (lambda ()
                   (with-selected-window w (goto-char (point-min)) (set-window-start nil (point-min)))))
           (at-end (lambda () (= (window-point w) (with-current-buffer (window-buffer w) (point-max)))))
           (type (lambda (text) (with-current-buffer (window-buffer box) (goto-char (point-max)) (insert text) (xide-chat-send)))))
      (dotimes (i 60) (xide-agent--emit a 'text (format "line %d\n" i)))
      (cl-letf (((symbol-function 'xide-agent-send) (lambda (_ text &rest _) (push text sent) (should (funcall at-end))))
                ((symbol-function 'xide-agent-resume) (lambda (&rest _) (push 'resumed sent) (should (funcall at-end))))
                ((symbol-function 'xide-agent-resumable-p) #'always)
                ((symbol-function 'xide-btw) (lambda (_ text) (push (list 'btw text) sent) (should-not (funcall at-end)))))
        (funcall back)
        (funcall type "hello")
        (funcall back)
        (xide-resume a)
        (with-temp-buffer
          (insert "x = 1\n")
          (funcall back)
          (xide-send-region (point-min) (point-max) a "What is it?"))
        ;; a question on the side is answered elsewhere: you read on
        (funcall back)
        (funcall type "/btw why?")
        (should (equal (car sent) '(btw "why?")))
        (should (string-prefix-p "What is it?" (nth 1 sent)))
        (should (equal (cddr sent) '(resumed "hello"))))))))

;; The wheel calls its function again and again until it hears `end-of-buffer':
;; one that never says so hangs Emacs.
(ert-deftest xide-test-chat-scroll-up ()
  (xide-test--with-env
   (xide-test--with-terminal (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (n 0) (xide-chat-fold-long nil)
           (wheel (lambda (&optional lines)
                    (condition-case nil
                        (while (and (or (null lines) (>= (cl-decf lines) 0)) (< (cl-incf n) 500))
                          (funcall mwheel-scroll-up-function 1))
                      (end-of-buffer 'end)))))
      (dotimes (i 60) (xide-agent--emit a 'text (format "line %d\n" i)))
      (with-selected-window w
        (should (eq (command-remapping #'scroll-up-command) #'xide-chat-scroll-up))
        (goto-char (point-max))
        (recenter -1)
        (let ((followed (window-start)))
          (goto-char (point-min))
          (set-window-start nil (point-min))
          (should-not (funcall wheel 3))
          (should (= (count-lines (point-min) (window-start)) 3))
          (should (< (point) (point-max)))
          ;; no further than to its end, which is where it is while it goes on
          (should (eq (funcall wheel) 'end))
          (should (< n 200))
          (should (= (window-start) followed))
          (should (= (point) (point-max)))
          (should (eq (funcall wheel) 'end))
          (should (= (window-start) followed))
          ;; a page, and back
          (scroll-down-command)
          (should (< (window-start) followed))
          (xide-chat-scroll-up '-)
          (should-error (dotimes (_ 9) (xide-chat-scroll-up)) :type 'end-of-buffer)
          (should (= (window-start) followed))
          ;; what you are marking stays marked
          (goto-char (window-start))
          (push-mark (point) t t)
          (forward-line 1)
          (let ((pos (point)) (transient-mark-mode t))
            (should (eq (funcall wheel) 'end))
            (should (= (point) pos))))))))))

(ert-deftest xide-test-chat-fills-window ()
  "A window that gets higher shows more of the chat, no blank space below."
  (xide-test--with-env
   (xide-test--with-terminal (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (xide-chat-fold-long nil)
           (start (lambda () (with-current-buffer (window-buffer w) (line-number-at-pos (window-start w)))))
           (blank (lambda () ; rows of W below the end of the chat
                    (with-selected-window w
                      (- (window-body-height) (count-screen-lines (window-start) (point-max) t)))))
           (settle (lambda ()
                     (redisplay)
                     (should (xide-test--wait (lambda () (null xide-chat--tables-timer)) 5))
                     (redisplay))))
      (dotimes (i 60) (xide-agent--emit a 'text (format "line %d\n" i)))
      (with-selected-window w (goto-char (point-max)) (recenter -1))
      (funcall settle)
      (let ((before (funcall blank)) (top (funcall start)))
        (should (<= 0 before 1))
        (window-resize w 6 nil 'safe)
        (should (> (funcall blank) (+ before 4)))
        (funcall settle)
        (should (= (funcall blank) before))
        (should (= (funcall start) (- top 6)))
        ;; scrolled back to read, it stays where it is
        (with-current-buffer (window-buffer w)
          (goto-char (point-min))
          (forward-line 9)
          (set-window-start w (point))
          (forward-line 4)
          (set-window-point w (point)))
        (window-resize w -4 nil 'safe)
        (funcall settle)
        (should (= (funcall start) 10))))))))

;; The cursor is in the input box: PageUp, the wheel and C-M-v are for the chat.
(ert-deftest xide-test-input-scroll ()
  (xide-test--with-env
   (xide-test--with-terminal (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (box (xide-chat-dock-window w)) (xide-chat-fold-long nil)
           (line (lambda (win) (with-current-buffer (window-buffer win) (count-lines (point-min) (window-start win)))))
           (press (lambda (command &optional arg)
                    (should (eq (selected-window) box))
                    (condition-case nil (funcall (or (command-remapping command) command) arg)
                      ((beginning-of-buffer end-of-buffer) 'edge)))))
      (dotimes (i 60) (xide-agent--emit a 'text (format "line %d\n" i)))
      (with-selected-window w (goto-char (point-max)) (recenter -1))
      (select-window box)
      (insert "hi")
      (let ((end (funcall line w)))
        (funcall press #'scroll-down-command 5)
        (should (= (funcall line w) (- end 5)))
        (funcall press #'scroll-up-command 2)
        (should (= (funcall line w) (- end 3)))
        (funcall press #'scroll-down-command)
        (should (< (funcall line w) (- end 5)))
        (dotimes (_ 9) (funcall press #'scroll-up-command))
        (should (= (funcall line w) end))
        ;; the wheel over the box, too
        (funcall mwheel-scroll-down-function 4)
        (should (= (funcall line w) (- end 4)))
        (funcall mwheel-scroll-up-function 9)
        (should (= (funcall line w) end))
        (should (= (funcall line box) 0))
        ;; a text of more lines than the box shows comes first
        (insert (mapconcat (lambda (i) (format "row %d" i)) (number-sequence 1 60) "\n"))
        (goto-char (point-max))
        (recenter -1)
        (let ((row (funcall line box)))
          (should (> row 0))
          (funcall press #'scroll-down-command 2)
          (should (= (funcall line box) (- row 2)))
          (should (= (funcall line w) end))
          (goto-char (point-min))
          (set-window-start box (point-min))
          (funcall press #'scroll-down-command 2)
          (should (= (funcall line box) 0))
          (should (= (funcall line w) (- end 2)))
          (with-selected-window w (goto-char (point-max)) (recenter -1)))
        ;; what C-l would hide of a short text, though there is room for it, shows
        (delete-region xide-chat--input (point-max))
        (goto-char (point-max))
        (insert "one\ntwo")
        (xide-chat--composer-now)
        (cl-letf (((symbol-function 'xide-chat--top-edge-missed) (lambda (_) 0))
                  ((symbol-function 'window-body-height) (lambda (&rest _) 2)))
          (setq xide-chat--box-heights (list (cons box 2)))
          (set-window-start box (point))
          (xide-chat--composer-now)
          (should (= (window-start box) (point-min)))
          (setq xide-chat--box-heights (list (cons box 3)))
          (set-window-start box (point))
          (xide-chat--composer-now)
          (should (= (window-start box) (point)))
          (set-window-start box (point-min)))
        ;; from any panel C-M-v is for the chat, never for the header
        (dolist (win (window-list nil 'no-mini))
          (with-selected-window win
            (let ((other (other-window-for-scrolling)))
              (should-not (eq other win))
              (unless (eq win w) (should (eq other w))))))
        ;; the viewer over the chat takes it, as long as it is open
        (let ((scrolled nil))
          (cl-letf (((symbol-function 'command-remapping)
                     (lambda (command &rest _)
                       (when (eq command 'scroll-other-window) (lambda (lines) (push lines scrolled))))))
            (xide-chat-input-scroll-up 3)
            (should (equal scrolled '(3)))
            (should (= (funcall line w) end))))))))))

;; A search finds what a folded reply hides: you see it.
(ert-deftest xide-test-chat-search-folded ()
  (xide-test--with-env
   (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat))
           (isearch-lazy-highlight nil) (search-slow-speed -1)
           (search (lambda (string) (isearch-process-search-string string string)))
           (long (lambda (k) (dotimes (i 40) (xide-agent--emit a 'text (format "line %d of reply %d%s\n" i k (if (= i 30) " needle" ""))))))
           (folds nil)
           (open (lambda () (mapcar (lambda (o) (and (overlay-get o 'xide-open) t)) folds))))
      (dotimes (k 2) (funcall long k) (xide-agent--emit a 'assistant-end nil))
      (funcall long 2)                   ; still being written
      (with-selected-window w
        (setq folds (sort (seq-filter (lambda (o) (overlay-get o 'xide-fold)) (overlays-in (point-min) (point-max)))
                          (lambda (x y) (< (overlay-start x) (overlay-start y)))))
        (should (equal (funcall open) '(nil nil nil)))
        (goto-char (point-min))
        (isearch-mode t)
        (funcall search "needle")
        (should (equal (funcall open) '(t nil nil)))
        (should-not (overlay-get (car folds) 'display))
        (isearch-repeat-forward)
        (should (equal (funcall open) '(nil t nil)))
        ;; what is not found leaves it as it is
        (funcall search "s")
        (should-not isearch-success)
        (should (equal (funcall open) '(nil t nil)))
        (isearch-delete-char)
        ;; edited (M-e), it goes on
        (with-isearch-suspended (should (equal (funcall open) '(nil t nil))))
        (isearch-repeat-forward)
        (should (equal (funcall open) '(nil nil t)))
        ;; the reply is complete meanwhile
        (xide-agent--emit a 'assistant-end nil)
        (setf (nth 2 folds) (seq-find (lambda (o) (overlay-get o 'xide-fold)) (overlays-at (point))))
        (should (equal (funcall open) '(nil nil t)))
        (isearch-repeat-backward)
        (isearch-repeat-backward)
        (should (equal (funcall open) '(nil t nil)))
        ;; given up
        (should (eq (condition-case nil (isearch-cancel) (quit 'quit)) 'quit))
        (should (= (point) (point-min)))
        (should (equal (funcall open) '(nil nil nil)))
        ;; one that you had opened yourself stays open; where you end, too
        (xide-chat--fold-set (car folds) t)
        (isearch-mode t)
        (funcall search "needle")
        (isearch-repeat-forward)
        (should (equal (funcall open) '(t t nil)))
        (isearch-exit)
        (should (equal (funcall open) '(t t nil)))
        (should-not (or xide-chat--fold-searched isearch-mode))
        (xide-chat-toggle-long)
        (should (equal (funcall open) '(t nil nil))))))))

;; There is nothing to search in an empty input box: C-r is for the chat.
(ert-deftest xide-test-input-search ()
  (xide-test--with-env
   (xide-test--with-layout
    (let* ((w (xide--panel-window 'chat)) (box (xide-chat-dock-window w))
           (isearch-lazy-highlight nil) (search-slow-speed -1)
           (press (lambda (command)
                    (should (eq (command-remapping command) #'xide-chat-input-search))
                    (let ((this-original-command command)) (call-interactively #'xide-chat-input-search))))
           (search (lambda (string) (isearch-process-search-string string string)))
           (give-up (lambda ()
                      (condition-case nil (isearch-cancel)
                        (quit (set-buffer (window-buffer)) (selected-window))))))
      (dotimes (i 9) (xide-agent--emit a 'text (format "line %d\n" i)))
      (with-selected-window w (goto-char (point-max)))
      (select-window box)
      (funcall press #'isearch-backward)
      (should (eq (selected-window) w))
      (should-not isearch-forward)
      (funcall search "line")
      (should (looking-at "line 8"))
      (should (eq (funcall give-up) box))
      (should (= (window-point w) (with-current-buffer (window-buffer w) (point-max))))
      ;; the chat went on meanwhile, and so it does then, also when you edited
      ;; what you look for (M-e); scrolled back, it stays where it was
      (dolist (from '(end back))
        (when (eq from 'back) (set-window-point w (point-min)) (set-window-start w (point-min)))
        (dolist (edit '(nil t))
          (funcall press #'isearch-backward)
          (funcall search "line")
          (when edit (with-isearch-suspended (ignore)))
          (dotimes (i 3) (xide-agent--emit a 'text (format "more %d\n" i)))
          (should (< (window-point w) (with-current-buffer (window-buffer w) (point-max))))
          (should (eq (funcall give-up) box))
          (xide-agent--emit a 'text "and more\n")
          (should (= (window-point w) (if (eq from 'back) 1 (with-current-buffer (window-buffer w) (point-max)))))
          (should-not (buffer-local-value 'xide-chat--search-at (window-buffer w)))))
      (with-selected-window w (goto-char (point-max)))
      ;; found: you are there
      (funcall press #'isearch-backward-regexp)
      (should isearch-regexp)
      (funcall search "[l]ine 5")
      (isearch-exit)
      (should (eq (selected-window) w))
      (should (looking-at "line 5"))
      ;; a search that began there does not take you to the box
      (isearch-forward nil 1)
      (should (eq (funcall give-up) w))
      ;; the box's own text
      (select-window box)
      (insert "one line")
      (funcall press #'isearch-backward)
      (should (eq (selected-window) box))
      (funcall search "line")
      (should (looking-at "line\\'"))
      (isearch-exit)
      (delete-region xide-chat--input (point-max))
      ;; M-x knows no other command
      (let ((this-original-command 'execute-extended-command)) (call-interactively #'xide-chat-input-search))
      (should (eq (selected-window) w))
      (should (eq (funcall give-up) box))
      ;; under the viewer one would not see it
      (cl-letf (((symbol-function 'command-remapping) (lambda (command &rest _) (eq command 'scroll-other-window))))
        (let ((this-original-command #'isearch-forward)) (call-interactively #'xide-chat-input-search)))
      (should (eq (selected-window) box))
      (should (eq (funcall give-up) box))))))

(ert-deftest xide-test-commands-elsewhere ()
  "A command of one kind of buffer, by its name in another: it says so, and
does nothing to what is there."
  (xide-test--with-env
   (xide-test--with-layout
    (let ((text (lambda () (with-current-buffer (xide-chat-input-buffer a) (xide-chat--input-text)))))
      (with-current-buffer (xide-chat-input-buffer a) (insert "a draft"))
      (dolist (buf (list (get-buffer-create "*xide-test-mine*") (xide-panel-buffer 'agents) (xide-chat-input-buffer a)))
        (with-current-buffer buf
          (let* ((here (derived-mode-p 'xide-chat-input-mode)) (before (buffer-string)))
            (dolist (c (append '(xide-sbs-refresh xide-sbs-list xide-sbs-show-all xide-sbs-unified xide-mission-review-close
                                 xide-float-back xide-float-enter xide-float-to-main
                                 xide-float-scroll xide-float-scroll-down)
                               (unless here '(xide-chat-stop xide-chat-previous-input xide-chat-next-input xide-chat-insert-file
                                              xide-chat-show-earlier))))
              (should-error (call-interactively c) :type 'user-error)
              (should (buffer-live-p buf))
              (should (equal (buffer-string) before))))))
      ;; the earlier part of its transcript, asked for in the input box: that stays
      (let ((in (xide-chat-input-buffer a)) (old (xide-chat-buffer a)))
        (with-current-buffer in (xide-chat-show-earlier))
        (should-not (buffer-live-p old))
        (should (buffer-live-p (xide-chat-buffer a)))
        (should (eq in (xide-chat-input-buffer a)))
        (should (equal (funcall text) "a draft")))
      ;; what a panel shows is no code
      (with-current-buffer (xide-panel-buffer 'agents)
        (should-error (call-interactively #'xide-send-region) :type 'user-error))
      (kill-buffer "*xide-test-mine*")))))

(ert-deftest xide-test-denied-as-asked ()
  "You are asked why you deny something only when something waits, and it is
that which is denied, whatever is asked about once you have typed the reason."
  (xide-test--with-env
   (let* ((a (xide-agent-create :name "s" :root (xide-test--repo) :provider 'mockant :model "mock-a" :mode 'edit))
          (call (lambda (id) (list :id id :name "run_shell" :input '((command . "make"))))) denied)
     (cl-letf (((symbol-function 'xide-active-agent) (lambda () a))
               ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Asked why"))))
       (should-error (call-interactively #'xide-deny) :type 'user-error)
       (setf (xide-agent-status a) 'waiting (xide-agent-queue a) (list (funcall call "1")))
       (cl-letf (((symbol-function 'xide-agent--add-result) (lambda (_a c text _e) (push (cons (plist-get c :id) text) denied)))
                 ((symbol-function 'xide-agent--next-tool) #'ignore))
         (cl-letf (((symbol-function 'read-string)
                    (lambda (&rest _) (setf (xide-agent-queue a) (list (funcall call "2"))) "no")))
           (should-error (call-interactively #'xide-deny) :type 'user-error))
         (should-not denied)
         (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "not now")))
           (call-interactively #'xide-deny))
         (should (equal denied '(("2" . "The user denied this action. Reason: not now")))))))))

(ert-deftest xide-test-paste-is-seen ()
  "What you paste into the input box shows from its start, or as much as fits."
  (xide-test--with-env
   (xide-test--with-layout
    (let* ((d (xide-chat-dock-window (xide--panel-window 'chat)))
           (inhibit-read-only t) (xide-chat-input-max-height 0.8)
           (lines (lambda (n) (mapconcat #'number-to-string (number-sequence 1 n) "\n")))
           (line (lambda (n) (goto-char (point-min)) (line-beginning-position n))))
      (with-selected-window d
        ;; the box is as high as that before it is drawn: nothing scrolls
        (goto-char (point-max))
        (insert (funcall lines 3))
        (should xide-chat--composer-timer)
        (run-hooks 'post-command-hook)
        (should-not xide-chat--composer-timer)
        (should (>= (window-body-height) (cdr (window-text-pixel-size nil nil (point-max)))))
        ;; drawn while it was too low, as when no command put it there
        (set-window-start nil (funcall line 3))
        (xide-chat--refresh-composer)
        (should (= (window-start) (point-min)))
        ;; more than it has room for: Emacs scrolls it to where you write
        (goto-char (point-max))
        (insert "\n" (funcall lines 200))
        (set-window-start nil (line-beginning-position))
        (run-hooks 'post-command-hook)
        (should (= (window-start) (point-min)))
        ;; you look at another part of it: that stays in sight
        (let ((there (funcall line 90)))
          (set-window-start nil there)
          (goto-char (funcall line 95))
          (xide-chat--refresh-composer)
          (should (= (window-start) there)))
        ;; all that was in sight goes
        (delete-region (funcall line 80) (point-max))
        (should (= (window-start) (point-min))))))))

(ert-deftest xide-test-gc-threshold ()
  "XIDE raises a low `gc-cons-threshold' while it is open, and only then.
It is low again once you pause: Emacs collects garbage as soon as it is."
  (xide-test--with-env
   (let ((gc-cons-threshold 800000) (xide-gc-cons-threshold 20000000)
         (pause (lambda () (should (memq xide--gc-timer timer-idle-list)) (timer-event-handler xide--gc-timer))))
     (xide-test--with-layout (should (= gc-cons-threshold 20000000)))
     (should (= gc-cons-threshold 20000000))
     (funcall pause)
     (should (= gc-cons-threshold 800000))
     (should-not xide--gc-timer)
     ;; you are back before you paused
     (xide-test--with-layout
       (xide-quit)
       (xide)
       (funcall pause)
       (should (= gc-cons-threshold 20000000))
       (should (= 1 (seq-count (lambda (timer) (memq (timer--function timer) '(xide--collect-garbage xide--restore-gc-threshold)))
                               timer-idle-list))))
     (funcall pause)
     (should (= gc-cons-threshold 800000))
     ;; set to something else meanwhile: yours to keep
     (xide-test--with-layout (setq gc-cons-threshold 9000000))
     (funcall pause)
     (should (= gc-cons-threshold 9000000))
     (setq gc-cons-threshold 50000000)
     (xide-test--with-layout (should (= gc-cons-threshold 50000000)))
     (should (= gc-cons-threshold 50000000))
     (should-not xide--gc-timer)
     (let ((xide-gc-cons-threshold nil))
       (setq gc-cons-threshold 800000)
       (xide-test--with-layout
         (should (= gc-cons-threshold 800000))
         (should-not xide--gc-timer))))))

(ert-deftest xide-test-gc-while-you-pause ()
  "The garbage is collected when none of your keys has to wait for it."
  (xide-test--with-env
   (let ((gc-cons-threshold 800000) (xide-gc-cons-threshold 20000000) (idle 0.5) (away nil) (calls nil))
     (cl-letf (((symbol-function 'garbage-collect-maybe) (lambda (n) (push n calls)))
               ((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle))))
               ((symbol-function 'xide-ui-away-p) (lambda () away)))
       (let ((drawn (lambda () (setq calls nil) (xide--animate) calls)))
         (xide-test--with-layout
           (should (memq xide--gc-timer timer-idle-list))
           ;; while you type, and right after
           (should-not (funcall drawn))
           (setq idle nil)
           (should-not (funcall drawn))
           ;; once you pause, half of the threshold is enough
           (setq idle 2)
           (timer-event-handler xide--gc-timer)
           (should (equal calls '(2)))
           (should (cl-some (lambda (_) (equal (funcall drawn) '(2))) '(1 2 3)))
           ;; you are in another program: Emacs sees to it when it has to
           (setq away t)
           (should-not (cl-some (lambda (_) (funcall drawn)) '(1 2 3))))
         (setq away nil)
         (timer-event-handler xide--gc-timer)
         (should-not xide--gc-timer)
         (xide--collect-garbage)
         (should-not calls))))))

(ert-deftest xide-test-hud-sample ()
  "The HUD looks up this Emacs's CPU and memory once per interval."
  (let ((asked 0) (cpu 10.0) (xide-hud-interval 0.2)
        (xide-hud--cpu nil) (xide-hud--cpu-pct nil) (xide-hud--attrs nil))
    (cl-letf (((symbol-function 'process-attributes)
               (lambda (_pid) (cl-incf asked) `((time . ,(time-convert cpu 1000)) (rss . 2048)))))
      (dotimes (_ 10) (should (equal (alist-get 'rss (xide-hud--sample)) 2048)))
      (should (= asked 1))
      (should-not xide-hud--cpu-pct)
      (setq cpu 10.1)
      (sleep-for 0.21)
      (xide-hud--sample)
      (should (= asked 2))
      (should (< 5 xide-hud--cpu-pct 60)))))

(ert-deftest xide-test-hud-rests ()
  "The HUD is drawn every other second while an agent works or you do, else once a minute."
  (xide-test--with-env
   (let* ((a (xide-agent-create :name "a" :root (xide-test--repo) :provider 'mockant)) (xide--layout-active t) idle drawn
          (tick (lambda (secs status ago)
                  (setq idle (and secs (seconds-to-time secs)) drawn nil)
                  (setf (xide-agent-status a) status)
                  (let ((xide--rendered-at `((hud . ,(- (float-time) ago))))) (xide-hud--tick))
                  drawn)))
     (cl-letf (((symbol-function 'xide-panel-visible-p) (lambda (name) (eq name 'hud)))
               ((symbol-function 'current-idle-time) (lambda () idle))
               ((symbol-function 'xide-invalidate-later) (lambda (&rest names) (setq drawn names))))
       (should (equal (funcall tick nil 'done 2) '(hud)))
       (should (equal (funcall tick 5 'done 2) '(hud)))
       (should-not (funcall tick 30 'done 2))
       (should (equal (funcall tick 30 'working 2) '(hud)))
       (should (equal (funcall tick 30 'done 61) '(hud)))))))

;;;; The lead

(defun xide-test--exit (&optional patience)
  "Do what is done when Emacs exits; git gets PATIENCE seconds to finish.
What would come later in this Emacs, as it stays, does not."
  (let ((await (symbol-function 'xide--await-git)) (timer-list nil))
    (cl-letf (((symbol-function 'xide--await-git) (lambda (seconds) (funcall await (or patience seconds)))))
      (xide--exit))))

(defconst xide-test--somebody
  '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t" "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
  "What git is to know of who commits.")

(defmacro xide-test--with-lead-repo (&rest body)
  "BODY with REPO, a git repository open as the project, BASE its branch,
worktrees in a temp directory and git's identity set."
  `(let* ((repo (xide-dir (xide-test--repo)))
          (xide-worktree-directory (make-temp-file "xide-wts" t))
          (process-environment (append xide-test--somebody process-environment))
          (base (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))
     (setq xide-project repo xide-projects (list repo))
     ,@body))

(defun xide-test--lead-agent (repo name &optional branch status mine)
  "Agent NAME of project REPO, on BRANCH in a worktree XIDE made for it
\(by hand with MINE), or on REPO itself without BRANCH; its STATUS."
  (let* ((dir (if branch (xide--worktree-add repo (xide--new-worktree-dir repo branch) "-b" branch) repo))
         (a (xide-agent-create :name name :root dir :home repo :provider 'mockant :model "mock-a"
                               :worktree (and branch (not mine) dir)
                               :branch (or branch (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))))
    (setf (xide-agent-status a) (or status 'done))
    a))

(defun xide-test--edit (dir file from to)
  "Replace FROM with TO in FILE of DIR."
  (let ((path (expand-file-name file dir)))
    (with-temp-file path
      (insert-file-contents path)
      (goto-char (point-min))
      (should (search-forward from nil t))
      (replace-match to t t))))

(defun xide-test--lead-call (lead name &optional args)
  "What LEAD's tool NAME says to ARGS, once git has answered: (TEXT . ERRORP)."
  (let (said)
    (xide-lead-call lead name args (lambda (&rest answer) (push answer said)))
    (should (xide-test--wait (lambda () said)))
    (should-not (cdr said))
    (cons (caar said) (cadar said))))

(ert-deftest xide-test-lead-tools ()
  "The lead sees every agent of its project and merges their work: what
an agent left uncommitted is committed first, agents at work are left
alone, a conflict is aborted and a dirty target refuses."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((fix (xide-test--lead-agent repo "fix" "fix"))
           (util (xide-test--lead-agent repo "util" "util"))
           (busy (xide-test--lead-agent repo "busy" "busy" 'working))
           (direct (xide-test--lead-agent repo "direct"))
           (clash (xide-test--lead-agent repo "clash" "clash"))
           (mine (xide-test--lead-agent repo "mine" "mine" nil t))
           (lead (xide-lead repo))
           (tool (lambda (name &optional args)
                   (let ((r (xide-test--lead-call lead name args)))
                     (should-not (cdr r))
                     (car r))))
           (fails (lambda (name &optional args)
                    (let ((r (xide-test--lead-call lead name args)))
                      (should (cdr r))
                      (car r))))
           (has (lambda (text &rest parts)
                  (dolist (p parts) (should (string-match-p (regexp-quote p) text))))))
      ;; one lead per project, on the chore tier, writing no code
      (should (xide-lead-p lead))
      (should (eq (xide-lead repo) lead))
      (should (equal (xide-agent-name lead) "lead"))
      (should (equal (xide-agent-model lead) "claude-sonnet-5-6"))
      (should (eq (xide-agent-mode lead) 'edit))
      (should (xide-agent-read-only-p lead))
      ;; fix: work left uncommitted, a task list, a passing review
      (xide-test--edit (xide-agent-root fix) "hello.py" "return 1" "return 2")
      (with-temp-file (expand-file-name "notes.txt" (xide-agent-root fix)) (insert "why 2\n"))
      (setf (xide-agent-messages fix)
            (list (list :role 'user :text "Make answer return 2\nand say why")
                  (list :role 'assistant :text "Changed it."
                        :calls (list (list :id "c1" :name "edit_file" :input '((path . "hello.py")))))
                  (list :role 'tool :results nil)
                  (list :role 'user :text "Add a notes file")
                  (list :role 'assistant :text "Done: answer() returns 2, notes.txt says why."))
            (xide-agent-tasks fix) (list (list :id "1" :subject "Change the answer" :status "completed")
                                         (list :id "2" :subject "Write notes" :status "completed")))
      (puthash "hello.py" (list :edits (list (list :added 1 :removed 1))) (xide-agent-touched fix))
      (let ((review (xide-agent-create :name "fix/review" :root (xide-agent-root fix) :home repo
                                       :provider 'mockant :model "mock-a"
                                       :parent (xide-agent-id fix) :role 'review)))
        (setf (xide-agent-messages review) (list (list :role 'user :text "review")
                                                 (list :role 'assistant :text "Fine.\nVERDICT: PASS"))
              (xide-agent-status review) 'done))
      ;; util and clash committed theirs; clash changes the line fix changes
      (xide-test--edit (xide-agent-root util) "src/util.js" "return 3" "return 4")
      (xide--git (xide-agent-root util) "commit" "-qam" "util: 4")
      (xide-test--edit (xide-agent-root clash) "hello.py" "return 1" "return 3")
      (xide--git (xide-agent-root clash) "commit" "-qam" "clash: 3")
      ;; mine: uncommitted work in a worktree XIDE did not make
      (xide-test--edit (xide-agent-root mine) "hello.py" "x = 0" "x = 9")

      ;; the fleet: each agent, never the lead itself
      (let ((f (funcall tool "fleet")))
        (funcall has f (format "Target branch: %s, checked out in" base) "clean" "6 agents:"
                 "## fix: done, idle for" "asked: Make answer return 2 and say why"
                 "latest request: Add a notes file" "tasks: 2/2 done" "edited 1 file (+1 -1): hello.py"
                 (format "git: branch fix in %s (its XIDE worktree); 0 commits ahead of %s, 0 behind; 2 files uncommitted (1 new)"
                         (abbreviate-file-name (xide-agent-root fix)) base)
                 "checks: REVIEW pass" "last reply: Done: answer() returns 2, notes.txt says why."
                 "## busy: working for" (format "git: works on %s directly" base)
                 (format "1 commit ahead of %s" base) "a folder XIDE did not make")
        (should-not (string-match-p "## lead" f)))
      ;; one agent's conversation, and its changes with the new file
      (funcall has (funcall tool "agent_log" '((agent . "fix") (messages . 2)))
               "(2 earlier messages left out)" "[x] Change the answer" "> USER\nAdd a notes file"
               "> fix\nDone: answer() returns 2")
      (funcall has (funcall tool "agent_log" '((agent . "fix/review"))) "VERDICT: PASS")
      (funcall has (funcall tool "agent_diff" '((agent . "fix")))
               "+    return 2" "new files, not in git yet: notes.txt" "--- new file notes.txt\nwhy 2")
      (funcall has (funcall fails "agent_log" '((agent . "ghost")))
               "No agent called \"ghost\" here; the agents are: fix, util, busy, direct, clash, mine")
      (funcall has (funcall fails "merge_preview" '((agents . ["util"]) (into . "nope")))
               "There is no branch nope")

      ;; what a merge would do, without doing it: one agent after the other,
      ;; so util comes after fix and is no fast-forward any more
      (let* ((refs (xide--git repo "for-each-ref"))
             (p (funcall tool "merge_preview" '((agents . ["fix" "util" "busy" "direct" "mine"])))))
        (funcall has p
                 (format "Merging into %s (checked out in" base) "one agent at a time in this order:"
                 "✓ fix: branch fix, 0 commits + 2 files uncommitted (1 new), committed first; 2 files changed, 2 insertions(+), 1 deletion(-); fast-forward; no conflicts"
                 "✓ util: branch util, 1 commit; 1 file changed, 1 insertion(+), 1 deletion(-); a merge commit; no conflicts"
                 "✗ busy: cannot be merged now: it is still working"
                 (format "✗ direct: cannot be merged now: it works on %s directly" base)
                 "✗ mine: cannot be merged now: 1 file uncommitted in")
        (should (equal (xide--git (xide-agent-root fix) "status" "--porcelain") " M hello.py\n?? notes.txt"))
        ;; clash alone merges cleanly, but not once fix is in
        (funcall has (funcall tool "merge_preview" '((agents . ["clash"])))
                 "✓ clash: branch clash, 1 commit; 1 file changed, 1 insertion(+), 1 deletion(-); fast-forward; no conflicts")
        (funcall has (funcall tool "merge_preview" '((agents . ["fix" "clash"])))
                 (format "✓ clash: branch clash, 1 commit; 1 file changed, 1 insertion(+), 1 deletion(-); a merge commit; CONFLICTS in hello.py once fix is in: merge it first, then tell the agent to merge %s into its branch" base))
        ;; fix after util is a merge commit; clash conflicts with it, not with
        ;; util; busy is not merged, so nothing waits for it
        (funcall has (funcall tool "merge_preview" '((agents . ["util" "busy" "fix" "clash"])))
                 "✓ util: branch util, 1 commit; 1 file changed, 1 insertion(+), 1 deletion(-); fast-forward; no conflicts"
                 "✓ fix: branch fix, 0 commits + 2 files uncommitted (1 new), committed first; 2 files changed, 2 insertions(+), 1 deletion(-); a merge commit; no conflicts"
                 (format "CONFLICTS in hello.py once util, fix are in: merge them first, then tell the agent to merge %s into its branch" base))
        ;; no branch moved, nothing was committed
        (should (equal (xide--git repo "for-each-ref") refs)))

      ;; a subagent at work in the folder holds the merge back
      (let ((test (xide-agent-create :name "clash/test" :root (xide-agent-root clash) :home repo
                                     :provider 'mockant :model "mock-a"
                                     :parent (xide-agent-id clash) :role 'test)))
        (setf (xide-agent-status test) 'working)
        (funcall has (funcall tool "merge_preview" '((agents . ["clash"])))
                 "✗ clash: cannot be merged now: clash/test is still at work in its folder")
        (setf (xide-agent-status test) 'done))
      ;; and so does an agent that waits for you
      (setf (xide-agent-status util) 'waiting)
      (funcall has (funcall tool "merge_preview" '((agents . ["util"])))
               "✗ util: cannot be merged now: it is waiting for the user")
      (setf (xide-agent-status util) 'done)

      ;; merging: fix's work is committed, then fast-forwarded; util merged
      (let* ((buf (find-file-noselect (expand-file-name "hello.py" repo)))
             (m (funcall tool "merge_agents" '((agents . ["fix" "util" "busy"])))))
        (funcall has m (format "✓ fix: merged fix into %s, 1 commit (fast-forward); its uncommitted work was committed first as" base)
                 (format "✓ util: merged util into %s, 1 commit (merge commit)" base)
                 "✗ busy: not merged: it is still working" "Nothing was pushed.")
        (should (equal (xide--git (xide-agent-root fix) "log" "-1" "--format=%s") "fix: Make answer return 2"))
        (should (equal (xide--git (xide-agent-root fix) "status" "--porcelain") ""))
        (should (file-exists-p (expand-file-name "notes.txt" repo)))
        (should (string-match-p "return 4" (with-temp-buffer (insert-file-contents (expand-file-name "src/util.js" repo))
                                                             (buffer-string))))
        ;; the buffer of a merged file shows the merged text
        (with-current-buffer buf (should (string-match-p "return 2" (buffer-string))))
        (kill-buffer buf))
      (funcall has (funcall tool "fleet") (format "everything it has is in %s" base))

      ;; a conflict: predicted, then aborted with the target as it was
      (funcall has (funcall tool "merge_preview" '((agents . ["clash"])))
               (format "CONFLICTS in hello.py: tell the agent to merge %s into its branch first" base))
      (let ((head (xide--git repo "rev-parse" "HEAD")))
        (funcall has (funcall tool "merge_agents" '((agents . ["clash"]) (messages . ["unused"])))
                 (format "✗ clash: not merged: conflict in hello.py; the merge was aborted, %s is as it was" base))
        (should (equal (xide--git repo "rev-parse" "HEAD") head))
        (should (equal (xide--git repo "status" "--porcelain") ""))
        (should-not (xide--git repo "rev-parse" "-q" "--verify" "MERGE_HEAD")))
      ;; the target's checkout has uncommitted changes: nothing is merged
      (xide-test--edit repo "hello.py" "x = 0" "x = 5")
      (funcall has (funcall tool "merge_preview" '((agents . ["clash"]))) (format "! %s has 1 file uncommitted" base))
      (funcall has (funcall fails "merge_agents" '((agents . ["clash"])))
               (format "%s has 1 file uncommitted in" base) "Nothing was merged")
      (xide--git repo "checkout" "--" "hello.py")

      ;; messages: sent at once, queued for an agent at work, refused for
      ;; one that waits for your approval
      (let ((sent nil))
        (cl-letf (((symbol-function 'xide-agent-send)
                   (lambda (a text) (push (cons (xide-agent-name a) text) sent))))
          (funcall has (funcall tool "tell_agent" '((agent . "util") (message . "Rebase on main"))) "Sent: util is on it")
          (funcall has (funcall tool "tell_agent" '((agent . "busy") (message . "Hurry"))) "Queued: busy is working")
          (setf (xide-agent-status direct) 'waiting
                (xide-agent-queue direct) (list (list :id "q" :name "run_shell" :input '((command . "rm -rf build")))))
          (funcall has (funcall fails "tell_agent" '((agent . "direct") (message . "go")))
                   "direct waits for the user to approve run_shell rm -rf build" "Nothing was sent")
          (setf (xide-agent-status direct) 'done (xide-agent-queue direct) nil)
          (funcall has (funcall fails "tell_agent" '((agent . "util") (message . "  "))) "The message is empty"))
        (should (equal sent '(("util" . "Message from lead, this project's lead agent, on the user's behalf:\nRebase on main"))))
        (should (equal (xide-agent-inputs busy)
                       '(("Message from lead, this project's lead agent, on the user's behalf:\nHurry" . t)))))
      ;; a task the lead handed on is titled by its message, not its heading
      (setf (xide-agent-messages clash)
            (list (list :role 'user :text "Message from lead, this project's lead agent, on the user's behalf:\nShip the clash fix")))
      (should (equal (xide-lead--title clash) "Ship the clash fix"))

      ;; stopping
      (funcall has (funcall tool "stop_agent" '((agent . "util"))) "util was not working")
      (funcall has (funcall tool "stop_agent" '((agent . "busy"))) "Stopped busy")
      (should (eq (xide-agent-status busy) 'stopped))

      ;; waiting: the lead hears once every agent it waits for ended its turn
      (setf (xide-agent-status busy) 'working)
      (let ((told nil))
        (cl-letf (((symbol-function 'xide-agent-send) (lambda (a text &optional _later) (push (cons a text) told))))
          (funcall has (funcall tool "wait_for_agents" '((agents . ["busy" "util"])))
                   "XIDE will send you a message when busy has ended its turn" "util is not working: done")
          (should (= (length xide-lead--watches) 1))
          (xide-agent--set-status busy 'working "still at it")
          (accept-process-output nil 0.05)
          (should-not told)
          (xide-agent--set-status busy 'done "turn complete")
          (should (xide-test--wait (lambda () told) 3))
          (should (eq (caar told) lead))
          (funcall has (cdar told) "XIDE: the agents you waited for have ended their turn.\n- busy: done")
          ;; a lead you stopped is not set to work again by it
          (setf (xide-agent-status busy) 'working (xide-agent-status lead) 'stopped told nil)
          (funcall tool "wait_for_agents" '((agents . ["busy"])))
          (xide-agent--set-status busy 'done "turn complete")
          (should (xide-test--wait (lambda () (xide-agent-inputs lead)) 3))
          (should-not told)
          (should (eq (xide-agent-status lead) 'stopped))
          (funcall has (caar (xide-agent-inputs lead)) "XIDE: the agents you waited for have ended their turn.\n- busy: done")
          (setf (xide-agent-inputs lead) nil))
        (should-not xide-lead--watches))

      ;; plan mode keeps the tools that look; chat mode has none
      (setf (xide-agent-mode lead) 'plan)
      (should (equal (mapcar #'car (xide-lead-tools lead))
                     '("fleet" "agent_log" "agent_diff" "merge_preview" "wait_for_agents")))
      (setf (xide-agent-mode lead) 'chat)
      (should-not (xide-lead-tools lead))
      (setf (xide-agent-mode lead) 'edit)))))

(ert-deftest xide-test-lead-merges-in-background ()
  "Emacs goes on while git commits and merges for the lead: a hook of yours
may take its time.  Stopped meanwhile, git finishes what it is at, nothing
more begins, and what the lead is asked next waits for that."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((inhibit-message t) said
           (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
           (open (lambda () (write-region "" nil gate nil 'silent)))
           (hook (lambda (name)
                   (let ((file (expand-file-name (concat ".git/hooks/" name) repo)))
                     (xide-test--write repo file (format "#!/bin/sh\n%s\n" (xide-test--gate gate)))
                     (set-file-modes file #o755))))
           (aa (xide-test--lead-agent repo "aa" "aa")) (bb (xide-test--lead-agent repo "bb" "bb"))
           (cc (xide-test--lead-agent repo "cc" "cc")) (dd (xide-test--lead-agent repo "dd" "dd"))
           (lead (xide-lead repo))
           (call (lambda (name &rest args)
                   (xide-lead-call lead name args (lambda (text errorp) (push (cons text errorp) said)))))
           (at (lambda (word dir)
                 (when-let* ((job (car xide-mission--jobs)))
                   (and (xide--same-dir-p (car job) dir) (member word (process-command (cdr job)))))))
           (console (lambda () (with-current-buffer (xide-chat-buffer lead) (buffer-substring-no-properties (point-min) (point-max))))))
      (dolist (a (list aa bb cc dd))
        (xide-test--write (xide-agent-root a) (concat (xide-agent-name a) ".txt") "new\n"))
      (funcall hook "pre-commit")
      (funcall call "merge_agents" '(agents . ["aa" "bb"]))
      (should (xide-test--wait (lambda () (funcall at "commit" (xide-agent-root aa)))))
      (should (xide-lead--merging-p repo))
      (should-not (xide-lead--merging-p "/elsewhere/"))
      ;; stopped, and asked again: it waits for git
      (xide-agent-stop lead)
      (funcall call "merge_agents" '(agents . ["dd"]))
      (should (string-match-p "Git is still at work for the turn you stopped" (funcall console)))
      ;; stopped once more: that one is not wanted either
      (xide-agent-stop lead)
      (funcall call "fleet")
      (should-not (xide-test--wait (lambda () (or said (cdr xide-mission--jobs))) 0.3))
      (funcall open)
      (should (xide-test--wait (lambda () said)))
      (should-not (or xide-lead--merging xide-mission--jobs))
      (should (string-match-p (format "branch aa .*; 1 commit ahead of %s, 0 behind; nothing uncommitted" base) (caar said)))
      (dolist (name '("bb" "dd"))
        (should (string-match-p (format "branch %s .*; 0 commits ahead of %s, 0 behind; 1 file uncommitted" name base) (caar said))))
      (should-not (file-exists-p (expand-file-name "aa.txt" repo)))
      (should (string-match-p "The lead was stopped while it merged:\n✗ aa: not merged: you stopped the lead (its work was committed on aa as [0-9a-f]+)\nNot begun: bb"
                              (funcall console)))
      ;; nobody hears what became of the calls that were stopped
      (should-not (xide-test--wait (lambda () (cdr said)) 0.2))
      (should-not (string-match-p "Not begun: dd" (funcall console)))
      ;; stopped during a merge: that one is done, and no other
      (delete-file gate)
      (delete-file (expand-file-name ".git/hooks/pre-commit" repo))
      (funcall hook "pre-merge-commit")
      (xide-test--write repo "own.txt" "own\n")
      (xide-test--git repo "add" "own.txt")
      (xide-test--git repo "commit" "-qm" "own")
      (setq said nil)
      (funcall call "merge_agents" '(agents . ["aa" "bb"]))
      (should (xide-test--wait (lambda () (funcall at "merge" repo))))
      (xide-agent-stop lead)
      (funcall open)
      (should (xide-test--wait (lambda () (not xide-lead--merging))))
      (should (equal (xide-test--text "aa.txt" repo) "new\n"))
      (should (string-match-p "✓ aa: merged aa into .*(merge commit)\nNot begun: bb" (funcall console)))
      (should-not said)
      ;; a target that is checked out nowhere; no worktree of its own stays
      (xide-test--git repo "branch" "side")
      (funcall call "merge_agents" '(agents . ["bb" "cc"]) '(into . "side") '(messages . ["Bee" "Sea"]))
      (should (xide-test--wait (lambda () said)))
      (should (string-match-p "\\`✓ bb: merged bb into side, 1 commit (merge commit).*\n✓ cc: .*(merge commit).*\nNothing was pushed.\\'"
                              (caar said)))
      (should (equal (xide--git-lines repo "log" "--no-merges" "--format=%s" "--topo-order" "aa..side" "--" "bb.txt" "cc.txt") '("Sea" "Bee")))
      ;; (one that is behind only moves on)
      (xide-test--git repo "branch" "low" "cc~1")
      (setq said nil)
      (funcall call "merge_agents" '(agents . ["cc"]) '(into . "low"))
      (should (xide-test--wait (lambda () said)))
      (should (string-match-p "\\`✓ cc: merged cc into low, 1 commit (fast-forward)\nNothing was pushed.\\'" (caar said)))
      (should (equal (xide--git repo "rev-parse" "low") (xide--git repo "rev-parse" "cc")))
      (should (string-prefix-p "branch: Reset to" (xide--git repo "reflog" "show" "-1" "--format=%gs" "low")))
      (should (= (length (xide--git-lines repo "worktree" "list")) 5))
      (should-not (xide--git repo "cat-file" "-e" (concat base ":bb.txt")))
      ;; an error on the way ends it, and the lead hears of it
      (setq said nil)
      (cl-letf (((symbol-function 'xide-lead--title) (lambda (_) (error "No title"))))
        (funcall call "merge_agents" '(agents . ["dd"]))
        (should (xide-test--wait (lambda () said))))
      (should (equal said '(("No title" . t))))
      (should-not xide-lead--merging)
      ;; a file that you look at, or have changed, goes with a merge
      (xide-test--git (xide-agent-root cc) "merge" "-q" "--no-edit" base)
      (dolist (f '("hello.py" "aa.txt")) (xide-test--git (xide-agent-root cc) "rm" "-q" f))
      (let ((seen (find-file-noselect (expand-file-name "hello.py" repo)))
            (mine (find-file-noselect (expand-file-name "aa.txt" repo))))
        (with-current-buffer mine (insert "more "))
        (setq said nil)
        (funcall call "merge_agents" '(agents . ["cc"]))
        (should (xide-test--wait (lambda () said)))
        (should (string-match-p "\\`✓ cc: merged cc into .*Nothing was pushed.\\'" (string-replace "\n" " " (caar said))))
        (should-not (file-exists-p (expand-file-name "hello.py" repo)))
        (should (string-match-p "def answer" (with-current-buffer seen (buffer-string))))
        (should (equal (with-current-buffer mine (buffer-string)) "more new\n"))
        (dolist (b (list seen mine)) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
      ;; Emacs exits while a hook takes long: the merge is undone
      (delete-file gate)
      (dolist (into (list "side" base))
        (setq said nil)
        (let ((xide--exiting nil) (old (xide--git repo "rev-parse" into)) git)
          (funcall call "merge_agents" '(agents . ["dd"]) (cons 'into into))
          (should (xide-test--wait (lambda ()
                                     (when-let* ((job (car xide-mission--jobs)))
                                       (setq git (cdr job))
                                       (and (member "merge" (process-command git))
                                            (file-exists-p (expand-file-name "dd.txt" (car job))))))))
          (xide-test--exit 0)
          ;; nothing new begins
          (xide-mission--git-then #'ignore repo "status")
          (should (equal (mapcar #'cdr xide-mission--jobs) (list git)))
          (when (equal into base) (should-not (process-live-p git)))
          (should-not said)
          (should (equal (xide--git repo "rev-parse" into) old))
          (should (= (length (xide--git-lines repo "worktree" "list")) 5))
          (should-not (file-exists-p (expand-file-name "dd.txt" repo)))
          (should (equal (xide--git repo "status" "--porcelain") ""))
          (delete-process git)
          (setq xide-lead--merging nil xide-mission--jobs nil)))))))

(ert-deftest xide-test-lead-merges-beside-you ()
  "While git merges for the lead you go on in the project's folder: another
branch checked out there gets nothing of it, and what you add stays."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((inhibit-message t) said
           (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
           (hook (expand-file-name ".git/hooks/pre-commit" repo))
           (aa (xide-test--lead-agent repo "aa" "aa")) (bb (xide-test--lead-agent repo "bb" "bb"))
           (lead (xide-lead repo))
           (call (lambda (name &rest args)
                   (xide-lead-call lead name args (lambda (text errorp) (push (cons text errorp) said))))))
      (dolist (a (list aa bb))
        (xide-test--write (xide-agent-root a) (concat (xide-agent-name a) ".txt") "new\n"))
      ;; bb's commit takes long
      (xide-test--write repo hook (format "#!/bin/sh\n[ -e bb.txt ] || exit 0; %s\n" (xide-test--gate gate)))
      (set-file-modes hook #o755)
      (funcall call "merge_agents" '(agents . ["aa" "bb"]))
      (funcall call "fleet")            ; asked for in the same breath
      (should (xide-test--wait (lambda ()
                                 (when-let* ((job (car xide-mission--jobs)))
                                   (and (xide--same-dir-p (car job) (xide-agent-root bb))
                                        (member "commit" (process-command (cdr job))))))))
      (should (file-exists-p (expand-file-name "aa.txt" repo)))
      (xide-test--git repo "checkout" "-q" "-b" "mine")
      (xide-test--write repo "own.txt" "own\n")
      (xide-test--git repo "add" "own.txt")
      ;; Emacs exits: git merges nothing now, so nothing is undone
      (let ((xide--exiting nil))
        (cl-letf (((symbol-function 'xide--await-git) #'ignore)) (xide-test--exit)))
      (should (equal (xide--git repo "status" "--porcelain") "A  own.txt"))
      (should-not said)
      (write-region "" nil gate nil 'silent)
      (should (xide-test--wait (lambda () (cdr said))))
      (should (string-match-p
               (format "\\`✓ aa: merged aa into %s, 1 commit (fast-forward).*\n✓ bb: merged bb into %s, 1 commit (merge commit)" base base)
               (car (cadr said))))
      (should (equal (xide--git-lines repo "ls-tree" "--name-only" base "--" "aa.txt" "bb.txt") '("aa.txt" "bb.txt")))
      (should (equal (xide--git-lines repo "ls-tree" "--name-only" "mine" "--" "aa.txt" "bb.txt") '("aa.txt")))
      (should (equal (xide--git repo "status" "--porcelain") "A  own.txt"))
      (should-not (file-exists-p (expand-file-name "bb.txt" repo)))
      (should (= (length (xide--git-lines repo "worktree" "list")) 3))
      ;; what was asked beside it came after it; nobody was stopped
      (should (string-match-p "Target branch: mine, checked out in .*(merges wait until they are committed)" (caar said)))
      (should (string-match-p "branch bb .*; 1 commit ahead of mine, 1 behind; nothing uncommitted" (caar said)))
      (should-not (with-current-buffer (xide-chat-buffer lead)
                    (string-match-p "you stopped\\|was stopped" (buffer-string))))))))

(defun xide-test--hook (repo name script)
  "Give REPO the git hook NAME, which does SCRIPT."
  (let ((file (expand-file-name (concat ".git/hooks/" name) repo)))
    (xide-test--write repo file (concat "#!/bin/sh\n" script "\n"))
    (set-file-modes file #o755)))

(defmacro xide-test--with-held-merge (hook script &rest body)
  "BODY while git merges agent AA for the lead of REPO, and your HOOK runs.
It waits for (funcall OPEN), then does SCRIPT.  AA has changed hello.py
and made new/aa.txt; BASE went on, too.  SAID is what the LEAD hears."
  (declare (indent 2))
  `(xide-test--with-env
    (xide-test--with-lead-repo
     (let* ((inhibit-message t) (xide--exiting nil) said old
            (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
            (open (lambda () (write-region "" nil gate nil 'silent)))
            (aa (xide-test--lead-agent repo "aa" "aa")) (lead (xide-lead repo)))
       (xide-test--edit (xide-agent-root aa) "hello.py" "x = 0" "x = 1")
       (xide-test--write (xide-agent-root aa) "new/aa.txt" "new\n")
       (xide-test--git (xide-agent-root aa) "add" ".")
       (xide-test--git (xide-agent-root aa) "commit" "-qm" "aa")
       (xide-test--write repo "own.txt" "as committed\n" "too.txt" "as committed\n")
       (xide-test--git repo "add" ".")
       (xide-test--git repo "commit" "-qm" "own")
       (setq old (xide--git repo "rev-parse" base))
       (xide-test--hook repo ,hook (format "touch '%s.in'; %s; %s" gate (xide-test--gate gate) ,script))
       (xide-lead-call lead "merge_agents" '((agents . ["aa"])) (lambda (text _errorp) (push text said)))
       (should (xide-test--wait (lambda () (file-exists-p (concat gate ".in")))))
       ,@body))))

(ert-deftest xide-test-merge-leaves-yours ()
  "What you change in the project's folder while git merges there stays, when
your hook refuses the merge, and when Emacs exits before git is done; what
git has written for it goes."
  :tags '(slow)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((tree (symbol-function 'xide-mission--merge-tree)))
    (pcase-dolist (`(,old-git ,hook ,how)
                   ;; (git before 2.38 cannot tell what a merge comes to)
                   '((nil "commit-msg" refused) (nil "commit-msg" exit) (nil "pre-merge-commit" exit)
                     (t "commit-msg" refused) (t "pre-merge-commit" exit)))
      (ert-info ((format "%s in %s, git is %s" how hook (if old-git "old" "new")))
        (cl-letf (((symbol-function 'xide-mission--merge-tree) (if old-git (lambda (&rest _) (list 'unknown)) tree)))
          (xide-test--with-held-merge hook "echo 'say why'; exit 1"
            (should (equal (xide-test--text "new/aa.txt" repo) "new\n"))
            (xide-test--write repo "own.txt" "staged\n" "too.txt" "changed\n" "mine.txt" "new\n" "new/mine.txt" "too\n")
            (xide-test--git repo "add" "own.txt" "mine.txt")
            (if (eq how 'exit) (xide-test--exit 0.1)
              (funcall open)
              (should (xide-test--wait (lambda () said)))
              (should (equal said (list (format "✗ aa: not merged: git merge failed (say why %s); %s is as it was\nNothing was pushed."
                                                "Not committing merge; use 'git commit' to complete the merge." base)))))
            (should (equal (xide--git repo "status" "--porcelain" "-uall")
                           "A  mine.txt\nM  own.txt\n M too.txt\n?? new/mine.txt"))
            (should-not (xide-git--merging-p repo))
            (should (equal (xide--git repo "rev-parse" base) old)))
          ;; so does what you have written in the files of the merge
          (xide-test--with-held-merge hook "exit 1"
            (xide-test--edit repo "hello.py" "return 1" "return 5")
            (xide-test--write repo "new/aa.txt" "mine\n")
            (if (eq how 'exit) (xide-test--exit 0.1)
              (funcall open)
              (should (xide-test--wait (lambda () said))))
            (should (equal (xide-test--text "new/aa.txt" repo) "mine\n"))
            (should (string-match-p "return 5" (xide-test--text "hello.py" repo)))
            (should (equal (xide--git repo "diff" "--cached" "--name-only") ""))
            (should-not (xide-git--merging-p repo))))))))

(ert-deftest xide-test-lead-hears-what-became-of-it ()
  "You go on in the project's folder while git merges there for the lead,
who hears what became of it, whatever git merge itself says."
  (skip-unless (not (eq system-type 'windows-nt)))
  ;; you commit: the merge is in that commit
  (xide-test--with-held-merge "pre-merge-commit" "exit 0"
    (xide-test--write repo "own.txt" "changed\n")
    (xide-test--git repo "commit" "--no-verify" "-qam" "mine")
    (funcall open)
    (should (xide-test--wait (lambda () said)))
    (should (string-match-p (format "\\`✓ aa: merged aa into %s, 1 commit (merge commit)\n" base) (car said)))
    (should (xide-mission--in-p repo "aa" base))
    (should (equal (xide--git repo "show" (concat base ":own.txt")) "changed")))
  ;; you begin a branch: it gets the merge
  (xide-test--with-held-merge "pre-merge-commit" "exit 0"
    (xide-test--git repo "checkout" "-qb" "hotfix")
    (funcall open)
    (should (xide-test--wait (lambda () said)))
    (should (string-match-p (format "\\`✗ aa: not merged: you went to hotfix in .* meanwhile, and git merged it there; %s is as it was\n" base)
                            (car said)))
    (should (equal (xide--git repo "rev-parse" base) old))
    (should (xide-mission--in-p repo "aa" "hotfix")))
  ;; (and when Emacs exits after git has merged, it is merged)
  (xide-test--with-held-merge "post-merge" "exit 0"
    (xide-test--write repo "own.txt" "staged\n")
    (xide-test--git repo "add" "own.txt")
    (xide-test--exit 0.1)
    (should (equal (xide--git repo "status" "--porcelain") "M  own.txt"))
    (should (xide-mission--in-p repo "aa" base))))

(ert-deftest xide-test-lead-merge-comes-after-yours ()
  "The lead merges in the project's folder, where you merge, commit and run
git yourself: your merge is not touched, and what you did just now counts."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((inhibit-message t) (lead (xide-lead repo)) said
           (aa (xide-test--lead-agent repo "aa" "aa")) (bb (xide-test--lead-agent repo "bb" "bb"))
           (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
           (merge (lambda (name) (car (xide-test--lead-call lead "merge_agents" `((agents . [,name]))))))
           (into (symbol-function 'xide-lead--merge-into))
           ;; what BEFORE does comes just before git merges for the first time
           (just-then (lambda (name before)
                        (cl-letf (((symbol-function 'xide-lead--merge-into)
                                   (lambda (&rest args) (when before (funcall (prog1 before (setq before nil)))) (apply into args))))
                          (funcall merge name)))))
      (xide-test--git repo "checkout" "-qb" "feature")
      (xide-test--edit repo "hello.py" "x = 0" "x = 1")
      (xide-test--git repo "commit" "-qam" "feature")
      (xide-test--git repo "checkout" "-q" base)
      (xide-test--edit repo "hello.py" "x = 0" "x = 2")
      (xide-test--git repo "commit" "-qam" "two")
      (dolist (a (list aa bb)) (xide-test--write (xide-agent-root a) (concat (xide-agent-name a) ".txt") "new\n"))
      ;; while git commits the agent's work you merge a branch and resolve its conflict
      (xide-test--hook repo "pre-commit" (xide-test--gate gate))
      (xide-lead-call lead "merge_agents" '((agents . ["aa"])) (lambda (text _errorp) (push text said)))
      (should (xide-test--wait (lambda () xide-mission--jobs)))
      (should (eql 1 (call-process "git" nil nil nil "-C" repo "merge" "feature")))
      (xide-test--write repo "hello.py" "resolved\n")
      (write-region "" nil gate nil 'silent)
      (should (xide-test--wait (lambda () said)))
      (should (string-match-p "\\`✗ aa: not merged: you are merging in .*: finish that first (its work was committed on aa as [0-9a-f]+)\n"
                              (car said)))
      (should (xide-git--merging-p repo))
      (should (equal (xide-test--text "hello.py" repo) "resolved\n"))
      (xide-test--git repo "commit" "-qam" "resolved")
      ;; you commit once more just when git is to merge, and git of yours holds the lock
      (should (string-match-p "\\`✓ aa: merged aa into .*, 1 commit (merge commit)\n"
                              (funcall just-then "aa" (lambda ()
                                                        (xide-test--write repo "later.txt" "later\n")
                                                        (xide-test--git repo "add" ".")
                                                        (xide-test--git repo "commit" "-qm" "later")))))
      (should (xide-mission--in-p repo "aa"))
      (should (equal (xide--git repo "log" "-1" "--format=%s" "HEAD^1") "later"))
      (xide-test--git (xide-agent-root bb) "add" ".")
      (xide-test--git (xide-agent-root bb) "commit" "-qm" "bb")
      (let ((lock (expand-file-name ".git/index.lock" repo)))
        (should (string-match-p "\\`✓ bb: merged bb into"
                                (funcall just-then "bb" (lambda ()
                                                          (write-region "" nil lock nil 'silent)
                                                          (run-at-time 0.2 nil #'delete-file lock))))))
      ;; you begin a merge just then: git merges nothing, and that stays
      (xide-test--write (xide-agent-root bb) "less.txt" "less\n")
      (xide-test--git repo "branch" "-f" "feature" "HEAD~1")
      (let ((tmp (xide--worktree-add repo (xide--new-worktree-dir repo "f") "feature")))
        (xide-test--write tmp "f.txt" "f\n" "less.txt" "less\n")
        (xide-test--git tmp "add" ".")
        (xide-test--git tmp "commit" "-q" "--no-verify" "-m" "f")
        (xide--worktree-remove repo tmp))
      (should (string-match-p "\\`✗ bb: not merged: git merge failed (.*MERGE_HEAD exists"
                              (funcall just-then "bb" (lambda () (xide-test--git repo "merge" "-q" "--no-commit" "--no-ff" "feature")))))
      (should (equal (xide--git repo "rev-parse" "MERGE_HEAD") (xide--git repo "rev-parse" "feature")))
      (should (equal (xide--git repo "status" "--porcelain") "A  f.txt\nA  less.txt"))
      (xide-test--git repo "commit" "-q" "--no-verify" "-m" "f too")
      ;; where git itself has to merge, as a hook looks at it, it does not take your changes apart
      (xide-test--hook repo "commit-msg" "exit 0")
      (let ((branch (symbol-function 'xide-lead--merge-branch)))
        (cl-letf (((symbol-function 'xide-lead--merge-branch)
                   (lambda (&rest args) (xide-test--write repo "later.txt" "changed\n") (apply branch args))))
          (should (string-match-p "\\`✗ bb: not merged: you have changed files in .* meanwhile: commit or stash them first\n"
                                  (funcall merge "bb")))))
      (xide-test--git repo "checkout" "-q" "later.txt")
      (delete-file (expand-file-name ".git/hooks/commit-msg" repo))
      ;; you merge it yourself, before git began or before it tries again: there is no empty merge on top
      (dolist (held '(nil t))
        (xide-test--write (xide-agent-root bb) (format "more-%s.txt" held) "more\n")
        (let* ((lock (expand-file-name ".git/index.lock" repo))
               (by-hand (lambda ()
                          (ignore-errors (delete-file lock))
                          (xide-test--git repo "merge" "-q" "--no-ff" "-m" "by hand" "bb")))
               (branch (symbol-function 'xide-lead--merge-branch)))
          (cl-letf (((symbol-function 'xide-lead--merge-branch)
                     (lambda (m row title then &optional again)
                       (when again (funcall by-hand))
                       (funcall branch m row title then again))))
            (should (string-match-p (if held (format "\\`✓ bb: %s already has everything on bb\n" base) "\\`✓ bb: merged bb into .*, 2 commits")
                                    (funcall just-then "bb" (if held (lambda () (write-region "" nil lock nil 'silent))
                                                              by-hand))))))
        (should (equal (xide--git repo "log" "-1" "--format=%s") "by hand")))
      (should (equal (xide--git repo "status" "--porcelain") ""))))))

(ert-deftest xide-test-merged-aside ()
  "Git merges in its object store: a conflict touches no file of yours, no
folder is made for a branch that is checked out nowhere, and what you have
not committed stays.  Where a hook or setting of yours has a say, git
merge does it."
  (xide-test--with-missions
   (skip-unless (listp (car (xide-mission--merge-tree repo base base))))
   (let* ((aa (xide-test--lead-agent repo "aa" "aa")) (lead (xide-lead repo))
          (p (xide-test--mission repo "m" '("1" "one")))
          ;; (all but when it was read)
          (stamp (lambda () (mapcar (lambda (f) (nthcdr 5 (file-attributes (expand-file-name f repo))))
                                    '("hello.py" "src/util.js" ".git/index" ".git/HEAD"))))
          (untouched (lambda (fn) (let ((before (funcall stamp))) (prog1 (funcall fn) (should (equal (funcall stamp) before))))))
          (merge (lambda (&optional into)
                   (car (xide-test--lead-call lead "merge_agents" (cons '(agents . ["aa"]) (and into (list (cons 'into into))))))))
          (mission (lambda (into) (condition-case e (progn (xide-mission--merge-do p (xide-mission-merge-preview p into)) 'merged)
                                    (user-error (cadr e)))))
          (parents (lambda (branch) (length (split-string (xide--git repo "log" "-1" "--format=%P" branch))))))
     (xide-mission-dispatch p)
     (dolist (dir (list (xide-agent-root aa) (xide-test--item p "1" :worktree)))
       (xide-test--edit dir "hello.py" "x = 0" "x = 1"))
     (xide-test--turn (xide-test--item p "1" 'worker) "VERDICT: PASS")
     (xide-mission--put p :status 'done)
     (xide-test--git (xide-agent-root aa) "commit" "-qam" "aa")
     (dolist (b '("side" "low" "ff")) (xide-test--git repo "branch" b))
     (xide-test--edit repo "hello.py" "x = 0" "x = 2")
     (xide-test--git repo "commit" "-qam" "two")
     ;; you went to another branch since you looked at what a mission's merge does
     (let ((pv (xide-mission-merge-preview p "ff")))
       (should-not (plist-get pv :here))
       (setq pv (xide-mission-merge-preview p base))
       (should (equal (plist-get pv :here) base))
       (xide-test--git repo "checkout" "-qb" "elsewhere")
       (should (string-match-p "moved since you looked: look again"
                               (cadr (should-error (xide-mission--merge-do p pv) :type 'user-error))))
       (xide-test--git repo "checkout" "-q" base))
     (cl-letf (((symbol-function 'xide--worktree-make) (lambda (&rest _) (error "A folder is made"))))
       ;; conflicts
       (should (equal (funcall untouched merge)
                      (format "✗ aa: not merged: conflict in hello.py; the merge was aborted, %s is as it was\nNothing was pushed." base)))
       (should (equal (funcall untouched (lambda () (funcall mission base)))
                      "Conflict in hello.py; nothing was changed.  Merge it by hand (git merge xide/m/integrate)"))
       ;; into a branch that is checked out nowhere, and that went on
       (let ((tmp (xide-mission--checked-out repo "aa")))
         (xide-test--git tmp "checkout" "-q" "side")
         (xide-test--write tmp "s.txt" "s\n")
         (xide-test--git tmp "add" ".")
         (xide-test--git tmp "commit" "-qm" "s")
         (xide-test--git tmp "branch" "-f" "low")
         (xide-test--git tmp "checkout" "-q" "aa"))
       (funcall untouched (lambda ()
                            (should (string-match-p "\\`✓ aa: merged aa into side, 1 commit (merge commit)" (funcall merge "side")))
                            (should (eq (funcall mission "low") 'merged))
                            (should (eq (funcall mission "ff") 'merged))))
       (should (equal (mapcar parents '("side" "low")) '(2 2)))
       (should (equal (xide--git repo "rev-parse" "ff") (xide--git repo "rev-parse" "xide/m/integrate")))
       (dolist (b '("side" "low"))
         (should (string-match-p "x = 1" (xide--git repo "show" (concat b ":hello.py"))))
         (should (equal (xide--git repo "show" (concat b ":s.txt")) "s"))
         (should (string-match-p "\\`Merge \\(aa: \\|mission m: All of it\\)" (xide--git repo "log" "-1" "--format=%s" b)))))
     ;; into the project's folder, where files are changed and staged by now
     (xide-test--git repo "checkout" "-q" "-B" base "side~1")
     (xide-test--git repo "commit" "-q" "--allow-empty" "-m" "on")
     (let ((into (symbol-function 'xide-lead--merge-into)))
       (cl-letf (((symbol-function 'xide-lead--merge-into)
                  (lambda (&rest args)
                    (xide-test--write repo "src/util.js" "mine\n" "s.txt" "staged\n")
                    (xide-test--git repo "add" "src/util.js")
                    (apply into args))))
         (should (string-match-p "\\`✓ aa: merged aa into .*(merge commit)" (funcall merge)))))
     (should (string-match-p "x = 1" (xide-test--text "hello.py" repo)))
     (should (equal (xide--git repo "status" "--porcelain") " M s.txt\nM  src/util.js"))
     (should (equal (funcall parents base) 2))
     ;; a hook looks at it: git merges in the folder, but not over files that you changed since
     (xide-test--git repo "reset" "-q" "--hard" "side~1")
     (xide-test--git repo "commit" "-q" "--allow-empty" "-m" "on")
     (xide-test--hook repo "commit-msg" "echo hook >> \"$1\"")
     (let ((pv (xide-mission-merge-preview p base)))
       (xide-test--write repo "s.txt" "mine\n")
       (should (string-prefix-p "you have changed files there since you looked; nothing was changed."
                                (cadr (should-error (xide-mission--merge-do p pv) :type 'user-error))))
       (xide-test--git repo "checkout" "-q" "s.txt")
       (should (eq (funcall mission base) 'merged))
       (should (string-suffix-p "hook" (xide--git repo "log" "-1" "--format=%B")))))))

(ert-deftest xide-test-merge-rules ()
  "What you have set for merges, and hooks that look at them, are heard."
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((rules (lambda (&rest said) (xide-mission--merge-rules repo repo (string-join said "\n"))))
           (merged (lambda (tip) (xide-mission--merge-aside repo (xide--git repo "rev-parse" base) tip "m"
                                                            (xide-mission--merge-rules repo repo)))))
      (should-not (funcall rules))
      (should-not (funcall rules "commit.gpgsign true" "commit.gpgsign false"))
      (dolist (on '("commit.gpgsign true" "commit.gpgsign" "commit.gpgsign Yes"))
        (should (equal (funcall rules "commit.gpgsign false" on) '("-S"))))
      (dolist (set '("merge.ff false" "merge.log true" "branch.main.mergeoptions --no-ff"))
        (should (eq (funcall rules "commit.gpgsign true" set) t)))
      (should (eq (funcall rules "hook.check.command x") 'hooks))
      ;; hooks: git's own examples and others count for nothing, and it is git that says where they are
      (xide-test--hook repo "commit-msg.sample" "exit 1")
      (xide-test--hook repo "pre-commit" "exit 1")
      (should-not (funcall rules))
      (xide-test--write repo ".husky/_/commit-msg" "a stub\n" ".husky/pre-commit" "x\n" "my/hooks/commit-msg" "x\n")
      (should-not (funcall rules "core.hookspath .husky/_"))
      (should (eq (funcall rules "core.hookspath my/hooks") 'hooks))
      (xide-test--write repo ".husky/prepare-commit-msg" "x\n")
      (should (eq (funcall rules "core.hookspath .husky/_") 'hooks))
      ;; they do not run for a fast-forward
      (xide-test--git repo "checkout" "-q" "-b" "ahead")
      (xide-test--git repo "commit" "-q" "--allow-empty" "--no-verify" "-m" "ahead")
      (xide-test--hook repo "commit-msg" "exit 1")
      (should (equal (funcall merged (xide--git repo "rev-parse" "ahead")) (xide--git repo "rev-parse" "ahead")))
      (xide-test--git repo "checkout" "-q" base)
      (xide-test--git repo "commit" "-q" "--allow-empty" "--no-verify" "-m" "on")
      (should-not (funcall merged "ahead"))
      (delete-file (expand-file-name ".git/hooks/commit-msg" repo))
      (skip-unless (null (car (xide-mission--merge-tree repo base "ahead"))))
      (let ((new (funcall merged "ahead")))
        (should (equal (xide--git repo "log" "-1" "--format=%s %P" new)
                       (concat "m " (xide--git repo "rev-parse" base) " " (xide--git repo "rev-parse" "ahead")))))
      ;; signed, as yours are
      (skip-unless (not (eq system-type 'windows-nt)))
      (let ((gpg (expand-file-name ".git/gpg" repo)))
        (xide-test--write repo gpg "#!/bin/sh\ncat > /dev/null\necho '[GNUPG:] SIG_CREATED ' >&2\necho '-----BEGIN PGP SIGNATURE-----'\necho '-----END PGP SIGNATURE-----'\n")
        (set-file-modes gpg #o755)
        (dolist (set `(("gpg.format" "openpgp") ("gpg.program" ,gpg) ("user.signingkey" "t") ("commit.gpgsign" "true")))
          (apply #'xide-test--git repo "config" set)))
      (should (string-match-p "^gpgsig " (xide--git repo "cat-file" "commit" (funcall merged "ahead"))))))))

(ert-deftest xide-test-merge-half-written ()
  "Git ends while it writes the files of a merge, as Emacs exits or as it
cannot write one of them: what it has written goes, what was there comes back."
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((tree (symbol-function 'xide-mission--merge-tree)))
    (dolist (old-git '(nil t))
      (cl-letf (((symbol-function 'xide-mission--merge-tree) (if old-git (lambda (&rest _) (list 'unknown)) tree)))
        (xide-test--with-env
         (xide-test--with-gate
          (let* ((inhibit-message t) (process-environment (append xide-test--somebody process-environment))
                 (lead (xide-lead repo)) said dir
                 (merge (lambda () (setq said nil)
                          (xide-lead-call lead "merge_agents" '((agents . ["aa"])) (lambda (text _) (push text said)))))
                 (clean (lambda ()
                          (should (equal (xide--git repo "status" "--porcelain" "-uall") "?? mine.txt"))
                          (should (equal (directory-files repo nil "\\`[^.]") '("gated.txt" "hello.py" "mine.txt" "src")))
                          (should (equal (xide--git repo "log" "-1" "--format=%s") "later")))))
            (funcall open)
            (setq dir (xide-agent-root (xide-test--lead-agent repo "aa" "aa")))
            (xide-test--edit dir "hello.py" "x = 0" "x = 1")
            (delete-file (expand-file-name "src/util.js" dir))
            ;; (git writes them in the order of their names)
            (xide-test--write dir "a/b/new.txt" "new\n" "z/gated.txt" "through\n")
            (xide-test--git dir "add" ".")
            (xide-test--git dir "commit" "-qm" "aa")
            (xide-test--git repo "commit" "-q" "--allow-empty" "-m" "later")
            (xide-test--write repo "mine.txt" "mine\n")
            ;; git waits for the filter of the last file when the others are there
            (delete-file gate)
            (funcall merge)
            (should (xide-test--wait (lambda () (string-match-p "x = 1" (or (xide-test--text "hello.py" repo) "")))))
            (should (equal (directory-files repo nil "\\`[^.]") '("a" "gated.txt" "hello.py" "mine.txt" "z")))
            ;; (one may be there in part)
            (xide-test--write repo "hello.py" "import")
            (let ((xide--exiting nil)) (xide-test--exit 0.1))
            (funcall clean)
            (should-not (file-exists-p (expand-file-name ".git/index.lock" repo)))
            (setq xide-lead--merging nil xide-mission--jobs nil)
            ;; the filter fails
            (funcall open "no such object")
            (funcall merge)
            (should (xide-test--wait (lambda () said)))
            (should (string-match-p "\\`✗ aa: not merged: git merge failed (.*no such object" (car said)))
            (funcall clean)
            ;; at last it works
            (funcall open)
            (funcall merge)
            (should (xide-test--wait (lambda () said)))
            (should (string-match-p "\\`✓ aa: merged" (car said)))
            (should (equal (xide-test--text "z/gated.txt" repo) "through\n")))))))))

(ert-deftest xide-test-exit-given-up ()
  "You type C-g while Emacs waits for git before it exits: it stays, and what
git does for XIDE goes on as if nothing had been."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-gate
    (let* ((inhibit-message t) (process-environment (append xide-test--somebody process-environment))
           (xide--exiting nil) told committed
           (await (symbol-function 'xide--await-git))
           (dir (xide--worktree-make repo (xide--new-worktree-dir repo "side") "side" base)))
      (xide--when-made dir (lambda (err) (push (or err 'made) told)))
      (xide-test--write repo "new.txt" "new\n")
      (xide-test--hook repo "pre-commit" (xide-test--gate gate))
      (xide-mission--commit repo "new" (lambda (err) (push (or err 'done) committed)))
      (should (xide-test--wait (lambda () (when-let* ((job (car xide-mission--jobs))) (member "commit" (process-command (cdr job)))))))
      (cl-letf (((symbol-function 'xide--await-git) (lambda (_) (funcall await 0.05) (signal 'quit nil))))
        (should (equal (condition-case nil (xide--exit) (quit 'quit)) 'quit)))
      ;; one is done before Emacs is back at its work, the other later
      (should xide--exiting)
      (should-not (or told committed))
      (funcall open)
      (should (xide-test--wait (lambda () (and told committed))))
      (should (equal (list told committed) '((made) (done))))
      (should-not (or xide--exiting xide-mission--jobs xide--making))
      (should (equal (xide--git repo "log" "-1" "--format=%s") "new"))))))

(ert-deftest xide-test-mission-cut-short ()
  "Emacs exits while git merges an item of a mission: nothing half done
stays, and the next Emacs merges it, or this one, when it stays after all."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-missions
   (dolist (stays '(t nil))
     (let* ((p (xide-test--mission repo (if stays "m" "n") '("1" "one") '("2" "two")))
            (await (symbol-function 'xide--await-git))
            (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
            (ig (progn (xide-mission-dispatch p) (cdr (xide-mission--get p :integrate))))
            (made (lambda () (directory-files ig nil "\\.txt\\'"))))
       (dolist (id '("1" "2"))
         (xide-test--write (xide-test--item p id :worktree) (concat id ".txt") id)
         (setf (xide-agent-messages (xide-test--item p id 'worker)) (list (list :role 'assistant :text "VERDICT: PASS"))
               (xide-agent-status (xide-test--item p id 'worker)) 'done))
       (xide-test--hook repo "pre-merge-commit"
                        (format "[ -e 2.txt ] || exit 0; touch '%s.in'; %s" gate (xide-test--gate gate)))
       (xide-mission-advance p)
       (should (xide-test--wait (lambda () (file-exists-p (concat gate ".in")))))
       (should (equal (xide-test--states p) '(merged passed)))
       (if (not stays) (let ((xide--exiting nil)) (xide-test--exit 0.1))
         (cl-letf (((symbol-function 'xide--await-git) (lambda (_) (funcall await 0.1)))) (xide--exit)))
       (should (equal (xide--git ig "status" "--porcelain") ""))
       (should (equal (funcall made) '("1.txt")))
       (write-region "" nil gate nil 'silent)
       (if (not stays)
           (progn (setq xide-mission--jobs nil) (clrhash xide-mission--merges))
         (xide-test--merged p)
         (should-not xide--exiting)
         (should (equal (xide-test--states p) '(merged failed)))
         (should (equal (xide-test--item p "2" :note) "merge failed: git was ended")))
       (xide-mission-resume p)
       (xide-test--merged p)
       (should (equal (xide-test--states p) '(merged merged)))
       (should (equal (funcall made) '("1.txt" "2.txt")))))))

(ert-deftest xide-test-branch-by-another-name ()
  "A branch may be another name of one that is checked out (git symbolic-ref):
what is merged into it goes to that folder."
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((aa (xide-test--lead-agent repo "aa" "aa")) (dir (xide-agent-root aa)) (lead (xide-lead repo)))
      (xide-test--write dir "aa.txt" "new\n")
      (xide-test--git repo "symbolic-ref" "refs/heads/alias" (concat "refs/heads/" base))
      (xide-test--git repo "symbolic-ref" "refs/heads/to-aa" "refs/heads/aa")
      (should (equal (xide-mission--checked-out repo "alias") (directory-file-name repo)))
      (should-not (xide-mission--checked-out repo "none"))
      (should (string-match-p "\\`✓ aa: merged aa into alias, 1 commit (fast-forward)"
                              (car (xide-test--lead-call lead "merge_agents" '((agents . ["aa"]) (into . "alias"))))))
      (should (equal (xide-test--text "aa.txt" repo) "new\n"))
      (should (equal (xide--git repo "status" "--porcelain") ""))
      ;; by its other name in HEAD: git tells the one it has
      (xide-test--git repo "symbolic-ref" "HEAD" "refs/heads/alias")
      (xide-test--git dir "symbolic-ref" "HEAD" "refs/heads/to-aa")
      (should (equal (list (xide-git--branch repo) (xide-git--branch dir)) (list base "aa")))
      (xide-test--git repo "symbolic-ref" "HEAD" (concat "refs/heads/" base))
      (should (equal (xide-git--branch repo) base))
      (xide-test--git repo "pack-refs" "--all")
      (should (equal (xide-git--branch repo) base))
      ;; (git can keep HEAD as a symbolic link)
      (xide-test--git repo "commit" "-q" "--allow-empty" "-m" "loose again")
      (xide-test--git repo "-c" "core.preferSymlinkRefs=true" "symbolic-ref" "HEAD" (concat "refs/heads/" base))
      (should (equal (xide-git--branch repo) base))))))

(ert-deftest xide-test-lead-in-a-submodule ()
  "The project is a submodule: its folder is where its branch is checked out."
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let ((lib repo) (super (xide-dir (xide-test--repo))) lead aa)
      (xide-test--git super "-c" "protocol.file.allow=always" "submodule" "--quiet" "add" lib "libs/lib")
      (setq repo (expand-file-name "libs/lib/" super) xide-project repo xide-projects (list repo)
            aa (xide-test--lead-agent repo "aa" "aa") lead (xide-lead repo))
      (should (equal (xide-mission--checked-out (xide--repo-top repo) base) (directory-file-name repo)))
      (xide-test--write (xide-agent-root aa) "aa.txt" "new\n")
      (should (string-match-p (format "\\`✓ aa: merged aa into %s, 1 commit (fast-forward)" base)
                              (car (xide-test--lead-call lead "merge_agents" '((agents . ["aa"]))))))
      (should (equal (xide-test--text "aa.txt" repo) "new\n"))
      ;; what you have changed there is seen
      (xide-test--write repo "hello.py" "mine\n")
      (should (string-match-p "1 file uncommitted in .*libs/lib: commit or stash them first"
                              (car (xide-test--lead-call lead "merge_agents" '((agents . ["aa"]))))))))))

(ert-deftest xide-test-leads-of-one-repository ()
  "Two projects may be folders of one repository: their leads merge there one
after the other."
  (xide-test--with-env
   (xide-test--with-lead-repo
    (xide-test--write repo "web/index.js" "web\n" "api/main.py" "api\n")
    (xide-test--git repo "add" ".")
    (xide-test--git repo "commit" "-qm" "two projects")
    (let* ((inhibit-message t) (web (expand-file-name "web/" repo)) (api (expand-file-name "api/" repo)) said (most 0)
           (start (symbol-function 'xide-lead--merge-into)))
      (setq xide-project web xide-projects (list web api))
      (pcase-dolist (`(,home . ,name) `((,web . "w") (,api . "a")))
        (let ((a (xide-test--lead-agent home name name)))
          (xide-test--write (xide-agent-root a) (concat name ".txt") "new\n")))
      (cl-letf (((symbol-function 'xide-lead--merge-into)
                 (lambda (&rest args) (setq most (max most (length xide-lead--merging))) (apply start args))))
        (pcase-dolist (`(,home . ,name) `((,web . "w") (,api . "a")))
          (xide-lead-call (xide-lead home) "merge_agents" `((agents . [,name])) (lambda (text _) (push (cons name text) said))))
        (should (xide-lead--merging-p api))
        (should-not (xide-lead--merging-p (xide-test--repo)))
        (should (xide-test--wait (lambda () (cdr said)))))
      (should (equal (mapcar #'car said) '("a" "w")))
      (should (= most 1))
      (dolist (s said) (should (string-match-p "\\`✓ \\(.\\): merged \\1 into" (cdr s))))
      (should (equal (xide--git repo "status" "--porcelain") ""))))))

(ert-deftest xide-test-lead-waits-for-worktree ()
  "The lead asks about an agent whose worktree git still writes: Emacs goes
on, and the answer comes when the files are there."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-gate
    (let* ((dir (xide--worktree-make repo (xide--new-worktree-dir repo "side") "side" base)) said
           (lead (xide-lead repo)))
      (xide-agent-create :name "side" :root dir :worktree dir :home repo :branch "side" :provider 'mockant :model "mock-a")
      (xide-lead-call lead "fleet" nil (lambda (text _) (push text said)))
      (should-not (xide-test--wait (lambda () said) 0.3))
      (should (xide--making dir))
      (funcall open)
      (should (xide-test--wait (lambda () said)))
      (should (string-match-p "branch side in .*; nothing uncommitted" (car said)))))))

(ert-deftest xide-test-in-git ()
  "Where a folder is in git is asked once, until its .git is another one."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (tmp (xide-dir (make-temp-file "xide-in" t)))
          (xide-worktree-directory (expand-file-name "made" tmp))
          (at (lambda (name) (file-name-as-directory (expand-file-name name tmp))))
          (call (symbol-function 'xide--call-git)) (asked 0)
          ;; what git says of DIR when it is asked anew
          (now (lambda (dir)
                 (when-let* ((common (xide--git dir "rev-parse" "--path-format=absolute" "--git-common-dir")))
                   (list (if (string-suffix-p "/.git" common) (file-name-directory common)
                           (file-name-as-directory (or (xide--git dir "rev-parse" "--show-toplevel") dir)))
                         (or (xide--git dir "rev-parse" "--show-prefix") "")
                         (file-name-as-directory common))))))
     (cl-letf (((symbol-function 'xide--call-git) (lambda (&rest args) (cl-incf asked) (apply call args))))
       (xide-test--git repo "worktree" "add" "-q" (funcall at "wt") "-b" "wt")
       ;; without a work tree of its own, as some have it who only use worktrees
       (xide-test--git repo "clone" "-q" "--bare" "." (funcall at "bare.git"))
       (xide-test--git (funcall at "bare.git") "worktree" "add" "-q" (funcall at "of-bare") "-b" "x")
       (xide-test--git repo "clone" "-q" "--bare" "." (funcall at "hidden/.git"))
       (xide-test--git (funcall at "hidden") "worktree" "add" "-q" "inside" "-b" "y")
       (dolist (dir (list repo (concat repo "src/") (funcall at "wt") (funcall at "wt/src") (funcall at "of-bare")
                          (funcall at "of-bare/src") (funcall at "hidden") (funcall at "hidden/inside")))
         (let ((is (funcall now dir)))
           (should is)
           (should (equal (xide--in-git dir) is))
           (setq asked 0)
           (should (equal (xide--in-git dir) is))
           (should (equal (xide--in-git (directory-file-name dir)) is))
           (should (equal (xide--repo-top dir) (car is)))
           (should (= asked 0))))
       (should (equal (xide--in-git (funcall at "bare.git")) (funcall now (funcall at "bare.git"))))
       (should-not (xide--in-git tmp))
       (should-not (xide--repo-top tmp))
       ;; a worktree that XIDE makes needs no question, as a rule
       (dolist (top (list repo (funcall at "hidden") (funcall at "bare.git")))
         (let ((dir (xide--worktree-make top (xide--new-worktree-dir top "made") "made" "HEAD")))
           (setq asked 0)
           (let ((it (xide--in-git dir)))
             (should (= asked (if (string-suffix-p "bare.git/" top) 1 0)))
             (should-not (xide--made-now dir))
             (should (equal it (funcall now dir)))
             (should (equal it (xide--in-git dir))))
           ;; its folder is a worktree of another repository now
           (delete-directory dir t)
           (xide-test--git (funcall at "bare.git") "worktree" "add" "-q" "-f" dir "x")
           (should (equal (xide--in-git dir) (funcall now dir)))))
       ;; a folder becomes a repository, and is none any more
       (let ((sub (concat repo "src/")))
         (xide-test--git sub "init" "-q")
         (should (equal (xide--in-git sub) (funcall now sub)))
         (should (equal (xide--repo-top sub) sub))
         (delete-directory (concat sub ".git") t)
         (should (equal (xide--repo-top sub) repo))
         (delete-directory (concat repo ".git") t)
         (should-not (xide--in-git sub))
         (should-not (xide--in-git repo))
         (xide-test--git repo "init" "-q")
         (should (equal (xide--in-git repo) (funcall now repo))))))))

(ert-deftest xide-test-git-each ()
  "What git is asked side by side it answers as if asked in turn."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (flag (expand-file-name "flag" repo))
          (alias (lambda (text) (list repo "-c" (concat "alias.do=!" text) "do")))
          (asks `((,repo "status" "--porcelain") ; a line that begins with a space
                  (,repo "rev-parse" "HEAD")
                  (,repo "rev-parse" "--verify" "nowhere")
                  ("/no/such/folder" "status")
                  (,repo "log" "-1" "--format=")
                  (,repo "diff" "--stat")
                  ;; more than a pipe holds, also of what it complains of
                  ,(funcall alias "seq 30000 >&2; seq 30000; seq 30000 >&2")
                  ,(funcall alias "echo x; exit 3")
                  ,@(mapcar (lambda (n) (list repo "log" "-1" (format "--format=%d %%s" n))) (number-sequence 1 12))))
          (left (lambda ()
                  (append (seq-filter (lambda (b) (string-prefix-p " *xide-git*" (buffer-name b))) (buffer-list))
                          (seq-filter (lambda (p) (string-prefix-p "xide-git" (process-name p))) (process-list))))))
     (xide-test--write repo "hello.py" "x = 1\n" "分支.txt" "n\n")
     (let ((said (mapcar (lambda (ask) (apply #'xide--git ask)) asks)) told)
       (should (equal (car said) " M hello.py\n?? 分支.txt"))
       (should (equal (seq-take (mapcar #'null said) 5) '(nil nil t t nil)))
       (should (equal (xide--git-each asks) said))
       (should (equal (xide--git-each (list (car asks))) (list (car said))))
       (should-not (xide--git-each nil))
       ;; and while Emacs does not wait for it
       (xide--aside (lambda () (xide--git-each asks)) (lambda (value err) (push (list value err) told)))
       (should (xide-test--wait (lambda () told)))
       (should (equal told (list (list said nil)))))
     ;; the first can only end once the second runs
     (let ((asks (list (funcall alias (format "for i in $(seq 500); do test -e '%s' && echo met && exit; sleep 0.01; done" flag))
                       (funcall alias (format "touch '%s'; echo two" flag)))))
       (should (equal (xide--git-each asks) '("met" "two"))))
     (should-not (funcall left))
     ;; `C-g' ends them all
     (should (condition-case nil
                 (cl-letf (((symbol-function 'accept-process-output) (lambda (&rest _) (signal 'quit nil))))
                   (ignore (xide--git-each (list (funcall alias "sleep 20") (funcall alias "sleep 21")))))
               (quit t)))
     (should (xide-test--wait (lambda () (not (funcall left))) 5)))))

(ert-deftest xide-test-aside ()
  "What asks git one thing after the other, as a plain function does, and
holds nobody up: git runs each command once, some side by side."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (start (symbol-function 'xide--git-start)) (asked nil) (now 0) (most 0) told
          (tell (lambda (value err) (push (list value err) told)))
          (wait (lambda () (should (xide-test--wait (lambda () told))) (pop told)))
          (look (lambda ()
                  (let ((branch (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")))
                    (list branch (xide--git repo "log" "-1" "--format=%s" branch)
                          (xide--git repo "rev-parse" "--abbrev-ref" "HEAD")
                          (xide--git repo "rev-parse" "--verify" "nowhere")
                          (xide--git "/no/such/folder" "status")
                          (car (xide-mission--git repo "rev-parse" "--verify" "nowhere"))
                          (string-match-p "fatal: Needed" (cdr (xide-mission--git repo "rev-parse" "--verify" "nowhere"))))))))
     (cl-letf (((symbol-function 'xide--git-start)
                (lambda (to args then)
                  (push args asked)
                  (setq now (1+ now) most (max most now))
                  (funcall start to args (lambda (said) (cl-decf now) (funcall then said))))))
       ;; the same as if Emacs waited, and git was asked each thing once
       (xide--aside look tell)
       (should-not told)
       (let ((there (funcall wait)))
         (should (equal there (list (funcall look) nil))))
       (should-not told)
       (should (= (length asked) 4))
       ;; an error, before and after git said something
       (xide--aside (lambda () (error "No")) tell)
       (should (equal (funcall wait) '(nil (error "No"))))
       (xide--aside (lambda () (error "On %s" (xide--git repo "log" "-1" "--format=%s"))) tell)
       (should (equal (error-message-string (cadr (funcall wait))) (concat "On " (xide--git repo "log" "-1" "--format=%s"))))
       ;; side by side, in order, each thing once; not all of git at a time
       (setq asked nil most 0)
       (let ((each (lambda () (xide--await-each (lambda (n) (list n (xide--git repo "rev-parse" "HEAD") (xide--git repo "log" (format "-%d" n) "--format=%s")))
                                                (number-sequence 1 40)))))
         (xide--aside each tell)
         (should (equal (funcall wait) (list (funcall each) nil))))
       (should (= (length asked) 41))
       (should (<= 2 most (max 2 (num-processors))))
       ;; what git has to say besides its answer stays apart
       (xide-test--write repo "hello.py" "x = 1\r\ny = 2\n")
       (let ((mixed (lambda () (xide--git repo "-c" "core.autocrlf=input" "-c" "core.safecrlf=warn" "diff" "--stat"))))
         (should (string-match-p "warning" (cdr (xide-mission--git repo "-c" "core.autocrlf=input" "-c" "core.safecrlf=warn" "diff" "--stat"))))
         (xide--aside mixed tell)
         (let ((said (car (funcall wait))))
           (should (string-match-p "\\` hello.py" said))
           (should-not (string-match-p "warning" said)))))
     (should-not (seq-filter (lambda (b) (string-prefix-p " *xide-git*" (buffer-name b))) (buffer-list))))))

(ert-deftest xide-test-lead-mcp ()
  "The lead's tools as an MCP server inside XIDE: the JSON-RPC Claude Code
speaks over its pipe, its arguments, and the same tools for API agents."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (_ (setq xide-project repo xide-projects (list repo)))
          (lead (xide-lead repo))
          (other (xide-agent-create :name "other" :root repo :home repo))
          (rpc (lambda (msg)
                 (let (answer)
                   (xide-cc--mcp lead `((server_name . "xide") (message . ,msg)) (lambda (a) (setq answer a)))
                   (should (xide-test--wait (lambda () answer)))
                   (xide-json-decode (xide-json-encode answer)))))
          (names '("fleet" "agent_log" "agent_diff" "merge_preview" "wait_for_agents"
                   "tell_agent" "stop_agent" "merge_agents")))
     (let ((r (funcall rpc '((jsonrpc . "2.0") (id . 0) (method . "initialize")
                             (params . ((protocolVersion . "2025-11-25") (capabilities)))))))
       (should (equal (alist-get 'id r) 0))
       (should (equal (xide-alist-path r 'result 'protocolVersion) "2025-11-25"))
       (should (equal (xide-alist-path r 'result 'serverInfo 'name) "xide"))
       (should (assq 'tools (xide-alist-path r 'result 'capabilities))))
     ;; a notification gets the bare ack the Agent SDK sends
     (should (equal (let (answer)
                      (xide-cc--mcp lead '((server_name . "xide")
                                           (message . ((jsonrpc . "2.0") (method . "notifications/initialized"))))
                                    (lambda (a) (setq answer (xide-json-encode a))))
                      answer)
                    "{\"jsonrpc\":\"2.0\",\"result\":{}}"))
     (let ((tools (append (xide-alist-path (funcall rpc '((jsonrpc . "2.0") (id . 1) (method . "tools/list")))
                                           'result 'tools)
                          nil)))
       (should (equal (mapcar (lambda (tl) (alist-get 'name tl)) tools) names))
       (dolist (tl tools)
         (should (equal (xide-alist-path tl 'inputSchema 'type) "object"))
         ;; loaded up front, not behind Claude Code's ToolSearch
         (should (eq (xide-alist-path tl '_meta 'anthropic/alwaysLoad) t))))
     (let ((r (funcall rpc '((jsonrpc . "2.0") (id . 2) (method . "tools/call")
                             (params . ((name . "fleet") (arguments)))))))
       (should (equal (alist-get 'id r) 2))
       (should (eq (xide-alist-path r 'result 'isError) :false))
       (should (string-match-p "1 agent:\n\n## other" (xide-alist-path r 'result 'content 0 'text))))
     (let ((r (funcall rpc '((jsonrpc . "2.0") (id . 3) (method . "tools/call")
                             (params . ((name . "agent_log") (arguments . ((agent . "ghost")))))))))
       (should (eq (xide-alist-path r 'result 'isError) t))
       (should (string-match-p "No agent called" (xide-alist-path r 'result 'content 0 'text))))
     ;; plan mode: only the tools that look
     (setf (xide-agent-mode lead) 'plan)
     (should (= (length (xide-alist-path (funcall rpc '((jsonrpc . "2.0") (id . 4) (method . "tools/list")))
                                         'result 'tools))
                5))
     (should (string-match-p "No tool merge_agents in plan mode"
                             (xide-alist-path (funcall rpc '((jsonrpc . "2.0") (id . 5) (method . "tools/call")
                                                             (params . ((name . "merge_agents")))))
                                              'result 'content 0 'text)))
     (setf (xide-agent-mode lead) 'edit)
     (should (equal (xide-alist-path (funcall rpc '((jsonrpc . "2.0") (id . 6) (method . "resources/list")))
                                     'error 'code)
                    -32601))
     ;; Claude Code's arguments: the server, the tools that need no asking,
     ;; the lead's instructions, no tools that write
     (let ((args (xide-cc--args lead)))
       (should (equal (xide-alist-path (xide-json-decode (cadr (member "--mcp-config" args))) 'mcpServers 'xide)
                      '((type . "sdk") (name . "xide"))))
       (should (equal (split-string (cadr (member "--allowedTools" args)) ",")
                      (mapcar (lambda (n) (concat "mcp__xide__" n)) (seq-take names 5))))
       (should (string-prefix-p "You are the lead of the XIDE project" (cadr (member "--append-system-prompt" args))))
       (should (member "Edit,Write,MultiEdit,NotebookEdit" args)))
     (should-not (member "--mcp-config" (xide-cc--args other)))
     (let (answer)
       (xide-cc--mcp other '((server_name . "xide") (message . ((id . 1) (method . "tools/list")))) (lambda (a) (setq answer a)))
       (should (xide-alist-path answer 'error)))
     ;; the CLI's names for the tools, and which ask
     (let ((c (xide-cc--call lead "t1" "mcp__xide__merge_agents" '((agents . ["a"])))))
       (should (equal (plist-get c :name) "merge_agents"))
       (should (eq (xide-cc--kind c) 'other)))
     (should (eq (xide-cc--kind (xide-cc--call lead "t2" "mcp__xide__fleet" nil)) 'read))
     (should (equal (plist-get (xide-cc--call lead "t3" "mcp__other__fleet" nil) :name) "mcp__other__fleet"))
     (should (eq (xide-cc--kind (xide-cc--call lead "t4" "mcp__other__fleet" nil)) 'other))
     ;; API providers: the same tools in XIDE's own loop
     (setf (xide-agent-provider lead) 'mockant (xide-agent-model lead) "mock-a")
     (should (equal (last (mapcar #'car (xide-agent--tools lead)) 8) names))
     (should (xide-agent--needs-approval lead (list :name "merge_agents" :input nil)))
     (should-not (xide-agent--needs-approval lead (list :name "fleet" :input nil)))
     (setf (xide-agent-mode lead) 'yolo)
     (should-not (xide-agent--needs-approval lead (list :name "merge_agents" :input nil)))
     (setf (xide-agent-mode lead) 'edit)
     (let (res)
       (xide-agent--exec lead (list :name "fleet" :input nil) (lambda (r e) (push (cons r e) res)))
       (should (xide-test--wait (lambda () res)))
       (should-not (cdr res))
       (setq res (car res))
       (should (string-match-p "## other" (car res)))
       (should-not (cdr res))
       ;; what needs no git is there at once, an error too
       (xide-agent--exec lead (list :name "agent_log" :input '((agent . "ghost"))) (lambda (r e) (setq res (cons r e))))
       (should (string-match-p "No agent called" (car res)))
       (should (cdr res))
       (xide-agent--exec lead (list :name "merge_preview" :input nil) (lambda (r e) (setq res (cons r e))))
       (should (xide-test--wait (lambda () (equal res '("Name at least one agent" . t))))))
     (let (res)
       (xide-agent--exec lead (list :name "wait_for_agents" :input '((agents . ["other"]))) (lambda (r e) (push (cons r e) res)))
       (should (= (length res) 1))
       (should (string-match-p "other is not working" (caar res)))
       (should-not (cdr res)))
     (should (string-prefix-p "You are the lead" (xide-agent--system-prompt lead)))
     (should-not (member "fleet" (mapcar #'car (xide-agent--tools other))))
     ;; how its steps read in the chat and on the phone
     (should (equal (xide-chat--tool-target (list :name "merge_agents" :input '((agents . ["a" "b"]) (into . "main"))))
                    "a, b → main"))
     (should (equal (xide-chat--tool-target (list :name "tell_agent" :input '((agent . "a") (message . "line 1\nline 2"))))
                    "a: line 1 line 2"))
     (should (equal (nth 1 (xide-chat--tool-style "merge_preview")) "Merge?")))))

(ert-deftest xide-test-lead-claude-code ()
  "A lead on Claude Code: the CLI meets XIDE's MCP server at start and calls
its tools over the pipe; a tool that acts on an agent asks first."
  (xide-test--start-server)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo)))
           (xide-default-provider 'claude-code)
           (_ (setq xide-project repo xide-projects (list repo)))
           (worker (xide-agent-create :name "worker" :root repo :home repo :provider 'mockant :model "mock-a"))
           (lead (xide-lead repo))
           (told nil)
           (orig (symbol-function 'xide-agent-send)))
      (xide-cc-refresh-account)
      (should (xide-test--wait #'xide-cc-ready-p 5))
      ;; its console says what it is for, once
      (with-current-buffer (xide-chat-buffer lead)
        (should (string-match-p "Lead of .*: ask how the agents are doing" (buffer-string))))
      (should (eq (xide-lead repo) lead))
      (with-current-buffer (xide-chat-buffer lead)
        (should (= (how-many "Lead of " (point-min) (point-max)) 1)))
      ;; a tool that looks: no question asked
      (xide-agent-send lead "mcp:fleet {}")
      (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'done)) 15))
      (should (string-match-p "MCP said: Project" (xide-agent-last-report lead)))
      (let ((m (json-parse-string
                (car (last (split-string (with-temp-buffer (insert-file-contents (concat log ".mcp"))
                                                           (buffer-string))
                                         "\n" t)))
                :object-type 'alist :array-type 'list)))
        (should (equal (xide-alist-path m 'init 'result 'serverInfo 'name) "xide"))
        (should (equal (xide-alist-path m 'ack 'result) nil))
        (should (equal (alist-get 'tools m)
                       '("fleet" "agent_log" "agent_diff" "merge_preview" "wait_for_agents"
                         "tell_agent" "stop_agent" "merge_agents"))))
      (should (member "--mcp-config" (car (last (xide-test--claude-runs log)))))
      (with-current-buffer (xide-chat-buffer lead)
        (should (string-match-p "Fleet +every agent" (buffer-string))))
      ;; a tool that acts: approved first, then done
      (cl-letf (((symbol-function 'xide-agent-send)
                 (lambda (a text) (if (eq a worker) (push text told) (funcall orig a text)))))
        (xide-agent-send lead "mcp:tell_agent {\"agent\": \"worker\", \"message\": \"Rebase please\"}")
        (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'waiting)) 15))
        (should (equal (plist-get (xide-agent-pending-call lead) :name) "tell_agent"))
        (should-not told)
        ;; on the phone: whom it tells, and all of the message
        (let ((w (xide-remote--waiting lead)))
          (should (equal (plist-get w :verb) "Tell"))
          (should (equal (plist-get w :target) "worker"))
          (should (equal (plist-get w :message) "Rebase please")))
        (xide-agent-approve lead)
        (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'done)) 15))
        (should (string-match-p "Rebase please" (car told)))
        (should (string-match-p "MCP said: Sent: worker is on it" (xide-agent-last-report lead)))
        (with-current-buffer (xide-chat-buffer lead)
          (should (string-match-p "Tell +worker: Rebase please" (buffer-string)))
          (should (string-match-p "^Sent: worker is on it" (buffer-string))))
        ;; denied: nothing happens
        (xide-agent-send lead "mcp:stop_agent {\"agent\": \"worker\"}")
        (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'waiting)) 15))
        (xide-agent-deny lead)
        (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'done)) 15))
        (should (string-match-p "OK, not done" (xide-agent-last-report lead)))
        (should (= (length told) 1)))
      ;; it meets the tools as it starts, which it does before the message
      (let* ((met (lambda () (with-temp-buffer (insert-file-contents (concat log ".mcp"))
                                               (count-lines (point-min) (point-max)))))
             (n (funcall met)))
        (should (xide-test--wait (lambda () (not (xide-agent-proc lead))) 5))
        (with-current-buffer (xide-chat-input-buffer lead) (goto-char (point-max)) (insert "mcp:fleet {}"))
        (should (xide-test--wait (lambda () (> (funcall met) n)) 10))
        (should (eq (xide-agent-status lead) 'done))
        (with-current-buffer (xide-chat-input-buffer lead) (xide-chat-send))
        (should (eq (xide-agent-status lead) 'working))
        (should (xide-test--wait (lambda () (eq (xide-agent-status lead) 'done)) 15))
        (should (string-match-p "MCP said: Project" (xide-agent-last-report lead)))
        (should (= (funcall met) (1+ n))))))))

(ert-deftest xide-test-lead-fleet ()
  "The lead heads its project's section of the fleet, tagged LEAD."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (xide-style 'cockpit)
          (_ (setq xide-project repo xide-projects (list repo)))
          (alpha (xide-agent-create :name "alpha" :root repo :home repo :provider 'mockant :model "mock-a"))
          (beta (xide-agent-create :name "beta" :root repo :home repo :provider 'mockant :model "mock-a")))
     (ignore alpha)
     ;; one that waits for you comes first, but after the lead
     (setf (xide-agent-status beta) 'waiting)
     (xide-lead repo)
     (with-temp-buffer
       (xide-list--cockpit-render)
       (let ((txt (buffer-string)))
         (should (string-match-p "leads 2 agents" txt))
         (should (< (string-match "lead \\[LEAD\\]" txt) (string-match "beta" txt) (string-match "alpha" txt)))))
     ;; the phone puts it first by its role
     (should (equal (plist-get (xide-remote--agent (xide-lead-of repo)) :role) "lead"))
     (should (eq (lookup-key xide-command-map "h") #'xide-lead))
     (should (eq (lookup-key xide-list-mode-map "h") #'xide-lead)))))

;;;; What an agent may do without asking

(ert-deftest xide-test-shell-one-program ()
  "A read-only role runs a reading command alone; whatever could make the
shell or the program do more is asked about."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (r (xide-agent-create :name "r" :root repo :provider 'claude-code :role 'planner))
          (ok (lambda (a c) (list c (and (xide-agent-shell-ok-p a c) t)))))
     (dolist (c '("git diff HEAD" "git status\n" "git log --format='%h %s'" "git show HEAD@{1}"
                  "rg -n \"def foo\\(\" src" "rg 'a|b;c'" "git branch" "git branch --contains HEAD"
                  "git diff HEAD~3..HEAD -- lisp/*.el" "rg \"登录 页\"" "rg foo src/*.el" "rg foo -- *"
                  "git diff '*.el'" "wc -l *.el"))
       (should (equal (funcall ok r c) (list c t))))
     (dolist (c '("git diff HEAD\nrm hello.py" "git diff && rm x" "git diff | sh" "git diff $(rm x)"
                  "git diff \"`rm x`\"" "git diff > x" "git diff --output=x" "git diff --out\"put\"=x"
                  "git diff --out{put,put}=x" "git diff $'--output=x'" "git diff $X" "git diff 'x"
                  "git branch -D main" "git branch new" "rg --pre ./x.sh foo" "rg --hostname-bin=./x foo"
                  ;; a file there may be called --pre=sh, or --output=x
                  "rg foo *" "rg foo --p*" "rg foo ''?-pre=sh" "git diff *.el"))
       (should (equal (funcall ok r c) (list c nil))))
     ;; cmd.exe, which runs an API agent's commands on Windows, reads some
     ;; of these in its own way
     (let ((api (xide-agent-create :name "a" :root repo :provider 'mockant :role 'review))
           (c "git log --format='%h & del x'"))
       (should (equal (funcall ok api c) (list c t)))
       (let ((system-type 'windows-nt))
         (should (equal (funcall ok api "git diff HEAD") '("git diff HEAD" t)))
         (should (equal (funcall ok api c) (list c nil)))
         (should (equal (funcall ok r c) (list c t))))))))

(defun xide-test--exec (agent name &rest input)
  "What tool NAME gives AGENT for INPUT (KEY VALUE ...): (TEXT . ERRORP)."
  (let (res)
    (xide-agent--exec agent (list :id "t" :name name
                                  :input (cl-loop for (k v) on input by #'cddr collect (cons k v)))
                      (lambda (text errorp) (setq res (cons text errorp))))
    (xide-test--wait (lambda () res) 20)
    res))

(ert-deftest xide-test-paths-are-no-options ()
  "A path that looks like an option is a path, and names come unquoted."
  (xide-test--with-env
   (dolist (git '(t nil))
     (let* ((dir (if git (xide-test--repo) (file-name-as-directory (make-temp-file "xide-plain" t))))
            (a (xide-agent-create :name "a" :root dir :provider 'mockant :mode 'plan)))
       (dolist (f '("-delete/c.txt" "--pre=x/登录 页.txt"))
         (make-directory (file-name-directory (expand-file-name f dir)) t)
         (write-region "hello\n" nil (expand-file-name f dir) nil 'quiet))
       (should (string-match-p "-delete/c.txt" (car (xide-test--exec a "list_files" 'path "-delete"))))
       (should (string-match-p "--pre=x/登录 页.txt" (car (xide-test--exec a "list_files"))))
       (should (string-match-p "登录 页.txt:1:hello"
                               (car (xide-test--exec a "grep" 'pattern "hel+o" 'path "--pre=x"))))
       (should (file-exists-p (expand-file-name "-delete/c.txt" dir)))
       (should (equal (xide-test--exec a "list_files" 'path "../x")
                      '("Path is outside the project: ../x" . t)))))))

(ert-deftest xide-test-link-out-of-project ()
  "A link in a repository may lead to any file of yours: that is asked about."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (other (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :mode 'auto))
          (asks (lambda (name path) (and (xide-agent--needs-approval
                                          a (list :name name :input `((path . ,path)))) t))))
     (make-symbolic-link other (expand-file-name "out" repo))
     (make-symbolic-link (expand-file-name "src" repo) (expand-file-name "in" repo))
     (make-symbolic-link (expand-file-name ".git" repo) (expand-file-name "meta" repo))
     (make-symbolic-link "round" (expand-file-name "round" repo))
     (should-not (funcall asks "read_file" "hello.py"))
     (should-not (funcall asks "write_file" "src/new/file.js"))
     (should-not (funcall asks "write_file" "in/util.js"))
     (should-not (funcall asks "write_file" "round"))
     (should (funcall asks "read_file" "out/hello.py"))
     (should (funcall asks "write_file" "out/new.txt"))
     ;; git and Claude Code run what these say; to read them is no matter
     (dolist (f '(".git/config" ".GIT/hooks/pre-commit" "src/.git/config" "meta/config" ".claude/settings.json"
                  ".mcp.json"))
       (should (funcall asks "write_file" f))
       (should-not (funcall asks "read_file" f)))
     (dolist (f '(".gitignore" ".github/workflows/ci.yml" "src/x.git/a" "docs/claude/a"))
       (should-not (funcall asks "write_file" f)))
     ;; "always" is about the tool, not about the rest of the disk
     (push "write_file" (xide-agent-allow a))
     (should (funcall asks "write_file" "out/new.txt"))
     ;; said to such a file, it is about that one too
     (cl-letf (((symbol-function 'xide-agent--run-call) #'ignore))
       (setf (xide-agent-queue a) (list '(:id "t1" :name "edit_file" :input ((path . "out/new.txt"))))
             (xide-agent-status a) 'waiting)
       (xide-agent-approve a t))
     (should-not (funcall asks "write_file" "out/new.txt"))
     (should (funcall asks "write_file" "out/other.txt"))
     (setf (xide-agent-mode a) 'yolo)
     (should-not (funcall asks "write_file" "out/other.txt")))))

(ert-deftest xide-test-claude-edits-outside ()
  "Leave to edit, by the mode or by \"always\", is for ordinary files of
the project.  Claude Code itself accepts those, and asks about others."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "opus" :mode 'auto))
           (there (lambda (f) (file-exists-p (expand-file-name f repo))))
           ;; what it asks about next, and what the card says to that
           (asked (lambda ()
                    (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(waiting done))) 10))
                    (when-let* ((call (xide-agent-pending-call a)))
                      (cons (alist-get 'path (plist-get call :input)) (cdr (xide-agent--guard a call)))))))
      (xide-chat-buffer a)
      (xide-agent-send a "write:new.txt ../xide-outside.txt .git/hooks/post-commit .bashrc src/more.txt")
      (should (equal (funcall asked) '("../xide-outside.txt" . "outside the project")))
      (should (funcall there "new.txt"))
      (should (string-search "⚠ outside the project"
                             (with-current-buffer (xide-chat-buffer a) (buffer-string))))
      (xide-agent-deny a)
      (should (equal (funcall asked) '(".git/hooks/post-commit" . "programs take commands from it")))
      (xide-agent-approve a t)
      (should (equal (funcall asked) '(".bashrc" . "programs take commands from it")))
      (xide-agent-deny a)
      (should-not (funcall asked))
      (should (equal (mapcar there '("../xide-outside.txt" ".git/hooks/post-commit" ".bashrc" "src/more.txt"))
                     '(nil t nil t)))
      ;; "always" went for that hook and for ordinary files, not for the next hook
      (xide-agent-set-mode a 'edit)
      (xide-agent-send a "write:.git/hooks/post-commit two.txt .git/hooks/pre-commit")
      (should (equal (car (funcall asked)) ".git/hooks/pre-commit"))
      (should (funcall there "two.txt"))
      (xide-agent-deny a)
      (should-not (funcall asked))
      ;; yolo asks about nothing
      (xide-agent-set-mode a 'yolo)
      (xide-agent-send a "write:.bashrc")
      (should-not (funcall asked))
      (should (funcall there ".bashrc"))
      ;; auto, chosen while a turn runs that asks about each edit
      (setf (xide-agent-allow a) nil)
      (xide-agent-set-mode a 'edit)
      (xide-agent-send a "write:three.txt four.txt .git/hooks/pre-push")
      (should (equal (funcall asked) '("three.txt")))
      (xide-agent-set-mode a 'auto)
      (xide-agent-approve a)
      (should (equal (car (funcall asked)) ".git/hooks/pre-push"))
      (should (funcall there "four.txt"))
      (xide-agent-stop a)
      ;; a CLI that gives no reason: it was started to accept edits, and asks
      (let ((p (make-pipe-process :name "xide-no-cli" :noquery t))
            (req '((tool_name . "Write"))))
        (setf (xide-agent-proc a) p)
        (process-put p :settings '(auto "opus" nil))
        (should (stringp (xide-cc--reason a req)))
        (process-put p :settings '(edit "opus" nil))
        (should-not (xide-cc--reason a req))
        (should-not (xide-cc--reason a '((decision_reason . "every edit") (decision_reason_type . "mode"))))
        (setf (xide-agent-proc a) nil)
        (delete-process p))))))

(ert-deftest xide-test-chat-long-rows ()
  "A line that is longer than its window goes on where it belongs."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
          (call '(:id "t1" :name "edit_file" :input ((path . "hello.py") (old_string . "1") (new_string . "2")))))
     (with-current-buffer (xide-chat-buffer a)
       (xide-chat--user-block a "to the last word" "22:14")
       ;; the time has air before it where it cannot stand at the right
       (should (string-match-p "to the last word   22:14\n" (buffer-string)))
       ;; what is added to a step goes on below its first row
       (xide-agent--emit a 'tool-call call)
       (xide-agent--emit a 'tool-result call "ok" nil)
       (goto-char (point-min))
       (search-forward "✔ +1")
       (should (equal (get-text-property (1- (point)) 'wrap-prefix)
                      (progn (search-backward "Edit") (get-text-property (point) 'wrap-prefix))))
       (should (get-text-property (point) 'wrap-prefix))))))

(ert-deftest xide-test-first-lines ()
  "A preview shows the lines there are: none for nothing, no empty one at the end."
  (dolist (c '((nil nil "") ("" nil "") ("a" ("a") "a") ("a\n" ("a") "a") ("a\n\n" ("a" "") "a") ("\n" ("") "")
               ("a\nb\nc" ("a" "b" "c") "a\nb\nc") ("a\nb\nc\n" ("a" "b" "c") "a\nb\nc")
               ("1\n2\n3\n4\n5\n" ("1" "2" "3" "… 2 more lines") "1\n2\n3\n… 2 more lines")))
    (should (equal (xide-chat--first-lines (car c) 3) (nth 1 c)))
    (should (equal (xide-chat--clip-lines (or (car c) "") 3) (nth 2 c))))
  (let ((shown (lambda (name in) (substring-no-properties (xide-chat--diff-preview (list :name name :input in) "")))))
    (should (equal (funcall shown "write_file" '((content . "a\nb\n"))) "+ a\n+ b\n"))
    (should (equal (funcall shown "write_file" '((content . ""))) ""))
    ;; lines put in, lines taken out
    (should (equal (funcall shown "edit_file" '((old_string . "") (new_string . "a\n"))) "+ a\n"))
    (should (equal (funcall shown "edit_file" '((old_string . "a\nb") (new_string . ""))) "− a\n− b\n"))))

(ert-deftest xide-test-chat-cards-in-one-piece ()
  "What stands on a backdrop has it from its edge on, also where a line
goes on under itself."
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a"))
          (backdrop (lambda (face)
                      (seq-some (lambda (f) (and (consp f) (plist-get f :background)))
                                (if (keywordp (car-safe face)) (list face) (ensure-list face)))))
          (seen 0))
     (with-current-buffer (xide-chat-buffer a)
       (xide-chat--user-block a "first line\nsecond line" "22:14")
       (xide-chat--note a "it went wrong" t)
       (xide-chat--show-approval a (list :id "1" :name "edit_file"
                                         :input '((path . "a.py") (old_string . "x") (new_string . "y"))))
       (goto-char (point-min))
       (while (not (eobp))
         ;; (a button has a color of its own, the end of its line has not)
         (when-let* ((color (funcall backdrop (get-char-property (line-end-position) 'face))))
           (dolist (p '(line-prefix wrap-prefix))
             (let ((s (get-char-property (point) p)))
               (should (> (length s) 2))
               (dotimes (i (length s))
                 (should (equal (funcall backdrop (get-text-property i 'face s)) color)))))
           (setq seen (1+ seen)))
         (forward-line 1))
       ;; two lines and the air round them, the note, the card's four
       (should (= seen 9))
       ;; the second of your lines stands under the first, like what wraps
       (goto-char (point-min))
       (let ((under (progn (search-forward "first line") (get-text-property (1- (point)) 'wrap-prefix))))
         (should-not (equal under (get-text-property (1- (point)) 'line-prefix)))
         (search-forward "second line")
         (dolist (p '(line-prefix wrap-prefix))
           (should (equal-including-properties (get-text-property (1- (point)) p) under))))))))

(ert-deftest xide-test-chat-approval-done ()
  "The card of an approval is one as long as it waits for you.
Then it is a step that says whether you approved, without buttons."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "opus" :mode 'edit))
           (chat (xide-chat-buffer a))
           (long (mapconcat #'number-to-string (number-sequence 1 12) "\n"))
           ;; the titles so far, once it asks about FILE (nil: about nothing)
           (titles (lambda (file)
                     (should (xide-test--wait
                              (lambda () (equal (alist-get 'path (plist-get (xide-agent-pending-call a) :input)) file)) 10))
                     (with-current-buffer chat
                       (let (all (buttons 0))
                         (save-excursion
                           (goto-char (point-min))
                           (while (re-search-forward "^\\(▲ APPROVAL REQUIRED\\|. \\(?:not \\)?approved\\) +✎ \\w+ +\\([^ \n]+\\)" nil t)
                             (push (concat (match-string 1) " " (match-string 2)) all))
                           (goto-char (point-min))
                           ;; (a button is never broken over two rows)
                           (while (re-search-forward "\u00a0\\(y\u00a0APPROVE\\|a\u00a0ALWAYS\\|n\u00a0DENY\\)\u00a0" nil t)
                             (cl-incf buttons)))
                         (should (= buttons (if file 3 0)))
                         ;; what sets a card off goes with them
                         (should (= (seq-count (lambda (o) (overlay-get o 'line-prefix)) (overlays-in (point-min) (point-max)))
                                    (if file 2 0)))
                         (should (eq (and xide-chat--card t) (and file t)))
                         (nreverse all))))))
      (xide-agent-send a "write:one.txt two.txt three.txt four.txt five.txt")
      (should (equal (funcall titles "one.txt") '("▲ APPROVAL REQUIRED one.txt")))
      (xide-agent-set-mode a 'plan)
      (xide-agent-set-mode a 'edit)
      (should (equal (funcall titles "one.txt") '("▲ APPROVAL REQUIRED one.txt")))
      (xide-agent-approve a)
      ;; the line that says it is at work stands below, and is still a line of its own
      (with-current-buffer chat
        (should (string-match-p "\\`[^\n]+ working…\n\\'" (buffer-substring-no-properties (nth 0 xide-chat--transient)
                                                                                        (nth 1 xide-chat--transient))))
        (should (string-match-p "✔ approved +✎ Write +one\\.txt\n\\+ new\n\nℹ Mode.*\nℹ Mode.*\n.*working…\n\\'"
                                (buffer-substring-no-properties (point-min) xide-chat--out))))
      (should (equal (funcall titles "two.txt") '("✔ approved one.txt" "▲ APPROVAL REQUIRED two.txt")))
      (xide-agent-deny a)
      (should (equal (cdr (funcall titles "three.txt")) '("✗ not approved two.txt" "▲ APPROVAL REQUIRED three.txt")))
      ;; you write something else instead
      (xide-agent-send a "no, wait")
      (should (equal (cddr (funcall titles "four.txt")) '("✗ not approved three.txt" "▲ APPROVAL REQUIRED four.txt")))
      ;; what you said, and that it goes on with, stands below the card
      (xide-agent-approve a)
      (should (equal (nthcdr 3 (funcall titles "five.txt")) '("✔ approved four.txt" "▲ APPROVAL REQUIRED five.txt")))
      (xide-agent-stop a)
      (should (equal (nthcdr 4 (funcall titles nil)) '("✗ not approved five.txt")))
      ;; the lines of a long change stay where they are while you read them
      (switch-to-buffer chat)
      (dolist (how '(xide-agent-approve xide-agent-stop))
        (cl-letf (((symbol-function 'xide-agent--exec) #'ignore))
          (let ((call (list :id "t9" :name "edit_file" :input `((path . "hello.py") (old_string . ,long) (new_string . ,long)))))
            (setf (xide-agent-queue a) (list call) (xide-agent-status a) 'waiting (xide-agent-provider a) 'mockant)
            (xide-agent--emit a 'approval call)
            (goto-char (point-max))
            (search-backward "+ 5")
            (let ((n (- (line-number-at-pos) (progn (search-backward "▲ APPROVAL") (line-number-at-pos)))))
              (forward-line n)
              (should (looking-at "\\+ 5"))
              (set-window-start nil (point) t)
              (funcall how a)
              (should (looking-at "\\+ 5"))
              (should (= (window-start) (point)))
              (forward-line (- n))
              (should (looking-at (if (eq how 'xide-agent-stop) "✗ not approved" "✔ approved")))
              (goto-char (point-max))
              ;; the step that follows is behind it
              (when (eq how 'xide-agent-approve)
                (should (string-match-p "\\+ 12\n+✎ Edit +hello\\.py\n\\'"
                                        (buffer-substring-no-properties (point-min) xide-chat--out)))
                (xide-agent-stop a))))))))))

(ert-deftest xide-test-plan-mode-at-once ()
  "What a reply asks for after you chose plan mode is not done any more."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a" :mode 'auto))
          (edit '(:id "t1" :name "edit_file" :input ((path . "hello.py") (old_string . "return 1")
                                                     (new_string . "return 2"))))
          (refused (lambda () (mapcar (lambda (r) (and (plist-get r :error) (plist-get r :content)))
                                      (plist-get (seq-find (lambda (m) (eq (plist-get m :role) 'tool))
                                                           (reverse (xide-agent-messages a)))
                                                 :results)))))
     (cl-letf (((symbol-function 'xide-agent--request) #'ignore))
       (setf (xide-agent-mode a) 'plan
             (xide-agent-queue a) (list edit '(:id "t2" :name "run_shell" :input ((command . "touch x")))))
       (xide-agent--next-tool a)
       (should (string-match-p "edit_file is not available in plan mode" (car (funcall refused))))
       (should (string-match-p "run_shell is not available in plan mode" (cadr (funcall refused))))
       (should-not (file-exists-p (expand-file-name "x" repo)))
       (setf (xide-agent-mode a) 'auto (xide-agent-queue a) (list edit))
       (xide-agent--next-tool a)
       (should (equal (funcall refused) '(nil)))))))

(ert-deftest xide-test-next-turn-new-mode ()
  "A message that waited for the turn before it runs in the mode chosen meanwhile."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "opus" :mode 'auto)))
      (xide-agent-send a "chat: one")
      (xide-agent-send a "chat: two")
      (xide-agent-send a "chat: three")
      (xide-agent-set-mode a 'plan)
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 15))
      (let ((runs (xide-test--claude-runs log)))
        (should (equal (mapcar (lambda (r) (cadr (member "--permission-mode" r))) runs)
                       '("acceptEdits" "plan")))
        (should (equal (cadr (member "--resume" (nth 1 runs))) (xide-agent-session a))))
      (should (equal (plist-get (car (last (xide-agent-messages a))) :text)
                     "turn 3 of this session"))))))

;;;; Agents that must not get stuck

(ert-deftest xide-test-two-approvals ()
  "Claude Code asks about two calls at once: you are asked one by one."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode 'edit))
           (asked (lambda () (alist-get 'url (plist-get (xide-agent-pending-call a) :input))))
           (both (lambda ()
                   (xide-agent-send a "two: look at both")
                   (xide-test--wait (lambda () (= (length (xide-agent-queue a)) 2)) 10)
                   (funcall asked)))
           (end (lambda ()
                  (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10)
                  (split-string (xide-agent-last-report a) "\n"))))
      (with-current-buffer (xide-chat-buffer a)
        (should (equal (funcall both) "https://A.example"))
        (let ((first (xide-agent-pending-call a)))
          (xide-agent-approve a)
          (should (equal (funcall asked) "https://B.example"))
          (should (eq (xide-agent-status a) 'waiting))
          ;; the first card is still in the chat: its keys are for its own call
          (should-error (xide-agent-approve a nil first) :type 'user-error)
          (should (equal (funcall asked) "https://B.example")))
        (xide-agent-deny a "not that one")
        ;; what was approved goes back as it came, null and all
        (should (equal (funcall end)
                       '("A allow {\"url\": \"https://A.example\", \"limit\": null}" "B deny null")))
        ;; "always" answers for the other one too
        (funcall both)
        (xide-agent-approve a t)
        (should (equal (mapcar (lambda (s) (substring s 0 7)) (funcall end)) '("A allow" "B allow")))
        (setf (xide-agent-allow a) nil)
        ;; a message instead refuses both
        (funcall both)
        (xide-agent-send a "chat: something else")
        (should (string-match-p "turn 4" (car (funcall end))))
        (should (equal (mapcar (lambda (m) (plist-get m :text))
                               (seq-filter (lambda (m) (string-match-p "deny" (or (plist-get m :text) "")))
                                           (xide-agent-messages a)))
                       '("A allow {\"url\": \"https://A.example\", \"limit\": null}\nB deny null"
                         "A deny null\nB deny null")))
        ;; a call that Claude Code gives up is asked about no more
        (funcall both)
        (xide-cc--event a '((type . "control_cancel_request") (request_id . "req-toolu_A")))
        (should (equal (funcall asked) "https://B.example"))
        (xide-cc--event a '((type . "control_cancel_request") (request_id . "req-toolu_B")))
        (should (eq (xide-agent-status a) 'working))
        (xide-agent-stop a))))))

;;;; Questions with options

(defun xide-test--question (head text multi &rest labels)
  "A question as Claude Code asks it: HEAD, TEXT, LABELS of its options."
  `((question . ,text) (header . ,head) (multiSelect . ,(if multi t :false))
    (options . ,(vconcat (mapcar (lambda (l) `((label . ,l) (description . ,(concat "about " l)))) labels)))))

(defvar xide-test--db (xide-test--question "Database" "Which database?" nil "SQLite" "PostgreSQL" "None (keep JSON)"))
(defvar xide-test--parts (xide-test--question "Tests" "Which parts\nneed tests?" t "API" "UI" "Import, export"))

(defun xide-test--shown (agent)
  "AGENT's transcript, without the card of a question."
  (with-current-buffer (xide-chat-buffer agent)
    (buffer-substring-no-properties (point-min) xide-chat--out)))

(defmacro xide-test--with-questions (mode &rest body)
  "BODY in the chat of an agent A of MODE on the mock CLI.
\(ask QUESTION...) has it ask them all at once, (got) is what it then says
it was answered, (card) the text of the card on the screen, or nil, and
\(type TEXT) sends TEXT from the input box."
  (declare (indent 1))
  `(xide-test--with-env
    (xide-test--with-claude
     (let* ((repo (xide-test--repo)) (inhibit-message t)
            (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode ,mode)))
       (cl-flet* ((ask (&rest qs)
                    (xide-agent-send a (concat "ask:" (xide-json-encode (vconcat qs))))
                    (should (xide-test--wait (lambda () (xide-agent-asking a)) 10)))
                  (got ()
                    (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
                    (string-remove-prefix "Got: " (xide-agent-last-report a)))
                  (card ()
                    (with-current-buffer (xide-chat-buffer a)
                      (let ((s (string-trim (string-replace
                                             "\u00a0" " " (buffer-substring-no-properties xide-chat--out (point-max))))))
                        (should (eq (string-empty-p s) (null xide-chat--asking)))
                        (and xide-chat--asking s))))
                  (type (text)
                    (with-current-buffer (xide-chat-input-buffer a)
                      (goto-char (point-max))
                      (insert text)
                      (xide-chat-send))))
         (ignore #'ask #'got #'card #'type)
         (with-current-buffer (xide-chat-buffer a) ,@body))))))

(ert-deftest xide-test-question-one ()
  "One question: what you choose is the answer.  Every mode asks."
  (xide-test--with-questions 'yolo
    (ask xide-test--db)
    (should (equal (xide-agent-detail a) "asks: Which database?"))
    (should (string-match-p (concat "QUESTION +Database\nWhich database\\?\n +1 +SQLite +about SQLite\n"
                                    " +2 +PostgreSQL .*\n +3 +None (keep JSON) .*\n +… +or your own.*\n+ n SKIP")
                            (card)))
    ;; it cannot be approved, and what has no such number is no answer
    (should-error (xide-agent-approve a) :type 'user-error)
    (should-error (xide-agent-choose a 4) :type 'user-error)
    (should-error (xide-agent-answer a) :type 'user-error)
    (xide-agent-choose a 2)
    (should-not (card))
    (should (equal (got) "{\"Which database?\": \"PostgreSQL\"}"))
    (should (string-match-p "Ask +Database\nWhich database\\? → PostgreSQL\n" (xide-test--shown a)))
    (should-error (xide-agent-choose a 1) :type 'user-error)
    ;; the history has the call as Claude Code made it, and your answer
    (let ((call (car (plist-get (nth 1 (xide-agent-messages a)) :calls)))
          (result (car (plist-get (nth 2 (xide-agent-messages a)) :results))))
      (should (equal (list (plist-get call :name) (plist-get call :answers) (plist-get call :cc-request))
                     '("ask_user" nil nil)))
      (should (equal (plist-get result :content) "Which database? → PostgreSQL")))
    ;; drawn again, the transcript says the same
    (kill-buffer (xide-chat-buffer a))
    (should (string-match-p "Ask +Database\nWhich database\\? → PostgreSQL\n" (xide-test--shown a)))))

(ert-deftest xide-test-question-in-your-words ()
  "What you type is the answer: an option's number, its label, or words."
  (xide-test--with-questions 'edit
    (pcase-dolist (`(,text ,answer)
                   '(("3" "None (keep JSON)") ("2." "PostgreSQL") ("postgresql" "PostgreSQL")
                     ;; no such option: words
                     ("7" "7") ("2 or 3 servers" "2 or 3 servers")
                     ("DuckDB, \"fast\":\n登录 → ok" "DuckDB, \"fast\":\n登录 → ok")))
      (ask xide-test--db)
      (type text)
      (should (equal (json-parse-string (got) :object-type 'alist) `((Which\ database? . ,answer)))))
    (should (string-match-p "Which database\\? → DuckDB, \"fast\": 登录 → ok\n" (xide-test--shown a)))
    ;; where the options are numbers, a number is the answer itself
    (ask (xide-test--question "Workers" "How many?" nil "1" "2" "4"))
    (type "3")
    (should (equal (got) "{\"How many?\": \"3\"}"))
    ;; one choice is one choice: it stays in the box
    (ask xide-test--db)
    (should-error (type "1 2") :type 'user-error)
    (with-current-buffer (xide-chat-input-buffer a) (should (equal (xide-chat--input-text) "1 2")))
    (should (xide-agent-asking a))
    (xide-agent-stop a)
    (should-not (card))))

(ert-deftest xide-test-question-several ()
  "Several questions: you choose for each, then send."
  (xide-test--with-questions 'auto
    (ask xide-test--db xide-test--parts)
    (should (equal (xide-agent-detail a) "asks: Which database?  Which parts need tests?"))
    (should (string-match-p "2 QUESTIONS\n" (card)))
    ;; options are numbered through; chosen again, one is taken back
    (dolist (n '(1 2 4 5 6 5)) (xide-agent-choose a n))
    (should (string-match-p (concat " 1 +SQLite  about.*\n +2 +PostgreSQL ✔  about.*\n +3 +None.*\n.*\n\n"
                                    "Tests +Which parts\nneed tests\\? +any number of these\n"
                                    " +4 +API ✔  about.*\n +5 +UI  about.*\n +6 +Import, export ✔  about")
                            (card)))
    (should (string-match-p "y SEND " (card)))
    ;; drawn again, the card shows what you chose
    (let ((before (card)))
      (kill-buffer (xide-chat-buffer a))
      (should (equal (card) before)))
    ;; words of your own go with what you chose
    (type "and the docs")
    (should (equal (got) (concat "{\"Which database?\": \"PostgreSQL\", "
                                 "\"Which parts\\nneed tests?\": \"API, Import, export, and the docs\"}")))
    (should (string-match-p "Which database\\? → PostgreSQL\nWhich parts need tests\\? → API, Import, export, and the docs\n"
                            (xide-test--shown a)))
    ;; typed for the first that has no answer, one after the other
    (ask xide-test--db xide-test--parts)
    (type "whatever is there")
    (should (string-match-p "1 answered\n\\(.*\n\\)* +… +whatever is there ✔\n\\(.*\n\\)*.*y SEND 1 OF 2" (card)))
    (type "4, 5")
    (should (equal (got) "{\"Which database?\": \"whatever is there\", \"Which parts\\nneed tests?\": \"API, UI\"}"))
    ;; the empty box sends what you chose; it asks first when an answer is missing
    (ask xide-test--db xide-test--parts)
    (should-error (type "") :type 'user-error)
    (xide-agent-choose a 3)
    (cl-letf (((symbol-function 'y-or-n-p) #'ignore)) (should-error (type "") :type 'user-error))
    (should (xide-agent-asking a))
    ;; your words for one question may be changed; an option takes their place
    (xide-agent-answer-in-words a 1)
    (type "everything")
    (xide-test--wait #'ignore 0.1)
    (should (equal (got) "{\"Which database?\": \"None (keep JSON)\", \"Which parts\\nneed tests?\": \"everything\"}"))
    (ask xide-test--db xide-test--parts)
    (type "a server")
    ;; (back in the box, by the row that shows them, under what you typed there)
    (with-current-buffer (xide-chat-input-buffer a) (goto-char (point-max)) (insert "not yet sent"))
    (with-current-buffer (xide-chat-buffer a)
      (goto-char (point-min))
      (goto-char (prop-match-beginning (text-property-search-forward 'xide-pick '(words . 0) #'equal)))
      (xide-chat-pick))
    (with-current-buffer (xide-chat-input-buffer a)
      (should (equal (xide-chat--input-text) "not yet sent\na server"))
      (let ((inhibit-read-only t)) (delete-region xide-chat--input (point-max))))
    (should (string-match-p "2 QUESTIONS\n" (card)))
    (type "another server")
    (xide-agent-choose a 1)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))) (type ""))
    (should (equal (got) "{\"Which database?\": \"SQLite\"}"))))

(ert-deftest xide-test-question-left-alone ()
  "A question you skip, one that is given up, and messages that are no answer."
  (xide-test--with-questions 'plan
    (ask xide-test--db)
    (xide-agent-deny a)
    (should (equal (got) xide-agent-no-answer))
    (should (string-match-p "Ask +Database\nskipped\n" (xide-test--shown a)))
    ;; a report, or a message of another agent, waits for the end of the turn
    (ask xide-test--db)
    (xide-agent-send a "chat: a report")
    (should (string-match-p "Queued (1)" (xide-test--shown a)))
    (should (string-match-p "QUESTION" (card)))
    (xide-agent-choose a 1)
    (should (equal (got) "turn 3 of this session"))
    ;; what you type instead of approving refuses the call; a report waits
    (xide-agent-send a "two: look at both")
    (should (xide-test--wait (lambda () (= (length (xide-agent-queue a)) 2)) 10))
    (xide-agent-send a "chat: a report" t)
    (should (equal (length (xide-agent-queue a)) 2))
    (xide-agent-deny a) (xide-agent-deny a)
    (should (equal (got) "turn 5 of this session"))
    ;; two calls at once: one card after the other
    (xide-agent-send a (concat "ask:" (xide-json-encode (vector (vector xide-test--db) (vector xide-test--parts)))))
    (should (xide-test--wait (lambda () (= (length (xide-agent-queue a)) 2)) 10))
    (let ((first (xide-agent-asking a)))
      ;; (the second is still on its way when the first is asked)
      (xide-cc--event a '((type . "stream_event")
                          (event . ((type . "content_block_start")
                                    (content_block . ((type . "tool_use") (name . "AskUserQuestion")))))))
      (should (equal (xide-agent-detail a) "asks: Which database?"))
      (should (string-match-p "Which database" (card)))
      (xide-agent-choose a 1)
      (should (string-match-p "Which parts" (card)))
      (should-not (string-match-p "Which database" (card)))
      (should-error (xide-agent-choose a 2 first) :type 'user-error))
    (xide-cc--event a `((type . "control_cancel_request")
                        (request_id . ,(plist-get (xide-agent-asking a) :cc-request))))
    (should-not (card))
    (xide-agent-stop a)
    ;; what Claude Code cannot have sent is asked about like any call
    (setf (xide-agent-status a) 'working)
    (xide-cc--event a '((type . "control_request") (request_id . "r9")
                        (request . ((subtype . "can_use_tool") (tool_name . "AskUserQuestion") (tool_use_id . "t9")
                                    (input . ((questions . "none")))))))
    (should-not (xide-agent-asking a))
    (should (equal (xide-agent-detail a) "approve AskUserQuestion none"))))

(ert-deftest xide-test-question-on-the-fleet ()
  "The fleet shows what an agent asks you, one question at a time, and its
number keys choose; the lead reads what is asked."
  (xide-test--with-questions 'edit
    (let* ((sub (xide-agent-create :name "cc/review" :root repo :provider 'claude-code :model "default" :mode 'edit
                                   :parent (xide-agent-id a) :role "review"))
           (at a)
           (shown (lambda (&optional card)
                    (with-temp-buffer
                      (funcall (or card #'xide-list--cockpit-card) a nil)
                      (buffer-substring-no-properties (point-min) (point-max)))))
           (press (lambda (key &rest more)
                    (let ((last-command-event key) (unread-command-events more))
                      (call-interactively (lookup-key xide-list-mode-map (vector key)))
                      unread-command-events))))
      (cl-letf (((symbol-function 'xide-list--agent-at-point) (lambda () at))
                ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Asked why"))))
        (ask xide-test--db xide-test--parts)
        (dolist (card '(xide-list--cockpit-card xide-list--card))
          (should (string-match-p (concat "1/2 Which database\\?.*\n.* 1 +SQLite.*\n.* 2 +PostgreSQL.*\n.* 3 +None"
                                          (if (eq card 'xide-list--card) "" ".*\n.* N +skip"))
                                  (funcall shown card))))
        (should-not (string-search "send" (funcall shown)))
        (should (equal (xide-lead--status a) "waiting for the user to answer: Which database? Which parts need tests?"))
        (funcall press ?1)
        (should (string-match-p "2/2 Which parts need tests\\?.*\n.* 4 +API.*\n.* 5 +UI" (funcall shown)))
        (funcall press ?4)
        ;; the question at hand stays while you choose, with all you chose
        (should (string-match-p "2/2 .*\n.* 4 +API ✔.*\n.* 5 +UI +.*\n\\(.*\n\\)*.* y +send" (funcall shown)))
        (funcall press ?5)
        (funcall press ?y)
        (should (equal (got) "{\"Which database?\": \"SQLite\", \"Which parts\\nneed tests?\": \"API, UI\"}"))
        ;; one that takes several options stays until you go on
        (ask xide-test--parts xide-test--db)
        (funcall press ?1)
        (funcall press ?3)
        (should (string-match-p "1/2 .*\n.* 1 +API ✔.*\n.* 2 +UI .*\n.* 3 +Import, export ✔.*\n.* y +next" (funcall shown)))
        (funcall press ?y)
        (should (string-match-p "2/2 Which database\\?\\(.*\n\\)*.* y +send" (funcall shown)))
        (funcall press ?6)
        (funcall press ?y)
        (should (equal (got) "{\"Which parts\\nneed tests?\": \"API, Import, export\", \"Which database?\": \"None (keep JSON)\"}"))
        ;; more than nine options: some numbers have two digits
        (ask xide-test--parts xide-test--parts xide-test--parts (xide-test--question "Last" "Which last?" t "A" "B"))
        (should-not (funcall press ?1 ?1))
        (should (string-match-p "4/4 Which last\\?.*\n.* 10 +A .*\n.* 11 +B ✔" (funcall shown)))
        (should-not (funcall press ?1 ?0))
        (should (equal (funcall press ?1 ?2) '(?2)))
        (should (equal (funcall press ?2 ?1) '(?1)))
        (should (equal (append (plist-get (xide-agent-asking a) :answers) nil) '(((1 0)) (nil) (nil) ((0 1)))))
        (funcall press ?N)
        (should (equal (got) xide-agent-no-answer))
        ;; an agent that asks nothing: the digit is an argument
        (setq prefix-arg nil)
        (funcall press ?3)
        (should (equal (prefix-numeric-value prefix-arg) 3))
        (setq prefix-arg nil)
        ;; skipped, without asking why
        (ask xide-test--db)
        (should (string-match-p "⚠ Which database\\?" (funcall shown)))
        (funcall press ?N)
        (should (equal (got) xide-agent-no-answer))
        ;; a subagent's question stands under its row
        (setq at sub)
        (xide-agent-send sub (concat "ask:" (xide-json-encode (vector xide-test--db))))
        (should (xide-test--wait (lambda () (xide-agent-asking sub)) 10))
        (should (string-match-p "review.*\n.*Which database\\?.*\n.* 1 +SQLite" (funcall shown)))
        (funcall press ?2)
        (should (xide-test--wait (lambda () (eq (xide-agent-status sub) 'done)) 10))
        (should (equal (xide-agent-last-report sub) "Got: {\"Which database?\": \"PostgreSQL\"}"))))))

(ert-deftest xide-test-question-commands ()
  "The commands for approvals and code know a question; one that is still
open when Emacs ends is not asked again."
  (xide-test--with-questions 'auto
    (cl-letf (((symbol-function 'xide-active-agent) (lambda () a))
              ((symbol-function 'xide-select-agent) #'ignore)
              ((symbol-function 'xide-focus-chat) #'ignore)
              ((symbol-function 'xide--show-panel) #'ignore)
              ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Asked why"))))
      (ask xide-test--parts)
      (should-error (xide-approve-always) :type 'user-error)
      ;; nothing chosen yet: from elsewhere it leads to the chat
      (with-temp-buffer (xide-approve))
      (should-error (xide-approve) :type 'user-error)
      (let ((last-command-event ?3)) (call-interactively (lookup-key xide-chat-mode-map (kbd "C-c 3"))))
      (with-temp-buffer (xide-approve))
      (should (equal (got) "{\"Which parts\\nneed tests?\": \"Import, export\"}"))
      (ask xide-test--db)
      (call-interactively #'xide-deny)
      (should (equal (got) xide-agent-no-answer))
      ;; code you send is an answer only if you say so
      (ask xide-test--db)
      (with-current-buffer (find-file-noselect (expand-file-name "hello.py" repo))
        (let ((asked nil))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (q) (setq asked q) nil)))
            (should-error (xide-send-region (point-min) (line-end-position) a "Like this") :type 'user-error))
          (should (string-match-p "taken as your answer" asked)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
          (xide-send-region (point-min) (line-end-position) a "Like this")))
      (should (string-match-p "Which database\\?.*Like this.*import os" (got)))
      ;; saved and read again, as after a restart
      (ask xide-test--db)
      (xide-agent-save a)
      (setq xide--agents (delq a xide--agents))
      (xide-agent-load-all (xide-agent-home a))
      (let ((b (xide-agent-by-id (xide-agent-id a))))
        (should-not (eq a b))
        (should (eq (xide-agent-status b) 'stopped))
        (should-not (xide-agent-asking b))
        (should (string-match-p "Ask +Database" (xide-test--shown b))))
      (xide-agent-stop a))))

(ert-deftest xide-test-question-from-the-phone ()
  "The phone gets the questions with their options, and answers them; what
was written before it knew of a question is no answer to it."
  (xide-test--with-questions 'yolo
    (let* ((dev '(:id "d1" :name "phone" :control t)) (answers nil) (call nil)
           (act (lambda (action &rest in)
                  (setq answers nil)
                  ;; as it comes from the phone: JSON
                  (condition-case err
                      (xide-remote--agent-action 1 dev a action (xide-remote--body (xide-json-encode (or in '((x . 1))))))
                    (user-error (push (cons 400 (cadr err)) answers)))
                  (car answers)))
           (waits (lambda ()
                    (let ((w (json-parse-string (xide-remote--json (xide-remote--agent a)) :object-type 'alist)))
                      (setq call (alist-get 'call (alist-get 'waiting w)))
                      (alist-get 'waiting w))))
           (picked (lambda (&rest cells)
                     (cons 'answers (vconcat (mapcar (lambda (c) `((picked . ,(vconcat (car c))) (text . ,(or (cdr c) ""))))
                                                     cells))))))
      (cl-letf (((symbol-function 'xide-remote--send-json) (lambda (_ code obj) (push (cons code obj) answers))))
        (ask xide-test--db xide-test--parts)
        (let* ((w (funcall waits)) (qs (alist-get 'questions w)))
          (should (equal (alist-get 'kind w) "question"))
          (should (equal (mapcar (lambda (q) (alist-get 'multi q)) qs) '(:false t)))
          (should (equal (alist-get 'question (aref qs 1)) "Which parts\nneed tests?"))
          (should (equal (mapcar (lambda (o) (alist-get 'label o)) (alist-get 'options (aref qs 1)))
                         '("API" "UI" "Import, export")))
          ;; for a page from before
          (should (equal (alist-get 'text w) "Which database?\n\n1. SQLite\n2. PostgreSQL\n3. None (keep JSON)")))
        (should (eq (xide-remote--agent-need a) 'question))
        ;; not to be approved, not for another call, and only what there is to choose
        (dolist (action '("approve" "always"))
          (should (= (car (funcall act action (cons 'call call))) 409)))
        (should (= (car (funcall act "answer" '(call . "old") (funcall picked '((0)) '((0))))) 409))
        (dolist (given `(,(funcall picked '((0))) ,(funcall picked '((3)) '(nil)) ,(funcall picked '((0 1)) '(nil))
                         ,(funcall picked '((-1)) '(nil)) ,(funcall picked '(nil) '(nil . " ")) (answers . "x") (answers)))
          (should (= (car (funcall act "answer" (cons 'call call) given)) 400))
          (should (xide-agent-asking a)))
        (should (= (car (funcall act "send" '(text . "Look at the logs") '(message . t))) 409))
        (should (eq (plist-get (cdr (funcall act "mode" '(mode . "smart"))) :approved) :false))
        (should (= (car (funcall act "answer" (cons 'call call) (funcall picked '((1)) '((2 0) . " docs ")))) 200))
        (should (equal (got) "{\"Which database?\": \"PostgreSQL\", \"Which parts\\nneed tests?\": \"API, Import, export, docs\"}"))
        (should (string-match-p "📱 Answered from phone" (xide-test--shown a)))
        ;; the conversation there has what you answered
        (should (equal (mapcar (lambda (m) (plist-get m :text))
                               (seq-filter (lambda (m) (equal (plist-get m :role) "tool")) (xide-remote--messages a)))
                       '("Which database? → PostgreSQL" "Which parts need tests? → API, Import, export, docs")))
        (should (= (car (funcall act "answer" (cons 'call call) (funcall picked '((1)) '(nil)))) 409))
        ;; skipped
        (ask xide-test--db)
        (funcall waits)
        (should (= (car (funcall act "deny" (cons 'call call))) 200))
        (should (equal (got) xide-agent-no-answer))
        (should (equal (plist-get (car (last (seq-filter (lambda (m) (equal (plist-get m :role) "tool"))
                                                         (xide-remote--messages a))))
                                  :text)
                       "Database: skipped"))
        ;; a page from before answers with a message
        (ask xide-test--db)
        (should (= (car (funcall act "send" '(text . "2"))) 200))
        (should (equal (got) "{\"Which database?\": \"PostgreSQL\"}"))
        ;; a call to approve is not answered
        (xide-agent-set-mode a 'edit)
        (xide-agent-send a "two: look at both")
        (should (xide-test--wait (lambda () (xide-agent-pending-call a)) 10))
        (funcall waits)
        (should (= (car (funcall act "answer" (cons 'call call) (funcall picked '((0))))) 409))
        (xide-agent-stop a)))))

;;;; Plans

(defvar xide-test--plan
  "# Paging for `search`\n\n## Steps\n1. Add page and size\n2. Cap the size\n3. Tests for both\n\nLAST LINE")

(defmacro xide-test--with-plans (mode &rest body)
  "BODY as in `xide-test--with-questions', and it can hand in plans.
\(plan TEXT) has A do that, (waits) is the plan that waits for you, and
FILE is what it writes once one is approved."
  (declare (indent 1))
  `(xide-test--with-questions ,mode
     (let ((file (expand-file-name "plan.txt" repo)))
       (cl-flet* ((waits () (xide-agent-plan (xide-agent-pending-call a)))
                  (plan (text)
                    (xide-agent-send a (concat "plan:" text))
                    (should (xide-test--wait (lambda () (waits)) 10))))
         (ignore file #'waits #'plan)
         ,@body))))

(ert-deftest xide-test-plan-approved ()
  "You see all of a plan, and once you approve it the agent may change files."
  (xide-test--with-plans 'plan
    (plan xide-test--plan)
    (should (eq (xide-agent-status a) 'waiting))
    (should (equal (xide-agent-detail a) "approve the plan: Paging for search"))
    (should (string-match-p (concat "☰ Plan +Paging for search\n\n?## Steps\n1\\. Add page and size\n"
                                    "2\\. Cap the size\n3\\. Tests for both\n\nLAST LINE\n")
                            (xide-test--shown a)))
    (should (string-match-p (concat "THE PLAN WAITS FOR YOU .*\n+ y APPROVE, APPLY EDITS +"
                                    "a APPROVE, ASK BEFORE EDITS +n NOT THIS PLAN")
                            (card)))
    ;; a message that is no answer waits for the end of the turn
    (xide-agent-send a "chat: and then" t)
    (should (waits))
    (type "y")
    (should-not (card))
    (should (equal (got) "turn 2 of this session"))
    (should (file-exists-p file))
    (should (eq (xide-agent-mode a) 'auto))
    ;; the same process went on, in the new mode
    (should (equal (mapcar (lambda (r) (cadr (member "--permission-mode" r))) (xide-test--claude-runs log)) '("plan")))
    ;; drawn again, the transcript says the same
    (dotimes (_ 2)
      (should (string-match-p "☰ Plan +Paging for search +✔ approved\n\n?## Steps\n\\(.*\n\\)+LAST LINE\n" (xide-test--shown a)))
      (kill-buffer (xide-chat-buffer a)))))

(ert-deftest xide-test-plan-in-the-mode-before ()
  "With its plan approved an agent goes on in the mode it worked in before,
or in the other one: that it asks before each edit, or does not."
  (xide-test--with-plans 'edit
    (xide-agent-send a "chat: one")
    (got)
    (xide-agent-set-mode a 'plan)
    (plan xide-test--plan)
    (should (string-match-p "y APPROVE, ASK BEFORE EDITS +a APPROVE, APPLY EDITS" (card)))
    (type "y")
    (should (xide-test--wait (lambda () (equal (plist-get (xide-agent-pending-call a) :name) "write_file")) 10))
    (should (eq (xide-agent-mode a) 'edit))
    (should-not (file-exists-p file))
    (type "y")
    (should (equal (got) "Done as planned."))
    (should (file-exists-p file))
    (delete-file file)
    (xide-agent-set-mode a 'plan)
    (plan xide-test--plan)
    (type "a")
    (should (equal (got) "Done as planned."))
    (should (file-exists-p file))
    (should (eq (xide-agent-mode a) 'auto))
    ;; (to hand in plans is nothing that could be allowed for good)
    (should-not (xide-agent-allow a))
    ;; from now on it goes back to that
    (xide-agent-set-mode a 'plan)
    (should (equal (xide-agent-plan-modes a) '(auto edit)))
    ;; one that changes files already plans unasked: its mode stays
    (setf (xide-agent-mode a) 'smart)
    (should (equal (xide-agent-plan-modes a) '(smart edit)))))

(ert-deftest xide-test-plan-sent-back ()
  "What you say to a plan goes back with it, and the agent hands in another."
  (xide-test--with-plans 'plan
    (plan xide-test--plan)
    (type "cap it at 20,\nnot 50")
    (should (xide-test--wait (lambda () (string-search "- cap it at 20,\nnot 50" (or (waits) ""))) 10))
    (should (eq (xide-agent-mode a) 'plan))
    (should-not (file-exists-p file))
    ;; it is a message of yours, as any, and the turn goes on
    (should (string-match-p "LAST LINE\n\\(.*\n\\)*❯ cap it at 20, .*\nnot 50\n\\(.*\n\\)*☰ Plan +Paging for search\n"
                            (xide-test--shown a)))
    (should-not (string-match-p "did not approve\\|✗" (xide-test--shown a)))
    (should (= (length (xide-test--claude-runs log)) 1))
    (should (string-match-p "THE PLAN WAITS" (card)))
    ;; not this plan, and not a word about it
    (type "n")
    (should (equal (got) "I wait for you."))
    (should (eq (xide-agent-mode a) 'plan))
    (should-not (file-exists-p file))
    (dotimes (_ 2)
      (should (string-match-p (concat "☰ Plan +Paging for search\n\\(.*\n\\)*❯ cap it at 20,.*\nnot 50\n\\(.*\n\\)*"
                                      "☰ Plan +Paging for search +✗ not approved\n")
                              (xide-test--shown a)))
      (kill-buffer (xide-chat-buffer a)))
    ;; stopped: the card goes
    (plan "no heading\nin this one")
    (should (equal (xide-agent-detail a) "approve the plan: no heading"))
    (should (string-match-p "☰ Plan +no heading\n\n?no heading\nin this one\n" (xide-test--shown a)))
    (xide-agent-stop a)
    (should-not (card))))

(ert-deftest xide-test-plan-commands ()
  "The fleet, the lead and the commands for approvals say that it is a plan."
  (xide-test--with-plans 'plan
    (plan xide-test--plan)
    (dolist (card '(xide-list--cockpit-card xide-list--card))
      (let ((s (with-temp-buffer (funcall card a nil) (buffer-substring-no-properties (point-min) (point-max)))))
        (should (string-match-p "Plan: Paging for search" s))
        (when (eq card 'xide-list--cockpit-card) (should (string-match-p "⏎ +read.* y +approve.* N +deny" s)))))
    (should (equal (xide-lead--status a) "waiting for the user to approve its plan: Paging for search"))
    (let ((asked nil))
      (cl-letf (((symbol-function 'xide-active-agent) (lambda () a))
                ((symbol-function 'read-string) (lambda (p &rest _) (setq asked p) "smaller steps"))
                ((symbol-function 'y-or-n-p) (lambda (q) (setq asked q) nil)))
        ;; code you send is what you say to the plan only if you agree
        (with-current-buffer (find-file-noselect (expand-file-name "hello.py" repo))
          (should-error (xide-send-region (point-min) (line-end-position) a "Like this") :type 'user-error))
        (should (string-match-p "what to change in it" asked))
        (should (waits))
        (call-interactively #'xide-deny)
        (should (string-match-p "What to change in the plan" asked))
        (should (xide-test--wait (lambda () (string-search "- smaller steps" (or (waits) ""))) 10))
        (xide-approve)))
    (should (equal (got) "Done as planned."))
    ;; the file that Claude Code keeps the plan in is none of its work
    (dolist (f `((,(expand-file-name "~/.claude/plans/a-plan.md") t) (,(expand-file-name "~/.claude-work/plans/b.md") t)
                 (,(expand-file-name "~/.claude/notes.md") nil) (,(expand-file-name ".claude/plans/c.md" repo) nil)
                 (,(expand-file-name "docs/plans/d.md" repo) nil)))
      (should (eq (and (xide-cc--plan-file-p a (car f)) t) (cadr f))))))

(ert-deftest xide-test-letters-of-the-card ()
  "A letter that the card of an approval shows, sent alone, is that button."
  (xide-test--with-questions 'edit
    (let ((both (lambda ()
                  (xide-agent-send a "two: look at both")
                  (should (xide-test--wait (lambda () (= (length (xide-agent-queue a)) 2)) 10))))
          (said (lambda ()
                  (plist-get (car (last (seq-filter (lambda (m) (eq (plist-get m :role) 'user)) (xide-agent-messages a))))
                             :text))))
      (funcall both)
      (type "y")
      (type "n")
      (should (string-match-p "A allow .*\nB deny" (got)))
      (should (equal (funcall said) "two: look at both"))
      (with-current-buffer (xide-chat-input-buffer a) (should (equal (xide-chat--input-text) "")))
      (funcall both)
      (type "a")
      ;; (which goes for both)
      (should (equal (xide-agent-allow a) '("WebFetch")))
      (should (string-match-p "A allow .*\nB allow" (got)))
      (setf (xide-agent-allow a) nil)
      ;; what is more than a letter is a message, as it always was
      (funcall both)
      (type "chat: y")
      (should (equal (got) "turn 4 of this session"))
      (should (equal (funcall said) "chat: y"))
      ;; and so is the letter when nothing waits
      (type "y")
      (should (equal (funcall said) "y"))
      (xide-agent-stop a))))

(ert-deftest xide-test-plan-from-the-phone ()
  "The phone shows all of a plan, and approves it or sends it back."
  (xide-test--with-plans 'plan
    (let* ((dev '(:id "d1" :name "phone" :control t)) (answers nil)
           (act (lambda (action &rest in)
                  (setq answers nil)
                  (xide-remote--agent-action 1 dev a action (xide-remote--body (xide-json-encode in)))
                  (car answers)))
           (shown (lambda () (alist-get 'waiting (json-parse-string (xide-remote--json (xide-remote--agent a)) :object-type 'alist))))
           (said (lambda () (mapcar (lambda (m) (cons (plist-get m :role) (plist-get m :text))) (xide-remote--messages a))))
           (long (concat xide-test--plan "\n\n" (make-string 9000 ?x) "\n\nVERY LAST LINE")))
      (cl-letf (((symbol-function 'xide-remote--send-json) (lambda (_ code obj) (push (cons code obj) answers))))
        (plan long)
        (let ((w (funcall shown)))
          (should (equal (alist-get 'kind w) "approval"))
          (should (equal (alist-get 'plan w) long))
          (should (equal (alist-get 'go w) ["apply edits" "ask before edits"]))
          (should (equal (alist-get 'target w) "Paging for search"))
          ;; it stands on its card only
          (should (equal (mapcar #'car (funcall said)) '("user")))
          ;; (the answer for another call is none to this one)
          (should (= (car (funcall act "approve" '(call . "old"))) 409))
          (should (= (car (funcall act "deny" (cons 'call (alist-get 'call w)) '(text . "smaller steps"))) 200)))
        (should (xide-test--wait (lambda () (string-search "- smaller steps" (or (waits) ""))) 10))
        (should (string-match-p "📱 Sent back from phone: Paging for search" (xide-test--shown a)))
        (let ((m (funcall said)))
          (should (equal (mapcar #'car m) '("user" "assistant" "user")))
          (should (string-prefix-p "# Paging for `search`" (cdr (nth 1 m))))
          (should (equal (cdr (nth 2 m)) "smaller steps")))
        (should (= (car (funcall act "always" (cons 'call (alist-get 'call (funcall shown))))) 200))
        (should (string-match-p "📱 Approved from phone: Paging for search" (xide-test--shown a)))
        (should (xide-test--wait (lambda () (equal (plist-get (xide-agent-pending-call a) :name) "write_file")) 10))
        (should (eq (xide-agent-mode a) 'edit))
        (should (equal (alist-get 'plan (funcall shown)) ""))
        (should (member '("tool" . "approved") (funcall said)))
        (xide-agent-stop a)))))

(ert-deftest xide-test-plan-from-its-top ()
  "A plan higher than the window is read from its top, also when you come to
it later; once you approve it the chat goes on at its end."
  (xide-test--with-env
   (xide-test--with-claude
    (xide-test--with-cockpit
     (let* ((b (xide-agent-create :name "b" :root repo :provider 'claude-code :model "default" :mode 'plan))
            (long (concat "# A long plan\n\nFIRST\n\n" (mapconcat (lambda (i) (format "%d. step" i)) (number-sequence 1 90) "\n")))
            (top (lambda ()
                   (with-selected-window chat
                     (buffer-substring-no-properties (window-start) (save-excursion (goto-char (window-start)) (line-end-position))))))
            (at-end (lambda () (with-current-buffer (window-buffer chat) (pos-visible-in-window-p (1- (point-max)) chat)))))
       (xide-select-agent b) (xide-focus-chat) (redisplay)
       (setq chat (window-parameter (selected-window) 'xide-dock-of))
       (should (eq (window-buffer chat) (xide-chat-buffer b)))
       (xide-agent-send b (concat "plan:" long))
       (should (xide-test--wait (lambda () (xide-agent-plan (xide-agent-pending-call b))) 10))
       (redisplay)
       (should (string-match-p "☰ Plan +A long plan" (funcall top)))
       (should-not (funcall at-end))
       ;; its card drawn again leaves you where you read
       (set-window-start chat (with-current-buffer (window-buffer chat)
                                (save-excursion (goto-char (point-min)) (search-forward "40. step") (line-beginning-position))))
       (redisplay)
       (xide-agent-set-mode b 'smart)
       (redisplay)
       (should (string-match-p "40\\. step" (funcall top)))
       (xide-agent-set-mode b 'plan)
       ;; you come to it from another agent
       (xide-select-agent a) (redisplay)
       (should (eq (window-buffer chat) out))
       (xide-select-agent b) (redisplay)
       (should (string-match-p "☰ Plan +A long plan" (funcall top)))
       (xide-agent-approve b)
       (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done)) 10))
       (redisplay)
       (should (funcall at-end))
       (xide-agent-destroy b))))))

(ert-deftest xide-test-stop-ends-the-command ()
  "Stop also ends the command that Claude Code runs, and what comes next
waits until the old process is gone.  Emacs does not."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo)) (file (expand-file-name "ticks.txt" repo))
           (size (lambda () (or (file-attribute-size (file-attributes file)) 0)))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode 'yolo)))
      (xide-agent-send a "ticks: forever")
      (should (xide-test--wait (lambda () (> (funcall size) 5)) 10))
      (let* ((old (xide-agent-proc a)) (at (float-time))
             ;; (it needs 0.3 s to end; a busy machine may have needed them, too)
             (still (lambda () (or (process-live-p old) (> (- (float-time) at) 0.25)))))
        (xide-agent-stop a)
        (should (eq (xide-agent-status a) 'stopped))
        (should-not (xide-agent-proc a))
        (cl-letf (((symbol-function 'xide-cc--spawn)
                   (let ((spawn (symbol-function 'xide-cc--spawn)))
                     (lambda (agent) (should-not (process-live-p old)) (funcall spawn agent)))))
          (xide-agent-send a "chat: and now")
          (should (funcall still))
          (should (eq (xide-agent-status a) 'working))
          ;; stopped again meanwhile, that is not sent
          (xide-agent-stop a)
          (should (xide-test--wait (lambda () (not (process-live-p old))) 10))
          (xide-test--wait #'ignore 0.1)
          (should-not (xide-agent-proc a))
          (should (eq (xide-agent-status a) 'stopped))
          (should (equal (xide-cc-take-unheard a) "chat: and now"))
          (let ((n (funcall size)))
            (xide-agent-send a "ticks: again")
            ;; (it has read the message, and Emacs its word for that)
            (should (xide-test--wait (lambda () (and (> (funcall size) n) (not (xide-cc--get a :unheard)))) 10)))
          (setq old (xide-agent-proc a) at (float-time))
          (xide-agent-stop a)
          (xide-agent-send a "chat: at last")
          (should (funcall still))
          ;; (the command may write once more before it is told)
          (should (xide-test--wait (lambda () (not (process-live-p old))) 10))
          (let ((n (funcall size)))
            (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
            (xide-test--wait #'ignore 0.15)
            (should (= (funcall size) n)))))
      ;; so does Emacs's exit, once the agent is saved: it can go on
      (let ((n (funcall size)))
        (xide-agent-send a "ticks: forever")
        (should (xide-test--wait (lambda () (> (funcall size) n)) 10)))
      (let ((p (xide-agent-proc a)))
        (let ((xide--exiting nil)) (xide-test--exit))
        (should (xide-test--wait (lambda () (not (process-live-p p))) 2))
        (should (= (funcall size) (progn (xide-test--wait #'ignore 0.2) (funcall size))))
        (setq xide--agents nil)
        (xide-agent-load-all (xide-agent-home a))
        (setq a (car xide--agents))
        (should (eq (xide-agent-status a) 'stopped))
        (should (xide-agent-resumable-p a)))
      ;; one that does not end by itself is killed
      (let ((p (make-process :name "xide-test-deaf" :noquery t :connection-type 'pipe
                             :command '("sh" "-c" "trap '' TERM; while :; do sleep 0.1; done")))
            later)
        (cl-letf (((symbol-function 'run-at-time) (lambda (_s _r f) (setq later f))))
          (sleep-for 0.2)
          (xide-cc--terminate p))
        (xide-test--wait #'ignore 0.3)
        (should (process-live-p p))
        (funcall later)
        (should-not (process-live-p p)))
      ;; so is one that hangs as it exits after its turn, when a message waits
      (let ((p (make-process :name "xide-test-hangs" :noquery t :connection-type 'pipe
                             :command '("sleep" "60")
                             :sentinel (lambda (p _) (funcall (process-get p :then)))))
            (at (symbol-function 'run-at-time)) later)
        (process-put p :ending t)
        (setf (xide-agent-proc a) p)
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (s r f &rest args) (if (equal s 3) (setq later f) (apply at s r f args)))))
          (xide-agent-send a "chat: after it"))
        (xide-test--wait #'ignore 0.1)
        (should (process-live-p p))
        (funcall later)
        (should-not (process-live-p p))
        (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10)))
      ;; Windows has no such signal
      (let ((p (make-process :name "xide-test-win" :noquery t :command '("sleep" "5"))) ran)
        (cl-letf (((symbol-function 'call-process) (lambda (&rest args) (setq ran args)))
                  ((symbol-function 'run-at-time) #'ignore))
          (let ((system-type 'windows-nt)) (xide-cc--terminate p)))
        (should (equal ran (list "taskkill" nil 0 nil "/T" "/F" "/PID" (number-to-string (process-id p)))))
        (delete-process p))))))

(ert-deftest xide-test-several-end-at-once ()
  "Agents at work that go together are all stopped before the first one goes:
what they run takes its time to end.  Nobody waits for that."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo))) (retire (symbol-function 'xide-cc-retire))
           (xide-notify-function (lambda (_a text) (ert-fail (concat "you are told: " text)))))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'xide-cc--ends-p) (lambda (_p) (ert-fail "it waits"))))
        (dolist (go (list (lambda (_a) (xide-close-project repo)) #'xide-kill-agent
                          (lambda (a) (setf (xide-agent-mission a) (list :name "m" :status 'building :base "main"))
                            (xide-mission-delete a))))
          (setq xide-projects (list repo) xide-project repo)
          (let* ((a (xide-agent-create :name "a" :root repo :provider 'claude-code :mode 'yolo))
                 (all (cons a (mapcar (lambda (n) (xide-agent-create :name n :root repo :provider 'claude-code :mode 'yolo
                                                                     :parent (xide-agent-id a)))
                                      '("b" "c"))))
                 procs at-first)
            (dolist (x all) (xide-agent-send x "ticks: forever"))
            (should (xide-test--wait
                     (lambda () (seq-every-p (lambda (x) (plist-get (car (last (xide-agent-messages x))) :calls)) all))))
            (setq procs (mapcar #'xide-agent-proc all))
            ;; what waits for them hears of it when all are gone
            (xide-pipeline--put a :status 'running :stages '((review)) :pos 0 :await (list (cons (xide-agent-id (nth 1 all)) t)))
            (cl-letf (((symbol-function 'xide-cc-retire)
                       (lambda (x)
                         (unless at-first (setq at-first (mapcar #'xide-agent-status all)))
                         (funcall retire x))))
              (funcall go a))
            (should (equal at-first '(stopped stopped stopped)))
            (should-not xide--agents)
            (should (xide-test--wait (lambda () (not (seq-some #'process-live-p procs)))))
            (xide-test--wait #'ignore 0.05))))))))

(ert-deftest xide-test-gone-with-its-folder ()
  "Before the folder of an agent that is gone goes too, its CLI has ended,
and before the agent is at work again, its project open once more."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-dir (xide-test--repo))) (ends (symbol-function 'xide-cc--ends-p))
           (wt (expand-file-name (format "%s-wt" (directory-file-name repo)))) (waited nil)
           (busy (lambda (&rest args)
                   (let ((a (apply #'xide-agent-create :name "a" :provider 'claude-code :mode 'yolo args)))
                     (xide-agent-send a "ticks: forever")
                     (should (xide-test--wait (lambda () (plist-get (car (last (xide-agent-messages a))) :calls))))
                     ;; it does not end before somebody waits for it
                     (signal-process (xide-agent-proc a) 'SIGSTOP)
                     (setq waited nil)
                     a))))
      (setq xide-projects (list repo) xide-project repo)
      (cl-letf (((symbol-function 'xide-cc--ends-p)
                 (lambda (p) (cl-pushnew p waited) (signal-process p 'SIGCONT) (funcall ends p)))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        ;; its folder stays: nobody waits, unless that goes after all
        (let* ((a (funcall busy :root repo)) (p (xide-agent-proc a)))
          (xide-kill-agent a)
          (xide-cc-gone (list (expand-file-name "docs" repo)))
          (should-not waited)
          (xide-cc-gone (list repo))
          (should (equal waited (list p)))
          (should-not (process-live-p p)))
        ;; its own worktree: what is not committed there is counted when nothing writes any more
        ;; (also when it got another provider's model while it was at work)
        (dolist (provider '(claude-code mockant))
          (xide-test--git repo "worktree" "add" "-q" "-b" (format "side-%s" provider) wt)
          (let* ((a (funcall busy :root wt :home repo :worktree wt)) (p (xide-agent-proc a)))
            (setf (xide-agent-provider a) provider)
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (q) (when (string-match-p "worktree" q) (should (memq p waited))) t)))
              (xide-kill-agent a))
            (should-not (file-exists-p wt))))
        ;; its project closed and opened again
        (let* ((a (funcall busy :root repo)) (p (xide-agent-proc a)))
          (xide-close-project repo)
          (should-not waited)
          (xide-open-project repo)
          (setq a (xide-agent-by-id (xide-agent-id a)))
          (xide-agent-send a "chat: again")
          (xide-test--wait #'ignore 0.2)
          (should (process-live-p p))
          (should-not (xide-agent-proc a))
          (should-not waited)
          (signal-process p 'SIGCONT)
          (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
          (should-not (process-live-p p))))))))

(ert-deftest xide-test-waiting-after-restart ()
  "An approval that waited when Emacs closed cannot be given any more:
the CLI that asked is gone.  The agent is stopped, and can go on."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode 'edit))
           (home (xide-agent-home a)))
      (xide-agent-send a "make answer return 2")
      (should (xide-test--wait (lambda () (xide-agent-pending-call a)) 10))
      (xide-agent-save a)
      (delete-process (xide-agent-proc a))
      (setq xide--agents nil)
      (xide-agent-load-all home)
      (let ((b (car xide--agents)))
        (should (eq (xide-agent-status b) 'stopped))
        (should-not (xide-agent-pending-call b))
        (should (xide-agent-resumable-p b))
        (xide-resume b)
        (should (xide-test--wait (lambda () (xide-agent-pending-call b)) 10))
        (xide-agent-approve b)
        (should (xide-test--wait (lambda () (eq (xide-agent-status b) 'done)) 10)))))))

(ert-deftest xide-test-unsent-is-kept ()
  "What waited for the end of a turn when Emacs exits, or a project is closed,
is back in the input box when the project is open again; what you were
writing there, too."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo)) (home (xide-project-of repo))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"))
           (types (lambda (agent text) (with-current-buffer (xide-chat-input-buffer agent) (goto-char (point-max)) (insert text))))
           ;; (a new Emacs)
           (again (lambda () (setq xide--agents nil) (xide-agent-load-all home) (car xide--agents))))
      (xide-agent-send a "stall: one")
      (should (xide-test--wait (lambda () (string-search "Starting" (xide-agent-text-so-far a))) 10))
      (xide-agent-reply a "first")
      (xide-agent-send a "a report" t)
      (xide-agent-reply a "second\nline")
      (funcall types a "half a sent")
      (xide--save-all)
      (let ((p (xide-agent-proc a)) (b (funcall again)))
        (delete-process p)
        (should (eq (xide-agent-status b) 'stopped))
        (should-not (xide-agent-inputs b))
        ;; (`J' asks about it)
        (should (equal (xide-agent-not-sent b) "first\n\nsecond\nline\n\nhalf a sent"))
        ;; you have not looked at it, and Emacs exits again
        (xide--save-all)
        (setq b (funcall again))
        (should (equal (xide-chat-typed b) ""))
        (with-current-buffer (xide-chat-input-buffer b)
          (should (equal (xide-chat-typed b) "first\n\nsecond\nline\n\nhalf a sent"))
          (should (= (point) (point-max))))
        (should (equal (xide-agent-not-sent b) (xide-chat-typed b)))
        ;; it is at work, and the project is closed
        (with-current-buffer (xide-chat-input-buffer b) (delete-region xide-chat--input (point-max)))
        (xide-agent-send b "stall: two")
        (should (xide-test--wait (lambda () (string-search "Starting" (xide-agent-text-so-far b))) 10))
        (xide-agent-reply b "third")
        (funcall types b "x")
        (setq xide-projects (list home))
        (xide-close-project home)
        (should-not xide--agents)
        (setq b (funcall again))
        (should (equal (xide-agent-not-sent b) "third\n\nx"))
        ;; sent at last: it is not there a second time
        (with-current-buffer (xide-chat-input-buffer b) (call-interactively (key-binding (kbd "C-c C-c"))))
        (should (equal (car (last (xide-subagent--user-texts b))) "third\n\nx"))
        (xide-agent-stop b)
        (xide--save-all)
        (should-not (xide-agent-not-sent (funcall again))))))))

(ert-deftest xide-test-session-gone ()
  "Claude Code deleted the session: the message goes out in a new one."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo)) infos
           (watch (lambda (_a event &rest args) (when (eq event 'info) (push (car args) infos))))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode 'edit)))
      (xide-agent-send a "chat: one")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (add-hook 'xide-agent-event-functions watch)
      (unwind-protect
          (dolist (what '("chat: a month later" resume))
            (let* ((old (xide-agent-session a))
                   (process-environment (cons (concat "XIDE_MOCK_GONE=" old) process-environment)))
              (setq infos nil)
              (if (stringp what) (xide-agent-send a what)
                ;; to carry on alone would mean nothing to a new session
                (setf (xide-agent-status a) 'stopped)
                (xide-resume a))
              (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(done error))) 10))
              (should (eq (xide-agent-status a) 'done))
              (should-not (equal (xide-agent-session a) old))
              (should (string-match-p "no longer has this conversation" (car infos)))
              (should (equal (xide-agent-last-report a) "turn 1 of this session"))))
        (remove-hook 'xide-agent-event-functions watch))))))

(ert-deftest xide-test-start-ahead ()
  "Claude Code starts when you begin to write; the message finds it ready."
  :tags '(slow)
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo))
           (make (lambda (name) (xide-agent-create :name name :root repo :provider 'claude-code
                                                   :model "default" :mode 'edit)))
           (a (funcall make "one")) (b (funcall make "two"))
           (type (lambda (agent text)
                   (with-current-buffer (xide-chat-input-buffer agent) (goto-char (point-max)) (insert text))))
           (send (lambda (agent) (with-current-buffer (xide-chat-input-buffer agent) (xide-chat-send))))
           (runs (lambda () (length (xide-test--claude-runs log))))
           (waits (lambda (agent) (let ((p (xide-agent-proc agent)))
                                    (and (process-live-p p) (xide-agent--ahead-p agent)
                                         (not (process-get p :ending))))))
           (ready (lambda (agent) (xide-test--wait (lambda () (funcall waits agent)) 5)))
           (answered (lambda (agent text)
                       (xide-test--wait (lambda () (and (eq (xide-agent-status agent) 'done)
                                                        (equal (xide-agent-last-report agent) text)))
                                        10))))
      ;; a key typed: it starts, once, and nothing else is seen of it
      (funcall type a "c") (funcall type a "h")
      (should (funcall ready a))
      (funcall type a "at: one")
      (should (xide-test--wait (lambda () (= (funcall runs) 1)) 5))
      (xide-test--wait #'ignore 0.2)
      (should (= (funcall runs) 1))
      (should (eq (xide-agent-status a) 'idle))
      (should-not (or (xide-agent-messages a) (xide-agent-session a)))
      ;; the message goes to that one
      (let ((p (xide-agent-proc a)))
        (funcall send a)
        (should (eq (xide-agent-proc a) p))
        (should-not (funcall waits a)))
      (should (funcall answered a "turn 1 of this session"))
      (should (= (funcall runs) 1))
      ;; the next one too: it resumes the session
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      (funcall type a "chat: two")
      (should (funcall ready a))
      (funcall send a)
      (should (funcall answered a "turn 2 of this session"))
      (should (= (funcall runs) 2))
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      ;; a side question goes to an agent of its own
      (dolist (s '("/" "b" "t" "w" " " "why")) (funcall type a s))
      (xide-test--wait #'ignore 0.2)
      (should (= (funcall runs) 2))
      (with-current-buffer (xide-chat-input-buffer a) (delete-region xide-chat--input (point-max)))
      ;; another mode: one that has it takes its place
      (funcall type a "chat: three")
      (should (funcall ready a))
      (let ((p (xide-agent-proc a)))
        (xide-agent-set-mode a 'plan)
        (should (xide-test--wait (lambda () (and (funcall waits a) (not (eq (xide-agent-proc a) p)))) 5))
        (should-not (process-live-p p)))
      (should (xide-test--wait (lambda () (= (funcall runs) 4)) 5))
      (should (equal (cadr (member "--permission-mode" (car (last (xide-test--claude-runs log))))) "plan"))
      (funcall send a)
      (should (funcall answered a "turn 3 of this session"))
      (should (= (funcall runs) 4))
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      ;; one waits at a time
      (funcall type a "c")
      (should (funcall ready a))
      (funcall type b "c")
      (should (funcall ready b))
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      ;; it waits while you write, and a while longer
      (let ((p (xide-agent-proc b)))
        (setq xide-cc--ahead-typed (- (float-time) 60))
        (xide-cc--ahead-watch)
        (should-not (process-get p :ending))
        (funcall type b "h")
        (should (< (- (float-time) xide-cc--ahead-typed) 30))
        ;; no message after all: it ends, which is no error of the agent's
        (let ((xide-claude-start-ahead 0.1))
          (xide-cc--ahead-watch)
          (should (xide-test--wait (lambda () (process-get p :ending)) 5)))
        (should (xide-test--wait (lambda () (not (process-live-p p))) 5))
        (should (eq (xide-agent-status b) 'idle)))
      (funcall type b "at: again")
      (should (funcall ready b))
      ;; a key while it ends: the next one starts after it
      (let ((p (xide-agent-proc b)))
        (setq xide-cc--ahead-typed 0)
        (xide-cc--ahead-watch)
        (setq xide-cc--ahead-typed (float-time))
        (xide-cc--start-ahead b)
        (should (eq (xide-agent-proc b) p))
        (should (funcall ready b))
        (should-not (process-live-p p)))
      ;; there is one already
      (let ((p (xide-agent-proc b)))
        (xide-cc--start-ahead b)
        (should (eq (xide-agent-proc b) p))
        (should-not (process-get p :ending)))
      ;; an agent that goes takes it along
      (let ((p (xide-agent-proc b)))
        (xide-agent-destroy b)
        (should (process-get p :ending))
        (should (xide-test--wait (lambda () (not (process-live-p p))))))
      ;; its settings are others by the time of the message: it is not used
      (funcall type a "hat: four")
      (should (funcall ready a))
      (let ((p (xide-agent-proc a)) (xide-claude-extra-args '("--debug")))
        (funcall send a)
        (should (process-get p :ending))
        (should (funcall answered a "turn 4 of this session"))
        (should-not (process-live-p p)))
      (should (member "--debug" (car (last (xide-test--claude-runs log)))))
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      ;; not wanted
      (let ((xide-claude-start-ahead nil) (n (funcall runs)))
        (funcall type a "chat: five")
        (xide-test--wait #'ignore 0.2)
        (should (= (funcall runs) n))
        (funcall send a)
        (should (funcall answered a "turn 5 of this session")))
      ;; the model of an API: Claude Code is not asked any more
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      (funcall type a "c")
      (should (funcall ready a))
      (xide-agent-set-model a 'mockant "mock-a")
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      (xide-test--wait #'ignore 0.6)
      (should-not (xide-agent-proc a))))))

(ert-deftest xide-test-start-ahead-session-gone ()
  "Its session is gone, or it cannot start: only the message you send matters."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((repo (xide-test--repo)) (sent nil)
           (watch (lambda (_a event &rest args) (when (eq event 'user) (push (car args) sent))))
           (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default" :mode 'edit))
           (type (lambda (text)
                   (with-current-buffer (xide-chat-input-buffer a) (goto-char (point-max)) (insert text)))))
      (xide-agent-send a "chat: one")
      (should (xide-test--wait (lambda () (and (eq (xide-agent-status a) 'done) (not (xide-agent-proc a)))) 10))
      (add-hook 'xide-agent-event-functions watch)
      (unwind-protect
          (let* ((old (xide-agent-session a))
                 (process-environment (cons (concat "XIDE_MOCK_GONE=" old) process-environment)))
            (funcall type "c")
            (should (xide-test--wait (lambda () (and (xide-cc--get a :no-ahead) (not (xide-agent-proc a)))) 5))
            ;; the message before is not sent again, nor is it tried with each key
            (funcall type "hat: a month later")
            (xide-test--wait #'ignore 0.3)
            (should-not sent)
            (should (equal (list (xide-agent-status a) (xide-agent-session a)) (list 'done old)))
            (should (= (length (xide-test--claude-runs log)) 2))
            (with-current-buffer (xide-chat-input-buffer a) (xide-chat-send))
            (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(done error))) 10))
            (should (equal sent '("chat: a month later")))
            (should (equal (xide-agent-last-report a) "turn 1 of this session"))
            (should-not (equal (xide-agent-session a) old)))
        (remove-hook 'xide-agent-event-functions watch))
      ;; no such program: the message says so, not the key
      (should (xide-test--wait (lambda () (not (xide-agent-proc a))) 5))
      (cl-letf (((symbol-function 'xide-claude-program) #'ignore))
        (funcall type "chat: two")
        (should (xide-test--wait (lambda () (xide-cc--get a :no-ahead)) 5))
        (should (eq (xide-agent-status a) 'done))
        (with-current-buffer (xide-chat-input-buffer a) (xide-chat-send))
        (should (eq (xide-agent-status a) 'error)))
      ;; and it is tried again after that
      (funcall type "chat: three")
      (should (xide-test--wait (lambda () (xide-agent--ahead-p a)) 5))))))

(ert-deftest xide-test-api-errors ()
  "However a provider says what is wrong, the agent stops and shows it."
  (xide-test--start-server)
  (xide-test--with-env
   (let ((repo (xide-test--repo)))
     (dolist (provider '(mockant mockoai))
       (dolist (c '(("mock-bad-string" . "HTTP 404 model not found")
                    ("mock-bad-array" . "HTTP 400 API key not valid")
                    ("mock-bad-200" . "quota used up")
                    ("mock-bad-late" . "Overloaded")))
         (let ((a (xide-agent-create :name "a" :root repo :provider provider :model (car c))))
           (xide-agent-send a "hi")
           (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'error)) 10))
           (should (equal (list (car c) (xide-agent-detail a)) (list (car c) (cdr c))))
           (should (xide-agent-resumable-p a))
           ;; what came before the error was shown, and is remembered
           (should (equal (plist-get (cadr (xide-agent-messages a)) :text)
                          (and (equal (car c) "mock-bad-late") "Half"))))))
     (should (equal (xide--error-text '((detail . "nope"))) "nope"))
     (should (equal (xide--error-text '((error . ((code . 7))))) "((code . 7))"))
     (should-not (xide--error-text '((choices . []))))
     (should-not (xide--error-text nil)))))

(ert-deftest xide-test-inner-errors ()
  "A panel that fails holds up no agent, and an agent that cannot go on
says so: it does not look busy for ever."
  (xide-test--start-server)
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (after 0)
          (bad (lambda (&rest _) (error "Cannot draw")))
          (good (lambda (&rest _) (cl-incf after)))
          ;; as in a session of yours, where nobody debugs
          (run (lambda (name)
                 (let* ((debug-on-error nil) (inhibit-message t)
                        (a (xide-agent-create :name name :root repo :provider 'mockant :model "mock-a" :mode 'yolo)))
                   (xide-agent-send a "make answer return 2")
                   (xide-test--wait (lambda () (memq (xide-agent-status a) '(done error))) 10)
                   (list (xide-agent-status a) (xide-agent-detail a)))))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a" :mode 'yolo)))
     (add-hook 'xide-agent-event-functions good)
     (add-hook 'xide-agent-event-functions bad)
     (unwind-protect (should (equal (funcall run "b") '(done "turn complete")))
       (remove-hook 'xide-agent-event-functions good)
       (remove-hook 'xide-agent-event-functions bad))
     (should (> after 5))
     (cl-letf (((symbol-function 'xide-agent--needs-approval) (lambda (&rest _) (error "Inner trouble"))))
       (should (equal (funcall run "c") '(error "Inner trouble"))))
     ;; a call with an odd input is the model's to put right
     (dolist (in '((path . 5) (path . nil) (path . [1]) (command . 7) (pattern . 3)))
       (dolist (tool '("read_file" "edit_file" "write_file" "list_files" "grep" "run_shell"))
         (should (stringp (car (xide-test--exec a tool (car in) (cdr in))))))))))

(ert-deftest xide-test-raw-bytes ()
  "A tool result that is no text does not end the conversation."
  (xide-test--start-server)
  (let ((bad (concat "caf" (string #x3fffe9) " 登录" (string #xd800))))
    (should (equal (xide-json-encode `((k . [,bad]))) "{\"k\":[\"caf\ufffd 登录\ufffd\"]}"))
    (should (equal (xide-json-encode '(:a "é登" :b [1 :null :false t])) "{\"a\":\"é登\",\"b\":[1,null,false,true]}"))
    (xide-test--with-env
     (let* ((repo (xide-test--repo))
            (a (xide-agent-create :name "a" :root repo :provider 'mockant :model "mock-a" :mode 'yolo)))
       (setf (xide-agent-messages a)
             (list (list :role 'user :text "look")
                   (list :role 'assistant :text "" :calls (list (list :id "t1" :name "run_shell" :input nil)))
                   (list :role 'tool :results (list (list :id "t1" :name "run_shell" :content bad)))))
       (xide-agent-send a "go on")
       (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(done error))) 10))
       (should (eq (xide-agent-status a) 'done))))))

(ert-deftest xide-test-calls-without-results ()
  "Another provider gets a result for each call, right after it."
  (cl-flet ((a (&rest ids) (list :role 'assistant :text "" :calls (mapcar (lambda (i) (list :id i :name "n")) ids)))
            (tr (&rest ids) (list :role 'tool :results (mapcar (lambda (i) (list :id i :content (concat "r" i))) ids)))
            (short (ms) (mapcar (lambda (m) (pcase (plist-get m :role)
                                              ('assistant (cons 'a (mapcar (lambda (c) (plist-get c :id)) (plist-get m :calls))))
                                              ('tool (cons 'r (mapcar (lambda (r) (plist-get r :content)) (plist-get m :results))))
                                              (_ 'u)))
                                ms)))
    (let ((u '(:role user :text "x")) (none "No result: the turn was interrupted."))
      ;; as it should be: left alone
      (let ((ms (list u (a "1" "2") (tr "1" "2") (a "3") (tr "3") (a))))
        (should (equal (xide--paired-messages ms) ms)))
      ;; side by side, as Claude Code tells it
      (should (equal (short (xide--paired-messages (list u (a "1") (a "2") (tr "1") (tr "2") (a))))
                     '(u (a "1" "2") (r "r1") (r "r2") (a))))
      ;; stopped, then a new message
      (should (equal (short (xide--paired-messages (list u (a "1" "2") (tr "1") u)))
                     `(u (a "1" "2") (r "r1") (r ,none) u)))
      ;; a result that comes after the model went on
      (should (equal (short (xide--paired-messages (list (a "1") (a "2") (tr "1") (a "3") (tr "2") (tr "3"))))
                     `((a "1" "2") (r "r1") (r ,none) (a "3") (r "r3")))))))

(ert-deftest xide-test-commands-end ()
  "A command has nothing to read, and one that prints without end is stopped."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (start (float-time))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :mode 'yolo)))
     (should (equal (xide-test--exec a "run_shell" 'command "cat; echo end") '("end\n\n[exit code 0]")))
     (should (equal (xide-test--exec a "run_shell" 'command "exit 3") '("\n[exit code 3]" . t)))
     (when (executable-find "rg")
       ;; an empty pipe would be searched instead of the folder
       (should (string-match-p "hello.py:def answer" (car (xide-test--exec a "run_shell" 'command "rg answer")))))
     (let ((r (xide-test--exec a "run_shell" 'command "yes")))
       (should (string-suffix-p "[stopped: more than 100 MB of output]\n[exit code 9]" (car r)))
       (should (< (length (car r)) (+ xide-tool-output-limit 200))))
     ;; of a long output the end is kept too: there a test run says what failed
     (let ((r (car (xide-test--exec a "run_shell" 'command "seq 1 20000; echo 3 failed"))))
       (should (string-prefix-p "1\n2\n" r))
       (should (string-match-p "characters left out" r))
       (should (string-suffix-p "20000\n3 failed\n\n[exit code 0]" r)))
     (let ((xide-shell-timeout 0.5))
       (should (string-suffix-p "[killed after 0.5s timeout]\n[exit code 9]"
                                (car (xide-test--exec a "run_shell" 'command "sleep 20")))))
     ;; `timeout' puts what it runs into a process group of its own
     (when (executable-find "timeout")
       (let* ((file (make-temp-file "xide-pid")) (xide-shell-timeout 0.5)
              (command (format "timeout 20 sh -c 'echo $$ > %s; while :; do sleep 0.05; done'; echo over" file))
              (id (lambda () (with-temp-buffer (insert-file-contents file) (and (> (buffer-size) 0) (read (buffer-string))))))
              (ended (lambda () (member (alist-get 'state (process-attributes (funcall id))) '(nil "Z")))))
         (should (string-suffix-p "[killed after 0.5s timeout]\n[exit code 9]" (car (xide-test--exec a "run_shell" 'command command))))
         (should (funcall ended))
         ;; the same when you stop the agent
         (write-region "" nil file nil 'quiet)
         (setq xide-shell-timeout 20)
         (xide-agent--exec a (list :id "1" :name "run_shell" :input `((command . ,command))) #'ignore)
         (should (xide-test--wait id 5))
         (should-not (funcall ended))
         (xide-agent-stop a)
         (should (funcall ended))
         ;; and when Emacs exits
         (write-region "" nil file nil 'quiet)
         (xide-agent--exec a (list :id "2" :name "run_shell" :input `((command . ,command))) #'ignore)
         (should (xide-test--wait id 5))
         (let ((xide--exiting nil)) (xide--exit))
         (should (xide-test--wait ended 5))))
     (should (< (- (float-time) start) 15)))))

(ert-deftest xide-test-writing-never-asks ()
  "Emacs does not stop to ask about a file that something else uses too."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (file (expand-file-name "hello.py" repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :mode 'auto))
          (lock (lambda (f) (make-symbolic-link "you@elsewhere.123:456"
                                                (expand-file-name (concat ".#" (file-name-nondirectory f))
                                                                  (file-name-directory f))
                                                t)))
          (project-list-file (expand-file-name "projects" xide-data-directory))
          (create-lockfiles t) (xide-theme nil) (xide-frame-style nil))
     (cl-letf (((symbol-function 'ask-user-about-lock) (lambda (&rest _) (error "Asked about a lock")))
               ((symbol-function 'userlock--ask-user-about-supersession-threat)
                (lambda (&rest _) (error "Asked about a changed file"))))
       ;; another Emacs has the file, or writes one of XIDE's at the same moment
       (funcall lock file)
       (should-not (cdr (xide-test--exec a "edit_file" 'path "hello.py" 'old_string "return 1" 'new_string "return 2")))
       (funcall lock (xide-data-file "x.eld"))
       (xide-write-sexp (xide-data-file "x.eld") '(1))
       (should (equal (xide-read-sexp (xide-data-file "x.eld")) '(1)))
       (funcall lock project-list-file)
       (delete-other-windows)
       (let ((inhibit-message t)) (xide repo) (xide-quit))
       (should (file-exists-p project-list-file))
       ;; the file is open here, and git changed it
       (delete-file (expand-file-name ".#hello.py" repo))
       (let ((buf (find-file-noselect file)))
         (sleep-for 0.01)
         (write-region "# changed\nreturn 3\n" nil (concat file ".new") nil 'silent)
         (rename-file (concat file ".new") file t)
         (should-not (verify-visited-file-modtime buf))
         (should-not (cdr (xide-test--exec a "edit_file" 'path "hello.py" 'old_string "return 3" 'new_string "return 4")))
         (with-current-buffer buf
           (should (equal (buffer-string) "# changed\nreturn 4\n"))
           ;; your own unsaved text stays, and saving it asks you first
           (goto-char (point-max)) (insert "mine\n")
           (should-not (cdr (xide-test--exec a "write_file" 'path "hello.py" 'content "return 5\n")))
           (should (string-match-p "mine" (buffer-string)))
           (should-not (verify-visited-file-modtime buf))
           (set-buffer-modified-p nil))
         (kill-buffer buf))))))

(ert-deftest xide-test-files-keep-their-encoding ()
  "An agent's edit keeps a file's line ends and encoding, or says why not."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (file (expand-file-name "f.txt" repo))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant :mode 'auto))
          (set-file (lambda (s) (let ((coding-system-for-write 'no-conversion)) (write-region s nil file nil 'silent))))
          (bytes (lambda () (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                              (buffer-string))))
          (write (lambda (s) (cdr (xide-test--exec a "write_file" 'path "f.txt" 'content s))))
          (edit (lambda (old new) (xide-test--exec a "edit_file" 'path "f.txt" 'old_string old 'new_string new))))
     (funcall set-file "one\r\ntwo\r\n")
     (should-not (funcall write "页\ntwo\n"))
     (should (equal (funcall bytes) (encode-coding-string "页\r\ntwo\r\n" 'utf-8-unix)))
     (should-not (funcall write "a\r\nb\r\n"))
     (should (equal (funcall bytes) "a\r\nb\r\n"))
     (should-not (cdr (funcall edit "b" "登\nc")))
     (should (equal (funcall bytes) (encode-coding-string "a\r\n登\r\nc\r\n" 'utf-8-unix)))
     ;; an encoding without the new character: nothing is lost
     (funcall set-file "caf\351\ntwo\n")
     (should (string-match-p "has no \"登\": nothing was changed" (car (funcall edit "two" "登"))))
     (should (equal (funcall bytes) "caf\351\ntwo\n"))
     (should-not (cdr (funcall edit "two" "drei é")))
     (should (equal (funcall bytes) "caf\351\ndrei \351\n"))
     ;; upper and lower case are not the same text
     (funcall set-file "Config = 1\nconfig = 2\n")
     (should-not (cdr (funcall edit "config" "conf")))
     (should (equal (funcall bytes) "Config = 1\nconf = 2\n"))
     (should (string-match-p "not found" (car (funcall edit "CONF" "x"))))
     ;; a long text without a semicolon was too much for the search for names
     (let ((text (mapconcat (lambda (i) (format "- item %d is fixed" i)) (number-sequence 1 15000) "\n")))
       (should-not (funcall write (concat "Release notes (all of them)\n" text)))
       (should (equal (xide-agent-relpath a file) "f.txt"))))))

(ert-deftest xide-test-network-cannot-tell ()
  "Behind a gateway that only Claude Code knows, no check gets through: a
silent reply is left alone, and a failed turn is tried again."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (up nil)
          (process-environment (cons "ANTHROPIC_BASE_URL" process-environment))
          (a (xide-agent-create :name "cc" :root repo :provider 'claude-code :model "default"))
          (p (make-process :name "xide-test-sleep" :command '("sleep" "20") :noquery t))
          (xide-net--try-after 0.2) (xide-net-check-intervals '(0.05)) (xide-net-max-resumes 2)
          (resumed 0))
     (cl-letf (((symbol-function 'xide-net-probe) (lambda (_url cb) (funcall cb up)))
               ((symbol-function 'xide-cc-continue)
                (lambda (x) (cl-incf resumed) (xide-agent--offline x "Connection error."))))
       (unwind-protect
           (cl-flet ((silent () (setf (xide-agent-status a) 'working (xide-agent-proc a) p)
                       (process-put p :xide-net t) (process-put p :xide-checked nil)
                       (process-put p :xide-last (- (float-time) 1000))
                       (xide-agent--net-stall-check a)
                       (and (xide-agent-offline-p a) t)))
             (should-not (silent))
             (should (process-live-p p))
             ;; the turn failed: it is tried again after a while, not for ever
             (xide-agent--offline a "Connection error.")
             (should (xide-test--wait (lambda () (= resumed 2)) 5))
             (xide-test--wait #'ignore 0.5)
             (should (= resumed 2))
             (should (xide-agent-offline-p a))
             (xide-agent--net-clear a)
             ;; an answer once: from then on a check tells
             (setq up t)
             (should-not (silent))
             (setq up nil)
             (should (silent))
             (should-not (process-live-p p)))
         (xide-agent--net-clear a)
         (when (process-live-p p) (delete-process p)))))))

;;;; What XIDE keeps on disk

(ert-deftest xide-test-projects-with-like-names ()
  "Projects whose paths look the same in plain letters have a folder each,
and one that was there before keeps its own."
  (xide-test--with-env
   (let* ((top (file-name-as-directory (make-temp-file "xide-top" t)))
          (mk (lambda (name) (let ((d (expand-file-name (concat name "/") top))) (make-directory d t) (xide-dir d))))
          (a (funcall mk "登录")) (b (funcall mk "支付")) (c (funcall mk "x-y")) (d (funcall mk "x/y"))
          (forget (lambda () (setq xide--agents nil) (clrhash xide--project-keys)))
          (names (lambda (root)
                   (funcall forget)
                   (xide-agent-load-all root)
                   (sort (mapcar #'xide-agent-name xide--agents) #'string<))))
     ;; the first one has the folder that older versions gave it
     (should (equal (file-name-nondirectory (directory-file-name (xide-project-dir c))) (xide--plain-key c)))
     (let ((dirs (mapcar #'xide-project-dir (list a b c d))))
       (should (= (length (delete-dups (copy-sequence dirs))) 4))
       (should (= (length (xide-known-projects)) 4))
       ;; the same again in a new session, in any order, and by another name
       (clrhash xide--project-keys)
       (should (equal (nreverse (mapcar #'xide-project-dir (list d c b a))) dirs))
       (make-symbolic-link (directory-file-name b) (expand-file-name "link" top))
       (should (equal (xide-project-dir (expand-file-name "link" top)) (nth 1 dirs)))
       ;; the first one's folder is thrown away: the others keep theirs
       (delete-directory (car dirs) t)
       (clrhash xide--project-keys)
       (should (equal (xide-project-dir b) (nth 1 dirs)))
       ;; older versions put the agents of all of them into one folder
       (mapc (lambda (x) (ignore-errors (delete-directory x t))) dirs)
       (funcall forget)
       (cl-letf (((symbol-function 'xide--project-key) #'xide--plain-key))
         (dolist (x (list (cons "a1" a) (cons "b1" b) (cons "b2" b)))
           (let ((g (xide-agent-create :name (car x) :root (cdr x) :home (cdr x) :provider 'mockant)))
             (setf (xide-agent-messages g) (list (list :role 'user :text (car x))))
             (xide-agent-save g))))
       (should (equal (funcall names b) '("b1" "b2")))
       (should (equal (mapcar (lambda (g) (plist-get (car (xide-agent-messages g)) :text)) xide--agents) '("b2" "b1")))
       (should (equal (funcall names a) '("a1")))
       (should (equal (funcall names b) '("b1" "b2")))))))

(ert-deftest xide-test-key-is-saved ()
  "A key is there in the next session, also when it replaces another."
  (xide-test--with-env
   (let* ((dir (file-name-as-directory (make-temp-file "xide-auth" t)))
          (file (expand-file-name ".authinfo" dir)) warned
          (auth-sources (list file (expand-file-name ".netrc" dir)))
          (text (lambda () (with-temp-buffer (insert-file-contents file) (buffer-string))))
          (link (lambda (key) (xide--store-key 'mockoai key)))
          (next (lambda () (auth-source-forget-all-cached) (clrhash xide--key-cache)
                  (xide-provider-key 'mockoai))))
     (cl-letf (((symbol-function 'xide-fetch-models) #'ignore)
               ((symbol-function 'display-warning) (lambda (_type text &rest _) (push text warned))))
       ;; no file yet
       (funcall link "sk-first")
       (should (equal (funcall next) "sk-first"))
       ;; a new key takes the old one's place, and touches nothing else
       (write-region "\n# mine: 登录\nmachine other login me password p1\n" nil file t 'silent)
       (let ((before (funcall text)))
         (funcall link "sk-second")
         (should (equal (funcall next) "sk-second"))
         (should (equal (funcall text) (string-replace "sk-first" "sk-second" before))))
       (should-not warned)
       ;; an entry XIDE did not write is yours: it says that the key is not kept
       (write-region "machine 127.0.0.1\n  login xide\n  password sk-mine\n" nil file nil 'silent)
       (funcall link "sk-third")
       (should (string-match-p "linked until Emacs closes" (car warned)))
       (should (equal (xide-provider-key 'mockoai) "sk-third"))
       (should (equal (funcall next) "sk-mine"))
       ;; and so when there is nowhere to save it
       (setq warned nil)
       (let ((auth-sources nil)) (funcall link "sk-fourth"))
       (should warned)))))

;;;; Panels, files, frames

(defun xide-test--git (dir &rest args)
  "Run git ARGS in DIR as somebody."
  (let ((default-directory dir))
    (should (eql 0 (apply #'call-process "git" nil nil nil
                          "-c" "user.email=t@t" "-c" "user.name=t" args)))))

(defun xide-test--write (dir &rest files)
  "Write FILES, NAME and TEXT in turn, in DIR."
  (while files
    (let ((f (expand-file-name (pop files) dir)))
      (make-directory (file-name-directory f) t)
      (write-region (pop files) nil f nil 'silent))))

(defun xide-test--git-data (root)
  "What the git panel shows of ROOT, read anew."
  (remhash root xide-git--cache)
  (xide-git-refresh root)
  (should (xide-test--wait (lambda () (xide-git-data root))))
  (xide-render-panel 'git)
  (xide-git-data root))

(defun xide-test--on-item (prop value)
  "Put point on the first line of the current panel whose PROP is VALUE."
  (goto-char (point-min))
  (let ((m (text-property-search-forward prop value t)))
    (should m)
    (goto-char (prop-match-beginning m))))

(defun xide-test--shown-diff (command)
  "Files of the diff that COMMAND shows, as (PATH ADDED REMOVED HUNKS THERE).
THERE: whether RET on it would find the file."
  (let (shown)
    (cl-letf (((symbol-function 'xide-view-diff)
               (lambda (text _title root &rest _) (setq shown (cons root (xide-sbs-parse text))))))
      (funcall command)
      (should (xide-test--wait (lambda () shown))))
    (mapcar (lambda (f) (list (plist-get f :path) (plist-get f :added) (plist-get f :removed)
                              (length (plist-get f :hunks))
                              (file-exists-p (expand-file-name (plist-get f :path) (car shown)))))
            (cddr shown))))

(ert-deftest xide-test-panels-keep-your-place ()
  "Drawn anew, a panel has the cursor on the same file, not on the same line."
  (xide-test--with-env
   (xide-test--with-layout
    (let ((root (xide-agent-root a)))
      (dotimes (i 30) (xide-test--write root (format "f%02d.py" i) "x\n"))
      (xide-test--git-data root)
      (with-selected-window (xide--panel-window 'git)
        (xide-test--on-item 'xide-git-file "f20.py")
        (forward-char 3)
        (let ((line (line-number-at-pos)))
          (set-window-start nil (save-excursion (forward-line -4) (point)) t)
          (xide-test--write root "a.py" "x\n" "b.py" "x\n")
          (xide-test--git-data root)
          (should (equal (get-text-property (point) 'xide-git-file) "f20.py"))
          (should (= (line-number-at-pos) (+ line 2)))
          (should (= (current-column) 3))
          ;; and what you look at does not jump
          (should (= (line-number-at-pos (window-start)) (- (+ line 2) 4)))
          ;; its file is gone: the line it was on
          (delete-file (expand-file-name "f20.py" root))
          (xide-test--git-data root)
          (should (equal (get-text-property (point) 'xide-git-file) "f21.py"))
          (should (= (line-number-at-pos) (+ line 2)))))
      ;; a file shown twice: the cursor stays in its section
      (setf (xide-agent-focus a) "hello.py")
      (should (xide-test--wait (lambda () (gethash root xide-map--files))))
      (xide-toggle-panel 'map)
      (unless (xide--panel-window 'map) (xide-toggle-panel 'map))
      (xide-render-panel 'map)
      (with-selected-window (xide--panel-window 'map)
        (goto-char (point-max))
        (re-search-backward "─ hello\\.py")
        (xide-agent--touch a "f01.py" 'edit (list :purpose "one" :line 1 :added 1 :removed 0))
        (xide-agent--touch a "hello.py" 'edit (list :purpose "two" :line 1 :added 1 :removed 0))
        (xide-render-panel 'map)
        (should (string-match-p "─● hello\\.py" (thing-at-point 'line))))))))

(ert-deftest xide-test-map-files ()
  "The map lists a project's files while it is on screen, and anew for new ones."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (other (xide-dir (xide-test--repo)))
          (a (xide-agent-create :name "a" :root repo :provider 'mockant))
          (b (xide-agent-create :name "b" :root other :provider 'mockant))
          (run (symbol-function 'xide--run)) (listed 0) held
          (tree (lambda ()
                  (xide--flush)
                  (with-current-buffer (xide-panel-buffer 'map)
                    (goto-char (point-min))
                    (and (search-forward "TOPOLOGY" nil t) (search-forward "◈ " nil t)
                         (mapcar #'string-trim-right
                                 (split-string (buffer-substring-no-properties
                                                (line-beginning-position 2) (progn (search-forward "\n\n") (point)))
                                               "\n" t)))))))
     (xide-test--write repo "a.py" "x\n" "b/x.py" "x\n" "b/c/deep.py" "x\n" "b/c/more.py" "x\n" "中文/文件.py" "x\n"
                       "inner/its.py" "x\n")
     (xide-test--git (expand-file-name "inner" repo) "init" "-q")
     (cl-letf (((symbol-function 'xide--run)
                (lambda (command dir then &rest more)
                  (when (member "ls-files" command) (cl-incf listed))
                  (if (and held (member "ls-files" command)) (push then held)
                    (apply run command dir then more)))))
       ;; nobody looks: git is not asked
       (xide-panel-buffer 'map t)
       (xide-select-agent a)
       (xide--flush)
       (should (= listed 0))
       (switch-to-buffer (xide-panel-buffer 'map))
       (should (xide-test--wait (lambda () (funcall tree))))
       (should (equal (funcall tree)
                      '("  ├─▸ b/ 3" "  ├─▸ src/ 1" "  ├─▸ 中文/ 1" "  ├── a.py" "  ├── hello.py" "  └── inner")))
       (should (string-match-p "TOPOLOGY.*8 files" (buffer-string)))
       ;; a folder shows what is in it, and the folder there its own
       (dolist (dir '("b/" "b/c/" "中文/"))
         (goto-char (point-min))
         (goto-char (prop-match-beginning (text-property-search-forward 'xide-map-dir dir t)))
         (xide-map-toggle))
       (should (equal (funcall tree)
                      '("  ├─▾ b/ 3" "  │ ├─▾ c/ 2" "  │ │ ├── deep.py" "  │ │ └── more.py" "  │ └── x.py"
                        "  ├─▸ src/ 1" "  ├─▾ 中文/ 1" "  │ └── 文件.py"
                        "  ├── a.py" "  ├── hello.py" "  └── inner")))
       ;; one more while git lists them: it may have missed that
       (setq held (list #'ignore) listed 0)
       (xide-map-refresh)
       (xide-tool--write-file a '((path . "b/c/new.py") (content . "x\n")))
       (funcall (car held) "a.py\0b/c/deep.py\0" 0)
       (xide--flush)
       (should (= listed 2))
       (setq held nil)
       (remhash repo xide-map--loading)
       (xide-map-refresh)
       (should (xide-test--wait (lambda () (member "  │ │ └─● new.py ◂" (funcall tree)))))
       (xide-tool--write-file a '((path . "b/c/newer.py") (content . "x\n")))
       (should (xide-test--wait (lambda () (member "  │ │ └─● newer.py ◂" (funcall tree))))))
     ;; with the last agent there they are forgotten
     (should (xide-test--wait (lambda () (not (gethash repo xide-map--loading)))))
     (let ((c (xide-agent-create :name "c" :root repo :provider 'mockant)))
       (xide-select-agent b)
       (xide-agent-destroy a)
       (should (gethash repo xide-map--files))
       (xide-agent-destroy c)
       (should-not (gethash repo xide-map--files))))))

(ert-deftest xide-test-claude-new-files ()
  "A file that Claude Code makes has its mark, and the map lists it at once.
Where there is no git, nothing else tells of it."
  (xide-test--with-env
   (xide-test--with-claude
    (let* ((root (xide-dir (make-temp-file "xide-plain" t)))
           (a (xide-agent-create :name "cc" :root root :provider 'claude-code :model "opus" :mode 'auto))
           (map (lambda ()
                  (xide--flush)
                  (with-current-buffer (xide-panel-buffer 'map) (buffer-substring-no-properties (point-min) (point-max)))))
           (edit (lambda (file)
                   (let ((e (car (last (plist-get (gethash file (xide-agent-touched a)) :edits)))))
                     (list (plist-get e :new) (plist-get e :added) (plist-get e :removed))))))
      (xide-test--write root "old.txt" "1\n2\n")
      (xide-select-agent a)
      (switch-to-buffer (xide-panel-buffer 'map t))
      (should (xide-test--wait (lambda () (string-match-p "── old\\.txt" (funcall map)))))
      (xide-agent-send a "write:new.txt old.txt")
      (should (xide-test--wait (lambda () (eq (xide-agent-status a) 'done)) 10))
      (should (xide-test--wait (lambda () (string-match-p "─● new\\.txt" (funcall map)))))
      (should (string-match-p "▶ new\\.txt +NEW" (funcall map)))
      (should-not (string-match-p "old\\.txt +NEW" (funcall map)))
      (should (equal (list (funcall edit "new.txt") (funcall edit "old.txt")) '((t 1 0) (nil 1 2))))
      ;; an edit makes one, too
      (dolist (was '("" "2\n"))
        (xide-cc--track a `(:name "edit_file" :input ((old_string . ,was) (new_string . "1\n"))
                            :cc-input ((file_path . ,(expand-file-name "old.txt" root))))
                        `((oldString . ,was) (originalFile . ,was)))
        (should (equal (funcall edit "old.txt") (if (equal was "") '(t 1 0) '(nil 1 1)))))))))

(ert-deftest xide-test-git-file-names ()
  "Files of any name are shown, opened and staged, however git is configured."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (names '("b/plain.txt" "my file.txt" "say \"hi\".txt" "中文.py")))
     (setq xide--active-agent (xide-agent-create :name "n" :root repo :provider 'mockant))
     (dolist (n names) (xide-test--write repo n "one\ntwo\n"))
     (xide-test--git repo "add" ".")
     (xide-test--git repo "commit" "-qm" "names")
     (dolist (n names) (xide-test--write repo n "one\n2\n"))
     (xide-test--git repo "mv" "hello.py" "hallo du.py")
     (dolist (config '(nil ("diff.mnemonicPrefix" . "true") ("diff.noprefix" . "true")
                           ("diff.external" . "echo") ("color.ui" . "always")))
       (when config (xide-test--git repo "config" (car config) (cdr config)))
       (let ((files (plist-get (xide-test--git-data repo) :files)))
         (should (equal (mapcar (lambda (f) (cons (plist-get f :path) (plist-get f :num)))
                                (sort files (lambda (a b) (string< (plist-get a :path) (plist-get b :path)))))
                        (sort (cons '("hallo du.py" "0" . "0") (mapcar (lambda (n) (cons n '("1" . "1"))) names))
                              (lambda (a b) (string< (car a) (car b))))))
         (with-current-buffer (xide-panel-buffer 'git)
           (dolist (n names)
             (xide-test--on-item 'xide-git-file n)
             (should (equal (xide-test--shown-diff #'xide-git-visit) (list (list n 1 1 1 t))))))
         (should (equal (sort (mapcar #'car (xide-test--shown-diff #'xide-review)) #'string<)
                        (sort (cons "hallo du.py" (copy-sequence names)) #'string<))))
       (when config (xide-test--git repo "config" "--unset" (car config))))
     ;; the map's tree and an agent's architecture run get them as they are
     (should (member "中文.py" (xide-arch--files repo)))
     (should (member "say \"hi\".txt" (xide-arch--files repo)))
     (with-current-buffer (xide-panel-buffer 'git)
       (xide-test--on-item 'xide-git-file "中文.py")
       (xide-git-stage))
     (should (xide-test--wait
              (lambda () (string-match-p "^M  中文.py" (or (xide--git repo "status" "--porcelain") ""))))))))

(ert-deftest xide-test-git-in-a-subfolder ()
  "A project may be a folder inside a bigger repository."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (root (concat repo "packages/app/")))
     (xide-test--write repo "packages/app/src/x.py" "1\n" "shared/y.py" "1\n")
     (xide-test--git repo "add" ".")
     (xide-test--git repo "commit" "-qm" "mono")
     (xide-test--write repo "packages/app/src/x.py" "2\n" "shared/y.py" "2\n" "packages/app/new.py" "1\n")
     (setq xide--active-agent (xide-agent-create :name "s" :root root :provider 'mockant))
     (should (equal (mapcar (lambda (f) (list (plist-get f :path) (car (plist-get f :num))))
                            (plist-get (xide-test--git-data root) :files))
                    '(("src/x.py" "1") ("../../shared/y.py" "1") ("new.py" nil))))
     (with-current-buffer (xide-panel-buffer 'git)
       (xide-test--on-item 'xide-git-file "src/x.py")
       (should (equal (xide-test--shown-diff #'xide-git-visit) '(("packages/app/src/x.py" 1 1 1 t))))
       (let (opened)
         (cl-letf (((symbol-function 'xide-view-file) (lambda (f &rest _) (setq opened f))))
           (xide-git-open-file))
         (should (equal opened (concat root "src/x.py"))))
       (xide-git-stage)
       (should (xide-test--wait
                (lambda () (string-match-p "^M  packages/app/src/x.py"
                                           (or (xide--git repo "status" "--porcelain") "")))))))))

(ert-deftest xide-test-git-asks-without-a-lock ()
  "XIDE looks at the files of an agent at work without git's lock.
With it, the agent's own `git add' or commit fails if it comes then."
  (let* ((repo (xide-test--repo)) (index (expand-file-name ".git/index" repo))
         (bytes (lambda () (with-temp-buffer (insert-file-contents-literally index) (buffer-string))))
         (before (funcall bytes)))
    (set-file-times (expand-file-name "hello.py" repo) '(20000 0))
    (should (equal (xide--git repo "status" "--porcelain") ""))
    (should (equal (funcall bytes) before))
    ;; as git does by itself
    (xide-test--git repo "status" "--porcelain")
    (should-not (equal (funcall bytes) before))))

(ert-deftest xide-test-git-panel-corners ()
  "A merge shows what it brought in, a deleted file says so, git's errors are no files."
  (xide-test--with-env
   (let ((repo (xide-dir (xide-test--repo))))
     (xide-test--git repo "checkout" "-qb" "feat")
     (xide-test--write repo "hello.py" "feat\n" "src/feat.py" "1\n")
     (xide-test--git repo "add" ".")
     (xide-test--git repo "commit" "-qm" "feat")
     (xide-test--git repo "checkout" "-q" "-")
     (xide-test--write repo "hello.py" "main\n")
     (xide-test--git repo "commit" "-qam" "main")
     (let ((default-directory repo))
       ;; 1: conflicts
       (should (eq 1 (call-process "git" nil nil nil "-c" "user.email=t@t" "-c" "user.name=t" "merge" "-q" "feat"))))
     (xide-test--write repo "hello.py" "both\n")
     (xide-test--git repo "add" ".")
     (xide-test--git repo "commit" "-qm" "merged")
     (setq xide--active-agent (xide-agent-create :name "m" :root repo :provider 'mockant))
     (delete-file (expand-file-name "src/util.js" repo))
     (let ((merge (xide--git repo "rev-parse" "--short" "HEAD")))
       (xide-test--git-data repo)
       (with-current-buffer (xide-panel-buffer 'git)
         (xide-test--on-item 'xide-git-commit merge)
         (should (equal (xide-test--shown-diff #'xide-git-visit)
                        '(("hello.py" 1 1 1 t) ("src/feat.py" 1 0 1 t))))
         (xide-test--on-item 'xide-git-file "src/util.js")
         (should-error (xide-git-open-file) :type 'user-error)
         (goto-char (point-min))
         (should (re-search-forward "DELTA.* 1 file  \\+0 −" nil t))))
     (should (equal (xide-count 0 "item") "0 items"))
     (write-region "[core]\n\tbare = perhaps\n" nil (expand-file-name ".git/config" repo) nil 'silent)
     (should-not (plist-get (xide-test--git-data repo) :files))
     (with-current-buffer (xide-panel-buffer 'git)
       (should (string-match-p "git: fatal: " (buffer-string)))))))

(ert-deftest xide-test-same-directory ()
  "A directory is the same one by another name, also while a program makes files in it."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (let* ((dir (xide-dir (make-temp-file "xide-dir" t))) (link (concat (directory-file-name dir) "-link"))
          (default-directory dir)
          (busy (start-process "busy" nil "sh" "-c" "while [ -d . ]; do : > made; rm made; done")))
     (make-symbolic-link dir link)
     (unwind-protect
         ;; (names that no link explains, as on a disk where case does not count)
         (cl-letf (((symbol-function 'xide-dir) #'file-name-as-directory))
           (should (xide-test--wait (lambda () (file-exists-p (expand-file-name "made" dir)))))
           (dotimes (_ 1000) (should (xide--same-dir-p dir link)))
           (should-not (xide--same-dir-p dir temporary-file-directory))
           (should-not (xide--same-dir-p (concat dir "gone/") (concat link "/gone-too/")))
           (should-not (xide--same-dir-p (concat dir "gone/") dir)))
       (delete-process busy)
       (delete-file link)))))

(ert-deftest xide-test-file-in-directory ()
  "What is in a project is known, also while a program makes files in it."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-env
   (let* ((dir (xide-dir (make-temp-file "xide-dir" t))) (beside (concat (directory-file-name dir) "-beside"))
          (at (lambda (name) (expand-file-name name dir))) (default-directory dir)
          (busy (start-process "busy" nil "sh" "-c" "while [ -d . ]; do : > made; rm made; done"))
          (a (xide-agent-create :name "a" :root dir :provider 'mockant :mode 'auto))
          (why (lambda (path) (cdr (xide-agent--guard a (list :name "write_file" :cc-request t :input `((path . ,path))))))))
     (unwind-protect
         (progn
           (make-directory beside)
           (make-symbolic-link beside (funcall at "out"))
           (make-symbolic-link (funcall at "src") (funcall at "in"))
           (make-symbolic-link (expand-file-name "nothing" beside) (funcall at "dangling"))
           (should (xide-test--wait (lambda () (file-exists-p (funcall at "made")))))
           (dotimes (_ 1000)
             (should-not (funcall why "src/a.py")))
           (should-not (funcall why "in/new/a.py"))
           (should-not (funcall why "..a"))
           (dolist (path (list "../a.py" "src/../../a.py" "out/a.py" "dangling" beside (concat beside "/a.py") "/" "~/a.py"))
             (should (equal (funcall why path) "outside the project")))
           (should (xide--in-dir-p dir dir))
           (should (xide--in-dir-p (directory-file-name dir) dir))
           (should-not (xide--in-dir-p (funcall at "gone/a.py") (funcall at "gone"))))
       (delete-process busy)))))

(ert-deftest xide-test-paths-cut-in-front ()
  "A path too long for its place loses its first directories, not the file's name."
  (let ((path "src/checkout/form.tsx"))
    (should (eq (xide-truncate-path path 21) path))
    (should (equal (xide-truncate-path path 20) "…/checkout/form.tsx"))
    (should (equal (xide-truncate-path path 18) "…/form.tsx"))
    (should (equal (xide-truncate-path path 10) "…/form.tsx"))
    (should (equal (xide-truncate-path path 9) "form.tsx"))
    (should (equal (xide-truncate-path path 6) "form.…")))
  (should (equal (xide-truncate-path "数据处理/模块.py" 16) "数据处理/模块.py"))
  (should (equal (xide-truncate-path "数据处理/模块.py" 15) "…/模块.py"))
  (should (equal (xide-truncate-path "数据处理/模块.py" 6) "模块.…"))
  ;; a new directory, as git lists it
  (should (equal (xide-truncate-path "src/vendor/left/" 14) "…/vendor/left/"))
  (should (equal (xide-truncate-path "src/vendor/left/" 7) "…/left/"))
  (should (equal (xide-truncate-path "src/vendor/left/" 5) "left/")))

(ert-deftest xide-test-panels-with-long-names ()
  "The Git panel and the map say which file it is, however narrow they are."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (cols 34) (file "src/checkout/PaymentSelector.tsx")
          (a (xide-agent-create :name "web" :root repo :home repo :provider 'mockant))
          (rows (lambda (panel)
                  (xide-render-panel panel)
                  (with-current-buffer (xide-panel-buffer panel)
                    (let ((rows (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t)))
                      (dolist (row rows) (should (<= (string-width row) (xide-ui-width))))
                      rows))))
          (row (lambda (panel text) (seq-find (lambda (r) (string-search text r)) (funcall rows panel)))))
     (xide-test--git repo "checkout" "-qb" "feature/login-form-with-two-factors")
     (xide-test--write repo file "a\nb\n" "数据处理和清洗的工具模块/模块.py" "1\n" "hello.py" "1\n")
     (xide-test--git repo "add" ".") (xide-test--git repo "commit" "-qm" "Ask for the card only when the order is complete")
     (xide-test--git repo "tag" "v2")
     (xide-test--git repo "branch" "release/2027-with-the-new-checkout")
     (xide-test--write repo file "a\nc\nd\n" "数据处理和清洗的工具模块/模块.py" "2\n" "hello.py" "2\n" "src/checkout/theme_blue.css" "1\n")
     (setq xide--active-agent a)
     (setf (xide-agent-focus a) file
           (xide-agent-features a) `(("ask for the card only when the order is complete" ,file "hello.py")))
     (puthash file '(:edits ((:line 1 :symbols ("Selector")))) (xide-agent-touched a))
     (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
       (xide-test--git-data repo)
       (should (xide-test--wait (lambda () (funcall row 'map "├─"))))
       (dolist (xide-style '(cockpit classic))
         (dolist (c (number-sequence 31 70))
           (setq cols c) (funcall rows 'git) (funcall rows 'map)))
       (setq xide-style 'cockpit cols 34)
       (should (equal (funcall row 'git "BRANCH") " BRANCH : feature/login-form-wit…"))
       (should (equal (funcall row 'git "DELTA") " DELTA  : +4 -3  (4 files)  ▮▮▮▮▮"))
       (should (equal (funcall row 'git "◂ai") "  M PaymentSelector.t… ◂ai +2 -1"))
       (should (equal (funcall row 'git "模块") "  M …/模块.py +1 -1"))
       (should (equal (funcall row 'git "theme") "  ? src/checkout/theme_blue.css"))
       (should (equal (funcall row 'map "LOCK") " ◎ LOCK  …/PaymentSelector.tsx"))
       (should (equal (funcall row 'map "◆") " ◆ ask for the card onl…  2 files"))
       (should (equal (funcall row 'map "┣") "  ┣━▶ PaymentSelector.tsx +2 −1"))
       (should (equal (funcall row 'map "├─●") "  │ │ ├─● PaymentSelector.tsx ◂"))
       (setq cols 31)
       (should (equal (funcall row 'git "DELTA") " DELTA  : +4 -3  (4 files)"))
       (should (equal (funcall row 'map "├─●") "  │ │ ├─● PaymentSelector.t… ◂"))
       (should (equal (funcall row 'map "数据") "  ├─▸ 数据处理和清洗的工具…/ 1"))
       ;; with more room: the path, then how it changed in words
       (setq cols 52)
       (should (equal (funcall row 'git "BRANCH") " BRANCH : feature/login-form-with-two-factors"))
       (should (equal (funcall row 'git "◂ai") "  M src/checkout/PaymentSelector.tsx ◂ai +2 -1"))
       (should (equal (funcall row 'map "LOCK") " ◎ LOCK  …/PaymentSelector.tsx › ƒ Selector"))
       (should (equal (funcall row 'map "├─●") "  │ │ ├─● PaymentSelector.tsx ƒ Selector ◂"))
       (setq cols 59)
       (should (equal (funcall row 'git "BRANCH") " BRANCH : feature/login-form-with-two-factors (local)"))
       (should (equal (funcall row 'git "◂ai") "  • src/checkout/PaymentSelector.tsx ◂ai +2 -1 [modified]"))
       (should (equal (funcall row 'git "theme") "  • src/checkout/theme_blue.css        [new]"))
       (setq xide-style 'classic)
       (should (equal (funcall row 'git "◂ai") "  M src/checkout/PaymentSelector.tsx ◂ai +2 −1 ▮▮▮▯▯▯▯▯"))
       (should (equal (funcall row 'git "theme") "  ? src/checkout/theme_blue.css        new"))
       (setq cols 34)
       (should (equal (funcall row 'git "⎇") "  ⎇ feature/login-form-with-tw… "))
       (should (equal (funcall row 'git "▶") "  │  ▶feature/login-form-with-… "))
       ;; (what there is no room for beside it, below it)
       (should (equal (funcall row 'git "v2") "  │  tag: v2 "))
       (should (equal (funcall row 'git "release/") "  │  release/2027-with-the-new… "))
       (setq cols 56)
       (should (equal (funcall row 'git "▶") "  │  ▶feature/login-form-with-two-factors   tag: v2 "))
       (setq cols 34)
       (should (equal (funcall row 'git "◂ai") "  M PaymentSelector.t… ◂ai +2 −1"))
       (should (string-match-p "\\`  ◉ [0-9a-f]\\{7\\} Ask for the ca… +[0-9]+s\\'" (funcall row 'git "Ask for")))
       ;; what a branch is ahead and behind stays too
       (let ((data '(:branch "feature/login-form-with-two-factors...origin/login [ahead 12, behind 3]")))
         (with-temp-buffer
           (xide-git--cockpit-render a repo data)
           (should (string-search "\n BRANCH : feature/login…  ↑12  ↓3\n" (buffer-string)))))))))

(ert-deftest xide-test-map-sees-new-files ()
  "Files that a command made or removed show in the map without asking."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo)))
          (listed (lambda () (xide-render-panel 'map)
                    (with-current-buffer (xide-panel-buffer 'map)
                      (seq-filter (lambda (f) (string-search f (buffer-string)))
                                  '("hello.py" "made.py"))))))
     (setq xide--active-agent (xide-agent-create :name "m" :root repo :provider 'mockant))
     (xide-test--git-data repo)
     (should (xide-test--wait (lambda () (equal (funcall listed) '("hello.py")))))
     (xide-test--write repo "made.py" "1\n")
     (xide-test--git-data repo)
     (should (xide-test--wait (lambda () (equal (funcall listed) '("hello.py" "made.py")))))
     (xide-test--git repo "checkout" "-q" "--detach")
     (xide-test--git repo "rm" "-q" "hello.py")
     (xide-test--git-data repo)
     (should (xide-test--wait (lambda () (equal (funcall listed) '("made.py")))))
     ;; another branch, at the same commit
     (xide-test--git repo "checkout" "-q" "-B" "other")
     (write-region "/made.py\n" nil (expand-file-name ".git/info/exclude" repo) nil 'silent)
     (xide-test--git-data repo)
     (should (xide-test--wait (lambda () (null (funcall listed)))))
     ;; what a program complained of is no file
     (should (equal (xide--files-listed repo "find: './x': Permission denied\n./a b.py\0./c.py\0find: './y'\n")
                    '("a b.py" "c.py")))
     ;; what dir prints on Windows, outside git
     (should (equal (xide--files-listed "c:/work/app/" "C:\\work\\app\\a.py\r\nC:\\work\\app\\src\\b c.py\r\n")
                    '("a.py" "src/b c.py"))))))

(ert-deftest xide-test-client-frame-is-yours ()
  "A frame that emacsclient opens begins with a buffer of yours.
An input box there got its chat, which then took half of that frame."
  (xide-test--with-env
   (let ((in (xide-chat-input-buffer (xide-agent-create :name "a" :root default-directory)))
         (shown (lambda () (xide--yours-in-client-frame #'current-buffer))))
     (with-current-buffer in
       (should-not (xide--own-buffer-p (funcall shown)))
       (should (eq (current-buffer) in)))
     (with-temp-buffer (should (eq (funcall shown) (current-buffer))))
     (dolist (f '(server-create-tty-frame server-create-window-system-frame))
       (should (advice-member-p #'xide--yours-in-client-frame f))))))

(ert-deftest xide-test-chat-has-its-folder ()
  "\\[find-file] in a chat begins in the project of its agent, as in the input box."
  (xide-test--with-env
   (let* ((root (file-name-as-directory (make-temp-file "xide" t)))
          (a (xide-agent-create :name "a" :root root)))
     (dolist (b (list (xide-chat-buffer a) (xide-chat-input-buffer a)))
       (should (equal (buffer-local-value 'default-directory b) root))))))

(ert-deftest xide-test-classic-box-and-other-frames ()
  "In the classic style the input box stays with its chat, in side windows.
It went to the frame that you were in.  And another tab, chosen from the
box in a copy of the frame, lost all its windows in Emacs 31."
  (xide-test--with-env
   (xide-test--with-terminal
    (let ((chat (xide-chat-buffer (xide-agent-create :name "a" :root default-directory))) (second (make-frame)))
      (unwind-protect
          (let (w d)
            (select-frame second)
            (setq w (display-buffer-in-side-window chat '((side . right) (slot . 1))))
            (select-frame frame)
            (setq d (xide-chat-dock w))
            (should (eq (window-frame d) second))
            (should (eq (window-next-sibling w) d))
            (should (equal (length (window-list frame 'no-mini)) 1)))
        (select-frame frame)
        (delete-frame second)))
    (xide-test--with-layout
     (let* ((shown (lambda () (sort (mapcar (lambda (w) (buffer-name (window-buffer w))) (window-list nil 'no-mini))
                                    #'string<)))
            (before (funcall shown)) (state (window-state-get (frame-root-window) 'writable)))
       (select-window (xide-chat-dock-window (xide--panel-window 'chat)))
       (window-state-put state nil 'safe)
       (run-hook-with-args 'window-buffer-change-functions frame)
       (should (equal (funcall shown) before)))))))

(ert-deftest xide-test-terminals-stay-apart ()
  "Each folder has its terminal, wherever its shell goes."
  (xide-test--with-env
   (let* ((top (xide-dir (make-temp-file "xide-term" t))) (xide-terminal-backend 'term)
          (one (concat top "one/app/")) (two (concat top "two/app/")) bufs)
     (dolist (d (list one two)) (make-directory (concat d "src") t))
     (unwind-protect
         (let ((b1 (xide-terminal--buffer one)))
           (push b1 bufs)
           ;; a folder of the same name: another terminal, and the first one's shell lives on
           (push (xide-terminal--buffer two) bufs)
           (should-not (eq (car bufs) b1))
           (should (xide-terminal--live-p b1))
           ;; the shell went elsewhere: it still is the one of that folder
           (with-current-buffer b1 (setq default-directory (concat one "src/")))
           (should (eq (xide-terminal--buffer one) b1))
           ;; it ended: a new one
           (delete-process (get-buffer-process b1))
           (push (xide-terminal--buffer one) bufs)
           (should (xide-terminal--live-p (car bufs)))
           (should-error (xide-terminal--buffer (concat top "three/")) :type 'user-error))
       (let ((kill-buffer-query-functions nil))
         (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b))) bufs))))))

(ert-deftest xide-test-folder-is-gone ()
  "An agent whose worktree was deleted, or one broken project, stops nothing."
  (xide-test--with-env
   (let* ((shop (xide-dir (xide-test--repo))) (blog (xide-dir (xide-test--repo)))
          (gone (concat (directory-file-name shop) "-gone/")) (inhibit-message t)
          (save (lambda (root home)
                  (let ((g (xide-agent-create :name "g" :root root :home home :provider 'mockant)))
                    (setf (xide-agent-messages g) (list (list :role 'user :text "hi")))
                    (xide-agent-save g)
                    g))))
     (make-directory gone)
     (let ((g (funcall save gone shop)))
       (funcall save blog blog)
       (xide-write-sexp (xide--state-file shop) (list :active (xide-agent-id g))))
     (xide-write-sexp (xide--session-file) (list :projects (list shop "/ssh:nowhere.invalid:/x/" blog)))
     (delete-directory gone t)
     (let ((next (lambda () (setq xide--agents nil xide--active-agent nil xide-projects nil xide-project nil)
                   (xide--restore-session))))
       (should (funcall next))
       (should (equal xide-projects (list shop blog)))
       (xide-select-agent (seq-find (lambda (a) (equal (xide-agent-root a) gone)) xide--agents))
       (dolist (p '(git map))
         (xide-render-panel p)
         (with-current-buffer (xide-panel-buffer p)
           (should (string-match-p "this folder is gone" (buffer-string)))
           (should-not (string-match-p "render error" (buffer-string)))))
       ;; one project fails to open: the others are there
       (let ((orig (symbol-function 'xide-agent-load-all)) (debug-on-error nil))
         (cl-letf (((symbol-function 'xide-agent-load-all)
                    (lambda (root) (if (equal root shop) (error "Broken") (funcall orig root)))))
           (should (funcall next))
           (should (equal xide-projects (list blog)))))))
   ;; a remote folder: agents would run here, not there
   (should-error (xide--open-project "/ssh:nowhere.invalid:/x/") :type 'user-error)))

(ert-deftest xide-test-new-agent-can-be-cancelled ()
  "`C-g' at a question leaves no worktree; without a commit there is none to make."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (inhibit-message t) (xide-default-provider 'mockant)
          (xide-worktree-directory (make-temp-file "xide-wt" t)) (quits t) asked
          (new (lambda () (setq asked nil)
                 (cl-letf (((symbol-function 'completing-read)
                            (lambda (prompt _c &rest args) (push prompt asked) (nth 4 args)))
                           ((symbol-function 'read-string)
                            (lambda (prompt default &rest _) (push prompt asked)
                              (if (and quits (string-match-p "Agent name" prompt)) (signal 'quit nil)
                                (or default ""))))
                           ((symbol-function 'xide--read-model) (lambda (_p m) m))
                           ((symbol-function 'xide--read-effort) (lambda (e &rest _) e))
                           ((symbol-function 'xide--read-mode) (lambda (m &rest _) m))
                           ((symbol-function 'xide) #'ignore) ((symbol-function 'xide-focus-chat) #'ignore)
                           ((symbol-function 'called-interactively-p) (lambda (&rest _) t)))
                   (condition-case nil (progn (xide-new-agent) 'done) (quit 'quit))))))
     (xide-test--git repo "checkout" "-q" "--detach")
     (xide--open-project repo)
     (should (eq (funcall new) 'quit))
     (should-not (directory-files xide-worktree-directory nil "xide"))
     (should (= (length (xide--git-lines repo "worktree" "list")) 1))
     (setq quits nil)
     (should (eq (funcall new) 'done))
     (should (= (length (xide--git-lines repo "worktree" "list")) 2))
     (should (file-directory-p (xide-agent-worktree (car xide--agents))))
     ;; a repository without a commit: work there, there is nothing to branch off
     (let ((fresh (xide-dir (make-temp-file "xide-fresh" t))))
       (xide-test--git fresh "init" "-q" "-b" "trunk")
       (xide--open-project fresh)
       (should (eq (funcall new) 'done))
       (should-not (seq-some (lambda (p) (string-match-p "Branch" p)) asked))
       (should (equal (list (xide-agent-root (car xide--agents)) (xide-agent-branch (car xide--agents)))
                      (list fresh "trunk")))))))

(ert-deftest xide-test-cards-name-the-branch ()
  "The branch on a card is the one checked out now."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (wt (concat (directory-file-name repo) "-wt/"))
          (a (xide-agent-create :name "b" :root repo :provider 'mockant)))
     (xide-test--git repo "worktree" "add" "-q" wt "-b" "side")
     (let ((w (xide-agent-create :name "w" :root wt :provider 'mockant))
           (sh '(:name "run_shell" :input ((command . "git checkout")))))
       (should (equal (cdr (xide-agent-place w)) "side"))
       (should (cdr (xide-agent-place a)))
       (xide-test--git repo "checkout" "-qb" "fix/login")
       (xide-agent--emit a 'tool-result sh "" nil)
       (should (equal (cdr (xide-agent-place a)) "fix/login"))
       (xide-test--git wt "checkout" "-qb" "other")
       (xide-agent--emit w 'user "go on")
       (should (equal (cdr (xide-agent-place w)) "other"))
       (xide-test--git wt "checkout" "-q" "--detach")
       (xide-agent--emit w 'tool-result sh "" nil)
       (should (equal (cdr (xide-agent-place w)) "HEAD"))
       (should (equal (cdr (xide-agent-place a)) "fix/login"))))))

(ert-deftest xide-test-choose-an-agent ()
  "Agents of one name can be told apart, and RET alone goes to the next."
  (xide-test--with-env
   (let* ((repo (xide-test--repo)) (inhibit-message t) names (pick #'car)
          (new (lambda (name) (xide-agent-create :name name :root repo :home repo :provider 'mockant)))
          (one (funcall new "login")) (two (funcall new "login")) (three (funcall new "other")))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p cands &rest args)
                  (setq names (all-completions "" cands))
                  (should (equal (nth 4 args) (car names)))
                  (funcall pick names))))
       (setq xide--active-agent two)
       (should (equal xide--agents (list three two one)))
       (xide-switch-agent)
       (should (eq (xide-active-agent) one))
       ;; the name alone means neither of the two
       (should (equal names '("login<1>" "other" "login<2>")))
       (xide-switch-agent)
       (should (eq (xide-active-agent) three))
       ;; each line is its own agent
       (dolist (i '(0 1 2))
         (setq xide--active-agent three pick (lambda (names) (nth i names)))
         (xide-switch-agent)
         (should (eq (xide-active-agent) (nth i (list two one three)))))
       ;; sending code still offers the focused one first
       (setq pick #'car)
       (should (eq (xide--read-agent "Send") three))))))

(ert-deftest xide-test-choose-by-name ()
  "Any part of a name chooses an agent, and so on: all else is only shown.
Its columns were in what you complete: no name you typed was found, and
one character too many after them froze Emacs, for a minute or for good."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (inhibit-message t) (minibuffer-message-timeout 0) got tables
          (new (lambda (name) (xide-agent-create :name name :root repo :home repo :provider 'mockant)))
          (agents (mapcar new '("fix" "fix-login" "Docs")))
          (type (lambda (keys)
                  (setq got nil)
                  (let ((overriding-terminal-local-map (make-sparse-keymap)))
                    (define-key overriding-terminal-local-map [f9]
                      (lambda () (interactive) (setq got (xide--read-agent "Agent"))))
                    (ignore-errors (execute-kbd-macro (vconcat [f9] (kbd keys))))
                    (and got (xide-agent-name got))))))
     (xide--open-project repo)
     (setq xide--active-agent (car agents))
     (xide-test--git repo "branch" "feature/login-page")
     (should (equal (mapcar type '("RET" "fix RET" "login RET" "docs RET" "fix-l TAB RET" "M-n x RET" "fix-loginx RET"))
                    '("fix" "fix" "fix-login" "Docs" "fix-login" nil nil)))
     (setf (xide-agent-status (nth 1 agents)) 'waiting)
     (let ((completing-read-function
            (lambda (prompt table _pred _must _init _hist def &rest _)
              ;; you are told what RET takes
              (should (string-suffix-p (format " (default %s): " def) prompt))
              ;; one below the other, in the order they are given
              (should (eq completions-format 'one-column))
              (dolist (sort '(display-sort-function cycle-sort-function))
                (should (eq (completion-metadata-get (completion-metadata "" table nil) sort) #'identity)))
              (push table tables)
              def)))
       (should (eq (xide--read-agent "Agent") (car agents)))
       (should (equal (mapcar #'car (xide-test--lines (car tables)))
                      (list (concat "○ fix         IDLE     " (abbreviate-file-name repo))
                            (concat "○ Docs        IDLE     " (abbreviate-file-name repo))
                            (concat "◉ fix-login   WAITING  " (abbreviate-file-name repo)))))
       (should (equal (xide--read-open-project "Close") repo))
       (cl-letf (((symbol-function 'project-known-project-roots) #'ignore)
                 ((symbol-function 'project-current) #'ignore))
         (should (file-equal-p (xide--read-project) repo)))
       (should (equal (nth 1 (xide--read-branch repo)) (xide-git--branch repo)))
       (should (assq (xide--read-role "Role") (xide-subagent--stage-roles)))
       (should (eq (xide-read-provider) (caar xide-providers)))
       (should (= (length tables) 6))
       (dolist (table tables)
         (dolist (name (all-completions "" table))
           (should-not (string-match-p "  " name))
           (should-not (completion-try-completion (concat name "?!") table nil (+ 2 (length name))))))))))

(ert-deftest xide-test-lock-of-the-dead ()
  "After a crash the number in the lock may be another program's."
  (xide-test--with-env
   (let* ((repo (xide-dir (xide-test--repo))) (inhibit-message t)
          (p (start-process "other" nil "sleep" "20")))
     (unwind-protect
         (progn
           (xide--open-project repo)
           (let ((lock (xide-read-sexp (xide--lock-file repo))))
             (should (equal (plist-get lock :pid) (emacs-pid)))
             (should-not (xide--lock-owner repo))
             (xide-write-sexp (xide--lock-file repo) (plist-put lock :pid (process-id p)))
             (should-not (xide--lock-owner repo))
             ;; the same program: it may be an XIDE
             (xide-write-sexp (xide--lock-file repo)
                              (plist-put lock :comm (alist-get 'comm (process-attributes (process-id p)))))
             (should (equal (xide--lock-owner repo) (process-id p)))))
       (delete-process p)))))

;;;; Missions, step by step

(defmacro xide-test--with-missions (&rest body)
  "BODY in a repository as of `xide-test--with-lead-repo', where no model runs.
What the agents are sent is in SENT, newest first, as (AGENT . TEXT);
they are at work then until `xide-test--turn' ends their turn.  Their
worktrees are there at once."
  `(xide-test--with-env
    (xide-test--with-lead-repo
     (let ((xide-notify-function nil) (xide-default-provider 'claude-code) (xide-mission-checks nil)
           (inhibit-message t) (make (symbol-function 'xide--worktree-make)) sent)
       (cl-letf (((symbol-function 'xide--worktree-make)
                  (lambda (&rest args) (let ((dir (apply make args))) (should-not (xide--made-now dir)) dir)))
                 ((symbol-function 'xide-agent-send)
                  (lambda (a text &optional _later)
                    (push (cons a text) sent)
                    (setf (xide-agent-messages a) (append (xide-agent-messages a) (list (list :role 'user :text text)))
                          ;; the CLI has read it
                          (xide-agent-session a) (or (xide-agent-session a) (concat "session-" (xide-agent-name a)))
                          (xide-agent-status a) 'working))))
         ,@body)))))

(defun xide-test--mission (home name &rest items)
  "Mission NAME in HOME, ready to build ITEMS, each (ID BRANCH DEPS)."
  (let ((file (make-temp-file "xide-plan")))
    (with-temp-file file
      (insert "goal:\n  All of it\n\n"
              (mapconcat (lambda (it) (format "## %s\ntitle: Item %s\nbranch: %s\ndeps: %s\ntask:\n  do it\n\n"
                                              (car it) (car it) (nth 1 it) (or (nth 2 it) "")))
                         items "")))
    (xide-mission-import-plan file name nil home)))

(ert-deftest xide-test-fleet-says-what-waits ()
  "What you allow with `y' on the fleet stands there, at any width, with the keys;
also for a subagent and for the worker of a mission's item."
  (xide-test--with-missions
   (let* ((case-fold-search nil) told (xide-notify-function (lambda (_a text) (push text told)))
          (call (lambda (name &rest input) (list :id "1" :name name :input input)))
          (sh (lambda (command) (funcall call "run_shell" (cons 'command command))))
          (waits (lambda (a c) (setf (xide-agent-queue a) (list c) (xide-agent-status a) 'waiting) a))
          (new (lambda (name &rest more)
                 (apply #'xide-agent-create :name name :root repo :home repo :provider 'mockant :mode 'edit more)))
          (a (funcall new "release"))
          (shown (lambda (card a cols)
                   (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
                     (with-temp-buffer
                       (funcall card a nil)
                       (buffer-string)))))
          ;; its text in one line, without the card's borders
          (flat (lambda (s) (xide-agent-flat (replace-regexp-in-string "[│┃]" " " (substring-no-properties s)))))
          ;; the rows on which AGENT is the one that `y' answers
          (rows (lambda (s agent)
                  (let ((i 0) all)
                    (while (< i (length s))
                      (let ((next (next-single-property-change i 'xide-sub s (length s))))
                        (when (eq (get-text-property i 'xide-sub s) agent) (push (substring s i next) all))
                        (setq i next)))
                    (funcall flat (string-join (nreverse all) " "))))))
     ;; on a card, in both styles
     (funcall waits a (funcall sh "npm run build"))
     (dolist (cols '(34 38 46 60 100))
       (should (string-match-p "⚠ Run npm run build y allow N deny" (funcall flat (funcall shown #'xide-list--cockpit-card a cols))))
       (should (string-match-p "▲ Run npm run build y */ *N" (funcall flat (funcall shown #'xide-list--card a cols)))))
     ;; the keys are beside a short text, if there is room, else below it
     (should (string-match-p "Run npm run build .*allow" (funcall shown #'xide-list--cockpit-card a 60)))
     (should-not (string-match-p "Run npm run build .*allow" (funcall shown #'xide-list--cockpit-card a 38)))
     ;; a file, a tool of an MCP server, a command of several lines
     (pcase-dolist (`(,c . ,text) `((,(funcall call "edit_file" '(path . "src/login/form.tsx")) . "Edit src/login/form.tsx")
                                    (,(funcall call "mcp__github__create_issue" '(title . "手机")) . "mcp__github__create_issue 手机")
                                    (,(funcall sh "cd web\n\n  npm\trun build\n") . "Run cd web npm run build")
                                    (,(funcall call "run_shell") . "Run")))
       (funcall waits a c)
       (should (string-match-p (concat "⚠ " (regexp-quote text) " y allow N deny")
                               (funcall flat (funcall shown #'xide-list--cockpit-card a 46)))))
     (should (string-match-p "⚠ Run cd web *│?\n.* npm run build"
                             (progn (funcall waits a (funcall sh "cd web\nnpm run build"))
                                    (funcall shown #'xide-list--cockpit-card a 46))))
     ;; a long one takes three rows and says that there is more
     (dolist (n '(16 4000))
       (funcall waits a (funcall sh (mapconcat (lambda (i) (format "step-%d" i)) (number-sequence 1 n) " && ")))
       (let ((card (funcall flat (funcall shown #'xide-list--cockpit-card a 46))))
         (should (string-match-p "⚠ Run step-1 && step-2 .*&& step-[0-9]+[ &]*… y allow N deny" card))
         (should-not (string-search "step-16" card))))
     ;; what it asks you in words, without options
     (setf (xide-agent-queue a) nil (xide-agent-asked a) "Which of the two databases do you want to keep?"
           (xide-agent-detail a) (concat "asks: " (xide-agent-asked a)))
     (should (string-match-p "⚠ Which of the two databases do you want to keep\\? ⏎ answer"
                             (funcall flat (funcall shown #'xide-list--cockpit-card a 34))))
     ;; a subagent, whose role stays readable
     (let ((b (funcall new "web")) review)
       (setq review (funcall waits (funcall new "web/review" :parent (xide-agent-id b) :role "review") (funcall sh "git log")))
       (funcall new "web/test" :parent (xide-agent-id b) :role "test")
       (dolist (cols '(34 46 60))
         (should (string-match-p "├─ [Rr]eview +⚠ needs you .*⚠ Run git log y allow N deny\\'"
                                 (funcall rows (funcall shown #'xide-list--cockpit-card b cols) review)))))
     ;; the worker of a mission's item
     (let* ((p (xide-test--mission repo "m" '("01" "login") '("02" "logout"))) w)
       (xide-mission-build p)
       (setq w (xide-agent-by-id (xide-test--item p "01" :agent)))
       (should-not (string-search "allow" (funcall shown #'xide-list--cockpit-card p 46)))
       (funcall waits w (funcall sh "git push"))
       (should (string-match-p "01 login .*⚠ needs you .*⚠ Run git push y allow N deny\\'"
                               (funcall rows (funcall shown #'xide-list--cockpit-card p 46) w))))
     ;; and in the echo area, on one line
     (setf (xide-agent-status a) 'working (xide-agent-queue a) (list (funcall sh "cd web\nnpm run build")))
     (xide-agent--next-tool a)
     (should (equal told '("approve Run cd web npm run build"))))))

(ert-deftest xide-test-card-branch-and-file ()
  "An agent's card says what it changed, also beside a long branch and file."
  (xide-test--with-env
   (let* ((case-fold-search nil) (repo (xide-dir (xide-test--repo)))
          (a (xide-agent-create :name "web" :root repo :home repo :provider 'mockant))
          (row (lambda (cols branch file added removed)
                 (setf (xide-agent-focus a) file)
                 (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
                           ((symbol-function 'xide-agent-place) (lambda (_) (cons branch "")))
                           ((symbol-function 'xide-agent-delta) (lambda (_) (cons added removed))))
                   (with-temp-buffer
                     (xide-list--cockpit-card a nil)
                     (goto-char (point-min))
                     (re-search-forward "^ │  \\(on .*?\\) *│$")
                     (should (<= (string-width (match-string 1)) (- cols 7)))
                     (match-string-no-properties 1))))))
     (should (equal (funcall row 34 "master" "src/app.py" 1 1) "on master · app.py  +1 −1"))
     (should (equal (funcall row 34 "master" "src/ab.py" 1 1) "on master  ·  ab.py  +1 −1"))
     (should (equal (funcall row 34 "master" nil 0 0) "on master"))
     (should (equal (funcall row 34 "feature/login-form" "src/form.tsx" 120 33) "on featu… · for…  +120 −33"))
     ;; what the one does not need is the other's
     (should (equal (funcall row 46 "feature/login-form" "src/form.tsx" 120 33) "on feature/login… · form.tsx  +120 −33"))
     (should (equal (funcall row 46 "main" "src/authentication_provider.tsx" 12 3) "on main · authentication_prov…  +12 −3"))
     (should (equal (funcall row 46 "feature/login-form" "src/authentication_provider.tsx" 12 3)
                    "on feature/log… · authenticat…  +12 −3"))
     (should (equal (funcall row 46 "xide/checkout/payment-form" nil 12 3) "on xide/checkout/payment-form  +12 −3"))
     (should (equal (funcall row 60 "feature/login-form" "src/form.tsx" 120 33)
                    "on feature/login-form  ·  form.tsx  +120 −33")))))

(ert-deftest xide-test-card-progress ()
  "An agent's card says how far it is and how full its context, also in a narrow
fleet; so does a lead's card whom it leads, and where."
  (xide-test--with-env
   (let* ((case-fold-search nil) (repo (xide-dir (xide-test--repo)))
          (a (xide-agent-create :name "web" :root repo :home repo :provider 'mockant))
          (card (lambda (cols &optional active)
                  (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
                            ((symbol-function 'xide-agent-place) (lambda (_) (cons "repo" "feature/login"))))
                    (with-temp-buffer (xide-list--cockpit-card a active) (buffer-string)))))
          (has (lambda (cols text) (should (string-search (concat "│  " text " ") (substring-no-properties (funcall card cols)))))))
     (setf (xide-agent-ctx-window a) 200000 (xide-agent-status a) 'done
           (xide-agent-auto-pipeline a) '(review test))
     (funcall has 34 "task —  ·  ctx —")
     (setf (xide-agent-ctx a) 36000)
     (funcall has 34 "task — · ctx ▮▯▯▯▯ 18%")
     (setf (xide-agent-tasks a) (mapcar (lambda (s) (list :id s :subject s :status s)) '("completed" "completed" "in_progress" "pending" "pending")))
     (funcall has 60 "task ▮▮▯▯▯ 2/5  ·  ctx ▮▯▯▯▯ 18%")
     (funcall has 46 "task ▮▮▯▯▯ 2/5  ·  ctx ▮▯▯▯▯ 18%")
     (funcall has 38 "task ▮▯▯ 2/5 · ctx ▮▯▯ 18%")
     (funcall has 34 "task 2/5 · ctx ▮▯▯ 18%")
     ;; no more room than for the numbers; that of a context that fills up is amber, then red
     (funcall has 30 "task 2/5 · ctx 18%")
     (dolist (c `((36000 . fg) (150000 . ,(xide-sem 'attn)) (190000 . ,(xide-sem 'err))))
       (setf (xide-agent-ctx a) (car c))
       (with-temp-buffer
         (insert (funcall card 30 a))
         (goto-char (point-min))
         (should (re-search-forward "ctx \\([0-9]+%\\)"))
         (should (string-search (xide-c (cdr c)) (format "%S" (get-text-property (match-beginning 1) 'face))))))
     ;; the time has a place of its own: nothing moves as it grows from 9 s to 10
     (let ((took (lambda (secs) (cl-letf (((symbol-function 'xide-agent-elapsed) (lambda (_) secs)))
                                  (funcall card 34)))))
       (should (equal (string-replace "9s" "10s" (funcall took 9)) (funcall took 10))))
     (funcall has 34 "auto ⛓ review,test")
     (should-not (string-search "after" (funcall card 34)))
     (funcall has 46 "auto ⛓ review,test after each change")
     (setf (xide-agent-role a) 'lead)
     (cl-letf (((symbol-function 'xide-list--led) (lambda (_) 1)))
       (funcall has 46 "leads 1 agent  ·  on feature/login")
       (funcall has 34 "leads 1 agent · on featur…")))))

(ert-deftest xide-test-mission-card-fits ()
  "How a mission stands can be read on its card, also in a narrow fleet: each
item's state, all stages, what it needs from you and the keys for it."
  (xide-test--with-missions
   (let* ((case-fold-search nil)
          (p (xide-test--mission repo "m" '("01" "payment-form") '("02" "stripe") '("03" "emails") '("04" "docs" "02,03")))
          (set (lambda (&rest states)
                 (dolist (it (xide-mission--get p :items)) (plist-put it :state (pop states)))))
          (card (lambda (cols &optional a)
                  (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols))
                            ((symbol-function 'xide-spinner-char) (lambda () "*")))
                    (with-temp-buffer
                      (xide-list--cockpit-card (or a p) nil)
                      ;; no text is wider than the card leaves room for, and
                      ;; an item's time has a gap before it
                      (goto-char (point-min))
                      (while (re-search-forward "^ │  \\([├└]─.*[0-9]s \\|.*\\)│$" nil t)
                        (should (<= (string-width (match-string 1))
                                    (- cols (if (string-suffix-p "s " (match-string 1)) 7 6)))))
                      (buffer-substring-no-properties (point-min) (point-max))))))
          (flat (lambda (s) (xide-agent-flat (replace-regexp-in-string "[│├└─]" " " s)))))
     (xide-mission-build p)
     (dolist (third '(merging checking))
       (funcall set 'merged 'running third 'pending)
       (dolist (cols (number-sequence 33 70))
         (let ((text (funcall flat (funcall card cols))))
           (should (string-match-p (concat "PLAN ✔\\( →\\)? BUILD [12]/4 \\*\\( →\\)? MERGE 1/4\\( \\*\\)?\\( →\\)? VERIFY"
                                           " 01 pay[^ ]*\\( [A-Z]\\)? ✔ merged\\( [0-9]+s\\)?"
                                           " 02 stripe\\( [A-Z]\\)? \\* building\\( [0-9]+s\\)?"
                                           " 03 emails\\( [A-Z]\\)? \\* " (symbol-name third) "\\( [0-9]+s\\)?"
                                           " 04 docs\\( [A-Z]\\)? ◷ after 02")
                                   text)))))
     ;; the stages are in one row at the usual width, also once all is done
     (should (string-match-p "│  PLAN ✔ BUILD 1/4 \\* MERGE 1/4 VERIFY *│" (funcall card 46)))
     (funcall set 'merged 'merged 'merged 'merged)
     (xide-mission--put p :status 'done)
     (should (string-match-p "│  PLAN ✔ → BUILD ✔ → MERGE ✔ → VERIFY ✔ *│" (funcall card 46)))
     (should (string-match-p "│  PLAN ✔ → BUILD 4/4 ✔ → MERGE 4/4 ✔ → VERIFY ✔ *│" (funcall card 60)))
     ;; why an item is stuck, and why the mission failed, with each key
     (xide-mission--put p :status 'building)
     (funcall set 'merged 'merged 'merged 'blocked)
     (plist-put (car (last (xide-mission--get p :items))) :note "whose currency is on the receipt, the shop's?")
     (dolist (cols '(34 46))
       (should (string-match-p "⚠ item 04 blocked: whose currency is on the receipt, the shop's\\? ⏎ reply y ok E re-plan"
                               (funcall flat (funcall card cols)))))
     (xide-mission--put p :status 'failed :note "the checks failed after the last merge: 3 tests")
     (dolist (cols '(34 46))
       (should (string-match-p "⚠ the checks failed after the last merge: 3 tests E re-plan \\+ continue V verify again"
                               (funcall flat (funcall card cols)))))
     ;; an agent that failed
     (let ((a (xide-agent-create :name "api" :root repo :home repo :provider 'mockant)))
       (setf (xide-agent-status a) 'error
             (xide-agent-detail a) "API Error: 529 the service is overloaded, try again later")
       (cl-letf (((symbol-function 'xide-agent-resumable-p) (lambda (_) t)))
         (dolist (cols '(38 46))
           (should (string-match-p (concat "✗ " (xide-agent-detail a) " T continue")
                                   (funcall flat (funcall card cols a))))))))))

(defun xide-test--turn (agent text &optional status)
  "AGENT's turn ends with TEXT and STATUS (default: done); its mission goes on."
  (setf (xide-agent-messages agent) (append (xide-agent-messages agent) (list (list :role 'assistant :text text)))
        (xide-agent-status agent) (or status 'done))
  (xide-test--advance (xide-mission-planner-of agent)))

(defun xide-test--advance (planner)
  "Move PLANNER's mission on until git has merged what is ready."
  (xide-mission-advance planner)
  (xide-test--merged planner))

(defun xide-test--merged (planner)
  "Wait until git has merged what is ready in PLANNER's mission."
  (should (xide-test--wait (lambda () (not (or (gethash planner xide-mission--merges) xide-mission--pending))))))

(defun xide-test--item (p id key)
  "KEY of item ID of P's mission; `worker' is its agent."
  (if (eq key 'worker) (xide-agent-by-id (plist-get (xide-mission--item p id) :agent))
    (plist-get (xide-mission--item p id) key)))

(defun xide-test--states (p)
  (mapcar (lambda (it) (plist-get it :state)) (xide-mission--get p :items)))

(defun xide-test--text (file dir)
  "Text of FILE in DIR, or nil."
  (let ((f (expand-file-name file dir)))
    (and (file-exists-p f) (with-temp-buffer (insert-file-contents f) (buffer-string)))))

(ert-deftest xide-test-mission-merges-as-git-has-it ()
  "An item is merged when all its work is in the merged branch, whatever its
agents say; else it failed, and T merges it again."
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two") '("3" "three")))
          (at (lambda (id) (xide-test--item p id :worktree)))
          (worker (lambda (id) (xide-test--item p id 'worker)))
          (merger (lambda () (xide-agent-by-id (xide-mission--get p :merger))))
          (merging (lambda () (xide--git (cdr (xide-mission--get p :integrate)) "rev-parse" "-q" "--verify" "MERGE_HEAD")))
          ig)
     (xide-mission-dispatch p)
     (setq ig (cdr (xide-mission--get p :integrate)))
     ;; 1 committed its work itself, then went back: its branch has it
     (xide-test--write (funcall at "1") "same.txt" "one\n")
     (xide-test--git (funcall at "1") "add" ".")
     (xide-test--git (funcall at "1") "commit" "-qm" "one")
     (xide-test--git (funcall at "1") "checkout" "-q" "--detach" "HEAD~1")
     (xide-test--turn (funcall worker "1") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged running running)))
     (should (equal (xide-test--text "same.txt" ig) "one\n"))
     ;; 2 made the same file: a merge agent, which gives up and says it did not
     (xide-test--write (funcall at "2") "same.txt" "two\n")
     (xide-test--turn (funcall worker "2") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merging running)))
     (should (string-match-p "\\`unresolved conflicts in same.txt" (xide-mission--commit ig "no")))
     (xide-test--git ig "merge" "--abort")
     (xide-test--turn (funcall merger) "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged failed running)))
     (should (string-match-p "could not resolve" (xide-test--item p "2" :note)))
     ;; T merges again, and leaves the worker alone; that merge agent is deleted
     (xide-mission-resume p)
     (xide-test--merged p)
     (should (equal (xide-test--states p) '(merged merging running)))
     (should (eq (caar sent) (funcall merger)))
     (xide-agent-destroy (funcall merger))
     (xide-test--advance p)
     (should (equal (xide-test--states p) '(merged failed running)))
     (should-not (funcall merging))
     ;; the third resolves it, but does not commit
     (xide-mission-resume p)
     (xide-test--merged p)
     (xide-test--write ig "same.txt" "one\ntwo\n")
     (xide-test--git ig "add" "same.txt")
     (xide-test--turn (funcall merger) "Resolved.")
     (should (equal (xide-test--states p) '(merged merged running)))
     (should-not (funcall merging))
     ;; 3: git cannot add what it made
     (xide-test--write (funcall at "3") "three.txt" "3\n" "demo/x" "x")
     (xide-test--git (expand-file-name "demo/" (funcall at "3")) "init" "-q")
     (xide-test--turn (funcall worker "3") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merged failed)))
     (should (string-match-p "\\`commit failed: .*demo" (xide-test--item p "3" :note)))
     (should-not (xide-test--text "three.txt" ig))
     ;; T sends its worker again; it commits half of it, the rest on another branch
     (xide-mission-resume p)
     (xide-test--merged p)
     (should (eq (caar sent) (funcall worker "3")))
     (delete-directory (expand-file-name "demo" (funcall at "3")) t)
     (xide-test--git (funcall at "3") "add" ".")
     (xide-test--git (funcall at "3") "commit" "-qm" "half")
     (xide-test--git (funcall at "3") "checkout" "-qb" "other" base)
     (xide-test--write (funcall at "3") "rest.txt" "rest\n")
     (xide-test--turn (funcall worker "3") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merged failed)))
     (should (string-match-p "not on branch xide/m/three, which has other commits" (xide-test--item p "3" :note)))
     ;; once it has put them together, both are merged, and the mission verified
     (xide-mission-resume p)
     (xide-test--merged p)
     (xide-test--git (funcall at "3") "merge" "-q" "--no-edit" "xide/m/three")
     (xide-test--turn (funcall worker "3") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merged merged)))
     (should (equal (list (xide-test--text "three.txt" ig) (xide-test--text "rest.txt" ig)) '("3\n" "rest\n")))
     (should (eq (xide-mission--get p :status) 'verifying)))))

;; Stopped before Claude Code had read what it is to do, an agent of a
;; mission is told that again, not to go on with what it never heard of.
(ert-deftest xide-test-mission-resume-unheard ()
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two")))
          (worker (lambda (id) (xide-test--item p id 'worker)))
          (stopped-then-T (lambda (a words)
                            (let ((session (xide-agent-session a)) (task (cdr (assq a sent))))
                              ;; it has read it
                              (setf (xide-agent-status a) 'stopped)
                              (xide-mission-resume p)
                              (should (eq (caar sent) a))
                              (should (string-match-p words (cdar sent)))
                              ;; it has not: the last message in its history is what it was asked
                              (setf (xide-agent-messages a) (list (list :role 'user :text task))
                                    (xide-agent-status a) 'stopped (xide-agent-session a) nil)
                              (xide-mission-resume p)
                              (should (equal (car sent) (cons a task)))
                              (should session)))))
     (xide-mission-dispatch p)
     (funcall stopped-then-T (funcall worker "1") "\\`Continue your item")
     (dolist (id '("1" "2"))
       (xide-test--write (xide-test--item p id :worktree) "same.txt" id)
       (xide-test--turn (funcall worker id) "VERDICT: PASS"))
     (should (equal (xide-test--states p) '(merged merging)))
     (let ((m (xide-agent-by-id (xide-mission--get p :merger)))
           (ig (cdr (xide-mission--get p :integrate))))
       (funcall stopped-then-T m "\\`Continue: resolve the conflicts")
       (xide-test--write ig "same.txt" "both")
       (xide-test--git ig "add" "same.txt")
       (xide-test--turn m "Resolved."))
     (should (equal (xide-test--states p) '(merged merged)))
     (funcall stopped-then-T (xide-agent-by-id (xide-mission--get p :verifier)) "\\`Continue the verification")
     ;; the planner
     (xide-mission--put p :status 'planning)
     (push (cons p "Plan it") sent)
     (setf (xide-agent-session p) "session-m")
     (funcall stopped-then-T p "\\`Continue: finish the plan"))))

(ert-deftest xide-test-mission-merges-in-background ()
  "Git commits and merges while you go on: a hook of yours may take its time."
  (skip-unless (not (eq system-type 'windows-nt)))
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two") '("3" "three" "1") '("4" "four" "1")))
          (gate (make-temp-name (expand-file-name "xide-gate" temporary-file-directory)))
          (open (lambda (says) (write-region says nil gate nil 'silent)))
          (hook (expand-file-name ".git/hooks/pre-commit" repo))
          (wt (lambda (id) (xide-test--item p id :worktree)))
          (ended (lambda (id)
                   (let ((w (xide-test--item p id 'worker)))
                     (setf (xide-agent-messages w) (list (list :role 'assistant :text "VERDICT: PASS"))
                           (xide-agent-status w) 'done))
                   (xide-mission-advance p)))
          (hook-in (lambda (id)
                     (let ((job (car xide-mission--jobs)))
                       (and (equal (car job) (funcall wt id)) (member "commit" (process-command (cdr job))))))))
     (xide-mission-dispatch p)
     (dolist (id '("1" "2")) (xide-test--write (funcall wt id) (concat id ".txt") id))
     (xide-test--write repo ".git/hooks/pre-commit"
                       (format "#!/bin/sh\n%s; cat '%s'; [ ! -s '%s' ]\n" (xide-test--gate gate) gate gate))
     (set-file-modes hook #o755)
     ;; the hook is at it; the second item waits for its turn
     (funcall ended "1")
     (funcall ended "2")
     (should (xide-test--wait (lambda () (funcall hook-in "1"))))
     (should-not (xide-test--wait (lambda () (cdr xide-mission--jobs)) 0.2))
     (should (equal (xide-test--states p) '(passed passed pending pending)))
     (should (eq (nth 1 (nth 2 (xide-mission-stage-text p))) 'running))
     (should-error (xide-mission-cleanup p) :type 'user-error)
     (funcall open "")
     (xide-test--merged p)
     (should (equal (xide-test--states p) '(merged merged running running)))
     (should (equal (xide-test--text "2.txt" (cdr (xide-mission--get p :integrate))) "2"))
     ;; it refuses: the worker has to see to that
     (funcall open "no tabs, please")
     (dolist (id '("3" "4")) (xide-test--write (funcall wt id) (concat id ".txt") id))
     (funcall ended "3")
     (xide-test--merged p)
     (should (equal (xide-test--states p) '(merged merged failed running)))
     (should (equal (xide-test--item p "3" :note) "commit failed: no tabs, please"))
     (xide-mission-resume p)
     (should (string-match-p "no tabs, please" (cdar sent)))
     ;; Emacs exits: git may finish before, and nothing else begins
     (delete-file gate)
     (funcall ended "3")
     (should (xide-test--wait (lambda () (funcall hook-in "3"))))
     (let ((start (float-time)) (timer-list nil))
       (xide--await-git 0.2)
       (should (> (- (float-time) start) 0.19)))
     (call-process "sh" nil 0 nil "-c" (format "sleep 0.4; : > '%s'" gate))
     (let ((git (cdar xide-mission--jobs)) (xide--exiting nil))
       (xide-test--exit)
       (should (eq (process-sentinel git) #'ignore)))
     (should (equal (xide--git (funcall wt "3") "log" "-1" "--format=%s") "m: Item 3"))
     (should (equal (xide-test--states p) '(merged merged passed running)))
     ;; the next Emacs goes on from there
     (setq xide-mission--jobs nil)
     (clrhash xide-mission--merges)
     (xide-test--advance p)
     (should (equal (xide-test--states p) '(merged merged merged running)))
     ;; deleted meanwhile: git finishes the commit, and that is all
     (delete-file gate)
     (funcall ended "4")
     (should (xide-test--wait (lambda () (funcall hook-in "4"))))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (string-prefix-p "Delete mission" q))))
       (let ((dirs (xide-mission--worktrees p)))
         (call-process "sh" nil 0 nil "-c" (format "sleep 0.2; : > '%s'" gate))
         (xide-mission-delete p)
         (should-not (seq-some #'file-directory-p dirs))
         (should (equal (xide--git repo "show" "xide/m/four:4.txt") "4"))
         (should (equal (xide--git repo "log" "-1" "--format=%s" "xide/m/integrate") "Merge xide/m/three: Item 3")))
       ;; one that does not finish is ended, and what is not committed stays
       (setq p (xide-test--mission repo "n" '("1" "one")))
       (xide-mission-dispatch p)
       (xide-test--write (funcall wt "1") "1.txt" "1")
       (delete-file gate)
       (funcall ended "1")
       (should (xide-test--wait (lambda () (funcall hook-in "1"))))
       (let ((dirs (xide-mission--worktrees p)) (xide-mission--patience 0.2))
         (xide-mission-delete p)
         (should (equal (seq-filter #'file-directory-p dirs) (list (funcall wt "1"))))))
     (should (equal (xide-test--text "1.txt" (funcall wt "1")) "1"))
     (should-not (or xide-mission--jobs xide--agents (gethash p xide-mission--merges)))
     ;; (no lock stays)
     (xide-test--git (funcall wt "1") "add" "."))))

(ert-deftest xide-test-mission-worker-gone ()
  "A mission goes on when a worker of it is deleted, or answered."
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two") '("3" "three" "1")))
          (worker (lambda (id) (xide-test--item p id 'worker)))
          (old nil))
     (xide-mission-dispatch p)
     (setq old (xide-test--item p "1" :worktree))
     (xide-test--turn (funcall worker "1") "BLOCKED: no schema")
     (should (equal (xide-test--states p) '(blocked running pending)))
     (xide-test--write (xide-test--item p "2" :worktree) "two.txt" "2\n")
     (xide-agent-destroy (funcall worker "1"))
     (xide-agent-destroy (funcall worker "2"))
     (should (xide-test--wait (lambda () (equal (xide-test--states p) '(failed failed pending)))))
     (should (equal (xide-test--item p "1" :note) "its worker is gone"))
     ;; y: what 2 has is merged
     (should (eq (xide-mission--item-ok p "2") 'passed))
     (xide-test--merged p)
     (should (equal (xide-test--states p) '(failed merged pending)))
     (should (equal (xide-test--text "two.txt" (cdr (xide-mission--get p :integrate))) "2\n"))
     ;; T: 1 is built anew; what it had stays until the mission goes
     (xide-mission-resume p)
     (should (equal (xide-test--states p) '(running merged pending)))
     (should (equal (xide-test--item p "1" :git-branch) "xide/m/one-2"))
     (should (member old (xide-mission--worktrees p)))
     ;; you answer the worker of a failed item
     (xide-test--turn (funcall worker "1") "" 'error)
     (should (equal (xide-test--states p) '(failed merged pending)))
     (xide-agent-send (funcall worker "1") "Try again")
     (xide-mission-advance p)
     (should (equal (xide-test--states p) '(running merged pending)))
     ;; and of a blocked one, which is done before the mission looks again
     (xide-test--turn (funcall worker "1") "BLOCKED: which name?")
     (should (equal (xide-test--states p) '(blocked merged pending)))
     (xide-agent-send (funcall worker "1") "Any")
     (xide-test--turn (funcall worker "1") "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merged running))))))

(ert-deftest xide-test-mission-without-a-plan ()
  "A planner that gives no plan is asked again; until it does, there is
nothing to build or verify.  A plan it changes in review is taken."
  (xide-test--with-missions
   (let* ((p (xide-mission-start "Build it" "m"))
          (status (lambda () (xide-mission--get p :status)))
          (plan (lambda (&rest ids)
                  (format "Plan:\n```xide-plan\n{\"contracts\": \"\", \"items\": [%s]}\n```\n"
                          (mapconcat (lambda (id) (format "{\"id\": \"%s\", \"title\": \"Item %s\"}" id id)) ids ", ")))))
     (xide-test--turn p "I read the code.")
     (should (string-match-p "no plan block" (cdar sent)))
     (should (eq (funcall status) 'planning))
     (xide-test--turn p "Sorry.")
     (should (eq (funcall status) 'failed))
     (should (equal (mapcar #'cadr (xide-mission-stage-text p)) '(fail pending pending pending)))
     (should (equal (xide-list--mission-needs-you p) '("the planner gave no valid plan" "⏎" "reply" "T" "ask again")))
     (should-error (xide-mission-verify p) :type 'user-error)
     (should-not (xide-agent-children p))
     ;; T asks for it
     (xide-mission-resume p)
     (should (eq (funcall status) 'planning))
     (should (string-match-p "whole plan again" (cdar sent)))
     (xide-test--turn p "No.")
     (xide-test--turn p "No.")
     (should (eq (funcall status) 'failed))
     ;; and so can you
     (xide-agent-send p "Two items will do")
     (xide-mission-advance p)
     (should (eq (funcall status) 'planning))
     (xide-test--turn p (funcall plan "1" "2"))
     (should (eq (funcall status) 'review))
     (should (equal (xide-test--states p) '(pending pending)))
     ;; a question in review leaves the plan, and so does a new one that is no good
     (dolist (reply (list "Because they are apart." "```xide-plan\n{\"items\": [\n```"))
       (xide-agent-send p "Why?")
       (xide-test--turn p reply)
       (should (equal (list (funcall status) (xide-test--states p)) '(review (pending pending)))))
     (xide-agent-send p "Make it three")
     (xide-test--turn p (funcall plan "1" "2" "3"))
     (should (equal (list (funcall status) (xide-test--states p)) '(review (pending pending pending)))))))

(ert-deftest xide-test-mission-verify-agent ()
  "One verify agent at a time.  When it finds problems, you can answer it
or have the planner plan again; what is under way stays in the plan."
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one")))
          (status (lambda () (xide-mission--get p :status)))
          (verifiers (lambda () (seq-filter (lambda (a) (eq (xide-agent-role a) 'verify)) xide--agents)))
          (v (lambda () (xide-agent-by-id (xide-mission--get p :verifier)))))
     (xide-mission-dispatch p)
     (xide-test--turn (xide-test--item p "1" 'worker) "VERDICT: PASS")
     (should (eq (funcall status) 'verifying))
     (xide-mission-resume p)
     (should-error (xide-mission-verify p) :type 'user-error)
     (should (= (length (funcall verifiers)) 1))
     ;; stopped: T carries on with it
     (xide-test--turn (funcall v) "" 'stopped)
     (xide-mission-resume p)
     (should (equal (car sent) (cons (funcall v) "Continue the verification.")))
     (xide-test--turn (funcall v) "Broken.\nVERDICT: FAIL")
     (should (equal (xide-list--mission-needs-you p)
                    '("verify found problems" "E" "re-plan" "+" "continue" "V" "verify again")))
     ;; you answer it: it looks again
     (xide-agent-send (funcall v) "That is meant so")
     (xide-mission-advance p)
     (should (eq (funcall status) 'verifying))
     (xide-test--turn (funcall v) "No, it is not.\nVERDICT: FAIL")
     (should (eq (funcall status) 'failed))
     (should (= (length (funcall verifiers)) 1))
     ;; E: the planner is told; its plan need not repeat what is merged
     (xide-mission-replan p)
     (should (string-match-p "verify agent found:\nNo, it is not\\." (cdar sent)))
     (should-error (xide-mission-verify p) :type 'user-error)
     (xide-test--turn p "```xide-plan\n{\"items\": [{\"id\": \"2\", \"title\": \"Fix\", \"deps\": [\"2\"]}]}\n```")
     (should (string-match-p "not valid" (cdar sent)))
     (xide-test--turn p "```xide-plan\n{\"items\": [{\"id\": \"2\", \"title\": \"Fix\"}]}\n```")
     (should (equal (list (funcall status) (xide-test--states p)) '(review (merged pending))))
     (xide-mission-dispatch p)
     (xide-test--turn (xide-test--item p "2" 'worker) "VERDICT: PASS")
     (xide-test--turn (funcall v) "VERDICT: PASS")
     (should (eq (funcall status) 'done))
     (should-error (xide-mission-replan p) :type 'user-error))))

(ert-deftest xide-test-mission-names ()
  "A mission or an item can be called anything, in any language."
  (dolist (c '(("优化登录页面" . "优化登录页面") ("Fix the parser... and tests" . "fix-the-parser-and-tests")
               ("Add foo.lock" . "add-foo-lock") ("  -Ünï code!  " . "ünï-code") ("v1.2" . "v1.2") ("？！" . "none")
               ("a sentence that goes on for much longer than any branch should"
                . "a-sentence-that-goes-on-for-much-longer")
               ("把所有的页面都改成新的样式然后检查一遍有没有遗漏的地方" . "把所有的页面都改成新的样式然后检查一遍有")))
    (should (equal (xide-mission--slug (car c) "none") (cdr c))))
  ;; Windows: only what its settings can write
  (let ((system-type 'windows-nt) (locale-coding-system 'windows-1252))
    (should (equal (xide-mission--slug "优化 login") "login"))
    (should (equal (xide-mission--slug "größe") "größe")))
  (xide-test--with-missions
   (let ((p (xide-test--mission repo "优化登录页面" '("1" "登录") '("2" "？") '("3" "..."))))
     (xide-mission-dispatch p)
     (should (equal (xide-test--states p) '(running running running)))
     (should (equal (mapcar (lambda (id) (xide-test--item p id :git-branch)) '("1" "2" "3"))
                    '("xide/优化登录页面/登录" "xide/优化登录页面/item-2" "xide/优化登录页面/item-3")))
     ;; the folders are plain ones
     (should-not (string-match-p "[^[:ascii:]]\\|-/" (xide-test--item p "1" :worktree))))
   ;; to git, a branch xide/x leaves no room for xide/x/one
   (xide-test--git repo "branch" "xide/x")
   (should (equal (xide-mission--get (xide-test--mission repo "x" '("1" "one")) :name) "x-2"))
   (let ((plain (xide-dir (xide-test--repo))))
     (xide-test--git plain "branch" "xide")
     (should (string-match-p "branch xide" (cadr (should-error (xide-test--mission plain "x" '("1" "one"))
                                                               :type 'user-error)))))))

(ert-deftest xide-test-mission-starts-where-you-are ()
  "A mission starts from the project's branch, and its planner reads the code
it starts from, also in a project that is a worktree or a folder in one."
  (xide-test--with-missions
   (xide-test--git repo "branch" "old")
   (xide-test--write repo "app/new.txt" "n\n")
   (xide-test--git repo "add" ".")
   (xide-test--git repo "commit" "-qm" "new")
   (xide-test--write repo "draft.txt" "d\n")
   (let ((p (xide-mission-start "g" "here")))
     (should (equal (list (xide-agent-root p) (xide-mission--get p :base)) (list repo base)))
     (should (string-match-p "Not committed here.*: draft\\.txt\\." (cdar sent)))
     (should-not (xide-mission--get p :integrate)))
   ;; from another branch than the one checked out: in a worktree of it
   (let* ((p (xide-mission-start "g" "there" "old")) (root (xide-agent-root p)))
     (should (equal root (cdr (xide-mission--get p :integrate))))
     (should-not (file-exists-p (expand-file-name "app" root)))
     (should-not (string-match-p "Not committed" (cdar sent)))
     (should (string-match-p "nothing merged yet"
                             (cadr (should-error (xide-mission-continue-with p "more") :type 'user-error)))))
   ;; on no branch it starts from the commit
   (xide-test--git repo "checkout" "-q" "--detach" "HEAD")
   (let ((p (xide-test--mission repo "loose" '("1" "one"))))
     (should (equal (list (xide-mission--get p :base) (xide-mission--get p :integrate)) '("HEAD" nil)))
     (xide-mission-dispatch p)
     (should (equal (xide-test--text "app/new.txt" (xide-test--item p "1" :worktree)) "n\n")))
   (xide-test--git repo "checkout" "-q" base)
   ;; the project is a folder of a worktree on a branch of its own
   (let ((side (file-name-as-directory (make-temp-name (expand-file-name "xide-side" temporary-file-directory)))))
     (xide-test--git repo "worktree" "add" "-q" "-b" "side" side)
     (let* ((home (xide-dir (expand-file-name "app" side)))
            (p (xide-test--mission home "s" '("1" "one"))))
       (setq xide-project home xide-projects (list home))
       (should (equal (xide-mission--get p :base) "side"))
       (should-not (xide-mission--get p :integrate))
       (xide-mission-dispatch p)
       (let ((w (xide-test--item p "1" 'worker)))
         (should (equal (xide-agent-root w) (concat (xide-test--item p "1" :worktree) "app/")))
         (xide-test--write (xide-agent-root w) "made.txt" "m\n")
         (xide-test--turn w "VERDICT: PASS"))
       (should (equal (xide-test--text "app/made.txt" (cdr (xide-mission--get p :integrate))) "m\n"))
       ;; and so do agents of their own; a branch without the folder has no better place
       (dolist (b '(("side-2" "side" "app/") ("old-2" "old" "")))
         (let ((wt (xide--worktree-add repo (xide--new-worktree-dir repo (car b)) "-b" (car b) (nth 1 b))))
           (cl-letf (((symbol-function 'xide--read-branch) (lambda (&rest _) (list (lambda () wt) (car b) t)))
                     ((symbol-function 'xide) #'ignore) ((symbol-function 'xide-focus-chat) #'ignore))
             (should (equal (xide-agent-root (xide-new-agent)) (concat wt (nth 2 b)))))))))))

(ert-deftest xide-test-mission-delete-keeps-work ()
  "Before a worktree of a mission goes, what is in it is on a branch."
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two") '("3" "three")))
          (at (lambda (id) (xide-test--item p id :worktree)))
          (dirs nil) (asked nil)
          (answer (lambda (yes)
                    (lambda (q) (push q asked) (if (string-match-p "holds? work" q) yes t)))))
     (xide-mission-dispatch p)
     (setq dirs (mapcar at '("1" "2" "3")))
     (xide-test--write (nth 0 dirs) "one.txt" "hours of work\n")
     ;; 2 committed on no branch, 3 has nothing
     (xide-test--git (nth 1 dirs) "checkout" "-q" "--detach")
     (xide-test--write (nth 1 dirs) "two.txt" "2\n")
     (xide-test--git (nth 1 dirs) "add" ".")
     (xide-test--git (nth 1 dirs) "commit" "-qm" "two")
     (should-error (xide-mission-cleanup p) :type 'user-error) ; they are at work
     (cl-letf (((symbol-function 'yes-or-no-p) (funcall answer nil)))
       (xide-mission-delete p))
     (setq asked (nreverse asked))
     (should (string-match-p "4 agents, 4 worktrees (1 with uncommitted work, which is committed to its branch first)"
                             (car asked)))
     (should (string-match-p (concat "\\`1 branch of m holds work that is not in " base) (cadr asked)))
     (should-not xide--agents)
     (should (eq (xide-mission--get p :status) 'cancelled))
     (should (equal (mapcar #'file-directory-p dirs) '(nil t nil)))
     (should (equal (xide--git repo "show" "xide/m/one:one.txt") "hours of work"))
     ;; its other branches had no work of their own
     (should (equal (seq-filter (lambda (b) (string-prefix-p "xide/" b)) (xide-mission--branches repo))
                    '("xide/m/one"))))
   ;; cleaning up does the same, and a merge half done is not committed
   (let* ((p (xide-test--mission repo "c" '("1" "one") '("2" "two"))) (asked nil) ig)
     (xide-mission-dispatch p)
     (setq ig (cdr (xide-mission--get p :integrate)))
     (dolist (id '("1" "2"))
       (xide-test--write (xide-test--item p id :worktree) "same.txt" id)
       (xide-test--turn (xide-test--item p id 'worker) "VERDICT: PASS"))
     (should (equal (xide-test--states p) '(merged merging)))
     (dolist (a xide--agents) (setf (xide-agent-status a) 'stopped))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (push q asked) (not (string-match-p "holds? work" q)))))
       (xide-mission-cleanup p))
     (should (string-match-p "3 branches of c hold work" (car asked)))
     (should-not (file-directory-p ig))
     (should (equal (xide--git repo "show" "xide/c/integrate:same.txt") "1"))
     (should (equal (xide--git repo "show" "xide/c/two:same.txt") "2"))
     (mapc #'xide-agent-destroy xide--agents))
   ;; it goes on while you are asked: the worker that starts then goes, too
   (let ((p (xide-test--mission repo "g" '("1" "one") '("2" "two" "1"))) wt)
     (xide-mission-dispatch p)
     (cl-letf (((symbol-function 'yes-or-no-p)
                (lambda (_q)
                  (unless wt
                    (xide-test--turn (xide-test--item p "1" 'worker) "VERDICT: PASS")
                    (setq wt (xide-test--item p "2" :worktree)))
                  t)))
       (xide-mission-delete p))
     (should wt)
     (should-not (or xide--agents (file-directory-p wt))))
   ;; you deleted a folder yourself: its branch stays, and is not taken any more
   (let ((p (xide-test--mission repo "h" '("1" "one") '("2" "two"))))
     (xide-mission-dispatch p)
     (dolist (id '("1" "2"))
       (let ((wt (xide-test--item p id :worktree)))
         (xide-test--write wt "same.txt" id)
         (xide-test--git wt "add" ".")
         (xide-test--git wt "commit" "-qm" id)))
     (delete-directory (xide-test--item p "1" :worktree) t)
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (not (string-match-p "holds? work" q)))))
       (xide-mission-delete p))
     (should (equal (seq-filter (lambda (b) (string-prefix-p "xide/h/" b)) (xide-mission--branches repo))
                    '("xide/h/one" "xide/h/two")))
     (dolist (b (list "xide/h/one" "xide/h/two" base)) (xide-test--git repo "checkout" "-q" b)))))

(ert-deftest xide-test-branch-beside-a-tag ()
  "A tag with the name of a branch, at an older commit, is not taken for it."
  (xide-test--with-missions
   (dolist (name (list base "fix" "side" "old")) (xide-test--git repo "tag" name))
   (xide-test--write repo "new.txt" "n\n")
   (xide-test--git repo "add" ".")
   (xide-test--git repo "commit" "-qm" "new")
   (xide-test--git repo "branch" "side" "HEAD")
   (let ((p (xide-test--mission repo "m" '("1" "one") '("2" "integrate" "1"))) (text (lambda () (cdar sent))))
     (should (equal (xide-mission--get p :base) base))
     (xide-mission-dispatch p)
     (should (equal (xide-test--text "new.txt" (xide-test--item p "1" :worktree)) "n\n"))
     (xide-test--write (xide-test--item p "1" :worktree) "one.txt" "1\n")
     (xide-test--turn (xide-test--item p "1" 'worker) "VERDICT: PASS")
     (should (equal (xide-test--item p "2" :git-branch) "xide/m/integrate-2"))
     (should (equal (xide-test--text "one.txt" (xide-test--item p "2" :worktree)) "1\n"))
     (xide-test--turn (xide-test--item p "2" 'worker) "VERDICT: PASS")
     (should (equal (xide-test--states p) '(merged merged)))
     ;; what its verify agent reads, and what you do, is what the mission did
     (should (string-match-p "(git diff --stat):\n one\\.txt | 1 \\+\n 1 file changed" (funcall text)))
     (xide-mission--put p :status 'done)
     (let ((pv (xide-mission-merge-preview p)))
       (should (string-match-p "\\` one\\.txt | 1 \\+\n 1 file changed" (plist-get pv :stat)))
       (should (equal (list (plist-get pv :ff) (plist-get pv :ahead) (plist-get pv :dir))
                      (list t 2 (directory-file-name repo))))
       (should (equal (xide-mission--own-branches p)
                      (let ((all '("xide/m/integrate" "xide/m/integrate-2" "xide/m/one"))) (cons all all))))
       (xide-mission--merge-do p pv)
       (should (equal (xide-test--text "one.txt" repo) "1\n"))
       (should (equal (mapcar #'length (list (car (xide-mission--own-branches p)) (cdr (xide-mission--own-branches p)))) '(3 0))))
     ;; from a tag, as no branch has the name: from its commit, for good
     (let ((q (xide-mission-start "g" "from-tag" "old" repo)))
       (should (equal (xide-mission--get q :base) (xide--git repo "rev-parse" "old")))
       (should-not (xide-test--text "new.txt" (xide-agent-root q)))
       (should (xide-test--text "hello.py" (xide-agent-root q)))))
   ;; the lead counts from the branch, and merges into it
   (let* ((fix (xide-test--lead-agent repo "fix" "fix")) (lead (xide-lead repo))
          (says (lambda (tool rx &rest args) (should (string-match-p rx (car (xide-test--lead-call lead tool args)))))))
     (xide-test--edit (xide-agent-root fix) "hello.py" "return 1" "return 2")
     (xide-test--git (xide-agent-root fix) "commit" "-qam" "fix")
     (funcall says "fleet" (format "branch fix in .*; 1 commit ahead of %s, 0 behind" base))
     (funcall says "agent_diff" "against .*:\n hello\\.py | 2 \\+-\n 1 file changed" '(agent . "fix"))
     (funcall says "merge_preview" "branch fix, 1 commit; 1 file changed, .*; fast-forward; no conflicts" '(agents . ["fix"]))
     (funcall says "merge_agents" (format "merged fix into %s, 1 commit (fast-forward)" base) '(agents . ["fix"]))
     (should (string-match-p "return 2" (xide-test--text "hello.py" repo)))
     ;; into one that is checked out nowhere
     (xide-test--edit (xide-agent-root fix) "hello.py" "return 2" "return 3")
     (xide-test--git (xide-agent-root fix) "commit" "-qam" "fix again")
     (funcall says "merge_agents" "merged fix into side, 4 commits (fast-forward)" '(agents . ["fix"]) '(into . "side"))
     (should (equal (xide--git repo "rev-parse" "refs/heads/side") (xide--git repo "rev-parse" "refs/heads/fix")))
     ;; the branch went another way than the agent, the tag did not
     (xide-test--edit repo "hello.py" "return 2" "return 5")
     (xide-test--git repo "commit" "-qam" "five")
     (funcall says "merge_preview" "branch fix, 1 commit; .*; a merge commit; \\(?:CONFLICTS in hello\\.py\\|conflicts unknown\\)"
              '(agents . ["fix"])))))

(ert-deftest xide-test-git-waits ()
  "Emacs waits for git only a few times for what you do often: to start it
takes its time, on Windows above all."
  (xide-test--with-missions
   (let* ((waits nil) (call (symbol-function 'xide--call-git)) (beside (symbol-function 'xide--git-beside))
          (at-most (lambda (n fn)
                     (setq waits nil)
                     (prog1 (funcall fn)
                       (ert-info ((format "%S" (reverse waits))) (should (<= (length waits) n)))))))
     (cl-letf (((symbol-function 'xide--call-git)
                (lambda (to args) (unless xide--answers (push args waits)) (funcall call to args)))
               ((symbol-function 'xide--git-beside)
                (lambda (asks) (push asks waits) (funcall beside asks)))
               ((symbol-function 'completing-read)
                (lambda (prompt &rest _) (if (string-prefix-p "Branch (" prompt) "+ new branch (own worktree)" base)))
               ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
               ((symbol-function 'xide) #'ignore) ((symbol-function 'xide-focus-chat) #'ignore))
       (clrhash xide--places)
       ;; an agent on a branch of its own: where the project is in git is asked once
       (dolist (n '(2 1))
         (let ((a (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (format "new-%d" n))))
                    (funcall at-most n #'xide-new-agent))))
           (should (equal (xide-agent-branch a) (format "new-%d" n)))
           (funcall at-most 2 (lambda () (xide-kill-agent a)))
           (should-not (file-directory-p (xide-agent-root a)))))
       ;; a mission, however many items it has
       (let ((p (funcall at-most 1 (lambda () (apply #'xide-test--mission repo "m" (mapcar (lambda (n) (list (format "%d" n) (format "b%d" n)))
                                                                                         (number-sequence 1 5)))))))
         (setq xide-mission-parallel 5)
         (funcall at-most 2 (lambda () (xide-mission-dispatch p)))
         (should (equal (xide-test--states p) '(running running running running running)))
         (dolist (id '("1" "2" "3" "4" "5"))
           (xide-test--write (xide-test--item p id :worktree) (concat id ".txt") id)
           (funcall at-most (if (equal id "5") 1 0) (lambda () (xide-test--turn (xide-test--item p id 'worker) "VERDICT: PASS"))))
         (should (equal (xide-test--states p) '(merged merged merged merged merged)))
         (xide-mission--put p :status 'done)
         (let ((pv (funcall at-most 2 (lambda () (xide-mission-merge-preview p)))))
           (should (= (plist-get pv :ahead) 10))
           (funcall at-most 3 (lambda () (xide-mission--merge-do p pv))))
         (funcall at-most 6 (lambda () (xide-mission-delete p)))
         (should-not xide--agents)
         (should (equal (sort (xide-mission--branches repo) #'string<) (list base "new-1" "new-2")))
         (should-not (seq-remove (lambda (f) (string-prefix-p "." f)) (directory-files xide-worktree-directory))))))))

(ert-deftest xide-test-lead-preview-sees-all ()
  "A preview counts new files, and changes nothing; an unfinished merge waits."
  (xide-test--with-env
   (xide-test--with-lead-repo
    (let* ((aa (xide-test--lead-agent repo "aa" "aa"))
           (bb (xide-test--lead-agent repo "bb" "bb"))
           (cc (xide-test--lead-agent repo "cc" "cc"))
           (lead (xide-lead repo))
           (call (lambda (tool &rest names)
                   (car (xide-test--lead-call lead tool `((agents . ,(vconcat names)) (into . ,base))))))
           (preview (lambda (&rest names) (apply call "merge_preview" names))))
      (xide-test--write (xide-agent-root aa) "new.py" "a = 1\n")
      (xide-test--write (xide-agent-root bb) "new.py" "b = 2\n")
      (let ((before (list (xide--git repo "for-each-ref") (xide--git (xide-agent-root aa) "ls-files" "-s")))
            (text (funcall preview "aa" "bb")))
        (should (string-match-p "✓ aa: branch aa, 0 commits \\+ 1 file uncommitted (1 new), committed first; 1 file changed, 1 insertion(\\+); fast-forward; no conflicts"
                                text))
        (should (string-match-p "bb: .*CONFLICTS in new\\.py once aa is in" text))
        (should (equal (list (xide--git repo "for-each-ref") (xide--git (xide-agent-root aa) "ls-files" "-s")) before)))
      ;; bb changed a file in the second it was checked out, to the same length
      (let* ((dir (xide-agent-root bb)) (file (expand-file-name "hello.py" dir)) (then '(20000 0)))
        (xide-test--git dir "config" "core.trustctime" "false")
        (set-file-times file then)
        (xide-test--git dir "update-index" "--refresh")
        (xide-test--edit dir "hello.py" "return 1" "return 2")
        (dolist (f (list file (xide--git dir "rev-parse" "--git-path" "index"))) (set-file-times f then))
        (should (string-match-p "bb: .* 2 files uncommitted (1 new), committed first; 2 files changed" (funcall preview "bb"))))
      ;; cc merges aa's work by itself, and is stuck half way
      (xide-test--git (xide-agent-root aa) "add" ".")
      (xide-test--git (xide-agent-root aa) "commit" "-qm" "a")
      (xide-test--write (xide-agent-root cc) "new.py" "c = 3\n")
      (xide-test--git (xide-agent-root cc) "add" ".")
      (xide-test--git (xide-agent-root cc) "commit" "-qm" "c")
      (should-not (xide--git (xide-agent-root cc) "merge" "--no-edit" "aa"))
      (should (string-match-p "✗ cc: cannot be merged now: 1 file with unresolved conflicts in" (funcall preview "cc")))
      (should (string-match-p "✗ cc: not merged: 1 file with unresolved" (funcall call "merge_agents" "cc")))
      ;; resolved, not committed: it is a merge all the same
      (xide-test--write (xide-agent-root cc) "new.py" "a = 1\nc = 3\n")
      (xide-test--git (xide-agent-root cc) "add" ".")
      (should (string-match-p "✓ aa: .*\n✓ cc: .*no conflicts" (funcall preview "aa" "cc")))))))

;;;; Work in the background: subagents and commands of Claude Code's own

(defmacro xide-test--with-background (&rest body)
  "Run BODY with an agent `a' of the mock CLI, in `repo', whose chat is there.
\(says) is what the chat shows, (end NAME) ends what is called NAME, and
\(news) is a list of the statuses that `a' went through, latest first."
  `(xide-test--with-env
    (xide-test--with-claude
     (let* ((repo (xide-test--repo)) (went nil)
            (a (xide-agent-create :name "bg" :root repo :provider 'claude-code :model "default" :mode 'edit))
            (xide-agent-event-functions
             (cons (lambda (agent event &rest args)
                     (when (and (eq agent a) (eq event 'status) (not (eq (car args) (car went))))
                       (push (car args) went)))
                   xide-agent-event-functions)))
       (xide-chat-buffer a)
       (cl-flet ((says () (with-current-buffer (xide-chat-buffer a) (buffer-substring-no-properties (point-min) (point-max))))
                 (end (name) (write-region "" nil (expand-file-name name repo) nil 'quiet))
                 (news () went)
                 (until (pred) (should (xide-test--wait pred 10))))
         (ignore #'says #'end #'news #'until)
         ,@body)))))

(defun xide-test--steps (agent)
  "What stands behind the steps of AGENT that sent a subagent out."
  (with-current-buffer (xide-chat-buffer agent)
    (mapcar (lambda (sub) (string-trim (or (overlay-get (cdr sub) 'after-string) ""))) xide-chat--subs)))

(ert-deftest xide-test-background-agents ()
  "An agent is done when the subagents it sent out are, and it heard of it."
  (xide-test--with-background
   (xide-agent-send a "bg:agent:one agent:two")
   (until (lambda () (and (xide-agent-sent-out-p a) (= (length (xide-test--steps a)) 2))))
   (should (equal (xide-agent-detail a) "2 in the background: one, two"))
   (should (string-match-p "◇ Agent +one\n" (says)))
   ;; how far they are stands behind the steps, and is no part of the text
   (should (equal (xide-test--steps a) '("1 step · Running make it" "1 step · Running make it")))
   (should (string-match-p ". 2 in the background: one, two\n\\'" (says)))
   ;; not even a while later
   (accept-process-output nil 0.5)
   (should (eq (xide-agent-status a) 'working))
   (should (process-live-p (xide-agent-proc a)))
   ;; silence is no sign of a dead connection now
   (should-not (process-get (xide-agent-proc a) :xide-net))
   (end "one")
   (until (lambda () (equal (xide-agent-detail a) "in the background: two")))
   (should (string-match-p "◇ Agent +one  ✔ 3 steps · 41s\n" (says)))
   (should (string-match-p "Heard of one\\." (says)))
   (should (equal (xide-test--steps a) '("1 step · Running make it")))
   (end "two")
   (until (lambda () (eq (xide-agent-status a) 'done)))
   (should (equal (news) '(done working)))
   (should (string-match-p "Heard of two\\.\n\n✔ done" (says)))
   ;; one turn, one line under it; nothing of what the subagents say
   (should-not (string-match-p "SUBAGENT TEXT\\|✔ done\\(?:.\\|\n\\)*✔ done" (says)))
   (should-not (seq-some (lambda (m) (string-match-p "SUBAGENT" (or (plist-get m :text) ""))) (xide-agent-messages a)))
   (should-not (xide-agent-background a))
   (should-not (xide-test--steps a))
   (until (lambda () (not (xide-agent-proc a))))))

(ert-deftest xide-test-background-message ()
  "A message to an agent whose subagents are at work goes out at once."
  (xide-test--with-background
   (xide-agent-send a "bg:agent:one")
   (until (lambda () (xide-agent-sent-out-p a)))
   (let ((p (xide-agent-proc a)))
     (xide-agent-send a "chat: how is it going?")
     (should-not (xide-agent-inputs a))
     (until (lambda () (string-match-p "turn 2 of this session" (says))))
     (until (lambda () (xide-agent-sent-out-p a)))
     (should (eq (xide-agent-proc a) p))
     ;; another mode, model and effort: the one that runs is told
     (xide-agent-set-mode a 'auto)
     (xide-agent-set-model a 'claude-code "haiku")
     (xide-agent-set-model a 'claude-code "opus")
     (xide-agent-set-effort a 'high)
     (xide-agent-send a "write:new.txt")
     (until (lambda () (string-match-p "All written" (says))))
     (should (eq (xide-agent-proc a) p))
     (should (equal (mapcar #'car (xide-agent-queue a)) nil))
     (should (equal (with-temp-buffer
                      (insert-file-contents (concat log ".control"))
                      (split-string (buffer-string) "\n" t))
                    '("{\"subtype\": \"set_permission_mode\", \"mode\": \"acceptEdits\"}"
                      "{\"subtype\": \"set_model\", \"model\": \"opus\"}"
                      "{\"subtype\": \"apply_flag_settings\", \"settings\": {\"effortLevel\": \"high\"}}")))
     (until (lambda () (xide-agent-sent-out-p a)))
     (end "one")
     (until (lambda () (eq (xide-agent-status a) 'done)))
     (should (string-match-p "Heard of one\\." (says)))
     ;; a single CLI did it all
     (should (= (length (xide-test--claude-runs log)) 1)))))

(ert-deftest xide-test-background-approval ()
  "What a subagent wants to do is asked, also while the model rests."
  (xide-test--with-background
   (xide-agent-send a "bg:agent:one? agent:two?")
   (until (lambda () (and (xide-agent-pending-call a) (xide-agent-sent-out-p a) (cdr (xide-agent-queue a)))))
   (should (string-match-p "APPROVAL REQUIRED.*make one\n.*asked by its subagent: one\n" (says)))
   (should (equal (car (xide-list--need a 60)) '("Run make one (asked by one)")))
   ;; a message does not answer for it: it is for the agent
   (xide-agent-send a "chat: what is this?")
   (until (lambda () (string-match-p "turn 2 of this session" (says))))
   (until (lambda () (xide-agent-sent-out-p a)))
   (should (eq (xide-agent-status a) 'waiting))
   (should (string-match-p "APPROVAL REQUIRED.*make one\n" (says)))
   (xide-agent-approve a)
   ;; the next one asks
   (until (lambda () (equal (alist-get 'command (plist-get (xide-agent-pending-call a) :input)) "make two")))
   (should (string-match-p "✔ approved.*make one" (says)))
   (xide-agent-deny a)
   (should (equal (xide-agent-detail a) "2 in the background: one, two"))
   (until (lambda () (file-exists-p (expand-file-name "made-one" repo))))
   (end "one")
   (end "two")
   (until (lambda () (eq (xide-agent-status a) 'done)))
   (should-not (file-exists-p (expand-file-name "made-two" repo)))))

(ert-deftest xide-test-background-files ()
  "What its subagents change is an agent's work; their steps are not in its chat."
  (xide-test--with-background
   (let* ((file (expand-file-name "hello.py" repo))
          (by (lambda (kind &rest block)
                (xide-cc--event a `((type . ,kind) (parent_tool_use_id . "toolu_1") (agent_id . "t1")
                                    (message . ((content . [,block])))))))
          (edit (lambda (id new ok)
                  (funcall by "assistant" '(type . "tool_use") (cons 'id id) '(name . "Edit")
                           `(input . ((file_path . ,file) (old_string . "return 1") (new_string . ,new))))
                  (when ok (xide-test--write repo "hello.py" (concat "def answer():\n    " new "\n")))
                  (funcall by "user" '(type . "tool_result") (cons 'tool_use_id id) `(is_error . ,(if ok :false t))
                           '(content . "the result")))))
     (xide-agent--emit a 'user "go")
     (xide-agent--set-status a 'working "")
     (funcall edit "e1" "return 2" t)
     (funcall edit "e2" "return 3" nil)
     (should (equal (xide-agent-delta a) '(1 . 1)))
     (should (equal (mapcar #'cadr (xide-agent-features a)) '("hello.py")))
     (should (= (hash-table-count (xide-cc--get a :calls)) 0))
     (xide-agent--set-status a 'done "")
     (should (string-match-p "✔ done · 1 file changed" (says)))
     (should-not (string-match-p "Edit\\|the result" (says))))))

(ert-deftest xide-test-background-command ()
  "A command left running does not hold an agent up; its end wakes it."
  (xide-test--with-background
   (let ((xide-style 'cockpit))
     (xide-agent-send a "bg:command:build")
     (until (lambda () (eq (xide-agent-status a) 'done)))
     (should (equal (news) '(done working)))
     (should (xide-agent-left-p a))
     (should (process-live-p (xide-agent-proc a)))
     (should (string-match-p "\\$ Run +make build  ⚙ in the background\n" (says)))
     (should (string-match-p "✔ done · .* · still runs: build " (says)))
     (should (eq (xide-chat--offers a) 'stop))
     (let ((card (with-temp-buffer (xide-list--cockpit-card a nil) (buffer-substring-no-properties (point-min) (point-max)))))
       (should (string-match-p "⚙ still runs: build" card))
       (should (string-match-p "S.*stop" card)))
     ;; the next message finds its CLI
     (let ((p (xide-agent-proc a)))
       (xide-agent-send a "chat: more")
       (until (lambda () (eq (xide-agent-status a) 'done)))
       (should (eq p (xide-agent-proc a))))
     (setq went nil)
     (end "build")
     (until (lambda () (and (eq (xide-agent-status a) 'done) (not (xide-agent-left-p a)))))
     (should (equal (news) '(done working)))
     (should (string-match-p "ℹ Background command \"build\" completed (exit code 0)\n\n● Heard of build\\.\n\n✔ done" (says)))
     (until (lambda () (not (xide-agent-proc a))))
     (should (= (length (xide-test--claude-runs log)) 1)))))

(ert-deftest xide-test-background-stop ()
  "Stopping an agent that is done ends what it left running, and so does its end."
  (xide-test--with-background
   (let ((xide--active-agent a) (asked nil))
     (xide-agent-send a "bg:command:server")
     (until (lambda () (xide-agent-left-p a)))
     ;; you hear of it where you would end it, and so does a lead
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (setq asked q) nil)))
       (should-not (xide--confirm-kill-emacs))
       (should (string-match-p "1 agent is still busy (a command still runs: bg)" asked)))
     (should (string-match-p "\\`done, idle for .*; still runs: server\\'" (xide-lead--status a)))
     (let ((p (xide-agent-proc a)))
       (xide-stop a)
       (should-not (xide-agent-left-p a))
       (until (lambda () (not (process-live-p p)))))
     (should (eq (xide-agent-status a) 'done))
     (should (string-match-p "ℹ Stopped: server\n" (says)))
     (should-error (xide-stop a) :type 'user-error)
     ;; its conversation goes on
     (xide-agent-send a "chat: and now?")
     (until (lambda () (string-match-p "turn 2 of this session" (says))))
     ;; one that goes takes along what it left running
     (until (lambda () (eq (xide-agent-status a) 'done)))
     (xide-agent-send a "bg:command:server")
     (until (lambda () (xide-agent-left-p a)))
     (should (equal (xide-lead--stop nil a) "Stopped what bg had left running: server."))
     (should-not (xide-agent-left-p a))
     (xide-agent-send a "bg:command:server")
     (until (lambda () (xide-agent-left-p a)))
     (let ((p (xide-agent-proc a)))
       (xide-agent-destroy a)
       (should (xide-test--wait (lambda () (not (process-live-p p))) 2))))))

(ert-deftest xide-test-background-no-cli-stays ()
  "A CLI that its agent goes on without ends, with what it runs, and you are told."
  (xide-test--start-server)
  (xide-test--with-background
   (let* ((runs (lambda (names)
                  (xide-agent-send a (concat "bg:" names))
                  (until (lambda () (and (xide-agent-background a) (xide-agent-sent-out-p a))))
                  (xide-agent-proc a)))
          (serves (lambda ()
                    (xide-agent-send a "bg:command:server")
                    (until (lambda () (xide-agent-left-p a)))
                    (xide-agent-proc a)))
          ;; (it had its moment to end what it has started)
          (ends (lambda (p)
                  (until (lambda () (not (process-live-p p))))
                  (should-not (equal (process-exit-status p) 9))
                  (should-not (xide-agent-background a))
                  (should-not (xide-agent-left-p a))))
          (said (lambda (what) (should (string-match-p (format "ℹ Stopped: %s\n" what) (says)))))
          p)
     ;; only once the other provider's model is asked: you may think again
     (setq p (funcall serves))
     (xide-agent-set-model a 'mockant "mock-a")
     (xide-test--wait #'ignore 0.1)
     (should (process-live-p p))
     (should (xide-agent-left-p a))
     (xide-agent-send a "hello there")
     (funcall ends p)
     (funcall said "server")
     (until (lambda () (eq (xide-agent-status a) 'waiting)))
     (xide-agent-approve a)
     (until (lambda () (eq (xide-agent-status a) 'done)))
     ;; it was at work when you chose, and your message waited
     (xide-agent-set-model a 'claude-code "default")
     (xide-agent-send a "chat: once more")
     (setq p nil)
     (xide-agent-set-model a 'mockant "mock-a")
     (xide-agent-send a "hello again")
     (should (xide-agent-inputs a))
     (setq p (xide-agent-proc a))
     (until (lambda () (and (eq (xide-agent-status a) 'done) (not (xide-agent-inputs a)))))
     (should-not (eq p (xide-agent-proc a)))
     (funcall ends p)
     ;; without tools a CLI has to start anew
     (xide-agent-set-model a 'claude-code "default")
     (setq p (funcall runs "agent:one"))
     (xide-agent-set-mode a 'chat)
     (xide-agent-send a "chat: hello")
     (funcall ends p)
     (funcall said "one")
     (until (lambda () (eq (xide-agent-status a) 'done)))
     ;; its connection is dead
     (xide-agent-set-mode a 'edit)
     (setq p (funcall serves))
     (setf (xide-agent-status a) 'working)
     (xide-agent--net-abort a "no data")
     (funcall ends p)
     (should (xide-agent-offline-p a))
     (should (string-match-p "ℹ Stopped: server\nℹ Offline (no data)" (says)))
     (xide-agent-stop a))))

(ert-deftest xide-test-background-awaited ()
  "Something else goes on with an agent's work: it waits for its commands, not for ever."
  (xide-test--with-background
   (let* ((xide-claude-command-wait 600)
          (b (xide-agent-create :name "sub" :root repo :provider 'claude-code :model "default" :mode 'edit
                                :parent (xide-agent-id a) :role 'test)))
     (xide-chat-buffer b)
     (xide-agent-send b "bg:command:build")
     (until (lambda () (xide-agent-sent-out-p b)))
     (accept-process-output nil 0.3)
     (should (eq (xide-agent-status b) 'working))
     (should (equal (xide-agent-doing b) "still runs: build"))
     (end "build")
     (until (lambda () (eq (xide-agent-status b) 'done)))
     (should (string-match-p "Heard of build" (plist-get (car (last (xide-agent-messages b))) :text)))
     ;; one that never ends
     (setq xide-claude-command-wait 0.3)
     (xide-agent-send b "bg:command:server")
     (until (lambda () (xide-agent-sent-out-p b)))
     (let ((p (xide-agent-proc b)))
       (until (lambda () (eq (xide-agent-status b) 'done)))
       (should-not (xide-agent-left-p b))
       (until (lambda () (not (process-live-p p)))))
     (with-current-buffer (xide-chat-buffer b)
       (should (string-match-p "ℹ Stopped after 0s: server\n" (buffer-string))))
     ;; with its verdict it is through
     (setq xide-claude-command-wait 600)
     (cl-letf (((symbol-function 'xide-agent-verdict) (lambda (_) 'pass)))
       (xide-agent-send b "bg:command:watch")
       (until (lambda () (eq (xide-agent-status b) 'done)))
       (should-not (xide-agent-left-p b))))))

(ert-deftest xide-test-background-older-claude ()
  "A Claude Code that does not say when it is through: a turn ends as it did."
  (xide-test--with-background
   (let ((process-environment (cons "XIDE_MOCK_OLD=1" process-environment)))
     (xide-agent-send a "bg:command:build")
     (until (lambda () (eq (xide-agent-status a) 'done)))
     (should-not (xide-agent-background a))
     (should (process-get (xide-agent-proc a) :ending)))))

(ert-deftest xide-test-background-on-the-phone ()
  "The phone says what an agent left running, and can stop it."
  (xide-test--with-background
   (xide-agent-send a "bg:command:server")
   (until (lambda () (xide-agent-left-p a)))
   (should (equal (plist-get (xide-remote--agent a) :left) "still runs: server"))
   (xide-agent-send a "bg:agent:one?")
   (until (lambda () (xide-agent-pending-call a)))
   (should (equal (plist-get (xide-remote--agent a) :left) ""))
   (should (equal (plist-get (plist-get (xide-remote--agent a) :waiting) :by) "one"))))

;;;; Taking back a turn

(defun xide-test--look (dir)
  "The files in DIR, but not git's: (NAME MODES TEXT), TEXT what a link points to."
  (mapcar (lambda (f)
            (list (file-relative-name f dir) (file-modes f 'nofollow)
                  (or (file-symlink-p f)
                      (with-temp-buffer (insert-file-contents-literally f) (buffer-string)))))
          (directory-files-recursively dir "" nil (lambda (d) (not (string-suffix-p "/.git" d))))))

(defmacro xide-test--with-undo (&rest body)
  "BODY with A in REPO, whose CLI runs what it is told.
\(turn AGENT COMMAND) is a whole turn; (begin AGENT COMMAND) is one until
git has seen the files as they were, and (end AGENT) the rest of it.
\(undo ARGS...) calls `xide-undo' and returns what that has done, or
what it says when it does nothing.  (sh COMMAND) runs one of yours."
  (declare (indent 0))
  `(xide-test--with-env
    (xide-test--with-claude
     (let* ((hold (make-temp-name (expand-file-name "xide-hold" temporary-file-directory)))
            (process-environment
             (append (list (concat "XIDE_MOCK_HOLD=" hold) "GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                           "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                     process-environment))
            (xide-undo--places (make-hash-table :test #'equal)) (xide-undo--at-work nil) (xide-undo--then nil)
            (after-save-hook (list #'xide-undo--saved))
            (repo (xide-test--repo)) (default-directory repo) (said nil)
            (new (lambda (name &rest args)
                   (apply #'xide-agent-create :name name :root repo :provider 'claude-code :model "default"
                          (append args '(:mode yolo)))))
            (a (funcall new "one"))
            (xide-agent-event-functions
             (append xide-agent-event-functions
                     (list (lambda (_agent event &rest args)
                             (pcase event
                               ('undone (setq said (nth 1 args)))
                               ('info (when (string-search "stays as it is" (car args)) (setq said (car args))))))))))
       (cl-flet* ((until (pred) (should (xide-test--wait pred 10)))
                  (sh (command) (shell-command-to-string command))
                  (look () (xide-test--look repo))
                  (begin (agent command)
                    (write-region "" nil hold nil 'quiet)
                    ;; (it may begin a moment later, when the last CLI has ended)
                    (let ((last (car (xide-agent-turns agent))))
                      (xide-agent-send agent (concat "sh:" command))
                      (until (lambda ()
                               (let ((turn (car (xide-agent-turns agent)))) (and (not (eq turn last)) (plist-get turn :before)))))))
                  (end (agent)
                    (when (file-exists-p hold) (delete-file hold))
                    (until (lambda () (and (memq (xide-agent-status agent) '(done stopped error))
                                           (not (plist-get (car (xide-agent-turns agent)) :open))))))
                  (turn (agent command) (begin agent command) (end agent))
                  (undo (&rest args)
                    (setq said nil)
                    (condition-case err
                        (progn (apply #'xide-undo args) (until (lambda () said)) said)
                      (user-error (error-message-string err)))))
         (ignore new #'until #'sh #'look #'begin #'end #'turn #'undo)
         (xide-chat-buffer a)
         ,@body)))))

(ert-deftest xide-test-undo-a-turn ()
  "What a turn changed goes back, also what its commands did, and comes again."
  (xide-test--with-undo
   (sh "echo s > staged; git add staged; echo y > yours; echo g > gone; echo r > run; ln -s run link")
   (let* ((before (look)) (git (lambda () (sh "git status --porcelain; git stash list; git log --oneline; git ls-files -s; ls .git")))
          (state (string-replace "xide\n" "" (funcall git))) after
          (names '("gone" "hello.py" "link" "new/deep/a file" "new/中文" "run" "yours")))
     (should (equal (undo a) "one has changed nothing that could be taken back"))
     (turn a (concat "echo more >> hello.py; rm gone; mkdir -p new/deep; echo 1 > 'new/deep/a file'; echo 2 > new/中文; "
                     "chmod 755 run; ln -sf gone link; echo w >> yours"))
     (setq after (look))
     (should (string-match-p "✔ done .* · ↶.undo" (xide-test--shown a)))
     (should (equal (plist-get (undo a) :done) names))
     (should-not (plist-get said :stay))
     (should (equal (look) before))
     (should-not (file-exists-p "new"))
     ;; your index, commits and stash have nothing to do with it
     (should (equal (string-replace "xide\n" "" (funcall git)) state))
     (should (string-match-p (concat "↶ Took back “sh:echo more.*…”:[ \n]*" (string-join names ",[ \n]+") "[ \n]+· ↷.bring.back")
                             (xide-test--shown a)))
     (should (string-match-p "has changed nothing" (undo a)))
     ;; the agent hears of it with your next message, once, and you do not see that
     (let ((heard (lambda () (with-temp-buffer
                               (ignore-errors (insert-file-contents (concat log ".news")))
                               (prog1 (buffer-string) (ignore-errors (delete-file (concat log ".news"))))))))
       (turn a "true")
       (should (equal (funcall heard)
                      (format "[XIDE: The user took back what you changed in the turn “%s”: these files are as they were before it: %s. Read a file again before you edit it.]\n"
                              (plist-get (car (xide-agent-turns a)) :text) (string-join names ", "))))
       (should-not (string-search "XIDE: The user" (xide-test--shown a)))
       (turn a "true")
       (should (equal (funcall heard) ""))
       ;; and the same way back; those two turns have changed nothing
       (should (equal (plist-get (undo a t) :done) names))
       (should (equal (look) after))
       (should (equal (undo a t) "Nothing that one changed was taken back"))
       (turn a "true")
       (should (string-match-p "\\`\\[XIDE: The user brought back what you changed in the turn “sh:echo more" (funcall heard))))
     (should (equal (plist-get (undo a) :done) names))
     (should (equal (look) before)))))

(ert-deftest xide-test-undo-one-after-the-other ()
  "Each time the turn before; and one of them by itself, with the later ones kept."
  (xide-test--with-undo
   (sh "seq 9 > list")
   (let ((states (list (look))))
     (dolist (command '("sed -i.x s/2/two/ list; rm list.x" "sed -i.x s/8/eight/ list; rm list.x; echo n > new" "echo m >> new"))
       (turn a command)
       (push (look) states))
     (should (= (length (xide-agent-turns a)) 3))
     (dolist (state (cdr states)) (undo a) (should (equal (look) state)))
     (should (string-match-p "has changed nothing" (undo a)))
     (dolist (state (cdr (reverse states))) (undo a t) (should (equal (look) state)))
     ;; the first of them alone, by the link under it
     (with-current-buffer (xide-chat-buffer a)
       (goto-char (point-min))
       (should (search-forward "↶\u00a0undo"))
       (setq said nil)
       (push-button (1- (point))))
     (until (lambda () said))
     (should (equal (plist-get said :done) '("list")))
     (should (equal (sh "cat list") "1\n2\n3\n4\n5\n6\n7\neight\n9\n"))
     (should (equal (sh "cat new") "n\nm\n"))
     ;; the second: `new' has changed since, in the same place
     (should (equal (undo a nil (nth 1 (xide-agent-turns a)))
                    (list :done '("list") :stay '(("new" . "it has changed again since")) :before (plist-get said :before)
                          :after (plist-get said :after) :ignored nil :staged nil)))
     (should (equal (sh "cat list") (sh "seq 9")))
     (should (string-match-p "left alone: new — it has changed again since" (xide-test--shown a))))))

(ert-deftest xide-test-undo-leaves-yours ()
  "What you did meanwhile stays, and what git cannot give back is named."
  (xide-test--with-undo
   (sh "for f in saved open only same; do seq 9 > $f; done; echo '*.log' > .gitignore; git add .; git commit -qm more")
   (let ((xide-undo--max-file 1000) (create-lockfiles nil)
         (buffers (mapcar #'find-file-noselect '("saved" "open" "only"))))
     (unwind-protect
         (progn
           (begin a "for f in saved open only same; do echo agent >> $f; done; head -c 2000 /dev/zero > big; echo l > x.log; git commit -qam Mine")
           (with-current-buffer (car buffers) (goto-char (point-min)) (insert "you\n") (save-buffer))
           (end a)
           (with-current-buffer (nth 1 buffers) (revert-buffer t t t) (goto-char (point-min)) (insert "not saved\n"))
           (with-current-buffer (nth 2 buffers) (revert-buffer t t t) (should (string-suffix-p "agent\n" (buffer-string))))
           ;; you change a file again: in another place, where the two can be told apart
           (sh "{ echo top; cat same; } > s && mv s same")
           (should (equal (plist-get (undo a) :done) '("only" "same")))
           (should (equal (sort (plist-get said :stay) (lambda (x y) (string< (car x) (car y))))
                          '(("big" . "larger than 1000") ("open" . "it has unsaved changes in Emacs")
                            ("saved" . "you saved it meanwhile"))))
           (should (equal (sh "cat same") (concat "top\n" (sh "seq 9"))))
           (should (equal (sh "cat saved") (concat "you\n" (sh "seq 9") "agent\n")))
           (should (file-exists-p "big"))
           (with-current-buffer (nth 2 buffers)
             (should (equal (buffer-string) (sh "seq 9")))
             (should-not (buffer-modified-p)))
           (should (string-match-p "the commit “Mine” stays" (xide-test--shown a)))
           (should (equal (sh "git log -1 --format=%s") "Mine\n"))
           ;; where git went to another commit, the files are from there
           (turn a "echo x > x; git reset -q --hard HEAD~1")
           (should (string-match-p "\\`“sh:echo x.*” cannot be taken back: git went to another commit in it (reset: " (undo a)))
           (should (file-exists-p "x")))
       (dolist (b buffers) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))))))

(ert-deftest xide-test-undo-at-work ()
  "An agent at work is stopped first, if you say so; with others there, who did it?"
  (xide-test--with-undo
   (let ((before (look)) (asked nil))
     (begin a "echo x > x; sleep 5; echo late > late")
     (should (equal (undo a) "one is at work, and has changed nothing yet"))
     (delete-file hold)
     (until (lambda () (and (file-exists-p "x") (plist-get (xide-undo--open a) :acted))))
     (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (push p asked) (cdr asked))))
       (should (equal (undo a) "Nothing is taken back"))
       (should (eq (xide-agent-status a) 'working))
       (should (equal (plist-get (undo a) :done) '("x"))))
     (should (equal (car asked) "Stop one and take back what it has changed in this turn? "))
     (should (eq (xide-agent-status a) 'stopped))
     (should (equal (look) before))
     ;; two at a time: a command of either of them may have done it
     (let ((b (funcall new "two")))
       (begin a "echo a > by-a; sleep 0.3")
       (begin b "echo b > by-b")
       (end a) (end b)
       (should (equal (sort (mapcar #'car (plist-get (undo a) :stay)) #'string<) '("by-a" "by-b")))
       (should-not (plist-get said :done))
       (should (string-match-p "left alone: by-[ab], by-[ab] — two was at work here, too" (xide-test--shown a)))
       ;; what their own tools wrote is known
       (begin a "true")
       (begin b "true")
       (pcase-dolist (`(,who ,file) (list (list a "a") (list b "b") (list a "both") (list b "both")))
         (write-region file nil file nil 'quiet)
         (xide-agent--touch who file 'edit (list :new t :time (float-time))))
       (end a) (end b)
       (undo a)
       (should (equal (plist-get said :done) '("a")))
       (should (equal (plist-get said :stay) '(("both" . "two changed it meanwhile"))))
       (should (equal (sh "ls") "b\nboth\nby-a\nby-b\nhello.py\nsrc\n"))))))

(ert-deftest xide-test-undo-with-subagents ()
  "The tests and docs that a turn got go back with it; or alone."
  (xide-test--with-undo
   (let ((before (look)) (b (funcall new "sub" :parent (xide-agent-id a) :role 'test)) all)
     (turn a "echo code > code")
     (turn b "echo test > test; echo tested >> code")
     (setq all (look))
     (should (equal (plist-get (undo a) :done) '("code" "test")))
     (should (equal (look) before))
     (undo a t)
     (should (equal (look) all))
     (should (equal (plist-get (undo b) :done) '("code" "test")))
     (should (equal (sh "cat code") "code\n"))
     (should-not (file-exists-p "test"))
     (should (equal (plist-get (undo a) :done) '("code")))
     (should (equal (look) before))
     ;; what you change in between is not the turn's
     (turn a "echo code > code")
     (sh "echo mine > mine")
     (turn b "echo test > test")
     (should (equal (plist-get (undo a) :done) '("code")))
     (should (equal (sh "ls") "hello.py\nmine\nsrc\ntest\n")))))

(ert-deftest xide-test-undo-store ()
  "The snapshots outlive Emacs, in a folder of their own that is yours alone,
for two weeks; where there can be none, you are told why."
  (xide-test--with-undo
   (sh "echo yours >> hello.py")
   (let* ((before (look)) (xide-project repo) (days 0) (real (symbol-function 'format-time-string))
          (stores (lambda () (directory-files ".git/xide" nil "\\`[0-9]"))))
     (cl-letf (((symbol-function 'format-time-string)
                (lambda (fmt &optional time &rest more)
                  (apply real fmt (if (string-search "%V" fmt) (time-add time (* days 24 3600)) time) more))))
       (turn a "echo x >> hello.py")
       (let ((first (funcall stores)) (after (look)))
         (should (= (length first) 1))
         (should (= (file-modes (concat ".git/xide/" (car first))) #o700))
         (should (equal (length (directory-files (concat ".git/xide/" (car first)) nil "\\`index-")) 1))
         (xide-undo--clean)
         (should (equal (directory-files (concat ".git/xide/" (car first)) nil "\\`[^.]") '("objects")))
         ;; another Emacs, a week later
         (xide-agent-save a)
         (setq xide--agents nil xide-undo--places (make-hash-table :test #'equal) days 7)
         (xide-agent-load-all)
         (setq a (car xide--agents))
         (undo a)
         (should (equal (look) before))
         (should (= (length (funcall stores)) 2))
         (setq days 14)
         (undo a t)
         (should (equal (look) after))
         (until (lambda () (not (member (car first) (funcall stores)))))
         (should (= (length (funcall stores)) 2))
         (setq days 35)
         (turn a "true")
         (until (lambda () (= (length (funcall stores)) 1)))
         (should (string-search "stays as it is: git does not have its snapshots any more" (undo a)))
         (should (equal (look) after)))))
   (let ((xide-undo-snapshots nil))
     (xide-agent-send a "sh:echo y > y")
     (until (lambda () (eq (xide-agent-status a) 'done)))
     (should (equal (mapcar (lambda (turn) (plist-get turn :text)) (xide-agent-turns a)) '("sh:echo x >> hello.py"))))
   (delete-directory ".git" t)
   (setf (xide-agent-turns a) nil)
   (should (equal (undo a) "one works in no git repository: there are no snapshots"))))

;;;; Reviewing what an agent has changed

(defmacro xide-test--with-review (&rest body)
  "BODY as in `xide-test--with-undo', with what it takes to review a diff.
\(review ARGS...) calls `xide-review', and is over when the diff is there;
it returns its title.  (at TEXT) goes to the line that has TEXT,
\(on BEG END) selects the lines from one to the other, (press COMMAND)
calls what a key calls.  (take) takes out what is there, or brings it
back, and returns the files of that, or why it is not done.  (say TEXT)
makes a remark, and (shown) is what the buffer shows.  (side NAME BRANCH)
makes an agent with a worktree of its own."
  (declare (indent 0))
  `(xide-test--with-undo
    (let (buffer fresh asked xide-worktree-directory)
      (cl-letf* ((real (symbol-function 'xide-view-diff))
                 ((symbol-function 'xide-view-diff)
                  (lambda (&rest args) (let ((win (apply real args))) (setq buffer (window-buffer win) fresh t) win)))
                 ((symbol-function 'xide-select-agent) (lambda (agent) (setq xide--active-agent agent))))
        (cl-flet* ((sh (command) (let ((default-directory repo)) (shell-command-to-string command)))
                   (shown () (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))
                   (title () (string-remove-suffix "*" (string-remove-prefix "*xide-diff: " (buffer-name buffer))))
                   (wait () (until (lambda () fresh)) (title))
                   (review (&rest args) (setq fresh nil) (apply #'xide-review args) (wait))
                   (at (text) (set-buffer buffer) (deactivate-mark)
                       (goto-char (point-min)) (search-forward text) (beginning-of-line) (point))
                   (on (beg end) (let ((from (at beg))) (at end) (forward-line 1) (push-mark from t t)
                                      (setq transient-mark-mode t mark-active t)))
                   (press (command) (set-buffer buffer) (set-window-point (get-buffer-window buffer) (point))
                          (with-selected-window (get-buffer-window buffer) (call-interactively command)))
                   (say (text) (cl-letf (((symbol-function 'read-string)
                                          (lambda (prompt &optional initial &rest _) (setq asked (cons prompt initial)) text)))
                                 (press #'xide-review-remark)))
                   (take () (setq said nil)
                         (condition-case err
                             (progn (press #'xide-review-take-out) (until (lambda () said)) (or (plist-get said :done) said))
                           (user-error (error-message-string err))))
                   (side (name branch)
                         (let ((agent (xide-test--lead-agent (xide-dir repo) name branch)))
                           (setf (xide-agent-provider agent) 'claude-code (xide-agent-model agent) "default" (xide-agent-mode agent) 'yolo)
                           agent)))
          (ignore #'sh #'shown #'title #'wait #'review #'at #'on #'press #'say #'take #'side asked)
          (setq xide-worktree-directory (make-temp-file "xide-wts" t))
          (unwind-protect (progn ,@body)
            (dolist (b (buffer-list)) (when (string-prefix-p "*xide-diff: " (buffer-name b)) (kill-buffer b)))
            (delete-directory xide-worktree-directory t)))))))

(ert-deftest xide-test-review-comes-late ()
  "Where you have typed on meanwhile, or are at a prompt, no diff takes the keys."
  (xide-test--with-review
   (let ((box (generate-new-buffer "typed")) (told nil) (prompt nil))
     (sh "echo two >> hello.py")
     (unwind-protect
         (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) told))))
                   ((symbol-function 'active-minibuffer-window) (lambda (&rest _) prompt)))
           (switch-to-buffer box)
           (cl-flet ((late (then)
                       (setq fresh nil told nil)
                       (xide-review a)
                       (with-current-buffer box (funcall then))
                       (until (lambda () (or fresh told)))
                       (car told)))
             (should (equal (late (lambda () (insert "x"))) "The diff of one is ready: ask again to see it"))
             (should (equal (late (lambda () (setq prompt (selected-window)))) "The diff of one is ready: ask again to see it"))
             (should-not fresh)
             (setq prompt nil)
             ;; your text from before, and what others write where you look, is no reason
             (should-not (late #'ignore))
             (switch-to-buffer box)
             (with-current-buffer box (setq buffer-read-only t))
             (should-not (late (lambda () (let ((inhibit-read-only t)) (insert "streamed")))))
             (should (equal (title) "one, not committed"))))
       (kill-buffer box)))))

(ert-deftest xide-test-review-shows ()
  "All that an agent has changed is there: what it committed, and new files."
  (xide-test--with-review
   (let* ((base (string-trim (sh "git branch --show-current"))) (b (side "two" "side")) (wt (xide-agent-root b)))
     (sh (format "cd %s; echo two >> hello.py; git add .; git commit -qm one; echo 中 > 中文.py; echo more >> hello.py" wt))
     ;; the other branch has gone on since
     (sh "echo base > base.txt; git add .; git commit -qm base")
     (should (equal (review b) (format "two against %s" base)))
     (should (equal (with-current-buffer buffer (mapcar (lambda (f) (list (plist-get f :path) (plist-get f :status) (plist-get f :added)))
                                                        (xide-sbs--files)))
                    '(("hello.py" modified 2) ("中文.py" new 1))))
     (should (string-match-p "c +remark +x +take out[ \n]+J +merge +b +uncommitted" (shown)))
     ;; only what is not committed, and all of it again
     (setq fresh nil)
     (press #'xide-review-base)
     (should (equal (wait) "two, not committed"))
     (should (string-match-p "b +all changes" (shown)))
     (should (equal (with-current-buffer buffer (mapcar (lambda (f) (plist-get f :added)) (xide-sbs--files))) '(1 1)))
     (setq fresh nil)
     (press #'xide-review-base)
     (should (equal (wait) (format "two against %s" base)))
     ;; g has what has changed since, and you stay where you are
     (press #'xide-sbs-show-all)
     (at "more")
     (let ((line (line-number-at-pos)))
       (sh (format "echo again > %s/中" wt))
       (setq fresh nil)
       (press #'xide-sbs-refresh)
       (wait)
       (should (string-search "again" (shown)))
       (should (string-search "中文.py" (shown)))
       (should (= line (line-number-at-pos))))
     ;; on the branch itself there is no other to compare with
     (sh "echo mine >> hello.py")
     (should (equal (review a) "one, not committed"))
     (should-not (string-match-p "J +merge" (shown)))
     (should (string-search "no branch of its own"
                            (cadr (should-error (press #'xide-review-base) :type 'user-error))))
     ;; a turn
     (turn a "echo turn > turned")
     (should (equal (review a 'turn) "one: “sh:echo turn > turned”"))
     (should (equal (with-current-buffer buffer (mapcar (lambda (f) (plist-get f :path)) (xide-sbs--files))) '("turned")))
     ;; a file
     (should (equal (review a nil "turned") "turned"))
     ;; one that only reads what another does is not who changed it
     (let ((reader (funcall new "r" :role 'review :parent (xide-agent-id a))))
       (should (equal (review reader) "one, not committed")))
     ;; what is in no snapshot is not passed over in silence
     (let ((xide-undo--max-file 1000))
       (sh "head -c 3000 /dev/zero | tr '\\0' x > large")
       (review a)
       (should (string-search "Not shown: large (larger than 1000)" (shown))))
     ;; nor does a file look deleted that git was told to keep since, large or ignored
     (sh "echo out > .gitignore; echo built > out; git add -A; git add -f out; git commit -qm all")
     (let (told)
       (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq told (and fmt (apply #'format fmt args))))))
         (xide-review a)
         (until (lambda () (equal told "No changes: one, not committed")))))
     (setf (xide-undo--place-off (xide-undo--place a)) "git takes too long here")
     (sh "echo seen >> hello.py; echo x > unseen")
     (review a)
     (should (string-search "New files are not shown: git takes too long here" (shown)))
     (should-not (string-search "unseen" (shown)))
     (at " seen")
     (should (string-search "no snapshots here" (take)))
     (delete-directory (concat repo "/.git") t)
     (should (string-search "no git repository" (cadr (should-error (xide-review a) :type 'user-error)))))))

(ert-deftest xide-test-review-remarks ()
  "What you say of a line stays with it until you send all of it at once."
  (xide-test--with-review
   (let ((xide-project repo) (sent nil))
     (sh "printf '%s\\n' 1 2 3 4 5 6 7 8 9 > n; printf 'a\\nb\\n' > z; git add .; git commit -qm n; sed -i 's/5/five/; 8d' n; echo c >> z")
     (review a)
     (press #'xide-sbs-show-all)
     (at "five")
     (say "Why five?")
     (should (equal asked '("n:5: " . nil)))
     (should (string-match-p "5 five *\n *▌ Why five\\?\n" (shown)))
     (should (string-match-p "C-c C-c +send 1 remark" (shown)))
     ;; you stay on your line; there, or on what you said, you change it
     (should (string-search "five" (thing-at-point 'line)))
     (say "Why not 5?")
     (should (equal asked '("n:5: " . "Why five?")))
     (at "Why not 5?")
     (say "Why not 6?")
     (should (equal (mapcar (lambda (r) (plist-get r :text)) (xide-agent-remarks a)) '("Why not 6?")))
     ;; several lines; a line that is gone; a file; all of it
     (on " 2 2" " 3 3")
     (say (concat "These " (make-string 300 ?w)))
     (should (equal (car asked) "n:2-3: "))
     (should (> (how-many "^ *▌ " (point-min) (point-max)) 3))
     (at " 8 8")
     (say "Keep it")
     (should (equal (car asked) "n:8 (removed): "))
     (at "z  ")
     (say "No")
     (should (equal (car asked) "z: "))
     (goto-char (point-min))
     (say "Add tests")
     (should (equal (car asked) "all of it: "))
     (should (string-match-p "\\`[^▌]*▌ Add tests\n" (shown)))
     (press #'xide-sbs-list)
     (should (string-match-p "z .*▌ 1 remark" (shown)))
     (should (string-match-p "n .*▌ 3 remarks" (shown)))
     ;; an empty text takes it back
     (press #'xide-sbs-show-all)
     (at "▌ No")
     (say " ")
     (should (= (length (xide-agent-remarks a)) 4))
     (should (string-search "Nothing said" (cadr (should-error (say "") :type 'user-error))))
     ;; they outlive Emacs, and go with their lines
     (xide-agent-save a)
     (setq xide--agents nil)
     (xide-agent-load-all)
     (setq a (car xide--agents))
     (sh "sed -i '1i 0' n; sed -i 's/^3/three/' n")
     (review a)
     (press #'xide-sbs-show-all)
     (should (string-match-p "6 five *\n *▌ Why not 6\\?\n" (shown)))
     (should (string-match-p "▌ lines 2-3, which has changed since: These" (shown)))
     (at "▌ lines 2-3")
     (say "")
     ;; all goes in one message
     (cl-letf (((symbol-function 'xide-agent-send) (lambda (agent text &rest _) (push (cons agent text) sent))))
       (press #'xide-review-send))
     (should (equal sent (list (cons a (concat "I have 3 remarks on the changes.  Please see to them:\n\n"
                                               "n:6\n> five\nWhy not 6?\n\nn:8 (removed)\n> 8\nKeep it\n\n"
                                               "In general\nAdd tests")))))
     (should-not (xide-agent-remarks a))
     (should-not (string-match-p "▌ \\(?:Why\\|Keep\\|Add\\)" (shown)))
     (review a)
     (should (string-search "no remarks" (cadr (should-error (press #'xide-review-send) :type 'user-error)))))))

(ert-deftest xide-test-review-take-out ()
  "A change goes out of the files by itself, and comes back; the agent hears of it."
  :tags '(slow)
  (xide-test--with-review
   (sh "seq 1 30 > n; echo old > old; printf 'x\\ny' > end; printf 'same\\n1\\n2\\n3\\n' > moved; echo gone > gone; printf 'one\\ntwo\\nthree\\nfour\\nfive\\n' > words; git add .; git commit -qm n")
   (turn a (concat "sed -i 's/^5$/five/; s/^6$/six/; s/^25$/twentyfive/' n; printf 'x!\\ny\\nz' > end; rm gone; "
                   "git mv moved 中文; echo 4 >> 中文; printf 'a\\nb\\n' > new; echo sent >> hello.py"))
   (let* ((lines (lambda (file) (split-string (string-trim-right (sh (concat "cat " file)) "\n") "\n"))) (after (look)))
     (review a)
     (should (equal (mapcar (lambda (f) (plist-get f :path)) (with-current-buffer buffer (xide-sbs--files)))
                    '("end" "gone" "hello.py" "n" "new" "中文")))
     (press #'xide-sbs-show-all)
     ;; the hunk
     (at "five")
     (should (equal (take) '("n")))
     (should (equal (seq-difference (funcall lines "n") (mapcar #'number-to-string (number-sequence 1 30))) '("twentyfive")))
     (should (string-match-p "⋯  ✗ taken out  @@ -2,8 " (shown)))
     (should (string-match-p "▌ n .*✗ partly taken out" (shown)))
     (at "five")
     (should (memq :strike-through (flatten-tree (progn (search-forward "five") (get-text-property (1- (point)) 'face)))))
     (should (string-match-p "↶ Took out: n:5-6 five · ↷.bring.back" (xide-test--shown a)))
     ;; the lines that you select, of what else has changed there since
     (sh "sed -i 's/^30$/thirty/' n")
     (at "twentyfive")
     (on "twentyfive" "twentyfive")
     (should (equal (take) '("n")))
     (should (equal (seq-difference (funcall lines "n") (mapcar #'number-to-string (number-sequence 1 30))) '("thirty")))
     (should (string-match-p "▌ n .*✗ taken out" (shown)))
     ;; once more, and it is back, whichever goes first
     (at "six")
     (should (equal (take) '("n")))
     (should (equal (seq-difference (funcall lines "n") (mapcar #'number-to-string (number-sequence 1 30))) '("five" "six" "thirty")))
     ;; one line of two, and the other
     (on "five" "five")
     (should (equal (take) '("n")))
     (should (equal (seq-take (nthcdr 4 (funcall lines "n")) 2) '("5" "six")))
     (should (string-match-p "⋯  ✗ partly taken out  @@ -2,8 " (shown)))
     (at "five")
     (should (equal (take) '("n")))
     (should (equal (seq-take (nthcdr 4 (funcall lines "n")) 2) '("5" "6")))
     (on "five" "five")
     (should (equal (take) '("n")))
     (should (equal (seq-take (nthcdr 4 (funcall lines "n")) 2) '("five" "6")))
     ;; lines without a newline at the end
     (at "z ")
     (should (equal (take) '("end")))
     (should (equal (sh "cat end") "x\ny"))
     (should (equal (take) '("end")))
     (should (equal (sh "cat end") "x!\ny\nz"))
     ;; whole files: one that was deleted, a new one, one that was renamed
     (at "▌ gone")
     (should (equal (take) '("gone")))
     (should (equal (sh "cat gone") "gone\n"))
     (at " b ")
     (should (equal (take) '("new")))
     (should-not (file-exists-p (concat repo "/new")))
     (at "▌ 中文")
     (should (equal (take) '("moved" "中文")))
     (should (equal (sh "ls moved 中文 2>/dev/null; cat moved") "moved\nsame\n1\n2\n3\n"))
     ;; in the list, too
     (press #'xide-sbs-list)
     (should (string-match-p "D +gone .*✗ taken out" (shown)))
     (should (string-match-p "M +n .*✗ partly taken out" (shown)))
     (at "hello.py")
     (should (equal (take) '("hello.py")))
     ;; the chat can bring it back
     (should (equal (plist-get (undo a t) :done) '("hello.py")))
     (should-not (string-match-p "hello.py .*✗" (shown)))
     (should (equal (sh "tail -1 hello.py") "sent\n"))
     ;; what is there again was not taken out, as far as it is concerned
     (should (equal (xide-undo-news a)
                    (concat "[XIDE: The user took these changes of yours out of the files again: n:25 twentyfive; n:6 six; "
                            "gone (deleted); new (new); 中文 (all changes).  Leave them out. Read a file again before you edit it.]")))
     (should-not (xide-undo-news a))
     (at "gone")
     (should (equal (take) '("gone")))
     (should (string-search "had taken out, are in the files again: gone (deleted).]" (string-replace " Read a file again before you edit it." "" (xide-undo-news a))))
     ;; in the end all is there again
     (dolist (path '("new" "中文")) (at path) (take))
     (sh "sed -i 's/^thirty$/30/' n")
     (press #'xide-sbs-show-all)
     (on "six" "six")
     (take)
     (undo a t)
     (should (equal (look) after))
     (should-not (xide-undo--next a t))
     ;; while it is at work you can say what you want, no more
     (begin a "echo later > later")
     (at "hello.py")
     (should (string-match-p "one is at work: stop it first" (take)))
     (end a)
     ;; a turn's diff is no different
     (review a 'turn)
     (at "later")
     (should (equal (take) '("later")))
     (should-not (file-exists-p (concat repo "/later")))
     ;; of two changes in one hunk, the one you are on; both on its title
     (sh "sed -i 's/^two$/2nd/; s/^four$/4th/' words")
     (review a)
     (press #'xide-sbs-show-all)
     (at "4th")
     (should (equal (take) '("words")))
     (should (equal (sh "cat words") "one\n2nd\nthree\nfour\nfive\n"))
     (at "2nd")
     (beginning-of-line 0)
     (should (string-search "No change on this line" (take)))
     (beginning-of-line 0)
     (should (equal (take) '("words")))
     (should (equal (sh "cat words") "one\ntwo\nthree\nfour\nfive\n"))
     ;; the last line, when git is to show nothing around a change, and the one before it is the same
     (sh "git config diff.context 0; echo last >> words; git commit -qam w; printf last >> words")
     (review a)
     (press #'xide-sbs-show-all)
     (at "last")
     (should (equal (take) '("words")))
     (should (equal (sh "tail -2 words") "five\nlast\n")))))

(ert-deftest xide-test-review-merge ()
  "One key merges what an agent did into your branch, and cleans up after it."
  (xide-test--with-review
   (let* ((base (string-trim (sh "git branch --show-current"))) (answer ?m) (asked nil) (told nil) (xide-project (xide-dir repo))
          (log (lambda () (sh (format "git log --format=%%s %s" base)))) (noted (lambda (agent) (replace-regexp-in-string "[ \n]+" " " (xide-test--shown agent))))
          (b (side "two" "side")) (c (side "three" "side3")) (d (side "four" "side4"))
          (wt (xide-agent-root b)))
     (cl-letf (((symbol-function 'read-multiple-choice) (lambda (prompt &rest _) (push prompt asked) (list answer)))
               ((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) (eq answer ?y)))
               ((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt asked) (eq answer ?y)))
               ((symbol-function 'message) (lambda (fmt &rest args) (setq told (and fmt (apply #'format fmt args))))))
       (cl-flet ((refused (agent &optional into) (cadr (should-error (xide-merge agent into) :type 'user-error)))
                 (merge (agent &optional into) (setq told nil) (xide-merge agent into)
                        (until (lambda () (and told (not (string-prefix-p "Merging" told)) (not xide-lead--merging)))) told))
         (dolist (agent (list b c d)) (xide-chat-buffer agent))
         (sh (format "cd %s; echo two >> hello.py; git add .; git commit -qm two-works; echo n > new" wt))
         ;; what is not to be merged now, or at all
         (should (string-search (format "works on %s directly" base) (refused a)))
         (sh "echo mine >> src/util.js")
         (should (string-search "1 file uncommitted in" (refused b)))
         (sh "git checkout src/util.js")
         (setq answer ?q)
         (should (equal (refused b) "Nothing is merged"))
         (should (equal (funcall log) "init\n"))
         ;; merged, and it goes on
         (setq answer ?m)
         (review b)
         (at "new")
         (say "Why?")
         (should (string-match-p "\\`two: merged side into .*, 2 commits (fast-forward); its uncommitted work was committed first" (merge b)))
         (should (equal (car asked) (format "1 remark not sent to it.  Merge two into %s: 1 commit and 1 file uncommitted (1 new)" base)))
         (should (string-match-p "\\`two: [^\n]+\ntwo-works\ninit\n\\'" (funcall log)))
         (should (file-exists-p (concat repo "/new")))
         (should (string-match-p "ℹ merged side into .* nothing was pushed" (funcall noted b)))
         (should (memq b xide--agents))
         ;; where it is merged already, only the cleaning up is left
         (should (equal (refused b) "Nothing is changed"))
         (setq answer ?y)
         (should (string-match-p "\\`[^ ]+ has everything of two; two is gone, with its worktree and branch\\.  Nothing was pushed\\'" (merge b)))
         (should-not (or (memq b xide--agents) (file-exists-p wt) (buffer-live-p buffer) (xide--git repo "rev-parse" "-q" "--verify" "side")))
         ;; both at once; not when somebody else works there, or the branch is on a server
         (setq answer ?c wt (xide-agent-root c))
         (sh (format "cd %s; echo three > three; echo main > %s/main; git -C %s add .; git -C %s commit -qm main" wt repo repo repo))
         (let ((guest (xide-agent-create :name "guest" :root wt :home repo :provider 'mockant)))
           (should (string-match-p "1 commit (merge commit).*; three stays: guest works in its worktree" (merge c)))
           (should (file-exists-p (concat repo "/three")))
           (xide-agent-destroy guest))
         (sh "git config branch.side3.remote origin; git config branch.side3.merge refs/heads/side3")
         (setq answer ?y)
         (should (string-search "; the branch side3, which has a remote, stays" (merge c)))
         (should-not (or (memq c xide--agents) (file-exists-p wt)))
         (should (xide--git repo "rev-parse" "-q" "--verify" "side3"))
         ;; where they conflict, nothing changes, and it can see to that
         (setq answer ?c wt (xide-agent-root d))
         (sh (format "cd %s; echo four >> hello.py; git add .; git commit -qm four" wt))
         (should (string-match-p "\\`four: not merged: conflict in hello.py" (merge d)))
         (should (equal (sh "git status --porcelain") ""))
         (should (string-match-p "let.it.resolve.them" (funcall noted d)))
         (setq answer ?y)
         (let (sent)
           (cl-letf (((symbol-function 'xide-agent-send) (lambda (agent text &rest _) (setq sent (cons agent text)))))
             (with-current-buffer (xide-chat-buffer d)
               (goto-char (point-max))
               (search-backward "let")
               (push-button)))
           (should (eq (car sent) d))
           (should (string-search (format "merge %s into your branch" base) (cdr sent)))
           (should (string-search "conflicts in hello.py." (cdr sent))))
         ;; into another branch, on which nobody works
         (sh "git branch other HEAD~1")
         (setq answer ?m)
         (cl-letf (((symbol-function 'xide--read-row) (lambda (&rest _) "other")))
           (sh (format "cd %s; git reset -q --hard; git merge -q other 2>/dev/null; git checkout -q --theirs hello.py; git add .; git commit -qm resolved" wt))
           (should (string-match-p "merged side4 into other" (merge d 'ask))))
         (should (string-search "resolved" (sh "git log --format=%s other"))))))))

(ert-deftest xide-test-review-merge-loses-nothing ()
  "What cleaning up after a merge would lose is merged, too, or stays, or is named."
  (xide-test--with-review
   (let* ((base (string-trim (sh "git branch --show-current"))) (answer ?c) (asked nil) (told nil) (n 0) (save #'ignore) (xide-project (xide-dir repo))
          b wt)
     (cl-letf (((symbol-function 'read-multiple-choice) (lambda (prompt options &rest _) (push (cons prompt options) asked) (list answer)))
               ((symbol-function 'yes-or-no-p) (lambda (prompt) (push (list prompt) asked) t))
               ((symbol-function 'save-some-buffers)
                (lambda (_arg pred) (dolist (buf (buffer-list)) (with-current-buffer buf (when (and (buffer-modified-p) (funcall pred)) (funcall save))))))
               ((symbol-function 'message) (lambda (fmt &rest args) (setq told (and fmt (apply #'format fmt args))))))
       (cl-flet ((new (command) (setq b (side (format "b%d" (cl-incf n)) (format "side%d" n)) wt (directory-file-name (xide-agent-root b)))
                      (xide-chat-buffer b)
                      (sh (format "cd %s; %s" wt command)))
                 (merge () (setq told nil) (xide-merge b)
                        (until (lambda () (and told (not (string-prefix-p "Merging" told)) (not xide-lead--merging)))) told)
                 (branches () (split-string (sh "git for-each-ref --format='%(refname:short)' refs/heads"))))
         ;; a new file, where you have set git not to show those
         (sh "git config status.showUntrackedFiles no")
         (new "echo new > new.py")
         (should (string-search "; b1 is gone, with its worktree and branch" (merge)))
         (should (equal (car (car asked)) (format "Merge b1 into %s: 1 file uncommitted (1 new)" base)))
         (should (equal (xide-test--text "new.py" repo) "new\n"))
         (sh "git config --unset status.showUntrackedFiles")
         ;; a repository of its own, of which git would keep a link: nothing is
         ;; merged, and what was staged is as it was
         (new "git init -q app; cd app; echo main > main.py; git add .; git commit -qm app; cd ..; echo x >> hello.py; git add hello.py; echo y >> hello.py")
         (should (string-search "Not merged: committing its work failed: app is a git repository of its own, and git would take none of its files: delete app/.git" (merge)))
         (should (equal (sh (format "git -C %s status --porcelain" wt)) "MM hello.py\n?? app/\n"))
         (should-not (file-exists-p (concat repo "/app")))
         ;; once it has committed that link itself, it stays for the files
         (sh (format "cd %s; git add . 2>/dev/null; git commit -qm link" wt))
         (should (string-search "; b2 stays: app is a git repository of its own" (merge)))
         (should (file-exists-p (concat wt "/app/main.py")))
         (should (equal (xide-mission--only-there (list wt)) '("app is a git repository of its own")))
         (should (equal (xide--worktree-says wt) " (app is a git repository of its own)"))
         (sh "git reset -q --hard HEAD~1; rm -rf app")
         ;; commits in a submodule that are nowhere else, and what it has not committed
         (sh (concat "git init -q .git/lib; (cd .git/lib; echo 1 > lib.c; git add .; git commit -qm lib); "
                     "git -c protocol.file.allow=always submodule --quiet add ./.git/lib lib; git config -f .gitmodules submodule.lib.ignore dirty; "
                     "git add .; git commit -qm 'with lib'; echo '*.env' > .gitignore; git add .; git commit -qm ignore; git branch stable"))
         (new "git -c protocol.file.allow=always submodule --quiet update --init; echo more >> lib/lib.c; echo b3 >> hello.py; git commit -qm b3 hello.py")
         (should (string-search "; b3 stays: there is something uncommitted in its worktree" (merge)))
         (sh (format "cd %s/lib; git checkout -q -b fix; git commit -qam fix; cd ..; git add lib; git commit -qm fix" wt))
         (should (string-search "; b3 stays: there are commits in lib that were not pushed" (merge)))
         ;; (those that were are on the server)
         (sh (format "cd %s/lib; git push -q origin fix" wt))
         (should (string-search "; b3 is gone, with its worktree and branch" (merge)))
         (sh "git -c protocol.file.allow=always submodule --quiet update")
         ;; your branch stays, its own goes, and what it has made
         (new "git checkout -q stable; echo b4 > b4; git add .; git commit -qm b4; git branch -q own; touch -d '1 minute ago' .")
         (should (member "side4" (branches)))
         (should (string-search "; b4 is gone, with its worktree; the branch stable stays: it was there before" (merge)))
         (should (equal (nth 2 (assq ?c (cdr (car asked)))) "then the agent and its worktree go; the branch stable stays"))
         (should-not (member "side4" (branches)))
         (should (member "stable" (branches)))
         ;; what git ignores, what you have typed, and what you have not saved
         (new "echo secret > .env; mkdir -p node_modules; echo x > node_modules/a.env; echo > x.env; echo > y.env; echo > z.env; echo b5 > b5; git add .; git commit -qm b5")
         (with-current-buffer (xide-chat-input-buffer b) (goto-char (point-max)) (insert "and then"))
         (with-current-buffer (find-file-noselect (concat wt "/b5"))
           (goto-char (point-max))
           (insert "more\n")
           (should (string-search "; b5 stays: b5 is not saved" (merge)))
           ;; (Emacs has put a link there that says who edits it)
           (should (equal (sh "git log -1 --format=%s --name-only") "b5\n\nb5\n"))
           (should (equal (car (car asked))
                          (format "a message not sent to it.  Merge b5 into %s: 1 commit.  Cleaning up deletes %s, too, which git ignores"
                                  base ".env, x.env, y.env and 1 more")))
           (setq save (lambda () (let ((inhibit-message t)) (basic-save-buffer))))
           (should (string-search "; b5 is gone, with its worktree and branch" (merge)))
           (kill-buffer))
         (should (equal (xide-test--text "b5" repo) "b5\nmore\n")))))))

(ert-deftest xide-test-review-a-mission ()
  "What a mission has put together is reviewed as one; what you say of it
becomes the goal of the next."
  (xide-test--with-missions
   (let* ((p (xide-test--mission repo "m" '("1" "one") '("2" "two"))) (real (symbol-function 'xide-view-diff)) fresh buffer
          (at (lambda (id) (xide-test--item p id :worktree))) (worker (lambda (id) (xide-test--item p id 'worker)))
          (review (lambda (agent)
                    (setq fresh nil)
                    (xide-review agent)
                    (should (xide-test--wait (lambda () fresh)))
                    (with-current-buffer buffer
                      (list (string-remove-prefix "*xide-diff: " (buffer-name)) (mapcar (lambda (f) (plist-get f :path)) (xide-sbs--files)))))))
     (xide-mission-dispatch p)
     (cl-letf (((symbol-function 'xide-view-diff)
                (lambda (&rest args) (let ((win (apply real args))) (setq buffer (window-buffer win) fresh t) win)))
               ((symbol-function 'xide-select-agent) #'ignore))
       (xide-test--write (funcall at "1") "one.txt" "one\n")
       (xide-test--turn (funcall worker "1") "VERDICT: PASS")
       ;; a worker's goes into what the mission puts together, and that into your branch
       (xide-test--write (funcall at "2") "two.txt" "two\n")
       (should (equal (funcall review (funcall worker "2"))
                      (list (format "%s against xide/m/integrate*" (xide-agent-name (funcall worker "2"))) '("two.txt"))))
       (xide-test--turn (funcall worker "2") "VERDICT: PASS")
       (should (equal (xide-test--states p) '(merged merged)))
       (should (equal (funcall review p) (list (format "%s against %s*" (xide-agent-name p) base) '("one.txt" "two.txt"))))
       (with-current-buffer buffer
         (goto-char (point-min))
         (search-forward "one.txt")
         (should (string-search "say what you want changed" (cadr (should-error (xide-review-take-out) :type 'user-error))))
         (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Say hello"))) (xide-review-remark))
         (setq sent nil)
         (cl-letf (((symbol-function 'y-or-n-p) #'always)) (xide-review-send)))
       (should-not (or sent (xide-agent-remarks p)))
       (with-current-buffer "*xide-mission-goal*"
         (should (string-suffix-p "─\nI have a remark on the changes.  Please see to it:\n\none.txt\nSay hello" (buffer-string)))
         (should (eq xide-mission--goal-from p))
         (kill-buffer))
       ;; one file is that of the planner's own folder, as the Git panel shows it
       (xide-test--git repo "checkout" "-q" "-b" "mine")
       (xide-test--write repo "hello.txt" "mine\n")
       (xide-test--git repo "add" "-N" "hello.txt")
       (setq fresh nil)
       (xide-review p 'uncommitted "hello.txt")
       (should (xide-test--wait (lambda () fresh)))
       (with-current-buffer buffer
         (should (equal (mapcar (lambda (f) (plist-get f :path)) (xide-sbs--files)) '("hello.txt")))
         (should (string-search "mine" (buffer-string))))
       ;; J merges all of it, whoever of the mission you are on
       (dolist (agent (list p (funcall worker "1")))
         (let (merged)
           (cl-letf (((symbol-function 'xide-mission-merge) (lambda (&rest args) (setq merged args))))
             (xide-merge agent))
           (should (equal merged (list p 'ask))))))
     (when (buffer-live-p buffer) (kill-buffer buffer)))))

;;;; What a language server in your Emacs tells the agents

(defvar eglot-server-programs)
(defvar eglot-sync-connect)
(defvar eglot-autoreconnect)
(defvar eglot--servers-by-project)
(defvar xide-code-wait)
(defvar xide-code--told)
(defvar xide-code--open)
(defvar xide-code--closed)
(defvar xide-code--silent)

(define-derived-mode xide-test-toy-mode prog-mode "Toy"
  "For the language that `mock_lsp.py' knows.")

(defmacro xide-test--with-code (how &rest body)
  "BODY with A, an agent in REPO, for which (serve) has eglot run a server.
That is `mock_lsp.py'.  It behaves as HOW says, a plist, and as (how
PLIST...) says from then on.  (ask NAME KEY VALUE...) is what A's tool
NAME answers, an error as (error TEXT), and (edit FILE TEXT) has A write a
file.  (heard METHOD) is how often the server has heard METHOD; with the
number that it has to be as well, it waits for what is still on its way."
  (declare (indent 1))
  `(xide-test--with-env
    (require 'eglot)
    (require 'xide-code)
    (let* ((how (make-temp-file "xide-lsp")) (process-environment (cons (concat "XIDE_MOCK_LSP=" how) process-environment))
           (eglot--servers-by-project (make-hash-table :test #'equal)) (eglot-sync-connect t) (eglot-autoreconnect nil)
           ;; (each test finds the hooks as they were before any)
           (after-change-major-mode-hook (cons 'eglot--maybe-activate-editing-mode after-change-major-mode-hook))
           (after-revert-hook (cons #'xide-code--note-revert after-revert-hook))
           (eglot-server-programs (list (list 'xide-test-toy-mode "python3" (expand-file-name "mock_lsp.py" xide-test--dir))))
           (auto-mode-alist (cons '("\\.toy\\'" . xide-test-toy-mode) auto-mode-alist))
           (xide-code--told (make-hash-table :test #'equal)) (xide-code--open nil) (xide-code--closed nil) (xide-code--silent (make-hash-table :test #'eq))
           (repo (xide-test--repo)) (default-directory repo)
           (a (xide-agent-create :name "one" :root repo :provider 'claude-code :model "default" :mode 'edit)))
      (xide-test--write repo
                        "cart.toy" "# sum adds up the prices\ndef sum\n  items price\n\nclass Cart\n  def add\n    items\n  def total\n    sum items\n"
                        "src/shop.toy" "class Shop\n  def total\n    Cart sum   # sum again\n  def 价格\n    🛒 sum\n")
      (xide-test--git repo "add" ".")
      (cl-flet* ((how (&rest plist) (with-temp-file how (insert (json-serialize plist))))
                 (serve (&optional file)
                   (with-current-buffer (find-file-noselect (expand-file-name (or file "cart.toy") repo))
                     (let ((inhibit-message t)) (apply #'eglot--connect (eglot--guess-contact)))))
                 (ask (name &rest args)
                   (let (got)
                     (xide-code-call a name (cl-loop for (key value) on args by #'cddr collect (cons key value))
                                     (lambda (text errorp) (push (if errorp (list 'error text) text) got)))
                     (should (xide-test--wait (lambda () got) 20))
                     (should-not (cdr got))
                     (car got)))
                 (heard (method &optional times)
                   (let ((count (lambda ()
                                  (with-temp-buffer
                                    (insert-file-contents (concat how ".log"))
                                    (how-many (concat "\"method\": \"" (regexp-quote method) "\"") (point-min) (point-max))))))
                     (when times (xide-test--wait (lambda () (>= (funcall count) times)) 5))
                     (funcall count)))
                 (edit (file text)
                   (should-not (string-prefix-p "Error" (xide-tool--write-file a `((path . ,file) (content . ,text) (purpose . "x")))))))
        (ignore #'serve #'ask #'heard #'edit)
        (apply #'how ,how)
        (unwind-protect (progn ,@body)
          (let ((inhibit-message t)) (ignore-errors (eglot-shutdown-all))))))))

(ert-deftest xide-test-code-offered ()
  "Agents get the tools where a language server knows their code, and no others."
  (xide-test--with-code nil
    (let* ((names (lambda (agent) (mapcar #'car (xide-agent--own-tools agent)))) (all '("definition" "references" "diagnostics"))
           (other (xide-agent-create :name "other" :root (xide-test--repo) :mode 'yolo))
           (within (xide-agent-create :name "within" :root (expand-file-name "src/" repo) :mode 'plan))
           (said (lambda (method &optional params)
                   (let (answer)
                     (xide-cc--mcp a `((server_name . "xide") (message . ((id . 1) (method . ,method) (params . ,params))))
                                   (lambda (it) (setq answer it)))
                     (should (xide-test--wait (lambda () answer)))
                     (xide-json-decode (xide-json-encode answer))))))
      (should-not (funcall names a))
      (should-not (member "--mcp-config" (xide-cc--args a)))
      (should (xide-alist-path (funcall said "tools/list") 'error))
      (serve)
      (should (equal (mapcar names (list a within other)) (list all all nil)))
      (should-not (member "--mcp-config" (xide-cc--args other)))
      ;; Claude Code hears of them from XIDE, and need not ask you
      (should (equal (cadr (member "--allowedTools" (xide-cc--args a)))
                     "mcp__xide__definition,mcp__xide__references,mcp__xide__diagnostics"))
      (should (string-prefix-p "The user's editor runs a language server for this project: toy-server (xide-test-toy).  `definition`"
                               (xide-alist-path (funcall said "initialize") 'result 'instructions)))
      (let ((tools (append (xide-alist-path (funcall said "tools/list") 'result 'tools) nil)))
        (should (equal (mapcar (lambda (tl) (alist-get 'name tl)) tools) all))
        ;; they wait behind its ToolSearch, and cost nothing until then
        (should-not (seq-some (lambda (tl) (alist-get '_meta tl)) tools)))
      (should (string-prefix-p "cart.toy:2\n" (xide-alist-path (funcall said "tools/call" '((name . "definition") (arguments . ((symbol . "sum")))))
                                                               'result 'content 0 'text)))
      (let ((call (lambda (agent name) (xide-cc--call agent "t" name '((symbol . "sum"))))))
        (should (equal (plist-get (funcall call a "mcp__xide__references") :name) "references"))
        (should (eq (xide-cc--kind (funcall call a "mcp__xide__references")) 'read))
        ;; a server of the project's own that is called so, too, asks
        (should (eq (xide-cc--kind (funcall call other "mcp__xide__references")) 'other))
        (should (eq (xide-cc--kind (funcall call a "mcp__xide__wipe")) 'other)))
      ;; an agent of any other provider has them in XIDE's own loop
      (let ((b (xide-agent-create :name "b" :root repo :provider 'mockant :model "mock-a" :mode 'edit)) got)
        (should (equal (last (mapcar #'car (xide-agent--tools b)) 3) all))
        (should-not (xide-agent--needs-approval b (list :name "references" :input nil)))
        (xide-agent--exec b (list :name "references" :input '((symbol . "Cart"))) (lambda (&rest it) (setq got it)))
        (should (xide-test--wait (lambda () got)))
        (should (equal got '("2 places in 2 files\n\ncart.toy\n     5\tclass Cart\n\nsrc/shop.toy\n     3\tCart sum   # sum again" nil))))
      ;; how they read in the chat
      (should (equal (mapcar (lambda (c) (xide-chat-call-text (list :name (car c) :input (cdr c))))
                             '(("definition" (symbol . "sum")) ("references" (symbol . "Cart.total") (path . "cart.toy")) ("diagnostics")
                               ("diagnostics" (path . "src")) ("ToolSearch" (query . "select:mcp__xide__definition,WebFetch"))
                               ("ToolSearch" (query . "notebook"))))
                     '("Find sum" "Uses Cart.total" "Errors in its changes" "Errors src" "Tools definition, WebFetch" "Tools notebook")))
      (setf (xide-agent-mode a) 'chat)
      (should-not (funcall names a))
      (setf (xide-agent-mode a) 'edit)
      (let ((xide-agents-use-language-server nil)) (should-not (funcall names a)))
      ;; once it has them it keeps them
      (let ((inhibit-message t)) (eglot-shutdown-all))
      (should (equal (funcall names a) all))
      (should (equal (ask "definition" 'symbol "sum") '(error "No language server runs in the user's editor for this project any more"))))))

(ert-deftest xide-test-code-places ()
  "Where a symbol is defined and what uses it, in the lines that the agent reads."
  (xide-test--with-code nil
    (serve)
    (let ((sum "cart.toy:2\n     2\tdef sum\n     3\t  items price")
          (uses "4 places in 2 files\n\ncart.toy\n     2\tdef sum\n     9\tsum items\n\nsrc/shop.toy\n     3\tCart sum   # sum again\n     5\t🛒 sum"))
      (should (equal (ask "definition" 'symbol "sum()") sum))
      (should (equal (ask "definition" 'symbol "价格") "src/shop.toy:4\n     4\t  def 价格\n     5\t    🛒 sum"))
      (should (equal (ask "definition" 'symbol "Shop.total") "src/shop.toy:2\n     2\t  def total\n     3\t    Cart sum   # sum again"))
      (should (equal (ask "definition" 'symbol "total") "cart.toy:8\n     8\t  def total\n     9\t    sum items\n\nsrc/shop.toy:2\n     2\t  def total\n     3\t    Cart sum   # sum again"))
      (should (equal (ask "references" 'symbol "sum") uses))
      ;; the one in a file, by its line; that the server need not have open
      (should (equal (ask "references" 'symbol "sum" 'path "src/shop.toy" 'line 5) uses))
      (should (equal (ask "definition" 'symbol "sum" 'path (expand-file-name "src/shop.toy" repo)) sum))
      (should (= (heard "textDocument/didOpen") 3))
      (should (= (heard "textDocument/didClose" 2) 2))
      (should-not xide-code--open)
      (should-not (find-buffer-visiting (expand-file-name "src/shop.toy" repo)))
      (should (equal (ask "references" 'symbol "total")
                     "There are 2 symbols called \"total\".  Give `path` and `line` of the one you mean:\ncart.toy:8  total  (in Cart)\nsrc/shop.toy:2  total  (in Shop)"))
      ;; your buffer is ahead of the file: the agent reads the file
      (with-current-buffer (find-buffer-visiting (expand-file-name "cart.toy" repo))
        (goto-char (point-min))
        (insert "def new\n  sum\n\n")
        (should (equal (ask "definition" 'symbol "sum") sum))
        (should (equal (ask "references" 'symbol "sum") uses))
        (should (equal (ask "definition" 'symbol "sum" 'path "cart.toy") sum))
        (should (buffer-modified-p)))
      ;; nothing to tell
      (should (equal (ask "definition" 'symbol "su")
                     "The language server knows no symbol called \"su\"; it knows sum.  With `path`, a file in which it occurs, more can be found."))
      (should (equal (ask "definition" 'symbol "zoo" 'path "cart.toy") "Nothing found for \"zoo\" there: \"zoo\" does not occur in that file"))
      (should (equal (ask "references" 'symbol "items" 'path "nowhere.toy") '(error "No such file: nowhere.toy")))
      (when (executable-find "mkfifo")
        (call-process "mkfifo" nil nil nil (expand-file-name "pipe.toy" repo))
        (dolist (tool '("definition" "references" "diagnostics"))
          (should (string-suffix-p "pipe.toy is not an ordinary file" (ask tool 'symbol "sum" 'path "pipe.toy"))))
        (delete-file (expand-file-name "pipe.toy" repo)))
      (should (equal (ask "definition" 'symbol "answer" 'path "hello.py")
                     '(error "No language server for hello.py here: there is toy-server (xide-test-toy)")))
      (should (equal (ask "definition" 'symbol " ") '(error "Name a symbol"))))))

(ert-deftest xide-test-code-in-a-worktree ()
  "An agent in a worktree of its own asks the server of the project's folder,
and gets the lines as they are in its worktree."
  (xide-test--with-code nil
    (let ((wt (file-name-as-directory (make-temp-name (expand-file-name "xide-wt" temporary-file-directory))))
          (note "(From the project's own folder, which is what the language server sees; the lines are those of your worktree.)\n\n"))
      (xide-test--git repo "commit" "-qm" "toys")
      (xide-test--git repo "worktree" "add" "-q" "-b" "mine" wt)
      (setq a (xide-agent-create :name "mine" :root wt :home repo :provider 'claude-code :model "default" :mode 'edit))
      (serve)
      (should (equal (mapcar #'car (xide-agent--own-tools a)) '("definition" "references")))
      (should (string-search (format "It sees the project's own folder, %s, not your worktree." (directory-file-name (abbreviate-file-name repo)))
                             (xide-code-instructions a)))
      (should (equal (ask "definition" 'symbol "sum") (concat note "cart.toy:2\n     2\tdef sum\n     3\t  items price")))
      ;; it has more lines above, one less below, and a use that the server does not know
      (let ((default-directory wt)) (edit "src/shop.toy" "def tax\n  sum\n\nclass Shop\n  def total\n    Cart sum\n"))
      (should (equal (ask "definition" 'symbol "Shop") (concat note "src/shop.toy:4\n     4\tclass Shop\n     5\t  def total\n     6\t    Cart sum")))
      (should (equal (ask "references" 'symbol "sum")
                     (concat note "2 places in 1 file\n\ncart.toy\n     2\tdef sum\n     9\tsum items\n\n"
                             "In files that you have edited, every line with that name:\n\nsrc/shop.toy\n     2\tsum\n     6\tCart sum")))
      ;; its line 6 is line 3 there
      (should (equal (ask "definition" 'symbol "Cart" 'path "src/shop.toy" 'line 6) (concat note "cart.toy:5\n     5\tclass Cart\n     6\t  def add\n     7\t    items\n     8\t  def total\n     9\t    sum items")))
      ;; what only it has, and what it has no more
      (should (equal (ask "definition" 'symbol "tax")
                     (concat note "In files that you have edited, every line with that name:\n\nsrc/shop.toy\n     1\tdef tax")))
      (should (equal (ask "definition" 'symbol "价格") "It is not in your worktree: only in the project's own folder."))
      (should (equal (ask "diagnostics") '(error "The language server does not see your worktree, only the project's own folder")))
      ;; a server of its own sees all of it
      (with-current-buffer (find-file-noselect (expand-file-name "src/shop.toy" wt))
        (let ((inhibit-message t)) (apply #'eglot--connect (eglot--guess-contact))))
      (should (equal (mapcar #'car (xide-agent--own-tools a)) '("definition" "references" "diagnostics")))
      (should (equal (ask "definition" 'symbol "tax") "src/shop.toy:1\n     1\tdef tax\n     2\t  sum"))
      (should (equal (ask "diagnostics") "src/shop.toy: nothing wrong")))))

(ert-deftest xide-test-code-diagnostics ()
  "What is wrong in the files that the agent has changed, as they are now."
  :tags '(slow)
  (xide-test--with-code nil
    (serve)
    (let ((cart (find-buffer-visiting (expand-file-name "cart.toy" repo)))
          (bad "src/shop.toy: 1 error, 1 warning\n     2\terror: oops is no word [toy 7]\n\t🛒 oops\n     4\twarning: hmm is no word [toy 7]\n\thmm"))
      (should (equal (ask "diagnostics") "You have not edited any file yet.  Name one with `path`."))
      (should (equal (ask "diagnostics" 'path "src/shop.toy") "src/shop.toy: nothing wrong"))
      ;; one that no buffer has open, and one that is
      (edit "src/shop.toy" "def a\n  🛒 oops\n  sum # oops\n  hmm\n")
      (should (equal (ask "diagnostics") bad))
      (edit "cart.toy" "def sum\n  oops\n")
      (should (equal (ask "diagnostics") (concat "cart.toy: 1 error\n     2\terror: oops is no word [toy 7]\n\toops\n" bad)))
      (with-current-buffer cart (should (equal (buffer-string) "def sum\n  oops\n")))
      ;; changed by a command, not with its own tools
      (xide-test--write repo "cart.toy" "def sum\n")
      (should (equal (ask "diagnostics") (concat bad "\ncart.toy: nothing wrong")))
      (xide-test--write repo "src/shop.toy" "def a\n")
      (should (equal (ask "diagnostics") "Nothing wrong in 2 files: cart.toy, src/shop.toy"))
      ;; what broke elsewhere; a file of no interest to the server
      (with-current-buffer (find-file-noselect (expand-file-name "src/more.toy" repo))
        (insert "oops\n")
        (let ((inhibit-message t)) (save-buffer))
        (should (xide-test--wait (lambda () (gethash (file-truename buffer-file-name) xide-code--told))))
        (xide-code--flush (car (xide-code--all))))
      (edit "hello.py" "oops\n")
      (should (xide-test--wait (lambda () (string-search "more.toy (1)" (ask "diagnostics")))))
      (should (equal (ask "diagnostics")
                     "Nothing wrong in 2 files: cart.toy, src/shop.toy\nNo language server for: hello.py\n\nErrors in files that you have not edited: src/more.toy (1)"))
      (should (equal (ask "diagnostics" 'path "hello.py") '(error "No language server for hello.py here: there is toy-server (xide-test-toy)")))
      ;; a folder
      (should (equal (ask "diagnostics" 'path "src") "src/more.toy: 1 error\n     1\terror: oops is no word [toy 7]\n\toops\nsrc/shop.toy: nothing wrong"))
      ;; what you have not saved yet is what the server sees
      (with-current-buffer cart
        (goto-char (point-max))
        (insert "  oops here\n")
        (should (equal (ask "diagnostics" 'path "cart.toy")
                       "cart.toy (as it is in the user's editor, with changes not saved): 1 error\n     2\terror: oops is no word [toy 7]\n\toops here"))
        (should (buffer-modified-p)))
      (let ((opened (heard "textDocument/didOpen")))
        (should (= (heard "textDocument/didClose" (- opened 2)) (- opened 2))))
      (should-not xide-code--open))))

(defun xide-test--code-changes (ask edit repo)
  "ASK what is wrong in an open file of REPO, and in another one.
EDIT and commands change both meanwhile."
  ;; broken, mended by a command, and broken again
  (dolist (file '("cart.toy" "src/shop.toy"))
    (let ((wrong (format "%s: 1 error\n     1\terror: oops is no word [toy 7]\n\toops" file)))
      (should (equal (funcall ask "diagnostics" 'path file) (format "%s: nothing wrong" file)))
      (funcall edit file "oops\n")
      (should (equal (funcall ask "diagnostics" 'path file) wrong))
      (xide-test--write repo file "def sum\n")
      (should (equal (funcall ask "diagnostics" 'path file) (format "%s: nothing wrong" file)))
      (xide-test--write repo file "oops\n")
      (should (equal (funcall ask "diagnostics" 'path file) wrong)))))

;; Each server tells what is wrong in its own way.  (4 seconds: there is no
;; need to wait for the whole time in any of them.)

(ert-deftest xide-test-code-server-tells-once ()
  "A server that tells once, not twice, of a file that is closed and opened again."
  :tags '(slow)
  (require 'xide-code)
  (let ((xide-code-wait 4))
    (xide-test--with-code '(:once t) (serve) (xide-test--code-changes #'ask #'edit repo))))

(ert-deftest xide-test-code-server-is-asked ()
  "A server that tells what is wrong when it is asked, and not by itself."
  :tags '(slow)
  (require 'xide-code)
  (let ((xide-code-wait 4))
    (xide-test--with-code '(:pull t)
      (serve)
      (xide-test--code-changes #'ask #'edit repo)
      (should (> (heard "textDocument/diagnostic") 7)))))

(ert-deftest xide-test-code-server-looks-at-saved-files ()
  "A server that looks at a file when it is saved."
  :tags '(slow)
  (require 'xide-code)
  (let ((xide-code-wait 4))
    (xide-test--with-code '(:saved t)
      (serve)
      (xide-test--code-changes #'ask #'edit repo)
      (should (> (heard "textDocument/didSave") 3)))))

(ert-deftest xide-test-code-server-silent ()
  "One that never says that nothing is wrong: it is not waited for so long again."
  :tags '(slow)
  (require 'xide-code)
  (let ((xide-code-wait 3))
    (xide-test--with-code '(:silent t)
      (serve)
      (let* ((file "src/shop.toy") (clean (concat file ": no errors reported, but not that all is well either (some language servers never say so)"))
             (took (lambda (answer)
                     (let ((from (float-time))) (should (equal (ask "diagnostics" 'path file) answer)) (- (float-time) from)))))
        (should (> (funcall took clean) 3))
        (should (< (funcall took clean) 2))
        (edit file "oops\n")
        (funcall took (concat file ": 1 error\n     1\terror: oops is no word [toy 7]\n\toops"))
        (edit file "def sum\n")
        (should (< (funcall took clean) 2))))))

(ert-deftest xide-test-code-late ()
  "A server that is slow, asleep, at work or gone: Emacs does not wait for it."
  :tags '(slow)
  (xide-test--with-code nil
    (serve)
    (let ((xide-code-wait 1) (server (caar (hash-table-values eglot--servers-by-project)))
          (free (lambda (fn)
                  ;; the longest time in which nothing else could run
                  (let* ((last (float-time)) (most 0)
                         (timer (run-at-time 0 0.01 (lambda () (setq most (max most (- (float-time) last)) last (float-time))))))
                    (unwind-protect (progn (funcall fn) (should (< most 0.4))) (cancel-timer timer))))))
      ;; the code changed while it looked: it is asked again
      (how :fails '(:workspace/symbol 2))
      (should (equal (ask "definition" 'symbol "add") "cart.toy:6\n     6\t  def add\n     7\t    items"))
      (should (= (heard "workspace/symbol") 3))
      ;; no answer: it is told to leave it, and what it says later nobody hears
      (how :late '(:workspace/symbol 1.5))
      (funcall free (lambda ()
                      (should (equal (ask "definition" 'symbol "sum")
                                     "The language server could not look for \"sum\": it has not answered for 1 seconds"))))
      (should (= (heard "$/cancelRequest" 1) 1))
      (let ((said nil))
        (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
          (should-not (xide-test--wait (lambda () said) 1))))
      (how)
      (should (string-prefix-p "cart.toy:2" (ask "definition" 'symbol "sum")))
      ;; it is still reading the project: wait for it, for a while
      (how :busy "Indexing")
      (should (xide-test--wait (lambda () (xide-code--busy (car (xide-code--all))))))
      (run-at-time 0.4 nil (lambda () (how)))
      (should (string-prefix-p "cart.toy:2" (ask "definition" 'symbol "sum")))
      (how :busy "Indexing")
      (should (xide-test--wait (lambda () (xide-code--busy (car (xide-code--all))))))
      (should (string-suffix-p "\n\n(The language server is still at it: Indexing.  It may know more later.)" (ask "definition" 'symbol "sum")))
      (how)
      (should (xide-test--wait (lambda () (not (xide-code--busy (car (xide-code--all)))))))
      ;; asleep, it takes no more than a pipe holds: a file that is bigger would hold Emacs up
      (xide-test--write repo "big.toy" (concat "oops\n" (apply #'concat (make-list 4000 "# a line that says nothing of interest at all\n"))))
      (should (string-prefix-p "big.toy: 1 error" (ask "diagnostics" 'path "big.toy")))
      (how :asleep 2)
      (jsonrpc-notify server :$/nothing nil)
      (should (xide-test--wait (lambda () (= (heard "$/nothing") 1))))
      (funcall free (lambda ()
                      (should (equal (ask "diagnostics" 'path "big.toy") "big.toy: it has not answered for 1 seconds"))))
      (should (xide-test--wait (lambda () (equal (ask "definition" 'symbol "Shop") "src/shop.toy:1\n     1\tclass Shop\n     2\t  def total\n     3\t    Cart sum   # sum again\n     4\t  def 价格\n     5\t    🛒 sum")) 5))
      ;; the turn ends while it looks: nobody gets the answer, and the file is closed
      (how :late '(:textDocument/definition 0.3))
      (let (got)
        (xide-code-call a "definition" '((symbol . "Cart") (path . "src/shop.toy")) (lambda (&rest it) (setq got it)))
        (should (xide-test--wait (lambda () xide-code--open)))
        (cl-incf (xide-agent-gen a))
        (should (xide-test--wait (lambda () (not xide-code--open))))
        (should-not (xide-test--wait (lambda () got) 0.3)))
      (how)
      ;; it dies
      (delete-process (jsonrpc--process server))
      (should (equal (ask "definition" 'symbol "sum") '(error "No language server runs in the user's editor for this project any more"))))))

(ert-deftest xide-test-code-claude-code ()
  "Claude Code uses them over its pipe, without asking you."
  (xide-test--with-code nil
    (xide-test--with-claude
     (let ((steps (lambda ()
                    (with-current-buffer (xide-chat-buffer a)
                      (cl-loop for line in (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n")
                               when (string-match-p "\\`· " line) collect (string-replace "\u00a0" " " line)))))
           (turn (lambda (text)
                   (xide-agent-send a text)
                   (should (xide-test--wait (lambda () (memq (xide-agent-status a) '(done waiting error))) 15))
                   (should (eq (xide-agent-status a) 'done))
                   (xide-agent-last-report a))))
       (xide-chat-buffer a)
       (funcall turn "chat: hi")
       (should-not (member "--mcp-config" (car (last (xide-test--claude-runs log)))))
       (serve)
       (should (equal (funcall turn "mcp:definition {\"symbol\": \"sum\"}") "MCP said: cart.toy:2\n     2\tdef sum\n     3\t  items price"))
       (should (member "--mcp-config" (car (last (xide-test--claude-runs log)))))
       (edit "cart.toy" "def sum\n  oops\n")
       (should (string-search "error: oops is no word" (funcall turn "mcp:diagnostics {}")))
       (should (equal (funcall steps) '("· Find   sum" "· Errors in its changes")))))))

(ert-deftest xide-test-code-not-loaded ()
  "It costs nothing where no language server runs: then it is not even loaded."
  (let ((loaded (lambda (&rest forms)
                  (with-temp-buffer
                    (should (equal 0 (apply #'call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                            "-Q" "--batch" "-L" (file-name-directory (locate-library "xide")) "-l" "xide"
                                            (mapcan (lambda (form) (list "--eval" (prin1-to-string form))) forms))))
                    (car (read-from-string (car (last (split-string (string-trim (buffer-string)) "\n"))))))))
        (say '(princ (format "\n%S" (mapcar #'featurep '(xide-code eglot jsonrpc)))))
        (agent '(let ((xide-data-directory (make-temp-file "xide-data" t)))
                  (xide-agent--tools (xide-agent-create :name "a" :root temporary-file-directory :mode 'edit))))
        (idle '(dolist (timer timer-idle-list) (timer-event-handler timer))))
    (should (equal (funcall loaded agent idle say) '(nil nil nil)))
    ;; where eglot is, it listens from then on
    (should (equal (funcall loaded '(require 'eglot) idle say) '(t t t)))
    (should (equal (funcall loaded '(setq xide-agents-use-language-server nil) '(require 'eglot) agent idle say) '(nil t t)))))

(defvar lsp-session-file)
(defvar lsp-auto-guess-root)
(defvar lsp-enabled-clients)
(defvar lsp-warn-no-matched-clients)
(defvar lsp-enable-suggest-server-download)

(ert-deftest xide-test-code-lsp-mode ()
  "The same with lsp-mode, where that is to be had.
Name its folder and those of what it needs in $EMACSLOADPATH to run this."
  (skip-unless (let ((inhibit-message t) (warning-minimum-level :error))
                 (and (require 'lsp-mode nil t)
                      (dolist (part '(lsp-modeline lsp-diagnostics lsp-completion lsp-lens lsp-headerline lsp-icons) t) (require part nil t)))))
  (xide-test--with-code nil
    (let ((lsp-session-file (make-temp-file "xide-lsp-session")) (lsp-auto-guess-root t) (lsp-enabled-clients '(toy))
          (lsp-warn-no-matched-clients nil) (lsp-enable-suggest-server-download nil) (inhibit-message t)
          (sum "cart.toy:2\n     2\tdef sum\n     3\t  items price") (file (expand-file-name "cart.toy" repo)))
      (should (equal (xide-agent--own-tools a) nil))
      (lsp-register-client (make-lsp-client :new-connection (lsp-stdio-connection (list "python3" (expand-file-name "mock_lsp.py" xide-test--dir)))
                                            :major-modes '(xide-test-toy-mode) :server-id 'toy :language-id "toy"))
      (add-to-list 'lsp-language-id-configuration '(xide-test-toy-mode . "toy"))
      (lsp-workspace-folders-add (directory-file-name repo))
      (with-current-buffer (find-file-noselect file) (lsp))
      (should (xide-test--wait (lambda () (xide-agent--own-tools a))))
      (should (string-search "a language server for this project: toy.  " (xide-code-instructions a)))
      (should (equal (ask "definition" 'symbol "sum") sum))
      (should (equal (ask "definition" 'symbol "sum" 'path "src/shop.toy" 'line 5) sum))
      (should (equal (ask "references" 'symbol "Cart")
                     "2 places in 2 files\n\ncart.toy\n     5\tclass Cart\n\nsrc/shop.toy\n     3\tCart sum   # sum again"))
      (dolist (name '("cart.toy" "src/shop.toy"))
        (should (equal (ask "diagnostics" 'path name) (concat name ": nothing wrong")))
        (edit name "oops\n")
        (should (equal (ask "diagnostics" 'path name) (concat name ": 1 error\n     1\terror: oops is no word [toy 7]\n\toops")))
        (xide-test--write repo name "def sum\n")
        (should (equal (ask "diagnostics" 'path name) (concat name ": nothing wrong"))))
      (let ((xide-code-wait 1))
        (how :late '(:workspace/symbol 1.5))
        (should (equal (ask "definition" 'symbol "sum") "The language server could not look for \"sum\": it has not answered for 1 seconds"))
        (should (= (heard "$/cancelRequest" 1) 1)))
      (should-not xide-code--open)
      (let ((opened (heard "textDocument/didOpen")))
        (should (= (heard "textDocument/didClose" (1- opened)) (1- opened)))))))

;;;; A usage limit of your plan

(defmacro xide-test--with-limit (&rest body)
  "BODY as in `xide-test--with-background', where your plan has its limits.
\(limited SECONDS KIND MODEL) reaches the one called KIND, which is reset in
so many seconds (nil: nobody knows), for MODEL or for all, and (freed)
resets it.  (said AGENT) is what you and its model said, (told AGENT) what
its chat says of limits, the last one first.  (held AGENT) waits until AGENT
waits, (over AGENT) until its turn is over, and returns its status."
  `(xide-test--with-background
    (let* ((file (make-temp-name (expand-file-name "xide-limit" temporary-file-directory)))
           (process-environment (cons (concat "XIDE_MOCK_LIMIT=" file) process-environment))
           (xide-agent--limit-margin 0.1) (told nil)
           (xide-agent-event-functions
            (cons (lambda (agent event &rest args)
                    (when (and (eq event 'info) (string-match-p "limit\\|again" (car args))) (push (cons agent (car args)) told)))
                  xide-agent-event-functions)))
      (cl-flet* ((limited (seconds &optional kind model)
                   (write-region (format "%s %s %s" (if seconds (+ (floor (float-time)) seconds) "-") (or kind "five_hour") (or model ""))
                                 nil file nil 'quiet))
                 (freed () (delete-file file))
                 (said (&optional agent)
                   (mapcar (lambda (m) (plist-get m :text))
                           (seq-filter (lambda (m) (memq (plist-get m :role) '(user assistant))) (xide-agent-messages (or agent a)))))
                 (told (&optional agent) (mapcar #'cdr (seq-filter (lambda (x) (eq (car x) (or agent a))) told)))
                 (held (&optional agent) (until (lambda () (xide-agent-held-until (or agent a)))))
                 (over (&optional agent)
                   (until (lambda () (not (memq (xide-agent-status (or agent a)) '(working waiting)))))
                   (xide-agent-status (or agent a)))
                 (more (name &optional model)
                   (xide-agent-create :name name :root repo :provider 'claude-code :model (or model "default") :mode 'edit)))
        (ignore #'limited #'freed #'said #'told #'held #'over #'more)
        (unwind-protect (progn ,@body)
          (mapc #'xide-agent--net-clear xide--agents)
          (when (file-exists-p file) (freed)))))))

(ert-deftest xide-test-limit-resume ()
  "At a usage limit the turn waits until it is reset, then carries on by
itself, in the same session.  Meanwhile nothing runs and nothing moves."
  :tags '(slow)
  (xide-test--with-limit
   (limited 3)
   (xide-agent-send a "chat: write the report")
   (held)
   (let* ((until (xide-agent-held-until a)) (when (xide-format-when until)) (xide--layout-active t))
     (should (eq (xide-agent-status a) 'working))
     (should (equal (told) (list (format "You've hit your 5-hour limit: this turn carries on by itself %s (C-c C-r: try now)" when))))
     ;; the chat says so, with a sign that stands still, and the phone
     (should (string-match-p (format "◷ resumes %s · usage limit\n" when) (says)))
     (should-not (with-current-buffer (xide-chat-buffer a) (text-property-any (point-min) (point-max) 'xide-spin t)))
     (should (eq (xide-chat--offers a) 'try))
     (should (equal (plist-get (xide-remote--agent a) :held) until))
     (should (equal (xide-lead--status a) (concat "working, but the user's plan is at its usage limit: it carries on by itself " when)))
     ;; no program is left, no clock turns, nobody looks for the network
     (until (lambda () (not (process-live-p (xide-agent-proc a)))))
     (should-not (xide--busy-p))
     (xide-net--watch-tick)
     (should-not xide-net--watch)
     (freed)
     (should (eq (over) 'done))
     (should (<= until (float-time))))
   (should (equal (said) '("chat: write the report" "Picked up where I left off (turn 2)")))
   (should (equal (car (told)) "The usage limit is reset: continuing"))
   (should-not (string-search "· usage limit" (says)))
   (should-not (xide-agent-net a))
   (should (eq (plist-get (xide-remote--agent a) :held) :null))
   (should (equal (cadr (member "--resume" (nth 1 (xide-test--claude-runs log)))) (xide-agent-session a)))
   ;; an older Claude Code has only its words for it
   (let ((process-environment (cons "XIDE_MOCK_OLD=1" process-environment)))
     (limited 1000)
     (xide-agent-send a "chat: and the next")
     (held)
     (freed)
     (should (xide-agent-try-now a))
     (should (eq (over) 'done)))))

(ert-deftest xide-test-limit-try-now ()
  "You need not wait for the time: a message of yours tries at once, and so
does the key that carries on with what was stopped."
  (xide-test--with-limit
   (let ((runs (lambda () (length (xide-test--claude-runs log)))))
     (limited 1000)
     (xide-agent-send a "chat: one")
     (held)
     ;; a report is no message of yours
     (xide-agent-send a "chat: a report" t)
     (should (xide-agent-held-until a))
     (should (= (funcall runs) 1))
     (xide-agent-send a "chat: two")
     (should (equal (car (told)) "Trying again"))
     (held)
     (should (= (funcall runs) 2))
     (xide-resume a)
     (should-not (xide-agent-held-until a))
     (held)
     (should (= (funcall runs) 3))
     ;; that is not what `xide-limit-resumes' counts
     (should (= (xide-agent-holds a) 0))
     (freed)
     (xide-resume a)
     (should (eq (over) 'done))
     (until (lambda () (= (length (said)) 6)))
     (should (equal (said) '("chat: one" "Picked up where I left off (turn 4)" "chat: a report" "turn 5 of this session"
                             "chat: two" "turn 6 of this session"))))))

(ert-deftest xide-test-limit-others ()
  "Once one agent has an answer, those that wait for the same limit go on.
What another model answers says nothing about an Opus limit."
  (xide-test--with-limit
   (let ((b (more "b")) (c (more "c" "opus")) (d (more "d" "opus")))
     (limited 1000 "seven_day_opus" "opus")
     (dolist (agent (list c d)) (xide-agent-send agent "chat: hello") (held agent))
     (should (string-prefix-p "You've hit your Opus limit: this turn carries on" (car (told c))))
     (limited 1000)
     (dolist (agent (list a b)) (xide-agent-send agent "chat: hello") (held agent))
     ;; by themselves they would go on one after the other
     (should (= 2 (round (apply #'- (mapcar (lambda (agent) (float-time (timer--time (plist-get (xide-agent-net agent) :timer))))
                                            (list b a))))))
     (limited 1000 "seven_day_opus" "opus")
     (xide-resume a)
     (should (eq (over a) 'done))
     (should (eq (over b) 'done))
     (should (equal (car (told b)) "The usage limit is reset: continuing"))
     (should (and (xide-agent-held-until c) (xide-agent-held-until d)))
     ;; another model: it goes on at once, and alone
     (xide-agent-set-model c 'claude-code "sonnet")
     (should (eq (over c) 'done))
     (should (equal (xide-test--claude-model log) "sonnet"))
     (xide-test--wait #'ignore 0.3)
     (should (xide-agent-held-until d))
     (should (= (length (told d)) 1)))))

(defun xide-test--claude-model (log)
  "The model that the last CLI in LOG was started with."
  (cadr (member "--model" (car (last (xide-test--claude-runs log))))))

(ert-deftest xide-test-limit-ends-the-turn ()
  "No time, more than a day, or too often: the turn ends with what Claude Code says."
  (xide-test--with-limit
   (let ((ends (lambda (says)
                 (xide-agent-send a "chat: hello")
                 (should (eq (over) 'error))
                 (should (string-match-p (concat "\\`" says) (xide-agent-detail a)))
                 (should-not (xide-agent-net a)))))
     (limited nil)
     (funcall ends "You've hit your 5-hour limit\\'")
     (limited (* 25 3600) "seven_day")
     (funcall ends "You've hit your weekly limit · resets ")
     (limited 1000)
     (let ((xide-limit-resumes 0)) (funcall ends "You've hit your 5-hour limit · resets "))
     ;; three times by itself; what you have it try is not counted
     (xide-agent-send a "chat: hello")
     (held)
     (xide-resume a)
     (dotimes (n 3)
       (held)
       (should (= (xide-agent-holds a) n))
       (xide-agent--limit-over a (xide-agent-gen a)))
     (should (eq (over) 'error))
     ;; and `T' goes on from there, with its times anew
     (xide-resume a)
     (held)
     (should (= (xide-agent-holds a) 0)))))

(ert-deftest xide-test-limit-stop ()
  "A stop ends the waiting; where the clock is ahead, it waits a little longer."
  (xide-test--with-limit
   (limited 1)
   (xide-agent-send a "chat: hello")
   (held)
   (let ((timer (plist-get (xide-agent-net a) :timer)))
     (should (memq timer timer-list))
     (xide-agent-stop a)
     (should-not (memq timer timer-list)))
   (freed)
   (should (eq (xide-agent-status a) 'stopped))
   (should-not (xide-agent-net a))
   (xide-test--wait #'ignore 1.5)
   (should (equal (said) '("chat: hello")))
   ;; reset, by the clock here, and refused all the same
   (limited -5)
   (xide-resume a)
   (held)
   (should (< 50 (- (xide-agent-held-until a) (float-time)) 61))
   (xide-agent--limit-over a (xide-agent-gen a))
   (should-not (xide-agent-held-until a))
   (held)
   (should (< 170 (- (xide-agent-held-until a) (float-time)) 181))))

(ert-deftest xide-test-limit-shows ()
  "The fleet, the counts and the map show who waits for a limit, and until
when; where nobody is at work, nothing turns."
  (xide-test--with-missions
   (let* ((new (lambda (name &rest more) (apply #'xide-agent-create :name name :root repo :home repo :provider 'claude-code :mode 'edit more)))
          (until (+ (float-time) 7200)) (clock (xide-format-clock until)) (when (xide-format-when until))
          (hold (lambda (a) (setf (xide-agent-status a) 'working (xide-agent-net a) (list :until until :limit "five_hour"))))
          (a (funcall new "release")) (b (funcall new "web"))
          (review (funcall new "web/review" :parent (xide-agent-id b) :role 'review))
          (p (xide-test--mission repo "shop" '("01" "login") '("02" "logout")))
          (turns (lambda () (text-property-any (point-min) (point-max) 'xide-spin t)))
          (shown (lambda (cols draw &rest args)
                   (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) cols)))
                     (with-temp-buffer
                       (apply draw args)
                       (should-not (funcall turns))
                       (xide-agent-flat (replace-regexp-in-string "[│┃]" " " (buffer-substring-no-properties (point-min) (point-max)))))))))
     (xide-mission-build p)
     (mapc hold (list a review (xide-agent-by-id (xide-test--item p "01" :agent)) (xide-agent-by-id (xide-test--item p "02" :agent))))
     ;; (nothing ticks: a time on a card would stand still)
     (dolist (agent xide--agents) (setf (xide-agent-turn-start agent) (- (float-time) 7000) (xide-agent-updated agent) (- (float-time) 7000)))
     (setf (xide-agent-status b) 'done
           (xide-agent-pipeline b) (list :stages '(((review))) :pos 0 :status 'running))
     (dolist (cols '(34 46 60))
       (let ((card (funcall shown cols #'xide-list--cockpit-card a nil)))
         (should (string-search "◷ LIMIT" card))
         (should (string-search (concat "◷ resumes " when) card))
         (should-not (string-search "1h56m" card)))
       (should (string-match-p (format "[Rr][Ee][Vv][Ii][Ee][Ww] +◷ %s" clock) (funcall shown cols #'xide-list--cockpit-card b nil)))
       (let ((card (funcall shown cols #'xide-list--cockpit-card p nil)))
         (should (string-search "◷ LIMIT" card))
         (should (string-search "BUILD 0/2 ◷" card))
         (should (string-match-p (format "01 login.* ◷ %s.*02 logout.* ◷ %s" clock clock) card))
         (should-not (string-search "1h56m" card)))
       (should (string-match-p (format "◷ release until %s ·" clock) (funcall shown cols #'xide-list--row a)))
       (should (string-match-p "web R◷ .*1h56m" (funcall shown cols #'xide-list--row b)))
       (should (string-match-p (concat "◷ mission-shop BUILD 0/2 *" (if (> cols 40) (concat "until " clock " *") "") "\\'")
                               (funcall shown cols #'xide-list--row p)))
       (let ((xide-style 'cockpit)) (should (string-search "0 running · 0 waiting · 4 held" (funcall shown cols #'xide-list--render))))
       (let ((xide-style 'classic)) (should (string-search "⚙ 0 ◷ 4 ◉ 0 ✓ 2" (funcall shown cols #'xide-list--render)))))
     (should (equal (substring-no-properties (xide-mode-line)) " AI[◷4]"))
     (should (string-match-p " ◷ 4" (funcall shown 160 #'xide-hud--render)))
     ;; one of the mission is at work again
     (setf (xide-agent-net (xide-agent-by-id (xide-test--item p "01" :agent))) nil)
     (let ((xide-style 'cockpit))
       (with-temp-buffer (xide-list--cockpit-card p nil)
                         (should (string-match-p " BUILDING" (buffer-string)))
                         (should (text-property-any (point-min) (point-max) 'xide-spin t))))
     (should (equal (substring-no-properties (xide-mode-line)) " AI[⚙1 ◷3]"))
     ;; the key for the mission has one of them see whether it is reset
     (let (tried)
       (cl-letf (((symbol-function 'xide-agent--limit-try) (lambda (agent _why) (push (xide-agent-name agent) tried))))
         (xide-mission-resume p)
         (should (equal tried '("mission-shop/logout")))
         (setq tried nil)
         (xide-resume b)
         (should (equal tried '("web/review"))))))))

(ert-deftest xide-test-limit-quota ()
  "How much of your plan is used, until the limit is reset."
  (let* ((now (float-time)) (xide-cc-account '((loggedIn . t))) (xide--agents nil) (xide--active-agent nil)
         (hud (lambda (five week &optional status)
                (setq xide-cc-quota (list :five-hour (car five) :five-hour-reset (and (cdr five) (+ now (cdr five)))
                                          :seven-day (car week) :seven-day-reset (and (cdr week) (+ now (cdr week)))
                                          :status (or status "allowed") :until (and (cdr five) (+ now (cdr five))) :time now))
                (cl-letf (((symbol-function 'xide-ui-cols) (lambda (&rest _) 200)))
                  (let ((text (with-temp-buffer (xide-hud--render) (xide-agent-flat (buffer-string)))))
                    (and (string-match "5H .*?WK [0-9]+%\\(?: ↻ [^ ]+\\( [0-9:]+\\)?\\)?" text) (match-string 0 text))))))
         (panel (lambda () (with-temp-buffer (xide-models--render) (xide-agent-flat (buffer-string))))))
    (with-temp-buffer
      (should (equal (funcall hud '(0.424 . 3600) '(0.1 . 90000)) "5H 42% WK 10%"))
      (should (equal (funcall hud '(1 . 3600) '(0.3 . 90000) "rejected") (format "5H 100%% ↻ %s WK 30%%" (format-time-string "%H:%M" (+ now 3600)))))
      (should (string-search "✗ limit reached" (funcall panel)))
      (should (equal (funcall hud '(0.5 . 3600) '(1 . 200000) "rejected")
                     (format "5H 50%% WK 100%% ↻ %s" (let ((system-time-locale "C")) (format-time-string "%a %H:%M" (+ now 200000))))))
      ;; it is reset by now: nobody said so, but the time has come
      (should (equal (funcall hud '(1 . -60) '(0.3 . 90000) "rejected") "5H 0% WK 30%"))
      (should-not (string-search "✗ limit reached" (funcall panel)))
      ;; close to it is not at it
      (should (equal (funcall hud '(0.92 . 3600) '(0.3 . 90000) "allowed_warning") "5H 92% WK 30%"))
      (should-not (string-search "limit reached" (funcall panel)))
      (should (equal (funcall hud '(0.42) '(0.1)) "5H 42% WK 10%"))
      (setq xide-cc-quota nil)
      (should-not (string-search "5H" (with-temp-buffer (xide-hud--render) (buffer-string)))))))

(ert-deftest xide-test-format-when ()
  "A time to come, in words."
  (let ((noon (float-time (encode-time '(0 0 12 15 6 2027 nil -1 nil)))) (system-time-locale nil))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) noon)))
      (should (equal (mapcar (lambda (hours) (xide-format-when (+ noon (* 3600 hours)))) '(0.5 2.25 11.9 12 18.75 47 143 144))
                     '("at 12:30" "at 14:15" "at 23:54" "Wed 00:00" "Wed 06:45" "Thu 11:00" "Mon 11:00" "on Jun 21, 12:00")))
      (should (equal (mapcar (lambda (hours) (xide-format-clock (+ noon (* 3600 hours)))) '(2.25 23 24 60))
                     '("14:15" "11:00" "Wed 12:00" "Fri 00:00"))))))

(ert-deftest xide-test-limit-check ()
  "An agent that waits for a limit is not in the way of a check in its folder."
  (xide-test--with-check "echo ran >> \"$LOG\"; cat by-a"
    (let* ((ran (concat hold ".ran")) (b (funcall new "two")))
      (setenv "LOG" ran)
      (begin b "echo b > by-b")
      (xide-agent-send a "write:by-a")
      (until (lambda () (and (eq (xide-agent-status a) 'done) xide-checks)))
      (sit-for 0.2)
      (should-not (file-exists-p ran))
      (should (xide-agent--hold b (+ (float-time) 1000) "five_hour" "You've hit your 5-hour limit"))
      (until (lambda () (file-exists-p ran)))
      (should (eq (over a) 'done))
      (should (xide-agent-held-until b))
      (xide-agent-stop b))))

(ert-deftest xide-test-limit-on-the-phone ()
  "The page says who waits for a limit, and until when, by the phone's clock."
  (skip-unless (executable-find "node"))
  (should (equal (xide-test--page-js
                  '(("const LABEL = " . "const pill = ") ("function kidState(" . "// a row each under") ("function summary()" . "// The dot, "))
                  "const noon = new Date(2027, 5, 15, 12).getTime() / 1000, held = h => ({status: 'working', held: noon + h * 3600});
console.log([2.25, 18.75].map(h => atTime(held(h).held)).join());
const all = [held(2), held(1), {status: 'working', offline: true, held: null}, {status: 'working', held: null}, {status: 'done', held: null}], agents = () => all;
console.log(all.map(a => LABEL[shown(a)]).join());
console.log(kidState(held(1)));
console.log(summary());"
                  "const RealDate = Date;
Date = class extends RealDate { constructor(...a) { super(...(a.length ? a : [2027, 5, 15, 12])); } toLocaleTimeString() { return super.toTimeString().slice(0, 5); } };\n")
                 "at 14:15,tomorrow 06:45
◷ LIMIT,◷ LIMIT,↻ OFFLINE,WORKING,DONE
<span class=\"st-waiting\">◷ 13:00</span>
1 working · 1 offline · 2 held until 13:00
")))

(ert-deftest xide-test-limit-beside-a-command ()
  "Where a command still runs, the turn waits all the same: for a limit, and for the network."
  (xide-test--with-limit
   (let* ((up nil) (probed 0) (asked 0) (wakes (symbol-function 'xide-cc--wakes))
          (xide-net-check-intervals '(0.05)) (process-environment (cons "ANTHROPIC_BASE_URL" process-environment)))
     (cl-letf (((symbol-function 'xide-net-probe) (lambda (_url cb) (cl-incf probed) (run-with-timer 0.01 nil cb up)))
               ((symbol-function 'xide-cc--wakes) (lambda (agent) (cl-incf asked) (funcall wakes agent))))
       (xide-agent-send a "bg:command:build command:server")
       (should (eq (over) 'done))
       (limited 1000)
       (xide-agent-send a "chat: and now")
       (held)
       (xide-test--wait #'ignore 0.5)
       (should (eq (xide-agent-look a) 'held))
       ;; its end wakes the model, which is refused; the server goes on
       (setq asked 0)
       (end "build")
       (until (lambda () (= asked 1)))
       (held)
       (should (= (length (xide-agent-background a)) 1))
       (should (process-live-p (xide-agent-proc a)))
       ;; that is not worth another word
       (should (= (length (told)) 1))
       (freed)
       (xide-resume a)
       (should (eq (over) 'done))
       (should (equal (last (said) 2) '("chat: and now" "Picked up where I left off (turn 3)")))
       ;; a message has it try now, too, and comes after the turn that waits
       (limited 1000)
       (xide-agent-send a "chat: first")
       (held)
       (freed)
       (xide-agent-send a "chat: second")
       (should (eq (over) 'done))
       (should (equal (last (said) 4) '("chat: first" "Picked up where I left off (turn 5)" "chat: second" "turn 6 of this session")))
       (should (= (length (xide-test--claude-runs log)) 1))
       ;; or the limit is reset by then: it hears of the end, and goes on with its turn; so do the others
       (xide-agent-send a "bg:command:more")
       (should (eq (over) 'done))
       (let ((b (more "b")))
         (limited 1000)
         (dolist (agent (list a b)) (xide-agent-send agent "chat: hello") (held agent))
         (freed)
         (end "more")
         (should (eq (over) 'done))
         (should (equal (last (said) 3) '("chat: hello" "Heard of more." "Picked up where I left off (turn 9)")))
         (should-not (xide-agent-net a))
         (should (eq (over b) 'done)))
       (xide-agent-send a "net: once more")
       (until (lambda () (xide-agent-offline-p a)))
       (xide-agent-send a "chat: and then")
       (until (lambda () (> probed 3)))
       (should (eq (xide-agent-look a) 'offline))
       ;; its program goes while it waits: another one carries on
       (delete-process (xide-agent-proc a))
       (xide-test--wait #'ignore 0.2)
       (should (eq (xide-agent-look a) 'offline))
       (setq up t)
       (should (eq (over) 'done))
       (should (equal (mapcar (lambda (s) (replace-regexp-in-string "[0-9]+" "N" s)) (last (said) 4))
                      '("net: once more" "Picked up where I left off (turn N)" "chat: and then" "turn N of this session")))))))
