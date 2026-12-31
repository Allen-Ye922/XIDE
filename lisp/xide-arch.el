;;; xide-arch.el --- Architecture diagram of a project  -*- lexical-binding: t; -*-

;;; Commentary:
;; `D' in the MAP panel asks Claude Code, once, to read the project and
;; describe its architecture: groups of components, the paths each one
;; covers, and how they call each other.  The answer is a JSON graph;
;; every path in it is checked against the project's files (wrong ones
;; are sent back once to be fixed), and the result is kept on disk per
;; repository and commit, so it costs one run until you ask again.
;;
;; The MAP panel lists it with the focused agent's reads and edits laid
;; over the components; `x' draws it (Mermaid, rendered with mmdc when
;; installed), and the phone shows it as a page.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)

(declare-function xide-claude-program "xide-claude-code")
(declare-function xide-render-panel "xide")
(defvar xide-claude-extra-args)

(defcustom xide-arch-model nil
  "Claude Code model that draws architecture diagrams; nil is the CLI's default."
  :group 'xide
  :type '(choice (const :tag "CLI default" nil) string))

(defcustom xide-arch-max-files 1500
  "Files listed to the model; bigger projects are shown as directories."
  :group 'xide
  :type 'integer)

(defcustom xide-arch-timeout 900
  "Seconds one drawing may take before it is stopped."
  :group 'xide
  :type 'integer)

(defcustom xide-arch-mmdc nil
  "Mermaid CLI (mmdc) used to render diagrams; nil searches PATH."
  :group 'xide
  :type '(choice (const :tag "Search PATH" nil) file))

(defvar xide-arch-changed-functions nil
  "Called with ROOT when its diagram, or the drawing of it, changes.")

(defvar xide-arch--cache (make-hash-table :test #'equal)
  "Repository key -> plist (:graph G :commit C :time T :cost USD), or `none'.")
(defvar xide-arch--jobs (make-hash-table :test #'equal)
  "Repository key -> plist (:proc P :start T :root R :tries N :cost USD), or
\(:error MSG) after a failed drawing.")
(defvar xide-arch--keys (make-hash-table :test #'equal) "Root -> repository key.")
(defvar xide-arch--heads (make-hash-table :test #'equal) "Root -> (TIME . HEAD).")
(defvar xide-arch--clock nil "Timer that keeps the drawing's clock going in MAP.")

;;;; Where it is kept

(defun xide-arch--key (root)
  "Key of ROOT's repository: every worktree of one repository shares it."
  (let ((root (file-name-as-directory (expand-file-name root))))
    (or (gethash root xide-arch--keys)
        (puthash root
                 (or (nth 2 (xide--in-git root)) root)
                 xide-arch--keys))))

(defun xide-arch--file (key)
  (xide-data-file (format "arch/%s.eld" (md5 key))))

(defun xide-arch--head (root &optional now)
  "ROOT's HEAD commit as git last told it; nil when it has not.
Git is asked again after 10 seconds, in the background: MAP is being
drawn.  With NOW it is asked at once."
  (let* ((c (gethash root xide-arch--heads)) (head (cdr c)))
    (cond (now (cdr (puthash root (cons (float-time) (xide--git root "rev-parse" "HEAD")) xide-arch--heads)))
          ((or (and c (< (- (float-time) (car c)) 10)) (not (file-directory-p root))) head)
          (t (setq c (puthash root (cons (float-time) head) xide-arch--heads))
             (xide--run '("git" "rev-parse" "HEAD") root
                        (lambda (out code)
                          (let ((said (and (eql code 0) (string-trim out))))
                            (unless (or (equal said head) (not (eq c (gethash root xide-arch--heads))))
                              (setcdr c said)
                              (xide-arch--changed root)))))
             head))))

(defun xide-arch-get (root)
  "The diagram of ROOT's repository: plist (:graph :commit :time :cost), or nil."
  (when root
    (let* ((key (xide-arch--key root))
           (c (gethash key xide-arch--cache)))
      (unless c
        (setq c (puthash key (or (xide-read-sexp (xide-arch--file key)) 'none) xide-arch--cache)))
      (and (consp c) c))))

(defun xide-arch-job (root)
  "The drawing under way, or the error of the last one, for ROOT."
  (and root (gethash (xide-arch--key root) xide-arch--jobs)))

(defun xide-arch--runs-p (job)
  "Non-nil until JOB is drawn or failed: also when one run ended and the
next, which corrects its paths, is about to start."
  (and (plist-get job :proc) (not (plist-get job :error))))

(defun xide-arch-running-p (root)
  "Non-nil while the diagram of ROOT's repository is being drawn."
  (xide-arch--runs-p (xide-arch-job root)))

(defun xide-arch-stale-p (root &optional now)
  "Non-nil when ROOT's HEAD moved since its diagram was drawn.
As far as is known: with NOW, git is asked (see `xide-arch--head')."
  (when-let* ((drawn (plist-get (xide-arch-get root) :commit)) (head (xide-arch--head root now)))
    (not (equal head drawn))))

(defun xide-arch--changed (root)
  (run-hook-with-args 'xide-arch-changed-functions root)
  (xide-invalidate 'map))

;;;; Asking Claude Code

(defun xide-arch--files (root)
  "Files of ROOT, relative."
  (xide--made-now root)
  (let* ((default-directory (file-name-as-directory root))
         (cmd (xide--files-command default-directory))
         (coding-system-for-read (and (member (car cmd) '("git" "find")) 'utf-8-unix)))
    (seq-remove (lambda (p) (string-match-p "\\(?:\\`\\|/\\)node_modules/" p))
                (with-temp-buffer
                  (ignore-errors (apply #'call-process (car cmd) nil '(t nil) nil (cdr cmd)))
                  (xide--files-listed default-directory (buffer-string))))))

(defun xide-arch--listing (files)
  "FILES as the model sees them: all of them, or directories with counts."
  (if (<= (length files) xide-arch-max-files)
      (string-join files "\n")
    (let ((dirs (make-hash-table :test #'equal)) top)
      (dolist (f files)
        (let ((parts (split-string f "/" t)))
          (if (null (cdr parts)) (push f top)
            (let ((d (concat (string-join (seq-take parts (min 3 (1- (length parts)))) "/") "/")))
              (puthash d (1+ (gethash d dirs 0)) dirs)))))
      (concat (format "(%d files; shown as directories, up to three levels, with file counts)\n"
                      (length files))
              (string-join (sort top #'string<) "\n") "\n"
              (mapconcat (lambda (d) (format "%s  (%d)" d (gethash d dirs)))
                         (sort (hash-table-keys dirs) #'string<) "\n")))))

(defconst xide-arch--schema
  "{\"summary\": \"two or three sentences: what the project is and how it is built\",
 \"groups\": [{\"id\": \"core\", \"label\": \"Core\",
             \"components\": [{\"id\": \"agent\", \"label\": \"Agent model\",
                             \"desc\": \"one line: what it does\",
                             \"paths\": [\"src/agent.py\", \"src/agents/\"]}]}],
 \"edges\": [{\"from\": \"agent\", \"to\": \"provider\", \"label\": \"calls\"}]}")

(defun xide-arch--prompt (root files)
  (format "Draw the architecture of the project in the current directory (%s) for a developer who is new to it.

Its files:
%s

Read what you need (the README first, if there is one, then entry points and the main modules) to see how the parts fit together. Do not change anything.

Then answer with only a JSON object, no prose before or after it:
%s

Rules:
- 3 to 7 groups (layers such as interface, core, integrations, storage, tests, build) and 6 to 25 components in all. A component is a part a developer would name; tiny helpers belong to a bigger one.
- Every component has at least one path. A path is one of the files above, or a directory of them written with a trailing slash.
- Ids are lowercase letters, digits and dashes, unique across groups and components.
- Edges go between component ids and are real dependencies you saw in the code (calls, events, data flow). The label is a verb of one to three words.
- XIDE-ARCH"
          (file-name-nondirectory (directory-file-name root))
          (xide-arch--listing files) xide-arch--schema))

(defun xide-arch--args (session)
  (append (list "-p" "--output-format" "json" "--tools" "Read,Glob,Grep"
                "--permission-mode" "default")
          (when xide-arch-model (list "--model" xide-arch-model))
          (when session (list "--resume" session))
          xide-claude-extra-args))

(defun xide-arch-generate (root)
  "Ask Claude Code to draw the architecture of ROOT's project."
  (let* ((key (xide-arch--key root))
         (prog (or (xide-claude-program) (user-error "Claude Code is not installed")))
         (files (or (xide-arch--files root) (user-error "No files in %s" root))))
    (when (xide-arch-running-p root) (user-error "The diagram is being drawn"))
    (puthash key (list :start (float-time) :root root :tries 0 :cost 0 :files files :prog prog)
             xide-arch--jobs)
    (xide-arch--run key nil (xide-arch--prompt root files))
    (unless (timerp xide-arch--clock)
      (setq xide-arch--clock (run-with-timer 1 1 #'xide-arch--tick)))
    (xide-arch--changed root)))

(defun xide-arch--tick ()
  "Redraw MAP while a diagram is being drawn; stop when none is."
  (if (seq-some #'xide-arch--runs-p (hash-table-values xide-arch--jobs))
      (xide-invalidate 'map)
    (cancel-timer xide-arch--clock)
    (setq xide-arch--clock nil)))

(defun xide-arch--run (key session prompt)
  "One Claude Code run for KEY's drawing: PROMPT, in SESSION if non-nil."
  (let* ((job (gethash key xide-arch--jobs))
         (root (plist-get job :root))
         (out (generate-new-buffer " *xide-arch*"))
         (default-directory (file-name-as-directory root))
         (process-environment (seq-remove (lambda (e) (string-prefix-p "CLAUDECODE=" e))
                                          process-environment))
         (proc (make-process
                :name "xide-arch" :buffer out :noquery t :connection-type 'pipe :coding 'utf-8
                :command (cons (plist-get job :prog) (xide-arch--args session))
                :stderr (get-buffer-create " *xide-arch-stderr*")
                :sentinel (lambda (p _e)
                            (unless (process-live-p p)
                              (let ((s (with-current-buffer out (buffer-string))))
                                (kill-buffer out)
                                (when (eq (plist-get (gethash key xide-arch--jobs) :proc) p)
                                  (condition-case err (xide-arch--done key s (process-exit-status p))
                                    (error (xide-arch--fail key (error-message-string err)))))))))))
    (plist-put job :proc proc)
    (plist-put job :tries (1+ (plist-get job :tries)))
    (run-at-time xide-arch-timeout nil
                 (lambda () (when (process-live-p proc)
                              (xide-arch--fail key (format "No answer after %ds" xide-arch-timeout))
                              (delete-process proc))))
    (process-send-string proc prompt)
    (process-send-eof proc)))

(defun xide-arch-cancel (root)
  "Stop drawing ROOT's diagram."
  (let* ((key (xide-arch--key root)) (proc (plist-get (gethash key xide-arch--jobs) :proc)))
    (remhash key xide-arch--jobs)
    (when (process-live-p proc) (delete-process proc))
    (xide-arch--changed root)))

(defun xide-arch--fail (key msg)
  (let ((root (plist-get (gethash key xide-arch--jobs) :root)))
    (puthash key (list :error msg :root root) xide-arch--jobs)
    (message "XIDE: the architecture diagram failed: %s" msg)
    (xide-arch--changed root)))

(defun xide-arch--json-text (s)
  "The JSON object in the model's answer S."
  (let ((a (string-search "{" s)) (b (and (string-match "}[^}]*\\'" s) (match-beginning 0))))
    (and a b (< a b) (substring s a (1+ b)))))

(defun xide-arch--done (key output code)
  "A run for KEY ended with OUTPUT and exit CODE."
  (let* ((job (gethash key xide-arch--jobs))
         (res (ignore-errors (xide-json-decode (string-trim output))))
         (res (if (vectorp res) (seq-find (lambda (x) (equal (alist-get 'type x) "result")) res) res))
         (text (alist-get 'result res)))
    (plist-put job :cost (+ (plist-get job :cost) (or (alist-get 'total_cost_usd res) 0)))
    (cond
     ((or (not (stringp text)) (eq (alist-get 'is_error res) t))
      (xide-arch--fail key (if (stringp text) (xide-truncate text 200)
                             (format "Claude Code exited (%s)%s" code
                                     (let ((e (with-current-buffer (get-buffer-create " *xide-arch-stderr*")
                                                (prog1 (string-trim (buffer-string)) (erase-buffer)))))
                                       (if (string-empty-p e) "" (concat ": " (xide-truncate e 200))))))))
     (t
      (let* ((raw (ignore-errors (xide-json-decode (or (xide-arch--json-text text) ""))))
             (graph (and raw (xide-arch--parse raw)))
             (bad (and graph (xide-arch--check graph (plist-get job :files))))
             (retry (and (< (plist-get job :tries) 2) (alist-get 'session_id res)
                         (or (null graph) bad))))
        (cond
         (retry
          (xide-arch--run key (alist-get 'session_id res)
                          (if graph
                              (format "These paths are not files or directories of the project:\n%s\n\nFix them and answer with the whole JSON object again, nothing else."
                                      (string-join bad "\n"))
                            "That was not a JSON object of the form asked for. Answer with only the JSON object.")))
         ((null graph) (xide-arch--fail key "The answer was not a diagram"))
         (t
          (let ((graph (xide-arch--clean graph (plist-get job :files)))
                (root (plist-get job :root)))
            (if (null (xide-arch-components graph))
                (xide-arch--fail key "No component had a real path")
              (let ((d (list :graph graph :commit (xide-arch--head root t)
                             :time (float-time) :cost (plist-get job :cost)
                             :seconds (round (- (float-time) (plist-get job :start))))))
                (puthash key d xide-arch--cache)
                (xide-write-sexp (xide-arch--file key) d)
                (remhash key xide-arch--jobs)
                (message "XIDE: architecture of %s drawn: %d components%s"
                         (file-name-nondirectory (directory-file-name root))
                         (length (xide-arch-components graph))
                         (if (> (plist-get d :cost) 0.005) (format ", $%.2f" (plist-get d :cost)) ""))
                (xide-arch--changed root)))))))))))

;;;; The graph

(defun xide-arch--str (v) (if (stringp v) (string-trim v) ""))

(defun xide-arch--parse (raw)
  "Graph plist from the model's JSON RAW, or nil when it is not one."
  (let ((groups (alist-get 'groups raw)))
    (when (and (vectorp groups) (> (length groups) 0))
      (list :summary (xide-arch--str (alist-get 'summary raw))
            :groups
            (mapcar (lambda (g)
                      (list :id (xide-arch--str (alist-get 'id g))
                            :label (xide-arch--str (alist-get 'label g))
                            :comps
                            (mapcar (lambda (c)
                                      (list :id (xide-arch--str (alist-get 'id c))
                                            :label (xide-arch--str (alist-get 'label c))
                                            :desc (xide-arch--str (alist-get 'desc c))
                                            :paths (mapcar #'xide-arch--norm
                                                           (seq-filter #'stringp (alist-get 'paths c)))))
                                    (seq-filter #'consp (alist-get 'components g)))))
                    (seq-filter #'consp groups))
            :edges
            (mapcar (lambda (e) (list :from (xide-arch--str (alist-get 'from e))
                                      :to (xide-arch--str (alist-get 'to e))
                                      :label (xide-arch--str (alist-get 'label e))))
                    (seq-filter #'consp (alist-get 'edges raw)))))))

(defun xide-arch--norm (p)
  (replace-regexp-in-string "\\`\\(?:\\./\\|/\\)+" "" (string-trim p)))

(defun xide-arch--path-ok (p files)
  "Non-nil when P is one of FILES or a directory of them (with or without /)."
  (or (member p files)
      (let ((d (if (string-suffix-p "/" p) p (concat p "/"))))
        (seq-some (lambda (f) (string-prefix-p d f)) files))))

(defun xide-arch--check (graph files)
  "Paths of GRAPH that are not in FILES."
  (let (bad)
    (dolist (c (xide-arch-components graph))
      (dolist (p (plist-get c :paths))
        (unless (xide-arch--path-ok p files) (push p bad))))
    (delete-dups (nreverse bad))))

(defun xide-arch--clean (graph files)
  "GRAPH without wrong paths, empty components and groups, or loose edges."
  (let ((seen nil))
    (setq graph
          (plist-put graph :groups
                     (delq nil
                           (mapcar
                            (lambda (g)
                              (let ((comps
                                     (delq nil
                                           (mapcar
                                            (lambda (c)
                                              (let ((paths (mapcar (lambda (p)
                                                                     (if (or (member p files) (string-suffix-p "/" p))
                                                                         p (concat p "/")))
                                                                   (seq-filter (lambda (p) (xide-arch--path-ok p files))
                                                                               (plist-get c :paths)))))
                                                (when (and paths (not (string-empty-p (plist-get c :id)))
                                                           (not (member (plist-get c :id) seen)))
                                                  (push (plist-get c :id) seen)
                                                  (when (string-empty-p (plist-get c :label))
                                                    (plist-put c :label (plist-get c :id)))
                                                  (plist-put c :paths (delete-dups paths)))))
                                            (plist-get g :comps)))))
                                (when comps
                                  (when (string-empty-p (plist-get g :label))
                                    (plist-put g :label (plist-get g :id)))
                                  (plist-put g :comps comps))))
                            (plist-get graph :groups)))))
    (plist-put graph :edges
               (delete-dups
                (seq-filter (lambda (e) (and (member (plist-get e :from) seen) (member (plist-get e :to) seen)
                                             (not (equal (plist-get e :from) (plist-get e :to)))))
                            (plist-get graph :edges))))))

(defun xide-arch-components (graph)
  (apply #'append (mapcar (lambda (g) (plist-get g :comps)) (plist-get graph :groups))))

(defun xide-arch-component (graph id)
  (seq-find (lambda (c) (equal (plist-get c :id) id)) (xide-arch-components graph)))

(defun xide-arch--covers (comp rel)
  "Non-nil when component COMP covers the file REL."
  (seq-some (lambda (p) (if (string-suffix-p "/" p) (string-prefix-p p rel) (equal p rel)))
            (plist-get comp :paths)))

(defun xide-arch-components-of (graph rels)
  "Components of GRAPH that cover any of the files RELS, in diagram order."
  (seq-filter (lambda (c) (seq-some (lambda (r) (xide-arch--covers c r)) rels))
              (xide-arch-components graph)))

(defun xide-arch-heat (comp activity)
  "(EDITED . READ) of COMP from ACTIVITY (see `xide-map--activity')."
  (let ((e 0) (r 0))
    (dolist (p (plist-get comp :paths))
      (let ((a (gethash p activity)))
        (when a (setq e (+ e (car a)) r (+ r (cdr a))))))
    (cons e r)))

(defun xide-arch-outgoing (graph id)
  "(TARGET-COMPONENT . LABEL) of the edges from ID."
  (delq nil (mapcar (lambda (e) (and (equal (plist-get e :from) id)
                                     (cons (xide-arch-component graph (plist-get e :to))
                                           (plist-get e :label))))
                    (plist-get graph :edges))))

;;;; Mermaid

(defun xide-arch--mid (prefix id)
  (concat prefix (replace-regexp-in-string "[^A-Za-z0-9]" "_" id)))

(defun xide-arch--q (s) (replace-regexp-in-string "[\"\n]" "'" (or s "")))

(defun xide-arch-mermaid (graph &optional activity)
  "Mermaid flowchart of GRAPH; components with ACTIVITY are marked."
  (let ((lines (list "flowchart LR")) hot warm)
    (dolist (g (plist-get graph :groups))
      (push (format "  subgraph %s[\"%s\"]" (xide-arch--mid "g_" (plist-get g :id))
                    (xide-arch--q (plist-get g :label)))
            lines)
      (push "    direction TB" lines)
      (dolist (c (plist-get g :comps))
        (let ((id (xide-arch--mid "c_" (plist-get c :id)))
              (h (and activity (xide-arch-heat c activity))))
          (push (format "    %s[\"%s\"]" id (xide-arch--q (plist-get c :label))) lines)
          (cond ((and h (> (car h) 0)) (push id hot))
                ((and h (> (cdr h) 0)) (push id warm)))))
      (push "  end" lines))
    (dolist (e (plist-get graph :edges))
      (push (format "  %s -->%s %s" (xide-arch--mid "c_" (plist-get e :from))
                    (if (string-empty-p (plist-get e :label)) ""
                      (format "|\"%s\"|" (xide-arch--q (plist-get e :label))))
                    (xide-arch--mid "c_" (plist-get e :to)))
            lines))
    (when hot
      (push "  classDef edited fill:#3d2c05,stroke:#f2a93b,stroke-width:2px,color:#ffe3b0" lines)
      (push (format "  class %s edited" (string-join (nreverse hot) ",")) lines))
    (when warm
      (push "  classDef read fill:#0b2f33,stroke:#4fc1c9,color:#c8f3f5" lines)
      (push (format "  class %s read" (string-join (nreverse warm) ",")) lines))
    (string-join (nreverse lines) "\n")))

(defun xide-arch-mmdc ()
  "The Mermaid CLI, or nil."
  (or (and xide-arch-mmdc (file-executable-p xide-arch-mmdc) xide-arch-mmdc)
      (executable-find "mmdc")))

(defun xide-arch-render-svg (root mermaid callback)
  "Render MERMAID for ROOT to an SVG file with mmdc; call CALLBACK with it, or nil."
  (let* ((base (file-name-sans-extension (xide-arch--file (xide-arch--key root))))
         (in (concat base ".mmd")) (svg (concat base ".svg")) (conf (concat base ".json")))
    (with-temp-file in (insert mermaid))
    ;; plain SVG text: Emacs does not draw the HTML labels Mermaid uses by default
    (with-temp-file conf
      (insert "{\"htmlLabels\": false, \"flowchart\": {\"htmlLabels\": false},"
              " \"themeVariables\": {\"fontFamily\": \"sans-serif\"}}"))
    (xide--run (list (xide-arch-mmdc) "-q" "-i" in "-o" svg "-t" "dark" "-b" "transparent" "-c" conf)
               (file-name-directory in)
               (lambda (out code)
                 (if (and (eql code 0) (file-exists-p svg))
                     (progn
                       ;; the last drawing, if shown, goes: this file is new
                       (when-let* ((b (get-file-buffer svg))) (kill-buffer b))
                       (clear-image-cache svg)
                       ;; Mermaid puts each word in its own tspan, the space at its
                       ;; start, and Emacs's SVG renderer drops that space: one
                       ;; tspan per line keeps it
                       (with-temp-file svg
                         (insert-file-contents svg)
                         (while (re-search-forward "</tspan><tspan [^>]*class=\"text-inner-tspan\"[^>]*>" nil t)
                           (replace-match "" t t)))
                       (funcall callback svg))
                   (message "XIDE: mmdc failed: %s" (xide-truncate (string-trim out) 200))
                   (funcall callback nil)))
               120)))

;;;; For the phone

(defun xide-arch-json (root activity features)
  "ROOT's diagram for the phone, with ACTIVITY and FEATURES laid over it."
  (let* ((d (xide-arch-get root))
         (job (xide-arch-job root))
         (graph (plist-get d :graph))
         (name (lambda (id) (plist-get (xide-arch-component graph id) :label))))
    (list :project (file-name-nondirectory (directory-file-name root))
          :running (if (xide-arch-running-p root) t :false)
          :started (or (and (xide-arch-running-p root) (plist-get job :start)) :null)
          :error (or (plist-get job :error) :null)
          :drawn (if d t :false)
          :stale (if (xide-arch-stale-p root) t :false)
          :time (or (plist-get d :time) :null)
          :cost (or (plist-get d :cost) 0)
          :commit (or (and (plist-get d :commit) (substring (plist-get d :commit) 0 7)) :null)
          :summary (or (plist-get graph :summary) "")
          :groups
          (vconcat
           (mapcar (lambda (g)
                     (list :label (plist-get g :label)
                           :comps
                           (vconcat
                            (mapcar (lambda (c)
                                      (let ((h (xide-arch-heat c activity)))
                                        (list :id (plist-get c :id) :label (plist-get c :label)
                                              :desc (plist-get c :desc)
                                              :paths (vconcat (plist-get c :paths))
                                              :edits (car h) :reads (cdr h)
                                              :to (vconcat
                                                   (mapcar (lambda (e) (list :id (plist-get e :to)
                                                                             :label (funcall name (plist-get e :to))
                                                                             :how (plist-get e :label)))
                                                           (seq-filter (lambda (e) (equal (plist-get e :from) (plist-get c :id)))
                                                                       (plist-get graph :edges)))))))
                                    (plist-get g :comps)))))
                   (and graph (plist-get graph :groups))))
          :features
          (vconcat
           (and graph
                (mapcar (lambda (f) (list :name (car f)
                                          :comps (vconcat (mapcar (lambda (c) (plist-get c :label))
                                                                  (xide-arch-components-of graph (cdr f))))))
                        features))))))

(provide 'xide-arch)
;;; xide-arch.el ends here
