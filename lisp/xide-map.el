;;; xide-map.el --- Project topology + agent change graph  -*- lexical-binding: t; -*-

;;; Commentary:
;; Three views of the focused agent in one panel:
;;
;;   ◎ LOCK          where the agent is right now (file › symbol)
;;   FEATURE GRAPH   feature -> files -> symbols.  Features are the
;;                   `purpose' labels the model attaches to every edit;
;;                   symbols are the enclosing definitions of edited lines.
;;   TOPOLOGY        the whole project tree (git ls-files, cached, built
;;                   lazily); directories with agent activity auto-expand
;;                   and carry ●edited / ○read heat counters.
;;
;; `x' exports the feature graph as Mermaid, `u' finds usages of a
;; changed symbol across the project.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)
(require 'xide-float)
(require 'xide-arch)

(declare-function xide-display-main "xide")
(declare-function xide-git-data "xide-git")
(declare-function xide-git--freshen "xide-git")
(declare-function image-transform-fit-both "image-mode")

(defcustom xide-map-max-files-per-dir 300
  "Files listed per expanded directory before truncating."
  :group 'xide
  :type 'integer)

(defcustom xide-map-ignore-regexp "\\(?:\\`\\|/\\)\\(?:node_modules\\|\\.git\\|dist\\|build\\|target\\|__pycache__\\|\\.venv\\)/"
  "Paths matching this are left out of the tree for non-git projects."
  :group 'xide
  :type 'regexp)

(defvar xide-map--files (make-hash-table :test #'equal)
  "Root -> plist (:tree NODE :git STATE), what git said when its files were listed.")
(defvar xide-map--loading (make-hash-table :test #'equal)
  "Root -> non-nil while its files are listed: `again' when some came meanwhile.")
(defvar xide-map--open (make-hash-table :test #'equal)
  "\"ROOT\\0DIR\" -> `open' or `closed' (explicit user choice).")

(defvar xide-map-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "TAB") #'xide-map-toggle)
    (define-key m (kbd "<tab>") #'xide-map-toggle)
    (define-key m (kbd "RET") #'xide-map-visit)
    (define-key m [mouse-1] #'xide-map-mouse-visit)
    (define-key m (kbd "u") #'xide-map-find-usages)
    (define-key m (kbd "c") #'xide-map-collapse-all)
    (define-key m (kbd "x") #'xide-map-export-mermaid)
    (define-key m (kbd "g") #'xide-map-refresh)
    ;; not A: that makes a subagent everywhere
    (define-key m (kbd "D") #'xide-map-arch-draw)
    m))

(define-derived-mode xide-map-mode special-mode "XIDE-Map"
  "Project topology and agent changes.
\\{xide-map-mode-map}"
  (xide-ui-setup-buffer)
  (setq-local mode-line-format (xide-ui-mode-line))
  (xide-ui-title-bar
   '(:eval (xide-ui-panel-header
            'map "MAP" 'magenta
            (let ((a (xide-active-agent)))
              (and a (xide-p (file-name-nondirectory (directory-file-name (xide-agent-root a)))
                             'dim)))))))

;;;; File tree

;; A project may have tens of thousands of files, and few of its folders
;; are open: what is in a folder is made out when it is drawn.

(cl-defstruct (xide-map--node (:copier nil))
  "A folder with COUNT files below it.
Until `xide-map--look-in' they are PATHS, as seen from the project's
folder; what is in this one begins at START in them.  Then they are DIRS,
a sorted alist (NAME . NODE), and FILES, their sorted names."
  (start 0) paths (count 0) dirs files)

(defun xide-map--look-in (node)
  "Make out what is in the folder NODE, once; return NODE."
  (when (xide-map--node-paths node)
    (let ((start (xide-map--node-start node)) (dirs (make-hash-table :test #'equal)) files)
      (dolist (p (xide-map--node-paths node))
        (let ((end (string-search "/" p start)))
          ;; (a repository within this one comes as "NAME/")
          (if (or (null end) (= (1+ end) (length p))) (push (substring p start end) files)
            (let* ((name (substring p start end))
                   (d (or (gethash name dirs)
                          (puthash name (make-xide-map--node :start (1+ end)) dirs))))
              (push p (xide-map--node-paths d))
              (cl-incf (xide-map--node-count d))))))
      (setf (xide-map--node-paths node) nil
            (xide-map--node-files node) (sort files #'string<)
            (xide-map--node-dirs node)
            (mapcar (lambda (d) (cons d (gethash d dirs))) (sort (hash-table-keys dirs) #'string<)))))
  node)

(defun xide-map--git-state (root)
  "What git says of files that came or went in ROOT, to see that some did."
  (let ((data (and (fboundp 'xide-git-data) (xide-git-data root))))
    (list (plist-get data :branch)
          (nth 1 (seq-find #'cdr (plist-get data :log)))
          (delq nil (mapcar (lambda (f) (and (string-match-p "[?ADR]" (plist-get f :xy))
                                             (plist-get f :path)))
                            (plist-get data :files))))))

(defun xide-map-load (root &optional force)
  "Load the file list of ROOT asynchronously (cached unless FORCE)."
  (when (and root (or force (not (gethash root xide-map--files)))
             (not (gethash root xide-map--loading))
             (file-directory-p root) (not (xide--making root)))
    (puthash root t xide-map--loading)
    (let ((state (xide-map--git-state root)))
      (xide--run (xide--files-command root) root
                 (lambda (out _c)
                   (when (eq (gethash root xide-map--loading) 'again) (setq state 'old))
                   (remhash root xide-map--loading)
                   (let* ((paths (xide--files-listed root out))
                          (paths (if (xide--git-repo-p root) paths
                                   (seq-remove (lambda (p) (string-match-p xide-map-ignore-regexp p))
                                               paths))))
                     (puthash root (list :tree (make-xide-map--node :paths paths :count (length paths))
                                         :git state)
                              xide-map--files)
                     (xide-invalidate 'map)))
                 60))))

(defun xide-map--list-anew (root)
  "ROOT has a new file: its files are listed again when its tree is drawn next."
  (when-let* ((data (gethash root xide-map--files))) (plist-put data :git 'old))
  (when (gethash root xide-map--loading) (puthash root 'again xide-map--loading)))

;;;; Agent activity aggregation

(defun xide-map--activity (agent)
  "Hash DIR-OR-FILE -> (EDITED . READ) for AGENT, including ancestors."
  (let ((h (make-hash-table :test #'equal)))
    (when agent
      (maphash
       (lambda (rel pl)
         (let ((edited (if (plist-get pl :edits) 1 0))
               (read (if (and (not (plist-get pl :edits)) (plist-get pl :reads)) 1 0))
               (parts (split-string rel "/" t))
               (prefix ""))
           (puthash rel (cons edited read) h)
           (while (cdr parts)
             (setq prefix (concat prefix (car parts) "/"))
             (let ((c (gethash prefix h '(0 . 0))))
               (puthash prefix (cons (+ (car c) edited) (+ (cdr c) read)) h))
             (setq parts (cdr parts)))))
       (xide-agent-touched agent)))
    h))

(defun xide-map--dir-open-p (root dir activity)
  "Whether DIR (with trailing slash) of ROOT is expanded."
  (pcase (gethash (concat root "\0" dir) xide-map--open)
    ('open t)
    ('closed nil)
    (_ (and (gethash dir activity) t))))

(defun xide-map--file-symbols (pl)
  "Distinct symbols touched by the edit records in PL."
  (delete-dups (apply #'append (mapcar (lambda (e) (plist-get e :symbols))
                                       (plist-get pl :edits)))))

;;;; Rendering

(defun xide-map--heat (act)
  "Heat counters string for ACT (EDITED . READ)."
  (concat (if (and act (> (car act) 0)) (xide-p (format " ●%d" (car act)) 'amber) "")
          (if (and act (> (cdr act) 0)) (xide-p (format " ○%d" (cdr act)) 'cyan) "")))

(defun xide-map--insert-tree (root node dir prefix agent activity)
  "Insert NODE (directory DIR) of ROOT; PREFIX is the connector column."
  (let* ((files (xide-map--node-files (xide-map--look-in node)))
         (shown-files (seq-take files xide-map-max-files-per-dir))
         (more (- (length files) (length shown-files)))
         (entries (append (mapcar (lambda (d) (cons 'dir d)) (xide-map--node-dirs node))
                          (mapcar (lambda (f) (cons 'file f)) shown-files)
                          (when (> more 0) (list (cons 'more more)))))
         (touched (and agent (xide-agent-touched agent)))
         (focus (and agent (xide-agent-focus agent)))
         (working (and agent (eq (xide-agent-status agent) 'working)))
         (room (- (xide-ui-width) 5 (string-width prefix))) ; what the lines of the tree leave
         (branch (concat " " (xide-p (concat prefix "├─") 'faint)))
         (end (concat " " (xide-p (concat prefix "└─") 'faint)))
         (n (length entries)) (i 0))
    (dolist (e entries)
      (setq i (1+ i))
      (let* ((last (= i n)) (conn (if last end branch)))
        ;; (each row is put in at one go: every piece of its own takes time, and there are many)
        (pcase (car e)
          ('dir
           (let* ((d (cadr e))
                  (child (cddr e))
                  (path (concat dir d "/"))
                  (open (xide-map--dir-open-p root path activity))
                  (act (gethash path activity))
                  (after (concat (xide-p (format " %d" (xide-map--node-count child)) 'faint)
                                 (xide-map--heat act)
                                 (if (and focus (string-prefix-p path focus))
                                     (xide-p " ◂" (if working (xide-pulse 'amber 'red 10) 'amber))
                                   "")
                                 "\n")))
             (insert (propertize (concat conn (xide-p (if open "▾ " "▸ ") (if act 'magenta 'violet))
                                         (xide-p (concat (xide-truncate-path d (max 6 (- room (length after)))) "/")
                                                 (if act 'fg 'violet) :weight (if act 'bold 'normal))
                                         after)
                                 'xide-map-dir path 'mouse-face (xide-hover)))
             (when open
               (xide-map--insert-tree root child path (concat prefix (if last "  " "│ "))
                                      agent activity))))
          ('file
           (let* ((f (cdr e))
                  (path (concat dir f))
                  (pl (and touched (gethash path touched)))
                  (edited (plist-get pl :edits))
                  (here (equal path focus))
                  (room (if here (- room 2) room))
                  (name (xide-truncate-path f (max 8 room)))
                  (syms (and edited (xide-map--file-symbols pl)))
                  (left (if syms (- room (xide-path-cols name)) 0)))
             (insert (propertize (concat conn
                                         (cond (edited (xide-p "● " 'amber))
                                               (pl (xide-p "○ " 'cyan))
                                               (t (xide-p "─ " 'faint)))
                                         (xide-p name (cond (edited 'amber) (pl 'cyan) (t 'dim))
                                                 :weight (if edited 'bold 'normal))
                                         (and (> left 6)
                                              (xide-p (xide-truncate
                                                       (concat " ƒ " (string-join (seq-take syms 3) " ")) left)
                                                      'violet))
                                         (and here (xide-p " ◂" (if working (xide-pulse 'amber 'red 10) 'amber)
                                                           :weight 'bold))
                                         "\n")
                                 'xide-map-file path 'mouse-face (xide-hover)))))
          ('more
           (insert conn (xide-p (format "… %d more" (cdr e)) 'faint) "\n")))))))

(defun xide-map--summary ()
  "One-line summary while folded."
  (when-let* ((agent (xide-active-agent)))
    (let ((focus (xide-agent-focus agent)))
      (insert " " (xide-p "◎ " (if (eq (xide-agent-status agent) 'working)
                                   (xide-pulse 'amber 'red 10) 'cyan))
              (xide-p (or focus "no target") (if focus 'fg 'dim) :weight 'bold)
              (xide-p (concat "  ◆" (xide-count (length (xide-agent-features agent)) "feature")) 'magenta)))))

(defun xide-map--render ()
  "Render the project map."
  (let* ((agent (xide-active-agent))
         (root (and agent (xide-agent-root agent)))
         (data (and root (gethash root xide-map--files)))
         (activity (xide-map--activity agent)))
    (when (and root (fboundp 'xide-git--freshen)) (xide-git--freshen root))
    (if (null agent)
        (insert "\n" (xide-p "   no focused agent\n" 'dim))
      ;; Lock-on: where the agent works now.
      (let ((focus (xide-agent-focus agent))
            (working (eq (xide-agent-status agent) 'working)))
        (insert "\n")
        (if (not focus)
            (insert " " (xide-p "◎ LOCK" 'faint :weight 'bold) (xide-p "  no target yet\n" 'dim))
          (let* ((pl (gethash focus (xide-agent-touched agent)))
                 (last-edit (car (last (plist-get pl :edits))))
                 (sym (if-let* ((sym (car (plist-get last-edit :symbols)))) (concat " › ƒ " sym) ""))
                 (room (- (xide-ui-width) 9))
                 (sym (if (<= (+ 2 (string-width (file-name-nondirectory focus)) (string-width sym)) room) sym ""))
                 (shown (xide-truncate-path focus (- room (string-width sym))))
                 (s (point)))
            (insert " " (xide-p "◎ LOCK" (if working (xide-pulse 'amber 'red 10) 'cyan) :weight 'bold)
                    "  " (xide-p (or (file-name-directory shown) "") 'dim)
                    (xide-p (file-name-nondirectory shown) 'fg :weight 'bold)
                    (xide-p sym 'violet) "\n")
            (add-text-properties s (point) `(xide-map-file ,focus mouse-face ,(xide-hover))))))
      ;; Feature graph.
      (let ((features (xide-agent-features agent))
            (numstat (and (fboundp 'xide-git-data)
                          (plist-get (xide-git-data root) :numstat))))
        (xide-section "FEATURE GRAPH" 'magenta (format "%d" (length features)))
        (if (null features)
            (insert (xide-p "   no changes yet\n" 'dim))
          (dolist (feat features)
            (let ((count (concat "  " (xide-count (length (cdr feat)) "file"))))
              (insert " " (xide-p "◆ " 'magenta)
                      (xide-p (xide-truncate (car feat) (max 10 (- (xide-ui-width) 3 (length count)))) 'magenta :weight 'bold)
                      (xide-p count 'faint) "\n"))
            (when-let* ((graph (plist-get (xide-arch-get root) :graph))
                        (comps (xide-arch-components-of graph (cdr feat))))
              (insert "  " (xide-p "┃ ⬡ " 'magenta)
                      (xide-p (xide-truncate (mapconcat (lambda (c) (plist-get c :label)) comps " · ")
                                             (max 10 (- (xide-ui-width) 8)))
                              'cyan)
                      "\n"))
            (let ((n (length (cdr feat))) (i 0))
              (dolist (rel (cdr feat))
                (setq i (1+ i))
                (let* ((last (= i n))
                       (pl (gethash rel (xide-agent-touched agent)))
                       (edits (seq-filter (lambda (e) (equal (or (plist-get e :purpose) "unlabeled")
                                                             (car feat)))
                                          (plist-get pl :edits)))
                       (syms (delete-dups (apply #'append (mapcar (lambda (e) (plist-get e :symbols))
                                                                  edits))))
                       (ns (and numstat (gethash rel numstat)))
                       (new (if (seq-some (lambda (e) (plist-get e :new)) edits)
                                (concat " " (xide-chip "NEW" 'bg 'lime)) ""))
                       ;; (the counts at the right edge, a column before its end)
                       (end (if ns (+ 4 (length (car ns)) (length (cdr ns))) 5))
                       (s (point)))
                  (insert "  " (xide-p (if last "┗━▶ " "┣━▶ ") 'magenta)
                          (xide-p (xide-truncate-path rel (max 8 (- (xide-ui-width) 7 (string-width new) end)))
                                  'amber :weight 'bold)
                          new
                          (if ns
                              (concat (xide-align end t)
                                      (xide-p (format "+%s" (car ns)) 'lime)
                                      (xide-p (format " −%s" (cdr ns)) 'red))
                            (xide-p (format "  ×%d" (length edits)) 'dim))
                          "\n")
                  (when syms
                    (insert "  " (xide-p (if last "    " "┃   ") 'magenta)
                            (xide-p "ƒ " 'violet)
                            (xide-p (xide-truncate (string-join (seq-take syms 6) ", ") (- (xide-ui-width) 8)) 'violet)
                            "\n"))
                  (add-text-properties s (point)
                                       `(xide-map-file ,rel xide-map-line ,(plist-get (car edits) :line)
                                                       xide-map-symbols ,syms
                                                       mouse-face ,(xide-hover)))))))))
      (xide-map--insert-arch root activity)
      ;; Topology.
      (xide-section "TOPOLOGY" 'cyan
                    (and data (xide-count (xide-map--node-count (plist-get data :tree)) "file")))
      (if (null data)
          (if (not (file-directory-p root))
              (insert (xide-p (concat "   this folder is gone: " (abbreviate-file-name root) "\n") 'red))
            (insert "   " (xide-spinner 'cyan) (xide-p " indexing…\n" 'dim))
            (xide-map-load root))
        ;; a command or you made or removed files
        (unless (equal (plist-get data :git) (xide-map--git-state root)) (xide-map-load root t))
        (insert " " (xide-p "◈ " 'cyan)
                (xide-p (concat (file-name-nondirectory (directory-file-name root)) "/") 'cyan :weight 'bold)
                (xide-map--heat (let ((e 0) (r 0))
                                  (maphash (lambda (k v) (unless (string-suffix-p "/" k)
                                                           (cl-incf e (car v)) (cl-incf r (cdr v))))
                                           activity)
                                  (cons e r)))
                "\n")
        (xide-map--insert-tree root (plist-get data :tree) "" " " agent activity))
      (insert "\n " (xide-keys " " "⇥" "fold" "⏎" "open" "u" "refs" "D" "draw arch" "x" "graph") "\n"))))

(defun xide-map--insert-arch (root activity)
  "The ARCHITECTURE section: ROOT's components with ACTIVITY laid over them."
  (let* ((d (xide-arch-get root))
         (job (xide-arch-job root))
         (graph (plist-get d :graph))
         (comps (xide-arch-components graph))
         (w (xide-ui-width)))
    (xide-section "ARCHITECTURE" 'cyan (and graph (xide-count (length comps) "part")))
    (cond
     ((xide-arch-running-p root)
      (insert "   " (xide-spinner 'cyan)
              (xide-p (format " Claude Code is reading the project… %ds\n"
                              (round (- (float-time) (plist-get job :start))))
                      'dim)))
     ((plist-get job :error)
      (insert "   " (xide-p "✗ " 'red) (xide-p (xide-truncate (plist-get job :error) (- w 8)) 'red) "\n")))
    (if (null graph)
        (unless (xide-arch-running-p root)
          (insert "   " (xide-p "no diagram yet: " 'dim) (xide-key "D" "draw it") "\n"
                  "   " (xide-p "(takes one Claude Code run)" 'faint) "\n"))
      (when (xide-arch-stale-p root)
        (insert "   " (xide-p (format "drawn at %s; the code moved since: "
                                      (substring (plist-get d :commit) 0 7))
                              'faint)
                (xide-key "D" "redraw") "\n"))
      (dolist (g (plist-get graph :groups))
        (let* ((gkey (concat root "\0arch:" (plist-get g :id)))
               (open (not (eq (gethash gkey xide-map--open) 'closed)))
               (heat (let ((e 0) (r 0))
                       (dolist (c (plist-get g :comps))
                         (let ((h (xide-arch-heat c activity)))
                           (setq e (+ e (car h)) r (+ r (cdr h)))))
                       (cons e r)))
               (s (point)))
          (insert " " (xide-p (if open "▾ " "▸ ") 'cyan)
                  (xide-p (upcase (plist-get g :label)) 'cyan :weight 'bold)
                  (xide-p (format " %d" (length (plist-get g :comps))) 'faint)
                  (xide-map--heat heat) "\n")
          (add-text-properties s (point) `(xide-arch-group ,gkey mouse-face ,(xide-hover)))
          (when open
            (let ((n (length (plist-get g :comps))) (i 0))
              (dolist (c (plist-get g :comps))
                (setq i (1+ i))
                (let* ((last (= i n))
                       (h (xide-arch-heat c activity))
                       (active (or (> (car h) 0) (> (cdr h) 0)))
                       (out (xide-arch-outgoing graph (plist-get c :id)))
                       (bar (xide-p (if last "    " " │  ") 'faint))
                       (s (point)))
                  (insert " " (xide-p (if last " └─ " " ├─ ") 'faint)
                          (xide-p (plist-get c :label)
                                  (cond ((> (car h) 0) 'amber) (active 'cyan) (t 'fg))
                                  :weight (if active 'bold 'normal))
                          (xide-map--heat h) "\n"
                          " " bar (xide-p (xide-truncate (string-join (plist-get c :paths) "  ") (- w 7))
                                          'dim)
                          "\n")
                  (when out
                    (insert " " bar
                            (xide-p (xide-truncate
                                     (concat "→ " (mapconcat (lambda (o) (plist-get (car o) :label)) out ", "))
                                     (- w 7))
                                    'faint)
                            "\n"))
                  (add-text-properties s (point) `(xide-arch-paths ,(plist-get c :paths)
                                                                   help-echo ,(plist-get c :desc)
                                                                   mouse-face ,(xide-hover))))))))))))

;;;; Commands

(defun xide-map--root () (and (xide-active-agent) (xide-agent-root (xide-active-agent))))

(defun xide-map-toggle ()
  "Expand or collapse the directory at point."
  (interactive)
  (let ((dir (get-text-property (point) 'xide-map-dir))
        (group (get-text-property (point) 'xide-arch-group))
        (root (xide-map--root)))
    (when group
      (puthash group (if (eq (gethash group xide-map--open) 'closed) 'open 'closed) xide-map--open)
      (xide-render-panel 'map))
    (when dir
      (let ((open (xide-map--dir-open-p root dir (xide-map--activity (xide-active-agent)))))
        (puthash (concat root "\0" dir) (if open 'closed 'open) xide-map--open)
        (xide-render-panel 'map)))))

(defun xide-map-visit ()
  "Open the file at point (at the agent's edit) or toggle the directory."
  (interactive)
  (let ((file (get-text-property (point) 'xide-map-file))
        (line (get-text-property (point) 'xide-map-line)))
    (cond
     (file
      (let* ((agent (xide-active-agent))
             (line (or line
                       (plist-get (car (last (plist-get (gethash file (xide-agent-touched agent))
                                                        :edits)))
                                  :line))))
        (xide-view-file (expand-file-name file (xide-map--root)) line)))
     ((get-text-property (point) 'xide-arch-paths)
      (let* ((paths (get-text-property (point) 'xide-arch-paths))
             (p (if (cdr paths) (xide--read-row "Open" (mapcar #'list paths) t (car paths)) (car paths))))
        (xide-view-file (expand-file-name p (xide-map--root)))))
     ((or (get-text-property (point) 'xide-map-dir) (get-text-property (point) 'xide-arch-group))
      (xide-map-toggle)))))

(defun xide-map-arch-draw ()
  "Draw the architecture of the focused agent's project (one Claude Code run)."
  (interactive)
  (let ((root (or (xide-map--root) (user-error "No focused agent"))))
    (cond
     ((xide-arch-running-p root)
      (when (y-or-n-p "The diagram is being drawn.  Stop it? ")
        (xide-arch-cancel root)))
     ((and (xide-arch-get root) (not (xide-arch-stale-p root t))
           (not (y-or-n-p "Nothing changed since it was drawn.  Draw it again (one Claude Code run)? "))))
     (t (xide-arch-generate root)
        (message "XIDE: Claude Code is reading the project to draw it…")))))

(defun xide-map-mouse-visit (event)
  "Visit what was clicked with EVENT."
  (interactive "e")
  (mouse-set-point event)
  (xide-map-visit))

(defun xide-map-collapse-all ()
  "Collapse every directory of the current project."
  (interactive)
  (let ((root (xide-map--root)))
    (maphash (lambda (k _v) (when (and (string-prefix-p (concat root "\0") k)
                                       ;; the parts of the architecture are no directories
                                       (not (string-prefix-p (concat root "\0arch:") k)))
                              (remhash k xide-map--open)))
             xide-map--open)
    (maphash (lambda (dir _) (when (string-suffix-p "/" dir)
                               (puthash (concat root "\0" dir) 'closed xide-map--open)))
             (xide-map--activity (xide-active-agent)))
    (xide-render-panel 'map)))

(defun xide-map-refresh ()
  "Reload the file list."
  (interactive)
  (xide-map-load (xide-map--root) t)
  (xide-render-panel 'map))

(defun xide-map-find-usages (symbol)
  "Search the project for SYMBOL (default: a changed symbol at point)."
  (interactive
   (list (let ((syms (progn (unless (xide-map--root) (user-error "No focused agent"))
                            (get-text-property (point) 'xide-map-symbols))))
           (if (cdr syms) (xide--read-row "Find usages of" (mapcar #'list syms) nil (car syms))
             (read-string "Find usages of: " (car syms))))))
  (let ((default-directory (or (xide-map--root) (user-error "No focused agent"))))
    (grep (if (xide--git-repo-p default-directory)
              (format "git --no-pager grep -n -w -I -e %s" (shell-quote-argument symbol))
            (format "grep -rnwI -e %s ." (shell-quote-argument symbol))))))

(defun xide-map-mermaid (agent)
  "Mermaid flowchart of AGENT's features -> files -> symbols."
  (let ((ids (make-hash-table :test #'equal)) (n 0) (lines (list "flowchart LR")))
    (cl-flet ((id (key) (or (gethash key ids) (puthash key (format "n%d" (cl-incf n)) ids)))
              (q (s) (replace-regexp-in-string "\"" "'" s)))
      (dolist (feat (xide-agent-features agent))
        (let ((fid (id (concat "F:" (car feat)))))
          (push (format "  %s{{\"%s\"}}" fid (q (car feat))) lines)
          (dolist (rel (cdr feat))
            (let ((rid (id (concat "R:" rel)))
                  (pl (gethash rel (xide-agent-touched agent))))
              (push (format "  %s[\"%s\"]" rid (q rel)) lines)
              (push (format "  %s --> %s" fid rid) lines)
              (dolist (sym (xide-map--file-symbols pl))
                (let ((sid (id (concat "S:" rel ":" sym))))
                  (push (format "  %s([\"%s\"])" sid (q sym)) lines)
                  (push (format "  %s --> %s" rid sid) lines))))))))
    (string-join (delete-dups (nreverse lines)) "\n")))

(defun xide-map-export-mermaid (&optional text)
  "Draw the project's architecture, with the focused agent's work marked.
With mmdc (the Mermaid CLI) and a graphical frame, the picture is shown;
else, or with a prefix argument TEXT, the Mermaid source of the
architecture and of the agent's change graph."
  (interactive "P")
  (let* ((agent (or (xide-active-agent) (user-error "No focused agent")))
         (root (xide-agent-root agent))
         (graph (plist-get (xide-arch-get root) :graph))
         (buf (get-buffer-create (format "*xide-graph: %s*" (xide-agent-name agent)))))
    (if (and graph (not text) (xide-arch-mmdc) (display-graphic-p) (image-type-available-p 'svg))
        (progn
          (message "XIDE: drawing…")
          (xide-arch-render-svg
           root (xide-arch-mermaid graph (xide-map--activity agent))
           (lambda (svg)
             (if (not svg) (xide-map-export-mermaid t)
               (with-selected-window
                   (xide-map--float (find-file-noselect svg) root "amber: edited  teal: read")
                 ;; the whole diagram, as big as the window allows
                 (when (derived-mode-p 'image-mode)
                   (ignore-errors (image-transform-fit-both))))))))
      (xide-map--export-text agent graph buf))))

(defun xide-map--float (buf root aside)
  "Show BUF, the architecture of ROOT, floating, with ASIDE in its title."
  (xide-float-show buf (concat (xide-p "◈ ARCHITECTURE // " 'cyan :weight 'bold)
                               (xide-p (file-name-nondirectory (directory-file-name root)) 'fg :weight 'bold)
                               (xide-p (concat "  " aside) 'dim))))

(defun xide-map--export-text (agent graph buf)
  "Mermaid source of GRAPH and AGENT's change graph in BUF."
  (with-current-buffer buf
    (erase-buffer)
    (when graph
      (insert "Architecture (" (file-name-nondirectory (directory-file-name (xide-agent-root agent))) ")\n\n"
              "```mermaid\n" (xide-arch-mermaid graph (xide-map--activity agent)) "\n```\n\n"
              "Changes of " (xide-agent-name agent) "\n\n"))
    (insert "```mermaid\n" (xide-map-mermaid agent) "\n```\n")
    (goto-char (point-min))
    (if (fboundp 'mermaid-mode) (funcall 'mermaid-mode)
      (if (fboundp 'markdown-mode) (funcall 'markdown-mode) (text-mode))))
  (xide-map--float buf (xide-agent-root agent) "Mermaid source"))

;;;; Triggers

(defun xide-map--on-event (agent event &rest args)
  (let ((root (xide-agent-root agent)))
    (pcase event
      ('touched
       (when (and (eq (nth 1 args) 'edit)
                  (plist-get (car (last (plist-get (gethash (car args) (xide-agent-touched agent)) :edits)))
                             :new))
         (xide-map--list-anew root))
       (when (eq agent (xide-active-agent)) (xide-invalidate-later 'map)))
      ((or 'destroyed 'unloaded)
       ;; (of a large project they take megabytes)
       (unless (seq-some (lambda (a) (equal (xide-agent-root a) root)) xide--agents)
         (remhash root xide-map--files))))))

(add-hook 'xide-agent-event-functions #'xide-map--on-event)

(provide 'xide-map)
;;; xide-map.el ends here
