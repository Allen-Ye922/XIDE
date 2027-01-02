;;; xide-review.el --- Review what an agent has changed  -*- lexical-binding: t; -*-

;;; Commentary:

;; C-c a d shows side by side all that the focused agent has changed: when
;; it works on a branch of its own, against the branch that it will be
;; merged into, else what is not committed.  There c says something of a
;; line, x takes a change out of the files again, C-c C-c sends all that
;; you had to say in one message, and J merges the work into your branch,
;; and cleans up after it if you like.
;;
;; The diff itself is drawn in xide-float.el.  This file is loaded when you
;; look at an agent's changes for the first time.

;;; Code:

(require 'xide-core)
(require 'xide-ui)
(require 'xide-agent)
(require 'xide-git)
(require 'xide-float)
(require 'xide-undo)
(require 'xide-lead)

(declare-function xide-select-agent "xide")
(declare-function xide--sure-to-send "xide")
(declare-function xide--worktree-remove "xide")
(declare-function xide-chat-to-end "xide-chat")
(declare-function xide-chat--wrap-cell "xide-chat")
(declare-function xide-chat-typed "xide-chat")
(declare-function xide-mission-continue "xide-mission")

;;;; What an agent has changed

(defun xide-review--planner (agent)
  "The planner of the mission that AGENT works for, however far down, or nil."
  (while (and agent (not (xide-agent-mission agent))) (setq agent (xide-agent-parent-agent agent)))
  agent)

(defun xide-review--target (agent)
  "The branch that AGENT's work is to go into, or nil when that is not known."
  (let* ((m (when-let* ((p (xide-review--planner agent))) (xide-agent-mission p))) (together (plist-get m :integrate))
         (target (cond ((null m) (xide-git--branch (xide-agent-home agent)))
                       ((and together (not (xide--same-dir-p (cdr together) (xide-agent-work-dir agent)))) (car together))
                       (t (plist-get m :base)))))
    (unless (equal target "HEAD") target)))

(defun xide-review--base (agent root)
  "What AGENT's work in the folder ROOT is compared with: (TARGET BASE HEAD).
TARGET is the branch that it is to go into, and BASE the commit where its
own branch left that one; both are nil when it works on that branch
itself.  HEAD is the commit that is checked out, or git's empty tree."
  (let* ((top (xide-git--top root)) (target (xide-review--target agent))
         (git (xide--await-each (lambda (args) (and args (apply #'xide--git top args)))
                                (list '("rev-parse" "-q" "--verify" "HEAD")
                                      (and target (not (equal target (xide-git--branch top)))
                                           (list "merge-base" (xide--branch-ref target) "HEAD"))))))
    (list (and (nth 1 git) target) (nth 1 git) (or (nth 0 git) "4b825dc642cb6eb9a060e54bf8d69288fbee4904"))))

(defvar xide-review--places (make-hash-table :test #'equal)
  "Git folder of a work tree -> its place, as in xide-undo.el, for reviews.")

(defun xide-review--place (root)
  "The place that the folder ROOT is in, for a snapshot to compare with commits.
Nil when it is in no git repository.  The snapshots of turns are made
with an index that began as a copy of yours, days ago, maybe: a file
that is in a commit since, though git ignores it, it does not know.
Here it is a copy of yours each time."
  (when-let* ((its (xide-undo--place-at root)) (git (xide-undo--place-git its)))
    (let ((place (or (gethash git xide-review--places)
                     (puthash git (xide-undo--place-create :top (xide-undo--place-top its) :git git :index "review"
                                                           :common (xide-undo--place-common its))
                              xide-review--places))))
      (unless (xide-undo--place-waiting place)
        (clrhash (xide-undo--place-left place))
        (setf (xide-undo--place-store place) nil (xide-undo--place-exclude place) nil
              (xide-undo--place-off place) (xide-undo--place-off its)))
      place)))

(defun xide-review (&optional agent what file)
  "Show what AGENT (default: the focused one) has changed, to review it.
On a branch of its own that is all that differs from the branch it will
be merged into, committed or not; else what is not committed.
WHAT may be `uncommitted', for no more than that, or one of its turns; a
prefix argument stands for the last one.  FILE: only that file of its
own folder, as seen from the top of the repository.
\\<xide-sbs-mode-map>There \\[xide-review-remark] makes a remark on a line, \\[xide-review-take-out] takes a change out again,
\\[xide-review-send] sends your remarks, and \\[xide-review-merge] merges the work."
  (interactive (list nil (and current-prefix-arg 'turn)))
  (let ((agent (or agent (xide-active-agent) (user-error "No focused agent"))))
    ;; one that checks the work of another changes nothing itself
    (while (and (xide-agent-read-only-p agent) (xide-agent-parent-agent agent)
                (equal (xide-agent-root agent) (xide-agent-root (xide-agent-parent-agent agent))))
      (setq agent (xide-agent-parent-agent agent)))
    (xide-review--show
     agent (if (not (eq what 'turn)) what
             (or (seq-find (lambda (turn) (and (xide-undo-shows-p turn) (not (plist-get turn :piece)))) (xide-agent-turns agent))
                 (user-error "%s has changed nothing in its last turns" (xide-agent-name agent))))
     file)))

(defun xide-review--gone-on-p (from)
  "Non-nil when you have typed on since FROM, or are at a prompt.
FROM is the buffer you were in and its `buffer-chars-modified-tick'.  Your
next keys are not meant for the diff then, and one of its own changes files."
  (or (active-minibuffer-window)
      (let ((buf (window-buffer (selected-window))))
        (and (eq buf (car from)) (/= (cdr from) (buffer-chars-modified-tick buf))
             ;; (what an agent or a terminal writes there is not yours)
             (not (or (buffer-local-value 'buffer-read-only buf) (get-buffer-process buf)))))))

(defun xide-review--show (agent what file &optional again)
  "Show WHAT AGENT has changed, in FILE or anywhere: see `xide-review'.
AGAIN: it is on the screen, and may have changed.  Git does its part in
the background."
  (let* ((root (if file (xide-agent-root agent) (xide-agent-work-dir agent))) (turn (consp what)) (name (xide-agent-name agent))
         (place (if turn (xide-undo--place agent) (xide-review--place root)))
         (from (let ((buf (window-buffer (selected-window)))) (cons buf (buffer-chars-modified-tick buf))))
         (show (lambda (target base tree all said)
                 (let ((title (cond (file) (turn (format "%s: “%s”" name (plist-get what :text)))
                                    (all (format "%s against %s" name target)) (t (format "%s, not committed" name))))
                       (text (concat (unless turn (xide-review--not-shown place tree)) (cdr said))))
                   (cond ((not (and (eql 0 (car said)) (memq agent xide--agents)))
                          (message "XIDE: git has no such changes any more"))
                         ((and (string-empty-p text) (not again)) (message "No changes: %s" title))
                         ((and (not again) (xide-review--gone-on-p from))
                          (message "The diff of %s is ready: ask again to see it" name))
                         (t (xide-view-diff text title (xide-undo--place-top place)
                                            (lambda () (xide-review--show agent what file t))
                                            (list :agent agent :what what :file file :place place
                                                  :target target :base base :tree tree)
                                            again)))))))
    (cond ((null place) (user-error "%s works in no git repository" name))
          ((xide--making root) (user-error "Git still writes the files of %s" name))
          (turn
           (let ((before (plist-get what :before)) (after (plist-get what :after)))
             (unless (xide-undo--place-store place) (xide-undo--prepare place nil)) ; no turn in this Emacs yet
             (xide-review--diff place before after file (lambda (said) (funcall show nil before after nil said)))))
          (t (xide--aside
              (lambda () (xide-review--base agent root))
              (lambda (found err)
                (if err (message "XIDE: %s" (error-message-string err))
                  (pcase-let* ((`(,target ,base ,head) found) (all (and base (not (eq what 'uncommitted)))) (from (if all base head)))
                    (xide-undo--snapshot
                     place (lambda (tree)
                             (let ((tree (unless (gethash file (xide-undo--place-left place)) tree)))
                               (xide-review--diff place from tree file
                                                  (lambda (said) (funcall show target from tree all said))))))))))))))

(defun xide-review--diff (place from tree file then)
  "THEN gets what git says of the changes from FROM to TREE in PLACE.
It is a cons, (CODE . TEXT).
TREE is nil where there are no snapshots: new files are missing then.
FILE: only of that one."
  (let ((args (append (list "diff" from) (and tree (list tree)) xide-git--diff-form
                      (and file (list "--" (concat ":(top,literal)" file))))))
    (if tree (xide-undo--git place args (lambda (out) (funcall then (cons (if out 0 1) out))) :all t)
      (let ((default-directory (xide-undo--place-top place))) (xide--git-start nil args then)))))

(defun xide-review--not-shown (place tree)
  "What a diff of PLACE does not show: lines to put before it.
TREE is its snapshot, or nil when there is none."
  (let ((left nil) (off (xide-undo--place-off place)))
    (maphash (lambda (name why) (push (format "Not shown: %s (%s)\n" name why) left)) (xide-undo--place-left place))
    (cond (tree (concat (apply #'concat (seq-take left 5)) (when (nthcdr 5 left) (format "… and %d more\n" (- (length left) 5)))
                        (when left "\n")))
          (off (format "New files are not shown: %s\n\n" off))
          (t ""))))

(defun xide-review-base ()
  "Show only what is not committed, or all that the agent has changed again."
  (interactive)
  (let ((agent (xide-review--agent)) (what (plist-get xide-sbs--review :what)))
    (unless (plist-get xide-sbs--review :target) (user-error "%s has no branch of its own" (xide-agent-name agent)))
    (xide-review--show agent (if (eq what 'uncommitted) nil 'uncommitted) nil)))

(defun xide-review--agent ()
  "The agent whose changes this buffer shows; an error when it shows others."
  (xide-sbs--here)
  (or (xide-sbs--agent)
      (user-error "This is not about what an agent has changed (C-c a d shows that)")))

(defun xide-review--buffers (agent)
  "The buffers that show what AGENT has changed."
  (seq-filter (lambda (b) (eq (plist-get (buffer-local-value 'xide-sbs--review b) :agent) agent)) (buffer-list)))

(defun xide-review--redraw (agent)
  "Draw what shows AGENT's changes again.
Your remarks have changed, or what is taken out of the files."
  (dolist (b (xide-review--buffers agent))
    (with-current-buffer b (xide-sbs-render))))

;;;; Remarks
;;
;; A remark is a plist: :text what you say, :file what it is about, or nil
;; for all of it, :line and :end its lines, if it is about lines, and :code
;; what they are; :old when they are those of the old file, as the new one
;; does not have them.  An agent keeps them (`xide-agent-remarks') until
;; you send them.

(defun xide-review--lines (beg end)
  "What the lines from BEG to END show of the diff, a list of (ROW HUNK FILE).
ROW is nil on the title of a hunk.  Only that line knows what it shows:
the rows are those after it, one on each line but for your remarks."
  (save-excursion
    (goto-char beg)
    (beginning-of-line)
    (let ((from (point)) (what (lambda (prop) (get-text-property (point) prop))) hunk rows all)
      (while (and (not (funcall what 'xide-sbs-in)) (funcall what 'xide-sbs-line) (= (forward-line -1) 0)))
      (while (progn
               (let ((title (funcall what 'xide-sbs-in)))
                 (when title (setq hunk title rows (plist-get title :rows)))
                 (when (and (or title (funcall what 'xide-sbs-line)) (not (funcall what 'xide-sbs-remark)))
                   (let ((row (unless title (pop rows))))
                     (when (>= (point) from) (push (list row hunk (funcall what 'xide-sbs-file)) all)))))
               (and (= (forward-line 1) 0) (or (< (point) end) (<= (point) from)))))
      (nreverse all))))

(defun xide-review--rows ()
  "The rows of the diff that the region is on, else the one at point.
On the title of a hunk it is its first change."
  (if (use-region-p)
      (let ((lines (seq-filter #'car (xide-review--lines (region-beginning) (region-end)))))
        (when (cdr (seq-uniq (mapcar (lambda (l) (nth 2 l)) lines))) (user-error "That is in several files"))
        (mapcar #'car lines))
    (pcase (car (xide-review--lines (point) (point)))
      (`(nil ,hunk ,_) (seq-take (seq-remove (lambda (r) (eq (nth 4 r) 'context)) (plist-get hunk :rows)) 1))
      (`(,row . ,_) (list row)))))

(defun xide-review--about ()
  "What a remark made here is about: one without its :text."
  (let* ((file (if (use-region-p) (save-excursion (goto-char (region-beginning)) (get-text-property (point) 'xide-sbs-file))
                 (get-text-property (point) 'xide-sbs-file)))
         (rows (xide-review--rows)) (new (seq-filter (lambda (r) (nth 2 r)) rows)) (rows (or new rows))
         (at (if new 2 0)))
    (append (list :file file)
            (when rows
              (list :line (nth at (car rows)) :end (nth at (car (last rows))) :old (not new)
                    :code (mapcar (lambda (r) (nth (1+ at) r)) rows))))))

(defun xide-review--where (remark &optional known)
  "What REMARK is about, in words: a.py:12-14.
KNOWN: the file goes without saying."
  (let ((file (plist-get remark :file)) (line (plist-get remark :line)) (end (plist-get remark :end)))
    (cond ((null file) "all of it") ((null line) file)
          (t (concat (if known (if (eql line end) "line " "lines ") (concat file ":"))
                     (if (eql line end) (format "%d" line) (format "%d-%d" line end))
                     (if (plist-get remark :old) " (removed)" ""))))))

(defun xide-review-remark ()
  "Say something of the line at point, or of those of the region.
On a file's title or in the list of files it is about that file,
elsewhere about all of it.  On something you have said: change it; an
empty text takes it back.
\\<xide-sbs-mode-map>\\[xide-review-send] sends the agent all that you have said, in one message."
  (interactive)
  (let* ((agent (xide-review--agent)) (about (xide-review--about)) (place '(:file :line :end :old))
         (said (or (get-text-property (point) 'xide-sbs-remark)
                   (seq-find (lambda (r) (seq-every-p (lambda (key) (equal (plist-get r key) (plist-get about key))) place))
                             (xide-agent-remarks agent))))
         (text (string-trim (read-string (format "%s: " (xide-review--where (or said about))) (plist-get said :text)))))
    (cond ((not (memq agent xide--agents)) (user-error "%s is gone" (xide-agent-name agent)))
          ((and said (string-empty-p text)) (setf (xide-agent-remarks agent) (remq said (xide-agent-remarks agent))))
          ((string-empty-p text) (user-error "Nothing said"))
          (said (plist-put said :text text))
          (t (setf (xide-agent-remarks agent) (append (xide-agent-remarks agent) (list (append (list :text text) about))))))
    (deactivate-mark)
    (xide-agent-save-later agent)
    (xide-review--redraw agent)))

(defun xide-review--notes (agent files)
  "What you have said of AGENT's changes, by where it is in FILES, a diff.
A table, as for `xide-sbs--notes'.  A line that has moved since is found
by what it is; the remark goes with it."
  (let ((notes (make-hash-table :test #'eq)))
    (dolist (remark (xide-agent-remarks agent) notes)
      (let* ((name (plist-get remark :file)) (end (plist-get remark :end)) (at (if (plist-get remark :old) 0 2))
             (code (car (last (plist-get remark :code))))
             (file (seq-find (lambda (f) (member name (list (plist-get f :path) (plist-get f :old-path)))) files))
             (best nil) (row nil))
        (when (and file end)
          (dolist (hunk (plist-get file :hunks))
            (dolist (r (plist-get hunk :rows))
              (when-let* ((n (nth at r)) ((equal (nth (1+ at) r) code)) (off (abs (- n end))) ((or (null best) (< off best))))
                (setq best off row r))))
          (when (and row (> best 0))
            (let ((off (- (nth at row) end)))
              (plist-put remark :line (+ (plist-get remark :line) off))
              (plist-put remark :end (+ end off)))))
        (let ((key (or row file t)))
          (puthash key (append (gethash key notes) (list remark)) notes))))))

(defun xide-review--drawn (remark width key)
  "REMARK as it is shown in a diff that is WIDTH columns wide.
KEY: what it stands at there, as in `xide-sbs--notes'.  When that is not
its line, as that is no more, the remark says what it was about."
  (let* ((room (max 20 (- width 10)))
         (where (cond ((eq key t) (and (plist-get remark :file) (xide-review--where remark)))
                      ((keywordp (car key)) (and (plist-get remark :line) (concat (xide-review--where remark t) ", which has changed since")))))
         (said (concat (and where (concat where ": ")) (plist-get remark :text)))
         (text (xide-chat--wrap-cell said room (vconcat (mapcar #'char-width said))))
         (lines (mapconcat (lambda (l) (concat (xide-p "     ▌ " 'amber :weight 'bold) (xide-p l 'fg) "\n")) text "")))
    (add-face-text-property 0 (length lines) `(:background ,(xide-c 'bg-hi) :extend t) t lines)
    (propertize lines 'xide-sbs-remark remark 'xide-sbs-file (plist-get remark :file) 'xide-sbs-line (plist-get remark :line)
                'help-echo "c: change what you said, or take it back")))

(defun xide-review--message (remarks)
  "REMARKS as one message to the agent."
  (concat (if (cdr remarks) (format "I have %d remarks on the changes.  Please see to them:" (length remarks))
            "I have a remark on the changes.  Please see to it:")
          (mapconcat (lambda (remark)
                       (let* ((code (plist-get remark :code)) (more (- (length code) 12)))
                         (concat "\n\n" (if (plist-get remark :file) (xide-review--where remark) "In general")
                                 (mapconcat (lambda (l) (concat "\n> " l)) (if (> more 0) (seq-take code 10) code) "")
                                 (when (> more 0) (format "\n> … %d more lines" (- (length code) 10)))
                                 "\n" (plist-get remark :text))))
                     remarks "")))

(defun xide-review-send ()
  "Send the agent all that you have said of its changes, in one message.
While it is at work, that waits until its turn ends.  What you said of a
mission's work becomes the goal of one that goes on from there, for you
to start."
  (interactive)
  (let* ((agent (xide-review--agent)) (remarks (or (xide-agent-remarks agent)
                                                   (user-error "You have made no remarks: c makes one on the line at point")))
         (said (xide-review--message remarks)) (mission (xide-agent-mission agent)) (busy (eq (xide-agent-status agent) 'working)))
    (if (not mission) (progn (xide--sure-to-send agent) (xide-chat-to-end agent) (xide-agent-send agent said))
      (xide-float-close)
      (xide-mission-continue agent said))
    (setf (xide-agent-remarks agent) nil)
    (xide-agent-save-later agent)
    (xide-review--redraw agent)
    (if mission (message "These are the goal of a mission that goes on from this one: press Start")
      (xide-float-close)
      (xide-select-agent agent)
      (message "Sent %s to %s%s" (xide-count (length remarks) "remark") (xide-agent-name agent)
               (if busy " (queued after the current turn)" "")))))

;;;; Taking a change out
;;
;; What is taken out goes as a turn that is taken back (see xide-undo.el):
;; the files go from the tree that has the change to one that lacks it.
;; So what has changed in the meantime stays, and C-u C-c C-u brings the
;; change back, too, when the diff is closed.

(defvar-local xide-review--piece nil "What is being taken out here: it goes into `xide-sbs--out'.")

(defun xide-review--patch (text file rows)
  "A diff that only has the changes ROWS of FILE, which is from the diff TEXT.
Applied in reverse to the new file, it takes them out.  A change that is
not among them is in both of its versions."
  (let ((only (make-hash-table :test #'eq)) (delta 0) (out nil) (name nil))
    (dolist (r rows) (puthash r t only))
    (string-match "^\\+\\+\\+ \\(.*\n\\)" text (plist-get file :at))
    (setq name (match-string 1 text))
    (dolist (hunk (plist-get file :hunks))
      (let* ((bare (plist-get hunk :bare)) (old 0) (new 0) (any nil) (lines nil)
             (line (lambda (sign text bare)
                     (push (concat sign text "\n" (when bare "\\ No newline at end of file\n")) lines)
                     (unless (equal sign "+") (cl-incf old))
                     (unless (equal sign "-") (cl-incf new)))))
        ;; from the last one up: only the last line of a file can lack its newline
        (dolist (row (reverse (plist-get hunk :rows)))
          (pcase-let* ((`(,on ,ot ,nn ,nt) row) (ends (and nn (eql nn (cdr bare)))))
            (cond ((gethash row only)
                   (setq any t)
                   (when nn (funcall line "+" nt ends))
                   (when on (funcall line "-" ot (and (= old 0) (eql on (car bare))))))
                  ((null nn))           ; it is gone, and stays that
                  ;; what comes back goes behind it
                  ((and ends (> old 0)) (funcall line "+" nt t) (funcall line "-" nt nil))
                  (t (funcall line " " nt ends)))))
        (let* ((header (plist-get hunk :header)) (at (progn (string-match " \\+\\([0-9]+\\)" header) (string-to-number (match-string 1 header))))
               (from (- (if (= new 0) (1+ at) at) delta)))
          (when any
            ;; git looks for the lines where this says first.  (Of no lines
            ;; a diff names the line before; git would begin to look there.)
            (push (concat (format "@@ -%d,%d +%d,%d @@\n" from old at new) (string-join lines)) out)
            (setq delta (+ delta (- new old)))))))
    (concat "--- " (replace-regexp-in-string "\\`\\(\"?\\)b/" "\\1a/" name) "+++ " name (string-join (nreverse out)))))

(defun xide-review--without (review text file rows then)
  "THEN gets the tree of REVIEW, of which TEXT is the diff, but FILE without ROWS.
Those are some of its changes, or t for all of them.  It gets nil where
git cannot do that."
  (let ((place (plist-get review :place)) (tree (plist-get review :tree)) (all (eq rows t)) (names (xide-review--names file)))
    (if (null rows) (funcall then tree)
      (xide-undo--git
       place
       (concat "git read-tree " tree " && "
               (if all (format "git update-index --force-remove -z --stdin <\"$XIDE_NAMES\" && git ls-tree -r -z %s -- %s | git update-index -z --index-info"
                               (plist-get review :base)
                               (mapconcat (lambda (n) (concat "'" (string-replace "'" "'\\''" n) "'")) names " "))
                 ;; (the NUL after a name is of no interest to git after a patch)
                 "git apply --cached -R --unidiff-zero --whitespace=nowarn \"$XIDE_NAMES\"")
               " && git write-tree")
       (lambda (out) (funcall then (and out (string-trim out))))
       :names (if all names (list (xide-review--patch text file rows)))
       :index (concat (xide-undo--index place) "-part") :all t))))

(defun xide-review--names (file)
  "What FILE of a diff is called, and was called, if that is something else."
  (delete-dups (delq nil (list (plist-get file :path) (and (eq (plist-get file :status) 'renamed) (plist-get file :old-path))))))

(defun xide-review--changes ()
  "The changes that are meant here: (FILE . ROWS).
Those of the region, or the lines around point that changed together; on
the title of a hunk all of it, and on that of a file all of that: ROWS
are nil then."
  (let* ((here (car (xide-review--lines (point) (point)))) (in (plist-get (nth 1 here) :rows)) (row (car here))
         (same-p (lambda (r) (eq (nth 4 r) 'context)))
         (rows (cond ((use-region-p) (xide-review--rows))
                     ((not row) in)
                     ((not (funcall same-p row))
                      (let ((to (memq row in)))
                        (append (reverse (seq-take-while (lambda (r) (not (funcall same-p r))) (cdr (memq row (reverse in)))))
                                (seq-take-while (lambda (r) (not (funcall same-p r))) to))))))
         (rows (seq-remove same-p rows))
         (path (save-excursion (when (use-region-p) (goto-char (region-beginning))) (get-text-property (point) 'xide-sbs-file)))
         (file (seq-find (lambda (f) (equal (plist-get f :path) path)) (xide-sbs--files)))
         (title (or (get-text-property (point) 'xide-sbs-filehead) (get-text-property (point) 'xide-sbs-pick))))
    (unless (and file (or rows (and title (not (use-region-p)))))
      (user-error "No change on this line: x takes out the lines that changed together, on @@ all below it, on a file's title that file"))
    (cons file (unless (eq (plist-get file :status) 'deleted) rows))))

(defun xide-review--out (file &optional but)
  "What you have taken out of FILE: its rows, or t for all of it.
Without what one of `xide-sbs--out', BUT, has."
  (let ((rows nil))
    (dolist (out xide-sbs--out rows)
      (when (and (eq (plist-get out :file) file) (not (eq out but)) (not (eq rows t)))
        (setq rows (if (eq (plist-get out :rows) t) t (append (plist-get out :rows) rows)))))))

(defun xide-review-take-out ()
  "Take the change at point out of the files again; once more, and it is back.
That is the lines around point that changed together, or those of the
region; on the title of a hunk all of it, and on a file's title, or in
the list of files, all that changed in that file.  The agent is told
with your next message."
  (interactive)
  (pcase-let* ((agent (xide-review--agent)) (review xide-sbs--review) (`(,file . ,rows) (xide-review--changes))
               (out (xide-review--out file))
               (gone (and (or (eq out t) (eq (xide-sbs--gone-p file rows) t))
                          (seq-find (lambda (o) (and (eq (plist-get o :file) file)
                                                     (or (null rows) (eq (plist-get o :rows) t) (seq-intersection rows (plist-get o :rows) #'eq))))
                                    xide-sbs--out)))
               (rows (if (or gone (null rows)) t (seq-difference rows out #'eq)))
               ;; a new file without any of its lines is not there
               (rows (if (and (eq (plist-get file :status) 'new) (listp rows) (= (length (append rows out)) (plist-get file :added))) t rows))
               (buffer (current-buffer)) (text xide-sbs--text))
    (cond ((memq (xide-agent-status agent) '(working waiting))
           (user-error "%s is at work: stop it first, or say what you want changed (c)" (xide-agent-name agent)))
          ((and (xide-agent-mission agent) (not (plist-get review :file)))
           (user-error "A mission has committed this: say what you want changed (c)"))
          ((not (plist-get review :tree)) (user-error "There are no snapshots here: change the file itself (RET opens it)"))
          (xide-undo--moving (user-error "Git is at it already")))
    (deactivate-mark)
    (xide-review--without
     review text file (if gone (xide-review--out file gone) out)
     (lambda (with)
       (xide-review--without
        review text file (cond (gone out) ((eq rows t) t) (t (append rows out)))
        (lambda (without)
          (cond ((not (and (memq agent xide--agents) with without (not (equal with without))))
                 (message (if (eq rows t) "Git cannot do that here"
                            "Git cannot take that out by itself: x on the file's title takes out all that changed in it")))
                (gone (let ((turn (plist-get gone :turn)))
                        (plist-put (plist-get turn :back) :before with)
                        (plist-put (plist-get turn :back) :after without)
                        (xide-undo--go agent turn t)))
                (t (let ((turn (list :time (float-time) :text (xide-review--named file rows) :piece t :before without :after with
                                     :own (mapcar (lambda (n) (cons n t)) (xide-review--names file)) :back nil :told nil)))
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer (setq xide-review--piece (list :file file :rows rows :turn turn))))
                     (push turn (xide-agent-turns agent))
                     (xide-undo--go agent turn nil))))))))))

(defun xide-review--named (file rows)
  "The changes ROWS of FILE, t for all of it, in words."
  (let ((path (plist-get file :path)) (first (car-safe rows)))
    (if (null first) (format (pcase (plist-get file :status) ('new "%s (new)") ('deleted "%s (deleted)") (_ "%s (all changes)")) path)
      (let* ((new (seq-filter #'caddr rows)) (at (if new 2 0)) (rows (or new rows)) (line (nth at (car rows))) (end (nth at (car (last rows)))))
        (format "%s:%s%s %s" path line (if (eql line end) "" (format "-%d" end))
                (xide-truncate (string-trim (nth (1+ at) (car rows))) 40))))))

(defun xide-review--on-event (agent event &rest args)
  "What was taken out of AGENT's changes is out, or there again: show it."
  (pcase event
    ('undone
     (pcase-let ((`(,turn ,said ,again) args))
       (when (and (plist-get turn :piece) (plist-get said :done))
         (dolist (b (xide-review--buffers agent))
           (with-current-buffer b
             (if again (setq xide-sbs--out (seq-remove (lambda (out) (eq (plist-get out :turn) turn)) xide-sbs--out))
               (when (eq (plist-get xide-review--piece :turn) turn) (push xide-review--piece xide-sbs--out)))
             (xide-sbs-render))))))
    ((or 'destroyed 'unloaded)
     (dolist (b (xide-review--buffers agent)) (unless (get-buffer-window b t) (kill-buffer b))))))

(add-hook 'xide-agent-event-functions #'xide-review--on-event)

;;;; Merging

(defun xide-merge (&optional agent into)
  "Merge what AGENT (default: the focused one) has done into your branch.
That is the branch of its project's folder; with INTO, or a prefix
argument, another one.  What the agent has not committed is committed on
its branch first.  If you like, its worktree, its branch and the agent
go then; a branch that was there before it stays.  Where there are
conflicts nothing is changed, and nothing is pushed.  For a mission see
`xide-mission-merge'."
  (interactive (list nil (and current-prefix-arg 'ask)))
  (let* ((agent (or agent (xide-active-agent) (user-error "No focused agent"))) (planner (xide-review--planner agent)))
    (if planner (xide-mission-merge planner 'ask)
      ;; its checks work where it does
      (while (when-let* ((parent (xide-agent-parent-agent agent)) ((equal (xide-agent-root parent) (xide-agent-root agent))))
               (setq agent parent)))
      (xide-review--merge agent into))))

(defun xide-review--merge (agent into)
  "Merge AGENT's work INTO a branch: see `xide-merge'."
  ;; what you have changed there is a part of it
  (when-let* ((dir (xide-agent-worktree agent)) ((xide-review--edited-in dir)))
    (save-some-buffers nil (lambda () (and buffer-file-name (xide--in-dir-p buffer-file-name dir)))))
  (let* ((name (xide-agent-name agent)) (home (xide-agent-home agent))
         (top (or (xide--repo-top home) (user-error "The project is in no git repository")))
         (target (if (and into (not (eq into 'ask))) into (xide-git--branch home)))
         (target (if (or (eq into 'ask) (member target '(nil "HEAD")))
                     (xide--read-row "Merge into branch" (mapcar #'list (xide-mission--branches top)) t
                                     (unless (equal target "HEAD") target))
                   target))
         (row (xide-lead--row agent target top)) (why (plist-get row :why))
         (has (and why (eql 0 (plist-get row :ahead)) (null (plist-get row :dirty)))) ; it is there already
         (m (list :home home :top top :target target :wanted #'always :then nil :undo nil)))
    (when (xide-lead--merging-p home) (user-error "Git merges in this project already: try again when it is done"))
    (when (and why (not (and has (plist-get row :xide)))) (user-error "%s is not merged: %s" name why))
    (when-let* (((not has)) (dir (xide-mission--checked-out top target)) (dirty (xide-mission--unsaved dir)))
      (user-error "%s has %s uncommitted in %s: commit or stash them first" target
                  (xide-count (length dirty) "file") (abbreviate-file-name dir)))
    (let ((clean (xide-review--ask agent (append row (and (plist-get row :xide) (xide-review--goes agent row top))) target has)))
      (if has (xide-review--clean-up agent row top target (format "%s has everything of %s" target name))
        (plist-put m :then (lambda (text err) (xide-review--merged agent row top target clean (or text (error-message-string err)))))
        (push m xide-lead--merging)
        (message "Merging %s into %s..." name target)
        (xide-lead--merge-agent m agent nil (lambda (line) (xide-lead--merge-over m line)))))))

(defun xide-review--edited-in (dir)
  "A buffer on a file in the folder DIR with changes that are not saved, or nil."
  (seq-find (lambda (b) (and (buffer-modified-p b) (buffer-file-name b) (xide--in-dir-p (buffer-file-name b) dir))) (buffer-list)))

(defconst xide-review--made-again
  (concat "\\(?:\\`\\|/\\)\\(?:node_modules\\|bower_components\\|[._]*venv\\|env\\|target\\|build\\|_build\\|dist\\|out\\|obj\\|bin\\|deps"
          "\\|coverage\\|htmlcov\\|DerivedData\\|Pods\\|\\.[^/]*cache\\|__[^/]+__\\|\\.next\\|\\.nuxt\\|\\.tox\\|\\.gradle\\|\\.eggs\\|[^/]+\\.egg-info\\)/"
          "\\|\\.\\(?:py[co]\\|o\\|obj\\|l?a\\|so\\|dylib\\|dll\\|exe\\|class\\|el[cn]\\|log\\|tmp\\|sw[op]\\|tsbuildinfo\\|gc\\(?:da\\|no\\)\\)\\'"
          "\\|\\(?:\\`\\|/\\)\\.\\(?:DS_Store\\|coverage\\|eslintcache\\)\\'\\|" xide--emacs-files)
  "What git ignores and a build, a test or an installation makes again.")

(defun xide-review--goes (agent row top)
  "What goes with the worktree of AGENT, which git of TOP says is at ROW.
A plist: :ignored, the names of files there that git ignores, or nil;
and :stays, when its branch does, as it was there before it, or has a
remote."
  (let* ((branch (plist-get row :branch)) (dir (plist-get row :dir))
         (git (xide--git-each `((,dir "ls-files" "--others" "--ignored" "--exclude-standard" "--directory")
                                (,dir ,@(xide-review--past "HEAD")) (,top ,@(xide-review--past branch))
                                (,top ,@(xide-review--remote branch)))))
         (ignored (seq-remove (lambda (f) (string-match-p xide-review--made-again f)) (split-string (or (car git) "") "\n" t)))
         (more (- (length ignored) 3)))
    (list :stays (or (not (xide-review--own-p agent branch (nth 1 git) (nth 2 git))) (nth 3 git))
          :ignored (and ignored (concat (string-join (seq-take ignored 3) ", ") (if (> more 0) (format " and %d more" more) ""))))))

(defun xide-review--past (branch)
  "Git arguments that tell where BRANCH was, or HEAD, and when.
The last line is the first time."
  (list "log" "-g" "--date=unix" "--format=%gd %gs" (xide--branch-ref branch)))

(defun xide-review--remote (branch)
  "Git arguments that tell the remote of BRANCH; they fail when it has none."
  ;; (`.' is this repository)
  (list "config" "--get" (format "branch.%s.remote" branch) "[^.]"))

(defun xide-review--own-p (agent branch there said)
  "Non-nil when BRANCH came with AGENT's worktree, as its own did, or later.
Git said THERE of what that had checked out, and SAID where BRANCH was:
see `xide-review--past'.  nil, too, when it does not tell."
  (let* ((began (lambda (said re)
                  (when (and said (string-match (concat "@{\\([0-9]+\\)}" re ".*\\'") said)) (string-to-number (match-string 1 said)))))
         (made (funcall began said " branch: Created from ")) (now (float-time)) (first branch)
         ;; (the worktree may have been written again since)
         (then (min (or (funcall began there "") now) (or (xide-agent-created agent) now))))
    (dolist (l (split-string (or there "") "\n" t))
      (when (string-match " checkout: moving from \\([^ ]+\\) to " l) (setq first (match-string 1 l))))
    (and made (if (equal branch first) (>= made (- then 2)) (> made then)))))

(defun xide-review--ask (agent row target has)
  "Ask whether to merge AGENT's work into TARGET, and to clean up then.
ROW is what git says of it, and what would go with its worktree, if that
may; HAS: TARGET has its work already.  Return non-nil when its worktree
is to go; an error when nothing is to be done."
  (let* ((name (xide-agent-name agent)) (branch (plist-get row :branch)) (dirty (plist-get row :dirty)) (ahead (or (plist-get row :ahead) 0))
         (left (delq nil (list (when-let* ((n (length (xide-agent-remarks agent))) ((> n 0))) (xide-count n "remark"))
                               (unless (string-empty-p (xide-chat-typed agent)) "a message"))))
         (left (if left (format "%s not sent to it.  " (string-join left " and ")) ""))
         (doubt (xide-check-doubt agent)) (left (if doubt (concat doubt ".  " left) left))
         (what (string-join (delq nil (list (when (> ahead 0) (xide-count ahead "commit")) (when dirty (xide-lead--dirty-text dirty)))) " and "))
         (ignored (plist-get row :ignored)) (stays (plist-get row :stays)))
    (cond (has (or (yes-or-no-p (format "%s%s has everything of %s already.  Remove the agent%s%s? "
                                        left target name
                                        (concat (if stays " and its worktree" ", its worktree") (if ignored (format " (with %s, which git ignores)" ignored) ""))
                                        (if stays "" (format " and its branch %s" branch))))
                   (user-error "Nothing is changed")))
          ((not (plist-get row :xide))
           (unless (y-or-n-p (format "%sMerge %s into %s: %s? " left name target what)) (user-error "Nothing is merged")))
          (t (pcase (car (read-multiple-choice
                          (format "%sMerge %s into %s: %s%s" left name target what
                                  (if ignored (format ".  Cleaning up deletes %s, too, which git ignores" ignored) ""))
                          `((?m "merge" "the agent stays, with its worktree and its branch")
                            (?c "merge and clean up" ,(if stays (format "then the agent and its worktree go; the branch %s stays" branch)
                                                        "then the agent, its worktree and its branch go"))
                            (?q "quit"))))
               (?m nil) (?c t) (_ (user-error "Nothing is merged")))))))

(defun xide-review--merged (agent row top target clean said)
  "Git has merged AGENT's work into TARGET, or not: it SAID how that went.
ROW and TOP are as for `xide-lead--row'.  CLEAN: clean up after it."
  (let* ((done (string-prefix-p "✓" said)) (text (replace-regexp-in-string "\\`[✓✗] [^:]*: " "" said)) (name (xide-agent-name agent))
         (text (replace-regexp-in-string "\\`." #'upcase text t)) (case-fold-search nil))
    (xide-git-refresh-soon (xide-agent-home agent))
    (cond ((not (memq agent xide--agents)) (message "%s" said))
          ((and done clean) (xide-review--clean-up agent row top target text))
          (t (xide-agent--emit agent 'info
                               (if (not (string-match "\\`Not merged: conflict in \\(.*?\\); " text)) (concat text (if done "; nothing was pushed" ""))
                                 (concat text " · " (xide-review--resolve-link agent target (match-string 1 text)))))
             (message "%s: %s" name text)))))

(defun xide-review--resolve-link (agent target files)
  "A link that has AGENT merge TARGET and resolve the conflicts in FILES."
  (make-text-button
   (string-replace " " "\u00a0" "let it resolve them") nil 'follow-link t 'face `(:foreground ,(xide-c 'cyan))
   'help-echo (format "Ask %s to merge %s into its branch" (xide-agent-name agent) target)
   'action (lambda (_)
             (xide--sure-to-send agent)
             (xide-agent-send
              agent (format "Your branch cannot be merged into %1$s: there are conflicts in %2$s.  Commit your work, merge %1$s into your branch (git merge %1$s), resolve the conflicts so that both sides keep what they are for, check that everything still works, and commit the merge."
                            target files)))))

(defun xide-review--clean-up (agent row top target said)
  "AGENT's work is in TARGET, as SAID: it goes, with its worktree and its branch.
Not when there is something in them that TARGET lacks, or someone else."
  (let* ((branch (plist-get row :branch)) (dir (plist-get row :dir)) (name (xide-agent-name agent))
         (kids (xide-agent-descendants agent))
         (other (seq-find (lambda (a) (and (not (memq a (cons agent kids))) (xide--in-dir-p (xide-agent-root a) dir))) xide--agents)))
    (xide--aside
     (lambda ()
       (let ((git (xide--await-each (lambda (args) (xide--git-said dir args))
                                    `(,xide--git-loose ,xide--git-inner ,(xide-review--past "HEAD")))))
         (list (nth 0 git) (nth 1 git)
               (xide--await-each (lambda (b) (cons b (xide-review--branch agent b top target (cdr (nth 2 git)))))
                                 (xide-review--branches-seen branch (cdr (nth 2 git)))))))
     (lambda (git _err)
       (let* ((branches (nth 2 git)) (its (cdr (assoc branch branches)))
              (why (cond ((not (memq agent xide--agents)) "it is gone")
                         ((memq (xide-agent-status agent) '(working waiting)) "it is at work again")
                         (other (format "%s works in its worktree" (xide-agent-name other)))
                         ((xide-review--edited-in dir) (format "%s is not saved" (buffer-name (xide-review--edited-in dir))))
                         ((not (and (eql 0 (car (nth 0 git))) (null (xide--git-status-lines (cdr (nth 0 git))))))
                          "there is something uncommitted in its worktree")
                         ((xide--git-inner-why (nth 1 git)))
                         ((not (plist-get its :merged)) (format "%s does not have all of its branch" target))))
              ;; the one that XIDE made for it goes also when it is on another one now
              (go (mapcar #'car (seq-filter (lambda (b) (and (plist-get (cdr b) :merged) (plist-get (cdr b) :own) (not (plist-get (cdr b) :remote))))
                                            branches)))
              stays)
         (if why (message "%s; %s stays: %s" said name why)
           (xide-agent--halt (cons agent kids))
           (mapc #'xide-agent-destroy (append kids (list agent)))
           (setq stays (xide--worktree-remove top dir))
           (when (and go (not stays)) (apply #'xide--git top "branch" "-D" go))
           (dolist (b (buffer-list))
             (when (eq (plist-get (buffer-local-value 'xide-sbs--review b) :agent) agent)
               (when-let* ((w (get-buffer-window b t))) (with-selected-window w (xide-float-close)))
               (when (buffer-live-p b) (kill-buffer b))))
           (when (xide-active-agent) (xide-select-agent (xide-active-agent)))
           (xide-invalidate)
           (message "%s; %s is gone, with its worktree%s.  Nothing was pushed" said name
                    (cond (stays (format " (but for %s: %s)" (abbreviate-file-name dir) stays))
                          ((member branch go) (if (cdr go) (format " and the branches %s" (string-join go ", ")) " and branch"))
                          ((plist-get its :remote) (format "; the branch %s, which has a remote, stays" branch))
                          (t (format "; the branch %s stays: it was there before" branch))))))))))

(defun xide-review--branches-seen (branch there)
  "BRANCH, and the others that were checked out in its worktree, a few.
Git said THERE what was done in it: see `xide-review--past'."
  (let ((seen nil))
    (dolist (l (split-string there "\n" t))
      (when (string-match " checkout: moving from \\([^ ]+\\) to \\([^ ]+\\)\\'" l)
        (setq seen (cl-list* (match-string 1 l) (match-string 2 l) seen))))
    (seq-take (seq-remove (lambda (b) (string-match-p "\\`\\(?:HEAD.*\\|[0-9a-f]\\{40,\\}\\)\\'" b)) (delete-dups (cons branch seen))) 20)))

(defun xide-review--branch (agent branch top target there)
  "What git of TOP knows of BRANCH, for a function that `xide--aside' calls.
A plist: :merged, when TARGET has all of it; :remote; and :own, when it
came with AGENT's worktree: see `xide-review--own-p', also for THERE."
  (let ((git (xide--await-each (lambda (args) (let ((r (xide--git-said top args))) (and (eql 0 (car r)) (cdr r))))
                               `(("merge-base" "--is-ancestor" ,(xide--branch-ref branch) ,(xide--branch-ref target))
                                 ,(xide-review--remote branch) ,(xide-review--past branch)))))
    (list :merged (nth 0 git) :remote (nth 1 git) :own (xide-review--own-p agent branch there (nth 2 git)))))

(defun xide-review-merge (&optional ask)
  "Merge the work whose changes are shown here: see `xide-merge'.
ASK, a prefix argument: into which branch."
  (interactive "P")
  (xide-merge (xide-review--agent) (and ask 'ask)))

(provide 'xide-review)
;;; xide-review.el ends here
