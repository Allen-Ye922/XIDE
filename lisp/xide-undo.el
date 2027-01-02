;;; xide-undo.el --- Take back what a turn changed  -*- lexical-binding: t; -*-

;;; Commentary:

;; C-c C-u in an agent's chat takes back what its last turn changed in the
;; files, also what its commands changed; C-u C-c C-u brings that back.
;;
;; For this, git takes a snapshot of the files when a turn begins, and one
;; when it is over.  Nobody waits for them.  Where nothing has changed, a
;; snapshot is a look at the files, as `git status' takes it, and a turn
;; that only reads needs no second one.  Your index, commits and stash stay
;; out of it: the snapshots have a store of their own in the git folder of
;; the work tree, a new one each week; one that is two weeks old goes.

;;; Code:

(require 'xide-core)
(require 'xide-agent)
(require 'xide-git)

(declare-function xide-cc--kind "xide-claude-code")
(declare-function xide-cc--ending "xide-claude-code")
(declare-function xide-pipeline-running-p "xide-pipeline")
(declare-function xide-pipeline-only-check-p "xide-pipeline")
(declare-function xide-pipeline-cancel "xide-pipeline")

(defcustom xide-undo-snapshots t
  "Non-nil: git keeps the files as they are before and after each turn.
It does so in the background.  Without that there is nothing that
\\[xide-undo] can take back."
  :group 'xide
  :type 'boolean)

(defvar xide-undo--max-file (* 5 1024 1024) "Bytes of the largest file that is kept.")
(defvar xide-undo--max-all (* 50 1024 1024) "Bytes that one snapshot adds at most.")
(defvar xide-undo--max-new 2000 "New files from which on a folder full of them is left out.")
(defvar xide-undo--max-turns 20 "How many turns of an agent can be taken back.")
(defvar xide-undo--patience 20 "Seconds that git may take for one step.")

;;;; Places: the work trees that agents work in

(cl-defstruct (xide-undo--place (:constructor xide-undo--place-create) (:copier nil))
  top                     ; the work tree
  git                     ; its git folder
  common                  ; the one that it shares with the other work trees
  store                   ; the folder of this week's snapshots
  (index "index")         ; what begins the name of its index there
  tree                    ; the last one
  (left (make-hash-table :test #'equal)) ; what is in none: name -> why; a folder's name ends in "/"
  exclude                 ; what tells git to pass over the folders that are full of new files
  refreshed               ; when git last noted the times of all files: see `xide-undo--slow-p'
  waiting                 ; functions that want the snapshot that is being made
  late                    ; those that came in the meantime, and want the next one
  process                 ; git, at work here
  off)                    ; why there are no snapshots any more, or was none the last time

(defvar xide-undo--places (make-hash-table :test #'equal)
  "Git folder of a work tree -> its `xide-undo--place'.")

(defun xide-undo--place (agent)
  "The place AGENT works in, or nil when it is in no git repository."
  (when-let* ((root (xide-agent-root agent))) (xide-undo--place-at root)))

(defun xide-undo--place-at (root)
  "The place that the folder ROOT is in, or nil when it is in no git repository."
  (when (locate-dominating-file root ".git")
    (let ((git (file-name-directory (xide-git--own-file "index" root))))
      (or (gethash git xide-undo--places)
          (puthash git (xide-undo--place-create :top (xide-git--top root) :git git
                                                :common (xide-git--common git))
                   xide-undo--places)))))

(defun xide-undo--stores (place)
  "The stores of snapshots that PLACE has, a folder for each week."
  (let ((dir (expand-file-name "xide/" (xide-undo--place-git place))))
    (and (file-directory-p dir)
         (mapcar #'file-name-as-directory (directory-files dir t "\\`[0-9]\\{4\\}-[0-9][0-9]\\'")))))

(defun xide-undo--index (place)
  "The index of the snapshots of PLACE: this Emacs's own."
  (format "%s%s-%d" (xide-undo--place-store place) (xide-undo--place-index place) (emacs-pid)))

(cl-defun xide-undo--git (place args then &key names index all)
  "Run git ARGS in PLACE, in the background, with the index of its snapshots.
THEN gets what it prints, or nil when it fails or takes too long.  ARGS
may be a script of git commands, for the shell that git itself uses;
NAMES are in the file $XIDE_NAMES then, each with a NUL after it: through
a pipe, git would have Emacs wait while it works.  INDEX: use that one.
What git writes goes into this week's store, and builds on what the
repository has, not on last week's store, which will be deleted; with
ALL it knows that, too, to read the snapshots."
  (let* ((default-directory (xide-undo--place-top place))
         (store (xide-undo--place-store place))
         (file (and (stringp args) (make-temp-name (format "%snames-%d-" store (emacs-pid)))))
         (known (cons (xide-undo--place-common place) (and all (remove store (xide-undo--stores place)))))
         (process-environment
          (append (list (concat "GIT_INDEX_FILE=" (or index (xide-undo--index place)))
                        (concat "GIT_OBJECT_DIRECTORY=" store "objects")
                        ;; (quoted, as a folder's name may have a colon in it)
                        (concat "GIT_ALTERNATE_OBJECT_DIRECTORIES="
                                (mapconcat (lambda (dir)
                                             (format "\"%sobjects\"" (replace-regexp-in-string "[\"\\\\]" "\\\\\\&" dir)))
                                           known path-separator))
                        (concat "XIDE_NAMES=" file))
                  process-environment))
         timer p)
    (when file
      (let ((coding-system-for-write 'utf-8-unix))
        (xide--no-lock (write-region (mapconcat (lambda (n) (concat n "\0")) names "") nil file nil 'silent))))
    (setq p (xide--git-start
             nil
             ;; the snapshots need not outlive a power failure: no file is synced
             ;; (nor is one refused whose line ends git would change)
             (append '("-c" "core.fsync=none" "-c" "core.splitIndex=false" "-c" "core.safecrlf=false")
                     (if file (list "-c" (concat "alias.xide=!" args) "xide") args))
             (lambda (said)
               (when timer (cancel-timer timer))
               (when file (ignore-errors (delete-file file)))
               (let ((out (and (eql 0 (car said)) (cdr said))))
                 (condition-case-unless-debug err (funcall then out)
                   (error (message "XIDE: undo: %s" (error-message-string err))
                          (when out (funcall then nil))))))))
    (when (processp p)
      (setf (xide-undo--place-process place) p)
      (setq timer (run-at-time xide-undo--patience nil
                               (lambda ()
                                 (when (process-live-p p)
                                   (setf (xide-undo--place-off place) "git takes too long here")
                                   (delete-process p))))))))

;;;; Snapshots

(defconst xide-undo--cannot "git cannot keep the files"
  "Why there was no snapshot, where the next one may be made all the same.")

(defun xide-undo--snapshot (place then)
  "Keep the files of PLACE as they are now, in the background.
THEN gets the tree that has them, or nil when they cannot be kept."
  (when (eq (xide-undo--place-off place) xide-undo--cannot) (setf (xide-undo--place-off place) nil))
  (cond ((or xide--exiting (xide-undo--place-off place)) (funcall then nil))
        ((xide-undo--place-waiting place) (push then (xide-undo--place-late place)))
        (t (setf (xide-undo--place-waiting place) (list then))
           ;; what you see comes first
           (run-at-time 0 nil #'xide-undo--keep place))))

(defconst xide-undo--ls
  '("ls-files" "-o" "-m" "-u" "-t" "-z" "--exclude-standard"
    ;; what Emacs puts beside a file while you edit it is not the agent's
    "--exclude=.#*" "--exclude=#*#" "--exclude=*~")
  "How git lists what is not as its index has it, and new files.")

(defun xide-undo--keep (place &optional again)
  "Make the snapshot that is waited for in PLACE.  AGAIN: it failed once."
  (let ((start (float-time))
        (fails (lambda ()
                 (if (not (or again (xide-undo--place-off place))) (xide-undo--keep place t)
                   (unless (xide-undo--place-off place) (setf (xide-undo--place-off place) xide-undo--cannot))
                   (xide-undo--kept place nil)))))
    (condition-case nil
        (progn
          (when (xide-undo--place-off place) (error "Gone"))
          (xide-undo--prepare place again)
          (xide-undo--git
           place (append xide-undo--ls (xide-undo--place-exclude place))
           (lambda (out)
             (let ((names (and out (xide-undo--listed place out))) (tree (xide-undo--place-tree place)))
               (cond ((not out) (funcall fails))
                     ((and (null names) tree) (xide-undo--kept place tree))
                     (t (xide-undo--git
                         place (concat (when (xide-undo--slow-p place (- (float-time) start))
                                         "git update-index -q --refresh; ")
                                       "git update-index --add --remove --replace -z --stdin <\"$XIDE_NAMES\" && git write-tree")
                         (lambda (tree) (if tree (xide-undo--kept place (string-trim tree)) (funcall fails)))
                         :names names)))))))
      (error (funcall fails)))))

(defun xide-undo--slow-p (place seconds)
  "Non-nil when git is to note the times of all files in PLACE.
It took SECONDS to see what has changed: the times in its index are not
those of the files, maybe, and it has read them all."
  (when (and (> seconds 0.5) (> (- (float-time) (or (xide-undo--place-refreshed place) 0)) 600))
    (setf (xide-undo--place-refreshed place) (float-time))))

(defun xide-undo--kept (place tree)
  "The files of PLACE are in TREE now, or cannot be kept: tell who waits."
  (let ((waiting (nreverse (xide-undo--place-waiting place))) (late (nreverse (xide-undo--place-late place))))
    (setf (xide-undo--place-tree place) tree (xide-undo--place-process place) nil
          (xide-undo--place-waiting place) nil (xide-undo--place-late place) nil)
    (dolist (f waiting)
      (condition-case-unless-debug err (funcall f tree)
        (error (message "XIDE: undo: %s" (error-message-string err)))))
    (dolist (f late) (xide-undo--snapshot place f))))

(defun xide-undo--prepare (place anew)
  "Have a store for this week's snapshots of PLACE, with an index.
That begins as a copy of yours, with its time: by the times in it git
knows which files it need not read.  ANEW: begin with it again."
  (let* ((git (xide-undo--place-git place))
         (store (expand-file-name (format-time-string "xide/%G-%V/") git)) (yours (expand-file-name "index" git)))
    (when (or anew (not (equal store (xide-undo--place-store place))) (not (file-directory-p store)))
      ;; (of a work tree that was deleted, no part is to come back)
      (unless (file-directory-p git) (error "Gone"))
      ;; a file that only you may read stays yours alone
      (with-file-modes #o700 (make-directory (expand-file-name "objects" store) t))
      (setf (xide-undo--place-store place) store (xide-undo--place-tree place) nil)
      (let ((index (xide-undo--index place)))
        (dolist (f (list index (concat index ".lock"))) (when (file-exists-p f) (delete-file f)))
        (when (file-exists-p yours) (copy-file yours index t t)))
      (unless anew (xide-undo--sweep (xide-undo--old-stores place))))))

(defun xide-undo--old-stores (place)
  "The stores of PLACE that are neither this week's nor last week's."
  (let ((keep (mapcar (lambda (days) (format-time-string "%G-%V" (time-subtract nil (* days 24 3600)))) '(0 7))))
    (seq-remove (lambda (dir) (member (file-name-nondirectory (directory-file-name dir)) keep))
                (xide-undo--stores place))))

(defun xide-undo--sweep (dirs)
  "Delete DIRS, old stores, bit by bit: there may be thousands of files in them."
  (when-let* ((dir (car dirs)))
    (let* ((objects (expand-file-name "objects" dir))
           (part (and (file-directory-p objects) (car (directory-files objects t "\\`[^.]" t)))))
      (unless (and (condition-case nil (progn (delete-directory (or part dir) t) t) (error nil)) part)
        (pop dirs))
      (run-at-time 0.1 nil #'xide-undo--sweep dirs))))

(defun xide-undo--clean ()
  "Emacs exits: its indexes and the like go, the snapshots stay."
  (maphash (lambda (_ place)
             (when-let* ((store (xide-undo--place-store place)))
               (dolist (f (ignore-errors (directory-files store t (format "\\`[a-z]+-%d\\(?:[^0-9]\\|\\'\\)" (emacs-pid)))))
                 (ignore-errors (if (file-directory-p f) (delete-directory f t) (delete-file f))))))
           xide-undo--places))

;;;; What is kept, and what is not

(defun xide-undo--listed (place out)
  "The names of what has changed in PLACE, by OUT, what git listed.
Without what would take too long to keep, or too much room."
  (let ((top (xide-undo--place-top place)) (left (xide-undo--place-left place)) (sum 0) (new nil) (names nil)
        (links (make-hash-table :test #'equal)))
    ;; "? NAME" for a new file, "C MODE ID STAGE\tNAME" for another: in the
    ;; middle of a merge it is there several times
    (dolist (entry (split-string out "\0" t))
      (let* ((fresh (string-prefix-p "? " entry))
             (name (substring entry (if fresh 2 (1+ (string-search "\t" entry))))))
        ;; what was left out stays out: else it would look like an agent's work
        (if fresh (unless (gethash name left) (push name new))
          (unless (equal name (car names)) (push name names)))))
    ;; a folder has become a link: git does not take what it had for changed
    ;; files, which would be those that the link leads to
    (setq names (seq-remove (lambda (name) (xide-undo--beyond-link-p top (file-name-directory name) links)) names))
    (while (when-let* (((> (length new) xide-undo--max-new)) (dir (xide-undo--crowded new)) (n (length new)))
             (setq new (seq-remove (lambda (name) (string-prefix-p dir name)) new))
             (puthash dir (format "%d new files" (- n (length new))) left)
             (push (concat "--exclude=/" (replace-regexp-in-string "[][*?\\\\]" "\\\\\\&" dir))
                   (xide-undo--place-exclude place))))
    (seq-filter (lambda (name)
                  (let* ((attrs (file-attributes (concat top name)))
                         (file (and attrs (null (file-attribute-type attrs)))) (size (if file (file-attribute-size attrs) 0))
                         (why (cond ((string-suffix-p "/" name) "a repository of its own")
                                    ((> size xide-undo--max-file)
                                     (format "larger than %s" (file-size-human-readable xide-undo--max-file)))
                                    ((> (+ sum size) xide-undo--max-all) "too much to keep")
                                    ((and file (not (file-readable-p (concat top name)))) "not readable"))))
                    (if why (progn (puthash name why left) nil)
                      (cl-incf sum size))))
                ;; where a file has become a folder, or a folder a file, what
                ;; was there goes first: git goes through them in this order
                (nconc names new))))

(defun xide-undo--beyond-link-p (top dir known)
  "Non-nil when DIR, a folder below TOP or nil, is a link or is in one.
KNOWN has the folders that were looked at."
  (when dir
    (let ((said (gethash dir known 'new)))
      (if (not (eq said 'new)) said
        (puthash dir (or (xide-undo--beyond-link-p top (file-name-directory (directory-file-name dir)) known)
                         (and (file-symlink-p (concat top (directory-file-name dir))) t))
                 known)))))

(defun xide-undo--crowded (names)
  "The folder that is full of NAMES, new files: node_modules/, say; or nil.
That is as far down as most of them are together."
  (let* ((step (1+ (/ (length names) 4000)))
         (some (cl-loop for n in names by (lambda (l) (nthcdr step l)) collect n)) (dir "") (down t))
    (while down
      (let ((count (make-hash-table :test #'equal)) (most nil))
        (dolist (n some)
          (when-let* (((string-prefix-p dir n)) (end (string-search "/" n (length dir))))
            (cl-incf (gethash (substring n 0 (1+ end)) count 0))))
        ;; a folder of many folders goes as a whole
        (when (or (string-empty-p dir) (<= (hash-table-count count) 20))
          (maphash (lambda (d n) (when (and (> (* n step) (/ xide-undo--max-new 4)) (> n (gethash most count 0))) (setq most d)))
                   count))
        (setq down most dir (or most dir))))
    (unless (string-empty-p dir) dir)))

;;;; Turns
;;
;; An agent keeps what its last turns changed (`xide-agent-turns'), plists,
;; the newest first:
;; :time      when it began
;; :text      what it was about, short
;; :before    the tree with the files as they were, and :after
;; :open      it is not over, or its last snapshot is not there yet
;; :acted     it used a tool that may change files
;; :late      it was at work before git had seen the files: :before may have
;;            some of what it did
;; :lost      why it cannot be taken back, if that is so
;; :own       the files its tools wrote: (NAME . NEW), NEW if it made it
;; :others    files that somebody else changed meanwhile: (NAME . WHO), WHO a
;;            list when it was a tool of another agent
;; :with      the agents that were at work in the same place
;; :of        the turn of its parent that it goes on from, by its :time
;; :left      changed, but in no snapshot: (NAME . WHY)
;; :log       how long git's log of HEAD was when it began
;; :commits   the titles of the commits that were made
;; :back      taken back: a plist with :time, the :files, and the trees
;;            :before and :after that
;; :told      the files that the agent knows to be taken back
;; :piece     it is no turn, but one change that you took out of the files in
;;            a diff (see xide-review.el): it is there while it is taken back
;;
;; A NAME is as seen from the top of the work tree.

(defvar xide-undo--at-work nil "The agents that have an open turn.")

(defvar xide-undo--then nil "What is to be called when a turn is over: (TURN . FUNCTION).")

(defun xide-undo--open (agent)
  "The turn of AGENT that is not over yet, or nil."
  (let ((turn (car (xide-agent-turns agent))))
    (and (plist-get turn :open) turn)))

(defun xide-undo--for-p (agent)
  "Non-nil when there are to be snapshots of what AGENT does.
A mission has its own branches, with a commit for each step."
  (and xide-undo-snapshots (not (eq (xide-agent-mode agent) 'chat)) (not (xide-agent-read-only-p agent))
       (not (plist-get (xide-agent-role-spec agent) :mission))))

(defun xide-undo--beside (agent place)
  "The other agents that have an open turn in PLACE, where AGENT works."
  (seq-filter (lambda (a) (and (not (eq a agent)) (eq (xide-undo--place a) place))) xide-undo--at-work))

(defun xide-undo--begins (agent)
  "A turn of AGENT begins."
  (when-let* (((xide-undo--for-p agent)) (place (xide-undo--place agent)))
    (let* ((last (xide-undo--open agent)) (text (string-trim (or (xide-agent--request-text agent) "")))
           (with (delq nil (mapcar (lambda (a) (and (plist-get (xide-undo--open a) :acted) (xide-agent-name a)))
                                   (xide-undo--beside agent place))))
           (turn (list :time (float-time)
                       :text (xide-truncate (substring-no-properties (car (split-string text "\n"))) 60)
                       :before nil :after nil :open t :acted nil :late nil :lost nil :own nil :others nil :with with :of nil :left nil
                       :log (xide-undo--log-size place) :commits nil :back nil :told nil)))
      ;; (it had no end of its own, as this turn waited for it)
      (when last (plist-put last :open 'over))
      (push turn (xide-agent-turns agent))
      (cl-pushnew agent xide-undo--at-work)
      (xide-undo--snapshot place (lambda (tree)
                                   (when last (xide-undo--over agent last place tree))
                                   (plist-put turn :before tree)
                                   (when-let* ((its (xide-undo--of-parent agent :after tree)))
                                     (plist-put turn :of (plist-get its :time))))))))

(defun xide-undo--of-parent (agent key value)
  "The turn of AGENT's parent whose KEY is VALUE, unless that is nil."
  (when-let* ((value) (parent (xide-agent-parent-agent agent)))
    (seq-find (lambda (turn) (equal (plist-get turn key) value)) (xide-agent-turns parent))))

(defun xide-undo--joins (agent turn)
  "TURN of AGENT, a subagent, went on from one of its parent, and is part of it.
What tests and docs a turn got is taken back with it."
  (when-let* (((plist-get turn :after)) ((not (plist-get turn :lost)))
              (its (xide-undo--of-parent agent :time (plist-get turn :of))) ((not (plist-get its :back))))
    (plist-put its :after (plist-get turn :after))
    (dolist (key '(:own :others :with :left :commits))
      (plist-put its key (append (plist-get its key) (plist-get turn key))))
    (xide-agent-save-later (xide-agent-parent-agent agent))))

(defun xide-undo--acts (agent)
  "AGENT uses a tool that may change files."
  (when-let* ((turn (xide-undo--open agent)) ((not (plist-get turn :acted))) (place (xide-undo--place agent)))
    (plist-put turn :acted t)
    (unless (plist-get turn :before)
      (plist-put turn :late t)
      (plist-put turn :lost (or (xide-undo--place-off place) "it was at work before git had seen all files")))
    (dolist (a (xide-undo--beside agent place))
      (let ((other (xide-undo--open a)))
        (plist-put other :with (seq-union (plist-get other :with) (list (xide-agent-name agent))))))))

(defun xide-undo--not-theirs (place name who &optional but)
  "WHO changed the file NAME in PLACE, not the agents at work there, BUT one."
  (dolist (a (xide-undo--beside but place))
    (let ((turn (xide-undo--open a)))
      (plist-put turn :others (cons (cons name who) (plist-get turn :others))))))

(defun xide-undo--name (agent file place)
  "FILE, as AGENT sees it, as seen from the top of PLACE."
  (file-relative-name (expand-file-name file (xide-agent-root agent)) (xide-undo--place-top place)))

(defun xide-undo--inside-p (place name)
  "Non-nil when NAME is a file in PLACE, and in no repository within it."
  (let ((top (xide-undo--place-top place)))
    (and (not (string-match-p "\\`\\(?:\\.\\./\\|/\\)" name))
         (when-let* ((dir (locate-dominating-file (concat top name) ".git"))) (file-equal-p dir top)))))

(defun xide-undo--saved ()
  "You have saved a file: the agents at work did not change it that way."
  (when (and xide-undo--at-work buffer-file-name)
    (dolist (place (delete-dups (delq nil (mapcar #'xide-undo--place xide-undo--at-work))))
      (let ((name (file-relative-name (file-truename buffer-file-name) (file-truename (xide-undo--place-top place)))))
        (unless (string-prefix-p "../" name) (xide-undo--not-theirs place name "you saved it meanwhile"))))))

(defun xide-undo--ends (agent &optional turn tries)
  "TURN of AGENT, or the one that is open, is over.
TRIES: how often this has waited for what it ran to end."
  (when-let* ((turn (or turn (xide-undo--open agent))) ((eq (plist-get turn :open) t)) (place (xide-undo--place agent)))
    (cond ((not (plist-get turn :acted)) (xide-undo--over agent turn place nil))
          ;; you stopped it: that may take a moment
          ((and (eq (xide-agent-status agent) 'stopped) (xide-agent-cc-p agent) (xide-cc--ending agent)
                (< (or tries 0) 40))
           (run-at-time 0.1 nil #'xide-undo--ends agent turn (1+ (or tries 0))))
          (t (xide-undo--snapshot place (lambda (tree) (xide-undo--over agent turn place tree)))))))

(defun xide-undo--over (agent turn place tree)
  "TURN of AGENT has left the files of PLACE as TREE has them.
It is forgotten when it has changed none."
  (when (plist-get turn :open)
    (plist-put turn :open nil)
    (unless (xide-undo--open agent) (setq xide-undo--at-work (delq agent xide-undo--at-work)))
    (when (plist-get turn :acted)
      (plist-put turn :own (xide-undo--own agent turn place))
      (plist-put turn :left (xide-undo--left-since place (plist-get turn :time))))
    (if (not (and (plist-get turn :acted)
                  ;; (what one that was :late has changed, nobody can tell: the
                  ;; one before it must not be taken back in its place)
                  (or (and tree (plist-get turn :late)) (plist-get turn :own) (plist-get turn :left)
                      (not (equal (plist-get turn :before) tree)))))
        (setf (xide-agent-turns agent) (delq turn (xide-agent-turns agent)))
      (plist-put turn :after tree)
      (unless (or tree (plist-get turn :lost))
        (plist-put turn :lost (or (xide-undo--place-off place) "Emacs did not see the end of it")))
      (xide-undo--note-commits turn place)
      (xide-undo--joins agent turn)
      (when-let* ((old (nth xide-undo--max-turns (seq-remove (lambda (turn) (plist-get turn :piece)) (xide-agent-turns agent)))))
        (setf (xide-agent-turns agent) (seq-take-while (lambda (turn) (not (eq turn old))) (xide-agent-turns agent))))
      (xide-agent-save-later agent)
      (xide-agent--emit agent 'kept turn))
    (let ((thens (nreverse (seq-filter (lambda (then) (eq (car then) turn)) xide-undo--then))))
      (setq xide-undo--then (seq-difference xide-undo--then thens #'eq))
      (dolist (then thens)
        (condition-case err (funcall (cdr then))
          (user-error (message "%s" (error-message-string err))))))))

(defun xide-undo-when-over (agent then)
  "Call THEN once git has seen how AGENT's turn, which is over, left the files.
It gets `changed' when they have changed in that turn, or may have; `ran'
when the agent ran something, but they are as they were; nil when it only
read and talked; and `unknown', soon, when git does not look."
  (if-let* ((turn (xide-undo--open agent)))
      (push (cons turn (lambda ()
                         (funcall then (cond ((memq turn (xide-agent-turns agent)) 'changed) ((plist-get turn :acted) 'ran)))))
            xide-undo--then)
    (run-at-time 0 nil then 'unknown)))

(defun xide-undo-shows-p (turn)
  "Non-nil when there is a diff of what TURN changed."
  (and (plist-get turn :before) (plist-get turn :after) (not (plist-get turn :late))))

(defun xide-undo--own (agent turn place)
  "The files that AGENT's tools have written in TURN, for its :own."
  (let ((since (plist-get turn :time)) (own nil))
    (maphash (lambda (file pl)
               (when-let* ((edit (seq-find (lambda (e) (>= (or (plist-get e :time) 0) since)) (plist-get pl :edits))))
                 (push (cons (xide-undo--name agent file place) (and (plist-get edit :new) t)) own)))
             (xide-agent-touched agent))
    own))

(defun xide-undo--since-p (file time)
  "Non-nil when FILE has changed since TIME, or come there."
  (when-let* ((attrs (file-attributes file)))
    (time-less-p time (file-attribute-status-change-time attrs))))

(defun xide-undo--left-since (place time)
  "What the snapshots of PLACE leave out and has changed since TIME: (NAME . WHY)."
  (let ((out nil))
    (maphash (lambda (name why)
               (when (xide-undo--since-p (concat (xide-undo--place-top place) (directory-file-name name)) time)
                 (push (cons name why) out)))
             (xide-undo--place-left place))
    out))

(defun xide-undo--log-file (place)
  "Git's log of what was checked out in PLACE."
  (expand-file-name "logs/HEAD" (xide-undo--place-git place)))

(defun xide-undo--log-size (place)
  "Bytes of git's log of HEAD in PLACE."
  (or (file-attribute-size (file-attributes (xide-undo--log-file place))) 0))

(defun xide-undo--note-commits (turn place)
  "Note the commits that were made in TURN in PLACE.
Where git went to another commit, or merged one, the files came from
there: that is not for this to take back."
  (when (> (xide-undo--log-size place) (plist-get turn :log))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents (xide-undo--log-file place) nil (plist-get turn :log)))
      (while (re-search-forward "^\\([0-9a-f]+\\) \\([0-9a-f]+\\) [^\t\n]*\t\\(.*\\)$" nil t)
        (let ((old (match-string 1)) (new (match-string 2)) (what (match-string 3)))
          (cond ((equal old new))
                ((string-match "\\`\\(?:commit\\(?: (\\(?:initial\\|amend\\|cherry-pick\\))\\)?\\|cherry-pick\\|revert\\): " what)
                 (plist-put turn :commits (append (plist-get turn :commits) (list (substring what (match-end 0))))))
                ((not (plist-get turn :lost))
                 (plist-put turn :lost (format "git went to another commit in it (%s)" (xide-truncate what 60))))))))))

(defun xide-undo--forget (agent)
  "AGENT goes, and maybe its worktree with it."
  (setq xide-undo--at-work (delq agent xide-undo--at-work))
  (when-let* ((turn (xide-undo--open agent)))
    (plist-put turn :open nil)
    (setq xide-undo--then (seq-remove (lambda (then) (eq (car then) turn)) xide-undo--then)))
  (when-let* (((xide-agent-worktree agent)) (place (ignore-errors (xide-undo--place agent))))
    (remhash (xide-undo--place-git place) xide-undo--places)
    (setf (xide-undo--place-off place) "its worktree is gone")
    (when (process-live-p (xide-undo--place-process place)) (delete-process (xide-undo--place-process place)))))

(defun xide-undo-acts-p (agent call)
  "Non-nil when CALL, a tool that AGENT uses, may change files."
  (not (memq (if (xide-agent-cc-p agent) (xide-cc--kind call) (xide-agent--tool-kind (plist-get call :name)))
             '(read ask))))

(defun xide-undo--on-event (agent event &rest args)
  "Keep what AGENT does, at EVENT, for `xide-undo'."
  (pcase event
    ((or 'begins 'wake) (xide-undo--begins agent))
    ('tool-call (when (and (xide-undo--open agent) (xide-undo-acts-p agent (car args))) (xide-undo--acts agent)))
    ('touched (when (and xide-undo--at-work (eq (nth 1 args) 'edit))
                (xide-undo--acts agent)
                (when (or (cdr xide-undo--at-work) (not (memq agent xide-undo--at-work)))
                  (when-let* ((place (xide-undo--place agent)))
                    (xide-undo--not-theirs place (xide-undo--name agent (car args) place)
                                           (list (format "%s changed it meanwhile" (xide-agent-name agent))) agent)))))
    ('status (when (memq (car args) '(done error stopped)) (xide-undo--ends agent)))
    ((or 'destroyed 'unloaded) (xide-undo--forget agent))))

;; Last: the chat closes a turn while that is still open here.
(add-hook 'xide-agent-event-functions #'xide-undo--on-event t)

;;;; From one snapshot to another
;;
;; To take back and to bring back is the same: the files go from how they
;; are in one tree to how they are in another.  First all of it is made
;; ready, in a folder of its own; then, in one go, each file takes its
;; place.  One that has changed again since keeps that, if git can tell
;; the two apart; else it stays as it is.

(defun xide-undo--differing (fields)
  "FIELDS, two trees compared, as git prints it: a list of (NAME OLD NEW).
OLD and NEW are a file's mode and id, or nil where it is not there."
  (let ((out nil))
    (while fields
      (pcase-let ((`(,mode1 ,mode2 ,id1 ,id2 . ,_) (split-string (substring (pop fields) 1) " ")))
        (push (list (pop fields) (unless (equal mode1 "000000") (concat mode1 " " id1))
                    (unless (equal mode2 "000000") (concat mode2 " " id2)))
              out)))
    (nreverse out)))

(defun xide-undo--compare (place from to now names then)
  "Compare the trees FROM, TO and NOW of PLACE.
THEN gets a list, or nil: what differs between FROM and TO, and between
FROM and NOW, as from `xide-undo--differing'; the filter that each file
of the first goes through, (NAME _ FILTER); which of NAMES git ignores;
and the names of what is staged."
  (xide-undo--git
   place (format (concat "d='git diff-tree -r -z --no-renames --no-abbrev'; "
                         "$d %1$s %2$s && printf '/\\000' && $d %1$s %3$s && printf '/\\000' && { "
                         "$d --name-only %1$s %2$s | git check-attr -z --stdin filter; printf '/\\000'; "
                         "git check-ignore -z --stdin <\"$XIDE_NAMES\"; printf '/\\000'; "
                         "unset GIT_INDEX_FILE; git diff-index --cached -z --name-only HEAD; :; }")
                 from to now)
   (lambda (out)
     ;; (no file is called "/")
     (let ((parts nil) (part nil))
       (dolist (field (and out (split-string out "\0")))
         (if (equal field "/") (setq parts (cons (nreverse part) parts) part nil) (push field part)))
       (funcall then (pcase (nreverse parts)
                       (`(,changes ,since ,filters ,ignored)
                        (list (xide-undo--differing changes) (xide-undo--differing since) (seq-partition filters 3)
                              ignored (cdr part)))))))
   :names names :all t))

(defun xide-undo--buffers (place)
  "The buffers that visit files in PLACE: a table, name -> buffer."
  (let ((top (file-name-as-directory (file-truename (xide-undo--place-top place)))) (table (make-hash-table :test #'equal)))
    (dolist (b (buffer-list) table)
      (when-let* ((file (buffer-local-value 'buffer-file-truename b)) (file (expand-file-name file))
                  ((string-prefix-p top file)))
        (puthash (substring file (length top)) b table)))))

(defun xide-undo--plan (place compared why)
  "What has to change in PLACE by COMPARED, from `xide-undo--compare': (GO . STAY).
GO is a list of (NAME FROM TO NOW), what the file is in each tree; STAY
one of (NAME . REASON).  WHY says of a file why it has to stay, or nil,
or `none' for one that this is not about.  It gets its name, whether it
would be deleted, and whether files may have come into the snapshots
just because git ignores less than before."
  (pcase-let* ((`(,changes ,since ,filters) compared) (top (xide-undo--place-top place))
               (loosened (seq-some (lambda (c) (and (nth 2 c) (string-suffix-p ".gitignore" (car c)))) changes))
               (now (make-hash-table :test #'equal)) (filter (make-hash-table :test #'equal))
               (buffers (xide-undo--buffers place)) (go nil) (stay nil)
               (all-p (lambda (mode &rest states) (seq-every-p (lambda (s) (string-prefix-p mode (or s ""))) states))))
    (pcase-dolist (`(,name ,_ ,state) since) (puthash name (list state) now))
    (pcase-dolist (`(,name ,_ ,its) filters) (puthash name its filter))
    (pcase-dolist (`(,name ,from ,to) changes)
      (let* ((cur (if-let* ((s (gethash name now))) (car s) from)) (buffer (gethash name buffers))
             (reason (cond
                      ((equal cur to) 'none)
                      ((funcall why name (null to) loosened))
                      ((or (funcall all-p "160000" from) (funcall all-p "160000" to)) "a repository of its own")
                      ;; (`lfs' and `git-crypt' give back what they were given)
                      ((not (member (gethash name filter) '(nil "unspecified" "unset" "set" "lfs" "git-crypt")))
                       (format "git keeps it without what the filter %s takes out" (gethash name filter)))
                      ((and buffer (buffer-modified-p buffer)) "it has unsaved changes in Emacs")
                      ((not (or (equal cur from) (funcall all-p "100" from to cur))) "it has changed again since")
                      ((gethash name (xide-undo--place-left place)))
                      ;; (a folder there may go with the files that are in it)
                      ((and (null cur) (not (memq (file-attribute-type (file-attributes (concat top name))) '(nil t))))
                       "something else is there now"))))
        (cond ((eq reason 'none))
              (reason (push (cons name reason) stay))
              (t (push (list name from to cur) go)))))
    (cons go stay)))

(defun xide-undo--make-ready (place back go then)
  "Write the files of GO, a plan for PLACE, into the folder BACK, all ready.
Under \"0/\" in it are those that go back to what they were.  One that has
changed again since is under \"2/\", with that change, and without the one
that is taken back.  THEN gets the names of those where the two cannot be
told apart, or t when git could not write the files at all."
  (let ((again nil) (names nil))
    (pcase-dolist (`(,name ,from ,to ,cur) go)
      (let ((entry (lambda (state stage) (push (format "%s %d\t%s" state stage name) names))))
        (cond ((null to))
              ((equal cur from) (funcall entry to 0))
              (t (push name again)
                 (funcall entry from 1) (funcall entry cur 2) (funcall entry to 3)))))
    (when (file-directory-p back) (delete-directory back t))
    (with-file-modes #o700 (make-directory back t))
    (xide-undo--git
     place (concat "git update-index -z --index-info <\"$XIDE_NAMES\" && { d=${GIT_INDEX_FILE%/*}; "
                   "git checkout-index -a -q --prefix=\"$d/0/\"; "
                   (when again "for s in 1 2 3; do git checkout-index -a -q --stage=$s --prefix=\"$d/$s/\"; done; ")
                   ":; }")
     (lambda (out) (if out (xide-undo--merge place back again nil then) (funcall then t)))
     :names (nreverse names) :index (concat back "index") :all t)))

(defun xide-undo--merge (place back names failed then)
  "Merge each of NAMES, files in the folder BACK, from \"1/\" and \"3/\" into \"2/\".
THEN gets those of which that is not possible, and FAILED."
  (if (null names) (funcall then failed)
    (xide-undo--git place (append '("merge-file" "-q") (mapcar (lambda (n) (concat back n (car names))) '("2/" "1/" "3/")))
                    (lambda (out) (xide-undo--merge place back (cdr names) (if out failed (cons (car names) failed)) then)))))

(defun xide-undo--lfs (place file)
  "What FILE, a pointer of git lfs, stands for: a file, or t if that is gone.
nil when FILE is none.  Git writes one where git lfs was told not to
fetch the files (--skip-smudge), and for a file that is no longer its."
  (let ((attrs (file-attributes file)))
    (when (and attrs (null (file-attribute-type attrs)) (< 100 (file-attribute-size attrs) 1024))
      (with-temp-buffer
        (insert-file-contents-literally file)
        (when (looking-at "version https://git-lfs\\.github\\.com/spec/v1\n\\(?:ext-.*\n\\)*oid sha256:\\(\\(..\\)\\(..\\)[0-9a-f]\\{60\\}\\)\n")
          (let ((object (expand-file-name (string-join (mapcar #'match-string '(2 3 1)) "/")
                                          (expand-file-name "lfs/objects" (xide-undo--place-common place)))))
            (if (file-exists-p object) object t)))))))

(defun xide-undo--put (place back entry start)
  "Put the file of ENTRY, from a plan for PLACE, in its place, or delete it.
It is ready in the folder BACK.  What has changed after START stays: an
error says so."
  (pcase-let* ((`(,name ,from ,to ,cur) entry)
               (top (xide-undo--place-top place)) (file (concat top name)) (attrs (file-attributes file))
               (new (concat back (if (equal cur from) "0/" "2/") name)))
    (when (and attrs (time-less-p start (file-attribute-status-change-time attrs))) (error "it changed just now"))
    (when (eq (file-attribute-type attrs) t) (error "a folder is there now"))
    (if (null to)
        (let ((dir name))
          (when attrs (delete-file file))
          ;; the folders it was alone in go with it
          (while (and (setq dir (file-name-directory (directory-file-name dir)))
                      (ignore-errors (delete-directory (concat top dir)) t))))
      (unless (file-attributes new) (error "its snapshot is gone"))
      (let ((dir name))
        (while (setq dir (file-name-directory (directory-file-name dir)))
          (when-let* ((a (file-attributes (concat top (directory-file-name dir)))))
            (unless (eq (file-attribute-type a) t) (error "%s is no folder now" dir)))))
      (make-directory (file-name-directory file) t)
      ;; it had its content, which git lfs still has
      (when-let* ((lfs (xide-undo--lfs place new)) ((not (and attrs (xide-undo--lfs place file)))))
        (cond ((stringp lfs) (let ((modes (file-modes new))) (copy-file lfs new t) (set-file-modes new modes)))
              (attrs (error "git lfs has its content no more"))))
      ;; who may read it stays as it is
      (when (and attrs (null (file-attribute-type attrs)) (not (file-symlink-p new)))
        (let ((modes (file-modes file)) (was (substring from 0 6)) (is (substring to 0 6)))
          (set-file-modes new (cond ((equal was is) modes)
                                    ((equal is "100755") (logior modes (ash (logand modes #o444) -2)))
                                    (t (logand modes #o666))))))
      ;; Beside it first: from one file system to another Emacs copies, into
      ;; what is there, be that a link to something else, and the disk may
      ;; be full half way.
      (let ((beside (make-temp-name (expand-file-name ".xide-" (file-name-directory file)))))
        (unwind-protect (progn (rename-file new beside) (rename-file beside file t))
          (ignore-errors (delete-file beside)))))))

(defun xide-undo--move (agent place from to names why then)
  "Have the files of PLACE as in the tree TO where they are as in the tree FROM.
THEN gets a plist: :done, the names of those that changed; :stay, the
others, (NAME . REASON); the trees :before and :after that; :ignored,
which of NAMES git ignores, and :staged, what is staged.  Or a string:
why nothing was done.  WHY as for `xide-undo--plan'.  It is AGENT's work:
it must not be at work again by then."
  (let ((start (float-time)) (gone "git does not have its snapshots any more"))
    (xide-undo--snapshot
     place
     (lambda (now)
       (if (not now) (funcall then (or (xide-undo--place-off place) "Emacs exits"))
         (xide-undo--compare
          place from to now names
          (lambda (compared)
            (if (not compared) (funcall then (or (xide-undo--place-off place) gone))
              (pcase-let ((`(,go . ,stay) (xide-undo--plan place compared why))
                          (back (concat (xide-undo--index place) "-back/")))
                (xide-undo--make-ready
                 place back go
                 (lambda (failed)
                   (cond
                    ((eq failed t) (funcall then gone))
                    ((memq (xide-agent-status agent) '(working waiting))
                     (funcall then (format "%s is at work again" (xide-agent-name agent))))
                    (t (xide-undo--swap place back go failed stay start compared now then))))))))))))))

(defun xide-undo--swap (place back go failed stay start compared now then)
  "The last step of `xide-undo--move': each file of GO takes its place.
Not those in FAILED."
  (let ((done nil))
    ;; what goes makes room for what comes
    (dolist (entry (append (seq-remove #'caddr go) (seq-filter #'caddr go)))
      (let ((name (car entry)))
        (condition-case err
            (if (member name failed) (error "it has changed again since, in the same place")
              (xide-undo--put place back entry start)
              (push name done))
          (error (push (cons name (error-message-string err)) stay)))))
    (ignore-errors (delete-directory back t))
    ;; Emacs's buffers follow, and nobody who is at work there has done it
    (let ((buffers (xide-undo--buffers place)))
      (dolist (name done)
        (when-let* ((b (gethash name buffers)) ((file-exists-p (buffer-file-name b))))
          (xide--revert-visiting (buffer-file-name b)))
        (xide-undo--not-theirs place name "it was taken back or brought back meanwhile")))
    (let ((said (list :done (sort done #'string<) :stay stay :before now :after now
                      :ignored (nth 3 compared) :staged (nth 4 compared))))
      (if (null done) (funcall then said)
        (xide-undo--snapshot place (lambda (tree) (funcall then (plist-put said :after tree))))))))

;;;; Taking back, and bringing back

(defvar xide-undo--moving nil "Non-nil while the files of a turn change.")

(defun xide-undo--why-not (turn place)
  "For `xide-undo--plan': why a file stays when TURN is taken back in PLACE."
  (let ((own (plist-get turn :own)) (others (plist-get turn :others)) (with (plist-get turn :with))
        (top (xide-undo--place-top place)) (time (plist-get turn :time)))
    (lambda (name delete loosened)
      (let ((mine (assoc name own)) (who (cdr (assoc name others))))
        (cond ((and (consp who) (not mine)) 'none)
              (who (if (consp who) (car who) who))
              ((and with (not mine)) (format "%s was at work here, too" (string-join with ", ")))
              ;; what you lose by mistake is worse than what stays
              ((and delete (if mine (not (cdr mine))
                             (or loosened (not (xide-undo--since-p (concat top name) time)))))
               "it may have been there before"))))))

(defun xide-undo--go (agent turn again)
  "Take back what TURN of AGENT changed; AGAIN: bring it back."
  (let* ((text (plist-get turn :text)) (back (plist-get turn :back)) (place (xide-undo--place agent))
         (only (make-hash-table :test #'equal)) (own (mapcar #'car (plist-get turn :own))) (out nil)
         (trees (if again back turn)))
    (cond (xide-undo--moving (user-error "Git is at it already"))
          ((not place) (user-error "%s works in no git repository any more" (xide-agent-name agent)))
          ((plist-get turn :lost) (user-error "“%s” cannot be taken back: %s" text (plist-get turn :lost)))
          ((not (plist-get turn :after)) (user-error "“%s” has changed no file" text))
          ((and back (not again)) (user-error "“%s” is taken back already (C-u C-c C-u brings it back)" text))
          ((and again (not back)) (user-error "“%s” is not taken back" text)))
    (dolist (f (plist-get back :files)) (puthash f t only))
    (setq out (seq-remove (lambda (f) (xide-undo--inside-p place f)) own)
          xide-undo--moving t)
    (xide-undo--move
     agent place (plist-get trees :after) (plist-get trees :before) (unless again (seq-difference own out))
     (if again (lambda (f &rest _) (unless (gethash f only) 'none)) (xide-undo--why-not turn place))
     (lambda (said)
       (setq xide-undo--moving nil)
       (if (stringp said) (xide-agent--emit agent 'info (format "“%s” stays as it is: %s" text said))
         (let ((done (plist-get said :done)))
           (unless again
             (plist-put said :stay (append (plist-get said :stay) (plist-get turn :left)
                                           (mapcar (lambda (f) (cons f "git ignores it")) (plist-get said :ignored))
                                           (mapcar (lambda (f) (cons f "outside the repository")) out))))
           (cond (done (plist-put turn :back (unless again (list :time (float-time) :files done
                                                                 :before (plist-get said :before)
                                                                 :after (plist-get said :after)))))
                 ;; all is as it was before: the next time it is about the turn before this one
                 ((null (plist-get said :stay)) (setf (xide-agent-turns agent) (remq turn (xide-agent-turns agent)))))
           (when (plist-get turn :piece) (xide-undo--tidy agent))
           ;; the turn that it was a part of ends without it now, or with it again
           (when-let* ((its (xide-undo--of-parent agent :after (plist-get said :before))))
             (plist-put its :after (plist-get said :after)))
           (xide-agent-save-later agent)
           (xide-agent--emit agent 'undone turn said again)
           (let* ((stay (plist-get said :stay)) (why (delete-dups (mapcar #'cdr stay))))
             (message "%s%s"
                      (if (and done (plist-get turn :piece)) (format (if again "Put back in: %s" "Took out: %s") text)
                        (format "%s “%s”: %s" (cond ((not done) "Nothing changed for") (again "Brought back") (t "Took back")) text
                                (cond (done (xide-count (length done) "file")) ((and why (null (cdr why))) (car why)) (t "see the chat"))))
                      (if (and done stay) (format ", %d left alone (see the chat)" (length stay)) "")))))))))

(defun xide-undo (&optional agent again turn)
  "Take back what the last turn of AGENT (default: the focused one) changed.
That is all that changed in its files meanwhile, also by the commands it
ran; once more, and the turn before it is taken back.  What you saved
meanwhile stays, and so does what has changed since.
AGAIN, a prefix argument: bring back what was taken back last.
TURN: the turn that this is about."
  (interactive (list nil current-prefix-arg))
  (let* ((agent (or agent (xide-active-agent) (user-error "No focused agent"))) (name (xide-agent-name agent))
         (open (xide-undo--open agent)) (checks (xide-pipeline-running-p agent))
         ;; (XIDE starts one again without a word: nothing is lost with it)
         (ask (and checks (not (xide-pipeline-only-check-p agent))))
         (go (lambda ()
               (xide-undo--go agent (or turn (xide-undo--next agent again)
                                        (user-error "%s" (xide-undo--nothing agent again)))
                              again))))
    (when (memq (xide-agent-status agent) '(working waiting))
      (unless (plist-get open :acted) (user-error "%s is at work, and has changed nothing yet" name))
      (unless (y-or-n-p (format "Stop %s and take back what it has changed in this turn? " name))
        (user-error "Nothing is taken back"))
      (setq turn open again nil))
    (when (and ask (not (y-or-n-p (format "Stop %s's checks and take back what they are about? " name))))
      (user-error "Nothing is taken back"))
    (when checks (xide-pipeline-cancel agent))
    (if (not open) (funcall go)
      ;; its last snapshot is not there yet
      (push (cons open go) xide-undo--then)
      (when (memq (xide-agent-status agent) '(working waiting)) (xide-agent-stop agent)))))

(defun xide-undo--tidy (agent)
  "Forget what was taken out of AGENT's changes and is there again.
Unless it was told that it is not: it is to hear of that first."
  (setf (xide-agent-turns agent)
        (seq-remove (lambda (turn) (and (plist-get turn :piece) (not (plist-get turn :back)) (not (plist-get turn :told))))
                    (xide-agent-turns agent))))

(defun xide-undo--next (agent again)
  "The turn of AGENT that is to be taken back next, or AGAIN, brought back."
  (if (not again)
      (seq-find (lambda (turn) (not (or (plist-get turn :open) (plist-get turn :back) (plist-get turn :piece))))
                (xide-agent-turns agent))
    (car (sort (seq-filter (lambda (turn) (plist-get turn :back)) (xide-agent-turns agent))
               (lambda (a b) (> (plist-get (plist-get a :back) :time) (plist-get (plist-get b :back) :time)))))))

(defun xide-undo--nothing (agent again)
  "Why nothing of AGENT's can be taken back, or AGAIN, brought back."
  (let ((name (xide-agent-name agent)) (place (xide-undo--place agent)))
    (cond (again (format "Nothing that %s changed was taken back" name))
          ((not (xide-undo--for-p agent)) (format "There are no snapshots of what %s does" name))
          ((not place) (format "%s works in no git repository: there are no snapshots" name))
          ((xide-undo--place-off place) (format "There are no snapshots: %s" (xide-undo--place-off place)))
          (t (format "%s has changed nothing that could be taken back" name)))))

(defun xide-undo--files (files most)
  "FILES in one line, no more than MOST of them."
  (concat (string-join (seq-take files most) ", ")
          (when (nthcdr most files) (format " and %d more" (- (length files) most)))))

(defun xide-undo-news (agent)
  "What AGENT has to hear with your next message, or nil.
Its changes were taken back, and it does not know; or they are there again."
  (let ((news nil) (out nil) (in nil))
    (dolist (turn (reverse (xide-agent-turns agent)))
      (let ((files (plist-get (plist-get turn :back) :files)) (told (plist-get turn :told)) (text (plist-get turn :text)))
        (unless (equal files told)
          (cond ((not (plist-get turn :piece))
                 (push (format (if files "The user took back what you changed in the turn “%s”: these files are as they were before it: %s."
                                 "The user brought back what you changed in the turn “%s”, in these files: %s.")
                               text (xide-undo--files (or files told) 30))
                       news))
                (files (push text out))
                (t (push text in)))
          (plist-put turn :told files))))
    (when out
      (push (format "The user took these changes of yours out of the files again: %s.  Leave them out." (string-join (nreverse out) "; "))
            news))
    (when in
      (push (format "These changes of yours, which the user had taken out, are in the files again: %s." (string-join (nreverse in) "; "))
            news)
      (xide-undo--tidy agent))
    (when news
      (format "[XIDE: %s Read a file again before you edit it.]" (string-join (nreverse news) " ")))))

(provide 'xide-undo)
;;; xide-undo.el ends here
