;;; run.el --- Run XIDE's tests, several at a time  -*- lexical-binding: t; -*-

;; make test                 every test
;; make test TESTS=remote    those whose names match a regexp
;; make test JOBS=1          one after the other (or any other number at a time)
;;
;; Without make: emacs -Q --batch -l test/run.el, with TESTS and JOBS in
;; the environment.
;;
;; Most of its time a test waits: for git, the mock CLI, a timer.  So more
;; of them run at a time than the machine has cores.  Each of the Emacs
;; processes takes the next test that no other one has taken, until none is
;; left; `xide-test--afresh' has every test start alike.  Those tagged
;; `slow' go first, as one that starts last would keep everything waiting.
;; What a test prints is shown if it fails.  One that takes its Emacs down
;; with it, or does not end, fails too, and a new Emacs takes the others.

(require 'seq)
(require 'subr-x)

(defconst xide-run--root (file-name-directory (directory-file-name (file-name-directory load-file-name))))

(defvar xide-run--limit 120 "Seconds after which a test is taken to hang.")

(defconst xide-run--work
  '(dolist (name (split-string (getenv "XIDE_TESTS")))
     ;; it is for the one that can make its folder
     (when (ignore-errors (make-directory (expand-file-name name (getenv "XIDE_TESTS_DIR"))) t)
       (message "@run test %s" name)
       (let* ((start (float-time)) (stats (ert-run-tests-batch (list 'member (intern name)))))
         (message "\n@run %s %.2f"
                  (cond ((= (ert-stats-completed-expected stats) 1) "passed")
                        ((= (ert-stats-skipped stats) 1) "skipped")
                        (t "FAILED"))   ; also one that was ended
                  (- (float-time) start)))))
  "What a worker does: run the tests that no other one has taken.")

(defvar xide-run--tests nil "The names of the tests to run, the slow ones first.")
(defvar xide-run--results nil "Of those that are over, (RESULT NAME), the last one first.")
(defvar xide-run--workers nil "The Emacs processes that run them.")
(defvar xide-run--dir nil "The folder for their temporary files, with one for each test that is taken.")

(defun xide-run--find ()
  "The names of the tests that $TESTS, a regexp, asks for: the slow ones first."
  (let (form slow others)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "test/xide-test.el" xide-run--root))
      (while (setq form (ignore-errors (read (current-buffer))))
        (when (eq (car-safe form) 'ert-deftest)
          (let ((name (symbol-name (nth 1 form))))
            (when (string-match-p (or (getenv "TESTS") "") name)
              (if (member ''(slow) form) (push name slow) (push name others)))))))
    (append (nreverse slow) (nreverse others))))

(defun xide-run--start ()
  "Start an Emacs that runs tests for as long as there are any."
  (let* ((default-directory xide-run--root)
         (process-environment
          (append (list (concat "XIDE_TESTS=" (string-join xide-run--tests " "))
                        (concat "XIDE_TESTS_DIR=" xide-run--dir)
                        (concat "TMPDIR=" (make-temp-file (expand-file-name "tmp" xide-run--dir) t)))
                  process-environment))
         (p (make-process
             :name "xide-tests" :buffer (generate-new-buffer " *xide-tests*") :noquery t :connection-type 'pipe
             :command (append
                       ;; Writing to a process that has just ended is an error,
                       ;; as in your Emacs: in batch mode it would be the end.
                       (unless (eq system-type 'windows-nt)
                         '("/bin/sh" "-c" "trap '' PIPE; exec \"$0\" \"$@\""))
                       (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                             "--eval" "(setq load-prefer-newer t)" "-L" "lisp" "-l" "test/xide-test.el"
                             "--eval" (prin1-to-string xide-run--work)))
             :filter #'xide-run--hear :sentinel #'xide-run--ended)))
    (push p xide-run--workers)
    ;; nobody is there to answer: a test that asks something fails at once
    (process-send-eof p)))

(defun xide-run--hear (p text)
  "Worker P says TEXT."
  (with-current-buffer (process-buffer p)
    (goto-char (point-max))
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward "^@run \\([a-zA-Z]+\\) \\(.*\\)\n" nil t)
      (let ((what (match-string 1)) (rest (match-string 2)) (said (buffer-substring (point-min) (match-beginning 0))))
        (delete-region (point-min) (point))
        (if (equal what "test")
            (progn (process-put p :test rest)
                   (process-put p :since (float-time))
                   (process-put p :why nil))
          (xide-run--done p what (string-to-number rest) said))))))

(defun xide-run--done (p result seconds said)
  "The test of worker P is over with RESULT after SECONDS; SAID is what it printed."
  (let ((name (process-get p :test)) (before (process-get p :before)))
    (process-put p :test nil)
    (process-put p :before (cons (string-remove-prefix "xide-test-" name) before))
    (push (list result name) xide-run--results)
    (when (equal result "FAILED")
      ;; without the sums around it, of this one test
      (message "\n%s" (string-trim (replace-regexp-in-string "\\`Running 1 tests.*\n\\|\nRan 1 tests[^z-a]*\\'" "" said)))
      (when before (message "This Emacs had run before: %s" (string-join (reverse before) " "))))
    (message "%9s  %3d/%d  %s (%.1f s)%s" result (length xide-run--results) (length xide-run--tests) name seconds
             (if-let* ((why (process-get p :why))) (concat ": " why) ""))))

(defun xide-run--ended (p _event)
  "Worker P ended.  If it had a test under way, that one failed."
  (unless (process-live-p p)
    (setq xide-run--workers (delq p xide-run--workers))
    (let ((said (with-current-buffer (process-buffer p) (buffer-string)))
          (how (format "its Emacs ended (%s %d)" (process-status p) (process-exit-status p))))
      (kill-buffer (process-buffer p))
      (cond ((process-get p :test)
             (unless (process-get p :why) (process-put p :why how))
             (xide-run--done p "FAILED" (- (float-time) (process-get p :since)) said)
             (xide-run--start))
            ((not (eq 0 (process-exit-status p)))
             (message "%s\nThe tests do not run: %s" said how)
             (kill-emacs 2))))))

(defun xide-run--watch ()
  "End the workers whose test does not end.
The signal SIGUSR2 has them show first what they are at."
  (dolist (p xide-run--workers)
    (let ((took (if (process-get p :test) (- (float-time) (process-get p :since)) 0)))
      (cond ((> took (+ xide-run--limit 5)) (delete-process p))
            ((and (> took xide-run--limit) (not (process-get p :why)))
             (process-put p :why (format "no end after %d s" took))
             (ignore-errors (signal-process p 'SIGUSR2)))))))

(defun xide-run ()
  "Run the tests and end Emacs, with 0 if all went well."
  (setq xide-run--tests (xide-run--find)
        xide-run--dir (make-temp-file "xide-tests" t))
  (add-hook 'kill-emacs-hook
            (lambda ()
              (dolist (p xide-run--workers) (set-process-sentinel p #'ignore) (delete-process p))
              (ignore-errors (delete-directory xide-run--dir t))))
  (let* ((start (float-time)) (n (length xide-run--tests)) (jobs (string-to-number (or (getenv "JOBS") "")))
         (jobs (min n (if (> jobs 0) jobs (max 4 (min 12 (* 3 (num-processors))))))))
    (dotimes (_ jobs) (xide-run--start))
    (while xide-run--workers
      (accept-process-output nil 0.5)
      (xide-run--watch))
    (let* ((names (lambda (result) (mapcar #'cadr (seq-filter (lambda (r) (equal (car r) result)) (reverse xide-run--results)))))
           (passed (length (funcall names "passed"))) (skipped (length (funcall names "skipped"))) (failed (funcall names "FAILED")))
      (message "\n%d of %d tests passed%s%s, %d at a time, in %.1f s" passed n
               (if failed (format ", %d FAILED" (length failed)) "")
               (if (> skipped 0) (format ", %d skipped" skipped) "")
               jobs (- (float-time) start))
      (dolist (name failed) (message "   FAILED  %s" name))
      (kill-emacs (if (and (> n 0) (= (+ passed skipped) n)) 0 1)))))

(xide-run)

;;; run.el ends here
