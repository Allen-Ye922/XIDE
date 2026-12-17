;;; site-start.el --- XIDE bundle: load XIDE's boot file  -*- lexical-binding: t; -*-

;; This file sits in emacs\share\emacs\site-lisp\ of the XIDE bundle;
;; the boot file is in xide\ at the top of the bundle, four levels up.
(let ((boot (expand-file-name "../../../../xide/xide-boot.el"
                              (file-name-directory load-file-name))))
  (when (file-exists-p boot)
    (with-demoted-errors "XIDE boot: %S" (load boot nil t))))

;;; site-start.el ends here
