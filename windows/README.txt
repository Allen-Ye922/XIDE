XIDE @XIDE_VERSION@ for Windows
===============================

XIDE is a multi-agent AI IDE built on GNU Emacs. This package carries its
own copy of GNU Emacs @EMACS_VERSION@, so nothing else of Emacs is needed.

Start
-----
  XIDE.exe            open the XIDE cockpit (asks for the project folder)
  XIDE.exe C:\code\x  open the cockpit on that folder
  Explorer            right-click a folder > "Open in XIDE" (installer only)

The first start compiles XIDE once (a few seconds), into
%LOCALAPPDATA%\XIDE.

What else you need
------------------
  * Git for Windows      https://git-scm.com/download/win
                         (or: winget install --id Git.Git -e)
  * Claude Code          in PowerShell: irm https://claude.ai/install.ps1 | iex

If either is missing, XIDE opens a setup page with buttons that install
them. Then press C-c a l and pick Claude Code to sign in with your
claude.ai account (Pro / Max): no API key needed.

Where things are
----------------
  emacs\         GNU Emacs @EMACS_VERSION@ (unchanged official build; adds
                 emacs\share\emacs\site-lisp\site-start.el, which loads XIDE)
  xide\lisp\     XIDE's Emacs Lisp sources
  xide\README.md the full XIDE manual (keys, panels, customization)

XIDE.exe sets HOME to your user profile (%USERPROFILE%) when HOME is not
set, so Emacs, git and Claude Code all use the same home: your init file
is %USERPROFILE%\.emacs.d\init.el and Claude Code finds its sign-in in
%USERPROFILE%\.claude. Starting emacs\bin\runemacs.exe directly gives you
a plain Emacs with the XIDE keys (C-c a a opens XIDE).

The terminal (C-c a `) runs cmd in Emacs's shell-mode: Windows Emacs has
no pseudo-terminals, so full-screen terminal programs don't work there.

License
-------
GNU Emacs is free software under the GNU General Public License v3
(emacs\share\emacs\*\etc\COPYING). Its source code, and the source of the
libraries bundled with it, are available from
https://ftp.gnu.org/gnu/emacs/ (emacs-@EMACS_MAJOR@ source) and
https://ftp.gnu.org/gnu/emacs/windows/emacs-@EMACS_MAJOR@/
(emacs-@EMACS_MAJOR@-deps-mingw-w64-src.zip).
