#!/bin/bash
# Set up XIDE on macOS: Emacs, Claude Code, the XIDE sources and init.el.
# Safe to run again: each step is skipped when already done.
#   bash setup.sh            install into ~/XIDE
#   XIDE_DIR=~/src/XIDE bash setup.sh
set -euo pipefail

XIDE_DIR="${XIDE_DIR:-$HOME/XIDE}"
REPO="https://github.com/Allen-Ye922/XIDE.git"
say() { printf '\033[1;36m==>\033[0m %s\n' "$*"; }

# 1. Command line tools (git) and Homebrew
if ! xcode-select -p >/dev/null 2>&1; then
  say "Installing the Xcode command line tools (git) - confirm the dialog, then run this again"
  xcode-select --install || true
  exit 1
fi
if ! command -v brew >/dev/null 2>&1; then
  for b in /opt/homebrew/bin/brew /usr/local/bin/brew; do
    [ -x "$b" ] && eval "$("$b" shellenv)"
  done
fi
if ! command -v brew >/dev/null 2>&1; then
  say "Installing Homebrew"
  /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
  for b in /opt/homebrew/bin/brew /usr/local/bin/brew; do
    [ -x "$b" ] && eval "$("$b" shellenv)"
  done
fi

# 2. Emacs 29 or newer
EMACS=""
for e in /Applications/Emacs.app/Contents/MacOS/Emacs "$(command -v emacs || true)"; do
  [ -n "$e" ] && [ -x "$e" ] || continue
  v=$("$e" --batch --eval '(princ emacs-major-version)' 2>/dev/null || echo 0)
  if [ "$v" -ge 29 ]; then EMACS="$e"; break; fi
done
if [ -z "$EMACS" ]; then
  say "Installing GNU Emacs (Emacs.app)"
  brew install --cask emacs
  EMACS=/Applications/Emacs.app/Contents/MacOS/Emacs
fi
say "Emacs: $EMACS ($("$EMACS" --batch --eval '(princ emacs-version)'))"

# 3. Fonts XIDE prefers (optional, skipped if brew fails)
brew install --cask font-inter font-jetbrains-mono >/dev/null 2>&1 \
  && say "Fonts: Inter, JetBrains Mono" || say "Fonts skipped (XIDE falls back to SF Pro / Menlo)"

# 4. Claude Code
if ! command -v claude >/dev/null 2>&1 && [ ! -x "$HOME/.local/bin/claude" ]; then
  say "Installing Claude Code"
  curl -fsSL https://claude.ai/install.sh | bash
fi

# 5. XIDE sources
if [ -d "$XIDE_DIR/.git" ]; then
  say "Updating $XIDE_DIR"
  git -C "$XIDE_DIR" pull --ff-only
else
  say "Cloning XIDE into $XIDE_DIR"
  git clone "$REPO" "$XIDE_DIR"
fi
say "Compiling XIDE"
make -C "$XIDE_DIR" clean >/dev/null
make -C "$XIDE_DIR" compile EMACS="$EMACS" >/dev/null

# 6. init.el: Emacs reads the first of these that exists
INIT=""
for f in "$HOME/.emacs" "$HOME/.emacs.el" "$HOME/.emacs.d/init.el" "$HOME/.config/emacs/init.el"; do
  [ -f "$f" ] && { INIT="$f"; break; }
done
[ -n "$INIT" ] || { INIT="$HOME/.emacs.d/init.el"; mkdir -p "$HOME/.emacs.d"; touch "$INIT"; }
if grep -q ';;; XIDE begin' "$INIT"; then
  say "init.el already loads XIDE: $INIT"
else
  cp "$INIT" "$INIT.before-xide" 2>/dev/null || true
  say "Adding XIDE to $INIT (backup: $INIT.before-xide)"
  cat >>"$INIT" <<EOF

;;; XIDE begin
;; Emacs.app started from the Dock does not see your shell's PATH.
(dolist (dir (list "/opt/homebrew/bin" "/usr/local/bin" (expand-file-name "~/.local/bin")))
  (when (file-directory-p dir)
    (add-to-list 'exec-path dir)
    (setenv "PATH" (concat dir ":" (getenv "PATH")))))
(add-to-list 'load-path "$XIDE_DIR/lisp")
(autoload 'xide "xide" nil t)
(autoload 'xide-command-map "xide" nil nil 'keymap)
(global-set-key (kbd "C-c a") 'xide-command-map)
(context-menu-mode 1)
(setq gc-cons-threshold (* 32 1024 1024))
(require 'server)
(unless (server-running-p) (server-start))  ; emacsclient talks to this Emacs
;;; XIDE end
EOF
fi

cat <<EOF

Done. Next:
  1. open -a Emacs          (or: $EMACS)
  2. C-c a l -> Claude Code  (signs you in with your claude.ai account)
  3. C-c a a                 (opens XIDE; pick a project folder)
Update later:  bash $XIDE_DIR/mac/setup.sh
EOF
