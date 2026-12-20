#!/usr/bin/env bash
# Build XIDE for Windows: XIDE bundled with GNU Emacs.
#
#   windows/build.sh              # -> dist/XIDE-<ver>-windows-x64.zip  (portable)
#                                 #    dist/XIDE-<ver>-windows-x64-setup.exe (installer)
#
# Runs on Linux (or WSL / MSYS2).  Needs: curl, unzip, zip, emacs (to
# check the sources and draw the icon), ImageMagick `convert', the MinGW
# cross compiler (x86_64-w64-mingw32-gcc, windres) and makensis.
#   Debian/Ubuntu: apt install curl unzip zip emacs imagemagick gcc-mingw-w64-x86-64 nsis
#
# Environment:
#   EMACS_WIN_VERSION   GNU Emacs Windows build to bundle (default 31.1_1)
#   EMACS_WIN_MIRROR    where to get it (default https://ftp.gnu.org/gnu/emacs/windows)
#   NO_INSTALLER=1      only build the portable zip

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/.." && pwd)
emacs_ver=${EMACS_WIN_VERSION:-31.1_1}
emacs_major=${emacs_ver%%.*}
mirror=${EMACS_WIN_MIRROR:-https://ftp.gnu.org/gnu/emacs/windows}
cache="$here/.cache"
dist="$repo/dist"
xide_ver=$(sed -n 's/^(defconst xide-version "\([^"]*\)".*/\1/p' "$repo/lisp/xide-core.el")
stage="$dist/stage/XIDE"
name="XIDE-$xide_ver-windows-x64"

say() { printf '\033[1;36m==>\033[0m %s\n' "$*"; }
need() { command -v "$1" >/dev/null || { echo "missing: $1 ($2)" >&2; exit 1; }; }

need curl curl; need unzip unzip; need zip zip; need emacs emacs
need convert imagemagick; need x86_64-w64-mingw32-gcc gcc-mingw-w64-x86-64
need x86_64-w64-mingw32-windres gcc-mingw-w64-x86-64
[ -n "${NO_INSTALLER:-}" ] || need makensis nsis

say "XIDE $xide_ver + GNU Emacs $emacs_ver"

# 1. Check that the sources compile cleanly (as `make compile' does).
say "checking the Lisp sources"
make -s -C "$repo" compile >/dev/null
make -s -C "$repo" clean
mkdir -p "$cache"
emacs -Q --batch -L "$repo/lisp" --eval "(setq byte-compile-error-on-warn t)" \
      --eval "(setq byte-compile-dest-file-function (lambda (_) \"$cache/boot-check.elc\"))" \
      -f batch-byte-compile "$here/xide-boot.el"

# 2. GNU Emacs for Windows, checked against the published SHA-256 sums.
zipname="emacs-$emacs_ver.zip"
sums="emacs-$emacs_ver-sha256sums.txt"
base="$mirror/emacs-$emacs_major"
if [ ! -f "$cache/$zipname" ]; then
  say "downloading $zipname"
  curl -fL --retry 3 -o "$cache/$zipname.part" "$base/$zipname"
  mv "$cache/$zipname.part" "$cache/$zipname"
fi
[ -f "$cache/$sums" ] || curl -fsSL -o "$cache/$sums" "$base/$sums" \
  || curl -fsSL -o "$cache/$sums" "$base/emacs-${emacs_ver%_*}-sha256sum.txt"
want=$(grep -E "[ *]$zipname\$" "$cache/$sums" | awk '{print $1}')
got=$(sha256sum "$cache/$zipname" | awk '{print $1}')
if [ -z "$want" ] || [ "$want" != "$got" ]; then
  echo "SHA-256 mismatch for $zipname (want ${want:-?}, got $got)" >&2
  rm -f "$cache/$zipname"; exit 1
fi
say "sha256 ok"

# 3. Stage the bundle.
say "staging $stage"
rm -rf "$dist/stage"
mkdir -p "$stage/emacs" "$stage/xide/lisp"
unzip -q "$cache/$zipname" -d "$stage/emacs"
emacs_dir_ver=$(ls "$stage/emacs/share/emacs" | grep -E '^[0-9]+\.[0-9]+' | head -1)
cp "$here/site-start.el" "$stage/emacs/share/emacs/site-lisp/site-start.el"
cp "$repo"/lisp/*.el "$stage/xide/lisp/"
cp -r "$repo/remote" "$stage/xide/remote"
cp "$here/xide-boot.el" "$stage/xide/"
cp "$repo/README.md" "$stage/xide/README.md"
sed -e "s/@XIDE_VERSION@/$xide_ver/g" -e "s/@EMACS_VERSION@/$emacs_ver/g" \
    -e "s/@EMACS_MAJOR@/$emacs_major/g" "$here/README.txt" | sed 's/$/\r/' > "$stage/README.txt"

# 4. Icon, from the logo XIDE draws itself.
say "drawing the icon"
emacs -Q --batch -L "$repo/lisp" \
      --eval "(progn (require 'xide-ui) (princ (xide-logo-svg 'lime 256 t)))" > "$cache/xide.svg" 2>/dev/null
convert -background none -density 384 "$cache/xide.svg" -resize 256x256 \
        -define icon:auto-resize=256,64,48,32,24,16 "$stage/xide/xide.ico"

# 5. XIDE.exe, the launcher.
say "building XIDE.exe"
IFS=. read -r v1 v2 v3 <<<"$xide_ver"
cp "$stage/xide/xide.ico" "$cache/xide.ico"
x86_64-w64-mingw32-windres -I "$cache" \
  -DXIDE_VER_COMMA="${v1:-0},${v2:-0},${v3:-0},0" -DXIDE_VER_STR="\\\"$xide_ver\\\"" \
  "$here/launcher/xide.rc" -O coff -o "$cache/xide-res.o"
x86_64-w64-mingw32-gcc -O2 -s -municode -mwindows -Wall -Wextra \
  -o "$stage/XIDE.exe" "$here/launcher/xide.c" "$cache/xide-res.o"

# 6. Portable zip.
say "zipping $name.zip"
mkdir -p "$dist"
rm -f "$dist/$name.zip"
(cd "$dist/stage" && zip -qr -9 "$dist/$name.zip" XIDE)

# 7. Installer.
if [ -z "${NO_INSTALLER:-}" ]; then
  say "building $name-setup.exe"
  makensis -V2 -DVERSION="$xide_ver" -DEMACS_VERSION="$emacs_ver" \
    -DSTAGE="$stage" -DLICENSE="$stage/emacs/share/emacs/$emacs_dir_ver/etc/COPYING" \
    -DOUTFILE="$dist/$name-setup.exe" "$here/installer.nsi"
fi

say "done"
ls -lh "$dist"/"$name"*
