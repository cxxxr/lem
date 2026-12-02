#!/bin/sh
# Build Lem as a native program drawn by Clairn (a browser engine written
# in Common Lisp, https://github.com/cxxxr/clairn), without a browser:
#   frontends/clysm/native/build.sh [OUT]       (default build/clysm/native/lem)
# CLAIRN_DIR: Clairn's checkout (default ~/src/clairn); CLYSM: clysm's
# command (default ~/src/clysm/bin/clysm).  The C compiler runs
# CLYSM_NATIVE_JOBS at a time (default 8: each takes a few GB).
set -e
here="$(cd "$(dirname "$0")" && pwd)"
frontend="$(dirname "$here")"
lem="$(cd "$frontend/../.." && pwd)"
clairn=${CLAIRN_DIR:-$HOME/src/clairn}
out=${1:-$lem/build/clysm/native/lem}
mkdir -p "$(dirname "$out")"
deps=$lem/build/clysm/deps
locked() {  # the commit of the git source NAME in qlfile.lock
  sed -n "/^(\"$1\" \\./,/:version/s/.*:version \"git-\\([0-9a-f]*\\)\".*/\\1/p" "$lem/qlfile.lock"
}
clone() {   # clone REPOSITORY DIRECTORY COMMIT
  [ -d "$2" ] && return
  git init -q "$2"
  git -C "$2" fetch -q --depth 1 "$1" "$3"
  git -C "$2" checkout -q FETCH_HEAD
}
clone https://github.com/lem-project/lem-mailbox.git "$deps/lem-mailbox" "$(locked lem-mailbox)"
clone https://github.com/lem-project/micros.git "$deps/micros" "$(locked micros)"
# the style sheet of the page, with the fonts where they are
css=$(dirname "$out")/lem.css
{ echo "#app { position: fixed; inset: 0; }"
  sed "s#url(fonts/#url(file://$frontend/fonts/#g" "$frontend/lem.css"; } > "$css"
# the extensions (modes, themes), built in: a native program does not load
# systems when it runs (extensions.lisp loads them on a page)
exts=""
for s in lem-base16-themes lem-clysm-lisp lem-c-mode lem-css-mode lem-go-mode lem-html-mode lem-js-mode \
         lem-json-mode lem-makefile-mode lem-markdown-mode lem-posix-shell-mode lem-python-mode \
         lem-rust-mode lem-sql-mode lem-toml-mode lem-typescript-mode lem-xml-mode lem-yaml-mode lem-vi-mode; do
  exts="$exts --system $s"
done
exec "$clairn/scripts/ui-build" --load "$here/setup.lisp" --system lem-clysm $exts \
  "$out" "Lem" "$css" "$here/main.lisp"
