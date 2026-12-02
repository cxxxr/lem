#!/bin/sh
# Run Lem drawn by Clairn on SBCL (native/sbcl.lisp): the frontend of the
# native program without its build, to try a change in seconds.
#   frontends/clysm/native/run-sbcl.sh [FILE...]
# CLAIRN_DIR: Clairn's checkout (default ~/src/clairn); CLYSM_UI: clysm's
# ui (default ~/src/clysm/ui); ASDF: an ASDF 3.3.4 or later to load first
# (default clysm's third_party/asdf/asdf.lisp: Lem's packages need
# :local-nicknames of define-package).  Compiled files go to
# $TMPDIR/lem-sbcl (default /var/tmp/lem-sbcl).  LEM_SBCL_LOAD: a file
# to load before Lem starts (tracing, encapsulations).  kill -USR1 prints
# the backtraces of the threads.
set -e
here="$(cd "$(dirname "$0")" && pwd)"
frontend="$(dirname "$here")"
lem="$(cd "$frontend/../.." && pwd)"
clairn=${CLAIRN_DIR:-$HOME/src/clairn}
asdf=${ASDF:-$HOME/src/clysm/third_party/asdf/asdf.lisp}
out=${TMPDIR:-/var/tmp}/lem-sbcl; mkdir -p "$out"
deps=$lem/build/clysm/deps
[ -d "$deps/lem-mailbox" ] || { echo "run-sbcl.sh: no $deps/lem-mailbox (native/build.sh clones it)" >&2; exit 1; }
css=$out/lem.css
{ echo "#app { position: fixed; inset: 0; }"
  sed "s#url(fonts/#url(file://$frontend/fonts/#g" "$frontend/lem.css"; } > "$css"
[ "$out/asdf.fasl" -nt "$asdf" ] ||
  sbcl --noinform --non-interactive --no-userinit \
    --eval "(compile-file \"$asdf\" :output-file \"$out/asdf.fasl\")" >/dev/null 2>&1
# the extensions built into the native program (the same as in setup.lisp)
exts=""
for s in lem-base16-themes lem-clysm-lisp lem-c-mode lem-css-mode lem-go-mode lem-html-mode lem-js-mode \
         lem-json-mode lem-makefile-mode lem-markdown-mode lem-posix-shell-mode lem-python-mode \
         lem-rust-mode lem-sql-mode lem-toml-mode lem-typescript-mode lem-xml-mode lem-yaml-mode lem-vi-mode; do
  exts="$exts \"$s\""
done
files=""
for f in "$@"; do files="$files \"$f\""; done
exec sbcl --dynamic-space-size "${CLAIRN_HEAP_MB:-4096}" --noinform --non-interactive --no-userinit \
  --eval '(setf sb-impl::*default-external-format* :utf-8)' \
  --load "$out/asdf.fasl" \
  --load "$clairn/scripts/ui-sbcl.lisp" --load "$clairn/ui-backend/install.lisp" \
  --eval "(clairn-ui/window:install-sheets \"$css\")" \
  --load "$here/sbcl.lisp" \
  --eval "(progn
            (push #p\"$lem/\" asdf:*central-registry*)
            (push #p\"$frontend/\" asdf:*central-registry*)
            (push #p\"$deps/lem-mailbox/\" asdf:*central-registry*)
            (push #p\"$deps/micros/\" asdf:*central-registry*)
            (dolist (d (uiop:subdirectories #p\"$lem/extensions/\")) (push d asdf:*central-registry*)))" \
  --eval '(handler-bind ((warning (function muffle-warning)))
            (let ((*compile-verbose* nil) (*compile-print* nil))
              (ql:quickload (list "lem/core" "lem-paredit-mode" "cl-ppcre") :silent t)
              (push :clysm-native *features*)
              ;; (one system, as in setup.lisp: a quickload of each would load
              ;; Lem again after the frontend, which undoes what it sets)
              (eval (list (quote asdf:defsystem) "lem-clysm-native"
                          :depends-on (list "lem-clysm" '"$exts"')))
              (ql:quickload "lem-clysm-native" :silent t)))' \
  --eval '(install-editor-turns)' \
  ${LEM_SBCL_LOAD:+--load "$LEM_SBCL_LOAD"} \
  --eval "(progn (setf (symbol-value (find-symbol \"*CONTAINER*\" \"LEM-CLYSM\")) \"#app\")
                 (funcall (find-symbol \"MAIN\" \"LEM-CLYSM\") $files))" \
  --eval '(clairn-ui/window:run-installed-application :title "Lem")'
