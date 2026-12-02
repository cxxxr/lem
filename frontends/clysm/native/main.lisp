;;;; native/main.lisp — Lem as a native program drawn by Clairn
;;;;
;;;; Clairn's scripts/ui-build makes the program: the window and the page
;;;; of the UI framework are Clairn's (its backend of clysm's ui), the
;;;; screen of Lem is put into its "#app", and Lem's editor runs in a thread
;;;; of its own (clysm's green threads natively: single-thread.lisp is for
;;;; a page).  This file runs when the program starts, before the window
;;;; opens; the window's loop then runs, and the editor when it waits.

(in-package :lem-clysm)

(setf *container* "#app")
;; (the file names on the command line, as `lem FILE...`)
(apply #'main (clairn.platform:command-line-arguments))
