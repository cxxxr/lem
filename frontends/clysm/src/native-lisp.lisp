;;;; native-lisp.lisp — Lem's Lisp mode in the native program, without
;;;; micros: the program has no backend of usocket (micros's server and
;;;; Lisp mode's connection to it are sockets), so Lisp mode does not
;;;; start its connection (self-connect) and edits as a mode of the text:
;;;; the syntax, the indentation, the parentheses.  What asks the Lisp
;;;; image (evaluation, completion of symbols, the REPL) says that there
;;;; is no connection.

(in-package :lem-clysm)

(setf lem-lisp-mode/test-api:*disable-self-connect* t)

(defun lem-lisp-mode/internal::check-connection ()
  (unless (lem-lisp-mode/internal::connected-p)
    (lem:editor-error "No Lisp to talk to: the native program has no micros yet")))

;;; (the argument list shown after a space, which asks the Lisp image: the
;;; method of ext/self-insert-hook.lisp, replaced by one that does nothing)
(defmethod lem-lisp-mode/self-insert-hook::execute :after
    ((mode lem-lisp-mode/internal::lisp-mode)
     (command lem-lisp-mode/self-insert-hook::self-insert)
     argument)
  (declare (ignore argument))
  nil)
