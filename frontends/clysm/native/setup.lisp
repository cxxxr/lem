;;;; native/setup.lisp — where ASDF finds Lem's systems when Lem is built
;;;; as a native program drawn by Clairn (build.sh here loads it into the
;;;; image that builds the program, before the systems).

(require :asdf)
;; (the libraries: Quicklisp's, which clysm has)
(require :quicklisp)
(let* ((here (uiop:pathname-directory-pathname *load-truename*))
       (frontend (uiop:pathname-parent-directory-pathname here))
       (lem (merge-pathnames "../../" frontend))
       (deps (merge-pathnames "build/clysm/deps/" lem)))
  (push lem asdf:*central-registry*)
  (dolist (directory (uiop:subdirectories (merge-pathnames "extensions/" lem)))
    (push directory asdf:*central-registry*))
  (push (merge-pathnames "lem-mailbox/" deps) asdf:*central-registry*)
  (push (merge-pathnames "micros/" deps) asdf:*central-registry*)
  (load (merge-pathnames "setup.lisp" frontend))
  ;; (a native program has sockets of its own: Quicklisp's usocket, not
  ;; the one of a page, which cl+ssl's certificates need more of)
  (setf asdf:*central-registry*
        (remove-if (lambda (directory)
                     (search "contrib/world/usocket/" (namestring directory)))
                   asdf:*central-registry*)))

;;; The program is ONE system, which depends on the frontend and the
;;; extensions (built in: a native program does not load systems when it
;;; runs).  `clysm build` compiles each file that ASDF loads into the
;;; program, and a LOAD-SYSTEM of each extension would load lem/core again
;;; (ASDF does again the actions of the stubs, found by a search function,
;;; and of all that depends on them): the program would then run Lem's
;;; files again after the frontend's, which undo what the frontend sets
;;; (the encoding of files: "There is no class named NIL").  One
;;; LOAD-SYSTEM plans each action once.
(defparameter cl-user::*lem-native-extensions*
  '("lem-base16-themes" "lem-clysm-lisp" "lem-c-mode" "lem-css-mode" "lem-go-mode"
    "lem-html-mode" "lem-js-mode" "lem-json-mode" "lem-makefile-mode" "lem-markdown-mode"
    "lem-posix-shell-mode" "lem-python-mode" "lem-rust-mode" "lem-sql-mode" "lem-toml-mode"
    "lem-typescript-mode" "lem-xml-mode" "lem-yaml-mode" "lem-vi-mode")
  "The extensions built into the native program.")

(eval `(asdf:defsystem "lem-clysm-native"
         :description "Lem as a native program drawn by Clairn: the frontend and the extensions"
         :depends-on ("lem-clysm" ,@cl-user::*lem-native-extensions*)))
