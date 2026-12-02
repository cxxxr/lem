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
