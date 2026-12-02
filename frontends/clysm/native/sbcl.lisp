;;;; native/sbcl.lisp — Lem drawn by Clairn, on SBCL (native/run-sbcl.sh)
;;;;
;;;; The native program (build.sh) takes long to build.  Here the same
;;;; frontend runs on SBCL with Clairn's backend of clysm's ui, as Clairn's
;;;; scripts/ui-sbcl runs a program of the ui: in seconds, with SBCL's
;;;; debugger and profiler.  The differences from the native program:
;;;;
;;;; - The editor thread is a thread of the OS (natively a green thread of
;;;;   clysm's, which runs only while the window waits).  A lock makes them
;;;;   take turns the same way: the editor holds it except while it waits
;;;;   for an event, the window while it handles one.
;;;; - Lem's subprocesses and tree-sitter (native libraries) are the
;;;;   frontend's stubs, as natively (setup.lisp).
;;;; - JS (a page's JavaScript) and SYS (clysm's internals) are stubs: the
;;;;   frontend uses them only in a page, and in forms that are evaluated
;;;;   when it is loaded.

(defpackage :js
  (:use :cl)
  (:export #:eval #:funcall #:call #:get #:set #:global #:js-value-p #:await #:can-await-p
           #:new #:object #:typeof #:to-octets #:js-error #:js-error-message)
  (:shadow #:eval #:funcall #:get #:set))
(in-package :js)
(defun eval (&rest args) (declare (ignore args)) nil)
(defun funcall (&rest args) (declare (ignore args)) nil)
(defun call (&rest args) (declare (ignore args)) nil)
(defun get (&rest args) (declare (ignore args)) nil)
(defun set (&rest args) (declare (ignore args)) nil)
(defun global (&rest args) (declare (ignore args)) nil)
(defun js-value-p (x) (declare (ignore x)) nil)
(defun await (x) x)
(defun can-await-p () nil)
(defun new (&rest args) (declare (ignore args)) nil)
(defun object (&rest args) (declare (ignore args)) nil)
(defun typeof (x) (declare (ignore x)) "undefined")
(defun to-octets (x) x)
(define-condition js-error (error) ())
(defun js-error-message (c) (princ-to-string c))

(defpackage :sys (:use :cl) (:export #:%defvar-host #:%exit))
(in-package :sys)
(defmacro %defvar-host (name form)
  `(defvar ,name (ignore-errors ,form)))
(defun %exit (code)
  (sb-ext:exit :code code :abort t))

(in-package :cl-user)

(let ((stubs (merge-pathnames "../stubs/" (make-pathname :name nil :type nil
                                                         :defaults *load-truename*))))
  (defun lem-sbcl-stub-search (name)
    (when (member name '("lem-process" "lem-tree-sitter") :test #'string=)
      (probe-file (merge-pathnames (format nil "~A/~A.system" name name) stubs)))))
(pushnew 'lem-sbcl-stub-search asdf:*system-definition-search-functions*)

;;; ---- the editor and the window take turns

(defvar *turn* (sb-thread:make-mutex :name "lem turn"))

(defun call-in-turn (function)
  (if (sb-thread:holding-mutex-p *turn*)
      (cl:funcall function)
      (sb-thread:with-mutex (*turn*) (cl:funcall function))))

;; the window's events
(sb-int:encapsulate 'clairn.platform:run-window 'lem-turn
                    (lambda (run handler &rest options)
                      (apply run (lambda (event canvas)
                                   (call-in-turn (lambda () (cl:funcall handler event canvas))))
                             options)))

(defun install-editor-turns ()
  "After Lem is loaded: its editor thread holds the turn, but while it waits
for an event; then the window is asked for a frame, as natively when the
editor yields (what it drew is shown)."
  ;; (the editor thread starts with SETUP)
  (sb-int:encapsulate (find-symbol "SETUP" "LEM-CORE") 'lem-turn
                      (lambda (setup &rest args)
                        (sb-thread:grab-mutex *turn*)
                        (apply setup args)))
  (eval (read-from-string
         "(defmethod lem/common/queue:dequeue :around ((queue lem/common/queue::concurrent-queue)
                                                       &key &allow-other-keys)
            (if (sb-thread:holding-mutex-p *turn*)
                (progn
                  (sb-thread:release-mutex *turn*)
                  (clairn.platform:post (lambda ()))
                  (unwind-protect (call-next-method)
                    (sb-thread:grab-mutex *turn*)))
                (call-next-method)))")))

;;; kill -USR1 the process: the backtraces of its threads, on stderr
(defvar *backtrace-lock* (sb-thread:make-mutex :name "backtraces"))
(sb-sys:enable-interrupt sb-unix:sigusr1
                         (lambda (&rest args)
                           (declare (ignore args))
                           (dolist (thread (sb-thread:list-all-threads))
                             (ignore-errors
                              (sb-thread:interrupt-thread
                               thread
                               (lambda ()
                                 (let ((text (with-output-to-string (out)
                                               (sb-debug:print-backtrace :stream out :count 40))))
                                   (sb-thread:with-mutex (*backtrace-lock*)
                                     (format *error-output* "~&--- ~A~%~A~%"
                                             (sb-thread:thread-name thread) text)
                                     (finish-output *error-output*)))))))))
