(defpackage :lem/common/timer
  (:use :cl :alexandria)
  (:export
   :timer-manager
   :send-timer-notification
   :with-timer-manager
   :set-global-timer-manager
   :global-timer-manager
   :without-timer-manager-binding
   :running-timer
   :timer-error
   :timer
   :timer-name
   :timer-expired-p
   :make-timer
   :make-idle-timer
   :start-timer
   :stop-timer
   :with-idle-timers
   :update-idle-timers
   :timer-ms
   :get-next-timer-timing-ms)
  #+sbcl
  (:lock t))
(in-package :lem/common/timer)

(defvar *running-timer*)
(defun running-timer () *running-timer*)

;; The timer manager that start-timer gives a timer: the one of the innermost
;; with-timer-manager, else the global one (set-global-timer-manager).
;; Unbound until either sets it.
(defvar *timer-manager*)

(defgeneric send-timer-notification (timer-manager continue)
  (:documentation "Have CONTINUE, which runs a timer's function, called where
TIMER-MANAGER runs its timers (the editor's: in the editor thread)."))

(defclass timer-manager ()
  ()
  (:documentation "A timer manager that drops the notifications: the functions
of its timers (not of idle timers, which the editor loop runs itself) do not
run. Subclasses say where they run (the editor's runs them in the editor
thread)."))

(defmethod send-timer-notification ((timer-manager timer-manager) continue)
  "Drop the notification: CONTINUE is not called."
  (declare (ignore continue)))

(defmethod get-microsecond-time ((timer-manager timer-manager))
  (values
   (floor (/ (get-internal-real-time)
             (load-time-value (/ internal-time-units-per-second 1000))))))

;; The global value is read and set as SBCL's symbol-global-value: a
;; binding of with-timer-manager in this thread does not hide it.
(defun global-timer-manager ()
  "Return the global timer manager (set-global-timer-manager), which the
threads in no with-timer-manager use, or NIL when there is none."
  #+sbcl (handler-case (sb-ext:symbol-global-value '*timer-manager*)
           (unbound-variable () nil))
  #-sbcl (and (boundp '*timer-manager*) *timer-manager*))

(defun set-global-timer-manager (timer-manager)
  "Make TIMER-MANAGER the timer manager of the threads that are in no
with-timer-manager: the editor's, which every thread reads unless a
with-timer-manager binds another, also the threads that the editor does not
make, such as the REPL of a self connection. On SBCL it sets the global
value also from inside a binding; elsewhere, call it in no
with-timer-manager and in a thread made in none (see
without-timer-manager-binding), as a binding would take the value."
  #+sbcl (setf (sb-ext:symbol-global-value '*timer-manager*) timer-manager)
  #-sbcl (setf *timer-manager* timer-manager))

(defun call-without-timer-manager-binding (function)
  (let ((bt2:*default-special-bindings*
          (remove '*timer-manager* bt2:*default-special-bindings* :key #'car)))
    (funcall function)))

(defmacro without-timer-manager-binding (() &body body)
  "Run BODY so that the threads made in it read the global timer manager
(set-global-timer-manager), not the one of a with-timer-manager around it."
  `(call-without-timer-manager-binding (lambda () ,@body)))

(defun call-with-timer-manager (timer-manager function)
  ;; A binding, not a setf: the manager of a test must not stay after it,
  ;; for the later tests and for a running Lem that the tests are run in.
  ;; The threads made in FUNCTION start with TIMER-MANAGER bound too, as
  ;; with-implementation does for the implementation; a timer's own thread
  ;; needs none, as start-timer gives it the manager. The entry of an outer
  ;; with-timer-manager is removed, so that a thread is given only the
  ;; innermost one.
  (let* ((*timer-manager* timer-manager)
         (bt2:*default-special-bindings*
           (acons '*timer-manager* timer-manager
                  (remove '*timer-manager* bt2:*default-special-bindings*
                          :key #'car))))
    (funcall function)))

(defmacro with-timer-manager (timer-manager &body body)
  "Run BODY with TIMER-MANAGER as the timer manager of the timers started in
it, in this thread and in the threads made directly in it (bt2:make-thread;
not in the threads those make). The manager before is back when BODY
returns."
  `(call-with-timer-manager ,timer-manager (lambda () ,@body)))

(define-condition timer-error (error)
  ((timer :initarg :timer)
   (condition :initarg :condition))
  (:report (lambda (c s)
             (with-slots (timer condition) c
               (format s "Error running timer ~S: ~A" (timer-name timer) condition)))))

(defgeneric timer-expired-p (timer))
(defgeneric expire-timer (timer))
(defgeneric inspire-timer (timer))

(defclass <timer> ()
  ((name
    :initarg :name
    :reader timer-name
    :type (or null string))
   (function
    :initarg :function
    :reader timer-function
    :type (or symbol function))
   (handle-function
    :initarg :handle-function
    :reader timer-handle-function
    :type (or null function))
   (ms
    :accessor timer-ms
    :type (integer 1 *))
   (repeat-p
    :accessor timer-repeat-p
    :type boolean)
   (expired-p
    :initform nil
    :reader timer-expired-p
    :writer set-timer-expired-p
    :type boolean)))

(defmethod print-object ((object <timer>) stream)
  (print-unreadable-object (object stream :identity t :type t)
    (prin1 (timer-name object) stream)))

(defun guess-function-name (function)
  (etypecase function
    (function (format nil "~a"
		      (micros::function-name function)))
    (symbol (symbol-name function))))

(defun make-timer-instance (timer-class function name handle-function)
  (make-instance timer-class
                 :name (or name
			   (guess-function-name function))
                 :function function
                 :handle-function (when handle-function
                                    handle-function)))

(defun call-timer-function (timer)
  (let ((*running-timer* timer))
    (handler-case
        (if (timer-handle-function timer)
            (handler-bind ((error (timer-handle-function timer)))
              (funcall (timer-function timer)))
            (funcall (timer-function timer)))
      (error (condition)
        (error 'timer-error :timer timer :condition condition)))))


;;; timer
(defclass timer (<timer>)
  ((mutex
    :accessor timer-mutex
    :type bt2:lock)
   (stop-mailbox
    :accessor timer-stop-mailbox
    :type lem-mailbox:mailbox)
   (thread
    :accessor timer-thread
    :type bt2:thread)))

(defmethod timer-expired-p ((timer timer))
  (bt2:with-lock-held ((timer-mutex timer))
    (call-next-method)))

(defmethod expire-timer ((timer timer))
  (bt2:with-lock-held ((timer-mutex timer))
    (set-timer-expired-p t timer)))

(defmethod inspire-timer ((timer timer))
  (bt2:with-lock-held ((timer-mutex timer))
    (set-timer-expired-p nil timer)))

(defun make-timer (function &key name handle-function)
  (make-timer-instance 'timer function name handle-function))

(defmethod start-timer ((timer timer) ms &key repeat)
  (setf (timer-ms timer) ms
        (timer-repeat-p timer) repeat
        (timer-mutex timer)
        (bt2:make-lock :name "timer internal mutex"))
  (start-timer-thread timer ms repeat)
  timer)

(defmethod stop-timer ((timer timer))
  (stop-timer-thread timer))

(defun start-timer-thread (timer ms repeat-p)
  (let ((stop-mailbox (lem-mailbox:make-mailbox))
        (timer-manager *timer-manager*)
        (seconds (float (/ ms 1000))))
    (setf (timer-stop-mailbox timer)
          stop-mailbox)
    (setf (timer-thread timer)
          (bt2:make-thread
           (lambda ()
             (loop
               (let ((recv-stop-msg
                       (nth-value 1
                                  (lem-mailbox:receive-message stop-mailbox
							       :timeout seconds))))
                 (when recv-stop-msg
                   (expire-timer timer)
                   (return)))
               (send-timer-notification timer-manager
                                        (lambda () (call-timer-function timer)))
               (unless repeat-p
                 (return))))
           :name (format nil "Timer ~A" (timer-name timer))))))

(defun stop-timer-thread (timer)
  (lem-mailbox:send-message (timer-stop-mailbox timer) t))


;;; idle-timer

(defvar *idle-timer-list* nil)
(defvar *processed-idle-timer-list* nil)
(defvar *idle-p* nil)

(defclass idle-timer (<timer>)
  ((last-time
    :initform nil
    :initarg :last-time
    :accessor timer-last-time
    :type (or null (integer 1 *)))))

(defmethod set-timer-last-time (value (timer idle-timer))
  (check-type value (integer 0 *))
  (setf (timer-last-time timer) value))

(defmethod timer-next-time ((timer idle-timer))
  (+ (timer-last-time timer)
     (timer-ms timer)))

(defmethod expire-timer ((timer idle-timer))
  (set-timer-expired-p t timer))

(defmethod inspire-timer ((timer idle-timer))
  (set-timer-expired-p nil timer))

(defun make-idle-timer (function &key name handle-function)
  (make-timer-instance 'idle-timer function name handle-function))

(defmethod start-timer ((timer idle-timer) ms &key repeat)
  (setf (timer-ms timer) ms)
  (setf (timer-repeat-p timer) repeat)
  (when *idle-p*
    (setf (timer-last-time timer)
          (get-microsecond-time *timer-manager*)))
  (push timer *idle-timer-list*)
  timer)

(defmethod stop-timer ((timer idle-timer))
  (stop-idle-timer timer))

(defun stop-idle-timer (timer)
  (expire-timer timer)
  ;; Also out of the processed timers: a repeating timer stopped while it
  ;; runs (by its handle-function) must not be put back when the idle time
  ;; ends.
  (setf *idle-timer-list* (delete timer *idle-timer-list*)
        *processed-idle-timer-list* (delete timer *processed-idle-timer-list*)))

(defun start-idle-timers ()
  (flet ((update-last-time-in-idle-timers ()
           (loop :with last-time := (get-microsecond-time *timer-manager*)
                 :for timer :in *idle-timer-list*
                 :do (set-timer-last-time last-time timer)))
         (inspire-idle-timers ()
           (mapc #'inspire-timer *idle-timer-list*)))
    (update-last-time-in-idle-timers)
    (inspire-idle-timers)))

(defun stop-idle-timers ()
  (setf *idle-timer-list* (nconc *processed-idle-timer-list* *idle-timer-list*))
  (setf *processed-idle-timer-list* '()))

(defun call-with-idle-timers (function)
  (start-idle-timers)
  (prog1 (let ((*idle-p* t))
           (funcall function))
    (stop-idle-timers)))

(defmacro with-idle-timers (() &body body)
  `(call-with-idle-timers (lambda () ,@body)))

(defun timer-started-p (timer)
  "Return true if the idle TIMER counts from a time. One started while the
editor was not idle counts from the next with-idle-timers: such as one that
a command started while the editor was busy, seen by a read loop before that
loop enters with-idle-timers again."
  (not (null (timer-last-time timer))))

(defun update-idle-timers ()
  (let* ((tick-time (get-microsecond-time *timer-manager*))
         (updating-timers (remove-if-not (lambda (timer)
                                           (and (timer-started-p timer)
                                                (< (timer-next-time timer) tick-time)))
                                         *idle-timer-list*))
         (deleting-timers (remove-if #'timer-repeat-p
                                     updating-timers))
         (updating-idle-timers (remove-if-not #'timer-repeat-p
                                              updating-timers)))
    (mapc #'expire-timer deleting-timers)

    (setf *idle-timer-list* (set-difference *idle-timer-list* deleting-timers))
    (setf *idle-timer-list* (set-difference *idle-timer-list* updating-idle-timers))
    (setf *processed-idle-timer-list* (nconc updating-idle-timers *processed-idle-timer-list*))

    (dolist (timer updating-timers)
      (unless (timer-repeat-p timer)
        (set-timer-last-time tick-time timer)))
    (mapc #'call-timer-function updating-timers)
    (not (null updating-timers))))

(defun get-next-timer-timing-ms ()
  (when-let (timers (remove-if-not #'timer-started-p *idle-timer-list*))
    (- (loop :for timer :in timers
             :minimize (timer-next-time timer))
       (get-microsecond-time *timer-manager*))))
