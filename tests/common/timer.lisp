(defpackage :lem-tests/timer
  (:use :cl
        :rove
        :lem/common/timer))
(in-package :lem-tests/timer)

(defun testing-timer ())

;;TODO: These tests do work indeed with CCL but for some reason when launching the tests
;; pragmatically, it triggers an error. Fix this.
(deftest timer-name-tests
  (let* ((timer (make-timer 'testing-timer))
         (value (timer-name timer)))
    (ok (string= "TESTING-TIMER" value)))
  (let* ((timer (make-timer 'testing-timer))
         (value (timer-name timer)))
    (ok (string= "TESTING-TIMER" value)))
  (let* ((timer (make-timer
		 #+sbcl
		 (sb-int:named-lambda hello ())
		 #-sbcl
		 (alexandria:named-lambda hello ())
		 ))
         (value (timer-name timer)))
    (ok (string= "HELLO" value)))
  (let* ((timer (make-timer 'testing-timer :name "foo"))
         (value (timer-name timer)))
    (ok (string= "foo" value))))

(defclass testing-timer-manager (timer-manager) ())

(defclass named-timer-manager (timer-manager)
  ((name :initarg :name :reader named-timer-manager-name)
   (mailbox :initarg :mailbox :reader named-timer-manager-mailbox))
  (:documentation "A timer manager that sends its name to MAILBOX for each
notification, so that a test sees which manager a timer was given."))

(defclass forwarding-timer-manager (timer-manager)
  ((target :initarg :target :reader forwarding-timer-manager-target))
  (:documentation "A timer manager that sends its notifications through TARGET
(the editor's, when the tests run in a Lem), or runs them if TARGET is NIL."))

(defmethod send-timer-notification ((timer-manager testing-timer-manager)
                                    continue)
  (funcall continue))

(defmethod send-timer-notification ((timer-manager named-timer-manager) continue)
  (lem-mailbox:send-message (named-timer-manager-mailbox timer-manager)
                            (named-timer-manager-name timer-manager))
  (funcall continue))

(defmethod send-timer-notification ((timer-manager forwarding-timer-manager) continue)
  (let ((target (forwarding-timer-manager-target timer-manager)))
    (if target
        (send-timer-notification target continue)
        (funcall continue))))

(defvar *current-time* 0)

(defmethod lem/common/timer::get-microsecond-time ((timer-manager testing-timer-manager))
  *current-time*)

(defmacro with-testing-timer-manager (() &body body)
  `(with-timer-manager (make-instance 'testing-timer-manager)
     (let ((*current-time* 0)
           (lem/common/timer::*idle-timer-list* '()))
       ,@body)))

(defun manager-of-a-timer-started-now (mailbox)
  "Start a timer and return the name of the manager it was given, which a
named-timer-manager sends to MAILBOX."
  (start-timer (make-timer (lambda ()) :name "which manager") 1)
  (lem-mailbox:receive-message mailbox :timeout 10))

(defun call-with-saved-global-timer-manager (function)
  "Call FUNCTION with a function that makes a manager to set globally, and
put the global manager back afterwards. The managers made forward to the
global one before, so that a running Lem that the tests are run in (whose
editor reads the global manager) goes on as before."
  (let ((saved (global-timer-manager)))
    (unwind-protect
         (funcall function
                  (lambda ()
                    (make-instance 'forwarding-timer-manager :target saved)))
      (set-global-timer-manager saved))))

(defun global-timer-manager-of-a-new-thread (&rest make-thread-arguments)
  "Return the global timer manager that a thread made now reads."
  (bt2:join-thread
   (apply #'bt2:make-thread #'global-timer-manager make-thread-arguments)))

(deftest simple-timer-test
  (with-testing-timer-manager ()
    (let ((mailbox (lem-mailbox::make-mailbox)))
      (start-timer
       (make-timer (lambda () (lem-mailbox::send-message mailbox t)))
       2)
      (ok (lem-mailbox::receive-message mailbox :timeout 0.01))
      (let ((timeout (not (lem-mailbox::receive-message mailbox :timeout 0.01))))
	(ok timeout)))

    (let* ((mailbox (lem-mailbox::make-mailbox))
	   (timer (make-timer (lambda ()
				(lem-mailbox::send-message mailbox t)))))
      (start-timer timer 2 :repeat t)
      (loop :repeat 2
            :do (multiple-value-bind (value received)
                    (lem-mailbox::receive-message mailbox :timeout 0.01)
		  (print value)
                  (unless received (return))
                  (assert (eq value t))))
      (stop-timer timer)
      (ok (not (lem-mailbox::receive-message mailbox :timeout 0.01)))
      (ok (timer-expired-p timer)))))

(deftest with-timer-manager-is-a-binding
  (let* ((mailbox (lem-mailbox:make-mailbox))
         (outer (make-instance 'named-timer-manager :name :outer :mailbox mailbox))
         (inner (make-instance 'named-timer-manager :name :inner :mailbox mailbox)))
    (with-timer-manager outer
      (with-timer-manager inner
        (ok (eq :inner (manager-of-a-timer-started-now mailbox))))
      (testing "the manager before is back after it"
        (ok (eq :outer (manager-of-a-timer-started-now mailbox))))
      (testing "also when it is left by a non-local exit"
        (catch 'out
          (with-timer-manager inner
            (throw 'out nil)))
        (ok (eq :outer (manager-of-a-timer-started-now mailbox))))
      (testing "a thread made in it starts timers with its manager"
        (ok (eq :outer
                (bt2:join-thread
                 (bt2:make-thread
                  (lambda () (manager-of-a-timer-started-now mailbox))))))
        (with-timer-manager inner
          (ok (eq :inner
                  (bt2:join-thread
                   (bt2:make-thread
                    (lambda () (manager-of-a-timer-started-now mailbox)))))))))))

#+sbcl
(deftest set-global-timer-manager-sets-the-global-value
  (call-with-saved-global-timer-manager
   (lambda (make-manager)
     (let* ((global (funcall make-manager))
            (mailbox (lem-mailbox:make-mailbox))
            (bound (make-instance 'named-timer-manager :name :bound :mailbox mailbox)))
       (with-timer-manager bound
         (testing "also when called in with-timer-manager"
           (set-global-timer-manager global)
           (ok (eq :bound (manager-of-a-timer-started-now mailbox)))
           (ok (eq global (global-timer-manager)))
           (ok (eq global (global-timer-manager-of-a-new-thread :initial-bindings nil)))))))))

(deftest without-timer-manager-binding-gives-threads-the-global-manager
  (call-with-saved-global-timer-manager
   (lambda (make-manager)
     (declare (ignore make-manager))
     (let* ((mailbox (lem-mailbox:make-mailbox))
            (global (make-instance 'named-timer-manager :name :global :mailbox mailbox))
            (bound (make-instance 'named-timer-manager :name :bound :mailbox mailbox)))
       (set-global-timer-manager global)
       (with-timer-manager bound
         (without-timer-manager-binding ()
           (ok (eq :global
                   (bt2:join-thread
                    (bt2:make-thread
                     (lambda () (manager-of-a-timer-started-now mailbox))))))))))))

(deftest the-base-timer-manager-drops-the-notifications
  ;; A manager of a test that does not say what to do with the notifications
  ;; drops them: its timers do not run in a running Lem's editor thread.
  (let ((ran nil)
        (queued (lem:event-queue-length)))
    (send-timer-notification (make-instance 'timer-manager)
                             (lambda () (setf ran t)))
    (let ((sent (- (lem:event-queue-length) queued)))
      ;; Take out what a manager that sends to the editor put in its queue,
      ;; so that the later tests do not get it.
      (loop :repeat sent :do (lem:receive-event 0))
      (ok (not ran))
      (testing "nothing is sent to the editor's event queue"
        (ok (= 0 sent))))))

(deftest compute-the-time-for-the-next-idle-timer-to-be-called
  (with-testing-timer-manager ()
    (ok (null (get-next-timer-timing-ms))))
  (with-testing-timer-manager ()
    (let ((timer1 (make-idle-timer (lambda ()) :name "idle-timer-1"))
          (timer2 (make-idle-timer (lambda ()) :name "idle-timer-2")))
      (start-timer timer1 10)
      (start-timer timer2 20)
      (with-idle-timers ()
        (ok (= 10 (get-next-timer-timing-ms))))
      (with-idle-timers ()
        (setf *current-time* 2)
        (ok (= 8 (get-next-timer-timing-ms))))
      (with-idle-timers ()
        (setf *current-time* 12)
        (ok (= 0 (get-next-timer-timing-ms))))
      (with-idle-timers ()
        (setf *current-time* 30)
        (ok (= -8 (get-next-timer-timing-ms)))))))

(deftest an-idle-timer-started-outside-of-idle-time-waits-for-it
  (with-testing-timer-manager ()
    (let ((ran nil))
      ;; Not in with-idle-timers: it has no time to count from yet.
      (start-timer (make-idle-timer (lambda () (setf ran t)) :name "not yet") 10)
      (setf *current-time* 100)
      (ok (null (get-next-timer-timing-ms)))
      (ok (not (update-idle-timers)))
      (ok (not ran))
      (testing "it counts from the next idle time"
        (with-idle-timers ()
          (ok (= 10 (get-next-timer-timing-ms))))))))

(deftest a-repeating-idle-timer-stopped-by-its-handle-function-stays-stopped
  (with-testing-timer-manager ()
    (let ((calls 0)
          (timer nil))
      (setf timer (make-idle-timer (lambda ()
                                     (incf calls)
                                     (error "An idle timer failed"))
                                   :name "stopping on failure"
                                   :handle-function (lambda (condition)
                                                      (declare (ignore condition))
                                                      (stop-timer timer))))
      (start-timer timer 10 :repeat t)
      ;; The timer-error leaves with-idle-timers, as it leaves the editor's
      ;; read loop.
      (ignore-errors
       (with-idle-timers ()
         (setf *current-time* 100)
         (update-idle-timers)))
      (with-idle-timers ())
      (setf *current-time* 200)
      (ignore-errors
       (with-idle-timers ()
         (setf *current-time* 300)
         (update-idle-timers)))
      (testing "it does not run again"
        (ok (= 1 calls)))
      (ok (timer-expired-p timer))
      (ok (null (get-next-timer-timing-ms))))))
