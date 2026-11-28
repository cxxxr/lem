(defpackage :lem-tests/timer
  (:use :cl
        :rove
        :lem/common/timer))
(in-package :lem-tests/timer)

(define-condition cancelling-error (error) ()
  (:documentation "An error that cancels the timer function it is signalled in."))

(defmethod cancels-timer-function-p ((condition cancelling-error))
  t)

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

(defmethod send-timer-notification ((timer-manager testing-timer-manager)
                                    continue)
  (funcall continue))

(defvar *current-time* 0)

(defmethod lem/common/timer::get-microsecond-time ((timer-manager testing-timer-manager))
  *current-time*)

(defmacro with-testing-timer-manager (() &body body)
  `(with-timer-manager (make-instance 'testing-timer-manager)
     (let ((*current-time* 0)
           (lem/common/timer::*idle-timer-list* '()))
       ,@body)))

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

(deftest a-condition-that-cancels-a-timer-function-leaves-the-timers-running
  (with-testing-timer-manager ()
    (let ((handled '())
          (ran '()))
      (flet ((handle (condition)
               (push condition handled)))
        (start-timer (make-idle-timer (lambda ()
                                        (push :cancelled ran)
                                        (error 'cancelling-error))
                                      :name "cancelled"
                                      :handle-function #'handle)
                     10)
        (start-timer (make-idle-timer (lambda () (push :other ran))
                                      :name "other"
                                      :handle-function #'handle)
                     10))
      (with-idle-timers ()
        (setf *current-time* 100)
        (testing "nothing leaves the timer"
          (ok (update-idle-timers))))
      (testing "the handle-function is not called"
        (ok (null handled)))
      (testing "the other timer due at the same time runs"
        (ok (equal '(:cancelled :other) (sort (copy-list ran) #'string<)))))))

(deftest an-abort-cancels-a-timer-function
  ;; C-g in a prompt a timer opened.
  (ok (cancels-timer-function-p (make-condition 'lem:editor-abort)))
  (ok (not (cancels-timer-function-p (make-condition 'lem:editor-error :message "x")))))
