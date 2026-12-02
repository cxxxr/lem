;;;; input.lisp — the keyboard and the mouse
;;;;
;;;; The keys are typed into a text field that stays at the cursor (so that
;;;; an input method shows what is being composed there): a key with a
;;;; modifier or without a character (Return, an arrow...) is taken from
;;;; its keydown event, characters from the input events of the field, and
;;;; a composed text when the composition ends.  Each becomes a key of Lem
;;;; sent to the editor.

(in-package :lem-clysm)

(defparameter *key-names*
  '(("Enter" . "Return") ("ArrowUp" . "Up") ("ArrowDown" . "Down")
    ("ArrowLeft" . "Left") ("ArrowRight" . "Right") (" " . "Space")))

(defparameter *modifier-keys* '("Shift" "Control" "Alt" "Meta" "CapsLock" "Hyper" "Super"
                                "OS" "AltGraph" "Process" "Dead" "Unidentified"))

(defun make-lem-key (name &key ctrl meta super shift)
  (let* ((sym (or (cdr (assoc name *key-names* :test #'string=)) name))
         (insertion (lem:insertion-key-sym-p sym)))
    (lem:make-key :ctrl ctrl :meta meta :super super
                  ;; Shift is in the character itself, except with Meta
                  :shift (if insertion nil shift)
                  :sym (if (and insertion shift meta) (string-upcase sym) sym))))

(defun send-key (key)
  (lem:send-event key))

(defun send-string (string)
  (loop for char across string
        do (send-key (if (char= char #\Newline)
                         (make-lem-key "Return")
                         (make-lem-key (string char))))))

;;; the text field

(ui:defstate *composing* nil "True while an input method composes a text.")

(defun event-value (event name)
  "The property NAME of the DOM event EVENT (on every backend of the UI framework)."
  (ui:event-get ui:*backend* event name))

(defun prevent-default (event)
  (ui:stop-event ui:*backend* event))

(defun event-modifiers (event)
  (values (eq (event-value event "ctrlKey") t)
          (eq (event-value event "altKey") t)
          (eq (event-value event "metaKey") t)
          (eq (event-value event "shiftKey") t)))

(defun on-keydown (event)
  (let ((key (event-value event "key")))
    (unless (or *composing*
                (eq (event-value event "isComposing") t)
                (not (stringp key))
                (member key *modifier-keys* :test #'string=))
      (multiple-value-bind (ctrl alt meta shift) (event-modifiers event)
        ;; a character typed without a modifier comes as an input event, and
        ;; the keys that paste (Command-V, Control-Shift-V, Shift-Insert) are
        ;; left to the browser, which sends a paste event
        (unless (or (and (not ctrl) (not alt) (not meta) (= (length key) 1))
                    #-clysm-native
                    (and (string-equal key "v") (not alt) (or (and meta (not ctrl)) (and ctrl shift)))
                    #-clysm-native
                    (and (string= key "Insert") shift (not ctrl) (not alt) (not meta)))
          (prevent-default event)
          (send-key (make-lem-key key :ctrl ctrl :meta alt :super meta :shift shift)))))))

(defun clear-field (event)
  (ui:set-property ui:*backend* (event-value event "target") :value ""))

(defun on-input (event)
  (unless (or *composing* (eq (event-value event "isComposing") t))
    (let ((text (ui:event-target-get ui:*backend* event "value")))
      (clear-field event)
      (when (and (stringp text) (plusp (length text)))
        (send-string text)))))

(defun on-composition-start (event)
  (declare (ignore event))
  (setf *composing* t))

(defun on-composition-end (event)
  (setf *composing* nil)
  (let ((text (event-value event "data")))
    (clear-field event)
    (when (and (stringp text) (plusp (length text)))
      (send-string text))))

(defun on-paste (event)
  (prevent-default event)
  (let ((text #-clysm-native (let ((data (event-value event "clipboardData")))
                                (and data (js:call data "getData" "text/plain")))
              ;; (natively the text of the clipboard, read at once)
              #+clysm-native (lem-if:clipboard-paste (lem-core::implementation))))
    (when (and (stringp text) (plusp (length text)))
      (lem:send-event (lambda () (paste-text text))))))

(defun paste-text (text)
  (lem:paste-using-mode (lem:ensure-mode-object
                         (lem:current-major-mode-at-point (lem:current-point)))
                        text)
  (lem:redraw-display))

(defvar *input-field* nil "The DOM element of the text field.")

(defun focus-input ()
  (when *input-field* (ui:node-call ui:*backend* *input-field* "focus")))

(ui:defcomponent input-field ()
  (destructuring-bind (column line) *cursor*
    (:textarea :class (if *composing* "lem-input composing" "lem-input") :autocomplete "off" :spellcheck "false"
               :autocapitalize "off" :rows 1
               :style (format nil "left:~A;top:~A;height:~A;font-size:~Apx;"
                              (px (* column *char-width*)) (px (* line *char-height*))
                              (px *char-height*) *font-size*)
               :on-mount (lambda (node) (setf *input-field* node) (focus-input))
               :on-keydown #'on-keydown
               :on-input #'on-input
               :on-compositionstart #'on-composition-start
               :on-compositionend #'on-composition-end
               :on-paste #'on-paste
               :on-blur (lambda (event)
                          (declare (ignore event))
                          ;; the editor keeps the keyboard
                          #-clysm-native (js:funcall *set-timeout* (lambda () (focus-input) nil) 0)
                          #+clysm-native (lem:send-event #'focus-input)))))

;;; the mouse: positions on the screen are cells

(defvar *screen-element* nil "The DOM element of the screen.")

(defun event-cell (event)
  "The column, line and pixel position of the mouse event EVENT on the screen."
  (multiple-value-bind (left top) (ui:node-rect ui:*backend* *screen-element*)
    (let ((px (- (event-value event "clientX") left))
          (py (- (event-value event "clientY") top)))
      (values (max 0 (floor px *char-width*)) (max 0 (floor py *char-height*))
              (round px) (round py)))))

(defun mouse-button (event)
  (case (event-value event "button")
    (0 :button-1) (1 :button-2) (2 :button-3) (t nil)))

(defun on-mouse-down (event)
  (let ((button (mouse-button event)))
    (when button
      (prevent-default event)
      (multiple-value-bind (x y px py) (event-cell event)
        (lem:receive-mouse-button-down x y px py button (max 1 (event-value event "detail")))))
    (focus-input)))

(defun on-mouse-up (event)
  (let ((button (mouse-button event)))
    (when button
      (multiple-value-bind (x y px py) (event-cell event)
        (lem:receive-mouse-button-up x y px py button)))))

(defvar *mouse-position* '(0 0) "The cell of the mouse, for LEM-IF:GET-MOUSE-POSITION.")

(defun on-mouse-move (event)
  (multiple-value-bind (x y px py) (event-cell event)
    (unless (equal *mouse-position* (list x y))
      (setf *mouse-position* (list x y))
      (let ((button (and (plusp (event-value event "buttons")) :button-1)))
        (lem:receive-mouse-motion x y px py button)))))

(defun on-wheel (event)
  (prevent-default event)
  (multiple-value-bind (x y px py) (event-cell event)
    (let ((dy (event-value event "deltaY")) (dx (event-value event "deltaX")))
      (lem:receive-mouse-wheel x y px py
                               (cond ((plusp dx) 1) ((minusp dx) -1) (t 0))
                               (cond ((plusp dy) -1) ((minusp dy) 1) (t 0)))
      (lem:send-event (lambda ()
                        (when (= 0 (lem:event-queue-length))
                          (lem:redraw-display)))))))
