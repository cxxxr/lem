;;;; native-view.lisp — the text of a window drawn by Clairn's native element
;;;;
;;;; In a page, the lines of a window are elements (a <div> a line, a <span>
;;;; a segment: display.lisp).  Natively, Clairn draws the page, and the
;;;; text of a window can be one native element (Clairn's
;;;; docs/gui-engine.md 5.6): its object draws the segments of the lines as
;;;; items of the display list (rectangles, text), and Clairn does not
;;;; style or lay out an element for each segment.  When Lem draws the
;;;; window again (PUBLISH-VIEW), the element is painted again, not laid out.
;;;; The lines with an image or text of another size are drawn by elements
;;;; as in a page (they are rare: the window then is not native).

(in-package :lem-clysm)

#+clysm-native
(progn

(defvar *native-elements* (make-hash-table :test 'eq)
  "view -> the native element that draws its text.")

(defstruct (native-lines (:constructor make-native-lines (view)))
  "The object of the native element of the text of VIEW."
  view)

(defun native-view-p (view)
  "Whether the text of VIEW can be drawn by a native element: no image, no
text of another size."
  (loop for segments across (view-lines view)
        never (loop for segment in segments
                    thereis (destructuring-bind (x width text style &optional class image scale)
                                segment
                              (declare (ignore x width text style class))
                              (or image scale)))))

(defun parse-hex-color (string)
  "(r g b) of the colour #rgb or #rrggbb, or NIL."
  (when (and (stringp string) (plusp (length string)) (char= (char string 0) #\#))
    (let ((digits (subseq string 1)))
      (ignore-errors
       (case (length digits)
         (3 (loop for i below 3
                  collect (* 17 (parse-integer digits :start i :end (1+ i) :radix 16))))
         ((6 8) (loop for i below 3
                      collect (parse-integer digits :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16))))))))

(defvar *segment-styles* (make-hash-table :test 'equal)
  "the CSS of a segment (ATTRIBUTE-STYLE) -> its plist (:color :background
:bold :italic :underline :strike :dim)")

(defun segment-style (style)
  "What the CSS STYLE of a segment says, as a plist."
  (or (gethash style *segment-styles*)
      (setf (gethash style *segment-styles*)
            (let ((plist '()) (start 0))
              (loop for end = (position #\; style :start start)
                    while end
                    do (let* ((declaration (subseq style start end))
                              (colon (position #\: declaration)))
                         (when colon
                           (let ((name (subseq declaration 0 colon))
                                 (value (string-trim " " (subseq declaration (1+ colon)))))
                             (cond ((string= name "color") (setf (getf plist :color) (parse-hex-color value)))
                                   ((string= name "background")
                                    (setf (getf plist :background) (parse-hex-color value)))
                                   ((string= name "font-weight") (setf (getf plist :bold) t))
                                   ((string= name "font-style") (setf (getf plist :italic) t))
                                   ((string= name "opacity") (setf (getf plist :dim) t))
                                   ((string= name "text-decoration")
                                    (if (search "line-through" value)
                                        (setf (getf plist :strike) t)
                                        (setf (getf plist :underline)
                                              (or (parse-hex-color
                                                   (string-trim " " (subseq value (length "underline"))))
                                                  t))))))))
                       (setf start (1+ end)))
              plist))))

(defun font-families ()
  "The families of *FONT-FAMILY*, as Clairn's fonts take them."
  (let ((families '()) (start 0) (string *font-family*))
    (loop for end = (or (position #\, string :start start) (length string))
          do (let ((name (string-trim " '\"" (subseq string start end))))
               (when (plusp (length name))
                 (push (cond ((string= name "monospace") :monospace)
                             ((string= name "ui-monospace") :ui-monospace)
                             (t name))
                       families)))
             (setf start (1+ end))
          while (< start (length string)))
    (nreverse families)))

(defvar *native-fonts* (make-hash-table :test 'equal)
  "(size bold italic) -> the font")

(defun native-view-font (bold italic)
  (let ((key (list *font-size* bold italic)))
    (or (gethash key *native-fonts*)
        (setf (gethash key *native-fonts*)
              (clairn.native-element:native-font (font-families) *font-size*
                                                 :weight (if bold 700 400) :italic italic)))))

(defmethod clairn.native-element:native-paint ((object native-lines) width height)
  (declare (ignore width height))
  (let* ((view (native-lines-view object))
         (cw *char-width*) (ch *char-height*)
         (default-color (or (parse-hex-color (color-string (lem-if:get-foreground-color (lem:implementation))))
                            (list 200 200 200))))
    (loop for segments across (view-lines view)
          for y from 0
          for top = (* y ch)
          do (dolist (segment segments)
               (destructuring-bind (x columns text style &optional class image scale) segment
                 (declare (ignore class image scale))
                 (let* ((plist (segment-style style))
                        (left (* x cw)) (w (* columns cw))
                        (background (getf plist :background)))
                   (when background
                     (clairn.native-element:native-rect left top w ch background))
                   (when (plusp (length text))
                     (let* ((font (native-view-font (getf plist :bold) (getf plist :italic)))
                            (ascent (clairn.platform:font-ascent font))
                            (descent (clairn.platform:font-descent font))
                            (baseline (+ top (/ (- ch (+ ascent descent)) 2) ascent))
                            (color (or (getf plist :color) default-color))
                            (color (if (getf plist :dim) (append color (list 0.6)) color)))
                       (if (wide-text-p text)
                           ;; (each character in its columns, as screen-line)
                           (let ((cx left))
                             (loop for char across text
                                   for string = (string char)
                                   do (clairn.native-element:native-text cx baseline string font color)
                                      (incf cx (* (lem:string-width string) cw))))
                           (clairn.native-element:native-text left baseline text font color))
                       (let ((underline (getf plist :underline)))
                         (when underline
                           (clairn.native-element:native-rect
                            left (+ baseline 1) w 1 (if (consp underline) underline color))))
                       (when (getf plist :strike)
                         (clairn.native-element:native-rect
                          left (- baseline (/ ascent 3)) w 1 color))))))))))

(defun native-view-mounted (view node)
  (setf (gethash view *native-elements*)
        (clairn.native-element:attach-native-element node (make-native-lines view))))

(defun native-view-changed (view)
  "VIEW was drawn again: its native element is painted again."
  (let ((element (gethash view *native-elements*)))
    (when element
      (clairn.native-element:native-invalidate element))))

(defun native-view-forget (view)
  (remhash view *native-elements*))

)
