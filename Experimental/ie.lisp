(in-package "CLIM-USER")

(defgeneric display (frame stream)
  (:method (frame stream)
    (present* 42 stream)
    (terpri stream)
    (present* 186 stream)))

(define-application-frame ie ()
  ()
  (:pane :application :display-function #'display
   :text-margins '(:left 20 :top 10)
         :width 800 :height 600))

(define-presentation-action com-clear
    (blank-area nil ie :gesture nil :menu t)
    (object)
  (window-clear *standard-output*))

(defun print-help (stream)
  (let ((ie-stream stream))
   (with-input-editor-typeout (stream :erase t)
     (format stream "~
Input Editing Test

In this test we are reading two lines and activating with #\@.
Activation gestures: ~s
Input buffer: ~s"
             *activation-gestures*
             (stream-input-buffer ie-stream)))))

(defun parse-line (stream)
  (loop
    (let ((ch (stream-read-gesture stream)))
      (case ch
        (#\newline (return-from parse-line))
        ((nil)     (simple-parse-error "premature eof"))))))

(define-presentation-action com-start
    (blank-area nil ie :gesture nil :menu t)
    (object)
  (let ((stream *standard-output*))
    (fresh-line stream)
    (with-activation-gestures ('(#\@ #\newline))
      (with-input-editing (stream :initial-contents "[you] ")
        (print-help stream)
        (parse-line stream)
        (parse-line stream)
        (let ((next-gesture (stream-read-gesture stream :peek-p t))
              (next-gesture2 (stream-read-gesture stream))
              (next-gesture3 (stream-read-gesture stream))
              (next-gesture4 (stream-read-gesture stream)))
          (format *debug-io* "Next gesture is ~a [~a], ~a ~a~%"
                  next-gesture next-gesture2 next-gesture3 next-gesture4)
          (cond
            ((null next-gesture)
             (simple-parse-error "Stream not activated~%"))
            ((not (activation-gesture-p next-gesture))
             (simple-parse-error "trailing data ~s" next-gesture))))))
    (fresh-line stream)
    (format stream "congrats!~%")))

(find-application-frame 'ie)
