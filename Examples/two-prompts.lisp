(defpackage "CLIM-DEMO.TWO-PROMPTS"
  (:use "CLIM" "CLIM-LISP"))

(in-package "CLIM-DEMO.TWO-PROMPTS")

(define-application-frame two-prompts () ()
  (:geometry :width 1280 :height 720)
  (:pane :application :text-margins '(:left 20 :top 10)
         :display-time t)
  (:pointer-documentation t))

(defun sensitize-input (stream cont)
  (surrounding-output-with-border
      (stream :ink (if (open-stream-p stream) +dark-green+ +dark-red+)
              :line-thickness 4)
    (funcall cont stream)))

(define-presentation-action act-new-prompt
    (blank-area nil two-prompts :gesture nil)
    (object window)
  (let ((x (pointer-event-x object))
        (y (pointer-event-y object)))
    (setf (stream-cursor-position window) (values x y))
    (with-input-editing (window :input-sensitizer 'sensitize-input
                                :initial-contents "Something new...")
      (input-editor-format window "[~a ~a]" x y)
      (with-input-editor-typeout (window :erase t)
        (format window "Hello world! ")
        (format window "Current time is ~a~%" (get-internal-real-time))
        (format window "Circle: ")
        (with-room-for-graphics (window)
          (draw-circle* window 10 0 10 :ink +light-pink+))))))

(define-presentation-action act-clear
    (blank-area nil two-prompts :gesture :describe)
    (object window)
  (window-clear window))

(define-presentation-action act-grid
    (blank-area nil two-prompts :gesture nil)
    (object window)
  (setf (stream-cursor-position window)
        (clime:stream-cursor-initial-position window))
  (flet ((sensitizer (stream cont)
           (surrounding-output-with-border (stream :filled t :ink +light-grey+)
             (draw-rectangle* stream 0 0 128 0 :ink +transparent-ink+)
             (funcall cont stream))))
    (formatting-table (window)
      (dotimes (row 16)
        (formatting-row (window)
          (dotimes (cell 8)
            (formatting-cell (window)
              (make-instance 'standard-input-editing-stream
                             :stream window
                             :input-sensitizer #'sensitizer))))))
    (finish-output window)))

(find-application-frame 'two-prompts)
