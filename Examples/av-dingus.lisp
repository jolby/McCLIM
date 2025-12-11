(in-package "CLIM-USER")

;;; Dingus example originates in Genera documentation that was later
;;; incorporated in LW CLIM documentation here:
;;; https://www.lispworks.com/documentation/lw80/clim/clim-ch9-7.htm

(defvar *exit-boxes*
  '((:exit "Submit this form" :label "Update")
    (:abort "Signal :ABORT" :label "Abort")
    (:help "Show contextual help for this form" :label "Help")
    (:refresh "Resynchronize this form" :label "Refresh")
    (:dummy "Doom!" :label "Dummy")
    (:reset "Reset!" :label "Reset")))

(defvar *member-ptype*
  `(member :one :two :three :four :five :six :seven :eight))

(define-application-frame dingus ()
  ((pathname :initform #p"foo")
   (integer :initform 10)
   (member :initform :one))
  (:panes
   (av1 :accept-values
                                        ;:incremental-redisplay t
        :display-time :command-loop
        :resynchronize-every-pass t
        :display-function '(accept-values-pane-displayer
                            :displayer display-avv)
        :exit-boxes *exit-boxes*)
   (av2 :accept-values
                                        ;:incremental-redisplay t
        :display-time :command-loop
        :align-prompts t
        :display-function '(accept-values-pane-displayer
                            :displayer display-avv)
        :exit-boxes *exit-boxes*)
   (av3 :accept-values
        :display-time t
        :display-function '(accept-values-pane-displayer
                            :displayer display-avv)
        :exit-boxes *exit-boxes*)
   #+ (or)
   ;; FIXME it is apparently expected that :no-clear also means that the cursor
   ;; is not reset during redisplay.
   (display :application :display-function 'draw-display
                         :display-after-commands :no-clear)
   #- (or)
   (display :application :borders nil
                         :display-function 'draw-display))
  (:command-table (dingus :inherit-from (accept-values-pane)
                          :inherit-menu t))
  (:pointer-documentation t)
  (:reinitialize-frames t)
  (:layouts (default (horizontally ()
                       (1/2
                        (vertically ()
                          (labelling (:label "AV1")
                            (scrolling () av1))
                          (labelling (:label "AV2")
                            (scrolling () av2))
                          (labelling (:label "AV3")
                            (scrolling () av3))))
                       (1/2 (vertically ()
                              (1/3 (labelling (:label "Display")
                                     display))
                              +fill+))))))

(define-dingus-command (com-increment-integer :menu "[Sync INCF]"
                                              :keystroke (#\s :control))
    ()
  (with-application-frame (frame)
    (incf (slot-value frame 'integer))))

(defmacro define-dingus-action ((name &key menu keystroke) () &body body)
  `(add-menu-item-to-command-table
    'dingus ,(etypecase menu
               (null nil)
               (string menu)
               ((eql t) (command-name-from-symbol name)))
    :action (lambda (gesture num)
              (declare (ignorable gesture num))
              ,@body)
    :keystroke ',keystroke
    :errorp nil))

(define-dingus-action (act-increment-integer :menu "[Async INCF]"
                                             :keystroke (#\a :control))
                      ()
  (with-application-frame (frame)
   (incf (slot-value frame 'integer))))

(defmethod draw-display ((frame dingus) stream)
  (with-slots (pathname integer member) frame
    (fresh-line stream)
    (format stream "~a" (get-internal-real-time))
    (fresh-line stream)
    (present pathname 'pathname :stream stream)
    (write-string ", " stream)
    (present integer 'integer :stream stream)
    (write-string ", " stream)
    (present member *member-ptype* :stream stream)
    (write-string "." stream)))

(defmethod display-avv ((frame dingus) stream)
  (with-slots (pathname integer member) frame
    (fresh-line stream)
    (setq pathname
          (accept 'pathname :prompt "A pathname"
                            :default pathname :stream stream))
    (fresh-line stream)
    (setq integer
          (accept 'integer :prompt "An integer"
                           :default integer :stream stream))
    (fresh-line stream)
    (setq member
          (accept *member-ptype*
                  :prompt "One, Two, Three, ..."
                  :default member :stream stream))
    (fresh-line stream)
    (accept-values-command-button
        (stream :documentation "You wolf")
        "Wolf whistle"
      (beep))
    (fresh-line stream)
    (accept-values-command-button
        (stream :documentation "They wolf")
        "Wolf brisk (errors)"
      (redisplay-frame-panes frame :force-p t))))

(defun run-dingus ()
  (find-application-frame 'dingus :width 1280 :height 1280))
(run-dingus )


