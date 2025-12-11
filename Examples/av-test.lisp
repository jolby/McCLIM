(defpackage "CLIM-DEMO.AV-TEST"
  (:use "CLIM" "CLIM-LISP")
  (:export "AV-TEST"))

(in-package "CLIM-DEMO.AV-TEST")

(define-application-frame av-test ()
  ((results :initform nil :accessor results))
  (:menu-bar nil)
  (:pointer-documentation t)
  (:pane :application
   :text-margins '(:left (:absolute 30) :top (:absolute 30)
                   :right (:relative 30) :bottom (:relative 30))
   :width 800 :height 600
   :display-function (lambda (frame stream)
                       (draw-design stream
                                    (clime:stream-page-region stream)
                                    :filled nil :ink +red+)
                       (with-bounding-rectangle* (x1 y1 x2 y2)
                                                 (clime:stream-page-region stream)
                         (draw-text* stream (format nil "~a" (results frame))
                                     x1 y2
                                     :align-x :left :align-y :bottom)
                         (with-output-as-presentation (stream t 'boolean)
                           (draw-text* stream "Yes!" x2 y1
                                       :align-x :right
                                       :align-y :top))
                         (with-output-as-presentation (stream nil 'boolean)
                           (draw-text* stream "No!" x2 y2
                                       :align-x :right
                                       :align-y :bottom))))))

(defun ask-args (own-window)
  (accepting-values (t :align-prompts t
                       :own-window own-window
                       :label "Configure ACCEPTING-VALUES form")
    (flet ((accept (&rest args)
             (fresh-line)
             (apply #'accept args)))
      (list :label (accept 'string :prompt "Query label")
            :width (accept 'integer :prompt "Dialog width")
            :align-prompts (accept 'boolean :prompt "Align prompts?"
                                            :default t)
            :own-window (accept 'boolean :prompt "Own window?")))))

(define-presentation-action act-args
    (blank-area nil av-test)
    (object frame)
  (setf (results frame) :???)
  (unwind-protect
       (setf (results frame) (ask-args nil))
    (redisplay-frame-panes frame)))

(define-presentation-action act-args*
    (blank-area nil av-test :gesture nil)
    (object frame)
  (setf (results frame) :???)
  (unwind-protect
       (setf (results frame) (ask-args t))
    (redisplay-frame-panes frame)))

(find-application-frame 'av-test)
;; (ask-args t)

#+ (or)
(defmethod replay-output-record :after
    ((record standard-updating-output-record) stream
     &optional region (x-offset 0) (y-offset 0))
  (declare (ignore region))
  (with-identity-transformation (stream)
    (with-translation (stream x-offset y-offset)
      (let ((rect (climi::copy-bounding-rectangle record))
            (ink1 (compose-in +purple+ (make-opacity .1)))
            (ink2 +black+))
        (when (typep (output-record-unique-id record)
                     'standard-input-editing-stream)
          (let* ((layout (climi::record-page-layout record))
                 (region (climi::layout-page-region layout)))
            (draw-design stream region :ink (compose-in +light-pink+ (make-opacity .2)) )
            (draw-design stream region :filled nil))
          (draw-design stream rect :filled t :ink ink1)
          (draw-design stream rect :filled nil :ink ink2 :line-thickness .5))))))




