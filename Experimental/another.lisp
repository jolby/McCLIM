(in-package "CLIM-USER")

(define-presentation-type echo-command ())
(define-presentation-type nija-command ())
(define-presentation-type loud-command ())
(define-presentation-type wrfg-command ())

(define-application-frame my-frame ()
  ()
  (:geometry :width 1280 :height 720)
  (:panes (app :application
               :display-time t
               :borders nil
               :scroll-bars nil
               :background +light-blue+
               :display-function
               (lambda (frame stream)
                 (declare (ignore frame))
                 (present ":ECHO T" 'echo-command :stream stream)
                 (terpri stream)
                 (present ":ECHO NIL" 'nija-command :stream stream)
                 (terpri stream)
                 (present ":ECHO NIL (loud)" 'loud-command :stream stream)
                 (terpri stream)
                 (present ":ECHO NIL (draw)" 'wrfg-command :stream stream)
                 (terpri stream)))
          (int :interactor)))

(define-command (com-tick :name t :command-table my-frame) ((noisy 'boolean))
  (format t "tock, ")
  (finish-output)
  (when noisy
    (format *standard-input* "Tick tock!~%")))

(define-command (com-draw :name t :command-table my-frame) ()
  (format t "draw, ")
  (finish-output)
  (format *standard-input* "YOYO ")
  (with-room-for-graphics (*standard-input*)
    (draw-rectangle* *standard-input* 0 0 50 100 :filled nil))
  (format *standard-input* " done"))

(define-presentation-translator act-echo-command
    (echo-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-tick nil) '(command :command-table my-frame) '(:echo t)))

(define-presentation-translator act-nija-command
    (nija-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-tick nil) '(command :command-table my-frame) '(:echo nil)))

(define-presentation-translator act-loud-command
    (loud-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-tick t) '(command :command-table my-frame) '(:echo nil)))

(define-presentation-translator act-wrfg-command
    (wrfg-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-draw) '(command :command-table my-frame) '(:echo t)))

(find-application-frame 'my-frame)
