(in-package "CLIM-USER")

(defclass person () ())

(define-presentation-type echo-command ())
(define-presentation-type nija-command ())

(define-application-frame my-frame ()
  ((person :initform (make-instance 'person) :reader person))
  (:geometry :width 1280 :height 720)
  (:panes (app :application
               :display-time t
               :borders nil
               :scroll-bars nil
               :background +light-blue+
               :display-function
               (lambda (frame stream)
                 (format stream "Person: ")
                 (clime:present* (person frame) stream)
                 (terpri stream)
                 (format stream "Integer: ")
                 (clime:present* 1337 stream)
                 (terpri stream)
                 (present :echo 'echo-command :stream stream)
                 (princ " " stream)
                 (present :nija 'nija-command :stream stream)
                 (terpri stream)))
          (int :interactor))
  (:layouts (default (vertically () (1/2 app) (1/2 int)))))

(define-presentation-translator act-echo-command
    (echo-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-tick) '(command :command-table my-frame) '(:echo t)))

(define-presentation-translator act-nija-command
    (nija-command (command :command-table my-frame) my-frame)
    (object)
  (values '(com-tick) '(command :command-table my-frame) '(:echo nil)))

(define-command (com-tick :name t :command-table my-frame) ()
  (format t "tock, ")
  (finish-output))

(define-command (com-select-person :name t :command-table my-frame)
    ((arg 'person))
  (format t "select-person: ~a~%" arg))

(define-command (com-accept-person :name t :command-table my-frame)
    ()
  (format t "accept-person: ~a~%" (accept 'person)))

(define-command (com-multi :name t :command-table my-frame)
    ((seq '((sequence ((sequence (or person integer)) :separator #\,))
            :separator #\;)))
  (format t "select-sequence: ~a~%" seq))

(define-command (com-single :name t :command-table my-frame)
    ((seq '((sequence person) :separator #\,)))
  (format t "select-sequence: ~a~%" seq))

(define-command (com-select-integer :name t :command-table my-frame)
    ((int 'integer))
  (format t "select-integer: ~a~%" int))

(define-command (com-clear :name t :command-table my-frame) ()
  (redisplay-frame-pane *application-frame* *standard-output* :force-p t)
  (window-clear *standard-input*))

(find-application-frame 'my-frame)
