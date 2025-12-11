(in-package "CLIM-USER")

;;; FIXME reasses coorect behavior of the :ECHO argument. Excerpts:
;;;
;;; DEFINE-PRESENTATION-TRANSLATOR (returned options)
;;; 
;;; The third value returned by body must either be nil or a list of options (as
;;; keyword-value pairs) that will be interpreted by accept. The only option
;;; defined so far is :echo, whose value must be either true (the default) or
;;; false. If it is true, the object returned by the translator will be "echoed"
;;; by accept, which will use presentation-replace-input to insert the textual
;;; representation of the object into the input buffer. If it is false, the
;;; object will not be echoed.
;;;
;;; DEFINE-PRESENTATION-TO-COMMAND-TRANSLATOR (argument)
;;;
;;; The echo option is a boolean value (the default is true) that indicates
;;; whether the command line should be echoed when a user invokes the
;;; translator.
;;;
;;; ACCEPT
;;;
;;; If the user clicked on a matching presentation, accept-1 will insert the
;;; object into the input buffer by calling presentation-replace-input on the
;;; object and type returned by the presentation translator, unless either the
;;; boolean replace-input is false or the presentation translator returned an
;;; :echo option of false. replace-input defaults to true, but this default is
;;; overridden by the translator explicitly returning an :echo option of false.

;;; FIXME read-token should allow for escaping the next argument with \ .

;;; FIXME it should be possible to delimit the token in complete-input as with
;;; read-token, that is using "" or ~\ ~.

;;; FIXME accelerator in a middle of the line should move the cursor to the end
;;; and then activate it. Currently it does only the former so it is necessary
;;; to press the activator twice.

(define-application-frame accept-test ()
  ()
  (:panes
   (int :interactor
        :text-margins '(:left 20 :top 10))
   ;; (app :application
   ;;      :text-margins '(:left 20 :top 10)
   ;;      :display-time t
   ;;      :scroll-bars '(nil)
   ;;      :display-function (lambda (frame stream)
   ;;                          (present frame 'accept-test :stream stream)
   ;;                          (terpri stream)
   ;;                          (present 42 'integer :stream stream)))
   (txt (outlining (:thickness 16 :background +white+) (make-pane :text-editor))))
  (:geometry :width 1280 :height 720)
  (:pointer-documentation t))

(macrolet ((defdummy (name &optional args &body body)
             `(define-accept-test-command (,name :name t :menu t) ,args
                (format t "~s!~%" ',name)
                ,@body)))
  ;; smoke
  (defdummy com-start)
  ;; common prefix
  (defdummy com-test1)
  (defdummy com-test2)
  ;; common prefix with delimiter
  (defdummy com-dash-one)
  (defdummy com-dash-two)
  ;; Nasty case (common prefix is an exact match)
  (defdummy com-jump ((arg 'integer))
    (format t "argument: ~a~%" arg))
  (defdummy com-jump-high  ((arg 'integer))
    (format t "argument: ~a~%" arg))
  ;; Common prefix with args
  (defdummy com-args-one ((arg 'string))
    (format t "string: ~s~%" arg))
  (defdummy com-args-two ((arg1 'integer)
                          (arg2 'float))
    (format t "intflo: ~s~%" (cons arg1 arg2)))
  (defdummy com-sequence ((arg1 '(sequence integer))
                          (arg2 '(sequence-enumerated symbol integer symbol)))
    (format t "xx: ~a~%xx: ~a~%---~%" arg1 arg2)))

(find-application-frame 'accept-test)
