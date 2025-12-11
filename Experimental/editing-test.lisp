(in-package "CLIM-USER")

;;; FIXME
;;;
;;; - yanky highlight -- similar to the above, when we hover highlighted text
;;;   that is selectable, slipping between lines dehighlights the record

(defparameter *initial-text*
  (format nil "~{~A~^~%~}" (lorem-ipsum:paragraphs 5)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload 'lorem-ipsum)
  (import '(climi::input-editor-present)))

(define-application-frame my-frame ()
  ()
  (:panes
   (app :application :text-style (make-text-style :fix nil :small)
                     :text-margins '(:left 50 :top 50 :right 50 :bottom 50)
                     :width 800 :height 600
                     :display-time t
                     :end-of-page-action :scroll
                     :end-of-line-action :wrap*
                     :display-function
        (lambda (frame stream)
          (declare (ignore frame))
          (draw-design stream (stream-page-region stream) :filled nil
                                                          :line-dashes t)
          (present 42)
          (terpri)
          (format stream "Hello world first line~%")
          ;; (dolist (l (lorem-ipsum:paragraphs 1))
          ;;   (format t "~a~%" l))
          (with-new-output-record (stream)
            (with-bounding-rectangle* (:x2 x2 :y2 y2) stream
              (with-translation (stream (- x2 210) (- y2 210))
                (draw-rectangle* t 0 0 95 95 :ink +light-blue+)
                (draw-rectangle* t 105 0 200 95 :ink +light-blue+)
                (draw-rectangle* t 0 105 95 200 :ink +light-blue+)
                (draw-rectangle* t 105 105 200 200 :ink +light-blue+))))))
   (int :interactor :width 800 :height 1280
                    :text-margins '(:left 10 :top 10))
   (dbg :application :text-style (make-text-style :fix nil nil)
                     :text-margins '(:left 10 :top 10)
                     :width 800
                     :display-time nil))
  (:reinitialize-frames t)
  (:layouts (default (horizontally ()
                       (vertically () app int)
                         dbg))
            (nointer (vertically () app dbg))
            (finaler app)))

(defmethod default-frame-top-level :around ((frame my-frame) &rest args)
  (declare (ignore args))
  (climi::if-let ((dbg (get-frame-pane frame 'dbg)))
    (let ((*debug-io* dbg))
      (call-next-method))
    (call-next-method)))

(defun format-table-from-array (stream array)
  (formatting-table (stream)
    (climi::domap (row array)
      (formatting-row (stream)
        (climi::domap (val row)
          (formatting-cell (stream :min-width 50)
            (format stream "~A" val))))))
  (finish-output stream))

(define-presentation-action act-clear-streams
    (blank-area nil my-frame :gesture nil :menu t)
    (object)
  (ignore-errors (window-clear *debug-io*))
  (ignore-errors (window-clear *standard-output*)))

(define-presentation-action act-redisplay-frame
    (blank-area nil my-frame :gesture nil :menu t)
    (object)
  (redisplay-frame-panes *application-frame* :force-p t))

(define-presentation-action act-print-ipsum
    (blank-area nil my-frame :gesture nil :menu t)
    (object)
  (with-text-size (*standard-output* :small)
    (dolist (l (lorem-ipsum:paragraphs 2))
      (format t "~a~%" l))))

(define-gesture-name :edit :pointer-button-press (:left :control)
  :unique nil)

(defun print-help (stream redraw-counter)
  ;#+ (or)
  (with-input-editor-typeout (stream :erase t)
    (format-table-from-array stream
                             '(("!" "Updating Noise String")
                               ("@" "Accept result 31337")))
    (fresh-line stream)
    (format stream "Activation gestures: ~s~%" *activation-gestures*)
    (format stream "Accelerator gestures: ~s~%" *accelerator-gestures*)
    (format stream "Input buffer: ~s~%" (stream-input-buffer stream))
    (format stream "Redraw counter: ~s~%" redraw-counter)))

(defun parse-line (stream redraw-counter)
  (loop for gesture = (read-gesture :stream stream)
        for i from 0
        do (case gesture
             (#\!
              (input-editor-format stream "[~a:~a]" redraw-counter i))
             (#\@
              ;; Remove @ from the buffer so the item is not added ad nauseum.
              (replace-input stream "" :buffer-start (1- (stream-scan-pointer stream)))
              (input-editor-present 31337 stream))
             (#\return (loop-finish)))
        finally (return i)))

(define-presentation-action act-editing
    (blank-area nil my-frame :gesture :edit :menu nil)
    (object)
  (let ((redraw-counter 0)
        (stream *standard-output*))
    (format stream "[xxx] ")
    (with-input-editing (stream :initial-contents *initial-text*)
      (incf redraw-counter)
      (loop repeat 3 do (read-gesture :stream stream))
      ;(input-editor-format stream "(...)")
      ;(print-help stream redraw-counter)
      (parse-line stream redraw-counter))
    (fresh-line stream)))

(define-my-frame-command com-select-foobar
    ((arg 'integer :gesture :select))
  (format t "~&Selected ~a~%" arg))

(define-my-frame-command (com-accept-string :menu t) ()
  (let ((*standard-input* *standard-output*))
    (let ((str (accept 'string :prompt "Type something")))
      (format t "~%~%Accepted ~s~%" str))))

;;; Note two spaces. This tests whether the partial completer does not go awry.
(define-my-frame-command (com-nasty-command :menu nil :name "Nasty  Command") ()
  (let ((*standard-input* *standard-output*))
    (format t "Congratulations, nasty command parsed!~%")))

(define-my-frame-command (com-complete-input :menu t :keystroke (#\i :control)
                                             :name t)
    ()
  (flet ((completer (string action)
           (declare (ignore action))
           (cond
             ((equalp string "done")
              (values "[DONE]" t :done 0 nil))
             ((let ((n (length string)))
                (and (not (zerop n))
                     (char= (elt string (1- n)) #\@)))
              (values string t :custom 0 nil))
             (t
              (values (format nil "~a.. not good" string) 0 nil)))))
    (fresh-line)
    (princ "Yo> ")
    (multiple-value-bind (object successp string)
        (complete-input *standard-output* #'completer)
      (format t "~&(~s ~s ~s)~%" object successp string))))

(define-my-frame-command (com-hack :name t) ()
  )

(define-my-frame-command (com-clearall :name t) ()
  (window-clear *standard-output*))

;;; FIXME can't advance (delimiter)
(define-my-frame-command (com-clear-all :name t) ()
  (window-clear *standard-output*))

(define-my-frame-command (com-test-typeout :name t) ()
  (let ((stream *standard-input*))
    (fresh-line stream)
    (with-input-editing (stream)
      (input-editor-format stream "Type something! ")
      (with-input-editor-typeout (stream :erase t)
        (format stream "Typeeout! ~a~%" (get-internal-run-time)))
      (with-input-editor-typeout (stream)
        (format stream "Something more!~%"))
      (handler-case (loop
                      for i from 0
                      for c = (stream-read-gesture stream)
                      ;; when (zerop (mod i 10)) do
                      ;;   (with-input-editor-typeout (stream)
                      ;;     (format stream "Something new! ~a~%" c))
                      )
        (accelerator-gesture ())))))

;; (define-my-frame-command (com-accept-values :menu t) ()
;;   (let ((*standard-input* *standard-output*))
;;    (accepting-values (t :align-prompts t)
;;      (accept 'string :prompt "string 1")
;;      (accept 'string :prompt "string 2"))))

(defparameter *f1* (find-application-frame 'my-frame :current-layout 'finaler))

;; *f1*

