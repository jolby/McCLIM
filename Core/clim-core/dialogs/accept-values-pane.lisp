;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; ACCEPT-VALUES-PANE is not specified in CLIM II, but it is part of both Franz
;;; and LW CLIM, so I'm going to implement it to make it easier to port existing
;;; software. From the McCLIM perspective it is an extension.

(in-package "CLIM-INTERNALS")

(defvar *accepting-values-stream* nil)

(defgeneric av-stream (frame)
  (:method (frame)
   (or *accepting-values-stream*
       (let ((sheet (port-keyboard-input-focus (port frame))))
         (if (typep sheet 'accept-values-mixin)
             sheet
             (find-pane-of-type (frame-top-level-sheet frame)
                                'accept-values-mixin))))))

(defclass accept-values-encapsulating-stream
    (accept-values-mixin standard-encapsulating-stream)
  ())

(defun make-accept-values-encapsulating-stream (stream &rest args)
  (apply #'make-instance 'accept-values-encapsulating-stream :stream stream args))


(defclass accept-values-pane (accept-values-mixin clim-stream-pane)
  ()
  (:default-initargs :default-view +gadget-dialog-view+))

(defmethod clim:redisplay-frame-pane :before
    (frame (av accept-values-pane) &key force-p)
  (declare (ignore frame force-p))
  (accept-values-reset-queries av))

(defun accept-values-pane-displayer
    (frame stream &key displayer resynchronize-every-pass)
  (declare (ignore resynchronize-every-pass))
  (setf (fill-pointer (queries stream)) 0)
  (setf (av-displayer stream) displayer)
  (display-accept-values frame stream))

(define-command-table accept-values-pane)

(define-command (com-query-execute :command-table accept-values-pane) ((cont t))
  (funcall cont))

(defmethod invoke-accept-values-command-button
    ((stream accept-values-mixin) continuation view prompt
     &key documentation (query-identifier prompt) cache-value cache-test resynchronize)
  (declare (ignore documentation resynchronize cache-value cache-test))
  (updating-output (stream :unique-id query-identifier
                           :id-test #'equal)
    (with-output-as-presentation (stream `(com-query-execute ,continuation)
                                         '(command :command-table accept-values-pane))
      (etypecase prompt
        (string (write-string prompt stream))
        (function (funcall prompt))))))

(defmacro accept-values-command-button
    ((&optional (stream t) &rest args
      &key documentation query-identifier cache-value cache-test resynchronize)
     prompt &body body)
  (declare (ignore documentation query-identifier cache-value cache-test
                   resynchronize))
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (cont)
      `(flet ((,cont () ,@body))
         (invoke-accept-values-command-button ,stream (function ,cont)
                                              (stream-default-view ,stream)
                                              ,prompt ,@args)))))

(defun av-change-query (query new-value)
  (let ((av (query-stream query)))
    (flet ((resync ()
             (let ((ptype (query-ptype query)))
               (if (presentation-typep new-value ptype)
                   (av-update-query query new-value ptype)
                   (av-update-query query new-value nil)))))
      (let ((event (make-instance 'lambda-event :sheet av :thunk #'resync)))
        (queue-event av event)))))

(define-presentation-action act-focus-query
    (accepting-values-query nil accept-values-pane :gesture :select :menu nil)
    (object)
  (let ((stream (query-stream object)))
    (av-select-query stream (selected-query stream) object)))

(define-presentation-action act-edit-query
    (accepting-values-query nil accept-values-pane :gesture :edit :menu nil)
    (object event)
  (let ((stream (query-stream object)))
    (av-focus-dialog stream object event)))

(define-presentation-action act-reset-query
    (accepting-values-query nil accept-values-pane :gesture :delete :menu nil)
    (query)
  (av-reset-query query))

;;; Keyboard actions rely on McCLIM extension :ACTION. --jd 2026-01-05
(defmacro define-av-accelerator ((name &key keystroke) () &body body)
  (declare (ignore name))
  (let ((args (gensym)))
    `(add-keystroke-to-command-table 'accept-values-pane ',keystroke
                                     :action (lambda (&rest ,args)
                                               (declare (ignore ,args))
                                               ,@body)
                                     :errorp nil)))

(define-gesture-name av-next :keyboard (#\n :meta))
(define-gesture-name av-prev :keyboard (#\p :meta))

(define-gesture-name av-exit :keyboard (#\[ :control))
(define-gesture-name av-abort :keyboard (#\] :control))

(define-av-accelerator (act-edit-selected-query :keystroke :edit) ()
  (when-let* ((stream (av-stream *application-frame*))
              (query (selected-query stream)))
    (av-focus-dialog stream query nil)))

(define-av-accelerator (act-reset-selected-query :keystroke :delete) ()
  (when-let* ((av (av-stream *application-frame*))
              (query (selected-query av)))
    (av-reset-query query)))

(define-av-accelerator (act-next-query :keystroke av-next) ()
  (when-let ((av (av-stream *application-frame*)))
    (let* ((all-queries (coerce (queries av) 'list))
           (selected-query (selected-query av))
           (member-query (member selected-query all-queries))
           (new-query (cond ((or (null selected-query)
                                 (null member-query))
                             (first all-queries))
                            ((rest member-query)
                             (second member-query))
                            (t
                             (first all-queries)))))
      (av-select-query av selected-query new-query))))

(define-av-accelerator (act-prev-query :keystroke av-prev)
    ()
  (when-let ((av (av-stream *application-frame*)))
    (let* ((all-queries (reverse (coerce (queries av) 'list)))
           (selected-query (selected-query av))
           (member-query (member selected-query all-queries))
           (new-query (cond ((or (null selected-query)
                                 (null member-query))
                             (first all-queries))
                            ((rest member-query)
                             (second member-query))
                            (t
                             (first all-queries)))))
      (av-select-query av selected-query new-query))))

;;; FIXME provide a specializable function for user-specified buttons.
(defun av-execute-exit-button (button)
  (case button
    (:refresh
     (when-let ((av (av-stream *application-frame*)))
       (accept-values-resynchronize av)))
    (:reset
     (when-let ((av (av-stream *application-frame*)))
       (redisplay-frame-pane *application-frame* av :force-p t)))
    (:exit
     (when-let ((av (av-stream *application-frame*)))
       (accept-values-redisplay-dialog av)
       (let ((all-good-p t))
         (domap (query (queries av))
           (unless (av-query-ok-p query)
             (setf (query-invalid-p query) t
                   all-good-p nil)))
         (when all-good-p
           (setf (last-results av) t)
           ;; Ensure progress of the command loop.
           (execute-frame-command *application-frame* `(com-null-command))))))
    (:abort
     (abort))
    (:help
     (notify-user *application-frame* "There is no helping that."))
    (otherwise
     (flet ((doom ()
              (notify-user *application-frame*
                           (format nil "Pressed ~s." button))))
       (execute-frame-command *application-frame*
                              `(com-query-execute ,(function  doom)))))))

(define-av-accelerator (act-exit :keystroke av-exit) ()
  (av-execute-exit-button :exit))

(define-av-accelerator (act-abort :keystroke av-abort) ()
  (av-execute-exit-button :abort))

(define-presentation-type av-exit-button (pointer-documentation label))

(define-presentation-action act-av-query-exit
    (av-exit-button nil accept-values-pane
     :pointer-documentation ((object presentation stream)
                             (with-presentation-type-parameters
                                 (av-exit-button (presentation-type presentation))
                               (write-string pointer-documentation stream))))
    (button)
  (av-execute-exit-button button))

(define-presentation-method present (object
                                     (type av-exit-button)
                                     stream
                                     (view textual-view)
                                     &rest args)
  (declare (ignore args))
  (format stream "[~a]" label))

(define-presentation-method present (object
                                     (type av-exit-button)
                                     stream
                                     (view gadget-view)
                                     &rest args)
  (declare (ignore args))
  (surrounding-output-with-border (stream :shape :rounded
                                          :background +light-grey+
                                          :highlight-background +light-yellow+
                                          :padding-y 1)
    (format stream "~a" label)))
