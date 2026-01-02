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
(defmacro define-accept-values-command (name-and-options args &body body)
  `(define-command (,@name-and-options :command-table accept-values-pane)
       ,args
     ,@body))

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
    (accepting-values-query nil accept-values-pane
     :gesture :select
     :menu nil)
    (object event frame)
  (let ((av (query-stream object)))
    (if (eql (selected-query av) object)
        (av-focus-dialog av object event)
        (execute-frame-command frame `(com-edit-query ,object :event ,event)))))

(define-accept-values-command (com-reset-query)
    ((query 'accepting-values-query :gesture :delete))
  (av-update-query query
                   (query-default-value query)
                   (query-default-ptype query))
  (setf (query-replace-p query) t)
  (setf (query-invalid-p query) nil)
  (when-let ((prompt (av-query-prompt query)))
    (av-reset-stream prompt query)))

(define-accept-values-command (com-edit-query)
    ((query 'accepting-values-query :gesture :edit)
     &key
     (event '(or null event) :default nil ))
  (let* ((av (query-stream query))
         (thunk (lambda () (av-focus-dialog av query event)))
         (lambda-event (make-instance 'lambda-event :sheet av :thunk thunk)))
    (setf (selected-query av) query)
    (queue-event av lambda-event)))

(define-accept-values-command (com-edit-selected-query :keystroke :edit)
    ()
  (when-let* ((av (av-stream *application-frame*))
              (query (selected-query av)))
    (com-edit-query query)))

(define-accept-values-command (com-reset-selected-query :keystroke :delete)
    ()
  (when-let* ((av (av-stream *application-frame*))
              (query (selected-query av)))
    (com-reset-query query)))

(define-accept-values-command (com-next-query :keystroke (#\n :meta))
    ()
  (when-let ((av (av-stream *application-frame*)))
    (let* ((selected-query (selected-query av))
           (all-queries (coerce (queries av) 'list))
           (member-query (member selected-query all-queries)))
      (setf (selected-query av)
            (cond ((or (null selected-query)
                       (null member-query))
                   (first all-queries))
                  ((rest member-query)
                   (second member-query))
                  (t
                   (first all-queries)))))))

(define-accept-values-command (com-prev-query :keystroke (#\p :meta))
    ()
  (when-let ((av (av-stream *application-frame*)))
    (let* ((selected-query (selected-query av))
           (all-queries (reverse (coerce (queries av) 'list)))
           (member-query (member selected-query all-queries)))
      (setf (selected-query av)
            (cond ((or (null selected-query)
                       (null member-query))
                   (first all-queries))
                  ((rest member-query)
                   (second member-query))
                  (t
                   (first all-queries)))))))

(define-accept-values-command (com-query-execute) ((cont t))
  (funcall cont))


(define-presentation-type av-exit-button (pointer-documentation label))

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
       (accept-values-resynchronize av)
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

(macrolet ((define-accelerator (keystroke command)
             `(add-keystroke-to-command-table
               'accept-values-pane ',keystroke
               :function (lambda (&rest args)
                           (declare (ignore args))
                           ,command)
               :errorp nil)))
  (define-accelerator (#\[ :control) (av-execute-exit-button :exit))
  (define-accelerator (#\] :control) (av-execute-exit-button :abort)))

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
