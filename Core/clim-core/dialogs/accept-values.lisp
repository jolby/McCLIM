;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; TODO Resynchronization:
;;;
;;; The macro ACCEPTING-VALUES captures a continuation that is used to construct
;;; input queries by intercepting calls to accept. Each time the continuation is
;;; invoked, we resynchronize queries based on new ACCEPT calls.
;;;
;;; Each query is associated with a QUERY-IDENTIFIER provided in the invocation
;;; of ACCEPT. If ACCEPT parameters differ, the query needs to be updated too.
;;; Queries may be a subject of three types of changes:
;;;
;;; 1. state change (selected, invalidated, focused etc)
;;;
;;;    State changes may be signified by changing the query ink or focusing the
;;;    dialog associated with. These changes are local to a query and may affect
;;;    its record, but they do not change the state of the model. These changes
;;;    do not require resynchronization but the query record may be redisplayed.
;;;
;;; 2. value change (user inserted a new value)
;;;
;;;    When the query value changes it is necessary to validate it against the
;;;    requested presentation type. When the flag RESYNCHRONIZE-EVERY-PASS is
;;;    true, then we resynchronize all queries by calling the continuation.
;;;    Otherwise it is the same as a stage change.
;;;
;;; 3. model change (new presentation type, view, ..., due to resynchronization)
;;;
;;;    The query model may change when we resynchronize. This may happen because
;;;    the query value has changed and RESYNCHRONIZE-EVERY-PASS flag is true, or
;;;    when the user calls ACCEPT-VALUES-RESYNCHRONIZE -- most notably using the
;;;    ACCEPT-VALUES-COMMAND-BUTTON, or when the user selects "Exit".
;;;
;;; When the form is resynchronized, new queries may appear, old queries may not
;;; be used, or some queries that has disappeared may be referenced again. They
;;; may have different presentation types, so a valid query may become invalid.
;;;
;;; To sum it up, we resynchronize when:
;;; - the form is initially created
;;; - the user calls ACCEPT-VALUES-RESYNCHRONIZE
;;; - the user selects the exit button :EXIT
;;; - the query value changes and RESYNCHRONIZE-EVERY-PASS is true
;;;
;;; We redisplay the query when:
;;; - its query state changes (selected, invalid, focused)
;;; - its query value changes
;;; - the query is modified due to being resynchronized
;;;
;;; I think that programmers should assume that ACCEPT-VALUES may resynchronize
;;; at any time and that RESYNCHRONIZE-EVERY-PASS NIL is an optimization trick
;;; and not a way to limit how many times we call the continuation (i.e twice).
;;; For now resynchronization is left unimplemented. I've already spent too long
;;; rewriting ACCEPTING-VALUES. -- jd 2025-10-30
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; EXIT-BOXES interpretation:
;;;
;;; The specification of EXIT-BOXES is lousy. Genera specified it is a boolean,
;;; but CLIM II says that default bahaves as if the following were supplied:
;;;
;;;   '((:exit "<End> uses these values")
;;;     (:abort "<Abort> aborts"))
;;;
;;; Technically presentation of exit buttons could be customized by subclassing
;;; ACCEPT-VALUES and specializing DISPLAY-EXIT-BOXES, but there is no protocol
;;; to query boxes specified by the user. Our interpretation of this argument is
;;; that this initarg may contain only entries for :EXIT or :ABORT and the list
;;; has the following shape and defaults:
;;;
;;;   (button-type pointer-documentation &key label)
;;;
;;; Where LABEL defaults to (string-capitalize button-type). This way it is
;;; possible to declare that some buttons are not present, and specify labels.
;;; We also change a bit default pointer documentation to:
;;;
;;;   '((:exit "Submit this form" :label (string-capitalize :exit))
;;;     (:abort "Abort this form" :label (string-capitalize :abort))
;;;
;;; ---------------------------------------------------------------------------

(in-package "CLIM-INTERNALS")

;;; FIXME some initargs are for the frame (frame-class, command-table, ...), and
;;; some are for the stream (scroll-bars, width, height, ...). -- jd 2025-09-23
(define-application-frame accept-values
    (standard-application-frame)
  (;; Initargs :FRAME-CLASS, :COMMAND-TABLE, :X-POSITION, :LEFT, :Y-POSITION
   ;; :RIGHT, :WIDTH, :HEIGHT and :RESIZE-FRAME are STANDARD-APPLICATION-FRAME.
   ;;
   ;; ACCEPT-VALUES options
   (own-window
    :initarg :own-window
    :reader accept-values-own-window-p
    :initform nil)
   (av-stream
    :accessor av-stream
    :initform nil)
   (continuation
    :accessor av-displayer
    :reader continuation
    :initarg :continuation)
   (align-prompts
    :initarg :align-prompts
    :reader align-prompts
    :initform nil)
   (view
    :initarg :default-view
    :initform +gadget-dialog-view+
    :accessor stream-default-view)
   (label
    :initarg :label
    :initform nil)
   (scroll-bars
    :initarg :scroll-bars
    :initform nil))
  (:command-definer nil)
  (:command-table (accept-values :inherit-from (accept-values-pane)
                                 :inherit-menu t))
  (:menu-bar nil)
  (:panes (av (with-application-frame (frame)
                (with-slots (scroll-bars label view continuation align-prompts) frame
                  (make-clim-stream-pane :type 'accept-values-pane
                                         :continuation continuation
                                         :align-prompts align-prompts
                                         :scroll-bars scroll-bars
                                         :label label
                                         :default-view view
                                         :width 480 :height 360))))))

(defmethod note-frame-enabled :after (fm (frame accept-values))
  (setf (av-stream frame)
        (get-frame-pane frame 'av)))

(defmethod run-frame-top-level ((frame accept-values) &key &allow-other-keys)
  (accept-values-top-level frame))

(defun accept-values-top-level (frame)
  (let* ((*command-parser* #'menu-command-parser)
         (*partial-command-parser* #'menu-read-remaining-arguments-for-partial-command)
         (stream (av-stream frame))
         (av-stream stream)
         (needs-redisplay nil)
         (*standard-input* stream)
         (*standard-output* stream)
         (*query-io* stream)
         (resize-frame-p (and (accept-values-own-window-p av-stream)
                              (frame-resize-frame frame)))
         (av-record (display-accept-values frame av-stream)))
    (setf (av-record stream) av-record)
    (when-let* ((qid (initially-select-query-identifier av-stream))
                (query (find-av-query qid av-stream)))
      (when (modify-initial-query av-stream)
        (setf (query-replace-p query) nil))
      (av-focus-dialog stream query nil))
    (flet ((execute-command ()
             (when-let ((command (read-frame-command frame :stream stream)))
               (setq needs-redisplay t)
               (execute-frame-command frame command)
               (when (resynchronize-every-pass stream)
                 (accept-values-resynchronize stream)))))
      (loop
        (when needs-redisplay
          (with-overflow-actions (stream :allow :allow)
            (redisplay-output-record av-record stream nil))
          (when resize-frame-p
            (layout-frame frame))
          (setq needs-redisplay nil))
        (when-let ((results (last-results av-stream)))
          (return-from accept-values-top-level
            (apply #'values (last-results av-stream))))
        (execute-command)))))

;;; Display sections of the accepting values gadget.
(defgeneric display-av-label (frame stream view)
  (:method (frame stream view)
    (when-let ((label (slot-value stream 'label)))
      (format stream "~&~a~%" label))))

(defgeneric display-av-queries (frame stream view)
  (:method (frame stream view)
    (setf (fill-pointer (queries stream)) 0)
    (if (last-results stream)
        (setf (last-results stream)
              (multiple-value-list (funcall (continuation stream) frame stream)))
        (funcall (continuation stream) frame stream))))

(defmethod display-exit-boxes (frame stream view)
  (let ((exits (accept-values-exit-boxes stream)))
    (flet ((draw-exit (exit-button)
             (destructuring-bind (button pdoc
                                  &key (label (string-capitalize button)))
                 exit-button
               (let ((ptype `(av-exit-button ,pdoc ,label)))
                 (present button ptype :stream stream :view view
                                       :single-box nil)))))
      (fresh-line stream)
      (loop for rest on exits
            for exit in exits do
        (draw-exit exit)
        (when (cdr rest)
          (format stream " "))))))

(defgeneric display-accept-values (frame stream)
  (:method (frame stream)
    (let ((view (stream-default-view stream))
          (av-stream stream))
      (setf (av-record stream)
            (updating-output (stream)
              (display-av-label frame av-stream view)
              (display-av-queries frame av-stream view)
              (display-exit-boxes frame av-stream view)
              (fresh-line av-stream))))))


(defmacro accepting-values ((&optional (stream t) &rest args)
                            &body body)
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (frame cont)
      `(flet ((,cont (,frame ,stream)
                (declare (ignore ,frame))
                ,@body))
         (invoke-accepting-values ,stream (function ,cont) ,@args)))))

;;; "Upgrade" TEXTUAL-VIEW to TEXTUAL-DIALOG-VIEW.
(defun ensure-dialog-view (view)
  (etypecase view
    ((or textual-dialog-view gadget-dialog-view) view)
    (gadget-view +gadget-dialog-view+)
    ((or textual-view view) +textual-dialog-view+)))

(defun invoke-accepting-values (stream continuation &rest args
                                &key own-window view
                                     x-position y-position width height
                                &allow-other-keys)
  (let* ((frame (apply #'make-application-frame 'accept-values
                       :continuation continuation :stream stream
                       :calling-frame (ignore-errors (pane-frame stream))
                       :left x-position :top y-position
                       :width width :height height
                       args)))
    (if own-window
        (run-frame-top-level frame)
        (let* ((pane-frame (pane-frame stream))
               (old-pretty (frame-pretty-name pane-frame))
               (new-pretty (format nil "~a - Accepting Values" old-pretty))
               (av-stream (apply #'make-accept-values-encapsulating-stream
                                 stream :continuation continuation args))
               (*accepting-values-stream* av-stream))
          (setf (av-stream frame) av-stream)
          (letf (((frame-command-table pane-frame) (frame-command-table frame))
                 ((frame-pretty-name pane-frame) new-pretty))
            (setf (stream-default-view av-stream)
                  (or view (ensure-dialog-view (stream-default-view stream))))
            (unwind-protect (accept-values-top-level frame)
              (when-let ((record (av-record av-stream)))
                (multiple-value-bind (cx cy)
                    (output-record-start-cursor-position record)
                  (erase-output-record record stream nil)
                  ;; Decache all queries to avoid values leaking to other AV
                  ;; calls with coinciding QUERY-IDENTIFIERs. -- jd 2025-12-12
                  (map-over-updating-output
                   (lambda (rec)
                     (when-let ((pcache (parent-cache rec)))
                       (delete-from-map pcache
                                        (output-record-unique-id rec)
                                        (output-record-id-test rec))))
                   record nil)
                  (setf (stream-cursor-position stream)
                        (values cx cy))
                  (finish-output stream)))))))))

