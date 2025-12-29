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
    (standard-application-frame standard-encapsulating-stream)
  ((query-from-id :accessor query-from-id :initform (make-hash-table :test #'equal))
   ;; This is an ordered sequence used by next/prev commands.
   (queries :accessor queries :initform (make-array 0 :adjustable t :fill-pointer t))
   (av-record :accessor av-record :initform nil)
   (selected-query :accessor selected-query :initform nil)
   (continuation :reader continuation :initarg :continuation)
   (last-results :accessor last-results :initform nil)
   (generation :accessor generation :initform 0)
   ;; Initargs :FRAME-CLASS, :COMMAND-TABLE, :X-POSITION (->:LEFT), :Y-POSITION
   ;; (->:RIGHT), :WIDTH, :HEIGHT and :RESIZE-FRAME are MAKE-APPLICATION-FRAME.
   ;;
   ;; Moreover we need to keep track of the following options:
   (exit-boxes
    :initarg :exit-boxes
    :reader accept-values-exit-boxes)
   (initially-select-query-identifier
    :initarg :initially-select-query-identifier
    :reader initially-select-query-identifier
    :initform nil)
   (modify-initial-query
    :initarg :modify-initial-query
    :reader modify-initial-query
    :initform nil)
   (resynchronize-every-pass
    :initarg :resynchronize-every-pass
    :reader resynchronize-every-pass
    :initform nil)
   (align-prompts
    :initarg :align-prompts
    :reader align-prompts
    :initform nil)
   ;; Frame options
   (own-window
    :initarg :own-window
    :reader accept-values-own-window-p
    :initform nil)
   ;; Stream options (applicable only when OWN-WINDOW is true).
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
  (:menu-bar nil)
  (:pane (with-application-frame (frame)
           (with-slots (scroll-bars label view) frame
             (make-clim-stream-pane :type 'application-pane
                                    :scroll-bars scroll-bars
                                    :label label
                                    :default-view view
                                    :width 480 :height 360))))
  (:default-initargs :exit-boxes '((:exit "Submit this form" :label "OK")
                                   (:abort "Abort this form" :label "Cancel"))))

(defclass accepting-values-query ()
  ((query-identifier :reader query-identifier :initarg :query-identifier)
   (query-ptype :accessor query-ptype :initarg :query-ptype)
   (query-record :accessor query-record :initarg :query-record)
   (query-view :accessor query-view :initarg :query-view)
   (query-stream :accessor query-stream :initarg :query-stream)
   ;;
   (query-default-value :accessor query-default-value :initarg :query-default-value)
   (query-default-ptype :accessor query-default-ptype :initarg :query-default-ptype)
   (query-current-value :accessor query-current-value :initarg :query-current-value)
   (query-current-ptype :accessor query-current-ptype :initarg :query-current-ptype)
   ;;
   (replacep :accessor query-replace-p :initform t)
   (invalidp :accessor query-invalid-p :initform nil)
   (changedp :accessor query-changed-p :initform nil)
   ;; debug
   (counter :accessor counter :initform 0))
  (:default-initargs
   :query-identifier    (alexandria:required-argument :query-identifier)
   :query-ptype         (alexandria:required-argument :query-ptype)
   :query-record        nil
   :query-default-value (alexandria:required-argument :query-default-value)
   :query-default-ptype (alexandria:required-argument :query-default-ptype)
   :query-current-value (alexandria:required-argument :query-current-value)
   :query-current-ptype (alexandria:required-argument :query-current-ptype)))

(defun find-av-query (query-identifier stream)
  (find query-identifier (queries stream) :key #'query-identifier :test #'equal))

(defun accept-values-top-level (frame)
  (let* ((*command-parser* #'menu-command-parser)
         (*partial-command-parser* #'menu-read-remaining-arguments-for-partial-command)
         (stream (encapsulating-stream-stream frame))
         (needs-redisplay nil)
         (*standard-input* frame)
         (*standard-output* frame)
         (*query-io* frame)
         (resize-frame-p (and (accept-values-own-window-p frame)
                              (frame-resize-frame frame)))
         (av-record (updating-output (stream)
                      (display-accept-values frame stream)
                      (fresh-line stream))))
    (setf (av-record frame) av-record)
    (when-let* ((qid (initially-select-query-identifier frame))
                (query (find-av-query qid frame)))
      (when (modify-initial-query frame)
        (setf (query-replace-p query) nil))
      (com-edit-query query))
    (flet ((execute-command ()
             (when-let ((command (read-frame-command frame :stream frame)))
               (setq needs-redisplay t)
               (execute-frame-command frame command)
               (when (resynchronize-every-pass frame)
                 (accept-values-resynchronize frame)))))
      (loop
        (when needs-redisplay
          (with-overflow-actions (stream :allow :allow)
            (redisplay-output-record av-record stream nil))
          (when resize-frame-p
            (layout-frame frame))
          (setq needs-redisplay nil))
        (when-let ((results (last-results frame)))
          (return-from accept-values-top-level
            (apply #'values (last-results frame))))
        (execute-command)))))

(defmethod note-frame-enabled :after (fm (frame accept-values))
  (setf (slot-value frame 'stream)
        (frame-standard-output frame)))

(defmethod run-frame-top-level ((frame accept-values) &key &allow-other-keys)
  (accept-values-top-level frame))

(defmacro accepting-values ((&optional (stream t) &rest args)
                            &body body)
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (cont)
      `(flet ((,cont (,stream) ,@body))
         (invoke-accepting-values ,stream (function ,cont) ,@args)))))

(defvar *accepting-values-stream* nil)

;;; Display sections of the accepting values gadget.
(defgeneric display-av-label (frame stream view)
  (:method ((frame accept-values) stream view)
    (unless (accept-values-own-window-p frame)
      (when-let ((label (slot-value frame 'label)))
        (format stream "~&~a~%" label)))))

(defgeneric display-av-queries (frame stream view)
  (:method ((frame accept-values) stream view)
    (setf (slot-value frame 'stream) stream)
    (setf (fill-pointer (queries frame)) 0)
    (if (last-results frame)
        (setf (last-results frame)
              (multiple-value-list (funcall (continuation frame) frame)))
        (funcall (continuation frame) frame))))

(defgeneric display-accept-values (frame stream)
  (:method ((frame accept-values) stream)
    (let ((view (stream-default-view frame)))
      (display-av-label frame stream view)
      (display-av-queries frame stream view)
      (display-exit-boxes frame stream view))))

;;; This function is called instead of ACCEPT-1 in STREAM-ACCEPT.
(defgeneric query-for-accept (stream query &rest args)
  (:method ((stream accept-values) query &rest args)
    (declare (ignore args))
    (let ((real-stream (encapsulating-stream-stream stream))
          (query-identifier (query-identifier query))
          (ptype (query-ptype query))
          (view (query-view query))
          (value (query-current-value query)))
      (accept-present-default ptype real-stream view value
                              (query-current-ptype query)
                              query query-identifier))))

;;; FIXME generation is not used in updating-output cache values
;;; FIXME should calling this function queue a command like AV-RESYNCHRONIZE?
(defmethod accept-values-resynchronize ((av accept-values))
  (incf (generation av)))

;;; FIXME when RESYNCHRONIZE-EVERY-PASS is true use ACCEPT-VALUES-RESYNCHRONIZE,
;;; otherwise we should update only the query record. -- jd 2025-10-15
(defun av-resynchronize (query)
  (let ((av (query-stream query)))
    (flet ((resync ()
             (throw-object-ptype `(com-null-command)
                                 '(command :command-table accept-values))))
      (let ((event (make-instance 'lambda-event :sheet av :thunk #'resync)))
        (queue-event av event)))))

(defun av-change-query (query-identifier new-value)
  (when-let ((av *accepting-values-stream*))
    (flet ((resync ()
             (throw-object-ptype `(com-change-query ,query-identifier ,new-value)
                                 '(command :command-table accept-values))))
      (let ((event (make-instance 'lambda-event :sheet av :thunk #'resync)))
        (queue-event av event)))))

(defun av-update-query (query value ptype)
  (setf (query-current-ptype query) ptype
        (query-current-value query) value
        (query-replace-p query) nil
        (query-invalid-p query) (null ptype)
        (query-changed-p query) t))

(defun av-recast-query (query value ptype)
  (assert (not (presentation-typep value ptype)))
  (let* ((current-ptype (query-current-ptype query))
         (string (when value
                   (present-to-string value current-ptype))))
    (handler-case
        (let ((value (accept-from-string ptype string)))
          (setf (query-current-value query) value
                (query-current-ptype query) ptype
                (query-invalid-p query) (null ptype)
                (query-changed-p query) t))
      (error ()
        (setf (query-current-value query) string
              (query-current-ptype query) nil
              (query-changed-p query) t)
        (when (not (null string))
          (query-invalid-p query) t)))))

(defun av-stream-query (stream)
  (when-let* ((av *accepting-values-stream*)
              (edit-record (%stream-editor-record stream))
              (query-record (parent-cache edit-record)))
    (find-av-query (output-record-unique-id query-record) av)))

(defun av-query-prompt (query)
  (when-let* ((query-record (query-record query))
              (query-dialog (find-cached-output-record
                             query-record nil t
                             :unique-id :dialog-gadget
                             :unique-id-test #'eql)))
    (map-over-updating-output
     (lambda (record)
       (let ((unique-id (output-record-unique-id record)))
         (when (input-editing-stream-p unique-id)
           (return-from av-query-prompt unique-id))))
     query-dialog nil)
    nil))

(defun av-query-selected-p (query)
  (eql query (selected-query (query-stream query))))

(defun av-query-ink (query)
  (let ((selectedp (av-query-selected-p query))
        (invalidp (query-invalid-p query)))
    (cond
      ((and selectedp invalidp) +red+)
      (selectedp +blue+)
      (invalidp +dark-red+)
      (t +foreground-ink+))))

(defun av-query-ok-p (query)
  (let ((ptype (query-ptype query))
        (current-ptype (query-current-ptype query))
        (current-value (query-current-value query)))
    (and current-ptype
         (presentation-subtypep current-ptype ptype)
         (presentation-typep current-value ptype))))


(defmacro with-av-focus-manager ((stream query event) &body body)
  (with-gensyms (nstream nquery nevent)
    `(progn
       (when (find-restart 'refocus-stream)
         (invoke-restart 'refocus-stream stream query event))
       (unwind-protect
            (loop do
              (restart-case (progn ,@body (loop-finish))
                (refocus-stream (,nstream ,nquery ,nevent)
                  (unless (eql ,stream ,nstream)
                    ;; FIXME we should reopen stream using initially-seleced-query.
                    ;; FIXME resynchronizing query will escape from this context.
                    (av-apply-stream ,stream ,query)
                    (close ,stream))
                  (setf ,stream ,nstream ,query ,nquery ,event ,nevent))))
         (av-apply-stream ,stream ,query)
         (close stream)
         (av-resynchronize query)))))

(defun av-focus-stream (stream query event)
  (with-av-focus-manager (stream query event)
    (with-input-context ((query-ptype query))
        (object object-type)
        (let ((old-value (copy-seq (stream-input-buffer stream))))
          (when (query-replace-p query)
            (av-reset-stream stream ""))
          (setf (stream-open-p stream) t)
          (when event
            (stream-process-gesture stream event t))
          (handler-case (restart-input-editing stream)
            (:no-error (&rest values)
              (declare (ignore values))
              (av-apply-stream stream query))
            (abort-gesture ()
              (av-reset-stream stream old-value))))
      (t
       (av-update-query query object object-type)
       (av-reset-stream stream query)))))

;;; query <- stream
;;;
;;; KLUDGE to whisk away the accept-result from the buffer. -- jd 2025-12-18
(defun av-accept-from-stream (stream query)
  (reset-scan-pointer stream)
  (setf (stream-insertion-pointer stream)
        (stream-fill-pointer stream))
  (let ((type (query-ptype query)))
    (handler-case (stream-read-gesture stream :timeout 0)
      (accelerator-gesture (c)
        (let ((event (accelerator-gesture-event c)))
          (when (accept-result-p event)
            (let ((typ (accept-result-type event)))
              (when (presentation-subtypep typ type)
                (return-from av-accept-from-stream
                  (values (accept-result-object event) typ))))))))
    (let ((string (stream-input-buffer stream))
          (default (query-default-value query))
          (default-supplied-p (query-default-ptype query)))
      (if default-supplied-p
          (accept-from-string type string :default default
                                          :default-type type)
          (accept-from-string type string :default-type type)))))

(defun av-apply-stream (stream query)
  (handler-case
      (multiple-value-bind (object object-type)
          (av-accept-from-stream stream query)
        (av-update-query query object object-type))
    (error (condition)
      (declare (ignore condition))
      (let ((string (copy-seq (stream-input-buffer stream))))
        (if (and (presentation-subtypep (query-ptype query) 'string)
                 (equal string ""))
            ;; When the input is empty we may end up here.
            (av-update-query query string (query-ptype query))
            (av-update-query query string nil))))))

;;; stream <- (or string query)
(defun av-reset-stream (stream query)
  (setf (stream-scan-pointer stream)
        (stream-fill-pointer stream))
  (if (stringp query)
      (replace-input stream query)
      (if (query-current-ptype query)
          (presentation-replace-input* stream
                                       (query-current-value query)
                                       (query-current-ptype query)
                                       (query-view query))
          (replace-input stream ""))))

(defun av-focus-dialog (stream object event)
  (if-let ((ie-stream (av-query-prompt object)))
    (av-focus-stream ie-stream object event)
    (funcall-presentation-generic-function
     accept (query-ptype object) stream (query-view object)
     :query-identifier (query-identifier object))))


(define-presentation-action act-focus-query
    (accepting-values-query nil accept-values
     :gesture :select
     :menu nil)
    (object event frame)
  (let ((av (query-stream object)))
    (if (eql (selected-query av) object)
        (av-focus-dialog av object event)
        (execute-frame-command frame `(com-edit-query ,object :event ,event)))))

(define-accept-values-command (com-change-query)
    ((query-identifier 't)
     (new-value 't))
  (when-let* ((av *accepting-values-stream*)
              (query (find-av-query query-identifier av)))
    (let ((ptype (query-ptype query)))
      (if (presentation-typep new-value ptype)
          (av-update-query query new-value ptype)
          (av-update-query query new-value nil)))))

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
  (when-let* ((av *accepting-values-stream*)
              (query (selected-query av)))
    (com-edit-query query)))

(define-accept-values-command (com-reset-selected-query :keystroke :delete)
    ()
  (when-let* ((av *accepting-values-stream*)
              (query (selected-query av)))
    (com-reset-query query)))

(define-accept-values-command (com-next-query :keystroke (#\n :meta))
    ()
  (when-let ((av *accepting-values-stream*))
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
  (when-let ((av *accepting-values-stream*))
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

(define-accept-values-command (com-query-button) ((cont t))
  (funcall cont))


(define-presentation-type av-exit-button (pointer-documentation label))

(define-presentation-to-command-translator act-av-query-exit
    (av-exit-button com-query-exit accept-values
     :pointer-documentation ((object presentation stream)
                             (with-presentation-type-parameters
                                 (av-exit-button (presentation-type presentation))
                               (write-string pointer-documentation stream))))
    (object)
  `(,object))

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

(macrolet ((define-accelerator (keystroke command)
             `(add-keystroke-to-command-table
               'accept-values ',keystroke :command ',command :errorp nil)))
  (define-accelerator (#\[ :control) (com-query-exit :exit))
  (define-accelerator (#\] :control) (com-query-exit :abort)))

(define-accept-values-command (com-query-exit) ((button t))
  (ecase button
    (:abort
     (abort))
    (:exit
     (when-let ((av *accepting-values-stream*))
       (let ((all-good-p t))
         (domap (query (queries av))
           (unless (av-query-ok-p query)
             (setf (query-invalid-p query) t
                   all-good-p nil)))
         (if all-good-p
             (setf (last-results av) t)
             (accept-values-resynchronize av)))))))

(defmethod display-exit-boxes ((frame accept-values) stream view)
  (let ((exits (accept-values-exit-boxes frame)))
    (flet ((draw-exit (exit-button)
             (destructuring-bind (button pdoc
                                  &key (label (string-capitalize button)))
                 exit-button
               (let ((ptype `(av-exit-button ,pdoc ,label)))
                 (present button ptype :stream stream :view view
                                       :single-box nil)))))
      (destructuring-bind (&optional b1 b2) exits
        (when b1
          (fresh-line stream)
          (draw-exit b1))
        (when b2
          (assert b1)
          (format stream " ")
          (draw-exit b2))))))

;;; This method is used to intercept calls to ACCEPT create when necessary the
;;; intermediate query object. The object maintains the state and the output
;;; record of the accept form across the accepting values loop iterations.
;;; 
;;; Creating a query also adds an updating output record that initially displays
;;; ACCEPT-PRESENT-DEFAULT. We can't call eagerly ACCEPT to avoid blocking the
;;; execution of the continuation. Only after we redisplay the selected record
;;; to call ACCEPT.
(defmethod stream-accept ((stream accept-values) ptype &rest args
                          &key default default-type
                               view prompt (query-identifier prompt)
                          &allow-other-keys)
  (assert (presentation-subtypep default-type ptype))
  (when (and (null default-type) (presentation-typep default ptype))
    (setf default-type ptype))
  (let* ((real-stream (encapsulating-stream-stream stream))
         (query (find-av-query query-identifier stream))
         (value (query-current-value query))
         (invalidp (query-invalid-p query))
         (selected (av-query-selected-p query))
         (cache-value (list ptype view value invalidp selected)))
    (updating-output (real-stream :unique-id query-identifier
                                  :id-test #'equal
                                  :cache-value cache-value
                                  :cache-test #'equal
                                  :parent-cache real-stream)
      (setf (query-record query) *current-updating-output*)
      (with-output-as-presentation
          (real-stream query 'accepting-values-query :single-box t)
        (apply #'prompt-for-accept stream ptype (query-view query)
               :display-default nil args)
        (apply #'query-for-accept stream query args)))
    (let ((changed-p (query-changed-p query)))
      (setf (query-changed-p query) nil)
      (values (query-current-value query)
              (query-current-ptype query)
              changed-p))))

;;; It is possible that the query properties change and then the object must
;;; be updated accordingly.
(defun ensure-query (stream ptype &rest args
                     &key prompt (query-identifier prompt)
                          default default-type (view (stream-default-view stream))
                     &allow-other-keys)
  (declare (ignore args))
  (check-type stream accept-values)
  ;; This assert is to ensure, that in the body there are no two accept
  ;; invocations with the same QUERY-IDENTIFIER. -- jd 2025-12-13
  (assert (not (find-av-query query-identifier stream))
          ()
          "ACCEPT-VALUES :QUERY-IDENTIFIER ~s is not unique." query-identifier)
  (multiple-value-bind (query presentp)
      (ensure-gethash query-identifier (query-from-id stream)
                      (make-instance 'accepting-values-query
                                     :query-ptype ptype
                                     :query-view view
                                     :query-stream stream
                                     :query-identifier query-identifier
                                     :query-default-ptype default-type
                                     :query-default-value default
                                     :query-current-ptype default-type
                                     :query-current-value default))
    ;; We maintain a separate sequence for queries to maintains their order
    ;; for the keyboard navigation (next/previous query). The fill pointer is
    ;; re-set before each iteration.
    (vector-push-extend query (queries stream))
    (when presentp
      (setf (query-ptype query) ptype
            (query-view query) view
            (query-default-ptype query) default-type
            (query-default-value query) default)
      (let ((current-value (query-current-value query))
            (current-ptype (query-current-ptype query)))
        ;; ptype value
        ;; -----------
        ;; [null null] -> missing value (nothing was typed)
        ;; [null true] -> invalid value (i.e parsing error)
        ;; [true    T] -> correct value (succesfully typed)
        ;;
        ;; We want to update current type and value when a value is not missing
        ;; and when the current presentation type does not conform to the new
        ;; specification. Otherwise we may reuse old values. -- jd 2025-10-27
        (when (and (or current-ptype current-value)
                   (or (null current-ptype)
                       (not (presentation-subtypep current-ptype ptype))))
          (if (presentation-typep current-value ptype)
              (av-update-query query current-value ptype)
              (av-recast-query query current-value ptype)))))
    query))

;;; "Upgrade" TEXTUAL-VIEW to TEXTUAL-DIALOG-VIEW.
(defun compute-default-textual-view (type view)
  (declare (ignore type view))
  +textual-dialog-view+)

(define-default-presentation-method accept-present-default
    (type stream (view textual-view) default default-supplied-p
          present-p query-identifier)
  (funcall-presentation-generic-function accept-present-default
                                         type
                                         stream
                                         (compute-default-textual-view type view)
                                         default default-supplied-p
                                         present-p
                                         query-identifier))

(define-default-presentation-method accept
    (type stream (view textual-view) &key default default-type query-identifier)
  (funcall-presentation-generic-function accept
                                         type
                                         stream
                                         (compute-default-textual-view type view)
                                         :default default
                                         :default-type default-type
                                         :query-identifier query-identifier))

;;; The parameter present-p is not described in the specification. We use it
;;; internally to pass the query object that contains the current value, the
;;; record etc. Less sophisticated methods may ignore it.
;;;
;;; When user edits the query, then we pass its presentation type and value as
;;; the presentation-type and default parameters. This method may be ignorant
;;; whether it is really the "default" value.
(define-default-presentation-method accept-present-default
    (type stream (view textual-dialog-view)
     default default-supplied-p present-p query-identifier)
  (labels ((ensure-min (ie-stream)
             ;; Ensure a minimal size of the editor.
             (multiple-value-bind (cx cy) (stream-cursor-position ie-stream)
               (let ((min-hs 24)
                     (min-ws 48))
                 (with-translation (stream cx cy)
                   (draw-rectangle* stream 0 0 min-ws min-hs :ink +transparent-ink+)))))
           (sensitizer (ie-stream cont)
             (ensure-min ie-stream)
             (cond
               ((open-stream-p ie-stream)
                (funcall cont ie-stream))
               ((av-query-ok-p present-p)
                (let ((value (query-current-value present-p))
                      (ptype (query-current-ptype present-p)))
                  (present value ptype :stream stream :view view :sensitive nil)))
               (t
                (let ((string (stream-input-buffer ie-stream)))
                  (with-drawing-options (stream :ink (av-query-ink present-p))
                    (if (emptyp string)
                        (with-text-face (stream :italic)
                          (describe-presentation-type type stream 1))
                        (format stream "~a" string))))))))
    (let ((redisplayed-p nil))
      (updating-output (stream :unique-id :dialog-gadget
                               :cache-value (list type view)
                               :cache-test #'equal)
        (setf redisplayed-p t)
        (let ((contents (cond (default-supplied-p
                               (present-to-string default type :view view))
                              ((stringp default)
                               default))))
          (make-instance 'standard-input-editing-stream
                         :stream stream :open-p nil
                         :initial-contents contents
                         :input-sensitizer #'sensitizer)))
      (unless redisplayed-p
        (when-let ((stream (av-query-prompt present-p)))
          (redisplay-output-record (%stream-editor-record stream) stream))))))

(define-default-presentation-method accept
    (type stream (view textual-dialog-view) &key default query-identifier)
  (if-let ((av-stream *accepting-values-stream*))
    (let* ((object (find-av-query query-identifier av-stream))
           (prompt (av-query-prompt object)))
      (av-focus-stream prompt object nil))
    (accepting-values (stream)
      (accept type :stream stream :view view :default default
                   :query-identifier query-identifier :prompt nil))))

(defmethod invoke-accept-values-command-button
    ((stream accept-values) continuation view prompt
     &key documentation (query-identifier prompt) cache-value cache-test resynchronize)
  (declare (ignore documentation resynchronize cache-value cache-test))
  (updating-output (stream :unique-id query-identifier
                           :id-test #'equal)
    (with-output-as-presentation (stream `(com-query-button ,continuation)
                                         '(command :command-table accept-values))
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

(defun invoke-accepting-values (stream continuation &rest args
                                &key own-window view
                                     x-position y-position width height
                                &allow-other-keys)
  (let* ((frame (apply #'make-application-frame 'accept-values
                       :continuation continuation :stream stream
                       :calling-frame (ignore-errors (pane-frame stream))
                       :left x-position :top y-position
                       :width width :height height
                       args))
         (*accepting-values-stream* frame))
    (if own-window
        (run-frame-top-level frame)
        (let* ((pane-frame (pane-frame stream))
               (old-pretty (frame-pretty-name pane-frame))
               (new-pretty (format nil "~a - Accepting Values" old-pretty)))
          (letf (((frame-command-table pane-frame) (frame-command-table frame))
                 ((frame-pretty-name pane-frame) new-pretty))
            (orf view (stream-default-view stream))
            (setf (stream-default-view frame) view)
            (unwind-protect (accept-values-top-level frame)
              (when-let ((record (av-record frame)))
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


;;; Support for ALIGN-PROMPTS.

(defmethod stream-accept :around ((stream accept-values) ptype &rest args)
  (let* ((query (apply #'ensure-query stream ptype args))
         result)
    (labels ((accept-value ()
               (setf result (multiple-value-list (call-next-method))))
             (accept-state ()
               (with-drawing-options (stream :ink (av-query-ink query))
                 (accept-value)))
             (maybe-table ()
               (if (align-prompts stream)
                   (formatting-row (stream)
                     (accept-state))
                   (accept-state))))
      (maybe-table)
      (apply #'values result))))

(defmethod prompt-for-accept :around ((stream accept-values) ptype view &rest args)
  (declare (ignore args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :right :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod query-for-accept :around ((stream accept-values) query &rest args)
  (declare (ignore query args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :left :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod display-av-queries :around ((frame accept-values) stream view)
  (declare (ignore view))
  (if (align-prompts frame)
      (let (result)
        (formatting-table (frame)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

;;; XXX the specification of PROMPT is funky, we treat it as a button label and
;;; display a dummy prompt instead.
(defmethod invoke-accept-values-command-button :around
    ((frame accept-values) cont view prompt &rest args)
  (declare (ignore cont view prompt args))
  (if (align-prompts frame)
      (formatting-row (frame)
        (formatting-cell (frame :align-x :right)
          (format frame "Execute command: "))
        (formatting-cell (frame)
          (call-next-method)))
      (progn
        (format frame "Execute command: ")
        (call-next-method))))
