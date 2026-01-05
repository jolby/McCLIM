;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; In this file we define a common behavior for both ACCEPT-VALUES frame and
;;; encapsulating stream and for ACCEPT-VALUES-PANE stream.
;;; 

(in-package "CLIM-INTERNALS")

(defclass accept-values-mixin ()
  ((query-from-id :accessor query-from-id :initform (make-hash-table :test #'equal))
   ;; This is an ordered sequence used by next/prev commands.
   (queries :accessor queries :initform (make-array 0 :adjustable t :fill-pointer t))
   (selected-query :accessor selected-query :initform nil)
   (continuation :accessor av-displayer :reader continuation :initarg :continuation)
   (last-results :accessor last-results :initform nil)
   (generation :accessor generation :initform 0)
   ;; Top-level record
   (av-record :accessor av-record :initform nil)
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
  (:default-initargs :exit-boxes '((:exit "Submit this form" :label "Done")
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
   (changedp :accessor query-changed-p :initform nil))
  (:default-initargs
   :query-identifier    (alexandria:required-argument :query-identifier)
   :query-ptype         (alexandria:required-argument :query-ptype)
   :query-record        nil
   :query-default-value (alexandria:required-argument :query-default-value)
   :query-default-ptype (alexandria:required-argument :query-default-ptype)
   :query-current-value (alexandria:required-argument :query-current-value)
   :query-current-ptype (alexandria:required-argument :query-current-ptype)))

(defun accept-values-redisplay-dialog (stream)
  ;; This calls the continuation to update fields. Side effects follow. Old
  ;; queries and their values are reused.
  (xxx ("refreshing stream ~s~%" stream))
  (redisplay-output-record (av-record stream) stream))

(defun accept-values-redisplay-queries (stream &rest queries)
  (loop for query in queries when query do
    (xxx ("resynchronizing query ~s~%" (query-identifier query)))
    (redisplay-output-record (query-record query) stream)))

(defmethod accept-values-resynchronize ((av accept-values-mixin))
  (xxx ("resynchronizing stream ~s~%" av))
  (accept-values-redisplay-dialog av)
  ;; This call advances the command loop, effectively it may delete and recreate
  ;; queries anew for certain display-time values.
  (execute-frame-command *application-frame* `(com-null-command)))

(defun accept-values-resynchronize-queries (stream &rest queries)
  (if (resynchronize-every-pass stream)
      (accept-values-resynchronize stream)
      (apply #'accept-values-redisplay-queries stream queries)))

(defun accept-values-reset-queries (av)
  (xxx ("resetting stream ~s~%" av))
  (clrhash (query-from-id av))
  (setf (fill-pointer (queries av)) 0))

(defun find-av-query (query-identifier stream)
  (find query-identifier (queries stream) :key #'query-identifier :test #'equal))

;;; This function is called instead of ACCEPT-1 in STREAM-ACCEPT.
(defgeneric query-for-accept (stream query &rest args)
  (:method ((stream accept-values-mixin) query &rest args)
    (declare (ignore args))
    (let ((real-stream (encapsulating-stream-stream* stream))
          (query-identifier (query-identifier query))
          (ptype (query-ptype query))
          (view (query-view query))
          (value (query-current-value query)))
      (accept-present-default ptype real-stream view value
                              (query-current-ptype query)
                              query query-identifier))))

;;; This method is used to intercept calls to ACCEPT create when necessary the
;;; intermediate query object. The object maintains the state and the output
;;; record of the accept form across the accepting values loop iterations.
;;; 
;;; Creating a query also adds an updating output record that initially displays
;;; ACCEPT-PRESENT-DEFAULT. We can't call eagerly ACCEPT to avoid blocking the
;;; execution of the continuation. Only after we redisplay the selected record
;;; to call ACCEPT.
(defmethod stream-accept ((stream accept-values-mixin) ptype &rest args
                          &key default default-type
                               view prompt (query-identifier prompt)
                          &allow-other-keys)
  (assert (presentation-subtypep default-type ptype))
  (when (and (null default-type) (presentation-typep default ptype))
    (setf default-type ptype))
  (let* ((real-stream (encapsulating-stream-stream* stream))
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
      (with-drawing-options (real-stream :ink (av-query-ink query))
        (with-output-as-presentation
            (real-stream query 'accepting-values-query :single-box t)
          (apply #'prompt-for-accept stream ptype (query-view query)
                 :display-default nil args)
          (apply #'query-for-accept stream query args))))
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
  (check-type stream accept-values-mixin)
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

(defun av-update-query (query value ptype)
  (setf (query-current-ptype query) ptype
        (query-current-value query) value
        (query-replace-p query) nil
        (query-invalid-p query) (null ptype)
        (query-changed-p query) t)
  (accept-values-resynchronize-queries (query-stream query) query))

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

(defun av-reset-query (query)
  (av-update-query query
                   (query-default-value query)
                   (query-default-ptype query))
  (setf (query-replace-p query) t)
  (setf (query-invalid-p query) nil)
  (when-let ((prompt (av-query-prompt query)))
    (av-reset-stream prompt query)))

(defun av-select-query (stream old new)
  (setf (selected-query stream) new)
  (accept-values-redisplay-queries stream old new))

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
                    (av-apply-stream ,stream ,query)
                    (close ,stream))
                  (setf ,stream ,nstream ,query ,nquery ,event ,nevent))))
         (av-apply-stream ,stream ,query)
         (close stream)))))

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



;;; Support for ALIGN-PROMPTS.

(defmethod stream-accept :around ((stream accept-values-mixin) ptype &rest args)
  (apply #'ensure-query stream ptype args)
  (let (result)
    (labels ((accept-value ()
               (setf result (multiple-value-list (call-next-method))))
             (maybe-table ()
               (if (align-prompts stream)
                   (formatting-row (stream)
                     (accept-value))
                   (accept-value))))
      (maybe-table)
      (apply #'values result))))

(defmethod prompt-for-accept :around ((stream accept-values-mixin) ptype view &rest args)
  (declare (ignore args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :right :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod query-for-accept :around ((stream accept-values-mixin) query &rest args)
  (declare (ignore query args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :left :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod display-av-queries :around (frame stream view)
  (declare (ignore view))
  (if (align-prompts stream)
      (let (result)
        (formatting-table (stream)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

;;; XXX the specification of PROMPT is funky, we treat it as a button label and
;;; display a dummy prompt instead.
(defmethod invoke-accept-values-command-button :around
    ((stream accept-values-mixin) cont view prompt &rest args)
  (declare (ignore cont view prompt args))
  (if (align-prompts stream)
      (formatting-row (stream)
        (formatting-cell (stream :align-x :right)
          (format stream "Execute command: "))
        (formatting-cell (stream)
          (call-next-method)))
      (progn
        (format stream "Execute command: ")
        (call-next-method))))
