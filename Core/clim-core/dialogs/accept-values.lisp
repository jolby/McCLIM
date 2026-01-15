;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2026 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; CLIM II specifies a macro ACCEPTING-VALUES and a frame class ACCEPT-VALUE.
;;; Moreover older CLIM implementations provide a reusable dialog pane of the
;;; same name. McCLIM implements all three.
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Accept values creates a dialog with a set of queries constructed from
;;; intercepted calls to ACCEPT. QUERY-IDENTIFIER is an unique name for each
;;; query. Queries have a presentation type, a value and an internal state, for
;;; example a flag denoting whether it is focused or whether its value is valid.
;;;
;;; The dialog operates in a loop where user modifies queries until they are all
;;; valid and the user exits the dialog. The captured continuation may have side
;;; effects that modify the model, so the global state may change before exit.
;;; Queries may also depend on each other, so it is possible to resynchronzie
;;; the dialog after each value change.
;;; 
;;; To avoid advancing of the command loop and redisplay of unrelated panes,
;;; user interactions with the dialog are implemented by means of presentation
;;; actions (and not commands). Depending on a flag RESYNCHRONIZE-EVERY-PASS,
;;; changing the query state either redisplays only this query, or it redisplays
;;; the whole dialog and advances the command loop.
;;; 
;;; ACCEPT-VALUES-PANE accepts all common values of :DISPLAY-TIME. When the
;;; stream is redisplayed, then all queries are reset. When only the dialog is
;;; redisplayed, then the state of queries (like values) depends on the previous
;;; iteration.
;;;
;;; To enable a fine-grained control over what is redisplayed we adopt a three
;;; level cache: [TOP-RECORD 1-* QUERY-RECORD 1-1 DIALOG-RECORD]. Query record
;;; encapsulates both the prompt and the dialog, while dialog record contains
;;; the interaction dialog (text field, option pane etc).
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
;;; that the list has the following shape:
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
    :initarg :default-view :initarg :view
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

;;; Redisplays all queries incrementally (keeping current values).
(defun accept-values-redisplay-dialog (stream)
  (let* ((av-record (av-record stream))
         (av-old-br (copy-bounding-rectangle av-record)))
    (redisplay-output-record (av-record stream) stream)
    (dispatch-repaint (encapsulating-stream-stream* stream)
                      (region-union av-old-br av-record))))

;;; Redisplays requested queries incrementally.
(defun accept-values-redisplay-queries (stream &rest queries)
  (let* ((av-record (av-record stream))
         (av-old-br (copy-bounding-rectangle av-record)))
    (dolist (query queries)
      (when query
        (redisplay-output-record (query-record query) stream)))
    (dispatch-repaint (encapsulating-stream-stream* stream)
                      (region-union av-old-br av-record))))

;;; Redisplays all queries from scratch and then updates the frame. Depending on
;;; values of :DISPLAY-TIME it may redisplay this and other streams.
(defmethod accept-values-resynchronize ((av accept-values-mixin))
  (accept-values-redisplay-dialog av)
  ;; This call advances the command loop, effectively it may delete and recreate
  ;; queries anew for certain display-time values.
  (execute-frame-command *application-frame* `(com-null-command)))

(defun accept-values-resynchronize-queries (stream &rest queries)
  (if (resynchronize-every-pass stream)
      (accept-values-resynchronize stream)
      (apply #'accept-values-redisplay-queries stream queries)))

(defun accept-values-reset-queries (av)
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

(defvar *accepting-values-stream* nil)

(defgeneric av-stream (frame)
  (:method (frame)
   (or *accepting-values-stream*
       (let ((sheet (port-keyboard-input-focus (port frame))))
         (if (typep sheet 'accept-values-mixin)
             sheet
             (find-pane-of-type (frame-top-level-sheet frame)
                                'accept-values-mixin))))))


;;; Displayers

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
              (formatting-item-list (av-stream :n-columns 1)
                (formatting-cell (av-stream)
                  (display-av-label frame av-stream view))
                (formatting-cell (av-stream)
                  (display-av-queries frame av-stream view))
                (formatting-cell (av-stream)
                 (display-exit-boxes frame av-stream view)))
              (fresh-line av-stream))))))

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


;;; Presentation types and translators

(define-command-table accept-values-pane)

(define-command (com-query-execute :command-table accept-values-pane) ((cont t))
  (funcall cont))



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



;;; Streams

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


;;; Frames

(define-application-frame accept-values ()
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
                  (make-clim-stream-pane
                   :type 'accept-values-pane
                   :continuation continuation
                   :align-prompts align-prompts
                   :scroll-bars scroll-bars
                   :label label
                   :default-view view
                   :width 480 :height 360
                   :display-function `(accept-values-pane-displayer
                                       :displayer ,continuation)))))))

(defmethod frame-standard-output ((frame accept-values))
  (find-pane-of-type (frame-panes frame) 'accept-values-pane))

(defmethod frame-standard-input ((frame accept-values))
  (find-pane-of-type (frame-panes frame) 'accept-values-pane))

(defmethod note-frame-enabled :after (fm (frame accept-values))
  (setf (av-stream frame)
        (get-frame-pane frame 'av)))

(defmethod default-frame-top-level ((frame accept-values) &rest args)
  (declare (ignore args))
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
          (return-from default-frame-top-level
            (apply #'values (last-results av-stream))))
        (execute-command)))))



;;; ACCEPTING VALUES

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
                  (if view
                      (ensure-dialog-view view)
                      (ensure-dialog-view (stream-default-view stream))))
            (unwind-protect (default-frame-top-level frame)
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
