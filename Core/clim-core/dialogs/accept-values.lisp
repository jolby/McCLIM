;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;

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
   (accepting-query :accessor accepting-query :initform nil)
   (continuation :reader continuation :initarg :continuation)
   (last-results :accessor last-results :initform nil)
   (generation :accessor generation :initform 0)
   ;; ACCEPTING-VALUES accepts the following initargs:
   ;; (own-window :initarg :own-window)
   ;; (exit-boxes :initarg :exit-boxes)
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
   ;; (resize-frame :initarg :resize-frame)
   (align-prompts
    :initarg :align-prompts
    :reader align-prompts
    :initform nil)
   (label :initarg :label
          :initform nil)
   ;; (scroll-bars :initarg :scroll-bars)
   ;; (x-position :initarg :x-position)
   ;; (y-position :initarg :y-position)
   ;; (width :initarg :width)
   ;; (height :initarg :height)
   ;; (command-table :initarg :command-table)
   ;; (frame-class :initarg :frame-class)
   )
  (:menu-bar nil)
  (:pane (make-pane :application :min-width 480 :min-height 360)))

(defclass accepting-values-query ()
  ((query-identifier :reader query-identifier :initarg :query-identifier)
   (query-ptype :accessor query-ptype :initarg :query-ptype)
   (query-record :accessor query-record :initarg :query-record)
   (query-view :accessor query-view :initarg :query-view)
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
         (needs-redisplay t)
         (av-record (updating-output (stream)
                      (display-accept-values frame stream)
                      (fresh-line stream))))
    (setf (av-record frame) av-record)
    (when-let* ((qid (initially-select-query-identifier frame))
                (query (find-av-query qid frame)))
      (when (modify-initial-query frame)
        (setf (query-replace-p query) nil))
      (com-select-query query))
    (handler-case
        (restart-case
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
                  (setq needs-redisplay nil))
                (when-let ((results (last-results frame)))
                  (return-from accept-values-top-level
                    (apply #'values (last-results frame))))
                (execute-command)))
          (abort ()
            :report "Escape from ACCEPTING-VALUES loop."))
      (abort-gesture (c)
        (declare (ignore c))))))

(defmethod note-frame-enabled :after (fm (frame accept-values))
  (setf (slot-value frame 'stream)
        (frame-standard-output frame)))

(defmethod run-frame-top-level ((frame accept-values) &key &allow-other-keys)
  (accept-values-top-level frame))

(defmethod stream-default-view ((stream accept-values))
  +textual-dialog-view+)

(add-menu-item-to-command-table 'accept-values "Accepting Values"
                                :divider nil
                                :text-style (make-text-style nil :italic :normal)
                                :errorp nil)

(defvar *accepting-values-stream* nil)

;;; Display sections of the accepting values gadget.
(defgeneric display-av-label (frame stream view)
  (:method ((frame accept-values) stream view)
    (when-let ((label (slot-value frame 'label)))
      (format stream "~&~a~%" label))))

(defgeneric display-av-queries (frame stream view)
  (:method ((frame accept-values) stream view)
    (setf (slot-value frame 'stream) stream)
    (setf (fill-pointer (queries frame)) 0)
    (if (last-results frame)
        (setf (last-results frame)
              (multiple-value-list (funcall (continuation frame) frame)))
        (funcall (continuation frame) frame))))

(defmethod display-exit-boxes ((frame accept-values) stream view)
  (let ((ptype '(command :command-table accept-values)))
    (fresh-line stream)
    (with-output-as-presentation (stream '(com-query-return) ptype)
      (format stream "[Return]"))
    (format stream " ")
    (with-output-as-presentation (stream '(com-query-escape) ptype)
      (format stream "[Escape]"))))

(defgeneric display-accept-values (frame stream)
  (:method ((frame accept-values) stream)
    (let ((view (stream-default-view stream)))
      (display-av-label frame stream view)
      (display-av-queries frame stream view)
      (display-exit-boxes frame stream view))))

;;; This function is called instead of ACCEPT-1 in STREAM-ACCEPT.
(defgeneric query-for-accept (stream query &rest args)
  (:method ((stream accept-values) query &rest args)
    (declare (ignore args))
    (let ((real-stream (encapsulating-stream-stream stream)))
      (if (accepting-query stream)
          ;; We estabilishes the same environment in which the query record has
          ;; been created. This is necessary for UPDATING-OUTPUT to work.
          (let* ((record (query-record query))
                 (parent (output-record-parent record))
                 (*current-updating-output* (parent-cache record)))
            (with-stream-draw-record (real-stream parent)
              (funcall-presentation-generic-function
               accept (query-ptype query) real-stream (query-view query)
               :query-identifier (query-identifier query))))
          (accept-present-default (query-ptype query)
                                  real-stream
                                  (query-view query)
                                  (query-current-value query)
                                  (query-current-ptype query)
                                  query
                                  (query-identifier query))))))


(define-accept-values-command (com-change-query)
    ((query-identifier 't)
     (new-value 't))
  (when-let* ((av *accepting-values-stream*)
              (query (find-av-query query-identifier av)))
    (if (presentation-typep new-value (query-ptype query))
        (setf (query-current-ptype query) (query-ptype query)
              (query-current-value query) new-value
              (query-invalid-p query) nil
              (query-changed-p query) t)
        (setf (query-current-ptype query) nil
              (query-current-value query) new-value
              (query-invalid-p query) t
              (query-changed-p query) t))))

(define-accept-values-command (com-edit-query)
    ((query 'accepting-values-query :gesture :edit))
  (when-let* ((av *accepting-values-stream*))
    (letf (((accepting-query av) query))
      (query-for-accept av query))))

(define-accept-values-command (com-edit-selected-query :keystroke :return)
    ()
  (when-let* ((av *accepting-values-stream*)
              (query (selected-query av)))
    (com-edit-query query)))

(define-accept-values-command (com-reset-query)
    ((query 'accepting-values-query :gesture :delete))
  (when-let ((av *accepting-values-stream*))
    (setf (query-current-ptype query) (query-default-ptype query)
          (query-current-value query) (query-default-value query)
          (query-replace-p query) t
          (query-changed-p query) t
          (query-invalid-p query) nil)
    (query-for-accept av query)))

(define-accept-values-command (com-reset-selected-query :keystroke :delete)
    ()
  (when-let* ((av *accepting-values-stream*)
              (query (selected-query av)))
    (com-reset-query query)))

(define-accept-values-command (com-select-query)
    ((arg 'accepting-values-query :gesture :select))
  (when-let ((av *accepting-values-stream*))
    (setf (selected-query av) arg)
    (com-edit-query arg)))

(define-accept-values-command (com-deselect-query)
    ()
  (when-let ((av *accepting-values-stream*))
    (setf (selected-query av) nil)))

(define-presentation-to-command-translator tr-deselect-query
    (blank-area com-deselect-query* accept-values) (object)
  '())

(define-accept-values-command (com-next-query :keystroke (#\n :meta))
    ()
  (when-let ((av *accepting-values-stream*))
    (let* ((selected-query (selected-query av))
           (all-queries (coerce (queries av) 'list))
           (member-query (member selected-query all-queries)))
      (assert (or (null selected-query) member-query))
      (setf (selected-query av)
            (cond ((null selected-query)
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
      (assert (or (null selected-query) member-query))
      (setf (selected-query av)
            (cond ((null selected-query)
                   (first all-queries))
                  ((rest member-query)
                   (second member-query))
                  (t
                   (first all-queries)))))))

(define-accept-values-command (com-query-return) ()
  (when-let ((av *accepting-values-stream*))
    (let ((all-good-p t))
      (domap (query (queries av))
        (let ((ptype (query-ptype query))
              (current-ptype (query-current-ptype query))
              (current-value (query-current-value query)))
          (unless (and current-ptype
                       (presentation-subtypep current-ptype ptype)
                       (presentation-typep current-value ptype))
            (setf (query-invalid-p query) t
                  all-good-p nil))))
      (if all-good-p
          (setf (last-results av) t)
          (accept-values-resynchronize av)))))

(define-accept-values-command (com-query-escape) ()
  (abort))

(define-accept-values-command (com-query-button) ((cont t))
  (funcall cont))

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
                          &allow-other-keys)
  (assert (presentation-subtypep default-type ptype))
  (when (and (null default-type) (presentation-typep default ptype))
    (setf default-type ptype))
  (let ((query (apply #'ensure-query stream ptype args)))
    (let* ((selected (selected-query stream))
           (selectedp (equal selected query))
           (real-stream (encapsulating-stream-stream stream)))
      (with-output-as-presentation
          (real-stream query 'accepting-values-query :single-box t)
        (with-drawing-options (stream :ink (if (query-invalid-p query)
                                               +dark-red+
                                               +foreground-ink+)
                                      :text-face (if selectedp
                                                     :bold
                                                     :roman))
          (apply #'prompt-for-accept stream ptype (query-view query)
                 :display-default nil args)
          (setf (query-record query)
                (apply #'query-for-accept stream query args)))))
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
  (check-type query-identifier (not null))
  ;; This assert is to ensure, that in the body there are no two accept
  ;; invocations with the same QUERY-IDENTIFIER.
  ;; FIXME signal a proper error.
  (assert (not (find-av-query query-identifier stream))
          ()
          "ACCEPT-VALUES :QUERY-IDENTIFIER ~s is not unique." query-identifier)
  (multiple-value-bind (query presentp)
      (ensure-gethash query-identifier (query-from-id stream)
                      (make-instance 'accepting-values-query
                                     :query-ptype ptype
                                     :query-view view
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
      (setf (query-default-ptype query) default-type
            (query-default-value query) default)
      (unless (presentation-subtypep (query-current-ptype query) ptype)
        (setf (query-current-ptype query) default-type
              (query-current-value query) default
              (query-changed-p query) t
              (query-invalid-p query) nil)))
    query))

;;; The parameter present-p is not described in the specification. We use it
;;; internally to pass the query object that contains the current value, the
;;; record etc. Less sophisticated methods may ignore it.
;;;
;;; When user edits the query then we pass its presentation type and value as
;;; the presentation-type and default parameters. This method may be ignorant
;;; whether it is really the "default" value.
(define-default-presentation-method accept-present-default
    (type stream (view textual-dialog-view)
          default default-supplied-p present-p query-identifier)
  (let ((av-stream *accepting-values-stream*))
    (updating-output (stream :unique-id query-identifier
                             :id-test #'equal
                             :cache-test (constantly nil))
      (unless (accepting-query av-stream)
        (if default-supplied-p
            (present default type :stream stream :view view)
            (with-text-face (stream :italic)
              (describe-presentation-type type stream 1)))))))

(define-default-presentation-method accept
    (type stream (view textual-dialog-view) &key query-identifier)
  (let* ((av-stream *accepting-values-stream*)
         (query (find-av-query query-identifier av-stream))
         (cursor (stream-text-cursor stream))
         (record (query-record query)))
    (with-cursor-off (cursor)
      (setf (cursor-position cursor)
            (output-record-position record))
      (redisplay-output-record record stream)
      (handler-case
          (let* ((value (unless (query-replace-p query)
                          (query-current-value query)))
                 (ie-stream (make-instance 'standard-input-editing-stream :stream stream)))
            (multiple-value-bind (value ptype)
                (unwind-protect
                     (accept (query-ptype query) :stream ie-stream :prompt nil
                                                 :default value
                                                 :default-type nil
                                                 :insert-default t)
                  (erase-input-buffer ie-stream)
                  (erase-output-record (%stream-editing-record ie-stream) ie-stream nil))
              (setf (query-current-value query) value
                    (query-current-ptype query) ptype
                    (query-changed-p query) t
                    (query-replace-p query) nil
                    (query-invalid-p query) nil)))
        (error (c)
          (format *debug-io* "error is ~a~%" c)
          (setf (query-invalid-p query) c))))))

(defmethod accept-values-resynchronize ((frame accept-values))
  (incf (generation frame)))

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
    ((&optional stream &rest args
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
                                &key own-window
                                &allow-other-keys)
  (let* ((frame (apply #'make-application-frame 'accept-values
                       :continuation continuation :stream stream args))
         (*accepting-values-stream* frame))
    (if own-window
        (run-frame-top-level frame)
        (let* ((pane-frame (pane-frame stream))
               (old-pretty (frame-pretty-name pane-frame))
               (new-pretty (format nil "~a - Accepting Values" old-pretty)))
          (letf (((frame-command-table pane-frame) 'accept-values)
                 ((frame-pretty-name pane-frame) new-pretty))
            (unwind-protect (accept-values-top-level frame)
              (when-let ((record (av-record frame)))
                (multiple-value-bind (cx cy)
                    (output-record-start-cursor-position record)
                  (erase-output-record record stream nil)
                  (setf (stream-cursor-position stream)
                        (values cx cy))))))))))

(defmacro accepting-values ((&optional (stream t) &rest args)
                            &body body)
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (cont)
      `(flet ((,cont (,stream)
                ;; We intercept calls to ACCEPT and give them form-unique id
                ;; during compilation if the QUERY-IDENTIFIER would be NIL.
                (flet ((%accept-fun (type qid args)
                         (destructuring-bind (&key prompt (query-identifier prompt)
                                              &allow-other-keys)
                             args
                           (if query-identifier
                               (apply #'accept type args)
                               (apply #'accept type :query-identifier qid args)))))
                  (macrolet ((%accept-mac (type args)
                               `(%accept-fun ,type ',(gensym "QID") ,args)))
                    (flet ((accept (type &rest args)
                             (%accept-mac type args)))
                      ,@body)))))
         (invoke-accepting-values ,stream (function ,cont) ,@args)))))


;;; Support for ALIGN-PROMPTS.

(defmethod stream-accept :around ((stream accept-values) ptype &rest args)
  (declare (ignore ptype args))
  (if (align-prompts stream)
      (let (result)
        (formatting-row (stream)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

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
  (if (and (align-prompts stream)
           (not (accepting-query stream)))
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
