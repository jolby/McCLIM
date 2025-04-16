;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2025 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Implementation of the STANDARD-INPUT-EDITING-STREAM based on Edward.
;;;

(in-package "CLIM-INTERNALS")

(defclass standard-input-editing-stream (edward-mixin
                                         standard-input-editing-mixin
                                         standard-encapsulating-stream
                                         input-editing-stream)
  ((rescanning-p :accessor %stream-rescanning-p :initform nil)
   (rescan-queued-p :accessor %stream-rescan-queued-p :initform nil)))

(defmethod initialize-instance :after ((stream standard-input-editing-stream) &key)
  (let* ((buffer (input-editor-buffer stream))
         (line-0 (cluffer:find-line buffer 0))
         (scan-cursor (make-buffer-cursor :lsticky))
         (edit-cursor (make-buffer-cursor :rsticky))
         (fill-cursor (make-buffer-cursor :rsticky))
         (replace-slide (make-buffer-slide)))
    (attach-mark scan-cursor line-0)
    (attach-mark edit-cursor line-0)
    (attach-mark fill-cursor line-0)
    (attach-mark replace-slide scan-cursor)
    (setf (gethash :scan (cursors stream)) scan-cursor
          (gethash :edit (cursors stream)) edit-cursor
          (gethash :fill (cursors stream)) fill-cursor
          (gethash :replace (slides stream)) replace-slide)))


;;; 24.1.1 The Input Editing Stream Protocol

(defmethod stream-input-buffer ((stream standard-input-editing-stream))
  (internal-buffer-string (input-editor-buffer stream)))

(defmethod stream-insertion-pointer ((stream standard-input-editing-stream))
  (cursor-linear-position (find-cursor stream :edit)))

(macrolet
    ((define-cursor-accessor (name key)
       `(progn
          (defmethod ,name ((stream standard-input-editing-stream))
            (cursor-linear-position (find-cursor stream ,key)))
          (defmethod (setf ,name) (val (stream standard-input-editing-stream))
            (find-cursor stream ,key val)))))
  (define-cursor-accessor stream-scan-pointer :scan)
  (define-cursor-accessor stream-insertion-pointer :edit)
  (define-cursor-accessor stream-fill-pointer :fill))

(defmethod stream-rescanning-p ((stream standard-input-editing-stream))
  (%stream-rescanning-p stream))

(defmethod reset-scan-pointer
    ((stream standard-input-editing-stream) &optional (scan-pointer 0))
  (setf (stream-scan-pointer stream) scan-pointer)
  (setf (%stream-rescanning-p stream) t))

(defmethod immediate-rescan ((stream standard-input-editing-stream))
  (signal 'rescan-condition))

(defmethod queue-rescan ((stream standard-input-editing-stream))
  (setf (%stream-rescan-queued-p stream) t))

(defmethod rescan-if-necessary
    ((stream standard-input-editing-stream) &optional inhibit-activation)
  (when (%stream-rescan-queued-p stream)
    (with-accelerator-gestures (nil :override inhibit-activation)
      (setf (%stream-rescan-queued-p stream) nil)
      (immediate-rescan stream))))


(defmethod redraw-input-buffer
    ((stream standard-input-editing-stream) &optional (start-position 0))
  (let ((self stream))
    (nest
     ;; KLUDGE we don't wrap lines because we can't position the cursor against a
     ;; wrapped line yet.
     (with-end-of-line-action (stream :allow))
     (with-end-of-page-action (stream :allow))
     (updating-output (stream :unique-id self :fixed-position t)
       (updating-output (stream :unique-id :editor)
         (replay-input-buffer self start-position))
       (updating-output (stream :unique-id :typeout)
         (replay-typeout self))))))

(defmethod erase-input-buffer
    ((stream standard-input-editing-stream) &optional (start-position 0))
  (declare (ignore start-position))
  (updating-output (stream :unique-id stream :fixed-position t)))

(defun replay-typeout (stream)
  (when-let ((drawer (typeout-drawer stream)))
    (fresh-line stream)
    (surrounding-output-with-border (stream :filled t :ink *default-pointer-documentation-background*)
      (with-drawing-options (stream :ink *default-pointer-documentation-foreground*)
        (funcall drawer stream)))
    (fresh-line stream)))

(defun erase-typeout (self)
  (setf (typeout-drawer self) nil)
  (redraw-input-buffer self))

(defun replay-input-buffer (stream &optional (start-position 0))
  (declare (ignore start-position))
  (let* ((sp (stream-scan-pointer stream))
         (scan (find-cursor stream :scan 0))
         (edit (find-cursor stream :edit))
         (ts (medium-text-style stream))
         ;; KLUDGE when we use full dimensions, then prompt exceeds line size(?)
         (above (- (text-style-ascent ts stream) 2))
         (below (+ (- (text-style-descent ts stream)) 2))
         (stream (encapsulating-stream-stream stream)))
    (labels ((write-item (item)
               (typecase item
                 (character
                  (stream-write-char stream item))
                 (noise-string
                  (surrounding-output-with-border (stream :shape :underline :ink +dark-green+)
                    (apply #'format stream
                           (noise-string-format-string item)
                           (noise-string-format-args item))))
                 ;; We can replay the accept result in two ways:
                 ;; - PRESENT the object anew using saved parameters
                 ;; - Use a cached value (vector or string) that may preserve the source string
                 (accept-result
                  (surrounding-output-with-border (stream :shape :underline :ink +red+)
                    #+ (or)
                    (present (accept-result-object item)
                             (accept-result-type item)
                             :view (accept-result-view item)
                             :for-context-type (accept-result-for-context-type item)
                             :stream stream)
                    (with-output-as-presentation (stream (accept-result-object item)
                                                         (accept-result-type item)
                                                         :single-box t)
                      ;; When the presentation is selected with a pointer, then
                      ;; it is not a result of parsing the buffer. In that case
                      ;; we include it as is.
                      (map nil #'write-item (accept-result-token item)))))
                 (otherwise
                  (stream-write-string stream (present-to-string item))))))
      (tagbody
       :next
         (when (cursor= scan edit)
           ;; FIXME? We draw "before" the line to avoid moving the cursor.
           (with-room-for-graphics (stream)
             (draw-line* stream -1 below -1 above
                         :line-thickness 2
                         :ink (compose-in +red+ (make-opacity .8)))))
         (unless (cluffer:end-of-buffer-p scan)
           (let ((item (smooth-forward-item scan)))
             (write-item item))
           (go :next))))
    (smooth-set-position scan sp)))


(defmethod stream-process-gesture
    ((stream standard-input-editing-stream) gesture type)
  (when (typep gesture 'accept-result)
    (let ((cursor (find-cursor stream :scan)))
      (smooth-erase-item (find-cursor stream :scan))
      (replace-input stream (accept-result-token gesture)
                     :rescan nil
                     :buffer-start cursor)
      (return-from stream-process-gesture t)))
  (handle-input-editor-event stream gesture))

(defmethod stream-read-gesture :around
    ((stream standard-input-editing-stream) &rest args &key peek-p &allow-other-keys)
  (when-let ((gesture (with-accelerator-gestures (nil :override peek-p)
                        (apply #'call-next-method stream :peek-p nil args))))
    (when peek-p
      (stream-unread-gesture stream gesture))
    gesture))

(defmethod stream-read-gesture
    ((stream standard-input-editing-stream) &rest args &key peek-p &allow-other-keys)
  (assert (not peek-p))
  (loop with scan-cursor = (find-cursor stream :scan)
        with edit-cursor = (find-cursor stream :edit)
        do (rescan-if-necessary stream) ;escapes
           (multiple-value-bind (gesture unavailable-reason)
               (if (cluffer:end-of-buffer-p scan-cursor)
                   (progn
                     (setf (%stream-rescanning-p stream) nil)
                     (apply #'call-next-method stream :peek-p nil args))
                   (let ((gesture (smooth-forward-item scan-cursor)))
                     (cond
                       ((noise-string-p gesture)
                        gesture)
                       ;; FIXME An activator can be in the input buffer i.e if
                       ;; the caller used REPLACE-INPUT. What should we do then?
                       ;; For now let's do nothing. -- jd 2025-04-08
                       #+ (or)
                       ((activation-gesture-p gesture)
                        (return-from stream-read-gesture gesture))
                       (t
                        (return-from stream-read-gesture gesture)))))
             (cond
               ((noise-string-p gesture)
                nil)
               ((or (null gesture)
                    (abort-gesture-p gesture))
                (return-from stream-read-gesture (values nil unavailable-reason)))
               ;; Activation gestures are not processed - we don't want for them
               ;; to show in the input editing buffer.
               ((activation-gesture-p gesture)
                (return-from stream-read-gesture gesture))
               ;; Always return gestures declined by the input editor.
               ;; Otherwise gestures that are not input editor commands
               ;; would be lost (like :POSSIBILITIES). -- jd 2025-03-04
               ((not (stream-process-gesture stream gesture (type-of gesture)))
                (unless (typep gesture 'pointer-event) ;for now(?)
                  (return-from stream-read-gesture (values nil unavailable-reason))))
               (t
                (redraw-input-buffer stream))))))

(defmethod stream-unread-gesture ((stream standard-input-editing-stream) gesture)
  (if (stream-rescanning-p stream)
      (smooth-backward-item (find-cursor stream :scan))
      (progn
        ;; INV activation gestures are not processed, but the client may want to
        ;; unread the activation gesture for some other code, that's why we
        ;; unread the gesture into the encapsulated stream and avoid removal of
        ;; some unrelated gestures in the input buffer.
        (when (eql (smooth-last-item (find-cursor stream :scan)) gesture)
          (smooth-erase-item (find-cursor stream :scan))
          (redraw-input-buffer stream))
        (stream-unread-gesture (encapsulating-stream-stream stream) gesture))))

(defmethod stream-discard-gesture ((stream standard-input-editing-stream) gesture)
  (if (stream-rescanning-p stream)
      ;; INV activation gestures are not processed, but the client may want to
      ;; unread the activation gesture for some other code, that's why we
      ;; unread the gesture into the encapsulated stream and avoid removal of
      ;; some unrelated gestures in the input buffer.
      (when (eql (smooth-peek-item (find-cursor stream :scan)) gesture)
        (smooth-delete-item (find-cursor stream :scan))
        (redraw-input-buffer stream))
      (with-accelerator-gestures (nil :override t)
        (stream-read-gesture (encapsulating-stream-stream stream)))))


;;; The input editor may hold objects that are not characters. Most notably it
;;; is possible to insert there noise strings (ignored by stream-read-gesture)
;;; and accept results that may be arbitrary objects with a presentation type.

(defun input-editor-insert (stream object)
  (smooth-insert-item (find-cursor stream :edit) object)
  (redraw-input-buffer stream))

(defclass accept-result ()
  ((object :initarg :object :reader accept-result-object)
   (type :initarg :type :reader accept-result-type)
   (view :initarg :view :reader accept-result-view)
   (for-context-type :initarg :for-context-type :reader accept-result-for-context-type)
   (query-identifier :initarg :query-identifier :reader accept-result-query-identifier)
   ;; Items contain the original slice of the input buffer and may contain noise
   ;; strings, accept results and characters. This is used to unparse a result
   ;; and to reply in the input buffer.
   (items :initarg :items :accessor accept-result-items)
   ;; String is a textual representation of the accept result freshly consed by
   ;; calling PRESENT-TO-STRING.
   (string :initform nil :accessor accept-result-string)
   ;; ACCEPTABLE-P denotes whether PRESENT-TO-STRING was successful to print the
   ;; object with :ACCEPTABLY T.
   (acceptable-p :accessor accept-result-string-acceptable-p)))

(defun accept-result-p (gesture)
  (typep gesture 'accept-result))

;;; This operator should be used when invoking REPLACE-INPUT to unparse results.
;;; In the future we may i.e decide to always recompute the presentation string.
(defun accept-result-token (result)
  (let ((items (accept-result-items result)))
    (if (not (emptyp items))
        items
        (accept-result-string result))))

(defmethod initialize-instance :after ((self accept-result) &key)
  (present-accept-result-to-string self))

(defun try-present-acceptably (object type view)
  (handler-case (values (present-to-string object type :view view :acceptably t) t)
    (error ()
      (values (present-to-string object type :view view :acceptably nil) nil))))

;;; ACCEPT-RESULT should contain both the object and its printed representation
;;; (if applicable), so that when we rescan, we can interpret it differently.
;;; Clicking on the other hand should always lead to the object, if it is
;;; sensitized. Requires further testing with what feels the most intuitive.
;;;
;;; XXX Something like this I guess? -- jd 2025-03-05
(defun present-accept-result-to-string (object)
  (multiple-value-bind (string acceptablep)
      (try-present-acceptably (accept-result-object object)
                              (accept-result-type object)
                              (accept-result-view object))
    (setf (accept-result-string object) string
          (accept-result-string-acceptable-p object) acceptablep)
    (values string acceptablep)))

(defun input-editor-present (object stream &key (type (presentation-type-of object))
                                                (view (stream-default-view stream))
                                                (for-context-type type)
                                                (query-identifier nil))
  (unless (stream-rescanning-p stream)
    (let ((object (make-instance 'accept-result :object object :type type :view view
                                                :for-context-type for-context-type
                                                :query-identifier query-identifier)))
      (input-editor-insert stream object))))

;;; FIXME it would be nice if this could be an arbitrary record.
#+ (or)
(defclass noise-record (standard-sequence-output-record) ())

(defclass noise-string ()
  ((format-string :initarg :format-string :reader noise-string-format-string)
   (format-args :initarg :format-args :reader noise-string-format-args)))

(defun noise-string-p (gesture)
  (typep gesture 'noise-string))

;;; FIXME if we rescan, after reaching the last edited element (IP?) noise
;;; strings should be removed and allow for the code to add them back. Should we
;;; turn off the rescanning-p flag?
(defmethod input-editor-format ((stream standard-input-editing-stream)
                                format-string &rest format-args)
  (unless (stream-rescanning-p stream)
    (let ((object (make-instance 'noise-string :format-string format-string
                                               :format-args format-args)))
      (input-editor-insert stream object))))


;;; 24.4 Reading and Writing of Tokens

(defmethod replace-input ((stream standard-input-editing-stream) new-input
                          &key (start 0)
                               (end (length new-input))
                               (buffer-start (stream-zero-pointer stream))
                               rescan)
  (let* ((scan-cursor (find-cursor stream :scan))
         (replace-slide (find-slide stream :replace buffer-start scan-cursor)))
    (smooth-replace-input replace-slide new-input :start start :end end)
    (if rescan
        (queue-rescan stream)
        (smooth-set-position scan-cursor (rcursor replace-slide)))
    (stream-scan-pointer stream)))

(defmethod presentation-replace-input
    ((stream standard-input-editing-stream) object type view
     &key (buffer-start (stream-zero-pointer stream))
          (rescan nil)
          query-identifier
          (for-context-type type))
  ;; disable presentation-replace-input
  #+ (or)
  (let* ((scan-cursor (find-cursor stream :scan))
         (replace-slide (find-slide stream :replace buffer-start scan-cursor))
         (accept-result (make-instance 'accept-result
                                       :object object :type type :view view
                                       :items (slide-items replace-slide)
                                       :for-context-type for-context-type
                                       :query-identifier query-identifier)))
    (smooth-replace-input replace-slide (vector accept-result))
    (if rescan
        (queue-rescan stream)
        (smooth-set-position scan-cursor (rcursor replace-slide)))
    (stream-scan-pointer stream)))
