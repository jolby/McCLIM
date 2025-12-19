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
                                         standard-encapsulating-stream
                                         input-editing-stream)
  ((display-timestamp :accessor input-editor-display-timestamp :initform -1)
   (rescanning-p :accessor %stream-rescanning-p :initform t)
   (rescan-queued-p :accessor %stream-rescan-queued-p :initform nil)
   (redraw-queued-p :accessor %stream-redraw-queued-p :initform nil)
   (prompt-record :accessor %stream-prompt-record :initform nil)
   (editor-record :accessor %stream-editor-record :initform nil)
   (open-p :accessor stream-open-p :reader open-stream-p :initarg :open-p)
   (typeout-drawer :accessor typeout-drawer :initform nil)
   (editing-cursor :accessor editing-cursor)
   (activator :accessor stream-activator :initform nil)
   ;; Initargs (not explicitly specified(!)).
   (continuation :accessor stream-input-editing-continuation
                 :initarg :continuation)
   (input-sensitizer :accessor stream-input-sensitizer
                     :initarg :input-sensitizer)
   (initial-contents :accessor stream-initial-contents
                     :initarg :initial-contents))
  (:default-initargs :continuation #'identity
                     :input-sensitizer nil
                     :initial-contents nil
                     :open-p t))

(defmethod initialize-instance :after ((stream standard-input-editing-stream)
                                       &key initial-contents)
  (setf (editing-cursor stream)
        (make-instance 'standard-text-cursor
                       :sheet (encapsulating-stream-stream stream)
                       :visibility :off))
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
          (gethash :replace (slides stream)) replace-slide)
    (when initial-contents
      (if (stringp initial-contents)
          (replace-input stream initial-contents)
          (presentation-replace-input stream
                                      (first initial-contents)
                                      (second initial-contents)
                                      (stream-default-view stream)))
      (reset-scan-pointer stream))
    (display-input-editing-stream stream)))

(defmethod close ((stream standard-input-editing-stream) &key abort)
  (declare (ignore abort))
  (unless (stream-open-p stream)
    (return-from close))
  (setf (stream-open-p stream) nil)
  (reset-scan-pointer stream 0)
  (erase-typeout stream)
  (setf (cursor-visibility (editing-cursor stream)) nil)
  ;; Update the stream cursor position.
  (let ((cursor (stream-text-cursor stream)))
    (empty-stream-cursor stream cursor)
    (setf (cursor-position cursor)
          (output-record-end-cursor-position (%stream-prompt-record stream))))
  (setf (%stream-rescanning-p stream) nil)
  (redraw-input-buffer stream))

(defun restart-input-editing (stream)
  (when (open-stream-p stream)
    (reset-scan-pointer stream 0)
    (let ((continuation (stream-input-editing-continuation stream)))
      (unwind-protect
           (invoke-with-input-editing stream continuation nil nil nil)
        (when (stream-activated-p stream)
          (close stream))))))

(defmethod interactive-stream-p ((stream standard-input-editing-stream))
  t)

;;; We invoke the input sensitizer inside UPDATING-OUTPUT to ensure the same
;;; parent when the record is redisplayed after closing. -- jd 2025-10-06
(defun display-input-editing-stream (stream)
  (let ((self stream))
    (setf (%stream-editor-record stream)
          (updating-output (stream :unique-id self)
            (flet ((present (self)
                     (present self 'standard-input-editing-stream
                              :stream stream :single-box t :sensitive nil
                              :allow-sensitive-inferiors t)))
              (if-let ((it (stream-input-sensitizer self)))
                (funcall it self #'present)
                (present self)))))))

(define-presentation-method present ((self standard-input-editing-stream)
                                     (type standard-input-editing-stream)
                                     stream
                                     (view textual-view)
                                     &key acceptably for-context-type)
  (declare (ignore acceptably for-context-type))
  (setf (%stream-prompt-record self)
        (updating-output (stream :unique-id :editor
                                 :cache-test #'eql
                                 :cache-value (cluffer-standard-buffer::current-time
                                               (input-editor-buffer self)))
          (replay-input-buffer self 0)))
  (replay-typeout self)
  (replay-input-cursor self))

(defmethod invoke-with-input-editor-typeout ((self standard-input-editing-stream)
                                             continuation &key erase)
  (if erase
      (setf (typeout-drawer self) continuation)
      (setf (typeout-drawer self)
            (if-let ((old (typeout-drawer self)))
              (lambda (stream)
                (funcall old stream)
                (funcall continuation stream))
              continuation)))
  (redraw-input-buffer self))

(defmethod invoke-with-input-editing :around ((stream standard-input-editing-stream)
                                              continuation
                                              input-sensitizer
                                              initial-contents
                                              class)
  (declare (ignore continuation input-sensitizer initial-contents class))
  (if-let ((old-stream *input-editing-stream*))
    (if (eql old-stream stream)
        (call-next-method)
        (unwind-protect
             (letf (((cursor-visibility (editing-cursor old-stream)) :off)
                    ((cursor-visibility (editing-cursor stream)) :on))
               (redraw-input-buffer old-stream)
               (redraw-input-buffer stream)
               (call-next-method))
          (redraw-input-buffer old-stream)
          (redraw-input-buffer stream)))
    (unwind-protect
         (letf (((cursor-visibility (editing-cursor stream)) :on))
           (call-next-method))
      (redraw-input-buffer stream))))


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
  (let ((scan (find-cursor stream :scan scan-pointer)))
    (loop until (cluffer:end-of-buffer-p scan)
          for item = (smooth-forward-item scan)
          when (noise-record-p item)
            do (cluffer:erase-item scan)))
  (setf (stream-scan-pointer stream) scan-pointer)
  (setf (%stream-rescanning-p stream) t))

(defmethod immediate-rescan ((stream standard-input-editing-stream))
  (signal 'rescan-condition :editing-stream stream))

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
  (declare (ignore start-position))
  (if (stream-rescanning-p stream)
      (return-from redraw-input-buffer
        (setf (%stream-redraw-queued-p stream) t))
      (setf (%stream-redraw-queued-p stream) nil))
  (with-overflow-actions (stream :allow :allow)
    (redisplay-output-record (%stream-editor-record stream) stream))
  (with-bounding-rectangle* (x1 y1 x2 y2 :height h) (editing-cursor stream)
    (scroll-extent* (encapsulating-stream-stream* stream)
                    (make-bounding-rectangle x1 y1 x2 (+ y2 (* 2 h))))))

(defmethod erase-input-buffer
    ((stream standard-input-editing-stream) &optional (start-position 0))
  (declare (ignore start-position))
  (erase-output-record (%stream-editor-record stream) stream nil))

(defun replay-typeout (stream)
  (when-let ((drawer (typeout-drawer stream)))
    (increment-cursor-position (stream-text-cursor stream) 0 10)
    (terpri stream)
    (updating-output (stream :unique-id :typeout)
      ;; We open the record in advance and reset the cursor, so that it does not
      ;; impose a default baseline on us. -- jd 2025-07-16
      (stream-text-output-record stream nil)
      (empty-stream-cursor stream (stream-text-cursor stream))
      (surrounding-output-with-border
          (stream :filled t :ink *default-pointer-documentation-background*)
        (with-drawing-options (stream :ink *default-pointer-documentation-foreground*)
          (funcall drawer stream)))
      (fresh-line stream))))

(defun erase-typeout (stream)
  (setf (typeout-drawer stream) nil)
  (redraw-input-buffer stream))

(defun replay-input-buffer (stream &optional (start-position 0))
  (declare (ignore start-position))
  (let ((self stream)
        (sp (stream-scan-pointer stream))
        (scan (find-cursor stream :scan))
        (ibuf (input-editor-buffer stream))
        (time (input-editor-display-timestamp stream))
        (plan (make-array 0 :adjustable t :fill-pointer 0)))
    ;; We keep track only of modified lines, everything else creates itself by
    ;; means of the incremental redisplay magic.
    (flet ((sync (line)   (declare (ignore line)))
           (skip (n)      (declare (ignore n)))
           (modify (line) (vector-push-extend line plan))
           (create (line) (declare (ignore line))))
      (setf (input-editor-display-timestamp stream)
            (cluffer:update ibuf time #'sync #'skip #'modify #'create)))
    (map-over-lines (lambda (line)
                      (updating-output (stream :unique-id line
                                               :cache-test (constantly t)
                                               :all-new (find line plan))
                        (replay-input-line self line)
                        (unless (cluffer:last-line-p line)
                          (terpri self))))
                    ibuf)
    (smooth-set-position scan sp)))

;;; WITH-ROOM-FOR-GRAPHICS encloses noise and accept results to ensure that they
;;; counted as one element (instead of the string length). Otherwise the editing
;;; stream and the output record indexes do not line up. -- jd 2025-12-11
(defun replay-input-line (stream line)
  (labels ((write-noise-object (item stream)
             (with-room-for-graphics (stream :first-quadrant nil)
               (apply #'format stream
                      (noise-string-format-string item)
                      (noise-string-format-args item))))
           (write-value-object (item stream)
             (with-room-for-graphics (stream :first-quadrant nil)
               (if (accept-result-atomic item)
                   (try-present-acceptably item stream)
                   (do-sequence (item (accept-result-items item))
                     (write-item item stream)))))
           (write-item (item stream)
             (typecase item
               (character (stream-write-char stream item))
               (noise-string (write-noise-object item stream))
               (accept-result (write-value-object item stream))
               (otherwise (stream-write-string stream
                                               (present-to-string item)))))
           (replay-noise-object (item stream)
             (with-text-face (stream :italic)
               (write-noise-object item stream)))
           (replay-value-object (item stream)
             (let ((ink (cond
                          ((accept-result-acceptable-p item)
                           +light-green+)
                          ((accept-result-atomic item)
                           +light-pink+)
                          (t
                           +lemonchiffon+))))
               (surrounding-output-with-border
                   (stream :ink ink :filled t :padding 0)
                 (write-value-object item stream))))
           (replay-item (item stream)
             (typecase item
               (noise-string (replay-noise-object item stream))
               (accept-result (replay-value-object item stream))
               (otherwise (write-item item stream)))))
    (let ((scan (find-cursor stream :scan))
          (inner-stream (encapsulating-stream-stream stream)))
      (smooth-set-position scan line 0)
      (loop until (cluffer:end-of-line-p scan)
            for item = (smooth-forward-item scan)
            do (replay-item item inner-stream)))))

;;; FIXME this works only for lines that have the same metrics as the current
;;; text style. That means - no higher output records nor varying text size.
;;; Keep in mind that there may be multiple lines after wrapping and each could
;;; have possibly a different baseline. -- jd 2025-09-09
(defun replay-input-cursor (stream)
  (multiple-value-bind (x y)
      (position-from-text-index stream
                                (%stream-prompt-record stream)
                                (stream-insertion-pointer stream))
    (let* ((ts (medium-text-style stream))
           (above (text-style-ascent ts stream))
           (below (text-style-descent ts stream))
           (inner-stream (encapsulating-stream-stream stream))
           (editing-cursor (editing-cursor stream)))
      (setf (cursor-position editing-cursor) (values x (+ y above)))
      (setf (cursor-offset editing-cursor) (values 0 above))
      (setf (cursor-extent editing-cursor) (values 0 below))
      (draw-design inner-stream editing-cursor)
      ;; Update the stream cursor to avoid scrolling to the end.
      (update-cursor (stream-text-cursor stream) editing-cursor)
      ;; This shows the current index below the cursor.
      #+ (or)
      (progn
        (draw-circle* stream x (+ y above below 20) 20 :ink +light-yellow+)
        (draw-circle* stream x (+ y above below 20) 20 :filled nil)
        (draw-text* stream (format nil "~s"
                                   (stream-insertion-pointer stream))
                    x (+ y above below 20) :align-x :center :align-y :center
                    :text-size :normal)))))

(defun replay-input-select (stream slide)
  (unless (mark-attached-p slide)
    (updating-output (stream :unique-id slide))
    (return-from replay-input-select))
  (let ((record (%stream-prompt-record stream))
        (start (cursor-linear-position (lcursor slide)))
        (end (cursor-linear-position (rcursor slide))))
    (updating-output (stream :unique-id slide)
      (map-over-text-records
       (lambda (record start end absolute-index)
         (declare (ignore absolute-index))
         (mark-line-feedback stream record start end))
       record :start start :end end))))

;;; STREAM-READ-GESTURE unconditionally unparses the accept result, while cursor
;;; movement will glide over atomic results (unreadable items).
(defun ie-unparse-accept-result-p (item)
  (and (accept-result-p item)
       (not (accept-result-atomic item))))

(defun update-cursor-position (cursor stream event)
  (let ((x (pointer-event-x event))
        (y (pointer-event-y event)))
    (if-let ((record (%stream-prompt-record stream)))
      (smooth-set-position cursor (text-index-from-position stream record x y))
      (smooth-set-position cursor 0)))
  ;; Unparse the accept result.
  (when-let ((item (smooth-item-after-cursor cursor)))
    (when (ie-unparse-accept-result-p item)
      (smooth-delete-item cursor)
      (smooth-insert-line cursor (accept-result-items item))
      (redraw-input-buffer stream)
      (update-cursor-position cursor stream event))))


;;; Specialized methods for the input editor.
(defmethod ie-context-menu ((self standard-input-editing-stream)
                            (buffer cluffer:buffer)
                            event numeric-arg)
  nil)

;;; SIES additionally handles noise records and accept results. The former are
;;; ignored while the latter are unparsed and when we'd move onto them and the
;;; command is repeated.
(defmethod ie-forward-object ((self standard-input-editing-stream)
                              (buffer cluffer:buffer)
                              event numeric-argument)
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-after-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-forward-item cursor)
       (ie-forward-object self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-delete-item cursor)
       (let ((position (cluffer:cursor-position cursor)))
         (smooth-insert-items cursor (accept-result-items item))
         (setf (cluffer:cursor-position cursor) position))
       (ie-forward-object self buffer event numeric-argument))
      (t
       (call-next-method)))))

(defmethod ie-forward-word ((self standard-input-editing-stream)
                            (buffer cluffer:buffer)
                            event numeric-argument)
  (declare (ignore event))
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-after-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-forward-item cursor)
       (ie-forward-word self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-delete-item cursor)
       (let ((position (cluffer:cursor-position cursor)))
         (smooth-insert-items cursor (accept-result-items item))
         (setf (cluffer:cursor-position cursor) position))
       (ie-forward-word self buffer event numeric-argument))
      (t
       (call-next-method)))))

(defmethod ie-backward-object ((self standard-input-editing-stream)
                               (buffer cluffer:buffer)
                               event numeric-argument)
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-before-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-backward-item cursor)
       (ie-backward-object self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-erase-item cursor)
       (smooth-insert-items cursor (accept-result-items item))
       (ie-backward-object self buffer event numeric-argument))
      (t
       (call-next-method)))))

(defmethod ie-backward-word ((self standard-input-editing-stream)
                             (buffer cluffer:buffer)
                             event numeric-argument)
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-before-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-backward-item cursor)
       (ie-backward-word self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-erase-item cursor)
       (smooth-insert-items cursor (accept-result-items item))
       (ie-backward-word self buffer event numeric-argument))
      (t
       (call-next-method)))))

(defmethod ie-delete-object ((self standard-input-editing-stream)
                               (buffer cluffer:buffer)
                               event numeric-argument)
  (declare (ignore event))
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-after-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-forward-item cursor)
       (ie-delete-object self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-delete-item cursor)
       (smooth-insert-items cursor (accept-result-items item))
       (ie-delete-object self buffer event numeric-argument))
      (t
       (call-next-method)))))

(defmethod ie-erase-object ((self standard-input-editing-stream)
                            (buffer cluffer:buffer)
                            event numeric-argument)
  (declare (ignore event))
  (let* ((cursor (edit-cursor self))
         (item (smooth-item-before-cursor cursor)))
    (cond
      ((noise-record-p item)
       (smooth-backward-item cursor)
       (ie-erase-object self buffer event numeric-argument))
      ((ie-unparse-accept-result-p item)
       (smooth-erase-item cursor)
       (smooth-insert-items cursor (accept-result-items item))
       (ie-erase-object self buffer event numeric-argument))
      (t
       (call-next-method)))))

;;; Handling selection
(defmethod ie-select-object ((self standard-input-editing-stream)
                             (buffer cluffer:buffer)
                             (event pointer-event)
                             numeric-argument)
  (declare (ignore numeric-argument))
  (let ((edit-cursor (edit-cursor self)))
    (update-cursor-position edit-cursor self event))
  (let ((slide (find-slide self :select)))
    (remf (mark-properties slide) :active)
    (detach-mark slide)))

(defmethod ie-release-object ((self standard-input-editing-stream)
                              (buffer cluffer:buffer)
                              (event pointer-event)
                              numeric-argument)
  (declare (ignore numeric-argument))
  (let ((slide (find-slide self :select)))
    (remf (mark-properties slide) :active)))

(defmethod ie-select-region ((self standard-input-editing-stream)
                             (buffer cluffer:buffer)
                             (event pointer-event)
                             numeric-argument)
  (declare (ignore numeric-argument))
  (let ((edit-cursor (edit-cursor self)))
    (update-cursor-position edit-cursor self event))
  (let ((slide (find-slide self :select)))
    (unless (and (mark-attached-p slide)
                 (getf (mark-properties slide) :active))
      (move-buffer-slide slide (edit-cursor self))
      (setf (getf (mark-properties slide) :active) t))
    (replay-input-select self slide)))

(defmethod note-input-editor-command-executed :after
    ((self standard-input-editing-stream) last)
  (let ((slide (find-slide self :select)))
    (replay-input-select self slide)))


(defmethod stream-process-gesture
    ((stream standard-input-editing-stream) gesture type)
  (when (and (typep gesture 'pointer-event)
             (not (eql (event-sheet gesture)
                       (encapsulating-stream-stream* stream))))
    (return-from stream-process-gesture nil))
  (handle-input-editor-event stream gesture))

(defmethod stream-read-gesture :around
    ((stream standard-input-editing-stream) &rest args &key peek-p &allow-other-keys)
  (multiple-value-bind (gesture reason)
      (with-accelerator-gestures (nil :override peek-p)
        (apply #'call-next-method stream :peek-p nil args))
    (when (and gesture peek-p)
      (stream-unread-gesture stream gesture))
    (values gesture reason)))

(defmethod stream-unread-gesture ((stream standard-input-editing-stream) gesture)
  (cond
    ((stream-rescanning-p stream)
     (smooth-backward-item (find-cursor stream :scan)))
    ((stream-activator stream)
     (setf (%stream-rescanning-p stream) t)
     gesture)
    (t
     (call-next-method))))

(defmethod stream-discard-gesture ((stream standard-input-editing-stream) gesture)
  (with-accelerator-gestures (nil :override t)
    (stream-read-gesture stream)))

(defmethod stream-read-gesture
    ((stream standard-input-editing-stream) &rest args &key peek-p &allow-other-keys)
  (assert (not peek-p))
  (let ((scan-cursor (find-cursor stream :scan))
        (edit-cursor (find-cursor stream :edit)))
    (flet ((handle-real-gesture ()
             (multiple-value-bind (gesture unavailable-reason)
                 (if (%stream-rescanning-p stream)
                     (progn
                       (setf (%stream-rescanning-p stream) nil)
                       (when (%stream-redraw-queued-p stream)
                         (redraw-input-buffer stream))
                       (if-let ((activator (stream-activator stream)))
                         (with-activation-gestures (activator)
                           (signal 'accelerator-gesture :event activator)
                           (return-from stream-read-gesture activator))
                         (apply #'call-next-method stream :peek-p nil args)))
                     (if (stream-activator stream)
                         (return-from stream-read-gesture (values nil :eof))
                         (apply #'call-next-method stream :peek-p nil args)))
               (cond
                 ((or (null gesture)
                      (abort-gesture-p gesture))
                  (return-from stream-read-gesture (values nil unavailable-reason)))
                 ;; Activation gestures are not processed - we don't want for them
                 ;; to show in the input editing buffer.
                 ((activation-gesture-p gesture)
                  (return-from stream-read-gesture gesture))
                 ((stream-process-gesture stream gesture (type-of gesture))
                  ;; Processing succeeded, so something might have changed.
                  (redraw-input-buffer stream)
                  (immediate-rescan stream)))))
           (handle-scan-gesture ()
             (let ((gesture (smooth-forward-item scan-cursor)))
               (cond
                 ((noise-record-p gesture)
                  ;; Noise records are skipped by IE-*-ITEM.
                  (warn "INVARIANT VIOLATION: unexpected noise record ~s." gesture))
                 ((accept-result-p gesture)
                  ;; Accept results may be picked by STREAM-ACCEPT.
                  (signal 'accelerator-gesture :event gesture)
                  (if (ie-unparse-accept-result-p gesture)
                      (let ((sp (1- (stream-scan-pointer stream))))
                        (input-editor-unparse gesture stream
                                              :rescan t
                                              :buffer-start sp))
                      (let ((obj (accept-result-object gesture)))
                        (simple-parse-error "Unparsable accept result ~a." obj))))
                 ((accelerator-gesture-p gesture)
                  (smooth-backward-item scan-cursor)
                  (signal 'accelerator-gesture :event gesture)
                  (smooth-forward-item scan-cursor)
                  (return-from stream-read-gesture gesture))
                 (t
                  (return-from stream-read-gesture gesture))))))
      (loop (rescan-if-necessary stream) ;escapes
            (if (cursor<= edit-cursor scan-cursor)
                (handle-real-gesture)
                (handle-scan-gesture))))))

(defun scan-next-item (stream)
  (let ((scan (find-cursor stream :scan))
        (edit (find-cursor stream :edit)))
    (if (cursor<= edit scan)
        nil
        (smooth-forward-item scan))))

(defun scan-peek-item (stream)
  (let ((scan (find-cursor stream :scan))
        (edit (find-cursor stream :edit)))
    (if (cursor<= edit scan)
        nil
        (prog1 (smooth-forward-item scan)
          (smooth-backward-item scan)))))

(defmethod stream-accept ((stream standard-input-editing-stream) type
                          &rest args
                          &key (view (stream-default-view stream))
                          &allow-other-keys)
  (apply #'prompt-for-accept stream type view args)
  (flet ((yoooooo (condition)
           (let ((next-gesture (scan-peek-item stream))
                 (gesture (accelerator-gesture-event condition)))
             (when (and (accept-result-p gesture)
                        (presentation-subtypep (accept-result-type gesture) type)
                        (= (stream-zero-pointer stream)
                           (1- (stream-scan-pointer stream)))
                        (or (delimiter-gesture-p next-gesture)
                            (activation-gesture-p next-gesture)
                            (null next-gesture)))
               (return-from stream-accept
                 (values (accept-result-object gesture)
                         (accept-result-type gesture)))))))
    (handler-bind ((accelerator-gesture #'yoooooo))
      (apply #'accept-1 stream type args))))


;;; The input editor may hold objects that are not characters. Most notably it
;;; is possible to insert there noise strings (ignored by stream-read-gesture)
;;; and accept results that may be arbitrary objects with a presentation type.

(defun input-editor-insert (stream object)
  (let ((cursor (find-cursor stream :scan)))
    (smooth-insert-item cursor object)
    (smooth-forward-item cursor))
  (redraw-input-buffer stream))

(defclass accept-result ()
  ((object :initarg :object :reader accept-result-object)
   (type :initarg :type :reader accept-result-type)
   (view :initarg :view :reader accept-result-view)
   (items :initarg :items :reader accept-result-items)
   (string :initarg :string :reader accept-result-string)
   (atomic :initarg :atomic :reader accept-result-atomic)
   (acceptable-p :initarg :acceptable-p :reader accept-result-acceptable-p)
   (for-context-type :initarg :for-context-type :reader accept-result-for-context-type)
   (query-identifier :initarg :query-identifier :reader accept-result-query-identifier)))

(defun accept-result-p (gesture)
  (typep gesture 'accept-result))

;;; FIXME we may want to use ACCEPT-RESULT-ITEMS here to return the same items
;;; that were in the buffer when PRESENTATION-REPLACE-INPUT was called. This
;;; needs more consideration, especially when clicked item replaces old items.
;;; -- jd 2025-12-03
(defun input-editor-unparse (object stream &rest args &key rescan buffer-start)
  (declare (ignore rescan buffer-start))
  (apply #'replace-input stream (accept-result-items object) args))

;;; CAUTION accept results are not removed on rescan, so if the new element is
;;; presented as a reasult of a particular character read, the continuation may
;;; insert a new accept result after each rescan.
(defun input-editor-present (object stream &key (type (presentation-type-of object))
                                                (view (stream-default-view stream))
                                                (for-context-type type)
                                                (query-identifier nil))
  (let ((object (make-instance 'accept-result :object object :type type :view view
                                              :for-context-type for-context-type
                                              :query-identifier query-identifier)))
    (input-editor-insert stream object)))

(defun try-present-acceptably (item stream)
  (flet ((try-present (acceptably)
           (values (present (accept-result-object item)
                            (accept-result-type item)
                            :view (accept-result-view item)
                            :for-context-type (accept-result-for-context-type item)
                            :stream stream
                            :sensitive nil
                            :acceptably acceptably)
                   acceptably)))
    (let ((stream-cursor (stream-text-cursor stream))
          (revert-cursor (make-instance 'standard-text-cursor)))
      (update-cursor revert-cursor stream-cursor)
      (handler-case (try-present t)
        (error ()
          ;; We need to revert cursor to its initial position if PRESENT fails.
          (update-cursor stream-cursor revert-cursor)
          (try-present nil))))))

(defun try-present-acceptably-to-string (object type view)
  (flet ((try-present (acceptably)
           (values (present-to-string object type :view view :acceptably acceptably)
                   acceptably)))
    (handler-case (try-present t)
      (error ()
        (try-present nil)))))

(defun %present-for-replace-input
    (object type view items atomic query-identifier for-context-type)
  (multiple-value-bind (string acceptable-p)
      (try-present-acceptably-to-string object type view)
    (vector (make-instance 'accept-result
                           :object object :type type :view view
                           :items items
                           :string string
                           :atomic atomic
                           :acceptable-p acceptable-p
                           :for-context-type for-context-type
                           :query-identifier query-identifier))))

;;; FIXME it would be nice if this could be an arbitrary record.
#+ (or)
(defclass noise-record (standard-sequence-output-record) ())

(defclass noise-string ()
  ((format-string :initarg :format-string :reader noise-string-format-string)
   (format-args :initarg :format-args :reader noise-string-format-args)))

(defun noise-record-p (gesture)
  (typep gesture 'noise-string))

(defmethod input-editor-format ((stream standard-input-editing-stream)
                                format-string &rest format-args)
  (let ((object (make-instance 'noise-string :format-string format-string
                                             :format-args format-args)))
    (input-editor-insert stream object)))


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
    (redraw-input-buffer stream)
    (stream-scan-pointer stream)))

(defmethod presentation-replace-input
    ((stream standard-input-editing-stream) object type view
     &key (buffer-start (stream-zero-pointer stream))
          (atomic nil)
          (rescan nil)
          query-identifier
          (for-context-type type))
  (let* ((scan-cursor (find-cursor stream :scan))
         (replace-slide (find-slide stream :replace buffer-start scan-cursor))
         (old-items (slide-items replace-slide))
         (accept-result (%present-for-replace-input object type view
                                                    old-items atomic
                                                    query-identifier
                                                    for-context-type)))
    (smooth-replace-input replace-slide accept-result)
    (smooth-set-position scan-cursor (rcursor replace-slide))
    (if rescan
        (queue-rescan stream)
        (redraw-input-buffer stream))
    (stream-scan-pointer stream)))

;;; This function is used to insert accept that is not a result of parsing -
;;; most notably after clicking presentation or filling it for "empty input".
;;; It first replaces input with its string representation, and then replaces
;;; that text with an accept-result. This is to ensure that when unparsed we
;;; will get the string representation of the item instead of unrelated text.
;;;
;;; UX improvement opportunity: we can unparse unreadable elements into keys to
;;; a hash table that is local to the input editing context, so that they can be
;;; reparsed even when unreadable.
;;;
;;; -- jd 2025-12-05
(defun presentation-replace-input*
    (stream object type view
     &rest args
     &key (buffer-start (stream-zero-pointer stream))
          (rescan nil)
          query-identifier
          (for-context-type type))
  (declare (ignore rescan query-identifier for-context-type))
  (multiple-value-bind (string acceptably-p)
      (try-present-acceptably-to-string object type view)
    (replace-input stream string :rescan nil :buffer-start buffer-start)
    (apply #'presentation-replace-input stream object type view
           :atomic (not acceptably-p) args)))
