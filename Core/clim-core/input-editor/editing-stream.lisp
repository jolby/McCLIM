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


;;; Non-standard operators (when possible get rid of these). -- jd 2025-01-22
;(defmethod input-editing-stream-output-record ((stream standard-input-editing-stream)))


;;; 24.1.1 The Input Editing Stream Protocol

(defmethod stream-input-buffer ((stream standard-input-editing-stream))
  (internal-buffer-string (input-editor-buffer stream)))

(defmethod stream-insertion-pointer ((stream standard-input-editing-stream))
  (cursor-linear-position (find-cursor stream :edit)))

(defmethod (setf stream-insertion-pointer)
    (pointer (stream standard-input-editing-stream))
  (find-cursor stream :edit pointer))

(defmethod stream-scan-pointer ((stream standard-input-editing-stream))
  (cursor-linear-position (find-cursor stream :scan)))

(defmethod (setf stream-scan-pointer) (pointer (stream standard-input-editing-stream))
  (find-cursor stream :scan pointer))

(defmethod stream-fill-pointer ((stream standard-input-editing-stream))
  (cursor-linear-position (find-cursor stream :fill)))

(defmethod stream-rescanning-p ((stream standard-input-editing-stream))
  (%stream-rescanning-p stream))

(defmethod reset-scan-pointer
    ((stream standard-input-editing-stream) &optional (scan-pointer 0))
  (find-cursor stream :scan scan-pointer)
  (setf (%stream-rescanning-p stream) t))

(defmethod immediate-rescan ((stream standard-input-editing-stream))
  (signal 'rescan-condition))

(defmethod queue-rescan ((stream standard-input-editing-stream))
  (setf (%stream-rescan-queued-p stream) t))

(defmethod rescan-if-necessary
    ((stream standard-input-editing-stream) &optional inhibit-activation)
  (when (%stream-rescan-queued-p stream)
    (with-activation-gestures (nil :override inhibit-activation)
      (setf (%stream-rescan-queued-p stream) nil)
      (immediate-rescan stream))))

(defmethod erase-input-buffer
    ((stream standard-input-editing-stream) &optional (start-position 0))
  (declare (ignore start-position))
  (updating-output (stream :unique-id stream :fixed-position t)))

(defmethod redraw-input-buffer
    ((stream standard-input-editing-stream) &optional (start-position 0))
  (declare (ignore start-position))
  (let* ((buffer (input-editor-buffer stream))
         (string (internal-buffer-string buffer))
         (insert (stream-insertion-pointer stream)))
    ;; KLUDGE we don't wrap lines because we can't position the cursor against a
    ;; wrapped line yet.
    (with-end-of-line-action (stream :allow)
      ;; FIXME what about removing the record?
      (updating-output (stream :unique-id stream :fixed-position t)
        (surrounding-output-with-border (stream :filled t
                                                :ink +light-pink+
                                                :outline-ink +black+)
          (write-string string stream :start 0 :end insert)
          (let* ((x0 (nth-value 4 (text-metrics stream string :end insert)))
                 (y1 (nth-value 1 (stream-cursor-position stream)))
                 (y2 (+ y1 (text-style-height (medium-text-style stream) stream))))
            (draw-line* stream x0 y1 x0 y2 :line-thickness 2))
          (write-string string stream :start insert))))))

(defmethod stream-process-gesture
    ((stream standard-input-editing-stream) gesture type)
  (cond
    ((activation-gesture-p gesture)
     (signal 'accelerator-gesture :event gesture))
    ((noise-gesture-p gesture)
     nil)
    ((handle-input-editor-event stream gesture))))

(defmethod stream-read-gesture
    ((stream standard-input-editing-stream) &rest args &key peek-p &allow-other-keys)
  (loop with scan-cursor = (find-cursor stream :scan)
        with edit-cursor = (find-cursor stream :edit)
        do (rescan-if-necessary stream) ;escapes
           (multiple-value-bind (gesture gesture-type)
               (if (cluffer:end-of-buffer-p scan-cursor)
                   (progn
                     (setf (%stream-rescanning-p stream) nil)
                     (apply #'call-next-method stream :peek-p nil args))
                   (return-from stream-read-gesture
                     (if peek-p
                         (smooth-peek-item scan-cursor)
                         (smooth-forward-item scan-cursor))))
             (when (null gesture)
               (return-from stream-read-gesture (values gesture gesture-type)))
             (stream-process-gesture stream gesture t))))

(defmethod stream-read-gesture :around
    ((stream standard-input-editing-stream) &rest args)
  (multiple-value-bind (ges typ) (call-next-method)
    (values ges typ)))

(defmethod stream-process-gesture :after
    ((stream standard-input-editing-stream) gesture type)
  (declare (ignore gesture type))
  (redraw-input-buffer stream))

(defmethod stream-unread-gesture
    ((stream standard-input-editing-stream) gesture)
  (smooth-backward-item (find-cursor stream :scan)))


;;; 24.4 Reading and Writing of Tokens

(defmethod replace-input ((stream standard-input-editing-stream) new-input
                          &key (start 0) (end (length new-input))
                            buffer-start rescan)
  (let* ((scan-cursor (find-cursor stream :scan))
         (replace-slide (find-slide stream :replace)))
    (move-buffer-slide replace-slide buffer-start scan-cursor)
    (smooth-replace-input replace-slide new-input :start start :end end)
    (if rescan
        (queue-rescan stream)
        (smooth-set-position scan-cursor (rcursor replace-slide)))
    (stream-scan-pointer stream)))
