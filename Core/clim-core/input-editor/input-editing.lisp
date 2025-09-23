;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2001 by Tim Moore (moore@bricoworks.com)
;;;  (c) copyright 2006-2008 by Troels Henriksen (athas@sigkill.dk)
;;;  (c) copyright 2022-2025 by Daniel Kochmański (daniel@turtleware.eu)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Implementation of the input editing protocol.
;;;

(in-package "CLIM-INTERNALS")

(defclass standard-input-editing-mixin ()
  ((typeout-drawer :accessor typeout-drawer :initform nil)
   (editing-cursor :accessor editing-cursor)
   (activator :accessor stream-activator :initform nil)
   (delimiter :accessor stream-delimiter :initform nil)))

(defmethod initialize-instance :after ((self standard-input-editing-mixin) &key)
  (setf (editing-cursor self)
        (make-instance 'standard-text-cursor
                       :sheet (encapsulating-stream-stream self))))

(defun stream-activated-p (editing-stream &optional (delimited-too t))
  (or (and delimited-too (stream-delimiter editing-stream))
      (stream-activator editing-stream)))

(defmethod interactive-stream-p ((stream standard-input-editing-mixin))
  t)

(defmethod close :after ((stream standard-input-editing-mixin) &key abort)
  (declare (ignore abort))
  (erase-typeout stream)
  (setf (cursor-visibility (editing-cursor stream)) nil)
  (redraw-input-buffer stream))

(defvar *rescan-loop-start-position* 0)
(defmethod stream-zero-pointer ((self input-editing-stream))
  *rescan-loop-start-position*)

#+ (or)
(defmethod (setf stream-zero-pointer) (new-value (self input-editing-stream))
  (assert (and (<= new-value (stream-scan-pointer self))
               (<= new-value (stream-insertion-pointer self))
               (<= new-value (stream-fill-pointer self))))
  (setf *rescan-loop-start-position* new-value))


(defmethod stream-fill-pointer ((self input-editing-stream))
  (fill-pointer (stream-input-buffer self)))

(defmethod (setf stream-fill-pointer) (value (self input-editing-stream))
  (setf (fill-pointer (stream-input-buffer self)) value))

(defmacro with-input-editor-typeout ((&optional (stream t) &rest args
                                      &key erase)
                                     &body body)
  (declare (ignore erase)
           #+sbcl (sb-ext:muffle-conditions sb-kernel:&optional-and-&key-in-lambda-list))
  (check-type stream symbol)
  (with-stream-designator (stream '*standard-input*)
    `(invoke-with-input-editor-typeout
      ,stream #'(lambda (,stream) ,@body) ,@args)))

(defmethod invoke-with-input-editor-typeout ((self standard-input-editing-mixin)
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

(defmacro with-input-editing ((&optional (stream t)
                               &rest args
                               &key input-sensitizer (initial-contents "")
                                 (class ''standard-input-editing-stream))
                              &body body)
  #+sbcl (declare (sb-ext:muffle-conditions sb-kernel:&optional-and-&key-in-lambda-list))
  (with-stream-designator (stream '*standard-input*)
    (with-keywords-removed (args (:input-sensitizer :initial-contents :class))
      (let ((cont (gensym "CONT")))
        `(block with-input-editing
           (flet ((,cont (,stream) ,@body))
             (invoke-with-input-editing ,stream (function ,cont)
                                        ,input-sensitizer ,initial-contents
                                        ,class
                                        ,@args)))))))

;;; When the continuation finishes before the whole buffer is scanned, or when
;;; we encounter the parser error, we want to process the next real gesture to
;;; avoid a situation where the the rescan enters a busy loop without reaching
;;; the end of a buffer. That's alsy why STREAM-INPUT-WAIT is not sufficient.
;;;
;;;  -- jd 2025-04-18
(defun stream-read-next-real-gesture (editing-stream)
  (setf (stream-scan-pointer editing-stream)
        (stream-fill-pointer editing-stream))
  (stream-read-gesture editing-stream))

;;; Ensure progress to avoid a busy loop. If the input buffer is modified, then
;;; the rescan will be signaled. Otherwise we wait until the stream is activated
;;; and fix the scan pointer to the position immedietely after the continuation
;;; returned. It is necessary to not confused the caller in recursive edit.
(defun stream-read-until-activated-p (editing-stream &optional (delimited-too t))
  (letf (((stream-scan-pointer editing-stream)
          (stream-fill-pointer editing-stream)))
    (loop until (stream-activated-p editing-stream delimited-too)
          do (stream-read-gesture editing-stream))))

(defun input-editing-rescan-loop (editing-stream continuation initial-contents)
  (let* ((sp (stream-scan-pointer editing-stream))
         (*rescan-loop-start-position* sp))
    (unless (stream-rescanning-p editing-stream)
      (let ((sp (stream-scan-pointer editing-stream)))
        (if (stringp initial-contents)
            (replace-input editing-stream initial-contents :buffer-start sp)
            (presentation-replace-input editing-stream
                                        (first initial-contents)
                                        (second initial-contents)
                                        (stream-default-view editing-stream)
                                        :buffer-start sp)))
      (redraw-input-buffer editing-stream))
    (loop
      (block rescan
        (labels
            ((handle-rescan-condition (c)
               (unless (eql editing-stream (editing-stream c))
                 (signal c)
                 (return-from handle-rescan-condition))
               (when (<= (stream-insertion-pointer editing-stream) sp)
                 (signal c))
               (reset-scan-pointer editing-stream sp)
               (return-from rescan nil))
             (handle-abort-gesture (c)
               ;; Ensure that the outermost handler escapes.
               (signal c)
               (return-from input-editing-rescan-loop))
             (handle-parse-error (c)
               ;; FIXME color theme integration?
               ;; FIXME eat activator gestures from the inner stream?
               (with-input-editor-typeout (editing-stream :erase t)
                 (with-drawing-options (editing-stream :ink +light-pink+
                                                       :text-size :smaller)
                   (format editing-stream "~a~%Issue :ABORT gesture to resign." c)))
               ;; To avoid a busy loop ensure progress by processing the next
               ;; gesture. The user can correct their mistakes now.
               (stream-read-next-real-gesture editing-stream)
               ;; Now rescan the buffer.
               (return-from rescan))
             (handle-accelerator-gesture (c)
               ;; We do not return, so the handler declines the signal.
               ;; Note that the delimiter ends only the current rescan
               ;; context, while the activator finishes the whole line.
               (let ((gesture (accelerator-gesture-event c)))
                 (cond ((delimiter-gesture-p gesture)
                        (setf (stream-delimiter editing-stream) gesture))
                       ((activation-gesture-p gesture)
                        (unless (stream-rescanning-p editing-stream)
                          (setf (stream-activator editing-stream) gesture)
                          (unless (= (stream-scan-pointer editing-stream)
                                     (stream-fill-pointer editing-stream))
                            (setf (stream-insertion-pointer editing-stream)
                                  (stream-fill-pointer editing-stream))
                            (immediate-rescan editing-stream))))))))
          ;; We nest PARSE-ERROR below RESCAN-CONDITION to ensure that
          ;; rescanning from inside it will work.
          (handler-bind* ((rescan-condition #'handle-rescan-condition)
                          (abort-gesture #'handle-abort-gesture)
                          (accelerator-gesture #'handle-accelerator-gesture)
                          (parse-error #'handle-parse-error))
            ;; Before rescan we deactivate the stream. This is to ensure that
            ;; pressing an activation gesture before the gesture that terminates
            ;; the continuation does not cause the activation -- jd 2025-06-10.
            (return-from input-editing-rescan-loop
              (input-editing-rescan-step editing-stream continuation sp))))))))

;;; A single step of iteration of the rescan loop.
(defun input-editing-rescan-step (editing-stream continuation sp)
  (setf (stream-delimiter editing-stream) nil)
  (setf (stream-activator editing-stream) nil)
  (reset-scan-pointer editing-stream sp)
  ;; When the continuation reads a real gesture it signals rescan and we escape
  ;; to the next iteration of the INPUT-EDITING-RESCAN-LOOP. -- jd 2025-06-12
  (multiple-value-prog1 (funcall continuation editing-stream)
    (stream-read-until-activated-p editing-stream)))

(defmethod invoke-with-input-editing
    (stream continuation input-sensitizer initial-contents class)
  (if (interactive-stream-p stream)
      (let ((editing-stream (make-instance class :stream stream)))
        (unwind-protect
             (with-input-editing (editing-stream
                                  :input-sensitizer input-sensitizer
                                  :initial-contents initial-contents
                                  :class class)
               (multiple-value-prog1 (funcall continuation editing-stream)
                 (stream-read-until-activated-p editing-stream nil)))
          (close editing-stream)))
      (funcall continuation stream)))

(defmethod invoke-with-input-editing ((stream input-editing-stream)
                                      continuation input-sensitizer
                                      initial-contents class)
  (declare (ignore input-sensitizer class))
  (input-editing-rescan-loop stream continuation initial-contents))

(defmethod invoke-with-input-editing :around ((stream extended-output-stream)
                                              continuation
                                              input-sensitizer
                                              initial-contents
                                              class)
  (declare (ignore continuation input-sensitizer initial-contents class))
  (letf (((cursor-visibility (stream-text-cursor stream)) nil))
    (call-next-method)))

(defmethod invoke-with-input-editing :around
    (stream continuation input-sensitizer initial-contents class)
  (declare (ignore stream continuation input-sensitizer initial-contents class))
  (with-activation-gestures (*standard-activation-gestures*)
    (with-accelerator-gestures (*activation-gestures*)
      (call-next-method))))

(defmethod input-editor-format ((stream t) format-string &rest format-args)
  (unless (and (typep stream 'string-stream)
               (input-stream-p stream))
    (apply #'format stream format-string format-args)))


;;; I believe this obsolete... --moore
(defmethod presentation-replace-input
    ((stream input-editing-stream) object type view
     &key (buffer-start nil buffer-start-supplied-p)
       (rescan nil rescan-supplied-p)
       query-identifier
       (for-context-type type))
  (declare (ignore query-identifier))
  (let ((result (present-to-string object type
                                   :view view :acceptably nil
                                   :for-context-type for-context-type)))
    (apply #'replace-input stream result
           `(,@(and buffer-start-supplied-p `(:buffer-start ,buffer-start))
             ,@(and rescan-supplied-p `(:rescan ,rescan))))))

;;; For ACCEPT-FROM-STRING, use this barebones input-editing-stream.
(defclass string-input-editing-stream (input-editing-stream fundamental-character-input-stream)
  ((input-buffer :accessor stream-input-buffer)
   (insertion-pointer :accessor stream-insertion-pointer
                      :initform 0
                      :documentation "This is not used for anything at any point.")
   (scan-pointer :accessor stream-scan-pointer
                 :initform 0
                 :documentation "This is not used for anything at any point."))
  (:documentation "An implementation of the input-editing stream
protocol retrieving gestures from a provided string."))

(defmethod initialize-instance :after ((stream string-input-editing-stream)
                                       &key (string (error "A string must be provided"))
                                         (start 0) (end (length string))
                                       &allow-other-keys)
  (setf (stream-input-buffer stream)
        (replace (make-array (- end start) :fill-pointer (- end start))
                 string :start2 start :end2 end)))

(defmethod stream-element-type ((stream string-input-editing-stream))
  'character)

(defmethod close ((stream string-input-editing-stream) &key abort)
  (declare (ignore abort)))

(defmethod stream-peek-char ((stream string-input-editing-stream))
  (or (stream-read-gesture stream :peek-p t)
      :eof))

(defmethod stream-read-char-no-hang ((stream string-input-editing-stream))
  (if (> (stream-scan-pointer stream) (length (stream-input-buffer stream)))
      :eof
      (stream-read-gesture stream)))

(defmethod stream-read-char ((stream string-input-editing-stream))
  (stream-read-gesture stream))

(defmethod stream-listen ((stream string-input-editing-stream))
  (< (stream-scan-pointer stream) (length (stream-input-buffer stream))))

(defmethod stream-unread-char ((stream string-input-editing-stream) char)
  (stream-unread-gesture stream char))

(defmethod invoke-with-input-editor-typeout ((stream string-input-editing-stream) continuation
                                             &key erase)
  (declare (ignore stream continuation erase)))

(defmethod input-editor-format ((stream string-input-editing-stream) format-string
                                &rest args)
  (declare (ignore stream format-string args)))

(defmethod stream-rescanning-p ((stream string-input-editing-stream))
  t)

(defmethod reset-scan-pointer ((stream string-input-editing-stream)
                               &optional scan-pointer)
  (declare (ignore scan-pointer)))

(defmethod immediate-rescan ((stream string-input-editing-stream)))

(defmethod queue-rescan ((stream string-input-editing-stream)))

(defmethod rescan-if-necessary ((stream string-input-editing-stream)
                                &optional inhibit-activation)
  (declare (ignore inhibit-activation)))

(defmethod erase-input-buffer ((stream string-input-editing-stream)
                               &optional start-position)
  (declare (ignore start-position)))

(defmethod redraw-input-buffer ((stream string-input-editing-stream)
                                &optional start-position)
  (declare (ignore start-position)))

(defmethod stream-process-gesture ((stream string-input-editing-stream) gesture type)
  (when (characterp gesture)
    (values gesture type)))

(defmethod stream-read-gesture ((stream string-input-editing-stream)
                                &key peek-p &allow-other-keys)
  (let* ((input-buffer (stream-input-buffer stream))
         (length       (length input-buffer))
         (scan-pointer (stream-scan-pointer stream)))
    (if (> scan-pointer length)
        nil
        (prog1
            (if (= scan-pointer length)
                (second (first (gethash (first *activation-gestures*)
                                        climi::*gesture-names*))) ; XXX - will always be non-NIL?
                (aref input-buffer scan-pointer))
          (unless peek-p
            (incf (stream-scan-pointer stream)))))))

(defmethod stream-unread-gesture ((stream string-input-editing-stream) gesture)
  (declare (ignore gesture))
  (decf (stream-scan-pointer stream)))



;;; Defaults for replace-input and presentation-replace-input.

(defun read-token (stream &key
                            (input-wait-handler *input-wait-handler*)
                            (pointer-button-press-handler
                             *pointer-button-press-handler*)
                            click-only)
  "Reads characters from the interactive stream STREAM until it
encounters a delimiter or activation gesture, or a pointer
gesture. Returns the accumulated string that was delimited by the
delimiter or activation gesture, leaving the delimiter unread.

If the first character of typed input is a quotation mark (#\"), then
READ-TOKEN will ignore delimiter gestures until another quotation mark
is seen. When the closing quotation mark is seen, READ-TOKEN will
proceed as above.

INPUT-WAIT-HANDLER and POINTER-BUTTON-PRESS-HANDLER are as for
STREAM-READ-GESTURE."
  (let ((result (make-array 1
                            :adjustable t
                            :fill-pointer 0
                            :element-type 'character))
        (in-quotes nil))
    ;; The spec says that read-token ignores delimiter gestures if the
    ;; first character is #\", until it sees another.  OK... what about
    ;; other occurences of #\"?  Guess we'll just accumulate them.
    (loop for first-char = t then nil
          for gesture = (read-gesture
                         :stream stream
                         :input-wait-handler input-wait-handler
                         :pointer-button-press-handler
                         pointer-button-press-handler)
          do (cond ((or (null gesture)
                        (activation-gesture-p gesture)
                        (typep gesture 'pointer-button-event)
                        (and (not in-quotes)
                             (delimiter-gesture-p gesture)))
                    (loop-finish))
                   ((and (not click-only) (characterp gesture))
                    (if (eql gesture #\")
                        (cond (first-char
                               (setf gesture nil)
                               (setq in-quotes t))
                              (in-quotes
                               (setf gesture nil)
                               (setq in-quotes nil))
                              (t
                               (vector-push-extend gesture result)))
                        (vector-push-extend gesture result)))
                   (t nil))
          finally (progn
                    (when gesture
                      (unread-gesture gesture :stream stream))
                    ;; Return a simple string.  XXX Would returning an
                    ;; adjustable string be so bad?
                    (return (subseq result 0))))))

(defun write-token (token stream &key acceptably)
  "This function is the opposite of `read-token' given the string
token, it writes it to the interactive stream stream. If `acceptably'
is true and there are any characters in the token that are delimiter
gestures (see the macro `with-delimiter-gestures'), then `write-token'
will surround the token with quotation marks (#\").

Typically, `present' methods will use `write-token' instead of
`write-string'."
  (let ((put-in-quotes (and acceptably (some #'delimiter-gesture-p token))))
    (when put-in-quotes
      (write-char #\" stream))
    (write-string token stream)
    (when put-in-quotes
      (write-char #\" stream))))
