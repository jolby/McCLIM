(in-package #:clim-internals)

;;;
;;; TEXT-EDITING-GADGET implements all behavior (and initargs) expected from
;;; TEXT-FIELD-PANE and TEXT-EDITOR-PANE. Both classes differ by default
;;; initarg values (i.e TEXT-FIELD-PANE does not allow line breaks).
;;;
;;; TODO ("nice to have" extensions)
;;;
;;;   (end-of-line-action :initarg :end-of-line-action)
;;;   (end-of-page-action :initarg :end-of-page-action)
;;;
;;; FIXME a lot of functionality here duplicates computations for editing
;;; streams. Consider making generic gadgets also clim stream panes.

(defclass text-editing-gadget (edward-mixin text-editor)
  ((allow-line-breaks
    :reader allow-line-breaks
    :initarg :allow-line-breaks) ; single line?
   (activation-gestures :accessor activation-gestures
                        :initarg :activation-gestures))
  (:default-initargs :foreground +black+
                     :background +white+
                     :allow-line-breaks t
                     :activation-gestures '()))

(defmethod ie-insert-newline :around
    ((sheet text-editing-gadget) buffer event numarg)
  (declare (ignore buffer event numarg))
  (if (allow-line-breaks sheet)
      (call-next-method)
      (beep sheet)))

(defmethod ie-insert-newline-after-cursor :around
    ((sheet text-editing-gadget) buffer event numarg)
  (declare (ignore buffer event numarg))
  (if (allow-line-breaks sheet)
      (call-next-method)
      (beep sheet)))

(defmethod ie-yank-kill-ring
    ((sheet text-editing-gadget) (buffer cluffer:buffer) event numarg)
  (declare (ignore event numarg))
  (when (editable-p sheet)
    (let ((cursor (edit-cursor sheet)))
      (find-slide sheet :yank cursor)
      (if (allow-line-breaks sheet)
          (smooth-insert-input cursor (edward-yank-kill sheet))
          (smooth-insert-line  cursor (edward-yank-kill sheet))))))

(defmethod ie-yank-next-item
    ((sheet text-editing-gadget) (buffer cluffer:buffer) event numarg)
  (declare (ignore event numarg))
  (when (editable-p sheet)
    (when-let ((items (edward-yank-next sheet)))
      (let ((slide (find-slide sheet :yank)))
        (assert (mark-attached-p slide))
        (if (allow-line-breaks sheet)
            (smooth-replace-input slide items)
            (smooth-replace-line  slide items))))))

(defmethod ie-cut ((sheet text-editing-gadget) (buffer cluffer:buffer) event numarg)
  (declare (ignore event numarg))
  (when (editable-p sheet)
    (call-next-method)))

(defmethod ie-paste ((sheet text-editing-gadget) (buffer cluffer:buffer) event numarg)
  (declare (ignore event numarg))
  (cond ((not (editable-p sheet))
         (beep sheet))
        ((allow-line-breaks sheet)
         (call-next-method))
        ((let ((slide (find-slide sheet :select))
               (string (clime:request-selection sheet :clipboard 'string)))
           (unless (emptyp string)
             (if (mark-attached-p slide)
                 (smooth-replace-line slide string)
                 (smooth-insert-line (edit-cursor sheet) string)))))))

(defmethod ie-request-primary
    ((sheet text-editing-gadget) (buffer cluffer:buffer) event numeric-argument)
  (declare (ignore numeric-argument))
  (cond ((not (editable-p sheet))
         (beep sheet))
        ((allow-line-breaks sheet)
         (call-next-method))
        (t
         (when (typep event 'pointer-event)
           (multiple-value-bind (line position)
               (edward-cursor-position-from-coordinates sheet
                                                        (pointer-event-x event)
                                                        (pointer-event-y event))
             (smooth-set-position (edit-cursor sheet) line position)))
         (if-let ((string (climb:request-selection sheet :primary 'string)))
           (smooth-insert-input (edit-cursor sheet) string)
           (beep sheet)))))

(defun fix-cursors (gadget)
  (let* ((ts (medium-text-style gadget))
         (as (text-style-ascent ts gadget))
         (ds (text-style-descent ts gadget))
         (editable (editable-p gadget)))
    (do-cursors (cursor gadget)
      (when (typep cursor 'standard-text-cursor)
        (setf (cursor-sheet cursor) gadget)
        (setf (cursor-offset cursor) (values 0 as))
        (setf (cursor-extent cursor) (values 2 ds))
        (setf (cursor-visibility cursor) editable)))))

(defmethod note-sheet-grafted :after ((gadget text-editing-gadget))
  (fix-cursors gadget))

(defmethod initialize-instance :after ((gadget text-editing-gadget) &key value)
  (setf (gadget-value gadget :invoke-callback t) value))

(defmethod (setf editable-p) :after (new-value (object text-editing-gadget))
  (setf (cursor-visibility (edit-cursor object)) new-value))

(defmethod gadget-value ((sheet text-editing-gadget))
  (internal-buffer-string (input-editor-buffer sheet)))

(defmethod (setf gadget-value) (new-value (sheet text-editing-gadget) &rest args)
  (declare (ignore args))
  (loop with buffer = (input-editor-buffer sheet)
        with cursor = (edit-cursor sheet)
          initially
             (smooth-clean-buffer buffer cursor)
        for ch across new-value do
          (smooth-insert-item cursor ch))
  (change-space-requirements sheet)
  (dispatch-repaint sheet (sheet-region sheet)))

(defmethod handle-event :around ((sheet text-editing-gadget) event)
  (with-activation-gestures ((activation-gestures sheet) :override t)
    (if (activation-gesture-p event)
        (activate-callback sheet (gadget-client sheet) (gadget-id sheet))
        (call-next-method))))

(defun update-gadget (sheet)
  (change-space-requirements sheet)
  (dispatch-repaint sheet (sheet-region sheet))
  (let ((edit (edit-cursor sheet)))
    (scroll-extent* sheet edit)))

(defmethod note-input-editor-command-executed ((sheet text-editing-gadget) type)
  (case type
    ((:edit :kill :yank :push)
     (value-changed-callback sheet
                             (gadget-client sheet)
                             (gadget-id sheet)
                             (gadget-value sheet)))))

(defmethod handle-event ((sheet text-editing-gadget) (event key-press-event))
  (if (handle-input-editor-event sheet event)
      (update-gadget sheet)
      (call-next-method)))

(defmethod handle-event ((sheet text-editing-gadget) (event pointer-event))
  (if (handle-input-editor-event sheet event)
      (update-gadget sheet)
      (call-next-method)))

(defmethod handle-event ((sheet text-editing-gadget)
                         (event window-manager-focus-event))
  (when (editable-p sheet)
    (stream-set-input-focus sheet)))

(defmethod note-input-focus-changed ((sheet text-editing-gadget) state)
  (declare (ignore state))
  (dispatch-repaint sheet (sheet-region sheet)))

(defmethod handle-repaint ((sheet text-editing-gadget) region)
  (declare (ignore region))
  (let* ((edit-cursor (edit-cursor sheet))
         (text-style (medium-text-style sheet))
         (text-above (text-style-ascent text-style sheet))
         (line-height (text-style-height text-style sheet))
         (current-y 0)
         ;; Selection
         (select-slide (find-slide sheet :select))
         select-i0 select-i1)
    (if (mark-attached-p select-slide)
        (setf select-i0 (cluffer:cursor-position (lcursor select-slide))
              select-i1 (cluffer:cursor-position (rcursor select-slide)))
        (setf select-slide nil))
    (labels ((fix-cursor (line text)
               ;; Update the cursor.
               (when (and (cursor-active edit-cursor)
                          (eq line (cluffer:line edit-cursor)))
                 (let ((pos (cluffer:cursor-position edit-cursor)))
                   (setf (cursor-position edit-cursor)
                         (values (nth-value 2 (text-size sheet text :end pos))
                                 (+ current-y text-above)))
                   pos)
                 (draw-design sheet edit-cursor)
                 (setf edit-cursor nil)))
             (fix-select (line text)
               (case (slide-compare select-slide line)
                 (-3 #| [ ] L |#)
                 (-2 #| [ L ] L |#
                  (draw-rect text 0 select-i1))
                 (-1 #| [ L ] |#
                  (draw-rect text 0 (cluffer:item-count line)))
                 (0  #| [L] |#
                  (draw-rect text 0 (cluffer:item-count line)))
                 (+1 #| L [ ] L |#
                  (draw-rect text select-i0 select-i1))
                 (+2 #| L [ L ] |#
                  (draw-rect text select-i0 (cluffer:item-count line)))
                 (+3 #| L [ ] |#)))
             (draw-rect (string i0 i1)
               (let ((x1 (text-size sheet string :start 0 :end i0))
                     (x2 (text-size sheet string :start 0 :end i1))
                     (y2 (+ current-y line-height)))
                 (draw-rectangle* sheet x1 current-y x2 y2 :ink +light-blue+)))
             (draw-line (line)
               (let ((string (line-string line)))
                 (and select-slide (fix-select line string))
                 (draw-text* sheet string 0 current-y :align-x :left :align-y :top)
                 (and edit-cursor  (fix-cursor line string)))
               (incf current-y line-height)))
      (declare (dynamic-extent (function draw-line)))
      (map-over-lines #'draw-line (input-editor-buffer sheet)))))

(defmethod compose-space ((sheet text-editing-gadget) &key width height)
  (declare (ignore width height))
  (multiple-value-bind (buffer-w buffer-h)
      (edward-buffer-extent sheet)
    (let ((text-cursor (edit-cursor sheet)))
      (when (cursor-state text-cursor)
        (incf buffer-w (cursor-width text-cursor))))
    (let* ((text-style (medium-text-style sheet))
           (ts-w (text-style-width text-style sheet))
           (ts-h (text-style-height text-style sheet))
           (min-w (* ts-w (text-editor-ncolumns sheet)))
	   (min-h (* ts-h (text-editor-nlines sheet)))
           (result-w (max min-w buffer-w))
           (result-h (max min-h buffer-h)))
      (make-space-requirement
       :width  result-w :min-width  min-w :max-width  +fill+
       :height result-h :min-height min-h :max-height +fill+))))

(defclass text-field-pane (text-editing-gadget)
  ()
  (:default-initargs :nlines 1
                     :ncolumns 20
                     ;; :end-of-line-action :scroll
                     :allow-line-breaks nil
                     :activation-gestures *standard-activation-gestures*))

(defun wrap-text-gadget-pane (realizer pane)
  (with-sheet-medium-bound (pane (allocate-medium (port realizer) pane))
    (let ((space (compose-space pane)))
      (wrap-clim-pane pane nil :scroll-bars
                      `(nil :min-width ,(space-requirement-min-width space)
                            :min-height ,(space-requirement-min-height space)
                            :width ,(space-requirement-min-width space)
                            :height ,(space-requirement-min-height space))))))

(defmethod make-pane-1 :around
    (realizer frame (type (eql :text-field)) &rest initargs)
  (declare (ignore frame initargs))
  (let ((pane (call-next-method)))
    (if (typep pane 'text-field-pane)
        (wrap-text-gadget-pane realizer pane)
        pane)))

(defmethod reinitialize-pane ((pane text-field-pane) &rest initargs)
  (apply #'reinitialize-instance pane initargs)
  (wrap-text-gadget-pane (pane-frame pane) pane))

(defclass text-editor-pane (text-editing-gadget)
  ()
  (:default-initargs :nlines 6
                     :ncolumns 20
                     ;; :end-of-line-action :wrap*
   ))

(defmethod make-pane-1 :around
    (realizer frame (class (eql :text-editor)) &rest initargs)
  (declare (ignore frame initargs))
  (let ((pane (call-next-method)))
    (if (typep pane 'text-editor-pane)
        (wrap-text-gadget-pane realizer pane)
        pane)))

(defmethod reinitialize-pane ((pane text-editor-pane) &rest initargs)
  (apply #'reinitialize-instance pane initargs)
  (wrap-text-gadget-pane (pane-frame pane) pane))
