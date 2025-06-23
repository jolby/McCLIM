;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2025 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; The implementation of selecting records in the output history with pointer
;;; gestures and publishing them.

(in-package "CLIM-INTERNALS")

;;; This class is mixed into clim-stream-pane, so all caches and temporary data
;;; can be safely stored in here.
(defclass text-selection-mixin () ())

(define-gesture-name mark-text :pointer-button-press (:left :shift))
(define-gesture-name mark-area :pointer-button-press (:right :shift))

(defparameter *mark-text-ink* (compose-in +dark-blue+ (make-opacity 0.2)))
(defparameter *mark-area-ink* (compose-in +dark-green+ (make-opacity 0.2)))
(defparameter *mark-record-ink* (compose-in +dark-magenta+ (make-opacity 0.2)))

;;; If we don't want the area and the text selection coexist at the same time,
;;; then make both unique ids the same symbol.
(defparameter *mark-area-unique-id* :mark-area)
(defparameter *mark-text-unique-id* :mark-text)

(defun mark-area-rectangle (stream x1 y1 x2 y2)
  (with-bounding-rectangle* (sx1 sy1 sx2 sy2) stream
    (clampf x1 sx1 sx2)
    (clampf x2 sx1 sx2)
    (clampf y1 sy1 sy2)
    (clampf y2 sy1 sy2)
    (make-rectangle* x1 y1 x2 y2)))

(defun map-over-area-items (function top-record area)
  (map-over-output-records
   (lambda (record)
     (cond
       ((region-contains-region-p area record)
        (funcall function record))
       ((region-intersects-region-p area record)
        (map-over-area-items function record area))))
   top-record))

(defun draw-area-feedback (stream top-record area)
  (map-over-area-items
   (lambda (record)
     (with-bounding-rectangle* (x1 y1 x2 y2) record
       (draw-rectangle* stream x1 y1 x2 y2 :ink *mark-record-ink*)))
   top-record area))

(defun mark-area-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame from))
  (ecase state
    (:highlight
     (updating-output (stream :unique-id *mark-area-unique-id*)
       (let ((area (mark-area-rectangle stream x1 y1 x2 y2))
             (history (stream-output-history stream)))
         (scroll-extent* stream (make-point x2 y2))
         (draw-design stream area :ink *mark-area-ink*)
         (draw-area-feedback stream history area))))
    (:unhighlight
     (updating-output (stream :unique-id *mark-area-unique-id*)))))

(defun mark-area-collect-records (stream area)
  (collect (records)
    (map-over-area-items
     (lambda (record) (records record))
     (stream-output-history stream)
     area)
    (records)))

(defun mark-area-finish (stream area)
  (let ((records (mark-area-collect-records stream area)))
    (updating-output (stream :unique-id *mark-area-unique-id*)
      (draw-area-feedback stream (stream-output-history stream) area)
      (present t `(mark-area-gadget ,area) :view +gadget-view+ :stream stream))
    #+ (or) (publish-selection stream :primary (format nil "~a" records) 'string)
    (publish-selection stream :local-selection records '(sequence output-record))))

(define-drag-and-drop-translator mark-area
    (blank-area nil blank-area global-command-table
                :gesture mark-area
                :menu nil
                :feedback mark-area-feedback)
    (object window x y destination-x destination-y)
  (declare (ignore object))
  (let ((area (make-rectangle* x y destination-x destination-y)))
    (mark-area-finish window area)))


;;; Mark area knobs
(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-presentation-type mark-area-corner (area corner))
  (define-presentation-type mark-area-gadget (area)))

(define-presentation-method present (object (type mark-area-gadget)
                                     stream (view gadget-view) &rest args)
  (declare (ignore args))
  (unless (null-bounding-rectangle-p area)
    (with-clipping-region (stream (sheet-region stream))
      (draw-design stream area :ink *mark-area-ink*)
      (draw-design stream area :filled nil :line-dashes t :line-thickness 2)
      (present t `(mark-area-corner ,area :tl) :stream stream :view view)
      (present t `(mark-area-corner ,area :tr) :stream stream :view view)
      (present t `(mark-area-corner ,area :bl) :stream stream :view view)
      (present t `(mark-area-corner ,area :br) :stream stream :view view))))

(define-presentation-method present (object (type mark-area-corner)
                                     stream (view gadget-view) &rest args)
  (declare (ignore args))
  (with-bounding-rectangle* (x1 y1 x2 y2) area
    (surrounding-output-with-border (stream :move-cursor nil
                                            :padding 7
                                            :filled t
                                            :ink +light-blue+
                                            :outline-ink +black+
                                            :highlight-outline +black+
                                            :highlight-background +yellow+)
      (ecase corner
        (:tl (draw-point* stream x1 y1))
        (:tr (draw-point* stream x2 y1))
        (:bl (draw-point* stream x1 y2))
        (:br (draw-point* stream x2 y2))))))

(defun drag-area-new-range (stream corner x2 y2)
  (with-presentation-type-parameters
      (mark-area-corner (presentation-type corner))
    (with-bounding-rectangle* (ax1 ay1 ax2 ay2) area
      (values
       (ecase corner
         (:tl (mark-area-rectangle stream x2 y2 ax2 ay2))
         (:tr (mark-area-rectangle stream ax1 y2  x2  ay2))
         (:bl (mark-area-rectangle stream x2  ay1 ax2 y2))
         (:br (mark-area-rectangle stream ax1 ay1 x2  y2)))
       (make-point x2 y2)))))

(defun drag-area-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame x1 y1))
  (ecase state
    (:highlight
     (updating-output (stream :unique-id *mark-area-unique-id*)
       (multiple-value-bind (new-area pk)
           (drag-area-new-range stream from x2 y2)
         (scroll-extent* stream pk)
         (draw-area-feedback stream (stream-output-history stream) new-area)
         (present t `(mark-area-gadget ,new-area) :view +gadget-view+
                                                  :stream stream
                                                  :sensitive nil))))
    (:unhighlight
     (updating-output (stream :unique-id *mark-area-unique-id*)))))

(define-drag-and-drop-translator mark-area-resize
    (mark-area-corner nil blank-area global-command-table
                      :menu nil
                      :feedback drag-area-feedback)
    (object presentation window destination-x destination-y)
  (let ((area (drag-area-new-range window presentation
                                   destination-x destination-y)))
    (mark-area-finish window area)))


;;; FIXME the following functions should respect page and line directions.

(defun position-from-line-index (stream record index)
  (multiple-value-bind (x y) (output-record-position record)
    (let* ((string (slot-value record 'string))
           (text-style (graphics-state-text-style record))
           (width (text-size stream string :end index :text-style text-style)))
      (values (+ x width) y))))

(defun region-from-line-indexes (stream record start end)
  (multiple-value-bind (x1 y1) (position-from-line-index stream record start)
    (multiple-value-bind (x2 y2) (position-from-line-index stream record end)
      (values x1 y1 x2 y2))))

(defun line-index-from-position (stream record x y)
  (let ((string (slot-value record 'string)) 
        (text-style (graphics-state-text-style record)))
    (with-bounding-rectangle* (x1 y1 x2 y2) record
      (cond
        ((< y y1) 0)
        ((> y y2) (length string))
        ((< x x1) 0)
        ((> x x2) (length string))
        ((or (car (line-breaks string
                               (lambda (string start end)
                                 (text-size stream string
                                            :start start :end end
                                            :text-style text-style))
                               :break-strategy nil
                               :margin (- x x1)
                               :count 1))
             (length string)))))))

(defun line-indexes-from-region (stream record x1 y1 x2 y2)
  (let ((i1 (line-index-from-position stream record x1 y1))
        (i2 (line-index-from-position stream record x2 y2)))
    (when (> i1 i2)
      (rotatef i1 i2))
    (values i1 i2)))

;;; We do not narrow the region of mapping because the selection rectangle may
;;; not cover the line itself, but it is above and below it, so that line is
;;; also highlighted. The item may be an arbitrary record. -- jd 2025-06-13
(defun map-over-text-items (function top-record)
  (map-over-output-records
   (lambda (record)
     (if (typep record 'draw-text-output-record)
         (funcall function record)
         (map-over-text-items function record)))
   top-record))

(defun map-over-text-texts (function stream top-record sx1 sy1 sx2 sy2)
  (when (> sy1 sy2)
    (rotatef sy1 sy2)
    (rotatef sx1 sx2))
  (map-over-text-items
   (lambda (record)
     (with-bounding-rectangle* (rx1 ry1 rx2 ry2) record
       (declare (ignore rx1 rx2))
       (cond
         ((or (<= sy2 ry1) (>= sy1 ry2))) ;outside
         ((and (<= sy1 ry1) (>= sy2 ry2)) ;inside
          (funcall function stream record 0 nil))
         ((and (>= sy1 ry1) (>= sy2 ry2)) ;overlap, extend to the bottom
          (let ((start (line-index-from-position stream record sx1 sy1)))
            (funcall function stream record start nil)))
         ((and (<= sy1 ry1) (<= sy2 ry2)) ;overlap, extend to the top
          (let ((end (line-index-from-position stream record sx2 sy2)))
            (funcall function stream record 0 end)))
         ((multiple-value-bind (start end) ;overlap, only this line
              (line-indexes-from-region stream record sx1 sy1 sx2 sy2)
            (funcall function stream record start end))))))
   top-record))

(defun mark-line-feedback (stream record start end)
  (with-bounding-rectangle* (:y1 ry1 :y2 ry2) record
    (multiple-value-bind (x1 y1 x2 y2)
        (region-from-line-indexes stream record start end)
      (declare (ignore y1 y2))
      (draw-rectangle* stream x1 ry1 x2 ry2 :ink *mark-text-ink*))))

(defun mark-text-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame from))
  (ecase state
    (:highlight
     (updating-output (stream :unique-id *mark-text-unique-id*)
       (scroll-extent* stream (make-point x2 y2))
       (map-over-text-texts #'mark-line-feedback
                            stream
                            (stream-output-history stream)
                            x1 y1 x2 y2)))
    (:unhighlight
     (updating-output (stream :unique-id *mark-text-unique-id*)))))

(defun mark-text-break-line-p (record1 record2)
  ;; Open-coded COMMON-ANCESTOR for records.
  (loop (cond
          ((eq record1 record2)
           (return nil))
          ((or (not record1)
               (not record2))
           (return t))
          ((output-record-ancestor-p record1 record2)
           (if (text-displayed-output-record-p record1)
               (return nil)
               (return t)))
          (t
           (setf record1 (output-record-parent record1))))))

(defun mark-text-collect-string (stream p1 p2)
  (with-output-to-string (result-stream)
    (let ((last-record nil))
      (flet ((collect-text (stream record start end)
               (declare (ignore stream))
               (when (and last-record
                          (mark-text-break-line-p last-record record))
                 (write-char #\newline result-stream))
               (setf last-record record)
               (write-string (slot-value record 'string)
                             result-stream :start start :end end)))
        (map-over-text-texts
         (lambda (stream record start end)
           (collect-text stream record start end))
         stream
         (stream-output-history stream)
         (point-x p1) (point-y p1)
         (point-x p2) (point-y p2))))))

(defun mark-text-finish (stream p1 p2)
  (let ((result (mark-text-collect-string stream p1 p2)))
    (updating-output (stream :unique-id *mark-text-unique-id*)
      (present result `(mark-text-gadget ,p1 ,p2) :view +gadget-view+
                                                  :stream stream))
    (publish-selection stream :primary result 'string)
    (publish-selection stream :local-selection result 'string)))

(define-drag-and-drop-translator mark-text
    (blank-area nil blank-area global-command-table
                :gesture mark-text
                :menu nil
                :feedback mark-text-feedback)
    (object window x y destination-x destination-y)
  (declare (ignore object))
  (let ((p1 (make-point x y))
        (p2 (make-point destination-x destination-y)))
    (mark-text-finish window p1 p2)))

(define-presentation-action copy-text
    (mark-text-gadget nil global-command-table :gesture nil)
    (object window)
  (publish-selection window :clipboard object 'string))


;;; Mark text knobs

(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-presentation-type mark-text-corner (p1 p2 line corner))
  (define-presentation-type mark-text-gadget (p1 p2)))

(define-presentation-method present (object (type mark-text-gadget)
                                     stream (view gadget-view) &rest args)
  (declare (ignore args))
  (unless (region-equal p1 p2)
    (let (x1 y1 h1 x2 y2 h2
          ax1 ay1 ax2 ay2)
      (multiple-value-setq (ax1 ay1) (point-position p1))
      (multiple-value-setq (ax2 ay2) (point-position p2))
      (with-clipping-region (stream (sheet-region stream))
        (map-over-text-texts
         (lambda (stream record start end)
           (let ((hs (bounding-rectangle-height record)))
             (unless x1
               (multiple-value-setq (x1 y1)
                 (position-from-line-index stream record start))
               (setf h1 hs))
             (multiple-value-setq (x2 y2)
               (position-from-line-index stream record end))
             (setf h2 hs))
           (mark-line-feedback stream record start end))
         stream
         (stream-output-history stream)
         ax1 ay1 ax2 ay2)
        ;; (draw-design stream area :ink *mark-text-ink*)
        ;; (draw-design stream area :filled nil :line-dashes t :line-thickness 2)
        (unless x1
          (return-from present))
        (let ((p1 (make-point x1 (+ y1 (floor h1 2))))
              (p2 (make-point x2 (+ y2 (floor h2 2))))
              (l1 (make-line* x1 y1 x1 (+ y1 h1)))
              (l2 (make-line* x2 y2 x2 (+ y2 h2))))
          (present t `(mark-text-corner ,p1 ,p2 ,l1 :p1) :stream stream :view view)
          (present t `(mark-text-corner ,p1 ,p2 ,l2 :p2) :stream stream :view view))))))

(define-presentation-method present (object (type mark-text-corner)
                                     stream (view gadget-view) &rest args)
  (declare (ignore args))
  (surrounding-output-with-border (stream :move-cursor nil
                                          :filled t
                                          :ink +light-green+
                                          :outline-ink +black+
                                          :highlight-outline +black+
                                          :highlight-background +yellow+)
    (draw-design stream line)))

(defun drag-text-new-range (stream corner x2 y2)
  (declare (ignore stream))
  (let ((pk (make-point x2 y2)))
    (with-presentation-type-parameters
        (mark-text-corner (presentation-type corner))
      (ecase corner
        (:p1 (values pk p2 pk))
        (:p2 (values p1 pk pk))))))

(defun drag-text-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame x1 y1))
  (ecase state
    (:highlight
     (multiple-value-bind (new-p1 new-p2 pk)
         (drag-text-new-range stream from x2 y2)
       (updating-output (stream :unique-id *mark-text-unique-id*)
         (scroll-extent* stream pk)
         (present t `(mark-text-gadget ,new-p1 ,new-p2) :view +gadget-view+
                                                        :stream stream))))
    (:unhighlight
     (updating-output (stream :unique-id *mark-text-unique-id*)))))

(define-drag-and-drop-translator mark-text-resize
    (mark-text-corner nil blank-area global-command-table
                      :menu nil
                      :feedback drag-text-feedback)
    (object presentation window destination-x destination-y)
  (multiple-value-bind (p1 p2)
      (drag-text-new-range window presentation destination-x destination-y)
    (mark-text-finish window p1 p2)))
