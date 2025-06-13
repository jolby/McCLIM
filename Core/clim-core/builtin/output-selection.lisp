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

(defun mark-area-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame from))
  (let ((region (make-rectangle* x1 y1 x2 y2)))
    (ecase state
      (:highlight
       (with-output-recording-options (stream :record nil)
         (draw-design stream region :ink *mark-area-ink*)
         (map-over-output-records-overlapping-region
          (lambda (record)
            (draw-design stream (copy-bounding-rectangle record) :filled nil))
          (stream-output-history stream)
          region)))
      (:unhighlight
       (dispatch-repaint stream +everywhere+)))))

(define-drag-and-drop-translator mark-area
    (blank-area nil blank-area global-command-table
                :gesture mark-area
                :menu nil
                :feedback mark-area-feedback)
    (object window x y destination-x destination-y)
  (declare (ignore object))
  (collect (records)
    (map-over-output-records-overlapping-region
     (lambda (record)
       (records record))
     (stream-output-history window)
     (make-rectangle* x y destination-x destination-y))
    (publish-selection window :local-selection (records) '(sequence output-record))))

;;; FIXME the following functions should respect page and line directions.

(defun position-from-line-index (stream record index)
  (let* ((string (slot-value record 'string)) 
         (origin-x (slot-value record 'origin-x))
         (origin-y (slot-value record 'origin-y))
         (text-style (graphics-state-text-style record))
         (width (text-size stream string :end index :text-style text-style)))
    (values (+ origin-x width) origin-y)))

(defun region-from-line-indexes (stream record start end)
  (multiple-value-bind (x1 y1) (position-from-line-index stream record start)
    (multiple-value-bind (x2 y2) (position-from-line-index stream record end)
      (values x1 y1 x2 y2))))

(defun line-index-from-position (stream record x y)
  (declare (ignore y))
  (let ((string (slot-value record 'string)) 
        (origin-x (slot-value record 'origin-x))
        ;;(origin-y (slot-value record 'origin-y))
        (text-style (graphics-state-text-style record)))
    (if (<= x origin-x)
        0
        (or (car (line-breaks string
                              (lambda (string start end)
                                (text-size stream string
                                           :start start :end end
                                           :text-style text-style))
                              :break-strategy nil
                              :margin (- x origin-x)
                              :count 1))
            (length string)))))

(defun line-indexes-from-region (stream record x1 y1 x2 y2)
  (let ((i1 (line-index-from-position stream record x1 y1))
        (i2 (line-index-from-position stream record x2 y2)))
    (when (> i1 i2)
      (rotatef i1 i2))
    (values i1 i2)))

(defun mark-line-feedback (stream record start end)
  (with-bounding-rectangle* (:y1 ry1 :y2 ry2) record
    (multiple-value-bind (x1 y1 x2 y2)
        (region-from-line-indexes stream record start end)
      (declare (ignore y1 y2))
      (draw-rectangle* stream x1 ry1 x2 ry2 :ink *mark-text-ink*))))

;;; We do not narrow the region of mapping because the selection rectangle may
;;; not cover the line itself, but it is above and below it, so that line is
;;; also highlighted. The item may be an arbitrary record. -- jd 2025-06-13
(defun map-over-text-items (function top-record)
  (map-over-output-records
   (lambda (record)
     (if (text-displayed-output-record-p record)
         (map-over-output-records function record)
         (map-over-text-items function record)))
   top-record))

(defun map-over-text-texts (function stream top-record sx1 sy1 sx2 sy2)
  (when (> sy1 sy2)
    (rotatef sy1 sy2)
    (rotatef sx1 sx2))
  (map-over-text-items
   (lambda (record)
     (when (typep record 'draw-text-output-record)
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
              (funcall function stream record start end)))))))
   top-record))

;;; FIXME we could cache markings to avoid traversing the output history
;;; repeatedly. Moreover we could repaint only changed areas.
(defun mark-text-feedback (frame from stream x1 y1 x2 y2 state)
  (declare (ignore frame from))
  (ecase state
    (:highlight
     (with-output-recording-options (stream :record nil)
       #+ (or) (draw-rectangle* stream x1 y1 x2 y2 :ink *mark-area-ink*)
       (map-over-text-texts #'mark-line-feedback
                            stream
                            (stream-output-history stream)
                            x1 y1 x2 y2)))
    (:unhighlight
     (let ((repaint-region #- (or) +nowhere+
                           #+ (or) (make-rectangle* x1 y1 x2 y2)))
       (map-over-text-texts (lambda (stream record start end)
                              (declare (ignore stream start end))
                              (region-union-f repaint-region record))
                            stream (stream-output-history stream)
                            x1 y1 x2 y2)
       (dispatch-repaint stream repaint-region)))))

(define-drag-and-drop-translator mark-text
    (blank-area nil blank-area global-command-table
                :gesture mark-text
                :menu nil
                :feedback mark-text-feedback)
    (object window x y destination-x destination-y)
  (declare (ignore object))
  (with-output-to-string (result-stream)
    (let ((last-parent nil))
      (map-over-text-texts
       (lambda (stream record start end)
         (declare (ignore stream))
         (let ((parent (output-record-parent record)))
           (when (and last-parent (not (eql last-parent parent)))
             (write-char #\newline result-stream))
           (setf last-parent parent))
         (write-string (slot-value record 'string)
                       result-stream :start start :end end))
       window
       (stream-output-history window)
       x y destination-x destination-y))
    (let ((result (get-output-stream-string result-stream)))
      (publish-selection window :primary result 'string)
      (publish-selection window :local-selection result 'string))))
