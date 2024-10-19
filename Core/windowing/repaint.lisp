;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 1998-2000 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) Copyright 2000 by Iban Hatchondo <hatchond@emi.u-bordeaux.fr>
;;;  (c) Copyright 2000 by Julien Boninfante <boninfan@emi.u-bordeaux.fr>
;;;  (c) Copyright 2000,2014 by Robert Strandh <robert.strandh@gmail.com>
;;;  (c) Copyright 2022 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; The Repaint Protocol.
;;;

(in-package #:clim-internals)


;;; Input protocol functions.

(defmethod handle-event ((sheet basic-sheet) (event window-repaint-event))
  (dispatch-repaint sheet (window-event-region event)))

;;; Backward compatibility.
(defmethod queue-repaint ((sheet basic-sheet) (event window-repaint-event))
  (dispatch-repaint sheet (window-event-region event)))


;;; Repaint protocol functions.

(defmethod handle-repaint ((sheet basic-sheet) region)
  (declare (ignore region))
  nil)

(defmethod update-sheet ((sheet basic-sheet))
  (declare (ignore sheet))
  nil)

(defmethod repaint-sheet :around ((sheet basic-sheet) region)
  (declare (ignore region))
  (when (and (sheet-mirror sheet)
             (sheet-viewable-p sheet))
    (call-next-method)))

(defmethod handle-repaint :around ((sheet sheet-with-medium-mixin) region)
  (typecase region
    (nowhere-region)
    (everywhere-region
     (call-next-method))
    (otherwise
     (with-sheet-medium (medium sheet)
       (letf (((medium-clipping-region medium) region))
         (call-next-method))))))

;;; NOTE the native region may be smaller than the sheet region.
;;; NOTE see #1280 to learn why SHEET-NATIVE-REGION* is introduced.
;;; FIXME caching.
(defgeneric sheet-native-region* (sheet)
  (:method ((sheet graft))
    +everywhere+)
  (:method ((sheet mirrored-sheet-mixin))
    (if-let ((parent (sheet-parent sheet)))
      (region-intersection
       (sheet-region sheet)
       (untransform-region (sheet-transformation sheet)
                           (sheet-native-region* parent)))
      (sheet-region sheet)))
  (:method ((sheet basic-sheet))
    (if-let ((parent (sheet-parent sheet)))
      (region-intersection
       (transform-region (sheet-native-transformation sheet) (sheet-region sheet))
       (sheet-native-region* (sheet-parent sheet)))
      (sheet-region sheet))))

(defun sheet-visible-region (sheet)
  (if (sheet-direct-mirror sheet)
      (sheet-native-region* sheet)
      (untransform-region (sheet-native-transformation sheet)
                          (sheet-native-region* sheet))))

(defun sheet-repaint-region (sheet region)
  (let ((visible (sheet-visible-region sheet)))
    (region-intersection visible region)))

(defmethod repaint-sheet ((sheet basic-sheet) region)
  (setf region (sheet-repaint-region sheet region))
  (unless (region-equal region +nowhere+)
    (with-output-buffered (sheet)
      (handle-repaint sheet region)
      (loop for child in (reverse (sheet-children sheet))
            unless (sheet-direct-mirror child)
              do (let* ((tr (sheet-transformation child))
                        (cr (untransform-region tr region)))
                   (repaint-sheet child cr))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Update protocol mixin.
(defclass updating-sheet-mixin ()
  ((last-update
    :initform nil
    :accessor sheet-last-update)
   (step-update
    :initform nil
    :accessor sheet-step-update)
   ;; Update functions.
   (update-lock
    :initform (make-lock)
    :accessor sheet-update-lock)
   (update-table
    :initform (make-hash-table)
    :accessor sheet-update-table)
   (new-region
    :initform nil
    :accessor sheet-new-region)
   (new-transformation
    :initform nil
    :accessor sheet-new-transformation)))

(defun %dispatch-resize (sheet region)
  (with-lock-held ((sheet-update-lock sheet))
    (setf (sheet-new-region sheet) region))
  (dispatch-update sheet))

(defun %dispatch-adjust (sheet transf)
  (with-lock-held ((sheet-update-lock sheet))
    (setf (sheet-new-transformation sheet) transf))
  (dispatch-update sheet))

(defun sheet-add-update-callback (sheet unique-id function)
  (with-lock-held ((sheet-update-lock sheet))
    (setf (gethash unique-id (sheet-update-table sheet))
          function)
    (dispatch-update sheet)))

(defun sheet-del-update-callback (sheet unique-id)
  (with-lock-held ((sheet-update-lock sheet))
    (remhash unique-id (sheet-update-table sheet))))

(defun sheet-update-callbacks (sheet)
  (with-lock-held ((sheet-update-lock sheet))
    (collect (update)
      (dohash ((id fun) (sheet-update-table sheet))
        (declare (ignore id))
        (update fun))
      (let ((new-region (sheet-new-region sheet))
            (new-transf (sheet-new-transformation sheet)))
        (when new-region
          (setf (sheet-new-region sheet) nil))
        (when new-transf
          (setf (sheet-new-transformation sheet) nil))
        (values (update) new-region new-transf)))))

(defmethod update-sheet ((sheet updating-sheet-mixin))
  (flet ((run (delta)
           (multiple-value-bind (updates new-region new-transf)
               (sheet-update-callbacks sheet)
             (dolist (fun updates)
               (funcall fun sheet delta))
             (when new-region
               (setf (sheet-region sheet) new-region))
             (when new-transf
               (setf (sheet-transformation sheet) new-transf)))))
    (let* ((this-update (get-internal-real-time))
           (last-update (sheet-last-update sheet))
           (whole-delta (if (null last-update)
                            0
                            (- this-update last-update))))
      (if-let ((step (sheet-step-update sheet)))
        (multiple-value-bind (iter rest) (truncate whole-delta step)
          (loop repeat iter do (run step))
          (setf (sheet-last-update sheet) (- this-update rest)))
        (progn
          (run whole-delta)
          (setf (sheet-last-update sheet) this-update))))))


(defun repaint-process-p (sheet)
  (when-let ((msheet (sheet-mirrored-ancestor sheet)))
    (let ((process (sheet-repaint-process (sheet-mirrored-ancestor sheet))))
      (or (null process) (eq process (current-process))))))

(defun sheet-one-update-callback (sheet unique-id function)
  (flet ((callback (sheet delta)
           (funcall function sheet delta)
           (sheet-del-update-callback sheet unique-id)))
    (if (repaint-process-p sheet)
        (funcall function sheet 0)
        (sheet-add-update-callback sheet unique-id #'callback))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Repaint protocol classes.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class STANDARD-REPAINTING-MIXIN.

(defclass standard-repainting-mixin (updating-sheet-mixin)
  ((repaint-process
    :initform nil
    :accessor sheet-repaint-process)
   (frames-per-second
    :initform 30
    :accessor sheet-frames-per-second
    :initarg :frames-per-second)
   (state-lock
    :initform (make-lock)
    :accessor sheet-state-lock)
   (cycle-lock
    :initform (make-lock)
    :accessor sheet-cycle-lock)
   (cycle-cvar
    :initform (make-condition-variable)
    :accessor sheet-cycle-cvar)
   ;; Requested updates:
   (update-queue
    :initform nil
    :accessor sheet-update-queue)
   (dirty-region
    :initform +nowhere+
    :accessor sheet-dirty-region)))

(defun sheet-wait-for-cycle (sheet)
  (when-let ((msheet (sheet-mirrored-ancestor sheet)))
    (with-lock-held ((sheet-cycle-lock msheet))
      (condition-wait (sheet-cycle-cvar msheet)
                      (sheet-cycle-lock msheet)))))

(defmethod dispatch-update ((sheet standard-repainting-mixin))
  (when-let ((msheet (sheet-mirrored-ancestor sheet)))
    (with-lock-held ((sheet-state-lock msheet))
      (pushnew sheet (sheet-update-queue msheet)))))

(defun add-dirty-region (sheet dirty-region)
  (with-lock-held ((sheet-state-lock sheet))
    (region-union-f (sheet-dirty-region sheet) dirty-region)))

(defun pop-dirty-region (sheet)
  (with-lock-held ((sheet-state-lock sheet))
    (prog1 (sheet-dirty-region sheet)
      (setf (sheet-dirty-region sheet) +nowhere+))))

(defmethod queue-repaint ((sheet standard-repainting-mixin) (region region))
  (when-let ((msheet (sheet-mirrored-ancestor sheet)))
    ;; Only repaint when the sheet has a mirror. Repaint directly from the
    ;; mirror to ensure, that transparent parts are rendered correctly.
    (if (eq msheet sheet)
        (add-dirty-region msheet (sheet-repaint-region sheet region))
        (add-dirty-region msheet (transform-region
                                  (sheet-delta-transformation sheet msheet)
                                  (sheet-repaint-region sheet region))))))

(defmethod dispatch-repaint ((sheet standard-repainting-mixin) region)
  (queue-repaint sheet region))

(defmethod realize-mirror :after ((port basic-port) (sheet standard-repainting-mixin))
  (setf (sheet-repaint-process sheet)
        (clim-sys:make-process (curry #'sheet-standard-paint-loop sheet))))

(defmethod destroy-mirror :before ((port basic-port) (sheet standard-repainting-mixin))
  (setf (sheet-repaint-process sheet) nil))

(defun sheet-standard-paint-cycle (sheet)
  (condition-notify (sheet-cycle-cvar sheet))
  (dolist (sheet (with-lock-held ((sheet-state-lock sheet))
                   (prog1 (sheet-update-queue sheet)
                     (setf (sheet-update-queue sheet) nil))))
    (update-sheet sheet))
  (let ((region (region-intersection (pop-dirty-region sheet)
                                     (sheet-visible-region sheet))))
    (unless (region-equal region +nowhere+)
      (repaint-sheet sheet region))))

(defun sheet-standard-paint-loop (sheet)
  (with-simple-restart (exit-paint-loop "Exit CLIM repaint loop.")
    (loop
      (with-simple-restart (restart-paint-loop "Restart CLIM repaint loop.")
        (loop
          while (sheet-grafted-p sheet)
          for start-time = (get-internal-real-time)
          for hz = (sheet-frames-per-second sheet)
          do (sheet-standard-paint-cycle sheet)
             (let ((remaining (- (+ start-time (ceiling internal-time-units-per-second hz))
                                 (get-internal-real-time))))
               (when (plusp remaining)
                 (sleep (/ remaining internal-time-units-per-second))))
          finally
             (return-from sheet-standard-paint-loop))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class IMMEDIATE-REPAINTING-MIXIN.

(defclass immediate-repainting-mixin (updating-sheet-mixin)
  ((lock :initform (clim-sys:make-lock "IMMEDIATE-REPAINITING-MIXIN-LOCK")
         :reader immediate-repainiting-mixin-lock)))

;;; Backward compatibility.
(defmethod queue-repaint
    ((sheet immediate-repainting-mixin) (region region))
  (dispatch-repaint sheet region))

(defmethod dispatch-repaint ((sheet immediate-repainting-mixin) region)
  ;; Only repaint when the sheet has a mirror. Repaint directly from the mirror
  ;; to ensure, that transparent parts are rendered correctly.
  (when-let ((msheet (sheet-mirrored-ancestor sheet)))
    (setf region (sheet-repaint-region sheet region))
    (if (eq msheet sheet)
        (repaint-sheet sheet region)
        (let ((transf (sheet-delta-transformation sheet msheet)))
          (dispatch-repaint msheet (transform-region transf region))))))

(defmethod dispatch-update ((sheet immediate-repainting-mixin))
  (update-sheet sheet))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SHEET-MUTE-REPAINTING-MIXIN.

(defclass sheet-mute-repainting-mixin (updating-sheet-mixin) ())

(defmethod dispatch-repaint ((sheet sheet-mute-repainting-mixin) region)
  (declare (ignore sheet region))
  (values))

(defmethod dispatch-update ((sheet sheet-mute-repainting-mixin))
  (declare (ignore sheet))
  (values))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; No Standard.

;; as present in silica's implementation
(defclass always-repaint-background-mixin () ())

;; never repaint the background (only for speed)
(defclass never-repaint-background-mixin () ())

(defmethod handle-repaint :before ((sheet always-repaint-background-mixin) region)
  (when (typep sheet 'never-repaint-background-mixin)
    (return-from handle-repaint))
  (with-sheet-medium (medium sheet)
    (with-bounding-rectangle* (x1 y1 x2 y2)
        (region-intersection region (sheet-visible-region sheet))
      (medium-clear-area medium x1 y1 x2 y2))))

;;; Integration with region and transformation changes
(defparameter *skip-repaint-p* nil)

(defun dispatch-repaint-region (sheet
                                old-transformation old-region
                                new-transformation new-region)
  (when (and (not *skip-repaint-p*)
             (sheet-viewable-p sheet))
    (if (sheet-direct-mirror sheet)
        (dispatch-repaint sheet new-region)
        (dispatch-repaint (sheet-parent sheet)
                          (region-union
                           (rounded-bounding-rectangle
                            (transform-region old-transformation old-region))
                           (rounded-bounding-rectangle
                            (transform-region new-transformation new-region)))))))

(defmethod (setf sheet-region) :around
    (new-region (sheet standard-repainting-mixin))
  (if (repaint-process-p sheet)
      (call-next-method)
      (%dispatch-resize sheet new-region)))

(defmethod (setf sheet-transformation) :around
    (new-transformation (sheet standard-repainting-mixin))
  (if (repaint-process-p sheet)
      (call-next-method)
      (%dispatch-adjust sheet new-transformation)))

(defmethod (setf sheet-region) :around (new-region (sheet basic-sheet))
  (let ((old-region (sheet-region sheet)))
    (unless (region-equal new-region old-region)
      (let ((*skip-repaint-p* t))
        (call-next-method))
      (let ((transformation (sheet-transformation sheet)))
        (dispatch-repaint-region sheet
                                 transformation old-region
                                 transformation new-region))))
  new-region)

(defmethod (setf sheet-transformation) :around (new-transformation (sheet basic-sheet))
  (let ((old-transformation (sheet-transformation sheet)))
    (unless (transformation-equal new-transformation old-transformation)
      (let ((*skip-repaint-p* t))
        (call-next-method))
      (let ((region (sheet-region sheet)))
        (dispatch-repaint-region sheet
                                 old-transformation region
                                 new-transformation region))))
  new-transformation)

(defun %set-sheet-region-and-transformation (sheet new-region new-transformation)
  (let ((old-transformation (sheet-transformation sheet))
        (old-region (sheet-region sheet)))
    (unless (and (region-equal new-region old-region)
                 (transformation-equal new-transformation old-transformation))
      (let ((*skip-repaint-p* t))
        (setf (sheet-region sheet) new-region
              (sheet-transformation sheet) new-transformation))
      (dispatch-repaint-region sheet
                               old-transformation old-region
                               new-transformation new-region))))
