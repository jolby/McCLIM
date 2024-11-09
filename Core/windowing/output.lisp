;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 1998-2000 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) Copyright 2014 by Robert Strandh <robert.strandh@gmail.com>
;;;  (c) Copyright 2024 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;

(in-package #:clim-internals)

(defclass standard-sheet-output-mixin ()
  ())

(defclass sheet-mute-output-mixin ()
  ())

(defclass sheet-with-medium-mixin ()
  ((medium :initform nil
           :reader sheet-medium
           :accessor %sheet-medium)))

(defmacro with-sheet-medium ((medium sheet) &body body)
  (check-type medium symbol)
  (let ((fn (gensym)))
    `(flet ((,fn (,medium)
              ,(declare-ignorable-form* medium)
              ,@body))
       (invoke-with-sheet-medium (function ,fn) ,sheet))))

(defmethod invoke-with-sheet-medium
    (continuation (sheet sheet-with-medium-mixin))
  (if-let ((sheet-medium (sheet-medium sheet)))
    (funcall continuation sheet-medium)
    (when-let ((port (port sheet)))
      (let ((new-medium (allocate-medium port sheet)))
        (unwind-protect
             (progn
               (engraft-medium new-medium port sheet)
               (setf (%sheet-medium sheet) new-medium)
               (funcall continuation new-medium))
          (setf (%sheet-medium sheet) nil)
          (degraft-medium new-medium port sheet)
          (deallocate-medium port new-medium))))))

;;; The purpose of this macro is not clearly spelled out in the specification.
;;; This macro is necessary when we want to use a medium before the sheet is
;;; fully grafted. For example we may want to call COMPOSE-SPACE in MAKE-PANE
;;; to determine the viewport size in the scroller pane. -- jd 2023-09-08
;;;
;;; The specification is not clear whether the medium argument must be a
;;; symbol or not. We are taking a DWIM approach and when it is not a symbol
;;; then we provide a gensym variable and evalute body as is.
(defmacro with-sheet-medium-bound ((sheet medium) &body body)
  (let ((fn (gensym))
        (medium-var (if (symbolp medium) medium (gensym))))
    (once-only (sheet)
      `(flet ((,fn (,medium-var)
                ,(declare-ignorable-form* medium-var)
                ,@body))
         (invoke-with-sheet-medium-bound (function ,fn) ,medium ,sheet)))))

(defmethod invoke-with-sheet-medium-bound
    (continuation medium (sheet sheet-with-medium-mixin))
  (cond ((sheet-medium sheet)
         (funcall continuation (sheet-medium sheet)))
        ((null medium)
         (with-sheet-medium (medium sheet)
           (funcall continuation medium)))
        ((mediump medium)
         (setf (%sheet-medium sheet) medium)
         (engraft-medium medium (port medium) sheet)
         (unwind-protect (funcall continuation medium)
           (setf (%sheet-medium sheet) nil)
           (degraft-medium medium (port medium) sheet)))
        (t (error "~s is not a medium." medium))))


;;; Trampolines

(macrolet ((frob (fn &rest args)
             `(defmethod ,fn ,(substitute '(sheet sheet-with-medium-mixin)
                               'medium
                               args)
                (with-sheet-medium (medium sheet)
                  ,(if (symbolp fn)
                       `(,fn ,@args)
                       `(funcall #',fn ,@args))))))
  (frob medium-foreground medium)
  (frob medium-background medium)
  (frob (setf medium-foreground) design medium)
  (frob (setf medium-background) design medium)
  (frob medium-ink medium)
  (frob (setf medium-ink) design medium)
  (frob medium-transformation medium)
  (frob (setf medium-transformation) transformation medium)
  (frob medium-clipping-region medium)
  (frob (setf medium-clipping-region) region medium)
  (frob medium-line-style medium)
  (frob (setf medium-line-style) line-style medium)
  (frob medium-default-text-style medium)
  (frob (setf medium-default-text-style) text-style medium)
  (frob medium-text-style medium)
  (frob (setf medium-text-style) text-style medium)
  (frob medium-line-direction medium)
  (frob (setf medium-line-direction) line-direction medium)
  (frob medium-page-direction medium)
  (frob (setf medium-page-direction) page-direction medium)
  (frob medium-current-text-style medium)
  (frob medium-merged-text-style medium)
  (frob medium-beep medium)
  (frob medium-buffering-output-p medium)
  (frob medium-miter-limit medium))

(defmethod text-bounding-rectangle* ((sheet sheet-with-medium-mixin) string &rest args)
  (with-sheet-medium (medium sheet)
    (apply #'text-bounding-rectangle* medium string args)))

(defmethod invoke-with-output-buffered
    ((sheet sheet-with-medium-mixin) continuation &optional (buffered-p t))
  (with-sheet-medium (medium sheet)
    (invoke-with-output-buffered medium continuation buffered-p)))

(defmethod text-size ((sheet sheet) string &rest more)
  (with-sheet-medium (medium sheet)
    (apply #'text-size medium string more)))

(defmethod text-style-ascent (ts (sheet sheet))
  (with-sheet-medium (medium sheet)
    (text-style-ascent ts medium)))

(defmethod text-style-descent (ts (sheet sheet))
  (with-sheet-medium (medium sheet)
    (text-style-descent ts medium)))

(defmethod text-style-height (ts (sheet sheet))
  (with-sheet-medium (medium sheet)
    (text-style-height ts medium)))

(defmethod text-style-width (ts (sheet sheet))
  (with-sheet-medium (medium sheet)
    (text-style-width ts medium)))



(defclass temporary-medium-sheet-output-mixin (sheet-with-medium-mixin)
  ())

(defclass permanent-medium-sheet-output-mixin (sheet-with-medium-mixin)
  ())

(defmethod note-sheet-grafted-internal :after (port (sheet permanent-medium-sheet-output-mixin))
  (let ((medium (allocate-medium port sheet)))
    (setf (%sheet-medium sheet) medium)
    (engraft-medium medium port sheet)))

(defmethod note-sheet-degrafted-internal :after (port (sheet permanent-medium-sheet-output-mixin))
  (let ((medium (%sheet-medium sheet)))
    (setf (%sheet-medium sheet) nil)
    (degraft-medium medium port sheet)
    (deallocate-medium port medium)))

(defmethod invoke-with-drawing-options ((self sheet) cont &rest opts)
  (apply #'do-graphics-with-options-internal self cont opts))

(defmethod invoke-with-clipping-region ((self sheet) cont region)
  (with-sheet-medium (medium self)
    (invoke-with-clipping-region medium cont region)))

(defmethod invoke-with-identity-transformation ((self sheet) cont)
  (with-sheet-medium (medium self)
    (invoke-with-identity-transformation medium cont)))


;;; 12 Graphics
(defmacro define-drawing-function ((name sheet &rest position-args)
                                   extra-keys &body body)
  (let ((medium-options (gensym)))
    `(defun ,name (,sheet ,@position-args
                   &rest ,medium-options &key ,@extra-keys &allow-other-keys)
       (with-stream-designator (,sheet *standard-output*)
         (with-drawing-options* (,sheet ,medium-options)
           ,@body)))))

(define-drawing-function (draw-point sheet point) ()
  (multiple-value-bind (x y) (point-position point)
    (medium-draw-point* sheet x y)))

(define-drawing-function (draw-point* sheet x y) ()
  (medium-draw-point* sheet x y))

(define-drawing-function (draw-points sheet point-seq) ()
  (medium-draw-points* sheet (expand-point-seq point-seq)))

(define-drawing-function (draw-points* sheet coord-seq) ()
  (medium-draw-points* sheet coord-seq))

(define-drawing-function (draw-line sheet point1 point2) ()
  (multiple-value-bind (x1 y1) (point-position point1)
    (multiple-value-bind (x2 y2) (point-position point2)
      (medium-draw-line* sheet x1 y1 x2 y2))))

(define-drawing-function (draw-line* sheet x1 y1 x2 y2) ()
  (medium-draw-line* sheet x1 y1 x2 y2))

(define-drawing-function (draw-lines sheet point-seq) ()
  (medium-draw-lines* sheet (expand-point-seq point-seq)))

(define-drawing-function (draw-lines* sheet coord-seq) ()
  (medium-draw-lines* sheet coord-seq))

(define-drawing-function (draw-polygon sheet point-seq)
    ((filled t)
     (closed t))
  (medium-draw-polygon* sheet (expand-point-seq point-seq) closed filled))

(define-drawing-function (draw-polygon* sheet coord-seq)
    ((filled t)
     (closed t))
  (medium-draw-polygon* sheet coord-seq closed filled))

(define-drawing-function (draw-bezigon sheet point-seq)
    ((filled t)
     (closed t))
  (medium-draw-bezigon* sheet (expand-point-seq point-seq) closed filled))

(define-drawing-function (draw-bezigon* sheet coord-seq)
    ((filled t)
     (closed t))
  (medium-draw-bezigon* sheet coord-seq closed filled))

(define-drawing-function (draw-rectangle sheet point1 point2)
    ((filled t))
  (multiple-value-bind (x1 y1) (point-position point1)
    (multiple-value-bind (x2 y2) (point-position point2)
      (medium-draw-rectangle* sheet x1 y1 x2 y2 filled))))

(define-drawing-function (draw-rectangle* sheet x1 y1 x2 y2)
    ((filled t))
  (medium-draw-rectangle* sheet x1 y1 x2 y2 filled))

(define-drawing-function (draw-rectangles sheet points)
    ((filled t))
  (loop for point in points
        nconcing (multiple-value-list (point-position point))
          into position-seq
        finally (medium-draw-rectangles* sheet position-seq filled)))

(define-drawing-function (draw-rectangles* sheet position-seq)
    ((filled t))
  (medium-draw-rectangles* sheet position-seq filled))

(define-drawing-function (draw-triangle sheet p1 p2 p3)
    ((filled t))
  (medium-draw-polygon* sheet (expand-point-seq (list p1 p2 p3)) t filled))

(define-drawing-function (draw-triangle* sheet x1 y1 x2 y2 x3 y3)
    ((filled t))
  (medium-draw-polygon* sheet (list x1 y1 x2 y2 x3 y3) t filled))

(define-drawing-function (draw-ellipse sheet center-point
                                       radius-1-dx radius-1-dy radius-2-dx radius-2-dy)
    ((filled t)
     (start-angle 0.0)
     (end-angle (* 2.0 pi)))
  (multiple-value-setq (start-angle end-angle)
    (normalize-angle* start-angle end-angle))
  (multiple-value-bind (center-x center-y) (point-position center-point)
    (medium-draw-ellipse* sheet
                          center-x center-y
                          radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                          start-angle end-angle filled)))

(define-drawing-function (draw-ellipse* sheet center-x center-y
                                        radius-1-dx radius-1-dy radius-2-dx radius-2-dy)
    ((filled t)
     (start-angle 0.0)
     (end-angle (* 2.0 pi)))
  (medium-draw-ellipse* sheet
                        center-x center-y
                        radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                        start-angle end-angle filled))

(define-drawing-function (draw-circle sheet center-point radius)
    ((filled t)
     (start-angle 0.0)
     (end-angle (* 2.0 pi)))
  (multiple-value-bind (center-x center-y) (point-position center-point)
    (medium-draw-ellipse* sheet
                          center-x center-y
                          radius 0 0 radius
                          start-angle end-angle filled)))

(define-drawing-function (draw-circle* sheet center-x center-y radius)
    ((filled t)
     (start-angle 0.0)
     (end-angle (* 2.0 pi)))
  (medium-draw-ellipse* sheet
                        center-x center-y
                        radius 0 0 radius
                        start-angle end-angle filled))

(define-drawing-function (draw-text sheet string point)
    ((start 0)
     (end nil)
     (align-x :left)
     (align-y :baseline)
     (toward-point nil toward-point-p)
     transform-glyphs)
  (multiple-value-bind (x y) (point-position point)
    (multiple-value-bind (toward-x toward-y)
        (if toward-point-p
            (point-position toward-point)
            (values (1+ x) y))
      (medium-draw-text* sheet string x y
                         start end
                         align-x align-y
                         toward-x toward-y transform-glyphs))))

(define-drawing-function (draw-text* sheet string x y)
    ((start 0)
     (end nil)
     (align-x :left)
     (align-y :baseline)
     (toward-x (1+ x))
     (toward-y y)
     transform-glyphs)
  (medium-draw-text* sheet string x y
                     start end
                     align-x align-y
                     toward-x toward-y transform-glyphs))

(define-drawing-function (draw-pattern* sheet pattern x y)
    ()
  (check-type pattern pattern)
  (medium-draw-pattern* sheet pattern x y))

(defun draw-arrow (sheet point-1 point-2
                   &rest drawing-options
                   &key (to-head t) from-head (head-length 10) (head-width 5)
                        (head-filled nil) angle
                   &allow-other-keys)
  (declare (ignore to-head from-head head-length head-width head-filled angle))
  (multiple-value-bind (x1 y1) (point-position point-1)
    (multiple-value-bind (x2 y2) (point-position point-2)
      (apply #'draw-arrow* sheet x1 y1 x2 y2 drawing-options))))

(defun draw-arrow* (sheet x1 y1 x2 y2
                    &rest drawing-options
                    &key (to-head t) from-head (head-length 10) (head-width 5)
                         (head-filled nil) angle
                    &allow-other-keys)
  (with-stream-designator (sheet *standard-output*)
    (with-drawing-options* (sheet drawing-options)
      (with-translation (sheet x2 y2)
        (unless angle
          (let ((dx (- x1 x2))
                (dy (- y1 y2)))
            (if (and (zerop dx)
                     (zerop dy))
                (setf angle 0.0)
                (setf angle (atan* dx dy)))))
        (with-rotation (sheet angle)
          (let* ((end 0.0)
                 (start (sqrt (+ (expt (- x2 x1) 2)
                                 (expt (- y2 y1) 2))))
                 (p end)
                 (q start)
                 (line-style (medium-line-style sheet))
                 (thickness (line-style-effective-thickness line-style sheet))
                 (width/2 (/ head-width 2))
                 (a (atan (/ width/2 head-length)))
                 (offset (if (and head-length (not (zerop head-length)))
                             (/ thickness (* 2 (sin a )))
                             0.0))
                 (tip-to-peak (+ head-length
                                 offset
                                 (- (* thickness 0.5 (sin a)))))) ;; okay, a guess..
            (when (not head-filled)
              (when to-head   (incf p offset))
              (when from-head (decf q offset)))
            (if (and to-head
                     from-head
                     (< (abs (- start end)) (* 2 tip-to-peak)))
                (let ((width (* 0.5 (+ head-width thickness)
                                (/ (abs (- start end))
                                   (* 2 tip-to-peak)) )))
                  (draw-polygon* sheet
                                 (list end 0
                                       (/ start 2) width
                                       start 0
                                       (/ start 2) (- width))
                                 :filled head-filled
                                 :line-thickness 0))
                (progn
                  (when to-head
                    (draw-polygon* sheet
                                   (list (+ p head-length) (- width/2)
                                         p 0
                                         (+ p head-length) width/2)
                                   :filled head-filled
                                   :closed nil))
                  (when from-head
                    (draw-polygon* sheet
                                   (list (- q head-length) (- width/2)
                                         q 0
                                         (- q head-length) width/2)
                                   :filled head-filled
                                   :closed nil))

                  (unless (< q p)
                    (when head-filled
                      (when to-head   (incf p offset))
                      (when from-head (decf q offset)))
                    (draw-line* sheet q 0 p 0))))))))))

(defun draw-oval (sheet center-pt x-radius y-radius
                  &rest drawing-options
                  &key (filled t) &allow-other-keys)
  (declare (ignore filled))
  (multiple-value-bind (x1 y1) (point-position center-pt)
    (apply #'draw-oval* sheet x1 y1 x-radius y-radius drawing-options)))

(defun draw-oval* (sheet center-x center-y x-radius y-radius
                   &rest drawing-options
                   &key (filled t) &allow-other-keys)
  (check-type x-radius (real 0))
  (check-type y-radius (real 0))
  (with-stream-designator (sheet *standard-output*)
    (with-drawing-options* (sheet drawing-options)
      (if (or (coordinate= x-radius 0) (coordinate= y-radius 0))
          (draw-circle* sheet center-x center-y (max x-radius y-radius)
                        :filled filled)
          (if (coordinate<= y-radius x-radius)
              (let ((x1 (- center-x x-radius)) (x2 (+ center-x x-radius))
                    (y1 (- center-y y-radius)) (y2 (+ center-y y-radius)))
                (if filled
                    ;; Kludge coordinates, sometimes due to rounding the
                    ;; lines don't connect.
                    (draw-rectangle* sheet (floor x1) y1 (ceiling x2) y2)
                    (draw-lines* sheet (list (floor x1) y1 (ceiling x2) y1
                                             (floor x1) y2 (ceiling x2) y2)))
                (draw-circle* sheet x1 center-y y-radius
                              :filled filled
                              :start-angle (* pi 0.5)
                              :end-angle (* pi 1.5))
                (draw-circle* sheet x2 center-y y-radius
                              :filled filled
                              :start-angle (* pi 1.5)
                              :end-angle (* pi 2.5)))
              (with-rotation (sheet (/ pi 2) (make-point center-x center-y))
                (draw-oval* sheet center-x center-y y-radius x-radius
                            :filled filled)) )))))


;;; Generic graphic operation methods

(defmacro def-sheet-trampoline (name (&rest args))
  (with-gensyms (stream medium)
    `(defmethod ,name ((,stream sheet) ,@args)
       (with-sheet-medium (,medium ,stream)
         (,name ,medium ,@args)))))

(defmacro def-graphic-op (name (&rest args))
  (let ((method-name (symbol-concat '#:medium- name '*)))
    `(eval-when (:execute :load-toplevel :compile-toplevel)
       (def-sheet-trampoline ,method-name ,args))))

(def-graphic-op draw-point (x y))
(def-graphic-op draw-points (coord-seq))
(def-graphic-op draw-line (x1 y1 x2 y2))
(def-graphic-op draw-lines (coord-seq))
(def-graphic-op draw-polygon (coord-seq closed filled))
(def-graphic-op draw-bezigon (coord-seq closed filled))
(def-graphic-op draw-rectangle (left top right bottom filled))
(def-graphic-op draw-rectangles (position-seq filled))
(def-graphic-op draw-ellipse (center-x center-y
                                  radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                                  start-angle end-angle filled))
(def-graphic-op draw-circle (center-x center-y radius start-angle end-angle filled))
(def-graphic-op draw-text (string x y
                               start end
                               align-x align-y
                               toward-x toward-y transform-glyphs))
(def-graphic-op draw-pattern (pattern x y))

(def-sheet-trampoline medium-clear-area (left top right bottom))
(def-sheet-trampoline medium-finish-output ())
(def-sheet-trampoline medium-force-output ())
(def-sheet-trampoline medium-beep ())

(defmethod medium-copy-area ((from-drawable sheet) fx fy w h (to-drawable sheet) tx ty)
  (with-sheet-medium (from-drawable from-drawable)
    (with-sheet-medium (to-drawable to-drawable)
      (medium-copy-area from-drawable fx fy w h to-drawable tx ty))))

(defmethod medium-copy-area ((from-drawable sheet) fx fy w h to-drawable tx ty)
  (with-sheet-medium (from-drawable from-drawable)
    (medium-copy-area from-drawable fx fy w h to-drawable tx ty)))

(defmethod medium-copy-area (from-drawable fx fy w h (to-drawable sheet) tx ty)
  (with-sheet-medium (to-drawable to-drawable)
    (medium-copy-area from-drawable fx fy w h to-drawable tx ty)))

(defmethod invoke-with-output-to-pixmap ((sheet sheet) cont &key width height)
  (with-sheet-medium (medium sheet)
    (invoke-with-output-to-pixmap medium cont :width width :height height)))

(defun draw-rounded-rectangle* (sheet x1 y1 x2 y2
                                      &rest args &key
                                      (radius 7)
                                      (radius-x radius)
                                      (radius-y radius)
                                      (radius-left  radius-x)
                                      (radius-right radius-x)
                                      (radius-top    radius-y)
                                      (radius-bottom radius-y)
                                      filled &allow-other-keys)
  "Draw a rectangle with rounded corners"
  (apply #'invoke-with-drawing-options sheet
    (lambda (medium)
      (declare (ignore medium))
      (let ((medium sheet))
        (if (not (and (>= (- x2 x1) (* 2 radius-x))
                      (>= (- y2 y1) (* 2 radius-y))))
            (draw-rectangle* medium x1 y1 x2 y2)
            (with-grown-rectangle* ((ix1 iy1 ix2 iy2) (x1 y1 x2 y2)
                                    :radius-left   (- radius-left)
                                    :radius-right  (- radius-right)
                                    :radius-top    (- radius-top)
                                    :radius-bottom (- radius-bottom))
              (let ((zl (zerop radius-left))
                    (zr (zerop radius-right))
                    (zt (zerop radius-top))
                    (zb (zerop radius-bottom)))
                (if filled
                    (progn              ; Filled
                      (unless (or zl zt)
                        (draw-ellipse* medium
                                       ix1 iy1 radius-left
                                       0 0 radius-top
                                       :filled t))
                      (unless (or zr zt)
                        (draw-ellipse* medium
                                       ix2 iy1 radius-right
                                       0 0 radius-top
                                       :filled t))
                      (unless (or zl zb)
                        (draw-ellipse* medium
                                       ix1 iy2 radius-left
                                       0 0 radius-bottom
                                       :filled t))
                      (unless (or zr zb)
                        (draw-ellipse* medium
                                       ix2 iy2 radius-right
                                       0 0 radius-bottom
                                       :filled t))
                      (draw-rectangle* medium x1 iy1 x2 iy2 :filled t)
                      (draw-rectangle* medium ix1 y1 ix2 iy1 :filled t)
                      (draw-rectangle* medium ix1 iy2 ix2 y2 :filled t))
                    (progn              ; Unfilled
                      (unless (or zl zt)
                        (draw-ellipse* medium
                                       ix1 iy1 (- radius-left)
                                       0 0 (- radius-top)
                                       :start-angle (/ pi 2) :end-angle pi
                                       :filled nil))
                      (unless (or zr zt)
                        (draw-ellipse* medium
                                       ix2 iy1 (- radius-right)
                                       0 0 (- radius-top)
                                       :start-angle 0 :end-angle (/ pi 2)
                                       :filled nil))
                      (unless (or zl zb)
                        (draw-ellipse* medium
                                       ix1 iy2 (- radius-left)
                                       0 0 (- radius-bottom)
                                       :start-angle pi :end-angle (* 3/2 pi)
                                       :filled nil))
                      (unless (or zr zb)
                        (draw-ellipse* medium
                                       ix2 iy2 (- radius-right)
                                       0 0 (- radius-bottom)
                                       :start-angle (* 3/2 pi)
                                       :filled nil))
                      (labels ((fx (y p x1a x2a x1b x2b)
                                 (draw-line* medium
                                             (if p x1a x1b) y (if p x2a x2b) y))
                               (fy (x p y1a y2a y1b y2b)
                                 (draw-line* medium
                                             x (if p y1a y1b) x (if p y2a y2b))))
                        (fx y1 zt x1 x2 ix1 ix2)
                        (fy x1 zl y1 y2 iy1 iy2)
                        (fx y2 zb x1 x2 ix1 ix2)
                        (fy x2 zr y1 y2 iy1 iy2)))))))))
   (with-keywords-removed (args '(:radius :radius-x :radius-y
                                  :radius-left :radius-right
                                  :radius-top  :radius-bottom))
     args)))
