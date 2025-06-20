;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2002 Alexey Dejneka <adejneka@comail.ru>
;;;  (c) copyright 2007 Andy Hefner <ahefner@gmail.com>
;;;  (c) copyright 2021 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;  (c) copyright 2017-2025 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Macros and functions surrounding stream output with different
;;; kinds of borders and decorations.
;;;

;;; TODO:
;;;  - Define a protocol which the graph formatter can utilize to determine
;;;    where graph edges should be connected to shaped output borders.
;;;
;;;  - ** Double check default value and intent of move-cursor argument.
;;;    If I understand things right, move-cursor t for underlining is usually
;;;    the wrong thing.

;;; Question
;;;  Would it make more sense to draw borders as part of replay (with recording
;;;  off, like a displayed record), and letting them effortlessly accomodate
;;;  changes in the bounding rectangle of the contents? This would only benefit
;;;  people doing unusual things with output records. How would be determine
;;;  bounds of the border?
;;;
;;; Answer
;;;  Decorations are always relative to the enclosed output record. There are
;;;  two types decorations: borders and outlines (c.f CSS). In short the border
;;;  is part of the output record tree, while the outline does not take extra
;;;  space. To ensure that the border follows a record we recompute it on child
;;;  change. Borders are records with a bounding rectangle. -- jd 2025-06-16

(in-package "CLIM-INTERNALS")

(defclass bordered-output-record-mixin (standard-sequence-output-record)
  ((stream :reader border-stream :initarg :stream)
   (shape :reader shape :initarg :shape)
   (record :reader inner-record :initarg :inner-record)
   (drawing-options :accessor drawing-options
                    :initarg :drawing-options
                    :initform nil)
   under over))

(defgeneric make-bordered-output-record
    (stream shape record &key &allow-other-keys)
  (:documentation "Instantiates an output record of a class appropriate for the
  specified shape containing the given output record,
  and renders any decorations associated with the shape."))

(defgeneric draw-output-border-under
    (shape stream record &rest drawing-options &key &allow-other-keys)
  (:documentation
   "Draws the portion of border shape which is visible underneath the
    surrounded output"))

(defgeneric draw-output-border-over
    (shape stream record &rest drawing-options &key &allow-other-keys)
  (:documentation
   "Draws the portion of border shape which is visible above the surrounded
    output"))

;;; Keep this around just for fun, so we can list the defined border types.
(defvar *border-types* nil)

(defparameter *border-default-padding* 4)
(defparameter *border-default-radius*  7)
(defparameter *drop-shadow-default-offset* 6)

;;; Defining the border edges directly by the edges of the surrounded
;;; output record is wrong in the 'null bounding rectangle' case,
;;; occuring when the record has no chidren, or no children with
;;; non-null bounding rectangles.  Intuitively, the empty border
;;; should remain centered on the cursor.
(defmacro with-border-edges ((stream record) &body body)
  (with-gensyms (continuation)
    `(flet ((,continuation (left top right bottom)
              ,@body))
       (if (null-bounding-rectangle-p ,record)
           (multiple-value-bind (left top) (stream-cursor-position ,stream)
             (,continuation left top (1+ left) (1+ top)))
           (with-bounding-rectangle* (left top right bottom) ,record
             (,continuation left top right bottom))))))

(defmacro surrounding-output-with-border
    ((&optional (stream t)
      &rest args &key (shape :rectangle) (move-cursor t) &allow-other-keys)
     &body body)
  (declare (ignore shape move-cursor)
           #+sbcl (sb-ext:muffle-conditions sb-kernel:&optional-and-&key-in-lambda-list))
  (with-stream-designator (stream '*standard-output*)
    (with-gensyms (cont medium)
      `(flet ((,cont (,medium)
                (declare (ignore ,medium))
                ,@body))
         (invoke-surrounding-output-with-border ,stream (function ,cont) ,@args)))))


(defclass bordered-output-record (bordered-output-record-mixin) ())

(defmethod recompute-extent-for-changed-child
    ((record bordered-output-record) child x1 y1 x2 y2)
  (declare (ignore child x1 y1 x2 y2))
  (with-bounding-rectangle* (ox1 oy1 ox2 oy2) record
    (clear-output-record record)
    (%prepare-bordered-output-record record)
    (when-let ((parent (output-record-parent record)))
      (with-bounding-rectangle* (nx1 ny1 nx2 ny2) record
        (when (or (/= ox1 nx1) (/= oy1 ny1) (/= ox2 nx2) (/= oy2 ny2))
          (recompute-extent-for-changed-child parent record ox1 oy1 ox2 oy2))))))

(defun %prepare-bordered-output-record (border)
  (with-slots (under record over stream shape drawing-options) border
    (flet ((capture-border (cont)
             (with-identity-transformation (stream)
               (multiple-value-bind (cx cy) (output-record-position record)
                 (with-output-to-output-record (stream)
                   (setf (stream-cursor-position stream) (values cx cy))
                   (apply cont shape stream record drawing-options))))))
      (with-slots (under record over) border
        (setf under (capture-border #'draw-output-border-under)
              over  (capture-border #'draw-output-border-over))
        (add-output-record under  border)
        (add-output-record record border)
        (add-output-record over   border)))
    border))

(defmethod make-bordered-output-record
    (stream shape inner-record &rest drawing-options)
  (let ((border (make-instance 'bordered-output-record
                               :stream stream
                               :shape shape
                               :inner-record inner-record
                               :drawing-options drawing-options)))
    (%prepare-bordered-output-record border)
    border))


(defclass outlined-output-record (bordered-output-record-mixin) ())

(defmethod make-outlined-output-record
    (stream shape inner-record &rest drawing-options)
  (let ((border (make-instance 'outlined-output-record
                               :stream stream
                               :shape shape
                               :inner-record inner-record
                               :drawing-options drawing-options)))
    (add-output-record inner-record border)
    border))

(defmethod replay-output-record ((self outlined-output-record) stream
                                 &optional region x-offset y-offset)
  (declare (ignore region x-offset y-offset))
  (with-slots (record stream shape drawing-options) self
    ;; If, for some reason, we want to learn about the bounding rectangle of the
    ;; outline, then we capture "under" and "over" decorations and measure.
    (apply #'draw-output-border-under shape stream record drawing-options)
    (replay-output-record record stream)
    (apply #'draw-output-border-over shape stream record drawing-options)))

;;; This should have been exported by the CLIM package, otherwise you
;;; can't apply a computed list of drawing options.
(defun invoke-surrounding-output-with-border (stream cont
                                              &rest drawing-options
                                              &key (shape :rectangle)
                                                   (move-cursor t)
                                                   (outline-p nil)
                                              &allow-other-keys)
  (with-keywords-removed (drawing-options (:shape :move-cursor))
    (let ((record (apply (if outline-p
                             #'make-outlined-output-record
                             #'make-bordered-output-record)
                         stream shape
                         (with-output-to-output-record
                             (stream 'standard-sequence-output-record)
                           (funcall cont stream))
                         drawing-options)))
      (format-insert-record record stream move-cursor)
      record)))

(defmethod draw-output-border-under
    (shape stream record &rest drawing-options &key &allow-other-keys)
  (declare (ignore shape stream record drawing-options))
  (values))

(defmacro %%line-style-for-method ()
  `(or line-style
    (let ((mls (medium-line-style stream)))
      (make-line-style
       :unit      (or line-unit (line-style-unit mls))
       :thickness (or line-thickness (line-style-thickness mls))
       :cap-shape (or line-cap-shape (line-style-cap-shape mls))
       :dashes    (or line-dashes (line-style-dashes mls))))))

(defmacro %%adjusting-for-padding (&body body)
  `(let ((left   (- left   padding-left))
         (right  (+ right  padding-right))
         (top    (- top    padding-top))
         (bottom (+ bottom padding-bottom)))
    ,@body))

(defmacro %%adjusting-padding-for-line-style (&body body)
  `(let ((padding-left   (+ padding-left   (/ (or line-thickness 0) 2)))
         (padding-right  (+ padding-right  (/ (or line-thickness 0) 2)))
         (padding-top    (+ padding-top    (/ (or line-thickness 0) 2)))
         (padding-bottom (+ padding-bottom (/ (or line-thickness 0) 2))))
    ,@body))

(defmacro %define-border-type (function-name shape arglist &body body)
  (check-type arglist list)
  ;; The Franz User guide implies that &key isn't needed.
  (pushnew '&key arglist)
  (let ((line-style-args `(line-style line-unit line-thickness line-cap-shape line-dashes))
        (padding-args `((padding *border-default-padding*)
                        (padding-x padding)
                        (padding-y padding)
                        (padding-left   padding-x)
                        (padding-right  padding-x)
                        (padding-top    padding-y)
                        (padding-bottom padding-y))))
    `(progn
       (pushnew ',shape *border-types*)
       (defmethod ,function-name ((shape (eql ',shape)) stream record
                                  &rest drawing-options
                                  &key ,@line-style-args ,@padding-args
                                  &allow-other-keys)
         (with-border-edges (stream record)
           (setf line-style (%%line-style-for-method))
           (with-drawing-options (stream :line-style line-style)
             (setf line-thickness (line-style-effective-thickness line-style stream))
             (%%adjusting-padding-for-line-style
               (%%adjusting-for-padding
                 (apply (lambda (,@arglist &allow-other-keys) ,@body)
                        :stream stream :record record
                        :left left :right right :top top :bottom bottom
                        drawing-options)))))))))

(defmacro define-border-type (shape arglist &body body)
  `(%define-border-type draw-output-border-over ,shape ,arglist ,@body))

(defmacro define-border-type* (shape arglist &body body)
  `(%define-border-type draw-output-border-under ,shape ,arglist ,@body))

;;;; Standard border types
(define-border-type :rectangle (stream left top right bottom
                                       ink outline-ink filled)
  (let ((ink (or outline-ink
                 (and (not filled)
                      (or ink (medium-ink stream))))))
    (when ink
      (draw-rectangle* stream
                       left top right bottom
                       :line-style (%%line-style-for-method)
                       :ink ink
                       :filled nil))))

(define-border-type* :rectangle (stream left top right bottom
                                        background ink filled
                                        shadow
                                        (shadow-offset *drop-shadow-default-offset*))
  (when (or background filled)
    (when (and shadow shadow-offset)
      (draw-rectangle* stream
                       (+ shadow-offset left)
                       (+ shadow-offset top)
                       (+ shadow-offset right)
                       (+ shadow-offset bottom)
                       :ink shadow
                       :filled t))
    (draw-rectangle* stream
                     left top
                     right bottom
                     :ink (or background ink +background-ink+)
                     :filled t)))

(define-border-type :oval (stream left top right bottom
                                  (ink (medium-ink stream))
                                  outline-ink)
  (when ink
    (draw-oval* stream
                (/ (+ left right) 2) (/ (+  top bottom) 2)
                (/ (- right left) 2) (/ (- bottom top) 2)
                :line-style (%%line-style-for-method)
                :ink (or outline-ink ink)
                :filled nil)))

(define-border-type* :oval (stream left top right bottom
                                   background ink filled
                                   (shadow-offset *drop-shadow-default-offset*)
                                   shadow)
  (when (or filled background)
    (when shadow
      (draw-oval* stream
                  (+ shadow-offset (/ (+ left right) 2))
                  (+ shadow-offset (/ (+ top bottom) 2))
                  (/ (- right left) 2) (/ (- bottom top) 2)
                  :ink shadow
                  :filled t))
    (draw-oval* stream
                (/ (+ left right) 2) (/ (+ top bottom) 2)
                (/ (- right left) 2) (/ (- bottom top) 2)
                :ink (or background ink +background-ink+)
                :filled t)))

;;; The principle here is that we copy the record tree, change all inks in the
;;; copy to solid black and replay that into an indexed pattern with specified
;;; offset. Then we tweak the ink in the indexed pattern to the shadow ink.
(defun %compose-in! (ink stencil)
  (loop with array = (slot-value stencil 'array)
        for i from 0 below (array-total-size array)
        for stencil-ink = (argb32-to-ink (row-major-aref array i))
        for blended-ink = (compose-in ink stencil-ink)
        do (setf (row-major-aref array i) (argb32-from-ink blended-ink))
        finally (return stencil)))

;;; Generally it works, but raster backend seems to have some issues with text
;;; metrics. Moreover it tends to be slow for text. -- jd 2025-06-17
(defun compute-output-record-stencil (stream record ink)
  (declare (ignore stream))
  (compose-in ink (copy-bounding-rectangle record))
  #+not-yet
  (let ((copy (with-output-to-output-record (stream)
                (replay-output-record record stream))))
    (labels ((map-record (self)
               (when (typep self 'gs-ink-mixin)
                 (setf (graphics-state-ink self)
                       (compose-in +black+ (graphics-state-ink self))))
               (map-over-output-records #'map-record self)))
      (tree-recompute-extent copy)
      (map-record copy)
      (let ((design (make-design-from-output-record copy)))
        ;; We are not ready for this, but..
        #+ (or) (compose-in ink design)
        #- (or) (if (typep design '%rgba-pattern)
                    (%compose-in! ink design)
                    (compose-in ink design))))))

(define-border-type :drop-shadow ())
(define-border-type* :drop-shadow (stream left top
                                          (shadow-offset *drop-shadow-default-offset*)
                                          outline-ink ink shadow)
  (let* ((shadow-ink (or shadow (compose-in
                                 (or outline-ink ink *foreground-ink*)
                                 (make-opacity .5))))
         (design (compute-output-record-stencil stream record shadow-ink)))
    (with-translation (stream shadow-offset shadow-offset)
     (if (patternp design)
         (draw-pattern* stream design left top)
         (draw-design stream (compositum-mask design) :ink (compositum-ink design))))))

(macrolet ((define-shape (shape () &body body)
             `(define-border-type ,shape (stream record (ink (medium-ink stream)))
                (labels ((augment (record)
                           (typecase record
                             ((or text-displayed-output-record draw-text-output-record)
                              ,@body)
                             (updating-output-record nil)
                             (compound-output-record
                              (map nil #'augment (output-record-children record))))))
                  (map nil #'augment (output-record-children record))))))
  (define-shape :underline ()
    (with-bounding-rectangle* (left nil right bottom) record
      (draw-line* stream left bottom right bottom :ink ink)))
  (define-shape :crossout ()
    (with-bounding-rectangle* (left top right bottom :center-y middle) record
      (draw-line* stream left middle right middle :ink ink))))

(define-border-type :inset (stream left top right bottom)
  (let ((dark  *3d-dark-color*)
        (light *3d-light-color*))
    (flet ((draw (left-edge right-edge bottom-edge top-edge light dark)
             (draw-line* stream left-edge bottom-edge left-edge top-edge
                         :ink dark)
             (draw-line* stream left-edge top-edge right-edge top-edge
                         :ink dark)
             (draw-line* stream right-edge bottom-edge right-edge top-edge
                         :ink light)
             (draw-line* stream left-edge bottom-edge right-edge bottom-edge
                         :ink light)))
      (draw left right bottom top light dark)
      (draw (1+ left) (1- right) (1- bottom) (1+ top) light dark))))

(define-border-type* :inset (stream left top right bottom
                                    filled shadow shadow-offset ink background)
  (when (or filled background)
    (when (and shadow shadow-offset)
      (draw-rectangle* stream
                       (+ shadow-offset left)
                       (+ shadow-offset top)
                       (+ shadow-offset right)
                       (+ shadow-offset bottom)
                       :filled t :ink shadow))
    (draw-rectangle* stream left top right bottom
                     :filled t
                     :ink (or background ink +background-ink+))))

;;; Padding defaults to radius. I'm not sure if this is right, but it
;;; lets you do things like forcing the radius on one side to zero,
;;; flattening that side, and stopping the edge from jamming against
;;; the output (saving you the trouble of having to manually hack the
;;; padding on one side to compensate). If someone can think of a
;;; better approach to defaulting the radius and padding arguments, do
;;; share.
(define-border-type :rounded (stream left top right bottom
                                     (radius *border-default-radius*)
                                     (radius-x radius)
                                     (radius-y radius)
                                     (radius-left   radius-x)
                                     (radius-right  radius-x)
                                     (radius-top    radius-y)
                                     (radius-bottom radius-y)
                                     ink
                                     filled
                                     outline-ink)
  (let ((ink (or outline-ink
                 (and (not filled) (or ink +foreground-ink+)))))
    (when ink
      (draw-rounded-rectangle* stream left top right bottom
                               :radius-left   radius-left   ;padding-left
                               :radius-right  radius-right  ;padding-right
                               :radius-top    radius-top    ;padding-top
                               :radius-bottom radius-bottom ;padding-bottom
                               :ink ink
                               :filled nil
                               :line-style (%%line-style-for-method)))))

(define-border-type* :rounded (stream left top right bottom
                                      (radius *border-default-radius*)
                                      (radius-x radius)
                                      (radius-y radius)
                                      (radius-left   radius-x)
                                      (radius-right  radius-x)
                                      (radius-top    radius-y)
                                      (radius-bottom radius-y)
                                      ink
                                      filled
                                      background
                                      shadow
                                      (shadow-offset *drop-shadow-default-offset*))
  (when (or filled background)
    (when (and shadow shadow-offset)
      (draw-rounded-rectangle* stream
                               (+ left shadow-offset)
                               (+ top shadow-offset)
                               (+ shadow-offset right)
                               (+ shadow-offset bottom)
                               :radius-left radius-left
                               :radius-right radius-right
                               :radius-top radius-top
                               :radius-bottom radius-bottom
                               :ink shadow
                               :filled t))
    (let ((ink (or background ink +background-ink+)))
      (draw-rounded-rectangle* stream left top right bottom
                               :radius-left radius-left
                               :radius-right radius-right
                               :radius-top radius-top
                               :radius-bottom radius-bottom
                               :ink ink
                               :filled t))))

(define-border-type :ellipse (stream left top right bottom
                                     ink outline-ink filled
                                     circle
                                     min-radius
                                     (min-radius-x min-radius)
                                     (min-radius-y min-radius))
    (let ((ink (or outline-ink (and (not filled)
                                    (or ink +foreground-ink+)))))
      (when ink
        (let* ((cx (/ (+ right left) 2))
               (cy (/ (+ top bottom) 2))
               (radius-x (- right  cx))
               (radius-y (- bottom cy))
               (radius-x (if circle
                             (sqrt (+ (* radius-x radius-x)
                                      (* radius-y radius-y)))
                             radius-x))
               (radius-y (if circle radius-x radius-y))
               (fx (/ radius-x (cos (/ pi 4))))
               (fy (/ radius-y (sin (/ pi 4))))
               (fx (max fx (or min-radius-x 0)))
               (fy (max fy (or min-radius-y 0))))
          (draw-ellipse* stream cx cy fx 0 0 fy :filled nil :ink ink)))))

(define-border-type* :ellipse (stream left top right bottom
                                      ink background filled
                                      circle
                                      min-radius
                                      shadow
                                      (shadow-offset *drop-shadow-default-offset*)
                                      (min-radius-x min-radius)
                                      (min-radius-y min-radius))
  (let ((ink (or background (and filled (or ink +background-ink+)))))
    (when ink
      (let* ((cx (/ (+ right left) 2))
             (cy (/ (+ top bottom) 2))
             (radius-x (- right  cx))
             (radius-y (- bottom cy))
             (radius-x (if circle
                           (sqrt (+ (* radius-x radius-x)
                                    (* radius-y radius-y)))
                           radius-x))
             (radius-y (if circle radius-x radius-y))
             (fx (/ radius-x (cos (/ pi 4))))
             (fy (/ radius-y (sin (/ pi 4))))
             (fx (max fx (or min-radius-x 0)))
             (fy (max fy (or min-radius-y 0))) )
        (when (and shadow shadow-offset)
          (draw-ellipse* stream (+ cx shadow-offset) (+ cy shadow-offset)
                         fx 0 0 fy :filled t :ink shadow))
        (draw-ellipse* stream cx cy fx 0 0 fy
                       :filled t :ink ink)))))


;;; Support for highlighting.

(defmethod replay-output-record :after ((record basic-output-record) stream
                                         &optional region x-offset y-offset)
  (declare (ignore region x-offset y-offset))
  (when (properties record :highlight)
    (highlight-output-record record stream :highlight)))

;;; Default OUTPUT-RECORD

;;; FIXME this should be covered by constructing the output record for the
;;; outline computing the region region from that. In other words introduce
;;; outline vs border in CLIM II. -- jd 2025-12-16
(defun highlight-repaint-region (record)
  ;; We can't "just" draw-rectangle :filled nil because the path lines
  ;; rounding may get outside the bounding rectangle. -- jd 2019-02-01
  (multiple-value-bind (x1 y1 x2 y2) (bounding-rectangle* record)
    (if (or (> (1+ x1) (1- x2))
            (> (1+ y1) (1- y2)))
        (copy-bounding-rectangle record)
        (region-difference
         (copy-bounding-rectangle record)
         (make-rectangle* (1+ x1) (1+ y1) (1- x2) (1- y2))))))

(defmethod highlight-output-record
    ((record basic-output-record) stream state)
  (cond
    ((stream-recording-p stream)
     (ecase state
       (:highlight
        (unless (properties record :highlight)
          (let ((design (highlight-repaint-region record)))
            (setf (properties record :highlight) design)
            (dispatch-repaint stream design))))
       (:unhighlight
        (when-let ((design (properties record :highlight)))
          (remove-properties record :highlight)
          (dispatch-repaint stream design)))))
    ((stream-drawing-p stream)
     (ecase state
       (:highlight
        (let ((design (or (properties record :highlight)
                          (highlight-repaint-region record))))
          (with-identity-transformation (stream)
            (draw-design stream design :ink +foreground-ink+))))
       (:unhighlight
        nil)))))

;;; BORDERED-OUTPUT-RECORD
(defmethod highlight-output-record
    ((record bordered-output-record) stream state)
  (format *trace-output* "b-o-r ~A ~A ~A~%" record stream state)
  (call-next-method))

(defgeneric highlight-output-record-tree (record stream state))

(defmethod highlight-output-record-tree (record stream state)
  (declare (ignore record stream state))
  (values))

(defmethod highlight-output-record-tree ((record compound-output-record) stream state)
  (map-over-output-records
   (lambda (record)
     (highlight-output-record-tree record stream state))
   record))

(defmethod highlight-output-record-tree ((record displayed-output-record) stream state)
  (highlight-output-record record stream state))

#+ (or) ;; certainly interesting, but does it belong /here/? -- jd
(defmethod highlight-output-record ((record standard-presentation) stream state)
  (map-over-output-records
   (lambda (child)
     (highlight-output-record child stream state))
   record))

;;; Suppress highlighting of the border decoration itself:
(defmethod highlight-output-record-tree
    ((record bordered-output-record) stream state)
  (highlight-output-record-tree (slot-value record 'record) stream state))

;;;; Highlighting of bordered output records
(defclass highlighting-bordered-output-record (bordered-output-record)
  ((original-drawing-options :initarg :drawing-options
                             :reader original-drawing-options
                             :documentation "Preserves unmodified drawing-options which may be changed during highlight.")))

(defmethod highlight-output-record-tree
    ((record highlighting-bordered-output-record)
     stream state)
  ;; Was this border created with the required options for highlighting?
  (if (and (member state '(:highlight :unhighlight))
           (or (getf (drawing-options record) :highlight-background)
               (getf (drawing-options record) :highlight-outline)))
      (highlight-output-record record stream state)
      (call-next-method)))

(defmethod highlight-output-record
    ((record highlighting-bordered-output-record) stream state)
  (unless (stream-recording-p stream)
    (return-from highlight-output-record (call-next-method)))
  (let ((drawing-options (drawing-options record)))
    (destructuring-bind (&key background
                              outline-ink
                              highlight-background
                              highlight-outline
                         &allow-other-keys)
        drawing-options
      (if (and (member state '(:highlight :unhighlight))
               (or highlight-background highlight-outline))
          (flet ((redraw (new-drawing-options)
                   (setf (drawing-options record) new-drawing-options)
                   (clear-output-record record)
                   (%prepare-bordered-output-record record)
                   ;; Great, this again..
                   (dispatch-repaint stream record)))
            (ecase state
              (:highlight
               (with-keywords-removed (drawing-options (:background :outline-ink))
                 (redraw
                  (list* :background
                         (or (and (eql t highlight-background)
                                  (highlight-shade
                                   (or background
                                       (getf drawing-options :ink)
                                       +background-ink+)))
                             highlight-background
                             background)
                         :outline-ink
                         (or (and (eql t highlight-outline)
                                  (highlight-shade
                                   (or outline-ink
                                       (getf drawing-options :ink)
                                       +foreground-ink+)))
                             highlight-outline
                             outline-ink)
                         drawing-options))))
              (:unhighlight (redraw (original-drawing-options record)))))
          (call-next-method)))))

(defmacro define-default-highlighting-method (shape)
  `(defmethod make-bordered-output-record
       (stream (shape (eql ,shape)) inner-record &rest drawing-options)
     (let ((border (make-instance 'highlighting-bordered-output-record
                                  :stream stream
                                  :shape shape
                                  :drawing-options drawing-options
                                  :inner-record inner-record)))
       (%prepare-bordered-output-record border))))

(define-default-highlighting-method :rectangle)
(define-default-highlighting-method :oval)
(define-default-highlighting-method :drop-shadow)
(define-default-highlighting-method :rounded)
(define-default-highlighting-method :ellipse)
