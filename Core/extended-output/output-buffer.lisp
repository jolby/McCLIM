;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2023 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; The implementation of displaying and drawing of the "text" buffer. Here we
;;; implement things like the text direction, margins and line wrapping. This is
;;; a common abstraction used by SEOS and Gadgets. We take a loose definition of
;;; the word "text" to mean "a sequence of things" (not necessarily a string).

(in-package #:climi)

(deftype h-direction () `(member :left-to-right :right-to-left))
(deftype v-direction () `(member :top-to-bottom :bottom-to-top))
(deftype *-direction () `(or h-direction v-direction))

(defvar +default-margins+
  `(:left   (:absolute 5)
    :top    (:absolute 5)
    :right  (:relative 5)
    :bottom (:relative 5)))

(defclass standard-page-layout ()
  (;; Margins are used to compute the page region.
   (sheet :initarg :sheet :reader layout-sheet :type sheet)
   (margins :initarg :margins :reader layout-text-margins :type margin-spec)
   (last-viewport :initform +nowhere+ :accessor layout-last-viewport)
   ;; The page is characterized its region, directions and overflow policy.
   (page-region :initarg :page-region :accessor layout-page-region)
   (line-direction :initarg :line-direction :accessor layout-line-direction)
   (page-direction :initarg :page-direction :accessor layout-page-direction)
   (eol-action :initarg :end-of-line-action :accessor layout-end-of-line-action)
   (eop-action :initarg :end-of-page-action :accessor layout-end-of-page-action)
   (vspace :initarg :vertical-spacing :accessor layout-vertical-spacing)
   (hspace :initarg :horizontal-spacing :accessor layout-horizontal-spacing))
  (:default-initargs :page-region (make-bounding-rectangle 0 0 100 100)))

(defmethod shared-initialize :after ((instance standard-page-layout)
                                     slot-names &key text-margins text-margin)
  (declare (ignore slot-names))
  (let* ((right-margin (and text-margin `(:right (:absolute ,text-margin))))
         (defaults (normalize-margin-spec right-margin +default-margins+)))
    (setf (slot-value instance 'margins)
          (normalize-margin-spec text-margins defaults))))

(defmethod (setf layout-text-margins) (margins (self standard-page-layout))
  (let* ((old (layout-text-margins self))
         (new (normalize-margin-spec margins old)))
    (setf (layout-last-viewport self) +nowhere+)
    (unless (equal old new)
      (setf (slot-value self 'margins) new)
      (recompute-page-region (layout-sheet self)))))

(defmethod layout-page-region :before ((self standard-page-layout))
  (let* ((sheet (layout-sheet self))
         (last-viewport (layout-last-viewport self))
         (current-viewport (window-viewport sheet)))
    (unless (region-equal last-viewport current-viewport)
      (setf (layout-last-viewport self) current-viewport)
      (recompute-page-region sheet))))

(defun recompute-page-region (stream)
  (flet ((fallback-dimensions ()
           (let* ((text-style (medium-text-style stream))
                  (chw (text-style-width  text-style stream))
                  (chh (text-style-height text-style stream)))
             (make-rectangle* 0 0 (* 80 chw) (* 43 chh)))))
    (let ((region (window-viewport stream))
          (cached (stream-page-region stream)))
      (with-bounding-rectangle* (x1 y1 x2 y2)
          (if (region-equal region +everywhere+)
              (fallback-dimensions)
              region)
        (macrolet ((thunk (margin edge sign orientation)
                     `(if (eql (first ,margin) :absolute)
                          (parse-space stream (second ,margin) ,orientation)
                          (,sign ,edge (parse-space stream (second ,margin) ,orientation)))))
          (destructuring-bind (&key left top right bottom) (stream-text-margins stream)
            (setf cached (make-bounding-rectangle (thunk left   x1 + :horizontal)
                                                  (thunk top    y1 + :vertical)
                                                  (thunk right  x2 - :horizontal)
                                                  (thunk bottom y2 - :vertical))
                  (stream-page-region stream) cached)
            cached))))))

(defun invoke-with-temporary-page (stream continuation &key margins move-cursor)
  (flet ((do-it ()
           (letf (((stream-text-margins stream) margins))
             (funcall continuation stream))))
    (if move-cursor
        (do-it)
        (multiple-value-bind (cx cy) (stream-cursor-position stream)
          (unwind-protect (do-it)
            (setf (stream-cursor-position stream) (values cx cy)))))))

(defmacro with-temporary-margins
    ((stream &rest args
      &key (move-cursor t) (left nil lp) (right nil rp) (top nil tp) (bottom nil bp))
     &body body)
  (declare (ignore move-cursor))
  (nest
   (with-stream-designator (stream '*standard-output*))
   (with-keywords-removed (args (:left :right :top :bottom)))
   (with-gensyms (stream-arg continuation margins)
     `(flet ((,continuation (,stream-arg)
               (declare (ignore ,stream-arg))
               ,@body))
        (declare (dynamic-extent #',continuation))
        (let (,margins)
          ,@(collect (margin)
              (when lp (margin `(setf (getf ,margins :left) ,left)))
              (when rp (margin `(setf (getf ,margins :right) ,right)))
              (when tp (margin `(setf (getf ,margins :top) ,top)))
              (when bp (margin `(setf (getf ,margins :bottom) ,bottom)))
              (margin))
          (invoke-with-temporary-page ,stream #',continuation :margins ,margins ,@args))))))

(defun invoke-with-pristine-viewport (sheet cont)
  (stream-close-text-output-record sheet)
  (let ((cursor (stream-text-cursor sheet)))
    (with-cursor-off (cursor)
      (letf (((stream-text-margins sheet) '(:left   (:absolute 0)
                                            :top    (:absolute 0)))
             ((cursor-position cursor) (values 0 0))
             ((cursor-offset cursor) (values 0 0))
             ((cursor-extent cursor) (values 0 0)))
        (multiple-value-prog1 (funcall cont sheet)
          (stream-close-text-output-record sheet))))))

(defmacro with-pristine-viewport ((stream) &body body)
  (let ((cont (gensym)))
    `(flet ((,cont (,stream)
              (declare (ignorable ,stream))
              ,@body))
       (declare (dynamic-extent (function ,cont)))
       (invoke-with-pristine-viewport ,stream (function ,cont)))))



(defun stream-cursor-initial-position (sheet)
  (with-bounding-rectangle* (x1 y1 x2 y2) (stream-page-region sheet)
    (let ((x0 x1) (y0 y1))
      (ecase (stream-line-direction sheet)
        (:left-to-right (setf x0 x1))
        (:right-to-left (setf x0 x2))
        (:top-to-bottom (setf y0 y1))
        (:bottom-to-top (setf y0 y2)))
      (ecase (stream-page-direction sheet)
        (:top-to-bottom (setf y0 y1))
        (:bottom-to-top (setf y0 y2))
        (:left-to-right (setf x0 x1))
        (:right-to-left (setf x0 x2)))
      (values x0 y0))))

(defun stream-cursor-final-position (sheet)
  (with-bounding-rectangle* (x1 y1 x2 y2) (stream-page-region sheet)
    (let ((xn x2) (yn y2))
      (ecase (stream-line-direction sheet)
        (:left-to-right (setf xn x2))
        (:right-to-left (setf xn x1))
        (:top-to-bottom (setf yn y2))
        (:bottom-to-top (setf yn y1)))
      (ecase (stream-page-direction sheet)
        (:top-to-bottom (setf yn y2))
        (:bottom-to-top (setf yn y1))
        (:left-to-right (setf xn x2))
        (:right-to-left (setf xn x1)))
      (values xn yn))))

(defun stream-line-margin (sheet)
  (ecase (stream-line-direction sheet)
    ((:left-to-right :right-to-left)
     (bounding-rectangle-width (stream-page-region sheet)))
    ((:top-to-bottom :bottom-to-top)
     (bounding-rectangle-height (stream-page-region sheet)))))

(defun stream-text-offset (sheet cursor)
  (multiple-value-bind (cx cy) (cursor-position cursor)
    (with-bounding-rectangle* (x1 y1 x2 y2) (stream-page-region sheet)
      (ecase (stream-line-direction sheet)
        (:left-to-right (- cx x1))
        (:right-to-left (- x2 cx))
        (:top-to-bottom (- cy y1))
        (:bottom-to-top (- y2 cy))))))

(defun stream-page-offset (sheet cursor)
  (multiple-value-bind (cx cy) (cursor-position cursor)
    (with-bounding-rectangle* (x1 y1 x2 y2) (stream-page-region sheet)
      (ecase (stream-page-direction sheet)
        (:left-to-right (- cx x1))
        (:right-to-left (- x2 cx))
        (:top-to-bottom (- cy y1))
        (:bottom-to-top (- y2 cy))))))

;;; To measure the text line metrics CLIM II defines the function TEXT-SIZE
;;; which returns values:
;;;
;;; - WIDTH, HEIGHT - total dimensions of the record. Not to be confused with
;;; the bounding rectangle, "a" and "A" have the same height under this metric
;;; - CURSOR-DX, CURSOR-DY - the final position of the cursor; CURSOR-DY is
;;; specified to be 0 unless there is a line break
;;; - HORIZONTAL-BASELINE - the horizontal baseline of the string
;;;
;;; That specification has a few problems. Most notably it assumes that the line
;;; and the page directions are :LEFT-TO-RIGHT and :TOP-TO-BOTTOM. HORIZONTAL
;;; baseline helps to understand where is the origin in horizontal lines, but
;;; there's no such indicator for vertical lines. We change this specification
;;; to address the multidirectional page needs in a mostly compatible manner:
;;;
;;; - WIDTH, HEIGHT - total dimensions of the object (bearings included)
;;; - CURSOR-DX, CURSOR-DY - advance size in horizontal / vertical line
;;;
;;; The drawing origin is assumed to be at (0, 0) and CURSOR-{DX,DY} indicate
;;; the offset from the origin to the right-bottom corner of the line. These
;;; values may be used to compute the baseline when needed:
;;;
;;; - HBASELINE = (- HEIGHT CURSOR-DY)
;;; - VBASELINE = (- WIDTH  CURSOR-DX)
;;;
;;; Note that this definition is mostly compatible with TEXT-SIZE, but to avoid
;;; issues witht unprepared backends we introduce a separate function.
(defgeneric text-metrics (sheet object &key &allow-other-keys))

(defmethod text-metrics (sheet item &key)
  (declare (ignore sheet))
  ;; Here we may decide on padding in the future.
  (with-bounding-rectangle* (:x2 x2 :y2 y2 :width w :height h) item
    (values w h x2 y2 x2 y2)))

(defmethod text-metrics (sheet (record string) &rest args)
  (multiple-value-bind (xmin ymin xmax ymax dx dy)
      (apply #'text-bounding-rectangle* sheet record args)
    (values (- xmax xmin) (- ymax ymin) xmax ymax dx dy)))

(defmethod text-metrics (sheet (record output-record) &key)
  (declare (ignore sheet))
  ;; Here we may decide on padding in the future.
  (with-bounding-rectangle* (:x2 x2 :y2 y2 :width w :height h) record
    (multiple-value-bind (x0 y0) (output-record-offset record)
      (let ((after (- x2 x0))
            (below (- y2 y0)))
        (if (get-property record :move-cursor t)
            (values w h after below after below)
            (values w h after below 0 0))))))

(defmethod text-metrics (sheet (record draw-text-output-record) &rest args)
  (let ((string (slot-value record 'string))
        (text-style (graphics-state-text-style record)))
    (apply #'text-metrics sheet string :text-style text-style args)))

;;; The compound line size of multiple elements. This is tricky, because the
;;; embedded line may have a different direction from the parent. The page
;;; direction is irrelevant because we always return the same maximized values.
(defmethod text-metrics (sheet (object vector) &key start end line-direction)
  (orf start 0) (orf end (length object))
  (when (>= start end)
    (return-from text-metrics (values 0 0 0 0 0 0)))
  (orf line-direction :left-to-right)
  (let ((sum-w 0) (sum-h 0)
        (max-l 0) (max-t 0)
        (max-r 0) (max-b 0)
        (record-0 (aref object start))
        (record-1 (aref object (1- end)))
        r0-before r0-above
        r1-before r1-above)
    (flet ((add-record (record)
             (multiple-value-bind (width height after below)
                 (text-metrics sheet record)
               (let ((hbase (- height below))
                     (vbase (- width after)))
                 (incf sum-w width) (incf sum-h height)
                 (maxf max-l hbase) (maxf max-t vbase)
                 (maxf max-r after) (maxf max-b below)
                 (values hbase vbase)))))
      (multiple-value-setq (r0-before r0-above)
        (add-record record-0))
      (loop for idx from (1+ start) below (1- end)
            do (add-record (aref object idx)))
      (multiple-value-setq (r1-before r1-above)
        (add-record record-1)))
    (let ((ln-before max-l) (ln-above  max-t)
          (ln-after  max-r) (ln-below  max-b))
      (ecase line-direction
        (:left-to-right
         (setf ln-before r0-before)
         (setf ln-after (- sum-w ln-before)))
        (:right-to-left
         (setf ln-before r1-before)
         (setf ln-after (- sum-w ln-before)))
        (:top-to-bottom
         (setf ln-above r0-above)
         (setf ln-below (- sum-h ln-above)))
        (:bottom-to-top
         (setf ln-above r1-above)
         (setf ln-below (- sum-h ln-above))))
      (values sum-w sum-h ln-after ln-below ln-after ln-below))))

;;; Going generally over the text displayed output record is even more tricky,
;;; becaue neighboring chunks may be text records so that the kerning applies.
(defmethod text-metrics (sheet (record standard-text-displayed-output-record)
                         &key (start 0) end line-direction)
  (orf line-direction :left-to-right)
  (let ((sum-w 0) (sum-h 0)
        (max-l 0) (max-t 0)
        (max-r 0) (max-b 0)
        (cur-x 0) (cur-y 0)
        r0-before r0-above
        r1-before r1-above
        ;; Combining neighbors
        current-string
        current-tstyle)
    (labels ((finish-string ()
               (when current-tstyle
                 (process current-string :start 0 :text-style current-tstyle)
                 (setf current-tstyle nil)
                 (setf (fill-pointer current-string) 0)))
             (process (chunk &rest args)
               (multiple-value-bind (width height after below dx dy)
                   (apply #'text-metrics sheet chunk args)
                 (let ((hbase (- height below))
                       (vbase (- width after)))
                   (incf cur-x dx)    (incf cur-y dy)
                   (incf sum-w width) (incf sum-h height)
                   (maxf max-l hbase) (maxf max-t vbase)
                   (maxf max-r after) (maxf max-b below)
                   (when (null r0-before)
                     (setf r0-before hbase)
                     (setf r0-above vbase))
                   (progn
                     (setf r1-before hbase)
                     (setf r1-above vbase))
                   (values hbase vbase))))
             (combine (chunk beg fin)
               (if (typep chunk 'draw-text-output-record)
                   (let ((tstyle (graphics-state-text-style chunk))
                         (string (slot-value chunk 'string)))
                     (cond
                       ((null current-tstyle)
                        (setf current-tstyle tstyle
                              current-string (create-string string beg fin)))
                       ((equals current-tstyle tstyle)
                        (append-string current-string string beg fin))
                       (t
                        (finish-string)
                        (setf current-tstyle tstyle)
                        (append-string current-string string beg fin))))
                   (progn
                     (finish-string)
                     (process chunk)))))
      (map-over-text-chunks
       (lambda (chunk beg fin off)
         (declare (ignore off))
         (combine chunk beg fin))
       record :start start :end end)
      (finish-string))
    (unless r0-before
      (return-from text-metrics
        (values 0 0 0 0 0 0)))
    (let ((ln-before max-l) (ln-above  max-t)
          (ln-after  max-r) (ln-below  max-b))
      (ecase line-direction
        (:left-to-right
         (setf ln-before r0-before)
         (setf ln-after (- sum-w ln-before)))
        (:right-to-left
         (setf ln-before r1-before)
         (setf ln-after (- sum-w ln-before)))
        (:top-to-bottom
         (setf ln-above r0-above)
         (setf ln-below (- sum-h ln-above)))
        (:bottom-to-top
         (setf ln-above r1-above)
         (setf ln-below (- sum-h ln-above))))
      (values sum-w sum-h ln-after ln-below cur-x cur-y))))


;;; FIXME plug UAX-14 here.
;;; FIXME trailing spaces should not count to the size.
(defun stream-text-break (sheet cursor record start)
  (let ((margin (stream-line-margin sheet))
        (offset (stream-text-offset sheet cursor))
        (length (text-output-record-length record))
        (direction (stream-line-direction sheet))
        (end-of-line (stream-end-of-line-action sheet)))
    (flet ((process (index)
             (multiple-value-bind (ws hs after below dx dy)
                 (text-metrics sheet record :start start :end index)
               (declare (ignore ws hs after below))
               (ecase direction
                 ((:left-to-right :right-to-left)
                  (<= (+ offset dx) margin))
                 ((:top-to-bottom :bottom-to-top)
                  (<= (+ offset dy) margin))))))
      (let ((char-end (bisect start length #'process)))
        (when (and (zerop offset) (= char-end start))
          ;; Emergency break.
          (return-from stream-text-break (1+ char-end)))
        (when (eql end-of-line :wrap*)
          (map-over-text-items
           (lambda (elt index)
             (when (eql elt #\space)
               (setf char-end (1+ index))))
           record :start start :end char-end))
        char-end))))

;;; This function computes the cursor change after inserting the element while
;;; taking into account margins and the line and the page directions.
;;;
;;; - RECORD-ORIGIN - the pen position for drawing the record
;;; - CURSOR-FINISH - the final cursor position after inserting the element
;;; - CURSOR-OFFSET - new values of the horizontal and the vertical baseline
;;; - CURSOR-SIZE - the new cursor size (width and height)
;;;
;;; Moreover this function returns two flags signaling whether the object
;;; exceeds page margins:
;;;
;;; - END-OF-LINE-P - the record will exceed the line end
;;; - END-OF-PAGE-P - the record will exceed the page end
;;;
(defun stream-cursor-motion (sheet cursor record &rest args)
  (nest
   (let ((line-direction (stream-line-direction sheet))
         (page-direction (stream-page-direction sheet))
         (page-region (stream-page-region sheet))))
   (with-bounding-rectangle* (px1 py1 px2 py2) page-region)
   (multiple-value-bind (cx cy) (cursor-position cursor))
   (multiple-value-bind (bx by) (cursor-offset cursor))
   (multiple-value-bind (ex ey) (cursor-extent cursor))
   (multiple-value-bind (w h r b dx dy) (apply #'text-metrics sheet record args))
   (let ((l (- w r))
         (a (- h b))
         (x0 cx) (y0 cy)
         (eol-p nil) (eop-p nil))
     ;; The line direction determines the cursor advancement.
     (ecase line-direction
       (:left-to-right (setf x0 cx) (incf cx dx) (setf eol-p (> cx px2)))
       (:right-to-left (setf x0 cx) (incf cx dx) (setf eol-p (< cx px1)))
       (:top-to-bottom (setf y0 cy) (incf cy dy) (setf eol-p (> cy py2)))
       (:bottom-to-top (setf y0 cy) (incf cy dy) (setf eol-p (< cy py1))))
     ;; The page direction determines the baseline alignment.
     (ecase page-direction
       (:top-to-bottom
        (maxf by a)             (setf y0 (+ cy by))
        (maxf ey b)             (setf eop-p (> (+ cy by ey) py2)))
       (:bottom-to-top
        (minf by (- b))         (setf y0 (+ cy by))
        (minf ey (- a))         (setf eop-p (< (+ cy by ey) py1)))
       (:left-to-right
        (maxf bx l)             (setf x0 (+ cx bx))
        (maxf ex r)             (setf eop-p (> (+ cx bx ex) px2)))
       (:right-to-left
        (minf bx (- r))         (setf x0 (+ cx bx))
        (minf ex (- l))         (setf eop-p (< (+ cx bx ex) px1))))
     (values x0 y0 cx cy bx by ex ey eol-p eop-p))))

;;; Displays the text line without any wrapping.
(defun stream-display-text-items (stream cursor record start end)
  (flet ((process (chunk beg fin off)
           (declare (ignore off))
           (multiple-value-bind (dx dy fx fy bx by ex ey)
               (stream-cursor-motion stream cursor chunk :start beg :end fin)
             (cond
               ;; Reuse the non-text output record (sets offset).
               ((not (typep chunk 'draw-text-output-record))
                (delete-output-record chunk record nil)
                (set-output-record-offset* chunk dx dy)
                (add-output-record chunk record))
               ;; We insert whole record, so we may reuse it (sets origin).
               ((and (= beg 0)
                     (or (null fin)
                         (= fin (length (slot-value chunk 'string)))))
                (delete-output-record chunk record nil)
                (set-output-record-origin* chunk dx dy)
                (add-output-record chunk record))
               ;; Cons a new draw-text record based on part of the text chunk.
               (t
                (let* ((str (slot-value chunk 'string))
                       (sub (create-string str beg fin))
                       (gts (graphics-state-text-style chunk))
                       (ink (graphics-state-ink chunk))
                       (rec (make-draw-text-output-record stream sub dx dy gts ink)))
                  (add-output-record rec record))))
             (setf (cursor-position cursor) (values fx fy)
                   (cursor-offset cursor) (values bx by)
                   (cursor-extent cursor) (values ex ey)))))
    (map-over-text-chunks #'process record :start start :end end)))

;;; FIXME when we encounter both EOL-P and EOP-P, then we should first try to
;;; break the line and see if the part before the split fits on the page. In
;;; that case we break the line and carry on, otherwise we break the page.
(defun stream-rewrap-text-record (stream cursor record)
  (let ((break-line-p (member (stream-end-of-line-action stream) '(:wrap :wrap*)))
        (break-page-p (member (stream-end-of-page-action stream) '(:wrap :wrap*)))
        (fresh-line-p (zerop (stream-text-offset stream cursor)))
        (fresh-page-p (zerop (stream-page-offset stream cursor)))
        (start 0)
        (split nil))
    (declare (ignorable fresh-line-p))
    (unless (or break-line-p break-page-p)
      (return-from stream-rewrap-text-record
        (stream-display-text-items stream cursor record 0 nil)))
    (tagbody
       (go :start-line)
     :break-page
       (stream-advance-one-page stream cursor)
       (setf fresh-page-p t)
       (setf fresh-line-p t)
       (go :start-line)
     :break-line
       (stream-advance-one-line stream cursor t)
       (setf start split split nil)
       (setf fresh-page-p nil)
       (setf fresh-line-p t)
       (go :start-line)
     :start-line
       ;; FIXME use TEXT-METRICS here.
       (multiple-value-bind (dx dy fx fy bx by ex ey eol-p eop-p)
           (stream-cursor-motion stream cursor record :start start :end nil)
         (declare (ignore dx dy fx fy bx by ex ey))
         (cond
           ((and eop-p break-page-p (not fresh-page-p))
            (go :break-page))
           ((and eol-p break-line-p)
            (setf split (stream-text-break stream cursor record start))
            (unless split
              (warn "Incongruent motion and break (not fatal).")
              (stream-display-text-items stream cursor record start split)
              (return-from stream-rewrap-text-record))
            #+ (or)
            (when (and (= split start) fresh-line-p)
              (setf (cursor-position cursor) (values fx fy)
                    (cursor-offset cursor) (values bx by)
                    (cursor-extent cursor) (values ex ey)))
            (stream-display-text-items stream cursor record start split)
            (go :break-line))
           (t
            (stream-display-text-items stream cursor record start nil)))))))
