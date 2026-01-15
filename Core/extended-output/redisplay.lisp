;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2002 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) Copyright 2002-2004 by Tim Moore <moore@bricoworks.com>
;;;  (c) Copyright 2014 by Robert Strandh <robert.strandh@gmail.com>
;;;  (c) Copyright 2021-2025 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; This file contains the implementation of the redisplay including computation
;;; of the difference set and the macro UPDATING-OUTPUT.
;;;
(in-package #:clim-internals)

;;; Incremental Redisplay Theory of Operation
;;;
;;; Incremental redisplay compares the tree of output records before and after
;;; calling REDISPLAY and updates those parts of the screen that are different.
;;; UPDATING-OUTPUT forms in the code create UPDATING-OUTPUT-RECORDs in the record
;;; tree. These records hold the before and after snapshots of the tree.  When the
;;; display code is first run, the bodies of all the UPDATING-OUTPUT forms are
;;; captured as closures.
;;;
;;; Redisplay proceeds thus:
;;;
;;; 1. All the updating output records are saved in the OLD-MARKED slot. Their
;;; state is changed to :DELETE and the OLD-RECORD slot is set to the current
;;; record sub-tree.
;;;
;;; 2. The closure of the root updating output record is called[fn:1]. As
;;; UPDATING-OUTPUT forms are encountered, several things can happen:
;;;
;;; a) The cache value of the form compares to the value stored in the record.
;;; The state of the record, and all the updating output records below it, is
;;; changed to :SELECT or :MODIFY[fn:2]. The body of UPDATING-OUTPUT isn't run.
;;;
;;; b) The cache value of the form doesn't compare. The record is marked :UPDATE
;;; and the body is saved as the child new closure and is run.
;;;
;;; c) There isn't an existing UPDATING-OUTPUT-RECORD for this UPDATING-OUTPUT.
;;; One is created in state :CREATE. The body is run.
;;;
;;; [fn:1] None of the closures the child updating output records are called
;;; because any free variables captured in the UPDATING-OUTPUT forms need to see
;;; the fresh bindings from this run of the code.
;;;
;;; [fn:2] When the output record is moved, or when its children has changed
;;; positions due formatting - it is marked as :MODIFY. It means that the
;;; subtree identity did not change, but its contents may need to be repainted.
;;;
;;; Before the top level UPDATING-OUTPUT closure returns, various output records
;;; in the history tree might be mutated e.g., be moved. The most common case of
;;; this is in table layout, where the records for each cell are first created
;;; and then assigned a final location based on the dimensions of the table. But
;;; these nodes may be children of an updating output record that has been
;;; marked :SELECT. Therefore, they have to be treated specially so that the
;;; rest of incremental redisplay will consider them and not leave the screen in
;;; a trashed state. An around method on (SETF OUTPUT-RECORD-POSITION) for
;;; display records checks if incremental redisplay is in progress; if so, and
;;; the ancestor UPDATING-OUTPU-RECORD status is :SELECT, then it is changed to
;;; the new state :MODIFY.
;;;
;;; 3. COMPUTE-DIFFERENCE-SET compares the old and new trees. Output records may
;;; be removed, added or moved. Their region union must be erased and then
;;; replayed from the history to ensure the correctness. COMPUTE-DIFFERENCE-SET
;;; compares only UPDATING-OUTPUT-RECORDs and corresponding old and new subtree:
;;;
;;; Map over updating output records remembered in OLD-MARKED at start:
;;;
;;; - :UPDATE records have their old sub-tree added to the set ERASES
;;; - :DELETE records are removed from their corresponding parent cache
;;;
;;; Finally add the new sub-tree to the set DRAWS. Note that the root record is
;;; also mapped in the previous step, so its old children are also in ERASES.
;;;
;;; Note that with this implementation, the set of "moved" output records is
;;; always empty. Instead we expolit the fact that records that migrated from
;;; the old-subtree are not present there anymore, so deleted records will be in
;;; the old sub-tree while moving output records will be in the new sub-tree,
;;; hence will be part of "erase" and "draw" sets.
;;;
;;; Problems / Future work
;;;
;;; It is not possible to concurrently redisplay and replay the stream history,
;;; because the updating output record has a position that is relative to the
;;; stream and not to the output record parent. If we store relative coordinates
;;; and compute stream coordinates lazily, then we can move compound output
;;; records for free, and present old children for replay and new for redisplay.

(defvar *current-updating-output* nil)

(defmethod compute-new-output-records
    ((record standard-updating-output-record) stream)
  (with-output-recording-options (stream :record t :draw nil)
    (with-stream-history-locked (stream :compute)
      (compute-new-output-records/mark-updating record stream)
      (compute-new-output-records/invoke-displayer record stream)
      (set-updating-output-status record :update))))

(defun set-updating-output-status (record tag)
  (ecase tag
    ((:create :update)
     (setf (output-record-dirty record) tag))
    ((:modify :select)
     (map-over-updating-output
      (lambda (r) (setf (output-record-dirty r) tag))
      record nil))))

(defun compute-new-output-records/mark-updating (record stream)
  (declare (ignore stream))
  (let ((old-marked '()))
   (map-over-updating-output
    (lambda (r)
      (setf (output-record-dirty r) :delete)
      (setf (old-record r) (sub-record r))
      (setf (new-record record) nil)
      (push r old-marked))
    record nil)
    (setf (old-marked record) old-marked)))

(defun compute-new-output-records/update-parent (record stream)
  ;; Don't add this record repeatedly to a parent updating-output-record.
  (let ((old-parent (output-record-parent record))
        (new-parent (stream-current-output-record stream)))
    (unless (eq old-parent new-parent)
      (delete-output-record record old-parent)
      (add-output-record record new-parent)))
  ;; The cache may be redisplayed too, so always ensure the element to its map.
  (add-to-map (parent-cache record)
              record
              (output-record-unique-id record)
              (output-record-id-test record)))

(defun compute-new-output-records/invoke-displayer (record stream)
  "Like compute-new-output-records with an explicit displayer function."
  (check-type record standard-updating-output-record)
  (update-record-page-layout record stream)
  (stream-add-dirty-region stream record)
  ;; We need to ensure that there is no open text line so that
  ;; WITH-NEW-OUTPUT-RECORD won't add the line as a SUB-RECORD when the line.
  (stream-close-text-output-record stream)
  (when-let ((sub-record (sub-record record)))
    (setf (rectangle-edges* (old-bounds record))
          (rectangle-edges* sub-record))
    (delete-output-record sub-record record))
  (let ((cursor (stream-text-cursor stream)))
    (tracking-cursor (stream cursor record)
      (with-stream-draw-record (stream record)
        (with-new-output-record (stream 'standard-sequence-output-record r)
          (setf (new-record record) r)
          (funcall (output-record-displayer record) stream))))))

(defmethod compute-difference-set ((record standard-updating-output-record)
                                   &optional (check-overlapping t))
  (collect (erases draws)
    (ecase (output-record-dirty record)
      (:update
       (when-let ((sub-record (sub-record record)))
         (draws (list sub-record sub-record)))))
    (dolist (record-1 (old-marked record))
      (ecase (output-record-dirty record-1)
        ((:select :modify))
        (:update
         (when-let ((old-record (old-record record-1)))
           (erases (list old-record (old-bounds record-1)))))
        (:delete
         ;; RECORD-1 that is in the :DELETE was removed along with
         ;; RECORDs old children. We don't want to erase it twice.
         (delete-from-map (parent-cache record-1)
                          (output-record-unique-id record-1)
                          (output-record-id-test record-1)))))
    (if (null check-overlapping)
        (list (erases) nil (draws)      nil nil)
        (list      nil nil (draws) (erases) nil))))

(defvar *no-unique-id* (cons nil nil))

(defmethod find-child-output-record
    ((cache updating-output-map-mixin) use-old-records record-type
     &key unique-id unique-id-test)
  (flet ((try (record)
           (when (typep record record-type)
             (return-from find-child-output-record record))))
    (if unique-id
        (try (get-from-map cache unique-id unique-id-test))
        (map-over-updating-output* #'try cache use-old-records))))

(defmethod find-child-output-record
    ((cache updating-output-record) use-old-records record-type
     &key unique-id unique-id-test)
  (let ((sub-tree (if use-old-records
                      (old-record cache)
                      (sub-record cache))))
    (flet ((try (record)
             (when (typep record record-type)
               (return-from find-child-output-record record))))
      (if unique-id
          (try (get-from-map sub-tree unique-id unique-id-test))
          (map-over-updating-output* #'try sub-tree use-old-records)))))

(defmethod find-cached-output-record
    ((cache updating-output-map-mixin) use-old-records record-type
     &rest args &key unique-id unique-id-test &allow-other-keys)
  (declare (ignore unique-id unique-id-test))
  (apply #'find-child-output-record cache use-old-records record-type args))

;; KLUDGE ADD-TO-MAP lazily initializes the test.
(defmethod cache-output-record ((cache updating-output-map-mixin)
                                (child updating-output-record)
                                unique-id)
  (add-to-map cache child unique-id (tester-function cache)))

;; USE-OLD-ELEMENTS?
(defmethod decache-output-record ((cache updating-output-map-mixin)
                                  (child updating-output-record)
                                  use-old-elements)
  (declare (ignore use-old-elements))
  (delete-from-map cache
                   (output-record-unique-id child)
                   (tester-function cache)))

(defun output-record-cache-ok (record cache-value)
    (funcall (output-record-cache-test record)
             cache-value
             (output-record-cache-value record)))

;;; FIXME these are implemented without puting much thought into it. Sorry!
(progn
  (defmethod output-record-contents-ok ((record updating-output-record))
    ;; This is the test we actually use in INVOKE-UPDATING-OUTPUT. Note that we
    ;; refer CACHE-VALUE that is not passed to this function.
    #+ (or)
    (funcall (output-record-cache-test record)
             cache-value
             (output-record-cache-value record))
    ;; Technically the cache test may do something useful even when the cache
    ;; value does not change... I guess?
    #+ (or)
    (funcall (output-record-cache-test record)
             (output-record-cache-value record)
             (output-record-cache-value record))
    ;; Alternatively this may be a slot that is assigned when the cache value
    ;; changes but we skip the redisplay.. Why though? Let's stub it for now:
    t)

  ;; ditto
  (defmethod recompute-contents-ok ((record updating-output-record))
    (output-record-contents-ok record)))

(defmethod invoke-updating-output :around
    ((stream updating-output-stream-mixin) continuation record-type
     unique-id id-test cache-value cache-test &key &allow-other-keys)
    (declare (ignore continuation record-type unique-id id-test cache-value cache-test))
  (multiple-value-prog1
      (with-stream-history-locked (stream :updating-output)
        (call-next-method))
    (force-output stream)))

(defmethod invoke-updating-output ((stream updating-output-stream-mixin)
                                   continuation
                                   record-type
                                   unique-id id-test cache-value cache-test
                                   &key (fixed-position nil) (all-new nil)
                                        (parent-cache nil))
  (setf parent-cache (or parent-cache *current-updating-output* stream))
  (when (or (eq unique-id *no-unique-id*)
            (null unique-id))
    (setq unique-id (gensym "UNIQUE-ID")))
  (let ((record (get-from-map parent-cache unique-id id-test)))
    (if (null record)
        (with-new-output-record
            (stream record-type *current-updating-output*
                    :unique-id unique-id
                    :id-test id-test
                    :cache-value cache-value
                    :cache-test cache-test
                    :fixed-position fixed-position
                    :displayer continuation
                    :parent-cache parent-cache
                    :stream stream
                    :layout (make-instance 'standard-page-layout :sheet stream)
                    :parent-updating-output *current-updating-output*)
          (setq record *current-updating-output*)
          (compute-new-output-records/invoke-displayer record stream)
          (set-updating-output-status record :create)
          (add-to-map parent-cache record  unique-id id-test))
        (progn
          (stream-close-text-output-record stream)
          ;; FIXME update ID-TEST and PARENT-UPDATING-OUTPUT? -- jd 2025-02-13
          (setf (output-record-displayer record)  continuation
                (parent-cache record)             parent-cache
                (output-record-cache-test record) cache-test
                (output-record-fixed-position record) fixed-position)
          (update-output-record record stream cache-value all-new)))
    record))

;;; EXPERIMENTAL this function updates the output record by appending the new
;;; displayer after an old one.
(defun append-output-record (record stream continuation)
  (setf (output-record-displayer record)
        (let ((old (output-record-displayer record)))
          (lambda (stream)
            (funcall old stream)
            (funcall continuation stream))))
  (with-stream-page-layout (stream (record-text-cursor record)
                                   (record-page-layout record))
    (update-output-record record stream (output-record-cache-value record) t))
  record)

(defun update-record-page-layout (record stream)
  (let ((src-layout (stream-page-layout stream))
        (dst-layout (record-page-layout record)))
    (unless (eql src-layout dst-layout)
      (macrolet ((update (name)
                   `(setf (,name dst-layout) (,name src-layout))))
        (update layout-text-margins)
        (update layout-line-direction)
        (update layout-page-direction)
        (update layout-end-of-line-action)
        (update layout-end-of-page-action)
        (update layout-vertical-spacing)
        (update layout-horizontal-spacing)))))

(defun update-output-record (record stream cache-value all-new)
  (let ((fixed-position (output-record-fixed-position record)))
    ;; INV when there is a sub-record then it is not the first invocation.
    (when (and fixed-position (sub-record record))
      (setf (stream-cursor-position stream)
            (output-record-start-cursor-position record)))
    (cond
      ((or all-new
           (not (funcall (output-record-cache-test record)
                         cache-value
                         (output-record-cache-value record))))
       (let ((*current-updating-output* record))
         (setf (output-record-cache-value record) cache-value)
         (compute-new-output-records/update-parent record stream)
         (compute-new-output-records/invoke-displayer record stream)
         (set-updating-output-status record :update)))
      ;; It doesn't need to be updated, but it does go into the parent's
      ;; sequence of records.
      (fixed-position
       (set-updating-output-status record :select)
       (compute-new-output-records/update-parent record stream))
      ;; It doesn't need to be updated, but it does go into the parent's
      ;; sequence of records. The record also needs to be moved.
      (t
       (nest
        (multiple-value-bind (cx cy) (stream-cursor-position stream))
        (multiple-value-bind (sx sy) (output-record-start-cursor-position record))
        (let* ((dx (- cx sx))
               (dy (- cy sy))
               (cleanp (= dx dy 0)))
          (set-updating-output-status record (if cleanp :select :modify))
          (compute-new-output-records/update-parent record stream)
          (when (not cleanp)
            (set-output-record-origin* record cx cy))
          (setf (stream-cursor-position stream)
                (output-record-end-cursor-position record))))))))

;;; The Franz user guide says that updating-output does &allow-other-keys, and
;;; some code I've encountered does mention other magical arguments, so we'll
;;; do the same. -- moore
(defun force-update-cache-test (a b)
  (declare (ignore a b))
  nil)

(defmacro updating-output
    ((stream &key (unique-id '*no-unique-id*) (id-test '#'eql)
                  (cache-value ''no-cache-value cache-value-supplied-p)
                  (cache-test '#'eql cache-test-supplied-p)
                  (fixed-position nil fixed-position-p)
                  (all-new nil all-new-p)
                  (parent-cache nil parent-cache-p)
                  (record-type ''standard-updating-output-record)
             &allow-other-keys)
     &body body)
  (when (eq stream t)
    (setq stream '*standard-output*))
  (unless (or cache-value-supplied-p cache-test-supplied-p)
    (setq cache-test '(function force-update-cache-test)))
  (let ((func (gensym "UPDATING-OUTPUT-CONTINUATION")))
    `(flet ((,func (,stream)
              (declare (ignorable ,stream))
              ,@body))
       (invoke-updating-output ,stream (function ,func) ,record-type ,unique-id
                               ,id-test ,cache-value ,cache-test
                               ,@(and fixed-position-p
                                      `(:fixed-position ,fixed-position))
                               ,@(and all-new-p `(:all-new ,all-new))
                               ,@(and parent-cache-p
                                      `(:parent-cache ,parent-cache))))))

(defun redisplay (record stream &key (check-overlapping t))
  (redisplay-output-record record stream check-overlapping))

(defmethod redisplay-output-record ((record updating-output-record)
                                    (stream updating-output-stream-mixin)
                                    &optional (check-overlapping t))
  (with-stream-page-layout (stream (record-text-cursor record)
                                   (record-page-layout record))
    (let ((*current-updating-output* record)
          (stream-cursor (stream-text-cursor stream)))
      (setf (cursor-position stream-cursor)
            (output-record-start-cursor-position record))
      (when (stream-redisplaying-p stream)
        (compute-new-output-records/invoke-displayer record stream)
        (set-updating-output-status record :update)
        (return-from redisplay-output-record))
      (with-stream-redisplaying (stream)
        (compute-new-output-records record stream))
      (let ((difference-set (compute-difference-set record check-overlapping)))
        (note-output-record-child-changed
         (output-record-parent record) record :change
         nil (old-bounds record) stream
         :difference-set difference-set
         :check-overlapping check-overlapping))))
  (force-output stream))

;;; Suppress the got-sheet/lost-sheet notices during redisplay.

(defmethod note-output-record-lost-sheet :around
    (record (sheet updating-output-stream-mixin))
  (declare (ignore record))
  (unless (stream-redisplaying-p sheet)
    (call-next-method)))

(defmethod note-output-record-got-sheet :around
    (record (sheet updating-output-stream-mixin))
  (declare (ignore record))
  (unless (stream-redisplaying-p sheet)
    (call-next-method)))

;;; Support for explicitly changing output records.
;;; Example where the child of a :SELECT output record may be moved:
#+ (or)
(formatting-item-list (stream)
  (formatting-cell (stream)
    (draw-rectangle* stream 0 0 *size* *size*))
  (updating-output (stream :cache-value t)
    (formatting-cell (stream)
      (draw-rectangle* stream 0 0 30 30 :ink +red+))))

(defun mark-updating-output-changed (record)
  (when (and (not (eq record *current-updating-output*))
             (eq (output-record-dirty record) :select))
    (setf (output-record-dirty record) :modify)
    (let ((parent (parent-updating-output record)))
      (assert (not (null parent)) () "parent of ~S null." record)
      (mark-updating-output-changed parent))))

(defgeneric propagate-to-updating-output
    (record child mode old-bounding-rectangle)
  (:method ((record standard-updating-output-record) child mode old-bbox)
    (declare (ignore child old-bbox))
    (when (and (eq mode :move)
               (eq (output-record-dirty record) :select))
      (mark-updating-output-changed record)))
  (:method ((record output-record) child mode old-bbox)
    (when-let ((parent (output-record-parent record)))
      (propagate-to-updating-output parent child mode old-bbox))))

(defmethod* (setf output-record-position) :around
  (nx ny (record displayed-output-record))
  (with-bounding-rectangle* (x1 y1 x2 y2) record
    (multiple-value-prog1 (call-next-method)
      (unless (and (coordinate= x1 nx) (coordinate= y1 ny))
        (when-let* ((stream (and (slot-exists-p record 'stream)
                                 (slot-value  record 'stream)))
                    (parent (output-record-parent record)))
          (when (stream-redisplaying-p stream)
            (propagate-to-updating-output
             parent record :move (make-bounding-rectangle x1 y1 x2 y2))))))))

;;; INCREMENTAL-REDISPLAY takes as input the difference set computed by
;;; COMPUTE-DIFFERENCE-SET and updates the screen. The 5 kinds of updates are
;;; not very well defined in the spec. I understand their semantics thus:
;;;
;;; ERASES, MOVES, and DRAWS refer to records that don't overlap *with other
;;; records that survive in the current rendering*. In other words, they don't
;;; overlap with records that were not considered by COMPUTE-DIFFRENCE-SET,
;;; either because they are children of a clean updating output node or they
;;; are in another part of the output history that is not being redisplayed.
;;;
;;; Another way to think about erases, moves and draws is in terms of a
;;; possible implementation:
;;;
;;; - ERASES regions would be erased
;;; - MOVES regions would be blitted
;;; - DRAWS records would be replayed
;;;
;;; Records in ERASE-OVERLAPPING and MOVE-OVERLAPPING might overlap with any
;;; other record. They need to be implemented by erasing their region on the
;;; screen and then replaying the output history for that region. Thus, any
;;; ordering issues implied by overlapping records is handled correctly. Note
;;; that DRAWS records may be drawn without concern for the history because
;;; they additive. -- jd 2021-12-01
(defmethod incremental-redisplay ((stream updating-output-stream-mixin) position
                                  erases moves draws erase-overlapping move-overlapping)
  (declare (ignore position))
  (let ((regions +nowhere+))
    (flet ((add-region (region)
             (setf regions (region-union regions region))))
      (loop for (record bbox) in erases
            do (note-output-record-lost-sheet record stream)
               (add-region bbox))
      (loop for (record old-bbox) in moves
            do (add-region old-bbox)
               (add-region record))
      (loop for (record bbox) in draws
            do (note-output-record-got-sheet record stream)
               (add-region bbox))
      (loop for (record bbox) in erase-overlapping
            do (note-output-record-lost-sheet record stream)
               (add-region bbox))
      (loop for (nil bbox) in move-overlapping
            do (add-region bbox)))
    (dispatch-repaint stream regions)))


;;; Notification protocol for the record change propagation. The function
;;; NOTE-OUTPUT-RECORD-CHILD-CHANGED propagates changes upwards.

(defmethod propagate-output-record-changes-p
    (record child mode old-position old-bounding-rectangle)
  (declare (ignore mode old-position))
  (and record
       (or (null old-bounding-rectangle)
           (not (region-equal child old-bounding-rectangle)))))

;;; FIXME DIFFERENCE-SET may change depending on the method.
(defmethod propagate-output-record-changes
    (record child mode &optional old-position old-bounding-rectangle
                                 difference-set check-overlapping)
  (declare (ignore old-position))
  (ecase mode
    (:none
     nil)
    (:add
     (recompute-extent-for-new-child record child))
    (:delete
     (with-bounding-rectangle* (x1 y1 x2 y2) child
       (recompute-extent-for-changed-child record child x1 y1 x2 y2)))
    ((:change :move :clear)
     (with-bounding-rectangle* (x1 y1 x2 y2) old-bounding-rectangle
       (recompute-extent-for-changed-child record child x1 y1 x2 y2))))
  (values difference-set check-overlapping))

(defmethod note-output-record-child-changed
    (record child mode old-position old-bounding-rectangle stream
     &key difference-set check-overlapping)
  (when (stream-redisplaying-p stream)
    (return-from note-output-record-child-changed))
  (if (propagate-output-record-changes-p
       record child mode old-position old-bounding-rectangle)
      (let ((old-bbox (copy-bounding-rectangle record)))
        (multiple-value-bind (difference-set check-overlapping)
            (with-stream-history-locked (stream :propagate)
              (propagate-output-record-changes
               record child mode old-position old-bounding-rectangle
               difference-set check-overlapping))
          (note-output-record-child-changed
           (output-record-parent record) record :change nil old-bbox stream
           :difference-set difference-set
           :check-overlapping check-overlapping)))
      (destructuring-bind (erases moves draws erases* moves*) difference-set
        (incremental-redisplay stream nil erases moves draws erases* moves*))))
