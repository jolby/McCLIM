;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2016-2017 Alessandro Serra <gas2serra@gmail.com>
;;;  (c) copyright 2017-2018 Cyrus Harmon <cyrus@bobobeach.com>
;;;  (c) copyright 2019 José Ronquillo Rivera <josrr@ymail.com>
;;;  (c) copyright 2019-2020 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;  (c) copyright 2017-2023 Daniel Kochmanski <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; A collection of tests for various drawing functions with timing and across
;;; multiple backends.

(defpackage "CLIM-DEMO.DRAWING-TESTS"
  (:use "CLIM-LISP" "CLIM" "CLIM-EXTENSIONS")
  (:import-from #:alexandria
                #:symbolicate
                #:with-gensyms
                #:when-let
                #:when-let*)
  (:export
   #:drawing-tests))

(in-package #:clim-demo.drawing-tests)


;;; Test database

(defparameter *drawing-tests-categories* nil)
(defparameter *drawing-tests* (make-hash-table))

(defparameter *width* 500)
(defparameter *height* 700)
(defparameter *clip* (make-rectangle* 0 0 *width* *height*))

(defstruct drawing-test category name description display-function)

(defun drawing-test-keyname (category name)
  (symbolicate category "-" name))

(defun lcurry (fun &rest args)
  (lambda (&rest rest) (apply fun (append args rest))))

(defun rcurry (fun &rest args)
  (lambda (&rest rest) (apply fun (append rest args))))

(defun ensure-drawing-test (cont category name description)
  (check-type category string)
  (check-type name string)
  (check-type description string)
  (setf (gethash (drawing-test-keyname category name) *drawing-tests*)
        (make-drawing-test :category category
                           :name name
                           :description description
                           :display-function cont))
  (pushnew category *drawing-tests-categories*))

(defmacro define-drawing-test (category name (frame stream &rest arglist) description &body body)
  `(ensure-drawing-test (lambda (,frame ,stream ,@arglist) ,@body)
                        ,category ,name ,description))


;;; Display

(defclass drawing-app-pane (clim-stream-pane)
  ((draw-function :initarg :draw-function :reader draw-function))
  (:default-initargs :min-width *width* :width *width* :max-width *width*
                     :min-height *height* :height *height* :max-height *height*
                     :display-function 'redisplay-sheet
                     :display-time :command-loop
                     :end-of-line-action :allow
                     :end-of-page-action :allow))

(defun redisplay-sheet (frame stream)
  (when-let ((item (slot-value frame 'current-selection)))
    (%call-1-test (draw-function stream) frame stream item)))

(defun %call-1-test (cont frame output item)
  (restart-bind ((skip (lambda () (return-from %call-1-test))
                       :report-function (lambda (stream)
                                          (format stream "skip ~a-~a"
                                                  (drawing-test-category item)
                                                  (drawing-test-name item)))))
    (handler-bind ((serious-condition
                     (lambda (condition)
                       (let ((description (get-frame-pane frame 'description))
                             (name (class-name (class-of output))))
                         (with-drawing-options (description :ink +red+)
                           (format description "~&~a [~a]:~%~a~%" name (class-name (class-of condition)) condition)))
                       (when (options-intercept-p frame)
                         (return-from %call-1-test))))
                   (warning
                     (lambda (condition)
                       (let ((description (get-frame-pane frame 'description)))
                         (with-drawing-options (description :ink +dark-violet+)
                           (format description "~&~a~%" condition)
                           (muffle-warning condition))))))
      (funcall cont frame output item))))

(defun %draw-1-test (frame output item)
  (with-drawing-options (output :clipping-region *clip*)
    (draw-design output *clip* :filled t :ink +grey90+)
    (funcall (drawing-test-display-function item) frame output)))

(defun %draw-direct (frame output item)
  (%draw-1-test frame output item))

(defun %draw-raster (frame output item)
  (let ((pattern (clime:with-output-to-drawing-stream
                     (stream :raster :pattern
                             :width *width* :height *height*
                             :end-of-line-action :allow
                             :end-of-page-action :allow)
                   (%draw-1-test frame stream item))))
    (draw-design output pattern)))

(defun %draw-output (frame directory item)
  (let ((backend-symbol (gadget-value (find-pane-named frame 'backend-selector)))
        (common-args (list :width *width* :height *height*
                           :end-of-line-action :allow
                           :end-of-page-action :allow)))
    (labels ((path (ext)
               (make-pathname :directory directory
                              :name (format nil "~a-~a"
                                            (drawing-test-category item)
                                            (drawing-test-name item))
                              :type ext))
             (drawing-test-properties ()
               (ecase backend-symbol
                 (:ps  (values :ps     (path "eps") (list* :device-type :eps common-args)))
                 (:pdf (values :pdf    (path "pdf") (list* common-args)))
                 (:svg (values :svg    (path "svg") (list* common-args)))
                 (:png (values :raster (path "png") (list* :format :png common-args))))))
      (multiple-value-bind (backend destination options) (drawing-test-properties)
        (with-application-frame (frame)
          (apply #'clime:invoke-with-output-to-drawing-stream
                 (lambda (stream)
                   (with-slots (category name description) item
                     (drawing-test-print-log "~&Writing ~A... " destination)
                     (%draw-1-test frame stream item)
                     (drawing-test-print-log "DONE.~%")))
                 backend destination options))))))


;;; Frame

(define-application-frame drawing-tests ()
  ((intercept-p :initform t)
   (current-selection :initform nil)
   (application-frame-backend :initform :clx-ttf)
   (frames :initform (make-hash-table)))
  (:reinitialize-frames t)
  (:menu-bar nil)
  (:panes
   (category-test-pane
    (vertically (:equalize-width t)
      (labelling (:label "Category")
        (scrolling (:scroll-bar :vertical)
          (make-pane 'list-pane
                     :name 'category-selector
                     :value nil
                     :name-key #'identity
                     :items (reverse *drawing-tests-categories*)
                     :value-changed-callback '%update-category-selection)))
      (labelling (:label "Tests")
        (scrolling (:scroll-bar :vertical)
          (make-pane 'list-pane
                     :name 'test-selector
                     :mode :exclusive
                     :name-key #'drawing-test-name
                     :items nil
                     :value-changed-callback '%update-selection)))))
   (options-pane
    (vertically ()
      (labelling (:label "Options")
        (vertically ()
          (make-pane :toggle-button :label "Intercept conditions and print a message"
                                    :value t
                                    :value-changed-callback '%update-condition-option)
          (make-pane :toggle-button :label "Side by side view with the renderer output"
                                    :value-changed-callback '%update-side-by-side-view
                                    :value t)))
      +fill+
      (labelling (:label "Run in a drawing stream")
        (horizontally ()
          (make-pane 'option-pane
                     :name 'backend-selector
                     :value :ps
                     :name-key #'symbol-name
                     :items '(:ps :pdf :svg :png))
          (make-pane 'push-button
                     :label "Run"
                     :activate-callback '%run-in-backend)
          (make-pane 'push-button
                     :label "Run All (/tmp/*.*)"
                     :activate-callback (lambda (x)
                                          (declare (ignore x))
                                          (with-application-frame (frame)
                                            (loop for test being the hash-values of *drawing-tests*
                                                  do (%call-1-test '%draw-output frame "tmp" test)))))))
      (labelling (:label "Run in a separate application frame")
        (horizontally (:name 'server-port-vbox)
          (make-pane 'option-pane
                     :value :clx-ttf
                     :name-key (lambda (name) (string-capitalize (symbol-name name)))
                     :items '(:clx-ttf :clx-fb :custom)
                     :value-changed-callback '%update-application-frame-backend)
          (make-pane 'push-button
                     :label "Run"
                     :activate-callback '%run-in-separate-application-frame)))))
   (backend-pane
    (labelling (:label "Backend")
      (make-pane 'drawing-app-pane
                 :name 'backend-output
                 :draw-function '%draw-direct)))
   (render-pane
    (labelling (:label "Render")
      (make-pane 'drawing-app-pane
                 :name 'render-output
                 :draw-function '%draw-raster)))
   (description
    (make-clim-stream-pane :type :application
                           :name 'description
                           :display-time nil
                           :scroll-bars :vertical
                           :label "Description"
                           :borders nil
                           :end-of-line-action :wrap*
                           :end-of-page-action :scroll)))
  (:layouts
   (default
    (vertically ()
      (horizontally ()
        (1/3 (vertically ()
               (480 category-test-pane)
               options-pane))
        (1/3 backend-pane)
        (1/3 render-pane))
      (240 description)))))

(define-application-frame drawing-app-frame ()
  ((backend :initform :clx-ttf :initarg :backend)
   (current-selection :initform nil :initarg :current-selection))
  (:pane (make-pane 'drawing-app-pane :name 'backend-output)))

(defgeneric options-intercept-p (frame)
  (:method ((frame drawing-tests))
    (slot-value frame 'intercept-p))
  (:method ((frame drawing-app-frame))
    (options-intercept-p (frame-parent frame))))

(defvar *list-pane-up-kludge-p* nil)

(defun list-pane-up (pane-name)
  (let* ((pane (find-pane-named *application-frame* pane-name))
         (items (clime:list-pane-items pane))
         (current (gadget-value pane))
         (pos (when current (position current items))))
    (when (and pos (not (zerop pos)))
      (setf (gadget-value pane :invoke-callback t)
            (elt items (1- pos))))))

(defun list-pane-down (pane-name)
  (let* ((pane (find-pane-named *application-frame* pane-name))
         (items (clime:list-pane-items pane))
         (current (gadget-value pane))
         (pos (when current (position current items))))
    (when (and pos (< pos (1- (length items))))
      (setf (gadget-value pane :invoke-callback t)
            (elt items (1+ pos))))))

(define-drawing-tests-command com-update-selection ((item 't))
  (with-application-frame (frame)
    (with-slots (current-selection) frame
      (setf current-selection item))
    (let ((description (get-frame-pane frame 'description)))
      (print-description description item))))

(define-drawing-tests-command (com-drawing-tests-change-category-up :keystroke (:up :meta)) ()
  (list-pane-up 'category-selector))

(define-drawing-tests-command (com-drawing-tests-change-category-down :keystroke (:down :meta)) ()
  (list-pane-down 'category-selector))

(define-drawing-tests-command (com-drawing-tests-change-test-up :keystroke :up) ()
  (unless (list-pane-up 'test-selector)
    (let ((*list-pane-up-kludge-p* t))
      (list-pane-up 'category-selector))))

(define-drawing-tests-command (com-drawing-tests-change-test-down :keystroke :down) ()
  (unless (list-pane-down 'test-selector)
    (list-pane-down 'category-selector)))

(defun %run-in-backend (this-gadget)
  (declare (ignore this-gadget))
  (with-application-frame (frame)
    (when-let ((test (slot-value frame 'current-selection)))
      (%call-1-test '%draw-output frame "tmp" test))))

(defun %run-in-separate-application-frame (this-gadget)
  (declare (ignore this-gadget))
  (labels ((string-to-server-path (string)
             (when (and string (> (length string) 0))
               (let ((server-path (read-from-string (concatenate 'string "(" string ")"))))
                 (when (and server-path (listp server-path) (keywordp (car server-path)))
                   server-path)))))
    (with-slots (current-selection application-frame-backend frames)
        *application-frame*
      (when (and current-selection (null (gethash current-selection frames)))
        (when-let* ((server-path (if (eq :custom application-frame-backend)
                                     (string-to-server-path (gadget-value
                                                             (find-pane-named *application-frame*
                                                                              'server-path)))
                                     (list application-frame-backend)))
                    (port (handler-case (find-port :server-path server-path)
                            (error () nil)))
                    (frame-manager (find-frame-manager :port port))
                    (app-frame (make-application-frame 'drawing-app-frame
                                                       :calling-frame *application-frame*
                                                       :frame-manager frame-manager
                                                       :current-selection current-selection
                                                       :backend application-frame-backend
                                                       :calling-frame *application-frame*)))
          (setf (gethash current-selection frames) app-frame)
          (run-frame-top-level app-frame)
          (remhash current-selection frames))))))

(defun %update-application-frame-backend (pane item)
  (declare (ignore pane))
  (with-slots (application-frame-backend) *application-frame*
    (setf application-frame-backend item)
    (let ((vbox (find-pane-named *application-frame* 'server-port-vbox)))
      (if (eq item :custom)
          (sheet-adopt-child vbox
                             (spacing (:name 'server-port-pane
                                       :thickness 6)
                               (horizontally ()
                                 (1/3 (make-pane 'label-pane
                                                 :label "Server port"))
                                 (2/3 (clime:lowering ()
                                        (make-pane 'text-field-pane
                                                   :name 'server-path
                                                   :value ""
                                                   :activate-callback #'%run-in-separate-application-frame))))))
          (when-let ((pane (find-pane-named *application-frame* 'server-port-pane)))
            (sheet-disown-child vbox pane))))))

(defun %update-condition-option (this-gadget value)
  (declare (ignore this-gadget))
  (with-slots (intercept-p) *application-frame*
    (setf intercept-p value)))

(defun %update-side-by-side-view (this-gadget value)
  (declare (ignore this-gadget))
  (let ((render (get-frame-pane *application-frame* 'render-output)))
    (setf (sheet-enabled-p render) value)))

(defun print-description (description item)
  (with-text-style (description (make-text-style :sans-serif :bold :normal))
    (format description "~&~A / ~A:" (drawing-test-category item) (drawing-test-name item)))
  (with-text-style (description (make-text-style :sans-serif :roman :normal))
    (when-let ((test-description (drawing-test-description item)))
      (format description " ~A~%" test-description))))

(defun %update-selection (pane item)
  (declare (ignore pane))
  (with-application-frame (frame)
    (execute-frame-command frame `(com-update-selection ,item))))

(defun %update-category-selection (gadget value)
  (declare (ignore gadget))
  (let* ((test-selector (find-pane-named *application-frame* 'test-selector))
         (new-items (sort (loop for x being the hash-values of *drawing-tests*
                                when (string= value (drawing-test-category x))
                                  collect x)
                          #'string< :key #'drawing-test-name))
         (current-item (if *list-pane-up-kludge-p*
                           (first (last new-items))
                           (first new-items))))
    (setf (clime:list-pane-items test-selector) new-items
          (gadget-value test-selector :invoke-callback t) current-item)))

(defun run-drawing-tests ()
  (run-frame-top-level (make-application-frame 'drawing-tests)))

(defun drawing-test-print-log (fmt &rest args)
  (when *application-frame*
    (let ((description (get-frame-pane *application-frame* 'description)))
      (apply #'format description fmt args)
      (finish-output description))))


;;;
;;; Utility functions
;;;

(defun make-random-col ()
  (make-rgb-color (/ (random 255) 255)
                  (/ (random 255) 255)
                  (/ (random 255) 255)))

(defun make-random-alpha ()
  (make-rgb-color (/ (random 255) 255)
                  (/ (random 255) 255)
                  (/ (random 255) 255)))

(defun draw-rosette2 (stream x y radius n &rest drawing-options)
  (loop with alpha = (/ (* 2 pi) n)
        and radius = (/ radius 2)
        for i below n
        do (apply #'draw-circle* stream
                  (+ (* radius (cos (* alpha i))) x)
                  (+ (* radius (sin (* alpha i))) y)
                  radius
                  :filled nil
                  drawing-options)))

(defun test-simple-clipping-region (stream draw-fn)
  (let ((cr (make-rectangle* 50 50 (- *width* 50) (- *height* 50))))
    (with-bounding-rectangle* (min-x min-y max-x max-y)
        cr
      (draw-rectangle* stream (- min-x 10) (- min-y 10) (+ max-x 10) (+ max-y 10)
                       :line-thickness 2 :filled t :ink +green+)
      (draw-rectangle* stream min-x min-y max-x max-y :line-thickness 1 :filled nil)
      (with-drawing-options (stream :clipping-region cr)
        (draw-rectangle* stream min-x min-y max-x max-y :filled t :ink +grey60+)
        (loop repeat 30 do (funcall draw-fn stream))))))

(defun test-simple-scale-region (stream draw-fn)
  (let ((y 100))
    (dolist (sc '(0.3 0.5 1 1.5))
      (draw-text* stream (format nil "~a " sc) 20 y)
      (draw-rectangle* stream 140 (- y 60) 260 (+ y 60) :ink +grey20+ :filled nil)
      (draw-rectangle* stream 290 (- y 60) 410 (+ y 60) :ink +grey20+ :filled nil)
      (with-scaling (stream sc sc (make-point 200 y))
        (funcall draw-fn stream 200 y))
      (with-scaling (stream sc sc (make-point 300 (- y 50)))
        (funcall draw-fn stream 350 y))
      (draw-point* stream 200 y :ink +red+ :line-thickness 5)
      (draw-point* stream 300 (- y 50) :ink +red+ :line-thickness 5)
      (setf y (+ 150 y)))))

(defun test-simple-rotation-region (stream draw-fn)
  (let ((y 100))
    (dolist (sc (list 0 (/ pi 8) (/ pi 6) (/ pi 4)))
      (draw-text* stream (format nil "~2$" sc) 20 y)
      (draw-rectangle* stream 140 (- y 60) 260 (+ y 60) :ink +grey20+ :filled nil)
      (draw-rectangle* stream 290 (- y 60) 410 (+ y 60) :ink +grey20+ :filled nil)
      (with-rotation (stream sc (make-point 200 y))
        (funcall draw-fn stream 200 y))
      (with-rotation (stream sc (make-point 300 (- y 50)))
        (funcall draw-fn stream 350 y))
      (draw-point* stream 200 y :ink +red+ :line-thickness 5)
      (draw-point* stream 300 (- y 50) :ink +red+ :line-thickness 5)
      (setf y (+ 150 y)))))


;;;
;;; Testing
;;;

;;;
;;; Testing points
;;;

(define-drawing-test "Point" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lu '(:normal :point :coordinate))
      (dolist (lt '(1 5 6 7 10))
        (with-drawing-options (stream :line-thickness lt :line-unit lu)
          (draw-text* stream (format nil "~A ~A" lu lt) 20 y)
          (let ((x-positions '(150 170 190 210 230 250 270 290)))
            (let ((position-seq
                    (mapcan #'(lambda (x) (list x y))
                            x-positions)))
              (draw-points* stream position-seq))
            (dolist (x-pos x-positions)
              (draw-point* stream x-pos (+ 10 y)))
            (let ((point-seq (mapcar #'(lambda (x) (make-point x (+ 20 y)))
                                     x-positions)))
              (draw-points stream point-seq)
              (dolist (p point-seq)
                (draw-point stream (make-point (point-x p) (+ 10 (point-y p)))))))
          (setf y (+ 40 y)))))))

(define-drawing-test "Point" "Scaling" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (sc '(1 0.5 1.5))
      (dolist (lu '(:normal :point :coordinate))
        (dolist (lt '(5))
          (with-scaling (stream sc sc (make-point 20 y))
            (with-drawing-options (stream :line-thickness lt :line-unit lu)
              (draw-text* stream (format nil "~A ~A ~A" sc lu lt) 20 y)
              (let ((x-positions '(250 260 270 280 290)))
                (dolist (x-pos x-positions)
                  (draw-point* stream x-pos y)))))
          (setf y (+ 50 y)))))))

(define-drawing-test "Point" "Transformation" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (with-drawing-options (stream :line-thickness 1)
      (draw-line* stream 230 (- y 10) 230 470)
      (draw-line* stream 310 (- y 10) 310 470))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (tr '((0 . 0) (-10 . 0) (0 . 10)))
        (dolist (ro '(0 0.2 0.5))
          (draw-line* stream 230 (- y 10) 310 (- y 10) :line-thickness 1 :ink +grey22+)
          (draw-text* stream (format nil "~A ~A" tr ro) 20 y)
          (with-translation (stream (car tr) (cdr tr))
            (with-rotation (stream ro (make-point 250 y))
              (let ((x-positions '(250 260 270 280 290)))
                (dolist (x-pos x-positions)
                  (draw-point* stream x-pos y)))))
          (setf y (+ 50 y)))))))

(define-drawing-test "Point" "Clipping" (frame stream)
    #.(format nil "Points should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
    (declare (ignore frame))
    (test-simple-clipping-region
     stream (lambda (stream)
              (draw-point* stream
                           (random *width*) (random *height*)
                           :ink (make-random-col)
                           :line-thickness (random 100)))))

;;;
;;;
;;;

(define-drawing-test "Line" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lc '(:round :butt :square :no-end-point))
      (dolist (lt '(1 3 5 7))
        (with-drawing-options (stream :line-thickness lt :line-cap-shape lc)
          (draw-text* stream (format nil "~A ~A" lc lt) 20 y)
          (let ((x-positions '(150 300)))
            (let ((position-seq
                    (mapcan (lambda (x) (list x y (+ x 100) y))
                            x-positions)))
              (draw-lines* stream position-seq))
            (dolist (x-pos x-positions)
              (draw-line* stream x-pos (+ 10 y) (+ x-pos 100) (+ 10 y)))
            (let ((point-seq (mapcan (lambda (x) (list (make-point x (+ 20 y))
                                                       (make-point (+ x 100) (+ 20 y))))
                                     x-positions)))
              (draw-lines stream point-seq)
              (dolist (x-pos x-positions)
                (draw-line stream
                           (make-point x-pos (+ 30 y))
                           (make-point (+ x-pos 100) (+ 30 y))))))
          (setf y (+ 40 y)))))))

(define-drawing-test "Line" "Dashes" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lc '(:round :butt :square))
      (dolist (ld '( (5 3) (8 8) (5 3 3 5)))
        (dolist (lt '(1 3 5))
          (with-drawing-options (stream :line-thickness lt
                                        :line-dashes ld
                                        :line-cap-shape lc)
            (draw-text* stream (format nil "~A ~A ~A" ld lt lc) 20 y)
            (draw-line* stream 170 y 450 y))
          (setf y (+ 20 y)))))))

(define-drawing-test "Line" "Transformation" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (with-drawing-options (stream :line-thickness 1)
      (draw-line* stream 200 (- y 10) 200 470)
      (draw-line* stream 350 (- y 10) 350 470))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (tr '((0 . 0) (-10 . 0) (0 . 10)))
        (dolist (ro '(0 0.2 0.5))
          (draw-line* stream 230 (- y 10) 310 (- y 10) :line-thickness 1 :ink +grey22+)
          (draw-text* stream (format nil "~A ~A" tr ro) 20 y)
          (with-translation (stream (car tr) (cdr tr))
            (with-rotation (stream ro (make-point 220 y))
              (draw-line* stream 220 y 330 y)))
          (setf y (+ 50 y)))))))

(define-drawing-test "Line" "Clipping" (frame stream)
  #.(format nil "Lines should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (let ((x (random *width*))
                  (y (random *height*)))
              (draw-line* stream
                          x y
                          (+ (random 100)  x) (+ (random 100) y)
                          :ink (make-random-col)
                          :line-thickness (random 10))))))

(define-drawing-test "Line" "Unit" (frame stream)
    "Lines drawn with different line-unit values without (left column) and with (right column) the scaling transformation applied (1/2 1/2).

line-thickness and line-dashes with line-unit :COORDINATE should depend on a transformation, otherwise they should be independent. Line coordinates are always subject of the transformation. line-thickness is 8, line-dashes are T and (8 12 8 4) for first and third line accordingly."
  (declare (ignore frame))
  (loop with dashes = '(8 12 8 4)
        for lu in '(:normal :point :coordinate)
        for dy in '(20 170 320)
        do (draw-text* stream (format nil "~s" lu) 20 dy)
           (with-translation (stream 150 dy)
             (with-drawing-options (stream :line-thickness 8 :line-unit lu)
               (draw-line* stream 0 0 100 0 :line-dashes t)
               (draw-line* stream 0 30 100 30)
               (draw-line* stream 0 60 100 120 :line-dashes dashes)))
           (with-translation (stream 300 dy)
             (with-drawing-options (stream :line-thickness 8 :line-unit lu
                                           :transformation (make-scaling-transformation 1/2 1/2))
               (draw-line* stream 0 0 100 0 :line-dashes t)
               (draw-line* stream 0 30 100 30)
               (draw-line* stream 0 60 100 100 :line-dashes dashes)))))
;;;
;;; Polygon
;;;

(define-drawing-test "Polygon" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (filled-val '(nil t))
      (dolist (closed-val '(nil t))
        (with-drawing-options (stream :line-thickness 1)
          (draw-polygon* stream `(50 ,y 100 ,y 90 ,(+ y 30) 70 ,(+ y 35) 60 ,(+ y 30))
                         :filled filled-val
                         :closed closed-val)
          (incf y 40))))
    (dolist (filled-val '(nil t))
      (dolist (closed-val '(nil t))
        (with-drawing-options (stream :line-thickness 4)
          (draw-polygon* stream `(50 ,y 100 ,y 90 ,(+ y 30) 70 ,(+ y 35) 60 ,(+ y 30))
                         :filled filled-val
                         :closed closed-val)
          (incf y 45))))
    (dolist (filled-val '(nil t))
      (dolist (closed-val '(nil t))
        (with-drawing-options (stream :line-thickness 10 :ink +red+)
          (draw-polygon* stream `(50 ,y 100 ,y 90 ,(+ y 30) 70 ,(+ y 35) 60 ,(+ y 30))
                         :filled filled-val
                         :closed closed-val)
          (incf y 50))))))


(define-drawing-test "Polygon" "Cap Shape"  (frame stream)
    ""
  (declare (ignore frame))
  (flet ((draw (angle line-joint-shape)
           (let ((v (* 50 (tan angle))))
             (draw-polygon* stream (list 20 0 100 0 50 v)
                            :closed nil
                            :filled nil
                            :line-thickness 20
                            :line-joint-shape line-joint-shape
                            :line-cap-shape :round)
             (draw-polygon* stream (list 20 0 100 0 50 v)
                            :closed nil
                            :filled nil
                            :line-thickness 0.01
                            :ink +green+))))
    (loop with dag = 2
          with da = (* pi (/ dag 180))
          for i from -10 to 10
          for a = (* i da)
          unless (= i 0)
          do (with-translation (stream 10 (+ 30 (* 32 (+ 10 i))))
               (draw a :miter)
               (with-translation (stream 170 0)
                 (draw a :bevel))
               (with-translation (stream 320 0)
                 (draw a :round))))))


(define-drawing-test "Polygon" "Clipping" (frame stream)
    #.(format nil "Polygons should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (let ((v (mapcan (lambda (x)
                               (declare (ignore x))
                               (list (random *width*)
                                     (random *height*)))
                             '(1 2 3))))
              (draw-polygon* stream v :closed t
                                      :filled t
                                      :line-thickness (random 10)
                                      :ink (make-random-col))))))
(define-drawing-test "Polygon" "Scale" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-scale-region
   stream (lambda (stream cx cy)
            (draw-polygon* stream (list (- cx 50) (- cy 50)
                                        (- cx 30) (- cy 40)
                                        (- cx 20) (- cy 20)
                                        cx cy
                                        (+ cx 10) (+ cy 40)
                                        (+ cx 50) (+ cy 50))
                           :closed nil
                           :filled nil
                           :line-thickness 4))))


(define-drawing-test "Polygon" "Rotation" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-rotation-region
   stream (lambda (stream cx cy)
            (draw-polygon* stream (list (- cx 50) (- cy 50)
                                        (- cx 30) (- cy 40)
                                        (- cx 20) (- cy 20)
                                        cx cy
                                        (+ cx 10) (+ cy 40)
                                        (+ cx 50) (+ cy 50))
                           :closed nil
                           :filled nil
                           :line-thickness 4))))

;;;
;;; Bezigon
;;;

(define-drawing-test "Bezigon" "Basic"
  (frame stream)
  "First column: three bezigons, second column: three polybeziers."
  (declare (ignore frame))
  (labels ((doit (&rest options)
             (apply #'climi::draw-bezigon* stream '( 50 50
                                                    150 50
                                                    50 150
                                                    150 150)
                    options))
           (translated-doit (x y &rest options)
             (with-translation (stream x y)
               (apply #'doit options))))
    (translated-doit 0 0)
    (translated-doit 0 200 :ink +blue+)
    (with-rotation (stream (/ pi 6) (make-point 100 500))
      (translated-doit 0 400))

    (translated-doit 200 0 :filled nil)
    (translated-doit 200 200 :filled nil)
    (translated-doit 200 400 :filled nil
                             :line-dashes '(10)
                             :line-thickness 3)))


;;;
;;; Rectangle
;;;

(define-drawing-test "Rectangle" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lc '(:round :bevel :miter))
      (dolist (lt '(5 9))
        (with-drawing-options (stream :line-thickness lt :line-joint-shape lc)
          (draw-text* stream (format nil "~A ~A" lc lt) 20 y)
          (let ((x-positions '(150 300)))
            (let ((position-seq
                    (mapcan (lambda (x) (list x y (+ x 100) (+ 15 y)))
                            x-positions)))
              (draw-rectangles* stream position-seq :ink +yellow+))
            (dolist (x-pos x-positions)
              (draw-rectangle* stream x-pos (+ 25 y) (+ x-pos 100) (+ 40 y)
                               :ink +green+
                               :filled nil))
            (let ((point-seq (mapcan (lambda (x) (list (make-point x (+ 50 y))
                                                       (make-point (+ x 100) (+ 65 y))))
                                     x-positions)))
              (draw-rectangles stream point-seq :ink +blue+))
            (dolist (x-pos x-positions)
              (draw-rectangle stream
                              (make-point x-pos (+ 75 y))
                              (make-point (+ x-pos 100) (+ 90 y))
                              :ink +red+
                              :filled nil)))
          (setf y (+ 115 y)))))))

(define-drawing-test "Rectangle" "Dashes" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lj '(:round :bevel :miter))
      (dolist (ld '( (5 3) (8 8) (5 3 3 5)))
        (dolist (lt '(2 7))
          (with-drawing-options (stream :line-thickness lt :line-joint-shape lj :line-dashes ld)
            (draw-text* stream (format nil "~A ~A ~A" ld lj lt) 20 y)
            (draw-rectangle* stream 200 (+ 10 y) 450 (+ 35 y)
                             :filled nil)
            (setf y (+ 40 y))))))))

(define-drawing-test "Rectangle" "Clipping" (frame stream)
    #.(format nil "Rectangles should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (let ((x (random *width*))
                  (y (random *height*)))
              (draw-rectangle* stream
                               x y
                               (+ (random 100) x) (+ (random 100) y)
                               :ink (make-random-col)
                               :line-thickness (random 10)
                               :filled t)))))

(define-drawing-test "Rectangle" "Scale" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-scale-region
   stream (lambda (stream cx cy)
            (draw-rectangle* stream
                             (- cx 50) (- cy 50)
                             (+ cx 50) (+ cy 50)
                             :line-thickness 4
                             :filled nil))))

(define-drawing-test "Rectangle" "Rotation" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-rotation-region
   stream (lambda (stream cx cy)
            (draw-rectangle* stream
                             (- cx 50) (- cy 50)
                             (+ cx 50) (+ cy 50)
                             :line-thickness 4
                             :filled nil))))


;;;
;;; Ellipse
;;;

(define-drawing-test "Ellipse" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (lc '(:round :butt :square))
      (dolist (lt '(1 3 7))
        (with-drawing-options (stream :line-thickness lt :line-cap-shape lc)
          (draw-text* stream (format nil "~A ~A" lc lt) 20 y)
          (draw-ellipse* stream 150 y 30 0 0 10 :filled nil
                         :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-ellipse* stream 230 y 30 0 0 10 :filled t
                         :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-ellipse stream (make-point 310 y) 30 0 0 10 :filled nil
                        :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-ellipse stream (make-point 390 y) 30 0 0 10 :filled t
                        :start-angle 0 :end-angle (/ (* 6 pi) 4)))
        (setf y (+ 60 y))))))

(define-drawing-test "Ellipse" "Dashes" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (ld '( (5 3) (8 8)))
      (dolist (lt '(2 7 10))
        (with-drawing-options (stream :line-thickness lt :line-dashes ld)
          (draw-text* stream (format nil "~A ~A" ld lt) 20 y)
          (draw-ellipse* stream 150 (+ 10 y) 0 30 50 0
                         :filled nil)
          (draw-ellipse* stream 270 (+ 10 y) 0 30 50 0 :start-angle (/ pi 2) :end-angle pi
                         :filled nil)
          (draw-ellipse* stream 390 (+ 10 y) 0 30 50 0 :start-angle (- (/ pi 2)) :end-angle pi
                         :filled nil)
          (setf y (+ 80 y)))))))

(define-drawing-test "Ellipse" "Clipping" (frame stream)
    #.(format nil "Ellipses should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (draw-ellipse* stream (random *width*) (random *height*)
                           (+ 1 (random 50)) 0 0 (+ 1 (random 50))
                           :line-thickness (random 5)
                           :ink (make-random-col)
                           :filled t))))

(define-drawing-test "Ellipse" "Scale" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-scale-region
   stream (lambda (stream cx cy)
            (draw-ellipse* stream cx cy 50 0 0 30
                           :line-thickness 4 :filled nil))))

(define-drawing-test "Ellipse" "Rotation" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-rotation-region
   stream (lambda (stream cx cy)
            (draw-ellipse* stream cx cy 50 0 0 30
                           :line-thickness 4 :filled nil))))

(define-drawing-test "Ellipse" "Slope line intersection" (frame stream)
    "Ellipse with rotation and limited angle is surrounded by its bounding rectangle. Slope lines go through the sheet and the intersections of lines with the ellipse are drawn in different color and thickness."
  (declare (ignore frame))
  (let* ((cx (/ *width* 2))
         (cy (/ *height* 2))
         (start-angle (/ pi 8))
         (end-angle (+ (* 3 (/ pi 2)) (/ pi 4)))
         (ellipse (make-ellipse* cx cy
                                 100 -200
                                 -100 -50
                                 :start-angle start-angle
                                 :end-angle end-angle))
         (clip-rect (make-rectangle* 0 0 *width* *height*))
         (line-distance 50))
    (with-bounding-rectangle* (min-x min-y max-x max-y) ellipse
      (draw-rectangle* stream min-x min-y max-x max-y
                       :ink +dark-blue+ :line-thickness 2 :filled nil)
      (draw-design stream ellipse :ink +gray+)
      (dotimes (v (round (/ *height* (/ line-distance 2))))
        (let* ((tr (make-translation-transformation
                    0 (* (* v line-distance) (sqrt 2))))
               (line (make-line* 0 (- *height*) *width* 0))
               (line (transform-region tr line))
               (line (region-intersection line clip-rect)))
          (draw-design stream line)
          (draw-design stream (region-intersection ellipse line)
                       :ink +dark-red+ :line-thickness 5)))
      (dotimes (v (round (/ *height* (/ line-distance 2))))
        (let* ((tr (make-translation-transformation
                    0 (* (* v line-distance) (sqrt 2))))
               (line (make-line* 0 0 *width* (- *height*)))
               (line (transform-region tr line))
               (line (region-intersection line clip-rect)))
          (draw-design stream line)
          (draw-design stream (region-intersection ellipse line)
                       :ink +dark-green+ :line-thickness 5))))))

(define-drawing-test "Ellipse" "xy-line intersection" (frame stream)
    "Ellipse with rotation and limited angle is surrounded by its bounding rectangle. Horizontal and vertical lines go through the sheet and the intersections of lines with the ellipse are d1rawn in different color and thickness."
  (declare (ignore frame))
  (let* ((cx (/ *width* 2))
         (cy (/ *height* 2))
         (start-angle (/ pi 8))
         (end-angle (+ (* 3 (/ pi 2)) (/ pi 4)))
         (ellipse (make-ellipse* cx cy
                                 100 -200
                                 -100 -50
                                 :start-angle start-angle
                                 :end-angle end-angle))
         (clip-rect (make-rectangle* 0 0 *width* *height*))
         (line-distance 50))
    (with-bounding-rectangle* (min-x min-y max-x max-y) ellipse
      (draw-rectangle* stream min-x min-y max-x max-y
                       :ink +dark-blue+ :line-thickness 2 :filled nil)
      (draw-design stream ellipse :ink +gray+)
      (dotimes (v (round (/ *height* (/ line-distance 2))))
        (let* ((tr (make-translation-transformation 0 (* v line-distance)))
               (line (make-line* 0 0 *width* 0))
               (line (transform-region tr line))
               (line (region-intersection line clip-rect)))
          (draw-design stream line)
          (draw-design stream (region-intersection ellipse line)
                       :ink +dark-red+ :line-thickness 5)))
      (dotimes (h (round (/ *width* (/ line-distance 2))))
        (let* ((tr (make-translation-transformation (* h line-distance) 0))
               (line (make-line* 0 0 0 *height*))
               (line (transform-region tr line))
               (line (region-intersection line clip-rect)))
          (draw-design stream line)
          (draw-design stream (region-intersection ellipse line)
                       :ink +dark-green+ :line-thickness 5))))))

(define-drawing-test "Ellipse" "Angle transformations" (frame stream)
    "Uses internal interfaces. We should see 6 ellipses with limited angle. First four should be filled and should have angle radius drawn. Last two should not be filled (and no angle radius is drawn). Each ellipse is bound by its bounding rectangle and surrounded by four points marking where min-x, max-x, min-y and max-y are (extremum points) are."
  (declare (ignore frame))
  (let* ((sa (/ pi 2))
         (ea (+ pi (* 3 (/ pi 4))))
         (ellipse-1 (make-ellipse* 0 0 +40 -80 -40 -20 :start-angle sa :end-angle ea))
         (ellipse-2 (make-ellipse* 0 0 +40 -80 +40 +20 :start-angle sa :end-angle ea))
         (ellipse-3 (make-ellipse* 0 0 -40 -20 +40 +80 :start-angle sa :end-angle ea))
         (ellipse-4 (make-ellipse* 0 0 +40 +20 -40 +80 :start-angle sa :end-angle ea)))
    (flet ((draw-el (el x y rays-p &rest options)
             (with-translation (stream x y)
               (multiple-value-bind (x-min y-min x-max y-max)
                   (bounding-rectangle* el)
                 (draw-point* stream x-min 0 :line-thickness 10 :ink +dark-red+)
                 (draw-point* stream x-max 0 :line-thickness 10 :ink +dark-red+)
                 (draw-point* stream 0 y-min :line-thickness 10 :ink +dark-blue+)
                 (draw-point* stream 0 y-max :line-thickness 10 :ink +dark-blue+))
               (draw-design stream (bounding-rectangle el)
                            :line-thickness 3 :ink +dark-goldenrod+ :filled nil)
               (apply #'draw-design stream el options)
               (when rays-p
                 (draw-design stream
                              (multiple-value-call #'make-line*
                                0 0
                                (climi::%ellipse-angle->position el sa))
                              :ink +dark-green+ :line-thickness 3)
                 (draw-design stream
                              (multiple-value-call #'make-line*
                                0 0
                                (climi::%ellipse-angle->position el ea))
                              :ink +dark-red+ :line-thickness 3)))))
      (draw-el ellipse-1 100 100 t :ink +gray+)
      (draw-el ellipse-2 300 100 t :ink +gray+)
      (draw-el ellipse-3 100 300 t :ink +gray+)
      (draw-el ellipse-4 300 300 t :ink +gray+)
      (draw-el ellipse-1 100 500 nil :ink +red+ :filled nil :line-thickness 10)
      (draw-el ellipse-3 300 500 nil :ink +red+ :filled nil :line-thickness 10))))

(defparameter *center-x* (/ *width* 2))
(defparameter *center-y* (/ *height* 2))

(defun test-draw-ellipse* (sheet
                           center-x center-y
                           radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                           &rest args
                           &key start-angle
                                end-angle
                                (draw-ellipse-parameters t)
                                (ellipse-parameter-color-1 +red+)
                                (ellipse-parameter-color-2 +blue+)
                                &allow-other-keys)
  (declare (ignore start-angle end-angle))
  (apply #'draw-ellipse* sheet center-x  center-y
         radius-1-dx radius-1-dy radius-2-dx radius-2-dy
         args)
  (when draw-ellipse-parameters
    (multiple-value-bind (a b theta)
        (climi::reparameterize-ellipse radius-1-dx radius-1-dy radius-2-dx radius-2-dy)
      (draw-line* sheet center-x center-y
                  (+ center-x (* a (cos theta)))
                  (+ center-y (* a (sin theta)))
                  :ink ellipse-parameter-color-2)
      (draw-text* sheet "a"
                  (+ center-x (* (+ a 15) (cos theta)))
                  (+ center-y (* (+ a 15) (sin theta))))

      (draw-line* sheet center-x center-y
                  (+ center-x (* b (cos (+ theta (/ pi 2)))))
                  (+ center-y (* b (sin (+ theta (/ pi 2)))))
                  :ink ellipse-parameter-color-2)
      (draw-text* sheet "b"
                  (+ center-x (* (+ b 15) (cos (+ theta (/ pi 2)))))
                  (+ center-y (* (+ b 15) (sin (+ theta (/ pi 2))))))
      ;; radius 1
      (draw-line* sheet center-x center-y
                  (+ center-x radius-1-dx) (+ center-y radius-1-dy)
                  :ink ellipse-parameter-color-1)
      (draw-text* sheet "r1"
                  (+ center-x (+ radius-1-dx 5)) (+ center-y (+ radius-1-dy 5)))

      ;; radius 2
      (draw-line* sheet center-x center-y
                  (+ center-x radius-2-dx) (+ center-y radius-2-dy)
                  :ink ellipse-parameter-color-1)
      (draw-text* sheet "r2"
                  (+ center-x radius-2-dx) (+ center-y radius-2-dy))

      ;; draw parameters for reference
      (draw-text* sheet
                  (format nil "center-x: ~,3F, center-y: ~,3F"
                          center-x center-y)
                  10 30)
      (draw-text* sheet
                  (format nil "r1dx: ~,3F, r1dy: ~,3F, r2dx: ~,3F, r2dy: ~,3F"
                          radius-1-dx radius-1-dy radius-2-dx radius-2-dy)
                  10 50)
      (draw-text* sheet
                  (format nil "a: ~,3F,  b: ~,3F, theta: ~,3F (rad), ~,3F (deg)"
                          a b theta (* 180 (/ theta pi)))
                  10 70))))

(define-drawing-test "Ellipse" "Simple Ellipse 1" (frame stream)
    "An off-axis ellipse pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 -90 60 25 :filled nil
                 :line-thickness 6))


(define-drawing-test "Ellipse" "Simple Ellipse 2" (frame stream)
    "An black-filled off-axis ellipse pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 -90 60 25 :filled t
                 :line-thickness 6))

(define-drawing-test "Ellipse" "Simple Ellipse 3" (frame stream)
    "An orange-filled off-axis ellipse pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* -150 150 0 30 :ink +orange+))


(define-drawing-test "Ellipse" "Simple Ellipse 4" (frame stream)
    "An off-axis ellipse pointing to the lower right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 100 0 60
                      :ink +dark-green+ :filled nil))

(define-drawing-test "Ellipse" "Simple Ellipse 5" (frame stream)
    "An off-axis ellipse pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests radii with an angle between them of > 90 degrees."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 -100 0 60
                      :ink +dark-green+ :filled nil))

(define-drawing-test "Ellipse" "Simple Ellipse 6" (frame stream)
    "An off-axis ellipse pointing to the lower right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests drawing of long, very skinny ellipses."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 100 99 60 60
                      :ink +dark-green+ :filled nil))

(define-drawing-test "Ellipse" "Simple Ellipse 7" (frame stream)
    "An off-axis ellipse pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests radii with an angle between them of 90 degrees."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 100 -99 60 60
                      :ink +dark-green+ :filled nil))

(define-drawing-test "Ellipse" "Simple Ellipse Arc 1" (frame stream)
    "An off-axis ellipse arc pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 -90 60 25 :filled nil
                 :line-thickness 6
                 :start-angle 0 :end-angle pi))

(define-drawing-test "Ellipse" "Simple Ellipse Arc 2" (frame stream)
    "An off-axis ellipse arc pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests ellipse arcs of greater than 180 degrees. The gap in the arc should be in the lower right of the ellipse."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 150 -90 60 25 :filled nil
                 :line-thickness 6
                 :start-angle 0 :end-angle (* 6 (/ pi 4))))

(define-drawing-test "Ellipse" "Simple Ellipse Arc 3" (frame stream)
    "An off-axis ellipse arc pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests ellipse arcs of greater than 180 degrees. The gap in the arc should be in the lower right of the ellipse. This tests drawing an arc angle from 90 degrees to 180 degrees. The green arc should extend from r1 to a point above the center."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* 100 -99 60 60
                      :ink +dark-green+ :filled nil :start-angle (/ pi 4) :end-angle (/ pi 2)))

(define-drawing-test "Ellipse" "Simple Ellipse Arc 4" (frame stream)
    "An orange-filled off-axis ellipse arc pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* -150 150 0 30 :ink +orange+
                 :start-angle 0 :end-angle (/ pi 2)))

(define-drawing-test "Ellipse" "Simple Ellipse Arc 5" (frame stream)
    "An orange-filled off-axis ellipse arc pointing to the upper right. Specified radii are drawn in red from the ellipse center to the ellipse perimieter. Semi-major (a) and Semi-minor (b) axes are labeled and drawn in blue from the ellipse center to the ellipse perimeter. This tests an arc angle from 0 to 180 degrees."
  (declare (ignore frame))
  (test-draw-ellipse* stream *center-x* *center-y* -150 150 0 30 :ink +orange+
                 :start-angle 0 :end-angle pi))


;;;
;;; Circle
;;;

(define-drawing-test "Circle" "Basic" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 30))
    (dolist (lc '(:round :butt :square))
      (dolist (lt '(1 3 7))
        (with-drawing-options (stream :line-thickness lt :line-cap-shape lc)
          (draw-text* stream (format nil "~A ~A" lc lt) 20 y)
          (draw-circle* stream 150 y 25 :filled nil
                        :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-circle* stream 230 y 25 :filled t
                        :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-circle stream (make-point 310 y) 25 :filled nil
                       :start-angle 0 :end-angle (/ (* 6 pi) 4))
          (draw-circle stream (make-point 390 y) 25 :filled t
                       :start-angle 0 :end-angle (/ (* 6 pi) 4)))
        (setf y (+ 70 y))))))

(define-drawing-test "Circle" "Dashes" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (dolist (ld '( (5 3) (8 8)))
      (dolist (lt '(2 7 10))
        (with-drawing-options (stream :line-thickness lt :line-dashes ld)
          (draw-text* stream (format nil "~A ~A" ld lt) 20 y)
          (draw-circle* stream 200 (+ 10 y) 30
                        :filled nil)
          (draw-circle* stream 290 (+ 10 y) 30 :start-angle (/ pi 2) :end-angle pi
                        :filled nil)
          (draw-circle* stream 380 (+ 10 y) 30 :start-angle (- (/ pi 2)) :end-angle pi
                        :filled nil)
          (setf y (+ 80 y)))))))

(define-drawing-test "Circle" "Clipping" (frame stream)
    #.(format nil "Circles should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (draw-circle* stream (random *width*) (random *height*)
                          (+ 1 (random 50))
                          :line-thickness (random 5)
                          :ink (make-random-col)
                          :filled t))))

(define-drawing-test "Circle" "Scale" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-scale-region
   stream (lambda (stream cx cy)
            (draw-circle* stream cx cy 50 :line-thickness 4 :filled nil))))

(define-drawing-test "Circle" "Simple Circle (Filled)" (frame stream)
    "Draws a single filled circle."
  (declare (ignore frame))
  (draw-circle* stream *center-x* *center-y* 150 :ink +orange+))

(define-drawing-test "Circle" "Simple Circle (Unfilled)" (frame stream)
    "Draws a single unfilled circle."
  (declare (ignore frame))
  (draw-circle* stream *center-x* *center-y* 150 :ink +orange+ :filled nil))

(define-drawing-test "Circle" "Simple Circle Unfilled Thick" (frame stream)
    "Draws a singlue unfiled circle with a line-thickness of 5."
  (declare (ignore frame))
  (draw-circle* stream *center-x* *center-y* 150 :ink +orange+ :filled nil
                :line-thickness 5))

(define-drawing-test "Circle" "Simple Circle Wedge" (frame stream)
    "Draws a filled arc wedge of a circle that extends from 0 to 45 degrees."
  (declare (ignore frame))
  (draw-circle* stream *center-x* *center-y* 150 :ink +orange+
                :start-angle 0 :end-angle (/ pi 4)))

(define-drawing-test "Circle" "Simple Arc" (frame stream)
    "Draws a single arc extending from 0 to 45 degrees."
  (declare (ignore frame))
  (draw-circle* stream *center-x* *center-y* 150 :ink +orange+ :filled nil
                :start-angle 0 :end-angle (/ pi 4)))

(define-drawing-test "Circle" "More Arcs" (frame stream)
    "Draws four columns of arcs, beginning at 0, 90, 180, and 270 degrees, where the arc length in each row of arcs is 45 degrees longer than the previous row, until a full circle is drawn on the last row."
  (declare (ignore frame))
  (loop for j from 1 to 4
     for x from 75 by 100
     for start-angle from 0 by (/ pi 2)
     do
       (loop for i from 1 to 8
             for y from 50 by 75
             do (draw-circle* stream x y
                              40 :ink +blue+ :filled nil
                                 :start-angle start-angle
                                 :end-angle (+ start-angle (* i (/ pi 4)))
                                 :line-thickness 2))))

;;;
;;; Text
;;;

(define-drawing-test "Text" "Align" (frame stream)
    ""
  (declare (ignore frame))
  (with-text-style (stream '(:serif nil :huge))
    (draw-text* stream "Text Align" 170 20
                     :text-family :sans-serif
                     :text-face :bold)
    (loop for align-y in '(:bottom :center :top)
          and y from 1
          do (loop for align-x in '(:right :center :left)
                   and x from 1
                   do (draw-text* stream (format nil "~A~A"
                                                 (elt (symbol-name align-x) 0)
                                                 (elt (symbol-name align-y) 0))
                                  (* 50 x) (* 50 y)
                                  :align-x align-x
                                  :align-y align-y)
                      (draw-point* stream (* 50 x) (* 50 y)
                                   :ink +red+
                                   :line-thickness 5
                                   :line-unit :point)))
    (draw-text* stream "Top" 20 220 :align-y :top)
    (draw-text* stream "Bottom" 120 220 :align-y :bottom)
    (draw-text* stream "Center" 250 220 :align-y :center)
    (draw-text* stream "Baseline" 370 220 :align-y :baseline)
    (draw-line* stream 20 220 500 220 :ink +red+)))

(define-drawing-test "Text" "Underlining" (frame stream)
    ""
  (declare (ignore frame))
  (with-text-family (stream :sans-serif)
    (format stream "~&We all live in a yellow subroutine.~%")
    (format stream "~&We ")
    (surrounding-output-with-border (stream :shape :underline
                                            :line-thickness 2
                                            :move-cursor nil)
      (format stream "all live"))
    (format stream " in a yellow subroutine.~%")
    (format stream "~&We ")
    (surrounding-output-with-border (stream :shape :underline
                                            :ink +red+
                                            :line-dashes t
                                            :move-cursor nil)
      (format stream "all live"))
    (format stream " in a yellow subroutine.~%")
    (format stream "~&We all live in a yellow subroutine.~%")
    (format stream "~&We all live in a yellow subroutine.~%")))

(define-drawing-test "Text" "Crossing out" (frame stream)
    ""
  (declare (ignore frame))
  (with-text-family (stream :sans-serif)
    (format stream "~&We all live in a yellow subroutine.~%")
    (format stream "~&We ")
    (surrounding-output-with-border (stream :shape :crossout
                                            :line-thickness 2
                                            :move-cursor nil)
      (format stream "all live"))
    (format stream " in a yellow subroutine.~%")
    (format stream "~&We ")
    (surrounding-output-with-border (stream :shape :crossout
                                            :ink +red+
                                            :line-dashes t
                                            :move-cursor nil)
      (format stream "all live"))
    (format stream " in a yellow subroutine.~%")
    (format stream "~&We all live in a yellow subroutine.~%")
    (format stream "~&We all live in a yellow subroutine.~%")))

(define-drawing-test "Text" "Fonts" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 30))
    (dolist (fam '(:fix :serif :sans-serif))
      (dolist (face '(:roman :italic :bold))
        (dolist (size '(:normal :huge))
          (draw-text* stream (format nil "~A ~A ~A" fam face size)
                      20 y
                      :text-style (make-text-style fam face size))
          (setf y (+ 30 y)))))))


(define-drawing-test "Text" "Tranformation" (frame stream)
    ""
  (declare (ignore frame))
  (with-drawing-options (stream :text-style (make-text-style  :sans-serif :italic :huge))
    (draw-text* stream "normal" 20 30 :transform-glyphs t)
    (draw-text* stream "no scale" 20 60  :transform-glyphs t)
    (with-scaling (stream 2 2 (make-point 200 60))
      (draw-text* stream "scale 2" 200 60  :transform-glyphs t))
    (draw-text* stream "no rotation" 20 90  :transform-glyphs t)
    (with-rotation (stream (/ pi 4) (make-point 200 90))
      (draw-text* stream "rotation 90" 200 90  :transform-glyphs t))
    (with-translation (stream 20 30)
      (draw-text* stream "translation 20 20" 200 90  :transform-glyphs t))

    (draw-text* stream "toward y" 20 200 :toward-y 30 :transform-glyphs t)
    (draw-text* stream "toward x" 200 200 :toward-x 30 :transform-glyphs t)))

(define-drawing-test "Text" "Clipping" (frame stream)
    #.(format nil "Text should be drawn only inside the green frame. Anything ~
outside the clipping area should be grey.")
  (declare (ignore frame))
  (test-simple-clipping-region
   stream (lambda (stream)
            (draw-text* stream (format nil "~A" (random 10))
                        (random *width*) (random *height*)
                        :text-size (random 100)
                        :ink (make-random-col)))))

(define-drawing-test "Text" "Scale" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-scale-region
   stream (lambda (stream cx cy)
            (draw-text* stream "Ciao" cx cy
                        :align-x :center :align-y :center
                        :text-size 50 :transform-glyphs t))))


(define-drawing-test "Text" "Rotation" (frame stream)
    ""
  (declare (ignore frame))
  (test-simple-rotation-region
   stream (lambda (stream cx cy)
            (draw-text* stream "Ciao" cx cy
                        :align-x :center :align-y :center
                        :text-size 50 :transform-glyphs t))))

(define-drawing-test "Text" "Text - 1" (frame stream)
    ""
  (declare (ignore frame))
  (dotimes (i 40)
    (format stream "~&row ~A abcdefghilmnopqrstuvz ABCDEFGHILMNOPRSTUVZ~%" i)))

(define-drawing-test "Text" "Text - 2" (frame stream)
    ""
  (declare (ignore frame))
  (dotimes (i 10)
    (format stream "~&row ~A abcdefghilmnopqrstuvz ABCDEFGHILMNOPRSTUVZ 1234567890 <>.;-~%" i)))

(define-drawing-test "Text" "Size" (frame stream)
    ""
  (declare (ignore frame))
  (let ((state (make-instance 'clim-demo::state :text        "Ciao"
                                                :text-family :sans-serif
                                                :text-face   :roman
                                                :text-size   100)))
    (clim-demo::draw-text-size-info stream state)))

(define-drawing-test "Text" "Transformation + Alignment" (frame stream)
    "This regression test checks if aligned text is transformed correctly (only last two cases have custom transformation and alignment, rest have default alignment for comparison). Notation: TG is transform-glyphs, XA is align-x, YA is align-y, wrfg is with-room-for-graphics. Lack of values means they take default values (TG=nil, XA=left, YA=baseline). Red dot shows the coordinate at which we draw the text and the beginning of the rectangle made for scale. Each test case is wrapped in surrounding-output-with-border."
  (declare (ignore frame))
  ;; this is how I wish it had worked
  (flet ((do-the-trick (stream &rest text-args)
           (draw-point* stream 20 20 :ink +dark-red+ :line-thickness 5)
           (draw-rectangle* stream 20 20 50 50 :ink +dark-red+ :filled nil :line-dashes t)
           (apply #'draw-text* stream "Hello world" 20 20 text-args)))
    (surrounding-output-with-border (stream)
      (format stream "wrfg~%")
      (with-room-for-graphics (stream :height 100)
        (do-the-trick stream)))
    (terpri stream)
    (surrounding-output-with-border (stream)
      (format stream "wrfg + scale(2,2)~%")
      (with-room-for-graphics (stream :height 100)
        (with-scaling (stream 2 2)
          (do-the-trick stream))))
    (terpri stream)
    (surrounding-output-with-border (stream)
      (format stream "TG=T, wrfg + scale(2,2)~%")
      (with-room-for-graphics (stream :height 100)
        (with-scaling (stream 2 2)
          (do-the-trick stream :transform-glyphs t))))
    (terpri stream)
    (surrounding-output-with-border (stream)
      (format stream "TG=T XA=center YA=center, wrfg + scale(2,2)~%")
      (with-room-for-graphics (stream :height 100)
        (with-scaling (stream 2 2)
          (do-the-trick stream :transform-glyphs t :align-x :center :align-y :center))))
    (terpri stream)
    (surrounding-output-with-border (stream)
      (format stream "XA=center YA=center, wrfg + scale(2,2)~%")
      (with-room-for-graphics (stream :height 100)
        (with-scaling (stream 2 2)
          (do-the-trick stream :align-x :center :align-y :center))))))

;;;
;;; Arrow
;;;

(define-drawing-test "Arrows" "Arrows" (frame stream)
    ""
  (declare (ignore frame))
  (let ((scale 1.2)
        (from-head t)
        (to-head t)
        (head-filled nil)
        (num-arrows 17))
    (with-room-for-graphics (stream :first-quadrant nil)
      (with-scaling (stream scale scale)
        (loop for theta from 0.0 by (/ (* 2 pi) num-arrows)
              repeat num-arrows
              do (let* ((x2 (* 250 (sin theta)))
                        (y2 (* 250 (cos theta)))
                        (x1 (* 0.2 x2))
                        (y1 (* 0.2 y2)))
                   (draw-arrow* stream x1 y1 x2 y2
                                :line-thickness (1+ (* 4 theta))
                                :head-width (* 5 (1+ theta))
                                :to-head to-head
                                :from-head from-head
                                :head-length (* 10 (1+ theta))
                                :head-filled head-filled)
                   (draw-point* stream x1 y1 :ink +red+ :line-thickness 5)
                   (draw-point* stream x2 y2 :ink +green+ :line-thickness 5)))))))

;;;
;;; Oval
;;;

(define-drawing-test "Ovals" "Ovals" (frame stream)
    "Draws 12 unfilled ovals in various orientations, including one that reduces to a single line and another that yields a circle."
  (declare (ignore frame))
  (let ((scale 0.8))
    (with-room-for-graphics (stream :first-quadrant nil)
      (with-scaling (stream scale scale)
        (with-translation (stream  0 100)
          (loop for theta from 0.0 below (* 2 pi) by (/ (* 2 pi) 11)
                do (let* ((x2 (* 250 (sin theta)))
                          (y2 (* 250 (cos theta)))
                          (x1 (* 0.2 x2))
                          (y1 (* 0.2 y2)))
                     (draw-oval* stream
                                 (/ (+ x1 x2) 2)
                                 (/ (+ y1 y2) 2)
                                 (abs (/ (- x2 x1) 2))
                                 (abs (/ (- y2 y1) 2))
                                 :line-thickness 3
                                 :filled nil)
                     (draw-point* stream (/ (+ x1 x2) 2) (/ (+ y1 y2) 2)
                                  :ink +blue+ :line-thickness 5)
                     (draw-point* stream x1 y1 :ink +red+ :line-thickness 5)
                     (draw-point* stream x2 y2 :ink +green+ :line-thickness 5))))))))


(define-drawing-test "Ovals" "Filled" (frame stream)
    "Draws 12 filled ovals in various orientations, including one that reduces to a single line and another that yields a circle. The ovals overlap so it is not possible to make out all 12 ovals."
  (declare (ignore frame))
  (let ((scale 0.8))
    (with-room-for-graphics (stream :first-quadrant nil)
      (with-scaling (stream scale scale)
        (with-translation (stream  0 100)
          (loop for theta from 0.0 below (* 2 pi) by (/ (* 2 pi) 11)
                do (let* ((x2 (* 250 (sin theta)))
                          (y2 (* 250 (cos theta)))
                          (x1 (* 0.2 x2))
                          (y1 (* 0.2 y2)))
                     (draw-oval* stream
                                 (/ (+ x1 x2) 2)
                                 (/ (+ y1 y2) 2)
                                 (abs (/ (- x2 x1) 2))
                                 (abs (/ (- y2 y1) 2))
                                 :line-thickness 3
                                 :filled t
                                 :ink +pink+)
                     (draw-point* stream (/ (+ x1 x2) 2) (/ (+ y1 y2) 2)
                                  :ink +blue+ :line-thickness 5)
                     (draw-point* stream x1 y1 :ink +red+ :line-thickness 5)
                     (draw-point* stream x2 y2 :ink +green+ :line-thickness 5))))))))

(define-drawing-test "Ovals" "Simple Oval 1" (frame stream)
    "Draws a single blue, unfilled oval, wider than it is tall."
  (declare (ignore frame))
  (draw-oval* stream 200 200 25 25 :ink +blue+ :filled nil :line-thickness 4))

(define-drawing-test "Ovals" "Simple Oval 2" (frame stream)
    "Draws a single blue, unfilled oval, taller than it is wide."
  (declare (ignore frame))
  (draw-oval* stream 200 200 25 50 :ink +blue+ :filled nil :line-thickness 4))

;;;
;;; Regions
;;;
(defparameter *test-regions/simple*
  (with-bounding-rectangle* (x1 y1 x2 y2 :center-x cx :center-y cy) *clip*
    (let ((p0 (make-point cx cy))
          (p1 (make-point (+ x1 100) (+ y1 100)))
          (p2 (make-point (- x2 100) (+ y1 100)))
          (p3 (make-point (- x2 100) (- y2 100)))
          (p4 (make-point (+ x1 100) (- y2 100)))
          (p5 (make-point (+ x1 50) (- cy 25)))
          (p6 (make-point (- x2 50) (+ cy 25))))
     (list :rectangle-1 (make-rectangle p1 p3)
           :rectangle-2 (make-rectangle p5 p6)
           :polygon   (make-polygon (list p1 p2 p4))
           :circle    (make-ellipse p0 100 0 0 100)
           :ellipse-1 (make-ellipse p0 100 0 0 150)
           :ellipse-2 (make-ellipse p0 100 0 0 150 :start-angle 0 :end-angle (/ pi 2))
           :ellipse-3 (make-ellipse p0 100 0 75 150)
           :ellipse-4 (make-ellipse p0 100 0 75 150 :start-angle 0 :end-angle (/ pi 2))
           :bezigon-1 (clime:make-bezigon (list p1 p0 p0 p2
                                                   p0 p0 p3
                                                   p0 p0 p4
                                                   p0 p0 p1))
           :bezigon-2 (clime:make-bezigon (list p1 p0 p2 p3 p1))))))

(defparameter *test-regions/intersection*
  (flet ((make-pair (reg1 reg2)
           (let* ((r1 (getf *test-regions/simple* reg1))
                  (r2 (getf *test-regions/simple* reg2))
                  (ri (region-intersection r1 r2)))
             (list (format nil "~~intersection ~a ~a" reg1 reg2) ri))))
    (append (make-pair :rectangle-2 :circle)
            (make-pair :polygon :circle)
            (make-pair :polygon :bezigon-2)
            (make-pair :ellipse-1 :ellipse-3))))

(defparameter *test-regions/union*
  (flet ((make-pair (reg1 reg2)
           (let* ((r1 (getf *test-regions/simple* reg1))
                  (r2 (getf *test-regions/simple* reg2))
                  (ri (region-union r1 r2)))
             (list (format nil "~~union ~a ~a" reg1 reg2) ri))))
    (append (make-pair :rectangle-2 :circle)
            (make-pair :polygon :circle)
            (make-pair :polygon :bezigon-2)
            (make-pair :ellipse-1 :ellipse-3))))

;;; IMPLEMENTME: scaling, rotation, translation, shearing
(defparameter *test-regions/transformed*
  '())

(defparameter *test-regions/unbound*
  (list* :everywhere +everywhere+
         :nowhere +nowhere+
         (loop for (key region) on (append *test-regions/simple*
                                           *test-regions/intersection*
                                           *test-regions/union*
                                           *test-regions/transformed*)
               by #'cddr
               collect (format nil "~~complement ~a" (string-downcase key))
               collect (clime:region-complement region))))

;;; IMPLEMENTME: (INTERSECTIONS UNIONS) x (BOUND UNBOUND) X (TRANSFORMED)
(defparameter *test-regions/fancy*
  (with-bounding-rectangle* (:center-x cx :center-y cy) *clip*
    (list :donut (region-difference (make-ellipse* cx cy 0 100 100 0)
                                    (make-ellipse* cx cy 0 50 50 0)))))

(defparameter *test-regions/all*
  (append *test-regions/simple*
          *test-regions/intersection*
          *test-regions/union*
          *test-regions/transformed*
          *test-regions/unbound*
          *test-regions/fancy*))

(defun maybe-draw-helper-paths (stream region)
  (typecase region
    (region-set
     (dolist (r (region-set-regions region))
       (draw-design stream r :ink +dark-green+
                             :filled nil
                             :line-thickness 5
                             :line-cap-shape :round
                             :line-joint-shape :round)))
    (clime:standard-region-complement
     (let ((r (clime:region-complement region)))
       (draw-design stream r :ink +dark-green+
                             :filled nil
                             :line-thickness 5
                             :line-cap-shape :round
                             :line-joint-shape :round)))))

(flet ((make-clip (region)
         (lambda (frame stream)
           (declare (ignore frame))
           (draw-design stream region :ink +dark-blue+)
           (with-drawing-options (stream :clipping-region region)
             (loop repeat 100
                   do (draw-point* stream (random *width*) (random *height*)
                                   :ink (make-random-col)
                                   :line-thickness (random 100))))
           (maybe-draw-helper-paths stream region)))
       (make-draw (region)
         (lambda (frame stream)
           (declare (ignore frame))
           (draw-design stream region :ink +dark-blue+)
           (draw-design stream region :ink +dark-red+
                                      :filled nil
                                      :line-thickness 10
                                      :line-cap-shape :round
                                      :line-joint-shape :round)
           (maybe-draw-helper-paths stream region))))
  (loop with clip-cat = "Clipping Region"
        with draw-cat = "Draw Design Region"
        with clip-desc = "Random points should appear inside the blue region."
        with draw-desc = "A red outline should appear around the blue region."
        for (key region) on *test-regions/all*
        by #'cddr
        for test-name = (string-downcase key)
        for clip-cont = (make-clip region)
        for draw-cont = (make-draw region)
        do (ensure-drawing-test draw-cont draw-cat test-name draw-desc)
           (ensure-drawing-test clip-cont clip-cat test-name clip-desc)))

;;;
;;; Clipping
;;;

(define-drawing-test "Clipping Region" "Mixed" (frame stream)
    "Various clipping regions. We should see seven blue bounding rectangles. Each of them host a clipping area: square, rotated rectangle, circle, polygon, region intersection, region union and region difference (last three are based on rectangles). Randomly drawn points should be clipped to these clipping areas. No point should be drawn outside the blue rectangles."
  (declare (ignore frame))
  (dolist (cr (list
               (make-rectangle* 20 20 120 120)
               (transform-region (make-rotation-transformation
                                  0.5 (make-point 250 70))
                                 (make-rectangle* 200 20 300 120))
               (make-ellipse* 70 230 0 50 50 0)
               (make-polygon* (list 200 170 250 180 300 200 300 250 280 280 200 270 210 250))
               (region-intersection
                (make-rectangle* 20 300 90 370)
                (make-rectangle* 50 330 120 400))
               (region-union
                (make-rectangle* 170 300 240 370)
                (make-rectangle* 200 330 270 400))
               (region-difference
                (make-rectangle* 320 300 390 370)
                (make-rectangle* 350 330 420 400))))
    (with-bounding-rectangle* (min-x min-y max-x max-y)
        cr
      (draw-rectangle* stream (- min-x 2) (- min-y 2) (+ max-x 2) (+ max-y 2)
                       :line-thickness 4 :filled nil :ink +blue+)
      ;;(draw-design  stream cr :ink +red+)
      (with-drawing-options (stream :clipping-region cr)
        (draw-rectangle* stream min-x min-y max-x max-y :filled t :ink +grey50+)
        (loop repeat 100
              do (draw-point* stream (random 500) (random 500)
                              :ink (make-random-col)
                              :line-thickness (random 100)))))))


;;;
;;; Bordered Output
;;;
(define-drawing-test "Bordered" "Empty Records 1" (frame stream)
    ""
  (declare (ignore frame))
  (surrounding-output-with-border (stream :shape :rectangle)
    (draw-circle* stream 100 200 40)
    (with-new-output-record (stream)))
  (surrounding-output-with-border (stream :shape :oval)
    (draw-circle* stream 300 200 40)
    (with-new-output-record (stream)))
  (surrounding-output-with-border (stream :shape :rounded)
    (draw-circle* stream 100 350 40)
    (with-new-output-record (stream)))
  (surrounding-output-with-border (stream :shape :ellipse)
    (draw-circle* stream 300 350 40)
    (with-new-output-record (stream)))
  (surrounding-output-with-border (stream :shape :drop-shadow)
    (draw-circle* stream 100 500 40)
    (with-new-output-record (stream))))

(define-drawing-test "Bordered" "Empty Borders" (frame stream)
    ""
  (declare (ignore frame))
  (with-room-for-graphics (stream :first-quadrant nil)
    (with-text-style (stream (make-text-style :sans-serif :roman :small))
      (loop with outer-radius = 180
            with inner-radius = 27
            with n = 12
            for i from 0 below n do
            (setf (stream-cursor-position stream)
                  (values (* outer-radius (sin (* i 2 pi (/ n))))
                          (* outer-radius (cos (* i 2 pi (/ n))))))
            (surrounding-output-with-border (stream :shape :ellipse
                                                    :circle t
                                                    :min-radius inner-radius
                                                    :shadow +gray88+
                                                    :shadow-offset 7
                                                    :filled t
                                                    :line-thickness 1
                                                    :background +gray50+
                                                    :outline-ink +gray40+))))))

;;;
;;;  Table
;;;

(define-drawing-test "Table" "Polygon" (frame stream)
    ""
  (declare (ignore frame))
  (draw-text* stream "Text test" 170 20
              :text-family :sans-serif
              :text-face :bold)
  (formatting-table (stream)
    (flet ((draw (stream angle line-joint-shape)
             (let ((record
                    (with-output-to-output-record (stream)
                      (let ((v (* 50 (tan angle))))
                        ;;(when (< v 0)
                        ;;  (setf v 0))
                        (draw-polygon* stream (list 20 0 100 0 50 v)
                                       :closed nil
                                       :filled nil
                                       :line-thickness 40
                                       :line-joint-shape line-joint-shape
                                       :line-cap-shape :round)
                        (draw-polygon* stream (list 20 0 100 0 50 v)
                                       :closed nil
                                       :filled nil
                                       :line-thickness 0.01
                                       :ink +green+)))))
               (multiple-value-call #'draw-rectangle*
                 stream (bounding-rectangle* record)
                 :filled nil
                 :ink +red+ :line-thickness 0.01)
               (stream-add-output-record stream record))))
      (loop with dag = 2
            with da = (* pi (/ dag 180))
            for i from -10 to 10
            for a = (* i da)
            unless (= i 0)
            do (formatting-row (stream)
                 (formatting-cell (stream) (print (* i dag) stream))
                 (formatting-cell (stream) (draw stream a :miter))
                 (formatting-cell (stream) (draw stream a :bevel))
                 (formatting-cell (stream) (draw stream a :round)))))))

(define-drawing-test "Table" "dashes" (frame stream)
    ""
  (declare (ignore frame))
  (formatting-table (stream :x-spacing 50
                            :y-spacing 20)
    (formatting-row (stream)
      (formatting-cell (stream)
        (declare (ignore stream)))
      (formatting-cell (stream :align-x :center
                               :align-y :bottom
                               :min-height 100)
        (draw-text* stream "(Test Page)" 170 30
                    :text-style (make-text-style :fix :bold :huge))))
    (loop for i from 2 to 15
          do (formatting-row (stream)
               (formatting-cell (stream :align-x :right
                                        :align-y :center
                                        :min-width 100)
                 (draw-point* stream 0 0 :line-thickness i))
               (formatting-cell (stream :align-x :center
                                        :align-y :center)
                 (draw-line* stream 0 0 200 0
                             :line-thickness i
                             :line-dashes (list (* i 2) (round i 2))))
               (formatting-cell (stream :align-x :right
                                        :align-y :center)
                 (draw-text* stream (format nil "~D" i) 0 0
                             :text-style (make-text-style
                                          :sans-serif :bold :huge)))))))

;;;
;;; Ink
;;;

(define-drawing-test "Ink" "Transparent" (frame stream)
    ""
  (declare (ignore frame))
  (let ((table '((1 1 1 0 1)
                 (1 1 1 0 1)
                 (1 1 1 0 1)
                 (0 0 0 2 0)
                 (1 1 1 0 1)))
        (inks (list +transparent-ink+ +red+ +blue+))
        (records nil))
    ;; Draw some junk to make sure the transparent ink is really transparent,
    ;; and not just matching the background:
    (dotimes (i 200)
      (draw-circle* stream
                    (- (random 500) 100) (- (random 500) 100) (1+ (* 30 (random 1.0) (random 1.0)))
                    :ink +blue+))
    ;; Draw two tables:
    (format-items '(0 2) :stream stream :printer
                  (lambda (foo stream)
                    ;; Why isn't there an :equalize-row-heights ?
                    (surrounding-output-with-border (stream)
                      (formatting-table (stream :equalize-column-widths nil)
                        (dolist (row table)
                          (formatting-row (stream)
                            (dolist (cell row)
                              (formatting-cell (stream)
                                (push
                                 (with-new-output-record (stream)
                                   (draw-rectangle* stream 0 0 25 25
                                                    :ink (elt inks (if (eql cell 2)
                                                                       foo
                                                                       cell))))
                                 records)))))))))
    ;; Make sure the bounding rectangles are the same:
    (unless (reduce
             (lambda (a b)
               (and a
                    (> 1 (abs (- (bounding-rectangle-width a)
                                 (bounding-rectangle-width b))))
                    (> 1 (abs (- (bounding-rectangle-height a)
                                 (bounding-rectangle-height b))))
                    b))
             records)
      (format stream "~&The bounding rectangles don't look right..~%"))))

(define-drawing-test "Ink" "Opaque" (frame stream)
    ""
  (declare (ignore frame))
  (let ((table '((1 1 1 0 1)
                 (1 1 1 0 1)
                 (1 1 1 0 1)
                 (0 0 0 2 0)
                 (1 1 1 0 1)))
        (inks (list (make-opacity 0.5) +red+ +blue+))
        (records nil))
    ;; Draw some junk to make sure the transparent ink is really transparent,
    ;; and not just matching the background:
    (dotimes (i 200)
      (draw-circle* stream
                    (- (random 500) 100) (- (random 500) 100) (1+ (* 30 (random 1.0) (random 1.0)))
                    :ink +blue+))
    ;; Draw two tables:
    (format-items '(0 2) :stream stream :printer
                  (lambda (foo stream)
                    ;; Why isn't there an :equalize-row-heights ?
                    (surrounding-output-with-border (stream)
                      (formatting-table (stream :equalize-column-widths nil)
                        (dolist (row table)
                          (formatting-row (stream)
                            (dolist (cell row)
                              (formatting-cell (stream)
                                (push
                                 (with-new-output-record (stream)
                                   (draw-rectangle* stream 0 0 25 25
                                                    :ink (elt inks (if (eql cell 2)
                                                                       foo
                                                                       cell))))
                                 records)))))))))
    ;; Make sure the bounding rectangles are the same:
    (unless (reduce
             (lambda (a b)
               (and a
                    (> 1 (abs (- (bounding-rectangle-width a)
                                 (bounding-rectangle-width b))))
                    (> 1 (abs (- (bounding-rectangle-height a)
                                 (bounding-rectangle-height b))))
                    b))
             records)
      (format stream "~&The bounding rectangles don't look right..~%"))))


(define-drawing-test "Ink" "Compose in" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list +foreground-ink+ +transparent-ink+
                         (compose-in +red+ (make-opacity 0.25))
                         (compose-in +red+ (make-opacity 0.50))
                         +green+))
        (draw-text* stream (format nil "~A" ink) 20 (- y 10) :text-size 8)
        (draw-text* stream "Text" 20 (+ 20 y) :ink ink)
        (draw-rectangle* stream 70 y 170 (+ y 20) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 70 y))))))

(define-drawing-test "Ink" "Compose out" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list +foreground-ink+ +transparent-ink+
                         (compose-out +red+ (make-opacity 0.25))
                         (compose-out +red+ (make-opacity 0.50))
                         +green+))
        (draw-text* stream (format nil "~A" ink) 20 (- y 10) :text-size 8)
        (draw-text* stream "Text" 20 (+ 20 y) :ink ink)
        (draw-rectangle* stream 70 y 170 (+ y 20) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 70 y))))))

(define-drawing-test "Ink" "Compose over" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list +foreground-ink+ +transparent-ink+
                         (compose-over (compose-in +red+ (make-opacity 0.25))
                                       +green+)
                         (compose-over (compose-out +red+ (make-opacity 0.50))
                                       (make-opacity 0.50))
                         (compose-over +red+ +green+)))
        (draw-text* stream (format nil "~A" ink) 20 (- y 10) :text-size 8)
        (draw-text* stream "Text" 20 (+ 20 y) :ink ink)
        (draw-rectangle* stream 70 y 170 (+ y 20) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 70 y))))))

(define-drawing-test "Ink" "Flipping" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20)
        (flipping +flipping-ink+))
    (draw-rectangle* stream 0 0 400 400 :filled t :ink +background-ink+)
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list flipping flipping ))
        (draw-text* stream (format nil "~A" ink) 20 (- y 10) :text-size 8 :ink ink)
        (draw-text* stream "Text" 20 (+ 40 y) :ink ink)
        (draw-rectangle* stream 70 y 170 (+ y 40) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 30 y))))))

(define-drawing-test "Ink" "Flipping 2" (frame stream)
    ""
  (declare (ignore frame))
  (let ((y 20)
        (flipping (make-flipping-ink +red+ +green+)))
    (draw-rectangle* stream 0 0 400 400 :filled t :ink +red+)
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list flipping flipping))
        (draw-text* stream (format nil "~A" ink) 20 (- y 10) :text-size 8 :ink ink)
        (draw-text* stream "Text" 20 (+ 40 y) :ink ink)
        (draw-rectangle* stream 70 y 170 (+ y 50) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 30 y))))))

(define-drawing-test "Ink" "Pattern" (frame stream)
    ""
  (declare (ignore frame))
  (let* ((y 20)
         (array #2A((0 0 0 1 1 0 0 0)
                    (0 0 1 1 1 1 0 0)
                    (0 1 1 1 1 1 1 0)
                    (1 1 1 0 0 1 1 1)
                    (1 1 1 0 0 1 1 1)
                    (0 1 1 1 1 1 1 0)
                    (0 0 1 1 1 1 0 0)
                    (0 0 0 1 1 0 0 0)))
         (pattern1 (make-pattern array (list +red+ +green+)))
         (pattern2 (make-pattern array (list +green+ +red+)))
         (pattern3 (make-pattern array (list +blue+ +yellow+))))
    (with-drawing-options (stream :line-thickness 5)
      (dolist (ink (list (make-rectangular-tile pattern1 8 8)
                         (make-rectangular-tile pattern1 6 6)
                         (make-rectangular-tile pattern2 8 8)
                         (make-rectangular-tile pattern2 6 6)
                         (make-rectangular-tile pattern3 8 8)
                         (make-rectangular-tile pattern3 6 6)))
        (draw-text* stream "Text" 20 (+ 20 y) :ink ink :text-size 30)
        (draw-rectangle* stream 100 y 170 (+ y 20) :ink ink)
        (draw-circle* stream 220 (+ 10 y) 20 :ink ink :filled nil)
        (setf y (+ 70 y))))))

;;;
;;; Pictures
;;;

(defun picture01 (stream)
  (draw-rectangle* stream 10 10 200 150 :filled nil
                        :line-thickness 6
                        ;;:line-joint-shape :none)
                        )
  (draw-rectangle* stream 20 20 210 160 :filled nil
                        :line-joint-shape :round
                        :line-thickness 6)
  (draw-rectangle* stream 30 30 220 170 :filled nil
                        :line-joint-shape :bevel
                        :line-thickness 6)
  (draw-rectangle* stream 40 40 230 180 :filled nil
                        :line-joint-shape :miter
                        :line-thickness 6)

  (draw-line* stream 200 10 10 150 :line-thickness 5 :line-cap-shape :round)
  (draw-line* stream 220 10 30 150 :line-thickness 5 :line-cap-shape :butt)
  (draw-line* stream 240 10 50 150 :line-thickness 5 :line-cap-shape :square)
  (draw-line* stream 260 10 70 150 :line-thickness 5 :line-cap-shape :no-end-point)

  (draw-point* stream 180 25)
  (draw-circle* stream 100 75 40 :filled nil :ink +green+)
  (draw-ellipse* stream 160 110 30 0 0 10 :filled nil :ink +green+)
  (draw-ellipse* stream 160 110 10 0 0 30
                      :filled t
                      :ink +red+)
  (draw-polygon* stream '(20 20 50 80 40 20) :filled nil :ink +blue+)
  (draw-polygon* stream '(30 90 40 110 20 110) :ink +blue+))

(define-drawing-test "Picture" "Picture - 1" (frame stream)
    ""
  (declare (ignore frame))
  (picture01 stream)
  (with-translation (stream 400 200)
    (with-scaling (stream 1.6)
      (with-rotation (stream (/ pi 2))
        (picture01 stream)))))

(define-drawing-test "Picture" "Rosette" (frame stream)
  ""
  (declare (ignore frame))
  (draw-rosette2 stream 250 300 180 18
                :ink +steel-blue+ :line-thickness 2))


;;;
;;; Pixmap
;;;

;;; Pixmaps do not belong to the output recording. To test them use an internal
;;; operator DRAW-PIXMAP* that constructs an output record that replays the
;;; pixmap. -- jd 2025-01-31

(define-drawing-test "Pixmap" "Pixmap 1" (frame stream)
    "Four Rosette drawings copied from pixmap with different clippings."
  (declare (ignore frame))
  (let ((pixmap (with-output-to-pixmap (m stream :width 200 :height 200)
                  (draw-rectangle* m 0 0 200 200 :ink +green+)
                  (draw-rosette2 m 100 100 80 18
                                :ink +steel-blue+ :line-thickness 2))))
    (flet ((copy-from-pixmap (pixmap from-x from-y size-ws size-hs stream x y)
             (draw-pixmap* stream pixmap x y
                           :from-x from-x :from-y from-y
                           :copy-ws size-ws :copy-hs size-hs)))
      (copy-from-pixmap pixmap 0 0 200 200 stream 0 0)
      (copy-from-pixmap pixmap 50 50 100 100 stream 250 50)
      (with-drawing-options (stream :clipping-region (make-rectangle* 70 270 130 330))
        (copy-from-pixmap pixmap 50 50 100 100 stream 50 250))
      (with-drawing-options (stream)
        (copy-from-pixmap pixmap 50 50 100 100 stream 250 250))
      (with-translation (stream -50 0)
        (copy-from-pixmap pixmap 50 50 100 100 stream 250 250))
      (with-translation (stream 0 50)
        (copy-from-pixmap pixmap 50 50 100 100 stream 250 250)))))


(define-drawing-test "Pixmap" "Pixmap 2" (frame stream)
    "Pixmap slice in a green rectangle copied twice in a second row."
  (declare (ignore frame))
  (let ((pixmap (with-output-to-pixmap (m stream :width 200 :height 200)
                  (draw-rectangle* m 0 0 200 200 :ink +red+)
                  (picture01 m))))
    (flet ((copy-from-pixmap (pixmap from-x from-y size-ws size-hs stream x y)
             (draw-pixmap* stream pixmap x y
                           :from-x from-x :from-y from-y
                           :copy-ws size-ws :copy-hs size-hs)))
      (copy-from-pixmap pixmap 0 0 200 200 stream 0 0)
      (draw-rectangle* stream 50 50 150 150 :ink +green+ :filled nil)
      (copy-from-pixmap pixmap 50 50 100 100 stream 0 250)
      (copy-from-pixmap pixmap 50 50 100 100 stream 150 250))))

(define-drawing-test "Pixmap" "Pixmap 3" (frame stream)
    "Fragment of the pixmap copied back to the center of the pixmap."
  (declare (ignore frame))
  (let ((pixmap (with-output-to-pixmap (m stream :width 200 :height 200)
                  (draw-rectangle* m 0 0 200 200 :ink +red+)
                  (picture01 m))))
    (copy-from-pixmap pixmap 0 0 200 200 stream 0 0)
    (copy-to-pixmap stream 0 0 100 100 pixmap 100 100)
    (copy-from-pixmap pixmap 0 0 200 200 stream 0 200)
    (copy-to-pixmap stream 0 0 50 50 pixmap 100 100)
    (copy-from-pixmap pixmap 0 0 200 200 stream 200 0)
    (draw-pixmap* stream pixmap 0 0)))

;;;
;;; RGB design
;;;

(define-drawing-test "RGB Design" "RGB Design" (frame stream)
                     ""
  (declare (ignore frame))
  (let ((pattern (clime:with-output-to-drawing-stream
                     (stream :raster :pattern :width 200 :height 200)
                   (draw-rectangle* stream 0 0 200 200 :filled t :ink +grey90+)
                   (draw-rectangle* stream 0 0 200 200 :ink +yellow+)
                   (picture01 stream))))
    (draw-pattern* stream pattern 0 0)
    (draw-rectangle* stream 50 50 150 150 :filled nil :line-thickness 5 :ink +blue+)
    (with-drawing-options (stream :clipping-region (make-rectangle* 250 50 350 150))
      (draw-pattern* stream pattern 200 0))
    (with-drawing-options (stream :clipping-region (make-rectangle* 250 200 350 300))
      (with-translation (stream 0 50)
        (draw-pattern* stream pattern 200 150)))
    (with-drawing-options (stream :clipping-region (make-rectangle* 250 350 350 450))
      (with-translation (stream 50 0)
        (draw-pattern* stream pattern 200 300)))))

;;;
;;; Bezier curves
;;;

(define-drawing-test "Bezier" "Area" (frame stream)
    "Draws a single bezier-area."
  (declare (ignore frame))
  (let ((r (clime:make-bezigon* '(120 160 35 200 220 280 220 40 180 160 160 180 120 160))))
    (draw-design stream r :ink +cyan2+)))

(define-drawing-test "Bezier" "Curve" (frame stream)
    "Draws a single bezier curve."
  (declare (ignore frame))
  (let ((r (clime::make-polybezier* '(20 150 20 80 90 110 90 170 90 220 140 210 140 140))))
    (draw-design stream r :line-thickness 12 :ink +orange+)))

(define-drawing-test "Bezier" "Difference" (frame stream)
    "Draws a single bezier difference."
  (declare (ignore frame))
  (let* ((r1 (clime:make-bezigon* '(100 100 200 200 300 200 400 100 300 50 200 50 100 100)))
         (r2 (clime:make-bezigon* '(150 100 200 120 300 150 350 100 300 80 200 80 150 100)))
         (r3 (region-difference r1 r2)))
    (draw-design stream r3 :ink (compose-in +black+ (make-opacity .7)))
    (draw-design stream r1 :ink (compose-in +dark-blue+ (make-opacity .5))
                           :filled nil :line-thickness 8)
    (draw-design stream r2 :ink (compose-in +dark-red+ (make-opacity .5))
                           :filled nil :line-thickness 8)))

(define-drawing-test "Bezier" "Intersection" (frame stream)
    "Draws a single bezier intersection."
  (declare (ignore frame))
  (let* ((r1 (clime:make-bezigon* '(100 100 200 200 300 200 400 100 300 50 200 50 100 100)))
         (r2 (transform-region (make-translation-transformation 30 30) r1))
         (r3 (region-intersection r1 r2)))
    (draw-design stream r3 :ink (compose-in +black+ (make-opacity .7)))
    (draw-design stream r1 :ink (compose-in +dark-blue+ (make-opacity .5))
                           :filled nil :line-thickness 8)
    (draw-design stream r2 :ink (compose-in +dark-red+ (make-opacity .5))
                           :filled nil :line-thickness 8)))

(define-drawing-test "Bezier" "Union" (frame stream)
    "Draws a single bezier union."
  (declare (ignore frame))
  (let* ((r1 (clime:make-bezigon* '(100 100 200 200 300 200 400 100 300 50 200 50 100 100)))
         (r2 (transform-region (make-translation-transformation 30 30) r1))
         (r3 (region-union r1 r2)))
    (draw-design stream r3 :ink (compose-in +black+ (make-opacity .7)))
    (draw-design stream r1 :ink (compose-in +dark-blue+ (make-opacity .5))
                           :filled nil :line-thickness 8)
    (draw-design stream r2 :ink (compose-in +dark-red+ (make-opacity .5))
                           :filled nil :line-thickness 8)))
