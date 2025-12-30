;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2005 by Tim Moore <moore@bricoworks.com>
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Classes and presentation methods for the gadget dialog views.

(in-package #:clim-internals)

;;; Views described in the Franz User manual (CLIM 2.2). Sec. 8.6.13

;;; These two functions are used to initialize gadgets and compare views.
(defgeneric view-gadget-name (gadget)
  (:method ((gadget gadget-view))
    (class-name (class-of gadget))))

(defgeneric view-gadget-initargs (gadget)
  (:method ((gadget gadget-view))
    '()))

(macrolet
    ((define-gadget-view (name)
       ;; The gadget class stores the information required to make an
       ;; instances of its corresponding gadget class: the name of the
       ;; gadget class and a list of initargs. The INITIALIZE-INSTANCE
       ;; method ensures that the view only accepts initargs also
       ;; accepted by the gadget class.
       (let* ((class-name (alexandria:symbolicate name '-view))
              (variable-name (alexandria:symbolicate '+ name '-view+))
              (class (c2mop:ensure-finalized (find-class name)))
              (slots (c2mop:class-slots class))
              (slot-initargs (mappend #'c2mop:slot-definition-initargs slots))
              (default-initargs (mapcar #'car (c2mop:class-default-initargs class)))
              (allowed-initargs (union slot-initargs default-initargs))
              (parameters (map 'list (alexandria:compose #'intern #'string)
                               allowed-initargs)))
         `(progn
            (defclass ,class-name (gadget-view)
              ((gadget-name :allocation :class :reader view-gadget-name
                            :initform ',name)
               (gadget-initargs :accessor view-gadget-initargs)))
            (defmethod initialize-instance :after
                ((instance ,class-name)
                 &rest initargs &key ,@parameters)
              (declare (ignore ,@parameters))
              (setf (view-gadget-initargs instance) initargs))
            (defvar ,variable-name (make-instance ',class-name))
            ',name))))

  (define-gadget-view toggle-button)
  (define-gadget-view push-button)
  (define-gadget-view radio-box)
  (define-gadget-view check-box)
  (define-gadget-view slider)
  (define-gadget-view text-field)
  (define-gadget-view text-editor)
  (define-gadget-view list-pane)
  (define-gadget-view option-pane))

(defmethod make-gadget-pane-from-view ((view gadget-view) stream &rest initargs)
  (declare (ignore stream))
  (let ((frame *application-frame*)
        (initargs (append initargs (view-gadget-initargs view))))
    (with-look-and-feel-realization ((frame-manager frame) frame)
      (apply #'make-pane (view-gadget-name view) initargs))))

(defmethod make-output-record-from-view ((view gadget-view) stream query-identifier &rest initargs)
  (let ((gadget (apply #'make-gadget-pane-from-view view stream initargs)))
    (with-output-as-gadget (stream)
      gadget)))

(defun %standard-value-changed-callback (query-identifier &optional value-transform)
  ;; Return a function to be used as value-changed-callback of a
  ;; gadget.  The returned function changes the value of the query
  ;; associated with the gadget inside a dialog. The query is
  ;; identified by QUERY-IDENTIFIER.  If VALUE-TRANSFORM is NIL the
  ;; new value of the query will be the value of the gadget, otherwise
  ;; the VALUE-TRANSFORM function will be called with the value of the
  ;; gadget as argument and the returned value will be the new value
  ;; of the query.
  (lambda (pane value)
    (declare (ignore pane))
    (let ((new-value (if value-transform
                         (funcall value-transform value)
                         value)))
      (av-change-query query-identifier new-value))))

(defmethod equals ((view1 gadget-view) (view2 gadget-view))
  (and (equal (view-gadget-name view1)
              (view-gadget-name view2))
       (equal (view-gadget-initargs view1)
              (view-gadget-initargs view2))))

(defun dialog-gadget-cache-test (value1 value2)
  (destructuring-bind (type1 view1) value1
    (destructuring-bind (type2 view2) value2
      (and (equals type1 type2)
           (equals view1 view2)))))

(defmacro define-dialog-accept-methods
    ((type view &key (gadget-default nil gadget-default-p)) &body body)
  `(progn
     (define-presentation-method accept-present-default
         ((type ,type) stream (view ,view) default default-supplied-p
          present-p query-identifier)
       ,(when gadget-default-p
          `(unless default-supplied-p
             (setf default ,gadget-default)
             (av-change-query (query-identifier present-p) default)))
       (let* ((redisplayed-p nil)
              (record (updating-output (stream :unique-id :dialog-gadget
                                               :cache-value (list type view)
                                               :cache-test #'dialog-gadget-cache-test)
                        (setf redisplayed-p t)
                        ,@body)))
         (unless redisplayed-p
           (let* ((record-1 (find-child-output-record
                            record nil 'gadget-output-record))
                  (gadget (gadget record-1)))
             (setf (gadget-value gadget :invoke-callback nil)
                   ;; KLUDGE
                   ,(cond
                      ((and (eql type 'completion) (eql view 'radio-box-view))
                       `(let ((buttons (radio-box-selections gadget)))
                          (find default buttons :test test :key #'gadget-id)))
                      ((and (eql type 'subset-completion) (eql view 'check-box-view))
                       `(let ((buttons (check-box-selections gadget)))
                          (remove-if-not (lambda (x)
                                           (find (gadget-id x) default :test test))
                                         buttons)))
                      (t 'default)))))))
     (define-presentation-method accept
         ((type ,type) stream (view ,view) &key default query-identifier)
       (if-let ((av-stream (av-stream *application-frame*)))
         (query-record (find-av-query query-identifier av-stream))
         (accepting-values (stream)
           (accept type :stream stream :view view :default default
                        :query-identifier query-identifier :prompt nil))))))

;;; Yay, calling AV from the command line. This is a gimmick and may need work.
;;; Example: (accept '(integer 0 10) :view clim:+slider-view+).
(defmethod stream-accept (stream ptype &rest args)
  (accepting-values (stream :own-window t)
    (apply #'accept ptype :stream stream args)))

;;; This is the default TEXTUAL-DIALOG-VIEW implementation.
;;; The parameter present-p is not described in the specification. We use it
;;; internally to pass the query object that contains the current value, the
;;; record etc. Less sophisticated methods may ignore it.
;;;
;;; When user edits the query, then we pass its presentation type and value as
;;; the presentation-type and default parameters. This method may be ignorant
;;; whether it is really the "default" value.
(define-default-presentation-method accept-present-default
    (type stream (view textual-dialog-view)
     default default-supplied-p present-p query-identifier)
  (labels ((ensure-min (ie-stream)
             ;; Ensure a minimal size of the editor.
             (multiple-value-bind (cx cy) (stream-cursor-position ie-stream)
               (let ((min-hs 24)
                     (min-ws 48))
                 (with-translation (stream cx cy)
                   (draw-rectangle* stream 0 0 min-ws min-hs :ink +transparent-ink+)))))
           (sensitizer (ie-stream cont)
             (ensure-min ie-stream)
             (cond
               ((open-stream-p ie-stream)
                (funcall cont ie-stream))
               ((av-query-ok-p present-p)
                (let ((value (query-current-value present-p))
                      (ptype (query-current-ptype present-p)))
                  (present value ptype :stream stream :view view :sensitive nil)))
               (t
                (let ((string (stream-input-buffer ie-stream)))
                  (with-drawing-options (stream :ink (av-query-ink present-p))
                    (if (emptyp string)
                        (with-text-face (stream :italic)
                          (describe-presentation-type type stream 1))
                        (format stream "~a" string))))))))
    (let ((redisplayed-p nil))
      (updating-output (stream :unique-id :dialog-gadget
                               :cache-value (list type view)
                               :cache-test #'equal)
        (setf redisplayed-p t)
        (let ((contents (cond (default-supplied-p
                               (present-to-string default type :view view))
                              ((stringp default)
                               default))))
          (make-instance 'standard-input-editing-stream
                         :stream stream :open-p nil
                         :initial-contents contents
                         :input-sensitizer #'sensitizer)))
      (unless redisplayed-p
        (when-let ((stream (av-query-prompt present-p)))
          (redisplay-output-record (%stream-editor-record stream) stream))))))

(define-default-presentation-method accept
    (type stream (view textual-dialog-view) &key default query-identifier)
  (if-let ((av-stream (av-stream *application-frame*)))
    (let* ((object (find-av-query query-identifier av-stream))
           (prompt (av-query-prompt object)))
      (av-focus-stream prompt object nil))
    (accepting-values (stream)
      (accept type :stream stream :view view :default default
                   :query-identifier query-identifier :prompt nil))))

;;; Use TEXTUAL-DIALOG-VIEW as default for views that not implemented, but first
;;; try to find a matching view (currently hardcoded). -- jd 2025-12-29

(defun compute-default-gadget-view (type view)
  (declare (ignore view))
  (cond
    ((presentation-subtypep type 'boolean)
     +toggle-button-view+)
    ((presentation-subtypep type 'completion)
     +option-pane-view+)
    ((presentation-subtypep type 'subset-completion)
     +check-box-view+)
    ((and (presentation-subtypep type 'real)
          (destructuring-bind (&optional low high)
              (decode-parameters type)
            (and (realp low) (realp high))))
     +slider-view+)
    ((presentation-subtypep type 'string)
     +text-editor-view+)
    (t
     +textual-dialog-view+)))

(define-default-presentation-method accept-present-default
    (type stream (view gadget-dialog-view) default default-supplied-p
          present-p query-identifier)
  (funcall-presentation-generic-function accept-present-default
                                         type
                                         stream
                                         (compute-default-gadget-view type view)
                                         default default-supplied-p
                                         present-p
                                         query-identifier))

(define-default-presentation-method accept
    (type stream (view gadget-dialog-view) &key default default-type query-identifier)
  (funcall-presentation-generic-function accept
                                         type
                                         stream
                                         (compute-default-gadget-view type view)
                                         :default default
                                         :default-type default-type
                                         :query-identifier query-identifier))

(define-dialog-accept-methods (boolean toggle-button-view)
  (make-output-record-from-view view stream query-identifier
   :value default
   :value-changed-callback (%standard-value-changed-callback query-identifier)))

(define-dialog-accept-methods (completion radio-box-view)
  (let* ((buttons (loop for choice in sequence
                        collect (make-pane 'toggle-button
                                           :indicator-type :one-of
                                           :id (funcall value-key choice)
                                           :label (funcall name-key choice))))
         (selection (find default buttons :test test :key #'gadget-id)))
    (make-output-record-from-view view stream query-identifier
     :choices buttons
     :current-selection selection
     :value-changed-callback (%standard-value-changed-callback
                              query-identifier #'gadget-id))))

(define-dialog-accept-methods (subset-completion check-box-view)
  (let* ((buttons (loop for choice in sequence
                        collect (make-pane 'toggle-button
                                           :indicator-type :some-of
                                           :id (funcall value-key choice)
                                           :label (funcall name-key choice))))
         (selection (remove-if-not (lambda (x)
                                     (find (gadget-id x) default :test test))
                                   buttons)))
    (make-output-record-from-view view stream query-identifier
     :choices buttons
     :current-selection selection
     :value-changed-callback (%standard-value-changed-callback
                              query-identifier (lambda (item)
                                                 (map 'list #'gadget-id item))))))

(define-dialog-accept-methods (completion option-pane-view)
  (flet ((generate-callback (query-identifier)
           (lambda (pane item)
             (declare (ignore pane))
             (av-change-query query-identifier item))))
    (make-output-record-from-view view stream query-identifier
     :mode :exclusive
     :test test
     :value default
     :name-key name-key
     :value-key value-key
     :items sequence
     :value-changed-callback (generate-callback query-identifier))))

(define-dialog-accept-methods (completion list-pane-view)
  (make-output-record-from-view view stream query-identifier
   :mode :exclusive
   :test test
   :value default
   :name-key name-key
   :value-key value-key
   :items sequence
   :value-changed-callback (%standard-value-changed-callback query-identifier)))

(define-dialog-accept-methods (subset-completion list-pane-view)
  (make-output-record-from-view view stream query-identifier
   :mode :nonexclusive
   :test test
   :value default
   :name-key name-key
   :value-key value-key
   :items sequence
   :value-changed-callback (%standard-value-changed-callback query-identifier)))

(define-dialog-accept-methods (real slider-view :gadget-default low)
  (make-output-record-from-view view stream query-identifier
   :value default
   :max-value high ; presentation parameter
   :min-value low  ; presentation parameter
   :show-value-p t
   :orientation :horizontal
   :value-changed-callback (%standard-value-changed-callback query-identifier)))

(define-dialog-accept-methods (integer slider-view :gadget-default low)
  (make-output-record-from-view view stream query-identifier
   :value default
   :max-value high ; presentation parameter
   :min-value low  ; presentation parameter
   :show-value-p t
   :number-of-quanta (1+ (- high low))
   :orientation :horizontal
   :value-changed-callback (%standard-value-changed-callback query-identifier #'round)))

(define-dialog-accept-methods (string text-field-view :gadget-default "")
  (let* ((width (or (getf (view-gadget-initargs view) :width) 200))
         (callback (%standard-value-changed-callback query-identifier))
         (gadget (make-gadget-pane-from-view view stream
                  :width width
                  :value default
                  :value-changed-callback callback)))
    (surrounding-output-with-border (stream :shape :rounded
                                            :radius 3
                                            :background clim:+background-ink+
                                            :foreground clim:+foreground-ink+
                                            :move-cursor t)
      (with-output-as-gadget (stream)
        gadget))))


(define-dialog-accept-methods (string text-editor-view :gadget-default "")
  (let* ((callback (%standard-value-changed-callback query-identifier))
         (gadget (make-gadget-pane-from-view view stream
                  :value default
                  :value-changed-callback callback)))
    (surrounding-output-with-border (stream :shape :rounded
                                            :radius 3
                                            :background clim:+background-ink+
                                            :foreground clim:+foreground-ink+
                                            :move-cursor t)
      (with-output-as-gadget (stream)
        gadget))))

;;; A gadget that's not in the spec but which would be useful. While rather
;;; similar to OPTION-PANE dialog view, it may be used inline. Also it tests if
;;; we can activate dialogs that are not streams nor gadgets. -- jd 2025-12-19

(defclass pop-up-menu-view (gadget-dialog-view)
  ()
  (:documentation "A dialog view that presents the elements of a
COMPLETION presentation type as a pop-up menu."))

(define-presentation-method accept-present-default
    ((type completion) stream (view pop-up-menu-view)
     default default-supplied-p present-p query-identifier)
  (declare (ignore present-p))
  (unless default-supplied-p
    (setq default (funcall value-key (elt sequence 0))))
  ;; The record is always redisplayed to account for styles (i.e 'selected') and
  ;; default values. We still provice CACHE-VALUE for the test compatibility
  ;; with other dialog gadgets. -- jd 2025-12-19
  (let ((record (updating-output (stream :unique-id :dialog-gadget
                                         :cache-value (list type view)
                                         :cache-test (constantly nil))
                  (surrounding-output-with-border
                      (stream :shape :inset :move-cursor t
                              :padding 0 :padding-left 2)
                    (write-string (funcall name-key default) stream)))))
    record))

(define-presentation-method accept
    ((type completion) stream (view pop-up-menu-view) &key query-identifier)
  (multiple-value-bind (new-value item event)
      (menu-choose (map 'list
                        #'(lambda (item)
                            `(,(funcall name-key item)
                              :value ,(funcall value-key item)))
                        sequence)
                   :associated-window stream)
    (declare (ignore item))
    (when event
      (av-change-query query-identifier new-value))))
