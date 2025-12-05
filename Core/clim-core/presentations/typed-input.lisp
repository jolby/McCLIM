;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 1998-2000 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) copyright 2001-2002 by Tim Moore <moore@bricoworks.com>
;;;  (c) copyright 2020 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Implementation of the typed input.
;;;

(in-package #:clim-internals)

;;; The input context is a cons of a presentation type and a continuation
;;; to call to return a presentation to that input context.
(defvar *input-context* nil)

(defun input-context-type (context-entry)
  (car context-entry))

(defun input-context-cont (context-entry)
  (cdr context-entry))

(defun make-input-context-entry (ptype cont)
  (cons (expand-presentation-type-abbreviation ptype) cont))

;;; Many presentation functions, internal and external, take an input context as
;;; an argument, but they really only need to look at one presentation type.
(defun make-fake-input-context (ptype)
  (flet ((input-context-fake-continuation (object type event options)
           (declare (ignore event options))
           (error "Fake input context called with object ~S type ~S. ~
                   This shouldn't happen!"
                  object type)))
    (list ptype #'input-context-fake-continuation)))

(defun input-context-wait-test (stream)
  (when-let* ((gesture (stream-gesture-available-p stream))
              (sheet (and (eventp gesture)
                          (event-sheet gesture))))
    (and (output-recording-stream-p sheet)
         (eql (sheet-event-queue stream)
              (sheet-event-queue sheet)))))

(defun input-context-wait-handler (stream)
  (when-let* ((frame (pane-frame stream))
              (port (port frame))
              (pptr (port-pointer port)))
    (let* ((event (synthesize-pointer-motion-event port pptr))
           (sheet (event-sheet event)))
      (when (and (output-recording-stream-p sheet)
                 (eql (sheet-event-queue stream)
                      (sheet-event-queue sheet)))
        (frame-input-context-wait-handler frame sheet event)))))

(defun input-context-button-press-handler (stream button-event)
  (declare (ignore stream))
  (frame-input-context-button-press-handler *application-frame*
                                            (event-sheet button-event)
                                            button-event))

(defun invoke-with-input-context (form-cont case-cont ptype &key override)
  (let* ((*input-context*
           (list* (make-input-context-entry ptype case-cont)
                  (if override nil *input-context*)))
         (*pointer-button-press-handler* #'input-context-button-press-handler)
         (*input-wait-test* #'input-context-wait-test)
         (*input-wait-handler* #'input-context-wait-handler))
    (funcall form-cont)))

(defmacro with-input-context
    ((type &rest args &key override)
     (&optional (object-var  (gensym "OBJECT"))
                (type-var    (gensym "TYPE"))
                (event-var   (gensym "EVENT"))
                (options-var (gensym "OPTIONS")))
     form
     &body pointer-cases)
  (declare (ignore override))
  (flet ((make-cond-clause (pointer-case)
           (destructuring-bind (case-type &body case-body)
               pointer-case
             `((presentation-subtypep ,type-var ',case-type)
               ,@case-body))))
    (let ((vars `(,(or object-var (gensym "OBJECT"))
                  ,(or type-var (gensym "TYPE"))
                  ,(or event-var (gensym "EVENT"))
                  ,(or options-var (gensym "OPTIONS"))))
          (case-cont (gensym "POINTER-CASES"))
          (form-cont (gensym "CONTINUATION"))
          (context-block (gensym "CONTEXT-BLOCK"))
          (outer-context (gensym "OUTER-CONTEXT"))
          (cond-clauses (mapcar #'make-cond-clause pointer-cases)))
      `(block ,context-block
         (funcall
          (block ,outer-context
            (flet ((,case-cont ,vars
                     (declare (ignorable ,@vars))
                     ;; Unwind the stack before executing the continuation.
                     (return-from ,outer-context
                       (lambda () (cond ,@cond-clauses))))
                   (,form-cont () ,form))
              (return-from ,context-block
                (invoke-with-input-context (function ,form-cont)
                                           (function ,case-cont)
                                           ,type ,@args)))))))))

(defmacro with-null-input-context (() &body body)
  `(with-input-context ('null :override t)
       ()
       (progn ,@body)
     (t (error "Impossible clause."))))

(define-presentation-generic-function %presentation-default-processor
    presentation-default-processor
    (type-key parameters default type &key default-type))

(define-default-presentation-method presentation-default-processor
    (default type &key (default-type nil default-type-p))
  (values default (if default-type-p
                      default-type
                      type)))

(define-presentation-generic-function %presentation-refined-position-test
    presentation-refined-position-test
  (type-key parameters options type record x y))

(define-default-presentation-method presentation-refined-position-test
    (type record x y)
  (declare (ignore type))
  ;;; output-record-hit-detection-rectangle* has already been called
  (let ((single-box (presentation-single-box record)))
    (if (or (eq single-box t) (eq single-box :position))
        t
        (labels ((tester (record)
                   (typecase record
                     (displayed-output-record
                      (return-from presentation-refined-position-test t))
                     (compound-output-record
                      (map-over-output-records-containing-position
                       #'tester record x y))
                     (t nil))))
          (tester record)
          nil))))

(defun presentation-contains-position (record x y)
  (let ((single-box (presentation-single-box record)))
    (multiple-value-bind (min-x min-y max-x max-y)
        (output-record-hit-detection-rectangle* record)
      (if (and (<= min-x x max-x) (<= min-y y max-y))
          (if (or (null single-box) (eq single-box :highlighting))
              (funcall-presentation-generic-function
               presentation-refined-position-test
               (presentation-type record) record x y)
              t)
          nil))))


(define-presentation-generic-function %accept accept
  (type-key parameters options type stream view
   &key default default-type &allow-other-keys)
  (:argument-precedence-order view type-key type stream))

(define-presentation-generic-function %accept-present-default
  accept-present-default
  (type-key parameters options type
            stream view default default-supplied-p present-p query-identifier)
  (:argument-precedence-order view type-key type stream
                              default default-supplied-p present-p query-identifier))
