;;;   License: BSD-2-Clause.
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2025 Andrea De Michele <admich@de-michele.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; A demo to demonstrates the use of a modifier of a presentation.
;;;
;;; In this demo we show some abbreviations (maybe useful for an editor
;;; application) that can be edited. We will use the PRESENTATION-MODIFIER
;;; feature of CLIM (See Spec 23.2). You can also change the text size of the
;;; application always using the PRESENTATION-MODIFIER.

(defpackage #:clim-demo.modifier-demo
  (:use #:clim-lisp #:clim)
  (:export #:modifier-demo))
(in-package #:clim-demo.modifier-demo)

;; Here the ABBREVIATION class and some instance of it.
(defclass abbreviation ()
  ((short :accessor short
          :initarg :short
          :type string)
   (expansion :accessor expansion
              :initarg :expansion
              :type string)))

(defparameter *abbreviations*
  (loop :for (short expansion) :in '(("df" "defun")
                                     ("mvb" "multiple-value-bind")
                                     ("dc" "defclass")
                                     ("dm" "defmethod"))
        :collect (make-instance 'abbreviation :short short :expansion expansion)))

;; *TEXT-SIZE* is the global variable that we will could edit with
;; PRESENTATION-MODIFIER
(defparameter *text-size* :normal)

;; here our application
(defparameter *explanation*
  "In this application you can Edit the presentations. ~
   You can choose the Edit Presentation Translator from ~
   the menu of the presentation (right-click) or you can ~
   use the :edit gesture (alt-left-click)")

(define-application-frame modifier-demo ()
  ((abbreviations :accessor abbreviations
                  :initform *abbreviations*))
  (:panes
   (explanation :application                
                :background +beige+                
                :end-of-line-action :wrap*
                :display-function (lambda (frame pane)
                                    (declare (ignore frame))
                                    (format pane *explanation*)))
   (main :application
         :display-function 'display-main
         :width 600)
   (interactor :interactor
               :height 50))
  (:layouts (default (vertically ()
                       (1/4 explanation)
                       main
                       interactor)))
  (:pointer-documentation t))

;; Here we define a command that call the modifier function and a translator
;; that is active only for the presentations with the PRESENTATION-MODIFIER
;; defined. With these all the presentation with a PRESENTATION-MODIFIER defined
;; can be edited choosing "Edit" from the presentation menu (right-click) or
;; directly with the :edit gesture (default to alt-left-click).
;; These could be inserted into the GLOBAL-COMMAND-TABLE so all applications
;; have them available without having to redefine them.

(define-modifier-demo-command (com-edit-presentation :command-table global-command-table)
    ((editable 'presentation))
  (alexandria:when-let ((fn (presentation-modifier editable)))
    (let ((new-value (accept (presentation-type editable)
                             :default (presentation-object editable))))
    (funcall fn new-value))))

(define-presentation-to-command-translator com-edit-presentation-translator
    (t com-edit-presentation modifier-demo
       :gesture :edit
       :documentation "Edit"
       :pointer-documentation "Edit"
       :echo nil
       :tester ((object presentation)
                (presentation-modifier presentation))
       :menu t)
    (object presentation)
  (declare (ignore object))
  `(,presentation))

;; Here our user interface where we PRESENT the global variable *TEXT-SIZE* and
;; all the abbreviations that we have defined.  In the presentation of
;; *TEXT-SIZE* we define a modifier function, in this way we could edit it with
;; the previously defined command.

(defun display-main (frame pane)
  (declare (ignore frame))
  (with-text-size (pane *text-size*)
    (with-text-face (pane :bold)
      (write-string "Text size: " pane))
    (present *text-size*
             '(member :tiny :very-small :small :normal :large :very-large :huge)
             :stream pane
             :modifier (lambda (new-value) (setf *text-size* new-value)))
    (terpri pane)
    (with-text-face (pane :bold)
      (write-string "Abbreviations:" pane))
    (terpri pane)
    (loop :for abv :in (abbreviations *application-frame*)
          :do (present abv 'abbreviation :stream pane)
          (fresh-line pane))))

;; For the abbreviation we define a PRESENT method in which we present the slots
;; of the abbreviation (SHORT and EXPANSION). In these nested calls of PRESENT
;; we define the modifier that modifies the object.
;; Compare these technique with what is used in the demo address-book.lisp where
;; for each editable slot of an object is defined a new presentation-type and a
;; new command with its translator.

(define-presentation-method present (object (type abbreviation) stream (view textual-view) &key &allow-other-keys)
  (present (short object) 'string :stream stream
                                  :modifier (lambda (new-value) (setf (short object) new-value)))
  (multiple-value-bind (x y) (stream-cursor-position stream)
    (declare (ignore x))
    (setf (stream-cursor-position stream)
          (values (* 4 (stream-character-width stream #\M)) y)))
  (write-string " --> " stream)
  (present (expansion object) 'string
           :stream stream
           :modifier (lambda (new-value) (setf (expansion object) new-value))))

#|
(clim:find-application-frame 'clim-demo.modifier-demo:modifier-demo)
|#
