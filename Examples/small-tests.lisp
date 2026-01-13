;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2002 by Gilbert Baumann
;;;  (c) copyright 2018-2020 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;  (c) copyright 2017-2026 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Small tests previously put directly in demodemo.lisp.
;;;

(in-package "CLIM-DEMO")

(define-application-frame hbox-test ()
  ()
  (:menu-bar nil)
  (:layouts
   (default
    (horizontally ()
      30
      (make-pane 'push-button :label "Okay"
                              :width '(50 :mm))
      '+fill+
      (make-pane 'push-button :label "Cancel")
      '+fill+
      (make-pane 'push-button :label "Help")
      5))))

(define-application-frame table-test ()
  ()
  (:menu-bar nil)
  (:layouts
   (default
    (tabling (:background +red+)
      (list (make-pane 'push-button :label "Last Name" :max-height +fill+)
            (make-pane 'push-button :label "First Name" #||:max-height +fill+||#))
      (list (make-pane 'push-button :label "C 1 0")
            (make-pane 'push-button :label "C 1 1"))))))

(defun make-label-test-column (title label content)
  (flet ((make-label (align-x align-y)
           (let ((alignment-text (format nil "~S" (list align-x align-y)))
                 (text-style (make-text-style :sans-serif :roman :normal)))
             (macrolet ((frob (label &body contents)
                          `(labelling (:label ,label
                                       :align-x align-x
                                       :label-alignment align-y
                                       :foreground +white+
                                       :background +paleturquoise4+
                                       :text-style text-style)
                             ,@contents)))
               (ecase content
                 (:child (frob label
                           (make-pane 'push-button :label alignment-text
                                                   :text-style text-style
                                                   :max-width 1000
                                                   :max-height 1000)))
                 (:alignment (frob alignment-text))
                 (:label (frob label)))))))
    (labelling (:label title)
      (vertically (:spacing 5 :equalize-width t)
        (make-label :left :top)
        (make-label :center :top)
        (make-label :right :top)
        (make-label :left :bottom)
        (make-label :center :bottom)
        (make-label :right :bottom)))))

(define-application-frame label-test ()
  ()
  (:menu-bar nil)
  (:layouts
   (default
    (vertically (:equalize-width t)
      10
      (labelling (:label "CLIM Label Tests"
                  :align-x :center
                  :text-style (make-text-style :sans-serif :roman :huge)))
      10
      (9/10 (horizontally (:equalize-height t)
              (1/2 (make-label-test-column
                    "Labels with content" #1="Some good label" :child))
              (1/2 (make-label-test-column
                    "Labels without content" #1# :alignment))))))))

(defclass foo-pane (basic-pane)
  ())

(defmethod compose-space ((pane foo-pane) &key width height)
  (declare (ignore width height))
  (make-space-requirement :width 800
                          :height 1e3))

(defmethod handle-repaint ((pane foo-pane) region)
  (draw-line* pane 50 50 200 50)
  (multiple-value-bind (x1 y1 x2 y2) (bounding-rectangle* region)
    (declare (ignore x1 x2))
    (let ((k 20))
      (loop for y from (* k (floor (- y1 10) k)) below (+ y2 10) by k do
            (draw-text* pane (format nil "~D" y) 20 y)))))

(define-application-frame scroll-test
    () ()
    (:menu-bar nil)
    (:layouts
     (defaults
         (scrolling (:width 400 :height 400)
           (make-pane 'foo-pane)))))


;;; Scroll test 2
(define-application-frame scroll-test-2 ()
  ()
  (:menu-bar nil)
  (:geometry :width 1200 :height 400)
  (:panes (out :application-pane :display-function #'scroll-test-display)
          (bam :application-pane :display-function #'scroll-test-display)
          (foo :application-pane :display-function #'scroll-test-display)
          (qux :application-pane :display-function #'scroll-test-display))
  (:layouts (default
                (horizontally ()
                  (labelling (:label "bam") (scrolling () bam))
                  (labelling (:label "foo") (scrolling () foo))
                  (labelling (:label "qux") (scrolling () qux))))))

(defmethod scroll-test-display ((frame scroll-test-2) pane)
  (flet ((draw-rectangle (x1 y1 x2 y2)
           (draw-rectangle* pane x1 y1 x2 y2
                            :filled nil
                            :ink +red+
                            :line-thickness 3
                            :line-dashes t)
           (draw-point* pane x1 y1 :line-thickness 7 :ink +blue+)
           (draw-point* pane x2 y2 :line-thickness 7 :ink +blue+)
           (draw-text* pane (format nil "(~s, ~s)" x1 y1)
                       (+ x1 5) (+ 5 y1)
                       :align-x :left
                       :align-y :top)
           (draw-text* pane (format nil "(~s, ~s)" x2 y2)
                       (- x2 5) (- y2 5)
                       :align-x :right
                       :align-y :bottom)))
    (when (member (pane-name pane) '(bam qux))
      (draw-rectangle -100 -100 +100 +100))
    (when (member (pane-name pane) '(foo qux))
      (draw-rectangle +300 +300 +500 +500))))

(define-application-frame list-test ()
  ()
  (:menu-bar nil)
  (:panes
   (substring :text-field :value "inter"
                          :value-changed-callback
              (lambda (pane value)
                (alexandria:when-let*
                    ((frame (gadget-client pane))
                     (result-list (find-pane-named frame 'result-list)))
                  (setf (list-pane-items result-list)
                        (apropos-list value :clim #+sbcl t)))))
   (result-list
    (make-pane 'list-pane
               :value 'region-intersection
               :items (apropos-list "inter" :clim #+sbcl t)
               :presentation-type-key (constantly 'list-test-symbol)
               :name-key #'string-downcase))
   (interactor :interactor :height 200))
  (:layouts
   (defaults
    (vertically ()
      (labelling (:label "Matching symbols")
        (scrolling (:height 200)
          result-list))
      (spacing (:thickness 4)
        substring)
      interactor))))

(define-presentation-type list-test-symbol ())

(define-list-test-command com-describe-symbol
    ((sym 'list-test-symbol :gesture :select))
  ;; Let's print only three lines, we don't have space for more.
  (with-input-from-string (s (with-output-to-string (s) (describe sym s)))
    (dotimes (x 3)
      (write-line (read-line s nil "") *standard-input*))))

(define-application-frame option-test ()
  ()
  (:menu-bar nil)
  (:panes (option-pane-1 :option-pane
                         :value 1
                         :items '(1 2 3 4 6 7)
                         :value-changed-callback (constantly nil))
          (option-pane-2 :option-pane
                         :value "Option 1"
                         :items '("Option 1" "Option 2" "Option 3" "Option 4" "Option 6" "Option 7")
                         :value-changed-callback (constantly nil)))
  (:layouts
   (:default
    (labelling (:label "Option panes example")
      (vertically ()
        (1/2 option-pane-1)
        (1/2 option-pane-2))))))
