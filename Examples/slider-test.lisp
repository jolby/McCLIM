;;; Display various sliders in different orientations to experiment with
;;; :number-of-tick-marks, :number-of-quanta, :min-label, and :max-label

(defpackage #:clim-demo.slider-test
  (:use #:clim #:clim-lisp)
  (:export #:slider-test))

(in-package #:clim-demo.slider-test)

(define-application-frame slider-test ()
  ()
  (:panes
   (sv1 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 21
                   :number-of-quanta 21
                   :min-label "Vmin"
                   :max-label "Pathological Vmax Label"))
   (sv2 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 20
                   :min-label "Vmin"
                   :max-label "Vmax"
                   :range-label-text-style (make-text-style nil nil :small)))
   (sv8 (make-pane :slider
                   :min-value 100
                   :max-value 0
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 21
                   :min-label "Vmin"
                   :max-label "Vmax"))
   (sv9 (make-pane :slider
                   :max-width 50
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 21
                   :number-of-quanta 21
                   :min-label "Vmin"
                   :max-label "Same as 1 but with max-width on pane"))
   (sv10 (make-pane :slider
                   :max-width 50
                   :min-value 0
                   :max-value 100
                   :value 50
                   :orientation :vertical
                   :number-of-tick-marks 21
                   :number-of-quanta 21
                   :min-label "Vmin"
                   :max-label "Vmax"))
   (sh3 (make-pane :slider
                   :min-value 100
                   :max-value 0
                   :value 0
                   :show-value-p t
                   :orientation :horizontal
                   :number-of-tick-marks 21
                   :number-of-quanta 21))
   (sh4 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :horizontal
                   :number-of-tick-marks 40))
   (sh5 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :horizontal
                   :number-of-tick-marks 11
                   :min-label "Min"
                   :max-label "Max"))
   (sh6 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                  ; :show-value-p t
                   :orientation :horizontal
                   :min-label "Min"
                   :max-label "Max"))
   (sh7 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :horizontal
                   :number-of-tick-marks 11
                   :min-label "wholabelsthelabels"
                   :max-label "foobarbazlispparens")))
  (:layouts
   (default (vertically (:spacing 5)
              (horizontally ()
                (1/70 sv1)
                sv9
                sv10
                (:fill sv2)
                sv8)
              (vertically (:spacing 3)
                (1/50 sh3)
                sh4
                sh5
                sh6
                sh7)))))

(defun slider-test ()
  (run-frame-top-level (make-application-frame 'slider-test)))
