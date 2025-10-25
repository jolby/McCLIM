;;; Display various sliders in different orientations to experiment with
;;; :number-of-tick-marks, :number-of-quanta, :min-label, and :max-label

(in-package #:clim-user)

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
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 21
                   :min-label "Vmin"
                   :max-label "Vmax"))
   (sh3 (make-pane :slider
                   :min-value 100
                   :max-value 0
                   :value 0
                   :show-value-p t
                   :orientation :horizontal
                   :number-of-tick-marks 20
                   :number-of-quanta 20))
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
                   :show-value-p t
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
   (default (vertically (:spacing 20)
              (+fill+ (horizontally ()
                        (1/70 sv1)
                        (+fill+ sv2)
                        (+fill+ sv8)))
              (1/70 (vertically (:spacing 3)
                      (1/6 sh3)
                      (+fill+ sh4)
                      (+fill+ sh5)
                      (+fill+ sh6)
                      (+fill+ sh7)))))))

(find-application-frame 'slider-test)
