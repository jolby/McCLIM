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
                   :number-of-tick-marks 20
                   :number-of-quanta 20))
   (sv2 (make-pane :slider
                   :min-value 0
                   :max-value 100
                   :value 0
                   :show-value-p t
                   :orientation :vertical
                   :number-of-tick-marks 20))
   (sh3 (make-pane :slider
                   :min-value 0
                   :max-value 100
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
                   :number-of-tick-marks 40)))
  (:layouts
   (default (vertically (:spacing 20)
              (+fill+ (horizontally ()
                        (1/70 sv1)
                        (+fill+ sv2)))
              (1/70 (vertically (:spacing 3)
                      (1/6 sh3)
                      (+fill+ sh4)))))))

(find-application-frame 'slider-test)
