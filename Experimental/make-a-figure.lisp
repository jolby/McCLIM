(in-package "CLIM-USER")

(defun pick-a-figure (resync)
  (accepting-values (t :own-window t :align-prompts t
                       :initially-select-query-identifier "P1"
                       :resynchronize-every-pass resync)
    (let ((figure (accept '(member :rectangle :circle-1 :circle-2 :circle-3)
                          :prompt "Figure" :view +option-pane-view+
                          :default :rectangle)))
      (terpri)
      (case figure
        (:rectangle
         (list (accept 'integer :default 1337 :prompt "X1")
               (accept 'integer :default 1338 :prompt "Y1")
               (accept 'integer :prompt "X2")
               (accept 'integer :prompt "Y2")))
        (:circle-1
         (list (accept 'point :prompt "Center")
               (accept 'float :prompt "Radius")))
        (:circle-2
         (list (accept 'point :prompt "Center")
               (accept '(integer 25 75) :prompt "Radius" :view +slider-view+)))
        (:circle-3
         (list (accept 'point :prompt "Center")
               (accept '(integer 0 100) :prompt "Radius" :view +slider-view+))))
      (terpri)
      (accept-values-command-button () "resynchronize"
        (accept-values-resynchronize *standard-input*)))))

(pick-a-figure nil)
