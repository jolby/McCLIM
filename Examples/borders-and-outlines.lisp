
(defpackage "CLIM-DEMO.BORDERS-AND-OUTLINES"
  (:use "CLIM" "CLIM-LISP")
  (:export "FRAME"))
(in-package "CLIM-DEMO.BORDERS-AND-OUTLINES")

(defun display (frame stream)
  (with-output-as-gadget (stream)
    (declare (ignorable stream))
    (horizontally ()
      (labelling (:label "Shape" :background +white+)
        (make-pane 'option-pane :items climi::*border-types*
                                :value (shape frame)
                                :value-changed-callback
                                (lambda (g v)
                                  (declare (ignore g))
                                  (setf (shape frame) v)
                                  (execute-frame-command frame `(com-redisplay)))))
      (labelling (:label "Filled" :background +white+)
        (make-pane 'option-pane :items '(t nil)
                                :value (filled frame)
                                :value-changed-callback
                                (lambda (g v)
                                  (declare (ignore g))
                                  (setf (filled frame) v)
                                  (execute-frame-command frame `(com-redisplay)))))
      (labelling (:label "Shadow" :background +white+)
        (make-pane 'option-pane :items '(t nil)
                                :value (draw-shadow frame)
                                :value-changed-callback
                                (lambda (g v)
                                  (declare (ignore g))
                                  (setf (draw-shadow frame) v)
                                  (execute-frame-command frame `(com-redisplay)))))
      (labelling (:label "Outline" :background +white+)
        (make-pane 'option-pane :items '(t nil)
                                :value (outline frame)
                                :value-changed-callback
                                (lambda (g v)
                                  (declare (ignore g))
                                  (setf (outline frame) v)
                                  (execute-frame-command frame `(com-redisplay)))))))
  (dotimes (v 40)
    (let ((x (+ (random 500) 50))
          (y (+ (random 300) 150))
          (r (+ 20 (random 30))))
      (draw-circle* stream x y r :ink +light-pink+)
      (draw-circle* stream x y r :filled nil)))
  (terpri stream)

  (surrounding-output-with-border (stream :shape :rectangle :filled nil :padding 20
                                          :line-thickness 4 :line-dashes '(4 8))

    (surrounding-output-with-border (stream :shape (shape frame)
                                            :filled (filled frame)
                                            :shadow (if (draw-shadow frame)
                                                        (compose-in +black+ (make-opacity .4)))
                                            :outline-ink +red+
                                            :highlight-background +deep-pink+
                                            :line-thickness 5
                                            :shadow-offset 100
                                            :radius 25
                                            :outline-p (outline frame)
                                            :move-cursor nil)
      (with-output-as-presentation (stream 42 'integer :single-box t)
        (draw-circle* stream 300 300 100 :ink +light-blue+)
        (draw-circle* stream 300 300 120 :filled nil :line-thickness 10
                                         :ink +dark-red+))
      (draw-text* stream "Domo" 300 300 :align-x :center :align-y :center)))

  (labels ((draw-row (cols ink outline-p)
             (let ((bink (compose-in +grey+ (make-opacity .5))))
               (formatting-row (stream)
                 (dotimes (c cols)
                   (formatting-cell (stream)
                     (surrounding-output-with-border
                         (stream :outline-p outline-p
                                 :filled t
                                 :ink bink
                                 :outline-ink +black+
                                 :padding 16)
                       (draw-circle* stream 0 0 25 :ink ink)))))))
           (draw-table (rows cols ink outline-p)
             (formatting-table (stream :x-spacing 16 :y-spacing 16)
               (dotimes (r rows)
                 (draw-row cols ink outline-p)))))
    (setf (stream-cursor-position stream) (values 700 50))
    (formatting-item-list (stream :n-columns 1)
      (formatting-cell (stream)
        (surrounding-output-with-border (stream)
         (format stream "Oultine = T")))
      (formatting-cell (stream)
        (surrounding-output-with-border (stream :outline-ink +red+
                                                :line-thickness 2
                                                :move-cursor nil
                                                :outline-p nil)
          (draw-table 2 3 +dark-green+ nil)))
      (formatting-cell (stream)
        (surrounding-output-with-border (stream)
         (format stream "Oultine = NIL (overlap is not a glitch!)")))
      (formatting-cell (stream)
        (surrounding-output-with-border (stream :outline-ink +red+
                                                :line-thickness 2
                                                :move-cursor nil
                                                :outline-p nil)
          (draw-table 2 5 +dark-blue+  t))))))

(define-application-frame frame ()
  ((shape :initform :rectangle :accessor shape)
   (filled :initform t :accessor filled)
   (draw-shadow :initform nil :accessor draw-shadow)
   (outline :initform nil :accessor outline))
  (:panes
   (app :application :display-function 'display :width 1280 :height 720
                     :scroll-bars nil))
  (:reinitialize-frames t))

(define-frame-command com-redisplay () ())
(define-frame-command com-selectint ((a 'integer :gesture :select))
  a)

;(find-application-frame 'frame)
