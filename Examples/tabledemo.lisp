(defpackage "CLIM-DEMO.TABLES-WITH-BORDERS"
  (:use "CLIM" "CLIME" "CLIM-LISP")
  (:export "RUN" "TABLES-WITH-BORDERS"))

(in-package "CLIM-DEMO.TABLES-WITH-BORDERS")

(defgeneric display (frame stream type))

(define-application-frame tables-with-borders ()
  ((tab1-active-row  :initform nil :accessor active-row1)
   (tab1-active-cell :initform nil :accessor active-cell1)
   (tab2-active-col  :initform nil :accessor active-col2)
   (tab2-active-cell :initform nil :accessor active-cell2))
  (:menu-bar nil)
  (:panes (s1 :application
              :scroll-bars nil
              :borders nil
              :display-function `(display :row)
              :default-text-style (make-text-style :fix nil nil)
              :text-margins '(:left 50 :top 50))
          (s2 :application
              :scroll-bars nil
              :borders nil
              :display-function `(display :col)
              :default-text-style (make-text-style :fix nil nil)
              :text-margins '(:left 50 :top 50)))
  (:layouts (default (vertically ()
                       (restraining () s1)
                       (restraining () s2))))
  (:geometry :width 1280 :height 720))

(define-presentation-type table-coordinates ())
(define-presentation-type table-coordinates2 ())

(define-tables-with-borders-command (com-select-cell) ((object 't))
  (setf (active-row1 *application-frame*) (car object)
        (active-cell1 *application-frame*) (cdr object)))

(define-tables-with-borders-command (com-select-cell2) ((object 't))
  (setf (active-col2 *application-frame*) (car object)
        (active-cell2 *application-frame*) (cdr object)))

(define-presentation-to-command-translator select-cell
    (table-coordinates com-select-cell tables-with-borders)
    (object)
  (list object))

(define-presentation-to-command-translator select-cell2
    (table-coordinates2 com-select-cell2 tables-with-borders)
    (object)
  (list object))

;;; let's cause some parenthesis cancer
(defmacro maybe-border (options test &body body)
  `(if ,test
       (surrounding-output-with-border ,options ,@body)
       (progn ,@body)))

(defmethod display ((frame tables-with-borders) stream type)
  (macrolet ((formatting-block ((stream) &body body)
               `(ecase type
                  (:row (formatting-row (,stream) ,@body))
                  (:col (formatting-column (,stream) ,@body)))))
    (formatting-table (stream :x-spacing 20 :y-spacing 5)
      (dotimes (row 5)
        (maybe-border (stream :shape :rounded
                              :background +light-goldenrod+
                              :outline-ink +dark-blue+
                              :shadow +gray+
                              :line-thickness 2
                              :line-dashes t
                              :move-cursor nil)
            (eql row (active-row1 frame))
          (formatting-block (stream)
            (dotimes (cell 5)
              (maybe-border (stream :shape :oval
                                    :background +light-sea-green+
                                    :outline-ink +red+
                                    :shadow +gray+
                                    :line-thickness 2
                                    :line-dashes t
                                    :move-cursor nil)
                  (and (eql row (active-row1 frame))
                       (eql cell (active-cell1 frame)))
                (formatting-cell (stream)
                  (with-output-as-presentation (stream (cons row cell)
                                                       'table-coordinates
                                                       :single-box t)
                    (format stream "block ~s, cell ~s" row cell)))))))))))

(defun run ()
  (run-frame-top-level (make-application-frame 'tables-with-borders)))
