(defpackage "CLIM-DEMO.AV-TEST"
  (:use "CLIM" "CLIM-LISP"))

(in-package "CLIM-DEMO.AV-TEST")

(define-application-frame av-test () ()
  (:geometry :width 1280 :height 720)
  (:pane :interactor :text-margins '(:left 20 :top 10)))

(define-av-test-command (com-write-email :name t) ()
  (accepting-values ()
    (formatting-table ()
      (formatting-row ()
        (formatting-cell () (format t "From"))
        (formatting-cell () (format t "daniel@turtleware.eu")))
      (formatting-row ()
        (formatting-cell () (format t "To"))
        (formatting-cell () (accept 'string :prompt nil
                                            :view +text-field-view+
                                            :query-identifier :to)))
      (formatting-row ()
        (formatting-cell () (format t "Subject"))
        (formatting-cell () (accept 'string :prompt nil :view +text-field-view+
                                            :query-identifier :subject))))
    (fresh-line)
    (accept 'string :prompt nil :view +text-editor-view+
                    :query-identifier :body)
    (fresh-line)))

(find-application-frame 'av-test)
