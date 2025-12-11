(in-package "CLIM-USER")

(defclass my-sheet (application-pane) ())

(define-application-frame test-page ()
  ()
  (:geometry :width 800 :height 600)
  (:pane (make-pane 'my-sheet :end-of-line-action :wrap)))

(defparameter *lorem* (lorem-ipsum:paragraphs 2))

(define-presentation-translator act-fill
    (climi::mark-area-gadget nil test-page :gesture nil :menu t)
    (region window)
  (with-bounding-rectangle* (x1 y1 x2 y2) region
    (with-bounding-rectangle* (:x2 vx2) (window-viewport window)
      (with-temporary-margins (window :left   `(:absolute ,x1)
                                      :top    `(:absolute ,y1)
                                      :right  `(:relative ,(- vx2 x2))
                                      :bottom `(:absolute ,y2))
        (do-make window)))))

(defun do-make (window)
  (updating-output (window :unique-id :fancy)
    (climi::reset-stream-cursor window (stream-text-cursor window))
    (draw-design window (stream-page-region window) :ink +light-cyan+)
    (draw-design window (stream-page-region window) :filled nil)
    (dolist (p *lorem*)
      (format window "~a~%" p))))

(defun do-redo (stream)
  (climi::when-let ((record (find-cached-output-record stream nil t
                                                       :unique-id-test 'eql
                                                       :unique-id :fancy)))
    (redisplay-output-record record stream)))

(defun do-move (stream xn yn)
  (climi::when-let ((record (find-cached-output-record stream nil t
                                                       :unique-id-test 'eql
                                                       :unique-id :fancy)))
    (setf (output-record-position record) (values xn yn))
    (climi::with-stream-page-layout (stream
                                     (climi::record-text-cursor record)
                                     (climi::record-page-layout record))
      (do-make stream))
    (dispatch-repaint stream +everywhere+)))

(define-presentation-action act-redo
    (blank-area nil test-page :gesture nil :menu t)
    (object window)
  (do-redo window))

(define-presentation-action act-move
    (blank-area nil test-page :gesture :select :menu t)
    (object window)
  (block act-move
   (climi::when-let ((record (find-cached-output-record window nil t
                                                        :unique-id-test 'eql
                                                        :unique-id :fancy)))
     (tracking-pointer (window)
       (:pointer-motion
        (&key window x y)
        (when (and (<= 0 x 1208) (<= 0 y 720))
          (do-move window x y)))
       (:pointer-button-release
        ()
        (return-from act-move))))))

;; (defmethod note-sheet-region-changed :after ((window my-sheet))
;;   (do-redo window))

(find-application-frame 'test-page)
