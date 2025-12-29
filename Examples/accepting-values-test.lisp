(defpackage "CLIM-DEMO.ACCEPTING-VALUES"
  (:use "CLIM-LISP" "CLIM")
  (:export "AV-TEST"))
(in-package "CLIM-DEMO.ACCEPTING-VALUES")

(defun make-av-toggle (slot-name default)
  (with-application-frame (frame)
    (flet ((clb (gadget button)
             (declare (ignore gadget))
             (let ((label (gadget-label button)))
               (cond
                 ((string= label "yes")
                  (setf (slot-value frame slot-name) t))
                 ((string= label "no")
                  (setf (slot-value frame slot-name) nil))))))
      (cond
        ((string= default "yes")
         (clim:with-radio-box (:orientation :vertical :value-changed-callback #'clb)
           "no"
           (radio-box-current-selection "yes")))
        ((string= default "no")
         (clim:with-radio-box (:orientation :vertical :value-changed-callback #'clb)
           (radio-box-current-selection "no")
           "yes"))))))

(define-application-frame av-test ()
  ((own-window-p :initform nil)
   (align-prompts-p :initform t))
  (:menu-bar t)
  (:pointer-documentation t)
  (:geometry :width 1280 :height 720)
  (:panes
   (own-window-option
    (make-av-toggle 'own-window-p "no"))
   (align-prompts-option
    (make-av-toggle 'align-prompts-p "yes"))
   (interactor :interactor :display-function #'av-test-display-screen
               :text-margins '(:left 20 :top 10 :right 20)))
  (:layouts
   (defaults
    (horizontally ()
      (vertically ()
        (labelling (:label "Own Window")
          own-window-option)
        (labelling (:label "Align Prompts")
          align-prompts-option)
        +fill+)
      interactor))))

(defparameter *av-test-cases*
  '(com-accepting-interval com-accepting-square
    com-reset-clock-1 com-reset-clock-2
    com-accepting-tag
    com-menu-choose-1 com-menu-choose-2 com-menu-choose-3 com-menu-choose-4
    com-accept-popup
    com-accepting-with-list-pane
    com-accepting-with-text-field
    com-accepting-with-gadgets))

(defun av-test-display-screen (frame pane)
  (declare (ignore frame))
  (with-text-size (pane :large)
    (flet ((printer (object stream)
             (surrounding-output-with-border (stream
                                              :background +light-grey+
                                              :highlight-background +light-yellow+)
               (present object 'command :stream stream :sensitive nil))))
      (format-items *av-test-cases* :stream pane :presentation-type 'command
                                    :printer #'printer))
    (fresh-line pane)))

(define-av-test-command (com-refresh-av-test :name t :menu t)
    ()
  (with-application-frame (frame)
    (redisplay-frame-panes frame :force-p t)))

(defvar *own-window-p* nil)
(defvar *align-prompts-p* nil)

(defmacro call-accepting-values-test (name form)
  `(with-slots (own-window-p align-prompts-p) clim:*application-frame*
     (let ((*align-prompts-p* align-prompts-p)
           (*own-window-p* own-window-p))
       (format t "Test: ~A~%" ',name)
       (format t "Result: ~S~%" (multiple-value-list ,form))
       (finish-output))))

(defmacro define-accepting-values-test (call-form)
  (destructuring-bind (name . args) call-form
    (declare (ignore args))
    (let ((command-name (alexandria:symbolicate 'com- name)))
      `(define-av-test-command (,command-name :name t) ()
         (call-accepting-values-test ,name ,call-form)))))

(define-accepting-values-test (accepting-interval))
(define-accepting-values-test (accepting-square))
(define-accepting-values-test (reset-clock-1))
(define-accepting-values-test (reset-clock-2))
(define-accepting-values-test (accepting-tag))
(define-accepting-values-test (menu-choose-1))
(define-accepting-values-test (menu-choose-2))
(define-accepting-values-test (menu-choose-3))
(define-accepting-values-test (menu-choose-4))
(define-accepting-values-test (accept-popup))
(define-accepting-values-test (accepting-with-list-pane))
(define-accepting-values-test (accepting-with-text-field))
(define-accepting-values-test (accepting-with-gadgets))



;;; Some simple examples from the Franz user manual. You can run
;;; these from the listener.
(defun accepting-interval (&key (min -1.0) (max 1.0) (stream *query-io*))
  (clim:accepting-values (stream :resynchronize-every-pass t
                                 :own-window *own-window-p*
                                 :align-prompts *align-prompts-p*)
    (fresh-line stream)
    (setq min (clim:accept 'real :default min :prompt "Min":stream stream))
    (fresh-line stream)
    (setq max (clim:accept 'real :default max :prompt "Max" :stream stream))
    (when (< max min)
      (rotatef min max)))
  (values min max))

(defun accepting-square
    (&key (xmin -1.0) (xmax 1.0) (ymin -1.0) (ymax 1.0) (stream *query-io*))
  (let (xmin-changed xmax-changed ymin-changed ymax-changed ptype)
    (accepting-values (stream :resynchronize-every-pass t
                              :own-window *own-window-p*
                              :align-prompts *align-prompts-p*)
      (fresh-line stream)
      (multiple-value-setq (xmin ptype xmin-changed)
        (accept 'real :default xmin :prompt "Xmin" :stream stream))
      (fresh-line stream)
      (multiple-value-setq (xmax ptype xmax-changed)
        (accept 'real :default xmax :prompt "Xmax" :stream stream))
      (fresh-line stream)
      (multiple-value-setq (ymin ptype ymin-changed)
        (accept 'real :default ymin :prompt "Ymin" :stream stream))
      (fresh-line stream)
      (multiple-value-setq (ymax ptype ymax-changed)
        (accept 'real :default ymax :prompt "Ymax" :stream stream))
      (cond ((or xmin-changed xmax-changed)
             (let ((y-center (/ (+ ymax ymin) 2.0))
                   (x-half-width (/ (- xmax xmin) 2.0)))
               (setq ymin (- y-center x-half-width)
                     ymax (+ y-center x-half-width)))
             (setq xmin-changed nil xmax-changed nil))
            ((or ymin-changed ymax-changed)
             (let ((x-center (/ (+ xmax xmin) 2.0))
                   (y-half-width (/ (- ymax ymin) 2.0)))
               (setq xmin (- x-center y-half-width)
                     xmax (+ x-center y-half-width)))
             (setq ymin-changed nil
                   ymax-changed nil)))))
  (values xmin xmax ymin ymax))

(defun reset-clock-1 (&key (stream *query-io*))
  (multiple-value-bind (second minute hour day month)
      (decode-universal-time (get-universal-time))
    (declare (ignore second))
    (restart-case
        (progn
          (clim:accepting-values (stream :own-window *own-window-p*
                                         :align-prompts *align-prompts-p*)
            (format stream "Enter the time~%")
            (setq month (clim:accept 'integer :stream stream
                                      :default month :prompt "Month"))
            (terpri stream)
            (setq day (clim:accept 'integer :stream stream
                                    :default day :prompt "Day"))
            (terpri stream)
            (setq hour (clim:accept 'integer :stream stream
                                     :default hour :prompt "Hour"))
            (terpri stream)
            (setq minute (clim:accept 'integer :stream stream
                                       :default minute :prompt "Minute")))
          ;; This could be code to reset the time, but instead
          ;; we’re just printing it out
          (format nil "New values: Month: ~D, Day: ~D, Time: ~D:~2,'0D."
                  month day hour minute))
      (abort () (format nil "Time not set")))))

(defun reset-clock-2 (&key (stream *query-io*))
  (multiple-value-bind (second minute hour day month)
      (decode-universal-time (get-universal-time))
    (restart-case
        (progn
          (clim:accepting-values (stream :own-window *own-window-p*
                                         :align-prompts *align-prompts-p*)
            (format stream "Enter the time~%")
            (setq month (clim:accept 'integer :stream stream
                                     :default month :prompt "Month"))
            (terpri stream)
            (setq day (clim:accept 'integer :stream stream
                                   :default day :prompt "Day"))
            (terpri stream)
            (setq hour (clim:accept 'integer :stream stream
                                    :default hour :prompt "Hour"))
            (terpri stream)
            (setq minute (clim:accept 'integer :stream stream
                                      :default minute :prompt "Minute"))
            (terpri stream)
            (clim:accept-values-command-button (stream) "Zero seconds"
              (setq second 0)))
          ;; This could be code to reset the time, but
          ;; instead we’re just printing it out
          (format nil "New values: Month: ~D, Day: ~D, Time: ~D:~2,'0D:~2,'0D."
                  month day hour minute second))
      (abort () (format t "Time not set")))))

(defun accepting-tag (&key (stream *query-io*))
  (let (a b c)
    (accepting-values
        (stream :initially-select-query-identifier 'the-tag
                :own-window *own-window-p*
                :align-prompts *align-prompts-p*)
      (terpri stream)
      (setq a (accept 'pathname :prompt "A pathname" :stream stream))
      (terpri stream)
      (setq b (accept 'integer :prompt "A number"
                       :query-identifier 'the-tag :stream stream))
      (terpri stream)
      (setq c (accept 'string :prompt "A string" :stream stream)))
    (values a b c)))

;; menu choose

(defun menu-choose-1 ()
  (menu-choose '(("One" :value 1 :documentation "the loneliest number")
                 ("Two" :value 2 :documentation "for tea")
                 ("Seventeen" :documentation "what can be said about this?"))))

(defun menu-choose-2 ()
  (menu-choose '(1 2 17)
               :printer #'(lambda (item stream) (format stream "~R" item))))

(defun menu-choose-3 ()
  (menu-choose '(circle square triangle)
               :printer #'(lambda (item stream)
                            (clim:with-drawing-options (stream :ink clim:+yellow+)
                              (case item
                                (circle (clim:draw-circle* stream 0 0 10))
                                (square (clim:draw-polygon*
                                         stream '(-8 -8 -8 8 8 8 8 -8)))
                                (triangle (clim:draw-polygon*
                                           stream '(10 8 0 -10 -10 8))))))))
(defun menu-choose-4 ()
  (clim:menu-choose
   '(("Class: Osteichthyes"
      :documentation "Bony fishes"
      :style (nil :italic nil))
     ("Class: Chondrichthyes"
      :documentation "Cartilagenous fishes"
      :style (nil :italic nil)
      :items (("Order: Squaliformes" :documentation "Sharks")
              ("Order: Rajiformes" :documentation "Rays")))
     ("Class: Mammalia"
      :documentation "Mammals"
      :style (nil :italic nil)
      :items (("Order Rodentia"
               :items ("Family Sciuridae"
                       "Family Muridae"
                       "Family Cricetidae"
                       ("..." :value nil)))
              ("Order Carnivora"
               :items ("Family: Felidae"
                       "Family: Canidae"
                       "Family: Ursidae"
                       ("..." :value nil)))
              ("..." :value nil)))
     ("..." :value nil))))

;;; Test of McCLIM extension

(defun accept-popup ()
  (let ((view (make-instance 'climi::pop-up-menu-view))
        activity-1 activity-2 name result)
    (macrolet ((one-of (var &rest options)
                 `(setf ,var (accept '(completion ,options)
                                     :default ,(first options)
                                     :view view :prompt nil
                                     :query-identifier ',var))))
      (with-text-family (t :fix)
       (accepting-values (t :align-prompts nil :label nil)
         (format t "All ")
         (one-of activity-1 "work" "grift" "review" "meetings")
         (format t " and ")
         (one-of activity-2 "no play" "no games" "no fun" "stress")
         (format t " makes ")
         (one-of name "Jack" "Daniel" "John" "Mark")
         (format t " a ")
         (one-of result "dull boy" "boring man" "radical")
         (format t ".~%")
         (dotimes (v 8)
           (format t "All ~a and ~a makes ~a a ~a.~%"
                   activity-1 activity-2 name result))
         (values activity-1 activity-2  name result))))))

;;; Test of dialog with list-pane-view

(defconstant +states+
  '(("Alabama" AL)
    ("Alaska" AK)
    ("Arizona" AZ)
    ("Arkansas" AR)
    ("California" CA)
    ("Colorado" CO)
    ("Connecticut" CT)
    ("Delaware" DE)
    ("Florida" FL)
    ("Georgia" GA)
    ("Hawaii" HI)
    ("Idaho" ID)
    ("Illinois" IL)
    ("Indiana" IN)
    ("Iowa" IA)
    ("Kansas" KS)
    ("Kentucky" KY)
    ("Louisiana" LA)
    ("Maine" ME)
    ("Maryland" MD)
    ("Massachusetts" MA)
    ("Michigan" MI)
    ("Minnesota" MN)
    ("Mississippi" MS)
    ("Missouri" MO)
    ("Montana" MT)
    ("Nebraska" NE)
    ("Nevada" NV)
    ("New Hampshire" NH)
    ("New Jersey" NJ)
    ("New Mexico" NM)
    ("New York" NY)
    ("North Carolina" NC)
    ("North Dakota" ND)
    ("Ohio" OH)
    ("Oklahoma" OK)
    ("Oregon" OR)
    ("Pennsylvania" PA)
    ("Rhode Island" RI)
    ("South Carolina" SC)
    ("South Dakota" SD)
    ("Tennessee" TN)
    ("Texas" TX)
    ("Utah" UT)
    ("Vermont" VT)
    ("Virginia" VA)
    ("Washington" WA)
    ("West Virginia" WV)
    ("Wisconsin" WI)
    ("Wyoming" WY)))

(defconstant +presidential-candidates+
  '(("Barak Obama" obama)
    ("Mitt Romney" romney)))

(defconstant +vp-candidates+
  '(("Joseph Biden" biden)
    ("Paul Ryan" ryan)))

(defun accepting-with-list-pane (&key (stream *query-io*))
  "Tests a list pane gadget in an accepting-values dialog."
  (let ((abbrev nil)
        (prez nil)
        (vp nil))
    (accepting-values (stream :resynchronize-every-pass t
                              :own-window *own-window-p*
                              :align-prompts *align-prompts-p*
                              :exit-boxes '((:exit "Accept" :label "Accept")
                                            (:abort "Cancel" :label "Cancel")))
      (formatting-table (stream :x-spacing 28)
        (formatting-row (stream)
          (formatting-cell (stream)
            (format stream "STATE"))
          (formatting-cell (stream)
            (format stream "PRESIDENT"))
          (formatting-cell (stream)
            (format stream "VICE PRESIDENT")))
        (formatting-row (stream)
          (formatting-cell (stream)
            (setq abbrev (accept `((completion ,+states+ :value-key cadr)
                                   :name-key car)
                                 :view `(list-pane-view :visible-items 10)
                                 :stream stream
                                 :prompt nil
                                 :query-identifier 'abbrev))
            (fresh-line stream)
            (accept-values-command-button
                (stream)
                "cheer"
              (notify-user *application-frame* "Go USA!")))
          (formatting-cell (stream)
            (setq prez (accept `((completion ,+presidential-candidates+
                                             :value-key cadr)
                                 :name-key car)
                               :view 'list-pane-view
                               :stream stream
                               :prompt nil
                               :query-identifier 'prez)))
          (formatting-cell (stream)
            (setq vp (accept `((completion ,+vp-candidates+ :value-key cadr)
                               :name-key car)
                             :view 'list-pane-view
                             :stream stream
                             :prompt nil
                             :query-identifier 'vp))))))
    (notify-user *application-frame*
                 (format nil "~a, ~a, and ~a were selected." abbrev prez vp))
    (values abbrev prez vp)))

(defun accepting-with-text-field (&key (stream *query-io*))
  (clim:accepting-values (stream :resynchronize-every-pass t
                                 :own-window *own-window-p*
                                 :align-prompts *align-prompts-p*)
    (fresh-line stream)
    (let (results)
      (macrolet ((generate-accept (type prompt view &rest keys)
                   `(progn
                      (push (accept ,type :prompt ,prompt :view ,view :stream stream ,@keys) results)
                      (fresh-line stream))))
        (generate-accept 'string "text field a [string]" '(text-field-view))
        (generate-accept 'string "text field b [string]" '(text-field-view)))
      (nreverse results))))

(defun accepting-with-gadgets (&key (stream *query-io*))
  (clim:accepting-values (stream :resynchronize-every-pass t
                                 :own-window *own-window-p*
                                 :align-prompts *align-prompts-p*)
    (fresh-line stream)
    (let (results)
      (macrolet ((generate-accept (type prompt view &rest keys)
                   `(progn
                      (push (accept ,type :prompt ,prompt :view ,view :stream stream ,@keys) results)
                      (fresh-line stream))))
        (generate-accept 'boolean "Toggle button [boolean]" +toggle-button-view+)
        (generate-accept '(member 1 2 3 4) "Radio Box [completion] " +radio-box-view+ :default 3)
        (generate-accept '(member "first" "second" "third") "Radio Box vertical [completion] " '(radio-box-view :orientation :vertical))
        (generate-accept '(member "Red" "Green" "Blue") "List pane [completion] " +list-pane-view+)
        (generate-accept '(member-sequence ("Male" "Female") :test string=) "Option pane [completion] " +option-pane-view+ :default "Male")
        (generate-accept '(subset 1 10 100 1000) "Check list [subset]" +check-box-view+ :default '(1 1000))
        (generate-accept '(subset :a :b :c :d) "List pane [subset]" +list-pane-view+ :default '(:a))
        (generate-accept '(float -1 1) "slider [float]" '(slider-view :orientation :horizontal :decimal-places 2) :default 0)
        (generate-accept '(integer 0 10) "slider [integer]" +slider-view+ :default 0)
        (generate-accept 'string "text editor [string]" '(text-editor-view :ncolumns 10 :nlines 10))
        (generate-accept 'string "text field [string]" '(text-field-view)))
      (nreverse results))))
