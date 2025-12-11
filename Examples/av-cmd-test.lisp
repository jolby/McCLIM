;;; This is a throw-away test to see whether &key arguments work with AV.

(in-package "CLIM-USER")

(define-application-frame av-cmd-test () ()
  (:geometry :width 1280 :height 720))
(define-av-cmd-test-command (com-test :name t)
    ((a 'string :prompt "Quakamola")
     (b 'integer :prompt "Ficadira")
     &key
     (c 'string :prompt "Zoombina" :when (= b 13) :default "hello")
     (d 'integer :prompt "Boondino"))
  (format t "~&~a ~a ~a ~a~%" a b c d))

(define-av-cmd-test-command (com-letty :name t)
    ((a '(member integer string) :prompt "Quakamola")
     (b (if (unsupplied-p a) nil a)))
  (format t "~&~a ~a~%" a b))

(defparameter *db*
  '((:turtleware "Jack" "Daniel" "A" "L" "J")
    (:hypertronic "Minion 1" "Minion 2" "Minion 3" "Alex")
    (:mictech "Sword" "Fish" "Grendel" "Glenda")
    (:mata "Villain 1" "Villain 2" "Villain 3" "Jack")))

(defun mappend (function &rest lists)
  (loop for results in (apply #'mapcar function lists)
        append results))

(defun all-companies ()
  (mapcar #'car *db*))

(defun all-people ()
  (remove-duplicates (mappend #'cdr *db*) :test #'equal))

(defun companies (person)
  (loop for (company . employees) in *db*
        when (member person employees :test #'equal)
          collect company))

(defun employees (company)
  (cdr (assoc company *db*)))

(defun unsupplied-p (arg)
  (eql arg *unsupplied-argument-marker*))

(define-command (com-pick-person :name t :command-table av-cmd-test)
    ((company `(member ,@(all-companies))
              :view +option-pane-view+)
     (person (if (unsupplied-p company)
                 `(member ,@(all-people))
                 `(member ,@(employees company)))
             :view +option-pane-view+)
     &key
     (status `(member :peon :troll :warrior :warlock)
             :default :peon
             :view +option-pane-view+)
     (extras 'boolean :prompt "Willingly evil?"
                      :view +toggle-button-view+
                      :default nil
                      :when (eql company :mata)))
  (format t "~&~a: ~a ~a ~a~%" company person status extras))

(find-application-frame 'av-cmd-test)
