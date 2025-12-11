(defpackage "EU.TURTLEWARE.INPUT-EDITING-MANUAL"
  (:use "CLIM-LISP" "CLIM" "CLIME"))
(in-package "EU.TURTLEWARE.INPUT-EDITING-MANUAL")

(define-application-frame my-frame ()
  ()
  (:reinitialize-frames t)
  (:pane :application :display-time nil
         :width 1280 :height 720
         :text-style (make-text-style :fix nil :large)
         :vertical-spacing 0
         :text-margins '(:left 10 :top 20)))

(define-gesture-name :edit :pointer-button-press (:left :control)
  :unique nil)

(define-gesture-name :edit* :pointer-button-press (:right :control)
  :unique nil)

(define-gesture-name :delete :pointer-button-press (:middle :control)
  :unique nil)

(define-presentation-action open-editor
    (blank-area nil my-frame :gesture :edit :menu nil)
    (object window)
  (let* ((count 0)
         (result (with-input-editing (window :initial-contents "")
                   (incf count)
                   (input-editor-format window "jd@turtleware.eu> ")
                   (with-input-editor-typeout (window :erase t)
                     (format window "Iteration: ~s~%" count)
                     (format window "Current string: ~s~%" (stream-input-buffer window))
                     (format window "Select slide: ~s~%" (climi::find-slide window :select)))
                   (loop for g = (read-gesture :stream window :timeout 0)
                         while g
                         when (eql #\! g)
                           do (input-editor-format window "Hello ~a!" count))
                   (cons :editor (stream-input-buffer window)))))
    (fresh-line window)
    (format window "Result is: ~s~%" result)))

(define-presentation-action clear-window
    (blank-area nil my-frame :gesture :delete :menu nil)
    (object)
  (window-clear *standard-output*))

(defun try-complete-from-generator (stream)
  (input-editor-format stream "generator> ")
  (labels ((llm-slop (prompt so-far)
             ;; Instead of LLM we should hook here aspell to do something useful.
             (cond
               ((string= prompt "Snarky")
                (unless (search "... yeah, right!" so-far)
                  (format nil "~a... yeah, right!" so-far)))
               ((string= prompt "Honest")
                "I'm sorry, but as an AI language model, I can't do anything useful.")))
           (generate (so-far suggester)
             (funcall suggester (llm-slop "Snarky" so-far) :snarky)
             (funcall suggester (llm-slop "Honest" so-far) :honest))
           (complete (so-far action)
             (complete-from-generator so-far #'generate () :action action)))
    (complete-input stream #'complete :allow-any-input t)))

(defun try-complete-from-possibilities (stream)
  (input-editor-format stream "possibilities> ")
  (let ((months '(("January" :jan) ("February" :feb) ("March"     :mar)
                  ("April"   :apr) ("May"      :may) ("June"      :jun)
                  ("July"    :jul) ("August"   :aug) ("September" :sep)
                  ("October" :oct) ("November" :nov) ("December"  :dec))))
    (flet ((complete (so-far action)
             (complete-from-possibilities so-far months () :action action)))
      (complete-input stream #'complete))))

(defun try-complete-from-suggestions (stream)
  (input-editor-format stream "suggestions> ")
  (let ((ticks '(0 10 20 30 40 50 60 70 80 90 100)))
    (completing-from-suggestions (stream)
      (loop for (start end) on ticks
            do (suggest (format nil "Range [~a ~a]" start end)
                        (cons start end))))))

(define-presentation-action open-editor-with-completions
    (blank-area nil my-frame :gesture :edit* :menu nil)
    (object window)
  (let* ((what (accept '(member :gen :pos :sug) :stream window))
         (result (with-input-editing (window)
                   (ecase what
                     (:gen (try-complete-from-generator window))
                     (:pos (try-complete-from-possibilities window))
                     (:sug (try-complete-from-suggestions window))))))
    (format window "Result: ~s~%" result)))

;(find-application-frame 'my-frame)

