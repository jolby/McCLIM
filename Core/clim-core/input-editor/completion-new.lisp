;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2025 by Daniel Kochmański (daniel@turtleware.eu)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; 24.5 Completion

(in-package "CLIM-INTERNALS")

;;; Potentially (!) relevant gestures. Purposes are partially a guesswork:
;;;
;;; *COMPLETION-GESTURES*         -- :COMPLETE-MAXIMAL without activation
;;; *PARTIAL-COMPLETION-GESTURES* -- :COMPLETE-LIMITED without activation
;;; *HELP-GESTURES* -- provide a contextual help and sometimes :POSSIBILITIES
;;; *POSSIBILITIES-GESTURES* -- provides a contextual help and :POSSIBILITIES
;;; *DELIMITER-GESTURES*     -- :COMPLETE and advance token (when allowed)
;;; *ACTIVATION-GESTURES*    -- :COMPLETE and finish editing (when allowed)
;;; *ABORT-GESTURES*         -- abort the completion context
;;; *ACCELERATOR-GESTURES*   -- advance to the next token (when allowed) (?)
;;;
;;; It is not clear whether arguments PARTIAL-COMPLETERS and DELIMITERS mean the
;;; same thing. For now we take a conservative approach and treat them as the
;;; same (similar to the old implementation). I think that this is wrong.
;;;
;;; The biggest nuisance is the handling ambiguity between delimiter and partial
;;; completer gestures. Consider that we have commands "Zig" and "Zig Zag" where
;;; the space is both a partial completer and a delimiter. What happens when we
;;; press space after "Zig"? CLIM2 says that partial completer takes a priority.

;;; TODO Printing completions in a menu depends on a dynamically bound variable.
;;; The right thing to do is to bind the right clock as possibilities gesture.
;;; For now we just supplement NIL so that there are no runtime errors.
(defvar *completion-possibilities-continuation* nil)

;;; TODO POSSIBILITY-PRINTER and ALLOW-ANY-INPUT.
(defun complete-input (stream function &key partial-completers
                                            allow-any-input
                                            possibility-printer
                                            (help-displays-possibilities t))
  ;; Implementation is allowed to also support other interactive streams.
  (with-partial-completion-gestures (partial-completers :override t)
    (with-input-editing (stream)
      (let ((sp (stream-scan-pointer stream))
            (redraw-counter 0)
            (parser-error-p nil)
            (possibilities-displayed-p nil)
            (inner-stream (encapsulating-stream-stream stream)))
        (symbol-macrolet ((so-far (if (zerop sp)
                                      (stream-input-buffer stream)
                                      (subseq (stream-input-buffer stream) sp))))
          (loop
            (block process-gesture
              (labels ((refresh-debug-typeout ()
                         (redraw-input-buffer stream sp))
                       (display-debug-typeout ()
                         (with-input-editor-typeout (stream :erase t)
                           (with-bounding-rectangle* (:x1 x1 :x2 x2) (climi::stream-page-region stream)
                             (draw-line* stream x1 0 (- x2 20) 0 :ink +transparent-ink+))
                           (format stream "Rescan pointer: ~s~%" sp)
                           (format stream "Activation gestures: ~s~%" *activation-gestures*)
                           (format stream "Delimiter  gestures: ~s~%" *delimiter-gestures*)
                           (format stream "Allow any input: ~s~%" allow-any-input)
                           (format stream "Input context:~%~{ ~s~%~}~%" (mapcar (lambda (c)
                                                                                  (or (ignore-errors (caar c))
                                                                                      (ignore-errors (car c))
                                                                                      c))
                                                                                *input-context*))
                           (format stream "Input buffer: ~s~%" (stream-input-buffer stream))
                           (format stream "Redraw counter: ~s~%" (incf redraw-counter))

                           ;; (format stream "Best match: ~s~%" string)
                           ;; (format stream "Best object: ~s~%" object)
                           ;; (format stream "Success: ~s~%" successp)
                           ;; (format stream "Object (1/~a): ~s~%" nmatches object)
                           (format stream "Possibilities displayed: ~a~%" possibilities-displayed-p)
                           (format stream "Parser ERROR: ~a~%" parser-error-p)
                           (format stream "~%")
                           (loop for action in '(:complete :complete-limited :complete-maximal)
                                 do (format stream "~a: ~s~%" action (funcall function so-far action)))
                           (multiple-value-bind (nmatches possibilities)
                               (search-possibilities :possibilities)
                             (format stream "~%~d possibilities:~%~{ ~a~%~}"
                                     nmatches possibilities))))
                       (search-possibilities (action)
                         (multiple-value-bind (string successp object nmatches possibilities)
                             (funcall function so-far action)
                           (declare (ignore string successp object))
                           (values nmatches possibilities)))
                       (display-possibilities ()
                         ;; IMPLEMENTME
                         (notf possibilities-displayed-p)
                         (refresh-debug-typeout))
                       (update-input-string (action)
                         (multiple-value-bind (string successp object)
                             (funcall function so-far action)
                           (unless (string= string so-far)
                             (replace-input stream string :buffer-start sp)
                             (redraw-input-buffer stream sp))
                           (values string successp object)))
                       (finish-input-string (condition activator object success string)
                         ;; Unread the activation gesture.
                         (stream-unread-gesture inner-stream activator)
                         ;; This signal will set the flag that will make the
                         ;; rescan loop return the result instead of looping
                         ;; again over the body.
                         (signal condition)
                         ;; Return from the function.
                         (return-from complete-input (values object success string)))
                       (accept-any-input (action condition activator)
                         (multiple-value-bind (string successp object)
                             (funcall function so-far action)
                           (if (string= string so-far)
                               (finish-input-string condition activator object successp so-far)
                               (finish-input-string condition activator nil t so-far))))
                       (accept-try-input (action condition activator)
                         (multiple-value-bind (string successp object)
                             (update-input-string action)
                           (if successp
                               (finish-input-string condition activator object successp string)
                               (simple-parse-error "Completion failed"))))
                       (accept-input-string (action condition activator)
                         (if allow-any-input
                             (accept-any-input action condition activator)
                             (accept-try-input action condition activator))
                         ;; If we returned here, then there was a parsing error.
                         (setf parser-error-p t)
                         (refresh-debug-typeout))
                       (handle-accelerator (c)
                         ;; When we want to return from the input editing
                         ;; context it is necessary to signal the accelerator
                         ;; gesture, otherwise the rescan loop will call this
                         ;; continuation again. -- jd 2025-03-12
                         ;;
                         ;; When we want for the gesture to be processed by the
                         ;; input editing stream (i.e to insert it in a buffer)
                         ;; then we let this function return. If we want for the
                         ;; gesture to not be processed, then transfer control.
                         ;;
                         ;; Note that spec says, that partial delimiter may
                         ;; shadow a delimiter and an activation gesture.
                         (let ((gesture (accelerator-gesture-event c)))
                           (cond
                             ((possibilities-gesture-p gesture)
                              (display-possibilities)
                              (return-from process-gesture))
                             ((help-gesture-p gesture)
                              (when help-displays-possibilities
                                (display-possibilities))
                              (return-from process-gesture))
                             ((completion-gesture-p gesture)
                              ;; We don't want [tab] in the input buffer.
                              (update-input-string :complete-maximal)
                              (return-from process-gesture))
                             ((partial-completion-gesture-p gesture)
                              ;; But we want the token separator.
                              (update-input-string :complete-limited))
                             ((delimiter-gesture-p gesture)
                              (accept-input-string :complete c gesture)
                              (return-from process-gesture))
                             ((activation-gesture-p gesture)
                              ;; This clause is always true.
                              (accept-input-string :complete c gesture)
                              (return-from process-gesture)))))
                       (handle-abort (c)
                         (signal c)
                         (return-from complete-input (values nil nil nil))))
                (handler-bind ((accelerator-gesture #'handle-accelerator)
                               (abort-gesture #'handle-abort))
                  (with-activation-gestures ((append *help-gestures* *possibilities-gestures*
                                                     *completion-gestures*
                                                     *partial-completion-gestures*
                                                     *delimiter-gestures*
                                                     *standard-activation-gestures*)
                                             :override t)
                    (display-debug-typeout)
                    (read-gesture :stream stream)))))))))))

;;; Here we can decide whether we the character case matters.
(defparameter *match-test* #'char-equal)

(defun match-prefix (user-input possibility)
  (let ((ndx (mismatch user-input possibility :test *match-test*)))
    (or (null ndx) (= ndx (length user-input)))))

(defun match-apropos (user-input possibility)
  (search user-input possibility :test *match-test*))

(defun match-fuzzy (user-input possibility)
  (loop for character across user-input
        for position = (position character possibility :test *match-test*)
          then (position character possibility :start (1+ position)
                                               :test *match-test*)
        when (null position) do
          (return-from match-fuzzy nil))
  t)

(defun match-compound (user-input possibility match-chunk)
  (flet ((split-sequence (string predicate)
           (loop for start = 0 then (1+ split) ; 1+ skips the delimiter
                 for split = (position-if predicate string :start start)
                 collect (subseq string start split)
                 while split)))
   (let ((source-chunks (split-sequence user-input #'partial-completion-gesture-p))
         (target-chunks (split-sequence possibility #'partial-completion-gesture-p)))
     (loop for src-chunk = (pop source-chunks)
           for dst-chunk = (pop target-chunks)
           while (or src-chunk dst-chunk)
           if (and dst-chunk
                   (or (null src-chunk)
                       (funcall match-chunk src-chunk dst-chunk)))
             collect dst-chunk
           else
             do (return-from match-compound nil)))))

(defun match-prefix-compound (user-input possibility)
  (match-compound user-input possibility #'match-prefix))

;;; This one works great!
(defun match-fuzzy-compound (user-input possibility)
  (match-compound user-input possibility #'match-fuzzy))

(defun make-longest-completer (so-far)
  (let ((best-object nil)
        (best-string nil)
        (diverge-ndx nil)
        (exact-match nil)
        (match-count 0))
    (values
     (lambda (string object result)
       (declare (ignore result))
       (incf match-count)
       (when (null exact-match)
         (cond ((null (mismatch so-far string :test *match-test*))
                (setf best-object object
                      best-string string
                      diverge-ndx nil
                      exact-match t))
               ((null best-object)
                (setf best-object object
                      best-string string
                      diverge-ndx (length string)))
               ((when-let ((ndx (mismatch best-string string :test *match-test*)))
                  (minf diverge-ndx ndx))))))
     (lambda ()
       (case match-count
         (0 (values so-far nil nil 0 nil))
         (1 (values best-string t best-object match-count nil))
         (otherwise
          (if exact-match
              (values best-string t best-object match-count nil)
              (values (subseq best-string 0 diverge-ndx) nil best-object match-count nil))))))))

#+ (or)
(multiple-value-bind (add fin)
    (make-longest-completer "")
  (funcall add "Hello" :hello t)
  (funcall add "Clear" :hello t)
  (funcall add "Hack" :hello t)
  (funcall fin))

(defun make-partial-completer (so-far)
  (multiple-value-bind (adder finish)
      (make-longest-completer so-far)
    (values
     adder
     (lambda ()
       (multiple-value-bind (string success object nmatches)
           (funcall finish)
         (if-let ((ndx (position-if #'partial-completion-gesture-p string
                                    :start (length so-far))))
           (values (subseq string 0 ndx) nil object nmatches nil)
           (values string success object nmatches nil)))))))

;;; The maximal completer has a nice property of ignoring mismatch between
;;; different (valid) delimiters. For example "Brown_Fox" may match "Brown-Fox".
(defun make-maximal-completer (so-far)
  (let ((best-object nil)
        (best-string nil)
        (merge-chunk nil)
        (exact-match nil)
        (match-count 0))
    (values
     (lambda (string object result)
       (incf match-count)
       (when (null exact-match)
         (cond ((null (mismatch so-far string :test *match-test*))
                (setf best-object object
                      best-string string
                      merge-chunk result
                      exact-match t))
               ((null best-object)
                (setf best-object object
                      best-string string
                      merge-chunk result))
               (t
                (setf merge-chunk
                      (loop for chunk-1 in merge-chunk
                            for chunk-2 in result
                            for ndx = (mismatch chunk-1 chunk-2 :test *match-test*)
                            collect (subseq chunk-1 0 ndx)))))))
     (lambda ()
       (case match-count
         (0 (values so-far nil nil 0 nil))
         (1 (values best-string t best-object match-count nil))
         (otherwise
          (let* ((del (find-if #'characterp *partial-completion-gestures*))
                 (fmt (if (null del) "~{~a~}"
                          (substitute del #\- "~{~a~^-~}")))
                 (str (format nil fmt merge-chunk)))
            (values str nil nil match-count nil))))))))

(defun make-consing-completer (so-far)
  (let ((match-count 0))
    (collect (possibilities)
     (values
      (lambda (string object result)
        (declare (ignore result))
        (incf match-count)
        (possibilities (cons string object)))
      (lambda ()
        (values so-far nil nil match-count (possibilities)))))))

(defun make-counter-completer (so-far)
  (let ((match-count 0))
    (values
     (lambda (string object result)
       (declare (ignore string object result))
       (incf match-count))
     (lambda ()
       (values so-far nil nil match-count nil)))))

(defun complete-from-generator (so-far generator delimiters
                                &key (action :complete)
                                     (predicate (constantly t)))
  (with-partial-completion-gestures (delimiters :override t)
    (flet ((process-completer (completer match-fun)
             (multiple-value-bind (adder finalizer)
                 (funcall completer so-far)
               (flet ((suggester (string object)
                        (when-let ((result (and (funcall predicate object)
                                                (funcall match-fun so-far string))))
                          (funcall adder string object result))))
                 (funcall generator so-far #'suggester)
                 (funcall finalizer)))))
      (ecase action
        (:complete
         (process-completer #'make-longest-completer #'match-prefix))
        ;; Complete the current "chunk".
        (:complete-limited
         (process-completer #'make-partial-completer #'match-prefix))
        ;; Complete all "chunks" individually (compound match).
        (:complete-maximal
         ;; We can simply stick here #'match-fuzzy-compound and it just works!
         (process-completer #'make-maximal-completer #'match-prefix-compound))
        ;; Possibility operations.
        (:possibilities
         (process-completer #'make-consing-completer #'match-prefix))
        ;; Dynamic Windows actions.
        (:apropos-possibilities
         (process-completer #'make-consing-completer #'match-apropos))
        ;; Undocumented
        (:compound-possibilities
         (process-completer #'make-consing-completer #'match-prefix-compound))
        (:fuzzy-possibilities
         (process-completer #'make-consing-completer #'match-fuzzy))
        ;; The following operators are not specified in CLIM II.
        (:possibilities-quick-length
         (process-completer #'make-counter-completer #'match-prefix))
        (:apropos-possibilities-quick-length
         (process-completer #'make-counter-completer #'match-apropos))
        (:compound-possibilities-quick-length
         (process-completer #'make-counter-completer #'match-prefix-compound))))))

(defun complete-from-possibilities (so-far possibilities delimiters
                                    &key (action :complete)
                                      (predicate (constantly t))
                                      (name-key #'first)
                                      (value-key #'second))
  (flet ((generator (so-far suggester)
           (declare (ignore so-far))
           (domap (possibility possibilities)
             (funcall suggester
                      (funcall name-key possibility)
                      (funcall value-key possibility)))))
    (complete-from-generator so-far #'generator delimiters
                             :action action
                             :predicate predicate)))

(defmacro completing-from-suggestions ((stream &rest args) &body body)
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (completer user-input suggester)
      `(flet ((,completer (so-far action)
                (flet ((generator (,user-input ,suggester)
                         (declare (ignore ,user-input))
                         (flet ((suggest (completion object)
                                  (funcall ,suggester completion object)))
                           ,@body)))
                  (complete-from-generator so-far #'generator
                                           *partial-completion-gestures* :action action))))
         (complete-input ,stream (function ,completer) ,@args)))))
