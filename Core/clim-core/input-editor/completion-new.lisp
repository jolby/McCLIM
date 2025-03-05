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

;;; TODO POSSIBILITY-PRINTER and ALLOW-ANY-INPUT.
(defun complete-input (stream function &key partial-completers
                                            allow-any-input
                                            possibility-printer
                                            (help-displays-possibilities t))
  ;; Implementation is allowed to also support other interactive streams.
  (with-partial-completion-gestures (partial-completers :override t)
    (with-input-editing (stream)
      (let ((sp (stream-scan-pointer stream))
            (so-far (make-array 1 :element-type 'character
                                  :adjustable t :fill-pointer 0)))
        (handler-bind ((abort-gesture
                         (lambda (c)
                           (signal c)
                           (return-from complete-input (values nil nil nil)))))
          (loop
            (multiple-value-bind (gesture unavailable-reason)
                (read-gesture :stream stream)
              (declare (ignorable unavailable-reason))
              (multiple-value-bind (string successp object nmatches possibilities)
                  (cond
                    ((and help-displays-possibilities (help-gesture-p gesture))
                     (funcall function so-far :possibilities))
                    ((possibilities-gesture-p gesture)
                     (funcall function so-far :possibilities))
                    ((completion-gesture-p gesture)
                     (funcall function so-far :complete-maximal))
                    ((partial-completion-gesture-p gesture)
                     (funcall function so-far :complete-limited))
                    ((delimiter-gesture-p gesture)
                     (funcall function so-far :complete))
                    ((activation-gesture-p gesture)
                     (funcall function so-far :complete))
                    ((characterp gesture)
                     (vector-push-extend gesture so-far)
                     (values so-far nil nil 0 nil))
                    ((typep gesture 'accept-result)
                     (values so-far t gesture 1 nil))
                    (t
                     (values so-far nil nil 0 nil)))
                (when (and string (not (eql string so-far)))
                  (setf (fill-pointer so-far) 0)
                  (with-output-to-string (v so-far)
                    (princ string v))
                  (when (and (delimiter-gesture-p gesture) successp)
                    (stream-unread-gesture stream gesture))
                  (replace-input stream string :buffer-start sp)
                  (redraw-input-buffer stream sp))
                (when successp
                  (return-from complete-input
                    (values object successp string)))
                (when possibilities
                  (with-input-editor-typeout (stream :erase t)
                    (format stream "~d possibilities:~%~{ ~a~^~%~}"
                            nmatches possibilities)))))))))))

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
                  (setf diverge-ndx ndx))))))
     (lambda ()
       (case match-count
         (0 (values so-far nil nil 0 nil))
         (1 (values best-string t best-object match-count nil))
         (otherwise
          (values (subseq best-string 0 diverge-ndx) nil nil match-count nil)))))))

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
           (values (subseq string 0 (1+ ndx)) nil object nmatches nil)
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
                 (fmt (substitute del #\- "~{~a~^-~}"))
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
