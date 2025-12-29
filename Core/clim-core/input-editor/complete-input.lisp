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
;;; *DELIMITER-GESTURES*     -- :COMPLETE and finish context (when allowed)
;;; *ACTIVATION-GESTURES*    -- :COMPLETE and finish editing (when allowed)
;;; *ABORT-GESTURES*         -- abort the completion context
;;;
;;; The biggest nuisance is the handling ambiguity between delimiter and partial
;;; completer gestures. Consider that we have commands "Zig" and "Zig Zag" where
;;; the space is both a partial completer and a delimiter. What happens when we
;;; press space after "Zi"? We complete to "Zig" and since it is an exact match
;;; we finish the completion.

;;; TODO Printing completions in a menu depends on a dynamically bound variable.
;;; The right thing to do is to bind the right click as possibilities gesture.
;;; For now we just supplement NIL so that there are no runtime errors.
(defvar *completion-possibilities-continuation* nil)

(define-presentation-type possibility ()
  :inherit-from t)

(define-presentation-method presentation-typep (object (type possibility))
  (declare (ignore object))
  t)

(defun possibility-printer (possibility ptype stream)
  (with-output-as-presentation (stream possibility ptype)
    (format stream "~a" (first possibility))))

(defun print-possibilities (function so-far action stream possibility-printer)
  (with-input-editor-typeout (stream :erase t)
    (multiple-value-bind (string successp object nmatches possibilities)
        (funcall function so-far action)
      (declare (ignore string successp object))
      (if (or (null nmatches) (zerop nmatches))
          (with-text-face (stream :italic)
            (format stream "No matching possibilities..."))
          ;; Similar to format-textual-list, but this one wraps text.
          (formatting-item-list (stream :row-wise t :x-spacing 0)
            (loop for possibility in possibilities
                  for ptype = `((possibility) :description ,(first possibility))
                  do (formatting-cell (stream)
                       (with-text-face (stream :bold)
                         (funcall possibility-printer possibility ptype stream))
                       (case (decf nmatches)
                         (0 (princ "." stream))
                         (1 (princ " and " stream))
                         (otherwise (princ ", " stream))))))))))

(defgeneric complete-input (stream function &key partial-completers
                                                 allow-any-input
                                                 possibility-printer
                                                 help-displays-possibilities))

(defmethod complete-input (stream function &rest args)
  (with-input-editing (stream)
    (apply #'complete-input stream function args)))

(defmethod complete-input ((stream string-input-stream) function &rest args)
  (declare (ignore args))
  (multiple-value-bind (string successp object)
      (funcall function (stream-input-buffer stream) :complete)
    (values object successp string)))

(defmethod complete-input :around ((stream input-editing-stream) function
                                   &key partial-completers
                                     allow-any-input
                                     (possibility-printer #'possibility-printer)
                                     (help-displays-possibilities t))
  (declare (ignore allow-any-input possibility-printer help-displays-possibilities))
  (unwind-protect
       (with-input-context ('possibility)
           (possibility)
           (with-partial-completion-gestures (partial-completers :override t)
             (with-accelerator-gestures ((append *help-gestures*
                                                 *possibilities-gestures*
                                                 *completion-gestures*
                                                 *partial-completion-gestures*
                                                 *delimiter-gestures*
                                                 *standard-activation-gestures*)
                                         :override t)
               (call-next-method)))
         (t
          (destructuring-bind (string . object) possibility
            (replace-input stream string)
            (when-let ((ch (character-from-gesture-spec *delimiter-gestures*)))
              (let ((sp (stream-scan-pointer stream)))
                (replace-input stream (string ch) :buffer-start sp)
                (setf (stream-scan-pointer stream) sp)))
            (return-from complete-input (values object t string)))))
    (erase-typeout stream)))

(defmethod complete-input ((stream input-editing-stream) function
                           &key partial-completers
                             allow-any-input
                             (possibility-printer #'possibility-printer)
                             (help-displays-possibilities t))
  (declare (ignore partial-completers))
  (symbol-macrolet ((possibilities-displayed-p
                      (ref-property stream :show-possibilities)))
    (let ((activated nil)
          (so-far (create-string "" 0 0)))
      (loop
        (block process-gesture
          (labels ((toggle-possibilities ()
                     (unless (notf (ref-property stream :show-possibilities))
                       (erase-typeout stream)))
                   (update-possibilities ()
                     (if possibilities-displayed-p
                         (print-possibilities function so-far :possibilities
                                              stream possibility-printer)
                         (redraw-input-buffer stream)))
                   (replace-input-string (string)
                     (adjust-array so-far (length string) :fill-pointer t)
                     (replace so-far string)
                     (replace-input stream string))
                   (update-input-string (action)
                     (multiple-value-bind (string successp object nmatches)
                         (funcall function so-far action)
                       (if (string= string so-far)
                           (when (and nmatches (> nmatches 1))
                             (unless possibilities-displayed-p
                               (toggle-possibilities)))
                           (replace-input-string string))
                       (values string successp object)))
                   (finish-input-string (object success string)
                     (setf activated (list object success string)))
                   (accept-any-input (action)
                     (multiple-value-bind (string successp object)
                         (funcall function so-far action)
                       (if (string= string so-far)
                           (finish-input-string object successp so-far)
                           (finish-input-string nil t so-far))))
                   (accept-try-input (action)
                     (multiple-value-bind (string successp object)
                         (update-input-string action)
                       (if successp
                           (finish-input-string object successp string)
                           (simple-parse-error "Completion for ~s failed." so-far))))
                   (accept-input-string (action)
                     (if allow-any-input
                         (accept-any-input action)
                         (accept-try-input action)))
                   (handle-accelerator (c)
                     ;; When we transfer control, the gesture is not processed
                     ;; by the editing stream and is not inserted in a buffer.
                     (let ((gesture (accelerator-gesture-event c)))
                       (cond
                         ((possibilities-gesture-p gesture)
                          (toggle-possibilities)
                          (return-from process-gesture))
                         ((help-gesture-p gesture)
                          (when help-displays-possibilities
                            (toggle-possibilities))
                          (return-from process-gesture))
                         ((completion-gesture-p gesture)
                          (update-input-string :complete-maximal)
                          (immediate-rescan stream))
                         ((partial-completion-gesture-p gesture)
                          (multiple-value-bind (string successp object)
                              (update-input-string :complete-limited)
                            ;; This means in particular that if one command
                            ;; is a left prefix of another one followed by a
                            ;; delimiter/partial-completer, then the longer
                            ;; command can't be typed from keyboard.
                            (when (and successp (delimiter-gesture-p gesture))
                              (setf activated (list object successp string)))))
                         ((activation-gesture-p gesture)
                          (when (= (stream-scan-pointer stream)
                                   (stream-fill-pointer stream))
                            (accept-input-string :complete)))
                         ((delimiter-gesture-p gesture)
                          (unless (stream-rescanning-p stream)
                            (accept-input-string :complete))))))
                   (handle-abort (c)
                     (signal c)
                     (return-from complete-input (values nil nil nil)))
                   ;; We conditionally interrupt a rescan if the accelerator
                   ;; yielded successful completion.
                   (handle-rescan (c)
                     (when activated
                       (return-from complete-input
                         (apply #'values activated)))
                     (signal c)))
            (handler-bind* ((rescan-condition #'handle-rescan)
                            (accelerator-gesture #'handle-accelerator)
                            (abort-gesture #'handle-abort))
              (update-possibilities)
              (let ((gesture (read-gesture :stream stream)))
                (when activated
                  (stream-unread-gesture stream gesture)
                  (return-from complete-input
                    (apply #'values activated)))
                (when (characterp gesture)
                  (vector-push-extend gesture so-far))))))))))

;;; Here we can decide whether we the character case matters.
(defparameter *match-test* #'char-equal)

(defun match-always (user-input possibility)
  (declare (ignore user-input possibility))
  t)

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

(defun match-always-compound (user-input possibility)
  (match-compound user-input possibility #'match-always))

(defun match-prefix-compound (user-input possibility)
  (match-compound user-input possibility #'match-prefix))

;;; This one works great!
(defun match-fuzzy-compound (user-input possibility)
  (match-compound user-input possibility #'match-fuzzy))

(defun match-apropos-compound (user-input possibility)
  (match-compound user-input possibility #'match-apropos))

(defparameter *complete-input-match* #'match-prefix)
(defparameter *complete-input-match-compound* #'match-prefix-compound)

;;; A word of explanation what :ALWAYS matcher is good for. It accepts any
;;; possibility suggested by the generator, even these that have nothing in
;;; common with the user input -- these matchers are used for corrections.
(defun set-complete-input-matcher (match &optional match-compound)
  (multiple-value-setq (*complete-input-match* *complete-input-match-compound*)
    (case match
      (:always  (values #'match-always  #'match-always-compound))
      (:prefix  (values #'match-prefix  #'match-prefix-compound))
      (:fuzzy   (values #'match-fuzzy   #'match-fuzzy-compound))
      (:apropos (values #'match-apropos #'match-apropos-compound))
      (otherwise
       (values match (or match-compound
                         (lambda (user-input possibility)
                           (match-compound user-input possibility match))))))))
;;; (set-complete-input-matcher #'match-fuzzy #'match-fuzzy-compound)

(defmacro with-complete-input-matcher ((match &optional match-compound) &body body)
  `(let ((*complete-input-match* *complete-input-match*)
         (*complete-input-match-compound* *complete-input-match-compound*))
     (set-complete-input-matcher ,match ,match-compound)
     ,@body))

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
              (values (subseq best-string 0 diverge-ndx) nil nil match-count nil))))))))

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
           (values (subseq string 0 ndx) nil nil nmatches nil)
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
        ;; Complete as much as possible.
        (:complete
         (process-completer #'make-longest-completer *complete-input-match*))
        ;; Complete the current "chunk".
        (:complete-limited
         (process-completer #'make-partial-completer *complete-input-match*))
        ;; Complete all "chunks" individually (compound match).
        (:complete-maximal
         ;; We can simply stick here #'match-fuzzy-compound and it just works!
         (process-completer #'make-maximal-completer *complete-input-match-compound*))
        ;; Possibility operations.
        (:possibilities
         (process-completer #'make-consing-completer *complete-input-match*))
        ;; Undocumented
        (:compound-possibilities
         (process-completer #'make-consing-completer *complete-input-match-compound*))
        (:possibilities-quick-length
         (process-completer #'make-counter-completer *complete-input-match*))
        (:compound-possibilities-quick-length
         (process-completer #'make-counter-completer *complete-input-match-compound*))
        ;; Syntactic sugar - redundant due to WITH-COMPLETE-INPUT-MATCHER.
        (:apropos-possibilities
         (process-completer #'make-consing-completer #'match-apropos))
        (:fuzzy-possibilities
         (process-completer #'make-consing-completer #'match-fuzzy))))))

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
                         (flet ((suggest (completion &optional (object completion))
                                  (funcall ,suggester completion object)))
                           ,@body)))
                  (complete-from-generator so-far #'generator
                                           *partial-completion-gestures* :action action))))
         (complete-input ,stream (function ,completer) ,@args)))))
