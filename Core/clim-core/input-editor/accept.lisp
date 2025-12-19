;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2001 by Tim Moore (moore@bricoworks.com)
;;;  (c) copyright 2006-2008 by Troels Henriksen (athas@sigkill.dk)
;;;  (c) copyright 2022-2025 by Daniel Kochmański (daniel@turtleware.eu)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; 23.5 Context-dependent (Typed) Input -- implementation of ACCEPT
;;;

(in-package "CLIM-INTERNALS")

(defmacro with-accept-activators ((stream
                                   activators activatorsp additional-activators-p
                                   delimiters delimitersp additional-delimiters-p)
                                  &body body)
  (with-gensyms (gesture override-activators override-delimiters)
    (once-only (activators delimiters)
      `(progn
         (when (and ,activatorsp ,additional-activators-p)
           (error "Only one of :ACTIVATION-GESTURES or ~
                   :ADDITIONAL-ACTIVATION-GESTURES may be passed to ACCEPT."))
         (when (and delimitersp additional-delimiters-p)
           (error "Only one of :DELIMITER-GESTURES or ~
                   :ADDITIONAL-DELIMITER-GESTURES may be passed to ACCEPT."))
         (nest
          (multiple-value-bind (,activators ,override-activators)
              (if (or ,activatorsp ,additional-activators-p *activation-gestures*)
                  (values ,activators ,activatorsp)
                  *standard-activation-gestures*))
          (multiple-value-bind (,delimiters ,override-delimiters)
              (if (or ,delimitersp ,additional-delimiters-p *delimiter-gestures*)
                  (values ,delimiters ,delimitersp)
                  nil))
          (with-activation-gestures (,activators :override ,override-activators))
          (with-delimiter-gestures (,delimiters :override ,override-delimiters))
          (with-accelerator-gestures ((append *activation-gestures* *delimiter-gestures*)))
          (multiple-value-prog1 (progn ,@body)
            ;; Eat trailing activation and delimiter gestures.
            (unless *recursive-accept-p*
              (when-let ((,gesture (read-gesture :stream stream :peek-p t :timeout 0)))
                (when (or (activation-gesture-p ,gesture)
                          (delimiter-gesture-p ,gesture))
                  (stream-discard-gesture ,stream ,gesture))))))))))

;;; A convenience trampoline. This function is not specified.
(defun accept-present-default (ptype stream view
                               default default-supplied-p
                               present-p query-identifier)
  (funcall-presentation-generic-function
   accept-present-default ptype stream view
   default default-supplied-p present-p query-identifier))

(defvar *recursive-accept-p* nil)
(defvar *recursive-accept-1-p* nil)
(defvar *active-history-type* nil)

;;; The spec says "default-type most be a presentation type specifier", but the
;;; examples we have imply that default-type is optional, so we'll be liberal
;;; in what we accept.

(defun accept (type &rest rest-args &key
               (stream *standard-input*)
               (view nil viewp)
               (default nil defaultp)
               (default-type nil default-type-p)
               provide-default insert-default replace-input
               (history nil historyp)   ; true default supplied below
               active-p                 ; Don't think this will be used
               prompt prompt-mode display-default
               query-identifier
               (activation-gestures nil activatorsp)
               (additional-activation-gestures nil additional-activators-p)
               (delimiter-gestures nil delimitersp)
               (additional-delimiter-gestures nil additional-delimiters-p))
  (declare (ignore insert-default replace-input active-p prompt prompt-mode
                   display-default query-identifier))
  (handler-bind ((abort-gesture
                   (lambda (condition)
                     ;; to give outer handlers a chance to say "I know
                     ;; how to handle this"
                     (signal condition)
                     (abort condition))))
    (let* ((real-type (expand-presentation-type-abbreviation type))
           (real-default-type (cond (default-type-p
                                     (expand-presentation-type-abbreviation
                                      default-type))
                                    ((or defaultp provide-default)
                                     real-type)
                                    (t nil)))
           (real-history-type (cond ((null historyp) real-type)
                                    ((null history) nil)
                                    (t (expand-presentation-type-abbreviation
                                        history))))
           (*recursive-accept-p* *recursive-accept-1-p*)
           (*recursive-accept-1-p* t))
      (with-keywords-removed (rest-args (:stream))
        (when (or default-type-p defaultp)
          (setf rest-args
                (list* :default-type real-default-type rest-args)))
        (when historyp
          (setf rest-args (list* :history real-history-type rest-args)))
        (cond ((and viewp (symbolp view))
               (setf rest-args
                     (list* :view (funcall #'make-instance view) rest-args)))
              ((consp view)
               (setf rest-args
                     (list* :view (apply #'make-instance view) rest-args))))
        ;; Presentation type history interaction. According to the
        ;; spec, if provide-default is true, we take the default from
        ;; the presentation history. In addition, we'll implement the
        ;; Genera behavior of temporarily putting the default on the
        ;; history stack so the user can conveniently suck it in.
        (labels ((get-history ()
                   (when real-history-type
                     (funcall-presentation-generic-function
                      presentation-type-history-for-stream
                      real-history-type stream)))
                 (do-accept (args)
                   (with-accept-activators
                       (stream (or activation-gestures additional-activation-gestures)
                               activatorsp additional-activators-p
                               (or delimiter-gestures additional-delimiter-gestures)
                               delimitersp additional-delimiters-p)
                     (apply #'stream-accept stream real-type args))))
          (let* ((default-from-history (and (not defaultp) provide-default))
                 (history (get-history))
                 (results
                  (multiple-value-list
                   (if history
                       (unwind-protect
                            (let ((*active-history-type* real-history-type))
                              (cond (defaultp
                                     (with-object-on-history
                                         (history default real-default-type)
                                       (do-accept rest-args)))
                                    (default-from-history
                                     (multiple-value-bind
                                           (history-default history-type)
                                         (presentation-history-top history
                                                                   real-default-type)
                                       (do-accept (if history-type
                                                      (list* :default history-default
                                                             :default-type history-type
                                                             rest-args)
                                                      rest-args))))
                                    (t (do-accept rest-args))))
                         (unless *recursive-accept-p*
                           ;; (get-history) can return NIL if, for
                           ;; example, the frame layout changes.
                           (when-let ((history (get-history)))
                             (presentation-history-reset-pointer history))))
                       (do-accept rest-args)))))
            (when-let ((results-history (get-history)))
              (presentation-history-add results-history
                                        (car results)
                                        real-type))
            (values-list results)))))))

(defun accept-1 (stream type &rest args
                 &key (view (stream-default-view stream))
                      (default nil defaultp) (default-type type) display-default
                      provide-default insert-default (replace-input t)
                      history active-p prompt prompt-mode query-identifier
                      activation-gestures additional-activation-gestures
                      delimiter-gestures additional-delimiter-gestures)
  (declare (ignore args provide-default history active-p
                   prompt prompt-mode
                   display-default query-identifier
                   activation-gestures additional-activation-gestures
                   delimiter-gestures additional-delimiter-gestures))
  (let ((accepted-object nil)
        (accepted-type 'null)
        (initial-contents (cond
                            ((null insert-default)
                             "")
                            ((and default-type
                                  (presentation-subtypep default-type type)
                                  (presentation-typep default default-type))
                             (list default default-type))
                            ((if (null default)
                                 ""
                                 (present-to-string default))))))
    (nest
     (with-input-editing (stream :initial-contents initial-contents))
     (flet ((invoke-accept (stream)
              (multiple-value-bind (object object-type)
                  (if defaultp
                      (funcall-presentation-generic-function accept type stream view
                                                             :default default
                                                             :default-type default-type)
                      (funcall-presentation-generic-function accept type stream view))
                (setf accepted-object object
                      accepted-type (or object-type type))))
            ;; This handler can be invoked only after the activation gesture
            ;; was pressed, so we should escape the input editing context.
            ;; Otherwise the rescan loop would handle the condition.
            (empty-input-handler (c)
              (let ((string (not-required-type-string c)))
                (when (and (typep string 'sequence) (emptyp string))
                  (unless defaultp
                    (simple-parse-error "Empty input for type ~S with no supplied default." type))
                  (setf accepted-object default accepted-type default-type)
                  (presentation-replace-input*
                   stream default default-type view :rescan nil)
                  (return-from accept-1
                    (values accepted-object accepted-type)))))
            ;; We can reach EOF only when the stream has been
            ;; activated. Immediate rescan resets the activator.
            (end-of-file-handler (c)
              (declare (ignore c))
              (immediate-rescan stream))))
     (with-input-context (type)
         (object object-type event options)
         (handler-bind ((input-not-of-required-type #'empty-input-handler)
                        (end-of-file #'end-of-file-handler))
           (invoke-accept stream)
           ;; Below is not strictly necessary but it it groups parsed input into
           ;; a single ACCEPT-RESULT, so during rescan we have less parsing.
           ;; -- jd 2025-10-12
           (when (and replace-input (input-editing-stream-p stream))
             (presentation-replace-input
              stream accepted-object accepted-type view :rescan nil))
           (values accepted-object accepted-type))
       ;; A presentation was clicked on, or something.
       (t
        (setf accepted-object object
              accepted-type (or object-type type))
        (unless *recursive-accept-p*
          (setf (stream-activator stream) event))
        (if (getf options :echo t)
            (when (and replace-input
                       (not (stream-rescanning-p stream)))
              ;; Remove all items in the current chunk before inserting the new
              ;; result to avoid misleading text in the buffer.
              (presentation-replace-input*
               stream object object-type view :rescan nil))
            (setf accepted-type
                  (make-presentation-type-specifier accepted-type :echo nil)))
        (return-from accept-1
          (values accepted-object accepted-type)))))
    (values accepted-object accepted-type)))

;;; XXX This needs work! It needs to do everything that accept does for
;;; expanding ptypes and setting up recursive call processing
(defun accept-from-string (type string
                           &rest args
                           &key view
                                (default nil defaultp)
                                (default-type nil default-type-p)
                                activation-gestures
                                additional-activation-gestures
                                delimiter-gestures
                                additional-delimiter-gestures
                                (start 0)
                                (end (length string)))
  (declare (ignore view
                   activation-gestures additional-activation-gestures
                   delimiter-gestures additional-delimiter-gestures))
  (when (and defaultp (not default-type-p))
    (error ":DEFAULT specified without :DEFAULT-TYPE."))
  (when (zerop (- end start))
    (if defaultp
        (return-from accept-from-string
          (values default default-type 0))
        (simple-parse-error "Empty string.")))
  (let ((stream (make-instance 'string-input-stream
                               :string string :start start :end end)))
    (multiple-value-bind (val ptype)
        (with-keywords-removed (args (:start :end))
          (apply #'stream-accept stream type :history nil :view +textual-view+ args))
      (values val ptype (+ (stream-scan-pointer stream) start)))))

(defun accept-using-read
    (stream ptype &key ((:read-eval *read-eval*) nil) &allow-other-keys)
  (let ((token (read-token stream)))
    (if (string= "" token)
        (input-not-of-required-type token ptype)
        (multiple-value-bind (result position)
            (handler-case (read-from-string token)
              (error (c)
                (input-parsing-error token ptype c)))
          (cond
            ((not (presentation-typep result ptype))
             (input-not-of-required-type result ptype))
            ((< position (length token))
             (input-contains-junk token position))
            (t
             (values result ptype)))))))

(defun accept-using-completion (type stream func
                                &rest complete-with-input-key-args)
  "A wrapper around complete-with-input that returns the presentation type with
  the completed object."
  (multiple-value-bind (object success input)
      (apply #'complete-input stream func complete-with-input-key-args)
    (if success
        (values object type)
        (simple-parse-error "Error parsing ~S for presentation type ~S"
                            input
                            type))))

(defmethod stream-accept ((stream string-stream) type
                          &key (view (stream-default-view stream))
                               (default nil defaultp)
                               (default-type nil default-type-p)
                               (activation-gestures nil activationsp)
                               (additional-activation-gestures
                                nil additional-activations-p)
                               (delimiter-gestures nil delimitersp)
                               (additional-delimiter-gestures
                                nil additional-delimiters-p)
                          &allow-other-keys)
  (with-activation-gestures ((if additional-activations-p
                                 additional-activation-gestures
                                 activation-gestures)
                             :override activationsp)
    (with-delimiter-gestures ((if additional-delimiters-p
                                  additional-delimiter-gestures
                                  delimiter-gestures)
                              :override delimitersp)
      (multiple-value-bind (object object-type)
          (apply-presentation-generic-function
           accept
           type stream view
           `(,@(and defaultp `(:default ,default))
             ,@(and default-type-p `(:default-type ,default-type))))
        (values object (or object-type type))))))

(defmethod stream-accept ((stream standard-extended-input-stream) type
                          &rest args
                          &key (view (stream-default-view stream))
                          &allow-other-keys)
  (apply #'prompt-for-accept stream type view args)
  (apply #'accept-1 stream type args))

(defmethod stream-accept ((stream string-input-stream) type &rest args)
  (apply #'accept-1 stream type args))

;;; KLUDGE: ACCEPT-1 is called WITH-EDITING-INPUT while the input
;;; editing depends on presentations. Function is defined in the file
;;; input-editing.lisp.

(defmethod prompt-for-accept ((stream t)
                              type view
                              &rest accept-args
                              &key &allow-other-keys)
  (declare (ignore view))
  (apply #'prompt-for-accept-1 stream type accept-args))

(defun prompt-for-accept-1 (stream type
                            &key
                              (default nil defaultp)
                              (default-type type)
                              (insert-default nil)
                              (prompt t)
                              (prompt-mode :normal)
                              (display-default prompt)
                            &allow-other-keys)
  (flet ((display-using-mode (stream prompt default)
           (ecase prompt-mode
             (:normal
              (if *recursive-accept-p*
                  (input-editor-format stream "(~A~@[[~A]~]) " prompt default)
                  (input-editor-format stream "~A~@[[~A]~]: " prompt default)))
             (:raw
              (input-editor-format stream "~A" prompt)))))
    (let ((prompt-string (if (eq prompt t)
                             (format nil "~:[Enter ~;~]~A"
                                     *recursive-accept-p*
                                     (describe-presentation-type type nil nil))
                             prompt))
          ;; Don't display the default in the prompt if it is to be
          ;; inserted into the input stream.
          (default-string (and defaultp
                               (not insert-default)
                               display-default
                               (present-to-string default default-type))))
      (cond ((null prompt)
             nil)
            (t
             (display-using-mode stream prompt-string default-string))))))

(defmethod prompt-for-accept ((stream string-stream) type view
                              &rest other-args
                              &key &allow-other-keys)
  (declare (ignore type view other-args))
  nil)

;;; When no accept method has been defined for a type, allow some kind of
;;; input.  The accept can be satisfied with pointer input, of course, and this
;;; allows the clever user a way to input the type at the keyboard, using #. or
;;; some other printed representation.
;;;
;;; XXX Once we "go live" we probably want to disable this, probably with a
;;; beep and warning that input must be clicked on.

(define-default-presentation-method accept
    (type stream view &rest args)
  (declare (ignore view))
  (apply #'accept-using-read stream type :read-eval t args))
