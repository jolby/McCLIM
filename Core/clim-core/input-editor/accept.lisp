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

;;; ACCEPT-1 is specified to do so many things... We provide functions that
;;; implement separately various aspects:
;;;
;;; ACCEPT-2 estabilishes accelerators (activations and delimiters)
;;; ACCEPT-1 creates input editing context and handles empty input

(defun stream-read-accept-result (stream type)
  (let ((gesture (stream-read-gesture stream :peek-p t :timeout 0)))
    (if (and (typep gesture 'accept-result)
             (presentation-subtypep (accept-result-type gesture) type))
        ;; The accept result that we can use.
        (prog1 gesture
          (stream-read-gesture stream))
        ;; A stream, when STREAM-READ-GESTURE is called, is expected to unparse
        ;; the ACCEPT-RESULT. This way we can reuse results if a nested ACCEPT
        ;; is called without intervening STREAM-READ-GESTURE calls.
        nil)))

(defun stream-unparse-accept-result (stream gesture)
  (check-type gesture accept-result)
  (stream-unread-gesture stream gesture)
  (stream-discard-gesture stream gesture)
  (replace-input stream (accept-result-token gesture)
                 :rescan t :buffer-start (stream-scan-pointer stream))
  (redraw-input-buffer stream))

(defun stream-ensure-accept-result (stream type
                                    &key (view (stream-default-view stream))
                                         (default nil defaultp)
                                         (default-type type)
                                    &allow-other-keys)
  (flet ((call-accept ()
           (if defaultp
               (funcall-presentation-generic-function accept type stream view
                                                      :default default
                                                      :default-type default-type)
               (funcall-presentation-generic-function accept type stream view))))
    (if-let ((result (stream-read-accept-result stream type)))
      (let ((gesture (stream-read-gesture stream :timeout 0 :peek-p t)))
        (if (or (null gesture)
                (delimiter-gesture-p gesture)
                (activation-gesture-p gesture))
            (let ((object (accept-result-object result))
                  (type (accept-result-type result)))
              (values object type result))
            (progn
              (stream-unparse-accept-result stream result)
              (call-accept))))
      (call-accept))))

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

(defun accept-1 (stream type &rest args
                 &key (view (stream-default-view stream))
                      (default nil defaultp)
                      (default-type type)
                      provide-default
                      insert-default
                      (replace-input t)
                      history
                      active-p
                      prompt
                      prompt-mode
                      display-default
                      query-identifier
                      (activation-gestures nil activatorsp)
                      (additional-activation-gestures nil additional-activators-p)
                      (delimiter-gestures nil delimitersp)
                      (additional-delimiter-gestures nil additional-delimiters-p))
  (declare (ignore provide-default history active-p
                   prompt prompt-mode
                   display-default query-identifier))
  (let ((accepted-object nil)
        (accepted-type 'null)
        (initial-contents (if insert-default (list default default-type) "")))
    (nest
     (with-accept-activators (stream
                              (or activation-gestures additional-activation-gestures)
                              activatorsp additional-activators-p
                              (or delimiter-gestures additional-delimiter-gestures)
                              delimitersp additional-delimiters-p))
     (with-input-editing (stream :initial-contents initial-contents))
     (flet ((invoke-accept (stream)
              (multiple-value-bind (object object-type result)
                  (apply #'stream-ensure-accept-result stream type args)
                (setf accepted-object object
                      accepted-type (or object-type type))
                (unless (accept-result-p result)
                  (presentation-replace-input stream accepted-object accepted-type view :rescan nil))))
            ;; This handler can be invoked only after the activation gesture
            ;; was pressed, so we should escape the input editing context.
            ;; Otherwise the rescan loop would handle the condition.
            (empty-input-handler (c)
              (let ((string (not-required-type-string c)))
                (when (and (typep string 'sequence) (emptyp string))
                  (unless defaultp
                    (simple-parse-error "Empty input for type ~S with no supplied default." type))
                  (setf accepted-object default accepted-type default-type)
                  (presentation-replace-input stream default default-type view :rescan nil)
                  (return-from accept-1
                    (values accepted-object accepted-type)))))))
     (with-input-context (type)
         (object object-type event options)
         (handler-bind ((input-not-of-required-type #'empty-input-handler))
           (invoke-accept stream)
           (values accepted-object accepted-type))
       ;; A presentation was clicked on, or something.
       (t
        (setf accepted-object object
              accepted-type (or object-type type))
        (when (and replace-input
                   (getf options :echo t)
                   (not (stream-rescanning-p stream)))
          ;; Remove all items in the current chunk before creating the accept
          ;; result to not capture unmatching values in ACCEPT-RESULT-ITEMS.
          (replace-input stream "" :rescan nil)
          (presentation-replace-input stream object object-type view :rescan nil))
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
  (let ((stream (make-instance 'string-input-editing-stream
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

(defmethod stream-accept ((stream standard-input-editing-mixin) type
                          &rest args
                          &key (view (stream-default-view stream))
                          &allow-other-keys)
  (apply #'prompt-for-accept stream type view args)
  (apply #'accept-1 stream type args))

(defmethod stream-accept ((stream string-input-editing-stream) type &rest args)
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
