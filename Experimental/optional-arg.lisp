(in-package "CLIMI")

(define-presentation-type optional-argument (argument-type)
  :inherit-from t)

(define-presentation-method presentation-typep (object (type optional-argument))
  (or (eql object *unsupplied-argument-marker*)
      (funcall-presentation-generic-function
       presentation-typep object argument-type)))

(define-presentation-method presentation-subtypep
    ((type optional-argument) sup)
  (and (call-next-method)
       (with-presentation-type-decoded (n1 psub) type
         (declare (ignore n1))
         (with-presentation-type-decoded (n2 psup) sup
           (declare (ignore n2))
           (funcall-presentation-generic-function
            presentation-subtypep (car psub) (car psup))))))

(define-presentation-method describe-presentation-type
    ((type optional-argument) stream plural-count)
  (funcall-presentation-generic-function
   describe-presentation-type argument-type stream plural-count)
  (format stream " (optional)"))

(define-presentation-method present
    (object (type optional-argument) stream view
     &rest args &key acceptably for-context-type)
  (declare (ignore acceptably for-context-type))
  (apply-presentation-generic-function
   present object argument-type stream view args))

(define-presentation-method accept
    ((type optional-argument) stream view &rest args &key default default-type)
  (declare (ignore default default-type))
  (apply-presentation-generic-function
   accept argument-type stream view args))
