;;; -*- Mode: Lisp; Package: User -*-

(in-package :common-lisp-user)

;;; Needed to keep SBCL from issuing warnings about &optional and &key in the
;;; same lambda list.

(ignore-errors
 (setf sb-ext:*muffled-warnings*
       `(or ,sb-ext:*muffled-warnings*
            sb-kernel::&optional-and-&key-in-lambda-list)))
