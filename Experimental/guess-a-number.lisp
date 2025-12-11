(in-package "CLIM-USER")

(defun guess-a-number (stream)
  (let* ((limit 16)
         (number (random limit)))
    (accepting-values (stream :label (format nil "Guess a number [~a]" number)
                              :align-prompts nil
                              :own-window t
                              :resynchronize-every-pass t)
      (loop with low = 0
            with lim = limit
            with nomore = nil
            ;; hm
            for ask = (floor (+ low lim) 2)
            for que = (format nil "Is the number lower than ~a" ask)
            for qid = (list ask) then (list* ask qid)
            do (multiple-value-bind (res ptype)
                   (accept 'boolean :prompt que :stream stream
                                    :query-identifier qid)
                 (fresh-line stream)
                 (when (null ptype)
                   (setf nomore t)
                   (loop-finish))
                 (if res
                     (setf lim ask)
                     (setf low ask)))
            until (or (= low (floor (+ low lim) 2)) (= low lim))
            finally (cond
                      (nomore)
                      ((/= low number)
                       (format stream "Baka! ~a" (list low lim ask)))
                      (t
                       (format stream "Splendid! ~a" low)))))))
(guess-a-number t)

