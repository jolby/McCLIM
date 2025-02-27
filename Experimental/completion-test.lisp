(in-package "CLIM-USER")

(define-application-frame completion-test ()
  ()
  (:panes
   (app :application :display-time nil :scroll-bars :vertical
        :end-of-page-action :allow)
   (txt :text-field :value-changed-callback
        (lambda (gadget value)
          (let ((frame (pane-frame gadget)))
            (when (eq (frame-state frame) :enabled)
              (execute-frame-command frame `(com-complete ,value)))))
                    :max-height '(1 :line)
                    :text-style (make-text-style :fix nil :huge))))

(define-completion-test-command com-complete ((txt 'string))
  (with-output-buffered (*standard-output*)
    (window-clear *standard-output*)
    (with-application-frame (frame)
      (formatting-table (t)
        (loop for action in '(:complete :complete-limited :complete-maximal) do
          (multiple-value-bind (string successp object nmatches possibilities)
              (example-completer txt action)
            (declare (ignore object successp possibilities))
            (formatting-row (t)
              (formatting-cell (t :min-width 300)
                (format t "~s" action))
              (formatting-cell (t :min-width 300)
                (format t "~s" string))
              (formatting-cell (t :min-width 300)
                (format t "~a matches" nmatches))))))
      (terpri)
      (terpri)
      (formatting-table (t)
        (formatting-row (t)
          (formatting-cell (t :min-width 400)
            (with-text-face (t :bold)
              (format t "Possibilities")))
          (formatting-cell (t :min-width 400)
            (with-text-face (t :bold)
              (format t "Apropos")))
          (formatting-cell (t :min-width 400)
            (with-text-face (t :bold)
              (format t "Compound")))
          (formatting-cell (t :min-width 400)
            (with-text-face (t :bold)
              (format t "Fuzzy"))))
        (formatting-row (t)
          (loop for action in '(:possibilities
                                :apropos-possibilities
                                :compound-possibilities
                                :fuzzy-possibilities)
                do (formatting-cell (t)
                     (multiple-value-bind (string successp object nmatches possibilities)
                         (example-completer txt action)
                       (format t "~{~a~^~%~}" (mapcar #'first possibilities)))))))
      (terpri))))

;;; The example completer is used for testing and as an example.
;;; Hint: this is where you plug in your LLM or other generator.
;;;
;;; This one has hardcoded possibilities:
;;;
;;;   Alpha
;;;   Brown
;;;   Brown-Fox
;;;   Crazy-Winner
;;;   Crazy-Weiner
;;;   Crazy-Weird-Overlord
;;;   Crave-Winter
;;;   Crave-Winter-Overload
;;;   Crave-Autumn
;;;   Lorem Ipsum Dolores
;;;   Lorem Ipsum Westworld
;;;   Lorem Ipsum-Pipsum
;;;
;;; And one generative completion:
;;;
;;;   'XXX*' -> '>>> * <<<'
;;;
(defparameter *example-completer-possibilities*
  '("Alpha"
    "Single-Choice-For-Partial-Completers"
    "Brown" "Brown-Fox"
    "Crazy-Winner" "Crazy-Weiner" "Crazy-Weird-Overlord"
    "Crave-Winter" "Crave-Autumn" "Crave-Winter-Overload"
    "Lorem Ipsum Dolores" "Lorem Ipsum Westworld" "Lorem Ipsum-Pipsum"
    "XXX"))

(defparameter *example-partial-delimiters* '(#\- #\space))

;;;
;;; The completer specification differs between Dynamic Windows and CLIM II. The
;;; former though provides clearer description of completers.
;;;
;;; CLIM II actions (:COMPLETE :COMPLETE-LIMITED :COMPLETE-MAXIMAL :POSSIBILITIES)
;;; and return values (VALUES STRING SUCCESSP OBJECT NMATCHES POSSIBILITIES).
;;;
;;; Dynamic Windows has the same actions as CLIM II and additionally
;;; (:POSSIBILITIES-QUICK-LENGTH :APROPOS-POSSIBILITIES
;;; :APROPOS-POSSIBILITIES-QUICK-LENGTH). Return values are different depending
;;; on the action:
;;;
;;;   completions   (VALUES STRING SUCCESSP OBJECT MISMATCH-NDX NUMBER-OF-COMPLETIONS)
;;;   possibilities (VALUES LIST-OF-POSSIBILITIES LIST-OF-EXTRACTED-TOKENS)
;;;   quick-length  (VALUES NUMBER-OF-MATCHES-OR-NIL) ; nil when not supported
;;;
;;; When the completion function does not support the quick-length operation it
;;; returns NIL, then (LENGTH possibilities) on a slow function should be used.
;;;
;;; In our case we implement all actions from CLIM II and Dynamic Windows.
;;; Returned values are as for CLIM II with irrelevant fields set to NIL.
;;;
;;; ?? Additionally the sixth value may contain extracted tokens in the case of
;;; ?? possibilities action or the index of the first mismatch for completion.
;;;
;;; The index of the first mistmatch is relevant for :COMPLETE-MAXIMAL, because
;;; we want to position the cursor at the first divergence point, even if there
;;; are completions later in the string.
;;;
;;; TODO add example completer for generators
;;; TODO after reimplementing completions write the documentation

(defun example-completer (so-far action)
  (example-completer/fun so-far action))

(defun example-completer/seq (so-far action)
  (complete-from-possibilities so-far *example-completer-possibilities*
                               *example-partial-delimiters*
                               :action action
                               :name-key #'identity
                               :value-key #'identity))

(defun example-completer/fun (so-far action)
  (complete-from-generator so-far
                           (lambda (so-far cont)
                             (declare (ignore so-far))
                             (do-symbols (s "CL")
                               (funcall cont (string s) s))
                             #+ (or)
                             (dolist (p *example-completer-possibilities*)
                               (funcall cont p p)))
                           *example-partial-delimiters*
                           :action action))
;;; (VALUES string success? object nmatches possibilities)

(find-application-frame 'completion-test)
