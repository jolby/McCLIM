;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2002 by Gilbert Baumann
;;;  (c) copyright 2018-2020 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;  (c) copyright 2017-2026 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Launcher application for various demos and graphical tests.
;;;

(in-package "CLIM-DEMO")

(defun make-demo-button (title demo-frame-class)
  (make-pane 'push-button
             :label title
             :activate-callback
             (let ((frame nil))
               (lambda (gadget)
                 (let ((calling-frame (gadget-client gadget)))
                   (cond ((null frame) ; I broke this logic, sorry.. -Hefner
                          (setq frame
                                (run-frame-top-level
                                 (make-application-frame
                                  demo-frame-class
                                  :calling-frame calling-frame))))
                         (t
                          #+nil
                          (destroy-frame frame))))))))

(defun run-demo (name &key background)
  "Coerces `name' into symbol in package `clim-demo' and runs application
denoted by this symbol."
  (let ((frame (make-application-frame
                (find-symbol (string-upcase (string name))
                             (find-package "CLIM-DEMO")))))
    (if background
        (clim-sys:make-process
         (lambda () (run-frame-top-level frame))
         :initial-bindings `((*default-server-path* . ',*default-server-path*)))
        (run-frame-top-level frame))
    frame))

(defgeneric display (frame pane)
  (:documentation "Generic method meant to be specialized at least on
the first argument to avoid creating too many functions with similar
name."))

(define-application-frame demodemo ()
  ()
  (:menu-bar nil)
  (:layouts
   (default
    (vertically (:equalize-width t)
      (labelling (:label "McCLIM Examples"
                  :text-style (make-text-style :sans-serif :roman :huge)
                  :align-x :center))
      (horizontally ()
        (labelling (:label "Demos")
          (vertically (:equalize-width t)
            (make-demo-button "CLIM-Fig"  'clim-demo.clim-fig:clim-fig)
            (make-demo-button "Calculator"  'clim-demo.calculator:calculator-app)
            (make-demo-button "Method Browser" 'method-browser)
            (make-demo-button "Address Book"  'clim-demo.address-book:address-book)
            (make-demo-button "Modifier"  'clim-demo.modifier-demo:modifier-demo)
            (make-demo-button "Puzzle"  'puzzle)
            (make-demo-button "Colorslider" 'clim-demo.colorslider:colorslider)
            (make-demo-button "Logic Cube" 'logic-cube)
            (make-demo-button "Checkers" 'clim-demo.checkers:clim-checkers)
            (make-demo-button "Draggable Graph" 'draggable-graph-demo)
            (make-pane 'push-button :label "Font Selector"
                                    :activate-callback
                                    (lambda (gadget)
                                      (let ((frame (gadget-client gadget)))
                                        (format *trace-output* "~&You chose: ~A~%"
                                                (select-font :calling-frame frame)))))
            (make-demo-button "Tab Layout" 'clim-demo.tabdemo:tabdemo)
            (make-demo-button "German Towns" 'clim-demo.town-example:town-example)
            (make-demo-button "Data Graph Toy" 'graph-toy)
            (make-demo-button "Traffic lights" 'traffic-lights)
            (make-demo-button "Image Transform" 'clim-demo.image-transform-demo:image-transform-demo)
            (make-demo-button "File manager" 'clim-demo.file-manager:file-manager)
            (make-demo-button "Stopwatch" 'clim-demo.stopwatch:stopwatch)
            (make-demo-button "Sheet geometry" 'clim-demo.sheet-geometry:frame)
            +fill+))
        (labelling (:label "Sheets and input")
          (vertically (:equalize-width t)
            (make-demo-button "Stream test" 'stream-test)
            (make-demo-button "Summation" 'summation)
            (make-demo-button "Label Test" 'label-test)
            (make-demo-button "Table Test" 'table-test)
            (make-demo-button "Scroll Test" 'Scroll-test)
            (make-demo-button "Scroll Test 2" 'Scroll-test-2)
            (make-demo-button "List Test" 'list-test)
            (make-demo-button "Option Test" 'option-test)
            (make-demo-button "HBOX Test"  'hbox-test)
            (make-demo-button "Menu Test"  'clim-demo.menu-test:menu-test)
            (make-demo-button "Slider Test" 'clim-demo.slider-test:slider-test)
            (make-demo-button "Gadget Test" 'gadget-test)
            (make-demo-button "Text Gadgets" 'clim-demo.text-gadgets::my-frame)
            (make-demo-button "Accepting Values" 'clim-demo.accepting-values:av-test)
            (make-demo-button "Pane hierarchy viewer" 'clim-demo.hierarchy:hierarchy)
            (make-demo-button "Tracking Pointer test" 'tracking-pointer-test)
            (make-demo-button "Selections (clipboard)" 'selection-demo)
            (make-demo-button "DND various" 'clim-demo.drag-and-drop-example:dnd-commented)
            +fill+))
        (labelling (:label "Formatting and Drawing")
          (vertically (:equalize-width t)
            (make-demo-button "Border Styles Test" 'bordered-output)
            (make-demo-button "Borders and Outlines" 'clim-demo.borders-and-outlines:frame)
            (make-demo-button "Tables with borders" 'clim-demo.tables-with-borders:tables-with-borders)
            (make-demo-button "Draw Text test" 'clim-demo.draw-text-test:draw-text-test)
            (make-demo-button "SEOS baseline and wrapping" 'clim-demo.seos-baseline:seos-baseline)
            (make-demo-button "Indentation" 'indentation)
            (make-demo-button "Graph formatting" 'clim-demo.graph-formatting-test:graph-formatting-test)
            (make-demo-button "Flipping ink" 'flipping-ink)
            (make-demo-button "Patterns and designs" 'clim-demo.patterns:pattern-design-test)
            (make-demo-button "Overlapping patterns" 'patterns-overlap)
            (make-demo-button "Patterns on the Text Line" 'wrfg-test)
            (make-demo-button "Nested clipping" 'clim-demo.nested-clipping:nested-clipping)
            (make-demo-button "Misc. Tests" 'clim-demo.misc:misc-tests)
            (make-demo-button "Drawing Tests" 'clim-demo.drawing-tests:drawing-tests)
            +fill+))
        (labelling (:label "Various Tests")
          (vertically (:equalize-width t)
            (make-demo-button "Frame Icon and Name Test" 'clim-demo.names-and-icons:frame-sheet-name-test)
            (make-demo-button "Frame reinitialize" 'clim-demo.reinitialize-frame:example-frame)
            (make-demo-button "Asynchronous commands" 'clim-demo.execute-frame-command:homogenous)
            (make-demo-button "Indirect gestures" 'clim-demo.indirect-gestures:the-game)
            (make-demo-button "Timer gestures" 'clim-demo.timer-gestures:le-dot)
            (make-demo-button "Presentation translators" 'clim-demo.presentation-translators-test:presentation-translators-test)
            (make-demo-button "Drag and drop translator" 'drag-test)
            (make-demo-button "Drag and drop" 'dragndrop)
            (make-demo-button "Text Size Test"  'text-size-test)
            (make-demo-button "Render Image Tests" 'render-image-tests)
            (make-demo-button "Pixmaps" 'clim-demo.pixmaps:pixmaps)
            (make-demo-button "Drawing Benchmark" 'drawing-benchmark)
            (make-demo-button "Coordinate swizzling" 'clim-demo.coord-swizzling:coordinate-swizzling)
            (make-demo-button "Incremental Redisplay" 'clim-demo.unique-id-test:unique-id-test)
            (make-demo-button "Animations with pulse" 'clim-demo.animation-pulse:animation-pulse)
            (make-demo-button "Concurrent Drawing" 'clim-demo.concurrent-draw:concurrent-draw)
            (make-demo-button "Concurrent Writing" 'clim-demo.concurrent-text:concurrent-text)
            (make-demo-button "Concurrent Griding" 'clim-demo.concurrent-grid:concurrent-grid)
            +fill+)))))))

(defun demodemo (&rest args)
  (apply #'find-application-frame 'demodemo args))

(format t "~&;; try (CLIM-DEMO:DEMODEMO)~%")
