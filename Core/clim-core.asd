(in-package #:asdf-user)

(defsystem "clim-core"
  :depends-on ("clim-core/system"
               "clim-core/silex"
               "clim-core/frames"))

;;; Curbed from bordeaux-threads.asd
(eval-when (:compile-toplevel :load-toplevel :execute)
  #+(or armedbear
        (and allegro multiprocessing)
        (and clasp threads)
        (and clisp mt)
        (and openmcl openmcl-native-threads)
        (and cmu mp)
        corman
        (and ecl threads)
        genera
        mezzano
        mkcl
        lispworks
        (and digitool ccl-5.1)
        (and sbcl sb-thread)
        scl)
  (unless (member :mcclim-no-threads *features*)
    (pushnew :clim-mp *features*)))

;;; TODO split the file "protocol" for each module separately.
(defsystem "clim-core/system"
  :depends-on ((:feature :clim-mp "bordeaux-threads")
               "alexandria"
               "trivial-gray-streams"
               "trivial-features"
               "trivial-garbage"
               "closer-mop"
               "cluffer")
  :components ((:module "system"
                :components
                ((:file "patch")    ;first possible patches
                 (:file "fix-acl"   :if-feature :excl)
                 (:file "fix-clisp" :if-feature :clisp)
                 (:file "fix-sbcl"  :if-feature :sbcl)
                 (:file "packages")
                 (:file "multiprocessing" :if-feature :clim-mp)
                 (:file "singleprocessing" :if-feature (:not :clim-mp))
                 (:file "setf-star")
                 (:file "dynamic-vars")
                 (:file "os")))
               (:module "utilities"
                :components
                ((:file "utilities")
                 (:file "protocol")
                 (:file "resources")
                 (:file "cluffer-clim")
                 (:file "internal-buffer" :depends-on ("cluffer-clim"))
                 (:file "encapsulating-streams" :depends-on ("protocol"))))
               (:module "geometry"
                :depends-on ("system")
                :serial t
                :components ((:file "protocol")
                             (:file "coordinates")
                             (:file "transforms")
                             (:file "bounding-rectangle")
                             (:file "space-requirements")
                             (:file "regions")
                             (:file "region-utilities")
                             (:file "3.2.1-points")
                             (:file "3.2.2-polygons-and-polylines")
                             (:file "3.2.3-lines")
                             (:file "3.2.4-rectangles")
                             (:file "3.2.5-ellipses-and-elliptical-arcs")
                             (:file "3.2.6-bezigons-and-bezier-curves")
                             (:file "region-predicates")
                             (:file "region-composition")
                             (:file "region-set-composition")))))

(defsystem "clim-core/silex"
  :depends-on ("clim-core/system" "spatial-trees" "trivial-garbage")
  :components
  ((:module "drawing"
    :components ((:file "protocol")
                 (:file "utilities")
                 (:file "design")
                 (:file "text-style")
                 (:file "line-style")
                 (:file "colors"   :depends-on ("design"))
                 (:file "pattern"  :depends-on ("design"))
                 (:file "medium"   :depends-on ("design" "text-style" "colors"))
                 (:file "graphics" :depends-on ("design" "text-style" "medium"))))
   (:module "windowing"
    :depends-on ("drawing")
    :components ((:file "protocol")
                 (:file "standard-keys")
                 (:file "queues")
                 (:file "events" :depends-on ("queues"))
                 (:file "output")
                 (:file "pointer")
                 (:file "sheets")
                 (:file "pixmaps" :depends-on ("output"))
                 (:file "mirrors" :depends-on ("sheets"))
                 (:file "ports"   :depends-on ("sheets" "events"))
                 (:file "fonts"   :depends-on ("ports"))
                 (:file "input"   :depends-on ("sheets" "ports"))
                 (:file "grafts"  :depends-on ("sheets" "ports"))
                 (:file "repaint" :depends-on ("sheets" "ports" "grafts" "events" "output"))
                 (:file "with-output-to-drawing-stream" :depends-on ("ports"))))
   (:module "extended-output"
    :depends-on ("drawing")
    :components ((:file "protocol")
                 (:file "extra-colors")
                 (:file "utilities"        :depends-on ("protocol"))
                 (:file "views"            :depends-on ("protocol"))
                 (:file "text-cursor"      :depends-on ("protocol"))
                 ;; Output streams and records:
                 (:file "output-record"    :depends-on ("protocol" "utilities" "text-cursor"))
                 (:file "output-buffer"    :depends-on ("protocol" "utilities" "text-cursor" "output-record"))
                 (:file "record-stream"    :depends-on ("protocol" "output-record" "output-buffer"))
                 (:file "redisplay"        :depends-on ("protocol" "output-record" "record-stream"))
                 (:file "output-stream"    :depends-on ("protocol" "utilities" "views" "text-cursor" "record-stream"))
                 ;; Formatting:
                 (:file "text-formatting"  :depends-on ("protocol" "record-stream" "utilities"))
                 (:file "graph-formatting" :depends-on ("protocol" "record-stream"))
                 (:file "bordered-output"  :depends-on ("utilities" "extra-colors" "protocol" "record-stream"))
                 (:file "table-formatting" :depends-on ("utilities" "protocol" "record-stream"))))
   (:module "extended-input"
    :depends-on ("windowing" "extended-output")
    :components ((:file "protocol")
                 (:file "gestures")
                 (:file "standard-gestures" :depends-on ("gestures"))
                 (:file "dead-keys")    ; dead-key merging
                 (:file "stream-input"      :depends-on ("dead-keys" "standard-gestures"))
                 (:file "pointer-tracking"  :depends-on ("stream-input"))))))

;;; TODO separate modules, move directories toplevel aftwards.
(defsystem "clim-core/frames"
  :depends-on ("clim-core/silex" (:feature :sbcl "sb-introspect"))
  :pathname "clim-core"
  :components
  ((:module "system"
    :components ((:file "protocol-classes")
                 (:file "declarations")
                 (:file "utilities")
                 (:file "describe")
                 (:file "encapsulate")))
   (:module "presentations"
    :serial t
    :components ((:file "presentation-types")
                 (:file "presentation-functions")
                 (:file "presentation-type-functions")
                 (:file "presentation-histories")
                 (:file "typed-output")
                 (:file "typed-input")
                 (:file "translators")
                 (:file "drag-and-drop")
                 (:file "selection-object")
                 (:file "standard-presentations")))
   (:module "input-editor" :depends-on ("presentations")
    :serial t
    :components ((:file "parsing-conditions")
                 (:file "input-editing")
                 (:file "complete-input")
                 (:file "edward")
                 (:file "gadgets")
                 (:file "editing-stream")
                 (:file "editor")
                 (:file "accept")))
   (:module "commands"
    :depends-on ("input-editor" "presentations")
    :serial t
    :components ((:file "parsers")
                 (:file "commands")
                 (:file "tables")
                 (:file "ptypes")
                 (:file "processor")))
   (:module "panes"
    :depends-on ("presentations" "input-editor")
    :serial t
    :components ((:file "theming")
                 (:file "construction")
                 (:file "layout-protocol")
                 (:file "composition")
                 (:file "stream-panes")))
   (:module "frames"
    :depends-on ("commands" "presentations" "panes")
    :serial t
    :components ((:file "frames")
                 (:file "pointer-documentation")
                 (:file "menu-frame")
                 (:file "frame-managers")
                 (:file "define-application-frame")
                 (:file "window-stream")
                 (:file "default-frame")))
   (:module "gadgets"
    :depends-on ("commands" "input-editor" "frames" "panes" "presentations")
    :serial t
    :components ((:file "base")
                 (:file "abstract")
                 (:file "mixins")
                 (:file "drawing-utilities")
                 (:file "concrete")
                 (:file "menu")))
   (:module "dialogs"
    :depends-on ("panes" "frames" "input-editor" "commands" "presentations" "gadgets")
    :components ((:file "accept-values-mixin")
                 (:file "accept-values-pane" :depends-on ("accept-values-mixin"))
                 (:file "accept-values" :depends-on ("accept-values-pane"))
                 (:file "dialog-views" :depends-on ("accept-values"))
                 (:file "notify-user")
                 (:file "menu-choose")))
   (:module "builtin"                   ;
    :description "McCLIM goodies in global command table"
    :depends-on ("commands" "presentations" "input-editor")
    :components ((:file "global-commands")
                 (:file "output-selection")))))
