;;;; Small, independently loadable systems for the rendering study.
(asdf:defsystem "cons"
  :description "CONS, a turn-based Lisp dungeon"
  :depends-on ("cons/core"))

(asdf:defsystem "cons/core"
  :description "Portable rules, spell interpreter and observations"
  :serial t
  :components ((:file "src/spells") (:file "src/world") (:file "src/turns") (:file "src/view")))

(asdf:defsystem "cons/scene"
  :description "Portable glyph and effect projection shared by the graphical clients"
  :depends-on ("cons/core")
  :components ((:file "src/scene")))

(asdf:defsystem "cons/light"
  :description "Independent GLisp rendering and benchmarking"
  :depends-on ("cons/scene" "glisp/egl")
  :serial t
  :components ((:file "study/shaders") (:file "study/type") (:file "study/renderer")))

(asdf:defsystem "cons/generix"
  :description "The flooded cellar in an SBCL desktop image"
  :depends-on ("cons/light" "generix/base")
  :components ((:file "study/client")))
