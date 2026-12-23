;;;; Small, independently loadable systems for the rendering study.
(asdf:defsystem "cons"
  :description "CONS, a turn-based Lisp dungeon"
  :depends-on ("cons/core"))

(asdf:defsystem "cons/ecs"
  :description "Zero-dependency, world-scoped, pure-data Entity Component System"
  :components ((:file "src/ecs")))

(asdf:defsystem "cons/core"
  :description "Portable rules, spell interpreter and observations"
  :depends-on ("cons/ecs")
  :serial t
  :components ((:file "src/spells") (:file "src/world") (:file "src/turns") (:file "src/view")))

(asdf:defsystem "cons/scene"
  :description "Portable glyph and effect projection shared by the graphical clients"
  :depends-on ("cons/core")
  :components ((:file "src/scene")))

(asdf:defsystem "cons/session"
  :description "Connected run state, 4-slot grimoire, previews and structural spell editor"
  :depends-on ("cons/core" "cons/scene")
  :serial t
  :components ((:file "src/editor") (:file "src/session")))

(asdf:defsystem "cons/light"
  :description "Independent GLisp rendering and benchmarking"
  :depends-on ("cons/scene" "glisp/egl")
  :serial t
  :components ((:file "study/shaders") (:file "study/type") (:file "study/renderer")))

(asdf:defsystem "cons/generix"
  :description "All-ASCII native Generix client with GLisp lighting and Grimoire workbench"
  :depends-on ("cons/session" "cons/light" "generix/base")
  :components ((:file "study/client")))
