;; Optional offline browser build. No JSCL dependency in the SBCL game.
(load "build/compiler/jscl.lisp")
(jscl:bootstrap)
(jscl:compile-application '("src/spells.lisp" "src/world.lisp" "src/turns.lisp" "src/view.lisp" "src/scene.lisp")
                          "build/compiler/dist/cellar.js")
