;;;; Load from any working directory.
(dolist (file '("src/ecs.lisp" "src/spells.lisp" "src/world.lisp" "src/turns.lisp" "src/view.lisp"))
  (load (merge-pathnames file *load-truename*)))
