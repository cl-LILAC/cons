;;;; Load from any working directory.
(dolist (file '("src/spells.lisp" "src/world.lisp" "src/turns.lisp" "src/view.lisp"))
  (load (merge-pathnames file *load-truename*)))
