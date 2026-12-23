;;;; Zero-dependency, world-scoped, pure-data Entity Component System for CONS.
;;;;
;;;; Every ECS world is a self-contained, deterministic Lisp data value:
;;;;   - First-class (clone-world w) for speculative Space previews & time-stop
;;;;   - Structural EQUAL equality for deterministic tests & replay checks
;;;;   - Direct S-expression serialization for versioned saves
;;;;   - Strictly ascending entity-ID iteration (zero hash-order nondeterminism)
(defpackage :cons.ecs
  (:use :cl)
  (:export :make-world
           :clone-world
           :world-equal-p
           :defcomponent
           :spawn-entity
           :destroy-entity
           :entity-alive-p
           :entity-by-tag
           :tag-of-entity
           :add-component
           :remove-component
           :get-component
           :has-component-p
           :entities-with
           :do-entities
           :find-entity-with
           :serialize-world
           :deserialize-world))
(in-package :cons.ecs)

(defparameter *ecs-version* 1)

(defun make-world ()
  "Create an empty, self-contained ECS world."
  (list :ecs-version *ecs-version*
        :next-id 1
        :alive nil
        :tags nil
        :stores nil))

(defun clone-world (w)
  "Deep-copy W so speculative previews and rollbacks never mutate the original."
  (copy-tree w))

(defun world-equal-p (a b)
  (equal a b))

(defun %insert-sorted-id (id list)
  (cond ((null list) (list id))
        ((= id (car list)) list)
        ((< id (car list)) (cons id list))
        (t (cons (car list) (%insert-sorted-id id (cdr list))))))

(defun %insert-sorted-pair (id value alist)
  (cond ((null alist) (list (cons id value)))
        ((= id (caar alist)) (cons (cons id value) (cdr alist)))
        ((< id (caar alist)) (cons (cons id value) alist))
        (t (cons (car alist) (%insert-sorted-pair id value (cdr alist))))))

(defun %store-cell (w comp-type)
  (assoc comp-type (getf w :stores) :test #'eq))

(defun %ensure-store (w comp-type)
  (or (%store-cell w comp-type)
      (let ((cell (cons comp-type nil)))
        (setf (getf w :stores)
              (sort (cons cell (getf w :stores)) #'string< :key (lambda (c) (symbol-name (car c)))))
        cell)))

(defun entity-alive-p (w eid)
  (and (integerp eid) (not (null (member eid (getf w :alive) :test #'eql)))))

(defun entity-by-tag (w tag)
  (cdr (assoc tag (getf w :tags) :test #'eq)))

(defun tag-of-entity (w eid)
  (car (rassoc eid (getf w :tags) :test #'eql)))

(defun add-component (w eid comp-type value)
  "Attach or replace COMP-TYPE component VALUE on alive entity EID."
  (unless (entity-alive-p w eid)
    (error "Cannot add component ~s to non-existent entity ~s." comp-type eid))
  (let ((cell (%ensure-store w comp-type)))
    (setf (cdr cell) (%insert-sorted-pair eid value (cdr cell))))
  value)

(defun remove-component (w eid comp-type)
  (let ((cell (%store-cell w comp-type)))
    (when cell
      (setf (cdr cell) (remove eid (cdr cell) :key #'car :test #'eql))))
  w)

(defun get-component (w eid comp-type)
  (let ((cell (%store-cell w comp-type)))
    (when cell
      (cdr (assoc eid (cdr cell) :test #'eql)))))

(defun (setf get-component) (value w eid comp-type)
  (add-component w eid comp-type value))

(defun has-component-p (w eid comp-type)
  (let ((cell (%store-cell w comp-type)))
    (and cell (not (null (assoc eid (cdr cell) :test #'eql))))))

(defun spawn-entity (w &key tag components)
  "Spawn a new entity with monotonic ID, optional unique TAG, and plist COMPONENTS."
  (let ((eid (getf w :next-id)))
    (setf (getf w :next-id) (1+ eid)
          (getf w :alive) (%insert-sorted-id eid (getf w :alive)))
    (when tag
      (let ((existing (assoc tag (getf w :tags) :test #'eq)))
        (if existing
            (setf (cdr existing) eid)
            (setf (getf w :tags)
                  (sort (cons (cons tag eid) (getf w :tags))
                        #'string< :key (lambda (c) (symbol-name (car c))))))))
    (loop for (ctype cval) on components by #'cddr do
      (add-component w eid ctype cval))
    eid))

(defun destroy-entity (w eid)
  "Remove EID from alive set, tags, and all component stores."
  (setf (getf w :alive) (remove eid (getf w :alive) :test #'eql)
        (getf w :tags) (remove eid (getf w :tags) :key #'cdr :test #'eql))
  (dolist (cell (getf w :stores))
    (setf (cdr cell) (remove eid (cdr cell) :key #'car :test #'eql)))
  w)

(defun entities-with (w &rest comp-types)
  "Return alive entity IDs in deterministic ascending order having all COMP-TYPES."
  (if (null comp-types)
      (copy-list (getf w :alive))
      (let ((first-cell (%store-cell w (first comp-types))))
        (when first-cell
          (loop for (eid . nil) in (cdr first-cell)
                when (and (entity-alive-p w eid)
                          (every (lambda (ct) (has-component-p w eid ct)) (rest comp-types)))
                  collect eid)))))

(defmacro do-entities ((eid-var world (&rest comp-types)) &body body)
  "Iterate deterministically over all alive entities in WORLD matching COMP-TYPES."
  `(dolist (,eid-var (entities-with ,world ,@comp-types))
     ,@body))

(defun find-entity-with (w predicate &rest comp-types)
  "Return the first entity ID (ascending) matching COMP-TYPES where (PREDICATE eid) is true."
  (dolist (eid (apply #'entities-with w comp-types))
    (when (funcall predicate eid)
      (return-from find-entity-with eid))))

(defmacro defcomponent (name &body fields)
  "Define a plist-backed ECS component with MAKE-<NAME> constructor and <NAME>-<FIELD> accessors.
Each field is (field-name default-value). Keeps component data value-typed, COPY-TREE safe,
EQUAL comparable, and directly serializable."
  (let* ((pkg *package*)
         (ctor (intern (format nil "MAKE-~a" (symbol-name name)) pkg))
         (keys (mapcar (lambda (f) (intern (symbol-name (first f)) :keyword)) fields))
         (params (mapcar (lambda (f) (list (first f) (second f))) fields)))
    `(progn
       (defun ,ctor (&key ,@params)
         (list ,@(loop for k in keys for f in fields append (list k (first f)))))
       ,@(loop for k in keys for f in fields
               for acc = (intern (format nil "~a-~a" (symbol-name name) (symbol-name (first f))) pkg)
               collect `(defun ,acc (comp) (getf comp ,k))
               collect `(defun (setf ,acc) (val comp) (setf (getf comp ,k) val)))
       ',name)))

(defun serialize-world (w)
  "Return a versioned, plain S-expression snapshot of W."
  (copy-tree w))

(defun deserialize-world (data)
  "Reconstruct an ECS world from a serialized snapshot."
  (unless (and (listp data) (eql (getf data :ecs-version) *ecs-version*))
    (error "Unsupported ECS snapshot version: ~s" (and (listp data) (getf data :ecs-version))))
  (copy-tree data))
