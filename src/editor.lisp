;;;; Pure, portable structural S-expression editor & pretty-printer for CONS.
;;;; Every transform works on checked spell trees and validates with PLAN-SPELL.
(defpackage :cons.editor
  (:use :cl)
  (:local-nicknames (:game :cons.cellar))
  (:export :format-spell-flat
           :pretty-spell
           :navigable-paths
           :node-at
           :node-context
           :nav-parent
           :nav-child
           :nav-sibling
           :swap-sibling
           :wrap-node
           :cycle-node
           :append-effect
           :unwrap-delete
           :matching-paren-index
           :tokenize-line))
(in-package :cons.editor)

(defun format-spell-flat (tree)
  "Emit a single-line canonical spell string."
  (if (stringp tree)
      tree
      (format nil "(~{~a~^ ~})" (mapcar #'format-spell-flat tree))))

(defun simple-form-p (tree)
  (or (stringp tree)
      (and (consp tree) (every #'stringp tree))))

(defun node-at (tree path)
  (let ((cur tree))
    (dolist (idx path cur)
      (when (and (consp cur) (<= 0 idx) (< idx (length cur)))
        (setf cur (nth idx cur))))))

(defun replace-at (tree path replacement)
  (if (null path)
      replacement
      (let ((idx (first path))
            (rest (rest path)))
        (loop for item in tree for i from 0
              collect (if (= i idx) (replace-at item rest replacement) item)))))

(defun expr-uses-var-p (tree var)
  (cond ((stringp tree) (equal tree var))
        ((consp tree)
         (if (equal (first tree) "let")
             (let* ((pair (first (second tree)))
                    (bound (first pair)))
               (or (expr-uses-var-p (second pair) var)
                   (and (not (equal bound var))
                        (expr-uses-var-p (third tree) var))))
             (some (lambda (x) (expr-uses-var-p x var)) (cdr tree))))
        (t nil)))

(defun infer-ref-kind (tree env)
  (cond ((or (equal tree "self") (equal tree "target")) :body)
        ((stringp tree) (or (cdr (assoc tree env :test #'equal)) :surface))
        ((and (consp tree) (equal (first tree) "at")) :place)
        (t :surface)))

(defun collect-context (tree path expected env)
  "Walk TREE to PATH, returning (values node expected env parent-path)."
  (labels ((walk (cur cur-path exp cur-env parent)
             (when (equal cur-path path)
               (return-from collect-context (values cur exp cur-env parent)))
             (when (consp cur)
               (let ((op (first cur)))
                 (cond
                   ((equal op "do")
                    (loop for child in (cdr cur) for i from 1 do
                      (walk child (append cur-path (list i)) :effect cur-env cur-path)))
                   ((equal op "twice")
                    (walk (second cur) (append cur-path '(1)) :effect cur-env cur-path))
                   ((equal op "if")
                    (walk (second cur) (append cur-path '(1)) :test cur-env cur-path)
                    (walk (third cur) (append cur-path '(2)) :effect cur-env cur-path)
                    (walk (fourth cur) (append cur-path '(3)) :effect cur-env cur-path))
                   ((equal op "let")
                    (let* ((pair (first (second cur)))
                           (bname (first pair))
                           (bval (second pair))
                           (bkind (infer-ref-kind bval cur-env)))
                      (walk bval (append cur-path '(1 0 1)) :surface cur-env cur-path)
                      (walk (third cur) (append cur-path '(2)) :effect
                            (acons bname bkind cur-env) cur-path)))
                   ((equal op "wet?")
                    (walk (second cur) (append cur-path '(1)) :surface cur-env cur-path))
                   ((equal op "linked?")
                    (walk (second cur) (append cur-path '(1)) :surface cur-env cur-path)
                    (walk (third cur) (append cur-path '(2)) :surface cur-env cur-path))
                   ((equal op "at")
                    (walk (second cur) (append cur-path '(1)) :body cur-env cur-path))
                   ((member op '("push" "spark" "blink" "soak" "pull" "siphon"
                                 "keth" "vesh" "nara" "solm" "tarn" "yul") :test #'equal)
                    (let ((expected-arg (cond ((equal op "blink") :place)
                                              ((member op '("spark" "soak") :test #'equal) :surface)
                                              (t :body))))
                      (walk (second cur) (append cur-path '(1)) expected-arg cur-env cur-path))))))))
    (walk tree nil expected env nil)
    (values tree :effect nil nil)))

(defun node-context (tree path)
  "Return (values node expected-kind env parent-path) for PATH in TREE."
  (collect-context tree path :effect nil))

(defun child-paths (tree path)
  "Direct navigable children of PATH in TREE."
  (let ((cur (node-at tree path)))
    (when (consp cur)
      (let ((op (first cur)))
        (cond
          ((equal op "do")
           (loop for i from 1 below (length cur) collect (append path (list i))))
          ((equal op "twice") (list (append path '(1))))
          ((equal op "if")
           (list (append path '(1)) (append path '(2)) (append path '(3))))
          ((equal op "let")
           (list (append path '(1 0 1)) (append path '(2))))
          ((equal op "linked?")
           (list (append path '(1)) (append path '(2))))
          ((member op '("push" "spark" "blink" "soak" "pull" "siphon"
                        "keth" "vesh" "nara" "solm" "tarn" "yul"
                        "wet?" "at") :test #'equal)
           (list (append path '(1))))
          (t nil))))))

(defun navigable-paths (tree)
  "All navigable node paths in pre-order."
  (let ((out nil))
    (labels ((visit (p)
               (push p out)
               (dolist (c (child-paths tree p)) (visit c))))
      (visit nil))
    (nreverse out)))

(defun nav-parent (tree path)
  (multiple-value-bind (node exp env parent) (node-context tree path)
    (declare (ignore node exp env))
    parent))

(defun nav-child (tree path)
  (or (first (child-paths tree path)) path))

(defun nav-sibling (tree path delta)
  "Move among siblings at the same level; if no sibling exists, step in pre-order."
  (let* ((parent (nav-parent tree path))
         (sibs (when path (child-paths tree parent)))
         (pos (and sibs (position path sibs :test #'equal))))
    (cond
      ((and pos (<= 0 (+ pos delta) (1- (length sibs))))
       (nth (+ pos delta) sibs))
      (t
       (let* ((all (navigable-paths tree))
              (i (or (position path all :test #'equal) 0))
              (j (max 0 (min (1- (length all)) (+ i delta)))))
         (nth j all))))))

(defun validate-edit (tree path learned &optional glyphs)
  (let* ((src (format-spell-flat tree))
         (plan (game:plan-spell src learned glyphs)))
    (if (getf plan :error)
        (values nil nil (getf plan :error))
        (values (getf plan :tree) path nil))))

(defun swap-two (list i j)
  (let ((a (nth i list)) (b (nth j list)))
    (loop for item in list for k from 0
          collect (cond ((= k i) b) ((= k j) a) (t item)))))

(defun swap-sibling (tree path &optional learned glyphs)
  "Swap selected sibling with neighbor (or swap arms of a 2-arg do/if/linked?)."
  (let ((node (node-at tree path)))
    (cond
      ((and (consp node) (equal (first node) "do") (= (length node) 3))
       (validate-edit (replace-at tree path (swap-two node 1 2)) path learned glyphs))
      ((and (consp node) (equal (first node) "if"))
       (validate-edit (replace-at tree path (swap-two node 2 3)) path learned glyphs))
      ((and (consp node) (equal (first node) "linked?"))
       (validate-edit (replace-at tree path (swap-two node 1 2)) path learned glyphs))
      (path
       (let* ((parent-path (nav-parent tree path))
              (parent (node-at tree parent-path))
              (op (and (consp parent) (first parent)))
              (idx (car (last path))))
         (cond
           ((equal op "do")
            (let* ((n (1- (length parent)))
                   (other (if (< idx n) (1+ idx) (1- idx))))
              (if (and (>= other 1) (<= other n) (/= other idx))
                  (validate-edit (replace-at tree parent-path (swap-two parent idx other))
                                 (append parent-path (list other)) learned glyphs)
                  (values nil nil "Need at least two effects to swap."))))
           ((and (equal op "if") (member idx '(2 3)))
            (let ((other (if (= idx 2) 3 2)))
              (validate-edit (replace-at tree parent-path (swap-two parent 2 3))
                             (append parent-path (list other)) learned glyphs)))
           ((and (equal op "linked?") (member idx '(1 2)))
            (let ((other (if (= idx 1) 2 1)))
              (validate-edit (replace-at tree parent-path (swap-two parent 1 2))
                             (append parent-path (list other)) learned glyphs)))
           (t (values nil nil "Select a form inside do, if, or linked? to swap.")))))
      (t (values nil nil "Nothing here to swap.")))))

(defun fresh-var (env)
  (or (find-if (lambda (name) (not (assoc name env :test #'equal)))
               '("p" "q" "r" "s" "u" "v" "x" "y" "z"))
      "p-next"))

(defun companion-effect (node)
  (if (and (consp node) (equal (first node) "push"))
      '("spark" "target")
      '("push" "target")))

(defun wrap-node (tree path kind &optional learned glyphs)
  "Wrap node at PATH in KIND (:do :if :let :twice :at)."
  (multiple-value-bind (node exp env) (node-context tree path)
    (case kind
      (:at
       (cond ((not (member exp '(:surface :place)))
              (values nil nil "Use (at ...) where a place or surface is expected."))
             ((not (eq (infer-ref-kind node env) :body))
              (values nil nil "Wrap a creature (target or self) in (at ...)."))
             (t (validate-edit (replace-at tree path (list "at" node)) path learned glyphs))))
      ((:do :if :let :twice)
       (unless (eq exp :effect)
         (return-from wrap-node (values nil nil "Select a spell effect to wrap.")))
       (when (and (eq kind :twice) (not learned))
         (return-from wrap-node (values nil nil "Study the scroll first to learn twice.")))
       (let ((wrapped
               (case kind
                 (:do (list "do" node (companion-effect node)))
                 (:if (list "if" '("wet?" "target") node (companion-effect node)))
                 (:let (list "let" (list (list (fresh-var env) '("at" "target"))) node))
                 (:twice (list "twice" node)))))
         (validate-edit (replace-at tree path wrapped) path learned glyphs)))
      (t (values nil nil "Unknown wrapper.")))))

(defun legal-refs (exp env)
  (let ((body-vars (loop for (k . v) in env when (eq v :body) collect k))
        (place-vars (loop for (k . v) in env when (eq v :place) collect k)))
    (case exp
      (:body (append '("target" "self") body-vars))
      (:place (append place-vars '(("at" "target") ("at" "self"))))
      (:surface (append '("target" "self") body-vars place-vars '(("at" "target") ("at" "self")))))))

(defun known-verb-specs (glyphs)
  "List of (word arg-kind) for all base verbs plus discovered glyphs / identified keywords."
  (append '(("push" :body) ("spark" :surface) ("blink" :place))
          (loop for g in (game:discovered-glyphs glyphs)
                collect (list (if (getf g :identified) (getf g :keyword) (getf g :alias))
                              (getf g :shape)))))

(defun cycle-node (tree path &optional learned glyphs)
  "Cycle the selected verb, predicate, or reference through legal options."
  (multiple-value-bind (node exp env) (node-context tree path)
    (cond
      ((member exp '(:body :place :surface))
       (let* ((opts (legal-refs exp env))
              (pos (or (position node opts :test #'equal) -1))
              (next (nth (mod (1+ pos) (length opts)) opts)))
         (validate-edit (replace-at tree path next) path learned glyphs)))
      ((eq exp :test)
       (let ((next (if (and (consp node) (equal (first node) "wet?"))
                       '("linked?" "self" "target")
                       '("wet?" "target"))))
         (validate-edit (replace-at tree path next) path learned glyphs)))
      ((and (eq exp :effect) (consp node))
       (let* ((specs (known-verb-specs glyphs))
              (pos (position (first node) specs :key #'first :test #'equal)))
         (if pos
             (let* ((next-spec (nth (mod (1+ pos) (length specs)) specs))
                    (next-op (first next-spec))
                    (next-kind (second next-spec))
                    (place-var (car (find :place env :key #'cdr)))
                    (place-arg (or place-var '("at" "target")))
                    (arg (second node))
                    (body-arg (if (eq (infer-ref-kind arg env) :body) arg "target"))
                    (next-arg (case next-kind
                                (:place place-arg)
                                (t body-arg))))
               (validate-edit (replace-at tree path (list next-op next-arg)) path learned glyphs))
             (values nil nil "Select a verb, test, or reference to cycle."))))
      (t (values nil nil "Select a verb, test, or reference to cycle.")))))

(defun append-effect (tree path &optional learned glyphs)
  "Append a new effect inside a do block (or wrap the selected effect in do)."
  (multiple-value-bind (node exp env parent-path) (node-context tree path)
    (declare (ignore env))
    (unless (eq exp :effect)
      (return-from append-effect (values nil nil "Select an effect to append after.")))
    (let ((parent (and path (node-at tree parent-path))))
      (cond
        ((and (consp node) (equal (first node) "do"))
         (let* ((new-eff (companion-effect (car (last node))))
                (updated (append node (list new-eff)))
                (new-path (append path (list (length node)))))
           (validate-edit (replace-at tree path updated) new-path learned glyphs)))
        ((and parent (consp parent) (equal (first parent) "do"))
         (let* ((idx (car (last path)))
                (new-eff (companion-effect node))
                (updated (append (subseq parent 0 (1+ idx))
                                 (list new-eff)
                                 (subseq parent (1+ idx))))
                (new-path (append parent-path (list (1+ idx)))))
           (validate-edit (replace-at tree parent-path updated) new-path learned glyphs)))
        (t
         (let ((wrapped (list "do" node (companion-effect node))))
           (validate-edit (replace-at tree path wrapped) (append path '(2)) learned glyphs)))))))

(defun unwrap-delete (tree path &optional learned glyphs)
  "Delete an effect from do, or unwrap a compound form (twice/if/let)."
  (multiple-value-bind (node exp env parent-path) (node-context tree path)
    (declare (ignore env))
    (let ((parent (and path (node-at tree parent-path))))
      (cond
        ((and (consp node) (equal (first node) "twice"))
         (validate-edit (replace-at tree path (second node)) path learned glyphs))
        ((and (consp node) (equal (first node) "if"))
         (validate-edit (replace-at tree path (third node)) path learned glyphs))
        ((and (consp node) (equal (first node) "let"))
         (let* ((bname (first (first (second node))))
                (body (third node)))
           (if (expr-uses-var-p body bname)
               (values nil nil (format nil "Cannot unwrap let while ~a is still used." bname))
               (validate-edit (replace-at tree path body) path learned glyphs))))
        ((and parent (consp parent) (equal (first parent) "do") (eq exp :effect))
         (let ((idx (car (last path))))
           (if (= (length parent) 3)
               (let ((other (nth (if (= idx 1) 2 1) parent)))
                 (validate-edit (replace-at tree parent-path other) parent-path learned glyphs))
               (let ((updated (loop for item in parent for i from 0 unless (= i idx) collect item))
                     (new-idx (min idx (- (length parent) 2))))
                 (validate-edit (replace-at tree parent-path updated)
                                (append parent-path (list new-idx)) learned glyphs)))))
        (t (values nil nil "Select an effect in do, or a twice/if/let form, to unwrap."))))))

;;; Pretty-printer returning lines + exact (path line col-start col-end) spans.
(defun pretty-spell (tree)
  "Return (values lines spans) where each span is (path l0 c0 l1 c1) (inclusive lines, exclusive c1)."
  (let ((lines (make-array 4 :adjustable t :fill-pointer 0))
        (cur (make-array 32 :element-type 'character :adjustable t :fill-pointer 0))
        (spans nil))
    (labels ((line-idx () (length lines))
             (col-idx () (length cur))
             (emit (s) (loop for ch across s do (vector-push-extend ch cur)))
             (newline (indent)
               (vector-push-extend (copy-seq cur) lines)
               (setf (fill-pointer cur) 0)
               (dotimes (i indent) (vector-push-extend #\Space cur)))
             (record (path fn)
               (let ((l0 (line-idx)) (c0 (col-idx)))
                 (funcall fn)
                 (push (list path l0 c0 (line-idx) (col-idx)) spans)))
             (pp (x path indent)
               (record path
                 (lambda ()
                   (cond
                     ((stringp x) (emit x))
                     ((simple-form-p x)
                      (emit "(")
                      (emit (first x))
                      (loop for arg in (cdr x) for i from 1 do
                        (emit " ")
                        (pp arg (append path (list i)) indent))
                      (emit ")"))
                     ((equal (first x) "do")
                      (emit "(do ")
                      (pp (second x) (append path '(1)) (+ indent 4))
                      (loop for child in (cddr x) for i from 2 do
                        (newline (+ indent 4))
                        (pp child (append path (list i)) (+ indent 4)))
                      (emit ")"))
                     ((equal (first x) "if")
                      (emit "(if ")
                      (pp (second x) (append path '(1)) (+ indent 4))
                      (newline (+ indent 4))
                      (pp (third x) (append path '(2)) (+ indent 4))
                      (newline (+ indent 4))
                      (pp (fourth x) (append path '(3)) (+ indent 4))
                      (emit ")"))
                     ((equal (first x) "let")
                      (let ((pair (first (second x))))
                        (emit "(let ((")
                        (emit (first pair))
                        (emit " ")
                        (pp (second pair) (append path '(1 0 1)) (+ indent 8 (length (first pair))))
                        (emit "))")
                        (newline (+ indent 2))
                        (pp (third x) (append path '(2)) (+ indent 2))
                        (emit ")")))
                     ((equal (first x) "twice")
                      (if (simple-form-p (second x))
                          (progn
                            (emit "(twice ")
                            (pp (second x) (append path '(1)) (+ indent 7))
                            (emit ")"))
                          (progn
                            (emit "(twice")
                            (newline (+ indent 2))
                            (pp (second x) (append path '(1)) (+ indent 2))
                            (emit ")"))))
                     (t
                      (emit "(")
                      (emit (first x))
                      (loop for arg in (cdr x) for i from 1 do
                        (emit " ")
                        (pp arg (append path (list i)) (+ indent 2)))
                      (emit ")")))))))
      (pp tree nil 0)
      (vector-push-extend (copy-seq cur) lines)
      (values (coerce lines 'list) (nreverse spans)))))

(defun matching-paren-index (text cursor)
  "Return index of the matching paren for the paren at CURSOR or CURSOR-1, or NIL."
  (let* ((n (length text))
         (pos (cond ((and (< cursor n) (member (char text cursor) '(#\( #\)))) cursor)
                    ((and (> cursor 0) (<= cursor n) (member (char text (1- cursor)) '(#\( #\))))
                     (1- cursor))
                    (t nil))))
    (when pos
      (let ((ch (char text pos)) (depth 0))
        (if (char= ch #\()
            (loop for i from pos below n do
              (case (char text i)
                (#\( (incf depth))
                (#\) (decf depth) (when (zerop depth) (return i)))))
            (loop for i from pos downto 0 do
              (case (char text i)
                (#\) (incf depth))
                (#\( (decf depth) (when (zerop depth) (return i))))))))))

(defun tokenize-line (line)
  "Split LINE into (start end role) tokens for syntax coloring (:paren :verb :form :test :ref :other)."
  (let ((out nil) (i 0) (n (length line)))
    (loop while (< i n) do
      (let ((c (char line i)))
        (cond
          ((member c '(#\( #\)))
           (push (list i (1+ i) :paren) out)
           (incf i))
          ((char= c #\Space)
           (let ((s i))
             (loop while (and (< i n) (char= (char line i) #\Space)) do (incf i))
             (push (list s i :space) out)))
          (t
           (let ((s i))
             (loop while (and (< i n) (not (member (char line i) '(#\( #\) #\Space)))) do (incf i))
             (let* ((tok (string-downcase (subseq line s i)))
                    (role (cond ((member tok '("push" "spark" "blink" "soak" "pull" "siphon") :test #'equal) :verb)
                                ((member tok '("keth" "vesh" "nara" "solm" "tarn" "yul") :test #'equal) :glyph)
                                ((member tok '("do" "if" "let" "twice") :test #'equal) :form)
                                ((member tok '("wet?" "linked?" "at") :test #'equal) :test)
                                ((member tok '("self" "target") :test #'equal) :ref)
                                (t :var))))
               (push (list s i role) out)))))))
    (nreverse out)))
