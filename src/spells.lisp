;;;; CONS — Spell reader, validator, and glyph-aware planner.
;;;; No part of player input ever passes through Common Lisp READ or EVAL.
(defpackage :cons.cellar
  (:use :cl)
  (:local-nicknames (:ecs :cons.ecs))
  (:export :new-game :act :plan-spell :incantations :describe-room :describe-cell
           :cell-character :scene :causes
           ;; ECS-backed world accessors & glyph/item APIs
           :world-ecs :hp :set-hp :loc :set-loc :alive :wet :rune-pos
           :make-run-glyphs :glyph-entry :find-glyph-by-word :discovered-glyphs
           :unidentified-glyphs :identified-keywords :rewrite-spell-alias
           :spawn-floor-item :items-at :world-items))
(in-package :cons.cellar)

;; Keep FORMAT controls literal so portable runtimes can expand them cleanly.
(defmacro fmt (template &rest args)
  `(format nil ,template ,@args))

(defmacro refuse (template &rest args)
  `(throw 'invalid (list :error (fmt ,template ,@args))))

(defun space-char-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return)))

(defun name-char-p (c)
  (find c "abcdefghijklmnopqrstuvwxyz"))

(defun valid-name-p (s)
  (and (stringp s) (plusp (length s)) (name-char-p (char s 0))
       (every (lambda (c) (or (name-char-p c) (char= c #\-))) s)))

(defun read-spell (source)
  "Parse a single expression using lists and strings, without interning any name."
  (unless (and (stringp source) (<= (length source) 640))
    (refuse "A spell can have up to 640 characters."))
  (let ((i 0) (n (length source)) (count 0))
    (labels ((peek () (when (< i n) (char source i)))
             (skip () (loop while (and (peek) (space-char-p (peek))) do (incf i)))
             (word ()
               (let ((start i))
                 (loop while (and (peek) (or (name-char-p (peek)) (eql (peek) #\-)))
                       do (incf i))
                 (unless (and (> i start) (name-char-p (char source start)))
                   (refuse "Expected a word at character ~d. Use letters and hyphens." (1+ i)))
                 (when (eql (peek) #\?) (incf i))
                 (subseq source start i)))
             (form (depth)
               (when (> depth 16) (refuse "Keep the spell within 16 levels."))
               (when (> (incf count) 128) (refuse "Too many parts in one spell."))
               (skip)
               (cond
                 ((null (peek)) (refuse "Write a spell such as (push target)."))
                 ((eql (peek) #\)) (refuse "Extra closing parenthesis."))
                 ((eql (peek) #\()
                  (incf i)
                  (let ((parts nil))
                    (loop
                      (skip)
                      (unless (peek) (refuse "Missing a closing parenthesis."))
                      (when (eql (peek) #\)) (incf i) (return))
                      (push (form (1+ depth)) parts))
                    (unless parts (refuse "Empty parentheses need a word."))
                    (nreverse parts)))
                 (t (word)))))
      (let ((tree (form 0)))
        (skip)
        (unless (= i n) (refuse "One spell at a time. Join effects with do."))
        tree))))

;;; Base starting verbs and discoverable glyph verbs.
(defparameter *base-verbs* '(("push" 1 :body) ("spark" 3 :surface) ("blink" 2 :place)))
(defparameter *discoverable-verbs*
  '(("soak"   1 :surface "Drench a creature (wet 3 beats) or pool water on floor")
    ("pull"   1 :body    "Yank a creature 1 tile toward you; wall hit = 1 dmg")
    ("siphon" 2 :body    "Drain 2 HP from another creature and heal 2 HP")))
(defparameter *verbs* (append *base-verbs*
                              (mapcar (lambda (v) (list (first v) (second v) (third v)))
                                      *discoverable-verbs*)))
(defparameter *glyph-aliases* '("keth" "vesh" "nara" "solm" "tarn" "yul"))
(defparameter *reserved*
  (append '("self" "target" "at" "wet?" "linked?" "if" "let" "do"
            "twice" "push" "spark" "blink" "soak" "pull" "siphon")
          *glyph-aliases*))

(defun make-run-glyphs (&optional (seed 17))
  "Create a deterministic, shuffled set of 3 unidentified run glyphs for soak, pull, and siphon."
  (let* ((pool (copy-list *glyph-aliases*))
         (state (max 1 (abs (or seed 17))))
         (chosen nil))
    (labels ((next-rand ()
               (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
               (ash state -16)))
      (dotimes (i (length *discoverable-verbs*))
        (let* ((idx (mod (next-rand) (length pool)))
               (alias (nth idx pool)))
          (setf pool (remove alias pool :test #'equal))
          (push alias chosen)))
      (let ((aliases (nreverse chosen))
            (order (copy-list *discoverable-verbs*))
            (shuffled nil))
        (dotimes (i (length *discoverable-verbs*))
          (let* ((idx (mod (next-rand) (length order)))
                 (verb (nth idx order)))
            (setf order (remove verb order :test #'equal))
            (push verb shuffled)))
        (loop for verb in (nreverse shuffled)
              for alias in aliases
              collect (list :alias alias
                            :keyword (first verb)
                            :mana (second verb)
                            :shape (third verb)
                            :summary (fourth verb)
                            :discovered nil
                            :identified nil
                            :uses 0
                            :needed 2
                            :notes nil))))))

(defun find-glyph-by-word (glyphs word)
  "Look up a discovered glyph entry matching WORD (by alias if unidentified, or keyword if identified)."
  (find-if (lambda (g)
             (and (getf g :discovered)
                  (or (and (not (getf g :identified)) (equal (getf g :alias) word))
                      (and (getf g :identified) (equal (getf g :keyword) word)))))
           glyphs))

(defun glyph-entry (glyphs alias-or-kw)
  (find-if (lambda (g)
             (or (equal (getf g :alias) alias-or-kw)
                 (equal (getf g :keyword) alias-or-kw)))
           glyphs))

(defun discovered-glyphs (glyphs)
  (remove-if-not (lambda (g) (getf g :discovered)) glyphs))

(defun unidentified-glyphs (glyphs)
  (remove-if-not (lambda (g) (and (getf g :discovered) (not (getf g :identified)))) glyphs))

(defun identified-keywords (glyphs)
  (loop for g in glyphs when (and (getf g :discovered) (getf g :identified))
        collect (getf g :keyword)))

(defun lookup-verb (op glyphs)
  "Return (values cost arg-kind veiled-alias-or-nil) if OP is a usable verb, or NIL."
  (let ((base (assoc op *base-verbs* :test #'equal)))
    (when base
      (return-from lookup-verb (values (second base) (third base) nil))))
  (let ((g (find-glyph-by-word glyphs op)))
    (when g
      (values (getf g :mana)
              (getf g :shape)
              (unless (getf g :identified) (getf g :alias))))))

(defun check-form (tree expected env learned glyphs veiled-acc)
  "Check both branches. Return the reference type or the maximum effect cost."
  (let ((op (and (consp tree) (car tree))) (args (and (consp tree) (cdr tree))))
    (when (and (consp tree) (not (stringp op))) (refuse "Start each form with a word."))
    (labels ((arity (n)
               (unless (= (length args) n)
                 (refuse "~a takes ~d argument~a." op n (if (= n 1) "" "s"))))
             (sub (arg kind) (check-form arg kind env learned glyphs veiled-acc))
             (effect (arg) (sub arg :effect)))
      (cond
        ((member expected '(:body :surface :place))
         (let ((kind
                 (cond ((or (equal tree "self") (equal tree "target")) :body)
                       ((stringp tree)
                        (or (cdr (assoc tree env :test #'equal))
                            (refuse "Unknown name ~a. Try self or target." tree)))
                       ((equal op "at") (arity 1) (sub (first args) :body) :place)
                       (t (refuse "Use a creature or a place here.")))))
           (when (and (eq expected :place) (not (eq kind :place)))
             (refuse "Blink needs a place. Try (at target) inside let."))
           (when (and (eq expected :body) (not (eq kind :body)))
             (refuse "Use a creature here, such as target."))
           kind))
        ((eq expected :test)
         (cond ((equal op "wet?") (arity 1))
               ((equal op "linked?") (arity 2))
               (t (refuse "Test with (wet? target) or (linked? self target).")))
         (dolist (a args) (sub a :surface)))
        ((null op) (refuse "A spell needs parentheses, like (spark target)."))
        ((multiple-value-bind (cost arg-kind veiled-alias) (lookup-verb op glyphs)
           (when cost
             (arity 1)
             (sub (first args) arg-kind)
             (when veiled-alias (pushnew veiled-alias (car veiled-acc) :test #'equal))
             cost)))
        ((equal op "do")
         (unless (cdr args) (refuse "Use do for two or more effects."))
         (reduce #'+ (mapcar #'effect args)))
        ((equal op "if")
         (arity 3) (sub (first args) :test)
         (max (effect (second args)) (effect (third args))))
        ((equal op "let")
         (arity 2)
         (let* ((pairs (first args)) (pair (and (consp pairs) (first pairs))))
           (unless (and (consp pair) (null (cdr pairs)) (= 2 (length pair))
                        (valid-name-p (car pair)) (not (member (car pair) *reserved* :test #'equal)))
             (refuse "Bind one fresh name, as in (let ((p (at target))) ...)."))
           (let ((kind (sub (second pair) :surface)))
             (check-form (second args) :effect (acons (car pair) kind env) learned glyphs veiled-acc))))
        ((equal op "twice")
         (arity 1)
         (unless learned (refuse "Study the scroll to learn twice for this run."))
         (* 2 (effect (first args))))
        ((assoc op *discoverable-verbs* :test #'equal)
         (refuse "You have not discovered ~a in this run yet." op))
        ((member op *glyph-aliases* :test #'equal)
         (let ((known (glyph-entry glyphs op)))
           (if (and known (getf known :discovered) (getf known :identified))
               (refuse "Glyph ~a is now known as ~a. Use ~a instead."
                       op (getf known :keyword) (getf known :keyword))
               (refuse "You have not gleaned glyph ~a yet." op))))
        (t (refuse "Unknown word ~a. Try push, spark or blink." op))))))

(defun word-count (tree)
  (if (stringp tree) 1 (reduce #'+ (mapcar #'word-count tree))))

(defun plan-spell (source &optional learned glyphs)
  "Return a checked plan or a plist with :ERROR.
LEARNED grants twice; GLYPHS grants discovered glyph aliases and identified keywords."
  (catch 'invalid
    (let* ((tree (read-spell source))
           (veiled-acc (list nil))
           (reserve (check-form tree :effect nil learned glyphs veiled-acc))
           (words (word-count tree))
           (veiled (nreverse (car veiled-acc))))
      (when (> reserve 32) (refuse "Too many effects. Try fewer repetitions."))
      (when (> words 36) (refuse "Use at most 36 words in one chant."))
      (list :tree tree :words words :beats (ceiling words 3) :mana reserve
            :veiled (not (null veiled)) :veiled-glyphs veiled))))

(defun rewrite-spell-alias (source alias keyword)
  "Replace standalone occurrences of ALIAS with KEYWORD inside a checked spell string."
  (let ((plan (catch 'invalid (read-spell source))))
    (if (and (listp plan) (getf plan :error))
        source
        (labels ((sub (x)
                   (cond ((stringp x) (if (equal x alias) keyword x))
                         (t (mapcar #'sub x))))
                 (emit (x)
                   (if (stringp x) x (format nil "(~{~a~^ ~})" (mapcar #'emit x)))))
          (emit (sub plan))))))

(defparameter *scroll* "(twice (push target))")
(defparameter *hex* "(do (push target) (spark target))")

(defun incantations (&optional learned)
  "Ready-to-play examples, available without typing. All use the same reader."
  (append
   (list (list "Push" "(push target)")
         (list "Spark" "(spark target)")
         (list "Undertow" *hex*)
         (list "Backwash" "(do (spark target) (push target))")
         (list "Weather eye" "(if (wet? target) (spark target) (push target))")
         (list "Take their place" "(let ((p (at target))) (do (push target) (blink p)))"))
   (when learned (list (list "Double push" *scroll*) (list "Double spark" "(twice (spark target))")))))
