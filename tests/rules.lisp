(load "cellar.lisp")
(in-package :cons.cellar)

(defvar *checks* 0)
(defmacro check (expr)
  `(progn (incf *checks*) (unless ,expr (error "Failed: ~s" ',expr))))

(defun spell (i) (second (nth (1- i) (incantations t))))
(defun key-command (k) (if (digit-char-p k) (spell (digit-char-p k)) (string k)))
(defun trial (w command)
  (let* ((before (copy-tree w)) (out (act w command)))
    (check (equal before w))
    (check (equal out (act w command)))
    (check (not (getf out :error)))
    (check (<= 0 (getf out :mana) 8))
    (check (every (lambda (e) (<= (getf w :time) (car e) (1- (getf out :time))))
                  (getf out :events)))
    (check (or (eq (getf out :result) :lost) (alive out :mage)))
    (check (or (not (getf out :chant)) (alive out :witch)))
    (check (or (not (playing out)) (equal (and (getf out :chant) t)
                                         (and (alive out :witch) (= 1 (mod (getf out :time) 4))))))
    (dolist (id *bodies*)
      (check (not (wall out (loc out id))))
      (check (or (not (alive out id)) (eq id (occupant out (loc out id))))))
    out))

(defun route (n keys)
  (let ((w (new-game n)))
    (loop for key across keys do (setf w (trial w (key-command key))))
    w))

(defun same-game (a b)
  (flet ((strip (w)
           (let ((x (copy-list w))) (setf (getf x :events) nil (getf x :error) nil) x)))
    (equal (strip a) (strip b))))

(defun rejects (w cmd)
  (let ((out (act w cmd)))
    (check (stringp (getf out :error)))
    (check (same-game out w))))

;; Includes symbols, host reader syntax, wrong types, unused invalid branches,
;; invalid arities, excessive repetition, oversize input and exhausted scrolls.
(dolist (s '("" "()" "((push target))" "(push)" "(spark target self)" "(push (at self))"
             "(do (spark target))" "(blink target)" "(let ((self target)) (spark self))"
             "(let ((a target) (b self)) (spark a))" "(let ((t (at target))) (push t))"
             "(let ((z z)) (push z))" "(let ((p (at target))) (do (push target) (blink q)))"
             "(if target (spark target) (spark target))" "(if (wet? self) (push missing) (push target))"
             "(if (wet? self) (twice (spark target)) (push target))" "(twice (spark target))"
             "(defun bad () t)" "(push #.(exit))" "'(spark target)" "(cl:eval 1)" "(#x5)"
             "(push target)(spark target)" "(do (push target)" "(spark target))" "(spark (at (at self)))"
             "(let (((a) target)) (push target))" "(let ((push self)) (spark push))"))
  (check (getf (plan-spell s) :error))
  (rejects (new-game) s))
(dolist (s (list (make-string 641 :initial-element #\x)
                 (make-string 26 :initial-element #\()
                 "(twice (twice (twice (twice (spark target)))))"))
  (check (getf (plan-spell s t) :error)))
(rejects (new-game) "r")
(rejects (new-game) "g")
(rejects (route 0 "b") "l")
(rejects (route 0 "l") "b")
(rejects (route 0 "l") "l")
(rejects (route 0 "a") "a")
(rejects (route 0 "22") (spell 3))
(let ((long (plan-spell "(do (push target) (push target))"))
      (short (plan-spell *scroll* t)))
  (check (= 2 (getf long :mana) (getf short :mana)))
  (check (= 2 (getf long :beats))) (check (= 1 (getf short :beats))))

;; Ordered effects and conductivity. A wet target on the copper network
;; carries the bolt to the witch. An isolated dry target does not.
(let ((a (route 0 "3")) (b (route 0 "4")) (c (route 1 "3")))
  (check (= 0 (hp a :troll))) (check (= 3 (hp b :troll)))
  (check (= 4 (hp a :witch))) (check (= 6 (hp b :witch)))
  (check (= 8 (hp a :mage))) (check (= 6 (hp c :mage)))
  (check (wet b :troll))
  (check (= 4 (getf a :mana) (getf b :mana))))
(let* ((w (new-game 1)) (troll (getf w :troll)))
  (check (linked w :mage :troll))
  (check (not (wet w :mage)))
  (setf (getf troll :pos) 66)
  (check (linked w :mage :troll))
  (move-body w :troll 51)
  (check (wet w :troll)))

;; Release in isolation to distinguish a captured coordinate from a body.
(defun directly (s)
  (let ((w (new-game)))
    (values w (release-spell w (getf (plan-spell s t) :tree) :mage :troll))))
(let ((old (directly "(let ((p (at target))) (do (push target) (spark p)))"))
      (body (directly "(let ((p target)) (do (push target) (spark p)))"))
      (nested (directly "(let ((p target)) (do (let ((p (at target))) (push target)) (spark p)))")))
  (check (= 5 (hp old :troll)))
  (check (= 0 (hp body :troll) (hp nested :troll))))
(multiple-value-bind (w cost) (directly "(twice (if (wet? target) (spark target) (push target)))")
  (check (= 4 cost)) (check (not (alive w :troll))))
(let* ((dry (route 0 "5")) (captured (route 2 "t6")))
  (check (= 7 (getf dry :mana))) ; only push was paid
  (check (= 3 (getf captured :time)))
  (check (not (getf captured :rune))) (check (= 67 (loc captured :mage)))
  (check (every (lambda (id) (alive captured id)) *bodies*)))

;; Scroll, chant window and symmetric rewriting.
(let ((burn (route 0 "b")) (study (route 0 "l")) (reflected (route 0 "1r")))
  (check (= 8 (getf burn :mana))) (check (not (getf burn :paper)))
  (check (= 67 (loc burn :troll))) (check (not (getf burn :learned)))
  (check (getf study :learned)) (check (not (getf study :paper)))
  (check (getf (plan-spell *scroll* (getf study :learned)) :tree))
  (check (not (alive reflected :troll))) (check (= 10 (hp reflected :mage)))
  (check (= 7 (getf reflected :mana))) (check (= 4 (hp reflected :witch))))
(let ((w (route 0 "1r3")))
  (check (= 8 (hp w :mage))) (check (= 4 (hp w :witch)))
  (check (some (lambda (e) (search "changes your target" (fourth e))) (getf w :events)))
  (check (equal (spell 3) "(do (push target) (spark target))")))

;; Every layout has an executable route. The third keeps the troll alive.
(dolist (path '((0 "1rl8dddddddddddwww" 18 10)
                (1 "3ldd8ddw2ddddddwwddd" 21 4)
                (2 "t6ddrddwdddwwddd" 17 6)))
  (destructuring-bind (id keys beats health) path
    (let ((w (route id keys)))
      (check (eq :won (getf w :result))) (check (= health (hp w :mage)))
      (check (= beats (getf w :time))) (check (not (getf w :rune)))
      (when (= id 2) (check (alive w :troll))) (rejects w "."))))
(let ((fast (route 0 "1rl8gg")) (slow (route 0 "1rl8dddddddddddwww"))
      (escape (route 2 "t6bwrdddrwwddd")))
  (check (same-game fast slow))
  (check (eq :won (getf escape :result)))
  (check (every (lambda (id) (alive escape id)) *bodies*))
  (rejects (route 2 "t6") "g"))
(let ((w (new-game)))
  (dotimes (i 20) (when (playing w) (setf w (trial w "."))))
  (check (eq (getf w :result) :lost)) (rejects w "."))
(load "tests/scenes.lisp")
(format t "~d checks passed.~%" *checks*)
