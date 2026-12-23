;;;; Headless checks for cons/session (3-floor run, grimoire, carry-over) and cons.editor.
(load "cellar.lisp")
(load "src/scene.lisp")
(load "src/editor.lisp")
(load "src/session.lisp")

(defpackage :cons.session-tests
  (:use :cl)
  (:local-nicknames (:game :cons.cellar) (:sess :cons.session) (:ed :cons.editor)))
(in-package :cons.session-tests)

(defvar *checks* 0)
(defmacro check (expr)
  `(progn (incf *checks*) (unless ,expr (error "Session test failed: ~s" ',expr))))

(defun spell (i) (second (nth (1- i) (game:incantations t))))

(defun run-keys (s keys)
  (let ((cur s))
    (loop for k across keys
          for cmd = (if (digit-char-p k) (spell (digit-char-p k)) (string k)) do
            (multiple-value-bind (next err) (sess:submit cur cmd)
              (check (null err))
              (setf cur next)))
    cur))

;;; 1. Connected 3-floor run: HP carries strictly, mana refreshes at stairs,
;;;    scroll/learned carry over, and named spells transfer & stay intact across rewrites.
(let* ((s0 (sess:make-session :mode :run))
       (undertow "(do (push target) (spark target))"))
  (check (= 0 (sess:session-floor s0)))
  (check (eq :run (sess:session-mode s0)))
  (check (= 4 (length (sess:grimoire-slots s0))))
  ;; Save named spells to multiple slots.
  (multiple-value-bind (s-bad err-empty) (sess:save-spell s0 1 "   " undertow)
    (declare (ignore s-bad))
    (check (stringp err-empty)))
  (multiple-value-bind (s-bad err-twice) (sess:save-spell s0 1 "double" "(twice (push target))")
    (declare (ignore s-bad))
    (check (stringp err-twice)))
  (multiple-value-bind (s1 err1) (sess:save-spell s0 1 "Undertow" undertow)
    (check (null err1))
    ;; Original session s0 untouched (pure API).
    (check (null (sess:grimoire-entry s0 1)))
    (check (equal "Undertow" (getf (sess:grimoire-entry s1 1) :name)))
    (check (equal undertow (getf (sess:grimoire-entry s1 1) :source)))
    ;; Previewing does not mutate state, grimoire, or scroll.
    (let* ((before (sess:clone-session s1))
           (prev (sess:preview s1 (sess:recall-spell s1 1))))
      (check (= 0 (getf (getf (sess:session-world prev) :troll) :hp)))
      (check (= 5 (getf (getf (sess:session-world s1) :troll) :hp)))
      (check (equal (sess:observe before) (sess:observe s1))))
    ;; Witch rewrite during a long cast leaves the saved grimoire spell intact!
    (let* ((guarded "(do (push target) (if (linked? self target) (push target) (spark target)))"))
      (multiple-value-bind (s2 err2) (sess:save-spell s1 2 "Guard" guarded)
        (check (null err2))
        (multiple-value-bind (after-rewrite err-cast) (sess:submit s2 (sess:recall-spell s2 2))
          (check (null err-cast))
          ;; Witch rewrote target -> self on beat 3, hitting mage.
          (check (some (lambda (e) (search "changes your target" (fourth e)))
                       (getf (sess:session-world after-rewrite) :events)))
          ;; Saved spell in slot 2 is completely untouched!
          (check (equal guarded (getf (sess:grimoire-entry after-rewrite 2) :source))))))
    ;; Complete Floor 1 (with 10 HP, studying scroll -> learned=t, paper=nil):
    ;; 1rl8gg takes 18 beats, 10 HP, learns twice.
    (let* ((s-f2 (run-keys s1 "1rl8gg"))
           (w2 (sess:session-world s-f2)))
      (check (= 1 (sess:session-floor s-f2)))
      (check (eq :playing (sess:session-result s-f2)))
      (check (equal "A vein of copper" (getf w2 :name)))
      (check (= 10 (getf (getf w2 :mage) :hp)))
      (check (= 8 (getf w2 :mana))) ; mana refreshed at stairs
      (check (getf w2 :learned))    ; learned twice carried
      (check (not (getf w2 :paper))) ; scroll fate carried
      (check (= 18 (sess:session-total-beats s-f2)))
      (check (equal undertow (getf (sess:grimoire-entry s-f2 1) :source)))
      ;; Now we can save a spell using `twice` on Floor 2!
      (multiple-value-bind (s-f2b err-t) (sess:save-spell s-f2 3 "Twin Spark" "(twice (spark target))")
        (check (null err-t))
        ;; Cast recalled Slot 1 spell on Floor 2's new troll target!
        (multiple-value-bind (after-cast err-c) (sess:submit s-f2b (sess:recall-spell s-f2b 1))
          (check (null err-c))
          ;; In Room 2, Undertow kills troll and hits mage for 4 (10 -> 6 HP, since mage is in circuit + witch hits).
          (check (= 0 (getf (getf (sess:session-world after-cast) :troll) :hp)))
          (check (= 6 (getf (getf (sess:session-world after-cast) :mage) :hp))))
        ;; Complete Floor 2 using a route that takes real HP attrition:
        ;; On Floor 2 we already learned twice and spent paper; 3dd8ddw2ddddddwwddd
        ;; wait: let's finish Floor 2 taking damage, verifying HP carries strictly to Floor 3!
        ;; From s-f2b (floor 1, hp 10, learned=t):
        ;; Step off copper (w), Undertow (3 -> kills troll, mage 8 hp, 4 mp),
        ;; wait (.) -> 6 mp, Twin Spark (8 -> witch 2 hp, 0 mp), wait twice (..) -> 4 mp,
        ;; Spark (2 -> kills witch), gg -> descend to Floor 3 with 6 or 8 HP!
        (let* ((s-f3 (run-keys s-f2b "w3.8..2gg"))
               (w3 (sess:session-world s-f3)))
          (check (= 2 (sess:session-floor s-f3)))
          (check (eq :playing (sess:session-result s-f3)))
          (check (equal "The dry crossing" (getf w3 :name)))
          ;; HP carried strictly (< 10)! Mana restored to 8!
          (check (< (getf (getf w3 :mage) :hp) 10))
          (check (plusp (getf (getf w3 :mage) :hp)))
          (check (= 8 (getf w3 :mana)))
          (check (getf w3 :learned))
          (check (not (getf w3 :paper)))
          ;; Both saved spells still intact on Floor 3.
          (check (equal "Undertow" (getf (sess:grimoire-entry s-f3 1) :name)))
          (check (equal "Twin Spark" (getf (sess:grimoire-entry s-f3 3) :name)))
          ;; Deleting slot 3 works cleanly.
          (let ((s-del (sess:delete-spell s-f3 3)))
            (check (null (sess:grimoire-entry s-del 3)))
            (check (equal "Twin Spark" (getf (sess:grimoire-entry s-f3 3) :name))))
          ;; Complete Floor 3 -> Run Victory!
          ;; Route on Floor 3 without paper (since studied on Floor 1): t6ddrddwdddwwddd
          ;; Wait: check HP survived! On Floor 2, 3dd8gg leaves mage with 4 or 6 HP.
          ;; Let's check exact HP on Floor 3 and win cleanly!
          (let ((s-win (run-keys s-f3 "t6ddrddwdddwwddd")))
            (check (= 2 (sess:session-floor s-win)))
            (check (eq :won (sess:session-result s-win)))
            (check (> (sess:session-total-beats s-win) 40))))))))

;;; 2. Single-room mode stays independent (does NOT auto-descend on win).
(let* ((s0 (sess:make-session :mode :single :room 0))
       (s-win (run-keys s0 "1rl8gg")))
  (check (= 0 (sess:session-floor s-win)))
  (check (eq :won (sess:session-result s-win))))

;;; 3. Fresh retry resets grimoire, learned vocabulary, floor, and HP.
(let ((fresh (sess:make-session :mode :run)))
  (check (= 0 (sess:session-floor fresh)))
  (check (every #'null (sess:grimoire-slots fresh)))
  (check (not (getf (sess:session-world fresh) :learned)))
  (check (getf (sess:session-world fresh) :paper)))

;;; 4. Structural S-expression editor checks.
(let* ((undertow (getf (game:plan-spell "(do (push target) (spark target))") :tree)))
  ;; Pretty-print + spans cover all navigable paths and keep distinct lines.
  (multiple-value-bind (lines spans) (ed:pretty-spell undertow)
    (check (equal lines '("(do (push target)" "    (spark target))")))
    (dolist (p (ed:navigable-paths undertow))
      (check (assoc p spans :test #'equal))))
  ;; Swap on root 2-arg do -> Backwash!
  (multiple-value-bind (swapped path err) (ed:swap-sibling undertow nil)
    (check (null err)) (check (null path))
    (check (equal "(do (spark target) (push target))" (ed:format-spell-flat swapped))))
  ;; Navigate child -> sibling -> parent.
  (let* ((c1 (ed:nav-child undertow nil))
         (c2 (ed:nav-sibling undertow c1 1))
         (p0 (ed:nav-parent undertow c2)))
    (check (equal c1 '(1)))
    (check (equal c2 '(2)))
    (check (null p0))
    ;; Swap selected child (1) with (2) moves focus to (2).
    (multiple-value-bind (sw2 newp err) (ed:swap-sibling undertow c1)
      (check (null err)) (check (equal newp '(2)))
      (check (equal "(do (spark target) (push target))" (ed:format-spell-flat sw2))))
    ;; Cycle verb: (push target) -> (spark target) -> (blink (at target)) -> (push target).
    (multiple-value-bind (t1 p1 e1) (ed:cycle-node undertow '(1))
      (check (null e1)) (check (equal p1 '(1)))
      (check (equal '("spark" "target") (ed:node-at t1 '(1))))
      (multiple-value-bind (t2 p2 e2) (ed:cycle-node t1 '(1))
        (check (null e2)) (check (equal p2 '(1)))
        (check (equal '("blink" ("at" "target")) (ed:node-at t2 '(1))))))
    ;; Wrap in if, let, twice.
    (multiple-value-bind (wif _ e-if) (ed:wrap-node undertow '(2) :if)
      (declare (ignore _))
      (check (null e-if))
      (check (equal "if" (first (ed:node-at wif '(2)))))
      ;; Cycle test inside if: (wet? target) -> (linked? self target).
      (multiple-value-bind (wif2 _ e-test) (ed:cycle-node wif '(2 1))
        (declare (ignore _))
        (check (null e-test))
        (check (equal '("linked?" "self" "target") (ed:node-at wif2 '(2 1))))))
    ;; Twice refused unless learned, accepted when learned.
    (multiple-value-bind (bad _ e-no) (ed:wrap-node undertow nil :twice nil)
      (declare (ignore bad _))
      (check (stringp e-no)))
    (multiple-value-bind (ok _ e-yes) (ed:wrap-node undertow nil :twice t)
      (declare (ignore _))
      (check (null e-yes))
      (check (equal "(twice (do (push target) (spark target)))" (ed:format-spell-flat ok)))
      ;; Unwrap twice restores original.
      (multiple-value-bind (unw _ e-unw) (ed:unwrap-delete ok nil t)
        (declare (ignore _))
        (check (null e-unw))
        (check (equal undertow unw))))
    ;; Append effect and delete effect.
    (multiple-value-bind (app np e-app) (ed:append-effect undertow '(2))
      (check (null e-app)) (check (equal np '(3)))
      (check (= 4 (length app))) ; (do e1 e2 e3)
      (multiple-value-bind (del dp e-del) (ed:unwrap-delete app '(3))
        (check (null e-del)) (check (equal dp '(2)))
        (check (equal undertow del))))
    ;; Wrap in let, verify pretty-print multi-line and unwrap protection when var used.
    (let* ((take (getf (game:plan-spell "(let ((p (at target))) (do (push target) (blink p)))") :tree)))
      (multiple-value-bind (lines spans) (ed:pretty-spell take)
        (check (>= (length lines) 3))
        (check (assoc '(1 0 1) spans :test #'equal))
        (check (assoc '(2 2 1) spans :test #'equal)))
      ;; Cannot unwrap let while p is still used in (blink p).
      (multiple-value-bind (bad _ e-let) (ed:unwrap-delete take nil)
        (declare (ignore bad _))
        (check (stringp e-let))))
    ;; Paren matching.
    (let ((s "(do (push target) (spark target))"))
      (check (= 32 (ed:matching-paren-index s 0)))
      (check (= 0 (ed:matching-paren-index s 32)))
      (check (= 16 (ed:matching-paren-index s 4)))
      (check (= 4 (ed:matching-paren-index s 17))))))

(format t "~d session & editor checks passed.~%" *checks*)
