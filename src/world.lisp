;;;; CONS world state & spell execution backed by cons/ecs.
;;;; Actors (:mage, :troll, :witch) and floor items (:rune, :glyph-stone, :id-scroll)
;;;; are first-class ECS entities inside the world's :ECS store.
(in-package :cons.cellar)

(defparameter *width* 15)
(defparameter *bodies* '(:mage :troll :witch))

;;; Actor-agnostic ECS components (value-typed plists via cons/ecs).
(ecs:defcomponent pos    (tile 0))
(ecs:defcomponent health (hp 1) (max-hp 1))
(ecs:defcomponent status (damp 0))
(ecs:defcomponent actor  (tag nil) (glyph #\?) (name ""))
(ecs:defcomponent ai     (kind :none))
(ecs:defcomponent item   (kind :rune) (payload nil) (glyph #\*) (label ""))

(defparameter *rooms*
  '(("The flooded cellar"
     ("###############"
      "#...#....#...>#"
      "#...#..~...#..#"
      "#.....~~~===..#"
      "#.....~~~~....#"
      "#..#..~~~#.#..#"
      "#......~...#..#"
      "#.....#.......#"
      "###############")
     62 65 56 68)
    ("A vein of copper"
     ("###############"
      "#........#...>#"
      "#.###..~...#..#"
      "#.....~~~..#..#"
      "#.====~~~.....#"
      "#....#~~~.###.#"
      "#..#...~==....#"
      "#..#..........#"
      "###############")
     62 65 100 51)
    ("The dry crossing"
     ("###############"
      "#..#...~.....>#"
      "#..#..~~~..##.#"
      "#...==~~~.....#"
      "#.....=.=....##"
      "#..#..~~~.....#"
      "#.....~~~..#..#"
      "#...#..~...#..#"
      "###############")
     62 65 67 67)))

;;; Floor item coordinates for connected runs (verified walkable '.' tiles).
(defparameter *run-floor-drops*
  '((0 (:glyph-stone 48 0) (:id-scroll 92 nil))   ; D4 glyph #1, C7 scroll of ID
    (1 (:glyph-stone 47 1) (:id-scroll 94 nil))   ; C4 glyph #2, E7 scroll of ID
    (2 (:glyph-stone 92 2))))                     ; C7 glyph #3

(defun world-ecs (w) (getf w :ecs))

(defun actor-eid (w who)
  (ecs:entity-by-tag (world-ecs w) who))

(defun spawn-actor (ecs-w tag glyph name tile hp ai-kind)
  (ecs:spawn-entity ecs-w
    :tag tag
    :components (list :pos    (make-pos :tile tile)
                      :health (make-health :hp hp :max-hp hp)
                      :status (make-status :damp 0)
                      :actor  (make-actor :tag tag :glyph glyph :name name)
                      :ai     (make-ai :kind ai-kind))))

(defun spawn-floor-item (w kind tile &key payload glyph label tag)
  "Spawn an item entity (:rune, :glyph-stone, :id-scroll) onto the ECS world."
  (ecs:spawn-entity (world-ecs w)
    :tag tag
    :components (list :pos  (make-pos :tile tile)
                      :item (make-item :kind kind
                                       :payload payload
                                       :glyph (or glyph (case kind
                                                          (:rune #\*)
                                                          (:glyph-stone #\?)
                                                          (:id-scroll #\!)
                                                          (t #\*)))
                                       :label (or label (case kind
                                                          (:rune "rune")
                                                          (:glyph-stone "glyph stone")
                                                          (:id-scroll "scroll of identify")
                                                          (t "item")))))))

(defun world-items (w)
  "Return list of (eid tile item-comp) for all alive items on the floor."
  (let ((ew (world-ecs w)))
    (loop for eid in (ecs:entities-with ew :pos :item)
          collect (list eid
                        (pos-tile (ecs:get-component ew eid :pos))
                        (ecs:get-component ew eid :item)))))

(defun items-at (w tile)
  "Return list of (eid item-comp) located at TILE."
  (let ((ew (world-ecs w)))
    (loop for eid in (ecs:entities-with ew :pos :item)
          when (= tile (pos-tile (ecs:get-component ew eid :pos)))
            collect (list eid (ecs:get-component ew eid :item)))))

(defun rune-pos (w)
  (let* ((ew (world-ecs w))
         (eid (ecs:entity-by-tag ew :rune)))
    (when (and eid (ecs:entity-alive-p ew eid))
      (pos-tile (ecs:get-component ew eid :pos)))))

(defun loc (w who)
  (if (numberp who)
      who
      (let* ((ew (world-ecs w))
             (eid (actor-eid w who)))
        (pos-tile (ecs:get-component ew eid :pos)))))

(defun set-loc (w who tile)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (setf (pos-tile (ecs:get-component ew eid :pos)) tile)))

(defun hp (w who)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (health-hp (ecs:get-component ew eid :health))))

(defun max-hp (w who)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (health-max-hp (ecs:get-component ew eid :health))))

(defun set-hp (w who value)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (setf (health-hp (ecs:get-component ew eid :health)) value)))

(defun damp-of (w who)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (status-damp (ecs:get-component ew eid :status))))

(defun set-damp (w who value)
  (let* ((ew (world-ecs w))
         (eid (actor-eid w who)))
    (setf (status-damp (ecs:get-component ew eid :status)) value)))

(defun alive (w who) (plusp (hp w who)))
(defun tile (w p) (char (getf w :map) p))
(defun set-tile (w p ch)
  (let ((m (copy-seq (getf w :map))))
    (setf (char m p) ch (getf w :map) m)
    ch))
(defun wall (w p) (eql (tile w p) #\#))
(defun water (w p) (eql (tile w p) #\~))
(defun column-of (p) (mod p *width*))
(defun row-of (p) (floor p *width*))
(defun spot (p) (fmt "~a~d" (string (char "ABCDEFGHIJKLMNO" (column-of p))) (1+ (row-of p))))
(defun title-of (who)
  (case who (:mage "Mage") (:witch "Witch") (:troll "Troll") (t (spot who))))

(defun occupant (w p)
  (let ((ew (world-ecs w)))
    (dolist (eid (ecs:entities-with ew :pos :health :actor))
      (when (and (plusp (health-hp (ecs:get-component ew eid :health)))
                 (= p (pos-tile (ecs:get-component ew eid :pos))))
        (return-from occupant (actor-tag (ecs:get-component ew eid :actor)))))))

(defun neighbours (p)
  (list (1- p) (1+ p) (- p *width*) (+ p *width*)))

(defun wet (w ref)
  (or (water w (loc w ref))
      (and (not (numberp ref)) (plusp (damp-of w ref)))))

(defun conducts (w p)
  (or (find (tile w p) "~=")
      (let ((id (occupant w p))) (and id (wet w id)))))

(defun component (w p)
  "Take one snapshot of the current path. An insulating origin gets a local hit."
  (let ((seen (list p)) (front (when (conducts w p) (list p))))
    (loop while front do
      (dolist (q (neighbours (pop front)))
        (when (and (not (member q seen)) (conducts w q))
          (push q seen) (push q front))))
    (nreverse seen)))

(defun linked (w a b)
  (let ((p (loc w a)))
    (and (conducts w p) (member (loc w b) (component w p)))))

;; Dynamically scoped to a primitive invocation. Consequences such as HIT,
;; FALL and picking up an item retain the same origin, even deep in helpers.
(defvar *cause* nil)
(defvar *used-glyphs* nil)

(defun note (w kind cells text &optional (stamp (getf w :time)))
  (push (list stamp kind cells text *cause*) (getf w :events)))

(defun collect-items-at (w dest)
  "Collect any ECS items on DEST when the mage steps or blinks onto it."
  (let ((ew (world-ecs w)))
    (dolist (pair (items-at w dest))
      (destructuring-bind (eid icomp) pair
        (case (item-kind icomp)
          (:rune
           (ecs:destroy-entity ew eid)
           (setf (getf w :rune) nil)
           (note w :gold (list dest) "You pocket the rune. Reach the stairs."))
          (:glyph-stone
           (ecs:destroy-entity ew eid)
           (let* ((alias (item-payload icomp))
                  (g (glyph-entry (getf w :glyphs) alias)))
             (when g
               (setf (getf g :discovered) t)
               (note w :gold (list dest)
                     (fmt "You glean unknown glyph ~a (~a, ~d mp). Cast it to study, or [I] Identify."
                          (getf g :alias)
                          (if (eq (getf g :shape) :surface) "surface" "creature")
                          (getf g :mana))))))
          (:id-scroll
           (ecs:destroy-entity ew eid)
           (incf (getf w :id-scrolls))
           (note w :gold (list dest)
                 "You pick up a Scroll of Identify (!). Press I to decode an unknown glyph.")))))))

(defun move-body (w who dest)
  (let ((from (loc w who)))
    (when (water w from) (set-damp w who 2))
    (set-loc w who dest)
    (when (eq who :mage)
      (collect-items-at w dest))))

(defun damage (w who amount)
  (let ((new-hp (max 0 (- (hp w who) amount))))
    (set-hp w who new-hp)
    (unless (plusp new-hp)
      (note w :fall (list (loc w who)) (fmt "~a falls." (title-of who))))))

(defun heal (w who amount)
  (let* ((cur (hp w who))
         (cap (max-hp w who))
         (gain (max 0 (min amount (- cap cur)))))
    (when (plusp gain) (set-hp w who (+ cur gain)))
    gain))

(defun shove (w caster who)
  (let* ((p (loc w who)) (origin (loc w caster))
         (x (- (column-of p) (column-of origin)))
         (y (- (row-of p) (row-of origin)))
         (dest (+ p (if (>= (abs x) (abs y)) (signum x) (* *width* (signum y))))))
    (cond ((eq who caster)
           (note w :push (list p) (fmt "~a braces against the push." (title-of who))))
          ((or (wall w dest) (occupant w dest))
           (note w :hit (list p dest) (fmt "~a hits an obstacle for 1." (title-of who)))
           (damage w who 1))
          (t
           (move-body w who dest)
           (note w :push (list p dest) (fmt "~a to ~a~a." (title-of who) (spot dest)
                                            (if (water w dest) " in the water" "")))))))

(defun yank (w caster who)
  "Pull WHO one square toward CASTER along the dominant axis."
  (let* ((p (loc w who)) (origin (loc w caster))
         (x (- (column-of origin) (column-of p)))
         (y (- (row-of origin) (row-of p)))
         (dest (+ p (if (>= (abs x) (abs y)) (signum x) (* *width* (signum y))))))
    (cond ((eq who caster)
           (note w :push (list p) (fmt "~a steadies their stance." (title-of who))))
          ((or (wall w dest) (occupant w dest))
           (note w :hit (list p dest) (fmt "~a slams an obstacle for 1." (title-of who)))
           (damage w who 1))
          (t
           (move-body w who dest)
           (note w :push (list p dest) (fmt "~a pulled to ~a~a." (title-of who) (spot dest)
                                            (if (water w dest) " in the water" "")))))))

(defun drench (w ref)
  "Soak a body (damp for 3 beats) or pool water on a dry floor tile."
  (let ((p (loc w ref)))
    (if (numberp ref)
        (let ((who (occupant w p)))
          (when who (set-damp w who 3))
          (cond ((eql (tile w p) #\.)
                 (set-tile w p #\~)
                 (note w :spark (list p) (fmt "Water pools at ~a." (spot p))))
                (who
                 (note w :spark (list p) (fmt "~a is drenched." (title-of who))))
                (t
                 (note w :spark (list p) (fmt "Water splashes at ~a." (spot p))))))
        (progn
          (set-damp w ref 3)
          (note w :spark (list p) (fmt "~a is drenched." (title-of ref)))))))

(defun drain (w caster who)
  "Siphon 2 HP from another living creature and restore up to 2 HP to CASTER."
  (cond ((eq who caster)
         (note w :form (list (loc w caster)) (fmt "~a cannot siphon themself." (title-of caster))))
        (t
         (let ((p (loc w who)))
           (note w :hit (list p) (fmt "~a siphons 2 from ~a." (title-of caster) (title-of who)))
           (damage w who 2)
           (let ((gained (heal w caster 2)))
             (when (plusp gained)
               (note w :gold (list (loc w caster))
                     (fmt "~a mends ~d HP." (title-of caster) gained))))))))

(defun strike (w ref)
  (let* ((cells (component w (loc w ref)))
         (victims (remove-if-not (lambda (who) (and (alive w who) (member (loc w who) cells)))
                                 *bodies*)))
    (note w :spark cells (if (cdr cells) (fmt "Lightning runs through ~d tiles." (length cells))
                            (fmt "Spark at ~a." (spot (car cells)))))
    (dolist (who victims)
      (let ((loss (if (wet w who) 5 2)))
        (note w :hit (list (loc w who))
              (fmt "~a takes ~d~a." (title-of who) loss (if (= loss 5) " while wet" "")))
        (damage w who loss)))))

(defun blink (w caster p)
  (let ((from (loc w caster)))
    (cond ((occupant w p) (note w :blink (list p) (fmt "~a is still occupied." (spot p))))
          (t (move-body w caster p)
             (note w :blink (list from p) (fmt "~a blinks to ~a." (title-of caster) (spot p)))))))

(defun resolve-verb-op (w op)
  "Resolve OP (base verb, identified keyword, or unidentified glyph alias) -> (values real-op cost alias-if-unid)."
  (let ((base (assoc op *base-verbs* :test #'equal)))
    (when base
      (return-from resolve-verb-op (values op (second base) nil))))
  (let ((g (find-glyph-by-word (getf w :glyphs) op)))
    (if g
        (values (getf g :keyword) (getf g :mana) (unless (getf g :identified) (getf g :alias)))
        (let ((v (assoc op *verbs* :test #'equal)))
          (values op (if v (second v) 1) nil)))))

(defun release-spell (w tree caster target)
  "Interpret checked data. Captured bodies retain identity. AT observes the current floor.
Return (values paid-mana used-unidentified-aliases)."
  (let ((paid 0)
        (*used-glyphs* nil))
    (labels ((ref (x env)
               (cond ((consp x) (loc w (ref (second x) env)))
                     ((equal x "self") caster)
                     ((equal x "target") target)
                     (t (cdr (assoc x env :test #'equal)))))
             (test (x env)
               (let ((a (ref (second x) env)))
                 (if (equal (car x) "wet?") (wet w a) (linked w a (ref (third x) env)))))
             (run (x env path)
               (let ((op (first x)) (a (second x)))
                 (cond
                   ((equal op "do") (loop for e in (cdr x) for i from 1 do (run e env (cons i path))))
                   ((equal op "twice") (run a env (cons 1 path)) (run a env (cons 1 path)))
                   ((equal op "if")
                    (let ((yes (test a env)))
                      (note w :form nil (fmt "~a ~a." (first a) (if yes "yes" "no")))
                      (run (if yes (third x) (fourth x)) env (cons (if yes 2 3) path))))
                   ((equal op "let")
                    (let* ((pair (first a)) (value (ref (second pair) env)))
                      (note w :form nil (fmt "Keep ~a = ~a." (first pair) (title-of value)))
                      (run (third x) (acons (first pair) value env) (cons 2 path))))
                   (t
                    (multiple-value-bind (real-op cost unid-alias) (resolve-verb-op w op)
                      (let ((item (ref a env))
                            (*cause* (list (1+ (length (getf w :events))) caster (reverse path) x)))
                        (incf paid cost)
                        (when (and unid-alias (eq caster :mage))
                          (pushnew unid-alias *used-glyphs* :test #'equal))
                        (cond ((and (symbolp item) (not (alive w item)))
                               (note w :form nil "The target is gone."))
                              ((equal real-op "push")   (shove w caster item))
                              ((equal real-op "spark")  (strike w item))
                              ((equal real-op "blink")  (blink w caster item))
                              ((equal real-op "soak")   (drench w item))
                              ((equal real-op "pull")   (yank w caster item))
                              ((equal real-op "siphon") (drain w caster item))))))))))
      (run tree nil nil))
    (values paid (nreverse *used-glyphs*))))
