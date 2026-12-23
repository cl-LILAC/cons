(in-package :cons.cellar)

;; A place is an index into the immutable floor. A body is a keyword.
;; Every simulation takes ownership of a fresh copy of the handful of bodies.
(defparameter *width* 15)
(defparameter *bodies* '(:mage :troll :witch))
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

(defun make-body (pos hp) (list :pos pos :hp hp :damp 0))
(defun loc (w who) (if (numberp who) who (getf (getf w who) :pos)))
(defun hp (w who) (getf (getf w who) :hp))
(defun alive (w who) (plusp (hp w who)))
(defun tile (w p) (char (getf w :map) p))
(defun wall (w p) (eql (tile w p) #\#))
(defun water (w p) (eql (tile w p) #\~))
(defun column-of (p) (mod p *width*))
(defun row-of (p) (floor p *width*))
(defun spot (p) (fmt "~a~d" (string (char "ABCDEFGHIJKLMNO" (column-of p))) (1+ (row-of p))))
(defun title-of (who)
  (case who (:mage "Mage") (:witch "Witch") (:troll "Troll") (t (spot who))))

(defun occupant (w p)
  (find-if (lambda (id) (and (alive w id) (= p (loc w id)))) *bodies*))

(defun neighbours (p)
  (list (1- p) (1+ p) (- p *width*) (+ p *width*)))

(defun wet (w ref)
  (or (water w (loc w ref))
      (and (not (numberp ref)) (plusp (getf (getf w ref) :damp)))))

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
;; FALL and picking up a rune retain the same origin, even deep in helpers.
(defvar *cause* nil)

(defun note (w kind cells text &optional (stamp (getf w :time)))
  (push (list stamp kind cells text *cause*) (getf w :events)))

(defun move-body (w who dest)
  (let ((body (getf w who)) (from (loc w who)))
    (when (water w from) (setf (getf body :damp) 2))
    (setf (getf body :pos) dest)
    (when (and (eq who :mage) (eql dest (getf w :rune)))
      (setf (getf w :rune) nil)
      (note w :gold (list dest) "You pocket the rune. Reach the stairs."))))

(defun damage (w who amount)
  (let ((body (getf w who)))
    (setf (getf body :hp) (max 0 (- (hp w who) amount)))
    (unless (alive w who)
      (note w :fall (list (loc w who)) (fmt "~a falls." (title-of who))))))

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

(defun release-spell (w tree caster target)
  "Interpret checked data. Captured bodies retain identity. AT observes the current floor.
Return the cost of the effects actually invoked, even for a failed shove or blink."
  (let ((paid 0))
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
                    ;; One-based event index disambiguates repeated visits to
                    ;; one path (TWICE). Paths index the actual, possibly rewritten tree.
                    (let ((item (ref a env))
                          (*cause* (list (1+ (length (getf w :events))) caster (reverse path) x)))
                      (incf paid (second (assoc op *verbs* :test #'equal)))
                      (cond ((and (symbolp item) (not (alive w item)))
                             (note w :form nil "The target is gone."))
                            ((equal op "push") (shove w caster item))
                            ((equal op "spark") (strike w item))
                            ((equal op "blink") (blink w caster item)))))))))
      (run tree nil nil))
    paid))
