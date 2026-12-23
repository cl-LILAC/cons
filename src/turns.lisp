(in-package :cons.cellar)

(defparameter *directions* '(("a" -1) ("d" 1) ("w" -15) ("s" 15)))

(defun new-game (&optional (number 0))
  "Start a deterministic room. Numbers 0 through 2 deal three different floors."
  (destructuring-bind (name rows mage troll witch rune) (nth (mod number (length *rooms*)) *rooms*)
    (list :name name :room number :map (apply #'concatenate 'string rows)
          :mage (make-body mage 10) :troll (make-body troll 5) :witch (make-body witch 6)
          :time 0 :mana 8 :rune rune :aim :troll :paper t :learned nil
          :result :playing :chant nil :events nil :error nil)))

(defun playing (w) (eq (getf w :result) :playing))
(defun witch-phase (w)
  (cond ((not (alive w :witch)) :dead)
        ((getf w :chant) :release)
        (t (nth (mod (getf w :time) 4) '(:chant :release :listen :rest)))))

(defun next-enemy (w)
  (or (find-if (lambda (who) (and (alive w who) (not (eq who (getf w :aim))))) '(:troll :witch))
      (find-if (lambda (who) (alive w who)) '(:troll :witch))
      :mage))

(defun finish-check (w)
  (unless (alive w :witch) (setf (getf w :chant) nil))
  (unless (alive w (getf w :aim)) (setf (getf w :aim) (next-enemy w)))
  (cond ((not (alive w :mage)) (setf (getf w :result) :lost))
        ((and (not (getf w :rune)) (eql (tile w (loc w :mage)) #\>))
         (setf (getf w :result) :won))))

(defun next-step (w start goal)
  "Search in layers from GOAL to find the first step out of START."
  (let* ((layer (list goal)) (seen layer))
    (loop while layer do
      (let ((next nil))
        (dolist (p layer)
          (dolist (q (neighbours p))
            (when (= q start) (return-from next-step p))
            (unless (or (member q seen) (wall w q) (occupant w q))
              (push q next) (push q seen))))
        (setf layer (nreverse next))))))

(defun troll-turn (w)
  (when (and (alive w :troll) (oddp (getf w :time)))
    (let ((p (next-step w (loc w :troll) (loc w :mage))))
      (cond ((null p) nil)
            ((= p (loc w :mage))
             (note w :hit (list p) "The troll bites you for 2.")
             (damage w :mage 2))
            (t (note w :walk (list (loc w :troll) p) (fmt "Troll steps to ~a." (spot p)))
               (move-body w :troll p))))))

(defun rewrite-chant (tree)
  "Both opponents can substitute the speaker for every target in a pending tree."
  (subst "self" "target" tree :test #'equal))

(defun witch-turn (w unfinished)
  (case (witch-phase w)
    (:chant
     (setf (getf w :chant) (getf (plan-spell *hex*) :tree))
     (note w :witch nil "Witch begins a chant. Rewrite it next beat."))
    (:release
     (note w :witch nil "Witch releases her spell.")
     (release-spell w (getf w :chant) :witch :mage)
     (setf (getf w :chant) nil))
    (:listen
     (when unfinished
       (let ((rewritten (rewrite-chant unfinished)))
         (unless (equal rewritten unfinished)
           (note w :witch nil "Witch changes your target to self.")
           (setf unfinished rewritten))))))
  unfinished)

(defun regain (w amount) (setf (getf w :mana) (min 8 (+ amount (getf w :mana)))))

(defun walk (w step)
  (let* ((from (loc w :mage)) (to (+ from step)) (foe (occupant w to)))
    (when (wall w to) (refuse "Stone wall. No time passed."))
    (cond (foe
           (note w :hit (list to) (fmt "You strike the ~a for 1." (if (eq foe :troll) "troll" "witch")))
           (damage w foe 1))
          (t
           (move-body w :mage to)
           (note w :walk (list from to)
                 (if (and (eql (tile w to) #\>) (getf w :rune))
                     "The stairs need the golden rune."
                     (fmt "You step to ~a~a." (spot to) (if (water w to) " in water" ""))))))
    (regain w 1)))

(defun mundane (w cmd)
  (let ((direction (assoc cmd *directions* :test #'equal)))
    (cond
      (direction (walk w (second direction)))
      ((equal cmd ".") (regain w 2) (note w :rest nil "You catch your breath."))
      ((equal cmd "l")
       (unless (getf w :paper) (refuse "The paper is gone."))
       (setf (getf w :paper) nil (getf w :learned) t)
       (note w :gold nil "You learn twice. The scroll turns to dust."))
      ((equal cmd "r")
       (unless (getf w :chant) (refuse "Wait for an unfinished chant to rewrite."))
       (setf (getf w :chant) (rewrite-chant (getf w :chant)))
       (note w :gold nil "You replace target with self in her chant."))
      (t (refuse "Move with WASD or try (push target).")))))

(defun prepare-action (w cmd)
  (let ((burn (equal cmd "b")))
    (when (and burn (not (getf w :paper))) (refuse "The paper is gone."))
    (when (and burn (eq (getf w :aim) :mage)) (refuse "There is no enemy left to shove."))
    (when (or burn (and (plusp (length cmd)) (eql #\( (char cmd 0))))
      (let ((plan (if burn (plan-spell *scroll* t) (plan-spell cmd (getf w :learned)))))
        (when (getf plan :error) (throw 'invalid plan))
        (when (and (eq (getf w :aim) :mage)
                   (not (equal (getf plan :tree) (rewrite-chant (getf plan :tree)))))
          (refuse "No enemies left. Find the rune and stairs."))
        (cond (burn
               (setf (getf w :paper) nil (getf plan :beats) 1)
               (note w :gold nil "The scroll burns. Both pushes are free."))
              ((> (getf plan :mana) (getf w :mana))
               (refuse "Need ~d mana. Walk for 1 or wait for 2." (getf plan :mana))))
        plan))))

(defun advance (w cmd)
  ;; A long chant commits the speaker. Opponents move after each beat.
  ;; At release the original target identity survives any automatic re-aim.
  (let* ((plan (prepare-action w cmd)) (tree (getf plan :tree))
         (aim (getf w :aim)) (beats (or (getf plan :beats) 1)))
    (dotimes (i beats)
      (let ((last (= (1+ i) beats)))
        (cond ((null tree) (mundane w cmd))
              (last
               (let ((paid (release-spell w tree :mage aim)))
                 (unless (equal cmd "b") (decf (getf w :mana) paid))))
              (t (note w :form nil (fmt "You chant, beat ~d of ~d." (1+ i) beats))))
        (finish-check w)
        (when (playing w)
          (let ((pending (witch-turn w (unless last tree))))
            (when pending (setf tree pending)))
          (finish-check w))
        (when (playing w) (troll-turn w) (finish-check w))
        (dolist (who *bodies*)
          (let ((body (getf w who)))
            (when (plusp (getf body :damp)) (decf (getf body :damp)))))
        (incf (getf w :time))
        (unless (playing w) (return)))))
  (setf (getf w :events) (nreverse (getf w :events)))
  w)

(defun walk-to-goal (w)
  "Walk through a cleared room, paying for each step. Stop on the rune or stairs."
  (when (or (alive w :witch) (alive w :troll))
    (refuse "The room is still dangerous. Take one step at a time."))
  (let* ((goal (or (getf w :rune) (position #\> (getf w :map))))
         (start (loc w :mage))
         (before (getf w :time)))
    (loop while (and (playing w) (/= (loc w :mage) goal)) do
      (let* ((from (loc w :mage)) (to (next-step w from goal)))
        (unless to (refuse "No open path."))
        (setf (getf w :events) nil)
        (advance w (first (find (- to from) *directions* :key #'second)))))
    (setf (getf w :events) nil)
    (let ((steps (- (getf w :time) before)))
      (note w :walk (list start goal)
            (fmt "You walk ~d ~a to the ~a." steps (if (= steps 1) "step" "steps")
                 (if (playing w) "rune" "stairs"))
            (1- (getf w :time))))
    w))

(defun act (original command)
  "Return a new state without touching ORIGINAL. Discard it for an exact preview.
Commands are wasd, . wait, t aim, l learn, b burn, r rewrite, g walk safely, or a spell.
Invalid input reports :ERROR without consuming a turn."
  (let* ((w (copy-tree original))
         (result
           (catch 'invalid
             (unless (and (stringp command) (<= (length command) 640))
               (refuse "Enter up to 640 characters."))
             (unless (playing w) (refuse "This run is over. Deal another room."))
             (setf (getf w :error) nil (getf w :events) nil)
             (let ((cmd (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) command))))
               (cond ((equal cmd "t") (setf (getf w :aim) (next-enemy w)) w)
                     ((equal cmd "g") (walk-to-goal w))
                     (t (advance w cmd)))))))
    (if (getf result :error)
        (let ((unchanged (copy-list original)))
          (setf (getf unchanged :error) (getf result :error) (getf unchanged :events) nil)
          unchanged)
        result)))
