;;;; The graphical clients share this portable projection. Nothing here
;;;; decides who can be hit or how a spell resolves.
(in-package :cons.cellar)
(export '(scene causes))

(defun causes (w)
  "In execution order, return (first-event-id caster path form) for each invocation."
  (loop for e in (getf w :events) for i from 1
        when (eql (car (fifth e)) i) collect (fifth e)))

(defun trace-arcs (cells data offset)
  "Build a short, connected drawing tree over the recorded discharge.
R = edge flags (left/right/up/down), G = wave distance + 1, including the origin."
  (let ((layer (list (first cells))) (remaining (cdr cells)) (distance 1))
    (loop while layer do
      (let ((next nil))
        (dolist (p layer)
          (let ((i (+ offset (* p 4))))
            (setf (aref data (1+ i)) distance)
            (loop for q in (neighbours p)
                  for flag in '(1 2 4 8) for back in '(2 1 8 4)
                  when (member q remaining) do
                    (setf remaining (remove q remaining))
                    (push q next)
                    (setf (aref data i) (logior (aref data i) flag))
                    (let ((j (+ offset (* q 4))))
                      (setf (aref data j) (logior (aref data j) back))))))
        (incf distance)
        (setf layer (nreverse next))))))

(defun paint-event (e packet)
  (let* ((kind (second e)) (cells (third e)) (cause (fifth e))
         (offset (if (eq (second cause) :witch) 1080 540)))
    (when cells
      (let ((i (+ offset (* (first cells) 4))))
        (case kind
          (:spark (trace-arcs cells packet offset))
          (:hit (setf (aref packet (+ i 2)) 1))
          (:fall (setf (aref packet (+ i 2)) 2))
          (:push
           (setf (aref packet (+ i 3))
                 (if (second cells)
                     (1+ (position (second cells) (neighbours (first cells)))) 5)))
          (:blink
           (setf (aref packet (+ i 3)) 6)
           (when (second cells) (setf (aref packet (+ offset 3 (* (second cells) 4))) 7))))))))

(defun scene (w &optional (focus 0))
  "Return the texture bytes, three light positions and the order of the two casters.
The first 15x9 page is floor, glyph, flags, material adjacency. Pages two and
three contain separate traces for the mage and witch. FOCUS selects a cause
by first-event id, or zero for the entire exchange."
  (let ((data (make-array 1620 :initial-element 0)) (first nil) (both nil))
    (dotimes (p 135)
      (let* ((i (* p 4)) (c (tile w p)) (id (occupant w p))
             (floor (position c ".#~=>")) (rune (eql p (getf w :rune))))
        (setf (aref data i) floor
              (aref data (+ i 1)) (case id (:mage 6) (:troll 7) (:witch 8) (t (if rune 5 floor)))
              (aref data (+ i 2)) (+ (if (and id (eq id (getf w :aim)) (not (eq id :mage))) 1 0)
                                     (if (and id (wet w id)) 2 0) (if rune 4 0)
                                     (if (and (eq id :witch) (getf w :chant)) 8 0))
              (aref data (+ i 3))
              (loop for q in (neighbours p) for flag in '(1 2 4 8)
                    when (and (<= 0 q 134) (= 1 (+ (abs (- (column-of p) (column-of q)))
                                                  (abs (- (row-of p) (row-of q)))))
                              (eql c (tile w q))) sum flag))))
    (dolist (e (getf w :events))
      (when (and (fifth e) (or (zerop focus) (eql focus (car (fifth e)))))
        (let ((caster (second (fifth e))))
          (unless first (setf first caster))
          (unless (eq first caster) (setf both t)))
        (paint-event e data)))
    (list (coerce data 'list)
          (if (alive w :mage) (loc w :mage) -1)
          (if (alive w :witch) (loc w :witch) -1)
          (or (getf w :rune) -1)
          (cond ((not both) 0) ((eq first :mage) 1) (t -1)))))
