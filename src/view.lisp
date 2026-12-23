(in-package :cons.cellar)

(defun top-item-at (w p)
  "Return the highest-priority item component at P (rune > glyph-stone > id-scroll)."
  (let ((pairs (items-at w p)))
    (when pairs
      (or (second (find :rune pairs :key (lambda (x) (item-kind (second x)))))
          (second (find :glyph-stone pairs :key (lambda (x) (item-kind (second x)))))
          (second (first pairs))))))

(defun cell-character (w p &optional (body (occupant w p)))
  "The same printable ASCII character in every client. A body covers an item."
  (case body
    (:mage #\@) (:troll #\T) (:witch #\W)
    (t (let ((it (top-item-at w p)))
         (if it (item-glyph it) (tile w p))))))

(defun describe-cell (w p)
  "Read a stack of ASCII marks from the visible body down through items to the floor."
  (let* ((body (occupant w p))
         (items (mapcar #'second (items-at w p)))
         (floor (tile w p))
         (material (case floor
                     (#\. "floor") (#\# "wall") (#\~ "water") (#\= "copper") (#\> "stairs"))))
    (fmt "~a  ~a~{~a~}~a ~a" (spot p)
         (if body (fmt "~a ~a / " (string (cell-character w p body)) (title-of body)) "")
         (mapcar (lambda (it) (fmt "~a ~a / " (string (item-glyph it)) (item-label it))) items)
         (string floor) material)))

(defun describe-room (w)
  "Return a portable list of current observations and threats for any client."
  (let ((rp (rune-pos w)))
    (list
     (case (getf w :result)
       (:won "Escaped with the rune")
       (:lost "The cellar takes another name")
       (t (if rp (fmt "Take the rune at ~a, then reach the stairs." (spot rp))
              "Rune in hand. Reach the stairs.")))
     (case (witch-phase w)
       (:dead "Silent")
       (:chant "Begins a chant")
       (:release "Releases this beat")
       (:listen "Rewrites long spells")
       (:rest "Catching her breath"))
     (cond ((not (alive w :troll)) "Fallen")
           ((evenp (getf w :time)) "Watches")
           ((member (loc w :mage) (neighbours (loc w :troll))) "Bites for 2")
           (t "Closes in"))
     (mapcar (lambda (id) (list (spot (loc w id)) (if (wet w id) "wet" "dry"))) *bodies*)
     (when (getf w :chant) *hex*))))
