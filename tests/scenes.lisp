;;;; Additional renderer checks. Use the actual turn, including the witch's response.
(load "src/scene.lisp")
(in-package :cons.cellar)

(defun packet-at (packet page pos channel)
  (elt (first packet) (+ (* 540 page) (* 4 pos) channel)))

(defun lit-cells (packet page)
  (loop for p below 135 when (plusp (packet-at packet page p 1)) collect p))

(defun check-branch (packet page start cells)
  (check (equal (sort (copy-list cells) #'<) (lit-cells packet page)))
  (check (= (packet-at packet page start 1) 1))
  (let ((edges 0))
    (dolist (p cells)
      (loop for q in (neighbours p) for id from 0 for opposite in '(1 0 3 2)
            when (logbitp id (packet-at packet page p 0)) do
              (incf edges)
              (check (member q cells))
              (check (logbitp opposite (packet-at packet page q 0)))
              (check (= 1 (abs (- (packet-at packet page q 1) (packet-at packet page p 1)))))))
    (check (= edges (* 2 (1- (length cells)))))))

(let* ((room (new-game)) (w (act room *hex*)) (before (copy-tree w))
       (both (scene w)) (mine (scene w 4)) (hers (scene w 10))
       (arcs (remove-if-not (lambda (e) (eq :spark (second e))) (getf w :events))))
  (check (equal (causes w) '((3 :mage (1) ("push" "target"))
                             (4 :mage (2) ("spark" "target"))
                             (9 :witch (1) ("push" "target"))
                             (10 :witch (2) ("spark" "target")))))
  (check (= 1 (fifth both)))
  (check (= 0 (fifth mine) (fifth hers)))
  (check (= 15 (length (third (first arcs)))))
  (check-branch both 1 66 (third (first arcs)))
  (check-branch both 2 61 '(61))
  (check-branch mine 1 66 (third (first arcs)))
  (check (not (lit-cells mine 2)))
  (check (not (lit-cells hers 1)))
  (check (= 2 (packet-at mine 1 66 2))) ; fallen troll
  (check (= 1 (packet-at mine 1 56 2))) ; hit witch
  (check (= 1 (packet-at hers 2 61 2))) ; hit mage
  (check (= 2 (packet-at both 1 65 3))) ; east
  (check (= 1 (packet-at both 2 62 3))) ; west
  (check (equal before w))
  (check (equal (new-game) room))
  (check (equal '(65) (lit-cells (scene (act room (spell 4))) 1))))
(let* ((w (act (new-game) "b")) (two (causes w)))
  (check (= 2 (length two)))
  (check (equal (cdar two) (cdr (second two))))
  (check (/= (caar two) (first (second two))))
  (check (not (equal (scene w (caar two)) (scene w (first (second two)))))))
(let* ((w (act (new-game 2) "t")) (swap (act w (spell 6))))
  (check (equal '((2 1) (2 2)) (mapcar #'third (remove :witch (causes swap) :key #'second))))
  (check (= -1 (fifth (scene swap))))
  (check (= 7 (packet-at (scene swap) 1 67 3)))
  (check (not (getf swap :rune))))
(let ((w (act (act (new-game) (spell 1)) "r")))
  (check (every (lambda (c) (and (eq (second c) :witch) (equal (second (fourth c)) "self")))
                (causes w))))
