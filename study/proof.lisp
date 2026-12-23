(load "study/bootstrap.lisp")
(in-package :cons.light)
(defun save-program (path source)
  (with-open-file (s path :direction :output :if-exists :supersede)
    (write-string source s)))
(save-program "build/lamps.frag" (lamps))
(save-program "build/letters.frag" (letters))
(with-open-file (out "build/glyphs.rgba" :direction :output :if-exists :supersede
                     :element-type '(unsigned-byte 8))
  (write-sequence (type-sheet) out))
(defun check-text (bytes w)
  "Read back the unlit room. Every interior dot must match the terminal.
Leave the outermost row and column free for aim brackets and wet marks."
  (let ((packet (coerce (first (cons.cellar:scene w)) 'vector)) (font (type-sheet)))
    (dotimes (p 135)
      (let ((code (aref packet (+ 1 (* p 4)))))
        (loop for v from 1 to 14 do
          (loop for u from 1 to 10
                for tx = (+ (* 12 (mod code 16)) u)
                for ty = (+ (* 16 (floor code 16)) v)
                for x = (+ 183 (* 40 (mod p 15)) (* 3 u))
                for y = (+ 73 (* 48 (floor p 15)) (* 3 v))
                for i = (* 4 (+ x (* 960 y)))
                for dot = (plusp (aref font (* 4 (+ tx (* 192 ty)))))
                for drawn = (> (max (aref bytes i) (aref bytes (1+ i)) (aref bytes (+ 2 i))) 64)
                do (assert (eql dot drawn) () "Unlit ~c at cell ~d, dot ~d/~d" (code-char code) p u v)))))))

(defun picture (v name room &key (time 2.5) (power 0.0) (focus 0) (light 1.0) (plate 0.0))
  (stage v room focus)
  (let* ((target (render-frame v time :plate plate :strength light :power power :phase 5.0))
         (pixels (egl:egl-readback-target-octets target 960 576)))
    (assert (and pixels (= (length pixels) (* 4 960 576))))
    (when (zerop light) (check-text pixels room))
    (with-open-file (s (format nil "build/~a.rgba" name) :direction :output :if-exists :supersede
                       :element-type '(unsigned-byte 8))
      (write-sequence pixels s))))
(let* ((v (open-lantern))
       (room (cons.cellar:new-game))
       (spark (cons.cellar:act room "(do (push target) (spark target))")))
  (unwind-protect
       (progn
         ;; The Canvas client uses a pair of static exposures. Take the
         ;; background from the bare one wherever a body or item moves.
         (dotimes (i 3)
           (let ((w (cons.cellar:new-game i)))
             (dolist (id '(:mage :troll :witch)) (setf (getf (getf w id) :hp) 0))
             (setf (getf w :rune) nil)
             (picture v (format nil "ink~d" i) w)
             (picture v (format nil "bare~d" i) w :plate 1.0)))
         (picture v "cellar" room)
         (picture v "copper" (cons.cellar:new-game 1))
         (picture v "crossing" (cons.cellar:new-game 2))
         (picture v "arcs" spark :power 1.0)
         (picture v "reverse" (cons.cellar:act room "(do (spark target) (push target))") :power 1.0)
         (picture v "plain" room :light 0.0)
         (picture v "witch" spark :power 1.0 :focus 10)
         (picture v "mage" spark :power 1.0 :focus 4))
    (close-lantern v)))
