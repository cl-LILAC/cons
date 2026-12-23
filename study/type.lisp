;;;; Original terminal strikes for the cellar. A cell is 12 by 16 dots.
;;;; Code points are texture addresses, with sixteen characters per row.
(in-package :cons.light)

(defparameter *strikes*
  '((#\#  "...##..##."
          "...##..##."
          "...##..##."
          "##########"
          "##########"
          "..##..##.."
          "..##..##.."
          "##########"
          "##########"
          ".##..##..."
          ".##..##..."
          ".##..##...")
    (#\@  "...####..."
          ".########."
          ".##....##."
          "##..##..##"
          "##.#..#.##"
          "##.#..#.##"
          "##.#..#.##"
          "##..######"
          ".##......."
          ".##......."
          "..#######."
          "...#####..")
    (#\T  "########"
          "########"
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##..."
          "...##...")
    (#\W  "##......##"
          "##......##"
          "##......##"
          "##......##"
          "##......##"
          "##..##..##"
          "##..##..##"
          "##..##..##"
          "##.####.##"
          ".###..###."
          ".###..###."
          ".##....##.")
    (#\*  "....##...."
          "#...##...#"
          "##..##..##"
          ".########."
          "...####..."
          "...####..."
          ".########."
          "##..##..##"
          "#...##...#"
          "....##....")
    (#\>  "###......."
          ".###......"
          "..###....."
          "...###...."
          "....####.."
          "......####"
          "......####"
          "....####.."
          "...###...."
          "..###....."
          ".###......"
          "###.......")
    (#\~  ".###....##"
          "#####...##"
          "##..##..##"
          "##...#####"
          "#.....###.")
    (#\=  "##########"
          "##########"
          ".........."
          ".........."
          "##########"
          "##########")
    (#\. "##" "##")
    (#\: "##" "##" ".." ".." ".." ".." "##" "##")
    (#\, ".##" ".##" ".#." "#..")))

(defun type-sheet ()
  "R is the exact glyph. G is a soft glow, confined to the cell."
  (let ((atlas (make-array (* 192 128 4) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for i from 3 below (length atlas) by 4 do (setf (aref atlas i) 255))
    (loop for (c . rows) in *strikes*
          for code = (char-code c)
          for left = (floor (- 12 (length (car rows))) 2)
          for top = (floor (- 16 (length rows)) 2)
          for bits = (loop for row in rows for y from top
                           append (loop for dot across row for x from left
                                        when (char= dot #\#) collect (cons x y)))
          do (assert (and (<= 32 code 126) (>= left 0) (>= top 0) bits
                          (every (lambda (r) (= (length r) (length (car rows)))) rows)))
             (dotimes (y 16)
               (dotimes (x 12)
                 (let* ((i (* 4 (+ (* 192 (+ (* 16 (floor code 16)) y))
                                   (* 12 (mod code 16)) x)))
                        (d (loop for (u . v) in bits
                                 minimize (+ (expt (- x u) 2) (expt (- y v) 2)))))
                   (when (zerop d) (setf (aref atlas i) 255))
                   (setf (aref atlas (1+ i)) (round (* 255 (exp (* -0.55 d)))))))))
    atlas))
