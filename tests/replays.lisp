;; Write line-oriented reference results for tests/browser.cjs.
(load "cellar.lisp")
(load "src/scene.lisp")
(in-package :cons.cellar)

(defun snapshot (w)
  (let ((v (describe-room w)))
    (list (getf w :time) (getf w :mana) (or (getf w :rune) "-")
          (getf w :aim) (getf w :result) (if (getf w :paper) 1 0) (if (getf w :learned) 1 0)
          (first v) (second v) (third v) (or (fifth v) "-")
          (loop for id in *bodies* append (list (hp w id) (loc w id) (if (wet w id) 1 0)))
          (or (getf w :error) "-")
          (mapcar #'fourth (getf w :events)))))

(defvar *packets*)
(defun emit (stream command w)
  ;; Compare the whole texture, individual selections and light positions,
  ;; including casts with repeated or rewritten subexpressions.
  (dolist (id (cons 0 (mapcar #'first (causes w))))
    (destructuring-bind (pixels mage witch rune lead) (scene w id)
      (dolist (n (list id mage witch rune lead)) (write-byte (1+ n) *packets*))
      (write-sequence (coerce pixels '(simple-array (unsigned-byte 8) (*))) *packets*)))
  (destructuring-bind (time mana rune aim result paper learned goal witch troll chant bodies err events)
      (snapshot w)
    (format stream "~a|~d|~d|~a|~(~a~)|~(~a~)|~d|~d|~a|~a|~a|~a|~{~a,~}|~a|~{~a~^ / ~}~%"
            command time mana rune aim result paper learned goal witch troll chant bodies err events)))

(with-open-file (*packets* "build/scenes.bin" :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
 (with-open-file (out "build/replays.txt" :direction :output :if-exists :supersede)
  (let* ((source (mapcar #'second (incantations t)))
         (cmds (append '("t" "a" "w" "s" "d" "." "l" "b" "r" "d" "w") source
                       '("(twice (if (wet? target) (spark target) (push target)))"
                         "(if (linked? self target) (push target) (spark target))"
                         "(let ((p (at target))) (do (push target) (spark p)))"
                         "(do (spark target) (spark target) (spark target))"
                         "(let ((p (at target))) (do (push target) (blink p) (push target)))"
                         "(push (at target))" "(if (wet? self) (spork self) (spark target))"
                         "(push #.(exit))" "(let ((r self)) (do (push target) (spark r)))"
                         "(spark" "(do (push target))" "((push target))" "(PUSH TARGET)")))
         (seed 181))
    (labels ((replay (room actions)
               (let ((w (new-game room)))
                 (emit out (fmt "@~d" room) w)
                 (dolist (cmd actions) (setf w (act w cmd)) (emit out cmd w))))
             (commands (keys)
               (loop for k across keys collect (if (digit-char-p k)
                                                 (nth (1- (digit-char-p k)) source) (string k))))
             (random-cmd ()
               (setf seed (mod (+ 12345 (* seed 1103515245)) 2147483648))
               (nth (mod (ash seed -8) (length cmds)) cmds)))
      (replay 0 (commands "1rl8dddddddddddwww"))
      (replay 0 (commands "1rl8gg"))
      (replay 2 (commands "t6bwrdddrwwddd"))
      (replay 1 (commands "3ldd8ddw2ddddddwwddd"))
      (replay 2 (commands "t6ddrddwdddwwddd"))
      (dotimes (n 75)
        (replay (mod n 3) (loop repeat 24 collect (random-cmd))))))))
