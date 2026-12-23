(load "cellar.lisp")
(in-package :cons.cellar)

(defparameter *keys* (member "--keys" sb-ext:*posix-argv* :test #'equal))
(defun paint (color s)
  (if *keys* (fmt "~c[~am~a~c[0m" #\Escape color s #\Escape) (string s)))
(defun gold (s) (paint "1;33" s))
(defun cut (s n)
  (if (<= (length s) n) s (concatenate 'string (subseq s 0 (- n 3)) "...")))

(defun glyph (w p)
  (case (occupant w p)
    (:mage (paint "1;97;45" "@")) (:troll (paint "1;91" "T")) (:witch (paint "1;95" "W"))
    (t (cond ((eql p (getf w :rune)) (gold "λ"))
             ((eql (tile w p) #\>) (gold ">"))
             ((wall w p) (paint 90 "#"))
             ((water w p) (paint 96 "~"))
             ((eql (tile w p) #\=) (paint 33 "="))
             (t (paint 90 "·"))))))

(defun summary (w)
  (with-output-to-string (out)
    (dolist (event (getf w :events)) (write-string (fourth event) out) (write-char #\Space out))))

(defun lines-of (s)
  (loop while (> (length s) 0)
        for k = (if (<= (length s) 74) (length s)
                    (or (position #\Space s :end 74 :from-end t) 74))
        collect (subseq s 0 k)
        do (setf s (string-left-trim " " (subseq s k)))))

(defun draw-terminal (w prepared message &optional preview)
  (let* ((v (describe-room w)) (target (getf w :aim))
         (side (list (fmt "T  Troll  ~d hp  ~a  ~a" (hp w :troll) (if (wet w :troll) "wet" "dry") (third v))
                     (fmt "W  Witch  ~d hp  ~a  ~a" (hp w :witch) (if (wet w :witch) "wet" "dry") (second v))
                     (if (getf w :chant) (paint 95 *hex*) "")
                     (if (getf w :chant) (gold "[r] Rewrite target to self") "")
                     (if (getf w :paper) (gold "Scroll  (twice (push target))")
                         (if (getf w :learned) "Learned twice  [7] Push  [8] Spark" "Scroll spent"))
                     (if (getf w :paper) "[b] Burn it free    [l] Learn twice" "")
                     ""
                     "[1] Push   [2] Spark   [3] Push + spark"
                     "[4] Reverse  [5] If wet  [6] Swap in")))
    (when *keys* (format t "~c[H~c[2J" #\Escape #\Escape))
    (format t "  ~a  /  ~a   ~a    ~d hp   ~d mp   beat ~d~%"
            (gold "CONS") (getf w :name) (if preview (gold "PREVIEW") (if (wet w :mage) "wet" "dry"))
            (hp w :mage) (getf w :mana) (getf w :time))
    (format t "  ~a  ~a~%~%" (gold (first v))
            (cond ((not (playing w)) "") ((eq target :mage) (gold "[g] Walk there")) (t (fmt "Aim ~a [t]" (title-of target)))))
    (loop for y below 9 for info in side do
      (write-string "  ")
      (dotimes (x 15) (write-string (glyph w (+ x (* y *width*)))) (write-char #\Space))
      (format t "  ~a~%" info))
    (format t "  @ You   ~a Rune  > Stairs   ~~ Water   = Copper   # Wall~%~%" (gold "λ"))
    (format t "  ~a ~a~%" (gold "Ready") (cut prepared 62))
    (loop for line in (lines-of message) repeat 4 do (format t "  ~a~%" line))
    (format t "~%  WASD move / bump   . wait   ( write   Space cast   p preview   ? help~%")
    (format t "  x retry    n next layout    q quit~a~%" (if preview "    Preview only. Press any key to return." ""))
    (unless *keys* (write-string "> "))
    (finish-output)))

(defun help-screen ()
  (format t "~%  Steal the golden λ and escape through >. Walking costs one beat.~%
  WASD or arrows move. Walk into foes to hit for 1. Moving restores 1 mana.
  Wait with . for 2 mana. Aim with t. Enemies appear in red and violet.
  After both enemies fall, press g to walk to the rune or the stairs.
  Every second beat the troll moves or bites. Check the witch's next move.
  Rewrite her chant with r to substitute self for target. She can do the
  same if you start a long spell when she's listening. Each side acts once.
  Spark deals 2 dry or 5 wet. Water, copper and wet bodies conduct together.
  Push sends a body away from you. A blocked push hurts for 1.
  One scroll. Burn it now, or learn twice to repeat any expression.
  Three words per beat. Opponents act between beats. You release first.
  Pick 1-8 to cast, p then a key to preview, or start a spell with (.
  ~a~%
  (if (wet? target) (spark target) (push target))
  (let ((p (at target))) (do (push target) (blink p)))
  (if (linked? self target) (push target) (spark target))~%
  Enter in the editor prepares a spell. Space casts it. Esc cancels.~%"
          *hex*)
  (finish-output))

(defun get-key ()
  (let ((ch (read-char *standard-input* nil nil)))
    (cond ((null ch) "q")
          ((and (eql ch #\Escape) (listen))
           (let ((prefix (read-char)))
             (if (find prefix "[O")
                 (case (read-char *standard-input* nil nil)
                   (#\A "w") (#\B "s") (#\C "d") (#\D "a") (t ""))
                 "")))
          (t (string (char-downcase ch))))))

(defun enter-form ()
  (let ((s "("))
    (loop
      (format t "~c[2K~c  > ~a_" #\Escape #\Return (subseq s (max 0 (- (length s) 66))))
      (finish-output)
      (let ((ch (read-char *standard-input* nil nil)))
        (cond ((or (null ch) (eql ch #\Escape)) (return nil))
              ((member ch '(#\Return #\Newline)) (return s))
              ((member (char-code ch) '(8 127)) (when (> (length s) 1) (setf s (subseq s 0 (1- (length s))))))
              ((and (< (length s) 640) (<= 32 (char-code ch) 126))
               (setf s (concatenate 'string s (string (char-downcase ch))))))))))

(defun command-for (w key prepared)
  (let ((n (and (= 1 (length key)) (digit-char-p (char key 0)))))
    (cond ((and n (plusp n)) (or (second (nth (1- n) (incantations (getf w :learned)))) key))
          ((or (equal key " ") (equal key "") (equal key (string #\Newline))) prepared)
          (t key))))

(defun play-terminal ()
  (let* ((w (new-game)) (prepared *hex*) (initial "Try 3 for push then spark. Use p then 4 to preview the reverse.")
         (message initial))
    (loop
      (draw-terminal w prepared message)
      (let ((key (if *keys* (get-key) (read-line *standard-input* nil "q"))))
        (cond
          ((equal key "q") (return))
          ((equal key "?") (help-screen) (when *keys* (get-key)))
          ((or (equal key "x") (equal key "n"))
           (setf w (new-game (mod (+ (getf w :room) (if (equal key "n") 1 0)) (length *rooms*)))
                 prepared *hex* message initial))
          ((and *keys* (equal key "("))
           (let ((src (enter-form)))
             (when src
               (let* ((plan (plan-spell src (getf w :learned))) (err (getf plan :error)))
                 (unless err (setf prepared src))
                 (setf message (or err (fmt "~d beats, up to ~d mana. Space to cast."
                                             (getf plan :beats) (getf plan :mana))))))))
          ((or (equal key "p") (and (> (length key) 2) (equal (subseq key 0 2) "p ")))
           (let* ((choice (if *keys* (progn (write-string "  Preview which move? ") (finish-output) (get-key))
                              (if (> (length key) 2) (subseq key 2) "")))
                  (cmd (command-for w choice prepared)) (future (act w cmd)))
             (draw-terminal future cmd (or (getf future :error) (summary future)) t)
             (when *keys* (get-key))))
          (t
           (let* ((cmd (command-for w key prepared)) (out (act w cmd)))
             (when (and (not (getf out :error)) (plusp (length cmd)) (eql (char cmd 0) #\())
               (setf prepared cmd))
             (setf w out message (or (getf out :error) (summary out))))))))))

(play-terminal)
