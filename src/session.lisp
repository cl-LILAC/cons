;;;; CONS session layer: owns a 3-floor connected run (or single-room study),
;;;; 4-slot personal Grimoire, previews, and clean client-facing observations.
(defpackage :cons.session
  (:use :cl)
  (:local-nicknames (:game :cons.cellar))
  (:export :make-session
           :clone-session
           :session-mode
           :session-floor
           :session-floor-count
           :session-world
           :session-total-beats
           :session-grimoire
           :session-history
           :session-result
           :observe
           :preview
           :submit
           :save-spell
           :delete-spell
           :grimoire-entry
           :grimoire-slots
           :recall-spell
           :spell-vocabulary))
(in-package :cons.session)

(defparameter *floor-count* 3)
(defparameter *grimoire-limit* 4)

(defstruct (cons-session (:copier nil))
  (mode :run)         ; :run (connected 3-floor descent) or :single (independent layout)
  (floor 0)           ; 0..2
  (world nil)         ; current cons.cellar world plist
  (total-beats 0)     ; cumulative beats across the run
  (grimoire nil)      ; list of 4 slots, each NIL or (:slot i :name s :source s)
  (history nil))      ; reversed list of submitted commands

(defun make-empty-grimoire ()
  (make-list *grimoire-limit* :initial-element nil))

(defun make-session (&key (mode :run) (room 0))
  "Start a fresh CONS run (:RUN starts at Floor 1/3; :SINGLE starts at ROOM)."
  (let ((start-floor (if (eq mode :run) 0 (mod room *floor-count*))))
    (make-cons-session
     :mode mode
     :floor start-floor
     :world (game:new-game start-floor)
     :total-beats 0
     :grimoire (make-empty-grimoire)
     :history nil)))

(defun clone-session (s)
  (make-cons-session
   :mode (cons-session-mode s)
   :floor (cons-session-floor s)
   :world (copy-tree (cons-session-world s))
   :total-beats (cons-session-total-beats s)
   :grimoire (copy-tree (cons-session-grimoire s))
   :history (copy-list (cons-session-history s))))

(defun session-mode (s) (cons-session-mode s))
(defun session-floor (s) (cons-session-floor s))
(defun session-floor-count () *floor-count*)
(defun session-world (s) (cons-session-world s))
(defun session-total-beats (s) (cons-session-total-beats s))
(defun session-grimoire (s) (cons-session-grimoire s))
(defun session-history (s) (reverse (cons-session-history s)))
(defun session-result (s) (getf (cons-session-world s) :result))

(defun descend-world (prev-world next-floor)
  "Carry HP, scroll fate, and learned vocabulary strictly; refresh mana to 8 at stairs."
  (let* ((next (game:new-game next-floor))
         (mage-hp (getf (getf prev-world :mage) :hp))
         (mage-pos (getf (getf next :mage) :pos)))
    (setf (getf (getf next :mage) :hp) mage-hp
          (getf next :mana) 8
          (getf next :paper) (getf prev-world :paper)
          (getf next :learned) (getf prev-world :learned)
          (getf next :events)
          (list (list 0 :gold (list mage-pos)
                      (format nil "Descended to Floor ~d/~d: ~a. HP ~d/10, mana restored."
                              (1+ next-floor) *floor-count* (getf next :name) mage-hp)
                      nil)))
    next))

(defun step-session (s command)
  "Purely advance a copy of S by COMMAND. Auto-descends between floors in :RUN mode."
  (let* ((next (clone-session s))
         (before (cons-session-world next))
         (after (game:act before command)))
    (cond
      ((getf after :error)
       (setf (cons-session-world next) after)
       (values next (getf after :error)))
      (t
       (let ((delta (max 0 (- (getf after :time) (getf before :time)))))
         (incf (cons-session-total-beats next) delta))
       (push command (cons-session-history next))
       (if (and (eq (cons-session-mode next) :run)
                (eq (getf after :result) :won)
                (< (cons-session-floor next) (1- *floor-count*)))
           (let ((new-floor (1+ (cons-session-floor next))))
             (setf (cons-session-floor next) new-floor
                   (cons-session-world next) (descend-world after new-floor)))
           (setf (cons-session-world next) after))
       (values next nil)))))

(defun preview (s command)
  "Return a fresh preview session without mutating S."
  (step-session s command))

(defun submit (s command)
  "Return (values next-session error) without mutating S."
  (step-session s command))

(defun sanitize-name (name)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or name "")))
         (clean (remove-if-not (lambda (c) (<= 32 (char-code c) 126)) trimmed)))
    (if (> (length clean) 18) (subseq clean 0 18) clean)))

(defun save-spell (s slot name source)
  "Validate SOURCE under the run's current vocabulary and save into grimoire SLOT (1..4).
Returns (values updated-session error). Does not mutate S or consume a beat."
  (unless (and (integerp slot) (<= 1 slot *grimoire-limit*))
    (return-from save-spell (values s "Choose grimoire slot 1 through 4.")))
  (let* ((clean-name (sanitize-name name))
         (clean-src (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) (or source ""))))
         (learned (getf (cons-session-world s) :learned))
         (plan (game:plan-spell clean-src learned)))
    (when (zerop (length clean-name))
      (return-from save-spell (values s "Give the spell a short name first.")))
    (when (getf plan :error)
      (return-from save-spell (values s (getf plan :error))))
    (let ((next (clone-session s)))
      (setf (nth (1- slot) (cons-session-grimoire next))
            (list :slot slot :name clean-name :source clean-src))
      (values next nil))))

(defun delete-spell (s slot)
  "Clear grimoire SLOT (1..4) in a fresh copy of S."
  (if (and (integerp slot) (<= 1 slot *grimoire-limit*))
      (let ((next (clone-session s)))
        (setf (nth (1- slot) (cons-session-grimoire next)) nil)
        next)
      s))

(defun grimoire-entry (s slot)
  (when (and (integerp slot) (<= 1 slot *grimoire-limit*))
    (nth (1- slot) (cons-session-grimoire s))))

(defun grimoire-slots (s)
  (cons-session-grimoire s))

(defun recall-spell (s slot)
  "Return (values source-copy name) for SLOT, or NIL if empty."
  (let ((entry (grimoire-entry s slot)))
    (when entry
      (values (copy-seq (getf entry :source)) (getf entry :name)))))

(defun spell-vocabulary (learned-p)
  "Portable reference of words known to the mage right now."
  (append
   '(("push"    "1 mp" "Shove body 1 tile; wall hit = 1 dmg")
     ("spark"   "3 mp" "2 dmg dry, 5 wet; arcs via ~ = wet")
     ("blink"   "2 mp" "Move caster to an empty place")
     ("wet?"    "0 mp" "Test if body or tile is wet")
     ("linked?" "0 mp" "Test if two refs share a circuit")
     ("at"      "0 mp" "Current tile of a creature")
     ("do"      "seq"  "Run 2+ effects in order")
     ("if"      "cond" "Test, then run one branch")
     ("let"     "bind" "Remember 1 body or place"))
   (when learned-p
     '(("twice" "x2" "Repeat form; re-tests each visit")))))

(defun observe (s)
  "Client-agnostic snapshot of the current run state."
  (let ((w (cons-session-world s)))
    (list :mode (cons-session-mode s)
          :floor (cons-session-floor s)
          :floor-count *floor-count*
          :total-beats (cons-session-total-beats s)
          :world w
          :description (game:describe-room w)
          :grimoire (cons-session-grimoire s)
          :vocabulary (spell-vocabulary (getf w :learned)))))
