;;;; CONS session layer: owns a 3-floor connected run (or single-room study),
;;;; 4-slot personal Grimoire, veiled previews for unidentified glyphs, and observations.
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
           :session-seed
           :session-newly-identified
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
  (seed 17)           ; deterministic run seed for glyph randomization
  (world nil)         ; current cons.cellar ECS-backed world plist
  (total-beats 0)     ; cumulative beats across the run
  (grimoire nil)      ; list of 4 slots, each NIL or (:slot i :name s :source s)
  (history nil))      ; reversed list of submitted commands

(defun make-empty-grimoire ()
  (make-list *grimoire-limit* :initial-element nil))

(defun make-session (&key (mode :run) (room 0) (seed 17))
  "Start a fresh CONS run (:RUN starts at Floor 1/3 with seeded unidentified glyphs)."
  (let* ((start-floor (if (eq mode :run) 0 (mod room *floor-count*)))
         (glyphs (when (eq mode :run) (game:make-run-glyphs seed))))
    (make-cons-session
     :mode mode
     :floor start-floor
     :seed seed
     :world (game:new-game start-floor :glyphs glyphs :id-scrolls 0
                           :spawn-drops-p (eq mode :run))
     :total-beats 0
     :grimoire (make-empty-grimoire)
     :history nil)))

(defun clone-session (s)
  (make-cons-session
   :mode (cons-session-mode s)
   :floor (cons-session-floor s)
   :seed (cons-session-seed s)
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
(defun session-seed (s) (cons-session-seed s))
(defun session-newly-identified (s) (getf (cons-session-world s) :newly-identified))

(defun descend-world (prev-world next-floor)
  "Carry HP, scroll fate, learned vocabulary, glyphs, and ID scrolls strictly; refresh mana to 8."
  (let* ((next (game:new-game next-floor
                              :glyphs (copy-tree (getf prev-world :glyphs))
                              :id-scrolls (or (getf prev-world :id-scrolls) 0)
                              :spawn-drops-p t))
         (mage-hp (game:hp prev-world :mage))
         (mage-pos (game:loc next :mage)))
    (game:set-hp next :mage mage-hp)
    (setf (getf next :mana) 8
          (getf next :paper) (getf prev-world :paper)
          (getf next :learned) (getf prev-world :learned)
          (getf next :events)
          (list (list 0 :gold (list mage-pos)
                      (format nil "Descended to Floor ~d/~d: ~a. HP ~d/10, mana restored."
                              (1+ next-floor) *floor-count* (getf next :name) mage-hp)
                      nil)))
    next))

(defun apply-identifications-to-grimoire (s pairs)
  "When unidentified glyphs crystallize into keywords, update every saved Grimoire slot."
  (dolist (pair pairs)
    (destructuring-bind (alias . kw) pair
      (dolist (entry (cons-session-grimoire s))
        (when entry
          (setf (getf entry :source)
                (game:rewrite-spell-alias (getf entry :source) alias kw)))))))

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
       (when (getf after :newly-identified)
         (apply-identifications-to-grimoire next (getf after :newly-identified)))
       (if (and (eq (cons-session-mode next) :run)
                (eq (getf after :result) :won)
                (< (cons-session-floor next) (1- *floor-count*)))
           (let ((new-floor (1+ (cons-session-floor next))))
             (setf (cons-session-floor next) new-floor
                   (cons-session-world next) (descend-world after new-floor)))
           (setf (cons-session-world next) after))
       (values next nil)))))

(defun preview (s command)
  "Return (values preview-session error veiled-p) without mutating S.
Spells using an unidentified glyph are veiled in preview so experimentation carries real stakes."
  (let ((w (cons-session-world s))
        (cmd (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) (or command "")))))
    (when (and (plusp (length cmd)) (eql #\( (char cmd 0)))
      (let ((plan (game:plan-spell cmd (getf w :learned) (getf w :glyphs))))
        (when (getf plan :veiled)
          (return-from preview
            (values nil
                    (format nil "Preview veiled: ~{~a~^, ~} unidentified. Cast live to study or press [I] to Identify."
                            (getf plan :veiled-glyphs))
                    t))))))
  (multiple-value-bind (next err) (step-session s command)
    (values next err nil)))

(defun submit (s command)
  "Return (values next-session error) without mutating S."
  (step-session s command))

(defun sanitize-name (name)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or name "")))
         (clean (remove-if-not (lambda (c) (<= 32 (char-code c) 126)) trimmed)))
    (if (> (length clean) 18) (subseq clean 0 18) clean)))

(defun save-spell (s slot name source)
  "Validate SOURCE under the run's current vocabulary & glyphs and save into SLOT (1..4)."
  (unless (and (integerp slot) (<= 1 slot *grimoire-limit*))
    (return-from save-spell (values s "Choose grimoire slot 1 through 4.")))
  (let* ((w (cons-session-world s))
         (clean-name (sanitize-name name))
         (clean-src (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) (or source ""))))
         (plan (game:plan-spell clean-src (getf w :learned) (getf w :glyphs))))
    (when (zerop (length clean-name))
      (return-from save-spell (values s "Give the spell a short name first.")))
    (when (getf plan :error)
      (return-from save-spell (values s (getf plan :error))))
    (let ((next (clone-session s)))
      (setf (nth (1- slot) (cons-session-grimoire next))
            (list :slot slot :name clean-name :source clean-src))
      (values next nil))))

(defun delete-spell (s slot)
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

(defun spell-vocabulary (learned-p &optional glyphs)
  "Portable reference of words & glyphs currently known to the mage."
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
     '(("twice" "x2" "Repeat form; re-tests each visit")))
   (loop for g in (game:discovered-glyphs glyphs)
         collect (if (getf g :identified)
                     (list (getf g :keyword)
                           (format nil "~d mp" (getf g :mana))
                           (getf g :summary))
                     (list (getf g :alias)
                           (format nil "~d mp ? ~d/~d" (getf g :mana) (getf g :uses) (getf g :needed))
                           (or (getf g :notes)
                               (format nil "Unknown ~a glyph — cast or [I] ID"
                                       (if (eq (getf g :shape) :surface) "surface" "creature"))))))))

(defun observe (s)
  "Client-agnostic snapshot of the current run state."
  (let ((w (cons-session-world s)))
    (list :mode (cons-session-mode s)
          :floor (cons-session-floor s)
          :floor-count *floor-count*
          :seed (cons-session-seed s)
          :total-beats (cons-session-total-beats s)
          :world w
          :description (game:describe-room w)
          :grimoire (cons-session-grimoire s)
          :glyphs (getf w :glyphs)
          :id-scrolls (or (getf w :id-scrolls) 0)
          :vocabulary (spell-vocabulary (getf w :learned) (getf w :glyphs)))))
