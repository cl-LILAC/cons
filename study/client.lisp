;;;; All-ASCII / Unicode native Generix client for CONS with GLisp lighting
;;;; and a full Grimoire / Structural+Text Spell-Bench overlay.
(defpackage :cons.generix
  (:use :cl :generix.protocol :generix.ui :generix.theme :generix.canvas)
  (:local-nicknames (:game :cons.cellar) (:sess :cons.session) (:ed :cons.editor)
                    (:light :cons.light) (:win :generix.windows)
                    (:session :generix.session) (:wm :generix.tier1))
  (:export :open-cellar))
(in-package :cons.generix)

;;; ---------------------------------------------------------------------------
;;; Palette (matches the GLisp dungeon ink so map and UI are one terminal)
;;; ---------------------------------------------------------------------------
(defconstant +col-bg+         #x070b12ff)
(defconstant +col-well+       #x0b111bff)
(defconstant +col-modal+      #x0d1522ff)
(defconstant +col-veil+       #x04070cd8)
(defconstant +col-border+     #x2c4054ff)
(defconstant +col-border-hi+  #x578caeff)
(defconstant +col-border-prv+ #x70d8ecff)
(defconstant +col-border-alt+ #xd96b9cff)
(defconstant +col-hover+      #x162436ff)
(defconstant +col-select+     #x21364dff)
(defconstant +col-select-wrm+ #x2a2319ff)
(defconstant +col-node-hi+    #x21445cff)
(defconstant +col-paren-hi+   #x365973ff)
(defconstant +col-ink+        #xdde7eeff)
(defconstant +col-dim+        #x7f96aaff)
(defconstant +col-faint+      #x3d5166ff)
(defconstant +col-gold+       #xffca78ff)
(defconstant +col-cyan+       #x82e2f2ff)
(defconstant +col-rose+       #xff95c6ff)
(defconstant +col-mint+       #xa5ef6eff)
(defconstant +col-coral+      #xff8b7bff)
(defconstant +col-violet+     #xd2adffff)

;;; Display list primitives (built on state change, drawn with 0 B alloc).
(defstruct draw-rect (x 0 :type fixnum) (y 0 :type fixnum) (w 0 :type fixnum) (h 0 :type fixnum)
           (rgba 0 :type (unsigned-byte 32)))
(defstruct draw-text (x 0 :type fixnum) (y 0 :type fixnum) (text "" :type string)
           (start 0 :type fixnum) (end 0 :type fixnum)
           (rgba 0 :type (unsigned-byte 32)) (font :mono))
(defstruct hit-box (x 0 :type fixnum) (y 0 :type fixnum) (w 0 :type fixnum) (h 0 :type fixnum)
           id action)

;;; ---------------------------------------------------------------------------
;;; Core View & App State
;;; ---------------------------------------------------------------------------
(defclass cons-screen (ui-node)
  ((run         :initform (sess:make-session :mode :run) :accessor run-now)
   (future      :initform nil :accessor future-run)
   (held        :initform nil :accessor held)
   (trace-idx   :initform 0   :accessor trace-index)
   (over-cell   :initform -1  :accessor over-cell)
   (hover-id    :initform nil :accessor hover-id)
   (strip-open  :initform t   :accessor strip-open-p)
   ;; Working spell & Grimoire / Spell-Bench state
   (spell-src   :initform "(do (push target) (spark target))" :accessor spell-src)
   (spell-label :initform "Undertow" :accessor spell-label)
   (grimoire-p  :initform nil :accessor grimoire-open-p)
   (edit-mode   :initform :structural :accessor edit-mode) ; :structural or :text
   (node-path   :initform nil :accessor node-path)
   (caret       :initform 0   :accessor caret-pos)
   (wrap-menu-p :initform nil :accessor wrap-menu-p)
   (naming-p    :initform nil :accessor naming-p)
   (name-slot   :initform 1   :accessor name-slot)
   (name-buf    :initform ""  :accessor name-buf)
   (edit-msg    :initform nil :accessor edit-msg)
   (last-err    :initform nil :accessor last-err)
   ;; GLisp renderer & frame timing
   (light       :initform nil :accessor lantern)
   (canvas      :initform nil :accessor print-canvas)
   (light-mode  :initform 0   :accessor light-mode)
   (due         :initform 0   :accessor due)
   (flash       :initform nil :accessor flash)
   (origin      :initform 0   :accessor origin)
   (epoch       :initform (get-internal-real-time) :reader epoch)
   ;; Cached layout & zero-alloc display lists
   (cell-w      :initform 8   :accessor cell-w)
   (line-h      :initform 17  :accessor line-h)
   (map-x       :initform 0   :accessor map-x)
   (map-y       :initform 0   :accessor map-y)
   (map-w       :initform 0   :accessor map-w)
   (map-h       :initform 0   :accessor map-h)
   (layout-w    :initform 0   :accessor layout-w)
   (layout-h    :initform 0   :accessor layout-h)
   (base-ops    :initform (make-array 256 :adjustable t :fill-pointer 0) :accessor base-ops)
   (modal-ops   :initform (make-array 256 :adjustable t :fill-pointer 0) :accessor modal-ops)
   (hits        :initform (make-array 64  :adjustable t :fill-pointer 0) :accessor hit-boxes))
  (:default-initargs :weight 1 :min-w 640 :min-h 420 :focusable-p t :id :screen))

(defclass cellar-app (ui-window-app)
  ((board :initform (make-instance 'cons-screen) :reader board))
  (:default-initargs :title "CONS"))

;;; ---------------------------------------------------------------------------
;;; Accessors & Helpers
;;; ---------------------------------------------------------------------------
(defun shown-run (v) (or (future-run v) (run-now v)))
(defun room-now (v) (sess:session-world (run-now v)))
(defun shown-world (v) (sess:session-world (shown-run v)))
(defun playing-p (w) (eq (getf w :result) :playing))
(defun body-hp (w actor) (game:hp w actor))
(defun stamp () (get-internal-real-time))
(defun seconds (a b) (/ (float (- a b)) internal-time-units-per-second))
(defun current-cause (v)
  (when (plusp (trace-index v))
    (nth (1- (trace-index v)) (game:causes (shown-world v)))))

(defun modal-visible-p (v)
  (and (grimoire-open-p v) (null (future-run v))))

(defun repeat-char (ch n)
  (make-string (max 0 n) :initial-element ch))

(defun clip-str (s max-chars)
  (if (<= (length s) max-chars)
      s
      (if (<= max-chars 1)
          (subseq s 0 (max 0 max-chars))
          (concatenate 'string (subseq s 0 (1- max-chars)) "…"))))

(defun gauge-bar (val max-val width)
  (let* ((filled (if (plusp max-val)
                     (max 0 (min width (round (* val width) max-val)))
                     0))
         (empty (- width filled)))
    (concatenate 'string (repeat-char #\█ filled) (repeat-char #\░ empty))))

(defun wrap-text (s max-chars max-lines)
  (let ((out nil) (rem (string-trim '(#\Space) (or s ""))))
    (loop while (and (plusp (length rem)) (< (length out) max-lines)) do
      (if (<= (length rem) max-chars)
          (progn (push rem out) (setf rem ""))
          (let* ((cut (or (position #\Space rem :end max-chars :from-end t) max-chars))
                 (line (subseq rem 0 cut)))
            (push line out)
            (setf rem (string-left-trim '(#\Space) (subseq rem cut))))))
    (nreverse out)))

(defun effect-label (cause)
  (destructuring-bind (id speaker path form) cause
    (declare (ignore id path))
    (format nil "~a ~a" (if (eq speaker :mage) "@" "W") (ed:format-spell-flat form))))

(defun report-text (v)
  (let* ((w (shown-world v)) (events (getf w :events)) (cause (current-cause v))
         (lines (if cause
                    (remove-if-not (lambda (e) (eql (first cause) (car (fifth e)))) events)
                    (remove-if-not (lambda (e) (member (second e) '(:hit :gold :fall :blink))) events))))
    (cond
      ((last-err v) (last-err v))
      ((not (playing-p w))
       (if (and (eq :won (getf w :result)) (eq :run (sess:session-mode (shown-run v))))
           (format nil "Escaped all 3 floors in ~d beats (~d HP left)!  [X] New run  [M] Single mode"
                   (sess:session-total-beats (shown-run v)) (body-hp w :mage))
           (format nil "~a in ~d beats.  [X] Retry  [N] Next layout"
                   (first (game:describe-room w)) (getf w :time))))
      ((null events) "Hold [Space] to preview.  [E] Grimoire & craft.  [Enter] Cast.  [V] Toggle strip.")
      (t (format nil "~{~a~^  ~}" (mapcar #'fourth (or lines events)))))))

(defun current-plan (v)
  (let ((w (room-now v)))
    (game:plan-spell (string-downcase (spell-src v)) (getf w :learned) (getf w :glyphs))))

(defun role-color (role)
  (case role
    (:verb  +col-cyan+)
    (:glyph +col-violet+)
    (:form  +col-violet+)
    (:test  +col-gold+)
    (:ref   +col-ink+)
    (:var   +col-mint+)
    (:paren +col-dim+)
    (t      +col-ink+)))

;;; ---------------------------------------------------------------------------
;;; GLisp Rendering
;;; ---------------------------------------------------------------------------
(defun paint-room (v &optional (now (stamp)))
  (when (and (lantern v) (print-canvas v))
    (let* ((moving (zerop (light-mode v))) (c (print-canvas v))
           (age (if (flash v) (seconds now (flash v)) 10.0))
           (time (if moving (mod (seconds now (epoch v)) 4096.0) 2.5))
           (trace (or (future-run v) (plusp (trace-index v)))))
      (light:render-frame (lantern v) time
        :strength (if (= (light-mode v) 2) 0.0 1.0) :hover (over-cell v)
        :power (cond (trace 1.0) (moving (max 0.0 (min 1.0 (/ (- 1.25 age) 0.48)))) (t 0.0))
        :phase (cond ((not moving) 5.0) (trace (/ (mod (seconds now (origin v)) 2.4) 0.15)) (t (/ age 0.065)))
        :sap (canvas-sap c) :stride (* 4 (canvas-width c)) :format :bgra-premul)
      (setf (due v) (+ now (round internal-time-units-per-second 30)))
      (ui-invalidate v))))

;;; ---------------------------------------------------------------------------
;;; Display-List Builders (Unicode Box-Drawing Terminal Chrome)
;;; ---------------------------------------------------------------------------
(defun push-rect (ops x y w h rgba)
  (when (and (plusp w) (plusp h))
    (vector-push-extend (make-draw-rect :x x :y y :w w :h h :rgba rgba) ops)))

(defun push-text (ops x y text rgba &key (font :mono) (start 0) end)
  (let ((e (or end (length text))))
    (when (< start e)
      (vector-push-extend
       (make-draw-text :x x :y y :text text :start start :end e :rgba rgba :font font)
       ops))))

(defun push-hit (v x y w h id action)
  (when (and (plusp w) (plusp h))
    (vector-push-extend (make-hit-box :x x :y y :w w :h h :id id :action action) (hit-boxes v))))

(defun push-box (ops cw lh x y w h title border-col &key (fill +col-well+) (title-col +col-gold+) footer (footer-col +col-dim+))
  "Draw a crisp Unicode box-drawing panel frame snapped cleanly to cell width and line height."
  (let* ((cols (max 4 (floor w cw)))
         (box-w (* cols cw))
         (rows (max 3 (floor h lh)))
         (box-h (* rows lh))
         (inner (max 2 (- cols 2)))
         (top-y y)
         (bot-y (+ y (* (1- rows) lh)))
         (bar-chars (repeat-char #\─ inner)))
    (push-rect ops (+ x (floor cw 2)) (+ y (floor lh 2))
               (max 0 (- box-w cw)) (max 0 (- box-h lh)) fill)
    ;; Top border
    (let* ((tstr (if (and title (plusp (length title)))
                     (let* ((label (clip-str (format nil " ~a " title) (max 2 (- inner 2))))
                            (rest (max 0 (- inner 1 (length label)))))
                       (format nil "┌─~a~a┐" label (repeat-char #\─ rest)))
                     (format nil "┌~a┐" bar-chars))))
      (push-text ops x top-y tstr border-col)
      (when (and title (plusp (length title)))
        (let ((label (clip-str (format nil " ~a " title) (max 2 (- inner 2)))))
          (push-text ops (+ x (* 2 cw)) top-y label title-col :font :mono-bold))))
    ;; Side verticals (exact row grid — zero vertical gaps!)
    (loop for r from 1 below (1- rows)
          for row-y = (+ top-y (* r lh)) do
      (push-text ops x row-y "│" border-col)
      (push-text ops (+ x (* (1- cols) cw)) row-y "│" border-col))
    ;; Bottom border
    (let ((bstr (if (and footer (plusp (length footer)))
                    (let* ((label (clip-str (format nil " ~a " footer) (max 2 (- inner 2))))
                           (rest (max 0 (- inner 1 (length label)))))
                      (format nil "└─~a~a┘" label (repeat-char #\─ rest)))
                    (format nil "└~a┘" bar-chars))))
      (push-text ops x bot-y bstr border-col)
      (when (and footer (plusp (length footer)))
        (let ((label (clip-str (format nil " ~a " footer) (max 2 (- inner 2)))))
          (push-text ops (+ x (* 2 cw)) bot-y label footer-col))))))

(defun push-divider (ops cw x y w title border-col &key (title-col +col-gold+))
  (let* ((cols (max 4 (floor w cw)))
         (inner (max 2 (- cols 2))))
    (if (and title (plusp (length title)))
        (let* ((label (clip-str (format nil " ~a " title) (max 2 (- inner 2))))
               (rest (max 0 (- inner 1 (length label)))))
          (push-text ops x y (format nil "├─~a~a┤" label (repeat-char #\─ rest)) border-col)
          (push-text ops (+ x (* 2 cw)) y label title-col :font :mono-bold))
        (push-text ops x y (format nil "├~a┤" (repeat-char #\─ inner)) border-col))))

(defun push-syntax-line (ops cw x y line max-chars &key (font :mono))
  (let ((clipped (clip-str line max-chars)))
    (dolist (tok (ed:tokenize-line clipped))
      (destructuring-bind (s e role) tok
        (unless (eq role :space)
          (push-text ops (+ x (* s cw)) y clipped (role-color role) :font font :start s :end e))))))

(defun push-button-chip (v ops cw lh x y text id action &key (fg +col-ink+) (active-p nil) (disabled-p nil) (bg nil))
  (let* ((bw (+ (* (length text) cw) 10))
         (bh (+ lh 2))
         (hov (and (not disabled-p) (equal (hover-id v) id)))
         (fill (cond (disabled-p nil)
                     (hov +col-hover+)
                     (active-p +col-select+)
                     (bg bg)))
         (col (cond (disabled-p +col-faint+)
                    (hov +col-gold+)
                    (t fg))))
    (when fill (push-rect ops x (1- y) bw bh fill))
    (push-text ops (+ x 5) y text col :font (if active-p :mono-bold :mono))
    (unless disabled-p (push-hit v x (1- y) bw bh id action))
    bw))

;;; ---------------------------------------------------------------------------
;;; Main Screen Display List
;;; ---------------------------------------------------------------------------
(defun rebuild-base (v w h)
  (let* ((ops (base-ops v))
         (cw (cell-w v))
         (lh (line-h v))
         (run (shown-run v))
         (now-run (run-now v))
         (world (sess:session-world run))
         (now-world (sess:session-world now-run))
         (active (playing-p now-world))
         (cleared (eq (getf now-world :aim) :mage))
         (desc (game:describe-room world))
         (pad 8)
         (hdr-h (+ lh 10))
         (ftr-h (+ lh 4))
         (body-y (+ pad hdr-h 6))
         (body-h (max 240 (- h body-y ftr-h pad)))
         (side-w (if (>= w 1040) 364 316))
         (side-cols (floor side-w cw))
         (side-x (- w pad side-w))
         (left-x pad)
         (left-w (max 300 (- side-x pad 8)))
         (left-cols (floor left-w cw))
         (strip-h (if (strip-open-p v) (* 4 lh) (+ lh 10)))
         (log-h (if (>= h 640) (* 5 lh) (* 4 lh)))
         (map-box-h (max 150 (- body-h strip-h log-h 12)))
         (strip-y (+ body-y map-box-h 6))
         (log-y (+ strip-y strip-h 6)))
    (setf (fill-pointer ops) 0)
    (unless (modal-visible-p v) (setf (fill-pointer (hit-boxes v)) 0))

    ;; 1. TOP HEADER BAR
    (let* ((hdr-col (if (future-run v) +col-border-prv+ +col-border+))
           (title-txt (if (future-run v) "◆ PREVIEW ◆" "(CONS)"))
           (title-col (if (future-run v) +col-cyan+ +col-gold+))
           (floor-txt (if (eq (sess:session-mode run) :run)
                          (format nil "Floor ~d/~d: ~a" (1+ (sess:session-floor run))
                                  (sess:session-floor-count) (getf world :name))
                          (format nil "Layout ~d: ~a" (1+ (getf world :room)) (getf world :name)))))
      (push-rect ops pad pad (- w (* 2 pad)) hdr-h +col-well+)
      (push-rect ops pad (+ pad hdr-h -1) (- w (* 2 pad)) 1 hdr-col)
      (let ((ty (+ pad 5)))
        (push-text ops (+ pad 10) ty title-txt title-col :font :mono-bold)
        (push-text ops (+ pad 10 (* (+ 2 (length title-txt)) cw)) ty "·" +col-faint+)
        (push-text ops (+ pad 10 (* (+ 4 (length title-txt)) cw)) ty
                   (clip-str floor-txt (max 12 (- (floor w cw) 58))) +col-ink+ :font :mono-bold)
        ;; Right-aligned header controls
        (let* ((m-lbl (if (eq (sess:session-mode now-run) :run) "[M] 3-Floor Run" "[M] Single Room"))
               (f-lbl (aref #("[F] Live" "[F] Still" "[F] Plain") (light-mode v)))
               (x-lbl "[X] Retry")
               (n-lbl (if (eq (sess:session-mode now-run) :run) "[N] Skip Floor" "[N] Next Room"))
               (rx (- w pad 6)))
          (dolist (spec (list (list n-lbl :hdr-next (lambda () (next-layout v)) +col-dim+)
                              (list x-lbl :hdr-retry (lambda () (retry-run v)) +col-dim+)
                              (list f-lbl :hdr-light (lambda () (cycle-light v)) +col-cyan+)
                              (list m-lbl :hdr-mode (lambda () (toggle-mode v)) +col-gold+)))
            (destructuring-bind (lbl id fn col) spec
              (let ((bw (+ (* (length lbl) cw) 10)))
                (decf rx (+ bw 4))
                (push-button-chip v ops cw lh rx ty lbl id fn :fg col)))))))

    ;; 2. GLISP MAP FRAME
    (let* ((map-border (cond ((future-run v) +col-border-prv+)
                             ((getf now-world :chant) +col-border-alt+)
                             (t +col-border+)))
           (map-title (format nil "MAP · ~a" (first desc)))
           (map-footer (if (minusp (over-cell v))
                           "@ You · * Rune · ? Glyph · ! ID · > Stairs · ~ Water · = Copper"
                           (game:describe-cell world (over-cell v)))))
      (push-box ops cw lh left-x body-y left-w map-box-h map-title map-border
                :fill +col-bg+ :title-col (if (future-run v) +col-cyan+ +col-gold+)
                :footer map-footer :footer-col (if (minusp (over-cell v)) +col-dim+ +col-cyan+))
      ;; Fit 15:9 GLisp dungeon strictly inside the snapped Unicode map border.
      (let* ((snapped-w (* left-cols cw))
             (snapped-h (* (max 3 (floor map-box-h lh)) lh))
             (ix (+ left-x cw 2))
             (iy (+ body-y lh 2))
             (iw (max 60 (- snapped-w (* 2 cw) 4)))
             (ih (max 36 (- snapped-h (* 2 lh) 4)))
             (scale (min (/ (float iw) 15.0) (/ (float ih) 9.0)))
             (bw (floor (* 15.0 scale)))
             (bh (floor (* 9.0 scale))))
        (setf (map-x v) (+ ix (floor (- iw bw) 2))
              (map-y v) (+ iy (floor (- ih bh) 2))
              (map-w v) bw
              (map-h v) bh)))

    ;; 3. TOGGLEABLE DOCKED SPELL STRIP
    (let* ((plan (current-plan v))
           (mana (getf plan :mana))
           (beats (getf plan :beats))
           (valid (and active mana (<= mana (getf now-world :mana))))
           (cost-str (cond (mana (format nil "~d mp · ~d beat~:p" mana beats))
                           (t "Invalid")))
           (name-tag (if (spell-label v) (format nil "▸ ~a" (spell-label v)) "▸ Custom spell")))
      (if (strip-open-p v)
          (progn
            (push-box ops cw lh left-x strip-y left-w strip-h
                      (format nil "SPELL · ~a (~a)" name-tag cost-str)
                      (if valid +col-border-hi+ +col-border+)
                      :title-col (if valid +col-cyan+ +col-coral+))
            ;; Hide toggle cleanly masks the top-right border line
            (let* ((hlbl "[V] Hide")
                   (hw (+ (* (length hlbl) cw) 10)))
              (push-button-chip v ops cw lh (- (+ left-x (* left-cols cw)) hw cw) strip-y hlbl :strip-toggle
                                (lambda () (toggle-strip v)) :fg +col-dim+ :bg +col-bg+))
            ;; Line 1: syntax-colored prepared spell
            (push-syntax-line ops cw (+ left-x (* 2 cw)) (+ strip-y lh 2)
                              (spell-src v) (max 16 (- left-cols 4)))
            ;; Line 2: clickable actions + error/status
            (let ((ax (+ left-x (* 2 cw)))
                  (ay (+ strip-y (* 2 lh) 4)))
              (incf ax (+ 6 (push-button-chip v ops cw lh ax ay "[E] Grimoire" :strip-edit
                                              (lambda () (open-grimoire v)) :fg +col-gold+ :bg #x152030ff)))
              (incf ax (+ 6 (push-button-chip v ops cw lh ax ay
                                              (if (future-run v) "[Space] Return" "[Space] Preview")
                                              :strip-peek (lambda () (toggle-preview v))
                                              :fg +col-cyan+ :active-p (not (null (future-run v)))
                                              :disabled-p (not (or (future-run v) valid)))))
              (incf ax (+ 6 (push-button-chip v ops cw lh ax ay "[Enter] Cast" :strip-cast
                                              (lambda () (cast-prepared v))
                                              :fg +col-mint+ :bg #x132722ff :disabled-p (not valid))))
              (let ((hint (cond ((getf plan :error) (getf plan :error))
                                ((and active (not valid)) "Need more mana (walk +1, wait +2)")
                                (t nil))))
                (when hint
                  (push-text ops (+ ax 8) ay
                             (clip-str hint (max 8 (floor (- (+ left-x left-w (- cw)) ax 10) cw)))
                             +col-coral+)))))
          ;; Collapsed compact 1-line strip
          (progn
            (push-rect ops left-x strip-y left-w strip-h +col-well+)
            (push-rect ops left-x strip-y left-w 1 +col-border+)
            (push-rect ops left-x (+ strip-y strip-h -1) left-w 1 +col-border+)
            (let ((cy (+ strip-y 4)))
              (push-text ops (+ left-x 10) cy
                         (clip-str (format nil "~a · ~a · ~a" name-tag cost-str (spell-src v))
                                   (max 16 (- left-cols 36)))
                         +col-cyan+)
              (let ((rx (- (+ left-x left-w) 6)))
                (dolist (spec (list (list "[Enter] Cast" :strip-cast (lambda () (cast-prepared v))
                                          +col-mint+ (not valid))
                                    (list "[E] Grimoire" :strip-edit (lambda () (open-grimoire v))
                                          +col-gold+ nil)
                                    (list "[V] Show" :strip-toggle (lambda () (toggle-strip v))
                                          +col-dim+ nil)))
                  (destructuring-bind (lbl id fn col dis) spec
                    (let ((bw (+ (* (length lbl) cw) 10)))
                      (decf rx (+ bw 4))
                      (push-button-chip v ops cw lh rx cy lbl id fn :fg col :disabled-p dis)))))))))

    ;; 4. LOG & TRACE BOX
    (let* ((causes (game:causes world))
           (ncauses (length causes))
           (cause (current-cause v))
           (trace-title (cond (cause (format nil "TRACE ~d/~d · ~a" (trace-index v) ncauses (effect-label cause)))
                              ((plusp ncauses) (format nil "TRACE · All ~d effect~:p" ncauses))
                              (t "COMBAT LOG"))))
      (push-box ops cw lh left-x log-y left-w log-h trace-title
                (if (plusp ncauses) +col-border-hi+ +col-border+)
                :title-col (if cause (if (eq (second cause) :mage) +col-cyan+ +col-rose+) +col-gold+))
      ;; Trace step buttons cleanly mask the top-right of log frame
      (let ((rx (- (+ left-x (* left-cols cw)) cw 2)))
        (when (and active cleared)
          (let ((bw (+ (* 8 cw) 10)))
            (decf rx (+ bw 4))
            (push-button-chip v ops cw lh rx log-y "[G] Walk" :log-walk
                              (lambda () (submit-cmd v "g")) :fg +col-gold+ :bg #x262015ff)))
        (when (plusp ncauses)
          (dolist (spec (list (list "[All]" :tr-all (lambda () (inspect-effect v 0)) (zerop (trace-index v)))
                              (list "[ ] ]" :tr-next (lambda () (inspect-effect v (1+ (trace-index v)))) nil)
                              (list "[ [ ]" :tr-prev (lambda () (inspect-effect v (1- (trace-index v)))) nil)))
            (destructuring-bind (lbl id fn act) spec
              (let ((bw (+ (* (length lbl) cw) 10)))
                (decf rx (+ bw 3))
                (push-button-chip v ops cw lh rx log-y lbl id fn :fg +col-cyan+ :active-p act :bg +col-bg+))))))
      ;; Row 1: clickable cause chips (up to 4) or hint
      (let ((cx (+ left-x (* 2 cw)))
            (cy (+ log-y lh 1)))
        (if (plusp ncauses)
            (loop for c in causes for i from 1 below 5 do
              (let* ((mine (eq (second c) :mage))
                     (lbl (clip-str (effect-label c) (max 10 (floor (- left-w 40) (* 4 cw)))))
                     (bw (push-button-chip v ops cw lh cx cy lbl (list :cause i)
                                           (let ((idx i))
                                             (lambda () (inspect-effect v (if (= idx (trace-index v)) 0 idx))))
                                           :fg (if mine +col-cyan+ +col-rose+)
                                           :active-p (= i (trace-index v)))))
                (incf cx (+ bw 6))))
            (push-text ops cx cy "Cyan traces are yours. Rose traces are the witch's." +col-dim+))
        ;; Report text (1–2 wrapped lines below)
        (let* ((max-lines (if (>= h 640) 2 1))
               (wrapped (wrap-text (report-text v) (max 20 (- left-cols 4)) max-lines))
               (ry (+ cy lh 2)))
          (dolist (line wrapped)
            (push-text ops (+ left-x (* 2 cw)) ry line
                       (if (last-err v) +col-coral+ +col-ink+))
            (incf ry lh)))))

    ;; 5. RIGHT SIDEBAR (Unified Terminal Column)
    (let* ((sx side-x)
           (sw side-w)
           (sc (- side-cols 4))
           (ix (+ sx (* 2 cw)))
           (y body-y)
           (m-hp (body-hp world :mage))
           (m-mp (getf world :mana))
           (m-cond (second (first (fourth desc)))))
      (push-box ops cw lh sx body-y sw body-h "MAGE" +col-border+)
      (incf y (+ lh 2))
      ;; HP & MP block gauges
      (let* ((hp-col (cond ((<= m-hp 3) +col-coral+) ((<= m-hp 6) +col-gold+) (t +col-mint+)))
             (hp-bar (gauge-bar m-hp 10 10))
             (mp-bar (gauge-bar m-mp 8 8)))
        (push-text ops ix y "HP " +col-dim+)
        (push-text ops (+ ix (* 3 cw)) y hp-bar hp-col)
        (push-text ops (+ ix (* 14 cw)) y (format nil "~2d/10" m-hp) hp-col :font :mono-bold)
        (push-text ops (+ ix (* 21 cw)) y (format nil "~a" m-cond)
                   (if (equal m-cond "wet") +col-cyan+ +col-dim+))
        (incf y lh)
        (push-text ops ix y "MP " +col-dim+)
        (push-text ops (+ ix (* 3 cw)) y mp-bar +col-cyan+)
        (push-text ops (+ ix (* 12 cw)) y (format nil "~d/8" m-mp) +col-cyan+ :font :mono-bold)
        (push-text ops (+ ix (* 17 cw)) y
                   (if (eq (sess:session-mode run) :run)
                       (format nil "Beat ~2,'0d · Run ~d" (getf world :time) (sess:session-total-beats run))
                       (format nil "Beat ~2,'0d" (getf world :time)))
                   +col-dim+)
        (incf y (+ lh 4)))

      ;; FOES section
      (push-divider ops cw sx y sw "FOES · [T] Aim" +col-border+)
      (incf y (+ lh 2))
      (loop for id in '(:troll :witch)
            for glyph in '("T" "W")
            for name in '("Troll" "Witch")
            for maxhp in '(5 6)
            for gcol in (list +col-mint+ +col-rose+)
            for intent in (list (third desc) (second desc))
            for cinfo in (cdr (fourth desc)) do
        (let* ((fhp (body-hp world id))
               (aimed (eq (getf world :aim) id))
               (alive-now (and active (plusp (body-hp now-world id))))
               (hov (and alive-now (equal (hover-id v) (list :foe id))))
               (row-h (+ (* 2 lh) 2)))
          (when (or aimed hov)
            (push-rect ops (+ sx cw) (- y 1) (- sw (* 2 cw)) row-h
                       (if hov +col-hover+ +col-select-wrm+)))
          (push-text ops ix y (if aimed "▸" " ") +col-gold+ :font :mono-bold)
          (push-text ops (+ ix (* 2 cw)) y glyph (if (plusp fhp) gcol +col-faint+) :font :mono-bold)
          (push-text ops (+ ix (* 4 cw)) y name (if (plusp fhp) +col-ink+ +col-faint+))
          (push-text ops (+ ix (* 11 cw)) y (gauge-bar fhp maxhp maxhp)
                     (if (plusp fhp) gcol +col-faint+))
          (push-text ops (+ ix (* 18 cw)) y (format nil "~d/~d ~a ~a" fhp maxhp (first cinfo) (second cinfo))
                     (if (equal (second cinfo) "wet") +col-cyan+ +col-dim+))
          (push-text ops (+ ix (* 2 cw)) (+ y lh) (clip-str intent (- sc 2))
                     (if (and (eq id :witch) (getf world :chant)) +col-rose+ +col-dim+))
          (when alive-now
            (push-hit v (+ sx cw) (- y 1) (- sw (* 2 cw)) row-h (list :foe id)
                      (let ((who id)) (lambda () (aim-at v who)))))
          (incf y (+ row-h 2))))
      ;; Witch pending chant warning + Rewrite/Wait actions
      (when (getf world :chant)
        (push-text ops ix y (clip-str (format nil "! ~a" (fifth desc)) sc) +col-rose+ :font :mono-bold)
        (incf y lh))
      (let ((ax ix))
        (incf ax (+ 8 (push-button-chip v ops cw lh ax y "[R] Rewrite" :act-rewrite
                                        (lambda () (submit-cmd v "r"))
                                        :fg +col-rose+ :bg #x2d1726ff
                                        :disabled-p (not (and active (getf now-world :chant))))))
        (push-button-chip v ops cw lh ax y "[.] Wait (+2 mp)" :act-wait
                          (lambda () (submit-cmd v ".")) :fg +col-ink+ :disabled-p (not active)))
      (incf y (+ lh 6))

      ;; SPELLBOOK (Built-in Incantations)
      (push-divider ops cw sx y sw "INCANTATIONS" +col-border+)
      (incf y (+ lh 2))
      (let* ((half (floor (- sw (* 3 cw)) 2))
             (items '(("1" "Push" 1) ("2" "Spark" 2)
                      ("3" "Undertow" 3) ("4" "Backwash" 4)
                      ("5" "Weather" 5) ("6" "Take place" 6)))
             (learned (getf now-world :learned))
             (all-items (if learned
                            (append items '(("7" "2× Push" 7) ("8" "2× Spark" 8)))
                            items)))
        (loop for tail on all-items by #'cddr do
          (let ((left-it (first tail)) (right-it (second tail)))
            (dolist (pair (list (list left-it ix) (list right-it (+ ix half cw))))
              (let ((it (first pair)) (px (second pair)))
                (when it
                  (destructuring-bind (k lbl idx) it
                    (let* ((txt (format nil "[~a] ~a" k lbl))
                           (sel (equal (spell-src v)
                                       (second (nth (1- idx) (game:incantations t))))))
                      (push-button-chip v ops cw lh px y txt (list :inc idx)
                                        (let ((n idx)) (lambda () (prepare-incantation v n)))
                                        :fg (if sel +col-gold+ +col-ink+) :active-p sel)))))))
          (incf y (+ lh 2))))
      (incf y 4)

      ;; GRIMOIRE (4 Named Personal Slots)
      (push-divider ops cw sx y sw "GRIMOIRE · [E] Craft" +col-border+)
      (incf y (+ lh 2))
      (loop for slot from 1 to 4
            for entry = (sess:grimoire-entry now-run slot) do
        (let* ((hov (equal (hover-id v) (list :grim slot)))
               (sel (and entry (equal (spell-src v) (getf entry :source)))))
          (when (or hov sel)
            (push-rect ops (+ sx cw) (- y 1) (- sw (* 2 cw)) (+ lh 1)
                       (if hov +col-hover+ +col-select+)))
          (if entry
              (let* ((plan (game:plan-spell (getf entry :source)
                                            (getf now-world :learned)
                                            (getf now-world :glyphs)))
                     (cost (if (getf plan :mana)
                               (format nil "~dmp ~db" (getf plan :mana) (getf plan :beats))
                               "err"))
                     (lbl (clip-str (getf entry :name) (max 8 (- sc 16)))))
                (push-text ops ix y (format nil "★ [F~d] ~a" slot lbl)
                           (if sel +col-gold+ +col-cyan+) :font (if sel :mono-bold :mono))
                (push-text ops (+ ix (* (- sc (length cost)) cw)) y cost +col-dim+)
                (push-hit v (+ sx cw) (- y 1) (- sw (* 2 cw)) (+ lh 1) (list :grim slot)
                          (let ((s slot)) (lambda () (prepare-grimoire-slot v s)))))
              (progn
                (push-text ops ix y (format nil "· [F~d] (empty — [E] to save)" slot) +col-faint+)
                (push-hit v (+ sx cw) (- y 1) (- sw (* 2 cw)) (+ lh 1) (list :grim slot)
                          (let ((s slot)) (lambda () (setf (name-slot v) s) (open-grimoire v)))))))
        (incf y (+ lh 1)))
      (incf y 4)

      ;; SCROLLS & GLYPHS section (at bottom if room remains)
      (when (< (+ y (* 3 lh)) (+ body-y body-h (- lh)))
        (push-divider ops cw sx y sw "SCROLLS & GLYPHS" +col-border+)
        (incf y (+ lh 2))
        (let* ((paper (getf now-world :paper))
               (learned (getf now-world :learned))
               (id-cnt (or (getf now-world :id-scrolls) 0))
               (disc (game:discovered-glyphs (getf now-world :glyphs)))
               (unid (game:unidentified-glyphs (getf now-world :glyphs))))
          (push-text ops ix y
                     (cond (paper "(twice (push target))")
                           (learned "Learned: (twice ...)")
                           (t "Scroll spent"))
                     (if paper +col-gold+ (if learned +col-violet+ +col-dim+)))
          (incf y (+ lh 2))
          (let ((ax ix))
            (incf ax (+ 6 (push-button-chip v ops cw lh ax y "[B] Burn" :act-burn
                                            (lambda () (submit-cmd v "b"))
                                            :fg +col-gold+ :bg #x261f12ff
                                            :disabled-p (not (and active paper (not cleared))))))
            (incf ax (+ 6 (push-button-chip v ops cw lh ax y "[L] Study" :act-study
                                            (lambda () (submit-cmd v "l"))
                                            :fg +col-violet+ :bg #x22172eff
                                            :disabled-p (not (and active paper)))))
            (push-button-chip v ops cw lh ax y (format nil "[I] ID (~d)" id-cnt) :act-id
                              (lambda () (submit-cmd v "i"))
                              :fg +col-cyan+ :bg #x122630ff
                              :disabled-p (not (and active (plusp id-cnt) unid))))
          (incf y (+ lh 4))
          (when (< (+ y lh) (+ body-y body-h (- lh)))
            (let ((gstr (if disc
                            (format nil "Glyphs: ~{~a~^ · ~}"
                                    (mapcar (lambda (g)
                                              (if (getf g :identified)
                                                  (format nil "~a✓" (getf g :keyword))
                                                  (format nil "~a?~d/~d" (getf g :alias)
                                                          (getf g :uses) (getf g :needed))))
                                            disc))
                            "Glyphs: step on ? to glean")))
              (push-text ops ix y (clip-str gstr sc)
                         (if unid +col-violet+ (if disc +col-cyan+ +col-faint+))))))))

    ;; 6. BOTTOM SHORTCUT LINE
    (let ((fy (- h ftr-h)))
      (push-text ops (+ pad 4) (+ fy 2)
                 (clip-str "WASD Move · T Aim · . Wait · 1-8/F1-F4 Spells · E Grimoire · V Strip · I Identify · Space Preview · Enter Cast · F Light"
                           (max 20 (- (floor w cw) 2)))
                 +col-dim+))))

;;; ---------------------------------------------------------------------------
;;; Full-Screen ASCII Grimoire & Structural/Text Workbench Overlay
;;; ---------------------------------------------------------------------------
(defun rebuild-modal (v w h)
  (let* ((ops (modal-ops v))
         (cw (cell-w v))
         (lh (line-h v)))
    (setf (fill-pointer ops) 0)
    (unless (modal-visible-p v) (return-from rebuild-modal))
    (setf (fill-pointer (hit-boxes v)) 0)
    (let* ((mw (min (- w 32) (max 740 (round (* w 92) 100))))
           (mh (min (- h 32) (max 440 (round (* h 84) 100))))
           (mx (floor (- w mw) 2))
           (my (floor (- h mh) 2))
           (mcols (floor mw cw))
           (struct-p (eq (edit-mode v) :structural))
           (now-run (run-now v))
           (now-world (sess:session-world now-run))
           (learned (getf now-world :learned))
           (plan (current-plan v))
           (tree (getf plan :tree))
           (mana (getf plan :mana))
           (beats (getf plan :beats))
           (words (getf plan :words))
           (valid (and (playing-p now-world) mana (<= mana (getf now-world :mana))))
           ;; Three column bounds inside modal
           (inner-x (+ mx (* 2 cw)))
           (inner-y (+ my lh 6))
           (inner-w (- mw (* 4 cw)))
           (inner-h (- mh (* 3 lh) 16))
           (c1-w (max 190 (round (* inner-w 26) 100)))
           (c3-w (max 210 (round (* inner-w 28) 100)))
           (c2-w (max 260 (- inner-w c1-w c3-w 24)))
           (c1-x inner-x)
           (c2-x (+ c1-x c1-w 12))
           (c3-x (+ c2-x c2-w 12)))
      ;; Dimmed veil + outer modal frame
      (push-rect ops 0 0 w h +col-veil+)
      (push-box ops cw lh mx my mw mh
                (format nil "GRIMOIRE & SPELL-BENCH · [~a]"
                        (if struct-p "STRUCTURAL" "TEXT"))
                +col-border-hi+ :fill +col-modal+ :title-col +col-gold+
                :footer (if struct-p
                            "Arrows/hjkl Navigate · s Swap · w Wrap · r Cycle · a Add · d Unwrap · i Type · n Save · Hold Space Peek · Esc Close"
                            "Type Lisp freely · Backspace/Arrows edit · Ctrl+Space Peek · Ctrl+Enter Cast · Esc Structural"))
      ;; Top-right modal quick toggles cleanly mask the top border line
      (let ((rx (- (+ mx (* mcols cw)) cw 4)))
        (dolist (spec (list (list "[Esc] Close" :mod-close (lambda () (close-grimoire v)) +col-dim+)
                            (list (if struct-p "[i] Text Mode" "[Esc] Structural")
                                  :mod-mode (lambda () (toggle-edit-mode v)) +col-violet+)
                            (list "[Space] Peek" :mod-peek (lambda () (toggle-preview v)) +col-cyan+)))
          (destructuring-bind (lbl id fn col) spec
            (let ((bw (+ (* (length lbl) cw) 10)))
              (decf rx (+ bw 4))
              (push-button-chip v ops cw lh rx my lbl id fn :fg col :bg +col-modal+)))))

      ;; COLUMN 1: GRIMOIRE SLOTS & BUILT-IN EXAMPLES
      (let ((y inner-y) (c1-cols (floor c1-w cw)))
        (push-box ops cw lh c1-x inner-y c1-w inner-h "GRIMOIRE (4 SLOTS)" +col-border+ :fill +col-bg+)
        (incf y (+ lh 4))
        (loop for slot from 1 to 4
              for entry = (sess:grimoire-entry now-run slot) do
          (let* ((selected-slot (= slot (name-slot v)))
                 (hov (equal (hover-id v) (list :mgrim slot)))
                 (rx (+ c1-x cw))
                 (rw (- c1-w (* 2 cw))))
            (when (or hov selected-slot)
              (push-rect ops rx (- y 1) rw (+ lh 2) (if hov +col-hover+ +col-select-wrm+)))
            (if entry
                (progn
                  (push-text ops (+ rx cw) y
                             (clip-str (format nil "★ ~d  ~a" slot (getf entry :name)) (max 8 (- c1-cols 9)))
                             +col-cyan+ :font (if selected-slot :mono-bold :mono))
                  ;; Delete button on right of slot
                  (let ((dx (+ rx rw (- (* 4 cw)))))
                    (push-button-chip v ops cw lh dx y "×" (list :mdel slot)
                                      (let ((s slot)) (lambda () (delete-grimoire-slot v s)))
                                      :fg +col-rose+))
                  (push-hit v rx (- y 1) (- rw (* 5 cw)) (+ lh 2) (list :mgrim slot)
                            (let ((s slot))
                              (lambda ()
                                (setf (name-slot v) s)
                                (load-grimoire-copy v s)))))
                (progn
                  (push-text ops (+ rx cw) y (format nil "· ~d  (empty slot)" slot) +col-faint+)
                  (push-hit v rx (- y 1) rw (+ lh 2) (list :mgrim slot)
                            (let ((s slot)) (lambda () (setf (name-slot v) s) (start-naming v)))))))
          (incf y (+ lh 3)))
        (incf y 4)
        (push-divider ops cw c1-x y c1-w "EXAMPLES" +col-border+)
        (incf y (+ lh 4))
        (loop for (ename esrc) in (game:incantations learned) for i from 1 do
          (when (< (+ y lh) (+ inner-y inner-h (- lh)))
            (let* ((hov (equal (hover-id v) (list :mex i)))
                   (rx (+ c1-x cw)) (rw (- c1-w (* 2 cw))))
              (when hov (push-rect ops rx (- y 1) rw (+ lh 1) +col-hover+))
              (push-text ops (+ rx cw) y
                         (clip-str (format nil "[~d] ~a" i ename) (max 8 (- c1-cols 4)))
                         +col-ink+)
              (push-hit v rx (- y 1) rw (+ lh 1) (list :mex i)
                        (let ((src esrc) (nm ename))
                          (lambda () (load-workbench-source v src nm)))))
            (incf y (+ lh 2)))))

      ;; COLUMN 2: MULTI-LINE S-EXPR WORKBENCH
      (let* ((c2-cols (floor c2-w cw))
             (bx (+ c2-x (* 2 cw)))
             (bw-chars (max 20 (- c2-cols 4)))
             (y inner-y))
        (push-box ops cw lh c2-x inner-y c2-w inner-h
                  (format nil "WORKBENCH · ~a" (or (spell-label v) "Custom spell"))
                  (if struct-p +col-border-hi+ +col-gold+)
                  :fill +col-bg+ :title-col (if struct-p +col-cyan+ +col-gold+))
        (incf y (+ lh 4))
        ;; Status / cost line
        (let ((stat (cond ((and mana (getf plan :veiled))
                           (format nil "? Veiled · ~d mp · ~d beat~:p · cast live or [I] ID" mana beats))
                          (mana (format nil "✓ Valid · ~d mp · ~d beat~:p · ~d words" mana beats words))
                          (t (format nil "✗ ~a" (or (getf plan :error) "Unfinished spell"))))))
          (push-text ops bx y (clip-str stat bw-chars)
                     (cond ((and mana (getf plan :veiled)) +col-violet+)
                           (mana +col-mint+)
                           (t +col-coral+))
                     :font :mono-bold))
        (incf y (+ lh 6))
        ;; Main editor surface
        (let ((ed-y y) (ed-h (max 120 (- inner-h (* 9 lh) 28))))
          (push-rect ops (+ c2-x cw) ed-y (- c2-w (* 2 cw)) ed-h #x050910ff)
          (if (and struct-p tree)
              ;; STRUCTURAL MODE: pretty-printed S-expr with highlighted AST node span!
              (multiple-value-bind (lines spans) (ed:pretty-spell tree)
                (let* ((sel-span (assoc (node-path v) spans :test #'equal))
                       (sl0 (and sel-span (second sel-span)))
                       (sc0 (and sel-span (third sel-span)))
                       (sl1 (and sel-span (fourth sel-span)))
                       (sc1 (and sel-span (fifth sel-span)))
                       (ly (+ ed-y 8)))
                  (loop for line in lines for li from 0 do
                    (when (< (+ ly lh) (+ ed-y ed-h))
                      ;; Draw active node highlight band behind this line's slice
                      (when (and sel-span (<= sl0 li sl1))
                        (let* ((hs (if (= li sl0) sc0 0))
                               (he (if (= li sl1) sc1 (length line)))
                               (hx (+ bx (* hs cw)))
                               (hw (* (max 1 (- he hs)) cw)))
                          (push-rect ops hx (- ly 1) hw (+ lh 1) +col-node-hi+)))
                      (push-syntax-line ops cw bx ly line bw-chars)
                      ;; Clickable hitboxes for spans on this line (smallest/deepest wins if appended last)
                      (dolist (sp spans)
                        (destructuring-bind (sp-path l0 c0 l1 c1) sp
                          (when (and (= l0 li) (= l1 li))
                            (push-hit v (+ bx (* c0 cw)) (- ly 1) (* (max 1 (- c1 c0)) cw) (+ lh 1)
                                      (list :node sp-path)
                                      (let ((p sp-path))
                                        (lambda () (setf (node-path v) p (wrap-menu-p v) nil)
                                          (rebuild-all v))))))))
                    (incf ly (+ lh 3)))
                  ;; Selected node info bar
                  (multiple-value-bind (node exp) (ed:node-context tree (node-path v))
                    (push-text ops bx (+ ed-y ed-h (- lh) -4)
                               (clip-str (format nil "Node: ~a  [~(~a~)]"
                                                 (ed:format-spell-flat node) exp)
                                         bw-chars)
                               +col-gold+))))
              ;; TEXT MODE: multi-line wrapped source with cursor & matching-paren highlight
              (let* ((src (spell-src v))
                     (cur (max 0 (min (caret-pos v) (length src))))
                     (mparen (ed:matching-paren-index src cur))
                     (cols (max 18 bw-chars))
                     (ly (+ ed-y 8)))
                (loop for offset from 0 to (length src) by cols
                      while (< (+ ly lh) (+ ed-y ed-h)) do
                  (let* ((end (min (length src) (+ offset cols)))
                         (slice (subseq src offset end)))
                    ;; Matching paren highlight
                    (when (and mparen (<= offset mparen) (< mparen end))
                      (push-rect ops (+ bx (* (- mparen offset) cw)) (- ly 1) cw (+ lh 1) +col-paren-hi+))
                    ;; Syntax-colored text slice
                    (push-syntax-line ops cw bx ly slice cols)
                    ;; Caret block
                    (when (and (<= offset cur)
                               (or (< cur end) (and (= cur end) (= end (length src)))))
                      (let ((cx (+ bx (* (- cur offset) cw))))
                        (push-rect ops cx (- ly 1) cw (+ lh 1) +col-gold+)
                        (when (< cur (length src))
                          (push-text ops cx ly src +col-bg+ :start cur :end (1+ cur) :font :mono-bold)))))
                  (incf ly (+ lh 3)))
                (push-text ops bx (+ ed-y ed-h (- lh) -4)
                           "Text mode: type Lisp directly · Esc returns to Structural" +col-dim+)))
          (setf y (+ ed-y ed-h 8)))

        ;; Contextual sub-prompt (Wrap menu OR Name-to-save input OR Edit feedback)
        (cond
          ((naming-p v)
           (push-rect ops (+ c2-x cw) (- y 2) (- c2-w (* 2 cw)) (+ (* 2 lh) 6) #x241d11ff)
           (push-text ops bx y
                      (format nil "Save to Slot ~d (↑↓ slot): ~a█" (name-slot v) (name-buf v))
                      +col-gold+ :font :mono-bold)
           (push-text ops bx (+ y lh 2) "[Enter] Save spell   [Esc] Cancel" +col-dim+)
           (incf y (+ (* 2 lh) 10)))
          ((wrap-menu-p v)
           (push-rect ops (+ c2-x cw) (- y 2) (- c2-w (* 2 cw)) (+ (* 2 lh) 6) #x172536ff)
           (push-text ops bx y "Wrap selected node in:" +col-gold+ :font :mono-bold)
           (let ((wx bx) (wy (+ y lh 2)))
             (dolist (ws (append '(("[d] do" :do) ("[i] if" :if) ("[l] let" :let) ("[a] at" :at))
                                 (when learned '(("[t] twice" :twice)))))
               (destructuring-bind (lbl kind) ws
                 (incf wx (+ 6 (push-button-chip v ops cw lh wx wy lbl (list :wrap kind)
                                                 (let ((k kind)) (lambda () (apply-wrap v k)))
                                                 :fg +col-cyan+)))))
             (push-button-chip v ops cw lh wx wy "[Esc] Cancel" :wrap-cancel
                               (lambda () (setf (wrap-menu-p v) nil) (rebuild-all v)) :fg +col-dim+))
           (incf y (+ (* 2 lh) 10)))
          ((edit-msg v)
           (push-text ops bx y (clip-str (edit-msg v) bw-chars) +col-gold+)
           (incf y (+ lh 6)))
          (t (incf y (+ lh 6))))

        ;; Structural / Workbench action buttons (2 neat rows)
        (if struct-p
            (let ((ax bx))
              (dolist (act (list (list "[s] Swap" :ed-swap (lambda () (apply-struct v #'ed:swap-sibling)) +col-cyan+)
                                 (list "[w] Wrap" :ed-wrap (lambda () (setf (wrap-menu-p v) t) (rebuild-all v)) +col-violet+)
                                 (list "[r] Cycle" :ed-cyc (lambda () (apply-struct v #'ed:cycle-node)) +col-gold+)
                                 (list "[a] Add" :ed-add (lambda () (apply-struct v #'ed:append-effect)) +col-mint+)
                                 (list "[d] Unwrap" :ed-del (lambda () (apply-struct v #'ed:unwrap-delete)) +col-rose+)))
                (destructuring-bind (lbl id fn col) act
                  (incf ax (+ 5 (push-button-chip v ops cw lh ax y lbl id fn :fg col :bg #x121d2bff)))))
              (incf y (+ lh 6))
              (let ((ax2 bx))
                (incf ax2 (+ 6 (push-button-chip v ops cw lh ax2 y "[i] Type Lisp" :ed-text
                                                 (lambda () (enter-text-mode v)) :fg +col-ink+ :bg #x152232ff)))
                (incf ax2 (+ 6 (push-button-chip v ops cw lh ax2 y "[n] Name & Save" :ed-save
                                                 (lambda () (start-naming v)) :fg +col-gold+ :bg #x261f12ff
                                                 :disabled-p (null mana))))
                (push-button-chip v ops cw lh ax2 y "[Enter] Cast" :ed-cast
                                  (lambda () (close-grimoire v) (cast-prepared v))
                                  :fg +col-mint+ :bg #x132722ff :disabled-p (not valid))))
            (let ((ax bx))
              (incf ax (+ 6 (push-button-chip v ops cw lh ax y "[Esc] Structural" :ed-struct
                                              (lambda () (leave-text-mode v)) :fg +col-violet+ :bg #x1b162aff)))
              (incf ax (+ 6 (push-button-chip v ops cw lh ax y "[Ctrl+S] Save" :ed-save
                                              (lambda () (leave-text-mode v) (start-naming v))
                                              :fg +col-gold+ :bg #x261f12ff :disabled-p (null mana))))
              (push-button-chip v ops cw lh ax y "[Ctrl+Enter] Cast" :ed-cast
                                (lambda () (close-grimoire v) (cast-prepared v))
                                :fg +col-mint+ :bg #x132722ff :disabled-p (not valid)))))

      ;; COLUMN 3: KNOWN WORDS & DISCOVERED GLYPHS REFERENCE
      (let ((y inner-y) (c3-cols (floor c3-w cw)))
        (push-box ops cw lh c3-x inner-y c3-w inner-h "KNOWN WORDS & GLYPHS" +col-border+ :fill +col-bg+)
        (incf y (+ lh 4))
        (dolist (entry (sess:spell-vocabulary learned (getf now-world :glyphs)))
          (destructuring-bind (word cost summary) entry
            (when (< (+ y (* 2 lh)) (+ inner-y inner-h (- (* 2 lh))))
              (let ((wcol (cond ((member word '("push" "spark" "blink" "soak" "pull" "siphon") :test #'equal) +col-cyan+)
                                ((member word '("do" "if" "let" "twice") :test #'equal) +col-violet+)
                                ((search "?" cost) +col-violet+)
                                (t +col-gold+))))
                (push-text ops (+ c3-x (* 2 cw)) y word wcol :font :mono-bold)
                (push-text ops (+ c3-x (* 10 cw)) y cost (if (search "?" cost) +col-violet+ +col-dim+))
                (push-text ops (+ c3-x (* 2 cw)) (+ y lh -1)
                           (clip-str summary (max 10 (- c3-cols 4))) +col-ink+)
                (incf y (+ (* 2 lh) 2))))))
        (let ((fy (+ inner-y inner-h (- (* 3 lh)) 2)))
          (push-text ops (+ c3-x (* 2 cw)) fy "3 words = 1 beat" +col-gold+)
          (push-text ops (+ c3-x (* 2 cw)) (+ fy lh) "Use [r] Cycle to slot glyphs." +col-dim+))))))

(defun rebuild-all (v)
  (let ((w (max 640 (ui-w v)))
        (h (max 420 (ui-h v))))
    (setf (layout-w v) w (layout-h v) h)
    (rebuild-base v w h)
    (rebuild-modal v w h)
    (ui-invalidate v)))

;;; ---------------------------------------------------------------------------
;;; Zero-Allocation Rendering
;;; ---------------------------------------------------------------------------
(defun replay-ops (c ops dx dy)
  (let ((n (length ops)))
    (dotimes (i n)
      (let ((op (aref ops i)))
        (if (draw-rect-p op)
            (canvas-fill-rect c (+ dx (draw-rect-x op)) (+ dy (draw-rect-y op))
                              (draw-rect-w op) (draw-rect-h op) (draw-rect-rgba op))
            (canvas-draw-text c (draw-text-text op)
                              (+ dx (draw-text-x op)) (+ dy (draw-text-y op))
                              (draw-text-rgba op)
                              :font (draw-text-font op)
                              :start (draw-text-start op)
                              :end (draw-text-end op)))))))

(defmethod ui-render ((v cons-screen) c theme root)
  (declare (ignore theme))
  (let ((x (ui-draw-x v root))
        (y (ui-draw-y v root))
        (w (ui-w v))
        (h (ui-h v)))
    (unless (and (= w (layout-w v)) (= h (layout-h v)))
      (rebuild-all v))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h +col-bg+)
      (replay-ops c (base-ops v) x y)
      (when (and (plusp (map-w v)) (print-canvas v))
        (blit-bgra-canvas-scaled c (print-canvas v)
                                 (+ x (map-x v)) (+ y (map-y v))
                                 (map-w v) (map-h v)))
      (when (modal-visible-p v)
        (replay-ops c (modal-ops v) x y)))))

;;; ---------------------------------------------------------------------------
;;; Actions & Transitions
;;; ---------------------------------------------------------------------------
(defun sync-scene (v)
  (let ((cause (current-cause v)))
    (setf (origin v) (stamp))
    (when (lantern v)
      (light:stage (lantern v) (shown-world v) (or (car cause) 0))
      (paint-room v))
    (rebuild-all v)))

(defun inspect-effect (v index)
  (let ((n (length (game:causes (shown-world v)))))
    (setf (trace-index v) (if (zerop n) 0 (mod index (1+ n))))
    (when (zerop (trace-index v)) (setf (flash v) (stamp)))
    (sync-scene v)))

(defun cancel-look (v)
  (setf (held v) nil)
  (when (future-run v)
    (setf (future-run v) nil (trace-index v) 0)
    (sync-scene v)))

(defun submit-cmd (v command &optional preview)
  (setf (last-err v) nil)
  (if preview
      (multiple-value-bind (next err veiled-p) (sess:preview (run-now v) command)
        (cond
          (veiled-p
           (setf (future-run v) nil (last-err v) err)
           (when (grimoire-open-p v) (setf (edit-msg v) err))
           (sync-scene v))
          (err
           (setf (future-run v) nil (last-err v) err)
           (sync-scene v))
          (t
           (setf (future-run v) next (trace-index v) 0)
           (sync-scene v))))
      (multiple-value-bind (next err) (sess:submit (run-now v) command)
        (setf (future-run v) nil (flash v) nil)
        (if err
            (progn (setf (last-err v) err) (sync-scene v))
            (progn
              (setf (run-now v) next (flash v) (stamp) (trace-index v) 0)
              (dolist (pair (sess:session-newly-identified next))
                (setf (spell-src v)
                      (game:rewrite-spell-alias (spell-src v) (car pair) (cdr pair))))
              (sync-scene v))))))

(defun cast-prepared (v)
  (submit-cmd v (spell-src v)))

(defun toggle-preview (v)
  (if (future-run v) (cancel-look v) (submit-cmd v (spell-src v) t)))

(defun toggle-strip (v)
  (setf (strip-open-p v) (not (strip-open-p v)))
  (rebuild-all v))

(defun cycle-light (v)
  (setf (light-mode v) (mod (1+ (light-mode v)) 3))
  (paint-room v)
  (rebuild-all v))

(defun aim-at (v id)
  (unless (eq id (getf (room-now v) :aim))
    (submit-cmd v "t")))

(defun load-workbench-source (v src label)
  (setf (spell-src v) (copy-seq src)
        (spell-label v) label
        (node-path v) nil
        (caret-pos v) (length src)
        (wrap-menu-p v) nil
        (naming-p v) nil
        (edit-msg v) nil
        (last-err v) nil)
  (cancel-look v)
  (rebuild-all v))

(defun prepare-incantation (v i)
  (let ((item (nth (1- i) (game:incantations (getf (room-now v) :learned)))))
    (if item
        (load-workbench-source v (second item) (first item))
        (progn (setf (last-err v) "Study the scroll first to learn twice.") (rebuild-all v)))))

(defun prepare-grimoire-slot (v slot)
  (multiple-value-bind (src name) (sess:recall-spell (run-now v) slot)
    (if src
        (load-workbench-source v src name)
        (progn (setf (last-err v) (format nil "Grimoire slot ~d is empty. Press E to craft and save." slot))
               (rebuild-all v)))))

(defun load-grimoire-copy (v slot)
  (multiple-value-bind (src name) (sess:recall-spell (run-now v) slot)
    (when src
      (load-workbench-source v src name)
      (setf (edit-msg v) (format nil "Loaded copy of ~a (edits stay local until saved)." name))
      (rebuild-all v))))

(defun delete-grimoire-slot (v slot)
  (setf (run-now v) (sess:delete-spell (run-now v) slot)
        (edit-msg v) (format nil "Cleared grimoire slot ~d." slot))
  (rebuild-all v))

(defun reset-session (v mode room)
  (setf (run-now v) (sess:make-session :mode mode :room room)
        (future-run v) nil (held v) nil (flash v) nil
        (trace-index v) 0 (last-err v) nil (edit-msg v) nil
        (grimoire-open-p v) nil (naming-p v) nil (wrap-menu-p v) nil)
  (load-workbench-source v "(do (push target) (spark target))" "Undertow")
  (sync-scene v))

(defun retry-run (v)
  (let ((mode (sess:session-mode (run-now v))))
    (reset-session v mode (if (eq mode :run) 0 (getf (room-now v) :room)))))

(defun next-layout (v)
  (let* ((cur (run-now v))
         (next-room (mod (1+ (getf (room-now v) :room)) (sess:session-floor-count))))
    (reset-session v :single next-room)))

(defun toggle-mode (v)
  (let ((next-mode (if (eq (sess:session-mode (run-now v)) :run) :single :run)))
    (reset-session v next-mode 0)))

;;; ---------------------------------------------------------------------------
;;; Grimoire & Structural / Text Editor Controls
;;; ---------------------------------------------------------------------------
(defun open-grimoire (v)
  (cancel-look v)
  (let ((plan (current-plan v)))
    (setf (grimoire-open-p v) t
          (edit-mode v) (if (getf plan :tree) :structural :text)
          (node-path v) nil
          (caret-pos v) (length (spell-src v))
          (wrap-menu-p v) nil
          (naming-p v) nil
          (edit-msg v) nil))
  (rebuild-all v))

(defun close-grimoire (v)
  (cancel-look v)
  (setf (grimoire-open-p v) nil (wrap-menu-p v) nil (naming-p v) nil (edit-msg v) nil)
  (rebuild-all v))

(defun enter-text-mode (v)
  (setf (edit-mode v) :text
        (caret-pos v) (length (spell-src v))
        (wrap-menu-p v) nil
        (naming-p v) nil
        (edit-msg v) nil)
  (rebuild-all v))

(defun leave-text-mode (v)
  (let ((plan (current-plan v)))
    (if (getf plan :tree)
        (setf (edit-mode v) :structural
              (spell-src v) (ed:format-spell-flat (getf plan :tree))
              (node-path v) nil
              (edit-msg v) nil)
        (setf (edit-msg v) (or (getf plan :error) "Fix syntax before switching to Structural."))))
  (rebuild-all v))

(defun toggle-edit-mode (v)
  (if (eq (edit-mode v) :structural) (enter-text-mode v) (leave-text-mode v)))

(defun apply-struct (v fn)
  (let* ((w (room-now v))
         (learned (getf w :learned))
         (glyphs (getf w :glyphs))
         (plan (current-plan v))
         (tree (getf plan :tree)))
    (when tree
      (multiple-value-bind (new-tree new-path err) (funcall fn tree (node-path v) learned glyphs)
        (if err
            (setf (edit-msg v) err)
            (setf (spell-src v) (ed:format-spell-flat new-tree)
                  (spell-label v) nil
                  (node-path v) new-path
                  (caret-pos v) (length (spell-src v))
                  (edit-msg v) nil)))
      (rebuild-all v))))

(defun apply-wrap (v kind)
  (setf (wrap-menu-p v) nil)
  (let* ((w (room-now v))
         (learned (getf w :learned))
         (glyphs (getf w :glyphs))
         (plan (current-plan v))
         (tree (getf plan :tree)))
    (when tree
      (multiple-value-bind (new-tree new-path err) (ed:wrap-node tree (node-path v) kind learned glyphs)
        (if err
            (setf (edit-msg v) err)
            (setf (spell-src v) (ed:format-spell-flat new-tree)
                  (spell-label v) nil
                  (node-path v) new-path
                  (caret-pos v) (length (spell-src v))
                  (edit-msg v) nil)))
      (rebuild-all v))))

(defun start-naming (v)
  (let ((plan (current-plan v)))
    (if (getf plan :error)
        (setf (edit-msg v) (getf plan :error))
        (let* ((empty (or (loop for i from 1 to 4
                                unless (sess:grimoire-entry (run-now v) i) return i)
                          (name-slot v)))
               (existing (sess:grimoire-entry (run-now v) empty)))
          (setf (naming-p v) t
                (wrap-menu-p v) nil
                (name-slot v) empty
                (name-buf v) (copy-seq (or (and existing (getf existing :name))
                                           (spell-label v)
                                           (format nil "Spell ~d" empty)))
                (edit-msg v) nil))))
  (rebuild-all v))

(defun commit-naming (v)
  (multiple-value-bind (next err)
      (sess:save-spell (run-now v) (name-slot v) (name-buf v) (spell-src v))
    (if err
        (setf (edit-msg v) err)
        (setf (run-now v) next
              (spell-label v) (getf (sess:grimoire-entry next (name-slot v)) :name)
              (naming-p v) nil
              (edit-msg v) (format nil "Saved \"~a\" to Grimoire slot ~d [F~d]."
                                   (spell-label v) (name-slot v) (name-slot v)))))
  (rebuild-all v))

;;; ---------------------------------------------------------------------------
;;; Pointer Handling (Map + All Clickable ASCII Controls)
;;; ---------------------------------------------------------------------------
(defun locate-cell (v x y)
  (let ((a (- x (map-x v)))
        (b (- y (map-y v)))
        (w (map-w v))
        (h (map-h v)))
    (when (and (plusp w) (plusp h) (<= 0 a) (< a w) (<= 0 b) (< b h))
      (let ((col (floor (- (* 48 a) (* 9 w)) (* 2 w)))
            (row (floor (- (* 24 b) (* 3 h)) (* 2 h))))
        (when (and (<= 0 col 14) (<= 0 row 8))
          (return-from locate-cell (+ col (* 15 row))))))
    -1))

(defun find-hit (v x y)
  ;; Search back-to-front so nested structural spans take precedence.
  (let ((hits (hit-boxes v)))
    (loop for i from (1- (length hits)) downto 0
          for hb = (aref hits i)
          when (and (<= (hit-box-x hb) x) (< x (+ (hit-box-x hb) (hit-box-w hb)))
                    (<= (hit-box-y hb) y) (< y (+ (hit-box-y hb) (hit-box-h hb))))
            return hb)))

(defun trace-at (v p)
  (let* ((w (shown-world v))
         (events (remove-if-not (lambda (e) (and (fifth e) (member p (third e)))) (getf w :events)))
         (hit (or (find :hit events :key #'second) (car (last events)))))
    (when hit
      (inspect-effect v (1+ (position (fifth hit) (game:causes w) :test #'equal))))))

(defmethod ui-handle-pointer ((v cons-screen) phase x y button mods)
  (declare (ignore mods))
  (let ((lx (- x (ui-x v)))
        (ly (- y (ui-y v))))
    (case phase
      (:motion
       (let* ((hb (find-hit v lx ly))
              (hid (and hb (hit-box-id hb)))
              (cell (if (modal-visible-p v) -1 (locate-cell v lx ly)))
              (changed nil))
         (unless (equal hid (hover-id v))
           (setf (hover-id v) hid changed t))
         (unless (= cell (over-cell v))
           (setf (over-cell v) cell changed t)
           (paint-room v))
         (when changed (rebuild-all v))))
      (:press
       (let ((hb (find-hit v lx ly)))
         (cond
           ((and hb (= button 272))
            (when (hit-box-action hb) (funcall (hit-box-action hb))))
           ((not (modal-visible-p v))
            (let ((p (locate-cell v lx ly))
                  (w (room-now v)))
              (when (>= p 0)
                (cond
                  ((or (= button 273) (future-run v)) (trace-at v p))
                  ((= button 272)
                   (let* ((foe (find-if (lambda (id) (and (plusp (body-hp w id))
                                                          (= p (game:loc w id))))
                                        '(:troll :witch)))
                          (dir (case (- p (game:loc w :mage))
                                 (1 "d") (-1 "a") (-15 "w") (15 "s"))))
                     (cond (foe (aim-at v foe))
                           (dir (submit-cmd v dir))))))))))))))
  t)

;;; ---------------------------------------------------------------------------
;;; Keyboard Handling (Map, Structural Grimoire, Text Mode, Naming, Peek)
;;; ---------------------------------------------------------------------------
(defun handle-naming-key (v ks)
  (cond
    ((= ks #xff1b) (setf (naming-p v) nil) (rebuild-all v))
    ((or (= ks #xff0d) (= ks #xff8d)) (commit-naming v))
    ((= ks #xff52) (setf (name-slot v) (1+ (mod (- (name-slot v) 2) 4))) (rebuild-all v))
    ((= ks #xff54) (setf (name-slot v) (1+ (mod (name-slot v) 4))) (rebuild-all v))
    ((= ks #xff08)
     (when (plusp (length (name-buf v)))
       (setf (name-buf v) (subseq (name-buf v) 0 (1- (length (name-buf v)))))
       (rebuild-all v)))
    ((and (<= 32 ks 126) (< (length (name-buf v)) 18))
     (setf (name-buf v) (concatenate 'string (name-buf v) (string (code-char ks))))
     (rebuild-all v))))

(defun handle-text-key (v ks mods)
  (let* ((ctrl (logtest #x04 mods))
         (src (spell-src v))
         (pos (max 0 (min (caret-pos v) (length src)))))
    (cond
      ((= ks #xff1b) (leave-text-mode v))
      ((and ctrl (= ks 32)) (toggle-preview v))
      ((and ctrl (or (= ks #xff0d) (= ks #xff8d))) (close-grimoire v) (cast-prepared v))
      ((and ctrl (or (= ks (char-code #\s)) (= ks (char-code #\S))))
       (leave-text-mode v) (when (eq (edit-mode v) :structural) (start-naming v)))
      ((and ctrl (or (= ks (char-code #\u)) (= ks (char-code #\a))))
       (setf (spell-src v) "" (spell-label v) nil (caret-pos v) 0) (rebuild-all v))
      ((= ks #xff51) (setf (caret-pos v) (max 0 (1- pos))) (rebuild-all v))
      ((= ks #xff53) (setf (caret-pos v) (min (length src) (1+ pos))) (rebuild-all v))
      ((= ks #xff50) (setf (caret-pos v) 0) (rebuild-all v))
      ((= ks #xff57) (setf (caret-pos v) (length src)) (rebuild-all v))
      ((= ks #xff08) ; Backspace
       (when (plusp pos)
         (setf (spell-src v) (concatenate 'string (subseq src 0 (1- pos)) (subseq src pos))
               (spell-label v) nil
               (caret-pos v) (1- pos))
         (rebuild-all v)))
      ((= ks #xffff) ; Delete
       (when (< pos (length src))
         (setf (spell-src v) (concatenate 'string (subseq src 0 pos) (subseq src (1+ pos)))
               (spell-label v) nil)
         (rebuild-all v)))
      ((and (not ctrl) (<= 32 ks 126) (< (length src) 640))
       (let ((ch (char-downcase (code-char ks))))
         (setf (spell-src v) (concatenate 'string (subseq src 0 pos) (string ch) (subseq src pos))
               (spell-label v) nil
               (caret-pos v) (1+ pos))
         (rebuild-all v))))))

(defun handle-structural-key (v ks)
  (let* ((k (when (<= 32 ks 126) (char-downcase (code-char ks))))
         (tree (getf (current-plan v) :tree)))
    (cond
      ((naming-p v) (handle-naming-key v ks))
      ((wrap-menu-p v)
       (cond ((= ks #xff1b) (setf (wrap-menu-p v) nil) (rebuild-all v))
             ((eql k #\d) (apply-wrap v :do))
             ((eql k #\i) (apply-wrap v :if))
             ((eql k #\l) (apply-wrap v :let))
             ((eql k #\t) (apply-wrap v :twice))
             ((eql k #\a) (apply-wrap v :at))))
      ((= ks #xff1b) (close-grimoire v))
      ((= ks 32)
       (unless (held v)
         (setf (held v) t)
         (unless (future-run v) (submit-cmd v (spell-src v) t))))
      ((or (= ks #xff0d) (= ks #xff8d)) (close-grimoire v) (cast-prepared v))
      ((or (= ks #xff09) (eql k #\i) (eql k #\())
       (enter-text-mode v))
      ((and tree (or (= ks #xff51) (eql k #\h)))
       (setf (node-path v) (ed:nav-parent tree (node-path v)) (edit-msg v) nil) (rebuild-all v))
      ((and tree (or (= ks #xff53) (eql k #\l)))
       (setf (node-path v) (ed:nav-child tree (node-path v)) (edit-msg v) nil) (rebuild-all v))
      ((and tree (or (= ks #xff52) (eql k #\k)))
       (setf (node-path v) (ed:nav-sibling tree (node-path v) -1) (edit-msg v) nil) (rebuild-all v))
      ((and tree (or (= ks #xff54) (eql k #\j)))
       (setf (node-path v) (ed:nav-sibling tree (node-path v) 1) (edit-msg v) nil) (rebuild-all v))
      ((eql k #\s) (apply-struct v #'ed:swap-sibling))
      ((eql k #\w) (setf (wrap-menu-p v) t (edit-msg v) nil) (rebuild-all v))
      ((eql k #\r) (apply-struct v #'ed:cycle-node))
      ((eql k #\a) (apply-struct v #'ed:append-effect))
      ((or (eql k #\d) (= ks #xff08) (= ks #xffff)) (apply-struct v #'ed:unwrap-delete))
      ((eql k #\n) (start-naming v))
      ((and k (find k "12345678")) (prepare-incantation v (digit-char-p k)))
      ((<= #xffbe ks #xffc1) (load-grimoire-copy v (1+ (- ks #xffbe)))))))

(defmethod win:app-handle-key ((app cellar-app) window engine kc ks mods state)
  (declare (ignore window engine kc))
  (let* ((v (board app))
         (k (when (<= 32 ks 126) (char-downcase (code-char ks)))))
    (cond
      ((and (= ks 32) (zerop state) (held v)) (cancel-look v))
      ((/= state 1) (return-from win:app-handle-key (call-next-method)))
      ((grimoire-open-p v)
       (if (and (eq (edit-mode v) :text) (not (naming-p v)))
           (handle-text-key v ks mods)
           (handle-structural-key v ks)))
      ((= ks #xff1b) (cancel-look v))
      ((or (= ks #xff0d) (= ks #xff8d)) (cast-prepared v))
      ((logtest #x4c mods) (return-from win:app-handle-key (call-next-method)))
      ((eql k #\e) (open-grimoire v))
      ((eql k #\v) (toggle-strip v))
      ((eql k #\Space)
       (unless (held v)
         (setf (held v) t)
         (unless (future-run v) (submit-cmd v (spell-src v) t))))
      ((eql k #\[) (inspect-effect v (1- (trace-index v))))
      ((eql k #\]) (inspect-effect v (1+ (trace-index v))))
      ((eql k #\f) (cycle-light v))
      ((eql k #\m) (toggle-mode v))
      ((eql k #\x) (retry-run v))
      ((eql k #\n) (next-layout v))
      ((<= #xffbe ks #xffc1) (prepare-grimoire-slot v (1+ (- ks #xffbe))))
      ((and k (find k "12345678")) (prepare-incantation v (digit-char-p k)))
      ((and k (find k "wasdt.blrig")) (submit-cmd v (string k)))
      ((<= #xff51 ks #xff54) (submit-cmd v (aref #("a" "w" "d" "s") (- ks #xff51))))
      (t (return-from win:app-handle-key (call-next-method)))))
  t)

;;; ---------------------------------------------------------------------------
;;; Lifecycle & Desktop Session Integration
;;; ---------------------------------------------------------------------------
(defun release-view (v)
  (light:close-lantern (lantern v))
  (when (print-canvas v) (destroy-rgba-canvas (print-canvas v)))
  (setf (print-canvas v) nil (lantern v) nil))

(defmethod initialize-instance :after ((app cellar-app) &key)
  (let ((v (board app)))
    (handler-case
        (progn
          (setf (lantern v) (light:open-lantern)
                (print-canvas v) (make-rgba-canvas 960 576)
                (cell-w v) (max 7 (measure-text "M" :font :mono))
                (line-h v) 17)
          (ui-attach (ui-app-root app) v)
          (reset-session v :run 0))
      (error (e) (release-view v) (error e)))))

(defvar *cellar-window* nil)
(defmethod win:app-window-closing :before ((app cellar-app) w)
  (when (eq w *cellar-window*) (setf *cellar-window* nil))
  (release-view (board app)))

(defun visible-board (session)
  (let ((w *cellar-window*) (engine (session:session-engine session)))
    (when (and w (win:native-window-live-p w)
               (wm:surface-entry-active-p (win:window-entry w))
               (eq (wm:surface-entry-activity (win:window-entry w)) (wm:engine-active-activity engine))
               (not (wm:surface-shaded-p (win:window-entry w))))
      (board (win:native-window-app w)))))

(defun live-p (session)
  (let ((v (visible-board session))) (and v (zerop (light-mode v)))))

(defun poll-cellar (session)
  (let* ((v (visible-board session)) (w *cellar-window*))
    (when (and w (win:native-window-live-p w))
      (let ((b (board (win:native-window-app w))))
        (when (and (held b)
                   (or (null v)
                       (not (eql (wm:engine-focused-surface-id (session:session-engine session))
                                 (wm:surface-entry-id (win:window-entry w))))))
          (cancel-look b))))
    (when (and v (lantern v))
      (let ((off (and (>= (over-cell v) 0)
                      (not (eq v (ui-hovered-node (ui-root-of v)))))))
        (when off
          (setf (over-cell v) -1 (hover-id v) nil)
          (rebuild-all v))
        (when (or off (and (zerop (light-mode v)) (>= (stamp) (due v))))
          (paint-room v))))))

(define-application flooded-cellar (:title "CONS" :default-activity :dev)
  "Escape with the rune in a Common Lisp dungeon."
  (make-instance 'cellar-app))

(define-command open-cellar ((object presentation-object)) ()
  "Open the native GLisp CONS roguelike."
  (declare (ignore object))
  (let* ((session session:*active-session*) (engine (session:session-engine session))
         (w (session:open-session-tool 'flooded-cellar :existing *cellar-window*)))
    (when (and w (not (eq w *cellar-window*)))
      (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry w)) t :y 26
                              :width (min 1170 (- (wm:engine-output-width engine) 50))
                              :height (min 744 (- (wm:engine-output-height engine) 80))))
    (setf *cellar-window* w)))

(session:register-session-poller :cons-cellar 'poll-cellar)
(session:register-session-high-rate-hook :cons-cellar 'live-p)
