;;;; Private GLisp passes. Both clients run the identical emitted fragments.
(defpackage :cons.light
  (:use :cl)
  (:local-nicknames (:egl :glisp.egl))
  (:export :open-lantern :close-lantern :stage :render-frame))
(in-package :cons.light)

(defmacro defpass (name uniforms &body forms)
  `(defun ,name ()
     (glisp:compile-shader-glsl ',forms :uniforms ',uniforms :premultiply nil)))

(glisp:define-shader-fn cons-centre ((cell :float)) :vec2
  (if (< cell 0.0) (vec2 -50.0 -50.0)
      (+ (vec2 0.5 0.5) (vec2 (mod cell 15.0) (floor (/ (+ cell 0.5) 15.0))))))

(glisp:define-shader-fn cons-flag ((flags :float) (divisor :float)) :float
  (mod (floor (/ flags divisor)) 2.0))

(glisp:define-shader-fn cons-falloff ((p :vec2) (centre :vec2) (size :float)) :float
  (let ((d (- p centre)))
    (/ 1.0 (+ 1.0 (* size (dot d d))))))

;; A 24-column terminal, with the 15 by 9 play area at its centre.
(glisp:define-shader-fn cons-grid ((coords :vec2)) :vec2
  (- (* coords (vec2 24.0 12.0)) (vec2 4.5 1.5)))

;; Cosmetic lighting samples the floor only. Turn visibility never reads these shadows.
(glisp:define-shader-fn cons-beam ((room :sampler2d) (p :vec2) (lamp :vec2)) :float
  (let* ((d (- lamp p)) (r (length d)) (shade 1.0))
    (when (< r 6.4)
      (dotimes (j 12)
        (let* ((ratio (/ (+ 0.5 (float j)) 12.0))
               (q (+ p (* d ratio)))
               (block (clamp (floor q) (vec2 0.0 0.0) (vec2 14.0 8.0)))
               (ink (.r (texel-fetch room (ivec2 (int (.x block)) (int (.y block)))))))
          (when (and (= 35.0 (floor (+ 0.5 (* 255.0 ink)))) (> (distance block (floor p)) 0.5))
            (let* ((f (abs (- (fract q) 0.5)))
                   (edge (max (.x f) (.y f))))
              (setf shade (min shade (+ 0.095 (* 0.905 (smoothstep 0.31 0.5 edge))))))))))
    (* shade (- 1.0 (smoothstep 4.5 6.4 r)) (/ 1.0 (+ 1.0 (* 0.69 r r))))))

(glisp:define-shader-fn cons-flicker ((time :float)) :float
  (+ 0.945 (* 0.079 (sin (* time 3.8))) (* 0.044 (sin (* time 9.68)))
     (* 0.056 (sin (+ (* time 14.76) (cos (* time 2.25)))))))

;; The first pass computes the broad light field at quarter resolution.
;; Alpha carries the travelling highlights on the water characters.
(defpass lamps ((u-room :sampler2d) (u-mage :float) (u-witch :float) (u-rune :float))
  (let* ((p (cons-grid uv))
         (caster (cons-centre u-mage))
         (a (cons-beam u-room p (vec2 3.5 1.015)))
         (b (cons-beam u-room p (vec2 10.5 7.985)))
         (lantern (cons-beam u-room p caster))
         (warm (+ (* a (cons-flicker u-time)) (* b (cons-flicker (+ u-time 7.2)))))
         (ruby (cons-beam u-room p (cons-centre u-witch)))
         (gold (cons-falloff p (cons-centre u-rune) 3.2))
         (steps (cons-falloff p (vec2 13.5 1.5) 1.3))
         (water 0.0)
         (drift (* 0.28 u-time))
         (wave (value-noise (+ (* (vec2 2.3 4.6) p) (vec2 drift (* -0.63 drift)))))
         (tide (value-noise (+ (* (vec2 3.0 7.2) p) (vec2 (* -0.6 drift) drift))))
         (pool (+ (* 0.55 wave) (* 0.45 tide))))
    ;; A weak blue bounce reaches the stone on either side of a channel.
    (dotimes (k 9)
      (let* ((q (clamp (+ (floor p) (vec2 (- (mod (float k) 3.0) 1.0)
                                            (- (floor (/ (+ (float k) 0.5) 3.0)) 1.0)))
                       (vec2 0.0 0.0) (vec2 14.0 8.0)))
             (s (.r (texel-fetch u-room (ivec2 (int (.x q)) (int (.y q)))))))
        (when (= 126.0 (floor (+ 0.5 (* 255.0 s))))
          (setf water (+ water (cons-falloff p (+ q 0.5) 3.6))))))
    (vec4 (+ (* warm (vec3 1.35 0.58 0.112))
             (* lantern (vec3 0.7 0.52 0.28))
             (* ruby (vec3 0.66 0.089 0.55))
             (* steps (vec3 0.223 0.39 0.87))
             (* gold (vec3 0.87 0.521 0.042))
             (* water (+ 0.62 (* pool 0.82)) (vec3 0.005 0.19 0.32))) pool)))

(glisp:define-shader-fn cons-trim ((d :float) (width :float)) :float
  (- 1.0 (smoothstep width (+ width 0.023) (abs d))))

;; The room texture contains character codes. Light changes the foreground
;; colour and glow of the ink, never the position or shape of the stroke.
(glisp:define-shader-fn cons-ink ((glyph :float) (light :vec3) (strength :float) (tide :float)) :vec3
  ;; Express the plain terminal palette as 8-bit values. Halfway values
  ;; round differently between llvmpipe and the desktop GPU.
  (let ((colour (vec3 106.0 126.0 150.0)))
    (when (= glyph 35.0) ; #
      (setf colour (+ (mix (vec3 122.0 140.0 168.0) (vec3 66.0 83.0 110.0) strength)
                      (* light 241.0))))
    (when (= glyph 46.0) ; .
      (setf colour (+ (* colour (- 1.0 (* strength 0.33))) (* light 273.0))))
    (when (= glyph 126.0) ; ~
      (setf colour (if (< strength 0.5) (vec3 104.0 203.0 235.0)
                       (mix (vec3 11.0 140.0 206.0) (vec3 181.0 255.0 255.0) tide))))
    (when (= glyph 61.0) (setf colour (vec3 255.0 146.0 72.0))) ; =
    (when (= glyph 62.0) (setf colour (vec3 183.0 212.0 255.0))) ; >
    (when (= glyph 42.0) (setf colour (vec3 255.0 207.0 67.0))) ; *
    (when (= glyph 63.0) (setf colour (vec3 210.0 173.0 255.0))) ; ? glyph stone
    (when (= glyph 33.0) (setf colour (vec3 130.0 238.0 250.0))) ; ! scroll of identify
    (when (= glyph 64.0) (setf colour (vec3 255.0 253.0 223.0))) ; @
    (when (= glyph 84.0) (setf colour (vec3 165.0 239.0 110.0))) ; T
    (when (= glyph 87.0) (setf colour (vec3 255.0 125.0 194.0))) ; W
    (/ colour 255.0)))

;; Sparks climb away from two glowing wall characters. Each follows a
;; slightly different path. Small square glints echo the floor punctuation.
(glisp:define-shader-fn cons-ash ((d :vec2) (time :float)) :vec3
  (let ((cinder 0.0) (heat 0.0))
    (when (and (< (abs (.x d)) 1.48) (< (abs (.y d)) 2.15))
      (dotimes (i 13)
        (let* ((j (float i)) (seed (* 17.41 j))
               (age (fract (+ (* time (+ 0.38 (* 0.09 (sin seed)))) (* 0.618 j))))
               (sway (+ (* 0.23 (sin seed)) (* age 0.73 (sin (+ seed (* age 5.2))))))
               (q (vec2 sway (- 0.14 (* age (+ 1.67 (* 0.42 (cos seed)))))))
               (dist (abs (- d q)))
               (dot-size (+ 0.012 (* 0.032 (- 1.0 age))))
               (spark (- 1.0 (smoothstep dot-size (+ dot-size 0.018) (max (.x dist) (.y dist))))))
          (setf cinder (+ cinder (* spark (- 1.0 age) (- 1.0 age))))
          (setf heat (+ heat (* (- 1.0 age) (cons-falloff d q 85.0)))))))
    (+ (* (vec3 1.0 0.363 0.044) 0.14 heat)
       (* (vec3 1.0 0.72 0.24) 1.7 cinder))))

;; Let a travelling ripple catch the ink of successive tilde characters.
(glisp:define-shader-fn cons-current ((p :vec2) (time :float) (h :float)) :float
  (let* ((age (fract (* 0.31 time)))
         (place (if (< (mod (* 0.31 time) 2.0) 1.0) (vec2 7.56 3.32) (vec2 6.64 5.38)))
         (wave (- (distance p place) (* 2.21 (sqrt age))))
         (ring (* (- 1.0 (smoothstep 0.0 0.24 (abs wave))) (- 1.0 age)))
         (swell (+ (* 0.47 (sin (+ (* 3.1 (.x p)) (* 5.6 (.y p)) (* -2.3 time)))) 0.52)))
    (clamp (+ (* 0.26 swell) (smoothstep 0.28 0.92 h) ring) 0.0 1.0)))

;; A branch starts and ends on exact half-cell boundaries. A shared path
;; endpoint keeps the bolt continuous even while its middle is writhing.
(glisp:define-shader-fn cons-bolt ((d :vec2) (seed :float)) :float
  (let* ((x (.x d))
         (warp (* (sin (* 6.283185 x))
                  (+ (* 0.111 (sin (+ (* x 35.0) seed)))
                     (* 0.047 (sin (+ (* x 71.4) (* 1.7 seed)))))))
         (dist (+ (abs (- (.y d) warp)) (* 1.85 (max 0.0 (- x))))))
    (+ (cons-trim dist 0.003) (* 0.37 (- 1.0 (smoothstep 0.0 0.114 dist))))))

(glisp:define-shader-fn cons-trace ((q :vec2) (fx :vec4) (ink :vec3)
                                   (time :float) (phase :float) (power :float)) :vec3
  (let* ((wave (.g fx)) (hit (.b fx)) (push (.a fx))
         (r (length q)) (mask (.r fx)) (thread 0.0) (aura 0.0))
    (when (and (> wave 0.0) (> power 0.0))
      (let* ((seed (+ (* 7.81 wave) (* 1.5 (sin (* 5.5 time)))))
             (burst (+ 0.38 (* 0.62 (- 1.0 (smoothstep 0.0 2.45 (abs (- phase wave))))))))
        (setf aura (* (+ (* 0.32 burst) 0.108) (- 1.0 (smoothstep 0.08 0.64 r))))
        (when (> (cons-flag mask 1.0) 0.0) (setf thread (+ thread (cons-bolt (vec2 (- (.x q)) (.y q)) seed))))
        (when (> (cons-flag mask 2.0) 0.0) (setf thread (+ thread (cons-bolt q (+ seed 4.0)))))
        (when (> (cons-flag mask 4.0) 0.0) (setf thread (+ thread (cons-bolt (vec2 (- (.y q)) (.x q)) (+ seed 3.0)))))
        (when (> (cons-flag mask 8.0) 0.0) (setf thread (+ thread (cons-bolt (.yx q) (+ seed 2.0)))))
        (setf thread (* thread (+ 0.52 (* 0.48 burst))))
        (when (= wave 1.0)
          (setf thread (+ thread (* (cons-trim (- r 0.373) 0.006) 0.63))))))
    (when (> hit 0.0)
      (let ((diamond (+ (abs (.x q)) (abs (.y q)))))
        (setf thread (+ thread (* (cons-trim (- diamond 0.485) 0.013) 0.94)))
        (setf aura (+ aura (* 0.171 (- 1.0 (smoothstep 0.21 0.50 r)))))))
    (when (> push 0.0)
      (if (<= push 4.0)
          (let* ((d (if (< push 3.0) q (.yx q)))
                 (x (* (.x d) (if (= (mod push 2.0) 1.0) -1.0 1.0)))
                 (y (abs (.y d)))
                 (tip (max (abs (- (+ x y) 0.34)) (- y 0.20)))
                 (shaft (max y (- (abs x) 0.284))))
            (setf thread (+ thread (cons-trim (min tip shaft) 0.018))))
          (setf thread (+ thread (cons-trim (- r 0.304) 0.014)
                                 (* 0.46 (cons-trim (- r 0.42) 0.005)))))
      (setf aura (+ aura (* 0.14 (- 1.0 (smoothstep 0.0 0.49 r))))))
    (* power (+ (* ink (+ aura (* thread 0.801))) (* (vec3 0.80 0.89 0.97) 0.45 thread)))))

;; A hit sends a short shower into adjacent cells. In particular, a hit on
;; the mage must remain visible even when the bolt has no outgoing edges.
;; Q is the displacement from the flashing cell, not the current glyph.
(glisp:define-shader-fn cons-burst ((q :vec2) (fx :vec4) (phase :float) (seed :float)) :float
  (let* ((hit (.b fx))
         (age (- phase (max 1.0 (.g fx))))
         (r (length q)) (fire 0.0))
    ;; Each conducting cell lights the nearby letters as the wave passes.
    (when (> (.g fx) 0.0)
      (setf fire (* 0.187 (- 1.0 (smoothstep 0.0 1.85 (abs age)))
                    (- 1.0 (smoothstep 0.0 1.47 r)))))
    (when (and (> hit 0.0) (> age -0.4) (< age 6.0) (< r 1.5))
      (let* ((tock (clamp (/ (+ age 0.4) 6.4) 0.0 1.0))
             (life (- 1.0 tock))
             (radius (+ 0.24 (* 1.02 (- 1.0 (* life life)))))
             (flare (* life (- 1.0 (smoothstep 0.08 1.42 r)))))
        (setf fire (+ fire (* 0.44 flare)))
        (dotimes (j 14)
          (let* ((i (float j)) (theta (+ (* 2.39996 i) seed))
                 (dir (vec2 (cos theta) (sin theta)))
                 (travel (* radius (+ 0.83 (* 0.22 (sin (* 21.57 i))))))
                 (offset (- q (+ (* dir travel) (vec2 0.0 (* 0.39 tock (- tock 0.63))))))
                 (tangent (abs (dot offset (vec2 (- (.y dir)) (.x dir)))))
                 (along (abs (dot offset dir)))
                 (chip (- 1.0 (smoothstep 0.014 0.042 (max tangent (- along (* life 0.108)))))))
            (setf fire (+ fire (* chip 1.62 life)))))))
    (* fire (- 1.0 (smoothstep 1.31 1.5 r)))))

(glisp:define-shader-fn cons-impacts ((room :sampler2d) (p :vec2) (phase :float) (lead :float)) :vec3
  (let ((blue 0.0) (rose 0.0))
    (dotimes (k 9)
      (let* ((c (+ (floor p) (vec2 (- (mod (float k) 3.0) 1.0)
                                     (- (floor (/ (float k) 3.0)) 1.0))))
             (x (int (.x c))) (y (int (.y c)))
             (q (- p c 0.5)))
        (when (and (> x 0) (< x 14) (> y 0) (< y 8))
          (let ((a (floor (+ 0.5 (* 255.0 (texel-fetch room (ivec2 x (+ y 9)))))))
                (b (floor (+ 0.5 (* 255.0 (texel-fetch room (ivec2 x (+ y 18))))))))
            (when (> (+ (.b a) (.g a)) 0.0)
              (setf blue (+ blue (cons-burst q a (+ phase (* 4.0 (min lead 0.0))) (.x c)))))
            (when (> (+ (.b b) (.g b)) 0.0)
              (setf rose (+ rose (cons-burst q b (- phase (* 4.0 (max lead 0.0))) (.y c)))))))))
    (+ (* blue (vec3 0.32 0.917 1.0)) (* rose (vec3 1.0 0.304 0.727)))))

(defpass letters ((u-room :sampler2d) (u-glyphs :sampler2d) (u-lamps :sampler2d)
                  (u-power :float) (u-phase :float) (u-lead :float) (u-hover :float) (u-strength :float) (u-plate :float))
  (let* ((p (cons-grid uv)) (cell (floor p))
         (safe (clamp cell (vec2 0.0 0.0) (vec2 14.0 8.0)))
         (outside (distance safe cell))
         (x (int (.x safe))) (y (int (.y safe)))
         (q (- (fract p) 0.5)) (d (abs q))
         (tile (floor (+ 0.5 (* 255.0 (texel-fetch u-room (ivec2 x y))))))
         (glyph (.g tile)) (flags (.b tile))
         (illumination (sample u-lamps uv))
         (light (* u-strength (.rgb illumination)))
         (tide 0.0) (gain 1.0)
         (base (vec3 0.019 0.029 0.052))
         (spot (+ (.x cell) (* 15.0 (.y cell)))))
    ;; An unlit collar of broken rock beyond the reachable boundary.
    (when (> outside 0.0)
      (let* ((n (hash21 (+ cell 52.0)))
             (decay (- 1.0 (smoothstep 0.12 4.65 (+ outside (* 1.72 n))))))
        (setf glyph (if (< n 0.58) 35.0 (if (< n 0.8) 58.0 44.0)))
        (setf gain (* u-strength decay 0.515))))
    (when (> u-strength 0.0)
      (let* ((h (.a illumination))
             (veil (+ 0.82 (* h 0.36)))
             (fire (cons-ash (- p (vec2 3.5 1.03)) u-time))
             (glow (cons-ash (- p (vec2 10.5 7.97)) (+ u-time 7.2))))
        (setf base (+ base (* 0.308 veil light) fire glow))
        (when (= glyph 126.0) (setf tide (cons-current p u-time h)))))
    (when (and (= outside 0.0) (> u-power 0.0))
      (let* ((a (floor (+ 0.5 (* 255.0 (texel-fetch u-room (ivec2 x (+ y 9)))))))
             (b (floor (+ 0.5 (* 255.0 (texel-fetch u-room (ivec2 x (+ y 18))))))))
        (setf base (+ base (cons-trace q a (vec3 0.109 0.796 1.0) u-time (+ u-phase (* 4.0 (min u-lead 0.0))) u-power)
                          (cons-trace q b (vec3 1.0 0.168 0.637) u-time (- u-phase (* 4.0 (max u-lead 0.0))) u-power)))))
    (when (and (= outside 0.0) (> u-power 0.0) (> u-strength 0.0))
      (let ((flare (* u-power (cons-impacts u-room p u-phase u-lead))))
        (setf base (+ base flare))
        (setf light (+ light (* 0.86 flare)))))
    (when (or (> outside 0.0) (< u-plate 0.5))
      (let* ((atlas (vec2 (mod glyph 16.0) (floor (/ glyph 16.0))))
             ;; Use 3 by 3 screen pixels for one dot of the strike. The two
             ;; extra pixels on either side are room for the aim brackets.
             (coord (clamp (+ 0.5 (* q (vec2 (/ 40.0 36.0) 1.0))) 0.002 0.998))
             (letter (sample u-glyphs (/ (+ atlas coord) (vec2 16.0 8.0))))
             (ink (cons-ink glyph light u-strength tide))
             (glow (if (or (= glyph 35.0) (= glyph 46.0)) 0.043 0.158)))
        (when (and (= glyph 42.0) (> u-strength 0.0))
          (let* ((pulse (+ 0.7 (* 0.3 (cos (* 3.1 u-time)))))
                 (star (cons-trim (min (.x d) (.y d)) 0.004)))
            (setf base (+ base (* ink pulse star (- 1.0 (smoothstep 0.28 0.5 (length q))))))
            (setf ink (+ ink (* pulse (vec3 0.0 0.13 0.17))))))
        (when (and (or (= glyph 63.0) (= glyph 33.0)) (> u-strength 0.0))
          (let ((pulse (+ 0.78 (* 0.22 (cos (* 2.6 u-time))))))
            (setf ink (* ink pulse))))
        ;; Keep the counters of @ and W clear during a discharge.
        (when (and (> u-power 0.0) (or (= glyph 64.0) (= glyph 87.0) (= glyph 84.0)
                                       (= glyph 42.0) (= glyph 63.0) (= glyph 33.0)))
          (let ((clear (- 1.0 (smoothstep 0.32 0.49 (max (.x d) (.y d))))))
            (setf base (* base (- 1.0 (* u-power 0.807 clear))))))
        (setf base (+ base (* gain glow ink (.g letter) u-strength)))
        (setf base (mix base ink (* gain (.r letter))))))
    ;; Status marks are stationary and survive plain mode. The two brackets
    ;; hold the aimed letter. A small * remains above a body covering the rune.
    (when (and (= outside 0.0) (< u-plate 0.5))
      (let* ((px (floor (* (fract p) (vec2 12.0 16.0))))
             (col (min (.x px) (- 11.0 (.x px))))
             (row (.y px)) (cap (min row (- 15.0 row))))
        (when (and (> (cons-flag flags 1.0) 0.0)
                   (or (> (.x d) 0.438) (and (< col 3.0) (= cap 0.0))))
          (setf base (vec3 1.0 0.765 0.324)))
        (when (and (> (cons-flag flags 2.0) 0.0) (= row 15.0) (>= col 3.0))
          (setf base (vec3 0.234 0.926 1.0)))
        (when (and (> (cons-flag flags 8.0) 0.0) (= row 0.0) (= col 4.0))
          (setf base (vec3 1.0 0.525 0.826)))
        (when (and (> (cons-flag flags 4.0) 0.0) (not (= glyph 42.0)))
          (let ((star (abs (- px (vec2 9.0 2.0)))))
            (when (<= (+ (.x star) (.y star)) 1.0) (setf base (vec3 1.0 0.81 0.264)))))
        (when (= spot u-hover)
          (setf base (+ base (vec3 0.1 0.15 0.19)))
          (when (and (= row 15.0) (< col 3.0)) (setf base (vec3 0.8 0.89 1.0))))))
    (vec4 base 1.0)))
