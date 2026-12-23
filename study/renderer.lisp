(in-package :cons.light)

(defstruct lantern graph glyphs room uniforms)

(defun close-lantern (view)
  "Release all GPU objects owned by VIEW. Safe after partial initialization."
  (when view
    (egl:destroy-render-graph (lantern-graph view))
    (egl:egl-destroy-texture (lantern-glyphs view))
    (egl:egl-destroy-texture (lantern-room view))
    (setf (lantern-graph view) nil (lantern-glyphs view) nil (lantern-room view) nil)))

(defun open-lantern (&optional (tile 64))
  "Allocate a GLisp graph and its two external textures once per view."
  (unless (egl:egl-gles3-p) (error "The CONS light study requires OpenGL ES 3."))
  (let ((v (make-lantern)))
    (handler-case
        (let ((atlas (with-open-file (in (asdf:system-relative-pathname "cons/light" "build/glyphs.rgba") :element-type '(unsigned-byte 8))
                       (let ((data (make-array (file-length in) :element-type '(unsigned-byte 8))))
                         (read-sequence data in)
                         data))))
          (assert (= (length atlas) (* 288 288 4)))
          (setf (lantern-glyphs v) (egl:egl-upload-octets atlas 288 288)
                (lantern-room v) (egl:egl-upload-octets (make-array 1620 :element-type '(unsigned-byte 8)
                                                                     :initial-element 0)
                                                        15 27 :filter :nearest))
          (unless (and (lantern-room v) (lantern-glyphs v)) (error "Cellar textures unavailable."))
          (setf (lantern-graph v)
                (egl:make-render-graph (* tile 15) (* tile 9)
                 (list (list :name :lamps :shader (lamps) :width 240 :height 144)
                       (list :name :letters :shader (letters) :inputs '((:u-lamps :lamps))))))
          v)
      (error (e) (close-lantern v) (error e)))))

(defun stage (v world &optional (focus 0))
  "Change the display data once per action, preview or inspected expression."
  (destructuring-bind (data mage witch rune lead) (cons.cellar:scene world focus)
    (unless (egl:egl-update-octets (lantern-room v) (coerce data '(simple-array (unsigned-byte 8) (*))) 15 27)
      (error "Failed to upload a CONS scene."))
    (setf (lantern-uniforms v)
          (egl:normalize-uniform
           `((:u-power :float 0.0) (:u-phase :float 0.0) (:u-hover :float -1.0) (:u-strength :float 1.0)
             (:u-plate :float 0.0) (:u-room :sampler2d ,(lantern-room v)) (:u-glyphs :sampler2d ,(lantern-glyphs v))
             (:u-mage :float ,mage) (:u-witch :float ,witch) (:u-rune :float ,rune) (:u-lead :float ,lead))))))

(defun render-frame (v seconds &key (power 0.0) (phase 1.0) (hover -1) (strength 1.0) (plate 0.0) sap stride (format :rgba))
  "Advance the presentation clock. With a destination, include the readback in the batch."
  (let ((u (lantern-uniforms v)))
    (setf (third (first u)) power (third (second u)) phase
          (third (third u)) hover (third (fourth u)) strength (third (fifth u)) plate)
    (egl:with-egl-batch ()
      (let ((id (egl:run-render-graph (lantern-graph v) seconds :uniforms u)))
        (unless (and id (or (not sap) (egl:egl-readback-target-sap id sap stride :format format)))
          (error "GLisp could not paint the room."))
        id))))
