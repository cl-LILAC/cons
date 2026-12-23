(load "study/bootstrap.lisp")
(in-package :cons.light)

(defun nanos ()
  (multiple-value-bind (s ns) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ ns (* s 1000000000))))

(defun measure (view world label power)
  ;; This includes synchronizing with the GPU and copying pixels in the
  ;; Generix format. No presentation loop, compositor or fixed-rate cap.
  (let* ((bytes (make-array (* 960 576 4) :element-type '(unsigned-byte 8)))
         (samples (make-array 180 :element-type 'double-float)))
    (stage view world)
    (sb-sys:with-pinned-objects (bytes)
      (dotimes (i (+ 30 (length samples)))
        (let* ((seconds (/ i 30.0)) (start (nanos)))
          (render-frame view seconds :power power :phase (mod (* seconds 7) 16)
                        :sap (sb-sys:vector-sap bytes) :stride (* 960 4) :format :bgra-premul)
          (when (>= i 30)
            (setf (aref samples (- i 30))
                  (/ (- (nanos) start) 1000000.0d0))))))
    (sort samples #'<)
    (format t "~&~A, 960x576 + BGRA readback, 180 frames after 30 warmups: median ~,3f ms, p95 ~,3f ms~%"
            label (aref samples 89) (aref samples 170))))

(let ((v (open-lantern)) (room (cons.cellar:new-game)))
  (unwind-protect
       (progn
         (measure v room "Cellar" 0.0)
         (measure v (cons.cellar:act room "(do (push target) (spark target))") "Two sparks" 1.0))
    (close-lantern v)))
