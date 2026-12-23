;;;; Run both launchers in a disposable compositor. Firefox's own headless
;;;; backend exercises the fallback view on machines where WebGL is disabled.
(load "study/load.lisp")
(load-study-dependency "GENERIX_DIR" "generix.asd")
(asdf:load-system "generix/base")
(in-package :generix.session)

(defun check-cons-client (s args &key close-outer)
  (let ((proc (sb-ext:run-program "/usr/bin/env"
               (list* (format nil "WAYLAND_DISPLAY=~a" (session-display-name s))
                      "MOZ_ENABLE_WAYLAND=1" "GDK_BACKEND=wayland" args)
               :output *standard-output* :error *error-output* :wait nil))
        (first-frame nil) (sent nil))
    (unwind-protect
         (progn
           (loop while (sb-ext:process-alive-p proc) do
             (session-step s :timeout-ms 10)
             (when (and close-outer (not sent))
               (let ((top (find :foreign (engine-list-active-surfaces (session-engine s))
                                :key #'surface-entry-kind)))
                 (when top
                   (unless first-frame (setf first-frame (get-internal-real-time)))
                   (when (> (- (get-internal-real-time) first-frame) internal-time-units-per-second)
                     (backend-close-surface (session-backend s) (surface-entry-id top))
                     (setf sent t))))))
           (assert (zerop (sb-ext:process-exit-code proc)))
           (when close-outer
             (assert sent)
             (format t "~&The native launcher exited on outer window close.~%")))
      (when (sb-ext:process-alive-p proc) (sb-ext:process-kill proc 15))
      (sb-ext:process-close proc))))

(let ((s (make-desktop-session :width 1440 :height 1040 :headless-p t :nested-p nil)))
  (unwind-protect
       (progn
         ;; Losing the last output need not stop a normal desktop. It should
         ;; stop this launcher. Bound the wait in case that regresses.
         ;; Packaged desktop shells point at a second set of Lisp sources.
         ;; The launcher has to choose its own source tree and matching shim.
         (check-cons-client s '("GLISP_DIR=/desktop/sources/glisp" "GENERIX_DIR=/desktop"
                                "GLISP_EGL_LIB=/desktop/build/libglisp_egl.so"
                                "CL_SIDE2_DIR=/desktop/sources/cl-side2"
                                "timeout" "-k" "5" "45" "./study-game") :close-outer t)
         (check-cons-client s '("python3" "tests/play.py" "--gpu")))
    (destroy-desktop-session s)))
