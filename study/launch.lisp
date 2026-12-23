(load "study/bootstrap.lisp")
(load-study-dependency "GENERIX_DIR" "generix.asd")
(asdf:load-system "cons/generix")
(in-package :generix.session)
(let* ((headless (equal "yes" (uiop:getenv "CONS_SMOKE")))
       (generix.front-panel:*front-panel-async-probes-p* nil)
       (s (make-workspace-session :width 1256 :height 862 :headless-p headless :nested-p (not headless)
                                  :launch-listener-p nil :launch-inspector-p nil)))
  (unwind-protect
       (let ((window (invoke-command 'cons.generix:open-cellar nil)))
         (assert window)
         (generix.theme:switch-theme :litho-charcoal)
         (when headless
           (load (merge-pathnames "tests/test-helpers.lisp" (uiop:ensure-directory-pathname
                                                             (uiop:getenv "GENERIX_DIR"))))
           (load "tests/native.lisp")
           (uiop:symbol-call :cons.generix :smoke s window))
         (unless headless
           ;; Closing the surrounding Wayland window removes the only output.
           ;; A desktop can survive that. This launcher should exit too.
           (loop while (and (session-running-p s) (native-window-live-p window)
                            (engine-output-ready-p (session-engine s)))
                 do (session-step s :timeout-ms (if (cons.generix::live-p s) 15 120)))))
    (destroy-desktop-session s)))
