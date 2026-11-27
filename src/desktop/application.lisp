(in-package #:autolith)

;;;; -- Desktop Application --

(defvar *desktop-application-smoke-test-observer* nil
  "Receives the presented window during an automated smoke run.

The desktop test binds a function that inspects and closes the window on the
GTK thread. Without an observer the smoke run closes the window at once.")

(-> desktop-application-run (&key (:profile string) (:smoke-test-p boolean)) null)
(defun desktop-application-run (&key (profile "default") smoke-test-p)
  "Run the Caprilith desktop window for PROFILE until its last window closes.

SMOKE-TEST-P closes the window as soon as it is presented, so a display test
can inspect one startup and exit the main loop without a screenshot."
  (declare (ignore profile))
  ;; NON-UNIQUE keeps test and development runs off the session bus's
  ;; single-instance registration until the desktop owns that policy.
  (let ((application (gtk:make-application
                      :application-id "org.autolith.caprilith"
                      :flags           gio:+application-flags-non-unique+)))
    (gtk:connect application "activate"
                 (lambda (application)
                   (let ((window (gtk:make-application-window
                                  :application application)))
                     (setf (gtk:window-title window) "Caprilith")
                     (gtk:window-present window)
                     (when smoke-test-p
                       (funcall (or *desktop-application-smoke-test-observer*
                                    #'gtk:window-close)
                                window)))))
    (gtk:application-run application nil)
    nil))
