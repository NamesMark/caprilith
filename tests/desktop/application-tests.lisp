(in-package #:autolith)

;;;; -- Desktop Application Tests --

(-> desktop-application-smoke-test () null)
(defun desktop-application-smoke-test ()
  "Exercise one window on the selected display and require a clean exit."
  (let ((observed nil) (returned-p nil))
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (setf observed
                    (list :title     (gtk:window-title window)
                          :visible   (gtk:widget-visible-p window)
                          :resizable (gtk:window-resizable-p window)
                          :normal    (gtk:windowp window)
                          :windows   (length (glib:glist-list
                                              (gtk:application-windows
                                               gio:*application*)))))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t)
      (setf returned-p t))
    (test-assert returned-p "the smoke run exits after the window closes")
    (test-assert (equal (getf observed :title) "Caprilith")
                 "the smoke run presents one Caprilith window")
    (test-assert (getf observed :visible) "the smoke window is visible")
    (test-assert (getf observed :normal) "the smoke window is an ordinary GtkWindow")
    (test-assert (getf observed :resizable) "the smoke window is resizable")
    (test-assert (eql (getf observed :windows) 1)
                 "the application manages exactly one window")
    nil))
