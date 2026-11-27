(in-package #:autolith)

;;;; -- Desktop Test Suite --

(eval-when (:load-toplevel :execute)
  (define-test-suite desktop
    desktop-application-smoke-test))
