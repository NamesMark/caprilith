(in-package #:cl-user)

;;;; -- Caprilith Desktop Child --

(require :sb-posix)
(require :asdf)

(let* ((script-path (or *load-truename* (truename *load-pathname*)))
       (source-root (uiop:pathname-parent-directory-pathname
                     (uiop:pathname-directory-pathname script-path)))
       (setup       (merge-pathnames ".qlot/setup.lisp" source-root)))
  (load (merge-pathnames "script/roots.lisp" source-root))
  (load (merge-pathnames "script/runtime-requirement.lisp" source-root))
  (autolith-require-minimum-runtime
   (merge-pathnames "sbcl-minimum.version" source-root))
  (unless (probe-file setup)
    (format *error-output*
            "Caprilith dependencies are missing; run ./script/bootstrap.~%")
    (uiop:quit 1))
  (load setup)
  (autolith-script-configure-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  (asdf:load-system :autolith/desktop)
  (let ((arguments (uiop:command-line-arguments))
        (profile   "default")
        (probe-id  nil)
        (smoke-p   nil))
    (loop while arguments
          for option = (pop arguments)
          do (cond
               ((string= option "--profile")
                (let ((value (pop arguments)))
                  (unless value
                    (format *error-output* "Caprilith needs a profile name.~%")
                    (uiop:quit 1))
                  (setf profile value)))
               ((string= option "--smoke-test")
                (setf smoke-p t))
               ((string= option "--replay-probe")
                (let ((value (pop arguments)))
                  (unless value
                    (format *error-output*
                            "Caprilith needs a replay probe identity.~%")
                    (uiop:quit 1))
                  (setf probe-id value)))
               (t
                (format *error-output* "Caprilith does not understand ~A.~%" option)
                (uiop:quit 1))))
    (let ((status
            (handler-case
                (if probe-id
                    (progn
                      (uiop:symbol-call '#:autolith '#:desktop-replay-probe-main
                                        profile probe-id)
                      0)
                    (uiop:symbol-call '#:autolith '#:desktop-child-main
                                      :profile      profile
                                      :smoke-test-p smoke-p))
              (error (condition)
                (format *error-output* "Caprilith desktop failed: ~A~%" condition)
                1))))
      (uiop:quit status))))
