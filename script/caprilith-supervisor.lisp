(in-package #:cl-user)

;;;; -- Caprilith Stable Supervisor --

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
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  (asdf:load-system :autolith/desktop-core)
  (let ((arguments (uiop:command-line-arguments))
        (profile   "default"))
    (loop while arguments
          for option = (pop arguments)
          do (cond
               ((string= option "--profile")
                (let ((value (pop arguments)))
                  (unless value
                    (format *error-output* "Caprilith needs a profile name.~%")
                    (uiop:quit 1))
                  (setf profile value)))
               (t
                (format *error-output* "Caprilith does not understand ~A.~%" option)
                (uiop:quit 1))))
    (let* ((desktop-profile
             (uiop:symbol-call '#:autolith '#:desktop-profile-create
                               :profile profile))
           (child-command
             (list (namestring (merge-pathnames "bin/autolith-runtime"
                                                source-root))
                   "--script"
                   (namestring (merge-pathnames "script/caprilith-desktop.lisp"
                                                source-root))
                   "--profile" profile)))
      (uiop:quit (uiop:symbol-call '#:autolith '#:caprilith-supervisor-run
                                   desktop-profile child-command)))))
