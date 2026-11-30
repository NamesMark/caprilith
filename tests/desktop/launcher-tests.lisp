(in-package #:autolith)

;;;; -- Desktop Launcher Tests --

(defparameter *desktop-launcher-tests-fake-runtime*
  "#!/bin/sh
case \"$*\" in
  *runtime-probe.lisp*)
    printf '2.6.6\\n'
    exit 0 ;;
  *caprilith-supervisor.lisp*|*caprilith-desktop.lisp*)
    printf 'start\\n' >> \"$CAPRILITH_TEST_CHILD_LOG\"
    while [ ! -e \"$CAPRILITH_TEST_RELEASE\" ]; do
      sleep 0.05
    done
    exit 0 ;;
esac
exit 0
"
  "A stand-in SBCL that answers the runtime probe and holds the desktop child open.")

(-> desktop-launcher-tests--write-executable (pathname string) null)
(defun desktop-launcher-tests--write-executable (path text)
  "Write TEXT to PATH and make it executable."
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede)
    (write-string text stream))
  (sb-posix:chmod (namestring path) #o755)
  nil)

(-> desktop-launcher-tests--environment (list) list)
(defun desktop-launcher-tests--environment (bindings)
  "Return BINDINGS layered over this process's environment, replacing those names."
  (let* ((names (mapcar (lambda (binding)
                          (subseq binding 0 (position #\= binding)))
                        bindings))
         (inherited
           (remove-if (lambda (entry)
                        (member (subseq entry 0 (position #\= entry)) names
                                :test #'string=))
                      (sb-ext:posix-environ))))
    (append bindings inherited)))

(-> desktop-launcher-tests--wait-for-text
    (pathname string &key (:timeout real)) boolean)
(defun desktop-launcher-tests--wait-for-text (path text &key (timeout 10))
  "Return true once PATH contains TEXT, waiting at most TIMEOUT seconds."
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second))))
    (loop
      (let ((content (and (probe-file path)
                          (ignore-errors (uiop:read-file-string path)))))
        (when (and content (search text content))
          (return t))
        (when (> (get-internal-real-time) deadline)
          (return nil))
        (sleep 0.05)))))

(-> desktop-launcher-tests--launcher () pathname)
(defun desktop-launcher-tests--launcher ()
  "Return this checkout's stable Caprilith launcher."
  (merge-pathnames "bin/caprilith"
                   (uiop:ensure-directory-pathname
                    (asdf:system-source-directory :autolith))))

(-> desktop-launcher-tests--invoke (pathname list) (values integer string))
(defun desktop-launcher-tests--invoke (launcher environment)
  "Run LAUNCHER with ENVIRONMENT and return its exit status and output."
  (test-run-program-with-environment
   (list (namestring launcher) "--profile" "launcher")
   environment))

(-> desktop-launcher-tests--bindings (pathname pathname) list)
(defun desktop-launcher-tests--bindings (root fake)
  "Return the environment a launcher run needs below ROOT."
  (list (format nil "HOME=~A" (namestring (merge-pathnames "home/" root)))
        (format nil "XDG_RUNTIME_DIR=~A"
                (namestring (merge-pathnames "runtime/" root)))
        (format nil "AUTOLITH_SBCL=~A" (namestring fake))
        (format nil "CAPRILITH_TEST_CHILD_LOG=~A"
                (namestring (merge-pathnames "child.log" root)))
        (format nil "CAPRILITH_TEST_RELEASE=~A"
                (namestring (merge-pathnames "release" root)))))

(-> test-desktop-launcher-single-instance () null)
(defun test-desktop-launcher-single-instance ()
  "The first launcher holds its profile lock and a second one refuses to start."
  (let ((launcher (desktop-launcher-tests--launcher)))
    (test-assert (probe-file launcher) "the stable Caprilith launcher exists")
    (test-call-with-temporary-root
     (lambda (root)
       (let* ((fake        (merge-pathnames "fake-sbcl" root))
              (log         (merge-pathnames "launcher.log" root))
              (environment (progn
                             (desktop-launcher-tests--write-executable
                              fake *desktop-launcher-tests-fake-runtime*)
                             (desktop-launcher-tests--environment
                              (desktop-launcher-tests--bindings
                               root fake))))
              (stream      (cl:open log :direction      :output
                                     :if-exists         :supersede
                                     :if-does-not-exist :create))
              (process     nil))
         (unwind-protect
              (progn
                (setf process
                      (sb-ext:run-program (namestring launcher)
                                          (list "--profile" "launcher")
                                          :search      nil
                                          :environment environment
                                          :input       nil
                                          :output      stream
                                          :error       :output
                                          :wait        nil))
                (test-assert
                 (desktop-launcher-tests--wait-for-text
                  (merge-pathnames "child.log" root) "start")
                 "the first launcher starts its desktop child")
                (multiple-value-bind (status output)
                    (desktop-launcher-tests--invoke launcher environment)
                  (test-assert (not (zerop status))
                               "a second launcher for the same profile exits nonzero")
                  (test-assert (search "already running"
                                       (string-downcase output))
                               "the second launcher explains that the profile is running")))
           (when (and process (sb-ext:process-alive-p process))
             (sb-ext:process-kill process 15)
             (sb-ext:process-wait process))
           (close stream)))))
   nil))

(-> test-desktop-launcher-close () null)
(defun test-desktop-launcher-close ()
  "A normal child exit releases the lock and the launcher does not restart it."
  (let ((launcher (desktop-launcher-tests--launcher)))
    (test-call-with-temporary-root
     (lambda (root)
       (let* ((fake        (merge-pathnames "fake-sbcl" root))
              (log         (merge-pathnames "launcher.log" root))
              (child-log   (merge-pathnames "child.log" root))
              (release     (merge-pathnames "release" root))
              (environment (progn
                             (desktop-launcher-tests--write-executable
                              fake *desktop-launcher-tests-fake-runtime*)
                             (desktop-launcher-tests--environment
                              (desktop-launcher-tests--bindings
                               root fake))))
              (stream      (cl:open log :direction      :output
                                     :if-exists         :supersede
                                     :if-does-not-exist :create))
              (process     nil))
         (unwind-protect
              (progn
                (setf process
                      (sb-ext:run-program (namestring launcher)
                                          (list "--profile" "launcher")
                                          :search      nil
                                          :environment environment
                                          :input       nil
                                          :output      stream
                                          :error       :output
                                          :wait        nil))
                (test-assert
                 (desktop-launcher-tests--wait-for-text child-log "start")
                 "the launcher starts one desktop child")
                (with-open-file (file release :direction          :output
                                               :if-exists         :supersede
                                               :if-does-not-exist :create)
                  (write-string "release" file))
                (sb-ext:process-wait process)
                (test-assert (zerop (sb-ext:process-exit-code process))
                             "the launcher exits with its child")
                (sb-ext:process-close process)
                (setf process nil)
                (let ((log-text (ignore-errors (uiop:read-file-string child-log))))
                  (test-assert
                   (eql 1 (count #\Newline (or log-text "")))
                   "the launcher never restarts a child that exited normally"))
                (multiple-value-bind (status output)
                    (desktop-launcher-tests--invoke launcher environment)
                  (declare (ignore output))
                  (test-assert (zerop status)
                               "the released profile lock admits the next launcher")))
           (when (and process (sb-ext:process-alive-p process))
             (sb-ext:process-kill process 15)
             (sb-ext:process-wait process))
           (close stream)))))
   nil))
