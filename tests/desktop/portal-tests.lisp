(in-package #:autolith)

;;;; -- Desktop Screenshot Portal Tests --

(defstruct (desktop-portal-fake-connection
            (:constructor make-desktop-portal-fake-connection
                (&key (unique-name ":1.900"))))
  "An in-memory session bus that records portal calls and emits one response."
  (unique-name ":1.900")
  (order nil)
  (calls nil)
  (close-calls nil)
  (subscriptions nil)
  (next-subscription 0)
  (last-subscription-sender nil)
  (handle-path nil)
  (returned-handle nil)
  (response-code nil)
  (response-results nil)
  (response-interface +desktop-portal-request-interface+)
  (response-sender +desktop-portal-destination+)
  (response-member "Response")
  (response-signature "ua{sv}")
  (response-path nil)
  (emitted-p nil)
  (process-count 0)
  (delivered-count 0))

(defmethod desktop-portal-connection-unique-name
    ((connection desktop-portal-fake-connection))
  "Return the fake connection's fixed unique name."
  (desktop-portal-fake-connection-unique-name connection))

(defmethod desktop-portal-connection-subscribe
    ((connection desktop-portal-fake-connection)
     &key sender path interface member handler)
  "Record a subscription that accepts signals only from SENDER."
  (let ((subscription (incf (desktop-portal-fake-connection-next-subscription
                             connection))))
    (setf (desktop-portal-fake-connection-last-subscription-sender connection)
          sender)
    (push (list subscription sender path interface member handler)
          (desktop-portal-fake-connection-subscriptions connection))
    (push ':subscribe (desktop-portal-fake-connection-order connection))
    subscription))

(defmethod desktop-portal-connection-unsubscribe
    ((connection desktop-portal-fake-connection) subscription)
  "Remove the recorded subscription."
  (setf (desktop-portal-fake-connection-subscriptions connection)
        (remove subscription
                (desktop-portal-fake-connection-subscriptions connection)
                :key #'first))
  (push ':unsubscribe (desktop-portal-fake-connection-order connection))
  nil)

(defmethod desktop-portal-connection-call
    ((connection desktop-portal-fake-connection)
     &key destination path interface member signature arguments reply-signature
     timeout-seconds)
  "Record one portal call and return a request handle for Screenshot."
  (declare (ignore destination interface reply-signature timeout-seconds))
  (push (list :member member :signature signature :arguments arguments)
        (desktop-portal-fake-connection-calls connection))
  (cond
    ((string= member "Screenshot")
     (push ':call-screenshot (desktop-portal-fake-connection-order connection))
     (unless (desktop-portal-fake-connection-subscriptions connection)
       (error "The portal adapter called Screenshot before subscribing."))
     (let* ((options (second arguments))
            (token   (rest (assoc "handle_token" options :test #'string=)))
            (handle  (desktop-portal--request-path connection token)))
       (setf (desktop-portal-fake-connection-handle-path connection) handle)
       (list (or (desktop-portal-fake-connection-returned-handle connection)
                 handle))))
    ((string= member "Close")
     (push ':call-close (desktop-portal-fake-connection-order connection))
     (push path (desktop-portal-fake-connection-close-calls connection))
     nil)
    (t
     (error "Unexpected portal method ~A." member))))

(defmethod desktop-portal-connection-process
    ((connection desktop-portal-fake-connection))
  "Emit the configured response once, honoring the subscription sender filter."
  (incf (desktop-portal-fake-connection-process-count connection))
  (push ':process (desktop-portal-fake-connection-order connection))
  (when (and (desktop-portal-fake-connection-response-code connection)
             (not (desktop-portal-fake-connection-emitted-p connection)))
    (setf (desktop-portal-fake-connection-emitted-p connection) t)
    (let ((path      (or (desktop-portal-fake-connection-response-path connection)
                         (desktop-portal-fake-connection-handle-path connection)))
          (interface (desktop-portal-fake-connection-response-interface connection))
          (sender    (desktop-portal-fake-connection-response-sender connection))
          (member    (desktop-portal-fake-connection-response-member connection))
          (signature (desktop-portal-fake-connection-response-signature connection))
          (response  (desktop-portal-fake-connection-response-code connection))
          (results   (desktop-portal-fake-connection-response-results connection)))
      (dolist (subscription
                (desktop-portal-fake-connection-subscriptions connection))
        (when (or (null (second subscription))
                  (equal (second subscription) sender))
          (incf (desktop-portal-fake-connection-delivered-count connection))
          (funcall (sixth subscription)
                   :path      path
                   :interface interface
                   :member    member
                   :signature signature
                   :response  response
                   :results   results)))))
  nil)

(defmethod desktop-portal-connection-close
    ((connection desktop-portal-fake-connection))
  "Record a connection close."
  (push ':close (desktop-portal-fake-connection-order connection))
  nil)

(-> desktop-portal-tests--fake (&key (:unique-name string)) desktop-portal-fake-connection)
(defun desktop-portal-tests--fake (&key (unique-name ":1.900"))
  "Return a fake portal connection with UNIQUE-NAME."
  (make-desktop-portal-fake-connection :unique-name unique-name))

(-> desktop-portal-tests--write-png (pathname) pathname)
(defun desktop-portal-tests--write-png (pathname)
  "Write the synthetic one-pixel PNG fixture to PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction    ':output
                                   :element-type '(unsigned-byte 8)
                                   :if-exists    ':supersede)
    (write-sequence (base64-string-to-usb8-array *test-conversation-tiny-png*)
                    stream))
  pathname)

(-> desktop-portal-tests--file-uri (pathname) string)
(defun desktop-portal-tests--file-uri (pathname)
  "Return PATHNAME as the platform's local file URI."
  (platform-file-uri *platform* pathname))

(-> desktop-portal-tests--permissions (pathname) integer)
(defun desktop-portal-tests--permissions (pathname)
  "Return PATHNAME's permission bits without its file type."
  (logand (platform-file-permissions *platform* pathname) #o777))

(-> desktop-portal-tests--assert-refused (function list) null)
(defun desktop-portal-tests--assert-refused (thunk forbidden)
  "Require THUNK to signal DESKTOP-PORTAL-ERROR without exposing FORBIDDEN text."
  (handler-case
      (progn
        (funcall thunk)
        (test-assert nil "the portal adapter refused malformed input"))
    (desktop-portal-error (condition)
      (dolist (text forbidden)
        (test-assert (not (search text (desktop-portal-error-message condition)))
                     "the portal error does not expose raw portal data"))))
  nil)

(-> desktop-portal-tests--run-capture (desktop-portal-fake-connection pathname) list)
(defun desktop-portal-tests--run-capture (connection destination)
  "Capture through CONNECTION into DESTINATION and return the adapter result."
  (desktop-portal-capture (desktop-portal-create :connection connection)
                          destination))

(-> test-desktop-portal-capture () null)
(defun test-desktop-portal-capture ()
  "Copy one portal-selected synthetic PNG to the exact private destination."
  (let* ((root        (uiop:ensure-directory-pathname
                       (merge-pathnames "portal-capture/"
                                        *test-temporary-root*)))
         (source      (desktop-portal-tests--write-png
                       (merge-pathnames "source.png" root)))
         (destination (merge-pathnames "private/request/screen.png" root))
         (connection  (desktop-portal-tests--fake))
         (portal      (desktop-portal-create :connection connection)))
    (setf (desktop-portal-fake-connection-response-code connection) 0
          (desktop-portal-fake-connection-response-results connection)
          (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
    (let ((result    (desktop-portal-capture portal destination))
          (call      (first (desktop-portal-fake-connection-calls connection)))
          (arguments nil)
          (options   nil))
      (test-assert (equal (getf result ':status) ':captured)
                   "a successful portal response reports a capture")
      (test-assert (equal (getf result ':pathname) destination)
                   "the capture reports the exact private destination")
      (test-assert (equal (getf call ':member) "Screenshot")
                   "the adapter invokes the Screenshot method")
      (test-assert (equal (getf call ':signature) "sa{sv}")
                   "Screenshot receives a string and an option dictionary")
      (setf arguments (getf call ':arguments)
            options   (second arguments))
      (test-assert (equal (first arguments) "")
                   "the default parent window is empty")
      (test-assert (and (stringp (rest (assoc "handle_token" options
                                             :test #'string=)))
                        (plusp (length (rest (assoc "handle_token" options
                                                   :test #'string=)))))
                   "the options carry a handle token")
      (test-assert (eq (rest (assoc "modal" options :test #'string=)) t)
                   "the portal interaction is modal")
      (test-assert (null (assoc "target" options :test #'string=))
                   "the adapter requests no persistent target")
      (test-assert (plusp (desktop-portal-fake-connection-process-count connection))
                   "the adapter waits for a Response signal")
      (test-assert (member ':subscribe (rest (desktop-portal-fake-connection-order
                                              connection)))
                   "the adapter subscribes to the request path")
      (test-assert (equal (desktop-portal-fake-connection-last-subscription-sender
                           connection)
                          +desktop-portal-destination+)
                   "the subscription accepts only the screenshot portal sender")
      (test-assert (member ':call-screenshot
                           (rest (desktop-portal-fake-connection-order connection)))
                   "the adapter invokes Screenshot")
      (test-assert (< (position ':subscribe
                                (reverse (desktop-portal-fake-connection-order
                                          connection)))
                      (position ':call-screenshot
                                (reverse (desktop-portal-fake-connection-order
                                          connection))))
                   "the adapter subscribes before invoking Screenshot")
      (test-assert (equal (platform-file-status-kind
                           (platform-path-status *platform* destination))
                          ':file)
                   "the portal image is copied to the destination")
      (test-assert (equalp (with-open-file (stream destination
                                                 :element-type '(unsigned-byte 8))
                            (let ((bytes (make-array (file-length stream)
                                                     :element-type '(unsigned-byte 8))))
                              (read-sequence bytes stream)
                              bytes))
                          (with-open-file (stream source
                                                  :element-type '(unsigned-byte 8))
                            (let ((bytes (make-array (file-length stream)
                                                     :element-type '(unsigned-byte 8))))
                              (read-sequence bytes stream)
                              bytes)))
                   "the copied image has the portal image's bytes"))
    ;; Two calls use distinct, unguessable handle tokens.
    (setf (desktop-portal-fake-connection-emitted-p connection) nil
          (desktop-portal-fake-connection-response-code connection) 0)
    (let* ((destination-2 (merge-pathnames "private/request/screen-2.png" root))
           (result-2      (desktop-portal-capture portal destination-2))
           (tokens        (loop for call in (reverse
                                             (desktop-portal-fake-connection-calls
                                              connection))
                                for arguments = (getf call ':arguments)
                                when (and (equal (getf call ':member) "Screenshot")
                                          arguments)
                                  collect (rest (assoc "handle_token" (second arguments)
                                                      :test #'string=)))))
      (declare (ignore result-2))
      (test-assert (= (length tokens) 2) "each capture makes one Screenshot call")
      (test-assert (not (equal (first tokens) (second tokens)))
                   "each capture uses a unique handle token"))
    (desktop-portal-close portal)
    nil))

(-> test-desktop-portal-cancelled () null)
(defun test-desktop-portal-cancelled ()
  "Response codes 1 and 2 are normal cancellations without retry or destination."
  (dolist (code '(1 2))
    (let* ((root        (uiop:ensure-directory-pathname
                         (merge-pathnames (format nil "portal-cancelled-~D/" code)
                                          *test-temporary-root*)))
           (destination (merge-pathnames "screen.png" root))
           (connection  (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) code)
      (let ((result (desktop-portal-tests--run-capture connection destination)))
        (test-assert (equal (getf result ':status) ':cancelled)
                     "a cancellation response reports no image")
        (test-assert (equal (getf result ':pathname) nil)
                     "a cancellation response reports no destination")
        (test-assert (null (platform-path-status *platform* destination))
                     "a cancellation response creates no destination")
        (test-assert (= (length (desktop-portal-fake-connection-calls connection)) 1)
                     "a cancellation response makes no retry")
        (test-assert (null (desktop-portal-fake-connection-close-calls connection))
                     "an ended portal request is not closed again"))))
  nil)

(-> test-desktop-portal-timeout () null)
(defun test-desktop-portal-timeout ()
  "The default 120 second deadline closes the request instead of waiting on."
  (let* ((root                   (uiop:ensure-directory-pathname
                                  (merge-pathnames "portal-timeout/" *test-temporary-root*)))
         (destination            (merge-pathnames "screen.png" root))
         (connection             (desktop-portal-tests--fake))
         (now                    0)
         (*desktop-portal-clock* (lambda () (prog1 now (incf now 50)))))
    (let ((result (desktop-portal-tests--run-capture connection destination)))
      (test-assert (equal (getf result ':status) ':cancelled)
                   "a timed-out portal request reports no image")
      (test-assert (null (platform-path-status *platform* destination))
                   "a timed-out portal request creates no destination")
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "a timed-out portal request is closed once")
      (test-assert (equal (first (desktop-portal-fake-connection-close-calls connection))
                          (desktop-portal-fake-connection-handle-path connection))
                   "the adapter closes the returned request handle")
      (let* ((order (reverse (desktop-portal-fake-connection-order connection)))
             (close (position ':call-close order)))
        (test-assert (and close
                          (null (member ':process (nthcdr (1+ close) order))))
                     "the adapter does not wait after closing the request"))
      (test-assert (= (desktop-portal-fake-connection-process-count connection) 2)
                   "the default deadline elapses after 120 injected seconds")))
  nil)

(-> test-desktop-portal-malformed-response () null)
(defun test-desktop-portal-malformed-response ()
  "Malformed handles, results and signal metadata fail without raw data."
  (let* ((root        (uiop:ensure-directory-pathname
                       (merge-pathnames "portal-malformed/" *test-temporary-root*)))
         (source      (desktop-portal-tests--write-png
                       (merge-pathnames "source.png" root)))
         (destination (merge-pathnames "screen.png" root))
         (uri         (desktop-portal-tests--file-uri source)))
    ;; Missing URI result.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection) nil)
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list "uri" "Screenshot"))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "a malformed result closes the verified request")
      (test-assert (equal (first (desktop-portal-fake-connection-close-calls connection))
                          (desktop-portal-fake-connection-handle-path connection))
                   "the malformed result closes the request handle"))
    ;; Non-string URI result.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "i" 17)))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list "17"))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "a non-string URI closes the verified request"))
    ;; A non-file URI result.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" "https://example.invalid/raw-capture.png")))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list "raw-capture"))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "an unreadable URI closes the verified request"))
    ;; Unexpected returned request handle.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-returned-handle connection)
            "/org/freedesktop/portal/desktop/request/1_900/unexpected")
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list "/org/freedesktop/portal/desktop/request/1_900/unexpected"))
      (test-assert (equal (first (desktop-portal-fake-connection-close-calls connection))
                          "/org/freedesktop/portal/desktop/request/1_900/unexpected")
                   "an unexpected handle is closed without being trusted"))
    ;; Invalid signal metadata.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-interface connection)
            "org.example.Unexpected"
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" uri)))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list uri))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "wrong signal metadata closes the verified request"))
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-signature connection) "s"
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" uri)))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list uri))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "a wrong signal signature closes the verified request"))
    ;; A malformed percent escape is a redacted adapter error.
    (let ((connection (desktop-portal-tests--fake)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" "file:///tmp/bad%zz.png")))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list "%zz"))
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "a malformed percent escape closes the verified request"))
    (test-assert (null (platform-path-status *platform* destination))
                 "malformed portal responses create no destination"))
  nil)

(-> test-desktop-portal-wrong-sender () null)
(defun test-desktop-portal-wrong-sender ()
  "A Response from another peer is never delivered to the capture handler."
  (let* ((root                   (uiop:ensure-directory-pathname
                                  (merge-pathnames "portal-wrong-sender/"
                                                   *test-temporary-root*)))
         (source                 (desktop-portal-tests--write-png
                                  (merge-pathnames "source.png" root)))
         (destination            (merge-pathnames "screen.png" root))
         (connection             (desktop-portal-tests--fake))
         (now                    0)
         (*desktop-portal-clock* (lambda () (prog1 now (incf now 50)))))
    (setf (desktop-portal-fake-connection-response-code connection) 0
          (desktop-portal-fake-connection-response-sender connection) ":1.666"
          (desktop-portal-fake-connection-response-results connection)
          (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
    (let ((result (desktop-portal-tests--run-capture connection destination)))
      (test-assert (equal (getf result ':status) ':cancelled)
                   "a wrong-origin reply is not accepted as a capture")
      (test-assert (zerop (desktop-portal-fake-connection-delivered-count
                           connection))
                   "the subscription filters the wrong signal sender")
      (test-assert (null (platform-path-status *platform* destination))
                   "a wrong-origin reply copies no image")
      (test-assert (= (length (desktop-portal-fake-connection-close-calls connection)) 1)
                   "the timed-out request is closed exactly once")))
  nil)

(-> test-desktop-portal-bus-unavailable () null)
(defun test-desktop-portal-bus-unavailable ()
  "A missing session bus cleans up one main context and reports a redacted error."
  (let ((unrefs         0)
        (pops           0)
        (original-bus   (fdefinition 'gio:bus-get-sync))
        (original-unref (fdefinition 'glib:main-context-unref))
        (original-pop   (fdefinition 'glib:main-context-pop-thread-default)))
    (unwind-protect
         (progn
           (setf (fdefinition 'gio:bus-get-sync)
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (error "simulated bus failure"))
                 (fdefinition 'glib:main-context-unref)
                 (lambda (context)
                   (declare (ignore context))
                   (incf unrefs))
                 (fdefinition 'glib:main-context-pop-thread-default)
                 (lambda (context)
                   (declare (ignore context))
                   (incf pops)))
           (handler-case
               (progn
                 (desktop-portal-create)
                 (test-assert nil "a missing session bus fails the portal"))
             (desktop-portal-error (condition)
               (test-assert
                (equal (desktop-portal-error-message condition)
                       "The desktop session bus is unavailable.")
                "the bus failure is reported as a redacted portal error")
               (test-assert (not (search "simulated"
                                         (desktop-portal-error-message condition)))
                            "the bus failure message exposes no raw error"))))
      (setf (fdefinition 'gio:bus-get-sync) original-bus
            (fdefinition 'glib:main-context-unref) original-unref
            (fdefinition 'glib:main-context-pop-thread-default) original-pop))
    (test-assert (= unrefs 1) "the main context is unreffed exactly once")
    (test-assert (= pops 1) "the main context is popped exactly once"))
  nil)

(-> test-desktop-portal-private-copy () null)
(defun test-desktop-portal-private-copy ()
  "Reject symlink and non-regular sources, and private every created directory."
  (let* ((root      (uiop:ensure-directory-pathname
                     (merge-pathnames "portal-private/" *test-temporary-root*)))
         (source    (desktop-portal-tests--write-png
                     (merge-pathnames "source.png" root)))
         (symlink   (merge-pathnames "source-link.png" root))
         (directory (merge-pathnames "source-directory/" root)))
    (ensure-directories-exist directory)
    (sb-posix:symlink (uiop:native-namestring source)
                      (uiop:native-namestring symlink))
    ;; Symlink source.
    (let ((connection  (desktop-portal-tests--fake))
          (destination (merge-pathnames "rejected/symlink.png" root)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri symlink))))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list (uiop:native-namestring symlink)))
      (test-assert (null (platform-path-status *platform* destination))
                   "a symlink source creates no destination"))
    ;; Directory source.
    (let ((connection  (desktop-portal-tests--fake))
          (destination (merge-pathnames "rejected/directory.png" root)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri directory))))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list (uiop:native-namestring directory)))
      (test-assert (null (platform-path-status *platform* destination))
                   "a non-regular source creates no destination"))
    ;; Successful copy creates private ancestry.
    (let* ((connection  (desktop-portal-tests--fake))
           (destination (merge-pathnames "accepted/request/screen.png" root)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (desktop-portal-tests--run-capture connection destination)
      (test-assert (= (desktop-portal-tests--permissions
                       (merge-pathnames "accepted/" root))
                      #o700)
                   "the first created directory is user-only")
      (test-assert (= (desktop-portal-tests--permissions
                       (merge-pathnames "accepted/request/" root))
                      #o700)
                   "the request directory is user-only")
      (test-assert (= (desktop-portal-tests--permissions destination) #o600)
                   "the copied image is user-only"))
    ;; The destination is already 0600 while its bytes are copied.
    (let* ((connection  (desktop-portal-tests--fake))
           (destination (merge-pathnames "during-copy/request/screen.png" root))
           (original    (fdefinition 'uiop:copy-stream-to-stream))
           (observed    nil))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (unwind-protect
           (progn
             (setf (fdefinition 'uiop:copy-stream-to-stream)
                   (lambda (input output &rest arguments)
                     (setf observed (desktop-portal-tests--permissions destination))
                     (apply original input output arguments)))
             (desktop-portal-tests--run-capture connection destination))
        (setf (fdefinition 'uiop:copy-stream-to-stream) original))
      (test-assert (eql observed #o600)
                   "the destination is user-only before the copy finishes"))
    ;; A failed copy removes the partial destination.
    (let* ((connection  (desktop-portal-tests--fake))
           (destination (merge-pathnames "copy-failure/request/screen.png" root))
           (original    (fdefinition 'uiop:copy-stream-to-stream)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (unwind-protect
           (progn
             (setf (fdefinition 'uiop:copy-stream-to-stream)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "injected copy failure")))
             (desktop-portal-tests--assert-refused
              (lambda () (desktop-portal-tests--run-capture connection destination))
              (list "injected")))
        (setf (fdefinition 'uiop:copy-stream-to-stream) original))
      (test-assert (null (platform-path-status *platform* destination))
                   "a failed copy removes the partial destination"))
    ;; A failed final permission change removes the image.
    (let* ((connection  (desktop-portal-tests--fake))
           (destination (merge-pathnames "chmod-failure/request/screen.png" root))
           (original    (fdefinition 'platform-make-private)))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (unwind-protect
           (progn
             (setf (fdefinition 'platform-make-private)
                   (lambda (platform pathname &key read-only-p)
                     (if (equal (pathname pathname) (pathname destination))
                         (error 'platform-error
                                :message   "injected permission failure"
                                :operation ':protect
                                :pathname  pathname
                                :reason    ':failed)
                         (funcall original platform pathname
                                  :read-only-p read-only-p))))
             (desktop-portal-tests--assert-refused
              (lambda () (desktop-portal-tests--run-capture connection destination))
              (list "injected")))
        (setf (fdefinition 'platform-make-private) original))
      (test-assert (null (platform-path-status *platform* destination))
                   "a failed permission change removes the image"))
    ;; An occupied destination is refused without unlinking its contents.
    (let* ((connection  (desktop-portal-tests--fake))
           (destination (merge-pathnames "occupied/request/screen.png" root))
           (contents    (vector 7 8 9)))
      (ensure-directories-exist destination)
      (with-open-file (stream destination :direction   ':output
                                         :element-type '(unsigned-byte 8)
                                         :if-exists    ':supersede)
        (write-sequence contents stream))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list (uiop:native-namestring destination)))
      (let ((status (platform-path-status *platform* destination)))
        (test-assert (and status
                          (eq (platform-file-status-kind status) ':file))
                     "an occupied destination file survives exclusive refusal"))
      (test-assert (equalp
                    (with-open-file (stream destination
                                            :element-type '(unsigned-byte 8))
                      (let ((bytes (make-array (file-length stream)
                                               :element-type '(unsigned-byte 8))))
                        (read-sequence bytes stream)
                        bytes))
                    contents)
                   "the occupied destination bytes are unchanged"))
    ;; An occupied symlink destination is not followed or removed.
    (let* ((connection  (desktop-portal-tests--fake))
           (target      (desktop-portal-tests--write-png
                         (merge-pathnames "occupied-target.png" root)))
           (destination (merge-pathnames "occupied-link/request/screen.png" root)))
      (ensure-directories-exist destination)
      (sb-posix:symlink (uiop:native-namestring target)
                        (uiop:native-namestring destination))
      (setf (desktop-portal-fake-connection-response-code connection) 0
            (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (desktop-portal-tests--file-uri source))))
      (desktop-portal-tests--assert-refused
       (lambda () (desktop-portal-tests--run-capture connection destination))
       (list (uiop:native-namestring destination)))
      (let ((status (platform-path-status *platform* destination
                                         :follow-links-p nil)))
        (test-assert (and status
                          (eq (platform-file-status-kind status) ':symbolic-link))
                     "an occupied symlink destination survives exclusive refusal"))
      (test-assert (platform-path-status *platform* target)
                   "the symlink target survives exclusive refusal")))
  nil)
