(in-package #:autolith)

;;;; -- Desktop Capture Service Tests --

(defstruct (desktop-capture-tests-replies
            (:constructor make-desktop-capture-tests-replies))
  "Replies a capture service sends, with a semaphore for each one."
  (lock (make-lock "Autolith capture test replies"))
  (items nil)
  (semaphore (sb-thread:make-semaphore)))

(-> desktop-capture-tests--send-event (desktop-capture-tests-replies list) null)
(defun desktop-capture-tests--send-event (replies packet)
  "Record PACKET as a reply and wake a waiter."
  (with-lock-held ((desktop-capture-tests-replies-lock replies))
    (push packet (desktop-capture-tests-replies-items replies)))
  (sb-thread:signal-semaphore (desktop-capture-tests-replies-semaphore replies))
  nil)

(-> desktop-capture-tests--next-reply
    (desktop-capture-tests-replies &key (:timeout number))
    (option list))
(defun desktop-capture-tests--next-reply (replies &key (timeout 10))
  "Return the next reply sent to REPLIES, or NIL when none arrives."
  (when (sb-thread:wait-on-semaphore (desktop-capture-tests-replies-semaphore
                                      replies)
                                     :timeout timeout)
    (with-lock-held ((desktop-capture-tests-replies-lock replies))
      (first (desktop-capture-tests-replies-items replies)))))

(-> desktop-capture-tests--reply-count (desktop-capture-tests-replies) integer)
(defun desktop-capture-tests--reply-count (replies)
  "Return how many replies REPLIES has received."
  (with-lock-held ((desktop-capture-tests-replies-lock replies))
    (length (desktop-capture-tests-replies-items replies))))

(-> desktop-capture-tests--wait-until (function number) boolean)
(defun desktop-capture-tests--wait-until (predicate timeout)
  "Wait until PREDICATE is true, up to TIMEOUT seconds."
  (loop repeat (ceiling (* timeout 100))
        when (funcall predicate)
          return t
        do (sleep 0.01)
        finally (return nil)))

(-> desktop-capture-tests--call-with-profile (pathname function) t)
(defun desktop-capture-tests--call-with-profile (root function)
  "Call FUNCTION with an isolated desktop profile beneath ROOT."
  (test-call-with-environment
   (list (list "XDG_RUNTIME_DIR"
               (namestring (merge-pathnames "runtime/" root))))
   (lambda ()
     (funcall function
              (desktop-profile-create
               :profile     "capture"
               :source-root (asdf:system-source-directory :autolith)
               :config-root (merge-pathnames "profile/config/" root)
               :data-root   (merge-pathnames "profile/data/" root)
               :state-root  (merge-pathnames "profile/state/" root)
               :cache-root  (merge-pathnames "profile/cache/" root))))))

(-> desktop-capture-tests--portal
    (pathname &key (:response-code (option integer)))
    (values desktop-portal desktop-portal-fake-connection))
(defun desktop-capture-tests--portal (source &key response-code)
  "Return a portal and its recording connection answering with RESPONSE-CODE."
  (let ((connection (desktop-portal-tests--fake)))
    (setf (desktop-portal-fake-connection-response-code connection) response-code)
    (when response-code
      (setf (desktop-portal-fake-connection-response-results connection)
            (list (list "uri" "s" (platform-file-uri *platform* source)))))
    (values (desktop-portal-create :connection connection) connection)))

(-> desktop-capture-tests--request-path (pathname) pathname)
(defun desktop-capture-tests--request-path (service-root)
  "Return CAPTURE-1's exact request directory beneath SERVICE-ROOT."
  (merge-pathnames (make-pathname :directory '(:relative "capture-1"))
                   service-root))

(-> desktop-capture-tests--directory-names (pathname) list)
(defun desktop-capture-tests--directory-names (directory)
  "Return DIRECTORY's entry names, or NIL when it is absent."
  (handler-case
      (multiple-value-bind (names more)
          (platform-list-directory *platform* directory)
        (declare (ignore more))
        names)
    (platform-error ()
      nil)))

(-> test-desktop-capture-service-success () null)
(defun test-desktop-capture-service-success ()
  "One request runs one portal call and sends the exact correlated reply."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (cache-root (desktop-profile-path profile :cache))
               (connection nil)
               (portal     nil)
               (replies    (make-desktop-capture-tests-replies))
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service
                (desktop-capture-service-create
                 profile portal
                 :send-event (lambda (packet)
                               (desktop-capture-tests--send-event replies packet))))
          (unwind-protect
               (let* ((service-root (desktop-capture-service-capture-root service))
                      (request-dir  (desktop-capture-tests--request-path service-root))
                      (destination  (merge-pathnames "screen.png" request-dir)))
                 (test-assert (equal service-root
                                     (uiop:ensure-directory-pathname
                                      (merge-pathnames "captures/" cache-root)))
                              "the service negotiates the profile's private capture root")
                 (test-assert (null (desktop-capture-service-request
                                     service "capture-1" "capture-1"))
                              "a request only records one capture")
                 (let ((reply (desktop-capture-tests--next-reply replies)))
                   (test-assert (eq (first reply) :captured)
                                "a successful capture sends one captured packet")
                   (test-assert (equal (getf (rest reply) :capture) "capture-1")
                                "the reply names the requested capture")
                   (test-assert (non-empty-string-p (getf (rest reply) :id))
                                "the reply carries the client's command identifier")
                   (test-assert (eq (getf (rest reply) :succeeded-p) t)
                                "the reply reports success")
                   (test-assert (equal (getf (rest reply) :pathname)
                                       (uiop:native-namestring destination))
                                "the reply names the exact canonical screen.png")
                   (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                              connection)))
                                "one request makes exactly one portal call")
                   (test-assert (equal (desktop-capture-tests--directory-names service-root)
                                       '("capture-1"))
                                "the service creates only the requested directory")
                   (test-assert (equal (desktop-capture-tests--directory-names request-dir)
                                       '("screen.png"))
                                "the request directory holds only the captured image")
                   (test-assert (equal (platform-file-status-kind
                                        (platform-path-status *platform* destination))
                                       :file)
                                "the one-shot image is stored at the exact destination")))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-capture-service-release () null)
(defun test-desktop-capture-service-release ()
  "Release deletes the request directory and never sends the image again."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (replies    (make-desktop-capture-tests-replies))
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service
                (desktop-capture-service-create
                 profile portal
                 :send-event (lambda (packet)
                               (desktop-capture-tests--send-event replies packet))))
          (unwind-protect
               (let* ((service-root (desktop-capture-service-capture-root service))
                      (request-dir  (desktop-capture-tests--request-path service-root)))
                 (desktop-capture-service-request service "capture-1" "capture-1")
                 (test-assert (desktop-capture-tests--next-reply replies)
                              "the capture is available before release")
                 (test-assert (null (desktop-capture-service-release service "capture-1"))
                              "release answers nothing")
                 (test-assert (desktop-capture-tests--wait-until
                               (lambda () (null (platform-path-status
                                                 *platform* request-dir :follow-links-p nil)))
                               10)
                              "release deletes the request directory")
                 (test-assert (= 1 (desktop-capture-tests--reply-count replies))
                              "release does not send the image again")
                 (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                            connection)))
                              "release makes no portal call")
                 (test-assert (null (desktop-capture-service-release service "capture-1"))
                              "a repeated release is harmless")
                 (desktop-capture-tests--wait-until
                  (lambda () nil) 0.2)
                 (test-assert (= 1 (desktop-capture-tests--reply-count replies))
                              "a repeated release sends nothing"))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-capture-service-disconnect () null)
(defun test-desktop-capture-service-disconnect ()
  "Startup and disconnect cleanup reclaim request directories without a portal."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (cache-root (desktop-profile-path profile :cache))
               (stale      (desktop-portal-tests--write-png
                            (merge-pathnames "captures/capture-stale/screen.png"
                                             cache-root)))
               (unrelated  (desktop-portal-tests--write-png
                            (merge-pathnames "captures/keep/screen.png"
                                             cache-root)))
               (connection nil)
               (portal     nil)
               (replies    (make-desktop-capture-tests-replies))
               (service    nil))
          (declare (ignore stale))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service
                (desktop-capture-service-create
                 profile portal
                 :send-event (lambda (packet)
                               (desktop-capture-tests--send-event replies packet))))
          (unwind-protect
               (let ((service-root (desktop-capture-service-capture-root service)))
                 (test-assert (null (platform-path-status
                                     *platform*
                                     (merge-pathnames "capture-stale/" service-root)
                                     :follow-links-p nil))
                              "startup cleanup removes a stale request directory")
                 (test-assert (probe-file unrelated)
                              "startup cleanup keeps an unrelated directory")
                 (test-assert (null (desktop-portal-fake-connection-calls connection))
                              "startup cleanup invokes no portal")
                 (desktop-capture-service-request service "capture-1" "capture-1")
                 (test-assert (desktop-capture-tests--next-reply replies)
                              "the capture completes before cleanup")
                 (test-assert (null (desktop-capture-service-cleanup service))
                              "cleanup answers nothing")
                 (test-assert (desktop-capture-tests--wait-until
                               (lambda ()
                                 (null
                                  (platform-path-status
                                   *platform*
                                   (desktop-capture-tests--request-path service-root)
                                   :follow-links-p nil)))
                               10)
                              "disconnect cleanup removes the tracked request directory")
                 (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                            connection)))
                              "disconnect cleanup invokes no portal"))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-capture-service-cancelled () null)
(defun test-desktop-capture-service-cancelled ()
  "Portal response codes 1 and 2 send one failed reply with no retry."
  (dolist (code '(1 2))
    (test-call-with-temporary-root
     (lambda (root)
       (desktop-capture-tests--call-with-profile
        root
        (lambda (profile)
          (let* ((source     (desktop-portal-tests--write-png
                              (merge-pathnames "portal-source.png" root)))
                 (connection nil)
                 (portal     nil)
                 (replies    (make-desktop-capture-tests-replies))
                 (service    nil))
            (multiple-value-setq (portal connection)
              (desktop-capture-tests--portal source :response-code code))
            (setf service
                  (desktop-capture-service-create
                   profile portal
                   :send-event (lambda (packet)
                                 (desktop-capture-tests--send-event replies packet))))
            (unwind-protect
                 (let* ((service-root (desktop-capture-service-capture-root service))
                        (request-dir  (desktop-capture-tests--request-path service-root)))
                   (desktop-capture-service-request service "capture-1" "capture-1")
                   (let ((reply (desktop-capture-tests--next-reply replies)))
                     (test-assert (eq (first reply) :captured)
                                  "cancellation sends one normal captured packet")
                     (test-assert (eq (getf (rest reply) :succeeded-p) nil)
                                  "cancellation reports an unsuccessful capture")
                     (test-assert (null (getf (rest reply) :pathname))
                                  "cancellation names no pathname")
                     (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                                connection)))
                                  "cancellation makes no retry")
                     (test-assert (null
                                   (platform-path-status
                                    *platform*
                                    (merge-pathnames "screen.png" request-dir)
                                    :follow-links-p nil))
                                  "cancellation creates no image")
                     (desktop-capture-service-release service "capture-1")
                     (desktop-capture-tests--wait-until (lambda () nil) 0.2)
                     (test-assert (= 1 (desktop-capture-tests--reply-count replies))
                                  "release after cancellation sends nothing")))
              (desktop-capture-service-close service))))))))
  nil)

(-> test-desktop-capture-service-portal-lock-free () null)
(defun test-desktop-capture-service-portal-lock-free ()
  "First portal creation runs off the service lock; reader work never waits on it."
  (test-call-with-temporary-root
   (lambda (root)
     (let* ((source         (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
            (connection     (desktop-portal-tests--fake))
            (entered        (sb-thread:make-semaphore))
            (proceed        (sb-thread:make-semaphore))
            (released       (sb-thread:make-semaphore))
            (replies        (make-desktop-capture-tests-replies))
            (factory-thread nil)
            (release-thread nil)
            (service        nil))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf service
             (desktop-capture-service-create
              (test-configuration) nil
              :send-event (lambda (packet)
                            (desktop-capture-tests--send-event replies packet))
              :portal-function
              (lambda ()
                (setf factory-thread (current-thread))
                (sb-thread:signal-semaphore entered)
                (sb-thread:wait-on-semaphore proceed :timeout 10)
                (desktop-portal-create :connection connection))))
       (unwind-protect
            (progn
              (test-assert
               (null (desktop-capture-service-request service "capture-1" "capture-1"))
               "the request is queued for the worker")
              (test-assert (sb-thread:wait-on-semaphore entered :timeout 5)
                           "the worker enters the portal factory")
              (setf release-thread
                    (sb-thread:make-thread
                     (lambda ()
                       (desktop-capture-service-release service "capture-1")
                       (sb-thread:signal-semaphore released))
                     :name "Autolith capture lock probe release"))
              (test-assert (sb-thread:wait-on-semaphore released :timeout 2)
                           "release does not wait for first portal creation")
              (test-assert
               (null (desktop-capture-service-request service "capture-2" "capture-2"))
               "a second request does not wait for first portal creation")
              (test-assert (not (eq factory-thread (current-thread)))
                           "portal creation runs on the capture worker")
              (sb-thread:signal-semaphore proceed)
              (test-assert (desktop-capture-tests--next-reply replies)
                           "the blocked capture settles after portal creation"))
         (sb-thread:signal-semaphore proceed)
         (when release-thread
           (when (sb-thread:thread-alive-p release-thread)
             (sb-thread:join-thread release-thread)))
         (desktop-capture-service-close service)))))
  nil)

(-> test-desktop-capture-service-switch-reply () null)
(defun test-desktop-capture-service-switch-reply ()
  "A capture requested after switching channels replies over the live replacement."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (old-id      (getf (rest (world-server-tests--open
                                      entry (world-tests--workspace root "capture-switch-old")))
                               :session-id))
            (new-id      (getf (rest (world-server-tests--open
                                      entry (world-tests--workspace root "capture-switch-new")))
                               :session-id))
            (source      (desktop-portal-tests--write-png
                          (merge-pathnames "portal-source.png" root)))
            (connection  (desktop-portal-tests--fake))
            (portal      nil)
            (service     nil)
            (original    (desktop-subscription-create
                          configuration (desktop-projection-create)
                          :identifier old-id))
            (replacement nil))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf portal  (desktop-portal-create :connection connection)
             service (desktop-capture-service-create configuration portal))
       (unwind-protect
            (progn
              (desktop-subscription-install-capture-service original service)
              (desktop-subscription-attach original)
              (setf replacement
                    (desktop-subscription-switch
                     original new-id (desktop-projection-create)))
              (test-assert (channel-subscription-closed-p original)
                           "the startup subscription closes after the switch")
              (test-assert (eq service
                               (desktop-subscription-capture-service replacement))
                           "the replacement owns the same capture service")
              (let* ((application
                       (world-host-application
                        (world-server--find-host server new-id)))
                     (*client-capture-seconds* 15)
                     (attachment
                       (application-capture-screen
                        application
                        (uiop:ensure-directory-pathname
                         (merge-pathnames "capture-artifacts/" root)))))
                (test-assert attachment
                             "the switched attachment answers and prepares the capture")
                (test-assert (probe-file (image-attachment-pathname attachment))
                             "the exact accepted image is prepared beneath the artifact root")
                (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                           connection)))
                             "the switched capture makes one portal call")
                (test-assert
                 (desktop-capture-tests--wait-until
                  (lambda ()
                    (null (desktop-capture-tests--directory-names
                           (desktop-capture-service-capture-root service))))
                  10)
                 "application release deletes the request directory")))
         (when replacement
           (desktop-subscription-close replacement))
         (desktop-capture-service-close service)))))
  nil)

(-> test-desktop-capture-service-reconnect-cleanup () null)
(defun test-desktop-capture-service-reconnect-cleanup ()
  "Unexpected close and reconnect reclaim captured directories without a portal call."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server))
     (let* ((entry          (world-client-entry configuration))
            (channel-id     (getf (rest (world-server-tests--open
                                         entry (world-tests--workspace
                                                root "capture-reconnect")))
                                  :session-id))
            (source         (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
            (connection     (desktop-portal-tests--fake))
            (portal         nil)
            (service        nil)
            (subscription   (desktop-subscription-create
                             configuration (desktop-projection-create)
                             :identifier channel-id))
            (old-connection nil)
            (request-dir    nil))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf portal  (desktop-portal-create :connection connection)
             service (desktop-capture-service-create configuration portal))
       (unwind-protect
            (progn
              (desktop-subscription-install-capture-service subscription service)
              (desktop-subscription-attach subscription)
              (setf old-connection (channel-subscription-connection subscription)
                    request-dir
                    (merge-pathnames
                     (make-pathname :directory '(:relative "capture-reconnect-1"))
                     (desktop-capture-service-capture-root service)))
              (desktop-capture-service-request
               service "capture-reconnect-1" "capture-reconnect-1")
              (test-assert
               (desktop-capture-tests--wait-until
                (lambda () (probe-file (merge-pathnames "screen.png" request-dir)))
                15)
               "the capture is stored before the disconnect")
              (world-terminal-client-close old-connection)
              (test-assert
               (desktop-capture-tests--wait-until
                (lambda ()
                  (let ((current (channel-subscription-connection subscription)))
                    (and current
                         (not (eq current old-connection))
                         (null (channel-subscription-reconnect-thread
                                subscription)))))
                15)
               "an unexpected close reconnects the subscription")
              (test-assert
               (desktop-capture-tests--wait-until
                (lambda ()
                  (null (platform-path-status
                         *platform* request-dir :follow-links-p nil)))
                15)
               "reconnect cleanup deletes the private request directory")
              (test-assert (= 1 (length (desktop-portal-fake-connection-calls
                                         connection)))
                           "reconnect cleanup invokes no portal"))
         (desktop-subscription-close subscription)
         (desktop-capture-service-close service)))))
  nil)

(defstruct (desktop-capture-tests-thread-log
            (:constructor make-desktop-capture-tests-thread-log))
  "The thread that ran each capture step."
  (lock (make-lock "Autolith capture test threads"))
  (entries nil))

(-> desktop-capture-tests--note (desktop-capture-tests-thread-log keyword) null)
(defun desktop-capture-tests--note (log kind)
  "Record the current thread for KIND in LOG."
  (with-lock-held ((desktop-capture-tests-thread-log-lock log))
    (push (cons kind (current-thread))
          (desktop-capture-tests-thread-log-entries log)))
  nil)

(-> desktop-capture-tests--thread-for
    (desktop-capture-tests-thread-log keyword)
    (option sb-thread:thread))
(defun desktop-capture-tests--thread-for (log kind)
  "Return the most recent thread recorded for KIND in LOG."
  (with-lock-held ((desktop-capture-tests-thread-log-lock log))
    (rest (assoc kind (desktop-capture-tests-thread-log-entries log)))))

(-> test-desktop-capture-main-loop-discipline () null)
(defun test-desktop-capture-main-loop-discipline ()
  "Reader requests enqueue only; portal, copy, validation and deletion run on one worker."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source      (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
               (connection  nil)
               (portal      nil)
               (replies     (make-desktop-capture-tests-replies))
               (log         (make-desktop-capture-tests-thread-log))
               (entered     (sb-thread:make-semaphore))
               (proceed     (sb-thread:make-semaphore))
               (requested   (sb-thread:make-semaphore))
               (service     nil)
               (reader      nil)
               (portal-call (symbol-function 'desktop-portal-capture))
               (copy-source (symbol-function 'desktop-portal--copy-source))
               (validate    (symbol-function 'image-input-validate-pathname))
               (delete-tree (symbol-function 'platform-delete-directory-tree)))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service
                (desktop-capture-service-create
                 profile portal
                 :send-event (lambda (packet)
                               (desktop-capture-tests--send-event replies packet))))
          (unwind-protect
               (test-call-with-function-replacements
                (list
                 (list 'desktop-portal-capture
                       (lambda (&rest arguments)
                         (desktop-capture-tests--note log :portal)
                         (sb-thread:signal-semaphore entered)
                         (sb-thread:wait-on-semaphore proceed :timeout 10)
                         (apply portal-call arguments)))
                 (list 'desktop-portal--copy-source
                       (lambda (source destination)
                         (desktop-capture-tests--note log :copy)
                         (funcall copy-source source destination)))
                 (list 'image-input-validate-pathname
                       (lambda (location)
                         (desktop-capture-tests--note log :validate)
                         (funcall validate location)))
                 (list 'platform-delete-directory-tree
                       (lambda (platform pathname &rest arguments)
                         (desktop-capture-tests--note log :delete)
                         (apply delete-tree platform pathname arguments))))
                (lambda ()
                  (let ((service-root (desktop-capture-service-capture-root service))
                        (request-dir  nil))
                    (setf request-dir (desktop-capture-tests--request-path service-root))
                    (setf reader
                          (sb-thread:make-thread
                           (lambda ()
                             (desktop-capture-service-request
                              service "capture-1" "capture-1")
                             (sb-thread:signal-semaphore requested))
                           :name "Autolith capture test reader"))
                    (test-assert (sb-thread:wait-on-semaphore requested :timeout 5)
                                 "the reader callback returns without waiting for the portal")
                    (test-assert (sb-thread:wait-on-semaphore entered :timeout 5)
                                 "a worker performs the portal call")
                    (sb-thread:signal-semaphore proceed)
                    (test-assert (desktop-capture-tests--next-reply replies)
                                 "the worker completes the capture")
                    (desktop-capture-service-release service "capture-1")
                    (test-assert (desktop-capture-tests--wait-until
                                  (lambda ()
                                    (and
                                     (desktop-capture-tests--thread-for log :delete)
                                     (null
                                      (platform-path-status
                                       *platform* request-dir :follow-links-p nil))))
                                  10)
                                 "a worker deletes the request directory")
                    (let ((portal-thread   (desktop-capture-tests--thread-for log :portal))
                          (copy-thread     (desktop-capture-tests--thread-for log :copy))
                          (validate-thread (desktop-capture-tests--thread-for log :validate))
                          (delete-thread   (desktop-capture-tests--thread-for log :delete)))
                      (test-assert (and portal-thread copy-thread validate-thread
                                         delete-thread)
                                   "every capture step is observed")
                      (test-assert (not (eq portal-thread reader))
                                   "the portal call runs off the reader callback")
                      (test-assert (eq portal-thread copy-thread)
                                   "the URI copy runs on the portal worker")
                      (test-assert (eq portal-thread validate-thread)
                                   "image validation runs on the portal worker")
                      (test-assert (eq portal-thread delete-thread)
                                   "deletion runs on the portal worker")))))
            (when reader
              (sb-thread:join-thread reader))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-capture-service-cleanup-preserves-local () null)
(defun test-desktop-capture-service-cleanup-preserves-local ()
  "Disconnect cleanup reclaims server requests but keeps the composer's local capture."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil)
               (local      nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (progn
                 (setf local (desktop-capture-service-capture-local service))
                 (let* ((local-pathname (pathname (getf local :pathname)))
                        (remote-dir     (desktop-capture-tests--request-path
                                         (desktop-capture-service-capture-root service)))
                        (cleaned        (sb-thread:make-semaphore))
                        (process        (symbol-function
                                         'desktop-capture-service--process)))
                   (test-assert local "the composer obtains one local capture")
                   (desktop-portal-tests--write-png
                    (merge-pathnames "screen.png" remote-dir))
                   (test-call-with-function-replacements
                    (list (list 'desktop-capture-service--process
                                (lambda (service item)
                                  (prog1 (funcall process service item)
                                    (when (eq (first item) ':cleanup)
                                      (sb-thread:signal-semaphore cleaned))))))
                    (lambda ()
                      (test-assert (null (desktop-capture-service-cleanup service))
                                   "cleanup answers nothing")
                      (test-assert (sb-thread:wait-on-semaphore cleaned :timeout 10)
                                   "the cleanup worker finishes")
                      (test-assert
                       (null (platform-path-status
                              *platform* remote-dir :follow-links-p nil))
                       "cleanup deletes the server's requested directory")
                      (test-assert (probe-file local-pathname)
                                   "cleanup preserves the unsubmitted local capture")
                      (test-assert (= 1 (length
                                         (desktop-portal-fake-connection-calls
                                          connection)))
                                   "cleanup invokes no portal")))
                   (desktop-capture-service-release service (getf local :id))
                   (test-assert (desktop-capture-tests--wait-until
                                 (lambda ()
                                   (null (platform-path-status
                                          *platform* local-pathname :follow-links-p nil)))
                                 10)
                                "explicit release still deletes the local capture")))
            (desktop-capture-service-close service)))))))
  nil)
