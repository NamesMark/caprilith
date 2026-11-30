(in-package #:autolith)

;;;; -- End-to-End Screen Capture Tests --

(defstruct (capture-integration-tests-provider
            (:constructor make-capture-integration-tests-provider
                (&key (second-turn (sb-thread:make-semaphore)))))
  "The scripted provider's turn count and the image count it last observed."
  (lock (make-lock "Autolith capture integration provider"))
  (turns 0)
  (image-counts nil)
  (second-turn (sb-thread:make-semaphore)))

(-> capture-integration-tests--image-item-count (t) (integer 0))
(defun capture-integration-tests--image-item-count (value)
  "Count provider input-image items reachable from VALUE."
  (cond
    ((json-object-p value)
     (if (equal (json-get value "type") "input_image")
         1
         (loop for child being the hash-values of value
               sum (capture-integration-tests--image-item-count child))))
    ((vectorp value)
     (loop for child across value
           sum (capture-integration-tests--image-item-count child)))
    ((consp value)
     (+ (capture-integration-tests--image-item-count (first value))
        (capture-integration-tests--image-item-count (rest value))))
    (t
     0)))

(-> capture-integration-tests--provider-function
    (capture-integration-tests-provider)
    function)
(defun capture-integration-tests--provider-function (state)
  "Return a scripted provider that asks for one capture and then reports it."
  (lambda (provider conversation &rest arguments)
    (declare (ignore provider arguments))
    (let ((turn   nil)
          (images nil))
      (with-lock-held ((capture-integration-tests-provider-lock state))
        (setf turn (incf (capture-integration-tests-provider-turns state))))
      (unless (= turn 1)
        (setf images (capture-integration-tests--image-item-count
                      (conversation-input-items-for-request conversation)))
        (with-lock-held ((capture-integration-tests-provider-lock state))
          (push images (capture-integration-tests-provider-image-counts state))))
      (if (= turn 1)
          (agent-test-result
           "capture-request"
           (list (agent-test-call
                  :call-id   "capture-e2e"
                  :namespace "screen"
                  :name      "capture"
                  :arguments "{}")))
          (progn
            (sb-thread:signal-semaphore
             (capture-integration-tests-provider-second-turn state))
            (agent-test-result
             "capture-report"
             (list (agent-test-message "The screen was captured."))))))))

(-> capture-integration-tests--artifact-files (application) list)
(defun capture-integration-tests--artifact-files (application)
  "Return APPLICATION's prepared conversation image files."
  (let ((root (conversation-image-artifact-root
               (application-conversation application))))
    (if (uiop:directory-exists-p root)
        (uiop:directory-files root "*.png")
        nil)))

(-> capture-integration-tests--tool-results (application string) list)
(defun capture-integration-tests--tool-results (application tool-name)
  "Return every durable TOOL-NAME result record."
  (remove-if-not
   (lambda (record)
     (and (eq (first record) :tool-result)
          (equal (getf (rest record) :tool) tool-name)))
   (conversation--read-records
    (conversation-pathname (application-conversation application)))))

(-> test-desktop-agent-capture-end-to-end () null)
(defun test-desktop-agent-capture-end-to-end ()
  "One agent screen.capture call yields one release, one artifact and one provider image."
  (world-server-tests--call
   (lambda (server configuration root)
      (let* ((profile
               (desktop-profile-create
                :profile     "capture-e2e"
                :source-root (asdf:system-source-directory :autolith)
                :config-root (merge-pathnames "profile/config/" root)
                :data-root   (merge-pathnames "profile/data/" root)
                :state-root  (merge-pathnames "profile/state/" root)
                :cache-root  (merge-pathnames "profile/cache/" root)))
             (source        (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
             (connection    (desktop-portal-tests--fake))
             (portal        (desktop-portal-create :connection connection))
             (service       (desktop-capture-service-create profile portal))
             (subscription  nil)
             (application   nil)
             (channel-id    nil)
             (state         (make-capture-integration-tests-provider))
             (release-count (list 0))
             (release-lock  (make-lock "Autolith capture integration release"))
             (release-entry (symbol-function 'desktop-capture-service-release)))
        (setf (desktop-portal-fake-connection-response-code connection) 0
              (desktop-portal-fake-connection-response-results connection)
              (list (list "uri" "s" (platform-file-uri *platform* source))))
        (unwind-protect
             (progn
               (setf channel-id
                     (getf (rest (world-server-tests--open
                                  (world-client-entry configuration)
                                  (world-tests--workspace root "capture-e2e")))
                           :session-id))
               (setf subscription
                     (desktop-subscription-create
                      configuration (desktop-projection-create)
                      :identifier channel-id))
               (desktop-subscription-install-capture-service subscription service)
               (desktop-subscription-attach subscription)
               (setf application
                     (world-host-application
                      (world-server--find-host server channel-id)))
               (test-assert (non-empty-string-p channel-id)
                            "the world opened the capture channel")
               (test-assert application
                            "the capture channel hosts an application")
               (test-assert (= 1 (length (application-capture-attachments application)))
                            "the application sees one capture-capable attachment")
               (test-call-with-function-replacements
                (list (list 'provider-stream-turn
                            (capture-integration-tests--provider-function state))
                      (list 'desktop-capture-service-release
                            (lambda (service capture-id)
                              (with-lock-held (release-lock)
                                (incf (first release-count)))
                              (funcall release-entry service capture-id))))
                (lambda ()
                  (test-assert
                   (non-empty-string-p
                    (desktop-subscription-submit
                     subscription "Show me the current screen."))
                   "the world admits the capture submission")
                  (test-assert
                   (desktop-capture-tests--wait-until
                    (lambda ()
                      (desktop-conversation-view--busy-p
                       (desktop-projection-state
                        (desktop-subscription-projection subscription))))
                    15)
                   "the scripted turn is active")
                  (test-assert
                   (desktop-capture-tests--wait-until
                    (lambda ()
                      (plusp (capture-integration-tests-provider-turns state)))
                    15)
                   "the scripted provider starts the capture turn")
                  (test-assert
                   (sb-thread:wait-on-semaphore
                    (capture-integration-tests-provider-second-turn state)
                    :timeout 60)
                   "the scripted provider completes a second turn after capture")
                  (test-assert
                   (desktop-capture-tests--wait-until
                    (lambda ()
                      (not
                       (desktop-conversation-view--busy-p
                        (desktop-projection-state
                         (desktop-subscription-projection subscription)))))
                    15)
                   "the scripted turn settles")
                  (test-assert
                   (equal (capture-integration-tests-provider-image-counts state)
                          '(1))
                   "the second provider request carries exactly one image item")
                  (test-assert
                   (desktop-capture-tests--wait-until
                    (lambda ()
                      (and (= 1 (length
                                 (capture-integration-tests--artifact-files
                                  application)))
                           (null
                            (desktop-capture-tests--directory-names
                             (desktop-capture-service-capture-root service)))))
                    15)
                   "one prepared artifact remains after the request directory is released")
                  (let* ((files   (capture-integration-tests--artifact-files application))
                         (results (capture-integration-tests--tool-results
                                   application "screen.capture"))
                         (record  (first results))
                         (output  (and record (getf (rest record) :output)))
                         (records-text
                           (with-output-to-string (stream)
                             (prin1 (conversation--read-records
                                     (conversation-pathname
                                      (application-conversation application)))
                                    stream))))
                    (test-assert (= 1 (length results))
                                 "the settled turn has exactly one durable screen.capture result")
                    (test-assert (= 1 (with-lock-held (release-lock)
                                        (first release-count)))
                                 "the desktop receives exactly one release entry")
                    (test-assert (= 1 (length
                                       (desktop-portal-fake-connection-calls
                                        connection)))
                                 "the agent capture makes exactly one portal request")
                    (test-assert
                     (and (probe-file (first files))
                          (uiop:string-prefix-p
                           (uiop:native-namestring
                            (conversation-image-artifact-root
                             (application-conversation application)))
                           (uiop:native-namestring (first files))))
                     "the prepared image is private conversation storage")
                    (test-assert
                     (and record
                          (string= (getf (rest record) :tool) "screen.capture")
                          (string= output "Captured one screen image."))
                     "the durable tool result reports only the ordinary summary")
                    (test-assert
                     (not (search "data:image" records-text))
                     "conversation records never store image data URLs")
                    (test-assert
                     (not (search (uiop:native-namestring source)
                                  (or output "")))
                     "tool output never names the captured image pathname")
                    (test-assert
                     (null (desktop-portal-fake-connection-close-calls
                            connection))
                     "release never closes or retries the portal"))
                  (test-assert
                   (= 1 (length (desktop-portal-fake-connection-calls connection)))
                   "no second portal call follows release"))))
          (when subscription
            (desktop-subscription-close subscription))
          (desktop-capture-service-close service)))))
  nil)

(-> test-desktop-capture-disconnect-before-prepare () null)
(defun test-desktop-capture-disconnect-before-prepare ()
  "A desktop that leaves before preparation leaves no image item or temporary."
  (world-server-tests--call
   (lambda (server configuration root)
      (let* ((profile
               (desktop-profile-create
                :profile     "capture-disconnect"
                :source-root (asdf:system-source-directory :autolith)
                :config-root (merge-pathnames "profile/config/" root)
                :data-root   (merge-pathnames "profile/data/" root)
                :state-root  (merge-pathnames "profile/state/" root)
                :cache-root  (merge-pathnames "profile/cache/" root)))
             (source        (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
             (connection    (desktop-portal-tests--fake))
             (portal        (desktop-portal-create :connection connection))
             (service       (desktop-capture-service-create profile portal))
             (subscription  nil)
             (application   nil)
             (channel-id    nil)
             (sent          (sb-thread:make-semaphore))
             (release       (sb-thread:make-semaphore))
             (captured-path nil)
             (worker        nil)
             (failure       nil)
             (send-capture  (symbol-function 'desktop-subscription-send-capture)))
        (setf (desktop-portal-fake-connection-response-code connection) 0
              (desktop-portal-fake-connection-response-results connection)
              (list (list "uri" "s" (platform-file-uri *platform* source))))
        (unwind-protect
             (progn
               (setf channel-id
                     (getf (rest (world-server-tests--open
                                  (world-client-entry configuration)
                                  (world-tests--workspace
                                   root "capture-disconnect")))
                           :session-id))
               (setf subscription
                     (desktop-subscription-create
                      configuration (desktop-projection-create)
                      :identifier channel-id))
               (desktop-subscription-install-capture-service subscription service)
               (desktop-subscription-attach subscription)
               (setf application
                     (world-host-application
                      (world-server--find-host server channel-id)))
               (let ((artifact-root (merge-pathnames "capture-artifacts/" root)))
                 (test-call-with-function-replacements
                  (list
                   (list 'desktop-subscription-send-capture
                         (lambda (subscription packet)
                           (when (eq (first packet) :captured)
                             (setf captured-path (getf (rest packet) :pathname))
                             (sb-thread:signal-semaphore sent)
                             (sb-thread:wait-on-semaphore release :timeout 15))
                           (funcall send-capture subscription packet))))
                  (lambda ()
                    (setf worker
                          (sb-thread:make-thread
                           (lambda ()
                             (handler-case
                                 (application-capture-screen application
                                                             artifact-root)
                               (error (condition)
                                 (setf failure condition))))
                           :name "Autolith capture disconnect probe"))
                    (test-assert
                     (sb-thread:wait-on-semaphore sent :timeout 30)
                     "the desktop captured one synthetic image before disconnect")
                    (test-assert
                     (and captured-path
                          (probe-file (pathname captured-path))
                          (eq :file
                              (platform-file-status-kind
                               (platform-path-status *platform*
                                                     (pathname captured-path)))))
                     "the capture really wrote its private temporary")
                    (world-terminal-client-close
                     (channel-subscription-connection subscription))
                    (test-assert
                     (desktop-capture-tests--wait-until
                      (lambda ()
                        (null (client-hub-captures
                               (application-client-hub application))))
                      15)
                     "the disconnected capture is no longer pending")
                    (sb-thread:signal-semaphore release)
                    (when worker
                      (sb-thread:join-thread worker :timeout 30 :default nil)
                      (setf worker nil))
                    (test-assert
                     (typep failure 'client-capture-error)
                     "the waiting channel reports that the desktop left")
                    (test-assert
                     (and (typep failure 'client-capture-error)
                          (eq (tool-error-code failure) ':client-left))
                     "the capture failure is the ordinary client-left outcome")
                    (test-assert
                     (desktop-capture-tests--wait-until
                      (lambda ()
                        (null (desktop-capture-tests--directory-names
                               (desktop-capture-service-capture-root service))))
                      15)
                     "disconnect cleanup removes the private request directory")
                    (test-assert
                     (null (capture-integration-tests--artifact-files application))
                     "no conversation image artifact is prepared")
                    (test-assert
                     (zerop
                      (capture-integration-tests--image-item-count
                       (conversation-input-items
                        (application-conversation application))))
                     "no provider image item enters the conversation")
                    (test-assert
                     (= 1 (length
                           (desktop-portal-fake-connection-calls connection)))
                     "the canceled request never retries the portal")))))
          (sb-thread:signal-semaphore release)
          (when worker
            (sb-thread:join-thread worker :timeout 10 :default nil))
          (when subscription
            (desktop-subscription-close subscription))
          (desktop-capture-service-close service)))))
  nil)

(-> test-desktop-capture-startup-stale-cleanup () null)
(defun test-desktop-capture-startup-stale-cleanup ()
  "Startup removes only tracked request directories and keeps every other entry."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                             (merge-pathnames "portal-source.png" root)))
               (cache-root (desktop-profile-path profile :cache))
               (captures   (merge-pathnames "captures/" cache-root))
               (outside    (merge-pathnames "outside/" root))
               (connection nil)
               (portal     nil)
               (service    nil))
          (desktop-portal-tests--write-png
           (merge-pathnames "captures/capture-stale/screen.png" cache-root))
          (desktop-portal-tests--write-png
           (merge-pathnames "captures/capture-old/screen.png" cache-root))
          (desktop-portal-tests--write-png
           (merge-pathnames "captures/keep/screen.png" cache-root))
          (ensure-directories-exist (merge-pathnames "captures/capture-empty/" cache-root))
          (ensure-directories-exist (merge-pathnames "captures/capture-_bad/" cache-root))
          (ensure-directories-exist (merge-pathnames "captures/captures/" cache-root))
          (ensure-directories-exist outside)
          (with-open-file (stream (merge-pathnames "captures/capture-file" cache-root)
                                  :direction ':output :if-exists ':supersede)
            (write-string "not a directory" stream))
          (sb-posix:symlink (uiop:native-namestring outside)
                            (uiop:native-namestring
                             (merge-pathnames "captures/capture-link" cache-root)))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (progn
                 (test-assert
                  (equal (sort (desktop-capture-tests--directory-names captures)
                               #'string<)
                         '("capture-_bad" "capture-file" "capture-link"
                           "captures" "keep"))
                  "startup removes exactly the tracked-format directories")
                 (test-assert
                  (probe-file (merge-pathnames "captures/keep/screen.png" cache-root))
                  "an unrelated directory with content survives")
                 (test-assert
                  (eq :symbolic-link
                      (platform-file-status-kind
                       (platform-path-status
                        *platform*
                        (merge-pathnames "captures/capture-link" cache-root)
                        :follow-links-p nil)))
                  "a symbolic link with a request-like name survives")
                 (test-assert
                  (eq :file
                      (platform-file-status-kind
                       (platform-path-status
                        *platform*
                        (merge-pathnames "captures/capture-file" cache-root)
                        :follow-links-p nil)))
                  "a file with a request-like name survives")
                 (test-assert
                  (null (desktop-portal-fake-connection-calls connection))
                  "startup cleanup never invokes the portal"))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-capture-no-background-calls () null)
(defun test-desktop-capture-no-background-calls ()
  "Idle, streaming, reconnect and avatar activity never invoke the portal."
  (world-server-tests--call
   (lambda (server configuration root)
      (declare (ignore server))
      (let* ((profile
               (desktop-profile-create
                :profile     "capture-background"
                :source-root (asdf:system-source-directory :autolith)
                :config-root (merge-pathnames "profile/config/" root)
                :data-root   (merge-pathnames "profile/data/" root)
                :state-root  (merge-pathnames "profile/state/" root)
                :cache-root  (merge-pathnames "profile/cache/" root)))
             (source         (desktop-portal-tests--write-png
                              (merge-pathnames "portal-source.png" root)))
             (connection     (desktop-portal-tests--fake))
             (portal         (desktop-portal-create :connection connection))
             (service        (desktop-capture-service-create profile portal))
             (subscription   nil)
             (channel-id     nil)
             (old-connection nil))
        (setf (desktop-portal-fake-connection-response-code connection) 0
              (desktop-portal-fake-connection-response-results connection)
              (list (list "uri" "s" (platform-file-uri *platform* source))))
        (unwind-protect
             (progn
               (setf channel-id
                     (getf (rest (world-server-tests--open
                                  (world-client-entry configuration)
                                  (world-tests--workspace
                                   root "capture-background")))
                           :session-id))
               (setf subscription
                     (desktop-subscription-create
                      configuration (desktop-projection-create)
                      :identifier channel-id))
               (desktop-subscription-install-capture-service subscription service)
               (desktop-subscription-attach subscription)
               (sleep 0.3)
               (channel-subscription-present-event
                subscription (list :text :sequence 1 :delta "background text"))
               (channel-subscription-present-event
                subscription (list :reasoning :sequence 2 :delta "background reasoning"))
               (sleep 0.2)
               (setf old-connection
                     (channel-subscription-connection subscription))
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
                "the desktop reconnects after an unexpected close")
               (desktop-avatar-tests--with-avatar
                (lambda (avatar)
                  (desktop-avatar-set-state avatar :thinking)
                  (sleep 0.1)
                  (desktop-avatar-set-state avatar :idle)))
               (test-assert (null (desktop-portal-fake-connection-calls connection))
                            "no background activity makes a portal call"))
          (when subscription
            (desktop-subscription-close subscription))
          (desktop-capture-service-close service)))))
  nil)
