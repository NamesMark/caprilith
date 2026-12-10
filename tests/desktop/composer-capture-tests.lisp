(in-package #:autolith)

;;;; -- Composer Capture Tests --

(-> desktop-composer-capture-tests--image-directory (string) pathname)
(defun desktop-composer-capture-tests--image-directory (image)
  "Return the private request directory that holds IMAGE."
  (uiop:pathname-directory-pathname (pathname image)))

(-> desktop-composer-capture-tests--record-submit (cons cons) function)
(defun desktop-composer-capture-tests--record-submit (calls mode)
  "Return a submit replacement recording into CALLS and following MODE."
  (lambda (subscription text &key image-pathnames source steer-p submission-id)
    (push (list :text            text
                :image-pathnames image-pathnames
                :source          source
                :steer-p         steer-p
                :submission-id   submission-id)
          (first calls))
    (if (eq (first mode) ':failure)
        (error 'world-terminal-error
               :message   "The submission was refused."
               :operation ':client)
        (progn
          (channel-subscription-present-event
           subscription
           (list :work-finished
                 :sequence   (get-universal-time)
                 :kind       ':submission
                 :submission (list
                              :id     submission-id
                              :client (channel-subscription-client-identifier
                                       subscription)
                              :source source)
                 :outcome    ':done))
          submission-id))))

(-> desktop-composer-capture-tests--drain
    (desktop-conversation-view &key (:turns integer)) boolean)
(defun desktop-composer-capture-tests--drain (view &key (turns 64))
  "Run bounded dispatcher turns until VIEW's queue settles, returning whether it did."
  (let ((dispatcher (desktop-conversation-view-dispatcher view)))
    (loop repeat turns
          do (desktop-main-loop-dispatcher-drain dispatcher)
          until (not (desktop-main-loop-dispatcher-scheduled-p dispatcher))
          finally (return (not (desktop-main-loop-dispatcher-scheduled-p
                                dispatcher))))))

(-> desktop-composer-capture-tests--wait-drained-until
    (desktop-conversation-view function number) boolean)
(defun desktop-composer-capture-tests--wait-drained-until (view predicate timeout)
  "Drain one bounded dispatcher turn per poll, then test PREDICATE for TIMEOUT seconds."
  (desktop-capture-tests--wait-until
   (lambda ()
     (desktop-main-loop-dispatcher-drain
      (desktop-conversation-view-dispatcher view))
     (funcall predicate))
   timeout))

(-> desktop-composer-capture-tests--capture
    (desktop-conversation-view cons t) (option list))
(defun desktop-composer-capture-tests--capture (view tasks connection)
  "Click the capture control, run its one scheduled task, and settle the UI queue."
  (setf (first tasks) nil
        (desktop-portal-fake-connection-emitted-p connection) nil
        (desktop-portal-fake-connection-handle-path connection) nil)
  (desktop-conversation-tests--click
   (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
  (let ((scheduled (first (first tasks))))
    (when scheduled
      (funcall scheduled))
    (desktop-conversation-tests--check
     (desktop-composer-capture-tests--drain view)
     "the capture UI queue settles within 64 bounded turns"))
  (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))

(-> test-desktop-composer-capture-lifecycle () null)
(defun test-desktop-composer-capture-lifecycle ()
  "Capture shows a local preview without sending, and removal or close deletes it."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (let ((subscription (desktop-conversation-tests--subscription))
                     (submits      (list nil))
                     (tasks        (list nil)))
                 (desktop-subscription-install-capture-service subscription service)
                 (test-call-with-function-replacements
                  (list (list 'desktop-subscription-submit
                              (desktop-composer-capture-tests--record-submit
                               submits (list nil))))
                  (lambda ()
                    (desktop-conversation-tests--with-view
                     subscription
                     (lambda (view)
                       (setf (desktop-conversation-view-worker-function view)
                             (lambda (function) (push function (first tasks))))
                       (desktop-conversation-tests--click
                        (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                       (desktop-conversation-tests--check
                        (eql 1 (length (first tasks)))
                        "Capture screen only schedules one worker task")
                       (desktop-conversation-tests--check
                        (null (first submits))
                        "Capture screen sends no chat message")
                       (funcall (first (first tasks)))
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher view))
                       (let* ((attachment
                                (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                              (image      (getf attachment :pathname))
                              (directory
                                (desktop-composer-capture-tests--image-directory
                                 image)))
                         (desktop-conversation-tests--check
                          (and (non-empty-string-p (getf attachment :capture-id))
                               (uiop:absolute-pathname-p (pathname image)))
                          "Capture stores only the identifier and exact absolute path")
                         (desktop-conversation-tests--check
                          (gtk:widget-visible-p
                           (desktop-conversation-composer-attachment-widget (desktop-conversation-view-composer view)))
                          "Capture makes the local preview visible")
                         (desktop-conversation-tests--check
                          (search (file-namestring image)
                                  (gtk:label-label
                                   (desktop-conversation-composer-attachment-label
                                    (desktop-conversation-view-composer view))))
                          "The preview names the captured screenshot")
                         (desktop-conversation-tests--check
                          (eq :file
                              (platform-file-status-kind
                               (platform-path-status *platform* (pathname image))))
                          "Capture stores the synthetic screenshot locally")
                         (desktop-conversation-tests--check
                          (= 1 (length
                                (desktop-portal-fake-connection-calls connection)))
                          "Capture screen makes exactly one portal call")
                         (desktop-conversation-tests--click
                          (desktop-conversation-composer-remove-attachment-button (desktop-conversation-view-composer view)))
                         (desktop-conversation-tests--check
                          (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                          "Remove clears the preview state")
                         (desktop-conversation-tests--check
                          (not (gtk:widget-visible-p
                                (desktop-conversation-composer-attachment-widget (desktop-conversation-view-composer view))))
                          "Remove hides the local preview")
                         (desktop-conversation-tests--check
                          (desktop-capture-tests--wait-until
                           (lambda ()
                             (null (platform-path-status
                                    *platform* directory :follow-links-p nil)))
                           10)
                          "Remove deletes the unsubmitted temporary directory"))
                       (let ((closed (desktop-composer-capture-tests--capture
                                      view tasks connection)))
                         (desktop-conversation-tests--check
                          (non-empty-string-p (getf closed :pathname))
                          "Closing follows a second explicit capture")
                         (let ((directory
                                 (desktop-composer-capture-tests--image-directory
                                  (getf closed :pathname))))
                           (desktop-conversation-view-release-attachment view)
                           (desktop-conversation-tests--check
                            (desktop-capture-tests--wait-until
                             (lambda ()
                               (null (platform-path-status
                                      *platform* directory :follow-links-p nil)))
                             10)
                            "Closing the window deletes the unsubmitted temporary")
                           (desktop-conversation-tests--check
                            (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                            "Closing the window clears the unsubmitted preview")))
                       (desktop-conversation-tests--check
                        (= 2 (length
                              (desktop-portal-fake-connection-calls connection)))
                        "Removal and close make no additional portal call")
                       (desktop-conversation-tests--check
                        (null (first submits))
                        "Neither capture nor removal sends a chat message")))))
                (desktop-capture-service-close service))))))))
  nil)

(-> test-desktop-composer-submit-capture () null)
(defun test-desktop-composer-submit-capture ()
  "An explicit submit sends one image path and releases it after a terminal outcome."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (let ((subscription (desktop-conversation-tests--subscription))
                     (submits      (list nil))
                     (tasks        (list nil))
                     (mode         (list :success)))
                 (desktop-subscription-install-capture-service subscription service)
                 (test-call-with-function-replacements
                  (list (list 'desktop-subscription-submit
                              (desktop-composer-capture-tests--record-submit
                               submits mode)))
                  (lambda ()
                    (desktop-conversation-tests--with-view
                     subscription
                     (lambda (view)
                       (setf (desktop-conversation-view-worker-function view)
                             (lambda (function) (push function (first tasks))))
                       (let* ((attachment
                                (desktop-composer-capture-tests--capture view tasks connection))
                              (image      (getf attachment :pathname))
                              (directory
                                (desktop-composer-capture-tests--image-directory
                                 image)))
                         (setf (gtk:text-buffer-text
                                (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                               "  explain this  ")
                         (let ((submission-id (desktop-conversation-view-submit view)))
                           (desktop-conversation-tests--check
                            (non-empty-string-p submission-id)
                            "Explicit submit returns its stable submission identifier")
                           (desktop-conversation-tests--check
                            (null (first submits))
                            "Submit only schedules its worker call")
                           (desktop-conversation-tests--check
                            (getf (desktop-conversation-composer-attachment (desktop-conversation-view-composer view))
                                  :capture-id)
                            "The preview remains until the submission is confirmed")
                           (funcall (first (first tasks)))
                           (desktop-main-loop-dispatcher-drain
                            (desktop-conversation-view-dispatcher view))
                           (let ((call (first (first submits))))
                             (desktop-conversation-tests--check
                              (equal "explain this" (getf call :text))
                              "Submit sends the trimmed composer text")
                             (desktop-conversation-tests--check
                              (equal (list image) (getf call :image-pathnames))
                              "Submit sends the exact absolute screenshot path")
                             (desktop-conversation-tests--check
                              (equal submission-id (getf call :submission-id))
                              "Submit uses one stable submission identifier")
                             (desktop-conversation-tests--check
                              (and (eq :prompt (getf call :source))
                                   (null (getf call :steer-p)))
                              "Submit preserves the existing provenance and steering")
                             (desktop-conversation-tests--check
                              (desktop-composer-capture-tests--wait-drained-until
                               view
                               (lambda ()
                                 (null (platform-path-status
                                        *platform* directory :follow-links-p nil)))
                               10)
                              "Confirmed publication deletes the temporary")
                             (desktop-conversation-tests--check
                              (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                              "Confirmed publication clears the preview")
                             (desktop-conversation-tests--check
                              (not (gtk:widget-visible-p
                                    (desktop-conversation-composer-attachment-widget
                                     (desktop-conversation-view-composer view))))
                              "Confirmed publication hides the preview")))
                         (desktop-projection-reset
                          (desktop-conversation-view-projection view)
                          (list :sequence 2 :connection-state :disconnected))
                         (let* ((attachment
                                  (desktop-composer-capture-tests--capture
                                   view tasks connection))
                                (directory
                                  (desktop-composer-capture-tests--image-directory
                                   (getf attachment :pathname)))
                                (before (length (first submits))))
                           (setf (gtk:text-buffer-text
                                  (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                                 "  keep this draft  ")
                           (desktop-conversation-tests--check
                            (null (desktop-conversation-view-submit view))
                            "A disconnected submit claims no success")
                           (desktop-conversation-tests--check
                            (= before (length (first submits)))
                            "A disconnected submit performs no network call")
                           (desktop-conversation-tests--check
                            (equal "  keep this draft  "
                                   (gtk:text-buffer-text
                                    (desktop-conversation-composer-buffer
                                     (desktop-conversation-view-composer view))))
                            "A disconnected submit preserves the exact draft")
                           (desktop-conversation-tests--check
                            (getf (desktop-conversation-composer-attachment (desktop-conversation-view-composer view))
                                  :capture-id)
                            "A disconnected submit preserves the preview")
                           (desktop-conversation-tests--check
                            (eq :file
                                (platform-file-status-kind
                                 (platform-path-status *platform*
                                                       (pathname (getf attachment
                                                                       :pathname)))))
                            "A disconnected submit keeps the temporary")
                           (desktop-conversation-view-release-attachment view)
                           (desktop-capture-tests--wait-until
                            (lambda ()
                              (null (platform-path-status
                                     *platform* directory :follow-links-p nil)))
                            10))
                         (desktop-projection-reset
                          (desktop-conversation-view-projection view)
                          (list :sequence 3 :connection-state :ready))
                         (let* ((attachment
                                  (desktop-composer-capture-tests--capture
                                   view tasks connection))
                                (directory
                                  (desktop-composer-capture-tests--image-directory
                                   (getf attachment :pathname)))
                                (portal-calls
                                  (length
                                   (desktop-portal-fake-connection-calls
                                    connection))))
                           (setf (first mode) ':failure)
                           (setf (gtk:text-buffer-text
                                  (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                                 "validate")
                           (desktop-conversation-view-submit view)
                           (funcall (first (first tasks)))
                           (desktop-main-loop-dispatcher-drain
                            (desktop-conversation-view-dispatcher view))
                           (desktop-conversation-tests--check
                            (desktop-composer-capture-tests--wait-drained-until
                             view
                             (lambda ()
                               (null (platform-path-status
                                      *platform* directory :follow-links-p nil)))
                             10)
                            "Terminal validation failure deletes the temporary")
                           (desktop-conversation-tests--check
                            (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                            "Terminal validation failure clears the preview")
                           (desktop-conversation-tests--check
                            (equal "validate"
                                   (gtk:text-buffer-text
                                    (desktop-conversation-composer-buffer
                                     (desktop-conversation-view-composer view))))
                            "Terminal validation failure preserves the draft")
                           (desktop-conversation-tests--check
                            (gtk:widget-sensitive-p
                             (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                            "Terminal validation failure re-enables capture")
                           (desktop-conversation-tests--check
                            (= portal-calls
                               (length
                                (desktop-portal-fake-connection-calls connection)))
                            "A failed submit never retries the capture")))))))
                (desktop-capture-service-close service))))))))
  nil)

(-> desktop-composer-capture-tests--blocked-provider
    (cons sb-thread:semaphore sb-thread:semaphore) function)
(defun desktop-composer-capture-tests--blocked-provider (blocked entered release)
  "Return a scripted provider that blocks its next turn until RELEASE."
  (lambda (provider conversation &rest arguments)
    (declare (ignore provider conversation arguments))
    (when (first blocked)
      (setf (first blocked) nil)
      (sb-thread:signal-semaphore entered)
      (unless (sb-thread:wait-on-semaphore release :timeout 15)
        (error "The scripted provider was not released.")))
    (agent-test-result "scripted-turn" nil :turn-completion ':end)))

(-> desktop-composer-capture-tests--wait-busy (desktop-conversation-view) boolean)
(defun desktop-composer-capture-tests--wait-busy (view)
  "Drain queued presentation until VIEW's projection reports a busy turn."
  (desktop-composer-capture-tests--wait-drained-until
   view
   (lambda ()
     (desktop-conversation-view--busy-p
      (desktop-projection-state
       (desktop-conversation-view-projection view))))
   15))

(-> test-desktop-composer-capture-survives-reconnect-and-switch () null)
(defun test-desktop-composer-capture-survives-reconnect-and-switch ()
  "Reconnect and channel switch keep an unsubmitted composer capture usable."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server))
     (let* ((entry        (world-client-entry configuration))
            (old-id       (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "capture-reconnect-local-old")))
                                :session-id))
            (new-id       (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "capture-reconnect-local-new")))
                                :session-id))
            (source       (desktop-portal-tests--write-png
                           (merge-pathnames "portal-source.png" root)))
            (connection   (desktop-portal-tests--fake))
            (portal       nil)
            (service      nil)
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier old-id))
            (replacement  nil)
            (local        nil))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf portal  (desktop-portal-create :connection connection)
             service (desktop-capture-service-create configuration portal))
       (unwind-protect
            (progn
              (desktop-subscription-install-capture-service subscription service)
              (desktop-subscription-attach subscription)
              (setf local (desktop-capture-service-capture-local service))
              (let ((image (pathname (getf local :pathname))))
                (test-assert (probe-file image)
                             "the composer owns a local capture before the hiccup")
                (let ((old-connection (channel-subscription-connection subscription)))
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
                  (test-assert (probe-file image)
                               "reconnect cleanup keeps the unsubmitted local capture")
                  (setf replacement
                        (desktop-subscription-switch
                         subscription new-id (desktop-projection-create)))
                  (test-assert (eq service
                                   (desktop-subscription-capture-service replacement))
                               "the replacement owns the same capture service")
                  (test-assert (probe-file image)
                               "channel-switch cleanup keeps the local capture usable")
                  (desktop-capture-service-release service (getf local :id))
                  (test-assert
                   (desktop-capture-tests--wait-until
                    (lambda ()
                      (null (platform-path-status
                             *platform* image :follow-links-p nil)))
                    10)
                   "explicit removal still releases the local capture")))
             (when replacement
               (desktop-subscription-close replacement))
             (unless replacement
               (desktop-subscription-close subscription))
             (desktop-capture-service-close service))))))
  nil)

(-> test-desktop-composer-switch-while-submission-pending () null)
(defun test-desktop-composer-switch-while-submission-pending ()
  "Switching channels after durable admission leaves the composer usable."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (old-id       (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "composer-switch-pending-old")))
                                :session-id))
            (new-id       (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "composer-switch-pending-new")))
                                :session-id))
            (source       (desktop-portal-tests--write-png
                           (merge-pathnames "portal-source.png" root)))
            (connection   (desktop-portal-tests--fake))
            (portal       nil)
            (service      nil)
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier old-id))
            (blocked      (list t))
            (entered      (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore))
            (replacement  nil)
            (switch-task  nil))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf portal  (desktop-portal-create :connection connection)
             service (desktop-capture-service-create configuration portal))
       (unwind-protect
            (progn
              (desktop-subscription-install-capture-service subscription service)
              (desktop-subscription-attach subscription)
              (test-call-with-function-replacements
               (list (list 'provider-stream-turn
                           (desktop-composer-capture-tests--blocked-provider
                            blocked entered release)))
               (lambda ()
                 (desktop-conversation-tests--with-view
                  subscription
                  (lambda (view)
                    (let* ((application
                             (world-host-application
                              (world-server--find-host server old-id)))
                           (tasks (list nil)))
                      (setf (desktop-conversation-view-worker-function view)
                            (lambda (function) (push function (first tasks))))
                      (desktop-subscription-submit subscription "hold for switch"
                                                   :submission-id "hold-switch")
                      (test-assert (sb-thread:wait-on-semaphore entered :timeout 15)
                                   "the old channel turn is active")
                      (test-assert (desktop-composer-capture-tests--wait-busy view)
                                   "the old projection is busy")
                      (let* ((attachment
                               (desktop-composer-capture-tests--capture
                                view tasks connection))
                             (image (pathname (getf attachment :pathname))))
                        (setf (gtk:text-buffer-text
                               (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                              "switch image")
                        (desktop-conversation-view-submit view)
                        (funcall (first (first tasks)))
                        (desktop-main-loop-dispatcher-drain
                         (desktop-conversation-view-dispatcher view))
                        (test-assert
                         (desktop-composer-capture-tests--wait-drained-until
                          view
                          (lambda () (null (probe-file image)))
                          10)
                         "admission released the desktop temporary")
                        (desktop-conversation-view-select-channel view new-id)
                        (setf switch-task (first (first tasks)))
                        (funcall switch-task)
                        (setf replacement
                              (desktop-conversation-view-subscription view))
                        (desktop-main-loop-dispatcher-drain
                         (desktop-conversation-view-dispatcher view))
                        (test-assert (equal new-id
                                            (channel-subscription-identifier
                                             (desktop-conversation-view-subscription
                                              view)))
                                     "the view adopts the replacement channel")
                        (test-assert (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                                     "the pending image does not wedge the composer")
                        (let ((next
                                (desktop-composer-capture-tests--capture
                                 view tasks connection)))
                          (test-assert (non-empty-string-p (getf next :capture-id))
                                       "capture works after the switch")
                          (desktop-conversation-view-remove-attachment
                           view (getf next :capture-id)))
                        (sb-thread:signal-semaphore release)
                        (test-assert
                         (desktop-capture-tests--wait-until
                          (lambda ()
                            (= 1 (desktop-composer-capture-tests--appended-images
                                  application)))
                          20)
                         "the old channel still appends its durable image")
                        (test-assert (= 1 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "the old channel keeps one server-owned copy"))))))))
         (sb-thread:signal-semaphore release)
         (when replacement
           (desktop-subscription-close replacement))
         (unless replacement
           (desktop-subscription-close subscription))
         (desktop-capture-service-close service)))))
  nil)

(-> desktop-composer-capture-tests--artifacts (application) list)
(defun desktop-composer-capture-tests--artifacts (application)
  "Return APPLICATION's prepared conversation image files."
  (let ((root (conversation-image-artifact-root
               (application-conversation application))))
    (if (uiop:directory-exists-p root)
        (uiop:directory-files root "*.png")
        nil)))

(-> desktop-composer-capture-tests--appended-images (application) (integer 0))
(defun desktop-composer-capture-tests--appended-images (application)
  "Return how many durable user images APPLICATION's conversation recorded."
  (hash-table-count
   (conversation-image-artifact-names
    (application-conversation application))))

(-> test-desktop-composer-capture-waits-for-durable-publication () null)
(defun test-desktop-composer-capture-waits-for-durable-publication ()
  "Busy queue and steering submissions hand images to server-owned storage before acknowledgement."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (channel-id   (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "composer-durable-capture")))
                                :session-id))
            (source       (desktop-portal-tests--write-png
                           (merge-pathnames "portal-source.png" root)))
            (connection   (desktop-portal-tests--fake))
            (portal       nil)
            (service      nil)
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier channel-id))
            (blocked      (list t))
            (entered      (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore)))
       (setf (desktop-portal-fake-connection-response-code connection) 0
             (desktop-portal-fake-connection-response-results connection)
             (list (list "uri" "s" (platform-file-uri *platform* source))))
       (setf portal  (desktop-portal-create :connection connection)
             service (desktop-capture-service-create configuration portal))
       (unwind-protect
            (progn
              (desktop-subscription-install-capture-service subscription service)
              (desktop-subscription-attach subscription)
              (test-call-with-function-replacements
               (list (list 'provider-stream-turn
                           (desktop-composer-capture-tests--blocked-provider
                            blocked entered release)))
               (lambda ()
                 (desktop-conversation-tests--with-view
                  subscription
                  (lambda (view)
                    (let* ((application
                             (world-host-application
                              (world-server--find-host server channel-id)))
                           (tasks (list nil)))
                      (setf (desktop-conversation-view-worker-function view)
                            (lambda (function) (push function (first tasks))))
                      (desktop-subscription-submit subscription "hold the turn"
                                                   :submission-id "hold-queue")
                      (test-assert (sb-thread:wait-on-semaphore entered :timeout 15)
                                   "the scripted turn is active")
                      (test-assert (desktop-composer-capture-tests--wait-busy view)
                                   "the projection reports the busy turn")
                      (let* ((attachment
                               (desktop-composer-capture-tests--capture
                                view tasks connection))
                             (image (pathname (getf attachment :pathname))))
                        (setf (gtk:text-buffer-text
                               (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                              "queued image")
                        (desktop-conversation-view-submit view)
                        (funcall (first (first tasks)))
                        (desktop-main-loop-dispatcher-drain
                         (desktop-conversation-view-dispatcher view))
                        (test-assert
                         (desktop-composer-capture-tests--wait-drained-until
                          view (lambda () (null (probe-file image))) 10)
                         "queue acknowledgement releases the desktop temporary")
                        (test-assert (= 1 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "queue admission prepared one server-owned image")
                        (sb-thread:signal-semaphore release)
                        (test-assert
                         (desktop-capture-tests--wait-until
                          (lambda ()
                            (= 1 (desktop-composer-capture-tests--appended-images
                                  application)))
                          20)
                         "the queued turn appends exactly one image")
                        (test-assert (= 1 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "the queued turn reuses the prepared artifact"))
                      (setf (first blocked) t)
                      (setf (desktop-conversation-composer-steer-p (desktop-conversation-view-composer view)) t)
                      (desktop-subscription-submit subscription "hold for steering"
                                                   :submission-id "hold-steering")
                      (test-assert (sb-thread:wait-on-semaphore entered :timeout 15)
                                   "the second scripted turn is active")
                      (test-assert (desktop-composer-capture-tests--wait-busy view)
                                   "the projection reports the second busy turn")
                      (let* ((attachment
                               (desktop-composer-capture-tests--capture
                                view tasks connection))
                             (image (pathname (getf attachment :pathname))))
                        (setf (gtk:text-buffer-text
                               (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                              "steered image")
                        (desktop-conversation-view-submit view)
                        (funcall (first (first tasks)))
                        (desktop-main-loop-dispatcher-drain
                         (desktop-conversation-view-dispatcher view))
                        (test-assert
                         (desktop-composer-capture-tests--wait-drained-until
                          view (lambda () (null (probe-file image))) 10)
                         "steering acknowledgement releases the desktop temporary")
                        (test-assert (= 2 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "steering admission prepared one server-owned image")
                        (sb-thread:signal-semaphore release)
                        (test-assert
                         (desktop-capture-tests--wait-until
                          (lambda ()
                            (= 2 (desktop-composer-capture-tests--appended-images
                                  application)))
                          20)
                         "the steered turn appends exactly one image")
                        (test-assert (= 2 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "the steered turn reuses the prepared artifact"))
                      (let* ((attachment
                               (desktop-composer-capture-tests--capture
                                view tasks connection))
                             (image (pathname (getf attachment :pathname))))
                        (setf (first blocked) nil)
                        (setf (gtk:text-buffer-text
                               (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                              "ordinary prompt image")
                        (desktop-conversation-view-submit view)
                        (funcall (first (first tasks)))
                        (desktop-main-loop-dispatcher-drain
                         (desktop-conversation-view-dispatcher view))
                        (test-assert
                         (desktop-composer-capture-tests--wait-drained-until
                          view (lambda () (null (probe-file image))) 10)
                         "prompt acknowledgement releases the desktop temporary")
                        (test-assert
                         (desktop-capture-tests--wait-until
                          (lambda ()
                            (= 3 (desktop-composer-capture-tests--appended-images
                                  application)))
                          20)
                         "the ordinary prompt appends exactly one image")
                        (test-assert (= 3 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "the prompt reuses the prepared artifact"))
                      (let ((bad (merge-pathnames "not-an-image.txt" root)))
                        (with-open-file (stream bad :direction ':output
                                                    :if-exists ':supersede)
                          (write-string "not an image" stream))
                        (test-assert
                         (handler-case
                             (progn
                               (desktop-subscription-submit
                                subscription "bad" :image-pathnames
                                (list (namestring bad))
                                :submission-id "bad-image")
                               nil)
                           (world-terminal-error ()
                             t))
                         "terminal image validation failure reaches the client")
                        (test-assert (= 3 (length
                                           (desktop-composer-capture-tests--artifacts
                                            application)))
                                     "terminal validation failure leaves no artifact"))))))))
         (sb-thread:signal-semaphore release)
         (desktop-subscription-close subscription)
         (desktop-capture-service-close service)))))
  nil)

(-> test-desktop-composer-close-after-interrupted-submit () null)
(defun test-desktop-composer-close-after-interrupted-submit ()
  "Window close remains bounded and releases a capture whose submit outcome is unknown."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (let ((subscription (desktop-conversation-tests--subscription))
                     (tasks        (list nil)))
                 (desktop-subscription-install-capture-service subscription service)
                 (test-call-with-function-replacements
                  (list (list 'desktop-subscription-submit
                              (lambda (subscription text &key image-pathnames
                                                           source steer-p submission-id)
                                (declare (ignore subscription text image-pathnames
                                                 source steer-p))
                                (error 'world-terminal-request-interrupted
                                       :message      "The submit reply was interrupted."
                                       :operation    ':client
                                       :identifier   1
                                       :command      ':submit
                                       :reconnect-id (or submission-id "unknown")))))
                  (lambda ()
                    (desktop-conversation-tests--with-view
                     subscription
                     (lambda (view)
                       (setf (desktop-conversation-view-worker-function view)
                             (lambda (function) (push function (first tasks))))
                       (let* ((attachment
                                (desktop-composer-capture-tests--capture
                                 view tasks connection))
                              (image (pathname (getf attachment :pathname))))
                         (setf (gtk:text-buffer-text
                                (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                               "interrupted image")
                         (desktop-conversation-view-submit view)
                         (funcall (first (first tasks)))
                         (desktop-main-loop-dispatcher-drain
                          (desktop-conversation-view-dispatcher view))
                         (test-assert (probe-file image)
                                      "an interrupted submit keeps the desktop capture")
                         (test-assert
                          (equal "interrupted image"
                                 (gtk:text-buffer-text
                                  (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
                          "an interrupted submit keeps the draft")
                         (test-assert
                          (non-empty-string-p
                           (getf (desktop-conversation-composer-attachment (desktop-conversation-view-composer view))
                                 :capture-id))
                          "an interrupted submit keeps the preview")
                         (setf (first tasks) nil)
                         (desktop-conversation-tests--click
                          (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                         (test-assert (null (first tasks))
                                      "an attached preview blocks a second capture")
                         (let ((teardown
                                 (desktop-application--close-view-async view)))
                           (test-assert
                            (desktop-capture-tests--wait-until
                             (lambda () (not (sb-thread:thread-alive-p teardown)))
                             10)
                            "window close finishes without waiting for a turn")
                           (sb-thread:join-thread teardown)
                           (test-assert
                            (desktop-capture-tests--wait-until
                             (lambda ()
                               (null (platform-path-status
                                      *platform* image :follow-links-p nil)))
                             10)
                            "window close releases the interrupted capture")))))))
                (desktop-capture-service-close service))))))))
  nil)

(-> test-desktop-composer-capture-preview-decodes-off-main () null)
(defun test-desktop-composer-capture-preview-decodes-off-main ()
  "Screenshot decode runs on the capture worker; GTK installs only the texture."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (let ((subscription  (desktop-conversation-tests--subscription))
                     (tasks         (list nil))
                     (decode-thread nil)
                     (texture       nil)
                     (main-thread   nil)
                     (make-texture  (symbol-function 'gdk:make-texture)))
                 (desktop-subscription-install-capture-service subscription service)
                 (test-call-with-function-replacements
                  (list (list 'gdk:make-texture
                              (lambda (&key path &allow-other-keys)
                                (setf decode-thread (current-thread)
                                      texture      (funcall make-texture :path path))
                                texture)))
                  (lambda ()
                    (desktop-conversation-tests--with-view
                     subscription
                     (lambda (view)
                       (setf main-thread (current-thread)
                             (desktop-conversation-view-worker-function view)
                             (lambda (function) (push function (first tasks))))
                       (setf (first tasks) nil)
                       (desktop-conversation-tests--click
                        (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                       (let ((worker
                               (sb-thread:make-thread
                                (lambda () (funcall (first (first tasks))))
                                :name "Autolith preview decode test")))
                         (sb-thread:join-thread worker))
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher view))
                       (let ((attachment
                               (desktop-conversation-composer-attachment (desktop-conversation-view-composer view))))
                         (test-assert (and decode-thread
                                           (not (eq decode-thread main-thread)))
                                      "decode runs off the GTK main loop")
                         (test-assert
                          (desktop-conversation-tests--same-widget-p
                           texture
                           (gtk:picture-paintable
                            (desktop-conversation-composer-attachment-preview (desktop-conversation-view-composer view))))
                          "the decoded texture is installed on the preview")
                         (test-assert (gtk:widget-visible-p
                                       (desktop-conversation-composer-attachment-widget
                                        (desktop-conversation-view-composer view)))
                                      "the decoded preview stays visible")
                         (desktop-conversation-view-remove-attachment
                          view (getf attachment :capture-id))))))))
            (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-composer-in-flight-submission-guards () null)
(defun test-desktop-composer-in-flight-submission-guards ()
  "Double submit, double capture, and removal before acknowledgement settle once."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-capture-tests--call-with-profile
      root
      (lambda (profile)
        (let* ((source     (desktop-portal-tests--write-png
                            (merge-pathnames "portal-source.png" root)))
               (connection nil)
               (portal     nil)
               (service    nil))
          (multiple-value-setq (portal connection)
            (desktop-capture-tests--portal source :response-code 0))
          (setf service (desktop-capture-service-create profile portal))
          (unwind-protect
               (let ((subscription (desktop-conversation-tests--subscription))
                     (submits      (list nil))
                     (tasks        (list nil)))
                 (desktop-subscription-install-capture-service subscription service)
                 (test-call-with-function-replacements
                  (list
                   (list 'desktop-subscription-submit
                         (desktop-composer-capture-tests--record-submit
                          submits (list :success))))
                  (lambda ()
                    (desktop-conversation-tests--with-view
                     subscription
                     (lambda (view)
                       (setf (desktop-conversation-view-worker-function view)
                             (lambda (function) (push function (first tasks))))
                       (setf (first tasks) nil
                             (desktop-portal-fake-connection-emitted-p connection) nil
                             (desktop-portal-fake-connection-handle-path connection) nil)
                       (desktop-conversation-tests--click
                        (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                       (desktop-conversation-tests--click
                        (desktop-conversation-composer-capture-button (desktop-conversation-view-composer view)))
                       (desktop-conversation-tests--check
                        (eql 1 (length (first tasks)))
                        "two rapid Capture clicks schedule one portal capture")
                       (funcall (first (first tasks)))
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher view))
                       (desktop-conversation-tests--check
                        (= 1 (length
                              (desktop-portal-fake-connection-calls connection)))
                        "two rapid Capture clicks make one portal request")
                       (let* ((attachment
                                (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                              (image     (getf attachment :pathname))
                              (directory
                                (desktop-composer-capture-tests--image-directory
                                 image))
                              (buffer
                                (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
                         (setf (first tasks) nil
                               (gtk:text-buffer-text buffer) "  double  ")
                         (let ((first-id (desktop-conversation-view-submit view)))
                           (desktop-conversation-tests--check
                            (non-empty-string-p first-id)
                            "the first Enter schedules a submission")
                           (desktop-conversation-tests--check
                            (null (desktop-conversation-view-submit view))
                            "a second Enter is ignored while admission is pending")
                           (desktop-conversation-tests--check
                            (eql 1 (length (first tasks)))
                            "only one submission worker is scheduled")
                           (desktop-conversation-tests--click
                            (desktop-conversation-composer-remove-attachment-button
                             (desktop-conversation-view-composer view)))
                           (desktop-conversation-tests--check
                            (and (desktop-conversation-composer-attachment (desktop-conversation-view-composer view))
                                 (probe-file (pathname image)))
                            "Remove before acknowledgement keeps the server-needed temporary")
                           (funcall (first (first tasks)))
                           (desktop-main-loop-dispatcher-drain
                            (desktop-conversation-view-dispatcher view))
                           (desktop-conversation-tests--check
                            (eql 1 (length (first submits)))
                            "exactly one submission is transmitted")
                           (desktop-conversation-tests--check
                            (equal (list image)
                                   (getf (first (first submits))
                                         :image-pathnames))
                            "the single submission carries the exact image")
                           (desktop-conversation-tests--check
                            (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer view)))
                            "the terminal outcome clears the attachment")
                           (desktop-conversation-tests--check
                            (equal "" (gtk:text-buffer-text buffer))
                            "the admitted draft clears")
                           (desktop-conversation-tests--check
                            (desktop-composer-capture-tests--wait-drained-until
                             view
                             (lambda ()
                               (null (platform-path-status
                                      *platform* directory :follow-links-p nil)))
                             10)
                            "the terminal outcome releases the temporary")
                           (let ((next (desktop-composer-capture-tests--capture
                                        view tasks connection)))
                             (desktop-conversation-tests--check
                              (non-empty-string-p (getf next :capture-id))
                              "Capture works after the submission settles")
                             (desktop-conversation-tests--check
                              (= 2 (length
                                    (desktop-portal-fake-connection-calls
                                     connection)))
                              "the recovered capture makes one more portal request")
                             (let ((next-path (pathname (getf next :pathname))))
                               (desktop-conversation-view-remove-attachment
                                view (getf next :capture-id))
                               (desktop-conversation-tests--check
                                (desktop-capture-tests--wait-until
                                 (lambda ()
                                   (null (platform-path-status
                                          *platform* next-path
                                          :follow-links-p nil)))
                                 10)
                                "the recovered preview can still be removed"))))))))))
               (desktop-capture-service-close service)))))))
  nil)

(-> test-desktop-composer-disconnect-preserves-draft () null)
(defun test-desktop-composer-disconnect-preserves-draft ()
  "A real unexpected close switches the view to disconnected and keeps the typed draft."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server))
     (let* ((entry        (world-client-entry configuration))
            (channel-id   (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace
                                              root "composer-disconnect-draft")))
                                :session-id))
            (attempted    (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore))
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier      channel-id
                           :sleep-function
                           (lambda (delay)
                             (declare (ignore delay))
                             (sb-thread:signal-semaphore attempted)
                             (sb-thread:wait-on-semaphore release :timeout 15))
                           :random-function
                           (lambda (limit)
                             (declare (ignore limit))
                             0.5))))
       (unwind-protect
            (progn
              (desktop-subscription-attach subscription)
              (desktop-conversation-tests--with-view
               subscription
               (lambda (view)
                 (let ((buffer     (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                       (projection (desktop-conversation-view-projection view))
                       (old        (channel-subscription-connection subscription)))
                   (setf (gtk:text-buffer-text buffer) "keep this draft")
                   (world-terminal-client-close old)
                   (desktop-conversation-tests--check
                    (sb-thread:wait-on-semaphore attempted :timeout 10)
                    "the real unexpected close starts a controlled reconnect")
                   (desktop-conversation-tests--check
                    (desktop-capture-tests--wait-until
                     (lambda ()
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher view))
                       (eq :disconnected
                           (getf (desktop-projection-state projection)
                                 :connection-state)))
                     10)
                    "the projection reports disconnected before the fresh snapshot")
                   (desktop-conversation-view--render view)
                   (desktop-conversation-tests--check
                    (eq :disconnected
                        (getf (desktop-projection-state projection) :avatar))
                    "the avatar reports disconnected")
                   (desktop-conversation-tests--check (null (desktop-conversation-view-submit view))
                                "a disconnected submit claims no success")
                   (desktop-conversation-tests--check
                    (equal "keep this draft" (gtk:text-buffer-text buffer))
                    "the disconnected submit preserves the exact draft")
                   (sb-thread:signal-semaphore release)
                   (desktop-conversation-tests--check
                    (desktop-capture-tests--wait-until
                     (lambda ()
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher view))
                       (eq :ready
                           (getf (desktop-projection-state projection)
                                 :connection-state)))
                     10)
                    "reconnection installs the fresh ready snapshot")
                   (desktop-conversation-tests--check
                    (equal "keep this draft" (gtk:text-buffer-text buffer))
                    "reconnection preserves the unsent draft")))))
         (sb-thread:signal-semaphore release)
         (desktop-subscription-close subscription)))))
  nil)
