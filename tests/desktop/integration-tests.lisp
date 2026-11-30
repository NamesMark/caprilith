(in-package #:autolith)

;;;; -- Desktop Shell Integration Tests --

(-> desktop-integration-tests--record (configuration string) cons)
(defun desktop-integration-tests--record (configuration channel)
  "Return CHANNEL's hosted endpoint record."
  (world-terminal--find-record configuration channel))

(-> desktop-integration-tests--message-p (list string) boolean)
(defun desktop-integration-tests--message-p (state text)
  "Return whether STATE's projected history contains TEXT."
  (some (lambda (message)
          (let ((properties
                  (and (listp message)
                       (if (evenp (length message))
                           message
                           (rest message)))))
            (and (proper-list-p properties)
                 (or (equal text (getf properties :text))
                     (equal text (getf properties :content))))))
        (getf state :messages)))

(-> desktop-integration-tests--answer
    (configuration string &key (:approval string) (:value string)) null)
(defun desktop-integration-tests--answer (configuration channel &key approval value)
  "Answer APPROVAL on CHANNEL from a separate world client."
  (let ((connection (world-terminal-client-connect
                     (desktop-integration-tests--record configuration channel)
                     :name      "desktop verification"
                     :arguments '(:presents-p nil))))
    (unwind-protect
         (world-terminal-client-call connection ':answer
                                     :approval approval :value value)
      (world-terminal-client-close connection)))
  nil)

(-> desktop-integration-tests--ask-approval (application) t)
(defun desktop-integration-tests--ask-approval (application)
  "Ask APPLICATION for one scripted approval and return the chosen value."
  (application-select-approval
   application
   :kind  ':command
   :title "Long-running probe"
   :entry "Run the scripted probe"
   :items (list (list :name "once" :description "allow once")
                (list :name "deny" :description "deny"))))

(-> test-desktop-close-preserves-world-job () null)
(defun test-desktop-close-preserves-world-job ()
  "Closing the desktop leaves the world, its agent and a running job alive."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (channel      (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace root "desktop-job")))
                                :session-id))
            (host         (world-server--find-host server channel))
            (application  (world-host-application host))
            (orchestrator (or (application--task-orchestrator application)
                              (application-task-presentation-orchestrator application)))
            (agent        (application-agent application))
            (entered      (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore))
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier channel)))
       (unwind-protect
            (progn
              (desktop-subscription-attach subscription)
              (let ((job
                      (first
                       (job-pool-submit-batch
                        (task-orchestrator-execution-pool orchestrator)
                        (list
                         (list :name     "probe"
                               :root-identifier
                               (conversation-identifier
                                (agent-conversation agent))
                               :initargs (list :tool-name    "probe"
                                               :summary      "Scripted long-running probe"
                                               :orchestrator orchestrator
                                               :execution-identifier
                                               (make-identifier))
                               :function
                               (lambda (candidate)
                                 (declare (ignore candidate))
                                 (sb-thread:signal-semaphore entered)
                                 (sb-thread:wait-on-semaphore release)
                                 :finished)))))))
                (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                             "the scripted world job starts and holds")
                (test-assert (find job (task-orchestrator-list-visible-jobs
                                        orchestrator agent)
                                   :test #'eq)
                             "the world agent owns the submitted job")
                (desktop-subscription-close subscription)
                (test-assert (world-host-live-p host)
                             "closing the desktop leaves the channel hosted")
                (test-assert (eq ':running (job-state job))
                             "the world job keeps running after the desktop closes")
                (let ((verifier (world-terminal-client-connect
                                 (desktop-integration-tests--record
                                  configuration channel)
                                 :name      "job verifier"
                                 :arguments '(:presents-p nil))))
                  (unwind-protect
                       (let* ((reply (world-terminal-client-call verifier ':jobs))
                              (items (getf (getf (getf reply ':result) ':value) ':items)))
                         (test-assert
                          (find (session-job-identifier job) items
                                :key  (lambda (item) (getf item :id))
                                :test #'string=)
                          "another client still lists the running job"))
                    (world-terminal-client-close verifier)))
                (sb-thread:signal-semaphore release)
                (multiple-value-bind (snapshot terminal-p)
                    (job-await job :timeout-seconds 10)
                  (test-assert (and terminal-p
                                    (eq ':completed (getf snapshot :state)))
                               "the job finishes independently of the closed desktop"))))
         (ignore-errors (sb-thread:signal-semaphore release))
         (ignore-errors (desktop-subscription-close subscription))))))
  nil)

(-> test-desktop-fresh-reconnect-integration () null)
(defun test-desktop-fresh-reconnect-integration ()
  "An unexpectedly killed attachment reattaches with fresh history and approval."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((world-entry (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open
                                      world-entry
                                      (world-tests--workspace root "desktop-reconnect")))
                               :session-id))
            (host        (world-server--find-host server channel))
            (application (world-host-application host))
            (attempted   (sb-thread:make-semaphore))
            (release     (sb-thread:make-semaphore))
            (projection  (desktop-projection-create))
            (subscription
              (desktop-subscription-create
               configuration projection
               :identifier      channel
               :sleep-function
               (lambda (delay)
                 (declare (ignore delay))
                 (sb-thread:signal-semaphore attempted)
                 (sb-thread:wait-on-semaphore release))
               :random-function (lambda (limit) (declare (ignore limit)) 0.5)))
            (asker       nil)
            (approval-id nil)
            (keeper      nil))
       (unwind-protect
            (progn
              (desktop-subscription-attach subscription)
              (setf keeper (world-terminal-client-connect
                            (desktop-integration-tests--record
                             configuration channel)
                            :name      "approval keeper"
                            :arguments '(:presents-p nil)))
              (conversation-append-user-message
               (application-conversation application) "before the outage")
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (desktop-integration-tests--message-p
                   (desktop-projection-state projection) "before the outage"))
                10)
               "the attached desktop projects initial history")
              (let ((labels
                      (mapcar #'desktop-conversation-view--message-label

                              (getf (desktop-projection-state projection)
                                    :messages))))
                (test-assert
                 (find-if (lambda (label)
                            (search "before the outage" label))
                          labels)
                 "a durable live record renders as history text"))
              (let ((channels
                      (desktop-conversation-view--conversations
                       (desktop-projection-state projection))))
                (test-assert
                 (and (not (eq (first channels) :items))
                      (every #'listp channels))
                 "the real conversations page reaches the sidebar normalized"))
              (let ((jobs
                      (desktop-operations-view--jobs
                       (desktop-projection-state projection))))
                (test-assert
                 (or (null jobs) (every #'listp jobs))
                 "the real jobs page reaches the operations view normalized"))
              (world-terminal-client-close
               (channel-subscription-connection subscription))
              (test-assert (sb-thread:wait-on-semaphore attempted :timeout 10)
                           "the killed attachment starts a controlled reconnect")
              (conversation-append-user-message
               (application-conversation application) "after the outage")
              (setf asker (make-thread
                           (lambda ()
                             (desktop-integration-tests--ask-approval application))
                           :name "desktop reconnect approval asker"))
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (with-lock-held ((client-hub-lock
                                    (application-client-hub application)))
                    (not (null (client-hub-approval
                                (application-client-hub application))))))
                10)
               "the world holds an approval while the desktop is detached")
              (sb-thread:signal-semaphore release)
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (let ((state (desktop-projection-state projection)))
                    (and (desktop-integration-tests--message-p
                          state "after the outage")
                         (getf state :pending-approval))))
                15)
               "the reconnection installs fresh history and the pending approval")
              (setf approval-id
                    (getf (getf (desktop-projection-state projection)
                                :pending-approval)
                          :id))
              (test-assert (non-empty-string-p approval-id)
                           "the fresh snapshot names the authoritative approval")
              (desktop-integration-tests--answer
               configuration channel :approval approval-id :value "once")
              (join-thread asker)
              (setf asker nil)
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (null (getf (desktop-projection-state projection)
                              :pending-approval)))
                10)
               "answering the fresh approval settles it in the projection"))
         (ignore-errors (sb-thread:signal-semaphore release))
         (when (and asker
                    (thread-alive-p asker)
                    approval-id)
           (ignore-errors
            (desktop-integration-tests--answer
             configuration channel :approval approval-id :value "deny")))
         (when asker
           (ignore-errors (sb-thread:join-thread asker :timeout 5 :default nil)))
         (when keeper
           (ignore-errors (world-terminal-client-close keeper)))
         (ignore-errors (desktop-subscription-close subscription))))))
  nil)

(-> test-desktop-application-teardown-during-reconnect () null)
(defun test-desktop-application-teardown-during-reconnect ()
  "Window teardown never joins a reconnecting attachment on the GTK loop."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry           (world-client-entry configuration))
            (channel         (getf (rest (world-server-tests--open
                                          entry (world-tests--workspace root "desktop-teardown")))
                                   :session-id))
            (host            (world-server--find-host server channel))
            (application     (world-host-application host))
            (orchestrator    (or (application--task-orchestrator application)
                                 (application-task-presentation-orchestrator application)))
            (conversation-id
              (conversation-identifier
               (agent-conversation (application-agent application))))
            (entered         (sb-thread:make-semaphore))
            (release         (sb-thread:make-semaphore))
            (backoff         (sb-thread:make-semaphore))
            (backoff-release (sb-thread:make-semaphore))
            (subscription
              (desktop-subscription-create
               configuration (desktop-projection-create)
               :identifier      channel
               :sleep-function
               (lambda (delay)
                 (declare (ignore delay))
                 (sb-thread:signal-semaphore backoff)
                 (sb-thread:wait-on-semaphore backoff-release))
               :random-function (lambda (limit) (declare (ignore limit)) 0.5)))
            (worker          nil)
            (job             nil))
       (unwind-protect
            (progn
              (desktop-subscription-attach subscription)
              (setf job
                    (first
                     (job-pool-submit-batch
                      (task-orchestrator-execution-pool orchestrator)
                      (list
                       (list :name            "teardown-probe"
                             :root-identifier conversation-id
                             :initargs        (list :orchestrator orchestrator
                                                    :execution-identifier
                                                    (make-identifier)
                                                    :tool-name    "teardown-probe"
                                                    :summary      "Teardown probe")
                             :function
                             (lambda (candidate)
                               (declare (ignore candidate))
                               (sb-thread:signal-semaphore entered)
                               (sb-thread:wait-on-semaphore release)
                               :finished))))))
              (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                           "the world job starts before teardown")
              (world-terminal-client-close
               (channel-subscription-connection subscription))
              (test-assert (sb-thread:wait-on-semaphore backoff :timeout 10)
                           "the attachment is reconnecting inside its backoff")
              (let ((*desktop-application-smoke-test-observer*
                      (lambda (window)
                        (let* ((view (desktop-conversation-view-create subscription))
                               (dispatcher
                                 (desktop-conversation-view-dispatcher view)))
                          (setf worker
                                (desktop-application--close-view-async view))
                          (test-assert (and worker
                                            (not (eq worker (current-thread))))
                                       "teardown runs on a worker, not the GTK thread")
                          (test-assert (desktop-main-loop-dispatcher-closed-p dispatcher)
                                       "the dispatcher closes before asynchronous teardown"))
                        (gtk:window-close window))))
                (desktop-application-run :smoke-test-p t))
              (test-assert (and worker (thread-alive-p worker))
                           "the GTK loop returns while the backoff teardown is still running")
              (test-assert (world-host-live-p host)
                           "the world channel survives desktop teardown")
              (test-assert (eq ':running (job-state job))
                           "the world job survives desktop teardown")
              (sb-thread:signal-semaphore backoff-release)
              (sb-thread:join-thread worker)
              (test-assert (channel-subscription-closed-p subscription)
                           "the background teardown completes once the backoff releases"))
         (ignore-errors (sb-thread:signal-semaphore backoff-release))
         (ignore-errors (sb-thread:signal-semaphore release))
         (when worker
           (ignore-errors (sb-thread:join-thread worker :timeout 10 :default nil)))
         (when job
           (ignore-errors (job-await job :timeout-seconds 10)))
         (ignore-errors (desktop-subscription-close subscription))))))
  nil)
