(in-package #:autolith)

;;;; -- Desktop Application --

(defvar *desktop-application-smoke-test-observer* nil
  "Receives the presented window during an automated smoke run.

The desktop test binds a function that inspects and closes the window on the
GTK thread. Without an observer the smoke run closes the window at once.")

(-> desktop-application--avatar-clicked (desktop-avatar desktop-conversation-view) null)
(defun desktop-application--avatar-clicked (avatar view)
  "Grin at the user and focus the composer without sending anything."
  (desktop-avatar-play avatar :grin)
  (desktop-conversation-view-focus-composer view)
  nil)

(-> desktop-application--wire-avatar (desktop-avatar desktop-conversation-view) null)
(defun desktop-application--wire-avatar (avatar view)
  "Attach AVATAR to VIEW and react when it is clicked."
  (desktop-conversation-view-set-avatar view avatar)
  (let ((controller (gtk:make-gesture-click)))
    (gtk:connect controller "pressed"
                 (lambda (controller n-press x y)
                   (declare (ignore controller n-press x y))
                   (desktop-application--avatar-clicked avatar view)))
    (gtk:widget-add-controller (desktop-avatar-widget avatar) controller))
  nil)

(-> desktop-application--open-channel (configuration) string)
(defun desktop-application--open-channel (configuration)
  "Open the latest channel of CONFIGURATION's running world and return its identity."
  (unless (world-client-entry configuration)
    (error 'desktop-world-unavailable
           :message "No Autolith world is running. Start Autolith first."))
  (multiple-value-bind (channel started-p)
      (desktop-world-channel-open
       configuration
       :directory         (config :working-directory configuration)
       :latest-p          t
       :attach-expected-p nil)
    (declare (ignore started-p))
    channel))


;;;; -- Headless Desktop Smoke Surface --

(defparameter *desktop-application-smoke-functions*
  '(desktop-child-main
    desktop-application-run
    desktop-application-smoke-surface
    desktop-generation-publish
    desktop-projection-create
    desktop-projection-reset
    desktop-projection-state
    desktop-projection-note-submission
    desktop-avatar-create
    desktop-avatar-set-state
    desktop-subscription-create
    desktop-conversation-view-create
    desktop-operations-view-create
    desktop-shell-create
    desktop-mutation-view-create)
  "The desktop entry points a replayed image must keep defined.")

(defparameter *desktop-application-smoke-classes*
  '(desktop-profile
    desktop-projection
    desktop-avatar
    desktop-commit-controller
    desktop-subscription
    desktop-conversation-view
    desktop-operations-view
    desktop-shell)
  "The desktop classes a replayed image must keep defined.")

(-> desktop-application--smoke-failure (string &rest t) null)
(defun desktop-application--smoke-failure (control &rest arguments)
  "Signal a bounded desktop smoke-surface failure."
  (error 'image-commit-error
         :message   (apply #'format nil control arguments)
         :tool-name "caprilith desktop smoke"
         :pathname  nil
         :stage     ':surface-battery))

(-> desktop-application--smoke-missing () list)
(defun desktop-application--smoke-missing ()
  "Return the required desktop functions and classes this image lacks."
  (append
   (loop for name in *desktop-application-smoke-functions*
         unless (fboundp name)
           collect name)
   (loop for name in *desktop-application-smoke-classes*
         unless (find-class name nil)
           collect name)))

(-> desktop-application--smoke-checks () null)
(defun desktop-application--smoke-checks ()
  "Exercise pure projection and avatar behavior without opening a window."
  (let ((projection (desktop-projection-create)))
    (unless (desktop-projection-p projection)
      (desktop-application--smoke-failure
       "The desktop projection smoke creation returned no projection."))
    (let ((state (desktop-projection-state projection)))
      (unless (eq (getf state :connection-state) ':disconnected)
        (desktop-application--smoke-failure
         "A fresh desktop projection must report a disconnected channel.")))
    (desktop-projection-reset projection
                              (list :connection-state ':ready :entries nil))
    (let ((state (desktop-projection-state projection)))
      (unless (eq (getf state :connection-state) ':ready)
        (desktop-application--smoke-failure
         "A reset desktop projection must apply its connection state."))
      (unless (eq (getf state :avatar) ':idle)
        (desktop-application--smoke-failure
         "A connected idle desktop projection must select the idle avatar.")))
    (desktop-projection-note-submission projection "smoke-submission")
    (desktop-projection-note-submission projection "smoke-submission")
    (unless (= (length (getf (desktop-projection-state projection)
                             :submission-ids))
               1)
      (desktop-application--smoke-failure
       "Desktop submission recording must be idempotent.")))
  (unless (and (member :idle +desktop-avatar-states+ :test #'eq)
               (every #'desktop-avatar--animated-state-p
                      +desktop-avatar-states+))
    (desktop-application--smoke-failure
     "Every desktop avatar state, including sleep and glitch, must animate."))
  (multiple-value-bind (red green blue)
      (desktop-avatar--state-color :idle)
    (unless (and (numberp red) (numberp green) (numberp blue))
      (desktop-application--smoke-failure
       "The desktop avatar color table is incomplete.")))
  nil)

(-> desktop-application-smoke-surface () null)
(defun desktop-application-smoke-surface ()
  "Verify required desktop definitions and pure behavior without a window."
  (let ((missing (desktop-application--smoke-missing)))
    (when missing
      (desktop-application--smoke-failure
       "The replayed desktop image is missing definitions: ~{~(~A~)~^, ~}."
       missing)))
  (desktop-application--smoke-checks)
  nil)

(-> desktop-application--install-capture-service
    (desktop-conversation-view (option desktop-profile))
    null)
(defun desktop-application--install-capture-service (view desktop-profile)
  "Create VIEW's capture service on this worker and install it before attachment.

A retried attachment keeps the service already installed, because each service
owns a worker thread."
  (let ((subscription (desktop-conversation-view-subscription view)))
    (when (and desktop-profile
               (null (desktop-subscription-capture-service subscription)))
      (desktop-subscription-install-capture-service
       subscription
       (handler-case
           (desktop-capture-service-create
            desktop-profile nil
            :portal-function (lambda () (desktop-portal-create)))
         (error ()
           nil)))))
  nil)

(-> desktop-application--attach
    (desktop-conversation-view configuration (option desktop-profile))
    null)
(defun desktop-application--attach (view configuration desktop-profile)
  "Open and attach VIEW's world channel from a worker.

The GTK callback only schedules this worker; root negotiation, startup cleanup,
portal acquisition and attachment all run here. A missing world gets the
start-world copy, while any other attach failure gets the generic channel-attach
Retry. The desktop never starts a world."
  (desktop-conversation-view--post-worker
   view
   (lambda ()
     (handler-case
         (let ((channel (desktop-application--open-channel configuration)))
           (desktop-application--install-capture-service
            view desktop-profile)
           (desktop-conversation-view--replace-channel view channel))
       (error (condition)
         (desktop-conversation-view--post-main
          view
          (lambda ()
            (let ((retry (lambda ()
                           (desktop-application--attach
                            view configuration desktop-profile))))
              (if (typep condition 'desktop-world-unavailable)
                  (desktop-conversation-view-show-missing-world view retry)
                  (progn
                    (desktop-conversation-view-show-attach-failure view retry)
                    (desktop-conversation-view--set-status
                     view (princ-to-string condition)))))))))))
  nil)

(-> desktop-child-restart-request-function
    (desktop-commit-controller)
    function)
(defun desktop-child-restart-request-function (controller)
  "Return the boundary the desktop window polls for CONTROLLER's restart request."
  (lambda ()
    (desktop-commit-controller-restart-request controller)))

(-> desktop-child-exit-code (t) integer)
(defun desktop-child-exit-code (outcome)
  "Return the child process status for OUTCOME."
  (if (eq outcome ':restart-requested)
      *desktop-child-restart-exit-code*
      0))

(-> desktop-child-main (&key (:profile string) (:smoke-test-p boolean)) integer)
(defun desktop-child-main (&key (profile "default") smoke-test-p)
  "Load PROFILE's selected generation, run its window, and return the exit status.

Reconciliation precedes replay. A replay that returns failures, or installs a
generation other than the selected one, never reaches the window or readiness.
A controller request to restart after an unrecoverable live restoration failure
exits with the explicit restart status."
  (let* ((desktop-profile       (desktop-profile-create :profile profile))
         (desktop-configuration (desktop-profile-configuration desktop-profile))
         (configuration         (configuration-create
                                 :defer-provider-validation-p t))
         (selected              (desktop-generation-reconcile desktop-profile)))
    (let ((failures (image-state-load desktop-configuration)))
      (when failures
        (error 'image-commit-error
               :message   (format nil
                                  "Caprilith profile ~A could not replay its selected generation: ~A"
                                  profile (rest (first failures)))
               :tool-name "caprilith desktop"
               :pathname  nil
               :stage     ':startup-replay)))
    (unless (string= (or *active-image-commit-identifier*
                         *desktop-child-base-generation*)
                     (desktop-generation-label selected))
      (error 'image-commit-error
             :message   "Caprilith replayed a generation other than the selected one."
             :tool-name "caprilith desktop"
             :pathname  nil
             :stage     ':startup-replay))
    (let* ((controller
             (desktop-commit-controller-create
              desktop-profile
              :publish-function #'desktop-generation-publish
              :probe-function   #'desktop-replay-probe))
           (generation          (desktop-generation-label selected))
           (previous-profile    *desktop-process-profile*)
           (previous-controller *desktop-process-controller*))
      (unwind-protect
           (progn
             (setf *desktop-process-profile*    desktop-profile
                   *desktop-process-controller* controller)
             (desktop-child-exit-code
              (desktop-application-run
               :profile         profile
               :configuration   configuration
               :desktop-profile desktop-profile
               :smoke-test-p    smoke-test-p
               :controller      controller
               :ready-function
               (lambda ()
                 (format *standard-output* "~A ~A~%"
                         *desktop-child-ready-marker* generation)
                 (finish-output *standard-output*))
               :restart-request-function
               (desktop-child-restart-request-function controller))))
        (setf *desktop-process-profile*    previous-profile
              *desktop-process-controller* previous-controller)))))

(-> desktop-application--close-view-async (desktop-conversation-view) t)
(defun desktop-application--close-view-async (view)
  "Close VIEW's dispatcher now and return the worker closing its subscription.

Socket shutdown, capture cleanup, and thread joins run on the worker so no GTK
callback blocks."
  (desktop-conversation-view-release-attachment view)
  (desktop-main-loop-dispatcher-close
   (desktop-conversation-view-dispatcher view))
  (let ((subscription (desktop-conversation-view-subscription view)))
    (sb-thread:make-thread
     (lambda ()
       (let ((service (desktop-subscription-capture-service subscription)))
         (when service
           (handler-case
               (desktop-capture-service-close service)
             (error (condition)
               (warn "Autolith desktop capture teardown failed: ~A" condition)))))
       (handler-case
           (desktop-subscription-close subscription)
         (error (condition)
           (warn "Autolith desktop teardown failed: ~A" condition))))
     :name "Autolith desktop teardown")))

(-> desktop-application-run
    (&key (:profile string) (:configuration (option configuration))
          (:desktop-profile (option desktop-profile))
          (:smoke-test-p boolean) (:ready-function (option function))
          (:restart-request-function (option function))
          (:controller (option desktop-commit-controller)))
    (option keyword))
(defun desktop-application-run
    (&key (profile "default") configuration desktop-profile smoke-test-p ready-function
          restart-request-function controller)
  "Run the Caprilith desktop window for PROFILE until its last window closes.

CONFIGURATION finds the already-running world; without it the window starts
detached for the automated smoke run. DESKTOP-PROFILE supplies the private
capture service root and portal binding. SMOKE-TEST-P closes the window as soon
as it is presented, so a display test can inspect one startup and exit the main
loop without a screenshot. READY-FUNCTION runs once after the window is
presented and attachment is under way. RESTART-REQUEST-FUNCTION is polled off
the GTK thread; a true request quits the window and returns :RESTART-REQUESTED.
CONTROLLER is the same child-owned controller the restart monitor polls; the
mutation view displays and rolls back through it."
  (declare (ignore profile))
  ;; NON-UNIQUE keeps test and development runs off the session bus's
  ;; single-instance registration until the desktop owns that policy.
  (let ((application     (gtk:make-application
                          :application-id "org.autolith.caprilith"
                          :flags          gio:+application-flags-non-unique+))
        (teardown-worker nil)
        (ready-emitted-p nil)
        (restart-request nil)
        (monitor-stop    nil)
        (monitor         nil))
    (when restart-request-function
      (setf monitor
            (sb-thread:make-thread
             (lambda ()
               (loop until monitor-stop
                     do (let ((request
                                (handler-case
                                    (funcall restart-request-function)
                                  (error () nil))))
                          (when request
                            (setf restart-request request)
                            (gtk:idle-add
                             (lambda ()
                               (gio:application-quit gio:*application*)))
                            (return)))
                        (sleep 0.1)))
             :name "Autolith desktop restart monitor")))
    (unwind-protect
         (progn
           (gtk:connect application "activate"
                        (lambda (application)
                          (desktop-theme-install)
                          (let* ((window
                                   (gtk:make-application-window
                                    :application application))
                                 (avatar
                                   (desktop-avatar-create))
                                 (subscription
                                   (desktop-subscription-create
                                    configuration (desktop-projection-create)
                                    :identifier ""))
                                 (view
                                   (desktop-conversation-view-create subscription))
                                 (operations
                                   (desktop-operations-view-create subscription))
                                 (mutation
                                   (and controller
                                        (desktop-mutation-view-create
                                         controller
                                         :subscription subscription)))
                                 (shell
                                   (desktop-shell-create
                                    :avatar            avatar
                                    :conversation-view view
                                    :operations-view   operations)))
                            (desktop-application--wire-avatar avatar view)
                            (desktop-operations-view-set-avatar operations avatar)
                            (when mutation
                              (desktop-operations-view-set-mutation-view
                               operations mutation))
                            (desktop-conversation-view-set-operations-view view operations)
                            (setf (gtk:window-title window) "Caprilith"
                                  (gtk:window-default-size window) '(980 720)
                                  (gtk:window-child window)
                                  (desktop-shell-widget shell))
                            (gtk:connect window "close-request"
                                         (lambda (window)
                                           (declare (ignore window))
                                           (unless teardown-worker
                                             (setf teardown-worker
                                                   (desktop-application--close-view-async
                                                    view)))
                                           (desktop-avatar-destroy avatar)
                                           nil))
                            (gtk:window-present window)
                            (when mutation
                              (gtk:timeout-add
                               *desktop-mutation-view-refresh-milliseconds*
                               (lambda ()
                                 (desktop-mutation-view-refresh mutation)
                                 t)))
                            (when (and configuration (not smoke-test-p))
                              (desktop-application--attach
                               view configuration desktop-profile))
                            (when smoke-test-p
                              (funcall (or *desktop-application-smoke-test-observer*
                                           #'gtk:window-close)
                                       window))
                            (when (and ready-function (not ready-emitted-p))
                              (setf ready-emitted-p t)
                              (funcall ready-function)))))
           ;; Decode the companion strips before entering the GTK loop so the
           ;; first draw callback only reads the process-lifetime cache.
           (desktop-capri-clips)
           (gtk:application-run application nil))
      (setf monitor-stop t)
      (when monitor
        (when (sb-thread:thread-alive-p monitor)
          (sb-thread:terminate-thread monitor))
        (desktop-supervisor--join monitor)))
    (when teardown-worker
      (sb-thread:join-thread teardown-worker))
    (if restart-request ':restart-requested nil)))
