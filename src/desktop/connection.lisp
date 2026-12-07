(in-package #:autolith)

;;;; -- Desktop World Discovery --

(define-condition desktop-world-unavailable (error)
  ((message
    :initarg       :message
    :reader        desktop-world-unavailable-message
    :documentation "A safe description of the missing world attachment."))
  (:report (lambda (condition stream)
             (write-string (desktop-world-unavailable-message condition) stream)))
  (:documentation "The desktop found no running world to attach to."))

(-> desktop-world-channel-open ((option configuration) &rest t) (values string boolean))
(defun desktop-world-channel-open (configuration &rest arguments)
  "Open ARGUMENTS in CONFIGURATION's already-running world; never start one."
  (handler-case
      (apply #'world-client-open configuration :discovery-only-p t arguments)
    (world-client-unavailable (condition)
      (error 'desktop-world-unavailable
             :message (image-daemon:daemon-error-message condition)))))


;;;; -- Reconnecting Desktop Subscription --

(defparameter *desktop-subscription-reconnect-initial-delay* 0.25
  "The first desktop reconnect wait in seconds.")

(defparameter *desktop-subscription-reconnect-maximum-delay* 5
  "The desktop reconnect wait ceiling in seconds.")

(defparameter *desktop-subscription-reconnect-attempts* 8
  "How many desktop reconnect attempts precede a terminal closure.")

(defparameter *desktop-subscription-reconnect-jitter* 0.2
  "The largest relative jitter applied to a desktop reconnect wait.")

(defclass desktop-subscription (channel-subscription)
  ((projection
    :initarg       :projection
    :reader        desktop-subscription-projection
    :documentation "The ordered presentation state this subscription owns.")
   (dispatch-event
    :initarg       :dispatch-event
    :initform      (lambda (function) (funcall function))
    :reader        desktop-subscription-dispatch-event
    :documentation "Runs one projection mutation on the caller's frontend thread.")
   (sleep-function
    :initarg       :sleep-function
    :initform      #'sleep
    :reader        desktop-subscription-sleep-function
    :documentation "Waits for one reconnect delay.")
   (random-function
    :initarg       :random-function
    :initform      #'random
    :reader        desktop-subscription-random-function
    :documentation "Draws the reconnect jitter.")
   (immutable-p
    :initarg       :immutable-p
    :initform      nil
    :accessor      desktop-subscription-immutable-p
    :type          boolean
    :documentation "Whether subsequent attachments withhold desktop evaluation and mutation.")
   (plan
    :initform      nil
    :accessor      desktop-subscription-plan
    :documentation "The workspace plan read with the latest snapshot, on the frontend thread.")
   (capture-service
    :initarg       :capture-service
    :initform      nil
    :accessor      desktop-subscription-capture-service
    :documentation "The desktop capture service whose private root this attachment advertises."))
  (:documentation "A native desktop channel subscription with a fresh snapshot per attachment."))

(-> desktop-subscription--dispatch (desktop-subscription function) null)
(defun desktop-subscription--dispatch (subscription function)
  "Run FUNCTION on the frontend thread without touching GTK from connection code."
  (funcall (desktop-subscription-dispatch-event subscription) function)
  nil)

(-> desktop-subscription--stopped-p (desktop-subscription) boolean)
(defun desktop-subscription--stopped-p (subscription)
  "Return whether SUBSCRIPTION's owner closed it or stopped trusting the channel."
  (with-lock-held ((channel-subscription-lock subscription))
    (or (channel-subscription-closed-p subscription)
        (channel-subscription-stopping-p subscription))))

(-> desktop-subscription--reconnect-delay (desktop-subscription integer) real)
(defun desktop-subscription--reconnect-delay (subscription attempt)
  "Return the jittered exponential wait before ATTEMPT."
  (let* ((base   (min *desktop-subscription-reconnect-maximum-delay*
                     (* *desktop-subscription-reconnect-initial-delay*
                        (expt 2 attempt))))
         (sample (funcall (desktop-subscription-random-function subscription) 1.0))
         (offset (* *desktop-subscription-reconnect-jitter*
                    (- (* 2 sample) 1))))
    (* base (- 1 offset))))

(-> desktop-subscription--snapshot-value
    (world-terminal-client-connection keyword &rest t) t)
(defun desktop-subscription--snapshot-value (connection command &rest arguments)
  "Request a native snapshot through CONNECTION and return its semantic value."
  (let* ((reply  (apply #'world-terminal-client-call connection command arguments))
         (result (getf reply :result)))
    (unless (eq (getf result :outcome) :ok)
      (error 'channel-subscription-unavailable
             :message (format nil "The desktop snapshot ~S was unavailable." command)))
    (getf result :value)))

(-> desktop-subscription--snapshot
    (desktop-subscription world-terminal-client-connection list) list)
(defun desktop-subscription--snapshot (subscription connection greeting)
  "Return the projection snapshot GREETING describes, read through CONNECTION."
  (let* ((fields       (rest greeting))
         (state        (getf fields :state))
         (conversation (getf (rest state) :conversation-id))
         (history      (desktop-subscription--snapshot-value
                        connection :conversation-history
                        :conversation conversation
                        :before-sequence (1+ (getf fields :record-sequence))
                        :limit           200))
         (approval     (desktop-subscription--snapshot-value
                        connection :approval-snapshot))
         (client-state
          (desktop-subscription--snapshot-value connection :client-state))
         (conversations
          (desktop-subscription--snapshot-value connection :conversations))
         (jobs         (desktop-subscription--snapshot-value connection :jobs))
         (settings     (desktop-subscription--snapshot-value connection :settings))
         (models       (desktop-subscription--snapshot-value connection :models))
         (plan         (desktop-subscription--snapshot-value connection :plan)))
    (list :sequence           (getf fields :sequence)
          :record-sequence    (getf fields :record-sequence)
          :channel-id         (channel-subscription-identifier subscription)
          :conversation-id    conversation
          :conversation-title (or (getf (rest state) :conversation-title)
                                  (getf client-state :title))
          :entries            (getf history :entries)
          :pending-approval   approval
          :jobs               jobs
          :settings           settings
          :models             models
          :channel-state      state
          :connection-state   :ready
          :client-state       client-state
          :conversations      conversations
          :plan               plan)))

(-> desktop-subscription--install
    (desktop-subscription world-terminal-client-connection) boolean)
(defun desktop-subscription--install (subscription connection)
  "Install CONNECTION and reset the projection from its fresh snapshot."
  (let ((installed-p nil))
    (with-lock-held ((channel-subscription-lock subscription))
      (unless (or (channel-subscription-closed-p subscription)
                  (channel-subscription-stopping-p subscription))
        (setf (channel-subscription-connection subscription) connection
              (channel-subscription-reconnect-id subscription) nil
              installed-p t)))
    (if installed-p
        (handler-case
            (channel-subscription-finish-attachment
             subscription
             (world-terminal-client-connection-attached connection))
          (error (condition)
            (world-terminal-client-close connection)
            (error condition)))
        (world-terminal-client-close connection))
    installed-p))

(-> desktop-subscription--connect-at
    (desktop-subscription (option cons) (option integer))
    world-terminal-client-connection)
(defun desktop-subscription--connect-at (subscription entry sequence)
  "Attach to ENTRY by SEQUENCE, or from a fresh snapshot when SEQUENCE is NIL."
  (world-terminal-client-connect
   entry
   :name           (channel-subscription-name subscription)
   :approves-p     (channel-subscription-approves-p subscription)
   :evaluates-p    (channel-subscription-evaluates-p subscription)
   :arguments      (channel-subscription-arguments subscription)
   :after-sequence sequence
   :cancelled-p
   (lambda ()
     (or (channel-subscription-closed-p subscription)
         (channel-subscription-stopping-p subscription)))
   :event-function
   (lambda (event) (channel-subscription-receive-event subscription event))))

(defmethod channel-subscription-evaluates-p ((subscription desktop-subscription))
  "The desktop evaluates Lisp only while its local mutation capability is enabled."
  (with-lock-held ((channel-subscription-lock subscription))
    (not (desktop-subscription-immutable-p subscription))))

(-> desktop-subscription--capture-root (desktop-subscription) (option pathname))
(defun desktop-subscription--capture-root (subscription)
  "Return the canonical private directory SUBSCRIPTION's capture service owns, or NIL.

The root is read from the service on every attachment, so a reconnect observes
the service's current private storage rather than a root chosen by an earlier
connection."
  (let ((service (desktop-subscription-capture-service subscription)))
    (when service
      (desktop-capture-service-capture-root service))))

(defmethod channel-subscription-arguments ((subscription desktop-subscription))
  "The desktop observes the channel without presenting a terminal pane.

Desktop mutation is a capability of its own: it is never inferred from
presentation, approval, or screen capture. Capture support remains available
in immutable mode and states the private root its requests write beneath."
  (with-lock-held ((channel-subscription-lock subscription))
    (let ((root (desktop-subscription--capture-root subscription)))
      (list :presents-p         nil
            :desktop-mutation-p (not (desktop-subscription-immutable-p subscription))
            :captures-p         (not (null root))
            :capture-root       (and root (uiop:native-namestring root))))))

(defmethod channel-subscription-reconnect-policy ((subscription desktop-subscription))
  "The desktop rejoins with a fresh snapshot after an unexpected closure."
  (declare (ignore subscription))
  ':fresh-snapshot)

(defmethod channel-subscription-present-event
    ((subscription desktop-subscription) event)
  "Apply one ordered channel event to the projection on the frontend thread.

Capture and release packets only enqueue work for the capture service; they
never run a portal interaction or touch a directory on this callback."
  (let ((service (desktop-subscription-capture-service subscription))
        (fields  (rest event)))
    (case (first event)
      (:capture
       (when service
         (desktop-capture-service-request service
                                          (getf fields :id)
                                          (getf fields :directory))))
      (:release-capture
       (when service
         (desktop-capture-service-release service (getf fields :id))))
      (otherwise
       (let ((projection (desktop-subscription-projection subscription)))
         (desktop-subscription--dispatch
          subscription
          (lambda () (desktop-projection-apply projection event)))))))
  nil)

(-> desktop-subscription-send-capture (desktop-subscription list) null)
(defun desktop-subscription-send-capture (subscription packet)
  "Write one correlated capture PACKET over SUBSCRIPTION's installed connection."
  (let ((connection (channel-subscription-connection subscription)))
    (when connection
      (let ((fields (copy-list (rest packet))))
        (remf fields :id)
        (handler-case
            (apply #'world-terminal-client-send connection (first packet) fields)
          (error ()
            nil)))))
  nil)

(-> desktop-subscription-install-capture-service
    (desktop-subscription (option desktop-capture-service))
    (option desktop-capture-service))
(defun desktop-subscription-install-capture-service (subscription service)
  "Install SERVICE on SUBSCRIPTION and point its replies at SUBSCRIPTION.

A later switch calls this again on the replacement before closing this
subscription, so replies always use the transport that currently owns the
service."
  (setf (desktop-subscription-capture-service subscription) service)
  (when service
    (desktop-capture-service-set-sender
     service
     (lambda (packet)
       (desktop-subscription-send-capture subscription packet))))
  service)

(-> desktop-subscription--cleanup-captures (desktop-subscription) null)
(defun desktop-subscription--cleanup-captures (subscription)
  "Reclaim the service's private request directories without invoking the portal."
  (when-let ((service (desktop-subscription-capture-service subscription)))
    (desktop-capture-service-cleanup service))
  nil)

(defmethod channel-subscription-forget
    ((subscription desktop-subscription) &key wire-p)
  "Reclaim server request directories after a disconnect."
  (declare (ignore wire-p))
  (desktop-subscription--cleanup-captures subscription)
  nil)

(defmethod channel-subscription-prepare-attachment
    ((subscription desktop-subscription) greeting &key replay-p)
  "Reset the projection from the connection's fresh native snapshots."
  (declare (ignore replay-p))
  (let ((connection (channel-subscription-connection subscription)))
    (unless connection
      (error 'channel-subscription-unavailable
             :message "The desktop snapshot requires an installed connection."))
    (let ((snapshot   (desktop-subscription--snapshot subscription connection greeting))
          (projection (desktop-subscription-projection subscription)))
      (desktop-subscription--dispatch
       subscription
       (lambda ()
         (setf (desktop-subscription-plan subscription) (getf snapshot :plan))
         (desktop-projection-reset projection snapshot)))))
  nil)

(defmethod channel-subscription-reconnect-unexpected
    ((subscription desktop-subscription) previous sequence)
  "Rejoin PREVIOUS's channel by cursor, falling back to a fresh snapshot when refused."
  (declare (ignore sequence))
  (let ((projection (desktop-subscription-projection subscription)))
    (desktop-subscription--dispatch
     subscription
     (lambda () (desktop-projection-note-disconnected projection))))
  (desktop-subscription--cleanup-captures subscription)
  (let ((sequence (channel-subscription-begin-attachment subscription))
        (attempt  0))
    (loop
      (when (desktop-subscription--stopped-p subscription)
        (return nil))
      (when (>= attempt *desktop-subscription-reconnect-attempts*)
        (channel-subscription--mark-closed
         subscription "The desktop channel did not reconnect.")
        (return nil))
      (funcall (desktop-subscription-sleep-function subscription)
               (desktop-subscription--reconnect-delay subscription attempt))
      (when (desktop-subscription--stopped-p subscription)
        (return nil))
      (incf attempt)
      (handler-case
          (progn
            (desktop-subscription--install
             subscription
             (desktop-subscription--connect-at
              subscription
              (world-terminal-client-connection-entry previous)
              sequence))
            (return nil))
        (world-terminal-client-rejected (condition)
          (if (channel-subscription--cursor-expired-p condition)
              (handler-case
                  (progn
                    (desktop-subscription--install
                     subscription
                     (desktop-subscription--connect-at
                      subscription
                      (world-terminal-client-connection-entry previous)
                      nil))
                    (return nil))
                (error (condition)
                  (channel-subscription--mark-closed
                   subscription (princ-to-string condition))
                  (return nil)))
              (progn
                (channel-subscription--mark-closed
                 subscription (princ-to-string condition))
                (return nil))))
        (error (condition)
          (declare (ignore condition))))))
  nil)

(-> desktop-subscription-create
    ((option configuration) desktop-projection &key (:identifier string) (:dispatch-event function)
     (:sleep-function function) (:random-function function))
    desktop-subscription)
(defun desktop-subscription-create
    (configuration projection &key (identifier "") dispatch-event sleep-function
                                  random-function)
  "Create an unattached desktop subscription for IDENTIFIER and PROJECTION."
  (apply #'make-instance 'desktop-subscription
         :identifier      identifier
         :projection      projection
         :dispatch-event  (or dispatch-event (lambda (function) (funcall function)))
         :sleep-function  (or sleep-function #'sleep)
         :random-function (or random-function #'random)
         :approves-p      t
         (when configuration (list :configuration configuration))))

(-> desktop-subscription-set-immutable (desktop-subscription boolean) null)
(defun desktop-subscription-set-immutable (subscription enabled-p)
  "Enable or disable SUBSCRIPTION's local evaluation and desktop mutation capabilities.

The installed attachment keeps the capabilities it advertised. Each reconnect
reads the current setting."
  (check-type enabled-p boolean)
  (with-lock-held ((channel-subscription-lock subscription))
    (setf (desktop-subscription-immutable-p subscription) enabled-p))
  nil)

(-> desktop-subscription-reconnect (desktop-subscription) null)
(defun desktop-subscription-reconnect (subscription)
  "Close SUBSCRIPTION's installed connection so its policy attaches a fresh one.

The replacement attachment reads the current immutable setting and advertises
the capabilities that follow from it."
  (let ((connection (channel-subscription-connection subscription)))
    (when connection
      (world-terminal-client-close connection)))
  nil)

(-> desktop-subscription-attach (desktop-subscription) null)
(defun desktop-subscription-attach (subscription)
  "Attach SUBSCRIPTION and reset its projection from the channel's snapshots."
  (channel-subscription-attach subscription)
  nil)

(-> desktop-subscription-switch
    (desktop-subscription string desktop-projection) desktop-subscription)
(defun desktop-subscription-switch (subscription channel-id projection)
  "Attach CHANNEL-ID into PROJECTION, then close SUBSCRIPTION and return the replacement."
  (let ((replacement
          (make-instance 'desktop-subscription
                         :identifier      channel-id
                         :configuration   (channel-subscription-configuration subscription)
                         :projection      projection
                         :dispatch-event  (desktop-subscription-dispatch-event subscription)
                         :sleep-function  (desktop-subscription-sleep-function subscription)
                         :random-function (desktop-subscription-random-function subscription)
                         :name            (channel-subscription-name subscription)
                         :approves-p      (channel-subscription-approves-p subscription)
                         :immutable-p     (desktop-subscription-immutable-p subscription)
                         :started-p       (channel-subscription-started-p subscription))))
    (setf (desktop-subscription-capture-service replacement)
          (desktop-subscription-capture-service subscription))
    (handler-case
        (progn
          (channel-subscription-attach replacement)
          (desktop-subscription-install-capture-service
           replacement (desktop-subscription-capture-service subscription))
          (channel-subscription-close subscription)
          replacement)
      (error (condition)
        (channel-subscription-close replacement)
        (error condition)))))

(-> desktop-subscription-submit
    (desktop-subscription string &key (:image-pathnames list)
                          (:source user-message-submission-source)
                          (:steer-p boolean) (:submission-id string))
    string)
(defun desktop-subscription-submit
    (subscription text &key image-pathnames (source ':prompt) steer-p
                              (submission-id (make-identifier)))
  "Submit TEXT once as SUBMISSION-ID and return the identifier.

The identifier is recorded before transmission, so an interrupted reply
leaves the submission marked unknown and a caller never resends it blindly.
IMAGE-PATHNAMES, when supplied, is forwarded with the existing submission."
  (desktop-projection-note-submission
   (desktop-subscription-projection subscription) submission-id)
  (channel-subscription-submit subscription text :source source :steer-p steer-p
                                             :submission-id   submission-id
                                             :image-pathnames image-pathnames)
  submission-id)

(-> desktop-subscription-call (desktop-subscription keyword &rest t) t)
(defun desktop-subscription-call (subscription command &rest arguments)
  "Send one native COMMAND through the subscription and return its reply."
  (apply #'channel-subscription-call subscription command arguments))

(-> desktop-subscription-close (desktop-subscription) null)
(defun desktop-subscription-close (subscription)
  "Close SUBSCRIPTION, waking waiters and stopping its reconnect worker."
  (channel-subscription-close subscription)
  nil)
