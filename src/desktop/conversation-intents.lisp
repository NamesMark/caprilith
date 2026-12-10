(in-package #:autolith)

;;;; -- Desktop Conversation Intents --

(-> desktop-conversation-view--submission-pending-p (desktop-conversation-view) boolean)
(defun desktop-conversation-view--submission-pending-p (view)
  "Return whether VIEW's composer has a submission awaiting its outcome."
  (not (null (desktop-conversation-composer-submission
              (desktop-conversation-view-composer view)))))

(-> desktop-conversation-view--capture-pending-p (desktop-conversation-view) boolean)
(defun desktop-conversation-view--capture-pending-p (view)
  "Return whether VIEW's composer has a capture awaiting its worker."
  (desktop-conversation-composer-capture-pending-p
   (desktop-conversation-view-composer view)))

(-> desktop-conversation-view--capture-service
    (desktop-conversation-view)
    (option desktop-capture-service))
(defun desktop-conversation-view--capture-service (view)
  "Return VIEW's attachment-owned capture service, or NIL."
  (desktop-subscription-capture-service
   (desktop-conversation-view-subscription view)))

(-> desktop-conversation-view--set-attachment
    (desktop-conversation-view list t)
    null)
(defun desktop-conversation-view--set-attachment (view capture texture)
  "Install CAPTURE's decoded TEXTURE and exact local pathname as VIEW's preview."
  (desktop-conversation-composer-set-attachment
   (desktop-conversation-view-composer view)
   (list :capture-id (getf capture :id)
         :pathname   (getf capture :pathname))
   texture)
  nil)

(-> desktop-conversation-view--release-capture
    (desktop-conversation-view (option string))
    null)
(defun desktop-conversation-view--release-capture (view capture-id)
  "Ask the capture service to delete CAPTURE-ID's private directory."
  (when capture-id
    (when-let ((service (desktop-conversation-view--capture-service view)))
      (desktop-capture-service-release service capture-id)))
  nil)

(-> desktop-conversation-view-release-attachment (desktop-conversation-view) null)
(defun desktop-conversation-view-release-attachment (view)
  "Forget and release VIEW's unsubmitted local capture."
  (let* ((composer   (desktop-conversation-view-composer view))
         (attachment (desktop-conversation-composer-attachment composer)))
    (when attachment
      (setf (desktop-conversation-composer-attachment composer) nil)
      (desktop-conversation-view--release-capture
       view (getf attachment :capture-id))))
  nil)

(-> desktop-conversation-view-capture-screen (desktop-conversation-view) null)
(defun desktop-conversation-view-capture-screen (view)
  "Capture one local screenshot for explicit attachment without sending a message.

The GTK callback only schedules work; the portal wait and image validation run
on the capture worker. A pending capture or submission owns the composer until
its terminal outcome."
  (let ((composer (desktop-conversation-view-composer view)))
    (unless (or (desktop-conversation-composer-attachment composer)
                (desktop-conversation-composer-capture-pending-p composer)
                (desktop-conversation-composer-submission composer))
      (setf (desktop-conversation-composer-capture-pending-p composer) t)
      (desktop-conversation-view--post-worker
       view
       (lambda ()
         (let ((capture nil)
               (texture nil)
               (service (desktop-conversation-view--capture-service view)))
           (if service
               (progn
                 (setf capture
                       (handler-case
                           (desktop-capture-service-capture-local service)
                         (error ()
                           nil)))
                 (when capture
                   (setf texture
                         (handler-case
                             (gdk:make-texture :path (getf capture :pathname))
                           (error ()
                             nil)))))
               nil)
           (desktop-conversation-view--post-main
            view
            (lambda ()
              (setf (desktop-conversation-composer-capture-pending-p composer) nil)
              (cond
                (texture
                 (desktop-conversation-view--set-attachment view capture texture))
                (service
                 (desktop-conversation-view--set-status
                  view "Screen capture was unavailable."))
                (t
                 (desktop-conversation-view--set-status
                  view "Screen capture is unavailable."))))))))))
  nil)

(-> desktop-conversation-view-remove-attachment
    (desktop-conversation-view string)
    null)
(defun desktop-conversation-view-remove-attachment (view capture-id)
  "Remove CAPTURE-ID's visible preview and release its private directory.

A capture already admitted for submission is owned by that submission and is
released only by its terminal outcome, so Remove is refused while a submission
or capture is in flight."
  (let* ((composer   (desktop-conversation-view-composer view))
         (attachment (desktop-conversation-composer-attachment composer)))
    (when (and attachment
               (equal capture-id (getf attachment :capture-id))
               (not (desktop-conversation-view--submission-pending-p view))
               (not (desktop-conversation-view--capture-pending-p view)))
      (setf (desktop-conversation-composer-attachment composer) nil)
      (desktop-conversation-composer-clear-attachment composer)
      (desktop-conversation-view--release-capture view capture-id)))
  nil)

(-> desktop-conversation-submission-source (list boolean) keyword)
(defun desktop-conversation-submission-source (state steer-p)
  "Return the submission provenance STATE and STEER-P select."
  (cond ((not (desktop-conversation-view--busy-p state))
         :prompt)
        (steer-p
         :steering)
        (t
         :queue)))

(-> desktop-conversation-view--submit-text
    (desktop-conversation-view &key (:subscription t) (:text string) (:source keyword)
     (:image-pathnames list) (:submission-id string))
    t)
(defun desktop-conversation-view--submit-text
    (view &key subscription text source image-pathnames submission-id)
  "Submit TEXT on a worker without ever retrying a lost reply.

The server prepares supplied images before acknowledging admission, so an
acknowledged submission can release the desktop temporary. A reply-interrupted
outcome keeps it because the image was transported once and must not be
captured again."
  (handler-case
      (progn
        (apply #'desktop-subscription-submit
               subscription text
               (append (list :source        source
                             :steer-p       (eq source :steering)
                             :submission-id submission-id)
                       (when image-pathnames
                         (list :image-pathnames image-pathnames))))
        (desktop-conversation-view--post-main
         view
         (lambda ()
           (desktop-conversation-view--settle-submission
            view submission-id :outcome :admitted))))
    (world-terminal-request-interrupted ()
      (desktop-conversation-view--post-main
       view
       (lambda ()
         (desktop-conversation-view--settle-submission
          view submission-id :outcome :interrupted))))
    (error (condition)
      (desktop-conversation-view--post-main
       view
       (lambda ()
         (desktop-conversation-view--settle-submission
          view submission-id :outcome :failed :condition condition)))))
  submission-id)

(-> desktop-conversation-view--settle-submission
    (desktop-conversation-view string &key (:outcome keyword) (:condition t))
    null)
(defun desktop-conversation-view--settle-submission
    (view submission-id &key outcome condition)
  "Apply the terminal OUTCOME of SUBMISSION-ID to VIEW's composer state.

The draft is cleared only after admission and only when it still matches the
submitted text. A failed submission releases its image; an unknown outcome
keeps it because the server may still need it."
  (let* ((composer   (desktop-conversation-view-composer view))
         (submission (desktop-conversation-composer-submission composer)))
    (when (and submission (equal submission-id (getf submission :id)))
      (setf (desktop-conversation-composer-submission composer) nil)
      (let ((attachment      (getf submission :attachment))
            (submitted-draft (getf submission :draft)))
        (ecase outcome
          (:admitted
           (when attachment
             (setf (desktop-conversation-composer-attachment composer) nil)
             (desktop-conversation-composer-clear-attachment composer)
             (desktop-conversation-view--release-capture
              view (getf attachment :capture-id)))
           (let ((buffer (desktop-conversation-composer-buffer composer)))
             (when (equal (gtk:text-buffer-text buffer) submitted-draft)
               (setf (gtk:text-buffer-text buffer) ""))))
          (:failed
           (when attachment
             (setf (desktop-conversation-composer-attachment composer) nil)
             (desktop-conversation-composer-clear-attachment composer)
             (desktop-conversation-view--release-capture
              view (getf attachment :capture-id)))
           (desktop-conversation-view--set-status view (princ-to-string condition)))
          (:interrupted
           (desktop-conversation-view--set-status
            view "The submission outcome is unknown; it was not retried."))))))
  nil)

(-> desktop-conversation-view--send
    (desktop-conversation-view list string &key (:draft (option string))
                               (:attachment (option list)) (:source keyword))
    string)
(defun desktop-conversation-view--send
    (view state text
     &key draft attachment
       (source (desktop-conversation-submission-source
                state
                (desktop-conversation-composer-steer-p
                 (desktop-conversation-view-composer view)))))
  "Submit TEXT on a worker as one new explicit submission and return its identifier.

SOURCE is the submission provenance, by default the one the busy state and the
steering choice select. The composer clears DRAFT on admission only while it is
unchanged, and the outcome owns ATTACHMENT. Admission releases an attached
capture, but its text stays in the bounded local history for a failure summary;
the attachment flag keeps it out of text-only Retry."
  (let* ((submission-id (make-identifier))
         (subscription  (desktop-conversation-view-subscription view))
         (images        (when attachment
                          (list (getf attachment :pathname))))
         (history       (cons (list :id           submission-id
                                    :text         text
                                    :attachment-p (not (null attachment)))
                              (desktop-conversation-view-submission-history view)))
         (limit         +desktop-chat-submission-history-limit+))
    (setf (desktop-conversation-view-submission-history view)
          (if (> (length history) limit)
              (subseq history 0 limit)
              history))
    (setf (desktop-conversation-composer-submission
           (desktop-conversation-view-composer view))
          (list :id         submission-id
                :text       text
                :draft      draft
                :attachment attachment))
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (desktop-conversation-view--submit-text
        view :subscription    subscription
             :text            text
             :source          source
             :image-pathnames images
             :submission-id   submission-id)))
    (desktop-conversation-view--render-recovery view state)
    submission-id))

(-> desktop-conversation-view-retry-turn (desktop-conversation-view) (option string))
(defun desktop-conversation-view-retry-turn (view)
  "Send the latest safe failed message again as one new submission.

Nothing queued or in flight is sent again: a pending submission owns the
composer, and the new identifier withdraws this Retry until its own turn ends.
The message is a new turn that queues behind busy work and never steers it,
whatever the steering choice. An attachment-bearing or superseded failure keeps
only its summary."
  (let* ((state       (desktop-projection-state
                       (desktop-conversation-view-projection view)))
         (submissions (desktop-conversation-view-submission-history view))
         (failed      (desktop-chat--failed-submission state submissions)))
    (when (and (desktop-chat--failed-retry-p state submissions failed)
               (not (desktop-conversation-view--submission-pending-p view)))
      (desktop-conversation-view--send
       view state (getf failed :text)
       :source (if (desktop-conversation-view--busy-p state) :queue :prompt)))))

(-> desktop-conversation-view-submit (desktop-conversation-view) (option string))
(defun desktop-conversation-view-submit (view)
  "Submit the composer's trimmed draft and return its new identifier, or NIL.

A disconnected view keeps the exact draft and preview and performs no
submission. One in-flight submission owns the composer until its terminal
outcome, so repeated Enter presses and Capture clicks are ignored."
  (let* ((projection (desktop-conversation-view-projection view))
         (state      (desktop-projection-state projection))
         (composer   (desktop-conversation-view-composer view))
         (buffer     (desktop-conversation-composer-buffer composer))
         (draft      (gtk:text-buffer-text buffer))
         (text       (string-trim '(#\Space #\Tab #\Newline #\Return) draft))
         (attachment (desktop-conversation-composer-attachment composer)))
    (cond
      ((desktop-conversation-composer-submission composer)
       nil)
      ((desktop-conversation-composer-capture-pending-p composer)
       (desktop-conversation-view--set-status
        view "The screen capture is not ready yet.")
       nil)
      ((and (zerop (length text)) (null attachment))
       nil)
      ((eq (getf state :connection-state) :disconnected)
       (desktop-conversation-view--set-status
        view "The world is unavailable. Your draft is kept locally.")
       nil)
      (t
       (desktop-conversation-view--send view state text
                                        :draft draft :attachment attachment)))))

(-> desktop-conversation-view--adopt (desktop-conversation-view desktop-subscription) null)
(defun desktop-conversation-view--adopt (view subscription)
  "Make SUBSCRIPTION and its fresh projection current in VIEW."
  (desktop-chat-history-reset (desktop-conversation-view-history view))
  (setf (desktop-conversation-view-subscription view) subscription
        (desktop-conversation-view-projection view)
        (desktop-subscription-projection subscription)
        (desktop-conversation-view-last-conversations view) :unset
        (desktop-conversation-view-last-approval-id view) :unset
        (desktop-conversation-view-history-change-pending-p view) nil
        (desktop-conversation-view-history-rows view) nil
        (desktop-conversation-view-job-actions view) nil
        (desktop-conversation-view-refresh-signatures view) nil
        (desktop-conversation-view-world-retry view) nil
        (desktop-conversation-view-attach-failed-p view) nil
        (desktop-conversation-view-submission-history view) nil
        (desktop-conversation-view-recovery-pending view) nil
        (desktop-conversation-view-progress view) nil)
  (gtk:list-box-remove-all
   (desktop-chat-history-list (desktop-conversation-view-history view)))
  (let ((operations (desktop-conversation-view-operations-view view)))
    (when operations
      (desktop-operations-view-rebind operations subscription)))
  (desktop-conversation-view--install-dispatch view subscription)
  (desktop-conversation-view--render view)
  nil)

(-> desktop-conversation-view--replace-channel
    (desktop-conversation-view string) desktop-subscription)
(defun desktop-conversation-view--replace-channel (view channel-id)
  "Attach CHANNEL-ID into a fresh projection and adopt it after success."
  (let* ((old         (desktop-conversation-view-subscription view))
         (fresh       (desktop-projection-create))
         (replacement (desktop-subscription-switch old channel-id fresh)))
    (desktop-conversation-view--post-main
     view
     (lambda ()
       (desktop-conversation-view--adopt view replacement)
       (desktop-conversation-view--set-status
        view (format nil "Switched to ~A." channel-id))))
    replacement))

(-> desktop-conversation-view-select-channel
    (desktop-conversation-view string) null)
(defun desktop-conversation-view-select-channel (view channel-id)
  "Switch VIEW to CHANNEL-ID, preserving the current conversation on failure."
  (when (non-empty-string-p channel-id)
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (handler-case
           (desktop-conversation-view--replace-channel view channel-id)
         (error (condition)
           (desktop-conversation-view--post-main
            view
            (lambda ()
              (desktop-conversation-view--set-status
               view (princ-to-string condition)))))))))
  nil)

(-> desktop-conversation-view-new-chat (desktop-conversation-view) null)
(defun desktop-conversation-view-new-chat (view)
  "Open a new server-owned channel and switch VIEW onto its fresh projection."
  (let ((subscription (desktop-conversation-view-subscription view)))
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (handler-case
           (let* ((configuration
                    (when (slot-boundp subscription 'configuration)
                      (channel-subscription-configuration subscription)))
                  (directory (and configuration
                                  (config :working-directory configuration)))
                  (channel   (desktop-world-channel-open
                              configuration
                              :new-p     t
                              :directory directory)))
             (unless (non-empty-string-p channel)
               (error 'desktop-new-channel-error
                      :message "The world server did not name the new channel."))
             (desktop-conversation-view--replace-channel view channel))
         (error (condition)
           (desktop-conversation-view--post-main
            view
            (lambda ()
              (desktop-conversation-view--set-status
               view (princ-to-string condition)))))))))
  nil)

(-> desktop-conversation-view-cancel-turn (desktop-conversation-view) null)
(defun desktop-conversation-view-cancel-turn (view)
  "Ask the world once to cancel VIEW's running turn, leaving every other control available."
  (let ((subscription (desktop-conversation-view-subscription view)))
    (unless (member :cancel (desktop-conversation-view-recovery-pending view))
      (push :cancel (desktop-conversation-view-recovery-pending view))
      (desktop-conversation-view--post-worker
       view
       (lambda ()
         (let ((accepted-p (handler-case
                               (getf (desktop-subscription-call subscription :cancel)
                                     :accepted-p)
                             (error ()
                               nil))))
           (desktop-conversation-view--post-main
            view
            (lambda ()
              (unless accepted-p
                (setf (desktop-conversation-view-recovery-pending view)
                      (remove :cancel (desktop-conversation-view-recovery-pending view))))
              (desktop-conversation-view--render view)
              (unless accepted-p
                (desktop-conversation-view--set-status
                 view "The turn did not stop. Try again or reconnect.")))))))
      (desktop-conversation-view--render view)))
  nil)

(-> desktop-conversation-view-reconnect (desktop-conversation-view) null)
(defun desktop-conversation-view-reconnect (view)
  "Attach VIEW's channel again from a fresh snapshot, one attempt at a time.

The draft, attachment and in-flight submission belong to the view, so they
survive, and nothing already sent or queued is sent again."
  (let ((channel-id (channel-subscription-identifier
                     (desktop-conversation-view-subscription view))))
    (unless (member :reconnect (desktop-conversation-view-recovery-pending view))
      (push :reconnect (desktop-conversation-view-recovery-pending view))
      (desktop-conversation-view--post-worker
       view
       (lambda ()
         (handler-case
             (desktop-conversation-view--replace-channel view channel-id)
           (error ()
             (desktop-conversation-view--post-main
              view
              (lambda ()
                (setf (desktop-conversation-view-recovery-pending view)
                      (remove :reconnect (desktop-conversation-view-recovery-pending view)))
                (desktop-conversation-view--render view)
                (desktop-conversation-view--set-status
                 view "The world could not be reached. Try again.")))))))
      (desktop-conversation-view--render view)))
  nil)
