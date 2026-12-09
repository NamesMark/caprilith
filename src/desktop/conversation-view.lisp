(in-package #:autolith)

;;;; -- Desktop Conversation View --

;;; Defined by the operations view, which loads after this file.
(declaim (special +desktop-operations-transcript-limit+))

(defparameter +desktop-key-return+ #xFF0D
  "The GTK key value of the main Return key.")

(defparameter +desktop-key-keypad-enter+ #xFF8D
  "The GTK key value of the keypad Enter key.")

(defparameter +desktop-shift-mask+ #x01
  "The GTK modifier mask for Shift.")

(defparameter +desktop-main-loop-dispatch-callback-budget+ 32
  "The most callbacks one dispatcher drain runs before yielding.")

(defparameter +desktop-main-loop-dispatch-millisecond-budget+ 4
  "The approximate wall time one dispatcher drain spends before yielding.")

(define-condition desktop-new-channel-error (error)
  ((message
    :initarg       :message
    :reader        desktop-new-channel-error-message
    :documentation "A safe description of the refused new chat channel."))
  (:report (lambda (condition stream)
             (write-string (desktop-new-channel-error-message condition) stream)))
  (:documentation "A desktop new chat request the world server refused."))

;;; The view takes ownership of the subscription's frontend dispatch so a
;;; projection reset and the buffered events that follow it reach the widgets
;;; through the same FIFO queue as the widget refresh that observes them.

(defstruct (desktop-main-loop-dispatcher
            (:constructor %make-desktop-main-loop-dispatcher (&key schedule-function)))
  "A FIFO queue of frontend callbacks drained once per GTK idle turn."
  (lock
   (make-lock "Autolith desktop main loop dispatcher")
   :read-only t)
  (queue
   nil
   :type list)
  (scheduled-p
   nil)
  (closed-p
   nil
   :type boolean)
  (schedule-function
   #'desktop-main-loop-dispatcher--schedule
   :read-only t))

(-> desktop-main-loop-dispatcher--schedule (desktop-main-loop-dispatcher) t)
(defun desktop-main-loop-dispatcher--schedule (dispatcher)
  "Ask the GTK main loop to drain DISPATCHER once."
  (gtk:idle-add
   (lambda ()
     (desktop-main-loop-dispatcher-drain dispatcher)
     nil)))

(-> desktop-main-loop-dispatcher-create (&key (:schedule-function function))
    desktop-main-loop-dispatcher)
(defun desktop-main-loop-dispatcher-create (&key schedule-function)
  "Create a FIFO dispatcher that schedules drains through SCHEDULE-FUNCTION."
  (%make-desktop-main-loop-dispatcher
   :schedule-function (or schedule-function #'desktop-main-loop-dispatcher--schedule)))

(-> desktop-main-loop-dispatcher-post (desktop-main-loop-dispatcher function) null)
(defun desktop-main-loop-dispatcher-post (dispatcher function)
  "Queue FUNCTION after everything already posted and schedule one drain."
  (let ((schedule-p nil))
    (with-lock-held ((desktop-main-loop-dispatcher-lock dispatcher))
      (unless (desktop-main-loop-dispatcher-closed-p dispatcher)
        (setf (desktop-main-loop-dispatcher-queue dispatcher)
              (nconc (desktop-main-loop-dispatcher-queue dispatcher)
                     (list function)))
        (unless (desktop-main-loop-dispatcher-scheduled-p dispatcher)
          (setf (desktop-main-loop-dispatcher-scheduled-p dispatcher) t
                schedule-p t))))
    (when schedule-p
      (funcall (desktop-main-loop-dispatcher-schedule-function dispatcher)
               dispatcher)))
  nil)

(-> desktop-main-loop-dispatcher-close (desktop-main-loop-dispatcher) null)
(defun desktop-main-loop-dispatcher-close (dispatcher)
  "Discard queued callbacks and refuse later ones."
  (with-lock-held ((desktop-main-loop-dispatcher-lock dispatcher))
    (setf (desktop-main-loop-dispatcher-closed-p dispatcher) t
          (desktop-main-loop-dispatcher-queue dispatcher) nil
          (desktop-main-loop-dispatcher-scheduled-p dispatcher) nil))
  nil)

(-> desktop-main-loop-dispatcher-drain (desktop-main-loop-dispatcher) null)
(defun desktop-main-loop-dispatcher-drain (dispatcher)
  "Run queued callbacks in post order within the callback and time budgets.

Pending work stays scheduled and is scheduled again outside the lock."
  (let* ((units     internal-time-units-per-second)
         (deadline  (+ (get-internal-real-time)
                       (ceiling (* +desktop-main-loop-dispatch-millisecond-budget+
                                   units)
                                1000)))
         (count     0)
         (schedule-p nil)
         (finished-p nil))
    (loop
      (let ((function nil))
        (with-lock-held ((desktop-main-loop-dispatcher-lock dispatcher))
          (let ((queue (desktop-main-loop-dispatcher-queue dispatcher)))
            (if queue
                (setf function (first queue)
                      (desktop-main-loop-dispatcher-queue dispatcher)
                      (rest queue))
                (setf (desktop-main-loop-dispatcher-scheduled-p dispatcher) nil
                      finished-p t))))
        (if finished-p
            (return nil)
            (handler-case
                (funcall function)
              (error (condition)
                (warn "Autolith desktop dispatch failed: ~A" condition))))
        (incf count)
        (let ((queue nil)
              (closed-p nil))
          (with-lock-held ((desktop-main-loop-dispatcher-lock dispatcher))
            (setf queue    (desktop-main-loop-dispatcher-queue dispatcher)
                  closed-p (desktop-main-loop-dispatcher-closed-p dispatcher))
            (cond
              (closed-p nil)
              ((null queue)
               (setf (desktop-main-loop-dispatcher-scheduled-p dispatcher) nil))
              ((or (>= count +desktop-main-loop-dispatch-callback-budget+)
                   (>= (get-internal-real-time) deadline))
               (setf (desktop-main-loop-dispatcher-scheduled-p dispatcher) t
                     schedule-p t))))
          (when schedule-p
            (return nil)))))
    (when schedule-p
      (funcall (desktop-main-loop-dispatcher-schedule-function dispatcher)
               dispatcher))
    nil))

(-> desktop-worker--run (function) t)
(defun desktop-worker--run (function)
  "Run FUNCTION on one desktop worker thread."
  (sb-thread:make-thread
   (lambda ()
     (handler-case
         (funcall function)
       (error (condition)
         (warn "Autolith desktop worker failed: ~A" condition))))
   :name "Autolith desktop worker"))

(defstruct (desktop-composer-state
            (:constructor %make-desktop-composer-state))
  "GTK-thread-owned composer submission and attachment lifecycle."
  (attachment
   nil
   :type (option list))
  (capture-pending-p
   nil
   :type boolean)
  (submission
   nil
   :type (option list)))

(defstruct (desktop-conversation-view
            (:constructor %make-desktop-conversation-view))
  "The GTK conversation surface built over one desktop subscription."
  subscription
  projection
  dispatcher
  (worker-function #'desktop-worker--run)
  widget
  navigation
  channels-toggle
  channel-panel
  channel-list
  history-list
  history-scroll
  approval-slot
  composer
  composer-buffer
  composer-scroll
  send-button
  key-controller
  new-chat-button
  status-label
  avatar
  operations-view
  steer-toggle
  capture-button
  attachment-box
  attachment-preview
  attachment-label
  remove-attachment-button
  (composer-state (%make-desktop-composer-state) :read-only t)
  (steer-p nil)
  (channel-ids nil)
  (last-conversations :unset)
  (scroll-handler nil)
  (last-approval-id :unset)
  (history-rows nil)
  context-label
  (job-actions nil)
  (refresh-signatures nil)
  recovery-update
  (settings-function (constantly nil))
  (world-retry nil)
  (attach-failed-p nil)
  (submission-history nil)
  (recovery-pending nil)
  (progress nil)
  (progress-watched-p nil))

(-> desktop-conversation-view-attachment (desktop-conversation-view) (option list))
(defun desktop-conversation-view-attachment (view)
  "Return VIEW's unsubmitted local attachment, or NIL."
  (desktop-composer-state-attachment
   (desktop-conversation-view-composer-state view)))

(-> desktop-conversation-view--set-attachment-state
    (desktop-conversation-view (option list))
    null)
(defun desktop-conversation-view--set-attachment-state (view attachment)
  "Store ATTACHMENT in VIEW's composer state."
  (setf (desktop-composer-state-attachment
         (desktop-conversation-view-composer-state view))
        attachment)
  nil)

(-> desktop-conversation-view--submission-pending-p (desktop-conversation-view) boolean)
(defun desktop-conversation-view--submission-pending-p (view)
  "Return whether VIEW's composer has a submission awaiting its outcome."
  (not (null (desktop-composer-state-submission
              (desktop-conversation-view-composer-state view)))))

(-> desktop-conversation-view--capture-pending-p (desktop-conversation-view) boolean)
(defun desktop-conversation-view--capture-pending-p (view)
  "Return whether VIEW's composer has a capture awaiting its worker."
  (desktop-composer-state-capture-pending-p
   (desktop-conversation-view-composer-state view)))

(-> desktop-conversation-view--post-main (desktop-conversation-view function) null)
(defun desktop-conversation-view--post-main (view function)
  "Run FUNCTION on the GTK main loop in FIFO order."
  (desktop-main-loop-dispatcher-post
   (desktop-conversation-view-dispatcher view) function))

(-> desktop-conversation-view--post-worker (desktop-conversation-view function) null)
(defun desktop-conversation-view--post-worker (view function)
  "Run FUNCTION on a worker so no network call touches the GTK callback."
  (funcall (desktop-conversation-view-worker-function view) function)
  nil)

(-> desktop-conversation-view--install-dispatch (desktop-conversation-view t) null)
(defun desktop-conversation-view--install-dispatch (view subscription)
  "Route SUBSCRIPTION's frontend callbacks through VIEW's FIFO dispatcher."
  (let ((dispatcher (desktop-conversation-view-dispatcher view)))
    (setf (slot-value subscription 'dispatch-event)
          (lambda (function)
            (desktop-main-loop-dispatcher-post
             dispatcher
             (lambda ()
               (funcall function)
               (desktop-conversation-view--render view))))))
  nil)

(-> desktop-conversation-view--set-status (desktop-conversation-view string) null)
(defun desktop-conversation-view--set-status (view text)
  "Show TEXT on VIEW's status line and keep the full text in its tooltip."
  (setf (gtk:label-text (desktop-conversation-view-status-label view)) text
        (gtk:widget-tooltip-text
         (desktop-conversation-view-status-label view))
        text)
  nil)

(-> desktop-conversation-view--conversations (list) list)
(defun desktop-conversation-view--conversations (state)
  "Return the conversation catalogue STATE carries, or an empty list."
  (let ((value (getf state :conversations)))
    (cond
      ((and (listp value) (member :conversations value))
       (getf value :conversations))
      ((and (listp value) (eq (first value) :items))
       (getf value :items))
      ((listp value)
       value)
      (t
       nil))))

(-> desktop-conversation-view--channel-records (list) list)
(defun desktop-conversation-view--channel-records (state)
  "Return the channel rows STATE describes."
  (or (desktop-conversation-view--conversations state)
      (let ((identifier (getf state :conversation-id)))
        (when (non-empty-string-p identifier)
          (list (list :id    identifier
                      :title (getf state :conversation-title)))))))

(-> desktop-conversation-view--channel-label (list) string)
(defun desktop-conversation-view--channel-label (conversation)
  "Return the sidebar label for CONVERSATION."
  (let ((title (getf conversation :title)))
    (cond
      ((and (stringp title) (plusp (length title)))
       title)
      ((non-empty-string-p (getf conversation :id))
       (getf conversation :id))
      (t
       ""))))

(-> desktop-conversation-view--render-channels (desktop-conversation-view list) null)
(defun desktop-conversation-view--render-channels (view state)
  "Rebuild the channel sidebar when STATE's catalogue changed."
  (let ((records (desktop-conversation-view--channel-records state)))
    (unless (equal records (desktop-conversation-view-last-conversations view))
      (setf (desktop-conversation-view-last-conversations view) records)
      (let ((identifiers  nil)
            (channel-list (desktop-conversation-view-channel-list view)))
        (gtk:list-box-remove-all channel-list)
        (dolist (conversation records)
          (let ((identifier (getf conversation :id)))
            (when (non-empty-string-p identifier)
              (push identifier identifiers)
              (gtk:list-box-append
               channel-list
               (gtk:make-label :str
                               (desktop-conversation-view--channel-label
                                conversation))))))
        (setf (desktop-conversation-view-channel-ids view)
              (nreverse identifiers)))))
  nil)

(-> desktop-chat--write-clipboard (t string) null)
(defun desktop-chat--write-clipboard (widget text)
  "Copy TEXT through WIDGET's regular system clipboard."
  (gdk:clipboard-set (gtk:widget-clipboard widget) text)
  nil)

(-> desktop-chat-copy-message
    (t string &key (:write-function function) (:schedule-function function)
       (:label string) (:tooltip string))
    boolean)
(defun desktop-chat-copy-message
    (button text
     &key (write-function #'desktop-chat--write-clipboard)
       (schedule-function #'gtk:timeout-add)
       (label "Copy")
       (tooltip "Copy message text"))
  "Copy TEXT on an explicit click, showing transient success or failure feedback.

BUTTON shows LABEL and TOOLTIP again once the feedback ends."
  (block desktop-chat-copy-message
    (let ((button (desktop-widget-as button "Button")) (copied-p nil))
      (handler-case
          (progn
            (funcall write-function button text)
            (setf copied-p t
                  (gtk:button-label button) "Copied"
                  (gtk:widget-tooltip-text button) "Copied to the clipboard"))
        (error nil
               (setf (gtk:button-label button) "Retry copy"
                     (gtk:widget-tooltip-text button)
                     "Clipboard unavailable. Select the text to copy it.")))
      (handler-case
          (funcall schedule-function 2000
                   (lambda ()
                     (handler-case
                         (setf (gtk:button-label button) label
                               (gtk:widget-tooltip-text button) tooltip)
                       (error nil nil))
                     nil))
        (error nil nil))
      (if copied-p
          t
          nil))))

(-> desktop-chat-message-row (t) (values t function &optional))
(defun desktop-chat-message-row (message)
  "Build a wrapping, selectable message with an explicit plain-text Copy action.

The second value swaps in an updated MESSAGE, replacing only the text body so
the row, its Copy control and their focus survive."
  (let ((row    (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing 8))
        (button (gtk:make-button :label "Copy"))
        (body   nil)
        (text   ""))
    (flet ((show (next)
             (let ((rendered (desktop-chat-render-message
                              next
                              :streaming-p (and (consp next)
                                                (evenp (length next))
                                                (getf next :streaming-p)))))
               (when body (gtk:box-remove row body))
               (gtk:box-prepend row rendered)
               (setf body rendered
                     text (desktop-chat-message-text next)
                     (gtk:widget-sensitive-p button) (plusp (length text))
                     (gtk:widget-tooltip-text button)
                     (if (plusp (length text)) "Copy message text" "No text to copy")))))
      (setf (gtk:widget-name row) "desktop-message-row"
            (gtk:widget-name button) "desktop-message-copy"
            (gtk:widget-valign button) gtk:+align-start+
            (gtk:widget-margin-top row) 4
            (gtk:widget-margin-bottom row) 4)
      (gtk:widget-add-css-class button "flat")
      (gtk:connect button "clicked"
                   (lambda (clicked)
                     (desktop-chat-copy-message clicked text)))
      (gtk:box-append row button)
      (show message)
      (values row #'show))))

;;; Plan, tool, memory and job activity share one card: a one-line summary
;;; that expands in place. Only jobs fetch anything on expansion, and only jobs
;;; carry steering and cancellation, so the card itself holds no job state.

(defparameter +desktop-chat-live-job-states+ '(:queued :running)
  "The job states that still accept steering and cancellation.")

(-> desktop-chat-activity-card
    (list &key (:details-function function) (:steer-function function)
          (:cancel-function function))
    (values t function &optional))
(defun desktop-chat-activity-card
    (item &key details-function steer-function cancel-function)
  "Build a collapsed activity card for ITEM, and a function applying an updated ITEM.

DETAILS-FUNCTION receives the item and a function that shows fetched text.
STEER-FUNCTION receives a job identifier and text. CANCEL-FUNCTION receives a
job identifier and is called only after a second, confirming click."
  (let ((card         (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing 4))
        (header       (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing 8))
        (summary      (gtk:make-label :str ""))
        (toggle       (gtk:make-button :label "Details"))
        (body         (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing 4))
        (detail       (gtk:make-label :str ""))
        (actions      (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing 6))
        (input        (gtk:make-entry))
        (steer        (gtk:make-button :label "Send steer"))
        (cancel       (gtk:make-button :label "Cancel job"))
        (current      item)
        (expanded-p   nil)
        (confirming-p nil))
    (labels ((refresh ()
               (let* ((job-id       (getf current :job-id))
                      (text         (getf current :detail))
                      (live-p       (getf current :live-p))
                      (steer-state  (getf (getf current :actions) :steer))
                      (cancel-state (getf (getf current :actions) :cancel))
                      (label        (format nil "~A~@[ ~A~]"
                                            (or (getf current :title) "Activity")
                                            (getf current :summary)))
                      (steerable-p  (and live-p (null steer-state)
                                         (not (eq cancel-state :done)))))
                 (unless job-id
                   (setf (gtk:label-text detail) (or text "")))
                 (when (eq steer-state :done)
                   (setf (gtk:editable-text input) ""))
                 (when cancel-state
                   (setf confirming-p nil))
                 (setf (gtk:label-text summary) label
                       (gtk:widget-tooltip-text summary) label
                       (gtk:widget-visible-p toggle) (not (null (or text job-id)))
                       (gtk:button-label toggle) (if expanded-p "Hide" "Details")
                       (gtk:widget-visible-p body) expanded-p
                       (gtk:widget-visible-p detail) expanded-p
                       (gtk:widget-visible-p actions) (not (null job-id))
                       (gtk:widget-sensitive-p input) steerable-p
                       (gtk:widget-sensitive-p steer) steerable-p
                       (gtk:widget-sensitive-p cancel) (and live-p (null cancel-state))
                       (gtk:button-label cancel)
                       (if confirming-p "Confirm cancel" "Cancel job"))))
             (toggle-details ()
               (setf expanded-p (not expanded-p))
               (when (and expanded-p (getf current :job-id) details-function)
                 (setf (gtk:label-text detail) "Loading...")
                 (funcall details-function current
                          (lambda (text) (setf (gtk:label-text detail) text))))
               (refresh))
             (send-steer ()
               (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                        (gtk:editable-text input))))
                 (when (and steer-function (plusp (length text)))
                   (funcall steer-function (getf current :job-id) text))))
             (request-cancel ()
               (cond
                 (confirming-p
                  (setf confirming-p nil)
                  (when cancel-function
                    (funcall cancel-function (getf current :job-id))))
                 (t
                  (setf confirming-p t)))
               (refresh)))
      (setf (gtk:widget-name card) "desktop-activity-card"
            (gtk:widget-name summary) "desktop-activity-summary"
            (gtk:widget-name toggle) "desktop-activity-details"
            (gtk:widget-name detail) "desktop-activity-detail"
            (gtk:widget-name input) "desktop-activity-steer-input"
            (gtk:widget-name steer) "desktop-activity-steer"
            (gtk:widget-name cancel) "desktop-activity-cancel"
            (gtk:widget-tooltip-text input) "Steer this job"
            (gtk:widget-hexpand-p summary) t
            (gtk:widget-halign summary) gtk:+align-start+
            (gtk:label-ellipsize summary) gtk:+inscription-overflow-ellipsize-end+
            (gtk:label-xalign summary) 0.0
            (gtk:label-wrap-p detail) t
            (gtk:label-selectable-p detail) t
            (gtk:label-xalign detail) 0.0
            (gtk:widget-hexpand-p input) t
            (gtk:widget-margin-top card) 4
            (gtk:widget-margin-bottom card) 4)
      (gtk:widget-add-css-class toggle "flat")
      (gtk:box-append header summary)
      (gtk:box-append header toggle)
      (gtk:box-append actions input)
      (gtk:box-append actions steer)
      (gtk:box-append actions cancel)
      (gtk:box-append body detail)
      (gtk:box-append body actions)
      (gtk:box-append card header)
      (gtk:box-append card body)
      (gtk:connect toggle "clicked" (lambda (button) (declare (ignore button)) (toggle-details)))
      (gtk:connect steer "clicked" (lambda (button) (declare (ignore button)) (send-steer)))
      (gtk:connect cancel "clicked" (lambda (button) (declare (ignore button)) (request-cancel)))
      (refresh)
      (values card (lambda (next) (setf current next) (refresh))))))

;;; One recovery note at a time sits above the composer. It names the next
;;; action for the most urgent of a missing world, a lost transport, rejected
;;; credentials, a silent turn and provider setup, and never repeats the raw
;;; failure, which can carry provider details.

(defparameter +desktop-world-command+ "autolith"
  "The command that starts the Autolith world the desktop attaches to.")

(defparameter +desktop-chat-unverified-text+
  "Credentials stored. The next message will verify them."
  "The note for stored credentials that no message has verified recently.")

(defparameter +desktop-chat-stall-seconds+ 30
  "How long a busy turn may pass without a channel event before it counts as stalled.")

(defparameter +desktop-chat-stall-limit-seconds+ 3600
  "The longest silence shown exactly; a longer one reads as over an hour.")

(defparameter +desktop-chat-progress-interval-ms+ 1000
  "How often a busy turn's silence is measured again.")

(defparameter +desktop-chat-quote-limit+ 60
  "The most characters of a failed message quoted in its recovery note.")

(defparameter +desktop-chat-submission-history-limit+ 8
  "The most recent view-owned submissions kept for failed-turn summaries.")

(defparameter +desktop-chat-recovery-buttons+
  '((:copy-command "Copy command" "Copy the command that starts Autolith")
    (:retry "Retry" "Look for a running Autolith world again")
    (:settings "Model settings" "Choose the model and provider")
    (:console "Open setup console" "Sign in to the provider in a terminal")
    (:retry-turn "Retry" "Send this message again as a new message")
    (:cancel "Cancel turn" "Stop the running turn")
    (:reconnect "Reconnect" "Attach to this channel again from a fresh snapshot"))
  "Each recovery action with its button label and tooltip, in button order.")

(-> desktop-chat--seconds () integer)
(defun desktop-chat--seconds ()
  "Return the monotonic clock in whole seconds."
  (floor (get-internal-real-time) internal-time-units-per-second))

(-> desktop-chat-elapsed-text ((integer 0)) string)
(defun desktop-chat-elapsed-text (seconds)
  "Return SECONDS as a short duration, bounded at over an hour."
  (multiple-value-bind (minutes remainder) (floor seconds 60)
    (cond
      ((>= seconds +desktop-chat-stall-limit-seconds+)
       "over an hour")
      ((zerop minutes)
       (format nil "~Ds" remainder))
      (t
       (format nil "~Dm ~2,'0Ds" minutes remainder)))))

(-> desktop-chat--selected-model (list) (values (option string) (option string) &optional))
(defun desktop-chat--selected-model (state)
  "Return STATE's selected model and the provider of the only advertised model with its ID."
  (let* ((model   (getf (getf state :client-state) :model))
         (matches (remove-if-not (lambda (item) (equal model (getf item :id)))
                                 (desktop-operations-view--model-items state)))
         (limit   *application-client-conversation-history-title-limit*))
    (when (non-empty-string-p model)
      (values (bounded-string model :limit limit)
              (and (= 1 (length matches))
                   (non-empty-string-p (getf (first matches) :provider))
                   (bounded-string (getf (first matches) :provider) :limit limit))))))

(-> desktop-chat--setup-text (list) string)
(defun desktop-chat--setup-text (state)
  "Return the setup step STATE's selected model still needs."
  (multiple-value-bind (model provider) (desktop-chat--selected-model state)
    (cond
      ((null model)
       "Choose a model in Model settings to start chatting.")
      ((null provider)
       (format nil "Add credentials for the provider of ~A in the setup console." model))
      (t
       (format nil "Add ~A credentials to use ~A. Sign in from the setup console."
               provider model)))))

(-> desktop-chat--failed-submission (list list) (option list))
(defun desktop-chat--failed-submission (state submissions)
  "Return the view-owned submission STATE reports as failed, when still retained.

The failure event carries only the submission id; the view's local record
supplies the text and whether the submission carried an attachment."
  (let ((failed-id (getf state :failed-submission-id)))
    (when (non-empty-string-p failed-id)
      (find failed-id submissions
            :key  (lambda (submission) (getf submission :id))
            :test #'equal))))

(-> desktop-chat--failed-retry-p (list list (option list)) boolean)
(defun desktop-chat--failed-retry-p (state submissions failed)
  "Return whether FAILED is the latest safe submission STATE can retry now.

A failure that carried an attachment or was followed by a newer local
submission is summarized but never resent as text only."
  (and failed
       (eq (getf state :connection-state) :ready)
       (not (getf failed :attachment-p))
       (equal (getf failed :id) (getf (first submissions) :id))))

(-> desktop-chat-recovery
    (list &key (:world-missing-p boolean) (:attach-failed-p boolean)
          (:silent-seconds (option integer))
          (:failed-submission (option list)) (:failed-retry-p boolean))
    (option list))
(defun desktop-chat-recovery
    (state &key world-missing-p attach-failed-p silent-seconds
              failed-submission failed-retry-p)
  "Return the one recovery note STATE calls for, or NIL.

The note carries :TEXT, :ACTIONS, :COMMAND-P and :ATTENTION-P. SILENT-SECONDS
is how long a busy turn has gone without a channel event. FAILED-SUBMISSION is
the retained local record of the failed id, and FAILED-RETRY-P says whether
Retry may safely resend it. A failed submission without text carried only a
screenshot."
  (let ((readiness (getf (getf (getf state :client-state) :provider-readiness) :status)))
    (cond
      (world-missing-p
       (list :text        "Caprilith attaches to a running Autolith world. Start one in a terminal, then retry."
             :actions     '(:copy-command :retry)
             :command-p   t
             :attention-p t))
      (attach-failed-p
       (list :text        "Could not attach to the channel. Your draft is kept."
             :actions     '(:retry)
             :attention-p t))
      ((and (eq (getf state :connection-state) :disconnected)
            (non-empty-string-p (getf state :channel-id)))
       (list :text        "The connection to the world was lost. Your draft is kept."
             :actions     '(:reconnect)
             :attention-p t))
      ((getf state :credentials-rejected-p)
       (list :text        (format nil "The provider rejected the credentials for ~A. Update them in the setup console."
                                  (or (desktop-chat--selected-model state)
                                      "the selected model"))
             :actions     '(:settings :console)
             :attention-p t))
      ((and silent-seconds (>= silent-seconds +desktop-chat-stall-seconds+))
       (list :text        (format nil "No update for ~A. Cancel the turn or reconnect."
                                  (desktop-chat-elapsed-text silent-seconds))
             :actions     '(:cancel :reconnect)
             :attention-p t))
      ((eq readiness :setup-needed)
       (list :text        (desktop-chat--setup-text state)
             :actions     '(:settings :console)
             :attention-p t))
      (failed-submission
       (let* ((text   (getf failed-submission :text))
              (quoted (bounded-string (substitute #\Space #\Newline text)
                                      :limit +desktop-chat-quote-limit+)))
         (list :text        (cond
                              ((zerop (length text))
                               "Your screenshot message failed.")
                              (failed-retry-p
                               (format nil "The message \"~A\" failed. Retry sends it again as a new message."
                                       quoted))
                              (t
                               (format nil "The message \"~A\" failed." quoted)))
               :actions     (when failed-retry-p '(:retry-turn))
               :attention-p t)))
      ((eq readiness :stored-unverified)
       (list :text +desktop-chat-unverified-text+)))))

(-> desktop-chat-recovery-panel (list) (values t function &optional))
(defun desktop-chat-recovery-panel (handlers)
  "Build the hidden recovery panel and a function that shows a note and its pending actions.

HANDLERS maps each action to the function its button calls with the button.
A pending action stays visible but cannot be repeated."
  (let ((panel   (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing 6))
        (message (gtk:make-label :str ""))
        (command (gtk:make-label :str +desktop-world-command+))
        (row     (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing 6))
        (buttons nil))
    (setf (gtk:widget-name panel) "desktop-recovery"
          (gtk:widget-name message) "desktop-recovery-message"
          (gtk:widget-name command) "desktop-recovery-command"
          (gtk:label-wrap-p message) t
          (gtk:label-xalign message) 0.0
          (gtk:label-selectable-p command) t
          (gtk:widget-valign command) gtk:+align-center+
          (gtk:widget-visible-p panel) nil)
    (gtk:box-append row command)
    (loop for (action label tooltip) in +desktop-chat-recovery-buttons+
          do (let ((button  (gtk:make-button :label label))
                   (handler (getf handlers action)))
               (setf (gtk:widget-name button) (format nil "desktop-recovery-~(~A~)" action)
                     (gtk:widget-tooltip-text button) tooltip)
               (gtk:connect button "clicked" (lambda (clicked) (funcall handler clicked)))
               (gtk:box-append row button)
               (push (cons action button) buttons)))
    (gtk:box-append panel message)
    (gtk:box-append panel row)
    (values panel
            (lambda (note pending)
              (setf (gtk:widget-visible-p panel) (not (null note))
                    (gtk:label-text message) (or (getf note :text) "")
                    (gtk:widget-visible-p command) (not (null (getf note :command-p))))
              (if (getf note :attention-p)
                  (gtk:widget-add-css-class panel "attention")
                  (gtk:widget-remove-css-class panel "attention"))
              (loop for (action . button) in buttons
                    do (setf (gtk:widget-visible-p button)
                             (not (null (member action (getf note :actions))))
                             (gtk:widget-sensitive-p button)
                             (not (member action pending))))))))

(-> desktop-chat-focus-shortcut-p (t t) boolean)
(defun desktop-chat-focus-shortcut-p (key-value modifiers)
  "Recognize Ctrl+L while allowing lock and Shift bits but excluding Alt and Super."
  (let ((mask (logior gdk:+modifier-type-control-mask+
                      gdk:+modifier-type-alt-mask+
                      gdk:+modifier-type-super-mask+
                      gdk:+modifier-type-hyper-mask+
                      gdk:+modifier-type-meta-mask+)))
    (if (and (member key-value '(#x6c #x4c))
             (= (logand (or modifiers 0) mask)
                gdk:+modifier-type-control-mask+))
        t
        nil)))

(-> desktop-conversation-view--history-at-end-p (desktop-conversation-view) boolean)
(defun desktop-conversation-view--history-at-end-p (view)
  "Return whether VIEW's history has no unread content below the viewport."
  (let* ((scroll     (desktop-conversation-view-history-scroll view))
         (adjustment (gtk:scrolled-window-vadjustment scroll)))
    (if (null adjustment)
        t
        (let ((value (gtk:adjustment-value adjustment))
              (end   (max 0 (- (gtk:adjustment-upper adjustment)
                               (gtk:adjustment-page-size adjustment)))))
          (>= value (- end 1.0d0))))))

(defstruct desktop-chat-follow
  "Per-view scroll intent, independent of temporary layout geometry."
  adjustment
  widget
  changed-handler
  value-handler
  close-handler
  (following-p t)
  (updating-p nil))

(defvar *desktop-chat-follow-states*
  (make-hash-table :test #'eq)
  "Scroll intent and signal ownership for each live conversation view.")

(defvar *desktop-chat-unread*
  (make-hash-table :test #'eq)
  "Views with unread message updates while automatic following is paused.")

(-> desktop-chat-follow--push-end (desktop-chat-follow) null)
(defun desktop-chat-follow--push-end (state)
  "Move STATE to the current end without interpreting the move as user input."
  (let ((adjustment (desktop-chat-follow-adjustment state)))
    (setf (desktop-chat-follow-updating-p state) t)
    (unwind-protect
         (setf (gtk:adjustment-value adjustment)
               (coerce
                (max 0
                     (- (gtk:adjustment-upper adjustment)
                        (gtk:adjustment-page-size adjustment)))
                'double-float))
      (setf (desktop-chat-follow-updating-p state) nil)))
  nil)

(-> desktop-chat-follow-install (desktop-conversation-view) desktop-chat-follow)
(defun desktop-chat-follow-install (view)
  "Track manual scrolling and follow every geometry change until the reader moves up."
  (or (gethash view *desktop-chat-follow-states*)
      (progn
        (desktop-conversation-view--disconnect-scroll-handler view)
        (let* ((adjustment
                 (gtk:scrolled-window-vadjustment
                  (desktop-conversation-view-history-scroll view)))
               (widget (desktop-conversation-view-widget view))
               (state
                 (make-desktop-chat-follow :adjustment adjustment :widget widget)))
          (setf (gethash view *desktop-chat-follow-states*) state)
          (setf (desktop-chat-follow-changed-handler state)
                (gtk:connect adjustment "changed"
                             (lambda (changed)
                               (declare (ignore changed))
                               (when (desktop-chat-follow-following-p state)
                                 (desktop-chat-follow--push-end state)))))
          (setf (desktop-chat-follow-value-handler state)
                (gtk:connect adjustment "value-changed"
                             (lambda (changed)
                               (unless (desktop-chat-follow-updating-p state)
                                 (setf (desktop-chat-follow-following-p state)
                                       (>= (gtk:adjustment-value changed)
                                           (-
                                            (max 0
                                                 (-
                                                  (gtk:adjustment-upper changed)
                                                  (gtk:adjustment-page-size changed)))
                                            1.0d0)))))))
          (when widget
            (setf (desktop-chat-follow-close-handler state)
                  (gtk:connect widget "unrealize"
                               (lambda (closed)
                                 (declare (ignore closed))
                                 (desktop-conversation-view--disconnect-scroll-handler
                                  view)))))
          state))))

(-> desktop-conversation-view--scroll-history-to-end
    (desktop-conversation-view &key (:force boolean)) null)
(defun desktop-conversation-view--scroll-history-to-end (view &key force)
  "Follow all subsequent geometry changes, unless the reader scrolls away."
  (let ((state (desktop-chat-follow-install view)))
    (when (or force (desktop-chat-follow-following-p state))
      (setf (desktop-chat-follow-following-p state) t)
      (desktop-chat-follow--push-end state)))
  nil)

(-> desktop-chat-following-p (desktop-conversation-view) boolean)
(defun desktop-chat-following-p (view)
  "Return whether VIEW follows the latest content, including a fresh view."
  (let ((state (gethash view *desktop-chat-follow-states*)))
    (if state
        (not (null (desktop-chat-follow-following-p state)))
        t)))

(-> desktop-conversation-view--disconnect-scroll-handler (desktop-conversation-view) null)
(defun desktop-conversation-view--disconnect-scroll-handler (view)
  "Release all owned scroll signals before switching or closing VIEW."
  (block desktop-conversation-view--disconnect-scroll-handler
    (let ((state (gethash view *desktop-chat-follow-states*)))
      (when state
        (let ((adjustment (desktop-chat-follow-adjustment state)))
          (dolist
              (handler
               (list (desktop-chat-follow-changed-handler state)
                     (desktop-chat-follow-value-handler state)))
            (when
                (and handler
                     (gobject:signal-handler-is-connected adjustment handler))
              (gobject:signal-handler-disconnect adjustment handler))))
        (let ((widget  (desktop-chat-follow-widget state))
              (handler (desktop-chat-follow-close-handler state)))
          (when
              (and widget handler
                   (gobject:signal-handler-is-connected widget handler))
            (gobject:signal-handler-disconnect widget handler)))
        (remhash view *desktop-chat-follow-states*)))
    (let* ((scroll     (desktop-conversation-view-history-scroll view))
           (adjustment (gtk:scrolled-window-vadjustment scroll))
           (handler    (desktop-conversation-view-scroll-handler view)))
      (when
          (and adjustment handler
               (gobject:signal-handler-is-connected adjustment handler))
        (gobject:signal-handler-disconnect adjustment handler))
      (setf (desktop-conversation-view-scroll-handler view) nil))
    (progn (remhash view *desktop-chat-unread*) nil)))

(defstruct (desktop-chat-history-row
            (:constructor desktop-chat-history-row-create (key entry widget row update)))
  "One entry's widget, its current list-box row and the function that updates it in place."
  (key nil :read-only t)
  entry
  (widget nil :read-only t)
  row
  (update nil :read-only t))

(-> desktop-chat--increasing-subsequence (list) list)
(defun desktop-chat--increasing-subsequence (positions)
  "Return a longest strictly increasing subsequence of the integers in POSITIONS."
  (let* ((vector   (coerce positions 'vector))
         (count    (length vector))
         (lengths  (make-array count :initial-element 1))
         (before   (make-array count :initial-element nil))
         (best     0))
    (dotimes (index count)
      (dotimes (earlier index)
        (when (and (< (aref vector earlier) (aref vector index))
                   (>= (aref lengths earlier) (aref lengths index)))
          (setf (aref lengths index) (1+ (aref lengths earlier))
                (aref before index)  earlier)))
      (when (> (aref lengths index) (aref lengths best))
        (setf best index)))
    (loop for index = (and (plusp count) best) then (aref before index)
          while index
          collect (aref vector index))))

(-> desktop-conversation-view--entry-key (list) string)
(defun desktop-conversation-view--entry-key (entry)
  "Return the row key of ENTRY, which a streamed answer shares with its record."
  (or (getf entry :view-id) (getf entry :id)))

;;; Plan-card identity is its own constant so a reordered or renumbered plan
;;; never aliases a chat entry, and every text it shows stays within the
;;; semantic limits the server applies to activity entries.

(defparameter +desktop-chat-plan-card-id+ "plan-card"
  "The row key of the single current-plan card.")

(-> desktop-chat-plan-text (list) string)
(defun desktop-chat-plan-text (plan)
  "Return PLAN's objective and numbered steps with their statuses, within the semantic limits."
  (bounded-string
   (format nil "~A~{~%~A~}"
           (bounded-string
            (or (getf plan :objective) "")
            :limit *application-client-conversation-history-summary-limit*)
           (loop for step in (getf plan :steps)
                 for position from 1
                 collect (format nil "~D. [~(~A~)] ~A" position
                                 (getf step :status)
                                 (bounded-string
                                  (or (getf step :text) "")
                                  :limit
                                  *application-client-conversation-history-summary-limit*))))
   :limit *application-client-conversation-history-detail-limit*))

(-> desktop-conversation-view--plan-item (t) (option list))
(defun desktop-conversation-view--plan-item (plan)
  "Return the bounded card item for an unfinished PLAN, or NIL.

A finished plan leaves the chat and stays inspectable in Activity."
  (let* ((steps (getf plan :steps))
         (done  (count :done steps :key (lambda (step) (getf step :status)))))
    (when steps
      (unless (= done (length steps))
        (list :kind    :plan-card
              :id      +desktop-chat-plan-card-id+
              :title   "Plan"
              :summary (format nil "~D of ~D complete" done (length steps))
              :detail  (desktop-chat-plan-text plan))))))

(-> desktop-conversation-view--job-actions (desktop-conversation-view string) list)
(defun desktop-conversation-view--job-actions (view job-id)
  "Return the steer and cancel acknowledgement states VIEW holds for JOB-ID."
  (copy-list (rest (assoc job-id (desktop-conversation-view-job-actions view)
                          :test #'equal))))

(-> desktop-conversation-view--set-job-action
    (desktop-conversation-view string keyword (option keyword)) null)
(defun desktop-conversation-view--set-job-action (view job-id action value)
  "Record VALUE as the acknowledgement state of ACTION on JOB-ID."
  (let ((entry (assoc job-id (desktop-conversation-view-job-actions view)
                      :test #'equal)))
    (if entry
        (setf (getf (rest entry) action) value)
        (push (list job-id action value) (desktop-conversation-view-job-actions view))))
  nil)

(-> desktop-conversation-view--job-item
    (desktop-conversation-view list (option list) (option list)) list)
(defun desktop-conversation-view--job-item (view state row entry)
  "Return the card item for a job's native ROW or its durable completion ENTRY.

A job with a completion entry is finished whatever a stale row still says."
  (let* ((job-id (if row
                     (getf row :id)
                     (let ((id (getf entry :id)))
                       (and (uiop:string-prefix-p "job:" id) (subseq id 4)))))
         (live-p (and row (null entry)
                      (eq (getf state :connection-state) :ready)
                      (member (getf row :state) +desktop-chat-live-job-states+))))
    (append (or entry
                (list :kind    :job
                      :id      (format nil "job:~A" job-id)
                      :title   (format nil "Job ~(~A~)" (or (getf row :role) job-id))
                      :summary (format nil "~(~A~)~@[ ~Ds~]~@[ ~A~]" (getf row :state)
                                       (getf row :elapsed-seconds)
                                       (getf row :activity))))
            (list :job-id  job-id
                  :live-p  (not (null live-p))
                  :actions (and job-id
                                (desktop-conversation-view--job-actions view job-id))))))

(-> desktop-conversation-view--display-items (desktop-conversation-view list) list)
(defun desktop-conversation-view--display-items (view state)
  "Return STATE's chat rows in order, with the plan and live jobs after the latest user turn."
  (let* ((entries  (remove-if-not
                    (lambda (entry)
                      (member (getf entry :kind) '(:message :tool :plan :job :memory)))
                    (getf state :entries)))
         (finished (loop for entry in entries
                         when (eq (getf entry :kind) :job)
                           collect (getf entry :id)))
         (live     (loop for row in (desktop-operations-view--jobs state)
                         when (and (member (getf row :state)
                                           +desktop-chat-live-job-states+)
                                   (not (member (format nil "job:~A" (getf row :id))
                                                finished :test #'equal)))
                           collect (desktop-conversation-view--job-item
                                    view state row nil)))
         (plan     (desktop-conversation-view--plan-item
                    (desktop-subscription-plan
                     (desktop-conversation-view-subscription view))))
         (anchor   (1+ (or (position-if (lambda (entry)
                                          (and (eq (getf entry :kind) :message)
                                               (eq (getf entry :role) :user)))
                                        entries :from-end t)
                           -1)))
         (items    (mapcar (lambda (entry)
                             (if (eq (getf entry :kind) :job)
                                 (desktop-conversation-view--job-item
                                  view state nil entry)
                                 entry))
                           entries)))
    (append (subseq items 0 anchor)
            (when plan (list plan))
            live
            (subseq items anchor))))

(-> desktop-conversation-view--job-details (desktop-conversation-view list function) null)
(defun desktop-conversation-view--job-details (view item deliver)
  "Fetch one bounded transcript page for ITEM's job and pass its text to DELIVER."
  (let ((subscription (desktop-conversation-view-subscription view))
        (job-id       (getf item :job-id)))
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (let ((text (handler-case
                       (let ((content
                               (getf (desktop-operations-view--native-value
                                      (desktop-operations-view--call-on
                                       subscription :job-transcript job-id
                                       :output :text :offset 0
                                       :limit +desktop-operations-transcript-limit+))
                                     :content)))
                         (if (non-empty-string-p content)
                             content
                             "No transcript yet."))
                     (error ()
                       "The transcript is unavailable."))))
         (desktop-conversation-view--post-main
          view (lambda () (funcall deliver text)))))))
  nil)

(-> desktop-conversation-view--act-on-job
    (desktop-conversation-view string keyword function) null)
(defun desktop-conversation-view--act-on-job (view job-id action send)
  "Run SEND once for ACTION on JOB-ID until the world answers.

SEND receives the operations view and a function taking the acceptance flag. A
refusal makes ACTION available again; an acceptance keeps it spent."
  (let ((operations (desktop-conversation-view-operations-view view)))
    (when (and operations
               (null (getf (desktop-conversation-view--job-actions view job-id)
                           action)))
      (desktop-conversation-view--set-job-action view job-id action :pending)
      (funcall send operations
               (lambda (accepted-p)
                 (desktop-conversation-view--set-job-action
                  view job-id action (and accepted-p :done))
                 (desktop-conversation-view--render view)))
      (desktop-conversation-view--render view)))
  nil)

(-> desktop-conversation-view--build-row
    (desktop-conversation-view list) (values t function &optional))
(defun desktop-conversation-view--build-row (view item)
  "Build the row for ITEM: a message, or an activity card wired to VIEW's native calls."
  (if (eq (getf item :kind) :message)
      (desktop-chat-message-row item)
      (desktop-chat-activity-card
       item
       :details-function
       (lambda (item deliver)
         (desktop-conversation-view--job-details view item deliver))
       :steer-function
       (lambda (job-id text)
         (desktop-conversation-view--act-on-job
          view job-id :steer
          (lambda (operations settled)
            (desktop-operations-view-job-send
             operations job-id text :settled-function settled))))
       :cancel-function
       (lambda (job-id)
         (desktop-conversation-view--act-on-job
          view job-id :cancel
          (lambda (operations settled)
            (desktop-operations-view-job-cancel
             operations job-id :settled-function settled)))))))

(-> desktop-conversation-view--reread (desktop-conversation-view keyword function) null)
(defun desktop-conversation-view--reread (view command apply)
  "Read native COMMAND on a worker and APPLY its value on the main loop, then render.

The value is dropped when a reconnect snapshot began a new projection epoch
after the read started, so only an authoritative snapshot ever replaces state."
  (let* ((subscription (desktop-conversation-view-subscription view))
         (projection   (desktop-conversation-view-projection view))
         (epoch        (desktop-projection-epoch projection)))
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (handler-case
           (let ((value (desktop-operations-view--native-value
                         (desktop-operations-view--call-on subscription command))))
             (desktop-conversation-view--post-main
              view
              (lambda ()
                (when (eql epoch (desktop-projection-epoch projection))
                  (funcall apply value)
                  (desktop-conversation-view--render view)))))
         (error ()
           nil)))))
  nil)

(-> desktop-conversation-view--refresh-native (desktop-conversation-view list) null)
(defun desktop-conversation-view--refresh-native (view state)
  "Read the plan, jobs and client state again when the native events that change them arrive.

The native channel publishes no job lifecycle event, so a job tool's record, a
job completion and the live-job count mark the moments a job can have changed,
and each completed provider request, counted on the status edge, marks new
context usage. A model the channel state publishes changes provider readiness.
The snapshot already carries every value, so the first render only records
what it saw."
  (let* ((entries      (getf state :entries))
         (subscription (desktop-conversation-view-subscription view))
         (projection   (desktop-conversation-view-projection view))
         (channel      (let ((channel (getf state :channel-state)))
                         (and (consp channel)
                              (if (oddp (length channel)) (rest channel) channel))))
         (jobs         (list (remove-if-not
                              (lambda (entry) (member (getf entry :kind) '(:tool :job)))
                              entries)
                             (getf channel :job-live-count)))
         (previous     (desktop-conversation-view-refresh-signatures view))
         (status       (getf state :status))
         (requests     (+ (getf previous :requests 0)
                          (if (and (eq status :provider-request-completed)
                                   (not (eq status (getf previous :status))))
                              1
                              0)))
         (signatures   (list :plan     (remove-if-not
                                        (lambda (entry) (eq (getf entry :kind) :plan))
                                        entries)
                             :jobs     jobs
                             :state    (list jobs requests (getf channel :model))
                             :status   status
                             :requests requests)))
    (setf (desktop-conversation-view-refresh-signatures view) signatures)
    (when previous
      (flet ((changed-p (key)
               (not (equal (getf previous key) (getf signatures key)))))
        (when (changed-p :plan)
          (desktop-conversation-view--reread
           view :plan
           (lambda (plan) (setf (desktop-subscription-plan subscription) plan))))
        (when (changed-p :jobs)
          (desktop-conversation-view--reread
           view :jobs
           (lambda (rows) (desktop-projection-note-native projection :jobs rows))))
        (when (changed-p :state)
          (desktop-conversation-view--reread
           view :client-state
           (lambda (client)
             (desktop-projection-note-native projection :client-state client)))))))
  nil)

(-> desktop-conversation-view--context-text (list) string)
(defun desktop-conversation-view--context-text (state)
  "Return the goal, context usage and delegated-work labels STATE makes relevant."
  (let* ((client    (getf state :client-state))
         (objective (getf (getf client :goal) :objective))
         (usage     (getf client :usage))
         (limit     (getf usage :context-limit))
         (jobs      (getf client :live-job-count)))
    (format nil "~{~A~^ | ~}"
            (append
             (when (non-empty-string-p objective)
               (list (format nil "Goal: ~A"
                             (bounded-string
                              objective
                              :limit *application-client-conversation-history-title-limit*))))
             (when (and (getf usage :context-measured-p)
                        (typep (getf usage :context-used) '(integer 0))
                        (typep limit '(integer 1)))
               (list (format nil "Context ~D%"
                             (round (* 100 (getf usage :context-used)) limit))))
             (when (typep jobs '(integer 1))
               (list (format nil "~D delegated job~:P" jobs)))))))

(-> desktop-conversation-view--render-context (desktop-conversation-view list) null)
(defun desktop-conversation-view--render-context (view state)
  "Show VIEW's contextual labels near the composer only when STATE has any."
  (let ((text  (desktop-conversation-view--context-text state))
        (label (desktop-conversation-view-context-label view)))
    (setf (gtk:label-text label) text
          (gtk:widget-tooltip-text label) text
          (gtk:widget-visible-p label) (plusp (length text))))
  nil)

(-> desktop-conversation-view--render-recovery (desktop-conversation-view list) null)
(defun desktop-conversation-view--render-recovery (view state)
  "Show the recovery note STATE and VIEW's attachment and turn progress call for."
  (let* ((progress    (desktop-conversation-view-progress view))
         (retrying-p  (not (null (desktop-conversation-view-world-retry view))))
         (submissions (desktop-conversation-view-submission-history view))
         (failed      (desktop-chat--failed-submission state submissions)))
    (funcall (desktop-conversation-view-recovery-update view)
             (desktop-chat-recovery
              state
              :world-missing-p   (and retrying-p
                                      (not (desktop-conversation-view-attach-failed-p view)))
              :attach-failed-p   (and retrying-p
                                      (desktop-conversation-view-attach-failed-p view))
              :silent-seconds    (and progress (- (desktop-chat--seconds) (rest progress)))
              :failed-submission failed
              :failed-retry-p    (desktop-chat--failed-retry-p state submissions failed))
             (desktop-conversation-view-recovery-pending view)))
  nil)

(-> desktop-conversation-view--watch-progress (desktop-conversation-view) null)
(defun desktop-conversation-view--watch-progress (view)
  "Measure VIEW's busy turn again every second while it is shown.

A stalled turn produces no event that would render it, so only this watcher
can reveal the stall."
  (let ((widget (desktop-conversation-view-widget view)))
    (unless (or (desktop-conversation-view-progress-watched-p view)
                (not (gtk:widget-mapped-p widget)))
      (setf (desktop-conversation-view-progress-watched-p view) t)
      (gtk:timeout-add
       +desktop-chat-progress-interval-ms+
       (lambda ()
         (let ((watching-p (and (gtk:widget-mapped-p widget)
                                (desktop-conversation-view-progress view)
                                t)))
           (setf (desktop-conversation-view-progress-watched-p view) watching-p)
           (when watching-p
             (desktop-conversation-view--render-recovery
              view (desktop-projection-state (desktop-conversation-view-projection view))))
           watching-p)))))
  nil)

(-> desktop-conversation-view--note-progress (desktop-conversation-view list) null)
(defun desktop-conversation-view--note-progress (view state)
  "Remember when STATE's busy turn last produced a channel event.

Any event counts as progress because the world publishes no separate
heartbeat. A turn waiting on an approval is waiting on the user, not stalled.
Progress also ends a spent Cancel turn, because a queued turn can keep the
view busy after the cancelled one ends."
  (let ((sequence (getf state :sequence)))
    (cond
      ((not (and (eq (getf state :connection-state) :ready)
                 (desktop-conversation-view--busy-p state)
                 (null (getf state :pending-approval))))
       (setf (desktop-conversation-view-progress view) nil
             (desktop-conversation-view-recovery-pending view)
             (remove :cancel (desktop-conversation-view-recovery-pending view))))
      ((not (eql sequence (first (desktop-conversation-view-progress view))))
       (setf (desktop-conversation-view-progress view)
             (cons sequence (desktop-chat--seconds))
             (desktop-conversation-view-recovery-pending view)
             (remove :cancel (desktop-conversation-view-recovery-pending view)))
       (desktop-conversation-view--watch-progress view))))
  nil)

(-> desktop-conversation-view-show-missing-world (desktop-conversation-view function) null)
(defun desktop-conversation-view-show-missing-world (view retry)
  "Show that no world is running and offer RETRY as one explicit attachment attempt."
  (setf (desktop-conversation-view-world-retry view) retry
        (desktop-conversation-view-attach-failed-p view) nil
        (desktop-conversation-view-recovery-pending view)
        (remove :retry (desktop-conversation-view-recovery-pending view)))
  (desktop-conversation-view--render view)
  nil)

(-> desktop-conversation-view-show-attach-failure
    (desktop-conversation-view function)
    null)
(defun desktop-conversation-view-show-attach-failure (view retry)
  "Show that a running world's channel could not be attached and offer RETRY."
  (setf (desktop-conversation-view-world-retry view) retry
        (desktop-conversation-view-attach-failed-p view) t
        (desktop-conversation-view-recovery-pending view)
        (remove :retry (desktop-conversation-view-recovery-pending view)))
  (desktop-conversation-view--render view)
  nil)

(-> desktop-conversation-view--retry-world (desktop-conversation-view) null)
(defun desktop-conversation-view--retry-world (view)
  "Look for the world once more, ignoring clicks until that attempt ends."
  (unless (member :retry (desktop-conversation-view-recovery-pending view))
    (push :retry (desktop-conversation-view-recovery-pending view))
    (desktop-conversation-view--render view)
    (funcall (desktop-conversation-view-world-retry view)))
  nil)

(-> desktop-conversation-view-open-console (desktop-conversation-view) null)
(defun desktop-conversation-view-open-console (view)
  "Open VIEW's channel in the Full console, where provider sign-in happens.

Clicks are ignored until the launch returns, so one click opens one terminal."
  (unless (member :console (desktop-conversation-view-recovery-pending view))
    (push :console (desktop-conversation-view-recovery-pending view))
    (desktop-conversation-view--post-worker
     view
     (lambda ()
       (let ((opened-p (handler-case
                           (desktop-capabilities-console-open view)
                         (error ()
                           nil))))
         (desktop-conversation-view--post-main
          view
          (lambda ()
            (setf (desktop-conversation-view-recovery-pending view)
                  (remove :console (desktop-conversation-view-recovery-pending view)))
            (desktop-conversation-view--render view)
            (unless opened-p
              (desktop-conversation-view--set-status
               view "The setup console could not open.")))))))
    (desktop-conversation-view--render view))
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

(-> desktop-conversation-view--reconcile-rows (desktop-conversation-view list) boolean)
(defun desktop-conversation-view--reconcile-rows (view entries)
  "Make VIEW's history rows match ENTRIES, building new rows and updating changed ones.

A row that only changed place is detached and inserted again, never rebuilt, so
its widgets keep their identity, focus and expansion. Return whether any row was
added, moved, updated or removed."
  (let* ((history  (desktop-conversation-view-history-list view))
         (previous (desktop-conversation-view-history-rows view))
         (keys     (mapcar #'desktop-conversation-view--entry-key entries))
         (kept     (remove-if-not
                    (lambda (record)
                      (member (desktop-chat-history-row-key record) keys
                              :test #'equal))
                    previous))
         (changed-p (/= (length previous) (length kept)))
         (stable   (desktop-chat--increasing-subsequence
                    (loop for key in keys
                          for position = (position key kept
                                                   :key #'desktop-chat-history-row-key
                                                   :test #'equal)
                          when position
                            collect position)))
         (moved    (loop for record in kept
                         for position from 0
                         unless (member position stable)
                           collect record))
         (current  nil))
    (dolist (record previous)
      (when (or (member record moved) (not (member record kept)))
        (when (member record moved)
          (setf (gtk:list-box-row-child (desktop-chat-history-row-row record)) nil))
        (gtk:list-box-remove history (desktop-chat-history-row-row record))))
    (loop for entry in entries
          for key in keys
          for index from 0
          for record = (find key kept :key #'desktop-chat-history-row-key
                                      :test #'equal)
          do (cond
               ((null record)
                (multiple-value-bind (widget update)
                    (desktop-conversation-view--build-row view entry)
                  (gtk:list-box-insert history widget index)
                  (setf changed-p t)
                  (push (desktop-chat-history-row-create
                         key entry widget
                         (gtk:list-box-get-row-at-index history index)
                         update)
                        current)))
               (t
                (when (member record moved)
                  (gtk:list-box-insert
                   history (desktop-chat-history-row-widget record) index)
                  (setf (desktop-chat-history-row-row record)
                        (gtk:list-box-get-row-at-index history index)
                        changed-p t))
                (unless (equal entry (desktop-chat-history-row-entry record))
                  (funcall (desktop-chat-history-row-update record) entry)
                  (setf (desktop-chat-history-row-entry record) entry
                        changed-p t))
                (push record current))))
    (setf (desktop-conversation-view-history-rows view) (nreverse current))
    changed-p))

(-> desktop-conversation-view--render-messages
    (desktop-conversation-view list &key (:scroll-p boolean)) null)
(defun desktop-conversation-view--render-messages (view state &key (scroll-p t))
  "Reconcile message and activity rows and track unread updates."
  (when (desktop-conversation-view--reconcile-rows
         view (desktop-conversation-view--display-items view state))
    (unless (desktop-chat-following-p view)
      (setf (gethash view *desktop-chat-unread*) t))
    (desktop-conversation-view--scroll-history-to-end view :force scroll-p)
    (desktop-chat-feedback-update view))
  nil)

(-> desktop-chat-activity (list) keyword)
(defun desktop-chat-activity (state)
  "Classify current connection, approval and turn activity for the chat toolbar."
  (cond ((eq (getf state :connection-state) :disconnected)
         :offline)
        ((not (eq (getf state :connection-state) :ready))
         :connecting)
        ((getf state :pending-approval)
         :approval)
        ((member (getf state :status) '(:cancelling :stopping))
         :stopping)
        ((and (desktop-conversation-view--busy-p state)
              (plusp (length (getf state :streaming-text))))
         :replying)
        ((desktop-conversation-view--busy-p state)
         :working)
        (t
         :ready)))

(-> desktop-chat-feedback-update (desktop-conversation-view) null)
(defun desktop-chat-feedback-update (view)
  "Update Latest without moving the viewport or consuming unread content."
  (let* ((widget      (desktop-conversation-view-widget view))
         (button
           (and widget
                (desktop-widget-find-by-name widget "desktop-latest-button")))
         (following-p (desktop-chat-following-p view)))
    (when following-p (remhash view *desktop-chat-unread*))
    (when button
      (let* ((unread-p (not (null (gethash view *desktop-chat-unread*))))
             (label
               (if unread-p
                   "New messages"
                   "Latest")))
        (setf (gtk:button-label (desktop-widget-as button "Button")) label
              (gtk:widget-sensitive-p button) (not following-p)
              (gtk:widget-tooltip-text button)
              (if following-p
                  "Showing the newest messages"
                  "Jump to the newest messages"))
        (if unread-p
            (gtk:widget-add-css-class button "suggested-action")
            (gtk:widget-remove-css-class button "suggested-action")))))
  nil)

(-> desktop-conversation-view--render-status (desktop-conversation-view list) null)
(defun desktop-conversation-view--render-status (view state)
  "Show readable activity and unread feedback instead of transport event names."
  (let* ((activity (desktop-chat-activity state))
         (widget   (desktop-conversation-view-widget view))
         (spinner
           (and widget
                (desktop-widget-as
                 (desktop-widget-find-by-name widget "desktop-chat-spinner")
                 "Spinner")))
         (running-p
           (not
            (null
             (member activity '(:connecting :working :replying :stopping))))))
    (desktop-conversation-view--set-status view
                                           (case activity
                                             (:offline
                                              "Offline, draft kept")
                                             (:connecting
                                              "Connecting...")
                                             (:approval
                                              "Needs approval")
                                             (:stopping
                                              "Stopping...")
                                             (:replying
                                              "Replying...")
                                             (:working
                                              "Working...")
                                             (otherwise
                                              "Ready")))
    (when spinner
      (setf (gtk:widget-visible-p spinner) running-p)
      (if running-p
          (gtk:spinner-start spinner)
          (gtk:spinner-stop spinner)))
    (when
        (and (not (desktop-chat-following-p view))
             (plusp (length (getf state :streaming-text))))
      (setf (gethash view *desktop-chat-unread*) t))
    (desktop-chat-feedback-update view))
  nil)

(-> desktop-conversation-view-set-avatar (desktop-conversation-view t) null)
(defun desktop-conversation-view-set-avatar (view avatar)
  "Attach AVATAR to VIEW and render its current projection state.

Every later render, including one after channel adoption, keeps the avatar in
step with the projection through the view's existing FIFO path."
  (setf (desktop-conversation-view-avatar view) avatar)
  (desktop-conversation-view--render view)
  nil)

(-> desktop-conversation-view-set-operations-view
    (desktop-conversation-view desktop-operations-view) null)
(defun desktop-conversation-view-set-operations-view (view operations-view)
  "Make OPERATIONS-VIEW render with VIEW's projection on the frontend thread.

Its approval container joins the chat flow so a pending decision stays
reachable while jobs and settings remain on the activity page."
  (declare (notinline desktop-operations-view-approval-widget))
  (setf (desktop-conversation-view-operations-view view) operations-view)
  (when operations-view
    (let ((approval (desktop-operations-view-approval-widget operations-view)))
      (unless (gtk:widget-parent approval)
        (gtk:box-append (desktop-conversation-view-approval-slot view)
                        approval))))
  (desktop-conversation-view--render view)
  nil)

(-> desktop-conversation-view--render (desktop-conversation-view) null)
(defun desktop-conversation-view--render (view)
  "Refresh every widget from the view's current projection."
  (when (desktop-conversation-view-widget view)
    (let ((state (desktop-projection-state
                  (desktop-conversation-view-projection view))))
      (let* ((at-end-p    (desktop-conversation-view--history-at-end-p view))
             (approval    (getf state :pending-approval))
             (approval-id (getf approval :id))
             (new-approval-p
               (and approval-id
                    (not (equal approval-id
                                (desktop-conversation-view-last-approval-id
                                 view))))))
        (setf (desktop-conversation-view-last-approval-id view) approval-id)
        (desktop-conversation-view--render-channels view state)
        (desktop-conversation-view--refresh-native view state)
        (desktop-conversation-view--render-context view state)
        (desktop-conversation-view--note-progress view state)
        (desktop-conversation-view--render-recovery view state)
        (desktop-conversation-view--render-messages
         view state :scroll-p at-end-p)
        (let ((avatar (desktop-conversation-view-avatar view)))
          (when avatar
            (desktop-avatar-observe avatar state)))
        (let ((operations (desktop-conversation-view-operations-view view)))
          (when operations
            (desktop-operations-view--render operations)))
        (when new-approval-p
          (desktop-conversation-view--scroll-history-to-end view :force t)))
      (desktop-conversation-view--render-status view state)))
  nil)

(-> desktop-conversation-view--busy-p (list) boolean)
(defun desktop-conversation-view--busy-p (state)
  "Return whether STATE's agent is working on a turn."
  (not (null (or (getf state :turn-active-p)
                 (member (getf state :status)
                         '(:working :thinking :running :active :starting :stopping
                           :cancelling :tool :acting :provider-request-started
                           :turn-started :tool-call-started :tool-execution-started))
                 (member (getf state :avatar) '(:thinking :acting :waiting))))))


;;;; -- Composer Capture --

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
  (let ((image (getf capture :pathname)))
    (desktop-conversation-view--set-attachment-state
     view (list :capture-id (getf capture :id)
                :pathname   image))
    (setf (gtk:picture-paintable
           (desktop-conversation-view-attachment-preview view))
          texture
          (gtk:label-text (desktop-conversation-view-attachment-label view))
          (format nil "Screenshot: ~A" (file-namestring image))
          (gtk:widget-visible-p (desktop-conversation-view-attachment-box view)) t
          (gtk:widget-sensitive-p (desktop-conversation-view-capture-button view)) nil))
  nil)

(-> desktop-conversation-view--clear-attachment-widgets
    (desktop-conversation-view)
    null)
(defun desktop-conversation-view--clear-attachment-widgets (view)
  "Hide VIEW's preview, leaving any owned capture for its worker to release."
  (setf (gtk:label-text (desktop-conversation-view-attachment-label view)) ""
        (gtk:picture-paintable
         (desktop-conversation-view-attachment-preview view))
        nil
        (gtk:widget-visible-p (desktop-conversation-view-attachment-box view)) nil
        (gtk:widget-sensitive-p (desktop-conversation-view-capture-button view)) t
        (gtk:widget-sensitive-p
         (desktop-conversation-view-remove-attachment-button view)) t)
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
  (let ((attachment (desktop-conversation-view-attachment view)))
    (when attachment
      (desktop-conversation-view--set-attachment-state view nil)
      (desktop-conversation-view--release-capture
       view (getf attachment :capture-id))))
  nil)

(-> desktop-conversation-view-capture-screen (desktop-conversation-view) null)
(defun desktop-conversation-view-capture-screen (view)
  "Capture one local screenshot for explicit attachment without sending a message.

The GTK callback only schedules work; the portal wait and image validation run
on the capture worker. A pending capture or submission owns the composer until
its terminal outcome."
  (let ((composer (desktop-conversation-view-composer-state view)))
    (unless (or (desktop-composer-state-attachment composer)
                (desktop-composer-state-capture-pending-p composer)
                (desktop-composer-state-submission composer))
      (setf (desktop-composer-state-capture-pending-p composer) t)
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
              (setf (desktop-composer-state-capture-pending-p composer) nil)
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
  (let ((attachment (desktop-conversation-view-attachment view)))
    (when (and attachment
               (equal capture-id (getf attachment :capture-id))
               (not (desktop-conversation-view--submission-pending-p view))
               (not (desktop-conversation-view--capture-pending-p view)))
      (desktop-conversation-view--set-attachment-state view nil)
      (desktop-conversation-view--clear-attachment-widgets view)
      (desktop-conversation-view--release-capture view capture-id)))
  nil)

(-> desktop-conversation-view--source (desktop-conversation-view list) keyword)
(defun desktop-conversation-view--source (view state)
  "Return the submission provenance STATE and VIEW's steering choice select."
  (if (desktop-conversation-view--busy-p state)
      (if (desktop-conversation-view-steer-p view) :steering :queue)
      :prompt))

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
  (let* ((composer   (desktop-conversation-view-composer-state view))
         (submission (desktop-composer-state-submission composer)))
    (when (and submission (equal submission-id (getf submission :id)))
      (setf (desktop-composer-state-submission composer) nil)
      (let ((attachment      (getf submission :attachment))
            (submitted-draft (getf submission :draft)))
        (ecase outcome
          (:admitted
           (when attachment
             (desktop-conversation-view--set-attachment-state view nil)
             (desktop-conversation-view--clear-attachment-widgets view)
             (desktop-conversation-view--release-capture
              view (getf attachment :capture-id)))
           (let ((buffer (desktop-conversation-view-composer-buffer view)))
             (when (equal (gtk:text-buffer-text buffer) submitted-draft)
               (setf (gtk:text-buffer-text buffer) ""))))
          (:failed
           (when attachment
             (desktop-conversation-view--set-attachment-state view nil)
             (desktop-conversation-view--clear-attachment-widgets view)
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
     &key draft attachment (source (desktop-conversation-view--source view state)))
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
    (setf (desktop-composer-state-submission
           (desktop-conversation-view-composer-state view))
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
         (buffer     (desktop-conversation-view-composer-buffer view))
         (draft      (gtk:text-buffer-text buffer))
         (text       (string-trim '(#\Space #\Tab #\Newline #\Return) draft))
         (composer   (desktop-conversation-view-composer-state view))
         (attachment (desktop-composer-state-attachment composer)))
    (cond
      ((desktop-composer-state-submission composer)
       nil)
      ((desktop-composer-state-capture-pending-p composer)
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
  (desktop-conversation-view--disconnect-scroll-handler view)
  (setf (desktop-conversation-view-subscription view) subscription
        (desktop-conversation-view-projection view)
        (desktop-subscription-projection subscription)
        (desktop-conversation-view-last-conversations view) :unset
        (desktop-conversation-view-last-approval-id view) :unset
        (desktop-conversation-view-scroll-handler view) nil
        (desktop-conversation-view-history-rows view) nil
        (desktop-conversation-view-job-actions view) nil
        (desktop-conversation-view-refresh-signatures view) nil
        (desktop-conversation-view-world-retry view) nil
        (desktop-conversation-view-attach-failed-p view) nil
        (desktop-conversation-view-submission-history view) nil
        (desktop-conversation-view-recovery-pending view) nil
        (desktop-conversation-view-progress view) nil)
  (gtk:list-box-remove-all (desktop-conversation-view-history-list view))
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

(-> desktop-conversation-view-focus-composer (desktop-conversation-view) null)
(defun desktop-conversation-view-focus-composer (view)
  "Move keyboard focus to VIEW's message field."
  (let ((composer (desktop-conversation-view-composer view)))
    (when composer
      (gtk:widget-grab-focus composer)))
  nil)

(-> desktop-conversation-view--insert-newline (desktop-conversation-view) null)
(defun desktop-conversation-view--insert-newline (view)
  "Insert one newline at the composer's cursor."
  (gtk:text-buffer-insert-at-cursor
   (desktop-conversation-view-composer-buffer view)
   (string #\Newline))
  nil)

(-> desktop-conversation-view--composer-key-pressed (desktop-conversation-view t t) boolean)
(defun desktop-conversation-view--composer-key-pressed (view key-value state)
  "Handle RETURN-like KEY-VALUE with GTK modifier STATE for VIEW's composer."
  (cond
    ((not (member key-value (list +desktop-key-return+
                                  +desktop-key-keypad-enter+)))
     nil)
    ((logtest +desktop-shift-mask+ (or state 0))
     (desktop-conversation-view--insert-newline view)
     t)
    (t
     (desktop-conversation-view-submit view)
     t)))

(-> desktop-conversation-view--channel-activated
    (desktop-conversation-view t) null)
(defun desktop-conversation-view--channel-activated (view row)
  "Switch VIEW to the channel ROW names."
  (let* ((index       (gtk:list-box-row-index row))
         (identifiers (desktop-conversation-view-channel-ids view))
         (identifier  (and index
                           (<= 0 index)
                           (< index (length identifiers))
                           (nth index identifiers))))
    (when identifier
      (desktop-conversation-view-select-channel view identifier)))
  nil)

(-> desktop-conversation-view-create (desktop-subscription) desktop-conversation-view)
(defun desktop-conversation-view-create (subscription)
  "Create the GTK conversation surface for SUBSCRIPTION."
  (let* ((projection       (desktop-subscription-projection subscription))
         (view-widget      (gtk:make-box :orientation gtk:+orientation-vertical+
                                         :spacing     6))
         (navigation       (gtk:make-box :orientation gtk:+orientation-horizontal+
                                         :spacing     8))
         (channels-toggle  (gtk:make-button :label "Channels"))
         (new-chat         (gtk:make-button :label "New chat"))
         (body             (gtk:make-box :orientation gtk:+orientation-horizontal+
                                         :spacing     8))
         (channel-list     (gtk:make-list-box))
         (channel-panel    (gtk:make-scrolled-window))
         (main             (gtk:make-box :orientation gtk:+orientation-vertical+
                                         :spacing     6))
         (history-list     (gtk:make-list-box))
         (history-content  (gtk:make-box :orientation gtk:+orientation-vertical+
                                         :spacing     0))
         (history-scroll   (gtk:make-scrolled-window))
         (approval-slot    (gtk:make-box :orientation gtk:+orientation-vertical+
                                         :spacing     4))
         (composer         (gtk:make-text-view))
         (composer-buffer  (gtk:text-view-buffer composer))
         (composer-scroll  (gtk:make-scrolled-window))
         (context-label    (gtk:make-label :str ""))
         (composer-row     (gtk:make-box :orientation gtk:+orientation-horizontal+
                                         :spacing     6))
         (composer-actions (gtk:make-box :orientation gtk:+orientation-horizontal+
                                         :spacing     6))
         (capture-button   (gtk:make-button :label "Capture screen"))
         (send-button      (gtk:make-button :label "Send"))
         (attachment-box   (gtk:make-box :orientation gtk:+orientation-horizontal+
                                         :spacing     6))
         (attachment-image (gtk:make-picture))
         (attachment-label (gtk:make-label :str ""))
         (remove-button    (gtk:make-button :label "Remove"))
         (steer-toggle     (gtk:make-check-button :label "Steer busy turn"))
         (status           (gtk:make-label :str "")))
    (setf (gtk:widget-name view-widget) "desktop-conversation-view"
          (gtk:widget-name navigation) "desktop-conversation-nav"
          (gtk:widget-name channels-toggle) "desktop-channels-toggle"
          (gtk:widget-name channel-panel) "desktop-channel-panel"
          (gtk:widget-name channel-list) "desktop-channel-list"
          (gtk:widget-name history-list) "desktop-history-list"
          (gtk:widget-name history-scroll) "desktop-history-scroll"
          (gtk:widget-name approval-slot) "desktop-approval-slot"
          (gtk:widget-name composer) "desktop-composer"
          (gtk:widget-name composer-scroll) "desktop-composer-scroll"
          (gtk:widget-name send-button) "desktop-send"
          (gtk:widget-name new-chat) "desktop-new-chat"
          (gtk:widget-name steer-toggle) "desktop-steer-toggle"
          (gtk:widget-name capture-button) "desktop-capture-screen"
          (gtk:widget-name attachment-box) "desktop-attachment-box"
          (gtk:widget-name attachment-image) "desktop-attachment-preview"
          (gtk:widget-name remove-button) "desktop-attachment-remove"
          (gtk:widget-name status) "desktop-status"
          (gtk:widget-name context-label) "desktop-context-label"
          (gtk:label-ellipsize context-label)
          gtk:+inscription-overflow-ellipsize-end+
          (gtk:label-xalign context-label) 0.0
          (gtk:widget-visible-p context-label) nil
          (gtk:widget-tooltip-text channels-toggle)
          "Show or hide the channel list"
          (gtk:widget-tooltip-text new-chat) "Start a new conversation"
          (gtk:widget-tooltip-text capture-button)
          "Capture this screen and attach it to your next message"
          (gtk:widget-tooltip-text send-button) "Send message (Enter)"
          (gtk:widget-tooltip-text steer-toggle)
          "Send the next message into the running turn instead of queueing it"
          (gtk:widget-hexpand-p view-widget) t
          (gtk:widget-vexpand-p view-widget) t
          (gtk:widget-hexpand-p body) t
          (gtk:widget-vexpand-p body) t
          (gtk:widget-vexpand-p channel-panel) t
          (gtk:widget-size-request channel-panel) '(200 -1)
          (gtk:widget-visible-p channel-panel) nil
          (gtk:widget-hexpand-p main) t
          (gtk:widget-vexpand-p main) t
          (gtk:widget-vexpand-p history-scroll) t
          (gtk:widget-hexpand-p history-scroll) t
          (gtk:widget-hexpand-p composer-scroll) t
          (gtk:widget-size-request composer-scroll) '(-1 70)
          (gtk:label-ellipsize status)
          gtk:+inscription-overflow-ellipsize-end+
          (gtk:label-max-width-chars status) 28
          (gtk:widget-hexpand-p status) t
          (gtk:widget-halign status) gtk:+align-end+
          (gtk:list-box-activate-on-single-click-p channel-list) t
          (gtk:scrolled-window-child channel-panel) channel-list
          (gtk:scrolled-window-child history-scroll) history-content
          (gtk:scrolled-window-child composer-scroll) composer
          (gtk:scrolled-window-min-content-height history-scroll) 0
          (gtk:widget-margin-start view-widget) 8
          (gtk:widget-margin-end view-widget) 8
          (gtk:widget-margin-top view-widget) 2
          (gtk:widget-margin-bottom view-widget) 2)
    (gtk:box-append navigation channels-toggle)
    (gtk:box-append navigation new-chat)
    (gtk:box-append navigation status)
    (gtk:box-append navigation steer-toggle)
    (gtk:box-append history-content history-list)
    (gtk:box-append history-content approval-slot)
    (gtk:box-append main history-scroll)
    (gtk:box-append attachment-box attachment-image)
    (gtk:box-append attachment-box attachment-label)
    (gtk:box-append attachment-box remove-button)
    (setf (gtk:widget-visible-p attachment-box) nil
          (gtk:widget-size-request attachment-image) '(120 90))
    (gtk:box-append main attachment-box)
    (gtk:box-append composer-row composer-scroll)
    (gtk:box-append composer-actions capture-button)
    (gtk:box-append composer-actions send-button)
    (gtk:box-append composer-row composer-actions)
    (gtk:widget-add-css-class context-label "dim-label")
    (gtk:box-append main context-label)
    (gtk:box-append main composer-row)
    (gtk:box-append body channel-panel)
    (gtk:box-append body main)
    (gtk:box-append view-widget navigation)
    (gtk:box-append view-widget body)
    (let ((view (%make-desktop-conversation-view
                 :subscription             subscription
                 :projection               projection
                 :dispatcher               (desktop-main-loop-dispatcher-create)
                 :widget                   view-widget
                 :navigation               navigation
                 :channels-toggle          channels-toggle
                 :channel-panel            channel-panel
                 :channel-list             channel-list
                 :history-list             history-list
                 :history-scroll           history-scroll
                 :approval-slot            approval-slot
                 :composer                 composer
                 :composer-buffer          composer-buffer
                 :composer-scroll          composer-scroll
                 :send-button              send-button
                 :new-chat-button          new-chat
                 :status-label             status
                 :context-label            context-label
                 :steer-toggle             steer-toggle
                 :capture-button           capture-button
                 :attachment-box           attachment-box
                 :attachment-preview       attachment-image
                 :attachment-label         attachment-label
                 :remove-attachment-button remove-button)))
      (multiple-value-bind (recovery update)
          (desktop-chat-recovery-panel
           (list :copy-command
                 (lambda (button)
                   (desktop-chat-copy-message
                    button +desktop-world-command+
                    :label   "Copy command"
                    :tooltip "Copy the command that starts Autolith"))
                 :retry
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-conversation-view--retry-world view))
                 :settings
                 (lambda (button)
                   (declare (ignore button))
                   (funcall (desktop-conversation-view-settings-function view)))
                 :console
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-conversation-view-open-console view))
                 :retry-turn
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-conversation-view-retry-turn view))
                 :cancel
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-conversation-view-cancel-turn view))
                 :reconnect
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-conversation-view-reconnect view))))
        (gtk:box-insert-child-after main recovery attachment-box)
        (setf (desktop-conversation-view-recovery-update view) update))
      ;; The progress watcher stops while the chat is hidden, and a stalled
      ;; turn publishes no event that would restart it.
      (gtk:connect view-widget "map"
                   (lambda (widget)
                     (declare (ignore widget))
                     (when (desktop-conversation-view-progress view)
                       (desktop-conversation-view--watch-progress view)
                       (desktop-conversation-view--render-recovery
                        view (desktop-projection-state
                              (desktop-conversation-view-projection view))))))
      (gtk:connect channel-list "row-activated"
                   (lambda (list-box row)
                     (declare (ignore list-box))
                     (desktop-conversation-view--channel-activated view row)))
      (gtk:connect channels-toggle "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (setf (gtk:widget-visible-p channel-panel)
                           (not (gtk:widget-visible-p channel-panel)))))
      (gtk:connect new-chat "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-conversation-view-new-chat view)))
      (gtk:connect send-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-conversation-view-submit view)))
      (gtk:connect steer-toggle "toggled"
                   (lambda (button)
                     (setf (desktop-conversation-view-steer-p view)
                           (gtk:check-button-active-p button))))
      (gtk:connect capture-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-conversation-view-capture-screen view)))
      (gtk:connect remove-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (let ((attachment
                             (desktop-conversation-view-attachment view)))
                       (when attachment
                         (desktop-conversation-view-remove-attachment
                          view (getf attachment :capture-id))))))
      (let ((controller (gtk:make-event-controller-key)))
        (setf (gtk:event-controller-propagation-phase controller)
              gtk:+propagation-phase-capture+)
        (gtk:connect controller "key-pressed"
                     (lambda (controller key-value key-code state)
                       (declare (ignore controller key-code))
                       (desktop-conversation-view--composer-key-pressed
                        view key-value state)))
        (gtk:widget-add-controller composer controller)
        (setf (desktop-conversation-view-key-controller view) controller))
      (desktop-conversation-view--install-dispatch view subscription)
      (desktop-conversation-view--render view)
      view)))
