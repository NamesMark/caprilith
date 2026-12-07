(in-package #:autolith)

;;;; -- Ordered Desktop Projection --

(defstruct (desktop-projection
            (:constructor %make-desktop-projection (&key contents)))
  "One channel's ordered presentation state and its mutation lock."
  (lock
   (make-lock "Autolith desktop projection")
   :read-only t)
  (contents
   nil
   :type list))

(-> desktop-projection--initial-state (list boolean) list)
(defun desktop-projection--initial-state (snapshot disconnected-p)
  "Return the state a fresh SNAPSHOT describes."
  (let* ((pending          (getf snapshot :pending-approval))
         (connection-state (or (getf snapshot :connection-state)
                               (if disconnected-p :disconnected :ready)))
         (avatar
           (cond
             (pending
              :waiting)
             ((eq connection-state :disconnected)
              :disconnected)
             ((getf snapshot :avatar))
             (t
              :idle))))
    (list :sequence               (getf snapshot :sequence)
          :record-sequence        (getf snapshot :record-sequence)
          :channel-id             (getf snapshot :channel-id)
          :conversation-id        (getf snapshot :conversation-id)
          :conversation-title     (getf snapshot :conversation-title)
          :messages               (remove-if-not #'desktop-projection--message-p
                                         (copy-tree (getf snapshot :messages)))
          :streaming-text         ""
          :turn-active-p          nil
          :pending-approval       (copy-tree pending)
          :jobs                   (copy-tree (getf snapshot :jobs))
          :settings               (copy-tree (getf snapshot :settings))
          :models                 (copy-tree (getf snapshot :models))
          :channel-state          (copy-tree (getf snapshot :channel-state))
          :client-state           (copy-tree (getf snapshot :client-state))
          :conversations          (copy-tree (getf snapshot :conversations))
          :connection-state       connection-state
          :status                 nil
          :avatar                 avatar
          :approval-return-avatar nil
          :submission-ids         nil)))

(-> desktop-projection-create () desktop-projection)
(defun desktop-projection-create ()
  "Create an empty projection that reports no connection."
  (%make-desktop-projection
   :contents (desktop-projection--initial-state nil t)))

(-> desktop-projection-reset (desktop-projection t) null)
(defun desktop-projection-reset (projection snapshot)
  "Atomically replace PROJECTION's state with SNAPSHOT.

SNAPSHOT is a plist carrying :sequence, :record-sequence, the channel and
conversation metadata, :messages, :pending-approval, :jobs, :settings,
:models, :channel-state, :client-state, :conversations and :connection-state."
  (let ((state (desktop-projection--initial-state
                (if (listp snapshot) snapshot nil) nil)))
    (with-lock-held ((desktop-projection-lock projection))
      (setf (desktop-projection-contents projection) state)))
  nil)

(-> desktop-projection-state (desktop-projection) list)
(defun desktop-projection-state (projection)
  "Return a private copy of PROJECTION's current state.

The state carries the sequence cursor, metadata, :messages, :streaming-text,
:turn-active-p, :pending-approval, :jobs, :settings, :models, :channel-state,
:client-state, :conversations, :connection-state, :status, :avatar and
:submission-ids."
  (with-lock-held ((desktop-projection-lock projection))
    (copy-tree (desktop-projection-contents projection))))

(-> desktop-projection-note-submission (desktop-projection t) null)
(defun desktop-projection-note-submission (projection submission-id)
  "Record SUBMISSION-ID so a repeated submission can be recognized."
  (when (and (desktop-projection-p projection)
             (non-empty-string-p submission-id))
    (with-lock-held ((desktop-projection-lock projection))
      (let ((state (copy-list (desktop-projection-contents projection))))
        (setf (getf state :submission-ids)
              (adjoin submission-id (getf state :submission-ids)
                      :test #'equal))
        (setf (desktop-projection-contents projection) state))))
  nil)

(-> desktop-projection--status-avatar (t) t)
(defun desktop-projection--status-avatar (status)
  "Return the avatar state STATUS selects, or NIL when it selects none."
  (case status
    ((:working :thinking :running :active :starting :stopping :cancelling
      :provider-request-started :turn-started)
     :thinking)
    ((:tool :acting :tool-call-started :tool-execution-started)
     :acting)
    ((:approval :waiting :approval-requested)
     :waiting)
    ((:idle :waiting-for-input :turn-finished)
     :idle)
    ((:disconnected :closed)
     :disconnected)
    ((:failed :failure :error)
     :error)
    (otherwise
     nil)))

(-> desktop-projection--approval-payload (list) list)
(defun desktop-projection--approval-payload (fields)
  "Return FIELDS without the event envelope."
  (let ((payload (copy-list fields)))
    (remf payload :sequence)
    (remf payload :record-sequence)
    payload))

(-> desktop-projection--apply-status (list t) list)
(defun desktop-projection--apply-status (state status)
  "Apply one server STATUS to STATE and return STATE."
  (setf (getf state :status) status)
  (when (eq status :disconnected)
    (setf (getf state :connection-state) :disconnected))
  (let ((avatar (desktop-projection--status-avatar status)))
    (when avatar
      (setf (getf state :avatar) avatar)))
  state)

(-> desktop-projection--apply-channel-state (list t) list)
(defun desktop-projection--apply-channel-state (state payload)
  "Apply a channel-state PAYLOAD to STATE and return STATE."
  (setf (getf state :channel-state) payload)
  (let ((connection (and (listp payload) (getf payload :connection-state)))
        (reported   (cond
                      ((keywordp payload)
                       payload)
                      ((listp payload)
                       (getf payload :state)))))
    (when connection
      (setf (getf state :connection-state) connection))
    (cond
      ((eq reported :disconnected)
       (setf (getf state :connection-state) :disconnected)
       (setf (getf state :avatar) :disconnected))
      (t
       (let ((avatar (desktop-projection--status-avatar reported)))
         (when avatar
           (setf (getf state :avatar) avatar))))))
  state)

(-> desktop-projection--message-p (t) boolean)
(defun desktop-projection--message-p (entry)
  "Return whether ENTRY is a chat message, the only kind the legacy view renders."
  (and (consp entry) (member (getf entry :kind) '(nil :message)) t))

(-> desktop-projection--apply-event (list keyword list integer) list)
(defun desktop-projection--apply-event (state kind fields sequence)
  "Apply one validated event KIND with FIELDS and SEQUENCE to STATE."
  (let ((next (copy-list state)))
    (setf (getf next :sequence) sequence)
    (case kind
      (:record
       (when-let ((entry (application-client-conversation-history--record
                          (getf fields :record))))
         (when (desktop-projection--message-p entry)
           (setf (getf next :messages)
                 (append (getf next :messages) (list entry)))
           (when (and (eq (getf entry :role) :assistant)
                      (getf next :turn-active-p))
             (setf (getf next :turn-active-p) nil
                   (getf next :streaming-text) "")))))
      (:text
       (let ((delta (getf fields :delta)))
         (setf (getf next :streaming-text)
               (if (getf next :turn-active-p)
                   (concatenate 'string (getf next :streaming-text) delta)
                   delta))
         (setf (getf next :turn-active-p) t)))
      (:status
       (setf next (desktop-projection--apply-status next (getf fields :status))))
      (:approval
       (unless (eq (getf next :avatar) :waiting)
         (setf (getf next :approval-return-avatar) (getf next :avatar)))
       (setf (getf next :pending-approval)
             (desktop-projection--approval-payload fields))
       (setf (getf next :avatar) :waiting))
      (:approval-settled
       (setf (getf next :pending-approval) nil)
       (setf (getf next :avatar)
             (or (getf next :approval-return-avatar) :idle))
       (setf (getf next :approval-return-avatar) nil))
      (:state
       (setf next (desktop-projection--apply-channel-state
                   next (getf fields :state))))
      (:work-finished
       (setf (getf next :turn-active-p) nil
             (getf next :streaming-text) "")
       (if (getf fields :idle-p)
           (progn
             (setf (getf next :status) :idle)
             (setf (getf next :avatar) :idle))
           (setf (getf next :avatar) :thinking))))
    next))

(-> desktop-projection--valid-event-p (keyword list) boolean)
(defun desktop-projection--valid-event-p (kind fields)
  "Return true when KIND's required FIELDS are well formed."
  (case kind
    (:record
     (consp (getf fields :record)))
    (:text
     (stringp (getf fields :delta)))
    (:status
     (keywordp (getf fields :status)))
    (:approval
     (non-empty-string-p (getf fields :id)))
    (:approval-settled
     (non-empty-string-p (getf fields :id)))
    (:state
     (let ((state (getf fields :state)))
       (or (keywordp state) (consp state))))
    (:work-finished
     (or (null (getf fields :kind))
         (keywordp (getf fields :kind))))
    (otherwise
     t)))

(-> desktop-projection-note-disconnected (desktop-projection) null)
(defun desktop-projection-note-disconnected (projection)
  "Mark PROJECTION disconnected until a fresh snapshot replaces its state."
  (with-lock-held ((desktop-projection-lock projection))
    (let ((state (copy-list (desktop-projection-contents projection))))
      (setf (getf state :connection-state) :disconnected
            (getf state :avatar)           :disconnected
            (getf state :turn-active-p)    nil
            (getf state :streaming-text)   "")
      (setf (desktop-projection-contents projection) state)))
  nil)

(-> desktop-projection-apply (desktop-projection t) boolean)
(defun desktop-projection-apply (projection event)
  "Validate and apply one EVENT in order, returning whether it changed PROJECTION."
  (unless (and (listp event) (keywordp (first event)))
    (return-from desktop-projection-apply nil))
  (let ((kind     (first event))
        (fields   (rest event))
        (sequence (getf (rest event) :sequence)))
    (unless (and (integerp sequence)
                 (>= sequence 0)
                 (desktop-projection--valid-event-p kind fields))
      (return-from desktop-projection-apply nil))
    (with-lock-held ((desktop-projection-lock projection))
      (let* ((state  (desktop-projection-contents projection))
             (cursor (getf state :sequence)))
        (unless (or (null cursor) (> sequence cursor))
          (return-from desktop-projection-apply nil))
        (when (eq kind :approval-settled)
          (let ((pending (getf state :pending-approval)))
            (unless (and pending
                         (equal (getf fields :id) (getf pending :id)))
              (return-from desktop-projection-apply nil))))
        (setf (desktop-projection-contents projection)
              (desktop-projection--apply-event state kind fields sequence))
        t))))
