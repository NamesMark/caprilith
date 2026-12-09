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
   :type list)
  (epoch
   0
   :type integer))

(-> desktop-projection--upsert-entry (list t) list)
(defun desktop-projection--upsert-entry (state entry)
  "Return STATE with ENTRY placed by :id in :sequence order.

A newer entry with a known :id replaces the fields it carries and keeps the
others, together with the first :sequence, so correlated activity updates in
place. A tool result therefore keeps the argument labels of its request.
:revision records the newest accepted sequence, so a late older update is
ignored."
  (let ((id       (and (consp entry) (getf entry :id)))
        (sequence (and (consp entry) (getf entry :sequence))))
    (unless (and (stringp id) (integerp sequence))
      (return-from desktop-projection--upsert-entry state))
    (let* ((next     (copy-list state))
           (entries  (getf state :entries))
           (existing (find id entries :key (lambda (item) (getf item :id))
                                      :test #'equal)))
      (cond
        ((null existing)
         (let ((tail (member-if (lambda (item) (> (getf item :sequence) sequence))
                                entries)))
           (setf (getf next :entries)
                 (append (ldiff entries tail) (list entry) tail))))
        ((> sequence (or (getf existing :revision) (getf existing :sequence)))
         (let ((merged (copy-list existing)))
           (loop for (key value) on entry by (partial #'nthcdr 2)
                 do (setf (getf merged key) value))
           (setf (getf merged :sequence) (getf existing :sequence)
                 (getf merged :revision) sequence)
           (setf (getf next :entries) (substitute merged existing entries)))))
      next)))

(-> desktop-projection--initial-state (list boolean) list)
(defun desktop-projection--initial-state (snapshot disconnected-p)
  "Return the state a fresh SNAPSHOT describes."
  (let* ((pending          (getf snapshot :pending-approval))
         (connection-state (or (getf snapshot :connection-state)
                               (if disconnected-p :disconnected :ready)))
         (prior-avatar
           (or (getf snapshot :avatar)
               (and (consp (getf snapshot :channel-state))
                    (desktop-projection--status-avatar
                     (getf (rest (getf snapshot :channel-state)) :state)))))
         (avatar
           (cond
             (pending
              :waiting)
             ((eq connection-state :disconnected)
              :disconnected)
             ((getf snapshot :avatar))
             (t
              :idle))))
    (reduce #'desktop-projection--upsert-entry
            (copy-tree (getf snapshot :entries))
            :initial-value
            (list :sequence               (getf snapshot :sequence)
                  :record-sequence        (getf snapshot :record-sequence)
                  :channel-id             (getf snapshot :channel-id)
                  :conversation-id        (getf snapshot :conversation-id)
                  :conversation-title     (getf snapshot :conversation-title)
                  :entries                nil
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
                  :approval-return-avatar (and pending prior-avatar)
                  :credentials-rejected-p nil
                  :failed-submission-id   nil
                  :submission-ids         nil))))

(-> desktop-projection-create () desktop-projection)
(defun desktop-projection-create ()
  "Create an empty projection that reports no connection."
  (%make-desktop-projection
   :contents (desktop-projection--initial-state nil t)))

(-> desktop-projection-reset (desktop-projection t) null)
(defun desktop-projection-reset (projection snapshot)
  "Atomically replace PROJECTION's state with SNAPSHOT and start a new epoch.

A native read that began in an earlier epoch is stale once this returns.

SNAPSHOT is a plist carrying :sequence, :record-sequence, the channel and
conversation metadata, :entries, :pending-approval, :jobs, :settings,
:models, :channel-state, :client-state, :conversations and :connection-state."
  (let ((state (desktop-projection--initial-state
                (if (listp snapshot) snapshot nil) nil)))
    (with-lock-held ((desktop-projection-lock projection))
      (incf (desktop-projection-epoch projection))
      (setf (desktop-projection-contents projection) state)))
  nil)

(-> desktop-projection-state (desktop-projection) list)
(defun desktop-projection-state (projection)
  "Return a private copy of PROJECTION's current state.

The state carries the sequence cursor, metadata, :entries, :streaming-text,
:turn-active-p, :pending-approval, :jobs, :settings, :models, :channel-state,
:client-state, :conversations, :connection-state, :status, :avatar,
:credentials-rejected-p, :failed-submission-id and :submission-ids."
  (with-lock-held ((desktop-projection-lock projection))
    (copy-tree (desktop-projection-contents projection))))

(-> desktop-projection-note-native (desktop-projection keyword t) null)
(defun desktop-projection-note-native (projection key value)
  "Replace PROJECTION's :jobs or :client-state with a fresh native read of it."
  (when (member key '(:jobs :client-state))
    (with-lock-held ((desktop-projection-lock projection))
      (let ((state (copy-list (desktop-projection-contents projection))))
        (setf (getf state key) (copy-tree value))
        (setf (desktop-projection-contents projection) state))))
  nil)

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

(-> desktop-projection--credentials-rejected-p (list) boolean)
(defun desktop-projection--credentials-rejected-p (record)
  "Return whether turn-aborted RECORD ended on an authentication error.

The record names its condition class only as printed text, so the class is
looked up without interning anything the world sent."
  (let* ((type   (getf (rest record) :condition-type))
         (name   (and (stringp type)
                      (subseq type (1+ (or (position #\: type :from-end t) -1)))))
         (symbol (and name (find-symbol name '#:autolith)))
         (class  (and symbol (find-class symbol nil))))
    (and class (subtypep class 'authentication-error) t)))

(-> desktop-projection--apply-status (list t) list)
(defun desktop-projection--apply-status (state status)
  "Apply one server STATUS to STATE and return STATE."
  (setf (getf state :status) status)
  (when (eq status :disconnected)
    (setf (getf state :connection-state) :disconnected))
  (when (eq status :provider-request-completed)
    (setf (getf state :credentials-rejected-p) nil))
  (let ((avatar (desktop-projection--status-avatar status)))
    (when avatar
      (setf (getf state :avatar) avatar)))
  state)

(-> desktop-projection--apply-channel-state (list t) list)
(defun desktop-projection--apply-channel-state (state payload)
  "Apply a channel-state PAYLOAD to STATE and return STATE.

The world sends its status snapshot tagged with :WORLD-TERMINAL-STATUS before
the properties, so an odd-length payload is read without its tag."
  (setf (getf state :channel-state) payload)
  (let* ((fields     (if (and (consp payload) (oddp (length payload)))
                         (rest payload)
                         payload))
         (connection (and (listp fields) (getf fields :connection-state)))
         (reported   (cond
                       ((keywordp payload)
                        payload)
                       ((listp fields)
                        (getf fields :state)))))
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

(-> desktop-projection--streaming-entry (list) (option list))
(defun desktop-projection--streaming-entry (state)
  "Return STATE's active streaming assistant row, if any."
  (find-if (lambda (item) (getf item :streaming-p)) (getf state :entries)))

(-> desktop-projection--show-stream (list integer) list)
(defun desktop-projection--show-stream (state sequence)
  "Return STATE with one active assistant row showing its streaming text.

The row is named by the event SEQUENCE that began the stream."
  (let* ((entries (getf state :entries))
         (active  (desktop-projection--streaming-entry state))
         (row     (list :sequence    (if active
                                         (getf active :sequence)
                                         (1+ (reduce #'max entries
                                                     :key (lambda (item) (getf item :sequence))
                                                     :initial-value 0)))
                        :kind        :message
                        :id          (if active
                                         (getf active :id)
                                         (format nil "stream:~D" sequence))
                        :role        :assistant
                        :text        (getf state :streaming-text)
                        :streaming-p t)))
    (if active
        (let ((next (copy-list state)))
          (setf (getf next :entries) (substitute row active entries))
          next)
        (desktop-projection--upsert-entry state row))))

(-> desktop-projection--end-stream (list) list)
(defun desktop-projection--end-stream (state)
  "Return STATE with no active turn, streamed text or streaming row."
  (let ((next (copy-list state)))
    (setf (getf next :entries)
          (remove-if (lambda (item) (getf item :streaming-p)) (getf state :entries))
          (getf next :turn-active-p)  nil
          (getf next :streaming-text) "")
    next))

(-> desktop-projection--fit-entry (list (integer 0)) list)
(defun desktop-projection--fit-entry (entry budget)
  "Return ENTRY with its :text cut to fit BUDGET semantic characters.

The cut is the one a history page applies to its newest entry. ENTRY is
returned unchanged when it fits or carries no text."
  (let ((size (application-client-conversation-history--entry-size entry))
        (text (getf entry :text)))
    (if (or (<= size budget) (not (stringp text)))
        entry
        (let ((fitted (copy-list entry)))
          (setf (getf fitted :text)
                (bounded-string text :limit (max 0 (- budget (- size (length text))))))
          fitted))))

(-> desktop-projection--bound-entries (list) list)
(defun desktop-projection--bound-entries (entries)
  "Return ENTRIES without the oldest ones beyond the history page bounds.

Live append follows the overflow rule of a history page: the newest entries fit
the entry and semantic character limits, and the newest entry is cut to fit
when it alone exceeds the character limit. An active streaming row is never
dropped, so its identity survives, and it is cut to fit the character limit."
  (let* ((budget    *application-client-conversation-history-character-limit*)
         (fitted    (mapcar (lambda (entry)
                              (if (getf entry :streaming-p)
                                  (desktop-projection--fit-entry entry budget)
                                  entry))
                            entries))
         (streaming (remove-if-not (lambda (entry) (getf entry :streaming-p)) fitted))
         (room      (- *application-client-conversation-history-limit* (length streaming)))
         (remaining (max 0 (- budget
                              (reduce #'+ streaming
                                      :key #'application-client-conversation-history--entry-size))))
         (count     0)
         (full-p    nil)
         (kept      nil))
    (dolist (entry (reverse fitted) kept)
      (let ((size (application-client-conversation-history--entry-size entry)))
        (cond
          ((getf entry :streaming-p)
           (push entry kept))
          (full-p
           nil)
          ((zerop count)
           (let ((newest (desktop-projection--fit-entry entry remaining)))
             (incf count)
             (decf remaining (application-client-conversation-history--entry-size newest))
             (push newest kept)))
          ((and (< count room) (<= size remaining))
           (incf count)
           (decf remaining size)
           (push entry kept))
          (t
           (setf full-p t)))))))

(-> desktop-projection--apply-event (list keyword list integer) list)
(defun desktop-projection--apply-event (state kind fields sequence)
  "Apply one validated event KIND with FIELDS and SEQUENCE to STATE."
  (let ((next (copy-list state)))
    (setf (getf next :sequence) sequence)
    (case kind
      (:record
       (when (eq (first (getf fields :record)) :turn-aborted)
         (setf (getf next :credentials-rejected-p)
               (desktop-projection--credentials-rejected-p (getf fields :record))))
       (when-let ((entry (application-client-conversation-history--record
                          (getf fields :record))))
         (let ((stream (desktop-projection--streaming-entry next)))
           (when (and (eq (getf entry :kind) :message)
                      (eq (getf entry :role) :assistant)
                      (getf next :turn-active-p))
             (setf next (desktop-projection--end-stream next))
             (when stream
               (setf entry (append entry (list :view-id (getf stream :id)))))))
         (setf next (desktop-projection--upsert-entry next entry))))
      (:text
       (let ((delta (getf fields :delta)))
         (setf (getf next :streaming-text)
               (if (getf next :turn-active-p)
                   (concatenate 'string (getf next :streaming-text) delta)
                   delta))
         (setf (getf next :turn-active-p) t)
         (setf next (desktop-projection--show-stream next sequence))))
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
       (when (member (getf fields :kind) '(:turn :message))
         (setf next (desktop-projection--end-stream next)))
       (when (eq (getf fields :kind) :message)
         (setf (getf next :failed-submission-id)
               (and (eq (getf fields :outcome) :failed)
                    (getf (getf fields :submission) :id))))
       (if (getf fields :idle-p)
           (progn
             (setf (getf next :status) :idle)
             (setf (getf next :avatar) :idle))
           (setf (getf next :avatar) :thinking))))
    (when (member kind '(:record :text))
      (setf (getf next :entries)
            (desktop-projection--bound-entries (getf next :entries))))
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
            (getf state :avatar)           :disconnected)
      (setf (desktop-projection-contents projection)
            (desktop-projection--end-stream state))))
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
