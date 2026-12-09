(in-package #:autolith)

;;;; -- Client Transcript History --

(-> application-client-history-builtin-p (application) boolean)
(defun application-client-history-builtin-p (application)
  "Return whether the effective HISTORY operation is the built-in transcript pager."
  (let ((operation (application-operation-find application 'history)))
    (and (typep operation 'application-command-operation)
         (let ((command (application-operation-backend operation)))
           (and (eq (application-command-definition-name command)
                    'application--builtin-history-command)
                (eq (application-command-handler command)
                    (symbol-function 'application--builtin-history-command)))))))

(defparameter *application-client-history-character-limit* (* 1024 1024)
  "Maximum serialized transcript content in one durable client history page.")

(-> application-client-history--frame-size (list) (option integer))
(defun application-client-history--frame-size (event)
  "Count a portable frame, or return NIL if it exceeds packet bounds."
  (handler-case
        (length (image-daemon:daemon-packet-string event))
    (image-daemon:daemon-error (condition)
      (unless (eq (image-daemon:daemon-error-operation condition) ':write-packet)
        (error condition))
      nil)
    (portable-value-error (condition)
      (unless (eq (portable-value-error-reason condition) ':nodes)
        (error condition))
      nil)))

(-> application-client-history-page
    (application integer &key (:character-limit (integer 0))) (values list list))
(defun application-client-history-page
    (application before-sequence &key (character-limit *application-client-history-character-limit*))
  "Return a bounded chronological page of durable and retained local output.

  Call under the presentation and conversation append locks. A local publication
  belongs to the page containing its preceding durable boundary. Equal boundaries
  retain publication order; timestamps never determine transcript placement."
  (let* ((conversation (application-conversation application))
         (ui           (application-presentation application))
         (local        (application-client-history--transient-events ui (conversation-identifier conversation)))
         (limit        (application--history-page-size)))
    (multiple-value-bind (records candidate-count outcomes sources)
        (application--history-page-records application before-sequence limit)
      (let* ((presentations
               (application--associate-tool-outcomes
                (loop for record in records
                      for presentation = (application--record-presentation
                                          application record :outcomes outcomes
                                          :source-cache                (gethash record sources))
                      when presentation collect presentation)))
             (wires    (getf (channel-presentation--records-fields ui presentations) :presentations))
             (selected nil)
             (floor    before-sequence)
             (upper    before-sequence)
             (more-p   (> candidate-count limit)))
        (dolist (record (reverse records))
          (let* ((sequence (application--record-sequence record))
                 (wire     (find sequence wires :key (lambda (wire) (third (first wire)))))
                 (events   (application-client-history--merge
                            (when wire (list (list :ui :operation ':records :presentations (list wire))))
                            local :floor  (if (and (eq record (first records))
                                                   (<= candidate-count limit))
                                              0 sequence)
                                  :before upper))
                 (sizes    (mapcar #'application-client-history--frame-size events))
                 (size     (when (every #'identity sizes) (reduce #'+ sizes :initial-value 0))))
            (unless (and size (<= size character-limit))
              (when selected
                (setf more-p t)
                (return))
              ;; A single boundary must make progress even when its original
              ;; output exceeds the page budget. Keep the newest local suffix
              ;; that fits beside the bounded durable lifecycle notice.
              (when wire
                (presentation--validate-transport-shape wire)
                (setf wire (presentation--overflow-record wire)))
              (setf events nil)
              (when wire
                (push (list :ui :operation ':records :presentations (list wire)) events))
              (let ((remaining (- character-limit
                                  (reduce #'+ events :key #'application-client-history--frame-size
                                          :initial-value  0)))
                    (kept      nil))
                (dolist (item (reverse (application-client-history--merge nil local :floor sequence :before upper)))
                  (let ((weight (application-client-history--frame-size item)))
                    (unless (and weight (<= weight remaining))
                      (return))
                    (decf remaining weight)
                    (push item kept)))
                (setf events (append events kept)
                      size (- character-limit remaining))))
            (unless (<= size character-limit)
              (setf more-p t)
              (return))
            (decf character-limit size)
            (setf selected (append events selected)
                  floor sequence
                  upper sequence)))
        (unless records
          (let ((kept nil))
            (dolist (event (reverse (application-client-history--merge nil local :floor 0 :before before-sequence)))
              (let ((size (application-client-history--frame-size event)))
                (unless (and size (<= size character-limit))
                  (return))
                (decf character-limit size)
                (push event kept)))
            (setf selected kept)))
        (values selected
                (list :conversation (conversation-identifier conversation)
                      :before-sequence floor :more-p more-p))))))

(-> application-client-history--durable-identifier-p (t string) boolean)
(defun application-client-history--durable-identifier-p (identifier conversation)
  "Return whether IDENTIFIER names one durable record of CONVERSATION."
  (and (consp identifier) (eq (first identifier) ':conversation)
       (equal (second identifier) conversation)
       (typep (third identifier) '(integer 1))
       (null (rest (rest (rest identifier))))))

(-> application-client-history--transient-events (channel-presentation string) list)
(defun application-client-history--transient-events (presentation conversation)
  "Return (BOUNDARY EVENT) pairs for retained local output in publication order."
  (loop for cell in (deque->list (channel-presentation-transcript-log presentation))
        for event = (first cell)
        for fields = (rest event)
        for operation = (getf fields :operation)
        for boundary = (sixth cell)
        unless (or (fifth cell)
                   (and boundary (not (equal (first boundary) conversation)))
                   (and (member operation '(:append :mark))
                        (application-client-history--durable-identifier-p
                         (getf fields :identifier) conversation)))
          append
          (when-let ((local (if (eq operation ':records)
                                (when-let ((records
                                             (remove-if
                                              (lambda (record)
                                                (application-client-history--durable-identifier-p
                                                 (first record) conversation))
                                              (getf fields :presentations))))
                                  (list :ui :operation ':records :presentations records))
                                event)))
            (list (list (or (second boundary) 0) local)))))

(-> application-client-history--merge (list list &key (:floor integer) (:before integer)) list)
(defun application-client-history--merge (events local &key floor before)
  "Interleave retained LOCAL output with durable EVENTS within [FLOOR, BEFORE)."
  (let ((pending (remove-if-not
                  (lambda (item)
                    (and (or (<= floor (first item))
                             (and (= floor 1) (zerop (first item))))
                         (< (first item) before)))
                  local))
        (merged  nil))
    (dolist (event events)
      (dolist (record (getf (rest event) :presentations))
        (let ((sequence (third (first record))))
          (loop while (and pending (< (first (first pending)) sequence))
                do (push (second (pop pending)) merged))
          (push (list :ui :operation ':records :presentations (list record)) merged))))
    (dolist (item pending)
      (push (second item) merged))
    (nreverse merged)))

(-> application-client-history--cut (application) (integer 1))
(defun application-client-history--cut (application)
  "Return the exclusive replay boundary, leaving unread records to an active stream."
  (1+ (if (application-stream-finish-function application)
          (application-rendered-sequence application)
          (application-clients--record-sequence application))))

(-> application-client-history-replay (application channel-presentation &key (:character-limit (integer 0))) list)
(defun application-client-history-replay (application presentation &key (character-limit *application-client-history-character-limit*))
  "Seed a fresh presenting client from durable history, retained local output and current state."
  (if (and (slot-boundp application 'conversation) (application-conversation application))
      (let* ((state         (rest (channel-presentation-replay presentation :transcript nil)))
             (active-stream (fullscreen-terminal-ui-markdown-stream presentation))
             (active-id     (when active-stream
                              (channel-presentation--stream-wire-identifier presentation active-stream)))
             (local         (application-client-history--transient-events
                             presentation (conversation-identifier (application-conversation application))))
             (seed          (and active-id
                                 (find-if (lambda (item)
                                            (let ((event (second item)))
                                              (and (eq (getf (rest event) :operation) ':markdown)
                                                   (equal (getf (rest event) :identifier) active-id)))) local)))
             (available     (- character-limit 1024)))
        ;; State and the active Markdown base must fit before selecting history.
        (dolist (event (if seed (cons (second seed) state) state))
          (let ((size (application-client-history--frame-size event)))
            (unless (and size (<= size available))
              (error 'world-terminal-error :operation ':client
                                      :message        "The channel's current presentation exceeds the attachment budget."))
            (decf available size)))
        (multiple-value-bind (events fields)
            (application-client-history-page application (application-client-history--cut application)
                                             :character-limit (min available *application-client-history-character-limit*))
          (append (list (list :ui :operation ':reset)) events
                  (when (and seed (not (member (second seed) events :test #'equal)))
                    (list (second seed)))
                  (list (list* :ui :operation ':transcript-history fields)) state)))
      (channel-presentation-replay presentation)))


;;;; -- Structured Conversation History --

;;; A structured client reads semantic records, never the terminal's rendered
;;; :ui packets. The page keeps the native frame's scalar budget with room for
;;; its keys.

(defparameter *application-client-conversation-history-limit* 200
  "Maximum semantic records in one structured client history page.")

(defparameter *application-client-conversation-history-character-limit* 196608
  "Maximum semantic text in one structured client history page.")

(defparameter *application-client-conversation-history-title-limit* 200
  "Maximum characters in one semantic entry title.")

(defparameter *application-client-conversation-history-summary-limit* 500
  "Maximum characters in one semantic entry summary.")

(defparameter *application-client-conversation-history-detail-limit* 4000
  "Maximum characters in one semantic entry detail.")

(defparameter *application-client-conversation-history-token-limit* 64
  "Maximum characters in an identifier, tool name or argument key shown to a client.")

(defparameter *application-client-conversation-history-argument-limit* 20
  "Maximum argument keys named in one tool entry.")

(-> application-client-conversation-history--entry-size (list) (integer 0))
(defun application-client-conversation-history--entry-size (entry)
  "Count the semantic text characters of ENTRY."
  (loop for name in '(:text :title :summary :detail)
        for value = (getf entry name)
        when (stringp value)
          sum (length value)))

(-> application-client-conversation-history--image-metadata (list) list)
(defun application-client-conversation-history--image-metadata (descriptors)
  "Return display-safe labels for DESCRIPTORS without their private details."
  (loop for descriptor in descriptors
        when (listp descriptor)
          collect (list :label "Image attachment")))

(-> application-client-conversation-history--token-p (t) boolean)
(defun application-client-conversation-history--token-p (value)
  "Return whether VALUE is a short plain identifier, never free-form text."
  (and (stringp value)
       (<= 1 (length value) *application-client-conversation-history-token-limit*)
       (every (lambda (character)
                (or (alphanumericp character) (find character "-_.:")))
              value)))

(-> application-client-conversation-history--entry
    (list keyword string &key (:title (option string)) (:summary (option string))
                              (:detail (option string)))
    list)
(defun application-client-conversation-history--entry
    (record kind identifier &key title summary detail)
  "Return a bounded activity entry for RECORD."
  (append (list :sequence (application--record-sequence record)
                :kind     kind
                :id       identifier)
          (when title
            (list :title (bounded-string
                          title :limit *application-client-conversation-history-title-limit*)))
          (when summary
            (list :summary (bounded-string
                            summary :limit *application-client-conversation-history-summary-limit*)))
          (when detail
            (list :detail (bounded-string
                           detail :limit *application-client-conversation-history-detail-limit*)))))

(-> application-client-conversation-history--record-identifier (list) string)
(defun application-client-conversation-history--record-identifier (record)
  "Return the identifier of an entry no other record correlates with."
  (format nil "record:~D" (application--record-sequence record)))

(-> application-client-conversation-history--call-identifier (list t) string)
(defun application-client-conversation-history--call-identifier (record call-id)
  "Return the stable tool identifier for CALL-ID, or the record identifier."
  (if (application-client-conversation-history--token-p call-id)
      (format nil "tool:~A" call-id)
      (application-client-conversation-history--record-identifier record)))

(-> application-client-conversation-history--activity-kind (string) keyword)
(defun application-client-conversation-history--activity-kind (operation)
  "Return :PLAN for plan operations and :TOOL for every other operation."
  (if (uiop:string-prefix-p "plan." operation) :plan :tool))

(-> application-client-conversation-history--argument-keys (t) list)
(defun application-client-conversation-history--argument-keys (arguments)
  "Return the sorted plain key names of the JSON object encoded in ARGUMENTS."
  (let ((object (handler-case (json-decode (if (stringp arguments) arguments "{}"))
                  ((or json-error type-error) ()
                    nil)))
        (keys nil))
    (when (json-object-p object)
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (when (application-client-conversation-history--token-p key)
                   (push key keys)))
               object))
    (let ((sorted (sort keys #'string<)))
      (subseq sorted 0 (min (length sorted)
                            *application-client-conversation-history-argument-limit*)))))

(-> application-client-conversation-history--provider-call (list) (option list))
(defun application-client-conversation-history--provider-call (record)
  "Project the function call in provider-item RECORD without its argument values."
  (let ((item (handler-case (json-decode (or (getf (rest record) :wire-json) ""))
                (error ()
                  nil))))
    (when (and (json-object-p item)
               (equal (json-get item "type") "function_call"))
      (let ((operation (function-call-canonical-name item))
            (keys      (application-client-conversation-history--argument-keys
                        (json-get item "arguments"))))
        (when (application-client-conversation-history--token-p operation)
          (application-client-conversation-history--entry
           record
           (application-client-conversation-history--activity-kind operation)
           (application-client-conversation-history--call-identifier
            record (json-get item "call_id"))
           :title   operation
           :summary "requested"
           :detail  (when keys
                      (format nil "Arguments: ~{~A~^, ~}" keys))))))))

(-> application-client-conversation-history--tool-result (list) (option list))
(defun application-client-conversation-history--tool-result (record)
  "Project tool-result RECORD as a lifecycle label without its output."
  (let ((properties (rest record)))
    (when (application-client-conversation-history--token-p (getf properties :tool))
      (application-client-conversation-history--entry
       record
       (application-client-conversation-history--activity-kind (getf properties :tool))
       (application-client-conversation-history--call-identifier
        record (getf properties :call-id))
       :title   (getf properties :tool)
       :summary (if (eq (getf properties :status) ':error) "failed" "completed")))))

(-> application-client-conversation-history--job (list) list)
(defun application-client-conversation-history--job (record)
  "Project the job completion carried by user-message RECORD."
  (let* ((completion (getf (rest record) :job-completion))
         (job-id     (getf completion :job-id)))
    (application-client-conversation-history--entry
     record :job
     (if (application-client-conversation-history--token-p job-id)
         (format nil "job:~A" job-id)
         (application-client-conversation-history--record-identifier record))
     :title (format nil "Job ~A"
                    (case (getf completion :outcome)
                      (:cancellation-pending "cancellation pending")
                      (:success "completed")
                      (:failure "failed")
                      (:cancelled "cancelled")
                      (otherwise "result received"))))))

(-> application-client-conversation-history--memory (list) (option list))
(defun application-client-conversation-history--memory (record)
  "Project the recall counters and short identifiers of provider metadata RECORD.

A request that only called memory tools recalled nothing, so it projects no
entry; its calls already appear as tool entries."
  (let* ((knowledge (getf (getf (rest record) :metadata) :knowledge))
         (facts     (and (consp knowledge) (or (getf knowledge :facts) 0)))
         (changes   (and (consp knowledge) (or (getf knowledge :changes) 0))))
    (when (or (typep facts '(integer 1)) (typep changes '(integer 1)))
      (let ((ids (remove-if-not #'application-client-conversation-history--token-p
                                (getf knowledge :ids))))
        (application-client-conversation-history--entry
         record :memory (application-client-conversation-history--record-identifier record)
         :title   "Memory recalled"
         :summary (format nil "~D fact~:P, ~D change~:P" facts changes)
         :detail  (when ids
                    (format nil "Memory IDs: ~{~A~^, ~}" ids)))))))

(-> application-client-conversation-history--record (list) (option list))
(defun application-client-conversation-history--record (record)
  "Project durable RECORD as a display-safe semantic client value, or NIL.

History and live records share this adapter. Raw tool arguments and results,
provider payloads and state records never leave the server."
  (let ((properties (rest record)))
    (case (first record)
      (:message
       (if (getf properties :job-completion)
           (application-client-conversation-history--job record)
           (let ((images (application-client-conversation-history--image-metadata
                          (getf properties :images))))
             (append (list :sequence (application--record-sequence record)
                           :kind     :message
                           :id       (application-client-conversation-history--record-identifier
                                      record)
                           :role     (getf properties :role)
                           :text     (conversation-record-search-text record))
                     (when images
                       (list :images images))))))
      (:provider-item
       (let ((text (conversation--record-preview record)))
         (if (non-empty-string-p text)
             (list :sequence (application--record-sequence record)
                   :kind     :message
                   :id       (application-client-conversation-history--record-identifier record)
                   :role     :assistant
                   :text     text)
             (application-client-conversation-history--provider-call record))))
      (:tool-result
       (application-client-conversation-history--tool-result record))
      (:provider
       (application-client-conversation-history--memory record))
      (otherwise
       nil))))

(-> application-client-conversation-history
    (application &key (:conversation (option string))
                 (:before-sequence (option integer))
                 (:limit (option integer)))
    list)
(defun application-client-conversation-history
    (application &key conversation before-sequence (limit 200))
  "Return one bounded page of the channel's semantic durable history.

  Records arrive oldest first and CURSOR names the oldest one. A request before
  the cursor continues without overlap. No terminal :ui packet is produced."
  (let ((current (and (slot-boundp application 'conversation)
                      (application-conversation application))))
    (unless current
      (error 'application-client-unavailable :reason "The channel has no conversation."))
    (unless (and (or (null conversation)
                     (equal conversation (conversation-identifier current)))
                 (or (null before-sequence) (typep before-sequence '(integer 1)))
                 (typep limit '(integer 1)))
      (error 'application-client-unavailable
             :reason "The conversation history page bounds are invalid."))
    (let ((count (min limit *application-client-conversation-history-limit*)))
      (with-recursive-lock-held ((application-render-lock application))
        (with-recursive-lock-held ((conversation-append-lock current))
          (let ((floor     (or before-sequence
                               (application-client-history--cut application)))
                (selected  nil)
                (remaining *application-client-conversation-history-character-limit*)
                (cursor    nil)
                (more-p    nil))
            (loop
             (multiple-value-bind (records candidate-count)
                 (application--history-page-records
                  application floor count
                  :visible-p (lambda (application record)
                               (declare (ignore application))
                               (not (null (application-client-conversation-history--record
                                           record)))))
               (let ((budget-stop-p nil))
                 (dolist (record (reverse records))
                   (when-let ((semantic
                                (application-client-conversation-history--record
                                 record)))
                     (let ((size (application-client-conversation-history--entry-size
                                  semantic)))
                       (when (> size remaining)
                         (if selected
                             (setf budget-stop-p t)
                             (let* ((text    (getf semantic :text))
                                    (limit   (max 0 (- remaining (- size (length text)))))
                                    (bounded (bounded-string text :limit limit)))
                               (setf (getf semantic :text) bounded
                                     size (application-client-conversation-history--entry-size
                                           semantic)))))
                       (unless budget-stop-p
                         (decf remaining size)
                         (setf cursor (getf semantic :sequence))
                         (push semantic selected)))))
                 ;; A page without a displayable row must continue below its
                 ;; oldest raw record, because the desktop reads one page.
                 (cond
                   (selected
                    (setf more-p (or (> candidate-count count) budget-stop-p))
                    (return))
                   ((and records (> candidate-count count))
                    (setf floor (application--record-sequence (first records))))
                   (t
                    (return))))))
            (list :conversation (conversation-identifier current)
                  :entries      selected
                  :cursor       cursor
                  :more-p       more-p)))))))

(-> application-client-history-load (application &key (:conversation string) (:before-sequence integer)) list)
(defun application-client-history-load (application &key conversation before-sequence)
  "Return one bounded durable page in a correlated reply, outside the view's event queue.

An operation overridden since attachment is declined without executing the pager."
  (if (not (application-client-history-builtin-p application))
      (list :history-page-p t :builtin-p nil)
      (let ((presentation (application-presentation application)))
        (with-recursive-lock-held ((application-render-lock application))
          (let ((current (application-conversation application)))
            (unless (and presentation current
                         (equal conversation (conversation-identifier current))
                         (typep before-sequence '(integer 1)))
              (error 'world-terminal-error :operation ':transcript-history
                                       :message       "The transcript history cursor does not name this channel's conversation."))
            (with-terminal-ui-locked (presentation)
              (with-recursive-lock-held ((conversation-append-lock current))
                (let ((before (min before-sequence (application-client-history--cut application))))
                  (multiple-value-bind (events fields)
                      (application-client-history-page
                       application before :character-limit
                       (max 0 (min *application-client-history-character-limit*
                                   (- image-daemon:*daemon-packet-character-limit* 1024)
                                   (- (floor image-daemon:*attachment-queue-character-limit* 2) 1024))))
                    (when (and (getf fields :more-p) (= (getf fields :before-sequence) before))
                      (error 'world-terminal-error :operation ':transcript-history
                                               :message       "The attachment budget is too small for the next transcript record."))
                    (list* :history-page-p t :builtin-p t :events events fields))))))))))
