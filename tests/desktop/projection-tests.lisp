(in-package #:autolith)

;;;; -- Desktop Projection Tests --

(-> test-desktop-projection-orders-records () null)
(defun test-desktop-projection-orders-records ()
  "Test that only the first newer record advances the projection."
  (let ((projection   (desktop-projection-create))
        (stale-record (list :message :seq 1 :role :user :content "stale"))
        (new-record   (list :message :seq 2 :role :assistant :content "new"))
        (projected    (list :sequence 2 :kind :message :id "record:2" :role :assistant
                           :text "new")))
    (desktop-projection-reset projection (list :sequence 10))
    (test-assert
     (desktop-projection-apply projection
                               (list :record :record new-record :sequence 11))
     "a newer record applies")
    (let ((after-first (desktop-projection-state projection)))
      (test-assert (eql (getf after-first :sequence) 11)
                   "the applied record advances the sequence cursor")
      (test-assert (equal (getf after-first :entries) (list projected))
                   "the applied record is the only ordered message")
      (test-assert
       (null (desktop-projection-apply projection
                                       (list :record :record new-record :sequence 11)))
       "a duplicate record is rejected")
      (test-assert
       (null (desktop-projection-apply projection
                                       (list :record :record stale-record :sequence 10)))
       "a stale record is rejected")
      (test-assert (equal (desktop-projection-state projection) after-first)
                   "duplicate and stale records preserve the projection")))
  nil)

(-> test-desktop-projection-streams-text () null)
(defun test-desktop-projection-streams-text ()
  "Test that text deltas accumulate into one active turn in order."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection (list :sequence 10))
    (test-assert
     (desktop-projection-apply projection (list :text :delta "Hello " :sequence 11))
     "the first text delta applies")
    (test-assert
     (desktop-projection-apply projection (list :text :delta "world" :sequence 12))
     "the second text delta applies")
    (let ((state (desktop-projection-state projection)))
      (test-assert (equal (getf state :streaming-text) "Hello world")
                   "text deltas append in order")
      (test-assert (null (remove-if (lambda (entry) (getf entry :streaming-p)) (getf state :entries)))
                   "text deltas create no separate messages")
      (test-assert (getf state :turn-active-p)
                   "text deltas keep the turn active")))
  nil)

(-> test-desktop-projection-approval-lifecycle () null)
(defun test-desktop-projection-approval-lifecycle ()
  "Test one pending approval, its matching settlement, and an unknown settlement."
  (let ((projection (desktop-projection-create))
        (approval   (list :id "approval-1" :kind :command :title "Run"
                          :entry "make test" :options '("allow" "deny"))))
    (desktop-projection-reset projection (list :sequence 10))
    (test-assert
     (desktop-projection-apply projection (append (list :approval) approval
                                                  (list :sequence 11)))
     "an approval applies")
    (let ((pending (getf (desktop-projection-state projection) :pending-approval)))
      (test-assert (equal (getf pending :id) "approval-1")
                   "the approval is pending")
      (test-assert (eql (getf (desktop-projection-state projection) :avatar) :waiting)
                   "a pending approval waits"))
    (test-assert
     (desktop-projection-apply projection
                               (list :approval-settled :id "approval-1"
                                     :value "allow" :sequence 12))
     "the matching settlement applies")
    (test-assert (null (getf (desktop-projection-state projection) :pending-approval))
                 "the matching settlement removes the approval")
    (test-assert
     (desktop-projection-apply projection
                               (append (list :approval :id "approval-2" :kind :command
                                             :title "Run" :entry "make test"
                                             :options '("allow" "deny"))
                                       (list :sequence 13)))
     "a second approval applies")
    (let ((before-unknown (desktop-projection-state projection)))
      (test-assert
       (null (desktop-projection-apply projection
                                       (list :approval-settled :id "approval-9"
                                             :value "deny" :sequence 14)))
       "an unknown settlement is rejected")
      (test-assert (equal (desktop-projection-state projection) before-unknown)
                   "an unknown settlement preserves the projection")))
  nil)

(-> test-desktop-projection-rejects-malformed-event () null)
(defun test-desktop-projection-rejects-malformed-event ()
  "Test that malformed and non-monotonic events preserve the projection."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection (list :sequence 10 :entries nil))
    (let ((before (desktop-projection-state projection)))
      (dolist (event (list "not an event"
                           '(:text :delta 42 :sequence 11)
                           '(:text :delta "late" :sequence 10)
                           '(:text :delta "old" :sequence 9)
                           '(:text :delta "missing sequence")))
        (test-assert (null (desktop-projection-apply projection event))
                     (format nil "the projection rejects ~S" event)))
      (test-assert (equal (desktop-projection-state projection) before)
                   "malformed and non-monotonic events preserve the projection")
      (test-assert
       (desktop-projection-apply projection (list :text :delta "valid" :sequence 11))
       "a valid event still applies after rejected events")))
  nil)

(-> test-desktop-projection-reset-retains-client-snapshot () null)
(defun test-desktop-projection-reset-retains-client-snapshot ()
  "Test that reset retains the client state and conversation catalogue privately."
  (let ((projection    (desktop-projection-create))
        (client-state  (list :title "Conversation" :model "model"))
        (conversations (list :conversations '((:id "conversation")))))
    (desktop-projection-reset projection
                              (list :sequence      10
                                    :client-state  client-state
                                    :conversations conversations))
    (let ((state (desktop-projection-state projection)))
      (test-assert (equal client-state (getf state :client-state))
                   "the client state is retained by reset")
      (test-assert (equal conversations (getf state :conversations))
                   "the conversation catalogue is retained by reset"))
    (setf (getf client-state :title) "Changed")
    (test-assert (equal '(:title "Conversation" :model "model")
                        (getf (desktop-projection-state projection) :client-state))
                 "the retained client state is a private copy"))
  nil)

(-> test-desktop-projection-projects-display-records () null)
(defun test-desktop-projection-projects-display-records ()
  "Raw durable records project to bounded chat entries without private payloads."
  (let* ((projection (desktop-projection-create))
         (descriptor '(:id "image-1" :artifact "image-1.png"
                       :source "/home/someone/.cache/caprilith/portal/screen.png"
                       :mime "image/png" :detail "high"
                       :width 640 :height 480))
         (user-message
           (list :message :seq 1 :time 100 :role :user
                 :content "Describe [Image #1]." :images (list descriptor)))
         (image-only
           (list :message :seq 2 :time 101 :role :user
                 :content "" :images (list descriptor)))
         (assistant
           (list :provider-item
                 :seq 3 :time 102
                 :wire-json
                 (json-encode
                  (json-object
                   "type" "message" "role" "assistant"
                   "content" (vector (json-object "type" "output_text"
                                                  "text" "The answer"))))))
         (tool-provider
           (list :provider-item
                 :seq 4 :time 103
                 :wire-json
                 (json-encode
                  (json-object "type" "function_call" "name" "shell"
                               "arguments" "{\"cmd\":\"ls\"}"))))
         (tool-result
           (list :tool-result :seq 5 :time 104 :call-id "call-1"
                 :tool "shell" :status :ok :details '(:command "ls")
                 :output "private tool output")))
    (desktop-projection-reset projection (list :sequence 0))
    (loop for record in (list user-message image-only assistant tool-provider tool-result)
          for sequence from 1
          do (test-assert
              (desktop-projection-apply
               projection (list :record :record record :sequence sequence))
              (format nil "the real ~S record applies" (first record))))
    (let* ((state    (desktop-projection-state projection))
           (entries  (getf state :entries))
           (messages (remove-if-not (lambda (entry) (eq :message (getf entry :kind)))
                                    entries))
           (labels   (mapcar #'desktop-conversation-view--message-label messages)))
      (test-assert (eql 3 (length messages))
                   "user and assistant messages enter chat history")
      (test-assert (eql 2 (count :tool entries :key (lambda (entry) (getf entry :kind))))
                   "tool activity stays in chronological order beside the messages")
      (test-assert
       (equal '(:sequence 1 :kind :message :id "record:1" :role :user
                :text "Describe [Image #1]."
                :images ((:label "Image attachment")))
              (first messages))
       "a user message carries display-only image metadata")
      (test-assert (equal "Image attachment" (second labels))
                   "an image-only message has a visible image label")
      (test-assert
       (equal '(:sequence 3 :kind :message :id "record:3" :role :assistant
                :text "The answer")
              (third messages))
       "an assistant provider message becomes chat text")
      (dolist (label labels)
        (test-assert
         (not (or (search "TOOL-RESULT" label)
                  (search "private tool output" label)
                  (search "call-1" label)
                  (search "screen.png" label)
                  (search "wire-json" label)
                  (search "function_call" label)))
         (format nil "history never prints raw record payloads: ~S" label)))))
  nil)

(-> desktop-projection-tests--tool-call (integer) list)
(defun desktop-projection-tests--tool-call (sequence)
  "Return the provider record that requests the tool call named call-1."
  (list :provider-item :seq sequence :time 100
        :wire-json (json-encode
                    (json-object "type" "function_call" "call_id" "call-1"
                                 "namespace" "shell" "name" "run"
                                 "arguments" "{\"command\":\"secret\"}"))))

(-> test-desktop-projection-semantic-entries () null)
(defun test-desktop-projection-semantic-entries ()
  "Live activity, streaming and memory reconcile into one chronological entry list."
  (let ((projection (desktop-projection-create))
        (result     (list :tool-result :seq 5 :time 101 :call-id "call-1"
                          :tool "shell.run" :status :ok :output "private")))
    (flet ((entries ()
             (getf (desktop-projection-state projection) :entries))
           (apply-record (record sequence)
             (desktop-projection-apply
              projection (list :record :record record :sequence sequence))))
      (desktop-projection-reset projection (list :sequence 0))
      (test-assert (apply-record (desktop-projection-tests--tool-call 4) 1)
                   "a live tool start applies")
      (test-assert (equal '("requested") (mapcar (lambda (entry) (getf entry :summary))
                                                 (entries)))
                   "a tool start is one requested entry")
      (desktop-projection-reset
       projection
       (list :sequence 1
             :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "go")
                        (:sequence 4 :kind :tool :id "tool:call-1" :title "shell.run"
                         :summary "requested"))))
      (test-assert (apply-record result 2) "a tool finish applies after a history reset")
      (test-assert (equal '("record:1" "tool:call-1") (mapcar (lambda (entry) (getf entry :id))
                                                              (entries)))
                   "the finish updates the tool entry without duplicating it")
      (test-assert (equal "completed" (getf (second (entries)) :summary))
                   "the finish replaces the tool summary")
      (test-assert (eql 4 (getf (second (entries)) :sequence))
                   "the tool entry keeps its place")
      (let ((before (entries)))
        (test-assert (apply-record (desktop-projection-tests--tool-call 4) 3)
                     "a replayed older record is still an ordered event")
        (test-assert (equal before (entries))
                     "an older entry sequence changes nothing"))
      (desktop-projection-reset
       projection
       (list :sequence 9 :entries '((:sequence 8 :kind :message :id "record:8"
                                     :role :user :text "fresh"))))
      (test-assert (equal '("record:8") (mapcar (lambda (entry) (getf entry :id)) (entries)))
                   "a reconnect snapshot atomically replaces every entry")
      (let ((answer (list :provider-item :seq 10 :time 102
                          :wire-json (json-encode
                                      (json-object
                                       "type" "message" "role" "assistant"
                                       "content" (vector (json-object "type" "output_text"
                                                                      "text" "Done")))))))
        (desktop-projection-apply projection (list :text :delta "Do" :sequence 10))
        (desktop-projection-apply projection (list :text :delta "ne" :sequence 11))
        (let* ((active (remove-if-not (lambda (entry) (getf entry :streaming-p))
                                      (entries)))
               (id     (getf (first active) :id)))
          (test-assert (and (eql 1 (length active)) (equal "Done" (getf (first active) :text)))
                       "streaming keeps one active assistant row")
          (test-assert (apply-record answer 12) "the finished answer applies")
          (let ((finished (find "record:10" (entries) :key (lambda (entry) (getf entry :id))
                                                      :test #'equal)))
            (test-assert (and (equal id (getf finished :view-id))
                              (not (getf finished :streaming-p)))
                         "the finished record reuses the streaming row identity")
            (test-assert (null (find id (entries) :key (lambda (entry) (getf entry :id))
                                                  :test #'equal))
                         "the streaming row is replaced, not duplicated"))))
      (let ((recall (list :provider :seq 13 :time 103
                          :metadata (list :knowledge
                                          (list :facts 2 :changes 1
                                                :ids (list "mem-a" "private memory body")
                                                :body "private memory body")))))
        (test-assert (apply-record recall 13) "a recall record applies")
        (let ((memory (find :memory (entries) :key (lambda (entry) (getf entry :kind)))))
          (test-assert (equal memory
                              (application-client-conversation-history--record recall))
                       "live memory matches the reconnect history entry")
          (test-assert (equal "2 facts, 1 change" (getf memory :summary))
                       "live memory carries the recall counts")
          (test-assert (null (search "private" (prin1-to-string memory)))
                       "live memory carries no body or unsafe identifier")))
      (let ((count (length (entries))))
        (apply-record (list :provider :seq 14 :time 104 :metadata (list :request-number 2)) 14)
        (test-assert (eql count (length (entries)))
                     "a provider record without recall adds no memory entry"))))
  nil)

(-> test-desktop-projection-ignores-stale-entry-update () null)
(defun test-desktop-projection-ignores-stale-entry-update ()
  "A late older update never overwrites a newer one and the entry keeps its place."
  (let ((projection (desktop-projection-create))
        (message    (list :message :seq 15 :time 100 :role :user :content "between"))
        (finished   (list :tool-result :seq 30 :time 101 :call-id "call-1"
                          :tool "shell.run" :status :ok))
        (stale      (list :tool-result :seq 20 :time 102 :call-id "call-1"
                          :tool "shell.run" :status :error)))
    (desktop-projection-reset projection (list :sequence 0))
    (loop for record in (list (desktop-projection-tests--tool-call 10) message finished stale)
          for sequence from 1
          do (desktop-projection-apply
              projection (list :record :record record :sequence sequence)))
    (let ((entries (getf (desktop-projection-state projection) :entries)))
      (test-assert (equal '("tool:call-1" "record:15") (mapcar (lambda (entry) (getf entry :id))
                                                               entries))
                   "the tool entry keeps one identifier and its chronological position")
      (test-assert (equal "completed" (getf (first entries) :summary))
                   "a stale update does not overwrite the newest content")))
  nil)

(-> test-desktop-projection-keeps-tool-detail () null)
(defun test-desktop-projection-keeps-tool-detail ()
  "A tool result updates the requested entry without losing its safe argument labels."
  (let ((projection (desktop-projection-create))
        (result     (list :tool-result :seq 11 :time 101 :call-id "call-1"
                          :tool "shell.run" :status :ok :output "private")))
    (desktop-projection-reset projection (list :sequence 0))
    (desktop-projection-apply
     projection (list :record :record (desktop-projection-tests--tool-call 10) :sequence 1))
    (desktop-projection-apply projection (list :record :record result :sequence 2))
    (let ((tool (first (getf (desktop-projection-state projection) :entries))))
      (test-assert (and (equal "completed" (getf tool :summary))
                        (equal "Arguments: command" (getf tool :detail)))
                   "a completed tool keeps the argument labels of its request")))
  nil)

(-> test-desktop-projection-bounds-live-entries () null)
(defun test-desktop-projection-bounds-live-entries ()
  "Live append keeps the history page bounds and never drops the active stream."
  (let ((projection (desktop-projection-create))
        (limit      *application-client-conversation-history-limit*)
        (sequence   0))
    (labels ((entries ()
               (getf (desktop-projection-state projection) :entries))

             (ids ()
               (mapcar (lambda (entry) (getf entry :id)) (entries)))

             (stream-row ()
               (find-if (lambda (entry) (getf entry :streaming-p)) (entries)))

             (apply-event (event)
               (desktop-projection-apply
                projection (append event (list :sequence (incf sequence)))))

             (send (record-sequence text)
               (apply-event (list :record :record
                                  (list :message :seq record-sequence :time 100
                                        :role :user :content text)))))
      (desktop-projection-reset projection (list :sequence 0))
      (loop for record-sequence from 1 to (+ limit 5)
            do (send record-sequence "row"))
      (test-assert (and (eql limit (length (entries)))
                        (equal "record:6" (first (ids))))
                   "live append keeps only the newest page of entries")
      (apply-event (list :text :delta "Live"))
      (let ((stream-id (getf (stream-row) :id)))
        (loop for record-sequence from 1000 below (+ 1000 limit)
              do (send record-sequence "queued"))
        (test-assert (and stream-id
                          (equal stream-id (getf (stream-row) :id))
                          (eql limit (length (entries))))
                     "the active streaming row outlives older entries at the bound")
        (apply-event (list :text :delta " reply"))
        (test-assert (and (equal stream-id (getf (stream-row) :id))
                          (equal "Live reply" (getf (stream-row) :text)))
                     "the bounded stream keeps its identity and text"))
      (desktop-projection-reset projection (list :sequence sequence))
      (let ((text (make-string
                   (floor *application-client-conversation-history-character-limit* 2)
                   :initial-element #\a)))
        (loop for record-sequence from 1 to 3
              do (send record-sequence text))
        (test-assert (equal '("record:2" "record:3") (ids))
                     "live append drops the oldest entries beyond the character budget"))
      (let* ((budget   *application-client-conversation-history-character-limit*)
             (oversize (make-string (+ budget 1000) :initial-element #\b)))
        (desktop-projection-reset projection (list :sequence sequence))
        (send 1 oversize)
        (test-assert (equal (list (list "record:1" (bounded-string oversize :limit budget)))
                            (mapcar (lambda (entry) (list (getf entry :id) (getf entry :text)))
                                    (entries)))
                     "an entry alone over the character budget is truncated like a page's newest entry")
        (send 2 "newer")
        (test-assert (equal '("record:2") (ids))
                     "a newer entry leaves no room for the truncated entry")
        (desktop-projection-reset projection (list :sequence sequence))
        (apply-event (list :text :delta oversize))
        (let ((stream-id (getf (stream-row) :id)))
          (apply-event (list :text :delta "tail"))
          (test-assert (and stream-id
                            (equal stream-id (getf (stream-row) :id))
                            (equal (bounded-string (concatenate 'string oversize "tail")
                                                   :limit budget)
                                   (getf (stream-row) :text)))
                       "an oversized stream keeps its identity within the character budget")))))
  nil)

(-> test-desktop-projection-keeps-stream-for-submission-finish () null)
(defun test-desktop-projection-keeps-stream-for-submission-finish ()
  "Only a finished turn clears a live streaming row."
  (let ((projection (desktop-projection-create)))
    (flet ((streaming-rows ()
             (remove-if-not (lambda (entry) (getf entry :streaming-p))
                            (getf (desktop-projection-state projection) :entries))))
      (desktop-projection-reset projection (list :sequence 0))
      (desktop-projection-apply projection (list :text :delta "Live" :sequence 1))
      (desktop-projection-apply
       projection (list :work-finished :kind :submission :idle-p nil :sequence 2))
      (test-assert (and (eql 1 (length (streaming-rows)))
                        (equal "Live" (getf (first (streaming-rows)) :text)))
                   "a finished submission keeps the live row")
      (test-assert (equal "Live" (getf (desktop-projection-state projection)
                                       :streaming-text))
                   "a finished submission keeps the streamed text")
      (desktop-projection-apply
       projection (list :work-finished :kind :turn :idle-p t :sequence 3))
      (test-assert (null (streaming-rows))
                   "the finished turn clears the live row")
      (test-assert (equal "" (getf (desktop-projection-state projection)
                                   :streaming-text))
                   "the finished turn clears the streamed text")))
  nil)

(-> test-desktop-projection-clears-completed-stream () null)
(defun test-desktop-projection-clears-completed-stream ()
  "A completed turn clears its streamed text without duplicating the answer."
  (let* ((projection (desktop-projection-create))
         (answer
           (list :provider-item
                 :seq 3 :time 103
                 :wire-json
                 (json-encode
                  (json-object
                   "type" "message" "role" "assistant"
                   "content" (vector (json-object "type" "output_text"
                                                  "text" "The answer")))))))
    (desktop-projection-reset projection (list :sequence 0))
    (test-assert
     (desktop-projection-apply projection (list :text :delta "The answer" :sequence 1))
     "text streams before the durable answer")
    (test-assert
     (desktop-projection-apply
      projection (list :record :record answer :sequence 2))
     "the durable assistant record arrives")
    (let ((state (desktop-projection-state projection)))
      (test-assert (equal "" (getf state :streaming-text))
                   "the durable assistant record clears the stream")
      (test-assert (null (getf state :turn-active-p))
                   "the durable assistant record completes the turn")
      (test-assert (eql 1 (length (getf state :entries)))
                   "the durable answer is the only history row"))
    (test-assert
     (desktop-projection-apply
      projection (list :work-finished :kind :turn :idle-p t :sequence 3))
     "work-finished applies after the record")
    (test-assert (equal "" (getf (desktop-projection-state projection) :streaming-text))
                 "work-finished leaves no streaming text"))
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection (list :sequence 0))
    (test-assert
     (desktop-projection-apply projection (list :text :delta "Stale" :sequence 1))
     "text streams before an early work-finished")
    (test-assert
     (desktop-projection-apply projection
                               (list :work-finished :kind :turn :idle-p t
                                     :sequence 2))
     "work-finished arrives before the durable record")
    (let ((state (desktop-projection-state projection)))
      (test-assert (equal "" (getf state :streaming-text))
                   "work-finished clears streaming even before the record")
      (test-assert (null (getf state :turn-active-p))
                   "work-finished completes the turn"))
    (test-assert
     (desktop-projection-apply
      projection
      (list :record   :record
            (list :message :seq 3 :time 103 :role :assistant
                  :content "Stale")
            :sequence 3))
     "the durable assistant record still applies after work-finished")
    (test-assert (equal "" (getf (desktop-projection-state projection) :streaming-text))
                 "a later durable record does not restore streamed text"))
  nil)

(-> test-desktop-projection-tracks-avatar () null)
(defun test-desktop-projection-tracks-avatar ()
  "Test the projection's five activity-driven avatar states."
  (let ((projection (desktop-projection-create))
        (sequence   10))
    (desktop-projection-reset projection (list :sequence sequence))
    (flet ((apply-event (event)
             "Apply EVENT at the next sequence and return the resulting avatar."
             (incf sequence)
             (test-assert (desktop-projection-apply
                           projection (append event (list :sequence sequence)))
                          (format nil "the projection applies ~S" event))
             (getf (desktop-projection-state projection) :avatar)))
      (test-assert (eql (apply-event '(:status :status :working)) :thinking)
                   "working maps to thinking")
      (test-assert (eql (apply-event '(:status :status :tool)) :acting)
                   "tool activity maps to acting")
      (test-assert (eql (apply-event (list :approval :id "approval-1" :kind :command
                                           :title "Run" :entry "make test"
                                           :options '("allow" "deny")))
                        :waiting)
                   "an approval maps to waiting")
      (test-assert (eql (apply-event '(:status :status :idle)) :idle)
                   "idle maps to idle")
      (desktop-projection-reset projection
                                (list :sequence         (incf sequence)
                                      :connection-state :disconnected))
      (test-assert (eql (getf (desktop-projection-state projection) :avatar)
                        :disconnected)
                   "a disconnected connection maps to disconnected")))
  nil)

(-> test-desktop-projection-snapshot-approval-return-avatar () null)
(defun test-desktop-projection-snapshot-approval-return-avatar ()
  "Settling an approval seen in a snapshot restores the avatar that snapshot knew."
  (let ((projection (desktop-projection-create)))
    (flet ((avatar ()
             (getf (desktop-projection-state projection) :avatar)))
      (desktop-projection-reset
       projection '(:sequence 1 :avatar :acting :pending-approval (:id "a1")))
      (test-assert (eq :waiting (avatar)) "a pending snapshot approval waits")
      (desktop-projection-apply projection '(:approval-settled :id "a1" :sequence 2))
      (test-assert (eq :acting (avatar)) "settlement restores the snapshot avatar")
      (desktop-projection-reset
       projection
       '(:sequence 3 :channel-state (:world-terminal-status :state :active)
         :pending-approval (:id "a2")))
      (desktop-projection-apply projection '(:approval-settled :id "a2" :sequence 4))
      (test-assert (eq :thinking (avatar))
                   "settlement restores the avatar the channel state implies")))
  nil)
