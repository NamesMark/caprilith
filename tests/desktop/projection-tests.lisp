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
      (test-assert (equal (getf after-first :messages) (list projected))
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
      (test-assert (null (getf state :messages))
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
    (desktop-projection-reset projection (list :sequence 10 :messages nil))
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
           (messages (getf state :messages))
           (labels   (mapcar #'desktop-conversation-view--message-label messages)))
      (test-assert (eql 3 (length messages))
                   "only user and assistant messages enter chat history")
      (desktop-projection-reset
       projection
       (list :sequence 0
             :messages (list (list :sequence 6 :kind :tool :id "tool:call-1" :title "shell.run")
                             (first messages))))
      (test-assert (equal (list (first messages))
                          (getf (desktop-projection-state projection) :messages))
                   "a snapshot's activity entries stay out of the message list")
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
      (test-assert (eql 1 (length (getf state :messages)))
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
