(in-package #:autolith)

;;;; -- Desktop Connection Tests --

(-> desktop-connection-tests--connection
    (t &key (:sequence integer) (:record-sequence integer) (:state list))
    world-terminal-client-connection)
(defun desktop-connection-tests--connection
    (entry &key (sequence 0) (record-sequence 0)
                (state '(:world-terminal-status :state :idle
                         :conversation-id "conversation"
                         :conversation-title "Conversation")))
  "Return an installed-looking connection whose greeting names SEQUENCE and STATE."
  (make-instance 'world-terminal-client-connection
                 :entry    entry
                 :socket   nil
                 :stream   (make-string-output-stream)
                 :attached (list :attached        :client-id "desktop-test"
                                 :session-id      "desktop-test"
                                 :state           state
                                 :sequence        sequence
                                 :record-sequence record-sequence)))

(-> desktop-connection-tests--records () list)
(defun desktop-connection-tests--records ()
  "Return the durable history records a fresh snapshot carries."
  '((:sequence 1 :kind :message :id "record:1" :role :user :text "snapshot")))

(-> desktop-connection-tests--approval () list)
(defun desktop-connection-tests--approval ()
  "Return the pending approval a fresh snapshot carries."
  (list :id "approval-1" :kind :command :title "Approve"
        :entry "make test" :options '("allow" "deny")))

(-> desktop-connection-tests--snapshot-replies (list &key (:on-models (option function))) function)
(defun desktop-connection-tests--snapshot-replies (state &key on-models)
  "Return a request implementation for the renamed native snapshot calls."
  (declare (ignore state))
  (lambda (connection command &rest arguments)
    (declare (ignore connection arguments))
    (when (and on-models (eq command :models))
      (funcall on-models))
    (list :result
          (list :outcome :ok
                :value
                (case command
                  (:conversation-history
                   (list :conversation "conversation"
                         :entries      (desktop-connection-tests--records)
                         :cursor       1
                         :more-p       nil))
                  (:approval-snapshot
                   (desktop-connection-tests--approval))
                  (:client-state
                   (list :title "Conversation"))
                  (:conversations
                   (list :conversations '((:id "conversation"))))
                  (:jobs
                   '(:jobs ((:id "job-1"))))
                  (:settings
                   '(:items ((:name "setting"))))
                  (:models
                   '(:items ((:id "model"))))
                  (:plan
                   '(:objective "Ship" :steps ((:id "step-1" :text "one" :status :doing))))
                  (otherwise
                   nil))))))

(-> test-desktop-subscription-reconnects () null)
(defun test-desktop-subscription-reconnects ()
  "Unexpected EOF reconnects an opted-in desktop from its entry and processed cursor."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((state        '(:world-terminal-status :state :idle
                            :conversation-id "conversation"
                            :conversation-title "Conversation"))
            (previous     (desktop-connection-tests--connection record :sequence 10 :state state))
            (fresh        (desktop-connection-tests--connection record :sequence 20
                                                                 :record-sequence 7 :state state))
            (projection   (desktop-projection-create))
            (subscription (desktop-subscription-create
                           (application-configuration application) projection
                           :identifier (world-terminal--record-session-id
                                        (rest record))))
            (prepared     (sb-thread:make-semaphore))
            (connect-call nil))
       (setf (channel-subscription-connection subscription) previous
             (channel-subscription-event-sequence subscription) 10)
       (test-call-with-function-replacements
        (list
         (list 'world-terminal-client-connect
               (lambda (&rest arguments)
                 (setf connect-call (copy-list arguments))
                 fresh))
         (list 'world-terminal-client-call
               (desktop-connection-tests--snapshot-replies
                state :on-models (lambda () (sb-thread:signal-semaphore prepared)))))
        (lambda ()
          (channel-subscription-event subscription '(:closed))
          (test-assert (sb-thread:wait-on-semaphore prepared :timeout 3)
                       "the reconnect worker prepares its fresh snapshot")
          (let ((worker (channel-subscription-reconnect-thread subscription)))
            (when worker (join-thread worker)))))
       (test-assert (eq fresh (channel-subscription-connection subscription))
                    "the replacement connection is installed")
       (test-assert (eql 10 (getf (rest connect-call) :after-sequence))
                    "reconnect resumes from the last delivered cursor")
       (test-assert (eq record (first connect-call))
                    "reconnect reuses the existing channel entry")
       (test-assert (not (channel-subscription-closed-p subscription))
                    "a successful reconnection leaves the subscription open")
       (let ((state (desktop-projection-state projection)))
         (test-assert (eql 20 (getf state :sequence))
                      "the fresh snapshot cursor replaces the stale one")
         (test-assert (equal (desktop-connection-tests--records)
                             (getf state :entries))
                      "reconnect refreshes history")
         (test-assert (equal (desktop-connection-tests--approval)
                             (getf state :pending-approval))
                      "reconnect refreshes the approval snapshot"))
       (test-assert (equal '(:objective "Ship"
                             :steps ((:id "step-1" :text "one" :status :doing)))
                           (desktop-subscription-plan subscription))
                    "reconnect refreshes the plan snapshot")
       (desktop-subscription-close subscription))))
  nil)

(-> test-desktop-immutable-reconnect () null)
(defun test-desktop-immutable-reconnect ()
  "Test immutable mode suppresses both desktop capabilities on the next attachment only.

The current mutable attachment advertises evaluation, desktop mutation, and
screen capture. Enabling immutable mode leaves approvals and presentation state
independent; the reconnected attachment suppresses evaluation and desktop
mutation while still advertising screen capture. Server immutable mode still
removes mutable self tools."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (channel      (getf (rest (world-server-tests--open
                                       entry (world-tests--workspace root "desktop-immutable")))
                                :session-id))
            (host         (world-server--find-host server channel))
            (application  (world-host-application host))
            (subscription (desktop-subscription-create
                           configuration (desktop-projection-create)
                           :identifier     channel
                           :sleep-function (lambda (delay)
                                             (declare (ignore delay)))))
            (capture-service
              (desktop-capture-service-create
               configuration
               (desktop-portal-create :connection (desktop-portal-tests--fake))))
            (mutable      nil)
            (immutable    nil))
       (unwind-protect
            (progn
              (setf (desktop-subscription-capture-service subscription)
                    capture-service)
              (desktop-subscription-attach subscription)
              (setf mutable (find-if (lambda (client)
                                       (and (channel-client-evaluates-p client)
                                            (channel-client-desktop-mutation-p client)))
                                     (application-clients application)))
              (test-assert mutable
                           "the mutable desktop advertises evaluation and desktop mutation")
              (test-assert (channel-client-captures-p mutable)
                           "the mutable desktop advertises screen capture")
              (test-assert (and (channel-client-approves-p mutable)
                                (not (channel-client-presents-p mutable)))
                           "the mutable desktop approves without presenting")
              (test-assert (null (desktop-subscription-set-immutable subscription t))
                           "setting immutable mode answers nothing")
              (world-terminal-client-close (channel-subscription-connection subscription))
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (let ((clients (application-clients application)))
                    (and (= 1 (length clients))
                         (null (channel-subscription-reconnect-thread subscription))
                         (null (channel-client-evaluates-p (first clients)))
                         (null (channel-client-desktop-mutation-p (first clients)))
                         (channel-client-captures-p (first clients))
                         (not (eq mutable (first clients))))))
                10)
               "the reconnected desktop suppresses evaluation and mutation but advertises capture")
              (setf immutable (first (application-clients application)))
              (test-assert (channel-client-approves-p immutable)
                           "approvals remain independent of desktop mutation")
              (test-assert (channel-client-captures-p immutable)
                           "immutable mode still advertises screen capture")
              (test-assert (not (channel-client-presents-p immutable))
                           "immutable mode does not make the desktop present")
              (let ((registry (make-default-tool-registry :immutable-p t)))
                (dolist (name '("eval" "define" "set" "discard" "exercise" "commit"))
                  (test-assert (null (tool-registry-find registry "self" name))
                               (format nil "server immutable mode omits self.~A" name)))
                (test-assert (tool-registry-find registry "self" "status")
                             "server immutable mode retains mutation status")))
         (desktop-subscription-close subscription)
         (desktop-capture-service-close capture-service)))))
  nil)

(-> test-desktop-subscription-backoff () null)
(defun test-desktop-subscription-backoff ()
  "Reconnect waits 0.25 seconds doubling to 5 with bounded jitter over eight attempts."
  (client-protocol-tests--call
   (lambda (application record)
     (declare (ignore record))
     (let* ((projection   (desktop-projection-create))
            (delays       nil)
            (attempts     0)
            (previous     (desktop-connection-tests--connection nil))
            (subscription (desktop-subscription-create
                           (application-configuration application) projection
                           :identifier      "backoff"
                           :sleep-function  (lambda (delay) (push delay delays))
                           :random-function (lambda (limit) (* limit 0.5)))))
       (test-call-with-function-replacements
        (list
         (list 'world-terminal-client-connect
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (incf attempts)
                 (error 'world-terminal-error :message "The channel is unavailable."
                        :operation                     ':client))))
        (lambda ()
          (channel-subscription-reconnect-unexpected subscription previous 0)))
       (setf delays (nreverse delays))
       (test-assert (eql 8 attempts)
                    "reconnect stops after eight attempts")
       (test-assert (eql 8 (length delays))
                    "each attempt waits once")
       (test-assert (<= (* 0.25 0.8) (first delays) (* 0.25 1.2))
                    "the first wait starts at 0.25 seconds with at most twenty percent jitter")
       (test-assert (every (lambda (delay attempt)
                             (let ((base (min 5 (* 0.25 (expt 2 attempt)))))
                               (and (<= (* base 0.8) delay)
                                    (<= delay (* base 1.2)))))
                           delays (loop for index below 8 collect index))
                    "each wait doubles until it reaches the five second ceiling")
       (test-assert (channel-subscription-closed-p subscription)
                    "exhausted reconnect closes the subscription"))))
  nil)

(-> test-desktop-subscription-interrupted-submit () null)
(defun test-desktop-subscription-interrupted-submit ()
  "A lost submit reply stays interrupted, records the unknown submission, and is not resent."
  (client-protocol-tests--call
   (lambda (application record)
     (declare (ignore record))
     (let* ((projection    (desktop-projection-create))
            (subscription  (desktop-subscription-create
                            (application-configuration application) projection
                            :identifier "submit"))
            (calls         0)
            (submission-id "submission-interrupted"))
       (setf (channel-subscription-connection subscription)
             (desktop-connection-tests--connection nil))
       (test-call-with-function-replacements
        (list
         (list 'world-terminal-client-call
               (lambda (connection command &rest arguments)
                 (declare (ignore connection arguments))
                 (incf calls)
                 (error 'world-terminal-request-interrupted
                        :message "The request's execution outcome is unknown."
                        :operation ':client :identifier 1 :command command))))
        (lambda ()
          (let ((condition
                  (handler-case
                      (progn (desktop-subscription-submit
                              subscription "hello" :submission-id submission-id)
                             nil)
                    (world-terminal-request-interrupted (condition)
                      condition))))
            (test-assert (typep condition 'world-terminal-request-interrupted)
                         "the interrupted condition reaches the caller unchanged")
            (test-assert (eql 1 calls)
                         "the desktop never blindly resends a transmitted submission")
            (test-assert (member submission-id
                                 (getf (desktop-projection-state projection)
                                       :submission-ids)
                                 :test #'equal)
                         "the unknown submission stays recorded")))))))
  nil)

(-> test-desktop-subscription-call-preserves-reply () null)
(defun test-desktop-subscription-call-preserves-reply ()
  "A native operation reply reaches the desktop caller unchanged."
  (let* ((projection   (desktop-projection-create))
         (subscription (desktop-subscription-create nil projection :identifier "call"))
         (reply        (list :result (list :outcome :ok
                                           :value   '(:jobs ((:id "job-1")))))))
    (setf (channel-subscription-connection subscription)
          (desktop-connection-tests--connection nil))
    (test-call-with-function-replacements
     (list
      (list 'world-terminal-client-call
            (lambda (&rest arguments)
              (declare (ignore arguments))
              reply)))
     (lambda ()
       (test-assert (equal reply (desktop-subscription-call subscription :jobs))
                    "the adapter returns the native reply unchanged")))
    nil)
  nil)

(-> test-desktop-subscription-history-boundary () null)
(defun test-desktop-subscription-history-boundary ()
  "The fresh history page ends at the greeting boundary so a concurrent record drains once."
  (let* ((snapshot-record  '(:sequence 1 :kind :message :id "record:1" :role :user :text "snapshot"))
         (late-record      '(:message :seq 6 :role :assistant :content "late"))
         (projected-late   '(:sequence 6 :kind :message :id "record:6" :role :assistant :text "late"))
         (state            '(:world-terminal-status :state :idle
                             :conversation-id "conversation"
                             :conversation-title "Conversation"))
         (fresh            (desktop-connection-tests--connection
                            nil :sequence 10 :record-sequence 5 :state state))
         (projection       (desktop-projection-create))
         (subscription     (desktop-subscription-create
                            nil projection :identifier "boundary"))
         (snapshot-replies (desktop-connection-tests--snapshot-replies state)))
    (test-call-with-function-replacements
     (list
      (list 'channel-subscription--connect
            (lambda (&rest arguments)
              (declare (ignore arguments))
              fresh))
      (list 'world-terminal-client-call
            (lambda (connection command &rest arguments)
              (when (eq command :conversation-history)
                (test-assert (eql 6 (getf arguments :before-sequence))
                             "the history page ends at the greeting record sequence")
                (channel-subscription-event
                 subscription (list :record :record late-record :sequence 11)))
              (if (eq command :conversation-history)
                  (list :result
                        (list :outcome :ok
                              :value
                              (list :conversation "conversation"
                                    :entries
                                    (if (and (getf arguments :before-sequence)
                                             (<= 6 (getf arguments :before-sequence)))
                                        (list snapshot-record)
                                        (list snapshot-record late-record))
                                    :cursor       1
                                    :more-p       nil)))
                  (apply snapshot-replies connection command arguments)))))
     (lambda ()
       (desktop-subscription-attach subscription)))
    (let ((state (desktop-projection-state projection)))
      (test-assert (equal (list snapshot-record projected-late)
                          (getf state :entries))
                   "the snapshot precedes the concurrent record")
      (test-assert (eql 1 (count projected-late (getf state :entries)
                                   :test #'equal))
                   "the concurrent record appears exactly once")))
  nil)

(-> test-desktop-subscription-expired-cursor-fresh-snapshot () null)
(defun test-desktop-subscription-expired-cursor-fresh-snapshot ()
  "A refused cursor attaches fresh and resets snapshots before newer events drain."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((state         '(:world-terminal-status :state :idle
                             :conversation-id "conversation"
                             :conversation-title "Conversation"))
            (fresh         (desktop-connection-tests--connection record :sequence 20
                                                                 :record-sequence 7 :state state))
            (previous      (desktop-connection-tests--connection record :sequence 10 :state state))
            (projection    (desktop-projection-create))
            (subscription  (desktop-subscription-create
                            (application-configuration application) projection
                            :identifier (world-terminal--record-session-id
                                         (rest record))))
            (connect-calls nil))
       (setf (channel-subscription-connection subscription) previous
             (channel-subscription-event-sequence subscription) 10)
       (test-call-with-function-replacements
        (list
         (list 'world-terminal-client-connect
               (lambda (&rest arguments)
                 (push (copy-list arguments) connect-calls)
                 (if (getf (rest arguments) :after-sequence)
                     (error 'world-terminal-client-rejected
                            :message   "The channel event cursor has expired or is ahead of the channel."
                            :operation ':client)
                     fresh)))
         (list 'world-terminal-client-call
               (desktop-connection-tests--snapshot-replies
                state
                :on-models
                (lambda ()
                  (channel-subscription-event
                   subscription '(:text :delta "newer" :sequence 21))))))
        (lambda ()
          (channel-subscription-reconnect-unexpected subscription previous 10)))
       (setf connect-calls (nreverse connect-calls))
       (test-assert (eql 2 (length connect-calls))
                    "the refused cursor is replaced by one fresh attachment")
       (test-assert (eql 10 (getf (rest (first connect-calls)) :after-sequence))
                    "the first attempt resumes from the stale cursor")
       (test-assert (null (getf (rest (second connect-calls)) :after-sequence))
                    "the fresh attachment requests no replay cursor")
       (let ((state (desktop-projection-state projection)))
         (test-assert (eql 21 (getf state :sequence))
                      "the drained newer event advances the fresh cursor")
         (test-assert (equal (desktop-connection-tests--records)
                             (remove-if (lambda (entry) (getf entry :streaming-p))
                                        (getf state :entries)))
                      "history is reset from the fresh snapshot")
         (test-assert (equal (desktop-connection-tests--approval)
                             (getf state :pending-approval))
                      "approval is reset from the fresh snapshot")
         (test-assert (equal '(:jobs ((:id "job-1")))
                             (getf state :jobs))
                      "jobs are reset from the fresh snapshot")
         (test-assert (equal '(:items ((:name "setting")))
                             (getf state :settings))
                      "settings are reset from the fresh snapshot")
         (test-assert (equal '(:items ((:id "model")))
                             (getf state :models))
                      "models are reset from the fresh snapshot")
         (test-assert (equal '(:title "Conversation")
                             (getf state :client-state))
                      "client state is reset from the fresh snapshot")
         (test-assert (equal '(:conversations ((:id "conversation")))
                             (getf state :conversations))
                      "the conversation catalogue is reset from the fresh snapshot")
         (test-assert (equal '(:world-terminal-status :state :idle
                               :conversation-id "conversation"
                               :conversation-title "Conversation")
                             (getf state :channel-state))
                      "channel state is reset from the fresh snapshot")
         (test-assert (equal "newer" (getf state :streaming-text))
                      "a newer buffered event drains after the snapshot reset"))
       (desktop-subscription-close subscription))))
  nil)

(-> test-desktop-subscription-close-cancels-worker () null)
(defun test-desktop-subscription-close-cancels-worker ()
  "Explicit close wakes waiting requests and stops further reconnect attempts."
  (let* ((projection   (desktop-projection-create))
         (previous     (desktop-connection-tests--connection nil))
         (first-sleep  (sb-thread:make-semaphore))
         (second-sleep (sb-thread:make-semaphore))
         (release      (sb-thread:make-semaphore))
         (sleeps       0)
         (attempts     0)
         (subscription (desktop-subscription-create
                        nil projection :identifier "close"
                        :sleep-function
                        (lambda (delay)
                          (declare (ignore delay))
                          (incf sleeps)
                          (cond
                            ((= sleeps 1)
                             (sb-thread:signal-semaphore first-sleep))
                            ((= sleeps 2)
                             (sb-thread:signal-semaphore second-sleep)
                             (sb-thread:wait-on-semaphore release :timeout 3)))))))
    (setf (channel-subscription-connection subscription) previous)
    (test-call-with-function-replacements
     (list
      (list 'world-terminal-client-connect
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (incf attempts)
              (error 'world-terminal-error :message "The channel is unavailable."
                     :operation                     ':client))))
     (lambda ()
       (channel-subscription-event subscription '(:closed))
       (test-assert (sb-thread:wait-on-semaphore second-sleep :timeout 3)
                    "the reconnect worker waits before its next attempt")
       (let* ((outcome (list nil))
              (waiter
                (make-thread
                 (lambda ()
                   (handler-case (desktop-subscription-call subscription ':state)
                     (channel-subscription-unavailable (condition)
                       (setf (first outcome) condition))))
                 :name "Desktop subscription close waiter")))
         (let* ((closer
                  (make-thread
                   (lambda () (desktop-subscription-close subscription))
                   :name "Desktop subscription closer"))
                (attempts-at-close nil))
           (loop repeat 300
                 until (channel-subscription-closed-p subscription)
                 do (sleep 0.01))
           (setf attempts-at-close attempts)
           (sb-thread:signal-semaphore release)
           (join-thread closer)
           (join-thread waiter)
           (test-assert (typep (first outcome) 'channel-subscription-unavailable)
                        "close wakes a request waiting for the connection")
           (test-assert (eql attempts-at-close attempts)
                        "close prevents another reconnect attempt")
           (test-assert (channel-subscription-closed-p subscription)
                        "close leaves the subscription closed")
           (test-assert (eql 2 sleeps)
                        "the worker observes close after its current wait")))))
    nil)
  nil)

(-> test-desktop-subscription-switch () null)
(defun test-desktop-subscription-switch ()
  "Switch closes the original only after a replacement attaches to the requested channel."
  (client-protocol-tests--call
   (lambda (application record)
     (declare (ignore record))
     (let* ((configuration          (application-configuration application))
            (original-projection    (desktop-projection-create))
            (replacement-projection (desktop-projection-create))
            (original               (desktop-subscription-create
                                     configuration original-projection :identifier "old"))
            (fresh                  (desktop-connection-tests--connection nil :sequence    5
                                                                          :record-sequence 2))
            (state                  '(:world-terminal-status :state :idle
                                      :conversation-id "conversation"
                                      :conversation-title "Conversation")))
       (setf (channel-subscription-connection original)
             (desktop-connection-tests--connection nil))
       (desktop-projection-reset original-projection
                                 (list :sequence 1 :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "old"))))
       (desktop-projection-reset replacement-projection (list :sequence 1))
       (let ((original-before (desktop-projection-state original-projection)))
         (test-call-with-function-replacements
          (list
           (list 'channel-subscription--connect
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   fresh))
           (list 'world-terminal-client-call
                 (desktop-connection-tests--snapshot-replies state)))
          (lambda ()
            (let ((replacement (desktop-subscription-switch
                                original "new-channel" replacement-projection)))
              (test-assert (not (eq replacement original))
                           "switch returns the replacement subscription")
              (test-assert (equal "new-channel"
                                  (channel-subscription-identifier replacement))
                           "the replacement attaches to the requested channel")
              (test-assert (eq replacement-projection
                               (desktop-subscription-projection replacement))
                           "the replacement uses the supplied fresh projection")
              (test-assert (channel-subscription-closed-p original)
                           "the original closes after the replacement is ready")
              (test-assert (not (channel-subscription-closed-p replacement))
                           "the replacement stays attached")
              (test-assert (equal original-before
                                  (desktop-projection-state original-projection))
                           "the old projection keeps its own channel's state")
              (test-assert (equal (desktop-connection-tests--records)
                                  (getf (desktop-projection-state
                                         replacement-projection)
                                        :entries))
                           "the fresh projection receives only its own snapshot")
              (channel-subscription-present-event
               replacement (list :text :delta "replacement" :sequence 6))
              (test-assert (equal "replacement"
                                  (getf (desktop-projection-state
                                         replacement-projection)
                                        :streaming-text))
                           "replacement events enter the replacement projection")
              (test-assert (equal original-before
                                  (desktop-projection-state original-projection))
                           "replacement events never enter the original projection")
              (channel-subscription-close replacement)))))
       (let* ((failed-projection (desktop-projection-create))
              (failed-original   (desktop-subscription-create
                                  configuration failed-projection
                                  :identifier "old"))
              (failed-connection (desktop-connection-tests--connection nil)))
         (setf (channel-subscription-connection failed-original) failed-connection)
         (desktop-projection-reset failed-projection
                                   (list :sequence 1 :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "old"))))
         (let ((failed-before (desktop-projection-state failed-projection)))
           (test-call-with-function-replacements
            (list
             (list 'channel-subscription--connect
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error 'world-terminal-error
                            :message   "The channel is unavailable."
                            :operation ':client))))
            (lambda ()
              (let ((condition
                      (handler-case
                          (progn (desktop-subscription-switch
                                  failed-original "new-channel"
                                  (desktop-projection-create))
                                 nil)
                        (world-terminal-error (condition)
                          condition))))
                (test-assert condition
                             "a failed replacement attachment reports its error")
                (test-assert (not (channel-subscription-closed-p failed-original))
                             "a failed switch leaves the original connected")
                (test-assert (eq failed-connection
                                 (channel-subscription-connection failed-original))
                             "a failed switch leaves the original connection installed")
                (test-assert (equal failed-before
                                    (desktop-projection-state failed-projection))
                             "a failed switch leaves the original projection current")))))))))
  nil)

(-> test-desktop-subscription-submit-images () null)
(defun test-desktop-subscription-submit-images ()
  "The desktop adapter forwards image paths, provenance, steering and identifier unchanged."
  (let* ((projection   (desktop-projection-create))
         (subscription (desktop-subscription-create nil projection :identifier "images"))
         (images       (list "/tmp/one.png" "/tmp/two.png"))
         (captured     nil))
    (setf (channel-subscription-connection subscription)
          (desktop-connection-tests--connection nil))
    (test-call-with-function-replacements
     (list
      (list 'world-terminal-client-call
            (lambda (connection command &rest arguments)
              (declare (ignore connection))
              (setf captured (list* command arguments))
              (list :result (list :outcome ':ok :value nil)))))
     (lambda ()
       (let ((identifier (desktop-subscription-submit
                          subscription "hello" :image-pathnames images
                                             :source ':steering :steer-p t
                                             :submission-id     "submission-images")))
         (test-assert (equal "submission-images" identifier)
                      "the desktop returns the stable submission identifier")
         (test-assert (eq ':submit (first captured))
                      "the desktop sends the existing submit command")
         (test-assert (equal images (getf (rest captured) :images))
                      "the desktop forwards the image paths")
         (test-assert (not (eq images (getf (rest captured) :images)))
                      "the forwarded image paths are detached")
         (test-assert (equal "submission-images"
                             (getf (getf (rest captured) :submission) :id))
                      "the desktop forwards the stable submission identifier")
         (test-assert (eq ':steering
                          (getf (getf (rest captured) :submission) :source))
                      "the desktop forwards the submission source")
         (test-assert (eq t (getf (rest captured) :steer-p))
                      "the desktop forwards the steering flag"))))
    (setf captured nil)
    (test-call-with-function-replacements
     (list
      (list 'world-terminal-client-call
            (lambda (connection command &rest arguments)
              (declare (ignore connection))
              (setf captured (list* command arguments))
              (list :result (list :outcome ':ok :value nil)))))
     (lambda ()
       (desktop-subscription-submit subscription "plain" :submission-id "submission-plain")
       (test-assert (null (member ':images (rest captured)))
                    "omitted image paths add no key")
       (test-assert (equal (list ':submit
                                 ':text        "plain"
                                 ':steer-p     nil
                                 ':submission  (list
                                                :id     "submission-plain"
                                                :client (channel-subscription-client-identifier
                                                         subscription)
                                                :source ':prompt))
                           captured)
                    "an ordinary desktop submit keeps the exact old call shape")
       (test-assert (member "submission-plain"
                            (getf (desktop-projection-state projection)
                                  :submission-ids)
                            :test #'equal)
                    "the ordinary desktop submit still records its identifier"))))
  nil)

(-> test-desktop-subscription-reconnect-never-resubmits () null)
(defun test-desktop-subscription-reconnect-never-resubmits ()
  "A fresh-snapshot reconnect only reads snapshots, so a sent message is never sent again."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((state        '(:world-terminal-status :state :idle
                            :conversation-id "conversation"
                            :conversation-title "Conversation"))
            (previous     (desktop-connection-tests--connection record :sequence 10 :state state))
            (fresh        (desktop-connection-tests--connection record :sequence 20
                                                                 :record-sequence 7 :state state))
            (subscription (desktop-subscription-create
                           (application-configuration application) (desktop-projection-create)
                           :identifier     (world-terminal--record-session-id (rest record))
                           :sleep-function (lambda (delay) (declare (ignore delay)))))
            (replies      (desktop-connection-tests--snapshot-replies state))
            (commands     nil))
       (setf (channel-subscription-connection subscription) previous
             (channel-subscription-event-sequence subscription) 10)
       (test-call-with-function-replacements
        (list
         (list 'world-terminal-client-connect
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 fresh))
         (list 'world-terminal-client-call
               (lambda (connection command &rest arguments)
                 (push command commands)
                 (if (eq command :submit)
                     (list :ok t :busy-p t)
                     (apply replies connection command arguments)))))
        (lambda ()
          (desktop-subscription-submit subscription "queued once"
                                       :submission-id "submission-once")
          (channel-subscription-reconnect-unexpected subscription previous 10)))
       (let ((issued (reverse commands)))
         (test-assert (eql 1 (count :submit issued))
                      "the message is submitted exactly once across the reconnect")
         (test-assert (eq :submit (first issued))
                      "the only submission precedes the reconnect")
         (test-assert (and (rest issued)
                           (subsetp (rest issued)
                                    '(:conversation-history :approval-snapshot :client-state
                                      :conversations :jobs :settings :models :plan)))
                      "the reconnect reads fresh snapshots and sends no command"))
       (test-assert (eq fresh (channel-subscription-connection subscription))
                    "the fresh attachment is installed")
       (desktop-subscription-close subscription))))
  nil)
