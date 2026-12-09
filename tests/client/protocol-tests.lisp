(in-package #:autolith)

;;;; -- Structured Client Protocol Tests --

(-> client-protocol-tests--event (list keyword &key (:test function)) (option list))
(defun client-protocol-tests--event (events kind &key (test (constantly t)))
  "Return the first of EVENTS of KIND that TEST accepts."
  (find-if (lambda (event)
             (and (eq (first event) kind) (funcall test event)))
           events))

(-> test-client-protocol-channel () null)
(defun test-client-protocol-channel ()
  "Test a structured client follows a hosted channel: state, commands, records, modes, approvals and leaving."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (lock        (make-lock "client protocol test"))
            (events      nil)
            (connection  nil))
        ;; Build the lazy syntax library before starting bounded transport waits.
        (application-lisp-code-spans "(list 34 47)")
       (labels ((seen ()
                  "Return the events seen so far, oldest first."
                  (with-lock-held (lock)
                    (reverse events)))

                (await (kind &optional (test (constantly t)))
                  "Wait for an event of KIND that TEST accepts and return it."
                  (let ((found nil))
                    (task-tests--wait-until
                     (lambda ()
                       (setf found (client-protocol-tests--event (seen) kind :test test)))
                     10)
                    found)))
         (setf connection
               (world-terminal-client-connect (world-terminal--find-record configuration channel)
                                          :name           "test"
                                          :event-function (lambda (event)
                                                            (with-lock-held (lock)
                                                              (push event events)))))
         (unwind-protect
              (let ((greeting (world-terminal-client-connection-attached connection)))
                (test-assert (and (non-empty-string-p (getf (rest greeting) :client-id))
                                  (equal (getf (rest greeting) :session-id) channel)
                                  (eq (first (getf (rest greeting) :state)) ':world-terminal-status))
                             "the greeting names the client, its channel and the channel's state")
                (test-assert (eq (first (getf (world-terminal-client-call connection ':state) :state))
                                 ':world-terminal-status)
                             "a state command answers with the channel's state")
                (let* ((reply  (world-terminal-client-call connection ':invoke "permissions" '(:full)))
                       (result (getf reply :result)))
                  (test-assert (and (eq (getf result :outcome) ':ok)
                                    (null (getf (getf result :value) :result)))
                               "native positional arguments and NIL success cross the channel")
                  (test-assert (not (world-terminal-message-p '(:invoke :id "bad" "permissions" (:full))))
                               "native frames reject a malformed fixed identifier prefix"))
                (flet ((submission ()
                         "Identify one prompt from this attached client."
                         (list :id (make-identifier) :client (getf (rest greeting) :client-id) :source ':prompt)))
                  (let ((submission (submission)))
                    (world-terminal-client-call connection ':submit :text "(list 34 47)" :submission submission)
                    (test-assert
                     (and (await ':present (lambda (event) (search "(34 47)" (prin1-to-string event))))
                          (await ':work-finished
                                 (lambda (event)
                                   (and (equal (getf (rest event) :submission) submission)
                                        (eq (getf (rest event) :kind) ':lisp)
                                        (eq (getf (rest event) :outcome) ':done)
                                        (getf (rest event) :idle-p)))))
                     "native Lisp publishes its result and correlated idle completion")))

                (world-terminal-client-call connection ':mode :value ':ask)
                (test-assert
                 (and (await ':state
                             (lambda (event)
                               (eq (getf (rest (getf (rest event) :state)) :permission-mode) ':ask)))
                      (eq (application-permission-mode application) ':ask))
                 "a mode command sets the channel's permission mode and publishes its state")
                (test-assert (handler-case (progn (world-terminal-client-call connection ':mode :value ':root) nil)
                               (world-terminal-error (condition)
                                 (search "permission mode" (autolith-error-message condition))))
                             "an unknown mode is refused with the modes there are")
                (conversation-append-user-message (application-conversation application) "words for the client")
                (test-assert (await ':record
                                    (lambda (event)
                                      (search "words for the client"
                                              (prin1-to-string (getf (rest event) :record)))))
                             "a record the channel appends reaches the client")
                (let* ((choice nil)
                       (asker  (make-thread
                                (lambda ()
                                  (setf choice
                                        (application-select-approval
                                         application
                                         :kind  ':command
                                         :title "run true"
                                         :entry "Run true"
                                         :items (list (list :name "once" :description "allow once")
                                                      (list :name "deny" :description "do not run")))))
                                :name "client protocol approval")))
                  (let ((approval (await ':approval)))
                    (test-assert (and approval
                                      (equal (mapcar (lambda (option) (getf option :value))
                                                     (getf (rest approval) :options))
                                             '("once" "deny")))
                                 "an approval reaches the client with its choices")
                    (test-assert (null (getf (world-terminal-client-call connection ':answer
                                                                     :approval (getf (rest approval) :id)
                                                                     :value    "always")
                                             :accepted-p))
                                 "a choice the approval does not offer is not taken")
                    (test-assert (getf (world-terminal-client-call connection ':answer
                                                               :approval (getf (rest approval) :id)
                                                               :value    "once")
                                       :accepted-p)
                                 "the client's answer is taken")
                    (join-thread asker)
                    (test-assert (and (equal choice "once")
                                      (await ':approval-settled
                                             (lambda (event)
                                               (equal (getf (rest event) :value) "once"))))
                                 "the approval returns the client's choice and everyone hears it settled"))))
           (world-terminal-client-close connection))
         (test-assert (task-tests--wait-until
                       (lambda () (not (application-clients-attached-p application)))
                       10)
                      "a client that disconnects leaves the channel")))))
  nil)

(-> test-client-conversation-history-display-safe () null)
(defun test-client-conversation-history-display-safe ()
  "Semantic history projects display-safe message rows with image labels."
  (let* ((descriptor '(:id "image-1" :artifact "image-1.png"
                       :source "/home/someone/.cache/caprilith/portal/screen.png"
                       :mime "image/png" :detail "high"
                       :width 640 :height 480))
         (message
           (list :message :seq 4 :time 100 :role :user
                 :content "look" :images (list descriptor)))
         (image-only
           (list :message :seq 5 :time 101 :role :user
                 :content "" :images (list descriptor)))
         (assistant
           (list :provider-item
                 :seq 6 :time 102
                 :wire-json
                 (json-encode
                  (json-object
                   "type" "message" "role" "assistant"
                   "content" (vector (json-object "type" "output_text"
                                                  "text" "The answer"))))))
         (projection (lambda (record)
                       (application-client-conversation-history--record record))))
    (test-assert
     (equal '(:sequence 4 :kind :message :id "record:4" :role :user
              :text "look" :images ((:label "Image attachment")))
            (funcall projection message))
     "a user message carries display-only image metadata")
    (let ((image-only-row (funcall projection image-only)))
      (test-assert (and (equal "" (getf image-only-row :text))
                        (equal '((:label "Image attachment"))
                               (getf image-only-row :images)))
                   "an image-only message keeps a label without its descriptor"))
    (let ((assistant-row (funcall projection assistant)))
      (test-assert (and (eq :message (getf assistant-row :kind))
                        (eq :assistant (getf assistant-row :role))
                        (equal "The answer" (getf assistant-row :text)))
                   "an assistant provider message becomes chat text"))
    (test-assert (null (funcall projection (list :tool-state :seq 9)))
                 "an unknown record has no semantic entry")
    (dolist (record (list message image-only assistant))
      (let ((row (funcall projection record)))
        (test-assert (not (or (search "screen.png" (princ-to-string row))
                              (search "image-1.png" (princ-to-string row))
                              (search "wire-json" (princ-to-string row))))
                     "projected history carries no private paths or payloads"))))
  nil)

(-> test-client-conversation-history-structured () null)
(defun test-client-conversation-history-structured ()
  "Test a non-presenting client pages ordered semantic history without terminal frames."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((conversation (application-conversation application))
            (identifier   (conversation-identifier conversation))
            (connection   (world-terminal-client-connect
                           entry
                           :name      "history snapshot"
                           :arguments '(:presents-p nil))))
       (labels ((append-message (text)
                  "Append TEXT durably and return its sequence."
                  (application--record-sequence
                   (nth-value 1 (conversation-append-user-message conversation text))))

                (page (limit &optional before)
                  "Read one semantic history page through the native method."
                  (let* ((reply
                           (if before
                               (world-terminal-client-call
                                connection ':conversation-history
                                :conversation    identifier
                                :before-sequence before
                                :limit           limit)
                               (world-terminal-client-call
                                connection ':conversation-history
                                :conversation identifier
                                :limit        limit)))
                         (outcome (getf reply :result)))
                    (test-assert (eq (getf outcome :outcome) ':ok)
                                 "the native conversation history method answers")
                    (getf outcome :value)))

                (terminal-frame-p (value)
                  "Return whether VALUE carries a terminal :ui packet."
                  (cond
                    ((eq value :ui)
                     t)
                    ((consp value)
                     (or (terminal-frame-p (first value))
                         (terminal-frame-p (rest value))))
                    (t
                     nil))))
         (unwind-protect
              (let* ((first-sequence
                       (append-message "first history words"))
                     (second-sequence
                       (append-message "second history words"))
                     (third-sequence
                       (append-message "third history words"))
                     (first-page (page 2))
                     (records    (getf first-page :entries)))
                (test-assert (equal (getf first-page :conversation) identifier)
                             "the page names its conversation")
                (test-assert
                 (equal (mapcar (lambda (record) (getf record :sequence)) records)
                        (list second-sequence third-sequence))
                 "semantic records arrive oldest first within the page")
                (test-assert
                 (equal (mapcar (lambda (record) (getf record :text)) records)
                        '("second history words" "third history words"))
                 "records carry their stored text")
                (test-assert
                 (every (lambda (record)
                          (and (eq (getf record :kind) ':message)
                               (eq (getf record :role) ':user)))
                        records)
                 "records carry their semantic kind and role")
                (test-assert (not (terminal-frame-p first-page))
                             "structured history carries no terminal :ui packet")
                (test-assert (and (equal (getf first-page :cursor) second-sequence)
                                  (getf first-page :more-p))
                             "the cursor names the oldest record of the page")
                (let* ((second-page (page 2 (getf first-page :cursor)))
                       (older       (getf second-page :entries)))
                  (test-assert
                   (equal (mapcar (lambda (record) (getf record :sequence)) older)
                          (list first-sequence))
                   "the next page continues below the cursor")
                  (test-assert
                   (null (intersection (mapcar (lambda (record) (getf record :sequence))
                                               records)
                                       (mapcar (lambda (record) (getf record :sequence))
                                               older)))
                   "consecutive pages do not overlap")
                  (test-assert (not (getf second-page :more-p))
                               "the final page reports no more history")))
           (world-terminal-client-close connection))))))
  nil)

(-> client-protocol-tests--append-filtered-calls (conversation integer) null)
(defun client-protocol-tests--append-filtered-calls (conversation count)
  "Append COUNT durable records that project to no semantic entry."
  (loop repeat count
        do (conversation-append-provider-metadata
            conversation (list :request-number 1)))
  nil)

(-> test-client-conversation-history-filtered-pages () null)
(defun test-client-conversation-history-filtered-pages ()
  "Test pagination skips records that project to no entry without losing a visible one."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((conversation (application-conversation application))
            (identifier   (conversation-identifier conversation))
            (connection   (world-terminal-client-connect
                           entry
                           :name      "filtered history"
                           :arguments '(:presents-p nil))))
       (labels ((page (limit &optional before)
                  "Read one semantic history page through the native method."
                  (let* ((reply
                           (if before
                               (world-terminal-client-call
                                connection ':conversation-history
                                :conversation    identifier
                                :before-sequence before
                                :limit           limit)
                               (world-terminal-client-call
                                connection ':conversation-history
                                :conversation identifier
                                :limit        limit)))
                         (outcome (getf reply :result)))
                    (test-assert (eq (getf outcome :outcome) ':ok)
                                 "the native conversation history method answers")
                    (getf outcome :value)))

                (say (text)
                  "Append TEXT durably and return its sequence."
                  (application--record-sequence
                   (nth-value 1 (conversation-append-user-message conversation text)))))
         (unwind-protect
              (let ((oldest (say "oldest visible words")))
                (client-protocol-tests--append-filtered-calls conversation 2)
                (let ((newer (say "newer visible words")))
                  (client-protocol-tests--append-filtered-calls conversation 2)
                  (let* ((first-page (page 1))
                         (records    (getf first-page :entries)))
                    (test-assert
                     (equal (mapcar (lambda (record) (getf record :text)) records)
                            (list "newer visible words"))
                     "records without a projection never occupy page slots")
                    (test-assert (equal (getf first-page :cursor) newer)
                                 "the first page cursor names its visible row")
                    (test-assert (getf first-page :more-p)
                                 "the first page reports older history")
                    (let* ((second-page (page 1 (getf first-page :cursor)))
                           (older       (getf second-page :entries)))
                      (test-assert
                       (equal (mapcar (lambda (record) (getf record :sequence)) older)
                              (list oldest))
                       "pagination continues to the earlier visible row")
                      (test-assert (not (getf second-page :more-p))
                                   "the final page reports no more history")
                      (test-assert
                       (and (getf second-page :cursor)
                            (getf first-page :cursor)
                            (< (getf second-page :cursor) (getf first-page :cursor))
                            (null (intersection
                                   (mapcar (lambda (record) (getf record :sequence)) records)
                                   (mapcar (lambda (record) (getf record :sequence)) older))))
                       "each continuation makes progress without repeating rows")
                      (test-assert
                       (equal (mapcar (lambda (record) (getf record :text))
                                      (append records older))
                              (list "newer visible words" "oldest visible words"))
                       "filtered records never reach the client")))))
           (world-terminal-client-close connection))))))
  nil)

(-> test-client-conversation-history-entirely-filtered () null)
(defun test-client-conversation-history-entirely-filtered ()
  "Test entirely filtered history reports exhaustion without an unusable cursor."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((conversation (application-conversation application))
            (identifier   (conversation-identifier conversation))
            (connection   (world-terminal-client-connect
                           entry
                           :name      "filtered only"
                           :arguments '(:presents-p nil))))
       (unwind-protect
            (progn
              (client-protocol-tests--append-filtered-calls conversation 4)
              (let* ((reply
                       (world-terminal-client-call
                        connection ':conversation-history
                        :conversation identifier
                        :limit        2))
                     (page
                       (getf (getf reply :result) :value)))
                (test-assert (eq (getf (getf reply :result) :outcome) ':ok)
                             "the native conversation history method answers")
                (test-assert (null (getf page :entries))
                             "entirely filtered history returns no rows")
                (test-assert (null (getf page :cursor))
                             "entirely filtered history has no unusable cursor")
                (test-assert (not (getf page :more-p))
                             "entirely filtered history reports exhaustion")))
         (world-terminal-client-close connection)))))
  nil)

(-> test-application-client-semantic-activity () null)
(defun test-application-client-semantic-activity ()
  "Test history and live records share one bounded, display-safe activity projection."
  (client-protocol-tests--call
   (lambda (application entry)
     (declare (ignore entry))
     (let* ((conversation (application-conversation application))
            (secret       "SECRET-VALUE")
            (call-id      "call-7"))
       (conversation-append-user-message conversation "start")
       (conversation-append-provider-item
        conversation
        (json-object "type" "function_call" "call_id" call-id
                     "namespace" "shell" "name" "run"
                     "arguments" (json-encode (json-object "command" secret "cwd" "/etc"))))
       (conversation-append-tool-result
        conversation call-id :tool-name "shell.run" :tool-label "shell"
        :output secret :details (list :command secret) :success-p nil)
       (conversation-append-provider-item
        conversation
        (json-object "type" "function_call" "call_id" "plan-1"
                     "namespace" "plan" "name" "update"
                     "arguments" (json-encode (json-object "steps" (vector)))))
       (conversation-append-user-message
        conversation secret
        :automatic-p t
        :job-completion (list :job-id "job-9" :outcome :failure :summary secret))
       (conversation-append-provider-metadata
        conversation
        (list :request-number 1
              :knowledge (list :facts 2 :fact-characters 10 :changes 1 :change-characters 5
                               :tool-calls 0 :ids (list "mem-a" "mem b")
                               :body secret)))
       (let* ((page    (application-client-conversation-history application :limit 200))
              (entries (getf page :entries))
              (text    (prin1-to-string entries)))
         (flet ((entry (kind)
                  (find kind entries :key (lambda (item) (getf item :kind)))))
           (test-assert (every (lambda (item)
                                 (and (integerp (getf item :sequence))
                                      (stringp (getf item :id))
                                      (keywordp (getf item :kind))))
                               entries)
                        "every entry has a sequence, kind and identifier")
           (test-assert (null (search secret text))
                        "no argument value, output, detail or summary crosses the boundary")
           (test-assert (null (search "/etc" text))
                        "no argument path crosses the boundary")
           (let ((tool-ids (loop for item in entries
                                 when (eq (getf item :kind) :tool)
                                   collect (getf item :id))))
             (test-assert (equal tool-ids '("tool:call-7" "tool:call-7"))
                          "a call and its result correlate under one identifier"))
           (test-assert (equal "Arguments: command, cwd"
                               (getf (find "requested" entries
                                           :key (lambda (item) (getf item :summary))
                                           :test #'equal)
                                     :detail))
                        "tool detail names sorted argument keys only")
           (test-assert (equal "failed"
                               (getf (find "failed" entries
                                           :key (lambda (item) (getf item :summary))
                                           :test #'equal)
                                     :summary))
                        "a failed result uses a lifecycle label")
           (test-assert (eq :plan (getf (entry :plan) :kind))
                        "plan operations project as plan activity")
           (test-assert (and (equal "job:job-9" (getf (entry :job) :id))
                             (equal "Job failed" (getf (entry :job) :title))
                             (null (getf (entry :job) :text)))
                        "a job completion uses its stable identifier and label only")
           (let ((memory (entry :memory)))
             (test-assert (and (equal "2 facts, 1 change" (getf memory :summary))
                               (equal "Memory IDs: mem-a" (getf memory :detail)))
                          "memory activity keeps counters and safe identifiers only")))
         (dolist (record (list (list :provider-item :seq 3 :wire-json "not json")
                               (list :tool-state :seq 4)))
           (test-assert (null (application-client-conversation-history--record record))
                        "unknown or malformed records return no entry"))
         (test-assert
          (null (application-client-conversation-history--record
                 (list :provider :seq 6
                       :metadata (list :knowledge
                                       (list :facts 0 :fact-characters 0
                                             :changes 0 :change-characters 0
                                             :tool-calls 1)))))
          "a request that recalled no facts or changes invents no memory entry"))
       (let ((long (make-string 9000 :initial-element #\a)))
         (let ((entry (application-client-conversation-history--entry
                       (list :message :seq 5) :memory "record:5"
                       :title long :summary long :detail long)))
           (test-assert (and (<= (length (getf entry :summary)) 500)
                             (<= (length (getf entry :detail)) 4000)
                             (= (application-client-conversation-history--entry-size entry)
                                (+ (length (getf entry :title)) (length (getf entry :summary))
                                   (length (getf entry :detail)))))
                        "summary and detail are bounded and all semantic fields are counted")))
       (let ((big (make-string 100000 :initial-element #\b)))
         (conversation-append-user-message conversation big)
         (conversation-append-user-message conversation big)
         (conversation-append-user-message conversation "newest")
         (let* ((first-page (application-client-conversation-history application :limit 200))
                (second-page (application-client-conversation-history
                              application :limit 200 :before-sequence (getf first-page :cursor))))
           (test-assert (<= (reduce #'+ (getf first-page :entries)
                                    :key #'application-client-conversation-history--entry-size)
                            196608)
                        "a page stays within the semantic character budget")
           (test-assert (and (getf first-page :more-p)
                             (< (getf second-page :cursor) (getf first-page :cursor)))
                        "a budget-stopped page continues below its cursor")))
       (loop repeat 205 do (conversation-append-user-message conversation "x"))
       (let* ((first-page  (application-client-conversation-history application :limit 500))
              (second-page (application-client-conversation-history
                            application :limit 500 :before-sequence (getf first-page :cursor))))
         (test-assert (and (= 200 (length (getf first-page :entries)))
                           (getf first-page :more-p)
                           (= (getf first-page :cursor)
                              (getf (first (getf first-page :entries)) :sequence))
                           (< (getf (first (last (getf second-page :entries))) :sequence)
                              (getf first-page :cursor)))
                      "a page stops at 200 entries and continues without skipping")))))
  nil)

(-> test-application-client-plan () null)
(defun test-application-client-plan ()
  "Test the plan command returns the stored ordered steps and never reads the chat."
  (client-protocol-tests--call
   (lambda (application entry)
     (let ((connection (world-terminal-client-connect entry :name "plan")))
       (unwind-protect
            (flet ((plan ()
                     (getf (getf (world-terminal-client-call connection ':plan) :result)
                           :value)))
              (conversation-append-user-message
               (application-conversation application) "1. chat step")
              (test-assert (equal '(:objective "" :steps nil) (plan))
                           "a workspace without a plan has no steps whatever the chat says")
              (plan-update (application-configuration application)
                           (list (list :text "Read" :status :done :id "read")
                                 (list :text "Write" :status :doing))
                           :explanation "Ship it")
              (test-assert (equal '(:objective "Ship it"
                                    :steps ((:id "read" :text "Read" :status :done)
                                            (:id "step-2" :text "Write" :status :doing)))
                                  (plan))
                           "the stored plan arrives in order with stable step identifiers"))
         (world-terminal-client-close connection)))))
  nil)

(-> test-client-approval-snapshot-fresh () null)
(defun test-client-approval-snapshot-fresh ()
  "Test a fresh non-presenting client reads and settles the authoritative approval."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((hub        (application-client-hub application))
            (lock       (make-lock "approval snapshot test"))
            (published  nil)
            (connection (world-terminal-client-connect
                         entry
                         :name      "approval snapshot"
                         :arguments '(:presents-p nil)
                         :event-function
                         (lambda (event)
                           (when (eq (first event) ':approval)
                             (with-lock-held (lock) (setf published event))))))
            (choice     nil)
            (asker      nil))
       (unwind-protect
            (progn
              (setf asker
                    (make-thread
                     (lambda ()
                       (setf choice
                             (application-select-approval
                              application
                              :kind  ':command
                              :title "run true"
                              :entry "Run true"
                              :items (list (list :name "once" :description "allow once")
                                           (list :name "deny" :description "deny")))))
                     :name "approval snapshot asker"))
              (test-assert
               (task-tests--wait-until
                (lambda ()
                  (with-lock-held ((client-hub-lock hub))
                    (not (null (client-hub-approval hub)))))
                10)
               "the channel holds one pending approval")
              (test-assert
               (task-tests--wait-until
                (lambda () (with-lock-held (lock) (not (null published))))
                10)
               "the pending approval reaches attached clients")
              (let* ((reply    (world-terminal-client-call connection ':approval-snapshot))
                     (outcome  (getf reply :result))
                     (snapshot (getf outcome :value)))
                (test-assert
                 (and (eq (getf outcome :outcome) ':ok)
                      (every (lambda (key)
                               (equal (getf snapshot key) (getf (rest published) key)))
                             '(:id :kind :title :entry :options)))
                 "a fresh client reads the same approval the channel published")
                (test-assert
                 (getf (world-terminal-client-call connection ':answer
                                                   :approval (getf snapshot :id)
                                                   :value    "once")
                       :accepted-p)
                 "the snapshot's identifier answers the live approval"))
              (join-thread asker)
              (test-assert (equal choice "once")
                           "the approval settles with the client's choice")
              (let* ((reply   (world-terminal-client-call connection ':approval-snapshot))
                     (outcome (getf reply :result)))
                (test-assert (and (eq (getf outcome :outcome) ':ok)
                                  (null (getf outcome :value)))
                             "a settled approval leaves no snapshot")))
         (when connection (world-terminal-client-close connection))
         (when asker (join-thread asker))))))
  nil)

(-> client-protocol-tests--call (function) null)
(defun client-protocol-tests--call (function)
  "Call FUNCTION with a hosted application and its endpoint record."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((channel (getf (rest (world-server-tests--open
                                  (world-client-entry configuration)
                                  (world-tests--workspace root "clients")))
                          :session-id))
            (host    (world-server--find-host server channel)))
       (funcall function (world-host-application host)
                (world-terminal--find-record configuration channel)))))
  nil)

(-> test-client-desktop-mutation-handshake () null)
(defun test-client-desktop-mutation-handshake ()
  "Test desktop mutation is an explicit attachment capability, absent for old peers and terminals."
  (client-protocol-tests--call
   (lambda (application record)
     (let ((terminal (test-world-terminal--present record :evaluates-p t))
           (desktop  (world-terminal-client-connect
                      record :name "desktop" :evaluates-p t
                             :arguments '(:desktop-mutation-p t :speaks "v9")))
           (legacy   (world-terminal-client-connect
                      record :name "legacy-desktop" :evaluates-p t)))
       (unwind-protect
            (let ((desktop-client (find "desktop" (application-clients application)
                                        :key #'channel-client-name :test #'string=))
                  (legacy-client  (find "legacy-desktop" (application-clients application)
                                        :key #'channel-client-name :test #'string=)))
              (test-assert
               (and desktop-client
                    (channel-client-desktop-mutation-p desktop-client)
                    (channel-client-evaluates-p desktop-client)
                    (attachment-desktop-mutation-p
                     (channel-client-attachment desktop-client))
                    (attachment-evaluates-p
                     (channel-client-attachment desktop-client)))
               "a peer that advertises both capabilities exposes them together")
              (test-assert
               (and legacy-client
                    (not (channel-client-desktop-mutation-p legacy-client))
                    (attachment-evaluates-p
                     (channel-client-attachment legacy-client)))
               "an old evaluator is admitted and is not inferred to mutate the desktop")
              (let ((terminal-client (find "terminal" (application-clients application)
                                           :key #'channel-client-name :test #'string=)))
                (test-assert
                 (and terminal-client
                      (not (attachment-desktop-mutation-p
                            (channel-client-attachment terminal-client))))
                 "a presenting terminal is not a desktop mutation attachment")))
         (world-terminal-client-close legacy)
         (world-terminal-client-close desktop)
         (world-terminal-client-close terminal)))))
  nil)

(-> test-client-protocol-version-tolerance () null)
(defun test-client-protocol-version-tolerance ()
  "Test packets of another version neither end a structured connection nor go unanswered when they can be."
  (client-protocol-tests--call
   (lambda (application record)
     (declare (ignore application))
     (multiple-value-bind (socket stream)
         (daemon-connect (world-terminal--record-port (rest record)))
       (unwind-protect
            (flet ((send (payload)
                     "Write PAYLOAD as one whole frame, readable or not."
                     (format stream "~D~%~A" (length payload) payload)
                     (finish-output stream))

                   (reply (identifier)
                     "Read packets until the reply to command IDENTIFIER and return it."
                     (loop for packet = (test-world-terminal--read-packet stream)
                           when (and (eq (first packet) ':reply)
                                     (eql (getf (rest packet) :id) identifier))
                             return packet)))
              (daemon-write-packet
               stream (list :world-terminal-request
                            :version   *daemon-protocol-version*
                            :token     (world-terminal--record-token (rest record))
                            :operation ':client
                            :arguments (list :name "future" :approves-p nil :speaks "v9")))
              (test-assert (eq (first (test-world-terminal--read-packet stream)) ':attached)
                           "an attach request with a field this version does not know is accepted")
              (send "(:state :id 1 no-such-package:thing)")
              (send "(\"not a message\")")
              (send "(:state :id)")
              (send "(:state :id 7 :future-field (1 2 3))")
              (test-assert (eq (first (getf (rest (reply 7)) :state)) ':world-terminal-status)
                           "after packets it cannot read, the server answers a command with an unknown field")
              (send "(:from-the-future :id 8 :value 1)")
              (test-assert (stringp (getf (rest (reply 8)) :error))
                           "a command this version does not know gets an error reply and the connection stays"))
         ; mallet:suppress no-ignore-errors -- the endpoint may have closed the socket already
         (ignore-errors (sb-bsd-sockets:socket-close socket))))))
  (let ((events nil))
    (with-input-from-string (input (concatenate
                                    'string
                                    (image-daemon:daemon-packet-string '(:text :delta "a" :sequence 1))
                                    (format nil "~D~%~A" 30 "(:new no-such-package:value 1)")
                                    (image-daemon:daemon-packet-string '("stray"))
                                    (image-daemon:daemon-packet-string
                                     '(:from-the-future :value 1 :sequence 2))))
      (let ((connection (make-instance 'world-terminal-client-connection
                                       :entry    nil
                                       :socket   (make-instance 'sb-bsd-sockets:inet-socket
                                                                :type ':stream :protocol ':tcp)
                                       :stream   input
                                       :attached '(:attached))))
        (world-terminal-client--read connection (lambda (event) (push event events)))))
    (test-assert (equal (reverse events)
                        '((:text :delta "a" :sequence 1)
                          (:from-the-future :value 1 :sequence 2)
                          (:closed)))
                 "a client steps over what it cannot read and hands on events of kinds it does not know"))
  nil)

(-> test-client-protocol-start-failure () null)
(defun test-client-protocol-start-failure ()
  "Report a writer-start refusal before unregistering and shutting down its transport."
  (client-protocol-tests--call
   (lambda (application entry)
     (let ((start    #'image-daemon:attachment-start)
           (injected (make-condition 'world-terminal-error :operation ':client
                                      :message                        "Injected writer-start refusal.")))
       (test-call-with-function-replacements
        (list (list 'image-daemon:attachment-start
                    (lambda (attachment)
                      (if (typep attachment 'channel-client-transport)
                          (error injected)
                          (funcall start attachment)))))
        (lambda ()
          (test-assert
           (handler-case
               (let ((connection (world-terminal-client-connect entry)))
                 (world-terminal-client-close connection)
                 nil)
             (world-terminal-error (condition)
               (equal (autolith-error-message condition)
                      (autolith-error-message injected))))
           "a registered client's startup refusal reaches the peer before shutdown")
          (test-assert
           (task-tests--wait-until (lambda () (not (application-clients-attached-p application))) 2)
           "startup failure removes the registered client"))))))
  nil)

(defclass client-protocol-test-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((delegate :initarg :delegate :reader client-protocol-test-stream-delegate
             :documentation "The daemon-owned output stream.")
   (entered :initarg :entered :reader client-protocol-test-stream-entered
            :documentation "Signaled when an armed writer reaches output.")
   (release :initarg :release :reader client-protocol-test-stream-release
            :documentation "Optional gate holding the failing write.")
   (armed-p :initform nil :accessor client-protocol-test-stream-armed-p
            :documentation "Whether the next write should fail."))
  (:documentation "A borrowed output boundary for structured-client failure tests."))

(defmethod trivial-gray-streams:stream-write-string
    ((stream client-protocol-test-stream) string &optional (start 0) end)
  "Delegate output unless the test has armed a gated writer failure."
  (when (client-protocol-test-stream-armed-p stream)
    (sb-thread:signal-semaphore (client-protocol-test-stream-entered stream))
    (when (client-protocol-test-stream-release stream)
      (sb-thread:wait-on-semaphore (client-protocol-test-stream-release stream)))
    (error 'stream-error :stream stream))
  (write-string string (client-protocol-test-stream-delegate stream) :start start :end end)
  string)

(defmethod trivial-gray-streams:stream-write-char ((stream client-protocol-test-stream) character)
  "Write CHARACTER through the same failure boundary as a string."
  (trivial-gray-streams:stream-write-string stream (string character))
  character)

(defmethod trivial-gray-streams:stream-finish-output ((stream client-protocol-test-stream))
  "Flush the borrowed output without closing it."
  (finish-output (client-protocol-test-stream-delegate stream)))

(-> test-client-protocol-disconnect () null)
(defun test-client-protocol-disconnect ()
  "Test writer failure and overflow remove idle approvers and wake their observers."
  (dolist (failure '(:overflow :write))
    (let ((output  nil)
          (create  #'channel-client-create)
          (writing (sb-thread:make-semaphore))
          (release (sb-thread:make-semaphore)))
      (test-call-with-function-replacements
       (list (list 'channel-client-create
                   (lambda (&rest arguments)
                     (when (equal (getf arguments :name) "failing")
                       (setf output (make-instance 'client-protocol-test-stream
                                                   :delegate (getf arguments :stream)
                                                   :entered  writing
                                                   :release  (when (eq failure ':overflow) release))
                             (getf arguments :stream) output))
                     (apply create arguments))))
       (lambda ()
         (client-protocol-tests--call
          (lambda (application entry)
            (let* ((approval   (sb-thread:make-semaphore))
                   (settled    (sb-thread:make-semaphore))
                   (waiting    (sb-thread:make-semaphore))
                   (closed     (sb-thread:make-semaphore))
                   (connection (world-terminal-client-connect
                                entry :name "failing"
                                :event-function
                                (lambda (event)
                                  (case (first event)
                                    (:approval
                                     (sb-thread:signal-semaphore approval))
                                    (:closed
                                     (sb-thread:signal-semaphore closed))))))
                   (client     (first (application-clients application)))
                   (healthy    (world-terminal-client-connect entry :name "healthy" :approves-p nil))
                   (wait       #'condition-wait)
                   (hub        (application-client-hub application))
                   (choice     :unanswered)
                   (asker      nil))
              (unwind-protect
                   (test-call-with-function-replacements
                    (list (list 'condition-wait
                                (lambda (condition-variable lock &key timeout)
                                  (when (eq condition-variable (client-hub-condition-variable hub))
                                    (sb-thread:signal-semaphore waiting))
                                  (funcall wait condition-variable lock :timeout timeout))))
                    (lambda ()
                      (setf asker
                            (make-thread
                             (lambda ()
                               (unwind-protect
                                    (let ((*channel-approval-poll-seconds* 60))
                                      (setf choice
                                            (application-select-approval
                                             application :kind ':command :title "test" :entry "test"
                                             :items (list (list :name "once" :description "allow")))))
                                 (sb-thread:signal-semaphore settled)))
                             :name "client approval waiter"))
                      (test-assert (sb-thread:wait-on-semaphore approval :timeout 10)
                                   "the approver receives the pending approval before it goes idle")
                      (test-assert (sb-thread:wait-on-semaphore waiting :timeout 10)
                                   "the approval waiter releases the hub lock into its wait")
                      (setf (client-protocol-test-stream-armed-p output) t)
                      (channel-client-enqueue client '(:test-failure))
                      (test-assert (sb-thread:wait-on-semaphore writing :timeout 10)
                                   "the writer reaches the injected transport boundary")
                      (when (eq failure ':overflow)
                        (let ((image-daemon:*attachment-queue-character-limit*
                                (length (image-daemon:daemon-packet-string '(:queued)))))
                          (channel-client-enqueue client '(:queued))
                          (channel-client-enqueue client '(:overflow))))
                      (test-assert (sb-thread:wait-on-semaphore closed :timeout 10)
                                   "server shutdown wakes an idle peer without another request")
                      (test-assert (sb-thread:wait-on-semaphore settled :timeout 10)
                                   "losing the last approver wakes the pending approval")
                      (test-assert (and (null choice)
                                        (not (application-clients-approving-p application))
                                        (not (member client (application-clients application))))
                                   "the failed approver is unregistered before approval returns")
                      (test-assert (open-stream-p output) "the attachment does not close the borrowed stream")
                      (channel-client-close client)
                      (test-assert (getf (world-terminal-client-call healthy ':state) :state)
                                   "a healthy observer still serves requests during teardown")))
                (sb-thread:signal-semaphore release)
                (world-terminal-client-close connection)
                (world-terminal-client-close healthy)
                (when asker
                  (join-thread asker))))))))))
  nil)

(-> test-client-protocol-packet-limit () null)
(defun test-client-protocol-packet-limit ()
  "Test oversized replies fail their own call and unsolicited events report omission."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((omitted    (sb-thread:make-semaphore))
            (completed  (sb-thread:make-semaphore))
            (notice     nil)
            (failure    nil)
            (caller     nil)
            (connection (world-terminal-client-connect
                         entry :approves-p nil
                         :event-function
                         (lambda (event)
                           (when (eq (first event) ':omitted)
                             (setf notice event)
                             (sb-thread:signal-semaphore omitted)))))
            (command    #'world-terminal--client-command)
            (frame      #'image-daemon:daemon-packet-string))
       (unwind-protect
            (test-call-with-function-replacements
             (list
              (list 'image-daemon:daemon-packet-string
                    (lambda (packet)
                      (let ((image-daemon:*daemon-packet-character-limit* 8192))
                        (funcall frame packet))))
              (list 'world-terminal--client-command
                    (lambda (session operation arguments &key attachment)
                      (if (eq operation ':oversized)
                          (list :data (make-string 32768 :initial-element #\x))
                          (funcall command session operation arguments :attachment attachment)))))
             (lambda ()
               (setf caller
                     (make-thread
                      (lambda ()
                        (unwind-protect
                             (handler-case (world-terminal-client-call connection ':oversized)
                               (world-terminal-error (condition)
                                 (setf failure condition)))
                          (sb-thread:signal-semaphore completed)))
                      :name "oversized reply caller"))
               (test-assert (sb-thread:wait-on-semaphore completed :timeout 10)
                            "an oversized reply settles its correlated request")
               (test-assert (and failure (< (length (autolith-error-message failure)) 1000))
                            "the caller receives a bounded world-terminal error")
               (test-assert
                (handler-case
                    (progn
                      (world-terminal-client-call connection ':oversized :data (make-string 32768))
                      nil)
                  (image-daemon:daemon-error ()
                    t))
                "an oversized request fails before writing to the transport")
               (test-assert (getf (world-terminal-client-call connection ':state) :state)
                            "the next request succeeds on the same connection")
               (application-clients-publish
                application (list :text :delta (make-string 32768 :initial-element #\x)))
               (test-assert (sb-thread:wait-on-semaphore omitted :timeout 10)
                            "an oversized unsolicited event reports omission")
               (test-assert (eq (getf (rest notice) :kind) ':text)
                            "the omission names the event kind")
               (test-assert (zerop (hash-table-count (world-terminal-client-connection-replies connection)))
                            "settled calls leave no retained replies")))
         (world-terminal-client-close connection)
         (when caller
           (join-thread caller))))))
  nil)

(-> test-client-protocol-write-failure () null)
(defun test-client-protocol-write-failure ()
  "Test a failed command write wakes another pending call and releases reply entries."
  (client-protocol-tests--call
   (lambda (application entry)
     (declare (ignore application))
     (let* ((received   (sb-thread:make-semaphore))
            (release    (sb-thread:make-semaphore))
            (completed  (sb-thread:make-semaphore))
            (connection (world-terminal-client-connect entry :approves-p nil))
            (broken     (make-string-output-stream))
            (command    #'world-terminal--client-command)
            (stream     #'world-terminal-client-connection-stream)
            (writer     (current-thread))
            (failure    nil)
            (caller     nil))
       (close broken)
       (unwind-protect
            (test-call-with-function-replacements
             (list
              (list 'world-terminal--client-command
                    (lambda (session operation arguments &key attachment)
                       (if (eq operation ':client-state)
                          (progn
                            (sb-thread:signal-semaphore received)
                            (sb-thread:wait-on-semaphore release :timeout 10)
                            nil)
                          (funcall command session operation arguments :attachment attachment))))
              (list 'world-terminal-client-connection-stream
                    (lambda (candidate)
                      (if (and (eq candidate connection) (eq (current-thread) writer))
                          broken
                          (funcall stream candidate)))))
             (lambda ()
               (setf caller
                     (make-thread
                      (lambda ()
                        (unwind-protect
                             (handler-case
                                  (world-terminal-client-call connection ':client-state)
                                (world-terminal-error (condition)
                                 (setf failure condition)))
                          (sb-thread:signal-semaphore completed)))
                      :name "pending client call"))
               (test-assert (sb-thread:wait-on-semaphore received :timeout 10)
                            "one call remains pending while another reaches a failed write")
               (test-assert (handler-case (progn (world-terminal-client-call connection ':state) nil)
                              (world-terminal-request-interrupted (condition)
                                (and (eq (world-terminal-request-interrupted-command condition) ':state)
                                     (plusp (world-terminal-request-interrupted-identifier condition)))))
                            "a failed write reports the interrupted request with an unknown execution outcome")
               (test-assert (sb-thread:wait-on-semaphore completed :timeout 10)
                            "transport failure wakes every pending call")
               (test-assert (and (typep failure 'world-terminal-request-interrupted)
                                 (eq (world-terminal-request-interrupted-command failure) ':client-state)
                                 (world-terminal-client-connection-closed-p connection)
                                 (zerop (hash-table-count (world-terminal-client-connection-replies connection))))
                           "failed calls report interruption and release reply entries on the closed connection")))
         (sb-thread:signal-semaphore release)
         (world-terminal-client-close connection)
         (when caller
           (join-thread caller))))))
  nil)

(-> test-client-protocol-cursor-tail () null)
(defun test-client-protocol-cursor-tail ()
  "Replay a retained event tail before live events and refuse unavailable cursors."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((world-entry (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open world-entry (world-tests--workspace root "cursor")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (hub         (application-client-hub application))
            (entry       (world-terminal--find-record configuration channel))
            (events      nil)
            (connection  nil))
        (application-clients-publish application '(:present :text "retained"))
        (application-clients-publish application '(:present :text "also retained"))
        (application-clients-publish application '(:cursor-test-marker))
        (let* ((cursors (with-lock-held ((client-hub-lock hub))
                          (loop for event in (deque->list (client-hub-event-journal hub))
                                when (eq (first event) ':present)
                                  collect (getf (rest event) :sequence))))
               (cursor  (first cursors)))
          (destructuring-bind (first-cursor last-cursor) cursors
            (test-assert (< first-cursor last-cursor) "the retained probes have increasing cursors"))
          (unwind-protect
               (progn
                 (setf connection
                       (world-terminal-client-connect entry :after-sequence (1- cursor)
                                                  :event-function           (lambda (event) (push event events))))
                 (world-terminal-client-call connection ':state)
                 (test-assert (equal entry (world-terminal-client-connection-entry connection))
                              "the authenticated endpoint survives registry changes")
                 (let* ((greeting (rest (world-terminal-client-connection-attached connection)))
                        (boundary (getf greeting :sequence)))
                   (test-assert (and (integerp boundary) (< (second cursors) boundary)
                                     (integerp (getf greeting :record-sequence)))
                                "the greeting covers the retained events and the following marker")
                   (application-clients-publish application '(:present :text "live"))
                   (world-terminal-client-call connection ':state)
                   (let* ((present   (remove-if-not (lambda (event) (eq (first event) ':present))
                                                    (reverse events)))
                          (sequences (mapcar (lambda (event) (getf (rest event) :sequence)) present)))
                     (test-assert (equal '("retained" "also retained" "live")
                                         (mapcar (lambda (event) (getf (rest event) :text)) present))
                                  "retained events arrive before live events without a gap or duplicate")
                     (test-assert (and (= 3 (length sequences))
                                       (equal (subseq sequences 0 2) cursors)
                                       (integerp boundary) (< boundary (third sequences)))
                                  "retained and live cursors straddle the greeting watermark")))
                (world-terminal-client-close connection)
                (setf connection nil)
                (let ((*channel-client-journal-limit* 2))
                  (dotimes (index 3)
                    (application-clients-publish application (list :present :text (princ-to-string index))))
                  (test-assert (handler-case
                                   (progn (setf connection (world-terminal-client-connect entry :after-sequence cursor)) nil)
                                 (world-terminal-error (condition)
                                   (search "cursor" (autolith-error-message condition))))
                               "an expired cursor fails explicitly instead of skipping missing events")
                  (test-assert (handler-case
                                   (progn (setf connection (world-terminal-client-connect entry :after-sequence 1000000)) nil)
                                 (world-terminal-error (condition)
                                   (search "cursor" (autolith-error-message condition))))
                               "a cursor ahead of the channel is refused")
                  (test-assert (= 2 (with-lock-held ((client-hub-lock hub))
                                     (deque-count (client-hub-event-journal hub))))
                               "journal retention is bounded"))
                (dolist (cursor '(-1 "invalid" 1.5))
                  (test-assert
                   (handler-case
                       (progn
                         (application-clients-add application (make-instance 'channel-client)
                                                  :after-sequence cursor)
                         nil)
                     (world-terminal-error () t))
                   "malformed event cursors are refused before subscription"))
                (with-lock-held ((client-hub-lock hub)) (setf (client-hub-admitting-p hub) nil))
                (test-assert (handler-case
                                 (progn (setf connection (world-terminal-client-connect entry)) nil)
                               (world-terminal-error (condition) (world-terminal-error-retry-p condition)))
                             "planned restart admission refusal is retryable"))
           (with-lock-held ((client-hub-lock hub)) (setf (client-hub-admitting-p hub) t))
           (when connection (world-terminal-client-close connection)))))))
  nil)

(-> test-client-approval-terminal-arbitration () null)
(defun test-client-approval-terminal-arbitration ()
  "Test terminal selections and editor answers share one first-answer-wins decision."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "race")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (hub         (application-client-hub application))
            (settled     nil))
       (dolist (editor-choice '("deny" "once"))
         (let ((terminal-choice (if (string= editor-choice "deny") "once" "deny")))
           (test-call-with-function-replacements
            (list
             (list 'terminal-interactive-p (lambda (candidate)
                                            (declare (ignore candidate))
                                            t))
             (list 'application-clients-publish
                   (lambda (candidate event)
                     (declare (ignore candidate))
                     (when (eq (first event) ':approval-settled)
                       (setf settled (getf (rest event) :value)))))
             (list 'terminal-ui-select
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     ;; The editor answer lands after the picker last polled,
                     ;; but before the terminal's independent return.
                     (test-assert
                      (application-answer-approval
                       application (channel-approval-identifier (client-hub-approval hub)) editor-choice)
                      "the editor's first answer is accepted")
                     terminal-choice)))
            (lambda ()
              (test-assert
               (equal editor-choice
                      (application-select-approval
                       application :kind ':command :title "race" :entry "race"
                       :items '((:name "once") (:name "deny"))))
               "the accepted editor answer wins over the terminal return")
              (test-assert (equal settled editor-choice)
                           "settlement reports the same winning answer"))))))))
  nil)

(-> test-client-work-values () null)
(defun test-client-work-values ()
  "Test channel-thread execution, all return values, and original local errors."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "values")))
                               :session-id))
            (host        (world-server--find-host server channel))
            (application (world-host-application host))
            (original    (make-condition 'world-terminal-error :message "Original client failure" :operation ':client)))
       (test-assert (eq (world-host-thread host)
                        (application-clients-call-as-work application #'current-thread))
                    "only the channel thread executes client work")
       (dolist (values '(() (nil) (:first nil :third)))
         (test-assert (equal values
                             (multiple-value-list
                              (application-clients-call-as-work application (lambda () (values-list values)))))
                      "inline work preserves zero, one, and multiple values"))
       (test-assert (eq original
                        (handler-case (application-clients-call-as-work application (lambda () (error original)))
                          (error (condition)
                            condition)))
                    "the caller receives the identical local condition")
       (test-assert (eq ':alive (application-clients-call-as-work application (lambda () ':alive)))
                    "an operation failure does not retire the channel"))))
  nil)

(-> test-client-work-shutdown () null)
(defun test-client-work-shutdown ()
  "Test pool closure during inline execution and shutdown of queued work."
  (world-server-tests--call
   (lambda (server configuration root)
     (dolist (phase '(:running :prepared :queued))
       (let* ((entry       (world-client-entry configuration))
              (channel     (getf (rest (world-server-tests--open
                                        entry (world-tests--workspace root (format nil "shutdown-~A" phase))))
                                 :session-id))
              (application (world-host-application (world-server--find-host server channel)))
              (controller  (application-input-controller application)))
         (let ((entered   (sb-thread:make-semaphore))
               (release   (sb-thread:make-semaphore))
               (completed (sb-thread:make-semaphore))
               (work      nil)
               (waiter    nil)
               (failure   nil)
               (ran-p     nil))
           (application-world-terminal-pause application)
           (unwind-protect
                (progn
                  (setf waiter
                        (make-thread
                         (lambda ()
                           (let ((*client-work-poll-seconds* 60))
                             (unwind-protect
                                  (handler-case
                                      (application-clients-call-as-work
                                       application
                                       (lambda ()
                                         (sb-thread:signal-semaphore entered)
                                         (sb-thread:wait-on-semaphore release)
                                         (setf ran-p t)))
                                    (world-terminal-error (condition)
                                      (setf failure condition)))
                               (sb-thread:signal-semaphore completed))))
                         :name "client work shutdown waiter"))
                  (test-assert
                   (task-tests--wait-until
                    (lambda ()
                      (with-lock-held ((application-input-controller-lock controller))
                        (let ((items (deque->list (application-input-controller-work-items controller))))
                          (when (and (= 1 (length items)) (eq (first (first items)) ':client-work))
                            (setf work (second (first items)))))))
                    10)
                   "the paused channel retains the inline job until dispatch")
                  (ecase phase
                    (:running
                     (application-world-terminal-resume application)
                     (test-assert (sb-thread:wait-on-semaphore entered :timeout 3)
                                  "the channel enters the operation before its pool closes")
                     (job-pool-close (job-pool work))
                     (test-assert (not (sb-thread:wait-on-semaphore completed :timeout 0.05))
                                  "closing the pool does not interrupt its inline channel thread")
                     (sb-thread:signal-semaphore release))
                    (:prepared
                     (application-input-controller--prepare-shutdown controller ':shutdown))
                    (:queued
                     (application-input-controller-stop controller)))
                  (test-assert (sb-thread:wait-on-semaphore completed :timeout 3)
                               "terminal publication wakes the caller without the shutdown poll")
                  (test-assert (and (typep failure 'client-work-cancelled)
                                    (eq (client-work-cancelled-reason failure) ':shutdown)
                                    (eq ran-p (eq phase ':running)))
                               "shutdown cancels admission without interrupting an admitted operation")
                  (test-assert (and (eq (job-pool-lifecycle-state (job-pool work)) ':closed)
                                    (not (job-run-inline work)))
                               "the caller closes its pool and terminal work cannot run again")
                  (when (eq phase ':running)
                    (test-assert (eq ':alive (application-clients-call-as-work application (lambda () ':alive)))
                                 "the channel accepts work after a caller's pool closes")))
             (sb-thread:signal-semaphore release)
             (when work
               (job-cancel work :reason ':shutdown))
             (when waiter
               (join-thread waiter))))))))
  nil)


;;;; -- Client Screen Capture --

(defstruct (client-protocol-tests--raw-peer
            (:constructor client-protocol-tests--raw-peer-create))
  "One raw structured client whose received packets a test inspects."
  (socket  nil)
  (stream  nil)
  (thread  nil)
  (stopped nil)
  (lock    (make-lock "Capture test peer"))
  (packets nil))

(-> client-protocol-tests--raw-peer-open
    (cons &key (:name string) (:arguments list))
    client-protocol-tests--raw-peer)
(defun client-protocol-tests--raw-peer-open (record &key (name "peer") arguments)
  "Attach a raw structured client to RECORD stating ARGUMENTS and return its unbuffered peer."
  (multiple-value-bind (socket stream)
      (daemon-connect (world-terminal--record-port (rest record)))
    (handler-case
        (progn
          (daemon-write-packet
           stream
           (list :world-terminal-request
                 :version   *daemon-protocol-version*
                 :token     (world-terminal--record-token (rest record))
                 :operation ':client
                 :arguments (list* :name name :approves-p t arguments)))
          (unless (eq (first (daemon-read-response stream ':client)) ':attached)
            (error "The raw capture peer was not attached."))
          (let* ((peers   (client-protocol-tests--raw-peer-create :socket socket :stream stream))
                 (stopped (list nil))
                 (lock    (client-protocol-tests--raw-peer-lock peers)))
            (setf (client-protocol-tests--raw-peer-stopped peers) stopped
                  (client-protocol-tests--raw-peer-thread peers)
                  (make-thread
                   (lambda ()
                     (handler-case
                         (loop until (first stopped)
                               do (if (listen stream)
                                      (let ((packet (daemon-read-packet stream)))
                                        (unless packet
                                          (return))
                                        (with-lock-held (lock)
                                          (push packet
                                                (client-protocol-tests--raw-peer-packets peers))))
                                      (sleep 0.005)))
                       (error () nil)))
                   :name (format nil "Raw capture peer ~A" name)))
            peers))
      (error (condition)
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error condition)))))

(-> client-protocol-tests--raw-peer-send (client-protocol-tests--raw-peer list) null)
(defun client-protocol-tests--raw-peer-send (peer packet)
  "Write PACKET to PEER without waiting for its reply."
  (daemon-write-packet (client-protocol-tests--raw-peer-stream peer) packet)
  nil)

(-> client-protocol-tests--raw-peer-await
    (client-protocol-tests--raw-peer keyword &key (:timeout number) (:test function))
    (option list))
(defun client-protocol-tests--raw-peer-await (peer tag &key (timeout 10) (test (constantly t)))
  "Return PEER's first packet of TAG that TEST accepts, or NIL when none comes in time."
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second)))
        (found    nil))
    (loop
      (with-lock-held ((client-protocol-tests--raw-peer-lock peer))
        (setf found (find-if (lambda (packet)
                               (and (eq (first packet) tag) (funcall test packet)))
                             (reverse (client-protocol-tests--raw-peer-packets peer)))))
      (cond
        (found
         (return found))
        ((>= (get-internal-real-time) deadline)
         (return nil))
        (t
         (sleep 0.005))))))

(-> client-protocol-tests--raw-peer-count (client-protocol-tests--raw-peer keyword) integer)
(defun client-protocol-tests--raw-peer-count (peer tag)
  "Return how many packets of TAG PEER has received."
  (with-lock-held ((client-protocol-tests--raw-peer-lock peer))
    (count tag (client-protocol-tests--raw-peer-packets peer) :key #'first)))

(-> client-protocol-tests--raw-peer-call (client-protocol-tests--raw-peer list) (option list))
(defun client-protocol-tests--raw-peer-call (peer packet)
  "Send PACKET and return PEER's reply to its command identifier."
  (let ((identifier (getf (rest packet) :id)))
    (client-protocol-tests--raw-peer-send peer packet)
    (client-protocol-tests--raw-peer-await
     peer ':reply :test (lambda (reply) (eql (getf (rest reply) :id) identifier)))))

(-> client-protocol-tests--raw-peer-close (client-protocol-tests--raw-peer) null)
(defun client-protocol-tests--raw-peer-close (peer)
  "Stop PEER's reader, close its socket and join its reader thread."
  (let ((stopped (client-protocol-tests--raw-peer-stopped peer)))
    (when (consp stopped)
      (setf (first stopped) t))
    (ignore-errors
     (sb-bsd-sockets:socket-shutdown (client-protocol-tests--raw-peer-socket peer)
                                     :direction ':io))
    (ignore-errors (sb-bsd-sockets:socket-close (client-protocol-tests--raw-peer-socket peer)))
    (let ((thread (client-protocol-tests--raw-peer-thread peer)))
      (when (and thread (not (eq thread (current-thread))))
        (join-thread thread))))
  nil)

(-> client-protocol-tests--capture-root (pathname) pathname)
(defun client-protocol-tests--capture-root (parent)
  "Create and return a canonical private capture root beneath PARENT."
  (let ((directory (uiop:ensure-directory-pathname (merge-pathnames "captures/" parent))))
    (ensure-directories-exist directory)
    (platform-make-private *platform* directory)
    (uiop:ensure-directory-pathname (platform-truename *platform* directory))))

(-> client-protocol-tests--write-screen (pathname) pathname)
(defun client-protocol-tests--write-screen (pathname)
  "Write the valid one-pixel test PNG to PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction    ':output
                          :if-exists    ':supersede
                          :element-type '(unsigned-byte 8))
    (write-sequence (base64-string-to-usb8-array *test-conversation-tiny-png*) stream))
  pathname)

(-> client-protocol-tests--capture-paths (list pathname) (values string string pathname pathname))
(defun client-protocol-tests--capture-paths (packet root)
  "Return the identifiers and exact paths of the (:capture ...) PACKET asked of ROOT."
  (let* ((identifier (getf (rest packet) :id))
         (directory  (getf (rest packet) :directory))
         (request-directory
           (uiop:ensure-directory-pathname
            (merge-pathnames (make-pathname :directory (list ':relative directory)) root)))
         (pathname   (merge-pathnames (make-pathname :name "screen" :type "png")
                                      request-directory)))
    (values identifier directory request-directory pathname)))

(-> client-protocol-tests--start-capture
    (application pathname &key (:cancelled-p (option function)) (:seconds (option number)))
    t)
(defun client-protocol-tests--start-capture (application artifact-root &key cancelled-p seconds)
  "Start APPLICATION-CAPTURE-SCREEN and return its thread, completion semaphore and outcome cell."
  (let ((done    (sb-thread:make-semaphore))
        (outcome (list nil nil)))
    (values
     (make-thread
      (lambda ()
        (unwind-protect
             (let ((*client-capture-seconds* (or seconds *client-capture-seconds*)))
               (handler-case
                   (setf (first outcome) ':ok
                         (second outcome)
                         (application-capture-screen application artifact-root
                                                     :cancelled-p cancelled-p))
                 (error (condition)
                   (setf (first outcome) ':error
                         (second outcome) condition))))
          (sb-thread:signal-semaphore done)))
      :name "Capture caller")
     done
     outcome)))

(-> client-protocol-tests--capture-code
    (application pathname &key (:cancelled-p (option function)))
    (values (option keyword) (option string)))
(defun client-protocol-tests--capture-code (application artifact-root &key cancelled-p)
  "Call APPLICATION-CAPTURE-SCREEN and return a CLIENT-CAPTURE-ERROR's code and message, or NIL."
  (handler-case
      (progn (application-capture-screen application artifact-root :cancelled-p cancelled-p)
             (values nil nil))
    (client-capture-error (condition)
      (values (tool-error-code condition) (autolith-error-message condition)))))

(-> client-protocol-tests--capture-pending
    (application string)
    (option client-capture))
(defun client-protocol-tests--capture-pending (application identifier)
  "Return IDENTIFIER's pending capture in APPLICATION's channel, or NIL."
  (find identifier (client-hub-captures (application-client-hub application))
        :key #'client-capture-identifier :test #'string=))

(-> test-application-capture-strict-routing () null)
(defun test-application-capture-strict-routing ()
  "Test exactly one capture-capable desktop is selected, never a terminal or generic client.

Zero eligible desktops and two eligible desktops are explicit errors with no
fallback, while a controlling terminal and a generic evaluating client stay
attached."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((parent        (test-configuration-root (application-configuration application)))
            (root          (client-protocol-tests--capture-root parent))
            (artifact-root (merge-pathnames "capture-artifacts/" parent))
            (seen          nil)
            (event-lock    (make-lock "Generic capture events"))
            (terminal      (test-world-terminal--present record :evaluates-p t))
            (generic       (world-terminal-client-connect
                            record :name    "generic"
                            :event-function (lambda (event)
                                              (with-lock-held (event-lock)
                                                (push event seen)))))
            (desktop       (client-protocol-tests--raw-peer-open
                            record :name "capture-desktop"
                            :arguments   (list :captures-p   t
                                               :capture-root (uiop:native-namestring root)))))
       (flet ((client (name)
                "Return APPLICATION's attached client named NAME."
                (find name (application-clients application)
                      :key #'channel-client-name :test #'string=)))
         (unwind-protect
              (progn
                (test-assert
                 (and (not (attachment-captures-p
                            (channel-client-attachment (client "terminal"))))
                      (not (attachment-captures-p
                            (channel-client-attachment (client "generic"))))
                      (attachment-captures-p
                       (channel-client-attachment (client "capture-desktop"))))
                 "only the desktop that advertised capture is capture-capable")
                (multiple-value-bind (thread done outcome)
                    (client-protocol-tests--start-capture application artifact-root)
                  (unwind-protect
                       (let ((packet (client-protocol-tests--raw-peer-await desktop ':capture)))
                         (test-assert packet
                                      "the one capture-capable desktop receives the request")
                         (test-assert (= 1 (client-protocol-tests--raw-peer-count desktop ':capture))
                                      "the desktop receives exactly one capture request")
                         (multiple-value-bind (identifier directory request-directory pathname)
                             (client-protocol-tests--capture-paths packet root)
                           (declare (ignore identifier request-directory))
                           (test-assert (and (stringp directory) (plusp (length directory)))
                                        "the request names a relative directory")
                           (client-protocol-tests--write-screen pathname)
                           (client-protocol-tests--raw-peer-send
                            desktop (list :captured
                                          :id 1
                                          :capture     (getf (rest packet) :id)
                                          :succeeded-p t
                                          :pathname    (uiop:native-namestring pathname))))
                         (test-assert (sb-thread:wait-on-semaphore done :timeout 10)
                                      "the capture completes")
                         (test-assert (and (eq (first outcome) ':ok)
                                           (typep (second outcome) 'image-attachment))
                                      "one image attachment is prepared"))
                    (join-thread thread)))
                (test-assert (null (find-if (lambda (event) (eq (first event) ':capture))
                                            (with-lock-held (event-lock) (reverse seen))))
                             "a generic client never receives a capture request")
                (client-protocol-tests--raw-peer-close desktop)
                (setf desktop nil)
                (test-assert (task-tests--wait-until
                              (lambda () (null (client "capture-desktop"))) 10)
                             "the capture desktop leaves before the fallback checks")
                (test-assert
                 (eq ':no-client
                     (nth-value 0 (client-protocol-tests--capture-code
                                   application artifact-root)))
                 "with no capture-capable desktop the operation is an explicit error")
                (let ((first  (client-protocol-tests--raw-peer-open
                               record :name "capture-one"
                               :arguments   (list :captures-p   t
                                                  :capture-root (uiop:native-namestring root))))
                      (second (client-protocol-tests--raw-peer-open
                               record :name "capture-two"
                               :arguments   (list :captures-p   t
                                                  :capture-root (uiop:native-namestring root)))))
                  (unwind-protect
                       (test-assert
                        (eq ':ambiguous-client
                            (nth-value 0 (client-protocol-tests--capture-code
                                          application artifact-root)))
                        "two capture-capable desktops are an explicit ambiguity")
                    (client-protocol-tests--raw-peer-close second)
                    (client-protocol-tests--raw-peer-close first))))
           (when desktop
             (client-protocol-tests--raw-peer-close desktop))
           (world-terminal-client-close generic)
           (world-terminal-client-close terminal))))))
  nil)

(-> test-application-capture-origin-and-reply () null)
(defun test-application-capture-origin-and-reply ()
  "Test capture replies are authenticated by origin, identifier and state.

A wrong attachment, malformed metadata, unknown or replayed identifiers and a
non-boolean status take nothing and leave the pending capture as it was."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((parent        (test-configuration-root (application-configuration application)))
            (root          (client-protocol-tests--capture-root parent))
            (artifact-root (merge-pathnames "capture-artifacts/" parent))
            (original      #'image-input-prepare)
            (prepared      0)
            (entered       (sb-thread:make-semaphore))
            (release       (sb-thread:make-semaphore))
            (desktop       (client-protocol-tests--raw-peer-open
                            record :name "capture-desktop"
                            :arguments   (list :captures-p   t
                                               :capture-root (uiop:native-namestring root))))
            (other         (client-protocol-tests--raw-peer-open record :name "other")))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'image-input-prepare
                         (lambda (source artifact-root)
                           (incf prepared)
                           (sb-thread:signal-semaphore entered)
                           (sb-thread:wait-on-semaphore release :timeout 10)
                           (funcall original source artifact-root))))
             (lambda ()
               (multiple-value-bind (thread done outcome)
                   (client-protocol-tests--start-capture application artifact-root)
                 (unwind-protect
                      (let ((packet (client-protocol-tests--raw-peer-await desktop ':capture)))
                        (multiple-value-bind (identifier directory request-directory pathname)
                            (client-protocol-tests--capture-paths packet root)
                          (declare (ignore directory request-directory))
                          (client-protocol-tests--write-screen pathname)
                          (flet ((reply (id capture &rest fields)
                                   "Answer as a desktop would with ID and CAPTURE."
                                   (client-protocol-tests--raw-peer-call
                                    desktop (list* :captured :id id :capture capture fields)))
                                 (accepted-p (reply)
                                   "Return whether the server took REPLY."
                                   (getf (rest reply) :accepted-p))
                                 (unchanged-p ()
                                   "Return true while the pending capture is untouched."
                                   (let ((pending (client-protocol-tests--capture-pending
                                                   application identifier)))
                                     (and pending
                                          (null (client-capture-answer pending))))))
                            (test-assert
                             (and (not (accepted-p
                                        (client-protocol-tests--raw-peer-call
                                         other (list :captured :id 100 :capture identifier
                                                     :succeeded-p t
                                                     :pathname    (uiop:native-namestring pathname)))))
                                  (unchanged-p))
                             "another attachment cannot answer the capture")
                            (test-assert
                             (and (not (accepted-p
                                        (reply 101 identifier :succeeded-p t
                                               :pathname                   (uiop:native-namestring pathname)
                                               :metadata                   '(:broken))))
                                  (unchanged-p))
                             "malformed metadata is refused")
                            (test-assert
                             (and (not (accepted-p
                                        (reply 102 (make-identifier) :succeeded-p nil)))
                                  (unchanged-p))
                             "an unknown capture identifier is refused")
                            (test-assert
                             (and (not (accepted-p
                                        (reply 103 identifier :succeeded-p "yes"
                                               :pathname                   (uiop:native-namestring pathname))))
                                  (unchanged-p))
                             "a mismatched command and capture status is refused")
                            (test-assert
                             (accepted-p
                              (reply 104 identifier :succeeded-p t
                                     :pathname                   (uiop:native-namestring pathname)))
                             "the exact canonical screen.png is accepted")
                            (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                                         "the accepted image reaches preparation")
                            (test-assert
                             (not (accepted-p
                                   (reply 105 identifier :succeeded-p t
                                          :pathname                   (uiop:native-namestring pathname))))
                             "a replayed answer is refused")
                            (test-assert
                             (let ((pending (client-protocol-tests--capture-pending
                                             application identifier)))
                               (and pending
                                    (getf (client-capture-answer pending) :succeeded-p)))
                             "refused answers do not overwrite the accepted one")
                            (sb-thread:signal-semaphore release)
                            (test-assert (sb-thread:wait-on-semaphore done :timeout 10)
                                         "the capture completes")
                            (test-assert (and (eq (first outcome) ':ok)
                                              (typep (second outcome) 'image-attachment)
                                              (= 1 prepared))
                                         "exactly one image attachment is prepared")
                            (test-assert
                             (null (client-protocol-tests--capture-pending application identifier))
                             "the pending capture is cleared after success"))))
                   (join-thread thread)))))
         (sb-thread:signal-semaphore release))
       (client-protocol-tests--raw-peer-close other)
       (client-protocol-tests--raw-peer-close desktop))))
  nil)

(-> test-application-capture-rejects-untrusted-path () null)
(defun test-application-capture-rejects-untrusted-path ()
  "Test capture pathnames outside the exact negotiated request are refused before preparation.

Synthetic files outside the allowed request directory are never read, even
through traversal, a symlink, another request directory or another root."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((parent        (test-configuration-root (application-configuration application)))
            (root          (client-protocol-tests--capture-root parent))
            (second-root   (client-protocol-tests--capture-root
                            (merge-pathnames "second/" parent)))
            (artifact-root (merge-pathnames "capture-artifacts/" parent))
            (outside       (merge-pathnames "outside/" parent))
            (sentinel      (merge-pathnames "screen.png" outside))
            (original      #'image-input-prepare)
            (prepared      0)
            (desktop       (client-protocol-tests--raw-peer-open
                            record :name "capture-desktop"
                            :arguments   (list :captures-p   t
                                               :capture-root (uiop:native-namestring root)))))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'image-input-prepare
                         (lambda (source artifact-root)
                           (incf prepared)
                           (funcall original source artifact-root))))
             (lambda ()
               (client-protocol-tests--write-screen sentinel)
               (multiple-value-bind (thread done outcome)
                   (client-protocol-tests--start-capture application artifact-root)
                 (unwind-protect
                      (let ((packet (client-protocol-tests--raw-peer-await desktop ':capture)))
                        (multiple-value-bind (identifier directory request-directory pathname)
                            (client-protocol-tests--capture-paths packet root)
                          (declare (ignore pathname))
                          (let ((command-id 100))
                            (flet ((refuse (label candidate)
                                     "Send CANDIDATE as a successful capture and assert refusal."
                                     (let ((reply
                                             (client-protocol-tests--raw-peer-call
                                              desktop
                                              (list :captured :id (incf command-id)
                                                    :capture identifier :succeeded-p t
                                                    :pathname (uiop:native-namestring candidate)))))
                                       (test-assert
                                        (and (not (getf (rest reply) :accepted-p))
                                             (let ((pending
                                                     (client-protocol-tests--capture-pending
                                                      application identifier)))
                                               (and pending
                                                    (null (client-capture-answer pending))))
                                             (zerop prepared))
                                        label))))
                              (refuse "an absolute pathname outside the allowed root is refused"
                                      sentinel)
                              (refuse "a relative pathname is refused"
                                      (platform-pathname "screen.png"))
                              (refuse "traversal beneath the request is refused"
                                      (merge-pathnames
                                       "screen.png"
                                       (merge-pathnames
                                        (make-pathname :directory (list :relative :up "outside"))
                                        request-directory)))
                              (let ((wrong (client-protocol-tests--write-screen
                                            (merge-pathnames
                                             "screen.png"
                                             (merge-pathnames
                                              (make-pathname :directory (list :relative directory))
                                              (merge-pathnames "wrong/" root))))))
                                (refuse "a different request directory is refused" wrong))
                              (let ((other-root
                                      (client-protocol-tests--write-screen
                                       (merge-pathnames
                                        "screen.png"
                                        (merge-pathnames
                                         (make-pathname :directory (list :relative directory))
                                         second-root)))))
                                (refuse "a pathname under another root is refused" other-root))
                              (let ((link (merge-pathnames "screen.png" request-directory)))
                                (ensure-directories-exist link)
                                (sb-posix:symlink (uiop:native-namestring sentinel)
                                                  (uiop:native-namestring link))
                                (refuse "a symlink escaping the request is refused" link)
                                (platform-delete-file *platform* link))
                              (test-assert (zerop prepared)
                                           "no untrusted pathname reached image preparation")
                              (let ((link (merge-pathnames "screen.png" request-directory)))
                                (client-protocol-tests--write-screen link)
                                (test-assert
                                 (getf (rest (client-protocol-tests--raw-peer-call
                                              desktop
                                              (list :captured :id 199
                                                    :capture identifier :succeeded-p t
                                                    :pathname (uiop:native-namestring link))))
                                       :accepted-p)
                                 "the exact canonical screen.png is accepted")
                                (test-assert (sb-thread:wait-on-semaphore done :timeout 10)
                                             "the capture completes")
                                (test-assert (and (eq (first outcome) ':ok)
                                                  (typep (second outcome) 'image-attachment)
                                                  (= 1 prepared))
                                             "only the trusted image is prepared"))))))
                   (join-thread thread))))))
       (client-protocol-tests--raw-peer-close desktop))))
  nil)

(-> client-protocol-tests--capture-success
    (application &key (:record cons) (:root pathname) (:artifact-root pathname) (:name string))
    list)
(defun client-protocol-tests--capture-success
    (application &key record root artifact-root (name "capture-success"))
  "Capture one synthetic frame through a raw desktop NAME and return the release packet and answer."
  (let ((desktop (client-protocol-tests--raw-peer-open
                  record
                  :name      name
                  :arguments (list :captures-p   t
                                   :capture-root (uiop:native-namestring root)))))
    (unwind-protect
         (multiple-value-bind (thread done outcome)
             (client-protocol-tests--start-capture application artifact-root)
           (unwind-protect
                (let* ((packet     (client-protocol-tests--raw-peer-await desktop ':capture))
                       (identifier (getf (rest packet) :id))
                       (pathname   (nth-value 3 (client-protocol-tests--capture-paths packet root))))
                  (client-protocol-tests--write-screen pathname)
                  (client-protocol-tests--raw-peer-send
                   desktop (list :captured :id 1 :capture identifier :succeeded-p t
                                 :pathname (uiop:native-namestring pathname)))
                  (let ((release (client-protocol-tests--raw-peer-await desktop ':release-capture)))
                    (sb-thread:wait-on-semaphore done :timeout 10)
                    (list :identifier identifier
                          :release    release
                          :outcome    outcome
                          :pending    (client-protocol-tests--capture-pending
                                       application identifier))))
             (join-thread thread)))
      (client-protocol-tests--raw-peer-close desktop))))

(-> test-application-capture-lifecycle () null)
(defun test-application-capture-lifecycle ()
  "Test capture preparation, release, cancellation, failure, disconnect and timeout.

Success prepares exactly one image and releases the desktop. An injected
preparation failure, cancellation, disconnect and timeout all reject the
request normally or as an explicit error and clear the pending capture. An old
peer that never advertised capture remains a valid attachment."
  (client-protocol-tests--call
   (lambda (application record)
     (let* ((parent        (test-configuration-root (application-configuration application)))
            (root          (client-protocol-tests--capture-root parent))
            (artifact-root (merge-pathnames "capture-artifacts/" parent)))
       ;; Success: one prepared image, release after preparation, no pending capture.
       (let* ((result  (client-protocol-tests--capture-success
                        application :record record :root root
                        :artifact-root artifact-root))
              (release (getf result :release)))
         (test-assert (and (eq (first (getf result :outcome)) ':ok)
                           (typep (second (getf result :outcome)) 'image-attachment))
                      "a successful capture prepares exactly one image attachment")
         (test-assert (and release
                           (equal (getf (rest release) :id) (getf result :identifier)))
                      "release names the capture after success")
         (test-assert (null (getf result :pending))
                      "success clears the pending capture"))
       ;; Injected preparation failure still releases and clears.
       (let ((attempts 0))
         (test-call-with-function-replacements
          (list (list 'image-input-prepare
                      (lambda (&rest arguments)
                        (declare (ignore arguments))
                        (incf attempts)
                        (error "Injected capture preparation failure."))))
          (lambda ()
            (let* ((desktop (client-protocol-tests--raw-peer-open
                             record
                             :name      "capture-failing"
                             :arguments (list :captures-p   t
                                              :capture-root (uiop:native-namestring root)))))
              (unwind-protect
                   (multiple-value-bind (thread done outcome)
                       (client-protocol-tests--start-capture application artifact-root)
                     (unwind-protect
                          (let* ((packet     (client-protocol-tests--raw-peer-await desktop ':capture))
                                 (identifier (getf (rest packet) :id))
                                 (pathname   (nth-value 3
                                                        (client-protocol-tests--capture-paths
                                                         packet root))))
                            (client-protocol-tests--write-screen pathname)
                            (client-protocol-tests--raw-peer-send
                             desktop (list :captured :id 1 :capture identifier
                                           :succeeded-p t
                                           :pathname    (uiop:native-namestring pathname)))
                            (sb-thread:wait-on-semaphore done :timeout 10)
                            (test-assert (and (eq (first outcome) ':error)
                                              (search "Injected capture preparation failure"
                                                      (princ-to-string (second outcome)))
                                              (= 1 attempts))
                                         "an injected preparation failure reaches the caller")
                            (let ((release (client-protocol-tests--raw-peer-await
                                            desktop ':release-capture)))
                              (test-assert (and release
                                                (equal (getf (rest release) :id) identifier))
                                           "release follows a preparation failure"))
                            (test-assert
                             (null (client-protocol-tests--capture-pending
                                    application identifier))
                             "a preparation failure clears the pending capture"))
                        (join-thread thread)))
                (client-protocol-tests--raw-peer-close desktop))))))
       ;; Cancellation returns normal NIL, releases and clears.
       (let* ((desktop   (client-protocol-tests--raw-peer-open
                          record
                          :name      "capture-cancelled"
                          :arguments (list :captures-p   t
                                           :capture-root (uiop:native-namestring root))))
              (cancelled nil))
         (unwind-protect
              (multiple-value-bind (thread done outcome)
                  (client-protocol-tests--start-capture
                   application artifact-root :cancelled-p (lambda () cancelled))
                (unwind-protect
                     (let* ((packet     (client-protocol-tests--raw-peer-await desktop ':capture))
                            (identifier (getf (rest packet) :id)))
                       (setf cancelled t)
                       (sb-thread:wait-on-semaphore done :timeout 10)
                       (test-assert (and (eq (first outcome) ':ok)
                                         (null (second outcome)))
                                    "cancellation returns normal NIL without retry")
                       (let ((release (client-protocol-tests--raw-peer-await
                                       desktop ':release-capture)))
                         (test-assert (and release
                                           (equal (getf (rest release) :id) identifier))
                                      "cancellation releases the pending request"))
                       (test-assert
                        (null (client-protocol-tests--capture-pending application identifier))
                        "cancellation clears the pending capture"))
                  (join-thread thread)))
           (client-protocol-tests--raw-peer-close desktop)))
       ;; Disconnect clears the pending capture and reports the client left.
       (let ((desktop (client-protocol-tests--raw-peer-open
                       record
                       :name      "capture-disconnect"
                       :arguments (list :captures-p   t
                                        :capture-root (uiop:native-namestring root)))))
         (multiple-value-bind (thread done outcome)
             (client-protocol-tests--start-capture application artifact-root)
           (unwind-protect
                (let* ((packet     (client-protocol-tests--raw-peer-await desktop ':capture))
                       (identifier (getf (rest packet) :id)))
                  (client-protocol-tests--raw-peer-close desktop)
                  (sb-thread:wait-on-semaphore done :timeout 10)
                  (test-assert (and (eq (first outcome) ':error)
                                    (eq (tool-error-code (second outcome)) ':client-left))
                               "a leaving desktop is an explicit capture error")
                  (test-assert
                   (null (client-protocol-tests--capture-pending application identifier))
                   "a leaving desktop clears the pending capture"))
             (join-thread thread))))
       ;; Timeout clears the pending capture and reports no answer.
       (let ((desktop (client-protocol-tests--raw-peer-open
                       record
                       :name      "capture-timeout"
                       :arguments (list :captures-p   t
                                        :capture-root (uiop:native-namestring root)))))
         (unwind-protect
              (multiple-value-bind (thread done outcome)
                  (client-protocol-tests--start-capture application artifact-root :seconds 0)
                (unwind-protect
                     (progn
                       (sb-thread:wait-on-semaphore done :timeout 10)
                       (test-assert (and (eq (first outcome) ':error)
                                         (eq (tool-error-code (second outcome)) ':timeout))
                                    "a missing answer is an explicit timeout")
                       (test-assert (zerop (length (client-hub-captures
                                                    (application-client-hub application))))
                                    "a timeout clears the pending capture"))
                  (join-thread thread)))
           (client-protocol-tests--raw-peer-close desktop)))
       ;; An old peer without capture fields stays valid and is not capture-capable.
       (let ((legacy (world-terminal-client-connect record :name "legacy-capture")))
         (unwind-protect
              (let ((client (find "legacy-capture" (application-clients application)
                                  :key #'channel-client-name :test #'string=)))
                (test-assert (and client
                                  (not (channel-client-captures-p client))
                                  (not (attachment-captures-p
                                        (channel-client-attachment client))))
                             "an old peer handshake without capture fields remains valid"))
           (world-terminal-client-close legacy))))))
  nil)

(-> test-application-client-provider-readiness () null)
(defun test-application-client-provider-readiness ()
  "Test provider readiness is derived from stored credentials and local verification without provider calls."
  (provider-selection-tests--with-providers
   (lambda ()
     (multiple-value-bind (application root terminal tool)
         (application-operation-tests--application)
       (declare (ignore terminal tool))
       (unwind-protect
            (let* ((hub           (application-client-hub application))
                   (configuration (application-configuration application))
                   (refreshes     nil)
                   (constructed   nil)
                   (stored        nil))
              (flet ((status-for (model provider verified-age)
                       (setf (application-configuration application)
                             (configuration-copy configuration :model model :model-provider provider
                                                 :provider-validation-p nil))
                       (clrhash (client-hub-verified-models hub))
                       (when verified-age
                         (setf (gethash (list "selection-a" "shared") (client-hub-verified-models hub))
                               (- (get-universal-time) verified-age)))
                       (application-client--provider-readiness application)))
                (test-call-with-function-replacements
                 (list (list 'provider-credential-status
                             (lambda (configuration registration &key refresh-p)
                               (declare (ignore configuration))
                               (push refresh-p refreshes)
                               (if (and stored (equal (provider-registration-name registration) "selection-a"))
                                   ':available
                                   ':missing)))
                       (list 'provider-create
                             (lambda (&rest arguments)
                               (push arguments constructed)
                               nil)))
                 (lambda ()
                   (let ((missing-selection (status-for "absent" "selection-a" nil))
                         (missing-credential (status-for "shared" "selection-a" nil)))
                     (test-assert (and (eq (getf missing-selection :status) ':setup-needed)
                                       (eq (getf missing-credential :status) ':setup-needed)
                                       (stringp (getf missing-credential :reason)))
                                  "a missing selection or credential needs setup"))
                   (setf stored t)
                   (let ((old    (status-for "shared" "selection-a" 3601))
                         (never  (status-for "shared" "selection-a" nil))
                         (fresh  (status-for "shared" "selection-a" 3599)))
                     (test-assert (and (eq (getf old :status) ':stored-unverified)
                                       (eq (getf never :status) ':stored-unverified)
                                       (equal (getf old :reason)
                                              "Credentials stored. The next message will verify them."))
                                  "stored credentials without recent verification stay unverified")
                     (test-assert (eq (getf fresh :status) ':verified)
                                  "verification inside the hour is recent"))
                   (test-assert (and refreshes (notany #'identity refreshes))
                                "every credential lookup avoids refreshing")
                   (test-assert (null constructed)
                                "readiness never constructs a provider; provider-create is the only seam because readiness receives no provider instance")))))
         (terminal-ui-stop (application-ui application))
         (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))))
  nil)

(-> test-application-client-provider-readiness-unset-provider () null)
(defun test-application-client-provider-readiness-unset-provider ()
  "Test an unset model provider matches only a model ID that exactly one provider serves."
  (multiple-value-bind (application root terminal tool)
      (application-operation-tests--application)
    (declare (ignore terminal tool))
    (unwind-protect
         (let* ((model (config :model (application-configuration application)))
                (item  (lambda (provider &key verified-p)
                         (list :id model :provider provider :credential-stored-p t
                               :recently-verified-p verified-p))))
           (test-assert (equal (config :model-provider (application-configuration application)) "")
                        "the fixture leaves the model provider unset")
           (flet ((status-for (items)
                    (test-call-with-function-replacements
                     (list (list 'application-client-models (lambda (application)
                                                              (declare (ignore application))
                                                              (list :items items))))
                     (lambda ()
                       (getf (application-client--provider-readiness application) :status)))))
             (test-assert (eq (status-for (list (funcall item "alpha")
                                                (funcall item "beta" :verified-p t)))
                              ':setup-needed)
                          "duplicate unqualified IDs fail closed")
             (test-assert (eq (status-for (list (funcall item "alpha")))
                              ':stored-unverified)
                          "a uniquely served unqualified ID uses that provider's state")
             (test-assert (eq (status-for (list (funcall item "alpha" :verified-p t)))
                              ':verified)
                          "a uniquely served unqualified ID reports its verification")))
      (terminal-ui-stop (application-ui application))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)
