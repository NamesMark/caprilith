(in-package #:autolith)

;;;; -- Desktop Conversation View Tests --

(defvar *desktop-conversation-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(-> desktop-conversation-tests--subscription (&key (:snapshot list)) desktop-subscription)
(defun desktop-conversation-tests--subscription (&key (snapshot nil))
  "Return a desktop subscription whose projection carries SNAPSHOT."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (append (list :sequence 0)
                                      (copy-list snapshot)))
    (desktop-subscription-create nil projection :identifier "test-channel")))

(-> desktop-conversation-tests--make-view
    (desktop-subscription &key (:worker-function function)) desktop-conversation-view)
(defun desktop-conversation-tests--make-view
    (subscription &key (worker-function (lambda (function) (funcall function))))
  "Create a conversation view on the GTK thread with a deterministic worker."
  (let ((view (desktop-conversation-view-create subscription)))
    (setf (desktop-conversation-view-worker-function view) worker-function)
    view))

(-> desktop-conversation-tests--with-view
    (desktop-subscription function &key (:worker-function function)) null)
(defun desktop-conversation-tests--with-view (subscription function &key worker-function)
  "Run FUNCTION with a view during one presented-smoke window activation."
  (let ((failure nil))
    (setf *desktop-conversation-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function
                           (desktop-conversation-tests--make-view
                            subscription :worker-function
                            (or worker-function
                                (lambda (worker) (funcall worker)))))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-conversation-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-conversation-tests--record-submit (cons) function)
(defun desktop-conversation-tests--record-submit (calls)
  "Return a desktop-subscription-submit replacement that records into CALLS' cell."
  (lambda (subscription text &key source steer-p submission-id)
    (declare (ignore subscription steer-p))
    (push (list :text text :source source :submission-id submission-id) (first calls))
    submission-id))

(-> desktop-conversation-tests--check (t string) null)
(defun desktop-conversation-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-conversation-tests-checks*)
  nil)

(-> desktop-conversation-tests--emit-key
    (t &key (:key-value integer) (:key-code integer) (:state integer)) boolean)
(defun desktop-conversation-tests--emit-key
    (controller &key key-value key-code state)
  "Emit a real GTK key-pressed signal and return whether the handler took it."
  (let ((answer (cffi:foreign-alloc :int :count 1)))
    (unwind-protect
         (progn
           (setf (cffi:mem-ref answer :int) 0)
           (cffi:foreign-funcall-pointer-varargs
            (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
            ()
            (:pointer (gobject:object-pointer controller)
             :string  "key-pressed")
            :uint    key-value
            :uint    key-code
            :int     state
            :pointer answer)
           (plusp (cffi:mem-ref answer :int)))
      (cffi:foreign-free answer))))

(-> desktop-conversation-tests--click (t) null)
(defun desktop-conversation-tests--click (button)
  "Emit BUTTON's clicked signal through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer button) :string "clicked"))
  nil)

(-> desktop-conversation-tests--same-widget-p (t t) boolean)
(defun desktop-conversation-tests--same-widget-p (left right)
  "Return whether LEFT and RIGHT wrap the same GTK object."
  (and left right
       (sb-sys:sap= (gobject:object-pointer left)
                    (gobject:object-pointer right))))

(-> desktop-conversation-tests--history-row-count (desktop-conversation-view) integer)
(defun desktop-conversation-tests--history-row-count (view)
  "Return how many history rows VIEW currently shows."
  (let ((history (desktop-conversation-view-history-list view)))
    (loop for index from 0
          while (gtk:list-box-get-row-at-index history index)
          count t)))

(-> test-desktop-composer-enter-submits () null)
(defun test-desktop-composer-enter-submits ()
  "Enter submits trimmed text once; Shift+Enter inserts a newline instead."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer (desktop-conversation-view-composer-buffer view)))
            (setf (gtk:text-buffer-text buffer) "  hello  ")
            (desktop-conversation-tests--check (desktop-conversation-view--composer-key-pressed
                                                view +desktop-key-return+ 0)
                         "Enter is handled by the composer")
            (desktop-conversation-tests--check (eql 1 (length (first calls)))
                         "Enter sends exactly one submission")
            (desktop-conversation-tests--check (equal "hello" (getf (first (first calls)) :text))
                         "the submitted text is trimmed")
            (desktop-conversation-tests--check (eq :prompt (getf (first (first calls)) :source))
                         "an idle agent receives a prompt submission")
            (desktop-conversation-tests--check
             (non-empty-string-p (getf (first (first calls)) :submission-id))
             "a generated submission identifier is sent")
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (equal "" (gtk:text-buffer-text buffer))
                         "an admitted draft leaves the composer")
            (setf (gtk:text-buffer-text buffer) "hi")
            (desktop-conversation-tests--check (desktop-conversation-view--composer-key-pressed
                                                view +desktop-key-return+ +desktop-shift-mask+)
                         "Shift+Enter is handled by the composer")
            (desktop-conversation-tests--check (eql 1 (length (first calls)))
                         "Shift+Enter sends nothing")
            (desktop-conversation-tests--check (equal (format nil "hi~%") (gtk:text-buffer-text buffer))
                         "Shift+Enter inserts one newline"))))))
   nil))

(-> test-desktop-composer-send-button () null)
(defun test-desktop-composer-send-button ()
  "The explicit Send control submits through the same path as Enter."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (setf (gtk:text-buffer-text
                 (desktop-conversation-view-composer-buffer view))
                "  from send  ")
          (desktop-conversation-tests--click
           (desktop-conversation-view-send-button view))
          (desktop-conversation-tests--check
           (eql 1 (length (first calls)))
           "Send submits exactly one message")
          (desktop-conversation-tests--check
           (equal "from send" (getf (first (first calls)) :text))
           "Send submits the trimmed composer text")
          (desktop-conversation-tests--check
           (eq :prompt (getf (first (first calls)) :source))
           "Send uses the ordinary idle provenance")
          (desktop-conversation-tests--check
           (non-empty-string-p (getf (first (first calls)) :submission-id))
           "Send keeps a stable submission identifier")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check
           (equal "" (gtk:text-buffer-text
                      (desktop-conversation-view-composer-buffer view)))
           "Send clears the draft after admission"))))))
  nil)

(-> test-desktop-conversation-channels-toggle () null)
(defun test-desktop-conversation-channels-toggle ()
  "Channels start hidden and the compact navigation toggles them."
  (let ((subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the channel panel starts hidden")
       (desktop-conversation-tests--click
        (desktop-conversation-view-channels-toggle view))
       (desktop-conversation-tests--check
        (gtk:widget-visible-p
         (desktop-conversation-view-channel-panel view))
        "the Channels control reveals the channel panel")
       (desktop-conversation-tests--click
        (desktop-conversation-view-channels-toggle view))
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the Channels control hides the channel panel again"))))
  nil)

(-> test-desktop-composer-busy-submission () null)
(defun test-desktop-composer-busy-submission ()
  "A busy agent queues by default and steers only when explicitly chosen."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-submit
                 (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer     (desktop-conversation-view-composer-buffer view))
                (projection (desktop-subscription-projection subscription)))
            (setf (desktop-conversation-view-steer-p view) t)
            (setf (gtk:text-buffer-text buffer) "idle")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :prompt (getf (first (first calls)) :source))
                         "an idle agent ignores the steering choice")
            (desktop-conversation-tests--check (desktop-projection-apply
                                                projection (list :text :delta "thinking" :sequence 1))
                         "the projection becomes busy")
            (setf (desktop-conversation-view-steer-p view) nil)
            (setf (gtk:text-buffer-text buffer) "queued")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :queue (getf (first (first calls)) :source))
                         "a busy agent queues by default")
            (setf (desktop-conversation-view-steer-p view) t)
            (setf (gtk:text-buffer-text buffer) "steered")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :steering (getf (first (first calls)) :source))
                         "a busy agent steers only on an explicit choice"))))))
   nil))

(-> test-desktop-composer-disconnected-draft () null)
(defun test-desktop-composer-disconnected-draft ()
  "A disconnected submit keeps the exact draft and creates no identifier."
  (let ((subscription (desktop-conversation-tests--subscription
                       :snapshot '(:connection-state :disconnected)))
        (calls        (list nil))
        (identifiers  0)
        (draft        "  keep this draft  "))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              "unexpected"))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer (desktop-conversation-view-composer-buffer view)))
            (setf (gtk:text-buffer-text buffer) draft)
            (let ((before identifiers))
              (desktop-conversation-tests--check
               (null (desktop-conversation-view-submit view))
               "a disconnected submit returns no identifier")
              (desktop-conversation-tests--check
               (= before identifiers)
               "a disconnected submit creates no submission identifier")
              (desktop-conversation-tests--check
               (null (first calls))
               "a disconnected submit performs no network call")
              (desktop-conversation-tests--check
               (equal draft (gtk:text-buffer-text buffer))
               "a disconnected submit preserves the exact draft")))))))
   nil))

(-> desktop-conversation-tests--replacement
    (string &key (:conversation-id string)) desktop-subscription)
(defun desktop-conversation-tests--replacement
    (channel-id &key (conversation-id channel-id))
  "Return a replacement subscription attached to CHANNEL-ID's fresh projection."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (list :sequence           5
                                    :channel-id         channel-id
                                    :conversation-id    conversation-id
                                    :conversation-title channel-id))
    (desktop-subscription-create nil projection :identifier channel-id)))

(-> test-desktop-composer-new-chat () null)
(defun test-desktop-composer-new-chat ()
  "New chat opens with :NEW-P T and swaps channel state only after success."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (old-projection nil)
        (replacement    nil)
        (open-calls     nil)
        (switch-calls   nil))
    (setf old-projection (desktop-subscription-projection old-subscription)
          replacement    (desktop-conversation-tests--replacement
                          "new-channel" :conversation-id "new"))
    (test-call-with-function-replacements
     (list
      (list 'world-client-open
            (lambda (&rest arguments)
              (push (copy-list arguments) open-calls)
              (values "new-channel" nil)))
      (list 'desktop-subscription-switch
            (lambda (subscription channel-id projection)
              (declare (ignore subscription))
              (push (list :channel-id channel-id :projection projection)
                    switch-calls)
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (desktop-conversation-tests--check (null (desktop-conversation-view-new-chat view))
                       "New chat returns null")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check (getf (rest (first open-calls)) :new-p)
                       "New chat asks the world for a new channel")
          (desktop-conversation-tests--check (equal "new-channel" (getf (first switch-calls) :channel-id))
                       "New chat switches to the opened channel")
          (desktop-conversation-tests--check (not (eq old-projection
                                                   (getf (first switch-calls) :projection)))
                       "New chat switches onto a fresh projection")
          (desktop-conversation-tests--check (eq replacement
                                              (desktop-conversation-view-subscription view))
                       "New chat adopts the replacement subscription")
          (desktop-conversation-tests--check (equal "new"
                                              (getf (desktop-projection-state
                                                     (desktop-subscription-projection replacement))
                                                    :conversation-id))
                       "New chat presents the new conversation")))))
    (let ((failed-subscription
            (desktop-conversation-tests--subscription
             :snapshot '(:conversation-id "old" :conversation-title "Old"))))
      (test-call-with-function-replacements
       (list
        (list 'world-client-open
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error "the world refused a new channel")))
        (list 'desktop-subscription-switch
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error "New chat must not switch after a failed open"))))
       (lambda ()
         (desktop-conversation-tests--with-view
          failed-subscription
          (lambda (view)
            (desktop-conversation-view-new-chat view)
            (desktop-conversation-tests--check (eq failed-subscription
                                                (desktop-conversation-view-subscription view))
                         "a failed New chat keeps the old subscription")
            (desktop-conversation-tests--check (equal "old"
                                                (getf (desktop-projection-state
                                                       (desktop-conversation-view-projection view))
                                                      :conversation-id))
                         "a failed New chat preserves the old conversation"))))))
   nil))

(-> test-desktop-new-chat-never-starts-world () null)
(defun test-desktop-new-chat-never-starts-world ()
  "New Chat reports a missing world instead of starting one."
  (with-test-configuration (configuration)
    (let ((subscription
            (desktop-subscription-create
             configuration (desktop-projection-create)
             :identifier "no-world"))
          (status     nil)
          (launched-p nil))
      (let ((*world-startup-launch-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (setf launched-p t)
                (error 'world-terminal-error
                       :message   "Synthetic world launch attempted."
                       :operation ':spawn))))
        (test-call-with-function-replacements
         (list
          (list 'world-client-entry
                (lambda (candidate)
                  (declare (ignore candidate))
                  nil))
          (list 'desktop-conversation-view--set-status
                (lambda (view text)
                  (declare (ignore view))
                  (setf status text))))
         (lambda ()
           (desktop-conversation-tests--with-view
            subscription
            (lambda (view)
              (desktop-conversation-view-new-chat view)
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher view))))))
       (test-assert
        (equal status "No Autolith world is running. Start Autolith first.")
        "New Chat reports that no world is running")
       (test-assert (not launched-p)
                    "New Chat never attempts to start a world")
       (test-assert (null (world-client-entry configuration))
                    "the disposable world directory stays empty"))))
  nil)

(-> test-desktop-composer-main-loop-discipline () null)
(defun test-desktop-composer-main-loop-discipline ()
  "The composer callback only posts work; the network call runs on the worker."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (tasks        nil)
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              "submission-worker"))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (setf (desktop-conversation-view-worker-function view)
                (lambda (function) (push function tasks)))
          (setf (gtk:text-buffer-text
                 (desktop-conversation-view-composer-buffer view))
                "network")
          (desktop-conversation-tests--check (desktop-conversation-view--composer-key-pressed
                                              view +desktop-key-return+ 0)
                       "Enter is handled")
          (desktop-conversation-tests--check (null (first calls))
                       "the GTK callback performs no network call")
          (desktop-conversation-tests--check (eql 1 (length tasks))
                       "the GTK callback posts exactly one worker task")
          (desktop-conversation-tests--check (plusp identifiers)
                       "a submission identifier is generated")
          (funcall (first tasks))
          (desktop-conversation-tests--check (eql 1 (length (first calls)))
                       "the worker performs the network call exactly once")))))
   nil))

(-> test-desktop-conversation-dispatcher-orders-updates () null)
(defun test-desktop-conversation-dispatcher-orders-updates ()
  "The main-loop dispatcher is FIFO and schedules exactly one drain."
  (let* ((scheduled  0)
         (log        nil)
         (dispatcher (desktop-main-loop-dispatcher-create
                      :schedule-function
                      (lambda (dispatcher)
                        (declare (ignore dispatcher))
                        (incf scheduled)))))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :reset log)))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :event log)))
    (test-assert (eql 1 scheduled)
                 "the first post schedules one drain")
    (test-assert (null log)
                 "posting does not run callbacks immediately")
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:reset :event) (reverse log))
                 "the dispatcher preserves post order")
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :next log)))
    (test-assert (eql 2 scheduled)
                 "a later post schedules a new drain"))
  nil)

(-> test-desktop-composer-gtk-key-delivery () null)
(defun test-desktop-composer-gtk-key-delivery ()
  "Return and Shift+Return arrive through the capture-phase GTK controller."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((controller (desktop-conversation-view-key-controller view))
                (buffer     (desktop-conversation-view-composer-buffer view)))
            (desktop-conversation-tests--check
             (eql gtk:+propagation-phase-capture+
                  (gtk:event-controller-propagation-phase controller))
             "the composer controller runs in the capture phase")
            (setf (gtk:text-buffer-text buffer) "hi")
            (desktop-conversation-tests--check
             (desktop-conversation-tests--emit-key
              controller :key-value +desktop-key-return+ :key-code 0
              :state +desktop-shift-mask+)
             "Shift+Return reaches the GTK handler")
            (desktop-conversation-tests--check
             (equal (format nil "hi~%") (gtk:text-buffer-text buffer))
             "Shift+Return inserts exactly one newline")
            (desktop-conversation-tests--check (null (first calls))
                                               "Shift+Return sends nothing")
            (setf (gtk:text-buffer-text buffer) "  hello  ")
            (desktop-conversation-tests--check
             (desktop-conversation-tests--emit-key
              controller :key-value +desktop-key-return+ :key-code 0 :state 0)
             "Return reaches the GTK handler")
            (desktop-conversation-tests--check
             (eql 1 (length (first calls)))
             "Return sends exactly one submission")
            (desktop-conversation-tests--check
             (equal "hello" (getf (first (first calls)) :text))
             "the GTK-delivered submission is trimmed")
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check
             (equal "" (gtk:text-buffer-text buffer))
             "the GTK-delivered submission clears the draft"))))))
   nil))

(-> test-desktop-conversation-render-cache () null)
(defun test-desktop-conversation-render-cache ()
  "Streaming and unchanged events keep history rows; records rebuild them."
  (let ((subscription (desktop-conversation-tests--subscription
                       :snapshot '(:messages ((:role :user :text "hello"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (history    (desktop-conversation-view-history-list view))
              (row        (gtk:widget-first-child history))
              (before     (desktop-conversation-tests--history-row-count view)))
         (desktop-conversation-tests--check
          (eql 1 before)
          "the initial message renders one row")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :text :delta "stream" :sequence 1))
          "a streaming event applies")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (desktop-conversation-tests--same-widget-p
           row (gtk:widget-first-child history))
          "streaming does not rebuild history rows")
         (desktop-conversation-tests--check
          (equal "stream"
                 (gtk:label-label
                  (desktop-conversation-view-streaming-label view)))
          "streaming updates its own label")
         (desktop-conversation-tests--check
          (eql before (desktop-conversation-tests--history-row-count view))
          "streaming keeps the rendered messages")
         (desktop-conversation-tests--check
          (null (desktop-projection-apply
                 projection (list :text :delta "old" :sequence 1)))
          "an unchanged event is rejected")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (desktop-conversation-tests--same-widget-p
           row (gtk:widget-first-child history))
          "an unchanged projection skips history rebuilding")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :record   :record
                            (list :message :seq 2 :time 102
                                  :role :assistant :content "world")
                            :sequence 2))
          "a new record applies")
         (desktop-conversation-view--render view)
         (let ((first  (gtk:list-box-get-row-at-index history 0))
               (second (gtk:list-box-get-row-at-index history 1)))
           (desktop-conversation-tests--check
            (and first second
                 (not (desktop-conversation-tests--same-widget-p first second)))
            "changed messages render two distinct rows"))
         (desktop-conversation-tests--check
          (eql 2 (desktop-conversation-tests--history-row-count view))
          "both messages remain rendered")))))
  nil)

(-> test-desktop-conversation-streaming-cleared () null)
(defun test-desktop-conversation-streaming-cleared ()
  "A completed turn hides its streaming label after the durable answer arrives."
  (let* ((subscription (desktop-conversation-tests--subscription))
         (answer
           (json-encode
            (json-object
             "type" "message" "role" "assistant"
             "content" (vector (json-object "type" "output_text"
                                            "text" "The answer"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (label      (desktop-conversation-view-streaming-label view)))
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :text :delta "The answer" :sequence 1))
          "assistant text streams")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (equal "The answer" (gtk:label-label label))
          "the streamed answer is visible during the turn")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection
           (list :record   :record
                 (list :provider-item :seq 2 :time 102 :wire-json answer)
                 :sequence 2))
          "the durable answer arrives")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :work-finished :kind :turn :idle-p t
                            :sequence 3))
          "the turn finishes")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (equal "" (gtk:label-label label))
          "the streaming label is cleared after completion")
         (desktop-conversation-tests--check
          (not (gtk:widget-visible-p label))
          "the cleared streaming label is hidden")
         (desktop-conversation-tests--check
          (eql 1 (desktop-conversation-tests--history-row-count view))
          "the answer appears exactly once in history")))))
  nil)

(-> test-desktop-composer-new-chat-button () null)
(defun test-desktop-composer-new-chat-button ()
  "The visible New chat button posts the worker path and adopts on success."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (replacement  (desktop-conversation-tests--replacement
                       "new-channel" :conversation-id "new"))
        (open-calls   nil)
        (switch-calls nil)
        (tasks        nil))
    (test-call-with-function-replacements
     (list
      (list 'world-client-open
            (lambda (&rest arguments)
              (push (copy-list arguments) open-calls)
              (values "new-channel" nil)))
      (list 'desktop-subscription-switch
            (lambda (subscription channel-id projection)
              (declare (ignore subscription))
              (push (list :channel-id channel-id :projection projection)
                    switch-calls)
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (setf (desktop-conversation-view-worker-function view)
                (lambda (function) (push function tasks)))
          (desktop-conversation-tests--click
           (desktop-conversation-view-new-chat-button view))
          (desktop-conversation-tests--check
           (eql 1 (length tasks))
           "the visible New chat button posts one worker task")
          (desktop-conversation-tests--check
           (null open-calls)
           "the New chat click performs no network call on the GTK thread")
          (funcall (first tasks))
          (desktop-conversation-tests--check
           (getf (rest (first open-calls)) :new-p)
           "the New chat worker opens a new channel")
          (desktop-conversation-tests--check
           (equal "new-channel" (getf (first switch-calls) :channel-id))
           "the New chat worker switches to the opened channel")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check
           (eq replacement (desktop-conversation-view-subscription view))
           "the New chat success adopts the replacement subscription"))))))
  nil)

(-> test-desktop-conversation-avatar-adoption () null)
(defun test-desktop-conversation-avatar-adoption ()
  "Avatar state follows the adopted projection and its ordinary rendering."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (replacement
          (desktop-conversation-tests--replacement
           "new-channel" :conversation-id "new")))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (&rest arguments)
              (declare (ignore arguments))
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (let ((avatar (desktop-avatar-create :reduced-motion-p t)))
            (unwind-protect
                 (progn
                   (desktop-conversation-view-set-avatar view avatar)
                   (desktop-conversation-tests--check
                    (eq avatar (desktop-conversation-view-avatar view))
                    "the view owns the attached avatar")
                   (desktop-conversation-tests--check
                    (eq (desktop-avatar-state avatar) :idle)
                    "the initial view projection selects the idle avatar")
                   (let ((projection
                           (desktop-subscription-projection old-subscription)))
                     (desktop-projection-apply
                      projection
                      (list :status :status :thinking :sequence 1))
                     (funcall (desktop-subscription-dispatch-event old-subscription)
                              (lambda () nil))
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher view))
                     (desktop-conversation-tests--check
                      (eq (desktop-avatar-state avatar) :thinking)
                      "the initial subscription renders its avatar state"))
                   (desktop-conversation-view-select-channel view "new-channel")
                   (desktop-main-loop-dispatcher-drain
                    (desktop-conversation-view-dispatcher view))
                   (desktop-conversation-tests--check
                    (eq replacement (desktop-conversation-view-subscription view))
                    "channel selection adopts the replacement subscription")
                   (desktop-conversation-tests--check
                    (eq (desktop-avatar-state avatar) :idle)
                    "adoption renders the replacement projection's avatar")
                   (let ((projection
                           (desktop-subscription-projection replacement)))
                     (desktop-projection-apply
                      projection
                      (list :status :status :error :sequence 6))
                     (desktop-projection-apply
                      projection
                      (list :record   :record
                            (list :message :seq 7 :time 107
                                  :role :assistant :content "new world")
                            :sequence 7))
                     (funcall (desktop-subscription-dispatch-event replacement)
                              (lambda () nil))
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher view))
                     (desktop-conversation-tests--check
                      (eq (desktop-avatar-state avatar) :error)
                      "the adopted subscription still updates the avatar")
                     (desktop-conversation-tests--check
                      (eql 1 (desktop-conversation-tests--history-row-count view))
                      "the adopted subscription still renders history")
                     (desktop-conversation-tests--check
                      (let ((row (gtk:list-box-get-row-at-index
                                  (desktop-conversation-view-history-list view)
                                  0)))
                        (and row (gtk:widget-first-child row)))
                      "the adopted subscription renders its new message")))
              (desktop-avatar-destroy avatar))))))))
  nil)

(-> test-desktop-conversation-view-widgets () null)
(defun test-desktop-conversation-view-widgets ()
  "The view provides named channel, history, streaming, and composer widgets."
  (let ((subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (desktop-conversation-tests--check (equal "desktop-conversation-view"
                                           (gtk:widget-name
                                            (desktop-conversation-view-widget view)))
                    "the view names its root widget")
       (desktop-conversation-tests--check (equal "desktop-channel-list"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channel-list view)))
                    "the channel list is present")
       (desktop-conversation-tests--check (equal "desktop-history-list"
                                           (gtk:widget-name
                                            (desktop-conversation-view-history-list view)))
                    "the history list is present")
       (desktop-conversation-tests--check (equal "desktop-streaming-text"
                                           (gtk:widget-name
                                            (desktop-conversation-view-streaming-label view)))
                    "the streaming text is present")
       (desktop-conversation-tests--check (equal "desktop-composer"
                                           (gtk:widget-name
                                            (desktop-conversation-view-composer view)))
                    "the composer is present")
       (desktop-conversation-tests--check (equal "desktop-send"
                                           (gtk:widget-name
                                            (desktop-conversation-view-send-button view)))
                    "the Send control is present")
       (desktop-conversation-tests--check (equal "desktop-channels-toggle"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channels-toggle view)))
                    "the compact Channels control is present")
       (desktop-conversation-tests--check (equal "desktop-channel-panel"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channel-panel view)))
                    "the channel panel is present")
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the channel panel starts hidden")
       (desktop-conversation-tests--check (equal "desktop-conversation-nav"
                                           (gtk:widget-name
                                            (desktop-conversation-view-navigation view)))
                    "the compact chat navigation is present"))))
  nil)
