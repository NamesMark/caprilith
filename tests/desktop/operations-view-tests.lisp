(in-package #:autolith)

;;;; -- Desktop Operations View Tests --

(defvar *desktop-operations-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(defvar *desktop-operations-tests-read-evaluated-p* nil
  "Whether literal argument reading evaluated reader code.")

(-> desktop-operations-tests--subscription
    (&key (:snapshot list) (:identifier string)) desktop-subscription)
(defun desktop-operations-tests--subscription
    (&key (snapshot nil) (identifier "operations-test"))
  "Return a desktop subscription whose projection carries SNAPSHOT."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (append (list :sequence 0)
                                      (copy-list snapshot)))
    (desktop-subscription-create nil projection :identifier identifier)))

(-> desktop-operations-tests--with-view
    (desktop-subscription function &key (:worker-function function)) null)
(defun desktop-operations-tests--with-view (subscription function &key worker-function)
  "Run FUNCTION with an operations view during one presented-smoke activation."
  (let ((failure nil))
    (setf *desktop-operations-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (let ((view (desktop-operations-view-create subscription)))
                    (setf (desktop-operations-view-worker-function view)
                          (or worker-function
                              (lambda (worker) (funcall worker))))
                    (funcall function view))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-operations-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-operations-tests--with-pair
    (desktop-subscription function &key (:worker-function function)
                                      (:operations-worker-function function)) null)
(defun desktop-operations-tests--with-pair
    (subscription function &key worker-function operations-worker-function)
  "Run FUNCTION with a conversation and operations view during one smoke activation."
  (let ((failure nil))
    (setf *desktop-operations-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (let* ((conversation-worker
                           (or worker-function
                               (lambda (worker) (funcall worker))))
                         (operations-worker
                           (or operations-worker-function
                               conversation-worker))
                         (conversation (desktop-conversation-view-create subscription))
                         (operations   (desktop-operations-view-create subscription)))
                    (setf (desktop-conversation-view-worker-function conversation)
                          conversation-worker
                          (desktop-operations-view-worker-function operations)
                          operations-worker)
                    (desktop-conversation-view-set-operations-view
                     conversation operations)
                    (funcall function conversation operations))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-operations-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-operations-tests--check (t string) null)
(defun desktop-operations-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-operations-tests-checks*)
  nil)

(-> desktop-operations-tests--list-box-count (t) integer)
(defun desktop-operations-tests--list-box-count (list-box)
  "Return how many rows LIST-BOX currently shows."
  (loop for index from 0
        while (gtk:list-box-get-row-at-index list-box index)
        count t))

(-> desktop-operations-tests--drain (desktop-operations-view) null)
(defun desktop-operations-tests--drain (view)
  "Run VIEW's queued main-loop work."
  (desktop-main-loop-dispatcher-drain
   (desktop-operations-view-dispatcher view))
  nil)

(-> desktop-operations-tests--named (t string string) t)
(defun desktop-operations-tests--named (widget name class)
  "Return WIDGET's descendant named NAME as a CLASS typed wrapper."
  (desktop-widget-as (desktop-widget-find-by-name widget name) class))

(-> desktop-operations-tests--click (t) null)
(defun desktop-operations-tests--click (button)
  "Emit BUTTON's clicked signal through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer button) :string "clicked"))
  nil)

(-> desktop-operations-tests--child-count (t) integer)
(defun desktop-operations-tests--child-count (widget)
  "Return how many direct children WIDGET owns."
  (loop for child = (gtk:widget-first-child widget)
        then (gtk:widget-next-sibling child)
        while child
        count t))

(-> desktop-operations-tests--same-widget-p (t t) boolean)
(defun desktop-operations-tests--same-widget-p (left right)
  "Return whether LEFT and RIGHT wrap the same GTK object."
  (and left right
       (sb-sys:sap= (gobject:object-pointer left)
                    (gobject:object-pointer right))))

(-> desktop-operations-tests--ancestor-p (t t) boolean)
(defun desktop-operations-tests--ancestor-p (ancestor widget)
  "Return whether ANCESTOR is WIDGET itself or one of its GTK parents."
  (loop for current = widget then (gtk:widget-parent current)
        while current
        thereis (desktop-operations-tests--same-widget-p ancestor current)))

(-> desktop-operations-tests--with-direct-pages
    (desktop-subscription function) null)
(defun desktop-operations-tests--with-direct-pages (subscription function)
  "Compose the real desktop objects under the intentional named-lookup failure."
  (let ((avatar nil))
    (setf *desktop-operations-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (unwind-protect
                   (test-call-with-function-replacements
                    (list
                     (list 'desktop-widget-find-by-name
                           (lambda (widget name)
                             (declare (ignore widget))
                             (error "Intentional desktop-widget-find-by-name use while operations pages are composed: ~A"
                                    name))))
                    (lambda ()
                      (setf avatar
                            (desktop-avatar-create :reduced-motion-p t))
                      (let* ((conversation
                               (desktop-conversation-view-create subscription))
                             (operations
                               (desktop-operations-view-create subscription))
                             (shell
                               (desktop-shell-create
                                :avatar            avatar
                                :conversation-view conversation
                                :operations-view   operations)))
                        (funcall function shell conversation operations))))
                (gtk:window-close window)))))
      (desktop-application-run :smoke-test-p t))
    (when avatar
      (desktop-avatar-destroy avatar))
    (dolist (entry (nreverse *desktop-operations-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-operations-tests--with-capability-window
    (desktop-subscription function) null)
(defun desktop-operations-tests--with-capability-window (subscription function)
  "Run FUNCTION with a conversation view and its transient parent window."
  (let ((failure nil))
    (setf *desktop-operations-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function
                           (desktop-conversation-view-create subscription)
                           window)
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-operations-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> test-desktop-approval-answer () null)
(defun test-desktop-approval-answer ()
  "Only a server-offered value is sent once for the matching approval."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :pending-approval
                 (list :id "approval-1" :kind :command :title "Run command"
                       :entry   "make test"
                       :options (list (list :value "allow" :description "Allow")
                                      (list :value "deny" :description "Deny"))))))
        (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription))
              (push (cons command arguments) calls)
              (list :accepted-p t))))
     (lambda ()
       (desktop-operations-tests--with-view
        subscription
        (lambda (view)
          (desktop-operations-tests--check
           (eql 2 (desktop-operations-tests--list-box-count
                   (desktop-operations-view-approval-options view)))
           "every server-offered option is rendered")
          (desktop-operations-view-answer view "approval-1" "allow")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '((:answer :approval "approval-1" :value "allow"))
                  (reverse calls))
           "the first offered answer is sent with its approval identifier")
          (desktop-operations-view-answer view "approval-1" "deny")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (eql 1 (length calls))
           "a repeated click on the same approval sends nothing")
          (desktop-operations-view-answer view "approval-1" "delete")
          (desktop-operations-view-answer view "approval-9" "allow")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (eql 1 (length calls))
           "an unoffered value and an unknown approval send nothing")
          (desktop-operations-tests--check
           (equal "approval-1"
                  (desktop-operations-view-answered-approval-id view))
           "the answered approval stays recorded locally")))))
   nil))

(-> test-desktop-operations-approval-detached () null)
(defun test-desktop-operations-approval-detached ()
  "The approval container exists but is no longer part of the operations page."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :pending-approval
                 (list :id "approval-1" :kind :command :title "Run command"
                       :entry   "make test"
                       :options (list (list :value "allow" :description "Allow")
                                      (list :value "deny" :description "Deny")))))))
    (desktop-operations-tests--with-view
     subscription
     (lambda (view)
       (desktop-operations-tests--check
        (equal "desktop-approval-panel"
               (gtk:widget-name (desktop-operations-view-approval-widget view)))
        "the operations view owns one approval container")
       (desktop-operations-tests--check
        (null (gtk:widget-parent
               (desktop-operations-view-approval-widget view)))
        "the approval container is not attached to the operations widget")
       (desktop-operations-tests--check
        (eql 2 (desktop-operations-tests--list-box-count
                (desktop-operations-view-approval-options view)))
        "the detached approval container still renders its options")
       (desktop-operations-tests--check
        (search "Approval required"
                (gtk:label-label (desktop-operations-view-approval-title view)))
        "the detached approval title still renders"))))
  nil)

(-> test-desktop-approval-reconnect () null)
(defun test-desktop-approval-reconnect ()
  "A fresh approval snapshot replaces stale local pending state before rendering."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :pending-approval
                 (list :id "approval-1" :kind :command :title "Old"
                       :entry   "old command"
                       :options '("allow" "deny")))))
        (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription))
              (push (cons command arguments) calls)
              (list :accepted-p t))))
     (lambda ()
       (desktop-operations-tests--with-view
        subscription
        (lambda (view)
          (desktop-operations-view-answer view "approval-1" "allow")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal "approval-1"
                  (desktop-operations-view-answered-approval-id view))
           "the stale approval is answered locally")
          (desktop-projection-reset
           (desktop-subscription-projection subscription)
           (list :sequence 5
                 :pending-approval
                 (list :id "approval-2" :kind :command :title "New"
                       :entry   "new command"
                       :options (list (list :value "approve" :description "Approve")
                                      (list :value "refuse" :description "Refuse")))))
          (desktop-operations-view--render view)
          (desktop-operations-tests--check
           (equal "approval-2"
                  (desktop-operations-view-last-approval-id view))
           "the fresh snapshot is rendered before any new answer")
          (desktop-operations-tests--check
           (null (desktop-operations-view-answered-approval-id view))
           "reconnect clears the stale answered marker")
          (desktop-operations-tests--check
           (eql 2 (desktop-operations-tests--list-box-count
                   (desktop-operations-view-approval-options view)))
           "the fresh options are rendered")
          (desktop-operations-tests--check
           (equal '("Approve" "Refuse")
                  (desktop-operations-view-approval-labels view))
           "the fresh option descriptions are shown")
          (desktop-operations-view-answer view "approval-1" "allow")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (eql 1 (length calls))
           "the stale approval cannot be answered after reconnect")
          (desktop-operations-view-answer view "approval-2" "approve")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '((:answer :approval "approval-1" :value "allow")
                    (:answer :approval "approval-2" :value "approve"))
                  (reverse calls))
           "the fresh approval accepts exactly one offered answer")))))
   nil))

(-> test-desktop-job-controls () null)
(defun test-desktop-job-controls ()
  "Jobs open, page, send, and cancel through native calls and retain selection on failure."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :jobs
                 (list :items
                       (list (list :id "job-1" :state :running :role :tool
                                   :activity "build")
                             (list :id "job-2" :state :queued :role :tool
                                   :activity "test"))))))
        (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription))
              (push (cons command arguments) calls)
              (when (and (eq command :job)
                         (equal (first arguments) "job-2"))
                (error "The second job is unavailable."))
              (when (and (member command '(:job-send :job-cancel))
                         (equal (first arguments) "job-2"))
                (error "The second job is unavailable."))
              (list :result
                    (list :outcome :ok
                          :value
                          (case command
                            (:job
                             (list :id (first arguments) :state :running))
                            (:job-transcript
                             (if (zerop (getf (rest arguments) :offset))
                                 (list :content "first page" :offset 0
                                       :next-offset 10 :total 20 :complete nil)
                                 (list :content "second page" :offset 10
                                       :next-offset 20 :total 20 :complete t)))
                            (:job-send
                             (list :accepted t :reason nil))
                            (:job-cancel
                             (list :accepted t :descendant-ids nil))
                            (otherwise
                             nil)))))))
     (lambda ()
       (desktop-operations-tests--with-view
        subscription
        (lambda (view)
          (desktop-operations-view-open-job view "job-1")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal "job-1" (desktop-operations-view-selected-job-id view))
           "opening a job selects it")
          (desktop-operations-tests--check
           (equal "first page"
                  (gtk:label-label
                   (desktop-operations-view-transcript-label view)))
           "the first bounded transcript page is shown")
          (desktop-operations-tests--check
           (equal '((:job "job-1")
                    (:job-transcript "job-1" :output :text :offset 0 :limit 4096))
                  (reverse calls))
           "open issues the job query and one bounded transcript page")
          (desktop-operations-view--load-more-transcript view)
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '(:job-transcript "job-1" :output :text :offset 10 :limit 4096)
                  (first calls))
           "the next page starts at the advertised offset")
          (desktop-operations-tests--check
           (equal "first pagesecond page"
                  (gtk:label-label
                   (desktop-operations-view-transcript-label view)))
           "the next page appends to the open transcript")
          (desktop-operations-view-open-job view "job-2")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal "job-1" (desktop-operations-view-selected-job-id view))
           "a failed open retains the selected job")
          (desktop-operations-tests--check
           (search "unavailable"
                   (gtk:label-label
                    (desktop-operations-view-status-label view)))
           "a failed open shows its error")
          (desktop-operations-view-job-send view "job-1" "continue")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '(:job-send "job-1" "continue") (first calls))
           "job input is sent to the selected job")
          (desktop-operations-view-job-cancel view "job-1")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '(:job-cancel "job-1") (first calls))
           "job cancellation names the selected job")
          (desktop-operations-view-job-send view "job-2" "lost")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal "job-1" (desktop-operations-view-selected-job-id view))
           "a failed send retains the selected job")))))
   nil))

(-> test-desktop-settings-round-trip () null)
(defun test-desktop-settings-round-trip ()
  "Advertised model and permission values round-trip without credentials."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :settings
                 (list :items
                       (list (list :name :model :label "Model" :type "choice"
                                   :options nil :value "model-a"
                                   :adjustable-p t)
                             (list :name         :permission-mode
                                   :label "Saved permission mode" :type "choice"
                                   :options '(:ask :auto) :value :ask
                                   :adjustable-p t)))
                 :models
                 (list :items
                       (list (list :id "model-a" :provider "alpha"
                                   :credential-stored-p t :context-window 1000)
                             (list :id "model-b" :provider "beta"
                                   :credential-stored-p nil :context-window 2000))))))
        (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription))
              (push (cons command arguments) calls)
              (list :result
                    (list :outcome :ok
                          :value   (list :name  (first arguments)
                                         :value (second arguments)))))))
     (lambda ()
       (desktop-operations-tests--with-view
        subscription
        (lambda (view)
          (desktop-operations-tests--check
           (equal '("model-a (alpha) [current]" "model-b (beta)")
                  (desktop-operations-view-model-labels view))
           "models use only advertised identifiers and providers")
          (desktop-operations-tests--check
           (equal '("Ask [current]" "Auto")
                  (desktop-operations-view-permission-labels view))
           "permission controls use the advertised options")
          (desktop-operations-tests--check
           (notany (lambda (label)
                     (or (search "credential" label :test #'char-equal)
                         (search "stored" label :test #'char-equal)))
                   (append
                    (desktop-operations-view-model-labels view)
                    (desktop-operations-view-permission-labels view)))
           "credential descriptors are not rendered")
          (desktop-operations-view-set-setting view :permission-mode :auto)
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '(:set-setting :permission-mode :auto) (first calls))
           "the advertised permission value round-trips")
          (desktop-operations-view-set-setting view :model "model-b")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (equal '(:set-setting :model "model-b") (first calls))
           "the advertised model identifier round-trips")
          (desktop-operations-tests--check
           (equal '("model-a (alpha)" "model-b (beta) [current]")
                  (desktop-operations-view-model-labels view))
           "the model change is reflected in the control")
          (desktop-operations-view-set-setting view :permission-mode :full-access)
          (desktop-operations-view-set-setting view :model "model-c")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (eql 2 (length calls))
           "unadvertised setting values send nothing")
          (desktop-operations-tests--check
           (every (lambda (call) (eq :set-setting (first call))) calls)
           "the view requests no credential operation")
          (let ((avatar (desktop-avatar-create :reduced-motion-p nil)))
            (unwind-protect
                 (progn
                   (desktop-operations-view-set-avatar view avatar)
                   (desktop-operations-tests--check
                    (null (desktop-avatar-reduced-motion-p avatar))
                    "the avatar starts with motion enabled")
                   (desktop-operations-view--toggle-reduced-motion view)
                   (desktop-operations-tests--check
                    (desktop-avatar-reduced-motion-p avatar)
                    "the local control enables reduced motion")
                   (desktop-operations-view--toggle-reduced-motion view)
                   (desktop-operations-tests--check
                    (null (desktop-avatar-reduced-motion-p avatar))
                    "the local control disables reduced motion again")
                   (desktop-operations-tests--check
                    (eql 2 (length calls))
                    "reduced motion stays local"))
              (desktop-avatar-destroy avatar)))))))
   nil))

(-> test-desktop-operations-main-loop-discipline () null)
(defun test-desktop-operations-main-loop-discipline ()
  "Every native call runs on a worker and its result returns through dispatch."
  (let ((subscription
          (desktop-operations-tests--subscription
           :snapshot
           (list :pending-approval
                 (list :id "approval-1" :kind :command :title "Run"
                       :entry "make test" :options '("allow" "deny"))
                 :jobs   (list :items (list (list :id "job-1" :state :running)))
                 :settings
                 (list :items
                       (list (list :name :permission-mode :type "choice"
                                   :options '(:ask :auto) :value :ask
                                   :adjustable-p t)))
                 :models (list :items (list (list :id      "model-a"
                                                 :provider "alpha"))))))
        (calls         nil)
        (tasks         nil)
        (status-before nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription))
              (push (cons command arguments) calls)
              (cond
                ((eq command :answer)
                 (list :accepted-p t))
                (t
                 (list :result
                       (list :outcome :ok
                             :value
                             (case command
                               (:job
                                (list :id "job-1" :state :running))
                               (:job-transcript
                                (list :content "transcript" :offset 0
                                      :next-offset 10 :total 10 :complete t))
                               (:job-send
                                (list :accepted t :reason nil))
                               (:job-cancel
                                (list :accepted t :descendant-ids nil))
                               (:set-setting
                                (list :name  (first arguments)
                                      :value (second arguments)))
                               (otherwise
                                nil)))))))))
     (lambda ()
       (desktop-operations-tests--with-view
        subscription
        (lambda (view)
          (setf (desktop-operations-view-worker-function view)
                (lambda (function) (push function tasks)))
          (desktop-operations-view-answer view "approval-1" "allow")
          (desktop-operations-view-open-job view "job-1")
          (desktop-operations-view-job-send view "job-1" "input")
          (desktop-operations-view-job-cancel view "job-1")
          (desktop-operations-view-set-setting view :permission-mode :auto)
          (desktop-operations-tests--check
           (null calls)
           "the GTK callbacks perform no native call")
          (desktop-operations-tests--check
           (eql 5 (length tasks))
           "each control posts exactly one worker task")
          (setf status-before
                (gtk:label-label (desktop-operations-view-status-label view)))
          (dolist (task (reverse tasks))
            (funcall task))
          (desktop-operations-tests--check
           (eql 6 (length calls))
           "the worker tasks perform the native calls")
          (desktop-operations-tests--check
           (equal status-before
                  (gtk:label-label (desktop-operations-view-status-label view)))
           "worker results wait for the frontend dispatcher")
          (desktop-operations-tests--drain view)
          (desktop-operations-tests--check
           (not (equal status-before
                       (gtk:label-label
                        (desktop-operations-view-status-label view))))
           "responses return through the FIFO dispatcher")
          (desktop-operations-tests--check
           (equal "transcript"
                  (gtk:label-label
                   (desktop-operations-view-transcript-label view)))
           "the dispatched job transcript reaches its widget")))))
   nil))

(-> test-desktop-operations-adoption () null)
(defun test-desktop-operations-adoption ()
  "Channel adoption rebinds the operations view and routes its work to the replacement."
  (let* ((old-subscription
           (desktop-operations-tests--subscription
            :identifier "old-channel"
            :snapshot
            (list :pending-approval
                  (list :id "approval-1" :kind :command :title "Old"
                        :entry "old command" :options '("allow" "deny"))
                  :jobs   (list :items (list (list :id    "job-old"
                                                   :state :running)))
                  :settings
                  (list :items
                        (list (list :name :model :type "choice"
                                    :value "model-old" :adjustable-p t)
                              (list :name :permission-mode :type "choice"
                                    :options '(:ask :auto) :value :ask
                                    :adjustable-p t)))
                  :models (list :items (list (list :id       "model-old"
                                                   :provider "old-provider"))))))
         (replacement
           (desktop-operations-tests--subscription
            :identifier "new-channel"
            :snapshot
            (list :pending-approval
                  (list :id "approval-2" :kind :command :title "New"
                        :entry   "new command"
                        :options (list (list :value       "approve"
                                             :description "Approve")
                                       (list :value       "refuse"
                                             :description "Refuse")))
                  :jobs   (list :items (list (list :id       "job-new"
                                                   :state    :running
                                                   :activity "new job")))
                  :settings
                  (list :items
                        (list (list :name :model :type "choice"
                                    :value "model-new" :adjustable-p t)
                              (list :name :permission-mode :type "choice"
                                    :options '(:ask :auto) :value :auto
                                    :adjustable-p t)))
                  :models (list :items (list (list :id       "model-new"
                                                   :provider "new-provider"))))))
         (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (&rest arguments)
              (declare (ignore arguments))
              replacement))
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (push (list subscription command arguments) calls)
              (case command
                (:answer
                 (list :accepted-p t))
                (:job
                 (list :result
                       (list :outcome :ok
                             :value   (list :id    (first arguments)
                                            :state :running))))
                (:job-transcript
                 (list :result
                       (list :outcome :ok
                             :value
                             (list :content
                                   (if (equal (first arguments) "job-old")
                                       "old transcript"
                                       "new transcript")
                                   :offset 0 :next-offset 10
                                   :total 10 :complete t))))
                (otherwise
                 nil)))))
     (lambda ()
       (desktop-operations-tests--with-pair
        old-subscription
        (lambda (conversation operations)
          (desktop-operations-view-answer operations "approval-1" "allow")
          (desktop-operations-tests--drain operations)
          (desktop-operations-view-open-job operations "job-old")
          (desktop-operations-tests--drain operations)
          (desktop-operations-tests--check
           (equal "approval-1"
                  (desktop-operations-view-answered-approval-id operations))
           "the abandoned channel carries local answered state")
          (desktop-operations-tests--check
           (equal "job-old"
                  (desktop-operations-view-selected-job-id operations))
           "the abandoned channel carries a selected job")
          (desktop-conversation-view-select-channel conversation "new-channel")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher conversation))
          (desktop-operations-tests--check
           (eq replacement (desktop-conversation-view-subscription conversation))
           "the conversation view adopts the replacement subscription")
          (desktop-operations-tests--check
           (eq replacement (desktop-operations-view-subscription operations))
           "the operations view adopts the replacement subscription")
          (desktop-operations-tests--check
           (eq (desktop-subscription-projection replacement)
               (desktop-operations-view-projection operations))
           "the operations view adopts the replacement projection")
          (desktop-operations-tests--check
           (null (desktop-operations-view-answered-approval-id operations))
           "adoption clears the stale answered approval")
          (desktop-operations-tests--check
           (null (desktop-operations-view-selected-job-id operations))
           "adoption clears the stale selected job")
          (desktop-operations-tests--check
           (equal "" (gtk:label-label
                      (desktop-operations-view-transcript-label operations)))
           "adoption clears the stale transcript")
          (desktop-operations-tests--check
           (equal '("Approve" "Refuse")
                  (desktop-operations-view-approval-labels operations))
           "the replacement approval is rendered")
          (desktop-operations-tests--check
           (equal '("job-new") (desktop-operations-view-job-ids operations))
           "the replacement jobs are rendered")
          (desktop-operations-tests--check
           (equal '("model-new (new-provider) [current]")
                  (desktop-operations-view-model-labels operations))
           "the replacement models are rendered")
          (desktop-operations-tests--check
           (equal '("Ask" "Auto [current]")
                  (desktop-operations-view-permission-labels operations))
           "the replacement permission modes are rendered")
          (setf calls nil)
          (desktop-operations-view-answer operations "approval-2" "approve")
          (desktop-operations-tests--drain operations)
          (desktop-operations-tests--check
           (and (first calls)
                (eq replacement (first (first calls)))
                (eq :answer (second (first calls))))
           "the next approval answer uses the replacement subscription")
          (desktop-operations-view-open-job operations "job-new")
          (desktop-operations-tests--drain operations)
          (let ((job-call (find :job calls :key #'second)))
            (desktop-operations-tests--check
             (and job-call
                  (eq replacement (first job-call))
                  (equal "job-new" (first (third job-call))))
             "the next job operation uses the replacement subscription"))
          (desktop-operations-tests--check
           (equal "new transcript"
                  (gtk:label-label
                   (desktop-operations-view-transcript-label operations)))
           "the replacement job transcript is rendered")
          (channel-subscription-present-event
           replacement
           (list :approval-settled :id "approval-2" :value "approve"
                 :sequence 1))
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher conversation))
          (desktop-operations-tests--check
           (null (desktop-operations-view-last-approval-id operations))
           "replacement approval events render through the FIFO")
          (desktop-operations-tests--check
           (null (desktop-operations-view-approval-labels operations))
           "the settled replacement approval leaves no controls")))))
   nil))

(-> test-desktop-operations-in-flight-subscription () null)
(defun test-desktop-operations-in-flight-subscription ()
  "A delayed operation keeps its originating subscription and cannot mutate an adopted view."
  (let* ((old-subscription
           (desktop-operations-tests--subscription
            :identifier "old-channel"
            :snapshot
            (list :pending-approval
                  (list :id "approval-1" :kind :command :title "Old"
                        :entry "old command" :options '("allow" "deny")))))
         (replacement
           (desktop-operations-tests--subscription
            :identifier "new-channel"
            :snapshot
            (list :pending-approval
                  (list :id "approval-2" :kind :command :title "New"
                        :entry   "new command"
                        :options '("approve" "refuse")))))
         (calls nil)
         (tasks nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (&rest arguments)
              (declare (ignore arguments))
              replacement))
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (push (list subscription command arguments) calls)
              (list :accepted-p t))))
     (lambda ()
       (desktop-operations-tests--with-pair
        old-subscription
        (lambda (conversation operations)
          (desktop-operations-view-answer operations "approval-1" "allow")
          (desktop-operations-tests--check
           (eql 1 (length tasks))
           "the delayed operation queues one worker")
          (desktop-operations-tests--check
           (null calls)
           "the delayed operation performs no native call before its worker")
          (desktop-conversation-view-select-channel conversation "new-channel")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher conversation))
          (let ((status-after-adoption
                  (gtk:label-label
                   (desktop-operations-view-status-label operations))))
            (funcall (first tasks))
            (desktop-operations-tests--check
             (and (first calls)
                  (eq old-subscription (first (first calls)))
                  (eq :answer (second (first calls))))
             "the delayed worker uses its originating subscription")
            (desktop-operations-tests--drain operations)
            (desktop-operations-tests--check
             (equal status-after-adoption
                    (gtk:label-label
                     (desktop-operations-view-status-label operations)))
             "the stale completion is dropped")
            (desktop-operations-tests--check
             (null (desktop-operations-view-answered-approval-id operations))
             "the stale completion does not restore answered state")
            (desktop-operations-tests--check
             (equal "approval-2"
                    (desktop-operations-view-last-approval-id operations))
             "the adopted approval stays rendered")
            (desktop-operations-tests--check
             (equal '("approve" "refuse")
                    (desktop-operations-view-approval-labels operations))
             "the adopted approval options stay rendered")))
        :operations-worker-function
        (lambda (task) (push task tasks)))))

    nil))

(-> test-desktop-operations-stale-results () null)
(defun test-desktop-operations-stale-results ()
  "Stale success and failure results are dropped after adoption; replacement work still applies."
  (let* ((old-subscription
           (desktop-operations-tests--subscription
            :identifier "old-channel"
            :snapshot
            (list :jobs (list :items (list (list :id    "job-old"
                                                 :state :running)))
                  :settings
                  (list :items
                        (list (list :name :permission-mode :type "choice"
                                    :options '(:ask :auto) :value :ask
                                    :adjustable-p t))))))
         (replacement
           (desktop-operations-tests--subscription
            :identifier "new-channel"
            :snapshot
            (list :jobs (list :items (list (list :id    "job-new"
                                                 :state :running)))
                  :settings
                  (list :items
                        (list (list :name :permission-mode :type "choice"
                                    :options '(:ask :auto) :value :auto
                                    :adjustable-p t))))))
         (calls nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (&rest arguments)
              (declare (ignore arguments))
              replacement))
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (push (list subscription command arguments) calls)
              (case command
                (:job
                 (list :result
                       (list :outcome :ok
                             :value   (list :id    (first arguments)
                                            :state :running))))
                (:job-transcript
                 (list :result
                       (list :outcome :ok
                             :value
                             (list :content
                                   (if (equal (first arguments) "job-old")
                                       "old transcript"
                                       "new transcript")
                                   :offset 0 :next-offset 10
                                   :total 10 :complete t))))
                (:set-setting
                 (if (eq subscription old-subscription)
                     (error 'desktop-operations-error
                            :message "old setting failed")
                     (list :result
                           (list :outcome :ok
                                 :value   (list :name  (first arguments)
                                                :value (second arguments))))))
                (otherwise
                 nil)))))
     (lambda ()
       (desktop-operations-tests--with-pair
        old-subscription
        (lambda (conversation operations)
          (desktop-operations-view-open-job operations "job-old")
          (desktop-operations-view-set-setting
           operations :permission-mode :auto)
          (desktop-conversation-view-select-channel conversation "new-channel")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher conversation))
          (let ((status-after-adoption
                  (gtk:label-label
                   (desktop-operations-view-status-label operations))))
            (desktop-operations-tests--drain operations)
            (desktop-operations-tests--check
             (null (desktop-operations-view-selected-job-id operations))
             "a stale job success is dropped")
            (desktop-operations-tests--check
             (equal "" (gtk:label-label
                        (desktop-operations-view-transcript-label operations)))
             "a stale transcript is dropped")
            (desktop-operations-tests--check
             (null (desktop-operations-view-setting-values operations))
             "a stale setting success is dropped")
            (desktop-operations-tests--check
             (equal status-after-adoption
                    (gtk:label-label
                     (desktop-operations-view-status-label operations)))
             "a stale error is dropped")
            (desktop-operations-tests--check
             (every (lambda (call)
                      (eq old-subscription (first call)))
                    calls)
             "the stale operations used the original subscription")
            (setf calls nil)
            (desktop-operations-view-open-job operations "job-new")
            (desktop-operations-tests--drain operations)
            (desktop-operations-tests--check
             (equal "job-new"
                    (desktop-operations-view-selected-job-id operations))
             "replacement job operations still apply")
            (desktop-operations-tests--check
             (equal "new transcript"
                    (gtk:label-label
                     (desktop-operations-view-transcript-label operations)))
             "the replacement transcript is rendered")
            (desktop-operations-view-set-setting
             operations :permission-mode :auto)
            (desktop-operations-tests--drain operations)
            (desktop-operations-tests--check
             (equal :auto
                    (rest (assoc :permission-mode
                                 (desktop-operations-view-setting-values operations)
                                 :test #'string-equal)))
             "replacement settings operations still apply")
            (desktop-operations-tests--check
             (every (lambda (call)
                      (eq replacement (first call)))
                    calls)
             "replacement operations use the replacement subscription"))))))
   nil))

(-> test-desktop-capabilities-argument-validation () null)
(defun test-desktop-capabilities-argument-validation ()
  "Literal argument input accepts one list and never evaluates reader code."
  (setf *desktop-operations-tests-read-evaluated-p* nil)
  (test-assert
   (equal '(:limit 10) (desktop-capabilities-read-arguments "(:limit 10)"))
   "one native argument list is read")
  (test-assert
   (null (desktop-capabilities-read-arguments "()"))
   "an empty argument list is accepted")
  (dolist (text (list "" "   " "10" "#(:limit 10)" "() ()"
                      "(:limit 10) 20" "(:limit 10"))
    (test-assert
     (handler-case
         (progn (desktop-capabilities-read-arguments text) nil)
       (desktop-capability-input-error () t))
     (format nil "literal input ~S is rejected" text)))
  (test-assert
   (handler-case
       (progn
         (desktop-capabilities-read-arguments
          "#.(setf *desktop-operations-tests-read-evaluated-p* t)")
         nil)
     (desktop-capability-input-error () t))
   "reader evaluation is rejected")
  (test-assert
   (null *desktop-operations-tests-read-evaluated-p*)
   "rejected reader code is never evaluated")
  nil)

(-> test-desktop-capabilities-console-launch () null)
(defun test-desktop-capabilities-console-launch ()
  "Console launch is channel-specific, shell-escaped, and unprompted."
  (test-call-with-temporary-root
   (lambda (root)
     (let ((connected
             (desktop-operations-tests--subscription :identifier "channel;one"))
           (disconnected
             (desktop-operations-tests--subscription :identifier ""))
           (created  nil)
           (launched nil))
       (test-call-with-function-replacements
        (list
         (list 'desktop-process-profile (lambda () nil))
         (list 'desktop-profile-configuration
               (lambda (profile) (declare (ignore profile)) nil))
         (list 'config
               (lambda (key configuration)
                 (declare (ignore configuration))
                 (when (eq key :source-root)
                   (merge-pathnames "missing-source/" root))))
         (list 'gio:app-info-create-from-commandline
               (lambda (command name flags)
                 (setf created (list command name flags))
                 :console-app-info)))
        (lambda ()
          (desktop-operations-tests--with-pair
           connected
           (lambda (conversation operations)
             (declare (ignore operations))
             (desktop-capabilities-console-open
              conversation
              :launch-function
              (lambda (info prompt permission)
                (push (list info prompt permission) launched)
                t))
             (desktop-operations-tests--check
              (equal '(:console-app-info nil nil) (first launched))
              "the terminal is launched without a permission override")
             (desktop-operations-tests--check
              (equal (format nil "~A open ~A"
                             (uiop:escape-sh-token "autolith")
                             (uiop:escape-sh-token "channel;one"))
                     (first created))
              "the command escapes the channel identifier")
             (desktop-operations-tests--check
              (equal "Caprilith full console" (second created))
              "the terminal application carries its own name")
             (desktop-operations-tests--check
              (eql gio:+app-info-create-flags-needs-terminal+ (third created))
              "the application requires a terminal")))
          (desktop-operations-tests--with-pair
           disconnected
           (lambda (conversation operations)
             (declare (ignore operations))
             (desktop-operations-tests--check
              (handler-case
                  (progn
                    (desktop-capabilities-console-open
                     conversation
                     :launch-function
                     (lambda (info prompt permission)
                       (declare (ignore info prompt permission))
                       t))
                    nil)
                (desktop-operations-error () t))
              "a disconnected view cannot open a console"))))))))
  nil)

(-> test-desktop-operations-pages () null)
(defun test-desktop-operations-pages ()
  "The operations surface keeps four stable pages and one status line."
  (let ((subscription (desktop-operations-tests--subscription)))
    (desktop-operations-tests--with-view
     subscription
     (lambda (view)
       (let* ((widget   (desktop-operations-view-widget view))
              (notebook (desktop-operations-view-tabs view))
              (pages
                (loop for index from 0 below (gtk:notebook-n-pages notebook)
                      collect (gtk:scrolled-window-child
                               (desktop-widget-as
                                (gtk:notebook-get-nth-page notebook index)
                                "ScrolledWindow")))))
         (desktop-operations-tests--check
          (and notebook
               (equal "desktop-operations-tabs" (gtk:widget-name notebook)))
          "the operations notebook is named")
         (desktop-operations-tests--check
          (eql 4 (length pages))
          "Jobs, Models, Access, and Desktop use one page each")
         (desktop-operations-tests--check
          (equal '("Jobs" "Models" "Access" "Desktop")
                 (loop for index from 0 below (gtk:notebook-n-pages notebook)
                       collect (gtk:label-label
                                (desktop-widget-as
                                 (gtk:notebook-get-tab-label
                                  notebook
                                  (gtk:notebook-get-nth-page notebook index))
                                 "Label"))))
          "the pages keep their named order")
         (desktop-operations-tests--check
          (and (desktop-widget-find-by-name (first pages) "desktop-jobs-list")
               (desktop-widget-find-by-name (second pages) "desktop-model-list")
               (desktop-widget-find-by-name (third pages)
                                            "desktop-permission-options")
               (desktop-widget-find-by-name (fourth pages)
                                            "desktop-reduced-motion"))
          "each control is routed to its page")
         (desktop-operations-tests--check
          (and (not (desktop-widget-find-by-name notebook
                                                 "desktop-operations-status"))
               (equal "desktop-operations-view"
                      (gtk:widget-name
                       (gtk:widget-parent
                        (desktop-operations-view-status-label view)))))
          "the status line stays outside the notebook")
         (let ((mutation
                 (%make-desktop-mutation-view
                  :widget (gtk:make-box
                           :orientation gtk:+orientation-vertical+
                           :spacing     0))))
           (setf (gtk:widget-name (desktop-mutation-view-widget mutation))
                 "desktop-mutation-view")
           (desktop-operations-view-set-mutation-view view mutation)
           (desktop-operations-tests--check
            (equal "desktop-controls-page"
                   (gtk:widget-name
                    (gtk:widget-parent
                     (desktop-mutation-view-widget mutation))))
            "mutation controls mount on the Desktop page"))
         (desktop-operations-tests--check
          (eql 4 (gtk:notebook-n-pages notebook))
          "the constructor adds no duplicate page")
         (desktop-operations-tests--check
          (eql 2 (desktop-operations-tests--child-count widget))
          "the constructor adds no duplicate notebook or status copy")))))
  nil)

(-> test-desktop-operations-direct-pages () null)
(defun test-desktop-operations-direct-pages ()
  "The operations view constructs four direct pages without a named widget lookup."
  (let ((subscription (desktop-operations-tests--subscription))
        (lookup-error nil))
    (desktop-operations-tests--with-direct-pages
     subscription
     (lambda (shell conversation operations)
       (declare (ignore conversation))
       (let* ((mutation
                (%make-desktop-mutation-view
                 :widget
                 (gtk:make-box
                  :orientation gtk:+orientation-vertical+
                  :spacing     0)))
              (mutation-widget (desktop-mutation-view-widget mutation)))
         (setf (gtk:widget-name mutation-widget) "desktop-mutation-view")
         (handler-case
             (progn
               (desktop-operations-view-set-mutation-view operations mutation)
               (let* ((notebook     (desktop-operations-view-tabs operations))
                      (jobs-page    (desktop-operations-view-jobs-page operations))
                      (models-page  (desktop-operations-view-models-page operations))
                      (access-page  (desktop-operations-view-access-page operations))
                      (desktop-page (desktop-operations-view-desktop-page operations))
                      (plan         (desktop-operations-view-plan-label operations))
                      (jobs         (desktop-operations-view-jobs-list operations))
                      (transcript
                        (desktop-operations-view-transcript-label operations))
                      (input-buffer
                        (desktop-operations-view-job-input-buffer operations))
                      (input-scroll
                        (desktop-widget-as
                         (nth 3 (loop for child = (gtk:widget-first-child jobs-page)
                                        then (gtk:widget-next-sibling child)
                                      while child
                                      collect child))
                         "ScrolledWindow")))
                 (desktop-operations-tests--check
                  t
                  "the operation pages compose without desktop-widget-find-by-name")
                 (desktop-operations-tests--check
                  (and notebook
                       (eql 4 (gtk:notebook-n-pages notebook)))
                  "the operations notebook has four direct pages")
                 (desktop-operations-view-show-page operations :jobs)
                 (desktop-operations-tests--check
                  (eql 0 (gtk:notebook-current-page notebook))
                  "show-page selects Jobs at index 0")
                 (desktop-operations-view-show-page operations :models)
                 (desktop-operations-tests--check
                  (eql 1 (gtk:notebook-current-page notebook))
                  "show-page selects Models at index 1")
                 (desktop-operations-view-show-page operations :access)
                 (desktop-operations-tests--check
                  (eql 2 (gtk:notebook-current-page notebook))
                  "show-page selects Access at index 2")
                 (desktop-operations-view-show-page operations :desktop)
                 (desktop-operations-tests--check
                  (eql 3 (gtk:notebook-current-page notebook))
                  "show-page selects Desktop at index 3")
                 (desktop-operations-tests--check
                  (and (desktop-operations-tests--ancestor-p jobs-page plan)
                       (desktop-operations-tests--ancestor-p jobs-page jobs)
                       (desktop-operations-tests--ancestor-p jobs-page transcript)
                       (desktop-operations-tests--same-widget-p
                        input-buffer
                        (gtk:text-view-buffer
                         (desktop-widget-as
                          (gtk:scrolled-window-child input-scroll)
                          "TextView")))
                       (desktop-operations-tests--ancestor-p jobs-page input-scroll))
                  "plan, job, transcript, and input controls descend from the direct Jobs page")
                 (desktop-operations-tests--check
                  (desktop-operations-tests--ancestor-p
                   models-page (desktop-operations-view-model-list operations))
                  "the model list descends from the direct Models page")
                 (desktop-operations-tests--check
                  (desktop-operations-tests--ancestor-p
                   access-page
                   (desktop-operations-view-permission-list operations))
                  "the permission list descends from the direct Access page")
                 (desktop-operations-tests--check
                  (desktop-operations-tests--ancestor-p
                   desktop-page
                   (desktop-operations-view-reduced-motion-button operations))
                  "the reduced-motion control descends from the direct Desktop page")
                 (desktop-operations-tests--check
                  (every (lambda (page)
                           (and (= 12 (gtk:widget-margin-start page))
                                (= 12 (gtk:widget-margin-end page))
                                (= 12 (gtk:widget-margin-top page))
                                (= 12 (gtk:widget-margin-bottom page))))
                         (list jobs-page models-page access-page desktop-page))
                  "all four direct pages keep 12 pixel margins")
                 (desktop-operations-tests--check
                  (and (desktop-operations-tests--same-widget-p
                        desktop-page (gtk:widget-parent mutation-widget))
                       (desktop-operations-tests--same-widget-p
                        mutation-widget (gtk:widget-first-child desktop-page))
                       (eql 1
                            (loop for child = (gtk:widget-first-child desktop-page)
                                    then (gtk:widget-next-sibling child)
                                  while child
                                  count (desktop-operations-tests--same-widget-p
                                         mutation-widget child))))
                  "one synthetic mutation widget is prepended directly to the Desktop page")
                 (desktop-operations-view-show-page operations :jobs)
                 (desktop-shell--show-model-settings shell)
                 (desktop-operations-tests--check
                  (and (eq :activity (desktop-shell-page shell))
                       (gtk:widget-visible-p (desktop-shell-activity-page shell))
                       (eql 1 (gtk:notebook-current-page notebook)))
                  "Model settings opens Activity and selects the Models page")
                 (let* ((layout          (desktop-shell-layout shell))
                        (pages           (desktop-shell-pages shell))
                        (activity-scroll (desktop-shell-activity-scroll shell)))
                   (desktop-shell-layout-apply layout 1920)
                   (destructuring-bind
                       (mode gutter activity orientation spacing chat-width)
                       (desktop-shell-layout-policy 1920 nil)
                     (declare (ignore mode gutter orientation spacing
                                      chat-width))
                     (desktop-operations-tests--check
                      (and (= 12 (gtk:widget-margin-start pages))
                           (= 12 (gtk:widget-margin-end pages))
                           (= activity
                              (+ (gtk:widget-margin-start pages)
                                 (gtk:widget-margin-start activity-scroll)))
                           (= activity
                              (+ (gtk:widget-margin-end pages)
                                 (gtk:widget-margin-end activity-scroll))))
                      "the shell layout owns the outer Activity gutter")))))
           (error (condition)
             (setf lookup-error condition))))))
    (when lookup-error
      (error lookup-error))
    nil))

(-> test-desktop-capabilities-admission () null)
(defun test-desktop-capabilities-admission ()
  "Terminal-owned operations refuse native invocation; literal ones run once."
  (let* ((subscription
           (desktop-operations-tests--subscription
            :identifier "capability-channel"))
         (items       (list (list :name "shell.open" :kind :command
                                  :description "Open the shell"
                                  :terminal-owning-p t :argument-hint nil
                                  :help "Interactive command." :argument-schema nil)
                            (list :name "widget.inspect" :kind :tool
                                  :description       "Inspect a widget"
                                  :terminal-owning-p nil
                                  :argument-hint     "(:limit 10)"
                                  :help              "Native inspection."
                                  :argument-schema   nil)))
         (calls       nil)
         (tasks       nil)
         (dispatchers nil))
    (let ((create (symbol-function 'desktop-main-loop-dispatcher-create)))
      (test-call-with-function-replacements
       (list
        (list 'desktop-main-loop-dispatcher-create
              (lambda (&rest arguments)
                (let ((dispatcher (apply create arguments)))
                  (push dispatcher dispatchers)
                  dispatcher)))
        (list 'desktop-worker--run (lambda (function) (push function tasks)))
        (list 'desktop-subscription-call
              (lambda (subscription command &rest arguments)
                (push (list subscription command arguments) calls)
                (if (eq command :operations)
                    (list :result
                          (list :outcome :ok
                                :value   (list :items items)))
                    (list :result
                          (list :outcome :ok
                                :value
                                (list :result
                                      '(:widget "panel" :limit 10)
                                      :delivery :inline)))))))
       (lambda ()
         (desktop-operations-tests--with-capability-window
          subscription
          (lambda (conversation parent)
            (let ((capabilities
                    (desktop-capabilities-window-create conversation parent)))
              (unwind-protect
                   (progn
                     (funcall (pop tasks))
                     (desktop-main-loop-dispatcher-drain
                      (first dispatchers))
                     (let* ((list-box
                              (desktop-operations-tests--named
                               capabilities "desktop-capability-list" "ListBox"))
                            (run
                              (desktop-operations-tests--named
                               capabilities "desktop-capability-run" "Button"))
                            (arguments
                              (desktop-operations-tests--named
                               capabilities "desktop-capability-arguments"
                               "TextView"))
                            (output
                              (desktop-operations-tests--named
                               capabilities "desktop-capability-output"
                               "TextView")))
                       (desktop-operations-tests--check
                        (eql 2 (desktop-operations-tests--list-box-count
                                list-box))
                        "the live catalogue renders each operation")
                       (gtk:list-box-select-row
                        list-box (gtk:list-box-get-row-at-index list-box 0))
                       (desktop-operations-tests--check
                        (not (gtk:widget-sensitive-p run))
                        "a terminal-owned operation disables native invocation")
                       (desktop-operations-tests--check
                        (null tasks)
                        "a terminal-owned operation queues no native call")
                       (desktop-operations-tests--check
                        (search "Full console"
                                (gtk:text-buffer-text
                                 (gtk:text-view-buffer output)))
                        "the terminal-owned operation points at Full console")
                       (gtk:list-box-select-row
                        list-box (gtk:list-box-get-row-at-index list-box 1))
                       (desktop-operations-tests--check
                        (gtk:widget-sensitive-p run)
                        "a literal native operation enables invocation")
                       (setf (gtk:text-buffer-text
                              (gtk:text-view-buffer arguments))
                             "(:limit 10)")
                       (desktop-operations-tests--click run)
                       (desktop-operations-tests--check
                        (eql 1 (length tasks))
                        "native invocation queues one worker task")
                       (funcall (pop tasks))
                       (desktop-main-loop-dispatcher-drain
                        (first dispatchers))
                       (desktop-operations-tests--check
                        (equal (list subscription :invoke
                                     (list "widget.inspect" '(:limit 10)))
                               (first calls))
                        "the selected subscription receives the literal arguments")
                       (desktop-operations-tests--check
                        (search ":WIDGET"
                                (gtk:text-buffer-text
                                 (gtk:text-view-buffer output)))
                        "the native result is rendered")
                       (desktop-operations-tests--check
                        (notany (lambda (call) (eq :invoke (second call)))
                                (rest calls))
                        "only the selected operation is invoked")))
                (gtk:window-close capabilities))))))))
    nil))

(-> test-desktop-capabilities-stale-and-close () null)
(defun test-desktop-capabilities-stale-and-close ()
  "Stale catalogue results and a closed window cannot update dead UI."
  (let* ((original
           (desktop-operations-tests--subscription :identifier "original-channel"))
         (replacement
           (desktop-operations-tests--subscription
            :identifier "replacement-channel"))
         (items       (list (list :name "widget.inspect" :kind :tool
                                  :description "Inspect a widget"
                                  :terminal-owning-p nil :argument-hint "()"
                                  :help "Native inspection." :argument-schema nil)))
         (calls       nil)
         (tasks       nil)
         (dispatchers nil))
    (let ((create (symbol-function 'desktop-main-loop-dispatcher-create)))
      (test-call-with-function-replacements
       (list
        (list 'desktop-main-loop-dispatcher-create
              (lambda (&rest arguments)
                (let ((dispatcher (apply create arguments)))
                  (push dispatcher dispatchers)
                  dispatcher)))
        (list 'desktop-worker--run (lambda (function) (push function tasks)))
        (list 'desktop-subscription-call
              (lambda (subscription command &rest arguments)
                (push (list subscription command arguments) calls)
                (list :result
                      (list :outcome :ok
                            :value   (list :items items))))))
       (lambda ()
         (desktop-operations-tests--with-capability-window
          original
          (lambda (conversation parent)
            (let ((stale
                    (desktop-capabilities-window-create conversation parent)))
              (setf (desktop-conversation-view-subscription conversation)
                    replacement)
              (funcall (pop tasks))
              (desktop-main-loop-dispatcher-drain (first dispatchers))
              (desktop-operations-tests--check
               (eql 0 (desktop-operations-tests--list-box-count
                       (desktop-operations-tests--named
                        stale "desktop-capability-list" "ListBox")))
               "a stale catalogue result is not rendered")
              (desktop-operations-tests--check
               (equal "" (gtk:text-buffer-text
                          (gtk:text-view-buffer
                           (desktop-operations-tests--named
                            stale "desktop-capability-output" "TextView"))))
               "a stale catalogue result leaves the output untouched")
              (gtk:window-close stale)
              (let ((closing
                      (desktop-capabilities-window-create conversation parent)))
                (gtk:window-close closing)
                (funcall (pop tasks))
                (desktop-main-loop-dispatcher-drain (first dispatchers))
                (desktop-operations-tests--check
                 (eql 0 (desktop-operations-tests--list-box-count
                         (desktop-operations-tests--named
                          closing "desktop-capability-list" "ListBox")))
                 "a close during a request leaves the list empty")
                (desktop-operations-tests--check
                 (equal "" (gtk:text-buffer-text
                            (gtk:text-view-buffer
                             (desktop-operations-tests--named
                              closing "desktop-capability-output" "TextView"))))
                 "a close during a request leaves the output untouched")
                (desktop-operations-tests--check
                 (notany (lambda (call) (eq :invoke (second call))) calls)
                 "a closed window invokes no operation"))))))))
    nil))
