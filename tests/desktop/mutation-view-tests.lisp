(in-package #:autolith)

;;;; -- Desktop Mutation View Tests --

(defvar *desktop-mutation-view-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(-> desktop-mutation-view-tests--click (t) null)
(defun desktop-mutation-view-tests--click (button)
  "Emit BUTTON's clicked signal through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer button) :string "clicked"))
  nil)

(-> desktop-mutation-view-tests--check (t string) null)
(defun desktop-mutation-view-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-mutation-view-tests-checks*)
  nil)

(-> desktop-mutation-view-tests--drain (desktop-mutation-view) null)
(defun desktop-mutation-view-tests--drain (view)
  "Run VIEW's queued main-loop work."
  (desktop-main-loop-dispatcher-drain
   (desktop-mutation-view-dispatcher view))
  nil)

(-> desktop-mutation-view-tests--with-view
    (desktop-commit-controller function
     &key (:subscription (option desktop-subscription))
          (:worker-function (option function)))
    null)
(defun desktop-mutation-view-tests--with-view
    (controller function &key subscription worker-function)
  "Run FUNCTION with a mutation view during one presented-smoke activation."
  (let ((failure nil))
    (setf *desktop-mutation-view-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (let ((view (desktop-mutation-view-create
                               controller :subscription subscription)))
                    (setf (desktop-mutation-view-worker-function view)
                          (or worker-function
                              (lambda (worker) (funcall worker))))
                    (funcall function view))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-mutation-view-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-mutation-view-tests--text (desktop-mutation-view) string)
(defun desktop-mutation-view-tests--text (view)
  "Return every visible text VIEW currently shows."
  (with-output-to-string (stream)
    (format stream "~A~%~A~%~A"
            (desktop-mutation-view-status-text view)
            (desktop-mutation-view-pending-diff view)
            (desktop-mutation-view--operation-text
             (desktop-mutation-view-operations view)))
    (dolist (skip (desktop-mutation-view-replay-skips view))
      (format stream "~%~(~A~) ~A" (getf skip :reason) (getf skip :key)))
    (dolist (generation (desktop-mutation-view-generations view))
      (format stream "~%~A ~A" (getf generation :id)
              (getf generation :title)))))

(-> desktop-mutation-view-tests--synthetic-skip (string string) image-replay-skip)
(defun desktop-mutation-view-tests--synthetic-skip (key sensitive)
  "Return a skip whose unused source and message carry SENSITIVE."
  (make-instance 'image-replay-skip
                 :definition         nil
                 :key                key
                 :source             sensitive
                 :tracked            sensitive
                 :tracked-recorded-p t
                 :reason             ':tracked-removed
                 :message            sensitive))

(-> desktop-mutation-view-tests--status-checks
    (desktop-mutation-view desktop-commit-controller
     &key (:sensitive string) (:fail-function function))
    null)
(defun desktop-mutation-view-tests--status-checks
    (view controller &key sensitive fail-function)
  "Check VIEW's rendered status while OPERATION-ID succeeds and a later one fails."
  (desktop-mutation-view-refresh view)
  (desktop-mutation-view-tests--drain view)
  (let ((text (desktop-mutation-view-tests--text view)))
    (desktop-mutation-view-tests--check
     (search "running" text)
     "the view shows the running operation")
    (desktop-mutation-view-tests--check
     (search "test-desktop-mutation-target" text)
     "the view shows the effective pending diff"))
  (desktop-mutation-view-tests--check
   (search "tracked-removed"
           (desktop-mutation-view-tests--text view))
   "the view shows a probe-time replay skip reason")
  (desktop-mutation-view-tests--check
   (search "stale-definition"
           (desktop-mutation-view-tests--text view))
   "the view shows a replay skip key")
  (desktop-mutation-view-tests--check
   (search (desktop-generation-tests--current-id
            (desktop-commit-controller-profile controller))
           (desktop-mutation-view-tests--text view))
   "the view lists the confirmed selected generation")
  (desktop-mutation-view-tests--check
   (not (search sensitive (desktop-mutation-view-tests--text view)))
   "the view never shows skipped source or messages")
  (desktop-mutation-view-tests--check
   (search "succeeded" (desktop-mutation-view-tests--text view))
   "the view shows the succeeded operation")
  (funcall fail-function)
  (let ((failed-id (desktop-commit-async controller "View failed operation")))
    (test-assert
     (desktop-commit-tests--wait-state
      controller failed-id :states '(:failed) :timeout 10)
     "the view fixture operation fails")
    (desktop-mutation-view-refresh view)
    (desktop-mutation-view-tests--drain view)
    (let ((operations (desktop-mutation-view-tests--text view)))
      (desktop-mutation-view-tests--check
       (search "failed" operations)
       "the view shows the failed operation")
      (desktop-mutation-view-tests--check
       (search "[REDACTED]" operations)
       "the view redacts a failure condition")
      (desktop-mutation-view-tests--check
       (not (search sensitive operations))
       "the view never shows a credential sentinel"))))

(-> test-desktop-mutation-view-status () null)
(defun test-desktop-mutation-view-status ()
  "Render running, succeeded, and failed operations plus diffs and skips without raw text."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (sensitive         "sk-desktop-view-synthetic-credential-7b2")
        (entered           (sb-thread:make-semaphore))
        (release           (sb-thread:make-semaphore))
        (failing-p         nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((real          (desktop-generation-tests--controller profile))
                   (baseline-id
                     (desktop-generation-tests--commit
                      profile real
                      "(defun test-desktop-mutation-target () :view-baseline)"
                      :setting ":view-baseline-setting"
                      :title   "View baseline generation"))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker (desktop-generation-tests--checker)
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (if failing-p
                            (error "Synthetic view failure ~A" sensitive)
                            (progn
                              (sb-thread:signal-semaphore entered)
                              (sb-thread:wait-on-semaphore release :timeout 30)
                              :published))))))
              (declare (ignore baseline-id))
              (setf (gethash (desktop-generation-tests--current-id profile)
                             *desktop-generation-probe-skips*)
                    (list (desktop-mutation-view-tests--synthetic-skip
                           "stale-definition" sensitive)))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :view-pending)")
              (let ((operation-id (desktop-commit-async controller
                                                       "View running operation")))
                (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                             "the view fixture operation reaches publication")
                (desktop-mutation-view-tests--with-view
                 controller
                 (lambda (view)
                   (sb-thread:signal-semaphore release)
                   (test-assert
                    (desktop-commit-tests--wait-state
                     controller operation-id :states '(:succeeded) :timeout 10)
                    "the view fixture operation succeeds")
                   (desktop-mutation-view-tests--status-checks
                    view controller :sensitive sensitive
                    :fail-function
                    (lambda ()
                      (setf failing-p t
                            *provider-active-credential-values* (list sensitive)
                            *provider-active-credential-redaction-marker*
                            "[REDACTED]")))))
                (test-assert
                 (not (search sensitive
                              (uiop:read-file-string
                               (desktop-profile-path profile :journal))))
                 "the failed operation journal carries no credential sentinel")))))
      (sb-thread:signal-semaphore release)
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-mutation-view-rollback () null)
(defun test-desktop-mutation-view-rollback ()
  "A confirmed rollback requests supervised restart; a failed one changes nothing."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile))
                   (baseline-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :rollback-baseline)"
                      :setting ":rollback-baseline-setting"
                      :title   "Rollback baseline"))
                   (second-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :rollback-second)"
                      :setting ":rollback-second-setting"
                      :title   "Rollback second")))
              (desktop-mutation-view-tests--with-view
               controller
               (lambda (view)
                 (desktop-mutation-view-refresh view)
                 (desktop-mutation-view-tests--drain view)
                 (let ((text (desktop-mutation-view-tests--text view)))
                   (desktop-mutation-view-tests--check
                    (and (search baseline-id text) (search second-id text))
                    "the view lists both confirmed generations"))
                 (desktop-mutation-view-tests--check
                  (null (desktop-mutation-view-rollback view baseline-id))
                  "a confirmed rollback returns no error")
                 (let ((request
                         (funcall (desktop-child-restart-request-function controller))))
                   (desktop-mutation-view-tests--check
                    (and request
                         (string= baseline-id (getf request :generation)))
                    "rollback requests the supervised restart into the confirmed ancestor")
                   (desktop-mutation-view-tests--check
                    (string= baseline-id
                             (desktop-generation-tests--current-id profile))
                    "rollback changes the durable selection")
                   (desktop-mutation-view-tests--check
                    (string= second-id *active-image-commit-identifier*)
                    "rollback does not pretend the running heap changed")
                   (let ((before (getf request :reason))
                         (failure
                           (desktop-mutation-view-rollback view "missing-generation")))
                     (desktop-mutation-view-tests--check
                      (and (stringp failure) (plusp (length failure)))
                      "an unknown rollback returns a bounded failure string")
                     (desktop-mutation-view-tests--check
                      (string= before
                               (getf (funcall (desktop-child-restart-request-function
                                               controller))
                                     :reason))
                      "a failed rollback requests no restart")
                     (desktop-mutation-view-tests--check
                      (string= baseline-id
                               (desktop-generation-tests--current-id profile))
                      "a failed rollback preserves the selection"))
                   (desktop-mutation-view-set-immutable view t)
                   (let ((failure
                           (desktop-mutation-view-rollback view baseline-id)))
                     (desktop-mutation-view-tests--check
                      (and (stringp failure) (search "immutable" failure))
                      "immutable mode refuses a rollback"))
                   (desktop-mutation-view-set-immutable view nil))))
              (test-assert (eq (test-desktop-mutation-target) :rollback-second)
                           "the running image keeps the second generation before restart")
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "the supervised restart replays the selected ancestor cleanly")
              (test-assert (eq (test-desktop-mutation-target) :rollback-baseline)
                           "replay installs the confirmed ancestor definition")
              (test-assert (eq *test-desktop-mutation-setting*
                               :rollback-baseline-setting)
                           "replay installs the confirmed ancestor setting"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-mutation-view-set-immutable () null)
(defun test-desktop-mutation-view-set-immutable ()
  "Enabling immutable mode actually reattaches without either desktop capability."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((profile
              (desktop-profile-create
               :profile     "view-immutable"
               :source-root (asdf:system-source-directory :autolith)
               :config-root (merge-pathnames "desktop/config/" root)
               :data-root   (merge-pathnames "desktop/data/" root)
               :state-root  (merge-pathnames "desktop/state/" root)
               :cache-root  (merge-pathnames "desktop/cache/" root)))
            (controller  (desktop-generation-tests--controller profile))
            (entry       (world-client-entry configuration))
            (channel
              (getf (rest (world-server-tests--open
                           entry
                           (world-tests--workspace
                            root "desktop-mutation-view-immutable")))
                    :session-id))
            (host        (world-server--find-host server channel))
            (application (world-host-application host))
            (subscription
              (desktop-subscription-create
               configuration (desktop-projection-create)
               :identifier     channel
               :sleep-function (lambda (delay)
                                 (declare (ignore delay))))))
       (unwind-protect
            (progn
              (desktop-subscription-attach subscription)
              (test-assert
               (desktop-mutation-view-tests--mutable-client application)
               "the mutable desktop advertises evaluation and desktop mutation")
              (desktop-mutation-view-tests--with-view
               controller
               (lambda (view)
                 (desktop-mutation-view-set-immutable view t)
                 (test-assert
                  (task-tests--wait-until
                   (lambda ()
                     (let ((clients (application-clients application)))
                       (and (= 1 (length clients))
                            (null (channel-client-evaluates-p
                                   (first clients)))
                            (null (channel-client-desktop-mutation-p
                                   (first clients))))))
                   20)
                  "the reattached desktop advertises neither capability")
                 (test-assert
                  (task-tests--wait-until
                   (lambda ()
                     (null (channel-subscription-reconnect-thread subscription)))
                   10)
                  "the immutable reconnect worker has finished")
                 (desktop-mutation-view-tests--check
                  (desktop-subscription-immutable-p subscription)
                  "the subscription keeps immutable mode for later attachments")
                 (let ((current (first (application-clients application))))
                   (desktop-mutation-view-set-immutable view nil)
                   (test-assert
                    (task-tests--wait-until
                     (lambda ()
                       (not (desktop-subscription-immutable-p subscription)))
                     10)
                    "disabling clears the setting")
                   (test-assert
                    (member current (application-clients application))
                    "disabling leaves the current attachment installed")
                   (test-assert
                    (null (channel-client-desktop-mutation-p current))
                    "disabling does not retroactively restore capabilities")
                   (test-assert
                    (task-tests--wait-until
                     (lambda ()
                       (null (channel-subscription-reconnect-thread subscription)))
                     10)
                    "no reconnect worker survives the disabled attachment")
                   (desktop-subscription-reconnect subscription)
                   (test-assert
                    (task-tests--wait-until
                     (lambda ()
                       (desktop-mutation-view-tests--mutable-client
                        application))
                     20)
                    "the next attachment restores both capabilities")))
               :subscription    subscription
               :worker-function #'desktop-worker--run))
         (ignore-errors (desktop-subscription-close subscription))))))
  nil)

(-> test-desktop-mutation-view-threaded-rollback () null)
(defun test-desktop-mutation-view-threaded-rollback ()
  "Production row/button rollback keeps GTK writes on the main loop and targets an ancestor."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((controller   (desktop-generation-tests--controller profile))
                   (baseline-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :threaded-baseline)"
                      :setting ":threaded-baseline-setting"
                      :title   "Threaded baseline"))
                   (second-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :threaded-second)"
                      :setting ":threaded-second-setting"
                      :title   "Threaded second"))
                   (status-calls nil)
                   (main-thread  nil))
              (test-call-with-function-replacements
               (list
                (list 'desktop-mutation-view--set-status
                      (lambda (view text)
                        (declare (ignore view))
                        (push (cons (current-thread) text) status-calls)
                        nil)))
               (lambda ()
                 (desktop-mutation-view-tests--with-view
                  controller
                  (lambda (view)
                    (setf main-thread (current-thread))
                    (desktop-mutation-view-refresh view)
                    (desktop-mutation-view-tests--drain view)
                    (let* ((rows   (desktop-mutation-view-generations-list view))
                           (newest (gtk:list-box-get-row-at-index rows 0))
                           (older  (gtk:list-box-get-row-at-index rows 1)))
                      (test-assert
                       (and newest older)
                       "the view renders both actual generation rows")
                      (desktop-mutation-view--generation-row-activated view newest)
                      (test-assert
                       (null (desktop-mutation-view-selected-generation-id view))
                       "choosing the current generation selects no rollback target")
                      (setf older (gtk:list-box-get-row-at-index rows 1))
                      (test-assert
                       (null (gtk:widget-is-sensitive-p
                              (desktop-mutation-view-rollback-button view)))
                       "the rollback button stays disabled for the current generation")
                      (desktop-mutation-view--generation-row-activated view older)
                      (test-assert
                       (string= baseline-id
                                (desktop-mutation-view-selected-generation-id view))
                       "choosing an older confirmed row selects that ancestor")
                      (test-assert
                       (gtk:widget-is-sensitive-p
                        (desktop-mutation-view-rollback-button view))
                       "the rollback button enables for an older confirmed ancestor")
                      (desktop-mutation-view-tests--click
                       (desktop-mutation-view-rollback-button view))
                      (desktop-mutation-view-tests--drain view)
                      (test-assert
                       (every (lambda (call)
                                (eq (first call) main-thread))
                              status-calls)
                       "every rollback status write runs on the GTK main thread")
                      (test-assert
                       (some (lambda (call)
                               (search "Selected" (rest call)))
                             status-calls)
                       "the main thread publishes the successful rollback selection")
                      (test-assert
                       (string= baseline-id
                                (desktop-generation-tests--current-id profile))
                       "the production rollback control selects the ancestor")
                      (test-assert
                       (string= second-id *active-image-commit-identifier*)
                       "the running heap remains the newer generation")))
                  :worker-function
                  (lambda (worker)
                    (let ((thread (desktop-worker--run worker)))
                      (join-thread thread)))))))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-mutation-view-rebind () null)
(defun test-desktop-mutation-view-rebind ()
  "Rebinding follows an adopted subscription, increments generation, and drops stale work."
  (desktop-mutation-tests--call-with-profile
   (lambda (profile)
     (let* ((controller (desktop-generation-tests--controller profile))
            (first      (desktop-subscription-create
                         nil (desktop-projection-create)
                         :identifier "mutation-view-first"))
            (second     (desktop-subscription-create
                         nil (desktop-projection-create)
                         :identifier "mutation-view-second"))
            (stale-ran  nil))
       (desktop-mutation-view-tests--with-view
        controller
        (lambda (view)
          (setf (desktop-mutation-view-subscription view) first)
          (desktop-mutation-view-rebind view second)
          (test-assert
           (eq second (desktop-mutation-view-subscription view))
           "rebinding adopts the replacement subscription")
          (test-assert
           (eql 1 (desktop-mutation-view-generation view))
           "rebinding increments the stale-result generation")
          (desktop-mutation-view--post-main-if-current
           view 0
           (lambda () (setf stale-ran t)))
          (desktop-mutation-view-tests--drain view)
          (test-assert (not stale-ran)
                       "work from the abandoned subscription generation is discarded")
          (desktop-subscription-set-immutable second t)
          (desktop-mutation-view-rebind view second)
          (test-assert
           (desktop-mutation-view-immutable-p view)
           "rebinding reads the replacement attachment's immutable setting")
          (let* ((operations (desktop-operations-view-create first))
                 (threaded   (desktop-mutation-view-create controller
                                                           :subscription first)))
            (desktop-operations-view-set-mutation-view operations threaded)
            (desktop-operations-view-rebind operations second)
            (test-assert
             (eq second (desktop-mutation-view-subscription threaded))
             "the operations adoption path rebinds the mutation view")
            (test-assert
             (eql 1 (desktop-mutation-view-generation threaded))
             "the operations adoption path advances the mutation generation")))
        :subscription first))))
  nil)

(-> test-desktop-mutation-view-application-controller () null)
(defun test-desktop-mutation-view-application-controller ()
  "The window passes its child-owned controller into the mutation view unchanged."
  (desktop-mutation-tests--call-with-profile
   (lambda (profile)
     (let* ((controller (desktop-generation-tests--controller profile))
            (original   (symbol-function 'desktop-mutation-view-create))
            (seen       nil)
            (view       nil))
       (test-call-with-function-replacements
        (list
         (list 'desktop-mutation-view-create
               (lambda (candidate &rest arguments)
                 (setf seen   candidate
                       view   (apply original candidate arguments))
                 view)))
        (lambda ()
          (desktop-application-run :smoke-test-p t :controller controller)))
       (test-assert (eq seen controller)
                    "the window hands the mutation view the child-owned controller")
       (test-assert (eq (desktop-mutation-view-controller view) controller)
                    "the mutation view keeps that same controller identity"))))
  nil)

(-> desktop-mutation-view-tests--mutable-client (application) (option t))
(defun desktop-mutation-view-tests--mutable-client (application)
  "Return the client ADVERTISING both desktop capabilities, if any."
  (find-if (lambda (client)
             (and (channel-client-evaluates-p client)
                  (channel-client-desktop-mutation-p client)))
           (application-clients application)))

(-> desktop-mutation-view-tests--files-under (pathname) list)
(defun desktop-mutation-view-tests--files-under (directory)
  "Return every regular file beneath DIRECTORY."
  (append
   (uiop:directory-files directory)
   (loop for child in (uiop:subdirectories directory)
         append (desktop-mutation-view-tests--files-under child))))

(-> desktop-mutation-view-tests--contains (pathname string) boolean)
(defun desktop-mutation-view-tests--contains (directory sensitive)
  "Return true when any file beneath DIRECTORY carries SENSITIVE."
  (some (lambda (file)
          (handler-case
              (search sensitive (uiop:read-file-string file))
            (error () nil)))
        (desktop-mutation-view-tests--files-under directory)))

(-> desktop-mutation-view-tests--fault
    (desktop-commit-controller list &key (:title string) (:sensitive string))
    string)
(defun desktop-mutation-view-tests--fault
    (controller replacements &key title sensitive)
  "Start a commit under REPLACEMENTS and return its failed operation identifier.

Every injected failure names SENSITIVE so redaction is exercised."
  (declare (ignore sensitive))
  (test-call-with-function-replacements
   replacements
   (lambda ()
     (let ((operation-id (desktop-commit-async controller title)))
       (unless (desktop-commit-tests--wait-state
                controller operation-id :states '(:failed) :timeout 60)
         (error "Desktop fault publication ~A did not fail." title))
       operation-id))))

(-> test-desktop-mutation-view-fault-matrix () null)
(defun test-desktop-mutation-view-fault-matrix ()
  "Inject every Task 5 publication stage through the controller and keep the parent."
  (let* ((previous-function                             (symbol-function 'test-desktop-mutation-target))
         (previous-setting                              *test-desktop-mutation-setting*)
         (target-key                                    (definition-key '(defun test-desktop-mutation-target () nil)))
         (credential-sentinel                           "sk-desktop-fault-synthetic-credential-4c1")
         (provider-sentinel                             "provider-desktop-fault-synthetic-7d2")
         (image-sentinel                                "image-desktop-fault-synthetic-a13")
         (sensitive                                     credential-sentinel)
         (*provider-active-credential-values*
           (list credential-sentinel provider-sentinel image-sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile))
                   (failing-probe (desktop-generation-tests--controller
                                   profile
                                   :probe
                                   (lambda (checked script identifier)
                                     (declare (ignore checked script identifier))
                                     (error 'image-commit-error
                                            :message   (format nil "Synthetic probe ~A ~A"
                                                               credential-sentinel
                                                               provider-sentinel)
                                            :tool-name "desktop probe"
                                            :pathname  nil
                                            :stage     ':replay-probe))))
                   (baseline-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :fault-baseline)"
                      :setting ":fault-baseline-setting"
                      :title   "Fault baseline"))
                   (workspace     (desktop-generation-tests--workspace-state
                                   configuration)))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :fault-pending)")
              (flet ((failed-p (operation-id)
                       "Return whether OPERATION-ID's status is a failure."
                       (eq (getf (desktop-commit-status controller operation-id)
                                 :state)
                           ':failed))
                     (unchanged-p ()
                       "Return whether the confirmed baseline is still selected."
                       (string= (desktop-generation-tests--current-id profile)
                                baseline-id))
                     (define-pending ()
                       "Install one fresh effective mutation for a fault attempt."
                       (desktop-mutation-define
                        profile
                        "(defun test-desktop-mutation-target () :fault-pending)")))
                (define-pending)
                (let ((operation-id
                        (desktop-mutation-view-tests--fault
                         controller
                         (list
                          (list 'image-commit-write-script
                                (lambda (&rest ignored)
                                  (declare (ignore ignored))
                                  (error "Synthetic script failure ~A" sensitive))))
                         :title "Fault after intent" :sensitive sensitive)))
                  (test-assert (failed-p operation-id)
                               "the script-stage failure reaches the controller")
                  (test-assert (unchanged-p)
                               "the script-stage failure keeps the confirmed parent"))
                (define-pending)
                (let ((operation-id
                        (desktop-mutation-view-tests--fault
                         controller
                         (list
                          (list 'image-commit--manifest-form
                                (lambda (&rest ignored)
                                  (declare (ignore ignored))
                                  (error "Synthetic manifest failure ~A ~A ~A"
                                         credential-sentinel provider-sentinel
                                         image-sentinel))))
                         :title "Fault after script" :sensitive sensitive)))
                  (test-assert (failed-p operation-id)
                               "the manifest-stage failure reaches the controller")
                  (test-assert (unchanged-p)
                               "the manifest-stage failure keeps the confirmed parent"))
                (define-pending)
                (let ((operation-id
                        (desktop-commit-async failing-probe "Fault after probe")))
                  (test-assert
                   (desktop-commit-tests--wait-state
                    failing-probe operation-id :states '(:failed) :timeout 60)
                   "the probe-stage failure reaches the controller")
                  (test-assert (unchanged-p)
                               "the probe-stage failure keeps the confirmed parent"))
                (define-pending)
                (let ((operation-id
                        (desktop-mutation-view-tests--fault
                         controller
                         (list
                          (list 'image-history-commit
                                (lambda (&rest ignored)
                                  (declare (ignore ignored))
                                  (error "Synthetic private Git failure ~A ~A"
                                         credential-sentinel image-sentinel))))
                         :title "Fault inside private Git" :sensitive sensitive)))
                  (test-assert (failed-p operation-id)
                               "the private Git failure reaches the controller")
                  (test-assert (unchanged-p)
                               "the private Git failure keeps the confirmed parent"))
                (define-pending)
                (let* ((selection
                         (configuration-current-image-commit-path configuration))
                       (original
                         (symbol-function 'image-commit--write-form-atomically))
                       (operation-id
                         (desktop-mutation-view-tests--fault
                          controller
                          (list
                           (list 'image-commit--write-form-atomically
                                 (lambda (pathname form)
                                   (if (uiop:pathname-equal pathname selection)
                                       (error "Synthetic selection failure ~A"
                                              sensitive)
                                       (funcall original pathname form)))))
                          :title "Fault after private Git" :sensitive sensitive)))
                  (test-assert (failed-p operation-id)
                               "the selection-stage failure reaches the controller")
                  (test-assert (unchanged-p)
                               "the selection-stage failure keeps the confirmed parent"))
                (define-pending)
                (let* ((operation-id
                         (test-call-with-function-replacements
                          (list
                           (list 'desktop-commit--journal-result
                                 (lambda (&rest ignored)
                                   (declare (ignore ignored))
                                   (error "Synthetic final result failure ~A"
                                          sensitive))))
                          (lambda ()
                            (let ((candidate
                                    (desktop-commit-async
                                     controller "Fault after selection")))
                              (desktop-commit-tests--wait-state
                               controller candidate
                               :states '(:published-unconfirmed) :timeout 10)
                              candidate)))))
                  (test-assert
                   (eq :published-unconfirmed
                       (getf (desktop-commit-status controller operation-id)
                             :state))
                   "the final journal stage reports a published unconfirmed result")
                  (test-assert
                   (string= operation-id
                            (desktop-generation-tests--current-id profile))
                   "the final journal stage leaves its candidate selected")
                  (let ((reconciled (desktop-generation-reconcile profile)))
                    (test-assert
                     (and reconciled
                          (string= (image-commit-identifier reconciled)
                                   baseline-id))
                     "reconciliation returns the final-stage selection to the parent")))
               (test-assert (equal (desktop-generation-tests--workspace-state
                                    configuration)
                                   workspace)
                            "the fault matrix never changes workspace Git")
               (let ((journal
                       (uiop:read-file-string
                        (desktop-profile-path profile :journal))))
                 (dolist (sentinel (list credential-sentinel provider-sentinel
                                         image-sentinel))
                   (test-assert
                    (not (search sentinel journal))
                    "the fault journal carries no synthetic sentinel")))
               (dolist (sentinel (list credential-sentinel provider-sentinel
                                       image-sentinel))
                 (test-assert
                  (not (desktop-mutation-view-tests--contains
                        (desktop-profile-path profile :generations) sentinel))
                  "the generation artifacts carry no synthetic sentinel")
                 (test-assert
                  (not (desktop-mutation-view-tests--contains
                        (desktop-profile-path profile :history) sentinel))
                  "the private Git artifacts carry no synthetic sentinel"))
               (test-assert
                (plusp (length
                        (desktop-mutation-view-tests--files-under
                         (desktop-profile-path profile :generations))))
                "the inspected generation artifact tree is populated")
               (setf (symbol-function 'test-desktop-mutation-target)
                     previous-function
                     *test-desktop-mutation-setting* :baseline)
               (desktop-generation-tests--clear-image-state)
               (test-assert (null (image-state-load configuration))
                            "restart after every fault replays cleanly")
               (test-assert (eq (test-desktop-mutation-target) :fault-baseline)
                            "restart keeps the confirmed parent definition effective")
               (test-assert (eq *test-desktop-mutation-setting*
                                :fault-baseline-setting)
                            "restart keeps the confirmed parent setting effective")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-agent-avatar () t)
(declaim (ftype (function () t) test-desktop-agent-avatar))

(defun test-desktop-agent-avatar ()
  "The avatar behavior the agent-driven desktop test mutates."
  :unset)

(defvar *desktop-mutation-view-tests-operation* nil
  "The operation identifier the agent-driven desktop evaluation starts.")

(-> desktop-mutation-view-tests--agent-eval
    (tool-registry tool-context list) t)
(defun desktop-mutation-view-tests--agent-eval (registry context forms)
  "Run self.eval with target desktop and FORMS in CONTEXT."
  (tool-registry-execute-call
   registry
   (json-object "namespace" "self" "name" "eval"
                "arguments" (json-encode
                             (json-object "forms" (apply #'vector forms)
                                          "target" "desktop")))
   context))

(-> desktop-mutation-view-tests--global-state (list) list)
(defun desktop-mutation-view-tests--global-state (variables)
  "Return VARIABLES' global values for later restoration."
  (mapcar (lambda (variable)
            (cons variable (sb-ext:symbol-global-value variable)))
          variables))

(-> desktop-mutation-view-tests--publish-image-globals () null)
(defun desktop-mutation-view-tests--publish-image-globals ()
  "Copy the current image-state bindings into their process-global cells."
  (dolist (variable *desktop-commit-tests--global-image-state*)
    (setf (sb-ext:symbol-global-value variable) (symbol-value variable)))
  nil)

(-> desktop-mutation-view-tests--restore-global-state (list) null)
(defun desktop-mutation-view-tests--restore-global-state (state)
  "Restore the global values captured by STATE."
  (dolist (entry state)
    (setf (sb-ext:symbol-global-value (first entry)) (rest entry)))
  nil)

(-> test-desktop-mutation-view-agent-e2e () null)
(defun test-desktop-mutation-view-agent-e2e ()
  "Drive a durable avatar commit, supervised rollback, and replay through self.eval."
  (let* ((previous-function                             (symbol-function 'test-desktop-mutation-target))
         (previous-avatar                               (symbol-function 'test-desktop-agent-avatar))
         (previous-setting                              *test-desktop-mutation-setting*)
         (target-key                                    (definition-key '(defun test-desktop-mutation-target () nil)))
         (credential-sentinel                           "credential-desktop-agent-synthetic-31e")
         (provider-sentinel                             "provider-desktop-agent-synthetic-b72")
         (image-sentinel                                "image-desktop-agent-synthetic-f19")
         (sensitive                                     credential-sentinel)
         (real-image-state-load                         (symbol-function 'image-state-load))
         (*provider-active-credential-values*
           (list credential-sentinel provider-sentinel image-sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (unwind-protect
         (world-server-tests--call
          (lambda (server configuration root)
            (let* ((home       (merge-pathnames "agent-home/" root))
                   (xdg-data   (merge-pathnames "agent-data/" root))
                   (xdg-state  (merge-pathnames "agent-state/" root))
                   (xdg-config (merge-pathnames "agent-config/" root))
                   (cache      (merge-pathnames "agent-cache/" root))
                   (runtime    (merge-pathnames "agent-runtime/" root)))
              (dolist (directory (list home xdg-data xdg-state xdg-config cache
                                       runtime))
                (ensure-directories-exist directory))
              (with-test-environment
                  (("TASK8_SENTINEL_A" credential-sentinel)
                   ("TASK8_SENTINEL_B" provider-sentinel)
                   ("TASK8_SENTINEL_C" image-sentinel)
                   ("HOME" (namestring home))
                   ("XDG_DATA_HOME" (namestring xdg-data))
                   ("XDG_STATE_HOME" (namestring xdg-state))
                   ("XDG_CONFIG_HOME" (namestring xdg-config))
                   ("XDG_CACHE_HOME" (namestring cache))
                   ("XDG_RUNTIME_DIR" (namestring runtime))
                   ("AUTOLITH_SBCL" (namestring sb-ext:*runtime-pathname*)))
                (let* ((profile
                         (desktop-profile-create
                          :profile     "agent"
                          :source-root (asdf:system-source-directory :autolith)))
                       (desktop-configuration
                         (desktop-profile-configuration profile))
                       (global-state
                         (desktop-mutation-view-tests--global-state
                          *desktop-commit-tests--global-image-state*)))
                  (unwind-protect
                       (progn
                         (dolist (variable *desktop-commit-tests--global-image-state*)
                           (setf (sb-ext:symbol-global-value variable) nil))
                         (funcall real-image-state-load desktop-configuration)
                         (desktop-mutation-view-tests--publish-image-globals)
                         (let* ((entry
                                  (world-client-entry configuration))
                                (channel
                                  (getf (rest (world-server-tests--open
                                               entry
                                               (world-tests--workspace
                                                root "desktop-agent-e2e")))
                                        :session-id))
                                (host        (world-server--find-host server channel))
                                (application (world-host-application host))
                                (subscription
                                  (desktop-subscription-create
                                   configuration (desktop-projection-create)
                                   :identifier channel))
                                (controller
                                  (desktop-generation-tests--controller
                                   profile
                                   :probe #'desktop-replay-probe))
                                (registry    (make-default-tool-registry
                                              :configuration configuration))
                                (observer
                                  (callback-agent-observer-create
                                   :client-evaluation-callback
                                   (lambda (sources
                                            &key restart-name
                                              restart-value-source target)
                                     (application-evaluate-on-client
                                      application sources
                                      :restart-name         restart-name
                                      :restart-value-source restart-value-source
                                      :target               (or target :client)))))
                                (context
                                  (make-instance 'tool-context
                                                 :configuration configuration
                                                 :worker        nil
                                                 :conversation
                                                 (conversation-create
                                                  configuration
                                                  :identifier "desktop-agent-e2e")
                                                 :registry      registry
                                                 :observer      observer))
                                (workspace
                                  (desktop-generation-tests--workspace-state
                                   desktop-configuration)))
                          (unwind-protect
                               (progn
                                 (desktop-subscription-attach subscription)
                                 (test-assert
                                  (desktop-mutation-view-tests--mutable-client
                                   application)
                                  "the agent has one eligible desktop attachment")
                                 (setf *desktop-process-profile*    profile
                                       *desktop-process-controller* controller)
                                 (let ((baseline-id
                                         (desktop-generation-tests--commit
                                          profile
                                          (desktop-generation-tests--controller profile)
                                          "(defun test-desktop-agent-avatar () :v1)"
                                          :setting ":agent-baseline-setting"
                                          :title   "Agent avatar baseline")))
                                   (test-assert
                                    (eq (test-desktop-agent-avatar) :v1)
                                    "the confirmed avatar baseline is live")
                                   (let ((result
                                           (desktop-mutation-view-tests--agent-eval
                                            registry context
                                            (list
                                             "(desktop-mutation-define (desktop-process-profile) \"(defun test-desktop-agent-avatar () :v2)\")"
                                             "(setf *desktop-mutation-view-tests-operation* (desktop-commit-async (desktop-process-controller) \"Agent avatar v2\"))"))))
                                     (test-assert
                                      (tool-result-success-p result)
                                      "self.eval target desktop defines and commits durably")
                                     (test-assert
                                      (desktop-commit-tests--wait-state
                                       controller
                                       *desktop-mutation-view-tests-operation*
                                       :states '(:succeeded) :timeout 180)
                                      "the real clean probe publishes the avatar generation")
                                     (test-assert
                                      (eq (test-desktop-agent-avatar) :v2)
                                      "the durable avatar definition is live"))
                                   (test-assert
                                    (string= (desktop-generation-tests--current-id
                                              profile)
                                             *desktop-mutation-view-tests-operation*)
                                    "the probed avatar generation is selected")
                                   (let ((result
                                           (desktop-mutation-view-tests--agent-eval
                                            registry context
                                            (list
                                             (format nil
                                                     "(progn (desktop-generation-rollback (desktop-process-profile) ~S) (desktop-commit-request-restart (desktop-process-controller) :reason \"Agent rollback.\" :generation ~S))"
                                                     baseline-id baseline-id)))))
                                     (test-assert
                                      (tool-result-success-p result)
                                      "self.eval target desktop selects the confirmed ancestor")
                                     (test-assert
                                      (string= baseline-id
                                               (desktop-generation-tests--current-id
                                                profile))
                                      "the confirmed ancestor becomes the durable selection")
                                     (test-assert
                                      (eq (test-desktop-agent-avatar) :v2)
                                      "rollback does not change the running heap before restart")
                                     (let ((request
                                             (funcall
                                              (desktop-child-restart-request-function
                                               controller))))
                                       (test-assert
                                        (and request
                                             (string= baseline-id
                                                      (getf request :generation)))
                                        "rollback requests the supervised restart"))
                                    (let* ((wrapper
                                             (merge-pathnames
                                              "supervised-child.sh" root))
                                           (pidfile
                                             (merge-pathnames
                                              "supervised-child.pid" root))
                                           (logfile
                                             (merge-pathnames
                                              "supervised-child.log" root))
                                           (runtime
                                             (namestring
                                              sb-ext:*runtime-pathname*))
                                           (script
                                             (namestring
                                              (merge-pathnames
                                               "script/caprilith-desktop.lisp"
                                               (asdf:system-source-directory
                                                :autolith))))
                                           (stripped
                                             (format
                                              nil "~{~A~^ ~}"
                                              (loop
                                                for entry in (sb-ext:posix-environ)
                                                for split = (position #\= entry)
                                                for name = (subseq entry 0 split)
                                                when (desktop-replay-probe--sensitive-variable-p
                                                      name)
                                                  collect (format nil "-u ~A" name)))))
                                      (with-open-file (stream wrapper
                                                              :direction         ':output
                                                              :if-exists         ':supersede
                                                              :if-does-not-exist ':create)
                                        (format stream
                                                "#!/usr/bin/env bash~%echo $$ > ~A~%printf 'SENTINEL-ENV %s %s %s\\n' \"${TASK8_SENTINEL_A:+yes}\" \"${TASK8_SENTINEL_B:+yes}\" \"${TASK8_SENTINEL_C:+yes}\" >> ~A~%exec env ~A ~A --script ~A --profile agent --smoke-test > >(tee -a ~A) 2>&1~%"
                                                (namestring pidfile)
                                                (namestring logfile)
                                                stripped runtime script
                                                (namestring logfile)))
                                      (uiop:run-program (list "chmod" "+x"
                                                              (namestring wrapper)))
                                      (test-assert
                                       (= 0
                                          (caprilith-supervisor-run
                                           profile (list (namestring wrapper))
                                           :ready-timeout-seconds 180
                                           :retry-limit           0
                                           :sleep-function
                                           (lambda (delay)
                                             (declare (ignore delay)))))
                                       "the production supervisor runs a real selected-generation child")
                                      (let ((pid
                                              (with-open-file (stream pidfile)
                                                (read-line stream nil nil)))
                                            (log
                                              (uiop:read-file-string logfile)))
                                        (test-assert (and pid (plusp (length pid)))
                                                     "the supervised child has a real process identity")
                                        (test-assert
                                         (search (format nil "~A ~A"
                                                         *desktop-child-ready-marker*
                                                         baseline-id)
                                                 log)
                                         "the child replays and reports the selected ancestor generation")
                                        (test-assert (search "SENTINEL-ENV yes yes yes" log)
                                                     "all three synthetic sentinels reached the supervised child environment")
                                        (dolist (sentinel
                                                 (list credential-sentinel
                                                       provider-sentinel
                                                       image-sentinel))
                                          (test-assert (not (search sentinel log))
                                                       "the supervised child log carries no sentinel")
                                          (test-assert
                                           (not (search
                                                 sentinel
                                                 (uiop:read-file-string
                                                  (desktop-profile-path
                                                   profile :journal))))
                                           "the agent journal carries no sentinel")
                                          (test-assert
                                           (not (desktop-mutation-view-tests--contains
                                                 (desktop-profile-path profile :generations)
                                                 sentinel))
                                           "the agent generation artifacts carry no sentinel")
                                          (test-assert
                                           (not (desktop-mutation-view-tests--contains
                                                 (desktop-profile-path profile :history)
                                                 sentinel))
                                           "the agent private Git carries no sentinel")
                                          (test-assert
                                           (not (desktop-mutation-view-tests--contains
                                                 cache sentinel))
                                           "the real probe/process cache carries no sentinel")))
                                      (test-assert
                                       (plusp (length
                                               (desktop-mutation-view-tests--files-under
                                                cache)))
                                       "the real probe/process cache is populated"))
                                    (desktop-generation-tests--clear-image-state)
                                    (test-assert (null (funcall real-image-state-load
                                                        desktop-configuration))
                                                 "the supervised restart replays the ancestor")
                                    (desktop-mutation-view-tests--publish-image-globals)
                                    (test-assert
                                     (eq (test-desktop-agent-avatar) :v1)
                                     "observed replay restores the confirmed ancestor"))
                                  (ignore-errors (desktop-subscription-close subscription)))
                                (test-assert
                                 (equal (desktop-generation-tests--workspace-state
                                         desktop-configuration)
                                        workspace)
                                 "the agent-driven mutation never changes workspace Git")
                                (test-assert
                                 (not (search sensitive
                                              (uiop:read-file-string
                                               (desktop-profile-path profile :journal))))
                                 "the agent journal carries no synthetic credential")
                                (test-assert
                                 (not (desktop-mutation-view-tests--contains
                                       (desktop-profile-path profile :history) sensitive))
                                 "the agent private Git carries no synthetic credential"))
                           (setf *desktop-process-profile* nil
                                 *desktop-process-controller* nil)
                           (desktop-mutation-view-tests--restore-global-state
                            global-state))))))))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            (symbol-function 'test-desktop-agent-avatar) previous-avatar
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> desktop-mutation-view-tests--probe-log-file-p (pathname) boolean)
(defun desktop-mutation-view-tests--probe-log-file-p (pathname)
  "Return true when PATHNAME is a raw replay-probe log file."
  (string= "replay-probe.log" (file-namestring pathname)))

(-> test-desktop-mutation-view-probe-log-privacy () null)
(defun test-desktop-mutation-view-probe-log-privacy ()
  "A real clean probe with three sentinels writes no raw log or sentinel artifact."
  (let* ((credential-sentinel                           "credential-desktop-probe-log-privacy-4b1")
         (provider-sentinel                             "provider-desktop-probe-log-privacy-8e2")
         (image-sentinel                                "image-desktop-probe-log-privacy-2c3")
         (*provider-active-credential-values*
           (list credential-sentinel provider-sentinel image-sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (desktop-probe-tests--call-with-profile
     (lambda (profile)
       (let ((configuration (desktop-profile-configuration profile)))
         (with-test-environment
             (("TASK8_SENTINEL_A" credential-sentinel)
              ("TASK8_SENTINEL_B" provider-sentinel)
              ("TASK8_SENTINEL_C" image-sentinel))
           (let* ((identifier (make-identifier))
                  (script
                    (desktop-probe-tests--candidate
                     configuration identifier
                     (format nil
                             "(format t \"SENTINEL-PRESENT ~~A ~~A ~~A~~%\"~% ~
                              (if (uiop:getenv \"TASK8_SENTINEL_A\") \"yes\" \"no\")~% ~
                              (if (uiop:getenv \"TASK8_SENTINEL_B\") \"yes\" \"no\")~% ~
                              (if (uiop:getenv \"TASK8_SENTINEL_C\") \"yes\" \"no\"))~% ~
                            (error \"SENTINEL-LEAK ~~A ~~A ~~A\"~% ~
                              (uiop:getenv \"TASK8_SENTINEL_A\")~% ~
                              (uiop:getenv \"TASK8_SENTINEL_B\")~% ~
                              (uiop:getenv \"TASK8_SENTINEL_C\"))")))
                  (condition
                    (handler-case
                        (progn (desktop-replay-probe profile script identifier)
                               nil)
                      (image-commit-error (error) error)))
                  (directory  (image-commit--directory configuration identifier))
                  (cache      (uiop:ensure-directory-pathname
                               (uiop:getenv "XDG_CACHE_HOME")))
                  (artifacts
                    (append
                     (desktop-mutation-view-tests--files-under directory)
                     (desktop-mutation-view-tests--files-under cache)))
                  (text       (and condition (princ-to-string condition))))
             (test-assert condition
                          "the real probe reports the child failure")
             (test-assert (and text (search "SENTINEL-PRESENT yes yes yes" text))
                          "all three synthetic sentinels reached the real probe child")
             (test-assert (and text (search "[REDACTED]" text))
                          "the real probe diagnostics are redacted")
             (dolist (sentinel (list credential-sentinel provider-sentinel
                                     image-sentinel))
               (test-assert (and text (not (search sentinel text)))
                            "the real probe diagnostics carry no sentinel"))
             (test-assert (plusp (length (desktop-mutation-view-tests--files-under
                                          cache)))
                          "the real probe child populated a cache/process tree")
             (test-assert (notany #'desktop-mutation-view-tests--probe-log-file-p
                                  artifacts)
                          "the real probe composition writes no raw replay-probe.log")
             (dolist (file artifacts)
               (let ((content (handler-case
                                  (uiop:read-file-string file)
                                (error () ""))))
                 (dolist (sentinel (list credential-sentinel provider-sentinel
                                         image-sentinel))
                   (test-assert (not (search sentinel content))
                                "probe cache and candidate artifacts carry no sentinel"))))))))))
  nil)
