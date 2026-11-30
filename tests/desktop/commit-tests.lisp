(in-package #:autolith)

;;;; -- Asynchronous Desktop Commit Tests --

(-> desktop-commit-tests--checker (function) callback-mutation-checker)
(defun desktop-commit-tests--checker (callback)
  "Return a checker invoking CALLBACK with each effective proposed record."
  (make-instance 'callback-mutation-checker :active-callback callback))

(-> desktop-commit-tests--wait-state
    (desktop-commit-controller string &key (:states list) (:timeout number))
    boolean)
(defun desktop-commit-tests--wait-state
    (controller operation-id &key states timeout)
  "Wait until OPERATION-ID's status names one of STATES, or timeout."
  (task-tests--wait-until
   (lambda ()
     (member (getf (desktop-commit-status controller operation-id) :state)
             states
             :test #'eq))
   timeout))

(-> desktop-commit-tests--operation-records
    (configuration string)
    list)
(defun desktop-commit-tests--operation-records (configuration operation-id)
  "Return CONFIGURATION's image-commit journal records for OPERATION-ID."
  (remove-if-not
   (lambda (record)
     (and (eq (first record) :mutation)
          (eq (getf (rest record) :kind) :image-commit)
          (string= (getf (rest record) :id) operation-id)))
   (mutation-journal-read-records configuration)))

(-> desktop-commit-tests--operation-results
    (configuration string)
    list)
(defun desktop-commit-tests--operation-results (configuration operation-id)
  "Return OPERATION-ID's journaled result keywords in append order."
  (loop for record in (desktop-commit-tests--operation-records
                       configuration operation-id)
        collect (getf (rest record) :result)))

(defparameter *desktop-commit-tests--global-image-state*
  '(*image-state-initialized-p*
    *active-image-commit-identifier*
    *active-image-history-commit*
    *active-image-lineage-identifier*
    *image-replay-skips*)
  "The process-global image state a publishing worker must leave updated.")

(-> desktop-commit-tests--call-with-global-profile (function) t)
(defun desktop-commit-tests--call-with-global-profile (function)
  "Call FUNCTION with a fresh profile whose image state is process-global.

Unlike the mutation fixture, this fixture installs no dynamic bindings, so a
worker's `setf` of the publisher-mutable image specials reaches the caller."
  (test-call-with-temporary-root
   (lambda (root)
     (with-test-environment
         (("XDG_RUNTIME_DIR" (namestring (merge-pathnames "runtime/" root))))
       (let ((previous
               (mapcar
                (lambda (variable)
                  (cons variable (sb-ext:symbol-global-value variable)))
                *desktop-commit-tests--global-image-state*)))
         (unwind-protect
              (let ((profile (desktop-mutation-tests--profile :root root)))
                (dolist (variable *desktop-commit-tests--global-image-state*)
                  (setf (sb-ext:symbol-global-value variable) nil))
                (image-state-load (desktop-profile-configuration profile))
                (funcall function profile))
           (dolist (entry previous)
             (setf (sb-ext:symbol-global-value (first entry)) (rest entry)))))))))

(-> test-desktop-commit-async-status () null)
(defun test-desktop-commit-async-status ()
  "Return an operation identifier while a blocking publication still runs."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (entered           (sb-thread:make-semaphore))
        (release           (sb-thread:make-semaphore)))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (desktop-mutation-define
             profile "(defun test-desktop-mutation-target () :pending)")
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (sb-thread:signal-semaphore entered)
                        (sb-thread:wait-on-semaphore release :timeout 30)
                        :published))))
              (let* ((started      (get-internal-real-time))
                     (operation-id (desktop-commit-async
                                    controller "Install pending definition"))
                     (elapsed      (/ (- (get-internal-real-time) started)
                                      internal-time-units-per-second)))
                (test-assert (non-empty-string-p operation-id)
                             "asynchronous commit returns its operation identifier")
                (test-assert (< elapsed 5)
                             "asynchronous commit returns before publication completes")
                (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                             "publication begins")
                (test-assert
                 (eq (getf (desktop-commit-status controller operation-id) :state)
                     :running)
                 "status reports running while publication holds")
                (sb-thread:signal-semaphore release)
                (test-assert
                 (desktop-commit-tests--wait-state
                  controller operation-id :states '(:succeeded) :timeout 10)
                 "status reports success after publication completes")
                (test-assert
                 (equal (desktop-commit-tests--operation-results
                         configuration operation-id)
                        '(:committed))
                 "success appends exactly one committed result")))))
      (sb-thread:signal-semaphore release)
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-checker-is-focused () null)
(defun test-desktop-commit-checker-is-focused ()
  "Check only the effective proposed desktop records, never the full suite."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (seen              nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let ((definition-source
                    "(defun test-desktop-mutation-target () :checked)")
                  (setting-source "':checked"))
              (desktop-mutation-define profile definition-source)
              (desktop-mutation-set profile
                                    "*TEST-DESKTOP-MUTATION-SETTING*"
                                    setting-source)
              (let* ((controller
                       (desktop-commit-controller-create
                        profile
                        :checker
                        (desktop-commit-tests--checker
                         (lambda (configuration source)
                           (declare (ignore configuration))
                           (push source seen)
                           ""))
                        :publish-function
                        (lambda (controller operation-id title)
                          (declare (ignore controller operation-id title))
                          :published)))
                     (operation-id
                       (desktop-commit-async controller "Focused checks")))
                (test-assert
                 (desktop-commit-tests--wait-state
                  controller operation-id :states '(:succeeded) :timeout 10)
                 "focused checks permit publication")
                (test-assert (equal (reverse seen)
                                    (list definition-source setting-source))
                             "the checker receives only effective proposed records")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-check-failure-restores-live-state () null)
(defun test-desktop-commit-check-failure-restores-live-state ()
  "Discard every effective pending edit and restore prior behavior on check failure."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (published-p       nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (setf *test-desktop-mutation-setting* :baseline)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         (error "focused behavioral check failed")))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (setf published-p t)
                        :published))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :mutated)")
              (desktop-mutation-set profile
                                    "*TEST-DESKTOP-MUTATION-SETTING*"
                                    ":changed")
              (let* ((operation-id
                       (desktop-commit-async controller "Failing check"))
                     (status
                       (progn
                         (test-assert
                          (desktop-commit-tests--wait-state
                           controller operation-id :states '(:failed) :timeout 10)
                          "check failure finishes the operation")
                         (desktop-commit-status controller operation-id))))
                (test-assert (eq (test-desktop-mutation-target)
                                 :baseline-for-desktop-mutation)
                             "check failure restores the exact prior function")
                (test-assert (eq *test-desktop-mutation-setting* :baseline)
                             "check failure restores the exact prior setting")
                (test-assert (null (image-commit-pending-records configuration))
                             "check failure discards every effective pending edit")
                (test-assert (not published-p)
                             "check failure never publishes")
                (test-assert (getf status :restored-p)
                             "check failure reports exact restoration")
                (test-assert
                 (equal (desktop-commit-tests--operation-results
                         configuration operation-id)
                        '(:failed))
                 "check failure appends no committed result")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-publication-failure-restores-live-state () null)
(defun test-desktop-commit-publication-failure-restores-live-state ()
  "Discard every effective pending edit and restore prior behavior on publish failure."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (setf *test-desktop-mutation-setting* :baseline)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (unless (and (eq (test-desktop-mutation-target) :mutated)
                                     (eq *test-desktop-mutation-setting* :changed))
                          (error "publication did not observe the installed edits"))
                        (error "synthetic publication failure")))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :mutated)")
              (desktop-mutation-set profile
                                    "*TEST-DESKTOP-MUTATION-SETTING*"
                                    ":changed")
              (let* ((operation-id
                       (desktop-commit-async controller "Failing publication"))
                     (status
                       (progn
                         (test-assert
                          (desktop-commit-tests--wait-state
                           controller operation-id :states '(:failed) :timeout 10)
                          "publication failure finishes the operation")
                         (desktop-commit-status controller operation-id))))
                (test-assert (eq (test-desktop-mutation-target)
                                 :baseline-for-desktop-mutation)
                             "publication failure restores the exact prior function")
                (test-assert (eq *test-desktop-mutation-setting* :baseline)
                             "publication failure restores the exact prior setting")
                (test-assert (null (image-commit-pending-records configuration))
                             "publication failure discards every effective pending edit")
                (test-assert (getf status :restored-p)
                             "publication failure reports exact restoration")
                (test-assert
                 (equal (desktop-commit-tests--operation-results
                         configuration operation-id)
                        '(:failed))
                 "publication failure appends no committed result")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-serializes-mutations () null)
(defun test-desktop-commit-serializes-mutations ()
  "Hold live-mutation serialization across publication while status stays responsive."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (entered           (sb-thread:make-semaphore))
        (release           (sb-thread:make-semaphore))
        (attempted         (sb-thread:make-semaphore))
        (mutation-done-p   nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (setf *test-desktop-mutation-setting* :baseline)
            (let* ((controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (sb-thread:signal-semaphore entered)
                        (sb-thread:wait-on-semaphore release :timeout 30)
                        :published))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :pending)")
              (let ((operation-id (desktop-commit-async controller "Serialized commit")))
                (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                             "publication holds live-mutation serialization")
                (let ((mutation-thread
                        (sb-thread:make-thread
                         (lambda ()
                           (sb-thread:signal-semaphore attempted)
                           (desktop-mutation-set
                            profile "*TEST-DESKTOP-MUTATION-SETTING*" ":second")
                           (setf mutation-done-p t))
                         :name "Autolith desktop commit test mutation")))
                  (test-assert (sb-thread:wait-on-semaphore attempted :timeout 10)
                               "the concurrent mutation begins")
                  (sleep 0.2)
                  (test-assert (not mutation-done-p)
                               "the concurrent mutation waits for publication")
                  (test-assert
                   (eq (getf (desktop-commit-status controller operation-id) :state)
                       :running)
                   "status stays responsive during live-mutation serialization")
                  (sb-thread:signal-semaphore release)
                  (sb-thread:join-thread mutation-thread)
                  (test-assert mutation-done-p
                               "the concurrent mutation proceeds after publication")
                  (test-assert (eq *test-desktop-mutation-setting* :second)
                               "the concurrent mutation applies its exact value")
                  (test-assert
                   (desktop-commit-tests--wait-state
                    controller operation-id :states '(:succeeded) :timeout 10)
                   "the serialized commit succeeds"))))))
      (sb-thread:signal-semaphore release)
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-disconnect-status () null)
(defun test-desktop-commit-disconnect-status ()
  "An abandoned client evaluation leaves no false success; reconnect sees the truth."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (entered           (sb-thread:make-semaphore))
        (release           (sb-thread:make-semaphore))
        (operation-id      nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (desktop-mutation-define
             profile "(defun test-desktop-mutation-target () :pending)")
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (sb-thread:signal-semaphore entered)
                        (sb-thread:wait-on-semaphore release :timeout 30)
                        :published))))
              (sb-thread:join-thread
               (sb-thread:make-thread
                (lambda ()
                  (setf operation-id
                        (desktop-commit-async controller "Abandoned status")))
                :name "Autolith desktop abandoned client"))
              (test-assert (non-empty-string-p operation-id)
                           "the abandoned client received its operation identifier")
              (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                           "publication runs after the client evaluation ends")
              (test-assert (null (member :committed
                                         (desktop-commit-tests--operation-results
                                          configuration operation-id)
                                         :test #'eq))
                           "an abandoned evaluation inserts no false success")
              (sb-thread:signal-semaphore release)
              (test-assert
               (desktop-commit-tests--wait-state
                controller operation-id :states '(:succeeded) :timeout 10)
               "reconnect observes the actual controller state")
              (test-assert
               (equal (desktop-commit-tests--operation-results
                       configuration operation-id)
                      '(:committed))
               "reconnect observes exactly one real committed result"))))
      (sb-thread:signal-semaphore release)
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-output-redaction () null)
(defun test-desktop-commit-output-redaction ()
  "Render synthetic credential-like checker output only redacted and bounded."
  (let* ((previous-function                             (symbol-function 'test-desktop-mutation-target))
         (target-key                                    (definition-key '(defun test-desktop-mutation-target () nil)))
         (sentinel                                      "sk-desktop-commit-synthetic-sentinel-7c41")
         (*provider-active-credential-values*           (list sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         (format nil "provider echoed ~A" sentinel)))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        :published))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :pending)")
              (let* ((operation-id (desktop-commit-async controller "Redacted report"))
                     (status
                       (progn
                         (test-assert
                          (desktop-commit-tests--wait-state
                           controller operation-id :states '(:succeeded) :timeout 10)
                          "the redacted commit succeeds")
                         (desktop-commit-status controller operation-id))))
                (test-assert (search "[REDACTED]" (getf status :report))
                             "status renders checker output redacted")
                (test-assert (not (search sentinel (princ-to-string status)))
                             "status contains no raw checker output")
                (test-assert (<= (length (getf status :report)) 4000)
                             "status bounds checker output")
                (test-assert
                 (not (search sentinel
                              (uiop:read-file-string
                               (desktop-profile-path profile :journal))))
                 "the journal contains no raw checker output")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-restoration-failure-requests-restart () null)
(defun test-desktop-commit-restoration-failure-requests-restart ()
  "Request the prior generation instead of faking recovery when restoration fails."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (identifier        nil)
        (exact-undo        nil)
        (published-p       nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((record
                     (desktop-mutation-define
                      profile "(defun test-desktop-mutation-target () :mutated)")))
              (setf identifier (getf (rest record) :id)
                    exact-undo (gethash identifier *exploratory-undo-actions*)
                    (gethash identifier *exploratory-undo-actions*)
                    (lambda () (error "synthetic restoration failure")))
              (let* ((controller
                       (desktop-commit-controller-create
                        profile
                        :checker
                        (desktop-commit-tests--checker
                         (lambda (configuration source)
                           (declare (ignore configuration source))
                           (error "focused behavioral check failed")))
                        :publish-function
                        (lambda (controller operation-id title)
                          (declare (ignore controller operation-id title))
                          (setf published-p t)
                          :published)))
                     (operation-id
                       (desktop-commit-async controller "Unrestorable failure")))
                (test-assert
                 (desktop-commit-tests--wait-state
                  controller operation-id :states '(:failed) :timeout 10)
                 "restoration failure finishes the operation")
                (let ((status (desktop-commit-status controller operation-id)))
                  (test-assert (getf status :restart-requested-p)
                               "restoration failure requests a launcher restart")
                  (test-assert (not (getf status :restored-p))
                               "restoration failure does not claim restoration"))
                (test-assert (not published-p)
                             "restoration failure never publishes")
                (let ((request
                        (desktop-commit-controller-restart-request controller)))
                  (test-assert request
                               "the controller retains a restart request")
                  (test-assert (string= (getf request :operation-id) operation-id)
                               "the restart request names its operation")
                  (test-assert (member :generation request)
                               "the restart request names the prior selected generation"))))))
      (when identifier
        (if exact-undo
            (setf (gethash identifier *exploratory-undo-actions*) exact-undo)
            (remhash identifier *exploratory-undo-actions*)))
      (when exact-undo
        (handler-case (funcall exact-undo)
          (error () nil)))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-publishes-image-state () null)
(defun test-desktop-commit-publishes-image-state ()
  "A worker publication updates process image state and consumes its records."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-commit-tests--call-with-global-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller))
                        (let ((*image-commit-replay-probe-function*
                                (lambda (configuration script identifier)
                                  (declare (ignore configuration script
                                                   identifier))
                                  nil)))
                          (image-commit-publish
                           configuration
                           :title      title
                           :mutation-records
                           (image-commit-effective-pending-records
                            configuration)
                           :identifier operation-id))))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :published)")
              (let ((operation-id
                      (desktop-commit-async controller "Publish image state")))
                (test-assert
                 (desktop-commit-tests--wait-state
                  controller operation-id
                  :states '(:succeeded) :timeout 10)
                 "the publishing commit succeeds")
                (test-assert
                 (string= (sb-ext:symbol-global-value
                           '*active-image-commit-identifier*)
                          operation-id)
                 "the caller observes the published image identifier")
                (test-assert
                 (non-empty-string-p
                  (sb-ext:symbol-global-value '*active-image-history-commit*))
                 "the caller observes the published history commit")
                (test-assert
                 (null (sb-ext:symbol-global-value '*image-replay-skips*))
                 "the caller observes the published replay skips")
                (test-assert
                 (null (image-commit-pending-records configuration))
                 "published records are no longer pending for a later commit")
                (let ((current (image-commit-current configuration)))
                  (test-assert
                   (and current
                        (string= (image-commit-identifier current) operation-id))
                   "the caller observes the published private commit"))))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-post-publication-journal-failure () null)
(defun test-desktop-commit-post-publication-journal-failure ()
  "A failed final result append is not a transaction failure after publication."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (original-append   (symbol-function 'mutation-journal-append))
        (published-p       nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id title))
                        (setf published-p t)
                        :published))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :published)")
              (test-call-with-function-replacements
               (list
                (list 'mutation-journal-append
                      (lambda (configuration record)
                        (if (and (eq (first record) :mutation)
                                 (eq (getf (rest record) :kind) :image-commit)
                                 (eq (getf (rest record) :result) :committed))
                            (error "synthetic final result failure")
                            (funcall original-append configuration record)))))
               (lambda ()
                 (let ((operation-id
                         (desktop-commit-async
                          controller "Unconfirmed publication")))
                   (test-assert
                    (desktop-commit-tests--wait-state
                     controller operation-id
                     :states '(:published-unconfirmed) :timeout 10)
                    "a post-publication append failure reports unconfirmed")
                   (let ((status (desktop-commit-status
                                  controller operation-id)))
                     (test-assert published-p
                                  "the injected publisher completed")
                     (test-assert (getf status :published-p)
                                  "status records the completed publication")
                     (test-assert (getf status :result-unconfirmed-p)
                                  "status records the unconfirmed result")
                     (test-assert (not (getf status :restored-p))
                                  "status claims no restoration after publication"))
                   (test-assert
                    (eq (test-desktop-mutation-target) :published)
                    "post-publication failure discards no live edit")
                   (test-assert
                    (not (null (image-commit-pending-records configuration)))
                    "post-publication failure leaves pending selection unchanged")
                   (test-assert
                    (null (desktop-commit-tests--operation-results
                           configuration operation-id))
                    "post-publication failure appends no false result")))))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-title-redaction () null)
(defun test-desktop-commit-title-redaction ()
  "Bound and redact a secret-like commit title in status, publisher and journal."
  (let* ((previous-function                             (symbol-function 'test-desktop-mutation-target))
         (target-key                                    (definition-key '(defun test-desktop-mutation-target () nil)))
         (sentinel                                      "sk-desktop-commit-title-sentinel-3b92")
         (*provider-active-credential-values*           (list sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]")
         (publisher-title                               nil)
         (published-p                                   nil))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((controller
                     (desktop-commit-controller-create
                      profile
                      :checker
                      (desktop-commit-tests--checker
                       (lambda (configuration source)
                         (declare (ignore configuration source))
                         ""))
                      :publish-function
                      (lambda (controller operation-id title)
                        (declare (ignore controller operation-id))
                        (setf publisher-title title
                              published-p     t)
                        :published))))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :published)")
              (let* ((operation-id
                       (desktop-commit-async
                        controller (format nil "Commit ~A" sentinel)))
                     (status
                       (progn
                         (test-assert
                          (desktop-commit-tests--wait-state
                           controller operation-id
                           :states '(:succeeded) :timeout 10)
                          "the titled commit succeeds")
                         (desktop-commit-status controller operation-id))))
                (test-assert published-p
                             "the publisher received a safe title")
                (test-assert (search "[REDACTED]" (getf status :title))
                             "status renders the title redacted")
                (test-assert (not (search sentinel (princ-to-string status)))
                             "status contains no raw title")
                (test-assert (not (search sentinel publisher-title))
                             "the publisher receives no raw title")
                (test-assert
                 (not (search sentinel
                              (uiop:read-file-string
                               (desktop-profile-path profile :journal))))
                 "the journal contains no raw title")))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)
