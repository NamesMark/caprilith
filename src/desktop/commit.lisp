(in-package #:autolith)

;;;; -- Asynchronous Checked Desktop Commits --

(defparameter *desktop-commit-report-limit* 4000
  "The maximum characters retained from focused check output.")

(defparameter *desktop-commit-condition-limit* 2000
  "The maximum characters retained from a commit failure condition.")

(defparameter *desktop-commit-diff-limit* 8000
  "The maximum characters rendered for a controller's pending diff.")

(defparameter *desktop-commit-title-limit* 200
  "The maximum characters retained from a commit title.")

(defparameter *desktop-commit-environment-variables*
  '(*image-state-initialized-p*
    *active-image-lineage-identifier*
    *provider-active-credential-values*
    *provider-active-credential-redaction-marker*)
  "The read-only running image state a commit worker must inherit from its caller.

The publisher-mutable image specials stay process-global, so a successful
publication reaches every thread instead of being discarded with the worker's
dynamic bindings.")

(defvar *desktop-process-profile* nil
  "The desktop profile the current child process owns, for client-local evaluation.")

(defvar *desktop-process-controller* nil
  "The desktop commit controller the current child process owns, for client-local evaluation.")

(-> desktop-process-profile () (option desktop-profile))
(defun desktop-process-profile ()
  "Return the desktop profile this desktop child process owns."
  *desktop-process-profile*)

(-> desktop-process-controller () (option desktop-commit-controller))
(defun desktop-process-controller ()
  "Return the commit controller this desktop child process owns."
  *desktop-process-controller*)

(defclass desktop-commit-controller ()
  ((profile
    :initarg       :profile
    :reader        desktop-commit-controller-profile
    :type          desktop-profile
    :documentation "The profile whose pending mutations this controller commits.")
   (checker
    :initarg       :checker
    :reader        desktop-commit-controller-checker
    :type          mutation-checker
    :documentation "The focused behavioral checker run over effective proposals.")
   (publish-function
    :initarg       :publish-function
    :reader        desktop-commit-controller-publish-function
    :documentation "The injected boundary owning candidate publication.")
   (probe-function
    :initarg       :probe-function
    :reader        desktop-commit-controller-probe-function
    :type          (option function)
    :documentation "The injected clean-process probe publication binds.")
   (status-lock
    :initform      (make-lock "Autolith desktop commit status")
    :reader        desktop-commit-controller-status-lock
    :documentation "The lock separating responsive status from serialized commits.")
   (operations
    :initform      (make-hash-table :test #'equal)
    :reader        desktop-commit-controller-operations
    :type          hash-table
    :documentation "The bounded status records retained by operation identifier.")
   (restart-request
    :initform      nil
    :accessor      desktop-commit-controller-restart-request
    :type          (option list)
    :documentation "The controller-local request to restart the prior selected generation."))
  (:documentation
   "An asynchronous checked-commit boundary over one desktop profile."))

(-> desktop-commit--safe-text (t &key (:limit integer)) string)
(defun desktop-commit--safe-text (value &key (limit 2000))
  "Render VALUE redacted under the active credential bindings and no longer than LIMIT."
  (let* ((text     (bounded-string (if (stringp value) value (princ-to-string value))
                                   :limit limit))
         (redacted (provider--sanitize-wire-string text)))
    (bounded-string (or redacted "") :limit limit)))

(-> desktop-commit--capture-environment () list)
(defun desktop-commit--capture-environment ()
  "Return the running image state a commit worker must inherit from its caller."
  (mapcar (lambda (variable)
            (cons variable (symbol-value variable)))
          *desktop-commit-environment-variables*))

(-> desktop-commit--update-operation
    (desktop-commit-controller string list)
    (option list))
(defun desktop-commit--update-operation (controller operation-id properties)
  "Merge PROPERTIES into OPERATION-ID's status record under the status lock."
  (with-lock-held ((desktop-commit-controller-status-lock controller))
    (let ((record
            (gethash operation-id
                     (desktop-commit-controller-operations controller))))
      (when record
        (loop for (key value) on properties by (partial #'nthcdr 2)
              do (setf (getf record key) value))
        (setf (gethash operation-id
                       (desktop-commit-controller-operations controller))
              record))
      record)))

(-> desktop-commit--check-records
    (desktop-commit-controller configuration list)
    string)
(defun desktop-commit--check-records (controller configuration records)
  "Run CHECKER over RECORDS' effective proposals and return bounded redacted output."
  (let ((reports nil))
    (dolist (record records)
      (push (mutation-checker-check-active
             (desktop-commit-controller-checker controller)
             configuration
             (getf (rest record) :proposed))
            reports))
    (desktop-commit--safe-text
     (format nil "~{~A~^~%~}" (nreverse reports))
     :limit *desktop-commit-report-limit*)))

(-> desktop-commit--journal-result
    (configuration string string
     &key (:mutation-identifiers list) (:result keyword) (:details list))
    list)
(defun desktop-commit--journal-result
    (configuration operation-id title
     &key mutation-identifiers result details)
  "Append OPERATION-ID's actual RESULT and bounded DETAILS to the desktop journal."
  (mutation-journal-append
   configuration
   (append
    (list :mutation
          :kind :image-commit
          :id operation-id
          :lineage   *active-image-lineage-identifier*
          :title     title
          :mutations mutation-identifiers
          :result    result)
    details)))

(-> desktop-commit--record-unconfirmed
    (desktop-commit-controller string &key (:report string) (:condition-text string))
    null)
(defun desktop-commit--record-unconfirmed
    (controller operation-id &key report condition-text)
  "Record a completed publication whose final result could not be journaled.

Publication is terminal. No live mutation is discarded and no false committed
or failed journal result is appended; Task 5 reconciliation reads this state."
  (desktop-commit--update-operation
   controller operation-id
   (list :state                :published-unconfirmed
         :report               report
         :condition            condition-text
         :published-p          t
         :result-unconfirmed-p t
         :restored-p           nil
         :restart-requested-p  nil))
  nil)

(-> desktop-commit--discard-effective (configuration) boolean)
(defun desktop-commit--discard-effective (configuration)
  "Discard every effective pending mutation, newest first; true when none remains."
  (handler-case
      (progn
        (loop for record
                = (lastcar (image-commit-effective-pending-records
                            configuration))
              while record
              do (self-discard-mutation
                  configuration
                  (getf (rest record) :id)))
        (null (image-commit-effective-pending-records configuration)))
    (error ()
      nil)))

(-> desktop-commit-controller-create
    (desktop-profile
     &key (:checker (option mutation-checker))
          (:publish-function (option function))
          (:probe-function (option function)))
    desktop-commit-controller)
(defun desktop-commit-controller-create
    (profile &key checker publish-function probe-function)
  "Return PROFILE's asynchronous commit controller with injected boundaries.

PUBLISH-FUNCTION owns candidate/parent intent and publication; it defaults to
source-only generation publication. PROBE-FUNCTION is retained for publication
to bind as its clean-process replay probe."
  (let* ((checker (or checker (make-instance 'standard-mutation-checker)))
         (publisher
           (or publish-function
               (and (fboundp 'desktop-generation-publish)
                    (symbol-function 'desktop-generation-publish)))))
    (unless (functionp publisher)
      (error 'image-commit-error
             :message   "A desktop commit controller requires a publication function."
             :tool-name "desktop commit"
             :pathname  nil
             :stage     ':validation))
    (when (and probe-function (not (functionp probe-function)))
      (error 'image-commit-error
             :message   "A desktop commit probe must be a function."
             :tool-name "desktop commit"
             :pathname  nil
             :stage     ':validation))
    (when (eq (mutation-checker-verification-scope checker) ':full)
      (error 'image-commit-error
             :message   "A desktop commit controller runs only focused checks."
             :tool-name "desktop commit"
             :pathname  nil
             :stage     ':validation))
    (make-instance 'desktop-commit-controller
                   :profile          profile
                   :checker          checker
                   :publish-function publisher
                   :probe-function   probe-function)))

(-> desktop-commit-async (desktop-commit-controller string) string)
(defun desktop-commit-async (controller title)
  "Start one checked desktop commit and return its operation identifier.

The status record exists before the worker starts, so callers observe the
operation whether or not they remain attached to the evaluation."
  (let* ((title        (desktop-commit--safe-text
                        (self-validate-commit-title title)
                        :limit *desktop-commit-title-limit*))
         (operation-id (make-identifier))
         (environment  (desktop-commit--capture-environment)))
    (with-lock-held ((desktop-commit-controller-status-lock controller))
      (setf (gethash operation-id
                     (desktop-commit-controller-operations controller))
            (list :id                   operation-id
                  :title                title
                  :state                :running
                  :effective            nil
                  :report               nil
                  :condition            nil
                  :replay-skips         nil
                  :published-p          nil
                  :result-unconfirmed-p nil
                  :restored-p           nil
                  :restart-requested-p  nil
                  :restart-generation   nil)))
    (sb-thread:make-thread
     (lambda ()
       (progv (mapcar #'first environment)
              (mapcar #'rest environment)
         (desktop-commit-run controller operation-id title)))
     :name (format nil "Autolith desktop commit ~A" operation-id))
    operation-id))

(-> desktop-commit-run (desktop-commit-controller string string) null)
(defun desktop-commit-run (controller operation-id title)
  "Check and publish CONTROLLER's effective pending edits, restoring on failure."
  (let* ((configuration
           (desktop-profile-configuration
            (desktop-commit-controller-profile controller))))
    (with-live-mutation
      (let* ((prior-generation *active-image-commit-identifier*)
             (records          (image-commit-effective-pending-records
                                configuration))
             (effective        (image-commit-effective-diff-records
                                configuration))
             (mutation-identifiers
               (mapcar (lambda (record)
                         (getf (rest record) :id))
                       records)))
        (handler-case
            (progn
              (unless effective
                (error 'image-commit-error
                       :message   "The desktop profile has no effective uncommitted mutation to commit."
                       :tool-name "desktop commit"
                       :pathname  (configuration-journal-path configuration)
                       :stage     ':validation))
              (let* ((report
                       (desktop-commit--check-records
                        controller configuration effective))
                     (published
                       (funcall
                        (desktop-commit-controller-publish-function controller)
                        controller operation-id title)))
                (handler-case
                    (let ((candidate-details
                            (when (typep published 'image-commit)
                              (list :candidate
                                    (image-commit-identifier published)
                                    :parent
                                    (image-commit-parent-identifier published)
                                    :history-commit
                                    (image-commit-history-commit published)))))
                      (desktop-commit--journal-result
                       configuration operation-id title
                       :mutation-identifiers mutation-identifiers
                       :result               :committed
                       :details              candidate-details)
                      (desktop-commit--update-operation
                       controller operation-id
                       (list :state                :succeeded
                             :effective            (length effective)
                             :report               report
                             :replay-skips
                             (and (typep published 'image-commit)
                                  (desktop-generation-probe-skips
                                   (image-commit-identifier published)))
                             :published-p          t
                             :result-unconfirmed-p nil)))
                  (error (condition)
                    (desktop-commit--record-unconfirmed
                     controller operation-id
                     :report report
                     :condition-text
                     (desktop-commit--safe-text
                      (condition--report-text
                       condition :limit *desktop-commit-condition-limit*)
                      :limit *desktop-commit-condition-limit*))))))
          (error (condition)
            (let* ((condition-text
                     (desktop-commit--safe-text
                      (condition--report-text
                       condition :limit *desktop-commit-condition-limit*)
                      :limit *desktop-commit-condition-limit*))
                   (restored-p
                     (desktop-commit--discard-effective configuration))
                   (restart-p (not restored-p)))
              (when restart-p
                (with-lock-held
                    ((desktop-commit-controller-status-lock controller))
                  (setf (desktop-commit-controller-restart-request controller)
                        (list :operation-id operation-id
                              :generation   prior-generation
                              :reason       condition-text))))
              (handler-case
                  (desktop-commit--journal-result
                   configuration operation-id title
                   :mutation-identifiers mutation-identifiers
                   :result               :failed
                   :details              (list :condition           condition-text
                                               :restored-p          restored-p
                                               :restart-requested-p restart-p))
                (error () nil))
              (desktop-commit--update-operation
               controller operation-id
               (list :state                :failed
                     :effective            (length effective)
                     :condition            condition-text
                     :published-p          nil
                     :result-unconfirmed-p nil
                     :restored-p           restored-p
                     :restart-requested-p  restart-p
                     :restart-generation   (and restart-p prior-generation)))))))))
  nil)

(-> desktop-commit-status
    (desktop-commit-controller string)
    (option list))
(defun desktop-commit-status (controller operation-id)
  "Return a bounded status snapshot for OPERATION-ID, or NIL when unknown.

Reading status takes only the status lock, never live-mutation serialization."
  (with-lock-held ((desktop-commit-controller-status-lock controller))
    (let ((record
            (gethash operation-id
                     (desktop-commit-controller-operations controller))))
      (and record (copy-list record)))))

(-> desktop-commit-statuses (desktop-commit-controller) list)
(defun desktop-commit-statuses (controller)
  "Return bounded copies of every operation status CONTROLLER retains."
  (with-lock-held ((desktop-commit-controller-status-lock controller))
    (loop for record being the hash-values
            of (desktop-commit-controller-operations controller)
          collect (copy-list record))))

(-> desktop-commit-request-restart
    (desktop-commit-controller &key (:reason string) (:generation (option string)))
    null)
(defun desktop-commit-request-restart (controller &key reason generation)
  "Ask CONTROLLER's supervised lifecycle to restart into GENERATION.

REASON is bounded and credential-redacted before the restart monitor sees it."
  (let ((safe-reason
          (desktop-commit--safe-text
           (or reason "The desktop selected another generation.")
           :limit *desktop-commit-condition-limit*)))
    (with-lock-held ((desktop-commit-controller-status-lock controller))
      (setf (desktop-commit-controller-restart-request controller)
            (list :operation-id nil
                  :generation   generation
                  :reason       safe-reason))))
  nil)

(-> desktop-commit-pending-diff (desktop-commit-controller) string)
(defun desktop-commit-pending-diff (controller)
  "Render CONTROLLER's effective pending desktop mutation state, redacted and bounded."
  (desktop-commit--safe-text
   (image-commit-render-pending
    (desktop-profile-configuration
     (desktop-commit-controller-profile controller)))
   :limit *desktop-commit-diff-limit*))
