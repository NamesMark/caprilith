(in-package #:autolith)

;;;; -- Desktop Mutation Tests --

(-> test-desktop-mutation-target () t)
(defun test-desktop-mutation-target ()
  "Return the baseline value restored by desktop mutation tests."
  :baseline-for-desktop-mutation)

(defvar *test-desktop-mutation-setting* :baseline
  "The global binding changed and restored by desktop mutation tests.")

(-> desktop-mutation-tests--profile (&key (:root pathname)) desktop-profile)
(defun desktop-mutation-tests--profile (&key root)
  "Create ROOT's profile with explicit desktop storage roots."
  (desktop-profile-create
   :profile     "test"
   :source-root (asdf:system-source-directory :autolith)
   :config-root (merge-pathnames "desktop/config/" root)
   :data-root   (merge-pathnames "desktop/data/" root)
   :state-root  (merge-pathnames "desktop/state/" root)
   :cache-root  (merge-pathnames "desktop/cache/" root)))

(-> desktop-mutation-tests--call-with-profile (function) t)
(defun desktop-mutation-tests--call-with-profile (function)
  "Call FUNCTION with a fresh profile whose image state has just loaded."
  (test-call-with-temporary-root
   (lambda (root)
     (with-test-environment
         (("XDG_RUNTIME_DIR" (namestring (merge-pathnames "runtime/" root))))
       (let ((state-initialized-p *image-state-initialized-p*)
             (commit-identifier   *active-image-commit-identifier*)
             (history-commit      *active-image-history-commit*)
             (lineage             *active-image-lineage-identifier*))
         (unwind-protect
              (let ((profile (desktop-mutation-tests--profile :root root)))
                (setf *image-state-initialized-p*       nil
                      *active-image-commit-identifier*  nil
                      *active-image-history-commit*     nil
                      *active-image-lineage-identifier* nil)
                (image-state-load (desktop-profile-configuration profile))
                (funcall function profile))
           (setf *image-state-initialized-p*       state-initialized-p
                 *active-image-commit-identifier*  commit-identifier
                 *active-image-history-commit*     history-commit
                 *active-image-lineage-identifier* lineage)))))))

(-> desktop-mutation-tests--records (configuration string) list)
(defun desktop-mutation-tests--records (configuration target)
  "Return the mutation journal records for TARGET."
  (remove-if-not
   (lambda (record)
     (and (eq (first record) :mutation)
          (stringp (getf (rest record) :target))
          (string= (getf (rest record) :target) target)))
   (mutation-journal-read-records configuration)))

(-> test-desktop-mutation-define-and-discard () null)
(defun test-desktop-mutation-define-and-discard ()
  "Install a pure definition, observe its pending record, and restore it exactly."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let ((configuration (desktop-profile-configuration profile))
                  (source        "(defun test-desktop-mutation-target () :mutated)"))
              (let ((record (desktop-mutation-define profile source)))
                (test-assert (eq (test-desktop-mutation-target) :mutated)
                             "desktop definition installation changes live behavior")
                (test-assert (and (eq (first record) :mutation)
                                  (non-empty-string-p (getf (rest record) :id))
                                  (string= (getf (rest record) :target) target-key))
                             "desktop definition installation returns its journal record")
                (test-assert
                 (equal
                  (loop for Journaled in (desktop-mutation-tests--records
                                          configuration target-key)
                        collect (getf (rest Journaled) :result))
                  '(:pending :installed))
                 "desktop definition installation journals pending and installed states")
                (test-assert
                 (member record (image-commit-pending-records configuration)
                         :test #'equal)
                 "desktop definition installation is a pending commit mutation")
                (let ((discard
                        (desktop-mutation-discard
                         profile (getf (rest record) :id))))
                  (test-assert
                   (string= (getf (rest discard) :id)
                            (getf (rest record) :id))
                   "desktop discard returns the restored mutation record")))
              (test-assert (eq (test-desktop-mutation-target)
                               :baseline-for-desktop-mutation)
                           "desktop discard restores the exact preceding function")
              (test-assert (null (image-commit-pending-records configuration))
                           "desktop discard leaves no pending mutation"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-mutation-set-and-discard () null)
(defun test-desktop-mutation-set-and-discard ()
  "Change a desktop global and restore its bound and unbound prior states."
  (let ((previous-setting *test-desktop-mutation-setting*)
        (unbound-symbol
          (intern "TEST-DESKTOP-MUTATION-UNBOUND-SETTING" '#:autolith)))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let ((configuration (desktop-profile-configuration profile)))
              (setf *test-desktop-mutation-setting* :baseline)
              (let ((record
                      (desktop-mutation-set profile
                                            "*TEST-DESKTOP-MUTATION-SETTING*"
                                            ":changed")))
                (test-assert (eq *test-desktop-mutation-setting* :changed)
                             "desktop global setting changes the live binding")
                (test-assert (and (eq (first record) :mutation)
                                  (non-empty-string-p
                                   (getf (rest record) :id)))
                             "desktop global setting returns its journal record")
                (desktop-mutation-discard profile (getf (rest record) :id)))
              (test-assert (eq *test-desktop-mutation-setting* :baseline)
                           "desktop discard restores a bound global exactly")
              (when (boundp unbound-symbol)
                (makunbound unbound-symbol))
              (let ((record
                      (desktop-mutation-set profile
                                            "TEST-DESKTOP-MUTATION-UNBOUND-SETTING"
                                            ":temporary")))
                (test-assert (eq (symbol-value unbound-symbol) :temporary)
                             "desktop global setting installs an unbound symbol")
                (desktop-mutation-discard profile (getf (rest record) :id)))
              (test-assert (not (boundp unbound-symbol))
                           "desktop discard restores an unbound prior state")
              (test-assert (null (image-commit-pending-records configuration))
                           "desktop setting discards leave no pending mutation"))))
      (setf *test-desktop-mutation-setting* previous-setting)
      (when (boundp unbound-symbol)
        (makunbound unbound-symbol))))
  nil)

(-> test-desktop-mutation-exercise-journal () null)
(defun test-desktop-mutation-exercise-journal ()
  "Exercise a pending desktop definition and journal its evidence only."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (record
                     (desktop-mutation-define
                      profile
                      "(defun test-desktop-mutation-target () :exercised)"))
                   (identifier    (getf (rest record) :id))
                   (report
                     (desktop-mutation-exercise
                      profile
                      "(assert (eq (test-desktop-mutation-target) :exercised))"
                      identifier)))
              (test-assert (search identifier report)
                           "desktop exercise reports the requested mutation")
              (test-assert (search "passed" report)
                           "desktop exercise reports a passing check")
              (test-assert
               (equal
                (loop for Journaled in (mutation-journal-read-records configuration)
                      when (and (eq (first Journaled) :mutation)
                                (eq (getf (rest Journaled) :kind) :exercise))
                        collect (list (getf (rest Journaled) :mutation)
                                      (getf (rest Journaled) :result)))
                (list (list identifier :pending)
                      (list identifier :passed)))
               "desktop exercise journals pending and passed evidence")
              (test-assert
               (null (remove-if-not
                      (lambda (Journaled)
                        (eq (getf (rest Journaled) :kind) :image-commit))
                      (mutation-journal-read-records configuration)))
               "desktop exercise creates no commit result")
              (desktop-mutation-discard profile identifier))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-mutation-eval-ephemeral () null)
(defun test-desktop-mutation-eval-ephemeral ()
  "Evaluate a pure form and verify a restart leaves no durable replay entry."
  (desktop-mutation-tests--call-with-profile
   (lambda (profile)
     (let ((configuration (desktop-profile-configuration profile)))
       (unwind-protect
            (progn
              (test-assert (not (fboundp 'test-desktop-mutation-ephemeral-target))
                           "the ephemeral target begins unbound")
              (multiple-value-bind (text evaluation)
                  (desktop-mutation-evaluate
                   (list "(defun test-desktop-mutation-ephemeral-target () 99)"))
                (test-assert (stringp text)
                             "desktop evaluation returns rendered text")
                (test-assert (listp evaluation)
                             "desktop evaluation returns bounded sections"))
              (test-assert (= (test-desktop-mutation-ephemeral-target) 99)
                           "desktop evaluation runs in the active image")
              (test-assert (null (mutation-journal-read-records configuration))
                           "desktop evaluation writes no journal record")
              (fmakunbound 'test-desktop-mutation-ephemeral-target)
              (setf *image-state-initialized-p*       nil
                    *active-image-commit-identifier*  nil
                    *active-image-history-commit*     nil
                    *active-image-lineage-identifier* nil)
              (image-state-load configuration)
              (test-assert
               (not (fboundp 'test-desktop-mutation-ephemeral-target))
               "restarting desktop state replays no evaluated definition")
              (test-assert (null (image-commit-current configuration))
                           "desktop evaluation creates no private commit")
              (test-assert (null (mutation-journal-read-records configuration))
                           "desktop evaluation leaves no replay entry after restart"))
         (when (fboundp 'test-desktop-mutation-ephemeral-target)
           (fmakunbound 'test-desktop-mutation-ephemeral-target))))))
  nil)

(-> test-desktop-mutation-rejects-secret-source () null)
(defun test-desktop-mutation-rejects-secret-source ()
  "Reject credential-bearing sources before any journal write."
  (desktop-mutation-tests--call-with-profile
   (lambda (profile)
     (let* ((configuration                                 (desktop-profile-configuration profile))
            (journal                                       (desktop-profile-path profile :journal))
            (sentinel                                      "sk-desktop-synthetic-credential-sentinel-9f3a")
            (*provider-active-credential-values*           (list sentinel))
            (*provider-active-credential-redaction-marker* "[REDACTED]"))
       (flet ((rejected-p (thunk)
                "Return the condition when THUNK rejects credential material."
                (handler-case
                    (progn (funcall thunk) nil)
                  (source-mutation-error (condition) condition))))
         (dolist (operation
                  (list
                   (cons :define
                         (lambda ()
                           (desktop-mutation-define
                            profile
                            (format nil
                                    "(defun test-desktop-mutation-secret () ~S :secret)"
                                    sentinel))))
                   (cons :set
                         (lambda ()
                           (desktop-mutation-set
                            profile
                            "*TEST-DESKTOP-MUTATION-SETTING*"
                            (format nil "~S" sentinel))))
                   (cons :exercise
                         (lambda ()
                           (desktop-mutation-exercise
                            profile (format nil "(identity ~S)" sentinel))))))
           (let ((condition (rejected-p (rest operation))))
             (test-assert condition
                          (format nil "desktop ~A rejects credential source"
                                  (first operation)))
             (test-assert
              (not (search sentinel (princ-to-string condition)))
              "a rejection names no source text"))))
       (test-assert (null (mutation-journal-read-records configuration))
                    "credential rejection writes no journal record")
       (test-assert (not (search sentinel (uiop:read-file-string journal)))
                    "credential rejection leaves the journal free of source text"))))
  nil)
