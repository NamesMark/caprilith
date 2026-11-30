(in-package #:autolith)

;;;; -- Desktop Replay Generation Tests --

(-> desktop-generation-tests--checker () callback-mutation-checker)
(defun desktop-generation-tests--checker ()
  "Return a focused checker accepting every effective desktop proposal."
  (make-instance
   'callback-mutation-checker
   :active-callback
   (lambda (configuration source)
     (declare (ignore configuration source))
     "")))

(-> desktop-generation-tests--controller
    (desktop-profile &key (:probe (option function)))
    desktop-commit-controller)
(defun desktop-generation-tests--controller
    (profile &key (probe (lambda (configuration script identifier)
                            (declare (ignore configuration script identifier))
                            nil)))
  "Return PROFILE's controller publishing source-only generations."
  (desktop-commit-controller-create
   profile
   :checker          (desktop-generation-tests--checker)
   :publish-function #'desktop-generation-publish
   :probe-function   probe))

(-> desktop-generation-tests--commit
    (desktop-profile desktop-commit-controller string
     &key (:setting string) (:title string))
    string)
(defun desktop-generation-tests--commit
    (profile controller definition &key setting title)
  "Install DEFINITION and SETTING, commit them, and return the generation identity."
  (desktop-mutation-define profile definition)
  (desktop-mutation-set profile "*TEST-DESKTOP-MUTATION-SETTING*" setting)
  (let ((operation-id (desktop-commit-async controller title)))
    (unless (desktop-commit-tests--wait-state
             controller operation-id :states '(:succeeded) :timeout 30)
      (error "Desktop generation commit ~A did not succeed." operation-id))
    operation-id))

(-> desktop-generation-tests--clear-image-state () null)
(defun desktop-generation-tests--clear-image-state ()
  "Forget the running image so the next load starts from durable selection."
  (setf *image-state-initialized-p*       nil
        *active-image-commit-identifier*  nil
        *active-image-history-commit*     nil
        *active-image-lineage-identifier* nil)
  nil)

(-> desktop-generation-tests--current-id (desktop-profile) (option string))
(defun desktop-generation-tests--current-id (profile)
  "Return PROFILE's selected generation identity, if any."
  (when-let ((commit (desktop-generation-current profile)))
    (image-commit-identifier commit)))

(-> desktop-generation-tests--failed-p (function) boolean)
(defun desktop-generation-tests--failed-p (function)
  "Return true when FUNCTION signals an error."
  (handler-case
      (progn (funcall function) nil)
    (error ()
      t)))

(-> desktop-generation-tests--results (configuration string) list)
(defun desktop-generation-tests--results (configuration operation-id)
  "Return OPERATION-ID's image-commit journal result keywords."
  (loop for record in (desktop-commit-tests--operation-records
                       configuration operation-id)
        collect (getf (rest record) :result)))

(-> desktop-generation-tests--workspace-state (configuration) list)
(defun desktop-generation-tests--workspace-state (configuration)
  "Return the tracked workspace revision and status as the source checkout sees it."
  (list (string-trim '(#\Space #\Tab #\Newline #\Return)
                     (self-git-command configuration '("rev-parse" "HEAD")))
        (self-git-command configuration '("status" "--porcelain"))))

(-> test-desktop-generation-publication-fault-matrix () null)
(defun test-desktop-generation-publication-fault-matrix ()
  "Inject failures after intent, script, probe, and private Git; keep selection confirmed."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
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
                                            :message   "synthetic probe failure"
                                            :tool-name "desktop probe"
                                            :pathname  nil
                                            :stage     ':replay-probe))))
                   (parent-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :generation-baseline)"
                      :setting ":generation-baseline-setting"
                      :title   "Confirmed baseline generation"))
                   (workspace     (desktop-generation-tests--workspace-state configuration)))
              (test-assert (string= (desktop-generation-tests--current-id profile)
                                    parent-id)
                           "publication selects the confirmed generation")
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :fault-pending)")
              (let ((operation-id (make-identifier)))
                (test-assert
                 (desktop-generation-tests--failed-p
                  (lambda ()
                    (test-call-with-function-replacements
                     (list (list 'image-commit-write-script
                                 (lambda (&rest ignored)
                                   (declare (ignore ignored))
                                   (error "synthetic script failure"))))
                     (lambda ()
                       (desktop-generation-publish
                        controller operation-id "Fault after intent")))))
                 "a script failure surfaces after journaling intent")
                (test-assert
                 (member :pending
                         (desktop-generation-tests--results
                          configuration operation-id)
                         :test #'eq)
                 "the failed publication retains its candidate intent")
                (test-assert
                 (not (probe-file (image-history--artifact-directory
                                   configuration operation-id)))
                 "a script failure creates no private Git artifacts")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          parent-id)
                 "a script failure leaves the parent selected"))
              (let ((operation-id (make-identifier)))
                (test-assert
                 (desktop-generation-tests--failed-p
                  (lambda ()
                    (test-call-with-function-replacements
                     (list (list 'image-commit--manifest-form
                                 (lambda (&rest ignored)
                                   (declare (ignore ignored))
                                   (error "synthetic manifest failure"))))
                     (lambda ()
                       (desktop-generation-publish
                        controller operation-id "Fault after script")))))
                 "a manifest failure surfaces after the replay script")
                (test-assert
                 (not (probe-file (image-commit--directory
                                   configuration operation-id)))
                 "a pre-probe failure removes its unselected candidate artifacts")
                (test-assert
                 (not (probe-file (image-history--artifact-directory
                                   configuration operation-id)))
                 "a pre-probe failure creates no private Git artifacts"))
              (let ((operation-id (make-identifier)))
                (test-assert
                 (desktop-generation-tests--failed-p
                  (lambda ()
                    (desktop-generation-publish
                     failing-probe operation-id "Fault after probe")))
                 "a probe failure surfaces before selection")
                (test-assert
                 (probe-file (image-commit--directory
                              configuration operation-id))
                 "a probe failure retains its artifacts for diagnosis")
                (test-assert
                 (not (probe-file (image-history--artifact-directory
                                   configuration operation-id)))
                 "a probe failure creates no private Git artifacts")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          parent-id)
                 "a probe failure leaves the parent selected"))
              (let* ((operation-id (make-identifier))
                     (history-directory
                       (image-history--artifact-directory
                        configuration operation-id))
                     (head-before
                       (string-trim
                        '(#\Space #\Tab #\Newline #\Return)
                        (image-history--git-command configuration
                                                    '("rev-parse" "HEAD"))))
                     (original
                       (symbol-function 'image-history--git-command)))
                (test-assert
                 (desktop-generation-tests--failed-p
                  (lambda ()
                    (test-call-with-function-replacements
                     (list
                      (list 'image-history--git-command
                            (lambda (checked-configuration arguments)
                              (if (member "commit" arguments :test #'string=)
                                  (error "synthetic private Git failure")
                                  (funcall original checked-configuration
                                           arguments)))))
                     (lambda ()
                       (desktop-generation-publish
                        controller operation-id "Fault inside private Git")))))
                 "a private Git failure surfaces after probing")
                (test-assert
                 (not (probe-file (image-commit--directory
                                   configuration operation-id)))
                 "a private Git failure removes the unselected canonical candidate")
                (test-assert (probe-file history-directory)
                             "a private Git failure retains its unselected working copy")
                (test-assert
                 (string= (string-trim
                           '(#\Space #\Tab #\Newline #\Return)
                           (image-history--git-command configuration
                                                       '("rev-parse" "HEAD")))
                          head-before)
                 "a private Git failure advances no private history commit")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          parent-id)
                 "a private Git failure leaves the parent selected"))
              (let* ((operation-id (make-identifier))
                     (selection
                       (configuration-current-image-commit-path configuration))
                     (original
                       (symbol-function 'image-commit--write-form-atomically)))
                (test-assert
                 (desktop-generation-tests--failed-p
                  (lambda ()
                    (test-call-with-function-replacements
                     (list
                      (list 'image-commit--write-form-atomically
                            (lambda (pathname form)
                              (if (uiop:pathname-equal pathname selection)
                                  (error "synthetic selection failure")
                                  (funcall original pathname form)))))
                     (lambda ()
                       (desktop-generation-publish
                        controller operation-id "Fault after private Git")))))
                 "a selection failure surfaces after private Git")
                (test-assert
                 (probe-file (image-history--artifact-directory
                              configuration operation-id))
                 "private Git retains the probed candidate")
                (test-assert
                 (not (probe-file (image-commit--directory
                                   configuration operation-id)))
                 "a selection failure removes the unselected canonical candidate")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          parent-id)
                 "a selection failure leaves the parent selected"))
              (test-assert (equal (desktop-generation-tests--workspace-state
                                   configuration)
                                  workspace)
                           "failed publications never change workspace Git")
              (setf (symbol-function 'test-desktop-mutation-target)
                    previous-function
                    *test-desktop-mutation-setting* :baseline)
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "restart after failed publications replays cleanly")
              (test-assert (eq (test-desktop-mutation-target)
                               :generation-baseline)
                           "restart replays only the confirmed selected generation")
              (test-assert (eq *test-desktop-mutation-setting*
                               :generation-baseline-setting)
                           "restart restores only the confirmed generation's setting"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-generation-consumes-stacked-mutations () null)
(defun test-desktop-generation-consumes-stacked-mutations ()
  "Consume every stacked edit so no older value remains pending or replays."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile)))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :stacked-first)")
              (desktop-mutation-set profile
                                    "*TEST-DESKTOP-MUTATION-SETTING*"
                                    ":stacked-first-setting")
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :stacked-second)")
              (desktop-mutation-set profile
                                    "*TEST-DESKTOP-MUTATION-SETTING*"
                                    ":stacked-second-setting")
              (let ((generation-id
                      (desktop-commit-async controller "Stacked mutations")))
                (test-assert
                 (desktop-commit-tests--wait-state
                  controller generation-id :states '(:succeeded) :timeout 30)
                 "stacked edits commit once")
                (test-assert (null (image-commit-pending-records configuration))
                             "publication consumes every stacked mutation")
                (test-assert
                 (null (image-commit-effective-diff-records configuration))
                 "no older stacked mutation remains effective")
                (test-assert
                 (search "no uncommitted reconstructible mutations"
                         (desktop-commit-pending-diff controller))
                 "the pending diff shows no phantom stacked change")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          generation-id)
                 "the stacked publication selects its newest candidate")
                (let* ((generation (image-commit-current configuration))
                       (script
                         (uiop:read-file-string
                          (image-commit-script-pathname generation))))
                  (test-assert (search ":stacked-second" script)
                               "the replay script contains the newest definition")
                  (test-assert (not (search ":stacked-first" script))
                               "the replay script contains no older stacked source"))
                (let ((second-id
                        (desktop-commit-async controller "Empty second commit")))
                  (test-assert
                   (desktop-commit-tests--wait-state
                    controller second-id :states '(:failed) :timeout 30)
                   "a second commit refuses the already consumed state")
                  (test-assert
                   (string= (desktop-generation-tests--current-id profile)
                            generation-id)
                   "an empty second commit never reselects an older generation")))
              (setf (symbol-function 'test-desktop-mutation-target)
                    previous-function
                    *test-desktop-mutation-setting* :baseline)
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "restart after stacked publication loads cleanly")
              (test-assert (eq (test-desktop-mutation-target) :stacked-second)
                           "restart replays the newest stacked definition")
              (test-assert (eq *test-desktop-mutation-setting*
                               :stacked-second-setting)
                           "restart replays the newest stacked setting"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-commit-reconciles-selected-unconfirmed () null)
(defun test-desktop-commit-reconciles-selected-unconfirmed ()
  "Reselect the intent's parent when selection completed without a final result."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil)))
        (original-append   (symbol-function 'mutation-journal-append)))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile))
                   (parent-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :confirmed-parent)"
                      :setting ":confirmed-parent-setting"
                      :title   "Confirmed parent generation")))
              (desktop-mutation-define
               profile "(defun test-desktop-mutation-target () :unconfirmed-candidate)")
              (test-call-with-function-replacements
               (list
                (list 'mutation-journal-append
                      (lambda (checked-configuration record)
                        (if (and (eq (first record) :mutation)
                                 (eq (getf (rest record) :kind) :image-commit)
                                 (eq (getf (rest record) :result) :committed))
                            (error "synthetic final result failure")
                            (funcall original-append
                                     checked-configuration record)))))
               (lambda ()
                 (let ((candidate-id
                         (desktop-commit-async
                          controller "Unconfirmed candidate generation")))
                   (test-assert
                    (desktop-commit-tests--wait-state
                     controller candidate-id
                     :states '(:published-unconfirmed) :timeout 30)
                    "a missing final result reports unconfirmed publication")
                   (test-assert
                    (string= (desktop-generation-tests--current-id profile)
                             candidate-id)
                    "the unconfirmed candidate remains selected until reconciliation")
                   (test-assert
                    (not (member :committed
                                 (desktop-generation-tests--results
                                  configuration candidate-id)
                                 :test #'eq))
                    "the unconfirmed candidate has no committed result")
                   (let ((reconciled (desktop-generation-reconcile profile)))
                     (test-assert reconciled
                                  "reconciliation resolves the intent's parent")
                     (test-assert
                      (string= (image-commit-identifier reconciled) parent-id)
                      "reconciliation returns the confirmed parent")
                     (test-assert
                      (string= (desktop-generation-tests--current-id profile)
                               parent-id)
                      "reconciliation atomically reselects the parent"))
                   (test-assert
                    (member :rolled-back
                            (desktop-generation-tests--results
                             configuration candidate-id)
                            :test #'eq)
                    "reconciliation appends rollback evidence")
                   (test-assert
                    (not (member :failed
                                 (desktop-generation-tests--results
                                  configuration candidate-id)
                                 :test #'eq))
                    "reconciliation never reports the candidate as failed")
                   (test-assert
                    (null (desktop-generation-replay-skips profile))
                    "the reconciled parent replays without stale skips"))))
              (setf (symbol-function 'test-desktop-mutation-target)
                    previous-function
                    *test-desktop-mutation-setting* :baseline)
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "restart after reconciliation loads cleanly")
              (test-assert (eq (test-desktop-mutation-target) :confirmed-parent)
                           "restart replays the reconciled parent, not the candidate")
              (test-assert (eq *test-desktop-mutation-setting*
                               :confirmed-parent-setting)
                           "restart restores the reconciled parent's setting"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-generation-private-git-restore () null)
(defun test-desktop-generation-private-git-restore ()
  "Restore a confirmed generation's deleted artifacts from private Git and replay it."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile))
                   (generation-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :private-git-restored)"
                      :setting ":private-git-restored-setting"
                      :title   "Restorable confirmed generation"))
                   (generation    (image-commit-current configuration))
                   (directory     (image-commit-directory generation))
                   (history       (image-commit-history-commit generation)))
              (test-assert (string= (image-commit-identifier generation)
                                    generation-id)
                           "the restorable generation is selected")
              (platform-delete-directory-tree
               *platform* directory :validate t :if-does-not-exist ':ignore)
              (test-assert (not (probe-file directory))
                           "the confirmed canonical artifacts are gone")
              (setf (symbol-function 'test-desktop-mutation-target)
                    previous-function
                    *test-desktop-mutation-setting* :baseline)
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "startup restores the deleted generation from private Git")
              (test-assert
               (and (probe-file (merge-pathnames "manifest.sexp" directory))
                    (probe-file (merge-pathnames "reconstruct.lisp" directory)))
               "private Git restores every canonical replay artifact")
              (test-assert (eq (test-desktop-mutation-target)
                               :private-git-restored)
                           "restored replay installs the committed definition")
              (test-assert (eq *test-desktop-mutation-setting*
                               :private-git-restored-setting)
                           "restored replay installs the committed setting")
              (test-assert
               (string= (image-commit-history-commit
                         (image-commit-current configuration))
                        history)
               "restored selection keeps its private history identity"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-generation-stale-skip-visible () null)
(defun test-desktop-generation-stale-skip-visible ()
  "Expose a stale definition skipped at replay instead of silent success."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (previous-skips    *image-replay-skips*)
        (stale-function    'test-desktop-generation-stale-target))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (source
                     "(defun test-desktop-generation-stale-target () :private)")
                   (target
                     (definition-key
                      '(defun test-desktop-generation-stale-target () nil))))
              (when (fboundp stale-function)
                (fmakunbound stale-function))
              (let ((*image-commit-replay-probe-function*
                      (lambda (checked script identifier)
                        (declare (ignore checked script identifier))
                        nil)))
                (image-commit-publish
                 configuration
                 :title            "Generation with a stale tracked definition"
                 :mutation-records nil
                 :additional-entries
                 (list (list :kind    :definition
                             :id      "stale-generation-definition"
                             :target  target
                             :package "AUTOLITH"
                             :source  source
                             :tracked
                             "(defun test-desktop-generation-stale-target () :old-tracked)"))))
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "a stale definition does not fail startup replay")
              (test-assert (not (fboundp stale-function))
                           "the stale definition is not silently installed")
              (let ((skips (desktop-generation-replay-skips profile)))
                (test-assert (= (length skips) 1)
                             "replay exposes the skipped definition")
                (test-assert (string= (image-replay-skip-key (first skips))
                                      target)
                             "the exposed skip names its definition")
                (test-assert (eq (image-replay-skip-reason (first skips))
                                 :tracked-removed)
                             "the exposed skip records why replay refused it")))))
      (when (fboundp stale-function)
        (fmakunbound stale-function))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting
            *image-replay-skips* previous-skips)))
  nil)

(-> test-desktop-generation-manual-rollback () null)
(defun test-desktop-generation-manual-rollback ()
  "Select an existing confirmed ancestor, journal it, and leave private Git intact."
  (let ((previous-function (symbol-function 'test-desktop-mutation-target))
        (previous-setting  *test-desktop-mutation-setting*)
        (target-key        (definition-key '(defun test-desktop-mutation-target () nil))))
    (unwind-protect
         (desktop-mutation-tests--call-with-profile
          (lambda (profile)
            (let* ((configuration (desktop-profile-configuration profile))
                   (controller    (desktop-generation-tests--controller profile))
                   (parent-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :rollback-parent)"
                      :setting ":rollback-parent-setting"
                      :title   "Confirmed rollback parent"))
                   (candidate-id
                     (desktop-generation-tests--commit
                      profile controller
                      "(defun test-desktop-mutation-target () :rollback-candidate)"
                      :setting ":rollback-candidate-setting"
                      :title   "Confirmed rollback candidate"))
                   (private-head
                     (image-history--git-command configuration '("rev-parse" "HEAD")))
                   (workspace     (desktop-generation-tests--workspace-state configuration)))
              (test-assert
               (equal (mapcar #'image-commit-identifier
                              (desktop-generation-list profile))
                      (list candidate-id parent-id))
               "generation listing orders the selected lineage newest first")
              (let ((rolled-back
                      (desktop-generation-rollback profile parent-id)))
                (test-assert (string= (image-commit-identifier rolled-back)
                                      parent-id)
                             "manual rollback returns the confirmed ancestor")
                (test-assert
                 (string= (desktop-generation-tests--current-id profile)
                          parent-id)
                 "manual rollback atomically selects the ancestor")
                (test-assert
                 (member :rolled-back
                         (desktop-generation-tests--results
                          configuration parent-id)
                         :test #'eq)
                 "manual rollback journals its action")
                (let ((record
                        (find-if
                         (lambda (candidate)
                           (and (eq (first candidate) ':mutation)
                                (eq (getf (rest candidate) :result)
                                    ':rolled-back)
                                (string= (getf (rest candidate) :id)
                                         parent-id)))
                         (mutation-journal-read-records configuration))))
                  (test-assert (eq (getf (rest record) :reason) ':manual)
                               "manual rollback keeps the manual journal reason"))
                (test-assert
                 (string=
                  (image-history--git-command configuration '("rev-parse" "HEAD"))
                  private-head)
                 "manual rollback never rewrites private Git history")
                (test-assert
                 (probe-file (image-history--artifact-directory
                              configuration candidate-id))
                 "manual rollback keeps the abandoned candidate artifacts")
                (test-assert
                 (equal (desktop-generation-tests--workspace-state configuration)
                        workspace)
                 "manual rollback never changes workspace Git"))
              (test-assert
               (handler-case
                   (progn (desktop-generation-rollback profile (make-identifier))
                          nil)
                 (image-commit-error ()
                   t))
               "manual rollback refuses an unconfirmed identifier")
              (setf (symbol-function 'test-desktop-mutation-target)
                    previous-function
                    *test-desktop-mutation-setting* :baseline)
              (desktop-generation-tests--clear-image-state)
              (test-assert (null (image-state-load configuration))
                           "restart after manual rollback loads cleanly")
              (test-assert (eq (test-desktop-mutation-target) :rollback-parent)
                           "restart replays the manually selected ancestor")
              (test-assert (eq *test-desktop-mutation-setting*
                               :rollback-parent-setting)
                           "restart restores the manually selected ancestor's setting"))))
      (setf (symbol-function 'test-desktop-mutation-target) previous-function
            *test-desktop-mutation-setting* previous-setting)
      (remhash target-key *exploratory-definitions*)))
  nil)
