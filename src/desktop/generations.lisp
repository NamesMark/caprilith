(in-package #:autolith)

;;;; -- Desktop Replay Generations --

(defvar *desktop-replay-probe-skips* nil
  "The replay skips the latest clean desktop probe observed.")

(defvar *desktop-generation-probe-skips* (make-hash-table :test #'equal)
  "The parsed clean-probe replay skips published per operation identifier.")

(-> desktop-generation-probe-skips (string) list)
(defun desktop-generation-probe-skips (identifier)
  "Return IDENTIFIER's stored clean-probe skips, or NIL when none were stored."
  (multiple-value-bind (skips present-p)
      (gethash identifier *desktop-generation-probe-skips*)
    (and present-p (copy-list skips))))

(-> desktop-generation--records (configuration string) list)
(defun desktop-generation--records (configuration identifier)
  "Return CONFIGURATION's image-commit journal records for IDENTIFIER."
  (remove-if-not
   (lambda (record)
     (and (eq (first record) :mutation)
          (eq (getf (rest record) :kind) :image-commit)
          (string= (getf (rest record) :id) identifier)))
   (mutation-journal-read-records configuration)))

(-> desktop-generation--result-p (configuration string keyword) boolean)
(defun desktop-generation--result-p (configuration identifier result)
  "Return true when IDENTIFIER has an image-commit record with RESULT."
  (and (find result
             (desktop-generation--records configuration identifier)
             :key (lambda (record) (getf (rest record) :result)))
       t))

(-> desktop-generation--pending-intent (configuration string) (option list))
(defun desktop-generation--pending-intent (configuration identifier)
  "Return IDENTIFIER's last pending publication intent, if any."
  (find :pending
        (desktop-generation--records configuration identifier)
        :key      (lambda (record) (getf (rest record) :result))
        :from-end t))

(-> desktop-generation--committed-history (configuration string) (option string))
(defun desktop-generation--committed-history (configuration identifier)
  "Return IDENTIFIER's private history commit recorded by its committed result."
  (let ((record (find :committed
                      (desktop-generation--records configuration identifier)
                      :key (lambda (candidate)
                             (getf (rest candidate) :result)))))
    (and record (getf (rest record) :history-commit))))

(-> desktop-generation--write-selection
    (configuration string (option string))
    pathname)
(defun desktop-generation--write-selection
    (configuration identifier history-commit)
  "Atomically select IDENTIFIER and its private HISTORY-COMMIT."
  (let* ((directory (image-commit--directory configuration identifier))
         (manifest  (merge-pathnames "manifest.sexp" directory)))
    (image-commit--write-form-atomically
     (configuration-current-image-commit-path configuration)
     (if history-commit
         (list :current-image-commit
               :version 2
               :id             identifier
               :manifest       (namestring manifest)
               :history-commit history-commit)
         (list :current-image-commit
               :version 1
               :id       identifier
               :manifest (namestring manifest))))))

(-> desktop-generation--remove-selection (configuration) null)
(defun desktop-generation--remove-selection (configuration)
  "Remove CONFIGURATION's selection so startup begins from the base image."
  (let ((pathname (configuration-current-image-commit-path configuration)))
    (when (probe-file pathname)
      (delete-file pathname)))
  nil)

(-> desktop-generation--journal-rollback
    (configuration
     &key (:identifier string) (:parent (option string)) (:reason keyword))
    list)
(defun desktop-generation--journal-rollback
    (configuration &key identifier parent reason)
  "Append durable rollback evidence for IDENTIFIER beneath PARENT."
  (mutation-journal-append
   configuration
   (list :mutation
         :kind   :image-commit
         :id     identifier
         :parent parent
         :result :rolled-back
         :reason reason)))

(-> desktop-generation-publish
    (desktop-commit-controller string string
     &key (:additional-entries list))
    image-commit)
(defun desktop-generation-publish
    (controller operation-id title &key additional-entries)
  "Publish and select OPERATION-ID's immutable source-only generation.

The candidate/parent intent is durable before publication, so startup
reconciliation can reselect the parent when selection completes without the
controller's final committed result. ADDITIONAL-ENTRIES are published beside
the pending mutations. The clean probe's parsed replay skips are retained for
the parent after publication clears the running image's skip list."
  (let* ((profile
           (desktop-commit-controller-profile controller))
         (configuration
           (desktop-profile-configuration profile))
         (mutations
           (image-commit-pending-records configuration))
         (parent
           (image-commit-current configuration))
         (probe
           (desktop-commit-controller-probe-function controller)))
    (mutation-journal-append
     configuration
     (list :mutation
           :kind    :image-commit
           :id      operation-id
           :lineage *active-image-lineage-identifier*
           :title   title
           :mutations
           (mapcar (lambda (record) (getf (rest record) :id)) mutations)
           :parent
           (and parent (image-commit-identifier parent))
           :parent-history-commit
           (and parent (image-commit-history-commit parent))
           :result  :pending))
    (let ((*image-commit-replay-probe-function*
            (if probe
                (lambda (checked-configuration script identifier)
                  (declare (ignore checked-configuration))
                  (funcall probe profile script identifier))
                *image-commit-replay-probe-function*))
          (*desktop-replay-probe-skips* nil))
      (prog1
          (image-commit-publish configuration
                                :title              title
                                :mutation-records   mutations
                                :additional-entries additional-entries
                                :identifier         operation-id)
        (setf (gethash operation-id *desktop-generation-probe-skips*)
              (copy-list *desktop-replay-probe-skips*))))))

(-> desktop-generation-current (desktop-profile) (option image-commit))
(defun desktop-generation-current (profile)
  "Return PROFILE's selected confirmed generation, or NIL at the base image."
  (let* ((configuration
           (desktop-profile-configuration profile)))
    (multiple-value-bind (identifier history-commit)
        (image-commit--pointer-state configuration)
      (and identifier
           (image-commit-load configuration identifier
                              :history-commit history-commit)))))

(-> desktop-generation--parent-commit
    (configuration image-commit)
    (option image-commit))
(defun desktop-generation--parent-commit (configuration commit)
  "Return COMMIT's parent generation, restoring it from private Git when needed."
  (let ((parent (image-commit-parent-identifier commit)))
    (and parent
         (image-commit-load
          configuration parent
          :history-commit
          (desktop-generation--committed-history configuration parent)))))

(-> desktop-generation-list (desktop-profile) list)
(defun desktop-generation-list (profile)
  "Return PROFILE's selected lineage newest first, following named parents."
  (let* ((configuration
           (desktop-profile-configuration profile))
         (seen        (make-hash-table :test #'equal))
         (generations nil))
    (loop for commit = (desktop-generation-current profile)
            then (desktop-generation--parent-commit configuration commit)
          while commit
          do (let ((identifier (image-commit-identifier commit)))
               (when (gethash identifier seen)
                 (error 'image-commit-error
                        :message   "The private generation lineage contains a cycle."
                        :tool-name "desktop generation"
                        :pathname  (configuration-current-image-commit-path
                                    configuration)
                        :stage     ':selection))
               (setf (gethash identifier seen) t))
             (push commit generations))
    (nreverse generations)))

(-> desktop-generation--reselect-parent
    (configuration string list)
    (option image-commit))
(defun desktop-generation--reselect-parent (configuration identifier intent)
  "Reselect INTENT's named parent before replay and journal the rollback."
  (let* ((parent
           (getf (rest intent) :parent))
         (parent-history-commit
           (and parent
                (or (getf (rest intent) :parent-history-commit)
                    (desktop-generation--committed-history
                     configuration parent)))))
    (if parent
        (let ((commit
                (image-commit-load configuration parent
                                   :history-commit parent-history-commit)))
          (desktop-generation--write-selection
           configuration parent parent-history-commit)
          (desktop-generation--journal-rollback
           configuration
           :identifier identifier
           :parent     parent
           :reason     :unconfirmed-publication)
          commit)
        (progn
          (desktop-generation--remove-selection configuration)
          (desktop-generation--journal-rollback
           configuration
           :identifier identifier
           :parent     nil
           :reason     :unconfirmed-publication)
          nil))))

(-> desktop-generation-reconcile (desktop-profile) (option image-commit))
(defun desktop-generation-reconcile (profile)
  "Resolve PROFILE's selected candidate before replay when its result is missing.

A selected candidate with a preceding intent but no final committed result was
interrupted after selection. Its named parent is reselected atomically and the
rollback is journaled; replay errors remain the caller's startup failure."
  (let* ((configuration
           (desktop-profile-configuration profile)))
    (multiple-value-bind (identifier history-commit)
        (image-commit--pointer-state configuration)
      (when identifier
        (let ((intent
                (and (not (desktop-generation--result-p
                           configuration identifier :committed))
                     (desktop-generation--pending-intent
                      configuration identifier))))
          (if intent
              (desktop-generation--reselect-parent
               configuration identifier intent)
              (image-commit-load configuration identifier
                                 :history-commit history-commit)))))))

(-> desktop-generation--ancestor
    (configuration image-commit string)
    (option image-commit))
(defun desktop-generation--ancestor (configuration current identifier)
  "Return the selected lineage member named IDENTIFIER, or NIL."
  (loop for commit = current then (desktop-generation--parent-commit
                                   configuration commit)
        while commit
        when (string= (image-commit-identifier commit) identifier)
          return commit))

(-> desktop-generation--rollback-history
    (configuration image-commit image-commit)
    (option string))
(defun desktop-generation--rollback-history (configuration current target)
  "Return TARGET's private history commit, confirming an older ancestor first."
  (if (string= (image-commit-identifier current)
               (image-commit-identifier target))
      (image-commit-history-commit current)
      (progn
        (unless (desktop-generation--result-p
                 configuration (image-commit-identifier target) :committed)
          (error 'image-commit-error
                 :message   "Manual rollback requires a confirmed existing ancestor."
                 :tool-name "desktop rollback"
                 :pathname  (configuration-current-image-commit-path
                             configuration)
                 :stage     ':selection))
        (desktop-generation--committed-history
         configuration (image-commit-identifier target)))))

(-> desktop-generation-confirmed-ancestor
    (desktop-profile (option image-commit))
    (option image-commit))
(defun desktop-generation-confirmed-ancestor (profile generation)
  "Return GENERATION's nearest confirmed ancestor, or NIL.

Traversal follows named parents and stops at a repeated identifier so corrupt
cyclic lineage cannot loop forever."
  (let ((configuration
          (desktop-profile-configuration profile))
        (seen (make-hash-table :test #'equal)))
    (loop for commit = (and generation
                            (desktop-generation--parent-commit
                             configuration generation))
            then (desktop-generation--parent-commit configuration commit)
          while commit
          do (let ((identifier (image-commit-identifier commit)))
               (when (gethash identifier seen)
                 (return nil))
               (setf (gethash identifier seen) t)
               (when (desktop-generation--result-p
                      configuration identifier ':committed)
                 (return commit)))
          finally (return nil))))

(-> desktop-generation-rollback
    (desktop-profile string &key (:reason keyword))
    image-commit)
(defun desktop-generation-rollback (profile identifier &key (reason ':manual))
  "Select PROFILE's confirmed ancestor IDENTIFIER without rewriting private Git.

REASON names the durable rollback evidence; it defaults to manual action."
  (unless (image-commit--identifier-p identifier)
    (error 'image-commit-error
           :message   "Manual rollback requires a valid generation identifier."
           :tool-name "desktop rollback"
           :pathname  nil
           :stage     ':selection))
  (let* ((configuration
           (desktop-profile-configuration profile))
         (current
           (desktop-generation-current profile)))
    (unless current
      (error 'image-commit-error
             :message   "Manual rollback requires a selected generation."
             :tool-name "desktop rollback"
             :pathname  (configuration-current-image-commit-path configuration)
             :stage     ':selection))
    (let ((target (desktop-generation--ancestor
                   configuration current identifier)))
      (unless target
        (error 'image-commit-error
               :message   "Manual rollback requires a confirmed existing ancestor."
               :tool-name "desktop rollback"
               :pathname  (configuration-current-image-commit-path
                           configuration)
               :stage     ':selection))
      (let ((history-commit
              (desktop-generation--rollback-history
               configuration current target)))
        (desktop-generation--write-selection
         configuration identifier history-commit)
        (mutation-journal-append
         configuration
         (list :mutation
               :kind     :image-commit
               :id       identifier
               :previous (image-commit-identifier current)
               :result   :rolled-back
               :reason   reason))
        (image-commit-load configuration identifier
                           :history-commit history-commit)))))

(-> desktop-generation-replay-skips (desktop-profile) list)
(defun desktop-generation-replay-skips (profile)
  "Return the stale definitions the selected generation's replay refused.

A selected generation published by a clean probe carries the skips parsed
from that child. Other generations fall back to the running image's replay."
  (let ((commit (desktop-generation-current profile)))
    (if commit
        (multiple-value-bind (skips present-p)
            (gethash (image-commit-identifier commit)
                     *desktop-generation-probe-skips*)
          (if present-p
              (copy-list skips)
              (copy-list *image-replay-skips*)))
        (copy-list *image-replay-skips*))))
