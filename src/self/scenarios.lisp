(in-package #:autolith)

;;;; -- Portable Self-Improvement Scenarios --

(defparameter *self-scenario-title-limit* 200
  "The maximum character length of one scenario title.")

(defparameter *self-scenario-input-depth-limit* 128
  "The maximum nesting depth of portable scenario input and expectation data.")

(defparameter *self-scenario-node-limit* 262144
  "The maximum number of nodes one scenario catalog validation walks.")

(defparameter *self-scenario-catalog*
  (list
   (list :id     :scripted-provider-tool-use
         :title  "A scripted provider runs one tool call and returns a final answer"
         :tags   '(:agent :provider)
         :runner :scripted-provider
         :input  '(:prompt      "List the workspace."
                   :tool-call   (:name "fs.list")
                   :tool-result "README.org"
                   :final-text  "Listed.")
         :expect '(:tool-call-count 1 :final-text "Listed."))
   (list :id     :approval-wait-continuation
         :title  "An approval resumes the turn without executing the tool twice"
         :tags   '(:agent :approval)
         :runner :approval-continuation
         :input  '(:tool-name "fs.write"
                   :decision  :approved
                   :final-text "Written.")
         :expect '(:tool-execution-count 1 :final-text "Written."))
   (list :id     :cancellation-reconnect
         :title  "Cancellation and reconnect submit the user prompt once"
         :tags   '(:agent :cancellation :reconnect)
         :runner :cancellation-reconnect
         :input  '(:prompt                "Continue."
                   :cancel-after-tool-calls 1
                   :reconnect-p            t)
         :expect '(:user-submission-count 1))
   (list :id     :projection-redaction
         :title  "Structured tool, plan and job entries project a display-safe view"
         :tags   '(:projection :redaction)
         :runner :projection-redaction
         :input  '(:entries ((:kind :tool :name "shell.run")
                             (:kind :plan :heading "Inspect the workspace")
                             (:kind :job :status :running))
                   :private-marker "<private>")
         :expect '(:entry-kinds (:tool :plan :job)
                   :private-marker-hidden-p t))
   (list :id     :provider-readiness
         :title  "Provider readiness needs no credential refresh or network access"
         :tags   '(:provider :readiness)
         :runner :provider-readiness
         :input  '(:provider :fixture)
         :expect '(:ready-p                t
                   :credential-refresh-count 0
                   :network-attempt-count    0))
   (list :id     :companion-reaction-priority
         :title  "Companion reactions follow event priority and honor reduced motion"
         :tags   '(:desktop :companion :reduced-motion)
         :runner :companion-reactions
         :input  '(:events           (:disconnected :waiting :active-turn :idle)
                   :reduced-motion-p t)
         :expect '(:selected           :disconnected
                   :static-frame-p     t
                   :timer-scheduled-p  nil)))
  "The deterministic core scenarios replayed against pinned fixed runners.

Each entry is portable data: a keyword identifier, a nonempty title, changed-surface
tags, a fixed runner keyword, runner input, and expected outcomes. Runner
implementations live in the test harness, never in this catalog.")

(-> self-scenario--reject (string) null)
(defun self-scenario--reject (message)
  "Refuse the scenario catalog without retaining its payload."
  (error 'source-mutation-error
         :message   message
         :tool-name "self.evaluate"
         :pathname  nil))

(-> self-scenario--grammar () source-grammar)
(defun self-scenario--grammar ()
  "Return the readable-data grammar the scenario catalog must satisfy."
  (make-source-grammar
   :label         "The scenario catalog"
   :maximum-depth *self-scenario-input-depth-limit*
   :maximum-nodes *self-scenario-node-limit*
   :allowed-atom-predicate
   (lambda (value)
     (or (null value) (eq value t) (keywordp value)
         (stringp value) (numberp value)))))

(-> self-scenario--portable-p (t) boolean)
(defun self-scenario--portable-p (value)
  "Return true when VALUE is bounded readable data with no opaque leaves."
  (handler-case
      (progn
        (validate-tree value (self-scenario--grammar))
        t)
    (sexp-config-error ()
      nil)))

(-> self-scenario--validate-entry (t list hash-table) null)
(defun self-scenario--validate-entry (entry known-runners identifiers)
  "Check one ENTRY and record its identifier in IDENTIFIERS."
  (unless (and (listp entry)
               (= (length entry) 12)
               (every (lambda (key) (member key entry))
                      '(:id :title :tags :runner :input :expect)))
    (self-scenario--reject
     "Every scenario entry must contain exactly its six data keys."))
  (let ((id     (getf entry :id))
        (title  (getf entry :title))
        (tags   (getf entry :tags))
        (runner (getf entry :runner)))
    (unless (keywordp id)
      (self-scenario--reject "A scenario identifier must be a keyword."))
    (unless (and (stringp title)
                 (plusp (length title))
                 (<= (length title) *self-scenario-title-limit*))
      (self-scenario--reject
       (format nil
               "A scenario title must be a nonempty string of at most ~D characters."
               *self-scenario-title-limit*)))
    (unless (listp tags)
      (self-scenario--reject "A scenario tag list must be a list."))
    (unless (member runner known-runners :test #'eq)
      (self-scenario--reject "A scenario must name a fixed runner."))
    (when (gethash id identifiers)
      (self-scenario--reject "Scenario identifiers must be unique."))
    (setf (gethash id identifiers) t))
  nil)

(-> self-scenario-validate (list list) list)
(defun self-scenario-validate (catalog known-runners)
  "Return CATALOG after checking every entry against KNOWN-RUNNERS.

Signal SOURCE-MUTATION-ERROR for malformed, duplicate, unknown-runner,
non-portable or excessive entries."
  (unless (listp catalog)
    (self-scenario--reject "The scenario catalog must be a list."))
  (unless (self-scenario--portable-p catalog)
    (self-scenario--reject
     "The scenario catalog is not bounded proper portable data."))
  (let ((identifiers (make-hash-table :test #'eq)))
    (dolist (entry catalog)
      (self-scenario--validate-entry entry known-runners identifiers)))
  catalog)
