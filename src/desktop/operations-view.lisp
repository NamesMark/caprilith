(in-package #:autolith)

;;;; -- Desktop Operations View --

(defparameter +desktop-operations-transcript-limit+ 4096
  "The greatest number of transcript characters one job page carries.")

(define-condition desktop-operations-error (error)
  ((message
    :initarg       :message
    :reader        desktop-operations-error-message
    :documentation "A safe description of the failed desktop operation."))
  (:report (lambda (condition stream)
             (write-string (desktop-operations-error-message condition) stream)))
  (:documentation "A desktop native operation the world refused or did not complete."))

(defstruct (desktop-operations-view
            (:constructor %make-desktop-operations-view))
  "The GTK approvals, jobs, and settings surface over one desktop subscription."
  subscription
  projection
  dispatcher
  (worker-function #'desktop-worker--run)
  (generation 0)
  avatar
  widget
  approval-widget
  approval-title
  approval-entry
  approval-options
  jobs-list
  transcript-label
  job-input-buffer
  more-button
  model-list
  permission-list
  reduced-motion-button
  status-label
  (reduced-motion-p nil)
  (selected-job-id nil)
  (transcript-text "")
  (transcript-offset 0)
  (transcript-complete-p t)
  (answered-approval-id nil)
  (approval-values nil)
  (approval-labels nil)
  (job-ids nil)
  (model-values nil)
  (model-labels nil)
  (permission-values nil)
  (permission-labels nil)
  (last-approval-id :unset)
  (last-approval-signature :unset)
  (last-jobs-signature :unset)
  (last-settings-core :unset)
  (last-settings-signature :unset)
  (last-transcript-text :unset)
  (setting-values nil)
  mutation-view)

(-> desktop-operations-view--post-main (desktop-operations-view function) null)
(defun desktop-operations-view--post-main (view function)
  "Run FUNCTION on the GTK main loop in FIFO order."
  (desktop-main-loop-dispatcher-post
   (desktop-operations-view-dispatcher view) function))

(-> desktop-operations-view--post-main-if-current
    (desktop-operations-view integer function) null)
(defun desktop-operations-view--post-main-if-current (view generation function)
  "Run FUNCTION on the GTK main loop only while GENERATION is still current."
  (desktop-operations-view--post-main
   view
   (lambda ()
     (when (eql generation (desktop-operations-view-generation view))
       (funcall function))))
  nil)

(-> desktop-operations-view--post-worker (desktop-operations-view function) null)
(defun desktop-operations-view--post-worker (view function)
  "Run FUNCTION on a worker so no native call touches a GTK callback."
  (funcall (desktop-operations-view-worker-function view) function)
  nil)

(-> desktop-operations-view--call-on (desktop-subscription keyword &rest t) t)
(defun desktop-operations-view--call-on (subscription command &rest arguments)
  "Send one native COMMAND through the captured SUBSCRIPTION."
  (apply #'desktop-subscription-call subscription command arguments))

(-> desktop-operations-view--native-value (t) t)
(defun desktop-operations-view--native-value (reply)
  "Return REPLY's successful native value, or signal its report."
  (let ((result (getf reply :result)))
    (unless (and (listp result) (eq (getf result :outcome) :ok))
      (error 'desktop-operations-error
             :message (or (and (listp result) (getf result :report))
                          "The world did not complete the operation.")))
    (getf result :value)))

(-> desktop-operations-view--name-equal (t t) boolean)
(defun desktop-operations-view--name-equal (left right)
  "Return whether LEFT and RIGHT name the same setting or value."
  (and left right
       (string-equal (if (symbolp left) (symbol-name left) (princ-to-string left))
                     (if (symbolp right) (symbol-name right) (princ-to-string right)))))

(-> desktop-operations-view--set-status (desktop-operations-view string) null)
(defun desktop-operations-view--set-status (view text)
  "Show TEXT on VIEW's status line."
  (setf (gtk:label-text (desktop-operations-view-status-label view)) text)
  nil)

(-> desktop-operations-view--jobs (list) list)
(defun desktop-operations-view--jobs (state)
  "Return the job rows STATE carries, or an empty list."
  (let ((jobs (getf state :jobs)))
    (cond
      ((and (listp jobs) (eq (first jobs) :items))
       (getf jobs :items))
      ((listp jobs)
       jobs)
      (t
       nil))))

(-> desktop-operations-view--setting-items (list) list)
(defun desktop-operations-view--setting-items (state)
  "Return the setting items STATE carries, or an empty list."
  (let ((settings (getf state :settings)))
    (cond
      ((and (listp settings) (eq (first settings) :items))
       (getf settings :items))
      ((listp settings)
       settings)
      (t
       nil))))

(-> desktop-operations-view--model-items (list) list)
(defun desktop-operations-view--model-items (state)
  "Return the model items STATE carries, or an empty list."
  (let ((models (getf state :models)))
    (cond
      ((and (listp models) (eq (first models) :items))
       (getf models :items))
      ((listp models)
       models)
      (t
       nil))))

(-> desktop-operations-view--find-setting (list t) (option list))
(defun desktop-operations-view--find-setting (state name)
  "Return the advertised state setting named NAME, or NIL."
  (find-if (lambda (item)
             (desktop-operations-view--name-equal (getf item :name) name))
           (desktop-operations-view--setting-items state)))

(-> desktop-operations-view--setting-value (desktop-operations-view list) t)
(defun desktop-operations-view--setting-value (view item)
  "Return ITEM's value, preferring a value the world reported after a change."
  (let ((override (assoc (getf item :name)
                         (desktop-operations-view-setting-values view)
                         :test #'desktop-operations-view--name-equal)))
    (if override
        (rest override)
        (getf item :value))))

(-> desktop-operations-view--advertised-value-p (list t t) boolean)
(defun desktop-operations-view--advertised-value-p (state name value)
  "Return whether the world advertises VALUE for the setting NAME."
  (let ((item (desktop-operations-view--find-setting state name)))
    (cond
      ((null item)
       nil)
      ((not (getf item :adjustable-p))
       nil)
      ((desktop-operations-view--name-equal name :model)
       (some (lambda (model)
               (desktop-operations-view--name-equal (getf model :id) value))
             (desktop-operations-view--model-items state)))
      (t
       (let ((options (getf item :options)))
         (if options
             (some (lambda (option)
                     (desktop-operations-view--name-equal option value))
                   options)
             t))))))

(-> desktop-operations-view--approval-option-value (t) (option string))
(defun desktop-operations-view--approval-option-value (option)
  "Return the server-offered value OPTION names, or NIL."
  (cond
    ((stringp option)
     option)
    ((consp option)
     (let ((value (getf option :value)))
       (and (stringp value) value)))))

(-> desktop-operations-view--approval-option-label (t) string)
(defun desktop-operations-view--approval-option-label (option)
  "Return the display label OPTION carries."
  (cond
    ((stringp option)
     option)
    ((consp option)
     (let ((description (getf option :description)))
       (if (and (stringp description) (plusp (length description)))
           description
           (or (getf option :value) ""))))
    (t
     "")))

(-> desktop-operations-view--approval-options (list) list)
(defun desktop-operations-view--approval-options (approval)
  "Return APPROVAL's actionable options."
  (remove-if-not #'desktop-operations-view--approval-option-value
                 (getf approval :options)))

(-> desktop-operations-view--render-approval (desktop-operations-view list) null)
(defun desktop-operations-view--render-approval (view state)
  "Render the authoritative pending approval in STATE."
  (let* ((approval   (getf state :pending-approval))
         (identifier (getf approval :id))
         (answered   (desktop-operations-view-answered-approval-id view)))
    (unless (equal identifier (desktop-operations-view-last-approval-id view))
      (setf (desktop-operations-view-last-approval-id view) identifier
            (desktop-operations-view-answered-approval-id view) nil
            answered nil
            (desktop-operations-view-last-approval-signature view) :unset))
    (let ((signature (list approval
                           (desktop-operations-view-answered-approval-id view))))
      (unless (equal signature
                     (desktop-operations-view-last-approval-signature view))
        (setf (desktop-operations-view-last-approval-signature view) signature)
        (setf (gtk:widget-visible-p
               (desktop-operations-view-approval-widget view))
              (not (null approval))
              (gtk:label-text (desktop-operations-view-approval-title view))
              (if approval
                  (format nil "Approval required: ~A"
                          (or (getf approval :title) "operation"))
                  ""))
        (setf (gtk:label-text (desktop-operations-view-approval-entry view))
              (or (getf approval :entry) ""))
        (let ((options (desktop-operations-view--approval-options approval)))
          (setf (desktop-operations-view-approval-values view) nil
                (desktop-operations-view-approval-labels view) nil)
          (gtk:list-box-remove-all
           (desktop-operations-view-approval-options view))
          (cond
            ((null approval)
             nil)
            ((and answered identifier (string= identifier answered))
             (setf (desktop-operations-view-approval-labels view)
                   (list "Answer sent; waiting for the world."))
             (gtk:list-box-append
              (desktop-operations-view-approval-options view)
              (gtk:make-label :str "Answer sent; waiting for the world.")))
            (t
             (setf (desktop-operations-view-approval-values view)
                   (mapcar (lambda (option)
                             (cons identifier
                                   (desktop-operations-view--approval-option-value
                                    option)))
                           options)
                   (desktop-operations-view-approval-labels view)
                   (mapcar #'desktop-operations-view--approval-option-label
                           options))
             (dolist (label (desktop-operations-view-approval-labels view))
               (gtk:list-box-append
                (desktop-operations-view-approval-options view)
                (gtk:make-label :str label))))))))
    nil))

(-> desktop-operations-view--render-jobs (desktop-operations-view list) null)
(defun desktop-operations-view--render-jobs (view state)
  "Render the job rows STATE carries."
  (let ((jobs (desktop-operations-view--jobs state)))
    (unless (equal jobs (desktop-operations-view-last-jobs-signature view))
      (setf (desktop-operations-view-last-jobs-signature view) jobs)
      (let ((list-box (desktop-operations-view-jobs-list view)))
        (gtk:list-box-remove-all list-box)
        (setf (desktop-operations-view-job-ids view) nil)
        (dolist (job jobs)
          (let ((identifier (getf job :id)))
            (when (non-empty-string-p identifier)
              (setf (desktop-operations-view-job-ids view)
                    (nconc (desktop-operations-view-job-ids view)
                           (list identifier)))
              (gtk:list-box-append
               list-box
               (gtk:make-label
                :str (format nil "~A  ~A~@[  ~A~]"
                             identifier
                             (or (getf job :state) "")
                             (or (getf job :activity)
                                 (getf job :role))))))))))
   nil))

(-> desktop-operations-view--render-transcript (desktop-operations-view) null)
(defun desktop-operations-view--render-transcript (view)
  "Show VIEW's currently opened transcript page."
  (let ((text (desktop-operations-view-transcript-text view)))
    (unless (equal text (desktop-operations-view-last-transcript-text view))
      (setf (desktop-operations-view-last-transcript-text view) text
            (gtk:label-text (desktop-operations-view-transcript-label view)) text)))
  nil)

(-> desktop-operations-view--render-settings (desktop-operations-view list) null)
(defun desktop-operations-view--render-settings (view state)
  "Render advertised model and permission controls from STATE."
  (let* ((settings (desktop-operations-view--setting-items state))
         (models   (desktop-operations-view--model-items state))
         (core     (list settings models)))
    (unless (equal core (desktop-operations-view-last-settings-core view))
      (setf (desktop-operations-view-last-settings-core view) core
            (desktop-operations-view-setting-values view) nil))
    (let ((signature (list core (desktop-operations-view-setting-values view))))
      (unless (equal signature
                     (desktop-operations-view-last-settings-signature view))
        (setf (desktop-operations-view-last-settings-signature view) signature)
        (desktop-operations-view--render-models view state models)
        (desktop-operations-view--render-permissions view state))))
  nil)

(-> desktop-operations-view--render-models (desktop-operations-view list list) null)
(defun desktop-operations-view--render-models (view state models)
  "Render one control for every model STATE advertises."
  (let* ((item     (desktop-operations-view--find-setting state :model))
         (name     (and item (getf item :name)))
         (list-box (desktop-operations-view-model-list view)))
    (gtk:list-box-remove-all list-box)
    (setf (desktop-operations-view-model-values view) nil
          (desktop-operations-view-model-labels view) nil)
    (when (and item name (getf item :adjustable-p))
      (let ((current (desktop-operations-view--setting-value view item)))
        (dolist (model models)
          (let ((identifier (getf model :id)))
            (when (non-empty-string-p identifier)
              (let ((label (format nil "~A (~A)~A"
                                   identifier
                                   (or (getf model :provider) "provider")
                                   (if (desktop-operations-view--name-equal
                                        current identifier)
                                       " [current]"
                                       ""))))
                (setf (desktop-operations-view-model-values view)
                      (nconc (desktop-operations-view-model-values view)
                             (list (list name identifier)))
                      (desktop-operations-view-model-labels view)
                      (nconc (desktop-operations-view-model-labels view)
                             (list label)))
                (gtk:list-box-append
                 list-box (gtk:make-label :str label))))))))
    nil))

(-> desktop-operations-view--render-permissions (desktop-operations-view list) null)
(defun desktop-operations-view--render-permissions (view state)
  "Render one control for every permission mode STATE advertises."
  (let* ((item     (desktop-operations-view--find-setting state :permission-mode))
         (name     (and item (getf item :name)))
         (list-box (desktop-operations-view-permission-list view)))
    (gtk:list-box-remove-all list-box)
    (setf (desktop-operations-view-permission-values view) nil
          (desktop-operations-view-permission-labels view) nil)
    (when (and item name (getf item :adjustable-p))
      (let ((current (desktop-operations-view--setting-value view item)))
        (dolist (option (getf item :options))
          (let ((label (format nil "~A~A"
                               (string-capitalize (princ-to-string option))
                               (if (desktop-operations-view--name-equal
                                    current option)
                                   " [current]"
                                   ""))))
            (setf (desktop-operations-view-permission-values view)
                  (nconc (desktop-operations-view-permission-values view)
                         (list (list name option)))
                  (desktop-operations-view-permission-labels view)
                  (nconc (desktop-operations-view-permission-labels view)
                         (list label)))
            (gtk:list-box-append list-box (gtk:make-label :str label))))))
    nil))

(-> desktop-operations-view--render (desktop-operations-view) null)
(defun desktop-operations-view--render (view)
  "Refresh every operations widget from VIEW's current projection."
  (when (desktop-operations-view-widget view)
    (let ((state (desktop-projection-state
                  (desktop-operations-view-projection view))))
      (desktop-operations-view--render-approval view state)
      (desktop-operations-view--render-jobs view state)
      (desktop-operations-view--render-settings view state)
      (desktop-operations-view--render-transcript view))
    (when-let ((mutation (desktop-operations-view-mutation-view view)))
      (desktop-mutation-view-refresh mutation)))
  nil)

(-> desktop-operations-view-set-mutation-view
    (desktop-operations-view t) null)
(defun desktop-operations-view-set-mutation-view (view mutation-view)
  "Place MUTATION-VIEW at the top of VIEW without creating another controller."
  (setf (desktop-operations-view-mutation-view view) mutation-view)
  (when (and mutation-view
             (desktop-operations-view-widget view))
    (gtk:box-prepend (desktop-operations-view-widget view)
                     (desktop-mutation-view-widget mutation-view)))
  nil)

(-> desktop-operations-view-rebind
    (desktop-operations-view desktop-subscription) null)
(defun desktop-operations-view-rebind (view subscription)
  "Make SUBSCRIPTION and its projection current in VIEW, dropping channel-scoped UI state."
  (setf (desktop-operations-view-subscription view) subscription
        (desktop-operations-view-projection view)
        (desktop-subscription-projection subscription)
        (desktop-operations-view-answered-approval-id view) nil
        (desktop-operations-view-approval-values view) nil
        (desktop-operations-view-approval-labels view) nil
        (desktop-operations-view-last-approval-id view) :unset
        (desktop-operations-view-last-approval-signature view) :unset
        (desktop-operations-view-last-jobs-signature view) :unset
        (desktop-operations-view-selected-job-id view) nil
        (desktop-operations-view-transcript-text view) ""
        (desktop-operations-view-transcript-offset view) 0
        (desktop-operations-view-transcript-complete-p view) t
        (desktop-operations-view-last-transcript-text view) :unset
        (desktop-operations-view-setting-values view) nil
        (desktop-operations-view-last-settings-core view) :unset
        (desktop-operations-view-last-settings-signature view) :unset)
  (when-let ((mutation (desktop-operations-view-mutation-view view)))
    (desktop-mutation-view-rebind mutation subscription))
  (incf (desktop-operations-view-generation view))
  nil)

(-> desktop-operations-view-answer (desktop-operations-view string string) null)
(defun desktop-operations-view-answer (view approval-id value)
  "Answer the pending approval APPROVAL-ID with one server-offered VALUE.

A repeated or unknown answer sends nothing."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p approval-id)
             (stringp value))
    (let* ((subscription (desktop-operations-view-subscription view))
           (generation   (desktop-operations-view-generation view))
           (state        (desktop-projection-state
                          (desktop-operations-view-projection view)))
           (pending      (getf state :pending-approval))
           (options      (desktop-operations-view--approval-options pending))
           (answered     (desktop-operations-view-answered-approval-id view)))
      (cond
        ((not (and pending (equal approval-id (getf pending :id))))
         nil)
        ((and answered (string= approval-id answered))
         nil)
        ((not (some (lambda (option)
                      (string= value
                               (desktop-operations-view--approval-option-value
                                option)))
                    options))
         (desktop-operations-view--set-status
          view "The chosen answer is not offered by the world."))
        (t
         (setf (desktop-operations-view-answered-approval-id view) approval-id)
         (desktop-operations-view--post-worker
          view
          (lambda ()
            (handler-case
                (progn
                  (unless (getf (desktop-operations-view--call-on
                                 subscription :answer
                                 :approval approval-id :value value)
                                :accepted-p)
                    (error 'desktop-operations-error
                           :message "The world did not accept the answer."))
                  (desktop-operations-view--post-main-if-current
                   view generation
                   (lambda ()
                     (desktop-operations-view--set-status view "Answer sent.")
                     (desktop-operations-view--render view))))
              (error (condition)
                (desktop-operations-view--post-main-if-current
                 view generation
                 (lambda ()
                   (when (equal approval-id
                                (desktop-operations-view-answered-approval-id view))
                     (setf (desktop-operations-view-answered-approval-id view) nil))
                   (desktop-operations-view--set-status
                    view (princ-to-string condition))
                   (desktop-operations-view--render view)))))))))))
  nil)

(-> desktop-operations-view--store-transcript
    (desktop-operations-view &key (:text string) (:offset t) (:complete-p boolean)) null)
(defun desktop-operations-view--store-transcript
    (view &key text offset complete-p)
  "Store one transcript page on VIEW."
  (setf (desktop-operations-view-transcript-text view) text
        (desktop-operations-view-transcript-offset view) offset
        (desktop-operations-view-transcript-complete-p view) complete-p)
  nil)

(-> desktop-operations-view-open-job (desktop-operations-view string) null)
(defun desktop-operations-view-open-job (view job-id)
  "Open JOB-ID and show its first bounded transcript page."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((job (desktop-operations-view--native-value
                         (desktop-operations-view--call-on
                          subscription :job job-id)))
                   (transcript
                     (desktop-operations-view--native-value
                      (desktop-operations-view--call-on
                       subscription :job-transcript job-id
                       :output :text :offset 0
                       :limit                       +desktop-operations-transcript-limit+))))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--store-transcript
                   view
                   :text       (or (getf transcript :content) "")
                   :offset     (or (getf transcript :next-offset) 0)
                   :complete-p (not (null (getf transcript :complete))))
                  (desktop-operations-view--set-status
                   view
                   (format nil "Opened job ~A (~A)."
                           job-id (or (getf job :state) "unknown")))
                  (desktop-operations-view--render view))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view--load-more-transcript
    (desktop-operations-view) null)
(defun desktop-operations-view--load-more-transcript (view)
  "Fetch the transcript page after the one VIEW shows, when the world has more."
  (let ((job-id       (desktop-operations-view-selected-job-id view))
        (offset       (desktop-operations-view-transcript-offset view))
        (subscription (desktop-operations-view-subscription view))
        (generation   (desktop-operations-view-generation view)))
    (when (and job-id
               (not (desktop-operations-view-transcript-complete-p view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((transcript
                     (desktop-operations-view--native-value
                      (desktop-operations-view--call-on
                       subscription :job-transcript job-id
                       :output :text :offset offset
                       :limit                       +desktop-operations-transcript-limit+))))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (let ((next-offset (or (getf transcript :next-offset) offset)))
                    (when (> next-offset offset)
                      (desktop-operations-view--store-transcript
                       view
                       :text       (concatenate 'string
                                                (desktop-operations-view-transcript-text view)
                                                (or (getf transcript :content) ""))
                       :offset     next-offset
                       :complete-p (not (null (getf transcript :complete))))
                      (desktop-operations-view--render view))))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view-job-send (desktop-operations-view string string) null)
(defun desktop-operations-view-job-send (view job-id text)
  "Send TEXT to the job JOB-ID."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id)
             (stringp text))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((reply (desktop-operations-view--native-value
                           (desktop-operations-view--call-on
                            subscription :job-send job-id text))))
               (unless (getf reply :accepted)
                 (error 'desktop-operations-error
                        :message (or (getf reply :reason)
                                     "The job did not accept the input.")))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--set-status view "Job input sent.")
                  (desktop-operations-view--render view))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view-job-cancel (desktop-operations-view string) null)
(defun desktop-operations-view-job-cancel (view job-id)
  "Cancel the job JOB-ID."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((reply (desktop-operations-view--native-value
                           (desktop-operations-view--call-on
                            subscription :job-cancel job-id))))
               (unless (getf reply :accepted)
                 (error 'desktop-operations-error
                        :message "The job did not accept cancellation."))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--set-status
                   view "Job cancellation requested.")
                  (desktop-operations-view--render view))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view-set-setting (desktop-operations-view t t) null)
(defun desktop-operations-view-set-setting (view name value)
  "Set the advertised setting NAME to the advertised VALUE."
  (when (desktop-operations-view-p view)
    (let* ((subscription (desktop-operations-view-subscription view))
           (generation   (desktop-operations-view-generation view))
           (state        (desktop-projection-state
                          (desktop-operations-view-projection view))))
      (cond
        ((null (desktop-operations-view--find-setting state name))
         (desktop-operations-view--set-status
          view "The setting is not advertised by the world."))
        ((not (desktop-operations-view--advertised-value-p state name value))
         (desktop-operations-view--set-status
          view "The setting value is not advertised by the world."))
        (t
         (desktop-operations-view--post-worker
          view
          (lambda ()
            (handler-case
                (let ((updated (desktop-operations-view--native-value
                                (desktop-operations-view--call-on
                                 subscription :set-setting name value))))
                  (desktop-operations-view--post-main-if-current
                   view generation
                   (lambda ()
                     (setf (desktop-operations-view-setting-values view)
                           (acons (getf updated :name)
                                  (getf updated :value)
                                  (desktop-operations-view-setting-values view)))
                     (desktop-operations-view--set-status view "Setting updated.")
                     (desktop-operations-view--render view))))
              (error (condition)
                (desktop-operations-view--post-main-if-current
                 view generation
                 (lambda ()
                   (desktop-operations-view--set-status
                    view (princ-to-string condition))))))))))))
  nil)

(-> desktop-operations-view-set-avatar (desktop-operations-view t) null)
(defun desktop-operations-view-set-avatar (view avatar)
  "Attach AVATAR to VIEW and apply the local reduced-motion choice."
  (setf (desktop-operations-view-avatar view) avatar)
  (when avatar
    (desktop-avatar-set-reduced-motion
     avatar (desktop-operations-view-reduced-motion-p view)))
  nil)

(-> desktop-operations-view--toggle-reduced-motion (desktop-operations-view) null)
(defun desktop-operations-view--toggle-reduced-motion (view)
  "Toggle VIEW's local reduced-motion choice."
  (let ((enabled-p (not (desktop-operations-view-reduced-motion-p view)))
        (avatar    (desktop-operations-view-avatar view)))
    (setf (desktop-operations-view-reduced-motion-p view) enabled-p)
    (when avatar
      (desktop-avatar-set-reduced-motion avatar enabled-p)))
  nil)

(-> desktop-operations-view--send-selected-job (desktop-operations-view) null)
(defun desktop-operations-view--send-selected-job (view)
  "Send VIEW's job input to its selected job."
  (let ((job-id (desktop-operations-view-selected-job-id view))
        (text   (gtk:text-buffer-text
                 (desktop-operations-view-job-input-buffer view))))
    (if job-id
        (desktop-operations-view-job-send view job-id text)
        (desktop-operations-view--set-status view "Select a job first.")))
  nil)

(-> desktop-operations-view--cancel-selected-job (desktop-operations-view) null)
(defun desktop-operations-view--cancel-selected-job (view)
  "Cancel VIEW's selected job."
  (let ((job-id (desktop-operations-view-selected-job-id view)))
    (if job-id
        (desktop-operations-view-job-cancel view job-id)
        (desktop-operations-view--set-status view "Select a job first.")))
  nil)

(-> desktop-operations-view--approval-row-activated
    (desktop-operations-view t) null)
(defun desktop-operations-view--approval-row-activated (view row)
  "Answer the approval option ROW names."
  (let* ((index (gtk:list-box-row-index row))
         (entry (and index
                     (nth index
                          (desktop-operations-view-approval-values view)))))
    (when entry
      (desktop-operations-view-answer view (first entry) (rest entry))))
  nil)

(-> desktop-operations-view--job-row-activated (desktop-operations-view t) null)
(defun desktop-operations-view--job-row-activated (view row)
  "Open the job ROW names."
  (let* ((index      (gtk:list-box-row-index row))
         (identifier (and index
                          (nth index (desktop-operations-view-job-ids view)))))
    (when identifier
      (desktop-operations-view-open-job view identifier)))
  nil)

(-> desktop-operations-view--model-row-activated (desktop-operations-view t) null)
(defun desktop-operations-view--model-row-activated (view row)
  "Select the model ROW names."
  (let* ((index (gtk:list-box-row-index row))
         (entry (and index
                     (nth index (desktop-operations-view-model-values view)))))
    (when entry
      (destructuring-bind (name identifier) entry
        (desktop-operations-view-set-setting view name identifier))))
  nil)

(-> desktop-operations-view--permission-row-activated
    (desktop-operations-view t) null)
(defun desktop-operations-view--permission-row-activated (view row)
  "Select the permission mode ROW names."
  (let* ((index (gtk:list-box-row-index row))
         (entry (and index
                     (nth index
                          (desktop-operations-view-permission-values view)))))
    (when entry
      (destructuring-bind (name value) entry
        (desktop-operations-view-set-setting view name value))))
  nil)

(-> desktop-operations-view-create (desktop-subscription) desktop-operations-view)
(defun desktop-operations-view-create (subscription)
  "Create the GTK operations surface for SUBSCRIPTION."
  (let* ((projection            (desktop-subscription-projection subscription))
         (widget                (gtk:make-box :orientation gtk:+orientation-vertical+
                                              :spacing     6))
         (approval              (gtk:make-box :orientation gtk:+orientation-vertical+
                                              :spacing     4))
         (approval-title        (gtk:make-label :str ""))
         (approval-entry        (gtk:make-label :str ""))
         (approval-options      (gtk:make-list-box))
         (jobs-list             (gtk:make-list-box))
         (jobs-scroll           (gtk:make-scrolled-window))
         (transcript            (gtk:make-label :str ""))
         (transcript-scroll     (gtk:make-scrolled-window))
         (job-input             (gtk:make-text-view))
         (job-input-buffer      (gtk:text-view-buffer job-input))
         (job-input-scroll      (gtk:make-scrolled-window))
         (send-button           (gtk:make-button :label "Send job input"))
         (cancel-button         (gtk:make-button :label "Cancel job"))
         (more-button           (gtk:make-button :label "More transcript"))
         (model-list            (gtk:make-list-box))
         (permission-list       (gtk:make-list-box))
         (reduced-motion-button (gtk:make-button :label "Reduced motion"))
         (status                (gtk:make-label :str "")))
    (setf (gtk:widget-name widget) "desktop-operations-view"
          (gtk:widget-name approval) "desktop-approval-panel"
          (gtk:widget-name approval-title) "desktop-approval-title"
          (gtk:widget-name approval-entry) "desktop-approval-entry"
          (gtk:widget-name approval-options) "desktop-approval-options"
          (gtk:widget-name jobs-list) "desktop-jobs-list"
          (gtk:widget-name transcript) "desktop-job-transcript"
          (gtk:widget-name job-input) "desktop-job-input"
          (gtk:widget-name model-list) "desktop-model-list"
          (gtk:widget-name permission-list) "desktop-permission-options"
          (gtk:widget-name reduced-motion-button) "desktop-reduced-motion"
          (gtk:widget-name status) "desktop-operations-status"
          (gtk:label-wrap-p approval-entry) t
          (gtk:label-wrap-p transcript) t
          (gtk:list-box-activate-on-single-click-p approval-options) t
          (gtk:list-box-activate-on-single-click-p jobs-list) t
          (gtk:list-box-activate-on-single-click-p model-list) t
          (gtk:list-box-activate-on-single-click-p permission-list) t
          (gtk:widget-vexpand-p transcript-scroll) t
          (gtk:widget-size-request jobs-scroll) '(-1 110)
          (gtk:widget-size-request transcript-scroll) '(-1 160)
          (gtk:widget-size-request job-input-scroll) '(-1 60)
          (gtk:scrolled-window-child jobs-scroll) jobs-list
          (gtk:scrolled-window-child transcript-scroll) transcript
          (gtk:scrolled-window-child job-input-scroll) job-input)
    (gtk:box-append approval approval-title)
    (gtk:box-append approval approval-entry)
    (gtk:box-append approval approval-options)
    (gtk:box-append widget jobs-scroll)
    (gtk:box-append widget transcript-scroll)
    (gtk:box-append widget job-input-scroll)
    (gtk:box-append widget send-button)
    (gtk:box-append widget cancel-button)
    (gtk:box-append widget more-button)
    (gtk:box-append widget model-list)
    (gtk:box-append widget permission-list)
    (gtk:box-append widget reduced-motion-button)
    (gtk:box-append widget status)
    (let ((view (%make-desktop-operations-view
                 :subscription          subscription
                 :projection            projection
                 :dispatcher            (desktop-main-loop-dispatcher-create)
                 :widget                widget
                 :approval-widget       approval
                 :approval-title        approval-title
                 :approval-entry        approval-entry
                 :approval-options      approval-options
                 :jobs-list             jobs-list
                 :transcript-label      transcript
                 :job-input-buffer      job-input-buffer
                 :more-button           more-button
                 :model-list            model-list
                 :permission-list       permission-list
                 :reduced-motion-button reduced-motion-button
                 :status-label          status)))
      (gtk:connect send-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-operations-view--send-selected-job view)))
      (gtk:connect cancel-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-operations-view--cancel-selected-job view)))
      (gtk:connect more-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-operations-view--load-more-transcript view)))
      (gtk:connect reduced-motion-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (desktop-operations-view--toggle-reduced-motion view)))
      (gtk:connect approval-options "row-activated"
                   (lambda (list-box row)
                     (declare (ignore list-box))
                     (desktop-operations-view--approval-row-activated view row)))
      (gtk:connect jobs-list "row-activated"
                   (lambda (list-box row)
                     (declare (ignore list-box))
                     (desktop-operations-view--job-row-activated view row)))
      (gtk:connect model-list "row-activated"
                   (lambda (list-box row)
                     (declare (ignore list-box))
                     (desktop-operations-view--model-row-activated view row)))
      (gtk:connect permission-list "row-activated"
                   (lambda (list-box row)
                     (declare (ignore list-box))
                     (desktop-operations-view--permission-row-activated
                      view row)))
      (desktop-operations-view--render view)
      view)))
