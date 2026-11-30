(in-package #:autolith)

;;;; -- Durable Desktop Mutation View --

(defparameter *desktop-mutation-view-operation-limit* 20
  "The greatest number of commit operations one refresh displays.")

(defparameter *desktop-mutation-view-generation-limit* 50
  "The greatest number of selected generations one refresh displays.")

(defparameter *desktop-mutation-view-skip-limit* 20
  "The greatest number of replay skips one refresh displays.")

(defparameter *desktop-mutation-view-refresh-milliseconds* 500
  "How often a running widget refreshes its durable desktop status.")

(defstruct (desktop-mutation-view
            (:constructor %make-desktop-mutation-view))
  "The GTK durable mutation status, rollback, and immutable surface."
  controller
  subscription
  dispatcher
  (worker-function #'desktop-worker--run)
  (generation 0)
  (refreshing-p nil)
  widget
  status-label
  diff-label
  operations-label
  generations-list
  skips-label
  rollback-button
  immutable-button
  (immutable-p nil)
  (operations nil)
  (pending-diff "")
  (generations nil)
  (generation-ids nil)
  (current-generation nil)
  (running-generation nil)
  (replay-skips nil)
  (last-error nil)
  (selected-generation-id nil)
  (status-text ""))

(-> desktop-mutation-view--post-main (desktop-mutation-view function) null)
(defun desktop-mutation-view--post-main (view function)
  "Run FUNCTION on the GTK main loop in FIFO order."
  (desktop-main-loop-dispatcher-post
   (desktop-mutation-view-dispatcher view) function))

(-> desktop-mutation-view--post-main-if-current
    (desktop-mutation-view integer function) null)
(defun desktop-mutation-view--post-main-if-current (view generation function)
  "Run FUNCTION on the GTK main loop only while GENERATION is still current."
  (desktop-mutation-view--post-main
   view
   (lambda ()
     (when (eql generation (desktop-mutation-view-generation view))
       (funcall function))))
  nil)

(-> desktop-mutation-view--post-worker (desktop-mutation-view function) null)
(defun desktop-mutation-view--post-worker (view function)
  "Run FUNCTION on a worker so disk and subscription work never block GTK."
  (funcall (desktop-mutation-view-worker-function view) function)
  nil)

(-> desktop-mutation-view--skip-descriptors (list) list)
(defun desktop-mutation-view--skip-descriptors (skips)
  "Return bounded reason and key metadata for SKIPS, never their source text."
  (loop for skip in skips
        for count from 1
        while (<= count *desktop-mutation-view-skip-limit*)
        when (typep skip 'image-replay-skip)
          collect (list :reason (image-replay-skip-reason skip)
                        :key    (desktop-commit--safe-text
                                 (image-replay-skip-key skip)
                                 :limit *desktop-commit-condition-limit*))))

(-> desktop-mutation-view--operation-descriptor (list) list)
(defun desktop-mutation-view--operation-descriptor (record)
  "Return the bounded, redacted status fields RECORD may display."
  (list :id                  (getf record :id)
        :title               (desktop-commit--safe-text
                              (or (getf record :title) "")
                              :limit *desktop-commit-title-limit*)
        :state               (getf record :state)
        :report              (desktop-commit--safe-text
                              (or (getf record :report) "")
                              :limit *desktop-commit-report-limit*)
        :condition           (desktop-commit--safe-text
                              (or (getf record :condition) "")
                              :limit *desktop-commit-condition-limit*)
        :replay-skips        (desktop-mutation-view--skip-descriptors
                              (getf record :replay-skips))
        :published-p         (getf record :published-p)
        :restored-p          (getf record :restored-p)
        :restart-requested-p (getf record :restart-requested-p)))

(-> desktop-mutation-view--generation-descriptor
    (configuration image-commit string) list)
(defun desktop-mutation-view--generation-descriptor
    (configuration commit current-identifier)
  "Return the display fields for COMMIT, naming the selected generation."
  (let ((identifier (image-commit-identifier commit)))
    (list :id          identifier
          :title       (desktop-commit--safe-text
                        (image-commit-title commit)
                        :limit *desktop-commit-title-limit*)
          :current-p   (and current-identifier
                            (string= identifier current-identifier))
          :confirmed-p (desktop-generation--result-p
                        configuration identifier ':committed))))

(-> desktop-mutation-view--collect (desktop-mutation-view) list)
(defun desktop-mutation-view--collect (view)
  "Return VIEW's next bounded status snapshot, redacted for display."
  (let* ((controller    (desktop-mutation-view-controller view))
         (profile       (desktop-commit-controller-profile controller))
         (configuration (desktop-profile-configuration profile)))
    (list
     :operations
     (loop for record in (desktop-commit-statuses controller)
           for count from 1
           while (<= count *desktop-mutation-view-operation-limit*)
           collect (desktop-mutation-view--operation-descriptor record))
     :pending-diff
     (desktop-commit-pending-diff controller)
     :generations
     (loop for commit in (desktop-generation-list profile)
           for count from 1
           while (<= count *desktop-mutation-view-generation-limit*)
           collect (desktop-mutation-view--generation-descriptor
                    configuration commit
                    (and (desktop-generation-current profile)
                         (image-commit-identifier
                          (desktop-generation-current profile)))))
     :current-generation
     (when-let ((current (desktop-generation-current profile)))
       (image-commit-identifier current))
     :running-generation *active-image-commit-identifier*
     :replay-skips
     (desktop-mutation-view--skip-descriptors
      (desktop-generation-replay-skips profile))
     :error              nil)))

(-> desktop-mutation-view--operation-text (list) string)
(defun desktop-mutation-view--operation-text (operations)
  "Render OPERATIONS' status records as bounded plain text."
  (if operations
      (with-output-to-string (stream)
        (dolist (record operations)
          (format stream "~A  ~(~A~)"
                  (getf record :title)
                  (or (getf record :state) "unknown"))
          (when (plusp (length (getf record :condition)))
            (format stream "~%  ~A" (getf record :condition)))
          (when (plusp (length (getf record :report)))
            (format stream "~%  ~A" (getf record :report)))
          (dolist (skip (getf record :replay-skips))
            (format stream "~%  skipped ~(~A~) ~A"
                    (getf skip :reason) (getf skip :key)))
          (terpri stream)))
      "No desktop commit operations."))

(-> desktop-mutation-view--selected-ancestor
    (desktop-mutation-view)
    (option list))
(defun desktop-mutation-view--selected-ancestor (view)
  "Return VIEW's chosen older confirmed generation, or NIL."
  (let ((identifier (desktop-mutation-view-selected-generation-id view)))
    (and identifier
         (find-if (lambda (generation)
                    (and (string= identifier (getf generation :id))
                         (not (getf generation :current-p))
                         (getf generation :confirmed-p)))
                  (desktop-mutation-view-generations view)))))

(-> desktop-mutation-view--render (desktop-mutation-view) null)
(defun desktop-mutation-view--render (view)
  "Refresh VIEW's widgets from its last collected snapshot on the GTK thread."
  (when (desktop-mutation-view-widget view)
    (setf (gtk:label-text (desktop-mutation-view-diff-label view))
          (or (desktop-mutation-view-pending-diff view) ""))
    (setf (gtk:label-text (desktop-mutation-view-operations-label view))
          (desktop-mutation-view--operation-text
           (desktop-mutation-view-operations view)))
    (setf (gtk:label-text (desktop-mutation-view-skips-label view))
          (if (desktop-mutation-view-replay-skips view)
              (with-output-to-string (stream)
                (dolist (skip (desktop-mutation-view-replay-skips view))
                  (format stream "~(~A~)  ~A~%"
                          (getf skip :reason) (getf skip :key))))
              "No replay skips."))
    (gtk:list-box-remove-all (desktop-mutation-view-generations-list view))
    (setf (desktop-mutation-view-generation-ids view) nil)
    (dolist (generation (desktop-mutation-view-generations view))
      (let ((row (gtk:make-label
                  :str (format nil "~A  ~A~@[  [selected]~]~@[  [running]~]~@[  [unconfirmed]~]"
                               (getf generation :id)
                               (getf generation :title)
                               (getf generation :current-p)
                               (and (desktop-mutation-view-running-generation view)
                                    (string= (getf generation :id)
                                             (desktop-mutation-view-running-generation
                                              view)))
                               (not (getf generation :confirmed-p))))))
        (setf (gtk:list-box-activate-on-single-click-p
               (desktop-mutation-view-generations-list view))
              t)
        (gtk:list-box-append
         (desktop-mutation-view-generations-list view) row)))
    (setf (desktop-mutation-view-generation-ids view)
          (mapcar (lambda (generation) (getf generation :id))
                  (desktop-mutation-view-generations view)))
    (let ((selected (desktop-mutation-view--selected-ancestor view)))
      (unless selected
        (setf (desktop-mutation-view-selected-generation-id view) nil))
      (setf (gtk:widget-sensitive-p
             (desktop-mutation-view-rollback-button view))
            (and selected
                 (not (desktop-mutation-view-immutable-p view)))))
    (setf (gtk:button-label (desktop-mutation-view-immutable-button view))
          (if (desktop-mutation-view-immutable-p view)
              "Immutable mode: on"
              "Immutable mode: off"))
    (setf (desktop-mutation-view-status-text view)
          (or (desktop-mutation-view-last-error view)
              (let ((current (desktop-mutation-view-current-generation view))
                    (running (desktop-mutation-view-running-generation view)))
                (cond
                  ((and current running (not (string= current running)))
                   (format nil "Selected ~A; running ~A until the desktop restarts."
                           current running))
                  (current
                   (format nil "Selected generation ~A." current))
                  (t
                   "The base image is selected.")))))
    (setf (gtk:label-text (desktop-mutation-view-status-label view))
          (desktop-mutation-view-status-text view)))
  nil)

(-> desktop-mutation-view-rebind (desktop-mutation-view desktop-subscription) null)
(defun desktop-mutation-view-rebind (view subscription)
  "Make SUBSCRIPTION current in VIEW, dropping results for the old attachment."
  (setf (desktop-mutation-view-subscription view) subscription
        (desktop-mutation-view-immutable-p view)
        (desktop-subscription-immutable-p subscription)
        (desktop-mutation-view-refreshing-p view) nil
        (desktop-mutation-view-selected-generation-id view) nil
        (desktop-mutation-view-last-error view) nil)
  (incf (desktop-mutation-view-generation view))
  (desktop-mutation-view--render view)
  nil)

(-> desktop-mutation-view-refresh (desktop-mutation-view) null)
(defun desktop-mutation-view-refresh (view)
  "Collect durable desktop status off the GTK thread and display it on that thread."
  (unless (desktop-mutation-view-refreshing-p view)
    (let ((generation (desktop-mutation-view-generation view)))
      (setf (desktop-mutation-view-refreshing-p view) t)
      (desktop-mutation-view--post-worker
       view
       (lambda ()
         (let ((snapshot
                 (handler-case
                     (desktop-mutation-view--collect view)
                   (error (condition)
                     (list :operations         nil
                           :pending-diff       ""
                           :generations        nil
                           :current-generation nil
                           :running-generation nil
                           :replay-skips       nil
                           :error
                           (desktop-commit--safe-text
                            (condition--report-text
                             condition :limit *desktop-commit-condition-limit*)
                            :limit *desktop-commit-condition-limit*))))))
           (desktop-mutation-view--post-main-if-current
            view generation
            (lambda ()
              (setf (desktop-mutation-view-operations view)
                    (getf snapshot :operations)
                    (desktop-mutation-view-pending-diff view)
                    (getf snapshot :pending-diff)
                    (desktop-mutation-view-generations view)
                    (getf snapshot :generations)
                    (desktop-mutation-view-current-generation view)
                    (getf snapshot :current-generation)
                    (desktop-mutation-view-running-generation view)
                    (getf snapshot :running-generation)
                    (desktop-mutation-view-replay-skips view)
                    (getf snapshot :replay-skips)
                    (desktop-mutation-view-last-error view)
                    (getf snapshot :error)
                    (desktop-mutation-view-refreshing-p view) nil)
              (desktop-mutation-view--render view))))))))
  nil)

(-> desktop-mutation-view--set-status (desktop-mutation-view string) null)
(defun desktop-mutation-view--set-status (view text)
  "Show TEXT immediately, or retain it when VIEW has no widget."
  (setf (desktop-mutation-view-status-text view) text)
  (when (desktop-mutation-view-widget view)
    (setf (gtk:label-text (desktop-mutation-view-status-label view)) text))
  nil)

(-> desktop-mutation-view--rollback-durable
    (desktop-mutation-view string)
    (values (or null string) &optional))
(defun desktop-mutation-view--rollback-durable (view generation-id)
  "Select GENERATION-ID and request restart without touching GTK.

Return NIL when the restart was requested, or a bounded redacted failure string.
Every caller on a worker must publish the result through POST-MAIN-IF-CURRENT."
  (cond
    ((not (and (stringp generation-id)
               (plusp (length generation-id))))
     "A generation identifier is required.")
    ((desktop-mutation-view-immutable-p view)
     "Desktop mutation is disabled in immutable mode.")
    (t
     (let ((controller (desktop-mutation-view-controller view)))
       (handler-case
           (progn
             (desktop-generation-rollback
              (desktop-commit-controller-profile controller)
              generation-id)
             (desktop-commit-request-restart
              controller
              :reason     (format nil "Manual rollback to ~A." generation-id)
              :generation generation-id)
             nil)
         (error (condition)
           (desktop-commit--safe-text
            (condition--report-text
             condition :limit *desktop-commit-condition-limit*)
            :limit *desktop-commit-condition-limit*)))))))

(-> desktop-mutation-view--publish-rollback
    (desktop-mutation-view (option string) string) null)
(defun desktop-mutation-view--publish-rollback (view failure generation-id)
  "Show FAILURE or the successful restart selection on the GTK thread."
  (desktop-mutation-view--set-status
   view
   (or failure
       (format nil "Selected ~A; restarting the desktop." generation-id)))
  nil)

(-> desktop-mutation-view--rollback-async (desktop-mutation-view string) null)
(defun desktop-mutation-view--rollback-async (view generation-id)
  "Do durable rollback work on a worker and publish its result on the GTK thread."
  (let ((generation (desktop-mutation-view-generation view)))
    (desktop-mutation-view--post-worker
     view
     (lambda ()
       (let ((failure (desktop-mutation-view--rollback-durable view generation-id)))
         (desktop-mutation-view--post-main-if-current
          view generation
          (lambda ()
            (desktop-mutation-view--publish-rollback
             view failure generation-id)))))))
  nil)

(-> desktop-mutation-view-rollback
    (desktop-mutation-view string)
    (values (or null string) &optional))
(defun desktop-mutation-view-rollback (view generation-id)
  "Select confirmed GENERATION-ID and request the supervised desktop restart.

This call runs on the GTK main loop. Workers use
DESKTOP-MUTATION-VIEW--ROLLBACK-ASYNC so no GTK object is touched off-main."
  (let ((failure (desktop-mutation-view--rollback-durable view generation-id)))
    (desktop-mutation-view--publish-rollback view failure generation-id)
    failure))

(-> desktop-mutation-view-set-immutable
    (desktop-mutation-view boolean)
    null)
(defun desktop-mutation-view-set-immutable (view enabled-p)
  "Disable or restore VIEW's durable mutation controls.

Enabling immutable mode suppresses subsequent capabilities by reconnecting the
desktop subscription; disabling it leaves the current attachment alone, so the
next attachment is the first that advertises mutation again."
  (unless (member enabled-p '(t nil) :test #'eq)
    (error 'image-commit-error
           :message   "Desktop immutable mode takes a boolean."
           :tool-name "desktop mutation view"
           :pathname  nil
           :stage     ':validation))
  (setf (desktop-mutation-view-immutable-p view) enabled-p)
  (when (desktop-mutation-view-widget view)
    (setf (gtk:widget-sensitive-p (desktop-mutation-view-rollback-button view))
          (not enabled-p))
    (setf (gtk:button-label (desktop-mutation-view-immutable-button view))
          (if enabled-p "Immutable mode: on" "Immutable mode: off")))
  (when-let ((subscription (desktop-mutation-view-subscription view)))
    (let ((generation (desktop-mutation-view-generation view)))
      (desktop-mutation-view--post-worker
       view
       (lambda ()
         (handler-case
             (progn
               (desktop-subscription-set-immutable subscription enabled-p)
               (when enabled-p
                 (desktop-subscription-reconnect subscription))
               (desktop-mutation-view--post-main-if-current
                view generation
                (lambda ()
                  (desktop-mutation-view--set-status
                   view
                   (if enabled-p
                       "Immutable mode enabled; the desktop is reconnecting without mutation."
                       "Immutable mode disabled; mutation returns on the next attachment.")))))
           (error (condition)
             (desktop-mutation-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-mutation-view--set-status
                 view
                 (desktop-commit--safe-text
                  (condition--report-text condition
                                          :limit *desktop-commit-condition-limit*)
                  :limit *desktop-commit-condition-limit*))))))))))
  nil)

(-> desktop-mutation-view--generation-row-activated
    (desktop-mutation-view t) null)
(defun desktop-mutation-view--generation-row-activated (view row)
  "Choose the generation ROW names as a rollback target."
  (let* ((index      (gtk:list-box-row-index row))
         (identifier (and index
                          (nth index
                               (desktop-mutation-view-generation-ids view)))))
    (setf (desktop-mutation-view-selected-generation-id view) identifier)
    (desktop-mutation-view--render view))
  nil)

(-> desktop-mutation-view--rollback-selected (desktop-mutation-view) null)
(defun desktop-mutation-view--rollback-selected (view)
  "Request rollback to the chosen older confirmed generation."
  (let ((selected (desktop-mutation-view--selected-ancestor view)))
    (if selected
        (desktop-mutation-view--rollback-async view (getf selected :id))
        (desktop-mutation-view--set-status
         view "Select an older confirmed generation first.")))
  nil)

(-> desktop-mutation-view--build-widget (desktop-mutation-view) t)
(defun desktop-mutation-view--build-widget (view)
  "Build VIEW's GTK surface and return it."
  (let* ((box                (gtk:make-box :orientation gtk:+orientation-vertical+
                                          :spacing      4))
         (status             (gtk:make-label :str "Durable mutation status"))
         (diff               (gtk:make-label :str ""))
         (operations         (gtk:make-label :str ""))
         (generations        (gtk:make-list-box))
         (generations-scroll (gtk:make-scrolled-window))
         (skips              (gtk:make-label :str ""))
         (rollback           (gtk:make-button :label "Roll back to selected generation"))
         (immutable          (gtk:make-button :label "Immutable mode: off")))
    (setf (desktop-mutation-view-status-label view) status
          (desktop-mutation-view-diff-label view) diff
          (desktop-mutation-view-operations-label view) operations
          (desktop-mutation-view-generations-list view) generations
          (desktop-mutation-view-skips-label view) skips
          (desktop-mutation-view-rollback-button view) rollback
          (desktop-mutation-view-immutable-button view) immutable
          (gtk:widget-name box) "desktop-mutation-view"
          (gtk:widget-name status) "desktop-mutation-status"
          (gtk:widget-name diff) "desktop-mutation-diff"
          (gtk:widget-name operations) "desktop-mutation-operations"
          (gtk:widget-name generations) "desktop-mutation-generations"
          (gtk:widget-name skips) "desktop-mutation-skips"
          (gtk:widget-name rollback) "desktop-mutation-rollback"
          (gtk:widget-name immutable) "desktop-mutation-immutable"
          (gtk:label-wrap-p diff) t
          (gtk:label-wrap-p operations) t
          (gtk:label-wrap-p skips) t
          (gtk:list-box-activate-on-single-click-p generations) t
          (gtk:widget-size-request generations-scroll) '(-1 120)
          (gtk:scrolled-window-child generations-scroll) generations)
    (gtk:box-append box status)
    (gtk:box-append box diff)
    (gtk:box-append box operations)
    (gtk:box-append box generations-scroll)
    (gtk:box-append box skips)
    (gtk:box-append box rollback)
    (gtk:box-append box immutable)
    (gtk:connect rollback "clicked"
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-mutation-view--rollback-selected view)))
    (gtk:connect immutable "clicked"
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-mutation-view-set-immutable
                    view (not (desktop-mutation-view-immutable-p view)))))
    (gtk:connect generations "row-activated"
                 (lambda (list-box row)
                   (declare (ignore list-box))
                   (desktop-mutation-view--generation-row-activated view row)))
    box))

(-> desktop-mutation-view-create
    (desktop-commit-controller &key (:subscription (option desktop-subscription)))
    desktop-mutation-view)
(defun desktop-mutation-view-create (controller &key subscription)
  "Create the durable mutation surface over CONTROLLER and SUBSCRIPTION.

The same child-owned controller drives status, rollback restart requests, and
the Task 7 restart monitor."
  (unless (typep controller 'desktop-commit-controller)
    (error 'image-commit-error
           :message   "A desktop mutation view requires the desktop commit controller."
           :tool-name "desktop mutation view"
           :pathname  nil
           :stage     ':validation))
  (let ((view (%make-desktop-mutation-view
               :controller   controller
               :subscription subscription
               :dispatcher   (desktop-main-loop-dispatcher-create)
               :immutable-p  (and subscription
                                  (desktop-subscription-immutable-p subscription)))))
    (setf (desktop-mutation-view-widget view)
          (desktop-mutation-view--build-widget view))
    (desktop-mutation-view--render view)
    view))
