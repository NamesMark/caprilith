(in-package #:autolith)

;;;; -- Desktop Shell Tests --

(defvar *desktop-shell-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(-> desktop-shell-tests--subscription (&key (:snapshot list)) desktop-subscription)
(defun desktop-shell-tests--subscription (&key (snapshot nil))
  "Return a desktop subscription whose projection carries SNAPSHOT."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (append (list :sequence 0)
                                      (copy-list snapshot)))
    (desktop-subscription-create nil projection :identifier "shell-test")))

(-> desktop-shell-tests--check (t string) null)
(defun desktop-shell-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-shell-tests-checks*)
  nil)

(-> desktop-shell-tests--same-widget-p (t t) boolean)
(defun desktop-shell-tests--same-widget-p (left right)
  "Return whether LEFT and RIGHT wrap the same GTK object."
  (and left right
       (sb-sys:sap= (gobject:object-pointer left)
                    (gobject:object-pointer right))))

(-> desktop-shell-tests--ancestor-p (t t) boolean)
(defun desktop-shell-tests--ancestor-p (ancestor widget)
  "Return whether ANCESTOR is WIDGET itself or one of its GTK parents."
  (loop for current = widget then (gtk:widget-parent current)
        while current
        thereis (desktop-shell-tests--same-widget-p ancestor current)))

(-> desktop-shell-tests--click (t) null)
(defun desktop-shell-tests--click (button)
  "Emit BUTTON's clicked signal through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer button) :string "clicked"))
  nil)

(-> desktop-shell-tests--list-box-count (t) integer)
(defun desktop-shell-tests--list-box-count (list-box)
  "Return how many rows LIST-BOX currently shows."
  (loop for index from 0
        while (gtk:list-box-get-row-at-index list-box index)
        count t))

(-> desktop-shell-tests--at-end-p (desktop-conversation-view) boolean)
(defun desktop-shell-tests--at-end-p (conversation)
  "Return whether CONVERSATION's history adjustment sits at its end."
  (let* ((scroll     (desktop-conversation-view-history-scroll conversation))
         (adjustment (gtk:scrolled-window-vadjustment scroll))
         (end        (max 0 (- (gtk:adjustment-upper adjustment)
                               (gtk:adjustment-page-size adjustment)))))
    (>= (gtk:adjustment-value adjustment) (- end 1.0d0))))

(-> desktop-shell-tests--wait-until (function function integer) null)
(defun desktop-shell-tests--wait-until (predicate continue attempts)
  "Call CONTINUE after PREDICATE holds or ATTEMPTS twenty-millisecond polls."
  (if (or (funcall predicate) (<= attempts 0))
      (funcall continue)
      (gtk:timeout-add
       20
       (lambda ()
         (desktop-shell-tests--wait-until predicate continue (1- attempts))
         nil)))
  nil)

(-> desktop-shell-tests--compose (desktop-subscription) (values desktop-avatar
                                                               desktop-conversation-view
                                                               desktop-operations-view
                                                               desktop-shell))
(defun desktop-shell-tests--compose (subscription)
  "Create the avatar, conversation, operations, and shell the task composes."
  (let* ((avatar       (desktop-avatar-create :reduced-motion-p t))
         (conversation (desktop-conversation-view-create subscription))
         (operations   (desktop-operations-view-create subscription))
         (shell        (desktop-shell-create
                        :avatar            avatar
                        :conversation-view conversation
                        :operations-view   operations)))
    (setf (desktop-conversation-view-worker-function conversation)
          (lambda (function) (funcall function)))
    (desktop-conversation-view-set-operations-view conversation operations)
    (values avatar conversation operations shell)))

(-> desktop-shell-tests--with-shell (desktop-subscription function) null)
(defun desktop-shell-tests--with-shell (subscription function)
  "Run FUNCTION with a composed shell during one presented-smoke activation."
  (let ((failure nil)
        (avatar  nil))
    (setf *desktop-shell-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (multiple-value-bind (created conversation operations shell)
                      (desktop-shell-tests--compose subscription)
                    (declare (ignore conversation operations))
                    (setf avatar created)
                    (funcall function shell))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when avatar
      (desktop-avatar-destroy avatar))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-shell-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-shell-tests--with-narrow-shell
    (desktop-subscription function &key (:deferred-p boolean)) null)
(defun desktop-shell-tests--with-narrow-shell (subscription function &key deferred-p)
  "Run FUNCTION on one 640 by 600 application-local window after allocation.

FUNCTION receives a close function. Unless DEFERRED-P, the helper closes the
windows immediately; a deferred test closes them from its own later callback."
  (let ((failure nil)
        (avatar  nil))
    (setf *desktop-shell-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (smoke-window)
              (handler-case
                  (multiple-value-bind (created conversation operations shell)
                      (desktop-shell-tests--compose subscription)
                    (setf avatar created)
                    (let ((window (gtk:make-application-window
                                   :application gio:*application*)))
                      (setf (gtk:window-title window) "Caprilith shell test"
                            (gtk:window-default-size window) '(640 600)
                            (gtk:window-child window)
                            (desktop-shell-widget shell))
                      (gtk:window-present window)
                      (gtk:timeout-add
                       200
                       (lambda ()
                         (let ((close (lambda ()
                                        (gtk:window-close window)
                                        (gtk:window-close smoke-window))))
                           (handler-case
                               (progn
                                 (funcall function window shell conversation
                                          operations avatar close)
                                 (unless deferred-p
                                   (funcall close)))
                             (error (condition)
                               (setf failure condition)
                               (funcall close))))
                         nil))))
                (error (condition)
                  (setf failure condition)
                  (gtk:window-close smoke-window))))))
      (desktop-application-run :smoke-test-p t))
    (when avatar
      (desktop-avatar-destroy avatar))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-shell-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> test-desktop-widget-lookup () null)
(defun test-desktop-widget-lookup ()
  "Typed wrappers and depth-first named lookup reach the intended GTK widgets."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (declare (ignore shell))
       (let* ((root  (gtk:make-box :orientation gtk:+orientation-vertical+
                                   :spacing     0))
              (outer (gtk:make-box :orientation gtk:+orientation-vertical+
                                   :spacing     0))
              (inner (gtk:make-box :orientation gtk:+orientation-vertical+
                                   :spacing     0))
              (label (gtk:make-label :str "target")))
         (setf (gtk:widget-name root) "desktop-widget-lookup-root"
               (gtk:widget-name outer) "desktop-widget-lookup-first"
               (gtk:widget-name inner) "desktop-widget-lookup-first")
         (gtk:box-append root outer)
         (gtk:box-append outer inner)
         (gtk:box-append inner label)
         (desktop-shell-tests--check
          (desktop-shell-tests--same-widget-p
           root (desktop-widget-find-by-name root "desktop-widget-lookup-root"))
          "the search includes the root widget")
         (desktop-shell-tests--check
          (desktop-shell-tests--same-widget-p
           outer (desktop-widget-find-by-name root "desktop-widget-lookup-first"))
          "the search returns the first match in depth-first order")
         (desktop-shell-tests--check
          (null (desktop-widget-find-by-name root "desktop-widget-lookup-missing"))
          "the search returns NIL when no widget matches")
         (desktop-shell-tests--check
          (null (desktop-widget-find-by-name nil "desktop-widget-lookup-root"))
          "the search returns NIL for an absent subtree")
         (desktop-shell-tests--check
          (desktop-shell-tests--same-widget-p
           label (desktop-widget-as label "Label"))
          "a typed wrapper preserves the same GTK object")
         (gtk:box-append (desktop-widget-as root "Box")
                         (gtk:make-label :str "extra"))
         (desktop-shell-tests--check
          (null (desktop-widget-as nil "Box"))
          "an absent widget has no typed wrapper")))))
  nil)

(-> test-desktop-shell-chat-first () null)
(defun test-desktop-shell-chat-first ()
  "The real shell opens on chat and one control switches to activity and back."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let ((page-button (desktop-shell-page-switch-button shell)))
         (desktop-shell-tests--check
          (eq :chat (desktop-shell-page shell))
          "the shell starts on the chat page")
         (desktop-shell-tests--check
          (gtk:widget-visible-p (desktop-shell-chat-page shell))
          "the chat page is visible")
         (desktop-shell-tests--check
          (not (gtk:widget-is-visible-p
                (desktop-operations-view-widget
                 (desktop-shell-operations-view shell))))
          "the operations page is not visible")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-shell-widget shell)
           (desktop-avatar-widget (desktop-shell-avatar shell)))
          "the companion is part of the shell")
         (desktop-shell-tests--check
          (= +desktop-avatar-size+
             (first (multiple-value-list
                            (gtk:widget-size-request
                             (desktop-avatar-widget
                              (desktop-shell-avatar shell))))))
          "the companion keeps its 280 pixel stage")
         (let ((layers (desktop-capri-state-layers
                        (desktop-avatar-state (desktop-shell-avatar shell))
                        0)))
           (desktop-shell-tests--check
            (plusp (length layers))
            "the shell companion is backed by real Capri sprite layers")
           (desktop-shell-tests--check
            (every (lambda (layer)
                     (let ((clip (desktop-capri-layer-clip layer)))
                       (and clip (desktop-capri-clip-surface clip))))
                   layers)
            "every shell companion layer carries a loaded Cairo surface"))
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-shell-widget shell)
           (desktop-conversation-view-composer
            (desktop-shell-conversation-view shell)))
          "the composer is part of the chat page")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-shell-widget shell)
           (desktop-conversation-view-new-chat-button
            (desktop-shell-conversation-view shell)))
          "New chat is part of the chat navigation")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-shell-widget shell)
           (desktop-conversation-view-capture-button
            (desktop-shell-conversation-view shell)))
          "Capture screen is part of the chat page")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-shell-widget shell)
           page-button)
          "one Activity control is part of the shell")
         (desktop-shell-tests--click page-button)
         (desktop-shell-tests--check
          (eq :activity (desktop-shell-page shell))
          "the Activity control shows the activity page")
         (desktop-shell-tests--check
          (not (gtk:widget-visible-p (desktop-shell-chat-page shell)))
          "the chat page hides while activity is shown")
         (desktop-shell-tests--check
          (gtk:widget-is-visible-p
           (desktop-operations-view-widget
            (desktop-shell-operations-view shell)))
          "the operations surface is visible on activity")
         (desktop-shell-tests--click page-button)
         (desktop-shell-tests--check
          (eq :chat (desktop-shell-page shell))
          "the same control returns to chat")
         (desktop-shell-tests--check
          (not (gtk:widget-is-visible-p
                (desktop-operations-view-widget
                 (desktop-shell-operations-view shell))))
          "the operations surface hides again"))))
   nil))

(-> test-desktop-shell-narrow-window () null)
(defun test-desktop-shell-narrow-window ()
  "At 640 by 600 chat stays usable with hidden channels and a real composer."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore close))
       (desktop-shell-tests--check
        (equal '(640 600)
               (multiple-value-list (gtk:window-default-size window)))
        "the narrow window keeps its requested size")
       (desktop-shell-tests--check
        (eq :chat (desktop-shell-page shell))
        "the narrow window opens on chat")
       (desktop-shell-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel conversation)))
        "the channel panel starts hidden")
       (desktop-shell-tests--check
        (not (gtk:widget-is-visible-p (desktop-operations-view-widget operations)))
        "operations stay off the chat page")
       (desktop-shell-tests--check
        (gtk:widget-vexpand-p
         (desktop-conversation-view-history-scroll conversation))
        "history can expand into the available height")
       (desktop-shell-tests--check
        (>= (gtk:widget-height
             (desktop-conversation-view-composer-scroll conversation))
            64)
        "the composer keeps a usable height")
       (desktop-shell-tests--check
        (>= (gtk:widget-width
             (desktop-conversation-view-composer-scroll conversation))
            200)
        "the composer keeps a usable width")
       (desktop-shell-tests--check
        (= +desktop-avatar-size+
           (gtk:widget-width (desktop-avatar-widget avatar)))
        "the companion is not squeezed at the narrow size")
       (desktop-shell-tests--click
        (desktop-conversation-view-channels-toggle conversation))
       (desktop-shell-tests--check
        (gtk:widget-visible-p
         (desktop-conversation-view-channel-panel conversation))
        "the compact Channels control reveals the channel panel")
       (desktop-shell-tests--click
        (desktop-conversation-view-channels-toggle conversation))
       (desktop-shell-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel conversation)))
        "the compact Channels control hides it again"))))
  nil)

(-> test-desktop-shell-narrow-disconnected () null)
(defun test-desktop-shell-narrow-disconnected ()
  "A disconnected status cannot force the 640 pixel window wider."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot '(:connection-state :disconnected))))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore shell operations avatar close))
       (let ((status (desktop-conversation-view-status-label conversation)))
         (desktop-shell-tests--check
          (<= (gtk:widget-width window) 640)
          "the disconnected window keeps its 640 pixel allocation")
         (desktop-shell-tests--check
          (equal "The world is unavailable. Your draft is kept locally."
                 (gtk:label-label status))
          "the disconnected status keeps its full text")
         (desktop-shell-tests--check
          (equal (gtk:label-label status) (gtk:widget-tooltip-text status))
          "the full disconnected status remains available as a tooltip")
         (desktop-shell-tests--check
          (= gtk:+inscription-overflow-ellipsize-end+
             (gtk:label-ellipsize status))
          "the navigation status ellipsizes at its end")
         (desktop-shell-tests--check
          (<= (gtk:widget-width status) 300)
          "the status label is bounded in the navigation row")))))
  nil)

(-> test-desktop-shell-approval-scrolls-into-view () null)
(defun test-desktop-shell-approval-scrolls-into-view ()
  "An approval-only update forces the history to its end exactly once."
  (let* ((messages
           (loop for index from 1 to 12
                 collect (list :role :user
                               :text (format nil "History row ~D with enough text to overflow."
                                             index))))
         (approval (list :id "approval-scroll" :kind :command
                         :title "Scroll check" :entry "make check"
                         :options (list (list :value "allow" :description "Allow")
                                        (list :value "deny" :description "Deny"))))
         (subscription
           (desktop-shell-tests--subscription
            :snapshot (list :connection-state :ready :messages messages))))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore window shell avatar))
       (let* ((projection
                (desktop-conversation-view-projection conversation))
              (adjustment
                (gtk:scrolled-window-vadjustment
                 (desktop-conversation-view-history-scroll conversation))))
         (setf (gtk:adjustment-value adjustment) 0.0d0)
         (desktop-shell-tests--check
          (not (desktop-shell-tests--at-end-p conversation))
          "the populated history starts above its end")
         (desktop-projection-reset
          projection
          (list :sequence 2 :connection-state :ready
                :messages messages :pending-approval approval))
         (desktop-conversation-view--render conversation)
         (desktop-shell-tests--wait-until
          (lambda () (desktop-shell-tests--at-end-p conversation))
          (lambda ()
            (desktop-shell-tests--check
             (desktop-shell-tests--at-end-p conversation)
             "a new approval scrolls the history to its end")
            (desktop-shell-tests--check
             (gtk:widget-is-visible-p
              (desktop-operations-view-approval-widget operations))
             "the new approval is visible after its first render")
            (desktop-shell-tests--check
             (eql 2 (desktop-shell-tests--list-box-count
                     (desktop-operations-view-approval-options operations)))
             "the scrolled approval keeps its offered controls")
            (setf (gtk:adjustment-value adjustment) 0.0d0)
            (desktop-projection-reset
             projection
             (list :sequence 3 :connection-state :ready
                   :messages messages :pending-approval approval
                   :streaming-text "new deltas"))
            (desktop-conversation-view--render conversation)
            (gtk:timeout-add
             100
             (lambda ()
               (desktop-shell-tests--check
                (<= (gtk:adjustment-value adjustment) 1.0d0)
                "streaming text does not yank a reader back to the end")
               (funcall close)
               nil))
            nil)
          25)))
     :deferred-p t))
  nil)

(-> test-desktop-shell-approval-in-chat () null)
(defun test-desktop-shell-approval-in-chat ()
  "A pending approval stays in chat while jobs and settings live on activity."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot
           (list :pending-approval
                 (list :id "approval-1" :kind :command :title "Run command"
                       :entry   "make test"
                       :options (list (list :value "allow" :description "Allow")
                                      (list :value "deny" :description "Deny")))
                 :jobs (list :items (list (list :id "job-1" :state :running)))
                 :settings
                 (list :items
                       (list (list :name :permission-mode :type "choice"
                                   :options '(:ask :auto) :value :ask
                                   :adjustable-p t)))))))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((conversation (desktop-shell-conversation-view shell))
              (operations   (desktop-shell-operations-view shell))
              (approval     (desktop-operations-view-approval-widget operations))
              (jobs         (desktop-operations-view-jobs-list operations))
              (models       (desktop-operations-view-model-list operations)))
         (desktop-shell-tests--check
          (eql 2 (desktop-shell-tests--list-box-count
                  (desktop-operations-view-approval-options operations)))
          "the pending approval renders its offered controls")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-conversation-view-widget conversation) approval)
          "the approval container is attached to the chat flow")
         (desktop-shell-tests--check
          (not (desktop-shell-tests--ancestor-p
                (desktop-operations-view-widget operations) approval))
          "the approval container is not part of the activity page")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-operations-view-widget operations) jobs)
          "jobs stay on the activity page")
         (desktop-shell-tests--check
          (not (desktop-shell-tests--ancestor-p
                (desktop-conversation-view-widget conversation) jobs))
          "jobs never appear in the chat flow")
         (desktop-shell-tests--check
          (desktop-shell-tests--ancestor-p
           (desktop-operations-view-widget operations) models)
          "settings stay on the activity page")
         (desktop-shell-tests--check
          (not (desktop-shell-tests--ancestor-p
                (desktop-conversation-view-widget conversation) models))
          "settings never appear in the chat flow")))))
  nil)
