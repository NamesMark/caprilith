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
          "the companion keeps its 420 pixel stage")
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
  "At the restored 760 by 860 size chat stays usable with hidden channels and a real composer."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore close))
       (desktop-shell-tests--check
        (= 760 (gtk:widget-width window))
        "the live shell restores its 760 pixel compact allocation")
       (desktop-shell-tests--check
        (not (equal '(640 600)
                    (multiple-value-list (gtk:window-default-size window))))
        "the live shell replaces the requested 640 by 600 test size")
       (desktop-shell-tests--check
        (equal '(760 860)
               (multiple-value-list (gtk:window-default-size window)))
        "the mapped shell restores its compact window default size")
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
  "A disconnected status cannot force the restored 760 pixel window wider."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot '(:connection-state :disconnected))))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore shell operations avatar close))
       (let ((status (desktop-conversation-view-status-label conversation)))
         (desktop-shell-tests--check
          (= 760 (gtk:widget-width window))
          "the disconnected window keeps the restored 760 pixel allocation")
         (desktop-shell-tests--check
          (equal "Offline, draft kept"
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
                 collect (list :sequence index :kind :message
                               :id (format nil "record:~D" index) :role :user
                               :text (format nil "History row ~D with enough text to overflow."
                                             index))))
         (approval (list :id "approval-scroll" :kind :command
                         :title "Scroll check" :entry "make check"
                         :options (list (list :value "allow" :description "Allow")
                                        (list :value "deny" :description "Deny"))))
         (subscription
           (desktop-shell-tests--subscription
            :snapshot (list :connection-state :ready :entries messages))))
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
                :entries messages :pending-approval approval))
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
                   :entries messages :pending-approval approval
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

(-> test-desktop-shell-completed-plan-opens-activity () null)
(defun test-desktop-shell-completed-plan-opens-activity ()
  "A completed plan card opens the existing Activity page."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                  :role :user :text "go"))))))
    (setf (desktop-subscription-plan subscription)
          '(:objective "Ship" :steps ((:id "a" :text "one" :status :done))))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let ((button (desktop-widget-find-by-name
                      (desktop-conversation-view-widget
                       (desktop-shell-conversation-view shell))
                      "desktop-activity-open")))
         (desktop-shell-tests--check
          (and button (eq :chat (desktop-shell-page shell)))
          "the completed plan offers Activity while chat is showing")
         (when button
           (desktop-shell-tests--click button))
         (desktop-shell-tests--check
          (eq :activity (desktop-shell-page shell))
          "the plan action shows the existing Activity page")
         (let* ((section (desktop-widget-find-by-name
                          (desktop-operations-view-widget
                           (desktop-shell-operations-view shell))
                          "desktop-plan-section"))
                (text    (and section
                              (gtk:label-text (desktop-widget-as section "Label")))))
           (desktop-shell-tests--check
            (and section
                 (gtk:widget-visible-p section)
                 (search "Ship" text)
                 (search "1. [done] one" text))
            "Activity shows the completed plan's objective and ordered steps"))))))
  nil)

(-> desktop-shell-tests--pointer-key (t) integer)
(defun desktop-shell-tests--pointer-key (widget)
  "Return WIDGET's pointer address as the shell registry key."
  (cffi:pointer-address (gobject:object-pointer widget)))

(-> desktop-shell-tests--count-by-name (t string) integer)
(defun desktop-shell-tests--count-by-name (widget name)
  "Return how many widgets named NAME WIDGET's subtree contains."
  (if (null widget)
      0
      (+ (if (string= name (gtk:widget-name widget)) 1 0)
         (loop for child = (gtk:widget-first-child widget)
                 then (gtk:widget-next-sibling child)
               while child
               sum (desktop-shell-tests--count-by-name child name)))))

(-> desktop-shell-tests--emit-signal (t string) null)
(defun desktop-shell-tests--emit-signal (object name)
  "Emit OBJECT's argument-free signal NAME through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer object) :string name))
  nil)

(-> desktop-shell-tests--has-css-class (t string) boolean)
(defun desktop-shell-tests--has-css-class (widget class)
  "Return whether WIDGET carries the CSS CLASS."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_widget_has_css_class")
   ()
   :pointer (gobject:object-pointer widget)
   :string  class
   :boolean))

(-> desktop-shell-tests--button-label (t) (option string))
(defun desktop-shell-tests--button-label (button)
  "Return BUTTON's visible label text."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_button_get_label")
   ()
   :pointer (gobject:object-pointer button)
   :string))

(-> desktop-shell-tests--label-text (t) (option string))
(defun desktop-shell-tests--label-text (label)
  "Return LABEL's text."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_label_get_label")
   ()
   :pointer (gobject:object-pointer label)
   :string))

(-> desktop-shell-tests--propagation-phase (t) integer)
(defun desktop-shell-tests--propagation-phase (controller)
  "Return CONTROLLER's GTK propagation phase."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_event_controller_get_propagation_phase")
   ()
   :pointer (gobject:object-pointer controller)
   :int))

(-> desktop-shell-tests--controllers (t) list)
(defun desktop-shell-tests--controllers (widget)
  "Return the event controllers WIDGET observes."
  (let ((model (gtk:widget-observe-controllers widget)))
    (loop for index below (gio:list-model-n-items model)
          for controller = (gio:list-model-get-item model index)
          when controller
            collect controller)))

(-> desktop-shell-tests--emit-key
    (t &key (:key-value integer) (:key-code integer) (:state integer)) boolean)
(defun desktop-shell-tests--emit-key (controller &key key-value key-code state)
  "Emit a real GTK key-pressed signal and return whether the handler took it."
  (let ((answer (cffi:foreign-alloc :int :count 1)))
    (unwind-protect
         (progn
           (setf (cffi:mem-ref answer :int) 0)
           (cffi:foreign-funcall-pointer-varargs
            (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
            ()
            (:pointer (gobject:object-pointer controller)
             :string  "key-pressed")
            :uint    key-value
            :uint    key-code
            :int     state
            :pointer answer)
           (plusp (cffi:mem-ref answer :int)))
      (cffi:foreign-free answer))))

(-> test-desktop-shell-integrated-controls () null)
(defun test-desktop-shell-integrated-controls ()
  "The shell installs one organized control set even after repeated installation."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let ((widget (desktop-shell-widget shell)))
         (desktop-shell--install-capabilities shell)
         (desktop-shell--install-capabilities shell)
         (dolist (name '("desktop-capabilities-button" "desktop-latest-button"
                         "desktop-focus-chat" "desktop-composer-help"))
           (desktop-shell-tests--check
            (eql 1 (desktop-shell-tests--count-by-name widget name))
            (format nil "the shell keeps one ~A control after repeated installation"
                    name)))
         (desktop-shell-tests--check
          (eq shell
              (gethash (desktop-shell-tests--pointer-key widget)
                       *desktop-shell-registry*))
          "the shell registers its widget pointer")))))
  nil)

(-> test-desktop-shell-compact-window () null)
(defun test-desktop-shell-compact-window ()
  "Chat folding shrinks the live window to an allocated 440 by 500 and back."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-narrow-shell
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore operations avatar))
       (desktop-shell-tests--check
        (equal '(760 860)
               (multiple-value-list (gtk:window-default-size window)))
        "the mapped shell starts at its expanded default size")
       (desktop-shell-tests--check
        (and (= 760 (gtk:widget-width window))
             (= 860 (gtk:widget-height window)))
        "the mapped shell allocates the expanded 760 by 860 reading size")
       (let ((toggle  (desktop-widget-find-by-name
                       (desktop-shell-widget shell) "desktop-chat-toggle"))
             (compact (desktop-widget-find-by-name
                       (desktop-shell-widget shell) "desktop-compact-window")))
         (desktop-shell-tests--check toggle
                                      "the shell installs its chat toggle")
         (desktop-shell-tests--check compact
                                      "the shell installs its compact control")
         (labels ((after-layout (continuation)
                    (gtk:timeout-add
                     200
                     (lambda ()
                       (funcall continuation)
                       nil)))

                  (check-expanded (description)
                    (desktop-shell-tests--check
                     (and (= 760 (gtk:widget-width window))
                          (= 860 (gtk:widget-height window)))
                     description))

                  (check-companion (description)
                    ;; GTK clamps the requested 440 by 500 to the companion's
                    ;; minimum allocation.
                    (desktop-shell-tests--check
                     (and (<= 440 (gtk:widget-width window))
                          (<= 500 (gtk:widget-height window))
                          (< (gtk:widget-width window) 760)
                          (< (gtk:widget-height window) 860))
                     description))

                  (compact-expanded-then ()
                    (if compact
                        (progn
                          (desktop-shell-tests--click compact)
                          (desktop-shell-tests--check
                           (equal '(760 860)
                                  (multiple-value-list
                                   (gtk:window-default-size window)))
                           "the compact control restores the expanded reading size")
                          (after-layout
                           (lambda ()
                             (check-expanded
                              "the compact control allocates the expanded reading size")
                             (funcall close))))
                        (funcall close)))

                  (unfold-then ()
                    (desktop-shell-tests--click toggle)
                    (desktop-shell-tests--check
                     (equal '(760 860)
                            (multiple-value-list (gtk:window-default-size window)))
                     "showing chat restores the 760 by 860 reading size")
                    (after-layout
                     (lambda ()
                       (check-expanded
                        "showing chat allocates the 760 by 860 reading size")
                       (compact-expanded-then))))

                  (compact-folded-then ()
                    (if compact
                        (progn
                          (desktop-shell-tests--click compact)
                          (desktop-shell-tests--check
                           (equal '(440 500)
                                  (multiple-value-list
                                   (gtk:window-default-size window)))
                           "the compact control keeps the companion size while chat is folded")
                          (after-layout
                           (lambda ()
                             (check-companion
                              "the compact control allocates the companion size while chat is folded")
                             (unfold-then))))
                        (unfold-then))))
           (if toggle
               (progn
                 (desktop-shell-tests--click toggle)
                 (desktop-shell-tests--check
                  (not (gtk:widget-visible-p
                        (desktop-conversation-view-widget conversation)))
                  "the chat toggle folds the conversation away")
                 (desktop-shell-tests--check
                  (equal '(440 500)
                         (multiple-value-list (gtk:window-default-size window)))
                  "folding chat requests the 440 by 500 companion size")
                 (after-layout
                  (lambda ()
                    (check-companion
                     "folding chat allocates the companion size")
                    (compact-folded-then))))
               (funcall close)))))
     :deferred-p t))
  nil)

(-> test-desktop-shell-reading-width () null)
(defun test-desktop-shell-reading-width ()
  "The shell centers its pages in a reading column at least a 12 pixel gutter wide."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((widget (desktop-shell-widget shell))
              (header (desktop-widget-find-by-name
                       widget "desktop-shell-header"))
              (pages  (desktop-widget-find-by-name
                       widget "desktop-shell-pages")))
         (desktop-shell-tests--check
          (eql 170 (desktop-shell--apply-reading-width widget 1300))
          "a wide shell reports a 170 pixel reading gutter")
         (desktop-shell-tests--check
          (and (= 170 (gtk:widget-margin-start header))
               (= 170 (gtk:widget-margin-end header))
               (= 170 (gtk:widget-margin-start pages))
               (= 170 (gtk:widget-margin-end pages)))
          "the header and pages share the wide reading gutter")
         (desktop-shell-tests--check
          (eql 20 (desktop-shell--apply-reading-width widget 1000))
          "a 1000 pixel shell reports a 20 pixel gutter")
         (desktop-shell-tests--check
          (eql 12 (desktop-shell--apply-reading-width widget 700))
          "a narrow shell keeps the minimum 12 pixel gutter")
         (desktop-shell-tests--check
          (and (= 12 (gtk:widget-margin-start header))
               (= 12 (gtk:widget-margin-start pages)))
          "the minimum gutter applies to both shell rows")))))
  nil)

(-> test-desktop-shell-focus-sync () null)
(defun test-desktop-shell-focus-sync ()
  "Focus chat hides the companion and synchronizes the reading-surface CSS class."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((widget      (desktop-shell-widget shell))
              (view-widget (desktop-conversation-view-widget
                            (desktop-shell-conversation-view shell)))
              (stage       (desktop-widget-find-by-name
                            widget "desktop-companion-stage"))
              (focus       (desktop-widget-find-by-name
                            widget "desktop-focus-chat")))
         (desktop-shell-tests--check stage
                                      "the shell installs its companion stage")
         (desktop-shell-tests--check focus
                                      "the shell installs its Focus chat control")
         (desktop-shell-tests--check
          (not (desktop-shell-tests--has-css-class view-widget "chat-focused"))
          "a visible companion leaves the reading surface unfocused")
         (when focus
           (desktop-shell-tests--click focus)
           (desktop-shell-tests--check
            (not (gtk:widget-visible-p stage))
            "Focus chat hides the companion stage")
           (desktop-shell-tests--check
            (desktop-shell-tests--has-css-class view-widget "chat-focused")
            "Focus chat marks the reading surface as focused")
           (desktop-shell-tests--check
            (equal "Show avatar" (desktop-shell-tests--button-label focus))
            "the focus control offers to show the avatar again")
           (desktop-shell-tests--click focus)
           (desktop-shell-tests--check
            (gtk:widget-visible-p stage)
            "the focus control restores the companion stage")
           (desktop-shell-tests--check
            (not (desktop-shell-tests--has-css-class view-widget "chat-focused"))
            "restoring the avatar clears the focused CSS class"))))))
  nil)

(-> test-desktop-shell-composer-help () null)
(defun test-desktop-shell-composer-help ()
  "The capture-phase Ctrl+L shortcut focuses once and leaves other keys alone."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((widget      (desktop-shell-widget shell))
              (view-widget (desktop-conversation-view-widget
                            (desktop-shell-conversation-view shell)))
              (controllers (desktop-shell-tests--controllers view-widget))
              (controller  (first controllers))
              (help        (desktop-widget-find-by-name
                            widget "desktop-composer-help"))
              (focused     nil))
         (desktop-shell-tests--check
          (eql 1 (length controllers))
          "the shell adds exactly one composer shortcut controller")
         (desktop-shell-tests--check
          (and controller
               (eql gtk:+propagation-phase-capture+
                    (desktop-shell-tests--propagation-phase controller)))
          "the composer shortcut controller runs in the capture phase")
         (desktop-shell-tests--check help
                                      "the shell installs its composer help")
         (desktop-shell-tests--check
          (equal "Enter sends · Shift+Enter newline · Ctrl+L message"
                 (desktop-shell-tests--label-text help))
          "the composer help names the discoverable keys")
         (when controller
           (test-call-with-function-replacements
            (list
             (list 'desktop-conversation-view-focus-composer
                   (lambda (view)
                     (declare (ignore view))
                     (setf focused t))))
            (lambda ()
              (desktop-shell-tests--check
               (desktop-shell-tests--emit-key
                controller :key-value #x6c :key-code 0
                           :state gdk:+modifier-type-control-mask+)
               "Ctrl+L is consumed by the shell shortcut")
              (desktop-shell-tests--check focused
                                           "Ctrl+L focuses the composer")
              (setf focused nil)
              (desktop-shell-tests--check
               (not (desktop-shell-tests--emit-key
                     controller :key-value #x61 :key-code 0 :state 0))
               "an unrelated key passes through the shortcut controller")
              (desktop-shell-tests--check
               (not focused)
               "an unrelated key does not focus the composer")
              (desktop-shell-tests--check
               (not (desktop-shell-tests--emit-key
                     controller :key-value #x6c :key-code 0
                                :state (logior
                                        gdk:+modifier-type-control-mask+
                                        gdk:+modifier-type-alt-mask+)))
               "Ctrl+Alt+L is not consumed"))))
         (desktop-shell--install-composer-help shell)
         (desktop-shell-tests--check
          (eql 1 (desktop-shell-tests--count-by-name widget "desktop-composer-help"))
          "repeated installation keeps one composer help")
         (desktop-shell-tests--check
          (eql 1 (length (desktop-shell-tests--controllers view-widget)))
          "repeated installation keeps one shortcut controller")))))
  nil)

(-> test-desktop-shell-registry-teardown () null)
(defun test-desktop-shell-registry-teardown ()
  "Every registered shell drops its pointer entry on unrealize."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let ((widget (desktop-shell-widget shell)))
         (desktop-shell-tests--check
          (eq shell
              (gethash (desktop-shell-tests--pointer-key widget)
                       *desktop-shell-registry*))
          "a full shell registers its pointer entry")
         (desktop-shell-tests--emit-signal widget "unrealize")
         (desktop-shell-tests--check
          (null (gethash (desktop-shell-tests--pointer-key widget)
                         *desktop-shell-registry*))
          "unrealize removes a full shell entry"))
       (let* ((bare        (desktop-shell-create))
              (bare-widget (desktop-shell-widget bare)))
         (desktop-shell-tests--check
          (eq bare
              (gethash (desktop-shell-tests--pointer-key bare-widget)
                       *desktop-shell-registry*))
          "a shell without a view still registers its pointer entry")
         (desktop-shell-tests--emit-signal bare-widget "unrealize")
         (desktop-shell-tests--check
          (null (gethash (desktop-shell-tests--pointer-key bare-widget)
                         *desktop-shell-registry*))
          "unrealize removes a shell without a view or capabilities button"))
       (let* ((synthetic-widget (gtk:make-box
                                 :orientation gtk:+orientation-vertical+
                                 :spacing     0))
              (header           (gtk:make-box
                                 :orientation gtk:+orientation-horizontal+
                                 :spacing     8))
              (view             (desktop-conversation-view-create subscription))
              (existing         (gtk:make-button :label "Capabilities")))
         (setf (gtk:widget-name synthetic-widget) "desktop-shell"
               (gtk:widget-name header) "desktop-shell-header"
               (gtk:widget-name existing) "desktop-capabilities-button")
         (gtk:box-append header existing)
         (gtk:box-append synthetic-widget header)
         (gtk:box-append synthetic-widget
                         (desktop-conversation-view-widget view))
         (let ((synthetic (%make-desktop-shell
                           :widget            synthetic-widget
                           :conversation-view view)))
           (desktop-shell--install-capabilities synthetic)
           (desktop-shell-tests--check
            (eq synthetic
                (gethash (desktop-shell-tests--pointer-key synthetic-widget)
                         *desktop-shell-registry*))
            "a pre-existing capabilities button still registers the shell")
           (desktop-shell-tests--emit-signal synthetic-widget "unrealize")
           (desktop-shell-tests--check
            (null (gethash (desktop-shell-tests--pointer-key synthetic-widget)
                           *desktop-shell-registry*))
            "a pre-existing capabilities button does not strand the registry entry"))))))
  nil)
