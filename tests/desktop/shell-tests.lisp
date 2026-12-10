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
  (let* ((scroll     (desktop-chat-history-scroll (desktop-conversation-view-history conversation)))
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

(-> desktop-shell-tests--with-shell-window
    (desktop-subscription function &key (:size list) (:deferred-p boolean)) null)
(defun desktop-shell-tests--with-shell-window
    (subscription function &key (size '(760 860)) deferred-p)
  "Run FUNCTION on one application-local window of SIZE after allocation.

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
                            (gtk:window-default-size window) size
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
           (desktop-conversation-composer-composer-widget
            (desktop-conversation-view-composer
             (desktop-shell-conversation-view shell))))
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
           (desktop-conversation-composer-capture-button
            (desktop-conversation-view-composer
             (desktop-shell-conversation-view shell))))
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
  "At the application default 760 by 860 size chat stays usable with hidden channels and a real composer."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore close))
       (desktop-shell-tests--check
        (= 760 (gtk:widget-width window))
        "the application default window is 760 pixels wide")
       (desktop-shell-tests--check
        (equal '(760 860)
               (multiple-value-list (gtk:window-default-size window)))
        "the application default window is 760 by 860")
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
         (desktop-chat-history-scroll (desktop-conversation-view-history conversation)))
        "history can expand into the available height")
       (desktop-shell-tests--check
        (>= (gtk:widget-height
             (desktop-conversation-composer-scroll (desktop-conversation-view-composer conversation)))
            64)
        "the composer keeps a usable height")
       (desktop-shell-tests--check
        (>= (gtk:widget-width
             (desktop-conversation-composer-scroll (desktop-conversation-view-composer conversation)))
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
  "A disconnected status cannot force the application default 760 pixel window wider."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot '(:connection-state :disconnected))))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore shell operations avatar close))
       (let ((status (desktop-conversation-view-status-label conversation)))
         (desktop-shell-tests--check
          (= 760 (gtk:widget-width window))
          "the disconnected window keeps the application default 760 pixel allocation")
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
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore window shell avatar))
       (let* ((projection
                (desktop-conversation-view-projection conversation))
              (adjustment
                (gtk:scrolled-window-vadjustment
                 (desktop-chat-history-scroll (desktop-conversation-view-history conversation)))))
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

(-> test-desktop-shell-completed-plan-in-activity () null)
(defun test-desktop-shell-completed-plan-in-activity ()
  "A completed plan leaves the chat and stays inspectable on the existing Activity page."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                  :role :user :text "go"))))))
    (setf (desktop-subscription-plan subscription)
          '(:objective "Ship" :steps ((:id "a" :text "one" :status :done))))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let ((chat (desktop-conversation-view-widget
                    (desktop-shell-conversation-view shell))))
         (desktop-shell-tests--check
          (null (desktop-widget-find-by-name chat "desktop-activity-card"))
          "a completed plan leaves no card in the chat")
         (desktop-shell-show-page shell :activity)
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
  "The shell constructs one organized control set and exposes its direct slots."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((widget (desktop-shell-widget shell))
              (slots
                (list (cons "desktop-capabilities-button"
                            (desktop-shell-capabilities-button shell))
                      (cons "desktop-chat-toggle"
                            (desktop-shell-chat-toggle shell))
                      (cons "desktop-focus-chat"
                            (desktop-shell-focus-button shell))
                      (cons "desktop-compact-window"
                            (desktop-shell-compact-button shell)))))
         (dolist (name '("desktop-capabilities-button" "desktop-latest-button"
                         "desktop-focus-chat" "desktop-composer-help"
                         "desktop-chat-toggle" "desktop-compact-window"))
           (desktop-shell-tests--check
            (eql 1 (desktop-shell-tests--count-by-name widget name))
            (format nil "the shell constructs one ~A control" name)))
         (dolist (slot slots)
           (let ((named (desktop-widget-find-by-name widget (first slot))))
             (desktop-shell-tests--check
              (and (rest slot) named
                   (desktop-shell-tests--same-widget-p (rest slot) named))
              (format nil "the direct ~A slot owns the one constructed widget"
                      (first slot)))))
         (desktop-shell-tests--check
          (eq shell
              (gethash (desktop-shell-tests--pointer-key widget)
                       *desktop-shell-registry*))
          "the shell registers its widget pointer")))))
  nil)

(-> test-desktop-shell-compact-window () null)
(defun test-desktop-shell-compact-window ()
  "Only Compact changes the window size, expanded or folded."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore operations avatar))
       (let ((toggle  (desktop-widget-find-by-name
                       (desktop-shell-widget shell) "desktop-chat-toggle"))
             (compact (desktop-widget-find-by-name
                       (desktop-shell-widget shell) "desktop-compact-window"))
             (view    (desktop-conversation-view-widget conversation)))
         (desktop-shell-tests--check toggle
                                      "the shell installs its chat toggle")
         (desktop-shell-tests--check compact
                                      "the shell installs its compact control")
         (labels
             ((after-layout (continuation)
                (gtk:timeout-add
                 200
                 (lambda ()
                   (funcall continuation)
                   nil)))

              (default-size ()
                (multiple-value-list (gtk:window-default-size window)))

              (actual-size ()
                (list (gtk:widget-width window) (gtk:widget-height window)))

              (check-default (expected description)
                (desktop-shell-tests--check (equal expected (default-size))
                                            description)))
           (check-default '(760 860)
                          "the application default window is 760 by 860")
           (desktop-shell-tests--check
            (equal '(760 860) (actual-size))
            "the application default window allocates 760 by 860")
           (desktop-shell-tests--click toggle)
           (desktop-shell-tests--check
            (not (gtk:widget-visible-p view))
            "the chat toggle folds the conversation away")
           (check-default '(760 860)
                          "folding chat leaves the window default size alone")
           (desktop-shell-tests--check
            (equal '(760 860) (actual-size))
            "folding chat leaves the allocated window size alone")
           (desktop-shell-tests--click toggle)
           (check-default '(760 860)
                          "showing chat leaves the window default size alone")
           (if compact
               (progn
                 (desktop-shell-tests--click compact)
                 (check-default '(760 860)
                                "Compact keeps the expanded 760 by 860 size")
                 (desktop-shell-tests--click toggle)
                 (desktop-shell-tests--check
                  (and (not (gtk:widget-visible-p view))
                       (not (gtk:widget-visible-p
                             (desktop-shell-activity-page shell))))
                  "the folded window hides the conversation and Activity")
                 (desktop-shell-tests--click compact)
                 (check-default '(440 500)
                                "Compact folds the window to the companion 440 by 500")
                 (desktop-shell-tests--click toggle)
                 (desktop-shell-tests--click compact)
                 (check-default '(760 860)
                                "Compact restores the expanded 760 by 860 size")
                 (after-layout
                  (lambda ()
                    (desktop-shell-tests--check
                     (equal '(760 860) (actual-size))
                     "Compact allocates the expanded 760 by 860 window")
                    (funcall close))))
               (funcall close)))))
     :deferred-p t))
  nil)

(-> test-desktop-shell-reading-width () null)
(defun test-desktop-shell-reading-width ()
  "The layout owner applies the reading gutters reported by its width policy."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell
     subscription
     (lambda (shell)
       (let* ((root   (desktop-shell-widget shell))
              (layout (desktop-shell-layout shell))
              (header (desktop-widget-find-by-name
                       root "desktop-shell-header"))
              (pages  (desktop-widget-find-by-name
                       root "desktop-shell-pages"))
              (view   (desktop-conversation-view-widget
                       (desktop-shell-conversation-view shell))))
         (labels ((check-gutters (width description)
                    (destructuring-bind
                        (mode gutter activity orientation spacing chat-width)
                        (desktop-shell-layout-policy width nil)
                      (declare (ignore mode activity orientation spacing
                                       chat-width))
                      (desktop-shell-tests--check
                       (and (= gutter (gtk:widget-margin-start header))
                            (= gutter (gtk:widget-margin-end header))
                            (= gutter (gtk:widget-margin-start pages))
                            (= gutter (gtk:widget-margin-end pages)))
                       description))))
           (desktop-shell-layout-apply layout 1300)
           (check-gutters
            1300
            "the wide reading gutter applies to the header and pages")
           (desktop-shell-layout-apply layout 1179)
           (check-gutters
            1179
            "the stacked reading gutter applies to the header and pages")
           (desktop-shell-layout-apply layout 760)
           (check-gutters
            760
            "a narrow shell keeps the minimum 12 pixel reading gutter")
           (desktop-shell-tests--check
            (and (zerop (gtk:widget-margin-start view))
                 (zerop (gtk:widget-margin-end view)))
            "the layout owner leaves conversation margins to the pages"))))))
  nil)

(-> desktop-shell-tests--named-widgets (t string) list)
(defun desktop-shell-tests--named-widgets (widget name)
  "Return every widget named NAME in WIDGET's subtree in depth-first order."
  (let ((found nil))
    (labels ((walk (node)
               (when node
                 (when (string= name (gtk:widget-name node))
                   (push node found))
                 (loop for child = (gtk:widget-first-child node)
                         then (gtk:widget-next-sibling child)
                       while child
                       do (walk child)))))
      (walk widget))
    (nreverse found)))

(-> desktop-shell-tests--side-by-side-p (t t t) boolean)
(defun desktop-shell-tests--side-by-side-p (left right target)
  "Return whether LEFT and RIGHT are allocated in one horizontal row of TARGET."
  (let ((left-bounds  (desktop-shell-tests--bounds left target))
        (right-bounds (desktop-shell-tests--bounds right target)))
    (and left-bounds right-bounds
         (<= (third left-bounds) (first right-bounds))
         (< (second left-bounds) (fourth right-bounds))
         (< (second right-bounds) (fourth left-bounds)))))

(-> desktop-shell-tests--stacked-p (t t t) boolean)
(defun desktop-shell-tests--stacked-p (top bottom target)
  "Return whether TOP is allocated above BOTTOM in TARGET."
  (let ((top-bounds    (desktop-shell-tests--bounds top target))
        (bottom-bounds (desktop-shell-tests--bounds bottom target)))
    (and top-bounds bottom-bounds
         (<= (fourth top-bounds) (second bottom-bounds)))))

(-> test-desktop-shell-layout-policy () null)
(defun test-desktop-shell-layout-policy ()
  "The layout policy maps width and focus to mode, gutters, orientation, spacing, and chat width."
  (test-assert (equal '(:stacked 12 12 :vertical 0 736)
                      (desktop-shell-layout-policy 760 nil))
               "a narrow window stacks the companion above chat")
  (test-assert (equal '(:split 12 12 :horizontal 24 712)
                      (desktop-shell-layout-policy 1180 nil))
               "the split width places chat beside the companion")
  (test-assert (equal '(:split 12 360 :horizontal 24 1452)
                      (desktop-shell-layout-policy 1920 nil))
               "a 1,920 pixel window centers Activity in a 1,200 pixel column")
  (test-assert (equal '(:split 12 680 :horizontal 24 2092)
                      (desktop-shell-layout-policy 2560 nil))
               "a 2,560 pixel window keeps the 1,200 pixel Activity column")
  (test-assert (equal '(:split 12 12 :horizontal 0 1156)
                      (desktop-shell-layout-policy 1180 t))
               "focus removes the companion and spacing from the split layout")
  (test-assert (equal '(:split 12 360 :horizontal 0 1896)
                      (desktop-shell-layout-policy 1920 t))
               "focus keeps the split Activity gutter while chat fills the window")
  (test-assert (equal '(:stacked 12 12 :vertical 0 736)
                      (desktop-shell-layout-policy 760 t))
               "focus keeps the stacked layout below the split width")
  (destructuring-bind (mode gutter activity orientation spacing chat-width)
      (desktop-shell-layout-policy 1179 nil)
    (declare (ignore orientation spacing chat-width))
    (test-assert (and (eq :stacked mode) (eql 109 gutter) (eql 109 activity))
                 "just below the split width the stacked layout uses 109 pixel reading and activity gutters"))
  nil)

(-> test-desktop-shell-wide-layout () null)
(defun test-desktop-shell-wide-layout ()
  "Real wide allocations and synchronous owner checks cover the adaptive split."
  (let* ((entries
           (list (list :sequence 1 :kind :message :id "record:1"
                       :role :assistant
                       :text "One wide paragraph with words that may wrap.")))
         (subscription
           (desktop-shell-tests--subscription
            :snapshot (list :connection-state :ready :entries entries))))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore operations avatar))
       (let* ((root            (desktop-shell-widget shell))
              (header          (desktop-widget-find-by-name root "desktop-shell-header"))
              (pages           (desktop-widget-find-by-name root "desktop-shell-pages"))
              (stage           (desktop-widget-find-by-name root "desktop-companion-stage"))
              (activity-scroll (desktop-widget-find-by-name
                                root "desktop-activity-scroll"))
              (chat-page       (desktop-shell-chat-page shell))
              (view            (desktop-conversation-view-widget conversation)))
         (labels
             ((check-policy (width &optional (geometry-p t))
                (destructuring-bind
                    (mode gutter activity orientation spacing chat-width)
                    (desktop-shell-layout-policy width nil)
                  (when geometry-p
                    (desktop-shell-tests--check
                     (if (eq mode :split)
                         (desktop-shell-tests--side-by-side-p stage view root)
                         (desktop-shell-tests--stacked-p stage view root))
                     (format nil "the ~A layout at ~D pixels places companion and chat correctly"
                             mode width)))
                  (desktop-shell-tests--check
                   (and (= (ecase orientation
                             (:horizontal
                              gtk:+orientation-horizontal+)
                             (:vertical
                              gtk:+orientation-vertical+))
                           (gir:invoke (chat-page 'get-orientation)))
                        (= spacing (gir:invoke (chat-page 'get-spacing))))
                   (format nil "the ~D pixel layout applies its orientation and ~D pixel spacing"
                           width spacing))
                  (desktop-shell-tests--check
                   (and (= gutter (gtk:widget-margin-start header))
                        (= gutter (gtk:widget-margin-end header))
                        (= gutter (gtk:widget-margin-start pages))
                        (= gutter (gtk:widget-margin-end pages)))
                   (format nil "the ~D pixel layout uses a ~D pixel page gutter"
                           width gutter))
                  (desktop-shell-tests--check
                   (and (= activity
                           (+ (gtk:widget-margin-start pages)
                              (gtk:widget-margin-start activity-scroll)))
                        (= activity
                           (+ (gtk:widget-margin-end pages)
                              (gtk:widget-margin-end activity-scroll)))
                        (>= (gtk:widget-margin-start activity-scroll) 0))
                   (format nil "the ~D pixel layout totals a ~D pixel Activity gutter"
                           width activity))
                  (desktop-shell-tests--check
                   (and (zerop (gtk:widget-margin-start view))
                        (zerop (gtk:widget-margin-end view)))
                   (format nil "the ~D pixel layout leaves conversation margins to the pages"
                           width))
                  (when geometry-p
                    (let* ((view-bounds  (desktop-shell-tests--bounds view root))
                           (view-width   (and view-bounds
                                              (- (third view-bounds)
                                                 (first view-bounds))))
                           (stage-bounds (desktop-shell-tests--bounds stage root)))
                     (desktop-shell-tests--check
                      (and view-bounds stage-bounds
                           (<= 0 (first view-bounds))
                           (<= (third view-bounds) (gtk:widget-width root))
                           (<= (third stage-bounds) (gtk:widget-width root)))
                      (format nil "the ~D pixel layout does not overflow horizontally"
                              width))
                     (desktop-shell-tests--check
                      (and view-width (<= view-width chat-width))
                      (format nil "chat stays within its ~D pixel allocation at ~D pixels"
                              chat-width width))
                     (when (= width 1180)
                       (desktop-shell-tests--check
                        (and (= 24 spacing)
                             (= 24 (- (first view-bounds)
                                      (third stage-bounds)))
                             (= +desktop-avatar-size+
                                (gtk:widget-width stage)))
                        "the 1,180 pixel window keeps a 420 pixel companion and 24 pixel spacing")
                       (desktop-shell-tests--check
                        (and view-width (= 712 view-width))
                        (format nil "the 1,180 pixel window allocates exactly 712 pixels to chat (actual ~A)"
                                view-width)))))))

              (wait-for-width (width attempts continuation)
                (let* ((layout  (desktop-shell-layout shell))
                       (ready-p (and (= width (gtk:widget-width window))
                                     (= width
                                        (desktop-shell-layout-width layout)))))
                  (cond
                    (ready-p
                     (check-policy width)
                     (funcall continuation))
                    ((<= attempts 0)
                     (desktop-shell-tests--check
                      ready-p
                      (format nil "the ~D pixel resize reaches the window and layout; window/layout ~D/~D"
                              width
                              (gtk:widget-width window)
                              (desktop-shell-layout-width layout)))
                     (check-policy width)
                     (funcall continuation))
                    (t
                     (gtk:timeout-add
                      20
                      (lambda ()
                        (wait-for-width width (1- attempts) continuation)
                        nil))))))

              (check-owner-layout (width)
                (desktop-shell-layout-apply (desktop-shell-layout shell) width)
                (check-policy width nil)))
           (desktop-shell-tests--check
            (equal '(1180 860)
                   (multiple-value-list (gtk:window-default-size window)))
            "the wide window starts at 1,180 by 860")
           (wait-for-width
            1180
            25
            (lambda ()
              (desktop-shell-tests--check
               (and (= 12 (gtk:widget-margin-start header))
                    (= 12 (gtk:widget-margin-end header))
                    (= 12 (gtk:widget-margin-start pages))
                    (= 12 (gtk:widget-margin-end pages)))
               "the 1,180 pixel window uses 12 pixel header and page margins")
              (let ((paragraphs (desktop-shell-tests--named-widgets
                                 view "desktop-chat-paragraph")))
                (desktop-shell-tests--check
                 (and paragraphs
                      (every (lambda (label)
                               (= +desktop-chat-message-width+
                                  (gtk:label-max-width-chars
                                   (desktop-widget-as label "Label"))))
                             paragraphs))
                 "message paragraphs keep the readable character width at 1,180 pixels"))
              (check-owner-layout 1920)
              (check-owner-layout 1179)
              (check-owner-layout 2560)
              (funcall close))))
         nil))
     :size       '(1180 860)
     :deferred-p t)
    nil))

(-> test-desktop-shell-focus-preserves-window () null)
(defun test-desktop-shell-focus-preserves-window ()
  "Focus and Hide change the layout, never the window size or composer state."
  (let ((subscription (desktop-shell-tests--subscription)))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore operations))
       (let* ((root         (desktop-shell-widget shell))
              (stage        (desktop-widget-find-by-name
                             root "desktop-companion-stage"))
              (toggle       (desktop-widget-find-by-name
                             root "desktop-chat-toggle"))
              (focus        (desktop-widget-find-by-name
                             root "desktop-focus-chat"))
              (compact      (desktop-widget-find-by-name
                             root "desktop-compact-window"))
              (page         (desktop-widget-find-by-name
                             root "desktop-page-switch"))
              (view         (desktop-conversation-view-widget conversation))
              (buffer       (desktop-conversation-composer-buffer
                             (desktop-conversation-view-composer conversation)))
              (draft        "draft kept through layout")
              (attachment   (list :capture-id "focus-attachment"
                                  :pathname   "/tmp/focus.png"))
              (avatar-state (desktop-avatar-state avatar))
              (default      (multiple-value-list
                             (gtk:window-default-size window)))
              (actual       (list (gtk:widget-width window)
                                  (gtk:widget-height window))))
         (setf (gtk:text-buffer-text buffer) draft)
         (desktop-conversation-composer-set-attachment
          (desktop-conversation-view-composer conversation) attachment nil)
         (labels
             ((check-unchanged (description)
                (desktop-shell-tests--check
                 (and (equal default
                             (multiple-value-list
                              (gtk:window-default-size window)))
                      (equal actual
                             (list (gtk:widget-width window)
                                   (gtk:widget-height window))))
                 description))

              (check-preserved (description)
                (desktop-shell-tests--check
                 (and (equal draft (gtk:text-buffer-text buffer))
                      (equal attachment
                             (desktop-conversation-composer-attachment (desktop-conversation-view-composer conversation)))
                      (eq avatar-state (desktop-avatar-state avatar))
                      (desktop-avatar-reduced-motion-p avatar))
                 description)))
           (desktop-shell-tests--check
            (and toggle focus compact page)
            "the shell installs its layout controls")
           (desktop-shell-tests--check
            (gtk:widget-visible-p stage)
            "the companion starts visible")
           (desktop-shell-tests--click toggle)
           (desktop-shell-tests--check
            (not (gtk:widget-visible-p view))
            "the chat toggle folds the conversation away")
           (check-unchanged "hiding chat leaves the window size unchanged")
           (desktop-shell-tests--click focus)
           (desktop-shell-tests--check
            (gtk:widget-visible-p view)
            "Focus reveals the folded conversation")
           (desktop-shell-tests--check
            (equal "Hide chat" (desktop-shell-tests--button-label toggle))
            "Focus synchronizes the chat toggle to Hide chat")
           (desktop-shell-tests--check
            (not (gtk:widget-visible-p stage))
            "Focus hides the companion")
           (desktop-shell-tests--check
            (desktop-shell-tests--has-css-class view "chat-focused")
            "Focus marks the reading surface as focused")
           (check-preserved
            "Focus preserves the draft, attachment, and avatar mode")
           (check-unchanged "Focus leaves the window size unchanged")
           (desktop-shell-tests--click focus)
           (desktop-shell-tests--check
            (and (gtk:widget-visible-p stage)
                 (equal "Focus chat" (desktop-shell-tests--button-label focus)))
            "Show avatar restores the companion")
           (check-preserved
            "Show avatar preserves the draft, attachment, and avatar mode")
           (check-unchanged "Show avatar leaves the window size unchanged")
           (desktop-shell-tests--click page)
           (desktop-shell-tests--click page)
           (desktop-shell-tests--check
            (and (eq :chat (desktop-shell-page shell))
                 (gtk:widget-visible-p view))
            "switching Activity and back returns to the conversation")
           (check-preserved
            "switching Activity and back preserves the composer and avatar")
           (check-unchanged
            "switching Activity and back leaves the window size unchanged")
           (when compact
             (desktop-shell-tests--click compact)
             (desktop-shell-tests--check
              (equal '(760 860)
                     (multiple-value-list (gtk:window-default-size window)))
              "Compact alone writes the expanded 760 by 860 default size")
             (desktop-shell-tests--click toggle)
             (desktop-shell-tests--click compact)
             (desktop-shell-tests--check
              (equal '(440 500)
                     (multiple-value-list (gtk:window-default-size window)))
              "Compact alone writes 440 by 500 when chat and Activity are hidden"))
           (funcall close))))
     :deferred-p t))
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
              (composer    (desktop-conversation-view-composer
                            (desktop-shell-conversation-view shell)))
              (controllers (desktop-shell-tests--controllers view-widget))
              (controller  (desktop-conversation-composer-focus-controller
                            composer))
              (help        (desktop-conversation-composer-help-widget composer))
              (focused     nil))
         (desktop-shell-tests--check
          (eql 1 (length controllers))
          "the conversation root owns exactly one composer shortcut controller")
         (desktop-shell-tests--check
          (and controller
               (desktop-shell-tests--same-widget-p
                (first controllers) controller))
          "the conversation root owns the component's focus controller")
         (desktop-shell-tests--check
          (and controller
               (eql gtk:+propagation-phase-capture+
                    (desktop-shell-tests--propagation-phase controller)))
          "the composer shortcut controller runs in the capture phase")
         (desktop-shell-tests--check help
                                      "the component owns its composer help")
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
         (desktop-shell-tests--check
          (eql 1 (desktop-shell-tests--count-by-name widget "desktop-composer-help"))
          "construction keeps one composer help")
         (desktop-shell-tests--check
          (eql 1 (length (desktop-shell-tests--controllers view-widget)))
          "construction keeps one shortcut controller")))))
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
          "unrealize removes a shell without a view or capabilities button")))))
  nil)

(defparameter +desktop-shell-tests-recovery-actions+
  '(:copy-command :retry :settings :console :retry-turn :cancel :reconnect)
  "Every recovery action in button order.")

(-> desktop-shell-tests--recovery-button (t keyword) t)
(defun desktop-shell-tests--recovery-button (widget action)
  "Return WIDGET's recovery button for ACTION."
  (desktop-widget-as
   (desktop-widget-find-by-name widget (format nil "desktop-recovery-~(~A~)" action))
   "Button"))

(-> desktop-shell-tests--recovery-actions (t) list)
(defun desktop-shell-tests--recovery-actions (widget)
  "Return the recovery actions WIDGET currently shows, in button order."
  (loop for action in +desktop-shell-tests-recovery-actions+
        for button = (desktop-shell-tests--recovery-button widget action)
        when (and button (gtk:widget-is-visible-p button))
          collect action))

(-> desktop-shell-tests--recovery-text (t) string)
(defun desktop-shell-tests--recovery-text (widget)
  "Return the recovery note WIDGET shows, or an empty string when none is visible."
  (let ((label (desktop-widget-find-by-name widget "desktop-recovery-message")))
    (or (and label
             (gtk:widget-is-visible-p label)
             (gtk:label-text (desktop-widget-as label "Label")))
        "")))

(-> desktop-shell-tests--readiness-snapshot
    (keyword &key (:model string) (:connection-state keyword)) list)
(defun desktop-shell-tests--readiness-snapshot
    (status &key (model "deep-think") (connection-state :ready))
  "Return a snapshot of channel shell-test whose selected MODEL reports readiness STATUS."
  (list :connection-state connection-state
        :channel-id       "shell-test"
        :client-state     (list :model              model
                                :provider-readiness (list :status status
                                                          :reason "server reason"))
        :models           (list :items
                                (list (list :id "deep-think" :provider "acme")
                                      (list :id "other" :provider "zenith")))))

(-> test-desktop-shell-readiness () null)
(defun test-desktop-shell-readiness ()
  "Provider readiness names its next action in chat independently of the transport status."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot (desktop-shell-tests--readiness-snapshot :setup-needed)))
        (consoles   nil)
        (launched-p nil))
    (let ((*world-startup-launch-function*
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf launched-p t)
              nil)))
      (test-call-with-function-replacements
       (list
        (list 'desktop-capabilities-console-open
              (lambda (view &rest arguments)
                (declare (ignore arguments))
                (push view consoles)
                t)))
       (lambda ()
         (desktop-shell-tests--with-shell
          subscription
          (lambda (shell)
            (let* ((widget       (desktop-shell-widget shell))
                   (conversation (desktop-shell-conversation-view shell))
                   (projection   (desktop-conversation-view-projection conversation))
                   (status       (desktop-conversation-view-status-label conversation))
                   (panel        (desktop-widget-find-by-name widget "desktop-recovery"))
                   (notebook     (desktop-widget-as
                                  (desktop-widget-find-by-name
                                   widget "desktop-operations-tabs")
                                  "Notebook")))
              (labels ((show (snapshot)
                         (desktop-projection-reset projection (list* :sequence 0 snapshot))
                         (desktop-conversation-view--render conversation))

                       (text ()
                         (desktop-shell-tests--recovery-text widget))

                       (actions ()
                         (desktop-shell-tests--recovery-actions widget))

                       (click (action)
                         (desktop-shell-tests--click
                          (desktop-shell-tests--recovery-button widget action))))
                (desktop-shell-tests--check
                 (and (search "acme" (text)) (search "deep-think" (text)))
                 "setup-needed names the selected provider and model")
                (desktop-shell-tests--check
                 (equal '(:settings :console) (actions))
                 "setup-needed offers Model settings and Open setup console")
                (desktop-shell-tests--check
                 (and panel (desktop-shell-tests--has-css-class panel "attention"))
                 "setup-needed asks for attention")
                (desktop-shell-tests--check
                 (equal "Ready" (gtk:label-label status))
                 "the transport status stays Ready beside the provider action")
                (when (member :settings (actions))
                  (click :settings))
                (desktop-shell-tests--check
                 (and (eq :activity (desktop-shell-page shell))
                      notebook
                      (eql 1 (gtk:notebook-current-page notebook)))
                 "Model settings opens the Activity Models page")
                (desktop-shell-show-page shell :chat)
                (when (member :console (actions))
                  (click :console))
                (desktop-shell-tests--check
                 (equal (list conversation) consoles)
                 "Open setup console reuses the Full console operation once")
                (show (desktop-shell-tests--readiness-snapshot :setup-needed :model ""))
                (desktop-shell-tests--check
                 (and (search "Model settings" (text)) (not (search "acme" (text))))
                 "setup-needed without a model asks for one in Model settings")
                (show (desktop-shell-tests--readiness-snapshot :stored-unverified))
                (desktop-shell-tests--check
                 (equal "Credentials stored. The next message will verify them." (text))
                 "stored credentials show the exact unverified note")
                (desktop-shell-tests--check
                 (and panel
                      (null (actions))
                      (not (desktop-shell-tests--has-css-class panel "attention")))
                 "the unverified note is neither an error nor an action")
                (show (desktop-shell-tests--readiness-snapshot :verified))
                (desktop-shell-tests--check
                 (and panel (equal "" (text)) (not (gtk:widget-is-visible-p panel)))
                 "verified credentials need no note")
                (show (desktop-shell-tests--readiness-snapshot
                       :stored-unverified :connection-state :disconnected))
                (desktop-shell-tests--check
                 (equal '(:reconnect) (actions))
                 "a lost transport offers Reconnect before provider setup")
                (desktop-shell-tests--check
                 (equal "Offline, draft kept" (gtk:label-label status))
                 "the transport status reports the lost connection"))))))))
    (test-assert (not launched-p) "no readiness state starts a world"))
  nil)

(-> test-desktop-shell-console-once () null)
(defun test-desktop-shell-console-once ()
  "Open setup console launches one terminal at a time until its launch returns."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot (desktop-shell-tests--readiness-snapshot :setup-needed)))
        (consoles 0)
        (fail-p   nil)
        (tasks    nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-capabilities-console-open
            (lambda (view &rest arguments)
              (declare (ignore view arguments))
              (incf consoles)
              (when fail-p
                (error 'desktop-operations-error :message "no terminal"))
              t)))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (console      (desktop-shell-tests--recovery-button widget :console)))
            (flet ((finish ()
                     (when tasks
                       (funcall (pop tasks)))
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher conversation))))
              (setf (desktop-conversation-view-worker-function conversation)
                    (lambda (function) (push function tasks)))
              (desktop-shell-tests--click console)
              (desktop-shell-tests--click console)
              (desktop-shell-tests--check
               (and (eql 1 (length tasks)) (not (gtk:widget-sensitive-p console)))
               "repeated Open setup console clicks schedule one launch")
              (finish)
              (desktop-shell-tests--check
               (and (eql 1 consoles) (gtk:widget-sensitive-p console))
               "Open setup console is available again once its launch returns")
              (setf fail-p t)
              (desktop-shell-tests--click console)
              (finish)
              (desktop-shell-tests--check
               (and (eql 2 consoles)
                    (gtk:widget-sensitive-p console)
                    (equal "The setup console could not open."
                           (gtk:label-label
                            (desktop-conversation-view-status-label conversation))))
               "a failed launch says so and offers the console again"))))))))
  nil)

(-> test-desktop-shell-missing-world () null)
(defun test-desktop-shell-missing-world ()
  "A missing world shows the autolith command, copies it, and retries attachment once per click."
  (with-test-configuration (configuration)
    (let ((subscription (desktop-subscription-create
                         configuration (desktop-projection-create) :identifier ""))
          (replacement  (desktop-shell-tests--subscription
                         :snapshot '(:connection-state :ready :channel-id "found")))
          (open-channel (symbol-function 'desktop-application--open-channel))
          (world-p      nil)
          (switch-fails t)
          (opens        0)
          (writes       nil)
          (resets       nil)
          (submits      0)
          (consoles     0)
          (tasks        nil)
          (launched-p   nil))
      (let ((*world-startup-launch-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (setf launched-p t)
                nil)))
        (test-call-with-function-replacements
         (list
          (list 'world-client-entry
                (lambda (candidate)
                  (declare (ignore candidate))
                  nil))
          (list 'desktop-application--open-channel
                (lambda (candidate)
                  (incf opens)
                  (if world-p
                      "found"
                      (funcall open-channel candidate))))
          (list 'desktop-subscription-switch
                (lambda (old channel-id projection)
                  (declare (ignore old channel-id projection))
                  (when switch-fails
                    (error 'world-terminal-error
                           :message   "The channel is unavailable."
                           :operation ':client))
                  replacement))
          (list 'desktop-chat--write-clipboard
                (lambda (button text)
                  (declare (ignore button))
                  (push text writes)
                  nil))
          (list 'desktop-subscription-submit
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (incf submits)
                  "unexpected"))
          (list 'desktop-capabilities-console-open
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (incf consoles)
                  t)))
         (lambda ()
           (desktop-shell-tests--with-shell
            subscription
            (lambda (shell)
              (let* ((widget       (desktop-shell-widget shell))
                     (conversation (desktop-shell-conversation-view shell))
                     (buffer       (desktop-conversation-composer-buffer (desktop-conversation-view-composer conversation)))
                     (command      (desktop-widget-find-by-name
                                    widget "desktop-recovery-command"))
                     (copy         (desktop-shell-tests--recovery-button
                                    widget :copy-command))
                     (retry        (desktop-shell-tests--recovery-button widget :retry)))
                (flet ((drain ()
                         (desktop-main-loop-dispatcher-drain
                          (desktop-conversation-view-dispatcher conversation))))
                  (setf (gtk:text-buffer-text buffer) "draft while offline")
                  (desktop-application--attach conversation configuration nil)
                  (drain)
                  (desktop-shell-tests--check
                   (equal '(:copy-command :retry)
                          (desktop-shell-tests--recovery-actions widget))
                   "a missing world offers Copy command and Retry")
                  (desktop-shell-tests--check
                   (search "Autolith world" (desktop-shell-tests--recovery-text widget))
                   "the missing-world note says Caprilith attaches to an Autolith world")
                  (desktop-shell-tests--check
                   (and command
                        (gtk:widget-is-visible-p command)
                        (equal "autolith"
                               (gtk:label-text (desktop-widget-as command "Label"))))
                   "the missing-world note shows the exact autolith command")
                  (when copy
                    (test-call-with-function-replacements
                     (list
                      (list 'gtk:timeout-add
                            (lambda (milliseconds function)
                              (declare (ignore milliseconds))
                              (push function resets)
                              0)))
                     (lambda ()
                       (desktop-shell-tests--click copy)))
                    (desktop-shell-tests--check
                     (equal '("autolith") writes)
                     "Copy command copies exactly autolith")
                    (desktop-shell-tests--check
                     (equal "Copied" (desktop-shell-tests--button-label copy))
                     "Copy command confirms the copy")
                    (when resets
                      (funcall (first resets)))
                    (desktop-shell-tests--check
                     (equal "Copy command" (desktop-shell-tests--button-label copy))
                     "Copy command restores its own label"))
                  (setf (desktop-conversation-view-worker-function conversation)
                        (lambda (function) (push function tasks)))
                  (when retry
                    (desktop-shell-tests--click retry)
                    (desktop-shell-tests--click retry)
                    (desktop-shell-tests--check
                     (eql 1 (length tasks))
                     "repeated Retry clicks schedule one connection attempt")
                    (desktop-shell-tests--check
                     (not (gtk:widget-sensitive-p retry))
                     "Retry waits for its attempt")
                    (when tasks
                      (funcall (pop tasks)))
                    (drain)
                    (desktop-shell-tests--check
                     (eql 2 opens)
                     "Retry made exactly one more attachment attempt")
                    (desktop-shell-tests--check
                     (and (equal '(:copy-command :retry)
                                 (desktop-shell-tests--recovery-actions widget))
                          (gtk:widget-sensitive-p retry))
                     "a failed Retry offers the missing-world note again")
                    (setf world-p t)
                    (desktop-shell-tests--click retry)
                    (when tasks
                      (funcall (pop tasks)))
                    (drain)
                    (desktop-shell-tests--check
                     (and (eql 3 opens)
                          (equal '(:retry)
                                 (desktop-shell-tests--recovery-actions widget))
                          (gtk:widget-sensitive-p retry)
                          (search "Could not attach to the channel"
                                  (desktop-shell-tests--recovery-text widget))
                          (not (search "Start one in a terminal"
                                       (desktop-shell-tests--recovery-text widget)))
                          (not (and command
                                    (gtk:widget-is-visible-p command)))
                          (not (and copy
                                    (gtk:widget-is-visible-p copy)))
                          (equal "The channel is unavailable."
                                 (gtk:label-label
                                  (desktop-conversation-view-status-label conversation))))
                     "a channel-only attach failure offers Retry without start-world copy")
                    (setf switch-fails nil)
                    (desktop-shell-tests--click retry)
                    (when tasks
                      (funcall (pop tasks)))
                    (drain)
                    (desktop-shell-tests--check
                     (and (eql 4 opens)
                          (eq replacement (desktop-conversation-view-subscription conversation))
                          (null (desktop-shell-tests--recovery-actions widget)))
                     "a successful Retry attaches and clears the missing-world note"))
                  (desktop-shell-tests--check
                   (equal "draft while offline" (gtk:text-buffer-text buffer))
                   "the draft survives the missing world and Retry")))))))
        (test-assert (zerop submits) "Retry never submits chat input")
        (test-assert (zerop consoles) "a missing world opens no console")
        (test-assert (not launched-p) "the desktop never starts a world")
        (test-assert (not (world-server-running-p configuration))
                     "no world lease or restart remains")
        (test-assert (null (world-client-entry configuration))
                     "the disposable world directory stays empty"))))
  nil)

(-> desktop-shell-tests--aborted-turn (string integer) list)
(defun desktop-shell-tests--aborted-turn (condition-type sequence)
  "Return a live turn-aborted record event naming CONDITION-TYPE at SEQUENCE."
  (list :record
        :record   (list :turn-aborted
                        :turn-start-seq    1
                        :last-complete-seq 2
                        :reason            :application-error
                        :condition-type    condition-type
                        :message           "HTTP 401 sentinel-7d2c")
        :sequence sequence))

(-> test-desktop-shell-failure-recovery () null)
(defun test-desktop-shell-failure-recovery ()
  "Authentication failure offers setup; transport failure reconnects once and resubmits nothing."
  (let* ((snapshot     (desktop-shell-tests--readiness-snapshot :stored-unverified))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot))
         (replacement  (desktop-shell-tests--subscription :snapshot snapshot))
         (switches     nil)
         (submits      0))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (old channel-id projection)
              (declare (ignore old projection))
              (push channel-id switches)
              replacement))
      (list 'desktop-subscription-submit
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (incf submits)
              "unexpected")))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (buffer       (desktop-conversation-composer-buffer (desktop-conversation-view-composer conversation)))
                 (composer     (desktop-conversation-view-composer conversation))
                 (pending      (list :id "in-flight" :text "earlier" :draft "earlier"))
                 (reconnect    (desktop-shell-tests--recovery-button widget :reconnect)))
            (labels ((apply-event (event)
                       (desktop-projection-apply projection event)
                       (desktop-conversation-view--render conversation))

                     (text ()
                       (desktop-shell-tests--recovery-text widget))

                     (actions ()
                       (desktop-shell-tests--recovery-actions widget)))
              (apply-event (desktop-shell-tests--aborted-turn
                            "AUTOLITH::PROVIDER--AUTHENTICATION-FAILURE" 1))
              (desktop-shell-tests--check
               (equal '(:settings :console) (actions))
               "an authentication failure offers Model settings and the setup console")
              (desktop-shell-tests--check
               (search "deep-think" (text))
               "the authentication note names the selected model")
              (desktop-shell-tests--check
               (not (or (search "sentinel-7d2c" (text)) (search "401" (text))))
               "the authentication note never repeats the raw failure")
              (apply-event '(:status :status :provider-request-completed :sequence 2))
              (desktop-shell-tests--check
               (equal "Credentials stored. The next message will verify them." (text))
               "a completed provider request clears the authentication failure")
              (apply-event (desktop-shell-tests--aborted-turn
                            "AUTOLITH::PROVIDER-RESULT-REJECTED" 3))
              (desktop-shell-tests--check
               (not (member :console (actions)))
               "a failure that is not authentication offers no setup")
              (setf (gtk:text-buffer-text buffer) "unsent draft"
                    (desktop-conversation-composer-submission composer) pending)
              (desktop-projection-note-disconnected projection)
              (desktop-conversation-view--render conversation)
              (desktop-shell-tests--check
               (equal '(:reconnect) (actions))
               "a lost transport offers Reconnect")
              (when reconnect
                (desktop-shell-tests--click reconnect)
                (desktop-shell-tests--click reconnect))
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher conversation))
              (desktop-shell-tests--check
               (equal '("shell-test") switches)
               "repeated Reconnect clicks attach the same channel once")
              (desktop-shell-tests--check
               (eq replacement (desktop-conversation-view-subscription conversation))
               "Reconnect adopts the fresh attachment")
              (desktop-shell-tests--check
               (and (equal "unsent draft" (gtk:text-buffer-text buffer))
                    (equal pending (desktop-conversation-composer-submission composer)))
               "Reconnect keeps the draft and the in-flight submission")
              (desktop-shell-tests--check
               (not (member :reconnect (actions)))
               "the fresh attachment clears the transport note")
              (setf (desktop-conversation-composer-submission composer) nil)))))))
    (test-assert (zerop submits) "recovery never resubmits chat input"))
  nil)

(-> desktop-shell-tests--finished (string keyword integer) list)
(defun desktop-shell-tests--finished (submission-id outcome sequence)
  "Return the live event ending message SUBMISSION-ID with OUTCOME at SEQUENCE."
  (list :work-finished
        :kind       :message
        :submission (list :id submission-id :client "desktop" :source :prompt)
        :outcome  outcome
        :idle-p   t
        :sequence sequence))

(-> test-desktop-shell-failed-turn-retry () null)
(defun test-desktop-shell-failed-turn-retry ()
  "A failed message offers one explicit resubmission; setup, reconnect and newer messages win."
  (let* ((snapshot     (desktop-shell-tests--readiness-snapshot :verified))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot))
         (replacement  (desktop-shell-tests--subscription :snapshot snapshot))
         (calls        nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-submit
            (lambda (subscription text &key source submission-id &allow-other-keys)
              (declare (ignore subscription))
              (push (list :text text :source source :id submission-id) calls)
              submission-id))
      (list 'desktop-subscription-switch
            (lambda (old channel-id projection)
              (declare (ignore old channel-id projection))
              replacement)))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (buffer       (desktop-conversation-composer-buffer (desktop-conversation-view-composer conversation)))
                 (retry        (desktop-shell-tests--recovery-button widget :retry-turn)))
            (labels ((drain ()
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher conversation)))

                     (apply-event (event)
                       (desktop-projection-apply
                        (desktop-conversation-view-projection conversation)
                        event)
                       (desktop-conversation-view--render conversation))

                     (send (text)
                       (setf (gtk:text-buffer-text buffer) text)
                       (desktop-conversation-view-submit conversation)
                       (drain)
                       (getf (first calls) :id))

                     (actions ()
                       (desktop-shell-tests--recovery-actions widget))

                     (text ()
                       (desktop-shell-tests--recovery-text widget)))
              (let ((first-id (send "Summarize the build log")))
                (apply-event (desktop-shell-tests--aborted-turn
                              "AUTOLITH::PROVIDER-RESULT-REJECTED" 1))
                (apply-event (desktop-shell-tests--finished first-id :failed 2))
                (desktop-shell-tests--check
                 (equal '(:retry-turn) (actions))
                 "a failed message offers Retry")
                (desktop-shell-tests--check
                 (and (search "Summarize the build log" (text))
                      (not (search "sentinel-7d2c" (text)))
                      (not (search "401" (text))))
                 "the failure note names the message without the raw failure")
                (setf (gtk:text-buffer-text buffer) "unsent idea")
                (when retry
                  (desktop-shell-tests--click retry)
                  (desktop-shell-tests--click retry))
                (drain)
                (desktop-shell-tests--check
                 (and (eql 2 (length calls))
                      (equal "Summarize the build log" (getf (first calls) :text))
                      (eq :prompt (getf (first calls) :source))
                      (not (equal first-id (getf (first calls) :id))))
                 "repeated Retry clicks make exactly one new explicit submission")
                (desktop-shell-tests--check
                 (and (equal "unsent idea" (gtk:text-buffer-text buffer))
                      (null (actions)))
                 "Retry keeps the new draft and offers nothing more while it runs")
                (apply-event (desktop-shell-tests--finished (getf (first calls) :id) :failed 3))
                (desktop-shell-tests--check
                 (equal '(:retry-turn) (actions))
                 "a failed retry can itself be retried once")
                (let ((newer-id (send "Next question")))
                  (desktop-shell-tests--check
                   (and (eql 3 (length calls)) (null (actions)))
                   "a newer message withdraws Retry for the older failure")
                  (apply-event (desktop-shell-tests--finished newer-id :cancelled 4))
                  (desktop-shell-tests--check
                   (null (actions))
                   "a cancelled message offers no Retry")
                  (apply-event (desktop-shell-tests--aborted-turn
                                "AUTOLITH::PROVIDER--AUTHENTICATION-FAILURE" 5))
                  (apply-event (desktop-shell-tests--finished newer-id :failed 6))
                  (desktop-shell-tests--check
                   (equal '(:settings :console) (actions))
                   "a rejected credential still offers setup rather than Retry")
                  (apply-event '(:status :status :provider-request-completed :sequence 7))
                  (desktop-shell-tests--check
                   (equal '(:retry-turn) (actions))
                   "the failed message is retryable once the credentials work")
                  (desktop-projection-note-disconnected projection)
                  (desktop-conversation-view--render conversation)
                  (desktop-shell-tests--check
                   (equal '(:reconnect) (actions))
                   "a lost transport still offers Reconnect rather than Retry")
                  (desktop-shell-tests--click
                   (desktop-shell-tests--recovery-button widget :reconnect))
                  (drain)
                  (desktop-shell-tests--check
                   (and (eq replacement (desktop-conversation-view-subscription conversation))
                        (null (actions))
                        (eql 3 (length calls)))
                   "reconnect neither resubmits nor keeps a stale Retry"))
                (setf (desktop-conversation-composer-attachment
                       (desktop-conversation-view-composer conversation))
                      (list :capture-id "capture-1" :pathname "/tmp/screen.png"))
                (let ((image-id (send "Look at this")))
                  (apply-event (desktop-shell-tests--aborted-turn
                                "AUTOLITH::PROVIDER-RESULT-REJECTED" 7))
                  (apply-event (desktop-shell-tests--finished image-id :failed 8))
                  (desktop-shell-tests--check
                   (and (search "Look at this" (text))
                        (null (actions))
                        (null (desktop-conversation-composer-attachment (desktop-conversation-view-composer conversation)))
                        (not (search "Retry sends" (text)))
                        (not (search "sentinel-7d2c" (text)))
                        (not (search "401" (text))))
                   "an image-carrying failure is summarized without Retry or raw failure text"))))))))))
  nil)

(-> test-desktop-shell-retry-ignores-steer () null)
(defun test-desktop-shell-retry-ignores-steer ()
  "Retry queues a fresh message behind busy work even while steering is on."
  (let* ((snapshot     (desktop-shell-tests--readiness-snapshot :verified))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot))
         (calls        nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-submit
            (lambda (subscription text &key source submission-id &allow-other-keys)
              (declare (ignore subscription))
              (push (list :text text :source source :id submission-id) calls)
              submission-id)))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (buffer       (desktop-conversation-composer-buffer (desktop-conversation-view-composer conversation))))
            (labels ((drain ()
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher conversation)))

                     (apply-event (event)
                       (desktop-projection-apply projection event)
                       (desktop-conversation-view--render conversation)))
              (setf (gtk:text-buffer-text buffer) "Summarize the build log")
              (desktop-conversation-view-submit conversation)
              (drain)
              (apply-event (desktop-shell-tests--finished (getf (first calls) :id) :failed 1))
              (apply-event '(:status :status :working :sequence 2))
              (setf (gtk:check-button-active-p
                     (desktop-conversation-composer-steer-toggle (desktop-conversation-view-composer conversation)))
                    t)
              (desktop-shell-tests--click
               (desktop-shell-tests--recovery-button widget :retry-turn))
              (drain)
              (desktop-shell-tests--check
               (and (desktop-conversation-composer-steer-p (desktop-conversation-view-composer conversation))
                    (eql 2 (length calls))
                    (equal "Summarize the build log" (getf (first calls) :text))
                    (eq :queue (getf (first calls) :source)))
               "Retry queues behind busy work instead of steering it"))))))))
  nil)

(-> test-desktop-shell-failed-screenshot () null)
(defun test-desktop-shell-failed-screenshot ()
  "A failed screenshot-only message gets a concise safe summary without Retry."
  (let* ((snapshot     (desktop-shell-tests--readiness-snapshot :verified))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot))
         (calls        nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-submit
            (lambda (subscription text &key submission-id &allow-other-keys)
              (declare (ignore subscription))
              (push (list :text text :id submission-id) calls)
              submission-id)))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation)))
            (flet ((apply-event (event)
                     (desktop-projection-apply projection event)
                     (desktop-conversation-view--render conversation)))
              (setf (desktop-conversation-composer-attachment
                     (desktop-conversation-view-composer conversation))
                    (list :capture-id "capture-1" :pathname "/tmp/screen.png"))
              (desktop-conversation-view-submit conversation)
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher conversation))
              (apply-event (desktop-shell-tests--aborted-turn
                            "AUTOLITH::PROVIDER-RESULT-REJECTED" 1))
              (apply-event (desktop-shell-tests--finished (getf (first calls) :id) :failed 2))
              (desktop-shell-tests--check
               (and (eql 1 (length calls))
                    (equal "" (getf (first calls) :text))
                    (equal "Your screenshot message failed."
                           (desktop-shell-tests--recovery-text widget))
                    (null (desktop-shell-tests--recovery-actions widget)))
               "a failed screenshot-only message is summarized without Retry or raw failure text"))))))))
  nil)

(defparameter +desktop-shell-tests-submission-history-limit+ 8
  "The view may retain at most this many of its own submissions for failure summaries.")

(-> test-desktop-shell-failed-turn-history () null)
(defun test-desktop-shell-failed-turn-history ()
  "An earlier view-owned failure stays summarized; Retry stays on the latest safe failure."
  (let* ((snapshot     (desktop-shell-tests--readiness-snapshot :verified))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot))
         (calls        nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-submit
            (lambda (subscription text &key source submission-id &allow-other-keys)
              (declare (ignore subscription))
              (push (list :text text :source source :id submission-id) calls)
              submission-id)))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (buffer       (desktop-conversation-composer-buffer (desktop-conversation-view-composer conversation))))
            (labels ((drain ()
                       (desktop-main-loop-dispatcher-drain
                        (desktop-conversation-view-dispatcher conversation)))

                     (apply-event (event)
                       (desktop-projection-apply projection event)
                       (desktop-conversation-view--render conversation))

                     (send (text)
                       (setf (gtk:text-buffer-text buffer) text)
                       (desktop-conversation-view-submit conversation)
                       (drain)
                       (getf (first calls) :id))

                     (text ()
                       (desktop-shell-tests--recovery-text widget))

                     (actions ()
                       (desktop-shell-tests--recovery-actions widget)))
              (let ((earlier-id (send "Earlier question"))
                    (newer-id   (send "Newer question")))
                (desktop-shell-tests--check
                 (not (equal earlier-id newer-id))
                 "each explicit submission gets a distinct id")
                (apply-event (desktop-shell-tests--finished earlier-id :failed 1))
                (desktop-shell-tests--check
                 (and (search "Earlier question" (text))
                      (not (member :retry-turn (actions))))
                 "an older local failure is summarized without Retry after a newer message")
                (desktop-shell-tests--check
                 (and (not (search "sentinel-7d2c" (text)))
                      (not (search "401" (text))))
                 "the older failure summary carries no raw provider text")
                (apply-event (desktop-shell-tests--finished newer-id :failed 2))
                (desktop-shell-tests--check
                 (equal '(:retry-turn) (actions))
                 "the latest safe failure still offers one Retry")
                (let ((ids (loop for index from 1 to
                                 (1+ +desktop-shell-tests-submission-history-limit+)
                                 collect (send (format nil "History message ~D" index)))))
                  (apply-event
                   (desktop-shell-tests--finished
                    (nth (1- +desktop-shell-tests-submission-history-limit+) ids)
                    :failed 3))
                  (desktop-shell-tests--check
                   (and (search "History message 8" (text))
                        (not (member :retry-turn (actions))))
                   "a retained non-latest local failure is summarized without Retry")
                  (apply-event
                   (desktop-shell-tests--finished (first ids) :failed 4))
                  (desktop-shell-tests--check
                   (and (not (search "History message 1" (text)))
                        (null (actions)))
                   "the oldest local submission is evicted at the bound")
                  (desktop-shell-tests--check
                   (eql (+ 2 +desktop-shell-tests-submission-history-limit+ 1)
                        (length calls))
                   "failure summaries and eviction submit nothing"))))))))))
  nil)

(-> test-desktop-shell-readiness-follows-model () null)
(defun test-desktop-shell-readiness-follows-model ()
  "A model change published as channel state rereads provider readiness once."
  (let* ((channel      '(:world-terminal-status :state :idle :model "deep-think"))
         (subscription (desktop-shell-tests--subscription
                        :snapshot (append (desktop-shell-tests--readiness-snapshot
                                           :setup-needed)
                                          (list :channel-state channel))))
         (commands     nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription arguments))
              (push command commands)
              (list :result
                    (list :outcome :ok
                          :value   (list :model "other"
                                         :provider-readiness
                                         (list :status :stored-unverified)))))))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation)))
            (flet ((apply-state (state sequence)
                     (desktop-projection-apply
                      projection
                      (list :state :state (list* :world-terminal-status state) :sequence sequence))
                     (desktop-conversation-view--render conversation)
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher conversation))))
              (desktop-shell-tests--check
               (equal '(:settings :console) (desktop-shell-tests--recovery-actions widget))
               "the selected model starts in setup")
              (apply-state '(:state :idle :model "other") 1)
              (desktop-shell-tests--check
               (and (equal '(:client-state) commands)
                    (equal "Credentials stored. The next message will verify them."
                           (desktop-shell-tests--recovery-text widget)))
               "a published model change rereads readiness and replaces the setup note")
              (apply-state '(:state :active :model "other") 2)
              (desktop-shell-tests--check
               (equal '(:client-state) commands)
               "a state change that keeps the model reads nothing"))))))))
  nil)

(-> test-desktop-shell-stalled-turn () null)
(defun test-desktop-shell-stalled-turn ()
  "A silent busy turn shows bounded elapsed time with Cancel and Reconnect without locking chat."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot (desktop-shell-tests--readiness-snapshot :verified)))
        (now      1000)
        (commands nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-chat--seconds (lambda () now))
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription arguments))
              (push command commands)
              (list :ok t :accepted-p t))))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (cancel       (desktop-shell-tests--recovery-button widget :cancel))
                 (reconnect    (desktop-shell-tests--recovery-button widget :reconnect)))
            (labels ((apply-event (event)
                       (desktop-projection-apply projection event)
                       (desktop-conversation-view--render conversation))

                     (render-at (seconds)
                       (setf now seconds)
                       (desktop-conversation-view--render conversation))

                     (text ()
                       (desktop-shell-tests--recovery-text widget))

                     (actions ()
                       (desktop-shell-tests--recovery-actions widget))

                     (chat-usable-p ()
                       (every #'gtk:widget-sensitive-p
                              (list (desktop-conversation-composer-text
                                     (desktop-conversation-view-composer conversation))
                                    (desktop-conversation-composer-send-button (desktop-conversation-view-composer conversation))
                                    (desktop-conversation-view-new-chat-button
                                     conversation)))))
              (apply-event '(:status :status :working :sequence 1))
              (render-at 1029)
              (desktop-shell-tests--check
               (null (actions))
               "a turn quiet for under thirty seconds shows no stall")
              (render-at 1065)
              (desktop-shell-tests--check
               (equal '(:cancel :reconnect) (actions))
               "a stalled turn offers Cancel turn and Reconnect")
              (desktop-shell-tests--check
               (search "1m 05s" (text))
               "a stalled turn shows how long it has been silent")
              (desktop-shell-tests--check
               (chat-usable-p)
               "a stalled turn keeps the composer usable")
              (when cancel
                (desktop-shell-tests--click cancel)
                (desktop-shell-tests--click cancel))
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher conversation))
              (desktop-shell-tests--check
               (equal '(:cancel) commands)
               "repeated Cancel turn clicks send one cancellation")
              (desktop-shell-tests--check
               (and cancel
                    reconnect
                    (not (gtk:widget-sensitive-p cancel))
                    (gtk:widget-sensitive-p reconnect)
                    (chat-usable-p))
               "a pending cancellation disables only Cancel turn")
              (render-at 8300)
              (desktop-shell-tests--check
               (search "over an hour" (text))
               "a long silence reads as a bounded duration")
              (apply-event '(:text :delta "back" :sequence 2))
              (desktop-shell-tests--check
               (null (actions))
               "a new event ends the stall")
              (apply-event '(:work-finished :kind :turn :idle-p t :sequence 3))
              (apply-event '(:status :status :working :sequence 4))
              (render-at 8400)
              (desktop-shell-tests--check
               (and cancel
                    (member :cancel (actions))
                    (gtk:widget-sensitive-p cancel))
               "a later stalled turn can be cancelled again"))))))))
  nil)

(-> test-desktop-shell-cancel-queued-turn () null)
(defun test-desktop-shell-cancel-queued-turn ()
  "An accepted Cancel turn ends with its turn, so a stalled queued turn can be cancelled."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot (desktop-shell-tests--readiness-snapshot :verified)))
        (now      1000)
        (commands nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-chat--seconds (lambda () now))
      (list 'desktop-subscription-call
            (lambda (subscription command &rest arguments)
              (declare (ignore subscription arguments))
              (push command commands)
              (list :ok t :accepted-p t))))
     (lambda ()
       (desktop-shell-tests--with-shell
        subscription
        (lambda (shell)
          (let* ((widget       (desktop-shell-widget shell))
                 (conversation (desktop-shell-conversation-view shell))
                 (projection   (desktop-conversation-view-projection conversation))
                 (cancel       (desktop-shell-tests--recovery-button widget :cancel)))
            (labels ((render-at (seconds)
                       (setf now seconds)
                       (desktop-conversation-view--render conversation))

                     (apply-event (event seconds)
                       (desktop-projection-apply projection event)
                       (render-at seconds))

                     (cancel-available-p ()
                       (and (member :cancel (desktop-shell-tests--recovery-actions widget))
                            (gtk:widget-sensitive-p cancel))))
              (apply-event '(:status :status :working :sequence 1) 1000)
              (render-at 1040)
              (when (cancel-available-p)
                (desktop-shell-tests--click cancel))
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher conversation))
              (desktop-shell-tests--check
               (and (equal '(:cancel) commands) (not (gtk:widget-sensitive-p cancel)))
               "an accepted cancellation holds Cancel turn")
              (apply-event '(:work-finished :kind :turn :idle-p nil :sequence 2) 1041)
              (apply-event '(:status :status :working :sequence 3) 1042)
              (render-at 1080)
              (desktop-shell-tests--check
               (cancel-available-p)
               "a stalled queued turn offers Cancel turn again"))))))))
  nil)

(-> test-desktop-shell-stalled-turn-remap () null)
(defun test-desktop-shell-stalled-turn-remap ()
  "A turn that stalls while the chat is hidden shows its stall once the chat is shown again."
  (let ((subscription
          (desktop-shell-tests--subscription
           :snapshot (desktop-shell-tests--readiness-snapshot :verified)))
        (now      1000)
        (watchers nil))
    (test-call-with-function-replacements
     (list (list 'desktop-chat--seconds (lambda () now)))
     (lambda ()
       (desktop-shell-tests--with-shell-window
        subscription
        (lambda (window shell conversation operations avatar close)
          (declare (ignore window operations avatar close))
          (let ((widget     (desktop-shell-widget shell))
                (view       (desktop-conversation-view-widget conversation))
                (projection (desktop-conversation-view-projection conversation)))
            (test-call-with-function-replacements
             (list
              (list 'gtk:timeout-add
                    (lambda (milliseconds function)
                      (when (eql milliseconds 1000)
                        (push function watchers))
                      0)))
             (lambda ()
               (desktop-projection-apply
                projection '(:status :status :working :sequence 1))
               (desktop-conversation-view--render conversation)
               (desktop-shell-show-page shell :activity)
               (desktop-shell-tests--check
                (and (not (gtk:widget-mapped-p view))
                     (eql 1 (length watchers))
                     (null (funcall (first watchers))))
                "the progress watcher stops while the chat is hidden")
               (setf now 1065)
               (desktop-shell-show-page shell :chat)))
            (desktop-shell-tests--check
             (and (gtk:widget-mapped-p view)
                  (equal '(:cancel :reconnect)
                         (desktop-shell-tests--recovery-actions widget)))
             "showing the chat again reveals the stall with Cancel turn and Reconnect")
            (desktop-shell-tests--check
             (eql 2 (length watchers))
             "showing the chat again measures the busy turn every second again")))))))
  nil)

(-> desktop-shell-tests--bounds (t t) (option list))
(defun desktop-shell-tests--bounds (widget target)
  "Return WIDGET's allocated left, top, right and bottom edges in TARGET's coordinates."
  (multiple-value-bind (computed-p rect) (gtk:widget-compute-bounds widget target)
    (when computed-p
      (let ((left (gir:invoke (rect 'get-x)))
            (top  (gir:invoke (rect 'get-y))))
        (list left top
              (+ left (gir:invoke (rect 'get-width)))
              (+ top (gir:invoke (rect 'get-height))))))))

(-> desktop-shell-tests--contained-p (t t t) boolean)
(defun desktop-shell-tests--contained-p (inner outer target)
  "Return whether INNER lies within OUTER, both measured in TARGET's coordinates."
  (let ((inside  (desktop-shell-tests--bounds inner target))
        (outside (desktop-shell-tests--bounds outer target)))
    (and inside outside
         (<= (first outside) (first inside))
         (<= (second outside) (second inside))
         (<= (third inside) (third outside))
         (<= (fourth inside) (fourth outside)))))

(-> desktop-shell-tests--unsqueezed-p (t) boolean)
(defun desktop-shell-tests--unsqueezed-p (widget)
  "Return whether WIDGET was allocated at least its minimum width.

The measured minimum includes CSS padding and borders, so it is compared with
the allocated bounds rather than the narrower content width."
  (let ((bounds (desktop-shell-tests--bounds widget widget)))
    (and bounds
         (>= (- (third bounds) (first bounds))
             (nth-value 0 (gtk:widget-measure widget gtk:+orientation-horizontal+ -1))))))

(-> test-desktop-shell-recovery-layout () null)
(defun test-desktop-shell-recovery-layout ()
  "Recovery notes, the companion and unread feedback fit default, focused and narrow windows."
  (let* ((entries      (loop for index from 1 to 12
                             collect (list :sequence index :kind :message
                                           :id (format nil "record:~D" index) :role :user
                                           :text (format nil "Layout row ~D long enough to wrap."
                                                         index))))
         (snapshot     (append (desktop-shell-tests--readiness-snapshot :setup-needed)
                               (list :entries entries)))
         (subscription (desktop-shell-tests--subscription :snapshot snapshot)))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore operations))
       (let* ((root       (desktop-shell-widget shell))
              (view       (desktop-conversation-view-widget conversation))
              (projection (desktop-conversation-view-projection conversation))
              (panel      (desktop-widget-find-by-name root "desktop-recovery"))
              (composer   (desktop-conversation-composer-scroll (desktop-conversation-view-composer conversation)))
              (focus      (desktop-widget-find-by-name root "desktop-focus-chat"))
              (latest     (desktop-widget-find-by-name root "desktop-latest-button"))
              (watchers   nil))
         (labels ((after-layout (continuation)
                    (gtk:timeout-add 200 (lambda () (funcall continuation) nil)))

                  (note-parts ()
                    (remove-if-not
                     #'gtk:widget-is-visible-p
                     (list* (desktop-widget-find-by-name root "desktop-recovery-message")
                            (desktop-widget-find-by-name root "desktop-recovery-command")
                            (mapcar (lambda (action)
                                      (desktop-shell-tests--recovery-button root action))
                                    +desktop-shell-tests-recovery-actions+))))

                  (check-note (description)
                    (let ((parts (and panel (note-parts))))
                      (desktop-shell-tests--check
                       (and panel
                            (gtk:widget-is-visible-p panel)
                            (desktop-shell-tests--contained-p panel view root)
                            (<= (third (desktop-shell-tests--bounds view root))
                                (gtk:widget-width window)))
                       (format nil "~A stays inside the conversation and window" description))
                      (desktop-shell-tests--check
                       (and (>= (length parts) 2)
                            (every (lambda (part)
                                     (and (desktop-shell-tests--contained-p part panel root)
                                          (desktop-shell-tests--unsqueezed-p part)))
                                   parts))
                       (format nil "~A shows every part unclipped" description))
                      (desktop-shell-tests--check
                       (and panel
                            (< (fourth (desktop-shell-tests--bounds panel root))
                               (second (desktop-shell-tests--bounds composer root)))
                            (>= (gtk:widget-height composer) 64))
                       (format nil "~A leaves a usable composer below it" description))))

                  (check-watcher ()
                    (test-call-with-function-replacements
                     (list
                      (list 'gtk:timeout-add
                            (lambda (milliseconds function)
                              (push (cons milliseconds function) watchers)
                              0)))
                     (lambda ()
                       (desktop-projection-apply
                        projection '(:status :status :working :sequence 1))
                       (desktop-conversation-view--render conversation)
                       (desktop-conversation-view--render conversation)))
                    (desktop-shell-tests--check
                     (equal '(1000) (mapcar #'first watchers))
                     "a busy visible chat schedules one progress watcher")
                    (desktop-shell-tests--check
                     (and watchers (eq t (funcall (rest (first watchers)))))
                     "the progress watcher continues while the turn is busy")
                    (desktop-projection-apply
                     projection '(:work-finished :kind :turn :idle-p t :sequence 2))
                    (desktop-conversation-view--render conversation)
                    (desktop-shell-tests--check
                     (and watchers (null (funcall (rest (first watchers)))))
                     "the progress watcher stops once the turn is idle"))

                  (check-unread-then-close ()
                    (let ((adjustment
                            (gtk:scrolled-window-vadjustment
                             (desktop-chat-history-scroll (desktop-conversation-view-history conversation)))))
                      (setf (gtk:adjustment-value adjustment) 0.0d0)
                      (desktop-projection-reset
                       projection
                       (list* :sequence 5
                              (append (desktop-shell-tests--readiness-snapshot :setup-needed)
                                      (list :entries
                                            (append entries
                                                    (list (list :sequence 13
                                                                :kind     :message
                                                                :id       "record:13"
                                                                :role     :assistant
                                                                :text     "Unread answer")))))))
                      (desktop-conversation-view--render conversation)
                      (after-layout
                       (lambda ()
                         (desktop-shell-tests--check
                          (and latest
                               (equal "New messages"
                                      (desktop-shell-tests--button-label latest))
                               (desktop-shell-tests--contained-p
                                latest (desktop-conversation-view-navigation conversation) root)
                               (desktop-shell-tests--unsqueezed-p latest))
                          "the narrow unread feedback stays visible and unclipped")
                         (funcall close)))))

                  (narrow-default-then ()
                    (desktop-shell-tests--click focus)
                    (after-layout
                     (lambda ()
                       (desktop-shell-tests--check
                        (and (< (gtk:widget-width window) 760)
                             (= +desktop-avatar-size+
                                (gtk:widget-width (desktop-avatar-widget avatar))))
                        "the narrow default window keeps the companion at full size")
                       (check-note "the narrow default missing-world note")
                       (check-unread-then-close))))

                  (narrow-focused-then ()
                    (setf (gtk:window-default-size window) '(440 860))
                    (after-layout
                     (lambda ()
                       (desktop-shell-tests--check
                        (< (gtk:widget-width window) 760)
                        "the focused window takes a narrow compact allocation")
                       (check-note "the narrow focused missing-world note")
                       (narrow-default-then))))

                  (focused-then ()
                    (desktop-shell-tests--click focus)
                    (after-layout
                     (lambda ()
                       (check-note "the focused 760 by 860 missing-world note")
                       (narrow-focused-then)))))
           (desktop-conversation-view-set-avatar conversation avatar)
           (after-layout
            (lambda ()
              (desktop-shell-tests--check
               (and (= 760 (gtk:widget-width window)) (= 860 (gtk:widget-height window)))
               "the default window allocates 760 by 860")
              (check-note "the 760 by 860 setup note")
              (desktop-shell-tests--check
               (and (eq :arrive (getf (desktop-avatar-reaction avatar) :clip))
                    (null (desktop-avatar-timer-id avatar))
                    (= +desktop-avatar-size+
                       (gtk:widget-width (desktop-avatar-widget avatar))))
               "the arriving companion shows its static reduced-motion frame at full size")
              (check-watcher)
              (desktop-conversation-view-show-missing-world conversation (lambda () nil))
              (after-layout
               (lambda ()
                 (check-note "the 760 by 860 missing-world note")
                 (focused-then))))))))
     :deferred-p t))
  nil)

(-> desktop-shell-tests--sole-named-widget (t string) t)
(defun desktop-shell-tests--sole-named-widget (widget name)
  "Return WIDGET's unique descendant named NAME, or NIL when absent or duplicated."
  (let ((matches (desktop-shell-tests--named-widgets widget name)))
    (when (eql 1 (length matches))
      (first matches))))

(-> test-desktop-shell-direct-ownership () null)
(defun test-desktop-shell-direct-ownership ()
  "The shell composes controls directly and needs no named lookup after construction."
  (let ((subscription           (desktop-shell-tests--subscription))
        (lookup-error           nil)
        (capabilities-created   0)
        (capabilities-presented 0)
        (palettes               nil)
        (focus-calls            0))
    (desktop-shell-tests--with-shell-window
     subscription
     (lambda (window shell conversation operations avatar close)
       (declare (ignore window avatar close))
       (let ((root (desktop-shell-widget shell)))
         (test-call-with-function-replacements
          (list
           (list 'desktop-widget-find-by-name
                 (lambda (widget name)
                   (declare (ignore widget))
                   (error "Intentional desktop-widget-find-by-name use while the shell composes controls: ~A"
                          name)))
           (list 'desktop-capabilities-window-create
                 (lambda (view parent)
                   (declare (ignore view parent))
                   (incf capabilities-created)
                   (let ((palette (gtk:make-window)))
                     (push palette palettes)
                     palette)))
           (list 'gtk:window-present
                 (lambda (widget)
                   (declare (ignore widget))
                   (incf capabilities-presented)
                   t))
           (list 'desktop-conversation-view-focus-composer
                 (lambda (view)
                   (declare (ignore view))
                   (incf focus-calls))))
          (lambda ()
            ;; The current shell still looks this notebook up by name, so this
            ;; must be the first shell-owned behavior under the replacement.
            (handler-case
                (desktop-shell--show-model-settings shell)
              (error (condition)
                (setf lookup-error condition)))
            (unless lookup-error
              (let* ((operations-widget (desktop-operations-view-widget operations))
                     (notebook          (desktop-operations-view-tabs operations))
                     (named             (desktop-shell-tests--sole-named-widget
                                         operations-widget "desktop-operations-tabs")))
                (desktop-shell-tests--check
                 (and notebook named
                      (desktop-shell-tests--same-widget-p notebook named))
                 "the operations view owns its notebook in a direct tabs slot")
                (desktop-shell-tests--check
                 (and (eq :activity (desktop-shell-page shell))
                      (gtk:widget-visible-p (desktop-shell-activity-page shell)))
                 "Model settings opens Activity through the shell")
                (desktop-shell-tests--check
                 (eql 1 (gtk:notebook-current-page notebook))
                 "Model settings selects the Models page on the direct notebook")
                (desktop-shell-tests--check
                 (null (desktop-operations-view-show-page operations :jobs))
                 "show-page returns NIL")
                (desktop-shell-tests--check
                 (eql 0 (gtk:notebook-current-page notebook))
                 "show-page selects Jobs at index 0")
                (desktop-operations-view-show-page operations :models)
                (desktop-shell-tests--check
                 (eql 1 (gtk:notebook-current-page notebook))
                 "show-page selects Models at index 1")
                (desktop-operations-view-show-page operations :access)
                (desktop-shell-tests--check
                 (eql 2 (gtk:notebook-current-page notebook))
                 "show-page selects Access at index 2")
                (desktop-operations-view-show-page operations :desktop)
                (desktop-shell-tests--check
                 (eql 3 (gtk:notebook-current-page notebook))
                 "show-page selects Desktop at index 3")
                (desktop-shell-tests--check
                 (equal '("Jobs" "Models" "Access" "Desktop")
                        (loop for index below (gtk:notebook-n-pages notebook)
                              for page = (gtk:notebook-get-nth-page notebook index)
                              collect
                              (gtk:label-label
                               (desktop-widget-as
                                (gtk:notebook-get-tab-label notebook page)
                                "Label"))))
                 "the direct notebook keeps the established page labels and order"))
              (let ((layout (desktop-shell-layout shell)))
                (desktop-shell-layout-apply layout 1180)
                (desktop-shell-tests--check
                 (= 1180 (desktop-shell-layout-width layout))
                 "the layout owner applies the 1,180 pixel width")
                (desktop-shell-tests--check
                 (and (= 12 (gtk:widget-margin-start (desktop-shell-header shell)))
                      (= 12 (gtk:widget-margin-end (desktop-shell-header shell))))
                 "the 1,180 pixel layout keeps its header gutters")
                (desktop-shell-layout-apply layout 760)
                (desktop-shell-tests--check
                 (= 760 (desktop-shell-layout-width layout))
                 "the layout owner applies the 760 pixel width")
                (desktop-shell-tests--check
                 (and (= 12 (gtk:widget-margin-start (desktop-shell-header shell)))
                      (= 12 (gtk:widget-margin-end (desktop-shell-header shell))))
                 "the 760 pixel layout keeps its header gutters"))
              (let* ((chat-toggle         (desktop-shell-chat-toggle shell))
                     (focus-button        (desktop-shell-focus-button shell))
                     (compact-button      (desktop-shell-compact-button shell))
                     (capabilities-button (desktop-shell-capabilities-button shell))
                     (slots               (list (cons "desktop-chat-toggle" chat-toggle)
                                                (cons "desktop-focus-chat" focus-button)
                                                (cons "desktop-compact-window" compact-button)
                                                (cons "desktop-capabilities-button"
                                                      capabilities-button)))
                     (conversation-widget
                       (desktop-conversation-view-widget conversation))
                     (composer            (desktop-conversation-view-composer conversation))
                     (history             (desktop-conversation-view-history conversation))
                     (latest              (desktop-chat-history-latest-button history))
                     (spinner             (desktop-chat-history-spinner history))
                     (adjustment          (desktop-chat-history-adjustment history))
                     (controller          (desktop-conversation-composer-focus-controller
                                           composer)))
                (dolist (slot slots)
                  (let ((named (desktop-shell-tests--sole-named-widget
                                root (first slot))))
                    (desktop-shell-tests--check
                     (and (rest slot) named
                          (desktop-shell-tests--same-widget-p (rest slot) named))
                     (format nil "the direct ~A slot owns the one named widget"
                             (first slot)))
                    (desktop-shell-tests--check
                     (eql 1 (desktop-shell-tests--count-by-name root (first slot)))
                     (format nil "the shell composes exactly one ~A"
                             (first slot)))))
                (desktop-shell-tests--check
                 (and (equal "Compact"
                             (desktop-shell-tests--button-label compact-button))
                      (equal "Leave fullscreen or maximized mode and restore a compact window"
                             (gtk:widget-tooltip-text compact-button)))
                 "the direct Compact control keeps its label and tooltip")
                (desktop-shell-tests--check
                 (and (equal "Capabilities"
                             (desktop-shell-tests--button-label
                              capabilities-button))
                      (equal "Browse every registered command and tool, or open the full console."
                             (gtk:widget-tooltip-text capabilities-button)))
                 "the direct Capabilities control keeps its label and tooltip")
                (desktop-shell-tests--check
                 (and (equal "Hide chat"
                             (desktop-shell-tests--button-label chat-toggle))
                      (equal "Fold the conversation away and keep the companion visible"
                             (gtk:widget-tooltip-text chat-toggle)))
                 "the direct Hide chat control keeps its label and tooltip")
                (desktop-shell-tests--check
                 (and (equal "Focus chat"
                             (desktop-shell-tests--button-label focus-button))
                      (equal "Use the avatar area for the conversation"
                             (gtk:widget-tooltip-text focus-button)))
                 "the direct Focus control keeps its label and tooltip")

                (desktop-shell-show-page shell :chat)
                (desktop-shell-tests--check
                 (and (eq :chat (desktop-shell-page shell))
                      (equal "Activity"
                             (desktop-shell-tests--button-label
                              (desktop-shell-page-switch-button shell)))
                      (equal "Show jobs, settings, and diagnostics"
                             (gtk:widget-tooltip-text
                              (desktop-shell-page-switch-button shell))))
                 "the public page switch keeps its chat label and tooltip")
                (desktop-shell-show-page shell :activity)
                (desktop-shell-tests--check
                 (and (eq :activity (desktop-shell-page shell))
                      (equal "Back"
                             (desktop-shell-tests--button-label
                              (desktop-shell-page-switch-button shell)))
                      (equal "Return to the conversation"
                             (gtk:widget-tooltip-text
                              (desktop-shell-page-switch-button shell))))
                 "the public page switch keeps its activity label and tooltip")
                (desktop-shell-show-page shell :chat)

                (desktop-shell-tests--click chat-toggle)
                (desktop-shell-tests--check
                 (not (gtk:widget-visible-p conversation-widget))
                 "the direct Hide chat control folds the conversation")
                (desktop-shell-tests--check
                 (equal "Show chat"
                        (desktop-shell-tests--button-label chat-toggle))
                 "the direct Hide chat control synchronizes its label")
                (desktop-shell-tests--click chat-toggle)
                (desktop-shell-tests--check
                 (gtk:widget-visible-p conversation-widget)
                 "the direct Show chat control restores the conversation")

                (desktop-shell-tests--click focus-button)
                (desktop-shell-tests--check
                 (not (gtk:widget-visible-p (desktop-shell-companion-stage shell)))
                 "the direct Focus control hides the companion")
                (desktop-shell-tests--check
                 (and (desktop-shell-tests--has-css-class
                       conversation-widget "chat-focused")
                      (equal "Show avatar"
                             (desktop-shell-tests--button-label focus-button)))
                 "the direct Focus control marks the reading surface and offers Show avatar")
                (desktop-shell-tests--click focus-button)
                (desktop-shell-tests--check
                 (and (gtk:widget-visible-p (desktop-shell-companion-stage shell))
                      (not (desktop-shell-tests--has-css-class
                            conversation-widget "chat-focused"))
                      (equal "Focus chat"
                             (desktop-shell-tests--button-label focus-button)))
                 "the direct Show avatar control restores the companion")

                (setf (gtk:adjustment-page-size adjustment) 100.0d0
                      (gtk:adjustment-upper adjustment) 400.0d0)
                (desktop-chat-history-attach history)
                (desktop-chat-history-scroll-to-end history :force t)
                (setf (gtk:adjustment-value adjustment) 0.0d0)
                (desktop-shell-tests--check
                 (not (desktop-chat-history-following-p history))
                 "a paused history stops following")
                (desktop-shell-tests--click latest)
                (desktop-shell-tests--check
                 (and (desktop-chat-history-following-p history)
                      (not (desktop-chat-history-unread-p history))
                      (desktop-shell-tests--at-end-p conversation))
                 "the component Latest control returns the history to its end")
                (desktop-shell-tests--check
                 (equal "Latest" (desktop-shell-tests--button-label latest))
                 "Latest restores its following label")

                (desktop-chat-history-set-activity history :working)
                (desktop-shell-tests--check
                 (gtk:widget-visible-p spinner)
                 "working feedback shows the component spinner")
                (desktop-chat-history-set-activity history :ready)
                (desktop-shell-tests--check
                 (not (gtk:widget-visible-p spinner))
                 "ready feedback hides the component spinner")

                (let ((controllers (desktop-shell-tests--controllers
                                    conversation-widget)))
                  (desktop-shell-tests--check
                   (and (eql 1 (length controllers))
                        (desktop-shell-tests--same-widget-p
                         (first controllers) controller))
                   "the conversation root owns exactly one component focus controller")
                  (desktop-shell-tests--check
                   (and controller
                        (eql gtk:+propagation-phase-capture+
                             (desktop-shell-tests--propagation-phase controller)))
                   "the component focus controller stays in the capture phase")
                  (desktop-shell-tests--check
                   (desktop-shell-tests--emit-key
                    controller :key-value #x6c :key-code 0
                               :state gdk:+modifier-type-control-mask+)
                   "Ctrl+L is consumed by the component controller")
                  (desktop-shell-tests--check
                   (eql 1 focus-calls)
                   "Ctrl+L focuses the composer through the component")
                  (desktop-shell-tests--check
                   (not (desktop-shell-tests--emit-key
                         controller :key-value #x61 :key-code 0 :state 0))
                   "an unrelated key passes through the component controller")
                  (desktop-shell-tests--check
                   (eql 1 focus-calls)
                   "an unrelated key does not focus the composer"))

                (desktop-shell-tests--click capabilities-button)
                (desktop-shell-tests--click capabilities-button)
                (desktop-shell-tests--check
                 (and (eql 1 capabilities-created)
                      (eql 1 capabilities-presented))
                 "the direct Capabilities control creates and reuses one palette")
                (dolist (palette palettes)
                  (handler-case (gtk:window-close palette)
                    (error () nil))))

              (desktop-shell-tests--check
               (eq shell
                   (gethash (desktop-shell-tests--pointer-key root)
                            *desktop-shell-registry*))
               "the shell still registers its widget pointer")
              (desktop-shell-tests--check
               (and (eq conversation (desktop-shell-conversation-view shell))
                    (eq operations (desktop-shell-operations-view shell)))
               "the public view references remain intact"))))))
     :size '(1180 860))
    (when lookup-error
      (error lookup-error))
    nil))
