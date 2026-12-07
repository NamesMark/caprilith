(in-package #:autolith)

;;;; -- Desktop Shell --

(-> desktop-widget-as (t string) t)
(defun desktop-widget-as (widget class-name)
  "Wrap WIDGET's pointer with the concrete GTK CLASS-NAME for method lookup."
  (when widget
    (gir:build-object-ptr
     (gir:nget (gir:require-namespace "Gtk" "4.0") class-name)
     (gobject:object-pointer widget))))

(-> desktop-widget-find-by-name (t string) t)
(defun desktop-widget-find-by-name (widget name)
  "Find the first widget named NAME in WIDGET's subtree, or NIL."
  (when widget
    (if (string= name (gtk:widget-name widget))
        widget
        (loop for child = (gtk:widget-first-child widget)
                then (gtk:widget-next-sibling child)
              while child
              thereis (desktop-widget-find-by-name child name)))))

(defstruct (desktop-shell
            (:constructor %make-desktop-shell))
  "The one top-level owner of chat and activity page navigation."
  avatar
  conversation-view
  operations-view
  widget
  chat-page
  activity-page
  page-switch-button
  (page :chat))

(defvar *desktop-shell-registry*
  (make-hash-table :test #'eql)
  "Live desktop shells indexed by widget address for client inspection.")

(-> desktop-shell--show-page (desktop-shell keyword) null)
(defun desktop-shell--show-page (shell page)
  "Apply PAGE's visibility and navigation label."
  (setf (desktop-shell-page shell) page
        (gtk:widget-visible-p (desktop-shell-chat-page shell)) (eq page :chat)
        (gtk:widget-visible-p (desktop-shell-activity-page shell))
        (eq page :activity)
        (gtk:button-label (desktop-shell-page-switch-button shell))
        (if (eq page :chat) "Activity" "Back")
        (gtk:widget-tooltip-text (desktop-shell-page-switch-button shell))
        (if (eq page :chat)
            "Show jobs, settings, and diagnostics"
            "Return to the conversation"))
  nil)

(defparameter +desktop-shell-models-page+ 1
  "The position of the Models page among the Activity tabs.")

(-> desktop-shell--show-model-settings (desktop-shell) null)
(defun desktop-shell--show-model-settings (shell)
  "Show the Activity page with its Models tab selected."
  (desktop-shell--show-page shell :activity)
  (let ((tabs (desktop-widget-find-by-name (desktop-shell-activity-page shell)
                                           "desktop-operations-tabs")))
    (when tabs
      (setf (gtk:notebook-current-page (desktop-widget-as tabs "Notebook"))
            +desktop-shell-models-page+)))
  nil)

(-> desktop-shell-show-page (desktop-shell keyword) null)
(defun desktop-shell-show-page (shell page)
  "Show PAGE, one of :chat or :activity, and return NIL."
  (ecase page
    (:chat
     (desktop-shell--show-page shell :chat))
    (:activity
     (desktop-shell--show-page shell :activity)))
  nil)

(-> desktop-shell--apply-reading-width (t integer) integer)
(defun desktop-shell--apply-reading-width (widget width)
  "Center the shell content in a readable column within WIDTH."
  (let ((gutter (max 12 (floor (- width 960) 2))))
    (dolist (name '("desktop-shell-header" "desktop-shell-pages"))
      (let ((child (desktop-widget-find-by-name widget name)))
        (when child
          (setf (gtk:widget-margin-start child) gutter
                (gtk:widget-margin-end child) gutter))))
    gutter))

(-> desktop-shell--compact-window (t &key (:restore-p boolean)) null)
(defun desktop-shell--compact-window (widget &key (restore-p t))
  "Size the companion window, optionally leaving fullscreen and maximized mode."
  (let* ((conversation
           (desktop-widget-find-by-name widget "desktop-conversation-view"))
         (activity
           (desktop-widget-find-by-name widget "desktop-activity-page"))
         (button
           (desktop-widget-find-by-name widget "desktop-compact-window"))
         (expanded-p
           (or (and conversation (gtk:widget-visible-p conversation))
               (and activity (gtk:widget-visible-p activity))))
         (window (desktop-widget-as (gtk:widget-root widget) "Window")))
    (when button
      (setf (gtk:widget-visible-p button) (not (null expanded-p))))
    (when window
      (when restore-p
        (gtk:window-unfullscreen window)
        (gtk:window-unmaximize window))
      (setf (gtk:window-default-size window)
            (if expanded-p
                '(760 860)
                '(440 500))))
    nil))

(-> desktop-shell--install-window-layout (t) null)
(defun desktop-shell--install-window-layout (widget)
  "Install compact-window controls and an allocation-driven reading column once."
  (let ((header
          (desktop-widget-as
           (desktop-widget-find-by-name widget "desktop-shell-header") "Box")))
    (when (and header
               (not (desktop-widget-find-by-name
                     widget "desktop-compact-window")))
      (let ((button        (gtk:make-button :label "Compact"))
            (probe         (gtk:make-drawing-area))
            (initialized-p nil))
        (setf (gtk:widget-name button) "desktop-compact-window"
              (gtk:widget-tooltip-text button)
              "Leave fullscreen or maximized mode and restore a compact window"
              (gtk:widget-valign button) gtk:+align-center+
              (gtk:widget-name probe) "desktop-width-probe"
              (gtk:drawing-area-content-height probe) 1
              (gtk:widget-hexpand-p probe) t)
        (labels ((resize-safely (restore-p)
                   (handler-case
                       (desktop-shell--compact-window
                        widget :restore-p restore-p)
                     (error (condition)
                       (setf (gtk:widget-tooltip-text button)
                             (princ-to-string condition))))))
          (gtk:connect button "clicked"
                       (lambda (clicked)
                         (declare (ignore clicked))
                         (resize-safely t)))
          (dolist (name '("desktop-chat-toggle" "desktop-page-switch"))
            (let ((control (desktop-widget-find-by-name widget name)))
              (when control
                (gtk:connect control "clicked"
                             (lambda (clicked)
                               (declare (ignore clicked))
                               (resize-safely nil))))))
          (gtk:connect widget "map"
                       (lambda (mapped)
                         (declare (ignore mapped))
                         (unless initialized-p
                           (setf initialized-p t)
                           (resize-safely t))))
          (gtk:connect probe "resize"
                       (lambda (area width height)
                         (declare (ignore area height))
                         (handler-case
                             (desktop-shell--apply-reading-width widget width)
                           (error (condition)
                             (setf (gtk:widget-tooltip-text button)
                                   (princ-to-string condition))))))
          (gtk:box-prepend (desktop-widget-as widget "Box") probe)
          (gtk:box-append header button))))
    (desktop-shell--apply-reading-width widget (gtk:widget-width widget))
    nil))

(-> desktop-shell--polish-controls (t) null)
(defun desktop-shell--polish-controls (widget)
  "Apply consistent spacing and compact, usable action targets to WIDGET."
  (let ((header
          (desktop-widget-find-by-name widget "desktop-shell-header"))
        (title
          (desktop-widget-find-by-name widget "desktop-shell-title"))
        (conversation
          (desktop-widget-find-by-name widget "desktop-conversation-view")))
    (when header
      (setf (gtk:widget-margin-start header) 12
            (gtk:widget-margin-end header) 12
            (gtk:widget-margin-top header) 6
            (gtk:widget-margin-bottom header) 8))
    (when title
      (setf (gtk:widget-visible-p title) nil))
    (when conversation
      (setf (gtk:widget-margin-start conversation) 12
            (gtk:widget-margin-end conversation) 12
            (gtk:widget-margin-bottom conversation) 12))
    (dolist
        (name
         '("desktop-page-switch" "desktop-chat-toggle"
           "desktop-channels-toggle" "desktop-new-chat"
           "desktop-capture-screen" "desktop-send"))
      (let ((button (desktop-widget-find-by-name widget name)))
        (when button
          (setf (gtk:widget-valign button) gtk:+align-center+
                (gtk:widget-vexpand-p button) nil))))
    (let ((toggle (desktop-widget-find-by-name widget "desktop-chat-toggle")))
      (when toggle
        (setf (gtk:widget-hexpand-p toggle) t
              (gtk:widget-halign toggle) gtk:+align-end+))))
  (desktop-shell--install-window-layout widget))

(-> desktop-shell--configure-companion (t) null)
(defun desktop-shell--configure-companion (widget)
  "Apply the translucent companion layout and its collapsible chat controls."
  (let ((composer
          (desktop-widget-as
           (desktop-widget-find-by-name widget "desktop-composer")
           "TextView")))
    (when composer
      (setf (gtk:text-view-wrap-mode composer) gtk:+wrap-mode-word-char+)))
  (let* ((header
           (desktop-widget-as
            (desktop-widget-find-by-name widget "desktop-shell-header")
            "Box"))
         (conversation
           (desktop-widget-find-by-name widget "desktop-conversation-view"))
         (activity
           (desktop-widget-find-by-name widget "desktop-activity-page"))
         (page-button
           (desktop-widget-as
            (desktop-widget-find-by-name widget "desktop-page-switch")
            "Button"))
         (stage
           (desktop-widget-find-by-name widget "desktop-companion-stage"))
         (area
           (and stage
                (desktop-widget-as (gtk:widget-first-child stage)
                                   "DrawingArea"))))
    (when area
      (setf (gtk:widget-size-request area)
            (list +desktop-avatar-size+ +desktop-avatar-size+)
            (gtk:drawing-area-content-width area) +desktop-avatar-size+
            (gtk:drawing-area-content-height area) +desktop-avatar-size+))
    (when (and header conversation
               (not (desktop-widget-find-by-name widget "desktop-chat-toggle")))
      (let ((toggle (gtk:make-button :label "Hide chat")))
        (setf (gtk:widget-name toggle) "desktop-chat-toggle"
              (gtk:widget-tooltip-text toggle)
              "Fold the conversation away and keep the companion visible")
        (labels ((resize-window ()
                   (let ((window
                           (desktop-widget-as (gtk:widget-root widget)
                                              "Window")))
                     (when window
                       (setf (gtk:window-default-size window)
                             (if (or (gtk:widget-visible-p conversation)
                                     (and activity
                                          (gtk:widget-visible-p activity)))
                                 '(760 860)
                                 '(440 500)))))))
          (gtk:connect toggle "clicked"
                       (lambda (button)
                         (declare (ignore button))
                         (let ((visible
                                 (not (gtk:widget-visible-p conversation))))
                           (setf (gtk:widget-visible-p conversation) visible
                                 (gtk:button-label toggle)
                                 (if visible
                                     "Hide chat"
                                     "Show chat")))
                         (resize-window)))
          (gtk:connect widget "map"
                       (lambda (mapped)
                         (declare (ignore mapped))
                         (resize-window)))
          (when page-button
            (gtk:connect page-button "clicked"
                         (lambda (button)
                           (declare (ignore button))
                           (resize-window))))
          (gtk:box-append header toggle)
          (resize-window)))))
  nil)

(-> desktop-shell--install-chat-feedback (desktop-shell) null)
(defun desktop-shell--install-chat-feedback (shell)
  "Install coalesced scroll feedback, activity indication and a focused reading surface."
  (let* ((widget (desktop-shell-widget shell))
         (view   (desktop-shell-conversation-view shell)))
    (when (and view
               (not (desktop-widget-find-by-name widget "desktop-chat-spinner")))
      (let* ((spinner   (gtk:make-spinner))
             (adjustment
               (gtk:scrolled-window-vadjustment
                (desktop-conversation-view-history-scroll view)))
             (handler   nil)
             (pending-p nil))
        (setf (gtk:widget-name spinner) "desktop-chat-spinner"
              (gtk:widget-size-request spinner) '(16 16)
              (gtk:widget-valign spinner) gtk:+align-center+
              (gtk:widget-tooltip-text spinner) "Agent activity"
              (gtk:widget-visible-p spinner) nil)
        (gtk:box-prepend (desktop-conversation-view-navigation view) spinner)
        (setf handler
              (gtk:connect adjustment "value-changed"
                           (lambda (changed)
                             (declare (ignore changed))
                             (unless pending-p
                               (setf pending-p t)
                               (desktop-conversation-view--post-main
                                view
                                (lambda ()
                                  (setf pending-p nil)
                                  (desktop-chat-feedback-update
                                   view)))))))
        (gtk:connect widget "unrealize"
                     (lambda (closed)
                       (declare (ignore closed))
                       (when (gobject:signal-handler-is-connected adjustment
                                                                 handler)
                         (gobject:signal-handler-disconnect adjustment handler))
                       (remhash view *desktop-chat-unread*)))
        (let ((latest
                (desktop-widget-find-by-name widget "desktop-latest-button")))
          (when latest
            (gtk:connect latest "clicked"
                         (lambda (button)
                           (declare (ignore button))
                           (desktop-chat-feedback-update view)))))
        (let ((focus
                (desktop-widget-find-by-name widget "desktop-focus-chat"))
              (stage
                (desktop-widget-find-by-name widget "desktop-companion-stage")))
          (when (and focus stage)
            (labels ((sync-focus ()
                       (if (gtk:widget-visible-p stage)
                           (gtk:widget-remove-css-class
                            (desktop-conversation-view-widget view)
                            "chat-focused")
                           (gtk:widget-add-css-class
                            (desktop-conversation-view-widget view)
                            "chat-focused"))))
              (gtk:connect focus "clicked"
                           (lambda (button)
                             (declare (ignore button))
                             (sync-focus)))
              (sync-focus))))))
   nil))

(-> desktop-shell--install-composer-help (desktop-shell) null)
(defun desktop-shell--install-composer-help (shell)
  "Add discoverable composer keys and a capture-phase Ctrl+L focus shortcut once."
  (let* ((view   (desktop-shell-conversation-view shell))
         (widget (and view (desktop-conversation-view-widget view))))
    (when (and widget
               (not (desktop-widget-find-by-name widget "desktop-composer-help")))
      (let ((hint
              (gtk:make-label
               :str "Enter sends · Shift+Enter newline · Ctrl+L message"))
            (controller (gtk:make-event-controller-key)))
        (setf (gtk:widget-name hint) "desktop-composer-help"
              (gtk:label-wrap-p hint) t
              (gtk:label-xalign hint) 0.0
              (gtk:widget-hexpand-p hint) t
              (gtk:event-controller-propagation-phase controller)
              gtk:+propagation-phase-capture+
              (gtk:widget-tooltip-text (desktop-conversation-view-composer view))
              "Enter sends your message. Shift+Enter inserts a newline. Ctrl+L focuses this field.")
        (gtk:widget-add-css-class hint "dim-label")
        (gtk:box-append widget hint)
        (gtk:connect controller "key-pressed"
                     (lambda (controller key-value key-code modifiers)
                       (declare (ignore controller key-code))
                       (handler-case
                           (when (desktop-chat-focus-shortcut-p
                                  key-value modifiers)
                             (desktop-conversation-view-focus-composer view)
                             t)
                         (error () nil))))
        (gtk:widget-add-controller widget controller))))
  nil)

(-> desktop-shell--improve-chat (desktop-shell) null)
(defun desktop-shell--improve-chat (shell)
  "Constrain chat horizontally and install Latest and Focus chat controls once."
  (let* ((widget (desktop-shell-widget shell))
         (view   (desktop-shell-conversation-view shell))
         (header
           (desktop-widget-as
            (desktop-widget-find-by-name widget "desktop-shell-header")
            "Box"))
         (stage
           (desktop-widget-find-by-name widget "desktop-companion-stage")))
    (when view
      (dolist
          (scroll
           (list (desktop-conversation-view-history-scroll view)
                 (desktop-conversation-view-composer-scroll view)))
        (setf (gtk:scrolled-window-policy scroll)
              (list gtk:+policy-type-never+
                    gtk:+policy-type-automatic+)))
      (unless (desktop-widget-find-by-name widget "desktop-latest-button")
        (let ((latest (gtk:make-button :label "Latest")))
          (setf (gtk:widget-name latest) "desktop-latest-button"
                (gtk:widget-tooltip-text latest)
                "Jump to the newest messages"
                (gtk:widget-valign latest) gtk:+align-center+)
          (gtk:connect latest "clicked"
                       (lambda (button)
                         (declare (ignore button))
                         (desktop-conversation-view--scroll-history-to-end
                          view :force t)))
          (gtk:box-append (desktop-conversation-view-navigation view)
                          latest)))
      (when (and header stage
                 (not (desktop-widget-find-by-name
                       widget "desktop-focus-chat")))
        (let ((focus (gtk:make-button :label "Focus chat")))
          (setf (gtk:widget-name focus) "desktop-focus-chat"
                (gtk:widget-tooltip-text focus)
                "Use the avatar area for the conversation"
                (gtk:widget-valign focus) gtk:+align-center+)
          (gtk:connect focus "clicked"
                       (lambda (button)
                         (declare (ignore button))
                         (let ((show-p (not (gtk:widget-visible-p stage))))
                           (setf (gtk:widget-visible-p stage) show-p
                                 (gtk:button-label focus)
                                 (if show-p
                                     "Focus chat"
                                     "Show avatar")))))
          (gtk:box-append header focus))))
    nil
    (desktop-shell--install-chat-feedback shell)
    (desktop-shell--install-composer-help shell)))

(-> desktop-shell--install-capabilities (desktop-shell) null)
(defun desktop-shell--install-capabilities (shell)
  "Register SHELL and attach the complete operation browser to its header."
  (let* ((widget (desktop-shell-widget shell))
         (view   (desktop-shell-conversation-view shell))
         (header
           (desktop-widget-as
            (desktop-widget-find-by-name widget "desktop-shell-header")
            "Box"))
         (key
           (cffi:pointer-address (gobject:object-pointer widget))))
    (let ((registered-p
            (nth-value 1 (gethash key *desktop-shell-registry*))))
      (setf (gethash key *desktop-shell-registry*) shell)
      (unless registered-p
        (gtk:connect widget "unrealize"
                     (lambda (widget)
                       (declare (ignore widget))
                       (remhash key *desktop-shell-registry*)))))
    (when (and view header
               (not
                (desktop-widget-find-by-name widget
                                             "desktop-capabilities-button")))
      (let ((button (gtk:make-button :label "Capabilities")) (palette nil))
        (setf (gtk:widget-name button) "desktop-capabilities-button"
              (gtk:widget-tooltip-text button)
              "Browse every registered command and tool, or open the full console.")
        (gtk:box-prepend header button)
        (gtk:connect button "clicked"
                     (lambda (button)
                       (handler-case
                           (if palette
                               (gtk:window-present palette)
                               (progn
                                 (setf palette
                                       (desktop-capabilities-window-create
                                        view
                                        (desktop-widget-as
                                         (gtk:widget-root widget) "Window")))
                                 (gtk:connect palette "close-request"
                                              (lambda (window)
                                                (declare (ignore window))
                                                (setf palette nil)
                                                nil))))
                         (error (condition)
                           (setf (gtk:widget-tooltip-text button)
                                 (princ-to-string condition))))))))
    nil
    (desktop-shell--improve-chat shell)))

(-> desktop-shell-create (&key (:avatar t) (:conversation-view t) (:operations-view t))
    desktop-shell)
(defun desktop-shell-create (&key avatar conversation-view operations-view)
  "Compose the companion, capabilities browser, and tabbed activity pages."
  (let* ((widget          (gtk:make-box :orientation gtk:+orientation-vertical+
                                        :spacing     0))
         (header          (gtk:make-box :orientation gtk:+orientation-horizontal+
                                        :spacing     8))
         (title           (gtk:make-label :str "Caprilith"))
         (page-button     (gtk:make-button :label "Activity"))
         (pages           (gtk:make-box :orientation gtk:+orientation-vertical+
                                        :spacing     0))
         (chat-page       (gtk:make-box :orientation gtk:+orientation-vertical+
                                        :spacing     0))
         (companion       (gtk:make-box :orientation gtk:+orientation-horizontal+
                                        :spacing     0))
         (activity-page   (gtk:make-box :orientation gtk:+orientation-vertical+
                                        :spacing     0))
         (activity-scroll (gtk:make-scrolled-window))
         (shell           (%make-desktop-shell
                           :avatar             avatar
                           :conversation-view  conversation-view
                           :operations-view    operations-view
                           :widget             widget
                           :chat-page          chat-page
                           :activity-page      activity-page
                           :page-switch-button page-button)))
    (setf (gtk:widget-name widget) "desktop-shell"
          (gtk:widget-name header) "desktop-shell-header"
          (gtk:widget-name title) "desktop-shell-title"
          (gtk:widget-name page-button) "desktop-page-switch"
          (gtk:widget-name pages) "desktop-shell-pages"
          (gtk:widget-name chat-page) "desktop-chat-page"
          (gtk:widget-name companion) "desktop-companion-stage"
          (gtk:widget-name activity-page) "desktop-activity-page"
          (gtk:widget-name activity-scroll) "desktop-activity-scroll"
          (gtk:widget-margin-start header) 10
          (gtk:widget-margin-end header) 10
          (gtk:widget-margin-start activity-scroll) 8
          (gtk:widget-margin-end activity-scroll) 8
          (gtk:widget-margin-top activity-scroll) 2
          (gtk:widget-margin-bottom activity-scroll) 2
          (gtk:widget-hexpand-p title) t
          (gtk:widget-halign title) gtk:+align-start+
          (gtk:widget-halign page-button) gtk:+align-end+
          (gtk:widget-vexpand-p pages) t
          (gtk:widget-hexpand-p pages) t
          (gtk:widget-vexpand-p chat-page) t
          (gtk:widget-hexpand-p chat-page) t
          (gtk:widget-vexpand-p activity-page) t
          (gtk:widget-hexpand-p activity-page) t
          (gtk:widget-vexpand-p activity-scroll) t
          (gtk:widget-hexpand-p activity-scroll) t)
    (gtk:widget-add-css-class widget "background")
    (when avatar
      (let ((avatar-widget (desktop-avatar-widget avatar)))
        (setf (gtk:widget-halign avatar-widget) gtk:+align-center+
              (gtk:widget-hexpand-p avatar-widget) t)
        (gtk:box-append companion avatar-widget)))
    (gtk:box-append chat-page companion)
    (when conversation-view
      (let ((conversation-widget
              (desktop-conversation-view-widget conversation-view)))
        (setf (gtk:widget-vexpand-p conversation-widget) t
              (gtk:widget-hexpand-p conversation-widget) t)
        (gtk:box-append chat-page conversation-widget)))
    (when operations-view
      (let ((operations-widget
              (desktop-operations-view-widget operations-view)))
        (setf (gtk:widget-vexpand-p operations-widget) t
              (gtk:widget-hexpand-p operations-widget) t)
        (setf (gtk:scrolled-window-child activity-scroll) operations-widget)
        (gtk:box-append activity-page activity-scroll)))
    (gtk:box-append header title)
    (gtk:box-append header page-button)
    (gtk:box-append pages chat-page)
    (gtk:box-append pages activity-page)
    (gtk:box-append widget header)
    (gtk:box-append widget pages)
    (gtk:connect page-button "clicked"
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-shell--show-page
                    shell
                    (if (eq (desktop-shell-page shell) :chat)
                        :activity
                        :chat))))
    (desktop-shell--show-page shell :chat)
    (when conversation-view
      (setf (desktop-conversation-view-settings-function conversation-view)
            (lambda () (desktop-shell--show-model-settings shell))))
    (desktop-shell--configure-companion widget)
    (when operations-view
      (desktop-operations-view--organize operations-view))
    (desktop-shell--install-capabilities shell)
    (desktop-shell--polish-controls widget)
    shell))
