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
  header
  pages
  chat-page
  activity-page
  companion-stage
  activity-scroll
  page-switch-button
  chat-toggle
  focus-button
  compact-button
  capabilities-button
  layout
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

(-> desktop-shell--show-model-settings (desktop-shell) null)
(defun desktop-shell--show-model-settings (shell)
  "Show the Activity page with its Models tab selected."
  (desktop-shell--show-page shell :activity)
  (let ((operations (desktop-shell-operations-view shell)))
    (when operations
      (desktop-operations-view-show-page operations :models)))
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
         (capabilities-button
           (and conversation-view (gtk:make-button :label "Capabilities")))
         (chat-toggle      (and conversation-view (gtk:make-button :label "Hide chat")))
         (focus-button     (and conversation-view (gtk:make-button :label "Focus chat")))
         (compact-button   (gtk:make-button :label "Compact"))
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
                           :avatar              avatar
                           :conversation-view   conversation-view
                           :operations-view     operations-view
                           :widget              widget
                           :header              header
                           :pages               pages
                           :chat-page           chat-page
                           :activity-page       activity-page
                           :companion-stage     companion
                           :activity-scroll     activity-scroll
                           :page-switch-button  page-button
                           :chat-toggle         chat-toggle
                           :focus-button        focus-button
                           :compact-button      compact-button
                           :capabilities-button capabilities-button)))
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
          (gtk:widget-margin-top header) 6
          (gtk:widget-margin-bottom header) 8
          (gtk:widget-margin-top activity-scroll) 2
          (gtk:widget-margin-bottom activity-scroll) 2
          (gtk:widget-visible-p title) nil
          (gtk:widget-hexpand-p title) t
          (gtk:widget-halign title) gtk:+align-start+
          (gtk:widget-valign page-button) gtk:+align-center+
          (gtk:widget-vexpand-p page-button) nil
          (gtk:widget-halign page-button) gtk:+align-end+
          (gtk:widget-vexpand-p pages) t
          (gtk:widget-hexpand-p pages) t
          (gtk:widget-vexpand-p chat-page) t
          (gtk:widget-hexpand-p chat-page) t
          (gtk:widget-vexpand-p activity-page) t
          (gtk:widget-hexpand-p activity-page) t
          (gtk:widget-vexpand-p activity-scroll) t
          (gtk:widget-hexpand-p activity-scroll) t
          (gtk:widget-name compact-button) "desktop-compact-window"
          (gtk:widget-tooltip-text compact-button)
          "Leave fullscreen or maximized mode and restore a compact window"
          (gtk:widget-valign compact-button) gtk:+align-center+)
    (when capabilities-button
      (setf (gtk:widget-name capabilities-button) "desktop-capabilities-button"
            (gtk:widget-tooltip-text capabilities-button)
            "Browse every registered command and tool, or open the full console."))
    (when chat-toggle
      (setf (gtk:widget-name chat-toggle) "desktop-chat-toggle"
            (gtk:widget-tooltip-text chat-toggle)
            "Fold the conversation away and keep the companion visible"
            (gtk:widget-valign chat-toggle) gtk:+align-center+
            (gtk:widget-vexpand-p chat-toggle) nil
            (gtk:widget-hexpand-p chat-toggle) t
            (gtk:widget-halign chat-toggle) gtk:+align-end+))
    (when focus-button
      (setf (gtk:widget-name focus-button) "desktop-focus-chat"
            (gtk:widget-tooltip-text focus-button)
            "Use the avatar area for the conversation"
            (gtk:widget-valign focus-button) gtk:+align-center+))
    (gtk:widget-add-css-class widget "background")
    (when avatar
      (let* ((avatar-widget (desktop-avatar-widget avatar))
             (area (desktop-widget-as avatar-widget "DrawingArea")))
        (setf (gtk:widget-halign avatar-widget) gtk:+align-center+
              (gtk:widget-hexpand-p avatar-widget) t)
        (when area
          (setf (gtk:widget-size-request area)
                (list +desktop-avatar-size+ +desktop-avatar-size+)
                (gtk:drawing-area-content-width area) +desktop-avatar-size+
                (gtk:drawing-area-content-height area) +desktop-avatar-size+))
        (gtk:box-append companion avatar-widget)))
    (gtk:box-append chat-page companion)
    (when conversation-view
      (let* ((conversation-widget
               (desktop-conversation-view-widget conversation-view))
             (composer (desktop-conversation-view-composer conversation-view))
             (history (desktop-conversation-view-history conversation-view)))
        (setf (gtk:widget-vexpand-p conversation-widget) t
              (gtk:widget-hexpand-p conversation-widget) t
              (gtk:widget-margin-bottom conversation-widget) 12
              (gtk:text-view-wrap-mode (desktop-conversation-composer-text composer))
              gtk:+wrap-mode-word-char+)
        (dolist (button
                 (list (desktop-conversation-view-channels-toggle conversation-view)
                       (desktop-conversation-view-new-chat-button conversation-view)
                       (desktop-conversation-composer-capture-button composer)
                       (desktop-conversation-composer-send-button composer)))
          (setf (gtk:widget-valign button) gtk:+align-center+
                (gtk:widget-vexpand-p button) nil))
        (dolist (scroll
                 (list (desktop-chat-history-scroll history)
                       (desktop-conversation-composer-scroll composer)))
          (setf (gtk:scrolled-window-policy scroll)
                (list gtk:+policy-type-never+ gtk:+policy-type-automatic+)))
        (gtk:box-append chat-page conversation-widget)))
    (when operations-view
      (let ((operations-widget
              (desktop-operations-view-widget operations-view)))
        (setf (gtk:widget-vexpand-p operations-widget) t
              (gtk:widget-hexpand-p operations-widget) t)
        (setf (gtk:scrolled-window-child activity-scroll) operations-widget)
        (gtk:box-append activity-page activity-scroll)))
    (when capabilities-button (gtk:box-append header capabilities-button))
    (gtk:box-append header title)
    (gtk:box-append header page-button)
    (when chat-toggle (gtk:box-append header chat-toggle))
    (when focus-button (gtk:box-append header focus-button))
    (gtk:box-append header compact-button)
    (gtk:box-append pages chat-page)
    (gtk:box-append pages activity-page)
    (gtk:box-append widget header)
    (gtk:box-append widget pages)
    (let ((key (cffi:pointer-address (gobject:object-pointer widget))))
      (setf (gethash key *desktop-shell-registry*) shell)
      (gtk:connect widget "unrealize"
                   (lambda (widget)
                     (declare (ignore widget))
                     (remhash key *desktop-shell-registry*))))
    (when capabilities-button
      (let ((palette nil))
        (gtk:connect capabilities-button "clicked"
                     (lambda (button)
                       (handler-case
                           (if palette
                               (gtk:window-present palette)
                               (progn
                                 (setf palette
                                       (desktop-capabilities-window-create
                                        conversation-view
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
    (when operations-view
      (desktop-operations-view--organize operations-view))
    (setf (desktop-shell-layout shell)
          (desktop-shell-layout-create
           :root            widget
           :header          header
           :pages           pages
           :chat-page       chat-page
           :activity-page   activity-page
           :companion-stage companion
           :activity-scroll activity-scroll
           :conversation    (and conversation-view
                                 (desktop-conversation-view-widget
                                  conversation-view))
           :focus-button    focus-button
           :chat-toggle     chat-toggle
           :compact-button  compact-button))
    shell))
