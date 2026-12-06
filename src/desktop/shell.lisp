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
  "Compose the companion, chat, and activity surfaces under one page switch."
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
    shell))
