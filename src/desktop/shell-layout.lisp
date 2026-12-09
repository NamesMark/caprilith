(in-package #:autolith)

;;;; -- Desktop Shell Layout --

(defparameter +desktop-shell-split-width+ 1180
  "The narrowest window that places chat beside the companion.")

(defparameter +desktop-shell-reading-width+ 960
  "The stacked layout's maximum reading column.")

(defparameter +desktop-shell-activity-wide-width+ 1200
  "The split layout's maximum Activity column.")

(defparameter +desktop-shell-companion-width+ 420
  "The companion's fixed pixel width.")

(defparameter +desktop-shell-split-spacing+ 24
  "The gap between the companion and chat in the split layout.")

(defparameter +desktop-shell-gutter+ 12
  "The minimum outer gutter of every layout.")

(-> desktop-shell-layout-policy (integer boolean) list)
(defun desktop-shell-layout-policy (width focused-p)
  "Return WIDTH's layout as (mode gutter activity-gutter orientation spacing conversation-width).

Mode and the Activity cap depend on WIDTH alone, including while focused.
Focused layout always uses the base gutter, zero chat spacing, and no companion
subtraction."
  (let* ((split-p         (>= width +desktop-shell-split-width+))
         (activity-cap    (if split-p
                              +desktop-shell-activity-wide-width+
                              +desktop-shell-reading-width+))
         (activity-gutter (max +desktop-shell-gutter+
                               (floor (- width activity-cap) 2)))
         (gutter          (if (or split-p focused-p)
                              +desktop-shell-gutter+
                              (max +desktop-shell-gutter+
                                   (floor (- width +desktop-shell-reading-width+) 2))))
         (spacing         (if (and split-p (not focused-p))
                              +desktop-shell-split-spacing+
                              0))
         (companion       (if (and split-p (not focused-p))
                              +desktop-shell-companion-width+
                              0))
         (conversation    (- width (* 2 gutter) companion spacing)))
    (list (if split-p :split :stacked)
          gutter
          activity-gutter
          (if split-p :horizontal :vertical)
          spacing
          conversation)))

(defstruct (desktop-shell-layout (:constructor %make-desktop-shell-layout))
  "The one owner of the desktop shell's responsive geometry and focus state."
  root
  header
  pages
  chat-page
  activity-page
  companion-stage
  activity-scroll
  conversation
  focus-button
  chat-toggle
  probe
  probe-handler
  root-handler
  (focused-p nil)
  (width 0))

(-> desktop-shell-layout--set-orientation (t keyword) null)
(defun desktop-shell-layout--set-orientation (box orientation)
  "Set BOX's GTK orientation to ORIENTATION."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_orientable_set_orientation")
   ()
   :pointer (gobject:object-pointer box)
   :int (ecase orientation
          (:horizontal gtk:+orientation-horizontal+)
          (:vertical gtk:+orientation-vertical+))
   :void)
  nil)

(-> desktop-shell-layout--set-spacing (t integer) null)
(defun desktop-shell-layout--set-spacing (box spacing)
  "Set BOX's GTK child spacing to SPACING."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_box_set_spacing")
   ()
   :pointer (gobject:object-pointer box)
   :int spacing
   :void)
  nil)

(-> desktop-shell-layout--sync-chat-toggle (desktop-shell-layout) null)
(defun desktop-shell-layout--sync-chat-toggle (layout)
  "Name LAYOUT's chat toggle after its conversation visibility."
  (let ((toggle      (desktop-shell-layout-chat-toggle layout))
        (conversation (desktop-shell-layout-conversation layout)))
    (when toggle
      (setf (gtk:button-label (desktop-widget-as toggle "Button"))
            (if (and conversation (gtk:widget-visible-p conversation))
                "Hide chat"
                "Show chat"))))
  nil)

(-> desktop-shell-layout-apply (desktop-shell-layout integer) null)
(defun desktop-shell-layout-apply (layout width)
  "Apply LAYOUT's policy to WIDTH and synchronize its single-owner geometry."
  (setf (desktop-shell-layout-width layout) width)
  (let ((focused-p (desktop-shell-layout-focused-p layout)))
    (destructuring-bind
        (mode gutter activity-gutter orientation spacing conversation-width)
        (desktop-shell-layout-policy width focused-p)
      (declare (ignore mode conversation-width))
      (let ((residual (max 0 (- activity-gutter gutter))))
        (dolist (widget (list (desktop-shell-layout-header layout)
                              (desktop-shell-layout-pages layout)))
          (when widget
            (setf (gtk:widget-margin-start widget) gutter
                  (gtk:widget-margin-end widget) gutter)))
        (let ((activity-scroll (desktop-shell-layout-activity-scroll layout)))
          (when activity-scroll
            (setf (gtk:widget-margin-start activity-scroll) residual
                  (gtk:widget-margin-end activity-scroll) residual))))
      (let ((chat-page (desktop-shell-layout-chat-page layout)))
        (when chat-page
          (desktop-shell-layout--set-orientation chat-page orientation)
          (desktop-shell-layout--set-spacing chat-page spacing)))
      (let ((stage (desktop-shell-layout-companion-stage layout)))
        (when stage
          (setf (gtk:widget-size-request stage)
                (list +desktop-shell-companion-width+ -1)
                (gtk:widget-hexpand-p stage) nil
                (gtk:widget-halign stage) gtk:+align-center+
                (gtk:widget-visible-p stage) (not focused-p))))
      (let ((conversation (desktop-shell-layout-conversation layout)))
        (when conversation
          (setf (gtk:widget-hexpand-p conversation) t
                (gtk:widget-vexpand-p conversation) t
                (gtk:widget-margin-start conversation) 0
                (gtk:widget-margin-end conversation) 0)
          (if focused-p
              (gtk:widget-add-css-class conversation "chat-focused")
              (gtk:widget-remove-css-class conversation "chat-focused"))))
      (let ((focus (desktop-shell-layout-focus-button layout)))
        (when focus
          (setf (gtk:button-label (desktop-widget-as focus "Button"))
                (if focused-p "Show avatar" "Focus chat"))))
      (desktop-shell-layout--sync-chat-toggle layout)))
  nil)

(-> desktop-shell-layout-set-focused (desktop-shell-layout boolean) null)
(defun desktop-shell-layout-set-focused (layout focused-p)
  "Set LAYOUT's focus state, revealing the conversation when entering focus."
  (setf (desktop-shell-layout-focused-p layout) (not (null focused-p)))
  (let ((conversation (desktop-shell-layout-conversation layout)))
    (when (and focused-p conversation)
      (setf (gtk:widget-visible-p conversation) t)))
  (desktop-shell-layout-apply layout (desktop-shell-layout-width layout))
  nil)

(-> desktop-shell-layout-toggle-conversation (desktop-shell-layout) null)
(defun desktop-shell-layout-toggle-conversation (layout)
  "Show or hide LAYOUT's conversation without changing the window size."
  (let ((conversation (desktop-shell-layout-conversation layout)))
    (when conversation
      (setf (gtk:widget-visible-p conversation)
            (not (gtk:widget-visible-p conversation))))
    (desktop-shell-layout--sync-chat-toggle layout))
  nil)

(-> desktop-shell-layout-compact-window (desktop-shell-layout) null)
(defun desktop-shell-layout-compact-window (layout)
  "Leave fullscreen or maximized mode and restore the companion window size."
  (let* ((root        (desktop-shell-layout-root layout))
         (window      (and root
                           (desktop-widget-as (gtk:widget-root root) "Window")))
         (conversation (desktop-shell-layout-conversation layout))
         (activity     (desktop-shell-layout-activity-page layout))
         (expanded-p  (or (and conversation (gtk:widget-visible-p conversation))
                          (and activity (gtk:widget-visible-p activity)))))
    (when window
      (gtk:window-unfullscreen window)
      (gtk:window-unmaximize window)
      (setf (gtk:window-default-size window)
            (if expanded-p '(760 860) '(440 500)))))
  nil)

(-> desktop-shell-layout-disconnect (desktop-shell-layout) null)
(defun desktop-shell-layout-disconnect (layout)
  "Disconnect LAYOUT's probe and root handlers when they are still connected."
  (let ((probe         (desktop-shell-layout-probe layout))
        (probe-handler (desktop-shell-layout-probe-handler layout)))
    (when (and probe probe-handler
               (gobject:signal-handler-is-connected probe probe-handler))
      (gobject:signal-handler-disconnect probe probe-handler)))
  (setf (desktop-shell-layout-probe-handler layout) nil)
  (let ((root         (desktop-shell-layout-root layout))
        (root-handler (desktop-shell-layout-root-handler layout)))
    (when (and root root-handler
               (gobject:signal-handler-is-connected root root-handler))
      (gobject:signal-handler-disconnect root root-handler)))
  (setf (desktop-shell-layout-root-handler layout) nil)
  nil)

(-> desktop-shell-layout--report-error (condition) null)
(defun desktop-shell-layout--report-error (condition)
  "Report a layout callback failure without tearing the callback down."
  (warn "Autolith desktop layout failed: ~A" condition)
  nil)

(-> desktop-shell-layout-create
    (&key (:root t) (:header t) (:pages t) (:chat-page t)
          (:activity-page t) (:companion-stage t) (:activity-scroll t)
          (:conversation t) (:focus-button t) (:chat-toggle t))
    desktop-shell-layout)
(defun desktop-shell-layout-create (&key root header pages chat-page
                                         activity-page companion-stage
                                         activity-scroll conversation
                                         focus-button chat-toggle)
  "Create the layout owner over the shell's direct widgets and install its probe."
  (let* ((probe  (gtk:make-drawing-area))
         (layout (%make-desktop-shell-layout
                  :root            root
                  :header          header
                  :pages           pages
                  :chat-page       chat-page
                  :activity-page   activity-page
                  :companion-stage companion-stage
                  :activity-scroll activity-scroll
                  :conversation    conversation
                  :focus-button    focus-button
                  :chat-toggle     chat-toggle
                  :probe           probe)))
    (setf (gtk:widget-name probe) "desktop-width-probe"
          (gtk:drawing-area-content-height probe) 1
          (gtk:widget-hexpand-p probe) t)
    (when root
      (gtk:box-prepend root probe)
      (setf (desktop-shell-layout-probe-handler layout)
            (gtk:connect probe "resize"
                         (lambda (area width height)
                           (declare (ignore area height))
                           (handler-case
                               (desktop-shell-layout-apply layout width)
                             (error (condition)
                               (desktop-shell-layout--report-error condition)))))
            (desktop-shell-layout-root-handler layout)
            (gtk:connect root "unrealize"
                         (lambda (widget)
                           (declare (ignore widget))
                           (desktop-shell-layout-disconnect layout)))))
    (when chat-toggle
      (gtk:connect chat-toggle "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (handler-case
                         (desktop-shell-layout-toggle-conversation layout)
                       (error (condition)
                         (desktop-shell-layout--report-error condition))))))
    (when focus-button
      (gtk:connect focus-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (handler-case
                         (desktop-shell-layout-set-focused
                          layout
                          (not (desktop-shell-layout-focused-p layout)))
                       (error (condition)
                         (desktop-shell-layout--report-error condition))))))
    (when header
      (let ((button (gtk:make-button :label "Compact")))
        (setf (gtk:widget-name button) "desktop-compact-window"
              (gtk:widget-tooltip-text button)
              "Leave fullscreen or maximized mode and restore a compact window"
              (gtk:widget-valign button) gtk:+align-center+)
        (gtk:connect button "clicked"
                     (lambda (clicked)
                       (declare (ignore clicked))
                       (handler-case
                           (desktop-shell-layout-compact-window layout)
                         (error (condition)
                           (desktop-shell-layout--report-error condition)))))
        (gtk:box-append header button)))
    (desktop-shell-layout-apply layout (if root (gtk:widget-width root) 0))
    layout))
