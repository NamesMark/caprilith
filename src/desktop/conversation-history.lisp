(in-package #:autolith)

;;;; -- Desktop Conversation History --

(defstruct (desktop-chat-history
            (:constructor %make-desktop-chat-history))
  "A conversation viewport with its own follow, unread and activity state."
  scroll
  content
  list
  adjustment
  widget
  latest-button
  spinner
  changed-handler
  value-handler
  close-handler
  (attached-p nil :type boolean)
  (following-p t :type boolean)
  (unread-p nil :type boolean)
  (updating-p nil :type boolean)
  (change-function nil :type (option function)))

(-> desktop-chat-history--push-end (desktop-chat-history) null)
(defun desktop-chat-history--push-end (history)
  "Move HISTORY to its end without treating the move as manual scrolling."
  (let ((adjustment (desktop-chat-history-adjustment history)))
    (setf (desktop-chat-history-updating-p history) t)
    (unwind-protect
         (setf (gtk:adjustment-value adjustment)
               (coerce
                (max 0 (- (gtk:adjustment-upper adjustment)
                          (gtk:adjustment-page-size adjustment)))
                'double-float))
      (setf (desktop-chat-history-updating-p history) nil)))
  nil)

(-> desktop-chat-history--notify-change (desktop-chat-history) null)
(defun desktop-chat-history--notify-change (history)
  "Tell HISTORY's observer that manual scrolling changed its follow intent."
  (let ((function (desktop-chat-history-change-function history)))
    (when function
      (funcall function)))
  nil)

(-> desktop-chat-history-update-feedback (desktop-chat-history) null)
(defun desktop-chat-history-update-feedback (history)
  "Show HISTORY's own Latest label and unread emphasis without moving it."
  (let* ((following-p (desktop-chat-history-following-p history))
         (button      (desktop-chat-history-latest-button history)))
    (when following-p
      (setf (desktop-chat-history-unread-p history) nil))
    (let ((unread-p (desktop-chat-history-unread-p history)))
      (setf (gtk:button-label button) (if unread-p "New messages" "Latest")
            (gtk:widget-sensitive-p button) (not following-p)
            (gtk:widget-tooltip-text button)
            (if following-p
                "Showing the newest messages"
                "Jump to the newest messages"))
      (if unread-p
          (gtk:widget-add-css-class button "suggested-action")
          (gtk:widget-remove-css-class button "suggested-action"))))
  nil)

(-> desktop-chat-history-set-change-handler
    (desktop-chat-history function) null)
(defun desktop-chat-history-set-change-handler (history function)
  "Install FUNCTION as HISTORY's adjustment-movement observer."
  (setf (desktop-chat-history-change-function history) function)
  nil)

(-> desktop-chat-history-attach (desktop-chat-history) null)
(defun desktop-chat-history-attach (history)
  "Connect HISTORY's own adjustment and root lifecycle signals once."
  (unless (desktop-chat-history-attached-p history)
    (let ((adjustment (desktop-chat-history-adjustment history)))
      (setf (desktop-chat-history-changed-handler history)
            (gtk:connect adjustment "changed"
                         (lambda (changed)
                           (declare (ignore changed))
                           (when (desktop-chat-history-following-p history)
                             (desktop-chat-history--push-end history))))
            (desktop-chat-history-value-handler history)
            (gtk:connect adjustment "value-changed"
                         (lambda (changed)
                           (unless (desktop-chat-history-updating-p history)
                             (let* ((upper      (gtk:adjustment-upper changed))
                                    (page-size  (gtk:adjustment-page-size changed))
                                    (end        (max 0 (- upper page-size))))
                               (setf (desktop-chat-history-following-p history)
                                     (>= (gtk:adjustment-value changed)
                                         (- end 1.0d0))))
                             (desktop-chat-history--notify-change history))))
            (desktop-chat-history-close-handler history)
            (gtk:connect (desktop-chat-history-widget history) "unrealize"
                         (lambda (widget)
                           (declare (ignore widget))
                           (desktop-chat-history-disconnect history))))
      (setf (desktop-chat-history-attached-p history) t)))
  nil)

(-> desktop-chat-history-disconnect (desktop-chat-history) null)
(defun desktop-chat-history-disconnect (history)
  "Release only HISTORY's own adjustment and root lifecycle handlers."
  (let ((adjustment (desktop-chat-history-adjustment history))
        (widget     (desktop-chat-history-widget history)))
    (dolist (handler (list (desktop-chat-history-changed-handler history)
                           (desktop-chat-history-value-handler history)))
      (when (and handler
                 (gobject:signal-handler-is-connected adjustment handler))
        (gobject:signal-handler-disconnect adjustment handler)))
    (let ((handler (desktop-chat-history-close-handler history)))
      (when (and handler
                 (gobject:signal-handler-is-connected widget handler))
        (gobject:signal-handler-disconnect widget handler))))
  (setf (desktop-chat-history-changed-handler history) nil
        (desktop-chat-history-value-handler history) nil
        (desktop-chat-history-close-handler history) nil
        (desktop-chat-history-attached-p history) nil
        (desktop-chat-history-following-p history) t
        (desktop-chat-history-unread-p history) nil
        (desktop-chat-history-updating-p history) nil)
  nil)

(-> desktop-chat-history-reset (desktop-chat-history) null)
(defun desktop-chat-history-reset (history)
  "Clear follow and unread intent and reconnect exactly one handler set."
  (desktop-chat-history-disconnect history)
  (desktop-chat-history-update-feedback history)
  (desktop-chat-history-attach history)
  nil)

(-> desktop-chat-history-scroll-to-end
    (desktop-chat-history &key (:force boolean)) null)
(defun desktop-chat-history-scroll-to-end (history &key force)
  "Move HISTORY to its end when forced or already following."
  (when (desktop-chat-history-attached-p history)
    (when (or force (desktop-chat-history-following-p history))
      (setf (desktop-chat-history-following-p history) t
            (desktop-chat-history-unread-p history) nil)
      (desktop-chat-history--push-end history)))
  nil)

(-> desktop-chat-history-note-update
    (desktop-chat-history &key (:streaming-p boolean)) null)
(defun desktop-chat-history-note-update (history &key streaming-p)
  "Record STREAMING-P content as unread when HISTORY is paused."
  (declare (ignore streaming-p))
  (when (and (desktop-chat-history-attached-p history)
             (not (desktop-chat-history-following-p history)))
    (setf (desktop-chat-history-unread-p history) t))
  (desktop-chat-history-update-feedback history)
  nil)

(-> desktop-chat-history-set-activity (desktop-chat-history keyword) null)
(defun desktop-chat-history-set-activity (history activity)
  "Show HISTORY's own spinner for ACTIVITY and refresh its Latest feedback."
  (let ((spinner   (desktop-chat-history-spinner history))
        (running-p
          (not (null (member activity
                             '(:connecting :working :replying :stopping))))))
    (setf (gtk:widget-visible-p spinner) running-p)
    (if running-p
        (gtk:spinner-start spinner)
        (gtk:spinner-stop spinner)))
  (desktop-chat-history-update-feedback history)
  nil)

(-> desktop-chat-history-create () desktop-chat-history)
(defun desktop-chat-history-create ()
  "Construct an eager history viewport with its own Latest and spinner controls."
  (let* ((scroll  (gtk:make-scrolled-window))
         (content (gtk:make-box :orientation gtk:+orientation-vertical+
                                :spacing     0))
         (list    (gtk:make-list-box))
         (spinner (gtk:make-spinner))
         (latest  (gtk:make-button :label "Latest"))
         (history (%make-desktop-chat-history
                   :scroll        scroll
                   :content       content
                   :list          list
                   :adjustment    (gtk:scrolled-window-vadjustment scroll)
                   :widget        scroll
                   :latest-button latest
                   :spinner       spinner)))
    (setf (gtk:widget-name scroll) "desktop-history-scroll"
          (gtk:widget-name list) "desktop-history-list"
          (gtk:widget-name spinner) "desktop-chat-spinner"
          (gtk:widget-name latest) "desktop-latest-button"
          (gtk:widget-vexpand-p scroll) t
          (gtk:widget-hexpand-p scroll) t
          (gtk:widget-size-request spinner) '(16 16)
          (gtk:widget-valign spinner) gtk:+align-center+
          (gtk:widget-tooltip-text spinner) "Agent activity"
          (gtk:widget-visible-p spinner) nil
          (gtk:widget-tooltip-text latest)
          "Jump to the newest messages"
          (gtk:widget-valign latest) gtk:+align-center+
          (gtk:scrolled-window-child scroll) content)
    (gtk:box-append content list)
    (gtk:connect latest "clicked"
                 (lambda (button)
                   (declare (ignore button))
                   (desktop-chat-history-scroll-to-end history :force t)
                   (desktop-chat-history-update-feedback history)))
    (desktop-chat-history-update-feedback history)
    history))
