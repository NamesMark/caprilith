(in-package #:autolith)

;;;; -- Desktop Conversation Composer --

(defparameter +desktop-key-return+ #xFF0D
  "The GTK key value of the main Return key.")

(defparameter +desktop-key-keypad-enter+ #xFF8D
  "The GTK key value of the keypad Enter key.")

(defparameter +desktop-shift-mask+ #x01
  "The GTK modifier mask for Shift.")

(-> desktop-chat-focus-shortcut-p (t t) boolean)
(defun desktop-chat-focus-shortcut-p (key-value modifiers)
  "Recognize Ctrl+L while allowing lock and Shift bits but excluding Alt and Super."
  (let ((mask (logior gdk:+modifier-type-control-mask+
                      gdk:+modifier-type-alt-mask+
                      gdk:+modifier-type-super-mask+
                      gdk:+modifier-type-hyper-mask+
                      gdk:+modifier-type-meta-mask+)))
    (if (and (member key-value '(#x6c #x4c))
             (= (logand (or modifiers 0) mask)
                gdk:+modifier-type-control-mask+))
        t
        nil)))

(defstruct (desktop-conversation-composer
            (:constructor %make-desktop-conversation-composer))
  "The GTK composer surface and its local attachment and submission state."
  text
  buffer
  scroll
  composer-widget
  attachment-widget
  attachment-preview
  attachment-label
  send-button
  capture-button
  remove-attachment-button
  steer-toggle
  key-controller
  focus-controller
  help-widget
  (steer-p nil)
  (attachment
   nil
   :type (option list))
  (capture-pending-p
   nil
   :type boolean)
  (submission
   nil
   :type (option list))
  (submit-function
   (lambda () nil)
   :type function)
  (capture-function
   (lambda () nil)
   :type function)
  (remove-function
   (lambda (capture-id)
     (declare (ignore capture-id))
     nil)
   :type function)
  (steer-function
   (lambda (active-p)
     (declare (ignore active-p))
     nil)
   :type function)
  (focus-function
   (lambda () nil)
   :type function))

(-> desktop-conversation-composer-set-handlers
    (desktop-conversation-composer &key (:submit-function function)
                                   (:capture-function function)
                                   (:remove-function function)
                                   (:steer-function function)
                                   (:focus-function function))
    null)
(defun desktop-conversation-composer-set-handlers
    (component &key submit-function capture-function remove-function
                  steer-function focus-function)
  "Install the view-owned handlers COMPONENT calls for its controls."
  (when submit-function
    (setf (desktop-conversation-composer-submit-function component) submit-function))
  (when capture-function
    (setf (desktop-conversation-composer-capture-function component) capture-function))
  (when remove-function
    (setf (desktop-conversation-composer-remove-function component) remove-function))
  (when steer-function
    (setf (desktop-conversation-composer-steer-function component) steer-function))
  (when focus-function
    (setf (desktop-conversation-composer-focus-function component) focus-function))
  nil)

(-> desktop-conversation-composer-set-attachment
    (desktop-conversation-composer list t)
    null)
(defun desktop-conversation-composer-set-attachment (component capture texture)
  "Install CAPTURE's decoded TEXTURE and exact local pathname as COMPONENT's preview."
  (let ((image (getf capture :pathname)))
    (setf (desktop-conversation-composer-attachment component)
          (list :capture-id (getf capture :capture-id)
                :pathname   image)
          (gtk:picture-paintable
           (desktop-conversation-composer-attachment-preview component))
          texture
          (gtk:label-text
           (desktop-conversation-composer-attachment-label component))
          (format nil "Screenshot: ~A" (file-namestring image))
          (gtk:widget-visible-p
           (desktop-conversation-composer-attachment-widget component))
          t
          (gtk:widget-sensitive-p
           (desktop-conversation-composer-capture-button component))
          nil))
  nil)

(-> desktop-conversation-composer-clear-attachment
    (desktop-conversation-composer)
    null)
(defun desktop-conversation-composer-clear-attachment (component)
  "Hide COMPONENT's preview, leaving any owned capture for its worker to release."
  (setf (gtk:label-text
         (desktop-conversation-composer-attachment-label component))
        ""
        (gtk:picture-paintable
         (desktop-conversation-composer-attachment-preview component))
        nil
        (gtk:widget-visible-p
         (desktop-conversation-composer-attachment-widget component))
        nil
        (gtk:widget-sensitive-p
         (desktop-conversation-composer-capture-button component))
        t
        (gtk:widget-sensitive-p
         (desktop-conversation-composer-remove-attachment-button component))
        t)
  nil)

(-> desktop-conversation-composer-key-pressed
    (desktop-conversation-composer t t)
    boolean)
(defun desktop-conversation-composer-key-pressed (component key-value state)
  "Handle RETURN-like KEY-VALUE with GTK modifier STATE for COMPONENT."
  (cond
    ((not (member key-value (list +desktop-key-return+
                                  +desktop-key-keypad-enter+)))
     nil)
    ((logtest +desktop-shift-mask+ (or state 0))
     (gtk:text-buffer-insert-at-cursor
      (desktop-conversation-composer-buffer component)
      (string #\Newline))
     t)
    (t
     (funcall (desktop-conversation-composer-submit-function component))
     t)))

(-> desktop-conversation-composer-create () desktop-conversation-composer)
(defun desktop-conversation-composer-create ()
  "Construct the composer widgets, controllers, and permanent signal handlers."
  (let* ((text               (gtk:make-text-view))
         (buffer             (gtk:text-view-buffer text))
         (scroll             (gtk:make-scrolled-window))
         (composer-widget    (gtk:make-box :orientation gtk:+orientation-horizontal+
                                           :spacing     6))
         (composer-actions   (gtk:make-box :orientation gtk:+orientation-horizontal+
                                           :spacing     6))
         (capture-button     (gtk:make-button :label "Capture screen"))
         (send-button        (gtk:make-button :label "Send"))
         (attachment-widget  (gtk:make-box :orientation gtk:+orientation-horizontal+
                                           :spacing     6))
         (attachment-preview (gtk:make-picture))
         (attachment-label   (gtk:make-label :str ""))
         (remove-button      (gtk:make-button :label "Remove"))
         (steer-toggle       (gtk:make-check-button :label "Steer busy turn"))
         (help-widget        (gtk:make-label
                              :str "Enter sends · Shift+Enter newline · Ctrl+L message"))
         (key-controller     (gtk:make-event-controller-key))
         (focus-controller   (gtk:make-event-controller-key)))
    (setf (gtk:widget-name text) "desktop-composer"
          (gtk:widget-name scroll) "desktop-composer-scroll"
          (gtk:widget-name send-button) "desktop-send"
          (gtk:widget-name steer-toggle) "desktop-steer-toggle"
          (gtk:widget-name capture-button) "desktop-capture-screen"
          (gtk:widget-name attachment-widget) "desktop-attachment-box"
          (gtk:widget-name attachment-preview) "desktop-attachment-preview"
          (gtk:widget-name remove-button) "desktop-attachment-remove"
          (gtk:widget-name help-widget) "desktop-composer-help"
          (gtk:widget-tooltip-text capture-button)
          "Capture this screen and attach it to your next message"
          (gtk:widget-tooltip-text send-button) "Send message (Enter)"
          (gtk:widget-tooltip-text steer-toggle)
          "Send the next message into the running turn instead of queueing it"
          (gtk:widget-tooltip-text text)
          "Enter sends your message. Shift+Enter inserts a newline. Ctrl+L focuses this field."
          (gtk:widget-hexpand-p scroll) t
          (gtk:widget-size-request scroll) '(-1 70)
          (gtk:scrolled-window-policy scroll)
          (list gtk:+policy-type-never+ gtk:+policy-type-automatic+)
          (gtk:widget-visible-p attachment-widget) nil
          (gtk:widget-size-request attachment-preview) '(120 90)
          (gtk:label-wrap-p help-widget) t
          (gtk:label-xalign help-widget) 0.0
          (gtk:widget-hexpand-p help-widget) t
          (gtk:event-controller-propagation-phase key-controller)
          gtk:+propagation-phase-capture+
          (gtk:event-controller-propagation-phase focus-controller)
          gtk:+propagation-phase-capture+
          (gtk:scrolled-window-child scroll) text)
    (gtk:box-append attachment-widget attachment-preview)
    (gtk:box-append attachment-widget attachment-label)
    (gtk:box-append attachment-widget remove-button)
    (gtk:widget-add-css-class help-widget "dim-label")
    (gtk:box-append composer-widget scroll)
    (gtk:box-append composer-actions capture-button)
    (gtk:box-append composer-actions send-button)
    (gtk:box-append composer-widget composer-actions)
    (let ((component
            (%make-desktop-conversation-composer
             :text                     text
             :buffer                   buffer
             :scroll                   scroll
             :composer-widget          composer-widget
             :attachment-widget        attachment-widget
             :attachment-preview       attachment-preview
             :attachment-label         attachment-label
             :send-button              send-button
             :capture-button           capture-button
             :remove-attachment-button remove-button
             :steer-toggle             steer-toggle
             :key-controller           key-controller
             :focus-controller         focus-controller
             :help-widget              help-widget)))
      (gtk:connect send-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (funcall (desktop-conversation-composer-submit-function
                               component))))
      (gtk:connect capture-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (funcall (desktop-conversation-composer-capture-function
                               component))))
      (gtk:connect remove-button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (let ((attachment
                             (desktop-conversation-composer-attachment component)))
                       (when attachment
                         (funcall (desktop-conversation-composer-remove-function
                                   component)
                                  (getf attachment :capture-id))))))
      (gtk:connect steer-toggle "toggled"
                   (lambda (button)
                     (let ((active-p (gtk:check-button-active-p button)))
                       (setf (desktop-conversation-composer-steer-p component)
                             active-p)
                       (funcall (desktop-conversation-composer-steer-function
                                 component)
                                active-p))))
      (gtk:connect key-controller "key-pressed"
                   (lambda (controller key-value key-code state)
                     (declare (ignore controller key-code))
                     (desktop-conversation-composer-key-pressed
                      component key-value state)))
      (gtk:connect focus-controller "key-pressed"
                   (lambda (controller key-value key-code modifiers)
                     (declare (ignore controller key-code))
                     (handler-case
                         (when (desktop-chat-focus-shortcut-p
                                key-value modifiers)
                           (funcall (desktop-conversation-composer-focus-function
                                     component))
                           t)
                       (error () nil))))
      (gtk:widget-add-controller text key-controller)
      component)))
