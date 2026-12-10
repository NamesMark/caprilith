(in-package #:autolith)

;;;; -- Desktop Conversation View Tests --

(defvar *desktop-conversation-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(-> desktop-conversation-tests--subscription (&key (:snapshot list)) desktop-subscription)
(defun desktop-conversation-tests--subscription (&key (snapshot nil))
  "Return a desktop subscription whose projection carries SNAPSHOT."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (append (list :sequence 0)
                                      (copy-list snapshot)))
    (desktop-subscription-create nil projection :identifier "test-channel")))

(-> desktop-conversation-tests--make-view
    (desktop-subscription &key (:worker-function function)) desktop-conversation-view)
(defun desktop-conversation-tests--make-view
    (subscription &key (worker-function (lambda (function) (funcall function))))
  "Create a conversation view on the GTK thread with a deterministic worker."
  (let ((view (desktop-conversation-view-create subscription)))
    (setf (desktop-conversation-view-worker-function view) worker-function)
    view))

(-> desktop-conversation-tests--with-view
    (desktop-subscription function &key (:worker-function function)) null)
(defun desktop-conversation-tests--with-view (subscription function &key worker-function)
  "Run FUNCTION with a view during one presented-smoke window activation."
  (let ((failure nil))
    (setf *desktop-conversation-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function
                           (desktop-conversation-tests--make-view
                            subscription :worker-function
                            (or worker-function
                                (lambda (worker) (funcall worker)))))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-conversation-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-conversation-tests--with-composer (function) null)
(defun desktop-conversation-tests--with-composer (function)
  "Run FUNCTION with a composer component created without a conversation view."
  (let ((failure nil))
    (setf *desktop-conversation-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function (desktop-conversation-composer-create))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-conversation-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-conversation-tests--with-histories (function) null)
(defun desktop-conversation-tests--with-histories (function)
  "Run FUNCTION with two independently owned history components on the GTK thread."
  (let ((failure nil))
    (setf *desktop-conversation-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function
                           (desktop-chat-history-create)
                           (desktop-chat-history-create))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-conversation-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(-> desktop-conversation-tests--record-submit (cons) function)
(defun desktop-conversation-tests--record-submit (calls)
  "Return a desktop-subscription-submit replacement that records into CALLS' cell."
  (lambda (subscription text &key source steer-p submission-id)
    (declare (ignore subscription steer-p))
    (push (list :text text :source source :submission-id submission-id) (first calls))
    submission-id))

(-> desktop-conversation-tests--check (t string) null)
(defun desktop-conversation-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-conversation-tests-checks*)
  nil)

(-> desktop-conversation-tests--emit-key
    (t &key (:key-value integer) (:key-code integer) (:state integer)) boolean)
(defun desktop-conversation-tests--emit-key
    (controller &key key-value key-code state)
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

(-> desktop-conversation-tests--click (t) null)
(defun desktop-conversation-tests--click (button)
  "Emit BUTTON's clicked signal through GTK."
  (cffi:foreign-funcall-pointer-varargs
   (cffi:foreign-symbol-pointer "g_signal_emit_by_name")
   ()
   (:pointer (gobject:object-pointer button) :string "clicked"))
  nil)

(-> desktop-conversation-tests--gtk-getter-boolean (t string) boolean)
(defun desktop-conversation-tests--gtk-getter-boolean (widget function)
  "Call WIDGET's boolean C getter FUNCTION."
  (cffi:foreign-funcall-pointer (cffi:foreign-symbol-pointer function)
                                ()
                                :pointer (gobject:object-pointer widget)
                                :boolean))

(-> desktop-conversation-tests--gtk-getter-integer (t string) integer)
(defun desktop-conversation-tests--gtk-getter-integer (widget function)
  "Call WIDGET's integer C getter FUNCTION."
  (cffi:foreign-funcall-pointer (cffi:foreign-symbol-pointer function)
                                ()
                                :pointer (gobject:object-pointer widget)
                                :int))

(-> desktop-conversation-tests--gtk-getter-double (t string) double-float)
(defun desktop-conversation-tests--gtk-getter-double (widget function)
  "Call WIDGET's double C getter FUNCTION."
  (cffi:foreign-funcall-pointer (cffi:foreign-symbol-pointer function)
                                ()
                                :pointer (gobject:object-pointer widget)
                                :double))

(-> desktop-conversation-tests--button-label (t) (option string))
(defun desktop-conversation-tests--button-label (button)
  "Return BUTTON's visible label text."
  (cffi:foreign-funcall-pointer
   (cffi:foreign-symbol-pointer "gtk_button_get_label")
   ()
   :pointer (gobject:object-pointer button)
   :string))

(-> desktop-conversation-tests--same-widget-p (t t) boolean)
(defun desktop-conversation-tests--same-widget-p (left right)
  "Return whether LEFT and RIGHT wrap the same GTK object."
  (and left right
       (sb-sys:sap= (gobject:object-pointer left)
                    (gobject:object-pointer right))))

(-> desktop-conversation-tests--handler-connected-p (t t) boolean)
(defun desktop-conversation-tests--handler-connected-p (object handler)
  "Return whether HANDLER is still connected to OBJECT."
  (and handler
       (gobject:signal-handler-is-connected object handler)))

(-> desktop-conversation-tests--history-row-count (desktop-conversation-view) integer)
(defun desktop-conversation-tests--history-row-count (view)
  "Return how many history rows VIEW currently shows."
  (let ((history (desktop-chat-history-list
                  (desktop-conversation-view-history view))))
    (loop for index from 0
          while (gtk:list-box-get-row-at-index history index)
          count t)))

(-> desktop-conversation-tests--adjustment (desktop-conversation-view) t)
(defun desktop-conversation-tests--adjustment (view)
  "Return VIEW's history vertical adjustment."
  (desktop-chat-history-adjustment (desktop-conversation-view-history view)))

(-> desktop-conversation-tests--history-message-row (t integer) t)
(defun desktop-conversation-tests--history-message-row (history index)
  "Return HISTORY's named message row at INDEX, unwrapping its list-box row."
  (let* ((row (gtk:list-box-get-row-at-index history index))
         (box (and row
                   (if (equal "desktop-message-row" (gtk:widget-name row))
                       row
                       (gtk:widget-first-child row)))))
    (and box (equal "desktop-message-row" (gtk:widget-name box)) box)))

(-> desktop-conversation-tests--history-label (t integer) t)
(defun desktop-conversation-tests--history-label (history index)
  "Return the message label inside HISTORY's row at INDEX."
  (let ((row (desktop-conversation-tests--history-message-row history index)))
    (and row (gtk:widget-first-child row))))

(-> desktop-conversation-tests--descendants (t) list)
(defun desktop-conversation-tests--descendants (widget)
  "Return WIDGET and every widget below it, depth first."
  (cons widget
        (loop for child = (gtk:widget-first-child widget)
                then (gtk:widget-next-sibling child)
              while child
              append (desktop-conversation-tests--descendants child))))

(-> desktop-conversation-tests--labels (t string) list)
(defun desktop-conversation-tests--labels (widget name)
  "Return every label named NAME below WIDGET."
  (loop for candidate in (desktop-conversation-tests--descendants widget)
        when (equal name (gtk:widget-name candidate))
          collect (desktop-widget-as candidate "Label")))

(-> desktop-conversation-tests--label-text (t) (option string))
(defun desktop-conversation-tests--label-text (widget)
  "Return the displayed text of WIDGET's first plain or paragraph label."
  (let ((label (or (first (desktop-conversation-tests--labels
                           widget "desktop-chat-plain"))
                   (first (desktop-conversation-tests--labels
                           widget "desktop-chat-paragraph")))))
    (and label (gtk:label-text label))))

(-> test-desktop-composer-component () null)
(defun test-desktop-composer-component ()
  "A composer component owns its widgets and installed handlers without a view."
  (let ((submits  0)
        (captures 0)
        (removes  nil)
        (steers   nil)
        (focuses  0))
    (desktop-conversation-tests--with-composer
     (lambda (composer)
       (desktop-conversation-composer-set-handlers
        composer
        :submit-function  (lambda () (incf submits))
        :capture-function (lambda () (incf captures))
        :remove-function  (lambda (capture-id) (push capture-id removes))
        :steer-function   (lambda (active-p) (push active-p steers))
        :focus-function   (lambda () (incf focuses)))
       (let ((text              (desktop-conversation-composer-text composer))
             (buffer            (desktop-conversation-composer-buffer composer))
             (scroll            (desktop-conversation-composer-scroll composer))
             (send-button       (desktop-conversation-composer-send-button composer))
             (capture-button    (desktop-conversation-composer-capture-button composer))
             (remove-button     (desktop-conversation-composer-remove-attachment-button composer))
             (steer-toggle      (desktop-conversation-composer-steer-toggle composer))
             (attachment-widget (desktop-conversation-composer-attachment-widget composer))
             (preview           (desktop-conversation-composer-attachment-preview composer))
             (attachment-label  (desktop-conversation-composer-attachment-label composer))
             (composer-widget   (desktop-conversation-composer-composer-widget composer))
             (help-widget       (desktop-conversation-composer-help-widget composer))
             (key-controller    (desktop-conversation-composer-key-controller composer))
             (focus-controller  (desktop-conversation-composer-focus-controller composer)))
         (desktop-conversation-tests--check
          (and text buffer scroll send-button capture-button remove-button
               steer-toggle attachment-widget preview attachment-label
               composer-widget help-widget key-controller focus-controller)
          "the component directly owns every composer widget")
         (desktop-conversation-tests--check
          (and (not (desktop-conversation-composer-capture-pending-p composer))
               (null (desktop-conversation-composer-submission composer)))
          "a new component has no pending capture or submission")
         (setf (gtk:text-buffer-text buffer) "hello")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--emit-key
           key-controller :key-value +desktop-key-return+ :key-code 0 :state 0)
          "Enter is consumed by the component key controller")
         (desktop-conversation-tests--check
          (eql 1 submits)
          "Enter invokes only the submit handler")
         (desktop-conversation-tests--check
          (and (zerop captures) (null removes) (null steers) (zerop focuses))
          "Enter invokes no other installed handler")
         (setf (gtk:text-buffer-text buffer) "hi")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--emit-key
           key-controller :key-value +desktop-key-return+ :key-code 0
           :state +desktop-shift-mask+)
          "Shift+Enter is consumed by the component key controller")
         (desktop-conversation-tests--check
          (equal (format nil "hi~%") (gtk:text-buffer-text buffer))
          "Shift+Enter inserts one newline")
         (desktop-conversation-tests--check
          (eql 1 submits)
          "Shift+Enter submits nothing")
         (desktop-conversation-tests--click send-button)
         (desktop-conversation-tests--check
          (eql 2 submits)
          "Send invokes only the submit handler")
         (desktop-conversation-tests--check
          (and (zerop captures) (null removes) (null steers) (zerop focuses))
          "Send invokes no other installed handler")
         (setf (gtk:check-button-active-p steer-toggle) t)
         (desktop-conversation-tests--check
          (equal '(t) steers)
          "Steer reports its active boolean")
         (setf (gtk:check-button-active-p steer-toggle) nil)
         (desktop-conversation-tests--check
          (equal '(nil t) steers)
          "Steer reports its cleared boolean")
         (let ((fixture (list :capture-id "fixture" :pathname "fixture.png")))
           (desktop-conversation-composer-set-attachment composer fixture nil)
           (desktop-conversation-tests--check
            (equal fixture (desktop-conversation-composer-attachment composer))
            "Set attachment records the synthetic capture")
           (desktop-conversation-tests--check
            (gtk:widget-visible-p attachment-widget)
            "Set attachment shows the preview")
           (desktop-conversation-tests--check
            (search "fixture.png" (gtk:label-text attachment-label))
            "Set attachment names the captured file")
           (desktop-conversation-tests--check
            (not (gtk:widget-sensitive-p capture-button))
            "Set attachment disables Capture")
           (desktop-conversation-tests--click remove-button)
           (desktop-conversation-tests--check
            (equal '("fixture") removes)
            "Remove invokes the remove handler once with the capture id"))
         (desktop-conversation-composer-clear-attachment composer)
         (desktop-conversation-tests--check
          (not (gtk:widget-visible-p attachment-widget))
          "Clear attachment hides the preview")
         (desktop-conversation-tests--check
          (equal "" (gtk:label-text attachment-label))
          "Clear attachment empties the file label")
         (desktop-conversation-tests--check
          (null (gtk:picture-paintable preview))
          "Clear attachment empties the preview paintable")
         (desktop-conversation-tests--check
          (and (gtk:widget-sensitive-p capture-button)
               (gtk:widget-sensitive-p remove-button))
          "Clear attachment restores Capture and Remove sensitivity")
         (desktop-conversation-tests--check
          (equal "Enter sends · Shift+Enter newline · Ctrl+L message"
                 (gtk:label-text help-widget))
          "The component help names the exact discoverable keys")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--emit-key
           focus-controller :key-value #x6c :key-code 0
           :state gdk:+modifier-type-control-mask+)
          "Ctrl+L is consumed by the component focus controller")
         (desktop-conversation-tests--check
          (eql 1 focuses)
          "Ctrl+L invokes only the focus handler")
         (desktop-conversation-tests--check
          (and (eql 2 submits) (zerop captures)
               (equal '("fixture") removes) (equal '(nil t) steers))
          "Ctrl+L leaves every other handler alone"))))
    nil))

(-> test-desktop-chat-history-component () null)
(defun test-desktop-chat-history-component ()
  "Two independently owned histories keep follow, unread, feedback and spinner state apart."
  (desktop-conversation-tests--with-histories
   (lambda (first-history second-history)
     (unwind-protect
          (let* ((first-scroll      (desktop-chat-history-scroll first-history))
                 (second-scroll     (desktop-chat-history-scroll second-history))
                 (first-list        (desktop-chat-history-list first-history))
                 (second-list       (desktop-chat-history-list second-history))
                 (first-adjustment  (desktop-chat-history-adjustment first-history))
                 (second-adjustment (desktop-chat-history-adjustment second-history))
                 (first-button      (desktop-chat-history-latest-button first-history))
                 (second-button     (desktop-chat-history-latest-button second-history))
                 (first-spinner     (desktop-chat-history-spinner first-history))
                 (second-spinner    (desktop-chat-history-spinner second-history))
                 (first-widget      (desktop-chat-history-widget first-history))
                 (second-widget     (desktop-chat-history-widget second-history)))
            (desktop-conversation-tests--check
             (and first-scroll second-scroll first-list second-list
                  first-adjustment second-adjustment first-button second-button
                  first-spinner second-spinner first-widget second-widget)
             "each history directly owns its scroll, list, adjustment, Latest, spinner, and root")
            (desktop-conversation-tests--check
             (and (not (eq first-scroll second-scroll))
                  (not (eq first-list second-list))
                  (not (eq first-adjustment second-adjustment))
                  (not (desktop-conversation-tests--same-widget-p
                        first-button second-button))
                  (not (desktop-conversation-tests--same-widget-p
                        first-spinner second-spinner))
                  (not (desktop-conversation-tests--same-widget-p
                        first-widget second-widget)))
             "two histories own distinct widgets and follow state")
            (desktop-conversation-tests--check
             (and (equal "desktop-latest-button" (gtk:widget-name first-button))
                  (equal "desktop-chat-spinner" (gtk:widget-name first-spinner)))
             "each history keeps the established Latest and spinner names")
            (desktop-conversation-tests--check
             (and (not (gtk:widget-visible-p first-spinner))
                  (not (gtk:widget-visible-p second-spinner)))
             "history spinners start hidden")
            (setf (gtk:adjustment-page-size first-adjustment) 100.0d0
                  (gtk:adjustment-upper first-adjustment) 400.0d0
                  (gtk:adjustment-page-size second-adjustment) 100.0d0
                  (gtk:adjustment-upper second-adjustment) 400.0d0)
            (desktop-chat-history-attach first-history)
            (desktop-chat-history-attach second-history)
            (desktop-conversation-tests--check
             (and (desktop-conversation-tests--handler-connected-p
                   first-adjustment
                   (desktop-chat-history-changed-handler first-history))
                  (desktop-conversation-tests--handler-connected-p
                   first-adjustment
                   (desktop-chat-history-value-handler first-history))
                  (desktop-conversation-tests--handler-connected-p
                   first-widget
                   (desktop-chat-history-close-handler first-history)))
             "attach installs exactly one connected handler set")
            (desktop-chat-history-scroll-to-end first-history :force t)
            (desktop-chat-history-scroll-to-end second-history :force t)
            (desktop-conversation-tests--check
             (and (desktop-chat-history-following-p first-history)
                  (desktop-chat-history-following-p second-history))
             "both attached histories follow their history")
            (desktop-conversation-tests--check
             (and (= 300.0d0 (gtk:adjustment-value first-adjustment))
                  (= 300.0d0 (gtk:adjustment-value second-adjustment)))
             "identical geometry puts both histories at the same end")
            (setf (gtk:adjustment-value second-adjustment) 299.0d0)
            (desktop-conversation-tests--check
             (desktop-chat-history-following-p second-history)
             "one unit from the end still counts as following")
            (setf (gtk:adjustment-value second-adjustment) 298.0d0)
            (desktop-conversation-tests--check
             (not (desktop-chat-history-following-p second-history))
             "more than one unit from the end pauses following")
            (desktop-chat-history-scroll-to-end second-history :force t)
            (let ((first-notifications  0)
                  (second-notifications 0))
              (desktop-chat-history-set-change-handler
               first-history
               (lambda ()
                 (incf first-notifications)))
              (desktop-chat-history-set-change-handler
               second-history
               (lambda ()
                 (incf second-notifications)))
              (setf first-notifications  0
                    second-notifications 0)
              (setf (gtk:adjustment-value first-adjustment) 0.0d0)
              (desktop-conversation-tests--check
               (and (not (desktop-chat-history-following-p first-history))
                    (desktop-chat-history-following-p second-history))
               "scrolling only the first history pauses only its following")
              (desktop-conversation-tests--check
               (and (plusp first-notifications)
                    (zerop second-notifications))
               "only the moved history notifies its change handler")
              (desktop-chat-history-note-update first-history :streaming-p t)
              (desktop-chat-history-note-update second-history :streaming-p t)
              (desktop-conversation-tests--check
               (and (desktop-chat-history-unread-p first-history)
                    (not (desktop-chat-history-unread-p second-history)))
               "a paused history alone records streaming unread state")
              (desktop-conversation-tests--check
               (and (equal "New messages"
                           (desktop-conversation-tests--button-label first-button))
                    (equal "Latest"
                           (desktop-conversation-tests--button-label second-button)))
               "only the paused history suggests New messages")
              (desktop-conversation-tests--check
               (and (member "suggested-action"
                            (gtk:widget-css-classes first-button)
                            :test #'equal)
                    (not (member "suggested-action"
                                 (gtk:widget-css-classes second-button)
                                 :test #'equal)))
               "only the paused history marks Latest as suggested")
              (desktop-conversation-tests--check
               (and (gtk:widget-sensitive-p first-button)
                    (not (gtk:widget-sensitive-p second-button)))
               "Latest is sensitive only while its own history is paused"))
            (desktop-conversation-tests--click
             (desktop-chat-history-latest-button first-history))
            (desktop-conversation-tests--check
             (and (= 300.0d0 (gtk:adjustment-value first-adjustment))
                  (desktop-chat-history-following-p first-history)
                  (not (desktop-chat-history-unread-p first-history)))
             "Latest forces the first history to its end and clears unread")
            (desktop-conversation-tests--check
             (and (equal "Latest"
                         (desktop-conversation-tests--button-label first-button))
                  (not (member "suggested-action"
                               (gtk:widget-css-classes first-button)
                               :test #'equal)))
             "Latest restores the ordinary first feedback")
            (desktop-conversation-tests--check
             (and (= 300.0d0 (gtk:adjustment-value second-adjustment))
                  (desktop-chat-history-following-p second-history)
                  (not (desktop-chat-history-unread-p second-history))
                  (equal "Latest"
                         (desktop-conversation-tests--button-label second-button)))
             "Latest leaves the second history alone")
            (let ((first-starts  0)
                  (first-stops   0)
                  (second-starts 0)
                  (second-stops  0)
                  (start         (symbol-function 'gtk:spinner-start))
                  (stop          (symbol-function 'gtk:spinner-stop)))
              (test-call-with-function-replacements
               (list
                (list 'gtk:spinner-start
                      (lambda (spinner)
                        (when (desktop-conversation-tests--same-widget-p
                               spinner first-spinner)
                          (incf first-starts))
                        (when (desktop-conversation-tests--same-widget-p
                               spinner second-spinner)
                          (incf second-starts))
                        (funcall start spinner)))
                (list 'gtk:spinner-stop
                      (lambda (spinner)
                        (when (desktop-conversation-tests--same-widget-p
                               spinner first-spinner)
                          (incf first-stops))
                        (when (desktop-conversation-tests--same-widget-p
                               spinner second-spinner)
                          (incf second-stops))
                        (funcall stop spinner))))
               (lambda ()
                 (desktop-chat-history-set-activity first-history :working)
                 (desktop-chat-history-set-activity second-history :working)
                 (desktop-conversation-tests--check
                  (and (gtk:widget-visible-p first-spinner)
                       (gtk:widget-visible-p second-spinner))
                  "working activity shows each history spinner")
                 (desktop-conversation-tests--check
                  (and (plusp first-starts)
                       (plusp second-starts))
                  "working activity starts each history spinner")
                 (setf first-starts  0
                       first-stops   0
                       second-starts 0
                       second-stops  0)
                 (desktop-chat-history-set-activity first-history :ready)
                 (desktop-conversation-tests--check
                  (and (not (gtk:widget-visible-p first-spinner))
                       (gtk:widget-visible-p second-spinner))
                  "ready activity hides only its own spinner")
                 (desktop-conversation-tests--check
                  (and (plusp first-stops)
                       (zerop second-stops))
                  "ready activity stops only its own spinner")
                 (setf first-starts  0
                       first-stops   0
                       second-starts 0
                       second-stops  0)
                 (desktop-chat-history-set-activity second-history :ready)
                 (desktop-conversation-tests--check
                  (and (not (gtk:widget-visible-p second-spinner))
                       (plusp second-stops)
                       (zerop first-stops))
                  "the second history stops independently"))))
            (setf (gtk:adjustment-value first-adjustment) 0.0d0)
            (desktop-chat-history-note-update first-history :streaming-p t)
            (desktop-conversation-tests--check
             (desktop-chat-history-unread-p first-history)
             "the first history can become unread again")
            (let ((old-changed (desktop-chat-history-changed-handler first-history))
                  (old-value   (desktop-chat-history-value-handler first-history))
                  (old-close   (desktop-chat-history-close-handler first-history))
                  (second-changed
                    (desktop-chat-history-changed-handler second-history))
                  (second-value
                    (desktop-chat-history-value-handler second-history))
                  (second-close
                    (desktop-chat-history-close-handler second-history)))
              (desktop-chat-history-disconnect first-history)
              (desktop-conversation-tests--check
               (and (not (desktop-conversation-tests--handler-connected-p
                          first-adjustment old-changed))
                    (not (desktop-conversation-tests--handler-connected-p
                          first-adjustment old-value))
                    (not (desktop-conversation-tests--handler-connected-p
                          first-widget old-close)))
               "disconnect releases the first history's adjustment and root handlers")
              (desktop-conversation-tests--check
               (and (desktop-conversation-tests--handler-connected-p
                     second-adjustment second-changed)
                    (desktop-conversation-tests--handler-connected-p
                     second-adjustment second-value)
                    (desktop-conversation-tests--handler-connected-p
                     second-widget second-close))
               "disconnect leaves the second history's handlers connected")
              (setf (gtk:adjustment-upper first-adjustment)  600.0d0
                    (gtk:adjustment-upper second-adjustment) 600.0d0)
              (desktop-conversation-tests--check
               (= 0.0d0 (gtk:adjustment-value first-adjustment))
               "a disconnected history no longer follows geometry")
              (desktop-conversation-tests--check
               (= 500.0d0 (gtk:adjustment-value second-adjustment))
               "the connected history still follows geometry")
              (let ((signals nil)
                    (connect (symbol-function 'gtk:connect)))
                (test-call-with-function-replacements
                 (list
                  (list 'gtk:connect
                        (lambda (object signal function &rest arguments)
                          (when (or (desktop-conversation-tests--same-widget-p
                                     object first-adjustment)
                                    (desktop-conversation-tests--same-widget-p
                                     object first-widget))
                            (push signal signals))
                          (apply connect object signal function arguments))))
                 (lambda ()
                   (desktop-chat-history-reset first-history)))
                (desktop-conversation-tests--check
                 (and (= 1 (count "changed" signals :test #'equal))
                      (= 1 (count "value-changed" signals :test #'equal))
                      (= 1 (count "unrealize" signals :test #'equal)))
                 "reset installs exactly one changed/value/close handler set"))
              (desktop-conversation-tests--check
               (and (desktop-chat-history-following-p first-history)
                    (not (desktop-chat-history-unread-p first-history)))
               "reset restores following and clears unread")
              (let ((new-changed (desktop-chat-history-changed-handler first-history))
                    (new-value   (desktop-chat-history-value-handler first-history))
                    (new-close   (desktop-chat-history-close-handler first-history)))
                (desktop-conversation-tests--check
                 (and (desktop-conversation-tests--handler-connected-p
                       first-adjustment new-changed)
                      (desktop-conversation-tests--handler-connected-p
                       first-adjustment new-value)
                      (desktop-conversation-tests--handler-connected-p
                       first-widget new-close)
                      (not (eql old-changed new-changed))
                      (not (eql old-value new-value))
                      (not (eql old-close new-close)))
                 "reset installs one fresh connected handler set")
                (let ((new-connects 0)
                      (connect      (symbol-function 'gtk:connect)))
                  (test-call-with-function-replacements
                   (list
                    (list 'gtk:connect
                          (lambda (object signal function &rest arguments)
                            (when (or (desktop-conversation-tests--same-widget-p
                                       object first-adjustment)
                                      (desktop-conversation-tests--same-widget-p
                                       object first-widget))
                              (incf new-connects))
                            (apply connect object signal function arguments))))
                   (lambda ()
                     (desktop-chat-history-attach first-history)))
                  (desktop-conversation-tests--check
                   (zerop new-connects)
                   "reattach installs no additional handlers"))
                (desktop-conversation-tests--check
                 (and (eql new-changed
                           (desktop-chat-history-changed-handler first-history))
                      (eql new-value
                           (desktop-chat-history-value-handler first-history))
                      (eql new-close
                           (desktop-chat-history-close-handler first-history)))
                 "reattach keeps exactly one handler set"))
              (setf (gtk:adjustment-upper first-adjustment) 800.0d0)
              (desktop-conversation-tests--check
               (= 700.0d0 (gtk:adjustment-value first-adjustment))
               "the reset history follows geometry again")
              (desktop-conversation-tests--check
               (= 500.0d0 (gtk:adjustment-value second-adjustment))
               "resetting the first history leaves the second viewport alone")
              (desktop-chat-history-update-feedback first-history)
              (desktop-conversation-tests--check
               (and (equal "Latest"
                           (desktop-conversation-tests--button-label first-button))
                    (not (gtk:widget-sensitive-p first-button)))
               "reset feedback shows Latest as disabled while following")))
       (desktop-chat-history-disconnect first-history)
       (desktop-chat-history-disconnect second-history))))
  nil)

(-> test-desktop-chat-follow-manual-scroll () null)
(defun test-desktop-chat-follow-manual-scroll ()
  "Geometry changes follow at the end; scrolling up pauses; forcing resumes."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "one")
                                  (:sequence 2 :kind :message :id "record:2" :role :assistant :text "two"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history    (desktop-conversation-view-history view))
              (adjustment (desktop-chat-history-adjustment history)))
         (setf (gtk:adjustment-page-size adjustment) 100.0d0
               (gtk:adjustment-upper adjustment) 400.0d0)
         (desktop-chat-history-attach history)
         (desktop-chat-history-scroll-to-end history :force t)
         (desktop-conversation-tests--check
          (desktop-chat-history-following-p history)
          "a fresh view follows its history")
         (desktop-conversation-tests--check
          (= 300.0d0 (gtk:adjustment-value adjustment))
          "a fresh view sits at the history end")
         (setf (gtk:adjustment-upper adjustment) 600.0d0)
         (desktop-conversation-tests--check
          (= 500.0d0 (gtk:adjustment-value adjustment))
          "a geometry change follows to the new end")
         (desktop-conversation-tests--check
          (desktop-chat-history-following-p history)
          "following survives a geometry change")
         (setf (gtk:adjustment-value adjustment) 150.0d0)
         (desktop-conversation-tests--check
          (not (desktop-chat-history-following-p history))
          "scrolling up clears following")
         (setf (gtk:adjustment-upper adjustment) 800.0d0)
         (desktop-conversation-tests--check
          (= 150.0d0 (gtk:adjustment-value adjustment))
          "a paused viewport keeps its position across geometry changes")
         (desktop-chat-history-scroll-to-end history :force t)
         (desktop-conversation-tests--check
          (desktop-chat-history-following-p history)
          "forced Latest scrolling resumes following")
         (desktop-conversation-tests--check
          (= 700.0d0 (gtk:adjustment-value adjustment))
          "forced Latest scrolling reaches the end")
         (desktop-chat-history-disconnect history)))))
  nil)

(-> test-desktop-chat-follow-teardown () null)
(defun test-desktop-chat-follow-teardown ()
  "Teardown releases owned handlers and state but keeps foreign handlers."
  (let ((subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history    (desktop-conversation-view-history view))
              (adjustment (desktop-chat-history-adjustment history))
              (widget     (desktop-chat-history-widget history))
              (changed    (desktop-chat-history-changed-handler history))
              (value      (desktop-chat-history-value-handler history))
              (close      (desktop-chat-history-close-handler history))
              (foreign    (gtk:connect adjustment "changed"
                                       (lambda (changed)
                                         (declare (ignore changed))
                                         nil))))
         (setf (desktop-chat-history-unread-p history) t)
         (desktop-chat-history-disconnect history)
         (desktop-conversation-tests--check
          (not (desktop-conversation-tests--handler-connected-p
                adjustment changed))
          "teardown disconnects the geometry handler")
         (desktop-conversation-tests--check
          (not (desktop-conversation-tests--handler-connected-p
                adjustment value))
          "teardown disconnects the manual-scroll handler")
         (desktop-conversation-tests--check
          (not (desktop-conversation-tests--handler-connected-p widget close))
          "teardown disconnects the close handler")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--handler-connected-p adjustment foreign)
          "teardown leaves foreign handlers alone")
         (desktop-conversation-tests--check
          (and (desktop-chat-history-following-p history)
               (not (desktop-chat-history-unread-p history)))
          "teardown restores following and clears unread")
         (desktop-conversation-tests--check
          (null (desktop-chat-history-changed-handler history))
          "teardown clears the changed handler slot")
         (desktop-conversation-tests--check
          (null (desktop-chat-history-value-handler history))
          "teardown clears the value handler slot")
         (desktop-conversation-tests--check
          (null (desktop-chat-history-close-handler history))
          "teardown clears the close handler slot")
         (gobject:signal-handler-disconnect adjustment foreign)))))
  nil)

(-> test-desktop-chat-activity () null)
(defun test-desktop-chat-activity ()
  "Readable activity maps connection, approval, stop, and turn states."
  (dolist (entry
           (list (cons '(:connection-state :disconnected) :offline)
                 (cons '(:connection-state :connecting) :connecting)
                 (cons '(:connection-state :ready :pending-approval
                         (:id "approval"))
                       :approval)
                 (cons '(:connection-state :ready :status :cancelling) :stopping)
                 (cons '(:connection-state :ready :status :stopping) :stopping)
                 (cons '(:connection-state :ready :status :working
                         :streaming-text "partial")
                       :replying)
                 (cons '(:connection-state :ready :status :working) :working)
                 (cons '(:connection-state :ready) :ready)))
    (test-assert (eq (rest entry) (desktop-chat-activity (first entry)))
                 (format nil "~S classifies as ~S" (first entry) (rest entry))))
  nil)

(-> test-desktop-chat-unread-feedback () null)
(defun test-desktop-chat-unread-feedback ()
  "Paused renders mark unread and Latest clears it without stealing the viewport."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "one"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history    (desktop-conversation-view-history view))
              (projection (desktop-conversation-view-projection view))
              (adjustment (desktop-chat-history-adjustment history))
              (button     (desktop-chat-history-latest-button history)))
         (setf (gtk:adjustment-page-size adjustment) 100.0d0
               (gtk:adjustment-upper adjustment) 400.0d0)
         (desktop-chat-history-attach history)
         (desktop-chat-history-scroll-to-end history :force t)
         (desktop-chat-history-update-feedback history)
         (desktop-conversation-tests--check
          (equal "Latest" (desktop-conversation-tests--button-label button))
          "a following view shows Latest")
         (desktop-conversation-tests--check
          (not (desktop-chat-history-unread-p history))
          "a following view has no unread state")
         (setf (gtk:adjustment-value adjustment) 0.0d0)
         (desktop-conversation-tests--check
          (not (desktop-chat-history-following-p history))
          "an upward move pauses following")
         (desktop-projection-reset
          projection
          (list :sequence 2
                :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "one")
                            (:sequence 2 :kind :message :id "record:2" :role :assistant :text "two"))))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (= 0.0d0 (gtk:adjustment-value adjustment))
          "a paused render does not move the viewport")
         (desktop-conversation-tests--check
          (desktop-chat-history-unread-p history)
          "a paused render marks unread content")
         (desktop-conversation-tests--check
          (equal "New messages" (desktop-conversation-tests--button-label button))
          "a paused view exposes New messages")
         (setf (gtk:adjustment-value adjustment) 120.0d0)
         (desktop-conversation-tests--check
          (not (desktop-chat-history-following-p history))
          "a nonzero upward position pauses following")
         (desktop-projection-reset
          projection
          (list :sequence 3
                :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "one")
                            (:sequence 2 :kind :message :id "record:2" :role :assistant :text "two")
                            (:sequence 3 :kind :message :id "record:3" :role :user :text "paused"))))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (= 120.0d0 (gtk:adjustment-value adjustment))
          "a nonzero paused render keeps its viewport position")
         (desktop-conversation-tests--check
          (desktop-chat-history-unread-p history)
          "a nonzero paused render marks unread content")
         (desktop-conversation-tests--check
          (equal "New messages" (desktop-conversation-tests--button-label button))
          "a nonzero paused view exposes New messages")
         (desktop-chat-history-scroll-to-end history :force t)
         (desktop-chat-history-update-feedback history)
         (desktop-conversation-tests--check
          (not (desktop-chat-history-unread-p history))
          "Latest clears unread state")
         (desktop-conversation-tests--check
          (equal "Latest" (desktop-conversation-tests--button-label button))
          "Latest restores the ordinary label")
         (desktop-projection-reset
          projection
          (list :sequence 4
                :entries '((:sequence 1 :kind :message :id "record:1" :role :user :text "one")
                            (:sequence 2 :kind :message :id "record:2" :role :assistant :text "two")
                            (:sequence 3 :kind :message :id "record:3" :role :assistant :text "three"))))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (not (desktop-chat-history-unread-p history))
          "a following render creates no unread state")
         (desktop-chat-history-disconnect history)))))
  nil)

(-> test-desktop-chat-copy-message () null)
(defun test-desktop-chat-copy-message ()
  "Copy transfers plain text through an explicit writer and tolerates failure."
  (test-assert (equal "hello" (desktop-chat-message-text "hello"))
               "a string message is already plain text")
  (test-assert
   (equal "hello"
          (desktop-chat-message-text
           '(:role :user :text "hello" :images ("ignored"))))
   "message text omits role labels and attachment summaries")
  (test-assert (equal "body" (desktop-chat-message-text '(:role :user :content "body")))
               "message text falls back to content")
  (test-assert
   (equal ""
          (desktop-chat-message-text '(:role :assistant :images ("only"))))
   "an attachment-only message has no copyable text")
  (test-assert (equal "" (desktop-chat-message-text 42))
               "an unknown message shape has no copyable text")
  (let ((subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (declare (ignore view))
       (let* ((row     (desktop-chat-message-row
                        '(:role :user :text "hello" :images ("ignored"))))
              (button  (and row
                            (desktop-widget-find-by-name
                             row "desktop-message-copy")))
              (writes  nil)
              (delayed nil))
         (test-assert (not (null row))
                      "the message renders as one named row")
         (test-assert (not (null button))
                      "the row exposes an explicit Copy control")
         (test-call-with-function-replacements
          (list
           (list 'desktop-chat--write-clipboard
                 (lambda (widget text)
                   (declare (ignore widget))
                   (push text writes)
                   nil))
           (list 'gtk:timeout-add
                 (lambda (milliseconds function)
                   (push (cons milliseconds function) delayed)
                   0)))
          (lambda ()
            (desktop-conversation-tests--click button)))
         (test-assert (equal '("hello") writes)
                      "Copy writes the exact plain text through the writer")
         (test-assert (equal "Copied" (desktop-conversation-tests--button-label button))
                      "Copy reports transient success")
         (test-assert (eql 1 (length delayed))
                      "Copy schedules one feedback reset")
         (funcall (rest (first delayed)))
         (test-assert (equal "Copy" (desktop-conversation-tests--button-label button))
                      "delayed feedback restores the Copy label")
         (let ((empty-button
                 (desktop-widget-find-by-name
                  (desktop-chat-message-row
                   '(:role :assistant :images ("only")))
                  "desktop-message-copy")))
           (test-assert (not (gtk:widget-sensitive-p empty-button))
                        "an empty message disables Copy")
           (test-assert (equal "No text to copy"
                               (gtk:widget-tooltip-text empty-button))
                        "an empty message explains why Copy is disabled"))
         (let ((scheduled nil))
           (test-assert
            (null (desktop-chat-copy-message
                   button "hello"
                   :write-function
                   (lambda (widget text)
                     (declare (ignore widget text))
                     (error "synthetic clipboard failure"))
                   :schedule-function
                   (lambda (milliseconds function)
                     (declare (ignore milliseconds))
                     (setf scheduled function))))
            "a clipboard failure reports no success")
           (test-assert (equal "Retry copy" (desktop-conversation-tests--button-label button))
                        "a clipboard failure offers a retry")
           (test-assert (search "Clipboard unavailable"
                                (gtk:widget-tooltip-text button))
                        "a clipboard failure explains the retry")
           (funcall scheduled)
           (test-assert (equal "Copy" (desktop-conversation-tests--button-label button))
                        "a failed copy also restores its label"))
         (let ((feedback  nil)
               (tolerated t))
           (desktop-chat-copy-message
            button "hello"
            :write-function    (lambda (widget text)
                                 (declare (ignore widget text))
                                 nil)
            :schedule-function (lambda (milliseconds function)
                                 (declare (ignore milliseconds))
                                 (setf feedback function)))
           (gtk:widget-unparent button)
           (handler-case
               (funcall feedback)
             (error () (setf tolerated nil)))
           (test-assert tolerated
                        "delayed feedback after widget disposal stays silent"))))))
  nil)

(defvar *desktop-conversation-tests-native-clipboard-writes* nil
  "Calls the fake gdk_clipboard_set_text recorded as (ADDRESS TEXT) lists.")

(cffi:defcallback desktop-conversation-tests--native-clipboard-set-text :void
    ((clipboard :pointer) (text :string))
  (push (list (cffi:pointer-address clipboard) text)
        *desktop-conversation-tests-native-clipboard-writes*))

(-> test-desktop-chat-write-clipboard () null)
(defun test-desktop-chat-write-clipboard ()
  "The clipboard writer hands the exact text and widget clipboard to gdk_clipboard_set_text."
  (let ((text         "caprilith-clipboard-probe-2026-12-10")
        (subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (declare (ignore view))
       (let* ((row            (desktop-chat-message-row (list :role :user :text text)))
              (button         (and row
                                   (desktop-widget-find-by-name
                                    row "desktop-message-copy")))
              (clipboard      (and button (gtk:widget-clipboard button)))
              (address        (and clipboard
                                   (cffi:pointer-address
                                    (gobject:object-pointer clipboard))))
              (setter-calls   nil)
              (symbol-pointer (symbol-function 'cffi:foreign-symbol-pointer)))
         (setf *desktop-conversation-tests-native-clipboard-writes* nil)
         (desktop-conversation-tests--check
          (and button address)
          "the message row exposes Copy and a widget clipboard")
         (test-call-with-function-replacements
          (list
           (list 'gdk:clipboard-set
                 (lambda (&rest arguments)
                   (push arguments setter-calls)
                   nil))
           (list 'cffi:foreign-symbol-pointer
                 (lambda (name &rest arguments)
                   (if (equal name "gdk_clipboard_set_text")
                       (cffi:callback
                        desktop-conversation-tests--native-clipboard-set-text)
                       (apply symbol-pointer name arguments))))
           (list 'gtk:timeout-add
                 (lambda (milliseconds function)
                   (declare (ignore milliseconds function))
                   0)))
          (lambda ()
            (desktop-conversation-tests--click button)))
         (desktop-conversation-tests--check
          (null setter-calls)
          "the writer never passes Lisp text to the content setter")
         (desktop-conversation-tests--check
          (equal (list (list address text))
                 *desktop-conversation-tests-native-clipboard-writes*)
          "the writer makes one native text write with the widget clipboard")
         (desktop-conversation-tests--check
          (equal "Copied" (desktop-conversation-tests--button-label button))
          "a successful native write reports Copied")))))
  nil)

(-> test-desktop-chat-focus-shortcut () null)
(defun test-desktop-chat-focus-shortcut ()
  "Ctrl+L accepts lock and Shift but rejects other modifiers and keys."
  (flet ((shortcut-p (key modifiers)
           (desktop-chat-focus-shortcut-p key modifiers)))
    (test-assert
     (shortcut-p #x6c gdk:+modifier-type-control-mask+)
     "Ctrl+L is recognized")
    (test-assert
     (shortcut-p #x4c gdk:+modifier-type-control-mask+)
     "uppercase Ctrl+L is recognized")
    (test-assert
     (shortcut-p #x6c
                 (logior gdk:+modifier-type-control-mask+
                         gdk:+modifier-type-shift-mask+
                         gdk:+modifier-type-lock-mask+))
     "Shift and Caps Lock do not hide Ctrl+L")
    (dolist (modifier (list gdk:+modifier-type-alt-mask+
                            gdk:+modifier-type-super-mask+
                            gdk:+modifier-type-hyper-mask+
                            gdk:+modifier-type-meta-mask+))
      (test-assert
       (not (shortcut-p #x6c
                        (logior gdk:+modifier-type-control-mask+ modifier)))
       "Alt, Super, Hyper, and Meta reject the shortcut"))
    (test-assert (not (shortcut-p #x6d gdk:+modifier-type-control-mask+))
                 "a different key is rejected")
    (test-assert (not (shortcut-p #x6c 0))
                 "Ctrl+L without Control is rejected")
    (test-assert (not (shortcut-p #x6c nil))
                 "missing modifiers are rejected"))
  nil)

(-> test-desktop-composer-enter-submits () null)
(defun test-desktop-composer-enter-submits ()
  "Enter submits trimmed text once; Shift+Enter inserts a newline instead."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
            (setf (gtk:text-buffer-text buffer) "  hello  ")
            (desktop-conversation-tests--check (desktop-conversation-composer-key-pressed
                                                (desktop-conversation-view-composer view) +desktop-key-return+ 0)
                         "Enter is handled by the composer")
            (desktop-conversation-tests--check (eql 1 (length (first calls)))
                         "Enter sends exactly one submission")
            (desktop-conversation-tests--check (equal "hello" (getf (first (first calls)) :text))
                         "the submitted text is trimmed")
            (desktop-conversation-tests--check (eq :prompt (getf (first (first calls)) :source))
                         "an idle agent receives a prompt submission")
            (desktop-conversation-tests--check
             (non-empty-string-p (getf (first (first calls)) :submission-id))
             "a generated submission identifier is sent")
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (equal "" (gtk:text-buffer-text buffer))
                         "an admitted draft leaves the composer")
            (setf (gtk:text-buffer-text buffer) "hi")
            (desktop-conversation-tests--check (desktop-conversation-composer-key-pressed
                                                (desktop-conversation-view-composer view) +desktop-key-return+ +desktop-shift-mask+)
                         "Shift+Enter is handled by the composer")
            (desktop-conversation-tests--check (eql 1 (length (first calls)))
                         "Shift+Enter sends nothing")
            (desktop-conversation-tests--check (equal (format nil "hi~%") (gtk:text-buffer-text buffer))
                         "Shift+Enter inserts one newline"))))))
   nil))

(-> test-desktop-composer-send-button () null)
(defun test-desktop-composer-send-button ()
  "The explicit Send control submits through the same path as Enter."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (setf (gtk:text-buffer-text
                 (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                "  from send  ")
          (desktop-conversation-tests--click
           (desktop-conversation-composer-send-button (desktop-conversation-view-composer view)))
          (desktop-conversation-tests--check
           (eql 1 (length (first calls)))
           "Send submits exactly one message")
          (desktop-conversation-tests--check
           (equal "from send" (getf (first (first calls)) :text))
           "Send submits the trimmed composer text")
          (desktop-conversation-tests--check
           (eq :prompt (getf (first (first calls)) :source))
           "Send uses the ordinary idle provenance")
          (desktop-conversation-tests--check
           (non-empty-string-p (getf (first (first calls)) :submission-id))
           "Send keeps a stable submission identifier")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check
           (equal "" (gtk:text-buffer-text
                      (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
           "Send clears the draft after admission"))))))
  nil)

(-> test-desktop-conversation-channels-toggle () null)
(defun test-desktop-conversation-channels-toggle ()
  "Channels start hidden and the compact navigation toggles them."
  (let ((subscription (desktop-conversation-tests--subscription)))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the channel panel starts hidden")
       (desktop-conversation-tests--click
        (desktop-conversation-view-channels-toggle view))
       (desktop-conversation-tests--check
        (gtk:widget-visible-p
         (desktop-conversation-view-channel-panel view))
        "the Channels control reveals the channel panel")
       (desktop-conversation-tests--click
        (desktop-conversation-view-channels-toggle view))
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the Channels control hides the channel panel again"))))
  nil)

(-> test-desktop-composer-busy-submission () null)
(defun test-desktop-composer-busy-submission ()
  "A busy agent queues by default and steers only when explicitly chosen."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-submit
                 (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer     (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                (projection (desktop-subscription-projection subscription)))
            (setf (desktop-conversation-composer-steer-p (desktop-conversation-view-composer view)) t)
            (setf (gtk:text-buffer-text buffer) "idle")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :prompt (getf (first (first calls)) :source))
                         "an idle agent ignores the steering choice")
            (desktop-conversation-tests--check (desktop-projection-apply
                                                projection (list :text :delta "thinking" :sequence 1))
                         "the projection becomes busy")
            (setf (desktop-conversation-composer-steer-p (desktop-conversation-view-composer view)) nil)
            (setf (gtk:text-buffer-text buffer) "queued")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :queue (getf (first (first calls)) :source))
                         "a busy agent queues by default")
            (setf (desktop-conversation-composer-steer-p (desktop-conversation-view-composer view)) t)
            (setf (gtk:text-buffer-text buffer) "steered")
            (desktop-conversation-view-submit view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check (eq :steering (getf (first (first calls)) :source))
                         "a busy agent steers only on an explicit choice"))))))
   nil))

(-> test-desktop-conversation-submission-source () null)
(defun test-desktop-conversation-submission-source ()
  "Submission source is pure idle/busy and steering policy."
  (test-assert (eq :prompt (desktop-conversation-submission-source '(:turn-active-p nil) nil))
               "idle without steering submits a prompt")
  (test-assert (eq :prompt (desktop-conversation-submission-source '(:turn-active-p nil) t))
               "idle ignores steering")
  (test-assert (eq :queue (desktop-conversation-submission-source '(:turn-active-p t) nil))
               "busy without steering queues")
  (test-assert (eq :steering (desktop-conversation-submission-source '(:turn-active-p t) t))
               "busy with steering steers")
  (test-assert (eq :queue (desktop-conversation-submission-source '(:status :working) nil))
               "working status without steering queues")
  nil)

(-> test-desktop-composer-disconnected-draft () null)
(defun test-desktop-composer-disconnected-draft ()
  "A disconnected submit keeps the exact draft and creates no identifier."
  (let ((subscription (desktop-conversation-tests--subscription
                       :snapshot '(:connection-state :disconnected)))
        (calls        (list nil))
        (identifiers  0)
        (draft        "  keep this draft  "))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              "unexpected"))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((buffer (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
            (setf (gtk:text-buffer-text buffer) draft)
            (let ((before identifiers))
              (desktop-conversation-tests--check
               (null (desktop-conversation-view-submit view))
               "a disconnected submit returns no identifier")
              (desktop-conversation-tests--check
               (= before identifiers)
               "a disconnected submit creates no submission identifier")
              (desktop-conversation-tests--check
               (null (first calls))
               "a disconnected submit performs no network call")
              (desktop-conversation-tests--check
               (equal draft (gtk:text-buffer-text buffer))
               "a disconnected submit preserves the exact draft")))))))
   nil))

(-> desktop-conversation-tests--replacement
    (string &key (:conversation-id string)) desktop-subscription)
(defun desktop-conversation-tests--replacement
    (channel-id &key (conversation-id channel-id))
  "Return a replacement subscription attached to CHANNEL-ID's fresh projection."
  (let ((projection (desktop-projection-create)))
    (desktop-projection-reset projection
                              (list :sequence           5
                                    :channel-id         channel-id
                                    :conversation-id    conversation-id
                                    :conversation-title channel-id))
    (desktop-subscription-create nil projection :identifier channel-id)))

(-> test-desktop-composer-new-chat () null)
(defun test-desktop-composer-new-chat ()
  "New chat opens with :NEW-P T and swaps channel state only after success."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (old-projection nil)
        (replacement    nil)
        (open-calls     nil)
        (switch-calls   nil))
    (setf old-projection (desktop-subscription-projection old-subscription)
          replacement    (desktop-conversation-tests--replacement
                          "new-channel" :conversation-id "new"))
    (test-call-with-function-replacements
     (list
      (list 'world-client-open
            (lambda (&rest arguments)
              (push (copy-list arguments) open-calls)
              (values "new-channel" nil)))
      (list 'desktop-subscription-switch
            (lambda (subscription channel-id projection)
              (declare (ignore subscription))
              (push (list :channel-id channel-id :projection projection)
                    switch-calls)
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (desktop-conversation-tests--check (null (desktop-conversation-view-new-chat view))
                       "New chat returns null")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check (getf (rest (first open-calls)) :new-p)
                       "New chat asks the world for a new channel")
          (desktop-conversation-tests--check (equal "new-channel" (getf (first switch-calls) :channel-id))
                       "New chat switches to the opened channel")
          (desktop-conversation-tests--check (not (eq old-projection
                                                   (getf (first switch-calls) :projection)))
                       "New chat switches onto a fresh projection")
          (desktop-conversation-tests--check (eq replacement
                                              (desktop-conversation-view-subscription view))
                       "New chat adopts the replacement subscription")
          (desktop-conversation-tests--check (equal "new"
                                              (getf (desktop-projection-state
                                                     (desktop-subscription-projection replacement))
                                                    :conversation-id))
                       "New chat presents the new conversation")))))
    (let ((failed-subscription
            (desktop-conversation-tests--subscription
             :snapshot '(:conversation-id "old" :conversation-title "Old"))))
      (test-call-with-function-replacements
       (list
        (list 'world-client-open
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error "the world refused a new channel")))
        (list 'desktop-subscription-switch
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error "New chat must not switch after a failed open"))))
       (lambda ()
         (desktop-conversation-tests--with-view
          failed-subscription
          (lambda (view)
            (desktop-conversation-view-new-chat view)
            (desktop-conversation-tests--check (eq failed-subscription
                                                (desktop-conversation-view-subscription view))
                         "a failed New chat keeps the old subscription")
            (desktop-conversation-tests--check (equal "old"
                                                (getf (desktop-projection-state
                                                       (desktop-conversation-view-projection view))
                                                      :conversation-id))
                         "a failed New chat preserves the old conversation"))))))
   nil))

(-> test-desktop-new-chat-never-starts-world () null)
(defun test-desktop-new-chat-never-starts-world ()
  "New Chat reports a missing world instead of starting one."
  (with-test-configuration (configuration)
    (let ((subscription
            (desktop-subscription-create
             configuration (desktop-projection-create)
             :identifier "no-world"))
          (status     nil)
          (launched-p nil))
      (let ((*world-startup-launch-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (setf launched-p t)
                (error 'world-terminal-error
                       :message   "Synthetic world launch attempted."
                       :operation ':spawn))))
        (test-call-with-function-replacements
         (list
          (list 'world-client-entry
                (lambda (candidate)
                  (declare (ignore candidate))
                  nil))
          (list 'desktop-conversation-view--set-status
                (lambda (view text)
                  (declare (ignore view))
                  (setf status text))))
         (lambda ()
           (desktop-conversation-tests--with-view
            subscription
            (lambda (view)
              (desktop-conversation-view-new-chat view)
              (desktop-main-loop-dispatcher-drain
               (desktop-conversation-view-dispatcher view))))))
       (test-assert
        (equal status "No Autolith world is running. Start Autolith first.")
        "New Chat reports that no world is running")
       (test-assert (not launched-p)
                    "New Chat never attempts to start a world")
       (test-assert (null (world-client-entry configuration))
                    "the disposable world directory stays empty"))))
  nil)

(-> test-desktop-composer-main-loop-discipline () null)
(defun test-desktop-composer-main-loop-discipline ()
  "The composer callback only posts work; the network call runs on the worker."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (tasks        nil)
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              "submission-worker"))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (setf (desktop-conversation-view-worker-function view)
                (lambda (function) (push function tasks)))
          (setf (gtk:text-buffer-text
                 (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
                "network")
          (desktop-conversation-tests--check (desktop-conversation-composer-key-pressed
                                              (desktop-conversation-view-composer view)
                                              +desktop-key-return+ 0)
                       "Enter is handled")
          (desktop-conversation-tests--check (null (first calls))
                       "the GTK callback performs no network call")
          (desktop-conversation-tests--check (eql 1 (length tasks))
                       "the GTK callback posts exactly one worker task")
          (desktop-conversation-tests--check (plusp identifiers)
                       "a submission identifier is generated")
          (funcall (first tasks))
          (desktop-conversation-tests--check (eql 1 (length (first calls)))
                       "the worker performs the network call exactly once")))))
   nil))

(-> test-desktop-conversation-dispatcher-orders-updates () null)
(defun test-desktop-conversation-dispatcher-orders-updates ()
  "The main-loop dispatcher is FIFO and schedules exactly one drain."
  (let* ((scheduled  0)
         (log        nil)
         (dispatcher (desktop-main-loop-dispatcher-create
                      :schedule-function
                      (lambda (dispatcher)
                        (declare (ignore dispatcher))
                        (incf scheduled)))))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :reset log)))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :event log)))
    (test-assert (eql 1 scheduled)
                 "the first post schedules one drain")
    (test-assert (null log)
                 "posting does not run callbacks immediately")
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:reset :event) (reverse log))
                 "the dispatcher preserves post order")
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :next log)))
    (test-assert (eql 2 scheduled)
                 "a later post schedules a new drain"))
  nil)

(-> desktop-conversation-tests--scheduled-dispatcher
    (&key (:scheduled-cell cons)) desktop-main-loop-dispatcher)
(defun desktop-conversation-tests--scheduled-dispatcher (&key scheduled-cell)
  "Return a dispatcher whose scheduler counts drains through SCHEDULED-CELL."
  (desktop-main-loop-dispatcher-create
   :schedule-function
   (lambda (dispatcher)
     (declare (ignore dispatcher))
     (incf (first scheduled-cell)))))

(-> test-desktop-main-loop-dispatcher-bounded-drain () null)
(defun test-desktop-main-loop-dispatcher-bounded-drain ()
  "The dispatcher drains bounded batches and yields pending work to another idle turn."
  (let* ((scheduled  (list 0))
         (log        nil)
         (batches    nil)
         (dispatcher (desktop-conversation-tests--scheduled-dispatcher
                      :scheduled-cell scheduled)))
    (dotimes (index 2001)
      (let ((posted-index index))
        (desktop-main-loop-dispatcher-post
         dispatcher
         (lambda ()
           (push posted-index log)))))
    (test-assert (eql 1 (first scheduled))
                 "the first post schedules one bounded drain")
    (loop repeat 64
          while (desktop-main-loop-dispatcher-scheduled-p dispatcher)
          do (let ((before (length log)))
               (desktop-main-loop-dispatcher-drain dispatcher)
               (push (- (length log) before) batches)))
    (setf batches (nreverse batches))
    (test-assert (not (desktop-main-loop-dispatcher-scheduled-p dispatcher))
                 "draining until unscheduled finishes within the 64 iteration guard")
    (test-assert (equal (loop for index below 2001 collect index)
                        (reverse log))
                 "bounded batches preserve the FIFO order")
    (test-assert (eql 63 (length batches))
                 "2,001 callbacks drain in 63 bounded batches")
    (test-assert (and (every (lambda (size) (<= 1 size 32)) batches)
                      (eql 32 (reduce #'max batches)))
                 "no batch runs more than the 32 callback budget")
    (test-assert (eql 63 (first scheduled))
                 "each non-final batch reschedules the pending work once"))

  (let* ((scheduled  (list 0))
         (log        nil)
         (dispatcher (desktop-conversation-tests--scheduled-dispatcher
                      :scheduled-cell scheduled)))
    (desktop-main-loop-dispatcher-post
     dispatcher
     (lambda ()
       (push :first log)
       (desktop-main-loop-dispatcher-post
        dispatcher
        (lambda () (push :nested log)))))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :second log)))
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:first :second :nested) (reverse log))
                 "a callback posted during a drain joins the same FIFO")
    (test-assert (eql 1 (first scheduled))
                 "a callback posted during a drain does not schedule another drain")
    (test-assert (not (desktop-main-loop-dispatcher-scheduled-p dispatcher))
                 "the nested callback finishes in the same batch"))

  (let* ((scheduled  (list 0))
         (log        nil)
         (dispatcher (desktop-conversation-tests--scheduled-dispatcher
                      :scheduled-cell scheduled)))
    (desktop-main-loop-dispatcher-post
     dispatcher
     (lambda ()
       (push :slow log)
       (let ((deadline (+ (get-internal-real-time)
                          (ceiling (* internal-time-units-per-second 8)
                                   1000))))
         (loop while (< (get-internal-real-time) deadline)))))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :fast log)))
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:slow) log)
                 "a slow callback may exceed the time budget on its own batch")
    (test-assert (desktop-main-loop-dispatcher-scheduled-p dispatcher)
                 "work left after the time budget stays scheduled")
    (test-assert (eql 2 (first scheduled))
                 "an exhausted time budget reschedules the pending work")
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:slow :fast) (reverse log))
                 "the second callback runs on the next drain")
    (test-assert (not (desktop-main-loop-dispatcher-scheduled-p dispatcher))
                 "the deferred callback clears the schedule when the queue empties"))

  (let* ((scheduled  (list 0))
         (log        nil)
         (dispatcher (desktop-conversation-tests--scheduled-dispatcher
                      :scheduled-cell scheduled)))
    (desktop-main-loop-dispatcher-post
     dispatcher
     (lambda ()
       (push :closer log)
       (desktop-main-loop-dispatcher-close dispatcher)))
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :dropped log)))
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:closer) (reverse log))
                 "closing during a callback discards the remaining queue")
    (test-assert (not (desktop-main-loop-dispatcher-scheduled-p dispatcher))
                 "closing during a callback clears the schedule")
    (desktop-main-loop-dispatcher-post dispatcher
                                       (lambda () (push :refused log)))
    (test-assert (eql 1 (first scheduled))
                 "work posted after close schedules nothing")
    (desktop-main-loop-dispatcher-drain dispatcher)
    (test-assert (equal '(:closer) (reverse log))
                 "work posted after close is refused"))
  nil)

(-> test-desktop-composer-gtk-key-delivery () null)
(defun test-desktop-composer-gtk-key-delivery ()
  "Return and Shift+Return arrive through the capture-phase GTK controller."
  (let ((subscription (desktop-conversation-tests--subscription))
        (calls        (list nil))
        (identifiers  0))
    (test-call-with-function-replacements
     (list
      (list 'make-identifier
            (lambda ()
              (incf identifiers)
              (format nil "submission-~D" identifiers)))
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((controller (desktop-conversation-composer-key-controller (desktop-conversation-view-composer view)))
                (buffer     (desktop-conversation-composer-buffer (desktop-conversation-view-composer view))))
            (desktop-conversation-tests--check
             (eql gtk:+propagation-phase-capture+
                  (gtk:event-controller-propagation-phase controller))
             "the composer controller runs in the capture phase")
            (setf (gtk:text-buffer-text buffer) "hi")
            (desktop-conversation-tests--check
             (desktop-conversation-tests--emit-key
              controller :key-value +desktop-key-return+ :key-code 0
              :state +desktop-shift-mask+)
             "Shift+Return reaches the GTK handler")
            (desktop-conversation-tests--check
             (equal (format nil "hi~%") (gtk:text-buffer-text buffer))
             "Shift+Return inserts exactly one newline")
            (desktop-conversation-tests--check (null (first calls))
                                               "Shift+Return sends nothing")
            (setf (gtk:text-buffer-text buffer) "  hello  ")
            (desktop-conversation-tests--check
             (desktop-conversation-tests--emit-key
              controller :key-value +desktop-key-return+ :key-code 0 :state 0)
             "Return reaches the GTK handler")
            (desktop-conversation-tests--check
             (eql 1 (length (first calls)))
             "Return sends exactly one submission")
            (desktop-conversation-tests--check
             (equal "hello" (getf (first (first calls)) :text))
             "the GTK-delivered submission is trimmed")
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-tests--check
             (equal "" (gtk:text-buffer-text buffer))
             "the GTK-delivered submission clears the draft"))))))
   nil))

(-> test-desktop-conversation-render-cache () null)
(defun test-desktop-conversation-render-cache ()
  "Streaming and unchanged events keep history rows; records rebuild them."
  (let ((subscription (desktop-conversation-tests--subscription
                       :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "hello"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (history    (desktop-chat-history-list (desktop-conversation-view-history view)))
              (row        (desktop-conversation-tests--history-message-row
                           history 0))
              (label      (desktop-conversation-tests--history-label history 0))
              (copy       (and row
                               (desktop-widget-find-by-name
                                row "desktop-message-copy")))
              (before     (desktop-conversation-tests--history-row-count view)))
         (desktop-conversation-tests--check
          (eql 1 before)
          "the initial message renders one row")
         (desktop-conversation-tests--check
          (equal "desktop-message-row" (gtk:widget-name row))
          "a history message renders as a message row")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--gtk-getter-boolean
           label "gtk_label_get_wrap")
          "message labels wrap")
         (desktop-conversation-tests--check
          (eql 2 (desktop-conversation-tests--gtk-getter-integer
                  label "gtk_label_get_wrap_mode"))
          "message labels wrap words and fall back to long tokens")
         (desktop-conversation-tests--check
          (eql 88 (desktop-conversation-tests--gtk-getter-integer
                   label "gtk_label_get_max_width_chars"))
          "message labels cap their width")
         (desktop-conversation-tests--check
          (= 0.0d0 (desktop-conversation-tests--gtk-getter-double
                    label "gtk_label_get_xalign"))
          "message labels align left")
         (desktop-conversation-tests--check
          (desktop-conversation-tests--gtk-getter-boolean
           label "gtk_label_get_selectable")
          "message labels are selectable")
         (desktop-conversation-tests--check
          (eq gtk:+align-fill+ (gtk:widget-halign label))
          "message labels fill their row")
         (desktop-conversation-tests--check
          (gtk:widget-hexpand-p label)
          "message labels expand horizontally")
         (desktop-conversation-tests--check
          (and copy (equal "Copy" (desktop-conversation-tests--button-label copy)))
          "message rows expose an explicit Copy control")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :text :delta "stream" :sequence 1))
          "a streaming event applies")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (desktop-conversation-tests--same-widget-p
           row (desktop-conversation-tests--history-message-row history 0))
          "streaming does not rebuild history rows")
         (desktop-conversation-tests--check
          (equal "stream"
                 (desktop-conversation-tests--label-text
                  (desktop-conversation-tests--history-label history 1)))
          "streaming updates its own row")
         (desktop-conversation-tests--check
          (eql (1+ before) (desktop-conversation-tests--history-row-count view))
          "streaming adds one row beside the rendered messages")
         (desktop-conversation-tests--check
          (null (desktop-projection-apply
                 projection (list :text :delta "old" :sequence 1)))
          "an unchanged event is rejected")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (desktop-conversation-tests--same-widget-p
           row (desktop-conversation-tests--history-message-row history 0))
          "an unchanged projection skips history rebuilding")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :record   :record
                            (list :message :seq 2 :time 102
                                  :role :assistant :content "world")
                            :sequence 2))
          "a new record applies")
         (let ((rows    0)
               (removed 0)
               (make-body  (symbol-function 'desktop-chat-render-message))
               (remove-all (symbol-function 'gtk:list-box-remove-all)))
           (test-call-with-function-replacements
            (list
             (list 'desktop-chat-render-message
                   (lambda (message &rest options)
                     (incf rows)
                     (apply make-body message options)))
             (list 'gtk:list-box-remove-all
                   (lambda (list-box)
                     (incf removed)
                     (funcall remove-all list-box))))
            (lambda ()
              (desktop-conversation-view--render view)))
           (desktop-conversation-tests--check
            (and (eql 1 rows) (eql 0 removed))
            "a durable answer renders only the streaming row's body"))
         (desktop-conversation-tests--check
          (desktop-conversation-tests--same-widget-p
           row (desktop-conversation-tests--history-message-row history 0))
          "a durable answer keeps earlier rows")
         (desktop-conversation-tests--check
          (eql 2 (desktop-conversation-tests--history-row-count view))
          "both messages remain rendered")))))
  nil)

(-> test-desktop-conversation-streaming-cleared () null)
(defun test-desktop-conversation-streaming-cleared ()
  "A completed turn keeps one answer row after the durable answer arrives."
  (let* ((subscription (desktop-conversation-tests--subscription))
         (answer
           (json-encode
            (json-object
             "type" "message" "role" "assistant"
             "content" (vector (json-object "type" "output_text"
                                            "text" "The answer"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (history    (desktop-chat-history-list (desktop-conversation-view-history view))))
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :text :delta "The answer" :sequence 1))
          "assistant text streams")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (equal "The answer"
                 (desktop-conversation-tests--label-text
                  (desktop-conversation-tests--history-label history 0)))
          "the streamed answer is visible during the turn")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection
           (list :record   :record
                 (list :provider-item :seq 2 :time 102 :wire-json answer)
                 :sequence 2))
          "the durable answer arrives")
         (desktop-conversation-tests--check
          (desktop-projection-apply
           projection (list :work-finished :kind :turn :idle-p t
                            :sequence 3))
          "the turn finishes")
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (equal "The answer"
                 (desktop-conversation-tests--label-text
                  (desktop-conversation-tests--history-label history 0)))
          "the completed answer keeps its text")
         (desktop-conversation-tests--check
          (eql 1 (desktop-conversation-tests--history-row-count view))
          "the answer appears exactly once in history")))))
  nil)

(-> test-desktop-composer-new-chat-button () null)
(defun test-desktop-composer-new-chat-button ()
  "The visible New chat button posts the worker path and adopts on success."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (replacement  (desktop-conversation-tests--replacement
                       "new-channel" :conversation-id "new"))
        (open-calls   nil)
        (switch-calls nil)
        (tasks        nil))
    (test-call-with-function-replacements
     (list
      (list 'world-client-open
            (lambda (&rest arguments)
              (push (copy-list arguments) open-calls)
              (values "new-channel" nil)))
      (list 'desktop-subscription-switch
            (lambda (subscription channel-id projection)
              (declare (ignore subscription))
              (push (list :channel-id channel-id :projection projection)
                    switch-calls)
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (setf (desktop-conversation-view-worker-function view)
                (lambda (function) (push function tasks)))
          (desktop-conversation-tests--click
           (desktop-conversation-view-new-chat-button view))
          (desktop-conversation-tests--check
           (eql 1 (length tasks))
           "the visible New chat button posts one worker task")
          (desktop-conversation-tests--check
           (null open-calls)
           "the New chat click performs no network call on the GTK thread")
          (funcall (first tasks))
          (desktop-conversation-tests--check
           (getf (rest (first open-calls)) :new-p)
           "the New chat worker opens a new channel")
          (desktop-conversation-tests--check
           (equal "new-channel" (getf (first switch-calls) :channel-id))
           "the New chat worker switches to the opened channel")
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-tests--check
           (eq replacement (desktop-conversation-view-subscription view))
           "the New chat success adopts the replacement subscription"))))))
  nil)

(-> test-desktop-conversation-avatar-adoption () null)
(defun test-desktop-conversation-avatar-adoption ()
  "Avatar state follows the adopted projection and its ordinary rendering."
  (let ((old-subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:conversation-id "old" :conversation-title "Old")))
        (replacement
          (desktop-conversation-tests--replacement
           "new-channel" :conversation-id "new")))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-switch
            (lambda (&rest arguments)
              (declare (ignore arguments))
              replacement)))
     (lambda ()
       (desktop-conversation-tests--with-view
        old-subscription
        (lambda (view)
          (let ((avatar (desktop-avatar-create :reduced-motion-p t)))
            (unwind-protect
                 (progn
                   (desktop-conversation-view-set-avatar view avatar)
                   (desktop-conversation-tests--check
                    (eq avatar (desktop-conversation-view-avatar view))
                    "the view owns the attached avatar")
                   (desktop-conversation-tests--check
                    (eq (desktop-avatar-state avatar) :idle)
                    "the initial view projection selects the idle avatar")
                   (let ((projection
                           (desktop-subscription-projection old-subscription)))
                     (desktop-projection-apply
                      projection
                      (list :status :status :thinking :sequence 1))
                     (funcall (desktop-subscription-dispatch-event old-subscription)
                              (lambda () nil))
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher view))
                     (desktop-conversation-tests--check
                      (eq (desktop-avatar-state avatar) :thinking)
                      "the initial subscription renders its avatar state"))
                   (desktop-conversation-view-select-channel view "new-channel")
                   (desktop-main-loop-dispatcher-drain
                    (desktop-conversation-view-dispatcher view))
                   (desktop-conversation-tests--check
                    (eq replacement (desktop-conversation-view-subscription view))
                    "channel selection adopts the replacement subscription")
                   (desktop-conversation-tests--check
                    (eq (desktop-avatar-state avatar) :idle)
                    "adoption renders the replacement projection's avatar")
                   (let ((projection
                           (desktop-subscription-projection replacement)))
                     (desktop-projection-apply
                      projection
                      (list :status :status :error :sequence 6))
                     (desktop-projection-apply
                      projection
                      (list :record   :record
                            (list :message :seq 7 :time 107
                                  :role :assistant :content "new world")
                            :sequence 7))
                     (funcall (desktop-subscription-dispatch-event replacement)
                              (lambda () nil))
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher view))
                     (desktop-conversation-tests--check
                      (eq (desktop-avatar-state avatar) :error)
                      "the adopted subscription still updates the avatar")
                     (desktop-conversation-tests--check
                      (eql 1 (desktop-conversation-tests--history-row-count view))
                      "the adopted subscription still renders history")
                     (desktop-conversation-tests--check
                      (let ((row (gtk:list-box-get-row-at-index
                                  (desktop-chat-history-list (desktop-conversation-view-history view))
                                  0)))
                        (and row (gtk:widget-first-child row)))
                      "the adopted subscription renders its new message")))
              (desktop-avatar-destroy avatar))))))))
  nil)

(-> test-desktop-conversation-view-widgets () null)
(defun test-desktop-conversation-view-widgets ()
  "The view provides named channel, history, streaming, and composer widgets."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "hello"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (desktop-conversation-tests--check (equal "desktop-conversation-view"
                                           (gtk:widget-name
                                            (desktop-conversation-view-widget view)))
                    "the view names its root widget")
       (desktop-conversation-tests--check (equal "desktop-channel-list"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channel-list view)))
                    "the channel list is present")
       (desktop-conversation-tests--check (equal "desktop-history-list"
                                           (gtk:widget-name
                                            (desktop-chat-history-list (desktop-conversation-view-history view))))
                    "the history list is present")
       (desktop-conversation-tests--check (equal "desktop-composer"
                                           (gtk:widget-name
                                            (desktop-conversation-composer-text
                                             (desktop-conversation-view-composer view))))
                    "the composer is present")
       (desktop-conversation-tests--check (equal "desktop-send"
                                           (gtk:widget-name
                                            (desktop-conversation-composer-send-button (desktop-conversation-view-composer view))))
                    "the Send control is present")
       (desktop-conversation-tests--check (equal "desktop-channels-toggle"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channels-toggle view)))
                    "the compact Channels control is present")
       (desktop-conversation-tests--check (equal "desktop-channel-panel"
                                           (gtk:widget-name
                                            (desktop-conversation-view-channel-panel view)))
                    "the channel panel is present")
       (desktop-conversation-tests--check
        (not (gtk:widget-visible-p
              (desktop-conversation-view-channel-panel view)))
        "the channel panel starts hidden")
       (desktop-conversation-tests--check (equal "desktop-conversation-nav"
                                           (gtk:widget-name
                                            (desktop-conversation-view-navigation view)))
                    "the compact chat navigation is present")
       (let* ((history (desktop-chat-history-list (desktop-conversation-view-history view)))
              (row     (desktop-conversation-tests--history-message-row
                        history 0)))
         (desktop-conversation-tests--check
          row
          "history messages render as named message rows")
         (desktop-conversation-tests--check
          (and row
               (desktop-widget-find-by-name row "desktop-message-copy"))
          "every message row carries a Copy control")))))
  nil)

(-> test-desktop-chat-markdown-blocks () null)
(defun test-desktop-chat-markdown-blocks ()
  "The parser yields paragraphs, fenced code and bullets without touching text."
  (test-assert
   (equal '((:paragraph "one
two") (:paragraph "three"))
          (desktop-chat-markdown-blocks "one
two

three"))
   "blank lines separate paragraphs and line breaks stay")
  (test-assert
   (equal '((:paragraph "intro") (:code "(foo)
  (bar)") (:paragraph "after"))
          (desktop-chat-markdown-blocks "intro
```lisp
(foo)
  (bar)
```
after"))
   "a fence yields one code block with its own indentation")
  (test-assert
   (equal '((:paragraph "a") (:code "partial
code"))
          (desktop-chat-markdown-blocks "a
```
partial
code"))
   "an unterminated fence keeps streaming code as code")
  (test-assert
   (equal '((:bullets ("a" "b")) (:paragraph "plain"))
          (desktop-chat-markdown-blocks "- a
* b
plain"))
   "consecutive bullets form one list")
  (test-assert
   (equal '((:paragraph "<b>x</b> & <span foreground=\"red\">y"))
          (desktop-chat-markdown-blocks "<b>x</b> & <span foreground=\"red\">y"))
   "markup-like text stays a literal paragraph")
  (test-assert
   (equal '((:paragraph "one
two") (:bullets ("item")))
          (desktop-chat-markdown-blocks
           (format nil "one~C~%two~C~%~C~%- item~C~%" #\Return #\Return #\Return #\Return)))
   "CRLF line endings parse like LF and leave no carriage return to display")
  (test-assert (null (desktop-chat-markdown-blocks ""))
               "empty text has no blocks")
  (let ((long (make-string (1+ +desktop-chat-rich-limit+) :initial-element #\a)))
    (test-assert
     (equal (list (list :paragraph long)) (desktop-chat-markdown-blocks long))
     "oversized text is one plain paragraph"))
  nil)

(-> test-desktop-chat-render-message () null)
(defun test-desktop-chat-render-message ()
  "Assistant text renders escaped annotations while Copy keeps the source."
  (let* ((source "Hello **bold** and `code` <b>raw</b> &amp; **open

- one
- two

```
<tt>x</tt>
```")
         (message (list :role :assistant :text source))
         (writes  nil))
    (desktop-conversation-tests--with-view
     (desktop-conversation-tests--subscription)
     (lambda (view)
       (declare (ignore view))
       (let* ((widget     (desktop-chat-render-message message))
              (paragraphs (desktop-conversation-tests--labels
                           widget "desktop-chat-paragraph"))
              (code       (first (desktop-conversation-tests--labels
                                  widget "desktop-chat-code")))
              (bullets    (desktop-conversation-tests--labels
                           widget "desktop-chat-bullet-text"))
              (row        (desktop-chat-message-row message))
              (copy       (desktop-widget-find-by-name
                           row "desktop-message-copy")))
         (desktop-conversation-tests--check
          (equal "Hello bold and code <b>raw</b> &amp; **open"
                 (gtk:label-text (first paragraphs)))
          "inline annotations render and markup-like source shows literally")
         (desktop-conversation-tests--check
          (search "<b>bold</b>" (gtk:label-label (first paragraphs)))
          "bold text is annotated")
         (desktop-conversation-tests--check
          (search "<tt>code</tt>" (gtk:label-label (first paragraphs)))
          "inline code is annotated")
         (desktop-conversation-tests--check
          (search "&lt;b&gt;raw&lt;/b&gt; &amp;amp;"
                  (gtk:label-label (first paragraphs)))
          "source markup is escaped before display")
         (desktop-conversation-tests--check
          (equal '("one" "two")
                 (mapcar #'gtk:label-text bullets))
          "bullets render one label per item")
         (desktop-conversation-tests--check
          (and code
               (equal "<tt>x</tt>" (gtk:label-text code))
               (not (gtk:label-use-markup-p code))
               (not (gtk:label-wrap-p code)))
          "code stays literal and unwrapped")
         (desktop-conversation-tests--check
          (and code
               (member "monospace" (gtk:widget-css-classes code)
                       :test #'equal)
               (find "desktop-chat-code-scroll"
                     (desktop-conversation-tests--descendants widget)
                     :key #'gtk:widget-name :test #'equal))
          "code uses the monospace style inside a scroller")
         (desktop-conversation-tests--check
          (equal "desktop-chat-streaming"
                 (gtk:widget-name
                  (desktop-chat-render-message message :streaming-p t)))
          "a streaming message names its active surface")
         (let ((user (first (desktop-conversation-tests--labels
                             (desktop-chat-render-message '(:role :user :text "**x**"))
                             "desktop-chat-plain"))))
           (desktop-conversation-tests--check
            (and user
                 (equal "**x**" (gtk:label-text user))
                 (member "user-message" (gtk:widget-css-classes user) :test #'equal))
            "user text stays plain and is marked by style rather than a role prefix"))
         (test-call-with-function-replacements
          (list (list 'desktop-chat--write-clipboard
                      (lambda (widget text)
                        (declare (ignore widget))
                        (push text writes)
                        nil))
                (list 'gtk:timeout-add (lambda (milliseconds function)
                                         (declare (ignore milliseconds function))
                                         0)))
          (lambda () (desktop-conversation-tests--click copy)))
         (desktop-conversation-tests--check
          (equal (list source) writes)
          "Copy returns the original source text unchanged")))))
  nil)

(-> test-desktop-chat-rich-streaming () null)
(defun test-desktop-chat-rich-streaming ()
  "Streaming updates one keyed row while paused scroll, unread and draft survive."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                  :role :user :text "question")
                                 (:sequence 2 :kind :message :id "record:2"
                                  :role :assistant :text "earlier"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history-component (desktop-conversation-view-history view))
              (projection        (desktop-conversation-view-projection view))
              (history           (desktop-chat-history-list history-component))
              (adjustment        (desktop-chat-history-adjustment history-component))
              (buffer            (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
              (button            (desktop-chat-history-latest-button history-component))
              (first-row         (gtk:list-box-get-row-at-index history 0))
              (second-row        (gtk:list-box-get-row-at-index history 1)))
         (setf (gtk:adjustment-page-size adjustment) 100.0d0
               (gtk:adjustment-upper adjustment) 400.0d0
               (gtk:text-buffer-text buffer) "unsent draft")
         (desktop-chat-history-attach history-component)
         (desktop-chat-history-scroll-to-end history-component :force t)
         (setf (gtk:adjustment-value adjustment) 40.0d0)
         (desktop-projection-apply
          projection (list :text :delta "Hello **wor" :sequence 3))
         (desktop-conversation-view--render view)
         (let ((stream-row (gtk:list-box-get-row-at-index history 2)))
           (desktop-conversation-tests--check
            (eql 3 (desktop-conversation-tests--history-row-count view))
            "the stream adds one history row")
           (desktop-conversation-tests--check
            (desktop-widget-find-by-name stream-row "desktop-chat-streaming")
            "the stream row carries the active streaming surface")
           (desktop-conversation-tests--check
            (equal "Hello **wor"
                   (desktop-conversation-tests--label-text stream-row))
            "an unfinished annotation stays literal")
           (desktop-projection-apply
            projection (list :text :delta "ld** done
```
unfinished" :sequence 4))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (desktop-conversation-tests--same-widget-p
                  first-row (gtk:list-box-get-row-at-index history 0))
                 (desktop-conversation-tests--same-widget-p
                  second-row (gtk:list-box-get-row-at-index history 1))
                 (desktop-conversation-tests--same-widget-p
                  stream-row (gtk:list-box-get-row-at-index history 2)))
            "earlier rows and the stream row keep their identity")
           (desktop-conversation-tests--check
            (equal "unfinished"
                   (gtk:label-text
                    (first (desktop-conversation-tests--labels
                            stream-row "desktop-chat-code"))))
            "an unterminated fence streams as code")
           (desktop-conversation-tests--check
            (desktop-widget-find-by-name first-row "desktop-chat-plain")
            "other rows are not rebuilt by the stream")
           (desktop-conversation-tests--check
            (= 40.0d0 (gtk:adjustment-value adjustment))
            "the paused viewport does not move")
           (desktop-conversation-tests--check
            (not (desktop-chat-history-following-p history-component))
            "streaming keeps following paused")
           (desktop-conversation-tests--check
            (equal "New messages" (desktop-conversation-tests--button-label button))
            "streaming while paused shows unread feedback")
           (desktop-conversation-tests--check
            (equal "unsent draft" (gtk:text-buffer-text buffer))
            "streaming leaves the draft alone")
           (desktop-projection-apply
            projection
            (list :record :record
                  (list :message :seq 5 :time 105 :role :assistant
                        :content "Hello **world** done")
                  :sequence 5))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (eql 3 (desktop-conversation-tests--history-row-count view))
                 (desktop-conversation-tests--same-widget-p
                  stream-row (gtk:list-box-get-row-at-index history 2)))
            "the durable answer reuses the stream row")
           (desktop-conversation-tests--check
            (null (desktop-widget-find-by-name stream-row "desktop-chat-streaming"))
            "the durable answer ends the streaming surface")
           (desktop-conversation-tests--check
            (equal "Hello world done"
                   (desktop-conversation-tests--label-text stream-row))
            "the durable answer renders its final text")
           (desktop-conversation-tests--check
            (equal "unsent draft" (gtk:text-buffer-text buffer))
            "the durable answer leaves the draft alone")
           (desktop-projection-reset
            projection
            (list :sequence 6
                  :entries '((:sequence 1 :kind :message :id "record:2"
                              :role :assistant :text "earlier")
                             (:sequence 2 :kind :message :id "record:1"
                              :role :user :text "question"))))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (eql 2 (desktop-conversation-tests--history-row-count view))
                 (equal "earlier"
                        (desktop-conversation-tests--label-text
                         (gtk:list-box-get-row-at-index history 0)))
                 (equal "question"
                        (desktop-conversation-tests--label-text
                         (gtk:list-box-get-row-at-index history 1))))
            "reordered entries rebuild the rows in the new order"))))))
  nil)

(-> test-desktop-chat-stream-without-record () null)
(defun test-desktop-chat-stream-without-record ()
  "A turn that ends without a durable answer removes only its streamed row."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                  :role :user :text "question")
                                 (:sequence 2 :kind :message :id "record:2"
                                  :role :assistant :text "earlier"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history-component (desktop-conversation-view-history view))
              (projection        (desktop-conversation-view-projection view))
              (history           (desktop-chat-history-list history-component))
              (adjustment        (desktop-chat-history-adjustment history-component))
              (buffer            (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
              (first-row         (gtk:list-box-get-row-at-index history 0))
              (second-row        (gtk:list-box-get-row-at-index history 1)))
         (setf (gtk:adjustment-page-size adjustment) 100.0d0
               (gtk:adjustment-upper adjustment) 400.0d0
               (gtk:text-buffer-text buffer) "unsent draft")
         (desktop-chat-history-attach history-component)
         (desktop-chat-history-scroll-to-end history-component :force t)
         (setf (gtk:adjustment-value adjustment) 40.0d0)
         (desktop-projection-apply
          projection (list :text :delta "partial" :sequence 3))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (and (eql 3 (desktop-conversation-tests--history-row-count view))
               (desktop-widget-find-by-name
                (gtk:list-box-get-row-at-index history 2)
                "desktop-chat-streaming"))
          "the stream renders as a keyed row")
         (desktop-projection-apply
          projection (list :work-finished :kind :turn :idle-p t :sequence 4))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (eql 2 (desktop-conversation-tests--history-row-count view))
          "the matching turn finish removes the stale stream row")
         (desktop-conversation-tests--check
          (and (null (gtk:list-box-get-row-at-index history 2))
               (desktop-conversation-tests--same-widget-p
                first-row (gtk:list-box-get-row-at-index history 0))
               (desktop-conversation-tests--same-widget-p
                second-row (gtk:list-box-get-row-at-index history 1))
               (null (desktop-widget-find-by-name
                      (desktop-conversation-view-widget view)
                      "desktop-chat-streaming")))
          "durable rows stay and no streaming surface remains")
         (desktop-conversation-tests--check
          (and (= 40.0d0 (gtk:adjustment-value adjustment))
               (not (desktop-chat-history-following-p history-component))
               (equal "unsent draft" (gtk:text-buffer-text buffer)))
          "scroll pause and draft survive the removal")))))
  nil)

(-> test-desktop-chat-stream-surface-identity () null)
(defun test-desktop-chat-stream-surface-identity ()
  "Each delta replaces only the stream's text body, never its row or Copy control."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                  :role :user :text "question"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (history    (desktop-chat-history-list (desktop-conversation-view-history view)))
              (other-box  (gtk:widget-first-child
                           (gtk:list-box-get-row-at-index history 0)))
              (writes     nil))
         (flet ((copy-text (button)
                  (setf writes nil)
                  (test-call-with-function-replacements
                   (list (list 'desktop-chat--write-clipboard
                               (lambda (widget text)
                                 (declare (ignore widget))
                                 (push text writes)
                                 nil))
                         (list 'gtk:timeout-add
                               (lambda (milliseconds function)
                                 (declare (ignore milliseconds function))
                                 0)))
                   (lambda () (desktop-conversation-tests--click button)))
                  (first writes)))
           (desktop-projection-apply
            projection (list :text :delta "Hello" :sequence 2))
           (desktop-conversation-view--render view)
           (let* ((row    (gtk:list-box-get-row-at-index history 1))
                  (box    (gtk:widget-first-child row))
                  (body   (gtk:widget-first-child box))
                  (button (desktop-widget-find-by-name box "desktop-message-copy")))
             (desktop-projection-apply
              projection (list :text :delta " **world**" :sequence 3))
             (desktop-conversation-view--render view)
             (desktop-conversation-tests--check
              (and (desktop-conversation-tests--same-widget-p
                    row (gtk:list-box-get-row-at-index history 1))
                   (desktop-conversation-tests--same-widget-p
                    box (gtk:widget-first-child row))
                   (desktop-conversation-tests--same-widget-p
                    button (desktop-widget-find-by-name
                            box "desktop-message-copy")))
              "a delta keeps the stream row, its outer child and Copy control")
             (desktop-conversation-tests--check
              (and (not (desktop-conversation-tests--same-widget-p
                         body (gtk:widget-first-child box)))
                   (equal "Hello world"
                          (desktop-conversation-tests--label-text box)))
              "a delta replaces only the text body")
             (desktop-conversation-tests--check
              (desktop-conversation-tests--same-widget-p
               other-box (gtk:widget-first-child
                          (gtk:list-box-get-row-at-index history 0)))
              "a delta leaves other rows untouched")
             (desktop-conversation-tests--check
              (equal "Hello **world**" (copy-text button))
              "Copy returns the current streamed source text")
             (desktop-projection-apply
              projection
              (list :record :record
                    (list :message :seq 4 :time 104 :role :assistant
                          :content "Hello **world**!")
                    :sequence 4))
             (desktop-conversation-view--render view)
             (desktop-conversation-tests--check
              (and (desktop-conversation-tests--same-widget-p
                    row (gtk:list-box-get-row-at-index history 1))
                   (desktop-conversation-tests--same-widget-p
                    box (gtk:widget-first-child row))
                   (desktop-conversation-tests--same-widget-p
                    button (desktop-widget-find-by-name
                            box "desktop-message-copy")))
              "the durable answer adopts the stream row and Copy control")
             (desktop-conversation-tests--check
              (equal "Hello **world**!" (copy-text button))
              "Copy returns the durable answer's original text")))))))
  nil)

(-> desktop-conversation-tests--card (desktop-conversation-view integer) t)
(defun desktop-conversation-tests--card (view index)
  "Return the activity card at INDEX of VIEW's history, or NIL."
  (let* ((row  (gtk:list-box-get-row-at-index
                (desktop-chat-history-list (desktop-conversation-view-history view)) index))
         (card (and row (gtk:widget-first-child row))))
    (and card (equal "desktop-activity-card" (gtk:widget-name card)) card)))

(-> desktop-conversation-tests--part (t string string) t)
(defun desktop-conversation-tests--part (card name class)
  "Return CARD's descendant NAME wrapped as CLASS."
  (desktop-widget-as (desktop-widget-find-by-name card name) class))

(-> desktop-conversation-tests--drain-both (desktop-conversation-view t) null)
(defun desktop-conversation-tests--drain-both (view operations)
  "Run the queued main-loop work of VIEW and OPERATIONS."
  (desktop-main-loop-dispatcher-drain (desktop-conversation-view-dispatcher view))
  (desktop-operations-tests--drain operations)
  (desktop-main-loop-dispatcher-drain (desktop-conversation-view-dispatcher view))
  nil)

(-> desktop-conversation-tests--native-reply (cons) function)
(defun desktop-conversation-tests--native-reply (calls)
  "Return a native call replacement recording into CALLS' cell and answering jobs."
  (lambda (subscription command &rest arguments)
    (declare (ignore subscription))
    (push (cons command arguments) (first calls))
    (list :result
          (list :outcome :ok
                :value
                (case command
                  (:job-transcript
                   (list :content "transcript text" :next-offset 15 :complete t))
                  (:job-send
                   (list :accepted (not (equal "job-3" (first arguments)))))
                  (:job-cancel
                   (list :accepted t))
                  (:jobs
                   (list :items (list (list :id "job-9" :role :explorer :state :running
                                            :elapsed-seconds 12 :activity "reading"))))
                  (:client-state
                   (list :goal (list :objective "Fresh goal")
                         :usage (list :context-used 100 :context-limit 200
                                      :context-measured-p t)
                         :live-job-count 1))
                  (:plan
                   (list :objective "Refreshed"
                         :steps (list (list :id "a" :text "one" :status :done)
                                      (list :id "b" :text "two" :status :done)
                                      (list :id "c" :text "three" :status :doing))))
                  (otherwise
                   nil))))))

(-> test-desktop-chat-job-actions () null)
(defun test-desktop-chat-job-actions ()
  "Job cards load transcripts on demand and send each steer and cancel once."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           (list :entries '((:sequence 1 :kind :message :id "record:1"
                             :role :user :text "run it")
                            (:sequence 2 :kind :job :id "job:job-2"
                             :title "Job completed"))
                 :jobs (list :items
                             (list (list :id "job-1" :state :running :role :tool
                                         :activity "build")
                                   (list :id "job-2" :state :completed :role :tool)
                                   (list :id "job-3" :state :running :role :tool))))))
        (calls (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-operations-tests--with-pair
        subscription
        (lambda (view operations)
          (labels ((part (card name class)
                     (desktop-conversation-tests--part card name class))
                   (drain ()
                     (desktop-conversation-tests--drain-both view operations))
                   (click (card name)
                     (desktop-conversation-tests--click (part card name "Button")))
                   (sensitive-p (card name)
                     (gtk:widget-sensitive-p (part card name "Button")))
                   (count-of (command)
                     (count command (first calls) :key #'first)))
            (let ((running  (desktop-conversation-tests--card view 1))
                  (rejected (desktop-conversation-tests--card view 2))
                  (finished (desktop-conversation-tests--card view 3)))
              (desktop-operations-tests--check
               (and running rejected finished)
               "live jobs follow the latest user turn and the completion keeps its place")
              (desktop-operations-tests--check
               (and (search "running"
                            (gtk:label-text (part running "desktop-activity-summary" "Label")))
                    (not (gtk:widget-visible-p
                          (part running "desktop-activity-detail" "Label")))
                    (null (first calls)))
               "a collapsed job card is one line and fetches nothing")
              (click running "desktop-activity-details")
              (drain)
              (desktop-operations-tests--check
               (and (equal '(:job-transcript "job-1" :output :text :offset 0 :limit 4096)
                           (first (first calls)))
                    (eql 1 (length (first calls)))
                    (equal "transcript text"
                           (gtk:label-text
                            (part running "desktop-activity-detail" "Label"))))
               "expansion requests one bounded transcript page")
              (setf (gtk:editable-text (part running "desktop-activity-steer-input" "Entry"))
                    "keep going")
              (click running "desktop-activity-steer")
              (click running "desktop-activity-steer")
              (desktop-operations-tests--check
               (and (eql 1 (count-of :job-send))
                    (equal '(:job-send "job-1" "keep going")
                           (first (first calls)))
                    (not (sensitive-p running "desktop-activity-steer"))
                    (sensitive-p running "desktop-activity-cancel"))
               "a pending steer disables only steering and repeats send nothing")
              (drain)
              (click running "desktop-activity-steer")
              (desktop-operations-tests--check
               (and (eql 1 (count-of :job-send))
                    (not (sensitive-p running "desktop-activity-steer")))
               "an acknowledged steer stays disabled")
              (click running "desktop-activity-cancel")
              (desktop-operations-tests--check
               (and (zerop (count-of :job-cancel))
                    (equal "Confirm cancel"
                           (gtk:button-label (part running "desktop-activity-cancel" "Button"))))
               "the first cancel click asks for confirmation")
              (click running "desktop-activity-cancel")
              (click running "desktop-activity-cancel")
              (desktop-operations-tests--check
               (and (eql 1 (count-of :job-cancel))
                    (not (sensitive-p running "desktop-activity-cancel")))
               "a confirmed cancel is sent once")
              (drain)
              (desktop-operations-tests--check
               (and (not (sensitive-p running "desktop-activity-cancel"))
                    (not (sensitive-p running "desktop-activity-steer")))
               "an acknowledged cancel disables both actions")
              (setf (gtk:editable-text (part rejected "desktop-activity-steer-input" "Entry"))
                    "try")
              (click rejected "desktop-activity-steer")
              (drain)
              (desktop-operations-tests--check
               (and (sensitive-p rejected "desktop-activity-steer")
                    (sensitive-p rejected "desktop-activity-cancel"))
               "a refused steer can be retried")
              (desktop-operations-tests--check
               (and (not (sensitive-p finished "desktop-activity-steer"))
                    (not (sensitive-p finished "desktop-activity-cancel")))
               "a terminal job disables steering and cancellation")))))))
    nil))

(-> test-desktop-chat-plan-card () null)
(defun test-desktop-chat-plan-card ()
  "The plan card follows the latest user turn, updates in place and bounds its text."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "a")
                       (:sequence 2 :kind :message :id "record:2" :role :assistant :text "b")
                       (:sequence 3 :kind :message :id "record:3" :role :user :text "c")
                       (:sequence 4 :kind :message :id "record:4" :role :assistant
                        :text "d"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history   (desktop-chat-history-list (desktop-conversation-view-history view)))
              (first-row (gtk:list-box-get-row-at-index history 0))
              (huge      (make-string 10000 :initial-element #\x))
              (steps     (loop repeat 30
                               collect (list :id "step-1" :text huge :status :pending))))
         (setf (desktop-subscription-plan subscription)
               (list :objective huge :steps steps))
         (desktop-conversation-view--render view)
         (let* ((card    (desktop-conversation-tests--card view 3))
                (summary (desktop-conversation-tests--part
                          card "desktop-activity-summary" "Label")))
           (desktop-conversation-tests--check
            (and card
                 (eql 5 (desktop-conversation-tests--history-row-count view))
                 (desktop-conversation-tests--same-widget-p
                  first-row (gtk:list-box-get-row-at-index history 0)))
            "the plan card sits after the latest user turn and keeps message rows")
           (desktop-conversation-tests--check
            (equal "Plan 0 of 30 complete" (gtk:label-text summary))
            "the collapsed plan is one summary line")
           (desktop-conversation-tests--click
            (desktop-conversation-tests--part card "desktop-activity-details" "Button"))
           (let ((detail (gtk:label-text
                          (desktop-conversation-tests--part
                           card "desktop-activity-detail" "Label"))))
             (desktop-conversation-tests--check
              (and (<= (length detail) 4000)
                   (<= (length (subseq detail 0 (position #\Newline detail))) 500))
              "plan objective and steps are bounded by the semantic limits"))
           (setf (desktop-subscription-plan subscription)
                 (list :objective "Ship"
                       :steps '((:id "step-1" :text "one" :status :done)
                                (:id "step-2" :text "two" :status :doing))))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (desktop-conversation-tests--same-widget-p
                  card (desktop-conversation-tests--card view 3))
                 (eql 5 (desktop-conversation-tests--history-row-count view))
                 (equal "Plan 1 of 2 complete" (gtk:label-text summary)))
            "a changed plan updates the same card in place")
           (setf (desktop-subscription-plan subscription)
                 '(:objective "Ship"
                   :steps ((:id "step-1" :text "one" :status :done))))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (eql 4 (desktop-conversation-tests--history-row-count view))
                 (null (desktop-conversation-tests--card view 3)))
            "a completed plan leaves the chat for Activity")
           (setf (desktop-subscription-plan subscription) '(:objective "" :steps nil))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (eql 4 (desktop-conversation-tests--history-row-count view))
            "an empty plan shows no card"))))))
  nil)

(-> test-desktop-chat-plan-refresh () null)
(defun test-desktop-chat-plan-refresh ()
  "A changed plan activity entry fetches the native plan once."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "a")
                       (:sequence 2 :kind :plan :id "tool:c1" :title "plan.update"
                        :summary "requested")))))
        (calls (list nil)))
    (setf (desktop-subscription-plan subscription)
          '(:objective "Old" :steps ((:id "a" :text "one" :status :doing))))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (desktop-conversation-tests--check
           (null (first calls))
           "the first render trusts the snapshot plan")
          (desktop-projection-reset
           (desktop-conversation-view-projection view)
           '(:sequence 5
             :entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "a")
                       (:sequence 2 :kind :plan :id "tool:c1" :title "plan.update"
                        :summary "completed"))))
          (desktop-conversation-view--render view)
          (desktop-main-loop-dispatcher-drain
           (desktop-conversation-view-dispatcher view))
          (desktop-conversation-view--render view)
          (desktop-conversation-tests--check
           (and (equal '((:plan)) (first calls))
                (equal "Refreshed"
                       (getf (desktop-subscription-plan subscription) :objective)))
           "a changed plan entry fetches the plan once")))))
    nil))

(-> test-desktop-chat-activity-cards () null)
(defun test-desktop-chat-activity-cards ()
  "Tool and memory entries are collapsed cards that expand in place without calls."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "a")
                       (:sequence 2 :kind :tool :id "tool:c1" :title "read-file"
                        :summary "completed" :detail "Arguments: path")
                       (:sequence 3 :kind :memory :id "record:3" :title "Memory recalled"
                        :summary "2 facts, 0 changes")))))
        (calls (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let* ((tool   (desktop-conversation-tests--card view 1))
                 (memory (desktop-conversation-tests--card view 2))
                 (detail (desktop-conversation-tests--part
                          tool "desktop-activity-detail" "Label")))
            (desktop-conversation-tests--check
             (and (equal "read-file completed"
                         (gtk:label-text
                          (desktop-conversation-tests--part
                           tool "desktop-activity-summary" "Label")))
                  (not (gtk:widget-visible-p detail)))
             "a collapsed tool card is a one-line summary")
            (desktop-conversation-tests--click
             (desktop-conversation-tests--part tool "desktop-activity-details" "Button"))
            (desktop-conversation-tests--check
             (and (gtk:widget-visible-p detail)
                  (equal "Arguments: path" (gtk:label-text detail))
                  (null (first calls)))
             "expansion shows the bounded semantic detail locally")
            (desktop-conversation-tests--check
             (not (gtk:widget-visible-p
                   (desktop-conversation-tests--part
                    memory "desktop-activity-details" "Button")))
             "a card without detail offers nothing to expand"))))))
    nil))

(-> test-desktop-chat-context-labels () null)
(defun test-desktop-chat-context-labels ()
  "Goal, context usage and delegated work show near the composer only when present."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:client-state (:goal (:objective "Ship feature" :status :active)
                            :usage (:context-used 50 :context-limit 200
                                    :context-measured-p t)
                            :live-job-count 2)))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((widget (desktop-widget-find-by-name
                       (desktop-conversation-view-widget view)
                       "desktop-context-label"))
              (label  (desktop-widget-as widget "Label")))
         (desktop-conversation-tests--check
          (and (gtk:widget-visible-p label)
               (search "Ship feature" (gtk:label-text label))
               (search "25%" (gtk:label-text label))
               (search "2 delegated" (gtk:label-text label)))
          "relevant goal, usage and delegated work are labelled")
         (desktop-projection-reset
          (desktop-conversation-view-projection view)
          '(:sequence 1 :client-state (:title "Chat" :live-job-count 0
                                       :usage (:context-measured-p nil))))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (not (gtk:widget-visible-p label))
          "nothing relevant hides the label")))))
  nil)

(-> test-desktop-chat-approval-reconnect () null)
(defun test-desktop-chat-approval-reconnect ()
  "Inline approval decisions wait for the reconnect snapshot and settle once."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:avatar :acting
             :pending-approval (:id "approval-1" :title "Run"
                                :options ((:value "allow" :description "Allow"))))))
        (calls (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (lambda (subscription command &rest arguments)
                   (declare (ignore subscription))
                   (push (cons command arguments) (first calls))
                   (list :accepted-p t))))
     (lambda ()
       (desktop-operations-tests--with-pair
        subscription
        (lambda (view operations)
          (let ((projection (desktop-conversation-view-projection view))
                (options    (desktop-operations-view-approval-options operations)))
            (desktop-projection-note-disconnected projection)
            (desktop-conversation-view--render view)
            (desktop-operations-view-answer operations "approval-1" "allow")
            (desktop-conversation-tests--drain-both view operations)
            (desktop-operations-tests--check
             (and (not (gtk:widget-sensitive-p options))
                  (null (first calls)))
             "decisions stay disabled until the reconnect snapshot arrives")
            (desktop-projection-reset
             projection
             '(:sequence 9 :avatar :acting
               :pending-approval (:id "approval-1" :title "Run"
                                  :options ((:value "allow" :description "Allow")))))
            (desktop-conversation-view--render view)
            (desktop-operations-tests--check
             (gtk:widget-sensitive-p options)
             "the authoritative snapshot enables the decision")
            (desktop-operations-view-answer operations "approval-1" "allow")
            (desktop-operations-view-answer operations "approval-1" "allow")
            (desktop-conversation-tests--drain-both view operations)
            (desktop-operations-tests--check
             (eql 1 (length (first calls)))
             "repeated decisions send one answer")
            (desktop-projection-apply
             projection '(:approval-settled :id "approval-1" :sequence 10))
            (desktop-conversation-view--render view)
            (desktop-operations-tests--check
             (eq :acting (getf (desktop-projection-state projection) :avatar))
             "settlement restores the avatar the snapshot carried"))))))
    nil))

(-> test-desktop-chat-activity-preserves-reading () null)
(defun test-desktop-chat-activity-preserves-reading ()
  "A new activity card flags unread content without moving a paused reader or draft."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "a")
                       (:sequence 2 :kind :message :id "record:2" :role :assistant
                        :text "b"))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history-component (desktop-conversation-view-history view))
              (history           (desktop-chat-history-list history-component))
              (adjustment        (desktop-chat-history-adjustment history-component))
              (buffer            (desktop-conversation-composer-buffer (desktop-conversation-view-composer view)))
              (first-row         (gtk:list-box-get-row-at-index history 0)))
         (setf (gtk:adjustment-page-size adjustment) 100.0d0
               (gtk:adjustment-upper adjustment) 400.0d0
               (gtk:text-buffer-text buffer) "unsent draft")
         (desktop-chat-history-attach history-component)
         (desktop-chat-history-scroll-to-end history-component :force t)
         (setf (gtk:adjustment-value adjustment) 40.0d0)
         (setf (desktop-subscription-plan subscription)
               '(:objective "Ship" :steps ((:id "a" :text "one" :status :doing))))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (and (desktop-conversation-tests--card view 1)
               (desktop-conversation-tests--same-widget-p
                first-row (gtk:list-box-get-row-at-index history 0))
               (= 40.0d0 (gtk:adjustment-value adjustment))
               (not (desktop-chat-history-following-p history-component))
               (desktop-chat-history-unread-p history-component)
               (equal "unsent draft" (gtk:text-buffer-text buffer)))
          "a card keeps rows, scroll pause, unread feedback and the draft")))))
  nil)

(-> test-desktop-chat-live-job-event () null)
(defun test-desktop-chat-live-job-event ()
  "A job started mid-chat appears after the native tool event and takes native actions."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "go")))))
        (calls (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-operations-tests--with-pair
        subscription
        (lambda (view operations)
          (flet ((drain ()
                   (desktop-conversation-tests--drain-both view operations)))
            (desktop-operations-tests--check
             (null (desktop-conversation-tests--card view 1))
             "no job card exists before the job starts")
            (desktop-projection-apply
             (desktop-conversation-view-projection view)
             (list :record
                   :record (list :tool-result :seq 3 :time 3 :tool "job.start"
                                 :call-id "c1" :status :ok)
                   :sequence 3))
            (desktop-conversation-view--render view)
            (drain)
            (let* ((card    (desktop-conversation-tests--card view 1))
                   (summary (and card
                                 (gtk:label-text
                                  (desktop-conversation-tests--part
                                   card "desktop-activity-summary" "Label")))))
              (desktop-operations-tests--check
               (and summary
                    (search "explorer" summary)
                    (search "running" summary)
                    (search "12s" summary)
                    (search "reading" summary)
                    (eql 1 (count :jobs (first calls) :key #'first)))
               "the started job shows role, state, elapsed and activity after one native read")
              (when (and summary (search "explorer" summary))
                (setf (gtk:editable-text
                       (desktop-conversation-tests--part
                        card "desktop-activity-steer-input" "Entry"))
                      "go on")
                (desktop-conversation-tests--click
                 (desktop-conversation-tests--part card "desktop-activity-steer" "Button"))
                (drain)
                (dotimes (attempt 2)
                  (desktop-conversation-tests--click
                   (desktop-conversation-tests--part card "desktop-activity-cancel" "Button")))
                (drain)
                (desktop-operations-tests--check
                 (and (member '(:job-send "job-9" "go on") (first calls) :test #'equal)
                      (member '(:job-cancel "job-9") (first calls) :test #'equal))
                 "native steer and cancel reach the mid-chat job"))))))))
    nil))

(-> test-desktop-chat-client-state-update () null)
(defun test-desktop-chat-client-state-update ()
  "Context labels follow the native client state after a completed provider request."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot '(:client-state (:title "Chat"))))
        (calls (list nil)))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((label (desktop-widget-as
                        (desktop-widget-find-by-name
                         (desktop-conversation-view-widget view)
                         "desktop-context-label")
                        "Label")))
            (desktop-projection-apply
             (desktop-conversation-view-projection view)
             (list :status :status :provider-request-completed :sequence 4))
            (desktop-conversation-view--render view)
            (desktop-main-loop-dispatcher-drain
             (desktop-conversation-view-dispatcher view))
            (desktop-conversation-view--render view)
            (desktop-conversation-tests--check
             (and (equal '((:client-state)) (first calls))
                  (search "Fresh goal" (gtk:label-text label))
                  (search "50%" (gtk:label-text label)))
             "one completed request refreshes the labels from the native state"))))))
    nil))

(-> test-desktop-chat-stale-native-read () null)
(defun test-desktop-chat-stale-native-read ()
  "A native read that answers after a reconnect or channel switch changes nothing."
  (let* ((subscription
           (desktop-conversation-tests--subscription
            :snapshot '(:entries ((:sequence 1 :kind :message :id "record:1"
                                   :role :user :text "go")))))
         (other        (desktop-conversation-tests--subscription
                        :snapshot '(:jobs (:items ((:id "other" :state :running))))))
         (calls        (list nil))
         (pending      (list nil))
         (entries      '((:sequence 1 :kind :message :id "record:1" :role :user :text "go")
                         (:sequence 2 :kind :plan :id "tool:p" :title "plan.update"
                          :summary "completed")
                         (:sequence 3 :kind :tool :id "tool:t" :title "job.start"
                          :summary "completed"))))
    (test-call-with-function-replacements
     (list (list 'desktop-subscription-call
                 (desktop-conversation-tests--native-reply calls)))
     (lambda ()
       (desktop-conversation-tests--with-view
        subscription
        (lambda (view)
          (let ((projection (desktop-conversation-view-projection view)))
            (flet ((run-pending ()
                     (dolist (worker (reverse (first pending)))
                       (funcall worker))
                     (setf (first pending) nil)
                     (desktop-main-loop-dispatcher-drain
                      (desktop-conversation-view-dispatcher view))))
              (desktop-projection-reset projection (list :sequence 5 :entries entries))
              (desktop-conversation-view--render view)
              (desktop-conversation-tests--check
               (eql 3 (length (first pending)))
               "a changed plan, job tool and request each start one native read")
              (desktop-projection-reset
               projection
               (list :sequence 9 :entries entries
                     :jobs '(:items ((:id "fresh" :state :running)))
                     :client-state '(:title "fresh")))
              (setf (desktop-subscription-plan subscription)
                    '(:objective "Fresh" :steps ((:id "a" :text "one" :status :doing))))
              (run-pending)
              (let ((state (desktop-projection-state projection)))
                (desktop-conversation-tests--check
                 (and (equal '(:items ((:id "fresh" :state :running))) (getf state :jobs))
                      (equal '(:title "fresh") (getf state :client-state))
                      (equal "Fresh"
                             (getf (desktop-subscription-plan subscription) :objective)))
                 "replies from before the reconnect snapshot are ignored"))
              (desktop-projection-reset
               projection
               (list :sequence 12
                     :entries (append entries
                                      '((:sequence 4 :kind :tool :id "tool:u"
                                         :title "job.start" :summary "completed")))))
              (desktop-conversation-view--render view)
              (desktop-conversation-view--adopt view other)
              (run-pending)
              (desktop-conversation-tests--check
               (and (equal '(:items ((:id "other" :state :running)))
                           (getf (desktop-projection-state
                                  (desktop-conversation-view-projection view))
                                 :jobs))
                    (null (desktop-subscription-plan other)))
               "replies from before a channel switch never reach the new channel"))))
        :worker-function (lambda (worker) (push worker (first pending))))))
    nil))

(-> test-desktop-chat-rows-survive-reorder () null)
(defun test-desktop-chat-rows-survive-reorder ()
  "A new user turn moves the plan card without rebuilding messages, the stream or the card."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "q1")
                       (:sequence 2 :kind :message :id "record:2" :role :assistant
                        :text "a1"))))))
    (setf (desktop-subscription-plan subscription)
          '(:objective "Ship" :steps ((:id "a" :text "one" :status :doing))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((projection (desktop-conversation-view-projection view))
              (history    (desktop-chat-history-list (desktop-conversation-view-history view)))
              (first-row  (gtk:list-box-get-row-at-index history 0))
              (plan       (desktop-conversation-tests--card view 1))
              (answer     (gtk:widget-first-child
                           (gtk:list-box-get-row-at-index history 2))))
         (desktop-conversation-tests--click
          (desktop-conversation-tests--part plan "desktop-activity-details" "Button"))
         (desktop-projection-apply projection (list :text :delta "stream" :sequence 3))
         (desktop-conversation-view--render view)
         (let ((stream (gtk:widget-first-child
                        (gtk:list-box-get-row-at-index history 3))))
           (desktop-projection-apply
            projection
            (list :record :record (list :message :seq 4 :time 104 :role :user
                                        :content "q2")
                  :sequence 4))
           (desktop-conversation-view--render view)
           (desktop-conversation-tests--check
            (and (desktop-conversation-tests--card view 4)
                 (desktop-conversation-tests--same-widget-p
                  plan (desktop-conversation-tests--card view 4))
                 (gtk:widget-visible-p
                  (desktop-conversation-tests--part
                   plan "desktop-activity-detail" "Label")))
            "the plan card moves with its expansion intact")
           (desktop-conversation-tests--check
            (and (desktop-conversation-tests--same-widget-p
                  first-row (gtk:list-box-get-row-at-index history 0))
                 (desktop-conversation-tests--same-widget-p
                  answer (gtk:widget-first-child
                          (gtk:list-box-get-row-at-index history 1)))
                 (desktop-conversation-tests--same-widget-p
                  stream (gtk:widget-first-child
                          (gtk:list-box-get-row-at-index history 2))))
            "message rows and the active stream keep their widgets")))))
    nil))

(-> test-desktop-chat-live-job-completion-move () null)
(defun test-desktop-chat-live-job-completion-move ()
  "A live job card becomes its completion entry in place of a rebuild."
  (let ((subscription
          (desktop-conversation-tests--subscription
           :snapshot
           '(:entries ((:sequence 1 :kind :message :id "record:1" :role :user :text "q1")
                       (:sequence 2 :kind :message :id "record:2" :role :assistant
                        :text "a1"))
             :jobs (:items ((:id "job-1" :state :running :role :tool)))))))
    (desktop-conversation-tests--with-view
     subscription
     (lambda (view)
       (let* ((history   (desktop-chat-history-list (desktop-conversation-view-history view)))
              (first-row (gtk:list-box-get-row-at-index history 0))
              (card      (desktop-conversation-tests--card view 1))
              (answer    (gtk:widget-first-child
                          (gtk:list-box-get-row-at-index history 2))))
         (setf (gtk:editable-text
                (desktop-conversation-tests--part
                 card "desktop-activity-steer-input" "Entry"))
               "draft")
         (desktop-conversation-tests--click
          (desktop-conversation-tests--part card "desktop-activity-cancel" "Button"))
         (desktop-projection-apply
          (desktop-conversation-view-projection view)
          (list :record :record (list :message :seq 3 :time 103 :role :user
                                      :job-completion '(:job-id "job-1" :outcome :success))
                :sequence 3))
         (desktop-conversation-view--render view)
         (desktop-conversation-tests--check
          (and (desktop-conversation-tests--same-widget-p
                card (desktop-conversation-tests--card view 2))
               (equal "draft"
                      (gtk:editable-text
                       (desktop-conversation-tests--part
                        card "desktop-activity-steer-input" "Entry")))
               (equal "Confirm cancel"
                      (gtk:button-label
                       (desktop-conversation-tests--part
                        card "desktop-activity-cancel" "Button"))))
          "the job card keeps its widget, steer text and armed cancel")
         (desktop-conversation-tests--check
          (and (desktop-conversation-tests--same-widget-p
                first-row (gtk:list-box-get-row-at-index history 0))
               (desktop-conversation-tests--same-widget-p
                answer (gtk:widget-first-child
                        (gtk:list-box-get-row-at-index history 1))))
          "message rows keep their widgets when the job completes")))))
  nil)
