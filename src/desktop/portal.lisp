(in-package #:autolith)

;;;; -- Desktop Screenshot Portal --

(defparameter +desktop-portal-destination+ "org.freedesktop.portal.Desktop"
  "The well-known session bus name of the XDG desktop portal.")

(defparameter +desktop-portal-path+ "/org/freedesktop/portal/desktop"
  "The portal object path used for Screenshot requests.")

(defparameter +desktop-portal-screenshot-interface+
  "org.freedesktop.portal.Screenshot"
  "The one-shot screenshot portal interface.")

(defparameter +desktop-portal-request-interface+
  "org.freedesktop.portal.Request"
  "The interface of a portal request object.")

(defparameter +desktop-portal-request-prefix+
  "/org/freedesktop/portal/desktop/request/"
  "The object path prefix shared by portal request handles.")

(defparameter +desktop-portal-default-timeout+ 120
  "The default number of seconds one portal interaction may take.")

(defvar *desktop-portal-clock*
  (lambda () (get-universal-time))
  "Returns the current time in seconds for one portal request deadline.")

(define-condition desktop-portal-error (error)
  ((message
    :initarg       :message
    :reader        desktop-portal-error-message
    :documentation "A safe description that never includes portal payloads."))
  (:report (lambda (condition stream)
             (write-string (desktop-portal-error-message condition) stream)))
  (:documentation "A failed or refused desktop screenshot portal interaction."))

(-> desktop-portal--fail (string &rest t) nil)
(defun desktop-portal--fail (control &rest arguments)
  "Signal DESKTOP-PORTAL-ERROR with CONTROL and ARGUMENTS."
  (error 'desktop-portal-error :message (apply #'format nil control arguments)))


;;;; -- Portal Connection Protocol --

(defgeneric desktop-portal-connection-unique-name (connection)
  (:documentation "Return the connection's unique session bus name."))

(defgeneric desktop-portal-connection-call
    (connection &key destination path interface member signature arguments
                reply-signature timeout-seconds)
  (:documentation
   "Call METHOD and return its reply values in SIGNATURE order.

Signals DESKTOP-PORTAL-ERROR with a payload-free message when the call fails."))

(defgeneric desktop-portal-connection-subscribe
    (connection &key sender path interface member handler)
  (:documentation
   "Call HANDLER for signals from SENDER on PATH, returning an unsubscribe token.

HANDLER receives PATH, INTERFACE, MEMBER, SENDER, SIGNATURE, RESPONSE, RESULT
and MALFORMED-P keyword arguments. SENDER names the only acceptable signal
origin; the session bus resolves it to the current owner."))

(defgeneric desktop-portal-connection-unsubscribe (connection subscription)
  (:documentation "Stop a subscription returned by the same connection."))

(defgeneric desktop-portal-connection-process (connection)
  (:documentation "Dispatch pending session bus events once."))

(defgeneric desktop-portal-connection-close (connection)
  (:documentation "Release the session bus connection and its subscriptions."))


;;;; -- Portal Lifecycle --

(defstruct (desktop-portal
            (:constructor %make-desktop-portal))
  "One explicit screenshot portal binding and its interaction deadline."
  (connection
   nil
   :read-only t)
  (timeout-seconds
   +desktop-portal-default-timeout+
   :type      (integer 1 *)
   :read-only t))

(-> desktop-portal-create (&key (:connection t) (:timeout-seconds integer)) desktop-portal)
(defun desktop-portal-create (&key connection (timeout-seconds +desktop-portal-default-timeout+))
  "Create a portal adapter bound to CONNECTION or a new session bus connection.

TIMEOUT-SECONDS bounds one capture interaction, including the native portal
consent step."
  (unless (typep timeout-seconds '(integer 1 *))
    (desktop-portal--fail "The portal timeout must be a positive number of seconds."))
  (%make-desktop-portal
   :connection      (or connection (desktop-portal-connection-open))
   :timeout-seconds timeout-seconds))

(-> desktop-portal-close (desktop-portal) null)
(defun desktop-portal-close (portal)
  "Release PORTAL's session bus connection without touching any capture file."
  (let ((connection (desktop-portal-connection portal)))
    (when connection
      (desktop-portal-connection-close connection)))
  nil)


;;;; -- Request Paths --

(-> desktop-portal--sender-segment (string) string)
(defun desktop-portal--sender-segment (unique-name)
  "Encode UNIQUE-NAME as the request object path segment the portal uses."
  (let ((name (if (and (plusp (length unique-name))
                       (char= (char unique-name 0) #\:))
                  (subseq unique-name 1)
                  unique-name)))
    (substitute #\_ #\. name)))

(-> desktop-portal--handle-token () string)
(defun desktop-portal--handle-token ()
  "Return a fresh unguessable object path segment for one portal request."
  (format nil "autolith_~{~2,'0X~}" (coerce (random-data 16) 'list)))

(-> desktop-portal--request-path (t string) string)
(defun desktop-portal--request-path (connection token)
  "Return the predictable request object path for TOKEN on CONNECTION."
  (concatenate 'string
               +desktop-portal-request-prefix+
               (desktop-portal--sender-segment
                (desktop-portal-connection-unique-name connection))
               "/"
               token))


;;;; -- Capture --

(-> desktop-portal-capture (desktop-portal pathname &key (:parent-window string)
                                           (:cancelled-p t)) list)
(defun desktop-portal-capture (portal destination
                               &key (parent-window "") cancelled-p)
  "Request one screenshot and copy the selected image to DESTINATION.

PARENT-WINDOW is the portal's parent window identifier. CANCELLED-P is a
thunk checked while waiting; when it returns true, the adapter closes the
portal request and reports cancellation. Success is a plist with :STATUS
:CAPTURED and the exact :PATHNAME. Portal cancellation, denial and timeout
are :STATUS :CANCELLED."
  (unless (stringp parent-window)
    (desktop-portal--fail "The portal parent window must be a string."))
  (let* ((connection   (desktop-portal-connection portal))
         (timeout      (desktop-portal-timeout-seconds portal))
         (token        (desktop-portal--handle-token))
         (request-path (desktop-portal--request-path connection token))
         (signal       nil)
         (deadline     nil)
         (subscription nil))
    (unwind-protect
         (progn
           (setf subscription
                 (desktop-portal-connection-subscribe
                  connection
                  :sender    +desktop-portal-destination+
                  :path      request-path
                  :interface +desktop-portal-request-interface+
                  :member    "Response"
                  :handler
                  (lambda (&key path interface member signature response results
                             malformed-p)
                    (cond
                      (malformed-p
                       (unless signal
                         (setf signal :malformed)))
                      ((and (equal path request-path)
                            (equal interface +desktop-portal-request-interface+)
                            (equal member "Response")
                            (equal signature "ua{sv}")
                            (integerp response)
                            (listp results))
                       (unless signal
                         (setf signal (list response results))))
                      (t
                       (unless signal
                         (setf signal :malformed)))))))
           (let ((handle    nil)
                 (settled-p nil))
             (unwind-protect
                  (progn
                    (setf handle
                          (desktop-portal--screenshot connection
                                                      :parent-window   parent-window
                                                      :token           token
                                                      :timeout-seconds timeout))
                    (unless (equal handle request-path)
                      (desktop-portal--fail
                       "The screenshot portal returned an unexpected request handle."))
                    (setf deadline (+ (funcall *desktop-portal-clock*) timeout))
                    (loop
                      (cond
                        ((eq signal :malformed)
                         (desktop-portal--fail
                          "The screenshot portal returned a malformed response."))
                        (signal
                         (let ((result (desktop-portal--accept-response
                                        signal destination)))
                           (setf settled-p t)
                           (return result)))
                        ((and cancelled-p (funcall cancelled-p))
                         (desktop-portal--close-request connection handle)
                         (setf settled-p t)
                         (return (list :status :cancelled)))
                        ((>= (funcall *desktop-portal-clock*) deadline)
                         (desktop-portal--close-request connection handle)
                         (setf settled-p t)
                         (return (list :status :cancelled)))
                        (t
                         (desktop-portal-connection-process connection)))))
               (unless settled-p
                 (when handle
                   (desktop-portal--close-request connection handle))))))
      (when subscription
        (desktop-portal-connection-unsubscribe connection subscription)))))

(-> desktop-portal--screenshot (t &key (:parent-window string) (:token string)
                                  (:timeout-seconds integer))
    (or null string))
(defun desktop-portal--screenshot (connection &key parent-window token timeout-seconds)
  "Invoke Screenshot and return the portal's request object path."
  (let ((reply (desktop-portal-connection-call
                connection
                :destination     +desktop-portal-destination+
                :path            +desktop-portal-path+
                :interface       +desktop-portal-screenshot-interface+
                :member          "Screenshot"
                :signature       "sa{sv}"
                :arguments       (list parent-window
                                       (list (cons "handle_token" token)
                                             (cons "modal" t)))
                :reply-signature "(o)"
                :timeout-seconds timeout-seconds)))
    (unless (and (= (length reply) 1) (stringp (first reply))
                 (plusp (length (first reply))))
      (desktop-portal--fail "The screenshot portal returned no request handle."))
    (first reply)))

(-> desktop-portal--close-request (t string) null)
(defun desktop-portal--close-request (connection request-path)
  "Ask the portal to close REQUEST-PATH, ignoring a failed close."
  (handler-case
      (desktop-portal-connection-call
       connection
       :destination     +desktop-portal-destination+
       :path            request-path
       :interface       +desktop-portal-request-interface+
       :member          "Close"
       :signature       ""
       :arguments       nil
       :reply-signature nil
       :timeout-seconds 5)
    (desktop-portal-error () nil))
  nil)

(-> desktop-portal--accept-response (list pathname) list)
(defun desktop-portal--accept-response (signal destination)
  "Interpret one Response signal, copying a successful image to DESTINATION."
  (destructuring-bind (response results) signal
    (if (zerop response)
        (let ((entry (assoc "uri" results :test #'string=)))
          (unless (and entry
                       (equal (second entry) "s")
                       (stringp (third entry))
                       (plusp (length (third entry))))
            (desktop-portal--fail
             "The screenshot portal returned a malformed response."))
          (let ((source (desktop-portal--uri-source (third entry))))
            (desktop-portal--copy-source source destination))
          (list :status :captured :pathname destination))
        (list :status :cancelled))))


;;;; -- Local Image URI --

(-> desktop-portal--hex-digit (character) (or null integer))
(defun desktop-portal--hex-digit (character)
  "Return CHARACTER's hexadecimal value, or NIL when it is not a hex digit."
  (cond
    ((digit-char-p character 16)
     (digit-char-p character 16))
    (t
     nil)))

(-> desktop-portal--percent-decode (string) (or null string))
(defun desktop-portal--percent-decode (string)
  "Decode STRING as UTF-8 percent-encoded path bytes without treating + as space."
  (handler-case
      (let ((octets (make-array (length string)
                                :element-type '(unsigned-byte 8)
                                :fill-pointer 0)))
        (loop with index = 0
              while (< index (length string))
              for character = (char string index)
              do (cond
                   ((char= character #\%)
                    (unless (< (+ index 2) (length string))
                      (desktop-portal--fail
                       "The screenshot portal returned an unreadable image location."))
                    (let ((high (desktop-portal--hex-digit (char string (1+ index))))
                          (low  (desktop-portal--hex-digit (char string (+ index 2)))))
                      (unless (and high low)
                        (desktop-portal--fail
                         "The screenshot portal returned an unreadable image location."))
                      (vector-push (+ (* 16 high) low) octets)
                      (incf index 3)))
                   (t
                    (loop for octet across
                          (sb-ext:string-to-octets (string character)
                                                   :external-format :utf-8)
                          do (vector-push octet octets))
                    (incf index))))
        (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8)))
                                 :external-format :utf-8))
    (desktop-portal-error (condition)
      (error condition))
    (error ()
      (desktop-portal--fail
       "The screenshot portal returned an unreadable image location."))))

(-> desktop-portal--uri-source (string) pathname)
(defun desktop-portal--uri-source (uri)
  "Return the local pathname URI names, refusing any other scheme or host."
  (unless (and (stringp uri)
               (uiop:string-prefix-p "file://" uri))
    (desktop-portal--fail
     "The screenshot portal returned an unreadable image location."))
  (let ((encoded (subseq uri (length "file://"))))
    (unless (and (plusp (length encoded)) (char= (char encoded 0) #\/))
      (desktop-portal--fail
       "The screenshot portal returned an unreadable image location."))
    (platform-file-uri-pathname
     *platform*
     (desktop-portal--percent-decode encoded))))


;;;; -- Private Copy --

(-> desktop-portal--ensure-private-ancestry (pathname) null)
(defun desktop-portal--ensure-private-ancestry (destination)
  "Create DESTINATION's absent parents and make every new directory user-only."
  (let ((missing nil))
    (loop for directory = (uiop:pathname-directory-pathname destination)
                     then (uiop:pathname-parent-directory-pathname directory)
          while directory
          while (null (platform-path-status *platform* directory
                                          :follow-links-p t))
          do (push directory missing)
          while (not (equal directory
                            (uiop:pathname-parent-directory-pathname directory))))
    (handler-case
        (platform-ensure-directories-exist *platform* destination)
      (platform-error ()
        (desktop-portal--fail
         "The screenshot image could not be stored.")))
    (dolist (directory missing)
      (handler-case
          (platform-make-private *platform* directory)
        (platform-error ()
          (desktop-portal--fail
           "The screenshot image could not be stored.")))))
  nil)

(-> desktop-portal--copy-source (pathname pathname) null)
(defun desktop-portal--copy-source (source destination)
  "Copy regular file SOURCE to absent DESTINATION and make the result private."
  (desktop-portal--ensure-private-ancestry destination)
  (let ((input  nil)
        (status nil))
    (handler-case
        (multiple-value-setq (input status)
          (platform-open-regular-file *platform* source :follow-links-p nil))
      (platform-error ()
        (desktop-portal--fail
         "The screenshot image is not a regular file.")))
    (unless (and input status (eq (platform-file-status-kind status) ':file))
      (when input (close input))
      (desktop-portal--fail
       "The screenshot image is not a regular file."))
    (let ((published-p nil)
          (created-p   nil))
      (unwind-protect
           (progn
             (let ((output nil))
               (handler-case
                   (setf output (platform-open-new-file *platform* destination
                                                        :mode #o600))
                 (platform-error ()
                   (desktop-portal--fail
                    "The screenshot image could not be stored.")))
               (setf created-p t)
               (unwind-protect
                    (handler-case
                        (progn
                          (uiop:copy-stream-to-stream
                           input output :element-type '(unsigned-byte 8))
                          (finish-output output))
                      (error ()
                        (desktop-portal--fail
                         "The screenshot image could not be stored.")))
                 (close output)))
             (handler-case
                 (platform-make-private *platform* destination)
               (platform-error ()
                 (desktop-portal--fail
                  "The screenshot image could not be stored.")))
             (setf published-p t))
        (when (and created-p (not published-p))
          (handler-case
              (platform-delete-file *platform* destination)
            (platform-error () nil)))
        (close input))))
  nil)


;;;; -- GVariant Text --

(-> desktop-portal--variant-text-string (string) string)
(defun desktop-portal--variant-text-string (string)
  "Quote STRING in GVariant text syntax."
  (with-output-to-string (output)
    (write-char #\' output)
    (loop for character across string
          do (case character
               (#\'
                (write-string "\\'" output))
               (#\\
                (write-string "\\\\" output))
               (t
                (write-char character output))))
    (write-char #\' output)))

(-> desktop-portal--variant-parameters ((or null string) list) t)
(defun desktop-portal--variant-parameters (signature arguments)
  "Build the GVariant parameters for SIGNATURE from ARGUMENTS."
  (cond
    ((equal signature "sa{sv}")
     (destructuring-bind (parent-window options) arguments
       (glib:variant-parse
        (glib:make-variant-type :type-string "(sa{sv})")
        (format nil "(~A, {~A})"
                (desktop-portal--variant-text-string parent-window)
                (format nil "~{~A~^, ~}"
                        (loop for (key . value) in options
                              collect (format nil "~A: <~A>"
                                              (desktop-portal--variant-text-string
                                               key)
                                              (cond
                                                ((stringp value)
                                                 (desktop-portal--variant-text-string
                                                  value))
                                                ((eq value t)
                                                 "true")
                                                ((null value)
                                                 "false")
                                                (t
                                                 (desktop-portal--fail
                                                  "Unsupported portal option value.")))))))
        nil nil)))
    ((or (null signature) (string= signature ""))
     nil)
    (t
     (desktop-portal--fail "Unsupported portal call signature."))))


;;;; -- Real Session Bus Connection --

(defvar *desktop-portal-handlers* (make-hash-table)
  "Signal handlers by the integer stored in a callback's user data.")

(defvar *desktop-portal-handler-counter* 0
  "The last signal handler identifier handed to a subscription.")

(defvar *desktop-portal-gio-loaded-p* nil
  "Whether the GIO and GLib shared libraries are loaded.")

(-> desktop-portal--load-gio () null)
(defun desktop-portal--load-gio ()
  "Load the GIO and GLib shared libraries once."
  (unless *desktop-portal-gio-loaded-p*
    (cffi:load-foreign-library "libgio-2.0.so.0")
    (cffi:load-foreign-library "libglib-2.0.so.0")
    (setf *desktop-portal-gio-loaded-p* t))
  nil)

(cffi:defcfun ("g_dbus_connection_signal_subscribe" %desktop-portal-subscribe)
    :uint
  (connection :pointer)
  (sender :pointer)
  (interface :string)
  (member :string)
  (object-path :pointer)
  (arg0 :pointer)
  (flags :uint)
  (callback :pointer)
  (user-data :pointer)
  (destroy :pointer))

(cffi:defcfun ("g_dbus_connection_signal_unsubscribe"
               %desktop-portal-unsubscribe)
    :void
  (connection :pointer)
  (subscription :uint))

(cffi:defcfun ("g_object_unref" %desktop-portal-object-unref) :void
  (object :pointer))

(cffi:defcfun ("g_variant_get_type_string" %desktop-portal-variant-type) :pointer
  (variant :pointer))

(cffi:defcfun ("g_variant_n_children" %desktop-portal-variant-count) :size
  (variant :pointer))

(cffi:defcfun ("g_variant_get_child_value" %desktop-portal-variant-child) :pointer
  (variant :pointer)
  (index :size))

(cffi:defcfun ("g_variant_get_variant" %desktop-portal-variant-value) :pointer
  (variant :pointer))

(cffi:defcfun ("g_variant_get_string" %desktop-portal-variant-string) :pointer
  (variant :pointer)
  (length :pointer))

(cffi:defcfun ("g_variant_get_uint32" %desktop-portal-variant-uint32) :uint32
  (variant :pointer))

(cffi:defcfun ("g_variant_get_boolean" %desktop-portal-variant-boolean) :int
  (variant :pointer))

(cffi:defcfun ("g_variant_unref" %desktop-portal-variant-unref) :void
  (variant :pointer))

(-> desktop-portal--pointer-text (t) (or null string))
(defun desktop-portal--pointer-text (pointer)
  "Return POINTER's C string, or NIL for a null pointer."
  (unless (cffi:null-pointer-p pointer)
    (cffi:foreign-string-to-lisp pointer)))

(-> desktop-portal--variant-type-text (t) string)
(defun desktop-portal--variant-type-text (variant)
  "Return VARIANT's type string, refusing a null variant."
  (or (desktop-portal--pointer-text (%desktop-portal-variant-type variant))
      (desktop-portal--fail
       "The screenshot portal returned a malformed response.")))

(-> desktop-portal--variant-scalar (t) list)
(defun desktop-portal--variant-scalar (variant)
  "Return VARIANT's (TYPE VALUE) for the scalar types portal results use."
  (let ((type (desktop-portal--variant-type-text variant)))
    (cond
      ((string= type "s")
       (list type (or (desktop-portal--pointer-text
                       (%desktop-portal-variant-string variant
                                                       (cffi:null-pointer)))
                      "")))
      ((string= type "u")
       (list type (%desktop-portal-variant-uint32 variant)))
      ((string= type "b")
       (list type (not (zerop (%desktop-portal-variant-boolean variant)))))
      (t
       (list type nil)))))

(-> desktop-portal--parse-result-entry (t) list)
(defun desktop-portal--parse-result-entry (entry)
  "Return one {sv} dictionary ENTRY as (KEY TYPE VALUE), releasing it."
  (unwind-protect
       (progn
         (unless (string= (desktop-portal--variant-type-text entry) "{sv}")
           (desktop-portal--fail
            "The screenshot portal returned a malformed response."))
         (let ((key-variant   (%desktop-portal-variant-child entry 0))
               (value-variant (%desktop-portal-variant-child entry 1)))
           (unwind-protect
                (let ((key   (or (desktop-portal--pointer-text
                                  (%desktop-portal-variant-string
                                   key-variant (cffi:null-pointer)))
                                 ""))
                      (boxed (%desktop-portal-variant-value value-variant)))
                  (unwind-protect
                       (destructuring-bind (type value)
                           (desktop-portal--variant-scalar boxed)
                         (list key type value))
                    (%desktop-portal-variant-unref boxed)))
             (%desktop-portal-variant-unref key-variant)
             (%desktop-portal-variant-unref value-variant))))
    (%desktop-portal-variant-unref entry)))

(-> desktop-portal--parse-results (t) list)
(defun desktop-portal--parse-results (dictionary)
  "Return DICTIONARY's a{sv} entries as (KEY TYPE VALUE) lists."
  (unless (string= (desktop-portal--variant-type-text dictionary) "a{sv}")
    (desktop-portal--fail
     "The screenshot portal returned a malformed response."))
  (loop for index below (%desktop-portal-variant-count dictionary)
        collect (desktop-portal--parse-result-entry
                 (%desktop-portal-variant-child dictionary index))))

(-> desktop-portal--parse-response (t) list)
(defun desktop-portal--parse-response (parameters)
  "Return a validated Response signal's (RESPONSE RESULTS) body."
  (unless (string= (desktop-portal--variant-type-text parameters) "(ua{sv})")
    (desktop-portal--fail
     "The screenshot portal returned a malformed response."))
  (unless (= (%desktop-portal-variant-count parameters) 2)
    (desktop-portal--fail
     "The screenshot portal returned a malformed response."))
  (let ((response-variant (%desktop-portal-variant-child parameters 0))
        (results-variant  (%desktop-portal-variant-child parameters 1)))
    (unwind-protect
         (let ((response (if (string= (desktop-portal--variant-type-text
                                       response-variant)
                                      "u")
                             (%desktop-portal-variant-uint32 response-variant)
                             (desktop-portal--fail
                              "The screenshot portal returned a malformed response."))))
           (list response (desktop-portal--parse-results results-variant)))
      (%desktop-portal-variant-unref response-variant)
      (%desktop-portal-variant-unref results-variant))))

(cffi:defcallback desktop-portal--signal-callback :void
    ((connection :pointer) (sender :pointer) (path :pointer) (interface :pointer)
     (member :pointer) (parameters :pointer) (user-data :pointer))
  (declare (ignore connection sender))
  (let ((handler (gethash (cffi:pointer-address user-data)
                          *desktop-portal-handlers*)))
    (when handler
      (handler-case
          (let ((body (desktop-portal--parse-response parameters)))
            (funcall handler
                     :path      (desktop-portal--pointer-text path)
                     :interface (desktop-portal--pointer-text interface)
                     :member    (desktop-portal--pointer-text member)
                     :signature "ua{sv}"
                     :response  (first body)
                     :results   (second body)))
        (error ()
          (funcall handler :malformed-p t))))))

(defstruct (desktop-portal-gio-connection
            (:constructor %make-desktop-portal-gio-connection))
  "A GDBus session bus connection and the main context that dispatches it."
  (object nil)
  (pointer (cffi:null-pointer))
  (context nil)
  (subscriptions nil))

(-> desktop-portal-connection-open () t)
(defun desktop-portal-connection-open ()
  "Connect to the session bus on the current thread's main context."
  (desktop-portal--load-gio)
  (let ((context (glib:make-main-context)))
    (glib:main-context-push-thread-default context)
    (handler-case
        (multiple-value-bind (connection error)
            (handler-case
                (gio:bus-get-sync gio:+bus-type-session+ nil)
              (error ()
                (desktop-portal--fail
                 "The desktop session bus is unavailable.")))
          (when (or error (null connection))
            (desktop-portal--fail "The desktop session bus is unavailable."))
          (%make-desktop-portal-gio-connection
           :object  connection
           :pointer (gir-wrapper:object-pointer connection)
           :context context))
      (error (condition)
        (glib:main-context-pop-thread-default context)
        (glib:main-context-unref context)
        (error condition)))))

(defmethod desktop-portal-connection-unique-name
    ((connection desktop-portal-gio-connection))
  "Return the GDBus connection's unique session bus name."
  (or (gio:dbus-connection-unique-name (desktop-portal-gio-connection-object
                                        connection))
      ""))

(defmethod desktop-portal-connection-call
    ((connection desktop-portal-gio-connection)
     &key destination path interface member signature arguments reply-signature
     (timeout-seconds 120))
  "Call MEMBER on the session bus and return its reply values."
  (let ((parameters (desktop-portal--variant-parameters signature arguments))
        (reply-type (and reply-signature
                         (glib:make-variant-type :type-string reply-signature))))
    (unwind-protect
         (multiple-value-bind (reply error)
             (handler-case
                 (gio:dbus-connection-call-sync
                  (desktop-portal-gio-connection-object connection)
                  destination path interface member parameters reply-type
                  gio:+dbus-call-flags-none+ (* 1000 timeout-seconds) nil)
               (error ()
                 (desktop-portal--fail "The screenshot portal did not answer.")))
           (when (or error (null reply))
             (desktop-portal--fail "The screenshot portal did not answer."))
           (unwind-protect
                (cond
                  ((null reply-type)
                   nil)
                  ((string= reply-signature "(o)")
                   (let ((value (glib:variant-get-child-value reply 0)))
                     (unwind-protect
                          (list (glib:variant-string value))
                       (glib:variant-unref value))))
                  (t
                   nil))
             (glib:variant-unref reply)))
      (when parameters
        (glib:variant-unref parameters))
      (when reply-type
        (glib:variant-type-free reply-type)))))

(defmethod desktop-portal-connection-subscribe
    ((connection desktop-portal-gio-connection)
     &key sender path interface member handler)
  "Subscribe HANDLER to signals from SENDER on PATH."
  (let* ((subscription   (incf *desktop-portal-handler-counter*))
         (sender-pointer (cffi:foreign-string-alloc sender))
         (path-pointer   (cffi:foreign-string-alloc path)))
    (setf (gethash subscription *desktop-portal-handlers*) handler)
    (unwind-protect
         (let ((id (%desktop-portal-subscribe
                    (desktop-portal-gio-connection-pointer connection)
                    sender-pointer
                    interface
                    member
                    path-pointer
                    (cffi:null-pointer)
                    0
                    (cffi:callback desktop-portal--signal-callback)
                    (cffi:make-pointer subscription)
                    (cffi:null-pointer))))
           (push (list id subscription)
                 (desktop-portal-gio-connection-subscriptions connection))
           id)
      (cffi:foreign-string-free sender-pointer)
      (cffi:foreign-string-free path-pointer))))

(defmethod desktop-portal-connection-unsubscribe
    ((connection desktop-portal-gio-connection) subscription)
  "Stop the GDBus subscription identified by SUBSCRIPTION."
  (let ((entry (assoc subscription
                      (desktop-portal-gio-connection-subscriptions connection))))
    (when entry
      (%desktop-portal-unsubscribe
       (desktop-portal-gio-connection-pointer connection) (first entry))
      (setf (desktop-portal-gio-connection-subscriptions connection)
            (remove subscription
                    (desktop-portal-gio-connection-subscriptions connection)
                    :key #'second))
      (remhash (second entry) *desktop-portal-handlers*)))
  nil)

(defmethod desktop-portal-connection-process
    ((connection desktop-portal-gio-connection))
  "Dispatch one batch of pending GDBus events and yield briefly."
  (glib:main-context-iteration (desktop-portal-gio-connection-context connection)
                               nil)
  ;; A portal consent interaction may take minutes; a short poll keeps the
  ;; deadline responsive without owning the GTK or socket-reader loops.
  (sleep 0.02)
  nil)

(defmethod desktop-portal-connection-close
    ((connection desktop-portal-gio-connection))
  "Unsubscribe, release the GDBus connection, and unref its context."
  (dolist (entry (desktop-portal-gio-connection-subscriptions connection))
    (handler-case
        (%desktop-portal-unsubscribe
         (desktop-portal-gio-connection-pointer connection) (first entry))
      (error () nil))
    (remhash (second entry) *desktop-portal-handlers*))
  (setf (desktop-portal-gio-connection-subscriptions connection) nil)
  (unless (cffi:null-pointer-p (desktop-portal-gio-connection-pointer connection))
    (%desktop-portal-object-unref
     (desktop-portal-gio-connection-pointer connection))
    (setf (desktop-portal-gio-connection-pointer connection)
          (cffi:null-pointer)))
  (let ((context (desktop-portal-gio-connection-context connection)))
    (when context
      (glib:main-context-pop-thread-default context)
      (glib:main-context-unref context)
      (setf (desktop-portal-gio-connection-context connection) nil)))
  nil)
