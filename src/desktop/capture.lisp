(in-package #:autolith)

;;;; -- Desktop Capture Service --

(defparameter *desktop-capture-directory-prefix* "capture-"
  "The relative directory prefix one portal request may write beneath the root.")

(defparameter *desktop-capture-image-filename* "screen.png"
  "The only file name one portal request may produce.")

(defparameter *desktop-capture-name-limit* 256
  "The longest capture identifier or relative directory the service admits.")

(defstruct (desktop-capture-entry (:constructor %make-desktop-capture-entry))
  "One capture request and the private directory it owns."
  (identifier          nil :type (or null string))
  (relative-directory  nil :type (or null string))
  (request-directory   nil :type (or null pathname))
  (state               :pending :type keyword)
  (pathname            nil :type (or null pathname))
  (portal-pending-p    nil :type boolean)
  (cancel-p            nil :type boolean)
  (local-p             nil :type boolean))

(defclass desktop-capture-service ()
  ((capture-root
    :initarg       :capture-root
    :reader        desktop-capture-service-capture-root
    :type          (or null pathname)
    :documentation "The canonical private directory requests write beneath, or NIL.")
   (portal
    :initarg       :portal
    :initform      nil
    :accessor      desktop-capture-service--portal
    :documentation "The portal adapter the worker owns, once it is available.")
   (portal-function
    :initarg       :portal-function
    :initform      nil
    :reader        desktop-capture-service--portal-function
    :documentation "Creates the worker's portal adapter on the worker's own thread.")
   (send-event
    :initarg       :send-event
    :initform      nil
    :accessor      desktop-capture-service--send-event
    :documentation "Receives one correlated capture reply on the worker.")
   (lock
    :initform      (make-lock "Autolith desktop capture service")
    :reader        desktop-capture-service--lock
    :documentation "Guards admission, state and the worker queue.")
   (condition
    :initform      (make-condition-variable :name "Autolith desktop capture service")
    :reader        desktop-capture-service--condition
    :documentation "Signals queue, readiness and terminal state changes.")
   (queue
    :initform      nil
    :accessor      desktop-capture-service--queue
    :documentation "Worker items in the order callbacks enqueued them.")
   (captures
    :initform      (make-hash-table :test #'equal)
    :reader        desktop-capture-service--captures
    :documentation "Tracked captures by the identifier the channel answers.")
   (closed-p
    :initform      nil
    :accessor      desktop-capture-service--closed-p
    :type          boolean
    :documentation "Whether the service stopped admitting work.")
   (ready-p
    :initform      nil
    :accessor      desktop-capture-service--ready-p
    :type          boolean
    :documentation "Whether startup cleanup finished and the root may be advertised.")
   (worker
    :initform      nil
    :accessor      desktop-capture-service--worker
    :documentation "The one thread that owns portal and directory operations."))
  (:documentation
   "One desktop process's portal captures and their private directory lifetimes."))


;;;; -- Private Root --

(-> desktop-capture-service--configuration (t) configuration)
(defun desktop-capture-service--configuration (profile)
  "Return PROFILE's configuration."
  (if (typep profile 'desktop-profile)
      (desktop-profile-configuration profile)
      profile))

(-> desktop-capture-service--negotiate-root (t) (option pathname))
(defun desktop-capture-service--negotiate-root (profile)
  "Create and return the canonical private capture root, or NIL when unavailable.

A root that cannot be created, is not an owned private directory, or resolves
through a symbolic link is not advertised to any channel."
  (handler-case
      (let* ((configuration (desktop-capture-service--configuration profile))
             (directory     (uiop:ensure-directory-pathname
                             (merge-pathnames "captures/"
                                              (config :cache-root configuration)))))
        (ensure-directories-exist directory)
        (platform-make-private *platform* directory)
        (let ((status (platform-path-status *platform* directory :follow-links-p nil)))
          (when (and status
                     (eq (platform-file-status-kind status) :directory)
                     (platform-file-status-owned-p status)
                     (platform-file-status-private-p status))
            (let ((canonical (uiop:ensure-directory-pathname
                              (platform-truename *platform* directory))))
              (when (equal (uiop:native-namestring canonical)
                           (uiop:native-namestring directory))
                canonical)))))
    (error ()
      nil)))

(-> desktop-capture-service-available-p (desktop-capture-service) boolean)
(defun desktop-capture-service-available-p (service)
  "Return whether SERVICE has a private root it may advertise."
  (not (null (desktop-capture-service-capture-root service))))


;;;; -- Request Syntax --
(-> desktop-capture-name-character-p (character) boolean)
(defun desktop-capture-name-character-p (character)
  "Return whether CHARACTER is safe inside a capture identifier or directory."
  (or (alphanumericp character)
      (not (null (find character "-._")))))

(-> desktop-capture-identifier-p (t) boolean)
(defun desktop-capture-identifier-p (value)
  "Return whether VALUE is a bounded capture identifier this service may echo."
  (and (stringp value)
       (plusp (length value))
       (<= (length value) *desktop-capture-name-limit*)
       (every #'desktop-capture-name-character-p value)))

(-> desktop-capture-relative-directory-p (t) boolean)
(defun desktop-capture-relative-directory-p (value)
  "Return whether VALUE is one legal request directory beneath the private root.

Only one portable component with the capture prefix is accepted, so validation
happens before any directory or file is created."
  (and (stringp value)
       (<= (length value) *desktop-capture-name-limit*)
       (uiop:string-prefix-p *desktop-capture-directory-prefix* value)
       (> (length value) (length *desktop-capture-directory-prefix*))
       (every #'desktop-capture-name-character-p value)
       (alphanumericp (char value (length *desktop-capture-directory-prefix*)))))

(-> desktop-capture-service--request-directory
    (desktop-capture-service string)
    (option pathname))
(defun desktop-capture-service--request-directory (service directory)
  "Return DIRECTORY's canonical request directory beneath SERVICE's root, or NIL."
  (let ((root (desktop-capture-service-capture-root service)))
    (when (and root (desktop-capture-relative-directory-p directory))
      (let ((pathname
              (uiop:ensure-directory-pathname
               (merge-pathnames
                (make-pathname :directory (list :relative directory))
                root))))
        (when (equal (uiop:native-namestring pathname)
                     (concatenate 'string
                                  (uiop:native-namestring root)
                                  directory
                                  "/"))
          pathname)))))

(-> desktop-capture-service--tracked-directory-p
    (desktop-capture-service pathname)
    boolean)
(defun desktop-capture-service--tracked-directory-p (service directory)
  "Return whether DIRECTORY is one request directory directly beneath SERVICE's root."
  (let ((root (desktop-capture-service-capture-root service)))
    (when (and root directory)
      (let* ((root-name      (uiop:native-namestring root))
             (directory-name (uiop:native-namestring directory)))
        (and (uiop:string-prefix-p root-name directory-name)
             (let ((relative (subseq directory-name (length root-name))))
               (and (plusp (length relative))
                    (char= (char relative (1- (length relative))) #\/)
                    (desktop-capture-relative-directory-p
                     (subseq relative 0 (1- (length relative)))))))))))


;;;; -- Directory Lifetimes --

(-> desktop-capture-service--status (pathname) (option platform-file-status))
(defun desktop-capture-service--status (pathname)
  "Return PATHNAME's status without following a final symbolic link, or NIL."
  (handler-case
      (platform-path-status *platform* pathname :follow-links-p nil)
    (platform-error ()
      nil)))

(-> desktop-capture-service--delete-directory
    (desktop-capture-service (option pathname))
    null)
(defun desktop-capture-service--delete-directory (service directory)
  "Delete one tracked request directory beneath SERVICE's private root."
  (when (and directory
             (desktop-capture-service--tracked-directory-p service directory))
    (let ((status (desktop-capture-service--status directory)))
      (when (and status (eq (platform-file-status-kind status) :directory))
        (handler-case
            (platform-delete-directory-tree *platform* directory
                                            :validate          t
                                            :if-does-not-exist :ignore)
          (error ()
            nil)))))
  nil)

(-> desktop-capture-service--cleanup-stale
    (desktop-capture-service &key (:except list))
    null)
(defun desktop-capture-service--cleanup-stale (service &key except)
  "Remove stale request directories directly beneath SERVICE's private root.

EXCEPT names directories a non-terminal cleanup must keep, such as the
composer-owned local capture that survives a reconnect or channel switch."
  (let ((root (desktop-capture-service-capture-root service)))
    (when root
      (handler-case
          (multiple-value-bind (names more)
              (platform-list-directory *platform* root)
            (declare (ignore more))
            (dolist (name names)
              (unless (member name except :test #'equal)
                (let ((directory (desktop-capture-service--request-directory
                                  service name)))
                  (when directory
                    (desktop-capture-service--delete-directory service directory))))))
        (platform-error ()
          nil))))
  nil)

(-> desktop-capture-service--captured-image-path
    (pathname)
    (option pathname))
(defun desktop-capture-service--captured-image-path (directory)
  "Return DIRECTORY's validated exact screen.png, or NIL.

The image must be a regular file reached without a symbolic link, at the exact
canonical path, and must pass the existing image inspection on this worker."
  (let ((pathname (merge-pathnames *desktop-capture-image-filename* directory)))
    (let ((status (desktop-capture-service--status pathname)))
      (when (and status
                 (eq (platform-file-status-kind status) :file)
                 (equal (uiop:native-namestring pathname)
                        (concatenate 'string
                                     (uiop:native-namestring directory)
                                     *desktop-capture-image-filename*))
                 (handler-case
                     (equal (uiop:native-namestring
                             (platform-truename *platform* directory))
                            (uiop:native-namestring directory))
                   (platform-error ()
                     nil))
                 (handler-case
                     (equal (uiop:native-namestring
                             (platform-truename *platform* pathname))
                            (uiop:native-namestring pathname))
                   (platform-error ()
                     nil)))
        (handler-case
            (progn
              (image-input-validate-pathname pathname)
              pathname)
          (error ()
            nil))))))


;;;; -- Worker Ownership --

(-> desktop-capture-service--enqueue (desktop-capture-service list) null)
(defun desktop-capture-service--enqueue (service item)
  "Append ITEM to SERVICE's worker queue unless the service is closed."
  (with-lock-held ((desktop-capture-service--lock service))
    (unless (desktop-capture-service--closed-p service)
      (push item (desktop-capture-service--queue service))
      (condition-notify (desktop-capture-service--condition service))))
  nil)

(-> desktop-capture-service--ensure-portal (desktop-capture-service) (option desktop-portal))
(defun desktop-capture-service--ensure-portal (service)
  "Return SERVICE's portal, creating it once on the capture worker.

The slot is worker-owned, so creation runs outside the service lock; a first
D-Bus connection must not block reader requests or releases."
  (or (desktop-capture-service--portal service)
      (let ((function (desktop-capture-service--portal-function service)))
        (when function
          (let ((portal (handler-case (funcall function) (error () nil))))
            (when portal
              (setf (desktop-capture-service--portal service) portal))
            portal)))))

(-> desktop-capture-service-set-sender
    (desktop-capture-service (option function))
    null)
(defun desktop-capture-service-set-sender (service sender)
  "Point SERVICE's replies at the subscription that currently owns it."
  (with-lock-held ((desktop-capture-service--lock service))
    (setf (desktop-capture-service--send-event service) sender))
  nil)

(-> desktop-capture-service--send (desktop-capture-service list) null)
(defun desktop-capture-service--send (service packet)
  "Send one correlated PACKET without letting a closed transport stop the worker."
  (let ((send (with-lock-held ((desktop-capture-service--lock service))
                (desktop-capture-service--send-event service))))
    (when send
      (handler-case
          (funcall send packet)
        (error ()
          nil))))
  nil)

(-> desktop-capture-service--settle
    (desktop-capture-service desktop-capture-entry
     &key (:state keyword) (:pathname (option pathname)))
    null)
(defun desktop-capture-service--settle (service entry &key state pathname)
  "Record ENTRY's terminal STATE and wake its local waiter."
  (with-lock-held ((desktop-capture-service--lock service))
    (setf (desktop-capture-entry-state entry) state
          (desktop-capture-entry-pathname entry) pathname)
    (unless (eq state :captured)
      (remhash (desktop-capture-entry-identifier entry)
               (desktop-capture-service--captures service)))
    (sb-thread:condition-broadcast (desktop-capture-service--condition service)))
  nil)

(-> desktop-capture-service--reply
    (desktop-capture-service desktop-capture-entry
     &key (:succeeded-p boolean) (:pathname (option pathname)))
    list)
(defun desktop-capture-service--reply (service entry &key succeeded-p pathname)
  "Return the one correlated answer for ENTRY."
  (declare (ignore service))
  (list* :captured
         :id          (make-identifier)
         :capture     (desktop-capture-entry-identifier entry)
         :succeeded-p succeeded-p
         (when succeeded-p
           (list :pathname (uiop:native-namestring pathname)))))

(-> desktop-capture-service--capture-entry
    (desktop-capture-service desktop-capture-entry)
    null)
(defun desktop-capture-service--capture-entry (service entry)
  "Run ENTRY's one portal interaction and answer or settle it exactly once."
  (let ((directory (desktop-capture-entry-request-directory entry)))
    (when (desktop-capture-entry-cancel-p entry)
      (desktop-capture-service--delete-directory service directory)
      (desktop-capture-service--settle service entry :state :released)
      (return-from desktop-capture-service--capture-entry nil))
    (with-lock-held ((desktop-capture-service--lock service))
      (setf (desktop-capture-entry-state entry) :capturing
            (desktop-capture-entry-portal-pending-p entry) t))
    (desktop-capture-service--delete-directory service directory)
    (let* ((portal      (desktop-capture-service--ensure-portal service))
           (destination (merge-pathnames *desktop-capture-image-filename*
                                         directory))
           (result
             (when portal
               (handler-case
                   (desktop-portal-capture
                    portal destination
                    :cancelled-p
                    (lambda ()
                      (or (desktop-capture-entry-cancel-p entry)
                          (with-lock-held ((desktop-capture-service--lock service))
                            (desktop-capture-service--closed-p service)))))
                 (error ()
                   nil))))
           (pathname
             (when (and result
                        (eq (getf result :status) :captured)
                        (equal (getf result :pathname) destination))
               (desktop-capture-service--captured-image-path directory))))
      (with-lock-held ((desktop-capture-service--lock service))
        (setf (desktop-capture-entry-portal-pending-p entry) nil))
      (if pathname
          (progn
            (desktop-capture-service--settle service entry :state :captured :pathname pathname)
            (unless (desktop-capture-entry-local-p entry)
              (desktop-capture-service--send
               service
               (desktop-capture-service--reply service entry :succeeded-p t :pathname pathname))))
          (progn
            (desktop-capture-service--delete-directory service directory)
            (desktop-capture-service--settle service entry :state :released)
            (unless (desktop-capture-entry-local-p entry)
              (desktop-capture-service--send
               service
               (desktop-capture-service--reply service entry :succeeded-p nil)))))))
  nil)

(-> desktop-capture-service--release-entry
    (desktop-capture-service string)
    null)
(defun desktop-capture-service--release-entry (service identifier)
  "Forget IDENTIFIER and delete its tracked directory if it remains."
  (let ((entry nil))
    (with-lock-held ((desktop-capture-service--lock service))
      (setf entry (gethash identifier (desktop-capture-service--captures service))))
    (when entry
      (desktop-capture-service--delete-directory
       service (desktop-capture-entry-request-directory entry))
      (desktop-capture-service--settle service entry :state :released)))
  nil)

(-> desktop-capture-service--cleanup-entries
    (desktop-capture-service boolean)
    null)
(defun desktop-capture-service--cleanup-entries (service all-p)
  "Delete tracked request directories, keeping composer captures unless ALL-P.

A non-terminal reconnect or channel switch owns no composer attachment, so the
local capture must survive its cleanup. Terminal service close uses ALL-P."
  (let ((entries nil) (keep nil))
    (with-lock-held ((desktop-capture-service--lock service))
      (loop for entry being the hash-values
              of (desktop-capture-service--captures service)
            do (if (and (not all-p)
                        (desktop-capture-entry-local-p entry))
                   (push (desktop-capture-entry-relative-directory entry) keep)
                   (progn
                     (setf (desktop-capture-entry-cancel-p entry) t
                           (desktop-capture-entry-state entry) :released
                           (desktop-capture-entry-pathname entry) nil)
                     (remhash (desktop-capture-entry-identifier entry)
                              (desktop-capture-service--captures service))
                     (push entry entries))))
      (sb-thread:condition-broadcast (desktop-capture-service--condition service)))
    (dolist (entry entries)
      (desktop-capture-service--delete-directory
       service (desktop-capture-entry-request-directory entry)))
    (desktop-capture-service--cleanup-stale service :except keep))
  nil)

(-> desktop-capture-service--process (desktop-capture-service cons) null)
(defun desktop-capture-service--process (service item)
  "Run one queued ITEM on the capture worker."
  (case (first item)
    (:capture
     (desktop-capture-service--capture-entry service (second item)))
    (:release
     (desktop-capture-service--release-entry service (second item)))
    (:cleanup
     (desktop-capture-service--cleanup-entries service (second item))))
  nil)

(-> desktop-capture-service--worker-main (desktop-capture-service) null)
(defun desktop-capture-service--worker-main (service)
  "Own all portal, validation and deletion work until the service stops."
  (desktop-capture-service--cleanup-stale service)
  (with-lock-held ((desktop-capture-service--lock service))
    (setf (desktop-capture-service--ready-p service) t)
    (sb-thread:condition-broadcast (desktop-capture-service--condition service)))
  (loop
    (let ((item nil))
      (with-lock-held ((desktop-capture-service--lock service))
        (loop while (null (desktop-capture-service--queue service))
              do (condition-wait (desktop-capture-service--condition service)
                                 (desktop-capture-service--lock service)))
        (setf item (pop (desktop-capture-service--queue service))))
      (when (eq (first item) :stop)
        (desktop-capture-service--cleanup-entries service t)
        (return))
      (handler-case
          (desktop-capture-service--process service item)
        (error ()
          nil))))
  nil)


;;;; -- Service Lifecycle --

(-> desktop-capture-service-create
    (t (option desktop-portal) &key (:send-event (option function))
     (:portal-function (option function)))
    desktop-capture-service)
(defun desktop-capture-service-create
    (profile portal &key send-event portal-function)
  "Create PROFILE's capture service over PORTAL or PORTAL-FUNCTION.

Reader and GTK callbacks never create a portal: PORTAL-FUNCTION runs on the
service worker, once, before its first capture. A missing or failed private
root leaves the service unadvertised."
  (let* ((root (desktop-capture-service--negotiate-root profile))
         (service
           (make-instance 'desktop-capture-service
                          :capture-root    root
                          :portal          portal
                          :portal-function portal-function
                          :send-event      send-event)))
    (when root
      (setf (desktop-capture-service--worker service)
            (sb-thread:make-thread
             (lambda () (desktop-capture-service--worker-main service))
             :name "Autolith desktop capture worker"))
      (with-lock-held ((desktop-capture-service--lock service))
        (loop until (desktop-capture-service--ready-p service)
              do (condition-wait (desktop-capture-service--condition service)
                                 (desktop-capture-service--lock service)))))
    service))

(-> desktop-capture-service-request
    (desktop-capture-service t t)
    null)
(defun desktop-capture-service-request (service capture-id relative-directory)
  "Record CAPTURE-ID's request to write RELATIVE-DIRECTORY, for the worker.

Only validation and queueing happen here; the caller is typically a transport
reader callback. Invalid, duplicate and untracked-directory requests are
ignored before anything is created."
  (let ((directory (and (desktop-capture-identifier-p capture-id)
                        (desktop-capture-service--request-directory
                         service relative-directory))))
    (when directory
      (with-lock-held ((desktop-capture-service--lock service))
        (unless (or (desktop-capture-service--closed-p service)
                    (gethash capture-id (desktop-capture-service--captures service))
                    (loop for entry being the hash-values
                            of (desktop-capture-service--captures service)
                          thereis (equal
                                   (desktop-capture-entry-relative-directory entry)
                                   relative-directory)))
          (let ((entry (%make-desktop-capture-entry
                        :identifier         capture-id
                        :relative-directory relative-directory
                        :request-directory  directory)))
            (setf (gethash capture-id (desktop-capture-service--captures service))
                  entry)
            (push (list :capture entry) (desktop-capture-service--queue service))
            (condition-notify (desktop-capture-service--condition service)))))))
  nil)

(-> desktop-capture-service-release (desktop-capture-service t) null)
(defun desktop-capture-service-release (service capture-id)
  "Release CAPTURE-ID's private directory after its terminal outcome.

Repeated release is harmless. Releasing a capture that is still pending sets
its cancellation flag so the worker never starts a portal interaction."
  (when (desktop-capture-identifier-p capture-id)
    (with-lock-held ((desktop-capture-service--lock service))
      (let ((entry (gethash capture-id
                            (desktop-capture-service--captures service))))
        (when entry
          (setf (desktop-capture-entry-cancel-p entry) t)))
      (unless (desktop-capture-service--closed-p service)
        (push (list :release capture-id) (desktop-capture-service--queue service))
        (condition-notify (desktop-capture-service--condition service)))))
  nil)

(-> desktop-capture-service-cleanup (desktop-capture-service) null)
(defun desktop-capture-service-cleanup (service)
  "Reclaim pending and stale server requests without invoking the portal.

Composer-owned local captures survive this cleanup so a reconnect or channel
switch does not invalidate a visible preview; only explicit release deletes
them before the service closes."
  (with-lock-held ((desktop-capture-service--lock service))
    (unless (desktop-capture-service--closed-p service)
      (loop for entry being the hash-values
              of (desktop-capture-service--captures service)
            unless (desktop-capture-entry-local-p entry)
              do (setf (desktop-capture-entry-cancel-p entry) t))
      (when (desktop-capture-service--worker service)
        (push (list :cleanup nil) (desktop-capture-service--queue service))
        (condition-notify (desktop-capture-service--condition service)))))
  nil)

(-> desktop-capture-service-capture-local
    (desktop-capture-service)
    (option list))
(defun desktop-capture-service-capture-local (service)
  "Capture one local image for the composer and return its identifier and path.

The caller must not be a reader or GTK callback; it waits for the worker's one
portal interaction. The service retains the image until RELEASE deletes it."
  (let ((capture-id (make-identifier))
        (directory  (format nil "~A~A"
                            *desktop-capture-directory-prefix*
                            (make-identifier)))
        (entry      nil))
    (let ((request-directory
            (desktop-capture-service--request-directory service directory)))
      (when request-directory
        (with-lock-held ((desktop-capture-service--lock service))
          (unless (desktop-capture-service--closed-p service)
            (setf entry (%make-desktop-capture-entry
                         :identifier         capture-id
                         :relative-directory directory
                         :request-directory  request-directory
                         :local-p            t))
            (setf (gethash capture-id (desktop-capture-service--captures service))
                  entry)
            (push (list :capture entry) (desktop-capture-service--queue service))
            (condition-notify (desktop-capture-service--condition service))))))
    (when entry
      (with-lock-held ((desktop-capture-service--lock service))
        (loop until (member (desktop-capture-entry-state entry)
                            '(:captured :released))
              do (condition-wait (desktop-capture-service--condition service)
                                 (desktop-capture-service--lock service)))
        (when (eq (desktop-capture-entry-state entry) :captured)
          (list :id       capture-id
                :pathname (uiop:native-namestring
                           (desktop-capture-entry-pathname entry))))))))

(-> desktop-capture-service-close (desktop-capture-service) null)
(defun desktop-capture-service-close (service)
  "Stop the worker after deleting every private request directory it owns."
  (let ((worker (desktop-capture-service--worker service))
        (stop-p nil))
    (with-lock-held ((desktop-capture-service--lock service))
      (unless (desktop-capture-service--closed-p service)
        (setf (desktop-capture-service--closed-p service) t
              stop-p t)
        (loop for entry being the hash-values
                of (desktop-capture-service--captures service)
              do (setf (desktop-capture-entry-cancel-p entry) t))
        (push (list :stop) (desktop-capture-service--queue service))
        (condition-notify (desktop-capture-service--condition service))))
    (when (and stop-p worker (not (eq (current-thread) worker)))
      (sb-thread:join-thread worker)))
  nil)
