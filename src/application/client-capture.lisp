(in-package #:autolith)

;;;; -- Client Screen Capture --

;;; A desktop client that said when it attached that it captures says where it
;;; may write, as a canonical private directory. The channel then sends it
;;;
;;;   (:capture :id ID :directory RELATIVE-DIRECTORY)
;;;
;;; and the client writes exactly RELATIVE-DIRECTORY/screen.png beneath that
;;; directory and answers with its own command identifier, the same capture
;;; identifier, and the absolute pathname it wrote:
;;;
;;;   (:captured :id N :capture ID :succeeded-p BOOLEAN
;;;    [:pathname PATH] [:metadata METADATA] [:text TEXT])
;;;
;;; The channel accepts only the exact canonical screen.png path it asked for,
;;; over the attachment that was asked, and then prepares it with the existing
;;; image pipeline. A refusal or portal cancellation is a normal NIL. The
;;; channel releases the client's temporary after every terminal outcome.

(define-condition client-capture-error (tool-error)
  ()
  (:default-initargs :tool-name "screen.capture")
  (:documentation "No desktop captured the screen the channel asked it for.

The code is :NO-CLIENT, :AMBIGUOUS-CLIENT, :BUSY, :CLIENT-LEFT, :TIMEOUT
or :CANCELLED."))

(-> client-capture--fail (keyword string) nil)
(defun client-capture--fail (code message)
  "Signal CLIENT-CAPTURE-ERROR with CODE and MESSAGE."
  (error 'client-capture-error :code code :message message))

(defparameter *client-capture-seconds* 120
  "How long a channel waits for a desktop to answer a screen capture.")

(defparameter *client-capture-poll-seconds* 0.25
  "How often a waiting capture checks for cancellation, a client that left and its deadline.")

(defparameter *client-capture-text-character-limit* 2000
  "The longest safe client report retained from one capture answer.")

(defparameter *client-capture-metadata-length-limit* 64
  "The largest portable metadata property list one capture answer may carry.")


;;;; -- Pending Capture --

(defclass client-capture ()
  ((identifier
    :initarg       :identifier
    :initform      (make-identifier)
    :reader        client-capture-identifier
    :type          non-empty-string
    :documentation "The identifier the desktop answers this capture by.")
   (attachment
    :initarg       :attachment
    :reader        client-capture-attachment
    :type          image-daemon:attachment
    :documentation "The exact attachment asked to capture.")
   (root
    :initarg       :root
    :reader        client-capture-root
    :type          pathname
    :documentation "The canonical private directory negotiated at attachment.")
   (directory
    :initarg       :directory
    :reader        client-capture-directory
    :type          string
    :documentation "The request-relative directory the desktop may write beneath.")
   (request-directory
    :initarg       :request-directory
    :reader        client-capture-request-directory
    :type          pathname
    :documentation "The canonical directory the desktop may write beneath the root.")
   (pathname
    :initarg       :pathname
    :reader        client-capture-pathname
    :type          pathname
    :documentation "The exact canonical screen.png path this capture may produce.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith client capture")
    :reader        client-capture-condition-variable
    :documentation "Signaled when the desktop answers or the capture is released.")
   (answer
    :initform      nil
    :accessor      client-capture-answer
    :type          (or null list (eql :released))
    :documentation "The desktop's (:succeeded-p ... :pathname ...) answer, :RELEASED, or NIL."))
  (:documentation "One screen capture a channel waits for a desktop to finish."))

(-> client-capture--expected-directory (pathname string) pathname)
(defun client-capture--expected-directory (root directory)
  "Return DIRECTORY beneath ROOT as an absolute directory pathname."
  (uiop:ensure-directory-pathname
   (merge-pathnames (make-pathname :directory (list :relative directory)) root)))


;;;; -- Capture Root Negotiation --

(-> client-capture--status (pathname) (option platform-file-status))
(defun client-capture--status (pathname)
  "Return PATHNAME's status without following a final symbolic link, or NIL when absent."
  (handler-case
      (platform-path-status *platform* pathname :follow-links-p nil)
    (platform-error ()
      nil)))

(-> client-capture--canonical-directory-p (pathname) boolean)
(defun client-capture--canonical-directory-p (pathname)
  "Return true when PATHNAME is its own canonical name without following links."
  (handler-case
      (and (equal (uiop:native-namestring
                   (uiop:ensure-directory-pathname
                    (platform-truename *platform* pathname)))
                  (uiop:native-namestring
                   (uiop:ensure-directory-pathname pathname)))
           t)
    (platform-error ()
      nil)))

(-> client-capture--root (t) pathname)
(defun client-capture--root (location)
  "Return LOCATION as the canonical private directory a capture-capable attachment reported.

Signal WORLD-TERMINAL-ERROR when it is absent, relative, non-canonical, a
symbolic link, not a directory, or reachable by another user."
  (let ((directory (handler-case
                       (and (non-empty-string-p location)
                            (uiop:ensure-directory-pathname
                             (platform-pathname location)))
                     (error () nil))))
    (unless (and directory
                 (uiop:absolute-pathname-p directory)
                 (not (wild-pathname-p directory)))
      (error 'world-terminal-error
             :operation ':client
             :message   "A capture-capable client must name an absolute capture root."))
    (let ((status (client-capture--status directory)))
      (unless (and status
                   (eq (platform-file-status-kind status) ':directory)
                   (platform-file-status-owned-p status)
                   (platform-file-status-private-p status))
        (error 'world-terminal-error
               :operation ':client
               :message   "The capture root is not an owned private directory.")))
    (unless (client-capture--canonical-directory-p directory)
      (error 'world-terminal-error
             :operation ':client
             :message   "The capture root is not a canonical directory."))
    (uiop:ensure-directory-pathname (platform-truename *platform* directory))))


;;;; -- Asking --

(-> application-capture-attachments (application) list)
(defun application-capture-attachments (application)
  "Return the open attachments that advertise one-shot screen capture."
  (remove-if-not (lambda (attachment)
                   (and (attachment-captures-p attachment)
                        (not (image-daemon:attachment-closed-p attachment))))
                 (mapcar #'channel-client-attachment
                         (application-clients application))))

(-> application--capture-attachment (application) image-daemon:attachment)
(defun application--capture-attachment (application)
  "Return the one attachment that captures for APPLICATION, signalling when none or many do.

A controlling terminal and a generic client are never fallbacks: only an
attachment that advertised capture support is eligible."
  (let ((attachments (application-capture-attachments application)))
    (cond
      ((null attachments)
       (client-capture--fail
        ':no-client
        "No attached desktop supports screen capture."))
      ((rest attachments)
       (client-capture--fail
        ':ambiguous-client
        "More than one attached desktop supports screen capture."))
      (t
       (first attachments)))))

(-> application-capture-screen (application pathname &key (:cancelled-p (option function)))
    (or null image-attachment))
(defun application-capture-screen (application artifact-root &key cancelled-p)
  "Ask APPLICATION's one capture-capable desktop for a screen image.

Prepare the accepted image beneath ARTIFACT-ROOT with the existing image
pipeline and return it, or NIL when CANCELLED-P asked to stop or the desktop
refused. Signal CLIENT-CAPTURE-ERROR when no desktop or more than one can
capture, when the desktop leaves, or when it does not answer in time."
  (let* ((hub        (application-client-hub application))
         (attachment (application--capture-attachment application))
         (root       (channel-client-capture-root
                      (channel-client-transport-client attachment)))
         (identifier (make-identifier))
         (directory  (format nil "capture-~A" identifier))
         (capture    (make-instance 'client-capture
                                    :identifier        identifier
                                    :attachment        attachment
                                    :root              root
                                    :directory         directory
                                    :request-directory (client-capture--expected-directory
                                                        root directory)
                                    :pathname          (merge-pathnames
                                                        (make-pathname :name "screen" :type "png")
                                                        (client-capture--expected-directory
                                                         root directory)))))
    (unless root
      (client-capture--fail ':no-client
                            "The capture-capable attachment has no negotiated capture root."))
    (with-lock-held ((client-hub-lock hub))
      (when (find attachment (client-hub-captures hub)
                  :key #'client-capture-attachment :test #'eq)
        (client-capture--fail ':busy "The attachment already has a pending screen capture."))
      (push capture (client-hub-captures hub)))
    (let ((sent-p nil))
      (unwind-protect
           (progn
             (image-daemon:attachment-send
              attachment (list :capture :id identifier :directory directory))
             (setf sent-p t)
             (let ((answer (application--await-capture application capture cancelled-p)))
               (if (and answer (getf answer :succeeded-p))
                   (image-input-prepare (getf answer :pathname) artifact-root)
                   nil)))
        (when sent-p
          (handler-case
              (image-daemon:attachment-try-send
               attachment (list :release-capture :id identifier))
            (error () nil)))
        (application-release-capture application identifier)))))

(-> application--await-capture
    (application client-capture (option function))
    (option list))
(defun application--await-capture (application capture cancelled-p)
  "Wait for CAPTURE's authenticated answer and return it, or NIL when cancelled.

Signal CLIENT-CAPTURE-ERROR when the attachment leaves or the deadline passes."
  (let ((hub        (application-client-hub application))
        (attachment (client-capture-attachment capture))
        (deadline   (+ (get-internal-real-time)
                       (* *client-capture-seconds* internal-time-units-per-second))))
    (with-lock-held ((client-hub-lock hub))
      (loop
        (let ((answer (client-capture-answer capture)))
          (cond
            ((consp answer)
             (return answer))
            ((eq answer ':released)
             (return nil))
            ((image-daemon:attachment-closed-p attachment)
             (client-capture--fail ':client-left "The desktop left before it answered."))
            ((and cancelled-p (funcall cancelled-p))
             (return nil))
            ((>= (get-internal-real-time) deadline)
             (client-capture--fail
              ':timeout
              (format nil "The desktop did not capture within ~D seconds."
                      *client-capture-seconds*)))
            (t
             (condition-wait (client-capture-condition-variable capture)
                             (client-hub-lock hub)
                             :timeout *client-capture-poll-seconds*))))))))

(-> application-release-capture (application t) boolean)
(defun application-release-capture (application identifier)
  "Forget IDENTIFIER's pending capture and answer whether one was found.

A waiter is woken with cancellation, so its caller returns NIL rather than
retrying."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((capture (and (non-empty-string-p identifier)
                          (find identifier (client-hub-captures hub)
                                :key #'client-capture-identifier :test #'string=))))
        (when capture
          (setf (client-hub-captures hub)
                (remove capture (client-hub-captures hub) :test #'eq))
          (unless (consp (client-capture-answer capture))
            (setf (client-capture-answer capture) ':released)
            (condition-notify (client-capture-condition-variable capture)))
          t)))))


;;;; -- Answering --

(-> client-capture-metadata-p (t) boolean)
(defun client-capture-metadata-p (metadata)
  "Return true when METADATA is a small portable property list."
  (and (record-check metadata
                     :properties-p   t
                     :keyword-keys-p t
                     :maximum-length *client-capture-metadata-length-limit*)
       t))

(-> client-capture-reply-p (t) boolean)
(defun client-capture-reply-p (packet)
  "Return true when PACKET is a well-formed answer to a screen capture.

The pathname and metadata are checked against the pending capture, not here."
  (values (record-check packet
                        :tag            ':captured
                        :keyword-keys-p t
                        :fields         (list (list :indicator ':capture :required t
                                                    :validate  #'non-empty-string-p)
                                              (list :indicator ':succeeded-p :required t
                                                    :validate (lambda (value) (typep value 'boolean)))
                                              (list :indicator ':pathname :validate #'stringp)
                                              (list :indicator ':metadata
                                                    :validate  #'client-capture-metadata-p)
                                              (list :indicator ':text :validate #'stringp)))))

(-> client-capture--exact-path-p (t pathname) boolean)
(defun client-capture--exact-path-p (pathname expected)
  "Return true when PATHNAME is exactly EXPECTED and resolves to that same regular file.

A pathname is compared as its native namestring, so traversal, a different
request directory, another root, or any equivalent-looking spelling is refused
before the source is read."
  (let ((parsed (handler-case (platform-pathname pathname) (error () nil))))
    (and parsed
         (uiop:absolute-pathname-p parsed)
         (equal (uiop:native-namestring parsed)
                (uiop:native-namestring expected))
         (client-capture--canonical-file-p expected))))

(-> client-capture--canonical-file-p (pathname) boolean)
(defun client-capture--canonical-file-p (pathname)
  "Return true when PATHNAME is a canonical regular file reached without symbolic links."
  (let ((status (client-capture--status pathname)))
    (and status
         (eq (platform-file-status-kind status) ':file)
         (client-capture--canonical-directory-p
          (uiop:pathname-directory-pathname pathname))
         (handler-case
             (equal (uiop:native-namestring (platform-truename *platform* pathname))
                    (uiop:native-namestring pathname))
           (platform-error () nil)))))

(-> application-answer-capture
    (application t &key (:attachment (option image-daemon:attachment)) (:succeeded-p t)
                 (:pathname t) (:metadata t) (:text t))
    boolean)
(defun application-answer-capture
    (application identifier &key attachment (succeeded-p nil succeeded-p-p)
                          pathname metadata text)
  "Accept IDENTIFIER's capture answer only from its originating ATTACHMENT.

The answer must name the exact canonical screen.png path the request allowed,
or no pathname at all when it failed. Unknown, replayed, malformed and
mismatched answers take nothing and leave the pending capture as it was."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((capture (and (non-empty-string-p identifier)
                          succeeded-p-p
                          (typep succeeded-p 'boolean)
                          (or (null text) (stringp text))
                          (or (null metadata) (client-capture-metadata-p metadata))
                          (find identifier (client-hub-captures hub)
                                :key #'client-capture-identifier :test #'string=))))
        (when (and capture
                   (eq attachment (client-capture-attachment capture))
                   (null (client-capture-answer capture))
                   (if succeeded-p
                       (and (non-empty-string-p pathname)
                            (client-capture--exact-path-p pathname
                                                          (client-capture-pathname capture)))
                       t))
          (setf (client-capture-answer capture)
                (list :succeeded-p succeeded-p
                      :pathname    (and succeeded-p (platform-pathname pathname))
                      :metadata    metadata
                      :text        (and (stringp text)
                                        (bounded-string text
                                                        :limit *client-capture-text-character-limit*))))
          (condition-notify (client-capture-condition-variable capture))
          t)))))
