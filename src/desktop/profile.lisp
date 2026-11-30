(in-package #:autolith)

;;;; -- Desktop Profile Storage --

(defclass desktop-profile ()
  ((name
    :initarg       :name
    :reader        desktop-profile-name
    :type          non-empty-string
    :documentation "The portable launcher profile name.")
   (configuration
    :initarg       :configuration
    :reader        desktop-profile-configuration
    :type          configuration
    :documentation "The desktop configuration with profile-owned storage roots.")
   (runtime-lock
    :initarg       :runtime-lock
    :reader        desktop-profile--lock-path
    :type          pathname
    :documentation "The shell's exclusive per-profile runtime lock pathname."))
  (:documentation
   "A Caprilith profile with storage separate from the world server."))

(defparameter *desktop-profile-name-alphabet*
  "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
  "The ASCII letters and digits the launcher admits in a profile name.")

(-> desktop-profile--portable-name-p (t) boolean)
(defun desktop-profile--portable-name-p (value)
  "Return true when VALUE is a portable profile directory name."
  (and (non-empty-string-p value)
       (find (char value 0) *desktop-profile-name-alphabet*)
       (every (lambda (character)
                (or (find character *desktop-profile-name-alphabet*)
                    (find character "._-")))
              (subseq value 1))))

(-> desktop-profile--directory (t) pathname)
(defun desktop-profile--directory (value)
  "Return VALUE as an absolute directory pathname."
  (uiop:ensure-pathname value
                        :defaults         (uiop:getcwd)
                        :ensure-absolute  t
                        :ensure-directory t
                        :want-non-wild    t))

(-> desktop-profile--xdg-root (keyword string) pathname)
(defun desktop-profile--xdg-root (kind profile)
  "Return KIND's XDG root for PROFILE beneath caprilith."
  (merge-pathnames
   (make-pathname :directory (list ':relative "caprilith" profile))
   (uiop:pathname-parent-directory-pathname
    (platform-application-root *platform* kind))))

(-> desktop-profile--runtime-lock (string) pathname)
(defun desktop-profile--runtime-lock (profile)
  "Return the shell's runtime lock pathname for PROFILE."
  (let ((directory (uiop:getenv "XDG_RUNTIME_DIR")))
    (unless (and (non-empty-string-p directory)
                 (char= (char directory 0) #\/))
      (error "XDG_RUNTIME_DIR is unset or not absolute; ~
              Caprilith cannot locate profile ~S's runtime lock."
             profile))
    (merge-pathnames
     (format nil "~A.lock" profile)
     (merge-pathnames "caprilith/"
                      (uiop:ensure-directory-pathname
                       (uiop:parse-native-namestring directory))))))

(-> desktop-profile--prepare-directory (pathname) pathname)
(defun desktop-profile--prepare-directory (directory)
  "Create DIRECTORY and restrict it to the current user, even when it existed."
  (ensure-directories-exist directory)
  (platform-make-private *platform* directory)
  directory)

(-> desktop-profile--prepare-file (pathname) pathname)
(defun desktop-profile--prepare-file (pathname)
  "Create PATHNAME when absent and restrict it to the current user."
  (unless (probe-file pathname)
    (with-open-file (stream pathname
                            :direction         ':output
                            :if-exists         ':append
                            :if-does-not-exist ':create)
      nil))
  (platform-make-private *platform* pathname)
  pathname)

(-> desktop-profile-create
    (&key (:profile string)
          (:source-root (or null pathname))
          (:config-root (or null pathname))
          (:data-root (or null pathname))
          (:state-root (or null pathname))
          (:cache-root (or null pathname)))
    desktop-profile)
(defun desktop-profile-create
    (&key (profile "default") source-root config-root data-root state-root
          cache-root)
  "Return PROFILE's independent desktop storage and configuration.

Explicit roots are used exactly so tests and alternate deployments never touch
a person's XDG data. Otherwise each root is resolved beneath caprilith under
its XDG base. Durable world preferences are deliberately not loaded."
  (unless (desktop-profile--portable-name-p profile)
    (error "Caprilith profile ~S is not a portable directory name." profile))
  (let* ((config-directory
           (desktop-profile--directory
            (or config-root (desktop-profile--xdg-root ':config profile))))
         (data-directory
           (desktop-profile--directory
            (or data-root (desktop-profile--xdg-root ':data profile))))
         (state-directory
           (desktop-profile--directory
            (or state-root (desktop-profile--xdg-root ':state profile))))
         (cache-directory
           (desktop-profile--directory
            (or cache-root (desktop-profile--xdg-root ':cache profile))))
         (source-directory
           (desktop-profile--directory
            (or source-root (asdf:system-source-directory :autolith)))))
    (dolist (directory (list config-directory data-directory
                             state-directory cache-directory))
      (desktop-profile--prepare-directory directory))
    (let* ((configuration
             (configuration-create
              :source-root                 source-directory
              :config-root                 config-directory
              :data-root                   data-directory
              :state-root                  state-directory
              :cache-root                  cache-directory
              :durable-p                   nil
              :defer-provider-validation-p t))
           (journal (configuration-journal-path configuration))
           (selection (configuration-current-image-commit-path configuration)))
      (desktop-profile--prepare-directory
       (configuration-image-commit-root configuration))
      (desktop-profile--prepare-directory
       (configuration-mutation-history-root configuration))
      (desktop-profile--prepare-file journal)
      (when (probe-file selection)
        (platform-make-private *platform* selection))
      (make-instance 'desktop-profile
                     :name          profile
                     :configuration configuration
                     :runtime-lock  (desktop-profile--runtime-lock profile)))))

(-> desktop-profile-path (desktop-profile keyword) pathname)
(defun desktop-profile-path (profile kind)
  "Return PROFILE's pathname for storage KIND."
  (let ((configuration (desktop-profile-configuration profile)))
    (ecase kind
      (:config       (config :config-root configuration))
      (:data         (config :data-root configuration))
      (:state        (config :state-root configuration))
      (:cache        (config :cache-root configuration))
      (:journal       (configuration-journal-path configuration))
      (:selection     (configuration-current-image-commit-path configuration))
      (:generations   (configuration-image-commit-root configuration))
      (:history       (configuration-mutation-history-root configuration))
      (:runtime-lock  (desktop-profile--lock-path profile)))))
