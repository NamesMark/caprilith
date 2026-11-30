(in-package #:autolith)

;;;; -- Clean Child Desktop Replay Probe --

(defparameter *desktop-replay-probe-marker* "CAPRILITH_REPLAY_OK"
  "The exact success line the clean desktop replay child prints.")

(defparameter *desktop-replay-probe-output-limit* 2000
  "The maximum characters retained from a failed child's output.")

(defparameter *desktop-replay-probe-config-root-variable*
  "CAPRILITH_REPLAY_PROBE_CONFIG_ROOT"
  "The private variable carrying the probe child's configuration root.")

(defparameter *desktop-replay-probe-data-root-variable*
  "CAPRILITH_REPLAY_PROBE_DATA_ROOT"
  "The private variable carrying the probe child's data root.")

(defparameter *desktop-replay-probe-state-root-variable*
  "CAPRILITH_REPLAY_PROBE_STATE_ROOT"
  "The private variable carrying the probe child's disposable state root.")

(defparameter *desktop-replay-probe-cache-root-variable*
  "CAPRILITH_REPLAY_PROBE_CACHE_ROOT"
  "The private variable carrying the probe child's cache root.")

(defparameter *desktop-replay-probe-script-variable*
  "CAPRILITH_REPLAY_PROBE_SCRIPT"
  "The private variable carrying the candidate reconstruction script pathname.")

(defparameter *desktop-replay-probe-skip-prefix* "CAPRILITH_REPLAY_SKIPPED "
  "The exact prefix of one clean replay skip line.")

(defparameter *desktop-replay-probe-skip-limit* 100
  "The maximum number of replay skips retained from one clean child.")

(defparameter *desktop-replay-probe-skip-reasons*
  '(:owner-moved :uninterned-target :tracked-changed :tracked-removed
    :tracked-appeared :revision-moved)
  "The replay skip reasons a clean child may report.")

(-> desktop-replay-probe--root (string) pathname)
(defun desktop-replay-probe--root (variable)
  "Return VARIABLE's absolute directory value."
  (let ((value (uiop:getenv variable)))
    (unless (and (non-empty-string-p value)
                 (char= (char value 0) #\/))
      (error 'image-commit-error
             :message   (format nil "The clean desktop replay probe requires ~A to be an absolute directory."
                                variable)
             :tool-name "desktop replay probe"
             :pathname  nil
             :stage     ':replay-probe))
    (uiop:ensure-directory-pathname (uiop:parse-native-namestring value))))

(-> desktop-replay-probe--configuration () configuration)
(defun desktop-replay-probe--configuration ()
  "Return the private configuration the clean child replays against."
  (configuration-create
   :source-root                 (asdf:system-source-directory :autolith)
   :config-root                 (desktop-replay-probe--root
                                 *desktop-replay-probe-config-root-variable*)
   :data-root                   (desktop-replay-probe--root
                                 *desktop-replay-probe-data-root-variable*)
   :state-root                  (desktop-replay-probe--root
                                 *desktop-replay-probe-state-root-variable*)
   :cache-root                  (desktop-replay-probe--root
                                 *desktop-replay-probe-cache-root-variable*)
   :durable-p                   nil
   :defer-provider-validation-p t))

(-> desktop-replay-probe--script (configuration string) pathname)
(defun desktop-replay-probe--script (configuration identifier)
  "Return the candidate script IDENTIFIER owns and validate its location."
  (let* ((value  (uiop:getenv *desktop-replay-probe-script-variable*))
         (script (and (non-empty-string-p value)
                      (uiop:ensure-pathname value
                                            :defaults        (uiop:getcwd)
                                            :ensure-absolute t
                                            :want-non-wild   t))))
    (unless script
      (error 'image-commit-error
             :message   "The clean desktop replay probe received no candidate script."
             :tool-name "desktop replay probe"
             :pathname  nil
             :stage     ':replay-probe))
    (unless (probe-file script)
      (error 'image-commit-error
             :message   "The clean desktop replay probe candidate script does not exist."
             :tool-name "desktop replay probe"
             :pathname  script
             :stage     ':replay-probe))
    (unless (uiop:pathname-equal
             (uiop:pathname-directory-pathname script)
             (image-commit--directory configuration identifier))
      (error 'image-commit-error
             :message   "The clean desktop replay probe script is not its candidate's script."
             :tool-name "desktop replay probe"
             :pathname  script
             :stage     ':replay-probe))
    script))

(-> desktop-replay-probe--select (configuration string pathname) null)
(defun desktop-replay-probe--select (configuration identifier script)
  "Point the disposable probe state at IDENTIFIER's candidate artifacts."
  (image-commit--write-form-atomically
   (configuration-current-image-commit-path configuration)
   (list :current-image-commit
         :version  1
         :id       identifier
         :manifest (namestring
                    (merge-pathnames
                     "manifest.sexp"
                     (uiop:pathname-directory-pathname script)))))
  nil)

(-> desktop-replay-probe--report-skips () null)
(defun desktop-replay-probe--report-skips ()
  "Write the stale definitions the probe's replay refused to install."
  (dolist (skip *image-replay-skips*)
    (format *standard-output*
            "CAPRILITH_REPLAY_SKIPPED ~A ~A~%"
            (image-replay-skip-reason skip)
            (image-replay-skip-key skip)))
  nil)

(-> desktop-replay-probe--skip-definition (string) list)
(defun desktop-replay-probe--skip-definition (key)
  "Return KEY's readable definition form for replay-skip metadata."
  (handler-case
      (let ((*read-eval* nil)
            (*package*   (find-package '#:autolith)))
        (multiple-value-bind (form end)
            (read-from-string key nil nil)
          (if (and (listp form) (= end (length key)))
              form
              (list :skip))))
    (error ()
      (list :skip))))

(-> desktop-replay-probe--skip-line (string) (option image-replay-skip))
(defun desktop-replay-probe--skip-line (line)
  "Return LINE as one bounded replay-skip record, or NIL when it is not one."
  (let* ((prefix    *desktop-replay-probe-skip-prefix*)
         (prefix-p  (uiop:string-prefix-p prefix line))
         (body      (and prefix-p (subseq line (length prefix))))
         (separator (and body (position #\Space body))))
    (when separator
      (let* ((reason-name (subseq body 0 separator))
             (key         (string-trim '(#\Space #\Tab #\Return)
                                       (subseq body (1+ separator))))
             (reason      (intern (string-upcase reason-name) ':keyword)))
        (when (and (non-empty-string-p key)
                   (member reason *desktop-replay-probe-skip-reasons*))
          (make-instance
           'image-replay-skip
           :definition         (desktop-replay-probe--skip-definition key)
           :key                key
           :source             ""
           :tracked            nil
           :tracked-recorded-p nil
           :reason             reason
           :message
           (bounded-string
            (format nil "The clean replay skipped ~A (~(~A~))." key reason)
            :limit 500)))))))

(-> desktop-replay-probe--parse-skips (string) list)
(defun desktop-replay-probe--parse-skips (output)
  "Return the bounded replay-skip records OUTPUT reports."
  (loop for line in (uiop:split-string output :separator '(#\Newline #\Return))
        for skip = (desktop-replay-probe--skip-line line)
        when skip
          collect skip into skips
        finally (return (subseq skips 0 (min (length skips)
                                             *desktop-replay-probe-skip-limit*)))))

(-> desktop-replay-probe-main (string string) null)
(defun desktop-replay-probe-main (profile candidate-id)
  "Replay CANDIDATE-ID in a clean child and print its exact probe identity.

The child loads only the tracked system plus the selected candidate, checks
the desktop smoke surface, and never initializes GTK or a world connection."
  (unless (image-commit--identifier-p candidate-id)
    (error 'image-commit-error
           :message   "The clean desktop replay probe received an invalid candidate identity."
           :tool-name "desktop replay probe"
           :pathname  nil
           :stage     ':replay-probe))
  (let* ((configuration (desktop-replay-probe--configuration))
         (script        (desktop-replay-probe--script configuration candidate-id)))
    (desktop-replay-probe--select configuration candidate-id script)
    (let ((failures (image-state-load configuration)))
      (when failures
        (error 'image-commit-error
               :message   (format nil "The clean desktop replay probe for profile ~A could not replay candidate ~A: ~A"
                                  profile candidate-id
                                  (rest (first failures)))
               :tool-name "desktop replay probe"
               :pathname  script
               :stage     ':replay-probe)))
    (unless (string= (or *active-image-commit-identifier* "") candidate-id)
      (error 'image-commit-error
             :message   "The clean desktop replay probe loaded the wrong candidate."
             :tool-name "desktop replay probe"
             :pathname  script
             :stage     ':replay-probe))
    (desktop-replay-probe--report-skips)
    (desktop-application-smoke-surface)
    (format *standard-output* "~A ~A~%" *desktop-replay-probe-marker* candidate-id)
    (finish-output *standard-output*))
  nil)

(-> desktop-replay-probe--success-p (t string) boolean)
(defun desktop-replay-probe--success-p (output identifier)
  "Return true when OUTPUT carries IDENTIFIER's exact success line."
  (and (stringp output)
       (member (format nil "~A ~A" *desktop-replay-probe-marker* identifier)
               (uiop:split-string output :separator '(#\Newline #\Return))
               :test #'string=)
       t))

(-> desktop-replay-probe--safe-text
    (t &key (:sensitive-values list))
    string)
(defun desktop-replay-probe--safe-text (value &key sensitive-values)
  "Return VALUE redacted under active and stripped credentials and bounded."
  (let* ((*provider-active-credential-values*
           (append (remove-if-not #'non-empty-string-p sensitive-values)
                   *provider-active-credential-values*))
         (*provider-active-credential-redaction-marker*
           (or *provider-active-credential-redaction-marker* "[REDACTED]"))
         (redacted
           (provider--sanitize-wire-string
            (if (stringp value) value (princ-to-string value)))))
    (image-commit--output-excerpt (or redacted "")
                                  *desktop-replay-probe-output-limit*)))

(defparameter *desktop-replay-probe-sensitive-patterns*
  '("_API_KEY" "_APIKEY" "_TOKEN" "_SECRET" "PASSWORD" "CREDENTIAL")
  "The environment variable name fragments the clean child never receives.")

(-> desktop-replay-probe--sensitive-variable-p (string) boolean)
(defun desktop-replay-probe--sensitive-variable-p (name)
  "Return true when NAME looks like a credential the child must not receive."
  (let ((name (string-upcase name)))
    (not (null (some (lambda (pattern)
                       (search pattern name))
                     *desktop-replay-probe-sensitive-patterns*)))))

(-> desktop-replay-probe--variable-name (string) string)
(defun desktop-replay-probe--variable-name (entry)
  "Return ENTRY's variable name."
  (subseq entry 0 (position #\= entry)))

(-> desktop-replay-probe--variable-value (string) string)
(defun desktop-replay-probe--variable-value (entry)
  "Return ENTRY's value."
  (subseq entry (1+ (position #\= entry))))

(-> desktop-replay-probe--environment
    (desktop-profile pathname pathname)
    (values list list))
(defun desktop-replay-probe--environment (profile script state-root)
  "Return the deliberate child environment and the credentials stripped from it."
  (let* ((configuration (desktop-profile-configuration profile))
         (overrides
           (list
            (format nil "~A=~A" *desktop-replay-probe-config-root-variable*
                    (namestring (config :config-root configuration)))
            (format nil "~A=~A" *desktop-replay-probe-data-root-variable*
                    (namestring (config :data-root configuration)))
            (format nil "~A=~A" *desktop-replay-probe-state-root-variable*
                    (namestring state-root))
            (format nil "~A=~A" *desktop-replay-probe-cache-root-variable*
                    (namestring (config :cache-root configuration)))
            (format nil "~A=~A" *desktop-replay-probe-script-variable*
                    (namestring script))))
         (overridden    (mapcar #'desktop-replay-probe--variable-name overrides))
         (inherited     (sb-ext:posix-environ))
         (secrets
           (loop for entry in inherited
                 for name = (desktop-replay-probe--variable-name entry)
                 when (and (desktop-replay-probe--sensitive-variable-p name)
                           (plusp (length
                                   (desktop-replay-probe--variable-value entry))))
                   collect (desktop-replay-probe--variable-value entry)))
         (kept
           (remove-if
            (lambda (entry)
              (let ((name (desktop-replay-probe--variable-name entry)))
                (or (member name overridden :test #'string=)
                    (desktop-replay-probe--sensitive-variable-p name))))
            inherited)))
    (values (append overrides kept) secrets)))

(-> desktop-replay-probe--state-root (desktop-profile) pathname)
(defun desktop-replay-probe--state-root (profile)
  "Return a disposable private state root for one probe child."
  (let* ((configuration (desktop-profile-configuration profile))
         (root          (merge-pathnames
                         (format nil "replay-probe/~A/" (make-identifier))
                         (config :cache-root configuration))))
    (ensure-directories-exist root)
    (platform-make-private *platform* root)
    root))

(-> desktop-replay-probe--command (desktop-profile string) list)
(defun desktop-replay-probe--command (profile candidate-id)
  "Return the explicit clean-child command probing CANDIDATE-ID."
  (let* ((configuration (desktop-profile-configuration profile))
         (source-root   (config :source-root configuration)))
    (list (namestring (merge-pathnames "bin/autolith-runtime" source-root))
          "--script"
          (namestring (merge-pathnames "script/caprilith-desktop.lisp"
                                       source-root))
          "--profile" (desktop-profile-name profile)
          "--replay-probe" candidate-id)))

(-> desktop-replay-probe (desktop-profile pathname string) null)
(defun desktop-replay-probe (profile candidate-path candidate-id)
  "Require CANDIDATE-ID to load, replay, and smoke-pass in a clean child.

Failures keep the caller's previous generation selected; unselected candidate
artifacts remain for diagnosis and no raw child output is persisted."
  (let* ((configuration  (desktop-profile-configuration profile))
         (source-root    (config :source-root configuration))
         (candidate-path (uiop:ensure-pathname candidate-path
                                               :defaults        (uiop:getcwd)
                                               :ensure-absolute t
                                               :want-non-wild   t))
         (state-root     (desktop-replay-probe--state-root profile)))
    (multiple-value-bind (environment sensitive-values)
        (desktop-replay-probe--environment profile candidate-path state-root)
      (unwind-protect
           (multiple-value-bind (output error-output exit-code)
               (handler-case
                   (uiop:run-program
                    (desktop-replay-probe--command profile candidate-id)
                    :directory           (namestring source-root)
                    :environment         environment
                    :input               nil
                    :output              ':string
                    :error-output        ':output
                    :ignore-error-status t
                    :external-format     ':utf-8)
                 (error (condition)
                   (error 'image-commit-error
                          :message   (format nil "The clean desktop replay probe could not run: ~A"
                                             condition)
                          :tool-name "desktop replay probe"
                          :pathname  candidate-path
                          :stage     ':replay-probe)))
             (declare (ignore error-output))
             (let ((text (or output "")))
               (unless (and (eql exit-code 0)
                            (desktop-replay-probe--success-p text candidate-id))
                 (error 'image-commit-error
                        :message   (format nil
                                           "The clean desktop replay probe exited ~A without ~A.~%Probe output excerpt:~%~A"
                                           exit-code
                                           (format nil "~A ~A"
                                                   *desktop-replay-probe-marker*
                                                   candidate-id)
                                           (desktop-replay-probe--safe-text
                                            text
                                            :sensitive-values sensitive-values))
                        :tool-name "desktop replay probe"
                        :pathname  candidate-path
                        :stage     ':replay-probe))
               (setf *desktop-replay-probe-skips*
                     (desktop-replay-probe--parse-skips text))))
        (platform-delete-directory-tree *platform* state-root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  nil)
