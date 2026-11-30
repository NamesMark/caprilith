(in-package #:autolith)

;;;; -- Desktop Clean Replay Probe Tests --

(-> desktop-probe-tests--cache-home (pathname) pathname)
(defun desktop-probe-tests--cache-home (root)
  "Return ROOT's private ASDF cache, never the user's XDG cache."
  (let ((cache-home (merge-pathnames "probe-cache/" root)))
    (ensure-directories-exist cache-home)
    cache-home))

(-> desktop-probe-tests--call-with-private-roots (function) t)
(defun desktop-probe-tests--call-with-private-roots (function)
  "Call FUNCTION with ROOT's temporary roots, private cache, and no display."
  (let ((worker-root (sb-ext:symbol-global-value '*test-temporary-root*)))
    (test-call-with-temporary-root
     (lambda (root)
       (let* ((cache-home (desktop-probe-tests--cache-home
                           (or worker-root root)))
              (home       (merge-pathnames "home/" root))
              (data       (merge-pathnames "xdg-data/" root))
              (state      (merge-pathnames "xdg-state/" root))
              (config     (merge-pathnames "xdg-config/" root))
              (runtime    (merge-pathnames "runtime/" root)))
         (dolist (directory (list cache-home home data state config runtime))
           (ensure-directories-exist directory))
         (with-test-environment
             (("DISPLAY" "")
              ("WAYLAND_DISPLAY" "")
              ("XAUTHORITY" "")
              ("HOME" (namestring home))
              ("XDG_CACHE_HOME" (namestring cache-home))
              ("XDG_DATA_HOME" (namestring data))
              ("XDG_STATE_HOME" (namestring state))
              ("XDG_CONFIG_HOME" (namestring config))
              ("XDG_RUNTIME_DIR" (namestring runtime))
              ("AUTOLITH_SBCL"
               (namestring sb-ext:*runtime-pathname*)))
           (funcall function root)))))))

(-> desktop-probe-tests--call-with-profile (function) t)
(defun desktop-probe-tests--call-with-profile (function)
  "Call FUNCTION with a fresh profile beneath private roots."
  (desktop-probe-tests--call-with-private-roots
   (lambda (root)
     (funcall function (desktop-mutation-tests--profile :root root)))))

(-> desktop-probe-tests--call-with-live-profile (function) t)
(defun desktop-probe-tests--call-with-live-profile (function)
  "Call FUNCTION with a fresh profile whose running image state is loaded."
  (desktop-probe-tests--call-with-private-roots
   (lambda (root)
     (declare (ignore root))
     (desktop-mutation-tests--call-with-profile function))))

(-> desktop-probe-tests--candidate (configuration string string) pathname)
(defun desktop-probe-tests--candidate (configuration identifier source)
  "Write IDENTIFIER's unselected candidate artifact replaying SOURCE."
  (let* ((directory (image-commit--directory configuration identifier))
         (script    (merge-pathnames "reconstruct.lisp" directory))
         (manifest  (merge-pathnames "manifest.sexp" directory))
         (entries
           (list (list :kind    ':legacy
                       :id      (make-identifier)
                       :target  "DESKTOP-PROBE-CANDIDATE"
                       :package "AUTOLITH"
                       :source  source
                       :tracked nil))))
    (ensure-directories-exist script)
    (image-commit-write-script script
                               :identifier identifier
                               :title      "Desktop probe candidate"
                               :entries    entries)
    (image-commit--write-form-atomically
     manifest
     (image-commit--manifest-form
      :identifier                    identifier
      :parent-identifier             nil
      :title                         "Desktop probe candidate"
      :source-commit                 nil
      :script-pathname               script
      :entries                       entries
      :consumed-mutation-identifiers nil
      :journal-position              0
      :created-at                    (get-universal-time)))
    script))

(-> desktop-probe-tests--select (configuration string pathname) null)
(defun desktop-probe-tests--select (configuration identifier script)
  "Select IDENTIFIER's candidate as the profile's previous generation."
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

(-> desktop-probe-tests--condition (function) (option image-commit-error))
(defun desktop-probe-tests--condition (function)
  "Return the image-commit-error FUNCTION signals, or NIL."
  (handler-case
      (progn
        (funcall function)
        nil)
    (image-commit-error (condition)
      condition)))

(-> desktop-probe-tests--assert-failure
    (desktop-profile configuration &key (:description string) (:source string))
    (option image-commit-error))
(defun desktop-probe-tests--assert-failure
    (profile configuration &key description source)
  "Probe a SOURCE candidate that must fail and preserve the selected parent."
  (let* ((parent-id        (make-identifier))
         (parent-script    (desktop-probe-tests--candidate
                            configuration parent-id
                            "(defun desktop-probe-parent () :parent)"))
         (candidate-id     (make-identifier))
         (candidate-script (desktop-probe-tests--candidate
                            configuration candidate-id source))
         (selection        (configuration-current-image-commit-path configuration))
         (directory        (image-commit--directory configuration candidate-id)))
    (desktop-probe-tests--select configuration parent-id parent-script)
    (let* ((before    (uiop:read-file-string selection))
           (condition (desktop-probe-tests--condition
                       (lambda ()
                         (desktop-replay-probe profile candidate-script
                                               candidate-id)))))
      (test-assert condition
                   (format nil "~A fails the clean replay probe" description))
      (test-assert
       (and condition
            (eq (image-commit-error-stage condition) ':replay-probe))
       (format nil "~A reports the replay-probe stage" description))
      (test-assert (equal before (uiop:read-file-string selection))
                   (format nil "~A preserves the previous selection" description))
      (test-assert (probe-file directory)
                   (format nil "~A retains its unselected candidate" description))
      (test-assert (not (probe-file (merge-pathnames "replay-probe.log"
                                                     directory)))
                   (format nil "~A writes no raw probe log" description))
      condition)))

(-> test-desktop-probe-loads-source-and-replay () null)
(defun test-desktop-probe-loads-source-and-replay ()
  "A clean child loads base source plus the candidate and passes the smoke surface."
  (desktop-probe-tests--call-with-profile
   (lambda (profile)
     (let* ((configuration (desktop-profile-configuration profile))
            (identifier    (make-identifier))
            (script        (desktop-probe-tests--candidate
                            configuration identifier
                            "(defun desktop-probe-loaded () :loaded)")))
       (test-assert (null (desktop-replay-probe profile script identifier))
                    "a harmless source-only candidate replays successfully")
       (test-assert
        (desktop-replay-probe--success-p
         (format nil "noise~%~A ~A~%" *desktop-replay-probe-marker* identifier)
         identifier)
        "the canonical success marker is accepted on its own line")
       (test-assert
        (not (desktop-replay-probe--success-p
              (format nil "~A ~A-extra" *desktop-replay-probe-marker* identifier)
              identifier))
        "a marker with a different identity is rejected"))))
  nil)

(-> test-desktop-probe-compile-failure () null)
(defun test-desktop-probe-compile-failure ()
  "A candidate that does not compile fails without changing the selection."
  (desktop-probe-tests--call-with-profile
   (lambda (profile)
     (desktop-probe-tests--assert-failure
      profile (desktop-profile-configuration profile)
      :description "a compile failure"
      :source      "(defun desktop-probe-broken (")))
  nil)

(-> test-desktop-probe-replay-failure () null)
(defun test-desktop-probe-replay-failure ()
  "A candidate that signals while replaying fails without changing the selection."
  (desktop-probe-tests--call-with-profile
   (lambda (profile)
     (desktop-probe-tests--assert-failure
      profile (desktop-profile-configuration profile)
      :description "a replay failure"
      :source      "(error \"synthetic desktop replay failure\")")))
  nil)

(-> test-desktop-probe-smoke-failure () null)
(defun test-desktop-probe-smoke-failure ()
  "A candidate that breaks the pure smoke surface fails without changing the selection."
  (desktop-probe-tests--call-with-profile
   (lambda (profile)
     (desktop-probe-tests--assert-failure
      profile (desktop-profile-configuration profile)
      :description "a smoke-surface failure"
      :source
      "(defun desktop-projection-state (projection)~%  (declare (ignore projection))~%  nil)")))
  nil)

(-> test-desktop-probe-child-environment-private () null)
(defun test-desktop-probe-child-environment-private ()
  "Prove the clean child runs with temporary roots and no ambient credentials."
  (let ((credential-sentinel "sk-desktop-probe-env-sentinel-2f70")
        (visible-sentinel    "desktop-probe-visible-sentinel-6d11"))
    (desktop-probe-tests--call-with-profile
     (lambda (profile)
       (let* ((configuration (desktop-profile-configuration profile))
              (identifier    (make-identifier))
              (script
                (desktop-probe-tests--candidate
                 configuration identifier
                 (format nil
                         "(error \"PROBE-ENV|~~A|~~A|~~A|~~A|~~A|~~A|~~A|~~A\"~% ~
                          (uiop:getenv \"HOME\")~% ~
                          (uiop:getenv \"XDG_CACHE_HOME\")~% ~
                          (uiop:getenv \"XDG_DATA_HOME\")~% ~
                          (uiop:getenv \"XDG_STATE_HOME\")~% ~
                          (uiop:getenv \"XDG_CONFIG_HOME\")~% ~
                          (uiop:getenv \"XDG_RUNTIME_DIR\")~% ~
                          (uiop:getenv \"ANTHROPIC_API_KEY\")~% ~
                          (uiop:getenv \"CAPRILITH_PROBE_VISIBLE\"))")))
              (condition
                (with-test-environment
                    (("ANTHROPIC_API_KEY" credential-sentinel)
                     ("CAPRILITH_PROBE_VISIBLE" visible-sentinel))
                  (desktop-probe-tests--condition
                   (lambda ()
                     (desktop-replay-probe profile script identifier)))))
              (message       (and condition (princ-to-string condition))))
         (let* ((start  (search "PROBE-ENV|" message))
                (end    (and start (position #\Newline message :start start)))
                (line   (and start (subseq message start
                                           (or end (length message)))))
                (fields (and line
                             (uiop:split-string line :separator '(#\|)))))
           (test-assert condition "the environment probe candidate fails")
           (test-assert line "the child output reaches the parent diagnostics")
           (test-assert (= (length fields) 9)
                        "the child reports every root and credential slot")
           (dolist (path (subseq fields 1 7))
             (test-assert
              (uiop:string-prefix-p (namestring (uiop:temporary-directory))
                                    path)
              "the child environment roots are temporary"))
           (test-assert (string= (nth 7 fields) "NIL")
                        "the child environment carries no ambient credential")
           (test-assert (string= (nth 8 fields) visible-sentinel)
                        "the child environment carries the non-secret override"))))))
  nil)

(-> test-desktop-probe-publication-exposes-skips () null)
(defun test-desktop-probe-publication-exposes-skips ()
  "A successful probe publishes its skipped definitions to the parent immediately."
  (let* ((stale-function  (intern "TEST-DESKTOP-PROBE-STALE-TARGET" '#:autolith))
         (previous-target (symbol-function 'test-desktop-mutation-target))
         (target          (definition-key
                           '(defun test-desktop-probe-stale-target () nil)))
         (target-key      (definition-key '(defun test-desktop-mutation-target () nil)))
         (previous-skips  *image-replay-skips*))
    (unwind-protect
         (desktop-probe-tests--call-with-live-profile
          (lambda (profile)
            (let* ((controller
                     (desktop-commit-controller-create
                      profile
                      :checker          (desktop-generation-tests--checker)
                      :publish-function
                      (lambda (checked-controller operation-id title)
                        (desktop-generation-publish
                         checked-controller operation-id title
                         :additional-entries
                         (list (list :kind    :definition
                                     :id      "probe-stale-definition"
                                     :target  target
                                     :package "AUTOLITH"
                                     :source
                                     "(defun test-desktop-probe-stale-target () :private)"
                                     :tracked
                                     "(defun test-desktop-probe-stale-target () :old-tracked)"))))
                      :probe-function
                      (lambda (checked script identifier)
                        (declare (ignore checked))
                        (desktop-replay-probe profile script identifier)))))
              (desktop-mutation-define
               profile
               "(defun test-desktop-mutation-target () :probe-committed)")
              (when (fboundp stale-function)
                (fmakunbound stale-function))
              (let* ((operation-id
                       (desktop-commit-async controller "Probe stale generation"))
                     (status
                       (progn
                         (test-assert
                          (desktop-commit-tests--wait-state
                           controller operation-id
                           :states '(:succeeded) :timeout 180)
                          "the stale candidate publishes successfully")
                         (desktop-commit-status controller operation-id)))
                     (status-skips (getf status :replay-skips))
                     (skips        (desktop-generation-replay-skips profile)))
                (test-assert (null *image-replay-skips*)
                             "publication clears the parent image's replay skips")
                (test-assert (= (length status-skips) 1)
                             "the commit status exposes probe skips immediately")
                (test-assert (= (length skips) 1)
                             "the published generation exposes its probe skips immediately")
                (test-assert (string= (image-replay-skip-key (first skips))
                                      target)
                             "the exposed probe skip names its definition")
                (test-assert (eq (image-replay-skip-reason (first skips))
                                 :tracked-removed)
                             "the exposed probe skip records why replay refused it")))))
      (when (fboundp stale-function)
        (fmakunbound stale-function))
      (setf (symbol-function 'test-desktop-mutation-target) previous-target
            *image-replay-skips* previous-skips)
      (remhash target-key *exploratory-definitions*)))
  nil)

(-> test-desktop-probe-controller-journal-privacy () null)
(defun test-desktop-probe-controller-journal-privacy ()
  "A real publication failure journals bounded redacted diagnostics only."
  (let* ((credential-sentinel                           "sk-desktop-probe-journal-sentinel-4a21")
         (provider-sentinel                             "provider-probe-journal-sentinel-8b13")
         (image-sentinel                                "image-probe-journal-sentinel-d7c5")
         (*provider-active-credential-values*
           (list provider-sentinel image-sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (desktop-probe-tests--call-with-live-profile
     (lambda (profile)
       (let* ((configuration     (desktop-profile-configuration profile))
              (previous-function (symbol-function 'desktop-projection-state))
              (target-key        (definition-key '(defun desktop-projection-state
                                                       (projection)
                                                     (declare (ignore projection))
                                                     nil)))
              (controller
                (desktop-commit-controller-create
                 profile
                 :checker          (desktop-generation-tests--checker)
                 :publish-function #'desktop-generation-publish
                 :probe-function
                 (lambda (checked script identifier)
                   (declare (ignore checked))
                   (desktop-replay-probe profile script identifier)))))
         (unwind-protect
              (with-test-environment
                  (("ANTHROPIC_API_KEY" credential-sentinel)
                   ("CAPRILITH_PROBE_PROVIDER" provider-sentinel)
                   ("CAPRILITH_PROBE_IMAGE" image-sentinel))
                (desktop-mutation-define
                 profile
                 (format nil
                         "(defun desktop-projection-state (projection)~% ~
                          (declare (ignore projection))~% ~
                          (error \"leak ~~A ~~A ~~A\"~% ~
                           (uiop:getenv \"ANTHROPIC_API_KEY\")~% ~
                           (uiop:getenv \"CAPRILITH_PROBE_PROVIDER\")~% ~
                           (uiop:getenv \"CAPRILITH_PROBE_IMAGE\")))"))
                (let* ((operation-id
                         (desktop-commit-async controller "Leaky probe"))
                       (status
                         (progn
                           (test-assert
                            (desktop-commit-tests--wait-state
                             controller operation-id
                             :states '(:failed) :timeout 180)
                            "the leaky publication fails")
                           (desktop-commit-status controller operation-id)))
                       (condition         (getf status :condition))
                       (journal           (desktop-profile-path profile :journal))
                       (record
                         (find-if
                          (lambda (candidate)
                            (and (eq (first candidate) :mutation)
                                 (string= (getf (rest candidate) :id)
                                          operation-id)
                                 (eq (getf (rest candidate) :result) ':failed)))
                          (mutation-journal-read-records configuration)))
                       (journal-condition (getf (rest record) :condition))
                       (directory         (image-commit--directory
                                           configuration operation-id))
                       (history           (image-history--artifact-directory
                                           configuration operation-id)))
                  (test-assert (probe-file journal)
                               "the failed publication writes a real journal")
                  (test-assert record
                               "the failed publication journals its condition")
                  (test-assert
                   (<= (length condition) *desktop-commit-condition-limit*)
                   "the controller status condition stays bounded")
                  (test-assert (search "[REDACTED]" condition)
                               "the controller status condition is redacted")
                  (test-assert
                   (<= (length journal-condition) *desktop-commit-condition-limit*)
                   "the journal condition stays bounded")
                  (dolist (sentinel (list credential-sentinel provider-sentinel
                                           image-sentinel))
                    (test-assert (not (search sentinel condition))
                                 "the controller status contains no sentinel"))
                  (dolist (sentinel (list credential-sentinel provider-sentinel
                                           image-sentinel))
                    (test-assert (not (search sentinel journal-condition))
                                 "the journal condition contains no sentinel"))
                  (dolist (pathname (list journal
                                          (merge-pathnames "reconstruct.lisp"
                                                           directory)
                                          (merge-pathnames "manifest.sexp"
                                                           directory)))
                    (when (probe-file pathname)
                      (let ((content (uiop:read-file-string pathname)))
                        (dolist (sentinel
                                 (list credential-sentinel provider-sentinel
                                       image-sentinel))
                          (test-assert
                           (not (search sentinel content))
                           "journal, generation artifacts and private Git stay clean")))))
                  (test-assert (not (probe-file history))
                               "a probe failure creates no private Git artifact")))
           (setf (symbol-function 'desktop-projection-state) previous-function)
           (remhash target-key *exploratory-definitions*))))))
  nil)

(-> test-desktop-probe-output-privacy () null)
(defun test-desktop-probe-output-privacy ()
  "Return only bounded redacted diagnostics and persist no synthetic sentinel."
  (let* ((credential-sentinel                           "sk-desktop-probe-credential-sentinel-51b2")
         (provider-sentinel                             "provider-desktop-probe-sentinel-77d0")
         (image-sentinel                                "image-desktop-probe-sentinel-c9a3")
         (*provider-active-credential-values*
           (list credential-sentinel provider-sentinel image-sentinel))
         (*provider-active-credential-redaction-marker* "[REDACTED]"))
    (desktop-probe-tests--call-with-profile
     (lambda (profile)
       (let ((configuration (desktop-profile-configuration profile)))
         (with-test-environment
             (("CAPRILITH_REPLAY_PROBE_CREDENTIAL_SENTINEL" credential-sentinel)
              ("CAPRILITH_REPLAY_PROBE_PROVIDER_SENTINEL" provider-sentinel)
              ("CAPRILITH_REPLAY_PROBE_IMAGE_SENTINEL" image-sentinel))
           (let* ((identifier (make-identifier))
                  (script
                    (desktop-probe-tests--candidate
                     configuration identifier
                     (format nil
                             "(error \"replay echoed ~~A ~~A ~~A\"~% ~
                              (uiop:getenv \"CAPRILITH_REPLAY_PROBE_CREDENTIAL_SENTINEL\")~% ~
                              (uiop:getenv \"CAPRILITH_REPLAY_PROBE_PROVIDER_SENTINEL\")~% ~
                              (uiop:getenv \"CAPRILITH_REPLAY_PROBE_IMAGE_SENTINEL\"))")))
                  (directory  (image-commit--directory configuration identifier))
                  (condition
                    (desktop-probe-tests--condition
                     (lambda ()
                       (desktop-replay-probe profile script identifier))))
                  (message    (and condition (princ-to-string condition))))
             (test-assert condition "the sentinel candidate fails the probe")
             (test-assert (search "[REDACTED]" message)
                          "the parent renders the child failure redacted")
             (dolist (sentinel (list credential-sentinel provider-sentinel
                                     image-sentinel))
               (test-assert (not (search sentinel message))
                            "the parent diagnostics contain no raw sentinel"))
             (test-assert
              (<= (length message) 2400)
              "the parent diagnostics stay bounded")
             (test-assert
              (not (probe-file (merge-pathnames "replay-probe.log" directory)))
              "the privacy failure writes no raw probe log")
             (dolist (pathname (list (merge-pathnames "reconstruct.lisp" directory)
                                     (merge-pathnames "manifest.sexp" directory)))
               (let ((content (uiop:read-file-string pathname)))
                 (dolist (sentinel (list credential-sentinel provider-sentinel
                                         image-sentinel))
                   (test-assert (not (search sentinel content))
                                "generation artifacts stay clean"))))))))))
  nil)
