(in-package #:autolith)

;;;; -- Desktop Readiness Supervisor Tests --

(defparameter *desktop-supervisor-tests-child-source*
  "#!/bin/sh
mode=$1
count_file=$2
selection=$3
fail_id=$4
select_template=$5
success_id=$6
count=0
if [ -f \"$count_file\" ]; then count=$(cat \"$count_file\"); fi
count=$((count + 1))
printf '%s' \"$count\" > \"$count_file\"
id=base
if [ -f \"$selection\" ]; then
  id=$(grep -m1 'BASE-CHAR' \"$selection\" 2>/dev/null | awk -F'\"' '{print $2}')
  if [ -z \"$id\" ]; then id=base; fi
fi
case \"$mode\" in
  clean)
    printf 'CAPRILITH_READY %s\\n' \"$id\"
    exit 0 ;;
  fail)
    exit 1 ;;
  fail-twice)
    if [ \"$count\" -le 2 ]; then exit 1; fi
    printf 'CAPRILITH_READY %s\\n' \"$id\"
    exit 0 ;;
  fail-when-id)
    if [ \"$id\" = \"$fail_id\" ]; then exit 1; fi
    printf 'CAPRILITH_READY %s\\n' \"$id\"
    exit 0 ;;
  select-then-crash)
    if [ \"$count\" -eq 1 ]; then
      printf 'CAPRILITH_READY %s\\n' \"$id\"
      rm -f \"$selection\"
      cp \"$select_template\" \"$selection\" || exit 2
      exit 1
    fi
    if [ -n \"$success_id\" ] && [ \"$id\" = \"$success_id\" ]; then
      printf 'CAPRILITH_READY %s\\n' \"$id\"
      exit 0
    fi
    exit 1 ;;
  wrong-generation)
    printf 'CAPRILITH_READY not-selected\\n'
    exit 0 ;;
  crash-once)
    printf 'CAPRILITH_READY %s\\n' \"$id\"
    if [ \"$count\" -eq 1 ]; then exit 1; fi
    exit 0 ;;
  restart-once)
    printf 'CAPRILITH_READY %s\\n' \"$id\"
    if [ \"$count\" -eq 1 ]; then exit 75; fi
    exit 0 ;;
  hang)
    exec sleep 30 ;;
esac
exit 1
"
  "A fake desktop child driven by files and exact exit statuses.")

(-> desktop-supervisor-tests--bindings (pathname) list)
(defun desktop-supervisor-tests--bindings (root)
  "Return private HOME and XDG bindings below ROOT."
  (list (list "HOME" (namestring (merge-pathnames "home/" root)))
        (list "XDG_CONFIG_HOME"
              (namestring (merge-pathnames "xdg-config/" root)))
        (list "XDG_DATA_HOME"
              (namestring (merge-pathnames "xdg-data/" root)))
        (list "XDG_STATE_HOME"
              (namestring (merge-pathnames "xdg-state/" root)))
        (list "XDG_CACHE_HOME"
              (namestring (merge-pathnames "xdg-cache/" root)))
        (list "XDG_RUNTIME_DIR"
              (namestring (merge-pathnames "runtime/" root)))))

(-> desktop-supervisor-tests--call-with-profile (function) t)
(defun desktop-supervisor-tests--call-with-profile (function)
  "Call FUNCTION with a fresh private profile and an unloaded image state."
  (test-call-with-temporary-root
   (lambda (root)
     (uiop:ensure-all-directories-exist
      (list (merge-pathnames "home/" root)
            (merge-pathnames "xdg-config/" root)
            (merge-pathnames "xdg-data/" root)
            (merge-pathnames "xdg-state/" root)
            (merge-pathnames "xdg-cache/" root)
            (merge-pathnames "runtime/" root)))
     (test-call-with-environment
      (desktop-supervisor-tests--bindings root)
      (lambda ()
        (let ((initialized-p *image-state-initialized-p*)
              (commit-id     *active-image-commit-identifier*)
              (history       *active-image-history-commit*)
              (lineage       *active-image-lineage-identifier*))
          (unwind-protect
               (progn
                 (setf *image-state-initialized-p*       nil
                       *active-image-commit-identifier*  nil
                       *active-image-history-commit*     nil
                       *active-image-lineage-identifier* nil)
                 (funcall function
                          (desktop-profile-create :profile "supervisor")
                          root))
            (setf *image-state-initialized-p*       initialized-p
                  *active-image-commit-identifier*  commit-id
                  *active-image-history-commit*     history
                  *active-image-lineage-identifier* lineage))))))))

(-> desktop-supervisor-tests--child (pathname) pathname)
(defun desktop-supervisor-tests--child (root)
  "Write ROOT's executable fake desktop child and return its pathname."
  (let ((script (merge-pathnames "fake-desktop-child" root)))
    (with-open-file (stream script :direction ':output
                                   :if-exists ':supersede)
      (write-string *desktop-supervisor-tests-child-source* stream))
    (sb-posix:chmod (namestring script) #o755)
    script))

(-> desktop-supervisor-tests--count (pathname) integer)
(defun desktop-supervisor-tests--count (root)
  "Return how many times ROOT's fake child has run."
  (let ((pathname (merge-pathnames "child-count" root)))
    (if (probe-file pathname)
        (parse-integer (string-trim '(#\Space #\Newline #\Return)
                                    (uiop:read-file-string pathname)))
        0)))

(-> desktop-supervisor-tests--run
    (desktop-profile pathname string
     &key (:ready-timeout real) (:retry-limit integer)
          (:sleep-function (option function)) (:fail-id string)
          (:select-template string) (:success-id string))
    integer)
(defun desktop-supervisor-tests--run
    (profile root mode
     &key (ready-timeout 5) retry-limit sleep-function fail-id
          select-template success-id)
  "Supervise ROOT's fake child in MODE and return the supervisor status."
  (let* ((configuration (desktop-profile-configuration profile))
         (command
           (list (namestring (desktop-supervisor-tests--child root))
                 mode
                 (namestring (merge-pathnames "child-count" root))
                 (namestring (configuration-current-image-commit-path
                              configuration))
                 (or fail-id "")
                 (or select-template "")
                 (or success-id ""))))
    (caprilith-supervisor-run
     profile command
     :ready-timeout-seconds ready-timeout
     :retry-limit           (or retry-limit *desktop-supervisor-default-retry-limit*)
     :sleep-function        (or sleep-function #'sleep))))

(-> desktop-supervisor-tests--selection-template
    (string pathname pathname)
    pathname)
(defun desktop-supervisor-tests--selection-template
    (identifier script destination)
  "Write the selection form selecting IDENTIFIER's SCRIPT to DESTINATION."
  (image-commit--write-form-atomically
   destination
   (list :current-image-commit
         :version  1
         :id       identifier
         :manifest (namestring
                    (merge-pathnames
                     "manifest.sexp"
                     (uiop:pathname-directory-pathname script)))))
  destination)

(-> desktop-supervisor-tests--confirm (configuration string) list)
(defun desktop-supervisor-tests--confirm (configuration identifier)
  "Append the committed result making IDENTIFIER a confirmed generation."
  (mutation-journal-append
   configuration
   (list :mutation :kind :image-commit :id identifier :result ':committed)))

(-> desktop-supervisor-tests--candidate
    (configuration string string &key (:parent (option string)))
    pathname)
(defun desktop-supervisor-tests--candidate
    (configuration identifier source &key parent)
  "Write IDENTIFIER's candidate replaying SOURCE beneath PARENT."
  (let* ((directory (image-commit--directory configuration identifier))
         (script    (merge-pathnames "reconstruct.lisp" directory))
         (manifest  (merge-pathnames "manifest.sexp" directory))
         (entries
           (list (list :kind    ':legacy
                       :id      (make-identifier)
                       :target  "DESKTOP-SUPERVISOR-CANDIDATE"
                       :package "AUTOLITH"
                       :source  source
                       :tracked nil))))
    (ensure-directories-exist script)
    (image-commit-write-script script
                               :identifier identifier
                               :title      "Desktop supervisor candidate"
                               :entries    entries)
    (image-commit--write-form-atomically
     manifest
     (image-commit--manifest-form
      :identifier                    identifier
      :parent-identifier             parent
      :title                         "Desktop supervisor candidate"
      :source-commit                 nil
      :script-pathname               script
      :entries                       entries
      :consumed-mutation-identifiers nil
      :journal-position              0
      :created-at                    (get-universal-time)))
    script))

(-> test-desktop-supervisor-ready () null)
(defun test-desktop-supervisor-ready ()
  "A clean child that reports the selected generation exits zero without restart."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((sleeps nil))
       (test-assert (eql *desktop-supervisor-default-ready-timeout-seconds* 30)
                    "the default readiness timeout is exactly 30 seconds")
       (test-assert (eql *desktop-supervisor-default-retry-limit* 2)
                    "the default pre-health retry limit is exactly two")
       (let ((status
               (desktop-supervisor-tests--run
                profile root "clean"
                :sleep-function (lambda (seconds)
                                  (push seconds sleeps)))))
         (test-assert (eql status 0)
                      "a clean explicit child exit returns zero")
         (test-assert (= 1 (desktop-supervisor-tests--count root))
                      "a clean child is launched exactly once")
         (test-assert (null sleeps)
                      "a clean child is never backed off")))))
  nil)

(-> test-desktop-supervisor-prehealth-retry () null)
(defun test-desktop-supervisor-prehealth-retry ()
  "A child that exits before readiness retries the same generation at most twice."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((status (desktop-supervisor-tests--run
                    profile root "fail-twice" :retry-limit 2)))
       (test-assert (eql status 0)
                    "the third same-generation attempt becomes ready")
       (test-assert (= 3 (desktop-supervisor-tests--count root))
                    "the initial attempt plus two retries run"))))
  nil)

(-> test-desktop-supervisor-ready-timeout () null)
(defun test-desktop-supervisor-ready-timeout ()
  "A child that never reports readiness is terminated and returns honestly."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((status (desktop-supervisor-tests--run
                    profile root "hang"
                    :ready-timeout 1
                    :retry-limit   0)))
       (test-assert (eql status 1)
                    "readiness timeout without a confirmed parent is nonzero")
       (test-assert (= 1 (desktop-supervisor-tests--count root))
                    "a zero retry limit admits only the initial attempt"))))
  nil)

(-> test-desktop-supervisor-rejects-foreign-ready () null)
(defun test-desktop-supervisor-rejects-foreign-ready ()
  "A readiness line for another generation never makes the child healthy."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((status (desktop-supervisor-tests--run
                    profile root "wrong-generation" :retry-limit 2)))
       (test-assert (eql status 1)
                    "a foreign readiness marker does not produce health")
       (test-assert (= 3 (desktop-supervisor-tests--count root))
                    "a foreign marker follows the bounded retry path"))))
  nil)

(-> test-desktop-supervisor-rolls-back () null)
(defun test-desktop-supervisor-rolls-back ()
  "Repeated pre-health failure selects, journals, and starts the confirmed parent."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let* ((configuration (desktop-profile-configuration profile))
            (parent-id     (make-identifier))
            (child-id      (make-identifier))
            (child-script
              (desktop-supervisor-tests--candidate
               configuration child-id
               "(defun desktop-supervisor-child () :candidate)"
               :parent parent-id)))
       (desktop-supervisor-tests--candidate
        configuration parent-id
        "(defun desktop-supervisor-parent () :confirmed)")
       (desktop-supervisor-tests--confirm configuration parent-id)
       (desktop-probe-tests--select configuration child-id child-script)
       (let ((status (desktop-supervisor-tests--run
                      profile root "fail-when-id"
                      :fail-id     child-id
                      :retry-limit 2)))
         (test-assert (eql status 0)
                      "the confirmed parent starts and exits cleanly")
         (test-assert (string= (desktop-generation-tests--current-id profile)
                               parent-id)
                      "the confirmed parent becomes the selection")
         (test-assert (= 4 (desktop-supervisor-tests--count root))
                      "three failed attempts precede one parent launch")
         (let ((rollback
                 (find-if
                  (lambda (record)
                    (and (eq (first record) ':mutation)
                         (eq (getf (rest record) :result) ':rolled-back)
                         (string= (getf (rest record) :previous) child-id)))
                  (mutation-journal-read-records configuration))))
           (test-assert rollback
                        "automatic rollback journals durable evidence")
           (test-assert (string= (getf (rest rollback) :id) parent-id)
                        "rollback evidence names the confirmed parent")
           (test-assert (eq (getf (rest rollback) :reason) ':supervisor-prehealth)
                        "rollback evidence names supervisor recovery"))))))
  nil)

(-> test-desktop-supervisor-rolls-back-last-selection () null)
(defun test-desktop-supervisor-rolls-back-last-selection ()
  "Rollback follows the selection reached after a healthy crash, not the first one."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let* ((configuration (desktop-profile-configuration profile))
            (parent-id     (make-identifier))
            (parent-script
              (desktop-supervisor-tests--candidate
               configuration parent-id
               "(defun desktop-supervisor-parent () :confirmed)"))
            (child-id      (make-identifier))
            (child-script
              (desktop-supervisor-tests--candidate
               configuration child-id
               "(defun desktop-supervisor-child () :candidate)"
               :parent parent-id))
            (template
              (desktop-supervisor-tests--selection-template
               child-id child-script
               (merge-pathnames "selection-template.sexp" root))))
       (desktop-supervisor-tests--confirm configuration parent-id)
       (desktop-probe-tests--select configuration parent-id parent-script)
       (let ((status
               (desktop-supervisor-tests--run
                profile root "select-then-crash"
                :select-template (namestring template)
                :success-id      parent-id
                :retry-limit     2)))
         (test-assert (eql status 0)
                      "the last selection's confirmed parent starts cleanly")
         (test-assert (string= (desktop-generation-tests--current-id profile)
                               parent-id)
                      "rollback returns to the last selection's parent")
         (test-assert (= 5 (desktop-supervisor-tests--count root))
                      "one healthy crash and three child failures precede rollback")
         (let ((rollback
                 (find-if
                  (lambda (record)
                    (and (eq (first record) ':mutation)
                         (eq (getf (rest record) :result) ':rolled-back)
                         (string= (getf (rest record) :previous) child-id)))
                  (mutation-journal-read-records configuration))))
           (test-assert rollback
                        "rollback evidence follows the last attempted selection")
           (test-assert (eq (getf (rest rollback) :reason) ':supervisor-prehealth)
                        "stale-selection rollback records supervisor recovery"))))))
  nil)

(-> test-desktop-supervisor-rolls-back-nearest-confirmed () null)
(defun test-desktop-supervisor-rolls-back-nearest-confirmed ()
  "Rollback skips an unconfirmed immediate parent for the nearest confirmed ancestor."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let* ((configuration (desktop-profile-configuration profile))
            (root-id       (make-identifier))
            (middle-id     (make-identifier))
            (child-id      (make-identifier))
            (child-script
              (desktop-supervisor-tests--candidate
               configuration child-id
               "(defun desktop-supervisor-child () :candidate)"
               :parent middle-id)))
       (desktop-supervisor-tests--candidate
        configuration root-id
        "(defun desktop-supervisor-root () :confirmed)")
       (desktop-supervisor-tests--candidate
        configuration middle-id
        "(defun desktop-supervisor-middle () :unconfirmed)"
        :parent root-id)
       (desktop-supervisor-tests--confirm configuration root-id)
       (desktop-probe-tests--select configuration child-id child-script)
       (let ((status (desktop-supervisor-tests--run
                      profile root "fail-when-id"
                      :fail-id     child-id
                      :retry-limit 2)))
         (test-assert (eql status 0)
                      "the nearest confirmed ancestor starts cleanly")
         (test-assert (string= (desktop-generation-tests--current-id profile)
                               root-id)
                      "rollback skips the unconfirmed immediate parent")
         (test-assert (= 4 (desktop-supervisor-tests--count root))
                      "three failures precede one confirmed ancestor launch")
         (let ((rollback
                 (find-if
                  (lambda (record)
                    (and (eq (first record) ':mutation)
                         (eq (getf (rest record) :result) ':rolled-back)
                         (string= (getf (rest record) :previous) child-id)))
                  (mutation-journal-read-records configuration))))
           (test-assert (and rollback
                             (string= (getf (rest rollback) :id) root-id))
                        "rollback evidence names the confirmed ancestor"))))))
  nil)

(-> test-desktop-supervisor-rollback-without-confirmed () null)
(defun test-desktop-supervisor-rollback-without-confirmed ()
  "No confirmed ancestor ends rollback honestly without looping."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let* ((configuration (desktop-profile-configuration profile))
            (parent-id     (make-identifier))
            (child-id      (make-identifier))
            (child-script
              (desktop-supervisor-tests--candidate
               configuration child-id
               "(defun desktop-supervisor-child () :candidate)"
               :parent parent-id)))
       (desktop-supervisor-tests--candidate
        configuration parent-id
        "(defun desktop-supervisor-parent () :unconfirmed)")
       (desktop-probe-tests--select configuration child-id child-script)
       (let ((status (desktop-supervisor-tests--run
                      profile root "fail-when-id"
                      :fail-id     child-id
                      :retry-limit 2)))
         (test-assert (eql status 1)
                      "no confirmed ancestor returns a nonzero status")
         (test-assert (= 3 (desktop-supervisor-tests--count root))
                      "rollback launches nothing beyond the bounded attempts")
         (test-assert (string= (desktop-generation-tests--current-id profile)
                               child-id)
                      "the failed selection remains selected")))))
  nil)

(-> test-desktop-supervisor-rollback-cycle () null)
(defun test-desktop-supervisor-rollback-cycle ()
  "A cyclic corrupt lineage terminates without selecting a generation."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let* ((configuration (desktop-profile-configuration profile))
            (first-id      (make-identifier))
            (second-id     (make-identifier))
            (second-script
              (desktop-supervisor-tests--candidate
               configuration second-id
               "(defun desktop-supervisor-second () :candidate)"
               :parent first-id)))
       (desktop-supervisor-tests--candidate
        configuration first-id
        "(defun desktop-supervisor-first () :candidate)"
        :parent second-id)
       (desktop-probe-tests--select configuration second-id second-script)
       (let ((status (desktop-supervisor-tests--run
                      profile root "fail-when-id"
                      :fail-id     second-id
                      :retry-limit 2)))
         (test-assert (eql status 1)
                      "a cyclic lineage returns a nonzero status")
         (test-assert (= 3 (desktop-supervisor-tests--count root))
                      "cyclic lineage search admits no extra launches")))))
  nil)

(-> test-desktop-supervisor-posthealth-restart () null)
(defun test-desktop-supervisor-posthealth-restart ()
  "A healthy child crash restarts the selected generation after bounded backoff."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((sleeps nil))
       (let ((status
               (desktop-supervisor-tests--run
                profile root "crash-once"
                :sleep-function (lambda (seconds)
                                  (push seconds sleeps)))))
         (test-assert (eql status 0)
                      "the restarted healthy child exits cleanly")
         (test-assert (= 2 (desktop-supervisor-tests--count root))
                      "one crash causes exactly one restart")
         (test-assert (and (= 1 (length sleeps))
                           (plusp (first sleeps)))
                      "the restart waits through the injected sleep")))))
  nil)

(-> test-desktop-supervisor-restart-request () null)
(defun test-desktop-supervisor-restart-request ()
  "The child's explicit restart status restarts the selected generation."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (let ((sleeps nil))
       (let ((status
               (desktop-supervisor-tests--run
                profile root "restart-once"
                :sleep-function (lambda (seconds)
                                  (push seconds sleeps)))))
         (test-assert (eql status 0)
                      "the restarted child exits cleanly")
         (test-assert (= 2 (desktop-supervisor-tests--count root))
                      "a restart request causes exactly one restart")
         (test-assert (and (= 1 (length sleeps))
                           (plusp (first sleeps)))
                      "the restart request waits through injected sleep")))))
  nil)

(-> test-desktop-supervisor-restart-request-consumption () null)
(defun test-desktop-supervisor-restart-request-consumption ()
  "The child boundary reads Task 4's controller request and maps its exit status."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (declare (ignore root))
     (let ((controller
             (desktop-commit-controller-create
              profile
              :publish-function #'desktop-generation-publish
              :probe-function   #'desktop-replay-probe)))
       (test-assert
        (null (funcall (desktop-child-restart-request-function controller)))
        "a fresh controller requests no restart")
       (setf (desktop-commit-controller-restart-request controller)
             (list :generation "prior"))
       (test-assert
        (equal (funcall (desktop-child-restart-request-function controller))
               (list :generation "prior"))
        "the child boundary observes the controller-local request")
       (test-assert (eql (desktop-child-exit-code ':restart-requested)
                         *desktop-child-restart-exit-code*)
                    "a restart request maps to the explicit child status")
       (test-assert (eql (desktop-child-exit-code nil) 0)
                    "a clean window exit maps to zero"))))
  nil)

(-> test-desktop-supervisor-replay-failure () null)
(defun test-desktop-supervisor-replay-failure ()
  "A returned replay failure withholds readiness and reports an unhealthy startup."
  (desktop-supervisor-tests--call-with-profile
   (lambda (profile root)
     (declare (ignore root))
     (let* ((configuration (desktop-profile-configuration profile))
            (identifier    (make-identifier))
            (script
              (desktop-supervisor-tests--candidate
               configuration identifier
               "(error \"synthetic desktop replay failure\")")))
       (desktop-probe-tests--select configuration identifier script)
       (let* ((caught nil)
              (result :unset)
              (output
                (with-output-to-string (stream)
                  (let ((*standard-output* stream))
                    (handler-case
                        (setf result (desktop-child-main :profile "supervisor"))
                      (image-commit-error (condition)
                        (setf caught condition)))))))
         (test-assert (eql result :unset)
                      "an unhealthy replay returns no child status")
         (test-assert caught
                      "a returned replay failure fails child startup")
         (test-assert
          (and caught
               (eq (image-commit-error-stage caught) ':startup-replay))
          "the failure reports the startup-replay stage")
         (test-assert (not (search *desktop-child-ready-marker* output))
                      "an unhealthy replay never emits readiness")))))
  nil)

(-> test-desktop-supervisor-gtk-free () null)
(defun test-desktop-supervisor-gtk-free ()
  "The supervisor system and source stay outside the GTK dependency."
  (let* ((system      (asdf:find-system :autolith/desktop-core))
         (source-root (asdf:system-source-directory system))
         (supervisor  (merge-pathnames "src/desktop/supervisor.lisp" source-root))
         (launcher    (merge-pathnames "script/caprilith-supervisor.lisp" source-root))
         (shell       (merge-pathnames "bin/caprilith" source-root)))
    (test-assert
     (not (member :cl-gtk4 (asdf:system-depends-on system)))
     "the desktop-core system has no GTK dependency")
    (test-assert
     (not (search "gtk:" (string-downcase
                          (uiop:read-file-string supervisor))))
     "the supervisor source makes no GTK call")
    (test-assert
     (and (search "autolith/desktop-core"
                  (uiop:read-file-string launcher))
          (search "caprilith-supervisor.lisp"
                  (uiop:read-file-string shell)))
     "the stable launcher runs the GTK-free supervisor"))
  nil)
