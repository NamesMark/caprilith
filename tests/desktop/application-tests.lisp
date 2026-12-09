(in-package #:autolith)

;;;; -- Desktop Application Tests --

(cffi:defcfun ("cairo_image_surface_create" %desktop-application-tests-surface-create)
    :pointer
  (format :int) (width :int) (height :int))

(cffi:defcfun ("cairo_surface_destroy" %desktop-application-tests-surface-destroy)
    :void
  (surface :pointer))

(cffi:defcfun ("cairo_surface_status" %desktop-application-tests-surface-status)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_create" %desktop-application-tests-context-create)
    :pointer
  (surface :pointer))

(cffi:defcfun ("cairo_destroy" %desktop-application-tests-context-destroy)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_status" %desktop-application-tests-context-status)
    :int
  (context :pointer))

(-> desktop-application-tests--avatar-states-draw-p () boolean)
(defun desktop-application-tests--avatar-states-draw-p ()
  "Draw every avatar state at 420 by 420 and report whether Cairo stayed clean."
  (let ((surface (%desktop-application-tests-surface-create
                  0 +desktop-avatar-size+ +desktop-avatar-size+)))
    (unwind-protect
         (let ((context (%desktop-application-tests-context-create surface)))
           (unwind-protect
                (let ((clean-p (zerop
                                (%desktop-application-tests-surface-status surface))))
                  (dolist (state +desktop-avatar-states+)
                    (desktop-avatar--draw-state state :tick 0 :context context
                                                :width  +desktop-avatar-size+
                                                :height +desktop-avatar-size+)
                    (unless (zerop
                             (%desktop-application-tests-context-status context))
                      (setf clean-p nil)))
                  clean-p)
             (%desktop-application-tests-context-destroy context)))
      (%desktop-application-tests-surface-destroy surface))))

(-> test-desktop-theme-dark-tokens () null)
(defun test-desktop-theme-dark-tokens ()
  "The theme carries the required dark palette and no light-shell reversal."
  (let ((css (string-downcase autolith::+desktop-theme-css+)))
    (dolist (token '("#10131f" "#191e2e" "#242b3d" "#f2f4fa"
                     "#9ba7bd" "#9c8cff" "#79e2c2"))
      (test-assert (search token css)
                   (format nil "the dark palette contains ~A" token)))
    (test-assert (search "background-color: #10131f" css)
                 "the window role uses the dark window token")
    (dolist (token '("#f7f3fb" "#fffdfe" "#fbf8fe" "#2b2538" "#7b63c9"))
      (test-assert (not (search token css))
                   (format nil "the theme does not keep light token ~A" token)))
    (dolist (token '("rgba(16, 19, 31, 0.06)" "#desktop-shell-header"
                     "#desktop-companion-stage"
                     "#desktop-capability-list" "#desktop-capability-run"
                     "#desktop-operations-tabs tab:checked" "#b4a7ff"))
      (test-assert (search token css)
                   (format nil "the selected theme styles ~A" token)))
    (test-assert (search "#desktop-conversation-view.chat-focused" css)
                 "the selected theme styles the focused reading surface"))
  nil)

(-> desktop-application-smoke-test () null)
(defun desktop-application-smoke-test ()
  "Exercise one window on the selected display and require a clean exit."
  (let ((observed nil) (returned-p nil))
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (desktop-theme-install)
              (desktop-theme-install)
              (setf observed
                    (list :title          (gtk:window-title window)
                          :visible        (gtk:widget-visible-p window)
                          :resizable      (gtk:window-resizable-p window)
                          :normal         (gtk:windowp window)
                          :default-size   (multiple-value-list
                                           (gtk:window-default-size window))
                          :theme          (not (null *desktop-theme-provider*))
                          :theme-installs *desktop-theme-install-count*
                          :drawing        (desktop-application-tests--avatar-states-draw-p)
                          :windows        (length (glib:glist-list
                                                   (gtk:application-windows
                                                    gio:*application*)))))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t)
      (setf returned-p t))
    (test-assert returned-p "the smoke run exits after the window closes")
    (test-assert (equal (getf observed :title) "Caprilith")
                 "the smoke run presents one Caprilith window")
    (test-assert (getf observed :visible) "the smoke window is visible")
    (test-assert (getf observed :normal) "the smoke window is an ordinary GtkWindow")
    (test-assert (getf observed :resizable) "the smoke window is resizable")
    (test-assert (equal (getf observed :default-size) '(760 860))
                 "the mapped shell restores its 760 by 860 compact size")
    (test-assert (getf observed :theme) "the application installs its visual theme")
    (test-assert (eql (getf observed :theme-installs) 1)
                 "repeated theme installation keeps exactly one provider")
    (test-assert (getf observed :drawing)
                 "every avatar state draws at 420 by 420 without a Cairo error")
    (test-assert (eql (getf observed :windows) 1)
                 "the application manages exactly one window")
    nil))

(-> test-desktop-application-activate-schedules-capture () null)
(defun test-desktop-application-activate-schedules-capture ()
  "GTK activation only schedules attachment and performs no capture or root work."
  (let ((attach-called nil)
        (forbidden     nil)
        (profile       (make-instance 'desktop-profile)))
    (test-call-with-function-replacements
     (list
      (list 'desktop-application--attach
            (lambda (view configuration desktop-profile)
              (declare (ignore view configuration desktop-profile))
              (setf attach-called t)
              (gtk:idle-add
               (lambda ()
                 (gio:application-quit gio:*application*)
                 nil))))
      (list 'desktop-capture-service-create
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf forbidden t)
              nil))
      (list 'desktop-capture-service-cleanup
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf forbidden t)
              nil))
      (list 'platform-make-private
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf forbidden t)
              nil))
      (list 'desktop-portal-create
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf forbidden t)
              nil)))
     (lambda ()
       (desktop-application-run
        :configuration   (test-configuration)
        :desktop-profile profile)))
    (test-assert attach-called
                 "activation schedules the worker that attaches the channel")
    (test-assert (null forbidden)
                 "activation performs no capture creation, cleanup, portal or root work"))
  nil)

(-> test-desktop-application-attach-creates-capture-on-worker () null)
(defun test-desktop-application-attach-creates-capture-on-worker ()
  "Attachment creates and installs the capture service on its worker before switching.

A retried attachment keeps the installed service instead of starting another."
  (let ((posted         nil)
        (events         nil)
        (created-thread nil)
        (worker         nil)
        (installed      nil)
        (view           (%make-desktop-conversation-view))
        (profile        (make-instance 'desktop-profile)))
    (test-call-with-function-replacements
     (list
      (list 'desktop-conversation-view--post-worker
            (lambda (view function)
              (declare (ignore view))
              (setf posted function)))
      (list 'desktop-application--open-channel
            (lambda (configuration)
              (declare (ignore configuration))
              (push :open events)
              "channel"))
      (list 'desktop-capture-service-create
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (setf created-thread (current-thread))
              (push :create events)
              'service))
      (list 'desktop-conversation-view-subscription
            (lambda (view)
              (declare (ignore view))
              'subscription))
      (list 'desktop-subscription-capture-service
            (lambda (subscription)
              (declare (ignore subscription))
              installed))
      (list 'desktop-subscription-install-capture-service
            (lambda (subscription service)
              (declare (ignore subscription))
              (push :install events)
              (setf installed service)))
      (list 'desktop-conversation-view--replace-channel
            (lambda (view channel)
              (declare (ignore view channel))
              (push :select events))))
     (lambda ()
       (desktop-application--attach view (test-configuration) profile)
       (test-assert posted
                    "attachment schedules one worker function")
       (test-assert (null events)
                    "the caller performs no channel or capture work")
       (setf worker
             (sb-thread:make-thread
              (lambda () (funcall posted))
              :name "Autolith desktop attach test worker"))
       (sb-thread:join-thread worker)
       (test-assert (eq created-thread worker)
                    "the capture service is created on the attach worker")
       (test-assert (equal (reverse events) '(:open :create :install :select))
                    "the service is installed before the channel switch")
       (desktop-application--attach view (test-configuration) profile)
       (funcall posted)
       (test-assert (equal (reverse events) '(:open :create :install :select :open :select))
                    "a retried attachment reuses the installed capture service"))))
  nil)

(-> test-desktop-application-async-teardown () null)
(defun test-desktop-application-async-teardown ()
  "Window teardown closes its subscription on a worker that entry waits for."
  (let ((close-called     nil)
        (teardown-release nil)
        (closing-thread   nil)
        (completed-p      nil)
        (gtk-thread       nil))
    (setf close-called     (sb-thread:make-semaphore)
          teardown-release (sb-thread:make-semaphore))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-close
            (lambda (subscription)
              (declare (ignore subscription))
              (setf closing-thread (current-thread))
              (sb-thread:signal-semaphore close-called)
              (sb-thread:wait-on-semaphore teardown-release)
              (setf completed-p t))))
     (lambda ()
       (sb-thread:make-thread
        (lambda ()
          (sleep 0.1)
          (sb-thread:signal-semaphore teardown-release))
        :name "desktop async teardown releaser")
       (let ((*desktop-application-smoke-test-observer*
               (lambda (window)
                 (setf gtk-thread (current-thread))
                 (gtk:idle-add
                  (lambda ()
                    (gtk:window-close window)
                    nil)))))
         (desktop-application-run :smoke-test-p t))
       (test-assert (sb-thread:wait-on-semaphore close-called :timeout 5)
                    "window destroy starts subscription teardown")
       (test-assert (not (eq closing-thread gtk-thread))
                    "subscription teardown runs off the GTK thread")
       (test-assert completed-p
                    "the application entry waits for teardown before returning")))
    nil))

(-> test-desktop-child-discovers-shared-world () null)
(defun test-desktop-child-discovers-shared-world ()
  "A desktop child replays its profile while discovering the ordinary running world.

The profile owns replay and mutation state. World discovery and subscription use
the ordinary Autolith configuration, so a desktop profile's private endpoint
directory must never decide whether a world is running."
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
                  (namestring (merge-pathnames "runtime/" root))))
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
                 (let* ((world-configuration
                          (configuration-create :defer-provider-validation-p t))
                        (loaded-configuration   nil)
                        (recorded-configuration nil)
                        (recorded-profile       nil)
                        (real-image-state-load  (symbol-function 'image-state-load)))
                   (world-server-tests--call-with-server
                    world-configuration
                    (lambda (server)
                      (declare (ignore server))
                      (test-call-with-function-replacements
                       (list
                        (list 'image-state-load
                              (lambda (configuration &rest arguments)
                                (setf loaded-configuration configuration)
                                (apply real-image-state-load
                                       configuration arguments)))
                        (list 'desktop-application-run
                              (lambda (&key configuration desktop-profile
                                         &allow-other-keys)
                                (setf recorded-configuration configuration
                                      recorded-profile       desktop-profile)
                                nil)))
                       (lambda ()
                         (desktop-child-main :profile "discovery")))
                     (test-assert
                      (and recorded-profile loaded-configuration
                           (eq loaded-configuration
                               (desktop-profile-configuration recorded-profile)))
                      "desktop replay keeps the profile's private configuration")
                     (test-assert
                      (and recorded-configuration
                           (not (eq recorded-configuration loaded-configuration)))
                      "world discovery receives a configuration separate from replay")
                     (test-assert
                      (uiop:subpathp
                       (config :state-root recorded-configuration)
                       (merge-pathnames "xdg-state/autolith/" root))
                      "world discovery reads the ordinary shared Autolith state root")
                     (test-assert
                      (uiop:subpathp
                       (config :state-root loaded-configuration)
                       (merge-pathnames "xdg-state/caprilith/discovery/" root))
                      "desktop replay reads the profile's private state root")
                     (test-assert
                      (world-client-entry recorded-configuration)
                      "the desktop discovers the running world from that shared root")))))
            (setf *image-state-initialized-p*       initialized-p
                  *active-image-commit-identifier*  commit-id
                  *active-image-history-commit*     history
                  *active-image-lineage-identifier* lineage)))))))
  nil)

(-> test-desktop-application-preloads-capri-sprites () null)
(defun test-desktop-application-preloads-capri-sprites ()
  "Cold Capri decode completes before the desktop GTK entry boundary runs."
  (let ((entry-called-p nil)
        (clips-at-entry nil))
    (let ((*desktop-capri-clips* nil))
      (test-call-with-function-replacements
       (list
        (list 'gtk:application-run
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (setf entry-called-p t
                      clips-at-entry *desktop-capri-clips*)
                nil)))
       (lambda ()
         (desktop-application-run :smoke-test-p t)))
      (test-assert entry-called-p
                   "the desktop reaches its GTK entry boundary")
      (test-assert (and (hash-table-p clips-at-entry)
                        (= 8 (hash-table-count clips-at-entry)))
                   "all eight Capri clips decode before GTK starts")))
  nil)

(-> test-desktop-open-channel-never-starts-world () null)
(defun test-desktop-open-channel-never-starts-world ()
  "Losing the race after discovery reports unavailable instead of starting a world."
  (with-test-configuration (configuration)
    (let ((launched-p  nil)
          (discoveries 0))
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
                  (when (= (incf discoveries) 1)
                    (list :world-about-to-end)))))
         (lambda ()
           (let ((condition
                   (handler-case
                       (progn
                         (desktop-application--open-channel configuration)
                         nil)
                     (error (caught) caught))))
             (test-assert
              (and condition (typep condition 'desktop-world-unavailable))
              "a lost discovery race reports the world unavailable")
             (test-assert
              (and (typep condition 'desktop-world-unavailable)
                   (equal (desktop-world-unavailable-message condition)
                          "No Autolith world is running. Start Autolith first."))
              "the lost race reports that no world is running")
             (test-assert (not launched-p)
                          "the desktop never attempts to start a world")
             (test-assert (not (world-server-running-p configuration))
                          "no world lease or restart remains")
             (test-assert (null (world-client-entry configuration))
                          "the disposable world directory stays empty"))))))
   nil))
