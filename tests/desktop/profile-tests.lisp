(in-package #:autolith)

;;;; -- Desktop Profile Tests --

(-> desktop-profile-tests--call-with-xdg (pathname function) t)
(defun desktop-profile-tests--call-with-xdg (root function)
  "Call FUNCTION with every XDG root beneath ROOT and restore the environment."
  (let* ((bindings
           (list (cons "XDG_CONFIG_HOME" (merge-pathnames "xdg-config/" root))
                 (cons "XDG_DATA_HOME" (merge-pathnames "xdg-data/" root))
                 (cons "XDG_STATE_HOME" (merge-pathnames "xdg-state/" root))
                 (cons "XDG_CACHE_HOME" (merge-pathnames "xdg-cache/" root))
                 (cons "XDG_RUNTIME_DIR" (merge-pathnames "runtime/" root))))
         (saved (mapcar (lambda (binding)
                          (cons (car binding) (uiop:getenv (car binding))))
                        bindings)))
    (unwind-protect
         (progn
           (dolist (binding bindings)
             (platform-setenv (car binding) (namestring (cdr binding))))
           (funcall function))
      (dolist (binding saved)
        (if (cdr binding)
            (platform-setenv (car binding) (cdr binding))
            (platform-unsetenv (car binding)))))))

(-> desktop-profile-tests--below-p (pathname pathname) boolean)
(defun desktop-profile-tests--below-p (path root)
  "Return true when PATH is a subpath of ROOT."
  (and (uiop:subpathp path root) t))

(-> desktop-profile-tests--private-history-p (desktop-profile) boolean)
(defun desktop-profile-tests--private-history-p (profile)
  "Return true when PROFILE's private history is beneath its state root."
  (desktop-profile-tests--below-p
   (desktop-profile-path profile :history)
   (desktop-profile-path profile :state)))

(-> test-desktop-profile-independent-roots () null)
(defun test-desktop-profile-independent-roots ()
  "The desktop profile owns mutation storage separate from the server's."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-profile-tests--call-with-xdg
      root
      (lambda ()
        (let* ((server      (test-configuration))
               (config-root (merge-pathnames "desktop/config/" root))
               (data-root   (merge-pathnames "desktop/data/" root))
               (state-root  (merge-pathnames "desktop/state/" root))
               (cache-root  (merge-pathnames "desktop/cache/" root))
               (profile
                 (desktop-profile-create
                  :profile     "alpha"
                  :source-root (asdf:system-source-directory :autolith)
                  :config-root config-root
                  :data-root   data-root
                  :state-root  state-root
                  :cache-root  cache-root)))
          (test-assert
           (equal (desktop-profile-path profile :config) config-root)
           "explicit desktop roots are kept exactly")
          (test-assert
           (desktop-profile-tests--below-p
            (desktop-profile-path profile :generations) data-root)
           "immutable generations live beneath the desktop data root")
          (test-assert
           (desktop-profile-tests--below-p
            (desktop-profile-path profile :journal) state-root)
           "the mutation journal lives beneath the desktop state root")
          (test-assert
           (desktop-profile-tests--below-p
            (desktop-profile-path profile :selection) state-root)
           "the generation selection lives beneath the desktop state root")
          (test-assert
           (desktop-profile-tests--private-history-p profile)
           "private history lives beneath the desktop state root")
          (test-assert
           (equal (file-namestring (desktop-profile-path profile :journal))
                  "mutations.sexp")
           "the journal keeps the established mutation filename")
          (test-assert
           (equal (file-namestring (desktop-profile-path profile :selection))
                  "current-image-commit.sexp")
           "the selection keeps the established image-commit filename")
          (dolist (kind '(:journal :selection :generations :history))
            (test-assert
             (not (equal (namestring (desktop-profile-path profile kind))
                         (namestring
                          (ecase kind
                            (:journal (configuration-journal-path server))
                            (:selection
                             (configuration-current-image-commit-path server))
                            (:generations
                             (configuration-image-commit-root server))
                            (:history
                             (configuration-mutation-history-root server))))))
             (format nil "desktop ~A storage is separate from the server's" kind)))
          (test-assert
           (equal (file-namestring (desktop-profile-path profile :runtime-lock))
                  "alpha.lock")
           "the runtime lock keeps the shell's profile lock name")
          (test-assert
           (desktop-profile-tests--below-p
            (desktop-profile-path profile :runtime-lock)
            (merge-pathnames "runtime/caprilith/" root))
           "the runtime lock lives in the shell's XDG runtime directory")
          (let ((default (desktop-profile-create :profile "default")))
            (dolist (kind-and-base
                      (list (cons :config "xdg-config/")
                            (cons :data "xdg-data/")
                            (cons :state "xdg-state/")
                            (cons :cache "xdg-cache/")))
              (test-assert
               (desktop-profile-tests--below-p
               (desktop-profile-path default (car kind-and-base))
               (merge-pathnames (format nil "~A/caprilith/default/"
                                        (cdr kind-and-base))
                                root))
               (format nil "default ~A is resolved beneath caprilith"
                       (car kind-and-base)))))))))))

(-> test-desktop-profile-private-permissions () null)
(defun test-desktop-profile-private-permissions ()
  "Every profile root and file is owner-only, including pre-existing ones."
  (with-test-fixture (':posix-adapter "desktop profile private permissions")
    (test-call-with-temporary-root
     (lambda (root)
       (desktop-profile-tests--call-with-xdg
        root
        (lambda ()
          (let* ((config-root (merge-pathnames "broad/config/" root))
                 (data-root   (merge-pathnames "broad/data/" root))
                 (state-root  (merge-pathnames "broad/state/" root))
                 (cache-root  (merge-pathnames "broad/cache/" root))
                 (journal     (merge-pathnames "mutations.sexp" state-root))
                 (selection   (merge-pathnames "current-image-commit.sexp"
                                               state-root)))
            (dolist (directory (list config-root data-root state-root cache-root
                                     (merge-pathnames "image-commits/" data-root)
                                     (merge-pathnames "mutation-history/"
                                                      state-root)))
              (ensure-directories-exist directory)
              (test-fixture-set-file-mode *platform* directory #o777))
            (dolist (file (list journal selection))
              (ensure-directories-exist file)
              (with-open-file (stream file :direction ':output
                                           :if-exists ':supersede
                                           :if-does-not-exist ':create)
                (write-string "fixture" stream))
              (test-fixture-set-file-mode *platform* file #o666))
            (let ((profile
                    (desktop-profile-create
                     :profile     "private"
                     :source-root (asdf:system-source-directory :autolith)
                     :config-root config-root
                     :data-root   data-root
                     :state-root  state-root
                     :cache-root  cache-root)))
              (dolist (kind '(:config :data :state :cache :generations :history))
                (test-assert
                 (test-fixture-permissions-p
                  *platform* (desktop-profile-path profile kind)
                  ':private-directory)
                 (format nil "~A root is corrected to owner-only access" kind)))
              (dolist (kind '(:journal :selection))
                (test-assert
                 (test-fixture-permissions-p
                  *platform* (desktop-profile-path profile kind)
                  ':private-file)
                 (format nil "~A file is corrected to owner-only access" kind))))
            (let ((fresh
                    (desktop-profile-create
                     :profile     "fresh"
                     :source-root (asdf:system-source-directory :autolith)
                     :config-root (merge-pathnames "fresh/config/" root)
                     :data-root   (merge-pathnames "fresh/data/" root)
                     :state-root  (merge-pathnames "fresh/state/" root)
                     :cache-root  (merge-pathnames "fresh/cache/" root))))
              (test-assert
               (test-fixture-permissions-p
                *platform* (desktop-profile-path fresh :journal)
                ':private-file)
               "a newly created journal is owner-read/write only")))))))))

(-> desktop-profile-tests--source-status (pathname) string)
(defun desktop-profile-tests--source-status (source-root)
  "Return SOURCE-ROOT's porcelain status."
  (string-trim
   '(#\Newline #\Return)
   (uiop:run-program
    (list "git" "-C" (namestring source-root) "status" "--porcelain")
    :output ':string
    :error-output ':output)))

(-> test-desktop-profile-no-source-writes () null)
(defun test-desktop-profile-no-source-writes ()
  "Creating a profile never changes the source checkout or workspace history."
  (test-call-with-temporary-root
   (lambda (root)
     (desktop-profile-tests--call-with-xdg
      root
      (lambda ()
        (let* ((source-root (asdf:system-source-directory :autolith))
               (before      (desktop-profile-tests--source-status source-root)))
          (desktop-profile-create
           :profile     "no-writes"
           :source-root source-root
           :config-root (merge-pathnames "profile/config/" root)
           :data-root   (merge-pathnames "profile/data/" root)
           :state-root  (merge-pathnames "profile/state/" root)
           :cache-root  (merge-pathnames "profile/cache/" root))
          (test-assert
           (equal before
                  (desktop-profile-tests--source-status source-root))
           "profile creation leaves the tracked source checkout unchanged")))))))
