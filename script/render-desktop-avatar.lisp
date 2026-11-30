(in-package #:cl-user)

;;;; -- Caprilith Companion Contact Sheet --

(require :sb-posix)
(require :asdf)

(let* ((script-path (or *load-truename* (truename *load-pathname*)))
       (source-root (uiop:pathname-parent-directory-pathname
                     (uiop:pathname-directory-pathname script-path)))
       (setup       (merge-pathnames ".qlot/setup.lisp" source-root)))
  (load (merge-pathnames "script/roots.lisp" source-root))
  (load (merge-pathnames "script/runtime-requirement.lisp" source-root))
  (autolith-require-minimum-runtime
   (merge-pathnames "sbcl-minimum.version" source-root))
  (unless (probe-file setup)
    (format *error-output*
            "Caprilith dependencies are missing; run ./script/bootstrap.~%")
    (uiop:quit 1))
  (load setup)
  (autolith-script-configure-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  (asdf:load-system :autolith/desktop))

(cffi:defcfun ("cairo_image_surface_create" contact-surface-create)
    :pointer
  (format :int) (width :int) (height :int))

(cffi:defcfun ("cairo_surface_write_to_png" contact-surface-write-png)
    :int
  (surface :pointer) (pathname :string))

(cffi:defcfun ("cairo_surface_destroy" contact-surface-destroy)
    :void
  (surface :pointer))

(cffi:defcfun ("cairo_surface_status" contact-surface-status)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_create" contact-context-create)
    :pointer
  (surface :pointer))

(cffi:defcfun ("cairo_destroy" contact-context-destroy)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_status" contact-context-status)
    :int
  (context :pointer))

(cffi:defcfun ("cairo_set_source_rgb" contact-source-rgb)
    :void
  (context :pointer) (red :double) (green :double) (blue :double))

(cffi:defcfun ("cairo_set_source_rgba" contact-source-rgba)
    :void
  (context :pointer) (red :double) (green :double) (blue :double) (alpha :double))

(cffi:defcfun ("cairo_paint" contact-paint)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_rectangle" contact-rectangle)
    :void
  (context :pointer) (x :double) (y :double) (width :double) (height :double))

(cffi:defcfun ("cairo_fill" contact-fill)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_move_to" contact-move-to)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_line_to" contact-line-to)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_stroke" contact-stroke)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_set_line_width" contact-line-width)
    :void
  (context :pointer) (width :double))

(cffi:defcfun ("cairo_save" contact-save)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_restore" contact-restore)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_translate" contact-translate)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_select_font_face" contact-select-font)
    :void
  (context :pointer) (family :string) (slant :int) (weight :int))

(cffi:defcfun ("cairo_set_font_size" contact-font-size)
    :void
  (context :pointer) (size :double))

(cffi:defcfun ("cairo_show_text" contact-show-text)
    :void
  (context :pointer) (text :string))

(defparameter *contact-panels*
  '((:idle 0 "idle tick 0")
    (:thinking 32 "thinking blink")
    (:acting 32 "acting mouth")
    (:waiting 32 "waiting blink")
    (:disconnected 0 "disconnected sleep")
    (:error 0 "error glitch"))
  "The avatar states and representative ticks in the contact sheet.")

(let* ((arguments    (uiop:command-line-arguments))
       (output       (first arguments))
       (panel        autolith::+desktop-avatar-size+)
       (panel-extent (coerce panel 'double-float))
       (margin       24.0d0)
       (gutter       20.0d0)
       (label        38.0d0)
       (columns      (length *contact-panels*))
       (width        (round (+ (* 2 margin)
                               (* columns panel-extent)
                               (* (1- columns) gutter))))
       (height       (round (+ margin panel-extent label margin)))
       (surface      (contact-surface-create 0 width height))
       (context      (contact-context-create surface)))
  (unless output
    (format *error-output* "Usage: script/render-desktop-avatar OUTPUT.png~%")
    (uiop:quit 2))
  (unwind-protect
       (progn
         (when (plusp (contact-surface-status surface))
           (error "Cairo could not create the contact-sheet surface."))
         (contact-source-rgb context 0.0627451d0 0.0745098d0 0.1215686d0)
         (contact-paint context)
         (loop for (state tick label-text) in *contact-panels*
               for index below columns
               for panel-x = (+ margin (* index (+ panel-extent gutter)))
               do (progn
                    (contact-source-rgb context 0.0980392d0 0.1176471d0
                                               0.1803922d0)
                    (contact-rectangle context panel-x margin
                                       panel-extent panel-extent)
                    (contact-fill context)
                    (contact-save context)
                    (contact-translate context panel-x margin)
                    (autolith::desktop-avatar--draw-state
                     state :tick tick :context context :width panel :height panel)
                    (contact-restore context)
                    (contact-select-font context "Noto Sans" 0 0)
                    (contact-font-size context 15.0d0)
                    (contact-source-rgba context 0.6078431d0 0.6549020d0
                                         0.7411765d0 0.92d0)
                    (contact-move-to context (+ panel-x 12.0d0)
                                     (+ margin panel-extent 26.0d0))
                    (contact-show-text context label-text)))
         (when (plusp (contact-context-status context))
           (error "Cairo reported an error while drawing the contact sheet."))
         (let ((status (contact-surface-write-png surface output)))
           (unless (zerop status)
             (error "Cairo could not write ~A (status ~D)." output status))))
    (contact-context-destroy context)
    (contact-surface-destroy surface))
  (format t "~A~%" output)
  (uiop:quit 0))
