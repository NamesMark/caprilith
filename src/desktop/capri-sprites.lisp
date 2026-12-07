(in-package #:autolith)

;;;; -- Capri Sprite Clips --

(define-condition desktop-capri-error (error)
  ((message
    :initarg       :message
    :reader        desktop-capri-error-message
    :documentation "A safe description of a missing or malformed sprite strip."))
  (:report (lambda (condition stream)
             (write-string (desktop-capri-error-message condition) stream)))
  (:documentation "A Capri sprite asset that cannot be loaded or validated."))

(-> desktop-capri--fail (string &rest t) nil)
(defun desktop-capri--fail (control &rest arguments)
  "Signal DESKTOP-CAPRI-ERROR with CONTROL and ARGUMENTS."
  (error 'desktop-capri-error :message (apply #'format nil control arguments)))

(defparameter +desktop-capri-tick-ms+ 33
  "The duration of one integer animation tick in milliseconds.")

(defparameter +desktop-capri-blink-first-frame+ 25
  "The first idle source frame that carries the blink overlay.")

(defparameter +desktop-capri-blink-frame-count+ 8
  "The number of frames in the blink overlay.")

(defparameter +desktop-capri-clip-specs+
  '((:idle        "idle.png"        60 116 384 24)
    (:idle-blink  "idle_blink.png"   8 116 384 24)
    (:idle-mouth  "idle_mouth.png"   5 116 384 12)
    (:sleep       "sleep.png"       16 240 384  6)
    (:glitch      "glitch.png"      10 240 384 15))
  "The bundled Capri strips, their frame counts, cell sizes, and rates.")

(cffi:defcfun ("cairo_image_surface_create_from_png"
               %desktop-capri-surface-from-png)
    :pointer
  (pathname :string))

(cffi:defcfun ("cairo_surface_status" %desktop-capri-surface-status)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_image_surface_get_width"
               %desktop-capri-surface-width)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_image_surface_get_height"
               %desktop-capri-surface-height)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_set_source_surface"
               %desktop-capri-set-source-surface)
    :void
  (context :pointer) (surface :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_rectangle" %desktop-capri-rectangle)
    :void
  (context :pointer) (x :double) (y :double) (width :double) (height :double))

(cffi:defcfun ("cairo_clip" %desktop-capri-clip)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_paint" %desktop-capri-paint)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_save" %desktop-capri-save)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_restore" %desktop-capri-restore)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_translate" %desktop-capri-translate)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_scale" %desktop-capri-scale)
    :void
  (context :pointer) (x :double) (y :double))

(defstruct (desktop-capri-clip (:constructor %make-desktop-capri-clip))
  "One immutable Capri strip and its validated Cairo surface."
  key
  pathname
  surface
  (frames 0 :type (integer 1 *))
  (cell-width 0 :type (integer 1 *))
  (cell-height 0 :type (integer 1 *))
  (fps 0 :type (integer 1 *))
  (source-width 0 :type (integer 1 *))
  (source-height 0 :type (integer 1 *)))

(defstruct (desktop-capri-layer (:constructor %make-desktop-capri-layer))
  "One clip drawn at one source frame."
  clip
  (frame-index 0 :type (integer 0 *)))

(defvar *desktop-capri-clips* nil
  "The process-lifetime table of loaded Capri clips.")

(-> desktop-capri--asset-pathname (string) pathname)
(defun desktop-capri--asset-pathname (relative)
  "Return RELATIVE's pathname inside the desktop system."
  (asdf:system-relative-pathname :autolith/desktop relative))

(-> desktop-capri--load-clip
    (keyword &key (:file string) (:frames integer) (:cell-width integer)
     (:cell-height integer) (:fps integer))
    desktop-capri-clip)
(defun desktop-capri--load-clip (key &key file frames cell-width cell-height fps)
  "Load KEY's sprite strip after validating FILE's exact dimensions."
  (unless (and (plusp frames) (plusp cell-width) (plusp cell-height)
               (plusp fps))
    (desktop-capri--fail
     "Capri sprite ~A has a non-positive frame, cell, or rate value." key))
  (let* ((pathname (desktop-capri--asset-pathname
                    (format nil "assets/capri/sprites/~A" file)))
         (surface  nil))
    (unless (probe-file pathname)
      (desktop-capri--fail "Capri sprite ~A is missing at ~A." key pathname))
    (setf surface (%desktop-capri-surface-from-png (namestring pathname)))
    (unless (zerop (%desktop-capri-surface-status surface))
      (desktop-capri--fail
       "Capri sprite ~A could not be loaded from ~A (Cairo status ~D)."
       key pathname (%desktop-capri-surface-status surface)))
    (let ((source-width  (%desktop-capri-surface-width surface))
          (source-height (%desktop-capri-surface-height surface)))
      (unless (and (plusp source-width) (plusp source-height)
                   (zerop (mod source-width cell-width))
                   (zerop (mod source-height cell-height)))
        (desktop-capri--fail
         "Capri sprite ~A is ~D by ~D, not a whole number of ~D by ~D cells."
         key source-width source-height cell-width cell-height))
      (unless (and (= source-width (* frames cell-width))
                   (= source-height cell-height))
        (desktop-capri--fail
         "Capri sprite ~A is ~D by ~D, expected ~D by ~D for ~D frames."
         key source-width source-height (* frames cell-width)
         cell-height frames))
      (%make-desktop-capri-clip
       :key           key
       :pathname      pathname
       :surface       surface
       :frames        frames
       :cell-width    cell-width
       :cell-height   cell-height
       :fps           fps
       :source-width  source-width
       :source-height source-height))))

(-> desktop-capri--load-clips () hash-table)
(defun desktop-capri--load-clips ()
  "Load every bundled clip into a fresh table."
  (let ((clips (make-hash-table :test #'eql)))
    (dolist (spec (append +desktop-capri-clip-specs+ +desktop-reaction-clip-specs+)
                  clips)
      (destructuring-bind (key file frames cell-width cell-height fps) spec
        (setf (gethash key clips)
              (desktop-capri--load-clip
               key :file file :frames frames :cell-width cell-width
                   :cell-height cell-height :fps fps))))))

(-> desktop-capri-clips () hash-table)
(defun desktop-capri-clips ()
  "Return the immutable process-lifetime table of Capri clips."
  (or *desktop-capri-clips*
      (setf *desktop-capri-clips* (desktop-capri--load-clips))))

(-> desktop-capri-frame-index (desktop-capri-clip integer)
    (integer 0 *))
(defun desktop-capri-frame-index (clip tick)
  "Return CLIP's source frame at TICK, wrapping at the clip's own rate."
  (let* ((tick  (max 0 tick))
         (frame (floor (* tick +desktop-capri-tick-ms+
                          (desktop-capri-clip-fps clip))
                       1000)))
    (mod frame (desktop-capri-clip-frames clip))))

(-> desktop-capri-reaction-frame (keyword integer) (option (integer 0 *)))
(defun desktop-capri-reaction-frame (key ticks)
  "Return KEY's frame TICKS after it began, or NIL once the clip has ended."
  (let* ((clip  (gethash key (desktop-capri-clips)))
         (frame (floor (* (max 0 ticks) +desktop-capri-tick-ms+
                          (desktop-capri-clip-fps clip))
                       1000)))
    (and (< frame (desktop-capri-clip-frames clip))
         frame)))

(-> desktop-capri-clip-layer (keyword integer) desktop-capri-layer)
(defun desktop-capri-clip-layer (key frame-index)
  "Return the single layer showing KEY's FRAME-INDEX."
  (%make-desktop-capri-layer :clip        (gethash key (desktop-capri-clips))
                             :frame-index frame-index))

(-> desktop-capri--layer (hash-table keyword integer) desktop-capri-layer)
(defun desktop-capri--layer (clips key tick)
  "Return KEY's layer at TICK."
  (%make-desktop-capri-layer
   :clip        (gethash key clips)
   :frame-index (desktop-capri-frame-index (gethash key clips) tick)))

(-> desktop-capri--idle-layers (hash-table integer) list)
(defun desktop-capri--idle-layers (clips tick)
  "Return the idle base frame and any blink overlay at TICK."
  (let* ((base  (desktop-capri--layer clips :idle tick))
         (index (desktop-capri-layer-frame-index base)))
    (if (<= +desktop-capri-blink-first-frame+
            index
            (+ +desktop-capri-blink-first-frame+
               (1- +desktop-capri-blink-frame-count+)))
        (list base
              (%make-desktop-capri-layer
               :clip        (gethash :idle-blink clips)
               :frame-index (- index +desktop-capri-blink-first-frame+)))
        (list base))))

(-> desktop-capri-state-layers (keyword integer) list)
(defun desktop-capri-state-layers (state tick)
  "Return STATE's ordered sprite layers at TICK."
  (let ((clips (desktop-capri-clips)))
    (case state
      ((:idle :thinking :waiting)
       (desktop-capri--idle-layers clips tick))
      (:acting
       (append (desktop-capri--idle-layers clips tick)
               (list (desktop-capri--layer clips :idle-mouth tick))))
      (:disconnected
       (list (desktop-capri--layer clips :sleep tick)))
      (:error
       (list (desktop-capri--layer clips :glitch tick)))
      (otherwise
       (desktop-capri--idle-layers clips tick)))))

(-> desktop-capri-draw-layer
    (t desktop-capri-layer &key (:x double-float) (:y double-float)
     (:width double-float) (:height double-float))
    null)
(defun desktop-capri-draw-layer (context layer &key x y width height)
  "Draw LAYER centred and uniformly scaled inside the X Y WIDTH HEIGHT box."
  (let* ((clip        (desktop-capri-layer-clip layer))
         (cell-width  (coerce (desktop-capri-clip-cell-width clip)
                              'double-float))
         (cell-height (coerce (desktop-capri-clip-cell-height clip)
                              'double-float))
         (scale       (min (/ width cell-width) (/ height cell-height)))
         (draw-width  (* cell-width scale))
         (draw-height (* cell-height scale))
         (draw-x      (+ x (/ (- width draw-width) 2.0d0)))
         (draw-y      (+ y (/ (- height draw-height) 2.0d0)))
         (source-x    (- (* (desktop-capri-layer-frame-index layer)
                            cell-width))))
    (%desktop-capri-save context)
    (%desktop-capri-rectangle context draw-x draw-y draw-width draw-height)
    (%desktop-capri-clip context)
    (%desktop-capri-translate context draw-x draw-y)
    (%desktop-capri-scale context scale scale)
    (%desktop-capri-set-source-surface
     context (desktop-capri-clip-surface clip) source-x 0.0d0)
    (%desktop-capri-paint context)
    (%desktop-capri-restore context))
  nil)
