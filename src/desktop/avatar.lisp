(in-package #:autolith)

;;;; -- Desktop Activity Avatar --

(defparameter +desktop-avatar-size+ 420
  "The square request size of the avatar drawing area in pixels.")

(defparameter +desktop-avatar-animation-interval-ms+ +desktop-capri-tick-ms+
  "The delay between bounded animation frames in milliseconds.")

(defparameter +desktop-avatar-accent-steps+ 120
  "The number of integer ticks in one accent animation cycle.")

(defparameter +desktop-avatar-states+
  '(:disconnected :idle :thinking :acting :waiting :error)
  "The projection avatar states the companion understands.")

(defvar *desktop-avatar-registry* (make-hash-table :test #'eql)
  "Maps drawing-area pointers to their live avatar on the GTK main loop.")

(cffi:load-foreign-library "libcairo.so.2")

(cffi:defcfun ("cairo_set_source_rgb" %desktop-avatar-cairo-source-rgb)
    :void
  (context :pointer) (red :double) (green :double) (blue :double))

(cffi:defcfun ("cairo_set_source_rgba" %desktop-avatar-cairo-source-rgba)
    :void
  (context :pointer) (red :double) (green :double) (blue :double) (alpha :double))

(cffi:defcfun ("cairo_set_source" %desktop-avatar-cairo-set-source)
    :void
  (context :pointer) (pattern :pointer))

(cffi:defcfun ("cairo_set_line_width" %desktop-avatar-cairo-line-width)
    :void
  (context :pointer) (width :double))

(cffi:defcfun ("cairo_set_line_cap" %desktop-avatar-cairo-line-cap)
    :void
  (context :pointer) (cap :int))

(cffi:defcfun ("cairo_set_line_join" %desktop-avatar-cairo-line-join)
    :void
  (context :pointer) (join :int))

(cffi:defcfun ("cairo_new_path" %desktop-avatar-cairo-new-path)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_arc" %desktop-avatar-cairo-arc)
    :void
  (context :pointer) (x :double) (y :double) (radius :double)
  (angle-1 :double) (angle-2 :double))

(cffi:defcfun ("cairo_fill" %desktop-avatar-cairo-fill)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_stroke" %desktop-avatar-cairo-stroke)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_move_to" %desktop-avatar-cairo-move-to)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_line_to" %desktop-avatar-cairo-line-to)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_curve_to" %desktop-avatar-cairo-curve-to)
    :void
  (context :pointer)
  (x1 :double) (y1 :double) (x2 :double) (y2 :double) (x3 :double) (y3 :double))

(cffi:defcfun ("cairo_close_path" %desktop-avatar-cairo-close-path)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_save" %desktop-avatar-cairo-save)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_restore" %desktop-avatar-cairo-restore)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_translate" %desktop-avatar-cairo-translate)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_scale" %desktop-avatar-cairo-scale)
    :void
  (context :pointer) (x :double) (y :double))

(cffi:defcfun ("cairo_pattern_create_linear" %desktop-avatar-cairo-linear-pattern)
    :pointer
  (x0 :double) (y0 :double) (x1 :double) (y1 :double))

(cffi:defcfun ("cairo_pattern_create_radial" %desktop-avatar-cairo-radial-pattern)
    :pointer
  (x0 :double) (y0 :double) (radius0 :double)
  (x1 :double) (y1 :double) (radius1 :double))

(cffi:defcfun ("cairo_pattern_add_color_stop_rgba"
               %desktop-avatar-cairo-pattern-stop)
    :void
  (pattern :pointer) (offset :double)
  (red :double) (green :double) (blue :double) (alpha :double))

(cffi:defcfun ("cairo_pattern_destroy" %desktop-avatar-cairo-pattern-destroy)
    :void
  (pattern :pointer))

(defstruct (desktop-avatar (:constructor %make-desktop-avatar))
  "One procedural GTK companion and its bounded animation state."
  widget
  (state :disconnected :type keyword)
  (tick 0 :type (integer 0 *))
  (reduced-motion-p nil)
  (visible-p t)
  (timer-id nil)
  (destroyed-p nil)
  (memory nil :type list)
  (reaction nil :type list)
  (reaction-start-tick 0 :type (integer 0 *))
  (reaction-generation 0 :type (integer 0 *))
  (sequence 0 :type (integer 0 *)))

(-> desktop-avatar--animated-state-p (keyword) boolean)
(defun desktop-avatar--animated-state-p (state)
  "Return whether STATE frames change over time."
  (not (null (member state +desktop-avatar-states+))))

(-> desktop-avatar--should-animate-p (desktop-avatar) boolean)
(defun desktop-avatar--should-animate-p (avatar)
  "Return whether AVATAR should currently run its animation timer."
  (and (not (desktop-avatar-destroyed-p avatar))
       (desktop-avatar-visible-p avatar)
       (not (desktop-avatar-reduced-motion-p avatar))
       (desktop-avatar--animated-state-p (desktop-avatar-state avatar))))

(-> desktop-avatar--stop-timer (desktop-avatar) null)
(defun desktop-avatar--stop-timer (avatar)
  "Cancel AVATAR's animation timer when one is scheduled."
  (let ((timer (desktop-avatar-timer-id avatar)))
    (when (integerp timer)
      (glib:source-remove timer)
      (setf (desktop-avatar-timer-id avatar) nil)))
  nil)

(-> desktop-avatar--complete-reaction (desktop-avatar integer) null)
(defun desktop-avatar--complete-reaction (avatar generation)
  "End AVATAR's reaction when GENERATION still names it."
  (setf (desktop-avatar-reaction avatar)
        (desktop-reaction-complete (desktop-avatar-reaction avatar) generation))
  nil)

(-> desktop-avatar--finish-reaction (desktop-avatar) null)
(defun desktop-avatar--finish-reaction (avatar)
  "End AVATAR's reaction once its clip has played every frame."
  (let ((reaction (desktop-avatar-reaction avatar)))
    (when (and reaction
               (null (desktop-capri-reaction-frame
                      (getf reaction :clip)
                      (- (desktop-avatar-tick avatar)
                         (desktop-avatar-reaction-start-tick avatar)))))
      (desktop-avatar--complete-reaction avatar (getf reaction :generation))))
  nil)

(-> desktop-avatar--tick (desktop-avatar) boolean)
(defun desktop-avatar--tick (avatar)
  "Advance one bounded frame and return whether another frame is wanted."
  (cond
    ((desktop-avatar--should-animate-p avatar)
     (setf (desktop-avatar-tick avatar)
           (1+ (desktop-avatar-tick avatar)))
     (desktop-avatar--finish-reaction avatar)
     (gtk:widget-queue-draw (desktop-avatar-widget avatar))
     t)
    (t
     (setf (desktop-avatar-timer-id avatar) nil)
     nil)))

(-> desktop-avatar--start-timer (desktop-avatar) null)
(defun desktop-avatar--start-timer (avatar)
  "Schedule AVATAR's only animation timer when it needs one."
  (unless (integerp (desktop-avatar-timer-id avatar))
    (setf (desktop-avatar-timer-id avatar)
          (gtk:timeout-add +desktop-avatar-animation-interval-ms+
                           (lambda () (desktop-avatar--tick avatar)))))
  nil)

(-> desktop-avatar--refresh (desktop-avatar) null)
(defun desktop-avatar--refresh (avatar)
  "Reconcile AVATAR's timer and request one frame on the GTK main loop."
  (unless (desktop-avatar-destroyed-p avatar)
    (if (desktop-avatar--should-animate-p avatar)
        (desktop-avatar--start-timer avatar)
        (desktop-avatar--stop-timer avatar))
    (gtk:widget-queue-draw (desktop-avatar-widget avatar)))
  nil)

(-> desktop-avatar--state-color (keyword) t)
(defun desktop-avatar--state-color (state)
  "Return the accent tint STATE selects."
  (case state
    (:disconnected
     (values 0.58d0 0.57d0 0.62d0))
    (:idle
     (values 0.55d0 0.66d0 0.94d0))
    (:thinking
     (values 0.50d0 0.54d0 0.90d0))
    (:acting
     (values 0.28d0 0.72d0 0.55d0))
    (:waiting
     (values 0.68d0 0.54d0 0.92d0))
    (:error
     (values 0.86d0 0.36d0 0.33d0))
    (otherwise
     (values 0.55d0 0.66d0 0.94d0))))

(-> desktop-avatar--fill-circle
    (t &key (:center-x double-float) (:center-y double-float)
     (:radius double-float))
    null)
(defun desktop-avatar--fill-circle (context &key center-x center-y radius)
  "Fill one complete circle using the current Cairo source."
  (%desktop-avatar-cairo-arc context center-x center-y radius 0.0d0
                              (* 2.0d0 pi))
  (%desktop-avatar-cairo-fill context)
  nil)

(-> desktop-avatar--ellipse-path
    (t &key (:center-x double-float) (:center-y double-float)
     (:radius-x double-float) (:radius-y double-float))
    null)
(defun desktop-avatar--ellipse-path
    (context &key center-x center-y radius-x radius-y)
  "Begin a smooth ellipse path around CENTER-X and CENTER-Y."
  (let ((handle 0.5522847498d0))
    (%desktop-avatar-cairo-new-path context)
    (%desktop-avatar-cairo-move-to context (+ center-x radius-x) center-y)
    (%desktop-avatar-cairo-curve-to
     context
     (+ center-x radius-x) (+ center-y (* radius-y handle))
     (+ center-x (* radius-x handle)) (+ center-y radius-y)
     center-x (+ center-y radius-y))
    (%desktop-avatar-cairo-curve-to
     context
     (- center-x (* radius-x handle)) (+ center-y radius-y)
     (- center-x radius-x) (+ center-y (* radius-y handle))
     (- center-x radius-x) center-y)
    (%desktop-avatar-cairo-curve-to
     context
     (- center-x radius-x) (- center-y (* radius-y handle))
     (- center-x (* radius-x handle)) (- center-y radius-y)
     center-x (- center-y radius-y))
    (%desktop-avatar-cairo-curve-to
     context
     (+ center-x (* radius-x handle)) (- center-y radius-y)
     (+ center-x radius-x) (- center-y (* radius-y handle))
     (+ center-x radius-x) center-y)
    (%desktop-avatar-cairo-close-path context))
  nil)

(-> desktop-avatar--fill-ellipse
    (t &key (:center-x double-float) (:center-y double-float)
     (:radius-x double-float) (:radius-y double-float))
    null)
(defun desktop-avatar--fill-ellipse (context &key center-x center-y radius-x radius-y)
  "Fill a smooth ellipse using the current Cairo source."
  (desktop-avatar--ellipse-path context :center-x center-x :center-y center-y
                                        :radius-x radius-x :radius-y radius-y)
  (%desktop-avatar-cairo-fill context)
  nil)

(-> desktop-avatar--spark-path
    (t &key (:center-x double-float) (:center-y double-float) (:size double-float))
    null)
(defun desktop-avatar--spark-path (context &key center-x center-y size)
  "Begin a soft four-point spark around CENTER-X and CENTER-Y."
  (%desktop-avatar-cairo-new-path context)
  (let ((inner (* size 0.28d0)))
    (loop for index below 8
          for angle = (- (* 0.5d0 pi) (* index 0.25d0 pi))
          for radius = (if (evenp index) size inner)
          for x = (+ center-x (* radius (cos angle)))
          for y = (+ center-y (* radius (sin angle)))
          do (if (zerop index)
                 (%desktop-avatar-cairo-move-to context x y)
                 (%desktop-avatar-cairo-line-to context x y)))
    (%desktop-avatar-cairo-close-path context))
  nil)

(-> desktop-avatar--draw-aura
    (t &key (:center-x double-float) (:center-y double-float)
     (:body-width double-float) (:body-height double-float)
     (:state keyword))
    null)
(defun desktop-avatar--draw-aura
    (context &key center-x center-y body-width body-height state)
  "Draw the soft state halo behind the companion."
  (unless (eq state :disconnected)
    (multiple-value-bind (red green blue)
        (desktop-avatar--state-color state)
      (let* ((radius  (* body-height 1.48d0))
             (pattern (%desktop-avatar-cairo-radial-pattern
                       center-x center-y (* body-width 0.30d0)
                       center-x center-y radius)))
        (%desktop-avatar-cairo-pattern-stop
         pattern 0.0d0 red green blue 0.16d0)
        (%desktop-avatar-cairo-pattern-stop
         pattern 0.62d0 red green blue 0.09d0)
        (%desktop-avatar-cairo-pattern-stop
         pattern 1.0d0 red green blue 0.0d0)
        (%desktop-avatar-cairo-set-source context pattern)
        (desktop-avatar--fill-circle
         context :center-x center-x :center-y center-y :radius radius)
        (%desktop-avatar-cairo-pattern-destroy pattern))))
  nil)

(-> desktop-avatar--draw-levitation-shadow
    (t &key (:center-x double-float) (:center-y double-float)
     (:body-width double-float) (:body-height double-float)
     (:shadow-scale double-float))
    null)
(defun desktop-avatar--draw-levitation-shadow
    (context &key center-x center-y body-width body-height shadow-scale)
  "Draw the grounding shadow that shrinks as the companion rises."
  (let* ((radius-x (* body-width 1.12d0 shadow-scale))
         (radius-y (* body-height 0.075d0 shadow-scale))
         (pattern  (%desktop-avatar-cairo-radial-pattern
                     center-x center-y 0.0d0
                     center-x center-y (max radius-x radius-y))))
    (%desktop-avatar-cairo-pattern-stop
     pattern 0.0d0 0.015d0 0.012d0 0.035d0 (* 0.50d0 shadow-scale))
    (%desktop-avatar-cairo-pattern-stop
     pattern 0.55d0 0.020d0 0.018d0 0.045d0 (* 0.30d0 shadow-scale))
    (%desktop-avatar-cairo-pattern-stop
     pattern 1.0d0 0.030d0 0.025d0 0.060d0 0.0d0)
    (%desktop-avatar-cairo-set-source context pattern)
    (desktop-avatar--fill-ellipse
     context :center-x center-x :center-y center-y
     :radius-x radius-x :radius-y radius-y)
    (%desktop-avatar-cairo-pattern-destroy pattern))
  nil)

(-> desktop-avatar--draw-orbit
    (t &key (:center-x double-float) (:body-center-y double-float)
     (:body-width double-float) (:body-height double-float)
     (:angle double-float) (:red double-float) (:green double-float)
     (:blue double-float))
    null)
(defun desktop-avatar--draw-orbit
    (context &key center-x body-center-y body-width body-height angle red green blue)
  "Draw three slow thinking lights around the companion."
  (dotimes (index 3)
    (let* ((marker-angle (+ angle (* index (/ (* 2.0d0 pi) 3.0d0))))
           (marker-x     (+ center-x (* body-width 1.48d0 (cos marker-angle))))
           (marker-y     (+ body-center-y
                            (* body-height 0.58d0 (sin marker-angle))))
           (marker-size  (* body-width (if (zerop index) 0.075d0 0.058d0))))
      (%desktop-avatar-cairo-source-rgba context red green blue 0.20d0)
      (desktop-avatar--fill-circle
       context :center-x marker-x :center-y marker-y
       :radius (* marker-size 2.2d0))
      (%desktop-avatar-cairo-source-rgba context red green blue 0.92d0)
      (desktop-avatar--fill-circle
       context :center-x marker-x :center-y marker-y :radius marker-size)))
  nil)

(-> desktop-avatar--draw-sparks
    (t &key (:center-x double-float) (:body-center-y double-float)
     (:body-width double-float) (:body-height double-float)
     (:angle double-float) (:red double-float) (:green double-float)
     (:blue double-float))
    null)
(defun desktop-avatar--draw-sparks
    (context &key center-x body-center-y body-width body-height angle red green blue)
  "Draw mint activity sparks beside an acting companion."
  (dolist (direction '(-1.0d0 1.0d0))
    (let* ((phase-shift (if (minusp direction) 0.0d0 pi))
           (spark-x     (+ center-x (* direction body-width 1.46d0)))
           (spark-y     (+ body-center-y
                           (* body-height 0.34d0
                              (sin (+ angle phase-shift)))))
           (spark-size  (* body-width (if (minusp direction) 0.095d0 0.070d0))))
      (%desktop-avatar-cairo-source-rgba context red green blue 0.18d0)
      (desktop-avatar--fill-circle
       context :center-x spark-x :center-y spark-y
       :radius (* spark-size 2.1d0))
      (%desktop-avatar-cairo-source-rgba context red green blue 0.95d0)
      (desktop-avatar--spark-path
       context :center-x spark-x :center-y spark-y :size spark-size)
      (%desktop-avatar-cairo-fill context)))
  nil)

(-> desktop-avatar--draw-waiting-ring
    (t &key (:center-x double-float) (:body-center-y double-float)
     (:body-width double-float) (:body-height double-float)
     (:angle double-float) (:red double-float) (:green double-float)
     (:blue double-float))
    null)
(defun desktop-avatar--draw-waiting-ring
    (context &key center-x body-center-y body-width body-height angle red green blue)
  "Draw the pulsing attention ring for a waiting companion."
  (let ((pulse (sin angle)))
    (%desktop-avatar-cairo-line-width context (* body-width 0.030d0))
    (%desktop-avatar-cairo-source-rgba
     context red green blue (+ 0.62d0 (* 0.20d0 pulse)))
    (%desktop-avatar-cairo-new-path context)
    (%desktop-avatar-cairo-arc
     context center-x body-center-y
     (* body-height 1.30d0) 0.0d0 (* 2.0d0 pi))
    (%desktop-avatar-cairo-stroke context)
    (%desktop-avatar-cairo-line-width context (* body-width 0.012d0))
    (%desktop-avatar-cairo-source-rgba context red green blue 0.36d0)
    (%desktop-avatar-cairo-new-path context)
    (%desktop-avatar-cairo-arc
     context center-x body-center-y
     (* body-height 1.46d0) 0.0d0 (* 2.0d0 pi))
    (%desktop-avatar-cairo-stroke context))
  nil)

(-> desktop-avatar--draw-crest
    (t &key (:center-x double-float) (:center-y double-float)
     (:size double-float) (:state keyword) (:angle double-float))
    null)
(defun desktop-avatar--draw-crest
    (context &key center-x center-y size state angle)
  "Draw the small floating spark above the companion's head."
  (unless (eq state :disconnected)
    (multiple-value-bind (red green blue)
        (desktop-avatar--state-color state)
      (let ((drift (* size 0.18d0 (sin (+ angle 0.6d0)))))
        (%desktop-avatar-cairo-source-rgba context red green blue 0.16d0)
        (desktop-avatar--fill-circle
         context :center-x center-x :center-y center-y
         :radius (* size 1.9d0))
        (%desktop-avatar-cairo-source-rgba context red green blue 0.88d0)
        (desktop-avatar--spark-path
         context :center-x (+ center-x drift) :center-y center-y
                 :size (* size 0.85d0))
        (%desktop-avatar-cairo-fill context))))
  nil)

(-> desktop-avatar--draw-state
    (keyword &key (:tick integer) (:context t) (:width integer)
     (:height integer) (:clip (option keyword)) (:clip-frame (option integer)))
    null)
(defun desktop-avatar--draw-state
    (state &key tick context width height clip clip-frame)
  "Draw one companion frame for STATE and TICK.

The drawing depends only on the projected avatar state, its bounded tick and
any one-shot CLIP frame, which replaces the state's own sprite layers."
  (let* ((width       (coerce width 'double-float))
         (height      (coerce height 'double-float))
         (unit        (min width height))
         (center-x    (/ width 2.0d0))
         (tick        (max 0 tick))
         (angle       (* 2.0d0 pi
                         (/ (mod tick +desktop-avatar-accent-steps+)
                            (coerce +desktop-avatar-accent-steps+
                                    'double-float))))
         (body-width  (* unit 0.235d0))
         (body-height (* unit 0.265d0))
         (body-center (* height 0.50d0))
         (shadow-y    (* height 0.94d0)))
    (multiple-value-bind (red green blue)
        (desktop-avatar--state-color state)
      (%desktop-avatar-cairo-line-cap context 1)
      (%desktop-avatar-cairo-line-join context 1)
      (desktop-avatar--draw-aura
       context :center-x center-x :center-y body-center
               :body-width body-width :body-height body-height
               :state state)
      (desktop-avatar--draw-levitation-shadow
       context :center-x center-x :center-y shadow-y
               :body-width body-width :body-height body-height
               :shadow-scale 1.0d0)
      (dolist (layer (if (and clip clip-frame)
                         (list (desktop-capri-clip-layer clip clip-frame))
                         (desktop-capri-state-layers state tick)))
        (desktop-capri-draw-layer context layer
                                  :x 0.0d0 :y 0.0d0
                                  :width width :height height))
      (desktop-avatar--draw-crest
       context
       :center-x center-x
       :center-y (+ body-center (- (* body-height 1.34d0)))
       :size     (* unit 0.022d0)
       :state    state
       :angle    angle)
      (when (eq state :thinking)
        (desktop-avatar--draw-orbit
         context :center-x center-x :body-center-y body-center
                 :body-width body-width :body-height body-height
                 :angle angle :red red :green green :blue blue))
      (when (eq state :acting)
        (desktop-avatar--draw-sparks
         context :center-x center-x :body-center-y body-center
                 :body-width body-width :body-height body-height
                 :angle angle :red red :green green :blue blue))
      (when (eq state :waiting)
        (desktop-avatar--draw-waiting-ring
         context :center-x center-x :body-center-y body-center
                 :body-width body-width :body-height body-height
                 :angle angle :red red :green green :blue blue)))
    nil))

(-> desktop-avatar--draw
    (desktop-avatar &key (:context t) (:width integer) (:height integer))
    null)
(defun desktop-avatar--draw (avatar &key context width height)
  "Draw AVATAR's current frame unless it has been destroyed."
  (unless (desktop-avatar-destroyed-p avatar)
    (let* ((reduced-p  (desktop-avatar-reduced-motion-p avatar))
           (selection  (desktop-reaction-select
                        (desktop-avatar-state avatar)
                        (desktop-avatar-reaction avatar)
                        (desktop-avatar-sequence avatar)
                        reduced-p))
           (clip       (getf selection :clip)))
      (desktop-avatar--draw-state
       (desktop-avatar-state avatar)
       :tick (desktop-avatar-tick avatar)
       :context context :width width :height height
       :clip clip
       :clip-frame (and clip
                        (if reduced-p
                            (getf selection :frame)
                            (desktop-capri-reaction-frame
                             clip
                             (- (desktop-avatar-tick avatar)
                                (desktop-avatar-reaction-start-tick avatar))))))))
  nil)

(cffi:defcallback desktop-avatar--draw-callback :void
    ((area :pointer) (context :pointer) (width :int) (height :int) (data :pointer))
  (declare (ignore data))
  (let ((avatar (gethash (cffi:pointer-address area) *desktop-avatar-registry*)))
    (when (and avatar (not (desktop-avatar-destroyed-p avatar)))
      (desktop-avatar--draw avatar :context context
                                  :width width :height height))))

(-> desktop-avatar-create (&key (:reduced-motion-p boolean)) desktop-avatar)
(defun desktop-avatar-create (&key reduced-motion-p)
  "Create the activity avatar widget on the GTK main loop."
  (let ((area   (gtk:make-drawing-area))
        (avatar (%make-desktop-avatar
                 :reduced-motion-p (not (null reduced-motion-p)))))
    (setf (desktop-avatar-widget avatar) area
          (desktop-avatar-visible-p avatar) (gtk:widget-visible-p area)
          (gtk:widget-size-request area)
          (list +desktop-avatar-size+ +desktop-avatar-size+)
          (gtk:drawing-area-content-width area) +desktop-avatar-size+
          (gtk:drawing-area-content-height area) +desktop-avatar-size+
          (gtk:drawing-area-draw-func area)
          (list (cffi:callback desktop-avatar--draw-callback)
                (cffi:null-pointer)
                (cffi:null-pointer)))
    (setf (gethash (cffi:pointer-address (gobject:object-pointer area))
                   *desktop-avatar-registry*)
          avatar)
    (gtk:connect area "map"
                 (lambda (widget)
                   (declare (ignore widget))
                   (unless (desktop-avatar-destroyed-p avatar)
                     (setf (desktop-avatar-visible-p avatar) t)
                     (desktop-avatar--refresh avatar))))
    (gtk:connect area "unmap"
                 (lambda (widget)
                   (declare (ignore widget))
                   (unless (desktop-avatar-destroyed-p avatar)
                     (setf (desktop-avatar-visible-p avatar) nil)
                     (desktop-avatar--stop-timer avatar))))
    (desktop-avatar--refresh avatar)
    avatar))

(-> desktop-avatar-set-state (desktop-avatar t) null)
(defun desktop-avatar-set-state (avatar state)
  "Select STATE for AVATAR and return NIL, ignoring unknown states.

Call this on the GTK main loop."
  (when (and (desktop-avatar-p avatar)
             (not (desktop-avatar-destroyed-p avatar))
             (member state +desktop-avatar-states+))
    (unless (eq state (desktop-avatar-state avatar))
      (setf (desktop-avatar-state avatar) state)
      (unless (eq state :idle)
        (setf (desktop-avatar-reaction avatar) nil))
      (desktop-avatar--refresh avatar)))
  nil)

(-> desktop-avatar-play (desktop-avatar keyword) null)
(defun desktop-avatar-play (avatar clip)
  "Play the one-shot CLIP once when AVATAR's base state is idle.

Call this on the GTK main loop."
  (when (and (desktop-avatar-p avatar)
             (not (desktop-avatar-destroyed-p avatar))
             (eq (desktop-avatar-state avatar) :idle))
    (setf (desktop-avatar-reaction avatar)
          (desktop-reaction-start
           clip
           (incf (desktop-avatar-reaction-generation avatar))
           (desktop-avatar-sequence avatar))
          (desktop-avatar-reaction-start-tick avatar)
          (desktop-avatar-tick avatar))
    (desktop-avatar--refresh avatar))
  nil)

(-> desktop-avatar-observe (desktop-avatar list) null)
(defun desktop-avatar-observe (avatar state)
  "Show projection STATE's base avatar and play any reaction it just earned.

Call this on the GTK main loop with each rendered projection state."
  (when (and (desktop-avatar-p avatar)
             (not (desktop-avatar-destroyed-p avatar)))
    (multiple-value-bind (memory clip)
        (desktop-reaction-observe (desktop-avatar-memory avatar) state)
      (setf (desktop-avatar-memory avatar)   memory
            (desktop-avatar-sequence avatar) (or (getf state :sequence) 0))
      (desktop-avatar-set-state avatar (getf state :avatar))
      (when clip
        (desktop-avatar-play avatar clip))))
  nil)

(-> desktop-avatar-set-reduced-motion (desktop-avatar t) null)
(defun desktop-avatar-set-reduced-motion (avatar enabled-p)
  "Enable or disable static reduced-motion frames for AVATAR.

Call this on the GTK main loop."
  (when (and (desktop-avatar-p avatar)
             (not (desktop-avatar-destroyed-p avatar)))
    (let ((enabled-p (not (null enabled-p))))
      (unless (eq enabled-p (desktop-avatar-reduced-motion-p avatar))
        (setf (desktop-avatar-reduced-motion-p avatar) enabled-p)
        (when enabled-p
          (setf (desktop-avatar-tick avatar) 0
                (desktop-avatar-reaction-start-tick avatar) 0))
        (desktop-avatar--refresh avatar))))
  nil)

(-> desktop-avatar-destroy (desktop-avatar) null)
(defun desktop-avatar-destroy (avatar)
  "Stop AVATAR's timer and make every later callback harmless.

Call this on the GTK main loop."
  (when (desktop-avatar-p avatar)
    (unless (desktop-avatar-destroyed-p avatar)
      (setf (desktop-avatar-destroyed-p avatar) t
            (desktop-avatar-visible-p avatar) nil)
      (desktop-avatar--stop-timer avatar)
      (let ((widget (desktop-avatar-widget avatar)))
        (when widget
          (remhash (cffi:pointer-address (gobject:object-pointer widget))
                   *desktop-avatar-registry*)))))
  nil)
