(in-package #:autolith)

;;;; -- Desktop Activity Avatar Tests --

(defvar *desktop-avatar-tests-checks* nil
  "Assertions recorded by a GTK-thread test body and checked after the loop.")

(-> desktop-avatar-tests--check (t string) null)
(defun desktop-avatar-tests--check (value description)
  "Record VALUE and DESCRIPTION for a check outside the GTK callback."
  (push (cons description value) *desktop-avatar-tests-checks*)
  nil)

(-> desktop-avatar-tests--with-avatar (function &key (:reduced-motion-p boolean)) null)
(defun desktop-avatar-tests--with-avatar (function &key reduced-motion-p)
  "Run FUNCTION with an avatar created on the GTK main loop."
  (let ((failure nil))
    (setf *desktop-avatar-tests-checks* nil)
    (let ((*desktop-application-smoke-test-observer*
            (lambda (window)
              (handler-case
                  (funcall function
                           (desktop-avatar-create
                            :reduced-motion-p reduced-motion-p))
                (error (condition)
                  (setf failure condition)))
              (gtk:window-close window))))
      (desktop-application-run :smoke-test-p t))
    (when failure (error failure))
    (dolist (entry (nreverse *desktop-avatar-tests-checks*))
      (test-assert (rest entry) (first entry)))
    nil))

(cffi:defcfun ("cairo_image_surface_create" %desktop-avatar-tests-surface-create)
    :pointer
  (format :int) (width :int) (height :int))

(cffi:defcfun ("cairo_surface_destroy" %desktop-avatar-tests-surface-destroy)
    :void
  (surface :pointer))

(cffi:defcfun ("cairo_surface_status" %desktop-avatar-tests-surface-status)
    :int
  (surface :pointer))

(cffi:defcfun ("cairo_create" %desktop-avatar-tests-context-create)
    :pointer
  (surface :pointer))

(cffi:defcfun ("cairo_destroy" %desktop-avatar-tests-context-destroy)
    :void
  (context :pointer))

(cffi:defcfun ("cairo_status" %desktop-avatar-tests-context-status)
    :int
  (context :pointer))

(cffi:defcfun ("cairo_surface_flush" %desktop-avatar-tests-surface-flush)
    :void
  (surface :pointer))

(cffi:defcfun ("cairo_image_surface_get_data" %desktop-avatar-tests-surface-data)
    :pointer
  (surface :pointer))

(cffi:defcfun ("cairo_image_surface_get_stride" %desktop-avatar-tests-surface-stride)
    :int
  (surface :pointer))

(-> desktop-avatar-tests--surface-inked-p (t) boolean)
(defun desktop-avatar-tests--surface-inked-p (surface)
  "Return whether the center pixel of SURFACE contains drawn color."
  (let* ((data           (%desktop-avatar-tests-surface-data surface))
         (stride         (%desktop-avatar-tests-surface-stride surface))
         (center         (floor +desktop-avatar-size+ 2))
         (pixels-per-row (/ stride 4))
         (index          (+ (* center pixels-per-row) center)))
    (not (zerop (cffi:mem-aref data :uint32 index)))))

(-> desktop-avatar-tests--surface-bytes (t) (simple-array (unsigned-byte 8) *))
(defun desktop-avatar-tests--surface-bytes (surface)
  "Copy every pixel byte of SURFACE into a fresh Lisp vector."
  (%desktop-avatar-tests-surface-flush surface)
  (let* ((data   (%desktop-avatar-tests-surface-data surface))
         (stride (%desktop-avatar-tests-surface-stride surface))
         (length (* stride +desktop-avatar-size+))
         (bytes  (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (index length bytes)
      (setf (aref bytes index) (cffi:mem-aref data :uint8 index)))))

(-> desktop-avatar-tests--render-bytes
    (keyword integer) (simple-array (unsigned-byte 8) *))
(defun desktop-avatar-tests--render-bytes (state tick)
  "Render STATE at TICK through the pure renderer and return its pixel bytes."
  (let ((surface (%desktop-avatar-tests-surface-create
                  0 +desktop-avatar-size+ +desktop-avatar-size+)))
    (unwind-protect
         (let ((context (%desktop-avatar-tests-context-create surface)))
           (unwind-protect
                (progn
                  (desktop-avatar--draw-state state :tick tick :context context
                                              :width  +desktop-avatar-size+
                                              :height +desktop-avatar-size+)
                  (desktop-avatar-tests--surface-bytes surface))
             (%desktop-avatar-tests-context-destroy context)))
      (%desktop-avatar-tests-surface-destroy surface))))

(-> desktop-avatar-tests--surface-border-inked-p (t) boolean)
(defun desktop-avatar-tests--surface-border-inked-p (surface)
  "Return whether any outermost pixel of SURFACE contains drawn color."
  (%desktop-avatar-tests-surface-flush surface)
  (let* ((data           (%desktop-avatar-tests-surface-data surface))
         (stride         (%desktop-avatar-tests-surface-stride surface))
         (width          +desktop-avatar-size+)
         (height         +desktop-avatar-size+)
         (pixels-per-row (/ stride 4)))
    (or (loop for column below width
              thereis (or (not (zerop (cffi:mem-aref data :uint32 column)))
                          (not (zerop (cffi:mem-aref
                                       data :uint32
                                       (+ (* (1- height) pixels-per-row) column))))))
        (loop for row from 1 below (1- height)
              thereis (or (not (zerop (cffi:mem-aref
                                       data :uint32 (* row pixels-per-row))))
                          (not (zerop (cffi:mem-aref
                                       data :uint32
                                       (+ (* row pixels-per-row) (1- width))))))))))

(-> desktop-avatar-tests--bytes-differ-p
    ((simple-array (unsigned-byte 8) *)
     (simple-array (unsigned-byte 8) *)
     integer)
    boolean)
(defun desktop-avatar-tests--bytes-differ-p (left right minimum)
  "Return whether LEFT and RIGHT differ in at least MINIMUM bytes."
  (and (= (length left) (length right))
       (>= (loop for index below (length left)
                 count (not (= (aref left index) (aref right index))))
           minimum)))

(-> test-desktop-avatar-animation-frames () null)
(defun test-desktop-avatar-animation-frames ()
  "Idle ticks animate, reduced motion holds one frame, and the size/cadence match."
  (let ((first-frame  (desktop-avatar-tests--render-bytes :idle 0))
        (second-frame (desktop-avatar-tests--render-bytes :idle 2)))
    (test-assert
     (desktop-avatar-tests--bytes-differ-p first-frame second-frame 256)
     "idle ticks 0 and 2 paint visibly different sprite frames"))
  (let ((static-frame (desktop-avatar-tests--render-bytes :idle 0))
        (same-frame   (desktop-avatar-tests--render-bytes :idle 0)))
    (test-assert
     (not (desktop-avatar-tests--bytes-differ-p static-frame same-frame 1))
     "a static tick redraws exactly the same pixels"))
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (desktop-avatar-tests--check
           (equal (list +desktop-avatar-size+ +desktop-avatar-size+)
                  (multiple-value-list
                   (gtk:widget-size-request (desktop-avatar-widget avatar))))
           "the avatar requests its 420 by 420 drawing area")
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p nil)
  (test-assert (eql +desktop-avatar-size+ 420)
               "the avatar drawing area is 420 pixels square")
  (test-assert (eql +desktop-avatar-animation-interval-ms+ 33)
               "the avatar advances every 33 milliseconds")
  nil)

(-> test-desktop-capri-sprite-clips () null)
(defun test-desktop-capri-sprite-clips ()
  "The five bundled Capri strips have their exact layouts and rates."
  (let ((clips (desktop-capri-clips)))
    (dolist (spec '((:idle "idle.png" 60 116 384 24 6960)
                    (:idle-blink "idle_blink.png" 8 116 384 24 928)
                    (:idle-mouth "idle_mouth.png" 5 116 384 12 580)
                    (:sleep "sleep.png" 16 240 384 6 3840)
                    (:glitch "glitch.png" 10 240 384 15 2400)))
      (destructuring-bind
          (key file frames cell-width cell-height fps source-width) spec
        (let ((clip     (gethash key clips))
              (expected (asdf:system-relative-pathname
                         :autolith/desktop
                         (format nil "assets/capri/sprites/~A" file))))
          (test-assert clip
                       (format nil "~A sprite clip is present" key))
          (when clip
            (test-assert (eql frames (desktop-capri-clip-frames clip))
                         (format nil "~A has ~D frames" key frames))
            (test-assert (eql cell-width (desktop-capri-clip-cell-width clip))
                         (format nil "~A uses ~D pixel wide cells" key cell-width))
            (test-assert (eql cell-height (desktop-capri-clip-cell-height clip))
                         (format nil "~A uses ~D pixel tall cells" key cell-height))
            (test-assert (eql fps (desktop-capri-clip-fps clip))
                         (format nil "~A plays at ~D frames per second" key fps))
            (test-assert (eql source-width
                              (desktop-capri-clip-source-width clip))
                         (format nil "~A loads its ~D pixel source strip"
                                 key source-width))
            (test-assert (equal (truename expected)
                                (truename (desktop-capri-clip-pathname clip)))
                         (format nil "~A resolves through its ASDF-relative path"
                                 key))))))
    (test-assert (eql 5 (hash-table-count clips))
                 "the clip table holds exactly the five bundled strips"))
  nil)

(-> test-desktop-capri-frame-timing () null)
(defun test-desktop-capri-frame-timing ()
  "Elapsed 33 millisecond ticks select source frames and state overlays."
  (let ((clips (desktop-capri-clips)))
    (flet ((frame (key tick)
             "Return KEY's source frame at TICK."
             (desktop-capri-frame-index (gethash key clips) tick))
           (layer-keys (state tick)
             "Return STATE's ordered clip keys at TICK."
             (mapcar (lambda (layer)
                       (desktop-capri-clip-key (desktop-capri-layer-clip layer)))
                     (desktop-capri-state-layers state tick)))
           (layer-frames (state tick)
             "Return STATE's ordered source frames at TICK."
             (mapcar #'desktop-capri-layer-frame-index
                     (desktop-capri-state-layers state tick))))
      (test-assert (eql 0 (frame :idle 0))
                   "idle tick 0 selects source frame 0")
      (test-assert (eql 0 (frame :idle 1))
                   "idle tick 1 still selects source frame 0")
      (test-assert (eql 1 (frame :idle 2))
                   "idle tick 2 selects source frame 1")
      (test-assert (eql 59 (frame :idle 75))
                   "idle tick 75 selects source frame 59")
      (test-assert (eql 0 (frame :idle 76))
                   "idle tick 76 wraps to source frame 0")
      (test-assert (eql 1 (frame :idle-mouth 3))
                   "the mouth strip advances at 12 frames per second")
      (test-assert (equal '(:idle) (layer-keys :idle 31))
                   "idle base frame 24 adds no blink layer")
      (test-assert (equal '(:idle :idle-blink) (layer-keys :idle 32))
                   "idle base frame 25 adds the blink layer")
      (test-assert (equal '(25 0) (layer-frames :idle 32))
                   "blink overlay frame 0 follows idle base frame 25")
      (test-assert (equal '(32 7) (layer-frames :idle 41))
                   "blink overlay frame 7 follows idle base frame 32")
      (test-assert (equal '(:idle) (layer-keys :idle 42))
                   "idle base frame 33 drops the blink layer")
      (test-assert (equal '(:idle :idle-blink)
                          (layer-keys :thinking 32))
                   "thinking shares the idle and blink layers")
      (test-assert (equal '(:idle :idle-blink)
                          (layer-keys :waiting 32))
                   "waiting shares the idle and blink layers")
      (test-assert (equal '(:idle :idle-blink :idle-mouth)
                          (layer-keys :acting 32))
                   "acting adds the mouth overlay to idle and blink")
      (test-assert (equal '(25 0 2) (layer-frames :acting 32))
                   "acting selects each overlay's own source frame")
      (test-assert (equal '(:sleep) (layer-keys :disconnected 0))
                   "disconnected selects the sleep strip")
      (test-assert (equal '(:glitch) (layer-keys :error 0))
                   "error selects the glitch strip")))
  nil)

(-> test-desktop-capri-attribution () null)
(defun test-desktop-capri-attribution ()
  "The README and bundled Capri licence carry the required notices."
  (let ((readme   (uiop:read-file-string
                   (asdf:system-relative-pathname :autolith/desktop "README.org")))
        (license  (uiop:read-file-string
                   (asdf:system-relative-pathname :autolith/desktop
                                                  "assets/capri/LICENSE.md")))
        (notice-1 "Required Notice: Copyright 2026 Lachy (https://github.com/lachydotmcg)")
        (notice-2 "Required Notice: Anyone who uses Capri's code, art, animations or any of its other assets must credit the Capri project (https://github.com/lachydotmcg/capri-desktop). Capri's art and animations are by her artist, who prefers to stay private. Parts made by others keep their own licences, listed in its README."))
    (dolist (text (list readme license))
      (test-assert (search notice-1 text)
                   "the Lachy copyright notice appears verbatim")
      (test-assert (search notice-2 text)
                   "the Capri project credit notice appears verbatim"))
    (test-assert (search "PolyForm Noncommercial 1.0.0" readme)
                 "the README names the PolyForm Noncommercial licence")
    (test-assert (search "https://polyformproject.org/licenses/noncommercial/1.0.0/"
                         readme)
                 "the README links the PolyForm Noncommercial licence")
    (test-assert (search "https://github.com/lachydotmcg/capri-desktop" readme)
                 "the README links the Capri project")
    (test-assert (search "assets/capri/LICENSE.md" readme)
                 "the README points to the bundled Capri licence")
    (test-assert (search "assets/capri/THIRD-PARTY-NOTICES.md" readme)
                 "the README points to the bundled third-party notices")
    (test-assert (search "ISC" readme)
                 "the README keeps Autolith's ISC licence visible")
    (test-assert (search "separately licensed" readme)
                 "the README separates the Capri assets from ISC code"))
  nil)

(-> test-desktop-avatar-visual-states () null)
(defun test-desktop-avatar-visual-states ()
  "All six states render cleanly at 420 and the four animated states differ."
  (let ((frames     (make-hash-table :test #'eq))
        (clean-p    t)
        (clipping-p nil))
    (dolist (state +desktop-avatar-states+)
      (let ((surface (%desktop-avatar-tests-surface-create
                      0 +desktop-avatar-size+ +desktop-avatar-size+)))
        (unwind-protect
             (let ((context (%desktop-avatar-tests-context-create surface)))
               (unwind-protect
                    (progn
                      (desktop-avatar--draw-state
                       state :tick 0 :context context
                       :width  +desktop-avatar-size+
                       :height +desktop-avatar-size+)
                      (unless (and (zerop (%desktop-avatar-tests-context-status
                                           context))
                                   (zerop (%desktop-avatar-tests-surface-status
                                           surface)))
                        (setf clean-p nil))
                      (when (desktop-avatar-tests--surface-border-inked-p surface)
                        (setf clipping-p t))
                      (setf (gethash state frames)
                            (desktop-avatar-tests--surface-bytes surface)))
                 (%desktop-avatar-tests-context-destroy context)))
          (%desktop-avatar-tests-surface-destroy surface))))
    (test-assert clean-p
                 "every avatar state renders at 420 by 420 without a Cairo error")
    (test-assert (not clipping-p)
                 "every avatar state stays fully inside its 420 pixel stage")
    (let ((states '(:idle :thinking :acting :waiting)))
      (loop for tail on states
            for left = (first tail)
            do (dolist (right (rest tail))
                 (test-assert
                  (desktop-avatar-tests--bytes-differ-p
                   (gethash left frames) (gethash right frames) 256)
                  (format nil "~A and ~A paint distinct frames" left right))))))
  nil)

(-> test-desktop-avatar-state-transitions () null)
(defun test-desktop-avatar-state-transitions ()
  "Every projection state selects its matching avatar state and invalid ones do not."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (progn
            (dolist (state '(:disconnected :idle :thinking :acting :waiting :error))
              (desktop-avatar-set-state avatar state)
              (desktop-avatar-tests--check
               (eq (desktop-avatar-state avatar) state)
               (format nil "~A selects its matching avatar state" state)))
            (dolist (invalid (list :hovering nil "idle"))
              (desktop-avatar-set-state avatar invalid)
              (desktop-avatar-tests--check
               (eq (desktop-avatar-state avatar) :error)
               (format nil "invalid state ~S leaves the previous state" invalid))))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p t)
  nil)

(-> test-desktop-avatar-reduced-motion () null)
(defun test-desktop-avatar-reduced-motion ()
  "Reduced motion cancels animation and redraws one static frame."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (progn
            (desktop-avatar-set-state avatar :idle)
            (desktop-avatar-tests--check
             (desktop-avatar-visible-p avatar)
             "a created avatar is visible")
            (desktop-avatar-tests--check
             (integerp (desktop-avatar-timer-id avatar))
             "an animated visible state starts one animation timer")
            (desktop-avatar-set-reduced-motion avatar t)
            (desktop-avatar-tests--check
             (null (desktop-avatar-timer-id avatar))
             "reduced motion cancels the animation timer")
            (desktop-avatar-tests--check
             (eql (desktop-avatar-tick avatar) 0)
             "reduced motion resets the frame tick")
            (desktop-avatar-tests--check
             (null (desktop-avatar--tick avatar))
             "a reduced-motion tick draws no new frame")
            (desktop-avatar-tests--check
             (eql (desktop-avatar-tick avatar) 0)
             "a reduced-motion tick leaves the static frame unchanged")
            (desktop-avatar-set-reduced-motion avatar nil)
            (let ((first-timer (desktop-avatar-timer-id avatar)))
              (desktop-avatar-tests--check
               (integerp first-timer)
               "disabling reduced motion while visible resumes one timer")
              (desktop-avatar--refresh avatar)
              (desktop-avatar-tests--check
               (eql (desktop-avatar-timer-id avatar) first-timer)
               "refreshing keeps exactly one animation timer")))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p nil)
  nil)

(-> test-desktop-avatar-draw-callback () null)
(defun test-desktop-avatar-draw-callback ()
  "The registered draw callback resolves the widget avatar and paints it."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (let* ((area    (desktop-avatar-widget avatar))
                 (surface (%desktop-avatar-tests-surface-create
                           0 +desktop-avatar-size+ +desktop-avatar-size+))
                 (context (%desktop-avatar-tests-context-create surface)))
            (unwind-protect
                 (progn
                   (desktop-avatar-tests--check
                    (eq avatar
                        (gethash (cffi:pointer-address
                                  (gobject:object-pointer area))
                                 *desktop-avatar-registry*))
                    "the avatar registry is keyed by the drawing-area pointer")
                   (cffi:foreign-funcall-pointer
                    (cffi:callback desktop-avatar--draw-callback) ()
                    :pointer (gobject:object-pointer area)
                    :pointer context
                    :int     +desktop-avatar-size+
                    :int     +desktop-avatar-size+
                    :pointer (cffi:null-pointer)
                    :void)
                   (%desktop-avatar-tests-surface-flush surface)
                   (desktop-avatar-tests--check
                    (zerop (%desktop-avatar-tests-context-status context))
                    "the registered callback draws without a Cairo error")
                   (desktop-avatar-tests--check
                    (desktop-avatar-tests--surface-inked-p surface)
                    "the registered callback paints through the registry"))
              (%desktop-avatar-tests-context-destroy context)
              (%desktop-avatar-tests-surface-destroy surface)))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p t)
  nil)

(-> test-desktop-avatar-destroy () null)
(defun test-desktop-avatar-destroy ()
  "Destroy cancels the timer and later callbacks cannot touch disposed objects."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (desktop-avatar-set-state avatar :acting)
     (desktop-avatar-tests--check
      (integerp (desktop-avatar-timer-id avatar))
      "an acting avatar runs one animation timer")
     (desktop-avatar-destroy avatar)
     (desktop-avatar-tests--check
      (null (desktop-avatar-timer-id avatar))
      "destroy cancels the animation timer")
     (desktop-avatar-tests--check
      (desktop-avatar-destroyed-p avatar)
      "destroy marks the avatar destroyed")
     (desktop-avatar-tests--check
      (null (desktop-avatar--tick avatar))
      "a callback after destroy does nothing")
     (desktop-avatar-set-state avatar :idle)
     (desktop-avatar-tests--check
      (eq (desktop-avatar-state avatar) :acting)
      "a state change after destroy is ignored")
     (desktop-avatar-set-reduced-motion avatar nil)
     (desktop-avatar-tests--check
      (null (desktop-avatar-timer-id avatar))
      "a reduced-motion change after destroy schedules no timer")
     (let* ((surface (%desktop-avatar-tests-surface-create
                      0 +desktop-avatar-size+ +desktop-avatar-size+))
            (context (%desktop-avatar-tests-context-create surface)))
       (unwind-protect
            (progn
              (desktop-avatar-tests--check
               (zerop (%desktop-avatar-tests-surface-status surface))
               "the test creates a clean Cairo surface")
              (desktop-avatar-tests--check
               (null (desktop-avatar--draw avatar :context context
                                           :width          +desktop-avatar-size+
                                           :height         +desktop-avatar-size+))
               "a draw callback after destroy does nothing")
              (desktop-avatar-tests--check
               (zerop (%desktop-avatar-tests-context-status context))
               "a draw callback after destroy touches no disposed object"))
         (%desktop-avatar-tests-context-destroy context)
         (%desktop-avatar-tests-surface-destroy surface)))))
  nil)
