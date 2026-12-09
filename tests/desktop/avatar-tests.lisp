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
    (test-assert (eql 8 (hash-table-count clips))
                 "the clip table holds five state strips and three reaction strips"))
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


;;;; -- Capri Reaction Tests --

(-> desktop-avatar-tests--projection (&key (:avatar keyword) (:connection keyword)
                                           (:turn-p boolean) (:sequence integer))
    list)
(defun desktop-avatar-tests--projection
    (&key (avatar :idle) (connection :ready) turn-p (sequence 1))
  "Return the projection state fields the reaction observer reads."
  (list :avatar avatar :connection-state connection
        :turn-active-p turn-p :sequence sequence))

(-> desktop-avatar-tests--observed-clips (list) list)
(defun desktop-avatar-tests--observed-clips (states)
  "Feed STATES to the reaction observer in order and return each triggered clip."
  (let ((memory nil))
    (mapcar (lambda (state)
              (multiple-value-bind (next clip)
                  (desktop-reaction-observe memory state)
                (setf memory next)
                clip))
            states)))

(-> desktop-avatar-tests--tick-until-done (desktop-avatar integer) integer)
(defun desktop-avatar-tests--tick-until-done (avatar limit)
  "Tick AVATAR until its reaction ends and return the ticks used, or LIMIT."
  (loop for ticks from 0 below limit
        while (desktop-avatar-reaction avatar)
        do (desktop-avatar--tick avatar)
        finally (return ticks)))

(-> desktop-avatar-tests--render-clip-bytes (keyword integer)
    (simple-array (unsigned-byte 8) *))
(defun desktop-avatar-tests--render-clip-bytes (clip frame)
  "Render idle with CLIP at FRAME through the pure renderer and return its bytes."
  (let ((surface (%desktop-avatar-tests-surface-create
                  0 +desktop-avatar-size+ +desktop-avatar-size+)))
    (unwind-protect
         (let ((context (%desktop-avatar-tests-context-create surface)))
           (unwind-protect
                (progn
                  (desktop-avatar--draw-state
                   :idle :tick 0 :context context
                   :width +desktop-avatar-size+ :height +desktop-avatar-size+
                   :clip clip :clip-frame frame)
                  (desktop-avatar-tests--surface-bytes surface))
             (%desktop-avatar-tests-context-destroy context)))
      (%desktop-avatar-tests-surface-destroy surface))))

(-> test-desktop-avatar-reactions () null)
(defun test-desktop-avatar-reactions ()
  "Reactions trigger on attach, reconnect, finished turns and select by priority."
  (flet ((observed (&rest states)
           (desktop-avatar-tests--observed-clips states))
         (state (&rest arguments)
           (apply #'desktop-avatar-tests--projection arguments)))
    (test-assert
     (equal '(nil :arrive nil)
            (observed (state :avatar :disconnected :connection :disconnected)
                      (state)
                      (state)))
     "the first successful attachment plays arrive once")
    (test-assert
     (equal '(:arrive nil nil :wake nil)
            (observed (state)
                      (state :avatar :disconnected :connection :disconnected)
                      (state :avatar :disconnected :connection :disconnected)
                      (state)
                      (state)))
     "a successful reconnect plays wake and never arrive again")
    (test-assert
     (equal '(:arrive nil nil :grin nil)
            (observed (state)
                      (state :avatar :thinking :turn-p t)
                      (state :avatar :acting :turn-p t)
                      (state)
                      (state)))
     "a finished response plays grin once")
    (test-assert
     (equal '(:arrive nil nil nil :grin)
            (observed (state)
                      (state :avatar :thinking :turn-p t)
                      (state :avatar :waiting :turn-p t)
                      (state :avatar :thinking :turn-p t)
                      (state)))
     "an approval wait inside a turn does not lose the finished response")
    (test-assert
     (equal '(:arrive nil nil)
            (observed (state)
                      (state :avatar :waiting)
                      (state)))
     "an approval settled without a turn plays nothing")
    (test-assert
     (equal '(:arrive nil nil)
            (observed (state)
                      (state :avatar :thinking :turn-p t)
                      (state :avatar :error)))
     "an error ending a turn plays nothing")
    (test-assert
     (equal '(:arrive nil)
            (observed (state)
                      (state :avatar :idle :turn-p t)))
     "an idle status while the stream is still active plays nothing"))
  (let ((reaction (desktop-reaction-start :grin 3 10)))
    (dolist (base '(:disconnected :error :waiting :thinking :acting))
      (let ((selection (desktop-reaction-select base reaction 10 nil)))
        (test-assert (eq base (getf selection :state))
                     (format nil "~A stays the base state" base))
        (test-assert (null (getf selection :clip))
                     (format nil "~A preempts the one-shot clip" base))))
    (let ((selection (desktop-reaction-select :idle reaction 10 nil)))
      (test-assert (and (eq :idle (getf selection :state))
                        (eq :grin (getf selection :clip))
                        (eql 3 (getf selection :generation))
                        (null (getf selection :frame)))
                   "an idle base plays its one-shot with its generation"))
    (test-assert (null (getf (desktop-reaction-select :idle nil 10 nil) :clip))
                 "idle without a reaction plays no clip")
    (test-assert (null (getf (desktop-reaction-select :idle reaction 9 nil)
                             :clip))
                 "a reaction from a newer event than the projection is stale")
    (test-assert (eql 8 (getf (desktop-reaction-select :idle reaction 10 t)
                              :frame))
                 "reduced motion picks grin's static middle frame")
    (test-assert (eql 13 (getf (desktop-reaction-select
                                :idle (desktop-reaction-start :arrive 1 10) 10 t)
                               :frame))
                 "reduced motion picks arrive's settled final frame, not a glitch transition")
    (test-assert (eql 12 (getf (desktop-reaction-select
                                :idle (desktop-reaction-start :wake 1 10) 10 t)
                               :frame))
                 "reduced motion picks wake's settled final frame, not a glitch transition")
    (test-assert (eq reaction (desktop-reaction-complete reaction 2))
                 "a stale completion leaves the newer reaction alone")
    (test-assert (null (desktop-reaction-complete reaction 3))
                 "the matching completion ends the reaction"))
  nil)

(-> test-desktop-avatar-reaction-clips () null)
(defun test-desktop-avatar-reaction-clips ()
  "The three reaction PNGs are the verified upstream bytes and match their metadata."
  (let ((clips (desktop-capri-clips)))
    (dolist (spec '((:arrive 14 15
                     "be03a983e65d2de7fc9ef3f992759610431ee5f4a750af580d36dfe607ca51c7")
                    (:wake 13 15
                     "89a0ba1f5f000a310224ea074ff27c51da864301071a083c157f2213116555ba")
                    (:grin 16 8
                     "760e8f9378389d6776f9e2477ffcb9e2c62a0a56bffce328c5d8c6710b21dbd4")))
      (destructuring-bind (key frames fps digest) spec
        (let ((clip (gethash key clips)))
          (test-assert clip (format nil "~A is registered" key))
          (when clip
            (test-assert (and (eql frames (desktop-capri-clip-frames clip))
                              (eql 240 (desktop-capri-clip-cell-width clip))
                              (eql 384 (desktop-capri-clip-cell-height clip))
                              (eql fps (desktop-capri-clip-fps clip)))
                         (format nil "~A has ~D frames of 240 by 384 at ~D FPS"
                                 key frames fps))
            (test-assert (and (eql (* frames 240)
                                   (desktop-capri-clip-source-width clip))
                              (eql 384 (desktop-capri-clip-source-height clip)))
                         (format nil "~A's PNG matches its strip metadata" key))
            (test-assert
             (string= digest
                      (ironclad:byte-array-to-hex-string
                       (ironclad:digest-file
                        :sha256 (desktop-capri-clip-pathname clip))))
             (format nil "~A matches the verified upstream SHA-256" key))))))
    (test-assert (null (probe-file
                        (asdf:system-relative-pathname
                         :autolith/desktop "assets/capri/sprites/click.png")))
                 "the unused click strip is not bundled"))
  nil)

(-> test-desktop-avatar-reaction-playback () null)
(defun test-desktop-avatar-reaction-playback ()
  "One-shots play over the existing timer, end, and yield to newer base states."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (flet ((observe (&rest arguments)
                   (desktop-avatar-observe
                    avatar (apply #'desktop-avatar-tests--projection arguments)))
                 (clip ()
                   (getf (desktop-avatar-reaction avatar) :clip)))
            (observe :avatar :disconnected :connection :disconnected)
            (desktop-avatar-tests--check (null (clip))
                                         "a disconnected projection plays nothing")
            (observe :sequence 2)
            (desktop-avatar-tests--check (eq :arrive (clip))
                                         "the first attachment plays arrive")
            (let ((timer (desktop-avatar-timer-id avatar)))
              (desktop-avatar-tests--check (integerp timer)
                                           "arrive plays on one animation timer")
              (let ((ticks (desktop-avatar-tests--tick-until-done avatar 60)))
                (desktop-avatar-tests--check
                 (<= 27 ticks 31)
                 "arrive ends after its 14 frames at 15 FPS")
                (desktop-avatar-tests--check
                 (eql timer (desktop-avatar-timer-id avatar))
                 "ending a one-shot keeps the same idle timer")))
            (desktop-avatar-tests--check
             (and (null (clip)) (eq :idle (desktop-avatar-state avatar)))
             "a finished one-shot returns to the idle base")
            (observe :avatar :thinking :turn-p t :sequence 3)
            (observe :sequence 4)
            (desktop-avatar-tests--check (eq :grin (clip))
                                         "a finished response plays grin")
            (observe :avatar :waiting :sequence 5)
            (desktop-avatar-tests--check
             (and (null (clip)) (eq :waiting (desktop-avatar-state avatar)))
             "an approval preempts the playing clip")
            (observe :sequence 6)
            (desktop-avatar-tests--check
             (null (clip))
             "restoring the idle base does not resume a preempted clip")
            (observe :avatar :disconnected :connection :disconnected
                     :sequence 7)
            (observe :sequence 8)
            (desktop-avatar-tests--check (eq :wake (clip))
                                         "a reconnect plays wake")
            (observe :avatar :error :sequence 9)
            (desktop-avatar-tests--check
             (and (null (clip)) (eq :error (desktop-avatar-state avatar)))
             "an error preempts the playing clip"))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p nil)
  nil)

(-> test-desktop-avatar-stale-completion () null)
(defun test-desktop-avatar-stale-completion ()
  "A completion from an older reaction cannot end the newer one."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (progn
            (desktop-avatar-set-state avatar :idle)
            (desktop-avatar-play avatar :arrive)
            (let ((first-generation
                    (getf (desktop-avatar-reaction avatar) :generation)))
              (desktop-avatar-play avatar :grin)
              (desktop-avatar--complete-reaction avatar first-generation)
              (desktop-avatar-tests--check
               (eq :grin (getf (desktop-avatar-reaction avatar) :clip))
               "a stale completion leaves the newer clip playing")
              (desktop-avatar--complete-reaction
               avatar (getf (desktop-avatar-reaction avatar) :generation))
              (desktop-avatar-tests--check
               (null (desktop-avatar-reaction avatar))
               "the current completion ends the clip")))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p nil)
  nil)

(-> test-desktop-avatar-reaction-reduced-motion () null)
(defun test-desktop-avatar-reaction-reduced-motion ()
  "Reduced motion shows one static clip frame and schedules no timer."
  (desktop-avatar-tests--with-avatar
   (lambda (avatar)
     (unwind-protect
          (progn
            (desktop-avatar-observe
             avatar (desktop-avatar-tests--projection :sequence 2))
            (desktop-avatar-tests--check
             (eq :arrive (getf (desktop-avatar-reaction avatar) :clip))
             "reduced motion still selects the arrive reaction")
            (desktop-avatar-tests--check
             (null (desktop-avatar-timer-id avatar))
             "a reduced-motion reaction owns no timer")
            (desktop-avatar-tests--check
             (null (desktop-avatar--tick avatar))
             "a reduced-motion tick neither advances nor reschedules")
            (desktop-avatar-tests--check
             (eql 0 (desktop-avatar-tick avatar))
             "a reduced-motion reaction never advances the tick")
            (desktop-avatar-observe
             avatar (desktop-avatar-tests--projection :avatar :thinking
                                                      :turn-p t :sequence 3))
            (desktop-avatar-tests--check
             (null (desktop-avatar-reaction avatar))
             "a busy base drops the static reaction"))
       (desktop-avatar-destroy avatar)))
   :reduced-motion-p t)
  (test-assert (desktop-avatar-tests--bytes-differ-p
                (desktop-avatar-tests--render-bytes :idle 0)
                (desktop-avatar-tests--render-clip-bytes :arrive 7)
                256)
               "a clip frame paints differently from the idle loop")
  nil)

(-> test-desktop-avatar-click-reaction () null)
(defun test-desktop-avatar-click-reaction ()
  "An avatar click plays grin and focuses the composer without submitting."
  (let ((calls   (list nil))
        (focused nil))
    (test-call-with-function-replacements
     (list
      (list 'desktop-subscription-submit
            (desktop-conversation-tests--record-submit calls))
      (list 'desktop-conversation-view-focus-composer
            (lambda (view)
              (declare (ignore view))
              (setf focused t))))
     (lambda ()
       (desktop-conversation-tests--with-view
        (desktop-conversation-tests--subscription)
        (lambda (view)
          (let ((avatar (desktop-avatar-create :reduced-motion-p t)))
            (unwind-protect
                 (progn
                   (desktop-avatar-set-state avatar :idle)
                   (desktop-application--avatar-clicked avatar view)
                   (desktop-conversation-tests--check
                    (eq :grin (getf (desktop-avatar-reaction avatar) :clip))
                    "an avatar click plays grin")
                   (desktop-conversation-tests--check
                    focused "an avatar click focuses the composer")
                   (desktop-conversation-tests--check
                    (null (first calls))
                    "an avatar click never submits or queues input"))
              (desktop-avatar-destroy avatar)))))))
    nil))
