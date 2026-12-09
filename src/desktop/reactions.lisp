(in-package #:autolith)

;;;; -- Capri Reactions --

(defparameter +desktop-reaction-clip-specs+
  '((:arrive "arrive.png" 14 240 384 15)
    (:wake   "wake.png"   13 240 384 15)
    (:grin   "grin.png"   16 240 384  8))
  "The one-shot reaction strips, their frame counts, cell sizes, and rates.")

;;; Arrive and wake resolve out of glitch transitions, the look of the error
;;; state, so only their final frame is a calm representative still.

(defparameter +desktop-reaction-settling-clips+ '(:arrive :wake)
  "The reactions whose reduced-motion still is their final, settled frame.")

(-> desktop-reaction-start (keyword integer integer) list)
(defun desktop-reaction-start (clip generation sequence)
  "Return a reaction playing CLIP, started at projection SEQUENCE.

GENERATION names this reaction so a completion from an older one is ignored."
  (list :clip clip :generation generation :sequence sequence))

(-> desktop-reaction-select (keyword t integer t) list)
(defun desktop-reaction-select (base reaction event-sequence reduced-motion-p)
  "Return the avatar presentation for BASE and the pending one-shot REACTION.

BASE is the durable projection state. Disconnected, error, waiting and active
turn states all preempt a reaction, so only an idle base plays one. A reaction
begun after EVENT-SEQUENCE belongs to a discarded projection and is ignored.
Reduced motion names one static :frame in place of an animation."
  (let* ((clip   (and reaction
                      (eq base :idle)
                      (<= (getf reaction :sequence) event-sequence)
                      (getf reaction :clip)))
         (frames (and clip (third (assoc clip +desktop-reaction-clip-specs+)))))
    (list :state      base
          :clip       clip
          :generation (if clip (getf reaction :generation) 0)
          :frame      (and frames reduced-motion-p
                           (if (member clip +desktop-reaction-settling-clips+)
                               (1- frames)
                               (floor frames 2))))))

(-> desktop-reaction-complete (t integer) t)
(defun desktop-reaction-complete (reaction generation)
  "Return NIL when GENERATION names REACTION, else REACTION unchanged."
  (if (eql generation (getf reaction :generation))
      nil
      reaction))

(-> desktop-reaction-observe (list list) (values list (option keyword)))
(defun desktop-reaction-observe (memory state)
  "Compare projection STATE with MEMORY and return the new memory and any clip.

MEMORY remembers whether the channel was ever attached, whether it was attached
at the previous state, and whether a turn was in flight. The clip is :arrive on
the first attachment, :wake on a later one, and :grin when a turn ends idle."
  (let* ((avatar       (getf state :avatar))
         (connected-p  (not (or (eq avatar :disconnected)
                                (eq (getf state :connection-state)
                                    :disconnected))))
         (turn-p       (and connected-p
                            (or (getf state :turn-active-p)
                                (member avatar '(:thinking :acting)))))
         (busy-p       (if (eq avatar :waiting)
                           (getf memory :busy-p)
                           (and turn-p t)))
         (clip         (cond
                         ((and connected-p (not (getf memory :connected-p)))
                          (if (getf memory :attached-p) :wake :arrive))
                         ((and (getf memory :busy-p)
                               (eq avatar :idle)
                               (not turn-p))
                          :grin))))
    (values (list :attached-p  (or connected-p (getf memory :attached-p))
                  :connected-p connected-p
                  :busy-p      (and connected-p busy-p))
            clip)))
