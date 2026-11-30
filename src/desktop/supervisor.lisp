(in-package #:autolith)

;;;; -- Stable Desktop Readiness Supervisor --

(defparameter *desktop-child-ready-marker* "CAPRILITH_READY"
  "The exact prefix the desktop child prints once it is ready to attach.")

(defparameter *desktop-child-base-generation* "base"
  "The generation label used while no private generation is selected.")

(defparameter *desktop-child-restart-exit-code* 75
  "The child exit status requesting a restart from its prior generation.")

(defparameter *desktop-supervisor-default-ready-timeout-seconds* 30
  "How long one child may take to report readiness before it is unhealthy.")

(defparameter *desktop-supervisor-default-retry-limit* 2
  "How many same-generation pre-health retries follow the initial attempt.")

(defparameter *desktop-supervisor-initial-backoff-seconds* 0.5
  "The first wait before restarting a previously healthy child.")

(defparameter *desktop-supervisor-maximum-backoff-seconds* 30
  "The capped wait before restarting a previously healthy child.")

(-> desktop-generation-label ((option image-commit)) string)
(defun desktop-generation-label (generation)
  "Return GENERATION's readiness label, or the base-image label."
  (if generation
      (image-commit-identifier generation)
      *desktop-child-base-generation*))

(-> desktop-supervisor--ready-line (string) string)
(defun desktop-supervisor--ready-line (generation-label)
  "Return the exact readiness line expected for GENERATION-LABEL."
  (format nil "~A ~A" *desktop-child-ready-marker* generation-label))

(-> desktop-supervisor--deadline (real) integer)
(defun desktop-supervisor--deadline (timeout-seconds)
  "Return the internal-time deadline TIMEOUT-SECONDS from now."
  (+ (get-internal-real-time)
     (round (* timeout-seconds internal-time-units-per-second))))

(-> desktop-supervisor--remaining-seconds (integer) real)
(defun desktop-supervisor--remaining-seconds (deadline)
  "Return the seconds left until DEADLINE."
  (/ (float (- deadline (get-internal-real-time)) 1.0d0)
     internal-time-units-per-second))

(-> desktop-supervisor--join (t) null)
(defun desktop-supervisor--join (thread)
  "Join THREAD after its stream owner has reached end of file."
  (when thread
    (handler-case
        (sb-thread:join-thread thread)
      (sb-thread:join-thread-error () nil)))
  nil)

(-> desktop-supervisor--close (t) null)
(defun desktop-supervisor--close (stream)
  "Close STREAM without masking a child's already-observed outcome."
  (when (streamp stream)
    (handler-case
        (close stream :abort t)
      (stream-error () nil)))
  nil)

(-> desktop-supervisor--launch (list string real) list)
(defun desktop-supervisor--launch (child-command generation-label ready-timeout-seconds)
  "Run CHILD-COMMAND and wait for GENERATION-LABEL's readiness line.

Return a plist whose :state is :ready with the child's :exit-code, :failed when
the child exited without readiness, or :timeout when readiness never arrived.
Child output is consumed line by line and discarded; only the exact readiness
line is retained as a boolean observation."
  (let* ((process
           (uiop:launch-program child-command
                                :input           nil
                                :output          ':stream
                                :error-output    ':output
                                :external-format ':utf-8))
         (stream     (uiop:process-info-output process))
         (lock       (make-lock "Autolith desktop supervisor readiness"))
         (waitqueue  (sb-thread:make-waitqueue
                      :name "Autolith desktop supervisor readiness"))
         (state      ':waiting)
         (deadline   (desktop-supervisor--deadline ready-timeout-seconds))
         (ready-line (desktop-supervisor--ready-line generation-label))
         (reader     nil))
    (setf reader
          (sb-thread:make-thread
           (lambda ()
             (unwind-protect
                  (handler-case
                      (loop for line = (read-line stream nil nil)
                            while line
                            do (with-lock-held (lock)
                                 (when (and (eq state ':waiting)
                                            (string= line ready-line))
                                   (setf state ':ready)
                                   (condition-notify waitqueue))))
                    (error () nil))
               (with-lock-held (lock)
                 (when (eq state ':waiting)
                   (setf state ':exited))
                 (condition-notify waitqueue))))
           :name "Autolith desktop supervisor child output"))
    (let ((outcome
            (loop
              (with-lock-held (lock)
                (cond
                  ((eq state ':ready)
                   (return ':ready))
                  ((eq state ':exited)
                   (return ':exited))
                  (t
                   (let ((remaining (desktop-supervisor--remaining-seconds
                                     deadline)))
                     (when (<= remaining 0)
                       (return ':timeout))
                     (sb-thread:condition-wait waitqueue lock
                                               :timeout remaining))))))))
      (cond
        ((eq outcome ':timeout)
         (uiop:terminate-process process :urgent t)
         (uiop:wait-process process)
         (when (and reader (sb-thread:thread-alive-p reader))
           (sb-thread:terminate-thread reader))
         (desktop-supervisor--join reader)
         (desktop-supervisor--close stream)
         (list :state ':timeout))
        ((eq outcome ':ready)
         (let ((exit-code (uiop:wait-process process)))
           (desktop-supervisor--join reader)
           (desktop-supervisor--close stream)
           (list :state ':ready :exit-code exit-code)))
        (t
         (uiop:wait-process process)
         (desktop-supervisor--join reader)
         (desktop-supervisor--close stream)
         (list :state ':failed))))))

(-> desktop-supervisor--backoff (integer) real)
(defun desktop-supervisor--backoff (crash-count)
  "Return the bounded exponential wait after CRASH-COUNT healthy crashes."
  (min *desktop-supervisor-maximum-backoff-seconds*
       (* *desktop-supervisor-initial-backoff-seconds*
          (expt 2 crash-count))))

(-> desktop-supervisor--supervise
    (desktop-profile list
     &key (:generation (option image-commit))
          (:ready-timeout-seconds real)
          (:retry-limit integer)
          (:sleep-function function))
    keyword)
(defun desktop-supervisor--supervise
    (profile child-command
     &key generation ready-timeout-seconds retry-limit sleep-function)
  "Run one generation until it is healthy or its bounded pre-health retries end.

A healthy child that exits nonzero, including the explicit restart request, is
restarted from the newly reconciled selected generation after bounded backoff.
Return :clean for an explicit zero exit and :prehealth-failed otherwise."
  (let ((attempts    (1+ retry-limit))
        (crash-count 0))
    (loop
      (let ((result nil))
        (loop repeat attempts
              do (setf result
                       (desktop-supervisor--launch
                        child-command
                        (desktop-generation-label generation)
                        ready-timeout-seconds))
                 (when (eq (getf result :state) ':ready)
                   (return)))
        (unless (eq (getf result :state) ':ready)
          (return-from desktop-supervisor--supervise ':prehealth-failed))
        (when (eql (getf result :exit-code) 0)
          (return-from desktop-supervisor--supervise ':clean))
        (funcall sleep-function (desktop-supervisor--backoff crash-count))
        (incf crash-count)
        (setf generation (desktop-generation-reconcile profile))))))

(-> desktop-supervisor--rollback
    (desktop-profile list
     &key (:generation (option image-commit))
          (:ready-timeout-seconds real)
          (:retry-limit integer)
          (:sleep-function function))
    integer)
(defun desktop-supervisor--rollback
    (profile child-command
     &key generation ready-timeout-seconds retry-limit sleep-function)
  "Select GENERATION's nearest confirmed ancestor and supervise it."
  (let ((ancestor (desktop-generation-confirmed-ancestor profile generation)))
    (unless ancestor
      (return-from desktop-supervisor--rollback 1))
    (let ((rolled-back
            (handler-case
                (desktop-generation-rollback
                 profile (image-commit-identifier ancestor)
                 :reason ':supervisor-prehealth)
              (image-commit-error () nil))))
      (unless rolled-back
        (return-from desktop-supervisor--rollback 1))
      (if (eq (desktop-supervisor--supervise
               profile child-command
               :generation            rolled-back
               :ready-timeout-seconds ready-timeout-seconds
               :retry-limit           retry-limit
               :sleep-function        sleep-function)
              ':clean)
          0
          1))))

(-> caprilith-supervisor-run
    (desktop-profile list
     &key (:ready-timeout-seconds real)
          (:retry-limit integer)
          (:sleep-function function))
    integer)
(defun caprilith-supervisor-run
    (profile child-command
     &key (ready-timeout-seconds *desktop-supervisor-default-ready-timeout-seconds*)
          (retry-limit *desktop-supervisor-default-retry-limit*)
          (sleep-function #'sleep))
  "Supervise PROFILE's desktop child until a clean exit or an honest failure.

Ready readiness is accepted only from the child process currently running and
only for the generation selected before that launch. Repeated pre-health
failure rolls back once to the prior confirmed generation. Return an integer
process status."
  (handler-case
      (progn
        (unless (and (realp ready-timeout-seconds)
                     (not (minusp ready-timeout-seconds)))
          (error 'image-commit-error
                 :message   "The readiness timeout must be a nonnegative number."
                 :tool-name "caprilith supervisor"
                 :pathname  nil
                 :stage     ':validation))
        (unless (and (integerp retry-limit)
                     (not (minusp retry-limit)))
          (error 'image-commit-error
                 :message   "The retry limit must be a nonnegative integer."
                 :tool-name "caprilith supervisor"
                 :pathname  nil
                 :stage     ':validation))
        (unless (functionp sleep-function)
          (error 'image-commit-error
                 :message   "The supervisor sleep boundary must be a function."
                 :tool-name "caprilith supervisor"
                 :pathname  nil
                 :stage     ':validation))
        (let* ((generation (desktop-generation-reconcile profile))
               (outcome
                 (desktop-supervisor--supervise
                  profile child-command
                  :generation            generation
                  :ready-timeout-seconds ready-timeout-seconds
                  :retry-limit           retry-limit
                  :sleep-function        sleep-function)))
          (if (eq outcome ':clean)
              0
              (desktop-supervisor--rollback
               profile child-command
               :generation            (desktop-generation-reconcile profile)
               :ready-timeout-seconds ready-timeout-seconds
               :retry-limit           retry-limit
               :sleep-function        sleep-function))))
    (error () 1)))
