(in-package #:autolith)

;;;; -- Portable Self-Improvement Scenario Tests --

(defparameter self-scenario-tests--known-runners
  '(:scripted-provider
    :approval-continuation
    :cancellation-reconnect
    :projection-redaction
    :provider-readiness
    :companion-reactions)
  "The fixed runner keywords the core scenario catalog may name.")

(defparameter self-scenario-tests--core-scenarios
  '((:scripted-provider-tool-use  . :scripted-provider)
    (:approval-wait-continuation . :approval-continuation)
    (:cancellation-reconnect     . :cancellation-reconnect)
    (:projection-redaction       . :projection-redaction)
    (:provider-readiness         . :provider-readiness)
    (:companion-reaction-priority . :companion-reactions))
  "The six deterministic core scenarios and the runner each must name.")

(defparameter self-scenario-tests--title-limit 200
  "The catalog title bound validation enforces.")

(defparameter self-scenario-tests--input-depth 128
  "The portable runner-input depth bound validation enforces.")

(-> self-scenario-tests--portable-copy (t) t)
(defun self-scenario-tests--portable-copy (value)
  "Return VALUE copied as portable data with fresh strings."
  (portable-value-map
   value
   (lambda (item child)
     (declare (ignore child))
     (if (stringp item) (copy-seq item) item))
   :proper-lists-p t))

(-> self-scenario-tests--nested-input (integer) t)
(defun self-scenario-tests--nested-input (depth)
  "Return a runner input whose deepest leaf sits at DEPTH."
  (loop with value = :leaf
        repeat depth
        do (setf value (list value))
        finally (return value)))

(-> self-scenario-tests--circular-input () t)
(defun self-scenario-tests--circular-input ()
  "Return a runner input that is not portable data."
  (let ((value (list :loop)))
    (setf (rest value) value)
    value))

(-> test-self-scenario-catalog () null)
(defun test-self-scenario-catalog ()
  "Test the portable catalog's shape, bounds, and fixed-runner coverage."
  (let ((catalog       *self-scenario-catalog*)
        (known-runners self-scenario-tests--known-runners))
    (test-assert (consp catalog)
                 "the catalog holds scenario entries")
    (let ((copy (self-scenario-tests--portable-copy catalog)))
      (test-assert (equal copy catalog)
                   "the catalog round-trips through portable-value-map")
      (test-assert (not (eq (getf (first copy) :title)
                            (getf (first catalog) :title)))
                   "the portable round trip gives every entry fresh strings")
      (test-assert (equal (self-scenario-validate copy known-runners)
                          copy)
                   "validation accepts the portable catalog unchanged"))
    (dolist (pair self-scenario-tests--core-scenarios)
      (destructuring-bind (id . runner) pair
        (let ((entry (find id catalog :key (lambda (item) (getf item :id)))))
          (test-assert entry
                       (format nil "the catalog holds ~S" id))
          (test-assert (every (lambda (key) (member key entry))
                              '(:id :title :tags :runner :input :expect))
                       (format nil "~S carries every scenario key" id))
          (test-assert (and (stringp (getf entry :title))
                            (plusp (length (getf entry :title))))
                       (format nil "~S has a nonempty title" id))
          (test-assert (listp (getf entry :tags))
                       (format nil "~S has a tag list" id))
          (test-assert (eq runner (getf entry :runner))
                       (format nil "~S names its fixed runner" id))
          (test-assert (member runner known-runners)
                       (format nil "~S stays inside the fixed-runner list" id)))))
    (flet ((rejects-p (invalid description)
             (test-assert
              (handler-case
                  (progn
                    (self-scenario-validate invalid known-runners)
                    nil)
                (source-mutation-error ()
                  t))
              description)))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (second invalid) :id) (getf (first invalid) :id))
        (rejects-p invalid "duplicate scenario identifiers are rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :runner) :unknown-runner)
        (rejects-p invalid "a scenario naming an unknown runner is rejected"))
      (let ((invalid (copy-tree catalog))
            (entry   (copy-list (first catalog))))
        (remf entry :title)
        (setf (first invalid) entry)
        (rejects-p invalid "a scenario without a title is rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :title) "")
        (rejects-p invalid "a scenario with an empty title is rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :input)
              (self-scenario-tests--circular-input))
        (rejects-p invalid "a scenario with non-portable input is rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :input)
              (list :callback (lambda () nil)))
        (rejects-p invalid "a scenario with a function input leaf is rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :title)
              (make-string (1+ self-scenario-tests--title-limit)
                           :initial-element #\x))
        (rejects-p invalid "a scenario with an oversized title is rejected"))
      (let ((invalid (copy-tree catalog)))
        (setf (getf (first invalid) :input)
              (self-scenario-tests--nested-input
               (1+ self-scenario-tests--input-depth)))
        (rejects-p invalid "a scenario with oversized input is rejected"))))
  nil)
