(in-package #:autolith)

;;;; -- Desktop Operations Jobs --

(-> desktop-operations-view--store-transcript
    (desktop-operations-view &key (:text string) (:offset t) (:complete-p boolean)) null)
(defun desktop-operations-view--store-transcript
    (view &key text offset complete-p)
  "Store one transcript page on VIEW."
  (setf (desktop-operations-view-transcript-text view) text
        (desktop-operations-view-transcript-offset view) offset
        (desktop-operations-view-transcript-complete-p view) complete-p)
  nil)

(-> desktop-operations-view-open-job (desktop-operations-view string) null)
(defun desktop-operations-view-open-job (view job-id)
  "Open JOB-ID and show its first bounded transcript page."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((job (desktop-operations-view--native-value
                         (desktop-operations-view--call-on
                          subscription :job job-id)))
                   (transcript
                     (desktop-operations-view--native-value
                      (desktop-operations-view--call-on
                       subscription :job-transcript job-id
                       :output :text :offset 0
                       :limit                       +desktop-operations-transcript-limit+))))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--store-transcript
                   view
                   :text       (or (getf transcript :content) "")
                   :offset     (or (getf transcript :next-offset) 0)
                   :complete-p (not (null (getf transcript :complete))))
                  (desktop-operations-view--set-status
                   view
                   (format nil "Opened job ~A (~A)."
                           job-id (or (getf job :state) "unknown")))
                  (desktop-operations-view--render view))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view--load-more-transcript
    (desktop-operations-view) null)
(defun desktop-operations-view--load-more-transcript (view)
  "Fetch the transcript page after the one VIEW shows, when the world has more."
  (let ((job-id       (desktop-operations-view-selected-job-id view))
        (offset       (desktop-operations-view-transcript-offset view))
        (subscription (desktop-operations-view-subscription view))
        (generation   (desktop-operations-view-generation view)))
    (when (and job-id
               (not (desktop-operations-view-transcript-complete-p view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((transcript
                     (desktop-operations-view--native-value
                      (desktop-operations-view--call-on
                       subscription :job-transcript job-id
                       :output :text :offset offset
                       :limit                       +desktop-operations-transcript-limit+))))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (let ((next-offset (or (getf transcript :next-offset) offset)))
                    (when (> next-offset offset)
                      (desktop-operations-view--store-transcript
                       view
                       :text       (concatenate 'string
                                                (desktop-operations-view-transcript-text view)
                                                (or (getf transcript :content) ""))
                       :offset     next-offset
                       :complete-p (not (null (getf transcript :complete))))
                      (desktop-operations-view--render view))))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))))))))))
  nil)

(-> desktop-operations-view-job-send
    (desktop-operations-view string string &key (:settled-function (option function))) null)
(defun desktop-operations-view-job-send (view job-id text &key settled-function)
  "Send TEXT to the job JOB-ID, then report whether the world accepted it to SETTLED-FUNCTION."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id)
             (stringp text))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((reply (desktop-operations-view--native-value
                           (desktop-operations-view--call-on
                            subscription :job-send job-id text))))
               (unless (getf reply :accepted)
                 (error 'desktop-operations-error
                        :message (or (getf reply :reason)
                                     "The job did not accept the input.")))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--set-status view "Job input sent.")
                  (desktop-operations-view--render view)
                  (when settled-function (funcall settled-function t)))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))
                (when settled-function (funcall settled-function nil))))))))))
  nil)

(-> desktop-operations-view-job-cancel
    (desktop-operations-view string &key (:settled-function (option function))) null)
(defun desktop-operations-view-job-cancel (view job-id &key settled-function)
  "Cancel the job JOB-ID, then report whether the world accepted it to SETTLED-FUNCTION."
  (when (and (desktop-operations-view-p view)
             (non-empty-string-p job-id))
    (let ((subscription (desktop-operations-view-subscription view))
          (generation   (desktop-operations-view-generation view)))
      (desktop-operations-view--post-worker
       view
       (lambda ()
         (handler-case
             (let ((reply (desktop-operations-view--native-value
                           (desktop-operations-view--call-on
                            subscription :job-cancel job-id))))
               (unless (getf reply :accepted)
                 (error 'desktop-operations-error
                        :message "The job did not accept cancellation."))
               (desktop-operations-view--post-main-if-current
                view generation
                (lambda ()
                  (setf (desktop-operations-view-selected-job-id view) job-id)
                  (desktop-operations-view--set-status
                   view "Job cancellation requested.")
                  (desktop-operations-view--render view)
                  (when settled-function (funcall settled-function t)))))
           (error (condition)
             (desktop-operations-view--post-main-if-current
              view generation
              (lambda ()
                (desktop-operations-view--set-status
                 view (princ-to-string condition))
                (when settled-function (funcall settled-function nil))))))))))
  nil)

(-> desktop-operations-view--send-selected-job (desktop-operations-view) null)
(defun desktop-operations-view--send-selected-job (view)
  "Send VIEW's job input to its selected job."
  (let ((job-id (desktop-operations-view-selected-job-id view))
        (text   (gtk:text-buffer-text
                 (desktop-operations-view-job-input-buffer view))))
    (if job-id
        (desktop-operations-view-job-send view job-id text)
        (desktop-operations-view--set-status view "Select a job first.")))
  nil)

(-> desktop-operations-view--cancel-selected-job (desktop-operations-view) null)
(defun desktop-operations-view--cancel-selected-job (view)
  "Cancel VIEW's selected job."
  (let ((job-id (desktop-operations-view-selected-job-id view)))
    (if job-id
        (desktop-operations-view-job-cancel view job-id)
        (desktop-operations-view--set-status view "Select a job first.")))
  nil)

(-> desktop-operations-view--job-row-activated (desktop-operations-view t) null)
(defun desktop-operations-view--job-row-activated (view row)
  "Open the job ROW names."
  (let* ((index      (gtk:list-box-row-index row))
         (identifier (and index
                          (nth index (desktop-operations-view-job-ids view)))))
    (when identifier
      (desktop-operations-view-open-job view identifier)))
  nil)
