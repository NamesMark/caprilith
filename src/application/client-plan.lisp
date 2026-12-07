(in-package #:autolith)

;;;; -- Client Plan Snapshot --

(-> application-client--plan-step (plan-step integer) list)
(defun application-client--plan-step (step position)
  "Project STEP as native values, naming it by POSITION when it has no identifier."
  (list :id     (or (plan-step-identifier step) (format nil "step-~D" position))
        :text   (plan-step-text step)
        :status (plan-step-status step)))

(-> application-client-plan (application) list)
(defun application-client-plan (application)
  "Return the workspace plan's objective and ordered steps without reading the chat."
  (let ((plan (plan-load (application-configuration application))))
    (list :objective (or (and plan (workspace-plan-explanation plan)) "")
          :steps     (when plan
                       (loop for step in (workspace-plan-steps plan)
                             for position from 1
                             collect (application-client--plan-step step position))))))
