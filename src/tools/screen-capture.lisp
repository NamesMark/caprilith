(in-package #:autolith)

;;;; -- Screen Capture Tool --

(defmethod tool-execute ((tool screen-capture-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Capture one image through CONTEXT's observer and return it to the model."
  (declare (ignore tool arguments))
  (let* ((conversation (tool-context-conversation context))
         (attachment
           (agent-observer-capture-screen
            (tool-context-observer context)
            (conversation-image-artifact-root conversation))))
    (if attachment
        (tool-success "Captured one screen image."
                      :image-attachments (list attachment))
        (tool-success "Screen capture cancelled; no image was captured."))))
