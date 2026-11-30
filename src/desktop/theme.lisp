(in-package #:autolith)

;;;; -- Desktop Visual Theme --

(defparameter +desktop-theme-css+
  "
window, .background {
  background-color: #10131F;
  color: #F2F4FA;
  font-family: \"Noto Sans\", \"Cantarell\", \"DejaVu Sans\", sans-serif;
  font-size: 14px;
}

headerbar {
  background-color: #191E2E;
  border-bottom: 1px solid #242B3D;
  box-shadow: none;
}

#desktop-conversation-view,
#desktop-operations-view,
#desktop-mutation-view {
  background-color: #10131F;
}

#desktop-channel-list,
#desktop-history-list,
#desktop-jobs-list,
#desktop-model-list,
#desktop-permission-options,
#desktop-mutation-operations,
#desktop-mutation-generations {
  background-color: transparent;
  border: none;
}

#desktop-history-list row,
#desktop-jobs-list row,
#desktop-model-list row,
#desktop-permission-options row {
  background-color: #242B3D;
  border: 1px solid #333C52;
  border-radius: 12px;
  color: #F2F4FA;
  margin: 3px 8px;
  padding: 8px 10px;
}

#desktop-history-list row:hover,
#desktop-jobs-list row:hover,
#desktop-model-list row:hover {
  background-color: #2C3447;
}

#desktop-composer {
  background-color: #191E2E;
  border: 1px solid #333C52;
  border-radius: 14px;
  padding: 10px 12px;
  color: #F2F4FA;
  caret-color: #9C8CFF;
}

#desktop-composer:focus,
#desktop-composer:focus-within {
  border-color: #9C8CFF;
  outline: 2px solid rgba(156, 140, 255, 0.34);
  outline-offset: 1px;
}

#desktop-status,
#desktop-operations-status,
#desktop-mutation-status {
  color: #9BA7BD;
  padding: 4px 8px;
}

#desktop-streaming-text,
#desktop-job-transcript,
#desktop-mutation-diff {
  background-color: #191E2E;
  border: 1px solid #333C52;
  border-radius: 12px;
  color: #F2F4FA;
  padding: 10px;
}

#desktop-approval-title {
  color: #F2F4FA;
  font-weight: 700;
}

#desktop-approval-entry,
#desktop-job-input,
entry {
  background-color: #191E2E;
  border: 1px solid #333C52;
  border-radius: 10px;
  padding: 7px 10px;
  color: #F2F4FA;
}

#desktop-approval-entry:focus,
#desktop-job-input:focus,
entry:focus {
  border-color: #9C8CFF;
  outline: 2px solid rgba(156, 140, 255, 0.34);
  outline-offset: 1px;
}

button {
  background-image: none;
  background-color: #242B3D;
  border: 1px solid #333C52;
  border-radius: 10px;
  padding: 6px 12px;
  color: #F2F4FA;
  box-shadow: none;
}

button:hover {
  background-color: #2C3447;
  border-color: #48536B;
}

button:active,
button:checked {
  background-color: #39445C;
  border-color: #5A6684;
  color: #F2F4FA;
}

button:disabled {
  color: #9BA7BD;
  background-color: #1B2130;
}

button:focus-visible {
  outline: 2px solid #9C8CFF;
  outline-offset: 2px;
}

#desktop-new-chat {
  background-color: #9C8CFF;
  border-color: #8A78FF;
  color: #10131F;
}

#desktop-new-chat:hover {
  background-color: #8A78FF;
}

#desktop-capture-screen {
  background-color: #79E2C2;
  border-color: #62C9AB;
  color: #10131F;
}

#desktop-capture-screen:hover {
  background-color: #68D2B3;
}

#desktop-attachment-box {
  background-color: #242B3D;
  border-radius: 12px;
  padding: 4px;
}

#desktop-attachment-remove {
  color: #FF7A85;
}

#desktop-mutation-rollback {
  border-color: #8F5562;
  color: #FF7A85;
}

scrolledwindow {
  border: none;
}

separator {
  min-width: 1px;
  min-height: 1px;
  background-color: #242B3D;
}

tooltip {
  background-color: #242B3D;
  color: #F2F4FA;
  border-radius: 8px;
}
"
  "The compact Caprilith dark token palette and readable surface styling.")

(defvar *desktop-theme-provider* nil
  "The one CSS provider this image installed on the application display.")

(defvar *desktop-theme-install-count* 0
  "How many providers this image installed; never more than one.")

(-> desktop-theme-install () null)
(defun desktop-theme-install ()
  "Install the desktop visual theme once on the application display.

Repeated installation keeps the first provider and returns NIL."
  (unless *desktop-theme-provider*
    (let ((display (handler-case (gdk:display-default)
                     (error () nil))))
      (when display
        (let ((provider (gtk:make-css-provider)))
          (gtk:css-provider-load-from-data provider +desktop-theme-css+)
          (gtk:style-context-add-provider-for-display
           display provider gtk:+style-provider-priority-application+)
          (setf *desktop-theme-provider*     provider
                *desktop-theme-install-count* (1+ *desktop-theme-install-count*))))))
  nil)
