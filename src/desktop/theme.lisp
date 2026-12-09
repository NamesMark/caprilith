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

/* Translucent companion: full-opacity avatar and text. */
window, .background { background-color: rgba(16, 19, 31, 0.06); }
#desktop-shell, #desktop-shell-pages, #desktop-chat-page,
#desktop-companion-stage, #desktop-shell-header { background-color: transparent; }
headerbar { background: rgba(16, 19, 31, 0.55); border: none; box-shadow: none; min-height: 28px; }
#desktop-shell-header { padding: 2px 0; }
#desktop-shell-title { color: rgba(242, 244, 250, 0.65); font-size: 12px; }
#desktop-conversation-view, #desktop-operations-view, #desktop-mutation-view {
  background-color: rgba(16, 19, 31, 0.62); border-radius: 16px; padding: 4px;
}
#desktop-history-list row, #desktop-jobs-list row,
#desktop-model-list row, #desktop-permission-options row {
  background-color: rgba(36, 43, 61, 0.32);
  border-color: rgba(166, 177, 205, 0.12);
  border-radius: 10px; margin: 2px 4px; padding: 6px 8px;
}
#desktop-history-list row:hover, #desktop-jobs-list row:hover,
#desktop-model-list row:hover { background-color: rgba(55, 66, 91, 0.58); }
#desktop-composer, #desktop-streaming-text, #desktop-job-transcript,
#desktop-mutation-diff, entry {
  background-color: rgba(20, 25, 39, 0.65);
  border-color: rgba(166, 177, 205, 0.18); border-radius: 10px;
}
#desktop-composer { padding: 7px 9px; }
textview text, scrolledwindow, viewport { background-color: transparent; }
button {
  background-color: rgba(36, 43, 61, 0.48);
  border-color: rgba(166, 177, 205, 0.16);
  border-radius: 8px; padding: 4px 9px; min-height: 22px;
}
button:hover { background-color: rgba(65, 77, 104, 0.76); }
#desktop-new-chat, #desktop-capture-screen {
  background-color: rgba(36, 43, 61, 0.5);
  border-color: rgba(156, 140, 255, 0.38); color: #E8E3FF;
}
#desktop-capture-screen { border-color: rgba(121, 226, 194, 0.38); color: #B5F5E3; }
#desktop-new-chat:hover { background-color: rgba(156, 140, 255, 0.3); }
#desktop-capture-screen:hover { background-color: rgba(121, 226, 194, 0.23); }
#desktop-status { font-size: 12px; padding: 2px 4px; }
#desktop-steer-toggle { font-size: 12px; }

/* Consistent action targets, focus rings, and panel gutters. */
#desktop-shell button {
  min-height: 28px; min-width: 40px;
  padding: 6px 12px; border-radius: 10px;
  border-color: rgba(179, 190, 218, 0.26);
  background-color: rgba(32, 39, 57, 0.72);
}
#desktop-shell button:hover {
  background-color: rgba(69, 80, 110, 0.84);
  border-color: rgba(190, 201, 230, 0.5);
}
#desktop-shell button:active {
  background-color: rgba(105, 88, 181, 0.8);
}
#desktop-shell button:focus-visible {
  outline: 2px solid #B4A7FF; outline-offset: 2px;
}
#desktop-shell button:disabled {
  color: rgba(183, 191, 212, 0.55);
  background-color: rgba(32, 39, 57, 0.4);
  border-color: rgba(179, 190, 218, 0.1);
}
#desktop-shell #desktop-send {
  background-color: rgba(120, 99, 213, 0.86);
  border-color: rgba(190, 174, 255, 0.7);
  color: #FFFFFF; font-weight: 600;
}
#desktop-shell #desktop-send:hover { background-color: rgba(143, 119, 239, 0.94); }
#desktop-conversation-view, #desktop-operations-view, #desktop-mutation-view {
  padding: 8px; border-radius: 14px;
}
#desktop-conversation-nav { margin-bottom: 6px; }
#desktop-history-list row { margin: 3px 0; padding: 8px 10px; }
#desktop-chat-plain.user-message {
  color: #D9D2FF;
  border-left: 2px solid rgba(156, 140, 255, 0.6);
  padding-left: 10px;
}
#desktop-composer { padding: 10px 12px; border-radius: 12px; }
#desktop-shell-header button { min-width: 56px; }

#desktop-capabilities { background-color: rgba(16, 19, 31, 0.94); }
#desktop-capabilities button { min-height: 28px; padding: 6px 12px; border-radius: 10px; }
#desktop-capability-list { background-color: transparent; }
#desktop-capability-list row { border-radius: 8px; margin: 2px 0; }
#desktop-capability-list row:selected { background-color: rgba(135, 111, 226, 0.44); }
#desktop-capability-search { padding: 8px 12px; border-radius: 10px; }
#desktop-capability-arguments, #desktop-capability-output {
  background-color: rgba(30, 36, 52, 0.88); color: #F2F4FA;
  border: 1px solid rgba(179, 190, 218, 0.24); border-radius: 10px; padding: 10px 12px;
  font-family: monospace;
}
#desktop-capability-arguments text, #desktop-capability-output text { background-color: transparent; }
#desktop-capability-run { background-color: rgba(120, 99, 213, 0.86); color: #FFFFFF; }
#desktop-capabilities button:focus-visible { outline: 2px solid #B4A7FF; outline-offset: 2px; }
#desktop-operations-tabs { background-color: transparent; border: none; }
#desktop-operations-tabs > header { background-color: transparent; padding: 4px; border: none; }
#desktop-operations-tabs tab { padding: 8px 12px; border-radius: 8px; margin: 2px; }
#desktop-operations-tabs tab:checked { background-color: rgba(135, 111, 226, 0.3); }


#desktop-recovery {
  background-color: rgba(36, 43, 61, 0.55);
  border: 1px solid rgba(166, 177, 205, 0.18);
  border-radius: 12px;
  padding: 8px 10px;
}
#desktop-recovery.attention { border-color: rgba(255, 196, 122, 0.6); }
#desktop-recovery:not(.attention) #desktop-recovery-message { color: #9BA7BD; }
#desktop-recovery-command {
  font-family: monospace;
  background-color: rgba(20, 25, 39, 0.72);
  border-radius: 8px;
  padding: 4px 8px;
}

#desktop-conversation-view.chat-focused {
  background-color: rgba(16, 19, 31, 0.90);
  border: 1px solid rgba(156, 140, 255, 0.20);
  border-radius: 14px;
  padding: 8px;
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
