(in-package #:autolith)

;;;; -- Desktop Chat Renderer --

;;; Assistant text is parsed into a small block subset and shown with Pango
;;; markup that this file generates itself. Source text only ever reaches GTK
;;; escaped, so it can never introduce tags of its own.

(defparameter +desktop-chat-rich-limit+ 64000
  "The longest text that is parsed into blocks; longer text is one plain paragraph.")

(defparameter +desktop-chat-message-width+ 88
  "The character width at which message text wraps.")

(defparameter +desktop-chat-fence+ "```"
  "The line prefix that opens and closes a code block.")

(-> desktop-chat-message-text (t) string)
(defun desktop-chat-message-text (message)
  "Return a message's plain text, without role labels or attachment summaries."
  (cond
    ((stringp message)
     message)
    ((listp message)
     (let* ((properties (if (evenp (length message)) message (rest message)))
            (text       (or (getf properties :text) (getf properties :content))))
       (if (stringp text) text "")))
    (t
     "")))

(-> desktop-chat--bullet-text (string) (option string))
(defun desktop-chat--bullet-text (line)
  "Return LINE's text after a dash or asterisk bullet marker, or NIL."
  (let ((trimmed (string-left-trim " " line)))
    (when (and (> (length trimmed) 2)
               (member (char trimmed 0) '(#\- #\*))
               (char= (char trimmed 1) #\Space))
      (string-trim " " (subseq trimmed 2)))))

(-> desktop-chat--fence-p (string) boolean)
(defun desktop-chat--fence-p (line)
  "Return whether LINE opens or closes a fenced code block."
  (let ((trimmed (string-left-trim " " line)))
    (not (null (and (>= (length trimmed) (length +desktop-chat-fence+))
                    (string= +desktop-chat-fence+ trimmed
                             :end2 (length +desktop-chat-fence+)))))))

(-> desktop-chat-markdown-blocks (string) list)
(defun desktop-chat-markdown-blocks (text)
  "Return TEXT as (:paragraph string), (:code string) and (:bullets strings) blocks.

Carriage returns are dropped, so CRLF text parses like LF text and shows no
replacement character. An unterminated fence runs to the end of TEXT so
streaming code stays code."
  (setf text (remove #\Return text))
  (when (> (length text) +desktop-chat-rich-limit+)
    (return-from desktop-chat-markdown-blocks (list (list :paragraph text))))
  (let ((blocks    nil)
        (paragraph nil)
        (bullets   nil)
        (code      nil)
        (in-code-p nil))
    (flet ((flush ()
             (when paragraph
               (push (list :paragraph (format nil "~{~A~^~%~}" (reverse paragraph)))
                     blocks))
             (when bullets
               (push (list :bullets (reverse bullets)) blocks))
             (setf paragraph nil
                   bullets   nil)))
      (dolist (line (uiop:split-string text :separator '(#\Newline)))
        (let ((bullet (desktop-chat--bullet-text line)))
          (cond
            (in-code-p
             (if (desktop-chat--fence-p line)
                 (setf in-code-p nil
                       blocks    (cons (list :code (format nil "~{~A~^~%~}" (reverse code)))
                                       blocks)
                       code      nil)
                 (push line code)))
            ((desktop-chat--fence-p line)
             (flush)
             (setf in-code-p t))
            (bullet
             (when paragraph (flush))
             (push bullet bullets))
            ((zerop (length (string-trim " " line)))
             (flush))
            (t
             (when bullets (flush))
             (push line paragraph)))))
      (flush)
      (when in-code-p
        (push (list :code (format nil "~{~A~^~%~}" (reverse code))) blocks)))
    (nreverse blocks)))

(-> desktop-chat--escape (string) string)
(defun desktop-chat--escape (text)
  "Return TEXT with Pango markup characters escaped and control characters replaced."
  (with-output-to-string (stream)
    (loop for character across text
          do (cond
               ((char= character #\&)
                (write-string "&amp;" stream))
               ((char= character #\<)
                (write-string "&lt;" stream))
               ((char= character #\>)
                (write-string "&gt;" stream))
               ((and (< (char-code character) 32)
                     (not (member character '(#\Newline #\Tab))))
                (write-char (code-char #xFFFD) stream))
               (t
                (write-char character stream))))))

(-> desktop-chat--inline-markup (string) string)
(defun desktop-chat--inline-markup (text)
  "Return escaped markup for TEXT with paired ** bold and ` code spans annotated.

An unpaired delimiter stays literal, so a half-streamed span never hides text."
  (with-output-to-string (stream)
    (let ((position 0))
      (loop while (< position (length text))
            do (let* ((delimiter (cond
                                   ((string= "**" text :start2 position
                                                       :end2 (min (length text)
                                                                  (+ position 2)))
                                    "**")
                                   ((char= #\` (char text position))
                                    "`")))
                      (start     (and delimiter (+ position (length delimiter))))
                      (end       (and delimiter (search delimiter text :start2 start))))
                 (cond
                   ((and end (> end start))
                    (format stream (if (string= delimiter "**") "<b>~A</b>" "<tt>~A</tt>")
                            (desktop-chat--escape (subseq text start end)))
                    (setf position (+ end (length delimiter))))
                   (t
                    (write-string (desktop-chat--escape (string (char text position)))
                                  stream)
                    (incf position))))))))

(-> desktop-chat--make-label (string string &key (:markup-p boolean)) t)
(defun desktop-chat--make-label (name text &key markup-p)
  "Create a selectable, left-aligned label named NAME that wraps words and long tokens.

Markup is parsed only when MARKUP-P, and TEXT must then be generated markup."
  (let ((label (gtk:make-label :str "")))
    (setf (gtk:widget-name label) name
          (gtk:label-wrap-p label) t
          (gtk:label-wrap-mode label) 2
          (gtk:label-max-width-chars label) +desktop-chat-message-width+
          (gtk:label-xalign label) 0.0
          (gtk:label-selectable-p label) t
          (gtk:widget-halign label) gtk:+align-fill+
          (gtk:widget-hexpand-p label) t)
    (if markup-p
        (setf (gtk:label-use-markup-p label) t
              (gtk:label-label label) text)
        (setf (gtk:label-text label) text))
    label))

(-> desktop-chat--code-block (string) t)
(defun desktop-chat--code-block (text)
  "Return TEXT as a monospace block that scrolls sideways instead of wrapping."
  (let ((label  (desktop-chat--make-label "desktop-chat-code" text))
        (scroll (gtk:make-scrolled-window)))
    (setf (gtk:label-wrap-p label) nil
          (gtk:widget-name scroll) "desktop-chat-code-scroll"
          (gtk:scrolled-window-policy scroll)
          (list gtk:+policy-type-automatic+ gtk:+policy-type-never+)
          (gtk:scrolled-window-propagate-natural-height-p scroll) t
          (gtk:scrolled-window-child scroll) label)
    (gtk:widget-add-css-class label "monospace")
    scroll))

(-> desktop-chat--bullet-list (list) t)
(defun desktop-chat--bullet-list (items)
  "Return ITEMS as one marker and one annotated label per row."
  (let ((list-box (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing 2)))
    (dolist (item items)
      (let ((row    (gtk:make-box :orientation gtk:+orientation-horizontal+
                                  :spacing 6))
            (marker (gtk:make-label :str (string (code-char #x2022)))))
        (setf (gtk:widget-name marker) "desktop-chat-bullet-marker"
              (gtk:widget-valign marker) gtk:+align-start+)
        (gtk:box-append row marker)
        (gtk:box-append row (desktop-chat--make-label
                             "desktop-chat-bullet-text"
                             (desktop-chat--inline-markup item)
                             :markup-p t))
        (gtk:box-append list-box row)))
    list-box))

(-> desktop-chat--rich-body (string) t)
(defun desktop-chat--rich-body (text)
  "Return assistant TEXT as a vertical stack of read-only block widgets."
  (let ((body (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing 6)))
    (setf (gtk:widget-hexpand-p body) t)
    (dolist (block (desktop-chat-markdown-blocks text))
      (gtk:box-append
       body
       (ecase (first block)
         (:paragraph
          (desktop-chat--make-label "desktop-chat-paragraph"
                                    (if (> (length text) +desktop-chat-rich-limit+)
                                        (desktop-chat--escape (second block))
                                        (desktop-chat--inline-markup (second block)))
                                    :markup-p t))
         (:code
          (desktop-chat--code-block (second block)))
         (:bullets
          (desktop-chat--bullet-list (second block))))))
    body))

(-> desktop-conversation-view--message-label (t) string)
(defun desktop-conversation-view--message-label (message)
  "Return the display-safe history row text for MESSAGE, without a role label."
  (if (listp message)
      (let* ((properties (if (evenp (length message)) message (rest message)))
             (text       (or (getf properties :text)
                             (getf properties :content)))
             (images     (getf properties :images)))
        (cond
          ((and (stringp text) (plusp (length text)))
           (if images
               (format nil "~A [~D image~:P attached]" text (length images))
               text))
          (images
           "Image attachment")
          (t
           "")))
      (if (stringp message) message "")))

(-> desktop-chat-render-message (t &key (:streaming-p t)) t)
(defun desktop-chat-render-message (message &key streaming-p)
  "Return a read-only widget for MESSAGE, rich for assistant text and plain otherwise.

STREAMING-P names the widget so the active surface can be told from finished ones.
A user message carries the user-message style class in place of a role label."
  (let* ((properties (if (and (listp message) (evenp (length message)))
                         message
                         nil))
         (text       (desktop-chat-message-text message)))
    (if (and (member (getf properties :role) '(:assistant "assistant")
                     :test #'equal)
             (plusp (length text)))
        (let ((body (desktop-chat--rich-body text)))
          (setf (gtk:widget-name body)
                (if streaming-p "desktop-chat-streaming" "desktop-chat-message"))
          body)
        (let ((label (desktop-chat--make-label
                      "desktop-chat-plain"
                      (desktop-conversation-view--message-label message))))
          (when (member (getf properties :role) '(:user "user") :test #'equal)
            (gtk:widget-add-css-class label "user-message"))
          label))))
