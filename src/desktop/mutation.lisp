(in-package #:autolith)

;;;; -- Durable Desktop Mutations --

(-> desktop-mutation--source-safe-p (string) boolean)
(defun desktop-mutation--source-safe-p (source)
  "Return true when SOURCE survives the credential redaction boundary unchanged."
  (let ((sanitized (provider--sanitize-wire-string source)))
    (and (stringp sanitized)
         (string= sanitized source))))

(-> desktop-mutation--check-source (string keyword) string)
(defun desktop-mutation--check-source (source kind)
  "Return SOURCE, or reject it before journaling when it holds credential material."
  (unless (desktop-mutation--source-safe-p source)
    (error 'source-mutation-error
           :message
           (format nil
                   "The proposed desktop ~(~A~) was rejected before journaling because its source contains credential material."
                   kind)
           :tool-name "self.eval"
           :pathname  nil))
  source)

(-> desktop-mutation-define
    (desktop-profile string &key (:package package))
    list)
(defun desktop-mutation-define
    (profile source &key (package (find-package '#:autolith)))
  "Install one durable definition SOURCE in PACKAGE and return its pending record."
  (desktop-mutation--check-source source ':definition)
  (let ((configuration (desktop-profile-configuration profile)))
    (with-live-mutation
      (self-install-definition configuration source :package package)
      (lastcar (image-commit-pending-records configuration)))))

(-> desktop-mutation-rewrite-function (symbol function) (option list))
(defun desktop-mutation-rewrite-function (name transformer)
  "Transform NAME's copied retained lambda source, preserving its calling convention.

TRANSFORMER receives a copy of the retained lambda form. A changed lambda list,
or a function without retained source, signals SOURCE-MUTATION-ERROR. An
identity rewrite journals nothing; any other result is installed as a complete
DEFUN."
  (unless (and (symbolp name) (fboundp name))
    (error 'source-mutation-error
           :message   "The function is not defined."
           :tool-name "desktop source edit"
           :pathname  nil))
  (let ((original
          (first (multiple-value-list
                  (function-lambda-expression (fdefinition name))))))
    (unless (and (consp original) (eq (first original) 'lambda))
      (error 'source-mutation-error
             :message   "No retained lambda source. Supply a complete desktop definition."
             :tool-name "desktop source edit"
             :pathname  nil))
    (let ((rewritten (funcall transformer (copy-tree original))))
      (unless (and (consp rewritten)
                   (eq (first rewritten) 'lambda)
                   (equal (second original) (second rewritten)))
        (error 'source-mutation-error
               :message   "The edit changed the calling convention."
               :tool-name "desktop source edit"
               :pathname  nil))
      (unless (equal original rewritten)
        (desktop-mutation-define
         (desktop-process-profile)
         (write-to-string (list* 'defun name (rest rewritten))))))))

(-> desktop-mutation-set
    (desktop-profile string string &key (:package package))
    list)
(defun desktop-mutation-set
    (profile name value-source &key (package (find-package '#:autolith)))
  "Set NAME's durable global binding from VALUE-SOURCE and return its record."
  (desktop-mutation--check-source value-source ':setting)
  (self-install-value (desktop-profile-configuration profile)
                      name value-source :package package))

(-> desktop-mutation-discard (desktop-profile &optional (option string)) list)
(defun desktop-mutation-discard (profile &optional identifier)
  "Discard PROFILE's effective mutation named by IDENTIFIER, or the newest."
  (self-discard-mutation (desktop-profile-configuration profile) identifier))

(-> desktop-mutation-exercise
    (desktop-profile string &optional (option string))
    string)
(defun desktop-mutation-exercise (profile source &optional identifier)
  "Run SOURCE against PROFILE's pending mutation and return its report."
  (desktop-mutation--check-source source ':exercise)
  (self-exercise-mutation (desktop-profile-configuration profile)
                          source identifier))

(-> desktop-mutation-diff (desktop-profile) string)
(defun desktop-mutation-diff (profile)
  "Render PROFILE's effective uncommitted mutation state."
  (image-commit-render-pending (desktop-profile-configuration profile)))

(-> desktop-mutation-evaluate
    (list &key (:restart-name (option string))
          (:restart-value-source (option string)))
    (values string list))
(defun desktop-mutation-evaluate (sources &key restart-name restart-value-source)
  "Evaluate SOURCES in the active image without creating durable state."
  (self-evaluate-sources sources
                         :restart-name         restart-name
                         :restart-value-source restart-value-source))
