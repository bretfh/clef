(in-package #:keyway)

(defun public-name (symbol)
  (let ((*package* (find-package :keyway-user)) (*print-case* :upcase))
    (if (keywordp symbol) (symbol-name symbol) (prin1-to-string symbol))))

(defun resolve-name (name table)
  (or (loop for symbol being the hash-keys of table
            when (equal name (public-name symbol)) return symbol)
      (error "Unknown name ~A." name)))

(defun physical-key (name)
  (find name (key-names) :test #'string-equal))

(defun action-data (action)
  (cond ((typep action 'behavior) (list "Behavior" (behavior-label action)))
        ((or (key-sequence-p action) (stringp action)) (list "Send" (key-description action)))
        ((member action '(:pass :ignore)) (list (if (eq action :pass) "Pass" "Ignore") ""))
        ((keywordp action) (list "Key" (symbol-name action)))
        ((symbolp action) (list "Command" (public-name action)))
        (t (case (first action)
             (:tap-hold (destructuring-bind (op tap hold delay policy idle) action
                          (declare (ignore op))
                          (list "Tap / hold" (action-data tap) (action-data hold) delay (symbol-name policy) idle)))
             (:toggle-mode (list "Toggle" (public-name (second action))))
             (:while-held (list "Hold" (public-name (second action))))
             (otherwise (list "Action" (princ-to-string action)))))))

(defun decode-action (data config &optional old)
  (destructuring-bind (kind value &rest options) data
    (cond ((equal kind "Key") (or (physical-key value) (error "Unknown key ~A." value)))
          ((equal kind "Send") (kbd value))
          ((equal kind "Pass") :pass)
          ((equal kind "Ignore") :ignore)
          ((equal kind "Command") (resolve-name value (config-commands config)))
          ((equal kind "Hold") (while-held (resolve-name value (config-maps config))))
          ((equal kind "Toggle") (toggle-mode (resolve-name value (config-maps config))))
          ((equal kind "Tap / hold")
           (destructuring-bind (hold delay policy idle) options
             (let ((dual (and (consp old) (eq (first old) :tap-hold))))
               (tap-hold :tap (decode-action value config (if dual (second old) old))
                         :hold (decode-action hold config (when dual (third old)))
                         :timeout delay :prior-idle idle
                         :interrupt (find policy '(:hold :tap :opposite-hand :defer) :test #'string-equal)))))
          ((and old (equal data (action-data old))) old)
          (t (error "Use a key, sequence, mode or registered command.")))))

(defun describe-registry (config)
  (list (namestring (config-file config))
        (loop for name being the hash-keys of (config-maps config) using (hash-value layer)
              collect (list (public-name name) (or (layer-doc layer) "")
                            (if (member name (config-enabled config)) 1 0)
                            (if (assoc name (config-predicates config)) 1 0)
                            (loop for key being the hash-keys of (layer-bindings layer) using (hash-value entry)
                                  collect (list (if (keywordp key) (symbol-name key) (key-label key))
                                                (action-data (car entry))))))
        (loop for name being the hash-keys of (config-commands config) using (hash-value command)
              collect (list (public-name name) (or (command-doc command) "")))
        (loop for g in (config-gestures config)
              collect (list (public-name (gesture-map g)) (symbol-name (gesture-kind g))
                            (mapcar #'symbol-name (gesture-keys g)) (action-data (gesture-action g))
                            (gesture-timeout g)))))

(defun edit-registry (session verb revision arguments)
  (multiple-value-bind (*config* current) (session-config session)
    (unless (equal current revision) (error "Newer edits exist. Fetch the current bindings."))
    (cond ((equal verb "bind")
           (destructuring-bind (name input action) arguments
             (let* ((map (resolve-name name (config-maps *config*)))
                    (key (or (physical-key input) (kbd input)))
                    (old (car (binding map (binding-key key) *config*))))
               (define-key map key (decode-action action *config* old)))))
          ((equal verb "mode")
           (destructuring-bind (name enabled) arguments
             (let ((map (resolve-name name (config-maps *config*))))
               (when (eq map global-map) (error "Global is always active."))
               (ecase enabled (1 (enable-mode map)) (0 (disable-mode map))))))
          ((equal verb "reload")
           (setf *config* (load-config (config-file *config*) (engine-backend (session-engine session)))))
          (t (error "Unknown request.")))
    (apply-config session *config* revision)))

(defun collect-activity (session input output)
  ;; The input thread never waits for the reader. Keep at most 64 decisions.
  (sb-thread:with-mutex ((session-lock session) :wait-p nil)
    (when (< (now-ms) (session-trace-until session))
      (when (< (session-activity-count session) 64)
        (incf (session-activity-count session))
        (push (list (engine-now (session-engine session)) input output) (session-activity session))))))

(defun activity-sample (session watch)
  (let ((events nil))
    (sb-thread:with-mutex ((session-lock session))
      (setf events (when (< (now-ms) (session-trace-until session)) (session-activity session))
            (session-activity session) nil
            (session-activity-count session) 0
            (session-trace-until session) (if watch (+ 1000 (now-ms)) 0)
            (engine-observer (session-engine session))
            (when watch (or (engine-observer (session-engine session))
                            (lambda (input output) (collect-activity session input output))))))
    (when watch
      (loop for (ms input output) in events collect
        (list (princ-to-string ms)
              (if input (princ-to-string (or (event-device input) "Session")) "")
              (if input (format nil "~A ~A" (event-type input) (event-key input)) "Timer")
              (format nil "~{~A~^   ~}" (loop for (time edge key) in output
                                             collect (format nil "~A ~A" edge key))))))))

(defun session-request (session request)
  "Inspect or edit a live session. User code and action objects stay with the owner."
  ;; The Miser client can ask the process with IOKit access for the same keyboard
  ;; descriptors. Registry IDs are 64-bit, so send them as decimal strings.
  #+darwin
  (when (equal request '("keyboards"))
    (return-from session-request
      (loop for d in (input-devices)
            collect (list (princ-to-string (input-device-id d))
                          (input-device-name d) (input-device-transport d)
                          (input-device-vendor d) (input-device-product d)
                          (mapcar #'symbol-name (input-device-keys d))))))
  (destructuring-bind (verb identity revision &rest arguments) request
    (let ((same (equal identity (session-identity session))))
      (unless (equal verb "sync")
        (unless same (error "Clef restarted. Fetch the new session."))
        (edit-registry session verb revision arguments))
      (let* ((status nil)
             (published (sb-thread:with-mutex ((session-lock session))
                          (setf status (session-state-data session))
                          (session-published session)))
             (generation (getf status :revision))
             (app (event-application (make-input-event :context (getf status :context))))
             (backend (engine-backend (session-engine session))))
        (list "ok" (session-identity session) generation (getf status :applied)
              (symbol-name (getf status :state)) (symbol-name backend)
              (or app "") (mapcar #'public-name (getf status :modes))
              (mapcar #'princ-to-string (uiop:ensure-list (session-devices session)))
              (or (getf status :problem) (getf status :focus-problem) "")
              (unless (and same (equal revision generation))
                (describe-registry published))
              (activity-sample session (and same (equal verb "sync") (equal (first arguments) 1))))))))

(defun session-service (session body)
  "Offer a session to local clients for the dynamic extent of BODY."
  (call-with-control (lambda (request) (session-request session request)) body))

(defun run-service (path devices &key watch (backend #+linux :linux #+darwin :macos))
  (let* ((config (load-config path backend))
         (*live* (%session :engine (make-engine config backend) :devices devices
                          :state :starting :published (clone-registry config)))
         (session *live*))
    (unwind-protect
         (session-service session
           (lambda ()
             (start-focus session :auto)
             (run-backend backend path devices session watch)))
      (stop-session session))))
