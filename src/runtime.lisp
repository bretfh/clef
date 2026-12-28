(in-package #:keyway)

(defun focused-application ()
  "Read the foreground application once without capturing any input."
  (call-with-platform-focus #'funcall))

(defun now-ms ()
  #+linux
  (multiple-value-bind (seconds ns) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000) (floor ns 1000000)))
  #-linux
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun reload-if-idle (engine)
  "Exchange the complete map registry at a boundary between gestures."
  (when (and (engine-reload engine) (idle-p engine))
    (setf (engine-reload engine) nil)
    (let ((file (config-file (engine-config engine))))
      (setf (engine-config engine) (load-config file (engine-backend engine))
            (engine-last-down engine) nil)
      t)))

(defun retry-reload (engine)
  (handler-case (reload-if-idle engine)
    (error (e) (format *error-output* "~&Keeping previous bindings. ~A~%" e) nil)))

;; A session has one writer (the input loop). Editors exchange immutable
;; registry snapshots, never the running engine. Only data crosses the local control socket.
(defvar *live* nil)

(defun clone-registry (config)
  "Copy mutable registries, sharing action values, closures and method definitions."
  (let ((new (make-config)))
    (setf (config-file new) (config-file config)
          (config-shortcuts-p new) (config-shortcuts-p config)
          (config-enabled new) (copy-list (config-enabled config))
          (config-predicates new) (copy-list (config-predicates config))
          (config-gestures new) (copy-list (config-gestures config)))
    (maphash (lambda (name command) (setf (gethash name (config-commands new)) command))
             (config-commands config))
    (maphash (lambda (name layer)
               (let ((copy (make-layer :doc (layer-doc layer) :source (layer-source layer))))
                 (setf (layer-modifier-mask copy) (layer-modifier-mask layer))
                 (maphash (lambda (prefix value)
                            (setf (gethash prefix (layer-prefixes copy)) value))
                          (layer-prefixes layer))
                 (maphash (lambda (key entry)
                            (setf (gethash key (layer-bindings copy)) entry))
                          (layer-bindings layer))
                 (setf (gethash name (config-maps new)) copy)))
             (config-maps config))
    new))

(defstruct (session (:constructor %session))
  engine published pending devices
  (identity (format nil "~D-~D-~D" (sb-posix:getpid) (get-universal-time) (now-ms)))
  (trace-until 0) activity (activity-count 0)
  (generation 0) (applied 0) context modes busy
  focus-thread focus-problem automatic manual
  thread stopping problem (state :ready) (lock (sb-thread:make-mutex :name "Clef registry")))

(defun session-status (&optional (session *live*))
  (sb-thread:with-mutex ((session-lock session))
    (session-state-data session)))

(defun session-state-data (session)
  (list :state (session-state session) :revision (session-generation session)
          :applied (session-applied session) :busy (session-busy session)
          :modes (copy-list (session-modes session)) :context (session-context session)
          :focus-problem (session-focus-problem session) :problem (session-problem session)))

(defun session-config (&optional (session *live*))
  "Return an editable copy of the latest submitted configuration and its revision."
  (multiple-value-bind (registry revision)
      (sb-thread:with-mutex ((session-lock session))
        (values (session-published session) (session-generation session)))
    (values (clone-registry registry) revision)))

(defun apply-config (session config &optional revision)
  "Validate off the input thread. An optional revision protects against lost edits."
  (let* ((new (clone-registry (validate-config config (engine-backend (session-engine session)))))
         (pending (clone-registry new)))
    (sb-thread:with-mutex ((session-lock session))
      (when (or (session-stopping session) (member (session-state session) '(:failed :stopped)))
        (error "Session closed."))
      (when (and revision (/= revision (session-generation session)))
        (error "Newer edits exist. Fetch the current registry first."))
      (setf (session-published session) new (session-pending session) pending)
      (incf (session-generation session)))))

(defmacro with-live-config ((&optional (session '*live*)) &body body)
  "Edit an isolated registry, then submit the whole transaction on normal return."
  (let ((s (gensym)) (rev (gensym)))
    `(let ((,s ,session))
       (multiple-value-bind (*config* ,rev) (session-config ,s)
         ,@body
         (apply-config ,s *config* ,rev)))))

(defun set-context (context &optional (session *live*))
  "Supply an immutable context value for subsequent input."
  (sb-thread:with-mutex ((session-lock session))
    (setf (session-manual session) (not (eq context :automatic))
          (session-context session) (if (eq context :automatic) (session-automatic session) context))))

(defun monitor-focus (session provider)
  ;; Never perform IPC, AppKit calls or a user-supplied probe on the input thread.
  (labels ((running-p ()
             (sb-thread:with-mutex ((session-lock session))
               (not (or (session-stopping session)
                        (member (session-state session) '(:failed :stopped))))))
           (publish (app &optional problem)
             (sb-thread:with-mutex ((session-lock session))
               (let ((value (when (and app (plusp (length app)))
                              (if (equal app (getf (session-automatic session) :application))
                                  (session-automatic session)
                                  (list :application app)))))
                 (setf (session-automatic session) value
                       (session-focus-problem session) problem)
                 (unless (session-manual session) (setf (session-context session) value)))))
           (track (sample)
             (loop while (running-p) do (publish (funcall sample)) (sleep .012))))
    (loop while (running-p) do
      (handler-case
          (if (eq provider :auto) (call-with-platform-focus #'track) (track provider))
        (error (e)
          (let ((problem (princ-to-string e)))
            (unless (equal problem (session-focus-problem session))
              (format *error-output* "~&Focus tracking unavailable. ~A~%" problem))
            (publish nil problem))
          (loop repeat 50 while (running-p) do (sleep .05)))))))

(defun start-focus (session provider)
  (when provider
    ;; Native adapters can be waiting for input across a focus change.
    ;; Refresh just before dispatch as well as between loop iterations.
    (setf (engine-context-reader (session-engine session))
          (lambda ()
            (sb-thread:with-mutex ((session-lock session)) (session-context session))))
    (check-type provider (or (eql :auto) function))
    (setf (session-focus-thread session)
          (sb-thread:make-thread (lambda () (monitor-focus session provider))
                                 :name "Clef application focus"))))

(defun session-turn (session)
  "Only the input loop calls this. Registry swaps occur between whole gestures."
  (let ((engine (session-engine session)))
    (sb-thread:with-mutex ((session-lock session))
      (when (session-stopping session) (return-from session-turn nil))
      (setf (engine-context engine) (session-context session))
      (when (and (engine-observer engine) (>= (now-ms) (session-trace-until session)))
        (setf (engine-observer engine) nil (session-activity session) nil
              (session-activity-count session) 0))
      ;; Runtime toggles are live edits too. Publish them before a client
      ;; can accidentally turn a mode back on with an unrelated binding.
      (let ((enabled (config-enabled (engine-config engine))))
        (unless (or (session-pending session) (equal enabled (config-enabled (session-published session))))
          (let ((updated (copy-config (session-published session))))
            (setf (config-enabled updated) (copy-list enabled)
                  (session-published session) updated
                  (session-applied session) (incf (session-generation session))))))
      (when (and (idle-p engine) (session-pending session))
        (setf (engine-config engine) (shiftf (session-pending session) nil)
              (engine-last-down engine) nil (engine-reload engine) nil
              (session-applied session) (session-generation session))))
    (when (and (engine-reload engine) (idle-p engine))
      (let ((revision (getf (session-status session) :revision)))
        (when (retry-reload engine)
          (let ((new (clone-registry (engine-config engine))))
            (sb-thread:with-mutex ((session-lock session))
              (when (= revision (session-generation session))
                (setf (session-published session) new
                      (session-applied session) (incf (session-generation session)))))))))
    (let ((modes (active-modes engine)))
      (sb-thread:with-mutex ((session-lock session))
        (setf (session-modes session) modes (session-busy session) (not (idle-p engine)))))
    t))

(defun session-feed (session time type &optional key device)
  "Drive a virtual session on its owner thread. Use :WAIT for a timer tick."
  (let ((engine (session-engine session)))
    (when (engine-backend engine) (error "Cannot inject events into a hardware session."))
    (unless (session-turn session) (error "Session closed."))
    (unwind-protect
         (handler-case
             (if (eq type :wait) (advance engine time) (feed engine time type key device))
           (error (e) (release-all engine) (error e)))
      (session-turn session))))

(defun stop-session (&optional (session *live*))
  (sb-thread:with-mutex ((session-lock session)) (setf (session-stopping session) t))
  (cond ((session-thread session)
         (unless (eq (session-thread session) sb-thread:*current-thread*)
           (sb-thread:join-thread (session-thread session))))
        (t (release-all (session-engine session))
           (sb-thread:with-mutex ((session-lock session))
             (setf (session-state session) :stopped (session-busy session) nil))))
  (when (and (session-focus-thread session)
             (not (eq sb-thread:*current-thread* (session-focus-thread session))))
    (sb-thread:join-thread (session-focus-thread session) :timeout 2 :default nil))
  (session-status session))

(declaim (ftype (function (t t t t) *) run-native))

#+darwin (declaim (ftype (function (t t t t) *) run-driverkit))

(defun run-backend (backend path devices session watch)
  (ecase backend
    #+linux (:linux (run-native path devices session watch))
    #+darwin (:macos (run-native path devices session watch))
    #+darwin (:driverkit (run-driverkit path devices session watch))))

(defun start-session (path &key backend devices watch (focus (when backend :auto)))
  "By default create a virtual session. Explicit native backends start an input thread."
  (let* ((config (load-config path backend))
         (session (%session :engine (make-engine config backend) :devices devices :published (clone-registry config))))
    (session-turn session)
    (when focus (check-type focus (or (eql :auto) function)))
    (when backend
      (unless (member backend '(#+linux :linux #+darwin :macos #+darwin :driverkit))
        (error "Backend ~A unavailable." backend))
      (setf (session-state session) :starting
            (session-thread session)
            (sb-thread:make-thread
             (lambda ()
               (handler-case
                   (progn (run-backend backend path devices session watch)
                          (sb-thread:with-mutex ((session-lock session))
                            (setf (session-state session) :stopped (session-busy session) nil)))
                 (error (e)
                   (sb-thread:with-mutex ((session-lock session))
                     (setf (session-problem session) (princ-to-string e)
                           (session-state session) :failed))
                   (format *error-output* "~&Clef input stopped. ~A~%" e))))
             :name "Clef input")))
    (start-focus session focus)
    session))


(defun run (path &optional device &rest options)
  "Run synchronously. Accept :WATCH T to retry named Linux devices."
  (destructuring-bind (&key watch (focus :auto) (backend #+linux :linux #+darwin :macos)) options
    (let* ((config (load-config path backend))
           (session (%session :engine (make-engine config backend) :published (clone-registry config))))
      (unwind-protect
           (progn (start-focus session focus)
                  (run-backend backend path device session watch))
        (stop-session session)))))
