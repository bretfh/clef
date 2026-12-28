(in-package #:keyway.studio)

(defpackage #:clef.repl
  (:use #:cl #:clef)
  (:export #:modes #:lookup #:current-binding #:stage-key
           #:start-slynk #:start-swank #:server-info #:stop-server))

;; The REPL runs in the client image. Only these small helper calls cross
;; from the editor worker to the window thread. The remapper protocol stays
;; unchanged, and there is only one editor target per image.
(defstruct editor-server backend port socket (inbox (queue:make-mailbox)))
(defvar *editor-server* nil)
(defvar *console-client* nil)

(defun call-with-client (function)
  (if *console-client*
      (funcall function *console-client*)
      (let ((server *editor-server*) (out (queue:make-mailbox)))
        (unless server (error "Start an editor REPL in Clef first."))
        (queue:send-message (editor-server-inbox server)
                            (list function out (+ (get-internal-real-time)
                                                  (* 3 internal-time-units-per-second))))
        (let ((result (queue:receive-message out :timeout 3)))
          (cond ((null result) (error "Clef did not respond."))
                ((eq (car result) :error) (error (cdr result)))
                (t (values-list (cdr result))))))))

(defmacro with-client ((name) &body body)
  `(call-with-client
    (lambda (,name)
      (unless (registry ,name) (error "No connected Clef session."))
      ,@body)))

(defun service-editor (self)
  (let ((*console-client* self))
    (loop with inbox = (editor-server-inbox (listener self))
          repeat 16 for job = (queue:receive-message-no-hang inbox)
          while job do
      (destructuring-bind (function out deadline) job
        (when (< (get-internal-real-time) deadline)
          (queue:send-message
           out (handler-case
                   (cons :ok (multiple-value-list (funcall function self)))
                 (error (e) (cons :error e))))
          (ui:invalidate self))))))

(defun load-backend (backend)
  (let ((system (ecase backend (:swank "swank") (:slynk "slynk"))))
    ;; LGE launches without user init files. Find an optional project-local
    ;; installation without changing the application's global ASDF registry.
    (unless (asdf:find-system system nil)
      (let* ((pattern (ecase backend (:swank "ocicl/*/swank.asd")
                                     (:slynk "ocicl/*/slynk/slynk.asd")))
             (asd (first (directory (merge-pathnames pattern (asdf:system-source-directory "keyway"))))))
        (unless asd (error "Run ocicl install in the Clef directory to install ~A." system))
        (asdf:load-asd asd)))
    (asdf:load-system system)
    (when (eq backend :slynk) (asdf:load-system "slynk/mrepl"))))

(defun backend-list (backend name)
  (symbol-value (find-symbol name backend)))

(defun start-listener (self backend requested-port)
  (check-type requested-port (integer 0 65535))
  (when *editor-server* (error "Run (stop-server) before starting another listener."))
  (let ((*read-eval* t)) (load-backend backend))
  (let* ((port (uiop:symbol-call backend :create-server :interface "127.0.0.1"
                                                       :port requested-port :style :spawn :dont-close t))
         ;; Both backends register a listener asynchronously on their own thread.
         (entry (loop repeat 200
                      thereis (find port (backend-list backend "*SERVERS*") :key #'second)
                      do (sleep .01))))
    (unless entry
      (uiop:symbol-call backend :stop-server port)
      (error "The editor listener failed to start."))
    (setf (listener self) (make-editor-server :backend backend :port port :socket (first entry))
          *editor-server* (listener self))))

(defun stop-listener (self)
  (let ((server (listener self)))
    (when server
      ;; STOP-SERVER only stops accepting clients. Disconnect existing editor
      ;; sessions on this socket, leaving other listeners in the image alone.
      (let* ((backend (editor-server-backend server))
             (socket-of (find-symbol (ecase backend (:swank "CONNECTION.SOCKET")
                                                    (:slynk "CONNECTION-SOCKET")) backend)))
        (uiop:symbol-call backend :stop-server (editor-server-port server))
        (dolist (connection (backend-list backend "*CONNECTIONS*"))
          (when (eq (editor-server-socket server) (funcall socket-of connection))
            (uiop:symbol-call backend :close-connection connection nil nil)))
        (setf *editor-server* nil (listener self) nil)))))

(defun clef.repl:server-info ()
  "Print the connection command and return the backend, host and port."
  (let ((server (call-with-client #'listener)))
    (if server
        (let ((backend (editor-server-backend server)) (port (editor-server-port server)))
          (format t "~&Connect with M-x ~A-connect~%"
                  (if (eq backend :slynk) "sly" "slime"))
          (values backend "127.0.0.1" port))
        (progn (format t "~&No editor server is running.") (values)))))

(defun start-editor (backend port)
  ;; The backends retain their diagnostic stream across connections. Keep it
  ;; independent of the short-lived stream capturing this prompt's output.
  (let ((*standard-output* *terminal-io*) (*error-output* *terminal-io*)
        (*trace-output* *terminal-io*) (*standard-input* *terminal-io*))
    (call-with-client (lambda (self) (start-listener self backend port))))
  (clef.repl:server-info))

(defun clef.repl:start-slynk (&optional (port 0))
  "Listen for SLY on loopback. Zero chooses an available port."
  (start-editor :slynk port))

(defun clef.repl:start-swank (&optional (port 0))
  "Listen for SLIME on loopback. Zero chooses an available port."
  (start-editor :swank port))

(defun clef.repl:stop-server ()
  "Disconnect editors and stop the server started from this client."
  (call-with-client #'stop-listener)
  (format t "~&Editor server stopped.")
  (values))
