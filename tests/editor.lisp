(require :asdf)
(asdf:load-system "keyway-client")
(in-package #:keyway.studio)

;; Opt in explicitly because this exercises real editor listeners.
(defun editor-stream (port)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
          (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                             :element-type 'character :external-format :latin-1))
      (error (e) (sb-bsd-sockets:socket-close socket) (error e)))))

(defun port-closed-p (port)
  (handler-case (with-open-stream (stream (editor-stream port)) nil)
    (sb-bsd-sockets:connection-refused-error () t)))

(defun editor-request (io form id)
  ;; The wire header is the byte length in six ASCII hex digits.
  (let ((message (fmt "(:emacs-rex ~A \"CL-USER\" t ~D)~%" form id)))
    (format io "~6,'0X~A" (length message) message)
    (finish-output io))
  (loop for header = (make-string 6) do
    (assert (= 6 (read-sequence header io)))
    (let ((reply (make-string (parse-integer header :radix 16))))
      (assert (= (length reply) (read-sequence reply io)))
      (when (or (search "(:return " reply) (search "(:debug " reply))
        (assert (search "(:return (:ok" reply) () "Unexpected editor response ~A" reply)
        (return reply)))))

(defun check-editor (backend)
  (let* ((session (k:start-session (asdf:system-relative-pathname "keyway" "examples/travel.lisp")))
         (scene (make-client session))
         (host (app:run (lambda () scene) :width 1440 :height 850)))
    (unwind-protect
        (progn
          (ui:click host "key-A")
          (ui:click host "inspector")
          (ui:click host (fmt "start-~(~A~)" backend))
          (assert (listener scene) () "~A" (console-lines scene))
          (let* ((server (listener scene)) (port (editor-server-port server)))
            (assert (not (ui:dialog-open-p scene)))
            (assert (some (lambda (line) (search "M-x" line)) (console-lines scene)))
            (assert (some (lambda (line) (search (write-to-string port) line)) (console-lines scene)))
            (ui:click host "server-info")
            (assert (equal "CLEF.REPL> (server-info)" (first (console-lines scene))))
            (sb-ext:with-timeout 6
              (with-open-stream (io (editor-stream port))
                (assert (search ":pid" (editor-request io (fmt "(~(~A~):connection-info)" backend) 1)))
                (let ((worker (sb-thread:make-thread
                               (lambda ()
                                 (handler-case
                                     (editor-request
                                      io (fmt "(~(~A~):interactive-eval ~S~A)" backend
                                              "(clef.repl:stage-key :right)"
                                              (if (eq backend :swank) " 20 80" "")) 2)
                                   (error (e) (princ-to-string e)))))))
                  (loop while (sb-thread:thread-alive-p worker) do
                    (app:drive host :seconds .02)
                    (sleep .005))
                  (let ((reply (sb-thread:join-thread worker)))
                    (assert (search "RIGHT" reply) () "~A" reply)))
                (assert (equal (draft scene) '("Key" "RIGHT")))
                (assert (zerop (revision scene)))
                (assert (not (hide-inspector scene)))
                (ui:click host "stop-listener")
                (assert (null (listener scene)) () "~A" (console-lines scene))
                (loop while (read-char io nil)))
              (assert (port-closed-p port))))
          ;; The same forms work when typed. Window shutdown stops the server too.
          (assert (search "127.0.0.1" (console-eval scene (fmt "(start-~(~A~))" backend))))
          (assert (search "127.0.0.1" (console-eval scene "(server-info)")))
          (let ((port (editor-server-port (listener scene))))
            (app:stop host)
            (setf host nil)
            (assert (sb-ext:wait-for (port-closed-p port) :timeout 2))))
      (when host (app:stop host))
      (k:stop-session session)))
  (format t "~&PASS ~A handshake, editor evaluation, staged edit and disconnect~%" backend))

(check-editor :slynk)
(check-editor :swank)
