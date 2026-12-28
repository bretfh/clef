(in-package #:keyway)

;; Local data channel. No Lisp reader, code loading or event injection.
(defun control-directory ()
  (let* ((uid (sb-posix:geteuid))
         (dir (format nil "/tmp/keyway-~D" uid)))
    (handler-case (sb-posix:mkdir dir #o700)
      (sb-posix:syscall-error (e)
        (unless (= sb-posix:eexist (sb-posix:syscall-errno e)) (error e))))
    (let ((s (sb-posix:lstat dir)))
      (unless (and (sb-posix:s-isdir (sb-posix:stat-mode s))
                   (= uid (sb-posix:stat-uid s))
                   (= #o700 (logand #o777 (sb-posix:stat-mode s))))
        (error "Unsafe control directory ~A" dir)))
    dir))

(defun control-path ()
  (let ((name (or (uiop:getenv "KEYWAY_INSTANCE") "default")))
    (unless (and (<= 1 (length name) 48)
                 (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name))
      (error "Invalid KEYWAY_INSTANCE name."))
    (format nil "~A/~A.sock" (control-directory) name)))

(defun control-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
    :element-type '(unsigned-byte 8) :buffering :full :timeout 1))

(defun send-message (stream data)
  (labels ((number-out (n)
             (loop for shift in '(24 16 8 0) do (write-byte (ldb (byte 8 shift) n) stream)))
           (put (item)
             (etypecase item
               (list (write-byte 0 stream) (number-out (length item)) (mapc #'put item))
               (string (let ((bytes (sb-ext:string-to-octets item :external-format :utf-8)))
                         (write-byte 1 stream) (number-out (length bytes)) (write-sequence bytes stream)))
               ((unsigned-byte 32) (write-byte 2 stream) (number-out item)))))
    (put data)
    (finish-output stream)))

(defun receive-message (stream budget)
  (labels ((take (n)
             (when (minusp (decf budget n)) (error "Message too large."))
             n)
           (number-in ()
             (loop with n = 0 repeat 4 do (setf n (+ (ash n 8) (read-byte stream))) finally (return n)))
           (get-item (depth)
             (when (> depth 12) (error "Message too deep."))
             (take 5)
             (ecase (read-byte stream)
               (0 (loop repeat (number-in) collect (get-item (1+ depth))))
               (1 (let* ((n (take (number-in))) (bytes (make-array n :element-type '(unsigned-byte 8))))
                    (unless (= n (read-sequence bytes stream)) (error "Incomplete message."))
                    (sb-ext:octets-to-string bytes :external-format :utf-8)))
               (2 (number-in)))))
    (get-item 0)))

(defun request-control (request)
  "Send one bounded request to the running instance for this user."
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream :protocol 0)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect socket (control-path))
           (let ((stream (control-stream socket)))
             (send-message stream request)
             (receive-message stream (* 8 1024 1024))))
      (sb-bsd-sockets:socket-close socket))))

(defun serve-request (peer function)
  (unwind-protect
       (let* ((stream (control-stream peer))
              (reply (handler-case (funcall function (receive-message stream 16384))
                       (error (e) (list "error" (princ-to-string e))))))
         (send-message stream reply))
    (sb-bsd-sockets:socket-close peer)))

(defun call-with-control (handler body)
  "Keep slow clients off the input loop. Only the lock owner may replace a stale socket."
  (let* ((path (control-path))
         (listener (make-instance 'sb-bsd-sockets:local-socket :type :stream :protocol 0))
         (lock nil) (bound nil) (worker nil) (stop (sb-thread:make-semaphore)))
    (unwind-protect
         (progn
           (setf lock (sb-posix:open (concatenate 'string path ".lock")
                                     (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow) #o600))
           (handler-case (sb-posix:lockf lock sb-posix:f-tlock 0)
             (sb-posix:syscall-error () (error "Clef is running. Use clef client or another KEYWAY_INSTANCE.")))
           (when (probe-file path)
             (unless (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat path)))
               (error "Unexpected file at ~A" path))
             (sb-posix:unlink path))
           (sb-bsd-sockets:socket-bind listener path)
           (setf bound t)
           (sb-bsd-sockets:socket-listen listener 8)
           (setf worker
                 (sb-thread:make-thread
                  (lambda ()
                    (loop with fd = (sb-bsd-sockets:socket-file-descriptor listener)
                          until (sb-thread:try-semaphore stop)
                          when (sb-sys:wait-until-fd-usable fd :input .1 nil)
                            do (handler-case
                                   (sb-ext:with-timeout 2
                                     (serve-request (sb-bsd-sockets:socket-accept listener) handler))
                                 (sb-ext:timeout () nil)
                                 (error () nil))))
                  :name "Clef control"))
           (funcall body))
      (sb-thread:signal-semaphore stop)
      (when worker (sb-thread:join-thread worker :default nil))
      (sb-bsd-sockets:socket-close listener)
      (when bound (ignore-errors (sb-posix:unlink path)))
      (when lock (sb-posix:close lock)))))
