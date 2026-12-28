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

(defun control-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
    :element-type '(unsigned-byte 8) :buffering :full :timeout 1))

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
