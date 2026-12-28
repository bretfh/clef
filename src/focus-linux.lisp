(in-package #:keyway)

;; A dedicated Wayland connection subscribes only to the read side of
;; zwlr_foreign_toplevel_manager_v1 v1. No toolkit, command or polling
;; subprocess. Object 1 is wl_display, 2 the registry, 3/5 syncs and 4
;; the manager. Window handles are server-allocated IDs.
(defparameter +manager+ "zwlr_foreign_toplevel_manager_v1")
(defstruct toplevel app active)

(defun wl-word (bytes offset)
  (loop for i below 4 sum (ash (aref bytes (+ offset i)) (* 8 i))))

(defun wl-string (bytes offset)
  (let ((n (wl-word bytes offset)))
    (unless (<= 1 n (- (length bytes) offset 4)) (error "Bad Wayland string."))
    (sb-ext:octets-to-string bytes :start (+ offset 4) :end (+ offset 3 n) :external-format :utf-8)))

(defun wl-send (stream id opcode &rest args)
  (let ((body (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((word (n)
             (dotimes (i 4) (vector-push-extend (ldb (byte 8 (* 8 i)) n) body))))
      (dolist (arg args)
        (etypecase arg
          (integer (word arg))
          (string
           (word (1+ (length arg)))
           (loop for ch across arg do (vector-push-extend (char-code ch) body))
           (vector-push-extend 0 body)
           (loop until (zerop (mod (length body) 4)) do (vector-push-extend 0 body)))))
      (let ((size (length body)))
        (word id) (word (logior opcode (ash (+ 8 size) 16)))
        (write-sequence body stream :start size)
        (write-sequence body stream :end size)
        (finish-output stream)))))

(defun wl-read (stream)
  (flet ((take (n)
           (let ((bytes (make-array n :element-type '(unsigned-byte 8))))
             (unless (= n (read-sequence bytes stream)) (error "Wayland disconnected."))
             bytes)))
    (let* ((header (take 8)) (word (wl-word header 4)))
      (values (wl-word header 0) (logand word #xffff) (take (- (ash word -16) 8))))))

(defun call-with-wayland-focus (function)
  (let* ((display (or (uiop:getenv "WAYLAND_DISPLAY") "wayland-0"))
         (path (if (uiop:absolute-pathname-p display) display
                   (format nil "~A/~A" (or (uiop:getenv "XDG_RUNTIME_DIR")
                                           (error "No Wayland runtime directory.")) display)))
         (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream :protocol 0))
         (handles (make-hash-table)) (active nil) (manager nil) (stream nil))
    (labels ((receive ()
               (multiple-value-bind (id op data) (wl-read stream)
                 (let ((window (gethash id handles)))
                   (cond
                     ((and (= id 1) (zerop op)) (error "Wayland protocol error."))
                     ((= id 2)
                      (cond ((and (zerop op) (not manager) (equal +manager+ (wl-string data 4)))
                             (setf manager (wl-word data 0))
                             (wl-send stream 2 0 manager +manager+ 1 4))
                            ((and (= op 1) (eql manager (wl-word data 0)))
                             (error "Wayland focus manager removed."))))
                     ((= id 4)
                      (unless (zerop op) (error "Wayland focus manager stopped."))
                      (setf (gethash (wl-word data 0) handles) (make-toplevel)))
                     (window
                      (case op
                        (1 (setf (toplevel-app window) (wl-string data 0)))
                        (4 (setf (toplevel-active window)
                                 (loop for i from 4 to (wl-word data 0) by 4
                                       thereis (= 2 (wl-word data i)))))
                        (5 (cond ((toplevel-active window) (setf active window))
                                 ((eq window active) (setf active nil))))
                        (6 (when (eq window active) (setf active nil))
                           (remhash id handles)
                           (wl-send stream id 7)))))) id))
             (sync (id)
               (wl-send stream 1 0 id)
               (loop until (= id (receive))))
             (sample ()
               (loop repeat 512 while (listen stream) do (receive))
               (when (and (not (listen stream))
                          (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor socket)
                                                       :input 0 nil))
                 (receive))
               (when active (toplevel-app active))))
      (unwind-protect
           (progn
             (sb-bsd-sockets:socket-connect socket path)
             (setf stream (sb-bsd-sockets:socket-make-stream socket :input t :output t
                            :element-type '(unsigned-byte 8) :buffering :full :timeout 1))
             (wl-send stream 1 1 2)
             (sync 3)
             (unless manager (error "Wayland compositor lacks ~A." +manager+))
             (sync 5)
             (funcall function #'sample))
        (sb-bsd-sockets:socket-close socket)))))

(defun call-with-platform-focus (function)
  (call-with-wayland-focus function))
