;;;; Connect the Miser client to the user's running SBCL remapper.
(in-package #:keyway)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (or (find-package :miser-concurrency)
              (ignore-errors (require "miser-concurrency")
                             (find-package :miser-concurrency)))
    ;; LGE can save through an in-memory VM without a sibling modules/ directory.
    (require "miser-concurrency"
             (merge-pathnames "miser/modules/miser-concurrency.tape"
               (uiop:ensure-directory-pathname
                (or (uiop:getenv "LGE_MISER_BUILD")
                    (merge-pathnames "output/miser-cl/"
                      (uiop:ensure-directory-pathname (uiop:getenv "LGE_ROOT")))))))))

(defun control-directory ()
  (format nil "/tmp/keyway-~D" (cffi:foreign-funcall "geteuid" :unsigned-int)))

(defun peer-uid (fd)
  #+darwin
  (cffi:with-foreign-objects ((uid :uint32) (gid :uint32))
    (when (zerop (cffi:foreign-funcall "getpeereid" :int fd :pointer uid :pointer gid :int))
      (cffi:mem-ref uid :uint32)))
  #+linux
  ;; SO_PEERCRED returns a struct ucred containing pid, uid and gid.
  (cffi:with-foreign-objects ((credentials :uint32 3) (size :uint32))
    (setf (cffi:mem-ref size :uint32) 12)
    (when (and (zerop (cffi:foreign-funcall "getsockopt" :int fd :int 1 :int 17
                                            :pointer credentials :pointer size :int))
               (= 12 (cffi:mem-ref size :uint32)))
      (cffi:mem-aref credentials :uint32 1))))

(defun connect-remapper (fd)
  ;; Darwin's sockaddr_un begins with sun_len and sun_family. Linux uses sa_family_t.
  (let* ((path (control-path))
         (capacity #+darwin 104 #+linux 108)
         (size (+ 3 (length (babel:string-to-octets path :encoding :utf-8)))))
    (when (> size (+ 2 capacity)) (error "Clef socket path is too long."))
    (cffi:with-foreign-object (address :uint8 size)
      #+darwin (setf (cffi:mem-aref address :uint8 0) size
                     (cffi:mem-aref address :uint8 1) 1)
      #+linux (setf (cffi:mem-ref address :uint16) 1)
      (cffi:lisp-string-to-foreign path (cffi:inc-pointer address 2) (- size 2) :encoding :utf-8)
      (unless (zerop (cffi:foreign-funcall "connect" :int fd :pointer address :uint size :int))
        (error "Waiting for a running Clef session."))))
  (unless (eql (peer-uid fd) (cffi:foreign-funcall "geteuid" :unsigned-int))
    (error "Unable to verify the Clef remapper's owner.")))

(defun request-control (request)
  (let ((fd (cffi:foreign-funcall "socket" :int 1 :int #+linux #x80001 #+darwin 1 :int 0 :int)))
    (when (minusp fd) (error "Cannot open the Clef control socket."))
    (unwind-protect
         (progn
           ;; One-second SO_RCVTIMEO and SO_SNDTIMEO on the 64-bit targets.
           (cffi:with-foreign-object (timeout :long 2)
             (setf (cffi:mem-aref timeout :long 0) 1
                   (cffi:mem-aref timeout :long 1) 0)
             (dolist (option '#+linux (20 21) #+darwin (#x1006 #x1005))
               (unless (zerop (cffi:foreign-funcall "setsockopt" :int fd :int #+linux 1 #+darwin #xffff
                                                     :int option :pointer timeout :uint 16 :int))
                 (error "Could not set the Clef connection timeout."))))
           (connect-remapper fd)
           (with-open-stream (stream (miser-sys:make-fd-stream
                                      fd :direction :io :element-type '(unsigned-byte 8)
                                      :duplex t :auto-close nil))
             (send-message stream request)
             (receive-message stream (* 8 1024 1024))))
      (cffi:foreign-funcall "close" :int fd :int))))

#+darwin
(defun mac-keyboards ()
  (loop with names = (key-names)
        for (registry-id name transport vendor product keys) in (request-control '("keyboards"))
        for id = (parse-integer registry-id)
        collect (make-input-device :id id :ports (list id) :kind :keyboard
                                   :name name :transport transport :vendor vendor :product product
                                   :keys (loop for key in keys
                                               for known = (find key names :test #'string=)
                                               when known collect known))))
