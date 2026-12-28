(in-package #:keyway)

;; Linux asm-generic ioctl ABI, 64-bit time_t. No helper process or C build.
(sb-alien:define-alien-routine ("ioctl" %ioctl) sb-alien:int
  (fd sb-alien:int) (request sb-alien:unsigned-long) (arg sb-alien:unsigned-long))

(defun ioctl! (fd request &optional (arg 0))
  (let ((n (%ioctl fd request arg)))
    (if (minusp n) (sb-posix:syscall-error 'ioctl) n)))

(defun octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun ioctl-buffer (fd request buffer)
  (sb-sys:with-pinned-objects (buffer)
    (ioctl! fd request (sb-sys:sap-int (sb-sys:vector-sap buffer))))
  buffer)

(defun capability-p (bits n)
  (logbitp (mod n 8) (aref bits (floor n 8))))

(defun check-device (fd)
  (let* ((name (ioctl-buffer fd #x81004506 (octets 256))) ; EVIOCGNAME
         (types (ioctl-buffer fd #x80044520 (octets 4))) ; EVIOCGBIT(0)
         (keys (ioctl-buffer fd #x80604521 (octets 96))))
    (when (or (equalp (subseq name 0 6) #(75 101 121 119 97 121))
              (some (lambda (n) (capability-p types n)) '(3 5))
              (not (capability-p types 1)))
      (error "Select a physical keyboard or a relative mouse."))
    (cond ((capability-p types 2)
           (let ((axes (ioctl-buffer fd #x80044522 (octets 4))))
             (unless (and (capability-p axes 0) (capability-p axes 1)
                          (capability-p keys +mouse-base+)
                          (loop for n below 768 never (and (capability-p keys n)
                                                           (not (mouse-code-p n)))))
               (error "Unsupported mouse or mixed event interface.")))
           (values keys :mouse))
          ((loop for n from 1 to 88 thereis (capability-p keys n))
           (values keys :keyboard))
          (t (error "No keyboard or mouse buttons found.")))))

(defun create-keyboard (fd keys &optional (name "Clef keyboard"))
  (let ((setup (octets 92)))
    (setf (aref setup 0) 6 (aref setup 2) 1 (aref setup 4) 1)
    (replace setup (map 'vector #'char-code name) :start1 8)
    (ioctl! fd #x40045564 1) ; UI_SET_EVBIT EV_KEY
    (loop for n from 1 below 768
          when (and (not (mouse-code-p n)) (or (capability-p keys n) (find n *codes* :key (function second))))
            do (ioctl! fd #x40045565 n))
    (ioctl-buffer fd #x405c5503 setup)
    (ioctl! fd #x5501)))

(defun linux-packet (event)
  ;; Each 24-byte input_event is followed by a zero SYN_REPORT.
  (destructuring-bind (ms type key) event
    (declare (ignore ms))
    (let ((packet (octets 48))
          (code (if (integerp key) key (native-code key :linux))))
      (setf (aref packet 16) 1
            (aref packet 18) (ldb (byte 8 0) code)
            (aref packet 19) (ash code -8)
            (aref packet 20) (ecase type (:release 0) (:press 1) (:repeat 2)))
      packet)))

(defun create-pointer (fd &optional (name "Clef pointer"))
  (let ((setup (octets 92)))
    (setf (aref setup 0) 6 (aref setup 2) 1 (aref setup 4) 2)
    (replace setup (map 'vector #'char-code name) :start1 8)
    (ioctl! fd #x40045564 1)
    (ioctl! fd #x40045564 2)
    (dolist (key *mouse-buttons*) (ioctl! fd #x40045565 (native-code key :linux)))
    (dolist (axis '(0 1 6 8)) (ioctl! fd #x40045566 axis))
    (ioctl-buffer fd #x405c5503 setup)
    (ioctl! fd #x5501)))

(defun relative-packet (type delta)
  (let ((bytes (octets 72)))
    (loop for axis in (ecase type (:move '(0 1)) (:scroll '(6 8)))
          for amount in delta for offset from 16 by 24 do
            (setf (aref bytes offset) 2 (aref bytes (+ offset 2)) axis)
            (dotimes (n 4)
              (setf (aref bytes (+ offset 4 n)) (ldb (byte 8 (* 8 n)) amount))))
    bytes))

(defun linux-write (fd events &optional pointer)
  (dolist (event events)
    (let* ((relative (member (second event) '(:move :scroll)))
           (target (if (or relative (member (third event) *mouse-buttons*))
                       (or pointer (error "No pointer output.")) fd))
           (packet (if relative (relative-packet (second event) (third event)) (linux-packet event))))
      (sb-sys:with-pinned-objects (packet)
        (unless (= (length packet) (sb-posix:write target (sb-sys:vector-sap packet) (length packet)))
          (error "Short uinput write."))))))

(defun linux-event (engine buffer ms &optional device)
  (let ((type (aref buffer 16)) (code (+ (aref buffer 18) (ash (aref buffer 19) 8))))
    (cond ((and (zerop type) (= code 3)) (error "Input overrun. Releasing device."))
          ((= type 1)
           (let ((key (decode-key code :linux)))
             ;; The escape chord uses raw state even if a gesture consumed Shift.
             (when (and (eq key :escape) (= 1 (aref buffer 20))
                        (input-down-p engine :left-shift device)
                        (input-down-p engine :right-shift device))
               (throw 'stop nil))
             (feed engine ms (ecase (aref buffer 20) (0 :release) (1 :press) (2 :repeat))
                   key device))))))

(sb-alien:define-alien-routine ("poll" %poll) sb-alien:int
  (fds sb-alien:system-area-pointer) (count sb-alien:unsigned-long) (timeout sb-alien:int))

(defstruct board path fd keys kind (x 0) (y 0) (horizontal 0) (vertical 0))

(defun board-event (engine board buffer)
  ;; Preserve the two axes of a motion together until SYN_REPORT. Use legacy
  ;; wheel counts only, since high-resolution mice may also send those deltas.
  (let ((kind (aref buffer 16)) (code (aref buffer 18)) (ms (now-ms)))
    (cond ((not (eq (board-kind board) :mouse))
           (linux-event engine buffer ms (board-path board)))
          ((= kind 2)
           (let ((value (sb-sys:with-pinned-objects (buffer)
                          (sb-sys:signed-sap-ref-32 (sb-sys:vector-sap buffer) 20))))
             (case code
               (0 (incf (board-x board) value)) (1 (incf (board-y board) value))
               (6 (incf (board-horizontal board) value)) (8 (incf (board-vertical board) value))))
           nil)
          ((and (zerop kind) (zerop code))
           (let ((x (shiftf (board-x board) 0)) (y (shiftf (board-y board) 0))
                 (h (shiftf (board-horizontal board) 0)) (v (shiftf (board-vertical board) 0)))
             (append (unless (= 0 x y) (list (list ms :move (list x y))))
                     (unless (= 0 h v) (list (list ms :scroll (list h v)))))))
          (t (linux-event engine buffer ms (board-path board))))))

(defun open-board (path)
  (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
    (handler-case (multiple-value-bind (keys kind) (check-device fd)
                    (make-board :fd fd :path path :keys keys :kind kind))
      (error (e) (sb-posix:close fd) (error e)))))

(defun close-board (board)
  (when (board-fd board)
    (ignore-errors (ioctl! (board-fd board) #x40044590 0))
    (sb-posix:close (shiftf (board-fd board) nil))))

(defun grab-board (board)
  (let ((fd (board-fd board)) (buffer (octets 24)))
    ;; The Enter release that launched us may be waiting in this ungrabbed fd.
    ;; Ignore stale records, but refuse a continuously busy or held device.
    (loop repeat 256 while (sb-sys:wait-until-fd-usable fd :input 0 nil)
          do (sb-sys:with-pinned-objects (buffer)
               (unless (= 24 (sb-posix:read fd (sb-sys:vector-sap buffer) 24))
                 (error "Device disconnected before grab."))))
    (when (or (some #'plusp (ioctl-buffer fd #x80604518 (octets 96)))
              (sb-sys:wait-until-fd-usable fd :input 0 nil))
      (error "Keyboard busy. Start with all keys up."))
    (ioctl! fd #x40044590 1)))

(defun reconnect (board)
  ;; Retry only explicitly named paths. A new device must pass the same checks.
  (let ((new nil))
    (unwind-protect
         (handler-case
             (progn
               (setf new (open-board (board-path board)))
               (unless (and (eq (board-kind new) (board-kind board))
                            (equalp (board-keys new) (board-keys board)))
                 (error "Device capabilities changed."))
               (grab-board new)
               (setf (board-x board) 0 (board-y board) 0
                     (board-horizontal board) 0 (board-vertical board) 0
                     (board-fd board) (shiftf (board-fd new) nil)))
           (error () nil))
      (when new (close-board new)))))

(defun linux-loop (engine in out &key pointer session watch)
  (let* ((boards (if (integerp in) (list (make-board :fd in)) in))
         (fds (octets (* 8 (length boards)))) (buffer (octets 24))
         (retry 0))
    (labels ((send (events) (linux-write out events pointer))
             (unplug (board)
               (send (release-device engine (board-path board)))
               (close-board board))
             (read-board (board)
               (sb-sys:with-pinned-objects (buffer)
                 (sb-posix:read (board-fd board) (sb-sys:vector-sap buffer) 24))))
      (loop
        (if session (unless (session-turn session) (return)) (retry-reload engine))
        (when (and watch (>= (now-ms) retry))
          (setf retry (+ 500 (now-ms)))
          (dolist (b boards) (unless (board-fd b) (reconnect b))))
        (let* ((now (now-ms)) (due (next-deadline engine))
               (wait (min (if session 25 1000) (if watch (max 0 (- retry now)) 1000)
                          (if due (max 0 (- due now)) 1000))))
          (sb-sys:with-pinned-objects (fds)
            (let ((ptr (sb-sys:vector-sap fds)))
              (loop for board in boards for i from 0 by 8 do
                (setf (sb-sys:signed-sap-ref-32 ptr i) (or (board-fd board) -1)
                      (sb-sys:sap-ref-32 ptr (+ i 4)) 1))
              (when (minusp (%poll ptr (length boards) wait))
                (unless (= (sb-alien:get-errno) sb-posix:eintr) (sb-posix:syscall-error 'poll))
                (fill fds 0)))))
        (send (advance engine (now-ms)))
        (loop for board in boards for offset from 6 by 8
              when (plusp (aref fds offset)) do
                (let ((size
                        (handler-case (read-board board)
                          (sb-posix:syscall-error (e)
                            (cond ((= sb-posix:eagain (sb-posix:syscall-errno e)) nil)
                                  ((and (or watch (cdr boards))
                                        (= sb-posix:enodev (sb-posix:syscall-errno e))) 0)
                                  (t (error e)))))))
                  (cond ((null size))
                        ((= 24 size) (send (board-event engine board buffer)))
                        ((and (zerop size) (or watch (cdr boards))) (unplug board))
                        (t (error "Input device disconnected.")))))
        (unless (or watch (some (lambda (b) (and (board-fd b) (not (eq :mouse (board-kind b))))) boards))
          (return))))))

(defun run-native (path device session watch)
  "Remap explicitly named keyboards. WATCH retries those paths on disconnect."
  #-(and 64-bit little-endian) (error "64-bit little-endian Linux required.")
  (let* ((paths (if (listp device) device (list device)))
         (engine (if session (session-engine session) (make-engine (load-config path :linux) :linux)))
         (boards nil) (out nil) (pointer nil) (keys (octets 96)))
    (unless (and paths (= (length paths) (length (remove-duplicates paths :test #'equal))))
      (error "Provide distinct keyboard event paths."))
    (unwind-protect
         (progn
           (dolist (path paths)
             (let ((board (open-board path)))
               (push board boards)
               (map-into keys #'logior keys (board-keys board))))
           (unless (find :keyboard boards :key #'board-kind)
             (error "Include a keyboard for the emergency stop."))
           (setf out (sb-posix:open "/dev/uinput" sb-posix:o-wronly)
                 pointer (sb-posix:open "/dev/uinput" sb-posix:o-wronly))
           (create-keyboard out keys)
           (create-pointer pointer)
           (format t "~&Starting Clef. Both Shifts + Escape stops it.~%")
           (sleep 1)
           (dolist (board boards) (grab-board board))
           (when session
             (sb-thread:with-mutex ((session-lock session)) (setf (session-state session) :running)))
           (catch 'stop (linux-loop engine boards out :pointer pointer :session session :watch watch)))
      (mapc #'close-board boards)
      (when out
        (ignore-errors (linux-write out (release-all engine) pointer))
        (sb-posix:close out))
      (when pointer (sb-posix:close pointer)))))
