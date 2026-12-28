(in-package #:keyway)

;; Use only the two inherited pipes. A reply acknowledges admission to the
;; service client's queue, not delivery by the macOS window server.
(defun bridge-reply (process expected timeout)
  (let* ((stream (sb-ext:process-output process))
         (fd (sb-sys:fd-stream-fd stream)))
    (unless (and (sb-sys:wait-until-fd-usable fd :input timeout nil)
                 (eql expected (read-char stream nil nil)))
      (error "Virtual HID helper unavailable. Check sudo authorization, driver and daemon."))))

(defun bridge-frame (process op a b)
  (let ((frame (make-array 6 :element-type '(unsigned-byte 8)
                           :initial-contents (list 75 op (ldb (byte 8 8) a) (ldb (byte 8 0) a)
                                                   (ldb (byte 8 8) b) (ldb (byte 8 0) b)))))
    (sb-sys:with-pinned-objects (frame)
      (unless (= 6 (sb-posix:write (sb-sys:fd-stream-fd (sb-ext:process-input process))
                                   (sb-sys:vector-sap frame) 6))
        (error "Short virtual HID write.")))
    (bridge-reply process #\+ .5)))

(defun bridge-output (process events)
  (loop for (ms type key) in events do
    (ecase type
      (:repeat nil) ; macOS derives repeat from the pressed HID report
      ((:press :release)
       (let ((code (if (integerp key) key (native-code key :driverkit))))
         (bridge-frame process (if (eq type :press) 1 2) (ash code -16) (logand code #xffff))))
      ((:move :scroll)
       ;; The report holds signed bytes. Never wrap large motion into the
       ;; opposite direction or repeat a motion when a button changes.
       (destructuring-bind (x y) key
         (loop until (= 0 x y)
               for dx = (max -127 (min x 127)) for dy = (max -127 (min y 127))
               do (bridge-frame process (if (eq type :move) 3 4) dx dy)
                  (decf x dx) (decf y dy)))))))

(defun call-with-bridge (function program arguments &optional (diagnostics t))
  (let ((child (sb-ext:run-program program arguments :input :stream :output :stream
                                   :external-format :latin-1 :error diagnostics
                                   :wait nil :search nil)))
    (unwind-protect
         (progn (bridge-reply child #\K 8)
                (funcall function child))
      ;; Closing stdin also resets reports if an extension failed mid-gesture.
      (ignore-errors (close (sb-ext:process-input child)))
      (loop repeat 100 while (sb-ext:process-alive-p child) do (sleep .01))
      (sb-ext:process-close child))))

(defun hid-edge (engine time device page usage value)
  "Process a keyboard element update. Return output edges and an emergency stop flag."
  (when (and (= page 7) (<= 1 usage 3) (plusp value))
    (error "HID keyboard error or rollover on device ~D." device))
  (let ((key (hid-key page usage)))
    (when key
      (if (and (not (zerop value)) (eq key :escape)
               (input-down-p engine :left-shift device)
               (input-down-p engine :right-shift device))
          (values nil t)
          (feed engine time (if (zerop value) :release :press) key device)))))

(defun physical-keyboard-p (name transport)
  (and name (plusp (length name))
       (member transport '("USB" "Bluetooth" "Bluetooth Low Energy" "SPI" "I2C" "ADB")
               :test #'equalp)
       (not (some (lambda (blocked) (search blocked name :test #'char-equal))
                  '("karabiner" "virtual" "keyway" "sidecar" "universal control")))))
