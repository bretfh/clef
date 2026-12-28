(in-package #:keyway)

;; A device describes the available input, never an open handle. PORTS lists
;; event sources usable for simulation, in preference order.
(defstruct input-device id name transport vendor product kind keys ports)

(defun transport-name (bus)
  (case bus (3 "USB") (5 "Bluetooth") (17 "PS/2") (24 "I2C") (otherwise "Input")))

(defun bitmap (text)
  ;; Linux prints unsigned longs, most significant word first. Interior
  ;; zeros are unpadded. Concatenating the hex strings loses key positions.
  (loop with n = 0 for word in (uiop:split-string text :separator '(#\Space))
        unless (equal word "") do (setf n (+ (ash n 64) (parse-integer word :radix 16)))
        finally (return n)))

(defun linux-interface (lines)
  (flet ((field (prefix)
           (let ((line (find-if (lambda (line) (uiop:string-prefix-p prefix line)) lines)))
             (when line (subseq line (length prefix))))))
    (let* ((ids (uiop:split-string (or (field "I: ") "")))
           (name (string-trim "\" " (or (field "N: Name=") "")))
           (phys (or (field "P: Phys=") ""))
           (event (find-if (lambda (s) (uiop:string-prefix-p "event" s))
                           (uiop:split-string (or (field "H: Handlers=") ""))))
           (bits (bitmap (or (field "B: KEY=") "")))
           (mouse (and (logbitp +mouse-base+ bits) (field "B: REL=")))
           (kind (cond (mouse :mouse)
                       ((or (and (logbitp 30 bits) (logbitp 44 bits) (logbitp 57 bits))
                            (and (logbitp 79 bits) (logbitp 82 bits))
                            (loop for i from 59 to 68 count (logbitp i bits) into n
                                  finally (return (>= n 4)))) :keyboard))))
      (when (and kind event (plusp (length name))
                 (not (some (lambda (s) (search s name :test #'char-equal))
                            '("Clef keyboard" "Clef pointer" "Keyway " "Bindlebug " "Virtual Keyboard"))))
        (flet ((id (tag)
                 (let ((word (find-if (lambda (s) (uiop:string-prefix-p tag s)) ids)))
                   (when word (parse-integer word :start (length tag) :radix 16)))))
          (let* ((port (concatenate 'string "/dev/input/" event))
                 (vendor (id "Vendor=")) (product (id "Product=")) (bus (id "Bus="))
                 (root (if (and (eql 3 bus) (search "/input" phys))
                           (subseq phys 0 (search "/input" phys)) phys)))
            (make-input-device
             :id (list bus vendor product (if (plusp (length root)) root port))
             :vendor vendor :product product :transport (transport-name bus)
             :name (if (uiop:string-prefix-p "Keychron Keychron " name) (subseq name 9) name)
             :kind kind :ports (list port)
             :keys (loop for (key code) in *codes*
                         when (and (logbitp code bits) (eq (mouse-code-p code) (eq kind :mouse)))
                           collect key))))))))

(defun read-linux-devices (stream)
  (let ((devices nil))
    (loop for lines = (loop for line = (read-line stream nil)
                            while (and line (plusp (length line))) collect line)
          for part = (and lines (ignore-errors (linux-interface lines)))
          when part do
            (let ((match (find (input-device-id part) devices :test #'equal :key #'input-device-id)))
              (cond
                ((null match) (push part devices))
                ((eq (input-device-kind part) (input-device-kind match))
                 (setf (input-device-ports match) (append (input-device-ports match) (input-device-ports part))
                       (input-device-keys match) (union (input-device-keys match) (input-device-keys part))))
                ;; A gaming mouse can also report a complete set of keyboard
                ;; usages. Keep its pointer interface as the primary source.
                ((and (eq (input-device-kind part) :mouse)
                      (search "mouse" (input-device-name part) :test #'char-equal))
                 (setf devices (substitute part match devices)))
                ((and (eq (input-device-kind part) :keyboard)
                      (not (search "mouse" (input-device-name match) :test #'char-equal)))
                 (setf devices (substitute part match devices)))))
          while (peek-char nil stream nil))
    (stable-sort (nreverse devices) (lambda (a b) (and (eq a :keyboard) (eq b :mouse)))
                 :key #'input-device-kind)))

(defun input-devices ()
  "Enumerate connected devices without opening an input stream."
  #+linux (with-open-file (in "/proc/bus/input/devices") (read-linux-devices in))
  #+darwin (mac-keyboards)
  #-(or linux darwin) nil)
