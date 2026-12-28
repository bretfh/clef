(in-package #:keyway)

;; All IOKit callbacks are delivered by the capture thread's CFRunLoop.
;; io_object_t is a 32-bit Mach port. CFTypeRef and callback contexts are pointers.
#+darwin
(eval-when (:load-toplevel :execute)
  (sb-alien:load-shared-object "/System/Library/Frameworks/IOKit.framework/IOKit"))

(macrolet ((foreign (name c-name result &rest args)
             (flet ((abi (type)
                      (case type (:ptr 'sb-alien:unsigned-long) (:u32 'sb-alien:unsigned-int)
                            (:bool 'sb-alien:unsigned-char) (:void 'sb-alien:void)
                            (:long 'sb-alien:long) (t type))))
               `(sb-alien:define-alien-routine (,c-name ,name) ,(abi result)
                  ,@(loop for a in args collect (list (gensym) (abi a)))))))
  (foreign matching "IOServiceMatching" :ptr sb-alien:c-string)
  (foreign services "IOServiceGetMatchingServices" :u32 :u32 :ptr (* sb-alien:unsigned-int))
  (foreign next-service "IOIteratorNext" :u32 :u32)
  (foreign registry-id "IORegistryEntryGetRegistryEntryID" :u32 :u32 (* sb-alien:unsigned-long-long))
  (foreign io-release "IOObjectRelease" :u32 :u32)
  (foreign hid-create "IOHIDDeviceCreate" :ptr :ptr :u32)
  (foreign hid-conforms "IOHIDDeviceConformsTo" :bool :ptr :u32 :u32)
  (foreign hid-property "IOHIDDeviceGetProperty" :ptr :ptr :ptr)
  (foreign hid-open "IOHIDDeviceOpen" :u32 :ptr :u32)
  (foreign hid-close "IOHIDDeviceClose" :u32 :ptr :u32)
  (foreign hid-schedule "IOHIDDeviceScheduleWithRunLoop" :void :ptr :ptr :ptr)
  (foreign hid-unschedule "IOHIDDeviceUnscheduleFromRunLoop" :void :ptr :ptr :ptr)
  (foreign hid-on-input "IOHIDDeviceRegisterInputValueCallback" :void :ptr :ptr :ptr)
  (foreign hid-on-remove "IOHIDDeviceRegisterRemovalCallback" :void :ptr :ptr :ptr)
  (foreign hid-elements "IOHIDDeviceCopyMatchingElements" :ptr :ptr :ptr :u32)
  (foreign hid-element-type "IOHIDElementGetType" :u32 :ptr)
  (foreign hid-current "IOHIDDeviceGetValue" :u32 :ptr :ptr (* sb-alien:unsigned-long))
  (foreign hid-element "IOHIDValueGetElement" :ptr :ptr)
  (foreign hid-integer "IOHIDValueGetIntegerValue" :long :ptr)
  (foreign hid-page "IOHIDElementGetUsagePage" :u32 :ptr)
  (foreign hid-usage "IOHIDElementGetUsage" :u32 :ptr)
  (foreign cf-string "CFStringCreateWithCString" :ptr :ptr sb-alien:c-string :u32)
  (foreign cf-string-type "CFStringGetTypeID" :ptr)
  (foreign cf-type "CFGetTypeID" :ptr :ptr)
  (foreign cf-bytes "CFStringGetCString" :bool :ptr :ptr :long :u32)
  (foreign cf-number-type "CFNumberGetTypeID" :ptr)
  (foreign cf-number "CFNumberGetValue" :bool :ptr :long (* sb-alien:long-long))
  (foreign cf-count "CFArrayGetCount" :long :ptr)
  (foreign cf-item "CFArrayGetValueAtIndex" :ptr :ptr :long)
  (foreign cf-retain "CFRetain" :ptr :ptr))

(defun hid-text (device key)
  (let ((name (cf-string 0 key #x08000100))) ; kCFStringEncodingUTF8
    (unless (zerop name)
      (unwind-protect
           (let ((value (hid-property device name))
                 (bytes (make-array 1024 :element-type '(unsigned-byte 8))))
             (when (and (plusp value) (= (cf-type value) (cf-string-type))
                        (sb-sys:with-pinned-objects (bytes)
                          (plusp (cf-bytes value (sb-sys:sap-int (sb-sys:vector-sap bytes))
                                           (length bytes) #x08000100))))
               (sb-ext:octets-to-string bytes :end (position 0 bytes) :external-format :utf-8)))
        (cf-release name)))))

(defun visit-keyboards (visitor)
  "Visit physical keyboard services without opening or seizing any of them."
  (sb-alien:with-alien ((iter sb-alien:unsigned-int 0)
                        (id sb-alien:unsigned-long-long 0))
    (let ((match (matching "IOHIDDevice")))
      (unless (and (plusp match) (zerop (services 0 match (sb-alien:addr iter))))
        (error "Cannot enumerate IOKit HID devices.")))
    (unwind-protect
         (loop for service = (next-service iter) while (plusp service) do
           (unwind-protect
                (let ((device (hid-create 0 service)))
                  (when (plusp device)
                    (unwind-protect
                         (when (and (plusp (hid-conforms device 1 6))
                                    ;; Do not seize a mouse or trackpad collection.
                                    (zerop (hid-conforms device 1 2))
                                    (zerop (hid-conforms device 13 5))
                                    (zerop (registry-id service (sb-alien:addr id))))
                           (let ((name (hid-text device "Product"))
                                 (transport (hid-text device "Transport")))
                             (when (physical-keyboard-p name transport)
                               (funcall visitor id name transport device))))
                      (cf-release device))))
             (io-release service)))
      (io-release iter))))

(defun hid-number (device key)
  (let ((name (cf-string 0 key #x08000100)))
    (unless (zerop name)
      (unwind-protect
           (let ((value (hid-property device name)))
             (sb-alien:with-alien ((n sb-alien:long-long 0))
               (when (and (plusp value) (= (cf-type value) (cf-number-type))
                          (plusp (cf-number value 4 (sb-alien:addr n)))) ; kCFNumberSInt64Type
                 n)))
        (cf-release name)))))

(defun mac-keyboards ()
  (let ((devices nil))
    (visit-keyboards
     (lambda (id name transport device)
       (let ((elements (hid-elements device 0 0)) (keys nil))
         (unless (zerop elements)
           (unwind-protect
                (loop for i below (cf-count elements) for e = (cf-item elements i)
                      when (and (= 7 (hid-page e)) (<= 1 (hid-element-type e) 4)) do
                        (let ((key (hid-key 7 (hid-usage e))))
                          (when (and key (keywordp key)) (pushnew key keys))))
             (cf-release elements)))
         (push (make-input-device :id id :ports (list id) :kind :keyboard
                                  :name name :transport transport :keys keys
                                  :vendor (hid-number device "VendorID")
                                  :product (hid-number device "ProductID"))
               devices))))
    (nreverse devices)))

(defun list-keyboards ()
  (visit-keyboards
   (lambda (id name transport device)
     (declare (ignore device))
     (format t "~&~D  ~A  ~S~%" id transport name))))

(defun require-idle-keyboard (device)
  (let ((elements (hid-elements device 0 0)) (checked 0))
    (when (zerop elements) (error "Cannot inspect keyboard elements."))
    (unwind-protect
         (sb-alien:with-alien ((current sb-alien:unsigned-long 0))
           (loop for i below (cf-count elements) for element = (cf-item elements i)
                 when (and (= 7 (hid-page element)) (<= 1 (hid-element-type element) 4)
                           (<= 4 (hid-usage element) #xe7)) do
                   (unless (and (zerop (hid-current device element (sb-alien:addr current)))
                                (plusp current))
                     (error "Cannot verify keyboard state."))
                   (incf checked)
                   (unless (zerop (hid-integer current))
                     (error "Release all physical keys before starting Clef.")))
           (when (zerop checked) (error "No keyboard elements.")))
      (cf-release elements))))

(defvar *hid-engine*)
(defvar *hid-output*)
(defvar *hid-stop*)

(sb-alien:define-alien-callable capture-value sb-alien:void
    ((id sb-alien:unsigned-long) (result sb-alien:unsigned-int)
     (sender sb-alien:unsigned-long) (value sb-alien:unsigned-long))
  ;; Never unwind a Lisp error through CoreFoundation.
  (unless *hid-stop*
    (handler-case
        (progn
          (unless (and (zerop result) (plusp value) (plusp sender))
            (error "IOHID input failure ~X on keyboard ~D." result id))
          (let ((element (hid-element value)))
            (when (zerop element) (error "Missing HID element."))
            (multiple-value-bind (events stop)
                (hid-edge *hid-engine* (now-ms) id (hid-page element)
                          (hid-usage element) (hid-integer value))
              (when stop (setf *hid-stop* t))
              (bridge-output *hid-output* events))))
      (error (e) (setf *hid-stop* e)))))

(sb-alien:define-alien-callable capture-removal sb-alien:void
    ((id sb-alien:unsigned-long) (result sb-alien:unsigned-int) (sender sb-alien:unsigned-long))
  (unless *hid-stop* (setf *hid-stop* (list :removed id result sender))))

(defun capture-loop (session mode)
  (let ((ping (now-ms)))
    (when session
      (sb-thread:with-mutex ((session-lock session)) (setf (session-state session) :running)))
    (format t "~&Clef HID active. Both Shifts + Escape on one keyboard stops it.~%")
    (loop until *hid-stop* do
      (when (and session (not (session-turn session))) (return))
      (let* ((now (now-ms)) (deadline (next-deadline *hid-engine*))
             (ms (if deadline (max 0 (min 50 (- deadline now))) 50)))
        (when (>= now ping)
          (bridge-frame *hid-output* 0 0 0)
          (setf ping (+ now 250)))
        (cf-turn mode (/ ms 1000d0) 1))
      (unless *hid-stop*
        (bridge-output *hid-output* (advance *hid-engine* (now-ms)))
        (unless session (retry-reload *hid-engine*))))
    (when (consp *hid-stop*)
      (error "Keyboard ~D disconnected (IOKit ~X). List devices again."
             (second *hid-stop*) (third *hid-stop*)))
    (when (typep *hid-stop* 'error) (error *hid-stop*))))

(defun capture-keyboards (session ids)
  (let ((loop (cf-current))
        (mode (sb-sys:sap-ref-64 (sb-sys:int-sap
                                   (sb-sys:find-foreign-symbol-address "kCFRunLoopDefaultMode")) 0))
        (input (sb-sys:sap-int (sb-alien:alien-sap
                                (sb-alien:alien-callable-function 'capture-value))))
        (remove-fn (sb-sys:sap-int (sb-alien:alien-sap
                                    (sb-alien:alien-callable-function 'capture-removal))))
        (selected nil) (opened nil) (scheduled nil))
    (unwind-protect
         (progn
           (visit-keyboards
            (lambda (id name transport device)
              (declare (ignore name transport))
              (when (member id ids) (push (cons id (cf-retain device)) selected))))
           (unless (= (length selected) (length ids))
             (error "Keyboard ID missing or excluded. Run clef devices again."))
           (dolist (pair selected)
             (let ((device (cdr pair)))
               (bridge-frame *hid-output* 0 0 0)
               (let ((rc (hid-open device 1))) ; kIOHIDOptionsTypeSeizeDevice
                 (unless (zerop rc)
                   (error "Cannot seize keyboard ~D (~X). Check Input Monitoring and other remappers."
                          (car pair) rc)))
               (push device opened)
               (require-idle-keyboard device)
               (hid-on-input device input (car pair))
               (hid-on-remove device remove-fn (car pair))
               (hid-schedule device loop mode)
               (push device scheduled)))
           (capture-loop session mode))
      (setf *hid-stop* t)
      (dolist (device scheduled) (hid-unschedule device loop mode))
      (dolist (device opened) (hid-close device 1))
      (dolist (pair selected) (cf-release (cdr pair)))
      (ignore-errors (bridge-output *hid-output* (release-all *hid-engine*))))))

(defun with-virtual-hid (function)
  (when (zerop (sb-posix:geteuid)) (error "Run the Lisp client as your normal account."))
  (call-with-bridge function "/usr/bin/sudo" '("-n" "--" "/Library/Keyway/keyway-vhid")))

(defun probe-driverkit ()
  "Check service readiness without opening a keyboard or posting a press."
  (with-virtual-hid (lambda (child) (bridge-frame child 0 0 0)))
  (format t "~&Karabiner keyboard and pointer ready. No input devices opened.~%"))

(defun run-driverkit (path devices session watch)
  (when watch (error "Registry IDs are valid for one connection. Omit --watch."))
  (let ((ids (mapcar (lambda (value)
                       (etypecase value (integer value) (string (parse-integer value))))
                     (if (listp devices) devices (list devices))))
        (*hid-engine* (if session (session-engine session)
                          (make-engine (load-config path :driverkit) :driverkit)))
        (*hid-stop* nil))
    (unless (and ids (every #'plusp ids) (= (length ids) (length (remove-duplicates ids))))
      (error "Supply distinct keyboard IDs from clef devices."))
    (with-virtual-hid
     (lambda (child)
       (let ((*hid-output* child)) (capture-keyboards session ids))))))
