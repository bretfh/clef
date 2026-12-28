(in-package #:keyway)

;; 64-bit Quartz and CoreFoundation. Keep all callbacks on the run-loop thread.
;; Route flagsChanged edges for both sides. Caps lock and Fn remain native.
#+darwin
(eval-when (:load-toplevel :execute)
  (dolist (name '("CoreFoundation" "CoreGraphics"))
    (sb-alien:load-shared-object
     (format nil "/System/Library/Frameworks/~A.framework/~A" name name))))

(macrolet ((foreign (name c-name result &rest args)
             `(sb-alien:define-alien-routine (,c-name ,name) ,result
                ,@(loop for arg in args collect (list (gensym) arg)))))
  (foreign tap-create "CGEventTapCreate" sb-alien:unsigned-long sb-alien:unsigned-int sb-alien:unsigned-int sb-alien:unsigned-int
           sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign tap-enabled "CGEventTapIsEnabled" sb-alien:unsigned-char sb-alien:unsigned-long)
  (foreign event-field "CGEventGetIntegerValueField" sb-alien:long sb-alien:unsigned-long sb-alien:unsigned-int)
  (foreign set-field "CGEventSetIntegerValueField" sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-int sb-alien:long)
  (foreign event-flags "CGEventGetFlags" sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign set-flags "CGEventSetFlags" sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign post-key "CGEventPost" sb-alien:void sb-alien:unsigned-int sb-alien:unsigned-long)
  (foreign post-at-tap "CGEventTapPostEvent" sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign create-key "CGEventCreateKeyboardEvent" sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:unsigned-short sb-alien:unsigned-char)
  (foreign cf-source "CFMachPortCreateRunLoopSource" sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:long)
  (foreign cf-current "CFRunLoopGetCurrent" sb-alien:unsigned-long)
  (foreign cf-add "CFRunLoopAddSource" sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign cf-remove "CFRunLoopRemoveSource" sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:unsigned-long)
  (foreign cf-turn "CFRunLoopRunInMode" sb-alien:int sb-alien:unsigned-long double-float sb-alien:unsigned-char)
  (foreign cf-release "CFRelease" sb-alien:void sb-alien:unsigned-long))

(defvar *session*)
(defvar *physical-flags*)
(defvar *virtual-modifiers*)
(defvar *stop*)
(defconstant +tag+ #x4b4559574159)

(defun mac-flags ()
  (loop with mask = *physical-flags* for key in *virtual-modifiers*
        do (setf mask (logior mask (ecase key
                                     ((:left-shift :right-shift) #x20000)
                                     ((:left-control :right-control) #x40000)
                                     ((:left-alt :right-alt) #x80000)
                                     ((:left-super :right-super) #x100000))))
        finally (return mask)))

(defun mac-write (events &optional proxy)
  (loop for (ms type key) in events
        for code = (if (integerp key) key (native-code key :macos))
        for event = (create-key 0 code (if (eq type :release) 0 1)) do
    (when (zerop event) (error "Could not create Quartz event."))
    (unwind-protect
         (progn
           (when (member key *modifiers*)
             (if (eq type :release)
                 (setf *virtual-modifiers* (remove key *virtual-modifiers*))
                 (pushnew key *virtual-modifiers*)))
           (set-flags event (mac-flags))
           (set-field event 42 +tag+)
           (when (eq type :repeat) (set-field event 8 1))
           (if proxy (post-at-tap proxy event) (post-key 1 event)))
      (cf-release event))))

(defun quartz-modifier-edge (engine key flags)
  ;; Device-dependent NX_* bits distinguish sides when both are held.
  (let* ((index (position key *modifiers*))
         (side (aref #(#x1 #x2000 #x2 #x4 #x20 #x40 #x8 #x10) index))
         (family (aref #(#x40000 #x20000 #x80000 #x100000) (floor index 2)))
         (pair (aref #(#x2001 #x6 #x60 #x18) (floor index 2))))
    (if (or (logtest flags side)
            (and (logtest flags family) (not (logtest flags pair)) (not (input-down-p engine key))))
        :press :release)))

(defun mac-filter (proxy type event)
  (when (or *stop* (not (member type '(10 11 12))))
    (setf *stop* t)
    (return-from mac-filter event))
  (when (= (event-field event 42) +tag+) (return-from mac-filter event))
  (let* ((flags (event-flags event))
         (key (decode-key (event-field event 9) :macos))
         (edge (cond ((= type 12)
                      (when (modifier-bit key) (quartz-modifier-edge *session* key flags)))
                     ((= type 11) :release)
                     ((plusp (event-field event 8)) :repeat)
                     (t :press))))
    (when (and (eq key :escape) (= #xc0000 (logand flags #xc0000)))
      (setf *stop* t)
      (return-from mac-filter event))
    (setf *physical-flags* (logandc2 flags #x1e207f))
    (unless edge (set-flags event (mac-flags)) (return-from mac-filter event))
    (when (and (not (eq edge :press))
               (not (input-down-p *session* key)))
      (return-from mac-filter event))
    (let ((out (feed *session* (now-ms) edge key)))
      ;; Preserve native text composition and metadata for unchanged keys.
      (if (and (not (modifier-bit key)) (= (length out) 1) (eq edge (second (first out)))
               (eql key (third (first out))))
          (progn (set-flags event (mac-flags)) event)
          (progn (mac-write out proxy) 0)))))

(sb-alien:define-alien-callable mac-callback sb-alien:unsigned-long
    ((proxy sb-alien:unsigned-long) (type sb-alien:unsigned-int)
     (event sb-alien:unsigned-long) (ref sb-alien:unsigned-long))
  (when (plusp ref) (setf *stop* t))
  (handler-case (mac-filter proxy type event)
    (error (e) (setf *stop* e) event)))

(defun run-native (path device session watch)
  (when (or device watch) (error "Quartz operates on the session keyboard. Omit devices and watch."))
  (let* ((*session* (if session (session-engine session) (make-engine (load-config path :macos) :macos)))
         (*physical-flags* 0) (*virtual-modifiers* nil) (*stop* nil)
         (callback (sb-sys:sap-int (sb-alien:alien-sap
                                    (sb-alien:alien-callable-function 'mac-callback))))
         (mode (sb-sys:sap-ref-64 (sb-sys:int-sap (sb-sys:find-foreign-symbol-address "kCFRunLoopDefaultMode")) 0))
         (tap (tap-create 1 0 0 #x1c00 callback 0)))
    (when (zerop tap) (error "Quartz refused the event tap. Check Accessibility and Input Monitoring."))
    (unwind-protect
         (let ((source (cf-source 0 tap 0)))
           (when (zerop source) (error "Could not create run-loop source."))
           (unwind-protect
                (progn
                  (cf-add (cf-current) source mode)
                  (format t "~&Clef running. Control + Option + Escape stops it.~%")
                  (when session
                    (sb-thread:with-mutex ((session-lock session)) (setf (session-state session) :running)))
                  (loop until *stop*
                        for deadline = (next-deadline *session*)
                        for ms = (if deadline (max 0 (min 100 (- deadline (now-ms)))) 100)
                        do (when (and session (not (session-turn session))) (return))
                           (cf-turn mode (/ ms 1000d0) 1)
                           (when (zerop (tap-enabled tap)) (error "Quartz disabled the tap."))
                           (unless *stop*
                             (mac-write (advance *session* (now-ms)))
                             (unless session (retry-reload *session*))))
                  (when (typep *stop* 'error) (error *stop*)))
             (cf-remove (cf-current) source mode)
             (cf-release source)))
      (cf-release tap)
      (mac-write (release-all *session*)))))
