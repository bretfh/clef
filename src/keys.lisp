(defpackage #:keyway
  (:nicknames #:clef)
  (:use #:cl)
  (:export #:key-sequence #:kbd #:key-description #:send-keys
           #:application-p #:except-applications #:event-application #:focused-application
           #:define-key #:define-mode #:define-command #:global-map
           #:input-devices #:input-device #:input-device-name #:input-device-id #:input-device-kind
           #:input-device-ports #:input-device-keys #:input-device-transport #:input-device-vendor #:input-device-product
           #:enable-mode #:disable-mode #:active-modes #:describe-key
           #:describe-bindings #:where-is #:load-config #:make-config #:*config*
           #:tap-hold #:while-held #:toggle-mode #:chord #:reload-config
           #:make-engine #:feed #:advance #:next-deadline #:release-all
           #:behavior #:handle-event #:validate-behavior #:behavior-label
           #:input-event #:make-input-event #:dispatch-event #:event-time #:event-type
           #:event-key #:event-device #:event-context #:event-state #:event-owner
           #:press-key #:press-device #:press-binding #:press-map
           #:perform #:schedule-timeout #:*current-event* #:engine-context
           #:input-down-p #:idle-p #:release-device #:activate-when
           #:gestures-for #:gesture-keys #:gesture-map #:gesture-kind #:gesture-action #:gesture-timeout
           #:define-chord #:define-sequence #:move-pointer #:scroll
           #:*live* #:start-session #:stop-session #:session-status #:session-config
           #:session-feed #:apply-config #:with-live-config #:set-context
           #:mouse-buttons #:request-control #:session-request #:session-service #:simulate #:key-names #:run #:main))

(defpackage #:keyway-user (:nicknames #:clef-user) (:use #:cl #:keyway))
(in-package #:keyway)

;; In HID usage order. Linux reserves 0x110 through 0x11f for the
;; mouse. Keep the existing names for the first five usages.
(defparameter *mouse-buttons*
  '(:mouse-left :mouse-right :mouse-middle :mouse-back :mouse-forward
    :mouse-6 :mouse-7 :mouse-8 :mouse-9 :mouse-10 :mouse-11 :mouse-12
    :mouse-13 :mouse-14 :mouse-15 :mouse-16))

(defun mouse-buttons () (copy-list *mouse-buttons*))

(defconstant +mouse-base+ #x110)
(defun mouse-code-p (code)
  (<= +mouse-base+ code (+ +mouse-base+ (1- (length *mouse-buttons*)))))

;; Physical positions. The names use a US keyboard for reference.
;; Columns are Linux input-event-codes.h and macOS virtual key codes.
(defparameter *codes*
  `((:escape 1 53)
    (:1 2 18) (:2 3 19) (:3 4 20) (:4 5 21) (:5 6 23)
    (:6 7 22) (:7 8 26) (:8 9 28) (:9 10 25) (:0 11 29)
    (:minus 12 27) (:equal 13 24) (:backspace 14 51) (:tab 15 48)
    (:q 16 12) (:w 17 13) (:e 18 14) (:r 19 15) (:t 20 17)
    (:y 21 16) (:u 22 32) (:i 23 34) (:o 24 31) (:p 25 35)
    (:left-bracket 26 33) (:right-bracket 27 30) (:enter 28 36)
    (:left-control 29 59)
    (:a 30 0) (:s 31 1) (:d 32 2) (:f 33 3) (:g 34 5)
    (:h 35 4) (:j 36 38) (:k 37 40) (:l 38 37)
    (:semicolon 39 41) (:quote 40 39) (:grave 41 50)
    (:left-shift 42 56) (:backslash 43 42)
    (:z 44 6) (:x 45 7) (:c 46 8) (:v 47 9) (:b 48 11)
    (:n 49 45) (:m 50 46) (:comma 51 43) (:period 52 47) (:slash 53 44)
    (:right-shift 54 60) (:kp-multiply 55 67) (:left-alt 56 58)
    (:space 57 49) (:caps-lock 58 nil)
    (:f1 59 122) (:f2 60 120) (:f3 61 99) (:f4 62 118) (:f5 63 96)
    (:f6 64 97) (:f7 65 98) (:f8 66 100) (:f9 67 101) (:f10 68 109)
    (:num-lock 69 nil) (:scroll-lock 70 nil)
    (:kp7 71 89) (:kp8 72 91) (:kp9 73 92) (:kp-minus 74 78)
    (:kp4 75 86) (:kp5 76 87) (:kp6 77 88) (:kp-plus 78 69)
    (:kp1 79 83) (:kp2 80 84) (:kp3 81 85) (:kp0 82 82) (:kp-dot 83 65)
    (:f11 87 103) (:f12 88 111) (:kp-enter 96 76) (:right-control 97 62)
    (:kp-divide 98 75) (:print-screen 99 nil) (:right-alt 100 61)
    (:home 102 115) (:up 103 126) (:page-up 104 116)
    (:left 105 123) (:right 106 124) (:end 107 119) (:down 108 125)
    (:page-down 109 121) (:insert 110 nil) (:delete 111 117)
    (:pause 119 nil) (:left-super 125 55) (:right-super 126 54) (:menu 127 nil)
    (:f13 183 105) (:f14 184 107) (:f15 185 113) (:f16 186 106)
    (:f17 187 64) (:f18 188 79) (:f19 189 80) (:f20 190 90)
    ,@(loop for key in *mouse-buttons* for code from +mouse-base+ collect (list key code nil))))

(defparameter *modifiers*
  '(:left-control :right-control :left-shift :right-shift
    :left-alt :right-alt :left-super :right-super))

(defun key-names () (mapcar #'car *codes*))

(defun check-key (key)
  (unless (assoc key *codes*) (error "Unknown physical key ~S." key))
  key)

;; HID usage IDs are distinct from Quartz virtual key codes. Keep the
;; physical names common to all backends. The high word is the usage page.
(defun hid-code (page usage) (logior (ash page 16) usage))

(defparameter *hid-keys*
  (append
   (loop for (base . keys) in
      '((4 :a :b :c :d :e :f :g :h :i :j :k :l :m :n :o :p :q :r :s :t :u :v :w :x :y :z)
        (30 :1 :2 :3 :4 :5 :6 :7 :8 :9 :0 :enter :escape :backspace :tab :space :minus
            :equal :left-bracket :right-bracket :backslash nil :semicolon :quote :grave
            :comma :period :slash :caps-lock)
        (58 :f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11 :f12 :print-screen :scroll-lock :pause
            :insert :home :page-up :delete :end :page-down :right :left :down :up
            :num-lock :kp-divide :kp-multiply :kp-minus :kp-plus :kp-enter
            :kp1 :kp2 :kp3 :kp4 :kp5 :kp6 :kp7 :kp8 :kp9 :kp0 :kp-dot)
        (101 :menu) (104 :f13 :f14 :f15 :f16 :f17 :f18 :f19 :f20)
        (224 :left-control :left-shift :left-alt :left-super
             :right-control :right-shift :right-alt :right-super))
      append (loop for key in keys for id from base when key collect (cons key (hid-code 7 id))))
   (loop for name in *mouse-buttons*
         for id from 1 collect (cons name (hid-code 9 id)))))

(defun hid-key (page usage)
  "Pass through unnamed keyboard, consumer and Apple keys as opaque HID codes."
  (when (and (typep usage '(integer 1 65535))
             (case page (7 (<= 4 usage #xe7)) ((#xc #xff01 #xff) t)))
    (let ((code (hid-code page usage)))
      (or (car (rassoc code *hid-keys*)) code))))

(defun native-code (key backend)
  (let ((entry (assoc key *codes*)))
    (or (ecase backend (:linux (second entry)) (:macos (third entry))
                (:driverkit (cdr (assoc key *hid-keys*))))
        (error "No ~A key for ~S." backend key))))

(defun decode-key (code backend)
  (or (case backend
        (:driverkit (car (rassoc code *hid-keys*)))
        (t (car (find code *codes* :key (ecase backend (:linux #'second) (:macos #'third))))))
      code))
